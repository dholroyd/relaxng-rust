// Schemas built to exercise cases that could make a validator take exponential
// time or memory.
//
// Each case runs in a child process, with a limit on its time and on the
// memory it allocates.
//
// Note that our validator is built under the threat model that inputs to be
// validated may be untrusted, but **schemas are always trusted**.  Therefore
// an input that triggers super-linear cost in a real world-world schema is a
// bug to be fixed, but the validator is not expected to defend against
// maliciously crafted schema definitions.
//
// If we find cases where a crafted schema is able to trigger super-linear
// cost, but a crafted input validated against a "real world" schema is not
// able to trigger this, we should add the example to this set to record the
// fact that the given case is known to fail.
//
// Since we can't really legislate for what real world schemas might contain,
// it's not clear if there will actually ever be any cases that are known to
// fail that don't need fixing.
//
// The test schemas here either cause the validator to fail in its current
// form, have made past versions of the validator fail, or have caused other
// relaxng validator implementations to fail (under similar space / time
// constraints to those imposed here; we don't maintain tests of other
// validators).

use relaxng::model::{Compiler, Files, Syntax};
use relaxng::validator::{ErrorKind, Limit, Schema, Validator, Violation, validate_slice};
use std::alloc::{GlobalAlloc, Layout, System};
use std::path::Path;
use std::process::{Command, Stdio};
use std::sync::atomic::{AtomicUsize, Ordering::Relaxed};
use std::time::{Duration, Instant};

const TIME_LIMIT: Duration = Duration::from_secs(60);
/// For cases that are known to take far longer than anyone would wait.
const KNOWN_SLOW: Duration = Duration::from_secs(3);
const MEMORY_LIMIT: usize = 64 << 20;
// Derivatives recurse once per alternative, so `interleaved_ambiguous_choices` overflows the 2MB that
// test threads get by default in a debug build.
const STACK_SIZE: usize = 8 << 20;
const CHILD: &str = "RELAXNG_ADVERSARIAL_CHILD";

/// Defines tests that run in a child process with limits.
macro_rules! limited_tests {
    ($($(#[$meta:meta])* fn $name:ident() within $limit:ident $body:block)*) => {$(
        $(#[$meta])*
        #[test]
        fn $name() {
            limited(stringify!($name), $limit, || $body);
        }
    )*};
}

/// Fails allocations over `LIMIT`, which aborts the process.
struct Limited;
static USED: AtomicUsize = AtomicUsize::new(0);
static LIMIT: AtomicUsize = AtomicUsize::new(usize::MAX);

#[global_allocator]
static ALLOCATOR: Limited = Limited;

// The default `realloc` and `alloc_zeroed` go through these.
unsafe impl GlobalAlloc for Limited {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        let size = layout.size();
        if USED.fetch_add(size, Relaxed) + size > LIMIT.load(Relaxed) {
            USED.fetch_sub(size, Relaxed);
            return std::ptr::null_mut();
        }
        unsafe { System.alloc(layout) }
    }
    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        USED.fetch_sub(layout.size(), Relaxed);
        unsafe { System.dealloc(ptr, layout) }
    }
}

/// Runs `case`, the body of the test called `name`, in a child process with limits.
fn limited(name: &str, time_limit: Duration, case: fn()) {
    if std::env::var_os(CHILD).is_some() {
        LIMIT.store(USED.load(Relaxed) + MEMORY_LIMIT, Relaxed);
        let result = std::thread::Builder::new()
            .stack_size(STACK_SIZE)
            .spawn(case)
            .unwrap()
            .join();
        assert!(result.is_ok());
        LIMIT.store(usize::MAX, Relaxed);
        return;
    }
    let mut child = Command::new(std::env::current_exe().unwrap())
        .args(["--exact", name, "--nocapture", "--test-threads=1"])
        .env(CHILD, "1")
        .stdout(Stdio::null())
        .spawn()
        .unwrap();
    let deadline = Instant::now() + time_limit;
    let status = loop {
        if let Some(status) = child.try_wait().unwrap() {
            break status;
        }
        if Instant::now() > deadline {
            child.kill().unwrap();
            child.wait().unwrap();
            panic!("{name} took longer than {time_limit:?}");
        }
        std::thread::sleep(Duration::from_millis(5));
    };
    assert!(status.success(), "{name} failed: {status}");
}

struct OneFile(String);

impl Files for OneFile {
    fn load(&self, _: &Path) -> std::io::Result<String> {
        Ok(self.0.clone())
    }
}

#[derive(Debug, PartialEq)]
enum Outcome {
    NotAllowed,
    TooManyPatterns,
    Other(String),
}

fn errors(schema: &str, doc: &str) -> Vec<Outcome> {
    let model = Compiler::new(OneFile(schema.to_string()), Syntax::Compact)
        .compile(Path::new("schema.rnc"))
        .unwrap_or_else(|e| panic!("{e:?}"))
        .model;
    let schema = Schema::new(&model).unwrap();
    let mut errors = vec![];
    let _ = validate_slice(&mut Validator::new(&schema), doc.as_bytes(), |err| {
        errors.push(match err.kind() {
            ErrorKind::Schema(Violation::NotAllowed(_)) => Outcome::NotAllowed,
            ErrorKind::Limit(Limit::TooManyPatterns) => Outcome::TooManyPatterns,
            _ => Outcome::Other(err.to_string()),
        })
    });
    errors
}

/// A schema whose pattern is a DAG in which each define is referenced twice by the next,
/// so that an unmemoized walk of it visits 2^depth paths.
fn doubling_schema(depth: usize) -> String {
    let mut s = format!("start = element s {{ d{depth} }}\nd0 = element x {{ empty }}?\n");
    for i in 1..=depth {
        s.push_str(&format!("d{i} = d{prev}, d{prev}\n", prev = i - 1));
    }
    s
}

limited_tests! {
    /// Each `aN` matches two patterns, and which one it was decides whether `bN` or `cN` may
    /// appear anywhere later.  Listing the combinations takes 2^n states, which we do, so give up.
    ///
    /// Jing runs out of time or memory at n = 20, as do RNV, anyxml and oxixml at n = 16.  MSV,
    /// relax-ng and teixml are quick, but accept the last document.
    fn interleaved_ambiguous_choices() within TIME_LIMIT {
        let n = 24;
        let operands: Vec<_> = (1..=n)
            .map(|i| {
                format!(
                    "((element a{i} {{ empty }}, element b{i} {{ empty }}?)
                    | (element a{i} {{ text }}, element c{i} {{ empty }}?))"
                )
            })
            .collect();
        let schema = format!("element r {{ {} }}", operands.join(" & "));
        let a: String = (1..=n).map(|i| format!("<a{i}/>")).collect();
        let valid = format!("<r>{a}</r>");
        let invalid = format!("<r>{}<b1/></r>", a.replace("<a1/>", "<a1>x</a1>"));
        // TODO(#157): once this no longer gives up, expect no errors for `valid`, and one
        // `NotAllowed` for `invalid`.  Also check `a` followed by a mix of `bN` and `cN`, which is
        // valid, and by both `b1` and `c1`, which is not.
        for doc in [valid, invalid] {
            assert_eq!(errors(&schema, &doc), [Outcome::TooManyPatterns]);
        }
    }

    /// Every `a` matches two patterns, each of which allows either for its own child, so trying
    /// them one at a time takes 2^depth steps.
    ///
    /// xmllint (libxml2 2.15.2) takes over 10 seconds for the first document at depth 28, and
    /// over 2GB for the invalid one at depth 24.
    fn nested_ambiguous_elements() within TIME_LIMIT {
        let schema = "
            start = element r { A | B }
            A = element a { A | B | element x { empty } }
            B = element a { A | B | element y { empty } }
        ";
        let depth = 1000;
        let doc = |leaf| {
            let (open, close) = ("<a>".repeat(depth), "</a>".repeat(depth));
            format!("<r>{open}{leaf}{close}</r>")
        };
        assert!(errors(schema, &doc("<x/>")).is_empty());
        assert!(errors(schema, &doc("<y/>")).is_empty());
        assert_eq!(errors(schema, &doc("<z/>")).first(), Some(&Outcome::NotAllowed));
    }

    /// As `nested_ambiguous_elements`, but what may follow an `e` depends on which patterns it and
    /// its parent matched, so the alternatives have to be merged again as each `e` ends.
    ///
    /// Time grows about ninefold with each level in xmllint (libxml2 2.15.2), which takes 2.5
    /// seconds at depth 8, though its memory use does not grow.  Jing takes 4 seconds at depth 6,
    /// and over 15 seconds and 900MB at depth 7.
    fn nested_ambiguous_followers() within TIME_LIMIT {
        let n = 10;
        let mut schema = "start = e0\n".to_string();
        for i in 0..n {
            let children: Vec<_> = (0..n)
                .map(|j| format!("(e{j}, x{}?)", (i + j) % n))
                .collect();
            schema.push_str(&format!(
                "x{i} = element x{i} {{ empty }}
                y{i} = element y{i} {{ empty }}
                e{i} = element e {{ y{i}?, ({})? }}\n",
                children.join(" | ")
            ));
        }
        let depth = 20;
        let doc = |leaf, follower: &str| {
            let (open, close) = ("<e>".repeat(depth), format!("</e>{follower}").repeat(depth - 1));
            format!("{open}{leaf}{close}</e>")
        };
        assert_eq!(errors(&schema, &doc("", "")), []);
        assert_eq!(errors(&schema, &doc("<y1/>", "<x1/>")), []);
        assert_eq!(errors(&schema, &doc("<z/>", "")), [Outcome::NotAllowed]);
    }

    /// Resolving a prefix searches every namespace declaration in scope, and the one that each
    /// `p:e` needs is the outermost.
    ///
    /// Jing (with Xerces) takes quadratic time as well.
    // TODO(#158): we take quadratic time too.  Once we don't, this will fail: remove `should_panic`
    // and use `TIME_LIMIT`.
    #[should_panic(expected = "took longer than")]
    fn many_namespaces_in_scope() within KNOWN_SLOW {
        let schema = r#"
            namespace p = "urn:p"
            start = e
            e = element p:e { e* }
        "#;
        let (depth, per_element) = (500, 250);
        let mut doc = r#"<p:e xmlns:p="urn:p">"#.to_string();
        for i in 0..depth {
            doc.push_str("<p:e");
            for j in 0..per_element {
                doc.push_str(&format!(r#" xmlns:n{i}-{j}="u""#));
            }
            doc.push('>');
        }
        doc.push_str(&"<p:e/>".repeat(depth * per_element));
        doc.push_str(&"</p:e>".repeat(depth + 1));
        assert_eq!(errors(schema, &doc), []);
    }

    /// Checking for duplicate attributes compares the namespace URIs of those with the same local
    /// name, and these URIs differ only at the end.
    fn similar_namespace_uris() within TIME_LIMIT {
        let schema = "
            start = e
            e = element e { attribute * { text }*, e* }
        ";
        let (namespaces, elements) = (100, 30_000);
        let prefix = "u".repeat(50_000);
        let attributes: String = (0..namespaces).map(|i| format!(r#" n{i}:a="""#)).collect();
        let child = format!("<e{attributes}/>");
        // Growing the document as it is built would exceed the memory limit
        let capacity = namespaces * (prefix.len() + 20) + elements * child.len() + 20;
        let mut doc = String::with_capacity(capacity);
        doc.push_str("<e");
        for i in 0..namespaces {
            doc.push_str(&format!(r#" xmlns:n{i}="{prefix}{i:03}""#));
        }
        doc.push('>');
        for _ in 0..elements {
            doc.push_str(&child);
        }
        doc.push_str("</e>");
        assert_eq!(errors(schema, &doc), []);
    }

    /// A child `e` can match either of two places in its parent, followed by different things,
    /// and nothing after it decides which until the parent's following sibling.  Each open `e`
    /// therefore has two possible continuations, which double at every level unless `choice()`
    /// merges them; without that, the pattern table filled at depth 14.
    fn ambiguous_recursion_does_not_multiply_states() within TIME_LIMIT {
        let schema = "
            start = e
            e = element e { (e, element a { empty }?) | (e, element b { empty }?) | empty }
        ";
        // The deepest nesting that the validator allows
        let depth = 1024;
        let doc = "<e>".repeat(depth) + &"</e>".repeat(depth);
        assert_eq!(errors(schema, &doc), []);
    }

    /// <https://relaxng.org/jclark/derivative.html#Avoiding_exponential_blowup>
    fn blowup() within TIME_LIMIT {
        let schema = "
            start = element root { a8 | b8 }
            a8 = a7 | b7+
            b8 = b7 | a7+
            a7 = a6 | b6+
            b7 = b6 | a6+
            a6 = a5 | b5+
            b6 = b5 | a5+
            a5 = a4 | b4+
            b5 = b4 | a4+
            a4 = a3 | b3+
            b4 = b3 | a3+
            a3 = a2 | b2+
            b3 = b2 | a2+
            a2 = a1 | b1+
            b2 = b1 | a1+
            a1 = a | b+
            b1 = b | a+
            a = element a { text }
            b = element b { text }
        ";
        assert_eq!(errors(schema, "<root><b/><b/><b/></root>"), []);
    }

    /// <https://github.com/dholroyd/relaxng-rust/issues/35>
    fn whitespace_text_deriv_is_memoized() within TIME_LIMIT {
        assert_eq!(errors(&doubling_schema(40), "<s> \n\t</s>"), []);
    }

    /// Results that consult a datatype aren't kept across calls, so rely on the per-call memo.
    /// Datatypes can't be grouped (§7.2), so here the sharing is through `except` instead:
    /// each level refers to the one below twice.  Levels alternately match and reject " ".
    fn whitespace_text_deriv_through_datatype_is_memoized() within TIME_LIMIT {
        let depth = 40;
        let mut schema = format!(
            "start = element s {{ d{depth} }}\nd0 = xsd:string {{ maxLength = \"4\" }}\n"
        );
        for i in 1..=depth {
            let prev = i - 1;
            schema.push_str(&format!(
                "d{i} = (xsd:string - d{prev}) | (xsd:token - d{prev})\n"
            ));
        }
        assert_eq!(errors(&schema, "<s> </s>"), []);
    }

    /// Empty content is matched as an empty text node, so takes the same path as whitespace.
    fn empty_element_text_deriv_is_memoized() within TIME_LIMIT {
        let schema = doubling_schema(40);
        assert_eq!(errors(&schema, "<s></s>"), []);
        assert_eq!(errors(&schema, "<s/>"), []);
    }
}
