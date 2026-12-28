use relaxng::exemplifier::Generator;
use relaxng::model::{Compiler, FsFiles, Model, Syntax};
use relaxng::validator::{Schema, Validator, validate_slice};

fn compile(rnc: &str) -> Model {
    let dir = tempfile::tempdir().expect("tmpdir");
    let path = dir.path().join("schema.rnc");
    std::fs::write(&path, rnc).expect("write schema");
    let mut compiler = Compiler::new(FsFiles, Syntax::Compact);
    compiler.compile(&path).expect("compile schema").model
}

fn assert_valid(model: &Model, doc: &str) {
    // Unlike our validator, this rejects other prefixes being bound to the `xml` namespace
    if let Err(e) = roxmltree::Document::parse(doc) {
        panic!("not well-formed: {e}\ndoc:\n{doc}");
    }
    let mut errors = vec![];
    let schema = Schema::new(model).expect("compile validator");
    let mut v = Validator::new(&schema);
    let result = validate_slice(&mut v, doc.as_bytes(), |err| {
        errors.push(err.to_string());
    });
    if result.is_err() {
        panic!("validation error: {errors:?}\ndoc:\n{doc}");
    }
}

// Schemas used across multiple tests.
const SIMPLE: &str = "start = element data { element dog { text } | element sheep { text } }";

const WITH_ATTRS: &str = "start = element catalog {
    attribute version { text },
    element item {
        attribute id { text },
        attribute type { text },
        element name { text },
        element description { text }?
    }+
}";

const WITH_REPETITION: &str = "start = element list {
    element header { text },
    element item { attribute n { text }, text }*
}";

const INTERLEAVED: &str = "start = element root {
    element a { text } & element b { text } & element c { text }?
}";

const NESTED_CHOICE: &str = "start = element top {
    (element x { empty } | element y { element z { text } })
}";

#[test]
fn seeded_simple() {
    let generator = Generator::new(compile(SIMPLE), 20);
    for seed in 0..32 {
        let doc = generator.generate_with_seed(seed);
        assert_valid(generator.model(), &doc);
    }
}

#[test]
fn seeded_with_attrs() {
    let generator = Generator::new(compile(WITH_ATTRS), 20);
    for seed in 0..32 {
        let doc = generator.generate_with_seed(seed);
        assert_valid(generator.model(), &doc);
    }
}

#[test]
fn seeded_with_repetition() {
    let generator = Generator::new(compile(WITH_REPETITION), 30);
    for seed in 0..32 {
        let doc = generator.generate_with_seed(seed);
        assert_valid(generator.model(), &doc);
    }
}

#[test]
fn seeded_interleaved() {
    let generator = Generator::new(compile(INTERLEAVED), 20);
    for seed in 0..32 {
        let doc = generator.generate_with_seed(seed);
        assert_valid(generator.model(), &doc);
    }
}

#[test]
fn seeded_nested_choice() {
    let generator = Generator::new(compile(NESTED_CHOICE), 20);
    for seed in 0..32 {
        let doc = generator.generate_with_seed(seed);
        assert_valid(generator.model(), &doc);
    }
}

#[test]
fn coverage_simple() {
    let generator = Generator::new(compile(SIMPLE), 20);
    let docs = generator.coverage_tour();
    assert!(!docs.is_empty());
    for doc in &docs {
        assert_valid(generator.model(), doc);
    }
}

#[test]
fn coverage_with_attrs() {
    let generator = Generator::new(compile(WITH_ATTRS), 20);
    let docs = generator.coverage_tour();
    assert!(!docs.is_empty());
    for doc in &docs {
        assert_valid(generator.model(), doc);
    }
}

#[test]
fn coverage_with_repetition() {
    let generator = Generator::new(compile(WITH_REPETITION), 30);
    let docs = generator.coverage_tour();
    assert!(!docs.is_empty());
    for doc in &docs {
        assert_valid(generator.model(), doc);
    }
}

#[test]
fn coverage_interleaved() {
    let generator = Generator::new(compile(INTERLEAVED), 20);
    let docs = generator.coverage_tour();
    assert!(!docs.is_empty());
    for doc in &docs {
        assert_valid(generator.model(), doc);
    }
}

#[test]
fn coverage_nested_choice() {
    let generator = Generator::new(compile(NESTED_CHOICE), 20);
    let docs = generator.coverage_tour();
    assert!(!docs.is_empty());
    for doc in &docs {
        assert_valid(generator.model(), doc);
    }
}

// A schema where ZeroOrMore wraps a named attribute; the most direct way for
// the exemplifier to produce duplicate attributes. The validator rejects
// duplicate attributes as not well-formed, so `assert_valid` catches them.
const REPEATED_ATTR: &str =
    "start = element root { attribute tag { text }*, element body { empty } }";

#[test]
fn no_duplicate_attrs_repeated_attr() {
    let generator = Generator::new(compile(REPEATED_ATTR), 20);
    for seed in 0..64 {
        let doc = generator.generate_with_seed(seed);
        assert_valid(generator.model(), &doc);
    }
}

#[test]
fn no_duplicate_attrs_coverage_repeated() {
    let generator = Generator::new(compile(REPEATED_ATTR), 20);
    for doc in generator.coverage_tour() {
        assert_valid(generator.model(), &doc);
    }
}

fn assert_all_valid(rnc: &str) {
    for pretty in [false, true] {
        let generator = Generator::new(compile(rnc), 20).pretty(pretty);
        for seed in 0..64 {
            assert_valid(generator.model(), &generator.generate_with_seed(seed));
        }
        for doc in generator.coverage_tour() {
            assert_valid(generator.model(), &doc);
        }
    }
}

#[test]
fn attribute_in_root_namespace() {
    assert_all_valid(
        r#"namespace x = "urn:x"
        start = element x:root { attribute x:k { text }, attribute k { text } }"#,
    );
}

#[test]
fn element_without_namespace_in_namespaced_root() {
    assert_all_valid(
        r#"namespace x = "urn:x"
        namespace y = "urn:y"
        start = element x:root {
            element a { element x:b { element y:c { element d { empty } } } },
            element x:e { empty }
        }"#,
    );
}

#[test]
fn any_name_except_namespaces() {
    assert_all_valid(
        r#"namespace local = ""
        namespace x = "urn:x"
        start = element x:root {
            attribute id { text },
            attribute * - (x:* | local:*) { text }+,
            element * - (x:* | local:*) { empty }
        }"#,
    );
}

#[test]
fn any_name_except_invented_namespace() {
    assert_all_valid(
        r#"namespace local = ""
        namespace f = "urn:example:foreign"
        start = element f:root { element * - (f:* | local:*) { empty } }"#,
    );
}

#[test]
fn any_name_except_names() {
    assert_all_valid(
        "start = element elem {
            element * - (elem | elem1 | a | b | item | value | node | data | x) { empty }
        }",
    );
}

#[test]
fn ns_name_except_names() {
    assert_all_valid(
        r#"namespace x = "urn:x"
        start = element x:root {
            attribute x:a { text },
            attribute x:* - (x:a | x:foo | x:bar | x:baz) { text }+,
            element x:* - x:root { empty }
        }"#,
    );
}

#[test]
fn xml_namespace_attributes() {
    assert_all_valid(
        r#"namespace x = "urn:x"
        start = element x:root {
            attribute xml:lang { text },
            attribute x:k { text },
            element a { attribute xml:* { text }+ }
        }"#,
    );
}

#[test]
fn required_content_with_little_fuel() {
    let schema = "start = a
        a = element a { b, (excluded | c) }
        b = element b { b | c }
        c = element c { d }
        d = element d { attribute k { text } }
        excluded = element excluded { notAllowed }";
    for fuel in 0..16 {
        let generator = Generator::new(compile(schema), fuel);
        for seed in 0..16 {
            assert_valid(generator.model(), &generator.generate_with_seed(seed));
        }
        for doc in generator.coverage_tour() {
            assert_valid(generator.model(), &doc);
        }
    }
}

#[test]
fn list_items() {
    assert_all_valid(
        r#"start = element root {
            attribute a { list { ("x" | "y"), ("p" | "q")? } },
            attribute b { list { xsd:int+ } },
            attribute c { list { (string - "a")* } },
            element d { list { item, item* } }
        }
        item = xsd:string { pattern = "()|[ab ]+" }"#,
    );
}

#[test]
fn datatype_facets() {
    assert_all_valid(
        r##"start = element root {
            attribute a { xsd:string { pattern = "#[0-9A-F]{6}" } },
            attribute b { xsd:string { pattern = "[a-z]+" minLength = "20" } },
            attribute c { xsd:date { pattern = "[0-9]{4}-02-[0-9]{2}" } },
            attribute d { xsd:decimal { minInclusive = "0" maxExclusive = "1" fractionDigits = "2" } },
            attribute e { xsd:unsignedByte { maxInclusive = "3" } - ("0" | "1") },
            attribute f { xsd:hexBinary { length = "10" } },
            attribute g { xsd:base64Binary { length = "10" } },
            attribute h { xsd:NMTOKENS { minLength = "5" } },
            attribute i { xsd:gYear { minInclusive = "1066" maxInclusive = "1070" } },
            attribute j { xsd:float { minExclusive = "1e6" } },
            attribute k { xsd:QName { pattern = "[^:]+:[^:]+" } }
        }"##,
    );
}

#[test]
fn unsatisfied_datatypes() {
    let generator = Generator::new(
        compile(
            r#"start = element root { long | element never { no_match | date }? }
            long = attribute long { xsd:string { pattern = "[a-z]{3}" minLength = "5" } }
            no_match = xsd:string { pattern = "[a-c-[a-z]]" }
            date = xsd:date { pattern = "[0-9]{8}" }"#,
        ),
        20,
    );
    let unsatisfied: Vec<_> = generator
        .unsatisfied_datatypes()
        .map(|u| (u.datatype.as_str(), u.impossible))
        .collect();
    assert_eq!(
        unsatisfied,
        [
            ("xsd:string", true),
            ("xsd:string", true),
            ("xsd:date", false)
        ]
    );
    for seed in 0..32 {
        assert_valid(generator.model(), &generator.generate_with_seed(seed));
    }
}
