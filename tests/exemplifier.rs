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
    let mut errors = vec![];
    let schema = Schema::new(model).expect("compile validator");
    let mut v = Validator::new(&schema, |err: relaxng::validator::Error<'_>| {
        errors.push(err.to_string());
    });
    let result = validate_slice(&mut v, doc.as_bytes());
    drop(v);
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
