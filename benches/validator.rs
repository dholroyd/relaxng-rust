use criterion::{BenchmarkId, Criterion, criterion_group, criterion_main};
use relaxng::model::{Compiler, Files, Model, Syntax};
use relaxng::validator::{Schema, Validator, validate_slice};
use std::collections::HashMap;
use std::path::Path;

mod document;

use document::{SCHEMA, make_document};

struct InMemoryFiles(HashMap<String, String>);

impl Files for InMemoryFiles {
    fn load(&self, path: &Path) -> Result<String, relaxng::model::RelaxError> {
        self.0.get(path.to_str().unwrap()).cloned().ok_or_else(|| {
            relaxng::model::RelaxError::Io(
                path.to_path_buf(),
                std::io::Error::from(std::io::ErrorKind::NotFound),
            )
        })
    }
}

fn compile_model() -> Model {
    let mut resources = HashMap::new();
    resources.insert("schema.rnc".to_string(), SCHEMA.to_string());
    let mut compiler = Compiler::new(InMemoryFiles(resources), Syntax::Compact);
    compiler
        .compile(Path::new("schema.rnc"))
        .expect("compile schema")
        .model
}

fn validate(model: &Model, doc: &str) {
    let schema = Schema::new(model).unwrap();
    let mut v = Validator::new(&schema, |err: relaxng::validator::Error<'_>| {
        panic!("Validation error: {err:?}")
    });
    validate_slice(&mut v, doc.as_bytes()).unwrap();
}

fn bench_compile(c: &mut Criterion) {
    c.bench_function("compile_schema", |b| {
        b.iter(compile_model);
    });
}

fn bench_validate(c: &mut Criterion) {
    let model = compile_model();

    let mut group = c.benchmark_group("validate");
    for sections in [5, 20, 50] {
        let doc = make_document(sections);
        group.bench_with_input(BenchmarkId::from_parameter(sections), &doc, |b, doc| {
            b.iter(|| validate(&model, doc));
        });
    }
    group.finish();
}

criterion_group!(benches, bench_compile, bench_validate);
criterion_main!(benches);
