//! Validates an XML document that has already been parsed into a `roxmltree` tree.
//!
//! ```sh
//! cargo run --example validate_roxmltree -- schema.rnc document.xml
//! ```

mod tree;

use relaxng::model::{Compiler, FsFiles, Syntax};
use relaxng::validator::{ErrorKind, EventValidator, Schema};
use std::error::Error;
use std::path::PathBuf;
use std::process::ExitCode;

fn main() -> Result<ExitCode, Box<dyn Error>> {
    let mut args = std::env::args_os().skip(1).map(PathBuf::from);
    let (Some(schema_path), Some(xml_path), None) = (args.next(), args.next(), args.next()) else {
        return Err("usage: validate_roxmltree SCHEMA XML".into());
    };

    let syntax = match schema_path.extension() {
        Some(ext) if ext == "rnc" => Syntax::Compact,
        _ => Syntax::Xml,
    };
    let compiled = Compiler::new(FsFiles, syntax)
        .compile(&schema_path)
        .map_err(|e| e.to_string())?;
    let schema = Schema::new(&compiled.model)?;

    let text = std::fs::read_to_string(&xml_path)?;
    let doc = roxmltree::Document::parse(&text)?;

    let mut validator = EventValidator::new(&schema);
    let result = tree::validate(&mut validator, &doc, |err| {
        let pos = doc.text_pos_at(err.span().range().start);
        print!("{}:{pos}: {err}", xml_path.display());
        if let ErrorKind::Schema(violation) = err.kind() {
            print!(", at element {}", violation.element());
        }
        println!();
    });
    Ok(match result {
        Ok(()) => ExitCode::SUCCESS,
        Err(rejection) => {
            println!("{rejection}");
            ExitCode::FAILURE
        }
    })
}
