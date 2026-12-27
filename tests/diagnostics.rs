//! Checks what `rng validate` prints, and its exit code, for each case in `tests/diagnostics`.
//!
//! Set `INSTA_UPDATE=always` to accept changes, or use `cargo insta review`.

use std::ffi::OsStr;
use std::path::Path;
use std::process::{Command, Stdio};

/// Runs `rng validate` in the directory `dir`, so that the paths in its output don't vary.
fn rng_validate(dir: &Path, args: &[&OsStr]) -> String {
    let output = Command::new(env!("CARGO_BIN_EXE_rng"))
        .arg("validate")
        .args(args)
        .current_dir(dir)
        .env("NO_COLOR", "1")
        .env_remove("CLICOLOR_FORCE")
        .output()
        .expect("run rng");
    assert_eq!(output.stdout, b"", "diagnostics belong on stderr");
    let status = match output.status.code() {
        Some(code) => format!("exit code: {code}"),
        None => output.status.to_string(),
    };
    let stderr = String::from_utf8(output.stderr).expect("UTF-8 output");
    format!("{status}\n{stderr}")
}

/// Schemas with an error. Those in `schema/included` are only used by others.
#[test]
fn schema() {
    insta::glob!("diagnostics/schema/*.rn[cg]", |schema| {
        let name = schema.file_name().unwrap();
        insta::assert_snapshot!(rng_validate(schema.parent().unwrap(), &[name]));
    });
}

/// Documents that don't match the schema of the same name.
#[test]
fn validity() {
    insta::glob!("diagnostics/validity/*.xml", |document| {
        let schema = document.with_extension("rnc");
        insta::assert_snapshot!(rng_validate(
            document.parent().unwrap(),
            &[schema.file_name().unwrap(), document.file_name().unwrap()],
        ));
    });
}

/// Documents that aren't well-formed, or that use something unsupported.
#[test]
fn xml() {
    insta::glob!("diagnostics/xml/*.xml", |document| {
        insta::assert_snapshot!(rng_validate(
            document.parent().unwrap(),
            &["any.rnc".as_ref(), document.file_name().unwrap()],
        ));
    });
}

#[test]
fn schema_not_found() {
    insta::assert_snapshot!(rng_validate(Path::new("tests"), &["absent.rnc".as_ref()]));
}

#[test]
fn attribute_value_too_long() {
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR"));
    std::fs::write(dir.join("a.rnc"), "element a { attribute b { text } }").unwrap();
    let value = "x".repeat(1024 * 1024 + 1);
    std::fs::write(dir.join("a.xml"), format!("<a b=\"{value}\"/>")).unwrap();
    insta::assert_snapshot!(rng_validate(dir, &["a.rnc".as_ref(), "a.xml".as_ref()]));
}

/// A pipe can't be read again to show the context of an error.
#[cfg(unix)]
#[test]
fn control_characters_in_piped_document() {
    use std::io::Write;

    let mut child = Command::new(env!("CARGO_BIN_EXE_rng"))
        .args(["validate", "any.rnc", "/dev/stdin"])
        .current_dir("tests/diagnostics/xml")
        .stdin(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("run rng");
    let document = "<a><p\x1b[31m\u{9b}31m:q/></a>";
    let mut stdin = child.stdin.take().unwrap();
    stdin.write_all(document.as_bytes()).unwrap();
    drop(stdin);
    let output = child.wait_with_output().unwrap();
    assert_eq!(output.status.code(), Some(2));
    insta::assert_snapshot!(String::from_utf8(output.stderr).unwrap());
}
