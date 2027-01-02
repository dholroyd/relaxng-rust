mod diagnostic;
mod reason;
mod source_text;

use diagnostic::{Diagnostic, SchemaReporter};
use relaxng::model::{Compiler, Syntax};
use relaxng::source::{SourceSpan, Sources};
use relaxng::validator::{
    CoverageReport, Error, ReadError, Rejection, Schema, SchemaError, Validator, validate_reader,
};
use source_text::SourceText;

use std::fs::File;
use std::io::BufReader;
use std::path::{Path, PathBuf};
use std::process::exit;

use clap::{Args, Parser, Subcommand};

#[derive(Debug, Parser)]
struct Cli {
    /// Schema syntax: auto, compact, xml (default: auto, detects from file extension)
    #[arg(long, default_value = "auto", value_parser = ["auto", "compact", "xml"])]
    syntax: String,

    #[command(subcommand)]
    command: Command,
}

#[derive(Debug, Subcommand)]
enum Command {
    /// Validate XML documents against a RELAX NG schema
    Validate { schema: PathBuf, xml: Vec<PathBuf> },
    /// Validate XML documents and report schema coverage
    Coverage {
        schema: PathBuf,
        xml: Vec<PathBuf>,
        #[arg(long, default_value = "text", value_parser = ["text", "html"])]
        format: String,
    },
    /// Check a schema for potential issues
    Lint { schema: PathBuf },
    /// Generate example XML documents from a schema
    Example(ExampleArgs),
}

#[derive(Debug, Args)]
struct ExampleArgs {
    schema: PathBuf,
    #[arg(long, default_value = "20")]
    fuel: usize,
    #[arg(long)]
    seed: Option<u64>,
    #[arg(long, default_value = "1")]
    count: usize,
    #[arg(long)]
    out_dir: Option<PathBuf>,
    #[arg(long)]
    coverage: bool,
    /// Emit compact single-line XML instead of indented output
    #[arg(long)]
    compact: bool,
}

fn parse_syntax(s: &str) -> Syntax {
    match s {
        "xml" => Syntax::Xml,
        "compact" => Syntax::Compact,
        _ => Syntax::Auto,
    }
}

fn main() {
    let cli = Cli::parse();
    let syntax = parse_syntax(&cli.syntax);
    match cli.command {
        Command::Validate { schema, xml } => validate(syntax, schema, xml),
        Command::Coverage {
            schema,
            xml,
            format,
        } => coverage(syntax, schema, xml, &format),
        Command::Lint { schema } => lint(syntax, schema),
        Command::Example(args) => example(syntax, args),
    }
}

fn dump_diagnostic(compiler: &Compiler<relaxng::model::FsFiles>, err: &relaxng::model::RelaxError) {
    SchemaReporter::new(compiler.sources()).emit(&diagnostic::schema_error(err));
}

fn make_compiler(syntax: Syntax) -> Compiler<relaxng::model::FsFiles> {
    Compiler::new(relaxng::model::FsFiles, syntax)
}

fn compile_schema(
    compiler: &mut Compiler<relaxng::model::FsFiles>,
    schema: &Path,
) -> relaxng::model::CompileResult {
    match compiler.compile(schema) {
        Ok(m) => m,
        Err(err) => {
            dump_diagnostic(compiler, &err);
            exit(1);
        }
    }
}

/// Reports each validation error on stderr, with the context of the document at `xml`.
fn error_sink(xml: &Path) -> impl FnMut(Error<'_>) + '_ {
    let mut document = None;
    move |err| {
        let document = document.get_or_insert_with(|| {
            // Anything else, such as a pipe, can't be read again
            let file = xml.is_file().then(|| File::open(xml).ok())??;
            Some(SourceText::new(xml.to_string_lossy(), file))
        });
        let shown = document
            .as_ref()
            .is_some_and(|document| diagnostic::emit_document_error(document, &err).is_ok());
        if !shown {
            let err = reason::escape(&err.to_string());
            eprintln!("Validation error in {xml:?}: {err}");
        }
    }
}

fn run_validation(v: &mut Validator<'_>, xml: &Path) {
    let f = File::open(xml).unwrap_or_else(|e| {
        eprintln!("Error opening {xml:?}: {e}");
        exit(1);
    });
    match validate_reader(v, BufReader::new(f), error_sink(xml)) {
        Ok(()) => {}
        // The errors have already been reported by the sink
        Err(ReadError::Rejected(Rejection::Undetermined)) => exit(3),
        Err(ReadError::Rejected(_)) => exit(2),
        Err(ReadError::Io(e)) => {
            eprintln!("Error reading {xml:?}: I/O error: {e}");
            exit(1);
        }
    }
}

fn compile_for_validation(model: &relaxng::model::Model, sources: &Sources) -> Schema {
    Schema::new(model).unwrap_or_else(|e| {
        match e {
            SchemaError::Regex { span, .. } => {
                SchemaReporter::new(sources).emit(&Diagnostic::error(e.to_string()).at(span))
            }
            SchemaError::TooManyPatterns => eprintln!("{e}"),
        }
        exit(1);
    })
}

fn validate(syntax: Syntax, schema: PathBuf, xmls: Vec<PathBuf>) {
    let mut compiler = make_compiler(syntax);
    let result = compile_schema(&mut compiler, &schema);
    let compiled = compile_for_validation(&result.model, compiler.sources());
    let mut v = Validator::new(&compiled);
    for xml in &xmls {
        eprintln!("Validating {xml:?}");
        run_validation(&mut v, xml);
    }
}

fn coverage(syntax: Syntax, schema: PathBuf, xmls: Vec<PathBuf>, format: &str) {
    let mut compiler = make_compiler(syntax);
    let result = match compiler.compile(&schema) {
        Ok(m) => m,
        Err(err) => {
            dump_diagnostic(&compiler, &err);
            exit(1);
        }
    };
    let compiled = compile_for_validation(&result.model, compiler.sources());
    let mut merged_report: Option<CoverageReport> = None;
    for xml in &xmls {
        let mut v = Validator::new_with_coverage(&compiled);
        eprintln!("Validating {xml:?}");
        run_validation(&mut v, xml);
        if let Some(report) = v.coverage_report() {
            match merged_report {
                Some(ref mut merged) => merged.merge(&report),
                None => merged_report = Some(report),
            }
        }
    }
    if let Some(report) = merged_report {
        match format {
            "html" => print_coverage_html(&report, compiler.sources()),
            _ => print_coverage_text(&report, compiler.sources()),
        }
    }
}

fn lint(syntax: Syntax, schema: PathBuf) {
    let mut compiler = make_compiler(syntax);
    let result = match compiler.compile(&schema) {
        Ok(m) => m,
        Err(err) => {
            dump_diagnostic(&compiler, &err);
            exit(1);
        }
    };

    let reporter = SchemaReporter::new(compiler.sources());
    let mut warning_count = 0;

    // Check for unreachable definitions
    let unreachable = result.unreachable_definitions();
    for def in &unreachable {
        reporter.emit(
            &Diagnostic::warning(format!("unreachable definition '{}'", def.name))
                .primary(def.span, "defined here"),
        );
        warning_count += 1;
    }

    // Check for pattern-level warnings
    let model = &result.model;
    let rule = model.start_rule();
    let lint_warnings = relaxng::model::lint::lint_pattern(model, rule.pattern());
    for w in &lint_warnings {
        let (message, span) = match w {
            relaxng::model::lint::LintWarning::DeadComposite { kind, span } => (
                format!("{kind} contains notAllowed, making the whole pattern dead"),
                *span,
            ),
            relaxng::model::lint::LintWarning::RedundantWrapping { outer, inner, span } => {
                (format!("redundant {outer}({inner}(...))"), *span)
            }
            relaxng::model::lint::LintWarning::EmptyDatatype {
                datatype,
                facets,
                span,
            } => {
                let both = if facets.len() > 1 { "both " } else { "" };
                let facets: Vec<_> = facets
                    .iter()
                    .map(|(name, value)| format!("{name} {value:?}"))
                    .collect();
                let facets = format!("{both}{}", facets.join(" and "));
                (format!("no {datatype} value satisfies {facets}"), *span)
            }
            relaxng::model::lint::LintWarning::EndlessRecursion { refs } => {
                let names: Vec<_> = refs.iter().map(|(name, _)| format!("'{name}'")).collect();
                let message = match &names[..] {
                    [init @ .., last] if !init.is_empty() => format!(
                        "no document can match {} or {last}: they require each other in an endless loop",
                        init.join(", ")
                    ),
                    names => format!(
                        "no document can match {}: it requires itself in an endless loop",
                        names.concat()
                    ),
                };
                let warning = refs
                    .iter()
                    .fold(Diagnostic::warning(message), |d, (name, span)| {
                        d.primary(*span, format!("'{name}' required here"))
                    });
                reporter.emit(&warning);
                warning_count += 1;
                continue;
            }
        };
        reporter.emit(&Diagnostic::warning(message).at(span));
        warning_count += 1;
    }

    // Check for grammar ambiguity
    let ambiguity_warnings = match relaxng::model::ambiguity::check_ambiguity(model, rule.pattern())
    {
        Ok(warnings) => warnings,
        Err(e) => {
            eprintln!("warning: ambiguity check skipped: {e}");
            warning_count += 1;
            Vec::new()
        }
    };
    for w in &ambiguity_warnings {
        match &w.kind {
            relaxng::model::ambiguity::AmbiguityKind::AmbiguousGrammar { ambiguous_pairs } => {
                for (span_a, span_b) in ambiguous_pairs {
                    reporter.emit(&
                        Diagnostic::warning("grammar is ambiguous: elements with overlapping names have ambiguous content models",
                        )
                        .primary(*span_a, "this element")
                        .primary(*span_b, "ambiguous with this element"),
                    );
                    warning_count += 1;
                }
            }
        }
    }

    if warning_count == 0 {
        eprintln!("No warnings found.");
    } else {
        eprintln!("\n{warning_count} warning(s) found.");
        exit(1);
    }
}

fn print_coverage_text(report: &CoverageReport, sources: &Sources) {
    let uncovered: Vec<_> = report.uncovered_patterns().collect();
    if uncovered.is_empty() {
        println!(
            "Coverage: {0}/{0} trackable patterns covered",
            report.total_trackable()
        );
        return;
    }

    // Emit uncovered patterns as diagnostics for those with spans
    let reporter = SchemaReporter::new(sources);
    let mut no_span_patterns = vec![];
    for p in &uncovered {
        if p.spans.is_empty() {
            no_span_patterns.push(p);
            continue;
        }
        let d = Diagnostic::warning(format!("Uncovered {}: {}", p.kind, p.name));
        reporter.emit(&p.spans.iter().fold(d, |d, span| d.at(*span)));
    }

    for p in &no_span_patterns {
        eprintln!("warning: Uncovered {}: {}", p.kind, p.name);
    }

    eprintln!(
        "\nCoverage: {}/{} trackable patterns covered",
        report.covered_count(),
        report.total_trackable()
    );
}

fn resolve_location(span: SourceSpan, sources: &Sources) -> String {
    let (file, span) = sources.locate(span);
    let before = &file.text()[..span.range().start];
    format!("{}:{}", file.name(), before.matches('\n').count() + 1)
}

fn print_coverage_html(report: &CoverageReport, sources: &Sources) {
    let covered = report.covered_count();
    let total = report.total_trackable();
    let pct = if total > 0 {
        covered as f64 / total as f64 * 100.0
    } else {
        100.0
    };

    println!(
        r#"<!DOCTYPE html>
<html>
<head>
<meta charset="utf-8">
<title>Schema Coverage Report</title>
<style>
  body {{ font-family: system-ui, -apple-system, sans-serif; margin: 2rem; color: #1a1a1a; }}
  h1 {{ font-size: 1.4rem; }}
  .summary {{ margin: 1rem 0; padding: 1rem; background: #f5f5f5; border-radius: 6px; }}
  .bar {{ height: 1.2rem; background: #e0e0e0; border-radius: 4px; overflow: hidden; margin-top: 0.5rem; }}
  .bar-fill {{ height: 100%; background: #2e7d32; border-radius: 4px; }}
  table {{ border-collapse: collapse; width: 100%; margin-top: 1rem; }}
  th, td {{ text-align: left; padding: 0.4rem 0.8rem; border-bottom: 1px solid #e0e0e0; }}
  th {{ background: #fafafa; font-weight: 600; }}
  .covered {{ color: #2e7d32; }}
  .missing {{ color: #c62828; }}
  tr.missing {{ background: #fce4e4; }}
</style>
</head>
<body>
<h1>Schema Coverage Report</h1>
<div class="summary">
  <strong>{covered}</strong> / <strong>{total}</strong> trackable patterns covered ({pct:.1}%)
  <div class="bar"><div class="bar-fill" style="width:{pct:.1}%"></div></div>
</div>
<table>
<thead><tr><th>Status</th><th>Name</th><th>Kind</th><th>Location</th></tr></thead>
<tbody>"#
    );

    for p in report.patterns() {
        let is_covered = report.is_covered(p.pat_id);
        let (class, label) = if is_covered {
            ("covered", "COVERED")
        } else {
            ("missing", "MISSING")
        };
        let name = html_escape(&p.name);
        let location = if let Some(span) = p.spans.first() {
            html_escape(&resolve_location(*span, sources))
        } else {
            String::new()
        };
        println!(
            r#"<tr class="{class}"><td class="{class}">{label}</td><td><code>{name}</code></td><td>{kind}</td><td>{location}</td></tr>"#,
            kind = p.kind
        );
    }

    println!(
        r#"</tbody>
</table>
</body>
</html>"#
    );
}

fn html_escape(s: &str) -> String {
    s.replace('&', "&amp;")
        .replace('<', "&lt;")
        .replace('>', "&gt;")
        .replace('"', "&quot;")
}

fn example(syntax: Syntax, args: ExampleArgs) {
    let ExampleArgs {
        schema,
        fuel,
        seed,
        count,
        out_dir,
        coverage,
        compact,
    } = args;
    if coverage && (seed.is_some() || count != 1) {
        eprintln!("error: --coverage cannot be used with --seed or --count");
        exit(1);
    }

    let mut compiler = make_compiler(syntax);
    let result = match compiler.compile(&schema) {
        Ok(m) => m,
        Err(err) => {
            dump_diagnostic(&compiler, &err);
            exit(1);
        }
    };
    let generator = relaxng::exemplifier::Generator::new(result.model, fuel).pretty(!compact);
    let reporter = SchemaReporter::new(compiler.sources());
    for unsatisfied in generator.unsatisfied_datatypes() {
        let label = if unsatisfied.impossible {
            "has no valid values"
        } else {
            "could not find a valid value"
        };
        reporter.emit(
            &Diagnostic::warning(format!(
                "examples will be invalid if they require {}",
                unsatisfied.datatype
            ))
            .primary(unsatisfied.span, label),
        );
    }
    if let Some(ref dir) = out_dir {
        std::fs::create_dir_all(dir).expect("create dir");
    }

    let docs: Vec<String> = if coverage {
        let docs = generator.coverage_tour();
        eprintln!("Generated {} coverage documents", docs.len());
        docs
    } else {
        use rand::RngCore;
        let mut rng = rand::rng();
        (0..count)
            .map(|i| {
                let doc_seed = seed.map(|s| s + i as u64).unwrap_or_else(|| rng.next_u64());
                generator.generate_with_seed(doc_seed)
            })
            .collect()
    };

    for (i, doc) in docs.iter().enumerate() {
        emit_doc(doc, i, &out_dir);
    }
}

fn emit_doc(doc: &str, idx: usize, out_dir: &Option<PathBuf>) {
    match out_dir {
        Some(dir) => {
            std::fs::write(dir.join(format!("doc-{:04}.xml", idx)), doc).expect("write doc");
        }
        None => {
            if idx > 0 {
                println!("---");
            }
            println!("{}", doc);
        }
    }
}
