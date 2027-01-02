use crate::reason;
use crate::source_text::{SourceText, Window};
use annotate_snippets::{AnnotationKind, Group, Level, Snippet};
use relaxng::model::datatype::{Errors, relax, xsd};
use relaxng::model::{AnnotationNameError, RelaxError};
use relaxng::source::{SourceFile, SourceSpan, Sources, Span};
use relaxng::validator::{Error, ErrorKind, Expected, Limit, Unsupported, Violation, XmlError};
use std::io::{self, Cursor, Read, Seek};

/// `S` is how it gives locations: [`SourceSpan`] in a schema, or [`Span`] in a document.
pub struct Diagnostic<S> {
    level: Level<'static>,
    message: String,
    labels: Vec<Label<S>>,
    help: Option<String>,
}

struct Label<S> {
    span: S,
    text: Option<String>,
    kind: AnnotationKind,
}

impl<S: Copy> Diagnostic<S> {
    pub fn error(message: impl Into<String>) -> Self {
        Self::new(Level::ERROR, message.into())
    }

    pub fn warning(message: impl Into<String>) -> Self {
        Self::new(Level::WARNING, message.into())
    }

    fn new(level: Level<'static>, message: String) -> Self {
        Diagnostic {
            level,
            message,
            labels: vec![],
            help: None,
        }
    }

    pub fn at(self, span: S) -> Self {
        self.label(span, None, AnnotationKind::Primary)
    }

    pub fn primary(self, span: S, text: impl Into<String>) -> Self {
        self.label(span, Some(text.into()), AnnotationKind::Primary)
    }

    pub fn secondary(self, span: S, text: impl Into<String>) -> Self {
        self.label(span, Some(text.into()), AnnotationKind::Context)
    }

    fn label(mut self, span: S, text: Option<String>, kind: AnnotationKind) -> Self {
        self.labels.push(Label { span, text, kind });
        self
    }

    /// Formats this for a terminal, with `locate` giving the text that each location is in.
    fn render<'a, R: Read + Seek + 'a>(
        &self,
        locate: impl Fn(S) -> (&'a SourceText<R>, Span),
    ) -> io::Result<String> {
        let mut files: Vec<&SourceText<R>> = vec![];
        for label in &self.labels {
            let (file, _) = locate(label.span);
            if !files.iter().any(|f| std::ptr::eq(*f, file)) {
                files.push(file);
            }
        }
        let label_texts: Vec<Option<String>> = self
            .labels
            .iter()
            .map(|label| label.text.as_deref().map(escape_lines))
            .collect();
        let mut windows = vec![];
        for file in files {
            let (spans, labels): (Vec<Span>, Vec<_>) = self
                .labels
                .iter()
                .zip(&label_texts)
                .filter_map(|(label, text)| {
                    let (f, span) = locate(label.span);
                    std::ptr::eq(f, file).then_some((span, (label.kind, text)))
                })
                .unzip();
            for window in file.windows(&spans)? {
                windows.push((reason::escape(file.name()), window, labels.clone()));
            }
        }
        let snippets = windows.iter().map(|(name, window, labels)| {
            let annotations = window.spans.iter().map(|(i, range)| {
                let (kind, text) = labels[*i];
                kind.span(range.clone()).label(text.as_deref())
            });
            Snippet::source(window.text.as_str())
                .path(name.as_str())
                .line_start(window.first_line)
                .annotations(annotations)
        });
        let group: Group<'_> = self
            .level
            .clone()
            .primary_title(escape_lines(&self.message))
            .elements(snippets)
            .elements(
                self.help
                    .as_deref()
                    .map(|help| Level::HELP.message(escape_lines(help))),
            );
        let rendered = annotate_snippets::Renderer::styled().render(&[group]);
        Ok(correct_columns(
            rendered,
            windows.iter().map(|(_, window, _)| window),
        ))
    }
}

/// Escapes each line of `text`, as annotate-snippets doesn't replace all control characters, and
/// none at all in labels.
// TODO: once annotate-snippets normalizes labels and paths, and replaces C1 controls, only use this
//       for the help, which it leaves to the caller
//       https://github.com/rust-lang/annotate-snippets-rs/issues/521
fn escape_lines(text: &str) -> String {
    let lines: Vec<String> = text.split('\n').map(reason::escape).collect();
    lines.join("\n")
}

/// Fixes the position given above each snippet, in which the renderer doesn't know about any text
/// that was cut from the start of the line.
fn correct_columns<'a>(rendered: String, mut windows: impl Iterator<Item = &'a Window>) -> String {
    let mut out = String::with_capacity(rendered.len());
    for line in rendered.split_inclusive('\n') {
        let plain = anstream::adapter::strip_str(line).to_string();
        let is_position = ["--> ", "::: "]
            .iter()
            .any(|arrow| plain.trim_start().starts_with(arrow));
        if is_position
            && let Some(window) = windows.next()
            && window.cut_chars > 0
            && let Some((rest, column)) = line.trim_end().rsplit_once(':')
            && rest.ends_with(&format!(":{}", window.first_line))
            && let Ok(column) = column.parse::<usize>()
        {
            out.push_str(&format!("{rest}:{}\n", window.cut_chars + column));
        } else {
            out.push_str(line);
        }
    }
    out
}

/// Prints to stderr, without the styling if it isn't wanted there.
fn print(rendered: &str) {
    anstream::eprintln!("{rendered}\n");
}

/// Prints diagnostics about a schema.
pub struct SchemaReporter<'a> {
    sources: &'a Sources,
    files: Vec<(&'a SourceFile, SourceText<Cursor<&'a str>>)>,
}

impl<'a> SchemaReporter<'a> {
    pub fn new(sources: &'a Sources) -> SchemaReporter<'a> {
        let files = sources
            .files()
            .map(|f| (f, SourceText::new(f.name(), Cursor::new(f.text()))))
            .collect();
        SchemaReporter { sources, files }
    }

    pub fn emit(&self, diagnostic: &Diagnostic<SourceSpan>) {
        let rendered = diagnostic.render(|span| {
            let (file, span) = self.sources.locate(span);
            let (_, text) = self
                .files
                .iter()
                .find(|(f, _)| std::ptr::eq(*f, file))
                .expect("span from another schema");
            (text, span)
        });
        print(&rendered.expect("reading from memory"));
    }
}

/// Prints an error found in `document`, which fails if that can't be read.
pub fn emit_document_error<R: Read + Seek>(
    document: &SourceText<R>,
    err: &Error<'_>,
) -> io::Result<()> {
    print(&document_error(err).render(|span| (document, span))?);
    Ok(())
}

fn document_error(err: &Error<'_>) -> Diagnostic<Span> {
    let mut text = None;
    let mut secondary = None;
    let mut help = None;
    match err.kind() {
        ErrorKind::Schema(Violation::NotAllowed(e)) => {
            text = Some("Not allowed".to_string());
            help = Some(match describe_expected(&e.expected()) {
                Some(expected) => format!("Expected {expected}"),
                None => "Remove this".to_string(),
            });
        }
        ErrorKind::Schema(Violation::InvalidValue(e)) => {
            // The reasons can be long, so are given below, rather than beside it
            text = Some("Not valid".to_string());
            let reasons = e.reasons();
            if !reasons.is_empty() {
                help = Some(format!("The value {}", reason::describe(&reasons)));
            }
        }
        ErrorKind::Xml(e) => match e {
            XmlError::UndefinedNamespacePrefix { prefix } => {
                text = Some(format!(
                    "Add an xmlns:{prefix}=\"..\" attribute to define this prefix"
                ));
            }
            XmlError::UndefinedEntity { .. } => {
                text = Some("undefined".to_string());
                help = Some(ENTITY_HELP.to_string());
            }
            XmlError::IllegalChar { .. } | XmlError::IllegalCharRef { .. } => {
                text = Some("not a legal XML character".to_string());
            }
            XmlError::InvalidName { .. } => text = Some("not a valid XML Name".to_string()),
            XmlError::DuplicateAttribute => text = Some("duplicate".to_string()),
            XmlError::MismatchedEndTag { start: Some(start) } => {
                secondary = Some((start, "start tag"));
            }
            XmlError::UnclosedElement => text = Some("start tag".to_string()),
            XmlError::DuplicateDoctype { first } => {
                secondary = Some((first, "first DOCTYPE here"));
            }
            XmlError::InvalidUtf8 { .. } => text = Some("invalid UTF-8".to_string()),
            _ => {}
        },
        ErrorKind::Unsupported(Unsupported::Entity { .. }) => {
            text = Some("unsupported".to_string());
            help = Some(ENTITY_HELP.to_string());
        }
        ErrorKind::Limit(Limit::AttributeValueTooLong) => {
            text = Some("value too long".to_string());
        }
        _ => {}
    }
    let mut d = Diagnostic::error(err.to_string()).label(err.span(), text, AnnotationKind::Primary);
    if let Some((span, text)) = secondary {
        d = d.secondary(span, text);
    }
    d.help = help;
    d
}

const ENTITY_HELP: &str = "Only the predefined entities (&lt; &gt; &amp; &apos; &quot;) are \
                           supported (entities declared in a DTD are unsupported)";

/// The names of the elements in `expected`, if there are any
fn describe_expected(expected: &[Expected<'_>]) -> Option<String> {
    const MAX_NAMES: usize = 4;
    let names: Vec<String> = expected
        .iter()
        .filter_map(|e| match e {
            Expected::Element(name) => Some(name.to_string()),
            _ => None,
        })
        .collect();
    if names.is_empty() {
        return None;
    }
    // TODO: group by namespace to make the information more succinct
    // TODO: plus attributes and everything else
    let shown = names[..names.len().min(MAX_NAMES)].join(" ");
    Some(match names.len().saturating_sub(MAX_NAMES) {
        0 => format!("Element {shown}"),
        rest => format!("Element {shown} .. or one of {rest} more"),
    })
}

pub fn schema_error(err: &RelaxError) -> Diagnostic<SourceSpan> {
    let d = Diagnostic::error(err.to_string());
    match err {
        RelaxError::IncludeError(span, err) => {
            let d = schema_error(err);
            let kind = if d.labels.is_empty() {
                AnnotationKind::Primary
            } else {
                AnnotationKind::Context
            };
            d.label(*span, Some("as included here".to_string()), kind)
        }
        RelaxError::ExceptNeedsParentheses(span) => {
            d.primary(*span, "Applies to a \"-\" expression")
        }
        RelaxError::MixedOperators { first, second } => d
            .primary(*second, "differs from the earlier operator")
            .secondary(*first, "earlier operator"),
        RelaxError::TopLevelFollowAnnotation(span) => d.primary(*span, "Remove this annotation"),
        RelaxError::DuplicateDefinition {
            duplicate,
            original,
            ..
        } => d
            .primary(*duplicate, "Duplicated here")
            .secondary(*original, "First seen here"),
        RelaxError::UndefinedReference { span, .. } => {
            d.primary(*span, "name is referenced here, but is not defined")
        }
        RelaxError::UndefinedDatatypePrefix { span, .. } => d.primary(*span, "undefined"),
        RelaxError::NamespacePrefixAlreadyDefined { span, .. }
        | RelaxError::DatatypePrefixAlreadyDefined { span, .. } => {
            d.primary(*span, "already defined")
        }
        RelaxError::StartRuleNotDefined { span } => d.primary(*span, "needs a 'start' rule"),
        RelaxError::DefineRulesMixesChoiceAndInterleave {
            this_span,
            that_span,
        } => d
            .primary(*this_span, "Defined here with one define-rule")
            .secondary(
                *that_span,
                "Previously defined here with a different combine-rule",
            ),
        RelaxError::NoParentAvailable(span) => {
            d.primary(*span, "No parent context in which to look-up this name")
        }
        RelaxError::DatatypeError(err) => datatype_error(d, err),
        RelaxError::RecursiveReference {
            ref_span, def_span, ..
        } => d.at(*ref_span).secondary(*def_span, "Definition is here"),
        RelaxError::ElementAsChildOfAttribute {
            attribute_span,
            element_span,
        } => d
            .primary(*element_span, "Remove this element")
            .secondary(*attribute_span, "In this attribute's body"),
        RelaxError::RestrictionViolation(violation) => {
            let d = d.at(violation.span);
            match violation.other_span {
                Some(span) => d.secondary(span, "overlaps with this"),
                None => d,
            }
        }
        RelaxError::RecursiveInclude { span, .. } => {
            d.primary(*span, "Remove recursive include reference")
        }
        RelaxError::IncludedFileMustBeGrammar { span } => {
            d.primary(*span, "Add a 'grammar' declaration at the top level")
        }
        RelaxError::OverrideMissingFromInclude {
            override_span,
            include_span,
            name,
        } => d
            .primary(*override_span, "Either remove this override...")
            .secondary(
                *include_span,
                format!("...or add a definition for {name:?} to this grammar"),
            ),
        RelaxError::InvalidAnnotationName {
            span,
            reason,
            declaration,
        } => {
            let d = d.at(*span);
            match declaration {
                Some(declaration) => d.secondary(*declaration, declaration_label(reason)),
                None => d,
            }
        }
        RelaxError::DuplicateAnnotationAttribute {
            duplicate,
            original,
            ..
        } => d
            .primary(*duplicate, "duplicate")
            .secondary(*original, "first given here"),
        _ => match err.span() {
            Some(span) => d.at(span),
            None => d,
        },
    }
}

fn declaration_label(reason: &AnnotationNameError) -> &'static str {
    match reason {
        AnnotationNameError::UnqualifiedAttribute => "prefix bound to no namespace here",
        AnnotationNameError::RelaxNgNamespace => "prefix bound to the RELAX NG namespace here",
        AnnotationNameError::XmlnsNamespace => "prefix bound to the xmlns namespace here",
        AnnotationNameError::XmlnsName => "attribute named `xmlns` here",
        AnnotationNameError::InheritedNamespace { .. } => "prefix declared as `inherit` here",
    }
}

fn datatype_error(d: Diagnostic<SourceSpan>, err: &Errors) -> Diagnostic<SourceSpan> {
    match err {
        Errors::UnsupportedDatatypeLibrary { span, .. }
        | Errors::Xsd(
            xsd::XsdDatatypeError::UnsupportedDatatype { span, .. }
            | xsd::XsdDatatypeError::InvalidValueOfType { span, .. },
        ) => d.at(*span),
        Errors::Relax(relax::Error::ParamNotAllowed { span, .. }) => {
            d.primary(*span, "remove this parameter")
        }
        Errors::Relax(relax::Error::DatataypeNameUnknown { span, .. }) => {
            d.primary(*span, "Only 'string' and 'token' supported")
        }
        Errors::Xsd(xsd::XsdDatatypeError::Facet { type_name, facet }) => match facet {
            xsd::FacetError::ConflictingFacet { span, other, .. } => d
                .primary(*span, "conflicting facet")
                .secondary(*other, "conflicts with this"),
            xsd::FacetError::InvalidInt(span, _)
            | xsd::FacetError::InvalidFloat(span, _)
            | xsd::FacetError::InvalidPattern(span, _)
            | xsd::FacetError::InvalidFacet(span, _)
            | xsd::FacetError::InvalidValue(span, _) => {
                Diagnostic::error(format!("Problematic facet for {type_name} type"))
                    .primary(*span, facet.to_string())
            }
        },
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn rendered(source: &[u8], d: &Diagnostic<Span>) -> String {
        let document = SourceText::new("doc.xml", Cursor::new(source));
        let styled = d.render(|span| (&document, span)).unwrap();
        anstream::adapter::strip_str(&styled).to_string()
    }

    #[test]
    fn control_characters_are_replaced() {
        let bad = "\x1b[31m\u{9b}31m\u{200f}";
        let source = format!("<a>{bad}<b/></a>");
        let document = SourceText::new(format!("{bad}.xml"), Cursor::new(source.as_bytes()));
        let start = source.find("<b/>").unwrap() as u64;
        let mut d = Diagnostic::error(format!("title {bad}\nline 2"))
            .primary(Span::new(start, start + 4), format!("label {bad}"));
        d.help = Some(format!("help {bad}"));
        let styled = d.render(|span| (&document, span)).unwrap();
        for raw in ["\x1b[31m", "\u{9b}", "\u{200f}"] {
            assert!(!styled.contains(raw), "{styled:?}");
        }
        assert_eq!(
            anstream::adapter::strip_str(&styled).to_string(),
            r"error: title \u{1b}[31m\u{9b}31m\u{200f}
       line 2
 --> \u{1b}[31m\u{9b}31m\u{200f}.xml:1:14
  |
1 | <a>␛[31m¿31m�<b/></a>
  |              ^^^^ label \u{1b}[31m\u{9b}31m\u{200f}
  |
  = help: help \u{1b}[31m\u{9b}31m\u{200f}"
        );
    }

    /// Fails once <https://github.com/rust-lang/annotate-snippets-rs/issues/521> is fixed
    #[test]
    fn workarounds_for_annotate_snippets_are_still_needed() {
        let render = |source: &str, label: &str| {
            let annotation = AnnotationKind::Primary.span(0..1).label(label);
            let snippet = Snippet::source(source).annotation(annotation);
            let group = Level::ERROR.primary_title("oops").element(snippet);
            annotate_snippets::Renderer::plain().render(&[group])
        };
        assert!(
            render("x", "\x1b").contains('\x1b'),
            "labels are now normalized: see the TODO on `escape_lines`"
        );
        assert!(
            render("x\u{9b}", "").contains('\u{9b}'),
            "C1 controls are now replaced: see the TODO in `offset_preserving_lossy`"
        );
    }

    #[test]
    fn long_lines_are_cut() {
        let source = format!("<a>{}<b/>{}</a>", "x".repeat(5000), "y".repeat(5000));
        let d = Diagnostic::error("oops").primary(Span::new(5003, 5007), "here");
        assert_eq!(
            rendered(source.as_bytes(), &d),
            format!(
                "\
error: oops
 --> doc.xml:1:5004
  |
1 | ...{}<b/>{}...
  |    {} ^^^^ here",
                "x".repeat(60),
                "y".repeat(66),
                " ".repeat(59),
            )
        );
        let d = Diagnostic::error("oops")
            .secondary(Span::new(4990, 4991), "")
            .at(Span::new(5005, 5006))
            .at(Span::new(5003, 5004));
        let got = rendered(source.as_bytes(), &d);
        assert!(got.contains("doc.xml:1:5004\n"), "{got}");
    }

    #[test]
    fn distant_labels_on_a_line_are_shown_separately() {
        let x = "x".repeat(5000);
        let source = format!("{x}<a>{x}</b>{x}");
        let d = Diagnostic::error("oops")
            .at(Span::new(10003, 10007))
            .secondary(Span::new(5000, 5003), "start tag");
        let got = rendered(source.as_bytes(), &d);
        let positions: Vec<_> = got.lines().filter(|l| l.contains("doc.xml")).collect();
        assert_eq!(positions, [" --> doc.xml:1:10004", " ::: doc.xml:1:5001"]);
        assert!(got.lines().all(|l| l.chars().count() < 160), "{got}");
    }
}
