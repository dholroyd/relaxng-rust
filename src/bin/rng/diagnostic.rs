use crate::reason;
use codemap::CodeMap;
use codemap_diagnostic::{ColorConfig, Emitter, SpanStyle};
use relaxng::model::datatype::{Errors, relax, xsd};
use relaxng::model::{AnnotationNameError, RelaxError};
use relaxng::source::{SourceFile, SourceSpan, Sources, Span};
use relaxng::validator::{Error, ErrorKind, Expected, Limit, Unsupported, Violation, XmlError};

pub use codemap_diagnostic::Level;

pub struct Diagnostic {
    level: Level,
    message: String,
    labels: Vec<Label>,
}

struct Label {
    span: SourceSpan,
    text: Option<String>,
    style: SpanStyle,
}

impl Diagnostic {
    pub fn new(level: Level, message: impl Into<String>) -> Diagnostic {
        Diagnostic {
            level,
            message: message.into(),
            labels: vec![],
        }
    }

    pub fn at(self, span: SourceSpan) -> Diagnostic {
        self.label(span, None, SpanStyle::Primary)
    }

    pub fn primary(self, span: SourceSpan, text: impl Into<String>) -> Diagnostic {
        self.label(span, Some(text.into()), SpanStyle::Primary)
    }

    pub fn secondary(self, span: SourceSpan, text: impl Into<String>) -> Diagnostic {
        self.label(span, Some(text.into()), SpanStyle::Secondary)
    }

    fn label(mut self, span: SourceSpan, text: Option<String>, style: SpanStyle) -> Diagnostic {
        self.labels.push(Label { span, text, style });
        self
    }
}

/// Prints diagnostics about a schema.
pub struct Renderer<'a> {
    sources: &'a Sources,
    code_map: CodeMap,
    /// The location of each of the schema's files in `code_map`
    files: Vec<(&'a SourceFile, codemap::Span)>,
}

impl<'a> Renderer<'a> {
    pub fn new(sources: &'a Sources) -> Renderer<'a> {
        let mut code_map = CodeMap::new();
        let files = sources
            .files()
            .map(|f| {
                let added = code_map.add_file(f.name().to_string(), f.text().to_string());
                (f, added.span)
            })
            .collect();
        Renderer {
            sources,
            code_map,
            files,
        }
    }

    fn convert(&self, span: SourceSpan) -> codemap::Span {
        let (file, span) = self.sources.locate(span);
        let (_, added) = self
            .files
            .iter()
            .find(|(f, _)| std::ptr::eq(*f, file))
            .expect("span from another schema");
        added.subspan(span.start, span.end)
    }

    pub fn emit(&self, diagnostic: Diagnostic) {
        let spans = diagnostic
            .labels
            .into_iter()
            .map(|l| codemap_diagnostic::SpanLabel {
                span: self.convert(l.span),
                label: l.text,
                style: l.style,
            })
            .collect();
        emit(
            &self.code_map,
            &[codemap_diagnostic::Diagnostic {
                level: diagnostic.level,
                message: diagnostic.message,
                code: None,
                spans,
            }],
        );
    }
}

/// Prints an error found in the document `source`, called `name`.
pub fn emit_document_error(name: String, source: &[u8], err: &Error<'_>) {
    let mut code_map = CodeMap::new();
    let file = code_map.add_file(name, offset_preserving_lossy(source));
    emit(&code_map, &document_error(&file, err));
}

fn emit(code_map: &CodeMap, diagnostics: &[codemap_diagnostic::Diagnostic]) {
    Emitter::stderr(ColorConfig::Auto, Some(code_map)).emit(diagnostics);
}

/// Converts `source` to a string for display, replacing each byte that is not part of valid UTF-8
/// with `?`. Unlike [`String::from_utf8_lossy`], whose replacement character is longer than the
/// byte it replaces, this keeps every byte offset the same, so that error spans still fall on
/// the text they were found in.
fn offset_preserving_lossy(source: &[u8]) -> String {
    let mut text = String::with_capacity(source.len());
    for chunk in source.utf8_chunks() {
        text.push_str(chunk.valid());
        text.extend(std::iter::repeat_n('?', chunk.invalid().len()));
    }
    text
}

/// The error itself, followed by any help.
fn document_error(file: &codemap::File, err: &Error<'_>) -> Vec<codemap_diagnostic::Diagnostic> {
    let label = |span: Span, text: Option<&str>, style| {
        // The file may have changed since it was validated
        let len = file.source().len() as u64;
        let end = span.end.min(len);
        codemap_diagnostic::SpanLabel {
            span: file.span.subspan(span.start.min(end), end),
            label: text.map(str::to_string),
            style,
        }
    };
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
    let mut spans = vec![label(err.span(), text.as_deref(), SpanStyle::Primary)];
    spans.extend(secondary.map(|(span, text)| label(span, Some(text), SpanStyle::Secondary)));
    let mut diagnostics = vec![codemap_diagnostic::Diagnostic {
        level: Level::Error,
        message: err.to_string(),
        code: None,
        spans,
    }];
    diagnostics.extend(help.map(|message| codemap_diagnostic::Diagnostic {
        level: Level::Help,
        message,
        code: None,
        spans: vec![],
    }));
    diagnostics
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

pub fn schema_error(err: &RelaxError) -> Diagnostic {
    let d = Diagnostic::new(Level::Error, err.to_string());
    match err {
        RelaxError::IncludeError(span, err) => {
            let d = schema_error(err);
            let style = if d.labels.is_empty() {
                SpanStyle::Primary
            } else {
                SpanStyle::Secondary
            };
            d.label(*span, Some("as included here".to_string()), style)
        }
        RelaxError::Io(..) | RelaxError::SchemaTooLarge(..) => d,
        RelaxError::Parse(span, _)
        | RelaxError::XmlParse(span, _)
        | RelaxError::Input(span, _)
        | RelaxError::UndefinedNamespacePrefix { span, .. }
        | RelaxError::ReservedBinding { span, .. } => d.at(*span),
        RelaxError::ExceptNeedsParentheses(span) => {
            d.primary(*span, "Applies to a \"-\" expression")
        }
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

fn datatype_error(d: Diagnostic, err: &Errors) -> Diagnostic {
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
            | xsd::FacetError::InvalidValue(span, _) => Diagnostic::new(
                Level::Error,
                format!("Problematic facet for {type_name} type"),
            )
            .primary(*span, facet.to_string()),
        },
    }
}
