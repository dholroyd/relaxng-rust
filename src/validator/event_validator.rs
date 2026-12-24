//! Validates a document that the caller supplies as a series of events, rather than as XML text.

use super::error::XmlError;
use super::event::{self, Handler, Scope};
use super::infoset::MAX_ELEMENT_DEPTH;
use super::name::Name;
use super::nameclass::NameCheck;
use super::{
    Construct, Engine, Error, ErrorKind, Events, Limit, LimitReached, Rejection, Schema, Sink,
};
use crate::source::Span;
use crate::xml_whitespace::is_all_xml_whitespace;
use std::borrow::Cow;
use std::ops::Range;

const XML_NAMESPACE: &str = "http://www.w3.org/XML/1998/namespace";

/// The namespace declarations in scope at some element, for resolving any prefix that appears in
/// the value of an attribute or the text of an element.
pub trait NamespaceContext {
    /// The namespace URI bound to `prefix`, which is never empty or `xml`.
    fn lookup_prefix(&self, prefix: &str) -> Option<&str>;

    /// The default namespace URI. `None` and the empty string both mean that there is none.
    fn default_namespace(&self) -> Option<&str>;
}

/// The name of an element or attribute.
#[derive(Clone, Copy, Debug)]
pub struct QualifiedName<'a> {
    prefix: Option<&'a str>,
    namespace: Option<&'a str>,
    local_name: &'a str,
    span: Span,
}

impl<'a> QualifiedName<'a> {
    /// `None` and the empty string both mean that the name is not in a namespace.
    pub fn new(namespace: Option<&'a str>, local_name: &'a str, span: Span) -> QualifiedName<'a> {
        QualifiedName {
            prefix: None,
            namespace: namespace.filter(|uri| !uri.is_empty()),
            local_name,
            span,
        }
    }

    /// Adds the prefix that the name was written with, if any, which is only used to describe
    /// errors.
    pub fn with_prefix(self, prefix: Option<&'a str>) -> QualifiedName<'a> {
        QualifiedName { prefix, ..self }
    }

    fn to_event(self) -> event::QualifiedName<'a> {
        event::QualifiedName {
            prefix: self.prefix.map(|p| Name::new(p.as_bytes())),
            name: event::ExpandedName {
                namespace_uri: self.namespace,
                local_name: Name::new(self.local_name.as_bytes()),
            },
            span: self.span,
        }
    }
}

/// An attribute of an element that is passed to [`EventValidator::start_element`].
#[derive(Clone, Debug)]
pub struct Attribute<'a> {
    name: QualifiedName<'a>,
    value: Cow<'a, str>,
    value_span: Span,
}

impl<'a> Attribute<'a> {
    /// `value` must have any references expanded.
    pub fn new(
        name: QualifiedName<'a>,
        value: impl Into<Cow<'a, str>>,
        value_span: Span,
    ) -> Attribute<'a> {
        Attribute {
            name,
            value: value.into(),
            value_span,
        }
    }
}

/// Validates documents against a schema, given the events of each document in order.
///
/// Use this for a document that is not XML text, or that something else has already parsed;
/// otherwise [`Validator`](super::Validator) is simpler and faster. The `validate_roxmltree`
/// example validates a tree this way.
///
/// ```
/// # use relaxng::model::{Compiler, Files, Syntax};
/// # use std::{io, path::Path};
/// # struct Source;
/// # impl Files for Source {
/// #     fn load(&self, _: &Path) -> io::Result<String> {
/// #         Ok("start = element count { attribute unit { text }, xsd:integer }".to_string())
/// #     }
/// # }
/// # let compiled = Compiler::new(Source, Syntax::Compact).compile(Path::new("")).ok().unwrap();
/// # let schema = relaxng::validator::Schema::new(&compiled.model).unwrap();
/// use relaxng::source::Span;
/// use relaxng::validator::{Attribute, EventValidator, NamespaceContext, QualifiedName, Rejection};
///
/// struct NoNamespaces;
///
/// impl NamespaceContext for NoNamespaces {
///     fn lookup_prefix(&self, _prefix: &str) -> Option<&str> {
///         None
///     }
///     fn default_namespace(&self) -> Option<&str> {
///         None
///     }
/// }
///
/// // There is no text for spans to refer to here, so number the events instead
/// let at = |n| Span::new(n, n);
/// let mut validate = |count: String| {
///     let mut v = EventValidator::new(&schema);
///     let mut errors = vec![];
///     let mut sink = |e: relaxng::validator::Error<'_>| errors.push(e.span().start);
///     let name = QualifiedName::new(None, "count", at(0));
///     let unit = Attribute::new(QualifiedName::new(None, "unit", at(1)), "kg", at(1));
///     v.start_element(&NoNamespaces, name, [unit], at(0), &mut sink)?;
///     v.text(&count, at(2), &mut sink)?;
///     v.end_element(&NoNamespaces, at(3), &mut sink)?;
///     Ok::<_, Rejection>((v.finish(sink), errors))
/// };
/// assert_eq!(validate(42.to_string()), Ok((Ok(()), vec![])));
/// assert_eq!(validate("lots".to_string()), Ok((Err(Rejection::Invalid), vec![2])));
/// ```
///
/// Spans are only used to say where errors are, so may count anything that is useful to the
/// caller, if there is no text for them to be byte offsets into.
///
/// Each method returns `Err` if validation of the document has stopped after an error it cannot
/// recover from, so that further events would be ignored. Errors that validation recovers from
/// are only passed to the sink; to stop at those, check [`Self::rejection`].
///
/// The caller is responsible for checking that the input is well-formed, as this API
/// only checks for validity vs. the schema, not well-formedness:
///  - no element has two attributes with the same name
///  - names are valid XML names, if they need to be: any other name is still matched against the
///    schema, where only a wildcard can allow it
///  - text holds only the characters XML allows
///
pub struct EventValidator<'s> {
    engine: Engine<'s>,
    open: OpenElements,
    /// Whether there has been text since the last start or end of an element.
    in_text: bool,
    root_closed: bool,
    stopped: bool,
}

impl<'s> EventValidator<'s> {
    pub fn new(schema: &'s Schema) -> EventValidator<'s> {
        EventValidator {
            engine: Engine::with_name_check(schema, NameCheck::None),
            open: OpenElements::default(),
            in_text: false,
            root_closed: false,
            stopped: false,
        }
    }

    /// The start of an element. `ns` must include the element's own declarations, which must not
    /// be among `attributes`. `tag_end` is where to report that an attribute is missing.
    pub fn start_element<'a>(
        &mut self,
        ns: &dyn NamespaceContext,
        name: QualifiedName<'a>,
        attributes: impl IntoIterator<Item = Attribute<'a>>,
        tag_end: Span,
        mut sink: impl FnMut(Error<'_>),
    ) -> Result<(), Rejection> {
        self.check_stopped()?;
        if self.root_closed {
            let construct = Construct::Element;
            let kind = ErrorKind::Xml(XmlError::OutsideRootElement { construct });
            return self.stop(name.span, kind, &mut sink);
        }
        if self.open.elements.len() >= MAX_ELEMENT_DEPTH {
            return self.stop(
                name.span,
                ErrorKind::Limit(Limit::ElementTooDeep),
                &mut sink,
            );
        }
        self.end_text(ns, &mut sink)?;
        self.open.push(name);
        let element = event::StartElement {
            name: name.to_event().name,
            name_span: name.span,
            close_span: tag_end,
            empty: false,
            attributes: attributes.into_iter().map(|a| {
                let name = a.name.to_event();
                event::Attribute {
                    prefix: name.prefix,
                    name: name.name,
                    name_span: name.span,
                    value_span: a.value_span,
                    value: a.value,
                }
            }),
        };
        self.with_events(ns, &mut sink, |events, scope| {
            events.start_element(scope, element)
        })
    }

    /// Text in the current element, with any references expanded. Adjacent text may be split
    /// between calls in any way.
    pub fn text(
        &mut self,
        text: &str,
        span: Span,
        mut sink: impl FnMut(Error<'_>),
    ) -> Result<(), Rejection> {
        self.check_stopped()?;
        // To the engine, any text at all means that the element is not empty
        if text.is_empty() {
            return Ok(());
        }
        if self.open.elements.is_empty() {
            if is_all_xml_whitespace(text.as_bytes()) {
                return Ok(());
            }
            let construct = Construct::Text;
            let kind = ErrorKind::Xml(XmlError::OutsideRootElement { construct });
            return self.stop(span, kind, &mut sink);
        }
        self.in_text = true;
        let mut events = Events {
            engine: &mut self.engine,
            sink: &mut sink,
        };
        let result = events.text(text, span);
        self.stop_on_limit(result, &mut sink)
    }

    /// The end of the current element. `ns` must be the same as for its start.
    pub fn end_element(
        &mut self,
        ns: &dyn NamespaceContext,
        span: Span,
        mut sink: impl FnMut(Error<'_>),
    ) -> Result<(), Rejection> {
        self.check_stopped()?;
        if self.open.elements.is_empty() {
            let kind = ErrorKind::Xml(XmlError::MismatchedEndTag { start: None });
            return self.stop(span, kind, &mut sink);
        }
        self.end_text(ns, &mut sink)?;
        self.with_events(ns, &mut sink, |events, scope| {
            events.end_element(scope, span)
        })?;
        self.open.pop();
        self.root_closed = self.open.elements.is_empty();
        Ok(())
    }

    /// The end of the document. Returns the outcome of validating the whole document, after which
    /// the validator is ready for a new one.
    pub fn finish(&mut self, mut sink: impl FnMut(Error<'_>)) -> Result<(), Rejection> {
        if !self.stopped {
            if let Some(element) = self.open.elements.last() {
                let kind = ErrorKind::Xml(XmlError::UnclosedElement);
                let _ = self.stop(element.span, kind, &mut sink);
            } else if !self.root_closed {
                let kind = ErrorKind::Xml(XmlError::MissingRootElement);
                let _ = self.stop(Span::new(0, 0), kind, &mut sink);
            }
        }
        let outcome = self.rejection().map_or(Ok(()), Err);
        self.reset();
        outcome
    }

    /// Why the current document will not be accepted, if an error has been found in it so far.
    pub fn rejection(&self) -> Option<Rejection> {
        self.engine.rejection
    }

    /// Abandons the current document, ready to validate a new one from its start. Only needed
    /// when stopping before [`Self::finish`].
    pub fn reset(&mut self) {
        self.engine.reset();
        self.open.clear();
        self.in_text = false;
        self.root_closed = false;
        self.stopped = false;
    }

    fn check_stopped(&self) -> Result<(), Rejection> {
        match self.rejection() {
            Some(rejection) if self.stopped => Err(rejection),
            _ => Ok(()),
        }
    }

    /// Ends any run of text, before the element that it is in is no longer the innermost.
    fn end_text(
        &mut self,
        ns: &dyn NamespaceContext,
        sink: &mut Sink<'_>,
    ) -> Result<(), Rejection> {
        if !std::mem::take(&mut self.in_text) {
            return Ok(());
        }
        self.with_events(ns, sink, |events, scope| events.end_text(scope))
    }

    fn with_events(
        &mut self,
        ns: &dyn NamespaceContext,
        sink: &mut Sink<'_>,
        f: impl FnOnce(&mut Events<'_, 's>, &dyn Scope) -> Result<(), LimitReached>,
    ) -> Result<(), Rejection> {
        let scope = Position {
            open: &self.open,
            ns,
        };
        let mut events = Events {
            engine: &mut self.engine,
            sink: &mut *sink,
        };
        let result = f(&mut events, &scope);
        self.stop_on_limit(result, sink)
    }

    fn stop_on_limit(
        &mut self,
        result: Result<(), LimitReached>,
        sink: &mut Sink<'_>,
    ) -> Result<(), Rejection> {
        result.or_else(|e| self.stop(e.span, ErrorKind::Limit(e.limit), sink))
    }

    /// Stops validation at an error it cannot recover from, always returning `Err`.
    fn stop(
        &mut self,
        span: Span,
        kind: ErrorKind<'_>,
        sink: &mut Sink<'_>,
    ) -> Result<(), Rejection> {
        self.stopped = true;
        self.engine.fail(Error::new(span, kind), sink);
        self.check_stopped()
    }
}

/// The names of the open elements.
#[derive(Default)]
struct OpenElements {
    /// The text of all the names, which the ranges in `elements` index
    text: String,
    elements: Vec<OpenElement>,
}

struct OpenElement {
    prefix: Option<Range<usize>>,
    namespace: Option<Range<usize>>,
    local_name: Range<usize>,
    span: Span,
    /// The length of `OpenElements::text` without this element
    outer_len: usize,
}

impl OpenElements {
    fn push(&mut self, name: QualifiedName<'_>) {
        let outer_len = self.text.len();
        let mut add = |s: &str| {
            let start = self.text.len();
            self.text.push_str(s);
            start..self.text.len()
        };
        self.elements.push(OpenElement {
            prefix: name.prefix.map(&mut add),
            namespace: name.namespace.map(&mut add),
            local_name: add(name.local_name),
            span: name.span,
            outer_len,
        });
    }

    fn pop(&mut self) {
        if let Some(element) = self.elements.pop() {
            self.text.truncate(element.outer_len);
        }
    }

    fn clear(&mut self) {
        self.text.clear();
        self.elements.clear();
    }

    fn name(&self, index: usize) -> event::QualifiedName<'_> {
        let element = &self.elements[index];
        let text = |range: &Range<usize>| &self.text[range.clone()];
        QualifiedName {
            prefix: element.prefix.as_ref().map(text),
            namespace: element.namespace.as_ref().map(text),
            local_name: text(&element.local_name),
            span: element.span,
        }
        .to_event()
    }
}

struct Position<'a> {
    open: &'a OpenElements,
    ns: &'a dyn NamespaceContext,
}

impl Scope for Position<'_> {
    fn element(&self) -> event::QualifiedName<'_> {
        self.open.name(self.open.elements.len() - 1)
    }

    fn parent_element(&self) -> event::QualifiedName<'_> {
        self.open.name(self.open.elements.len() - 2)
    }

    fn lookup_prefix(&self, prefix: &str) -> Option<&str> {
        match prefix {
            "" => None,
            "xml" => Some(XML_NAMESPACE),
            _ => self.ns.lookup_prefix(prefix),
        }
    }

    fn default_namespace(&self) -> Option<&str> {
        self.ns.default_namespace().filter(|uri| !uri.is_empty())
    }
}
