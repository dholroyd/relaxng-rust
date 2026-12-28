//! The errors that a validator reports.

use super::MAX_TEXT_BUFFER;
use super::explain;
use super::infoset::{self, NamespaceScope, QualifiedName, to_span};
use super::schema::{MAX_PATTERNS, Pat, PatId, PatternStore};
use crate::model::NameClass;
use crate::model::datatype::{DatatypeValues, Datatypes};
use crate::source::Span;
use foldhash::{HashSet, HashSetExt};
use std::fmt;

pub use crate::model::datatype::reason::{Comparison, LengthBound, Reason};
pub use crate::model::datatype::xsd::LengthUnit;

/// An error found while validating a document.
///
/// This borrows from the validator, so to keep an error for later, copy what is needed from it.
/// `Display` gives a one-line message, without the location.
#[derive(Clone, Copy, Debug)]
pub struct Error<'a> {
    span: Span,
    kind: ErrorKind<'a>,
}

impl<'a> Error<'a> {
    pub(crate) fn new(span: Span, kind: ErrorKind<'a>) -> Error<'a> {
        Error { span, kind }
    }

    /// The part of the document that the error is about, as byte offsets from its start.  This is
    /// empty for a problem found at a point between characters, such as at the end of the
    /// document.
    pub fn span(&self) -> Span {
        self.span
    }

    pub fn kind(&self) -> ErrorKind<'a> {
        self.kind
    }
}

impl fmt::Display for Error<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.kind.fmt(f)
    }
}

impl std::error::Error for Error<'_> {}

/// What is wrong, grouped by what it says about the document.
#[derive(Clone, Copy, Debug)]
pub enum ErrorKind<'a> {
    /// The document does not match the schema.
    Schema(Violation<'a>),
    /// The document is not well-formed XML, or misuses namespaces.
    Xml(XmlError<'a>),
    /// The document uses a feature of XML that this validator does not support.
    Unsupported(Unsupported<'a>),
    /// The document exceeds one of this validator's limits.
    Limit(Limit),
}

impl ErrorKind<'_> {
    pub(crate) fn rejection(&self) -> Rejection {
        match self {
            ErrorKind::Schema(_) => Rejection::Invalid,
            ErrorKind::Xml(_) => Rejection::NotWellFormed,
            ErrorKind::Unsupported(_) | ErrorKind::Limit(_) => Rejection::Undetermined,
        }
    }
}

impl fmt::Display for ErrorKind<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ErrorKind::Schema(e) => e.fmt(f),
            ErrorKind::Xml(e) => e.fmt(f),
            ErrorKind::Unsupported(e) => e.fmt(f),
            ErrorKind::Limit(e) => e.fmt(f),
        }
    }
}

/// Why a document was not accepted. The errors themselves have been passed to the sink.
///
/// Where a document has errors of several kinds, this is the first that applies, in the order
/// given here.
// `Ord` puts the one to keep first
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum Rejection {
    /// The document does not match the schema.
    Invalid,
    /// The document is not well-formed XML, or misuses namespaces.
    NotWellFormed,
    /// Validation stopped early, at something that this validator does not support or that
    /// exceeds one of its limits, having found nothing wrong before that.
    Undetermined,
}

impl fmt::Display for Rejection {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Rejection::Invalid => "document is not valid",
            Rejection::NotWellFormed => "document is not well-formed",
            Rejection::Undetermined => "document could not be fully checked",
        })
    }
}

impl std::error::Error for Rejection {}

/// How a document does not match the schema.
#[derive(Clone, Copy, Debug)]
#[non_exhaustive]
pub enum Violation<'a> {
    /// The schema does not allow something at the point where it appears.
    NotAllowed(NotAllowed<'a>),
    /// The schema allows text or an attribute, but not with this value.
    InvalidValue(InvalidValue<'a>),
}

impl<'a> Violation<'a> {
    /// The element that is not allowed or, for any other error, the one that it was found in.
    pub fn element(&self) -> NodeName<'a> {
        self.nodes().element
    }

    /// The attribute that is not allowed, or whose value is not valid. `None` if the error is
    /// about something else, including an attribute that is missing.
    pub fn attribute(&self) -> Option<NodeName<'a>> {
        self.nodes().attribute
    }

    fn nodes(&self) -> Nodes<'a> {
        match self {
            Violation::NotAllowed(e) => e.nodes,
            Violation::InvalidValue(e) => e.nodes,
        }
    }
}

/// What in the document a [`Violation`] is about.
#[derive(Clone, Copy)]
pub(crate) struct Nodes<'a> {
    pub(crate) element: NodeName<'a>,
    pub(crate) attribute: Option<NodeName<'a>>,
}

/// The name of an element or attribute in a document. `Display` gives it as written there, with
/// any prefix.
#[derive(Clone, Copy)]
pub struct NodeName<'a>(QualifiedName<'a>);

impl<'a> NodeName<'a> {
    /// `name` must be known to be valid.
    pub(crate) fn new(name: QualifiedName<'a>) -> NodeName<'a> {
        NodeName(name)
    }

    /// The namespace URI, or `None` if the name is not in a namespace.
    pub fn namespace(&self) -> Option<&'a str> {
        self.0.name.namespace_uri
    }

    pub fn prefix(&self) -> Option<&'a str> {
        self.0.prefix.map(|p| p.as_str())
    }

    pub fn local_name(&self) -> &'a str {
        self.0.name.local_name.as_str()
    }

    /// Where the name is, including any prefix. For an element, this is in its start tag.
    pub fn span(&self) -> Span {
        to_span(self.0.span)
    }
}

impl fmt::Display for NodeName<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if let Some(prefix) = self.prefix() {
            write!(f, "{prefix}:")?;
        }
        f.write_str(self.local_name())
    }
}

impl fmt::Debug for NodeName<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("NodeName")
            .field("namespace", &self.namespace())
            .field("prefix", &self.prefix())
            .field("local_name", &self.local_name())
            .field("span", &self.span())
            .finish()
    }
}

impl fmt::Display for Violation<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Violation::NotAllowed(e) => write!(f, "{} not expected here", e.event),
            Violation::InvalidValue(e) => match e.kind {
                ValueKind::Text => f.write_str("text content is not valid"),
                ValueKind::Attribute => f.write_str("attribute value is not valid"),
            },
        }
    }
}

/// See [`Violation::NotAllowed`].
#[derive(Clone, Copy)]
pub struct NotAllowed<'a> {
    pub(crate) nodes: Nodes<'a>,
    pub(crate) store: &'a PatternStore<'a>,
    pub(crate) event: Event,
    pub(crate) expected: PatId,
}

impl<'a> NotAllowed<'a> {
    pub fn event(&self) -> Event {
        self.event
    }

    /// What the schema would have allowed instead, in the order it appears in the schema.  Empty if
    /// nothing more is allowed.
    ///
    /// This is worked out on each call.
    pub fn expected(&self) -> Vec<Expected<'a>> {
        let mut c = Collector {
            store: self.store,
            seen: HashSet::new(),
            found: vec![],
        };
        c.collect(self.expected);
        c.found
    }
}

impl fmt::Debug for NotAllowed<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("NotAllowed")
            .field("event", &self.event)
            .finish_non_exhaustive()
    }
}

/// The part of a document that a schema does not allow.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Event {
    StartElement,
    Attribute,
    /// The end of a start tag, where a required attribute is missing.
    StartTagEnd,
    Text,
    /// The end of an element, where some required content is missing.
    EndElement,
}

impl fmt::Display for Event {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Event::StartElement => "element-start",
            Event::Attribute => "attribute",
            Event::Text => "text",
            Event::StartTagEnd | Event::EndElement => "element-end",
        })
    }
}

/// Something that a schema allows at some point in a document.
#[derive(Clone, Copy, Debug)]
#[non_exhaustive]
pub enum Expected<'a> {
    Element(&'a NameClass),
    Attribute(&'a NameClass),
    /// Any text
    Text,
    /// A value of a datatype
    Data(&'a Datatypes),
    /// One particular value
    Value(&'a DatatypeValues),
    /// A list of whitespace-separated values
    List,
}

/// Collects what a pattern allows first.
struct Collector<'a> {
    store: &'a PatternStore<'a>,
    seen: HashSet<PatId>,
    found: Vec<Expected<'a>>,
}

impl Collector<'_> {
    fn collect(&mut self, id: PatId) {
        // https://www.kohsuke.org/relaxng/implbook/Validation1.html#IDATGOO
        if !self.seen.insert(id) {
            return;
        }
        match self.store.patt(id) {
            Pat::Choice(p1, p2, _) | Pat::Interleave(p1, p2, _) => {
                self.collect(p1);
                self.collect(p2);
            }
            Pat::Group(p1, p2, _) => {
                self.collect(p1);
                if self.store.patt(p1).is_nullable() {
                    self.collect(p2);
                }
            }
            Pat::OneOrMore(p, _) | Pat::After(p, _, _) => self.collect(p),
            Pat::Empty | Pat::NotAllowed => {}
            Pat::Text => self.found.push(Expected::Text),
            Pat::Attribute(name, _) => {
                let name = self.store.name_class(name);
                self.found.push(Expected::Attribute(name));
            }
            Pat::Element(name, _) => {
                let name = self.store.name_class(name);
                self.found.push(Expected::Element(name));
            }
            Pat::Datatype(dt) | Pat::DatatypeExcept(dt, _) => {
                self.found.push(Expected::Data(self.store.datatype(dt)));
            }
            Pat::DatatypeValue(v) => {
                self.found
                    .push(Expected::Value(self.store.datatype_value(v)));
            }
            Pat::List(_) => self.found.push(Expected::List),
        }
    }
}

/// See [`Violation::InvalidValue`].
#[derive(Clone, Copy)]
pub struct InvalidValue<'a> {
    pub(crate) nodes: Nodes<'a>,
    pub(crate) store: &'a PatternStore<'a>,
    pub(crate) ns: &'a NamespaceScope<'a>,
    pub(crate) kind: ValueKind,
    pub(crate) value: &'a str,
    pub(crate) expected: PatId,
}

impl<'a> InvalidValue<'a> {
    pub fn kind(&self) -> ValueKind {
        self.kind
    }

    /// The value, with entity and character references expanded.
    pub fn value(&self) -> &'a str {
        self.value
    }

    /// Why the value is not valid: a reason for each alternative that the schema allows.  Empty if
    /// no reason can be given.
    ///
    /// This is worked out on each call.
    pub fn reasons(&self) -> Vec<Reason<'a>> {
        explain::value_reasons(self.store, self.ns, self.expected, self.value)
    }
}

impl fmt::Debug for InvalidValue<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("InvalidValue")
            .field("kind", &self.kind)
            .field("value", &self.value)
            .finish_non_exhaustive()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ValueKind {
    Text,
    Attribute,
}

/// How a document is not well-formed, or misuses namespaces.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum XmlError<'a> {
    /// The markup cannot be parsed.
    Syntax(SyntaxError),
    UndefinedNamespacePrefix {
        prefix: &'a str,
    },
    /// A declaration of a prefix with an empty URI, such as `xmlns:p=""`.
    EmptyNamespaceUri,
    /// A declaration of the prefix `xmlns`, or of `xml` with a URI other than its own.
    ReservedNamespacePrefix {
        prefix: &'static str,
    },
    /// A declaration of another prefix, or the default namespace, with the URI that belongs to
    /// `xml` or `xmlns`.
    ReservedNamespaceUri {
        uri: &'static str,
    },
    /// A reference to an entity that is not predefined, in a document without a DOCTYPE
    /// declaration. See also [`Unsupported::Entity`].
    UndefinedEntity {
        name: &'a str,
    },
    InvalidCharRef,
    /// A character that XML does not allow appears literally.
    IllegalChar {
        code_point: u32,
        within: Construct,
    },
    /// A character reference to a code point that XML does not allow, such as `&#0;`.
    IllegalCharRef {
        code_point: u32,
    },
    /// Not a valid XML name.
    InvalidName {
        construct: Construct,
    },
    DuplicateAttribute,
    /// An end tag whose name differs from that of the open element, or that closes no element.
    MismatchedEndTag {
        /// The name in the open element's start tag, if any element is open
        start: Option<Span>,
    },
    /// The document ends inside an element. The error's span is that of the name in the innermost
    /// open element's start tag.
    UnclosedElement,
    MissingRootElement,
    /// Something other than a comment, processing instruction or whitespace before or after the
    /// root element.
    OutsideRootElement {
        construct: Construct,
    },
    /// An XML declaration that is not at the very start of the document.
    MisplacedXmlDeclaration,
    /// A second DOCTYPE declaration. The spans of both run from `<!` to the end of the root
    /// element's name.
    DuplicateDoctype {
        first: Span,
    },
    /// A DOCTYPE declaration within or after the root element. The error's span runs from its `<!`
    /// to the end of the root element's name.
    MisplacedDoctype,
    InvalidUtf8 {
        within: Construct,
    },
}

impl fmt::Display for XmlError<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            XmlError::Syntax(e) => e.fmt(f),
            XmlError::UndefinedNamespacePrefix { prefix } => {
                write!(f, "The prefix \"{prefix}\" is not defined")
            }
            XmlError::EmptyNamespaceUri => {
                f.write_str("a namespace prefix cannot be declared with an empty URI")
            }
            XmlError::ReservedNamespacePrefix { prefix: "xml" } => {
                f.write_str("the prefix \"xml\" cannot be declared with a different URI")
            }
            XmlError::ReservedNamespacePrefix { prefix } => {
                write!(f, "the prefix \"{prefix}\" cannot be declared")
            }
            XmlError::ReservedNamespaceUri { uri } => {
                write!(
                    f,
                    "the reserved namespace \"{uri}\" cannot be the default or have another prefix"
                )
            }
            XmlError::UndefinedEntity { name } => write!(f, "The entity &{name}; is not defined"),
            XmlError::InvalidCharRef => f.write_str("invalid character reference"),
            XmlError::IllegalChar { code_point, within } => write!(
                f,
                "{within} contains U+{code_point:04X}, which is not a legal XML character"
            ),
            XmlError::IllegalCharRef { code_point } => write!(
                f,
                "character reference to U+{code_point:04X}, which is not a legal XML character"
            ),
            XmlError::InvalidName { construct } => {
                write!(f, "{construct} name is not a valid XML Name")
            }
            XmlError::DuplicateAttribute => f.write_str("duplicate attribute"),
            XmlError::MismatchedEndTag { start: Some(_) } => {
                f.write_str("end tag does not match the start tag")
            }
            XmlError::MismatchedEndTag { start: None } => {
                f.write_str("end tag has no matching start tag")
            }
            XmlError::UnclosedElement => f.write_str("element is not closed"),
            XmlError::MissingRootElement => f.write_str("document has no root element"),
            XmlError::OutsideRootElement { construct } => {
                write!(f, "{construct} not allowed outside the root element")
            }
            XmlError::MisplacedXmlDeclaration => {
                f.write_str("XML declaration is only allowed at the start of the document")
            }
            XmlError::DuplicateDoctype { .. } => {
                f.write_str("only one DOCTYPE declaration is allowed")
            }
            XmlError::MisplacedDoctype => {
                f.write_str("DOCTYPE declaration must come before the root element")
            }
            XmlError::InvalidUtf8 { within } => write!(f, "{within} contains invalid UTF-8"),
        }
    }
}

/// A part of an XML document.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum Construct {
    Element,
    Attribute,
    /// Markup that could not be read far enough to tell which it is.
    ElementOrAttribute,
    AttributeValue,
    NamespacePrefix,
    Text,
    /// An entity or character reference.
    Reference,
    CdataSection,
    Comment,
    ProcessingInstruction,
}

impl fmt::Display for Construct {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Construct::Element => "element",
            Construct::Attribute => "attribute",
            Construct::ElementOrAttribute => "element or attribute",
            Construct::AttributeValue => "attribute value",
            Construct::NamespacePrefix => "namespace prefix",
            Construct::Text => "text",
            Construct::Reference => "reference",
            Construct::CdataSection => "CDATA section",
            Construct::Comment => "comment",
            Construct::ProcessingInstruction => "processing instruction",
        })
    }
}

/// How the markup of a document cannot be parsed, as described by its `Display`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SyntaxError {
    message: &'static str,
    /// The byte found, to give after the message
    found: Option<u8>,
}

impl SyntaxError {
    /// Fails if `kind` is a limit of the parser, rather than a problem with the document.
    pub(crate) fn new(kind: xml_syntax_reader::ErrorKind) -> Result<SyntaxError, Limit> {
        use xml_syntax_reader::ErrorKind::*;
        let (message, found) = match kind {
            ExpectedName(b) => ("expected a name, found", Some(b)),
            ExpectedEquals(b) => ("expected '=' after attribute name, found", Some(b)),
            ExpectedQuote(b) => ("expected a quoted value, found", Some(b)),
            ExpectedClose(b) => ("expected '>', found", Some(b)),
            ExpectedKeyword(b) => ("unrecognised markup declaration: unexpected", Some(b)),
            UnexpectedEof => ("document ends inside unfinished markup", None),
            InvalidCharRef => ("invalid character reference", None),
            DoubleDashInComment => ("'--' is not allowed inside a comment", None),
            DoctypeMissingWhitespace => ("expected whitespace after 'DOCTYPE'", None),
            DoctypeMissingName => ("DOCTYPE declaration has no valid root element name", None),
            CdataEndInContent => ("']]>' is not allowed in text content", None),
            InvalidUtf8 => ("invalid UTF-8", None),
            MalformedXmlDeclaration => ("malformed XML declaration", None),
            ReservedPITarget => (
                "processing instruction target 'xml' (in any case) is reserved",
                None,
            ),
            DtdInvalidMarkup => ("unrecognised markup in DTD internal subset", None),
            DtdDeclMissingWhitespace => ("expected whitespace after DTD declaration keyword", None),
            DtdDeclMissingName => ("DTD declaration has no valid name", None),
            NameTooLong => return Err(Limit::NameTooLong),
            CharRefTooLong => return Err(Limit::CharRefTooLong),
            LiteralTooLong => return Err(Limit::LiteralTooLong),
            DtdParensTooDeep => return Err(Limit::DtdTooDeep),
        };
        Ok(SyntaxError { message, found })
    }
}

impl fmt::Display for SyntaxError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.message)?;
        match self.found {
            Some(b) => write!(f, " {}", describe_byte(b)),
            None => Ok(()),
        }
    }
}

fn describe_byte(b: u8) -> String {
    match b {
        b'!'..=b'~' => format!("'{}'", b as char),
        b' ' => "a space".to_string(),
        b'\t' => "a tab".to_string(),
        b'\n' | b'\r' => "a line break".to_string(),
        _ => format!("byte 0x{b:02X}"),
    }
}

/// A feature of XML that this validator does not support.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum Unsupported<'a> {
    /// A reference to an entity that is not predefined, in a document with a DOCTYPE declaration,
    /// which may define it: DTDs are not read.
    Entity { name: &'a str },
    /// The XML declaration names a version other than 1.x.
    XmlVersion { version: &'a str },
    /// The document is not in UTF-8. The error's span is that of the byte order mark or first
    /// character from which UTF-16 or UTF-32 was detected, or of the `<?xml` starting the XML
    /// declaration that names the encoding.
    Encoding { encoding: &'a str },
}

impl fmt::Display for Unsupported<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Unsupported::Entity { name } => {
                write!(f, "The entity &{name}; is not one of those supported")
            }
            Unsupported::XmlVersion { version } => write!(f, "unsupported XML version {version:?}"),
            Unsupported::Encoding { encoding } => write!(
                f,
                "unsupported encoding {encoding:?}; only UTF-8 is supported"
            ),
        }
    }
}

/// A limit that protects the validator from documents that would need too much memory or time.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum Limit {
    TooManyAttributes,
    /// The error's span is that of the attribute's name.
    AttributeValueTooLong,
    /// The error's span is that of the name of the first element beyond the limit.
    ElementTooDeep,
    /// Text that must be checked against a datatype is too long.
    TextTooLong,
    /// Validating the document needed more patterns, derived from the schema's own, than the
    /// validator can hold.
    TooManyPatterns,
    NameTooLong,
    /// The system or public identifier of a DOCTYPE or entity is too long.
    LiteralTooLong,
    CharRefTooLong,
    /// Parentheses are nested too deeply in a DTD.
    DtdTooDeep,
    /// A single XML construct, such as a tag, does not fit in the buffer that
    /// [`validate_reader`](super::validate_reader) reads into.
    BufferTooSmall {
        capacity: usize,
    },
}

impl fmt::Display for Limit {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Limit::TooManyAttributes => write!(
                f,
                "too many attributes on element (limit: {})",
                infoset::MAX_ATTRIBUTES
            ),
            Limit::AttributeValueTooLong => write!(
                f,
                "attribute value too long (limit: {} bytes)",
                infoset::MAX_ATTRIBUTE_VALUE
            ),
            Limit::ElementTooDeep => write!(
                f,
                "elements nested too deeply (limit: {})",
                infoset::MAX_ELEMENT_DEPTH
            ),
            Limit::TextTooLong => {
                write!(f, "text content too long (limit: {MAX_TEXT_BUFFER} bytes)")
            }
            Limit::TooManyPatterns => write!(
                f,
                "too many patterns derived while validating (limit: {MAX_PATTERNS})"
            ),
            Limit::NameTooLong => f.write_str("name too long (limit: 1000 bytes)"),
            Limit::LiteralTooLong => f.write_str("quoted literal too long (limit: 8192 bytes)"),
            Limit::CharRefTooLong => f.write_str("character reference too long"),
            Limit::DtdTooDeep => f.write_str("parentheses nested too deeply in DTD declaration"),
            Limit::BufferTooSmall { capacity } => write!(
                f,
                "XML construct larger than the {capacity}-byte read buffer"
            ),
        }
    }
}
