//! Builds the XML-with-Namespaces view of a document from the token events of
//! `xml-syntax-reader`: resolves namespace prefixes, expands character references and the
//! predefined entities, assembles attribute values, and applies the well-formedness checks that
//! the tokenizer leaves to its caller. The results are delivered to a [`Handler`].
//!
//! The DOCTYPE declaration is skipped, so entities declared in a DTD are not supported.
//!
//! Only UTF-8 documents are supported (US-ASCII being a subset of it). A document in another
//! encoding, whether detected from its first bytes or named in its XML declaration, is rejected
//! with [`Unsupported::Encoding`] rather than misread. A UTF-8 byte order mark is skipped.
//!
//! Nothing here knows about RELAX NG.

mod name;

pub(crate) use name::{Name, NameTable};

use super::error::{Construct, ErrorKind, Limit, SyntaxError, Unsupported, XmlError};
use crate::source;
use crate::xml_whitespace::is_all_xml_whitespace;
use std::collections::HashMap;
use std::hash::{BuildHasher, RandomState};
use xml_syntax_reader::{Encoding, ParseError, QName, Span, Visitor};

const XML_NAMESPACE: &str = "http://www.w3.org/XML/1998/namespace";
const XMLNS_NAMESPACE: &str = "http://www.w3.org/2000/xmlns/";
pub(crate) const MAX_ATTRIBUTES: usize = 256;
pub(crate) const MAX_ATTRIBUTE_VALUE: usize = 1024 * 1024;
/// The deepest element nesting accepted.  Each open element adds to the
/// validator's pattern table, so this prevents deep documents exhausting it.
pub(crate) const MAX_ELEMENT_DEPTH: usize = 1024;

/// The document is not well-formed, or could not be read.
#[derive(Debug)]
pub(crate) struct Error {
    pub(crate) span: source::Span,
    kind: InfosetError,
}

/// The contents of an [`ErrorKind`], owning any text that comes from the parser's buffers.
#[derive(Debug)]
enum InfosetError {
    Xml(XmlError<'static>),
    Limit(Limit),
    UndefinedNamespacePrefix(String),
    UndefinedEntity {
        name: String,
        /// Whether there is a DOCTYPE declaration, which may define the entity
        doctype: bool,
    },
    UnsupportedXmlVersion(String),
    UnsupportedEncoding(String),
}

impl Error {
    fn new(span: Span, kind: InfosetError) -> Error {
        Error {
            span: to_span(span),
            kind,
        }
    }

    fn xml(span: Span, e: XmlError<'static>) -> Error {
        Error::new(span, InfosetError::Xml(e))
    }

    fn limit(span: Span, limit: Limit) -> Error {
        Error::new(span, InfosetError::Limit(limit))
    }

    pub(crate) fn kind(&self) -> ErrorKind<'_> {
        match &self.kind {
            InfosetError::Xml(e) => ErrorKind::Xml(*e),
            InfosetError::Limit(limit) => ErrorKind::Limit(*limit),
            InfosetError::UndefinedNamespacePrefix(prefix) => {
                ErrorKind::Xml(XmlError::UndefinedNamespacePrefix { prefix })
            }
            InfosetError::UndefinedEntity {
                name,
                doctype: false,
            } => ErrorKind::Xml(XmlError::UndefinedEntity { name }),
            InfosetError::UndefinedEntity {
                name,
                doctype: true,
            } => ErrorKind::Unsupported(Unsupported::Entity { name }),
            InfosetError::UnsupportedXmlVersion(version) => {
                ErrorKind::Unsupported(Unsupported::XmlVersion { version })
            }
            InfosetError::UnsupportedEncoding(encoding) => {
                ErrorKind::Unsupported(Unsupported::Encoding { encoding })
            }
        }
    }
}

impl<E> From<Error> for Failure<E> {
    fn from(e: Error) -> Self {
        Failure::Infoset(e)
    }
}

pub(crate) fn to_span(span: Span) -> source::Span {
    source::Span::new(span.start, span.end)
}

/// Why parsing stopped.
pub(crate) enum Failure<E> {
    /// The document is not well-formed, or could not be read.
    Infoset(Error),
    /// A [`Handler`] callback returned an error.
    Handler(E),
}

/// An element or attribute name with its prefix resolved.
#[derive(Clone, Copy)]
pub(crate) struct ExpandedName<'a> {
    /// `None` when the name is in no namespace.
    pub(crate) namespace_uri: Option<&'a str>,
    pub(crate) local_name: Name<'a>,
}

/// A name as it appears in the document.
#[derive(Clone, Copy)]
pub(crate) struct QualifiedName<'a> {
    pub(crate) prefix: Option<Name<'a>>,
    pub(crate) name: ExpandedName<'a>,
    pub(crate) span: Span,
}

/// A complete start tag (or empty-element tag), with every attribute's value assembled and every
/// prefix resolved.
pub(crate) struct StartElement<'a> {
    pub(crate) name: ExpandedName<'a>,
    pub(crate) name_span: Span,
    /// The span of the `>` or `/>` that closed the tag.
    pub(crate) close_span: Span,
    /// True for an empty-element tag (`<a/>`), which is the whole element: no `end_element`
    /// follows.
    pub(crate) empty: bool,
    attrs: &'a [Attr],
    arena: &'a TagArena,
    stack: &'a ElementStack,
}

impl<'a> StartElement<'a> {
    /// The element's attributes in document order, excluding namespace declarations.
    pub(crate) fn attributes(&self) -> impl Iterator<Item = Attribute<'a>> {
        let (arena, stack) = (self.arena, self.stack);
        self.attrs.iter().map(move |a| Attribute {
            prefix: a.prefix.map(|r| Name::new(arena.get_name(r))),
            name: ExpandedName {
                namespace_uri: stack.namespace_uri(a.namespace),
                local_name: Name::new(arena.get_name(a.local)),
            },
            name_span: a.name_span,
            value_span: a.value_span,
            value: arena.get_value(a.value),
        })
    }
}

pub(crate) struct Attribute<'a> {
    pub(crate) prefix: Option<Name<'a>>,
    pub(crate) name: ExpandedName<'a>,
    pub(crate) name_span: Span,
    pub(crate) value_span: Span,
    /// The value with entity and character references expanded.
    pub(crate) value: &'a str,
}

impl<'a> Attribute<'a> {
    pub(crate) fn qualified_name(&self) -> QualifiedName<'a> {
        QualifiedName {
            prefix: self.prefix,
            name: self.name,
            span: self.name_span,
        }
    }
}

/// The namespace declarations in scope at the current point in the document.
pub(crate) struct NamespaceScope<'a> {
    stack: &'a ElementStack,
}

impl<'a> NamespaceScope<'a> {
    /// The name of the element that this is the scope of.
    pub(crate) fn element(&self) -> QualifiedName<'a> {
        self.stack.element_name(self.stack.scopes.len() - 1)
    }

    /// The name of the parent of [`Self::element`], which must not be the root.
    pub(crate) fn parent_element(&self) -> QualifiedName<'a> {
        self.stack.element_name(self.stack.scopes.len() - 2)
    }

    /// The namespace URI bound to `prefix`, including the predeclared `xml` prefix. The empty
    /// prefix is never bound; see [`Self::default_namespace`].
    pub(crate) fn lookup_prefix(&self, prefix: &str) -> Option<&'a str> {
        if prefix.is_empty() {
            return None;
        }
        self.stack
            .lookup_prefix(prefix.as_bytes())
            .and_then(|ns| self.stack.namespace_uri(ns))
    }

    /// The default namespace URI, or `None` if there is none, including where it has been
    /// undeclared with `xmlns=""`.
    pub(crate) fn default_namespace(&self) -> Option<&'a str> {
        self.stack
            .default_ns
            .map(|i| {
                self.stack.ns_declarations[i as usize]
                    .namespace_uri
                    .as_str()
            })
            .filter(|uri| !uri.is_empty())
    }
}

/// Receives the events of a document.
///
/// Character data arrives in pieces through [`Handler::text`]. A run of adjacent pieces,
/// including any split up by comments or processing instructions, ends with a call to
/// [`Handler::end_text`] before the next element event, while the namespace scope is still the
/// one the text appeared in.
pub(crate) trait Handler {
    type Error;

    fn start_element(
        &mut self,
        ns: &NamespaceScope<'_>,
        element: &StartElement<'_>,
    ) -> Result<(), Self::Error>;

    /// The end tag of an element. `span` is that of the end tag's name. Not called for an
    /// empty-element tag, which [`Self::start_element`] receives whole.
    fn end_element(&mut self, ns: &NamespaceScope<'_>, span: Span) -> Result<(), Self::Error>;

    /// A piece of character data, already checked to be UTF-8, with references expanded.
    fn text(&mut self, ns: &NamespaceScope<'_>, text: &str, span: Span) -> Result<(), Self::Error>;

    fn end_text(&mut self, ns: &NamespaceScope<'_>) -> Result<(), Self::Error> {
        let _ = ns;
        Ok(())
    }
}

/// Parses a document supplied by the caller one buffer at a time, mirroring
/// [`xml_syntax_reader::Reader::parse`]: each call passes on the events of as much of the buffer
/// as can be tokenized, and returns how many bytes that was. The caller must pass the unconsumed
/// remainder again, at the front of the next buffer.
///
/// After an error or the final buffer, the parser must be reset before it is used again.
pub(crate) struct PushParser {
    reader: xml_syntax_reader::Reader,
    state: State,
    /// The stream offset of the first byte not yet consumed.
    offset: u64,
    /// Whether the first bytes of the document have been checked for its encoding.
    encoding_checked: bool,
}

/// How many bytes [`xml_syntax_reader::probe_encoding`] needs to tell every byte order mark and
/// UTF-16/UTF-32 pattern apart. Given fewer, it can mistake the start of a UTF-32LE byte order
/// mark for a UTF-16LE one, or miss a UTF-8 one.
const ENCODING_PROBE_LEN: usize = 4;

impl PushParser {
    pub(crate) fn new() -> Self {
        PushParser {
            reader: xml_syntax_reader::Reader::new(),
            state: State::new(),
            offset: 0,
            encoding_checked: false,
        }
    }

    /// Returns to the start of a new document, abandoning any document in progress.
    pub(crate) fn reset(&mut self) {
        self.reader.reset();
        self.state.reset();
        self.offset = 0;
        self.encoding_checked = false;
    }

    /// The offset in the document of the first byte not yet consumed.
    pub(crate) fn offset(&self) -> u64 {
        self.offset
    }

    /// Parses as much of `buf` as possible, returning the number of bytes consumed.
    pub(crate) fn feed<H: Handler>(
        &mut self,
        buf: &[u8],
        handler: &mut H,
    ) -> Result<usize, Failure<H::Error>> {
        self.parse(buf, false, handler)
    }

    /// Parses the final buffer of the document, reporting any construct it leaves unfinished.
    pub(crate) fn finish<H: Handler>(
        &mut self,
        buf: &[u8],
        handler: &mut H,
    ) -> Result<(), Failure<H::Error>> {
        self.parse(buf, true, handler).map(|_| ())
    }

    fn parse<H: Handler>(
        &mut self,
        buf: &[u8],
        is_final: bool,
        handler: &mut H,
    ) -> Result<usize, Failure<H::Error>> {
        let mut skipped = 0;
        if !self.encoding_checked {
            if buf.len() < ENCODING_PROBE_LEN && !is_final {
                return Ok(0);
            }
            skipped = check_initial_encoding(buf)?;
            self.encoding_checked = true;
            self.state.doc_start = skipped as u64;
        }
        if is_final {
            self.state.input_end = self.offset + buf.len() as u64;
        }
        let mut driver = Driver::new(&mut self.state, handler);
        let consumed = self
            .reader
            .parse(
                &buf[skipped..],
                self.offset + skipped as u64,
                is_final,
                &mut driver,
            )
            .map_err(map_parse_error)?;
        let consumed = skipped + consumed as usize;
        self.offset += consumed as u64;
        Ok(consumed)
    }
}

fn check_initial_encoding<E>(buf: &[u8]) -> Result<usize, Failure<E>> {
    // TODO: assumes the first buffer holds the whole XML declaration
    let probe = xml_syntax_reader::probe_encoding(buf);
    let (encoding, unit_len) = match probe.encoding {
        Encoding::Utf16Le => ("UTF-16LE", 2),
        Encoding::Utf16Be => ("UTF-16BE", 2),
        Encoding::Utf32Le => ("UTF-32LE", 4),
        Encoding::Utf32Be => ("UTF-32BE", 4),
        Encoding::Utf8 | Encoding::Declared(_) | Encoding::Unknown => {
            // A byte order mark ends the probe before it reads the declaration, so look
            // again past one
            let bom_length = probe.bom_length;
            check_declared_encoding(&buf[bom_length..], bom_length as u64)?;
            return Ok(bom_length);
        }
    };
    Err(Error::new(
        Span::new(0, unit_len),
        InfosetError::UnsupportedEncoding(encoding.to_string()),
    )
    .into())
}

fn check_declared_encoding<E>(buf: &[u8], offset: u64) -> Result<(), Failure<E>> {
    match xml_syntax_reader::probe_encoding(buf).encoding {
        Encoding::Declared(name) if !is_supported_encoding(name.as_bytes()) => {
            // `probe_encoding` does not say where the declaration ends, only that it starts with
            // `<?xml`
            let span = Span::new(offset, offset + b"<?xml".len() as u64);
            let name = String::from_utf8_lossy(name.as_bytes()).into_owned();
            Err(Error::new(span, InfosetError::UnsupportedEncoding(name)).into())
        }
        _ => Ok(()),
    }
}

fn is_supported_encoding(name: &[u8]) -> bool {
    const SUPPORTED: [&[u8]; 3] = [b"UTF-8", b"US-ASCII", b"ASCII"];
    SUPPORTED.iter().any(|s| name.eq_ignore_ascii_case(s))
}

fn map_parse_error<E>(e: ParseError<Failure<E>>) -> Failure<E> {
    match e {
        ParseError::Visitor(f) => f,
        ParseError::Xml(e) => Failure::Infoset(map_xml_error(e)),
    }
}

fn map_xml_error(e: xml_syntax_reader::Error) -> Error {
    use xml_syntax_reader::ErrorKind::*;
    let len = match e.kind {
        // Only ASCII, so that the span can't end inside a multi-byte character
        ExpectedEquals(b) | ExpectedQuote(b) | ExpectedClose(b) | ExpectedKeyword(b)
            if b.is_ascii() =>
        {
            1
        }
        DoubleDashInComment => 2,
        CdataEndInContent => 3,
        _ => 0,
    };
    let span = Span::new(e.offset, e.offset + len);
    // The tokenizer found a character that can't start a name
    if let ExpectedName(_) = e.kind {
        let construct = Construct::ElementOrAttribute;
        return Error::xml(span, XmlError::InvalidName { construct });
    }
    match SyntaxError::new(e.kind) {
        Ok(e) => Error::xml(span, XmlError::Syntax(e)),
        Err(limit) => Error::limit(span, limit),
    }
}

/// Arena for attribute names and values within a single start tag. All data is appended to one
/// `Vec<u8>` and referenced by `(start, len)` ranges. Reset once the start tag has been handled.
struct TagArena {
    buf: Vec<u8>,
}

impl Default for TagArena {
    fn default() -> Self {
        TagArena {
            buf: Vec::with_capacity(512),
        }
    }
}

/// Range into a name buffer for a short name (max 65535 bytes).
type NameRange = (u32, u16);
/// Range into the `TagArena` for an attribute value (may be longer).
type ValueRange = (u32, u32);

fn push_name(buf: &mut Vec<u8>, name: &[u8]) -> NameRange {
    let start = buf.len() as u32;
    buf.extend_from_slice(name);
    (start, name.len() as u16)
}

fn get_name(buf: &[u8], range: NameRange) -> &[u8] {
    let start = range.0 as usize;
    let end = start + range.1 as usize;
    &buf[start..end]
}

impl TagArena {
    /// Append bytes and return a name-sized range.
    fn push_name(&mut self, name: &[u8]) -> NameRange {
        push_name(&mut self.buf, name)
    }

    /// Mark the start of an attribute value being accumulated.
    fn begin_value(&self) -> u32 {
        self.buf.len() as u32
    }

    /// Append bytes to the attribute value that began at `start`, unless that would make the
    /// value longer than [`MAX_ATTRIBUTE_VALUE`].
    fn push_value(&mut self, start: u32, data: &[u8]) -> Result<(), ()> {
        if self.buf.len() - start as usize + data.len() > MAX_ATTRIBUTE_VALUE {
            return Err(());
        }
        self.buf.extend_from_slice(data);
        Ok(())
    }

    /// Finish an attribute value and return its range.
    fn finish_value(&self, start: u32) -> ValueRange {
        (start, self.buf.len() as u32)
    }

    /// Get the raw bytes for a name range.
    fn get_name(&self, range: NameRange) -> &[u8] {
        get_name(&self.buf, range)
    }

    /// Get a `&str` for a value range. Infallible by construction: every
    /// `push_value` call site contributes valid UTF-8 (validated at the
    /// `attribute_value` visitor boundary, or produced by `c.encode_utf8` /
    /// a `&str` source). Concatenation of valid UTF-8 is valid UTF-8.
    fn get_value(&self, range: ValueRange) -> &str {
        let start = range.0 as usize;
        let end = range.1 as usize;
        let bytes = &self.buf[start..end];
        debug_assert!(
            std::str::from_utf8(bytes).is_ok(),
            "TagArena value invariant violated"
        );
        std::str::from_utf8(bytes).expect("TagArena values are valid UTF-8 by construction")
    }

    fn clear(&mut self) {
        self.buf.clear();
    }
}

/// The namespace a name was resolved to.
#[derive(Clone, Copy)]
enum NsRef {
    None,
    Xml,
    /// Index into `ElementStack::ns_declarations`.
    Decl(u32),
}

/// Attribute with name and value stored as ranges into the `TagArena`.
struct Attr {
    prefix: Option<NameRange>,
    local: NameRange,
    name_span: Span,
    value_span: Span,
    value: ValueRange,
    /// Resolved once the whole start tag has been read.
    namespace: NsRef,
}

/// A namespace prefix→URI binding in the flat declaration stack.
struct NsDecl {
    prefix: String,
    namespace_uri: String,
    /// Hash of `namespace_uri`, by `ElementStack::uri_hasher`.
    uri_hash: u64,
    /// The declaration of the same prefix that this one hides, restored on pop.
    hidden: Option<u32>,
}

/// Per-element metadata on the scope stack.
struct ElementScope {
    /// Ranges into `ElementStack::names`.
    prefix: Option<NameRange>,
    local: NameRange,
    name_span: Span,
    /// Resolved once the whole start tag has been read.
    namespace: NsRef,
    /// Index into `ns_declarations` where this element's declarations start.
    ns_decl_start: u32,
    /// The default namespace declaration in scope outside this element, restored on pop.
    outer_default_ns: Option<u32>,
}

#[derive(Default)]
struct ElementStack {
    /// Element scope stack.
    scopes: Vec<ElementScope>,
    /// The names of the open elements, which unlike attribute names outlive their start tag.
    /// Pop truncates back to the popped scope's name.
    names: Vec<u8>,
    /// Flat list of all prefix→URI namespace declarations across all depths.
    /// Each element scope owns the range `[scope.ns_decl_start .. next_scope.ns_decl_start]`.
    /// Pop truncates back to the scope's start index.
    ns_declarations: Vec<NsDecl>,
    /// Index into `ns_declarations` of the default namespace declaration in scope.
    default_ns: Option<u32>,
    /// Index into `ns_declarations` of the innermost declaration of each prefix.  Uses std's
    /// hasher for the same reason as `uri_hasher`.
    ns_index: HashMap<Box<[u8]>, u32>,
    /// Hashes namespace URIs.  These come from the document, so this is std's hasher rather than
    /// foldhash, to resist crafted collisions.
    uri_hasher: RandomState,
}

impl ElementStack {
    fn clear(&mut self) {
        self.scopes.clear();
        self.names.clear();
        self.ns_declarations.clear();
        self.ns_index.clear();
        self.default_ns = None;
    }

    /// Byte-compare lookup. Stored prefixes are guaranteed valid UTF-8
    /// (validated at `add_namespace`), so a hit implies the input bytes are
    /// also valid UTF-8 by transitivity.
    fn lookup_prefix(&self, prefix: &[u8]) -> Option<NsRef> {
        if prefix == b"xml" {
            return Some(NsRef::Xml);
        }
        self.ns_index.get(prefix).map(|&i| NsRef::Decl(i))
    }

    fn namespace_uri(&self, ns: NsRef) -> Option<&str> {
        match ns {
            NsRef::None => None,
            NsRef::Xml => Some(XML_NAMESPACE),
            NsRef::Decl(i) => Some(self.ns_declarations[i as usize].namespace_uri.as_str()),
        }
    }

    /// Whether `a` and `b` are the same namespace.  URIs are compared in full only if their hashes
    /// match, so that long URIs with a common prefix are cheap to tell apart.
    fn same_namespace(&self, a: NsRef, b: NsRef) -> bool {
        if let (NsRef::Decl(a), NsRef::Decl(b)) = (a, b)
            && self.ns_declarations[a as usize].uri_hash
                != self.ns_declarations[b as usize].uri_hash
        {
            return false;
        }
        self.namespace_uri(a) == self.namespace_uri(b)
    }

    fn element_name(&self, index: usize) -> QualifiedName<'_> {
        let scope = &self.scopes[index];
        let name = |range| Name::new(get_name(&self.names, range));
        QualifiedName {
            prefix: scope.prefix.map(name),
            name: ExpandedName {
                namespace_uri: self.namespace_uri(scope.namespace),
                local_name: name(scope.local),
            },
            span: scope.name_span,
        }
    }

    fn resolve_element_namespace(
        &self,
        prefix: Option<&[u8]>,
        name_span: Span,
    ) -> Result<NsRef, Error> {
        match prefix {
            // For elements, empty prefix means look up the default namespace (xmlns="..."), where
            // xmlns="" means no namespace
            None => Ok(match self.default_ns {
                Some(i) if !self.ns_declarations[i as usize].namespace_uri.is_empty() => {
                    NsRef::Decl(i)
                }
                _ => NsRef::None,
            }),
            Some(p) => self
                .lookup_prefix(p)
                .ok_or_else(|| undefined_or_invalid_prefix(p, name_span)),
        }
    }

    fn resolve_attribute_namespace(
        &self,
        prefix: Option<&[u8]>,
        name_span: Span,
    ) -> Result<NsRef, Error> {
        match prefix {
            // Per XML Namespaces spec, unprefixed attributes have no namespace
            None => Ok(NsRef::None),
            Some(p) => self
                .lookup_prefix(p)
                .ok_or_else(|| undefined_or_invalid_prefix(p, name_span)),
        }
    }

    fn push(&mut self, name: QName<'_>) -> Result<(), Error> {
        if self.scopes.len() >= MAX_ELEMENT_DEPTH {
            let span = name.span();
            return Err(Error::limit(span, Limit::ElementTooDeep));
        }
        let prefix = name.prefix().map(|p| push_name(&mut self.names, p));
        let local = push_name(&mut self.names, name.local_name());
        self.scopes.push(ElementScope {
            prefix,
            local,
            name_span: name.span(),
            namespace: NsRef::None,
            ns_decl_start: self.ns_declarations.len() as u32,
            outer_default_ns: self.default_ns,
        });
        Ok(())
    }

    /// Checks that `name` matches the name of the innermost open element, as the
    /// element type match constraint requires.
    fn check_end_tag(&self, name: QName<'_>) -> Result<(), Error> {
        let open = self.scopes.last();
        if let Some(scope) = open
            && scope.prefix.map(|r| get_name(&self.names, r)) == name.prefix()
            && get_name(&self.names, scope.local) == name.local_name()
        {
            return Ok(());
        }
        let span = name.span();
        Err(Error::xml(
            span,
            XmlError::MismatchedEndTag {
                start: open.map(|s| to_span(s.name_span)),
            },
        ))
    }

    fn pop(&mut self) {
        let scope = self.scopes.pop().unwrap();
        let names_start = scope.prefix.unwrap_or(scope.local).0;
        self.names.truncate(names_start as usize);
        let ns_start = scope.ns_decl_start as usize;
        if ns_start < self.ns_declarations.len() {
            for decl in self.ns_declarations.drain(ns_start..).rev() {
                match decl.hidden {
                    Some(i) => *self.ns_index.get_mut(decl.prefix.as_bytes()).unwrap() = i,
                    None => {
                        self.ns_index.remove(decl.prefix.as_bytes());
                    }
                }
            }
            self.default_ns = scope.outer_default_ns;
        }
    }

    /// Validates prefix UTF-8, upholding the invariant that every stored prefix is valid
    /// UTF-8, so lookups can compare bytes without revalidating.
    fn add_namespace(
        &mut self,
        prefix_bytes: &[u8],
        prefix_span: Span,
        uri: String,
    ) -> Result<(), Error> {
        check_namespace_declaration(prefix_bytes, &uri).map_err(|e| Error::xml(prefix_span, e))?;
        let prefix = if prefix_bytes.is_empty() {
            String::new()
        } else {
            std::str::from_utf8(prefix_bytes)
                .map_err(|_| {
                    Error::xml(
                        prefix_span,
                        XmlError::InvalidUtf8 {
                            within: Construct::NamespacePrefix,
                        },
                    )
                })?
                .to_owned()
        };
        let index = self.ns_declarations.len() as u32;
        if prefix.is_empty() {
            self.default_ns = Some(index);
        }
        let hidden = self.ns_index.insert(prefix.as_bytes().into(), index);
        let uri_hash = self.uri_hasher.hash_one(uri.as_str());
        self.ns_declarations.push(NsDecl {
            prefix,
            namespace_uri: uri,
            uri_hash,
            hidden,
        });
        Ok(())
    }

    /// Number of namespace declarations on the current element.
    fn current_ns_count(&self) -> usize {
        let start = self.scopes.last().unwrap().ns_decl_start as usize;
        self.ns_declarations.len() - start
    }

    fn scope(&self) -> NamespaceScope<'_> {
        NamespaceScope { stack: self }
    }
}

/// Applies the constraints of Namespaces in XML 1.0 on what may be declared. `prefix` is empty for
/// the default namespace.
fn check_namespace_declaration(prefix: &[u8], uri: &str) -> Result<(), XmlError<'static>> {
    match (prefix, uri) {
        (b"xml", XML_NAMESPACE) => Ok(()),
        (b"xml", _) => Err(XmlError::ReservedNamespacePrefix { prefix: "xml" }),
        (b"xmlns", _) => Err(XmlError::ReservedNamespacePrefix { prefix: "xmlns" }),
        (_, XML_NAMESPACE) => Err(XmlError::ReservedNamespaceUri { uri: XML_NAMESPACE }),
        (_, XMLNS_NAMESPACE) => Err(XmlError::ReservedNamespaceUri {
            uri: XMLNS_NAMESPACE,
        }),
        (b"", _) => Ok(()),
        (_, "") => Err(XmlError::EmptyNamespaceUri),
        _ => Ok(()),
    }
}

/// Cold-path classifier for a prefix lookup miss: decide whether the bytes
/// are invalid UTF-8 (→ `InvalidUtf8`) or just an undefined prefix.
#[cold]
fn undefined_or_invalid_prefix(p: &[u8], name_span: Span) -> Error {
    match std::str::from_utf8(p) {
        Ok(s) => Error::new(
            name_span,
            InfosetError::UndefinedNamespacePrefix(s.to_owned()),
        ),
        Err(_) => Error::xml(
            name_span,
            XmlError::InvalidUtf8 {
                within: Construct::NamespacePrefix,
            },
        ),
    }
}

/// Whether `version` matches XML 1.0's `VersionNum ::= '1.' [0-9]+`. A 1.0 processor reads a
/// document declaring any such version as XML 1.0 (XML 1.0 5th edition, section 2.8).
fn is_supported_xml_version(version: &[u8]) -> bool {
    version
        .strip_prefix(b"1.")
        .is_some_and(|minor| !minor.is_empty() && minor.iter().all(u8::is_ascii_digit))
}

fn decode_char_ref(value: &[u8]) -> Result<u32, ()> {
    let s = std::str::from_utf8(value).map_err(|_| ())?;
    if let Some(hex) = s.strip_prefix('x') {
        u32::from_str_radix(hex, 16).map_err(|_| ())
    } else {
        s.parse::<u32>().map_err(|_| ())
    }
}

fn is_xml_char(c: u32) -> bool {
    matches!(c, 0x9 | 0xA | 0xD | 0x20..=0xD7FF | 0xE000..=0xFFFD | 0x10000..=0x10FFFF)
}

// Checks that bytes found at span are UTF-8, and only legal XML characters.
// Combining the UTF-8 and xml-char checks into one loop is faster than std::str::from_utf8() +
// a separate xml-char check.
fn check_utf8_chars<E>(bytes: &[u8], span: Span, within: Construct) -> Result<&str, Failure<E>> {
    const OK: u8 = 0;
    const ILLEGAL: u8 = 1;
    const MULTI: u8 = 2;
    static CLASS: [u8; 256] = {
        let mut t = [OK; 256];
        let mut b = 0;
        while b < 256 {
            t[b] = if b >= 0x80 {
                MULTI
            } else if b < 0x20 && !matches!(b as u8, b'\t' | b'\n' | b'\r') {
                ILLEGAL
            } else {
                OK
            };
            b += 1;
        }
        t
    };
    let invalid_utf8 = || Failure::Infoset(Error::xml(span, XmlError::InvalidUtf8 { within }));
    let illegal = |i: usize, code_point: u32, len: u64| {
        let start = span.start + i as u64;
        Failure::Infoset(Error::xml(
            Span::new(start, start + len),
            XmlError::IllegalChar { code_point, within },
        ))
    };
    let cont = |i: usize| bytes.get(i).is_some_and(|&b| b & 0xC0 == 0x80);
    let n = bytes.len();
    let mut i = 0;
    while i < n {
        let b = bytes[i];
        match CLASS[b as usize] {
            OK => i += 1,
            ILLEGAL => return Err(illegal(i, u32::from(b), 1)),
            _ => {
                // The same rules as std::str::from_utf8: no overlong forms, surrogates or
                // code points beyond U+10FFFF
                let b1 = *bytes.get(i + 1).ok_or_else(invalid_utf8)?;
                let len = match b {
                    0xC2..=0xDF if b1 & 0xC0 == 0x80 => 2,
                    0xE0 if (0xA0..=0xBF).contains(&b1) => 3,
                    0xE1..=0xEC | 0xEE | 0xEF if b1 & 0xC0 == 0x80 => 3,
                    0xED if (0x80..=0x9F).contains(&b1) => 3,
                    0xF0 if (0x90..=0xBF).contains(&b1) => 4,
                    0xF1..=0xF3 if b1 & 0xC0 == 0x80 => 4,
                    0xF4 if (0x80..=0x8F).contains(&b1) => 4,
                    _ => return Err(invalid_utf8()),
                };
                if len >= 3 && !cont(i + 2) || len == 4 && !cont(i + 3) {
                    return Err(invalid_utf8());
                }
                if b == 0xEF && b1 == 0xBF && bytes[i + 2] >= 0xBE {
                    return Err(illegal(i, 0xFFFE + u32::from(bytes[i + 2] - 0xBE), 3));
                }
                i += len;
            }
        }
    }
    // SAFETY: every byte was checked above as valid UTF-8
    Ok(unsafe { std::str::from_utf8_unchecked(bytes) })
}

/// Document state, kept apart from the handler so that events can borrow it while the handler
/// is borrowed mutably.
struct State {
    stack: ElementStack,
    arena: TagArena,
    /// Attributes of the start tag being read, excluding namespace declarations.
    attrs: Vec<Attr>,
    // Attribute accumulation state — names and value stored in the arena
    current_attr_prefix: Option<NameRange>,
    current_attr_local: NameRange,
    current_attr_name_span: Span,
    current_attr_value_start: u32,
    current_attr_value_span_start: Option<u64>,
    /// Whether text has been passed to the handler since the last `end_text`.
    in_text: bool,
    /// Whether the root element has been closed.
    root_closed: bool,
    /// Where the document proper starts, after any byte order mark.
    doc_start: u64,
    /// The span of the DOCTYPE declaration, if one has been seen.
    doctype: Option<Span>,
    /// Where the document ends, once its last buffer is being parsed.
    input_end: u64,
}

impl State {
    fn new() -> Self {
        State {
            stack: ElementStack::default(),
            arena: TagArena::default(),
            attrs: Vec::new(),
            current_attr_prefix: None,
            current_attr_local: (0, 0),
            current_attr_name_span: Span::new(0, 0),
            current_attr_value_start: 0,
            current_attr_value_span_start: None,
            in_text: false,
            root_closed: false,
            doc_start: 0,
            doctype: None,
            input_end: 0,
        }
    }

    /// Returns to the state at the start of a document, keeping allocations for reuse.
    fn reset(&mut self) {
        self.stack.clear();
        self.arena.clear();
        self.attrs.clear();
        self.in_text = false;
        self.root_closed = false;
        self.doc_start = 0;
        self.doctype = None;
        self.input_end = 0;
    }

    fn push_attribute_value<E>(&mut self, data: &[u8], span: Span) -> Result<(), Failure<E>> {
        self.current_attr_value_span_start.get_or_insert(span.start);
        self.arena
            .push_value(self.current_attr_value_start, data)
            .map_err(|()| attribute_value_too_long(self.current_attr_name_span))
    }
}

fn attribute_value_too_long<E>(name_span: Span) -> Failure<E> {
    Error::limit(name_span, Limit::AttributeValueTooLong).into()
}

fn predefined_entity(name: &[u8]) -> Option<&'static str> {
    match name {
        b"lt" => Some("<"),
        b"gt" => Some(">"),
        b"amp" => Some("&"),
        b"apos" => Some("'"),
        b"quot" => Some("\""),
        _ => None,
    }
}

/// Turns tokenizer events into [`Handler`] events. The document state is borrowed rather than
/// owned so that it can outlive the driver, which lets [`PushParser`] build a driver per chunk.
struct Driver<'s, 'h, H> {
    state: &'s mut State,
    handler: &'h mut H,
}

impl<'s, 'h, H: Handler> Driver<'s, 'h, H> {
    fn new(state: &'s mut State, handler: &'h mut H) -> Self {
        Driver { state, handler }
    }

    fn end_text(&mut self) -> Result<(), Failure<H::Error>> {
        if !self.state.in_text {
            return Ok(());
        }
        self.state.in_text = false;
        self.handler
            .end_text(&self.state.stack.scope())
            .map_err(Failure::Handler)
    }

    fn text(&mut self, text: &str, span: Span) -> Result<(), Failure<H::Error>> {
        self.state.in_text = true;
        self.handler
            .text(&self.state.stack.scope(), text, span)
            .map_err(Failure::Handler)
    }

    /// Checks that `bytes` are UTF-8 holding only legal XML characters, and passes them on as
    /// text.
    fn text_bytes(
        &mut self,
        bytes: &[u8],
        span: Span,
        within: Construct,
    ) -> Result<(), Failure<H::Error>> {
        let s = check_utf8_chars(bytes, span, within)?;
        self.text(s, span)
    }

    /// The tag has been read in full: resolve its names and hand it over.
    fn finish_start_tag(&mut self, close_span: Span, empty: bool) -> Result<(), Failure<H::Error>> {
        let state = &mut self.state;
        let scope = state.stack.scopes.last().unwrap();
        let elem_prefix = scope.prefix.map(|r| get_name(&state.stack.names, r));
        let elem_ns = state
            .stack
            .resolve_element_namespace(elem_prefix, scope.name_span)
            .map_err(Failure::Infoset)?;
        for attr in &mut state.attrs {
            let prefix = attr.prefix.map(|r| state.arena.get_name(r));
            attr.namespace = state
                .stack
                .resolve_attribute_namespace(prefix, attr.name_span)
                .map_err(Failure::Infoset)?;
        }
        // No two attributes may have the same local name and namespace, even if their prefixes
        // differ (the Attributes Unique constraint of Namespaces in XML)
        for (i, attr) in state.attrs.iter().enumerate() {
            let local = state.arena.get_name(attr.local);
            if state.attrs[..i].iter().any(|a| {
                state.arena.get_name(a.local) == local
                    && state.stack.same_namespace(a.namespace, attr.namespace)
            }) {
                return Err(Error::xml(attr.name_span, XmlError::DuplicateAttribute).into());
            }
        }

        self.state.stack.scopes.last_mut().unwrap().namespace = elem_ns;
        let state = &self.state;
        let scope = state.stack.scopes.last().unwrap();
        let element = StartElement {
            name: ExpandedName {
                namespace_uri: state.stack.namespace_uri(elem_ns),
                local_name: Name::new(get_name(&state.stack.names, scope.local)),
            },
            name_span: scope.name_span,
            close_span,
            empty,
            attrs: &state.attrs,
            arena: &state.arena,
            stack: &state.stack,
        };
        self.handler
            .start_element(&state.stack.scope(), &element)
            .map_err(Failure::Handler)?;

        // Attribute names and values are no longer needed — reset for the next start tag
        self.state.arena.clear();
        self.state.attrs.clear();
        if empty {
            self.close_element();
        }
        Ok(())
    }

    fn end_element(&mut self, span: Span) -> Result<(), Failure<H::Error>> {
        self.handler
            .end_element(&self.state.stack.scope(), span)
            .map_err(Failure::Handler)?;
        self.close_element();
        Ok(())
    }

    fn close_element(&mut self) {
        self.state.stack.pop();
        if self.state.stack.scopes.is_empty() {
            self.state.root_closed = true;
        }
    }

    /// Whether the parser is outside the root element, before or after it.
    fn outside_root(&self) -> bool {
        self.state.stack.scopes.is_empty()
    }
}

/// Anything but comments, processing instructions and whitespace is an error outside the root
/// element.
fn outside_root<E>(construct: Construct, span: Span) -> Failure<E> {
    Error::xml(span, XmlError::OutsideRootElement { construct }).into()
}

/// The text of the predefined entity `name`, referenced at `span`. Entities declared in a DTD
/// are not supported.
fn entity_text<E>(
    name: &[u8],
    span: Span,
    doctype: Option<Span>,
) -> Result<&'static str, Failure<E>> {
    predefined_entity(name).ok_or_else(|| {
        let kind = InfosetError::UndefinedEntity {
            name: String::from_utf8_lossy(name).into_owned(),
            doctype: doctype.is_some(),
        };
        Error::new(span, kind).into()
    })
}

fn char_ref<E>(value: &[u8], span: Span) -> Result<char, Failure<E>> {
    let code_point = decode_char_ref(value)
        .map_err(|()| Failure::Infoset(Error::xml(span, XmlError::InvalidCharRef)))?;
    if !is_xml_char(code_point) {
        return Err(Error::xml(span, XmlError::IllegalCharRef { code_point }).into());
    }
    Ok(char::from_u32(code_point).expect("every XML Char is a Unicode scalar value"))
}

impl<H: Handler> Visitor for Driver<'_, '_, H> {
    type Error = Failure<H::Error>;

    fn xml_declaration(
        &mut self,
        version: &[u8],
        _encoding: Option<&[u8]>,
        _standalone: Option<bool>,
        span: Span,
    ) -> Result<(), Self::Error> {
        // The tokenizer only rejects a declaration that follows markup, not one that follows
        // whitespace
        if span.start != self.state.doc_start {
            return Err(Error::xml(span, XmlError::MisplacedXmlDeclaration).into());
        }
        if !is_supported_xml_version(version) {
            let version = String::from_utf8_lossy(version).into_owned();
            return Err(Error::new(span, InfosetError::UnsupportedXmlVersion(version)).into());
        }
        Ok(())
    }

    fn doctype_start(
        &mut self,
        keyword_span: Span,
        _name: &[u8],
        name_span: Span,
    ) -> Result<(), Self::Error> {
        // From the `<!` preceding the keyword, to the end of the name
        let span = Span::new(keyword_span.start - b"<!".len() as u64, name_span.end);
        if !self.outside_root() || self.state.root_closed {
            return Err(Error::xml(span, XmlError::MisplacedDoctype).into());
        }
        if let Some(first) = self.state.doctype {
            let first = to_span(first);
            return Err(Error::xml(span, XmlError::DuplicateDoctype { first }).into());
        }
        self.state.doctype = Some(span);
        Ok(())
    }

    fn start_tag_open(&mut self, name: QName<'_>) -> Result<(), Self::Error> {
        if self.state.root_closed && self.outside_root() {
            return Err(outside_root(Construct::Element, name.span()));
        }
        self.end_text()?;
        self.state.stack.push(name).map_err(Failure::Infoset)
    }

    fn attribute_name(&mut self, name: QName<'_>) -> Result<(), Self::Error> {
        let state = &mut self.state;
        state.current_attr_prefix = name.prefix().map(|p| state.arena.push_name(p));
        state.current_attr_local = state.arena.push_name(name.local_name());
        state.current_attr_name_span = name.span();
        state.current_attr_value_start = state.arena.begin_value();
        Ok(())
    }

    fn attribute_value(&mut self, value: &[u8], span: Span) -> Result<(), Self::Error> {
        // Validate UTF-8 at the boundary so the arena's invariant holds:
        // every byte in an attribute-value range is valid UTF-8.
        check_utf8_chars::<H::Error>(value, span, Construct::AttributeValue)?;
        self.state.push_attribute_value(value, span)
    }

    fn attribute_entity_ref(&mut self, name: &[u8], span: Span) -> Result<(), Self::Error> {
        let text = entity_text(name, span, self.state.doctype)?;
        self.state.push_attribute_value(text.as_bytes(), span)
    }

    fn attribute_char_ref(&mut self, value: &[u8], span: Span) -> Result<(), Self::Error> {
        let c = char_ref(value, span)?;
        self.state
            .push_attribute_value(c.encode_utf8(&mut [0; 4]).as_bytes(), span)
    }

    fn attribute_end(&mut self, quote_span: Span) -> Result<(), Self::Error> {
        let state = &mut self.state;
        let value_start = state.current_attr_value_span_start.take();
        let value_span = Span::new(value_start.unwrap_or(quote_span.start), quote_span.start);
        let prefix = state.current_attr_prefix.take();
        let local = state.current_attr_local;
        let value = state.arena.finish_value(state.current_attr_value_start);
        let name_span = state.current_attr_name_span;

        // Check for namespace declarations using arena data
        let is_xmlns_prefix = prefix.is_some_and(|r| state.arena.get_name(r) == b"xmlns");
        let is_default_xmlns = prefix.is_none() && state.arena.get_name(local) == b"xmlns";

        let infoset = Failure::Infoset;

        // Enforce attribute count limit
        if state.attrs.len() + state.stack.current_ns_count() >= MAX_ATTRIBUTES {
            return Err(infoset(Error::limit(name_span, Limit::TooManyAttributes)));
        }

        // Duplicate attributes are checked once the start tag is complete and their prefixes can
        // be resolved; duplicate namespace declarations (xmlns:foo vs xmlns:foo) are checked here
        let new_local = state.arena.get_name(local);
        if is_xmlns_prefix || is_default_xmlns {
            let ns_start = state.stack.scopes.last().unwrap().ns_decl_start as usize;
            for decl in &state.stack.ns_declarations[ns_start..] {
                let matches = if is_xmlns_prefix {
                    decl.prefix.as_bytes() == new_local
                } else {
                    decl.prefix.is_empty()
                };
                if matches {
                    return Err(infoset(Error::xml(name_span, XmlError::DuplicateAttribute)));
                }
            }
        }

        if is_xmlns_prefix || is_default_xmlns {
            let prefix_bytes: &[u8] = if is_xmlns_prefix {
                state.arena.get_name(local)
            } else {
                b""
            };
            let uri = state.arena.get_value(value).to_owned();
            state
                .stack
                .add_namespace(prefix_bytes, name_span, uri)
                .map_err(infoset)?;
        } else {
            state.attrs.push(Attr {
                prefix,
                local,
                name_span,
                value_span,
                value,
                namespace: NsRef::None,
            });
        }
        Ok(())
    }

    fn start_tag_close(&mut self, span: Span) -> Result<(), Self::Error> {
        self.finish_start_tag(span, false)
    }

    fn empty_element_end(&mut self, span: Span) -> Result<(), Self::Error> {
        self.finish_start_tag(span, true)
    }

    fn end_tag(&mut self, name: QName<'_>) -> Result<(), Self::Error> {
        self.state
            .stack
            .check_end_tag(name)
            .map_err(Failure::Infoset)?;
        self.end_text()?;
        self.end_element(name.span())
    }

    fn characters(&mut self, text: &[u8], span: Span) -> Result<(), Self::Error> {
        if self.outside_root() {
            // Whitespace here is not part of the document's content, so is not passed on
            return if is_all_xml_whitespace(text) {
                Ok(())
            } else {
                Err(outside_root(Construct::Text, span))
            };
        }
        self.text_bytes(text, span, Construct::Text)
    }

    fn entity_ref(&mut self, name: &[u8], span: Span) -> Result<(), Self::Error> {
        if self.outside_root() {
            return Err(outside_root(Construct::Reference, span));
        }
        let text = entity_text(name, span, self.state.doctype)?;
        self.text(text, span)
    }

    fn char_ref(&mut self, value: &[u8], span: Span) -> Result<(), Self::Error> {
        if self.outside_root() {
            return Err(outside_root(Construct::Reference, span));
        }
        let c = char_ref(value, span)?;
        let mut buf = [0u8; 4];
        let s = c.encode_utf8(&mut buf);
        self.text(s, span)
    }

    fn cdata_start(&mut self, span: Span) -> Result<(), Self::Error> {
        if self.outside_root() {
            return Err(outside_root(Construct::CdataSection, span));
        }
        Ok(())
    }

    fn cdata_content(&mut self, text: &[u8], span: Span) -> Result<(), Self::Error> {
        self.text_bytes(text, span, Construct::CdataSection)
    }

    fn comment_content(&mut self, text: &[u8], span: Span) -> Result<(), Self::Error> {
        check_utf8_chars::<H::Error>(text, span, Construct::Comment)?;
        Ok(())
    }

    fn pi_content(&mut self, data: &[u8], span: Span) -> Result<(), Self::Error> {
        check_utf8_chars::<H::Error>(data, span, Construct::ProcessingInstruction)?;
        Ok(())
    }

    fn end_document(&mut self) -> Result<(), Self::Error> {
        if let Some(scope) = self.state.stack.scopes.last() {
            return Err(Error::xml(scope.name_span, XmlError::UnclosedElement).into());
        }
        if !self.state.root_closed {
            let end = Span::new(self.state.input_end, self.state.input_end);
            return Err(Error::xml(end, XmlError::MissingRootElement).into());
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// `check_utf8_chars` accepts exactly what `std::str::from_utf8` does, less the characters
    /// XML excludes.
    #[test]
    fn check_utf8_chars_agrees_with_std() {
        // Every sequence of up to two bytes, and every one that a third byte could make a
        // character of; then four-byte ones, with each kind of third byte
        let check = |buf: &[u8]| {
            let ours = check_utf8_chars::<()>(buf, Span::new(0, buf.len() as u64), Construct::Text);
            let std = std::str::from_utf8(buf);
            let expected = match std {
                Err(_) => "utf8",
                Ok(s) if s.chars().all(|c| is_xml_char(u32::from(c))) => "ok",
                Ok(_) => "char",
            };
            let got = match ours {
                Ok(_) => "ok",
                Err(Failure::Infoset(e)) => match e.kind() {
                    ErrorKind::Xml(XmlError::InvalidUtf8 { .. }) => "utf8",
                    ErrorKind::Xml(XmlError::IllegalChar { .. }) => "char",
                    _ => "other",
                },
                Err(_) => "other",
            };
            // An illegal character before invalid UTF-8 may be reported first
            assert!(
                got == expected || (got == "char" && expected == "utf8"),
                "{buf:x?}"
            );
        };
        for a in 0..=255u8 {
            check(&[a]);
            for b in 0..=255u8 {
                check(&[a, b]);
            }
        }
        for a in 0xE0..=0xEFu8 {
            for b in 0..=255u8 {
                for c in 0..=255u8 {
                    check(&[a, b, c]);
                }
            }
        }
        for a in 0xF0..=0xF4u8 {
            for b in 0x80..=0xBFu8 {
                for c in [0x7F, 0x80, 0xBF, 0xC0] {
                    for d in 0..=255u8 {
                        check(&[a, b, c, d]);
                    }
                }
            }
        }
    }
}
