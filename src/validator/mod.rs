//! Validates XML documents against a compiled schema.
//!
//! Available only with the `validator` feature, which is enabled by default.

mod coverage;
mod derivative;
mod error;
mod explain;
mod infoset;
mod nameclass;
mod schema;

use crate::source::Span;
use crate::xml_whitespace::is_all_xml_whitespace;
use xml_syntax_reader::Span as ReaderSpan;

pub use coverage::{CoverageReport, TrackablePattern};
pub use error::{
    Comparison, Construct, Error, ErrorKind, Event, Expected, InvalidValue, LengthBound,
    LengthUnit, Limit, NodeName, NotAllowed, Reason, Rejection, SyntaxError, Unsupported,
    ValueKind, Violation, XmlError,
};
pub use schema::{Schema, SchemaError};

use error::Nodes;
use infoset::{Failure, Handler, NamespaceScope, QualifiedName, StartElement, to_span};
use schema::*;

/// The most text, in bytes, that is buffered to check against a datatype.
const MAX_TEXT_BUFFER: usize = 1024 * 1024;

/// Why [`validate_reader`] failed.
#[derive(Debug)]
pub enum ReadError {
    /// The document was read, but not accepted.
    Rejected(Rejection),
    /// Reading the document failed.
    Io(std::io::Error),
}

impl From<Rejection> for ReadError {
    fn from(r: Rejection) -> Self {
        ReadError::Rejected(r)
    }
}

impl std::fmt::Display for ReadError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ReadError::Rejected(r) => r.fmt(f),
            ReadError::Io(e) => write!(f, "I/O error: {e}"),
        }
    }
}

impl std::error::Error for ReadError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            ReadError::Rejected(_) => None,
            ReadError::Io(e) => Some(e),
        }
    }
}

/// An error that validation recovers from, before it is passed to the sink.
struct Recoverable<'e> {
    span: Span,
    /// The attribute that this is about, if it is about one.
    attribute: Option<QualifiedName<'e>>,
    problem: Problem<'e>,
}

enum Problem<'e> {
    NotAllowed {
        event: Event,
        expected: PatId,
    },
    InvalidValue {
        kind: ValueKind,
        value: &'e str,
        expected: PatId,
    },
    InvalidName(Construct),
}

impl Recoverable<'_> {
    fn set_expected(&mut self, position: PatId) {
        if let Problem::NotAllowed { expected, .. } = &mut self.problem {
            *expected = position;
        }
    }
}

/// A limit was reached, which stops validation.
struct LimitReached {
    span: Span,
    limit: Limit,
}

fn too_many_patterns(span: Span) -> impl Fn(Overflow) -> LimitReached {
    move |Overflow| LimitReached {
        span,
        limit: Limit::TooManyPatterns,
    }
}

/// The outcome of a failed attempt to close an element's start tag (see
/// [`Engine::close_element_start`]).
struct CloseStartError<'e> {
    error: Recoverable<'e>,
    /// A position to continue validating from despite the error, when a sound one exists.
    /// `None` means the caller must leave its current position untouched.
    recovery: Option<PatId>,
}

impl<'e> CloseStartError<'e> {
    /// An error with no recovery position — the caller must leave its current position
    /// untouched.
    fn unrecoverable(error: Recoverable<'e>) -> Self {
        CloseStartError {
            error,
            recovery: None,
        }
    }
}

/// Receives each error found.  Not generic, since calls to it are rare.
type Sink<'a> = dyn FnMut(Error<'_>) + 'a;

/// Validates XML documents against a schema, passing each error found to a closure.
///
/// The caller supplies each document one buffer at a time. Like
/// [`xml_syntax_reader::Reader::parse`], the validator reads directly from the caller's buffer
/// and never copies the input. [`Self::feed`] returns how many bytes it consumed. Any remainder
/// is the start of a construct the buffer ended partway through, such as a tag or a multi-byte
/// character, and the caller must pass it again at the front of the next buffer:
///
/// ```ignore
/// let (mut buf, mut len) = (vec![0; 64 * 1024], 0);
/// loop {
///     let n = input.read(&mut buf[len..])?;
///     if n == 0 {
///         break validator.finish(&buf[..len], &mut sink);
///     }
///     len += n;
///     let consumed = validator.feed(&buf[..len], &mut sink)?;
///     if let Some(rejection) = validator.rejection() {
///         validator.reset();
///         break Err(rejection);
///     }
///     buf.copy_within(consumed..len, 0);
///     len -= consumed;
/// }
/// ```
///
/// A new validator is ready for its first document, and [`Self::finish`] makes it ready for the
/// next. [`validate_slice`] and [`validate_reader`] are conveniences built on this interface.
pub struct Validator<'s> {
    engine: Engine<'s>,
    parser: infoset::PushParser,
    /// Whether parsing of the current document has stopped, after an error the validator
    /// cannot recover from.
    stopped: bool,
}

impl<'s> Validator<'s> {
    pub fn new(schema: &'s Schema) -> Validator<'s> {
        Validator {
            engine: Engine::new(schema),
            parser: infoset::PushParser::new(),
            stopped: false,
        }
    }

    /// Create a validator with coverage tracking enabled.
    pub fn new_with_coverage(schema: &'s Schema) -> Validator<'s> {
        let mut v = Self::new(schema);
        v.engine.store.enable_coverage();
        v
    }

    /// Validates as much of `buf` as possible, passing any errors found to `sink`, and returns
    /// the number of bytes consumed.
    ///
    /// Returns `Err` if validation of the document has stopped after an error it cannot recover
    /// from, so that further input would be ignored. Errors that validation recovers from do not
    /// stop it; to stop at those, check [`Self::rejection`] after each call.
    pub fn feed(
        &mut self,
        buf: &[u8],
        mut sink: impl FnMut(Error<'_>),
    ) -> Result<usize, Rejection> {
        if !self.stopped {
            let mut events = Events {
                engine: &mut self.engine,
                sink: &mut sink,
            };
            match self.parser.feed(buf, &mut events) {
                Ok(consumed) => return Ok(consumed),
                Err(failure) => self.stop_on(failure, &mut sink),
            }
        }
        Err(self.rejection().expect("stopped by an error"))
    }

    /// Validates the last of the document, passing any errors found to `sink`, including anything
    /// left unfinished such as unclosed elements, and returns the outcome of validating the whole
    /// document. The validator is then ready for a new document.
    pub fn finish(&mut self, buf: &[u8], mut sink: impl FnMut(Error<'_>)) -> Result<(), Rejection> {
        if !self.stopped {
            let mut events = Events {
                engine: &mut self.engine,
                sink: &mut sink,
            };
            if let Err(failure) = self.parser.finish(buf, &mut events) {
                self.stop_on(failure, &mut sink);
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
        self.parser.reset();
        self.stopped = false;
    }

    /// Extract the coverage report. Returns `None` if coverage tracking was not enabled.
    pub fn coverage_report(&self) -> Option<CoverageReport> {
        self.engine.coverage_report()
    }

    /// Stops validation after an error it cannot recover from, passing the error to the sink.
    fn stop_on(&mut self, failure: Failure<LimitReached>, sink: &mut Sink<'_>) {
        self.stopped = true;
        match &failure {
            Failure::Infoset(e) => self.engine.fail(Error::new(e.span, e.kind()), sink),
            Failure::Handler(e) => self
                .engine
                .fail(Error::new(e.span, ErrorKind::Limit(e.limit)), sink),
        }
    }
}

/// Validates an XML document already in memory.
pub fn validate_slice(
    validator: &mut Validator<'_>,
    source: &[u8],
    sink: impl FnMut(Error<'_>),
) -> Result<(), Rejection> {
    validator.reset();
    validator.finish(source, sink)
}

/// Validates XML from a streaming reader, without loading the entire document into memory.
pub fn validate_reader(
    validator: &mut Validator<'_>,
    mut reader: impl std::io::Read,
    mut sink: impl FnMut(Error<'_>),
) -> Result<(), ReadError> {
    validate_reader_with_capacity(validator, &mut reader, 64 * 1024, &mut sink)
}

fn validate_reader_with_capacity(
    validator: &mut Validator<'_>,
    reader: &mut impl std::io::Read,
    capacity: usize,
    sink: &mut Sink<'_>,
) -> Result<(), ReadError> {
    validator.reset();
    let result = feed_from_reader(validator, reader, capacity, sink);
    if result.is_err() {
        validator.reset();
    }
    result
}

fn feed_from_reader(
    validator: &mut Validator<'_>,
    reader: &mut impl std::io::Read,
    capacity: usize,
    sink: &mut Sink<'_>,
) -> Result<(), ReadError> {
    let mut buf = vec![0u8; capacity];
    let mut len = 0;
    loop {
        let n = match reader.read(&mut buf[len..]) {
            Ok(n) => n,
            Err(e) if e.kind() == std::io::ErrorKind::Interrupted => continue,
            Err(e) => return Err(ReadError::Io(e)),
        };
        if n == 0 {
            return Ok(validator.finish(&buf[..len], sink)?);
        }
        len += n;
        let consumed = validator.feed(&buf[..len], &mut *sink)?;
        buf.copy_within(consumed..len, 0);
        len -= consumed;
        // A full buffer with nothing consumed means a single construct is larger than the
        // buffer, and reading into an empty slice would be mistaken for the end of input
        if len == buf.len() {
            let start = validator.parser.offset();
            validator.stop_on(
                Failure::Handler(LimitReached {
                    span: Span::new(start, start),
                    limit: Limit::BufferTooSmall { capacity: len },
                }),
                sink,
            );
            return Ok(validator.finish(&[], sink)?);
        }
    }
}

fn reject(rejection: &mut Option<Rejection>, new: Rejection) {
    *rejection = Some(rejection.map_or(new, |old| old.min(new)));
}

/// Grows the span of a run of text to cover another piece of it.
fn extend_span(run: &mut Option<ReaderSpan>, piece: ReaderSpan) {
    match run {
        None => *run = Some(piece),
        Some(existing) if piece.end > existing.end => existing.end = piece.end,
        Some(_) => {}
    }
}

/// Validates the events of one document at a time against the schema.
struct Engine<'s> {
    store: PatternStore<'s>,
    /// The schema's start pattern, where each document's validation begins.
    start: PatId,
    current_step: PatId,
    last_was_start_element: bool,
    /// Whether text in the current element must be checked by value: the element's content may
    /// match data, and no child element has been seen yet (see `Pat::is_text_typed`).  Such
    /// text is buffered, and checked by `text_deriv` once the element ends.  Any other text can
    /// only match `text` patterns, so whitespace is ignored and the rest needs only
    /// `mixed_text_deriv`, whatever it says, as Jing does.
    text_typed: bool,
    /// Whether the current run of untyped text has already been matched, as only whether a run
    /// holds anything but whitespace matters.
    untyped_text_matched: bool,
    /// Whether matching the current run of untyped text failed, to be reported once the run
    /// ends, so that the error covers the whole run however the input was split into pieces.
    untyped_text_failed: bool,
    /// Source span covering the current run of untyped text.
    untyped_text_span: Option<ReaderSpan>,
    /// Typed text content buffered for deferred `text_deriv`.
    text_buffer: String,
    /// Source span covering the buffered text run, used for diagnostics on
    /// `flush_typed_text` failure. `None` when the buffer is empty.
    text_buffer_span: Option<ReaderSpan>,
    skip_depth: u32,
    rejection: Option<Rejection>,
}

impl<'s> Engine<'s> {
    fn new(compiled: &'s Schema) -> Engine<'s> {
        let start = compiled.start();
        Engine {
            store: PatternStore::new(compiled),
            start,
            current_step: start,
            last_was_start_element: false,
            text_typed: false,
            untyped_text_matched: false,
            untyped_text_failed: false,
            untyped_text_span: None,
            text_buffer: String::new(),
            text_buffer_span: None,
            skip_depth: 0,
            rejection: None,
        }
    }

    /// Resets the per-document state that must match a fresh parse.
    fn reset(&mut self) {
        self.store.start_document();
        self.current_step = self.start;
        self.last_was_start_element = false;
        self.text_typed = false;
        self.untyped_text_matched = false;
        self.untyped_text_failed = false;
        self.untyped_text_span = None;
        self.text_buffer.clear();
        self.text_buffer_span = None;
        self.skip_depth = 0;
        self.rejection = None;
    }

    /// Runs `step`, which handles an event or part of one.  If it needs a new pattern when the
    /// pattern table is full, makes room if possible and runs `step` once more, from the start.
    ///
    /// So `step` must finish deriving patterns before it reports an error or changes any field.
    /// Making room invalidates the id of every derived pattern except `current_step`, which it
    /// updates, so neither `step` nor its caller may use any other from before.
    fn with_room<T>(
        &mut self,
        mut step: impl FnMut(&mut Self) -> Result<T, Overflow>,
    ) -> Result<T, Overflow> {
        let mut retrying = false;
        loop {
            // Called from only one place so that it can be inlined
            match step(self) {
                Err(Overflow) if !retrying => {
                    self.current_step = self.store.compact(self.current_step)?;
                    retrying = true;
                }
                result => return result,
            }
        }
    }

    /// Passes an error that validation recovers from to the sink, with the element it was found in
    /// and the namespace declarations in scope there, for explanations that need them.
    fn report(
        &mut self,
        err: Recoverable<'_>,
        element: QualifiedName<'_>,
        ns: &NamespaceScope<'_>,
        sink: &mut Sink<'_>,
    ) {
        let store = &self.store;
        let nodes = Nodes {
            element: NodeName::new(element),
            attribute: err.attribute.map(NodeName::new),
        };
        let kind = match err.problem {
            Problem::NotAllowed { event, expected } => {
                ErrorKind::Schema(Violation::NotAllowed(NotAllowed {
                    nodes,
                    store,
                    event,
                    expected,
                }))
            }
            Problem::InvalidValue {
                kind,
                value,
                expected,
            } => ErrorKind::Schema(Violation::InvalidValue(InvalidValue {
                nodes,
                store,
                ns,
                kind,
                value,
                expected,
            })),
            Problem::InvalidName(construct) => ErrorKind::Xml(XmlError::InvalidName { construct }),
        };
        reject(&mut self.rejection, kind.rejection());
        sink(Error::new(err.span, kind));
    }

    /// Passes an error that stops validation to the sink.
    fn fail(&mut self, err: Error<'_>, sink: &mut Sink<'_>) {
        reject(&mut self.rejection, err.kind().rejection());
        sink(err);
    }

    /// Extract the coverage report. Returns `None` if coverage tracking was not enabled.
    fn coverage_report(&self) -> Option<CoverageReport> {
        self.store.build_coverage_report()
    }

    /// Checks the buffered typed text, just before the end tag of the element it is the whole
    /// content of, by applying `text_deriv`. On `NotAllowed`, reports an
    /// [`Violation::InvalidValue`] tagged with the buffered run's span and carries on as
    /// though the text had matched, so that the end tag does not report the same content again
    /// as missing.
    ///
    /// Text that is only whitespace may also match as though it were absent, leaving a value
    /// still required, so that the end tag would fail.  That is reported here too, as the
    /// whitespace not being a valid value, since this is only called just before the end tag.
    fn flush_typed_text(
        &mut self,
        ns: &NamespaceScope<'_>,
        sink: &mut Sink<'_>,
    ) -> Result<(), Overflow> {
        if self.text_buffer.is_empty() {
            return Ok(());
        }
        let (next_id, invalid) = self.with_room(|engine| {
            let store = &mut engine.store;
            let next_id = store.text_node_deriv(engine.current_step, &engine.text_buffer, ns)?;
            let invalid = matches!(store.patt(next_id), Pat::NotAllowed)
                || (is_all_xml_whitespace(engine.text_buffer.as_bytes()) && {
                    let closed = store.end_tag_deriv(next_id)?;
                    matches!(store.patt(closed), Pat::NotAllowed)
                });
            Ok((next_id, invalid))
        })?;
        let buf_span = self.text_buffer_span.take();
        if invalid {
            let value = std::mem::take(&mut self.text_buffer);
            let err = Recoverable {
                span: to_span(buf_span.unwrap_or(ReaderSpan::new(0, 0))),
                attribute: None,
                problem: Problem::InvalidValue {
                    kind: ValueKind::Text,
                    value: &value,
                    expected: self.current_step,
                },
            };
            self.report(err, ns.element(), ns, sink);
            // If even that finds no sound position, carry on as though the text were absent.
            let forced =
                self.with_room(|engine| engine.store.force_text_deriv(engine.current_step))?;
            if !matches!(self.store.patt(forced), Pat::NotAllowed) {
                self.current_step = forced;
            }
            return Ok(());
        }
        self.text_buffer.clear();
        self.current_step = next_id;
        Ok(())
    }

    /// Checks buffered typed text that turns out to be followed by a child element, so can only
    /// match `text` patterns after all (the restrictions of spec section 7.2 forbid data
    /// alongside elements).
    fn flush_text_before_child(
        &mut self,
        ns: &NamespaceScope<'_>,
        sink: &mut Sink<'_>,
    ) -> Result<(), Overflow> {
        if self.text_buffer.is_empty() {
            return Ok(());
        }
        let buf_span = self.text_buffer_span.take();
        let whitespace = is_all_xml_whitespace(self.text_buffer.as_bytes());
        self.text_buffer.clear();
        if !whitespace && !self.match_untyped_text()? {
            // `ns` is the scope of the child
            self.report_text_not_allowed(
                buf_span.unwrap_or(ReaderSpan::new(0, 0)),
                ns.parent_element(),
                ns,
                sink,
            );
        }
        Ok(())
    }

    /// Derives the current pattern by non-whitespace text that can only match `text` patterns,
    /// returning whether that was allowed.  If not, the current pattern is left as it was, as
    /// though the text were absent.
    fn match_untyped_text(&mut self) -> Result<bool, Overflow> {
        let next_id =
            self.with_room(|engine| engine.store.mixed_text_deriv(engine.current_step))?;
        if matches!(self.store.patt(next_id), Pat::NotAllowed) {
            return Ok(false);
        }
        self.current_step = next_id;
        Ok(true)
    }

    fn report_text_not_allowed(
        &mut self,
        span: ReaderSpan,
        element: QualifiedName<'_>,
        ns: &NamespaceScope<'_>,
        sink: &mut Sink<'_>,
    ) {
        self.report(
            Recoverable {
                span: to_span(span),
                attribute: None,
                problem: Problem::NotAllowed {
                    event: Event::Text,
                    expected: self.current_step,
                },
            },
            element,
            ns,
            sink,
        );
    }

    fn append_str(&mut self, s: &str, span: ReaderSpan) -> Result<(), LimitReached> {
        // Buffer text for deferred processing — text fragments split by
        // PIs/comments must be concatenated before validation (spec 6.2.7).
        self.text_buffer.push_str(s);
        extend_span(&mut self.text_buffer_span, span);
        if self.text_buffer.len() > MAX_TEXT_BUFFER {
            return Err(LimitReached {
                span: to_span(self.text_buffer_span.unwrap_or(span)),
                limit: Limit::TextTooLong,
            });
        }
        Ok(())
    }

    /// Derive the pattern across an element's start tag, returning the pattern for the
    /// element's content.
    ///
    /// On failure, [`CloseStartError::recovery`] is a *recovery* pattern: `Some(pid)` means the
    /// caller should still advance to `pid` despite reporting the error, so that the element's
    /// children are validated against the element's own content model rather than against the
    /// position the element itself was expected at. `None` means there is no sound state to
    /// continue from and the caller should leave its position untouched.
    ///
    /// Every name is checked to be a valid NCName here, since the reader does not check them:
    /// looking it up in the schema's names proves a name valid, as every name in the schema is,
    /// and any other name is checked explicitly.
    ///
    /// The outer `Result` fails only if the pattern table overflows, which is fatal.
    fn close_element_start<'e>(
        &mut self,
        ns: &NamespaceScope<'_>,
        element: &StartElement<'e>,
    ) -> Result<Result<PatId, CloseStartError<'e>>, Overflow> {
        let pat_id = self.current_step;
        let next_pat = match self.store.schema_names().key(&element.name) {
            Some(key) => self.store.start_tag_open_deriv(pat_id, key)?,
            None => PAT_NOT_ALLOWED,
        };
        if matches!(self.store.patt(next_pat), Pat::NotAllowed) {
            let problem = if !element.name.local_name.is_valid() {
                Problem::InvalidName(Construct::Element)
            } else {
                Problem::NotAllowed {
                    event: Event::StartElement,
                    expected: pat_id,
                }
            };
            let err = Recoverable {
                span: to_span(element.name_span),
                attribute: None,
                problem,
            };
            // The element name itself is not allowed here, so there is no content model to
            // descend into and nothing to recover to.
            return Ok(Err(CloseStartError::unrecoverable(err)));
        }

        // A rejected attribute is recorded but does not abandon the derivation: the
        // remaining attributes are still applied, so that an element with one bad attribute
        // still yields accurate diagnostics for its children.  Only the first bad attribute
        // is reported, to keep one error per start tag.
        let mut pat = next_pat;
        let mut first_attr_error = None;
        for attr in element.attributes() {
            // The position once the attribute's name has matched, if it has
            let mut named = None;
            let derived = match self.store.schema_names().key(&attr.name) {
                Some(key) => {
                    let mid = self.store.start_att_deriv(pat, key)?;
                    if !matches!(self.store.patt(mid), Pat::NotAllowed) {
                        named = Some(mid);
                    }
                    self.store.att_value_deriv(mid, attr.value, ns)?
                }
                None => PAT_NOT_ALLOWED,
            };
            if matches!(self.store.patt(derived), Pat::NotAllowed) {
                if first_attr_error.is_none() {
                    first_attr_error = Some(
                        if let Some(mid) = named
                            && self.store.patt(mid).is_text_typed()
                        {
                            // The name was allowed, and its value is checked by datatype
                            Recoverable {
                                span: to_span(attr.value_span),
                                attribute: Some(attr.qualified_name()),
                                problem: Problem::InvalidValue {
                                    kind: ValueKind::Attribute,
                                    value: attr.value,
                                    expected: mid,
                                },
                            }
                        } else {
                            Recoverable {
                                span: to_span(attr.name_span),
                                attribute: Some(attr.qualified_name()),
                                problem: if attr.name.local_name.is_valid() {
                                    Problem::NotAllowed {
                                        event: Event::Attribute,
                                        expected: pat_id,
                                    }
                                } else {
                                    Problem::InvalidName(Construct::Attribute)
                                },
                            }
                        },
                    );
                }
                // Leave `pat` alone: carry on as though the attribute were absent.
            } else {
                pat = derived;
            }
        }

        let closed = self.store.start_tag_close_deriv(pat)?;
        if !matches!(self.store.patt(closed), Pat::NotAllowed) {
            return Ok(match first_attr_error {
                None => Ok(closed),
                // The bad attribute aside, the start tag is complete, so the children can be
                // checked from here.
                Some(error) => Err(CloseStartError {
                    error,
                    recovery: Some(closed),
                }),
            });
        }

        // The start tag did not close: a required attribute was left unsatisfied, either
        // because it was invalid and skipped above, or because it was never given at all — the
        // element name still matched either way. Force through any outstanding required
        // attributes purely to reach the element's content model; the document is already
        // known to be invalid (via `error` below), so this only affects which further errors
        // get reported for the rest of the document.
        let error = first_attr_error.unwrap_or(Recoverable {
            span: to_span(element.close_span),
            attribute: None,
            problem: Problem::NotAllowed {
                event: Event::StartTagEnd,
                expected: pat_id,
            },
        });
        let recovered = self.store.force_start_tag_close_deriv(pat)?;
        let recovery =
            (!matches!(self.store.patt(recovered), Pat::NotAllowed)).then_some(recovered);
        Ok(Err(CloseStartError { error, recovery }))
    }

    fn handle_start_tag_close(
        &mut self,
        ns: &NamespaceScope<'_>,
        element: &StartElement<'_>,
        sink: &mut Sink<'_>,
    ) -> Result<(), Overflow> {
        match self.close_element_start(ns, element)? {
            Ok(next_pat) => {
                self.current_step = next_pat;
                self.last_was_start_element = true;
                self.text_typed = self.store.patt(next_pat).is_text_typed();
                Ok(())
            }
            Err(CloseStartError {
                mut error,
                recovery: Some(recovered),
            }) => {
                self.current_step = recovered;
                self.last_was_start_element = true;
                self.text_typed = self.store.patt(recovered).is_text_typed();
                error.set_expected(recovered);
                self.report(error, ns.element(), ns, sink);
                Ok(())
            }
            Err(CloseStartError {
                error,
                recovery: None,
            }) => {
                // Nothing to check this element's contents against, so skip them; the
                // position is left where the element was expected.
                self.skip_depth = 1;
                self.report(error, ns.element(), ns, sink);
                Ok(())
            }
        }
    }

    /// The error for an element with no content, whose end tag (at `span`) could not close it
    /// from its content position `content`.  Where the content is typed, a value is what is
    /// missing, so the empty value is reported as not valid; otherwise something else required
    /// is missing, and the end tag is reported as too early.
    fn unclosed_content_error(&self, content: PatId, span: ReaderSpan) -> Recoverable<'static> {
        let problem = if self.store.patt(content).is_text_typed() {
            Problem::InvalidValue {
                kind: ValueKind::Text,
                value: "",
                expected: content,
            }
        } else {
            Problem::NotAllowed {
                event: Event::EndElement,
                expected: content,
            }
        };
        Recoverable {
            span: to_span(span),
            attribute: None,
            problem,
        }
    }

    fn handle_end_tag(
        &mut self,
        ns: &NamespaceScope<'_>,
        span: ReaderSpan,
        sink: &mut Sink<'_>,
    ) -> Result<(), Overflow> {
        let result = if self.last_was_start_element {
            // The element had no child elements or text nodes, so complete it through the
            // same empty-content rule as a self-closing tag.
            self.store
                .close_empty_element(self.current_step, false, ns)?
        } else {
            self.store.end_tag_deriv(self.current_step)?
        };
        if matches!(self.store.patt(result), Pat::NotAllowed) {
            // Some required content is missing. Report it against the element's content
            // position, then force the element closed so following siblings are checked at
            // the right depth. If even that fails, leave the position alone.
            let before = self.current_step;
            let forced = if self.last_was_start_element {
                self.store.close_empty_element(before, true, ns)?
            } else {
                self.store.force_end_tag_deriv(before)?
            };
            if !matches!(self.store.patt(forced), Pat::NotAllowed) {
                self.current_step = forced;
                self.last_was_start_element = false;
            }
            let err = self.unclosed_content_error(before, span);
            self.report(err, ns.element(), ns, sink);
            return Ok(());
        }
        self.current_step = result;
        self.last_was_start_element = false;
        Ok(())
    }

    /// Validates the whole of an empty-element tag, which is complete as soon as it starts.
    fn handle_empty_element(
        &mut self,
        ns: &NamespaceScope<'_>,
        element: &StartElement<'_>,
        sink: &mut Sink<'_>,
    ) -> Result<(), Overflow> {
        let span = element.close_span;
        let next_id = match self.close_element_start(ns, element)? {
            Ok(next_id) => next_id,
            Err(CloseStartError {
                mut error,
                recovery,
            }) => {
                if let Some(recovered) = recovery {
                    // `recovered` sits inside the element, but the tag is already complete, so
                    // close it too — otherwise following siblings would be matched at the wrong
                    // depth. Force through any outstanding content requirements (e.g. a missing
                    // required child) as well, since this element's own error has already been
                    // reported and there is nothing more to gain from cascading that into every
                    // sibling. If even that can't produce a sound position, leave it alone.
                    let closed = self.store.close_empty_element(recovered, true, ns)?;
                    if !matches!(self.store.patt(closed), Pat::NotAllowed) {
                        self.current_step = closed;
                        self.last_was_start_element = false;
                    }
                    error.set_expected(recovered);
                }
                self.report(error, ns.element(), ns, sink);
                return Ok(());
            }
        };
        let result = self.store.close_empty_element(next_id, false, ns)?;
        if matches!(self.store.patt(result), Pat::NotAllowed) {
            // As in `handle_end_tag`: report the missing content, then force the element
            // closed.
            let forced = self.store.close_empty_element(next_id, true, ns)?;
            if !matches!(self.store.patt(forced), Pat::NotAllowed) {
                self.current_step = forced;
                self.last_was_start_element = false;
            }
            let err = self.unclosed_content_error(next_id, span);
            self.report(err, ns.element(), ns, sink);
            return Ok(());
        }
        self.current_step = result;
        self.last_was_start_element = false;
        Ok(())
    }
}

/// Passes the events of a document to the engine, and the errors it finds to the sink.
struct Events<'e, 's> {
    engine: &'e mut Engine<'s>,
    sink: &'e mut Sink<'e>,
}

/// A fatal error stops parsing, and is passed to the sink by [`Validator::stop_on`].
impl Handler for Events<'_, '_> {
    type Error = LimitReached;

    fn start_element(
        &mut self,
        ns: &NamespaceScope<'_>,
        element: &StartElement<'_>,
    ) -> Result<(), LimitReached> {
        let Events { engine, sink } = self;
        if engine.skip_depth > 0 {
            if !element.empty {
                engine.skip_depth += 1;
            }
            return Ok(());
        }
        // The parent has a child element, so none of its text is typed any more
        //
        // We pass namespace info because our API requires it, but this is the namespace
        // context of this element, not the parent.  That doesn't matter since we are not
        // treating the sibling text children as typed in this path, so diagnostics will not need
        // to resolve prefixes on QName values
        let too_many = too_many_patterns(to_span(element.name_span));
        engine
            .flush_text_before_child(ns, sink)
            .map_err(&too_many)?;
        engine.text_typed = false;
        engine
            .with_room(|engine| {
                if element.empty {
                    engine.handle_empty_element(ns, element, sink)
                } else {
                    engine.handle_start_tag_close(ns, element, sink)
                }
            })
            .map_err(too_many)
    }

    fn end_element(
        &mut self,
        ns: &NamespaceScope<'_>,
        span: ReaderSpan,
    ) -> Result<(), LimitReached> {
        let Events { engine, sink } = self;
        if engine.skip_depth > 0 {
            engine.skip_depth -= 1;
            return Ok(());
        }
        // `ns` is still the scope of the element that the text is in
        let text_span = engine.text_buffer_span.unwrap_or(span);
        engine
            .flush_typed_text(ns, sink)
            .map_err(too_many_patterns(to_span(text_span)))?;
        // Back in the parent, which has now had a child element
        engine.text_typed = false;
        engine
            .with_room(|engine| engine.handle_end_tag(ns, span, sink))
            .map_err(too_many_patterns(to_span(span)))
    }

    /// Buffers typed text, to check once it is known whether a child element or the end tag
    /// follows it.  Untyped text is checked straight away, since only whether it holds anything
    /// but whitespace matters.
    fn text(
        &mut self,
        _ns: &NamespaceScope<'_>,
        s: &str,
        span: ReaderSpan,
    ) -> Result<(), LimitReached> {
        let engine = &mut *self.engine;
        // Any text content (even whitespace) means this element is not empty,
        // so clear the flag that would trigger an empty-text derivative on close.
        engine.last_was_start_element = false;
        if engine.skip_depth > 0 {
            return Ok(());
        }
        if engine.text_typed {
            return engine.append_str(s, span);
        }
        extend_span(&mut engine.untyped_text_span, span);
        if engine.untyped_text_matched || is_all_xml_whitespace(s.as_bytes()) {
            return Ok(());
        }
        engine.untyped_text_matched = true;
        let run = to_span(engine.untyped_text_span.unwrap_or(span));
        let matched = engine
            .match_untyped_text()
            .map_err(too_many_patterns(run))?;
        engine.untyped_text_failed = !matched;
        Ok(())
    }

    /// Typed text stays buffered past the end of its run, until the next element event shows
    /// how to check it.
    fn end_text(&mut self, ns: &NamespaceScope<'_>) -> Result<(), LimitReached> {
        let Events { engine, sink } = self;
        engine.untyped_text_matched = false;
        let span = engine.untyped_text_span.take();
        if std::mem::take(&mut engine.untyped_text_failed) {
            engine.report_text_not_allowed(
                span.unwrap_or(ReaderSpan::new(0, 0)),
                ns.element(),
                ns,
                sink,
            );
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use crate::model::{Compiler, Files, Syntax};
    use crate::validator::{
        Error, ErrorKind, Expected, ReadError, Rejection, Schema, Validator, Violation,
        validate_reader, validate_reader_with_capacity, validate_slice,
    };
    use assert_matches::assert_matches;
    use std::io;
    use std::ops::Range;

    /// What tests check of an error, which can't itself be kept once the sink returns.
    #[derive(Clone, Debug, PartialEq)]
    struct Reported {
        span: Range<u64>,
        /// `Debug` of the [`ErrorKind`]
        kind: String,
        /// The element and any attribute that the error is about, as `{namespace}prefix:name` and
        /// the offset of the name
        about: Vec<(String, u64)>,
        /// Names of the elements and attributes that were expected
        expected: Vec<String>,
        /// The text the error covers, filled in by [`Case::validate_all`]
        source: String,
    }

    impl Reported {
        fn new(err: Error<'_>) -> Reported {
            let expected = match err.kind() {
                ErrorKind::Schema(Violation::NotAllowed(e)) => e.expected(),
                _ => vec![],
            };
            let about = match err.kind() {
                ErrorKind::Schema(v) => std::iter::once(v.element())
                    .chain(v.attribute())
                    .map(|n| {
                        let ns = n.namespace().unwrap_or("");
                        (format!("{{{ns}}}{n}"), n.span().start)
                    })
                    .collect(),
                _ => vec![],
            };
            Reported {
                about,
                span: err.span().into(),
                kind: format!("{:?}", err.kind()),
                expected: expected
                    .iter()
                    .filter_map(|e| match e {
                        Expected::Element(name) | Expected::Attribute(name) => {
                            Some(name.to_string())
                        }
                        _ => None,
                    })
                    .collect(),
                source: String::new(),
            }
        }
    }

    /// A validator, with every error it reports, for tests that inspect them afterwards.
    struct Case<'s> {
        v: Validator<'s>,
        errors: Vec<Reported>,
    }

    impl<'s> Case<'s> {
        fn new(schema: &'s Schema) -> Case<'s> {
            Case {
                v: Validator::new(schema),
                errors: vec![],
            }
        }

        fn with_coverage(schema: &'s Schema) -> Case<'s> {
            Case {
                v: Validator::new_with_coverage(schema),
                errors: vec![],
            }
        }

        fn feed(&mut self, buf: &[u8]) -> Result<usize, Rejection> {
            self.v.feed(buf, |err| self.errors.push(Reported::new(err)))
        }

        fn finish(&mut self, buf: &[u8]) -> Result<(), Rejection> {
            self.v
                .finish(buf, |err| self.errors.push(Reported::new(err)))
        }

        fn validate_slice(&mut self, source: &[u8]) -> Result<(), Rejection> {
            validate_slice(&mut self.v, source, |err| {
                self.errors.push(Reported::new(err));
            })
        }

        fn validate_reader(
            &mut self,
            mut reader: impl io::Read,
            capacity: usize,
        ) -> Result<(), ReadError> {
            validate_reader_with_capacity(&mut self.v, &mut reader, capacity, &mut |err| {
                self.errors.push(Reported::new(err));
            })
        }

        fn validate_all(&mut self, source: &[u8]) -> Result<(), Vec<Reported>> {
            self.validate_slice(source).map_err(|_| {
                let mut errors = std::mem::take(&mut self.errors);
                for e in &mut errors {
                    let covered = &source[e.span.start as usize..e.span.end as usize];
                    e.source = String::from_utf8_lossy(covered).into_owned();
                }
                errors
            })
        }
    }

    use std::path::Path;

    struct Fixture {
        schema: Schema,
    }
    impl Fixture {
        fn correct(schema: &str) -> Fixture {
            struct FS(String);
            impl Files for FS {
                fn load(&self, name: &Path) -> io::Result<String> {
                    let t = match name.to_str().unwrap() {
                        "main.rnc" => self.0.clone(),
                        _ => {
                            return Err(io::Error::from(io::ErrorKind::NotFound));
                        }
                    };
                    Ok(t)
                }
            }
            let mut c = Compiler::new(FS(schema.to_string()), Syntax::Compact);
            let input = Path::new("main.rnc");
            let result = match c.compile(input) {
                Ok(r) => r,
                Err(e) => {
                    panic!("{e}");
                }
            };
            Fixture {
                schema: Schema::new(&result.model).unwrap(),
            }
        }

        fn valid(&self, xml: &str) {
            let mut v = Case::new(&self.schema);
            if let Err(errors) = v.validate_all(xml.as_bytes()) {
                panic!("{errors:?}");
            }
        }

        fn valid_with_coverage(&self, xml: &str) -> super::CoverageReport {
            let mut v = Case::with_coverage(&self.schema);
            if let Err(errors) = v.validate_all(xml.as_bytes()) {
                panic!("{errors:?}");
            }
            v.v.coverage_report().expect("coverage should be enabled")
        }

        fn invalid(&self, xml: &str) {
            let mut v = Case::new(&self.schema);
            if v.validate_all(xml.as_bytes()).is_ok() {
                panic!("Invalid input was accepted by the validator")
            }
        }
    }

    fn check_simple(schema: &str, doc: &str) -> Result<(), String> {
        struct FS(String);
        impl Files for FS {
            fn load(&self, name: &Path) -> io::Result<String> {
                let t = match name.to_str().unwrap() {
                    "main.rnc" => self.0.clone(),
                    _ => {
                        return Err(io::Error::from(io::ErrorKind::NotFound));
                    }
                };
                Ok(t)
            }
        }
        let mut c = Compiler::new(FS(schema.to_string()), Syntax::Compact);
        let input = Path::new("main.rnc");
        let result = match c.compile(input) {
            Ok(r) => r,
            Err(e) => {
                panic!("{e}");
            }
        };

        let compiled = Schema::new(&result.model).unwrap();
        let mut v = Case::new(&compiled);
        println!("====");
        v.v.engine.store.d(v.v.engine.current_step).unwrap();
        println!("====");
        v.validate_all(doc.as_bytes()).map_err(|e| format!("{e:?}"))
    }

    const RECIPE: &str = r#"start = element recipe {
        attribute servings { text },
        element title { text },
        element ingredient { text }+,
        element step { text }*
    }"#;

    /// Validate `doc` to the end, collecting every error.
    fn all_errors(schema: &str, doc: &str) -> Vec<Reported> {
        validate_doc(schema, doc).err().unwrap_or_default()
    }

    #[test]
    fn bad_attribute_does_not_cascade_into_children() {
        // Apart from the misspelled attribute this document matches the schema, so the
        // misspelling should be the only thing reported: the children must still be
        // validated against `recipe`'s content model.
        let errs = all_errors(
            RECIPE,
            r#"<recipe serving="2"><title>t</title><ingredient>i</ingredient></recipe>"#,
        );
        assert_eq!(
            errs.len(),
            1,
            "expected only the attribute error, got {errs:?}"
        );
        assert_eq!(
            errs[0].source, "serving",
            "expected the error to name the misspelled attribute, got {errs:?}"
        );
    }

    /// The one error reported against a child element start tag.
    fn child_element_error(errs: &[Reported]) -> &Reported {
        match errs
            .iter()
            .find(|e| e.kind == "Schema(NotAllowed(NotAllowed { event: StartElement, .. }))")
        {
            Some(e) => e,
            None => panic!("expected an error on a child element, got {errs:?}"),
        }
    }

    #[test]
    fn bad_attribute_reports_accurate_expectation_for_children() {
        let errs = all_errors(
            RECIPE,
            r#"<recipe serving="2"><ingredient>i</ingredient></recipe>"#,
        );
        assert_eq!(
            child_element_error(&errs).expected,
            ["title"],
            "got {errs:?}"
        );
        assert!(
            !errs
                .iter()
                .any(|e| e.expected.iter().any(|n| n == "recipe")),
            "no error should still be expecting <recipe>, got {errs:?}"
        );
    }

    #[test]
    fn expected_elements_respect_sequence_position() {
        // `title` is the only element allowed first; `ingredient` and `step` come later in
        // the sequence and must not be offered here.
        let errs = all_errors(
            RECIPE,
            r#"<recipe servings="2"><ingredient>i</ingredient></recipe>"#,
        );
        assert_eq!(
            child_element_error(&errs).expected,
            ["title"],
            "got {errs:?}"
        );
    }

    #[test]
    fn qname_values_resolve_against_the_scope_they_appear_in() {
        let f = Fixture::correct(
            r#"namespace a = "urn:a"
            start = element root {
              (element item { attribute ref { xsd:QName }?, xsd:QName }
               | element v | a:v { xsd:QName "a:x" })*
            }"#,
        );
        // A prefix declared on a sibling has gone out of scope
        f.valid(r#"<root><item xmlns:p="urn:p">p:y</item></root>"#);
        f.invalid(r#"<root><item xmlns:p="urn:p">p:y</item><item>p:y</item></root>"#);
        // Attribute values see the declarations on their own element, but not a sibling's
        f.valid(r#"<root><item xmlns:p="urn:p" ref="p:z">y</item></root>"#);
        f.invalid(r#"<root><item xmlns:p="urn:p">y</item><item ref="p:z">y</item></root>"#);
        // A nested declaration shadows an outer one until its element ends
        f.valid(r#"<root xmlns:p="urn:other"><v xmlns:p="urn:a">p:x</v></root>"#);
        f.invalid(r#"<root xmlns:p="urn:a"><v xmlns:p="urn:other">p:x</v></root>"#);
        f.invalid(r#"<root xmlns:p="urn:other"><v xmlns:p="urn:a">p:x</v><v>p:x</v></root>"#);
        // Unprefixed names take the default namespace in scope
        f.valid(r#"<root><v xmlns="urn:a">x</v></root>"#);
        f.invalid(r#"<root><v xmlns="urn:a">x</v><v>x</v></root>"#);
    }

    #[test]
    fn bad_attribute_on_empty_element_leaves_stack_balanced() {
        // The start tag is consumed whether or not it validates, so the element stack must
        // still be unwound.
        let f = Fixture::correct(
            "start = element root { element a { attribute x { text } }, element b { empty } }",
        );
        let mut v = Case::new(&f.schema);
        let doc = br#"<root><a y="1"/><b/></root>"#;
        assert_eq!(v.feed(doc), Ok(doc.len()));
        // Checked before `finish`, which resets it for the next document
        assert_eq!(
            v.v.engine.skip_depth, 0,
            "element tracking not unwound after the document ended"
        );
        assert_eq!(v.finish(b""), Err(Rejection::Invalid));
        let errors = std::mem::take(&mut v.errors);
        assert_eq!(
            errors.len(),
            1,
            "only the bad attribute should be reported, got {errors:?}"
        );
    }

    const REPEATED_ATTR: &str =
        "start = element foo { attribute a { text }+, element c { empty }? }";

    #[test]
    fn repeated_attribute_is_accepted() {
        let f = Fixture::correct(REPEATED_ATTR);
        f.valid(r#"<foo a="1"/>"#);
        f.valid(r#"<foo a="1"><c/></foo>"#);
    }

    #[test]
    fn missing_repeated_attribute_is_reported_at_the_start_tag() {
        // startTagCloseDeriv(oneOrMore p) = oneOrMore(startTagCloseDeriv p), so an attribute
        // still outstanding under a repeat makes the start tag fail to close.
        let doc = "<foo></foo>";
        let errs = validate_doc(REPEATED_ATTR, doc).unwrap_err();
        assert_eq!(errs.len(), 1, "got {errs:?}");
        assert_eq!(
            errs[0].kind,
            "Schema(NotAllowed(NotAllowed { event: StartTagEnd, .. }))"
        );
        assert_eq!(errs[0].span, 4..5);
    }

    #[test]
    fn missing_repeated_attribute_does_not_cascade_into_children() {
        let errs = all_errors(REPEATED_ATTR, "<foo><c/></foo>");
        assert_eq!(
            errs.len(),
            1,
            "expected only the missing-attribute error, got {errs:?}"
        );
        assert_eq!(
            errs[0].kind, "Schema(NotAllowed(NotAllowed { event: StartTagEnd, .. }))",
            "got {errs:?}"
        );
    }

    /// `inline` is still an unresolved slot while `b`'s content is compiled (it is reached from
    /// inside `inline`'s own body), so patterns built over it there cannot see that it is
    /// nullable when they are built.
    const SELF_REFERENCING_NULLABLE: &str = r#"
        start = element root { inline }
        inline = (text | b)*
        b = element b { ((inline, element foo { empty }?) & element bar { empty }?)+ }
    "#;

    #[test]
    fn nullable_reference_under_repeat_compiled_before_resolution() {
        let f = Fixture::correct(SELF_REFERENCING_NULLABLE);
        f.valid("<root><b/></root>");
        f.valid("<root><b></b></root>");
        f.valid("<root><b>x<b/></b></root>");
        f.valid("<root><b><foo/><foo/></b></root>");
        f.valid("<root><b><bar/></b></root>");
        f.valid("<root><b><foo/><bar/></b></root>");
        f.invalid("<root><b><baz/></b></root>");
    }

    #[test]
    fn compiled_flags_agree_with_operands() {
        use super::schema::{Pat, PatFlags};
        let f = Fixture::correct(SELF_REFERENCING_NULLABLE);
        let c = Case::new(&f.schema);
        let inner = c.v.engine.store.inner.borrow();
        let flags = |id: super::schema::PatId| inner.patterns[id.0 as usize].flags();
        for (i, p) in inner.patterns.iter().enumerate() {
            let expected = match *p {
                Pat::Choice(a, b, _) => PatFlags::choice(flags(a), flags(b)),
                Pat::Interleave(a, b, _) | Pat::Group(a, b, _) => {
                    PatFlags::group(flags(a), flags(b))
                }
                Pat::OneOrMore(a, _) => flags(a),
                Pat::After(a, _, _) => PatFlags::after(flags(a)),
                _ => continue,
            };
            assert_eq!(p.flags(), expected, "pattern {i}: {p:?}");
        }
    }

    #[test]
    fn wholly_missing_attribute_does_not_cascade_into_children() {
        let errs = all_errors(
            RECIPE,
            r#"<recipe><title>t</title><ingredient>i</ingredient></recipe>"#,
        );
        assert_eq!(
            errs.len(),
            1,
            "expected only the missing-attribute error, got {errs:?}"
        );
        assert!(
            !errs[0].expected.iter().any(|n| n == "recipe"),
            "the single error should not still be expecting <recipe>, got {errs:?}"
        );
    }

    #[test]
    fn self_closing_element_missing_required_child_does_not_cascade() {
        let errs = all_errors(
            "start = element root { \
                element a { attribute x { text }, element b { empty } }, \
                element c { empty } \
            }",
            r#"<root><a y="1"/><c/></root>"#,
        );
        assert_eq!(
            errs.len(),
            1,
            "only the bad attribute on <a> should be reported, got {errs:?}"
        );
        assert_eq!(errs[0].source, "y", "got {errs:?}");
    }

    #[test]
    fn abandoned_self_closing_recovery_does_not_let_a_later_element_steal_its_slot() {
        let errs = all_errors(
            "start = element root { element a { attribute x { text }, element b { empty } } }",
            r#"<root><a y="1"/><a x="1"><b/></a></root>"#,
        );
        assert!(
            errs.len() >= 2,
            "expected both the bad attribute and the illegal second <a> to be reported, got {errs:?}"
        );
        assert!(
            errs.iter()
                .any(|e| e.kind == "Schema(NotAllowed(NotAllowed { event: StartElement, .. }))"),
            "expected the second, schema-illegal <a> to be rejected outright, got {errs:?}"
        );
    }

    #[test]
    fn disallowed_element_contents_are_skipped() {
        let errs = all_errors(
            "start = element root { element a { empty }, element b { empty } }",
            r#"<root><a/><bogus><x>text</x><y/></bogus><b/></root>"#,
        );
        assert_eq!(errs.len(), 1, "got {errs:?}");
        assert_eq!(errs[0].source, "bogus", "got {errs:?}");
    }

    #[test]
    fn missing_required_child_does_not_cascade_into_siblings() {
        let errs = all_errors(
            "start = element root { element a { element b { empty } }, element c { empty } }",
            r#"<root><a></a><c/></root>"#,
        );
        assert_eq!(errs.len(), 1, "got {errs:?}");
        assert_eq!(
            errs[0].kind,
            "Schema(NotAllowed(NotAllowed { event: EndElement, .. }))"
        );
        assert_eq!(errs[0].expected, ["b"]);
    }

    #[test]
    fn disallowed_text_is_skipped() {
        let errs = all_errors(
            "start = element root { element a { empty }, element b { empty } }",
            r#"<root><a>oops</a><b>again</b></root>"#,
        );
        assert_eq!(errs.len(), 2, "got {errs:?}");
        assert_eq!(errs[0].source, "oops");
        assert_eq!(errs[1].source, "again");
    }

    #[test]
    fn invalid_typed_text_is_reported_once() {
        // The end tag must not be reported as well, as though the bad value were missing
        let errs = all_errors(
            r#"start = element root {
                element a { xsd:string { minLength = "3" } },
                element b { "A" | "B" },
                element c { list { xsd:int+ } },
                element d { xsd:int - "0" }
            }"#,
            r#"<root><a>na</a><b>C</b><c>1 x</c><d>0</d></root>"#,
        );
        let sources: Vec<_> = errs.iter().map(|e| e.source.as_str()).collect();
        assert_eq!(sources, ["na", "C", "1 x", "0"], "got {errs:?}");
    }

    #[test]
    fn sink_receives_fatal_error_last() {
        let f = Fixture::correct("start = element root { element a { empty } }");
        let mut v = Case::new(&f.schema);
        let errors = v
            .validate_all(b"<root>text<a/>&undefined;</root>")
            .unwrap_err();
        assert_eq!(errors.len(), 2, "got {errors:?}");
        assert_eq!(
            errors[0].kind,
            "Schema(NotAllowed(NotAllowed { event: Text, .. }))"
        );
        assert_eq!(
            errors[1].kind,
            r#"Xml(UndefinedEntity { name: "undefined" })"#
        );
    }

    #[test]
    fn text_after_root_is_rejected() {
        let f = Fixture::correct("start = element root { empty }");
        let doc = b"<root/>trailing";

        let mut v = Case::new(&f.schema);
        let errors = v.validate_all(doc).unwrap_err();
        assert_eq!(errors.len(), 1, "got {errors:?}");
        assert_eq!(
            errors[0].kind,
            "Xml(OutsideRootElement { construct: Text })"
        );

        let mut v = Case::new(&f.schema);
        let errors = match v.validate_reader(&doc[..], 64 * 1024) {
            Ok(()) => vec![],
            Err(ReadError::Rejected(Rejection::NotWellFormed)) => std::mem::take(&mut v.errors),
            Err(e) => panic!("{e}"),
        };
        assert_eq!(errors.len(), 1, "got {errors:?}");
        assert_eq!(
            errors[0].kind,
            "Xml(OutsideRootElement { construct: Text })"
        );
    }

    /// Validates `doc` as it arrives in chunks of `size` bytes, keeping what each
    /// [`Validator::feed`] leaves unconsumed for the next call, as a caller must.
    /// Returns the result and the errors reported.
    fn push_in_chunks(v: &mut Case, doc: &[u8], size: usize) -> (Result<(), Rejection>, String) {
        let mut buf = vec![];
        for chunk in doc.chunks(size) {
            buf.extend_from_slice(chunk);
            match v.feed(&buf) {
                Ok(consumed) => drop(buf.drain(..consumed)),
                Err(_) => break,
            }
        }
        let result = v.finish(&buf);
        (result, format!("{:?}", std::mem::take(&mut v.errors)))
    }

    #[test]
    fn push_validation_matches_whole_document() {
        let schema =
            "start = element root { attribute a { text }?, (text | element x { empty })* }";
        let docs: &[&[u8]] = &[
            "<root a='é'>héllo &amp; <x/>wörld&#x1F600;</root>".as_bytes(),
            b"<!DOCTYPE root [<!ENTITY e 'ent'>]><root>&lt;<![CDATA[<x/>]]><!-- c --></root>",
            b"<root><y/><x>bad</x><x/></root>",
            b"<root b='1'>text<x/>",
            b"<root></wrong>",
            // A single character, as the span of an error in text outside the root covers only
            // the first piece of the text when it is split across chunks
            b"<root/>t",
            b"",
            b"\xEF\xBB\xBF<?xml version='1.0' encoding='utf-8'?><root>t</root>",
            b"\xEF\xBB\xBF<root><y/></root>",
            // Not a declaration naming an unsupported encoding: that is only found when the first
            // buffer holds the whole declaration (see `infoset::check_initial_encoding`)
            b"\xFF\xFE<\0r\0/\0>\0",
            b"\xFF\xFE\0\0<\0\0\0",
        ];
        let f = Fixture::correct(schema);
        for doc in docs {
            let mut v = Case::new(&f.schema);
            let whole = v.validate_slice(doc);
            let expected = (whole, format!("{:?}", std::mem::take(&mut v.errors)));
            for size in 1..=doc.len().max(1) {
                assert_eq!(
                    push_in_chunks(&mut v, doc, size),
                    expected,
                    "chunk size {size}, doc {}",
                    String::from_utf8_lossy(doc)
                );
            }
        }
    }

    #[test]
    fn push_validation_reports_invalid_before_the_end() {
        let f = Fixture::correct("start = element root { element x { empty }* }");
        let mut v = Case::new(&f.schema);
        // The buffer ends partway through a tag, which is left for the next call
        assert_eq!(v.feed(b"<root><x/><y"), Ok(10));
        assert!(v.v.rejection().is_none());
        // The validator recovers from the unexpected element, so carries on, but the document
        // is now known to be invalid
        assert_eq!(v.feed(b"<y/><x"), Ok(4));
        assert_eq!(v.v.rejection(), Some(Rejection::Invalid));
        // The caller stops here, having learned what it needs, without finishing the document
        v.v.reset();
        assert_eq!(v.errors.len(), 1);

        // The validator can then be reused for another document
        std::mem::take(&mut v.errors);
        assert!(v.v.rejection().is_none());
        assert_eq!(v.feed(b"<root><x/></root>"), Ok(17));
        assert!(v.v.rejection().is_none());
        assert_eq!(v.finish(b""), Ok(()));
    }

    #[test]
    fn push_validation_ignores_input_after_fatal_error() {
        let f = Fixture::correct("start = element root { empty }");
        let mut v = Case::new(&f.schema);
        assert_eq!(v.feed(b"<root></wrong>"), Err(Rejection::NotWellFormed));
        assert_eq!(v.feed(b"<more"), Err(Rejection::NotWellFormed));
        assert_eq!(v.finish(b"<more"), Err(Rejection::NotWellFormed));
        let errors = std::mem::take(&mut v.errors);
        assert_eq!(errors.len(), 1, "got {errors:?}");
        assert!(errors[0].kind.starts_with("Xml(MismatchedEndTag"));
    }

    #[test]
    fn read_failure_is_returned_rather_than_passed_to_sink() {
        struct Failing;
        impl io::Read for Failing {
            fn read(&mut self, _: &mut [u8]) -> io::Result<usize> {
                Err(io::Error::other("disk on fire"))
            }
        }
        let f = Fixture::correct("start = element root { empty }");
        let mut v = Case::new(&f.schema);
        assert_matches!(v.validate_reader(Failing, 64 * 1024), Err(ReadError::Io(_)));
        assert!(v.errors.is_empty());
    }

    #[test]
    fn name_longer_than_read_buffer_leaves_validity_undetermined() {
        // Unlike text and attribute values, which are passed on in pieces, a name must be read
        // whole
        let f = Fixture::correct("start = element * { element * { empty }* }");
        let read = |doc: String| {
            let mut v = Case::new(&f.schema);
            let result = v.validate_reader(doc.as_bytes(), 64);
            let kinds: Vec<_> = std::mem::take(&mut v.errors)
                .into_iter()
                .map(|e| (e.kind, e.span))
                .collect();
            (result, kinds)
        };
        let long = "x".repeat(100);
        let limit = || "Limit(BufferTooSmall { capacity: 64 })".to_string();

        let (result, errors) = read(format!("<{long}/>"));
        assert_matches!(result, Err(ReadError::Rejected(Rejection::Undetermined)));
        assert_eq!(errors, [(limit(), 0..0)]);

        // An error before that still shows the document to be invalid
        let (result, errors) = read(format!("<a><b><c/></b><{long}/></a>"));
        assert_matches!(result, Err(ReadError::Rejected(Rejection::Invalid)));
        assert_eq!(
            errors,
            [
                (
                    "Schema(NotAllowed(NotAllowed { event: StartElement, .. }))".to_string(),
                    7..8
                ),
                (limit(), 14..14)
            ]
        );
    }

    #[test]
    fn rejection_prefers_what_is_known_of_the_document() {
        let f = Fixture::correct("start = element a { element * { text }* }");
        for (doc, expected) in [
            ("<a>x</a>", Rejection::Invalid),
            ("<a>", Rejection::NotWellFormed),
            ("<?xml version='2.0'?><a/>", Rejection::Undetermined),
            ("<a>x<b>", Rejection::Invalid),
            ("<!DOCTYPE a><a>x<b>&e;</b></a>", Rejection::Invalid),
            ("<!DOCTYPE a><a><b>&e;</b></a>", Rejection::Undetermined),
            ("<a><b>&e;</b></a>", Rejection::NotWellFormed),
            // Validation continues past a bad name
            (
                "<!DOCTYPE a><a><b!/><b>&e;</b></a>",
                Rejection::NotWellFormed,
            ),
        ] {
            let mut v = Case::new(&f.schema);
            assert_eq!(v.validate_slice(doc.as_bytes()), Err(expected), "{doc}");
        }
    }

    #[test]
    fn text_over_the_limit_is_reported_with_its_span() {
        let text = "x".repeat(super::MAX_TEXT_BUFFER + 1);
        let errors = validate_doc(
            "start = element a { xsd:string }",
            &format!("<a>{text}</a>"),
        )
        .unwrap_err();
        assert_eq!(errors.len(), 1);
        assert_eq!(errors[0].kind, "Limit(TextTooLong)");
        assert_eq!(errors[0].span, 3..3 + text.len() as u64);
    }

    /// Validates `doc`, which is expected to be well-formed, against `schema`.
    fn validate_doc(schema: &str, doc: &str) -> Result<(), Vec<Reported>> {
        let f = Fixture::correct(schema);
        Case::new(&f.schema).validate_all(doc.as_bytes())
    }

    #[test]
    fn predefined_entities_are_expanded() {
        let doc = r#"<r v="&lt;&gt;&amp;&apos;&quot;">&lt;&gt;&amp;&apos;&quot;</r>"#;
        assert_matches!(
            validate_doc(
                r#"start = element r { attribute v { "<>&'" ~ '"' }, "<>&'" ~ '"' }"#,
                doc
            ),
            Ok(())
        );
    }

    #[test]
    fn entity_declared_in_dtd_is_unsupported() {
        // The DOCTYPE is skipped, including the `]>` in the literal
        let doc = r#"<!DOCTYPE r [<!ENTITY e "]>">]><r v="&e;">&e;</r>"#;
        let errors =
            validate_doc("start = element r { attribute v { text }, text }", doc).unwrap_err();
        assert_eq!(errors.len(), 1);
        // The DTD may well define it, so the document can't be said to be ill-formed
        assert_eq!(errors[0].kind, r#"Unsupported(Entity { name: "e" })"#);
        assert_eq!(errors[0].source, "e");
    }

    const NESTING_SCHEMA: &str = "start = e  e = element e { e? }";

    fn nested(depth: usize) -> String {
        "<e>".repeat(depth) + &"</e>".repeat(depth)
    }

    #[test]
    fn element_depth_at_limit_is_allowed() {
        let doc = nested(super::infoset::MAX_ELEMENT_DEPTH);
        assert_matches!(validate_doc(NESTING_SCHEMA, &doc), Ok(()));
    }

    #[test]
    fn element_depth_over_limit_is_rejected() {
        let max = super::infoset::MAX_ELEMENT_DEPTH;
        let doc = nested(max + 1);
        let errors = validate_doc(NESTING_SCHEMA, &doc).unwrap_err();
        assert_eq!(errors.len(), 1);
        assert_eq!(errors[0].kind, "Limit(ElementTooDeep)");
        let start = max as u64 * 3 + 1;
        assert_eq!(errors[0].span, start..start + 1);
    }

    #[test]
    fn deeply_nested_document_does_not_exhaust_patterns() {
        let doc = nested(40_000);
        let errors = validate_doc(NESTING_SCHEMA, &doc).unwrap_err();
        assert!(
            matches!(&errors[..], [e] if e.kind == "Limit(ElementTooDeep)"),
            "{} errors, first: {:?}",
            errors.len(),
            errors[0]
        );
    }

    // Open elements are represented by a chain of `After` patterns that records the schema
    // position in every ancestor.  In this schema the position within each `e` depends on
    // whether the child `e` was preceded by `a` or `b`, so every distinct path from the root
    // yields a new chain, and a full binary tree of modest depth (far below MAX_ELEMENT_DEPTH)
    // visits enough distinct paths to fill the 16-bit pattern table, though it needs few of the
    // chains at any one time.
    const WIDE_SCHEMA: &str = "
        start = e
        e = element e { ((element a { empty }, e?, element a { empty })
                       | (element b { empty }, e?, element b { empty }))* }
    ";

    /// A valid document for [`WIDE_SCHEMA`]: a full binary tree of `e` elements `depth` deep.
    ///
    /// Whitespace between the elements exercises the whitespace-text cache too.
    fn wide(depth: usize) -> String {
        fn content(depth: usize, out: &mut String) {
            if depth == 0 {
                return;
            }
            for x in ["a", "b"] {
                out.push_str(&format!("<{x}/> <e>"));
                content(depth - 1, out);
                out.push_str(&format!("</e> <{x}/>"));
            }
        }
        let mut doc = "<e>".to_string();
        content(depth, &mut doc);
        doc.push_str("</e>");
        doc
    }

    #[test]
    fn unused_patterns_do_not_exhaust_the_table() {
        assert_matches!(validate_doc(WIDE_SCHEMA, &wide(14)), Ok(()));
    }

    #[test]
    fn exhausting_patterns_is_reported() {
        // Matching some of the `x`s in an `e` leaves a pattern for those that may still follow,
        // which is needed until that `e` ends.  Each `e` is given a different set of the last
        // `x`s, so that their patterns have little in common.
        let xs: Vec<_> = (0..100)
            .map(|i| format!("element x{i} {{ empty }}?"))
            .collect();
        let schema = format!("start = e  e = element e {{ {} & e? }}", xs.join(" & "));
        let depth = 1000;
        let mut doc = String::new();
        for level in 0..depth {
            doc.push_str("<e>");
            for bit in (0..10).filter(|bit| level >> bit & 1 == 1) {
                doc.push_str(&format!("<x{}/>", 90 + bit));
            }
        }
        doc.push_str(&"</e>".repeat(depth));

        // The document is valid, so it must not be reported as invalid against the schema.
        let f = Fixture::correct(&schema);
        let mut case = Case::new(&f.schema);
        let errors = case.validate_all(doc.as_bytes()).unwrap_err();
        assert!(
            matches!(&errors[..], [e] if e.kind == "Limit(TooManyPatterns)"),
            "{} errors, first: {:?}",
            errors.len(),
            errors.first()
        );
        assert_eq!(errors[0].source, "x99");

        // The validator can then be reused for another document
        assert_matches!(case.validate_all(b"<e><x1/><e/></e>"), Ok(()));
    }

    /// Validates `doc` with a pattern table that holds at most `limit` patterns, returning the
    /// errors with their explanations, and the table's `compacted_len`.
    fn errors_with_limit(schema: &Schema, doc: &str, limit: usize) -> (Vec<String>, usize) {
        let mut v = Validator::new(schema);
        v.engine.store.inner.borrow_mut().limit = limit;
        let mut errors = vec![];
        // Not `finish` yet, since that resets the validator
        let _ = v.feed(doc.as_bytes(), |err| {
            let explanation = match err.kind() {
                ErrorKind::Schema(Violation::NotAllowed(e)) => format!("{:?}", e.expected()),
                ErrorKind::Schema(Violation::InvalidValue(e)) => format!("{:?}", e.reasons()),
                _ => String::new(),
            };
            errors.push(format!("{:?} {err}: {explanation}", err.span()));
        });
        let compacted_len = v.engine.store.inner.borrow().compacted_len;
        let outcome = v.finish(b"", |err| panic!("{err}"));
        assert_eq!(outcome.is_ok(), errors.is_empty(), "{doc} {limit}");
        (errors, compacted_len)
    }

    #[test]
    fn compacting_does_not_change_errors() {
        // The elements differ in what they allow for the same attribute, text or child, so that
        // anything remembered about a discarded pattern is wrong for the one that takes its id.
        // What `g` contains, and then what follows it, narrows down which `g` it was.
        let schema = r#"
            start = e
            e = element e { (a | b | c | d | e | (g1, a) | (g2, b))* }
            a = element a { attribute n { xsd:int }, attribute m { "1" }?, empty }
            b = element b { attribute n { "x" }, attribute m { text }?, ("y" | "") }
            c = element c { attribute n { text }?, list { (xsd:int, xsd:int)* } }
            d = element d { mixed { a?, b? } }
            g1 = element g { text, a? }
            g2 = element g { b?, text }
        "#;
        let parts = [
            "<a n='1'/>",
            "<a n='x' m='2'/>",
            "<b n='x' m='2'/>",
            "<b n='1'>y</b>",
            "<b n='x'>z</b>",
            "<c n='x'> </c>",
            "<c>1 2</c>",
            "<c>1 x</c>",
            "<d/>",
            "<d>s<a n='1'/>t<b n='x'/>u</d>",
            "<d><b n='x'/>s<a n='1'/></d>",
            "text",
            "<g>t</g><a n='1'/>",
            "<g><b n='x'/>t</g><b n='x'/>",
            "<g>t<b n='x'/></g><b n='x'/>",
        ];
        let f = Fixture::correct(schema);
        for w in parts.windows(3) {
            let doc = format!("<e>{0}{1}<e>{2}{0}</e>{1}</e>", w[0], w[1], w[2]);
            let (expected, _) = errors_with_limit(&f.schema, &doc, super::MAX_PATTERNS);
            // With every smaller table, so that it fills up at every possible point
            let mut fitted = false;
            for limit in f.schema.len().. {
                let (mut errors, compacted_len) = errors_with_limit(&f.schema, &doc, limit);
                if errors
                    .last()
                    .is_some_and(|e| e.contains("too many patterns"))
                {
                    let gave_up = limit - compacted_len < limit / 16;
                    assert!(!fitted || gave_up, "{doc} fitted with less than {limit}");
                    errors.pop();
                    assert!(expected.starts_with(&errors), "{doc} {limit}");
                } else {
                    fitted = true;
                    assert_eq!(errors, expected, "{doc} {limit}");
                }
                if compacted_len == 0 {
                    break;
                }
            }
        }
    }

    #[test]
    fn compacting_is_not_repeated_for_little_gain() {
        let xs: Vec<_> = (0..100)
            .map(|i| format!("element x{i} {{ empty }}"))
            .collect();
        let f = Fixture::correct(&format!("start = {}", xs.join(" | ")));
        let v = Validator::new(&f.schema);
        let store = &v.engine.store;
        // Compacting leaves only the compiled patterns
        let len = f.schema.len();
        let enough = (len..).find(|limit| limit - len >= limit / 16).unwrap();
        for (limit, repeats) in [(enough - 1, false), (enough, true)] {
            store.inner.borrow_mut().limit = limit;
            for _document in 0..2 {
                store.start_document();
                assert!(store.compact(f.schema.start()).is_ok());
                assert_eq!(store.compact(f.schema.start()).is_ok(), repeats);
            }
        }
    }

    #[test]
    fn compacting_keeps_patterns_shared() {
        let f = Fixture::correct(WIDE_SCHEMA);
        let mut case = Case::new(&f.schema);
        case.feed(b"<e><a/><e><b/><e>").unwrap();
        let store = &case.v.engine.store;
        store.compact(case.v.engine.current_step).unwrap();
        let len = store.inner.borrow().patterns.len();
        assert!(len > f.schema.len());
        for i in f.schema.len()..len {
            // Deriving the same pattern again finds this one, rather than adding another
            let id = super::PatId(i as u16);
            assert_eq!(store.push(store.patt(id)), Ok(id));
        }
    }

    // A child `e` can match either of two places in its parent, followed by different things,
    // and nothing after it decides which until the parent's following sibling.  Each open `e`
    // therefore has two possible continuations, which double at every level unless `choice()`
    // merges them; without that, the pattern table filled at depth 14.
    const AMBIGUOUS_RECURSION_SCHEMA: &str = "
        start = e
        e = element e { (e, element a { empty }?) | (e, element b { empty }?) | empty }
    ";

    #[test]
    fn ambiguous_recursion_does_not_multiply_states() {
        let depth = super::infoset::MAX_ELEMENT_DEPTH;
        let doc = nested(depth);
        assert_matches!(validate_doc(AMBIGUOUS_RECURSION_SCHEMA, &doc), Ok(()));
    }

    #[test]
    fn attribute_value_at_limit_is_allowed() {
        let value = "x".repeat(super::infoset::MAX_ATTRIBUTE_VALUE);
        let doc = format!(r#"<r v="{value}"/>"#);
        let schema = "start = element r { attribute v { text } }";
        assert_matches!(validate_doc(schema, &doc), Ok(()));
    }

    #[test]
    fn attribute_value_over_limit_is_rejected() {
        let max = super::infoset::MAX_ATTRIBUTE_VALUE;
        let schema = "start = element r { attribute v { text } }";
        let long = "x".repeat(max);
        for doc in [
            format!(r#"<r v="{long}x"/>"#),
            format!(r#"<r v="{long}&#120;"/>"#),
            format!(r#"<r v="{long}&amp;"/>"#),
        ] {
            let errors = validate_doc(schema, &doc).unwrap_err();
            assert_eq!(errors.len(), 1);
            assert_eq!(errors[0].kind, "Limit(AttributeValueTooLong)");
            assert_eq!(errors[0].source, "v");
        }
    }

    #[test]
    fn attribute_value_read_in_pieces_is_limited() {
        let f = Fixture::correct("start = element r { attribute v { text } }");
        let mut case = Case::new(&f.schema);
        let doc = format!(
            r#"<r v="{}"/>"#,
            "x".repeat(super::infoset::MAX_ATTRIBUTE_VALUE + 1)
        );
        let result = case.validate_reader(doc.as_bytes(), 4096);
        assert_matches!(result, Err(_));
        let errors = std::mem::take(&mut case.errors);
        assert_eq!(errors.len(), 1);
        assert_eq!(errors[0].kind, "Limit(AttributeValueTooLong)");
    }

    #[test]
    fn valid_document_reports_nothing_to_sink() {
        let f = Fixture::correct("start = element root { empty }");
        let mut v = Validator::new(&f.schema);
        let result = validate_reader(&mut v, &b"<root/>"[..], |err| {
            panic!("unexpected error {err:?}")
        });
        assert!(result.is_ok());
    }

    #[test]
    fn recur() {
        let res = check_simple(
            "start = b  b = element a { b? }",
            "<?xml version=\"1.0\"?><a><a></a></a>",
        );
        assert!(res.is_ok())
    }

    #[test]
    fn attr() {
        let res = check_simple(
            "start = element a { attribute b { text } }",
            "<?xml version=\"1.0\"?><a b=\"\"/>",
        );
        assert_matches!(res, Ok(()));
    }

    #[test]
    fn attr_group_incomplete() {
        // schema requires both attributes, but the instance document only has the first one
        let res = check_simple(
            "start = element e { attribute a { text }, attribute b { text } }",
            "<?xml version=\"1.0\"?><e a=\"\"/>",
        );
        assert_matches!(res, Err(_));
    }

    #[test]
    fn attr_choice() {
        let res = check_simple(
            "start = element a { attribute a { text } | attribute b { text } }",
            "<?xml version=\"1.0\"?><a a=\"\"/>",
        );
        assert_matches!(res, Ok(()));
    }

    #[test]
    fn attr_unexpected() {
        let res = check_simple(
            "start = element a { attribute a { text } }",
            "<?xml version=\"1.0\"?><a a=\"\" b=\"\"/>",
        );
        assert_matches!(res, Err(_));
    }

    #[test]
    fn elem_text_empty() {
        // if the only child of an element is whitespace, this should still match 'empty'
        let res = check_simple(
            "start = element e { empty }",
            "<?xml version=\"1.0\"?><e> </e>",
        );
        assert_matches!(res, Ok(()));
    }

    #[test]
    fn elem_only_children_whitespace() {
        // if the only child of an element is whitespace, this should still match 'empty'
        let res = check_simple(
            "start = element e1 { element e2 { empty } }",
            "<?xml version=\"1.0\"?><e1> <e2/> </e1>",
        );
        assert_matches!(res, Ok(()));
    }

    #[test]
    fn list() {
        let res = check_simple(
            "start = element e1 { list { token 'one', token 'two' } }",
            "<?xml version=\"1.0\"?><e1>one two</e1>",
        );
        if let Err(e) = res {
            panic!("{e:?}");
        }
    }

    #[test]
    fn list_one_or_more() {
        let res = check_simple(
            "start = element e1 { list { 'x'+ } }",
            "<?xml version=\"1.0\"?><e1>x</e1>",
        );
        if let Err(e) = res {
            panic!("{e:?}");
        }
    }

    #[test]
    fn list_splits_only_on_xml_whitespace() {
        let f = Fixture::correct("start = element e1 { list { 'x'+ } }");
        f.valid("<e1>\tx\r\nx x </e1>");
        // U+00A0 and U+2003 are Unicode whitespace but not XML whitespace, so they don't
        // separate list items
        f.invalid("<e1>x&#xA0;x</e1>");
        f.invalid("<e1>x\u{2003}x</e1>");
    }

    #[test]
    fn non_xml_whitespace_text_is_significant() {
        let f = Fixture::correct("start = element a { element b { empty } }");
        f.valid("<a> \t<b/>\n</a>");
        f.invalid("<a>&#xA0;<b/></a>");
    }

    #[test]
    fn element_whitespace_one_or_more() {
        // the whitespace prior to the initial <b/> should not make the doc invalid
        Fixture::correct("start = element a { element b { empty }+ }")
            .valid("<a> <b/><b/><b/></a>");
    }

    #[test]
    fn text_element_group() {
        // a bug in the implementation of start_tag_open_deriv(Pat::Group) used to cause this to
        // fail
        Fixture::correct("start = element a { text, element b { empty } }")
            .valid("<a>foo <b/></a>");
    }

    #[test]
    fn datavalue_in_parts() {
        // the ampersand in the input document means that the text is delivered to the validator
        // in pieces,
        //  - the initial "foo "
        //  - the "&" of the decoded character reference
        //  - the trailing " bar"
        // this should still be a valid value of the string datatype
        Fixture::correct("start = element a { xsd:string }").valid("<a>foo &amp; bar</a>");
    }

    #[test]
    fn top_level_grammar() {
        Fixture::correct("grammar { start = element a { empty } }").valid("<a/>");
    }

    #[test]
    fn attribute_any_other_namespace() {
        Fixture::correct(
            "namespace local = \"\" \
             default namespace foo = \"urn:foo\" \
             element MPD { \
                attribute mediaPresentationDuration { xsd:duration }?, \
                (attribute * - (foo:* | local:*)  { text })+ \
             }",
        )
        .invalid(
            "<?xml verion=\"1.0\"?>\
            <MPD xmlns=\"urn:foo\" mediaPresentationDuration=\"XPT0H11M58.998S\"></MPD>",
        );
    }

    #[test]
    fn blowup() {
        // https://relaxng.org/jclark/derivative.html#Avoiding_exponential_blowup
        Fixture::correct(
            "start = element root { a8 | b8 } \
            a8 = a7 | b7+ \
            b8 = b7 | a7+ \
            a7 = a6 | b6+ \
            b7 = b6 | a6+ \
            a6 = a5 | b5+ \
            b6 = b5 | a5+ \
            a5 = a4 | b4+ \
            b5 = b4 | a4+ \
            a4 = a3 | b3+ \
            b4 = b3 | a3+ \
            a3 = a2 | b2+ \
            b3 = b2 | a2+ \
            a2 = a1 | b1+ \
            b2 = b1 | a1+ \
            a1 = a | b+ \
            b1 = b | a+ \
            a = element a { text } \
            b = element b { text }",
        )
        .valid("<root><b/><b/><b/></root>");
    }

    #[test]
    fn parse_entities() {
        Fixture::correct("start = element a { text }").valid("<a>foo &amp; bar</a>");
    }

    #[test]
    fn accept_empty_except() {
        let res = check_simple(
            "start = element a { token - \"x\" }",
            "<?xml version=\"1.0\"?><a/>",
        );
        assert_matches!(res, Ok(()));
    }

    #[test]
    fn coverage_element_choice() {
        let f = Fixture::correct("start = element a { element b { empty } | element c { empty } }");
        let report = f.valid_with_coverage("<a><b/></a>");
        // Element 'a' and 'b' covered, 'c' not covered
        assert!(report.covered_count() > 0);
        assert!(report.total_trackable() > 0);
        assert!(report.covered_count() < report.total_trackable());
        let uncovered: Vec<_> = report.uncovered_patterns().collect();
        assert!(
            uncovered
                .iter()
                .any(|p| p.kind == "Element" && p.name == "c"),
            "Element 'c' should be uncovered, got: {:?}",
            uncovered
                .iter()
                .map(|p| format!("{}:{}", p.kind, p.name))
                .collect::<Vec<_>>()
        );
    }

    #[test]
    fn coverage_full() {
        let f = Fixture::correct("start = element a { element b { empty } }");
        let report = f.valid_with_coverage("<a><b/></a>");
        // Both elements covered
        assert_eq!(report.covered_count(), report.total_trackable());
    }

    #[test]
    fn coverage_attribute() {
        let f =
            Fixture::correct("start = element a { attribute x { text }, attribute y { text } }");
        let report = f.valid_with_coverage("<a x=\"1\" y=\"2\"/>");
        let uncovered: Vec<_> = report.uncovered_patterns().collect();
        // Both attributes should be covered
        assert!(
            !uncovered.iter().any(|p| p.kind == "Attribute"),
            "All attributes should be covered, uncovered: {:?}",
            uncovered
                .iter()
                .map(|p| format!("{}:{}", p.kind, p.name))
                .collect::<Vec<_>>()
        );
    }

    #[test]
    fn coverage_text() {
        let f = Fixture::correct("start = element a { text }");
        let report = f.valid_with_coverage("<a>hello</a>");
        let covered: Vec<_> = report
            .patterns()
            .iter()
            .filter(|p| report.is_covered(p.pat_id) && p.kind == "Text")
            .collect();
        assert!(!covered.is_empty(), "Text pattern should be covered");
    }

    #[test]
    fn coverage_datatype() {
        let f = Fixture::correct("start = element a { xsd:string }");
        let report = f.valid_with_coverage("<a>hello</a>");
        let covered: Vec<_> = report
            .patterns()
            .iter()
            .filter(|p| report.is_covered(p.pat_id) && p.kind == "Datatype")
            .collect();
        assert!(!covered.is_empty(), "Datatype pattern should be covered");
    }

    #[test]
    fn coverage_merge() {
        let f = Fixture::correct("start = element a { element b { empty } | element c { empty } }");
        let mut report1 = f.valid_with_coverage("<a><b/></a>");
        let report2 = f.valid_with_coverage("<a><c/></a>");
        let before = report1.covered_count();
        report1.merge(&report2);
        // After merging, more patterns should be covered
        assert!(report1.covered_count() > before);
    }

    #[test]
    fn default_namespace_compact_syntax() {
        // default namespace declaration must apply to unqualified element names
        let schema = "default namespace = \"urn:example:books\" \
                      start = element catalog { \
                          element book { \
                              element title { text }, \
                              element author { text } \
                          }+ \
                      }";
        let f = Fixture::correct(schema);

        // Document with matching namespace should be valid
        f.valid(
            "<catalog xmlns=\"urn:example:books\">\
               <book><title>T</title><author>A</author></book>\
             </catalog>",
        );

        // Document with no namespace should be invalid
        f.invalid("<catalog><book><title>T</title><author>A</author></book></catalog>");

        // Document with wrong namespace should be invalid
        f.invalid(
            "<catalog xmlns=\"urn:wrong\">\
               <book><title>T</title><author>A</author></book>\
             </catalog>",
        );
    }

    #[test]
    fn default_namespace_with_prefix_alias() {
        // default namespace with prefix alias should set both the default and the prefix binding
        let schema = "default namespace books = \"urn:example:books\" \
                      start = element catalog { \
                          element books:book { text } \
                      }";
        let f = Fixture::correct(schema);

        // Unqualified element uses default namespace; prefixed element uses same namespace
        f.valid(
            "<catalog xmlns=\"urn:example:books\">\
               <book>text</book>\
             </catalog>",
        );

        // No namespace should be invalid
        f.invalid("<catalog><book>text</book></catalog>");
    }

    #[test]
    fn expected_names_include_namespace() {
        let errs = all_errors(
            r#"namespace foo = "urn:foo"
               start = element foo:root { element foo:child { text } | element child { text } }"#,
            r#"<root xmlns="urn:foo"><wrong xmlns="urn:bar">text</wrong></root>"#,
        );
        assert_eq!(errs[0].expected, ["{urn:foo}child", "child"]);
    }

    #[test]
    fn coverage_disabled_by_default() {
        let f = Fixture::correct("start = element a { empty }");
        let mut v = Case::new(&f.schema);
        v.validate_all(b"<a/>").unwrap();
        assert!(v.v.coverage_report().is_none());
    }

    #[test]
    fn invalid_element_name_reported_as_invalid_name() {
        // Schema accepts any element name, but "b!ad" is not a valid XML NCName
        // (xml-syntax-reader accepts '!' in names since it's not a name-terminator)
        let f = Fixture::correct("start = element * { empty }");
        let mut v = Case::new(&f.schema);
        let err = v.validate_all(b"<b!ad/>").unwrap_err().remove(0);
        assert_eq!(err.kind, "Xml(InvalidName { construct: Element })");
    }

    #[test]
    fn invalid_name_start_char_reported_as_invalid_name() {
        // "1bad" starts with a digit — rejected by xml-syntax-reader as ExpectedName,
        // which the validator maps to InvalidName (not Xml error)
        let f = Fixture::correct("start = element a { empty }");
        let mut v = Case::new(&f.schema);
        let err = v.validate_all(b"<1bad/>").unwrap_err().remove(0);
        assert_eq!(
            err.kind,
            "Xml(InvalidName { construct: ElementOrAttribute })"
        );
    }

    #[test]
    fn invalid_attribute_name_reported_as_invalid_name() {
        // Schema requires an attribute with a specific name plus allows any others;
        // "b@d" is not a valid NCName
        let f = Fixture::correct(
            "start = element a { attribute x { text }, attribute * - x { text }* }",
        );
        let mut v = Case::new(&f.schema);
        let err = v
            .validate_all(b"<a x=\"v\" b@d=\"x\"/>")
            .unwrap_err()
            .remove(0);
        assert_eq!(err.kind, "Xml(InvalidName { construct: Attribute })");
    }

    #[test]
    fn distinct_unknown_names_share_cache_entries() {
        // Names the schema doesn't mention all match the same name classes, so they share
        // derivative cache entries rather than adding entries for every new name
        let f = Fixture::correct(
            "start = element root {
               (element * - known { attribute * { text }* } | element known { empty })*
             }",
        );
        let cache_sizes = |n: usize| {
            let mut doc = String::from(r#"<root xmlns:p="urn:p">"#);
            for i in 0..n {
                doc += &format!(r#"<e{i} a{i}="v" p:b{i}="v"/><p:f{i}/><known/>"#);
            }
            doc += "</root>";
            let mut v = Case::new(&f.schema);
            v.validate_all(doc.as_bytes()).unwrap();
            let inner = v.v.engine.store.inner.borrow();
            (
                inner.start_tag_open_cache.len(),
                inner.start_att_cache.len(),
            )
        };
        assert_eq!(cache_sizes(3), cache_sizes(300));
    }

    #[test]
    fn duplicate_attribute_rejected() {
        let f = Fixture::correct("start = element a { attribute x { text } }");
        let mut v = Case::new(&f.schema);
        let err = v
            .validate_all(b"<a x=\"1\" x=\"2\"/>")
            .unwrap_err()
            .remove(0);
        assert_eq!(err.kind, "Xml(DuplicateAttribute)");
    }

    #[test]
    fn duplicate_expanded_attribute_name_rejected() {
        let f = Fixture::correct("start = element e { attribute * { text }* }");
        let mut v = Case::new(&f.schema);
        let doc = b"<e xmlns:a=\"u\" xmlns:b=\"u\" a:x=\"1\" b:x=\"2\"/>";
        let err = v.validate_all(doc).unwrap_err().remove(0);
        assert_eq!(err.kind, "Xml(DuplicateAttribute)");
        assert_eq!(err.span, 35..38);
    }

    #[test]
    fn same_local_name_in_different_namespaces_accepted() {
        let f = Fixture::correct("start = element e { attribute * { text }* }");
        let mut v = Case::new(&f.schema);
        v.validate_all(b"<e xmlns:a=\"u\" xmlns:b=\"v\" x=\"0\" a:x=\"1\" b:x=\"2\"/>")
            .unwrap();
    }

    #[test]
    fn duplicate_xmlns_rejected() {
        let f = Fixture::correct("default namespace = \"urn:x\" start = element a { empty }");
        let mut v = Case::new(&f.schema);
        let err = v
            .validate_all(b"<a xmlns=\"urn:x\" xmlns=\"urn:y\"/>")
            .unwrap_err()
            .remove(0);
        assert_eq!(err.kind, "Xml(DuplicateAttribute)");
    }

    #[test]
    fn mismatched_end_tag_rejected() {
        let f = Fixture::correct("start = element a { empty }");
        let mut v = Case::new(&f.schema);
        let err = v.validate_all(b"<a></b>").unwrap_err().remove(0);
        assert_eq!(
            err.kind,
            "Xml(MismatchedEndTag { start: Some(Span { start: 1, end: 2 }) })"
        );
        assert_eq!(err.span, 5..6);
    }

    #[test]
    fn end_tag_prefix_must_match() {
        // The names must match literally, even when both prefixes are bound to the same URI.
        let f = Fixture::correct("namespace x = \"urn:x\" start = element x:a { empty }");
        let mut v = Case::new(&f.schema);
        let err = v
            .validate_all(b"<p:a xmlns:p=\"urn:x\" xmlns:q=\"urn:x\"></q:a>")
            .unwrap_err()
            .remove(0);
        assert!(err.kind.starts_with("Xml(MismatchedEndTag"));
    }

    #[test]
    fn stray_end_tag_rejected() {
        let f = Fixture::correct("start = element a { empty }");
        let mut v = Case::new(&f.schema);
        let errs = v.validate_all(b"<a/></a>").unwrap_err();
        assert_eq!(
            errs.last().unwrap().kind,
            "Xml(MismatchedEndTag { start: None })"
        );
    }

    #[test]
    fn unclosed_element_rejected() {
        let f = Fixture::correct("start = element a { element b { empty } }");
        let mut v = Case::new(&f.schema);
        let err = v.validate_all(b"<a><b>").unwrap_err().remove(0);
        assert_eq!(err.kind, "Xml(UnclosedElement)");
        assert_eq!(err.span, 4..5);
    }

    #[test]
    fn missing_root_element_rejected() {
        let f = Fixture::correct("start = element a { empty }");
        for doc in ["", " \n", "<?xml version=\"1.0\"?><!-- c -->"] {
            let mut v = Case::new(&f.schema);
            let err = v.validate_all(doc.as_bytes()).unwrap_err().remove(0);
            assert_eq!(err.kind, "Xml(MissingRootElement)", "{doc:?}");
            let end = doc.len() as u64;
            assert_eq!(err.span, end..end, "{doc:?}");
        }
    }

    #[test]
    fn content_outside_root_rejected() {
        // `element a { text }*` would accept these as content, were they inside an element
        let f = Fixture::correct("start = element a { empty }");
        for (doc, expected) in [
            ("<a/><a/>", "Element"),
            ("x<a/>", "Text"),
            ("<a/>x", "Text"),
            ("<a/>&amp;", "Reference"),
            ("<a/>&#32;", "Reference"),
            ("<a/><![CDATA[]]>", "CdataSection"),
        ] {
            let mut v = Case::new(&f.schema);
            let err = v.validate_all(doc.as_bytes()).unwrap_err().remove(0);
            assert_eq!(
                err.kind,
                format!("Xml(OutsideRootElement {{ construct: {expected} }})"),
                "{doc:?}"
            );
        }
    }

    #[test]
    fn misc_outside_root_accepted() {
        let f = Fixture::correct("start = element a { empty }");
        let mut v = Case::new(&f.schema);
        v.validate_all(b"<?xml version=\"1.0\"?>\n<!-- c --> <?pi?>\r\n<a/>\t<!-- c --><?pi?>\n")
            .unwrap();
    }

    #[test]
    fn invalid_prolog_rejected() {
        let f = Fixture::correct("start = element a { element b { empty }? }");
        let cases = [
            (
                "<?xml version=\"9.9\"?><a/>",
                r#"Unsupported(XmlVersion { version: "9.9" })"#,
                0..21,
            ),
            (
                "<?xml version=\"1.\"?><a/>",
                r#"Unsupported(XmlVersion { version: "1." })"#,
                0..20,
            ),
            (
                "<?xml version=\"1.0a\"?><a/>",
                r#"Unsupported(XmlVersion { version: "1.0a" })"#,
                0..22,
            ),
            (
                " <?xml version=\"1.0\"?><a/>",
                "Xml(MisplacedXmlDeclaration)",
                1..22,
            ),
            (
                "\n<?xml version=\"1.0\"?><a/>",
                "Xml(MisplacedXmlDeclaration)",
                1..22,
            ),
            (
                "<!DOCTYPE a><!DOCTYPE a><a/>",
                "Xml(DuplicateDoctype { first: Span { start: 0, end: 11 } })",
                12..23,
            ),
            ("<a/><!DOCTYPE  a>", "Xml(MisplacedDoctype)", 4..16),
            ("<a><!DOCTYPE a></a>", "Xml(MisplacedDoctype)", 3..14),
            ("<a><b/><!DOCTYPE a></a>", "Xml(MisplacedDoctype)", 7..18),
        ];
        for (doc, expected, expected_span) in cases {
            let mut v = Case::new(&f.schema);
            let err = v.validate_all(doc.as_bytes()).unwrap_err().remove(0);
            assert_eq!(
                (&err.kind[..], &err.span),
                (expected, &expected_span),
                "{doc:?}"
            );
        }
    }

    #[test]
    fn valid_prolog_accepted() {
        let f = Fixture::correct("start = element a { empty }");
        for doc in [
            "<?xml version=\"1.0\"?><a/>",
            "<?xml version='1.1'?><a/>",
            "<?xml version=\"1.10\"?><a/>",
            "\u{FEFF}<?xml version=\"1.0\"?><a/>",
            "<?xml version=\"1.0\"?>\n<!-- c -->\n<!DOCTYPE a>\n<?pi?>\n<a/>",
            "<!DOCTYPE a [ <!ELEMENT a EMPTY> ]><a/>",
        ] {
            let mut v = Case::new(&f.schema);
            v.validate_all(doc.as_bytes())
                .unwrap_or_else(|e| panic!("{doc:?}: {e:?}"));
        }
    }

    #[test]
    fn validator_reusable_after_each_document() {
        let f = Fixture::correct("start = element a { element b { empty } }");
        let mut v = Case::new(&f.schema);
        v.validate_all(b"<a><b/></a>").unwrap();
        v.validate_all(b"<a><b/></a>").unwrap();
        v.validate_all(b"<a><b>").unwrap_err();
        v.validate_all(b"<a><b/></a>").unwrap();
    }

    #[test]
    fn invalid_utf8_in_text_rejected() {
        // Schema permits any text — we must still reject malformed UTF-8.
        let f = Fixture::correct("start = element a { text }");
        let mut v = Case::new(&f.schema);
        // 0xC0 is an invalid UTF-8 lead byte (overlong encoding).
        let bad = b"<a>hello\xC0world</a>";
        let err = v.validate_all(bad).unwrap_err().remove(0);
        assert_eq!(err.kind, "Xml(InvalidUtf8 { within: Text })");
    }

    #[test]
    fn invalid_utf8_in_text_under_fixed_point_pattern_rejected() {
        // the validator ignores the content entirely when matching `text`;
        // invalid UTF-8 must still be reported, as the document is not well-formed
        let f = Fixture::correct("start = element a { text }");
        let mut v = Case::new(&f.schema);
        // Lone continuation byte — invalid UTF-8.
        let bad = b"<a>\x80</a>";
        let err = v.validate_all(bad).unwrap_err().remove(0);
        assert_eq!(err.kind, "Xml(InvalidUtf8 { within: Text })");
    }

    #[test]
    fn invalid_utf8_in_cdata_rejected() {
        let f = Fixture::correct("start = element a { text }");
        let mut v = Case::new(&f.schema);
        let bad = b"<a><![CDATA[\xFF]]></a>";
        let err = v.validate_all(bad).unwrap_err().remove(0);
        assert_eq!(err.kind, "Xml(InvalidUtf8 { within: CdataSection })");
    }

    fn first_error(doc: &[u8]) -> Reported {
        let f = Fixture::correct("start = element a { attribute * { text }*, text }");
        let mut v = Case::new(&f.schema);
        v.validate_all(doc).unwrap_err().remove(0)
    }

    #[test]
    fn illegal_chars_rejected() {
        let cases: &[(&[u8], &str, u32, u64)] = &[
            (b"<a>x\x00y</a>", "Text", 0, 4),
            (b"<a>\x01</a>", "Text", 1, 3),
            (b"<a>\x1F</a>", "Text", 0x1F, 3),
            (b"<a>\x0B</a>", "Text", 0xB, 3),
            (b"<a>\xEF\xBF\xBE</a>", "Text", 0xFFFE, 3),
            (b"<a>\xEF\xBF\xBF</a>", "Text", 0xFFFF, 3),
            (b"<a><![CDATA[\x00]]></a>", "CdataSection", 0, 12),
            (b"<a x='\x07'/>", "AttributeValue", 7, 6),
            (b"<a><!--\x00--></a>", "Comment", 0, 7),
            (b"<!--\x0C--><a/>", "Comment", 0xC, 4),
            (b"<a/><!--\xEF\xBF\xBF-->", "Comment", 0xFFFF, 8),
            (b"<a><?pi \x00?></a>", "ProcessingInstruction", 0, 8),
        ];
        for &(doc, within, code_point, offset) in cases {
            let err = first_error(doc);
            let expected =
                format!("Xml(IllegalChar {{ code_point: {code_point}, within: {within} }})");
            assert_eq!((err.kind, err.span.start), (expected, offset), "{doc:?}");
        }
    }

    #[test]
    fn illegal_char_refs_rejected() {
        let cases = [
            ("<a>&#0;</a>", 0),
            ("<a>&#x0;</a>", 0),
            ("<a>&#8;</a>", 8),
            ("<a>&#x1F;</a>", 0x1F),
            ("<a>&#xD800;</a>", 0xD800),
            ("<a>&#xDFFF;</a>", 0xDFFF),
            ("<a>&#xFFFE;</a>", 0xFFFE),
            ("<a>&#xFFFF;</a>", 0xFFFF),
            ("<a>&#x110000;</a>", 0x110000),
            ("<a x='&#0;'/>", 0),
            ("<a x='&#xFFFF;'/>", 0xFFFF),
        ];
        for (doc, code_point) in cases {
            let err = first_error(doc.as_bytes());
            assert_eq!(
                err.kind,
                format!("Xml(IllegalCharRef {{ code_point: {code_point} }})"),
                "{doc}"
            );
        }
    }

    #[test]
    fn cdata_with_leading_whitespace() {
        let f = Fixture::correct("start = element Data { element a { xsd:string } }");
        f.valid("<Data>\n    <a>\n      <![CDATA[my_test_data]]>\n    </a>\n</Data>");
        f.valid("<Data><a> <![CDATA[my_test_data]]></a></Data>");
        f.valid("<Data><a><![CDATA[my_test_data]]> </a></Data>");
    }

    #[test]
    fn invalid_utf8_in_attribute_value_rejected() {
        // Schema accepts any text in attribute — must still reject malformed UTF-8.
        let f = Fixture::correct("start = element a { attribute x { text } }");
        let mut v = Case::new(&f.schema);
        let bad = b"<a x=\"hi\xC0there\"/>";
        let err = v.validate_all(bad).unwrap_err().remove(0);
        assert_eq!(err.kind, "Xml(InvalidUtf8 { within: AttributeValue })");
    }

    #[test]
    fn invalid_utf8_in_xmlns_uri_rejected() {
        // xmlns URI is an attribute value — bad UTF-8 must be rejected even
        // though no schema URI comparison would ever hit it.
        let f = Fixture::correct("start = element a { empty }");
        let mut v = Case::new(&f.schema);
        let bad = b"<a xmlns:foo=\"urn:\xFFbad\"/>";
        let err = v.validate_all(bad).unwrap_err().remove(0);
        assert_eq!(err.kind, "Xml(InvalidUtf8 { within: AttributeValue })");
    }

    #[test]
    fn utf8_byte_order_mark_skipped() {
        let f = Fixture::correct("start = element a { text }");
        f.valid("\u{FEFF}<a>x</a>");
        f.valid("\u{FEFF}<?xml version='1.0' encoding='UTF-8'?><a>x</a>");
    }

    #[test]
    fn spans_after_byte_order_mark_are_offsets_in_the_document() {
        let f = Fixture::correct("start = element a { empty }");
        let mut v = Case::new(&f.schema);
        let err = v.validate_all(b"\xEF\xBB\xBF<b/>").unwrap_err().remove(0);
        assert_eq!(err.span, 4..5);
    }

    #[test]
    fn utf8_compatible_declared_encodings_accepted() {
        let f = Fixture::correct("start = element a { text }");
        for enc in ["UTF-8", "utf-8", "US-ASCII", "ascii"] {
            f.valid(&format!("<?xml version='1.0' encoding='{enc}'?><a>x</a>"));
        }
        f.valid("<?xml version='1.0'?><a>x</a>");
    }

    #[test]
    fn other_declared_encodings_rejected() {
        let f = Fixture::correct("start = element a { text }");
        let mut v = Case::new(&f.schema);
        // Rejected even though this content reads the same as UTF-8
        let doc = b"<?xml version='1.0' encoding='ISO-8859-1'?><a>x</a>";
        let errors = v.validate_all(doc).unwrap_err();
        assert_eq!(errors.len(), 1, "got {errors:?}");
        assert_eq!(
            errors[0].kind,
            r#"Unsupported(Encoding { encoding: "ISO-8859-1" })"#
        );
        assert_eq!(errors[0].span, 0..5);

        // A UTF-8 byte order mark does not excuse a declaration naming another encoding
        let doc = b"\xEF\xBB\xBF<?xml version='1.0' encoding='windows-1252'?><a/>";
        let errors = v.validate_all(doc).unwrap_err();
        assert_eq!(
            errors[0].kind,
            r#"Unsupported(Encoding { encoding: "windows-1252" })"#
        );
        assert_eq!(errors[0].span, 3..8);
    }

    #[test]
    fn text_not_allowed_diagnostic_uses_text_span() {
        // When buffered text is rejected, the error span should cover the text
        // run, not the surrounding element.
        let f = Fixture::correct("start = element a { empty }");
        let mut v = Case::new(&f.schema);
        let xml = b"<a>nope</a>";
        let err = v.validate_all(xml).unwrap_err().remove(0);
        assert_eq!(
            err.kind,
            "Schema(NotAllowed(NotAllowed { event: Text, .. }))"
        );
        assert_eq!(err.source, "nope");
    }

    /// Runs `f` on its own thread, failing if it does not finish within `secs`, so that a
    /// regression to exponential behaviour fails the test rather than hanging it.
    fn within_deadline(secs: u64, f: impl FnOnce() + Send + 'static) {
        let (tx, rx) = std::sync::mpsc::channel();
        std::thread::spawn(move || {
            f();
            let _ = tx.send(());
        });
        match rx.recv_timeout(std::time::Duration::from_secs(secs)) {
            Ok(()) => {}
            Err(std::sync::mpsc::RecvTimeoutError::Timeout) => {
                panic!("did not finish within {secs}s")
            }
            // The worker panicked; its own message has already been printed.
            Err(std::sync::mpsc::RecvTimeoutError::Disconnected) => panic!("worker panicked"),
        }
    }

    /// A schema whose pattern is a DAG in which each define is referenced twice by the next,
    /// so that an unmemoized walk of it visits 2^depth paths.
    fn doubling_schema(depth: usize) -> String {
        let mut s = format!("start = element s {{ d{depth} }}\nd0 = element x {{ empty }}?\n");
        for i in 1..=depth {
            s.push_str(&format!("d{i} = d{prev}, d{prev}\n", prev = i - 1));
        }
        s
    }

    // https://github.com/dholroyd/relaxng-rust/issues/35
    #[test]
    fn whitespace_text_deriv_is_memoized() {
        within_deadline(10, || {
            let f = Fixture::correct(&doubling_schema(40));
            f.valid("<s> \n\t</s>");
        });
    }

    // Results that consult a datatype aren't kept across calls, so rely on the per-call memo.
    // Datatypes can't be grouped (§7.2), so here the sharing is through `except` instead:
    // each level refers to the one below twice.  Levels alternately match and reject " ".
    #[test]
    fn whitespace_text_deriv_through_datatype_is_memoized() {
        within_deadline(10, || {
            let depth = 40;
            let mut schema = format!(
                "start = element s {{ d{depth} }}\nd0 = xsd:string {{ maxLength = \"4\" }}\n"
            );
            for i in 1..=depth {
                let prev = i - 1;
                schema.push_str(&format!(
                    "d{i} = (xsd:string - d{prev}) | (xsd:token - d{prev})\n"
                ));
            }
            Fixture::correct(&schema).valid("<s> </s>");
        });
    }

    // Empty content is matched as an empty text node, so takes the same path as whitespace.
    #[test]
    fn empty_element_text_deriv_is_memoized() {
        within_deadline(10, || {
            let f = Fixture::correct(&doubling_schema(40));
            f.valid("<s></s>");
            f.valid("<s/>");
        });
    }

    // The whitespace memo must not conflate different whitespace strings, since a datatype
    // can tell them apart.  One validator is reused so the second document sees the cache
    // the first one filled.
    #[test]
    fn whitespace_text_memo_distinguishes_whitespace_strings() {
        let f = Fixture::correct(
            "start = element s { (xsd:string { length = \"1\" }, attribute a { xsd:string { length = \"1\" } }) }",
        );
        let mut v = Case::new(&f.schema);
        assert!(v.validate_all(br#"<s a=" "> </s>"#).is_ok());
        assert!(v.validate_all(br#"<s a=" ">  </s>"#).is_err());
        assert!(v.validate_all(br#"<s a="  "> </s>"#).is_err());
        assert!(v.validate_all(br#"<s a=" "> </s>"#).is_ok());
    }

    // https://github.com/dholroyd/relaxng-rust/issues/35 — deriving whitespace between the
    // children of an interleave rebuilt the pattern each time, multiplying the states reached
    // until the pattern table overflowed and this valid document was rejected.
    #[test]
    fn indented_interleave_children_are_valid() {
        let mut schema = String::from(
            "start = element s { e0* & e1* & e2* & e3* & e4* & e5* & e6* & e7* & e8* & e9* }\n",
        );
        for i in 0..10 {
            schema.push_str(&format!("e{i} = element e{i} {{ empty }}\n"));
        }
        let mut doc = String::from("<s>");
        for i in 0..200 {
            doc.push_str(&format!("\n  <e{}/>", (i * 7) % 10));
        }
        doc.push_str("\n</s>");
        Fixture::correct(&schema).valid(&doc);
    }

    // Text is checked by value only where an element's content may match data, as Jing does
    // (its "text typed" content, the spec's simple content type).
    #[test]
    fn text_typed_flag() {
        use crate::validator::schema::{PAT_EMPTY, Pat, PatternStore};
        let cases = [
            ("xsd:int", true),
            ("\"a\" | \"b\"", true),
            ("list { xsd:token* }", true),
            ("xsd:string - \"x\"", true),
            ("xsd:int?", true),
            // Data outranks elements in a choice: either may match
            ("xsd:int | element y { empty }", true),
            ("attribute a { xsd:int }, xsd:int", true),
            ("text", false),
            ("empty", false),
            ("mixed { element y { empty } }", false),
            ("(text | element y { empty })*", false),
            ("element y { xsd:int }+", false),
            // An attribute's value is not content
            ("attribute a { xsd:int }, element y { empty }", false),
        ];
        for (content, typed) in cases {
            let f = Fixture::correct(&format!("start = element x {{ {content} }}"));
            let store = PatternStore::new(&f.schema);
            let start = f.schema.start();
            let Pat::Element(_, c) = store.patt(start) else {
                panic!("start should be an element, for {content}");
            };
            assert_eq!(store.patt(c).is_text_typed(), typed, "content {content}");
            // Inside the element, the state is `After(content, …)`, which takes the content's flag
            let after = store.after(c, PAT_EMPTY).unwrap();
            assert_eq!(
                store.patt(after).is_text_typed(),
                typed,
                "After of {content}"
            );
            assert!(!store.patt(after).is_nullable());
        }
    }

    #[test]
    fn has_attributes_flag() {
        use crate::validator::schema::{PAT_EMPTY, Pat, PatternStore};
        let cases = [
            ("attribute a { text }", true),
            ("attribute a { text }?, element y { empty }", true),
            ("element y { empty } | (text & attribute a { text })", true),
            ("attribute * { text }+", true),
            ("empty", false),
            ("text", false),
            ("xsd:int", false),
            // An attribute of a child element is not the element's own
            ("(text | element y { attribute a { text } })*", false),
        ];
        for (content, expected) in cases {
            let f = Fixture::correct(&format!("start = element x {{ {content} }}"));
            let store = PatternStore::new(&f.schema);
            let Pat::Element(_, c) = store.patt(f.schema.start()) else {
                panic!("start should be an element, for {content}");
            };
            assert_eq!(store.patt(c).has_attributes(), expected, "{content}");
            let after = store.after(c, PAT_EMPTY).unwrap();
            assert_eq!(
                store.patt(after).has_attributes(),
                expected,
                "After of {content}"
            );
        }
    }

    /// The errors from validating `xml` against `schema`, rendered for comparison.
    fn text_errors(schema: &str, xml: &str) -> Vec<String> {
        let f = Fixture::correct(schema);
        let mut v = Case::new(&f.schema);
        match v.validate_all(xml.as_bytes()) {
            Ok(()) => vec![],
            Err(errors) => errors.iter().map(|e| format!("{e:?}")).collect(),
        }
    }

    // Text followed by a child element can only match `text`, even where the content could
    // otherwise be data, so it is not checked against the datatype (spec section 7.2)
    #[test]
    fn typed_text_before_child_is_untyped() {
        let f = Fixture::correct("start = element x { xsd:int | element y { empty } }");
        f.valid("<x>5</x>");
        f.valid("<x> <!-- c --> <y/></x>");
        f.invalid("<x>abc</x>");
        f.invalid("<x>5<y/></x>");
        // The text is reported, not the element after it
        let errors = text_errors(
            "start = element x { xsd:int | element y { empty } }",
            "<x>5<y/></x>",
        );
        assert_eq!(errors.len(), 1, "{errors:?}");
        assert!(errors[0].contains("event: Text"), "{errors:?}");
        assert!(errors[0].contains("span: 3..4, "), "{errors:?}");
    }

    // Once an element has had a child, the rest of its text is untyped
    #[test]
    fn text_after_child_is_untyped() {
        let f = Fixture::correct("start = element x { xsd:int | (element y { empty }, text) }");
        f.valid("<x>5</x>");
        f.valid("<x><y/>not a number</x>");
        f.invalid("<x>not a number</x>");
    }

    // Typed text is checked against the namespaces of the element it is in
    #[test]
    fn typed_text_uses_its_elements_namespaces() {
        let f = Fixture::correct("start = element x { element y { xsd:QName }* }");
        f.valid("<x><y xmlns:p='urn:p'>p:a</y><y>b</y></x>");
        f.invalid("<x xmlns:p='urn:p'><y xmlns:q='urn:q'>q:a</y><y>q:b</y></x>");
    }

    // An untyped run is matched once, and an error in it covers the whole run, including
    // pieces split up by references, CDATA sections and comments
    #[test]
    fn untyped_text_error_covers_the_run() {
        let schema = "start = element x { element y { empty }* }";
        let errors = text_errors(schema, "<x> a&amp;<![CDATA[b]]><!-- c -->d <y/></x>");
        assert_eq!(errors.len(), 1, "{errors:?}");
        assert!(errors[0].contains("event: Text"), "{errors:?}");
        assert!(errors[0].contains("span: 3..35, "), "{errors:?}");
        // Whitespace between elements is ignored
        Fixture::correct(schema).valid("<x>\n  <y/>\n  <y/>\n</x>");
    }

    /// Checks each `(content, document, valid)` case, with `content` as the content of the
    /// root element `r`.  The expected results are Jing's.
    fn check_jing_cases(cases: &[(&str, &str, bool)]) {
        let mut wrong = vec![];
        for &(content, doc, valid) in cases {
            let f = Fixture::correct(&format!("start = element r {{ {content} }}"));
            let mut v = Case::new(&f.schema);
            if v.validate_all(doc.as_bytes()).is_ok() != valid {
                wrong.push(format!("{content}  {doc}  should be valid: {valid}"));
            }
        }
        assert!(wrong.is_empty(), "{}", wrong.join("\n"));
    }

    // A list sees the whole text of its element at once, joined across comments, CDATA sections
    // and references, so it is derived as the spec defines, with no allowance for seeing it in
    // parts
    #[test]
    fn list_matches_whole_text() {
        let pair = "element x { list { xsd:int, xsd:int } }*";
        let star = "element x { list { xsd:int* } }*";
        let or_element = "element x { list { xsd:int* } | element y { empty } }";
        check_jing_cases(&[
            (pair, "<r><x>1 2</x></r>", true),
            (pair, "<r><x> 1\n2 </x></r>", true),
            (pair, "<r><x>1</x></r>", false),
            (pair, "<r><x>1 2 3</x></r>", false),
            (pair, "<r><x>1<!--c--> 2</x></r>", true),
            (pair, "<r><x>1<![CDATA[ 2]]></x></r>", true),
            (pair, "<r><x>1&#x20;2</x></r>", true),
            (star, "<r><x/><x></x><x> </x><x>1 2 3</x></r>", true),
            // Text alongside a child element can't be a list
            (or_element, "<r><x>1 <y/></x></r>", false),
            (or_element, "<r><x> <y/> </x></r>", true),
            ("attribute a { list { xsd:int+ } }", "<r a='1 2'/>", true),
            ("attribute a { list { xsd:int+ } }", "<r a=' '/>", false),
            ("attribute a { list { xsd:int* } }", "<r a=' '/>", true),
        ]);
    }

    // An element whose only content is whitespace matches if it would match either with the
    // whitespace or without it (spec section 6.2.9; the "with or without stripping" rule of
    // "An algorithm for RELAX NG validation")
    #[test]
    fn whitespace_only_content_matches_with_or_without_it() {
        check_jing_cases(&[
            ("element x { empty }*", "<r><x/><x></x><x> \n</x></r>", true),
            ("element x { empty }*", "<r><x>a</x></r>", false),
            // Without stripping, the token is empty; with it, there is no token at all
            (
                "element x { xsd:token { minLength = '1' } }",
                "<r><x> </x></r>",
                false,
            ),
            // Without stripping, the string is long enough
            (
                "element x { xsd:string { minLength = '1' } }",
                "<r><x> </x></r>",
                true,
            ),
            (
                "element x { xsd:string { minLength = '1' } }",
                "<r><x/></r>",
                false,
            ),
            // With stripping, `empty` matches
            (
                "element x { empty | xsd:token { minLength = '1' } }",
                "<r><x> </x></r>",
                true,
            ),
            (
                "element x { empty | xsd:token { minLength = '1' } }",
                "<r><x>a</x></r>",
                true,
            ),
            (
                "element x { xsd:string { maxLength = '0' } }",
                "<r><x> </x></r>",
                false,
            ),
            (
                "element x { xsd:string { maxLength = '0' } }",
                "<r><x/></r>",
                true,
            ),
            (
                "element x { xsd:int | element y { empty } }",
                "<r><x> </x></r>",
                false,
            ),
            (
                "element x { xsd:int | element y { empty } }",
                "<r><x> <y/> </x></r>",
                true,
            ),
            (
                "element x { element y { empty }* }*",
                "<r><x> </x><x/></r>",
                true,
            ),
        ]);
    }

    #[test]
    fn schema_errors_name_the_element_and_attribute() {
        let f = Fixture::correct(
            r#"default namespace = "urn:d"
               namespace p = "urn:p"
               start = element r {
                 element p:a { attribute p:x { xsd:int }?, attribute y { text }? }*,
                 element n { xsd:int }*,
                 element m { attribute z { text }, element k { empty }, empty }*
               }"#,
        );
        #[track_caller]
        fn check(f: &Fixture, content: &str, expected: &[(&str, &str)]) {
            let start = r#"<r xmlns="urn:d" xmlns:p="urn:p">"#;
            let doc = format!("{start}{content}</r>");
            let mut v = Case::new(&f.schema);
            let _ = v.validate_slice(doc.as_bytes());
            let about: Vec<_> = v.errors[0]
                .about
                .iter()
                .map(|(name, offset)| (name.as_str(), &doc[*offset as usize..]))
                .collect();
            assert_eq!(about.len(), expected.len(), "{about:?}");
            for ((name, at), (expected_name, expected_at)) in about.iter().zip(expected) {
                assert_eq!(name, expected_name);
                assert!(at.starts_with(expected_at), "{at}");
            }
        }
        let r = ("{urn:d}r", "r xmlns=");
        check(&f, "<bad/>", &[("{urn:d}bad", "bad/>")]);
        check(
            &f,
            "<q:bad xmlns:q='urn:q'/>",
            &[("{urn:q}q:bad", "q:bad ")],
        );
        let a = ("{urn:p}p:a", "p:a ");
        check(&f, "<p:a w='1'/>", &[a, ("{}w", "w=")]);
        check(&f, "<p:a y='' p:x='no'/>", &[a, ("{urn:p}p:x", "p:x=")]);
        // Text is found to be wrong only once a child has started, which must not be blamed, nor
        // change what the namespace is taken to be
        check(&f, "text<p:a xmlns='urn:other'/>", &[r]);
        check(
            &f,
            "<n>1<p:a xmlns='urn:other'/></n>",
            &[("{urn:d}n", "n>")],
        );
        check(&f, "<n>no</n>", &[("{urn:d}n", "n>no")]);
        check(&f, "<n></n>", &[("{urn:d}n", "n></")]);
        check(&f, "<m><k/></m>", &[("{urn:d}m", "m><k")]);
        check(&f, "<m z=''/>", &[("{urn:d}m", "m z")]);
        check(&f, "<m z=''><k/>text</m>", &[("{urn:d}m", "m z")]);
        check(&f, "<m z=''></m>", &[("{urn:d}m", "m z")]);
    }
}
