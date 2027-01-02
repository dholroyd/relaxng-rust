use crate::syntax::types;
use crate::syntax::types::*;
use std::borrow::Cow;
use std::fmt;
use std::ops::Range;

const MAX_RECURSION_DEPTH: usize = 30;

type ParseResult<T> = Result<T, Box<CompactError>>;

// per https://www.oasis-open.org/committees/relax-ng/compact-20021121.html

// TODO:
//  - the spec (Appendix A, sections 2.1 and 2.2) allows UTF-16 input (detected by a byte
//    order mark, or specified by metadata such as a MIME charset), and supports a leading byte
//    order mark in UTF-8.  We only support only UTF-8 without a BOM. It's not clear that
//    there is a real-world need for anything else.

/// Maps byte offsets in preprocessed text (see [`preprocess`]) back to offsets in the original
/// source.
///
/// Each entry `(decoded, original)` records offsets at which the two texts realign after a
/// transformation that changed the length of the text (an escape sequence, or a CR LF pair).
/// Between entries, the two texts correspond byte for byte.
#[derive(Clone, Copy, Default, Debug)]
struct SourceMap<'a>(&'a [(usize, usize)]);

/// The entries from which a [`SourceMap`] is built.
type OffsetPairs = Vec<(usize, usize)>;

impl SourceMap<'_> {
    fn original(&self, decoded: usize) -> usize {
        if self.0.is_empty() {
            return decoded;
        }
        match self.0.partition_point(|&(d, _)| d <= decoded) {
            0 => decoded,
            i => {
                let (d, o) = self.0[i - 1];
                o + (decoded - d)
            }
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Keyword {
    Attribute,
    Datatypes,
    Default,
    Div,
    Element,
    Empty,
    External,
    Grammar,
    Include,
    Inherit,
    List,
    Mixed,
    Namespace,
    NotAllowed,
    Parent,
    Start,
    String,
    Text,
    Token,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum TokenKind {
    /// An NCName that isn't a keyword
    Name,
    Keyword(Keyword),
    /// `\` NCName
    QuotedName,
    /// NCName `:` NCName, with the offset of the colon
    CName(usize),
    /// NCName `:*`
    NsName,
    /// One literal segment, with the length of its quotes
    Literal(usize),
    /// A literal segment with no closing quote
    Unterminated,
    /// A `##` line
    Documentation,
    Assign,
    AssignChoice,
    AssignInterleave,
    Comma,
    Ampersand,
    Bar,
    Question,
    Star,
    Plus,
    Minus,
    Tilde,
    Follow,
    OpenParen,
    CloseParen,
    OpenBrace,
    CloseBrace,
    OpenBracket,
    CloseBracket,
    Unknown,
    Eof,
}

/// The offsets are those in the preprocessed text
#[derive(Debug, Clone, Copy)]
struct Token {
    kind: TokenKind,
    start: usize,
    end: usize,
}

/// The first token at or after `pos`.  Whitespace is only needed between tokens that would
/// otherwise run together, e.g. two NCNames.
fn next_token(text: &str, pos: usize) -> Token {
    use TokenKind::*;
    let bytes = text.as_bytes();
    let start = skip_separators(bytes, pos);
    let token = |kind, len| Token {
        kind,
        start,
        end: start + len,
    };
    let Some(&b) = bytes.get(start) else {
        return token(Eof, 0);
    };
    let next = bytes.get(start + 1).copied();
    match b {
        b'=' => token(Assign, 1),
        b'|' if next == Some(b'=') => token(AssignChoice, 2),
        b'|' => token(Bar, 1),
        b'&' if next == Some(b'=') => token(AssignInterleave, 2),
        b'&' => token(Ampersand, 1),
        b',' => token(Comma, 1),
        b'?' => token(Question, 1),
        b'*' => token(Star, 1),
        b'+' => token(Plus, 1),
        b'-' => token(Minus, 1),
        b'~' => token(Tilde, 1),
        b'(' => token(OpenParen, 1),
        b')' => token(CloseParen, 1),
        b'{' => token(OpenBrace, 1),
        b'}' => token(CloseBrace, 1),
        b'[' => token(OpenBracket, 1),
        b']' => token(CloseBracket, 1),
        b'>' if next == Some(b'>') => token(Follow, 2),
        b'#' => token(Documentation, line_end(bytes, start) - start),
        b'"' | b'\'' => literal_token(text, start),
        b'\\' => match nc_name_end(text, start + 1) {
            Some(end) => token(QuotedName, end - start),
            None => token(Unknown, 1),
        },
        _ => {
            let Some(end) = nc_name_end(text, start) else {
                let c = text[start..].chars().next().unwrap();
                return token(Unknown, c.len_utf8());
            };
            if bytes.get(end) == Some(&b':') {
                if let Some(local_end) = nc_name_end(text, end + 1) {
                    return token(CName(end), local_end - start);
                }
                if bytes.get(end + 1) == Some(&b'*') {
                    return token(NsName, end + 2 - start);
                }
            }
            match keyword(&text[start..end]) {
                Some(k) => token(Keyword(k), end - start),
                None => token(Name, end - start),
            }
        }
    }
}

/// A recursive descent parser, with a single token of lookahead.
///
/// The text being parsed is the output of [`preprocess`], so offsets in it may differ from those
/// in the original source.  Those that end up in the AST or in errors are translated by
/// [`Parser::span`].
struct Parser<'a> {
    text: &'a str,
    map: SourceMap<'a>,
    token: Token,
    /// The end of the token before `token`
    previous_end: usize,
    depth: usize,
}

impl<'a> Parser<'a> {
    fn new(text: &'a str, map: &'a [(usize, usize)]) -> Self {
        Parser {
            text,
            map: SourceMap(map),
            token: next_token(text, 0),
            previous_end: 0,
            depth: 0,
        }
    }

    fn advance_to(&mut self, end: usize) {
        self.previous_end = end;
        self.token = next_token(self.text, end);
    }

    fn bump(&mut self) -> Token {
        let token = self.token;
        self.advance_to(token.end);
        token
    }

    fn eat(&mut self, kind: TokenKind) -> bool {
        let found = self.token.kind == kind;
        if found {
            self.bump();
        }
        found
    }

    fn expect(&mut self, kind: TokenKind, expected: &'static str) -> ParseResult<()> {
        if self.eat(kind) {
            Ok(())
        } else {
            Err(self.unexpected(&[expected]))
        }
    }

    /// The range between two offsets, as byte offsets in the original source
    fn span(&self, start: usize, end: usize) -> Range<usize> {
        self.map.original(start)..self.map.original(end)
    }

    fn span_from(&self, start: usize) -> Range<usize> {
        self.span(start, self.previous_end)
    }

    fn token_span(&self, token: Token) -> Range<usize> {
        self.span(token.start, token.end)
    }

    fn token_text(&self, token: Token) -> &'a str {
        &self.text[token.start..token.end]
    }

    #[cold]
    fn syntax_error(&self, kind: SyntaxErrorKind) -> Box<CompactError> {
        Box::new(CompactError::Syntax {
            span: self.token_span(self.token),
            kind: SyntaxError(kind),
        })
    }

    #[cold]
    fn unexpected(&self, expected: &[&'static str]) -> Box<CompactError> {
        let text = self.token_text(self.token);
        let found = match self.token.kind {
            TokenKind::Unterminated => {
                return self.syntax_error(SyntaxErrorKind::UnterminatedLiteral);
            }
            TokenKind::Eof => "end of file".to_string(),
            TokenKind::Literal(_) => "a string literal".to_string(),
            TokenKind::Documentation => "a `##` documentation comment".to_string(),
            TokenKind::Keyword(_) => format!("keyword `{text}`"),
            _ => format!("`{text}`"),
        };
        self.syntax_error(SyntaxErrorKind::Unexpected {
            expected: expected.to_vec(),
            found,
        })
    }

    /// For when a pattern has ended, but is not followed by `closer`
    #[cold]
    fn unexpected_after_pattern(
        &self,
        pattern: &Pattern,
        closer: &'static str,
    ) -> Box<CompactError> {
        // a different operator to the pattern's own would need parentheses
        let mut pattern = pattern;
        while let Pattern::Annotated(_, inner) = pattern {
            pattern = inner;
        }
        match pattern {
            Pattern::ListPair(..) => self.unexpected(&["`,`", closer]),
            Pattern::InterleavePair(..) => self.unexpected(&["`&`", closer]),
            Pattern::ChoicePair(..) => self.unexpected(&["`|`", closer]),
            _ => self.unexpected(&["`,`", "`&`", "`|`", closer]),
        }
    }

    fn enter(&mut self) -> ParseResult<()> {
        if self.depth >= MAX_RECURSION_DEPTH {
            return Err(self.syntax_error(SyntaxErrorKind::TooDeep));
        }
        self.depth += 1;
        Ok(())
    }

    fn leave(&mut self) {
        self.depth -= 1;
    }

    #[cold]
    fn except_needs_parentheses(&self, op: Token) -> Box<CompactError> {
        Box::new(CompactError::ExceptNeedsParentheses {
            span: self.token_span(op),
        })
    }

    fn nc_name(&self, start: usize, end: usize) -> NcName {
        NcName(self.span(start, end), self.text[start..end].to_string())
    }
}

/// Character substituted for an escaped line feed (`\x{A}`) in preprocessed text, so that the
/// tokeniser can tell it apart from a newline in the source text.  The spec allows the former,
/// but not the latter, inside single-line literals.  U+FFFF is not a legal XML character, and
/// [`preprocess`] rejects it in the source text, so it can't be confused with real input.
const ESCAPED_LF: char = '\u{FFFF}';

/// Problems with the source text found before tokenisation, by [`preprocess`].
///
/// Spans are byte offsets in the original source.
#[derive(Debug, Clone, PartialEq)]
pub enum InputError {
    /// A character in the source text that isn't a legal XML 1.0 `Char`.
    InvalidChar { span: Range<usize>, ch: char },
    /// A `\x{` sequence that doesn't form a complete escape sequence.
    MalformedEscape {
        span: Range<usize>,
        problem: EscapeProblem,
    },
    /// A well-formed escape sequence whose value isn't a legal XML 1.0 `Char`.
    InvalidEscapedChar { span: Range<usize>, code: u32 },
}

#[derive(Debug, Clone, PartialEq)]
pub enum EscapeProblem {
    /// The input ended before the closing `}`.
    Unterminated,
    /// No hex digits between the braces.
    Empty,
    /// Something other than a hex digit or `}` followed the opening `{`.
    NonHexDigit(char),
    /// The value exceeds the maximum Unicode code point, U+10FFFF.
    OutOfRange,
}

impl InputError {
    pub fn span(&self) -> Range<usize> {
        match self {
            InputError::InvalidChar { span, .. }
            | InputError::MalformedEscape { span, .. }
            | InputError::InvalidEscapedChar { span, .. } => span.clone(),
        }
    }

    fn offset_by(mut self, by: usize) -> Self {
        match &mut self {
            InputError::InvalidChar { span, .. }
            | InputError::MalformedEscape { span, .. }
            | InputError::InvalidEscapedChar { span, .. } => {
                span.start += by;
                span.end += by;
            }
        }
        self
    }
}

impl fmt::Display for InputError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            InputError::InvalidChar { ch, .. } => write!(
                f,
                "character U+{:04X} is not allowed in a schema (not a legal XML character)",
                *ch as u32
            ),
            InputError::MalformedEscape { problem, .. } => match problem {
                EscapeProblem::Unterminated => {
                    f.write_str("unterminated escape sequence (missing '}')")
                }
                EscapeProblem::Empty => f.write_str("empty escape sequence (no hex digits)"),
                EscapeProblem::NonHexDigit(c) => write!(
                    f,
                    "invalid character {c:?} in escape sequence; expected a hex digit or '}}'"
                ),
                EscapeProblem::OutOfRange => f.write_str(
                    "escape sequence value exceeds the maximum Unicode code point, 10FFFF",
                ),
            },
            InputError::InvalidEscapedChar { code, .. } => {
                if char::from_u32(*code).is_some() {
                    write!(
                        f,
                        "escape sequence denotes U+{code:04X}, which is not a legal XML character"
                    )
                } else {
                    write!(
                        f,
                        "escape sequence denotes U+{code:04X}, a surrogate code point, which is not a legal XML character"
                    )
                }
            }
        }
    }
}

impl std::error::Error for InputError {}

/// Why schema text could not be parsed.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SyntaxError(SyntaxErrorKind);

#[derive(Debug, Clone, PartialEq, Eq)]
enum SyntaxErrorKind {
    TooDeep,
    UnterminatedLiteral,
    Unexpected {
        expected: Vec<&'static str>,
        found: String,
    },
}

impl fmt::Display for SyntaxError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.0 {
            SyntaxErrorKind::TooDeep => f.write_str("Expression is too deeply nested"),
            SyntaxErrorKind::UnterminatedLiteral => f.write_str("Unterminated string literal"),
            SyntaxErrorKind::Unexpected { expected, found } => {
                f.write_str("Expected ")?;
                for (i, what) in expected.iter().enumerate() {
                    if i > 0 {
                        f.write_str(if i + 1 == expected.len() {
                            " or "
                        } else {
                            ", "
                        })?;
                    }
                    f.write_str(what)?;
                }
                write!(f, ", found {found}")
            }
        }
    }
}

impl std::error::Error for SyntaxError {}

/// Error from [`parse`].
#[derive(Debug)]
pub enum CompactError {
    /// The source text was rejected before tokenisation.
    Input(InputError),
    /// The text could not be parsed.  The span is in original source offsets.
    Syntax {
        span: Range<usize>,
        kind: SyntaxError,
    },
    /// An operator applied to a `-` (except) expression without parentheses; the span is that of
    /// the operator.
    ExceptNeedsParentheses { span: Range<usize> },
    /// Different binary operators (`,`, `&` and `|`) combined without parentheses, which the
    /// syntax has no precedence rules for.  The spans are those of an operator, and of the first
    /// that differs from it.
    MixedOperators {
        first: Range<usize>,
        second: Range<usize>,
    },
    /// An annotation that would translate to a second top-level element: a follow annotation
    /// (`>>`) on the top-level pattern, or an annotation element on a top-level value; the span is
    /// that of the annotation.
    TopLevelFollowAnnotation { span: Range<usize> },
}

/// Resolve a single `\x{N}` escape sequence, returning the character and the byte length consumed
/// from `input`, which must start with a `\x+{` escape opener.  Error spans are relative to the
/// start of `input`.
fn resolve_one_escape(input: &str) -> Result<(char, usize), InputError> {
    let bytes = input.as_bytes();
    let hex_start = is_escape_at(bytes, 0).expect("caller must check for an escape opener");
    let malformed = |end, problem| InputError::MalformedEscape {
        span: 0..end,
        problem,
    };
    let mut i = hex_start;
    while i < bytes.len() && bytes[i] != b'}' {
        if !bytes[i].is_ascii_hexdigit() {
            let c = input[i..].chars().next().unwrap();
            return Err(malformed(i + c.len_utf8(), EscapeProblem::NonHexDigit(c)));
        }
        i += 1;
    }
    if i >= bytes.len() {
        return Err(malformed(i, EscapeProblem::Unterminated));
    }
    let hex = &input[hex_start..i];
    let end = i + 1; // include closing '}'
    if hex.is_empty() {
        return Err(malformed(end, EscapeProblem::Empty));
    }
    let code = u32::from_str_radix(hex, 16)
        .ok()
        .filter(|&c| c <= 0x10FFFF)
        .ok_or_else(|| malformed(end, EscapeProblem::OutOfRange))?;
    match char::from_u32(code).filter(|&c| is_xml_char(c)) {
        Some(c) => Ok((c, end)),
        None => Err(InputError::InvalidEscapedChar { span: 0..end, code }),
    }
}

/// If `bytes[pos]` is `\` followed by `x+{`, returns the byte index of the
/// first hex digit (just after `{`). Otherwise returns `None`.
fn is_escape_at(bytes: &[u8], pos: usize) -> Option<usize> {
    let mut j = pos + 1;
    let mut x_count = 0;
    while j < bytes.len() && bytes[j] == b'x' {
        x_count += 1;
        j += 1;
    }
    if x_count > 0 && j < bytes.len() && bytes[j] == b'{' {
        Some(j + 1)
    } else {
        None
    }
}

fn is_xml_char(c: char) -> bool {
    matches!(c,
        '\u{9}' | '\u{A}' | '\u{D}' |
        '\u{20}'..='\u{D7FF}' |
        '\u{E000}'..='\u{FFFD}' |
        '\u{10000}'..='\u{10FFFF}'
    )
}

/// Whether [`preprocess`] needs to look at a byte more closely
fn needs_preprocessing(b: u8) -> bool {
    (b < 0x20) & (b != b'\t') & (b != b'\n') | (b == b'\\') | (b == 0xEF)
}

/// Performs the lexical stages that the spec (Appendix A, section 2) requires before
/// tokenisation:
///
///  - newline normalisation: each CR LF pair, lone CR, or lone LF becomes `\n`
///  - escape interpretation: each `\x{N}` escape is replaced by the character it denotes, except
///    that an escaped line feed becomes [`ESCAPED_LF`]
///
/// This differs from the spec, which proposes that the literal linefeeds (after normalisation) be
/// replaced by a sentinel, and escaped linefeeds be replaced by literal linefeeds.
///
/// Also rejects any character that isn't a legal XML 1.0 `Char`, since such characters are not
/// valid, and it means that the sentinel value `ESCAPED_LF` can't appear in the input and clash.
///
/// Returns the text to tokenise, and the offset mapping for a [`SourceMap`].  If the source needs
/// no changes, it is returned borrowed and the mapping is empty.
fn preprocess(src: &str) -> Result<(Cow<'_, str>, OffsetPairs), InputError> {
    let bytes = src.as_bytes();
    let mut out: Option<String> = None;
    let mut map = Vec::new();
    // `src[..copied]` has been fully transferred to `out`
    let mut copied = 0;
    let mut i = 0;
    while i < bytes.len() {
        // written so that the compiler can vectorise it
        while let Some(chunk) = bytes.get(i..i + 32)
            && !chunk
                .iter()
                .fold(false, |any, &b| any | needs_preprocessing(b))
        {
            i += chunk.len();
        }
        while i < bytes.len() && !needs_preprocessing(bytes[i]) {
            i += 1;
        }
        let Some(&b) = bytes.get(i) else { break };
        match b {
            b'\r' => {
                let crlf = bytes.get(i + 1) == Some(&b'\n');
                let out = out.get_or_insert_with(|| String::with_capacity(src.len()));
                out.push_str(&src[copied..i]);
                out.push('\n');
                i += if crlf { 2 } else { 1 };
                copied = i;
                if crlf {
                    map.push((out.len(), i));
                }
            }
            b'\\' if is_escape_at(bytes, i).is_some() => {
                let (c, len) = resolve_one_escape(&src[i..]).map_err(|e| e.offset_by(i))?;
                let out = out.get_or_insert_with(|| String::with_capacity(src.len()));
                out.push_str(&src[copied..i]);
                out.push(if c == '\n' { ESCAPED_LF } else { c });
                i += len;
                copied = i;
                map.push((out.len(), i));
            }
            b @ (0x00..=0x08 | 0x0B | 0x0C | 0x0E..=0x1F) => {
                return Err(InputError::InvalidChar {
                    span: i..i + 1,
                    ch: b as char,
                });
            }
            // U+FFFE and U+FFFF are encoded as EF BF BE and EF BF BF.  0xEF is only ever a lead
            // byte in UTF-8, so this can't match in the middle of some other character.
            0xEF if bytes.get(i + 1) == Some(&0xBF)
                && matches!(bytes.get(i + 2), Some(0xBE | 0xBF)) =>
            {
                return Err(InputError::InvalidChar {
                    span: i..i + 3,
                    ch: src[i..].chars().next().unwrap(),
                });
            }
            _ => i += 1,
        }
    }
    Ok(match out {
        None => (Cow::Borrowed(src), map),
        Some(mut out) => {
            out.push_str(&src[copied..]);
            (Cow::Owned(out), map)
        }
    })
}

/// Parse a schema in the compact syntax.
pub fn parse(source: &str) -> Result<Schema, CompactError> {
    let (text, map) = preprocess(source).map_err(CompactError::Input)?;
    top_level(&mut Parser::new(&text, &map)).map_err(|e| *e)
}

// topLevel	  ::=  	decl* (pattern | grammarContent*)
fn top_level(p: &mut Parser) -> ParseResult<Schema> {
    let mut decls = vec![];
    while let TokenKind::Keyword(Keyword::Namespace | Keyword::Default | Keyword::Datatypes) =
        p.token.kind
    {
        decls.push(decl(p)?);
    }
    let start = p.token.start;
    // grammarContent* may be empty, so that a file with no content (or only comments, or only
    // declarations) is an empty grammar.
    if p.token.kind == TokenKind::Eof {
        return Ok(Schema {
            decls,
            pattern_or_grammar: PatternOrGrammar::Grammar(GrammarPattern {
                span: p.span(start, start),
                content: vec![],
            }),
        });
    }
    p.enter()?;
    let annotations = maybe_annotations(p)?;
    let pattern_or_grammar = if at_grammar_content(p, annotations.is_some()) {
        let mut content = vec![annotated_grammar_component(p, annotations)?];
        p.leave();
        while p.token.kind != TokenKind::Eof {
            check_at_member(p, "end of file")?;
            content.push(grammar_content(p)?);
        }
        PatternOrGrammar::Grammar(GrammarPattern {
            span: p.span_from(start),
            content,
        })
    } else {
        if !at_primary(p) {
            return Err(p.unexpected(&["a pattern", "a definition"]));
        }
        PatternOrGrammar::Pattern(pattern_rest(p, annotations)?)
    };
    if let PatternOrGrammar::Pattern(pattern) = &pattern_or_grammar {
        if let Some(follow) = top_level_follow_annotation(pattern) {
            return Err(Box::new(CompactError::TopLevelFollowAnnotation {
                span: follow.span.clone(),
            }));
        }
        if p.token.kind != TokenKind::Eof {
            return Err(p.unexpected_after_pattern(pattern, "end of file"));
        }
    }
    Ok(Schema {
        decls,
        pattern_or_grammar,
    })
}

/// Whether the top level of the schema, following any annotations, is grammar content and not a
/// pattern.  A name can begin either, in which case the token after it decides.
fn at_grammar_content(p: &Parser, annotated: bool) -> bool {
    let next = || next_token(p.text, p.token.end).kind;
    match p.token.kind {
        TokenKind::Keyword(Keyword::Start | Keyword::Div | Keyword::Include) => true,
        TokenKind::Name | TokenKind::QuotedName => matches!(
            next(),
            TokenKind::Assign
                | TokenKind::AssignChoice
                | TokenKind::AssignInterleave
                | TokenKind::OpenBracket
        ),
        TokenKind::CName(_) => !annotated && next() == TokenKind::OpenBracket,
        _ => false,
    }
}

/// Find an annotation that would translate to an element following the top-level pattern's
/// element, which the spec forbids, as "a top-level pattern [mustn't translate] to a sequence of
/// more than one element".  That is a follow annotation on the pattern as a whole, or an
/// annotation element on a value, which can't have element children.  Annotations within the
/// top-level pattern, e.g. on one alternative of a choice, stay within its element.
fn top_level_follow_annotation(top: &Pattern) -> Option<&AnnotationElement> {
    let mut p = top;
    while let Pattern::Annotated(annos, inner) = p {
        if let Some(follow) = annos.follow_elements.first() {
            return Some(follow);
        }
        if let Pattern::DatatypeValue(_) = **inner
            && let Some(element) = annos
                .initial
                .as_ref()
                .and_then(|i| i.element_annotations.first())
        {
            return Some(element);
        }
        p = inner;
    }
    None
}

// decl      ::=  	"namespace" identifierOrKeyword "=" namespaceURILiteral
//                 | "default" "namespace" [identifierOrKeyword] "=" namespaceURILiteral
//                 | "datatypes" identifierOrKeyword "=" literal
fn decl(p: &mut Parser) -> ParseResult<Decl> {
    match p.token.kind {
        TokenKind::Keyword(Keyword::Namespace) => decl_namespace(p).map(Decl::Namespace),
        TokenKind::Keyword(Keyword::Default) => {
            decl_default_namespace(p).map(Decl::DefaultNamespace)
        }
        _ => decl_datatypes(p).map(Decl::Datatypes),
    }
}
fn decl_namespace(p: &mut Parser) -> ParseResult<NamespaceDeclaration> {
    let start = p.bump().start;
    let prefix = identifier_or_keyword(p, &["a prefix"])?;
    p.expect(TokenKind::Assign, "`=`")?;
    let uri = namespace_uri_literal(p)?;
    Ok(NamespaceDeclaration {
        span: p.span_from(start),
        prefix: prefix.to_string(),
        uri,
    })
}
fn decl_default_namespace(p: &mut Parser) -> ParseResult<DefaultNamespaceDeclaration> {
    let start = p.bump().start;
    p.expect(TokenKind::Keyword(Keyword::Namespace), "`namespace`")?;
    let prefix = if p.token.kind == TokenKind::Assign {
        None
    } else {
        Some(identifier_or_keyword(p, &["a prefix", "`=`"])?)
    };
    p.expect(TokenKind::Assign, "`=`")?;
    let uri = namespace_uri_literal(p)?;
    Ok(DefaultNamespaceDeclaration {
        span: p.span_from(start),
        prefix: prefix.map(|v| v.to_string()),
        uri,
    })
}
fn decl_datatypes(p: &mut Parser) -> ParseResult<DatatypesDeclaration> {
    p.bump();
    let prefix = identifier_or_keyword(p, &["a prefix"])?;
    p.expect(TokenKind::Assign, "`=`")?;
    let uri = literal(p)?;
    Ok(DatatypesDeclaration {
        prefix: prefix.to_string(),
        uri,
    })
}

// identifierOrKeyword	  ::=  	identifier
//                             | keyword
fn identifier_or_keyword(
    p: &mut Parser,
    expected: &[&'static str],
) -> ParseResult<IdentifierOrKeyword> {
    match p.token.kind {
        TokenKind::Name | TokenKind::QuotedName => {
            identifier(p).map(IdentifierOrKeyword::Identifier)
        }
        TokenKind::Keyword(_) => {
            let token = p.bump();
            Ok(IdentifierOrKeyword::Keyword(types::Keyword(
                p.token_span(token),
                p.token_text(token).to_string(),
            )))
        }
        _ => Err(p.unexpected(expected)),
    }
}

// namespaceURILiteral	  ::=  	literal
//                             | "inherit"
fn namespace_uri_literal(p: &mut Parser) -> ParseResult<NamespaceUriLiteral> {
    match p.token.kind {
        TokenKind::Keyword(Keyword::Inherit) => {
            p.bump();
            Ok(NamespaceUriLiteral::Inherit)
        }
        TokenKind::Literal(_) => literal(p).map(NamespaceUriLiteral::Uri),
        _ => Err(p.unexpected(&["a string literal", "`inherit`"])),
    }
}

// literal	  ::=  	literalSegment ("~" literalSegment)+
fn literal(p: &mut Parser) -> ParseResult<Literal> {
    let start = p.token.start;
    let mut segments = vec![literal_segment(p)?];
    while p.eat(TokenKind::Tilde) {
        segments.push(literal_segment(p)?);
    }
    Ok(Literal(p.span_from(start), segments))
}

// literalSegment	  ::=  	'"' (Char - ('"' | newline))* '"'
//                       | "'" (Char - ("'" | newline))* "'"
//                       | '"""' (['"'] ['"'] (Char - '"'))* '"""'
//                       | "'''" (["'"] ["'"] (Char - "'"))* "'''"
fn literal_segment(p: &mut Parser) -> ParseResult<LiteralSegment> {
    let TokenKind::Literal(quotes) = p.token.kind else {
        return Err(p.unexpected(&["a string literal"]));
    };
    let token = p.bump();
    let body = &p.text[token.start + quotes..token.end - quotes];

    // an escaped newline is allowed even in single-line literals, and denotes a newline
    let body = if p.map.0.is_empty() {
        body.to_string()
    } else {
        body.replace(ESCAPED_LF, "\n")
    };
    Ok(LiteralSegment { body })
}

fn literal_token(text: &str, start: usize) -> Token {
    let bytes = text.as_bytes();
    let quote = bytes[start];
    let token = |kind, end| Token { kind, start, end };
    let single_line = |start: usize| {
        let rest = &bytes[start + 1..];
        rest.iter()
            .position(|&b| b == quote || b == b'\n')
            .map(|i| start + 1 + i)
            .filter(|&i| bytes[i] == quote)
    };
    if bytes[start..].starts_with(&[quote; 3]) {
        let close = if quote == b'"' { "\"\"\"" } else { "'''" };
        if let Some(len) = text[start + 3..].find(close) {
            return token(TokenKind::Literal(3), start + 3 + len + 3);
        }
        // an empty literal and the start of another, if that is terminated
        return match single_line(start + 2) {
            Some(_) => token(TokenKind::Literal(1), start + 2),
            None => token(TokenKind::Unterminated, start + 3),
        };
    }
    match single_line(start) {
        Some(end) => token(TokenKind::Literal(1), end + 1),
        None => {
            let len = bytes[start..].iter().position(|&b| b == b'\n');
            token(
                TokenKind::Unterminated,
                len.map_or(bytes.len(), |len| start + len),
            )
        }
    }
}

// identifier	  ::=  	(NCName - keyword)
//                   | quotedIdentifier
// quotedIdentifier  ::=  "\" NCName
//
// The span includes the backslash, but the name doesn't.
fn identifier(p: &mut Parser) -> ParseResult<Identifier> {
    if !matches!(p.token.kind, TokenKind::Name | TokenKind::QuotedName) {
        return Err(p.unexpected(&["the name of a definition"]));
    }
    let token = p.bump();
    let text = p.token_text(token);
    let name = text.strip_prefix('\\').unwrap_or(text);
    Ok(Identifier(p.token_span(token), name.to_string()))
}

pub(crate) fn is_nc_name(text: &str) -> bool {
    nc_name_end(text, 0) == Some(text.len())
}

/// The end of the NCName that starts at `start`, if there is one
fn nc_name_end(text: &str, start: usize) -> Option<usize> {
    let bytes = text.as_bytes();
    let mut i = start;
    match *bytes.get(i)? {
        b'A'..=b'Z' | b'a'..=b'z' | b'_' => i += 1,
        0..0x80 => return None,
        _ => {
            let c = text[i..].chars().next()?;
            if !is_nc_name_start_char(c) {
                return None;
            }
            i += c.len_utf8();
        }
    }
    while let Some(&b) = bytes.get(i) {
        if b < 0x80 {
            if !ASCII_NAME_CHAR[b as usize] {
                break;
            }
            i += 1;
        } else {
            match text[i..].chars().next() {
                Some(c) if is_nc_name_char(c) => i += c.len_utf8(),
                _ => break,
            }
        }
    }
    Some(i)
}

const ASCII_NAME_CHAR: [bool; 128] = {
    let mut table = [false; 128];
    let mut b = 0;
    while b < 128 {
        table[b] = matches!(b as u8, b'A'..=b'Z' | b'a'..=b'z' | b'0'..=b'9' | b'_' | b'-' | b'.');
        b += 1;
    }
    table
};

fn is_nc_name_start_char(c: char) -> bool {
    // per https://www.w3.org/TR/REC-xml/#NT-NameStartChar -- but without ':'
    matches!(c,
        'A'..='Z' |
        '_' |
        'a'..='z' |
        '\u{C0}'..='\u{D6}' |
        '\u{D8}'..='\u{F6}' |
        '\u{F8}'..='\u{2FF}' |
        '\u{370}'..='\u{37D}' |
        '\u{37F}'..='\u{1FFF}' |
        '\u{200C}'..='\u{200D}' |
        '\u{2070}'..='\u{218F}' |
        '\u{2C00}'..='\u{2FEF}' |
        '\u{3001}'..='\u{D7FF}' |
        '\u{F900}'..='\u{FDCF}' |
        '\u{FDF0}'..='\u{FFFD}' |
        '\u{10000}'..='\u{EFFFF}'
    )
}

fn is_nc_name_char(c: char) -> bool {
    is_nc_name_start_char(c)
        || matches!(c,
            '-' |
            '.' |
            '0'..='9' |
            '\u{B7}' |
            '\u{0300}'..='\u{036F}' |
            '\u{203F}'..='\u{2040}'
        )
}

/// The keyword that the whole of an NCName is, if any.  The full NCName is scanned first, so that
/// e.g. `elements` is not the keyword `element` followed by `s`.
fn keyword(name: &str) -> Option<Keyword> {
    Some(match name {
        "attribute" => Keyword::Attribute,
        "datatypes" => Keyword::Datatypes,
        "default" => Keyword::Default,
        "div" => Keyword::Div,
        "element" => Keyword::Element,
        "empty" => Keyword::Empty,
        "external" => Keyword::External,
        "grammar" => Keyword::Grammar,
        "include" => Keyword::Include,
        "inherit" => Keyword::Inherit,
        "list" => Keyword::List,
        "mixed" => Keyword::Mixed,
        "namespace" => Keyword::Namespace,
        "notAllowed" => Keyword::NotAllowed,
        "parent" => Keyword::Parent,
        "start" => Keyword::Start,
        "string" => Keyword::String,
        "text" => Keyword::Text,
        "token" => Keyword::Token,
        _ => return None,
    })
}

// pattern  ::=
//	  "element" nameClass "{" pattern "}"
//    | "attribute" nameClass "{" pattern "}"
//    | pattern ("," pattern)+
//    | pattern ("&" pattern)+
//    | pattern ("|" pattern)+
//    | pattern "?"
//    | pattern "*"
//    | pattern "+"
//    | "list" "{" pattern "}"
//    | "mixed" "{" pattern "}"
//    | identifier
//    | "parent" identifier
//    | "empty"
//    | "text"
//    | [datatypeName] datatypeValue
//    | datatypeName ["{" param* "}"] [exceptPattern]
//    | "notAllowed"
//    | "external" anyURILiteral [inherit]
//    | "grammar" "{" grammarContent* "}"
//    | "(" pattern ")"
// Parse a single atomic pattern with annotations and postfix operators (?, *, +).
// This does NOT handle binary operators (|, &, ,) — those are handled iteratively
// in `pattern` to avoid O(n) recursion depth on long chains like `a | b | c | ...`.
fn pattern_primary(p: &mut Parser, annotations: Option<Annotations>) -> ParseResult<Pattern> {
    // annotatedPrimary: follow annotations here belong to the primary, inside any repetition
    let primary = lead_annotated_primary(p, annotations)?;
    let primary = data_except(p, primary)?;
    let follow = follow_annotation_list(p)?;
    let result = with_follow_annotations(primary, follow);

    // repeatedPrimary: at most one postfix operator, which binds tighter than binary operators,
    // and then follow annotations for the repetition as a whole
    let op = p.token;
    if !matches!(
        op.kind,
        TokenKind::Question | TokenKind::Star | TokenKind::Plus
    ) {
        return Ok(result);
    }
    if is_data_except(&result) {
        return Err(p.except_needs_parentheses(op));
    }
    p.bump();
    let span = result.span().start..p.token_span(op).end;
    let result = Box::new(result);
    let repeated = match op.kind {
        TokenKind::Question => Pattern::Optional(span, result),
        TokenKind::Star => Pattern::ZeroOrMore(span, result),
        _ => Pattern::OneOrMore(span, result),
    };
    let follow = follow_annotation_list(p)?;
    Ok(with_follow_annotations(repeated, follow))
}

/// leadAnnotatedPrimary: a primary pattern, with any leading annotations (`##` documentation,
/// and `[...]`)
fn lead_annotated_primary(
    p: &mut Parser,
    annotations: Option<Annotations>,
) -> ParseResult<Pattern> {
    let primary = primary(p)?;
    let result = match annotations {
        Some(annos) => Pattern::Annotated(annos, Box::new(primary)),
        None => primary,
    };
    Ok(result)
}

fn at_primary(p: &Parser) -> bool {
    match p.token.kind {
        TokenKind::OpenParen
        | TokenKind::Literal(_)
        | TokenKind::Unterminated
        | TokenKind::Name
        | TokenKind::QuotedName
        | TokenKind::CName(_) => true,
        TokenKind::Keyword(k) => !matches!(
            k,
            Keyword::Datatypes
                | Keyword::Default
                | Keyword::Div
                | Keyword::Include
                | Keyword::Inherit
                | Keyword::Namespace
                | Keyword::Start
        ),
        _ => false,
    }
}

/// A primary pattern, without annotations.
fn primary(p: &mut Parser) -> ParseResult<Pattern> {
    match p.token.kind {
        TokenKind::OpenParen => group_pattern(p),
        TokenKind::Literal(_) => datatype_value_pattern(p).map(Pattern::DatatypeValue),
        TokenKind::Keyword(keyword) => keyword_primary(p, keyword),
        TokenKind::Name | TokenKind::QuotedName | TokenKind::CName(_) => name_led_pattern(p),
        _ => Err(p.unexpected(&["a pattern"])),
    }
}

fn keyword_primary(p: &mut Parser, keyword: Keyword) -> ParseResult<Pattern> {
    match keyword {
        Keyword::Element => element_pattern(p).map(Pattern::Element),
        Keyword::Attribute => attribute_pattern(p).map(Pattern::Attribute),
        Keyword::List => list_pattern(p).map(Pattern::List),
        Keyword::Mixed => mixed_pattern(p).map(Pattern::Mixed),
        Keyword::Parent => {
            p.bump();
            identifier(p).map(Pattern::Parent)
        }
        Keyword::Empty => {
            let token = p.bump();
            Ok(Pattern::Empty(p.token_span(token)))
        }
        Keyword::Text => {
            let token = p.bump();
            Ok(Pattern::Text(p.token_span(token)))
        }
        Keyword::NotAllowed => {
            let token = p.bump();
            Ok(Pattern::NotAllowed(p.token_span(token)))
        }
        Keyword::External => external_pattern(p).map(Pattern::External),
        Keyword::Grammar => grammar_pattern(p).map(Pattern::Grammar),
        _ => name_led_pattern(p),
    }
}

/// dataExcept: if `primary` is a datatype name, with any parameters, followed by `-`, add the
/// except pattern, a lead-annotated primary.  Leading annotations on `primary` then apply to the
/// whole, as do any follow annotations after the except pattern.
fn data_except(p: &mut Parser, mut primary: Pattern) -> ParseResult<Pattern> {
    if p.token.kind != TokenKind::Minus {
        return Ok(primary);
    }
    let target = match &mut primary {
        Pattern::Annotated(_, inner) => &mut **inner,
        other => other,
    };
    if let Pattern::DatatypeName(DatatypeNamePattern(span, _, _, except @ None)) = target {
        p.bump();
        let annotations = maybe_annotations(p)?;
        *except = Some(Box::new(lead_annotated_primary(p, annotations)?));
        span.end = p.map.original(p.previous_end);
    }
    Ok(primary)
}

/// Is `p` a datatype with an except pattern, which may not be the operand of another operator
/// without parentheses?
fn is_data_except(p: &Pattern) -> bool {
    match p {
        Pattern::Annotated(_, inner) => is_data_except(inner),
        Pattern::DatatypeName(DatatypeNamePattern(_, _, _, except)) => except.is_some(),
        _ => false,
    }
}

/// Attach `>>` follow annotations to `pattern`, sharing its `Annotated` wrapper if it has leading
/// annotations but no follow annotations yet.
fn with_follow_annotations(pattern: Pattern, follow: Vec<AnnotationElement>) -> Pattern {
    if follow.is_empty() {
        return pattern;
    }
    match pattern {
        Pattern::Annotated(mut annos, inner) if annos.follow_elements.is_empty() => {
            annos.follow_elements = follow;
            Pattern::Annotated(annos, inner)
        }
        other => Pattern::Annotated(
            Annotations {
                documentation: vec![],
                initial: None,
                follow_elements: follow,
            },
            Box::new(other),
        ),
    }
}

fn pattern(p: &mut Parser) -> ParseResult<Pattern> {
    p.enter()?;
    let annotations = maybe_annotations(p)?;
    pattern_rest(p, annotations)
}

/// The rest of a pattern that begins with `annotations`, following a call to `enter()`
fn pattern_rest(p: &mut Parser, annotations: Option<Annotations>) -> ParseResult<Pattern> {
    let mut result = pattern_primary(p, annotations)?;
    let mut previous: Option<Token> = None;

    while let TokenKind::Comma | TokenKind::Ampersand | TokenKind::Bar = p.token.kind {
        let op = p.token;
        if is_data_except(&result) {
            return Err(p.except_needs_parentheses(op));
        }
        if let Some(previous) = previous
            && previous.kind != op.kind
        {
            return Err(Box::new(CompactError::MixedOperators {
                first: p.token_span(previous),
                second: p.token_span(op),
            }));
        }
        previous = Some(op);
        p.bump();
        let annotations = maybe_annotations(p)?;
        let right = pattern_primary(p, annotations)?;
        if is_data_except(&right) {
            return Err(p.except_needs_parentheses(op));
        }
        let span = result.span().start..right.span().end;
        let (left, right) = (Box::new(result), Box::new(right));
        result = match op.kind {
            TokenKind::Comma => Pattern::ListPair(span, left, right),
            TokenKind::Ampersand => Pattern::InterleavePair(span, left, right),
            _ => Pattern::ChoicePair(span, left, right),
        };
    }
    p.leave();
    Ok(result)
}
// "element" nameClass "{" pattern "}"
fn element_pattern(p: &mut Parser) -> ParseResult<ElementPattern> {
    let start = p.bump().start;
    let name_class = name_class(p)?;
    let pattern = braced_pattern(p)?;
    Ok(ElementPattern {
        span: p.span_from(start),
        name_class,
        pattern,
    })
}

// "attribute" nameClass "{" pattern "}"
fn attribute_pattern(p: &mut Parser) -> ParseResult<AttributePattern> {
    let start = p.bump().start;
    let name_class = name_class(p)?;
    let pattern = braced_pattern(p)?;
    Ok(AttributePattern {
        span: p.span_from(start),
        name_class,
        pattern,
    })
}
fn list_pattern(p: &mut Parser) -> ParseResult<ListPattern> {
    let start = p.bump().start;
    let pattern = braced_pattern(p)?;
    Ok(ListPattern(p.span_from(start), pattern))
}
fn mixed_pattern(p: &mut Parser) -> ParseResult<MixedPattern> {
    let start = p.bump().start;
    let pattern = braced_pattern(p)?;
    Ok(MixedPattern(p.span_from(start), pattern))
}

// "external" anyURILiteral [inherit]
fn external_pattern(p: &mut Parser) -> ParseResult<ExternalPattern> {
    p.bump();
    let uri = any_uri_literal(p)?;
    let inherit = inherit(p)?;
    Ok(ExternalPattern(uri, inherit, None))
}

// "grammar" "{" grammarContent* "}"
fn grammar_pattern(p: &mut Parser) -> ParseResult<GrammarPattern> {
    let start = p.bump().start;
    let content = braced_members(p, grammar_content)?;
    Ok(GrammarPattern {
        span: p.span_from(start),
        content,
    })
}

// "{" pattern "}"
fn braced_pattern(p: &mut Parser) -> ParseResult<Box<Pattern>> {
    p.expect(TokenKind::OpenBrace, "`{`")?;
    let pattern = pattern(p)?;
    if !p.eat(TokenKind::CloseBrace) {
        return Err(p.unexpected_after_pattern(&pattern, "`}`"));
    }
    Ok(Box::new(pattern))
}

fn group_pattern(p: &mut Parser) -> ParseResult<Pattern> {
    let start = p.bump().start;
    let content = pattern(p)?;
    if !p.eat(TokenKind::CloseParen) {
        return Err(p.unexpected_after_pattern(&content, "`)`"));
    }
    Ok(Pattern::Group(p.span_from(start), Box::new(content)))
}

// [datatypeName] datatypeValue, without the datatypeName; see name_led_pattern() for the form with
// one
fn datatype_value_pattern(p: &mut Parser) -> ParseResult<DatatypeValuePattern> {
    let value = datatype_value(p)?;
    Ok(DatatypeValuePattern(
        value.0.clone(),
        None,
        value,
        None,
        vec![],
    ))
}

// The patterns that start with a name:
//
//   identifier
//   datatypeName datatypeValue
//   datatypeName ["{" param* "}"] [exceptPattern]
//
// datatypeName  ::=   CName
//                   | "string"
//                   | "token"
//
// Any except pattern is added by pattern_primary().
fn name_led_pattern(p: &mut Parser) -> ParseResult<Pattern> {
    let start = p.token.start;
    let name = match p.token.kind {
        TokenKind::CName(colon) => DatatypeName::CName(cname(p, colon)),
        TokenKind::Keyword(Keyword::String) => {
            p.bump();
            DatatypeName::String
        }
        TokenKind::Keyword(Keyword::Token) => {
            p.bump();
            DatatypeName::Token
        }
        TokenKind::Name | TokenKind::QuotedName => return identifier(p).map(Pattern::Identifier),
        _ => return Err(p.unexpected(&["a pattern"])),
    };
    if let TokenKind::Literal(_) = p.token.kind {
        let value = datatype_value(p)?;
        let value = DatatypeValuePattern(p.span_from(start), Some(name), value, None, vec![]);
        return Ok(Pattern::DatatypeValue(value));
    }
    let params = if p.token.kind == TokenKind::OpenBrace {
        Some(datatype_params(p)?)
    } else {
        None
    };
    Ok(Pattern::DatatypeName(DatatypeNamePattern(
        p.span_from(start),
        name,
        params,
        None,
    )))
}

// "{" param* "}"
fn datatype_params(p: &mut Parser) -> ParseResult<Vec<Param>> {
    p.bump();
    let mut params = vec![];
    while !p.eat(TokenKind::CloseBrace) {
        params.push(param(p)?);
    }
    Ok(params)
}

// datatypeValue  ::= 	literal
fn datatype_value(p: &mut Parser) -> ParseResult<Literal> {
    literal(p)
}

// param	  ::=  	identifierOrKeyword "=" literal
fn param(p: &mut Parser) -> ParseResult<Param> {
    let start = p.token.start;
    let annotations = maybe_annotations(p)?;
    let name = identifier_or_keyword(p, &["a parameter name", "`}`"])?;
    p.expect(TokenKind::Assign, "`=`")?;
    let value = literal(p)?;
    Ok(Param {
        span: p.span_from(start),
        annotations,
        name,
        value,
    })
}

// Parse a single atomic name class with annotations.
// Does NOT handle the binary `|` operator — that is handled iteratively in `name_class`.
fn name_class_primary(p: &mut Parser) -> ParseResult<NameClass> {
    let primary = lead_annotated_primary_name_class(p)?;
    let primary = name_class_except(p, primary)?;
    let follow = follow_annotation_list(p)?;
    if follow.is_empty() {
        return Ok(primary);
    }
    // follow annotations share the wrapper of any leading annotations
    let result = match primary {
        NameClass::Annotated(mut annos, inner) => {
            annos.follow_elements = follow;
            NameClass::Annotated(annos, inner)
        }
        other => NameClass::Annotated(
            Annotations {
                documentation: vec![],
                initial: None,
                follow_elements: follow,
            },
            Box::new(other),
        ),
    };
    Ok(result)
}

/// A primary name class, with any leading annotations: a name, `ns:*`, `*` or a parenthesised
/// name class, but not an except
fn lead_annotated_primary_name_class(p: &mut Parser) -> ParseResult<NameClass> {
    let annotations = maybe_annotations(p)?;
    let primary = match p.token.kind {
        TokenKind::Star => {
            p.bump();
            // any except is added by name_class_primary()
            NameClass::AnyName(AnyName(None))
        }
        TokenKind::OpenParen => paren_nc(p).map(NameClass::Paren)?,
        _ => name_led_name_class(p)?,
    };
    let result = match annotations {
        Some(annos) => NameClass::Annotated(annos, Box::new(primary)),
        None => primary,
    };
    Ok(result)
}

/// If `primary` is `ns:*` or `*` followed by `-`, add the except name class, a lead-annotated
/// primary.  Leading annotations on `primary` then apply to the whole.
fn name_class_except(p: &mut Parser, mut primary: NameClass) -> ParseResult<NameClass> {
    if p.token.kind != TokenKind::Minus {
        return Ok(primary);
    }
    let target = match &mut primary {
        NameClass::Annotated(_, inner) => &mut **inner,
        other => other,
    };
    let except = match target {
        NameClass::NsName(NsName { except, .. }) | NameClass::AnyName(AnyName(except)) => except,
        _ => return Ok(primary),
    };
    p.bump();
    *except = Some(Box::new(lead_annotated_primary_name_class(p)?));
    Ok(primary)
}

/// Is `nc` an except name class, which may not be the operand of `|` without parentheses?
fn is_name_class_except(nc: &NameClass) -> bool {
    match nc {
        NameClass::Annotated(_, inner) => is_name_class_except(inner),
        NameClass::NsName(NsName { except, .. }) | NameClass::AnyName(AnyName(except)) => {
            except.is_some()
        }
        _ => false,
    }
}

fn name_class(p: &mut Parser) -> ParseResult<NameClass> {
    p.enter()?;
    let mut result = name_class_primary(p)?;

    while p.token.kind == TokenKind::Bar {
        let op = p.token;
        if is_name_class_except(&result) {
            return Err(p.except_needs_parentheses(op));
        }
        p.bump();
        let right = name_class_primary(p)?;
        if is_name_class_except(&right) {
            return Err(p.except_needs_parentheses(op));
        }
        result = NameClass::Alt(AltName(Box::new(result), Box::new(right)));
    }

    p.leave();
    Ok(result)
}

// name	  ::=  	identifierOrKeyword
//            | CName
fn name(p: &mut Parser, expected: &[&'static str]) -> ParseResult<Name> {
    match p.token.kind {
        TokenKind::CName(colon) => Ok(Name::CName(cname(p, colon))),
        _ => identifier_or_keyword(p, expected).map(Name::Identifier),
    }
}

// The name classes that start with a name: a name, or nsName, i.e. `prefix:*`.  Any except is
// added by name_class_primary().
fn name_led_name_class(p: &mut Parser) -> ParseResult<NameClass> {
    if p.token.kind == TokenKind::NsName {
        let token = p.bump();
        let ns_name = NsName {
            name: NamespaceOrPrefix::Prefix(p.nc_name(token.start, token.end - ":*".len())),
            except: None,
        };
        return Ok(NameClass::NsName(ns_name));
    }
    name(p, &["a name class"]).map(NameClass::Name)
}

fn paren_nc(p: &mut Parser) -> ParseResult<ParenName> {
    p.bump();
    let name_class = name_class(p)?;
    if !p.eat(TokenKind::CloseParen) {
        return Err(p.unexpected(&["`|`", "`)`"]));
    }
    Ok(ParenName(Box::new(name_class)))
}

// NCName ":" NCName
fn cname(p: &mut Parser, colon: usize) -> QName {
    let token = p.bump();
    QName(
        p.nc_name(token.start, colon),
        p.nc_name(colon + 1, token.end),
    )
}

// "{" grammarContent* "}", or "{" includeContent* "}"
fn braced_members<T>(
    p: &mut Parser,
    member: fn(&mut Parser) -> ParseResult<T>,
) -> ParseResult<Vec<T>> {
    p.expect(TokenKind::OpenBrace, "`{`")?;
    let mut members = vec![];
    while !p.eat(TokenKind::CloseBrace) {
        check_at_member(p, "`}`")?;
        members.push(member(p)?);
    }
    Ok(members)
}

fn check_at_member(p: &Parser, closer: &'static str) -> ParseResult<()> {
    match p.token.kind {
        TokenKind::Documentation
        | TokenKind::OpenBracket
        | TokenKind::Name
        | TokenKind::QuotedName
        | TokenKind::CName(_)
        | TokenKind::Keyword(Keyword::Start | Keyword::Div | Keyword::Include) => Ok(()),
        _ => Err(p.unexpected(&["a definition", closer])),
    }
}

// grammarContent	  ::=  	start
//                        | define
//                        | "div" "{" grammarContent* "}"
//                        | "include" anyURILiteral [inherit] ["{" includeContent* "}"]
//
// An annotation element may appear in place of grammarContent, but without annotations of its
// own (the spec's `member ::= annotatedComponent | annotationElementNotKeyword`).
fn grammar_content(p: &mut Parser) -> ParseResult<GrammarContent> {
    p.enter()?;
    let annotations = maybe_annotations(p)?;
    let item = annotated_grammar_component(p, annotations)?;
    p.leave();
    Ok(item)
}

/// An annotation element, or a definition without annotations, which both start with a name; what
/// follows the name decides which this is.  An annotation element can't have an unprefixed keyword
/// as its name, e.g. `div [ ]`, and neither can a definition.
///
/// The result is built with `annotation` or `define`, for grammar or include content.
fn name_led_member<T>(
    p: &mut Parser,
    annotation: fn(AnnotationElement) -> T,
    define: fn(Define) -> T,
) -> ParseResult<T> {
    let start = p.token.start;
    if let TokenKind::CName(colon) = p.token.kind {
        let name = Name::CName(cname(p, colon));
        return annotation_element_rest(name, p).map(annotation);
    }
    let id = identifier(p)?;
    if p.token.kind == TokenKind::OpenBracket {
        let name = Name::Identifier(IdentifierOrKeyword::Identifier(id));
        return annotation_element_rest(name, p).map(annotation);
    }
    define_rest(start, id, p).map(define)
}

fn annotated_grammar_component(
    p: &mut Parser,
    annotations: Option<Annotations>,
) -> ParseResult<GrammarContent> {
    let mut item = match p.token.kind {
        TokenKind::Name | TokenKind::QuotedName | TokenKind::CName(_) if annotations.is_none() => {
            return name_led_member(p, GrammarContent::Annotation, GrammarContent::Define);
        }
        TokenKind::Keyword(Keyword::Start) => start(p).map(GrammarContent::Define)?,
        TokenKind::Name | TokenKind::QuotedName => define(p).map(GrammarContent::Define)?,
        TokenKind::Keyword(Keyword::Div) => div_grammar_content(p).map(GrammarContent::Div)?,
        TokenKind::Keyword(Keyword::Include) => include(p).map(GrammarContent::Include)?,
        _ => return Err(p.unexpected(&["a definition"])),
    };
    match &mut item {
        GrammarContent::Define(Define { annotations: a, .. })
        | GrammarContent::Include(Include { annotations: a, .. })
        | GrammarContent::Div(Div { annotations: a, .. }) => *a = annotations,
        GrammarContent::Annotation(_) => unreachable!("not parsed here"),
    }
    Ok(item)
}

// start	  ::=  	"start" assignMethod pattern
fn start(p: &mut Parser) -> ParseResult<Define> {
    let keyword = p.bump();
    let assign_method = assign_method(p)?;
    let pattern = pattern(p)?;
    Ok(Define {
        span: p.span_from(keyword.start),
        name: DefineName::Start(p.token_span(keyword)),
        assign_method,
        pattern,
        annotations: None,
    })
}

// define	  ::=  	identifier assignMethod pattern
fn define(p: &mut Parser) -> ParseResult<Define> {
    let start = p.token.start;
    let identifier = identifier(p)?;
    define_rest(start, identifier, p)
}

/// The rest of a definition named `identifier`, from its assignMethod.  `start` is where the
/// definition began.
fn define_rest(start: usize, identifier: Identifier, p: &mut Parser) -> ParseResult<Define> {
    let assign_method = assign_method(p)?;
    let pattern = pattern(p)?;
    Ok(Define {
        span: p.span_from(start),
        name: DefineName::Named(identifier),
        assign_method,
        pattern,
        annotations: None,
    })
}

fn assign_method(p: &mut Parser) -> ParseResult<AssignMethod> {
    let result = match p.token.kind {
        TokenKind::Assign => AssignMethod::Assign,
        TokenKind::AssignChoice => AssignMethod::Choice,
        TokenKind::AssignInterleave => AssignMethod::Interleave,
        _ => return Err(p.unexpected(&["`=`", "`|=`", "`&=`"])),
    };
    p.bump();
    Ok(result)
}

// "div" "{" grammarContent* "}"
fn div_grammar_content(p: &mut Parser) -> ParseResult<Div<GrammarContent>> {
    p.bump();
    Ok(Div {
        annotations: None,
        content: braced_members(p, grammar_content)?,
    })
}

// "include" anyURILiteral [inherit] ["{" includeContent* "}"]
fn include(p: &mut Parser) -> ParseResult<Include> {
    p.bump();
    let uri = any_uri_literal(p)?;
    let inherit = inherit(p)?;
    let content = if p.token.kind == TokenKind::OpenBrace {
        Some(braced_members(p, include_content)?)
    } else {
        None
    };
    Ok(Include {
        uri,
        inherit,
        content,
        annotations: None,
        ns: None,
    })
}

// anyURILiteral	  ::=  	literal
fn any_uri_literal(p: &mut Parser) -> ParseResult<Literal> {
    literal(p)
}

// inherit	  ::=  	"inherit" "=" identifierOrKeyword
fn inherit(p: &mut Parser) -> ParseResult<Option<Inherit>> {
    if !p.eat(TokenKind::Keyword(Keyword::Inherit)) {
        return Ok(None);
    }
    p.expect(TokenKind::Assign, "`=`")?;
    let id = identifier_or_keyword(p, &["a prefix"])?;
    Ok(Some(Inherit(id)))
}

// includeContent  ::=  define
//                    | start
//                    | "div" "{" includeContent* "}"
//
// As for grammarContent, an annotation element may appear here, without annotations of its own
fn include_content(p: &mut Parser) -> ParseResult<IncludeContent> {
    p.enter()?;
    let annotations = maybe_annotations(p)?;
    let item = annotated_include_component(p, annotations)?;
    p.leave();
    Ok(item)
}

fn annotated_include_component(
    p: &mut Parser,
    annotations: Option<Annotations>,
) -> ParseResult<IncludeContent> {
    let mut item = match p.token.kind {
        TokenKind::Name | TokenKind::QuotedName | TokenKind::CName(_) if annotations.is_none() => {
            return name_led_member(p, IncludeContent::Annotation, IncludeContent::Define);
        }
        TokenKind::Keyword(Keyword::Start) => start(p).map(IncludeContent::Define)?,
        TokenKind::Name | TokenKind::QuotedName => define(p).map(IncludeContent::Define)?,
        TokenKind::Keyword(Keyword::Div) => div_include_content(p).map(IncludeContent::Div)?,
        _ => return Err(p.unexpected(&["a definition"])),
    };
    match &mut item {
        IncludeContent::Define(Define { annotations: a, .. })
        | IncludeContent::Div(Div { annotations: a, .. }) => *a = annotations,
        IncludeContent::Annotation(_) => unreachable!("not parsed here"),
    }
    Ok(item)
}

// "div" "{" includeContent* "}"
fn div_include_content(p: &mut Parser) -> ParseResult<Div<IncludeContent>> {
    p.bump();
    Ok(Div {
        annotations: None,
        content: braced_members(p, include_content)?,
    })
}

/// Skip whitespace and comments, per the spec's `separator`.  A line starting `##` is not a
/// comment but documentation, which is a token; the parser only accepts it where an annotation is
/// allowed, as in Jing.
fn skip_separators(bytes: &[u8], mut i: usize) -> usize {
    while let Some(&b) = bytes.get(i) {
        match b {
            b' ' | b'\t' | b'\n' => i += 1,
            b'#' if bytes.get(i + 1) != Some(&b'#') => i = line_end(bytes, i),
            0xEF if is_escaped_lf_at(bytes, i) => i += ESCAPED_LF.len_utf8(),
            _ => break,
        }
    }
    i
}

fn is_escaped_lf_at(bytes: &[u8], i: usize) -> bool {
    // the encoding of ESCAPED_LF
    bytes[i] == 0xEF && bytes[i..].starts_with(&[0xEF, 0xBF, 0xBF])
}

/// The end of the line, or of the comment line, containing `i`: a newline, an escaped line feed
/// or the end of the text
fn line_end(bytes: &[u8], mut i: usize) -> usize {
    while i < bytes.len() && bytes[i] != b'\n' && !is_escaped_lf_at(bytes, i) {
        i += 1;
    }
    i
}

/// The content of one `##` line: the text after the run of #s, with one leading space stripped
/// if present.
fn documentation_line(line: &str) -> &str {
    // documentationLineContent skips any further #s, so `### x` documents "x"
    let content = line.trim_start_matches('#');
    content.strip_prefix(' ').unwrap_or(content)
}

/// One documentation comment: a `##` line, and any `##` lines which directly follow it, with
/// only indentation between.  The lines' content is joined with newlines.  A blank line or `#`
/// comment ends the documentation, so that what follows is separate documentation.
fn documentation(p: &mut Parser) -> Documentation {
    let bytes = p.text.as_bytes();
    let start = p.token.start;
    let mut end = p.token.end;
    let mut content = documentation_line(p.token_text(p.token)).to_string();
    while end < bytes.len() {
        let newline = if bytes[end] == b'\n' {
            1
        } else {
            ESCAPED_LF.len_utf8()
        };
        let mut line = end + newline;
        while let Some(b' ' | b'\t') = bytes.get(line) {
            line += 1;
        }
        if !bytes[line..].starts_with(b"##") {
            break;
        }
        end = line_end(bytes, line);
        content.push('\n');
        content.push_str(documentation_line(&p.text[line..end]));
    }
    p.advance_to(end);
    Documentation {
        span: p.span(start, end),
        content,
    }
}

fn maybe_initial_annotation(p: &mut Parser) -> ParseResult<Option<InitialAnnotation>> {
    if p.token.kind != TokenKind::OpenBracket {
        return Ok(None);
    }
    initial_annotation(p).map(Some)
}

/// Parse optional annotations: zero or more ## doc lines, then optionally [...].
fn maybe_annotations(p: &mut Parser) -> ParseResult<Option<Annotations>> {
    if !matches!(
        p.token.kind,
        TokenKind::Documentation | TokenKind::OpenBracket
    ) {
        return Ok(None);
    }
    let mut docs = vec![];
    while p.token.kind == TokenKind::Documentation {
        docs.push(documentation(p));
    }
    let initial = maybe_initial_annotation(p)?;
    Ok(Some(Annotations {
        documentation: docs,
        initial,
        follow_elements: vec![],
    }))
}

fn initial_annotation(p: &mut Parser) -> ParseResult<InitialAnnotation> {
    let start = p.bump().start;
    let mut attribute_annotations = vec![];
    let mut element_annotations = vec![];
    while p.token.kind != TokenKind::CloseBracket {
        let name = name(p, &["an annotation", "`]`"])?;
        // Per spec, annotation attributes must use foreignAttributeName which is always a CName
        if p.token.kind == TokenKind::Assign
            && element_annotations.is_empty()
            && matches!(name, Name::CName(_))
        {
            attribute_annotations.push(annotation_attribute_rest(name, p)?);
        } else {
            element_annotations.push(annotation_element_rest(name, p)?);
        }
    }
    let end = p.bump().start;
    Ok(InitialAnnotation {
        span: p.span(start, end),
        attribute_annotations,
        element_annotations,
    })
}

fn follow_annotation_list(p: &mut Parser) -> ParseResult<Vec<AnnotationElement>> {
    let mut follow = vec![];
    while p.eat(TokenKind::Follow) {
        let name = name(p, &["an annotation element"])?;
        follow.push(annotation_element_rest(name, p)?);
    }
    Ok(follow)
}

/// The rest of an annotation attribute named `name`, from its `=`
fn annotation_attribute_rest(name: Name, p: &mut Parser) -> ParseResult<AnnotationAttribute> {
    p.expect(TokenKind::Assign, "`=`")?;
    let value = literal(p)?;
    Ok(AnnotationAttribute {
        span: Range {
            start: name.span().start,
            end: value.0.end,
        },
        name,
        value,
    })
}

/// The rest of an annotation element named `name`, from its `[`
fn annotation_element_rest(name: Name, p: &mut Parser) -> ParseResult<AnnotationElement> {
    p.enter()?;
    p.expect(TokenKind::OpenBracket, "`[`")?;
    let mut annotation_attributes = vec![];
    let mut annotation_elements_or_literals = vec![];
    while !p.eat(TokenKind::CloseBracket) {
        if let TokenKind::Literal(_) = p.token.kind {
            let value = literal(p)?;
            annotation_elements_or_literals.push(AnnotationElementOrLiteral::Literal(value));
            continue;
        }
        let name = self::name(p, &["an annotation", "a string literal", "`]`"])?;
        // Per spec, nestedAnnotationAttributes use anyAttributeName (identifierOrKeyword |
        // prefixedName)
        if p.token.kind == TokenKind::Assign && annotation_elements_or_literals.is_empty() {
            annotation_attributes.push(annotation_attribute_rest(name, p)?);
        } else {
            let element = annotation_element_rest(name, p)?;
            annotation_elements_or_literals.push(AnnotationElementOrLiteral::Element(element));
        }
    }
    p.leave();
    Ok(AnnotationElement {
        span: Range {
            start: name.span().start,
            end: p.map.original(p.previous_end),
        },
        name,
        annotation_attributes,
        annotation_elements_or_literals,
    })
}

#[cfg(test)]
mod test {
    use super::*;

    /// The text remaining after parsing some of `input` with `f`, and the result
    fn parse_with<T>(
        f: impl Fn(&mut Parser) -> ParseResult<T>,
        input: &str,
    ) -> ParseResult<(&str, T)> {
        let mut parser = Parser::new(input, &[]);
        let result = f(&mut parser)?;
        Ok((&input[parser.token.start..], result))
    }

    fn ck<T, F>(f: F, input: &str, expected: T)
    where
        F: Fn(&mut Parser) -> ParseResult<T>,
        T: PartialEq + fmt::Debug,
    {
        let (remaining, result) =
            parse_with(f, input).unwrap_or_else(|_| panic!("failed to parse {input:#?}"));
        assert_eq!(result, expected);
        assert_eq!(remaining, "");
    }

    #[test]
    fn test_start() {
        ck(
            start,
            "start = pattern",
            Define {
                span: 0..15,
                name: DefineName::Start(0..5),
                assign_method: AssignMethod::Assign,
                pattern: Pattern::Identifier(Identifier(8..15, "pattern".to_string())),
                annotations: None,
            },
        )
    }

    #[test]
    fn literal_seg() {
        ck(
            literal_segment,
            "'foo'",
            LiteralSegment {
                body: "foo".to_string(),
            },
        );
        ck(
            literal_segment,
            "'''foo'''",
            LiteralSegment {
                body: "foo".to_string(),
            },
        );
        ck(
            literal_segment,
            "'''foo''bar'''",
            LiteralSegment {
                body: "foo''bar".to_string(),
            },
        );
        ck(
            literal_segment,
            "\"\"",
            LiteralSegment {
                body: "".to_string(),
            },
        );
        ck(
            literal_segment,
            "\"foo\"",
            LiteralSegment {
                body: "foo".to_string(),
            },
        );
        ck(
            literal_segment,
            "\"\"\"foo\"\"\"",
            LiteralSegment {
                body: "foo".to_string(),
            },
        );
        ck(
            literal_segment,
            "\"\"\"foo\"\"bar\"\"\"",
            LiteralSegment {
                body: "foo\"\"bar".to_string(),
            },
        );
    }

    #[test]
    fn namespace() {
        ck(
            decl_namespace,
            "namespace rng = \"http://relaxng.org/ns/structure/1.0\"",
            NamespaceDeclaration {
                span: 0..53,
                prefix: "rng".to_string(),
                uri: NamespaceUriLiteral::Uri(Literal(
                    16..53,
                    vec![LiteralSegment {
                        body: "http://relaxng.org/ns/structure/1.0".to_string(),
                    }],
                )),
            },
        );
    }

    #[test]
    fn def_namespace() {
        ck(
            decl_default_namespace,
            "default namespace rng = \"http://relaxng.org/ns/structure/1.0\"",
            DefaultNamespaceDeclaration {
                span: 0..61,
                prefix: Some("rng".to_string()),
                uri: NamespaceUriLiteral::Uri(Literal(
                    24..61,
                    vec![LiteralSegment {
                        body: "http://relaxng.org/ns/structure/1.0".to_string(),
                    }],
                )),
            },
        );
    }

    #[test]
    fn pattern_list() {
        ck(
            pattern,
            "a,b , c",
            Pattern::ListPair(
                0..7,
                Box::new(Pattern::ListPair(
                    0..3,
                    Box::new(Pattern::Identifier(Identifier(0..1, "a".to_string()))),
                    Box::new(Pattern::Identifier(Identifier(2..3, "b".to_string()))),
                )),
                Box::new(Pattern::Identifier(Identifier(6..7, "c".to_string()))),
            ),
        )
    }

    #[test]
    fn pattern_opt() {
        ck(
            pattern,
            "a?",
            Pattern::Optional(
                0..2,
                Box::new(Pattern::Identifier(Identifier(0..1, "a".to_string()))),
            ),
        )
    }

    #[test]
    fn attr_pat() {
        ck(
            attribute_pattern,
            "attribute * { text }",
            AttributePattern {
                span: 0..20,
                name_class: NameClass::AnyName(AnyName(None)),
                pattern: Box::new(Pattern::Text(14..18)),
            },
        )
    }

    #[test]
    fn list_zeromore_patt() {
        ck(
            pattern,
            "a*, b",
            Pattern::ListPair(
                0..5,
                Box::new(Pattern::ZeroOrMore(
                    0..2,
                    Box::new(Pattern::Identifier(Identifier(0..1, "a".to_string()))),
                )),
                Box::new(Pattern::Identifier(Identifier(4..5, "b".to_string()))),
            ),
        )
    }

    #[test]
    fn alt_nc() {
        ck(
            name_class,
            "a|b",
            NameClass::Alt(AltName(
                Box::new(NameClass::Name(Name::Identifier(
                    IdentifierOrKeyword::Identifier(Identifier(0..1, "a".to_string())),
                ))),
                Box::new(NameClass::Name(Name::Identifier(
                    IdentifierOrKeyword::Identifier(Identifier(2..3, "b".to_string())),
                ))),
            )),
        )
    }

    #[test]
    fn keyw() {
        ck(
            |p| identifier_or_keyword(p, &[]),
            "parent",
            IdentifierOrKeyword::Keyword(Keyword(0..6, "parent".to_string())),
        );
        ck(
            |p| identifier_or_keyword(p, &[]),
            "parents",
            IdentifierOrKeyword::Identifier(Identifier(0..7, "parents".to_string())),
        );
    }

    #[test]
    fn test_pattern_cname() {
        ck(
            pattern,
            "xsd:string",
            Pattern::DatatypeName(DatatypeNamePattern(
                0..10,
                DatatypeName::CName(QName(
                    NcName(0..3, "xsd".to_string()),
                    NcName(4..10, "string".to_string()),
                )),
                None,
                None,
            )),
        )
    }

    #[test]
    fn test_it() {
        ck(
            |p| name(p, &[]),
            "a:b",
            Name::CName(QName(
                NcName(0..1, "a".to_string()),
                NcName(2..3, "b".to_string()),
            )),
        )
    }

    #[test]
    fn test_include() {
        ck(
            include,
            "include \"foo.rnc\" { a = b  c=d }",
            Include {
                uri: Literal(
                    8..17,
                    vec![LiteralSegment {
                        body: "foo.rnc".to_string(),
                    }],
                ),
                inherit: None,
                content: Some(vec![
                    IncludeContent::Define(Define {
                        span: 20..25,
                        name: DefineName::Named(Identifier(20..21, "a".to_string())),
                        assign_method: AssignMethod::Assign,
                        pattern: Pattern::Identifier(Identifier(24..25, "b".to_string())),
                        annotations: None,
                    }),
                    IncludeContent::Define(Define {
                        span: 27..30,
                        name: DefineName::Named(Identifier(27..28, "c".to_string())),
                        assign_method: AssignMethod::Assign,
                        pattern: Pattern::Identifier(Identifier(29..30, "d".to_string())),
                        annotations: None,
                    }),
                ]),
                annotations: None,
                ns: None,
            },
        )
    }

    #[test]
    fn pattern_id_keyword_prefix() {
        ck(
            pattern,
            "external-foo",
            Pattern::Identifier(Identifier(0..12, "external-foo".to_string())),
        )
    }

    #[test]
    fn test_datatypename_pattern_params() {
        ck(
            pattern,
            "ns:foo { pattern = \"bar\" }",
            Pattern::DatatypeName(DatatypeNamePattern(
                0..26,
                DatatypeName::CName(QName(
                    NcName(0..2, "ns".to_string()),
                    NcName(3..6, "foo".to_string()),
                )),
                Some(vec![Param {
                    span: 9..24,
                    annotations: None,
                    name: IdentifierOrKeyword::Identifier(Identifier(9..16, "pattern".to_string())),
                    value: Literal(
                        19..24,
                        vec![LiteralSegment {
                            body: "bar".to_string(),
                        }],
                    ),
                }]),
                None,
            )),
        )
    }

    #[test]
    fn test_datatypename_pattern() {
        ck(
            top_level,
            "integer.datatype = xsd:integer",
            Schema {
                decls: vec![],
                pattern_or_grammar: PatternOrGrammar::Grammar(GrammarPattern {
                    span: 0..30,
                    content: vec![GrammarContent::Define(Define {
                        span: 0..30,
                        name: DefineName::Named(Identifier(0..16, "integer.datatype".to_string())),
                        assign_method: AssignMethod::Assign,
                        pattern: Pattern::DatatypeName(DatatypeNamePattern(
                            19..30,
                            DatatypeName::CName(QName(
                                NcName(19..22, "xsd".to_string()),
                                NcName(23..30, "integer".to_string()),
                            )),
                            None,
                            None,
                        )),
                        annotations: None,
                    })],
                }),
            },
        )
    }

    #[test]
    fn test_grammar_content() {
        // we need the parser to recognise this with the 'define' production, and not get confused
        // into thinking it's a 'pattern' followed by useless trailing "= xsd:integer"
        ck(
            top_level,
            "integer.datatype = xsd:integer",
            Schema {
                decls: vec![],
                pattern_or_grammar: PatternOrGrammar::Grammar(GrammarPattern {
                    span: 0..30,
                    content: vec![GrammarContent::Define(Define {
                        span: 0..30,
                        name: DefineName::Named(Identifier(0..16, "integer.datatype".to_string())),
                        assign_method: AssignMethod::Assign,
                        pattern: Pattern::DatatypeName(DatatypeNamePattern(
                            19..30,
                            DatatypeName::CName(QName(
                                NcName(19..22, "xsd".to_string()),
                                NcName(23..30, "integer".to_string()),
                            )),
                            None,
                            None,
                        )),
                        annotations: None,
                    })],
                }),
            },
        )
    }

    #[test]
    fn datatype_value() {
        ck(
            pattern,
            "string \"preserve\"",
            Pattern::DatatypeValue(DatatypeValuePattern(
                0..17,
                Some(DatatypeName::String),
                Literal(
                    7..17,
                    vec![LiteralSegment {
                        body: "preserve".to_string(),
                    }],
                ),
                None,
                vec![],
            )),
        )
    }

    #[test]
    fn initial_anno() {
        ck(
            maybe_initial_annotation,
            "[ xml:lang=\"en\" ]",
            Some(InitialAnnotation {
                span: 0..16,
                attribute_annotations: vec![AnnotationAttribute {
                    span: 2..15,
                    name: Name::CName(QName(
                        NcName(2..5, "xml".to_string()),
                        NcName(6..10, "lang".to_string()),
                    )),
                    value: Literal(
                        11..15,
                        vec![LiteralSegment {
                            body: "en".to_string(),
                        }],
                    ),
                }],
                element_annotations: vec![],
            }),
        )
    }

    #[test]
    fn top_level_pattern() {
        ck(
            top_level,
            "grammar { }",
            Schema {
                decls: vec![],
                pattern_or_grammar: PatternOrGrammar::Pattern(Pattern::Grammar(GrammarPattern {
                    span: 0..11,
                    content: vec![],
                })),
            },
        )
    }

    #[test]
    fn test_documentation_single() {
        ck(
            |p| Ok(documentation(p)),
            "## A greeting",
            Documentation {
                span: 0..13,
                content: "A greeting".to_string(),
            },
        )
    }

    #[test]
    fn test_documentation_strips_leading_space() {
        ck(
            |p| Ok(documentation(p)),
            "##No space",
            Documentation {
                span: 0..10,
                content: "No space".to_string(),
            },
        )
    }

    #[test]
    fn test_documentations_multiple() {
        // adjacent lines are merged; a blank line or `#` comment separates documentation
        let input = "## line one\n  ##   line two\n\n## after blank\n# plain\n## after comment";
        let (remaining, result) = parse_with(maybe_annotations, input).expect("failed to parse");
        assert_eq!(remaining, "");
        let result = result.unwrap().documentation;
        let content: Vec<_> = result.iter().map(|d| d.content.as_str()).collect();
        // as translated by trang
        assert_eq!(
            content,
            ["line one\n  line two", "after blank", "after comment"]
        );
        assert_eq!(result[0].span, 0..27);
    }

    #[test]
    fn test_maybe_annotations_docs_only() {
        let input = "## A doc comment\nelement";
        let (remaining, result) = parse_with(maybe_annotations, input).expect("failed to parse");
        assert_eq!(remaining, "element");
        let annos = result.unwrap();
        assert_eq!(annos.documentation.len(), 1);
        assert_eq!(annos.documentation[0].content, "A doc comment");
        assert!(annos.initial.is_none());
    }

    #[test]
    fn test_maybe_annotations_bracket_only() {
        let input = "[ xml:lang=\"en\" ] element";
        let (remaining, result) = parse_with(maybe_annotations, input).expect("failed to parse");
        assert_eq!(remaining, "element");
        let annos = result.unwrap();
        assert!(annos.documentation.is_empty());
        assert!(annos.initial.is_some());
        assert_eq!(annos.initial.unwrap().attribute_annotations.len(), 1);
    }

    #[test]
    fn test_maybe_annotations_docs_and_bracket() {
        let input = "## Some docs\n[ xml:lang=\"en\" ] element";
        let (remaining, result) = parse_with(maybe_annotations, input).expect("failed to parse");
        assert_eq!(remaining, "element");
        let annos = result.unwrap();
        assert_eq!(annos.documentation.len(), 1);
        assert_eq!(annos.documentation[0].content, "Some docs");
        assert!(annos.initial.is_some());
    }

    #[test]
    fn test_pattern_with_doc_annotation() {
        let input = "## A greeting\nelement greeting { text }";
        let (remaining, result) = parse_with(pattern, input).expect("failed to parse");
        assert_eq!(remaining, "");
        match result {
            Pattern::Annotated(annos, inner) => {
                assert_eq!(annos.documentation.len(), 1);
                assert_eq!(annos.documentation[0].content, "A greeting");
                assert!(matches!(*inner, Pattern::Element(_)));
            }
            other => panic!("Expected Annotated pattern, got {other:?}"),
        }
    }

    #[test]
    fn test_pattern_with_bracket_annotation() {
        let input = "[ xml:lang=\"en\" ] element foo { text }";
        let (remaining, result) = parse_with(pattern, input).expect("failed to parse");
        assert_eq!(remaining, "");
        match result {
            Pattern::Annotated(annos, inner) => {
                assert!(annos.initial.is_some());
                assert!(matches!(*inner, Pattern::Element(_)));
            }
            other => panic!("Expected Annotated pattern, got {other:?}"),
        }
    }

    #[test]
    fn test_unannotated_pattern_no_wrap() {
        // Unannotated patterns should NOT be wrapped in Annotated
        ck(pattern, "text", Pattern::Text(0..4));
    }

    #[test]
    fn test_grammar_content_with_doc_annotation() {
        let input = "## The start\nstart = element root { empty }";
        let (remaining, result) = parse_with(grammar_content, input).expect("failed to parse");
        assert_eq!(remaining, "");
        match result {
            GrammarContent::Define(d) => {
                assert!(d.annotations.is_some());
                let annos = d.annotations.unwrap();
                assert_eq!(annos.documentation.len(), 1);
                assert_eq!(annos.documentation[0].content, "The start");
            }
            other => panic!("Expected Define, got {other:?}"),
        }
    }

    #[test]
    fn test_single_comment_not_doc() {
        // A single # comment should NOT be parsed as documentation
        let input = "# regular comment\nelement foo { text }";
        let (remaining, result) = parse_with(pattern, input).expect("failed to parse");
        assert_eq!(remaining, "");
        // No annotation wrapping since # comment is consumed as whitespace
        assert!(matches!(result, Pattern::Element(_)));
    }

    #[test]
    fn test_annotation_attribute_requires_cname() {
        // Unprefixed attribute names should fail
        let result = parse_with(initial_annotation, "[lang=\"en\"]");
        assert!(result.is_err());
    }

    #[test]
    fn deeply_nested_parens_pattern() {
        let depth = 200;
        let input = "(".repeat(depth) + "empty" + &")".repeat(depth);
        let result = parse(&input);
        assert!(result.is_err());
    }

    #[test]
    fn deeply_nested_parens_name_class() {
        let depth = 200;
        let parens = "(".repeat(depth) + "foo" + &")".repeat(depth);
        let input = format!("start = element {parens} {{ text }}");
        let result = parse(&input);
        assert!(result.is_err());
    }

    #[test]
    fn long_choice_chain() {
        // Regression test: long | chains should not hit the recursion limit
        // because binary operators are parsed iteratively, not recursively.
        let names: Vec<String> = (0..50).map(|i| format!("x{i}")).collect();
        let input = format!("start = {}", names.join(" | "));
        let result = parse(&input);
        assert!(result.is_ok(), "50-way choice should parse: {result:?}");
    }

    #[test]
    fn deeply_nested_div_grammar() {
        let depth = 200;
        let input = "div { ".repeat(depth) + "a = empty" + &" }".repeat(depth);
        let result = parse(&input);
        assert!(result.is_err());
    }

    #[test]
    fn deeply_nested_div_include() {
        let depth = 200;
        let divs = "div { ".repeat(depth) + "a = empty" + &" }".repeat(depth);
        let input = format!("include \"foo.rnc\" {{ {divs} }}");
        let result = parse(&input);
        assert!(result.is_err());
    }

    #[test]
    fn deeply_nested_annotation_elements() {
        let depth = 200;
        let input = "a:x [ ".repeat(depth) + "\"leaf\"" + &" ]".repeat(depth);
        let result = parse(&input);
        assert!(result.is_err());
    }

    #[test]
    fn moderate_nesting_succeeds() {
        // A moderate depth should still parse fine
        let depth = 20;
        let input = "(".repeat(depth) + "empty" + &")".repeat(depth);
        let result = parse(&input);
        assert!(result.is_ok());
    }

    fn decoded(src: &str) -> String {
        preprocess(src).unwrap().0.into_owned()
    }

    fn input_error(src: &str) -> InputError {
        match parse(src) {
            Err(CompactError::Input(e)) => e,
            other => panic!("expected InputError for {src:?}, got {other:?}"),
        }
    }

    fn only_define(schema: Schema) -> Define {
        match schema.pattern_or_grammar {
            PatternOrGrammar::Grammar(mut g) if g.content.len() == 1 => match g.content.remove(0) {
                GrammarContent::Define(d) => d,
                other => panic!("expected Define, got {other:?}"),
            },
            other => panic!("expected single-item grammar, got {other:?}"),
        }
    }

    #[test]
    fn escape_basic() {
        assert_eq!(decoded(r"\x{66}\x{6f}\x{6f}"), "foo");
    }

    #[test]
    fn escape_multiple_x() {
        assert_eq!(decoded(r"\xx{41}"), "A");
        assert_eq!(decoded(r"\xxx{41}"), "A");
    }

    #[test]
    fn escape_mixed_with_text() {
        assert_eq!(decoded(r"hello \x{20} world"), "hello   world");
    }

    #[test]
    fn preprocess_borrows_when_unchanged() {
        let (text, map) = preprocess("plain text\n").unwrap();
        assert!(matches!(text, Cow::Borrowed(_)));
        assert!(map.is_empty());
    }

    #[test]
    fn escape_backslash_not_followed_by_x() {
        // \keyword should pass through unchanged
        assert_eq!(decoded(r"\keyword"), r"\keyword");
        assert_eq!(decoded(r"\x41"), r"\x41");
    }

    #[test]
    fn escape_is_not_rescanned() {
        // \x{5C} is '\'; the result must not be treated as the start of another escape
        assert_eq!(decoded(r"\x{5C}x{41}"), r"\x{41}");
    }

    #[test]
    fn escape_non_bmp() {
        assert_eq!(decoded(r"\x{10000}"), "\u{10000}");
    }

    #[test]
    fn newline_normalisation() {
        assert_eq!(decoded("a\r\nb\rc\nd"), "a\nb\nc\nd");
    }

    #[test]
    fn escaped_newlines_are_distinguished() {
        assert_eq!(decoded(r"a\x{A}b"), format!("a{ESCAPED_LF}b"));
        // escaped CR is just a character, not a newline
        assert_eq!(decoded(r"a\x{D}b"), "a\rb");
    }

    #[test]
    fn escape_errors() {
        assert_eq!(
            input_error(r"start = \x{0}"),
            InputError::InvalidEscapedChar {
                span: 8..13,
                code: 0
            }
        );
        assert_eq!(
            input_error(r"start = \x{D800}"),
            InputError::InvalidEscapedChar {
                span: 8..16,
                code: 0xD800
            }
        );
        assert_eq!(
            input_error(r"start = \x{FFFF}"),
            InputError::InvalidEscapedChar {
                span: 8..16,
                code: 0xFFFF
            }
        );
        assert_eq!(
            input_error(r"\x{110000}"),
            InputError::MalformedEscape {
                span: 0..10,
                problem: EscapeProblem::OutOfRange
            }
        );
        assert_eq!(
            input_error(r"\x{FFFFFFFFFF}"),
            InputError::MalformedEscape {
                span: 0..14,
                problem: EscapeProblem::OutOfRange
            }
        );
        assert_eq!(
            input_error(r"\x{41"),
            InputError::MalformedEscape {
                span: 0..5,
                problem: EscapeProblem::Unterminated
            }
        );
        assert_eq!(
            input_error(r"\x{}"),
            InputError::MalformedEscape {
                span: 0..4,
                problem: EscapeProblem::Empty
            }
        );
        assert_eq!(
            input_error(r"\x{4G}"),
            InputError::MalformedEscape {
                span: 0..5,
                problem: EscapeProblem::NonHexDigit('G')
            }
        );
    }

    #[test]
    fn invalid_raw_chars() {
        for (src, start, ch) in [
            ("start = \"a\u{1}\"", 10, '\u{1}'),
            ("# \u{B}\nstart = empty", 2, '\u{B}'),
            ("start = \"\u{FFFE}\"", 9, '\u{FFFE}'),
            ("start = \"\u{FFFF}\"", 9, '\u{FFFF}'),
        ] {
            assert_eq!(
                input_error(src),
                InputError::InvalidChar {
                    span: start..start + ch.len_utf8(),
                    ch
                }
            );
        }
        // tab, LF, CR, and characters merely discouraged by XML are fine
        assert!(parse("start =\t\"\u{7F}\u{85}\u{FDD0}\u{1FFFF}\"\r\n").is_ok());
    }

    #[test]
    fn input_error_messages() {
        assert_eq!(
            input_error("start = \"\u{1}\"").to_string(),
            "character U+0001 is not allowed in a schema (not a legal XML character)"
        );
        assert_eq!(
            input_error(r"start = \x{1}").to_string(),
            "escape sequence denotes U+0001, which is not a legal XML character"
        );
        assert_eq!(
            input_error(r"start = \x{4G}").to_string(),
            "invalid character 'G' in escape sequence; expected a hex digit or '}'"
        );
    }

    #[test]
    fn escape_in_keyword() {
        // issue #32: escape processing happens before tokenisation, so this is the keyword
        // 'element'
        match parse(r"\x{65}lement foo { empty }")
            .unwrap()
            .pattern_or_grammar
        {
            PatternOrGrammar::Pattern(Pattern::Element(e)) => assert_eq!(e.span, 0..26),
            other => panic!("expected element pattern, got {other:?}"),
        }
    }

    #[test]
    fn escaped_keyword_is_still_a_keyword() {
        // issue #32: a keyword may not be used where an identifier is expected, even if escaped
        assert!(parse(r"start = \x{65}lement").is_err());
        assert!(parse(r"\x{65}lement = empty").is_err());
    }

    #[test]
    fn escaped_backslash_quotes_identifier() {
        // \x{5C} is '\', so this is the quoted identifier \element
        let define = only_define(parse(r"\x{5C}element = empty").unwrap());
        assert_eq!(*define.name.span(), 0..13);
    }

    #[test]
    fn escaped_newline_separates_tokens() {
        assert!(parse(r"element\x{A}foo { empty }").is_ok());
    }

    #[test]
    fn escaped_cr_is_not_a_separator() {
        assert!(parse(r"element\x{D}foo { empty }").is_err());
    }

    #[test]
    fn escaped_newline_ends_comment() {
        assert!(parse(r"# comment\x{A}start = element foo { empty }").is_ok());
    }

    #[test]
    fn escaped_newline_ends_documentation_line() {
        let define = only_define(parse(r"## doc\x{A}start = element foo { empty }").unwrap());
        let docs = define.annotations.unwrap().documentation;
        assert_eq!(docs.len(), 1);
        assert_eq!(docs[0].content, "doc");
    }

    #[test]
    fn comment_at_end_of_input() {
        assert!(parse("start = empty # no trailing newline").is_ok());
    }

    #[test]
    fn escaped_quote_ends_literal() {
        // \x{22} is '"', which terminates the literal like any other '"' -- so this becomes
        // the unterminated triple-quoted literal """ }
        assert!(parse(r#"element foo { "\x{22}" }"#).is_err());
        // ...whereas this is the one-character literal "'"
        assert!(parse(r#"element foo { "\x{27}" }"#).is_ok());
    }

    fn literal_body(src: &str) -> String {
        match parse(&format!("start = {src}")).map(only_define) {
            Ok(Define {
                pattern: Pattern::DatatypeValue(DatatypeValuePattern(_, _, lit, _, _)),
                ..
            }) => lit.as_string_value(),
            other => panic!("expected literal pattern for {src:?}, got {other:?}"),
        }
    }

    #[test]
    fn escape_newline_in_string_literal() {
        assert_eq!(literal_body(r#""hello\x{a}world""#), "hello\nworld");
        assert_eq!(literal_body(r#"'hello\x{a}world'"#), "hello\nworld");
    }

    #[test]
    fn real_newline_in_string_literal_rejected() {
        assert!(parse("start = \"hello\nworld\"").is_err());
        assert!(parse("start = \"hello\rworld\"").is_err());
        assert!(parse("start = \"hello\r\nworld\"").is_err());
    }

    #[test]
    fn newlines_in_triple_quoted_string() {
        assert_eq!(literal_body(r#""""a\x{a}b""""#), "a\nb");
        assert_eq!(literal_body("'''a\r\nb\rc'''"), "a\nb\nc");
    }

    #[test]
    fn escaped_cr_in_string_literal() {
        // unlike a raw CR, an escaped CR is not a newline
        assert_eq!(literal_body(r#""\x{d}""#), "\r");
    }

    #[test]
    fn spans_refer_to_original_source() {
        let define = only_define(parse("\\x{66}oo = a |\r\n \\x{62}").unwrap());
        assert_eq!(*define.name.span(), 0..8);
        assert_eq!(define.span, 0..23);
        match define.pattern {
            Pattern::ChoicePair(span, a, b) => {
                assert_eq!(span, 11..23);
                assert_eq!(*a, Pattern::Identifier(Identifier(11..12, "a".to_string())));
                assert_eq!(*b, Pattern::Identifier(Identifier(17..23, "b".to_string())));
            }
            other => panic!("expected choice, got {other:?}"),
        }
    }

    #[test]
    fn syntax_error_span_refers_to_original_source() {
        // the error is reported at the '!' following the escapes
        match parse(r"start = \x{61}\x{62} !") {
            Err(CompactError::Syntax { span, .. }) => assert_eq!(span, 21..22),
            other => panic!("expected syntax error, got {other:?}"),
        }
    }

    #[test]
    fn nc_name_does_not_interpret_escapes() {
        // is_nc_name() also validates xsd:NCName values, where escapes have no special meaning
        assert!(is_nc_name("ab"));
        assert!(!is_nc_name(r"a\x{62}"));
    }

    #[test]
    fn invalid_escape_in_string_literal_reports_the_escape() {
        let src = r#"element foo { attribute bar { "a\x{20}b\x{0}c" } }"#;
        let err = input_error(src);
        assert_eq!(&src[err.span()], r"\x{0}");
        assert_eq!(err.span().start, 39);
        assert_eq!(
            err.to_string(),
            "escape sequence denotes U+0000, which is not a legal XML character"
        );
    }

    #[test]
    fn invalid_escape_in_name_reports_the_escape() {
        let src = r"element f\x{zz} { empty }";
        let err = input_error(src);
        assert_eq!(&src[err.span()], r"\x{z");
        assert_eq!(err.span().start, 9);
        assert_eq!(
            err.to_string(),
            "invalid character 'z' in escape sequence; expected a hex digit or '}'"
        );
    }

    fn start_pattern(src: &str) -> Pattern {
        parse(src)
            .map(only_define)
            .unwrap_or_else(|e| panic!("failed to parse {src:?}: {e:?}"))
            .pattern
    }

    fn grammar_items(src: &str) -> Vec<GrammarContent> {
        match parse(src) {
            Ok(Schema {
                pattern_or_grammar: PatternOrGrammar::Grammar(g),
                ..
            }) => g.content,
            other => panic!("expected grammar for {src:?}, got {other:?}"),
        }
    }

    fn define_docs(item: &GrammarContent) -> Vec<&str> {
        match item {
            GrammarContent::Define(Define {
                annotations: Some(a),
                ..
            }) => a.documentation.iter().map(|d| d.content.as_str()).collect(),
            other => panic!("expected annotated define, got {other:?}"),
        }
    }

    fn pattern_docs(p: &Pattern) -> Vec<&str> {
        match p {
            Pattern::Annotated(a, _) => {
                a.documentation.iter().map(|d| d.content.as_str()).collect()
            }
            other => panic!("expected annotated pattern, got {other:?}"),
        }
    }

    #[test]
    fn doc_comments_reach_definitions() {
        let items = grammar_items("## first\nstart = a\n\n## second\na = empty");
        assert_eq!(define_docs(&items[0]), ["first"]);
        assert_eq!(define_docs(&items[1]), ["second"]);

        let items = grammar_items("namespace x = \"urn:x\"\n## doc\nstart = empty");
        assert_eq!(define_docs(&items[0]), ["doc"]);
    }

    #[test]
    fn doc_comments_reach_patterns() {
        let Pattern::Element(el) = start_pattern("start = element a {\n  ## inner\n  empty\n}")
        else {
            panic!("expected element");
        };
        assert_eq!(pattern_docs(&el.pattern), ["inner"]);

        let Pattern::ChoicePair(_, _, b) = start_pattern("start = a |\n  ## second\n  b") else {
            panic!("expected choice");
        };
        assert_eq!(pattern_docs(&b), ["second"]);
    }

    #[test]
    fn extra_hashes_start_documentation() {
        // as translated by trang: further #s are skipped, then one space
        let items = grammar_items("### triple\nstart = a\n##########\na = empty");
        assert_eq!(define_docs(&items[0]), ["triple"]);
        assert_eq!(define_docs(&items[1]), [""]);
    }

    #[test]
    fn misplaced_doc_comments_rejected() {
        // `##` lines are documentation, which can only precede a pattern, name class, grammar
        // content or include content.  Jing rejects all of these.
        for src in [
            "start = element a { empty }\n## at end of file",
            "start = element a { empty }\n##########",
            "start = element a {\n  empty\n  ## before brace\n}",
            "## before a declaration\nnamespace x = \"urn:x\"\nstart = empty",
        ] {
            assert!(
                matches!(parse(src), Err(CompactError::Syntax { .. })),
                "expected syntax error for {src:?}"
            );
        }
    }

    #[test]
    fn whitespace_between_annotation_items_is_optional() {
        // all accepted by Jing
        for src in [
            "namespace x = \"urn:x\"\nstart = [x:a=\"1\"x:b=\"2\"] element a { empty }",
            "namespace x = \"urn:x\"\nstart = [x:e[]x:f[x:g=\"1\"x:h=\"2\"]] element a { empty }",
            "namespace x = \"urn:x\"\nstart = [x:f[\"t\"x:g[]\"u\"]] element a { empty }",
            "namespace x = \"urn:x\"\nstart = [x:a=\"1\"x:e[]] element a { empty }",
        ] {
            let result = parse(src);
            assert!(result.is_ok(), "{src:?}: {result:?}");
        }
    }

    /// The pattern within `element a { … }`, for `body`
    fn element_body(body: &str) -> Pattern {
        let src = format!("namespace x = \"urn:x\"\nstart = element a {{ {body} }}");
        match parse(&src).map(only_define) {
            Ok(Define {
                pattern: Pattern::Element(el),
                ..
            }) => *el.pattern,
            other => panic!("expected element for {body:?}, got {other:?}"),
        }
    }

    /// Summarise the leading and follow annotations on an `Annotated` pattern, as
    /// (has leading [...], number of follow annotations, inner pattern)
    fn annos(p: Pattern) -> (bool, usize, Pattern) {
        match p {
            Pattern::Annotated(a, inner) => (a.initial.is_some(), a.follow_elements.len(), *inner),
            other => panic!("expected annotated pattern, got {other:?}"),
        }
    }

    #[test]
    fn only_one_postfix_operator() {
        for body in ["text?*", "text*+", "text* >> x:y[] ?"] {
            let src = format!("namespace x = \"urn:x\"\nstart = element a {{ {body} }}");
            assert!(parse(&src).is_err(), "expected error for {body:?}");
        }
    }

    fn except_of(p: &Pattern) -> &Pattern {
        match p {
            Pattern::DatatypeName(DatatypeNamePattern(_, _, _, Some(except))) => except,
            other => panic!("expected datatype with except, got {other:?}"),
        }
    }

    #[test]
    fn data_except_annotations() {
        // as translated by trang: the follow annotation follows <data>, not the <value>
        let (lead, follow, inner) = annos(element_body("xsd:string - \"a\" >> x:y[]"));
        assert_eq!((lead, follow), (false, 1));
        assert!(matches!(except_of(&inner), Pattern::DatatypeValue(_)));

        // leading annotations apply to <data>
        let (lead, follow, inner) = annos(element_body("[x:a=\"1\"] xsd:string - \"a\""));
        assert_eq!((lead, follow), (true, 0));
        assert!(matches!(except_of(&inner), Pattern::DatatypeValue(_)));

        // and on the except pattern, to <value>
        let p = element_body("xsd:string - [x:a=\"1\"] \"a\"");
        assert!(matches!(except_of(&p), Pattern::Annotated(a, _) if a.initial.is_some()));

        let p = element_body("xsd:string - (\"a\" | \"b\")");
        assert!(matches!(except_of(&p), Pattern::Group(..)));
    }

    #[test]
    fn data_except_needs_parentheses() {
        // Jing reports `parentheses required around "-" expression` for each
        for body in [
            "xsd:string - \"a\" | \"b\"",
            "xsd:string - \"a\" >> x:y[] | \"b\"",
            "xsd:string - \"a\", text",
            "text & xsd:string - \"a\"",
            "xsd:string - \"a\"*",
        ] {
            let src = format!("namespace x = \"urn:x\"\nstart = element a {{ {body} }}");
            match parse(&src) {
                Err(CompactError::ExceptNeedsParentheses { span }) => {
                    assert!(matches!(&src[span], "|" | "," | "&" | "*"), "{body:?}")
                }
                other => panic!("expected ExceptNeedsParentheses for {body:?}, got {other:?}"),
            }
        }
        assert!(parse("start = element a { (xsd:string - \"a\") | \"b\" }").is_ok());
    }

    #[test]
    fn mixed_operators_need_parentheses() {
        // Jing reports a syntax error at the second operator of each
        for (body, first, second) in [
            ("a, b | c", ",", "|"),
            ("a | b, c", "|", ","),
            ("a & b, c", "&", ","),
            ("a | b | c & d", "|", "&"),
            ("a*, b? | c", ",", "|"),
            ("(a, b | c)", ",", "|"),
            ("a, element b { c & d | e }", "&", "|"),
        ] {
            let src = format!("# \\x{{e9}}\nstart = element a {{ {body} }}");
            match parse(&src) {
                Err(CompactError::MixedOperators {
                    first: f,
                    second: s,
                }) => {
                    assert_eq!(
                        (&src[f.clone()], &src[s.clone()]),
                        (first, second),
                        "{body:?}"
                    );
                    assert!(f.start < s.start);
                }
                other => panic!("expected MixedOperators for {body:?}, got {other:?}"),
            }
        }
        for body in [
            "(a, b) | c",
            "a, (b | c), d",
            "a | b | c",
            "a, element b { c | d }",
        ] {
            let src = format!("start = element a {{ {body} }}");
            assert!(parse(&src).is_ok(), "{body:?}");
        }
    }

    /// The name class of `element <nc> { empty }`
    fn element_name_class(nc: &str) -> NameClass {
        let src = format!("namespace x = \"urn:x\"\nstart = element {nc} {{ empty }}");
        match parse(&src).map(only_define) {
            Ok(Define {
                pattern: Pattern::Element(el),
                ..
            }) => el.name_class,
            other => panic!("expected element for {nc:?}, got {other:?}"),
        }
    }

    #[test]
    fn name_class_except_annotations() {
        // as translated by trang: the follow annotation follows <anyName>
        let NameClass::Annotated(a, inner) = element_name_class("* - a >> x:y[]") else {
            panic!("expected annotated name class");
        };
        assert_eq!(a.follow_elements.len(), 1);
        assert!(matches!(*inner, NameClass::AnyName(AnyName(Some(_)))));

        // leading annotations apply to <nsName>
        let NameClass::Annotated(a, inner) = element_name_class("[x:z=\"1\"] x:* - x:a") else {
            panic!("expected annotated name class");
        };
        assert!(a.initial.is_some());
        assert!(matches!(
            *inner,
            NameClass::NsName(NsName {
                except: Some(_),
                ..
            })
        ));
    }

    #[test]
    fn name_class_except_needs_parentheses() {
        for nc in ["* - a | b", "x:* - x:a | b", "a | * - b"] {
            let src = format!("namespace x = \"urn:x\"\nstart = element {nc} {{ empty }}");
            match parse(&src) {
                Err(CompactError::ExceptNeedsParentheses { span }) => assert_eq!(&src[span], "|"),
                other => panic!("expected ExceptNeedsParentheses for {nc:?}, got {other:?}"),
            }
        }
        // an except within an except, rejected by Jing as a syntax error
        assert!(matches!(
            parse("namespace x = \"urn:x\"\nstart = element * - x:* - x:a { empty }"),
            Err(CompactError::Syntax { .. })
        ));
        for nc in ["(* - a) | b", "* - (a | b)"] {
            assert!(matches!(
                element_name_class(nc),
                NameClass::Alt(_) | NameClass::AnyName(_)
            ));
        }
    }

    #[test]
    fn div_annotations_kept() {
        let src = "namespace x = \"urn:x\"\n## grammar div\n[x:a=\"1\"] div { start = empty }\n\
                   include \"inc.rnc\" {\n  ## include div\n  div { b = text }\n}";
        let items = grammar_items(src);
        let GrammarContent::Div(Div {
            annotations: Some(a),
            content,
        }) = &items[0]
        else {
            panic!("expected annotated div, got {:?}", items[0]);
        };
        assert_eq!(a.documentation[0].content, "grammar div");
        assert!(a.initial.is_some());
        assert_eq!(content.len(), 1);

        let GrammarContent::Include(Include {
            content: Some(inc), ..
        }) = &items[1]
        else {
            panic!("expected include, got {:?}", items[1]);
        };
        let IncludeContent::Div(Div {
            annotations: Some(a),
            ..
        }) = &inc[0]
        else {
            panic!("expected annotated div, got {:?}", inc[0]);
        };
        assert_eq!(a.documentation[0].content, "include div");
    }

    #[test]
    fn grammar_level_annotation_elements() {
        let p = "namespace x = \"urn:x\"\nstart = empty\n";
        let items = grammar_items(&format!("{p}x:foo [ ]\nfoo [ ]"));
        assert!(matches!(items[1], GrammarContent::Annotation(_)));
        assert!(matches!(items[2], GrammarContent::Annotation(_)));
        // Jing rejects annotations on an annotation element, and an unprefixed keyword as its
        // name
        for rest in ["## doc\nx:foo [ ]", "[x:a=\"1\"] x:foo [ ]", "div [ ]"] {
            let src = format!("{p}{rest}");
            assert!(parse(&src).is_err(), "expected error for {rest:?}");
        }
    }

    #[test]
    fn top_level_follow_annotation_rejected() {
        // the spec: "It is an error if a top-level pattern translates to a sequence of more than
        // one element"
        let src = "namespace x = \"urn:x\"\nelement a { empty } >> x:y [ ]";
        match parse(src) {
            Err(CompactError::TopLevelFollowAnnotation { span }) => {
                assert_eq!(&src[span], "x:y [ ]")
            }
            other => panic!("expected TopLevelFollowAnnotation, got {other:?}"),
        }
        for top in [
            "(element a { empty } | empty) >> x:y [ ]",
            "element a { empty }* >> x:y [ ]",
            "[ x:a = \"1\" ] element a { empty } >> x:y [ ]",
            "## doc\nelement a { empty } >> x:y [ ]",
            "xsd:string - \"a\" >> x:y [ ]",
            // a <value> can't have element children, so the annotation would follow it
            "[ x:e [ ] ] \"a\"",
        ] {
            let src = format!("namespace x = \"urn:x\"\n{top}");
            assert!(
                matches!(
                    parse(&src),
                    Err(CompactError::TopLevelFollowAnnotation { .. })
                ),
                "{top:?}"
            );
        }
        // annotations that stay within the top-level element.  Jing rejects the first four,
        // although they translate to a single element.
        for top in [
            "element a { empty } | empty >> x:y [ ]",
            "element a { empty } >> x:y [ ] | empty",
            "(element a { empty } | empty >> x:y [ ])",
            "element a { empty } >> x:y [ ] *",
            "[ x:a = \"1\" ] \"a\"",
            "[ x:e [ ] ] element a { empty }",
            "element a { empty >> x:y [ ] }",
            "element a >> x:y [ ] { empty }",
            "grammar { start = element a { empty } >> x:y [ ] }",
        ] {
            let src = format!("namespace x = \"urn:x\"\n{top}");
            assert!(parse(&src).is_ok(), "{top:?}");
        }
    }

    #[test]
    fn identifier_starting_with_datatype_keyword() {
        for name in ["token.content", "tokens", "string-foo", "strings"] {
            match start_pattern(&format!("start = {name}")) {
                Pattern::Identifier(Identifier(_, id)) => assert_eq!(id, name),
                other => panic!("expected identifier {name:?}, got {other:?}"),
            }
        }
    }

    #[test]
    fn cname_with_datatype_keyword_as_prefix() {
        // issue #84: a CName is a single token, so this is not the keyword `string` followed by
        // `:int`
        for (src, prefix) in [
            ("start = string:int", "string"),
            ("start = token:int \"3\"", "token"),
        ] {
            let name = match start_pattern(src) {
                Pattern::DatatypeName(DatatypeNamePattern(_, name, _, _))
                | Pattern::DatatypeValue(DatatypeValuePattern(_, Some(name), _, _, _)) => name,
                other => panic!("expected datatype for {src:?}, got {other:?}"),
            };
            let DatatypeName::CName(QName(NcName(_, p), NcName(_, l))) = &name else {
                panic!("expected CName for {src:?}, got {name:?}");
            };
            assert_eq!((p.as_str(), l.as_str()), (prefix, "int"));
        }
    }

    #[test]
    fn cname_with_pattern_keyword_as_prefix() {
        for src in ["text:a", "empty:a", "notAllowed:a", "element:a", "list:a"] {
            assert!(
                matches!(
                    start_pattern(&format!("start = {src}")),
                    Pattern::DatatypeName(DatatypeNamePattern(_, DatatypeName::CName(_), _, _))
                ),
                "{src:?}"
            );
        }
    }

    #[test]
    fn syntax_error_messages() {
        for (src, at, message) in [
            (
                "start = a b",
                "",
                "Expected `=`, `|=` or `&=`, found end of file",
            ),
            ("a | b c", "c", "Expected `|` or end of file, found `c`"),
            (
                "element a { b element",
                "element",
                "Expected `,`, `&`, `|` or `}`, found keyword `element`",
            ),
            ("(a, b }", "}", "Expected `,` or `)`, found `}`"),
            (
                "start = a }",
                "}",
                "Expected a definition or end of file, found `}`",
            ),
            (
                "start = start",
                "start",
                "Expected a pattern, found keyword `start`",
            ),
            (
                "element (a | ) { b }",
                ")",
                "Expected a name class, found `)`",
            ),
            (
                "element a { \"b }\nc",
                "\"b }",
                "Unterminated string literal",
            ),
            (
                "element a { \"\"\"b }",
                "\"\"\"",
                "Unterminated string literal",
            ),
            (
                "<grammar/>",
                "<",
                "Expected a pattern or a definition, found `<`",
            ),
            (
                "x:int { a = [ }",
                "[",
                "Expected a string literal, found `[`",
            ),
            ("a = b ## c", "", "Expected a definition, found end of file"),
        ] {
            match parse(src) {
                Err(CompactError::Syntax { span, kind }) => {
                    assert_eq!(
                        (&src[span.clone()], kind.to_string().as_str()),
                        (at, message),
                        "{src:?}"
                    );
                    assert_eq!(span.end, src.rfind(at).unwrap() + at.len(), "{src:?}");
                }
                other => panic!("expected syntax error for {src:?}, got {other:?}"),
            }
        }
    }

    #[test]
    fn quoted_identifier_excludes_backslash() {
        // a quoted keyword, and a quoted name that isn't a keyword
        for (src, expected) in [("start = \\element", "element"), ("start = \\foo", "foo")] {
            match start_pattern(src) {
                Pattern::Identifier(Identifier(span, id)) => {
                    assert_eq!(id, expected);
                    assert_eq!(span, 8..src.len(), "span should cover the backslash");
                }
                other => panic!("expected identifier for {src:?}, got {other:?}"),
            }
        }
    }

    #[test]
    fn quoted_keyword_as_element_name() {
        let Pattern::Element(el) = start_pattern("start = element \\text { empty }") else {
            panic!("expected element");
        };
        let NameClass::Name(Name::Identifier(IdentifierOrKeyword::Identifier(Identifier(_, n)))) =
            el.name_class
        else {
            panic!("expected identifier name, got {:?}", el.name_class);
        };
        assert_eq!(n, "text");
    }

    #[test]
    fn whitespace_between_tokens_is_optional() {
        for src in [
            "namespace x = \"urn:x\"\nstart = element a { empty }\nx:e[]x:f[]",
            "start = element a { xsd:string { minLength=\"1\"maxLength=\"2\" } }",
            "namespace x=\"urn:x\"namespace y=\"urn:y\"start = element a { empty }",
            "default namespace=\"urn:x\"\nstart = element a { empty }",
            "start = a\na = \"x\"b = \"y\"",
            "start = element*{ empty }",
            "start = element\\text{ empty }",
            "start = attribute(a|b){ text }",
            "start = element a { external\"ext.rnc\" }",
            "namespace x = \"urn:x\"\ninclude\"a.rnc\"inherit=x",
        ] {
            let result = parse(src);
            assert!(result.is_ok(), "{src:?}: {result:?}");
        }
    }

    #[test]
    fn keyword_followed_by_ncname_chars_is_not_a_keyword() {
        let items = grammar_items("start = elementx\nelementx = empty");
        assert_eq!(items.len(), 2);
        assert!(matches!(
            parse("namespace x = inheritstart = empty"),
            Err(CompactError::Syntax { .. })
        ));
    }

    #[test]
    fn datatype_keywords_still_recognised() {
        assert!(matches!(
            start_pattern("start = string"),
            Pattern::DatatypeName(DatatypeNamePattern(_, DatatypeName::String, None, None))
        ));
        assert!(matches!(
            start_pattern("start = token\"x\""),
            Pattern::DatatypeValue(DatatypeValuePattern(_, Some(DatatypeName::Token), ..))
        ));
    }

    #[test]
    fn empty_top_level_is_empty_grammar() {
        // topLevel ::= decl* (pattern | grammarContent*), and grammarContent* may be empty
        for src in [
            "",
            "\n",
            "# just a comment",
            "# a comment\n# and another\n",
            "namespace x = \"urn:x\"\n",
        ] {
            match parse(src) {
                Ok(Schema {
                    pattern_or_grammar: PatternOrGrammar::Grammar(g),
                    ..
                }) => assert!(g.content.is_empty(), "{src:?}"),
                other => panic!("expected empty grammar for {src:?}, got {other:?}"),
            }
        }
        // a misplaced `##` is still an error, as is malformed content
        for src in ["## doc", "start ="] {
            assert!(
                matches!(parse(src), Err(CompactError::Syntax { .. })),
                "{src:?}"
            );
        }
    }
}
