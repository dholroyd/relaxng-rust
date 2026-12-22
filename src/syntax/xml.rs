use crate::syntax::types::*;
use crate::xml_whitespace::{is_xml_whitespace, trim_xml_whitespace};
use roxmltree::{Attribute, Node};
use std::ops::Range;
use std::path::PathBuf;

#[derive(Debug)]
pub enum Error {
    /// Expected value was not present in the input
    Expected(Span, &'static str),
    /// An unexpected value was present in the input
    Unexpected(Span, &'static str),
    /// A name contained a character that's not allowed at that position
    UnexpectedChar {
        span: Span,
        ch: char,
        /// whether `ch` is the first character of the name, where fewer characters are allowed
        at_start: bool,
        /// the kind of name, e.g. `"NCName"`
        what: &'static str,
    },
    Xml(Span, String),
    // TODO: remove this variant once all syntax is supported
    Todo(&'static str),
}

impl std::fmt::Display for Error {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Error::Expected(_, msg) => write!(f, "Expected: {msg}"),
            Error::Unexpected(_, msg) => f.write_str(msg),
            Error::UnexpectedChar {
                ch, at_start, what, ..
            } => {
                let pos = if *at_start { "at start of" } else { "in" };
                // escape_debug() shows whitespace, controls and combining marks as escapes, which
                // identify the character better than the character itself would
                let quoted: String = ch.escape_debug().collect();
                if ch.is_ascii() || quoted.len() != ch.len_utf8() {
                    write!(f, "Unexpected character '{quoted}' {pos} {what}")
                } else {
                    let code_point = *ch as u32;
                    write!(
                        f,
                        "Unexpected character '{ch}' (U+{code_point:04X}) {pos} {what}"
                    )
                }
            }
            Error::Xml(_, msg) => write!(f, "XML parsing error: {msg}"),
            Error::Todo(what) => write!(f, "Not supported: {what}"),
        }
    }
}

impl std::error::Error for Error {}

pub fn parse(text: &str) -> Result<Schema> {
    let doc = roxmltree::Document::parse_with_options(
        text,
        roxmltree::ParsingOptions {
            allow_dtd: true,
            ..Default::default()
        },
    )
    .map_err(|e| {
        // Convert roxmltree's 1-based row/col position to a byte offset range
        let pos = e.pos();
        let mut offset = 0;
        for (i, line) in text.split('\n').enumerate() {
            if i + 1 == pos.row as usize {
                offset += (pos.col as usize).saturating_sub(1);
                break;
            }
            offset += line.len() + 1; // +1 for the newline
        }
        let start = offset.min(text.len());
        let end = start;
        Error::Xml(start..end, e.to_string())
    })?;
    Ok(Schema {
        decls: vec![],
        pattern_or_grammar: pattern_or_grammar(doc.root_element())?,
    })
}

fn pattern_or_grammar(root: Node) -> Result<PatternOrGrammar> {
    match root.tag_name().namespace() {
        Some(NS) => {
            if root.tag_name().name() == "grammar" && !root.attributes().any(|a| !is_rng_att(&a)) {
                Ok(PatternOrGrammar::Grammar(grammar(
                    root,
                    Leading::AttributesOnly,
                )?))
            } else {
                Ok(PatternOrGrammar::Pattern(pattern(root)?))
            }
        }
        _ => Err(Error::Expected(
            root.range(),
            "Expected root element with http://relaxng.org/ns/structure/1.0 namespace",
        )),
    }
}

type Result<T> = std::result::Result<T, Error>;

const NS: &str = "http://relaxng.org/ns/structure/1.0";

fn pattern(node: Node) -> Result<Pattern> {
    if node.is_element() && node.tag_name().namespace() == Some(NS) {
        check_standard_attrs(node)?;
        let pattern = match node.tag_name().name() {
            "element" => element(node).map(Pattern::Element),
            "attribute" => attribute(node).map(Pattern::Attribute),
            "group" => group(node),
            "interleave" => interleave(node),
            "choice" => choice(node),
            "optional" => optional(node),
            "zeroOrMore" => zero_or_more(node),
            "oneOrMore" => one_or_more(node),
            "list" => list(node).map(Pattern::List),
            "mixed" => mixed(node).map(Pattern::Mixed),
            "ref" => ref_patt(node).map(Pattern::Identifier),
            "parentRef" => parent_ref(node).map(Pattern::Parent),
            "empty" => empty(node),
            "text" => text(node),
            "value" => value(node).map(Pattern::DatatypeValue),
            "data" => data(node).map(Pattern::DatatypeName),
            "notAllowed" => not_allowed(node),
            "externalRef" => external_ref(node).map(Pattern::External),
            "grammar" => grammar(node, Leading::AttributesAndElements).map(Pattern::Grammar),
            _ => Err(Error::Expected(node.range(), "pattern")),
        }?;
        Ok(
            match annotations(node, Leading::AttributesAndElements, Follow::Annotations) {
                Some(annos) => Pattern::Annotated(annos, Box::new(pattern)),
                None => pattern,
            },
        )
    } else {
        Err(Error::Expected(node.range(), "pattern"))
    }
}

fn check_standard_attrs(node: Node) -> Result<()> {
    if let Some(dt_lib) = node.attribute_node("datatypeLibrary") {
        let val = dt_lib.value();
        if val.is_empty() {
            Ok(())
        } else {
            // TODO: move these checks into relaxng-model crate
            match fluent_uri::Uri::parse(val) {
                Ok(uri) => {
                    if uri.fragment().is_some() {
                        Err(Error::Unexpected(
                            dt_lib.range_value(),
                            "Datatype library URI must not include a fragment identifier",
                        ))
                    } else if uri.authority().is_none()
                        && uri.path().as_str().is_empty()
                        && uri.query().is_none()
                    {
                        // RFC 2396 requires scheme-specific part to be non-empty
                        Err(Error::Unexpected(
                            dt_lib.range_value(),
                            "Datatype library URI has empty scheme-specific part",
                        ))
                    } else {
                        Ok(())
                    }
                }
                Err(_) => Err(Error::Unexpected(
                    dt_lib.range_value(),
                    "Invalid datatype library URI",
                )),
            }
        }
    } else {
        Ok(())
    }
}

fn first_rng_child<'a, 'input: 'a>(node: Node<'a, 'input>) -> Option<Node<'a, 'input>> {
    let mut child = node.first_element_child();
    // TODO: error on non-whitespace text nodes?
    while let Some(node) = child {
        if is_rng_node(node) {
            return Some(node);
        }
        child = node.next_sibling_element();
    }
    None
}

fn next_rng_sibling<'a, 'input: 'a>(node: Node<'a, 'input>) -> Option<Node<'a, 'input>> {
    let mut child = node.next_sibling_element();
    // TODO: error on non-whitespace text nodes?
    while let Some(node) = child {
        if is_rng_node(node) {
            return Some(node);
        }
        child = node.next_sibling_element();
    }
    None
}
fn element(node: Node) -> Result<ElementPattern> {
    no_attrs_except(node, &["name", "ns", "datatypeLibrary"])?;
    let (name_class, pattern) = if let Some(name) = node.attribute_node("name") {
        let name_class = NameClass::Name(qname_att(node, &name, true)?);
        let pat_el = first_rng_child(node).ok_or(Error::Expected(node.range(), "pattern child"))?;
        let pattern = single_pattern_or_group(pat_el)?;
        (name_class, pattern)
    } else {
        let name_el = first_rng_child(node)
            .ok_or(Error::Expected(node.range(), "name and pattern children"))?;
        let name_class = name_class(name_el, InExcept::OutsideExcept)?;
        let pat_el =
            next_rng_sibling(name_el).ok_or(Error::Expected(node.range(), "pattern child"))?;
        let pattern = single_pattern_or_group(pat_el)?;
        (name_class, pattern)
    };
    Ok(ElementPattern {
        span: node.range().start + 1..node.range().start + 8,
        name_class,
        pattern: Box::new(pattern),
    })
}

fn no_attrs_except(node: Node, names: &[&str]) -> std::result::Result<(), Error> {
    if let Some(a) = node
        .attributes()
        .find(|a| is_rng_att(a) && !names.contains(&a.name()))
    {
        return Err(Error::Unexpected(a.range(), "Unexpected attribute"));
    }
    Ok(())
}

#[derive(PartialEq, Clone, Copy)]
enum InExcept {
    InsideExcept,
    OutsideExcept,
}

fn name_class(node: Node, in_except: InExcept) -> Result<NameClass> {
    if node.is_element()
        && node.tag_name().namespace() == Some("http://relaxng.org/ns/structure/1.0")
    {
        let name_class = match node.tag_name().name() {
            "name" => qname_el(node).map(NameClass::Name),
            "anyName" => {
                if in_except == InExcept::InsideExcept {
                    return Err(Error::Unexpected(
                        node.range(),
                        "<anyName> not allowed in <except>",
                    ));
                }
                any_name(node).map(NameClass::AnyName)
            }
            "nsName" => ns_name(node).map(NameClass::NsName),
            "choice" => name_class_choice(node, in_except),
            _ => Err(Error::Expected(
                node.range(),
                "Either <name> <anyName> <nsName> or <choice>",
            )),
        }?;
        Ok(
            match annotations(node, Leading::AttributesAndElements, Follow::Annotations) {
                Some(annos) => NameClass::Annotated(annos, Box::new(name_class)),
                None => name_class,
            },
        )
    } else {
        Err(Error::Expected(
            node.range(),
            "Either <name> <anyName> <nsName> or <choice>",
        ))
    }
}

fn any_name(node: Node) -> Result<AnyName> {
    let except = if let Some(ex) = first_rng_child(node) {
        if is_el(ex, "except") {
            if let Some(next) = next_rng_sibling(ex) {
                return Err(Error::Unexpected(
                    next.range(),
                    "No other elements allowed here",
                ));
            }
            Some(except_nameclass(ex)?)
        } else {
            return Err(Error::Unexpected(ex.range(), "Only <except> allowed here"));
        }
    } else {
        None
    };
    Ok(AnyName(except.map(Box::new)))
}

fn except_nameclass(node: Node) -> Result<NameClass> {
    let mut child =
        first_rng_child(node).ok_or(Error::Expected(node.range(), "Expected name-class child"))?;
    let mut pat = name_class(child, InExcept::InsideExcept)?;
    while let Some(node) = next_rng_sibling(child) {
        let this = name_class(node, InExcept::InsideExcept)?;
        pat = NameClass::Alt(AltName(Box::new(pat), Box::new(this)));
        child = node;
    }
    // <except> has no counterpart in the syntax tree, so its annotations go on its content
    Ok(
        match annotations(node, Leading::AttributesAndElements, Follow::Annotations) {
            Some(annos) => NameClass::Annotated(annos, Box::new(pat)),
            None => pat,
        },
    )
    // TODO: check that no child is <anyName>
}

fn ns_name(node: Node) -> Result<NsName> {
    let ns = get_ns(node);
    let except = if let Some(ex) = first_rng_child(node) {
        if is_el(ex, "except") {
            if let Some(next) = next_rng_sibling(ex) {
                return Err(Error::Unexpected(
                    next.range(),
                    "No other elements allowed here",
                ));
            }
            Some(except_nameclass(ex)?)
        } else {
            return Err(Error::Unexpected(ex.range(), "Only <except> allowed here"));
        }
    } else {
        None
    };
    Ok(NsName {
        // TODO: the NsName type was defined to match compact-syntax and doesn't really work with
        //       xml syntax; we need a representation that works for xml-syntax too
        name: NamespaceOrPrefix::NamespaceUri(ns.unwrap_or(Literal::new(0..0, String::new()))),
        except: except.map(Box::new),
    })
}

fn get_ns(node: Node) -> Option<Literal> {
    get_ns_att(node).map(|ns| Literal::new(ns.range_value(), ns.value().to_string()))
}

/// Find the 'ns' attribute on the element, or its nearest parent element, or None if there is no
/// ns attribute on any parent element
fn get_ns_att<'a, 'input: 'a>(start: Node<'a, 'input>) -> Option<Attribute<'a, 'input>> {
    let mut this = Some(start);
    while let Some(node) = this {
        if let Some(ns) = node.attribute_node("ns") {
            return Some(ns);
        }
        this = node.parent_element();
    }
    None
}

fn get_datatype_lib(node: Node) -> Option<Literal> {
    get_dt_lib_att(node).map(|ns| Literal::new(ns.range_value(), ns.value().to_string()))
}

/// Find the 'datatypeLibrary' attribute on the element, or its nearest parent element, or None if there is no
/// ns attribute on any parent element
fn get_dt_lib_att<'a, 'input: 'a>(start: Node<'a, 'input>) -> Option<Attribute<'a, 'input>> {
    let mut this = Some(start);
    while let Some(node) = this {
        if let Some(ns) = node.attribute_node("datatypeLibrary") {
            return Some(ns);
        }
        this = node.parent_element();
    }
    None
}

fn name_class_choice(node: Node, in_except: InExcept) -> Result<NameClass> {
    let mut child = first_rng_child(node).ok_or(Error::Expected(node.range(), "pattern child"))?;
    let mut name = name_class(child, in_except)?;
    while let Some(node) = next_rng_sibling(child) {
        let this = name_class(node, in_except)?;
        name = NameClass::Alt(AltName(Box::new(name), Box::new(this)));
        child = node;
    }
    Ok(name)
}

fn single_pattern_or_group(mut node: Node) -> Result<Pattern> {
    let start = node.range().start;
    let mut pat = pattern(node)?;
    while let Some(next) = next_rng_sibling(node) {
        let this = pattern(next)?;
        node = next;
        pat = Pattern::ListPair(start..node.range().end, Box::new(pat), Box::new(this));
    }
    Ok(pat)
}

fn attribute(node: Node) -> Result<AttributePattern> {
    no_attrs_except(node, &["name", "ns", "datatypeLibrary"])?;
    // For <attribute>, ns defaults to "" and does NOT inherit from ancestors (spec section 4.3)
    let ns = node.attribute_node("ns");
    let (name_class, rest) = if let Some(name) = node.attribute_node("name") {
        if name.value() == "xmlns" && (ns.is_none() || ns.unwrap().value() == "") {
            return Err(Error::Unexpected(
                name.range_value(),
                "Schemas may not define the xmlns attribute",
            ));
        }
        if ns.is_some() && ns.unwrap().value() == "http://www.w3.org/2000/xmlns" {
            // TODO: additionally supply the range where the ns was declared
            return Err(Error::Unexpected(
                name.range(),
                "Attributes may not use the http://www.w3.org/2000/xmlns namespace",
            ));
        }
        (
            NameClass::Name(qname_att(node, &name, false)?),
            first_rng_child(node),
        )
    } else {
        let name_el = first_rng_child(node)
            .ok_or(Error::Expected(node.range(), "name and pattern children"))?;
        let name_class = name_class(name_el, InExcept::OutsideExcept)?;
        (name_class, next_rng_sibling(name_el))
    };
    let (pattern, rest) = if let Some(child) = rest {
        (pattern(child)?, next_rng_sibling(child))
    } else {
        (Pattern::Text(node.range()), None)
    };
    if let Some(rest) = rest {
        return Err(Error::Unexpected(
            rest.range(),
            "Unexpected additional child element of <attribute>",
        ));
    }
    Ok(AttributePattern {
        span: node.range().start + 1..node.range().start + 10,
        name_class,
        pattern: Box::new(pattern),
    })
}

fn group(node: Node) -> Result<Pattern> {
    let patt = single_pattern_or_group(
        first_rng_child(node).ok_or(Error::Expected(node.range(), "pattern child"))?,
    )?;
    Ok(Pattern::Group(node.range(), Box::new(patt)))
}
fn interleave(node: Node) -> Result<Pattern> {
    let mut child = first_rng_child(node).ok_or(Error::Expected(node.range(), "pattern child"))?;
    let mut pat = pattern(child)?;
    while let Some(next) = next_rng_sibling(child) {
        let this = pattern(next)?;
        child = next;
        pat = Pattern::InterleavePair(node.range(), Box::new(pat), Box::new(this));
    }
    Ok(pat)
}

fn choice(node: Node) -> Result<Pattern> {
    let mut child = first_rng_child(node).ok_or(Error::Expected(node.range(), "pattern child"))?;
    let mut pat = pattern(child)?;
    while let Some(next) = next_rng_sibling(child) {
        let this = pattern(next)?;
        pat = Pattern::ChoicePair(node.range(), Box::new(pat), Box::new(this));
        child = next;
    }
    Ok(pat)
}

fn optional(node: Node) -> Result<Pattern> {
    let patt = single_pattern_or_group(
        first_rng_child(node).ok_or(Error::Expected(node.range(), "pattern child"))?,
    )?;
    Ok(Pattern::Optional(node.range(), Box::new(patt)))
}

fn zero_or_more(node: Node) -> Result<Pattern> {
    let patt = single_pattern_or_group(
        first_rng_child(node).ok_or(Error::Expected(node.range(), "pattern child"))?,
    )?;
    Ok(Pattern::ZeroOrMore(node.range(), Box::new(patt)))
}

fn one_or_more(node: Node) -> Result<Pattern> {
    let patt = single_pattern_or_group(
        first_rng_child(node).ok_or(Error::Expected(node.range(), "pattern child"))?,
    )?;
    Ok(Pattern::OneOrMore(node.range(), Box::new(patt)))
}

fn list(node: Node) -> Result<ListPattern> {
    let patt = single_pattern_or_group(
        first_rng_child(node).ok_or(Error::Expected(node.range(), "pattern child"))?,
    )?;
    Ok(ListPattern(node.range(), Box::new(patt)))
}

fn mixed(node: Node) -> Result<MixedPattern> {
    let patt = single_pattern_or_group(
        first_rng_child(node).ok_or(Error::Expected(node.range(), "pattern child"))?,
    )?;
    Ok(MixedPattern(node.range(), Box::new(patt)))
}

fn ref_patt(node: Node) -> Result<Identifier> {
    no_rng_element_children(node)?;
    if let Some(name) = node.attribute_node("name") {
        attr_ncname(node, &name)
    } else {
        Err(Error::Expected(node.range(), "name attribute"))
    }
}

fn parent_ref(node: Node) -> Result<Identifier> {
    no_rng_element_children(node)?;
    if let Some(name) = node.attribute_node("name") {
        attr_ncname(node, &name)
    } else {
        Err(Error::Expected(node.range(), "name attribute"))
    }
}

fn empty(node: Node) -> Result<Pattern> {
    no_attrs(node)?;
    no_rng_element_children(node)?;
    Ok(Pattern::Empty(node.range()))
}

fn text(node: Node) -> Result<Pattern> {
    no_attrs(node)?;
    no_rng_element_children(node)?;
    Ok(Pattern::Text(node.range()))
}

fn value(node: Node) -> Result<DatatypeValuePattern> {
    no_element_children(node)?;
    // TODO: have a better representation for 'unspecified' (default) datatype namespace that
    // doesn't need a bogus 0..0 span,
    let datatype_ns = get_datatype_lib(node).unwrap_or(Literal::new(0..0, "".to_string()));
    let type_name = node
        .attribute_node("type")
        .map(|attr| ncname(node, attr.range_value(), attr.value()))
        .transpose()?;
    let val = if let Some(child) = node.first_child() {
        let seg = LiteralSegment {
            body: child
                .text()
                .ok_or(Error::Expected(node.range(), "Text content"))?
                .to_string(),
        };
        Literal(child.range(), vec![seg])
    } else {
        // treat the value as ""
        let seg = LiteralSegment {
            body: "".to_string(),
        };
        Literal(node.range(), vec![seg])
    };
    let ns = get_ns_att(node).map(|a| a.value().to_string());
    // Capture in-scope namespace prefix bindings for resolving prefixed values (e.g., QNames)
    let ns_bindings: Vec<(String, String)> = node
        .namespaces()
        .filter_map(|n| {
            n.name()
                .map(|prefix| (prefix.to_string(), n.uri().to_string()))
        })
        .collect();
    Ok(DatatypeValuePattern(
        node.range(),
        type_name.map(
            |name| match (&datatype_ns.as_string_value()[..], &name.1[..]) {
                ("", "string") => DatatypeName::String,
                ("", "token") => DatatypeName::Token,
                _ => DatatypeName::NamespacedName(NamespacedName {
                    namespace_uri: datatype_ns,
                    localname: name,
                }),
            },
        ),
        val,
        ns,
        ns_bindings,
    ))
}

fn data(node: Node) -> Result<DatatypeNamePattern> {
    // TODO: have a better representation for 'unspecified' (default) datatype namespace that
    // doesn't need a bogus 0..0 span,
    let datatype_ns = get_datatype_lib(node).unwrap_or(Literal::new(0..0, "".to_string()));
    let type_attr = node
        .attribute_node("type")
        .ok_or(Error::Expected(node.range(), "type attribute"))?;
    // 'string' and 'token' name the built-in datatypes only under the empty
    // datatypeLibrary; under any other library they are that library's types.
    let type_name = match (
        &datatype_ns.as_string_value()[..],
        trim_xml_whitespace(type_attr.value()),
    ) {
        ("", "string") => DatatypeName::String,
        ("", "token") => DatatypeName::Token,
        _ => {
            let name = ncname(node, type_attr.range_value(), type_attr.value())?;
            DatatypeName::NamespacedName(NamespacedName {
                namespace_uri: datatype_ns,
                localname: name,
            })
        }
    };
    if let Some(a) = node
        .attributes()
        .find(|a| is_rng_att(a) && a.name() != "type" && a.name() != "datatypeLibrary")
    {
        return Err(Error::Unexpected(a.range(), "Unexpected attribute"));
    }

    let (params, rest) = if let Some(child) = first_rng_child(node) {
        params(child)?
    } else {
        (vec![], None)
    };
    let (except, rest) = if let Some(node) = rest {
        if !is_el(node, "except") {
            return Err(Error::Unexpected(node.range(), "Unexpected element"));
        }
        let except_patt =
            first_rng_child(node).ok_or(Error::Expected(node.range(), "child pattern element"))?;
        let except_patt = single_pattern_or_choice(except_patt)?;
        // <except> has no counterpart in the syntax tree, so its annotations go on its content
        let except_patt =
            match annotations(node, Leading::AttributesAndElements, Follow::Annotations) {
                Some(annos) => Pattern::Annotated(annos, Box::new(except_patt)),
                None => except_patt,
            };
        (Some(except_patt), next_rng_sibling(node))
    } else {
        (None, rest)
    };
    if let Some(rest) = rest {
        return Err(Error::Unexpected(rest.range(), "Unexpected element"));
    }
    Ok(DatatypeNamePattern(
        node.range(),
        type_name,
        Some(params),
        except.map(Box::new),
    ))
}

fn single_pattern_or_choice(mut node: Node) -> Result<Pattern> {
    let start = node.range().start;
    let mut pat = pattern(node)?;
    while let Some(next) = next_rng_sibling(node) {
        let this = pattern(next)?;
        node = next;
        pat = Pattern::ChoicePair(start..node.range().end, Box::new(pat), Box::new(this));
    }
    Ok(pat)
}

fn params<'a, 'input: 'a>(
    node: Node<'a, 'input>,
) -> Result<(Vec<Param>, Option<Node<'a, 'input>>)> {
    let mut result = vec![];
    let mut next = Some(node);
    while let Some(node) = next {
        if is_el(node, "param") {
            result.push(param(node)?);
        } else {
            break;
        }
        next = next_rng_sibling(node);
    }
    Ok((result, next))
}

fn param(node: Node) -> Result<Param> {
    let name = node
        .attribute_node("name")
        .ok_or(Error::Expected(node.range(), "name attribute"))?;
    let name = attr_ncname(node, &name)?;

    let child = node
        .first_child()
        .ok_or(Error::Expected(node.range(), "Text content"))?;
    let seg = LiteralSegment {
        body: child
            .text()
            .ok_or(Error::Expected(node.range(), "Text content"))?
            .to_string(),
    };
    let val = Literal(child.range(), vec![seg]);

    Ok(Param {
        span: node.range(),
        annotations: annotations(node, Leading::AttributesOnly, Follow::Annotations),
        name: IdentifierOrKeyword::Identifier(name),
        value: val,
    })
}

fn not_allowed(node: Node) -> Result<Pattern> {
    no_attrs(node)?;
    no_rng_element_children(node)?;
    Ok(Pattern::NotAllowed(node.range()))
}

fn external_ref(node: Node) -> Result<ExternalPattern> {
    let href = node
        .attribute_node("href")
        .ok_or(Error::Expected(node.range(), "href attribute"))?;

    // TODO: ExternalPattern's requirement for a 'literal' here is inconvenient, and its API should
    //       be altered to make using it here simpler
    let seg = LiteralSegment {
        body: rebase_path(node, href.value())?,
    };
    let val = Literal(href.range_value(), vec![seg]);

    let ns = get_ns_att(node).map(|a| a.value().to_string());

    Ok(ExternalPattern(val, None, ns))
}

fn grammar(node: Node, leading: Leading) -> Result<GrammarPattern> {
    let content = match leading {
        Leading::AttributesOnly => {
            contents(node.children(), grammar_content, GrammarContent::Annotation)?
        }
        Leading::AttributesAndElements => contents(
            after_leading_annotations(node),
            grammar_content,
            GrammarContent::Annotation,
        )?,
    };
    Ok(GrammarPattern {
        span: node.range(),
        content,
    })
}

fn contents<'a, 'input: 'a, T>(
    nodes: impl Iterator<Item = Node<'a, 'input>>,
    content: impl Fn(Node<'a, 'input>) -> Result<T>,
    annotation: impl Fn(AnnotationElement) -> T,
) -> Result<Vec<T>> {
    nodes
        .filter(Node::is_element)
        .map(|child| {
            if is_rng_node(child) {
                content(child)
            } else {
                Ok(annotation(annotation_element(child)))
            }
        })
        .collect()
}

fn grammar_content(node: Node) -> Result<GrammarContent> {
    if node.is_element()
        && node.tag_name().namespace() == Some("http://relaxng.org/ns/structure/1.0")
    {
        match node.tag_name().name() {
            "start" => start(node).map(GrammarContent::Define),
            "define" => define(node).map(GrammarContent::Define),
            "div" => div_grammar_content(node),
            "include" => include(node).map(GrammarContent::Include),
            _ => Err(Error::Expected(
                node.range(),
                "Expected <start> <define> <div> or <include> element",
            )),
        }
    } else {
        Err(Error::Expected(
            node.range(),
            "Expected <start> <define> <div> or <include> element",
        ))
    }
}

fn start(node: Node) -> Result<Define> {
    let combine = if let Some(combine) = node.attribute_node("combine") {
        match trim_xml_whitespace(combine.value()) {
            "choice" => AssignMethod::Choice,
            "interleave" => AssignMethod::Interleave,
            _ => {
                return Err(Error::Expected(
                    combine.range_value(),
                    "Expected either \"choice\" or \"interleave\"",
                ));
            }
        }
    } else {
        AssignMethod::Assign
    };
    if let Some(a) = node
        .attributes()
        .find(|a| is_rng_att(a) && a.name() != "combine")
    {
        return Err(Error::Unexpected(a.range(), "Unexpected attribute"));
    }
    let start_span = node.range().start + 1..node.range().start + 6;

    let child =
        first_rng_child(node).ok_or(Error::Expected(node.range(), "Child pattern element"))?;
    let patt = pattern(child)?;
    if let Some(rest) = next_rng_sibling(child) {
        return Err(Error::Unexpected(rest.range(), "Unexpected element"));
    }
    Ok(Define {
        span: node.range(),
        name: DefineName::Start(start_span),
        assign_method: combine,
        pattern: patt,
        annotations: annotations(node, Leading::AttributesAndElements, Follow::ParentContent),
    })
}

fn define(node: Node) -> Result<Define> {
    let combine = if let Some(combine) = node.attribute_node("combine") {
        match trim_xml_whitespace(combine.value()) {
            "choice" => AssignMethod::Choice,
            "interleave" => AssignMethod::Interleave,
            _ => {
                return Err(Error::Expected(
                    combine.range_value(),
                    "Expected either \"choice\" or \"interleave\"",
                ));
            }
        }
    } else {
        AssignMethod::Assign
    };

    let name = node
        .attribute_node("name")
        .ok_or(Error::Expected(node.range(), "name attribute"))?;
    let name = attr_ncname(node, &name)?;

    let patt = single_pattern_or_group(
        first_rng_child(node).ok_or(Error::Expected(node.range(), "Child pattern element"))?,
    )?;
    Ok(Define {
        span: node.range(),
        name: DefineName::Named(name),
        assign_method: combine,
        pattern: patt,
        annotations: annotations(node, Leading::AttributesAndElements, Follow::ParentContent),
    })
}

fn div_grammar_content(node: Node) -> Result<GrammarContent> {
    // foreign elements before the first RELAX NG element are the <div>'s own annotations
    let content = contents(
        after_leading_annotations(node),
        grammar_content,
        GrammarContent::Annotation,
    )?;
    Ok(GrammarContent::Div(Div {
        annotations: annotations(node, Leading::AttributesAndElements, Follow::ParentContent),
        content,
    }))
}

fn attr_ncname(node: Node, attr: &Attribute) -> Result<Identifier> {
    // TODO: further checks
    if attr.value().contains(':') {
        Err(Error::Unexpected(attr.range_value(), "Colon in NCName"))
    } else {
        let val = check_ncname(node, &attr.range_value(), attr.value(), "identifier")?;
        Ok(Identifier(attr.range_value(), val.to_string()))
    }
}

fn rebase_path(node: Node, href: &str) -> Result<String> {
    let bases = node
        .ancestors()
        .filter_map(|node| node.attribute_node(("http://www.w3.org/XML/1998/namespace", "base")))
        .collect::<Vec<_>>();
    let mut result: Option<PathBuf> = None;
    for base in bases.iter().rev() {
        let new = base.value();
        resolve(&mut result, new);
    }
    resolve(&mut result, href);
    Ok(result.unwrap().to_str().unwrap().to_string())
}

fn resolve(result: &mut Option<PathBuf>, new: &str) {
    *result = Some(if new.starts_with("/") {
        PathBuf::from(new)
    } else {
        match *result {
            Some(ref mut old) => {
                if !new.is_empty() && !old.as_os_str().as_encoded_bytes().ends_with(b"/") {
                    old.pop();
                }
                old.push(new);
                old.clone()
            }
            None => PathBuf::from(new),
        }
    });
}

fn include(node: Node) -> Result<Include> {
    let href = node
        .attribute_node("href")
        .ok_or(Error::Expected(node.range(), "href attribute"))?;

    let seg = LiteralSegment {
        body: rebase_path(node, href.value())?,
    };
    let val = Literal(href.range_value(), vec![seg]);

    // foreign elements before the first RELAX NG element are the <include>'s own annotations
    let content = contents(
        after_leading_annotations(node),
        include_content,
        IncludeContent::Annotation,
    )?;

    let ns = get_ns_att(node).map(|a| a.value().to_string());

    Ok(Include {
        uri: val,
        inherit: None,
        content: Some(content),
        annotations: annotations(node, Leading::AttributesAndElements, Follow::ParentContent),
        ns,
    })
}

fn include_content(node: Node) -> Result<IncludeContent> {
    if node.is_element()
        && node.tag_name().namespace() == Some("http://relaxng.org/ns/structure/1.0")
    {
        match node.tag_name().name() {
            "start" => start(node).map(IncludeContent::Define),
            "define" => define(node).map(IncludeContent::Define),
            "div" => div_include_content(node),
            _ => Err(Error::Expected(
                node.range(),
                "Expected <start> <define> or <div> element",
            )),
        }
    } else {
        Err(Error::Expected(
            node.range(),
            "Expected <start> <define> or <div> element",
        ))
    }
}

fn div_include_content(node: Node) -> Result<IncludeContent> {
    // foreign elements before the first RELAX NG element are the <div>'s own annotations
    let content = contents(
        after_leading_annotations(node),
        include_content,
        IncludeContent::Annotation,
    )?;
    Ok(IncludeContent::Div(Div {
        annotations: annotations(node, Leading::AttributesAndElements, Follow::ParentContent),
        content,
    }))
}

/// Resolve a QName from a `name` attribute on an `<element>` or `<attribute>` element.
/// For `<attribute>`, the `ns` attribute defaults to "" (does not inherit from ancestors)
/// per RELAX NG spec section 4.3.
fn qname_att(node: Node, name: &Attribute, inherit_ns: bool) -> Result<Name> {
    qname(node, &name.range_value(), name.value(), || {
        if inherit_ns {
            // For <element>: inherit ns from nearest ancestor
            get_ns(node).unwrap_or(Literal::new(0..0, String::new()))
        } else {
            // For <attribute>: only use ns if directly on this element, default to ""
            node.attribute_node("ns")
                .map(|a| Literal::new(a.range_value(), a.value().to_string()))
                .unwrap_or(Literal::new(0..0, String::new()))
        }
    })
}

fn qname_el(name: Node) -> Result<Name> {
    no_element_children(name)?;
    if let Some(val) = name.text() {
        let text_range = name.first_child().unwrap().range();
        qname(name, &text_range, val, || {
            // TODO allow None or something rather than inventing an 'empty' NcName
            get_ns(name).unwrap_or(Literal::new(0..0, "".to_string()))
        })
    } else {
        Err(Error::Expected(name.range(), "Text contents"))
    }
}

fn qname(
    node: Node,
    range: &Span,
    val: &str,
    unprefixed_ns: impl FnOnce() -> Literal,
) -> Result<Name> {
    let trimmed = trimmed_range(val);
    if let Some(colon) = val[trimmed.clone()].find(':') {
        let colon = trimmed.start + colon;
        let prefix = trimmed.start..colon;
        let local = colon + 1..trimmed.end;
        let prefix_span = sub_span(node, range, val, prefix.clone());
        check_ncname_in(node, range, val, prefix.clone(), "NCName")?;
        let namespace = lookup_namespace_def(node, Some(&val[prefix]))
            .ok_or_else(|| Error::Unexpected(prefix_span.clone(), "Unknown namespace prefix"))?;
        check_ncname_in(node, range, val, local.clone(), "NCName")?;
        let localname = NcName(
            sub_span(node, range, val, local.clone()),
            val[local].to_string(),
        );
        Ok(Name::NamespacedName(NamespacedName {
            namespace_uri: Literal::new(prefix_span, namespace.to_string()),
            localname,
        }))
    } else {
        let localname = ncname(node, range.clone(), val)?;
        Ok(Name::NamespacedName(NamespacedName {
            namespace_uri: unprefixed_ns(),
            localname,
        }))
    }
}

fn ncname(node: Node, range: Span, val: &str) -> Result<NcName> {
    let trimmed = check_ncname(node, &range, val, "NCName")?;
    Ok(NcName(range, trimmed.to_string()))
}

/// Checks that `val`, ignoring surrounding whitespace, is an NCName, returning the trimmed value.
///
/// `range` is the span of the source text that `val` was decoded from, and `node` is any node of
/// the same document.  On failure, the error's span is narrowed to the offending character where
/// that's possible (see [`sub_span`]), and `what` names the kind of name in the message.
fn check_ncname<'v>(node: Node, range: &Span, val: &'v str, what: &'static str) -> Result<&'v str> {
    let trimmed = trimmed_range(val);
    check_ncname_in(node, range, val, trimmed.clone(), what)?;
    Ok(&val[trimmed])
}

/// The byte range of `val` that remains once leading and trailing XML whitespace is removed.
fn trimmed_range(val: &str) -> Range<usize> {
    let start = val.len() - val.trim_start_matches(is_xml_whitespace).len();
    let end = val.trim_end_matches(is_xml_whitespace).len().max(start);
    start..end
}

/// Checks that the part of `val` within `sub` is exactly an NCName, with no surrounding
/// whitespace permitted.  Arguments are otherwise as for [`check_ncname`].
fn check_ncname_in(
    node: Node,
    range: &Span,
    val: &str,
    sub: Range<usize>,
    what: &'static str,
) -> Result<()> {
    let name = &val[sub.clone()];
    if name.is_empty() {
        return Err(Error::Expected(range.clone(), "Expected identifier"));
    }
    for (i, c) in name.char_indices() {
        let ok = if i == 0 {
            is_nc_name_start_char(c)
        } else {
            is_nc_name_char(c)
        };
        if !ok {
            let at = sub.start + i;
            return Err(Error::UnexpectedChar {
                span: sub_span(node, range, val, at..at + c.len_utf8()),
                ch: c,
                at_start: i == 0,
                what,
            });
        }
    }
    Ok(())
}

/// Maps `sub`, a byte range within the decoded text `val`, to a span of the schema source, given
/// that `range` is the span of the raw source text which decoded to `val`.
///
/// Character and entity references, CDATA sections and attribute-value normalisation can make the
/// raw text differ from the decoded text, so that offsets within one don't locate anything in the
/// other (and may not even fall on a character boundary).  Unless the raw text is identical to
/// `val`, the whole of `range` is returned instead.
fn sub_span(node: Node, range: &Span, val: &str, sub: Range<usize>) -> Span {
    if node.document().input_text().get(range.clone()) == Some(val) {
        range.start + sub.start..range.start + sub.end
    } else {
        range.clone()
    }
}

fn lookup_namespace_def<'a, 'input: 'a>(
    node: Node<'a, 'input>,
    prefix: Option<&str>,
) -> Option<&'a str> {
    if prefix == Some("xml") {
        Some("http://www.w3.org/XML/1998/namespace")
    } else {
        node.namespaces()
            .find(|ns| ns.name() == prefix)
            .map(|n| n.uri())
    }
}

/// XML 1.0 4th Edition BaseChar production (Appendix B)
fn is_base_char(c: char) -> bool {
    matches!(c,
        '\u{0041}'..='\u{005A}' | '\u{0061}'..='\u{007A}' | '\u{00C0}'..='\u{00D6}'
        | '\u{00D8}'..='\u{00F6}' | '\u{00F8}'..='\u{00FF}' | '\u{0100}'..='\u{0131}'
        | '\u{0134}'..='\u{013E}' | '\u{0141}'..='\u{0148}' | '\u{014A}'..='\u{017E}'
        | '\u{0180}'..='\u{01C3}' | '\u{01CD}'..='\u{01F0}' | '\u{01F4}'..='\u{01F5}'
        | '\u{01FA}'..='\u{0217}' | '\u{0250}'..='\u{02A8}' | '\u{02BB}'..='\u{02C1}'
        | '\u{0386}' | '\u{0388}'..='\u{038A}' | '\u{038C}'
        | '\u{038E}'..='\u{03A1}' | '\u{03A3}'..='\u{03CE}' | '\u{03D0}'..='\u{03D6}'
        | '\u{03DA}' | '\u{03DC}' | '\u{03DE}' | '\u{03E0}'
        | '\u{03E2}'..='\u{03F3}' | '\u{0401}'..='\u{040C}' | '\u{040E}'..='\u{044F}'
        | '\u{0451}'..='\u{045C}' | '\u{045E}'..='\u{0481}' | '\u{0490}'..='\u{04C4}'
        | '\u{04C7}'..='\u{04C8}' | '\u{04CB}'..='\u{04CC}' | '\u{04D0}'..='\u{04EB}'
        | '\u{04EE}'..='\u{04F5}' | '\u{04F8}'..='\u{04F9}' | '\u{0531}'..='\u{0556}'
        | '\u{0559}' | '\u{0561}'..='\u{0586}' | '\u{05D0}'..='\u{05EA}'
        | '\u{05F0}'..='\u{05F2}' | '\u{0621}'..='\u{063A}' | '\u{0641}'..='\u{064A}'
        | '\u{0671}'..='\u{06B7}' | '\u{06BA}'..='\u{06BE}' | '\u{06C0}'..='\u{06CE}'
        | '\u{06D0}'..='\u{06D3}' | '\u{06D5}' | '\u{06E5}'..='\u{06E6}'
        | '\u{0905}'..='\u{0939}' | '\u{093D}' | '\u{0958}'..='\u{0961}'
        | '\u{0985}'..='\u{098C}' | '\u{098F}'..='\u{0990}' | '\u{0993}'..='\u{09A8}'
        | '\u{09AA}'..='\u{09B0}' | '\u{09B2}' | '\u{09B6}'..='\u{09B9}'
        | '\u{09DC}'..='\u{09DD}' | '\u{09DF}'..='\u{09E1}' | '\u{09F0}'..='\u{09F1}'
        | '\u{0A05}'..='\u{0A0A}' | '\u{0A0F}'..='\u{0A10}' | '\u{0A13}'..='\u{0A28}'
        | '\u{0A2A}'..='\u{0A30}' | '\u{0A32}'..='\u{0A33}' | '\u{0A35}'..='\u{0A36}'
        | '\u{0A38}'..='\u{0A39}' | '\u{0A59}'..='\u{0A5C}' | '\u{0A5E}'
        | '\u{0A72}'..='\u{0A74}' | '\u{0A85}'..='\u{0A8B}' | '\u{0A8D}'
        | '\u{0A8F}'..='\u{0A91}' | '\u{0A93}'..='\u{0AA8}' | '\u{0AAA}'..='\u{0AB0}'
        | '\u{0AB2}'..='\u{0AB3}' | '\u{0AB5}'..='\u{0AB9}' | '\u{0ABD}' | '\u{0AE0}'
        | '\u{0B05}'..='\u{0B0C}' | '\u{0B0F}'..='\u{0B10}' | '\u{0B13}'..='\u{0B28}'
        | '\u{0B2A}'..='\u{0B30}' | '\u{0B32}'..='\u{0B33}' | '\u{0B36}'..='\u{0B39}'
        | '\u{0B3D}' | '\u{0B5C}'..='\u{0B5D}' | '\u{0B5F}'..='\u{0B61}'
        | '\u{0B85}'..='\u{0B8A}' | '\u{0B8E}'..='\u{0B90}' | '\u{0B92}'..='\u{0B95}'
        | '\u{0B99}'..='\u{0B9A}' | '\u{0B9C}' | '\u{0B9E}'..='\u{0B9F}'
        | '\u{0BA3}'..='\u{0BA4}' | '\u{0BA8}'..='\u{0BAA}' | '\u{0BAE}'..='\u{0BB5}'
        | '\u{0BB7}'..='\u{0BB9}' | '\u{0C05}'..='\u{0C0C}' | '\u{0C0E}'..='\u{0C10}'
        | '\u{0C12}'..='\u{0C28}' | '\u{0C2A}'..='\u{0C33}' | '\u{0C35}'..='\u{0C39}'
        | '\u{0C60}'..='\u{0C61}' | '\u{0C85}'..='\u{0C8C}' | '\u{0C8E}'..='\u{0C90}'
        | '\u{0C92}'..='\u{0CA8}' | '\u{0CAA}'..='\u{0CB3}' | '\u{0CB5}'..='\u{0CB9}'
        | '\u{0CDE}' | '\u{0CE0}'..='\u{0CE1}' | '\u{0D05}'..='\u{0D0C}'
        | '\u{0D0E}'..='\u{0D10}' | '\u{0D12}'..='\u{0D28}' | '\u{0D2A}'..='\u{0D39}'
        | '\u{0D60}'..='\u{0D61}' | '\u{0E01}'..='\u{0E2E}' | '\u{0E30}'
        | '\u{0E32}'..='\u{0E33}' | '\u{0E40}'..='\u{0E45}' | '\u{0E81}'..='\u{0E82}'
        | '\u{0E84}' | '\u{0E87}'..='\u{0E88}' | '\u{0E8A}' | '\u{0E8D}'
        | '\u{0E94}'..='\u{0E97}' | '\u{0E99}'..='\u{0E9F}' | '\u{0EA1}'..='\u{0EA3}'
        | '\u{0EA5}' | '\u{0EA7}' | '\u{0EAA}'..='\u{0EAB}'
        | '\u{0EAD}'..='\u{0EAE}' | '\u{0EB0}' | '\u{0EB2}'..='\u{0EB3}' | '\u{0EBD}'
        | '\u{0EC0}'..='\u{0EC4}' | '\u{0F40}'..='\u{0F47}' | '\u{0F49}'..='\u{0F69}'
        | '\u{10A0}'..='\u{10C5}' | '\u{10D0}'..='\u{10F6}' | '\u{1100}'
        | '\u{1102}'..='\u{1103}' | '\u{1105}'..='\u{1107}' | '\u{1109}'
        | '\u{110B}'..='\u{110C}' | '\u{110E}'..='\u{1112}' | '\u{113C}' | '\u{113E}'
        | '\u{1140}' | '\u{114C}' | '\u{114E}' | '\u{1150}'
        | '\u{1154}'..='\u{1155}' | '\u{1159}' | '\u{115F}'..='\u{1161}' | '\u{1163}'
        | '\u{1165}' | '\u{1167}' | '\u{1169}' | '\u{116D}'..='\u{116E}'
        | '\u{1172}'..='\u{1173}' | '\u{1175}' | '\u{119E}' | '\u{11A8}' | '\u{11AB}'
        | '\u{11AE}'..='\u{11AF}' | '\u{11B7}'..='\u{11B8}' | '\u{11BA}'
        | '\u{11BC}'..='\u{11C2}' | '\u{11EB}' | '\u{11F0}' | '\u{11F9}'
        | '\u{1E00}'..='\u{1E9B}' | '\u{1EA0}'..='\u{1EF9}' | '\u{1F00}'..='\u{1F15}'
        | '\u{1F18}'..='\u{1F1D}' | '\u{1F20}'..='\u{1F45}' | '\u{1F48}'..='\u{1F4D}'
        | '\u{1F50}'..='\u{1F57}' | '\u{1F59}' | '\u{1F5B}' | '\u{1F5D}'
        | '\u{1F5F}'..='\u{1F7D}' | '\u{1F80}'..='\u{1FB4}' | '\u{1FB6}'..='\u{1FBC}'
        | '\u{1FBE}' | '\u{1FC2}'..='\u{1FC4}' | '\u{1FC6}'..='\u{1FCC}'
        | '\u{1FD0}'..='\u{1FD3}' | '\u{1FD6}'..='\u{1FDB}' | '\u{1FE0}'..='\u{1FEC}'
        | '\u{1FF2}'..='\u{1FF4}' | '\u{1FF6}'..='\u{1FFC}' | '\u{2126}'
        | '\u{212A}'..='\u{212B}' | '\u{212E}' | '\u{2180}'..='\u{2182}'
        | '\u{3041}'..='\u{3094}' | '\u{30A1}'..='\u{30FA}' | '\u{3105}'..='\u{312C}'
        | '\u{AC00}'..='\u{D7A3}'
    )
}

/// XML 1.0 4th Edition Ideographic production (Appendix B)
fn is_ideographic(c: char) -> bool {
    matches!(c, '\u{4E00}'..='\u{9FA5}' | '\u{3007}' | '\u{3021}'..='\u{3029}')
}

/// XML 1.0 4th Edition CombiningChar production (Appendix B)
fn is_combining_char(c: char) -> bool {
    matches!(c,
        '\u{0300}'..='\u{0345}' | '\u{0360}'..='\u{0361}' | '\u{0483}'..='\u{0486}'
        | '\u{0591}'..='\u{05A1}' | '\u{05A3}'..='\u{05B9}' | '\u{05BB}'..='\u{05BD}'
        | '\u{05BF}' | '\u{05C1}'..='\u{05C2}' | '\u{05C4}'
        | '\u{064B}'..='\u{0652}' | '\u{0670}' | '\u{06D6}'..='\u{06DC}'
        | '\u{06DD}'..='\u{06DF}' | '\u{06E0}'..='\u{06E4}' | '\u{06E7}'..='\u{06E8}'
        | '\u{06EA}'..='\u{06ED}' | '\u{0901}'..='\u{0903}' | '\u{093C}'
        | '\u{093E}'..='\u{094C}' | '\u{094D}' | '\u{0951}'..='\u{0954}'
        | '\u{0962}'..='\u{0963}' | '\u{0981}'..='\u{0983}' | '\u{09BC}'
        | '\u{09BE}' | '\u{09BF}' | '\u{09C0}'..='\u{09C4}'
        | '\u{09C7}'..='\u{09C8}' | '\u{09CB}'..='\u{09CD}' | '\u{09D7}'
        | '\u{09E2}'..='\u{09E3}' | '\u{0A02}' | '\u{0A3C}' | '\u{0A3E}' | '\u{0A3F}'
        | '\u{0A40}'..='\u{0A42}' | '\u{0A47}'..='\u{0A48}' | '\u{0A4B}'..='\u{0A4D}'
        | '\u{0A70}'..='\u{0A71}' | '\u{0A81}'..='\u{0A83}' | '\u{0ABC}'
        | '\u{0ABE}'..='\u{0AC5}' | '\u{0AC7}'..='\u{0AC9}' | '\u{0ACB}'..='\u{0ACD}'
        | '\u{0B01}'..='\u{0B03}' | '\u{0B3C}' | '\u{0B3E}'..='\u{0B43}'
        | '\u{0B47}'..='\u{0B48}' | '\u{0B4B}'..='\u{0B4D}' | '\u{0B56}'..='\u{0B57}'
        | '\u{0B82}'..='\u{0B83}' | '\u{0BBE}'..='\u{0BC2}' | '\u{0BC6}'..='\u{0BC8}'
        | '\u{0BCA}'..='\u{0BCD}' | '\u{0BD7}' | '\u{0C01}'..='\u{0C03}'
        | '\u{0C3E}'..='\u{0C44}' | '\u{0C46}'..='\u{0C48}' | '\u{0C4A}'..='\u{0C4D}'
        | '\u{0C55}'..='\u{0C56}' | '\u{0C82}'..='\u{0C83}' | '\u{0CBE}'..='\u{0CC4}'
        | '\u{0CC6}'..='\u{0CC8}' | '\u{0CCA}'..='\u{0CCD}' | '\u{0CD5}'..='\u{0CD6}'
        | '\u{0D02}'..='\u{0D03}' | '\u{0D3E}'..='\u{0D43}' | '\u{0D46}'..='\u{0D48}'
        | '\u{0D4A}'..='\u{0D4D}' | '\u{0D57}' | '\u{0E31}' | '\u{0E34}'..='\u{0E3A}'
        | '\u{0E47}'..='\u{0E4E}' | '\u{0EB1}' | '\u{0EB4}'..='\u{0EB9}'
        | '\u{0EBB}'..='\u{0EBC}' | '\u{0EC8}'..='\u{0ECD}' | '\u{0F18}'..='\u{0F19}'
        | '\u{0F35}' | '\u{0F37}' | '\u{0F39}' | '\u{0F3E}' | '\u{0F3F}'
        | '\u{0F71}'..='\u{0F84}' | '\u{0F86}'..='\u{0F8B}' | '\u{0F90}'..='\u{0F95}'
        | '\u{0F97}' | '\u{0F99}'..='\u{0FAD}' | '\u{0FB1}'..='\u{0FB7}' | '\u{0FB9}'
        | '\u{20D0}'..='\u{20DC}' | '\u{20E1}' | '\u{302A}'..='\u{302F}'
        | '\u{3099}' | '\u{309A}'
    )
}

/// XML 1.0 4th Edition Digit production (Appendix B)
fn is_xml_digit(c: char) -> bool {
    matches!(c,
        '\u{0030}'..='\u{0039}' | '\u{0660}'..='\u{0669}' | '\u{06F0}'..='\u{06F9}'
        | '\u{0966}'..='\u{096F}' | '\u{09E6}'..='\u{09EF}' | '\u{0A66}'..='\u{0A6F}'
        | '\u{0AE6}'..='\u{0AEF}' | '\u{0B66}'..='\u{0B6F}' | '\u{0BE7}'..='\u{0BEF}'
        | '\u{0C66}'..='\u{0C6F}' | '\u{0CE6}'..='\u{0CEF}' | '\u{0D66}'..='\u{0D6F}'
        | '\u{0E50}'..='\u{0E59}' | '\u{0ED0}'..='\u{0ED9}' | '\u{0F20}'..='\u{0F29}'
    )
}

/// XML 1.0 4th Edition Extender production (Appendix B)
fn is_extender(c: char) -> bool {
    matches!(c,
        '\u{00B7}' | '\u{02D0}' | '\u{02D1}' | '\u{0387}' | '\u{0640}' | '\u{0E46}'
        | '\u{0EC6}' | '\u{3005}' | '\u{3031}'..='\u{3035}' | '\u{309D}'..='\u{309E}'
        | '\u{30FC}'..='\u{30FE}'
    )
}

/// NCName start character: Letter (BaseChar | Ideographic) | '_'
/// per XML 1.0 4th Edition + XML Namespaces
fn is_nc_name_start_char(c: char) -> bool {
    c == '_' || is_base_char(c) || is_ideographic(c)
}

/// NCName continuation character: Letter | Digit | '.' | '-' | '_' | ':' | CombiningChar | Extender
/// per XML 1.0 4th Edition + XML Namespaces (minus ':')
fn is_nc_name_char(c: char) -> bool {
    is_nc_name_start_char(c)
        || is_xml_digit(c)
        || is_combining_char(c)
        || is_extender(c)
        || c == '.'
        || c == '-'
}

/// Which of an element's annotations come before its RELAX NG content
#[derive(PartialEq, Clone, Copy)]
enum Leading {
    /// Foreign attributes only, since any foreign child elements are content (as in a root
    /// `<grammar>` that has no foreign attributes) or not allowed (as in `<param>`)
    AttributesOnly,
    /// Foreign attributes, and foreign child elements that precede the first RELAX NG child
    AttributesAndElements,
}

/// What the foreign elements that follow an element (before its next RELAX NG sibling) are
#[derive(PartialEq, Clone, Copy)]
enum Follow {
    /// The element's follow annotations, as with the compact syntax's `>>`
    Annotations,
    /// Content of the parent, as for a `<define>` in a `<grammar>` or `<div>`
    ParentContent,
}

/// The annotations of the given RELAX NG element
///
///  - foreign attributes, and foreign child elements before the first RELAX NG child, are
///    initial annotations (`[ … ]` before the pattern)
///  - foreign elements after the element, and before its next RELAX NG sibling, are follow
///    annotations (`>> …` after the pattern)
fn annotations(node: Node, leading: Leading, follow: Follow) -> Option<Annotations> {
    let attribute_annotations = annotation_attributes(node);
    let element_annotations: Vec<_> = if leading == Leading::AttributesAndElements {
        node.children()
            .filter(Node::is_element)
            .take_while(|c| !is_rng_node(*c))
            .map(annotation_element)
            .collect()
    } else {
        vec![]
    };
    let follow_elements: Vec<_> = if follow == Follow::Annotations {
        node.next_siblings()
            .skip(1)
            .filter(Node::is_element)
            .take_while(|c| !is_rng_node(*c))
            .map(annotation_element)
            .collect()
    } else {
        vec![]
    };
    let initial = if attribute_annotations.is_empty() && element_annotations.is_empty() {
        None
    } else {
        Some(InitialAnnotation {
            span: node.range(),
            attribute_annotations,
            element_annotations,
        })
    };
    if initial.is_none() && follow_elements.is_empty() {
        None
    } else {
        Some(Annotations {
            documentation: vec![],
            initial,
            follow_elements,
        })
    }
}

/// The children of the given element that follow its leading foreign elements
fn after_leading_annotations<'a, 'input: 'a>(
    node: Node<'a, 'input>,
) -> impl Iterator<Item = Node<'a, 'input>> {
    node.children()
        .skip_while(|c| !c.is_element() || !is_rng_node(*c))
}

/// The foreign attributes of a RELAX NG element
fn annotation_attributes(node: Node) -> Vec<AnnotationAttribute> {
    node.attributes()
        .filter(|a| !is_rng_att(a))
        .map(|a| annotation_attribute(&a))
        .collect()
}

fn annotation_attribute(a: &Attribute) -> AnnotationAttribute {
    AnnotationAttribute {
        span: a.range(),
        name: annotation_name(a.range_qname(), a.namespace(), a.name()),
        value: Literal::new(a.range_value(), a.value().to_string()),
    }
}

/// A foreign element and its content.  Unlike on RELAX NG elements, any attribute (including an
/// unqualified one) of a foreign element is part of the annotation.
fn annotation_element(node: Node) -> AnnotationElement {
    AnnotationElement {
        span: node.range(),
        name: annotation_name(
            element_qname_range(node),
            node.tag_name().namespace(),
            node.tag_name().name(),
        ),
        annotation_attributes: node
            .attributes()
            .map(|a| annotation_attribute(&a))
            .collect(),
        annotation_elements_or_literals: node
            .children()
            .filter_map(|c| {
                if c.is_element() {
                    Some(AnnotationElementOrLiteral::Element(annotation_element(c)))
                } else if c.is_text() {
                    c.text().map(|t| {
                        AnnotationElementOrLiteral::Literal(Literal::new(c.range(), t.to_string()))
                    })
                } else {
                    // comments and processing instructions
                    None
                }
            })
            .collect(),
    }
}

/// The range of an element's qualified name in the source text.  roxmltree does not provide this
/// for an element, so find the end of the name that follows the <.
fn element_qname_range(node: Node) -> Range<usize> {
    let text = node.document().input_text();
    let start = node.range().start + 1;
    let len = text[start..]
        .find(|c: char| is_xml_whitespace(c) || matches!(c, '/' | '>'))
        .unwrap_or(text.len() - start);
    start..start + len
}

/// The name of an annotation attribute or element whose qualified name is at qname in the
/// source text, with the prefix (if any) as the span of the namespace URI
fn annotation_name(qname: Range<usize>, ns: Option<&str>, local: &str) -> Name {
    let Range { start, end } = qname;
    let local_start = end - local.len();
    // the prefix, without its colon; empty for an unprefixed name
    let prefix_span = if local_start > start {
        start..local_start - 1
    } else {
        start..start
    };
    Name::NamespacedName(NamespacedName {
        namespace_uri: Literal::new(prefix_span, ns.unwrap_or("").to_string()),
        localname: NcName(local_start..end, local.to_string()),
    })
}

fn is_el(node: Node, name: &'static str) -> bool {
    node.is_element() && node.tag_name().name() == name && is_rng_node(node)
}

fn is_rng_node(node: Node) -> bool {
    is_rng(node.tag_name().namespace())
}

fn is_rng_att(a: &Attribute) -> bool {
    // if an attribute has no namespace prefix, then it is not formally in the default namesapce
    // of the document (as an element with no namespace prefix would be).  Here we assume that we
    // only ever call this function on an attribute that was on an element within the relaxng
    // namespace, and that in the context of relaxng elements unprefixed attributes are relaxng
    // attributes :)
    a.namespace().is_none() || is_rng(a.namespace())
}

fn is_rng(ns: Option<&str>) -> bool {
    ns == Some("http://relaxng.org/ns/structure/1.0")
}

fn no_attrs(node: Node) -> Result<()> {
    if let Some(att) = node.attributes().find(|a| is_rng_att(a)) {
        Err(Error::Unexpected(att.range(), "Unexpected attribute"))
    } else {
        Ok(())
    }
}

fn no_rng_element_children(node: Node) -> Result<()> {
    if let Some(child) = first_rng_child(node) {
        Err(Error::Unexpected(child.range(), "Unexpected child element"))
    } else {
        Ok(())
    }
}

fn no_element_children(node: Node) -> Result<()> {
    if let Some(child) = node.first_element_child() {
        Err(Error::Unexpected(child.range(), "Unexpected child element"))
    } else {
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use crate::syntax::types::*;
    use assert_matches::*;

    const XSD: &str = "http://www.w3.org/2001/XMLSchema-datatypes";

    fn parse_pattern(xml: &str) -> Pattern {
        let doc = roxmltree::Document::parse(xml).expect("Parsing XML");
        super::pattern(doc.root_element()).unwrap()
    }

    #[test]
    fn data_token_resolves_against_inherited_datatype_library() {
        let pat = parse_pattern(&format!(
            "<element xmlns=\"http://relaxng.org/ns/structure/1.0\" \
                      datatypeLibrary=\"{XSD}\" name=\"d\">\
               <data type=\"token\"><param name=\"pattern\">[a-z]+</param></data>\
             </element>"
        ));
        let Pattern::Element(el) = pat else {
            panic!("Expected an <element>")
        };
        assert_matches!(
            *el.pattern,
            Pattern::DatatypeName(DatatypeNamePattern(
                _,
                DatatypeName::NamespacedName(NamespacedName { ref namespace_uri, .. }),
                Some(_),
                _,
            )) if namespace_uri.as_string_value() == XSD
        );
    }

    #[test]
    fn data_token_is_builtin_without_datatype_library() {
        let pat =
            parse_pattern("<data xmlns=\"http://relaxng.org/ns/structure/1.0\" type=\"token\"/>");
        assert_matches!(
            pat,
            Pattern::DatatypeName(DatatypeNamePattern(_, DatatypeName::Token, Some(ref p), _)) if p.is_empty()
        );
    }

    #[test]
    fn data_string_is_builtin_without_datatype_library() {
        let pat =
            parse_pattern("<data xmlns=\"http://relaxng.org/ns/structure/1.0\" type=\"string\"/>");
        assert_matches!(
            pat,
            Pattern::DatatypeName(DatatypeNamePattern(_, DatatypeName::String, Some(ref p), _)) if p.is_empty()
        );
    }

    #[test]
    fn value_token_resolves_against_inherited_datatype_library() {
        let pat = parse_pattern(&format!(
            "<value xmlns=\"http://relaxng.org/ns/structure/1.0\" \
                    datatypeLibrary=\"{XSD}\" type=\"token\">x</value>"
        ));
        assert_matches!(
            pat,
            Pattern::DatatypeValue(DatatypeValuePattern(
                _,
                Some(DatatypeName::NamespacedName(NamespacedName { ref namespace_uri, .. })),
                ..
            )) if namespace_uri.as_string_value() == XSD
        );
    }

    #[test]
    fn it_works() {
        let doc = roxmltree::Document::parse(
            "<?xml version = '1.0' encoding = 'utf-8' ?>
 <element xmlns=\"http://relaxng.org/ns/structure/1.0\" name=\"library\"><text/></element>",
        )
        .expect("Parsing XML");
        let result = super::pattern(doc.root_element()).unwrap();
        if let Pattern::Element(el) = result {
            assert_matches!(
                el.name_class,
                NameClass::Name(Name::NamespacedName(NamespacedName { namespace_uri: _, localname: NcName(_, name)})) if name == "library"
            )
        } else {
            panic!("Expected an <element>")
        }
    }

    fn name_element(schema: &str) -> super::Result<Name> {
        let doc = roxmltree::Document::parse(schema).expect("Parsing XML");
        match super::pattern(doc.root_element())? {
            Pattern::Element(el) => match el.name_class {
                NameClass::Name(name) => Ok(name),
                other => panic!("Expected a name, got {other:?}"),
            },
            _ => panic!("Expected an <element>"),
        }
    }

    #[test]
    fn prefixed_name_element_resolves_against_xmlns() {
        let name = name_element(
            "<element xmlns=\"http://relaxng.org/ns/structure/1.0\" xmlns:eg=\"http://example.com/ns\"><name>eg:foo</name><text/></element>",
        );
        assert_matches!(
            name,
            Ok(Name::NamespacedName(NamespacedName { namespace_uri: ns, localname: NcName(_, local) }))
                if ns.as_string_value() == "http://example.com/ns" && local == "foo"
        )
    }

    #[test]
    fn prefixed_name_element_resolves_against_ancestor_xmlns() {
        let doc = roxmltree::Document::parse(
            "<grammar xmlns=\"http://relaxng.org/ns/structure/1.0\" xmlns:eg=\"http://example.com/ns\"><start><element><name> eg:foo </name><text/></element></start></grammar>",
        )
        .expect("Parsing XML");
        let name_node = doc.descendants().find(|n| n.has_tag_name("name")).unwrap();
        let name = super::qname_el(name_node);
        assert_matches!(
            name,
            Ok(Name::NamespacedName(NamespacedName { namespace_uri: ns, localname: NcName(_, local) }))
                if ns.as_string_value() == "http://example.com/ns" && local == "foo"
        )
    }

    #[test]
    fn prefixed_name_element_with_undeclared_prefix_is_an_error() {
        let schema = "<element xmlns=\"http://relaxng.org/ns/structure/1.0\"><name>eg:foo</name><text/></element>";
        let name = name_element(schema);
        let prefix_start = schema.find("eg:").unwrap();
        assert_matches!(
            name,
            Err(super::Error::Unexpected(span, "Unknown namespace prefix"))
                if span == (prefix_start..prefix_start + 2)
        )
    }

    /// Parses `xml` as a pattern, expecting it to fail with an `UnexpectedChar` error, and returns
    /// the source text the error's span covers, along with the error's message.
    fn unexpected_char(xml: &str) -> (&str, String) {
        let doc = roxmltree::Document::parse(xml).expect("Parsing XML");
        match super::pattern(doc.root_element()) {
            Err(ref e @ super::Error::UnexpectedChar { ref span, .. }) => {
                (&xml[span.clone()], e.to_string())
            }
            other => panic!("Expected an UnexpectedChar error, got {other:?}"),
        }
    }

    const RNG: &str = "xmlns=\"http://relaxng.org/ns/structure/1.0\"";

    #[test]
    fn ncname_error_spans_whole_multibyte_start_char() {
        // U+0E35 is a combining mark, so a NameChar but not a NameStartChar
        let xml = format!("<element {RNG} name=\"\u{e35}\"><empty/></element>");
        assert_eq!(
            unexpected_char(&xml),
            (
                "\u{e35}",
                r"Unexpected character '\u{e35}' at start of NCName".to_string()
            )
        );
    }

    #[test]
    fn ncname_error_spans_whole_multibyte_later_char() {
        // U+0E00 is unassigned, so not a NameChar, and not printable either
        let xml = format!("<element {RNG} name=\"a\u{e00}\"><empty/></element>");
        assert_eq!(
            unexpected_char(&xml),
            (
                "\u{e00}",
                r"Unexpected character '\u{e00}' in NCName".to_string()
            )
        );
    }

    #[test]
    fn ncname_error_gives_code_point_of_printable_non_ascii() {
        // U+00D7 MULTIPLICATION SIGN is not a NameChar
        let xml = format!("<element {RNG} name=\"a\u{d7}b\"><empty/></element>");
        assert_eq!(
            unexpected_char(&xml),
            (
                "\u{d7}",
                "Unexpected character '\u{d7}' (U+00D7) in NCName".to_string()
            )
        );
    }

    #[test]
    fn ncname_error_span_allows_for_leading_whitespace() {
        let xml = format!("<element {RNG} name=\" \u{e35}\"><empty/></element>");
        assert_eq!(unexpected_char(&xml).0, "\u{e35}");
        let xml = format!("<element {RNG} name=\"   a@b\"><empty/></element>");
        assert_eq!(
            unexpected_char(&xml),
            ("@", "Unexpected character '@' in NCName".to_string())
        );
    }

    #[test]
    fn ncname_error_quotes_whitespace_as_escape() {
        let xml = format!("<element {RNG}><name>a\tb</name><empty/></element>");
        assert_eq!(
            unexpected_char(&xml),
            ("\t", r"Unexpected character '\t' in NCName".to_string())
        );
    }

    #[test]
    fn ncname_error_span_in_prefixed_name() {
        let xml =
            format!("<element {RNG} xmlns:p=\"urn:p\" name=\"p:a\u{e00}\"><empty/></element>");
        assert_eq!(unexpected_char(&xml).0, "\u{e00}");
    }

    #[test]
    fn qname_rejects_space_after_colon() {
        let xml = format!("<element {RNG} xmlns:p=\"urn:p\" name=\"p: b\"><empty/></element>");
        assert_eq!(
            unexpected_char(&xml),
            (
                " ",
                r"Unexpected character ' ' at start of NCName".to_string()
            )
        );
    }

    #[test]
    fn qname_rejects_space_before_colon() {
        let xml = format!("<element {RNG} xmlns:p=\"urn:p\" name=\"p :b\"><empty/></element>");
        assert_eq!(
            unexpected_char(&xml),
            (" ", r"Unexpected character ' ' in NCName".to_string())
        );
    }

    #[test]
    fn qname_rejects_internal_space_in_attribute_name() {
        let xml = format!(
            "<element {RNG} xmlns:p=\"urn:p\" name=\"e\"><attribute name=\"p: b\"/></element>"
        );
        assert_eq!(unexpected_char(&xml).0, " ");
    }

    #[test]
    fn qname_rejects_internal_space_in_name_element() {
        let xml = format!("<element {RNG} xmlns:p=\"urn:p\"><name>p\t:b</name><empty/></element>");
        assert_eq!(unexpected_char(&xml).0, "\t");
        let xml = format!("<element {RNG} xmlns:p=\"urn:p\"><name>p:\nb</name><empty/></element>");
        assert_eq!(unexpected_char(&xml).0, "\n");
    }

    #[test]
    fn qname_allows_whitespace_around_whole_name() {
        let name = name_element(&format!(
            "<element {RNG} xmlns:p=\"urn:p\"><name> p:b\n</name><text/></element>"
        ));
        assert_matches!(
            name,
            Ok(Name::NamespacedName(NamespacedName { namespace_uri: ns, localname: NcName(_, local) }))
                if ns.as_string_value() == "urn:p" && local == "b"
        );
        let name = name_element(&format!(
            "<element {RNG} xmlns:p=\"urn:p\" name=\" p:b \"><empty/></element>"
        ));
        assert_matches!(
            name,
            Ok(Name::NamespacedName(NamespacedName { namespace_uri: ns, localname: NcName(_, local) }))
                if ns.as_string_value() == "urn:p" && local == "b"
        );
    }

    #[test]
    fn qname_rejects_invalid_prefix_as_ncname() {
        let xml = format!("<element {RNG} name=\"1x:b\"><empty/></element>");
        assert_eq!(
            unexpected_char(&xml),
            (
                "1",
                "Unexpected character '1' at start of NCName".to_string()
            )
        );
    }

    #[test]
    fn ncname_error_span_in_name_element() {
        let xml = format!("<element {RNG}><name>a\u{e00}</name><empty/></element>");
        assert_eq!(unexpected_char(&xml).0, "\u{e00}");
    }

    #[test]
    fn ncname_error_spans_whole_value_after_char_reference() {
        // the decoded value is shorter than the source text, so offsets within it would land
        // inside one of the source's 'é' characters; the message still says which character
        let xml = format!("<element {RNG} name=\"&#x101;ééééé@\"><empty/></element>");
        assert_eq!(
            unexpected_char(&xml),
            (
                "&#x101;ééééé@",
                "Unexpected character '@' in NCName".to_string()
            )
        );
        let xml =
            format!("<element {RNG} xmlns:p=\"urn:p\" name=\"&#x70;:ééééé@\"><empty/></element>");
        assert_eq!(unexpected_char(&xml).0, "&#x70;:ééééé@");
    }

    #[test]
    fn ncname_error_spans_whole_name_element_with_cdata() {
        let xml = format!("<element {RNG}><name><![CDATA[a\u{e00}]]></name><empty/></element>");
        assert_eq!(unexpected_char(&xml).0, "<![CDATA[a\u{e00}]]>");
    }

    #[test]
    fn identifier_error_spans_whole_multibyte_char() {
        let xml = format!("<grammar {RNG}><start><ref name=\"\u{e35}\"/></start></grammar>");
        assert_eq!(
            unexpected_char(&xml),
            (
                "\u{e35}",
                r"Unexpected character '\u{e35}' at start of identifier".to_string()
            )
        );
        let xml = format!("<grammar {RNG}><start><ref name=\" a\u{e00}\"/></start></grammar>");
        assert_eq!(unexpected_char(&xml).0, "\u{e00}");
    }
}
