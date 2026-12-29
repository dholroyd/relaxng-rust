use crate::model::{Model, Pattern};
use arbitrary::Unstructured;
use rand::SeedableRng;
use rand::rngs::SmallRng;

use crate::exemplifier::analysis::Analysis;
use crate::exemplifier::datatypes::{gen_short_ascii, generate_datatype_value};
use crate::exemplifier::names::{NameContext, Vocabulary, pick_name};
use crate::xml_whitespace::is_all_xml_whitespace;

/// An XML attribute (namespace, local-name, value).
#[derive(Debug, Clone)]
pub struct XmlAttr {
    pub namespace_uri: String,
    pub local_name: String,
    pub value: String,
}

/// An XML content node (element or text).
#[derive(Debug, Clone)]
pub enum XmlContent {
    Element(XmlElement),
    Text(String),
}

/// An in-memory XML element.
#[derive(Debug, Clone)]
pub struct XmlElement {
    pub namespace_uri: String,
    pub local_name: String,
    pub attrs: Vec<XmlAttr>,
    pub children: Vec<XmlContent>,
}

/// The output of generating a pattern: pending attributes and child content.
#[derive(Debug, Default)]
pub struct Output {
    /// Attributes to be applied to the enclosing element.
    pub attrs: Vec<XmlAttr>,
    /// Child elements and text.
    pub children: Vec<XmlContent>,
}

impl Output {
    pub(crate) fn text(t: String) -> Self {
        Output {
            attrs: vec![],
            children: vec![XmlContent::Text(t)],
        }
    }

    pub(crate) fn element(elem: XmlElement) -> Self {
        Output {
            attrs: vec![],
            children: vec![XmlContent::Element(elem)],
        }
    }

    pub(crate) fn attr(a: XmlAttr) -> Self {
        Output {
            attrs: vec![a],
            children: vec![],
        }
    }

    pub(crate) fn merge(&mut self, other: Output) {
        self.attrs.extend(other.attrs);
        self.children.extend(other.children);
    }
}

/// Generate content matching `pattern`, consuming randomness from `u` and respecting fuel.
///
/// When `u` runs out of bytes, falls back to minimum-cost completions.
pub fn generate_pattern(
    model: &Model,
    pattern: &Pattern,
    u: &mut Unstructured,
    fuel: usize,
    analysis: &Analysis,
    vocab: &Vocabulary,
) -> Output {
    match pattern {
        Pattern::Empty(_) => Output::default(),

        Pattern::Text(_) => Output::text(gen_short_ascii(u)),

        Pattern::NotAllowed(_) => Output::default(),

        Pattern::DatatypeValue { datatype, .. } => Output::text(generate_datatype_value(datatype)),

        Pattern::DatatypeName {
            datatype,
            except,
            span,
        } => Output::text(analysis.data_value(
            model,
            datatype,
            except.as_deref(),
            *span,
            false,
            &mut value_rng(u),
        )),

        Pattern::Choice(branches, _) => {
            // Filter to branches feasible within the current fuel budget
            let feasible: Vec<&Pattern> = branches
                .iter()
                .filter(|b| analysis.min_fuel(b) <= fuel)
                .collect();

            let chosen = if feasible.is_empty() {
                branches.iter().min_by_key(|b| analysis.min_fuel(b))
            } else {
                u.choose(&feasible).ok().copied()
            };

            if let Some(branch) = chosen {
                generate_pattern(model, branch, u, fuel, analysis, vocab)
            } else {
                Output::default()
            }
        }

        Pattern::Group(patterns, _) => {
            let mut output = Output::default();
            let mut remaining_fuel = fuel;
            let count = patterns.len();
            for (i, p) in patterns.iter().enumerate() {
                // Reserve fuel for remaining mandatory patterns
                let reserved: usize = patterns[i + 1..]
                    .iter()
                    .map(|pp| analysis.min_fuel(pp))
                    .fold(0, |a, b| a.saturating_add(b));
                let this_fuel = remaining_fuel.saturating_sub(reserved);
                let sub = generate_pattern(model, p, u, this_fuel, analysis, vocab);
                // Deduct used fuel (approximate: use min_fuel as the "used" amount)
                let used = analysis.min_fuel(p).min(remaining_fuel);
                remaining_fuel = remaining_fuel.saturating_sub(used);
                output.merge(sub);
                let _ = count; // suppress unused warning
            }
            output
        }

        Pattern::Interleave(patterns, _) => {
            // Generate each sub-pattern, then shuffle the children
            let mut all_attrs = Vec::new();
            let mut all_children: Vec<Vec<XmlContent>> = Vec::new();

            for p in patterns {
                let sub = generate_pattern(model, p, u, fuel, analysis, vocab);
                all_attrs.extend(sub.attrs);
                all_children.push(sub.children);
            }

            // Shuffle the child groups using available randomness
            if all_children.len() > 1 {
                // Simple Fisher-Yates using the Unstructured bytes
                let mut indices: Vec<usize> = (0..all_children.len()).collect();
                for i in (1..indices.len()).rev() {
                    let j = u.int_in_range(0usize..=i).unwrap_or(0);
                    indices.swap(i, j);
                }
                let shuffled: Vec<Vec<XmlContent>> = indices
                    .into_iter()
                    .map(|idx| all_children[idx].clone())
                    .collect();
                all_children = shuffled;
            }

            Output {
                attrs: all_attrs,
                children: all_children.into_iter().flatten().collect(),
            }
        }

        Pattern::Optional(p, _) => {
            if fuel == 0 || analysis.min_fuel(p) > fuel {
                return Output::default();
            }
            let take = u.arbitrary::<bool>().unwrap_or(false);
            if take {
                generate_pattern(model, p, u, fuel, analysis, vocab)
            } else {
                Output::default()
            }
        }

        Pattern::ZeroOrMore(p, _) => {
            let min_f = analysis.min_fuel(p).max(1);
            let max_reps = (fuel / min_f).min(8);
            if max_reps == 0 {
                return Output::default();
            }
            let count = u.int_in_range(0usize..=max_reps).unwrap_or(0);
            let mut output = Output::default();
            for _ in 0..count {
                output.merge(generate_pattern(model, p, u, fuel, analysis, vocab));
            }
            output
        }

        Pattern::OneOrMore(p, _) => {
            let min_f = analysis.min_fuel(p).max(1);
            let max_reps = (fuel / min_f).max(1).min(8);
            let count = u.int_in_range(1usize..=max_reps).unwrap_or(1);
            let mut output = Output::default();
            for _ in 0..count {
                output.merge(generate_pattern(model, p, u, fuel, analysis, vocab));
            }
            output
        }

        Pattern::Element(nc, p, _, _) => {
            if fuel == 0 {
                return Output::default();
            }
            let (local_name, namespace_uri) = pick_name(nc, u, vocab, NameContext::Element)
                .unwrap_or_else(|_| ("elem".to_string(), String::new()));
            let mut content =
                generate_pattern(model, p, u, fuel.saturating_sub(1), analysis, vocab);
            // XML does not allow two attributes with the same expanded name on one element.
            // Deduplicate by (local_name, namespace_uri), keeping the first occurrence.
            let mut seen = std::collections::HashSet::new();
            content
                .attrs
                .retain(|a| seen.insert((a.local_name.clone(), a.namespace_uri.clone())));
            Output::element(XmlElement {
                namespace_uri,
                local_name,
                attrs: content.attrs,
                children: content.children,
            })
        }

        Pattern::Attribute(nc, p, _, _) => {
            let (local_name, namespace_uri) = pick_name(nc, u, vocab, NameContext::Attribute)
                .unwrap_or_else(|_| ("attr".to_string(), String::new()));
            let mut value = Vec::new();
            generate_text(model, p, u, fuel, analysis, false, &mut value);
            Output::attr(XmlAttr {
                namespace_uri,
                local_name,
                value: value.join(" "),
            })
        }

        Pattern::Mixed(p, _) => {
            // Generate p; text nodes are allowed to appear alongside elements
            let mut sub = generate_pattern(model, p, u, fuel, analysis, vocab);
            // Optionally prepend/append some text
            if u.arbitrary::<bool>().unwrap_or(false) {
                let t = gen_short_ascii(u);
                sub.children.insert(0, XmlContent::Text(t));
            }
            sub
        }

        Pattern::List(p, _) => {
            let mut items = Vec::new();
            generate_text(model, p, u, fuel, analysis, true, &mut items);
            Output::text(items.join(" "))
        }

        Pattern::Ref(_, _, pat_ref) => {
            if let Some(rule) = model.get(*pat_ref) {
                // fuel-1 guarantees termination for cyclic schemas
                generate_pattern(
                    model,
                    rule.pattern(),
                    u,
                    fuel.saturating_sub(1),
                    analysis,
                    vocab,
                )
            } else {
                Output::default()
            }
        }
    }
}

/// The bytes might run out, but retries need fresh randomness, so use them only as a seed.
fn value_rng(u: &mut Unstructured) -> SmallRng {
    SmallRng::seed_from_u64(u.arbitrary::<u32>().unwrap_or(0).into())
}

/// Generate the content of an attribute, or the items of a list.
fn generate_text(
    model: &Model,
    pattern: &Pattern,
    u: &mut Unstructured,
    fuel: usize,
    analysis: &Analysis,
    in_list: bool,
    out: &mut Vec<String>,
) {
    match pattern {
        Pattern::Text(_) => out.push(gen_short_ascii(u)),
        Pattern::DatatypeValue { datatype, .. } => out.push(generate_datatype_value(datatype)),
        Pattern::DatatypeName {
            datatype,
            except,
            span,
        } => out.push(analysis.data_value(
            model,
            datatype,
            except.as_deref(),
            *span,
            in_list,
            &mut value_rng(u),
        )),
        Pattern::Choice(branches, _) => {
            let feasible: Vec<&Pattern> = branches
                .iter()
                .filter(|b| analysis.min_fuel(b) <= fuel)
                .collect();
            let chosen = u
                .choose(&feasible)
                .ok()
                .copied()
                .or_else(|| branches.first());
            if let Some(branch) = chosen {
                generate_text(model, branch, u, fuel, analysis, in_list, out);
            }
        }
        Pattern::Optional(p, _) => {
            if analysis.min_fuel(p) <= fuel && u.arbitrary::<bool>().unwrap_or(false) {
                generate_text(model, p, u, fuel, analysis, in_list, out);
            }
        }
        Pattern::ZeroOrMore(p, _) | Pattern::OneOrMore(p, _) => {
            let min = usize::from(matches!(pattern, Pattern::OneOrMore(..)));
            let max = match analysis.min_fuel(p) {
                min_fuel if min_fuel <= fuel => fuel.clamp(min, 8),
                _ => min,
            };
            for _ in 0..u.int_in_range(min..=max).unwrap_or(min) {
                generate_text(model, p, u, fuel, analysis, in_list, out);
            }
        }
        Pattern::Group(pats, _) | Pattern::Interleave(pats, _) => {
            for p in pats {
                generate_text(model, p, u, fuel, analysis, in_list, out);
            }
        }
        Pattern::Mixed(p, _) => generate_text(model, p, u, fuel, analysis, in_list, out),
        Pattern::List(p, _) => {
            let mut items = Vec::new();
            generate_text(model, p, u, fuel, analysis, true, &mut items);
            out.push(items.join(" "));
        }
        Pattern::Ref(_, _, pat_ref) => {
            if let Some(rule) = model.get(*pat_ref) {
                let fuel = fuel.saturating_sub(1);
                generate_text(model, rule.pattern(), u, fuel, analysis, in_list, out);
            }
        }
        Pattern::Empty(_)
        | Pattern::NotAllowed(_)
        | Pattern::Element(..)
        | Pattern::Attribute(..) => {}
    }
}

/// Always bound to the prefix `xml`; no other prefix, nor the default namespace, may be bound to it.
pub(crate) const XML_NAMESPACE: &str = "http://www.w3.org/XML/1998/namespace";

/// Serialize the generated output to a well-formed XML document string.
///
/// When `pretty` is `true` the output is indented with two-space indentation.
/// Elements whose children are all text are kept on one line; elements with
/// element children are formatted in block style.
pub fn serialize_document(output: &Output, pretty: bool) -> String {
    let mut buf = String::from("<?xml version=\"1.0\" encoding=\"UTF-8\"?>");

    // The root element's namespace is the default namespace, so that its elements are written
    // unprefixed.  All other non-empty namespaces get short nsN prefixes, as does the root's if
    // attributes use it, since the default namespace doesn't apply to attributes.
    let root_ns = output
        .children
        .iter()
        .find_map(|c| match c {
            XmlContent::Element(e) => Some(e.namespace_uri.as_str()),
            _ => None,
        })
        .filter(|ns| *ns != XML_NAMESPACE)
        .unwrap_or("");
    let mut prefixed: Vec<&str> = Vec::new();
    for child in &output.children {
        collect_prefixed_namespaces(child, root_ns, &mut prefixed);
    }
    prefixed.sort();
    prefixed.dedup();
    prefixed.retain(|ns| *ns != XML_NAMESPACE);
    let namespaces = Namespaces {
        root: root_ns,
        prefixed,
    };

    if pretty {
        buf.push('\n');
    }
    for child in &output.children {
        match child {
            XmlContent::Text(t) => buf.push_str(&escape_text(t)),
            XmlContent::Element(elem) => {
                if pretty {
                    serialize_element_pretty(elem, &mut buf, &namespaces, None, 0);
                } else {
                    serialize_element(elem, &mut buf, &namespaces, None);
                }
            }
        }
    }
    buf
}

struct Namespaces<'a> {
    root: &'a str,
    /// Namespaces having a prefix, which is `ns` followed by the index
    prefixed: Vec<&'a str>,
}

impl Namespaces<'_> {
    fn prefixed_name(&self, local: &str, ns: &str) -> String {
        if ns == XML_NAMESPACE {
            return format!("xml:{local}");
        }
        match self.prefixed.binary_search(&ns) {
            Ok(i) => format!("ns{i}:{local}"),
            Err(_) => local.to_string(),
        }
    }
}

fn collect_prefixed_namespaces<'a>(content: &'a XmlContent, root_ns: &str, acc: &mut Vec<&'a str>) {
    if let XmlContent::Element(elem) = content {
        if !elem.namespace_uri.is_empty() && elem.namespace_uri != root_ns {
            acc.push(&elem.namespace_uri);
        }
        for attr in &elem.attrs {
            if !attr.namespace_uri.is_empty() {
                acc.push(&attr.namespace_uri);
            }
        }
        for child in &elem.children {
            collect_prefixed_namespaces(child, root_ns, acc);
        }
    }
}

/// Write a start tag, except for the closing `>` or `/>`.
///
/// `parent_default` is the default namespace in scope, or `None` for the root element.
///
/// Returns the element's qualified name, and the default namespace for its children.
fn serialize_start_tag<'a>(
    elem: &'a XmlElement,
    buf: &mut String,
    namespaces: &Namespaces,
    parent_default: Option<&'a str>,
) -> (String, &'a str) {
    let ns = elem.namespace_uri.as_str();
    let inherited = parent_default.unwrap_or("");
    let (qname, default_ns) = if ns.is_empty() || ns == namespaces.root {
        (elem.local_name.clone(), ns)
    } else {
        (namespaces.prefixed_name(&elem.local_name, ns), inherited)
    };
    buf.push('<');
    buf.push_str(&qname);

    if default_ns != inherited {
        buf.push_str(&format!(" xmlns=\"{}\"", escape_attr(default_ns)));
    }
    if parent_default.is_none() {
        for (i, uri) in namespaces.prefixed.iter().enumerate() {
            buf.push_str(&format!(" xmlns:ns{i}=\"{}\"", escape_attr(uri)));
        }
    }

    for attr in &elem.attrs {
        buf.push(' ');
        buf.push_str(&namespaces.prefixed_name(&attr.local_name, &attr.namespace_uri));
        buf.push_str("=\"");
        buf.push_str(&escape_attr(&attr.value));
        buf.push('"');
    }
    (qname, default_ns)
}

fn serialize_element(
    elem: &XmlElement,
    buf: &mut String,
    namespaces: &Namespaces,
    parent_default: Option<&str>,
) {
    let (qname, default_ns) = serialize_start_tag(elem, buf, namespaces, parent_default);

    if elem.children.is_empty() {
        buf.push_str("/>");
    } else {
        buf.push('>');
        for child in &elem.children {
            match child {
                XmlContent::Text(t) => buf.push_str(&escape_text(t)),
                XmlContent::Element(e) => serialize_element(e, buf, namespaces, Some(default_ns)),
            }
        }
        buf.push_str("</");
        buf.push_str(&qname);
        buf.push('>');
    }
}

fn serialize_element_pretty(
    elem: &XmlElement,
    buf: &mut String,
    namespaces: &Namespaces,
    parent_default: Option<&str>,
    depth: usize,
) {
    let indent = "  ".repeat(depth);
    buf.push_str(&indent);
    let (qname, default_ns) = serialize_start_tag(elem, buf, namespaces, parent_default);

    let has_element_children = elem
        .children
        .iter()
        .any(|c| matches!(c, XmlContent::Element(_)));

    if elem.children.is_empty() {
        buf.push_str("/>\n");
    } else if has_element_children {
        // Block mode: each child on its own indented line.
        // Text nodes that are pure whitespace are dropped; others get their own line.
        buf.push_str(">\n");
        let child_indent = "  ".repeat(depth + 1);
        for child in &elem.children {
            match child {
                XmlContent::Text(t) => {
                    let escaped = escape_text(t);
                    if !is_all_xml_whitespace(escaped.as_bytes()) {
                        buf.push_str(&child_indent);
                        buf.push_str(&escaped);
                        buf.push('\n');
                    }
                }
                XmlContent::Element(e) => {
                    serialize_element_pretty(e, buf, namespaces, Some(default_ns), depth + 1);
                }
            }
        }
        buf.push_str(&indent);
        buf.push_str("</");
        buf.push_str(&qname);
        buf.push_str(">\n");
    } else {
        // Inline mode: text-only content stays on one line.
        buf.push('>');
        for child in &elem.children {
            if let XmlContent::Text(t) = child {
                buf.push_str(&escape_text(t));
            }
        }
        buf.push_str("</");
        buf.push_str(&qname);
        buf.push_str(">\n");
    }
}

fn escape_text(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    for c in s.chars() {
        match c {
            '&' => out.push_str("&amp;"),
            '<' => out.push_str("&lt;"),
            '>' => out.push_str("&gt;"),
            _ => out.push(c),
        }
    }
    out
}

fn escape_attr(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    for c in s.chars() {
        match c {
            '&' => out.push_str("&amp;"),
            '<' => out.push_str("&lt;"),
            '"' => out.push_str("&quot;"),
            _ => out.push(c),
        }
    }
    out
}
