//! Supplies a `roxmltree` tree to an [`EventValidator`].

use relaxng::source::Span;
use relaxng::validator::{
    Attribute, Error, EventValidator, NamespaceContext, QualifiedName, Rejection,
};
use roxmltree::{Document, Node};

/// Validates the whole of `doc`, passing any errors found to `sink`.
pub fn validate(
    validator: &mut EventValidator<'_>,
    doc: &Document<'_>,
    mut sink: impl FnMut(Error<'_>),
) -> Result<(), Rejection> {
    // An `Err` here only means that validation stopped early, which `finish` will also report
    let _ = validate_node(validator, doc.root_element(), &mut sink);
    validator.finish(sink)
}

fn validate_node(
    validator: &mut EventValidator<'_>,
    node: Node<'_, '_>,
    sink: &mut dyn FnMut(Error<'_>),
) -> Result<(), Rejection> {
    if node.is_text() {
        let text = node.text().unwrap_or_default();
        return validator.text(text, node.range().into(), sink);
    }
    if !node.is_element() {
        // Comments and processing instructions are not validated
        return Ok(());
    }

    // roxmltree says where an element is, but not where its tags end
    let start = Span::from(node.range().start..node.range().start);
    let end = Span::from(node.range().end..node.range().end);

    let tag = node.tag_name();
    let name = name(node, tag.namespace(), tag.name(), start);
    let attributes = node.attributes().map(|a| {
        let name = self::name(node, a.namespace(), a.name(), a.range_qname().into());
        Attribute::new(name, a.value(), a.range_value().into())
    });
    validator.start_element(&Scope(node), name, attributes, start, &mut *sink)?;
    for child in node.children() {
        validate_node(validator, child, sink)?;
    }
    validator.end_element(&Scope(node), end, sink)
}

fn name<'a>(
    node: Node<'a, '_>,
    namespace: Option<&'a str>,
    local_name: &'a str,
    span: Span,
) -> QualifiedName<'a> {
    // roxmltree doesn't keep the prefix, but this will find one that means the same
    let prefix = namespace.and_then(|uri| node.lookup_prefix(uri));
    QualifiedName::new(namespace, local_name, span).with_prefix(prefix)
}

/// Resolves prefixes that are used in the values of attributes and text.
struct Scope<'a, 'input>(Node<'a, 'input>);

impl NamespaceContext for Scope<'_, '_> {
    fn lookup_prefix(&self, prefix: &str) -> Option<&str> {
        self.0.lookup_namespace_uri(Some(prefix))
    }

    fn default_namespace(&self) -> Option<&str> {
        self.0.default_namespace()
    }
}
