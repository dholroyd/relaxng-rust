//! The events that the engine validates, whatever they were read from.

use super::name::Name;
use crate::source::Span;
use std::borrow::Cow;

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
pub(crate) struct StartElement<'a, A> {
    pub(crate) name: ExpandedName<'a>,
    pub(crate) name_span: Span,
    /// The span of the `>` or `/>` that closed the tag.
    pub(crate) close_span: Span,
    /// True for an empty-element tag (`<a/>`), which is the whole element: no `end_element`
    /// follows.
    pub(crate) empty: bool,
    /// An iterator over each [`Attribute`] in document order, excluding namespace declarations.
    /// No two may have the same expanded name.
    pub(crate) attributes: A,
}

pub(crate) struct Attribute<'a> {
    pub(crate) prefix: Option<Name<'a>>,
    pub(crate) name: ExpandedName<'a>,
    pub(crate) name_span: Span,
    pub(crate) value_span: Span,
    /// The value with entity and character references expanded.
    pub(crate) value: Cow<'a, str>,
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

/// The current point in the document: the innermost open element, and the namespace declarations
/// in scope there.
pub(crate) trait Scope {
    /// The name of the element that this is the scope of.
    fn element(&self) -> QualifiedName<'_>;

    /// The name of the parent of [`Self::element`], which must not be the root.
    fn parent_element(&self) -> QualifiedName<'_>;

    /// The namespace URI bound to `prefix`, including the predeclared `xml` prefix. The empty
    /// prefix is never bound; see [`Self::default_namespace`].
    fn lookup_prefix(&self, prefix: &str) -> Option<&str>;

    /// The default namespace URI, or `None` if there is none, including where it has been
    /// undeclared with `xmlns=""`.
    fn default_namespace(&self) -> Option<&str>;
}

/// Receives the events of a document.
///
/// Character data arrives in pieces through [`Handler::text`]. A run of adjacent pieces,
/// including any split up by comments or processing instructions, ends with a call to
/// [`Handler::end_text`] before the next element event, while the scope is still the one the text
/// appeared in.
pub(crate) trait Handler {
    type Error;

    /// `scope` is that of the new element.
    fn start_element<'a>(
        &mut self,
        scope: &dyn Scope,
        element: StartElement<'a, impl Iterator<Item = Attribute<'a>>>,
    ) -> Result<(), Self::Error>;

    /// The end tag of an element. `scope` is still that of the element, and `span` is that of the
    /// end tag's name. Not called for an empty-element tag, which [`Self::start_element`] receives
    /// whole.
    fn end_element(&mut self, scope: &dyn Scope, span: Span) -> Result<(), Self::Error>;

    /// A piece of character data, with references expanded.
    fn text(&mut self, text: &str, span: Span) -> Result<(), Self::Error>;

    fn end_text(&mut self, scope: &dyn Scope) -> Result<(), Self::Error>;
}
