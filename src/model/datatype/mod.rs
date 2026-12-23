use crate::model::compiler::Context;
use crate::source::SourceSpan;
use crate::syntax::types;
use crate::syntax::types::{DatatypeName, NamespacedName};

#[cfg(feature = "validator")]
pub(crate) mod reason;
pub mod relax;
pub mod xsd;
mod xsd_regex;

pub trait Namespaces {
    fn resolve(&self, prefix: &str) -> Option<&str>;
}

pub trait Datatype {
    fn is_valid(&self, value: &str) -> bool;
    // TODO: support producing values in the value-space of the type (e.g. produce the parsed
    //       integer for integer datatypes)
}

pub(crate) trait DatatypeCompiler {
    type DT: Datatype;
    type DTValue: Datatype;
    type Error;

    // TODO: accept type that provides a Span for value, rather than just &str
    fn datatype_value(
        &self,
        ctx: &Context,
        name: &types::DatatypeName,
        value: &str,
        ns: Option<&str>,
        ns_bindings: &[(String, String)],
    ) -> Result<Self::DTValue, Self::Error>;
    fn datatype_name(
        &self,
        ctx: &Context,
        name: &types::DatatypeName,
        params: &[types::Param],
    ) -> Result<Self::DT, Self::Error>;
}

#[derive(PartialEq, Eq, Hash, Clone, Debug)]
pub enum DatatypeValues {
    Relax(relax::BuiltinDatatypeValue),
    Xsd(xsd::XsdDatatypeValues),
}
impl DatatypeValues {
    pub fn is_valid_with_ns(
        &self,
        value: &str,
        default_ns: &str,
        lookup_ns: impl Fn(&str) -> Option<String>,
    ) -> bool {
        match self {
            DatatypeValues::Relax(relax) => relax.is_valid(value),
            DatatypeValues::Xsd(xsd) => xsd.is_valid_with_ns(value, default_ns, lookup_ns),
        }
    }

    /// For a `QName` value, what `text` in the instance document resolves to, in the same form
    /// as [`Self::describe`], since text that reads the same as the schema's value may resolve
    /// to a different name. `None` for other datatypes, or if `text` doesn't resolve.
    #[cfg(feature = "validator")]
    pub(crate) fn describe_actual(
        &self,
        text: &str,
        default_ns: &str,
        lookup_ns: impl Fn(&str) -> Option<String>,
    ) -> Option<String> {
        match self {
            DatatypeValues::Xsd(xsd::XsdDatatypeValues::QName(_)) => {
                let q = xsd::QNameVal::resolve(text, default_ns, lookup_ns)?;
                Some(DatatypeValues::Xsd(xsd::XsdDatatypeValues::QName(q)).describe())
            }
            _ => None,
        }
    }

    /// The value, for diagnostics: as written in the schema, or for a `QName` as `{uri}name`
    #[cfg(feature = "validator")]
    pub(crate) fn describe(&self) -> String {
        match self {
            DatatypeValues::Relax(relax::BuiltinDatatypeValue::StringValue(v))
            | DatatypeValues::Relax(relax::BuiltinDatatypeValue::TokenValue(v)) => v.clone(),
            DatatypeValues::Xsd(xsd::XsdDatatypeValues::Typed(t)) => t.lexical.clone(),
            DatatypeValues::Xsd(xsd::XsdDatatypeValues::QName(q)) if q.namespace_uri.is_empty() => {
                q.localname.clone()
            }
            DatatypeValues::Xsd(xsd::XsdDatatypeValues::QName(q)) => {
                format!("{{{}}}{}", q.namespace_uri, q.localname)
            }
        }
    }
}
impl Datatype for DatatypeValues {
    fn is_valid(&self, value: &str) -> bool {
        match self {
            DatatypeValues::Relax(relax) => relax.is_valid(value),
            DatatypeValues::Xsd(xsd) => xsd.is_valid(value),
        }
    }
}
#[derive(PartialEq, Eq, Hash, Clone, Debug)]
pub enum Datatypes {
    Relax(relax::BuiltinDatatype),
    Xsd(xsd::XsdDatatypes),
}
impl Datatypes {
    pub fn is_valid_with_ns(
        &self,
        value: &str,
        lookup_ns: impl Fn(&str) -> Option<String>,
    ) -> bool {
        match self {
            Datatypes::Relax(relax) => relax.is_valid(value),
            Datatypes::Xsd(xsd) => xsd.is_valid_with_ns(value, lookup_ns),
        }
    }

    /// Why `value` is not valid, or `None` if it is valid. Only for diagnostics:
    /// [`Self::is_valid_with_ns`] is cheaper.
    #[cfg(feature = "validator")]
    pub(crate) fn explain_invalid<'a>(
        &'a self,
        value: &'a str,
        lookup_ns: impl Fn(&str) -> Option<String>,
    ) -> Option<reason::Reason<'a>> {
        match self {
            // Any text is valid
            Datatypes::Relax(_) => None,
            Datatypes::Xsd(xsd) => xsd.explain_invalid(value, lookup_ns),
        }
    }
}
impl Datatype for Datatypes {
    fn is_valid(&self, value: &str) -> bool {
        match self {
            Datatypes::Relax(relax) => relax.is_valid(value),
            Datatypes::Xsd(xsd) => xsd.is_valid(value),
        }
    }
}
#[derive(Debug)]
pub enum Errors {
    UnsupportedDatatypeLibrary { span: SourceSpan, namespace: String },
    Relax(relax::Error),
    Xsd(xsd::XsdDatatypeError),
}

impl Errors {
    pub(crate) fn span(&self) -> SourceSpan {
        match self {
            Errors::UnsupportedDatatypeLibrary { span, .. }
            | Errors::Relax(
                relax::Error::ParamNotAllowed { span, .. }
                | relax::Error::DatataypeNameUnknown { span, .. },
            )
            | Errors::Xsd(
                xsd::XsdDatatypeError::UnsupportedDatatype { span, .. }
                | xsd::XsdDatatypeError::InvalidValueOfType { span, .. }
                | xsd::XsdDatatypeError::Facet {
                    facet:
                        xsd::FacetError::ConflictingFacet { span, .. }
                        | xsd::FacetError::InvalidInt(span, _)
                        | xsd::FacetError::InvalidFloat(span, _)
                        | xsd::FacetError::InvalidPattern(span, _)
                        | xsd::FacetError::InvalidFacet(span, _)
                        | xsd::FacetError::InvalidValue(span, _),
                    ..
                },
            ) => *span,
        }
    }
}

impl std::fmt::Display for Errors {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Errors::UnsupportedDatatypeLibrary { namespace, .. } => {
                write!(f, "Unsupported datatype library namespace {namespace:?}")
            }
            Errors::Relax(err) => err.fmt(f),
            Errors::Xsd(err) => err.fmt(f),
        }
    }
}

#[derive(Default)]
pub(crate) struct Compiler {
    relax: relax::Compiler,
    xsd: xsd::Compiler,
}

impl DatatypeCompiler for Compiler {
    type DT = Datatypes;
    type DTValue = DatatypeValues;
    type Error = Errors;

    fn datatype_value(
        &self,
        ctx: &Context,
        datatype_name: &types::DatatypeName,
        value: &str,
        ns: Option<&str>,
        ns_bindings: &[(String, String)],
    ) -> Result<Self::DTValue, Self::Error> {
        match datatype_name {
            types::DatatypeName::String | types::DatatypeName::Token => self
                .relax
                .datatype_value(ctx, datatype_name, value, ns, ns_bindings)
                .map(DatatypeValues::Relax)
                .map_err(Errors::Relax),
            types::DatatypeName::CName(types::QName(namespace_uri, _)) => self.dt_value(
                ctx,
                datatype_name,
                value,
                (&namespace_uri.0, &namespace_uri.1),
                ns,
                ns_bindings,
            ),
            DatatypeName::NamespacedName(NamespacedName { namespace_uri, .. }) => {
                let ns_str = &namespace_uri.as_string_value()[..];
                self.dt_value(
                    ctx,
                    datatype_name,
                    value,
                    (&namespace_uri.0, ns_str),
                    ns,
                    ns_bindings,
                )
            }
        }
    }

    fn datatype_name(
        &self,
        ctx: &Context,
        datatype_name: &types::DatatypeName,
        params: &[types::Param],
    ) -> Result<Self::DT, Self::Error> {
        match datatype_name {
            types::DatatypeName::String | types::DatatypeName::Token => self
                .relax
                .datatype_name(ctx, datatype_name, params)
                .map(Datatypes::Relax)
                .map_err(Errors::Relax),
            DatatypeName::CName(types::QName(types::NcName(span, namespace_uri), _)) => {
                self.dt_name(ctx, datatype_name, params, span, namespace_uri)
            }
            DatatypeName::NamespacedName(NamespacedName { namespace_uri, .. }) => {
                let ns = &namespace_uri.as_string_value()[..];
                self.dt_name(ctx, datatype_name, params, &namespace_uri.0, ns)
            }
        }
    }
}

impl Compiler {
    fn dt_name(
        &self,
        ctx: &Context,
        datatype_name: &DatatypeName,
        params: &[types::Param],
        ns_span: &types::Span,
        ns: &str,
    ) -> Result<Datatypes, Errors> {
        match ns {
            "" => self
                .relax
                .datatype_name(ctx, datatype_name, params)
                .map(Datatypes::Relax)
                .map_err(Errors::Relax),
            xsd::NAMESPACE_URI => self
                .xsd
                .datatype_name(ctx, datatype_name, params)
                .map(Datatypes::Xsd)
                .map_err(Errors::Xsd),
            _ => Err(Errors::UnsupportedDatatypeLibrary {
                span: ctx.convert_span(ns_span),
                namespace: ns.to_string(),
            }),
        }
    }

    fn dt_value(
        &self,
        ctx: &Context,
        datatype_name: &DatatypeName,
        value: &str,
        ns: (&types::Span, &str),
        value_ns: Option<&str>,
        ns_bindings: &[(String, String)],
    ) -> Result<DatatypeValues, Errors> {
        match ns.1 {
            "" => self
                .relax
                .datatype_value(ctx, datatype_name, value, value_ns, ns_bindings)
                .map(DatatypeValues::Relax)
                .map_err(Errors::Relax),
            xsd::NAMESPACE_URI => self
                .xsd
                .datatype_value(ctx, datatype_name, value, value_ns, ns_bindings)
                .map(DatatypeValues::Xsd)
                .map_err(Errors::Xsd),
            _ => Err(Errors::UnsupportedDatatypeLibrary {
                span: ctx.convert_span(ns.0),
                namespace: ns.1.to_string(),
            }),
        }
    }
}
