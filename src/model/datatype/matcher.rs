use super::{Datatype, Datatypes, xsd};
use crate::source::SourceSpan;
use regex_automata::meta::Regex;

/// A datatype along with its compiled `pattern` facet, ready for checking values.
pub(crate) struct DatatypeMatcher {
    datatype: Datatypes,
    pattern: Option<Regex>,
}

impl DatatypeMatcher {
    /// Fails if the regex engine can't compile the `pattern` facet, with the facet's location.
    pub(crate) fn new(datatype: Datatypes) -> Result<Self, (SourceSpan, regex::Error)> {
        let pattern = match &datatype {
            Datatypes::Relax(_) => None,
            Datatypes::Xsd(xsd) => xsd
                .pattern()
                .map(|p| p.compile().map_err(|e| (p.span(), e)))
                .transpose()?,
        };
        Ok(DatatypeMatcher { datatype, pattern })
    }

    #[cfg(feature = "validator")]
    pub(crate) fn datatype(&self) -> &Datatypes {
        &self.datatype
    }

    /// `lookup_ns` resolves the prefix of a QName against the namespace bindings in scope in the
    /// instance document.
    pub(crate) fn is_valid_with_ns(
        &self,
        value: &str,
        lookup_ns: impl Fn(&str) -> Option<String>,
    ) -> bool {
        match &self.datatype {
            Datatypes::Relax(relax) => relax.is_valid(value),
            Datatypes::Xsd(xsd) => {
                xsd.parse_value_matching(value, self.pattern.as_ref())
                    .is_ok()
                    && xsd::undeclared_prefix(xsd, value, lookup_ns).is_none()
            }
        }
    }

    /// Why `value` is not valid, or `None` if it is valid. Only for diagnostics:
    /// [`Self::is_valid_with_ns`] is cheaper.
    #[cfg(feature = "validator")]
    pub(crate) fn explain_invalid<'a>(
        &'a self,
        value: &'a str,
        lookup_ns: impl Fn(&str) -> Option<String>,
    ) -> Option<super::reason::Reason<'a>> {
        match &self.datatype {
            // Any text is valid
            Datatypes::Relax(_) => None,
            Datatypes::Xsd(xsd) => xsd.explain_invalid(value, self.pattern.as_ref(), lookup_ns),
        }
    }
}
