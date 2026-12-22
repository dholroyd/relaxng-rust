//! Describing why a value is not valid for an XSD datatype.

use super::{LengthFacet, PatternFacet};
#[cfg(feature = "validator")]
use super::{XsdDatatypes, parse_qname};
#[cfg(feature = "validator")]
use crate::model::datatype::reason::{Comparison, LengthBound, Reason};

/// What the length of a value counts.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum LengthUnit {
    Characters,
    /// Items of a list type, such as `NMTOKENS`
    Items,
    /// Bytes that the value encodes, such as for `hexBinary`
    Bytes,
}

/// The first check that a value failed, of those [`XsdDatatypes::parse_value`](super::XsdDatatypes::parse_value) makes, with the
/// facet it failed, borrowed from the datatype.
///
/// Values are rejected routinely while validating a valid document, by every alternative of a
/// choice but the one that matches, so this type needs to be cheap.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Violation<'s> {
    Lexical,
    /// Outside the range of the datatype itself, such as 300 for byte
    TypeRange,
    Pattern(&'s PatternFacet),
    Length {
        facet: LengthFacet,
        unit: LengthUnit,
        actual: usize,
    },
    /// Outside the lower bound if `min`, otherwise the upper bound, `bound`, as written in the
    /// schema
    Range {
        min: bool,
        bound: &'s str,
        inclusive: bool,
    },
    TotalDigits {
        max: u16,
        actual: usize,
    },
    FractionDigits {
        max: u16,
        actual: u64,
    },
    DigitLimit {
        actual: usize,
    },
}

#[cfg(feature = "validator")]
impl XsdDatatypes {
    /// Why `text` is not a valid value of this datatype, or `None` if it is valid. `lookup_ns`
    /// resolves the prefix of a `QName`, as for [`Self::is_valid_with_ns`].
    pub(crate) fn explain_invalid<'a>(
        &'a self,
        text: &'a str,
        lookup_ns: impl Fn(&str) -> Option<String>,
    ) -> Option<Reason<'a>> {
        match self.parse_value(text) {
            Err(v) => Some(self.reason(v)),
            // As in `is_valid_with_ns`
            Ok(_) => match (self, parse_qname(text)) {
                (XsdDatatypes::QName(_), Some((Some(prefix), _)))
                    if lookup_ns(prefix).is_none() =>
                {
                    Some(Reason::UndeclaredPrefix { prefix })
                }
                _ => None,
            },
        }
    }

    fn reason<'a>(&'a self, v: Violation<'a>) -> Reason<'a> {
        match v {
            Violation::Lexical => Reason::Malformed {
                datatype: self.name(),
            },
            Violation::TypeRange => Reason::OutOfTypeRange {
                datatype: self.name(),
            },
            Violation::Pattern(p) => Reason::Pattern { pattern: &p.0 },
            Violation::Length {
                facet,
                unit,
                actual,
            } => Reason::Length {
                unit,
                required: length_bound(facet, actual),
                actual,
            },
            Violation::Range {
                min,
                bound,
                inclusive,
            } => Reason::Range {
                required: match (min, inclusive) {
                    (true, true) => Comparison::GreaterOrEqual,
                    (true, false) => Comparison::Greater,
                    (false, true) => Comparison::LessOrEqual,
                    (false, false) => Comparison::Less,
                },
                bound,
                temporal: self.is_temporal(),
            },
            Violation::TotalDigits { max, actual } => Reason::TotalDigits { max, actual },
            Violation::FractionDigits { max, actual } => Reason::FractionDigits { max, actual },
            Violation::DigitLimit { actual } => Reason::DigitLimit {
                max: super::MAX_DIGITS,
                actual,
            },
        }
    }

    /// Whether values are points in time, so are earlier or later, rather than less or greater
    fn is_temporal(&self) -> bool {
        matches!(
            self,
            XsdDatatypes::Datetime(..)
                | XsdDatatypes::Date(..)
                | XsdDatatypes::Time(..)
                | XsdDatatypes::GYearMonth(..)
                | XsdDatatypes::GYear(..)
                | XsdDatatypes::GMonthDay(..)
                | XsdDatatypes::GDay(..)
                | XsdDatatypes::GMonth(..)
        )
    }
}

/// The bound of `len` that a value of length `actual` violates.  Of minLength and maxLength
/// together, only the one violated is given, as for minInclusive and maxInclusive.
#[cfg(feature = "validator")]
fn length_bound(len: LengthFacet, actual: usize) -> LengthBound {
    match len {
        LengthFacet::Unbounded => unreachable!("an unbounded length is never violated"),
        LengthFacet::MinLength(min) => LengthBound::AtLeast(min),
        LengthFacet::MaxLength(max) => LengthBound::AtMost(max),
        LengthFacet::MinMaxLength(min, _) if actual < min => LengthBound::AtLeast(min),
        LengthFacet::MinMaxLength(_, max) => LengthBound::AtMost(max),
        LengthFacet::Length(len) => LengthBound::Exactly(len),
    }
}
