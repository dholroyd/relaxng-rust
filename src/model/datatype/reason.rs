//! Reasons that a value is not valid.

use super::xsd::LengthUnit;

/// Why a value is not valid for one of the datatypes or values that a schema allows in its place.
///
/// Text borrowed from the schema or the document may be any length, and may hold characters that
/// are unsafe to print.
#[derive(Clone, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum Reason<'a> {
    /// Not written in a form that the datatype allows, such as `x` for `integer`.
    Malformed { datatype: &'a str },
    /// Outside the range of the datatype itself, such as 300 for `byte`.
    OutOfTypeRange { datatype: &'a str },
    /// Does not match a `pattern` facet.
    Pattern { pattern: &'a str },
    /// Outside a bound given by a facet such as `minInclusive`.
    Range {
        required: Comparison,
        /// As written in the schema
        bound: &'a str,
        /// Whether the values are points in time, so are earlier or later, rather than less or
        /// greater.
        temporal: bool,
    },
    /// Not of the length required by a facet such as `minLength`.
    Length {
        unit: LengthUnit,
        required: LengthBound,
        actual: usize,
    },
    /// Has more digits than a `totalDigits` facet allows.
    TotalDigits { max: u16, actual: usize },
    /// Has more digits after the decimal point than allowed.
    FractionDigits { max: u16, actual: u64 },
    /// Has more significant digits than this implementation supports.
    DigitLimit { max: usize, actual: usize },
    /// A `QName` whose prefix the document does not declare.
    UndeclaredPrefix { prefix: &'a str },
    /// Not equal to a value given in the schema.
    NotEqual {
        /// As written in the schema, or for a `QName`, as `{uri}name`
        expected: String,
        /// For a `QName`, the name that the value resolves to, as `{uri}name`
        actual: Option<String>,
    },
    /// One of the values that the schema excludes with `-` or `<except>`, which is given if the
    /// schema names it.
    Excluded { value: Option<String> },
    /// An item in a list is not valid, for any of `reasons`.
    ListItem {
        item: &'a str,
        reasons: Vec<Reason<'a>>,
    },
    /// A list ends where the schema requires another item.
    ListTooShort { empty: bool },
    /// A list continues where the schema allows no more items. `last` is the last allowed item, if
    /// any are allowed.
    ListTooLong { last: Option<&'a str> },
    /// A list matches none of the lists the schema allows.
    List,
}

/// How a value must compare with a bound.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Comparison {
    Greater,
    GreaterOrEqual,
    Less,
    LessOrEqual,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum LengthBound {
    AtLeast(usize),
    AtMost(usize),
    Exactly(usize),
}
