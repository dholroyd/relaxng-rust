use crate::model::compiler::Context;
use crate::source::SourceSpan;
use crate::syntax::types;
use crate::syntax::types::DatatypeName;
use crate::xml_whitespace::{
    collapse_xml_whitespace, is_xml_whitespace, split_xml_whitespace, trim_xml_whitespace,
};
use lazy_static::lazy_static;
use regex_automata::{
    meta::{self, Regex},
    nfa::thompson::WhichCaptures,
};
use regex_syntax::hir::Hir;
use std::borrow::Cow;
use std::fmt;
use std::str::FromStr;
use std::sync::Arc;

/// XSD 1.0 anyURI lexical check: the value must be a valid URI reference
/// once the characters that XLink 1.0 §5.4 says to escape (controls, space,
/// `<>"{}|\\^\``, DEL and non-ASCII) have been %-escaped. Other URI syntax,
/// such as `%`, `#` and `:`, still has to be valid.
fn is_valid_any_uri(value: &str) -> bool {
    use std::borrow::Cow;
    use std::fmt::Write;
    fn must_escape(c: char) -> bool {
        matches!(
            c,
            '\0'..=' ' | '<' | '>' | '"' | '{' | '}' | '|' | '\\' | '^' | '`'
        ) || c >= '\u{7f}'
    }
    let escaped = if value.chars().any(must_escape) {
        let mut out = String::with_capacity(value.len() * 3);
        for c in value.chars() {
            if must_escape(c) {
                let mut buf = [0u8; 4];
                for b in c.encode_utf8(&mut buf).bytes() {
                    let _ = write!(out, "%{b:02X}");
                }
            } else {
                out.push(c);
            }
        }
        Cow::Owned(out)
    } else {
        Cow::Borrowed(value)
    };
    uri::Rfc2396UriRef::parse(&escaped).is_some()
}

mod uri;
mod violation;
pub use violation::LengthUnit;
pub(crate) use violation::Violation;

pub(crate) const NAMESPACE_URI: &str = "http://www.w3.org/2001/XMLSchema-datatypes";

/// Defines a wrapper for a `float` or `double` value as the min/max facets see it. `-0` is the
/// same value as `0`, and `NaN` equals itself but is incomparable with every other value, so
/// an inclusive `NaN` bound allows only `NaN` and an exclusive one allows nothing (XSD 1.0
/// §3.2.4). Equality is reflexive, so the wrapper can implement `Eq` and `Hash`.
macro_rules! xsd_float {
    ($name:ident, $f:ty) => {
        #[derive(Clone, Copy, Debug)]
        pub struct $name($f);
        impl $name {
            fn new(v: $f) -> Self {
                $name(if v == 0.0 {
                    0.0
                } else if v.is_nan() {
                    <$f>::NAN
                } else {
                    v
                })
            }
        }
        impl PartialEq for $name {
            fn eq(&self, other: &Self) -> bool {
                self.0.to_bits() == other.0.to_bits()
            }
        }
        impl Eq for $name {}
        impl std::hash::Hash for $name {
            fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
                self.0.to_bits().hash(state);
            }
        }
        impl PartialOrd for $name {
            fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
                if self.0.is_nan() && other.0.is_nan() {
                    Some(std::cmp::Ordering::Equal)
                } else {
                    self.0.partial_cmp(&other.0)
                }
            }
        }
    };
}
xsd_float!(XsdFloat, f32);
xsd_float!(XsdDouble, f64);

/// The bound of a `float` or `double` min/max facet
trait FloatBound: Sized {
    fn from_f32(_v: f32) -> Option<Self> {
        None
    }
    fn from_f64(_v: f64) -> Option<Self> {
        None
    }
}
impl FloatBound for XsdFloat {
    fn from_f32(v: f32) -> Option<Self> {
        Some(XsdFloat::new(v))
    }
}
impl FloatBound for XsdDouble {
    fn from_f64(v: f64) -> Option<Self> {
        Some(XsdDouble::new(v))
    }
}

#[derive(PartialEq, Eq, Hash, Clone, Debug)]
pub enum XsdDatatypeValues {
    // TODO: refactor to remove this type?
    /// QName values are compared after resolving their prefix, which needs the namespace
    /// bindings of both the schema and the instance document.
    QName(QNameVal),
    /// A value of any other datatype, compared in the datatype's value space
    Typed(Box<TypedValue>),
}

#[derive(PartialEq, Eq, Hash, Clone, Debug)]
pub struct TypedValue {
    pub datatype: XsdDatatypes,
    /// The value as written in the schema
    pub lexical: String,
    value: XsdValue<'static>,
}
impl TypedValue {
    fn is_valid(&self, text: &str) -> bool {
        self.datatype
            .parse_value(text)
            .is_ok_and(|v| v == self.value)
    }
}

impl XsdDatatypeValues {
    /// Validate a value with namespace context for QName resolution.
    /// `default_ns` is the default namespace for unprefixed names in the document.
    /// `lookup_ns` resolves prefixes to namespace URIs in the document context.
    pub fn is_valid_with_ns(
        &self,
        value: &str,
        default_ns: &str,
        lookup_ns: impl Fn(&str) -> Option<String>,
    ) -> bool {
        match self {
            XsdDatatypeValues::QName(v) => QNameVal::resolve(value, default_ns, lookup_ns)
                .is_some_and(|resolved| &resolved == v),
            XsdDatatypeValues::Typed(t) => t.is_valid(value),
        }
    }
}

impl super::Datatype for XsdDatatypeValues {
    fn is_valid(&self, value: &str) -> bool {
        match self {
            XsdDatatypeValues::QName(_) => {
                // QName comparison requires namespace context; fall back to false
                // when called without context. Use is_valid_with_ns instead.
                false
            }
            XsdDatatypeValues::Typed(t) => t.is_valid(value),
        }
    }
}

/// A value in the value space of an XSD datatype: two lexical forms of a datatype represent the
/// same value exactly when their `XsdValue`s are equal.
///
/// Equality follows Jing:
///
///  - numbers compare numerically, with float/double `-0` equal to `0` and `NaN` equal to itself
///  - durations compare field by field, so `P1D` is not equal to `PT24H`
///  - date/time values compare as points on the timeline, normalized to UTC when they have a
///    timezone; a value with a timezone never equals one without. `time` values do not wrap
///    around midnight, so `00:00:00Z` is not equal to `23:00:00-01:00`
///  - `language` and `anyURI` compare as strings, case-sensitively
///
/// The order used by the min/max facets is consistent with this equality; see the `PartialOrd`
/// impls of [`Duration`] and [`Instant`].
///
/// Values borrow from the text they were parsed from where they can, so that checking a value is
/// valid doesn't allocate.
#[derive(PartialEq, Eq, Hash, Clone, Debug)]
pub(crate) enum XsdValue<'a> {
    /// Types whose value space is a string, after whitespace normalization. For `QName` this is
    /// the lexical form, since its value depends on namespace bindings; see [`QNameVal`].
    String(Cow<'a, str>),
    /// `NMTOKENS`, `IDREFS` and `ENTITIES`
    List(Vec<Cow<'a, str>>),
    /// `integer` and all types derived from it
    Integer(XsdInteger),
    /// Normalized, so that `1.0` and `1` are the same value
    Decimal(bigdecimal::BigDecimal),
    /// The bits of the value, with `-0` stored as `0` and every `NaN` as the same `NaN`
    Float(u32),
    Double(u64),
    Boolean(bool),
    /// `hexBinary` and `base64Binary`
    Binary(Vec<u8>),
    Duration(Box<Duration>),
    /// date and time types
    Instant(Instant<'a>),
}

impl XsdValue<'_> {
    fn into_owned(self) -> XsdValue<'static> {
        fn owned(s: Cow<'_, str>) -> Cow<'static, str> {
            Cow::Owned(s.into_owned())
        }
        match self {
            XsdValue::String(s) => XsdValue::String(owned(s)),
            XsdValue::List(l) => XsdValue::List(l.into_iter().map(owned).collect()),
            XsdValue::Integer(v) => XsdValue::Integer(v),
            XsdValue::Decimal(v) => XsdValue::Decimal(v),
            XsdValue::Float(v) => XsdValue::Float(v),
            XsdValue::Double(v) => XsdValue::Double(v),
            XsdValue::Boolean(v) => XsdValue::Boolean(v),
            XsdValue::Binary(v) => XsdValue::Binary(v),
            XsdValue::Duration(v) => XsdValue::Duration(v),
            XsdValue::Instant(i) => XsdValue::Instant(i.into_owned()),
        }
    }
}

/// An integer of any size, held without allocating when it fits in an `i64`
#[derive(PartialEq, Eq, Hash, Clone, Debug)]
pub(crate) enum XsdInteger {
    Small(i64),
    /// Only used for values that don't fit in an `i64`, so that each value has one representation
    Big(num_bigint::BigInt),
}
impl XsdInteger {
    /// The `xsd:integer` lexical space: an optional sign, then one or more ASCII digits
    fn parse(s: &str) -> Result<Self, Violation<'static>> {
        let digits = s.strip_prefix(['+', '-']).unwrap_or(s);
        if digits.is_empty() || !digits.bytes().all(|b| b.is_ascii_digit()) {
            return Err(Violation::Lexical);
        }
        check_digit_limit(digits.trim_start_matches('0').len())?;
        // `i64::from_str` fails only on overflow here, since the syntax has been checked
        Ok(match i64::from_str(s) {
            Ok(v) => XsdInteger::Small(v),
            Err(_) => XsdInteger::Big(
                num_bigint::BigInt::from_str(s.strip_prefix('+').unwrap_or(s))
                    .map_err(|_| Violation::Lexical)?,
            ),
        })
    }

    fn from_bigint(v: num_bigint::BigInt) -> Self {
        match i64::try_from(&v) {
            Ok(small) => XsdInteger::Small(small),
            Err(_) => XsdInteger::Big(v),
        }
    }

    fn to_bigint(&self) -> num_bigint::BigInt {
        match self {
            XsdInteger::Small(v) => (*v).into(),
            XsdInteger::Big(v) => v.clone(),
        }
    }

    fn sign(&self) -> std::cmp::Ordering {
        match self {
            XsdInteger::Small(v) => v.cmp(&0),
            XsdInteger::Big(v) => match v.sign() {
                num_bigint::Sign::Minus => std::cmp::Ordering::Less,
                num_bigint::Sign::NoSign => std::cmp::Ordering::Equal,
                num_bigint::Sign::Plus => std::cmp::Ordering::Greater,
            },
        }
    }

    /// Convert to a fixed-size integer type, or `None` if the value is out of its range
    fn to_prim<T>(&self) -> Option<T>
    where
        T: TryFrom<i64> + for<'b> TryFrom<&'b num_bigint::BigInt>,
    {
        match self {
            XsdInteger::Small(v) => T::try_from(*v).ok(),
            XsdInteger::Big(v) => T::try_from(v).ok(),
        }
    }

    /// The year after (or before) this one. There is no year zero in XSD 1.0.
    fn step_year(&self, forward: bool) -> Self {
        let delta = if forward { 1 } else { -1 };
        if let XsdInteger::Small(v) = self
            && let Some(next) = v.checked_add(delta)
        {
            return XsdInteger::Small(if next == 0 { delta } else { next });
        }
        XsdInteger::from_bigint(self.to_bigint() + delta)
    }
}

impl Ord for XsdInteger {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        match (self, other) {
            (XsdInteger::Small(a), XsdInteger::Small(b)) => a.cmp(b),
            _ => self.to_bigint().cmp(&other.to_bigint()),
        }
    }
}
impl PartialOrd for XsdInteger {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

#[derive(PartialEq, Eq, Hash, Clone, Debug)]
pub struct Duration {
    negative: bool,
    years: XsdInteger,
    months: XsdInteger,
    days: XsdInteger,
    hours: XsdInteger,
    minutes: XsdInteger,
    /// Normalized, so that `1.0` and `1` are the same value
    seconds: bigdecimal::BigDecimal,
}

/// A point on the timeline. Fields missing from the lexical form take the values of
/// `2000-01-01T00:00:00`, so that `--02-29` is a valid `gMonthDay`. When there is a timezone the
/// point is normalized to UTC.
#[derive(PartialEq, Eq, Hash, Clone, Debug)]
pub struct Instant<'a> {
    has_timezone: bool,
    year: XsdInteger,
    /// Whole seconds since the start of `year`
    second: i64,
    /// Digits of the fractional second, without trailing zeros
    fraction: Cow<'a, str>,
}

impl Duration {
    /// The year and month fields, as a signed number of months
    fn total_months(&self) -> num_bigint::BigInt {
        let months: num_bigint::BigInt = self.years.to_bigint() * 12 + self.months.to_bigint();
        if self.negative { -months } else { months }
    }

    /// The day, hour, minute and second fields, as a signed number of seconds
    fn total_seconds(&self) -> bigdecimal::BigDecimal {
        let whole = ((self.days.to_bigint() * 24 + self.hours.to_bigint()) * 60
            + self.minutes.to_bigint())
            * 60;
        let seconds = bigdecimal::BigDecimal::from(whole) + &self.seconds;
        if self.negative { -seconds } else { seconds }
    }
}

/// The partial order of XSD 1.0 Part 2 §3.2.6.2: one duration is less than another if it is less
/// when both are added to each of four dateTimes, which between them start months of every
/// length. Durations that fall in different orders, or end at the same time from all four (such
/// as `P1Y` and `P12M`, which are not equal) are not ordered. This matches Jing.
impl PartialOrd for Duration {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        use std::cmp::Ordering::Equal;
        const STARTS: [(i64, i64); 4] = [(1696, 9), (1697, 2), (1903, 3), (1903, 7)];

        if self == other {
            return Some(Equal);
        }
        let (months_a, months_b) = (self.total_months(), other.total_months());
        let (seconds_a, seconds_b) = (self.total_seconds(), other.total_seconds());
        // Shortcuts for when one part is the same, so the other decides it
        if months_a == months_b {
            return Some(seconds_a.cmp(&seconds_b)).filter(|o| *o != Equal);
        }
        if seconds_a == seconds_b {
            return Some(months_a.cmp(&months_b));
        }
        let end = |year, month, months, seconds| {
            bigdecimal::BigDecimal::from(days_spanned(year, month, months) * SECONDS_PER_DAY)
                + seconds
        };
        let mut order = None;
        for (year, month) in STARTS {
            let o = end(year, month, &months_a, &seconds_a)
                .cmp(&end(year, month, &months_b, &seconds_b));
            if o == Equal || order.is_some_and(|prev| prev != o) {
                return None;
            }
            order = Some(o);
        }
        order
    }
}

/// The number of days from the first day of a month to the first day of the month `months`
/// later, or earlier when `months` is negative
fn days_spanned(year: i64, month: i64, months: &num_bigint::BigInt) -> num_bigint::BigInt {
    let start = num_bigint::BigInt::from(year * 12 + month - 1);
    days_before_month(&(&start + months)) - days_before_month(&start)
}

/// The number of days from the start of year 0 to the start of a month, given as
/// `year * 12 + month - 1`, using the proleptic Gregorian calendar
fn days_before_month(index: &num_bigint::BigInt) -> num_bigint::BigInt {
    // The Gregorian calendar repeats every 400 years
    const MONTHS_PER_CYCLE: i64 = 400 * 12;
    const DAYS_PER_CYCLE: i64 = 400 * 365 + 97;
    let cycle_len = num_bigint::BigInt::from(MONTHS_PER_CYCLE);
    let rest = ((index % &cycle_len) + &cycle_len) % &cycle_len;
    let cycles = (index - &rest) / &cycle_len;
    let rest = i64::try_from(rest).expect("less than MONTHS_PER_CYCLE");
    let (year, month) = (rest / 12, rest % 12);
    let leap_years_before = (year + 3) / 4 - (year + 99) / 100 + (year + 399) / 400;
    let leap = year % 4 == 0 && (year % 100 != 0 || year % 400 == 0);
    cycles * DAYS_PER_CYCLE
        + 365 * year
        + leap_years_before
        + DAYS_BEFORE_MONTH[month as usize]
        + i64::from(leap && month > 1)
}

impl Instant<'_> {
    fn into_owned(self) -> Instant<'static> {
        Instant {
            has_timezone: self.has_timezone,
            year: self.year,
            second: self.second,
            fraction: Cow::Owned(self.fraction.into_owned()),
        }
    }

    /// Compare positions on the timeline, after moving each by some number of seconds
    fn cmp_shifted(&self, shift: i64, other: &Self, other_shift: i64) -> std::cmp::Ordering {
        let a = carry_year(self.year.clone(), self.second + shift);
        let b = carry_year(other.year.clone(), other.second + other_shift);
        (a, &*self.fraction).cmp(&(b, &*other.fraction))
    }
}

/// The partial order of XSD 1.0 Part 2 §3.2.7.4. Values that both have a timezone, or both don't,
/// compare as points on the timeline. A value without a timezone could be at any time within 14
/// hours either side of where it would be in UTC, so it is ordered against a value with a
/// timezone only when the two are further apart than that. This matches Jing.
impl PartialOrd for Instant<'_> {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        use std::cmp::Ordering::{Greater, Less};
        const MAX_OFFSET: i64 = 14 * 60 * 60;
        match (self.has_timezone, other.has_timezone) {
            (true, false) => {
                if self.cmp_shifted(0, other, -MAX_OFFSET) == Less {
                    Some(Less)
                } else if self.cmp_shifted(0, other, MAX_OFFSET) == Greater {
                    Some(Greater)
                } else {
                    None
                }
            }
            (false, true) => other.partial_cmp(self).map(std::cmp::Ordering::reverse),
            _ => Some(self.cmp_shifted(0, other, 0)),
        }
    }
}

/// Bring a number of seconds since the start of `year` into the range of that year, by moving
/// to an earlier or later year
fn carry_year(mut year: XsdInteger, mut second: i64) -> (XsdInteger, i64) {
    while second < 0 {
        year = year.step_year(false);
        second += seconds_in_year(&year);
    }
    while second >= seconds_in_year(&year) {
        second -= seconds_in_year(&year);
        year = year.step_year(true);
    }
    (year, second)
}

lazy_static! {
    static ref LANG_RE: regex::Regex = regex::Regex::new(r"^[a-zA-Z]{1,8}(-[a-zA-Z0-9]{1,8})*$").unwrap();
    static ref FLOAT_RE: regex::Regex =
        regex::Regex::new(r"^[+-]?(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+)(?:[eE][+-]?[0-9]+)?$").unwrap();
    static ref DECIMAL_RE: regex::Regex =
        regex::Regex::new(r"^([+-]?)([0-9]*)(?:\.([0-9]*))?$").unwrap();
    static ref BASE64_RE: regex::Regex = regex::Regex::new(r"^(?:[A-Za-z0-9+/]{4})*(?:[A-Za-z0-9+/]{2}[AEIMQUYcgkosw048]=|[A-Za-z0-9+/][AQgw]==)?$").unwrap();
    static ref DURATION_RE: regex::Regex = regex::Regex::new(
        r"^(-)?P(?:([0-9]+)Y)?(?:([0-9]+)M)?(?:([0-9]+)D)?(?:T(?:([0-9]+)H)?(?:([0-9]+)M)?(?:([0-9]+(?:\.[0-9]*)?|\.[0-9]+)S)?)?$"
    )
    .unwrap();
    static ref DATETIME_RE: regex::Regex =
        date_time_regex(&format!("{YEAR}-(?P<mo>[0-9]{{2}})-(?P<d>[0-9]{{2}})T{TIME}"));
    static ref DATE_RE: regex::Regex =
        date_time_regex(&format!("{YEAR}-(?P<mo>[0-9]{{2}})-(?P<d>[0-9]{{2}})"));
    static ref TIME_RE: regex::Regex = date_time_regex(TIME);
    static ref GYEARMONTH_RE: regex::Regex =
        date_time_regex(&format!("{YEAR}-(?P<mo>[0-9]{{2}})"));
    static ref GYEAR_RE: regex::Regex = date_time_regex(YEAR);
    static ref GMONTHDAY_RE: regex::Regex =
        date_time_regex("--(?P<mo>[0-9]{2})-(?P<d>[0-9]{2})");
    static ref GDAY_RE: regex::Regex = date_time_regex("---(?P<d>[0-9]{2})");
    static ref GMONTH_RE: regex::Regex = date_time_regex("--(?P<mo>[0-9]{2})");
}

// Building blocks of the date and time regexes. These use only the ASCII digits: the regex
// crate's `\d` matches every Unicode decimal digit.
const YEAR: &str = r"(?P<y>-?[0-9]{4,})";
const TIME: &str = r"(?P<h>[0-9]{2}):(?P<mi>[0-9]{2}):(?P<s>[0-9]{2})(?:\.(?P<f>[0-9]+))?";
const TIMEZONE: &str = r"(?P<tz>Z|[+-][0-9]{2}:[0-9]{2})?";

fn date_time_regex(body: &str) -> regex::Regex {
    regex::Regex::new(&format!("^{body}{TIMEZONE}$")).unwrap()
}

/// The `normalizedString` whiteSpace facet value `replace`: each tab, newline and carriage return
/// becomes a space
fn replace_xml_whitespace(s: &str) -> Cow<'_, str> {
    if s.contains(['\t', '\r', '\n']) {
        Cow::Owned(s.replace(['\t', '\r', '\n'], " "))
    } else {
        Cow::Borrowed(s)
    }
}

/// The most significant digits allowed in a value of decimal, integer, the types
/// derived from them, or in the integer fields of dates, times and durations.  Converting decimal
/// takes O(N^2) time, so without a limit, a document could make validation very slow.  The XSD
/// spec requires at least 18 digits.
pub(crate) const MAX_DIGITS: usize = 100;

fn check_digit_limit(actual: usize) -> Result<(), Violation<'static>> {
    if actual > MAX_DIGITS {
        Err(Violation::DigitLimit { actual })
    } else {
        Ok(())
    }
}

/// A value in the `xsd:decimal` lexical space, normalized, with the number of digits written
/// after its decimal point, so that `1.50` has 2, which is what the fractionDigits facet counts
fn parse_decimal(s: &str) -> Result<(bigdecimal::BigDecimal, usize), Violation<'static>> {
    let caps = DECIMAL_RE.captures(s).ok_or(Violation::Lexical)?;
    let int = caps.get(2).map_or("", |m| m.as_str());
    let frac = caps.get(3).map_or("", |m| m.as_str());
    if int.is_empty() && frac.is_empty() {
        return Err(Violation::Lexical);
    }
    let int_trimmed = int.trim_start_matches('0');
    let frac_trimmed = frac.trim_end_matches('0');
    check_digit_limit(int_trimmed.len() + frac_trimmed.len())?;
    let digits = num_bigint::BigInt::from_str(&format!("{}0{int_trimmed}{frac_trimmed}", &caps[1]))
        .map_err(|_| Violation::Lexical)?;
    // the scale is at most `MAX_DIGITS`, so it fits
    let scale = i64::try_from(frac_trimmed.len()).unwrap();
    Ok((
        bigdecimal::BigDecimal::new(digits, scale).normalized(),
        frac.len(),
    ))
}

/// The `xsd:float` / `xsd:double` lexical space, which is narrower than what Rust's `FromStr`
/// accepts: no `inf`, `Infinity`, `+INF` or `-NaN`
fn parse_float<F: FromStr>(s: &str) -> Option<F> {
    match s {
        "INF" => "inf".parse().ok(),
        "-INF" => "-inf".parse().ok(),
        "NaN" => "NaN".parse().ok(),
        _ if FLOAT_RE.is_match(s) => s.parse().ok(),
        _ => None,
    }
}

fn parse_hex(s: &str) -> Option<Vec<u8>> {
    fn nibble(b: u8) -> Option<u8> {
        (b as char).to_digit(16).map(|d| d as u8)
    }
    let bytes = s.as_bytes();
    if !bytes.len().is_multiple_of(2) {
        return None;
    }
    bytes
        .chunks(2)
        .map(|pair| Some(nibble(pair[0])? << 4 | nibble(pair[1])?))
        .collect()
}

fn parse_base64(s: &str) -> Option<Vec<u8>> {
    let stripped: String = s.chars().filter(|&c| !is_xml_whitespace(c)).collect();
    if !BASE64_RE.is_match(&stripped) {
        return None;
    }
    let mut out = Vec::with_capacity(stripped.len() * 3 / 4);
    let mut acc = 0u32;
    let mut bits = 0;
    for c in stripped.bytes().take_while(|&c| c != b'=') {
        let v = match c {
            b'A'..=b'Z' => c - b'A',
            b'a'..=b'z' => c - b'a' + 26,
            b'0'..=b'9' => c - b'0' + 52,
            b'+' => 62,
            _ => 63, // '/', as the regex allows nothing else
        };
        acc = (acc << 6) | u32::from(v);
        bits += 6;
        if bits >= 8 {
            bits -= 8;
            out.push((acc >> bits) as u8);
            acc &= (1 << bits) - 1;
        }
    }
    Some(out)
}

fn parse_duration(s: &str) -> Result<Duration, Violation<'static>> {
    // The regex allows every field to be absent, and allows a `T` with no time fields after it
    if s.ends_with('P') || s.ends_with('T') {
        return Err(Violation::Lexical);
    }
    let caps = DURATION_RE.captures(s).ok_or(Violation::Lexical)?;
    let int = |i| match caps.get(i) {
        Some(m) => XsdInteger::parse(m.as_str()),
        None => Ok(XsdInteger::Small(0)),
    };
    let seconds = match caps.get(7) {
        Some(m) => parse_decimal(m.as_str())?.0,
        None => bigdecimal::BigDecimal::from(0),
    };
    let mut d = Duration {
        negative: caps.get(1).is_some(),
        years: int(2)?,
        months: int(3)?,
        days: int(4)?,
        hours: int(5)?,
        minutes: int(6)?,
        seconds,
    };
    let zero = XsdInteger::Small(0);
    if [&d.years, &d.months, &d.days, &d.hours, &d.minutes]
        .iter()
        .all(|v| **v == zero)
        && d.seconds == 0
    {
        d.negative = false;
    }
    Ok(d)
}

const REFERENCE_YEAR: i64 = 2000;
const DAYS_BEFORE_MONTH: [i64; 12] = [0, 31, 59, 90, 120, 151, 181, 212, 243, 273, 304, 334];
const SECONDS_PER_DAY: i64 = 24 * 60 * 60;

/// The proleptic Gregorian rule, applied to negative years by their position in the 400 year
/// cycle, so that -0001 is not a leap year
fn is_leap_year(year: &XsdInteger) -> bool {
    let y = match year {
        XsdInteger::Small(v) => v.rem_euclid(400),
        XsdInteger::Big(v) => i64::try_from(v % 400).unwrap().rem_euclid(400),
    };
    y % 4 == 0 && (y % 100 != 0 || y == 0)
}

fn days_in_month(month: i64, leap: bool) -> i64 {
    match month {
        2 if leap => 29,
        2 => 28,
        4 | 6 | 9 | 11 => 30,
        _ => 31,
    }
}

fn seconds_in_year(year: &XsdInteger) -> i64 {
    (if is_leap_year(year) { 366 } else { 365 }) * SECONDS_PER_DAY
}

/// The offset from UTC in minutes
fn parse_timezone(tz: &str) -> Option<i64> {
    if tz == "Z" {
        return Some(0);
    }
    let hours: i64 = tz[1..3].parse().ok()?;
    let minutes: i64 = tz[4..6].parse().ok()?;
    if minutes >= 60 || hours > 14 || (hours == 14 && minutes > 0) {
        return None;
    }
    let offset = hours * 60 + minutes;
    Some(if tz.starts_with('-') { -offset } else { offset })
}

fn parse_instant<'a>(re: &regex::Regex, s: &'a str) -> Result<Instant<'a>, Violation<'static>> {
    let caps = re.captures(s).ok_or(Violation::Lexical)?;
    // Every numeric group except the year is exactly two ASCII digits
    let num = |name, default: i64| {
        caps.name(name)
            .map_or(Some(default), |m| m.as_str().parse().ok())
            .ok_or(Violation::Lexical)
    };
    let year = match caps.name("y") {
        Some(m) => {
            let digits = m.as_str().trim_start_matches('-');
            // More than four digits must not have leading zeros, and there is no year 0000
            if (digits.len() > 4 && digits.starts_with('0')) || digits == "0000" {
                return Err(Violation::Lexical);
            }
            XsdInteger::parse(m.as_str())?
        }
        None => XsdInteger::Small(REFERENCE_YEAR),
    };
    let month = num("mo", 1)?;
    let day = num("d", 1)?;
    let hour = num("h", 0)?;
    let minute = num("mi", 0)?;
    let second = num("s", 0)?;
    let fraction = caps
        .name("f")
        .map_or("", |m| m.as_str().trim_end_matches('0'));
    let timezone = match caps.name("tz") {
        Some(m) => Some(parse_timezone(m.as_str()).ok_or(Violation::Lexical)?),
        None => None,
    };

    let leap = is_leap_year(&year);
    if !(1..=12).contains(&month) || day < 1 || day > days_in_month(month, leap) {
        return Err(Violation::Lexical);
    }
    // Hour 24 is allowed only as 24:00:00, meaning the first instant of the following day.
    // Seconds may be 60 to allow for leap seconds.
    let time_ok = if hour == 24 {
        minute == 0 && second == 0 && fraction.is_empty()
    } else {
        hour < 24 && minute < 60 && second <= 60
    };
    if !time_ok {
        return Err(Violation::Lexical);
    }

    let day_of_year =
        DAYS_BEFORE_MONTH[month as usize - 1] + i64::from(leap && month > 2) + day - 1;
    let second = day_of_year * SECONDS_PER_DAY + hour * 3600 + minute * 60 + second
        - timezone.unwrap_or(0) * 60;
    // the timezone adjustment, 24:00:00 and leap seconds can move the instant into the year
    // before or after
    let (year, second) = carry_year(year, second);

    Ok(Instant {
        has_timezone: timezone.is_some(),
        year,
        second,
        fraction: Cow::Borrowed(fraction),
    })
}

fn float_bits(v: f32) -> u32 {
    if v.is_nan() {
        f32::NAN.to_bits()
    } else if v == 0.0 {
        0
    } else {
        v.to_bits()
    }
}

fn double_bits(v: f64) -> u64 {
    if v.is_nan() {
        f64::NAN.to_bits()
    } else if v == 0.0 {
        0
    } else {
        v.to_bits()
    }
}

/// The digits counted by the totalDigits facet in a decimal or integer literal: all of them
/// apart from leading zeros, but at least one
fn significant_digits(s: &str) -> usize {
    let stripped = s.trim_start_matches(['+', '-']).trim_start_matches('0');
    stripped.bytes().filter(u8::is_ascii_digit).count().max(1)
}

#[derive(PartialEq, Eq, Hash, Clone, Debug)]
pub enum XsdDatatypes {
    NormalizedString(StringFacets),
    String(StringFacets),
    Byte(MinMaxFacet<i8>, IntegerFacets),
    Short(MinMaxFacet<i16>, IntegerFacets),
    UnsignedByte(MinMaxFacet<u8>, IntegerFacets),
    UnsignedShort(MinMaxFacet<u16>, IntegerFacets),
    Long(MinMaxFacet<i64>, IntegerFacets),
    Int(MinMaxFacet<i32>, IntegerFacets),
    Integer(MinMaxFacet<num_bigint::BigInt>, IntegerFacets),
    PositiveInteger(MinMaxFacet<num_bigint::BigUint>, IntegerFacets),
    NonNegativeInteger(MinMaxFacet<num_bigint::BigUint>, IntegerFacets),
    NonPositiveInteger(MinMaxFacet<num_bigint::BigInt>, IntegerFacets),
    NegativeInteger(MinMaxFacet<num_bigint::BigInt>, IntegerFacets),
    UnsignedInt(MinMaxFacet<u32>, IntegerFacets),
    UnsignedLong(MinMaxFacet<u64>, IntegerFacets),
    Decimal {
        min_max: MinMaxFacet<bigdecimal::BigDecimal>,
        pattern: Option<PatternFacet>,
        fraction_digits: Option<u16>,
        total_digits: Option<u16>,
    },
    Float(MinMaxFacet<XsdFloat>, Option<PatternFacet>),
    Double(MinMaxFacet<XsdDouble>, Option<PatternFacet>),
    NmTokens(LengthFacet, Option<PatternFacet>),
    NmToken(StringFacets),
    NcName(StringFacets),
    QName(StringFacets),
    Name(StringFacets),
    Token(StringFacets),
    /// Boxed because a `Duration` bound is large
    Duration(Box<MinMaxFacet<Duration>>, Option<PatternFacet>),
    Date(MinMaxFacet<Instant<'static>>, Option<PatternFacet>),
    Datetime(MinMaxFacet<Instant<'static>>, Option<PatternFacet>),
    Time(MinMaxFacet<Instant<'static>>, Option<PatternFacet>),
    GYearMonth(MinMaxFacet<Instant<'static>>, Option<PatternFacet>),
    GYear(MinMaxFacet<Instant<'static>>, Option<PatternFacet>),
    GMonthDay(MinMaxFacet<Instant<'static>>, Option<PatternFacet>),
    GDay(MinMaxFacet<Instant<'static>>, Option<PatternFacet>),
    GMonth(MinMaxFacet<Instant<'static>>, Option<PatternFacet>),
    HexBinary(LengthFacet, Option<PatternFacet>),
    Base64Binary(LengthFacet, Option<PatternFacet>),
    AnyURI(StringFacets),
    Language(StringFacets),
    Boolean(Option<PatternFacet>),
    Id(StringFacets),
    IdRef(StringFacets),
    IdRefs(LengthFacet, Option<PatternFacet>),
    Entity(StringFacets),
    Entities(LengthFacet, Option<PatternFacet>),
}
/// Bounds that the spec allows, but which no value satisfies, as `(facet name, value as written)`.
#[derive(Debug, PartialEq, Eq)]
pub struct EmptyBounds<'a> {
    pub min: Option<(&'static str, &'a str)>,
    pub max: Option<(&'static str, &'a str)>,
}

trait BoundValue: PartialOrd {
    fn is_successor(&self, _next: &Self) -> bool {
        false
    }
    fn is_nan(&self) -> bool {
        false
    }
}

macro_rules! discrete_bound {
    ($($t:ty),*) => {$(
        impl BoundValue for $t {
            fn is_successor(&self, next: &Self) -> bool {
                self.checked_add(1) == Some(*next)
            }
        }
    )*};
}
discrete_bound!(i8, i16, i32, i64, u8, u16, u32, u64);
impl BoundValue for num_bigint::BigInt {
    fn is_successor(&self, next: &Self) -> bool {
        self + 1u8 == *next
    }
}
impl BoundValue for num_bigint::BigUint {
    fn is_successor(&self, next: &Self) -> bool {
        self + 1u8 == *next
    }
}
impl BoundValue for bigdecimal::BigDecimal {}
impl BoundValue for Duration {}
impl BoundValue for Instant<'_> {}
impl BoundValue for XsdFloat {
    fn is_nan(&self) -> bool {
        self.0.is_nan()
    }
}
impl BoundValue for XsdDouble {
    fn is_nan(&self) -> bool {
        self.0.is_nan()
    }
}

impl XsdDatatypes {
    /// Bounds that leave this datatype with no values, though they are valid
    pub fn empty_bounds(&self) -> Option<EmptyBounds<'_>> {
        match self {
            XsdDatatypes::Byte(f, _) => f.empty_bounds(),
            XsdDatatypes::Short(f, _) => f.empty_bounds(),
            XsdDatatypes::UnsignedByte(f, _) => f.empty_bounds(),
            XsdDatatypes::UnsignedShort(f, _) => f.empty_bounds(),
            XsdDatatypes::Long(f, _) => f.empty_bounds(),
            XsdDatatypes::Int(f, _) => f.empty_bounds(),
            XsdDatatypes::Integer(f, _)
            | XsdDatatypes::NonPositiveInteger(f, _)
            | XsdDatatypes::NegativeInteger(f, _) => f.empty_bounds(),
            XsdDatatypes::PositiveInteger(f, _) | XsdDatatypes::NonNegativeInteger(f, _) => {
                f.empty_bounds()
            }
            XsdDatatypes::UnsignedInt(f, _) => f.empty_bounds(),
            XsdDatatypes::UnsignedLong(f, _) => f.empty_bounds(),
            XsdDatatypes::Decimal { min_max, .. } => min_max.empty_bounds(),
            XsdDatatypes::Float(f, _) => f.empty_bounds(),
            XsdDatatypes::Double(f, _) => f.empty_bounds(),
            XsdDatatypes::Duration(f, _) => f.empty_bounds(),
            XsdDatatypes::Date(f, _)
            | XsdDatatypes::Datetime(f, _)
            | XsdDatatypes::Time(f, _)
            | XsdDatatypes::GYearMonth(f, _)
            | XsdDatatypes::GYear(f, _)
            | XsdDatatypes::GMonthDay(f, _)
            | XsdDatatypes::GDay(f, _)
            | XsdDatatypes::GMonth(f, _) => f.empty_bounds(),
            XsdDatatypes::NormalizedString(_)
            | XsdDatatypes::String(_)
            | XsdDatatypes::NmTokens(..)
            | XsdDatatypes::NmToken(_)
            | XsdDatatypes::NcName(_)
            | XsdDatatypes::QName(_)
            | XsdDatatypes::Name(_)
            | XsdDatatypes::Token(_)
            | XsdDatatypes::HexBinary(..)
            | XsdDatatypes::Base64Binary(..)
            | XsdDatatypes::AnyURI(_)
            | XsdDatatypes::Language(_)
            | XsdDatatypes::Boolean(_)
            | XsdDatatypes::Id(_)
            | XsdDatatypes::IdRef(_)
            | XsdDatatypes::IdRefs(..)
            | XsdDatatypes::Entity(_)
            | XsdDatatypes::Entities(..) => None,
        }
    }

    /// The facets, as `(name, value)`, that can be shown to leave this datatype with no values.
    /// `None` doesn't mean that there are any.
    pub fn empty_facets(&self) -> Option<Vec<(&'static str, String)>> {
        if let Some(EmptyBounds { min, max }) = self.empty_bounds() {
            let bounds = [min, max].into_iter().flatten();
            return Some(bounds.map(|(name, v)| (name, v.to_string())).collect());
        }
        let pattern = self.pattern()?;
        let mut facets = vec![("pattern", pattern.xsd.clone())];
        if let XsdDatatypes::Boolean(_) = self {
            let regex = pattern.compile().ok()?;
            let any_valid = ["true", "false", "1", "0"]
                .iter()
                .any(|v| regex.is_match(v));
            return (!any_valid).then_some(facets);
        }
        let Some((pattern_min, pattern_max)) = super::xsd_regex::match_lengths(pattern.hir())
        else {
            return Some(facets);
        };
        // The other datatypes with a length don't measure it in characters
        let len = self.string_facets()?.len;
        let (min, max) = len.range();
        let (name, limit) = match max {
            Some(max) if pattern_min > max => ("maxLength", max),
            _ if pattern_max.is_some_and(|max| max < min) => ("minLength", min),
            _ => return None,
        };
        let name = match len {
            LengthFacet::Length(_) => "length",
            _ => name,
        };
        facets.push((name, limit.to_string()));
        Some(facets)
    }

    fn string_facets(&self) -> Option<&StringFacets> {
        match self {
            XsdDatatypes::NormalizedString(f)
            | XsdDatatypes::String(f)
            | XsdDatatypes::NmToken(f)
            | XsdDatatypes::NcName(f)
            | XsdDatatypes::QName(f)
            | XsdDatatypes::Name(f)
            | XsdDatatypes::Token(f)
            | XsdDatatypes::AnyURI(f)
            | XsdDatatypes::Language(f)
            | XsdDatatypes::Id(f)
            | XsdDatatypes::IdRef(f)
            | XsdDatatypes::Entity(f) => Some(f),
            _ => None,
        }
    }

    /// The length facet, in whatever unit the datatype measures it in
    #[cfg(feature = "exemplifier")]
    pub(crate) fn length(&self) -> LengthFacet {
        match self {
            XsdDatatypes::NmTokens(len, _)
            | XsdDatatypes::HexBinary(len, _)
            | XsdDatatypes::Base64Binary(len, _)
            | XsdDatatypes::IdRefs(len, _)
            | XsdDatatypes::Entities(len, _) => *len,
            _ => self
                .string_facets()
                .map_or(LengthFacet::Unbounded, |f| f.len),
        }
    }

    /// The lower and upper bounds, as written in the schema
    #[cfg(feature = "exemplifier")]
    pub(crate) fn bounds_text(&self) -> (Option<&str>, Option<&str>) {
        match self {
            XsdDatatypes::Byte(f, _) => f.bounds_text(),
            XsdDatatypes::Short(f, _) => f.bounds_text(),
            XsdDatatypes::UnsignedByte(f, _) => f.bounds_text(),
            XsdDatatypes::UnsignedShort(f, _) => f.bounds_text(),
            XsdDatatypes::Long(f, _) => f.bounds_text(),
            XsdDatatypes::Int(f, _) => f.bounds_text(),
            XsdDatatypes::Integer(f, _)
            | XsdDatatypes::NonPositiveInteger(f, _)
            | XsdDatatypes::NegativeInteger(f, _) => f.bounds_text(),
            XsdDatatypes::PositiveInteger(f, _) | XsdDatatypes::NonNegativeInteger(f, _) => {
                f.bounds_text()
            }
            XsdDatatypes::UnsignedInt(f, _) => f.bounds_text(),
            XsdDatatypes::UnsignedLong(f, _) => f.bounds_text(),
            XsdDatatypes::Decimal { min_max, .. } => min_max.bounds_text(),
            XsdDatatypes::Float(f, _) => f.bounds_text(),
            XsdDatatypes::Double(f, _) => f.bounds_text(),
            XsdDatatypes::Duration(f, _) => f.bounds_text(),
            XsdDatatypes::Date(f, _)
            | XsdDatatypes::Datetime(f, _)
            | XsdDatatypes::Time(f, _)
            | XsdDatatypes::GYearMonth(f, _)
            | XsdDatatypes::GYear(f, _)
            | XsdDatatypes::GMonthDay(f, _)
            | XsdDatatypes::GDay(f, _)
            | XsdDatatypes::GMonth(f, _) => f.bounds_text(),
            XsdDatatypes::NormalizedString(_)
            | XsdDatatypes::String(_)
            | XsdDatatypes::NmTokens(..)
            | XsdDatatypes::NmToken(_)
            | XsdDatatypes::NcName(_)
            | XsdDatatypes::QName(_)
            | XsdDatatypes::Name(_)
            | XsdDatatypes::Token(_)
            | XsdDatatypes::HexBinary(..)
            | XsdDatatypes::Base64Binary(..)
            | XsdDatatypes::AnyURI(_)
            | XsdDatatypes::Language(_)
            | XsdDatatypes::Boolean(_)
            | XsdDatatypes::Id(_)
            | XsdDatatypes::IdRef(_)
            | XsdDatatypes::IdRefs(..)
            | XsdDatatypes::Entity(_)
            | XsdDatatypes::Entities(..) => (None, None),
        }
    }

    /// The name of the datatype within the XSD datatype library, e.g. `"byte"`
    pub fn name(&self) -> &'static str {
        match self {
            XsdDatatypes::String(_) => "string",
            XsdDatatypes::NormalizedString(_) => "normalizedString",
            XsdDatatypes::Token(_) => "token",
            XsdDatatypes::Byte(..) => "byte",
            XsdDatatypes::Short(..) => "short",
            XsdDatatypes::UnsignedByte(..) => "unsignedByte",
            XsdDatatypes::UnsignedShort(..) => "unsignedShort",
            XsdDatatypes::Int(..) => "int",
            XsdDatatypes::Integer(..) => "integer",
            XsdDatatypes::Long(..) => "long",
            XsdDatatypes::UnsignedInt(..) => "unsignedInt",
            XsdDatatypes::UnsignedLong(..) => "unsignedLong",
            XsdDatatypes::PositiveInteger(..) => "positiveInteger",
            XsdDatatypes::NonNegativeInteger(..) => "nonNegativeInteger",
            XsdDatatypes::NonPositiveInteger(..) => "nonPositiveInteger",
            XsdDatatypes::NegativeInteger(..) => "negativeInteger",
            XsdDatatypes::Decimal { .. } => "decimal",
            XsdDatatypes::Float(..) => "float",
            XsdDatatypes::Double(..) => "double",
            XsdDatatypes::NmTokens(..) => "NMTOKENS",
            XsdDatatypes::NmToken(_) => "NMTOKEN",
            XsdDatatypes::NcName(_) => "NCName",
            XsdDatatypes::QName(_) => "QName",
            XsdDatatypes::Name(_) => "Name",
            XsdDatatypes::Duration(..) => "duration",
            XsdDatatypes::Date(..) => "date",
            XsdDatatypes::Datetime(..) => "dateTime",
            XsdDatatypes::Time(..) => "time",
            XsdDatatypes::GYearMonth(..) => "gYearMonth",
            XsdDatatypes::GYear(..) => "gYear",
            XsdDatatypes::GMonthDay(..) => "gMonthDay",
            XsdDatatypes::GDay(..) => "gDay",
            XsdDatatypes::GMonth(..) => "gMonth",
            XsdDatatypes::HexBinary(..) => "hexBinary",
            XsdDatatypes::Base64Binary(..) => "base64Binary",
            XsdDatatypes::AnyURI(_) => "anyURI",
            XsdDatatypes::Language(_) => "language",
            XsdDatatypes::Boolean(_) => "boolean",
            XsdDatatypes::Id(_) => "ID",
            XsdDatatypes::IdRef(_) => "IDREF",
            XsdDatatypes::IdRefs(..) => "IDREFS",
            XsdDatatypes::Entity(_) => "ENTITY",
            XsdDatatypes::Entities(..) => "ENTITIES",
        }
    }
}
impl XsdDatatypes {
    /// The value that `text` represents in this datatype's value space, or else the first check
    /// it failed: that `text` is a valid lexical form of the datatype, or that the value is
    /// allowed by its facets.
    ///
    /// The datatype must not have a `pattern` facet: see [`Self::parse_value_matching`].
    fn parse_value<'s, 'a>(&'s self, text: &'a str) -> Result<XsdValue<'a>, Violation<'s>> {
        self.parse_value_matching(text, None)
    }

    /// As [`Self::parse_value`], where `regex` is the compiled `pattern` facet.
    pub(crate) fn parse_value_matching<'s, 'a>(
        &'s self,
        text: &'a str,
        regex: Option<&Regex>,
    ) -> Result<XsdValue<'a>, Violation<'s>> {
        debug_assert_eq!(regex.is_some(), self.pattern().is_some());
        // The whiteSpace facet is applied before anything else, so the lexical checks and the
        // pattern / length facets all see the normalized value.
        let normalized = match self {
            XsdDatatypes::String(_) => Cow::Borrowed(text),
            XsdDatatypes::NormalizedString(_) => replace_xml_whitespace(text),
            _ => collapse_xml_whitespace(text),
        };
        match normalized {
            Cow::Borrowed(s) => self.parse_normalized(s, regex),
            Cow::Owned(s) => self.parse_normalized(&s, regex).map(XsdValue::into_owned),
        }
    }

    pub(crate) fn pattern(&self) -> Option<&PatternFacet> {
        match self {
            XsdDatatypes::NormalizedString(f)
            | XsdDatatypes::String(f)
            | XsdDatatypes::NmToken(f)
            | XsdDatatypes::NcName(f)
            | XsdDatatypes::QName(f)
            | XsdDatatypes::Name(f)
            | XsdDatatypes::Token(f)
            | XsdDatatypes::AnyURI(f)
            | XsdDatatypes::Language(f)
            | XsdDatatypes::Id(f)
            | XsdDatatypes::IdRef(f)
            | XsdDatatypes::Entity(f) => f.pattern.as_ref(),
            XsdDatatypes::Byte(_, f)
            | XsdDatatypes::Short(_, f)
            | XsdDatatypes::UnsignedByte(_, f)
            | XsdDatatypes::UnsignedShort(_, f)
            | XsdDatatypes::Long(_, f)
            | XsdDatatypes::Int(_, f)
            | XsdDatatypes::Integer(_, f)
            | XsdDatatypes::PositiveInteger(_, f)
            | XsdDatatypes::NonNegativeInteger(_, f)
            | XsdDatatypes::NonPositiveInteger(_, f)
            | XsdDatatypes::NegativeInteger(_, f)
            | XsdDatatypes::UnsignedInt(_, f)
            | XsdDatatypes::UnsignedLong(_, f) => f.pattern.as_ref(),
            XsdDatatypes::Float(_, p)
            | XsdDatatypes::Double(_, p)
            | XsdDatatypes::NmTokens(_, p)
            | XsdDatatypes::HexBinary(_, p)
            | XsdDatatypes::Base64Binary(_, p)
            | XsdDatatypes::IdRefs(_, p)
            | XsdDatatypes::Entities(_, p)
            | XsdDatatypes::Decimal { pattern: p, .. }
            | XsdDatatypes::Duration(_, p)
            | XsdDatatypes::Date(_, p)
            | XsdDatatypes::Datetime(_, p)
            | XsdDatatypes::Time(_, p)
            | XsdDatatypes::GYearMonth(_, p)
            | XsdDatatypes::GYear(_, p)
            | XsdDatatypes::GMonthDay(_, p)
            | XsdDatatypes::GDay(_, p)
            | XsdDatatypes::GMonth(_, p)
            | XsdDatatypes::Boolean(p) => p.as_ref(),
        }
    }

    /// Parse whitespace-normalized text: check it is in the lexical space, convert it to a value,
    /// and check the value against the datatype's own range and its facets.
    fn parse_normalized<'s, 'a>(
        &'s self,
        s: &'a str,
        regex: Option<&Regex>,
    ) -> Result<XsdValue<'a>, Violation<'s>> {
        fn string<'a>(
            s: &'a str,
            valid: bool,
            facets: &StringFacets,
        ) -> Result<XsdValue<'a>, Violation<'static>> {
            if !valid {
                return Err(Violation::Lexical);
            }
            facets.len.check(s)?;
            Ok(XsdValue::String(Cow::Borrowed(s)))
        }
        fn list<'a>(
            s: &'a str,
            item_valid: fn(&str) -> bool,
            len: &LengthFacet,
        ) -> Result<XsdValue<'a>, Violation<'static>> {
            let items: Vec<Cow<'a, str>> = split_xml_whitespace(s).map(Cow::Borrowed).collect();
            if items.is_empty() || !items.iter().all(|i| item_valid(i)) {
                return Err(Violation::Lexical);
            }
            len.check_count(items.len(), LengthUnit::Items)?;
            Ok(XsdValue::List(items))
        }
        /// An integer in the lexical space, if it also satisfies the totalDigits facet
        fn parse_integer(
            s: &str,
            facets: &IntegerFacets,
        ) -> Result<XsdInteger, Violation<'static>> {
            let i = XsdInteger::parse(s)?;
            check_total_digits(s, facets.total_digits)?;
            Ok(i)
        }
        /// A fixed-size integer type, whose range comes from `T`
        fn sized<'s, 'a, T>(
            s: &str,
            min_max: &'s MinMaxFacet<T>,
            facets: &IntegerFacets,
        ) -> Result<XsdValue<'a>, Violation<'s>>
        where
            T: PartialOrd + TryFrom<i64> + for<'b> TryFrom<&'b num_bigint::BigInt>,
        {
            let i = parse_integer(s, facets)?;
            let v: T = i.to_prim().ok_or(Violation::TypeRange)?;
            min_max.check(&v)?;
            Ok(XsdValue::Integer(i))
        }
        /// An unbounded integer type, whose range is given by the allowed signs
        fn unbounded<'s, 'a, T: PartialOrd>(
            s: &str,
            signs: &[std::cmp::Ordering],
            min_max: &'s MinMaxFacet<T>,
            facets: &IntegerFacets,
            convert: impl FnOnce(num_bigint::BigInt) -> Option<T>,
        ) -> Result<XsdValue<'a>, Violation<'s>> {
            let i = parse_integer(s, facets)?;
            if !signs.contains(&i.sign()) {
                return Err(Violation::TypeRange);
            }
            if min_max.bounded() {
                min_max.check(&convert(i.to_bigint()).ok_or(Violation::TypeRange)?)?;
            }
            Ok(XsdValue::Integer(i))
        }
        /// A date or time type, whose lexical form is matched by `re`
        fn instant<'s, 'a>(
            re: &regex::Regex,
            s: &'a str,
            min_max: &'s MinMaxFacet<Instant<'static>>,
        ) -> Result<XsdValue<'a>, Violation<'s>> {
            let v = parse_instant(re, s)?;
            // Compared as bounds for an `Instant<'a>`, but described from the facet as it is,
            // since the description must outlive `s`
            let as_bounds: &MinMaxFacet<Instant<'a>> = min_max;
            if let Some(min) = as_bounds.violated(&v) {
                return Err(min_max.violation(min));
            }
            Ok(XsdValue::Instant(v))
        }
        use std::cmp::Ordering::{Equal, Greater, Less};

        if let Some(regex) = regex
            && !regex.is_match(s)
            && let Some(p) = self.pattern()
        {
            return Err(Violation::Pattern(p));
        }
        match self {
            XsdDatatypes::String(f)
            | XsdDatatypes::NormalizedString(f)
            | XsdDatatypes::Token(f) => string(s, true, f),
            XsdDatatypes::Language(f) => string(s, LANG_RE.is_match(s), f),
            XsdDatatypes::NmToken(f) => string(s, is_valid_nmtoken(s), f),
            XsdDatatypes::Name(f) => string(s, is_valid_name(s), f),
            XsdDatatypes::NcName(f)
            | XsdDatatypes::Id(f)
            | XsdDatatypes::IdRef(f)
            | XsdDatatypes::Entity(f) => string(s, is_valid_ncname(s), f),
            XsdDatatypes::QName(f) => string(s, parse_qname(s).is_some(), f),
            XsdDatatypes::AnyURI(f) => string(s, is_valid_any_uri(s), f),
            XsdDatatypes::NmTokens(len, _) => list(s, is_valid_nmtoken, len),
            XsdDatatypes::IdRefs(len, _) | XsdDatatypes::Entities(len, _) => {
                list(s, is_valid_ncname, len)
            }
            XsdDatatypes::Byte(min_max, f) => sized(s, min_max, f),
            XsdDatatypes::Short(min_max, f) => sized(s, min_max, f),
            XsdDatatypes::Int(min_max, f) => sized(s, min_max, f),
            XsdDatatypes::Long(min_max, f) => sized(s, min_max, f),
            XsdDatatypes::UnsignedByte(min_max, f) => sized(s, min_max, f),
            XsdDatatypes::UnsignedShort(min_max, f) => sized(s, min_max, f),
            XsdDatatypes::UnsignedInt(min_max, f) => sized(s, min_max, f),
            XsdDatatypes::UnsignedLong(min_max, f) => sized(s, min_max, f),
            XsdDatatypes::Integer(min_max, f) => {
                unbounded(s, &[Less, Equal, Greater], min_max, f, Some)
            }
            XsdDatatypes::NonPositiveInteger(min_max, f) => {
                unbounded(s, &[Less, Equal], min_max, f, Some)
            }
            XsdDatatypes::NegativeInteger(min_max, f) => unbounded(s, &[Less], min_max, f, Some),
            XsdDatatypes::NonNegativeInteger(min_max, f) => {
                unbounded(s, &[Equal, Greater], min_max, f, |v| v.try_into().ok())
            }
            XsdDatatypes::PositiveInteger(min_max, f) => {
                unbounded(s, &[Greater], min_max, f, |v| v.try_into().ok())
            }
            XsdDatatypes::Decimal {
                min_max,
                pattern: _,
                fraction_digits,
                total_digits,
            } => {
                let (v, written_fraction_digits) = parse_decimal(s)?;
                min_max.check(&v)?;
                check_total_digits(s, *total_digits)?;
                if let Some(fd) = fraction_digits
                    && written_fraction_digits > usize::from(*fd)
                {
                    return Err(Violation::FractionDigits {
                        max: *fd,
                        actual: written_fraction_digits as u64,
                    });
                }
                Ok(XsdValue::Decimal(v))
            }
            XsdDatatypes::Float(min_max, _) => {
                let v: f32 = parse_float(s).ok_or(Violation::Lexical)?;
                min_max.check(&XsdFloat::new(v))?;
                Ok(XsdValue::Float(float_bits(v)))
            }
            XsdDatatypes::Double(min_max, _) => {
                let v: f64 = parse_float(s).ok_or(Violation::Lexical)?;
                min_max.check(&XsdDouble::new(v))?;
                Ok(XsdValue::Double(double_bits(v)))
            }
            XsdDatatypes::Boolean(_) => match s {
                "true" | "1" => Ok(XsdValue::Boolean(true)),
                "false" | "0" => Ok(XsdValue::Boolean(false)),
                _ => Err(Violation::Lexical),
            },
            XsdDatatypes::HexBinary(len, _) => {
                let bytes = parse_hex(s).ok_or(Violation::Lexical)?;
                len.check_count(bytes.len(), LengthUnit::Bytes)?;
                Ok(XsdValue::Binary(bytes))
            }
            XsdDatatypes::Base64Binary(len, _) => {
                let bytes = parse_base64(s).ok_or(Violation::Lexical)?;
                len.check_count(bytes.len(), LengthUnit::Bytes)?;
                Ok(XsdValue::Binary(bytes))
            }
            XsdDatatypes::Duration(min_max, _) => {
                let d = parse_duration(s)?;
                min_max.check(&d)?;
                Ok(XsdValue::Duration(Box::new(d)))
            }
            XsdDatatypes::Datetime(min_max, _) => instant(&DATETIME_RE, s, min_max),
            XsdDatatypes::Date(min_max, _) => instant(&DATE_RE, s, min_max),
            XsdDatatypes::Time(min_max, _) => instant(&TIME_RE, s, min_max),
            XsdDatatypes::GYearMonth(min_max, _) => instant(&GYEARMONTH_RE, s, min_max),
            XsdDatatypes::GYear(min_max, _) => instant(&GYEAR_RE, s, min_max),
            XsdDatatypes::GMonthDay(min_max, _) => instant(&GMONTHDAY_RE, s, min_max),
            XsdDatatypes::GDay(min_max, _) => instant(&GDAY_RE, s, min_max),
            XsdDatatypes::GMonth(min_max, _) => instant(&GMONTH_RE, s, min_max),
        }
    }
}

/// The prefix of the `QName` value `text`, if it is not declared
#[cfg(any(feature = "validator", feature = "exemplifier", test))]
pub(crate) fn undeclared_prefix<'a>(
    datatype: &XsdDatatypes,
    text: &'a str,
    lookup_ns: impl Fn(&str) -> Option<String>,
) -> Option<&'a str> {
    if !matches!(datatype, XsdDatatypes::QName(_)) {
        return None;
    }
    let (prefix, _) = parse_qname(text)?;
    prefix.filter(|prefix| lookup_ns(prefix).is_none())
}

/// Checks the totalDigits facet, if there is one, against a decimal or integer literal
fn check_total_digits(s: &str, total_digits: Option<u16>) -> Result<(), Violation<'static>> {
    match total_digits {
        Some(max) => {
            let actual = significant_digits(s);
            if actual > usize::from(max) {
                Err(Violation::TotalDigits { max, actual })
            } else {
                Ok(())
            }
        }
        None => Ok(()),
    }
}

fn is_name_start_char(c: char) -> bool {
    matches!(c,
        ':' | 'A'..='Z' | '_' | 'a'..='z'
        | '\u{C0}'..='\u{D6}' | '\u{D8}'..='\u{F6}' | '\u{F8}'..='\u{2FF}'
        | '\u{370}'..='\u{37D}' | '\u{37F}'..='\u{1FFF}'
        | '\u{200C}'..='\u{200D}' | '\u{2070}'..='\u{218F}'
        | '\u{2C00}'..='\u{2FEF}' | '\u{3001}'..='\u{D7FF}'
        | '\u{F900}'..='\u{FDCF}' | '\u{FDF0}'..='\u{FFFD}'
        | '\u{10000}'..='\u{EFFFF}'
    )
}

fn is_name_char(c: char) -> bool {
    is_name_start_char(c)
        || matches!(c, '-' | '.' | '0'..='9' | '\u{B7}' | '\u{0300}'..='\u{036F}' | '\u{203F}'..='\u{2040}')
}

fn is_valid_nmtoken(text: &str) -> bool {
    !text.is_empty() && text.chars().all(is_name_char)
}

fn is_valid_name(text: &str) -> bool {
    let mut chars = text.chars();
    match chars.next() {
        Some(c) if is_name_start_char(c) => chars.all(is_name_char),
        _ => false,
    }
}

fn is_valid_ncname(text: &str) -> bool {
    match crate::syntax::compact::nc_name(crate::syntax::compact::Span::from(text)) {
        Ok((rest, _name)) => rest.fragment().is_empty(),
        Err(_) => false,
    }
}

/// Split a QName into its optional prefix and local part, after collapsing surrounding
/// whitespace.  Returns `None` if the text is not lexically a QName.
fn parse_qname(text: &str) -> Option<(Option<&str>, &str)> {
    let text = trim_xml_whitespace(text);
    match text.split_once(':') {
        Some((prefix, local)) if is_valid_ncname(prefix) && is_valid_ncname(local) => {
            Some((Some(prefix), local))
        }
        Some(_) => None,
        None if is_valid_ncname(text) => Some((None, text)),
        None => None,
    }
}

/// Facets other than the range facets, for `integer` and the types derived from it
#[derive(PartialEq, Eq, Hash, Clone, Debug, Default)]
pub struct IntegerFacets {
    pattern: Option<PatternFacet>,
    total_digits: Option<u16>,
}

#[derive(PartialEq, Eq, Hash, Clone, Debug)]
pub struct StringFacets {
    len: LengthFacet,
    pattern: Option<PatternFacet>,
}
impl StringFacets {
    pub fn bounded(&self) -> bool {
        !matches!(self.len, LengthFacet::Unbounded)
    }

    pub fn min_len(&self) -> Option<usize> {
        match self.len {
            LengthFacet::Unbounded => None,
            LengthFacet::MinLength(min) => Some(min),
            LengthFacet::MaxLength(_) => None,
            LengthFacet::MinMaxLength(min, _) => Some(min),
            LengthFacet::Length(len) => Some(len),
        }
    }

    pub fn max_len(&self) -> Option<usize> {
        match self.len {
            LengthFacet::Unbounded => None,
            LengthFacet::MinLength(_) => None,
            LengthFacet::MaxLength(max) => Some(max),
            LengthFacet::MinMaxLength(_, max) => Some(max),
            LengthFacet::Length(len) => Some(len),
        }
    }
}

#[derive(Debug)]
pub enum XsdDatatypeError {
    Facet {
        type_name: &'static str,
        facet: FacetError,
    },
    UnsupportedDatatype {
        span: SourceSpan,
        name: String,
    },
    InvalidValueOfType {
        span: SourceSpan,
        type_name: &'static str,
    },
}
#[derive(Debug)]
pub enum FacetError {
    ConflictingFacet {
        span: SourceSpan,
        other: SourceSpan,
        msg: String,
    },
    InvalidInt(SourceSpan, String),
    InvalidFloat(SourceSpan, String),
    InvalidPattern(SourceSpan, regex::Error),
    InvalidFacet(SourceSpan, String),
    /// A facet value that is not a value of the type it restricts
    InvalidValue(SourceSpan, String),
}

impl fmt::Display for XsdDatatypeError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            XsdDatatypeError::Facet { type_name, facet } => match facet {
                FacetError::ConflictingFacet { msg, .. } => {
                    write!(f, "Conflicting facets for {type_name} type: {msg}")
                }
                _ => write!(f, "Problematic facet for {type_name} type: {facet}"),
            },
            XsdDatatypeError::UnsupportedDatatype { name, .. } => write!(
                f,
                "Unsupported datatype {name:?} for XML Schema datatype library"
            ),
            XsdDatatypeError::InvalidValueOfType { type_name, .. } => {
                write!(f, "Invalid value of type {type_name:?}")
            }
        }
    }
}

impl fmt::Display for FacetError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            FacetError::ConflictingFacet { msg, .. } => f.write_str(msg),
            FacetError::InvalidInt(_, msg) => write!(f, "Invalid integer value: {msg}"),
            FacetError::InvalidFloat(_, msg) => write!(f, "Invalid floating-point value: {msg}"),
            FacetError::InvalidPattern(_, err) => write!(f, "Invalid pattern value: {err}"),
            FacetError::InvalidFacet(_, name) => write!(f, "Invalid facet for type: {name}"),
            FacetError::InvalidValue(_, msg) => write!(f, "Invalid facet value: {msg}"),
        }
    }
}

impl FacetError {
    fn conflicting(
        ctx: &Context,
        param: &types::Param,
        earlier: Option<&types::Param>,
        kind: ConflictKind,
    ) -> Self {
        let earlier = earlier.expect("a facet conflicts only with one already given");
        let name = param.name.to_string();
        let earlier_name = earlier.name.to_string();
        let msg = match kind {
            ConflictKind::Excludes if name == earlier_name => {
                format!("{name} may only be given once")
            }
            ConflictKind::Excludes => format!("{name} may not be given along with {earlier_name}"),
            ConflictKind::Empty => {
                let text = |p: &types::Param| {
                    collapse_xml_whitespace(&p.value.as_string_value()).into_owned()
                };
                format!(
                    "no value satisfies both {name} {:?} and {earlier_name} {:?}",
                    text(param),
                    text(earlier),
                )
            }
        };
        FacetError::ConflictingFacet {
            span: ctx.convert_span(&param.span),
            other: ctx.convert_span(&earlier.span),
            msg,
        }
    }
}

#[derive(PartialEq, Eq, Hash, Clone, Copy, Debug)]
pub enum LengthFacet {
    Unbounded,
    MinLength(usize),
    MaxLength(usize),
    MinMaxLength(usize, usize),
    Length(usize),
}
impl LengthFacet {
    /// The least length, and the greatest if there is one
    pub(crate) fn range(&self) -> (usize, Option<usize>) {
        match *self {
            LengthFacet::Unbounded => (0, None),
            LengthFacet::MinLength(min) => (min, None),
            LengthFacet::MaxLength(max) => (0, Some(max)),
            LengthFacet::MinMaxLength(min, max) => (min, Some(max)),
            LengthFacet::Length(len) => (len, Some(len)),
        }
    }

    /// Checks the length of a string, in characters
    fn check(&self, value: &str) -> Result<(), Violation<'static>> {
        if let LengthFacet::Unbounded = self {
            return Ok(());
        }
        self.check_count(value.chars().count(), LengthUnit::Characters)
    }

    /// Checks a length in whatever unit the datatype measures it in.
    fn check_count(&self, actual: usize, unit: LengthUnit) -> Result<(), Violation<'static>> {
        let valid = match self {
            LengthFacet::Unbounded => true,
            LengthFacet::MinLength(min) => *min <= actual,
            LengthFacet::MaxLength(max) => actual <= *max,
            LengthFacet::MinMaxLength(min, max) => *min <= actual && actual <= *max,
            LengthFacet::Length(len) => actual == *len,
        };
        if valid {
            Ok(())
        } else {
            Err(Violation::Length {
                facet: *self,
                unit,
                actual,
            })
        }
    }

    fn merge(&mut self, other: LengthFacet) -> Result<(), Conflict> {
        *self = match (*self, other) {
            (LengthFacet::Unbounded, other) => other,
            (_, LengthFacet::Unbounded | LengthFacet::MinMaxLength(_, _)) => unreachable!(),
            (LengthFacet::Length(_), _) => return Err(Conflict::excludes(Slot::Length)),
            (LengthFacet::MaxLength(_), LengthFacet::Length(_)) => {
                return Err(Conflict::excludes(Slot::Max));
            }
            (_, LengthFacet::Length(_)) => return Err(Conflict::excludes(Slot::Min)),
            (LengthFacet::MinLength(_), LengthFacet::MinLength(_))
            | (LengthFacet::MinMaxLength(_, _), LengthFacet::MinLength(_)) => {
                return Err(Conflict::excludes(Slot::Min));
            }
            (LengthFacet::MaxLength(_), LengthFacet::MaxLength(_))
            | (LengthFacet::MinMaxLength(_, _), LengthFacet::MaxLength(_)) => {
                return Err(Conflict::excludes(Slot::Max));
            }
            (LengthFacet::MinLength(min), LengthFacet::MaxLength(max)) => {
                if min > max {
                    return Err(Conflict::empty(Slot::Min));
                }
                LengthFacet::MinMaxLength(min, max)
            }
            (LengthFacet::MaxLength(max), LengthFacet::MinLength(min)) => {
                if min > max {
                    return Err(Conflict::empty(Slot::Max));
                }
                LengthFacet::MinMaxLength(min, max)
            }
        };
        Ok(())
    }
}

#[derive(Debug)]
struct Conflict {
    with: Slot,
    kind: ConflictKind,
}
impl Conflict {
    fn excludes(with: Slot) -> Self {
        Conflict {
            with,
            kind: ConflictKind::Excludes,
        }
    }
    fn empty(with: Slot) -> Self {
        Conflict {
            with,
            kind: ConflictKind::Empty,
        }
    }
}

#[derive(Debug, Clone, Copy)]
enum Slot {
    Min,
    Max,
    Length,
}

#[derive(Debug, Clone, Copy)]
enum ConflictKind {
    Excludes,
    Empty,
}

struct LengthBuilder<'a> {
    facet: LengthFacet,
    min_param: Option<&'a types::Param>,
    max_param: Option<&'a types::Param>,
    length_param: Option<&'a types::Param>,
}
impl Default for LengthBuilder<'_> {
    fn default() -> Self {
        LengthBuilder {
            facet: LengthFacet::Unbounded,
            min_param: None,
            max_param: None,
            length_param: None,
        }
    }
}
impl<'a> LengthBuilder<'a> {
    fn merge(
        &mut self,
        ctx: &Context,
        param: &'a types::Param,
        facet: fn(usize) -> LengthFacet,
    ) -> Result<(), FacetError> {
        let facet = facet(Compiler::usize(ctx, param)?);
        if let Err(conflict) = self.facet.merge(facet) {
            let earlier = match conflict.with {
                Slot::Min => self.min_param,
                Slot::Max => self.max_param,
                Slot::Length => self.length_param,
            };
            return Err(FacetError::conflicting(ctx, param, earlier, conflict.kind));
        }
        let slot = match facet {
            LengthFacet::MinLength(_) => &mut self.min_param,
            LengthFacet::MaxLength(_) => &mut self.max_param,
            LengthFacet::Length(_) => &mut self.length_param,
            LengthFacet::Unbounded | LengthFacet::MinMaxLength(_, _) => unreachable!(),
        };
        *slot = Some(param);
        Ok(())
    }

    fn finish(self) -> LengthFacet {
        self.facet
    }
}

#[derive(PartialEq, Eq, Hash, Clone, Debug)]
enum Min<T: PartialOrd> {
    Unbounded,
    Inclusive(T),
    Exclusive(T),
}
impl<T: PartialOrd> Min<T> {
    fn is_valid(&self, v: &T) -> bool {
        match self {
            Min::Unbounded => true,
            Min::Inclusive(min) => min <= v,
            Min::Exclusive(min) => min < v,
        }
    }
}
#[derive(PartialEq, Eq, Hash, Clone, Debug)]
enum Max<T: PartialOrd> {
    Unbounded,
    Inclusive(T),
    Exclusive(T),
}
impl<T: PartialOrd> Max<T> {
    fn is_valid(&self, v: &T) -> bool {
        match self {
            Max::Unbounded => true,
            Max::Inclusive(max) => v <= max,
            Max::Exclusive(max) => v < max,
        }
    }
}
/// The facets that bound a value, which [`BoundsBuilder::set`] sets
const BOUND_FACETS: [&str; 4] = [
    "minInclusive",
    "minExclusive",
    "maxInclusive",
    "maxExclusive",
];

#[derive(PartialEq, Eq, Hash, Clone, Debug)]
pub struct MinMaxFacet<T: PartialOrd> {
    min: Min<T>,
    max: Max<T>,
    /// The bounds as written in the schema, for diagnostics, with whitespace collapsed as it is
    /// for every ordered datatype
    min_text: Option<Box<str>>,
    max_text: Option<Box<str>>,
}
impl<T: PartialOrd> Default for MinMaxFacet<T> {
    fn default() -> Self {
        MinMaxFacet {
            min: Min::Unbounded,
            max: Max::Unbounded,
            min_text: None,
            max_text: None,
        }
    }
}

struct BoundsBuilder<'a, T: PartialOrd> {
    facet: MinMaxFacet<T>,
    min_param: Option<&'a types::Param>,
    max_param: Option<&'a types::Param>,
}
impl<T: PartialOrd> Default for BoundsBuilder<'_, T> {
    fn default() -> Self {
        BoundsBuilder {
            facet: MinMaxFacet::default(),
            min_param: None,
            max_param: None,
        }
    }
}
impl<'a, T: PartialOrd> BoundsBuilder<'a, T> {
    fn set(&mut self, ctx: &Context, param: &'a types::Param, val: T) -> Result<(), FacetError> {
        let name = param.name.to_string();
        let min = name.starts_with("min");
        let inclusive = name.ends_with("Inclusive");
        let result = if min {
            self.facet.set_min(val, inclusive)
        } else {
            self.facet.set_max(val, inclusive)
        };
        if let Err(conflict) = result {
            let earlier = match conflict.with {
                Slot::Min => self.min_param,
                Slot::Max => self.max_param,
                Slot::Length => None,
            };
            return Err(FacetError::conflicting(ctx, param, earlier, conflict.kind));
        }
        let text = Some(collapse_xml_whitespace(&param.value.as_string_value()).into());
        if min {
            self.min_param = Some(param);
            self.facet.min_text = text;
        } else {
            self.max_param = Some(param);
            self.facet.max_text = text;
        }
        Ok(())
    }

    fn finish(self) -> MinMaxFacet<T> {
        self.facet
    }
}

impl<T> MinMaxFacet<T>
where
    T: PartialOrd + Copy + std::ops::Add<Output = T> + From<u8>,
{
    // return the min inclusive value
    pub fn min(&self) -> Option<T> {
        match &self.min {
            Min::Unbounded => None,
            Min::Inclusive(min) => Some(*min),
            Min::Exclusive(min) => Some(*min + T::from(1)),
        }
    }
}

impl<T> MinMaxFacet<T>
where
    T: PartialOrd + Copy + std::ops::Sub<Output = T> + From<u8>,
{
    // return the max inclusive value
    pub fn max(&self) -> Option<T> {
        match &self.max {
            Max::Unbounded => None,
            Max::Inclusive(max) => Some(*max),
            Max::Exclusive(max) => Some(*max - T::from(1)),
        }
    }
}

impl<T> MinMaxFacet<T>
where
    T: PartialOrd + Clone + std::ops::Add<Output = T> + From<u8>,
{
    /// Return the min inclusive value (for types that implement Clone but not Copy)
    pub fn min_cloned(&self) -> Option<T> {
        match &self.min {
            Min::Unbounded => None,
            Min::Inclusive(min) => Some(min.clone()),
            Min::Exclusive(min) => Some(min.clone() + T::from(1)),
        }
    }
}

impl<T> MinMaxFacet<T>
where
    T: PartialOrd + Clone + std::ops::Sub<Output = T> + From<u8>,
{
    /// Return the max inclusive value (for types that implement Clone but not Copy)
    pub fn max_cloned(&self) -> Option<T> {
        match &self.max {
            Max::Unbounded => None,
            Max::Inclusive(max) => Some(max.clone()),
            Max::Exclusive(max) => Some(max.clone() - T::from(1)),
        }
    }
}

impl<T> MinMaxFacet<T>
where
    T: PartialOrd,
{
    pub fn bounded(&self) -> bool {
        !matches!((&self.min, &self.max), (Min::Unbounded, Max::Unbounded))
    }

    #[cfg(feature = "exemplifier")]
    fn bounds_text(&self) -> (Option<&str>, Option<&str>) {
        (self.min_text.as_deref(), self.max_text.as_deref())
    }

    /// The bounds as written, if they are valid but leave no value between them
    fn empty_bounds(&self) -> Option<EmptyBounds<'_>>
    where
        T: BoundValue,
    {
        let (min, max) = match (&self.min, &self.max) {
            (Min::Exclusive(min), Max::Exclusive(max))
                if min.partial_cmp(max) == Some(std::cmp::Ordering::Equal)
                    || min.is_successor(max) =>
            {
                (self.min_bound(), self.max_bound())
            }
            (Min::Exclusive(v), _) if v.is_nan() => (self.min_bound(), None),
            (_, Max::Exclusive(v)) if v.is_nan() => (None, self.max_bound()),
            (
                Min::Inclusive(min) | Min::Exclusive(min),
                Max::Inclusive(max) | Max::Exclusive(max),
            ) if min.is_nan() != max.is_nan() => (self.min_bound(), self.max_bound()),
            _ => return None,
        };
        Some(EmptyBounds { min, max })
    }
    fn min_bound(&self) -> Option<(&'static str, &str)> {
        let name = match self.min {
            Min::Unbounded => return None,
            Min::Inclusive(_) => "minInclusive",
            Min::Exclusive(_) => "minExclusive",
        };
        Some((name, self.min_text.as_deref()?))
    }

    fn max_bound(&self) -> Option<(&'static str, &str)> {
        let name = match self.max {
            Max::Unbounded => return None,
            Max::Inclusive(_) => "maxInclusive",
            Max::Exclusive(_) => "maxExclusive",
        };
        Some((name, self.max_text.as_deref()?))
    }

    fn set_min(&mut self, val: T, inclusive: bool) -> Result<(), Conflict> {
        if !matches!(self.min, Min::Unbounded) {
            return Err(Conflict::excludes(Slot::Min));
        }
        let empty = match &self.max {
            Max::Unbounded => false,
            Max::Inclusive(max) if inclusive => val > *max,
            Max::Exclusive(max) if !inclusive => val > *max,
            Max::Inclusive(max) | Max::Exclusive(max) => val >= *max,
        };
        if empty {
            return Err(Conflict::empty(Slot::Max));
        }
        self.min = if inclusive {
            Min::Inclusive(val)
        } else {
            Min::Exclusive(val)
        };
        Ok(())
    }

    fn set_max(&mut self, val: T, inclusive: bool) -> Result<(), Conflict> {
        if !matches!(self.max, Max::Unbounded) {
            return Err(Conflict::excludes(Slot::Max));
        }
        let empty = match &self.min {
            Min::Unbounded => false,
            Min::Inclusive(min) if inclusive => *min > val,
            Min::Exclusive(min) if !inclusive => *min > val,
            Min::Inclusive(min) | Min::Exclusive(min) => *min >= val,
        };
        if empty {
            return Err(Conflict::empty(Slot::Min));
        }
        self.max = if inclusive {
            Max::Inclusive(val)
        } else {
            Max::Exclusive(val)
        };
        Ok(())
    }

    fn check(&self, v: &T) -> Result<(), Violation<'_>> {
        match self.violated(v) {
            Some(min) => Err(self.violation(min)),
            None => Ok(()),
        }
    }

    /// Which bound `v` is outside, if either: `Some(true)` for the lower bound
    fn violated(&self, v: &T) -> Option<bool> {
        if !self.min.is_valid(v) {
            Some(true)
        } else if !self.max.is_valid(v) {
            Some(false)
        } else {
            None
        }
    }

    /// That a value is outside the lower bound if `min`, otherwise the upper bound, which must
    /// not be unbounded
    fn violation(&self, min: bool) -> Violation<'_> {
        let (text, inclusive) = if min {
            (&self.min_text, matches!(self.min, Min::Inclusive(_)))
        } else {
            (&self.max_text, matches!(self.max, Max::Inclusive(_)))
        };
        Violation::Range {
            min,
            bound: text.as_deref().expect("a violated bound is set"),
            inclusive,
        }
    }
}

#[derive(Clone)]
pub struct PatternFacet {
    /// As written in the schema
    xsd: String,
    /// Shared because datatypes are cloned when interned
    hir: Arc<Hir>,
    span: SourceSpan,
}
impl PartialEq for PatternFacet {
    fn eq(&self, other: &Self) -> bool {
        self.xsd == other.xsd
    }
}
impl Eq for PatternFacet {}
impl std::hash::Hash for PatternFacet {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.xsd.hash(state)
    }
}
impl fmt::Debug for PatternFacet {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> Result<(), fmt::Error> {
        f.debug_tuple("PatternFacet").field(&self.xsd).finish()
    }
}
impl PatternFacet {
    /// The syntax is already known to be valid, but the regex can still be too large.
    ///
    /// The result only supports `is_match`.
    pub(crate) fn compile(&self) -> Result<Regex, regex::Error> {
        // These would only slow down building the regex. `dfa` is off unless another crate enables
        // that feature of `regex-automata`.
        let config = meta::Config::new()
            .which_captures(WhichCaptures::None)
            .onepass(false)
            .dfa(false);
        meta::Builder::new()
            .configure(config)
            .build_from_hir(&self.hir)
            .map_err(|e| match e.size_limit() {
                Some(limit) => regex::Error::CompiledTooBig(limit),
                None => regex::Error::Syntax(e.to_string()),
            })
    }

    pub fn span(&self) -> SourceSpan {
        self.span
    }

    pub(crate) fn hir(&self) -> &Hir {
        &self.hir
    }
}

#[derive(Default)]
pub(crate) struct Compiler;
impl super::DatatypeCompiler for Compiler {
    type DT = XsdDatatypes;
    type DTValue = XsdDatatypeValues;
    type Error = XsdDatatypeError;

    fn datatype_value(
        &self,
        ctx: &Context,
        datatype_name: &types::DatatypeName,
        value: &str,
        ns: Option<&str>,
        ns_bindings: &[(String, String)],
    ) -> Result<Self::DTValue, Self::Error> {
        match datatype_name {
            DatatypeName::CName(types::QName(_namespace_uri, name)) => {
                self.compile_value(ctx, &name.0, &name.1, value, ns, ns_bindings)
            }
            DatatypeName::NamespacedName(_) => {
                unimplemented!()
            }
            _ => panic!("Unexpected {datatype_name:?}"),
        }
    }

    fn datatype_name(
        &self,
        ctx: &Context,
        datatype_name: &types::DatatypeName,
        params: &[types::Param],
    ) -> Result<Self::DT, Self::Error> {
        match datatype_name {
            types::DatatypeName::CName(types::QName(_namespace_uri, name)) => {
                self.compile(ctx, &name.0, &name.1, params)
            }
            _ => panic!("Unexpected {datatype_name:?}"),
        }
    }
}

impl Compiler {
    fn compile(
        &self,
        ctx: &Context,
        span: &types::Span,
        name: &str,
        params: &[types::Param],
    ) -> Result<XsdDatatypes, XsdDatatypeError> {
        match name {
            "normalizedString" => {
                self.normalized_string(ctx, params)
                    .map_err(|facet| XsdDatatypeError::Facet {
                        type_name: "normalizedString",
                        facet,
                    })
            }
            "string" => self
                .string(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "string",
                    facet,
                }),
            "byte" => self
                .byte(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "byte",
                    facet,
                }),
            "short" => self
                .short(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "short",
                    facet,
                }),
            "unsignedByte" => {
                self.unsigned_byte(ctx, params)
                    .map_err(|facet| XsdDatatypeError::Facet {
                        type_name: "unsignedByte",
                        facet,
                    })
            }
            "unsignedShort" => {
                self.unsigned_short(ctx, params)
                    .map_err(|facet| XsdDatatypeError::Facet {
                        type_name: "unsignedShort",
                        facet,
                    })
            }
            "long" => self
                .long(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "long",
                    facet,
                }),
            "int" => self
                .int(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "int",
                    facet,
                }),
            "integer" => self
                .integer(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "integer",
                    facet,
                }),
            "positiveInteger" => {
                self.positive_integer(ctx, params)
                    .map_err(|facet| XsdDatatypeError::Facet {
                        type_name: "positiveInteger",
                        facet,
                    })
            }
            "nonNegativeInteger" => {
                self.non_negative_integer(ctx, params)
                    .map_err(|facet| XsdDatatypeError::Facet {
                        type_name: "nonNegativeInteger",
                        facet,
                    })
            }
            "nonPositiveInteger" => {
                self.non_positive_integer(ctx, params)
                    .map_err(|facet| XsdDatatypeError::Facet {
                        type_name: "nonPositiveInteger",
                        facet,
                    })
            }
            "negativeInteger" => {
                self.negative_integer(ctx, params)
                    .map_err(|facet| XsdDatatypeError::Facet {
                        type_name: "negativeInteger",
                        facet,
                    })
            }
            "decimal" => self
                .decimal(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "decimal",
                    facet,
                }),
            "float" => self
                .float(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "float",
                    facet,
                }),
            "double" => self
                .double(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "double",
                    facet,
                }),
            "NMTOKENS" => self
                .nmtokens(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "NMTOKENS",
                    facet,
                }),
            "NMTOKEN" => self
                .nmtoken(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "NMTOKEN",
                    facet,
                }),
            "NCName" => self
                .ncname(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "NCName",
                    facet,
                }),
            "QName" => self
                .qname(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "QName",
                    facet,
                }),
            "Name" => self
                .name(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "Name",
                    facet,
                }),
            "token" => self
                .token(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "token",
                    facet,
                }),
            "duration" => self
                .duration(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "duration",
                    facet,
                }),
            "date" => self
                .date(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "date",
                    facet,
                }),
            "dateTime" => self
                .datetime(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "dateTime",
                    facet,
                }),
            "anyURI" => self
                .any_uri(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "anyURI",
                    facet,
                }),
            "language" => self
                .language(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "language",
                    facet,
                }),
            "boolean" => self
                .boolean(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "boolean",
                    facet,
                }),
            "unsignedInt" => {
                self.unsigned_int(ctx, params)
                    .map_err(|facet| XsdDatatypeError::Facet {
                        type_name: "unsignedInt",
                        facet,
                    })
            }
            "ID" => self
                .id(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "ID",
                    facet,
                }),
            "IDREF" => self
                .idref(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "IDREF",
                    facet,
                }),
            "unsignedLong" => {
                self.unsigned_long(ctx, params)
                    .map_err(|facet| XsdDatatypeError::Facet {
                        type_name: "unsignedLong",
                        facet,
                    })
            }
            "time" => self
                .time(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "time",
                    facet,
                }),
            "gYearMonth" => self
                .gyearmonth(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "gYearMonth",
                    facet,
                }),
            "gYear" => self
                .gyear(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "gYear",
                    facet,
                }),
            "gMonthDay" => self
                .gmonthday(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "gMonthDay",
                    facet,
                }),
            "gDay" => self
                .gday(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "gDay",
                    facet,
                }),
            "gMonth" => self
                .gmonth(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "gMonth",
                    facet,
                }),
            "hexBinary" => self
                .hex_binary(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "hexBinary",
                    facet,
                }),
            "base64Binary" => {
                self.base64_binary(ctx, params)
                    .map_err(|facet| XsdDatatypeError::Facet {
                        type_name: "base64Binary",
                        facet,
                    })
            }
            "IDREFS" => self
                .idrefs(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "IDREFS",
                    facet,
                }),
            "ENTITY" => self
                .entity(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "ENTITY",
                    facet,
                }),
            "ENTITIES" => self
                .entities(ctx, params)
                .map_err(|facet| XsdDatatypeError::Facet {
                    type_name: "ENTITIES",
                    facet,
                }),
            _ => Err(XsdDatatypeError::UnsupportedDatatype {
                span: ctx.convert_span(span),
                name: name.to_string(),
            }),
        }
    }

    fn compile_value(
        &self,
        ctx: &Context,
        span: &types::Span,
        name: &str,
        value: &str,
        ns: Option<&str>,
        ns_bindings: &[(String, String)],
    ) -> Result<XsdDatatypeValues, XsdDatatypeError> {
        match name {
            "QName" => {
                // Use the ns attribute from <value> if present, otherwise fall back to context
                let default_ns = ns.unwrap_or(ctx.default_namespace_uri()).to_string();
                let qname = QNameVal::resolve(value, &default_ns, |prefix| {
                    // First check ns_bindings from the schema element (XML syntax),
                    // then fall back to context namespace declarations (compact syntax)
                    ns_bindings
                        .iter()
                        .find(|(p, _)| p == prefix)
                        .map(|(_, uri)| uri.clone())
                        .or_else(|| {
                            ctx.namespace_uri_for_prefix_str(prefix)
                                .map(|s| s.to_string())
                        })
                })
                .ok_or(XsdDatatypeError::InvalidValueOfType {
                    span: ctx.convert_span(span),
                    type_name: "QName",
                })?;
                Ok(XsdDatatypeValues::QName(qname))
            }
            _ => {
                let datatype = self.compile(ctx, span, name, &[])?;
                let parsed = datatype.parse_value(value).map_err(|_| {
                    XsdDatatypeError::InvalidValueOfType {
                        span: ctx.convert_span(span),
                        type_name: datatype.name(),
                    }
                })?;
                Ok(XsdDatatypeValues::Typed(Box::new(TypedValue {
                    datatype,
                    lexical: value.to_string(),
                    value: parsed.into_owned(),
                })))
            }
        }
    }

    fn normalized_string(
        &self,
        ctx: &Context,
        params: &[types::Param],
    ) -> Result<XsdDatatypes, FacetError> {
        let mut len = LengthBuilder::default();
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                "length" => len.merge(ctx, param, LengthFacet::Length)?,
                "minLength" => len.merge(ctx, param, LengthFacet::MinLength)?,
                "maxLength" => len.merge(ctx, param, LengthFacet::MaxLength)?,
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::NormalizedString(StringFacets {
            len: len.finish(),
            pattern,
        }))
    }

    fn string(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let mut len = LengthBuilder::default();
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                "length" => len.merge(ctx, param, LengthFacet::Length)?,
                "minLength" => len.merge(ctx, param, LengthFacet::MinLength)?,
                "maxLength" => len.merge(ctx, param, LengthFacet::MaxLength)?,
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::String(StringFacets {
            len: len.finish(),
            pattern,
        }))
    }

    fn short(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let (min_max, facets) =
            self.integer_type(ctx, params, |param| self.integer_facet(ctx, param, "short"))?;
        Ok(XsdDatatypes::Short(min_max, facets))
    }

    fn unsigned_short(
        &self,
        ctx: &Context,
        params: &[types::Param],
    ) -> Result<XsdDatatypes, FacetError> {
        let (min_max, facets) = self.integer_type(ctx, params, |param| {
            self.integer_facet(ctx, param, "unsignedShort")
        })?;
        Ok(XsdDatatypes::UnsignedShort(min_max, facets))
    }

    fn long(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let (min_max, facets) =
            self.integer_type(ctx, params, |param| self.integer_facet(ctx, param, "long"))?;
        Ok(XsdDatatypes::Long(min_max, facets))
    }

    fn int(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let (min_max, facets) =
            self.integer_type(ctx, params, |param| self.integer_facet(ctx, param, "int"))?;
        Ok(XsdDatatypes::Int(min_max, facets))
    }
    fn integer(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let (min_max, facets) = self.integer_type(ctx, params, |param| {
            self.bigint_facet(ctx, param, "integer")
        })?;
        Ok(XsdDatatypes::Integer(min_max, facets))
    }

    fn positive_integer(
        &self,
        ctx: &Context,
        params: &[types::Param],
    ) -> Result<XsdDatatypes, FacetError> {
        let (min_max, facets) = self.integer_type(ctx, params, |param| {
            self.integer_facet(ctx, param, "positiveInteger")
        })?;
        Ok(XsdDatatypes::PositiveInteger(min_max, facets))
    }

    /// Facets common to `integer` and the types derived from it.  `bound` parses the value of a
    /// range facet.
    fn integer_type<T: PartialOrd>(
        &self,
        ctx: &Context,
        params: &[types::Param],
        bound: impl Fn(&types::Param) -> Result<T, FacetError>,
    ) -> Result<(MinMaxFacet<T>, IntegerFacets), FacetError> {
        let mut min_max = BoundsBuilder::default();
        let mut facets = IntegerFacets::default();

        for param in params {
            match &param.name.to_string()[..] {
                name if BOUND_FACETS.contains(&name) => min_max.set(ctx, param, bound(param)?)?,
                "pattern" => facets.pattern = Some(self.pattern(ctx, param)?),
                "totalDigits" => facets.total_digits = Some(Self::total_digits(ctx, param)?),
                // `integer` fixes fractionDigits at 0, so only that value may be given
                "fractionDigits" => {
                    if Self::u16(ctx, param)? != 0 {
                        return Err(FacetError::InvalidValue(
                            ctx.convert_span(&param.span),
                            "fractionDigits is fixed at 0 for integer types".to_string(),
                        ));
                    }
                }
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok((min_max.finish(), facets))
    }

    fn decimal(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let mut min_max = BoundsBuilder::default();
        let mut pattern = None;
        let mut fraction_digits = None;
        let mut total_digits = None;

        for param in params {
            match &param.name.to_string()[..] {
                name if BOUND_FACETS.contains(&name) => {
                    min_max.set(ctx, param, self.decimal_facet(ctx, param, "decimal")?)?
                }
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                "fractionDigits" => fraction_digits = Some(Self::u16(ctx, param)?),
                "totalDigits" => total_digits = Some(Self::total_digits(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::Decimal {
            min_max: min_max.finish(),
            pattern,
            fraction_digits,
            total_digits,
        })
    }
    fn double(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let mut min_max = BoundsBuilder::default();
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                name if BOUND_FACETS.contains(&name) => {
                    min_max.set(ctx, param, self.float_facet(ctx, param, "double")?)?
                }
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::Double(min_max.finish(), pattern))
    }

    fn nmtokens(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let mut len = LengthBuilder::default();
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                "length" => len.merge(ctx, param, LengthFacet::Length)?,
                "minLength" => len.merge(ctx, param, LengthFacet::MinLength)?,
                "maxLength" => len.merge(ctx, param, LengthFacet::MaxLength)?,
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::NmTokens(len.finish(), pattern))
    }

    fn nmtoken(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let mut len = LengthBuilder::default();
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                "length" => len.merge(ctx, param, LengthFacet::Length)?,
                "minLength" => len.merge(ctx, param, LengthFacet::MinLength)?,
                "maxLength" => len.merge(ctx, param, LengthFacet::MaxLength)?,
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::NmToken(StringFacets {
            len: len.finish(),
            pattern,
        }))
    }

    fn ncname(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let mut len = LengthBuilder::default();
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                "length" => len.merge(ctx, param, LengthFacet::Length)?,
                "minLength" => len.merge(ctx, param, LengthFacet::MinLength)?,
                "maxLength" => len.merge(ctx, param, LengthFacet::MaxLength)?,
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::NcName(StringFacets {
            len: len.finish(),
            pattern,
        }))
    }

    fn qname(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let mut len = LengthBuilder::default();
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                "length" => len.merge(ctx, param, LengthFacet::Length)?,
                "minLength" => len.merge(ctx, param, LengthFacet::MinLength)?,
                "maxLength" => len.merge(ctx, param, LengthFacet::MaxLength)?,
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::QName(StringFacets {
            len: len.finish(),
            pattern,
        }))
    }

    fn token(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let mut len = LengthBuilder::default();
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                "length" => len.merge(ctx, param, LengthFacet::Length)?,
                "minLength" => len.merge(ctx, param, LengthFacet::MinLength)?,
                "maxLength" => len.merge(ctx, param, LengthFacet::MaxLength)?,
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::Token(StringFacets {
            len: len.finish(),
            pattern,
        }))
    }

    fn duration(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let (min_max, pattern) = self.ordered_facets(ctx, params, "duration", |v| match v {
            XsdValue::Duration(d) => Some(*d),
            _ => None,
        })?;
        Ok(XsdDatatypes::Duration(Box::new(min_max), pattern))
    }

    fn date(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        self.instant_type(ctx, params, "date", XsdDatatypes::Date)
    }

    fn datetime(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        self.instant_type(ctx, params, "dateTime", XsdDatatypes::Datetime)
    }

    /// One of the date and time types, which all have the same facets
    fn instant_type(
        &self,
        ctx: &Context,
        params: &[types::Param],
        type_name: &str,
        make: fn(MinMaxFacet<Instant<'static>>, Option<PatternFacet>) -> XsdDatatypes,
    ) -> Result<XsdDatatypes, FacetError> {
        let (min_max, pattern) = self.ordered_facets(ctx, params, type_name, |v| match v {
            XsdValue::Instant(i) => Some(i.into_owned()),
            _ => None,
        })?;
        Ok(make(min_max, pattern))
    }

    /// The four bounds facets and `pattern`, which are all that the date, time and duration
    /// types allow. `bound` extracts a bound from a value of the type.
    fn ordered_facets<T: PartialOrd>(
        &self,
        ctx: &Context,
        params: &[types::Param],
        type_name: &str,
        bound: impl Fn(XsdValue<'_>) -> Option<T>,
    ) -> Result<(MinMaxFacet<T>, Option<PatternFacet>), FacetError> {
        let mut min_max = BoundsBuilder::default();
        let mut pattern = None;
        for param in params {
            let value = || self.facet_value(ctx, param, type_name, &bound);
            match &param.name.to_string()[..] {
                name if BOUND_FACETS.contains(&name) => min_max.set(ctx, param, value()?)?,
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }
        Ok((min_max.finish(), pattern))
    }

    fn any_uri(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let mut len = LengthBuilder::default();
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                "length" => len.merge(ctx, param, LengthFacet::Length)?,
                "minLength" => len.merge(ctx, param, LengthFacet::MinLength)?,
                "maxLength" => len.merge(ctx, param, LengthFacet::MaxLength)?,
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::AnyURI(StringFacets {
            len: len.finish(),
            pattern,
        }))
    }

    fn language(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let mut len = LengthBuilder::default();
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                "length" => len.merge(ctx, param, LengthFacet::Length)?,
                "minLength" => len.merge(ctx, param, LengthFacet::MinLength)?,
                "maxLength" => len.merge(ctx, param, LengthFacet::MaxLength)?,
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::Language(StringFacets {
            len: len.finish(),
            pattern,
        }))
    }

    fn boolean(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::Boolean(pattern))
    }

    fn unsigned_int(
        &self,
        ctx: &Context,
        params: &[types::Param],
    ) -> Result<XsdDatatypes, FacetError> {
        let (min_max, facets) = self.integer_type(ctx, params, |param| {
            self.integer_facet(ctx, param, "unsignedInt")
        })?;
        Ok(XsdDatatypes::UnsignedInt(min_max, facets))
    }

    fn unsigned_long(
        &self,
        ctx: &Context,
        params: &[types::Param],
    ) -> Result<XsdDatatypes, FacetError> {
        let (min_max, facets) = self.integer_type(ctx, params, |param| {
            self.integer_facet(ctx, param, "unsignedLong")
        })?;
        Ok(XsdDatatypes::UnsignedLong(min_max, facets))
    }

    fn id(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let mut len = LengthBuilder::default();
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                "length" => len.merge(ctx, param, LengthFacet::Length)?,
                "minLength" => len.merge(ctx, param, LengthFacet::MinLength)?,
                "maxLength" => len.merge(ctx, param, LengthFacet::MaxLength)?,
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::Id(StringFacets {
            len: len.finish(),
            pattern,
        }))
    }

    fn idref(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let mut len = LengthBuilder::default();
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                "length" => len.merge(ctx, param, LengthFacet::Length)?,
                "minLength" => len.merge(ctx, param, LengthFacet::MinLength)?,
                "maxLength" => len.merge(ctx, param, LengthFacet::MaxLength)?,
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::IdRef(StringFacets {
            len: len.finish(),
            pattern,
        }))
    }

    fn byte(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let (min_max, facets) =
            self.integer_type(ctx, params, |param| self.integer_facet(ctx, param, "byte"))?;
        Ok(XsdDatatypes::Byte(min_max, facets))
    }

    fn unsigned_byte(
        &self,
        ctx: &Context,
        params: &[types::Param],
    ) -> Result<XsdDatatypes, FacetError> {
        let (min_max, facets) = self.integer_type(ctx, params, |param| {
            self.integer_facet(ctx, param, "unsignedByte")
        })?;
        Ok(XsdDatatypes::UnsignedByte(min_max, facets))
    }

    fn float(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let mut min_max = BoundsBuilder::default();
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                name if BOUND_FACETS.contains(&name) => {
                    min_max.set(ctx, param, self.float_facet(ctx, param, "float")?)?
                }
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::Float(min_max.finish(), pattern))
    }

    fn non_negative_integer(
        &self,
        ctx: &Context,
        params: &[types::Param],
    ) -> Result<XsdDatatypes, FacetError> {
        let (min_max, facets) = self.integer_type(ctx, params, |param| {
            self.integer_facet(ctx, param, "nonNegativeInteger")
        })?;
        Ok(XsdDatatypes::NonNegativeInteger(min_max, facets))
    }

    fn non_positive_integer(
        &self,
        ctx: &Context,
        params: &[types::Param],
    ) -> Result<XsdDatatypes, FacetError> {
        let (min_max, facets) = self.integer_type(ctx, params, |param| {
            self.bigint_facet(ctx, param, "nonPositiveInteger")
        })?;
        Ok(XsdDatatypes::NonPositiveInteger(min_max, facets))
    }

    fn negative_integer(
        &self,
        ctx: &Context,
        params: &[types::Param],
    ) -> Result<XsdDatatypes, FacetError> {
        let (min_max, facets) = self.integer_type(ctx, params, |param| {
            self.bigint_facet(ctx, param, "negativeInteger")
        })?;
        Ok(XsdDatatypes::NegativeInteger(min_max, facets))
    }

    fn time(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        self.instant_type(ctx, params, "time", XsdDatatypes::Time)
    }

    fn gyearmonth(
        &self,
        ctx: &Context,
        params: &[types::Param],
    ) -> Result<XsdDatatypes, FacetError> {
        self.instant_type(ctx, params, "gYearMonth", XsdDatatypes::GYearMonth)
    }

    fn gyear(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        self.instant_type(ctx, params, "gYear", XsdDatatypes::GYear)
    }

    fn gmonthday(
        &self,
        ctx: &Context,
        params: &[types::Param],
    ) -> Result<XsdDatatypes, FacetError> {
        self.instant_type(ctx, params, "gMonthDay", XsdDatatypes::GMonthDay)
    }

    fn gday(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        self.instant_type(ctx, params, "gDay", XsdDatatypes::GDay)
    }

    fn gmonth(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        self.instant_type(ctx, params, "gMonth", XsdDatatypes::GMonth)
    }

    fn hex_binary(
        &self,
        ctx: &Context,
        params: &[types::Param],
    ) -> Result<XsdDatatypes, FacetError> {
        let mut len = LengthBuilder::default();
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                "length" => len.merge(ctx, param, LengthFacet::Length)?,
                "minLength" => len.merge(ctx, param, LengthFacet::MinLength)?,
                "maxLength" => len.merge(ctx, param, LengthFacet::MaxLength)?,
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::HexBinary(len.finish(), pattern))
    }

    fn base64_binary(
        &self,
        ctx: &Context,
        params: &[types::Param],
    ) -> Result<XsdDatatypes, FacetError> {
        let mut len = LengthBuilder::default();
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                "length" => len.merge(ctx, param, LengthFacet::Length)?,
                "minLength" => len.merge(ctx, param, LengthFacet::MinLength)?,
                "maxLength" => len.merge(ctx, param, LengthFacet::MaxLength)?,
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::Base64Binary(len.finish(), pattern))
    }

    fn name(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let mut len = LengthBuilder::default();
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                "length" => len.merge(ctx, param, LengthFacet::Length)?,
                "minLength" => len.merge(ctx, param, LengthFacet::MinLength)?,
                "maxLength" => len.merge(ctx, param, LengthFacet::MaxLength)?,
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::Name(StringFacets {
            len: len.finish(),
            pattern,
        }))
    }

    fn idrefs(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let mut len = LengthBuilder::default();
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                "length" => len.merge(ctx, param, LengthFacet::Length)?,
                "minLength" => len.merge(ctx, param, LengthFacet::MinLength)?,
                "maxLength" => len.merge(ctx, param, LengthFacet::MaxLength)?,
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::IdRefs(len.finish(), pattern))
    }

    fn entity(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let mut len = LengthBuilder::default();
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                "length" => len.merge(ctx, param, LengthFacet::Length)?,
                "minLength" => len.merge(ctx, param, LengthFacet::MinLength)?,
                "maxLength" => len.merge(ctx, param, LengthFacet::MaxLength)?,
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::Entity(StringFacets {
            len: len.finish(),
            pattern,
        }))
    }

    fn entities(&self, ctx: &Context, params: &[types::Param]) -> Result<XsdDatatypes, FacetError> {
        let mut len = LengthBuilder::default();
        let mut pattern = None;

        for param in params {
            match &param.name.to_string()[..] {
                "length" => len.merge(ctx, param, LengthFacet::Length)?,
                "minLength" => len.merge(ctx, param, LengthFacet::MinLength)?,
                "maxLength" => len.merge(ctx, param, LengthFacet::MaxLength)?,
                "pattern" => pattern = Some(self.pattern(ctx, param)?),
                _ => {
                    return Err(FacetError::InvalidFacet(
                        ctx.convert_span(&param.span),
                        param.name.to_string(),
                    ));
                }
            }
        }

        Ok(XsdDatatypes::Entities(len.finish(), pattern))
    }

    /// The value of a totalDigits facet, which must be a positive integer
    fn total_digits(ctx: &Context, param: &types::Param) -> Result<u16, FacetError> {
        match Self::u16(ctx, param)? {
            0 => Err(FacetError::InvalidValue(
                ctx.convert_span(&param.span),
                "totalDigits must be greater than zero".to_string(),
            )),
            n => Ok(n),
        }
    }

    fn u16(ctx: &Context, param: &types::Param) -> Result<u16, FacetError> {
        param
            .value
            .as_string_value()
            .parse()
            .map_err(|e: std::num::ParseIntError| {
                FacetError::InvalidInt(ctx.convert_span(&param.span), e.to_string())
            })
    }

    /// Parse a facet value, such as `maxInclusive = "10"`, which must be in the value space of
    /// the datatype being restricted
    fn facet_value<T>(
        &self,
        ctx: &Context,
        param: &types::Param,
        type_name: &str,
        convert: impl FnOnce(XsdValue<'_>) -> Option<T>,
    ) -> Result<T, FacetError> {
        let text = param.value.as_string_value();
        let span = ctx.convert_span(&param.span);
        let base = self
            .compile(ctx, &param.span, type_name, &[])
            .expect("type_name is a supported datatype");
        base.parse_value(&text)
            .ok()
            .and_then(convert)
            .ok_or_else(|| {
                let msg = format!("{text:?} is not a valid {type_name}");
                match base {
                    XsdDatatypes::Float(..) | XsdDatatypes::Double(..) => {
                        FacetError::InvalidFloat(span, msg)
                    }
                    XsdDatatypes::Duration(..)
                    | XsdDatatypes::Date(..)
                    | XsdDatatypes::Datetime(..)
                    | XsdDatatypes::Time(..)
                    | XsdDatatypes::GYearMonth(..)
                    | XsdDatatypes::GYear(..)
                    | XsdDatatypes::GMonthDay(..)
                    | XsdDatatypes::GDay(..)
                    | XsdDatatypes::GMonth(..) => FacetError::InvalidValue(span, msg),
                    _ => FacetError::InvalidInt(span, msg),
                }
            })
    }

    fn integer_facet<T>(
        &self,
        ctx: &Context,
        param: &types::Param,
        type_name: &str,
    ) -> Result<T, FacetError>
    where
        T: TryFrom<i64> + for<'b> TryFrom<&'b num_bigint::BigInt>,
    {
        self.facet_value(ctx, param, type_name, |v| match v {
            XsdValue::Integer(i) => i.to_prim(),
            _ => None,
        })
    }

    fn bigint_facet(
        &self,
        ctx: &Context,
        param: &types::Param,
        type_name: &str,
    ) -> Result<num_bigint::BigInt, FacetError> {
        self.facet_value(ctx, param, type_name, |v| match v {
            XsdValue::Integer(i) => Some(i.to_bigint()),
            _ => None,
        })
    }

    fn decimal_facet(
        &self,
        ctx: &Context,
        param: &types::Param,
        type_name: &str,
    ) -> Result<bigdecimal::BigDecimal, FacetError> {
        self.facet_value(ctx, param, type_name, |v| match v {
            XsdValue::Decimal(d) => Some(d),
            _ => None,
        })
    }

    fn float_facet<T: FloatBound>(
        &self,
        ctx: &Context,
        param: &types::Param,
        type_name: &str,
    ) -> Result<T, FacetError> {
        self.facet_value(ctx, param, type_name, |v| match v {
            XsdValue::Float(bits) => T::from_f32(f32::from_bits(bits)),
            XsdValue::Double(bits) => T::from_f64(f64::from_bits(bits)),
            _ => None,
        })
    }

    fn usize(ctx: &Context, param: &types::Param) -> Result<usize, FacetError> {
        param
            .value
            .as_string_value()
            .parse()
            .map_err(|e: std::num::ParseIntError| {
                FacetError::InvalidInt(ctx.convert_span(&param.span), e.to_string())
            })
    }

    fn pattern(&self, ctx: &Context, param: &types::Param) -> Result<PatternFacet, FacetError> {
        let xsd = param.value.as_string_value();
        let span = ctx.convert_span(&param.span);
        let invalid = |msg| FacetError::InvalidPattern(span, regex::Error::Syntax(msg));
        let regex = super::xsd_regex::translate(&xsd).map_err(invalid)?;
        let hir = regex_syntax::parse(&regex).map_err(|e| invalid(e.to_string()))?;
        Ok(PatternFacet {
            xsd,
            hir: Arc::new(hir),
            span,
        })
    }
}

/// A resolved QName: (namespace_uri, localname)
#[derive(PartialEq, Eq, Hash, Clone, Debug)]
pub struct QNameVal {
    pub namespace_uri: String,
    pub localname: String,
}

impl QNameVal {
    /// Parse a QName string and resolve its prefix using the given namespace lookup.
    /// For unprefixed names, `default_ns` is used as the namespace URI.
    pub fn resolve(
        val: &str,
        default_ns: &str,
        lookup_ns: impl Fn(&str) -> Option<String>,
    ) -> Option<Self> {
        let (prefix, localname) = parse_qname(val)?;
        let namespace_uri = match prefix {
            Some(prefix) => lookup_ns(prefix)?,
            None => default_ns.to_string(),
        };
        Some(QNameVal {
            namespace_uri,
            localname: localname.to_string(),
        })
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::model::datatype::matcher::DatatypeMatcher;
    use crate::model::datatype::{Datatype, Datatypes};
    use crate::source::Sources;
    use crate::syntax::types;
    use assert_matches::assert_matches;

    #[test]
    fn any_uri_accepts_the_full_xsd_lexical_space() {
        let mut map = Sources::default();
        let file = map
            .add("main.rnc".to_string(), "just testing".to_string())
            .unwrap();
        let ctx = Context::new(file);
        let c = Compiler;
        let dt = c.any_uri(&ctx, &[]).unwrap();
        // Characters that XLink escaping makes valid: spaces, non-ASCII etc.
        for value in [
            "https://example.com/x",
            "a name with spaces",
            "\u{fc}n\u{ef}code",
            "<x>",
            "a|b",
            "",
        ] {
            assert!(dt.is_valid(value), "anyURI must accept {value:?}");
        }
        // Still invalid after escaping (Jing rejects these too)
        for value in ["100%", "%zz", "a#b#c", "1abc:foo", ":foo", "http://["] {
            assert!(!dt.is_valid(value), "anyURI must reject {value:?}");
        }
    }

    #[test]
    fn date_and_time_types_reject_non_ascii_digits() {
        // XSD lexical spaces use only the ASCII digits 0-9, but the regex crate's `\d` matches
        // every Unicode decimal digit (here Arabic-Indic U+0660..U+0669).
        let cases = [
            ("dateTime", "2025-01-01T10:30:00", "٢٠٢٥-٠١-٠١T١٠:٣٠:٠٠"),
            ("time", "10:30:00", "١٠:٣٠:٠٠"),
            ("gYearMonth", "2025-01", "٢٠٢٥-٠١"),
            ("gYear", "2025", "٢٠٢٥"),
            ("gMonthDay", "--01-31", "--٠١-٣١"),
            ("gDay", "---31", "---٣١"),
            ("gMonth", "--01", "--٠١"),
            ("duration", "P2025Y1DT10H30M", "P٢٠٢٥Y١DT١٠H٣٠M"),
        ];
        for (type_name, ascii, non_ascii) in cases {
            let dt = compile_no_params(type_name);
            assert!(dt.is_valid(ascii), "{type_name} must accept {ascii:?}");
            assert!(
                !dt.is_valid(non_ascii),
                "{type_name} must reject {non_ascii:?}"
            );
        }
    }

    #[test]
    fn it_works() {
        let mut map = Sources::default();
        let file = map
            .add("main.rnc".to_string(), "just testing".to_string())
            .unwrap();
        let ctx = Context::new(file);
        let c = Compiler;
        let name =
            types::IdentifierOrKeyword::Identifier(types::Identifier(0..0, "length".to_string()));
        let value = types::Literal(
            0..0,
            vec![types::LiteralSegment {
                body: "1".to_string(),
            }],
        );
        let param = types::Param {
            span: 0..0,
            annotations: None,
            name,
            value,
        };
        let res = c.compile(&ctx, &(0..0), "normalizedString", &[param]);
        assert_matches!(
            res,
            Ok(XsdDatatypes::NormalizedString(StringFacets {
                len: LengthFacet::Length(1),
                pattern: None
            }))
        )
    }

    // Helper: compile an XSD datatype with no params
    fn compile_no_params(name: &str) -> XsdDatatypes {
        let mut map = Sources::default();
        let file = map.add("test.rnc".to_string(), "test".to_string()).unwrap();
        let ctx = Context::new(file);
        let c = Compiler;
        c.compile(&ctx, &(0..0), name, &[]).unwrap()
    }

    // Helper: compile an XSD datatype with a single param
    fn compile_one_param(name: &str, param_name: &str, param_value: &str) -> XsdDatatypes {
        let mut map = Sources::default();
        let file = map.add("test.rnc".to_string(), "test".to_string()).unwrap();
        let ctx = Context::new(file);
        let c = Compiler;
        let param = types::Param {
            span: 0..0,
            annotations: None,
            name: types::IdentifierOrKeyword::Identifier(types::Identifier(
                0..0,
                param_name.to_string(),
            )),
            value: types::Literal(
                0..0,
                vec![types::LiteralSegment {
                    body: param_value.to_string(),
                }],
            ),
        };
        c.compile(&ctx, &(0..0), name, &[param]).unwrap()
    }

    impl XsdDatatypes {
        fn is_valid(&self, value: &str) -> bool {
            self.is_valid_with_ns(value, |_| Some(String::new()))
        }

        fn is_valid_with_ns(
            &self,
            value: &str,
            lookup_ns: impl Fn(&str) -> Option<String>,
        ) -> bool {
            DatatypeMatcher::new(Datatypes::Xsd(self.clone()))
                .unwrap()
                .is_valid_with_ns(value, lookup_ns)
        }
    }

    #[test]
    fn length_facet_merge_max_then_min() {
        let mut f = LengthFacet::MaxLength(10);
        f.merge(LengthFacet::MinLength(3)).unwrap();
        assert_eq!(f, LengthFacet::MinMaxLength(3, 10));
    }

    #[test]
    fn length_facet_merge_max_then_min_conflict() {
        let mut f = LengthFacet::MaxLength(2);
        assert!(f.merge(LengthFacet::MinLength(5)).is_err());
    }

    #[test]
    fn length_facet_merge_max_then_max_conflict() {
        let mut f = LengthFacet::MaxLength(10);
        assert!(f.merge(LengthFacet::MaxLength(5)).is_err());
    }

    #[test]
    fn length_facet_merge_minmax_conflict() {
        let mut f = LengthFacet::MinMaxLength(3, 10);
        assert!(f.merge(LengthFacet::MinLength(1)).is_err());
    }

    fn set_bound(f: &mut MinMaxFacet<i32>, name: &str, val: i32) -> Result<(), Conflict> {
        let inclusive = name.ends_with("Inclusive");
        if name.starts_with("min") {
            f.set_min(val, inclusive)
        } else {
            f.set_max(val, inclusive)
        }
    }

    #[test]
    fn bounds_emptiness_is_independent_of_facet_order() {
        let cases = [
            ("minInclusive", 5, "maxInclusive", 5, false),
            ("minInclusive", 5, "maxExclusive", 5, true),
            ("minExclusive", 5, "maxInclusive", 5, true),
            ("minExclusive", 5, "maxExclusive", 5, false),
            ("minExclusive", 6, "maxExclusive", 5, true),
            ("minInclusive", 6, "maxInclusive", 5, true),
            ("minExclusive", 4, "maxExclusive", 5, false),
        ];
        for (a, a_val, b, b_val, empty) in cases {
            for ((first, first_val), (second, second_val)) in
                [((a, a_val), (b, b_val)), ((b, b_val), (a, a_val))]
            {
                let mut f = MinMaxFacet::default();
                set_bound(&mut f, first, first_val).unwrap();
                let result = set_bound(&mut f, second, second_val);
                if empty {
                    assert_matches!(
                        result,
                        Err(Conflict {
                            kind: ConflictKind::Empty,
                            ..
                        }),
                        "{first}={first_val} then {second}={second_val}"
                    );
                } else {
                    assert_matches!(
                        result,
                        Ok(()),
                        "{first}={first_val} then {second}={second_val}"
                    );
                }
            }
        }
    }

    #[test]
    fn repeated_bound_is_reported_before_emptiness() {
        let mut f = MinMaxFacet::default();
        set_bound(&mut f, "minInclusive", 1).unwrap();
        set_bound(&mut f, "maxInclusive", 3).unwrap();
        assert_matches!(
            set_bound(&mut f, "minInclusive", 10),
            Err(Conflict {
                with: Slot::Min,
                kind: ConflictKind::Excludes
            })
        );
    }

    #[test]
    fn length_facet_merge_length_conflict() {
        let mut f = LengthFacet::Length(5);
        assert!(f.merge(LengthFacet::MinLength(1)).is_err());
    }

    #[test]
    fn token_is_valid() {
        let dt = XsdDatatypes::Token(StringFacets {
            len: LengthFacet::Unbounded,
            pattern: None,
        });
        assert!(dt.is_valid("hello world"));
        assert!(dt.is_valid("  spaced  "));
    }

    #[test]
    fn token_length_facet() {
        let dt = XsdDatatypes::Token(StringFacets {
            len: LengthFacet::MaxLength(5),
            pattern: None,
        });
        assert!(dt.is_valid("hello"));
        // " a b " normalizes to "a b" (3 chars)
        assert!(dt.is_valid(" a b "));
    }

    #[test]
    fn nmtoken_valid() {
        let dt = XsdDatatypes::NmToken(StringFacets {
            len: LengthFacet::Unbounded,
            pattern: None,
        });
        assert!(dt.is_valid("hello"));
        assert!(dt.is_valid("a-b.c"));
        assert!(dt.is_valid("123"));
        assert!(!dt.is_valid(""));
        assert!(!dt.is_valid("hello world"));
    }

    #[test]
    fn nmtokens_valid() {
        let dt = XsdDatatypes::NmTokens(LengthFacet::Unbounded, None);
        assert!(dt.is_valid("hello"));
        assert!(dt.is_valid("hello world"));
        assert!(!dt.is_valid(""));
        assert!(!dt.is_valid("hello @invalid"));
    }

    #[test]
    fn nmtokens_length_counts_items() {
        let dt = XsdDatatypes::NmTokens(LengthFacet::MaxLength(2), None);
        assert!(dt.is_valid("a b"));
        assert!(!dt.is_valid("a b c"));
    }

    #[test]
    fn byte_valid() {
        let dt = compile_no_params("byte");
        assert!(dt.is_valid("0"));
        assert!(dt.is_valid("-128"));
        assert!(dt.is_valid("127"));
        assert!(!dt.is_valid("128"));
        assert!(!dt.is_valid("-129"));
        assert!(!dt.is_valid("abc"));
    }

    #[test]
    fn unsigned_byte_valid() {
        let dt = compile_no_params("unsignedByte");
        assert!(dt.is_valid("0"));
        assert!(dt.is_valid("255"));
        assert!(!dt.is_valid("256"));
        assert!(!dt.is_valid("-1"));
    }

    #[test]
    fn float_valid() {
        let dt = compile_no_params("float");
        assert!(dt.is_valid("1.0"));
        assert!(dt.is_valid("-3.14"));
        assert!(dt.is_valid("0"));
        assert!(!dt.is_valid("abc"));
    }

    #[test]
    fn positive_integer_valid() {
        let dt = compile_no_params("positiveInteger");
        assert!(dt.is_valid("1"));
        assert!(dt.is_valid("42"));
        assert!(!dt.is_valid("0"));
        assert!(!dt.is_valid("00"));
        assert!(!dt.is_valid("-1"));
    }

    #[test]
    fn non_negative_integer_valid() {
        let dt = compile_no_params("nonNegativeInteger");
        assert!(dt.is_valid("0"));
        assert!(dt.is_valid("42"));
        assert!(!dt.is_valid("-1"));
    }

    #[test]
    fn non_positive_integer_valid() {
        let dt = compile_no_params("nonPositiveInteger");
        assert!(dt.is_valid("0"));
        assert!(dt.is_valid("-42"));
        assert!(!dt.is_valid("1"));
    }

    #[test]
    fn negative_integer_valid() {
        let dt = compile_no_params("negativeInteger");
        assert!(dt.is_valid("-1"));
        assert!(dt.is_valid("-999"));
        assert!(!dt.is_valid("0"));
        assert!(!dt.is_valid("1"));
    }

    #[test]
    fn time_valid() {
        let dt = compile_no_params("time");
        assert!(dt.is_valid("13:20:00"));
        assert!(dt.is_valid("13:20:00Z"));
        assert!(dt.is_valid("13:20:00.5"));
        assert!(dt.is_valid("13:20:00+05:30"));
        assert!(!dt.is_valid("abc"));
        assert!(!dt.is_valid("1:2:3")); // needs 2-digit fields
    }

    #[test]
    fn gyearmonth_valid() {
        let dt = compile_no_params("gYearMonth");
        assert!(dt.is_valid("2023-01"));
        assert!(dt.is_valid("-0045-12"));
        assert!(dt.is_valid("2023-01Z"));
        assert!(!dt.is_valid("2023"));
        assert!(!dt.is_valid("abc"));
    }

    #[test]
    fn gyear_valid() {
        let dt = compile_no_params("gYear");
        assert!(dt.is_valid("2023"));
        assert!(dt.is_valid("-0045"));
        assert!(dt.is_valid("2023Z"));
        assert!(!dt.is_valid("abc"));
    }

    #[test]
    fn gmonthday_valid() {
        let dt = compile_no_params("gMonthDay");
        assert!(dt.is_valid("--12-25"));
        assert!(dt.is_valid("--01-01Z"));
        assert!(!dt.is_valid("12-25"));
        assert!(!dt.is_valid("abc"));
    }

    #[test]
    fn gday_valid() {
        let dt = compile_no_params("gDay");
        assert!(dt.is_valid("---25"));
        assert!(dt.is_valid("---01Z"));
        assert!(!dt.is_valid("--25"));
        assert!(!dt.is_valid("abc"));
    }

    #[test]
    fn gmonth_valid() {
        let dt = compile_no_params("gMonth");
        assert!(dt.is_valid("--12"));
        assert!(dt.is_valid("--01Z"));
        assert!(!dt.is_valid("12"));
        assert!(!dt.is_valid("abc"));
    }

    #[test]
    fn hex_binary_valid() {
        let dt = compile_no_params("hexBinary");
        assert!(dt.is_valid(""));
        assert!(dt.is_valid("0FB7"));
        assert!(dt.is_valid("aabb"));
        assert!(dt.is_valid("0F")); // 1 octet is valid
        assert!(!dt.is_valid("0FG")); // invalid hex char
        assert!(!dt.is_valid("abc")); // odd length
    }

    #[test]
    fn base64_binary_valid() {
        let dt = compile_no_params("base64Binary");
        assert!(dt.is_valid(""));
        assert!(dt.is_valid("SGVsbG8="));
        assert!(dt.is_valid("AQID"));
        assert!(!dt.is_valid("!!!"));
        assert!(dt.is_valid("AQ\nID"));
        for bad in ["A", "AQ", "AQI", "AQ=", "AQIDB", "AQID=", "AQ\nI"] {
            assert!(!dt.is_valid(bad), "{bad:?} should be rejected");
        }
    }

    #[test]
    fn name_valid() {
        let dt = compile_no_params("Name");
        assert!(dt.is_valid("foo"));
        assert!(dt.is_valid("foo:bar")); // Name allows colon
        assert!(dt.is_valid("_underscore"));
        assert!(!dt.is_valid("123"));
        assert!(!dt.is_valid(""));
    }

    #[test]
    fn only_xml_whitespace_is_collapsed() {
        let dt = compile_no_params("NMTOKENS");
        assert!(dt.is_valid(" a\tb\r\nc "));
        assert!(!dt.is_valid("a\u{A0}b"));
        let dt = compile_no_params("IDREFS");
        assert!(!dt.is_valid("a\u{2003}b"));
        let dt = compile_no_params("QName");
        assert!(dt.is_valid("\t\neg:foo\r "));
        assert!(!dt.is_valid("\u{A0}eg:foo"));
        let dt = compile_no_params("base64Binary");
        assert!(dt.is_valid("AQID\nBAUG"));
        assert!(!dt.is_valid("AQID\u{A0}BAUG"));
    }

    #[test]
    fn collapsing_types_ignore_surrounding_whitespace() {
        for (type_name, value) in [
            ("ID", "foo"),
            ("IDREF", "foo"),
            ("ENTITY", "foo"),
            ("NCName", "foo"),
            ("Name", "a:b"),
            ("NMTOKEN", "1a"),
            ("language", "en-GB"),
            ("anyURI", "http://example.com/"),
            ("boolean", "true"),
            ("byte", "-5"),
            ("short", "5"),
            ("int", "5"),
            ("long", "5"),
            ("unsignedByte", "5"),
            ("unsignedShort", "5"),
            ("unsignedInt", "5"),
            ("unsignedLong", "5"),
            ("integer", "5"),
            ("positiveInteger", "5"),
            ("nonNegativeInteger", "5"),
            ("nonPositiveInteger", "-5"),
            ("negativeInteger", "-5"),
            ("decimal", "1.5"),
            ("float", "1.5"),
            ("double", "1.5"),
            ("date", "2024-01-31"),
            ("dateTime", "2024-01-31T12:00:00"),
            ("time", "12:00:00"),
            ("duration", "P1D"),
            ("gYear", "2024"),
            ("gYearMonth", "2024-01"),
            ("gMonth", "--01"),
            ("gMonthDay", "--01-31"),
            ("gDay", "---31"),
            ("hexBinary", "0A"),
            ("base64Binary", "AQID"),
        ] {
            let dt = compile_no_params(type_name);
            assert!(dt.is_valid(value), "{type_name} {value:?}");
            let padded = format!(" \t\r\n{value}\n ");
            assert!(dt.is_valid(&padded), "{type_name} {padded:?}");
            // Only XML whitespace is collapsed
            let nbsp = format!("\u{A0}{value}");
            assert!(!dt.is_valid(&nbsp), "{type_name} {nbsp:?}");
        }
    }

    #[test]
    fn date_lexical_form_is_strict() {
        let dt = compile_no_params("date");
        for v in [
            "2024-01-31",
            "-0001-01-01",
            "2024-01-31Z",
            "2024-01-31+14:00",
            "2024-01-31-14:00",
            "2024-01-31-05:30",
            "12345-01-01",
            "99999999999-12-31",
            "2024-02-29",
            "2000-02-29",
            "-0004-02-29",
            "10000-02-29",
        ] {
            assert!(dt.is_valid(v), "{v:?}");
        }
        for v in [
            "2024-02-30",
            "2024- 01-31",
            "2024-1-31",
            "024-01-31",
            "+2024-01-31",
            "\u{2003}2024-01-31",
            "0000-01-01",
            "-0000-01-01",
            "012345-01-01",
            "2024-00-01",
            "2024-13-01",
            "2024-01-00",
            "2024-04-31",
            "2023-02-29",
            "1900-02-29",
            "1500-02-29",
            "-0001-02-29",
            "12100-02-29",
            "2024-01-31T00:00:00",
            "2024-01-31Z+01:00",
            "2024-01-31+0100",
            "2024-01-31+14:01",
            "2024-01-31+15:00",
            "2024-01-31+01:60",
        ] {
            assert!(!dt.is_valid(v), "{v:?}");
        }
    }

    #[test]
    fn datetime_lexical_form() {
        let dt = compile_no_params("dateTime");
        for v in [
            "2024-01-01T00:00:00",
            "2024-01-01T00:00:00Z",
            "2024-01-01T00:00:00+01:00",
            "2024-01-01T00:00:00-00:30",
            "2024-01-01T00:00:00.5",
            "2024-01-01T00:00:00.123456789012Z",
            "-0001-01-01T00:00:00",
            "12345-01-01T00:00:00",
            "99999999999-12-31T23:59:59",
        ] {
            assert!(dt.is_valid(v), "{v:?}");
        }
        for v in [
            "2024-01-01",
            "2024-1-01T00:00:00",
            "024-01-01T00:00:00",
            "+2024-01-01T00:00:00",
            "012345-01-01T00:00:00",
            "0000-01-01T00:00:00",
            "-0000-01-01T00:00:00",
            "2024-01-01T00:00",
            "2024-01-01T00:00:00.",
            "2024-01-01T00:00:00Z+01:00",
            "2024-01-01T00:00:00+0100",
            "2024-01-01t00:00:00",
        ] {
            assert!(!dt.is_valid(v), "{v:?}");
        }
    }

    #[test]
    fn datetime_date_must_exist() {
        let dt = compile_no_params("dateTime");
        for v in [
            "2024-01-31T00:00:00",
            "2024-04-30T00:00:00",
            "2024-02-29T00:00:00",
            "2000-02-29T00:00:00",
            "1500-03-01T00:00:00",
            "-0004-02-29T00:00:00",
            "10000-02-29T00:00:00",
            "12004-02-29T00:00:00",
        ] {
            assert!(dt.is_valid(v), "{v:?}");
        }
        for v in [
            "2024-00-01T00:00:00",
            "2024-13-01T00:00:00",
            "2024-01-00T00:00:00",
            "2024-01-32T00:00:00",
            "2024-04-31T00:00:00",
            "2023-02-29T00:00:00",
            "1900-02-29T00:00:00",
            // proleptic Gregorian, not Julian
            "1500-02-29T00:00:00",
            // XSD 1.0 applies the leap year rule to the year number as written
            "-0001-02-29T00:00:00",
            "-0005-02-29T00:00:00",
            "12100-02-29T00:00:00",
        ] {
            assert!(!dt.is_valid(v), "{v:?}");
        }
    }

    #[test]
    fn datetime_time_and_timezone_ranges() {
        let dt = compile_no_params("dateTime");
        for v in [
            "2024-01-01T23:59:59.999",
            "2024-01-01T24:00:00",
            "2024-01-01T24:00:00.000",
            "2024-12-31T23:59:60",
            "2024-01-01T00:00:00+14:00",
            "2024-01-01T00:00:00-14:00",
            "2024-01-01T00:00:00-13:59",
        ] {
            assert!(dt.is_valid(v), "{v:?}");
        }
        for v in [
            "2024-01-01T25:00:00",
            "2024-01-01T24:00:01",
            "2024-01-01T24:01:00",
            "2024-01-01T24:00:00.1",
            "2024-01-01T23:60:00",
            "2024-01-01T23:59:61",
            "2024-01-01T00:00:00+14:01",
            "2024-01-01T00:00:00+15:00",
            "2024-01-01T00:00:00+01:60",
        ] {
            assert!(!dt.is_valid(v), "{v:?}");
        }
    }

    #[test]
    fn facets_see_collapsed_value() {
        let dt = compile_one_param("integer", "pattern", "[0-9]+");
        assert!(dt.is_valid(" 42\n"));
        let dt = compile_one_param("NCName", "maxLength", "3");
        assert!(dt.is_valid("  foo  "));
        let dt = compile_one_param("decimal", "totalDigits", "2");
        assert!(dt.is_valid(" 12 "));
        let dt = compile_one_param("NMTOKENS", "pattern", "a b");
        assert!(dt.is_valid("\ta\n\nb "));
    }

    #[test]
    fn string_preserves_whitespace() {
        let dt = compile_one_param("string", "length", "3");
        assert!(dt.is_valid(" a\n"));
        assert!(!dt.is_valid("a"));
    }

    #[test]
    fn qname_valid() {
        let dt = compile_no_params("QName");
        assert!(dt.is_valid("foo"));
        assert!(dt.is_valid("style:font-face"));
        assert!(dt.is_valid(" eg:foo ")); // surrounding whitespace is collapsed
        assert!(!dt.is_valid("a:b:c")); // at most one colon
        assert!(!dt.is_valid(":foo")); // empty prefix
        assert!(!dt.is_valid("eg:")); // empty local part
        assert!(!dt.is_valid("1a:foo")); // prefix must be an NCName
        assert!(!dt.is_valid(""));
    }

    #[test]
    fn qname_pattern_facet() {
        let dt = compile_one_param("QName", "pattern", "[a-z]+:[a-z\\-]+");
        assert!(dt.is_valid("style:font-face"));
        assert!(!dt.is_valid("font-face")); // pattern requires a prefix
        assert!(dt.is_valid(" style:font-face ")); // facets see the collapsed value
    }

    #[test]
    fn qname_length_facet_ignores_surrounding_whitespace() {
        let dt = compile_one_param("QName", "length", "5");
        assert!(dt.is_valid(" eg:ab "));
        assert!(!dt.is_valid("eg:abc"));
    }

    #[test]
    fn qname_prefix_resolution() {
        let dt = compile_no_params("QName");
        let lookup = |p: &str| (p == "eg").then(|| "http://example.com/ns".to_string());
        assert!(dt.is_valid_with_ns("eg:foo", lookup));
        assert!(dt.is_valid_with_ns("foo", lookup));
        assert!(!dt.is_valid_with_ns("other:foo", lookup));
        assert!(!dt.is_valid_with_ns("a:b:c", lookup));
    }

    #[test]
    fn idrefs_valid() {
        let dt = compile_no_params("IDREFS");
        assert!(dt.is_valid("id1"));
        assert!(dt.is_valid("id1 id2 id3"));
        assert!(!dt.is_valid(""));
        assert!(!dt.is_valid("id:1")); // NCName, no colon
    }

    #[test]
    fn entity_valid() {
        let dt = compile_no_params("ENTITY");
        assert!(dt.is_valid("foo"));
        assert!(!dt.is_valid("foo:bar")); // NCName, no colon
        assert!(!dt.is_valid(""));
    }

    #[test]
    fn entities_valid() {
        let dt = compile_no_params("ENTITIES");
        assert!(dt.is_valid("foo"));
        assert!(dt.is_valid("foo bar"));
        assert!(!dt.is_valid(""));
    }

    // Compilation test: all new types compile
    #[test]
    fn all_new_types_compile() {
        for name in [
            "byte",
            "unsignedByte",
            "float",
            "nonNegativeInteger",
            "nonPositiveInteger",
            "negativeInteger",
            "time",
            "gYearMonth",
            "gYear",
            "gMonthDay",
            "gDay",
            "gMonth",
            "hexBinary",
            "base64Binary",
            "Name",
            "IDREFS",
            "ENTITY",
            "ENTITIES",
        ] {
            compile_no_params(name);
        }
    }

    fn compile_value(name: &str, value: &str) -> Result<XsdDatatypeValues, XsdDatatypeError> {
        let mut map = Sources::default();
        let file = map.add("test.rnc".to_string(), "test".to_string()).unwrap();
        let ctx = Context::new(file);
        Compiler.compile_value(&ctx, &(0..0), name, value, None, &[])
    }

    #[test]
    fn typed_values_compare_in_value_space() {
        // (type, value in schema, instance text, expected match). The expectations were checked
        // against Jing.
        let cases = [
            ("byte", "01", "1", true),
            ("byte", "01", "+1", true),
            ("byte", "1", " 1 ", true),
            ("byte", "1", "2", false),
            ("short", "-5", "-05", true),
            (
                "unsignedLong",
                "18446744073709551615",
                "18446744073709551615",
                true,
            ),
            ("nonNegativeInteger", "255", "0255", true),
            ("positiveInteger", "1", "01", true),
            ("integer", "0", "-0", true),
            ("integer", "1", "1.0", false),
            ("decimal", "1.0", "1", true),
            ("decimal", "1.50", "+01.5", true),
            ("decimal", "0", "-0.0", true),
            ("decimal", ".5", "0.5", true),
            ("decimal", "0.5", "0.51", false),
            ("float", "NaN", "NaN", true),
            ("float", "0", "-0", true),
            ("float", "1", "1.0E0", true),
            ("float", "0.1", "0.10000000149011612", true),
            ("float", "INF", "INF", true),
            ("float", "INF", "-INF", false),
            ("double", "1e308", "1E308", true),
            (
                "double",
                "0.1",
                "0.1000000000000000055511151231257827",
                true,
            ),
            ("double", "0.1", "0.10000000149011612", false),
            ("boolean", "true", "1", true),
            ("boolean", "false", "0", true),
            ("boolean", "true", "false", false),
            ("language", "en-GB", "en-gb", false),
            ("language", "en-GB", " en-GB ", true),
            ("normalizedString", "a b", "a\tb", true),
            ("normalizedString", "a  b", "a b", false),
            ("anyURI", "http://x/%7e", "http://x/~", false),
            ("anyURI", " http://x/ ", "http://x/", true),
            ("NMTOKEN", "a", " a ", true),
            ("NCName", "a", "b", false),
            ("hexBinary", "0a", "0A", true),
            ("hexBinary", "0a", "0b", false),
            ("base64Binary", "QUJD", "QU JD", true),
            ("base64Binary", "AA==", "AA==", true),
            ("base64Binary", "AA==", "AQ==", false),
            ("NMTOKENS", "a  b", " a b", true),
            ("NMTOKENS", "a b", "b a", false),
            ("IDREFS", "a b", "a  b", true),
            ("duration", "P1D", "PT24H", false),
            ("duration", "P1Y", "P12M", false),
            ("duration", "PT60S", "PT1M", false),
            ("duration", "P1M", "P30D", false),
            ("duration", "PT1.0S", "PT1S", true),
            ("duration", "P1Y2M", "P1Y2M0D", true),
            (
                "dateTime",
                "2000-01-01T00:00:00Z",
                "2000-01-01T01:00:00+01:00",
                true,
            ),
            (
                "dateTime",
                "2000-01-01T00:00:00Z",
                "1999-12-31T23:00:00-01:00",
                true,
            ),
            (
                "dateTime",
                "2000-01-01T00:00:00",
                "2000-01-01T00:00:00Z",
                false,
            ),
            (
                "dateTime",
                "2000-01-01T00:00:00",
                "2000-01-01T00:00:00.000",
                true,
            ),
            (
                "dateTime",
                "2000-01-02T00:00:00",
                "2000-01-01T24:00:00",
                true,
            ),
            (
                "dateTime",
                "2001-01-01T00:00:00Z",
                "2000-12-31T23:59:00-00:01",
                true,
            ),
            (
                "dateTime",
                "-0001-12-31T23:00:00Z",
                "0001-01-01T00:00:00+01:00",
                true,
            ),
            ("date", "2000-01-01Z", "2000-01-01+00:00", true),
            ("date", "2000-01-01+01:00", "2000-01-01Z", false),
            ("date", "2000-01-02+12:00", "2000-01-01-12:00", true),
            ("time", "00:00:00Z", "01:00:00+01:00", true),
            ("time", "00:00:00Z", "23:00:00-01:00", false),
            ("time", "12:00:00", "12:00:00.0", true),
            ("gYear", "2000Z", "2000+00:00", true),
            ("gYear", "2000+01:00", "2000Z", false),
            ("gYear", "2000", "2001", false),
            ("gMonth", "--01", "--01", true),
            ("gDay", "---01Z", "---01-00:00", true),
            ("gMonthDay", "--02-29", "--02-29", true),
            ("gYearMonth", "2000-01Z", "2000-01Z", true),
        ];
        for (type_name, schema_value, instance, expected) in cases {
            let v = compile_value(type_name, schema_value)
                .unwrap_or_else(|e| panic!("{type_name} {schema_value:?}: {e:?}"));
            assert_eq!(
                v.is_valid(instance),
                expected,
                "xsd:{type_name} {schema_value:?} against {instance:?}"
            );
        }
    }

    #[test]
    fn typed_value_must_be_valid_for_its_type() {
        for (type_name, value) in [
            ("byte", "128"),
            ("unsignedByte", "-1"),
            ("positiveInteger", "0"),
            ("boolean", "yes"),
            ("integer", "1_000"),
            ("decimal", "1e5"),
            ("hexBinary", "0"),
            ("date", "2001-02-29"),
            ("gMonthDay", "--02-30"),
            ("time", "25:00:00"),
            ("NCName", "a:b"),
        ] {
            assert_matches!(
                compile_value(type_name, value),
                Err(XsdDatatypeError::InvalidValueOfType { type_name: t, .. }) if t == type_name,
                "xsd:{type_name} {value:?}"
            );
        }
        assert_matches!(
            compile_value("NOTATION", "x"),
            Err(XsdDatatypeError::UnsupportedDatatype { .. })
        );
    }

    #[test]
    fn lexical_spaces_match_jing() {
        // (type, text, expected validity), checked against Jing
        let cases = [
            ("float", "-INF", true),
            ("float", "+INF", false),
            ("float", "inf", false),
            ("float", "Infinity", false),
            ("float", "-NaN", false),
            ("float", "1.", true),
            ("float", ".5", true),
            ("float", "+1.5E+3", true),
            ("float", ".", false),
            ("decimal", "1e5", false),
            ("decimal", "+.5", true),
            ("decimal", "1.", true),
            ("decimal", ".", false),
            ("duration", "-P1D", true),
            ("duration", "P1Dx", false),
            ("duration", "P", false),
            ("duration", "PT", false),
            ("duration", "P1DT", false),
            ("duration", "PT1.S", true),
            ("duration", "PT.5S", true),
            ("duration", "P1.5D", false),
            ("duration", "P-1D", false),
            ("duration", "0001-01-01T10:30:00", false),
            ("time", "99:00:00", false),
            ("time", "12:60:00", false),
            ("time", "23:59:60", true),
            ("time", "12:00:00+14:01", false),
            ("gMonthDay", "--02-29", true),
            ("gMonthDay", "--02-30", false),
            ("gMonthDay", "--13-01", false),
            ("gDay", "---31", true),
            ("gDay", "---32", false),
            ("gDay", "---00", false),
            ("gMonth", "--13", false),
            ("gMonth", "--02--", false),
            ("gYear", "10000", true),
            ("gYear", "-0001", true),
            ("gYear", "0000", false),
            ("gYear", "-0000", false),
            ("gYear", "02000", false),
            ("gYearMonth", "2000-13", false),
            ("nonNegativeInteger", "+5", true),
            ("nonNegativeInteger", "-0", true),
            ("unsignedByte", "-0", true),
            ("positiveInteger", "+1", true),
            ("nonPositiveInteger", "+0", true),
            ("integer", "1_000", false),
            ("hexBinary", "+a", false),
        ];
        for (type_name, text, expected) in cases {
            assert_eq!(
                compile_no_params(type_name).is_valid(text),
                expected,
                "xsd:{type_name} {text:?}"
            );
        }

        // (type, facet, facet value, text, expected validity)
        let cases = [
            ("normalizedString", "maxLength", "3", "a  b", false),
            ("normalizedString", "maxLength", "3", " a\t", true),
            ("normalizedString", "pattern", "a b", "a\tb", true),
            ("decimal", "totalDigits", "2", "1.50", false),
            ("decimal", "totalDigits", "1", "+01", true),
            ("decimal", "totalDigits", "2", "100", false),
            ("decimal", "fractionDigits", "1", "1.50", false),
            ("byte", "maxInclusive", "+5", "5", true),
            ("byte", "maxInclusive", " 5 ", "5", true),
            ("float", "minInclusive", "INF", "INF", true),
            ("float", "maxInclusive", "1e2", "50", true),
            ("float", "minInclusive", "0", "NaN", false),
            ("float", "minInclusive", "NaN", "NaN", true),
            ("float", "maxExclusive", "NaN", "NaN", false),
            ("double", "maxInclusive", "NaN", "NaN", true),
            ("double", "maxInclusive", "NaN", "INF", false),
            ("float", "minInclusive", "-0", "0", true),
            ("float", "maxExclusive", "0", "-0", false),
            ("int", "pattern", "0.*", " 05", true),
        ];
        for (type_name, facet, facet_value, text, expected) in cases {
            assert_eq!(
                compile_one_param(type_name, facet, facet_value).is_valid(text),
                expected,
                "xsd:{type_name} {{ {facet} = {facet_value:?} }} {text:?}"
            );
        }
    }

    #[test]
    fn facet_values_must_be_in_the_base_value_space() {
        let mut map = Sources::default();
        let file = map.add("test.rnc".to_string(), "test".to_string()).unwrap();
        let ctx = Context::new(file);
        let param = |name: &str, value: &str| types::Param {
            span: 0..0,
            annotations: None,
            name: types::IdentifierOrKeyword::Identifier(types::Identifier(0..0, name.to_string())),
            value: types::Literal(
                0..0,
                vec![types::LiteralSegment {
                    body: value.to_string(),
                }],
            ),
        };
        for (type_name, facet, value) in [
            ("decimal", "maxInclusive", "1e2"),
            ("integer", "maxInclusive", "1.0"),
            ("byte", "maxInclusive", "128"),
            ("positiveInteger", "minInclusive", "0"),
            ("float", "maxExclusive", "inf"),
            ("date", "minInclusive", "2000-13-01"),
            ("dateTime", "minInclusive", "2000-01-01"),
            ("gYear", "maxExclusive", "2000-01"),
            ("duration", "maxInclusive", "P1"),
        ] {
            assert_matches!(
                Compiler.compile(&ctx, &(0..0), type_name, &[param(facet, value)]),
                Err(XsdDatatypeError::Facet { .. }),
                "xsd:{type_name} {{ {facet} = {value:?} }}"
            );
        }
    }

    const INTEGER_TYPES: [&str; 13] = [
        "integer",
        "nonPositiveInteger",
        "negativeInteger",
        "long",
        "int",
        "short",
        "byte",
        "nonNegativeInteger",
        "unsignedLong",
        "unsignedInt",
        "unsignedShort",
        "unsignedByte",
        "positiveInteger",
    ];

    fn is_non_positive(type_name: &str) -> bool {
        matches!(type_name, "nonPositiveInteger" | "negativeInteger")
    }

    #[test]
    fn total_digits_on_integer_types() {
        for type_name in INTEGER_TYPES {
            let dt = compile_one_param(type_name, "totalDigits", "2");
            let sample = if is_non_positive(type_name) {
                ["-99", "-0099", "-100"]
            } else {
                ["99", "+0099", "100"]
            };
            assert!(dt.is_valid(sample[0]), "xsd:{type_name} {:?}", sample[0]);
            // leading zeros and the sign are not counted
            assert!(dt.is_valid(sample[1]), "xsd:{type_name} {:?}", sample[1]);
            assert!(!dt.is_valid(sample[2]), "xsd:{type_name} {:?}", sample[2]);
        }
        // zero has one digit
        let dt = compile_one_param("integer", "totalDigits", "1");
        assert!(dt.is_valid("000"));
        // combines with the range facets
        let dt = compile_params("int", &[("totalDigits", "3"), ("minInclusive", "500")]).unwrap();
        assert!(dt.is_valid("999"));
        assert!(!dt.is_valid("499"));
        assert!(!dt.is_valid("1000"));
    }

    #[test]
    fn total_digits_must_be_positive() {
        for type_name in ["integer", "unsignedByte", "decimal"] {
            assert!(
                matches!(
                    compile_params(type_name, &[("totalDigits", "0")]),
                    Err(XsdDatatypeError::Facet {
                        facet: FacetError::InvalidValue(..),
                        ..
                    })
                ),
                "xsd:{type_name}"
            );
        }
    }

    #[test]
    fn fraction_digits_is_fixed_at_zero_on_integer_types() {
        for type_name in INTEGER_TYPES {
            let dt = compile_one_param(type_name, "fractionDigits", "0");
            let one = if is_non_positive(type_name) {
                "-1"
            } else {
                "1"
            };
            assert!(dt.is_valid(one), "xsd:{type_name}");
            assert!(
                matches!(
                    compile_params(type_name, &[("fractionDigits", "1")]),
                    Err(XsdDatatypeError::Facet {
                        facet: FacetError::InvalidValue(..),
                        ..
                    })
                ),
                "xsd:{type_name}"
            );
        }
    }

    fn compile_params(
        type_name: &str,
        params: &[(&str, &str)],
    ) -> Result<XsdDatatypes, XsdDatatypeError> {
        let mut map = Sources::default();
        let file = map.add("test.rnc".to_string(), "test".to_string()).unwrap();
        let ctx = Context::new(file);
        let params: Vec<_> = params
            .iter()
            .map(|(name, value)| types::Param {
                span: 0..0,
                annotations: None,
                name: types::IdentifierOrKeyword::Identifier(types::Identifier(
                    0..0,
                    name.to_string(),
                )),
                value: types::Literal(
                    0..0,
                    vec![types::LiteralSegment {
                        body: value.to_string(),
                    }],
                ),
            })
            .collect();
        Compiler.compile(&ctx, &(0..0), type_name, &params)
    }

    #[test]
    fn bounds_on_date_time_and_duration_types() {
        for (type_name, facet, bound, value, valid) in [
            ("date", "minInclusive", "2000-01-01", "2000-01-01", true),
            ("date", "minExclusive", "2000-01-01", "2000-01-01", false),
            ("date", "minExclusive", "2000-01-01", "2000-01-02", true),
            ("date", "maxInclusive", "2000-01-01", "1999-12-31", true),
            ("date", "maxExclusive", "2000-01-01", "2000-01-01", false),
            ("gYear", "minInclusive", "-0005", "-0006", false),
            (
                "gYear",
                "maxInclusive",
                "99999999999999999999",
                "100000000000000000000",
                false,
            ),
            (
                "gYear",
                "maxInclusive",
                "99999999999999999999",
                "2000",
                true,
            ),
            ("gYearMonth", "maxInclusive", "2000-02", "2000-02", true),
            ("gMonth", "maxExclusive", "--06", "--05", true),
            ("gDay", "minInclusive", "---15", "---14", false),
            ("gMonthDay", "minInclusive", "--01-01", "--12-31", true),
            // +14:00 moves the value into the previous reference year
            (
                "gMonthDay",
                "minInclusive",
                "--01-01Z",
                "--01-01+14:00",
                false,
            ),
            ("time", "maxInclusive", "12:00:00Z", "13:00:00+02:00", true),
            // timezones are normalized to UTC
            (
                "dateTime",
                "maxInclusive",
                "2000-01-01T12:00:00Z",
                "2000-01-01T13:00:00+01:00",
                true,
            ),
            (
                "dateTime",
                "maxExclusive",
                "2000-01-01T12:00:00Z",
                "2000-01-01T13:00:00+01:00",
                false,
            ),
            // fractional seconds compare numerically
            (
                "dateTime",
                "maxExclusive",
                "2000-01-01T00:00:00.5",
                "2000-01-01T00:00:00.45",
                true,
            ),
            (
                "dateTime",
                "maxExclusive",
                "2000-01-01T00:00:00.5",
                "2000-01-01T00:00:00.50",
                false,
            ),
            // 24:00:00 is the first instant of the next day
            (
                "dateTime",
                "minInclusive",
                "2000-01-02T00:00:00",
                "2000-01-01T24:00:00",
                true,
            ),
            // with and without a timezone: ordered only when more than 14 hours apart
            (
                "dateTime",
                "maxInclusive",
                "2000-01-01T12:00:00Z",
                "2000-01-01T00:00:00",
                false,
            ),
            (
                "dateTime",
                "maxInclusive",
                "2000-01-01T12:00:00Z",
                "1999-12-31T21:59:59",
                true,
            ),
            (
                "dateTime",
                "maxInclusive",
                "2000-01-01T12:00:00Z",
                "1999-12-31T22:00:00",
                false,
            ),
            (
                "dateTime",
                "minInclusive",
                "2000-01-01T12:00:00",
                "2000-01-02T02:00:01Z",
                true,
            ),
            (
                "dateTime",
                "minInclusive",
                "2000-01-01T12:00:00",
                "2000-01-02T02:00:00Z",
                false,
            ),
            // a month is 28 to 31 days, depending on which
            ("duration", "maxInclusive", "P1M", "P27D", true),
            ("duration", "maxInclusive", "P1M", "P28D", false),
            ("duration", "maxInclusive", "P1M", "P30D", false),
            ("duration", "minExclusive", "P1M", "P32D", true),
            ("duration", "minInclusive", "-P1M", "-P27D", true),
            ("duration", "minInclusive", "-P1M", "-P32D", false),
            // the same length but not equal, so not ordered
            ("duration", "maxInclusive", "P12M", "P1Y", false),
            ("duration", "maxInclusive", "PT1H", "PT3600S", false),
            ("duration", "maxInclusive", "P400Y", "P146097D", false),
            ("duration", "maxInclusive", "P400Y", "P146096D", true),
            ("duration", "maxInclusive", "P1Y", "P1Y", true),
            ("duration", "maxExclusive", "PT1H", "PT59M59.9S", true),
            ("duration", "minInclusive", "-P1D", "-PT23H", true),
        ] {
            let dt = compile_params(type_name, &[(facet, bound)]).unwrap();
            assert_eq!(
                dt.is_valid(value),
                valid,
                "xsd:{type_name} {{ {facet} = {bound:?} }} with {value:?}"
            );
        }
    }

    #[test]
    fn date_time_bounds_must_not_conflict() {
        assert_matches!(
            compile_params(
                "date",
                &[
                    ("minInclusive", "2000-01-02"),
                    ("maxInclusive", "2000-01-01")
                ]
            ),
            Err(XsdDatatypeError::Facet {
                facet: FacetError::ConflictingFacet { .. },
                ..
            })
        );
        assert_matches!(
            compile_params(
                "duration",
                &[("minExclusive", "P1D"), ("maxExclusive", "PT24H")]
            ),
            Ok(_),
            "P1D and PT24H are not ordered, so neither bound excludes the other"
        );
    }

    #[test]
    fn integer_digits_are_limited() {
        let max = "9".repeat(MAX_DIGITS);
        let over = "1".repeat(MAX_DIGITS + 1);
        for type_name in ["integer", "nonNegativeInteger", "long"] {
            let dt = compile_no_params(type_name);
            assert_matches!(
                dt.parse_value(&over),
                Err(Violation::DigitLimit { actual }) if actual == MAX_DIGITS + 1,
                "xsd:{type_name}"
            );
            // leading zeros are not significant
            assert!(
                dt.is_valid(&format!("+{}1", "0".repeat(1000))),
                "xsd:{type_name}"
            );
        }
        let dt = compile_no_params("integer");
        assert!(dt.is_valid(&max));
        assert!(dt.is_valid(&format!("-{max}")));
        assert_matches!(
            dt.parse_value(&format!("-{over}")),
            Err(Violation::DigitLimit { .. })
        );
        // a lexical error is reported as such, however long the value
        assert_matches!(dt.parse_value(&format!("{over}x")), Err(Violation::Lexical));
    }

    #[test]
    fn decimal_digits_are_limited() {
        let dt = compile_no_params("decimal");
        let zeros = "0".repeat(1000);
        // digits either side of the point count together
        let half = "9".repeat(MAX_DIGITS / 2);
        assert!(dt.is_valid(&format!("{half}.{half}")));
        assert_matches!(
            dt.parse_value(&format!("{half}1.{half}")),
            Err(Violation::DigitLimit { actual }) if actual == MAX_DIGITS + 1
        );
        // zeros between the point and the first significant digit count
        let small = format!("0.{}1", "0".repeat(MAX_DIGITS - 1));
        assert!(dt.is_valid(&small));
        assert_matches!(
            dt.parse_value(&format!("-.0{}", &small[2..])),
            Err(Violation::DigitLimit { .. })
        );
        // as do trailing zeros of the integer part
        assert!(dt.is_valid(&format!("1{}", "0".repeat(MAX_DIGITS - 1))));
        assert_matches!(
            dt.parse_value(&format!("1{}", "0".repeat(MAX_DIGITS))),
            Err(Violation::DigitLimit { .. })
        );
        // but leading zeros, and trailing zeros of the fraction, don't
        assert!(dt.is_valid(&format!("{zeros}1.5{zeros}")));
        assert!(dt.is_valid(&format!("{zeros}.{zeros}")));
        // and they don't change the value
        let dt = compile_params("decimal", &[("maxInclusive", "1.5")]).unwrap();
        assert!(dt.is_valid(&format!("{zeros}1.5{zeros}")));
        assert!(!dt.is_valid(&format!("{zeros}1.5{zeros}1")));
        // fractionDigits still counts the digits as written
        let dt = compile_one_param("decimal", "fractionDigits", "1");
        assert_matches!(
            dt.parse_value("1.50"),
            Err(Violation::FractionDigits { max: 1, actual: 2 })
        );
    }

    #[test]
    fn date_and_duration_digits_are_limited() {
        let max = format!("1{}", "0".repeat(MAX_DIGITS - 1));
        let over = format!("1{}", "0".repeat(MAX_DIGITS));
        let date = compile_no_params("date");
        assert!(date.is_valid(&format!("{max}-02-29")));
        assert_matches!(
            date.parse_value(&format!("-{over}-01-01")),
            Err(Violation::DigitLimit { .. })
        );
        let gyear = compile_no_params("gYear");
        assert_matches!(gyear.parse_value(&over), Err(Violation::DigitLimit { .. }));
        let duration = compile_no_params("duration");
        assert!(duration.is_valid(&format!("P{max}Y{max}DT{max}M{max}S")));
        for value in [
            format!("P{over}Y"),
            format!("PT{over}M"),
            format!("PT{over}S"),
            format!("PT0.{}S", "1".repeat(MAX_DIGITS + 1)),
        ] {
            assert_matches!(
                duration.parse_value(&value),
                Err(Violation::DigitLimit { .. }),
                "{value}"
            );
        }
    }
}
