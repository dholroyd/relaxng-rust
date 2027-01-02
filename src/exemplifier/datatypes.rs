use crate::exemplifier::document::XML_NAMESPACE;
use crate::model::datatype::{
    DatatypeValues, Datatypes,
    matcher::DatatypeMatcher,
    relax::BuiltinDatatypeValue,
    xsd::{XsdDatatypeValues, XsdDatatypes},
};
use crate::model::{Model, Pattern};
use arbitrary::Unstructured;
use bigdecimal::BigDecimal;
use rand::rngs::SmallRng;
use rand::seq::IndexedRandom;
use rand::{Rng, SeedableRng};
use regex_syntax::hir::{Class, Hir, HirKind};

/// How many candidates to try when looking for the first value of a datatype
const SEARCH_ATTEMPTS: usize = 2000;
/// The same for a list item, which most datatypes are never used for
const ITEM_SEARCH_ATTEMPTS: usize = 200;
/// How many candidates to try before using the value that was found first
const ATTEMPTS: usize = 20;

/// Generates values for one `data` pattern.
pub struct DataValues {
    regex: Option<Hir>,
    /// `None` if the regex engine can't compile one of the `pattern` facets, so that no value can
    /// be known to be valid
    matcher: Option<DataMatcher>,
    example: Option<String>,
    /// An example that is usable as a list item, so isn't empty and has no spaces
    item_example: Option<String>,
}

impl DataValues {
    pub fn new(model: &Model, datatype: &Datatypes, except: Option<&Pattern>) -> Self {
        let regex = match datatype {
            Datatypes::Xsd(xsd) => xsd.pattern().map(|p| p.hir().clone()),
            Datatypes::Relax(_) => None,
        };
        let mut values = DataValues {
            regex,
            matcher: DataMatcher::new(model, datatype, except),
            example: None,
            item_example: None,
        };
        if !has_no_values(datatype) {
            let mut rng = SmallRng::seed_from_u64(0);
            values.example = values.search(datatype, false, SEARCH_ATTEMPTS, &mut rng);
            values.item_example = match &values.example {
                Some(example) if !is_item(example) => {
                    values.search(datatype, true, ITEM_SEARCH_ATTEMPTS, &mut rng)
                }
                example => example.clone(),
            };
        }
        values
    }

    pub fn is_empty(&self) -> bool {
        self.example.is_none()
    }

    /// Generate a value, which is valid unless [`Self::is_empty`].
    pub fn generate(&self, datatype: &Datatypes, list_item: bool, rng: &mut SmallRng) -> String {
        let example = if list_item {
            self.item_example.as_ref().or(self.example.as_ref())
        } else {
            self.example.as_ref()
        };
        match example {
            Some(example) => self
                .search(datatype, list_item, ATTEMPTS, rng)
                .unwrap_or_else(|| example.clone()),
            None => self.candidate(datatype, 0, rng),
        }
    }

    fn search(
        &self,
        datatype: &Datatypes,
        list_item: bool,
        attempts: usize,
        rng: &mut SmallRng,
    ) -> Option<String> {
        let matcher = self.matcher.as_ref()?;
        (0..attempts)
            .map(|attempt| self.candidate(datatype, attempt, rng))
            .find(|value| (!list_item || is_item(value)) && matcher.is_valid(value))
    }

    /// Alternates between typical values of the datatype and strings that match the pattern facet,
    /// neither of which need satisfy the other facets.
    fn candidate(&self, datatype: &Datatypes, attempt: usize, rng: &mut SmallRng) -> String {
        let xsd = match datatype {
            Datatypes::Relax(_) => return gen_word(1, 8, rng),
            Datatypes::Xsd(xsd) => xsd,
        };
        match &self.regex {
            Some(regex) if attempt % 2 == 1 => {
                let (min_len, _) = xsd.length().range();
                let max_extra = if attempt < 10 { 2 } else { min_len.max(16) };
                let mut out = String::new();
                gen_match(regex, max_extra, min_len.max(1000), rng, &mut out);
                out
            }
            // In case the pattern requires a prefix
            Some(_) if matches!(xsd, XsdDatatypes::QName(_)) && attempt % 4 == 2 => {
                format!("xml:{}", gen_ncname(4, rng))
            }
            _ => typical_value(xsd, rng),
        }
    }
}

/// Whether there are certainly no values, rather than just none that could be found
pub fn has_no_values(datatype: &Datatypes) -> bool {
    match datatype {
        Datatypes::Relax(_) => false,
        Datatypes::Xsd(xsd) => xsd.empty_facets().is_some(),
    }
}

/// Values can't rely on any other prefix being declared where they are used.
fn declared_namespace(prefix: &str) -> Option<String> {
    (prefix == "xml").then(|| XML_NAMESPACE.to_string())
}

fn is_item(value: &str) -> bool {
    !value.is_empty() && !value.contains([' ', '\t', '\r', '\n'])
}

/// A `data` pattern, compiled for checking values.
struct DataMatcher {
    datatype: DatatypeMatcher,
    except_values: Vec<DatatypeValues>,
    except_data: Vec<DataMatcher>,
}

impl DataMatcher {
    fn new(model: &Model, datatype: &Datatypes, except: Option<&Pattern>) -> Option<Self> {
        let mut matcher = DataMatcher {
            datatype: DatatypeMatcher::new(datatype.clone()).ok()?,
            except_values: vec![],
            except_data: vec![],
        };
        if let Some(except) = except {
            matcher.exclude(model, except)?;
        }
        Some(matcher)
    }

    fn exclude(&mut self, model: &Model, except: &Pattern) -> Option<()> {
        match except {
            Pattern::Choice(branches, _) => {
                for b in branches {
                    self.exclude(model, b)?;
                }
            }
            Pattern::DatatypeValue { datatype, .. } => self.except_values.push(datatype.clone()),
            Pattern::DatatypeName {
                datatype, except, ..
            } => self
                .except_data
                .push(DataMatcher::new(model, datatype, except.as_deref())?),
            Pattern::Ref(_, _, pat_ref) => {
                if let Some(rule) = model.get(*pat_ref) {
                    self.exclude(model, rule.pattern())?;
                }
            }
            _ => {}
        }
        Some(())
    }

    fn is_valid(&self, value: &str) -> bool {
        self.datatype.is_valid_with_ns(value, declared_namespace)
            && !self
                .except_values
                .iter()
                .any(|v| v.is_valid_with_ns(value, "", declared_namespace))
            && !self.except_data.iter().any(|d| d.is_valid(value))
    }
}

/// The text of a `value` pattern
pub fn generate_datatype_value(dt: &DatatypeValues) -> String {
    match dt {
        DatatypeValues::Relax(
            BuiltinDatatypeValue::TokenValue(s) | BuiltinDatatypeValue::StringValue(s),
        ) => s.clone(),
        DatatypeValues::Xsd(XsdDatatypeValues::QName(qn)) => qn.localname.clone(),
        DatatypeValues::Xsd(XsdDatatypeValues::Typed(t)) => t.lexical.clone(),
    }
}

fn typical_value(dt: &XsdDatatypes, rng: &mut SmallRng) -> String {
    let bounds = dt.bounds_text();
    if let (Some(bound), _) | (None, Some(bound)) = bounds
        && rng.random_ratio(1, 8)
    {
        return bounds.1.filter(|_| rng.random()).unwrap_or(bound).into();
    }

    let (min_len, max_len) = dt.length().range();
    // The number of characters, bytes or items
    let len = |typical_min: usize, typical_max: usize, rng: &mut SmallRng| {
        let max = max_len.unwrap_or(usize::MAX);
        let min = min_len.max(typical_min).min(max);
        rng.random_range(min..=typical_max.max(min).min(max))
    };
    match dt {
        XsdDatatypes::String(_) | XsdDatatypes::NormalizedString(_) | XsdDatatypes::Token(_) => {
            let len = len(1, 8, rng);
            gen_word(len, len, rng)
        }
        XsdDatatypes::NcName(_)
        | XsdDatatypes::QName(_) // Unprefixed, so that no namespace declaration is needed
        | XsdDatatypes::NmToken(_)
        | XsdDatatypes::Name(_)
        | XsdDatatypes::Id(_)
        | XsdDatatypes::IdRef(_)
        | XsdDatatypes::Entity(_) => gen_ncname(len(1, 5, rng), rng),
        XsdDatatypes::NmTokens(..) | XsdDatatypes::IdRefs(..) | XsdDatatypes::Entities(..) => {
            let names: Vec<String> = (0..len(1, 3, rng))
                .map(|_| gen_ncname(rng.random_range(1..=5), rng))
                .collect();
            names.join(" ")
        }
        XsdDatatypes::AnyURI(_) if min_len == 0 && max_len.is_none() => pick(
            &[
                "http://example.com",
                "http://example.org/path",
                "urn:example:value",
            ],
            rng,
        ),
        XsdDatatypes::AnyURI(_) => {
            let len = len(1, 8, rng);
            gen_word(len, len, rng)
        }
        XsdDatatypes::Language(_) => pick(&["en", "fr", "de", "es", "en-US", "zh"], rng),
        XsdDatatypes::Boolean(_) => pick(&["true", "false"], rng),
        XsdDatatypes::HexBinary(..) => (0..len(1, 4, rng))
            .map(|_| format!("{:02x}", rng.random::<u8>()))
            .collect(),
        XsdDatatypes::Base64Binary(..) => gen_base64(len(1, 6, rng), rng),

        XsdDatatypes::UnsignedByte(..) => gen_number(bounds, (0, 255), true, rng),
        XsdDatatypes::Byte(..) => gen_number(bounds, (-128, 127), true, rng),
        XsdDatatypes::Short(..)
        | XsdDatatypes::Int(..)
        | XsdDatatypes::Long(..)
        | XsdDatatypes::Integer(..) => gen_number(bounds, (-1000, 1000), true, rng),
        XsdDatatypes::UnsignedShort(..)
        | XsdDatatypes::UnsignedInt(..)
        | XsdDatatypes::UnsignedLong(..)
        | XsdDatatypes::NonNegativeInteger(..) => gen_number(bounds, (0, 1000), true, rng),
        XsdDatatypes::PositiveInteger(..) => gen_number(bounds, (1, 1000), true, rng),
        XsdDatatypes::NonPositiveInteger(..) => gen_number(bounds, (-1000, 0), true, rng),
        XsdDatatypes::NegativeInteger(..) => gen_number(bounds, (-1000, -1), true, rng),
        XsdDatatypes::Decimal { .. } | XsdDatatypes::Float(..) | XsdDatatypes::Double(..) => {
            gen_number(bounds, (-1000, 1000), false, rng)
        }

        XsdDatatypes::Duration(..) => {
            let n = rng.random_range(1..=30);
            let (prefix, unit) = *[
                ("P", 'Y'),
                ("P", 'M'),
                ("P", 'D'),
                ("PT", 'H'),
                ("PT", 'M'),
                ("PT", 'S'),
            ]
            .choose(rng)
            .expect("not empty");
            format!("{prefix}{n}{unit}")
        }
        XsdDatatypes::Date(..) => {
            format!("{}-{}", gen_year(bounds, rng), gen_month_day(rng))
        }
        XsdDatatypes::Datetime(..) => format!(
            "{}-{}T{}",
            gen_year(bounds, rng),
            gen_month_day(rng),
            gen_time(rng)
        ),
        XsdDatatypes::Time(..) => gen_time(rng),
        XsdDatatypes::GYear(..) => gen_year(bounds, rng),
        XsdDatatypes::GYearMonth(..) => {
            format!("{}-{:02}", gen_year(bounds, rng), rng.random_range(1..=12))
        }
        XsdDatatypes::GMonth(..) => format!("--{:02}", rng.random_range(1..=12)),
        XsdDatatypes::GMonthDay(..) => format!("--{}", gen_month_day(rng)),
        XsdDatatypes::GDay(..) => format!("---{:02}", rng.random_range(1..=28)),
    }
}

fn pick(values: &[&str], rng: &mut SmallRng) -> String {
    values.choose(rng).expect("not empty").to_string()
}

/// A number between the bounds, falling back to `typical` where there are none
fn gen_number(
    (min, max): (Option<&str>, Option<&str>),
    typical: (i32, i32),
    integer: bool,
    rng: &mut SmallRng,
) -> String {
    let parse = |bound: Option<&str>| bound?.parse::<BigDecimal>().ok();
    let typical = (BigDecimal::from(typical.0), BigDecimal::from(typical.1));
    let (min, max) = match (parse(min), parse(max)) {
        (Some(min), Some(max)) => (min, max),
        (Some(min), None) if min < typical.1 => (min, typical.1),
        (Some(min), None) => (min.clone(), min + 1000),
        (None, Some(max)) if typical.0 < max => (typical.0, max),
        (None, Some(max)) => (max.clone() - 1000, max),
        (None, None) => typical,
    };
    let fraction = BigDecimal::new(rng.random_range(0..1_000_000).into(), 6);
    let value = if integer {
        let offset: BigDecimal = (max - &min + 1) * fraction;
        min + offset.with_scale(0)
    } else {
        (&min + (max - &min) * fraction).with_scale(rng.random_range(0..=3))
    };
    value.to_plain_string()
}

fn gen_year((min, max): (Option<&str>, Option<&str>), rng: &mut SmallRng) -> String {
    let parse = |bound: Option<&str>| bound?.split('-').next()?.parse::<i64>().ok();
    let (min, max) = match (parse(min), parse(max)) {
        (Some(min), Some(max)) => (min, max.max(min)),
        (Some(min), None) => (min, min.saturating_add(30)),
        (None, Some(max)) => ((max - 30).max(1), max.max(1)),
        (None, None) => (2000, 2030),
    };
    format!("{:04}", rng.random_range(min..=max))
}

fn gen_month_day(rng: &mut SmallRng) -> String {
    let month = rng.random_range(1..=12);
    format!("{month:02}-{:02}", rng.random_range(1..=28))
}

fn gen_time(rng: &mut SmallRng) -> String {
    let (hour, minute) = (rng.random_range(0..24), rng.random_range(0..60));
    format!("{hour:02}:{minute:02}:{:02}", rng.random_range(0..60))
}

fn gen_base64(bytes: usize, rng: &mut SmallRng) -> String {
    const ALPHABET: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    // The unused low bits of the last digit must be zero
    let mut digit = |unused_bits: u32| {
        let value = rng.random_range(0..64usize) >> unused_bits << unused_bits;
        ALPHABET[value] as char
    };
    let mut out: String = (0..bytes / 3 * 4).map(|_| digit(0)).collect();
    match bytes % 3 {
        1 => out.extend([digit(0), digit(4), '=', '=']),
        2 => out.extend([digit(0), digit(0), digit(2), '=']),
        _ => {}
    }
    out
}

fn gen_word(min_len: usize, max_len: usize, rng: &mut SmallRng) -> String {
    const CHARS: &[u8] = b"abcdefghijklmnopqrstuvwxyz0123456789";
    (0..rng.random_range(min_len..=max_len))
        .map(|_| *CHARS.choose(rng).expect("not empty") as char)
        .collect()
}

fn gen_ncname(len: usize, rng: &mut SmallRng) -> String {
    let start = rng.random_range('a'..='z');
    let mut name = gen_word(len.saturating_sub(1), len.saturating_sub(1), rng);
    name.insert(0, start);
    name
}

/// Append a string that matches `regex`, repeating its parts at most `max_extra` times more than
/// they need, or only as much as they need once `out` has `max_len` bytes.
fn gen_match(regex: &Hir, max_extra: usize, max_len: usize, rng: &mut SmallRng, out: &mut String) {
    match regex.kind() {
        HirKind::Empty | HirKind::Look(_) => {}
        HirKind::Literal(literal) => out.push_str(&String::from_utf8_lossy(&literal.0)),
        HirKind::Class(class) => out.extend(gen_class_char(class, rng)),
        HirKind::Capture(capture) => gen_match(&capture.sub, max_extra, max_len, rng, out),
        HirKind::Concat(parts) => {
            for part in parts {
                gen_match(part, max_extra, max_len, rng, out);
            }
        }
        HirKind::Alternation(branches) => {
            let branch = branches.choose(rng).expect("not empty");
            gen_match(branch, max_extra, max_len, rng, out);
        }
        HirKind::Repetition(repetition) => {
            let min = repetition.min as usize;
            let extra = repetition
                .max
                .map_or(max_extra, |max| max_extra.min(max as usize - min));
            for i in 0..min + rng.random_range(0..=extra) {
                if i >= min && out.len() >= max_len {
                    break;
                }
                gen_match(&repetition.sub, max_extra, max_len, rng, out);
            }
        }
    }
}

/// A character from `class`, preferring letters and digits, then other printable ASCII
fn gen_class_char(class: &Class, rng: &mut SmallRng) -> Option<char> {
    // The ranges are in order, and there can be hundreds beyond ASCII
    let printable: Vec<char> = match class {
        Class::Unicode(class) => class
            .iter()
            .take_while(|r| r.start() <= '~')
            .flat_map(|r| r.start().max(' ')..=r.end().min('~'))
            .collect(),
        Class::Bytes(class) => class
            .iter()
            .flat_map(|r| r.start().max(b' ')..=r.end().min(b'~'))
            .map(char::from)
            .collect(),
    };
    let alphanumeric: Vec<char> = printable
        .iter()
        .copied()
        .filter(char::is_ascii_alphanumeric)
        .collect();
    if !alphanumeric.is_empty() && rng.random_ratio(7, 8) {
        return alphanumeric.choose(rng).copied();
    }
    printable.choose(rng).copied().or_else(|| {
        let Class::Unicode(class) = class else {
            return None;
        };
        // Those before U+0020 are mostly not allowed in XML
        let ranges: Vec<_> = class.iter().filter(|r| r.end() > ' ').collect();
        let range = ranges.choose(rng)?;
        Some(rng.random_range(range.start()..=range.end()))
    })
}

/// Generate a short string of lowercase letters and digits.
pub fn gen_short_ascii(u: &mut Unstructured) -> String {
    const CHARS: &[u8] = b"abcdefghijklmnopqrstuvwxyz0123456789";
    let len = u.int_in_range(1usize..=8usize).unwrap_or(4);
    (0..len)
        .map(|_| *u.choose(CHARS).unwrap_or(&b'a') as char)
        .collect()
}
