//! Combines the reasons that a value is not valid into phrases.
//!
//! A value that fails every alternative of a choice fails each for its own reason, and those
//! reasons are often alike: `must be a valid date`, `must be a valid gYear`, and so on.  So each
//! [`Clause`] is kept in parts, a head that alike reasons share and an item that is particular to
//! each, and [`render`] writes each group of reasons with the same head only once, as in `must be
//! a valid date or gYear`.  Every head comes from a fixed set of templates, never from the schema
//! or document, so however many alternatives a schema has, the number of groups stays small, and
//! only the items in a group need limiting.

use relaxng::validator::{Comparison, LengthBound, LengthUnit, Reason};

/// The most items to give in one group of reasons
const MAX_ITEMS: usize = 4;

/// The most characters to show of text from the schema or the document, which may be any
/// length
const MAX_SHOWN_CHARS: usize = 40;

/// Why a value is not valid: `head item note`, such as `must have a character count of`
/// `at least 3` `(it has 2)`
#[derive(Clone, Debug, PartialEq, Eq)]
struct Clause {
    head: String,
    item: String,
    /// Said after the item, such as the value's own length, `(it has 2)`
    note: Option<String>,
    /// Whether the reason is itself a list of alternatives
    alternatives: bool,
}

/// Describes why a value is not valid, to follow "The value".  Empty if there are no reasons.
pub fn describe(reasons: &[Reason<'_>]) -> String {
    phrase(reasons).text
}

fn phrase(reasons: &[Reason<'_>]) -> Phrase {
    let clauses: Vec<Clause> = reasons.iter().map(Clause::from).collect();
    join_or(&render(&clauses))
}

impl From<&Reason<'_>> for Clause {
    fn from(reason: &Reason<'_>) -> Clause {
        let has = |actual: &dyn std::fmt::Display| format!("(it has {actual})");
        match reason {
            Reason::Malformed { datatype } => Clause::new("must be a valid", *datatype),
            Reason::OutOfTypeRange { datatype } => {
                Clause::new("must be within the range of", *datatype)
            }
            Reason::Pattern { pattern } => Clause::new("must match the pattern", quote(pattern)),
            Reason::Range {
                required,
                bound,
                temporal,
            } => {
                // A bound can be any length, such as an integer with a thousand digits
                let b = shorten(bound);
                let item = match (temporal, required) {
                    (false, Comparison::GreaterOrEqual) => format!("greater than or equal to {b}"),
                    (false, Comparison::Greater) => format!("greater than {b}"),
                    (false, Comparison::LessOrEqual) => format!("less than or equal to {b}"),
                    (false, Comparison::Less) => format!("less than {b}"),
                    (true, Comparison::GreaterOrEqual) => format!("{b} or later"),
                    (true, Comparison::Greater) => format!("later than {b}"),
                    (true, Comparison::LessOrEqual) => format!("{b} or earlier"),
                    (true, Comparison::Less) => format!("earlier than {b}"),
                };
                Clause::new("must be", item)
            }
            Reason::Length {
                unit,
                required,
                actual,
            } => {
                // The unit is a noun before the number, so that nothing need agree with the
                // number in being singular or plural
                let head = match unit {
                    LengthUnit::Characters => "must have a character count of",
                    LengthUnit::Items => "must have an item count of",
                    LengthUnit::Bytes => "must have a byte count of",
                };
                let item = match required {
                    LengthBound::AtLeast(n) => format!("at least {n}"),
                    LengthBound::AtMost(n) => format!("at most {n}"),
                    LengthBound::Exactly(n) => format!("exactly {n}"),
                };
                Clause::new(head, item).noting(has(actual))
            }
            Reason::TotalDigits { max, actual } => {
                Clause::new("must have a digit count of", format!("at most {max}"))
                    .noting(has(actual))
            }
            Reason::FractionDigits { max, actual } => {
                let item = match max {
                    0 => "0".to_string(),
                    max => format!("at most {max}"),
                };
                Clause::new("must have a fraction digit count of", item).noting(has(actual))
            }
            Reason::DigitLimit { max, actual } => Clause::new(
                "must have a significant digit count within this validator's limit of",
                max.to_string(),
            )
            .noting(has(actual)),
            Reason::UndeclaredPrefix { prefix } => Clause::phrase(format!(
                "uses the prefix {}, which is not declared",
                quote(prefix)
            )),
            Reason::NotEqual { expected, actual } => {
                let clause = Clause::new("must be equal to", quote(expected));
                match actual {
                    Some(actual) => clause.noting(format!("(it is {})", quote(actual))),
                    None => clause,
                }
            }
            Reason::Excluded { value: Some(value) } => {
                Clause::new("must not be equal to", quote(value))
            }
            Reason::Excluded { value: None } => {
                Clause::phrase("is a value the schema excludes".to_string())
            }
            Reason::ListItem { item, reasons } => {
                Clause::prefixed(format!("list item {}", quote(item)), phrase(reasons))
            }
            Reason::ListTooShort { empty: true } => {
                Clause::phrase("must have at least one list item".to_string())
            }
            Reason::ListTooShort { empty: false } => {
                Clause::phrase("must have more list items".to_string())
            }
            Reason::ListTooLong { last: Some(last) } => {
                Clause::phrase(format!("must end after list item {}", quote(last)))
            }
            Reason::ListTooLong { last: None } => {
                Clause::phrase("must have no list items".to_string())
            }
            Reason::List => Clause::phrase(
                "must have a different number or combination of list items".to_string(),
            ),
            _ => Clause::phrase("is not valid".to_string()),
        }
    }
}

impl Clause {
    /// A reason that can be combined with others of the same `head`, which must be a fixed
    /// phrase, not text from the schema or document
    fn new(head: &'static str, item: impl Into<String>) -> Clause {
        Clause {
            head: head.to_string(),
            item: item.into(),
            note: None,
            alternatives: false,
        }
    }

    /// A reason that is complete in itself.  Only identical phrases are combined, so `phrase`
    /// must not vary with anything unbounded, other than through [`quote`].
    fn phrase(phrase: String) -> Clause {
        Clause {
            head: phrase,
            item: String::new(),
            note: None,
            alternatives: false,
        }
    }

    /// As [`Self::phrase`], for `prefix` followed by `phrase`
    fn prefixed(prefix: String, phrase: Phrase) -> Clause {
        Clause {
            alternatives: phrase.alternatives,
            ..Clause::phrase(format!("{prefix} {}", phrase.text))
        }
    }

    /// Follows the item with `note`
    fn noting(mut self, note: String) -> Clause {
        self.note = Some(note);
        self
    }
}

/// Text for a diagnostic, and whether it is a list of alternatives joined with `or`, which
/// decides how it is joined with others
#[derive(Clone, Debug, PartialEq, Eq)]
struct Phrase {
    text: String,
    alternatives: bool,
}

/// Writes `reasons` as phrases, one for each group of reasons with the same head, in the order
/// the groups first appear.  Within a group, items with the same note share it, as in `must
/// have a character count of at least 5 or at most 2 (it has 3)`.
fn render(reasons: &[Clause]) -> Vec<Phrase> {
    let mut groups: Vec<(&str, Vec<&Clause>)> = vec![];
    for r in reasons {
        match groups.iter_mut().find(|(head, _)| *head == r.head) {
            Some((_, members)) if members.contains(&r) => {}
            Some((_, members)) => members.push(r),
            None => groups.push((&r.head, vec![r])),
        }
    }
    groups
        .into_iter()
        .map(|(head, members)| render_group(head, &members))
        .collect()
}

fn render_group(head: &str, members: &[&Clause]) -> Phrase {
    let shown = &members[..members.len().min(MAX_ITEMS)];
    let mut clusters: Vec<Vec<&Clause>> = vec![];
    for &r in shown {
        // Only items with a note have anything to share
        let same = |c: &&mut Vec<&Clause>| r.note.is_some() && c[0].note == r.note;
        match clusters.iter_mut().find(same) {
            Some(c) => c.push(r),
            None => clusters.push(vec![r]),
        }
    }
    let parts: Vec<Phrase> = clusters
        .iter()
        .map(|c| {
            let items: Vec<Phrase> = c
                .iter()
                .filter(|r| !r.item.is_empty())
                .map(|r| Phrase {
                    text: r.item.clone(),
                    alternatives: false,
                })
                .collect();
            let mut part = join_or_more(&items, 0);
            if let Some(note) = &c[0].note {
                part.text.push(' ');
                part.text.push_str(note);
            }
            part
        })
        .filter(|p| !p.text.is_empty())
        .collect();
    let body = join_or_more(&parts, members.len() - shown.len());
    let alternatives = body.alternatives || members.iter().any(|r| r.alternatives);
    let text = if body.text.is_empty() {
        head.to_string()
    } else {
        format!("{head} {}", body.text)
    };
    Phrase { text, alternatives }
}

/// `a`, `a or b`, or `a, b or c`
fn join_or(parts: &[Phrase]) -> Phrase {
    join_or_more(parts, 0)
}

/// As [`join_or`], adding that there are `more` parts not given.  Where a part has alternatives
/// of its own, the last is set off with a comma, so that it is clear which `or` is which.
fn join_or_more(parts: &[Phrase], more: usize) -> Phrase {
    let nested = parts.iter().any(|p| p.alternatives);
    let last_sep = if nested { ", or " } else { " or " };
    let mut text = String::new();
    for (i, part) in parts.iter().enumerate() {
        if i > 0 {
            text.push_str(if i + 1 == parts.len() && more == 0 {
                last_sep
            } else {
                ", "
            });
        }
        text.push_str(&part.text);
    }
    if more > 0 {
        text.push_str(last_sep);
        text.push_str(&format!("one of {more} more"));
    }
    Phrase {
        text,
        alternatives: nested || parts.len() > 1 || more > 0,
    }
}

/// `text` in quotes, as [`shorten`] shows it
fn quote(text: &str) -> String {
    format!("\"{}\"", shorten(text))
}

/// `text`, cut short after [`MAX_SHOWN_CHARS`] characters, and [escaped](escape)
fn shorten(text: &str) -> String {
    match text.char_indices().nth(MAX_SHOWN_CHARS) {
        Some((end, _)) => escape(&text[..end]) + "…",
        None => escape(text),
    }
}

/// `text`, with characters that would disturb a one-line message on a terminal (control
/// characters, and those that reorder bidirectional text) escaped
pub fn escape(text: &str) -> String {
    let mut s = String::new();
    for c in text.chars() {
        match c {
            '\n' => s.push_str("\\n"),
            '\r' => s.push_str("\\r"),
            '\t' => s.push_str("\\t"),
            c if c.is_control()
                || matches!(c, '\u{200E}' | '\u{200F}' | '\u{202A}'..='\u{202E}' | '\u{2066}'..='\u{2069}') =>
            {
                s.push_str(&format!("\\u{{{:x}}}", c as u32));
            }
            c => s.push(c),
        }
    }
    s
}
