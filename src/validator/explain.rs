//! Explaining why text content or an attribute value is not valid, for
//! [`Violation::InvalidValue`](super::Violation::InvalidValue).

use super::infoset::NamespaceScope;
use super::schema::{DatatypeId, DatatypeValueId, Pat, PatId, PatternStore};
use crate::model::datatype::reason::Reason;
use crate::xml_whitespace::split_xml_whitespace;
use foldhash::{HashSet, HashSetExt};

/// The patterns that text derived from some position could have matched: those that look at
/// the text's value.
#[derive(Default)]
struct Candidates {
    datatypes: Vec<DatatypeId>,
    values: Vec<DatatypeValueId>,
    excepts: Vec<(DatatypeId, PatId)>,
    lists: Vec<PatId>,
}

/// Why `value` matches none of the datatypes the schema allows at `expected`.
pub(super) fn value_reasons<'a>(
    store: &'a PatternStore<'a>,
    ns: &'a NamespaceScope<'a>,
    expected: PatId,
    value: &'a str,
) -> Vec<Reason<'a>> {
    Explainer { store, ns }.value_reasons(&[expected], value)
}

struct Explainer<'a> {
    store: &'a PatternStore<'a>,
    ns: &'a NamespaceScope<'a>,
}

impl<'a> Explainer<'a> {
    /// Why `value` matches nothing at any of `positions`
    fn value_reasons(&self, positions: &[PatId], value: &'a str) -> Vec<Reason<'a>> {
        let mut c = Candidates::default();
        let mut seen = HashSet::new();
        for &pid in positions {
            self.candidates(pid, &mut seen, &mut c);
        }
        let mut reasons = vec![];
        for &v in &c.values {
            let v = self.store.datatype_value(v);
            reasons.push(Reason::NotEqual {
                expected: v.describe(),
                // A QName can read the same as the schema's, but resolve to another name
                actual: v
                    .describe_actual(value, self.default_namespace(), |p| self.lookup_prefix(p)),
            });
        }
        for &dt in &c.datatypes {
            reasons.extend(self.datatype_reason(dt, value));
        }
        for &(dt, except) in &c.excepts {
            match self.datatype_reason(dt, value) {
                Some(r) => reasons.push(r),
                None => reasons.push(self.except_reason(except, value)),
            }
        }
        if !c.lists.is_empty() {
            reasons.push(self.list_reason(&c.lists, value));
        }
        reasons
    }

    /// Collects the patterns that text derived from `pid` could match, following the same
    /// structure as `PatternStore::text_deriv`.
    fn candidates(&self, pid: PatId, seen: &mut HashSet<PatId>, c: &mut Candidates) {
        if !seen.insert(pid) {
            return;
        }
        match self.store.patt(pid) {
            Pat::Choice(p1, p2, _) | Pat::Interleave(p1, p2, _) => {
                self.candidates(p1, seen, c);
                self.candidates(p2, seen, c);
            }
            Pat::Group(p1, p2, _) => {
                self.candidates(p1, seen, c);
                if self.store.patt(p1).is_nullable() {
                    self.candidates(p2, seen, c);
                }
            }
            Pat::After(p, _, _) | Pat::OneOrMore(p, _) => self.candidates(p, seen, c),
            Pat::Datatype(dt) => c.datatypes.push(dt),
            Pat::DatatypeValue(v) => c.values.push(v),
            Pat::DatatypeExcept(dt, except) => c.excepts.push((dt, except)),
            Pat::List(p) => c.lists.push(p),
            Pat::Empty | Pat::Text | Pat::NotAllowed | Pat::Attribute(..) | Pat::Element(..) => {}
        }
    }

    /// Why `value` is not valid for the datatype, or `None` if it is
    fn datatype_reason(&self, dt: DatatypeId, value: &'a str) -> Option<Reason<'a>> {
        self.store
            .datatype(dt)
            .explain_invalid(value, |p| self.lookup_prefix(p))
    }

    fn value_matches(&self, v: DatatypeValueId, value: &str) -> bool {
        self.store
            .datatype_value(v)
            .is_valid_with_ns(value, self.default_namespace(), |p| self.lookup_prefix(p))
    }

    fn default_namespace(&self) -> &'a str {
        self.ns.default_namespace().unwrap_or("")
    }

    fn lookup_prefix(&self, prefix: &str) -> Option<String> {
        self.ns.lookup_prefix(prefix).map(str::to_owned)
    }

    /// Why `value`, which is a valid value of the datatype, is excluded by `except`
    fn except_reason(&self, except: PatId, value: &str) -> Reason<'a> {
        let mut c = Candidates::default();
        self.candidates(except, &mut HashSet::new(), &mut c);
        let excluded = c.values.iter().find(|&&v| self.value_matches(v, value));
        Reason::Excluded {
            value: excluded.map(|&v| self.store.datatype_value(v).describe()),
        }
    }

    /// Why `value` matches none of the list patterns `lists` (the content of each).  Each list
    /// is derived by the value's items in turn, as validation does, and the reason comes from
    /// those that matched the most items before failing: the others went wrong earlier, so are
    /// less likely to be what the document meant.
    fn list_reason(&self, lists: &[PatId], value: &'a str) -> Reason<'a> {
        let items: Vec<&str> = split_xml_whitespace(value).collect();
        let mut furthest = 0;
        let mut positions = vec![];
        for &list in lists {
            let Some((matched, at)) = self.list_failure(list, &items) else {
                continue;
            };
            if matched > furthest {
                furthest = matched;
                positions.clear();
            }
            if matched == furthest {
                positions.push(at);
            }
        }
        if positions.is_empty() {
            return Reason::List;
        }
        let Some(item) = items.get(furthest) else {
            return Reason::ListTooShort {
                empty: items.is_empty(),
            };
        };
        let reasons = self.value_reasons(&positions, item);
        if reasons.is_empty() {
            Reason::ListTooLong {
                last: furthest.checked_sub(1).map(|i| items[i]),
            }
        } else {
            Reason::ListItem { item, reasons }
        }
    }

    /// Derives the list content `list` by `items` in turn.  Returns how many items matched,
    /// and the pattern they reached, if an item then fails or the list is incomplete once all
    /// have matched; `None` if the items match the list.
    fn list_failure(&self, list: PatId, items: &[&str]) -> Option<(usize, PatId)> {
        let mut at = list;
        for (i, item) in items.iter().enumerate() {
            let d = self.store.text_deriv(at, item, self.ns).ok()?;
            if let Pat::NotAllowed = self.store.patt(d) {
                return Some((i, at));
            }
            at = d;
        }
        (!self.store.patt(at).is_nullable()).then_some((items.len(), at))
    }
}
