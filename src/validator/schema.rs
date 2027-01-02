use crate::model::{NameClass, PatRef};

use crate::model::datatype::matcher::DatatypeMatcher;
use crate::model::{self, datatype};
use crate::source::SourceSpan;
use crate::validator::nameclass::{NameKey, NameMatcher, SchemaNames};
use foldhash::{HashMap, HashMapExt, HashSet, HashSetExt};
use std::cell::{Cell, RefCell};
use std::hash::Hash;
use std::io;

pub(crate) const MAX_PATTERNS: usize = 1 << 16;

/// The room to keep in the pattern table for the patterns that a tag and any text after it
/// derive, as the table is only compacted before tags.
const SPARE: usize = MAX_PATTERNS / 8;

/// Validation needed a new pattern when the pattern table was already full.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct Overflow;

#[derive(Debug)]
pub enum SchemaError {
    TooManyPatterns,
    /// A `pattern` facet is valid, but is beyond the limits of the regex engine.
    Regex {
        span: SourceSpan,
        error: regex::Error,
    },
}

impl std::fmt::Display for SchemaError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            SchemaError::TooManyPatterns => {
                write!(
                    f,
                    "Schema exceeds maximum number of patterns ({MAX_PATTERNS})"
                )
            }
            SchemaError::Regex { error, .. } => write!(f, "Unsupported pattern facet: {error}"),
        }
    }
}

impl std::error::Error for SchemaError {}

#[derive(PartialEq, Eq, Hash, Copy, Clone, Debug)]
pub(crate) struct PatId(pub(crate) u16);

/// Well-known pattern identifiers, always at fixed positions in the pattern list.
pub(crate) const PAT_NOT_ALLOWED: PatId = PatId(0);
pub(crate) const PAT_EMPTY: PatId = PatId(1);
pub(crate) const PAT_TEXT: PatId = PatId(2);

/// Index into `Schema::names`.
#[derive(PartialEq, Eq, Hash, Copy, Clone, Debug)]
pub(crate) struct NameClassId(u16);

/// Index into `Schema::datatypes`.
#[derive(PartialEq, Eq, Hash, Copy, Clone, Debug)]
pub(crate) struct DatatypeId(u16);

/// Index into `Schema::datatype_values`.
#[derive(PartialEq, Eq, Hash, Copy, Clone, Debug)]
pub(crate) struct DatatypeValueId(u16);

/// Build-time deduplication of values, assigning dense `u16` ids.  [`Interner::into_table`]
/// yields the values as a slice indexed by those ids.
struct Interner<T> {
    ids: HashMap<T, u16>,
}

impl<T> Default for Interner<T> {
    fn default() -> Self {
        Interner {
            ids: HashMap::new(),
        }
    }
}

impl<T: Hash + Eq> Interner<T> {
    /// Returns `None` if the `u16` id space is exhausted.
    fn intern(&mut self, value: T) -> Option<u16> {
        if let Some(&id) = self.ids.get(&value) {
            return Some(id);
        }
        let id = u16::try_from(self.ids.len()).ok()?;
        self.ids.insert(value, id);
        Some(id)
    }

    fn into_table(self) -> Box<[T]> {
        let mut slots: Vec<Option<T>> = (0..self.ids.len()).map(|_| None).collect();
        for (value, id) in self.ids {
            slots[id as usize] = Some(value);
        }
        slots.into_iter().map(|v| v.unwrap()).collect()
    }
}

/// Properties of a composite pattern that follow from its operands, computed when it is built so
/// that reading them costs nothing.  Leaf patterns need no flags, as their variant decides them.
/// While a schema is being compiled the flags are left unset, and [`compute_flags`] fills them
/// in once every pattern is known.
///
/// Every flag is a function of the operands, so including the flags in a `Pat`'s equality and
/// hash does not stop equal patterns from being shared.
#[derive(PartialEq, Eq, Hash, Copy, Clone, Debug, Default)]
pub(crate) struct PatFlags(u8);

impl PatFlags {
    /// The pattern matches an empty sequence.
    const NULLABLE: u8 = 1 << 0;
    /// The pattern may match data (a datatype, value or list), so text matched against it must be
    /// checked by value, not just as some text.  This is the RELAX NG spec's "simple" content
    /// type (section 7.2), which outranks the others when combined: the restrictions forbid
    /// grouping data with elements, so a pattern that may match data anywhere has simple content.
    /// Jing calls such content "text typed".
    const TEXT_TYPED: u8 = 1 << 1;
    /// The pattern contains an `Attribute`, other than inside an `Element`.
    const HAS_ATTRIBUTES: u8 = 1 << 2;

    const fn new(nullable: bool, text_typed: bool, has_attributes: bool) -> PatFlags {
        PatFlags(
            (nullable as u8 * Self::NULLABLE)
                | (text_typed as u8 * Self::TEXT_TYPED)
                | (has_attributes as u8 * Self::HAS_ATTRIBUTES),
        )
    }

    fn nullable(self) -> bool {
        self.0 & Self::NULLABLE != 0
    }

    fn text_typed(self) -> bool {
        self.0 & Self::TEXT_TYPED != 0
    }

    fn has_attributes(self) -> bool {
        self.0 & Self::HAS_ATTRIBUTES != 0
    }

    /// The flags of `a | b`.
    pub(crate) fn choice(a: PatFlags, b: PatFlags) -> PatFlags {
        PatFlags::new(
            a.nullable() || b.nullable(),
            a.text_typed() || b.text_typed(),
            a.has_attributes() || b.has_attributes(),
        )
    }

    /// The flags of `a, b` and of `a & b`.
    pub(crate) fn group(a: PatFlags, b: PatFlags) -> PatFlags {
        PatFlags::new(
            a.nullable() && b.nullable(),
            a.text_typed() || b.text_typed(),
            a.has_attributes() || b.has_attributes(),
        )
    }

    /// The flags of `After(a, _)`, which is never nullable since the end tag is still to come,
    /// and whose content is `a`.
    pub(crate) fn after(a: PatFlags) -> PatFlags {
        PatFlags::new(false, a.text_typed(), a.has_attributes())
    }
}

#[derive(PartialEq, Eq, Hash, Copy, Clone, Debug)]
pub(crate) enum Pat {
    Choice(PatId, PatId, PatFlags),
    Interleave(PatId, PatId, PatFlags),
    Group(PatId, PatId, PatFlags),
    /// Has the same flags as its operand.
    OneOrMore(PatId, PatFlags),
    Empty,
    Text,
    NotAllowed,
    Attribute(NameClassId, PatId),
    Element(NameClassId, PatId),
    Datatype(DatatypeId),
    DatatypeValue(DatatypeValueId),
    DatatypeExcept(DatatypeId, PatId),
    List(PatId),
    After(PatId, PatId, PatFlags),
}

// The pattern table and the hash-consing memo hold a lot of these, so keep the flags from
// growing them.
const _: () = assert!(std::mem::size_of::<Pat>() == 6);

impl Pat {
    pub(crate) fn flags(&self) -> PatFlags {
        match self {
            Pat::Choice(_, _, flags)
            | Pat::Interleave(_, _, flags)
            | Pat::Group(_, _, flags)
            | Pat::OneOrMore(_, flags)
            | Pat::After(_, _, flags) => *flags,
            Pat::Empty | Pat::Text => PatFlags::new(true, false, false),
            // An attribute's value is not part of the element's content, so it is not text typed
            Pat::Attribute(_, _) => PatFlags::new(false, false, true),
            Pat::NotAllowed | Pat::Element(_, _) => PatFlags::new(false, false, false),
            Pat::Datatype(_) | Pat::DatatypeValue(_) | Pat::DatatypeExcept(_, _) | Pat::List(_) => {
                PatFlags::new(false, true, false)
            }
        }
    }

    pub(crate) fn is_nullable(&self) -> bool {
        self.flags().nullable()
    }

    /// Whether text content matched against this pattern must be checked by its value; see
    /// [`PatFlags::TEXT_TYPED`].
    pub(crate) fn is_text_typed(&self) -> bool {
        self.flags().text_typed()
    }

    pub(crate) fn has_attributes(&self) -> bool {
        self.flags().has_attributes()
    }

    /// This pattern with each operand replaced by the result of applying `f` to it.
    fn map_operands(self, mut f: impl FnMut(PatId) -> PatId) -> Pat {
        match self {
            Pat::Choice(a, b, flags) => Pat::Choice(f(a), f(b), flags),
            Pat::Interleave(a, b, flags) => Pat::Interleave(f(a), f(b), flags),
            Pat::Group(a, b, flags) => Pat::Group(f(a), f(b), flags),
            Pat::After(a, b, flags) => Pat::After(f(a), f(b), flags),
            Pat::OneOrMore(a, flags) => Pat::OneOrMore(f(a), flags),
            Pat::Attribute(name, a) => Pat::Attribute(name, f(a)),
            Pat::Element(name, a) => Pat::Element(name, f(a)),
            Pat::DatatypeExcept(dt, a) => Pat::DatatypeExcept(dt, f(a)),
            Pat::List(a) => Pat::List(f(a)),
            Pat::Empty | Pat::Text | Pat::NotAllowed | Pat::Datatype(_) | Pat::DatatypeValue(_) => {
                self
            }
        }
    }
}

// ---------------------------------------------------------------------------
// Schema internals
// ---------------------------------------------------------------------------

pub(crate) type NameCache = HashMap<(PatId, NameKey), PatId>;

/// A schema compiled for validation.  It never changes once compiled, so any number of
/// [`Validator`](super::Validator)s can borrow it at once.  Each validator keeps its own
/// working state, so one `Schema` can serve validators on several threads: borrow it from
/// threads started with [`std::thread::scope`], or put it in an [`Arc`](std::sync::Arc) and
/// give each thread its own `.clone()` of the `Arc` to borrow from.
pub struct Schema {
    patterns: Box<[Pat]>,
    memo: HashMap<Pat, PatId>,
    span_map: HashMap<u16, Vec<SourceSpan>>,
    start: PatId,
    // Payloads referenced by `Pat` variants.  Entries are interned, so equal payloads share an
    // id.
    names: Box<[NameClass]>,
    datatypes: Box<[DatatypeMatcher]>,
    datatype_values: Box<[datatype::DatatypeValues]>,
    /// `names` compiled for matching, at the same indexes.
    matchers: Box<[NameMatcher]>,
    /// The names that `matchers` mention.
    schema_names: SchemaNames,
}

const _: () = {
    const fn assert_send_sync<T: Send + Sync>() {}
    assert_send_sync::<Schema>();
};

impl Schema {
    pub fn new(model: &model::Model) -> Result<Self, SchemaError> {
        let mut builder = SchemaBuilder::new();
        let start = compile_pattern(&mut builder, model, model.start_rule().pattern());
        if builder.overflowed {
            return Err(SchemaError::TooManyPatterns);
        }
        builder.finalize(start)
    }

    pub(crate) fn start(&self) -> PatId {
        self.start
    }

    pub(crate) fn len(&self) -> usize {
        self.patterns.len()
    }

    pub(crate) fn pattern(&self, id: usize) -> &Pat {
        &self.patterns[id]
    }

    /// The canonical id of a compiled pattern, which differs from its own for a resolved `Ref`
    /// slot.
    pub(crate) fn canonical(&self, p: &Pat) -> Option<PatId> {
        self.memo.get(p).copied()
    }

    pub(crate) fn spans(&self, id: usize) -> Option<&Vec<SourceSpan>> {
        self.span_map.get(&(id as u16))
    }
}

/// The patterns of one validator: the compiled schema's, followed by those derived from them
/// during validation, and what has been cached about them.
pub(crate) struct Inner {
    pub(crate) memo: HashMap<Pat, PatId>,
    pub(crate) patterns: Vec<Pat>,
    /// The table length at which to compact it next.
    compact_at: usize,

    // Our implementation of https://relaxng.org/jclark/derivative.html#Memoization

    // Persistent cross-call memo: (input PatId, name) -> result PatId
    pub(crate) start_tag_open_cache: NameCache,
    // Persistent cross-call memo: input PatId -> result PatId
    pub(crate) start_tag_close_cache: HashMap<PatId, PatId>,
    // Persistent cross-call memo: input PatId -> result PatId (Vec indexed by PatId.0)
    pub(crate) mixed_text_cache: Vec<Option<PatId>>,
    // Persistent cross-call memo: (input PatId, name) -> result PatId
    pub(crate) start_att_cache: NameCache,
    // Persistent cross-call memo for whitespace-only (including empty) text: input PatId ->
    // result PatId (Vec indexed by PatId.0).  Only holds results that are the same for every
    // whitespace-only string, i.e. that did not consult a datatype, so it is keyed on the
    // pattern alone and bounded by the pattern table.
    pub(crate) whitespace_text_cache: Vec<Option<PatId>>,
}

impl Inner {
    fn new(compiled: &Schema) -> Inner {
        Inner {
            memo: compiled.memo.clone(),
            patterns: compiled.patterns.to_vec(),
            compact_at: MAX_PATTERNS - SPARE,
            start_tag_open_cache: Default::default(),
            start_tag_close_cache: Default::default(),
            mixed_text_cache: Default::default(),
            start_att_cache: Default::default(),
            whitespace_text_cache: Default::default(),
        }
    }
}

/// A validator's working state over a [`Schema`].
pub(crate) struct PatternStore<'s> {
    pub(crate) compiled: &'s Schema,
    pub(crate) inner: RefCell<Inner>,
    /// One bit per compiled pattern, set when validation matches it.
    pub(crate) coverage: Option<Box<[Cell<u64>]>>,
}

impl<'s> PatternStore<'s> {
    pub(crate) fn new(compiled: &'s Schema) -> PatternStore<'s> {
        PatternStore {
            compiled,
            inner: RefCell::new(Inner::new(compiled)),
            coverage: None,
        }
    }

    pub(crate) fn enable_coverage(&mut self) {
        let words = self.compiled.len().div_ceil(64);
        self.coverage = Some((0..words).map(|_| Cell::new(0)).collect());
    }
}

impl PatternStore<'_> {
    pub(crate) fn name_class(&self, id: NameClassId) -> &NameClass {
        &self.compiled.names[id.0 as usize]
    }
    pub(crate) fn name_matcher(&self, id: NameClassId) -> &NameMatcher {
        &self.compiled.matchers[id.0 as usize]
    }
    pub(crate) fn datatype(&self, id: DatatypeId) -> &datatype::Datatypes {
        self.datatype_matcher(id).datatype()
    }
    pub(crate) fn datatype_matcher(&self, id: DatatypeId) -> &DatatypeMatcher {
        &self.compiled.datatypes[id.0 as usize]
    }
    pub(crate) fn datatype_value(&self, id: DatatypeValueId) -> &datatype::DatatypeValues {
        &self.compiled.datatype_values[id.0 as usize]
    }
    pub(crate) fn schema_names(&self) -> &SchemaNames {
        &self.compiled.schema_names
    }

    pub(crate) fn push(&self, p: Pat) -> Result<PatId, Overflow> {
        let mut inner = self.inner.borrow_mut();
        if let Some(id) = inner.memo.get(&p) {
            Ok(*id)
        } else if inner.patterns.len() >= MAX_PATTERNS {
            Err(Overflow)
        } else {
            let id = PatId(inner.patterns.len() as u16);
            inner.memo.insert(p, id);
            inner.patterns.push(p);
            Ok(id)
        }
    }

    /// To be called before each document, so that the table can be compacted for it, however
    /// little that gained for the last one.
    pub(crate) fn start_document(&self) {
        self.inner.borrow_mut().compact_at = MAX_PATTERNS - SPARE;
    }

    /// Whether to [`compact`](Self::compact) the pattern table at the next opportunity.
    pub(crate) fn needs_compacting(&mut self) -> bool {
        let inner = self.inner.get_mut();
        inner.patterns.len() >= inner.compact_at
    }

    /// Makes room in the pattern table by discarding every derived pattern that `position` is not
    /// built from, and everything cached.  Returns the new id of `position`.  Any other `PatId`
    /// created during validation is invalid afterwards.
    ///
    /// Validation usually moves on from nearly all the patterns it derives, so this tends to leave
    /// little more than the compiled schema.
    #[cold]
    pub(crate) fn compact(&self, position: PatId) -> PatId {
        let compiled = self.compiled.len();
        let inner = &mut *self.inner.borrow_mut();
        let derived = inner.patterns.split_off(compiled);

        // The position of a derived pattern in `derived`
        let index = |id: PatId| (id.0 as usize).checked_sub(compiled);

        // A derived pattern is newer than its operands, so going from the newest to the oldest
        // visits every use of a pattern before the pattern itself.
        let mut in_use = vec![false; derived.len()];
        let mark = |in_use: &mut [bool], id| {
            if let Some(i) = index(id) {
                in_use[i] = true;
            }
            id
        };
        mark(&mut in_use, position);
        for (i, pat) in derived.iter().enumerate().rev() {
            if in_use[i] {
                pat.map_operands(|id| mark(&mut in_use, id));
            }
        }

        inner.memo.retain(|_, id| index(*id).is_none());
        inner.start_tag_open_cache.clear();
        inner.start_tag_close_cache.clear();
        inner.mixed_text_cache.clear();
        inner.start_att_cache.clear();
        inner.whitespace_text_cache.clear();

        // Going from the oldest to the newest, operands have their new ids before they are needed.
        let mut new_ids = vec![PAT_NOT_ALLOWED; derived.len()];
        let renumber = |new_ids: &[PatId], id| index(id).map_or(id, |i| new_ids[i]);
        for (i, pat) in derived.into_iter().enumerate() {
            if in_use[i] {
                let pat = pat.map_operands(|id| renumber(&new_ids, id));
                new_ids[i] = PatId(inner.patterns.len() as u16);
                inner.memo.insert(pat, new_ids[i]);
                inner.patterns.push(pat);
            }
        }
        // If that made little room, let the table fill up rather than compact it for every tag
        inner.compact_at = (MAX_PATTERNS - SPARE).max(inner.patterns.len() + SPARE);
        renumber(&new_ids, position)
    }

    #[inline(always)]
    pub(crate) fn mark_covered(&self, id: PatId) {
        if let Some(bits) = &self.coverage {
            let limit = self.compiled.len();
            let idx = id.0 as usize;
            if idx < limit {
                set_bit(bits, idx);
            }
            // Resolved Ref placeholders hold a copy of the original pattern,
            // but the memo maps the pattern to its canonical PatId.  Mark both
            // so that coverage_report() (which iterates by canonical PatId)
            // sees the hit.
            let inner = self.inner.borrow();
            if let Some(&canonical) = inner.memo.get(&inner.patterns[idx]) {
                let cidx = canonical.0 as usize;
                if cidx < limit && cidx != idx {
                    set_bit(bits, cidx);
                }
            }
        }
    }

    /// Builds `left | right`, normalised so that no leaf appears twice and no two `After` leaves
    /// have the same first operand: `After(p, x) | After(p, y)` becomes `After(p, x | y)`.
    ///
    /// Duplicate leaves arise when the same sub-pattern is reached by several derivative paths
    /// (e.g. interleaved alternatives sharing a common attribute), and would otherwise accumulate.
    /// Without merging `After`s, a recursive element that can match at two places in its parent,
    /// followed by different things, doubles the number of leaves at each level of nesting, and
    /// validation time grows exponentially with depth.  With it, the top level of a state has at
    /// most one leaf per distinct element content.
    ///
    /// The `After`s within `x | y` are left unmerged until [`Self::merge_exposed`].  Merging them
    /// here would merge the continuations of those in turn, and so on out to the root, repeating
    /// the same merges a number of times that grows exponentially with depth.
    pub(crate) fn choice(&self, left: PatId, right: PatId) -> Result<PatId, Overflow> {
        match (self.patt(left), self.patt(right)) {
            (Pat::NotAllowed, _) => return Ok(right),
            (_, Pat::NotAllowed) => return Ok(left),
            _ if left == right => return Ok(left),
            (Pat::Choice(..), _) | (_, Pat::Choice(..)) => {}
            (Pat::After(p, _, _), Pat::After(q, _, _)) if p == q => {}
            // Two distinct leaves, so there is nothing to normalise.
            (l, r) => {
                return self.push(Pat::Choice(
                    left,
                    right,
                    PatFlags::choice(l.flags(), r.flags()),
                ));
            }
        }
        self.merge_afters(self.distinct_leaves(&[left, right]))
    }

    /// Normalises, as [`Self::choice`] does, what followed an element that has now ended.
    pub(crate) fn merge_exposed(&self, continuation: PatId) -> Result<PatId, Overflow> {
        if self.is_merged(continuation) {
            Ok(continuation)
        } else {
            self.merge_afters(self.distinct_leaves(&[continuation]))
        }
    }

    /// Whether all the `After` leaves are known to have different first operands.  This is nearly
    /// always so, and worth checking without allocating since it is done for every end tag.
    fn is_merged(&self, mut id: PatId) -> bool {
        let inner = self.inner.borrow();
        let mut heads = [PAT_NOT_ALLOWED; 8];
        let mut len = 0;
        loop {
            let (leaf, rest) = match inner.patterns[id.0 as usize] {
                Pat::Choice(l, r, _) => (l, Some(r)),
                _ if len == 0 => return true,
                _ => (id, None),
            };
            match inner.patterns[leaf.0 as usize] {
                Pat::After(p, _, _) => {
                    if len == heads.len() || heads[..len].contains(&p) {
                        return false;
                    }
                    heads[len] = p;
                    len += 1;
                }
                Pat::Choice(..) => return false,
                _ => {}
            }
            match rest {
                Some(rest) => id = rest,
                None => return true,
            }
        }
    }

    fn merge_afters(&self, leaves: Vec<PatId>) -> Result<PatId, Overflow> {
        // The index in `merged` of the `After` leaf with each first operand.
        let mut by_head: HashMap<PatId, usize> = HashMap::new();
        let mut merged: Vec<PatId> = Vec::with_capacity(leaves.len());
        for leaf in leaves {
            if let Pat::After(p, k, _) = self.patt(leaf) {
                if let Some(&i) = by_head.get(&p) {
                    let Pat::After(_, k0, _) = self.patt(merged[i]) else {
                        unreachable!("by_head only indexes After leaves")
                    };
                    let k = self.choice_of(self.distinct_leaves(&[k0, k]))?;
                    merged[i] = self.after(p, k)?;
                    continue;
                }
                by_head.insert(p, merged.len());
            }
            merged.push(leaf);
        }
        self.choice_of(merged)
    }

    fn choice_of(&self, leaves: Vec<PatId>) -> Result<PatId, Overflow> {
        // Nest to the right, as `compile_pattern` does.  Deriving a compiled choice builds up
        // the result from its last alternative, so nesting to the left would make new patterns
        // for all the alternatives so far at every step.
        let mut leaves = leaves.into_iter().rev();
        let last = leaves.next().expect("a choice has at least one leaf");
        leaves.try_fold(last, |acc, l| {
            let flags = PatFlags::choice(self.patt(l).flags(), self.patt(acc).flags());
            self.push(Pat::Choice(l, acc, flags))
        })
    }

    fn distinct_leaves(&self, choices: &[PatId]) -> Vec<PatId> {
        let inner = self.inner.borrow();
        let mut leaves = Vec::new();
        for id in choices {
            Self::collect_leaves(*id, &inner, &mut leaves);
        }
        let mut seen = HashSet::new();
        leaves.retain(|leaf| seen.insert(*leaf));
        leaves
    }

    // Traverses a Choice tree and appends every leaf PatId to `out`, left to right.
    fn collect_leaves(id: PatId, inner: &Inner, out: &mut Vec<PatId>) {
        match &inner.patterns[id.0 as usize] {
            Pat::Choice(l, r, _) => {
                Self::collect_leaves(*l, inner, out);
                Self::collect_leaves(*r, inner, out);
            }
            _ => out.push(id),
        }
    }

    pub(crate) fn interleave(&self, left: PatId, right: PatId) -> Result<PatId, Overflow> {
        match (self.patt(left), self.patt(right)) {
            (Pat::NotAllowed, _) => Ok(self.not_allowed()),
            (_, Pat::NotAllowed) => Ok(self.not_allowed()),
            (Pat::Empty, _) => Ok(right),
            (_, Pat::Empty) => Ok(left),
            (l, r) => self.push(Pat::Interleave(
                left,
                right,
                PatFlags::group(l.flags(), r.flags()),
            )),
        }
    }

    pub(crate) fn group(&self, left: PatId, right: PatId) -> Result<PatId, Overflow> {
        match (self.patt(left), self.patt(right)) {
            (Pat::NotAllowed, _) => Ok(self.not_allowed()),
            (_, Pat::NotAllowed) => Ok(self.not_allowed()),
            (Pat::Empty, _) => Ok(right),
            (_, Pat::Empty) => Ok(left),
            (l, r) => self.push(Pat::Group(
                left,
                right,
                PatFlags::group(l.flags(), r.flags()),
            )),
        }
    }

    pub(crate) fn after(&self, p1: PatId, p2: PatId) -> Result<PatId, Overflow> {
        match (self.patt(p1), self.patt(p2)) {
            (Pat::NotAllowed, _) | (_, Pat::NotAllowed) => Ok(self.not_allowed()),
            (a, _) => self.push(Pat::After(p1, p2, PatFlags::after(a.flags()))),
        }
    }

    pub(crate) fn empty(&self) -> PatId {
        PAT_EMPTY
    }
    pub(crate) fn text(&self) -> PatId {
        PAT_TEXT
    }
    pub(crate) fn not_allowed(&self) -> PatId {
        PAT_NOT_ALLOWED
    }
    pub(crate) fn one_or_more(&self, pattern: PatId) -> Result<PatId, Overflow> {
        match self.patt(pattern) {
            Pat::NotAllowed => Ok(self.not_allowed()),
            p => self.push(Pat::OneOrMore(pattern, p.flags())),
        }
    }
    #[inline]
    pub(crate) fn patt(&self, id: PatId) -> Pat {
        self.inner.borrow().patterns[id.0 as usize]
    }

    #[allow(unused)]
    pub(crate) fn d(&self, pat: PatId) -> Result<(), io::Error> {
        let mut o = io::stdout();
        self.dumpy(pat, &mut o)
    }

    pub(crate) fn dumpy<W: io::Write>(&self, pat: PatId, w: &mut W) -> Result<(), io::Error> {
        let mut seen = HashSet::new();
        self.dumpy_dump(0, pat, w, &mut seen)
    }

    pub(crate) fn dumpy_dump<W: io::Write>(
        &self,
        depth: usize,
        pat: PatId,
        w: &mut W,
        seen: &mut HashSet<PatId>,
    ) -> Result<(), io::Error> {
        for _ in 0..depth {
            w.write_all(b"  ")?;
        }
        if seen.insert(pat) {
            match self.patt(pat) {
                Pat::Choice(p1, p2, _) => {
                    writeln!(w, "Choice{}(", pat.0)?;
                    self.dumpy_dump(depth + 1, p1, w, seen)?;
                    self.dumpy_dump(depth + 1, p2, w, seen)?;
                    for _ in 0..depth {
                        w.write_all(b"  ")?;
                    }
                    writeln!(w, ")")
                }
                Pat::Interleave(p1, p2, _) => {
                    writeln!(w, "Interleave{}(", pat.0)?;
                    self.dumpy_dump(depth + 1, p1, w, seen)?;
                    self.dumpy_dump(depth + 1, p2, w, seen)?;
                    for _ in 0..depth {
                        w.write_all(b"  ")?;
                    }
                    writeln!(w, ")")
                }
                Pat::Group(p1, p2, _) => {
                    writeln!(w, "Group{}(", pat.0)?;
                    self.dumpy_dump(depth + 1, p1, w, seen)?;
                    self.dumpy_dump(depth + 1, p2, w, seen)?;
                    for _ in 0..depth {
                        w.write_all(b"  ")?;
                    }
                    writeln!(w, ")")
                }
                Pat::OneOrMore(p, _) => {
                    writeln!(w, "OneOrMany{}(", pat.0)?;
                    self.dumpy_dump(depth + 1, p, w, seen)?;
                    for _ in 0..depth {
                        w.write_all(b"  ")?;
                    }
                    writeln!(w, ")")
                }
                Pat::Empty => {
                    writeln!(w, "Empty{}", pat.0)
                }
                Pat::Text => {
                    writeln!(w, "Text{}", pat.0)
                }
                Pat::NotAllowed => {
                    writeln!(w, "NotAllowed{}", pat.0)
                }
                Pat::Attribute(nc, p) => {
                    writeln!(w, "Att{}({:?}=", pat.0, self.name_class(nc))?;
                    self.dumpy_dump(depth + 1, p, w, seen)?;
                    for _ in 0..depth {
                        w.write_all(b"  ")?;
                    }
                    writeln!(w, ")")
                }
                Pat::Element(nc, p) => {
                    writeln!(w, "Elem{}({:?}=", pat.0, self.name_class(nc))?;
                    self.dumpy_dump(depth + 1, p, w, seen)?;
                    for _ in 0..depth {
                        w.write_all(b"  ")?;
                    }
                    writeln!(w, ")")
                }
                Pat::Datatype(dt) => {
                    writeln!(w, "{:?}{}", self.datatype(dt), pat.0)
                }
                Pat::DatatypeValue(dt) => {
                    writeln!(w, "{:?}{}", self.datatype_value(dt), pat.0)
                }
                Pat::DatatypeExcept(dt, p) => {
                    writeln!(w, "{:?}{}-", self.datatype(dt), pat.0)?;
                    self.dumpy_dump(depth + 1, p, w, seen)
                }
                Pat::List(p) => {
                    writeln!(w, "List{}(", pat.0)?;
                    self.dumpy_dump(depth + 1, p, w, seen)?;
                    for _ in 0..depth {
                        w.write_all(b"  ")?;
                    }
                    writeln!(w, ")")
                }
                Pat::After(p1, p2, _) => {
                    writeln!(w, "After{}(", pat.0)?;
                    self.dumpy_dump(depth + 1, p1, w, seen)?;
                    self.dumpy_dump(depth + 1, p2, w, seen)?;
                    for _ in 0..depth {
                        w.write_all(b"  ")?;
                    }
                    writeln!(w, ")")
                }
            }
        } else {
            match self.patt(pat) {
                Pat::Choice(_p1, _p2, _) => {
                    writeln!(w, "Choice{}!", pat.0)
                }
                Pat::Interleave(_p1, _p2, _) => {
                    writeln!(w, "Interleave{}!", pat.0)
                }
                Pat::Group(_p1, _p2, _) => {
                    writeln!(w, "Group{}!", pat.0)
                }
                Pat::OneOrMore(_p, _) => {
                    writeln!(w, "OneOrMany{}!", pat.0)
                }
                Pat::Empty => {
                    writeln!(w, "Empty{}!", pat.0)
                }
                Pat::Text => {
                    writeln!(w, "Text{}!", pat.0)
                }
                Pat::NotAllowed => {
                    writeln!(w, "NotAllowed{}!", pat.0)
                }
                Pat::Attribute(_nc, _p) => {
                    writeln!(w, "Att{}!", pat.0)
                }
                Pat::Element(_nc, _p) => {
                    writeln!(w, "Elem{}!", pat.0)
                }
                Pat::Datatype(dt) => {
                    writeln!(w, "{:?}{}!", self.datatype(dt), pat.0)
                }
                Pat::DatatypeValue(dt) => {
                    writeln!(w, "{:?}{}!", self.datatype_value(dt), pat.0)
                }
                Pat::DatatypeExcept(dt, _p) => {
                    writeln!(w, "{:?}{}!", self.datatype(dt), pat.0)
                }
                Pat::List(_p) => {
                    writeln!(w, "List{}!", pat.0)
                }
                Pat::After(_p1, _p2, _) => {
                    writeln!(w, "After{}!", pat.0)
                }
            }
        }
    }
}

// ---------------------------------------------------------------------------
// Schema builder (compile-time)
// ---------------------------------------------------------------------------

#[derive(Clone, Copy)]
enum RefState {
    /// Still being compiled, with the slot reserved for it if it has been referenced meanwhile.
    InProgress(Option<PatId>),
    Done(PatId),
}

/// Build-time state for compiling a relaxng-model schema into the internal
/// pattern representation.  Uses `Vec<Option<Pat>>` so that a `Ref` back to a
/// definition still being compiled can reserve a slot (`None`) for it.  After
/// compilation, `finalize()` converts to `Vec<Pat>`.
///
/// Composite patterns are built with default flags, since an operand may be a slot not yet
/// filled; `finalize()` computes them all once every slot is resolved.
struct SchemaBuilder {
    memo: HashMap<Pat, PatId>,
    patterns: Vec<Option<Pat>>,
    /// The patterns that match nothing but attributes.
    only_attributes: HashSet<PatId>,
    names: Interner<NameClass>,
    datatypes: Interner<datatype::Datatypes>,
    datatype_values: Interner<datatype::DatatypeValues>,
    refs: HashMap<PatRef, RefState>,
    span_map: HashMap<u16, Vec<SourceSpan>>,
    /// Deferred `(placeholder, target)` pairs where the target was still an
    /// unresolved slot at the time `resolve_slot` was called (mutual recursion).
    deferred: Vec<(PatId, PatId)>,
    /// Set to true if the pattern limit (2^16) was exceeded during compilation.
    overflowed: bool,
}

impl SchemaBuilder {
    fn new() -> Self {
        let mut memo = HashMap::new();
        let patterns = vec![
            Some(Pat::NotAllowed), // PAT_NOT_ALLOWED = 0
            Some(Pat::Empty),      // PAT_EMPTY = 1
            Some(Pat::Text),       // PAT_TEXT = 2
        ];
        memo.insert(Pat::NotAllowed, PAT_NOT_ALLOWED);
        memo.insert(Pat::Empty, PAT_EMPTY);
        memo.insert(Pat::Text, PAT_TEXT);
        SchemaBuilder {
            memo,
            patterns,
            only_attributes: HashSet::from_iter([PAT_EMPTY]),
            names: Interner::default(),
            datatypes: Interner::default(),
            datatype_values: Interner::default(),
            refs: HashMap::new(),
            span_map: HashMap::new(),
            deferred: Vec::new(),
            overflowed: false,
        }
    }

    fn push(&mut self, p: Pat) -> PatId {
        if self.patterns.len() > 0xffff {
            self.overflowed = true;
            return PAT_NOT_ALLOWED;
        }
        if let Some(id) = self.memo.get(&p) {
            *id
        } else {
            let id = PatId(self.patterns.len() as u16);
            self.memo.insert(p, id);
            self.patterns.push(Some(p));
            let only_attributes = match p {
                Pat::Attribute(..) => true,
                Pat::Choice(a, b, _) | Pat::Interleave(a, b, _) | Pat::Group(a, b, _) => {
                    self.only_attributes.contains(&a) && self.only_attributes.contains(&b)
                }
                Pat::OneOrMore(a, _) => self.only_attributes.contains(&a),
                _ => false,
            };
            if only_attributes {
                self.only_attributes.insert(id);
            }
            id
        }
    }

    fn try_patt(&self, id: PatId) -> Option<&Pat> {
        self.patterns[id.0 as usize].as_ref()
    }

    fn record_source_span(&mut self, id: PatId, span: SourceSpan) {
        self.span_map.entry(id.0).or_default().push(span);
    }

    fn choice(&mut self, left: PatId, right: PatId) -> PatId {
        match (self.try_patt(left), self.try_patt(right)) {
            (Some(Pat::NotAllowed), _) => right,
            (_, Some(Pat::NotAllowed)) => left,
            _ if left == right => left,
            _ => self.push(Pat::Choice(left, right, PatFlags::default())),
        }
    }

    fn interleave(&mut self, left: PatId, right: PatId) -> PatId {
        match (self.try_patt(left), self.try_patt(right)) {
            (Some(Pat::NotAllowed), _) | (_, Some(Pat::NotAllowed)) => self.not_allowed(),
            (Some(Pat::Empty), _) => right,
            (_, Some(Pat::Empty)) => left,
            _ => self.push(Pat::Interleave(left, right, PatFlags::default())),
        }
    }

    fn group(&mut self, left: PatId, right: PatId) -> PatId {
        match (self.try_patt(left), self.try_patt(right)) {
            (Some(Pat::NotAllowed), _) | (_, Some(Pat::NotAllowed)) => self.not_allowed(),
            (Some(Pat::Empty), _) => right,
            (_, Some(Pat::Empty)) => left,
            _ => self.push(Pat::Group(left, right, PatFlags::default())),
        }
    }

    fn one_or_more(&mut self, pattern: PatId) -> PatId {
        if let Some(Pat::NotAllowed) = self.try_patt(pattern) {
            return self.not_allowed();
        }
        self.push(Pat::OneOrMore(pattern, PatFlags::default()))
    }

    fn mixed(&mut self, pattern: PatId) -> PatId {
        let text = self.text();
        self.interleave(pattern, text)
    }

    fn empty(&mut self) -> PatId {
        PAT_EMPTY
    }

    fn text(&mut self) -> PatId {
        PAT_TEXT
    }

    fn not_allowed(&mut self) -> PatId {
        PAT_NOT_ALLOWED
    }

    // Interning fails only if a table outgrows the `u16` id space; flag that like pattern overflow.
    fn attribute(&mut self, name: NameClass, p: PatId) -> PatId {
        let Some(name) = self.names.intern(name) else {
            self.overflowed = true;
            return PAT_NOT_ALLOWED;
        };
        self.push(Pat::Attribute(NameClassId(name), p))
    }

    fn element(&mut self, name: NameClass, p: PatId) -> PatId {
        let Some(name) = self.names.intern(name) else {
            self.overflowed = true;
            return PAT_NOT_ALLOWED;
        };
        self.push(Pat::Element(NameClassId(name), p))
    }

    fn datatype_value(&mut self, dt: datatype::DatatypeValues) -> PatId {
        let Some(dt) = self.datatype_values.intern(dt) else {
            self.overflowed = true;
            return PAT_NOT_ALLOWED;
        };
        self.push(Pat::DatatypeValue(DatatypeValueId(dt)))
    }

    fn datatype_name(&mut self, dt: datatype::Datatypes, except: Option<PatId>) -> PatId {
        let Some(dt) = self.datatypes.intern(dt) else {
            self.overflowed = true;
            return PAT_NOT_ALLOWED;
        };
        let dt = DatatypeId(dt);
        if let Some(except) = except {
            self.push(Pat::DatatypeExcept(dt, except))
        } else {
            self.push(Pat::Datatype(dt))
        }
    }

    fn list(&mut self, p: PatId) -> PatId {
        self.push(Pat::List(p))
    }

    /// The pattern `define` compiles to, if known, reserving a slot if it is still being compiled.
    /// Returns `None` if this is the first reference, and the caller must compile the definition
    /// and pass the result to [`Self::finish_ref`].
    fn begin_ref(&mut self, define: PatRef) -> Option<PatId> {
        match self.refs.get(&define) {
            None => {
                self.refs.insert(define, RefState::InProgress(None));
                None
            }
            Some(RefState::Done(id) | RefState::InProgress(Some(id))) => Some(*id),
            Some(RefState::InProgress(None)) => {
                let slot = self.reserve_slot();
                self.refs.insert(define, RefState::InProgress(Some(slot)));
                Some(slot)
            }
        }
    }

    fn finish_ref(&mut self, define: PatRef, body: PatId) -> PatId {
        let id = match self.refs.get(&define) {
            Some(RefState::InProgress(Some(slot))) => self.resolve_slot(*slot, body),
            _ => body,
        };
        self.refs.insert(define, RefState::Done(id));
        id
    }

    fn reserve_slot(&mut self) -> PatId {
        if self.patterns.len() > 0xffff {
            self.overflowed = true;
            return PAT_NOT_ALLOWED;
        }
        let slot = PatId(self.patterns.len() as u16);
        self.patterns.push(None);
        slot
    }

    /// Fills `slot` with the pattern `body`, and returns the id to use for it from now on.
    fn resolve_slot(&mut self, slot: PatId, body: PatId) -> PatId {
        if self.overflowed || slot == body {
            return body;
        }
        assert!(
            self.patterns[slot.0 as usize].is_none(),
            "slot {} already resolved",
            slot.0
        );
        let Some(pat) = self.patterns[body.0 as usize] else {
            // The body is itself an unresolved slot; defer resolution until finalize().
            self.deferred.push((slot, body));
            return body;
        };
        self.patterns[slot.0 as usize] = Some(pat);
        let is_last = body.0 as usize + 1 == self.patterns.len();
        if body.0 < slot.0 || !is_last {
            return body;
        }
        // Operands precede the patterns that use them, so nothing in the table refers to the
        // last entry yet and it can move into the slot.
        self.patterns.pop();
        self.only_attributes.remove(&body);
        self.memo.insert(pat, slot);
        if let Some(spans) = self.span_map.remove(&body.0) {
            self.span_map.insert(slot.0, spans);
        }
        for state in self.refs.values_mut() {
            if matches!(state, RefState::Done(id) if *id == body) {
                *state = RefState::Done(slot);
            }
        }
        slot
    }

    fn finalize(mut self, start: PatId) -> Result<Schema, SchemaError> {
        // Resolve deferred placeholders from mutual recursion.  Iterate until
        // no more progress is made to handle chains (A→B→C).
        let mut made_progress = true;
        while made_progress {
            made_progress = false;
            self.deferred.retain(|&(placeholder, target)| {
                if let Some(pat) = self.patterns[target.0 as usize] {
                    self.patterns[placeholder.0 as usize] = Some(pat);
                    made_progress = true;
                    false // resolved, remove from list
                } else {
                    true // still unresolved, keep
                }
            });
        }
        let mut patterns: Vec<Pat> = self
            .patterns
            .into_iter()
            .enumerate()
            .map(|(i, p)| p.unwrap_or_else(|| panic!("unresolved slot at index {}", i)))
            .collect();
        compute_flags(&mut patterns);
        // The flags are part of each key, so rekey the memo by the completed patterns.  Each
        // id keeps its place; a resolved `Ref` slot (not itself in the memo) holds a copy of its
        // target and so gets the same flags, keeping its lookup working.
        let memo = self
            .memo
            .into_values()
            .map(|id| (patterns[id.0 as usize], id))
            .collect();
        let names = self.names.into_table();
        let mut schema_names = SchemaNames::default();
        let matchers = names
            .iter()
            .map(|nc| NameMatcher::compile(nc, &mut schema_names))
            .collect();
        let datatypes = self
            .datatypes
            .into_table()
            .into_iter()
            .map(DatatypeMatcher::new)
            .collect::<Result<_, _>>()
            .map_err(|(span, error)| SchemaError::Regex { span, error })?;
        Ok(Schema {
            patterns: patterns.into_boxed_slice(),
            memo,
            span_map: self.span_map,
            start,
            names,
            datatypes,
            datatype_values: self.datatype_values.into_table(),
            matchers,
            schema_names,
        })
    }
}

/// Sets every composite pattern's flags from its operands' flags.
///
/// The builder cannot compute flags as it goes, since an operand may be a `Ref` slot not yet
/// resolved (a definition reached again from within its own body), so it leaves them unset.
/// Every slot is resolved by now, so computing them here makes every pattern's flags right
/// before any document is validated, and patterns derived later inherit correct flags from
/// their operands.
///
/// Operands are visited before the patterns that use them.  The graph is acyclic apart from
/// paths through `Element`, whose flags do not depend on its content, so flags are only read
/// across `Element` boundaries without being followed.  An explicit stack keeps deep schemas
/// from overflowing the call stack.
fn compute_flags(patterns: &mut [Pat]) {
    fn flag_operands(p: &Pat) -> (Option<PatId>, Option<PatId>) {
        match *p {
            Pat::Choice(a, b, _) | Pat::Interleave(a, b, _) | Pat::Group(a, b, _) => {
                (Some(a), Some(b))
            }
            Pat::OneOrMore(a, _) | Pat::After(a, _, _) => (Some(a), None),
            _ => (None, None),
        }
    }

    const UNVISITED: u8 = 0;
    const VISITING: u8 = 1;
    const DONE: u8 = 2;
    let mut state = vec![UNVISITED; patterns.len()];
    let mut stack = Vec::new();
    for root in 0..patterns.len() {
        if state[root] != UNVISITED {
            continue;
        }
        stack.push(root);
        while let Some(&i) = stack.last() {
            match state[i] {
                UNVISITED => {
                    state[i] = VISITING;
                    let (a, b) = flag_operands(&patterns[i]);
                    for op in [a, b].into_iter().flatten() {
                        if state[op.0 as usize] == UNVISITED {
                            stack.push(op.0 as usize);
                        }
                    }
                }
                VISITING => {
                    // All operands are now done (or, were there a cycle, still in progress
                    // further down the stack and read as they stand).
                    let f = |id: PatId| patterns[id.0 as usize].flags();
                    patterns[i] = match patterns[i] {
                        Pat::Choice(a, b, _) => Pat::Choice(a, b, PatFlags::choice(f(a), f(b))),
                        Pat::Interleave(a, b, _) => {
                            Pat::Interleave(a, b, PatFlags::group(f(a), f(b)))
                        }
                        Pat::Group(a, b, _) => Pat::Group(a, b, PatFlags::group(f(a), f(b))),
                        Pat::OneOrMore(a, _) => Pat::OneOrMore(a, f(a)),
                        Pat::After(a, b, _) => Pat::After(a, b, PatFlags::after(f(a))),
                        p => p,
                    };
                    state[i] = DONE;
                    stack.pop();
                }
                _ => {
                    // Pushed again by another user before its first visit completed
                    stack.pop();
                }
            }
        }
    }
}

// ---------------------------------------------------------------------------
// Schema compilation
// ---------------------------------------------------------------------------

/// Balanced, as matching an operand makes new patterns for all those above it.
fn balanced_interleave(s: &mut SchemaBuilder, mut ids: Vec<PatId>) -> PatId {
    while ids.len() > 1 {
        ids = ids
            .chunks(2)
            .map(|pair| match *pair {
                [a, b] => s.interleave(a, b),
                _ => pair[0],
            })
            .collect();
    }
    ids.pop().unwrap_or(PAT_EMPTY)
}

fn compile_pattern(s: &mut SchemaBuilder, defs: &model::Model, p: &model::Pattern) -> PatId {
    match p {
        model::Pattern::Choice(v, _) => {
            let mut iter = v.iter().rev();
            let mut right = compile_pattern(s, defs, iter.next().unwrap());
            for left in iter {
                let l = compile_pattern(s, defs, left);
                right = s.choice(l, right);
            }
            right
        }
        model::Pattern::Interleave(v, _) => {
            let ids = v.iter().map(|p| compile_pattern(s, defs, p)).collect();
            balanced_interleave(s, ids)
        }
        model::Pattern::Group(v, _) => {
            // Attributes have no order, so can be interleaved to benefit from the balancing
            let ids: Vec<PatId> = v.iter().map(|p| compile_pattern(s, defs, p)).collect();
            let (attributes, content): (Vec<PatId>, Vec<PatId>) = ids
                .into_iter()
                .partition(|id| s.only_attributes.contains(id));
            let mut right = s.empty();
            for left in content.into_iter().rev() {
                right = s.group(left, right);
            }
            let attributes = balanced_interleave(s, attributes);
            s.group(attributes, right)
        }
        model::Pattern::Mixed(p, _) => {
            let inner = compile_pattern(s, defs, p);
            s.mixed(inner)
        }
        model::Pattern::Empty(_) => s.empty(),
        model::Pattern::Text(span) => {
            let id = s.text();
            s.record_source_span(id, *span);
            id
        }
        model::Pattern::NotAllowed(_) => s.not_allowed(),
        model::Pattern::Optional(p, _) => {
            let inner = compile_pattern(s, defs, p);
            let empty = s.empty();
            s.choice(inner, empty)
        }
        model::Pattern::ZeroOrMore(p, _) => {
            let inner = compile_pattern(s, defs, p);
            let one = s.one_or_more(inner);
            let empty = s.empty();
            s.choice(one, empty)
        }
        model::Pattern::OneOrMore(p, _) => {
            let inner = compile_pattern(s, defs, p);
            s.one_or_more(inner)
        }
        model::Pattern::Attribute(name, p, span, _) => {
            let content = compile_pattern(s, defs, p);
            let id = s.attribute(name.clone(), content);
            s.record_source_span(id, *span);
            id
        }
        model::Pattern::Element(name, p, span, _) => {
            let content = compile_pattern(s, defs, p);
            let id = s.element(name.clone(), content);
            s.record_source_span(id, *span);
            id
        }
        model::Pattern::Ref(whence, name, r) => {
            if let Some(id) = s.begin_ref(*r) {
                return id;
            }
            let Some(thing) = defs.get(*r) else {
                panic!("Somehow definition for {name:#?} is missing, used in {whence:?}")
            };
            let body = compile_pattern(s, defs, thing.pattern());
            s.finish_ref(*r, body)
        }
        model::Pattern::DatatypeValue { datatype, span } => {
            let id = s.datatype_value(datatype.clone());
            s.record_source_span(id, *span);
            id
        }
        model::Pattern::DatatypeName {
            datatype,
            except,
            span,
        } => {
            let except_id = except.as_ref().map(|e| compile_pattern(s, defs, e));
            let id = s.datatype_name(datatype.clone(), except_id);
            s.record_source_span(id, *span);
            id
        }
        model::Pattern::List(p, _) => {
            let inner = compile_pattern(s, defs, p);
            s.list(inner)
        }
    }
}

fn set_bit(bits: &[Cell<u64>], idx: usize) {
    let word = &bits[idx / 64];
    word.set(word.get() | 1u64 << (idx % 64));
}
