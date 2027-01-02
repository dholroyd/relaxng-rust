use crate::model::{Model, NameClass, Pattern};
use crate::source::SourceSpan;
use std::collections::HashSet;

/// Content type per RelaxNG spec section 7.2
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum ContentType {
    Empty,
    Simple,
    Complex,
}

/// Tracks ancestor context for section 7.1 prohibited-path checks
#[derive(Clone, Copy)]
struct Flags {
    /// The span of the enclosing attribute
    in_attribute: Option<SourceSpan>,
    in_list: bool,
    in_data_except: bool,
    in_start: bool,
    in_one_or_more: bool,
    in_one_or_more_group: bool,
}
impl Flags {
    fn start() -> Flags {
        Flags {
            in_attribute: None,
            in_list: false,
            in_data_except: false,
            in_start: true,
            in_one_or_more: false,
            in_one_or_more_group: false,
        }
    }

    fn enter_attribute(self, span: SourceSpan) -> Flags {
        Flags {
            in_attribute: Some(span),
            ..self
        }
    }

    fn enter_list(self) -> Flags {
        Flags {
            in_list: true,
            ..self
        }
    }

    fn enter_data_except(self) -> Flags {
        Flags {
            in_data_except: true,
            ..self
        }
    }

    fn enter_one_or_more(self) -> Flags {
        Flags {
            in_one_or_more: true,
            ..self
        }
    }

    fn enter_group_or_interleave(self) -> Flags {
        Flags {
            in_one_or_more_group: self.in_one_or_more || self.in_one_or_more_group,
            ..self
        }
    }

    fn enter_element(self) -> Flags {
        Flags {
            in_attribute: None,
            in_list: false,
            in_data_except: false,
            in_start: false,
            in_one_or_more: false,
            in_one_or_more_group: false,
        }
    }

    /// A distinct bit for each combination of flags
    fn bit(self) -> u64 {
        let index = self.in_attribute.is_some() as u32
            | (self.in_list as u32) << 1
            | (self.in_data_except as u32) << 2
            | (self.in_start as u32) << 3
            | (self.in_one_or_more as u32) << 4
            | (self.in_one_or_more_group as u32) << 5;
        1 << index
    }
}

/// Description of what restriction was violated
#[derive(Debug)]
pub enum RestrictionKind {
    /// 7.1.1: attribute//attribute
    AttributeContainsAttribute,
    /// 7.1.1: attribute//ref
    AttributeContainsElement,
    /// 7.1.2: oneOrMore//group//attribute or oneOrMore//interleave//attribute
    DuplicateAttribute,
    /// 7.1.3: list restrictions
    ListContainsList,
    ListContainsAttribute,
    ListContainsText,
    ListContainsInterleave,
    ListContainsElement,
    /// 7.1.4: data/except restrictions
    DataExceptContainsAttribute,
    DataExceptContainsText,
    DataExceptContainsList,
    DataExceptContainsGroup,
    DataExceptContainsInterleave,
    DataExceptContainsOneOrMore,
    DataExceptContainsEmpty,
    DataExceptContainsElement,
    /// 7.1.5: start restrictions
    StartContainsAttribute,
    StartContainsData,
    StartContainsValue,
    StartContainsText,
    StartContainsList,
    StartContainsGroup,
    StartContainsInterleave,
    StartContainsOneOrMore,
    StartContainsEmpty,
    /// 7.2: string sequence (group/interleave of incompatible content types)
    StringSequence,
    /// 7.3: attributes in interleave/group with overlapping names
    AttributeNameOverlap,
    /// 7.3: attribute with infinite name class not in oneOrMore
    AttributeInfiniteNameClass,
    /// 7.4: interleave of elements with overlapping names
    InterleaveElementOverlap,
    /// 7.4: interleave of two text patterns
    InterleaveTextOverlap,
    /// Name class restriction: anyName/except contains anyName
    AnyNameExceptContainsAnyName,
    /// Name class restriction: nsName/except contains nsName or anyName
    NsNameExceptContainsNsNameOrAnyName,
    /// Attribute with ns="" has name "xmlns"
    AttributeNameXmlns,
    /// Attribute name class has ns="http://www.w3.org/2000/xmlns"
    AttributeNamespaceXmlns,
}

impl std::fmt::Display for RestrictionKind {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            RestrictionKind::AttributeContainsAttribute => {
                write!(f, "attribute must not contain attribute (section 7.1.1)")
            }
            RestrictionKind::AttributeContainsElement => {
                write!(f, "attribute must not contain element (section 7.1.1)")
            }
            RestrictionKind::DuplicateAttribute => {
                write!(f, "duplicate attribute in oneOrMore (section 7.1.2)")
            }
            RestrictionKind::ListContainsList => {
                write!(f, "list must not contain list (section 7.1.3)")
            }
            RestrictionKind::ListContainsAttribute => {
                write!(f, "list must not contain attribute (section 7.1.3)")
            }
            RestrictionKind::ListContainsText => {
                write!(f, "list must not contain text (section 7.1.3)")
            }
            RestrictionKind::ListContainsInterleave => {
                write!(f, "list must not contain interleave (section 7.1.3)")
            }
            RestrictionKind::ListContainsElement => {
                write!(f, "list must not contain element (section 7.1.3)")
            }
            RestrictionKind::DataExceptContainsAttribute => {
                write!(f, "data/except must not contain attribute (section 7.1.4)")
            }
            RestrictionKind::DataExceptContainsText => {
                write!(f, "data/except must not contain text (section 7.1.4)")
            }
            RestrictionKind::DataExceptContainsList => {
                write!(f, "data/except must not contain list (section 7.1.4)")
            }
            RestrictionKind::DataExceptContainsGroup => {
                write!(f, "data/except must not contain group (section 7.1.4)")
            }
            RestrictionKind::DataExceptContainsInterleave => {
                write!(f, "data/except must not contain interleave (section 7.1.4)")
            }
            RestrictionKind::DataExceptContainsOneOrMore => {
                write!(f, "data/except must not contain oneOrMore (section 7.1.4)")
            }
            RestrictionKind::DataExceptContainsEmpty => {
                write!(f, "data/except must not contain empty (section 7.1.4)")
            }
            RestrictionKind::DataExceptContainsElement => {
                write!(f, "data/except must not contain element (section 7.1.4)")
            }
            RestrictionKind::StartContainsAttribute => {
                write!(f, "start must not contain attribute (section 7.1.5)")
            }
            RestrictionKind::StartContainsData => {
                write!(f, "start must not contain data (section 7.1.5)")
            }
            RestrictionKind::StartContainsValue => {
                write!(f, "start must not contain value (section 7.1.5)")
            }
            RestrictionKind::StartContainsText => {
                write!(f, "start must not contain text (section 7.1.5)")
            }
            RestrictionKind::StartContainsList => {
                write!(f, "start must not contain list (section 7.1.5)")
            }
            RestrictionKind::StartContainsGroup => {
                write!(f, "start must not contain group (section 7.1.5)")
            }
            RestrictionKind::StartContainsInterleave => {
                write!(f, "start must not contain interleave (section 7.1.5)")
            }
            RestrictionKind::StartContainsOneOrMore => {
                write!(f, "start must not contain oneOrMore (section 7.1.5)")
            }
            RestrictionKind::StartContainsEmpty => {
                write!(f, "start must not contain empty (section 7.1.5)")
            }
            RestrictionKind::StringSequence => write!(
                f,
                "incompatible content types in group/interleave (section 7.2)"
            ),
            RestrictionKind::AttributeNameOverlap => {
                write!(f, "overlapping attribute names (section 7.3)")
            }
            RestrictionKind::AttributeInfiniteNameClass => {
                write!(f, "attribute with infinite name class (section 7.3)")
            }
            RestrictionKind::InterleaveElementOverlap => write!(
                f,
                "interleave contains elements with overlapping names (section 7.4)"
            ),
            RestrictionKind::InterleaveTextOverlap => write!(
                f,
                "interleave contains multiple text patterns (section 7.4)"
            ),
            RestrictionKind::AnyNameExceptContainsAnyName => {
                write!(f, "anyName/except must not contain anyName")
            }
            RestrictionKind::NsNameExceptContainsNsNameOrAnyName => {
                write!(f, "nsName/except must not contain nsName or anyName")
            }
            RestrictionKind::AttributeNameXmlns => write!(
                f,
                "attribute with empty namespace must not be named 'xmlns'"
            ),
            RestrictionKind::AttributeNamespaceXmlns => {
                write!(f, "attribute name must not use XMLNS namespace")
            }
        }
    }
}

/// A restriction violation, with the location of the offending pattern
#[derive(Debug)]
pub struct Violation {
    pub kind: RestrictionKind,
    /// The pattern that breaks the restriction
    pub span: SourceSpan,
    /// For overlap restrictions, the earlier pattern that the one at `span` overlaps with; for
    /// `AttributeContainsElement`, the attribute
    pub other_span: Option<SourceSpan>,
}

impl Violation {
    fn at(kind: RestrictionKind, span: SourceSpan) -> Violation {
        Violation {
            kind,
            span,
            other_span: None,
        }
    }
}

/// A pattern found within some branch of a group or interleave, by name class
#[derive(Clone, Copy)]
struct Found<'a> {
    name: &'a NameClass,
    span: SourceSpan,
}

/// What a pattern contributes to the 7.3 and 7.4 checks of an enclosing group or interleave:
/// what can be found without passing through an element (or, for elements and text, an
/// attribute), skipping anything that simplifies to notAllowed.
#[derive(Clone, Default)]
struct Summary<'a> {
    attributes: Vec<Found<'a>>,
    elements: Vec<Found<'a>>,
    text: Option<SourceSpan>,
}

impl<'a> Summary<'a> {
    /// Combines the summaries of sibling patterns, keeping only the first of any finds of
    /// the same pattern, so that a define reached many ways doesn't multiply its finds.
    fn merge(parts: &[Summary<'a>]) -> Summary<'a> {
        Summary {
            attributes: merge_unique(parts.iter().map(|p| &p.attributes[..])),
            elements: merge_unique(parts.iter().map(|p| &p.elements[..])),
            text: parts.iter().find_map(|p| p.text),
        }
    }
}

fn merge_unique<'s, 'a: 's>(
    parts: impl Iterator<Item = &'s [Found<'a>]> + Clone,
) -> Vec<Found<'a>> {
    let total: usize = parts.clone().map(<[_]>::len).sum();
    let mut out: Vec<Found<'a>> = Vec::with_capacity(total);
    let key = |f: &Found| f.name as *const NameClass;
    if total <= 16 {
        for f in parts.flatten() {
            if !out.iter().any(|o| key(o) == key(f)) {
                out.push(*f);
            }
        }
    } else {
        let mut seen = HashSet::with_capacity(total);
        out.extend(parts.flatten().filter(|f| seen.insert(key(f))));
    }
    out
}

/// Check all section 7 restrictions on a compiled schema.
pub fn check_restrictions(model: &Model, start: &Pattern) -> Result<(), Violation> {
    let mut checker = Checker {
        model,
        refs: (0..model.len()).map(|_| None).collect(),
        walked_with: vec![0; model.len()],
        not_allowed: vec![None; model.len()],
        element_bodies: Vec::new(),
        collect_element_bodies: true,
    };
    checker.walk(Flags::start(), start, true)?;
    // Walking element bodies afterwards means no define is summarised while a ref to it is
    // still being walked
    checker.walk_element_bodies()
}

/// Check if a name class is "infinite" (contains AnyName or NsName)
fn is_infinite_name_class(nc: &NameClass) -> bool {
    match nc {
        NameClass::AnyName { .. } | NameClass::NsName { .. } => true,
        NameClass::Alt { a, b } => is_infinite_name_class(a) || is_infinite_name_class(b),
        NameClass::Named { .. } => false,
    }
}

struct Checker<'a> {
    model: &'a Model,
    /// The content type and summary of each define, which don't depend on the flags it's
    /// walked with
    refs: Vec<Option<(ContentType, Summary<'a>)>>,
    /// For each define, the `Flags::bit` of every combination of flags it has been checked with
    walked_with: Vec<u64>,
    /// Whether each define simplifies to notAllowed, by definition
    not_allowed: Vec<Option<bool>>,
    element_bodies: Vec<&'a Pattern>,
    /// False while walking a define again with new flags, whose element bodies are already
    /// collected
    collect_element_bodies: bool,
}

impl<'a> Checker<'a> {
    fn walk_element_bodies(&mut self) -> Result<(), Violation> {
        for body in std::mem::take(&mut self.element_bodies) {
            self.walk(Flags::start().enter_element(), body, true)?;
            self.walk_element_bodies()?;
        }
        Ok(())
    }

    /// Whether the pattern would become notAllowed under the simplification rules of
    /// section 4.20, which the restrictions of section 7 are defined to apply after.
    ///
    /// `optional` and `zeroOrMore` are absent because they simplify to a choice with `empty`,
    /// so `notAllowed?` becomes `empty`, not `notAllowed`.
    fn is_not_allowed(&mut self, pattern: &Pattern) -> bool {
        match pattern {
            Pattern::NotAllowed(_) => true,
            Pattern::Attribute(_, body, _, _)
            | Pattern::OneOrMore(body, _)
            | Pattern::List(body, _)
            | Pattern::Mixed(body, _) => self.is_not_allowed(body),
            Pattern::Group(children, _) | Pattern::Interleave(children, _) => {
                children.iter().any(|c| self.is_not_allowed(c))
            }
            Pattern::Choice(children, _) => children.iter().all(|c| self.is_not_allowed(c)),
            Pattern::Ref(_, _, pat_ref) => {
                if let Some(result) = self.not_allowed[pat_ref.index()] {
                    return result;
                }
                // Recursion that doesn't pass through an element has already been rejected,
                // and we don't descend into elements, so this placeholder is never read back.
                self.not_allowed[pat_ref.index()] = Some(false);
                let model = self.model;
                let result = model
                    .get(*pat_ref)
                    .is_some_and(|rule| self.is_not_allowed(rule.pattern()));
                self.not_allowed[pat_ref.index()] = Some(result);
                result
            }
            Pattern::Optional(_, _)
            | Pattern::ZeroOrMore(_, _)
            | Pattern::Element(_, _, _, _)
            | Pattern::Empty(_)
            | Pattern::Text(_)
            | Pattern::DatatypeValue { .. }
            | Pattern::DatatypeName { .. } => false,
        }
    }

    /// Main recursive walk. Returns the content type of the pattern, and its summary.
    ///
    /// `maybe_not_allowed` is false where the caller already knows that `pattern` does not
    /// simplify to notAllowed.
    fn walk(
        &mut self,
        flags: Flags,
        pattern: &'a Pattern,
        maybe_not_allowed: bool,
    ) -> Result<(ContentType, Summary<'a>), Violation> {
        let at = |kind| Violation::at(kind, pattern.span());
        // A pattern that simplifies to notAllowed is removed (or makes its parent notAllowed),
        // so no restriction applies within it
        if maybe_not_allowed && self.is_not_allowed(pattern) {
            return Ok((ContentType::Empty, Summary::default()));
        }

        match pattern {
            Pattern::Empty(_) => {
                if flags.in_data_except {
                    return Err(at(RestrictionKind::DataExceptContainsEmpty));
                }
                if flags.in_start {
                    return Err(at(RestrictionKind::StartContainsEmpty));
                }
                Ok((ContentType::Empty, Summary::default()))
            }

            Pattern::NotAllowed(_) => Ok((ContentType::Empty, Summary::default())),

            Pattern::Text(span) => {
                if flags.in_list {
                    return Err(at(RestrictionKind::ListContainsText));
                }
                if flags.in_data_except {
                    return Err(at(RestrictionKind::DataExceptContainsText));
                }
                if flags.in_start {
                    return Err(at(RestrictionKind::StartContainsText));
                }
                let summary = Summary {
                    text: Some(*span),
                    ..Summary::default()
                };
                Ok((ContentType::Complex, summary))
            }

            Pattern::Ref(_, _, pat_ref) => {
                let i = pat_ref.index();
                if self.walked_with[i] & flags.bit() == 0 {
                    self.walked_with[i] |= flags.bit();
                    let first_walk = self.refs[i].is_none();
                    let collect = std::mem::replace(&mut self.collect_element_bodies, first_walk);
                    let model = self.model;
                    let result = match model.get(*pat_ref) {
                        Some(rule) => self.walk(flags, rule.pattern(), false)?,
                        None => (ContentType::Empty, Summary::default()),
                    };
                    self.collect_element_bodies = collect;
                    if first_walk {
                        self.refs[i] = Some(result.clone());
                    }
                    return Ok(result);
                }
                Ok(self.refs[i].clone().unwrap_or_else(|| {
                    unreachable!("recursion not through an element should have been rejected")
                }))
            }

            Pattern::Element(nc, body, span, _) => {
                if flags.in_list {
                    return Err(at(RestrictionKind::ListContainsElement));
                }
                if flags.in_data_except {
                    return Err(at(RestrictionKind::DataExceptContainsElement));
                }
                if let Some(attribute) = flags.in_attribute {
                    return Err(Violation {
                        kind: RestrictionKind::AttributeContainsElement,
                        span: *span,
                        other_span: Some(attribute),
                    });
                }
                if self.collect_element_bodies {
                    self.element_bodies.push(body);
                }
                let summary = Summary {
                    elements: vec![Found {
                        name: nc,
                        span: *span,
                    }],
                    ..Summary::default()
                };
                Ok((ContentType::Complex, summary))
            }

            Pattern::Attribute(nc, body, span, _) => {
                if flags.in_attribute.is_some() {
                    return Err(at(RestrictionKind::AttributeContainsAttribute));
                }
                if flags.in_one_or_more_group {
                    return Err(at(RestrictionKind::DuplicateAttribute));
                }
                if flags.in_list {
                    return Err(at(RestrictionKind::ListContainsAttribute));
                }
                if flags.in_data_except {
                    return Err(at(RestrictionKind::DataExceptContainsAttribute));
                }
                if flags.in_start {
                    return Err(at(RestrictionKind::StartContainsAttribute));
                }

                // Check attribute name class restrictions
                check_attribute_name_class(nc).map_err(at)?;

                // 7.3: attribute with infinite name class must be inside oneOrMore
                if is_infinite_name_class(nc)
                    && !flags.in_one_or_more
                    && !flags.in_one_or_more_group
                {
                    return Err(at(RestrictionKind::AttributeInfiniteNameClass));
                }

                self.walk(flags.enter_attribute(*span), body, false)?;
                let summary = Summary {
                    attributes: vec![Found {
                        name: nc,
                        span: *span,
                    }],
                    ..Summary::default()
                };
                Ok((ContentType::Empty, summary))
            }

            Pattern::DatatypeValue { .. } => {
                if flags.in_start {
                    return Err(at(RestrictionKind::StartContainsValue));
                }
                Ok((ContentType::Simple, Summary::default()))
            }

            Pattern::DatatypeName { except, .. } => {
                if flags.in_start {
                    return Err(at(RestrictionKind::StartContainsData));
                }
                if let Some(except) = except {
                    self.walk(flags.enter_data_except(), except, true)?;
                }
                Ok((ContentType::Simple, Summary::default()))
            }

            Pattern::List(body, _) => {
                if flags.in_list {
                    return Err(at(RestrictionKind::ListContainsList));
                }
                if flags.in_data_except {
                    return Err(at(RestrictionKind::DataExceptContainsList));
                }
                if flags.in_start {
                    return Err(at(RestrictionKind::StartContainsList));
                }
                let (_, summary) = self.walk(flags.enter_list(), body, false)?;
                Ok((ContentType::Simple, summary))
            }

            Pattern::OneOrMore(body, _) | Pattern::ZeroOrMore(body, _) => {
                if flags.in_data_except {
                    return Err(at(RestrictionKind::DataExceptContainsOneOrMore));
                }
                if flags.in_start {
                    return Err(at(RestrictionKind::StartContainsOneOrMore));
                }
                let maybe = matches!(pattern, Pattern::ZeroOrMore(..));
                self.walk(flags.enter_one_or_more(), body, maybe)
            }

            Pattern::Optional(body, _) => self.walk(flags, body, true),

            Pattern::Mixed(body, span) => {
                // Mixed = interleave(text, body)
                if flags.in_list {
                    return Err(at(RestrictionKind::ListContainsInterleave));
                }
                if flags.in_data_except {
                    return Err(at(RestrictionKind::DataExceptContainsInterleave));
                }
                if flags.in_start {
                    return Err(at(RestrictionKind::StartContainsInterleave));
                }

                let (ct, mut summary) =
                    self.walk(flags.enter_group_or_interleave(), body, false)?;

                // Check 7.2: text is Complex, so if body is Simple that's an error
                if ct == ContentType::Simple {
                    return Err(at(RestrictionKind::StringSequence));
                }

                // Check 7.4: text overlap - if body contains text, there are two text patterns
                if let Some(text) = summary.text {
                    return Err(Violation {
                        kind: RestrictionKind::InterleaveTextOverlap,
                        span: text,
                        other_span: Some(*span),
                    });
                }
                summary.text = Some(*span);
                Ok((ContentType::Complex, summary))
            }

            Pattern::Group(children, _) => {
                if flags.in_data_except {
                    return Err(at(RestrictionKind::DataExceptContainsGroup));
                }
                if flags.in_start {
                    return Err(at(RestrictionKind::StartContainsGroup));
                }
                self.walk_group_or_interleave(flags, pattern.span(), children, false)
            }

            Pattern::Interleave(children, _) => {
                if flags.in_list {
                    return Err(at(RestrictionKind::ListContainsInterleave));
                }
                if flags.in_data_except {
                    return Err(at(RestrictionKind::DataExceptContainsInterleave));
                }
                if flags.in_start {
                    return Err(at(RestrictionKind::StartContainsInterleave));
                }
                self.walk_group_or_interleave(flags, pattern.span(), children, true)
            }

            Pattern::Choice(children, _) => {
                let mut max_ct = ContentType::Empty;
                let mut summaries = Vec::with_capacity(children.len());
                for child in children {
                    let (ct, summary) = self.walk(flags, child, true)?;
                    max_ct = std::cmp::max(max_ct, ct);
                    summaries.push(summary);
                }
                Ok((max_ct, Summary::merge(&summaries)))
            }
        }
    }

    /// Walk a group or interleave, checking 7.2, 7.3, 7.4
    fn walk_group_or_interleave(
        &mut self,
        flags: Flags,
        span: SourceSpan,
        children: &'a [Pattern],
        is_interleave: bool,
    ) -> Result<(ContentType, Summary<'a>), Violation> {
        // Count non-empty children (after effective NotAllowed/Empty filtering)
        // If only one non-empty child, this group/interleave is effectively transparent
        let non_trivial = children
            .iter()
            .filter(|c| !matches!(c, Pattern::Empty(_) | Pattern::NotAllowed(_)))
            .count();
        let is_real_group = non_trivial > 1;

        let inner_flags = if is_real_group {
            flags.enter_group_or_interleave()
        } else {
            flags
        };

        // This group isn't notAllowed (or it wouldn't be walked), so neither is any child
        let mut content_types = Vec::with_capacity(children.len());
        let mut summaries = Vec::with_capacity(children.len());
        for child in children {
            let (ct, summary) = self.walk(inner_flags, child, false)?;
            content_types.push(ct);
            summaries.push(summary);
        }

        // 7.2: check content type compatibility (does not apply inside list)
        if !flags.in_list {
            let has_simple = content_types.contains(&ContentType::Simple);
            let non_empty_count = content_types
                .iter()
                .filter(|ct| **ct != ContentType::Empty)
                .count();
            if has_simple && non_empty_count > 1 {
                return Err(Violation::at(RestrictionKind::StringSequence, span));
            }
        }

        // 7.3: check attribute name overlap between branches
        check_name_overlap(
            summaries.iter().map(|s| &s.attributes[..]),
            RestrictionKind::AttributeNameOverlap,
        )?;

        // 7.4: interleave-specific checks
        if is_interleave {
            check_name_overlap(
                summaries.iter().map(|s| &s.elements[..]),
                RestrictionKind::InterleaveElementOverlap,
            )?;

            let mut texts = summaries.iter().filter_map(|s| s.text);
            if let (Some(first), Some(second)) = (texts.next(), texts.next()) {
                return Err(Violation {
                    kind: RestrictionKind::InterleaveTextOverlap,
                    span: second,
                    other_span: Some(first),
                });
            }
        }

        let summary = Summary::merge(&summaries);
        // Content type is max of children
        let ct = content_types
            .into_iter()
            .max()
            .unwrap_or(ContentType::Empty);
        Ok((ct, summary))
    }
}

/// Check that no name class found in one branch overlaps one from a different branch
fn check_name_overlap<'s, 'a: 's>(
    branches: impl Iterator<Item = &'s [Found<'a>]>,
    kind: RestrictionKind,
) -> Result<(), Violation> {
    let branches: Vec<&[Found]> = branches.collect();
    for (i, earlier) in branches.iter().enumerate() {
        for later in &branches[i + 1..] {
            for a in *earlier {
                for b in *later {
                    if name_class_overlaps(a.name, b.name) {
                        return Err(Violation {
                            kind,
                            span: b.span,
                            other_span: Some(a.span),
                        });
                    }
                }
            }
        }
    }
    Ok(())
}

/// Check if two name classes can accept the same name.
pub(crate) fn name_class_overlaps(a: &NameClass, b: &NameClass) -> bool {
    match (a, b) {
        (
            NameClass::Named {
                namespace_uri: ns_a,
                name: name_a,
            },
            NameClass::Named {
                namespace_uri: ns_b,
                name: name_b,
            },
        ) => ns_a == ns_b && name_a == name_b,

        (
            NameClass::Named {
                namespace_uri,
                name,
            },
            NameClass::NsName {
                namespace_uri: ns,
                except,
            },
        )
        | (
            NameClass::NsName {
                namespace_uri: ns,
                except,
            },
            NameClass::Named {
                namespace_uri,
                name,
            },
        ) => {
            namespace_uri == ns
                && !except
                    .as_ref()
                    .is_some_and(|e| name_class_contains(e, namespace_uri, name))
        }

        (
            NameClass::Named {
                namespace_uri,
                name,
            },
            NameClass::AnyName { except },
        )
        | (
            NameClass::AnyName { except },
            NameClass::Named {
                namespace_uri,
                name,
            },
        ) => !except
            .as_ref()
            .is_some_and(|e| name_class_contains(e, namespace_uri, name)),

        (
            NameClass::NsName {
                namespace_uri: ns_a,
                ..
            },
            NameClass::NsName {
                namespace_uri: ns_b,
                ..
            },
        ) => ns_a == ns_b,

        (NameClass::NsName { .. }, NameClass::AnyName { .. })
        | (NameClass::AnyName { .. }, NameClass::NsName { .. }) => true,

        (NameClass::AnyName { .. }, NameClass::AnyName { .. }) => true,

        (NameClass::Alt { a: a1, b: b1 }, other) | (other, NameClass::Alt { a: a1, b: b1 }) => {
            name_class_overlaps(a1, other) || name_class_overlaps(b1, other)
        }
    }
}

/// Check if a name class contains a specific (namespace, localname) pair.
fn name_class_contains(nc: &NameClass, ns: &str, name: &str) -> bool {
    match nc {
        NameClass::Named {
            namespace_uri,
            name: n,
        } => namespace_uri == ns && n == name,
        NameClass::NsName {
            namespace_uri,
            except,
        } => {
            namespace_uri == ns
                && !except
                    .as_ref()
                    .is_some_and(|e| name_class_contains(e, ns, name))
        }
        NameClass::AnyName { except } => !except
            .as_ref()
            .is_some_and(|e| name_class_contains(e, ns, name)),
        NameClass::Alt { a, b } => {
            name_class_contains(a, ns, name) || name_class_contains(b, ns, name)
        }
    }
}

/// Check attribute name class restrictions.
fn check_attribute_name_class(nc: &NameClass) -> Result<(), RestrictionKind> {
    match nc {
        NameClass::Named {
            namespace_uri,
            name,
        } => {
            if namespace_uri.is_empty() && name == "xmlns" {
                return Err(RestrictionKind::AttributeNameXmlns);
            }
            if namespace_uri == "http://www.w3.org/2000/xmlns" {
                return Err(RestrictionKind::AttributeNamespaceXmlns);
            }
            Ok(())
        }
        NameClass::NsName {
            namespace_uri,
            except,
        } => {
            if namespace_uri == "http://www.w3.org/2000/xmlns" {
                return Err(RestrictionKind::AttributeNamespaceXmlns);
            }
            if let Some(except) = except {
                check_attribute_name_class(except)?;
            }
            Ok(())
        }
        NameClass::AnyName { except } => {
            if let Some(except) = except {
                check_attribute_name_class(except)?;
            }
            Ok(())
        }
        NameClass::Alt { a, b } => {
            check_attribute_name_class(a)?;
            check_attribute_name_class(b)?;
            Ok(())
        }
    }
}

/// Check name class constraints from the spec:
/// - anyName/except must not contain anyName descendants
/// - nsName/except must not contain nsName or anyName descendants
///
/// `span` is the location of the element or attribute pattern that has this name class.
pub fn check_name_class_restrictions(nc: &NameClass, span: SourceSpan) -> Result<(), Violation> {
    name_class_restriction(nc).map_err(|kind| Violation::at(kind, span))
}

fn name_class_restriction(nc: &NameClass) -> Result<(), RestrictionKind> {
    match nc {
        NameClass::AnyName {
            except: Some(except),
        } => {
            if contains_any_name(except) {
                return Err(RestrictionKind::AnyNameExceptContainsAnyName);
            }
            name_class_restriction(except)
        }
        NameClass::NsName {
            except: Some(except),
            ..
        } => {
            if contains_ns_name_or_any_name(except) {
                return Err(RestrictionKind::NsNameExceptContainsNsNameOrAnyName);
            }
            name_class_restriction(except)
        }
        NameClass::Alt { a, b } => {
            name_class_restriction(a)?;
            name_class_restriction(b)?;
            Ok(())
        }
        _ => Ok(()),
    }
}

fn contains_any_name(nc: &NameClass) -> bool {
    match nc {
        NameClass::AnyName { .. } => true,
        NameClass::Alt { a, b } => contains_any_name(a) || contains_any_name(b),
        _ => false,
    }
}

fn contains_ns_name_or_any_name(nc: &NameClass) -> bool {
    match nc {
        NameClass::AnyName { .. } | NameClass::NsName { .. } => true,
        NameClass::Alt { a, b } => {
            contains_ns_name_or_any_name(a) || contains_ns_name_or_any_name(b)
        }
        _ => false,
    }
}
