use crate::model::{Model, PatRef, Pattern};
use std::collections::HashMap;

/// The minimum fuel needed by each definition reachable from the start pattern.
#[derive(Default)]
pub struct Analysis {
    ref_min_fuels: HashMap<PatRef, usize>,
}

impl Analysis {
    pub fn new(model: &Model, start: &Pattern) -> Self {
        let mut analysis = Analysis::default();
        collect_refs(model, start, &mut analysis.ref_min_fuels);

        // Definitions can be recursive, so start from "impossible" and lower the costs until they
        // settle.
        let refs: Vec<PatRef> = analysis.ref_min_fuels.keys().copied().collect();
        let mut changed = true;
        while changed {
            changed = false;
            for pat_ref in &refs {
                let Some(rule) = model.get(*pat_ref) else {
                    continue;
                };
                let min_fuel = analysis.min_fuel(rule.pattern());
                changed |= analysis.ref_min_fuels.insert(*pat_ref, min_fuel) != Some(min_fuel);
            }
        }
        analysis
    }

    /// Minimum fuel units required to generate a valid instance of `pattern`, or `usize::MAX` if
    /// there are none.
    ///
    /// Generating a pattern with at least this much fuel must leave enough for each of its parts.
    pub fn min_fuel(&self, pattern: &Pattern) -> usize {
        match pattern {
            Pattern::NotAllowed(_) => usize::MAX,
            Pattern::Empty(_)
            | Pattern::Text(_)
            | Pattern::DatatypeValue { .. }
            | Pattern::DatatypeName { .. }
            | Pattern::Optional(..)
            | Pattern::ZeroOrMore(..) => 0,
            Pattern::OneOrMore(p, _) | Pattern::Mixed(p, _) | Pattern::List(p, _) => {
                self.min_fuel(p)
            }
            Pattern::Choice(branches, _) => branches
                .iter()
                .map(|b| self.min_fuel(b))
                .min()
                .unwrap_or(usize::MAX),
            Pattern::Group(pats, _) | Pattern::Interleave(pats, _) => pats
                .iter()
                .map(|p| self.min_fuel(p))
                .fold(0, usize::saturating_add),
            Pattern::Element(_, p, _, _) | Pattern::Attribute(_, p, _, _) => {
                self.min_fuel(p).saturating_add(1)
            }
            Pattern::Ref(_, _, pat_ref) => self
                .ref_min_fuels
                .get(pat_ref)
                .map_or(usize::MAX, |min_fuel| min_fuel.saturating_add(1)),
        }
    }
}

fn collect_refs(model: &Model, pattern: &Pattern, refs: &mut HashMap<PatRef, usize>) {
    match pattern {
        Pattern::Ref(_, _, pat_ref) => {
            if refs.insert(*pat_ref, usize::MAX).is_none()
                && let Some(rule) = model.get(*pat_ref)
            {
                collect_refs(model, rule.pattern(), refs);
            }
        }
        Pattern::Choice(pats, _) | Pattern::Group(pats, _) | Pattern::Interleave(pats, _) => {
            for p in pats {
                collect_refs(model, p, refs);
            }
        }
        Pattern::OneOrMore(p, _)
        | Pattern::ZeroOrMore(p, _)
        | Pattern::Optional(p, _)
        | Pattern::Mixed(p, _)
        | Pattern::Element(_, p, _, _)
        | Pattern::Attribute(_, p, _, _)
        | Pattern::List(p, _) => collect_refs(model, p, refs),
        Pattern::Empty(_)
        | Pattern::Text(_)
        | Pattern::NotAllowed(_)
        | Pattern::DatatypeValue { .. }
        | Pattern::DatatypeName { .. } => {}
    }
}
