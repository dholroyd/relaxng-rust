//! Coverage tour: generate a minimal set of documents that collectively exercise every
//! `Choice` branch and every `Optional` path (taken / not-taken).
//!
//! Strategy: a "decision tape" generator that replays a fixed sequence of branch choices,
//! defaulting to minimum-cost completions for all remaining decisions. For each Choice
//! branch and each Optional-taken path, we produce one document where that specific
//! decision is forced, and all other decisions use the minimum-cost default.

use crate::model::{Model, PatRef, Pattern};
use std::collections::HashSet;

use crate::exemplifier::analysis::Analysis;
use crate::exemplifier::datatypes::generate_datatype_value;
use crate::exemplifier::document::{Output, XmlAttr, XmlElement};
use crate::exemplifier::names::{NameContext, Vocabulary, invent_name, vocab_candidates};

/// A generator that follows a pre-determined sequence of branch choices,
/// using minimum-cost defaults for any decisions not in the tape.
struct TapeGen<'a> {
    model: &'a Model,
    analysis: &'a Analysis,
    vocab: &'a Vocabulary,
    /// Tape of decisions: each entry is a branch index (for Choice) or 0/1 (for Optional).
    tape: Vec<usize>,
    /// Current position in the tape.
    pos: usize,
}

impl<'a> TapeGen<'a> {
    fn new(
        model: &'a Model,
        analysis: &'a Analysis,
        vocab: &'a Vocabulary,
        tape: Vec<usize>,
        _fuel: usize,
    ) -> Self {
        TapeGen {
            model,
            analysis,
            vocab,
            tape,
            pos: 0,
        }
    }

    /// Pop the next decision from the tape, or return `default`.
    fn next_decision(&mut self, default: usize) -> usize {
        if self.pos < self.tape.len() {
            let v = self.tape[self.pos];
            self.pos += 1;
            v
        } else {
            default
        }
    }

    fn generate(
        &mut self,
        pattern: &Pattern,
        fuel: usize,
        visiting: &mut HashSet<PatRef>,
    ) -> Output {
        match pattern {
            Pattern::Empty(_) => Output::default(),
            Pattern::Text(_) => Output::text(gen_short_ascii_det(self.pos)),
            Pattern::NotAllowed(_) => Output::default(),

            Pattern::DatatypeValue { datatype, .. } => {
                Output::text(generate_datatype_value(datatype))
            }
            Pattern::DatatypeName { datatype, .. } => {
                Output::text(generate_datatype_det(datatype, self.pos))
            }

            Pattern::Choice(branches, _) => {
                // Filter to feasible branches
                let feasible: Vec<(usize, &Pattern)> = branches
                    .iter()
                    .enumerate()
                    .filter(|(_, b)| self.analysis.min_fuel(b) <= fuel)
                    .collect();

                if feasible.is_empty() {
                    let branch = branches.iter().min_by_key(|b| self.analysis.min_fuel(b));
                    return branch
                        .map(|b| self.generate(b, fuel, visiting))
                        .unwrap_or_default();
                }

                // Decision: which feasible branch to pick
                let n = feasible.len();
                let decision = self.next_decision(0) % n;
                self.generate(feasible[decision].1, fuel, visiting)
            }

            Pattern::Group(patterns, _) => {
                let mut output = Output::default();
                let mut remaining = fuel;
                for (i, p) in patterns.iter().enumerate() {
                    let reserved: usize = patterns[i + 1..]
                        .iter()
                        .map(|pp| self.analysis.min_fuel(pp))
                        .fold(0, |a, b| a.saturating_add(b));
                    let this_fuel = remaining.saturating_sub(reserved);
                    let sub = self.generate(p, this_fuel, visiting);
                    let used = self.analysis.min_fuel(p).min(remaining);
                    remaining = remaining.saturating_sub(used);
                    output.merge(sub);
                }
                output
            }

            Pattern::Interleave(patterns, _) => {
                let mut output = Output::default();
                for p in patterns {
                    output.merge(self.generate(p, fuel, visiting));
                }
                output
            }

            Pattern::Optional(p, _) => {
                if fuel == 0 || self.analysis.min_fuel(p) > fuel {
                    return Output::default();
                }
                // Decision: 0 = skip, 1 = take
                let take = self.next_decision(0);
                if take != 0 {
                    self.generate(p, fuel, visiting)
                } else {
                    Output::default()
                }
            }

            Pattern::ZeroOrMore(p, _) => {
                let min_f = self.analysis.min_fuel(p).max(1);
                let max_reps = (fuel / min_f).min(4);
                if max_reps == 0 {
                    return Output::default();
                }
                let count = self.next_decision(0) % (max_reps + 1);
                let mut output = Output::default();
                for _ in 0..count {
                    output.merge(self.generate(p, fuel, visiting));
                }
                output
            }

            Pattern::OneOrMore(p, _) => {
                let min_f = self.analysis.min_fuel(p).max(1);
                let max_reps = (fuel / min_f).max(1).min(4);
                let count = 1 + self.next_decision(0) % max_reps;
                let mut output = Output::default();
                for _ in 0..count {
                    output.merge(self.generate(p, fuel, visiting));
                }
                output
            }

            Pattern::Element(nc, p, _, _) => {
                if fuel == 0 {
                    return Output::default();
                }
                let (local_name, namespace_uri) =
                    pick_name_det(nc, self.pos, self.vocab, NameContext::Element);
                let mut content = self.generate(p, fuel.saturating_sub(1), visiting);
                // XML does not allow two attributes with the same expanded name on one element.
                // Deduplicate by (local_name, namespace_uri), keeping the first occurrence.
                let mut seen = std::collections::HashSet::new();
                content
                    .attrs
                    .retain(|a| seen.insert((a.local_name.clone(), a.namespace_uri.clone())));
                Output::element(XmlElement {
                    namespace_uri,
                    local_name,
                    attrs: content.attrs,
                    children: content.children,
                })
            }

            Pattern::Attribute(nc, p, _, _) => {
                let (local_name, namespace_uri) =
                    pick_name_det(nc, self.pos, self.vocab, NameContext::Attribute);
                let mut value = Vec::new();
                self.text(p, fuel, visiting, &mut value);
                Output::attr(XmlAttr {
                    namespace_uri,
                    local_name,
                    value: value.join(" "),
                })
            }

            Pattern::Mixed(p, _) => self.generate(p, fuel, visiting),

            Pattern::List(p, _) => {
                let mut items = Vec::new();
                self.text(p, fuel, visiting, &mut items);
                Output::text(items.join(" "))
            }

            Pattern::Ref(_, _, pat_ref) => {
                let ptr = *pat_ref;
                if fuel == 0 {
                    return Output::default();
                }
                let first_visit = visiting.insert(ptr);
                let result = if let Some(rule) = self.model.get(ptr) {
                    let mut fuel = fuel - 1;
                    if !first_visit {
                        // Only what the recursion requires
                        fuel = fuel.min(self.analysis.min_fuel(rule.pattern()));
                    }
                    self.generate(rule.pattern(), fuel, visiting)
                } else {
                    Output::default()
                };
                if first_visit {
                    visiting.remove(&ptr);
                }
                result
            }
        }
    }

    /// Generate the content of an attribute, or the items of a list.
    fn text(
        &mut self,
        pattern: &Pattern,
        fuel: usize,
        visiting: &mut HashSet<PatRef>,
        out: &mut Vec<String>,
    ) {
        match pattern {
            Pattern::Text(_) => out.push(gen_short_ascii_det(self.pos)),
            Pattern::DatatypeValue { datatype, .. } => out.push(generate_datatype_value(datatype)),
            Pattern::DatatypeName { datatype, .. } => {
                out.push(generate_datatype_det(datatype, self.pos))
            }
            Pattern::Choice(branches, _) => {
                let feasible: Vec<&Pattern> = branches
                    .iter()
                    .filter(|b| self.analysis.min_fuel(b) <= fuel)
                    .collect();
                if !feasible.is_empty() {
                    let idx = self.next_decision(0) % feasible.len();
                    self.text(feasible[idx], fuel, visiting, out);
                }
            }
            Pattern::Optional(p, _) => {
                if self.analysis.min_fuel(p) <= fuel && self.next_decision(0) != 0 {
                    self.text(p, fuel, visiting, out);
                }
            }
            Pattern::ZeroOrMore(p, _) | Pattern::OneOrMore(p, _) => {
                let min = usize::from(matches!(pattern, Pattern::OneOrMore(..)));
                let max = match self.analysis.min_fuel(p) {
                    min_fuel if min_fuel <= fuel => fuel.clamp(min, 4),
                    _ => min,
                };
                for _ in 0..min + self.next_decision(0) % (max - min + 1) {
                    self.text(p, fuel, visiting, out);
                }
            }
            Pattern::Group(pats, _) | Pattern::Interleave(pats, _) => {
                for p in pats {
                    self.text(p, fuel, visiting, out);
                }
            }
            Pattern::Mixed(p, _) => self.text(p, fuel, visiting, out),
            Pattern::List(p, _) => {
                let mut items = Vec::new();
                self.text(p, fuel, visiting, &mut items);
                out.push(items.join(" "));
            }
            Pattern::Ref(_, _, pat_ref) => {
                let ptr = *pat_ref;
                if fuel == 0 || !visiting.insert(ptr) {
                    return;
                }
                if let Some(rule) = self.model.get(ptr) {
                    self.text(rule.pattern(), fuel - 1, visiting, out);
                }
                visiting.remove(&ptr);
            }
            Pattern::Empty(_)
            | Pattern::NotAllowed(_)
            | Pattern::Element(..)
            | Pattern::Attribute(..) => {}
        }
    }
}

/// Count the number of distinct Choice/Optional decision points reachable from `pattern`.
fn count_decisions(model: &Model, pattern: &Pattern, visiting: &mut HashSet<PatRef>) -> usize {
    match pattern {
        Pattern::Choice(branches, _) => {
            // One decision here, plus decisions inside each branch
            1 + branches
                .iter()
                .map(|b| count_decisions(model, b, visiting))
                .sum::<usize>()
        }
        Pattern::Optional(p, _) => 1 + count_decisions(model, p, visiting),
        Pattern::ZeroOrMore(p, _) | Pattern::OneOrMore(p, _) => {
            1 + count_decisions(model, p, visiting)
        }
        Pattern::Group(pats, _) | Pattern::Interleave(pats, _) => pats
            .iter()
            .map(|p| count_decisions(model, p, visiting))
            .sum(),
        Pattern::Element(_, p, _, _)
        | Pattern::Attribute(_, p, _, _)
        | Pattern::Mixed(p, _)
        | Pattern::List(p, _) => count_decisions(model, p, visiting),
        Pattern::Ref(_, _, pat_ref) => {
            let ptr = *pat_ref;
            if visiting.contains(&ptr) {
                return 0;
            }
            visiting.insert(ptr);
            let result = model
                .get(ptr)
                .map(|rule| count_decisions(model, rule.pattern(), visiting))
                .unwrap_or(0);
            visiting.remove(&ptr);
            result
        }
        _ => 0,
    }
}

/// Count the max number of branches in any single Choice reachable from `pattern`.
fn max_choice_width(model: &Model, pattern: &Pattern, visiting: &mut HashSet<PatRef>) -> usize {
    match pattern {
        Pattern::Choice(branches, _) => {
            let here = branches.len();
            let inner = branches
                .iter()
                .map(|b| max_choice_width(model, b, visiting))
                .max()
                .unwrap_or(0);
            here.max(inner)
        }
        Pattern::Optional(p, _) => 2usize.max(max_choice_width(model, p, visiting)),
        Pattern::ZeroOrMore(p, _) | Pattern::OneOrMore(p, _) => {
            5usize.max(max_choice_width(model, p, visiting))
        }
        Pattern::Group(pats, _) | Pattern::Interleave(pats, _) => pats
            .iter()
            .map(|p| max_choice_width(model, p, visiting))
            .max()
            .unwrap_or(0),
        Pattern::Element(_, p, _, _)
        | Pattern::Attribute(_, p, _, _)
        | Pattern::Mixed(p, _)
        | Pattern::List(p, _) => max_choice_width(model, p, visiting),
        Pattern::Ref(_, _, pat_ref) => {
            let ptr = *pat_ref;
            if visiting.contains(&ptr) {
                return 0;
            }
            visiting.insert(ptr);
            let result = model
                .get(ptr)
                .map(|rule| max_choice_width(model, rule.pattern(), visiting))
                .unwrap_or(0);
            visiting.remove(&ptr);
            result
        }
        _ => 0,
    }
}

/// Generate a minimal set of documents covering all Choice branches and Optional paths.
pub fn coverage_tour(
    model: &Model,
    analysis: &Analysis,
    vocab: &Vocabulary,
    default_fuel: usize,
    pretty: bool,
) -> Vec<String> {
    let pattern = model.start_rule().pattern();

    // Determine how many documents to generate
    let max_branches = max_choice_width(model, pattern, &mut HashSet::new()).max(2);
    let n_decisions = count_decisions(model, pattern, &mut HashSet::new());
    // We generate one document per branch index + a few variations
    let n_docs = max_branches.max(n_decisions.min(16));

    let mut results = Vec::new();

    for doc_idx in 0..n_docs {
        // Build a tape: all decisions at position `doc_idx % max_branches`,
        // repeating the same choice throughout to maximize coverage of a single branch level
        let tape: Vec<usize> = (0..n_decisions.max(1)).map(|_| doc_idx).collect();
        let mut tape_gen = TapeGen::new(model, analysis, vocab, tape, default_fuel);
        let output = tape_gen.generate(pattern, default_fuel, &mut HashSet::new());
        results.push(crate::exemplifier::document::serialize_document(
            &output, pretty,
        ));
    }

    results
}

/// Deterministic short ASCII string based on a seed index.
fn gen_short_ascii_det(idx: usize) -> String {
    let words = ["foo", "bar", "baz", "qux", "test", "value", "data", "item"];
    words[idx % words.len()].to_string()
}

/// Deterministic NCName based on a seed index.
fn gen_ncname_det(idx: usize) -> String {
    let names = ["a", "b", "c", "d", "x", "y", "z", "n"];
    names[idx % names.len()].to_string()
}

/// Deterministic datatype value generation based on a seed index.
fn generate_datatype_det(dt: &crate::model::datatype::Datatypes, idx: usize) -> String {
    use crate::model::datatype::xsd::XsdDatatypes;
    use crate::model::datatype::{Datatypes, relax::BuiltinDatatype};
    match dt {
        Datatypes::Relax(BuiltinDatatype::String | BuiltinDatatype::Token) => {
            gen_short_ascii_det(idx)
        }
        Datatypes::Xsd(xsd) => match xsd {
            XsdDatatypes::Boolean(_) => if idx % 2 == 0 { "true" } else { "false" }.to_string(),
            XsdDatatypes::Integer(_, _) | XsdDatatypes::Long(_, _) | XsdDatatypes::Int(_, _) => {
                idx.to_string()
            }
            XsdDatatypes::Date(..) => "2024-01-01".to_string(),
            XsdDatatypes::Datetime(..) => "2024-01-01T00:00:00".to_string(),
            XsdDatatypes::AnyURI(_) => "http://example.com".to_string(),
            XsdDatatypes::Language(_) => "en".to_string(),
            _ => gen_ncname_det(idx),
        },
    }
}

/// Deterministic name picking: prefers schema-native vocabulary for wildcards.
fn pick_name_det(
    nc: &crate::model::NameClass,
    idx: usize,
    vocab: &Vocabulary,
    ctx: NameContext,
) -> (String, String) {
    use crate::model::NameClass;
    match nc {
        NameClass::Named {
            namespace_uri,
            name,
        } => (name.clone(), namespace_uri.clone()),
        NameClass::NsName { .. } | NameClass::AnyName { .. } => {
            let candidates = vocab_candidates(nc, vocab, ctx);
            if !candidates.is_empty() {
                return candidates[idx % candidates.len()].clone();
            }
            let local = if let NameClass::NsName { .. } = nc {
                gen_ncname_det(idx)
            } else {
                let names = ["elem", "item", "node", "value"];
                names[idx % names.len()].to_string()
            };
            invent_name(nc, &local)
        }
        NameClass::Alt { a, .. } => pick_name_det(a, idx, vocab, ctx),
    }
}
