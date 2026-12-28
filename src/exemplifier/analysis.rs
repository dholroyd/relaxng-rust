use crate::exemplifier::datatypes::{DataValues, has_no_values};
use crate::model::datatype::{
    DatatypeValues, Datatypes,
    relax::BuiltinDatatype,
    xsd::{QNameVal, XsdDatatypeValues},
};
use crate::model::{Model, PatRef, Pattern};
use crate::source::SourceSpan;
use rand::rngs::SmallRng;
use std::collections::{BTreeMap, HashMap};

/// A datatype in the schema that no valid value could be found for.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnsatisfiedDatatype {
    /// A description of the datatype, such as `xsd:date`
    pub datatype: String,
    pub span: SourceSpan,
    /// Whether there are certainly no values, rather than just none that could be found
    pub impossible: bool,
}

/// What generation needs to know about the patterns reachable from the start pattern.
#[derive(Default)]
pub struct Analysis {
    /// The minimum fuel needed by each definition
    ref_min_fuels: HashMap<PatRef, usize>,
    data: HashMap<SourceSpan, DataValues>,
    unsatisfied: BTreeMap<SourceSpan, UnsatisfiedDatatype>,
    /// Whether to generate invalid values for the unsatisfied datatypes, since there are no
    /// documents without them
    allow_invalid: bool,
}

impl Analysis {
    pub fn new(model: &Model, start: &Pattern) -> Self {
        let mut analysis = Analysis::default();
        analysis.collect(model, start);
        analysis.settle_min_fuels(model);
        if analysis.min_fuel(start) == usize::MAX && !analysis.unsatisfied.is_empty() {
            analysis.allow_invalid = true;
            analysis.settle_min_fuels(model);
        }
        analysis
    }

    fn settle_min_fuels(&mut self, model: &Model) {
        // Definitions can be recursive, so start from "impossible" and lower the costs until they
        // settle.
        let refs: Vec<PatRef> = self.ref_min_fuels.keys().copied().collect();
        self.ref_min_fuels
            .values_mut()
            .for_each(|f| *f = usize::MAX);
        let mut changed = true;
        while changed {
            changed = false;
            for pat_ref in &refs {
                let Some(rule) = model.get(*pat_ref) else {
                    continue;
                };
                let min_fuel = self.min_fuel(rule.pattern());
                changed |= self.ref_min_fuels.insert(*pat_ref, min_fuel) != Some(min_fuel);
            }
        }
    }

    pub fn unsatisfied(&self) -> impl Iterator<Item = &UnsatisfiedDatatype> {
        self.unsatisfied.values()
    }

    /// Generate a value for a `data` pattern.
    pub fn data_value(
        &self,
        model: &Model,
        datatype: &Datatypes,
        except: Option<&Pattern>,
        span: SourceSpan,
        list_item: bool,
        rng: &mut SmallRng,
    ) -> String {
        self.data[&span].generate(model, datatype, except, list_item, rng)
    }

    /// Minimum fuel units required to generate a valid instance of `pattern`, or `usize::MAX` if
    /// there are none.
    ///
    /// Generating a pattern with at least this much fuel must leave enough for each of its parts.
    pub fn min_fuel(&self, pattern: &Pattern) -> usize {
        match pattern {
            Pattern::NotAllowed(_) => usize::MAX,
            Pattern::DatatypeValue { span, .. } | Pattern::DatatypeName { span, .. }
                if !self.allow_invalid && self.unsatisfied.contains_key(span) =>
            {
                usize::MAX
            }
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

    fn collect(&mut self, model: &Model, pattern: &Pattern) {
        match pattern {
            Pattern::Ref(_, _, pat_ref) => {
                if self.ref_min_fuels.insert(*pat_ref, usize::MAX).is_none()
                    && let Some(rule) = model.get(*pat_ref)
                {
                    self.collect(model, rule.pattern());
                }
            }
            Pattern::Choice(pats, _) | Pattern::Group(pats, _) | Pattern::Interleave(pats, _) => {
                for p in pats {
                    self.collect(model, p);
                }
            }
            Pattern::OneOrMore(p, _)
            | Pattern::ZeroOrMore(p, _)
            | Pattern::Optional(p, _)
            | Pattern::Mixed(p, _)
            | Pattern::Element(_, p, _, _)
            | Pattern::Attribute(_, p, _, _)
            | Pattern::List(p, _) => self.collect(model, p),
            Pattern::DatatypeName {
                datatype,
                except,
                span,
            } => {
                if self.data.contains_key(span) {
                    return;
                }
                let values = DataValues::new(model, datatype, except.as_deref());
                if values.is_empty() {
                    let name = match datatype {
                        Datatypes::Relax(BuiltinDatatype::String) => "string".to_string(),
                        Datatypes::Relax(BuiltinDatatype::Token) => "token".to_string(),
                        Datatypes::Xsd(xsd) => format!("xsd:{}", xsd.name()),
                    };
                    self.add_unsatisfied(name, *span, has_no_values(datatype));
                }
                self.data.insert(*span, values);
            }
            // The name's namespace would need to be declared
            Pattern::DatatypeValue {
                datatype:
                    DatatypeValues::Xsd(XsdDatatypeValues::QName(QNameVal {
                        namespace_uri,
                        localname,
                    })),
                span,
            } if !namespace_uri.is_empty() => {
                let name = format!("xsd:QName {{{namespace_uri}}}{localname}");
                self.add_unsatisfied(name, *span, false);
            }
            Pattern::Empty(_)
            | Pattern::Text(_)
            | Pattern::NotAllowed(_)
            | Pattern::DatatypeValue { .. } => {}
        }
    }

    fn add_unsatisfied(&mut self, datatype: String, span: SourceSpan, impossible: bool) {
        self.unsatisfied.insert(
            span,
            UnsatisfiedDatatype {
                datatype,
                span,
                impossible,
            },
        );
    }
}
