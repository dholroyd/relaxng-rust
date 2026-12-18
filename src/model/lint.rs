use crate::model::{Model, PatRef, Pattern};
use std::collections::HashSet;

/// Lint warnings for patterns that are technically valid but likely unintended.
#[derive(Debug)]
pub enum LintWarning {
    /// A Group or Interleave contains NotAllowed, making the whole pattern dead.
    DeadComposite {
        kind: &'static str,
        span: codemap::Span,
    },
    /// Redundant nesting, e.g. Optional(Optional(x)).
    RedundantWrapping {
        outer: &'static str,
        inner: &'static str,
        span: codemap::Span,
    },
    /// Datatype facets that the spec allows, but which no value satisfies.
    EmptyDatatype {
        datatype: &'static str,
        min: Option<(&'static str, String)>,
        max: Option<(&'static str, String)>,
        span: codemap::Span,
    },
}

/// Walk a compiled pattern tree and collect lint warnings.
pub fn lint_pattern(model: &Model, pat: &Pattern) -> Vec<LintWarning> {
    let mut warnings = Vec::new();
    let mut seen = HashSet::new();
    lint_walk(model, pat, &mut warnings, &mut seen);
    warnings
}

fn lint_walk(
    model: &Model,
    pat: &Pattern,
    warnings: &mut Vec<LintWarning>,
    seen: &mut HashSet<PatRef>,
) {
    match pat {
        Pattern::Choice(children, _span) => {
            for child in children {
                lint_walk(model, child, warnings, seen);
            }
        }
        Pattern::Group(children, span) => {
            if children.iter().any(|c| matches!(c, Pattern::NotAllowed(_))) {
                warnings.push(LintWarning::DeadComposite {
                    kind: "group",
                    span: *span,
                });
            }
            for child in children {
                lint_walk(model, child, warnings, seen);
            }
        }
        Pattern::Interleave(children, span) => {
            if children.iter().any(|c| matches!(c, Pattern::NotAllowed(_))) {
                warnings.push(LintWarning::DeadComposite {
                    kind: "interleave",
                    span: *span,
                });
            }
            for child in children {
                lint_walk(model, child, warnings, seen);
            }
        }
        Pattern::Optional(inner, span) => {
            check_redundant_wrapping("optional", inner, *span, warnings);
            lint_walk(model, inner, warnings, seen);
        }
        Pattern::ZeroOrMore(inner, span) => {
            check_redundant_wrapping("zeroOrMore", inner, *span, warnings);
            lint_walk(model, inner, warnings, seen);
        }
        Pattern::OneOrMore(inner, span) => {
            check_redundant_wrapping("oneOrMore", inner, *span, warnings);
            lint_walk(model, inner, warnings, seen);
        }
        Pattern::Mixed(inner, _) | Pattern::List(inner, _) => {
            lint_walk(model, inner, warnings, seen);
        }
        Pattern::Element(_, inner, _, _) | Pattern::Attribute(_, inner, _, _) => {
            lint_walk(model, inner, warnings, seen);
        }
        Pattern::Ref(_, _, pat_ref) => {
            if seen.insert(*pat_ref)
                && let Some(rule) = model.get(*pat_ref)
            {
                lint_walk(model, rule.pattern(), warnings, seen);
            }
        }
        Pattern::DatatypeName {
            datatype,
            except,
            span,
        } => {
            if let crate::model::datatype::Datatypes::Xsd(xsd) = datatype
                && let Some(bounds) = xsd.empty_bounds()
            {
                warnings.push(LintWarning::EmptyDatatype {
                    datatype: xsd.name(),
                    min: bounds.min.map(|(name, value)| (name, value.to_string())),
                    max: bounds.max.map(|(name, value)| (name, value.to_string())),
                    span: *span,
                });
            }
            if let Some(e) = except {
                lint_walk(model, e, warnings, seen);
            }
        }
        Pattern::Empty(_)
        | Pattern::Text(_)
        | Pattern::NotAllowed(_)
        | Pattern::DatatypeValue { .. } => {}
    }
}

/// Check if a lint warning is a DeadChoiceBranch.
impl LintWarning {
    pub fn is_dead_composite(&self) -> bool {
        matches!(self, LintWarning::DeadComposite { .. })
    }
    pub fn is_redundant_wrapping(&self) -> bool {
        matches!(self, LintWarning::RedundantWrapping { .. })
    }
}

fn check_redundant_wrapping(
    outer: &'static str,
    inner: &Pattern,
    span: codemap::Span,
    warnings: &mut Vec<LintWarning>,
) {
    let inner_name = match inner {
        Pattern::Optional(_, _) => Some("optional"),
        Pattern::ZeroOrMore(_, _) => Some("zeroOrMore"),
        Pattern::OneOrMore(_, _) => Some("oneOrMore"),
        _ => None,
    };
    let redundant = match (outer, inner_name) {
        // optional(optional(x)) = optional(x)
        ("optional", Some("optional")) => true,
        // optional(zeroOrMore(x)) = zeroOrMore(x)
        ("optional", Some("zeroOrMore")) => true,
        // zeroOrMore(zeroOrMore(x)) = zeroOrMore(x)
        ("zeroOrMore", Some("zeroOrMore")) => true,
        // zeroOrMore(oneOrMore(x)) = zeroOrMore(x)
        ("zeroOrMore", Some("oneOrMore")) => true,
        // zeroOrMore(optional(x)) = zeroOrMore(x)
        ("zeroOrMore", Some("optional")) => true,
        // oneOrMore(zeroOrMore(x)) = zeroOrMore(x)
        ("oneOrMore", Some("zeroOrMore")) => true,
        _ => false,
    };
    if redundant {
        warnings.push(LintWarning::RedundantWrapping {
            outer,
            inner: inner_name.unwrap(),
            span,
        });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::model::DefineRule;

    fn no_defs() -> Model {
        Model::new(Vec::new(), PatRef(0))
    }

    fn dummy_span() -> codemap::Span {
        let mut codemap = codemap::CodeMap::new();
        let file = codemap.add_file("dummy".to_string(), "x".to_string());
        file.span
    }

    fn empty() -> Pattern {
        Pattern::Empty(dummy_span())
    }

    fn not_allowed() -> Pattern {
        Pattern::NotAllowed(dummy_span())
    }

    fn text() -> Pattern {
        Pattern::Text(dummy_span())
    }

    #[test]
    fn no_warnings_for_clean_pattern() {
        let pat = Pattern::Choice(vec![empty(), text()], dummy_span());
        let warnings = lint_pattern(&no_defs(), &pat);
        assert!(warnings.is_empty());
    }

    #[test]
    fn dead_group_detected() {
        let pat = Pattern::Group(vec![text(), not_allowed()], dummy_span());
        let warnings = lint_pattern(&no_defs(), &pat);
        assert_eq!(warnings.len(), 1);
        assert!(warnings[0].is_dead_composite());
        if let LintWarning::DeadComposite { kind, .. } = &warnings[0] {
            assert_eq!(*kind, "group");
        }
    }

    #[test]
    fn dead_interleave_detected() {
        let pat = Pattern::Interleave(vec![text(), not_allowed()], dummy_span());
        let warnings = lint_pattern(&no_defs(), &pat);
        assert_eq!(warnings.len(), 1);
        assert!(warnings[0].is_dead_composite());
        if let LintWarning::DeadComposite { kind, .. } = &warnings[0] {
            assert_eq!(*kind, "interleave");
        }
    }

    #[test]
    fn redundant_optional_optional() {
        let inner = Pattern::Optional(Box::new(empty()), dummy_span());
        let pat = Pattern::Optional(Box::new(inner), dummy_span());
        let warnings = lint_pattern(&no_defs(), &pat);
        assert_eq!(warnings.len(), 1);
        assert!(warnings[0].is_redundant_wrapping());
        if let LintWarning::RedundantWrapping { outer, inner, .. } = &warnings[0] {
            assert_eq!(*outer, "optional");
            assert_eq!(*inner, "optional");
        }
    }

    #[test]
    fn redundant_optional_zero_or_more() {
        let inner = Pattern::ZeroOrMore(Box::new(text()), dummy_span());
        let pat = Pattern::Optional(Box::new(inner), dummy_span());
        let warnings = lint_pattern(&no_defs(), &pat);
        assert_eq!(warnings.len(), 1);
        assert!(warnings[0].is_redundant_wrapping());
        if let LintWarning::RedundantWrapping { outer, inner, .. } = &warnings[0] {
            assert_eq!(*outer, "optional");
            assert_eq!(*inner, "zeroOrMore");
        }
    }

    #[test]
    fn redundant_zero_or_more_zero_or_more() {
        let inner = Pattern::ZeroOrMore(Box::new(text()), dummy_span());
        let pat = Pattern::ZeroOrMore(Box::new(inner), dummy_span());
        let warnings = lint_pattern(&no_defs(), &pat);
        assert_eq!(warnings.len(), 1);
        if let LintWarning::RedundantWrapping { outer, inner, .. } = &warnings[0] {
            assert_eq!(*outer, "zeroOrMore");
            assert_eq!(*inner, "zeroOrMore");
        }
    }

    #[test]
    fn redundant_zero_or_more_one_or_more() {
        let inner = Pattern::OneOrMore(Box::new(text()), dummy_span());
        let pat = Pattern::ZeroOrMore(Box::new(inner), dummy_span());
        let warnings = lint_pattern(&no_defs(), &pat);
        assert_eq!(warnings.len(), 1);
        if let LintWarning::RedundantWrapping { outer, inner, .. } = &warnings[0] {
            assert_eq!(*outer, "zeroOrMore");
            assert_eq!(*inner, "oneOrMore");
        }
    }

    #[test]
    fn redundant_zero_or_more_optional() {
        let inner = Pattern::Optional(Box::new(text()), dummy_span());
        let pat = Pattern::ZeroOrMore(Box::new(inner), dummy_span());
        let warnings = lint_pattern(&no_defs(), &pat);
        assert_eq!(warnings.len(), 1);
        if let LintWarning::RedundantWrapping { outer, inner, .. } = &warnings[0] {
            assert_eq!(*outer, "zeroOrMore");
            assert_eq!(*inner, "optional");
        }
    }

    #[test]
    fn redundant_one_or_more_zero_or_more() {
        let inner = Pattern::ZeroOrMore(Box::new(text()), dummy_span());
        let pat = Pattern::OneOrMore(Box::new(inner), dummy_span());
        let warnings = lint_pattern(&no_defs(), &pat);
        assert_eq!(warnings.len(), 1);
        if let LintWarning::RedundantWrapping { outer, inner, .. } = &warnings[0] {
            assert_eq!(*outer, "oneOrMore");
            assert_eq!(*inner, "zeroOrMore");
        }
    }

    #[test]
    fn no_redundant_one_or_more_optional() {
        // oneOrMore(optional(x)) is NOT redundant — it means "1+ of (x or nothing)"
        let inner = Pattern::Optional(Box::new(text()), dummy_span());
        let pat = Pattern::OneOrMore(Box::new(inner), dummy_span());
        let warnings = lint_pattern(&no_defs(), &pat);
        assert!(warnings.is_empty());
    }

    #[test]
    fn no_redundant_one_or_more_one_or_more() {
        // oneOrMore(oneOrMore(x)) is actually equivalent to oneOrMore(x), but the simplification
        // rules don't flag it since it's arguable. If needed, add later.
        let inner = Pattern::OneOrMore(Box::new(text()), dummy_span());
        let pat = Pattern::OneOrMore(Box::new(inner), dummy_span());
        let warnings = lint_pattern(&no_defs(), &pat);
        assert!(warnings.is_empty());
    }

    #[test]
    fn follows_refs_once() {
        // Build a Ref that points to a pattern with a warning (dead group)
        let span = dummy_span();
        let inner_pat = Pattern::Group(vec![text(), not_allowed()], dummy_span());
        let define = DefineRule::AssignCombine(span, None, inner_pat);
        let model = Model::new(vec![Some(define)], PatRef(0));
        let ref_pat = Pattern::Ref(dummy_span(), "test".to_string(), PatRef(0));
        let warnings = lint_pattern(&model, &ref_pat);
        assert_eq!(warnings.len(), 1);
        assert!(warnings[0].is_dead_composite());
    }

    #[test]
    fn handles_recursive_refs() {
        // Build a self-referencing Ref — lint should not infinite loop
        let ref_pat = Pattern::Ref(dummy_span(), "rec".to_string(), PatRef(0));
        let choice = Pattern::Choice(vec![text(), ref_pat], dummy_span());
        let define = DefineRule::AssignCombine(dummy_span(), None, choice);
        let model = Model::new(vec![Some(define)], PatRef(0));

        let top = Pattern::Ref(dummy_span(), "rec".to_string(), PatRef(0));
        // Should terminate without warnings (no NotAllowed in the choice)
        let warnings = lint_pattern(&model, &top);
        assert!(warnings.is_empty());
    }
}
