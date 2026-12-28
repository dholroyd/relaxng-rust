use crate::model::{Model, PatRef, Pattern};
use crate::source::SourceSpan;
use std::collections::{HashMap, HashSet};

/// Lint warnings for patterns that are technically valid but likely unintended.
#[derive(Debug)]
pub enum LintWarning {
    /// A Group or Interleave contains NotAllowed, making the whole pattern dead.
    DeadComposite {
        kind: &'static str,
        span: SourceSpan,
    },
    /// Redundant nesting, e.g. Optional(Optional(x)).
    RedundantWrapping {
        outer: &'static str,
        inner: &'static str,
        span: SourceSpan,
    },
    /// Datatype facets that the spec allows, but which no value satisfies.
    EmptyDatatype {
        datatype: &'static str,
        /// The names and values of the facets
        facets: Vec<(&'static str, String)>,
        span: SourceSpan,
    },
    /// Definitions that each require the next, and the last requires the first, so that no finite
    /// document could match them.
    EndlessRecursion {
        /// The name of each definition, and where the one before requires it
        refs: Vec<(String, SourceSpan)>,
    },
}

/// Walk a compiled pattern tree and collect lint warnings.
pub fn lint_pattern(model: &Model, pat: &Pattern) -> Vec<LintWarning> {
    let mut warnings = Vec::new();
    let mut seen = HashSet::new();
    lint_walk(model, pat, &mut warnings, &mut seen);
    lint_recursion(model, seen, &mut warnings);
    warnings
}

fn lint_recursion(model: &Model, refs: HashSet<PatRef>, warnings: &mut Vec<LintWarning>) {
    let rules: HashMap<PatRef, &Pattern> = refs
        .into_iter()
        .filter_map(|r| Some((r, model.get(r)?.pattern())))
        .collect();
    let mut endless: HashSet<PatRef> = rules.keys().copied().collect();
    loop {
        let finite: Vec<PatRef> = endless
            .iter()
            .copied()
            .filter(|r| endless_ref(rules[r], &endless).is_none())
            .collect();
        if finite.is_empty() {
            break;
        }
        for r in finite {
            endless.remove(&r);
        }
    }

    // Following what each requires always leads to a cycle, which is the actual problem
    let next: HashMap<PatRef, (PatRef, &str, SourceSpan)> = endless
        .iter()
        .filter_map(|r| Some((*r, endless_ref(rules[r], &endless)?)))
        .collect();
    let mut cycles = Vec::new();
    let mut visited = HashSet::new();
    for &start in &endless {
        let mut path = Vec::new();
        let mut current = start;
        while visited.insert(current) {
            path.push(current);
            current = next[&current].0;
        }
        // Otherwise, this led to a cycle that was already found
        if let Some(cycle_start) = path.iter().position(|r| *r == current) {
            let mut refs: Vec<(String, SourceSpan)> = path[cycle_start..]
                .iter()
                .map(|r| (next[r].1.to_string(), next[r].2))
                .collect();
            let first = (0..refs.len()).min_by_key(|&i| refs[i].1).unwrap_or(0);
            refs.rotate_left(first);
            cycles.push(refs);
        }
    }
    cycles.sort_by_key(|refs| refs[0].1);
    warnings.extend(
        cycles
            .into_iter()
            .map(|refs| LintWarning::EndlessRecursion { refs }),
    );
}

/// A reference to one of the `endless` definitions that `pattern` can't match without, if any.
/// `notAllowed` doesn't count, since schemas use it deliberately to disable things.
fn endless_ref<'a>(
    pattern: &'a Pattern,
    endless: &HashSet<PatRef>,
) -> Option<(PatRef, &'a str, SourceSpan)> {
    match pattern {
        Pattern::Ref(span, name, pat_ref) => {
            endless
                .contains(pat_ref)
                .then_some((*pat_ref, name.as_str(), *span))
        }
        Pattern::Group(pats, _) | Pattern::Interleave(pats, _) => {
            pats.iter().find_map(|p| endless_ref(p, endless))
        }
        Pattern::Choice(pats, _) => {
            let mut refs = pats.iter().map(|p| endless_ref(p, endless));
            let first = refs.next()??;
            refs.all(|r| r.is_some()).then_some(first)
        }
        Pattern::OneOrMore(p, _)
        | Pattern::Mixed(p, _)
        | Pattern::List(p, _)
        | Pattern::Element(_, p, _, _)
        | Pattern::Attribute(_, p, _, _) => endless_ref(p, endless),
        Pattern::Optional(..)
        | Pattern::ZeroOrMore(..)
        | Pattern::Empty(_)
        | Pattern::Text(_)
        | Pattern::NotAllowed(_)
        | Pattern::DatatypeValue { .. }
        | Pattern::DatatypeName { .. } => None,
    }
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
                && let Some(facets) = xsd.empty_facets()
            {
                warnings.push(LintWarning::EmptyDatatype {
                    datatype: xsd.name(),
                    facets,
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
    span: SourceSpan,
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
    use crate::model::{Compiler, DefineRule, Files, Syntax};
    use std::path::Path;

    fn no_defs() -> Model {
        Model::new(Vec::new(), PatRef(0))
    }

    fn dummy_span() -> SourceSpan {
        SourceSpan::dummy()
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

    fn lint(schema: &str) -> Vec<LintWarning> {
        struct OneFile(String);
        impl Files for OneFile {
            fn load(&self, _: &Path) -> std::io::Result<String> {
                Ok(self.0.clone())
            }
        }
        let mut compiler = Compiler::new(OneFile(schema.to_string()), Syntax::Compact);
        let model = compiler.compile(Path::new("test.rnc")).unwrap().model;
        lint_pattern(&model, model.start_rule().pattern())
    }

    fn empty_facets(datatype: &str) -> Vec<(&'static str, String)> {
        match lint(&format!("start = element x {{ {datatype} }}")).pop() {
            Some(LintWarning::EmptyDatatype { facets, .. }) => facets,
            None => vec![],
            other => panic!("{other:?}"),
        }
    }

    #[test]
    fn empty_datatypes() {
        let facet = |name, value: &str| (name, value.to_string());
        assert_eq!(
            empty_facets(r#"xsd:string { pattern = "[a-c-[a-z]]" }"#),
            [facet("pattern", "[a-c-[a-z]]")]
        );
        assert_eq!(
            empty_facets(r#"xsd:token { pattern = "é{3}" minLength = "4" }"#),
            [facet("pattern", "é{3}"), facet("minLength", "4")]
        );
        assert_eq!(
            empty_facets(r#"xsd:token { pattern = "a{3,}" minLength = "1" maxLength = "2" }"#),
            [facet("pattern", "a{3,}"), facet("maxLength", "2")]
        );
        assert_eq!(
            empty_facets(r#"xsd:NCName { pattern = "a|bb" length = "3" }"#),
            [facet("pattern", "a|bb"), facet("length", "3")]
        );
        assert_eq!(
            empty_facets(r#"xsd:boolean { pattern = "yes|no" }"#),
            [facet("pattern", "yes|no")]
        );
        assert_eq!(
            empty_facets(r#"xsd:int { minExclusive = "1" maxExclusive = "2" }"#),
            [facet("minExclusive", "1"), facet("maxExclusive", "2")]
        );
    }

    #[test]
    fn datatypes_with_values() {
        for datatype in [
            r#"xsd:token { pattern = "é{3}" length = "3" }"#,
            r#"xsd:token { pattern = "a*" minLength = "100" }"#,
            r#"xsd:boolean { pattern = "[01]" }"#,
            r#"xsd:hexBinary { pattern = "[0-9A-F]{4}" length = "2" }"#,
        ] {
            assert_eq!(empty_facets(datatype), []);
        }
    }

    fn endless(schema: &str) -> Vec<Vec<String>> {
        lint(schema)
            .into_iter()
            .map(|w| match w {
                LintWarning::EndlessRecursion { refs } => {
                    refs.into_iter().map(|(name, _)| name).collect()
                }
                other => panic!("{other:?}"),
            })
            .collect()
    }

    #[test]
    fn endless_recursion() {
        assert_eq!(
            endless("start = element root { a }  a = element a { text, a }"),
            [["a"]]
        );
        assert_eq!(
            endless(
                "start = element root { a? }
                a = element a { b+ }
                b = element b { c | a }
                c = element c { b }"
            ),
            [["c", "b"]]
        );
    }

    #[test]
    fn recursion_that_can_end() {
        for schema in [
            "start = a  a = element a { a? }",
            "start = a  a = element a { a* }",
            "start = a  a = element a { a | b }  b = element b { empty }",
            "start = element root { a? }  a = element a { notAllowed }",
        ] {
            assert_eq!(endless(schema), [] as [Vec<String>; 0], "{schema}");
        }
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
