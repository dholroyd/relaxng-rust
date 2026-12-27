use crate::model::{Model, NameClass, PatRef, Pattern};
use arbitrary::Unstructured;
use std::collections::HashSet;

/// Names explicitly declared in the schema, used to bias wildcard name
/// resolution toward schema-native vocabulary.
///
/// Collected once at [`crate::exemplifier::Generator`] construction time by walking the
/// entire pattern tree.
#[derive(Debug, Default, Clone)]
pub struct Vocabulary {
    /// `(local_name, namespace_uri)` pairs from `Named` name classes in element position.
    pub element_names: Vec<(String, String)>,
    /// `(local_name, namespace_uri)` pairs from `Named` name classes in attribute position.
    pub attr_names: Vec<(String, String)>,
}

impl Vocabulary {
    /// Walk `pattern` and collect all explicitly-named element and attribute names.
    pub fn from_pattern(model: &Model, pattern: &Pattern) -> Self {
        let mut vocab = Vocabulary::default();
        collect_vocab(model, pattern, &mut vocab, &mut HashSet::new());
        vocab.element_names.sort();
        vocab.element_names.dedup();
        vocab.attr_names.sort();
        vocab.attr_names.dedup();
        vocab
    }
}

fn collect_vocab(
    model: &Model,
    pattern: &Pattern,
    vocab: &mut Vocabulary,
    visiting: &mut HashSet<PatRef>,
) {
    match pattern {
        Pattern::Element(nc, p, _, _) => {
            if let NameClass::Named {
                name,
                namespace_uri,
            } = nc
            {
                vocab
                    .element_names
                    .push((name.clone(), namespace_uri.clone()));
            }
            collect_vocab(model, p, vocab, visiting);
        }
        Pattern::Attribute(nc, p, _, _) => {
            if let NameClass::Named {
                name,
                namespace_uri,
            } = nc
            {
                vocab.attr_names.push((name.clone(), namespace_uri.clone()));
            }
            collect_vocab(model, p, vocab, visiting);
        }
        Pattern::Choice(branches, _) => {
            for b in branches {
                collect_vocab(model, b, vocab, visiting);
            }
        }
        Pattern::Group(pats, _) | Pattern::Interleave(pats, _) => {
            for p in pats {
                collect_vocab(model, p, vocab, visiting);
            }
        }
        Pattern::ZeroOrMore(p, _)
        | Pattern::OneOrMore(p, _)
        | Pattern::Optional(p, _)
        | Pattern::Mixed(p, _)
        | Pattern::List(p, _) => collect_vocab(model, p, vocab, visiting),
        Pattern::Ref(_, _, pat_ref) => {
            let ptr = *pat_ref;
            if visiting.contains(&ptr) {
                return;
            }
            visiting.insert(ptr);
            if let Some(rule) = model.get(ptr) {
                collect_vocab(model, rule.pattern(), vocab, visiting);
            }
            visiting.remove(&ptr);
        }
        Pattern::DatatypeName {
            except: Some(e), ..
        } => collect_vocab(model, e, vocab, visiting),
        Pattern::Empty(_)
        | Pattern::Text(_)
        | Pattern::NotAllowed(_)
        | Pattern::DatatypeValue { .. }
        | Pattern::DatatypeName { except: None, .. } => {}
    }
}

/// Whether a name is being resolved in element or attribute position.
/// Controls which slice of the [`Vocabulary`] is consulted.
#[derive(Copy, Clone)]
pub enum NameContext {
    Element,
    Attribute,
}

fn vocab_pool<'a>(vocab: &'a Vocabulary, ctx: NameContext) -> &'a [(String, String)] {
    match ctx {
        NameContext::Element => &vocab.element_names,
        NameContext::Attribute => &vocab.attr_names,
    }
}

/// Fallback pool used only when the schema declares no named elements/attributes.
const ANY_NAME_POOL: &[&str] = &["a", "b", "item", "value", "node", "data", "elem", "x"];

/// Used for invented names when the schema excludes names in no namespace.
const FOREIGN_NAMESPACE: &str = "urn:example:foreign";

/// Resolve a `NameClass` to a concrete `(local_name, namespace_uri)` pair.
///
/// For `Named` classes the result is fixed.  For `AnyName` and `NsName` the
/// resolver first tries to pick from the set of names explicitly declared in
/// the schema (`vocab`), falling back to a small generic pool only when the
/// schema itself declares no names of the appropriate kind.
pub fn pick_name(
    nc: &NameClass,
    u: &mut Unstructured,
    vocab: &Vocabulary,
    ctx: NameContext,
) -> Result<(String, String), arbitrary::Error> {
    match nc {
        NameClass::Named {
            namespace_uri,
            name,
        } => Ok((name.clone(), namespace_uri.clone())),

        NameClass::NsName { .. } | NameClass::AnyName { .. } => {
            let candidates = vocab_candidates(nc, vocab, ctx);
            if let Ok(chosen) = u.choose(&candidates) {
                return Ok((*chosen).clone());
            }
            let local = if let NameClass::NsName { .. } = nc {
                gen_ncname(u)?
            } else {
                u.choose(ANY_NAME_POOL).unwrap_or(&"elem").to_string()
            };
            Ok(invent_name(nc, &local))
        }

        NameClass::Alt { a, b } => {
            let choice = u.arbitrary::<bool>().unwrap_or(false);
            if choice {
                pick_name(a, u, vocab, ctx)
            } else {
                pick_name(b, u, vocab, ctx)
            }
        }
    }
}

/// The names declared in the schema that `nc` allows.
pub(crate) fn vocab_candidates<'a>(
    nc: &NameClass,
    vocab: &'a Vocabulary,
    ctx: NameContext,
) -> Vec<&'a (String, String)> {
    vocab_pool(vocab, ctx)
        .iter()
        .filter(|(local, ns)| name_class_matches(nc, local, ns))
        .collect()
}

/// Make a name that `nc` allows, based on `local`, for when the schema declares no suitable name.
pub(crate) fn invent_name(nc: &NameClass, local: &str) -> (String, String) {
    let ns = match nc {
        NameClass::Named {
            namespace_uri,
            name,
        } => return (name.clone(), namespace_uri.clone()),
        NameClass::Alt { a, .. } => return invent_name(a, local),
        NameClass::NsName { namespace_uri, .. } => namespace_uri.clone(),
        NameClass::AnyName { except: None } => String::new(),
        NameClass::AnyName {
            except: Some(except),
        } => std::iter::once(String::new())
            .chain(numbered(FOREIGN_NAMESPACE))
            .find(|ns| !has_ns_name(except, ns))
            .expect("numbered() is infinite"),
    };
    // Only finitely many names in `ns` can be excluded, as an except within `ns:*` can't have
    // wildcards, and one within `*` has none for this `ns`.
    let local = numbered(local)
        .find(|local| name_class_matches(nc, local, &ns))
        .expect("numbered() is infinite");
    (local, ns)
}

/// `base`, `base1`, `base2`, ...
fn numbered(base: &str) -> impl Iterator<Item = String> {
    std::iter::once(base.to_string()).chain((1u64..).map(move |i| format!("{base}{i}")))
}

/// Does `nc` have a wildcard for `ns`?
fn has_ns_name(nc: &NameClass, ns: &str) -> bool {
    match nc {
        NameClass::NsName { namespace_uri, .. } => namespace_uri == ns,
        NameClass::Alt { a, b } => has_ns_name(a, ns) || has_ns_name(b, ns),
        NameClass::Named { .. } | NameClass::AnyName { .. } => false,
    }
}

/// Generate a short valid XML NCName.
pub(crate) fn gen_ncname(u: &mut Unstructured) -> Result<String, arbitrary::Error> {
    const STARTS: &[u8] = b"abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ_";
    const CONTINUES: &[u8] = b"abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-";

    let start_byte = u.choose(STARTS).copied().unwrap_or(b'a');
    let len = u.int_in_range(0usize..=4).unwrap_or(0);
    let mut name = String::new();
    name.push(start_byte as char);
    for _ in 0..len {
        let c = u.choose(CONTINUES).copied().unwrap_or(b'a');
        name.push(c as char);
    }
    Ok(name)
}

/// Check if a name matches a NameClass.
fn name_class_matches(nc: &NameClass, local: &str, ns: &str) -> bool {
    match nc {
        NameClass::Named {
            namespace_uri,
            name,
        } => name == local && namespace_uri == ns,
        NameClass::NsName {
            namespace_uri,
            except,
        } => {
            ns == namespace_uri
                && except
                    .as_ref()
                    .map(|e| !name_class_matches(e, local, ns))
                    .unwrap_or(true)
        }
        NameClass::AnyName { except } => except
            .as_ref()
            .map(|e| !name_class_matches(e, local, ns))
            .unwrap_or(true),
        NameClass::Alt { a, b } => {
            name_class_matches(a, local, ns) || name_class_matches(b, local, ns)
        }
    }
}
