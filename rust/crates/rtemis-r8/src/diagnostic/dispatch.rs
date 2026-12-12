//! The record of a call of a generic that no method serves ([`method_missing_refusal`]):
//! the methods that the generic has, nearest first, and what the nearest take
//! where the call differs.
//!
//! spec: R8/class-system#multiple-dispatch

use super::{Diagnostic, Kind, Object, Received, Severity, Suggestion};
use crate::ir::dispatch::{Arg, applying, arg_text, positions};
use crate::ir::{ImplDef, TraitDef};
use crate::problem::{Syntax, others};
use crate::rules::TypeLookup;

/// The most methods that the line Expected lists.
const LISTED: usize = 6;

/// The most classes that a suggestion lists.
const CLASSES: usize = 8;

/// Items separated by commas, the last after `or`.
fn or_list(items: &[String]) -> String {
    match items {
        [] => String::new(),
        [a] => a.clone(),
        [a, b] => format!("{a} or {b}"),
        _ => format!(
            "{}, or {}",
            items[..items.len() - 1].join(", "),
            items[items.len() - 1]
        ),
    }
}

/// The trait of R8 whose impls give named columns.
pub const TABULAR: &str = "R8::Tabular";

/// The trait of R8 whose impls convert a value of a source type to a type.
pub const FROM: &str = "R8::From";

/// The record `d` of `method_missing` for a method of the type `target` that
/// a value reaches through an impl of [`FROM`] to `target`, as `to_raven()`
/// reaches the method of `R8::Raven` for a named list of columns: Expected
/// adds the source of each impl of `From` to `target` in `docs`, in their
/// order. `d` is unchanged where `target` has none.
pub fn with_from_sources(
    d: &mut Diagnostic,
    docs: &crate::rules::DocumentSet,
    target: &crate::name::QualifiedName,
) {
    let Ok(from) = crate::name::QualifiedName::parse(FROM) else {
        return;
    };
    let sources: Vec<String> = crate::ir::dispatch::impls_by_namespace(docs, &from)
        .into_iter()
        .filter(|(_, i)| matches!(&i.target, crate::ir::TypeRef::Named { name } if name == target))
        .filter_map(|(_, i)| i.type_args.first().map(ToString::to_string))
        .collect();
    if sources.is_empty() {
        return;
    }
    if let Some(e) = &mut d.expected {
        e.push_str(&format!(
            "; or a value of a class that converts to `{target}` through `From`: {}",
            or_list(&sources)
        ));
    }
}

/// The conversions that give an argument without a method of the trait
/// `trait_name` a value that has one, as suggestions: for [`TABULAR`], a
/// named list of columns converts to a raven by `r8convert(x, Raven)`
/// ([`super::facts::list_to_raven()`]); the argument is named `argument`.
pub fn conversions(trait_name: &str, args: &[Arg], argument: &str) -> Vec<Suggestion> {
    let list = matches!(
        args.first(),
        Some(Arg::Base { storage, dims: 0 }) if storage == "list"
    );
    if trait_name == TABULAR && list {
        vec![Suggestion::call(
            super::facts::list_to_raven(super::call::reference(argument)),
            "converts a named list of columns to a raven",
        )]
    } else {
        Vec::new()
    }
}

/// The record of a call of the method `method` of the trait `t`, as the host
/// calls it, whose dispatched arguments are `args`, that none of `impls`
/// serves. Expected lists the methods, nearest first (the most positions
/// that apply); a suggestion names, for each position where the nearest
/// methods differ from the call in that position alone, the classes they take
/// there.
pub fn method_missing_refusal(
    lookup: &dyn TypeLookup,
    t: &TraitDef,
    method: &str,
    impls: &[&ImplDef],
    args: &[Arg],
    s: &dyn Syntax,
) -> Diagnostic {
    let arity = t.dispatch_arity();
    let params: Vec<String> = t
        .methods
        .iter()
        .find(|m| m.name.as_str() == method)
        .or(t.methods.first())
        .map(|m| {
            m.dispatch_positions()
                .into_iter()
                .map(|i| m.params[i].name().to_string())
                .collect()
        })
        .unwrap_or_default();
    let name = |i: usize| {
        params
            .get(i)
            .cloned()
            .unwrap_or_else(|| format!("{}", i + 1))
    };
    let kinds: Vec<String> = args.iter().map(arg_text).collect();
    let call = kinds
        .iter()
        .enumerate()
        .map(|(i, k)| format!("{}: {k}", name(i)))
        .collect::<Vec<_>>()
        .join(", ");
    let fits = applying(lookup, impls, arity, args);
    let tuples: Vec<Vec<String>> = impls
        .iter()
        .map(|imp| {
            positions(imp, arity)
                .iter()
                .map(ToString::to_string)
                .collect()
        })
        .collect();
    let mut order: Vec<usize> = (0..impls.len()).collect();
    order.sort_by_key(|&k| std::cmp::Reverse(fits[k].iter().filter(|&&f| f).count()));
    let text = |k: usize| {
        if arity == 1 {
            tuples[k].join(", ")
        } else {
            format!("({})", tuples[k].join(", "))
        }
    };
    let mut listed: Vec<String> = order.iter().take(LISTED).map(|&k| text(k)).collect();
    if impls.len() > LISTED {
        listed.push(format!("and {}", others(impls.len() - LISTED)));
    }
    let expected = match impls.len() {
        0 => format!("a method of `{method}()`, which has none"),
        1 => format!("the one method of `{method}()`: {}", listed.join(", ")),
        n => format!(
            "one of the {n} methods of `{method}()`: {}",
            listed.join(", ")
        ),
    };
    // For each position, the classes there of the methods that apply in
    // every other position.
    let mut suggestions = Vec::new();
    if arity > 1 {
        for d in 0..arity {
            let mut classes: Vec<String> = Vec::new();
            for k in 0..impls.len() {
                let only_d = fits[k]
                    .iter()
                    .enumerate()
                    .all(|(i, &f)| if i == d { !f } else { f });
                if only_d
                    && let Some(c) = tuples[k].get(d)
                    && !classes.contains(c)
                {
                    classes.push(c.clone());
                }
            }
            if classes.is_empty() {
                continue;
            }
            let more = classes.len().saturating_sub(CLASSES);
            classes.truncate(CLASSES);
            if more > 0 {
                classes.push(others(more));
            }
            let others: Vec<String> = (0..arity)
                .filter(|&i| i != d)
                .map(|i| s.name(&name(i)))
                .collect();
            suggestions.push(Suggestion::words(format!(
                "give {} of {}, which the methods for this {} take",
                s.name(&name(d)),
                or_list(&classes),
                others.join(" and ")
            )));
        }
    }
    Diagnostic {
        code: "method_missing".to_string(),
        kind: Kind::Dispatch,
        severity: Severity::Error,
        function: None,
        headline: format!("No method of `{method}()` serves ({call})."),
        detail: None,
        expected: Some(expected),
        received: Some(Received {
            text: Some(call),
            ..Received::of(Object::Other)
        }),
        suggestions,
        problems: Vec::new(),
        cause: None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::name::QualifiedName;
    use crate::problem::RSyntax;
    use crate::rules::DocumentSet;
    use serde_json::json;

    #[test]
    fn a_miss_names_the_nearest_methods_and_what_differs() {
        let doc = crate::ir::IrDocument::from_json(&json!({
            "$ir": 1, "namespace": "demo",
            "traits": [{"name": "m", "description": "", "generic": true, "methods": [{
                "name": "m", "description": "",
                "params": [{"name": "x", "dispatch": true}, {"name": "f", "dispatch": true}]
            }]}],
            "impls": [
                {"trait": "demo::m", "type_args": [{"kind": "host_class", "host": "r", "class": "r8_function", "system": "s3"}],
                 "target": {"kind": "host_class", "host": "r", "class": "list", "system": "implicit"}, "methods": []},
                {"trait": "demo::m", "type_args": [{"kind": "host_class", "host": "r", "class": "r8_calc", "system": "s3"}],
                 "target": {"kind": "host_class", "host": "r", "class": "data.frame", "system": "s3"}, "methods": []}
            ]
        })
        .to_string(), &crate::rules::NoLookup)
        .unwrap();
        let docs = DocumentSet::from(vec![doc]);
        let tr = QualifiedName::parse("demo::m").unwrap();
        let t = docs.trait_of(&tr).unwrap().clone();
        let impls: Vec<&ImplDef> = crate::ir::dispatch::impls_by_namespace(&docs, &tr)
            .into_iter()
            .map(|(_, i)| i)
            .collect();
        let args = [
            Arg::Base {
                storage: "list".into(),
                dims: 0,
            },
            Arg::Base {
                storage: "function".into(),
                dims: 0,
            },
        ];
        let d = method_missing_refusal(&docs, &t, "m", &impls, &args, &RSyntax);
        assert_eq!(
            d.render(&RSyntax),
            "No method of `m()` serves (x: list, f: function). [method_missing]\n    \
             Expected: one of the 2 methods of `m()`: (list, r8_function), (data.frame, r8_calc)\n    \
             Received: x: list, f: function\n  \
             Suggestion: give `f` of r8_function, which the methods for this `x` take"
        );
    }
}
