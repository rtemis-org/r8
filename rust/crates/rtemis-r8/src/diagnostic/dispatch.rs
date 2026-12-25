//! The records of the calls of generics and trait methods that dispatch
//! refuses ([`DispatchRefusal::record`]), among them the call that no method
//! serves ([`method_missing_refusal`]): the methods that the generic has,
//! nearest first, and what the nearest take where the call differs.
//!
//! spec: R8/class-system#multiple-dispatch

use super::facts::{RAVEN, class_words, type_words, value_words};
use super::messages::Message;
use super::messages::dispatch::{
    DispatchAmbiguous, FromImplMissing, ImplDoesNotApply, ImplMissing, NextImplNotDescendant,
    NextImplOfFrom, NextImplUnregistered, ObjectAlteredDispatch, TO_RAVEN_TAKES, TraitUnregistered,
    TypeStaleDispatch, UnknownTraitMethod,
};
use super::relations::Relation;
use super::{Diagnostic, Kind, Object, Received, Severity, Suggestion};
use crate::compiled::Snapshot;
use crate::ir::dispatch::{Arg, applying, arg_text, positions};
use crate::ir::{ImplDef, ImplKey, TraitDef, TypeDef, TypeRef};
use crate::name::QualifiedName;
use crate::problem::{Syntax, or_list, others};
use crate::resolution::{DispatchRefusal, StaleType, from_route};
use crate::rules::TypeLookup;

/// The most methods that the line Expected lists.
const LISTED: usize = 6;

/// The most classes that a suggestion lists.
const CLASSES: usize = 8;

/// R's classes of R8 that a constructor of R8 builds: each class, the
/// constructor, and what it does. A refusal whose suggestion names one of
/// these classes adds a call of its constructor ([`method_missing_refusal`]).
const CONSTRUCTED: [(&str, &str, &str); 3] = [
    (
        "r8_function",
        "R8::new_function",
        "declares a typed function",
    ),
    (
        "r8_calc",
        "R8::calc",
        "writes an expression over a table's columns",
    ),
    (
        "r8_each",
        "R8::each",
        "selects columns by name, base type, or pattern",
    ),
];

/// The trait of R8 whose impls give named columns.
pub const TABULAR: &str = "R8::Tabular";

/// The trait of R8 whose impls convert a value of a source type to a type.
pub const FROM: &str = "R8::From";

/// The method that a value without an impl of its trait reaches through an
/// impl of [`FROM`]: the method of [`TABULAR`] that gives a table, for a value
/// that converts to [`crate::ir::dispatch::RAVEN`].
pub const TO_RAVEN: &str = "to_raven";

/// The method of [`TABULAR`] that gives a value's named columns.
const COLUMNS: &str = "columns";

/// The methods of R8's standard traits that a host exports as functions of R8,
/// such as `partial_cmp`, which R exports as `r8partial_cmp()`.
const EXPORTED: [&str; 2] = ["partial_cmp", "to_raven"];

/// A position of an impl as a message of dispatch writes it: a qualified type
/// name, a base kind, `any`, or the name of a host class in double quotes.
pub fn position_text(t: &TypeRef) -> String {
    match t {
        TypeRef::HostClass { class, .. } => format!("\"{class}\""),
        other => other.to_string(),
    }
}

impl StaleType {
    /// The refusal of a value of the type, or of the type itself, by a call that
    /// reads it. spec: R8/class-system#inheritance
    pub fn relation(&self) -> Relation {
        let (type_name, parent, through) = self.names();
        Relation::TypeStale {
            received: Received {
                class: Some(type_name.clone()),
                ..Received::of(Object::Type)
            },
            type_name,
            parent,
            through,
        }
    }
}

impl DispatchRefusal {
    /// The record of a call of the method `method` of the trait `tr` with the
    /// dispatched arguments `args`, or of its continuation, which
    /// [`Snapshot::resolve`], [`Snapshot::next_impl`], or
    /// [`Snapshot::named_impl`] of `docs` refused. `None` for a value of
    /// another declaration, whose difference the host reads from the value,
    /// and for the refusals of an upcast ([`DispatchRefusal::upcast_record`])
    /// and of a conversion without an impl
    /// ([`DispatchRefusal::conversion_record`]).
    /// spec: R8/class-system#multiple-dispatch
    pub fn record(
        &self,
        docs: &Snapshot,
        tr: &QualifiedName,
        method: &str,
        args: &[Arg],
        s: &dyn Syntax,
    ) -> Option<Diagnostic> {
        let (trait_name, method_name) = (tr.to_string(), method.to_string());
        let message = |m: &dyn Message| Diagnostic::message(m, s);
        let texts = |k: &ImplKey| k.types().map(position_text).collect();
        // The function that the user calls, for a call of any host.
        let function = Some(format!("{}::{method}", tr.namespace));
        Some(match self {
            DispatchRefusal::TraitUnregistered => message(&TraitUnregistered {
                trait_name,
                method: Some(method_name),
                own: false,
            }),
            DispatchRefusal::MethodUnknown => message(&UnknownTraitMethod {
                name: method_name,
                trait_name,
            }),
            DispatchRefusal::ObjectAltered { .. } => message(&ObjectAlteredDispatch {
                trait_name,
                method: method_name,
            })
            .with_function(function),
            DispatchRefusal::TypeStale(t) => {
                let (type_name, parent, through) = t.names();
                message(&TypeStaleDispatch {
                    type_name,
                    parent,
                    through: Some(through),
                })
            }
            DispatchRefusal::Ambiguous(a) => message(&DispatchAmbiguous {
                trait_name,
                method: method_name,
                types: args
                    .iter()
                    .map(|a| match a {
                        Arg::Type(t) | Arg::OtherDeclaration(t) => Some(t.to_string()),
                        _ => None,
                    })
                    .collect(),
                above: a.above,
                tuple: texts(&a.first),
                other: texts(&a.second),
                meet: a.meet.iter().flatten().map(position_text).collect(),
            })
            .with_function(function),
            DispatchRefusal::MethodMissing { .. } => method_missing(docs, tr, method, args, s)?,
            DispatchRefusal::NextOfFrom => message(&NextImplOfFrom {}),
            DispatchRefusal::RunningDoesNotApply { running, position } => {
                message(&NextImplNotDescendant {
                    after: position_text(running.types().nth(*position)?),
                    type_name: args.get(*position).map(arg_text).unwrap_or_default(),
                })
            }
            DispatchRefusal::RunningUnregistered(k) => message(&NextImplUnregistered {
                trait_name,
                method: method_name,
                positions: texts(k),
            }),
            DispatchRefusal::ImplMissing(k) => message(&ImplMissing {
                trait_name,
                positions: texts(k),
                classes: Some(
                    docs.classes_named(k, None)
                        .iter()
                        .map(|c| s.call(c))
                        .collect(),
                ),
            }),
            DispatchRefusal::ImplDoesNotApply { named, position } => message(&ImplDoesNotApply {
                trait_name,
                positions: texts(named),
                arg: dispatched_name(docs, tr, method, *position)?,
                type_name: args.get(*position).map(arg_text).unwrap_or_default(),
            }),
            DispatchRefusal::OtherDeclaration { .. }
            | DispatchRefusal::UpcastOfStale(_)
            | DispatchRefusal::NotAncestor { .. }
            | DispatchRefusal::ConversionMissing { .. } => return None,
        })
    }

    /// The record of the conversion of the value of the kind `arg` to the type
    /// `target`, which [`Snapshot::conversion`] of `docs` refused. `None` for
    /// the refusals of a continuation and of an upcast to a type apart.
    /// spec: R8/class-system#resolution-and-standard-traits-in-r
    pub fn conversion_record(
        &self,
        docs: &Snapshot,
        target: &QualifiedName,
        arg: &Arg,
        s: &dyn Syntax,
    ) -> Option<Diagnostic> {
        match self {
            DispatchRefusal::ConversionMissing { sources } => {
                let mut d = Diagnostic::message(
                    &FromImplMissing {
                        target: target.to_string(),
                        sources: sources.clone(),
                        classes: None,
                    },
                    s,
                );
                d.suggestions.extend(way_to(docs, target));
                Some(d)
            }
            DispatchRefusal::UpcastOfStale(t) => {
                self.upcast_record(&t.type_name, target, Received::of(Object::Type), s)
            }
            // Two impls of `R8::From`, or two that give a value its columns.
            _ => {
                let from = QualifiedName::parse(FROM).expect("a qualified name");
                let (tr, method) = match self {
                    DispatchRefusal::Ambiguous(a) if a.first.r#trait != from => {
                        (&a.first.r#trait, COLUMNS)
                    }
                    _ => (&from, "from"),
                };
                self.record(docs, tr, method, std::slice::from_ref(arg), s)
            }
        }
    }

    /// The record of the upcast of a value of the type `source` to `target`,
    /// which [`Snapshot::check_upcast`] refused; `received` is the type object
    /// given, as the host describes it. `None` for the refusal of a call.
    /// spec: R8/class-system#inheritance
    pub fn upcast_record(
        &self,
        source: &QualifiedName,
        target: &QualifiedName,
        received: Received,
        s: &dyn Syntax,
    ) -> Option<Diagnostic> {
        let relation = match self {
            DispatchRefusal::UpcastOfStale(t) => t.relation(),
            DispatchRefusal::NotAncestor { ancestors } => Relation::NotAncestor {
                target: target.to_string(),
                source: source.to_string(),
                ancestors: ancestors.iter().map(ToString::to_string).collect(),
                received,
            },
            _ => return None,
        };
        Some(Diagnostic::refusal(&relation, s))
    }
}

/// The name of the dispatched parameter at `position` of the method `method`
/// of the trait `tr`; `None` where `docs` has none.
fn dispatched_name(
    docs: &Snapshot,
    tr: &QualifiedName,
    method: &str,
    position: usize,
) -> Option<String> {
    let m = docs
        .trait_of(tr)?
        .methods
        .iter()
        .find(|m| m.name.as_str() == method)?;
    let at = *m.dispatch_positions().get(position)?;
    Some(m.params[at].name().to_string())
}

/// The record of a call that no method serves ([`method_missing_refusal`]),
/// with the conversions that give the argument a method: the sources of
/// `R8::From` where the method is reached through one, and the call that
/// converts a list of columns ([`conversions`]). `None` where `tr` is not
/// declared.
fn method_missing(
    docs: &Snapshot,
    tr: &QualifiedName,
    method: &str,
    args: &[Arg],
    s: &dyn Syntax,
) -> Option<Diagnostic> {
    let t = docs.trait_of(tr)?;
    let impls: Vec<&ImplDef> = docs.trait_impls(tr).map(|(_, i)| i).collect();
    // The method as the host calls it: the generic `R8::map` is `r8map()` in R,
    // and so is a method of a standard trait that R8 exports.
    let own = tr.namespace.as_str() == "R8";
    let called = if own && (t.generic || EXPORTED.contains(&method)) {
        let call = s.function(&format!("R8::{method}"));
        call.trim_end_matches("()").to_string()
    } else {
        method.to_string()
    };
    let mut d = method_missing_refusal(docs, t, &called, &impls, args, s);
    let first = t
        .methods
        .iter()
        .find(|m| m.name.as_str() == method)
        .and_then(|m| Some(m.params[*m.dispatch_positions().first()?].name()))
        .unwrap_or("x");
    match from_route(tr, method) {
        // The methods and the conversions of a raven in one phrase.
        Some(target) if target.to_string() == RAVEN => {
            if let Some(a) = args.first() {
                d.headline = format!(
                    "{} must be {TO_RAVEN_TAKES}, not {}.",
                    s.name(first),
                    arg_words(a)
                );
                d.expected = Some(TO_RAVEN_TAKES.to_string());
                if let Some(r) = &mut d.received {
                    r.text = Some(arg_words(a));
                }
                with_from_sources(&mut d, docs, &target);
            }
        }
        Some(target) => with_from_sources(&mut d, docs, &target),
        None => {}
    }
    d.suggestions
        .extend(conversions(&tr.to_string(), args, first));
    Some(d)
}

/// Adds to Expected of the record `d`, of `method_missing` for a method of the
/// type `target` that a value reaches through an impl of [`FROM`] to `target`,
/// the source of each such impl in `docs`, in their order, as `to_raven()`
/// reaches the method of `R8::Raven`, whose Expected names a list itself. `d` is
/// unchanged where `target` has none.
fn with_from_sources(d: &mut Diagnostic, docs: &Snapshot, target: &QualifiedName) {
    let from = QualifiedName::parse(FROM).expect("a qualified name");
    let sources: Vec<String> = docs
        .trait_impls(&from)
        .filter(|(_, i)| matches!(&i.target, TypeRef::Named { name } if name == target))
        .filter_map(|(_, i)| i.type_args.first().map(ToString::to_string))
        // The phrase of what a raven takes names a list.
        .filter(|x| target.to_string() != RAVEN || x != "list")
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

/// What gives a value of the type `target` of a package, for a value that no
/// conversion takes: the sources of its impls of [`FROM`], or its constructor
/// or one of its variants. `None` for a raven, whose headline names what
/// converts, and for a type of the session, whose suggestion declares the
/// conversion.
fn way_to(docs: &Snapshot, target: &QualifiedName) -> Option<Suggestion> {
    if target.to_string() == RAVEN || target.namespace.as_str() == "global" {
        return None;
    }
    let from = QualifiedName::parse(FROM).expect("a qualified name");
    let mut sources: Vec<String> = Vec::new();
    for (_, i) in docs.trait_impls(&from) {
        if matches!(&i.target, TypeRef::Named { name } if name == target)
            && let Some(source) = i.type_args.first().map(position_words)
            && !sources.contains(&source)
        {
            sources.push(source);
        }
    }
    if !sources.is_empty() {
        return Some(Suggestion::words(format!(
            "a `{target}` converts from {}",
            or_list(&with_one_vector(sources))
        )));
    }
    Some(Suggestion::words(match docs.find(target) {
        Some(TypeDef::Enum(e)) => {
            let variant = e.variants.first()?;
            format!(
                "make a `{target}` with one of its variants, such as `{}@{}`",
                target.name, variant.name
            )
        }
        _ => format!(
            "make a `{target}` with its constructor, `{}(...)`",
            target.name
        ),
    }))
}

/// `phrases -> phrases`: the phrases of vectors in one, at the place of the
/// first: `a logical vector` and `a double vector` give `a logical or double
/// vector`.
fn with_one_vector(phrases: Vec<String>) -> Vec<String> {
    let element = |p: &str| {
        let (_, rest) = p.strip_suffix(" vector")?.split_once(' ')?;
        Some(rest.to_string())
    };
    let elements: Vec<String> = phrases.iter().filter_map(|p| element(p)).collect();
    let (Some(first), true) = (elements.first(), elements.len() > 1) else {
        return phrases;
    };
    let vector = format!(
        "{} {} vector",
        super::conversions::indefinite_article(first),
        or_list(&elements)
    );
    let mut vector = Some(vector);
    phrases
        .into_iter()
        .filter_map(|p| match element(&p) {
            Some(_) => vector.take(),
            None => Some(p),
        })
        .collect()
}

/// The conversions that give an argument without a method of the trait
/// `trait_name` a value that has one, as suggestions: for [`TABULAR`], a
/// named list of columns converts to a raven
/// ([`super::facts::list_to_raven()`]); the argument is named `argument`.
fn conversions(trait_name: &str, args: &[Arg], argument: &str) -> Vec<Suggestion> {
    let list = matches!(
        args.first(),
        Some(Arg::Base { storage, dims: 0, .. }) if storage == "list"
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

/// A position of an impl as a sentence names an object that it takes. A
/// position of a raven takes every R8 table.
fn position_words(t: &TypeRef) -> String {
    match t {
        TypeRef::Named { name } if name.to_string() == RAVEN => "an R8 table".to_string(),
        TypeRef::Named { name } => type_words(&name.to_string()),
        TypeRef::HostClass { class, .. } => class_words(class),
        TypeRef::Any => "any value".to_string(),
        base => class_words(&base.to_string()),
    }
}

/// An argument as a sentence names it.
fn arg_words(a: &Arg) -> String {
    match a {
        Arg::Type(_) | Arg::OtherDeclaration(_) => value_words(&arg_text(a)),
        Arg::Classes { .. } | Arg::Base { .. } => match arg_text(a).as_str() {
            // A typed function is a function as well.
            "function" => "a function without declared types".to_string(),
            kind => class_words(kind),
        },
        Arg::Other | Arg::Altered => arg_text(a),
    }
}

/// The record of a call of the method `method` of the trait `t`, as the host
/// calls it, whose dispatched arguments are `args`, that none of `impls`
/// serves. Where methods differ from the call in one argument alone, and it is
/// the same one for each such method, the headline states what that argument
/// must be. Where every method differs from the call in several arguments, the
/// headline states, for each argument that no method takes whatever the others
/// are, what it must be. Otherwise Expected lists the methods, nearest first
/// (the most positions that apply), and a suggestion names, for each argument
/// that alone keeps a method from the call, what the methods take there. Each
/// record gives a call of the constructor of each of R's classes of R8 that
/// such a suggestion names, in this order: `R8::new_function` for
/// `r8_function`, `R8::calc` for `r8_calc`, and `R8::each` for `r8_each`.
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
    let kinds: Vec<String> = args.iter().map(arg_words).collect();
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
                .map(|t| position_words(t))
                .collect()
        })
        .collect();
    let mut order: Vec<usize> = (0..impls.len()).collect();
    order.sort_by_key(|&k| std::cmp::Reverse(fits[k].iter().filter(|&&f| f).count()));
    let text = |k: usize| format!("({})", tuples[k].join(", "));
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
    // What the methods `serve` keeps take at the position `d`: their words,
    // each once, in one phrase, and their types, for the suggestions.
    let takes = |d: usize, serve: &dyn Fn(usize) -> bool| {
        let mut classes: Vec<String> = Vec::new();
        let mut types: Vec<&TypeRef> = Vec::new();
        for k in (0..impls.len()).filter(|&k| serve(k)) {
            if let Some(c) = tuples[k].get(d)
                && !classes.contains(c)
            {
                classes.push(c.clone());
                types.extend(positions(impls[k], arity).get(d).copied());
            }
        }
        let more = classes.len().saturating_sub(CLASSES);
        classes.truncate(CLASSES);
        types.truncate(CLASSES);
        let mut classes = with_one_vector(classes);
        if more > 0 {
            classes.push(others(more));
        }
        (!classes.is_empty()).then(|| (d, or_list(&classes), types))
    };
    // The arguments that alone keep a method from the call, each with what the
    // methods take there.
    let mut wrong: Vec<(usize, String, Vec<&TypeRef>)> = (0..arity)
        .filter_map(|d| {
            takes(d, &|k| {
                (fits[k].iter().enumerate()).all(|(i, &f)| if i == d { !f } else { f })
            })
        })
        .collect();
    // Where every method differs from the call in several arguments, the
    // arguments that no method takes, whatever the others are.
    let mut each = wrong.len() == 1;
    if wrong.is_empty() {
        wrong = (0..arity)
            .filter(|&d| fits.iter().all(|f| f.get(d) == Some(&false)))
            .filter_map(|d| takes(d, &|_| true))
            .collect();
        each = !wrong.is_empty();
    }
    let mut suggestions = Vec::new();
    let raven = |t: &&TypeRef| matches!(t, TypeRef::Named { name } if name.to_string() == RAVEN);
    for (d, takes, types) in &wrong {
        if !each {
            let others: Vec<String> = (0..arity)
                .filter(|i| i != d)
                .map(|i| s.name(&name(i)))
                .collect();
            suggestions.push(Suggestion::words(format!(
                "for this {}, {} must be {takes}",
                others.join(" and "),
                s.name(&name(*d)),
            )));
            continue;
        }
        // A data frame given where a table of R8 is taken.
        let frame = matches!(args.get(*d), Some(Arg::Classes { classes, .. })
            if classes.iter().any(|c| c.name == "data.frame"));
        if frame && types.iter().any(raven) {
            suggestions.push(Suggestion::call(
                super::facts::list_to_raven(super::call::reference(&name(*d))),
                "makes a raven, an R8 table, of a data frame",
            ));
        }
    }
    let named: Vec<&TypeRef> = wrong.iter().flat_map(|(.., t)| t.iter().copied()).collect();
    suggestions.extend(
        CONSTRUCTED
            .iter()
            .filter(|(class, ..)| named.iter().any(|t| is_r_class(t, class)))
            .map(|&(_, function, gloss)| Suggestion::call(super::call::call(function, &[]), gloss)),
    );
    // One requirement for each argument: the headline states them, and the
    // lines name the argument where there are several.
    let given = |d: usize| kinds.get(d).map_or("", String::as_str);
    let (headline, expected, call) = match wrong.as_slice() {
        [(d, takes, _)] if each => (
            format!("{} must be {takes}, not {}.", s.name(&name(*d)), given(*d)),
            takes.clone(),
            given(*d).to_string(),
        ),
        several if each => {
            let lines = |of: &dyn Fn(usize, &str) -> String| {
                let parts: Vec<String> = several.iter().map(|(d, t, _)| of(*d, t)).collect();
                parts.join("; ")
            };
            (
                lines(&|d, takes| {
                    format!("{} must be {takes}, not {}", s.name(&name(d)), given(d))
                }) + ".",
                lines(&|d, takes| format!("{}: {takes}", name(d))),
                lines(&|d, _| format!("{}: {}", name(d), given(d))),
            )
        }
        _ => (
            format!("`{method}()` has no method for these arguments."),
            expected,
            call,
        ),
    };
    Diagnostic {
        expected: Some(expected),
        received: Some(Received {
            text: Some(call),
            ..Received::of(Object::Other)
        }),
        suggestions,
        ..Diagnostic::new("method_missing", Kind::Dispatch, Severity::Error, headline)
    }
    .checked()
}

/// `true` when `t` is R's class `class`.
fn is_r_class(t: &TypeRef, class: &str) -> bool {
    matches!(t, TypeRef::HostClass { host, class: c, .. } if host == "r" && c == class)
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
                host: "r".into(),
                storage: "list".into(),
                dims: 0,
            },
            Arg::Base {
                host: "r".into(),
                storage: "function".into(),
                dims: 0,
            },
        ];
        let d = method_missing_refusal(&docs, &t, "m", &impls, &args, &RSyntax);
        assert_eq!(
            d.render(&RSyntax),
            "`f` must be a typed function, not a function without declared types. [method_missing]\n    \
             Expected: a typed function\n    \
             Received: a function without declared types\n  \
             Suggestion: new_function() declares a typed function"
        );
    }

    /// The refusal of `m(x = list, f = function)` by a generic whose impls take
    /// `(target, class)` for each pair of `impls`.
    fn refusal(impls: &[(&str, &str)]) -> String {
        let host = |c: &str| json!({"kind": "host_class", "host": "r", "class": c, "system": "s3"});
        let impls: Vec<_> = impls
            .iter()
            .map(|&(target, class)| {
                json!({"trait": "demo::m", "type_args": [host(class)], "target": host(target),
                    "methods": []})
            })
            .collect();
        let doc = crate::ir::IrDocument::from_json(
            &json!({
                "$ir": 1, "namespace": "demo",
                "traits": [{"name": "m", "description": "", "generic": true, "methods": [{
                    "name": "m", "description": "",
                    "params": [{"name": "x", "dispatch": true}, {"name": "f", "dispatch": true}]
                }]}],
                "impls": impls
            })
            .to_string(),
            &crate::rules::NoLookup,
        )
        .unwrap();
        let docs = DocumentSet::from(vec![doc]);
        let tr = QualifiedName::parse("demo::m").unwrap();
        let t = docs.trait_of(&tr).unwrap().clone();
        let impls: Vec<&ImplDef> = crate::ir::dispatch::impls_by_namespace(&docs, &tr)
            .into_iter()
            .map(|(_, i)| i)
            .collect();
        let args = [
            Arg::Classes {
                host: "r".into(),
                classes: vec!["list".to_string().into()],
            },
            Arg::Classes {
                host: "r".into(),
                classes: vec!["function".to_string().into()],
            },
        ];
        method_missing_refusal(&docs, &t, "m", &impls, &args, &RSyntax).render(&RSyntax)
    }

    /// An argument that no method takes is stated for itself, whatever the
    /// others are; where each argument has a method and no method has both,
    /// Expected lists the methods.
    #[test]
    fn each_argument_that_no_method_takes_has_its_requirement() {
        assert_eq!(
            refusal(&[("data.frame", "r8_calc"), ("data.frame", "r8_function")]),
            "`x` must be a data frame, not a list; `f` must be a calc() or a typed function, \
             not a function without declared types. [method_missing]\n    \
             Expected: x: a data frame; f: a calc() or a typed function\n    \
             Received: x: a list; f: a function without declared types\n  \
             Suggestion: new_function() declares a typed function;\n              \
             calc() writes an expression over a table's columns"
        );
    }

    /// Each of R's classes of R8 that a suggestion names adds its
    /// constructor's call, once, in the order of [`CONSTRUCTED`]; a class
    /// that Expected alone names, and a class of another name, add none.
    #[test]
    fn a_suggested_class_of_r8_adds_its_constructor() {
        let calls = [
            "new_function() declares a typed function",
            "calc() writes an expression over a table's columns",
            "each() selects columns by name, base type, or pattern",
        ];
        for (i, (class, _, _)) in CONSTRUCTED.iter().enumerate() {
            let text = refusal(&[("list", class)]);
            for (j, call) in calls.iter().enumerate() {
                assert_eq!(text.matches(call).count(), usize::from(i == j), "{text}");
            }
        }
        let all = refusal(&[
            ("list", "r8_each"),
            ("list", "r8_calc"),
            ("list", "r8_function"),
        ]);
        let at: Vec<usize> = calls.iter().map(|c| all.find(c).unwrap()).collect();
        assert!(at.windows(2).all(|w| w[0] < w[1]), "{all}");
        let unnamed = refusal(&[("data.frame", "r8_calc"), ("list", "my_r8_calc")]);
        assert!(unnamed.contains("class `my_r8_calc`"), "{unnamed}");
        assert!(calls.iter().all(|c| !unnamed.contains(c)), "{unnamed}");
    }
}
