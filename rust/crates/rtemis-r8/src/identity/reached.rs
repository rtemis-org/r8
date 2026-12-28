//! What a workflow reaches: the types, the functions, the generics, and the
//! traits that its steps name, and those that these name, each with its own
//! digest.
//!
//! A workflow reaches the types of its parameters and of its return type; the
//! callee of each call, a type for a constructor; the function given to a
//! parameter; the types of its constants, of its questions, and of a `calc()`;
//! and each typed function that an expression calls, in a rule, a constant, or
//! a condition. A function and a generic reach the types of their parameters
//! and of their return type; a struct, a table, and an enum those of their
//! fields, their columns, and their variants, the struct of a newtype variant
//! included; and a trait its supertraits and the types of its required fields
//! and of its methods. A type is reached through vectors, matrices, arrays,
//! options, maps, and the columns of a table, and as the struct of
//! `type_subtype()`, and a trait likewise as that of `type_dyn()`. The struct
//! that a struct extends is not reached, nor is the trait of a generic.
//!
//! The hash of a workflow ([`workflow_hash`]) is the SHA-256 of `"R8WH"`, the
//! workflow's digest ([`workflow_digest`]), and the set of what it reaches: a
//! count, then each entry in the order of its kind and then of the UTF-8 bytes
//! of its qualified name. An entry is its kind, 0 a type, 1 a function, 2 a
//! generic, and 3 a trait; its qualified name; and its own digest, 0 where no
//! declaration of it is held, and 1 and the digest otherwise. Who provides a
//! declaration
//! ([`Provider`]) is no part of the hash, so that every host computes the same.

use std::collections::BTreeMap;
use std::collections::btree_map::Entry;

use super::{Digest, Form, Strip, own_digest, trait_hash, workflow_digest};
use crate::ir::build::generic_method;
use crate::ir::{
    Action, Argument, Branch, Callee, Constant, FieldType, FunctionDef, Logic, MethodDef, ParamDef,
    ReturnType, StepValue, TypeDef, VariantKind, WorkflowDef,
};
use crate::name::{Name, QualifiedName};
use crate::rules::TypeLookup;

/// The kind of a declaration that a workflow reaches, in the order of the hash.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum ReachedKind {
    /// A struct, a table, or an enum.
    Type,
    /// A typed function.
    Function,
    /// The generic of a trait's method, by the name of [`Callee::Generic`].
    Generic,
    /// A trait, which a type names by `type_dyn()`. Its digest is
    /// [`super::trait_hash`].
    Trait,
}

/// Who provides a declaration that a workflow reaches.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Provider {
    /// The host that loads it: `r` for a package or a session of R, `python`
    /// for one of Python, `rust` for a crate of the program that runs, and `r8`
    /// for R8's own namespace, which every host holds. A body in Rust that an R
    /// package carries is reached through R. A reader keeps a host that it does
    /// not know.
    pub host: Name,
    /// The package, `None` for a session's own declaration.
    pub package: Option<Box<str>>,
}

/// A declaration that a workflow reaches.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Reached {
    /// Its kind.
    pub kind: ReachedKind,
    /// Its qualified name.
    pub name: QualifiedName,
    /// Its own digest, which reads no other declaration; `None` where none is
    /// held.
    pub digest: Option<Digest>,
    /// Who provides it.
    pub provider: Provider,
}

/// The own digest of a function: the SHA-256 of `"R8FD"` and the function. It
/// reads the function alone, where [`super::function_hash`] reads the types
/// that the function names too, so that a change of a type changes the digest
/// of the type and of no function.
pub fn function_digest(def: &FunctionDef) -> Digest {
    let mut w = Form::new(b"R8FD", Strip::Declaration);
    w.function(def);
    w.digest()
}

/// The own digest of the generic `name`: the SHA-256 of `"R8GD"`, the qualified
/// name, and its method. Another method of the same trait is no part of it.
pub fn generic_digest(name: &QualifiedName, method: &MethodDef) -> Digest {
    let mut w = Form::new(b"R8GD", Strip::Declaration);
    w.qn(name);
    w.method(method);
    w.digest()
}

/// The hash of the workflow `def` with what it reaches,
/// [`WorkflowDef::reached`].
pub fn workflow_hash(def: &WorkflowDef) -> Digest {
    Digest::of(&workflow_hash_preimage(def))
}

/// The preimage of [`workflow_hash`].
pub fn workflow_hash_preimage(def: &WorkflowDef) -> Vec<u8> {
    let mut w = Form::new(b"R8WH", Strip::Declaration);
    w.put_digest(&workflow_digest(def));
    w.seq(&def.reached, |w, r| {
        w.u8(r.kind as u8);
        w.qn(&r.name);
        w.option(r.digest.as_ref(), Form::put_digest);
    });
    w.into_bytes()
}

/// `(workflow, lookup, provider) -> reached`: what `def` reaches among the
/// declarations of `lookup`, in the order of the hash: the types of its
/// parameters and its result, what its steps call, the types of its constants
/// and its questions, the functions that its expressions call, and, from each
/// of these, the types of the parameters, the result, and the fields.
/// `provider` states who provides a namespace.
pub(crate) fn reached(
    def: &WorkflowDef,
    lookup: &dyn TypeLookup,
    provider: &dyn Fn(&Name) -> Provider,
) -> Vec<Reached> {
    let mut w = Walk {
        lookup,
        found: BTreeMap::new(),
        left: Vec::new(),
    };
    w.signature(&def.params, None);
    def.return_type.iter().for_each(|t| w.ty(t));
    def.rules.iter().for_each(|r| w.rule(r));
    for step in &def.steps {
        match &step.value {
            StepValue::Always(a) => w.action(a),
            StepValue::If {
                condition,
                then,
                otherwise,
            } => {
                w.logic(condition);
                for side in std::iter::once(then).chain(otherwise) {
                    if let Branch::Action(a) = side {
                        w.action(a);
                    }
                }
            }
        }
    }
    w.finish();
    (w.found.into_values())
        .map(|(kind, name, digest)| Reached {
            kind,
            provider: provider(&name.namespace),
            name,
            digest,
        })
        .collect()
}

struct Walk<'a> {
    lookup: &'a dyn TypeLookup,
    /// What the walk has met, by its kind and the text of its name.
    found: BTreeMap<(ReachedKind, String), (ReachedKind, QualifiedName, Option<Digest>)>,
    /// What it has met and not visited.
    left: Vec<(ReachedKind, QualifiedName)>,
}

/// `(names, lookup) -> names`: `from` and what these reach among the
/// declarations of `lookup`, in the order of the hash.
pub(crate) fn reached_from(
    from: impl IntoIterator<Item = (ReachedKind, QualifiedName)>,
    lookup: &dyn TypeLookup,
) -> Vec<(ReachedKind, QualifiedName)> {
    let mut w = Walk {
        lookup,
        found: BTreeMap::new(),
        left: Vec::new(),
    };
    from.into_iter().for_each(|(kind, q)| w.name(kind, &q));
    w.finish();
    w.found.into_values().map(|(k, q, _)| (k, q)).collect()
}

impl Walk<'_> {
    /// Visits what is left. Each name enters once, so the walk ends at a type
    /// that holds itself.
    fn finish(&mut self) {
        while let Some((kind, name)) = self.left.pop() {
            self.visit(kind, name);
        }
    }

    fn name(&mut self, kind: ReachedKind, name: &QualifiedName) {
        if let Entry::Vacant(e) = self.found.entry((kind, name.to_string())) {
            e.insert((kind, name.clone(), None));
            self.left.push((kind, name.clone()));
        }
    }

    /// The digest of the declaration `name`, and the names that it holds.
    fn visit(&mut self, kind: ReachedKind, name: QualifiedName) {
        let lookup = self.lookup;
        let digest = match kind {
            ReachedKind::Type => lookup.find(&name).map(|d| {
                self.type_def(d);
                own_digest(d, Strip::Declaration)
            }),
            ReachedKind::Function => lookup.function_of(&name).map(|f| {
                self.signature(&f.params, f.return_type.as_ref());
                function_digest(f)
            }),
            ReachedKind::Generic => generic_method(&name, lookup).map(|m| {
                self.signature(&m.params, m.return_type.as_ref());
                generic_digest(&name, m)
            }),
            ReachedKind::Trait => lookup.trait_of(&name).map(|t| {
                for s in &t.supertraits {
                    self.name(ReachedKind::Trait, s);
                }
                t.required_fields.iter().for_each(|f| self.ty(&f.ty));
                for m in &t.methods {
                    self.signature(&m.params, m.return_type.as_ref());
                }
                trait_hash(t)
            }),
        };
        if let Some(entry) = self.found.get_mut(&(kind, name.to_string())) {
            entry.2 = digest;
        }
    }

    fn ty(&mut self, t: &FieldType) {
        let mut named = Vec::new();
        t.collect_named_types(true, &mut named);
        named
            .into_iter()
            .for_each(|q| self.name(ReachedKind::Type, q));
        let mut traits = Vec::new();
        t.collect_traits(&mut traits);
        traits
            .into_iter()
            .for_each(|q| self.name(ReachedKind::Trait, q));
    }

    fn type_def(&mut self, def: &TypeDef) {
        match def {
            TypeDef::Struct(s) => s.fields.iter().for_each(|f| self.ty(&f.ty)),
            TypeDef::Table(t) => t.columns.iter().for_each(|c| self.ty(&c.field.ty)),
            TypeDef::Enum(e) => {
                for v in &e.variants {
                    match &v.kind {
                        VariantKind::Unit => {}
                        VariantKind::Struct { fields, .. } => {
                            fields.iter().for_each(|f| self.ty(&f.ty));
                        }
                        VariantKind::Newtype { of } => self.name(ReachedKind::Type, of),
                    }
                }
            }
        }
    }

    fn signature(&mut self, params: &[ParamDef], result: Option<&ReturnType>) {
        params
            .iter()
            .filter_map(ParamDef::ty)
            .for_each(|t| self.ty(t));
        if let Some(ReturnType::Type(t)) = result {
            self.ty(t);
        }
    }

    fn action(&mut self, a: &Action) {
        match a {
            Action::Question(q) => self.ty(&q.ty),
            Action::Program(p) => p.outputs().iter().for_each(|(_, o)| self.ty(&o.ty)),
            Action::Call(c) => {
                let kind = match &c.callee {
                    Callee::Function(_) => ReachedKind::Function,
                    Callee::Generic(_) => ReachedKind::Generic,
                    Callee::Struct(_) | Callee::Variant(..) => ReachedKind::Type,
                };
                self.name(kind, c.callee.qualified_name());
                self.arguments(&c.args);
            }
        }
    }

    fn arguments(&mut self, args: &[(Box<str>, Argument)]) {
        for (_, a) in args {
            match a {
                Argument::Source(_) => {}
                Argument::Constant(c) => self.constant(c),
                Argument::Function(q) => self.name(ReachedKind::Function, q),
                Argument::Named(args) => self.arguments(args),
            }
        }
    }

    fn constant(&mut self, c: &Constant) {
        match c {
            Constant::Value { ty, .. } | Constant::Type(ty) => self.ty(ty),
            Constant::Rule(r) => self.rule(r),
            Constant::Calc(c) => {
                self.logic(&c.expr);
                c.ty.iter().for_each(|t| self.ty(t));
            }
            Constant::Each(e) => self.logic(e),
            Constant::List(items) => items.iter().for_each(|(_, c)| self.constant(c)),
        }
    }

    fn rule(&mut self, r: &crate::ir::RuleDef) {
        self.logic(&r.invariant);
        r.when.iter().for_each(|e| self.logic(e));
    }

    /// The typed functions that `e` calls.
    fn logic(&mut self, e: &Logic) {
        for f in crate::rules::calls(e) {
            self.name(ReachedKind::Function, &f);
        }
    }
}

/// `(held, current) -> changed`: the declarations of `held` that `current` holds
/// with another digest, in the order of the hash. Where the two lists differ,
/// one of these is among them, since a list changes by a declaration that names
/// something else.
pub(crate) fn changed<'a>(held: &'a [Reached], current: &[Reached]) -> Vec<&'a Reached> {
    let now = |r: &Reached| (current.iter()).find(|c| (c.kind, &c.name) == (r.kind, &r.name));
    (held.iter())
        .filter(|r| now(r).is_some_and(|c| c.digest != r.digest))
        .collect()
}

#[cfg(test)]
mod tests;
