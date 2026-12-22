//! What a call of a trait's method runs, decided from the declarations of one
//! [`Snapshot`]: the impl or the trait's default implementation that provides
//! the method, the conversion that the call makes first, the provider that
//! follows a running one, and the relation of a type to the ancestor that an
//! upcast names. A host gives the kinds of its arguments ([`Arg`]) and calls
//! the function that it stores for the answer.
//! spec: R8/class-system#multiple-dispatch

use crate::compiled::Snapshot;
use crate::diagnostic::call::{CallExpr, call};
use crate::diagnostic::dispatch::{FROM, TABULAR, TO_RAVEN};
use crate::ir::dispatch::{Arg, RAVEN, Selection, meet, most_specific, positions, ranks};
use crate::ir::{ClassSystem, ImplDef, ImplKey, ImplMethod, MethodDef, TraitDef, TypeDef, TypeRef};
use crate::name::QualifiedName;
use crate::rules::TypeLookup;

/// What provides a method of a trait.
#[derive(Debug, Clone, PartialEq)]
pub enum MethodProvider {
    /// The impl of this key, which defines the method.
    Impl(ImplKey),
    /// The trait's default implementation.
    Default,
}

/// What a call of a trait's method runs.
#[derive(Debug, Clone, PartialEq)]
pub struct ResolvedMethod {
    /// What provides the method.
    pub provider: MethodProvider,
    /// The impl of `R8::From` that first converts the argument to
    /// [`RAVEN`], for a value without an impl of the trait. The host checks
    /// the converted value before the method takes it.
    pub from: Option<ImplKey>,
}

/// How a value becomes one of an ancestor of its type.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Upcast {
    /// The value, whose type is the one named.
    Same,
    /// The value's first fields, as many as the ancestor has.
    Fields(usize),
    /// The table's conversion to [`RAVEN`], an ancestor of every table in
    /// dispatch.
    ToRaven,
}

/// A type declared against an earlier declaration of its parent.
#[derive(Debug, Clone, PartialEq)]
pub struct StaleType {
    /// The type.
    pub type_name: QualifiedName,
    /// Its parent, where the registry holds the type.
    pub parent: Option<QualifiedName>,
}

/// The two impls between which a call does not decide.
#[derive(Debug, Clone, PartialEq)]
pub struct AmbiguousCall {
    /// One impl.
    pub first: ImplKey,
    /// The other impl.
    pub second: ImplKey,
    /// The types of an impl more specific than both; `None` where the call
    /// ranks the two equally in every position.
    pub meet: Option<Vec<TypeRef>>,
    /// Whether the call continues after a running impl.
    pub above: bool,
}

/// Why a call of a trait's method, its continuation, or an upcast is refused,
/// as facts. A position counts the dispatched arguments from 0.
#[derive(Debug, Clone, PartialEq)]
pub enum DispatchRefusal {
    /// The trait is not registered.
    TraitUnregistered,
    /// The trait has no method of the name.
    MethodUnknown,
    /// The argument has the class of an R8 value and is none.
    ObjectAltered {
        /// The argument's position.
        position: usize,
    },
    /// The argument is made under another declaration of its type than the
    /// registered one.
    OtherDeclaration {
        /// The argument's position.
        position: usize,
        /// The argument's type.
        type_name: QualifiedName,
    },
    /// The type of an argument is declared against an earlier declaration of
    /// its parent.
    TypeStale(StaleType),
    /// No impl serves the call, or the one that applies omits a method
    /// that has no default implementation.
    MethodMissing {
        /// Whether an impl applies, which omits the method.
        omitted: bool,
    },
    /// Two impls apply, neither more specific than the other in every
    /// position.
    Ambiguous(Box<AmbiguousCall>),
    /// An impl of `R8::From` has no next impl.
    NextOfFrom,
    /// The running impl does not apply to the arguments, which it changed.
    RunningDoesNotApply {
        /// The running impl.
        running: Box<ImplKey>,
        /// The first position that does not apply.
        position: usize,
    },
    /// The running impl left the registry during its call, as where its
    /// package registered again without it.
    RunningUnregistered(Box<ImplKey>),
    /// The impl that a continuation names is not registered.
    ImplMissing(Box<ImplKey>),
    /// The impl that a continuation names does not apply to the arguments.
    ImplDoesNotApply {
        /// The impl.
        named: Box<ImplKey>,
        /// The first position that does not apply.
        position: usize,
    },
    /// The type of the value of an upcast is declared against an earlier
    /// declaration of its parent.
    UpcastOfStale(StaleType),
    /// The type that an upcast names is no ancestor of the value's.
    NotAncestor {
        /// The ancestors of the value's type, the parent first.
        ancestors: Vec<QualifiedName>,
    },
}

/// The refusal of a call to which no impl applies.
const NOT_SERVED: DispatchRefusal = DispatchRefusal::MethodMissing { omitted: false };

/// The refusal of a call whose impl omits a method without a default
/// implementation.
const OMITTED: DispatchRefusal = DispatchRefusal::MethodMissing { omitted: true };

impl DispatchRefusal {
    /// The code of the refusal in the catalog.
    pub fn code(&self) -> &'static str {
        match self {
            DispatchRefusal::TraitUnregistered => "trait_unregistered",
            DispatchRefusal::MethodUnknown => "unknown_trait_method",
            DispatchRefusal::ObjectAltered { .. } => "object_altered_dispatch",
            DispatchRefusal::OtherDeclaration { .. } => "declaration_changed_dispatch",
            DispatchRefusal::TypeStale(_) => "type_stale_dispatch",
            DispatchRefusal::UpcastOfStale(_) => "type_stale",
            DispatchRefusal::MethodMissing { .. } => "method_missing",
            DispatchRefusal::Ambiguous(_) => "dispatch_ambiguous",
            DispatchRefusal::NextOfFrom => "next_impl_of_from",
            DispatchRefusal::RunningDoesNotApply { .. } => "next_impl_not_descendant",
            DispatchRefusal::RunningUnregistered(_) => "next_impl_unregistered",
            DispatchRefusal::ImplMissing(_) => "impl_missing",
            DispatchRefusal::ImplDoesNotApply { .. } => "impl_does_not_apply",
            DispatchRefusal::NotAncestor { .. } => "not_ancestor",
        }
    }
}

/// The impls of one trait with their ranks for the arguments of one call.
struct Ranked<'s> {
    impls: Vec<&'s ImplDef>,
    /// The types of each impl that rank for the arguments.
    tuples: Vec<Vec<&'s TypeRef>>,
    ranks: Vec<Option<Vec<usize>>>,
}

impl<'s> Ranked<'s> {
    /// The impls `impls`, whose types `tuples` rank for `args`.
    fn new(
        docs: &Snapshot,
        impls: Vec<&'s ImplDef>,
        tuples: Vec<Vec<&'s TypeRef>>,
        args: &[Arg],
    ) -> Self {
        let ranks = ranks(docs, &tuples, args);
        Ranked {
            impls,
            tuples,
            ranks,
        }
    }

    /// The most specific impl that applies and, with `above`, that follows the
    /// impl at that index, which applies; `None` where there is none.
    fn select(&self, above: Option<usize>) -> Result<Option<&'s ImplDef>, DispatchRefusal> {
        match most_specific(&self.ranks, above) {
            Selection::Impl(k) => Ok(Some(self.impls[k])),
            Selection::Ambiguous(a, b) => {
                let ranks = |k: usize| self.ranks[k].as_deref().unwrap_or(&[]);
                Err(DispatchRefusal::Ambiguous(Box::new(AmbiguousCall {
                    first: self.impls[a].into(),
                    second: self.impls[b].into(),
                    meet: meet(&self.tuples[a], ranks(a), &self.tuples[b], ranks(b)),
                    above: above.is_some(),
                })))
            }
            // `most_specific()` reads ranks, which hold no stale type.
            Selection::None | Selection::Stale(_) => Ok(None),
        }
    }

    /// The first position of the impl at `k`, which does not apply to
    /// `args`, whose type does not; 0 where the call gives another number of
    /// arguments.
    fn position_apart(&self, docs: &Snapshot, k: usize, args: &[Arg]) -> usize {
        self.tuples[k]
            .iter()
            .zip(args)
            .position(|(t, a)| ranks(docs, &[vec![*t]], std::slice::from_ref(a))[0].is_none())
            .unwrap_or(0)
    }

    /// The index of the impl `key`, where it is registered.
    fn index_of(&self, key: &ImplKey) -> Option<usize> {
        self.impls.iter().position(|i| key.names(i))
    }
}

/// The call of `host_class()` that names the class `t`; `None` for another
/// type.
fn host_class(t: &TypeRef) -> Option<CallExpr> {
    let TypeRef::HostClass {
        package,
        class,
        system,
        ..
    } = t
    else {
        return None;
    };
    let text = |s: &str| CallExpr::Text(s.to_string());
    let mut arguments = vec![("", text(class))];
    if !package.is_empty() {
        arguments.push(("package", text(package)));
    }
    if matches!(system, ClassSystem::S4 | ClassSystem::S7) {
        arguments.push(("system", text(system.name())));
    }
    Some(call("R8::host_class", &arguments))
}

/// What provides `method` for the values that `imp` serves: `imp` where it
/// defines the method, and otherwise the default implementation; `None` where
/// the method has none.
fn provider_of(imp: &ImplDef, method: &MethodDef) -> Option<MethodProvider> {
    if imp.methods.iter().any(|m| m.name() == &method.name) {
        Some(MethodProvider::Impl(imp.into()))
    } else {
        default_of(method)
    }
}

/// The type whose method `method` of the trait `tr` serves a value without an
/// impl of the trait, which an impl of `R8::From` converts to the type first:
/// [`RAVEN`] for [`TO_RAVEN`] of [`TABULAR`], and none for another method.
pub(crate) fn from_route(tr: &QualifiedName, method: &str) -> Option<QualifiedName> {
    (method == TO_RAVEN && tr.to_string() == TABULAR)
        .then(|| QualifiedName::parse(RAVEN).expect("a qualified name"))
}

/// The default implementation of `method`, where it has one.
fn default_of(method: &MethodDef) -> Option<MethodProvider> {
    method.has_default_impl.then_some(MethodProvider::Default)
}

impl Snapshot {
    /// The trait `tr` and its method `method`, both declared.
    fn method_of(
        &self,
        tr: &QualifiedName,
        method: &str,
    ) -> Result<(&TraitDef, &MethodDef), DispatchRefusal> {
        let t = self
            .trait_of(tr)
            .ok_or(DispatchRefusal::TraitUnregistered)?;
        let m = t
            .methods
            .iter()
            .find(|m| m.name.as_str() == method)
            .ok_or(DispatchRefusal::MethodUnknown)?;
        Ok((t, m))
    }

    /// The refusal of the first of `args` that no call takes.
    fn check_args(&self, args: &[Arg]) -> Result<(), DispatchRefusal> {
        for (position, a) in args.iter().enumerate() {
            match a {
                Arg::Altered => return Err(DispatchRefusal::ObjectAltered { position }),
                Arg::OtherDeclaration(t) => {
                    return Err(DispatchRefusal::OtherDeclaration {
                        position,
                        type_name: t.clone(),
                    });
                }
                Arg::Type(t) => {
                    if let Some(s) = self.stale(t) {
                        return Err(DispatchRefusal::TypeStale(s));
                    }
                }
                Arg::Classes { .. } | Arg::Base { .. } | Arg::Other => {}
            }
        }
        Ok(())
    }

    /// The type `t` with its parent, where it is stale.
    fn stale(&self, t: &QualifiedName) -> Option<StaleType> {
        self.is_stale(t).then(|| StaleType {
            type_name: t.clone(),
            parent: match self.find(t) {
                Some(TypeDef::Struct(s)) => s.extends.clone(),
                _ => None,
            },
        })
    }

    /// The impls of the trait `t`, named `tr`, ranked for `args`.
    fn ranked(
        &self,
        tr: &QualifiedName,
        t: &TraitDef,
        args: &[Arg],
    ) -> Result<Ranked<'_>, DispatchRefusal> {
        self.check_args(args)?;
        let impls: Vec<&ImplDef> = self.trait_impls(tr).map(|(_, i)| i).collect();
        let arity = t.dispatch_arity();
        let tuples = impls.iter().map(|i| positions(i, arity)).collect();
        Ok(Ranked::new(self, impls, tuples, args))
    }

    /// `(trait, method, args) -> ResolvedMethod`: what a call of `method`
    /// with the dispatched arguments `args` runs.
    ///
    /// The most specific impl that applies serves the call: it provides the
    /// method, or the trait's default implementation does where the impl omits
    /// it. The default alone serves no call, as a provided method of a Rust
    /// trait serves the types that implement the trait. Where no impl applies
    /// to the argument of [`TABULAR`]'s [`TO_RAVEN`], the call converts it to
    /// [`RAVEN`] by an impl of `R8::From` and takes the method of that type.
    /// spec: R8/class-system#multiple-dispatch
    pub fn resolve(
        &self,
        tr: &QualifiedName,
        method: &str,
        args: &[Arg],
    ) -> Result<ResolvedMethod, DispatchRefusal> {
        let (t, m) = self.method_of(tr, method)?;
        if let Some(imp) = self.ranked(tr, t, args)?.select(None)? {
            return Ok(ResolvedMethod {
                provider: provider_of(imp, m).ok_or(OMITTED)?,
                from: None,
            });
        }
        let ([arg], Some(raven)) = (args, from_route(tr, method)) else {
            return Err(NOT_SERVED);
        };
        let from = self.convert_source(&raven, arg)?.ok_or(NOT_SERVED)?;
        let imp = self
            .ranked(tr, t, &[Arg::Type(raven)])?
            .select(None)?
            .ok_or(NOT_SERVED)?;
        Ok(ResolvedMethod {
            provider: provider_of(imp, m).ok_or(OMITTED)?,
            from: Some(from),
        })
    }

    /// `(trait, method, running, args) -> the next provider`: what follows the
    /// provider `running` of `method` for `args`, the current values of its
    /// dispatched arguments: the most specific impl that applies and is less
    /// specific than the running one, or after the last the trait's default
    /// implementation. `None` where nothing follows, as after the default.
    /// spec: R8/class-system#multiple-dispatch
    pub fn next_impl(
        &self,
        tr: &QualifiedName,
        method: &str,
        running: &MethodProvider,
        args: &[Arg],
    ) -> Result<Option<MethodProvider>, DispatchRefusal> {
        let (t, m) = self.method_of(tr, method)?;
        if tr.to_string() == FROM {
            return Err(DispatchRefusal::NextOfFrom);
        }
        let MethodProvider::Impl(key) = running else {
            return Ok(None);
        };
        let ranked = self.ranked(tr, t, args)?;
        let k = ranked
            .index_of(key)
            .ok_or_else(|| DispatchRefusal::RunningUnregistered(Box::new(key.clone())))?;
        if ranked.ranks[k].is_none() {
            return Err(DispatchRefusal::RunningDoesNotApply {
                running: Box::new(key.clone()),
                position: ranked.position_apart(self, k, args),
            });
        }
        Ok(match ranked.select(Some(k))? {
            Some(imp) => provider_of(imp, m),
            None => default_of(m),
        })
    }

    /// `(key, method, args) -> its provider`: the method of the impl that a
    /// running one names to continue to, or the trait's default implementation
    /// where the impl omits it. The impl is registered and
    /// applies to `args`.
    /// spec: R8/class-system#multiple-dispatch
    pub fn named_impl(
        &self,
        key: &ImplKey,
        method: &str,
        args: &[Arg],
    ) -> Result<MethodProvider, DispatchRefusal> {
        let (t, m) = self.method_of(&key.r#trait, method)?;
        if key.r#trait.to_string() == FROM {
            return Err(DispatchRefusal::NextOfFrom);
        }
        let ranked = self.ranked(&key.r#trait, t, args)?;
        let k = ranked
            .index_of(key)
            .ok_or_else(|| DispatchRefusal::ImplMissing(Box::new(key.clone())))?;
        if ranked.ranks[k].is_none() {
            return Err(DispatchRefusal::ImplDoesNotApply {
                named: Box::new(key.clone()),
                position: ranked.position_apart(self, k, args),
            });
        }
        provider_of(ranked.impls[k], m).ok_or(OMITTED)
    }

    /// `(key, method) -> the method`: the method that the impl `key` defines;
    /// `None` where no such impl is registered or it omits the method, whose
    /// default implementation this lookup leaves out.
    pub fn declared_method(&self, key: &ImplKey, method: &str) -> Option<&ImplMethod> {
        self.trait_impls(&key.r#trait)
            .find(|(_, i)| key.names(i))
            .and_then(|(_, i)| i.methods.iter().find(|m| m.name().as_str() == method))
    }

    /// `(key, method) -> calls of host_class()`: the classes, of the positions
    /// of the impls of the key's trait, that differ from the key's in their
    /// package or class system alone, for the refusal of a key that no impl
    /// has; with `method`, those of the impls that define it.
    /// spec: R8/class-system#host-classes
    pub fn classes_named(&self, key: &ImplKey, method: Option<&str>) -> Vec<CallExpr> {
        let class_of = |t: &TypeRef| match t {
            TypeRef::HostClass { class, .. } => Some(class.clone()),
            _ => None,
        };
        let mut out = Vec::new();
        for (_, i) in self.trait_impls(&key.r#trait) {
            if method.is_some_and(|m| !i.methods.iter().any(|d| d.name().as_str() == m)) {
                continue;
            }
            let found = ImplKey::from(i);
            let pairs: Vec<_> = found.types().zip(key.types()).collect();
            if found.type_args.len() != key.type_args.len()
                || !pairs
                    .iter()
                    .all(|(a, b)| a == b || class_of(a).is_some_and(|c| Some(c) == class_of(b)))
            {
                continue;
            }
            for (a, _) in pairs.iter().filter(|(a, b)| a != b) {
                if let Some(c) = host_class(a).filter(|c| !out.contains(c)) {
                    out.push(c);
                }
            }
        }
        out
    }

    /// `(target, arg) -> the impl of R8::From`: the impl that converts a value
    /// to the type `target`, of the source nearest to the value's own type or
    /// class; `None` where none does.
    /// spec: R8/class-system#resolution-and-standard-traits-in-r
    pub fn convert_source(
        &self,
        target: &QualifiedName,
        arg: &Arg,
    ) -> Result<Option<ImplKey>, DispatchRefusal> {
        let args = std::slice::from_ref(arg);
        self.check_args(args)?;
        let from = QualifiedName::parse(FROM).expect("a qualified name");
        let (impls, sources) = self
            .trait_impls(&from)
            .filter(|(_, i)| matches!(&i.target, TypeRef::Named { name } if name == target))
            .filter_map(|(_, i)| Some((i, vec![i.type_args.first()?])))
            .unzip();
        let ranked = Ranked::new(self, impls, sources, args);
        Ok(ranked.select(None)?.map(ImplKey::from))
    }

    /// `(type, to) -> Upcast`: how a value of the type `ty` becomes one of the
    /// struct `to`, its ancestor. A table's one ancestor is [`RAVEN`], to
    /// which it converts.
    /// spec: R8/class-system#inheritance
    pub fn check_upcast(
        &self,
        ty: &QualifiedName,
        to: &QualifiedName,
    ) -> Result<Upcast, DispatchRefusal> {
        if ty == to {
            return Ok(Upcast::Same);
        }
        if matches!(self.find(ty), Some(TypeDef::Table(_))) && to.to_string() == RAVEN {
            return Ok(Upcast::ToRaven);
        }
        if let Some(s) = self.stale(ty) {
            return Err(DispatchRefusal::UpcastOfStale(s));
        }
        let ancestors = self.ancestors(ty);
        match self.find(to) {
            Some(TypeDef::Struct(s)) if ancestors.contains(to) => {
                Ok(Upcast::Fields(s.fields.len()))
            }
            _ => Err(DispatchRefusal::NotAncestor { ancestors }),
        }
    }
}
