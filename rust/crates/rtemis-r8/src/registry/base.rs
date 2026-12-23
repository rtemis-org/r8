//! R8's own declarations: the namespace `R8`, which every registry holds from
//! its start.
//!
//! Rust constructors declare them through the builders of
//! [`crate::ir::build`], as a host's calls declare a user's, so that every
//! host of the core reads one set. A host binds to them the functions that it
//! writes in its own language. A declaration that a builder or the registry
//! refuses is an error of this module, and panics where the first registry is
//! made.
//! spec: R8/class-system#registry

use std::sync::{Arc, LazyLock};

use super::{Outcome, RegistryError, State};
use crate::compiled::Snapshot;
use crate::ir::build::{
    ArgSpec, DefaultSpec, DefaultValue, NamespaceSpec, ParamSpec, ParamValue, TextSpec, TypeSpec,
};
use crate::ir::{
    DeclError, FieldType, ImplDef, Literal, LiteralRef, StructDef, TraitDef, TypeDef, extend,
    find_parent,
};
use crate::name::{Name, QualifiedName};

#[cfg(test)]
mod tests;
mod traits;
mod types;

/// R8's namespace, and the package that owns it.
pub(super) const NAMESPACE: &str = "R8";

/// `() -> declarations`: R8's own namespace, built once, which every registry
/// shares until a declaration changes its own copy.
/// spec: R8/class-system#registry
pub(super) fn base() -> &'static Arc<Snapshot> {
    static BASE: LazyLock<Arc<Snapshot>> = LazyLock::new(|| {
        let mut own = Own::default();
        traits::declare(&mut own);
        types::declare(&mut own);
        traits::mark_tables(&mut own);
        own.state.snapshot
    });
    &BASE
}

/// The namespace `R8` while its declarations are built, each of which reads
/// those before it.
#[derive(Default)]
struct Own {
    state: State,
}

impl Own {
    /// The declarations so far.
    fn lookup(&self) -> Arc<Snapshot> {
        Arc::clone(&self.state.snapshot)
    }

    fn put_trait(&mut self, def: TraitDef) {
        let name = def.name.to_string();
        accepted(self.state.put_trait(&namespace(), def), &name);
    }

    fn put_type(&mut self, def: TypeDef) {
        let name = def.name().to_string();
        accepted(self.state.put_type(&namespace(), def), &name);
    }

    fn put_struct(&mut self, def: StructDef) {
        self.put_type(TypeDef::Struct(def));
    }

    /// Puts the struct `def` as a child of the struct `parent`, whose fields
    /// it inherits.
    fn put_child(&mut self, mut def: StructDef, parent: &str) {
        let docs = self.lookup();
        let name = def.name.to_string();
        let (q, p) = find_parent(parent, &*docs).expect("a struct");
        built(extend(&mut def, &q, p, &[]), &name);
        drop(docs);
        self.put_struct(def);
    }

    fn put_impl(&mut self, def: ImplDef) {
        let name = def.title();
        accepted(self.state.put_impl(&namespace(), def), &name);
    }
}

/// The outcome of R8's own declaration `name`, which has no problem.
fn accepted(outcome: Result<Outcome, RegistryError>, name: &str) {
    let problems = outcome.map(|o| o.problems);
    assert_eq!(problems, Ok(Vec::new()), "R8's own `{name}`");
}

/// What a builder gives for R8's own declaration `name`, which it accepts.
fn built<T>(given: Result<T, Vec<DeclError>>, name: &str) -> T {
    given.unwrap_or_else(|e| panic!("R8's own `{name}`: {e:?}"))
}

/// The name of R8's namespace.
fn namespace() -> Name {
    Name::new(NAMESPACE).expect("a name")
}

/// The qualified name of R8's own `name`.
fn own(name: &str) -> QualifiedName {
    QualifiedName {
        namespace: namespace(),
        name: Name::new(name).expect("a name"),
    }
}

/// R8's namespace, as its package declares into it.
fn namespace_spec() -> NamespaceSpec {
    NamespaceSpec {
        name: Some(NAMESPACE.into()),
        text: NAMESPACE.into(),
        package: Some(NAMESPACE.into()),
        owner: None,
    }
}

/// A parameter of R8's own functions and methods, whose constant default is a
/// literal of the core.
type Param = ParamSpec<LiteralRef<'static>>;

/// A parameter without a type or a default.
fn bare(name: &str) -> Param {
    ParamSpec::Bare(name.into())
}

/// `(name, type, default) -> parameter`: `name = arg(type, default)`.
fn typed(name: &str, ty: FieldType, default: Option<OwnDefault>) -> Param {
    ParamSpec::Named {
        name: name.into(),
        value: ParamValue::Arg(Box::new(ArgSpec {
            others: Vec::new(),
            ty: Some(TypeSpec::Type(ty)),
            default: default.map(OwnDefault::spec),
            description: None,
            columns_of: None,
        })),
    }
}

/// A parameter without a type whose default is the host's null, which the
/// function reads as an argument not given.
fn optional(name: &str) -> Param {
    ParamSpec::Named {
        name: name.into(),
        value: ParamValue::Default(OwnDefault::Null.spec()),
    }
}

/// `verbosity`, which every function that prints takes, 1 by default.
fn verbosity() -> Param {
    let ty = crate::ir::build::integer(Some(0.0), None, None, true).expect("a type");
    typed(
        "verbosity",
        ty,
        Some(OwnDefault::Literal(Literal::Integer(1))),
    )
}

/// The default of a parameter of R8's own.
enum OwnDefault {
    /// The host's null.
    Null,
    /// A constant.
    Literal(Literal),
}

impl OwnDefault {
    /// The default as a call states it. The namespace is built once and stays
    /// for the process, as the literals of its parameters do.
    fn spec(self) -> DefaultSpec<LiteralRef<'static>> {
        let (text, value) = match self {
            OwnDefault::Null => ("NULL", DefaultValue::Null),
            OwnDefault::Literal(l) => {
                let value = LiteralRef::Of(Box::leak(Box::new(l)));
                let kinds = Vec::new();
                ("", DefaultValue::Constant { value, kinds })
            }
        };
        DefaultSpec {
            text: text.into(),
            symbol: None,
            calls_arg: false,
            is_type: false,
            value,
        }
    }
}

/// A description.
fn text(s: &str) -> TextSpec {
    TextSpec::Text(s.into())
}
