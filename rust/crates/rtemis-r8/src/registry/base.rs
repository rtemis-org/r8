//! R8's own declarations: the namespace `R8`, which every registry holds from
//! its start.
//!
//! Rust constructors declare them through the builders of
//! [`crate::ir::build`], as a host's calls declare a user's, so that every
//! host of the core reads one set. A host binds to them the functions that it
//! writes in its own language. A declaration that a builder or the registry
//! refuses is an error of this module, and panics where the first registry is
//! made.

use std::collections::BTreeMap;
use std::sync::{Arc, LazyLock};

use super::{Outcome, RegistryError, State};
use crate::compiled::Snapshot;
use crate::ir::build::{
    ArgSpec, DefaultSpec, DefaultValue, NamespaceSpec, ParamSpec, ParamValue, ResultRule, TextSpec,
    TypeSpec,
};
use crate::ir::{
    DeclError, FieldType, FunctionDef, ImplDef, Literal, LiteralRef, StructDef, TraitDef, TypeDef,
    extend, find_parent,
};
use crate::name::{Name, QualifiedName};

mod functions;
mod traits;
mod types;

pub use functions::changes_result;

/// R8's namespace, and the package that owns it.
pub(super) const NAMESPACE: &str = "R8";

/// `() -> declarations`: R8's own namespace, built once, which every registry
/// shares until a declaration changes its own copy.
pub(super) fn base() -> &'static Arc<Snapshot> {
    &own_declarations().snapshot
}

/// `callee -> rule`: the rule of the result of the function or the generic
/// `q`, stated beside the declaration of each of R8's own. It stands outside
/// the declaration, so that no digest reads it.
pub(crate) fn result_rule(q: &QualifiedName) -> ResultRule {
    let rules = &own_declarations().results;
    let own = (q.namespace.as_str() == NAMESPACE).then(|| rules.get(q.name.as_str()));
    own.flatten().copied().unwrap_or(ResultRule::Declared)
}

/// `function -> whether`: whether each host writes the body of R8's own
/// function `q` in its own language. A host binds every other function of R8
/// to a body in Rust.
pub fn is_host_body(q: &QualifiedName) -> bool {
    q.namespace.as_str() == NAMESPACE
        && own_declarations().host_bodies.contains_key(q.name.as_str())
}

/// `function -> whether`: whether R8's own function `q` reads its result from a file, as
/// `read_table` does. The value is made under the declaration that the file holds, also
/// where the session has another one of its type, so a host does not check it against the
/// function's return type, whose values are of the session's declarations; the message of
/// the read states the difference.
pub fn reads_a_value(q: &QualifiedName) -> bool {
    result_rule(q) == ResultRule::Read
}

/// `(function, parameter) -> whether`: whether the parameter `param` of the function `q` takes
/// a file as a value beside the path that its type states: `file` of `read_table`, which reads
/// the file at the value's path.
pub(crate) fn takes_a_file(q: &str, param: &str) -> bool {
    q == "R8::read_table" && param == "file"
}

/// `(function, parameter) -> whether`: whether the parameter `param` of the function `q` names a
/// file that the function writes: `file` of `write_table`. In a step it takes `output_file()`,
/// and the step gives the file.
pub(crate) fn names_an_output(q: &str, param: &str) -> bool {
    q == "R8::write_table" && param == "file"
}

/// `function -> parameters`: the parameters of R8's own function `q` whose
/// arguments the body in the host's language reads and checks itself, where
/// the host has forms of a value that its type states in one form, such as a
/// path of a class of R, or where the declaration states no type. A host's
/// check of a call refuses a call that leaves a required one out, and leaves
/// its value to the body; the declaration states the types for every other reader. None for a function
/// whose body is in Rust, and for one of another namespace.
pub fn read_by_body(q: &QualifiedName) -> &'static [&'static str] {
    if q.namespace.as_str() != NAMESPACE {
        return &[];
    }
    let bodies = &own_declarations().host_bodies;
    bodies.get(q.name.as_str()).copied().unwrap_or(&[])
}

/// R8's own namespace, with the facts of its functions that stand outside
/// their declarations.
struct Declared {
    snapshot: Arc<Snapshot>,
    results: BTreeMap<String, ResultRule>,
    host_bodies: BTreeMap<String, &'static [&'static str]>,
}

fn own_declarations() -> &'static Declared {
    static BASE: LazyLock<Declared> = LazyLock::new(|| {
        let mut own = Own::default();
        traits::declare(&mut own);
        types::declare(&mut own);
        traits::mark_tables(&mut own);
        functions::declare(&mut own);
        Declared {
            snapshot: own.state.snapshot,
            results: own.results,
            host_bodies: own.host_bodies,
        }
    });
    &BASE
}

/// The namespace `R8` while its declarations are built, each of which reads
/// those before it.
#[derive(Default)]
struct Own {
    state: State,
    /// The rule of the result of each function of tables and each generic
    /// over them, by its name.
    results: BTreeMap<String, ResultRule>,
    /// The functions whose bodies each host writes in its own language, each
    /// with the parameters that the body reads itself ([`read_by_body()`]).
    host_bodies: BTreeMap<String, &'static [&'static str]>,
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

    fn put_type(&mut self, def: impl Into<TypeDef>) {
        let def = def.into();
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

    fn put_function(&mut self, def: FunctionDef) {
        let name = def.name.to_string();
        accepted(self.state.put_function(&namespace(), def), &name);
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

/// A parameter as R8's own declarations state it, whose other members are
/// absent.
struct Arg {
    name: &'static str,
    ty: Option<FieldType>,
    default: Option<OwnDefault>,
    description: Option<&'static str>,
    columns_of: Option<&'static str>,
}

/// `name -> parameter`: a parameter without a type or a default.
fn bare(name: &'static str) -> Arg {
    Arg {
        name,
        ty: None,
        default: None,
        description: None,
        columns_of: None,
    }
}

/// `(name, type) -> parameter`: `name = arg(type)`.
fn typed(name: &'static str, ty: FieldType) -> Arg {
    Arg {
        ty: Some(ty),
        ..bare(name)
    }
}

/// `verbosity`, which every function that prints takes, 1 by default.
fn verbosity() -> Arg {
    let ty = crate::ir::build::integer(Some(0.0), None, None, true).expect("a type");
    typed("verbosity", ty).or(Literal::Integer(1))
}

impl Arg {
    /// The parameter with the default `value`.
    fn or(self, value: Literal) -> Arg {
        Arg {
            default: Some(OwnDefault::Literal(value)),
            ..self
        }
    }

    /// The parameter as one that a call may leave out: of `optional()` of its
    /// type, where it has one, with the host's null as its default.
    fn or_null(self) -> Arg {
        Arg {
            ty: self
                .ty
                .map(|ty| crate::ir::build::option(ty).expect("a type")),
            default: Some(OwnDefault::Null),
            ..self
        }
    }

    fn described(self, description: &'static str) -> Arg {
        Arg {
            description: Some(description),
            ..self
        }
    }

    /// The parameter whose strings name columns of the argument `table`.
    fn columns_of(self, table: &'static str) -> Arg {
        Arg {
            columns_of: Some(table),
            ..self
        }
    }

    /// The parameter as a call declares it: a name alone, or `name = arg()`.
    fn spec(self) -> Param {
        let name = self.name.to_string();
        let named = self.ty.is_some() || self.default.is_some() || self.description.is_some();
        if !named && self.columns_of.is_none() {
            return ParamSpec::Bare(name);
        }
        ParamSpec::Named {
            name,
            value: ParamValue::Arg(Box::new(ArgSpec {
                others: Vec::new(),
                ty: self.ty.map(TypeSpec::Type),
                default: self.default.map(OwnDefault::spec),
                description: self.description.map(text),
                columns_of: self.columns_of.map(text),
            })),
        }
    }
}

/// `(positional, named) -> parameters`: the parameters that an argument matches
/// by its position or its name, and those that it matches by their full name
/// alone.
fn params<const P: usize, const N: usize>(positional: [Arg; P], named: [Arg; N]) -> Vec<Param> {
    let mut out: Vec<Param> = positional.into_iter().map(Arg::spec).collect();
    if N > 0 {
        out.push(ParamSpec::Closed);
        out.extend(named.into_iter().map(Arg::spec));
    }
    out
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
                // The one constant of a parameter without a type is a logical,
                // which the declaration holds as R's text.
                let text = match l {
                    Literal::Logical(true) => "TRUE",
                    Literal::Logical(false) => "FALSE",
                    _ => "",
                };
                let value = LiteralRef::Of(Box::leak(Box::new(l)));
                let kinds = Vec::new();
                (text, DefaultValue::Constant { value, kinds })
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
