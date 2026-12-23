//! The standard traits, the trait of conversions, and the type `Raven` with
//! its marker.
//! spec: R8/class-system#traits-equality-and-conformance-in-r

use std::collections::BTreeMap;

use super::{Default, Own, Param, bare, built, namespace_spec, optional, text, typed, verbosity};
use crate::ir::build::{
    DispatchSpec, ImplFormal, ImplFunction, ImplObserved, ImplSpec, ImplTypes, Members,
    MethodParams, MethodSpec, Observed, ParamSpec, PositionSpec, TraitMethodSpec, TraitSpec,
    impl_def, logical, trait_def,
};
use crate::ir::{Literal, LiteralRef, TableDef, TraitDef, TypeDef};

/// A method of a standard trait.
struct Method {
    name: &'static str,
    params: Vec<Param>,
    description: &'static str,
    /// Each host implements the method for a type whose impl omits it.
    provided: bool,
}

/// `(name, parameters, description) -> method`: a method that every impl
/// gives.
fn required(name: &'static str, params: Vec<Param>, description: &'static str) -> Method {
    Method {
        name,
        params,
        description,
        provided: false,
    }
}

/// `(name, parameters, description) -> method`: a method with a default
/// implementation, which each host writes.
fn provided(name: &'static str, params: Vec<Param>, description: &'static str) -> Method {
    Method {
        provided: true,
        ..required(name, params, description)
    }
}

/// `x, ...`: the parameters of a method that maps a generic of R with further
/// arguments.
fn open(first: &str) -> Vec<Param> {
    vec![bare(first), ParamSpec::Open]
}

/// Declares the seven standard traits, `From`, `Raven`, and the impl of
/// `Table` for it, through which every table type implements the marker.
pub(super) fn declare(own: &mut Own) {
    let standard = [
        (
            "Display",
            "A value's text for users.",
            vec![
                required("format", open("x"), "The text that print() shows."),
                provided("format_line", open("x"), "The one-line format."),
            ],
        ),
        (
            "Debug",
            "A value's structure for developers.",
            vec![required(
                "str",
                open("object"),
                "The structure, for developers.",
            )],
        ),
        (
            "Shape",
            "A value's dimensions.",
            vec![required("dim", vec![bare("x")], "The dimensions.")],
        ),
        (
            "PartialOrd",
            "An order between values of a type.",
            vec![required(
                "partial_cmp",
                vec![bare("x"), bare("y")],
                "The order of x relative to y, or NA when not ordered.",
            )],
        ),
        (
            "Print",
            "A value's console output, in place of its format().",
            vec![required(
                "print",
                open("x"),
                "Writes the value to the console.",
            )],
        ),
        (
            "Tabular",
            "A value that gives named columns.",
            vec![
                required(
                    "columns",
                    vec![bare("x")],
                    "The columns, a named list of vectors of one length.",
                ),
                provided("to_raven", to_raven(), "A raven of the columns."),
            ],
        ),
        ("Table", "A value of a table type.", Vec::new()),
    ];
    for (name, description, methods) in standard {
        let def = trait_of(own, name, description, methods);
        own.put_trait(def);
    }
    let from = trait_of(
        own,
        "From",
        "Conversion from a source class or type.",
        vec![required(
            "from",
            vec![bare("x")],
            "Converts x to the implementing type.",
        )],
    );
    // `From(source)`: the source is the trait's type parameter.
    own.put_trait(TraitDef {
        extra_type_params: 1,
        ..from
    });
    own.put_type(TypeDef::Table(TableDef {
        name: super::own("Raven").name,
        description: "A table of any columns.".into(),
        version: 1,
        columns: Vec::new(),
        open: true,
        rules: Vec::new(),
        extensions: BTreeMap::new(),
    }));
    table_marker(own);
}

/// The parameters of `Tabular`'s `to_raven`.
fn to_raven() -> Vec<Param> {
    let flag = |name| {
        let no = Default::Literal(Literal::Logical(false));
        typed(name, logical(), Some(no))
    };
    vec![
        bare("x"),
        ParamSpec::Closed,
        optional("rownames_to"),
        flag("drop_rownames"),
        optional("types"),
        optional("rules"),
        flag("reorder_levels"),
        flag("round_to_microsecond"),
        verbosity(),
    ]
}

/// The declaration of the trait `name`, whose methods dispatch on their first
/// parameter.
fn trait_of(own: &Own, name: &str, description: &str, methods: Vec<Method>) -> TraitDef {
    let params: Vec<&[Param]> = methods.iter().map(|m| &m.params[..]).collect();
    let members = methods.iter().zip(params);
    let members = members.map(|(m, params)| (Some(m.name.to_string()), method(m, params)));
    let spec = TraitSpec {
        name: Some(name.into()),
        namespace: namespace_spec(),
        description: text(description),
        methods: Members::List(members.collect()),
        required_fields: Members::List(Vec::new()),
        tag: None,
    };
    built(trait_def(spec, Observed::R, &*own.lookup()), name).decl
}

/// A method as the builder of a trait takes it.
fn method<'p>(m: &Method, params: &'p [Param]) -> TraitMethodSpec<'p, LiteralRef<'static>> {
    // The default implementation of a host takes the method's parameters.
    let formals = params.iter().filter_map(|p| {
        let name = match p {
            ParamSpec::Bare(n) | ParamSpec::Named { name: n, .. } => n.as_str(),
            ParamSpec::Open => "...",
            _ => return None,
        };
        Some(ImplFormal {
            name: name.into(),
            default: None,
            calls_arg: false,
        })
    });
    TraitMethodSpec {
        method: Some(MethodSpec {
            params: MethodParams::Params(params),
            description: text(m.description),
            default_impl: m
                .provided
                .then(|| ImplFunction::Function(formals.collect())),
            stochastic: false,
            dispatch: DispatchSpec::First,
            return_type: None,
            rules: Ok(Vec::new()),
        }),
        existing: None,
        masked: None,
    }
}

/// `impl Table for Raven`, which has no method.
fn table_marker(own: &mut Own) {
    let raven = super::own("Raven");
    let spec = ImplSpec {
        trait_name: super::own("Table"),
        source: None,
        types: ImplTypes::Named {
            target: Some(PositionSpec::Type(raven)),
            targets: None,
        },
        methods: Members::List(Vec::new()),
        tag_value: None,
        mapped: Vec::new(),
        namespace: namespace_spec(),
    };
    let def = impl_def(spec, &*own.lookup(), |_| ImplObserved::default());
    own.put_impl(built(def.map_err(|e| vec![e]), "Table").decl);
}
