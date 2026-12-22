//! The calls of `trait_method()`, `new_trait()`, `generic()`, and
//! `implement()`, as R observes them, to the specifications of the core's
//! builders (`rtemis_r8::ir::build`), and what R binds for each.
//! spec: R8/class-system#traits

use extendr_api::prelude::*;
use extendr_ffi::{SEXP, SEXPTYPE};
use rtemis_r8::ir::TraitDef;
use rtemis_r8::ir::build::{
    BuiltDeclaration, DispatchSpec, ExistingFunction, GenericIdentity, GenericSpec, GivenPosition,
    ImplFormal, ImplFunction, ImplementGeneric, ImplementSpec, Implemented, Instruction, Members,
    MethodParams, MethodSpec, Observed, RFunction, RFunctionKind, ReturnSpec, TraitMethodSpec,
    TraitSpec, TypeSpec, check_method, generic_def, implement, trait_def,
};
use rtemis_r8::name::{MethodName, Name, QualifiedName};

use crate::builders::{
    Raised, generic_identity, namespace_spec, refused_call, rules_spec, text_spec, type_kind,
    type_spec, type_value,
};
use crate::params::{Spec, specs_of};
use crate::reader::{entries, is_true, member, one_string, required_fields};
use crate::rview::{RView, inherits, is_null, sexptype, strings};

/// `character -> names`: the elements, an `NA` as an empty name.
fn names_of(x: SEXP) -> Vec<String> {
    let text = |s: Option<std::borrow::Cow<'_, str>>| s.map(|s| s.into_owned());
    let all = strings(x).into_iter();
    all.map(|s| text(s).unwrap_or_default()).collect()
}

/// `observation -> ImplFunction`: a function that implements a method, as
/// `observed_impl()` gives it: `formals`, absent for an object that is no
/// function; `defaults`, the text of each, `NA` for none; and `calls_arg`.
/// spec: R8/class-system#traits
fn impl_function(x: SEXP) -> ImplFunction {
    let formals = member(x, "formals");
    if is_null(formals) {
        return ImplFunction::Other;
    }
    let calls = member(x, "calls_arg");
    let formal = |(i, (name, default)): (usize, (String, Option<_>))| ImplFormal {
        name,
        default: default.map(|d: std::borrow::Cow<'_, str>| d.into_owned()),
        calls_arg: crate::rview::int_elt(calls, i) == 1,
    };
    let given = names_of(formals).into_iter();
    let given = given.zip(strings(member(x, "defaults"))).enumerate();
    ImplFunction::Function(given.map(formal).collect())
}

/// `(call, parameters, conditions, reader) -> MethodSpec`: the call of
/// `trait_method()` that `method_call()` observes, over its parameters `params`,
/// each type as `type_of` reads it.
/// spec: R8/class-system#traits
fn method_spec<'p>(
    call: SEXP,
    params: &'p [Spec],
    raised: &mut Raised,
    type_of: fn(SEXP) -> TypeSpec,
) -> MethodSpec<'p, RView<'static>> {
    let of = |key: &str| member(call, key);
    let (dispatch, returns, default_impl) = (of("dispatch"), of("return_type"), of("impl"));
    let given = strings_given(dispatch);
    MethodSpec {
        params: if inherits(of("params"), "r8_params") {
            MethodParams::Params(params)
        } else {
            let names = names_of(of("names"));
            MethodParams::Other { names }
        },
        description: text_spec(of("description")),
        default_impl: (!is_null(default_impl)).then(|| impl_function(default_impl)),
        stochastic: is_true(of("stochastic")),
        dispatch: match given {
            _ if is_null(dispatch) => DispatchSpec::First,
            Some(names) => DispatchSpec::Names(names),
            None => DispatchSpec::Other,
        },
        return_type: match one_string(returns).as_deref() {
            _ if is_null(returns) => None,
            Some("Self") => Some(ReturnSpec::SelfType),
            _ => Some(ReturnSpec::Type(type_spec(
                returns,
                "/return_type",
                raised,
                type_of,
            ))),
        },
        rules: rules_spec(of("rules"), raised),
    }
}

/// `object -> names`: the strings of a character vector without an `NA`;
/// `None` for another object.
fn strings_given(x: SEXP) -> Option<Vec<String>> {
    if sexptype(x) != SEXPTYPE::STRSXP {
        return None;
    }
    let all = strings(x).into_iter();
    all.map(|s| s.map(|s| s.into_owned())).collect()
}

/// `observation -> ExistingFunction`: the function that a package exports under
/// a method's name, with its `package` and what `observed_generic()` gives. A
/// generic of R8 is no S3 generic.
fn existing_function(x: SEXP) -> Option<ExistingFunction> {
    let package = one_string(member(x, "package"))?;
    let function = match generic_identity(member(x, "generic")) {
        GenericIdentity::R(f) => f,
        _ => RFunction {
            known: None,
            kind: RFunctionKind::Plain,
            formals: None,
        },
    };
    Some(ExistingFunction { package, function })
}

/// What refuses a call of `trait_method()` by itself
/// (`rtemis_r8::ir::build::check_method()`).
///
/// @param call List: The call, as `method_call()` observes it.
/// @return `NULL` for a call that passes; the `r8_refused` list of the first
///   refusal; or the condition that R raised at it.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_check_method(call: Robj) -> Robj {
    let call = unsafe { call.get() };
    let mut raised = Raised::new();
    let params = specs_of(member(call, "params"), type_kind);
    let spec = method_spec(call, &params, &mut raised, type_kind);
    match check_method(&spec, Observed::R) {
        Ok(()) => ().into(),
        Err(refusals) => refused_call("", &refusals, &raised),
    }
}

/// `(namespace, name) -> qualified name`: that of a declaration, where both are
/// names; the core refuses each of the two that is none under its own code.
fn qualified(namespace: &Option<String>, name: Option<&str>) -> String {
    let namespace = namespace.as_deref().and_then(|n| Name::new(n).ok());
    let name = name.and_then(|n| Name::new(n).ok());
    namespace
        .zip(name)
        .map(|(namespace, name)| QualifiedName { namespace, name }.to_string())
        .unwrap_or_default()
}

/// `(built trait, namespace, package) -> what R binds`: registers the trait
/// that a builder gives, with the claim of its namespace for `package`.
fn declared(
    built: BuiltDeclaration<TraitDef>,
    namespace: &Option<String>,
    package: Option<String>,
) -> extendr_api::Result<Robj> {
    let dispatch: Vec<Robj> = (built.decl.methods.iter())
        .map(|m| {
            let names: Vec<&str> = m.param_names().collect();
            let on = m.dispatch_positions().into_iter().map(|i| names[i]);
            Robj::from(on.collect::<Vec<_>>())
        })
        .collect();
    let mapped: Vec<bool> = (built.instructions.iter())
        .map(|i| matches!(i, Instruction::MapGeneric { .. }))
        .collect();
    let qname = qualified(namespace, Some(built.decl.name.as_str()));
    // The builder checked the namespace.
    let Some(Ok(namespace)) = namespace.as_deref().map(Name::new) else {
        unreachable!()
    };
    let package = package.unwrap_or_default();
    let refusal = crate::declare::declare_trait_for(&namespace, &package, built.decl)?;
    if !is_null(unsafe { refusal.get() }) {
        return Ok(refusal);
    }
    Ok(list!(
        qname = qname,
        namespace = namespace.to_string(),
        mapped = mapped,
        dispatch = List::from_values(dispatch)
    )
    .into())
}

/// `call -> what R binds`: declares the trait of a call of `new_trait()`
/// (`rtemis_r8::ir::build::trait_def()`) and registers it with the claim of its
/// namespace.
/// spec: R8/class-system#traits-equality-and-conformance-in-r
///
/// @param call List: The call, as `trait_call()` observes it.
/// @return List: `qname`, the trait's qualified name; `namespace`; and for each
///   method, in order, `mapped`, whether it maps an existing generic, and
///   `dispatch`, the parameters that it dispatches on; or the first refusal, as
///   an `r8_refused` list or the condition that R raised at it.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_new_trait(call: Robj) -> extendr_api::Result<Robj> {
    let call = unsafe { call.get() };
    let of = |key: &str| member(call, key);
    let mut raised = Raised::new();
    let snapshot = crate::declare::snapshot()?;
    let given = of("methods");
    let is_list = sexptype(given) == SEXPTYPE::VECSXP;
    let methods = if is_list { entries(given) } else { Vec::new() };
    let params: Vec<Vec<Spec>> = methods
        .iter()
        .map(|(_, m)| specs_of(member(member(*m, "method"), "params"), type_value))
        .collect();
    let members = methods.iter().zip(&params).map(|((name, m), params)| {
        let method = member(*m, "method");
        let spec = TraitMethodSpec {
            method: (!is_null(method))
                .then(|| method_spec(method, params, &mut raised, type_value)),
            existing: existing_function(member(*m, "existing")),
            masked: one_string(member(*m, "masked")),
        };
        (Some(name.clone()), spec)
    });
    let tag = of("tag");
    let spec = TraitSpec {
        name: one_string(of("name")),
        namespace: namespace_spec(of("namespace")),
        description: text_spec(of("description")),
        methods: if is_list {
            Members::List(members.collect())
        } else {
            Members::NotList
        },
        required_fields: required_fields(of("required_fields"), &*snapshot),
        tag: (!is_null(tag)).then(|| text_spec(tag)),
    };
    let (ns, package) = (spec.namespace.name.clone(), spec.namespace.package.clone());
    let qname = qualified(&ns, spec.name.as_deref());
    match trait_def(spec, Observed::R, &*snapshot) {
        Ok(built) => declared(built, &ns, package),
        Err(refusals) => Ok(refused_call(&qname, &refusals, &raised)),
    }
}

/// `call -> what R binds`: declares the trait of a call of `generic()`
/// (`rtemis_r8::ir::build::generic_def()`) and registers it with the claim of
/// its namespace.
/// spec: R8/class-system#generics-and-methods-in-r
///
/// @param call List: The call, as `generic_call()` observes it.
/// @return List: As `r8_new_trait()` gives it, for the generic's one method.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_new_generic(call: Robj) -> extendr_api::Result<Robj> {
    let call = unsafe { call.get() };
    let of = |key: &str| member(call, key);
    let mut raised = Raised::new();
    let snapshot = crate::declare::snapshot()?;
    let method = of("method");
    let params = specs_of(member(method, "params"), type_value);
    let spec = GenericSpec {
        name: one_string(of("name")),
        namespace: namespace_spec(of("namespace")),
        method: method_spec(method, &params, &mut raised, type_value),
        existing: existing_function(of("existing")),
        masked: one_string(of("masked")),
    };
    let (ns, package) = (spec.namespace.name.clone(), spec.namespace.package.clone());
    let method = spec.name.as_deref().map(MethodName::new);
    let trait_name = method.and_then(|m| m.ok()).map(|m| m.host_identifier());
    let qname = qualified(&ns, trait_name.as_deref());
    match generic_def(spec, Observed::R, &*snapshot) {
        Ok(built) => declared(built, &ns, package),
        Err(refusals) => Ok(refused_call(&qname, &refusals, &raised)),
    }
}

/// What a call of `implement()` declares (`rtemis_r8::ir::build::implement()`).
///
/// @param call List: The call, as `implement_call()` observes it.
/// @return List: `kind`, which is `"conversion"`; `"trait"`, with `trait_name`
///   and `method`; or `"s3"`, with `name`, `package`, `""` for a generic made
///   outside a package, and `type_name`; or the `r8_refused` list of the
///   refusal.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_implement(call: Robj) -> Robj {
    let call = unsafe { call.get() };
    let of = |key: &str| member(call, key);
    let position = |(kind, name): (String, String)| match kind.as_str() {
        "null" => GivenPosition::Null,
        "class" => GivenPosition::Class,
        "type" => QualifiedName::parse(&name).map_or(GivenPosition::Other, GivenPosition::Type),
        _ => GivenPosition::Other,
    };
    let given = names_of(of("kinds")).into_iter().zip(names_of(of("types")));
    let names = names_of(of("names")).into_iter();
    let names = names.map(|n| (!n.is_empty()).then_some(n));
    let spec = ImplementSpec {
        generic: if is_true(of("converter")) {
            ImplementGeneric::Converter
        } else {
            ImplementGeneric::Generic(generic_identity(of("generic")))
        },
        types: names.zip(given.map(position)).collect(),
        returns: is_true(of("returns")),
        method: impl_function(of("impl")),
        namespace: namespace_spec(of("namespace")),
    };
    let snapshot = crate::declare::registry().snapshot();
    match implement(&spec, &*snapshot) {
        Ok(Implemented::Conversion) => list!(kind = "conversion").into(),
        Ok(Implemented::Impl { trait_name, method }) => {
            let trait_name = trait_name.to_string();
            list!(kind = "trait", trait_name = trait_name, method = method).into()
        }
        Ok(Implemented::S3Method {
            name,
            package,
            type_name,
        }) => list!(
            kind = "s3",
            name = name,
            package = package.unwrap_or_default(),
            type_name = type_name.to_string()
        )
        .into(),
        Err(e) => refused_call("", &[e], &Raised::new()),
    }
}

extendr_module! {
    mod traits;
    fn r8_check_method;
    fn r8_new_trait;
    fn r8_new_generic;
    fn r8_implement;
}
