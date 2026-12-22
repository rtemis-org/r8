//! The calls of `trait_method()` and `new_trait()`, as R observes them, to the
//! specifications of the core's builder of traits
//! (`rtemis_r8::ir::build::trait_def()`), and what R binds for each method.
//! spec: R8/class-system#traits

use extendr_api::prelude::*;
use extendr_ffi::{SEXP, SEXPTYPE};
use rtemis_r8::ir::build::{
    DispatchSpec, ExistingFunction, GenericIdentity, ImplFormal, ImplFunction, Instruction,
    Members, MethodParams, MethodSpec, Observed, RFunction, RFunctionKind, ReturnSpec,
    TraitMethodSpec, TraitSpec, TypeSpec, check_method, trait_def,
};
use rtemis_r8::name::{Name, QualifiedName};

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

/// `call -> what R binds`: declares the trait of a call of `new_trait()`
/// (`rtemis_r8::ir::build::trait_def()`) and registers it with the claim of its
/// namespace.
/// spec: R8/class-system#traits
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
    let package = spec.namespace.package.clone().unwrap_or_default();
    // The core refuses each of the two that is no name under its own code.
    let of_name = |s: &Option<String>| s.as_deref().and_then(|s| Name::new(s).ok());
    let q = of_name(&spec.namespace.name)
        .zip(of_name(&spec.name))
        .map(|(namespace, name)| QualifiedName { namespace, name });
    let qname = q.as_ref().map(ToString::to_string).unwrap_or_default();
    let built = match trait_def(spec, Observed::R, &*snapshot) {
        Ok(built) => built,
        Err(refusals) => return Ok(refused_call(&qname, &refusals, &raised)),
    };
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
    let Some(QualifiedName { namespace, .. }) = q else {
        unreachable!()
    };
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

extendr_module! {
    mod traits;
    fn r8_check_method;
    fn r8_new_trait;
}
