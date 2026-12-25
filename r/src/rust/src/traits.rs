//! The calls of `trait_method()`, `new_trait()`, `generic()`, and
//! `implement()`, as R observes them, to the specifications of the core's
//! builders (`rtemis_r8::ir::build`), and what R binds for each.

use extendr_api::prelude::*;
use extendr_ffi::{SEXP, SEXPTYPE};
use rtemis_r8::ir::build::{
    BuiltDeclaration, DispatchSpec, ExistingFunction, GenericIdentity, GenericSpec, GenericTarget,
    GivenPosition, ImplFormal, ImplFunction, ImplementGeneric, ImplementSpec, Implemented,
    Instruction, Members, MethodParams, MethodSpec, Observed, RFunction, RFunctionKind, ReturnSpec,
    TraitMethodSpec, TraitSpec, TypeCall, TypeName, TypeSpec, check_generic, check_method,
    check_trait, check_type_name, generic_def, generic_target, implement, trait_def,
};
use rtemis_r8::ir::{RulesOf, TraitDef};
use rtemis_r8::name::QualifiedName;

use crate::builders::{
    Raised, generic_identity, namespace_spec, refused_call, refused_parts, rules_spec, text_spec,
    type_kind, type_spec, type_value,
};
use crate::params::{Spec, specs_of};
use crate::reader::{
    entries, is_true, member, names_of, one_string, required_fields, type_object_name,
};
use crate::rview::{RView, inherits, is_null, sexptype, strings, xlen};

/// `observation -> ImplFunction`: a function that implements a method, as
/// `observed_impl()` gives it: `formals`, absent for an object that is no
/// function; `defaults`, the text of each, `NA` for none; and `calls_arg`, read
/// where it is a logical vector that holds the formal, since the list may be
/// one that R code built.
pub(crate) fn impl_function(x: SEXP) -> ImplFunction {
    let formals = member(x, "formals");
    if is_null(formals) {
        return ImplFunction::Other;
    }
    let calls = member(x, "calls_arg");
    let flags = if sexptype(calls) == SEXPTYPE::LGLSXP {
        xlen(calls) as usize
    } else {
        0
    };
    let formal = |(i, (name, default)): (usize, (String, Option<_>))| ImplFormal {
        name,
        default: default.map(|d: std::borrow::Cow<'_, str>| d.into_owned()),
        calls_arg: i < flags && crate::rview::int_elt(calls, i) == 1,
    };
    let given = names_of(formals).into_iter();
    let given = given.zip(strings(member(x, "defaults"))).enumerate();
    ImplFunction::Function(given.map(formal).collect())
}

/// `(call, parameters, conditions, reader) -> MethodSpec`: the call of
/// `trait_method()` that `method_call()` observes, over its parameters `params`,
/// each type as `type_of` reads it.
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
        rules: rules_spec(of("rules"), "/rules", raised),
        ensures: Ok(Vec::new()),
    }
}

/// `object -> names`: the strings of a character vector without an `NA`;
/// `None` for another object.
pub(crate) fn strings_given(x: SEXP) -> Option<Vec<String>> {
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

/// What a call declares, by the `kind` that R gives.
pub(crate) fn type_call(kind: &str) -> TypeCall {
    match kind {
        "enum" => TypeCall::Enum,
        "table" | "open_table" => TypeCall::Table,
        _ => TypeCall::Struct,
    }
}

/// What refuses the name or the namespace of a call that declares, before R
/// evaluates the call's other arguments, whose types a refused declaration
/// leaves unregistered (`rtemis_r8::ir::build::check_trait()`,
/// `check_generic()`, `check_type_name()`, and `NamespaceSpec::check()`).
///
/// @param kind Character: What the call declares: `"trait"`, `"generic"`,
///   `"struct"`, `"enum"`, `"table"`, or `"method"`, a call of `implement()` or
///   `impl()`, which gives no name.
/// @param name The name given.
/// @param namespace List: What `observed_namespace()` gives.
/// @return `NULL` for a call that passes, or the `r8_refused` list of the
///   refusal.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_check_declared(kind: &str, name: Robj, namespace: Robj) -> extendr_api::Result<Robj> {
    let namespace = namespace_spec(unsafe { namespace.get() });
    let given = unsafe { name.get() };
    let name = one_string(given);
    let snapshot = crate::declare::snapshot()?;
    let checked = match kind {
        "struct" | "enum" | "table" => {
            let name = match &name {
                Some(n) => TypeName::Text(n),
                None if sexptype(given) == SEXPTYPE::VECSXP => TypeName::List,
                None => TypeName::Other,
            };
            check_type_name(type_call(kind), name, &namespace).map(|_| ())
        }
        "trait" => check_trait(name.as_deref(), &namespace, &*snapshot).map(|_| ()),
        "generic" => check_generic(name.as_deref(), &namespace, &*snapshot).map(|_| ()),
        _ => namespace.check().map(|_| ()),
    };
    Ok(match checked {
        Ok(()) => ().into(),
        Err(e) => {
            let call: Robj = list!(name = unsafe { Robj::from_sexp(given) }).into();
            refused_call("", &[e], &Raised::new(), &[unsafe { call.get() }])
        }
    })
}

/// What refuses a call of `trait_method()` by itself
/// (`rtemis_r8::ir::build::check_method()`), then its flag `stochastic`, which
/// is a value of the type of R8's flags.
///
/// @param call List: The call, as `method_call()` observes it.
/// @return `NULL` for a call that passes; the `r8_refused` list of the first
///   refusal; the `r8_problems` of the flag; or the condition that R raised.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_check_method(call: Robj) -> extendr_api::Result<Robj> {
    let call = unsafe { call.get() };
    let mut raised = Raised::new();
    let params = specs_of(member(call, "params"), type_kind);
    let spec = method_spec(call, &params, &mut raised, type_kind);
    if let Err(refusals) = check_method(&spec, Observed::R) {
        return Ok(refused_call("", &refusals, &raised, &[call]));
    }
    let flag = member(call, "stochastic");
    let refusal = crate::signature::argument_refusal(flag, "stochastic", "flag", None)?;
    Ok(refusal.unwrap_or_else(|| ().into()))
}

/// `(built trait, name, package, snapshot) -> what R binds`: registers the trait
/// `qname` that a builder gives, with the claim of its namespace for `package`,
/// and ends the snapshot that the builder read
/// ([`crate::declare::declare_trait_for`]).
fn declared(
    built: BuiltDeclaration<TraitDef>,
    qname: &QualifiedName,
    package: Option<String>,
    snapshot: std::sync::Arc<rtemis_r8::compiled::Snapshot>,
) -> extendr_api::Result<Robj> {
    let (mapped, dispatch): (Vec<bool>, Vec<Robj>) = (built.instructions.into_iter())
        .map(|i| match i {
            Instruction::MapGeneric { dispatch } => (true, dispatch.into()),
            Instruction::BindGeneric { dispatch, .. } => (false, dispatch.into()),
            Instruction::BindFunction { .. } | Instruction::BindMethods { .. } => unreachable!(),
        })
        .unzip();
    let package = package.unwrap_or_default();
    let digests: Vec<String> = digests_of(&built.decl);
    let refusal =
        crate::declare::declare_trait_for(&qname.namespace, &package, built.decl, snapshot)?;
    if !is_null(unsafe { refusal.get() }) {
        return Ok(refusal);
    }
    Ok(list!(
        qname = qname.to_string(),
        namespace = qname.namespace.to_string(),
        mapped = mapped,
        dispatch = List::from_values(dispatch),
        digests = digests
    )
    .into())
}

/// The digest of the formals of each method of `t`, which its generic holds.
fn digests_of(t: &TraitDef) -> Vec<String> {
    let of = |m| rtemis_r8::identity::method_formals_digest(m).hex();
    t.methods.iter().map(of).collect()
}

/// `call -> what R binds`: declares the trait of a call of `new_trait()`
/// (`rtemis_r8::ir::build::trait_def()`) and registers it with the claim of its
/// namespace.
///
/// @param call List: The call, as `trait_call()` observes it.
/// @return List: `qname`, the trait's qualified name; `namespace`; and for each
///   method, in order, `mapped`, whether it maps an existing generic,
///   `dispatch`, the parameters that it dispatches on, and `digests`, the
///   digest of its formals; or the first refusal, as an `r8_refused` list or
///   the condition that R raised at it.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_new_trait(call: Robj) -> extendr_api::Result<Robj> {
    let call = unsafe { call.get() };
    let of = |key: &str| member(call, key);
    let mut raised = Raised::new();
    let snapshot = crate::declare::snapshot()?;
    let (name, namespace) = (one_string(of("name")), namespace_spec(of("namespace")));
    let qname = match check_trait(name.as_deref(), &namespace, &*snapshot) {
        Ok(qname) => qname,
        Err(e) => return Ok(refused_call("", &[e], &raised, &[call])),
    };
    let package = namespace.package.clone();
    let given = of("methods");
    let is_list = sexptype(given) == SEXPTYPE::VECSXP;
    let methods = if is_list { entries(given) } else { Vec::new() };
    let params: Vec<Vec<Spec>> = methods
        .iter()
        .map(|(_, m)| specs_of(member(member(*m, "method"), "params"), type_value))
        .collect();
    // The arguments of each call of `trait_method()`, by its position.
    let calls = methods
        .iter()
        .map(|(_, m)| unsafe { Robj::from_sexp(member(*m, "method")) });
    let calls: Robj = list!(methods = List::from_values(calls)).into();
    let members = methods
        .iter()
        .zip(&params)
        .enumerate()
        .map(|(i, ((name, m), params))| {
            let method = member(*m, "method");
            let before = raised.len();
            let read =
                (!is_null(method)).then(|| method_spec(method, params, &mut raised, type_value));
            // The paths of the method within the trait.
            for (path, _) in &mut raised[before..] {
                path.insert_str(0, &i.to_string());
                path.insert_str(0, "/methods/");
            }
            let spec = TraitMethodSpec {
                method: read,
                existing: existing_function(member(*m, "existing")),
                masked: one_string(member(*m, "masked")),
            };
            (Some(name.clone()), spec)
        });
    let tag = of("tag");
    let spec = TraitSpec {
        name,
        namespace,
        description: text_spec(of("description")),
        methods: if is_list {
            Members::List(members.collect())
        } else {
            Members::NotList
        },
        required_fields: required_fields(of("required_fields"), &*snapshot),
        tag: (!is_null(tag)).then(|| text_spec(tag)),
    };
    let parts = RulesOf {
        methods: methods.into_iter().map(|(name, _)| name).collect(),
        ..RulesOf::default()
    };
    match trait_def(spec, Observed::R, &*snapshot) {
        Ok(built) => declared(built, &qname, package, snapshot),
        Err(refusals) => Ok(refused_parts(
            &qname.to_string(),
            &parts,
            &refusals,
            &raised,
            &match is_list {
                true => [unsafe { calls.get() }, call],
                false => [call, call],
            },
        )),
    }
}

/// `call -> what R binds`: declares the trait of a call of `generic()`
/// (`rtemis_r8::ir::build::generic_def()`) and registers it with the claim of
/// its namespace.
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
    let (name, namespace) = (one_string(of("name")), namespace_spec(of("namespace")));
    let qname = match check_generic(name.as_deref(), &namespace, &*snapshot) {
        Ok((qname, _)) => qname,
        Err(e) => return Ok(refused_call("", &[e], &raised, &[call])),
    };
    let package = namespace.package.clone();
    let method = of("method");
    let params = specs_of(member(method, "params"), type_value);
    let spec = GenericSpec {
        name,
        namespace,
        method: method_spec(method, &params, &mut raised, type_value),
        existing: existing_function(of("existing")),
        masked: one_string(of("masked")),
    };
    match generic_def(spec, Observed::R, &*snapshot) {
        Ok(built) => declared(built, &qname, package, snapshot),
        Err(refusals) => Ok(refused_call(
            &qname.to_string(),
            &refusals,
            &raised,
            &[call, method],
        )),
    }
}

/// What a call of `implement()` declares (`rtemis_r8::ir::build::implement()`).
/// It claims no namespace: an impl claims it as the registry takes it
/// (`r8_new_impl()`), and a method of an S3 generic once R holds the method
/// (`declare_s3_method()`).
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
    let position = |(i, (name, x)): (usize, (String, SEXP))| {
        let given = if is_null(x) {
            GivenPosition::Null
        } else if inherits(x, "r8_type") {
            type_object_name(x).map_or(GivenPosition::Other, GivenPosition::Type)
        } else if crate::rview::int_elt(of("positions"), i) == 1 {
            GivenPosition::Class
        } else {
            GivenPosition::Other
        };
        ((!name.is_empty()).then_some(name), given)
    };
    let types = entries(of("types")).into_iter().enumerate();
    let spec = ImplementSpec {
        generic: if is_true(of("converter")) {
            ImplementGeneric::Converter
        } else {
            ImplementGeneric::Generic(generic_identity(of("generic")))
        },
        types: types.map(position).collect(),
        returns: is_true(of("returns")),
        method: impl_function(of("impl")),
        namespace: namespace_spec(of("namespace")),
    };
    let snapshot = crate::declare::registry().snapshot();
    match implement(&spec, &*snapshot) {
        Ok(Implemented::Conversion) => list!(kind = "conversion").into(),
        Ok(Implemented::Impl { trait_name, method }) => trait_target(&trait_name, &method),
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
        Err(e) => refused_call("", &[e], &Raised::new(), &[call]),
    }
}

/// What a method of a generic belongs to
/// (`rtemis_r8::ir::build::generic_target()`), as `r8method()` and `r8rd()` read
/// it.
///
/// @param generic What `observed_generic()` gives.
/// @param type_name Optional Character: The method's type, for messages.
/// @return List, as `r8_implement()` gives it for a trait's method and for an
///   S3 generic's, without a `type_name`; or the `r8_refused` list of the
///   refusal.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_generic_target(generic: Robj, type_name: Robj) -> extendr_api::Result<Robj> {
    let (generic, type_name) = unsafe { (generic.get(), type_name.get()) };
    let snapshot = crate::declare::snapshot()?;
    let type_name = one_string(type_name);
    let target = generic_target(&generic_identity(generic), type_name.as_deref(), &*snapshot);
    Ok(match target {
        Ok(GenericTarget::Trait { trait_name, method }) => trait_target(&trait_name, &method),
        Ok(GenericTarget::S3 { name, package }) => {
            let package = package.unwrap_or_default();
            list!(kind = "s3", name = name, package = package).into()
        }
        Err(e) => refused_call("", &[e], &Raised::new(), &[]),
    })
}

/// `(trait, method) -> list`: the method of a trait, as R reads the target of a
/// generic.
fn trait_target(trait_name: &QualifiedName, method: &str) -> Robj {
    list!(
        kind = "trait",
        trait_name = trait_name.to_string(),
        method = method
    )
    .into()
}

/// `() -> what R binds`: the standard traits and the generics that the core
/// declares in R8's own namespace, as R binds their methods. A trait with a
/// type parameter, `From`, has no generic.
///
/// @return List by the traits' names: `qname`, the trait's qualified name;
///   `generic`, whether a generic declares it; and `methods`, by name, each the
///   parameters (`own_params()`), with `dispatch`, those that it dispatches on.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_own_traits() -> extendr_api::Result<Robj> {
    let snapshot = crate::declare::snapshot()?;
    let own = snapshot.documents().iter();
    let own = own.filter(|d| d.namespace.as_str() == "R8");
    let mut out = Vec::new();
    let mut names = Vec::new();
    for (d, t) in own.flat_map(|d| d.traits.iter().map(move |t| (d, t))) {
        if t.extra_type_params > 0 {
            continue;
        }
        let mut methods = Vec::with_capacity(t.methods.len());
        for m in &t.methods {
            let params = crate::params::own_params(&m.params, m.positional, &*snapshot)?;
            let on = m.dispatch_positions().into_iter();
            let dispatch: Vec<&str> = on.map(|i| m.params[i].name()).collect();
            let digest = rtemis_r8::identity::method_formals_digest(m).hex();
            methods.push(list!(params = params, dispatch = dispatch, digest = digest));
        }
        let mut methods = List::from_values(methods);
        methods.set_names(t.methods.iter().map(|m| m.name.to_string()))?;
        let (namespace, name) = (d.namespace.clone(), t.name.clone());
        names.push(name.to_string());
        let qname = QualifiedName { namespace, name }.to_string();
        out.push(list!(qname = qname, generic = t.generic, methods = methods));
    }
    let mut out = List::from_values(out);
    out.set_names(names)?;
    Ok(out.into())
}

extendr_module! {
    mod traits;
    fn r8_own_traits;
    fn r8_check_declared;
    fn r8_check_method;
    fn r8_new_trait;
    fn r8_new_generic;
    fn r8_implement;
    fn r8_generic_target;
}
