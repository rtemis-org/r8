//! The builder of a trait's method, a generic's included: the call that
//! declares it, as a host captured it, to the method's declaration, with the
//! checks of a function that implements it.
//! spec: R8/class-system#traits-equality-and-conformance-in-r

use super::params::{
    Boundary, Observed, ParamSpec, ParamValue, ParamsOf, TextSpec, TypeSpec, check_params,
    default_of, name_of, params_within,
};
use super::refusal::{ArgumentRefusal, refused};
use crate::access::Access;
use crate::diagnostic::messages::Source;
use crate::diagnostic::messages::declaration::{
    DescriptionInvalid, DispatchCount, DispatchInvalid, DispatchNameReserved, MethodDefault,
    MethodFormals, MethodNotFunction, MethodParamTyped, MethodVerbosity,
    ReplacementGenericDispatch, UnknownDispatchArgument,
};
use crate::diagnostic::messages::params::{ParamsInvalid, ReturnTypeInvalid};
use crate::ir::check::DeclError;
use crate::ir::decl::{MethodDef, ReturnType, RuleDef, SelfMarker};
use crate::name::MethodName;
use crate::rules::TypeLookup;

/// The most parameters that a method dispatches on.
/// spec: R8/class-system#multiple-dispatch
pub const MAX_DISPATCH: usize = 3;

/// The arguments of `implement<-` after the types that it names, on which no
/// method dispatches.
const IMPLEMENT_ARGUMENTS: [&str; 2] = ["return_type", "value"];

/// The parameter that sets what a call prints, which a method takes only
/// where its generic declares it.
const VERBOSITY: &str = "verbosity";

/// What the call gives as the method's parameters.
#[derive(Debug, Clone, PartialEq)]
pub enum MethodParams<'p, V> {
    /// The arguments of the call that declares them, `params()` in R.
    Params(&'p [ParamSpec<V>]),
    /// Another object.
    Other {
        /// The names in it: those of a vector of names, or the formals of a
        /// function.
        names: Vec<String>,
    },
}

/// The parameters that a method dispatches on, as the call names them.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DispatchSpec {
    /// None named: the first parameter.
    First,
    /// The names.
    Names(Vec<String>),
    /// An object that holds no names.
    Other,
}

/// The type of a method's value.
#[derive(Debug, Clone, PartialEq)]
pub enum ReturnSpec {
    /// `"Self"`: the type of the first argument dispatched on.
    SelfType,
    /// A type.
    Type(TypeSpec),
}

/// The function given to implement a method.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ImplFunction {
    /// A function, by its formals.
    Function(Vec<ImplFormal>),
    /// An object that is no function.
    Other,
}

/// One formal of a function that implements a method.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ImplFormal {
    /// Its name.
    pub name: String,
    /// The text of its default.
    pub default: Option<String>,
    /// The default calls `arg()`.
    pub calls_arg: bool,
}

/// The call that declares a method, `trait_method()` in R; `V` is the host's
/// value of a constant default ([`Access`]).
#[derive(Debug, Clone, PartialEq)]
pub struct MethodSpec<'p, V> {
    /// The parameters.
    pub params: MethodParams<'p, V>,
    /// What the method does.
    pub description: TextSpec,
    /// The implementation of a type whose impl gives none.
    pub default_impl: Option<ImplFunction>,
    /// The method draws random numbers.
    pub stochastic: bool,
    /// The parameters dispatched on.
    pub dispatch: DispatchSpec,
    /// The type of the method's value.
    pub return_type: Option<ReturnSpec>,
    /// The rules over the typed parameters, or the problem of the first that
    /// does not read, as [`super::FunctionSpec::rules`] holds it.
    pub rules: Result<Vec<RuleDef>, DeclError>,
    /// The guarantees over the typed parameters and `.result`, as
    /// [`super::FunctionSpec::ensures`] holds them.
    pub ensures: Result<Vec<RuleDef>, DeclError>,
}

/// The parameters and the description of a method whose call is checked.
#[derive(Debug, Clone)]
pub(super) struct Checked<'p, V> {
    spec: &'p [ParamSpec<V>],
    boundary: Boundary,
    /// What the method does.
    description: String,
}

impl<'p, V> Checked<'p, V> {
    /// The names, in the order of the call, `...` for either boundary.
    pub(super) fn names(&self) -> Vec<&'p str> {
        let name = |s| name_of(s).unwrap_or("...");
        self.spec.iter().map(name).collect()
    }

    /// The boundary refuses every further argument.
    pub(super) fn closed(&self) -> bool {
        self.boundary.closed
    }

    /// The formals of a function that implements the method: the names,
    /// without a boundary that refuses every further argument.
    /// spec: R8/class-system#keyword-only-parameters
    pub(super) fn formals(&self) -> Vec<&'p str> {
        let mut names = self.names();
        if self.boundary.closed {
            names.retain(|n| *n != "...");
        }
        names
    }

    /// The parameters but the boundary, each with whether it has a type.
    pub(super) fn typed(&self) -> Vec<(&'p str, bool)> {
        let named = |s| name_of(s).map(|n| (n, is_typed(s)));
        self.spec.iter().filter_map(named).collect()
    }

    /// The first parameter with a type or a default, and whether it has a
    /// type.
    pub(super) fn first_given(&self) -> Option<(&'p str, bool)> {
        self.spec.iter().find_map(|s| {
            let typed = is_typed(s);
            (typed || default_of(s).is_some()).then(|| (name_of(s).unwrap_or("..."), typed))
        })
    }
}

/// Whether the argument `s` gives its parameter a type.
fn is_typed<V>(s: &ParamSpec<V>) -> bool {
    matches!(s, ParamSpec::Named { value: ParamValue::Arg(a), .. } if a.ty.is_some())
}

/// `call -> checked parameters`: the check of the call that declares a
/// method before its trait is known, or each refusal of the first part that
/// has one: the parameters, which are those of `params()`, the default
/// implementation, whose formals are the method's, the description, the
/// return type, and the rules. A type that the host has not read passes
/// ([`TypeSpec::Unread`]). `constructor` is the function called.
pub(super) fn check<'p, V>(
    spec: &MethodSpec<'p, V>,
    constructor: &str,
    observed: Observed,
) -> Result<Checked<'p, V>, Vec<DeclError>> {
    let at = |path: &'static str| move |m: ArgumentRefusal| vec![refused(path, m)];
    let params = match &spec.params {
        MethodParams::Params(p) => *p,
        MethodParams::Other { names } => {
            let m = ParamsInvalid {
                constructor: constructor.to_string(),
                names: names.clone(),
            };
            return Err(at("/params")(m.into()));
        }
    };
    let mut checked = Checked {
        spec: params,
        boundary: check_params(params, ParamsOf::Method, observed)?,
        description: String::new(),
    };
    if let Some(f) = &spec.default_impl {
        check_formals(f, Some(&checked.formals()), "the default implementation")
            .map_err(at("/default_impl"))?;
    }
    let TextSpec::Text(description) = &spec.description else {
        return Err(at("/description")(DescriptionInvalid {}.into()));
    };
    checked.description.clone_from(description);
    if let Some(ReturnSpec::Type(
        TypeSpec::Trait(_)
        | TypeSpec::Declaration { .. }
        | TypeSpec::Failed { .. }
        | TypeSpec::Other,
    )) = &spec.return_type
    {
        let m = ReturnTypeInvalid { self_type: true };
        return Err(at("/return_type")(m.into()));
    }
    if let Err(e) = &spec.rules {
        return Err(vec![e.clone()]);
    }
    Ok(checked)
}

/// `(call, host) -> nothing, or refusals`: the check of a call of
/// `trait_method()` by itself: its parameters, its default implementation,
/// its description, its return type, and its rules. [`super::trait_def()`]
/// checks the parts that depend on the method's name and its trait.
/// spec: R8/class-system#traits-equality-and-conformance-in-r
pub fn check_method<V>(spec: &MethodSpec<'_, V>, observed: Observed) -> Result<(), Vec<DeclError>> {
    check(spec, "trait_method", observed).map(|_| ())
}

/// The check that the function `f` takes the parameters `formals` of the
/// method `label`: the same names in the same order, and after them, where
/// the method takes `...`, any of its own, none of them declared by `arg()`.
/// Without `formals`, those of a primitive that states none, any names fit, of
/// which the first takes the value that the primitive dispatches on.
pub(super) fn check_formals(
    f: &ImplFunction,
    formals: Option<&[&str]>,
    label: &str,
) -> Result<(), ArgumentRefusal> {
    let label = label.to_string();
    let ImplFunction::Function(own) = f else {
        return Err(MethodNotFunction { label }.into());
    };
    if let Some(f) = own.iter().find(|f| f.calls_arg) {
        let a = f.name.clone();
        return Err(MethodParamTyped { label, a }.into());
    }
    let names: Vec<&str> = own.iter().map(|f| f.name.as_str()).collect();
    let fits = match formals {
        Some(formals) => formals_fit(&names, formals),
        None => !names.is_empty(),
    };
    if !fits {
        let formals = formals.unwrap_or_default();
        return Err(MethodFormals {
            label,
            dots: formals.contains(&"..."),
            formals: formals.iter().map(|n| n.to_string()).collect(),
        }
        .into());
    }
    Ok(())
}

/// Whether a function of the formals `own` takes the arguments of a generic
/// of the formals `formals`: the same, with others after them where the
/// generic passes `...`.
pub(super) fn formals_fit(own: &[&str], formals: &[&str]) -> bool {
    if formals.contains(&"...") {
        own.starts_with(formals)
    } else {
        own == formals
    }
}

/// `method -> formals`: the names of the formals of a function that
/// implements the declared method `m`, each with whether its parameter has a
/// type. The declaration holds `...` last and the number of its positional
/// parameters, after which the formals hold it.
/// spec: R8/class-system#keyword-only-parameters
pub(super) fn formals_of(m: &MethodDef) -> Vec<(&str, bool)> {
    let mut all: Vec<(&str, bool)> = (m.params.iter())
        .map(|p| (p.name(), p.ty().is_some()))
        .collect();
    if let (Some(k), Some(("...", _))) = (m.positional, all.last()) {
        let last = all.len() - 1;
        all[k.min(last)..].rotate_right(1);
    }
    all
}

/// The check of the defaults of the function `f`, whose formals fit the
/// parameters `params` of the method `label`, each with whether it has a
/// type: the method gives its parameters their defaults, and declares
/// `verbosity`.
pub(super) fn check_defaults(
    f: &ImplFunction,
    params: &[(&str, bool)],
    label: &str,
) -> Result<(), ArgumentRefusal> {
    let ImplFunction::Function(own) = f else {
        return Ok(());
    };
    let label = label.to_string();
    if params.iter().all(|(n, _)| *n != VERBOSITY) && own.iter().any(|f| f.name == VERBOSITY) {
        return Err(MethodVerbosity { label }.into());
    }
    for &(name, typed) in params {
        let given = own.iter().find(|f| f.name == name && name != "...");
        if let Some(default) = given.and_then(|f| f.default.as_ref()) {
            return Err(MethodDefault {
                label,
                param: name.to_string(),
                default: Source(default.clone()),
                typed,
            }
            .into());
        }
    }
    Ok(())
}

/// The names of the parameters, among `names`, that the method `label`
/// dispatches on, in the order of the parameters: those that `spec` names,
/// at most [`MAX_DISPATCH`], or the first. A replacement method dispatches on
/// its first alone.
/// spec: R8/class-system#multiple-dispatch
pub(super) fn dispatched(
    spec: &DispatchSpec,
    names: &[&str],
    label: &str,
    replacement: bool,
) -> Result<Vec<String>, ArgumentRefusal> {
    let label = label.to_string();
    let given: Vec<&str> = match spec {
        DispatchSpec::First => names[..1].to_vec(),
        DispatchSpec::Names(n) => n.iter().map(String::as_str).collect(),
        DispatchSpec::Other => return Err(DispatchInvalid { label }.into()),
    };
    if let Some(r) = given.iter().find(|n| IMPLEMENT_ARGUMENTS.contains(n)) {
        let reserved = r.to_string();
        return Err(DispatchNameReserved { label, reserved }.into());
    }
    if given.is_empty() || (1..given.len()).any(|i| given[..i].contains(&given[i])) {
        return Err(DispatchInvalid { label }.into());
    }
    let args: Vec<&str> = names.iter().copied().filter(|n| *n != "...").collect();
    let of = |n: &[&str]| n.iter().map(|n| n.to_string()).collect::<Vec<_>>();
    let unknown: Vec<&str> = given
        .iter()
        .copied()
        .filter(|n| !args.contains(n))
        .collect();
    if !unknown.is_empty() {
        return Err(UnknownDispatchArgument {
            label,
            args: of(&args),
            unknown: of(&unknown),
        }
        .into());
    }
    if given.len() > MAX_DISPATCH {
        let max_dispatch = MAX_DISPATCH as i64;
        return Err(DispatchCount {
            label,
            max_dispatch,
        }
        .into());
    }
    if replacement && given != args[..1] {
        return Err(ReplacementGenericDispatch { label }.into());
    }
    Ok(of(&args)
        .into_iter()
        .filter(|a| given.contains(&a.as_str()))
        .collect())
}

/// The type `t` of a declared value at `path`, or its refusal, whose text
/// names `"Self"` where `self_type` admits it.
pub(super) fn return_type(
    t: TypeSpec,
    self_type: bool,
    path: &str,
) -> Result<ReturnType, DeclError> {
    match t {
        TypeSpec::Type(t) => Ok(ReturnType::Type(Box::new(t))),
        TypeSpec::Invalid(e) => Err(DeclError::of_build(path, e)),
        _ => Err(refused(path, ReturnTypeInvalid { self_type })),
    }
}

/// The declaration of the method `name`, at `path` of its trait, whose call
/// `spec` is checked, with the parameters `params`, and which dispatches on
/// `dispatch`.
pub(super) fn method_def<'a, V: Access<'a>>(
    name: MethodName,
    spec: MethodSpec<'_, V>,
    params: Checked<'_, V>,
    dispatch: &[String],
    path: &str,
    observed: Observed,
    lookup: &dyn TypeLookup,
) -> Result<MethodDef, Vec<DeclError>> {
    let at = format!("{path}/params");
    let Checked {
        spec: p,
        boundary,
        description,
    } = params;
    let built = params_within(p, boundary, dispatch, &at, observed, lookup)?;
    let return_type = match spec.return_type {
        None => None,
        Some(ReturnSpec::SelfType) => Some(ReturnType::SelfType(SelfMarker::SelfType)),
        Some(ReturnSpec::Type(t)) => {
            let at = format!("{path}/return_type");
            Some(return_type(t, true, &at).map_err(|e| vec![e])?)
        }
    };
    Ok(MethodDef {
        name,
        description,
        params: built.params,
        positional: boundary.positional,
        return_type,
        stochastic: spec.stochastic,
        has_default_impl: spec.default_impl.is_some(),
        rules: spec.rules.map_err(|e| vec![e])?,
        ensures: spec.ensures.map_err(|e| vec![e])?,
    })
}
