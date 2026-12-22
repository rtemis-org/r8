//! The calls that declare, as R observes them, to the specifications of the
//! core's builders (`rtemis_r8::ir::build`), and a builder's refusal as R
//! raises it. R states what it alone sees, a function's body, the namespace
//! of the code, and the value of a type's expression; the core decides every
//! refusal.
//! spec: R8/class-system#typed-functions

use extendr_api::prelude::*;
use extendr_ffi::{SEXP, SEXPTYPE, VECTOR_ELT};
use rtemis_r8::ir::build::{
    BodySpec, Boundary, FunctionSpec, GenericIdentity, GenericTarget, Instruction, NamespaceSpec,
    Observed, RFunction, RFunctionKind, TextSpec, TypeSpec, check_function, function,
    generic_target,
};
use rtemis_r8::ir::{DeclError, RuleDef, RulesOf, declaration_refusal};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::problem::r::KNOWN_FUNCTIONS;
use rtemis_r8::registry::RegistryError;

use crate::params::{capture, params_list};
use crate::reader::{Read, is_true, member, names_of, one_string};
use crate::rview::{RView, inherits, is_null, sexptype};

/// The conditions that R raised while it read the parts of a call, by the
/// path of each part in the declaration.
pub(crate) type Raised = Vec<(String, SEXP)>;

/// `condition -> text`: the message of a condition of R.
fn condition_text(condition: SEXP) -> String {
    one_string(member(condition, "message")).unwrap_or_default()
}

/// `(finished, path, conditions, reader) -> TypeSpec`: the type that the
/// expression at `path` gives, as `finish()` of `param_reader()` returns it: a
/// type in a list of one, which `type_of` reads, or the condition raised, which
/// `raised` keeps.
pub(crate) fn type_spec(
    finished: SEXP,
    path: &str,
    raised: &mut Raised,
    type_of: fn(SEXP) -> TypeSpec,
) -> TypeSpec {
    if inherits(finished, "condition") {
        raised.push((path.to_string(), finished));
        return TypeSpec::Failed {
            condition: condition_text(finished),
        };
    }
    type_of(unsafe { VECTOR_ELT(finished, 0) })
}

/// `object -> TypeSpec`: the type that the object `x` is, an S7 class as its
/// host class.
pub(crate) fn type_value(x: SEXP) -> TypeSpec {
    match type_kind(x) {
        TypeSpec::Unread => {
            crate::fieldtype::field_type(x).map_or_else(TypeSpec::Invalid, TypeSpec::Type)
        }
        other => other,
    }
}

/// `object -> TypeSpec`: whether the object `x` is a type, by its class: the
/// check of the parameters takes the type unread, whose cost is that of its
/// columns for a table type.
pub(crate) fn type_kind(x: SEXP) -> TypeSpec {
    if inherits(x, "r8_trait") {
        return one_string(member(x, "name")).map_or(TypeSpec::Other, TypeSpec::Trait);
    }
    if inherits(x, "r8_type") || inherits(x, "r8_field_type") {
        return TypeSpec::Unread;
    }
    TypeSpec::Other
}

/// `list(ns, package) -> NamespaceSpec`: the namespace of the declaring code,
/// as `observed_namespace()` gives it, with the package that the registry
/// refuses it for (`Registry::check_owner()`). Its text is the value as R's
/// `paste0()` writes it, an `NA` as `NA`, and R code for one that is no scalar.
pub(crate) fn namespace_spec(x: SEXP) -> NamespaceSpec {
    let ns = member(x, "ns");
    let name = one_string(ns);
    let package = one_string(member(x, "package")).filter(|p| !p.is_empty());
    let owner = name.as_deref().and_then(|n| {
        let by = package.as_deref().unwrap_or_default();
        match crate::declare::registry().check_owner(n, by) {
            Err(RegistryError::NamespaceOwned { owner, .. }) => Some(owner),
            _ => None,
        }
    });
    NamespaceSpec {
        text: crate::errors::scalar_text(ns).unwrap_or_else(|_| crate::fieldtype::deparse(ns)),
        name,
        package,
        owner,
    }
}

/// `(function, place) -> BodySpec`: where the body of the function given is,
/// by the place of `rust()` in it that `rust_place()` gives. A primitive, a
/// typed function, and any other object are no function to declare.
fn body_spec(f: SEXP, place: SEXP) -> BodySpec {
    if sexptype(f) != SEXPTYPE::CLOSXP || inherits(f, "r8_function") {
        return BodySpec::Other(crate::diagnostic::received_of(f));
    }
    match one_string(place).as_deref() {
        Some("whole") => BodySpec::Rust,
        Some("part") => BodySpec::RustInPart,
        _ => BodySpec::Host,
    }
}

/// `(rules or condition, conditions) -> rules or problem`: the rules as
/// `as_rules()` gives them, or the condition that it raised, which `raised`
/// keeps for its place in the order of the refusals.
pub(crate) fn rules_spec(x: SEXP, raised: &mut Raised) -> Read<Vec<RuleDef>> {
    if inherits(x, "condition") {
        raised.push(("/rules".to_string(), x));
        return Err(DeclError::not_read_at("/rules", condition_text(x)));
    }
    crate::reader::rules(x, "/rules")
}

/// `object -> TextSpec`: the one string that an argument gives.
pub(crate) fn text_spec(x: SEXP) -> TextSpec {
    one_string(x).map_or(TextSpec::Other, TextSpec::Text)
}

/// `(call, conditions) -> FunctionSpec`: the call of `new_function()` that
/// `function_call()` observes, without its parameters.
/// spec: R8/class-system#typed-functions
fn function_spec<'p>(call: SEXP, raised: &mut Raised) -> FunctionSpec<'p, RView<'static>> {
    let of = |key: &str| member(call, key);
    let return_type = of("return_type");
    FunctionSpec {
        name: one_string(of("name")),
        namespace: namespace_spec(of("namespace")),
        body: body_spec(of("fn"), of("rust")),
        params: &[],
        refuses_dots: is_true(of("refuses_dots")),
        masked: one_string(of("masked")),
        return_type: (!is_null(return_type))
            .then(|| type_spec(return_type, "/return_type", raised, type_value)),
        rules: rules_spec(of("rules"), raised),
        description: text_spec(of("description")),
        typed: one_string(of("typed")),
    }
}

/// [`refused_parts()`] of a declaration that shows no rule and no method.
pub(crate) fn refused_call(qname: &str, refusals: &[DeclError], raised: &Raised) -> Robj {
    refused_parts(qname, &RulesOf::default(), refusals, raised)
}

/// `(name, parts, refusals, conditions) -> condition or r8_refused list`: what
/// R raises for a call that a builder refuses: the condition that R raised at
/// the first refusal's path, or the core's refusal of the declaration `qname`,
/// which shows its `parts` (`rtemis_r8::ir::declaration_refusal()`); `NULL`
/// for none.
/// spec: R8/class-system#typed-functions
pub(crate) fn refused_parts(
    qname: &str,
    parts: &RulesOf,
    refusals: &[DeclError],
    raised: &Raised,
) -> Robj {
    let first = refusals.first().map(|e| &e.path);
    if let Some((_, c)) = raised.iter().find(|(path, _)| Some(path) == first) {
        return unsafe { Robj::from_sexp(*c) };
    }
    let refusal = declaration_refusal(qname, refusals, Some(parts), &RSyntax);
    crate::declare::refused_or_null(refusal)
}

/// `call -> what R binds`: declares the typed function of a call of
/// `new_function()` (`rtemis_r8::ir::build::function()`) and registers it with
/// the claim of its namespace. The types of its parameters are evaluated after
/// the core accepts the parts before them, such as the name and the namespace.
/// spec: R8/class-system#typed-functions
///
/// @param call List: The call, as `function_call()` observes it.
/// @param reader List: The helpers that `param_reader()` gives.
/// @return List: `qname`, the function's qualified name; `namespace`; `params`,
///   an `r8_params`; and `rust`, whether the body is in the package's Rust
///   code; or the first refusal, as an `r8_refused` list or the condition that
///   R raised at it, or the interrupt that ended the reading of the types.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_new_function(call: Robj, reader: Robj) -> extendr_api::Result<Robj> {
    let call = unsafe { call.get() };
    let mut raised = Raised::new();
    let mut spec = function_spec(call, &mut raised);
    let name = match check_function(&spec) {
        Ok(name) => name,
        Err(refusals) => return Ok(refused_call("", &refusals, &raised)),
    };
    let mut c = match capture(
        member(call, "formals"),
        member(call, "scope"),
        unsafe { reader.get() },
        true,
        type_value,
    ) {
        Ok(c) => c,
        Err(interrupt) => return Ok(interrupt),
    };
    raised.append(&mut c.raised);
    spec.params = &c.spec;
    let package = spec.namespace.package.clone().unwrap_or_default();
    let qname = name.to_string();
    let snapshot = crate::declare::snapshot()?;
    let built = match function(spec, Observed::R, &*snapshot) {
        Ok(built) => built,
        Err(refusals) => return Ok(refused_call(&qname, &refusals, &raised)),
    };
    // A function's declaration has one instruction.
    let [Instruction::BindFunction { in_rust, closed }] = built.instructions[..] else {
        unreachable!()
    };
    let positional = built.decl.positional;
    let refusal = crate::declare::declare_function_for(&name.namespace, &package, built.decl)?;
    if !is_null(unsafe { refusal.get() }) {
        return Ok(refusal);
    }
    let boundary = Boundary { positional, closed };
    Ok(list!(
        qname = qname,
        namespace = name.namespace.to_string(),
        params = params_list(&c, boundary),
        rust = in_rust
    )
    .into())
}

/// The functions that `implement()` reads by their identity
/// (`rtemis_r8::problem::r::KNOWN_FUNCTIONS`), in the order in which
/// `observed_generic()` numbers them.
///
/// @return List: `package`, the package of each, and `name`, its name there.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_known_functions() -> List {
    let of = |part: fn(&rtemis_r8::problem::r::KnownFunction) -> &'static str| {
        KNOWN_FUNCTIONS.iter().map(part).collect::<Vec<_>>()
    };
    list!(package = of(|k| k.package), name = of(|k| k.name))
}

/// `observation -> GenericIdentity`: the object given as a generic, as
/// `observed_generic()` observes it: `NULL` for one that is no function.
/// spec: R8/class-system#r-familiar-layer
pub(crate) fn generic_identity(x: SEXP) -> GenericIdentity {
    if is_null(x) {
        return GenericIdentity::NotFunction;
    }
    let text = |key: &str| one_string(member(x, key));
    if let Some(trait_name) = text("trait_name") {
        return GenericIdentity::Trait {
            trait_name,
            method: text("method").unwrap_or_default(),
        };
    }
    let kind = match (text("s4"), text("s3")) {
        (Some(name), _) => RFunctionKind::S4 {
            name,
            reaches_s3: is_true(member(x, "reaches_s3")),
        },
        (None, Some(name)) => RFunctionKind::S3 {
            name,
            package: text("package").filter(|p| !p.is_empty()),
        },
        (None, None) => RFunctionKind::Plain,
    };
    let known = member(x, "known");
    let formals = member(x, "formals");
    GenericIdentity::R(RFunction {
        known: (!is_null(known))
            .then(|| crate::rview::int_elt(known, 0))
            .and_then(|i| KNOWN_FUNCTIONS.get(usize::try_from(i).ok()?.checked_sub(1)?))
            .map(|k| k.known_as),
        kind,
        formals: (!is_null(formals)).then(|| names_of(formals)),
    })
}

/// What `implement()` declares a method on (`rtemis_r8::ir::build::generic_target()`).
///
/// @param generic List or `NULL`: The generic, as `observed_generic()` observes
///   it.
/// @param type_name Optional Character: The qualified name of the method's type,
///   where the call names one type.
/// @return List: `trait_name` and `method` for a method of a trait; `name` and
///   `package`, `""` for a generic made outside a package, for another
///   package's S3 generic; or the `r8_refused` list of the refusal.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_generic_target(generic: Robj, type_name: Robj) -> Robj {
    let identity = generic_identity(unsafe { generic.get() });
    let type_name = one_string(unsafe { type_name.get() });
    let snapshot = crate::declare::registry().snapshot();
    match generic_target(&identity, type_name.as_deref(), &*snapshot) {
        Ok(GenericTarget::Trait { trait_name, method }) => {
            list!(trait_name = trait_name.to_string(), method = method).into()
        }
        Ok(GenericTarget::S3 { name, package }) => {
            list!(name = name, package = package.unwrap_or_default()).into()
        }
        Err(e) => refused_call("", &[e], &Vec::new()),
    }
}

extendr_module! {
    mod builders;
    fn r8_new_function;
    fn r8_known_functions;
    fn r8_generic_target;
}
