//! The calls of `impl()` and `implement()` that declare an impl, as R observes
//! them, to the specification of the core's builder
//! (`rtemis_r8::ir::build::impl_def()`), and what R binds for each.
//! spec: R8/class-system#traits-equality-and-conformance-in-r

use extendr_api::prelude::*;
use extendr_ffi::{SEXP, SEXPTYPE};
use rtemis_r8::diagnostic::dispatch::position_text;
use rtemis_r8::ir::build::{
    ClassMethod, ImplMethodSpec, ImplObserved, ImplSpec, ImplTypes, Instruction, Members,
    PositionSpec, impl_def,
};
use rtemis_r8::ir::{ClassSystem, DeclError, ImplKey, TypeRef, dispatch};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::record::{self, DeclarationRef};

use crate::builders::{Raised, namespace_spec, refused_call, text_spec};
use crate::declare::position_ir;
use crate::params::{call, try_eval};
use crate::position::position_spec;
use crate::reader::{entries, is_true, member, names_of, one_string};
use crate::rview::{inherits, is_null, sexptype};
use crate::traits::impl_function;

/// `list -> members`: the elements of a list, each with its name, as `read`
/// reads it; an object that is no list, which R gives as `NULL`, is
/// [`Members::NotList`].
fn members<T>(x: SEXP, read: impl Fn(SEXP) -> T) -> Members<T> {
    if sexptype(x) != SEXPTYPE::VECSXP {
        return Members::NotList;
    }
    let all = entries(x).into_iter();
    let name = |n: String| (!n.is_empty()).then_some(n);
    Members::List(all.map(|(n, x)| (name(n), read(x))).collect())
}

/// `observation -> ImplTypes`: the types of an impl as `impl_call()` observes
/// them: `converter`, the type of one, with its `label`; `types`, those of a
/// call of `implement()` for a generic; or `target` and `targets`, the
/// arguments of `impl()`, each `NULL` for one not given.
fn impl_types(x: SEXP) -> ImplTypes {
    let of = |key: &str| member(x, key);
    let given = |key: &str| Some(of(key)).filter(|x| !is_null(*x));
    if let Some(PositionSpec::Type(target)) = given("converter").map(position_spec) {
        let label = one_string(of("label")).unwrap_or_default();
        return ImplTypes::Converter { target, label };
    }
    if let Members::List(types) = members(of("types"), position_spec) {
        return ImplTypes::Given(types);
    }
    ImplTypes::Named {
        target: given("target").map(position_spec),
        targets: given("targets").map(|t| members(member(t, "list"), position_spec)),
    }
}

/// `observation -> ImplMethodSpec`: a method of an impl: `impl`, the function
/// (`observed_impl()`), and `return_type`, the IR that `impl_method()` holds.
fn impl_method(x: SEXP) -> std::result::Result<ImplMethodSpec, DeclError> {
    let return_type = member(x, "return_type");
    let read =
        |t| crate::irde::from_r(t).map_err(|e| DeclError::not_read_at("/methods", e.to_string()));
    Ok(ImplMethodSpec {
        function: impl_function(member(x, "impl")),
        return_type: (!is_null(return_type))
            .then(|| read(return_type))
            .transpose()?,
    })
}

/// `call -> ImplSpec, or refusal`: the call that `impl_call()` observes.
fn impl_spec(x: SEXP) -> std::result::Result<ImplSpec, DeclError> {
    let of = |key: &str| member(x, key);
    let given = |key: &str| Some(of(key)).filter(|x| !is_null(*x));
    let trait_name = one_string(of("trait_name")).unwrap_or_default();
    let methods = match members(of("methods"), impl_method) {
        Members::NotList => Members::NotList,
        Members::List(m) => Members::List(
            (m.into_iter())
                .map(|(n, m)| Ok((n, m?)))
                .collect::<std::result::Result<_, DeclError>>()?,
        ),
    };
    Ok(ImplSpec {
        trait_name: QualifiedName::parse(&trait_name)
            .map_err(|e| DeclError::not_read_at("/trait", e.to_string()))?,
        source: given("source").map(position_spec),
        types: impl_types(of("given")),
        methods,
        tag_value: given("tag_value").map(text_spec),
        mapped: names_of(of("mapped")),
        namespace: namespace_spec(of("namespace")),
    })
}

/// The S4 classes that the impl `key` names, the source of a conversion first,
/// each as the IR of its position, which R's `register_impl()` reads.
fn s4_classes(key: &ImplKey, arity: usize) -> impl Iterator<Item = &TypeRef> {
    let all: Vec<&TypeRef> = key.types().collect();
    let (dispatched, source) = all.split_at(arity.min(all.len()));
    let ordered: Vec<&TypeRef> = source.iter().chain(dispatched).copied().collect();
    ordered
        .into_iter()
        .filter(|t| matches!(t, TypeRef::HostClass { system, .. } if *system == ClassSystem::S4))
}

/// `observation -> ImplObserved`: what `impl_observer()` gives of an impl:
/// `held`, the functions of earlier calls by method; `class_methods`, by
/// method, whether the generic is one of S4 (`s4`), and the `package` of the
/// class's own method; and `undefined`, the first S4 class that its package
/// lacks.
fn impl_observed(x: SEXP) -> ImplObserved {
    let of = |key: &str| entries(member(x, key)).into_iter();
    let class_method = |x: SEXP| {
        if is_true(member(x, "s4")) {
            ClassMethod::S4Generic
        } else {
            let package = one_string(member(x, "package"));
            ClassMethod::Own { package }
        }
    };
    let undefined = member(x, "undefined");
    let text = |key: &str| one_string(member(undefined, key));
    ImplObserved {
        held: of("held").map(|(m, f)| (m, impl_function(f))).collect(),
        class_methods: (of("class_methods"))
            .map(|(m, x)| (m, class_method(x)))
            .collect(),
        undefined: text("class").zip(text("package")),
    }
}

/// `call -> what R binds`: declares the impl of a call of `impl()` or
/// `implement()` (`rtemis_r8::ir::build::impl_def()`) and registers it with the
/// claim of its namespace.
/// spec: R8/class-system#traits-equality-and-conformance-in-r
///
/// @param call List: The call, as `impl_call()` observes it.
/// @param observe Function: What `impl_observer()` gives, called once, after
///   the core accepts the impl's types.
/// @return List: `trait_name`; `key`, the text of the impl's key; `positions`,
///   the key of each of its dispatched positions; `namespace`;
///   `record`, the declaration record; `kept`, the methods whose functions R
///   holds from earlier calls; `adopted`, those that the class has;
///   `class_package`, the package that the impl states of that class, or
///   `NULL`;
///   `s4_classes`, the IR of each S4 class that it names; and `diagnostics`,
///   the record of each message that R signals once it has bound the impl; or
///   the `r8_refused` list of the refusal, or the condition that R raised in
///   `observe`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_new_impl(call: Robj, observe: Robj) -> extendr_api::Result<Robj> {
    let call = unsafe { call.get() };
    // The arguments as given, beside what R observes of them.
    let given = [member(call, "raw"), member(member(call, "given"), "raw")];
    let refused = |e: DeclError| Ok(refused_call("", &[e], &Raised::new(), &given));
    let spec = match impl_spec(call) {
        Ok(spec) => spec,
        Err(e) => return refused(e),
    };
    let snapshot = crate::declare::snapshot()?;
    let find = rtemis_r8::rules::TypeLookup::trait_of(&*snapshot, &spec.trait_name);
    let arity = find.map_or(1, |t| t.dispatch_arity());
    let package = spec.namespace.package.clone().unwrap_or_default();
    let namespace = spec.namespace.check();
    let mut raised: Option<extendr_api::Result<Robj>> = None;
    let built = impl_def(spec, &*snapshot, |key| {
        match observation(key, arity, &observe) {
            Ok(x) if !inherits(unsafe { x.get() }, "condition") => {
                impl_observed(unsafe { x.get() })
            }
            // R raises the condition in place of what the core builds.
            other => {
                raised = Some(other);
                ImplObserved::default()
            }
        }
    });
    if let Some(condition) = raised {
        return condition;
    }
    let (built, namespace) = match (built, namespace) {
        (Ok(built), Ok(namespace)) => (built, namespace),
        (Err(e), _) | (_, Err(e)) => return refused(e),
    };
    // An impl's declaration has one instruction.
    let [Instruction::BindMethods { kept, adopted }] = &built.instructions[..] else {
        unreachable!()
    };
    let key = ImplKey::from(&built.decl);
    let s4 = s4_classes(&key, arity).map(position_ir);
    let s4 = s4.collect::<extendr_api::Result<Vec<Robj>>>()?;
    let named = dispatch::positions(&built.decl, arity).into_iter();
    let positions: Vec<String> = named.map(position_text).collect();
    let said = built.diagnostics.iter();
    let said = said.map(|m| crate::diagnostic::record_r(&m.record(&rtemis_r8::problem::RSyntax)));
    let record = record::encode([(&namespace, DeclarationRef::Impl(&built.decl))]);
    let class_package = match &key.target {
        TypeRef::HostClass { package, .. } if !package.is_empty() => Some(package.to_string()),
        _ => None,
    };
    let bound = list!(
        trait_name = key.r#trait.to_string(),
        key = key.text(),
        positions = positions,
        namespace = namespace.to_string(),
        record = record.as_slice(),
        kept = kept.clone(),
        adopted = adopted.clone(),
        class_package = class_package,
        s4_classes = List::from_values(s4),
        diagnostics = List::from_values(said)
    );
    let refusal = crate::declare::declare_impl_for(&namespace, &package, built.decl, snapshot)?;
    if !is_null(unsafe { refusal.get() }) {
        return Ok(refusal);
    }
    Ok(bound.into())
}

/// `(key, dispatched positions, function) -> observation`: the call of
/// `impl_observer()`'s function for the impl `key`: the text of the key; the
/// class of the one dispatched position, where it is one of another class
/// system; and the S4 classes ([`s4_classes`]).
fn observation(key: &ImplKey, arity: usize, observe: &Robj) -> extendr_api::Result<Robj> {
    let class: Robj = match &key.target {
        TypeRef::HostClass { class, .. } if arity == 1 => class.as_str().into(),
        _ => ().into(),
    };
    let s4 = s4_classes(key, arity).map(position_ir);
    let s4 = s4.collect::<extendr_api::Result<Vec<Robj>>>()?;
    let args: [Robj; 3] = [key.text().into(), class, List::from_values(s4).into()];
    let c = call(
        unsafe { observe.get() },
        &args.each_ref().map(|a| unsafe { a.get() }),
    );
    let seen = try_eval(unsafe { c.get() }, unsafe { extendr_ffi::R_GlobalEnv });
    seen.ok_or(Error::EvalError(c))
}

extendr_module! {
    mod impls;
    fn r8_new_impl;
}
