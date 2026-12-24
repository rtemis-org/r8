//! The builder of an impl: the call that declares it, `impl()` or
//! `implement()` in R, to the declaration and what the host binds.
//! spec: R8/class-system#traits-equality-and-conformance-in-r

use super::function::{BuiltDeclaration, DeclarationDiagnostic, Instruction, NamespaceSpec};
use super::implement::check_table_method;
use super::member::Members;
use super::method::{ImplFunction, check_defaults, check_formals, formals_of};
use super::params::TextSpec;
use super::position::{PositionSpec, position, positions};
use super::refusal::{ArgumentRefusal, refused};
use crate::diagnostic::dispatch::position_text;
use crate::diagnostic::messages::declaration::{
    ConverterSourceInvalid, FromReserved, HostClassS4Unknown, HostMethodExists, HostMethodS4,
    ImplMethodMissing, ImplTargetForSeveral, ImplTargetInvalid, ImplTargetsForOne,
    ImplTargetsInvalid, MembersOwner, PrintImplemented, UnknownImplMethod,
};
use crate::diagnostic::messages::dispatch::TraitUnregistered;
use crate::ir::check::DeclError;
use crate::ir::decl::{ImplDef, ImplMethod, MethodDef, TraitDef, TypedImplMethod};
use crate::ir::{FieldType, ImplKey, TypeRef};
use crate::name::QualifiedName;
use crate::rules::TypeLookup;

/// The types that an impl is for, as the call that declares it gives them.
#[derive(Debug, Clone, PartialEq)]
pub enum ImplTypes {
    /// The arguments of a call of `impl()`, `None` for one not given.
    Named {
        /// The type, for a trait whose methods dispatch on one argument.
        target: Option<PositionSpec>,
        /// The types by the arguments that they stand for, for a trait whose
        /// methods dispatch on several.
        targets: Option<Members<PositionSpec>>,
    },
    /// The types of a call of `implement()` for a generic, each with the name
    /// of the argument that it stands for, `None` for one by position.
    Given(Vec<(Option<String>, PositionSpec)>),
    /// The type of the converter that a call of `implement()` gives a source.
    Converter {
        /// The type.
        target: QualifiedName,
        /// The converter, as the host names it in a message.
        label: String,
    },
}

/// A method that an impl gives.
#[derive(Debug, Clone, PartialEq)]
pub struct ImplMethodSpec {
    /// The function.
    pub function: ImplFunction,
    /// The method's own return type, which fits that of the trait's method.
    pub return_type: Option<FieldType>,
}

/// The call that declares an impl.
#[derive(Debug, Clone, PartialEq)]
pub struct ImplSpec {
    /// The trait.
    pub trait_name: QualifiedName,
    /// The source of a conversion, the type parameter of `R8::From`.
    pub source: Option<PositionSpec>,
    /// The types.
    pub types: ImplTypes,
    /// The methods. A call of `implement()` gives one.
    pub methods: Members<ImplMethodSpec>,
    /// The value of the trait's tag member that names the type.
    pub tag_value: Option<TextSpec>,
    /// The methods of the trait that map an existing generic of the host.
    pub mapped: Vec<String>,
    /// The namespace of the declaration.
    pub namespace: NamespaceSpec,
}

/// What a class of another class system has for a method that maps an existing
/// generic of the host.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ClassMethod {
    /// The generic is one of S4, for which an impl on a class declares no
    /// method.
    S4Generic,
    /// The class has a method of its own.
    Own {
        /// The package that defines the method, where one does.
        package: Option<String>,
    },
}

/// What a host observes of the impl that a call names.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct ImplObserved {
    /// The functions that earlier calls of `implement()` gave the impl in the
    /// same namespace, by method, which another call keeps; empty for a call
    /// of `impl()`, whose methods are the impl's.
    pub held: Vec<(String, ImplFunction)>,
    /// For an impl on one class of another class system, what the class has
    /// for each method that maps an existing generic, where it has any.
    pub class_methods: Vec<(String, ClassMethod)>,
    /// The first S4 class among the impl's types that its package, which is
    /// loaded, does not define, and the package.
    pub undefined: Option<(String, String)>,
}

/// `(call, registry, observation) -> declaration and instructions`: an impl's
/// declaration, or the first refusal, in the order of the parts: the
/// namespace, the trait, the source of a conversion, the types, the methods,
/// and the S4 classes.
///
/// `observe` gives what the host observes of the impl once its types are
/// known. `lookup` is a snapshot of the registry, which the call reads before
/// and after `observe`: `observe` declares nothing, and evaluates no code of
/// the caller, which could declare. It reads the host's own tables of
/// functions, generics, and classes.
///
/// The impl holds its own methods, those that the host holds from earlier
/// calls of `implement()`, and those that the class already has for an
/// existing generic: an impl leaves such a method out, since another would
/// replace it for every caller. Every other method of the trait has a default.
/// The registry checks the declaration as a whole.
/// spec: R8/class-system#traits-equality-and-conformance-in-r
pub fn impl_def(
    spec: ImplSpec,
    lookup: &dyn TypeLookup,
    observe: impl FnOnce(&ImplKey) -> ImplObserved,
) -> Result<BuiltDeclaration<ImplDef>, DeclError> {
    let refuse = |m: ArgumentRefusal| refused("", m);
    let namespace = spec.namespace.check()?;
    let name = spec.trait_name.to_string();
    let Some(tr) = lookup.trait_of(&spec.trait_name) else {
        let m = TraitUnregistered {
            own: namespace == spec.trait_name.namespace,
            trait_name: name,
            method: None,
        };
        return Err(refuse(m.into()));
    };
    let label = match &spec.types {
        ImplTypes::Converter { target, label } => {
            check_converter(&spec, target, label)?;
            Some(label.clone())
        }
        _ => None,
    };
    let of_generic = matches!(spec.types, ImplTypes::Given(_));
    let dispatch = dispatched(tr, spec.methods.names().next().filter(|_| of_generic));
    // The argument of the call that holds the types.
    let argument = match &spec.types {
        ImplTypes::Named { targets: None, .. } => Some("target"),
        ImplTypes::Named { .. } => Some("targets"),
        _ => None,
    };
    let from_call = |e: DeclError| {
        e.of_empty_class(|c| {
            c.argument = argument;
            c.implement = argument.is_none();
        })
    };
    let source = (spec.source.as_ref().map(position).transpose()).map_err(from_call)?;
    let types = given_types(spec.types, &dispatch, &name)?;
    let single = dispatch.len() == 1;
    let mut named = positions(&types, &dispatch, &name)
        .map_err(from_call)?
        .into_iter();
    let key = ImplKey {
        r#trait: spec.trait_name,
        target: named.next().unwrap_or(TypeRef::Any),
        type_args: named.chain(source.clone()).collect(),
    };
    let seen = observe(&key);

    let given = spec.methods.named("methods", MembersOwner::Impl, None)?;
    let earlier = lookup.impls_of(&key.r#trait).into_iter();
    let earlier = earlier.into_iter().find(|i| key.names(i));
    let mut methods: Vec<(String, ImplMethodSpec)> = (seen.held.into_iter())
        .filter(|(m, _)| given.iter().all(|(n, _)| n != m))
        .map(|(m, function)| {
            let own = earlier.and_then(|i| i.methods.iter().find(|h| h.name().as_str() == m));
            let return_type = own.and_then(ImplMethod::return_type).cloned();
            let method = ImplMethodSpec {
                function,
                return_type,
            };
            (m, method)
        })
        .collect();
    let kept: Vec<String> = methods.iter().map(|(m, _)| m.clone()).collect();
    // The position of the first method of this call.
    let own = methods.len();
    methods.extend(given);

    let of = |m: &str| tr.methods.iter().find(|d| d.name.as_str() == m);
    let unknown: Vec<String> = (methods.iter())
        .filter(|(m, _)| of(m).is_none())
        .map(|(m, _)| m.clone())
        .collect();
    if !unknown.is_empty() {
        return Err(refuse(UnknownImplMethod { unknown, name }.into()));
    }
    if let (Some(d), TypeRef::Named { name }) = (of("["), &key.target) {
        check_table_method(d.name.as_str(), name, lookup)?;
    }
    let adopted = match &key.target {
        TypeRef::HostClass { class, .. } if single => {
            adopted(class, seen.class_methods, &methods, &name).map_err(refuse)?
        }
        _ => Vec::new(),
    };
    for (i, (m, method)) in methods.iter().enumerate() {
        let Some(def) = of(m) else { continue };
        let refuse = |m: ArgumentRefusal| match i.checked_sub(own) {
            Some(i) => refused(format!("/methods/{i}"), m),
            None => refuse(m),
        };
        let label = match &label {
            Some(l) => l.clone(),
            None if tr.generic => m.clone(),
            None => format!("{name}@{m}"),
        };
        let params = formals_of(def);
        let formals: Vec<&str> = params.iter().map(|(n, _)| *n).collect();
        check_formals(&method.function, Some(&formals), &label).map_err(refuse)?;
        // The host calls the method of an existing generic, whose defaults are
        // the method's own.
        if !spec.mapped.contains(m) {
            check_defaults(&method.function, &params, &label).map_err(refuse)?;
        }
    }
    let given = |m: &str| methods.iter().any(|(n, _)| n == m) || adopted.iter().any(|a| a == m);
    let missing = (tr.methods.iter()).find(|d| !d.has_default_impl && !given(d.name.as_str()));
    if let Some(d) = missing {
        let m = ImplMethodMissing {
            name,
            type_name: types_text(&key, dispatch.len()),
            m: d.name.to_string(),
        };
        return Err(refuse(m.into()));
    }
    if let (Some(TypeRef::Named { name: s }), TypeRef::Named { name: t }) = (&source, &key.target)
        && s != t
        && lookup.is_subtype(s, t)
    {
        let m = FromReserved {
            source: s.to_string(),
            type_name: t.to_string(),
        };
        return Err(refuse(m.into()));
    }
    if let Some((x_class, package)) = seen.undefined {
        return Err(refuse(HostClassS4Unknown { package, x_class }.into()));
    }
    let tag_value = match spec.tag_value {
        None => None,
        Some(TextSpec::Text(t)) => Some(t),
        Some(_) => {
            let e = DeclError::not_read_at("/tag_value", "the tag value is one string");
            return Err(e);
        }
    };
    let own = methods
        .into_iter()
        .map(|(m, method)| (m, method.return_type));
    let all = own.chain(adopted.iter().map(|m| (m.clone(), None)));
    let methods = all.filter_map(|(m, return_type)| {
        let name = of(&m)?.name.clone();
        Some(match return_type {
            None => ImplMethod::Name(name),
            Some(return_type) => ImplMethod::Typed(TypedImplMethod { name, return_type }),
        })
    });
    let mut diagnostics = Vec::new();
    // A call that gives a method to R's `print()` states that `format()` and
    // `Display` keep their text; a call of `impl()` names the trait `Print`.
    if of_generic && key.r#trait.to_string() == "R8::Print" {
        let type_name = match &key.target {
            TypeRef::Named { name } => Some(name.to_string()),
            _ => None,
        };
        let m = PrintImplemented { type_name };
        diagnostics.push(DeclarationDiagnostic::PrintImplemented(m));
    }
    Ok(BuiltDeclaration {
        decl: ImplDef {
            methods: methods.collect(),
            r#trait: key.r#trait,
            type_args: key.type_args,
            target: key.target,
            tag_value,
        },
        instructions: vec![Instruction::BindMethods { kept, adopted }],
        diagnostics,
    })
}

/// The check of a call of `implement()` for a converter to `target`: its
/// source is an object that names a type or a class, and its function takes
/// the value to convert.
fn check_converter(spec: &ImplSpec, target: &QualifiedName, label: &str) -> Result<(), DeclError> {
    if matches!(spec.source, None | Some(PositionSpec::Other)) {
        let name = target.to_string();
        return Err(refused("", ConverterSourceInvalid { name }));
    }
    let Members::List(given) = &spec.methods else {
        return Ok(());
    };
    (given.iter()).enumerate().try_for_each(|(i, (_, m))| {
        check_formals(&m.function, Some(&["x"]), label)
            .map_err(|m| refused(format!("/methods/{i}"), m))
    })
}

/// `(trait, method) -> names`: the arguments on which the method `method` of
/// the trait dispatches, by default its first; those of a trait without
/// methods, whose impl names one type, are the one name `x`.
fn dispatched(tr: &TraitDef, method: Option<&str>) -> Vec<String> {
    let named = method.and_then(|m| tr.methods.iter().find(|d| d.name.as_str() == m));
    let name = |d: &MethodDef, i: usize| d.params[i].name().to_string();
    named.or(tr.methods.first()).map_or_else(
        || vec!["x".to_string()],
        |d| {
            let at = d.dispatch_positions().into_iter();
            at.map(|i| name(d, i)).collect()
        },
    )
}

/// `(types, dispatched arguments, trait) -> types by argument, or refusal`:
/// the types of an impl of the trait `name`, whose methods dispatch on
/// `dispatch`. A call of `impl()` gives `target` where they dispatch on one
/// argument, and `targets`, a list of types by their arguments, where they
/// dispatch on several.
fn given_types(
    types: ImplTypes,
    dispatch: &[String],
    name: &str,
) -> Result<Vec<(Option<String>, PositionSpec)>, DeclError> {
    let refuse = |m: ArgumentRefusal| refused("", m);
    let name = name.to_string();
    let (target, targets) = match types {
        ImplTypes::Given(types) => return Ok(types),
        ImplTypes::Converter { target, .. } => {
            return Ok(vec![(None, PositionSpec::Type(target))]);
        }
        ImplTypes::Named { target, targets } => (target, targets),
    };
    if let [argument] = dispatch {
        let dispatch = argument.clone();
        return match (target, targets) {
            (_, Some(_)) => Err(refuse(ImplTargetsForOne { name, dispatch }.into())),
            (None | Some(PositionSpec::Null | PositionSpec::Other), None) => {
                Err(refused("/target", ImplTargetInvalid { name }))
            }
            (Some(target), None) => Ok(vec![(None, target)]),
        };
    }
    let dispatch = dispatch.to_vec();
    if target.is_some() {
        return Err(refuse(ImplTargetForSeveral { name, dispatch }.into()));
    }
    match targets {
        Some(Members::List(t)) if !t.is_empty() && t.iter().all(|(n, _)| n.is_some()) => Ok(t),
        _ => Err(refused("/targets", ImplTargetsInvalid { name, dispatch })),
    }
}

/// `(class, its methods, given, trait) -> adopted methods, or refusal`: the
/// methods that an impl of the trait `name` takes from the class `class`,
/// which has them for an existing generic of the host. A method that the impl
/// gives beside the class's own is refused, as is an S4 generic.
fn adopted(
    class: &str,
    has: Vec<(String, ClassMethod)>,
    given: &[(String, ImplMethodSpec)],
    name: &str,
) -> Result<Vec<String>, ArgumentRefusal> {
    let mut out = Vec::new();
    for (method, own) in has {
        let name = name.to_string();
        match own {
            ClassMethod::S4Generic => return Err(HostMethodS4 { m: method, name }.into()),
            ClassMethod::Own { package } if given.iter().any(|(m, _)| *m == method) => {
                return Err(HostMethodExists {
                    class_name: class.to_string(),
                    method,
                    package,
                    trait_name: name,
                }
                .into());
            }
            ClassMethod::Own { .. } => out.push(method),
        }
    }
    Ok(out)
}

/// The types of the first `arity` positions of the impl `key` as a message
/// names them: a class of another class system in quotes, which no R8 type's
/// name holds.
fn types_text(key: &ImplKey, arity: usize) -> String {
    let all: Vec<String> = (key.types().take(arity)).map(position_text).collect();
    all.join(",")
}

#[cfg(test)]
mod tests {
    use super::super::trait_def::tests::{by, demo, names};
    use super::*;
    use crate::ir::ClassSystem;
    use crate::problem::RSyntax;
    use crate::rules::{DocumentSet, NoLookup};

    /// The namespace `demo`: `Model` of the methods `fit`, `size`, which maps an
    /// existing generic, and `show`, which has a default; `Join`, which
    /// dispatches on `x` and `y`; the generic `describe`; `Bracket`, which maps
    /// `[`; `Marker`, without methods; and R8's `From`.
    fn docs(impls: &str) -> DocumentSet {
        let demo = format!(
            r#"{{"$ir": 1, "namespace": "demo", "types": [
            {{"kind": "struct", "name": "Base", "version": 1,
              "fields": [{{"name": "a", "type": {{"kind": "double"}}}}]}},
            {{"kind": "struct", "name": "Sub", "version": 1, "extends": "demo::Base",
              "fields": [{{"name": "a", "type": {{"kind": "double"}}}}]}},
            {{"kind": "table", "name": "Arms", "version": 1,
              "columns": [{{"name": "id", "type": {{"kind": "integer"}}}}]}}],
            "traits": [
            {{"name": "Model", "methods": [
              {{"name": "fit", "params": ["x", {{"name": "n", "type": {{"kind": "integer"}}}}, "..."],
                "positional": 1}},
              {{"name": "size", "params": ["x", "..."]}},
              {{"name": "show", "params": ["x"], "has_default_impl": true}}]}},
            {{"name": "Join", "methods": [{{"name": "join", "params": [
              {{"name": "x", "dispatch": true}}, {{"name": "y", "dispatch": true}}]}}]}},
            {{"name": "describe", "generic": true,
              "methods": [{{"name": "describe", "params": ["x"]}}]}},
            {{"name": "Bracket", "methods": [{{"name": "[", "params": ["x", "..."]}}]}},
            {{"name": "Marker", "methods": []}}],
            "impls": [{impls}]}}"#
        );
        let r8 = r#"{"$ir": 1, "namespace": "R8", "traits": [{"name": "From",
            "extra_type_params": 1, "methods": [{"name": "from", "params": ["x"]}]},
            {"name": "Print", "methods": [{"name": "print", "params": ["x", "..."]}]}]}"#;
        DocumentSet::from_json(&[demo.as_str(), r8], &NoLookup).unwrap()
    }

    fn q(name: &str) -> QualifiedName {
        QualifiedName::parse(name).unwrap()
    }

    fn ty(name: &str) -> PositionSpec {
        PositionSpec::Type(q(&format!("demo::{name}")))
    }

    fn class(name: &str) -> PositionSpec {
        PositionSpec::Text(name.into())
    }

    fn method(formals: &str) -> ImplMethodSpec {
        ImplMethodSpec {
            function: by(formals).unwrap(),
            return_type: None,
        }
    }

    /// `methods = list(<name> = function(<formals>) ...)`.
    fn methods(all: &[(&str, &str)]) -> Members<ImplMethodSpec> {
        let named = |(n, f): &(&str, &str)| (Some(n.to_string()), method(f));
        Members::List(all.iter().map(named).collect())
    }

    /// `impl(<trait>, target = <target>, methods = <given>)` in the package
    /// `demo`.
    fn of(name: &str, target: PositionSpec, given: &[(&str, &str)]) -> ImplSpec {
        ImplSpec {
            trait_name: q(name),
            source: None,
            types: ImplTypes::Named {
                target: Some(target),
                targets: None,
            },
            methods: methods(given),
            tag_value: None,
            mapped: names(&["size", "["]),
            namespace: demo(),
        }
    }

    const FIT: (&str, &str) = ("fit", "x,...,n");
    const SIZE: (&str, &str) = ("size", "x,...,digits=2");

    /// The impl of `demo::Model` for the struct `demo::Base`.
    fn model() -> ImplSpec {
        of("demo::Model", ty("Base"), &[FIT, SIZE])
    }

    /// `implement(as_base, <source>) <- function(<formals>) ...` for a
    /// converter to `demo::Base`.
    fn conversion(source: PositionSpec, formals: &str) -> ImplSpec {
        ImplSpec {
            source: Some(source),
            types: ImplTypes::Converter {
                target: q("demo::Base"),
                label: "r8converter(Base)".into(),
            },
            ..of("R8::From", PositionSpec::Null, &[("from", formals)])
        }
    }

    /// `implement(describe, <types>) <- function(x) ...`.
    fn generic(types: Vec<(Option<String>, PositionSpec)>) -> ImplSpec {
        ImplSpec {
            types: ImplTypes::Given(types),
            ..of("demo::describe", PositionSpec::Null, &[("describe", "x")])
        }
    }

    fn built(spec: ImplSpec) -> Result<BuiltDeclaration<ImplDef>, DeclError> {
        impl_def(spec, &docs(""), |_| ImplObserved::default())
    }

    fn code(spec: ImplSpec) -> &'static str {
        let e = built(spec).unwrap_err();
        assert!(!e.message_in(&RSyntax).is_empty());
        e.code
    }

    fn defined(b: &BuiltDeclaration<ImplDef>) -> Vec<&str> {
        b.decl.methods.iter().map(|m| m.name().as_str()).collect()
    }

    fn bind(kept: &[&str], adopted: &[&str]) -> Vec<Instruction> {
        vec![Instruction::BindMethods {
            kept: names(kept),
            adopted: names(adopted),
        }]
    }

    #[test]
    fn an_impl_holds_its_trait_its_type_and_its_methods() {
        let mut s = model();
        s.tag_value = Some(TextSpec::Text("base".into()));
        let double = FieldType::Double(crate::ir::DoubleType::default());
        if let Members::List(m) = &mut s.methods {
            m[0].1.return_type = Some(double.clone());
        }
        let b = built(s).unwrap();
        let named = |n: &str| TypeRef::Named { name: q(n) };
        assert_eq!(b.decl.r#trait, q("demo::Model"));
        assert_eq!(b.decl.target, named("demo::Base"));
        assert!(b.decl.type_args.is_empty());
        assert_eq!(b.decl.tag_value.as_deref(), Some("base"));
        assert_eq!(defined(&b), ["fit", "size"]);
        assert_eq!(b.decl.methods[0].return_type(), Some(&double));
        assert_eq!(b.decl.methods[1].return_type(), None);
        assert_eq!(b.instructions, bind(&[], &[]));
        // A trait without methods names one type.
        let b = built(of("demo::Marker", ty("Base"), &[])).unwrap();
        assert!(b.decl.methods.is_empty());
    }

    #[test]
    fn the_types_follow_the_arguments_that_the_method_dispatches_on() {
        let join = |targets: &[(&str, &str)]| ImplSpec {
            types: ImplTypes::Named {
                target: None,
                targets: Some(Members::List(
                    (targets.iter())
                        .map(|(n, t)| (Some(n.to_string()), ty(t)))
                        .collect(),
                )),
            },
            ..of("demo::Join", PositionSpec::Null, &[("join", "x,y")])
        };
        let named = |n: &str| TypeRef::Named { name: q(n) };
        let b = built(join(&[("y", "Sub"), ("x", "Base")])).unwrap();
        assert_eq!(b.decl.target, named("demo::Base"));
        assert_eq!(b.decl.type_args, [named("demo::Sub")]);
        let b = built(join(&[("y", "Sub")])).unwrap();
        assert_eq!(b.decl.target, TypeRef::Any);
        let b = built(generic(vec![(Some("x".into()), ty("Sub"))])).unwrap();
        assert_eq!(b.decl.target, named("demo::Sub"));
        assert_eq!(code(join(&[])), "impl_targets_invalid");
        assert_eq!(code(join(&[("z", "Sub")])), "impl_argument_not_dispatched");
    }

    /// `implement(print, Base)` states what else keeps its own text, and
    /// `impl(Print, target = Base)` and another generic state nothing.
    #[test]
    fn a_method_of_print_has_a_message() {
        let print = |types: ImplTypes| {
            let spec = of("R8::Print", PositionSpec::Null, &[("print", "x,...")]);
            built(ImplSpec { types, ..spec }).unwrap().diagnostics
        };
        let said = print(ImplTypes::Given(vec![(None, ty("Base"))]));
        let [m] = &said[..] else { panic!("{said:?}") };
        let d = m.record(&RSyntax);
        assert_eq!(d.code, "print_implemented");
        assert_eq!(d.function.as_deref(), Some("R8::implement"));
        assert!(
            d.headline.contains("implement(print, Base)"),
            "{}",
            d.headline
        );
        let named = ImplTypes::Named {
            target: Some(ty("Base")),
            targets: None,
        };
        assert!(print(named).is_empty());
        let other = built(generic(vec![(None, ty("Base"))])).unwrap();
        assert!(other.diagnostics.is_empty());
    }

    #[test]
    fn a_conversion_holds_its_source_after_its_target() {
        let of_class = TypeRef::HostClass {
            host: "r".into(),
            package: String::new(),
            class: "lm".into(),
            system: ClassSystem::S3,
        };
        let b = built(conversion(class("lm"), "x")).unwrap();
        assert_eq!(b.decl.r#trait, q("R8::From"));
        assert_eq!(b.decl.target.to_string(), "demo::Base");
        assert_eq!(b.decl.type_args, [of_class]);
        for (source, formals, refused) in [
            (PositionSpec::Other, "y", "converter_source_invalid"),
            (class("ANY"), "y", "method_formals"),
            (class("ANY"), "x", "host_class_any"),
            (class("lm"), "x=1", "method_default"),
            (class("lm"), "x,verbosity=1", "method_formals"),
            // `r8convert()` upcasts a value of a type that extends the target.
            (ty("Sub"), "x", "from_reserved"),
        ] {
            assert_eq!(code(conversion(source, formals)), refused);
        }
        assert!(built(conversion(ty("Arms"), "x")).is_ok());
        let e = built(conversion(class("lm"), "x=1")).unwrap_err();
        let text = e.message_in(&RSyntax);
        assert!(text.contains("r8converter(Base)"), "{text}");
    }

    type Case = (fn(&mut ImplSpec), &'static str);

    fn one(s: &mut ImplSpec, name: &str, formals: &str) {
        s.methods = methods(&[(name, formals), SIZE]);
    }

    fn targets(s: &mut ImplSpec, target: Option<PositionSpec>) {
        let targets = None;
        s.types = ImplTypes::Named { target, targets };
    }

    /// Each call that is refused, in the order of the checks.
    const REFUSED: [Case; 15] = [
        (
            |s| s.namespace.owner = Some("other".into()),
            "namespace_owned",
        ),
        (|s| s.trait_name = q("demo::Absent"), "trait_unregistered"),
        (
            |s| {
                s.types = ImplTypes::Named {
                    target: None,
                    targets: Some(Members::NotList),
                }
            },
            "impl_targets_for_one",
        ),
        (|s| targets(s, None), "impl_target_invalid"),
        (
            |s| targets(s, Some(PositionSpec::Other)),
            "impl_target_invalid",
        ),
        (|s| targets(s, Some(class("ANY"))), "host_class_any"),
        (|s| s.methods = Members::NotList, "members_not_list"),
        (|s| one(s, "", "x"), "members_unnamed"),
        (|s| one(s, "size", "x,..."), "members_named_twice"),
        (|s| one(s, "sit", "x"), "unknown_impl_method"),
        (|s| one(s, "fit", "x,n,..."), "method_formals"),
        (|s| one(s, "fit", "x,...,n=1L"), "method_default"),
        (
            |s| one(s, "fit", "x,...,n,verbosity=1L"),
            "method_verbosity",
        ),
        (|s| s.methods = methods(&[SIZE]), "impl_method_missing"),
        (
            |s| s.tag_value = Some(TextSpec::Other),
            "declaration_not_read",
        ),
    ];

    #[test]
    fn the_first_refused_part_gives_the_refusal() {
        for (i, (first, refused)) in REFUSED.iter().enumerate() {
            let mut s = model();
            first(&mut s);
            assert_eq!(code(s), *refused);
            for (second, other) in &REFUSED[i + 1..] {
                let mut s = model();
                second(&mut s);
                first(&mut s);
                assert_eq!(code(s), *refused, "before {other}");
            }
        }
    }

    /// The empty text names no class, and its refusal names the argument that
    /// holds it, at the argument's path.
    #[test]
    fn an_empty_text_is_refused_by_the_argument_that_holds_it() {
        let types = Members::List(vec![(Some("y".into()), class(""))]);
        let several = ImplSpec {
            types: ImplTypes::Named {
                target: None,
                targets: Some(types),
            },
            ..of("demo::Join", PositionSpec::Null, &[("join", "x,y")])
        };
        for (s, subject, path) in [
            (of("demo::Model", class(""), &[FIT]), "`target`", "/target"),
            (several, "`targets$y`", "/targets/y"),
            (
                generic(vec![(None, class(""))]),
                "The type given to implement()",
                "",
            ),
        ] {
            let e = built(s).unwrap_err();
            assert_eq!((e.code, &*e.path), ("host_class_class_invalid", path));
            assert_eq!(
                e.message_in(&RSyntax),
                format!(
                    "{subject} must be one R8 type or a class, such as \"data.frame\", not the text \"\"."
                )
            );
        }
    }

    #[test]
    fn a_trait_of_several_arguments_takes_targets() {
        let s = of("demo::Join", ty("Base"), &[("join", "x,y")]);
        assert_eq!(code(s.clone()), "impl_target_for_several");
        let unnamed = Members::List(vec![(None, ty("Base"))]);
        for targets in [None, Some(Members::NotList), Some(unnamed)] {
            let types = ImplTypes::Named {
                target: None,
                targets,
            };
            let s = ImplSpec { types, ..s.clone() };
            assert_eq!(code(s), "impl_targets_invalid");
        }
    }

    #[test]
    fn an_unregistered_trait_is_loaded_or_declared() {
        let suggested = |trait_name: &str| {
            let e = built(ImplSpec {
                trait_name: q(trait_name),
                ..model()
            });
            let record = e.unwrap_err().own_record(&RSyntax).unwrap();
            record.suggestions[0].text(&RSyntax)
        };
        assert_eq!(
            suggested("other::Absent"),
            "load the package that declares it"
        );
        assert_eq!(
            suggested("demo::Absent"),
            "new_trait(\"Absent\", methods = ...) declares it"
        );
    }

    #[test]
    fn a_table_type_takes_no_method_of_the_bracket() {
        let of = |t: &str| of("demo::Bracket", ty(t), &[("[", "x,...")]);
        assert_eq!(code(of("Arms")), "table_method_reserved");
        assert!(built(of("Base")).is_ok());
    }

    /// The impl that `implement()` completes method by method: the functions
    /// held, and the return types that the registry holds of them.
    #[test]
    fn a_call_of_implement_keeps_the_methods_of_the_earlier_ones() {
        let earlier = r#"{"trait": "demo::Model", "target": {"kind": "named", "name": "demo::Base"},
            "methods": [{"name": "fit", "return_type": {"kind": "double"}}, "size"]}"#;
        let docs = docs(earlier);
        let call = |held: &[(&str, &str)]| {
            let mut s = of("demo::Model", PositionSpec::Null, &[SIZE]);
            s.types = ImplTypes::Given(vec![(None, ty("Base"))]);
            let held = held.iter();
            let held = held.map(|(m, f)| (m.to_string(), by(f).unwrap()));
            let held = held.collect();
            impl_def(s, &docs, |key| {
                assert_eq!(key.target.to_string(), "demo::Base");
                ImplObserved {
                    held,
                    ..Default::default()
                }
            })
        };
        let b = call(&[FIT, SIZE]).unwrap();
        assert_eq!(defined(&b), ["fit", "size"]);
        assert!(b.decl.methods[0].return_type().is_some());
        assert_eq!(b.instructions, bind(&["fit"], &[]));
        // The host holds no function of a compiled impl.
        assert_eq!(call(&[]).unwrap_err().code, "impl_method_missing");
        // The trait has other parameters since the earlier call.
        let e = call(&[("fit", "x")]).unwrap_err();
        assert_eq!(e.code, "method_formals");
    }

    #[test]
    fn an_impl_leaves_a_method_that_its_class_has() {
        let own = || ClassMethod::Own {
            package: Some("stats".into()),
        };
        let call = |target: PositionSpec, given: &[(&str, &str)], has: ClassMethod| {
            impl_def(of("demo::Model", target, given), &docs(""), |_| {
                ImplObserved {
                    class_methods: vec![("size".into(), has)],
                    ..Default::default()
                }
            })
        };
        let b = call(class("lm"), &[FIT], own()).unwrap();
        assert_eq!(defined(&b), ["fit", "size"]);
        assert_eq!(b.instructions, bind(&[], &["size"]));
        let code = |r: Result<_, DeclError>| r.map(|_| ()).unwrap_err().code;
        let given = call(class("lm"), &[FIT, SIZE], own());
        assert_eq!(code(given), "host_method_exists");
        let s4 = call(class("lm"), &[FIT], ClassMethod::S4Generic);
        assert_eq!(code(s4), "host_method_s4");
        // An R8 type has no method outside R8.
        let missing = call(ty("Base"), &[FIT], own());
        assert_eq!(code(missing), "impl_method_missing");
    }

    #[test]
    fn a_class_is_quoted_among_the_types_of_an_impl() {
        let e = built(of("demo::Model", class("lm"), &[FIT])).unwrap_err();
        let text = e.message_in(&RSyntax);
        assert!(text.contains(r#"for `"lm"` leaves out `size`"#), "{text}");
    }

    #[test]
    fn an_s4_class_that_its_package_does_not_define_is_refused_last() {
        let s4 = PositionSpec::S4 {
            class: "Fit".into(),
            package: "stats4".into(),
            old_class: false,
        };
        let call = |given: &[(&str, &str)]| {
            impl_def(of("demo::Model", s4.clone(), given), &docs(""), |_| {
                ImplObserved {
                    undefined: Some(("Fit".into(), "stats4".into())),
                    ..Default::default()
                }
            })
        };
        let code = |r: Result<_, DeclError>| r.map(|_| ()).unwrap_err().code;
        assert_eq!(code(call(&[FIT, SIZE])), "host_class_s4_unknown");
        assert_eq!(code(call(&[FIT])), "impl_method_missing");
    }
}
