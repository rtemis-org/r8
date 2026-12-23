//! The builder of a generic: the call that declares it, as a host captured it,
//! to the declaration of its trait, whose one method it is.
//! spec: R8/class-system#generics-and-methods-in-r

use super::function::{BuiltDeclaration, Instruction, NamespaceSpec};
use super::generic::{RFunctionKind, reserved_method};
use super::method::{MethodSpec, check, dispatched, method_def};
use super::params::Observed;
use super::refusal::{ArgumentRefusal, refused};
use super::trait_def::{ExistingFunction, held_by_generic};
use crate::access::Access;
use crate::diagnostic::messages::GivenName;
use crate::diagnostic::messages::declaration::{
    BaseMasked, GenericExists, GenericNameInvalid, GenericNameReserved, GenericNameTaken,
    ReplacementGenericParams,
};
use crate::ir::check::DeclError;
use crate::ir::decl::TraitDef;
use crate::name::{MethodName, Name, QualifiedName};
use crate::rules::TypeLookup;

/// The call that declares a generic; `V` is the host's value of a constant
/// default ([`Access`]).
#[derive(Debug, Clone, PartialEq)]
pub struct GenericSpec<'p, V> {
    /// The generic's name, where the call gives one string: `f`, or `f<-` for
    /// a replacement generic.
    pub name: Option<String>,
    /// The namespace of the declaration.
    pub namespace: NamespaceSpec,
    /// The generic's method: its parameters, description, dispatch, return
    /// type, and rules. A generic has no default implementation.
    pub method: MethodSpec<'p, V>,
    /// The function that has the generic's name in the packages that the host
    /// searches, as [`super::TraitMethodSpec::existing`] holds it.
    pub existing: Option<ExistingFunction>,
    /// As [`super::TraitMethodSpec::masked`].
    pub masked: Option<String>,
}

/// `(name, namespace, registry) -> qualified name and method`: the name of the
/// trait of the generic that a call declares and that of its method, or the
/// refusal of the first: a text that is no name, a name that R8 holds, a
/// namespace that the code does not declare into, and another generic, or a
/// trait, that holds the name of the generic's trait. The trait of
/// `f` is `f`, and that of a replacement generic `f<-` is `with_f`, the
/// method's identifier in the hosts other than R. A host checks these before it
/// evaluates the parameters, as [`super::check_trait()`] states.
/// spec: R8/class-system#generics-and-methods-in-r
pub fn check_generic(
    name: Option<&str>,
    namespace: &NamespaceSpec,
    lookup: &dyn TypeLookup,
) -> Result<(QualifiedName, MethodName), DeclError> {
    let base = name.map(|n| n.strip_suffix("<-").unwrap_or(n));
    let (Some(name), Some(Ok(_))) = (name, base.map(Name::new)) else {
        let base = GivenName(base.map(str::to_string));
        return Err(refused("/name", GenericNameInvalid { base }));
    };
    let of_name = |e| DeclError::of_name("/name", e);
    let method = MethodName::new(name).map_err(of_name)?;
    if reserved_method(name) == Some(None) {
        let name = name.to_string();
        return Err(refused("/name", GenericNameReserved { name }));
    }
    let qname = QualifiedName {
        namespace: namespace.check()?,
        name: Name::new(method.host_identifier()).map_err(of_name)?,
    };
    held_by_generic(&qname, Some(&method), lookup)?;
    Ok((qname, method))
}

/// `(call, host, registry) -> declaration and instruction`: the declaration of
/// a generic's trait, or each refusal of the first part that has one, in the
/// order of the parts: the name and the namespace ([`check_generic()`]), the
/// call's arguments ([`super::check_method`]), the last parameter of a
/// replacement generic, a name that a package holds, the arguments
/// dispatched on, a masked function, and the types of the parameters. The
/// registry checks the declaration as a whole.
/// spec: R8/class-system#generics-and-methods-in-r
pub fn generic_def<'a, V: Access<'a>>(
    spec: GenericSpec<'_, V>,
    observed: Observed,
    lookup: &dyn TypeLookup,
) -> Result<BuiltDeclaration<TraitDef>, Vec<DeclError>> {
    let at = |path: &'static str| move |m: ArgumentRefusal| vec![refused(path, m)];
    let (qname, method) =
        check_generic(spec.name.as_deref(), &spec.namespace, lookup).map_err(|e| vec![e])?;
    let name = method.to_string();
    let params = check(&spec.method, "generic", observed)?;
    let names = params.names();
    let replacement = method.is_replacement();
    if replacement && (names.len() < 2 || names.last() != Some(&"value")) {
        return Err(at("/params")(ReplacementGenericParams { name }.into()));
    }
    if let Some(ExistingFunction { package, function }) = spec.existing {
        return Err(at("/name")(match function.kind {
            RFunctionKind::S3 { .. } => GenericExists {
                name,
                package,
                formals: function.formals.unwrap_or_default(),
            }
            .into(),
            _ => GenericNameTaken { name, package }.into(),
        }));
    }
    let dispatch =
        dispatched(&spec.method.dispatch, &names, &name, replacement).map_err(at("/dispatch"))?;
    if let Some(n) = spec.masked {
        let (method, typed) = (name, false);
        return Err(at("")(BaseMasked { n, method, typed }.into()));
    }
    let closed = params.closed();
    let path = "/methods/0";
    let method = method_def(
        method,
        spec.method,
        params,
        &dispatch,
        path,
        observed,
        lookup,
    )?;
    Ok(BuiltDeclaration {
        decl: TraitDef {
            name: qname.name,
            description: method.description.clone(),
            methods: vec![method],
            required_fields: Vec::new(),
            supertraits: Vec::new(),
            tag: None,
            generic: true,
            extra_type_params: 0,
        },
        instructions: vec![Instruction::BindGeneric { dispatch, closed }],
        diagnostics: Vec::new(),
    })
}

#[cfg(test)]
mod tests {
    use super::super::function::tests::{double, params};
    use super::super::trait_def::tests::{
        Case, Method, V, bare, demo, existing, method, names, on, s3, s4,
    };
    use super::*;
    use crate::ir::build::{DispatchSpec, MethodParams, ReturnSpec, TextSpec, TypeSpec};
    use crate::problem::RSyntax;
    use crate::rules::{DocumentSet, NoLookup};

    type Spec = GenericSpec<'static, V>;

    /// `describe <- generic("describe", params(x, y))` in the package `demo`.
    fn describe() -> Spec {
        GenericSpec {
            name: Some("describe".into()),
            namespace: demo(),
            method: method([bare("x"), bare("y")]),
            existing: None,
            masked: None,
        }
    }

    fn setter(m: Method) -> Spec {
        GenericSpec {
            name: Some("level<-".into()),
            method: m,
            ..describe()
        }
    }

    fn refusal(s: Spec, lookup: &dyn TypeLookup) -> (&'static str, String) {
        let e = generic_def(s, Observed::R, lookup).unwrap_err();
        assert_eq!(e.len(), 1);
        assert!(!e[0].message_in(&RSyntax).is_empty());
        (e[0].code, e[0].path.clone())
    }

    /// Each part of the call that is refused, in the order of the parts, with
    /// the code and the path of its refusal.
    const REFUSED: [Case<Spec>; 14] = [
        (|s| s.name = None, "generic_name_invalid", "/name"),
        (
            |s| s.name = Some("a.b".into()),
            "generic_name_invalid",
            "/name",
        ),
        (
            |s| s.name = Some("<-".into()),
            "generic_name_invalid",
            "/name",
        ),
        (
            |s| s.name = Some("levels<-".into()),
            "generic_name_reserved",
            "/name",
        ),
        (
            |s| s.namespace.owner = Some("other".into()),
            "namespace_owned",
            "",
        ),
        (
            |s| s.method.params = MethodParams::Other { names: Vec::new() },
            "params_invalid",
            "/params",
        ),
        (
            |s| s.method.description = TextSpec::Other,
            "description_invalid",
            "/description",
        ),
        (
            |s| s.method.return_type = Some(ReturnSpec::Type(TypeSpec::Other)),
            "return_type_invalid",
            "/return_type",
        ),
        (
            |s| s.name = Some("level<-".into()),
            "replacement_generic_params",
            "/params",
        ),
        (
            |s| s.existing = existing(s3(), Some(&["x"])),
            "generic_exists",
            "/name",
        ),
        (
            |s| s.existing = existing(s4(true), None),
            "generic_name_taken",
            "/name",
        ),
        (
            |s| s.method.dispatch = DispatchSpec::Other,
            "dispatch_invalid",
            "/dispatch",
        ),
        (|s| s.masked = Some("if".into()), "base_masked", ""),
        (
            |s| s.method.return_type = Some(ReturnSpec::Type(TypeSpec::Unread)),
            "return_type_invalid",
            "/methods/0/return_type",
        ),
    ];

    #[test]
    fn each_part_of_the_call_is_refused_under_its_code() {
        for (change, code, path) in REFUSED {
            let mut s = describe();
            change(&mut s);
            assert_eq!(refusal(s, &NoLookup), (code, path.into()));
        }
    }

    #[test]
    fn the_first_refused_part_gives_the_refusal() {
        for (i, (first, code, _)) in REFUSED.iter().enumerate() {
            for (second, other, _) in &REFUSED[i + 1..] {
                let mut s = describe();
                second(&mut s);
                first(&mut s);
                assert_eq!(refusal(s, &NoLookup).0, *code, "before {other}");
            }
        }
    }

    #[test]
    fn a_call_declares_the_trait_of_its_one_method() {
        let mut s = describe();
        s.method.description = TextSpec::Text("Describes.".into());
        s.method.dispatch = on(&["y", "x"]);
        let b = generic_def(s, Observed::R, &NoLookup).unwrap();
        let bind = Instruction::BindGeneric {
            dispatch: names(&["x", "y"]),
            closed: false,
        };
        assert_eq!(b.instructions, [bind]);
        assert!(b.decl.generic);
        let m = &b.decl.methods[0];
        assert_eq!(
            (b.decl.name.as_str(), m.name.as_str()),
            ("describe", "describe")
        );
        assert_eq!(b.decl.description, "Describes.");
        assert_eq!(m.description, "Describes.");
        assert_eq!(m.dispatch_positions(), [0, 1]);
        let registry = crate::registry::Registry::new();
        let ns = Name::new("demo").unwrap();
        let out = registry.declare_trait_for(&ns, "demo", b.decl).unwrap();
        assert!(out.changed, "{:?}", out.problems);
    }

    #[test]
    fn a_replacement_generic_takes_the_trait_of_its_identifier() {
        let s = || setter(method([bare("x"), bare("value")]));
        let b = generic_def(s(), Observed::R, &NoLookup).unwrap();
        assert_eq!(b.decl.name.as_str(), "with_level");
        // `value` is the argument of the assignment, on which none dispatches.
        let mut on_value = s();
        on_value.method.dispatch = on(&["value"]);
        assert_eq!(refusal(on_value, &NoLookup).0, "dispatch_name_reserved");
        // The generic declared again keeps its trait, and another generic of
        // the same trait is refused.
        let doc = r#"{"$ir": 1, "namespace": "demo", "traits": [{"name": "with_level",
            "generic": true, "methods": [{"name": "level<-", "params": ["x", "value"]}]}]}"#;
        let docs = DocumentSet::from_json(&[doc], &NoLookup).unwrap();
        assert!(generic_def(s(), Observed::R, &docs).is_ok());
        let mut other = describe();
        other.name = Some("with_level".into());
        assert_eq!(
            refusal(other, &docs),
            ("generic_trait_taken", "/name".into())
        );
    }

    /// Another thread can declare between a builder's check and the registry's
    /// call, so the registry checks the name again under its lock.
    #[test]
    fn the_registry_refuses_a_trait_whose_name_another_generic_holds() {
        let registry = crate::registry::Registry::new();
        let ns = Name::new("demo").unwrap();
        let code = |s: Spec, generic: bool| {
            let mut def = generic_def(s, Observed::R, &NoLookup).unwrap().decl;
            def.generic = generic;
            let out = registry.declare_trait_for(&ns, "demo", def).unwrap();
            let refusal = out.refusal(&RSyntax)?;
            Some((refusal.code, refusal.headline))
        };
        let named = || GenericSpec {
            name: Some("with_level".into()),
            ..describe()
        };
        let level = setter(method([bare("x"), bare("value")]));
        assert_eq!(code(level, true), None);
        let held = code(named(), false);
        assert_eq!(held.unwrap().0, "trait_name_taken");
        let held = code(named(), true);
        assert_eq!(held.unwrap().0, "generic_trait_taken");
        // Nor does a replacement generic take the name of a trait.
        let mut other = named();
        other.name = Some("with_size".into());
        assert_eq!(code(other, false), None);
        let size = GenericSpec {
            name: Some("size<-".into()),
            ..setter(method([bare("x"), bare("value")]))
        };
        let (held, text) = code(size, true).unwrap();
        assert_eq!(held, "generic_trait_taken");
        assert!(
            text.contains("The trait `demo::with_size` is declared"),
            "{text}"
        );
    }

    #[test]
    fn a_generic_types_its_arguments_and_its_value() {
        use super::super::function::tests::typed;
        let mut s = describe();
        s.method.params = MethodParams::Params(params([bare("x"), typed("n", None)]));
        s.method.return_type = Some(ReturnSpec::Type(double()));
        let m = generic_def(s, Observed::R, &NoLookup)
            .unwrap()
            .decl
            .methods
            .remove(0);
        assert_eq!(m.param_names().collect::<Vec<_>>(), names(&["x", "n"]));
        assert!(m.params[1].ty().is_some() && m.return_type.is_some());
    }
}
