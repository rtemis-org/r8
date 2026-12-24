//! The builder of a trait: the call that declares it, as a host captured it,
//! to the declaration and what the host binds for each method.
//! spec: R8/class-system#traits-equality-and-conformance-in-r

use super::function::{BuiltDeclaration, Instruction, NamespaceSpec};
use super::generic::{RFunction, RFunctionKind, reserved_method};
use super::member::Members;
use super::method::{
    Checked, MethodSpec, check, check_defaults, dispatched, formals_fit, method_def,
};
use super::params::{Observed, TextSpec};
use super::refusal::{ArgumentRefusal, refused};
use crate::access::Access;
use crate::diagnostic::messages::GivenName;
use crate::diagnostic::messages::declaration::{
    BaseMasked, DescriptionInvalid, GenericTraitTaken, MembersOwner, MethodNameReserved,
    MethodNameTaken, MethodNotTraitMethod, S3MethodBoundary, S3MethodDispatch, S3MethodFormals,
    S3MethodTyped, TraitGenericS4, TraitNameInvalid, TraitNameTaken,
};
use crate::ir::check::DeclError;
use crate::ir::decl::{FieldDef, MethodDef, RequiredField, TraitDef};
use crate::name::{MethodName, Name, QualifiedName};
use crate::rules::TypeLookup;

/// The call that declares a trait; `V` is the host's value of a constant
/// default ([`Access`]).
#[derive(Debug, Clone, PartialEq)]
pub struct TraitSpec<'p, V> {
    /// The trait's name, where the call gives one string.
    pub name: Option<String>,
    /// The namespace of the declaration.
    pub namespace: NamespaceSpec,
    /// What the trait describes.
    pub description: TextSpec,
    /// The methods.
    pub methods: Members<TraitMethodSpec<'p, V>>,
    /// The fields that every implementing struct has, or the problem of each
    /// that does not read, at its path in the declaration.
    pub required_fields: Members<Result<FieldDef, DeclError>>,
    /// The member that names an implementor in JSON.
    pub tag: Option<TextSpec>,
}

/// One method of a trait, with what the host observes of its name.
#[derive(Debug, Clone, PartialEq)]
pub struct TraitMethodSpec<'p, V> {
    /// The call of `trait_method()`; `None` for another object.
    pub method: Option<MethodSpec<'p, V>>,
    /// The function that has the method's name in the packages that the host
    /// searches: those of R itself and the imports of the declaring package.
    pub existing: Option<ExistingFunction>,
    /// A function of the host that the body of a generic calls, and that
    /// another function masks where the parameters are declared.
    pub masked: Option<String>,
}

/// A function that a package exports under a method's name.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExistingFunction {
    /// The package.
    pub package: String,
    /// What the host observes of the function.
    pub function: RFunction,
}

/// `(name, method, registry) -> nothing, or refusal`: the check that no other
/// generic's trait holds the name of a trait, or of the trait of the generic
/// `method`, and that no trait holds the name of a replacement generic's: the
/// trait of `f<-` is `with_f`, a name that its call does not state.
/// spec: R8/class-system#generics-and-methods-in-r
pub(crate) fn held_by_generic(
    qname: &QualifiedName,
    method: Option<&MethodName>,
    lookup: &dyn TypeLookup,
) -> Result<(), DeclError> {
    let Some(held) = lookup.trait_of(qname) else {
        return Ok(());
    };
    let held = (held.methods.first().filter(|_| held.generic)).map(|m| &m.name);
    let refusal: ArgumentRefusal = match (method, held) {
        (None, Some(held)) if held.is_replacement() => TraitNameTaken {
            namespace: qname.namespace.to_string(),
            name: qname.name.to_string(),
            held_method: held.to_string(),
        }
        .into(),
        (Some(m), held) if held.map_or(m.is_replacement(), |h| h != m) => GenericTraitTaken {
            method: m.to_string(),
            other: held.map(ToString::to_string),
            qname: qname.to_string(),
        }
        .into(),
        _ => return Ok(()),
    };
    Err(refused("/name", refusal))
}

/// `(name, namespace, registry) -> qualified name`: the name of the trait that
/// a call declares, or its refusal: a text that is no name, a namespace that
/// the code does not declare into, and the name of a replacement generic's
/// trait. A host checks these before it evaluates the methods, whose types a
/// refused trait leaves unregistered.
/// spec: R8/class-system#traits-equality-and-conformance-in-r
pub fn check_trait(
    name: Option<&str>,
    namespace: &NamespaceSpec,
    lookup: &dyn TypeLookup,
) -> Result<QualifiedName, DeclError> {
    let Some(Ok(own)) = name.map(Name::new) else {
        let name = GivenName(name.map(str::to_string));
        return Err(refused("/name", TraitNameInvalid { name }));
    };
    let qname = QualifiedName {
        namespace: namespace.check()?,
        name: own,
    };
    held_by_generic(&qname, None, lookup)?;
    Ok(qname)
}

/// `(call, host, registry) -> declaration and instructions`: a trait's
/// declaration, or each refusal of the first part that has one, in the order
/// of the parts: the name and the namespace ([`check_trait()`]), a method's
/// name that R8 holds, the description, the methods, the required fields, and
/// the tag. The standard trait that R8 holds a name for declares it. A method
/// whose name is an existing S3 generic's maps to that generic. The registry
/// checks the declaration as a whole.
/// spec: R8/class-system#traits-equality-and-conformance-in-r
pub fn trait_def<'a, V: Access<'a>>(
    spec: TraitSpec<'_, V>,
    observed: Observed,
    lookup: &dyn TypeLookup,
) -> Result<BuiltDeclaration<TraitDef>, Vec<DeclError>> {
    let at = |path: &'static str| move |m: ArgumentRefusal| vec![refused(path, m)];
    let qname = check_trait(spec.name.as_deref(), &spec.namespace, lookup).map_err(|e| vec![e])?;
    let owner = qname.to_string();
    let held = |n| reserved_method(n).filter(|t| *t != Some(&*owner));
    if let Some((reserved, holder)) = (spec.methods.names()).find_map(|n| Some((n, held(n)?))) {
        let m = MethodNameReserved {
            reserved: reserved.to_string(),
            trait_name: holder.map(str::to_string),
        };
        return Err(at("/methods")(m.into()));
    }
    let TextSpec::Text(description) = spec.description else {
        return Err(at("/description")(DescriptionInvalid {}.into()));
    };
    let given = (spec
        .methods
        .named("methods", MembersOwner::Named, Some(&owner)))
    .map_err(|e| vec![e])?;
    let mut methods = Vec::with_capacity(given.len());
    let mut instructions = Vec::with_capacity(given.len());
    for (i, (name, m)) in given.into_iter().enumerate() {
        let (def, bind) = trait_method(&owner, name, m, i, observed, lookup)?;
        methods.push(def);
        instructions.push(bind);
    }
    let fields = (spec
        .required_fields
        .named("required_fields", MembersOwner::Named, Some(&owner)))
    .map_err(|e| vec![e])?;
    let required_fields = (fields.into_iter().enumerate())
        .map(|(i, (_, f))| RequiredField::from_field(f?, &format!("/required_fields/{i}")))
        .collect::<Result<_, _>>()
        .map_err(|e| vec![e])?;
    let tag = match spec.tag {
        None => None,
        Some(TextSpec::Text(t)) => {
            Some(Name::new(t).map_err(|e| vec![DeclError::of_name("/tag", e)])?)
        }
        Some(_) => {
            let e = DeclError::not_read_at("/tag", "the tag is one string");
            return Err(vec![e]);
        }
    };
    Ok(BuiltDeclaration {
        decl: TraitDef {
            name: qname.name,
            description,
            methods,
            required_fields,
            supertraits: Vec::new(),
            tag,
            generic: false,
            extra_type_params: 0,
        },
        instructions,
        diagnostics: Vec::new(),
    })
}

/// The declaration of the method `name`, the one at `i` of the trait `owner`,
/// and what the host binds for it.
fn trait_method<'a, V: Access<'a>>(
    owner: &str,
    name: String,
    given: TraitMethodSpec<'_, V>,
    i: usize,
    observed: Observed,
    lookup: &dyn TypeLookup,
) -> Result<(MethodDef, Instruction), Vec<DeclError>> {
    let path = format!("/methods/{i}");
    let at = |m: ArgumentRefusal| vec![refused(&*path, m)];
    let Some(spec) = given.method else {
        return Err(at(MethodNotTraitMethod { m: name }.into()));
    };
    let method = MethodName::new(name.as_str())
        .map_err(|e| vec![DeclError::of_name(format!("{path}/name"), e)])?;
    let params = check(&spec, "trait_method", observed).map_err(|mut refusals| {
        // The paths of a call of `trait_method()` alone, within the trait.
        for e in &mut refusals {
            e.path.insert_str(0, &path);
        }
        refusals
    })?;
    if let Some(existing) = &given.existing {
        check_existing(&name, existing, &params).map_err(at)?;
    }
    let label = format!("{owner}@{name}");
    let replacement = method.is_replacement();
    let dispatch = dispatched(&spec.dispatch, &params.names(), &label, replacement)
        .map_err(|m| vec![refused(format!("{path}/dispatch"), m)])?;
    let bind = match given.existing {
        Some(existing) => {
            let typed = spec.return_type.is_some();
            check_mapped(name, existing.package, &params, &dispatch, typed).map_err(at)?;
            Instruction::MapGeneric {
                dispatch: dispatch.clone(),
            }
        }
        None => {
            if let Some(f) = &spec.default_impl {
                check_defaults(f, &params.typed(), &label).map_err(at)?;
            }
            if let Some(n) = given.masked {
                let (method, typed) = (name, false);
                return Err(at(BaseMasked { n, method, typed }.into()));
            }
            Instruction::BindGeneric {
                dispatch: dispatch.clone(),
                closed: params.closed(),
            }
        }
    };
    let def = method_def(method, spec, params, &dispatch, &path, observed, lookup)?;
    Ok((def, bind))
}

/// The check that the existing function of the name `method` is a generic
/// whose S3 methods take the parameters `params`: the first of them, or all
/// where the generic takes no `...`. A primitive that states no formals fits
/// any parameters.
/// spec: R8/class-system#traits-equality-and-conformance-in-r
fn check_existing<V>(
    method: &str,
    existing: &ExistingFunction,
    params: &Checked<'_, V>,
) -> Result<(), ArgumentRefusal> {
    let method = method.to_string();
    let package = existing.package.clone();
    match existing.function.kind {
        RFunctionKind::Plain => {
            return Err(MethodNameTaken { m: method, package }.into());
        }
        RFunctionKind::S4 {
            reaches_s3: false, ..
        } => return Err(TraitGenericS4 { method, package }.into()),
        RFunctionKind::S3 { .. } | RFunctionKind::S4 { .. } => {}
    }
    if let Some(formals) = &existing.function.formals {
        let own: Vec<&str> = formals.iter().map(String::as_str).collect();
        if !formals_fit(&params.names(), &own) {
            return Err(S3MethodFormals {
                method,
                package,
                formals: formals.clone(),
            }
            .into());
        }
    }
    if params.closed() {
        return Err(S3MethodBoundary { method, package }.into());
    }
    Ok(())
}

/// The check that `method`, an S3 method of an existing generic of `package`,
/// declares what that generic can do: it dispatches on its first argument,
/// the one of `dispatch`, and checks neither an argument nor a value, so that no
/// parameter has a type or a default, and no return type is declared
/// (`returns`).
fn check_mapped<V>(
    method: String,
    package: String,
    params: &Checked<'_, V>,
    dispatch: &[String],
    returns: bool,
) -> Result<(), ArgumentRefusal> {
    if dispatch != &params.names()[..1] {
        return Err(S3MethodDispatch { m: method, package }.into());
    }
    let given = params.first_given();
    if given.is_some() || returns {
        return Err(S3MethodTyped {
            method,
            package,
            param: given.map(|(p, _)| p.to_string()),
            typed: given.is_some_and(|(_, typed)| typed),
        }
        .into());
    }
    Ok(())
}

#[cfg(test)]
pub(super) mod tests {
    use super::super::function::tests::{Param, double, params, typed};
    use super::*;
    use crate::ir::build::{
        ArgSpec, BuildError, DispatchSpec, ImplFormal, ImplFunction, MethodParams, ParamSpec,
        ParamValue, ReturnSpec, TypeSpec, check_method,
    };
    use crate::ir::{FieldType, LiteralRef, ParamDef, ReturnType};
    use crate::problem::RSyntax;
    use crate::rules::{DocumentSet, NoLookup};

    pub(in crate::ir::build) type V = LiteralRef<'static>;
    pub(in crate::ir::build) type Method = MethodSpec<'static, V>;
    type Member = TraitMethodSpec<'static, V>;
    type Spec = TraitSpec<'static, V>;

    pub(in crate::ir::build) fn bare(name: &str) -> Param {
        ParamSpec::Bare(name.into())
    }

    pub(in crate::ir::build) fn names(names: &[&str]) -> Vec<String> {
        names.iter().map(|n| n.to_string()).collect()
    }

    /// `trait_method(params(...))` over the parameters `given`.
    pub(in crate::ir::build) fn method(given: impl Into<Vec<Param>>) -> Method {
        MethodSpec {
            params: MethodParams::Params(params(given)),
            description: TextSpec::Text(String::new()),
            default_impl: None,
            stochastic: false,
            dispatch: DispatchSpec::First,
            return_type: None,
            rules: Ok(Vec::new()),
            ensures: Ok(Vec::new()),
        }
    }

    fn member(m: Method) -> Member {
        TraitMethodSpec {
            method: Some(m),
            existing: None,
            masked: None,
        }
    }

    /// The namespace of the package `demo`.
    pub(in crate::ir::build) fn demo() -> NamespaceSpec {
        NamespaceSpec {
            name: Some("demo".into()),
            text: "demo".into(),
            package: Some("demo".into()),
            owner: None,
        }
    }

    /// `Model <- new_trait("Model", methods = list(fit = <m>))` in the
    /// package `demo`.
    fn model(m: Member) -> Spec {
        TraitSpec {
            name: Some("Model".into()),
            namespace: demo(),
            description: TextSpec::Text(String::new()),
            methods: Members::List(vec![(Some("fit".into()), m)]),
            required_fields: Members::List(Vec::new()),
            tag: None,
        }
    }

    /// The trait of one method over `x`, `y`, and `...`.
    fn xy() -> Spec {
        model(member(method([bare("x"), bare("y"), ParamSpec::Open])))
    }

    fn first(s: &mut Spec) -> &mut (Option<String>, Member) {
        match &mut s.methods {
            Members::List(m) => &mut m[0],
            Members::NotList => panic!("no list"),
        }
    }

    fn call(s: &mut Spec) -> &mut Method {
        first(s).1.method.as_mut().unwrap()
    }

    pub(in crate::ir::build) fn existing(
        kind: RFunctionKind,
        formals: Option<&[&str]>,
    ) -> Option<ExistingFunction> {
        Some(ExistingFunction {
            package: "stats".into(),
            function: RFunction {
                known: None,
                kind,
                formals: formals.map(names),
            },
        })
    }

    pub(in crate::ir::build) fn s3() -> RFunctionKind {
        RFunctionKind::S3 {
            name: "fit".into(),
            package: Some("stats".into()),
        }
    }

    pub(in crate::ir::build) fn s4(reaches_s3: bool) -> RFunctionKind {
        RFunctionKind::S4 {
            name: "fit".into(),
            reaches_s3,
        }
    }

    /// A function of the formals `own`, parted by commas, each with its
    /// default after `=`.
    pub(in crate::ir::build) fn by(own: &str) -> Option<ImplFunction> {
        let formal = |f: &str| {
            let (name, default) = f.split_once('=').map_or((f, None), |(n, d)| (n, Some(d)));
            ImplFormal {
                name: name.into(),
                default: default.map(str::to_string),
                calls_arg: default.is_some_and(|d| d.starts_with("arg(")),
            }
        };
        Some(ImplFunction::Function(own.split(',').map(formal).collect()))
    }

    fn field(name: &str) -> FieldDef {
        FieldDef::new(Name::new(name).unwrap(), FieldType::Logical)
    }

    fn built(s: Spec) -> Result<BuiltDeclaration<TraitDef>, Vec<DeclError>> {
        trait_def(s, Observed::R, &NoLookup)
    }

    pub(in crate::ir::build) fn on(dispatched: &[&str]) -> DispatchSpec {
        DispatchSpec::Names(names(dispatched))
    }

    pub(in crate::ir::build) type Case<T> = (fn(&mut T), &'static str, &'static str);

    /// Each part of the trait's call that is refused, in the order of the
    /// parts, with the code and the path of its refusal.
    const OF_TRAIT: [Case<Spec>; 10] = [
        (|s| s.name = None, "trait_name_invalid", "/name"),
        (
            |s| s.namespace.owner = Some("a".into()),
            "namespace_owned",
            "",
        ),
        (|s| rename(s, "print"), "method_name_reserved", "/methods"),
        (
            |s| s.description = TextSpec::Other,
            "description_invalid",
            "/description",
        ),
        (
            |s| s.methods = Members::NotList,
            "members_not_list",
            "/methods",
        ),
        (|s| rename(s, ""), "members_unnamed", "/methods/0"),
        (
            |s| {
                let m = first(s).clone();
                s.methods = Members::List(vec![m.clone(), m.clone(), m]);
            },
            "members_named_twice",
            "/methods",
        ),
        (
            |s| first(s).1.method = None,
            "method_not_trait_method",
            "/methods/0",
        ),
        (|s| rename(s, "a b"), "name_pattern", "/methods/0/name"),
        (
            |s| s.tag = Some(TextSpec::Text("2a".into())),
            "name_pattern",
            "/tag",
        ),
    ];

    /// Each part of a method's call that is refused, as [`OF_TRAIT`].
    const OF_METHOD: [Case<Method>; 17] = [
        (|m| m.params = other(), "params_invalid", "/params"),
        (|m| m.params = MethodParams::Params(&[]), "params_empty", ""),
        (
            |m| m.default_impl = Some(ImplFunction::Other),
            "method_not_function",
            "/default_impl",
        ),
        (
            |m| m.default_impl = by("x,y=arg(T),..."),
            "method_param_typed",
            "/default_impl",
        ),
        (
            |m| m.default_impl = by("x,..."),
            "method_formals",
            "/default_impl",
        ),
        (
            |m| m.return_type = returns(TypeSpec::Other),
            "return_type_invalid",
            "/return_type",
        ),
        (
            |m| m.rules = Err(DeclError::not_read_at("/rules", "a")),
            "declaration_not_read",
            "/rules",
        ),
        (
            |m| m.dispatch = DispatchSpec::Other,
            "dispatch_invalid",
            "/methods/0/dispatch",
        ),
        (
            |m| m.dispatch = on(&[]),
            "dispatch_invalid",
            "/methods/0/dispatch",
        ),
        (
            |m| m.dispatch = on(&["x", "x"]),
            "dispatch_invalid",
            "/methods/0/dispatch",
        ),
        (
            |m| m.dispatch = on(&["x", "..."]),
            "unknown_dispatch_argument",
            "/methods/0/dispatch",
        ),
        (
            |m| *m = method([bare("value")]),
            "dispatch_name_reserved",
            "/methods/0/dispatch",
        ),
        (|m| *m = four(), "dispatch_count", "/methods/0/dispatch"),
        (
            |m| m.default_impl = by("x,y=1,..."),
            "method_default",
            "/methods/0",
        ),
        (
            |m| m.default_impl = by("x,y,...,verbosity=1L"),
            "method_verbosity",
            "/methods/0",
        ),
        (
            |m| m.return_type = returns(unread()),
            "field_type",
            "/methods/0/return_type",
        ),
        (
            |m| *m = method([bare("x"), of_type(unread())]),
            "field_type",
            "/methods/0/params/1/type",
        ),
    ];

    fn rename(s: &mut Spec, name: &str) {
        first(s).0 = Some(name.into());
    }

    fn other() -> MethodParams<'static, V> {
        MethodParams::Other {
            names: names(&["x"]),
        }
    }

    fn returns(t: TypeSpec) -> Option<ReturnSpec> {
        Some(ReturnSpec::Type(t))
    }

    fn unread() -> TypeSpec {
        TypeSpec::Invalid(BuildError::NotFieldType)
    }

    /// A method that dispatches on four arguments.
    fn four() -> Method {
        let mut m = method(["a", "b", "c", "d"].map(bare));
        m.dispatch = on(&["a", "b", "c", "d"]);
        m
    }

    /// `n = arg(<ty>)`.
    fn of_type(ty: TypeSpec) -> Param {
        ParamSpec::Named {
            name: "n".into(),
            value: ParamValue::Arg(Box::new(ArgSpec {
                others: Vec::new(),
                ty: Some(ty),
                default: None,
                description: None,
                columns_of: None,
            })),
        }
    }

    fn refused_as(s: Spec) -> (&'static str, String) {
        let mut e = built(s).unwrap_err();
        assert_eq!(e.len(), 1);
        assert!(!e[0].message_in(&RSyntax).is_empty());
        (e[0].code, std::mem::take(&mut e[0].path))
    }

    #[test]
    fn each_part_of_the_call_is_refused_under_its_code() {
        for (change, code, path) in OF_TRAIT {
            let mut s = xy();
            change(&mut s);
            assert_eq!(refused_as(s), (code, path.into()));
        }
        for (change, code, path) in OF_METHOD {
            let mut s = xy();
            change(call(&mut s));
            // The path of a call of `trait_method()` alone, within the trait.
            let path = match path.starts_with("/methods") {
                true => path.to_string(),
                false => format!("/methods/0{path}"),
            };
            assert_eq!(refused_as(s), (code, path));
        }
        let mut s = xy();
        first(&mut s).1.masked = Some("if".into());
        assert_eq!(refused_as(s), ("base_masked", "/methods/0".into()));
        // R calls `f<-`(x, value = v).
        let mut s = xy();
        rename(&mut s, "fit<-");
        call(&mut s).dispatch = on(&["y"]);
        assert_eq!(refused_as(s).0, "replacement_generic_dispatch");
    }

    #[test]
    fn the_first_refused_part_gives_the_refusal() {
        for (i, (first, code, _)) in OF_TRAIT[..5].iter().enumerate() {
            for (second, other, _) in &OF_TRAIT[i + 1..] {
                // Both change the methods.
                if i == 2 && other.contains("m") && *other != "description_invalid" {
                    continue;
                }
                let mut s = xy();
                second(&mut s);
                first(&mut s);
                assert_eq!(refused_as(s).0, *code, "before {other}");
            }
        }
        // The parameters, the default implementation, the return type, the
        // rules, and the arguments dispatched on.
        let of_method = [0, 2, 5, 6, 7].map(|i| &OF_METHOD[i]);
        for (i, (first, code, _)) in of_method.iter().enumerate() {
            for (second, other, _) in &of_method[i + 1..] {
                let mut s = xy();
                second(call(&mut s));
                first(call(&mut s));
                assert_eq!(refused_as(s).0, *code, "before {other}");
            }
        }
        // The methods, the required fields, and the tag.
        let mut s = xy();
        s.required_fields = Members::NotList;
        s.tag = Some(TextSpec::Other);
        assert_eq!(refused_as(s.clone()).1, "/required_fields");
        call(&mut s).dispatch = on(&[]);
        assert_eq!(refused_as(s).0, "dispatch_invalid");
    }

    #[test]
    fn a_call_builds_the_declaration_that_the_registry_holds() {
        let mut s = xy();
        s.description = TextSpec::Text("Fits.".into());
        s.tag = Some(TextSpec::Text("algorithm".into()));
        s.required_fields = Members::List(vec![(Some("seed".into()), Ok(field("seed")))]);
        let m = call(&mut s);
        *m = method([bare("x"), bare("y"), ParamSpec::Closed, typed("n", None)]);
        m.dispatch = on(&["y"]);
        m.return_type = Some(ReturnSpec::SelfType);
        m.default_impl = by("x,y,n");
        m.stochastic = true;
        let b = built(s).unwrap();
        let bind = Instruction::BindGeneric {
            dispatch: names(&["y"]),
            closed: true,
        };
        assert_eq!(b.instructions, [bind]);
        let m = &b.decl.methods[0];
        assert_eq!(m.param_names().collect::<Vec<_>>(), ["x", "y", "n"]);
        assert_eq!((m.positional, m.dispatch_positions()), (Some(2), vec![1]));
        assert!(matches!(m.return_type, Some(ReturnType::SelfType(_))));
        assert!(m.stochastic && m.has_default_impl);
        let tag = b.decl.tag.as_ref().map(Name::as_str);
        assert_eq!((&*b.decl.description, tag), ("Fits.", Some("algorithm")));
        assert_eq!(b.decl.required_fields[0].name.as_str(), "seed");
        let registry = crate::registry::Registry::new();
        let ns = Name::new("demo").unwrap();
        let mut refused = b.decl.clone();
        refused.required_fields[0].name = refused.tag.clone().unwrap();
        let out = registry.declare_trait_for(&ns, "demo", refused).unwrap();
        assert!(out.refusal(&RSyntax).is_some());
        // A refused trait leaves its namespace free.
        assert_eq!(registry.owner("demo"), None);
        let out = registry.declare_trait_for(&ns, "demo", b.decl).unwrap();
        assert!(out.changed, "{:?}", out.problems);
        assert_eq!(registry.owner("demo").as_deref(), Some("demo"));
    }

    #[test]
    fn the_arguments_dispatched_on_are_in_the_order_of_the_parameters() {
        let of = |d: &[&str]| {
            let mut s = xy();
            call(&mut s).dispatch = on(d);
            built(s).unwrap().decl.methods.remove(0)
        };
        assert_eq!(of(&["y", "x"]).dispatch_positions(), [0, 1]);
        // The first parameter alone carries no mark.
        assert!(!of(&["x"]).params.iter().any(ParamDef::is_dispatch));
    }

    #[test]
    fn a_method_of_an_existing_generic_maps_it_or_is_refused() {
        let of = |kind, formals: Option<&[&str]>, change: fn(&mut Method)| {
            let mut s = xy();
            change(call(&mut s));
            first(&mut s).1.existing = existing(kind, formals);
            // The body of another package's generic is not R8's.
            first(&mut s).1.masked = Some("if".into());
            s
        };
        let same = |_: &mut Method| ();
        let x = Some(&["x", "..."][..]);
        for (kind, formals) in [(s3(), None), (s4(true), Some(&["x", "y", "..."][..]))] {
            let b = built(of(kind, formals, same)).unwrap();
            let dispatch = names(&["x"]);
            assert_eq!(b.instructions, [Instruction::MapGeneric { dispatch }]);
        }
        let closed = |m: &mut Method| *m = method([bare("x"), ParamSpec::Closed, bare("n")]);
        let both = |m: &mut Method| m.dispatch = on(&["x", "y"]);
        let second = |m: &mut Method| m.dispatch = on(&["y"]);
        let returns = |m: &mut Method| m.return_type = Some(ReturnSpec::SelfType);
        let digits = |m: &mut Method| *m = method([bare("x"), typed("digits", None)]);
        for (s, code) in [
            (of(RFunctionKind::Plain, None, same), "method_name_taken"),
            (of(s4(false), None, same), "trait_generic_s4"),
            (of(s3(), x, same), "s3_method_formals"),
            // Without `...`, the generic passes exactly its own arguments.
            (of(s3(), Some(&["x", "y"]), same), "s3_method_formals"),
            (of(s3(), None, closed), "s3_method_boundary"),
            (of(s3(), None, both), "s3_method_dispatch"),
            (of(s3(), None, second), "s3_method_dispatch"),
            (of(s3(), None, returns), "s3_method_typed"),
            (of(s3(), None, digits), "s3_method_typed"),
        ] {
            assert_eq!(refused_as(s), (code, "/methods/0".into()));
        }
        let e = built(of(s3(), None, digits)).unwrap_err();
        let text = e[0].message_in(&RSyntax);
        assert!(text.contains("`digits` takes no type"), "{text}");
    }

    #[test]
    fn the_names_that_r8_holds_name_the_trait_that_defines_them() {
        for (name, holder) in [
            ("print", Some("R8::Print")),
            ("format_line", Some("R8::Display")),
            ("str", Some("R8::Debug")),
            ("as.list", None),
            ("==", None),
            ("levels<-", None),
        ] {
            assert_eq!(reserved_method(name), Some(holder), "{name}");
        }
        for free in ["dim", "summary", "r8convert", "["] {
            assert_eq!(reserved_method(free), None, "{free}");
        }
        // `R8::Display` declares `format`, and no trait of its name elsewhere.
        let display = |namespace: &str| {
            let mut s = xy();
            rename(&mut s, "format");
            s.name = Some("Display".into());
            s.namespace.name = Some(namespace.into());
            built(s).map(|_| ()).map_err(|e| e[0].code)
        };
        assert_eq!(display("R8"), Ok(()));
        assert_eq!(display("demo"), Err("method_name_reserved"));
    }

    #[test]
    fn a_required_field_of_a_wrong_form_and_a_member_without_a_name_are_refused() {
        let of = |name: Option<&str>, f: Result<FieldDef, DeclError>| {
            let mut s = xy();
            s.required_fields = Members::List(vec![(name.map(str::to_string), f)]);
            let e = built(s).unwrap_err().remove(0);
            (e.code, e.path)
        };
        let sensitive = FieldDef {
            sensitive: true,
            ..field("seed")
        };
        let at = |code, path: &str| (code, path.to_string());
        assert_eq!(
            of(Some("seed"), Ok(sensitive)),
            at("required_field_form", "/required_fields/0")
        );
        assert_eq!(
            of(None, Ok(field("seed"))),
            at("members_unnamed", "/required_fields/0")
        );
        let unread = DeclError::not_read_at("/required_fields/0", "no field");
        assert_eq!(
            of(Some("seed"), Err(unread)),
            at("declaration_not_read", "/required_fields/0")
        );
    }

    #[test]
    fn the_trait_of_a_replacement_generic_holds_its_name() {
        let doc = r#"{"$ir": 1, "namespace": "demo", "traits": [{"name": "with_fit",
            "generic": true, "methods": [{"name": "fit<-", "params": ["x", "value"]}]}]}"#;
        let docs = DocumentSet::from_json(&[doc], &NoLookup).unwrap();
        let mut s = xy();
        s.name = Some("with_fit".into());
        let e = trait_def(s, Observed::R, &docs).unwrap_err();
        assert_eq!((e[0].code, &*e[0].path), ("trait_name_taken", "/name"));
    }

    #[test]
    fn a_method_is_checked_by_itself_before_its_types_are_read() {
        let mut m = method([bare("x"), of_type(TypeSpec::Unread)]);
        for ty in [TypeSpec::Unread, double()] {
            m.return_type = returns(ty);
            assert_eq!(check_method(&m, Observed::R), Ok(()));
        }
        m.params = MethodParams::Params(params([bare("x"), of_type(TypeSpec::Other)]));
        let e = check_method(&m, Observed::R).unwrap_err();
        assert_eq!((e[0].code, &*e[0].path), ("param_type_invalid", "/1/type"));
    }
}
