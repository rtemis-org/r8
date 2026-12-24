//! The builder of a typed function: the call that declares it, as a host
//! captured it, to the declaration and what the host binds.
//! spec: R8/class-system#typed-functions

use super::method::return_type;
use super::params::{Observed, ParamSpec, ParamsOf, TextSpec, TypeSpec};
use super::params::{check_params, params_within};
use super::refusal::{ArgumentRefusal, refused};
use crate::access::Access;
use crate::diagnostic::messages::GivenName;
use crate::diagnostic::messages::declaration::{
    BaseMasked, DescriptionInvalid, FunctionNameInvalid, PrintImplemented, TypedInvalid,
};
use crate::diagnostic::messages::r_package::{
    FunctionBodyDispatches, FunctionReturnUnchecked, NamespaceInvalid, NamespaceOptionInvalid,
    NamespaceOwned, RustBodyOutsidePackage, RustBodyPartial,
};
use crate::diagnostic::{Diagnostic, Received};
use crate::ir::check::DeclError;
use crate::ir::decl::{FunctionDef, RuleDef, Typed};
use crate::name::{Name, QualifiedName};
use crate::problem::Syntax;
use crate::rules::TypeLookup;

/// The namespace of a declaration, as its host observes it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NamespaceSpec {
    /// The namespace, where the host states it by one string.
    pub name: Option<String>,
    /// The namespace as the host writes it in text.
    pub text: String,
    /// The package whose code declares; `None` outside a package, where the
    /// host's setting names the namespace.
    pub package: Option<String>,
    /// The other package that holds the namespace in the registry
    /// ([`crate::registry::Registry::claim`]).
    pub owner: Option<String>,
}

impl NamespaceSpec {
    /// `namespace -> name, or refusal`: the name of the namespace, or its
    /// refusal: a text that is no name, and a namespace of another package.
    /// spec: R8/class-system#registry
    pub fn check(&self) -> Result<Name, DeclError> {
        self.checked().map_err(|m| refused("", m))
    }

    fn checked(&self) -> Result<Name, ArgumentRefusal> {
        let given = GivenName(self.name.clone());
        let name = match self.name.as_deref().map(Name::new) {
            Some(Ok(n)) => n,
            _ => {
                let ns = self.text.clone();
                return Err(match &self.package {
                    Some(p) => NamespaceInvalid {
                        pkg: p.clone(),
                        ns,
                        given,
                    }
                    .into(),
                    None => NamespaceOptionInvalid { ns, given }.into(),
                });
            }
        };
        match &self.owner {
            Some(owner) => Err(NamespaceOwned {
                namespace: name.to_string(),
                owner: owner.clone(),
                package: self.package.clone(),
            }
            .into()),
            None => Ok(name),
        }
    }
}

/// The function that a host gives to a declaration, by where its body is.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum BodySpec {
    /// A function of the host's language.
    Host,
    /// A function whose body is `rust()`: the body is in the Rust code of the
    /// declaring package.
    Rust,
    /// A function that calls `rust()` in a part of its body.
    RustInPart,
    /// A function whose own body dispatches the methods of a generic.
    Dispatches(BodyDispatch),
    /// No function written in the host's language, such as a primitive, a
    /// typed function, or another object, as the host describes it.
    Other(Received),
}

/// What a host observes of a body that dispatches the methods of a generic by
/// itself, outside the functions that it defines.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct BodyDispatch {
    /// The function that dispatches: `UseMethod` or `standardGeneric`.
    pub dispatcher: String,
    /// The package that exports the generic, where the function is of it.
    pub package: Option<String>,
    /// The generic's name, where the function's scope holds a function of it.
    pub generic: Option<String>,
    /// The parameters that a function which calls the generic takes.
    pub params: Vec<String>,
}

impl BodyDispatch {
    /// The refusal of the function `qname`, which code of `package` declares,
    /// `None` outside a package, and whose value `return_type` or `ensures` of
    /// the declaration checks; `None` for an S3 generic without them: `UseMethod()` returns to the function's caller,
    /// past the code that a host writes after the body, and
    /// `standardGeneric()` runs in the body of its generic alone. A function of
    /// the generic's own name, in the scope or the package of the generic, would
    /// call itself, so the refusal names no generic to call.
    fn refusal(
        &self,
        qname: &QualifiedName,
        package: Option<&str>,
        return_type: bool,
        ensures: bool,
    ) -> Option<FunctionBodyDispatches> {
        (return_type || ensures || self.dispatcher == "standardGeneric").then(|| {
            let here = self.package.is_none() || self.package.as_deref() == package;
            let own = |g: &String| here && *g == qname.name.to_string();
            FunctionBodyDispatches {
                qname: qname.to_string(),
                s4: self.dispatcher == "standardGeneric",
                return_type,
                ensures,
                package: self.package.clone(),
                generic: self.generic.clone().filter(|g| !own(g)),
                params: self.params.clone(),
            }
        })
    }
}

/// A use of the host's `return` by which a value can leave a function past the
/// code that the host writes around each `return(value)` of its body.
/// spec: R8/class-system#guarantees
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ReturnUse {
    /// The body uses `return` other than as the function of a call.
    Body,
    /// The default of this parameter uses it.
    Default(String),
}

/// The call that declares a typed function; `V` is the host's value of a
/// constant default ([`Access`]).
#[derive(Debug, Clone, PartialEq)]
pub struct FunctionSpec<'p, V> {
    /// The function's name, where the call gives one string.
    pub name: Option<String>,
    /// The namespace of the declaration.
    pub namespace: NamespaceSpec,
    /// The function given.
    pub body: BodySpec,
    /// The function's parameters; empty for [`BodySpec::Other`].
    pub params: &'p [ParamSpec<V>],
    /// The body refuses the entries of `...` before its other code, so that
    /// `...` before another parameter is the closed boundary, as `"*"` is.
    pub refuses_dots: bool,
    /// The first use of `return` that no check of the value sees, which a
    /// declaration with `return_type` or `ensures` refuses.
    pub unchecked_return: Option<ReturnUse>,
    /// A function of the host that the code around the body calls, and that
    /// another function masks where the function is made.
    pub masked: Option<String>,
    /// The type of the function's value.
    pub return_type: Option<TypeSpec>,
    /// The rules over the typed parameters, or the problem of the first that
    /// does not read. The host reads them before the call, and
    /// [`function()`] raises the problem in its place, after every other
    /// part's.
    pub rules: Result<Vec<RuleDef>, DeclError>,
    /// The guarantees over the typed parameters and `.result`, or the problem
    /// of the first that does not read, raised after that of `rules`.
    pub ensures: Result<Vec<RuleDef>, DeclError>,
    /// What the function does.
    pub description: TextSpec,
    /// The function's version; the registry refuses 0 (`version_zero`).
    pub version: u32,
    /// Whether every parameter has a type, `"mixed"` or `"strict"`, where the
    /// call gives one string.
    pub typed: Option<String>,
}

/// A declaration built from a call, and what the host does with it.
#[derive(Debug, Clone, PartialEq)]
pub struct BuiltDeclaration<T> {
    /// The declaration, which the registry checks and holds.
    pub decl: T,
    /// What the host binds and registers, in order.
    pub instructions: Vec<Instruction>,
    /// What the host signals once the registry holds the declaration, in
    /// order.
    pub diagnostics: Vec<DeclarationDiagnostic>,
}

/// A message of a declaration that the registry holds.
#[derive(Debug, Clone, PartialEq)]
pub enum DeclarationDiagnostic {
    /// `implement()` declares a method of R's `print()` for a type.
    PrintImplemented(PrintImplemented),
}

impl DeclarationDiagnostic {
    /// The record of the message in the syntax `s`, with the function that
    /// declares.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let (m, function) = match self {
            DeclarationDiagnostic::PrintImplemented(m) => (m, "R8::implement"),
        };
        Diagnostic::message(m, s).with_function(Some(function.into()))
    }
}

/// One action of the host for a declaration that the registry holds.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Instruction {
    /// Binds the typed function: a function of the host that checks its
    /// arguments, runs the body, and checks the value.
    BindFunction {
        /// The body is in the declaring package's Rust code.
        in_rust: bool,
        /// The function refuses the entries of `...` before it checks an
        /// argument.
        closed: bool,
    },
    /// Binds a generic of R8 for a trait's method: a function of the host that
    /// finds the impl of its dispatched arguments and calls it.
    BindGeneric {
        /// The parameters dispatched on, in the order of the parameters.
        dispatch: Vec<String>,
        /// The generic refuses the entries of `...` before it evaluates an
        /// argument.
        closed: bool,
    },
    /// Binds the existing generic of the host as that of a trait's method:
    /// an impl of the trait registers a method of it.
    MapGeneric {
        /// The parameter dispatched on, the first.
        dispatch: Vec<String>,
    },
    /// Binds the functions of an impl's methods: a generic of R8 finds each
    /// under the impl's key ([`crate::ir::ImplKey::text`]), and an existing
    /// generic of the host takes each as a method of its own.
    BindMethods {
        /// The methods whose functions the host holds from earlier calls of
        /// `implement()`, before those of the call.
        kept: Vec<String>,
        /// The methods that the impl's class already has, which stay as they
        /// are.
        adopted: Vec<String>,
    },
}

/// The parts of a call before its parameters.
struct Head {
    qname: QualifiedName,
    typed: Typed,
    description: String,
    in_rust: bool,
}

/// The parts of the call `spec` before its parameters, or the refusal of the
/// first part that has one.
fn head<V>(spec: &FunctionSpec<'_, V>) -> Result<Head, Vec<DeclError>> {
    let at = |path: &'static str| move |m: ArgumentRefusal| vec![refused(path, m)];
    let name = match spec.name.as_deref().map(Name::new) {
        Some(Ok(n)) => n,
        _ => {
            let name = GivenName(spec.name.clone());
            return Err(at("/name")(FunctionNameInvalid { name }.into()));
        }
    };
    if let BodySpec::Other(received) = &spec.body {
        let received = received.clone();
        return Err(at("")(ArgumentRefusal::not_host_function("fn", received)));
    }
    let typed = match spec.typed.as_deref() {
        Some("mixed") => Typed::Mixed,
        Some("strict") => Typed::Strict,
        _ => return Err(at("/typed")(TypedInvalid {}.into())),
    };
    let TextSpec::Text(description) = &spec.description else {
        return Err(at("/description")(DescriptionInvalid {}.into()));
    };
    let namespace = spec.namespace.check().map_err(|e| vec![e])?;
    let qname = QualifiedName { namespace, name };
    let in_rust = spec.body == BodySpec::Rust;
    if spec.body == BodySpec::RustInPart {
        return Err(at("")(RustBodyPartial {}.into()));
    }
    let return_type = spec.return_type.is_some();
    let ensures = spec.ensures.as_ref().map_or(true, |e| !e.is_empty());
    if let BodySpec::Dispatches(d) = &spec.body
        && let Some(m) = d.refusal(
            &qname,
            spec.namespace.package.as_deref(),
            return_type,
            ensures,
        )
    {
        return Err(at("")(m.into()));
    }
    if let Some(used) = &spec.unchecked_return
        && (return_type || ensures)
    {
        let refusal = FunctionReturnUnchecked {
            qname: qname.to_string(),
            param: match used {
                ReturnUse::Body => None,
                ReturnUse::Default(name) => Some(name.clone()),
            },
            return_type,
            ensures,
        };
        return Err(at("")(refusal.into()));
    }
    if in_rust && spec.namespace.package.is_none() {
        let qname = qname.to_string();
        return Err(at("")(RustBodyOutsidePackage { qname }.into()));
    }
    if let Some(n) = &spec.masked {
        let (n, method) = (n.clone(), qname.name.to_string());
        let typed = true;
        return Err(at("")(BaseMasked { n, method, typed }.into()));
    }
    Ok(Head {
        qname,
        typed,
        description: description.clone(),
        in_rust,
    })
}

/// `call -> qualified name`: the name of the function that a call declares,
/// or the refusal of the first part before the parameters that has one: the
/// name, the function given, `typed`, the description, the namespace, the
/// body, and a masked function that the body's code calls. A host checks these
/// before it evaluates the types of the parameters, whose member `params` this
/// does not read.
/// spec: R8/class-system#typed-functions
pub fn check_function<V>(spec: &FunctionSpec<'_, V>) -> Result<QualifiedName, Vec<DeclError>> {
    head(spec).map(|h| h.qname)
}

/// `(call, host, registry) -> declaration and instructions`: a typed
/// function's declaration, or each refusal of the first part that has one, in
/// the order of the parts: those of [`check_function`], the parameters
/// ([`check_params`]), their types and defaults, the return type, and the
/// rules that do not read. The registry checks the declaration as a whole,
/// what its rules state included, and claims the namespace
/// ([`crate::registry::Registry::declare_function_for`]).
/// spec: R8/class-system#typed-functions
pub fn function<'a, V: Access<'a>>(
    spec: FunctionSpec<'_, V>,
    observed: Observed,
    lookup: &dyn TypeLookup,
) -> Result<BuiltDeclaration<FunctionDef>, Vec<DeclError>> {
    let Head {
        qname,
        typed,
        description,
        in_rust,
    } = head(&spec)?;
    let mut boundary = check_params(spec.params, ParamsOf::Function, observed)?;
    // The body that refuses the entries of `...` ends the positional
    // parameters. spec: R8/class-system#keyword-only-parameters
    boundary.closed |= spec.refuses_dots && boundary.positional.is_some();
    let built = params_within(spec.params, boundary, &[], "/params", observed, lookup)?;
    let return_type = (spec.return_type)
        .map(|t| return_type(t, false, "/return_type"))
        .transpose()
        .map_err(|e| vec![e])?;
    let rules = spec.rules.map_err(|e| vec![e])?;
    let ensures = spec.ensures.map_err(|e| vec![e])?;
    Ok(BuiltDeclaration {
        decl: FunctionDef {
            name: qname.name,
            description,
            version: spec.version,
            params: built.params,
            positional: built.boundary.positional,
            return_type,
            rules,
            ensures,
            typed,
            stochastic: false,
            on: None,
        },
        instructions: vec![Instruction::BindFunction {
            in_rust,
            closed: built.boundary.closed,
        }],
        diagnostics: Vec::new(),
    })
}

#[cfg(test)]
pub(super) mod tests {
    use super::*;
    use crate::diagnostic::facts::Takes;
    use crate::ir::build::{ArgSpec, BuildError, DefaultSpec, DefaultValue, ParamValue};
    use crate::ir::{Literal, LiteralRef, ParamDef, ReturnType};
    use crate::problem::RSyntax;
    use crate::rules::DocumentSet;

    pub(in crate::ir::build) type Param = ParamSpec<LiteralRef<'static>>;
    type Spec = FunctionSpec<'static, LiteralRef<'static>>;

    pub(in crate::ir::build) fn double() -> TypeSpec {
        TypeSpec::Type(
            crate::ir::build::double(Default::default(), false, false, None, false).unwrap(),
        )
    }

    /// `x = arg(type_double(), default)`.
    pub(in crate::ir::build) fn typed(name: &str, default: Option<Literal>) -> Param {
        ParamSpec::Named {
            name: name.into(),
            value: ParamValue::Arg(Box::new(ArgSpec {
                others: Vec::new(),
                ty: Some(double()),
                default: default.map(|l| DefaultSpec {
                    text: "1".into(),
                    symbol: None,
                    calls_arg: false,
                    is_type: false,
                    value: DefaultValue::Constant {
                        value: LiteralRef::Of(Box::leak(Box::new(l))),
                        kinds: Vec::new(),
                    },
                }),
                description: None,
                columns_of: None,
            })),
        }
    }

    pub(in crate::ir::build) fn params(given: impl Into<Vec<Param>>) -> &'static [Param] {
        Box::leak(given.into().into_boxed_slice())
    }

    /// `clip <- new_function("clip", function(x = arg(type_double())) x)` in
    /// the package `demo`.
    fn clip() -> Spec {
        FunctionSpec {
            name: Some("clip".into()),
            namespace: NamespaceSpec {
                name: Some("demo".into()),
                text: "demo".into(),
                package: Some("demo".into()),
                owner: None,
            },
            body: BodySpec::Host,
            params: params([typed("x", None)]),
            refuses_dots: false,
            unchecked_return: None,
            masked: None,
            return_type: None,
            rules: Ok(Vec::new()),
            ensures: Ok(Vec::new()),
            description: TextSpec::Text(String::new()),
            version: 1,
            typed: Some("mixed".into()),
        }
    }

    fn built(spec: Spec) -> Result<BuiltDeclaration<FunctionDef>, Vec<DeclError>> {
        function(spec, Observed::R, &DocumentSet::default())
    }

    fn received() -> Received {
        Received {
            object: crate::diagnostic::Object::Function,
            class: None,
            length: None,
            rows: None,
            columns: None,
            text: None,
            at: None,
        }
    }

    fn dispatches(dispatcher: &str, generic: &str) -> BodySpec {
        BodySpec::Dispatches(BodyDispatch {
            dispatcher: dispatcher.into(),
            package: None,
            generic: Some(generic.into()),
            params: vec!["x".into()],
        })
    }

    /// An S3 generic whose value is not checked is declared, and the refusal of
    /// one of the function's own name names no function to call.
    #[test]
    fn a_body_that_dispatches_is_refused_where_its_value_is_checked() {
        let mut spec = clip();
        spec.body = dispatches("UseMethod", "area");
        assert!(built(spec).is_ok());
        for (package, generic, ends) in [
            (None, "area", "such as function(x) area(x)."),
            (None, "clip", "calls the generic."),
            (Some("demo"), "clip", "calls the generic."),
            (Some("demo"), "area", "such as function(x) demo::area(x)."),
            (Some("other"), "clip", "such as function(x) other::clip(x)."),
        ] {
            let mut spec = clip();
            spec.body = dispatches("UseMethod", generic);
            if let BodySpec::Dispatches(d) = &mut spec.body {
                d.package = package.map(str::to_string);
            }
            spec.return_type = Some(double());
            let refusals = check_function(&spec).unwrap_err();
            let record = refusals[0].own_record(&RSyntax).expect("its own record");
            assert!(record.headline.ends_with(ends), "{}", record.headline);
        }
        // The refusal names what checks the value.
        let guarantee = || RuleDef {
            id: None,
            invariant: crate::ir::Logic::Bool(true),
            when: None,
            description: None,
            inherited_from: None,
        };
        for (return_type, ensures, checks) in [
            (Some(double()), vec![], "check of `return_type`;"),
            (None, vec![guarantee()], "check of `ensures`;"),
            (
                Some(double()),
                vec![guarantee()],
                "checks of `return_type` and `ensures`;",
            ),
        ] {
            let mut spec = clip();
            spec.body = dispatches("UseMethod", "area");
            (spec.return_type, spec.ensures) = (return_type, Ok(ensures));
            let refusals = check_function(&spec).unwrap_err();
            let record = refusals[0].own_record(&RSyntax).expect("its own record");
            assert!(record.headline.contains(checks), "{}", record.headline);
        }
    }

    /// A `return` that no check sees is refused where a check has to see it, and
    /// the refusal names the parameter whose default uses it.
    #[test]
    fn a_return_past_the_check_is_refused_where_the_value_is_checked() {
        for (used, starts) in [
            (ReturnUse::Body, "The body of `demo::clip()` uses `return`"),
            (
                ReturnUse::Default("y".into()),
                "The default of `y` of `demo::clip()` uses `return`",
            ),
        ] {
            let mut spec = clip();
            spec.unchecked_return = Some(used);
            assert!(check_function(&spec).is_ok());
            spec.return_type = Some(double());
            let refusals = check_function(&spec).unwrap_err();
            let record = refusals[0].own_record(&RSyntax).expect("its own record");
            assert!(record.headline.starts_with(starts), "{}", record.headline);
        }
    }

    type Change = fn(&mut Spec);

    /// Each part of the call that is refused, in the order of the parts, with
    /// the code and the path of its refusal.
    const REFUSED: [(Change, &str, &str); 18] = [
        (
            |s| s.name = Some("2a".into()),
            "function_name_invalid",
            "/name",
        ),
        (
            |s| s.body = BodySpec::Other(received()),
            "not_host_function",
            "",
        ),
        (|s| s.typed = Some("all".into()), "typed_invalid", "/typed"),
        (
            |s| s.description = TextSpec::Other,
            "description_invalid",
            "/description",
        ),
        (
            |s| s.namespace.name = Some("a.b".into()),
            "namespace_invalid",
            "",
        ),
        (
            |s| s.namespace.owner = Some("other".into()),
            "namespace_owned",
            "",
        ),
        (|s| s.body = BodySpec::RustInPart, "rust_body_partial", ""),
        (
            |s| s.body = dispatches("standardGeneric", "area"),
            "function_body_dispatches",
            "",
        ),
        (
            |s| {
                s.body = dispatches("UseMethod", "area");
                s.return_type = Some(double());
            },
            "function_body_dispatches",
            "",
        ),
        (
            |s| {
                s.unchecked_return = Some(ReturnUse::Body);
                s.return_type = Some(double());
            },
            "function_return_unchecked",
            "",
        ),
        (
            |s| {
                s.body = BodySpec::Rust;
                s.namespace.package = None;
            },
            "rust_body_outside_package",
            "",
        ),
        (|s| s.masked = Some("if".into()), "base_masked", ""),
        (
            |s| s.params = params([typed("x", None), ParamSpec::Empty]),
            "params_argument_empty",
            "/1",
        ),
        (
            |s| {
                let n = typed("n", Some(Literal::Character("a".into())));
                s.params = params([typed("x", None), n]);
            },
            "default_invalid",
            "/params/1/default",
        ),
        (
            |s| s.return_type = Some(TypeSpec::Trait("a::T".into())),
            "return_type_invalid",
            "/return_type",
        ),
        (
            |s| s.return_type = Some(TypeSpec::Other),
            "return_type_invalid",
            "/return_type",
        ),
        (
            |s| s.return_type = Some(TypeSpec::Invalid(BuildError::NotFieldType)),
            "field_type",
            "/return_type",
        ),
        (
            |s| s.rules = Err(DeclError::not_read_at("/rules", "no rule")),
            "declaration_not_read",
            "/rules",
        ),
    ];

    #[test]
    fn each_part_of_the_call_is_refused_under_its_code() {
        for (change, code, path) in REFUSED {
            let mut s = clip();
            change(&mut s);
            let e = built(s).unwrap_err();
            assert_eq!(
                e.iter().map(|e| (e.code, &*e.path)).collect::<Vec<_>>(),
                [(code, path)]
            );
            // A problem of the declaration itself has no record of its own.
            let own = e[0].own_record(&RSyntax).map(|d| d.code);
            let listed = matches!(
                code,
                "default_invalid" | "field_type" | "declaration_not_read"
            );
            assert_eq!(own.as_deref(), (!listed).then_some(code));
            // The parts before the parameters are refused without them.
            let mut s = clip();
            change(&mut s);
            s.params = &[];
            let before = check_function(&s).err().map(|e| e[0].code);
            let after = ["/params", "/1", "/return_type", "/rules"];
            let later = after.iter().any(|p| path.starts_with(p));
            assert_eq!(before, (!later).then_some(code));
        }
        let mut s = clip();
        s.masked = Some("if".into());
        let text = built(s).unwrap_err()[0].message_in(&RSyntax);
        assert!(text.contains("where the typed function `"), "{text}");
    }

    #[test]
    fn the_first_refused_part_gives_the_refusal() {
        // The change of the first part is made last, so that it stands where
        // both change one member.
        for (i, (first, code, _)) in REFUSED.iter().enumerate() {
            for (second, other, _) in &REFUSED[i + 1..] {
                // Outside a package, a setting names the namespace.
                if (*code, *other) == ("namespace_invalid", "rust_body_outside_package") {
                    continue;
                }
                let mut s = clip();
                second(&mut s);
                first(&mut s);
                let e = built(s).unwrap_err();
                assert_eq!(e[0].code, *code, "before {other}");
            }
        }
    }

    #[test]
    fn a_name_that_is_not_one_string_and_a_setting_that_is_no_namespace_are_refused() {
        let mut s = clip();
        s.name = None;
        let e = built(s).unwrap_err();
        assert_eq!(
            e[0].message_in(&RSyntax),
            "`name` must be one string, a letter followed by letters, digits, or underscores, such as \"clip\"."
        );
        let mut s = clip();
        s.namespace = NamespaceSpec {
            name: None,
            text: "1".into(),
            package: None,
            owner: None,
        };
        assert_eq!(built(s).unwrap_err()[0].code, "namespace_option_invalid");
    }

    #[test]
    fn an_argument_that_is_no_function_is_named_with_what_it_is() {
        let mut s = clip();
        s.body = BodySpec::Other(received());
        let e = built(s).unwrap_err();
        let d = e[0].own_record(&RSyntax).unwrap();
        assert_eq!(d.headline, e[0].message_in(&RSyntax));
        assert!(d.received.is_some() && d.expected.is_some());
        assert_eq!(d.code, Takes::HostFunction.code());
    }

    #[test]
    fn a_call_builds_the_declaration_that_the_registry_holds() {
        let mut s = clip();
        s.params = params([
            typed("x", None),
            ParamSpec::Open,
            ParamSpec::Bare("n".into()),
        ]);
        s.return_type = Some(double());
        s.description = TextSpec::Text("Limits values.".into());
        let b = built(s.clone()).unwrap();
        assert_eq!(b.decl.name.to_string(), "clip");
        assert_eq!(b.decl.description, "Limits values.");
        assert_eq!(b.decl.positional, Some(1));
        assert_eq!(
            b.decl.params.iter().map(ParamDef::name).collect::<Vec<_>>(),
            ["x", "n", "..."]
        );
        assert!(matches!(b.decl.return_type, Some(ReturnType::Type(_))));
        assert_eq!(
            b.instructions,
            [Instruction::BindFunction {
                in_rust: false,
                closed: false
            }]
        );
        let registry = crate::registry::Registry::new();
        let ns = Name::new("demo").unwrap();
        let declare = |def| registry.declare_function_for(&ns, "demo", def).unwrap();
        assert!(declare(b.decl).changed);
        assert_eq!(registry.owner("demo").as_deref(), Some("demo"));
        // `"strict"` admits neither an untyped parameter nor `...`, which the
        // check of the declaration refuses.
        s.typed = Some("strict".into());
        let strict = built(s).unwrap().decl;
        assert_eq!(strict.typed, Typed::Strict);
        assert!(declare(strict.clone()).refusal(&RSyntax).is_some());
        // A refused function leaves its namespace free.
        let free = crate::registry::Registry::new();
        let refused = free.declare_function_for(&ns, "demo", strict).unwrap();
        assert!(refused.refusal(&RSyntax).is_some());
        assert_eq!(free.owner("demo"), None);
    }

    #[test]
    fn a_body_that_refuses_the_entries_of_dots_closes_the_boundary() {
        let bound = |given: Vec<Param>, body: BodySpec| {
            let mut s = clip();
            s.params = params(given);
            s.refuses_dots = true;
            s.body = body;
            let b = built(s).unwrap();
            let names: Vec<String> = b.decl.params.iter().map(|p| p.name().into()).collect();
            (names, b.decl.positional, b.instructions)
        };
        let bind = |in_rust, closed| vec![Instruction::BindFunction { in_rust, closed }];
        let x = || ParamSpec::Bare("x".into());
        assert_eq!(
            bound(
                vec![x(), ParamSpec::Open, ParamSpec::Bare("n".into())],
                BodySpec::Rust
            ),
            (vec!["x".into(), "n".into()], Some(1), bind(true, true))
        );
        // `...` in the last place is no boundary.
        assert_eq!(
            bound(vec![x(), ParamSpec::Open], BodySpec::Host),
            (vec!["x".into(), "...".into()], None, bind(false, false))
        );
    }
}
