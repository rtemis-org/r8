use super::super::body::tests::{beside, both, docs, q};
use super::super::body::{Form, Found, GivenArgument, Line};
use super::super::function::tests::{double, params, typed};
use super::*;
use crate::diagnostic::Object;
use crate::ir::LiteralRef;
use crate::problem::RSyntax;
use crate::registry::Registry;

pub(super) type Spec = ConstantSpec<LiteralRef<'static>>;
pub(super) type F = Form<Spec>;

fn leaked(l: Literal) -> LiteralRef<'static> {
    LiteralRef::new(Box::leak(Box::new(l)))
}

pub(super) fn value(l: Literal, one: bool, kinds: &[ConstantKind]) -> Spec {
    ConstantSpec::Value {
        value: leaked(l),
        kinds: kinds.to_vec(),
        one,
        of: None,
        received: Received {
            class: Some("raw".into()),
            ..Received::of(Object::Other)
        },
    }
}

pub(super) fn number(x: f64) -> Spec {
    value(Literal::double(x), true, &[ConstantKind::Double])
}

fn given(name: &str, form: F) -> GivenArgument<Spec> {
    GivenArgument {
        name: Some(name.into()),
        form,
        text: "a".into(),
    }
}

/// `name <- fit(x = x, size = size, seed = seed)`.
fn fit(name: &str, size: F, seed: F) -> Line<Spec> {
    let args = vec![
        given("x", Form::Name("x".into(), Found::Nothing)),
        given("size", size),
        given("seed", seed),
    ];
    let form = Form::Call {
        function: "fit".into(),
        found: Found::Function(q("demo::fit")),
        args,
    };
    Line {
        name: Some(name.into()),
        form,
        text: "fit()".into(),
    }
}

/// `w <- new_workflow("w", function(x = arg(type_double())) { lines })`.
fn spec(lines: Vec<Line<Spec>>) -> WorkflowSpec<'static, LiteralRef<'static>> {
    WorkflowSpec {
        name: Some("w".into()),
        namespace: NamespaceSpec {
            name: Some("demo".into()),
            text: "demo".into(),
            package: None,
            owner: None,
        },
        function: BodySpec::Host,
        params: params([typed("x", None)]),
        body: Body::new(lines),
        return_type: Some(double()),
        rules: Ok(Vec::new()),
        description: TextSpec::Text("Fits.".into()),
    }
}

/// `w` of the one line `name <- form`.
pub(super) fn built_of(name: &str, form: F) -> Result<BuiltWorkflow, Vec<DeclError>> {
    built(vec![Line {
        name: Some(name.into()),
        form,
        text: "f()".into(),
    }])
}

fn built(lines: Vec<Line<Spec>>) -> Result<BuiltWorkflow, Vec<DeclError>> {
    workflow(spec(lines), Observed::R, &both())
}

pub(super) fn sentences(errors: Vec<DeclError>) -> Vec<(&'static str, String, String)> {
    (errors.into_iter())
        .map(|e| (e.code, e.path.clone(), e.message_in(&RSyntax)))
        .collect()
}

/// The one refusal of the constant `c` for `size`, a parameter without a type,
/// or for `seed`, a double.
fn refused(param: &str, c: Spec) -> String {
    let two = || Form::Constant(number(2.0));
    let l = match param {
        "size" => fit("a", Form::Constant(c), two()),
        _ => fit("a", two(), Form::Constant(c)),
    };
    let mut all = sentences(built(vec![l]).unwrap_err());
    assert_eq!(all.len(), 1, "{all:?}");
    let (code, _, text) = all.remove(0);
    assert_eq!(code, "workflow_constant", "{text}");
    text
}

fn constants(def: &WorkflowDef) -> Vec<&Constant> {
    let StepValue::Always(Action::Call(c)) = &def.steps[0].value else {
        panic!("a call");
    };
    (c.args.iter())
        .filter_map(|(_, a)| match a {
            Argument::Constant(c) => Some(c),
            _ => None,
        })
        .collect()
}

/// A constant has the type of its parameter, or the type of its value where
/// the parameter has none, and the registry declares the result.
#[test]
fn a_constant_has_the_type_of_its_parameter_or_of_its_value() {
    let l = fit(
        "a",
        Form::Constant(number(2.0)),
        Form::Constant(number(3.0)),
    );
    let b = built(vec![l]).unwrap();
    let ty = |t: TypeSpec| match t {
        TypeSpec::Type(t) => t,
        _ => unreachable!("a type"),
    };
    let found = constants(&b.decl);
    let Constant::Value { ty: inferred, .. } = found[0] else {
        panic!("a value");
    };
    assert_eq!(*inferred, ColumnKind::Double.default_type().unwrap());
    let want = Constant::Value {
        ty: ty(double()),
        value: Literal::double(3.0),
    };
    assert_eq!(*found[1], want);
    assert!(b.conversions.is_empty());
    assert_eq!(b.decl.return_type, Some(ty(double())));

    let r = Registry::new();
    for f in &docs().held_documents()[0].functions {
        let ns = crate::name::Name::new("demo").unwrap();
        r.declare_function(&ns, f.clone()).unwrap();
    }
    let ns = crate::name::Name::new("demo").unwrap();
    let out = r.declare_workflow(&ns, b.decl).unwrap();
    assert!(out.problems.is_empty(), "{:?}", out.problems);
}

/// The type of a value at a parameter without a type, for each kind of value.
#[test]
fn a_value_states_the_type_of_a_constant() {
    let of = |l: Literal, one| constant_type(leaked(l), one);
    let two = |l: Literal| Literal::List(vec![l.clone(), Literal::Null].into());
    for (l, kind) in [
        (Literal::Logical(true), ColumnKind::Logical),
        (Literal::Integer(1), ColumnKind::Integer),
        (Literal::double(1.0), ColumnKind::Double),
        (Literal::Character("a".into()), ColumnKind::Character),
        (Literal::Date(1), ColumnKind::Date),
        (Literal::CivilDatetime(1), ColumnKind::CivilDatetime),
    ] {
        let item = kind.default_type().unwrap();
        assert_eq!(of(l.clone(), true), Some(item.clone()));
        assert_eq!(of(two(l), false), vec(item, None, None, false).ok());
    }
    let at = Literal::Datetime {
        micros: 1,
        zone: Some("UTC".into()),
    };
    let utc = FieldType::Posixct {
        zone: Some("UTC".into()),
        round_to_microsecond: false,
    };
    assert_eq!(of(at, true), Some(FieldType::of_option(utc)));
    assert_eq!(of(Literal::Raw(Box::default()), true), None);
}

/// The names of columns are a vector of texts at a parameter without a type,
/// one name as well as several, and a missing name is refused. Another value
/// has its own type.
#[test]
fn the_names_of_columns_are_a_vector_of_texts() {
    let select = |columns: Spec| {
        let form = Form::Call {
            function: "r8select".into(),
            found: Found::Generic {
                trait_name: q("R8::select"),
                method: "select".into(),
            },
            args: vec![
                given("x", Form::Name("x".into(), Found::Nothing)),
                given("columns", Form::Constant(columns)),
            ],
        };
        let line = Line {
            name: Some("a".into()),
            form,
            text: "r8select()".into(),
        };
        let mut w = spec(vec![line]);
        w.return_type = None;
        workflow(w, Observed::R, &both())
    };
    let text = |s: &str| Literal::Character(s.into());
    let texts = vec(character(None, None).unwrap(), None, None, false).unwrap();
    for l in [vec![text("a")], vec![text("a"), text("b")]] {
        let one = l.len() == 1;
        let of = value(Literal::List(l.into()), one, &[]);
        let b = select(of).unwrap();
        let Constant::Value { ty, .. } = constants(&b.decl)[0] else {
            panic!("a value");
        };
        assert_eq!(*ty, texts);
    }
    let missing = Literal::List(vec![text("a"), Literal::Null].into());
    let e = sentences(select(value(missing, false, &[])).unwrap_err());
    assert_eq!(e.len(), 1, "{e:?}");
    let of = value(Literal::List(vec![Literal::Integer(1)].into()), false, &[]);
    let b = select(of);
    assert!(b.is_ok(), "{b:?}");
}

/// A list of values is one value of a parameter with a type, and a list of
/// constants at a parameter without one.
#[test]
fn a_list_is_read_by_its_parameter() {
    let items = || vec![given("n", Form::Constant(number(1.0)))];
    let whole = || Some(number(4.0));
    let l = fit(
        "a",
        Form::List(items(), whole()),
        Form::List(items(), whole()),
    );
    let b = built(vec![l]).unwrap();
    let found = constants(&b.decl);
    assert!(matches!(found[0], Constant::List(i) if i[0].0.as_deref() == Some("n")));
    assert!(matches!(found[1], Constant::Value { value, .. } if *value == Literal::double(4.0)));
}

/// Each refusal of a constant names its parameter, its function, and its step,
/// and says what to do. The refusals of the null read `NULL` and `NA` as a
/// call does.
#[test]
fn a_constant_that_no_workflow_holds_is_refused() {
    let unheld = |u| refused("size", ConstantSpec::Unheld(u));
    assert_eq!(
        unheld(UnheldConstant::Function),
        "`size` of `fit()` in step `a` must be a constant, not a function; make the function a parameter of the workflow"
    );
    assert_eq!(
        unheld(UnheldConstant::Table),
        "`size` of `fit()` in step `a` must be a constant, not a table; make the table a parameter of the workflow"
    );
    assert_eq!(
        unheld(UnheldConstant::Object("lm".into())),
        "`size` of `fit()` in step `a` must be a constant, not an object of class `lm`; make the object a parameter of the workflow"
    );
    assert_eq!(
        unheld(UnheldConstant::Reads("lim".into())),
        "`size` of `fit()` in step `a` must be a constant, not an expression that reads `lim`, which has no value until the workflow runs; write the value itself, or add a step that computes it with a typed function"
    );
    assert_eq!(
        refused("size", ConstantSpec::Null),
        "`size` of `fit()` in step `a` must be a value, not NULL; give a value, or leave `size` out where it has a default"
    );
    assert_eq!(
        refused("seed", ConstantSpec::Null),
        "`seed` of `fit()` in step `a` must be a value of type double, not NULL; give a value, or leave `seed` out where it has a default"
    );
    let failed = ConstantSpec::Failed {
        text: "val(y)".into(),
        condition: "object 'y' not found".into(),
    };
    assert_eq!(
        refused("size", failed),
        "`size` of `fit()` in step `a` must be a constant, but `val(y)` failed: object 'y' not found; correct `val(y)`, or make its value a parameter of the workflow"
    );
    let two = Literal::List(vec![Literal::Character("1".into()); 2].into());
    let mixed = value(two, false, &[ConstantKind::Double, ConstantKind::Character]);
    assert_eq!(
        refused("size", mixed),
        "`size` of `fit()` in step `a` must be values of one kind, not double and character together; write each value in the same kind"
    );
    let raw = value(Literal::Raw(Box::default()), true, &[]);
    assert_eq!(
        refused("size", raw),
        "`size` of `fit()` in step `a` must be a logical, a number, a string, a date, a date-time, or a factor, not a raw vector; make the value a parameter of the workflow"
    );
    let text = value(
        Literal::Character("a".into()),
        true,
        &[ConstantKind::Character],
    );
    let text = refused("seed", text);
    assert!(text.contains("the constant for `seed`"), "{text}");
}

/// The refusals of a condition whose `val()` reads a name of the workflow or
/// fails.
#[test]
fn a_condition_whose_val_gives_no_constant_is_refused() {
    let read = condition_reads("lim");
    let failed = condition_failed("x > val(y)".into(), "object 'y' not found.\n".into());
    for (e, want) in [
        (
            read,
            "`val()` in a condition must read an object outside the workflow, not `lim`; write `lim` itself",
        ),
        (
            failed,
            "the condition `x > val(y)` failed: object 'y' not found; correct what its `val()` reads",
        ),
    ] {
        assert_eq!(e.code, "workflow_constant");
        assert_eq!(e.message_in(&RSyntax), want);
    }
}

/// The change of storage of a constant names its parameter, its function, and
/// its step.
#[test]
fn a_change_of_storage_names_the_step_and_the_parameter() {
    use crate::validate::{Change, Converted, Items};
    let mut c = Conversions::default();
    let named = Named::Step {
        step: "a".into(),
        function: "demo::fit".into(),
    };
    let change = Change {
        code: "stored_as_double",
        path: "/seed".into(),
        segments: vec![Segment::Field("seed".into())],
        converted: Converted::Doubles {
            count: 1,
            of: Items::Numbers,
        },
    };
    c.add(Subject::given_values(named), [change]);
    assert_eq!(
        c.record(&RSyntax, false).unwrap().render(&RSyntax),
        "Converted 1 value given to `fit()` in step `a`. [converted]\n  `seed`: an integer stored as a double [stored_as_double]"
    );
}

/// The null is a constant of an option that is no scalar, and a missing value
/// is one of an option of a scalar. Both read `NULL` and `NA` as a call does.
#[test]
fn a_null_is_a_constant_of_an_option() {
    let mut c = Constants {
        lookup: &both(),
        observed: Observed::R,
        params: &[],
        faults: Vec::new(),
        conversions: Conversions::default(),
    };
    let at = Place {
        line: 1,
        name: None,
    };
    let option = FieldType::of_option;
    let items = option(vec(FieldType::Logical, None, None, false).unwrap());
    let one = option(FieldType::Logical);
    let mut read = |ty: &FieldType, spec: Spec| {
        let of = For {
            at: &at,
            function: "demo::fit",
            param: "x",
            ty: Some(ty),
            names_columns: false,
        };
        c.constant(of, &spec, "")
    };
    let held = |ty: &FieldType, value| {
        Some(Constant::Value {
            ty: ty.clone(),
            value,
        })
    };
    let absent = held(&items, Literal::Null);
    assert_eq!(read(&items, ConstantSpec::Null), absent);
    assert_eq!(read(&one, ConstantSpec::Null), None);
    let missing = held(&one, Literal::Missing);
    assert_eq!(read(&one, value(Literal::Null, true, &[])), missing);
}

/// Every constant that no workflow holds is refused at once, and so is the
/// problem of a condition's reading.
#[test]
fn the_constants_are_one_phase() {
    let null = || Form::Constant(ConstantSpec::Null);
    let problem = DeclError::not_read("a loop");
    let when = Line {
        name: Some("b".into()),
        form: Form::If {
            condition: Err(problem),
            then: Box::new(Form::Name("a".into(), Found::Nothing)),
            otherwise: None,
        },
        text: "if".into(),
    };
    let found = sentences(built(vec![fit("a", null(), null()), when]).unwrap_err());
    let at: Vec<_> = found.iter().map(|f| (f.0, f.1.as_str())).collect();
    assert_eq!(
        at,
        [
            ("workflow_constant", "/steps/0/value/args/1/value/constant"),
            ("workflow_constant", "/steps/0/value/args/2/value/constant"),
            ("declaration_not_read", "/steps/1/value/condition"),
        ]
    );
}

/// The parts before the body are checked first, and every parameter has a
/// type.
#[test]
fn the_parts_of_the_call_come_before_the_body() {
    let of = |f: &dyn Fn(&mut WorkflowSpec<'static, LiteralRef<'static>>)| {
        let mut s = spec(Vec::new());
        f(&mut s);
        let mut all = sentences(workflow(s, Observed::R, &both()).unwrap_err());
        assert_eq!(all.len(), 1, "{all:?}");
        all.remove(0)
    };
    assert_eq!(of(&|s| s.name = None).0, "function_name_invalid");
    assert_eq!(
        of(&|s| s.description = TextSpec::Other).0,
        "description_invalid"
    );
    let bare = of(&|s| s.params = params([ParamSpec::Bare("x".into())]));
    let want = "`x` must have a type, as every parameter of a workflow does; write `x = arg(type_character())`, with the type that it takes";
    assert_eq!(
        bare,
        ("workflow_param_untyped", "/params/0".into(), want.into())
    );
    let open = of(&|s| s.params = params([ParamSpec::Open]));
    assert_eq!(open.0, "workflow_param_untyped");
    assert_eq!(of(&|_| ()).0, "workflow_form");
}

/// A value with a sensitive field and one above 64 KiB are refused, whether a
/// host or a document gives the workflow.
#[test]
fn a_sensitive_value_and_a_large_one_are_refused() {
    let lookup = beside(
        crate::rules::DocumentSet::from_json(
            &[r#"{"$ir": 1, "namespace": "demo", "types": [
                {"kind": "struct", "name": "Key", "version": 1, "fields": [
                    {"name": "token", "type": {"kind": "character"}, "sensitive": true}]},
                {"kind": "struct", "name": "Login", "version": 1, "fields": [
                    {"name": "keys", "type": {"kind": "vec", "element": {"kind": "named", "name": "demo::Key"}}}]}]}"#],
            &crate::rules::NoLookup,
        )
        .unwrap(),
    );
    let login = FieldType::Named {
        name: q("demo::Login"),
    };
    let found = unheld_value(&login, &Literal::Record(Box::default()), &lookup);
    let sensitive = ConstantFault::Sensitive {
        ty: q("demo::Key"),
        field: "token".into(),
    };
    assert_eq!(found, Some(sensitive.clone()));
    let held = Literal::Concrete {
        ty: q("demo::Key"),
        value: Box::new(Literal::Record(Box::default())),
    };
    let any = FieldType::Logical;
    assert_eq!(unheld_value(&any, &held, &lookup), Some(sensitive));
    let text = |n: usize| Literal::Character("a".repeat(n).into());
    assert_eq!(unheld_value(&any, &text(60_000), &lookup), None);
    assert!(matches!(
        unheld_value(&any, &text(70_000), &lookup),
        Some(ConstantFault::Size(n)) if n > 70_000
    ));
}
