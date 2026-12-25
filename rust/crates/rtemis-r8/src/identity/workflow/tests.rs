use super::*;
use crate::ir::{
    Double, DoubleType, FieldType, IntegerType, Literal, Logic, Operator, ParamDef, RuleDef,
};
use crate::name::{Name, QualifiedName};

fn name(s: &str) -> Name {
    Name::new(s).unwrap()
}

fn q(s: &str) -> QualifiedName {
    QualifiedName::parse(s).unwrap()
}

fn path(names: &[&str]) -> FieldPath {
    FieldPath::new(names).unwrap()
}

fn call(callee: Callee, args: Vec<(&str, Argument)>) -> Action {
    let args = args.into_iter().map(|(n, a)| (n.into(), a)).collect();
    Action::Call(StepCall { callee, args })
}

fn step(s: &str, value: StepValue) -> Step {
    let name = name(s);
    Step { name, value }
}

fn rule(invariant: Logic) -> RuleDef {
    RuleDef {
        id: None,
        invariant,
        when: None,
        description: None,
        inherited_from: None,
    }
}

fn workflow(steps: Vec<Step>) -> WorkflowDef {
    WorkflowDef {
        name: name("w"),
        description: String::new(),
        params: vec![ParamDef::Name("x".into())],
        positional: None,
        return_type: None,
        rules: Vec::new(),
        steps,
        reached: Vec::new(),
    }
}

/// The workflow of the one step `a`, a call of `p::f` with `x` as given.
fn of_argument(x: Argument) -> WorkflowDef {
    let action = call(Callee::Function(q("p::f")), vec![("x", x)]);
    workflow(vec![step("a", StepValue::Always(action))])
}

fn constant(c: Constant) -> WorkflowDef {
    of_argument(Argument::Constant(c))
}

fn value(ty: FieldType, value: Literal) -> Constant {
    Constant::Value { ty, value }
}

fn integer() -> Constant {
    value(
        FieldType::Integer(IntegerType::default()),
        Literal::Integer(1),
    )
}

fn double(x: f64) -> Constant {
    let x = Double::constant(x).unwrap();
    value(FieldType::Double(DoubleType::default()), Literal::Double(x))
}

/// Asserts that no two of `defs` have one digest.
fn distinct(defs: &[WorkflowDef]) {
    for (i, a) in defs.iter().enumerate() {
        for b in &defs[i + 1..] {
            assert_ne!(workflow_digest(a), workflow_digest(b), "{a:?}\n{b:?}");
        }
    }
}

/// The bytes of a count or of a length.
fn n(count: u64) -> Vec<u8> {
    count.to_le_bytes().to_vec()
}

/// The bytes of a string: its length, then its bytes.
fn s(text: &str) -> Vec<u8> {
    [n(text.len() as u64), text.as_bytes().to_vec()].concat()
}

/// `a <- f(x = x$id, na.rm = TRUE)`, `b <- if (x) question(logical, show = a)`,
/// and `c <- if (x) E@V() else a`.
#[test]
fn the_form_of_a_workflow_is_its_tagged_bytes() {
    let under = |then, otherwise| StepValue::If {
        condition: Logic::Path(path(&["x"])),
        then,
        otherwise,
    };
    let question = Action::Question(QuestionDef {
        ty: FieldType::Logical,
        show: Some(path(&["a"])),
    });
    let args = vec![
        ("x", Argument::Source(path(&["x", "id"]))),
        (
            "na.rm",
            Argument::Constant(value(FieldType::Logical, Literal::Logical(true))),
        ),
    ];
    let mut def = workflow(vec![
        step(
            "a",
            StepValue::Always(call(Callee::Function(q("p::f")), args)),
        ),
        step("b", under(Branch::Action(question), None)),
        step(
            "c",
            under(
                Branch::Action(call(Callee::Variant(q("p::E"), name("V")), Vec::new())),
                Some(Branch::Earlier(path(&["a"]))),
            ),
        ),
    ]);
    def.positional = Some(1);
    def.return_type = Some(FieldType::Logical);
    let x = [vec![6], n(1), s("x")].concat();
    let want = [
        b"R8WD".to_vec(),
        s("w"),
        // One parameter of its name alone, one positional, the return type
        // `logical`, no rule, and three steps.
        [n(1), vec![0], s("x")].concat(),
        [vec![1], n(1), vec![1, 1], n(0), n(3)].concat(),
        // `a`: always, a call of a function with two arguments, a path of two
        // names and the constant value `TRUE`, its type before its literal.
        [s("a"), vec![0, 0, 0], s("p::f"), n(2)].concat(),
        [s("x"), vec![0], n(2), s("x"), s("id")].concat(),
        [s("na.rm"), vec![1, 0, 1, 1, 1]].concat(),
        // `b`: under the condition `x`, a question of a logical that shows
        // `a`, its flags, and no `otherwise`.
        [s("b"), vec![1], x.clone(), vec![1, 1, 1], n(1), s("a")].concat(),
        vec![0, 0],
        // `c`: under the condition `x`, a variant without arguments, and
        // otherwise the step `a`.
        [s("c"), vec![1], x, vec![0, 3], s("p::E"), s("V"), n(0)].concat(),
        [vec![1, 2], n(1), s("a")].concat(),
    ]
    .concat();
    assert_eq!(workflow_preimage(&def), want);
    assert_eq!(workflow_digest(&def), Digest::of(&want));
}

/// The names and the order of the steps, the stated return type, the count of
/// positional parameters, and the rules are part of the digest; the
/// description is not.
#[test]
fn the_digest_reads_each_member_but_the_description() {
    let same = || StepValue::Always(call(Callee::Function(q("p::f")), Vec::new()));
    let base = workflow(vec![step("a", same()), step("b", same())]);
    let changed = |f: &dyn Fn(&mut WorkflowDef)| {
        let mut def = base.clone();
        f(&mut def);
        def
    };
    let described = changed(&|d| d.description = "Cleans.".into());
    assert_ne!(base, described);
    assert_eq!(workflow_digest(&base), workflow_digest(&described));
    distinct(&[
        base.clone(),
        changed(&|d| d.name = name("v")),
        changed(&|d| d.params.push("y".into())),
        changed(&|d| d.positional = Some(1)),
        changed(&|d| d.return_type = Some(FieldType::Logical)),
        changed(&|d| d.rules.push(rule(Logic::Path(path(&["x"]))))),
        changed(&|d| d.steps[1].name = name("c")),
        changed(&|d| d.steps.reverse()),
    ]);
}

/// Each kind of callee, of argument, and of constant over the same names, the
/// same expression, or the same value gives another digest.
#[test]
fn the_kind_of_each_part_is_part_of_the_digest() {
    let action = |a| workflow(vec![step("a", StepValue::Always(a))]);
    distinct(
        &[
            Callee::Function(q("p::f")),
            Callee::Generic(q("p::f")),
            Callee::Struct(q("p::f")),
            Callee::Variant(q("p::f"), name("V")),
        ]
        .map(|c| action(call(c, Vec::new()))),
    );
    let question = |show| {
        let ty = FieldType::Logical;
        action(Action::Question(QuestionDef { ty, show }))
    };
    distinct(&[question(None), question(Some(path(&["x"])))]);

    let expr = Logic::Call {
        op: Operator::Lt,
        args: [Logic::Path(path(&["x"])), Logic::Integer(1)].into(),
    };
    let calc = |ty, names: Option<&str>| {
        Constant::Calc(CalcDef {
            expr: expr.clone(),
            ty,
            names: names.map(|n| vec![n.into()]),
        })
    };
    let source = || Argument::Source(path(&["x"]));
    distinct(&[
        of_argument(source()),
        of_argument(Argument::Function(q("p::g"))),
        of_argument(Argument::Named(vec![("x".into(), source())])),
        constant(integer()),
        constant(double(1.0)),
        constant(Constant::Rule(rule(expr.clone()))),
        constant(Constant::Each(expr.clone())),
        constant(calc(None, None)),
        constant(calc(Some(FieldType::Logical), None)),
        constant(calc(None, Some("y"))),
        constant(Constant::Type(FieldType::Logical)),
        constant(Constant::List(vec![(None, integer())])),
        constant(Constant::List(vec![(Some("y".into()), integer())])),
    ]);
}

/// Two values that print alike and differ in type have two digests: `1L` and
/// `1`, `c(1, 2)` and `list(1, 2)`, an ordered and an unordered factor of the
/// same levels, and two structs whose fields hold equal values. One value at
/// parameters of two types has two digests.
#[test]
fn the_type_of_a_constant_is_part_of_the_digest() {
    let items = || {
        let of = |x| Literal::Double(Double::constant(x).unwrap());
        Literal::List([of(1.0), of(2.0)].into())
    };
    let vec_of_doubles = |min_length| FieldType::Vec {
        element: Box::new(FieldType::Double(DoubleType::default())),
        min_length,
        max_length: None,
        unique: false,
    };
    let factor = |ordered| {
        let levels: Box<[Box<str>]> = ["a".into(), "b".into()].into();
        let ty = FieldType::Factor {
            levels,
            ordered,
            missing: false,
        };
        let read = Literal::from_tree(
            &crate::tree::Tree::Array([crate::tree::Tree::Str("a".into())].into()),
            &ty,
            &crate::rules::NoLookup,
        );
        value(ty, read.unwrap())
    };
    let of_struct = |name| {
        let ty = FieldType::Named { name: q(name) };
        value(
            ty,
            Literal::Record([("x".into(), Literal::Integer(1))].into()),
        )
    };
    let each = [
        vec![integer(), double(1.0)],
        vec![
            value(vec_of_doubles(None), items()),
            value(vec_of_doubles(Some(1)), items()),
            Constant::List(vec![(None, double(1.0)), (None, double(2.0))]),
        ],
        vec![factor(true), factor(false)],
        vec![of_struct("p::A"), of_struct("p::B")],
    ];
    for constants in each {
        distinct(&constants.into_iter().map(constant).collect::<Vec<_>>());
    }
}
