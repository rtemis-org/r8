use super::super::body::read_body;
use super::super::body::tests::*;
use super::super::body::{Body, Found, Line};
use super::*;
use crate::ir::Logic;
use crate::ir::build::Form as F;
use crate::problem::RSyntax;
use crate::rules::DocumentSet;

/// The workflow `demo::w` of the parameter `file`, whose steps are `steps` in
/// their document form.
fn workflow(steps: &str) -> IrDocument {
    let text = format!(
        r#"{{"$ir": 1, "namespace": "demo", "workflows": [{{"name": "w",
            "params": [{{"name": "file", "type": {{"kind": "double"}}}}], "steps": {steps}}}]}}"#
    );
    IrDocument::from_json(&text, &both()).unwrap()
}

/// The refusals of `steps`, each as its code, its path, and its sentence in R.
fn found(steps: &str) -> Vec<(&'static str, String, String)> {
    let doc = workflow(steps);
    (check_steps(&doc.workflows[0], &doc, &both(), "").into_iter())
        .map(|e| (e.code, e.path.clone(), e.message_in(&RSyntax)))
        .collect()
}

/// `{"name": name, "value": value}`.
fn step(name: &str, value: &str) -> String {
    format!(r#"{{"name": "{name}", "value": {value}}}"#)
}

/// A call of the kind `kind` with the arguments `args`.
fn calls(kind: &str, name: &str, args: &[(&str, &str)]) -> String {
    let args: Vec<String> = args.iter().map(|(n, v)| step(n, v)).collect();
    format!(
        r#"{{"kind": "call", "callee": {{"kind": "{kind}", "name": "{name}"}}, "args": [{}]}}"#,
        args.join(", ")
    )
}

fn source(name: &str) -> String {
    format!(r#"{{"kind": "source", "path": ["{name}"]}}"#)
}

fn constant(ty: &str, value: &str) -> String {
    format!(
        r#"{{"kind": "constant", "constant": {{"kind": "value", "type": {{"kind": "{ty}"}}, "value": {value}}}}}"#
    )
}

/// `demo::fit(x = file, size = file)`, then `args`.
fn fits(args: &[(&str, &str)]) -> String {
    let file = source("file");
    let mut all = vec![("x", &*file), ("size", &*file)];
    all.extend(args);
    calls("function", "demo::fit", &all)
}

/// The one refusal of the step `x` of the value `value`.
fn one_of(value: &str, code: &str, path: &str) -> String {
    let mut all = found(&format!("[{}]", step("x", value)));
    assert_eq!(all.len(), 1, "{all:?}");
    let (c, p, text) = all.remove(0);
    let path = format!("/steps/0/value{path}");
    assert_eq!((c, p.as_str()), (code, path.as_str()), "{text}");
    text
}

/// Each fault that a body and a typed declaration can both hold has one code
/// and one path, whichever holds it.
#[test]
fn a_body_and_a_declaration_have_the_same_refusal_of_a_fault() {
    let file = || name("file");
    let src = source("file");
    let s = |n: &str| source(n);
    let fit_of = |args: Vec<(&str, Form<i32>)>| {
        let mut all = vec![("x", file(), "file"), ("size", file(), "file")];
        all.extend(args.into_iter().map(|(n, f)| (n, f, "a")));
        fit(all)
    };
    let to = |n: &str, v: &str, text: String| {
        let found = match v {
            "function" => Found::Function(q(n)),
            "generic" => Found::Generic {
                trait_name: q("demo::Shape"),
                method: "rim".into(),
            },
            _ => Found::Type(q(n)),
        };
        (call(n, found, vec![]), text)
    };
    let callee = |kind: &str, n: &str| to(n, kind, calls(kind, n, &[]));
    let over = |f: Form<i32>, args: Vec<(&str, Form<i32>)>| {
        let args = args.into_iter().map(|(n, f)| (n, f, "a")).collect();
        let args = ("args", list(args), "a");
        map(vec![("x", file(), "file"), ("f", f, "f"), args])
    };
    let mapped = |f: &str, args: &str| {
        let named = format!(r#"{{"kind": "named", "args": [{args}]}}"#);
        calls(
            "generic",
            "R8::map",
            &[("x", &src), ("f", f), ("args", &named)],
        )
    };
    let function_of = |n: &str| format!(r#"{{"kind": "function", "name": "{n}"}}"#);
    let asked = |show: &str| {
        format!(
            r#"{{"kind": "question", "type": {{"kind": "named", "name": "demo::Dose"}}, "show": ["{show}"]}}"#
        )
    };
    let dose = F::Name("Dose".into(), Found::Type(q("demo::Dose")));
    let cases: Vec<(&str, (Form<i32>, String))> = vec![
        ("an undeclared function", callee("function", "demo::tidy")),
        ("no return type", callee("function", "demo::log_it")),
        ("a generic without one", callee("generic", "demo::rim")),
        ("a table type", callee("struct", "demo::Cohort")),
        ("an enum", callee("struct", "demo::Kernel")),
        (
            "the step itself",
            (
                fit_of(vec![("seed", name("x"))]),
                fits(&[("seed", &s("x"))]),
            ),
        ),
        (
            "a later step",
            (
                fit_of(vec![("seed", name("y"))]),
                fits(&[("seed", &s("y"))]),
            ),
        ),
        (
            "an unknown name",
            (
                fit_of(vec![("seed", name("z"))]),
                fits(&[("seed", &s("z"))]),
            ),
        ),
        (
            "a function as a value",
            (
                fit_of(vec![("seed", function("fit"))]),
                fits(&[("seed", &function_of("demo::fit"))]),
            ),
        ),
        (
            "an unmatched argument",
            (fit_of(vec![("sed", file())]), fits(&[("sed", &src)])),
        ),
        (
            "one given twice",
            (fit_of(vec![("size", file())]), fits(&[("size", &src)])),
        ),
        (
            "one left out",
            (
                fit(vec![("x", file(), "file")]),
                calls("function", "demo::fit", &[("x", &src)]),
            ),
        ),
        (
            "a constructor for `map`",
            (
                over(dose.clone(), vec![]),
                mapped(&function_of("demo::Dose"), ""),
            ),
        ),
        (
            "an undeclared function for `map`",
            (
                over(function("tidy"), vec![]),
                mapped(&function_of("demo::tidy"), ""),
            ),
        ),
        ("a step for `f`", (over(file(), vec![]), mapped(&src, ""))),
        (
            "an unknown name in `args`",
            (
                over(function("fit"), vec![("size", name("z"))]),
                mapped(&function_of("demo::fit"), &step("size", &s("z"))),
            ),
        ),
        (
            "what a question shows",
            (
                with(
                    "question",
                    Found::Question,
                    vec![("", dose, "Dose"), ("show", name("z"), "z")],
                ),
                asked("z"),
            ),
        ),
    ];
    let last = fits(&[]);
    for (what, (form, typed)) in cases {
        for side in [false, true] {
            let (form, typed) = if side {
                let condition = r#"{"kind": "if", "condition": true, "then": "#;
                (when(form.clone(), None), format!("{condition}{typed}}}"))
            } else {
                (form.clone(), typed.clone())
            };
            let lines: [Line<i32>; 2] = [line("x", form), line("y", fit_of(vec![]))];
            let body: Vec<(&str, String)> = (refusals(&lines, &RSyntax).into_iter())
                .map(|r| (r.0, r.1))
                .collect();
            let steps = format!("[{}, {}]", step("x", &typed), step("y", &last));
            let steps: Vec<(&str, String)> =
                found(&steps).into_iter().map(|r| (r.0, r.1)).collect();
            assert_eq!(body.len(), 1, "{what}: {body:?}");
            assert_eq!(steps, body, "{what}");
        }
    }
    // The names of steps, and a workflow without one.
    let named = |names: [&str; 2]| {
        let lines = names.map(|n| line(n, fit_of(vec![])));
        let steps = names.map(|n| step(n, &last)).join(", ");
        let body = read_body(
            &Body::new(lines.to_vec()),
            &["file".into()],
            &both(),
            &|_| None,
        )
        .unwrap_err();
        let body: Vec<_> = body.into_iter().map(|e| (e.code, e.path)).collect();
        let typed: Vec<_> = (found(&format!("[{steps}]")).into_iter())
            .map(|r| (r.0, r.1))
            .collect();
        assert_eq!((typed.len(), &typed), (1, &body));
    };
    named(["a", "a"]);
    named(["file", "a"]);
    let empty = found("[]").remove(0);
    assert_eq!((empty.0, &*empty.1), ("workflow_form", "/steps"));
}

/// A step may call a function, a constructor, one of R8's own generics, and
/// `map` with the arguments of its function.
#[test]
fn the_steps_of_a_declaration_pass() {
    let (file, raw) = (source("file"), source("raw"));
    let named = format!(
        r#"{{"kind": "named", "args": [{}, {}]}}"#,
        step("size", &file),
        step("seed", &constant("double", "2"))
    );
    let fit = r#"{"kind": "function", "name": "demo::fit"}"#;
    let steps = [
        step("raw", &fits(&[("seed", &constant("double", "3"))])),
        step("dose", &calls("struct", "demo::Dose", &[("mg", &raw)])),
        step(
            "more",
            &calls(
                "function",
                "demo::clean",
                &[("x", &raw), ("n", &raw), ("by", &file)],
            ),
        ),
        step(
            "all",
            &calls(
                "generic",
                "R8::map",
                &[("x", &raw), ("f", fit), ("args", &named)],
            ),
        ),
        step("area", &calls("generic", "demo::area_of", &[("x", &raw)])),
        step(
            "last",
            r#"{"kind": "if", "condition": true, "then": {"kind": "earlier", "path": ["dose", "mg"]}}"#,
        ),
    ];
    assert_eq!(found(&format!("[{}]", steps.join(", "))), []);
}

/// A generic is named by its method's identifier: one method of a trait that
/// has two, and a replacement method, whose trait has the identifier's name.
#[test]
fn a_generic_is_found_by_the_identifier_of_its_method() {
    let docs = both();
    let method = |n: &str| generic_method(&q(n), &docs).map(|m| m.name.to_string());
    assert_eq!(method("demo::area_of").as_deref(), Some("area.of"));
    assert_eq!(method("demo::rim").as_deref(), Some("rim"));
    assert_eq!(method("demo::with_unit").as_deref(), Some("unit<-"));
    assert_eq!(method("R8::map").as_deref(), Some("map"));
    assert_eq!(method("demo::Shape"), None);
    let x = source("file");
    let unit = |args: &[(&str, &str)]| calls("generic", "demo::with_unit", args);
    let steps = format!("[{}]", step("x", &unit(&[("x", &x), ("value", &x)])));
    assert_eq!(found(&steps), []);
    one_of(&unit(&[("x", &x)]), "workflow_argument", "");
}

/// A constant satisfies its stated type, then the type of its parameter; one
/// for `...` or for a parameter without a type, its stated type alone.
#[test]
fn a_constant_is_checked_against_its_type_and_the_parameters() {
    let at = |p: &str, c: &str| fits(&[(p, c)]);
    let path = "/args/2/value/constant/value";
    let text = one_of(
        &at("seed", &constant("character", "\"a\"")),
        "workflow_constant",
        path,
    );
    assert!(text.starts_with("the constant for `seed`"), "{text}");
    let to_clean = |c: &str| {
        let file = source("file");
        calls(
            "function",
            "demo::clean",
            &[("x", c), ("n", &file), ("by", c)],
        )
    };
    let steps = format!(
        "[{}]",
        step("x", &to_clean(&constant("character", "\"a\"")))
    );
    assert_eq!(found(&steps), []);
    // The typed value is outside its own type.
    let mut doc = workflow(&format!(
        "[{}]",
        step("x", &to_clean(&constant("double", "1")))
    ));
    let StepValue::Always(Action::Call(c)) = &mut doc.workflows[0].steps[0].value else {
        unreachable!("a call")
    };
    let wrong = Argument::Constant(Constant::Value {
        ty: FieldType::Logical,
        value: crate::ir::Literal::Integer(2),
    });
    c.args[0].1 = Argument::Constant(Constant::List(vec![(
        None,
        match &wrong {
            Argument::Constant(c) => c.clone(),
            _ => unreachable!("a constant"),
        },
    )]));
    c.args[2].1 = wrong;
    let paths: Vec<String> = (check_steps(&doc.workflows[0], &doc, &both(), "").into_iter())
        .map(|e| format!("{} {}", e.code, e.path))
        .collect();
    assert_eq!(
        paths,
        [
            "workflow_constant /steps/0/value/args/0/value/constant/items/0/constant/value",
            "workflow_constant /steps/0/value/args/2/value/constant/value",
        ]
    );
    // What no type of a value holds, for a parameter with a type.
    let ty = r#"{"kind": "constant", "constant": {"kind": "type", "type": {"kind": "date"}}}"#;
    assert_eq!(
        one_of(
            &at("seed", ty),
            "workflow_argument",
            "/args/2/value/constant"
        ),
        "`seed` of `fit()` in step `x` must be a value of type double, not a type"
    );
}

/// A type that a question or a constant names is a declared one.
#[test]
fn a_type_of_a_step_is_declared() {
    let ask = r#"{"kind": "question", "type": {"kind": "named", "name": "other::Gone"}}"#;
    assert_eq!(
        one_of(ask, "workflow_argument", "/type"),
        "the type in step `x` must be a declared type, not `other::Gone`, which is not declared; declare it before the workflow"
    );
}

/// The arguments that `map` gives its function are matched with the function's
/// parameters after the first.
#[test]
fn the_arguments_of_a_mapped_function_match_its_parameters() {
    let file = source("file");
    let fit = r#"{"kind": "function", "name": "demo::fit"}"#;
    let mapped = |args: &[&str]| {
        let args: Vec<String> = args.iter().map(|n| step(n, &file)).collect();
        let named = format!(r#"{{"kind": "named", "args": [{}]}}"#, args.join(", "));
        calls(
            "generic",
            "R8::map",
            &[("x", &file), ("f", fit), ("args", &named)],
        )
    };
    let args = "/args/2/value";
    let missing = "step `x` must give `size` to `fit()`, which has no default for it; add `size = ...` to `args` of `r8map()`";
    assert_eq!(
        one_of(&mapped(&["seed"]), "workflow_argument", args),
        missing
    );
    let bare = calls("generic", "R8::map", &[("x", &file), ("f", fit)]);
    assert_eq!(one_of(&bare, "workflow_argument", ""), missing);
    let second = format!("{args}/args/1");
    assert_eq!(
        one_of(&mapped(&["size", "x"]), "workflow_argument", &second),
        "step `x` must give `x` to `fit()` once, not twice; remove one of the two arguments"
    );
    let text = one_of(&mapped(&["size", "sed"]), "workflow_argument", &second);
    assert!(text.contains("`seed`"), "{text}");
    let known_at_the_run = calls(
        "generic",
        "R8::map",
        &[("x", &file), ("f", fit), ("args", &file)],
    );
    assert_eq!(found(&format!("[{}]", step("x", &known_at_the_run))), []);
}

/// The refusal of an undeclared function suggests the declared one whose name
/// in the host is nearest, within the namespace that the name states.
#[test]
fn an_undeclared_function_has_the_nearest_declared_one() {
    let refused = |function: &str| {
        let lines = [line("x", call(function, Found::Nothing, vec![]))];
        one(&lines, "workflow_callee", "/steps/0/value/callee")
    };
    let must = "step `x` must call a typed function, a generic, or a constructor, not ";
    let declare = "declare it with new_function() before the workflow";
    let near = |written: &str, near: &str| {
        format!(
            "{must}`{written}()`, which is not declared; use `{near}()`, whose name is nearest, or {declare}"
        )
    };
    assert_eq!(refused("r8fliter"), near("r8fliter", "r8filter"));
    assert_eq!(refused("cleann"), near("cleann", "demo::clean"));
    assert_eq!(refused("demo::cleann"), near("demo::cleann", "demo::clean"));
    assert!(!refused("other::cleann").contains("nearest"));
    let typed = calls("function", "demo::cleann", &[]);
    assert_eq!(
        one_of(&typed, "workflow_callee", "/callee"),
        near("demo::cleann", "demo::clean")
    );
    // `f` of `map` takes a function, so no constructor is suggested.
    let over = |f: &str| map(vec![("x", name("file"), "file"), ("f", name(f), f)]);
    let mapped = |f: &str| {
        one(
            &[line("x", over(f))],
            "workflow_callee",
            "/steps/0/value/args/1/value",
        )
    };
    assert!(mapped("cleann").contains("use `demo::clean()`"));
    assert!(!mapped("Dosee").contains("nearest"));
}

/// `R8::{verb}(x = {x}, {param} = {constant})`, a constant by its document form.
fn over(kind: &str, verb: &str, x: &str, args: &[(&str, &str)]) -> String {
    let x = source(x);
    let mut all = vec![("x", &*x)];
    all.extend(args);
    calls(kind, &format!("R8::{verb}"), &all)
}

/// A constant of the kind `kind` whose other members are `members`.
fn constant_of(kind: &str, members: &str) -> String {
    format!(r#"{{"kind": "constant", "constant": {{"kind": "{kind}", {members}}}}}"#)
}

fn names(names: &str) -> String {
    constant_of(
        "value",
        &format!(
            r#""type": {{"kind": "vec", "element": {{"kind": "character"}}}}, "value": {names}"#
        ),
    )
}

/// `rule(column > 1)`.
fn above(column: &str) -> String {
    constant_of(
        "rule",
        &format!(r#""rule": {{"invariant": {{">": [{{"val": ["{column}"]}}, 1]}}}}"#),
    )
}

/// The refusals of `steps` after `all`, an answer of the type `demo::Cohort`,
/// whose one column is `age`, and `any`, one of any table.
fn over_tables(steps: &[String]) -> Vec<(&'static str, String, String)> {
    let asked = |ty: &str| format!(r#"{{"kind": "question", "type": {ty}}}"#);
    let mut all = vec![
        step(
            "all",
            &asked(r#"{"kind": "named", "name": "demo::Cohort"}"#),
        ),
        step("any", &asked(r#"{"kind": "dyn", "trait": "R8::Table"}"#)),
    ];
    all.extend_from_slice(steps);
    found(&format!("[{}]", all.join(", ")))
}

/// The sentence of the one refusal of the step `x` over a table, at `path`
/// below its value.
fn over_table(value: &str, path: &str) -> String {
    let mut all = over_tables(&[step("x", value)]);
    assert_eq!(all.len(), 1, "{all:?}");
    let (code, at, text) = all.remove(0);
    assert_eq!(
        (code, at),
        ("workflow_argument", format!("/steps/2/value{path}")),
        "{text}"
    );
    text
}

/// A constant that names columns, or reads them, fits the columns that the
/// table has, where these are known.
#[test]
fn a_constant_fits_the_columns_of_a_step() {
    let constant = "/args/1/value/constant";
    let select = |x: &str, n: &str| over("generic", "select", x, &[("columns", &names(n))]);
    let filter = |x: &str, rule: &str| over("function", "filter", x, &[("rule", rule)]);
    assert_eq!(
        over_table(&select("all", r#"["age", "dose"]"#), constant),
        "`columns` of `r8select()` in step `x` must name columns of `all`, not `dose`; use `age`"
    );
    assert_eq!(
        over_table(&select("all", r#"["Age"]"#), constant),
        "`columns` of `r8select()` in step `x` must name columns of `all`, not `Age`; use `age`, whose name is nearest"
    );
    assert_eq!(
        over_table(&filter("all", &above("dose")), constant),
        "`rule` of `r8filter()` in step `x` must name columns of `all`, not `dose`; use `age`"
    );
    let text = constant_of(
        "rule",
        r#""rule": {"invariant": {"===": [{"val": ["age"]}, "a"]}}"#,
    );
    assert_eq!(
        over_table(
            &filter("all", &text),
            &format!("{constant}/rule/invariant/===")
        ),
        "`rule` of `r8filter()` in step `x` must fit the columns of `all`: `==` must compare two values of one type, not a number and a string, which are never equal"
    );
    let each = constant_of("each", r#""expr": {"each": ["names", ["dose"]]}"#);
    let each = over("generic", "drop", "all", &[("columns", &each)]);
    let refused = over_table(&each, &format!("{constant}/expr/each/1/0"));
    assert!(
        refused.contains("must fit the columns of `all`: `dose` is not a column"),
        "{refused}"
    );
    // The list of the columns of a table, and a table without one.
    let use_of = |columns: &str| {
        let first = step("a", &select("any", columns));
        let all = over_tables(&[first, step("x", &select("a", r#"["dose"]"#))]);
        assert_eq!(all.len(), 1, "{all:?}");
        let must = "`columns` of `r8select()` in step `x` must name columns of `a`, not `dose`; ";
        all[0].2.strip_prefix(must).unwrap().to_string()
    };
    assert_eq!(use_of(r#"["p", "q", "r"]"#), "use `p`, `q`, or `r`");
    assert_eq!(
        use_of(r#"["p", "q", "r", "s", "t", "u", "v"]"#),
        "use `p`, `q`, `r`, `s`, `t`, or 2 others"
    );
    assert_eq!(
        use_of("[]"),
        "`a` has no columns, so change `a` to have `dose`"
    );
    let passes = [
        step("a", &select("all", r#"["age"]"#)),
        step("b", &filter("all", &above("age"))),
        step("c", &select("any", r#"["dose"]"#)),
        step("d", &filter("any", &above("dose"))),
        step("e", &filter("c", &above("dose"))),
    ];
    assert_eq!(over_tables(&passes), []);
}

/// A value of the workflow in a condition has a type that the condition takes, which each
/// refusal states, and one of an unknown type or over unknown columns is checked at the run.
#[test]
fn a_value_in_a_condition_has_a_type_that_the_condition_takes() {
    let asked = |name: &str, ty: &str| {
        let question = format!(r#"{{"kind": "question", "type": {ty}}}"#);
        step(name, &question)
    };
    let first_steps = || {
        vec![
            asked("word", r#"{"kind": "character"}"#),
            asked("count", r#"{"kind": "integer"}"#),
            asked("day", r#"{"kind": "date"}"#),
            asked(
                "counts",
                r#"{"kind": "vec", "element": {"kind": "integer"}}"#,
            ),
            asked("days", r#"{"kind": "named", "name": "demo::Visits"}"#),
        ]
    };
    let rule = |e: &str| constant_of("rule", &format!(r#""rule": {{"invariant": {e}}}"#));
    let filter = |x: &str, e: &str| over("function", "filter", x, &[("rule", &rule(e))]);
    let compared = |op: &str, column: &str, source: &str| {
        format!(r#"{{"{op}": [{{"val": ["{column}"]}}, {{"source": ["{source}"]}}]}}"#)
    };
    let refusals = |x: &str, e: &str| {
        let mut all = first_steps();
        all.push(step("x", &filter(x, e)));
        over_tables(&all)
    };
    for (x, e) in [
        ("all", compared(">=", "age", "file")),
        ("all", compared(">=", "age", "count")),
        ("all", compared("in", "age", "counts")),
        ("days", compared(">=", "day", "day")),
        ("days", compared(">=", "day", "word")),
        ("days", compared("===", "arm", "word")),
        ("any", compared(">=", "age", "word")),
    ] {
        assert_eq!(refusals(x, &e), [], "{e}");
    }
    let one = |x: &str, e: &str| {
        let mut all = refusals(x, e);
        assert_eq!(all.len(), 1, "{all:?}");
        let (code, path, text) = all.remove(0);
        assert!(path.starts_with("/steps/7/value/args/1/value"), "{path}");
        (code, text)
    };
    let unfit = format!(
        r#"{{"and": [{}, {}]}}"#,
        compared("<", "age", "file"),
        compared(">=", "age", "word")
    );
    assert_eq!(
        one("all", &unfit),
        (
            "workflow_type_mismatch",
            "`val(word)` in `rule` of `r8filter()` in step `x` must have a type that `age >= val(word)` takes, not character; change the type of the step `word`, or the expression".into()
        )
    );
    let (code, text) = one("days", &compared(">=", "day", "count"));
    assert_eq!(code, "workflow_type_mismatch");
    assert!(
        text.contains("`day >= val(count)` takes, not integer"),
        "{text}"
    );
    // A table is no value of an expression, whatever the columns are.
    let (code, text) = one("any", &compared(">=", "age", "all"));
    assert_eq!(code, "workflow_type_mismatch");
    assert!(
        text.contains("must be a logical, a number, a string"),
        "{text}"
    );
    let (code, _) = one("all", &compared(">=", "age", "gone"));
    assert_eq!(code, "workflow_source");
    // The `skip_missing` of an aggregate takes a logical, in a calculation as well.
    let skipping = |flag: &str| {
        let mean = format!(
            r#"{{"mean": [{{"na_rm_if": [{{"source": ["{flag}"]}}, {{"val": ["age"]}}]}}]}}"#
        );
        (format!(r#"{{">": [{{"val": ["age"]}}, {mean}]}}"#), mean)
    };
    let asks_flag = |of: &dyn Fn(&str) -> String| {
        let mut all = first_steps();
        all.push(asked("flag", r#"{"kind": "logical"}"#));
        all.push(step("x", &of("flag")));
        over_tables(&all)
    };
    let filtered = |table: &str, flag: &str| filter(table, &skipping(flag).0);
    let mapped = |flag: &str| {
        let column = r#"{"val": ["age"]}"#;
        let calc = constant_of(
            "calc",
            &format!(
                r#""expr": {}"#,
                skipping(flag).1.replace(column, r#"{"each": []}"#)
            ),
        );
        over("generic", "map", "all", &[("f", &calc)])
    };
    assert_eq!(asks_flag(&|flag| filtered("all", flag)), []);
    assert_eq!(asks_flag(&mapped), []);
    for wrong in [
        filtered("all", "count"),
        filtered("any", "count"),
        mapped("count"),
    ] {
        let refused = asks_flag(&|_| wrong.clone());
        assert_eq!(refused.len(), 1, "{refused:?}");
        assert_eq!(refused[0].0, "workflow_type_mismatch");
        let (_, _, text) = &refused[0];
        assert!(text.contains("must be logical for `mean("), "{text}");
        let end =
            "na.rm = val(count))`, not integer; change the type of the step `count` to logical";
        assert!(text.ends_with(end), "{text}");
    }
    // A wrong part without a value of the workflow has its own refusal.
    let other = format!(
        r#"{{"and": [{}, {{">": [{{"val": ["age"]}}, "a"]}}]}}"#,
        compared("<", "age", "file")
    );
    let (code, text) = one("all", &other);
    assert_eq!(code, "workflow_argument");
    assert!(text.contains("must fit the columns of `all`"), "{text}");
    // Outside a step, no expression reads one.
    let alone: Logic = serde_json::from_str(&compared(">", "age", "file")).unwrap();
    let field =
        crate::ir::FieldDef::new(crate::name::Name::new("age").unwrap(), FieldType::Logical);
    let columns: &[crate::ir::FieldDef] = &[field];
    let refused = crate::rules::RowRule::filter(&alone, &columns, &both())
        .err()
        .unwrap();
    assert_eq!(refused[0].code, "rule_source");
    assert_eq!(
        refused[0].message(&RSyntax),
        "`val(file)` must be in a step of a workflow; write the value itself"
    );
    let alone: Logic = serde_json::from_str(&skipping("flag").0).unwrap();
    let refused = crate::rules::RowRule::filter(&alone, &columns, &both())
        .err()
        .unwrap();
    assert_eq!(refused[0].code, "rule_na_rm");
    assert_eq!(
        refused[0].message(&crate::problem::Neutral),
        "`skip_missing` of `mean()` must be `true` or `false`, not `@flag`"
    );
}

/// A table that an `if` gives is refused where each of its values is, since the
/// step that reads it may stand under the same condition.
#[test]
fn a_column_is_refused_where_each_side_lacks_it() {
    let select = |n: &str| over("generic", "select", "any", &[("columns", &names(n))]);
    let either = format!(
        r#"{{"kind": "if", "condition": true, "then": {}, "otherwise": {}}}"#,
        select(r#"["p"]"#),
        select(r#"["q"]"#)
    );
    let of = |n: &str| over("generic", "select", "a", &[("columns", &names(n))]);
    let steps = |n: &str| [step("a", &either), step("x", &of(n))];
    assert_eq!(over_tables(&steps(r#"["q"]"#)), []);
    let refused = over_tables(&steps(r#"["r"]"#));
    assert_eq!(refused.len(), 1, "{refused:?}");
    assert!(
        refused[0]
            .2
            .contains("must name columns of `a`, not `r`; use `p`")
    );
}

/// A map over a table takes a calc() value or a function of the column alone,
/// and one over items takes a function.
#[test]
fn f_of_a_map_fits_what_the_map_is_over() {
    let calc = constant_of("calc", r#""expr": {"mean": [{"each": []}]}"#);
    let fit = r#"{"kind": "function", "name": "demo::fit"}"#;
    let clean = r#"{"kind": "function", "name": "demo::clean"}"#;
    let of = |x: &str, f: &str| over("generic", "map", x, &[("f", f)]);
    let columns = |f: &str| over("function", "map_columns", "all", &[("f", f)]);
    let passes = [step("a", &of("all", &calc)), step("b", &columns(&calc))];
    assert_eq!(over_tables(&passes), []);
    // A vector and a scalar are items.
    let refused = over_tables(&[step("x", &of("file", &calc))]);
    assert_eq!(refused.len(), 1, "{refused:?}");
    assert_eq!(
        refused[0].2,
        "`f` of `r8map()` in step `x` must be a typed function, not a calc() value; declare one with new_function(), and give its name"
    );
    for (map, shown) in [
        (of("all", &constant("double", "1")), "r8map"),
        (columns(&constant("double", "1")), "r8map_columns"),
    ] {
        assert_eq!(
            over_table(&map, "/args/1/value"),
            format!("`f` of `{shown}()` in step `x` must be a typed function, not a constant")
        );
    }
    assert_eq!(
        over_table(&of("all", fit), ""),
        "step `x` must give `size` to `fit()`, which has no default for it; write `f = calc(fit(each(), size = ...))`"
    );
    let named = format!(
        r#"{{"kind": "named", "args": [{}]}}"#,
        step("n", &source("file"))
    );
    let args = over("generic", "map", "all", &[("f", clean), ("args", &named)]);
    assert_eq!(
        over_table(&args, "/args/2/value"),
        "`args` must be left out of `r8map()` in step `x`, which maps the columns of a table; write `f = calc(clean(each(), n = ...))`"
    );
    let by = over(
        "generic",
        "map",
        "all",
        &[("f", &calc), ("by", &names(r#"["site"]"#))],
    );
    assert_eq!(
        over_table(&by, "/args/2/value/constant"),
        "`by` of `r8map()` in step `x` must name columns of `all`, not `site`; use `age`"
    );
}

/// A question of the type `ty`, a step that gives a value of it.
fn asks(ty: &str) -> String {
    format!(r#"{{"kind": "question", "type": {ty}}}"#)
}

/// The source `path`, dotted.
fn at_path(path: &str) -> String {
    let names: Vec<String> = path.split('.').map(|n| format!("\"{n}\"")).collect();
    format!(r#"{{"kind": "source", "path": [{}]}}"#, names.join(", "))
}

/// `if (TRUE) then else otherwise`.
fn either(then: &str, otherwise: &str) -> String {
    format!(r#"{{"kind": "if", "condition": true, "then": {then}, "otherwise": {otherwise}}}"#)
}

const TEXT: &str = r#"{"kind": "character"}"#;
const NUMBER: &str = r#"{"kind": "double"}"#;
const DOSE: &str = r#"{"kind": "named", "name": "demo::Dose"}"#;

/// `demo::Dose(mg = path)`.
fn dose_of(path: &str) -> String {
    calls("struct", "demo::Dose", &[("mg", &at_path(path))])
}

/// The one refusal of `steps`, as its code, its path, and its sentence.
fn only(steps: &[String]) -> (&'static str, String, String) {
    let mut all = found(&format!("[{}]", steps.join(", ")));
    assert_eq!(all.len(), 1, "{all:?}");
    all.remove(0)
}

/// A step is refused where the type of a value that it reads never satisfies
/// the parameter, and passes where a value of the type may.
#[test]
fn a_value_that_never_fits_its_parameter_is_refused() {
    let (code, path, text) = only(&[step("a", &asks(TEXT)), step("b", &dose_of("a"))]);
    assert_eq!(
        (code, &*path),
        ("workflow_type_mismatch", "/steps/1/value/args/0/value")
    );
    assert_eq!(
        text,
        "`mg` of `Dose()` in step `b` must be double, not character, which step `a` gives; give another value, or add a step that converts it"
    );
    let steps = [step("a", &asks(DOSE)), step("b", &dose_of("a.note"))];
    assert!(
        (only(&steps).2).contains("not character, which `a$note` holds;"),
        "{}",
        only(&steps).2
    );
    for ty in [NUMBER, r#"{"kind": "option", "inner": {"kind": "double"}}"#] {
        let steps = [step("a", &asks(ty)), step("b", &dose_of("a"))];
        assert_eq!(found(&format!("[{}]", steps.join(", "))), []);
    }
}

/// Every run reaches a reader without a condition, so each side of the step that
/// it reads must fit; a reader under a condition may run for one side alone.
#[test]
fn a_step_with_two_sides_is_refused_by_the_condition_of_its_reader() {
    let (text, number) = (asks(TEXT), asks(NUMBER));
    let read = |a: &str, b: &str| [step("a", a), step("b", b)];
    let mismatch = |steps: &[String]| {
        let (code, path, text) = only(steps);
        assert_eq!(code, "workflow_type_mismatch");
        (path, text)
    };
    let plain = dose_of("a");
    for (a, side) in [
        (either(&text, &number), "if"),
        (either(&number, &text), "else"),
    ] {
        let (path, said) = mismatch(&read(&a, &plain));
        assert_eq!(path, "/steps/1/value/args/0/value");
        let not = format!("not character, which the `{side}` part of step `a` gives;");
        assert!(said.contains(&not), "{said}");
        let conditional = read(&a, &either(&plain, &dose_of("file")));
        assert_eq!(found(&format!("[{}]", conditional.join(", "))), []);
    }
    // Neither side fits, so that no condition helps, and none is named.
    let neither = read(
        &either(&text, &asks(r#"{"kind": "logical"}"#)),
        &either(&dose_of("file"), &plain),
    );
    let (path, said) = mismatch(&neither);
    assert_eq!(path, "/steps/1/value/otherwise/args/0/value");
    assert!(
        said.contains("not character, which step `a` gives;"),
        "{said}"
    );
}

/// `file` of `read_table()` takes a file as a value beside its path, and no folder, no file
/// that can be missing, and no other parameter does.
#[test]
fn a_read_of_a_table_takes_a_file() {
    let read = |ty: &str, param: &str| {
        let mut args = vec![("file", source("a"))];
        match param {
            "file" => {}
            _ => {
                args = vec![
                    ("file", constant("character", "\"a.csv\"")),
                    (param, source("a")),
                ]
            }
        }
        let args: Vec<_> = args.iter().map(|(n, v)| (*n, &**v)).collect();
        let read = calls("function", "R8::read_table", &args);
        found(&format!("[{}, {}]", step("a", &asks(ty)), step("b", &read)))
    };
    let file = r#"{"kind": "file"}"#;
    assert_eq!(read(file, "file"), []);
    assert_eq!(read(r#"{"kind": "file", "format": "csv"}"#, "file"), []);
    assert_eq!(read(TEXT, "file"), []);
    for (ty, param) in [
        (r#"{"kind": "directory"}"#, "file"),
        (r#"{"kind": "option", "inner": {"kind": "file"}}"#, "file"),
        (NUMBER, "file"),
        (file, "delimiter"),
    ] {
        let all = read(ty, param);
        assert_eq!(all.len(), 1, "{ty} {param}: {all:?}");
        assert_eq!(all[0].0, "workflow_type_mismatch");
    }
}

/// A name after a parameter or a step is a field of its value, wherever a step
/// reads one.
#[test]
fn a_field_that_a_value_lacks_is_refused() {
    let a = step("a", &asks(DOSE));
    let (code, path, text) = only(&[a.clone(), step("b", &dose_of("a.zz"))]);
    assert_eq!(
        (code, &*path),
        ("workflow_source", "/steps/1/value/args/0/value")
    );
    assert_eq!(
        text,
        "step `b` must read a field that step `a` has, not `zz`: `a` gives a value of type `demo::Dose`, with the fields `mg` and `note`"
    );
    let (_, _, text) = only(&[a.clone(), step("b", &dose_of("a.mgs"))]);
    assert!(
        text.ends_with("; use `mg`, whose name is nearest"),
        "{text}"
    );
    let (_, _, text) = only(&[step("b", &dose_of("file.mg"))]);
    assert_eq!(
        text,
        "step `b` must read `file` itself, not its field `mg`: `file` holds a value of type double, which has no fields"
    );
    let shown = r#"{"kind": "question", "type": {"kind": "double"}, "show": ["a", "zz"]}"#;
    let (_, path, _) = only(&[a.clone(), step("b", shown)]);
    assert_eq!(path, "/steps/1/value/show");
    let earlier = r#"{"kind": "earlier", "path": ["a", "zz"]}"#;
    let (_, path, _) = only(&[a, step("b", &either(&dose_of("file"), earlier))]);
    assert_eq!(path, "/steps/1/value/otherwise");
    let cohort = asks(r#"{"kind": "named", "name": "demo::Cohort"}"#);
    let (_, _, text) = only(&[step("a", &cohort), step("b", &dose_of("a.dose"))]);
    assert!(text.ends_with("with the column `age`"), "{text}");
    // A value of a subtype, of any table, and of an enum may have others.
    for ty in [
        r#"{"kind": "subtype", "of": "demo::Dose"}"#,
        r#"{"kind": "dyn", "trait": "R8::Table"}"#,
        r#"{"kind": "named", "name": "demo::Kernel"}"#,
    ] {
        let steps = [step("a", &asks(ty)), step("b", &dose_of("a.zz"))];
        assert_eq!(found(&format!("[{}]", steps.join(", "))), [], "{ty}");
    }
}

/// Each item of `x` of a map goes to the first parameter of its function, and
/// each item of `args` to the parameter of its name.
#[test]
fn a_map_gives_its_function_values_that_fit() {
    let docs = |x: &str| {
        let texts = r#"{"kind": "vec", "element": {"kind": "character"}}"#;
        let numbers = r#"{"kind": "vec", "element": {"kind": "double"}}"#;
        let half = r#"{"name": "half", "version": 1, "positional": 1, "return_type": {"kind": "double"},
            "params": [{"name": "x", "type": {"kind": "double"}}, {"name": "by", "type": {"kind": "double"}, "default": 2}]}"#;
        let named = format!(
            r#"{{"kind": "named", "args": [{}]}}"#,
            step("by", &source("t"))
        );
        let args = [
            ("x", &*source(x)),
            ("f", r#"{"kind": "function", "name": "lab::half"}"#),
            ("args", &named),
        ];
        let map = calls(
            "generic",
            "R8::map",
            &args[..if x == "bad" { 3 } else { 2 }],
        );
        let x = if x == "ok" { numbers } else { texts };
        let map = map
            .replace("\"bad\"", "\"texts\"")
            .replace("\"ok\"", "\"texts\"");
        format!(
            r#"{{"$ir": 1, "namespace": "lab", "functions": [{half}], "workflows": [{{"name": "w",
                "params": [{{"name": "t", "type": {{"kind": "character"}}}}, {{"name": "texts", "type": {x}}}],
                "steps": [{}]}}]}}"#,
            step("a", &map)
        )
    };
    let refused = |x: &str| -> Vec<(String, String)> {
        let text = docs(x);
        let doc = IrDocument::from_json(&text, &both()).unwrap();
        let lookup = beside(DocumentSet::from_json(&[&text], &both()).unwrap());
        (check_steps(&doc.workflows[0], &doc, &lookup, "").into_iter())
            .map(|e| (e.path.clone(), e.message_in(&RSyntax)))
            .collect()
    };
    assert_eq!(refused("ok"), []);
    let of_items = (
        "/steps/0/value/args/0/value".to_string(),
        "`x` of `half()` in step `a` must be double, not character, the type of each item of `texts`; give another value, or add a step that converts it".to_string(),
    );
    assert_eq!(refused("texts"), std::slice::from_ref(&of_items));
    let both = refused("bad");
    assert_eq!(both.len(), 2, "{both:?}");
    assert_eq!(both[0], of_items);
    assert_eq!(both[1].0, "/steps/0/value/args/2/value/args/0/value");
}

/// The last step may satisfy the return type on each of its sides.
#[test]
fn a_result_that_never_fits_the_return_type_is_refused() {
    let with = |value: &str, ty: &str| {
        let mut doc = workflow(&format!("[{}]", step("a", value)));
        doc.workflows[0].return_type = Some(match ty {
            "double" => FieldType::Double(Default::default()),
            _ => FieldType::Character(Default::default()),
        });
        (check_steps(&doc.workflows[0], &doc, &both(), "").into_iter())
            .map(|e| (e.code, e.path.clone(), e.message_in(&RSyntax)))
            .collect::<Vec<_>>()
    };
    let (text, number) = (asks(TEXT), asks(NUMBER));
    assert_eq!(with(&number, "double"), []);
    assert_eq!(
        with(&number, "character"),
        [(
            "workflow_result",
            "/return_type".to_string(),
            "the workflow must give character, as `return_type` states, not double, which its last step, `a`, gives; change `return_type`, or the last step".to_string()
        )]
    );
    // The result stands under no condition.
    let sides = with(&either(&number, &text), "double");
    assert_eq!(sides.len(), 1, "{sides:?}");
    assert!(
        sides[0]
            .2
            .contains("not character, which the `else` part of its last step, `a`, gives;"),
        "{sides:?}"
    );
}

/// A step of one program that takes `args` and gives `result`.
fn runs(more: &str, args: &[&str], result: &str) -> String {
    let args: Vec<String> = args.iter().map(|p| at_path(p)).collect();
    let args = args.join(", ");
    format!(
        r#"{{"kind": "program", {more} "commands": [{{"program": "p", "args": [{args}]}}],
            "result": {result}}}"#
    )
}

const BAM: &str =
    r#"{"kind": "written", "name": "a.bam", "type": {"kind": "file", "format": "bam"}}"#;
const READS: &str = r#"{"kind": "several", "outputs": [
    {"label": "r1", "name": "1.fq", "type": {"kind": "file", "format": "fastq"}},
    {"label": "r2", "name": "2.fq", "type": {"kind": "file", "format": "fastq"}}]}"#;

/// A program takes a text, a number, a file, a directory, and a list of files.
#[test]
fn a_program_takes_values_of_these_types() {
    let file = r#"{"kind": "file"}"#;
    let files = r#"{"kind": "vec", "element": {"kind": "file"}}"#;
    let directory = r#"{"kind": "directory"}"#;
    let of =
        |ty: &str, value: &str| found(&format!("[{}, {}]", step("a", &asks(ty)), step("b", value)));
    for ty in [
        TEXT,
        NUMBER,
        r#"{"kind": "integer"}"#,
        file,
        files,
        directory,
    ] {
        assert_eq!(of(ty, &runs("", &["a"], BAM)), [], "{ty}");
    }
    let must = "each argument of a program in step `b` must be a string, a number, a file, a directory, or a list of files, not ";
    let texts = r#"{"kind": "vec", "element": {"kind": "character"}}"#;
    let option = r#"{"kind": "option", "inner": {"kind": "double"}}"#;
    let path = "/steps/1/value/commands/0/args/0/path";
    for (ty, end) in [
        (r#"{"kind": "logical"}"#, "add a step that converts it"),
        (texts, "add a step that converts it"),
        (option, "so give a value that is never missing"),
    ] {
        let all = of(ty, &runs("", &["a"], BAM));
        assert_eq!(all.len(), 1, "{all:?}");
        assert_eq!((all[0].0, &*all[0].1), ("workflow_type_mismatch", path));
        assert!(
            all[0].2.starts_with(must) && all[0].2.ends_with(end),
            "{all:?}"
        );
    }

    let stdin = runs(r#""stdin": ["a"],"#, &[], BAM);
    assert_eq!(of(file, &stdin), []);
    assert_eq!(
        of(directory, &stdin)[0].2,
        "`stdin` of `program()` in step `b` must be a file, not directory, which step `a` gives; give another value, or add a step that converts it"
    );
    let env = format!(
        r#"{{"kind": "program", "commands": [{{"program": "p",
            "env": [{{"name": "A", "value": {}}}]}}], "result": {BAM}}}"#,
        at_path("a")
    );
    assert_eq!(of(TEXT, &env), []);
    let all = of(file, &env);
    assert_eq!(all[0].1, "/steps/1/value/commands/0/env/0/value/path");
    assert!(
        all[0].2.starts_with(
            "the variable `A` of a program in step `b` must be a string or a number, not file"
        ),
        "{all:?}"
    );
}

/// The value of a `sensitive` field is refused for a variable, which the record of a run
/// holds, and taken as an argument.
#[test]
fn a_variable_takes_no_sensitive_value() {
    let of = |command: &str| {
        let text = format!(
            r#"{{"$ir": 1, "namespace": "demo", "types": [
                {{"kind": "struct", "name": "Login", "version": 1, "fields": [
                    {{"name": "user", "type": {TEXT}}},
                    {{"name": "key", "type": {TEXT}, "sensitive": true}}]}}],
            "workflows": [{{"name": "w", "steps": [{{"name": "a", "value": {{"kind": "program",
                "commands": [{{"program": "p", {command}}}], "result": {BAM}}}}}],
                "params": [{{"name": "login", "type": {{"kind": "named", "name": "demo::Login"}}}}]}}]}}"#
        );
        let doc = IrDocument::from_json(&text, &both()).unwrap();
        let lookup = beside(DocumentSet::from_json(&[&text], &both()).unwrap());
        let all = check_steps(&doc.workflows[0], &doc, &lookup, "").into_iter();
        let all = all.map(|e| (e.code, e.path.clone(), e.message_in(&RSyntax)));
        all.collect::<Vec<_>>()
    };
    let env = |name: &str, path: &str| {
        let value = at_path(path);
        of(&format!(
            r#""env": [{{"name": "{name}", "value": {value}}}]"#
        ))
    };
    assert_eq!(env("MODE", "login.user"), []);
    assert_eq!(of(&format!(r#""args": [{}]"#, at_path("login.key"))), []);
    let text = "the variable `MODE` of a program must be left out of `env`, since it gets the value of a field marked `sensitive`, and r8 saves the values of `env` with each run; set it in the terminal before you start r8, and write `pass_env = c(\"MODE\")` (step `a`)";
    let path = "/steps/0/value/commands/0/env/0/value/path";
    let refused = ("workflow_program", path.to_string(), text.to_string());
    assert_eq!(env("MODE", "login.key"), [refused]);
    // The name alone is reported where it says the same.
    assert_eq!(env("A_TOKEN", "login.key").len(), 1);
}

/// A condition reads no value of a `sensitive` field, which a message of the run could show.
#[test]
fn a_condition_reads_no_sensitive_value() {
    let of = |path: &str| {
        let rule = format!(
            r#""rule": {{"invariant": {{">": [{{"val": ["age"]}}, {{"source": {path}}}]}}}}"#
        );
        let rule = constant_of("rule", &rule);
        let steps = step("a", &over("function", "filter", "labs", &[("rule", &rule)]));
        let text = format!(
            r#"{{"$ir": 1, "namespace": "demo", "types": [
                {{"kind": "struct", "name": "Limits", "version": 1, "fields": [
                    {{"name": "shown", "type": {{"kind": "double"}}}},
                    {{"name": "hidden", "type": {{"kind": "double"}}, "sensitive": true}}]}}],
            "workflows": [{{"name": "w", "steps": [{steps}], "params": [
                {{"name": "labs", "type": {{"kind": "dyn", "trait": "R8::Table"}}}},
                {{"name": "limits", "type": {{"kind": "named", "name": "demo::Limits"}}}}]}}]}}"#
        );
        let doc = IrDocument::from_json(&text, &both()).unwrap();
        let lookup = beside(DocumentSet::from_json(&[&text], &both()).unwrap());
        let all = check_steps(&doc.workflows[0], &doc, &lookup, "").into_iter();
        let all = all.map(|e| (e.code, e.message_in(&RSyntax)));
        all.collect::<Vec<_>>()
    };
    assert_eq!(of(r#"["limits", "shown"]"#), []);
    let refused = of(r#"["limits", "hidden"]"#);
    assert_eq!(refused.len(), 1, "{refused:?}");
    assert_eq!(refused[0].0, "workflow_type_mismatch");
    assert!(
        refused[0]
            .1
            .contains("must not come from a field marked `sensitive`"),
        "{}",
        refused[0].1
    );
}

/// A later step reads one of several results by its name, and each has the
/// type of its file.
#[test]
fn a_step_reads_one_of_several_results() {
    let trimmed = || step("trimmed", &runs("", &["file"], READS));
    let read = |args: &[&str]| only(&[trimmed(), step("b", &runs("", args, BAM))]);
    let steps = [
        trimmed(),
        step("b", &runs("", &["trimmed.r1", "trimmed.r2"], BAM)),
    ];
    assert_eq!(found(&format!("[{}]", steps.join(", "))), []);
    let path = "/steps/1/value/commands/0/args/0/path";
    let source = |text: &str| ("workflow_source", path.to_string(), text.to_string());
    assert_eq!(
        read(&["trimmed.r3"]),
        source(
            "step `b` must read a result that step `trimmed` has, not `r3`: `trimmed` gives `r1` and `r2`; use `r1`, whose name is nearest"
        )
    );
    assert_eq!(
        read(&["trimmed"]),
        source(
            "step `b` must read one result of step `trimmed`, such as `trimmed$r1`, not the whole step, which gives `r1` and `r2`"
        )
    );
    // A call takes the type of the result that it reads.
    let (code, _, text) = only(&[trimmed(), step("b", &dose_of("trimmed.r1"))]);
    assert_eq!(code, "workflow_type_mismatch");
    assert!(text.contains("must be double, not fastq file"), "{text}");
    let (_, path, _) = only(&[trimmed(), step("b", &dose_of("trimmed"))]);
    assert_eq!(path, "/steps/1/value/args/0/value");

    assert_eq!(
        only(&[trimmed()]),
        (
            "workflow_result",
            "/steps/0".to_string(),
            "the workflow must give one value, not the results `r1` and `r2` of its last step, `trimmed`; declare a struct with a field for each result, and add a last step that makes a value of it, such as `Results(r1 = trimmed$r1, r2 = trimmed$r2)`, or give one directory, with `output_directory()`".to_string()
        )
    );
}

/// The host writes the impls of `R8::Tabular`, so that a registry without them
/// refuses neither a table type nor a data frame there; a data frame is no R8
/// table.
#[test]
fn a_table_and_a_data_frame_pass_where_the_host_has_the_impl() {
    let frame = asks(
        r#"{"kind": "table", "columns": [{"name": "age", "type": {"kind": "double"}}], "open": false}"#,
    );
    let set = |x: &str| over("function", "set_types", x, &[]);
    let steps = [
        step("f", &frame),
        step("a", &set("all")),
        step("b", &set("f")),
    ];
    assert_eq!(over_tables(&steps), []);
    let refused = over_tables(&[
        step("f", &frame),
        step(
            "x",
            &over("function", "filter", "f", &[("rule", &above("age"))]),
        ),
    ]);
    assert_eq!(refused.len(), 1, "{refused:?}");
    assert!(
        refused[0].2.ends_with(
            "must be an R8 table, not a data frame, which step `f` gives; add a step that converts it with `r8to_raven()`"
        ),
        "{refused:?}"
    );
}
