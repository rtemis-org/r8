use super::super::body::read_body;
use super::super::body::tests::*;
use super::super::body::{Body, Found, Line};
use super::*;
use crate::ir::build::Form as F;
use crate::problem::RSyntax;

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
            "a constant for `f`",
            (
                over(F::Constant(1), vec![]),
                mapped(&constant("double", "1"), ""),
            ),
        ),
        (
            "an unknown name in `args`",
            (
                over(function("fit"), vec![("size", name("z"))]),
                mapped(&function_of("demo::fit"), &step("size", &s("z"))),
            ),
        ),
        (
            "a function for `map_columns`",
            (
                call(
                    "r8map_columns",
                    Found::Function(q("R8::map_columns")),
                    vec![file(), function("fit")],
                ),
                calls(
                    "function",
                    "R8::map_columns",
                    &[("x", &src), ("f", &function_of("demo::fit"))],
                ),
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
        let body = read_body(&Body::new(lines.to_vec()), &["file".into()], &both()).unwrap_err();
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
            r#"{"kind": "if", "condition": true, "then": {"kind": "earlier", "path": ["raw", "a"]}}"#,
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
