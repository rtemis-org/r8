use super::*;
use crate::problem::{Neutral, RSyntax, Syntax};
use crate::rules::{DocumentSet, NoLookup};

type F = Form<i32>;

fn q(s: &str) -> QualifiedName {
    QualifiedName::parse(s).unwrap()
}

fn docs() -> DocumentSet {
    DocumentSet::from_json(
        &[r#"{"$ir": 1, "namespace": "demo",
            "types": [
                {"kind": "struct", "name": "Dose", "version": 1, "fields": [
                    {"name": "mg", "type": {"kind": "double"}},
                    {"name": "note", "type": {"kind": "character"}, "default": "none"}]},
                {"kind": "table", "name": "Cohort", "version": 1, "columns": [
                    {"name": "age", "type": {"kind": "double"}}]},
                {"kind": "enum", "name": "Kernel", "version": 1, "variants": [
                    {"name": "Flat", "kind": "unit"},
                    {"name": "Rbf", "kind": "struct", "fields": [
                        {"name": "sigma", "type": {"kind": "double"}}]},
                    {"name": "Fixed", "kind": "newtype", "of": "demo::Dose"}]}],
            "traits": [
                {"name": "Shape", "methods": [
                    {"name": "area.of", "params": ["x"], "return_type": {"kind": "double"}},
                    {"name": "rim", "params": ["x"]}]},
                {"name": "with_unit", "generic": true, "methods": [
                    {"name": "unit<-", "params": ["x", "value"], "return_type": "Self"}]}],
            "functions": [
                {"name": "clean", "version": 1, "params": ["x", "n", "..."], "positional": 1,
                 "return_type": {"kind": "double"}},
                {"name": "log_it", "version": 1, "params": ["x"]}]}"#],
        &NoLookup,
    )
    .unwrap()
}

fn name(n: &str) -> F {
    Form::Name(n.into(), Found::Nothing)
}

fn given(form: F) -> GivenArgument<i32> {
    GivenArgument {
        name: None,
        form,
        text: "a".into(),
    }
}

fn call(function: &str, found: Found, args: Vec<F>) -> F {
    Form::Call {
        function: function.into(),
        found,
        args: args.into_iter().map(given).collect(),
    }
}

/// `clean(...)`, a call that a step can make.
fn clean(args: Vec<F>) -> F {
    call("clean", Found::Function(q("demo::clean")), args)
}

fn when(then: F, otherwise: Option<F>) -> F {
    Form::If {
        condition: Ok(Logic::Null),
        then: Box::new(then),
        otherwise: otherwise.map(Box::new),
    }
}

fn line(name: &str, form: F) -> Line<i32> {
    Line {
        name: (!name.is_empty()).then(|| name.into()),
        form,
        text: "clean(raw)".into(),
    }
}

/// The refusals of `lines` in a workflow of the parameter `file`, each as its
/// code, its path, and its sentence in `s`.
fn refusals(lines: &[Line<i32>], s: &dyn Syntax) -> Vec<(&'static str, String, String)> {
    match read_body(lines, &["file".into()], &docs()) {
        Ok(_) => Vec::new(),
        Err(e) => (e.into_iter())
            .map(|e| (e.code, e.path.clone(), e.message_in(s)))
            .collect(),
    }
}

/// The one refusal of `lines` in R, with its code and its path.
fn one(lines: &[Line<i32>], code: &str, path: &str) -> String {
    let mut found = refusals(lines, &RSyntax);
    assert_eq!(found.len(), 1, "{found:?}");
    let (c, p, text) = found.remove(0);
    assert_eq!((c, p.as_str()), (code, path), "{text}");
    text
}

/// Calls, questions, and conditions whose sides are calls, steps, or fields
/// of steps, and arguments that are names, fields, constants, and lists.
#[test]
fn a_body_of_named_calls_gives_the_names_of_its_steps() {
    let field = Form::Member(Box::new(name("raw")), "brief".into());
    let list = Form::List(vec![given(Form::Constant(1)), given(name("raw"))]);
    let lines = [
        line("raw", clean(vec![name("file"), Form::Constant(1)])),
        line(
            "asked",
            call("question", Found::Question, vec![field.clone(), list]),
        ),
        line("last", when(clean(vec![]), Some(field.clone()))),
        line("other", when(field, None)),
    ];
    let names = read_body(&lines, &["file".into()], &docs()).unwrap();
    let names: Vec<&str> = names.iter().map(Name::as_str).collect();
    assert_eq!(names, ["raw", "asked", "last", "other"]);
}

/// Each form that no workflow holds, at each site that can hold it.
#[test]
fn a_form_that_its_site_does_not_take_is_refused_with_what_to_write() {
    let plus = || Form::Other(OtherForm::Operator("+".into()));
    let member = |f| Form::Member(Box::new(f), "a".into());
    let step = "step `x` must be one call, not ";
    let cases: Vec<(F, String)> = vec![
        (
            name("raw"),
            format!("{step}`raw` alone; read `raw` itself in the lines after it"),
        ),
        (
            member(name("raw")),
            format!("{step}`raw$a` alone; read `raw$a` itself in the lines after it"),
        ),
        (
            member(clean(vec![])),
            format!(
                "{step}a call of `clean()` inside another expression; give the call of `clean()` a line of its own, and write its name here"
            ),
        ),
        (
            Form::Constant(1),
            format!("{step}a constant; write the constant in the call that reads it"),
        ),
        (
            Form::Block,
            format!(
                "{step}a block of lines; write each call as a line of its own, under its own condition where it has one"
            ),
        ),
        (
            plus(),
            format!(
                "{step}an expression with `+`; compute it in a typed function, and call that function here"
            ),
        ),
        (
            Form::Other(OtherForm::Loop),
            format!("{step}a loop; use `r8map()` to call a function for each item"),
        ),
        (
            Form::Other(OtherForm::Pipe),
            format!(
                "{step}a pipe; give each call of the pipe a line of its own, which reads the step before it"
            ),
        ),
        (
            Form::Other(OtherForm::Function),
            format!(
                "{step}a function; declare the function with new_function() before the workflow"
            ),
        ),
        (
            Form::Other(OtherForm::Index),
            format!(
                "{step}an index; read a field by its name, as `x$name`, or take the part in a typed function"
            ),
        ),
        (
            Form::Other(OtherForm::Return),
            format!(
                "{step}a call of `return()`; leave `return()` out: the last line gives the result of the workflow"
            ),
        ),
        (
            Form::Other(OtherForm::Replacement),
            format!(
                "{step}a change of a part of a value; call a function that returns the changed value, and give that value a new name"
            ),
        ),
    ];
    for (form, text) in cases {
        let lines = [line("x", form)];
        assert_eq!(one(&lines, "workflow_form", "/steps/0/value"), text);
    }
    let argument = "each argument of step `x` must be a parameter, an earlier step, a field of one, or a constant, not ";
    let nested = [line("x", clean(vec![name("file"), clean(vec![])]))];
    assert_eq!(
        one(&nested, "workflow_form", "/steps/0/value/args/1/value"),
        format!(
            "{argument}a call of `clean()` inside another expression; give the call of `clean()` a line of its own, and write its name here"
        )
    );
    let empty = [line(
        "x",
        clean(vec![Form::Other(OtherForm::EmptyArgument)]),
    )];
    assert_eq!(
        one(&empty, "workflow_form", "/steps/0/value/args/0/value"),
        format!("{argument}an empty one; remove the comma that nothing follows")
    );
    let listed = [line("x", clean(vec![Form::List(vec![given(plus())])]))];
    one(
        &listed,
        "workflow_form",
        "/steps/0/value/args/0/value/args/0/value",
    );
    let side = "each side of the condition of step `x` must be one call or an earlier step, not ";
    let chain = [line(
        "x",
        when(clean(vec![]), Some(when(clean(vec![]), None))),
    )];
    assert_eq!(
        one(&chain, "workflow_form", "/steps/0/value/otherwise"),
        format!("{side}a condition; give the condition a line of its own, and write its name here")
    );
    let block = [line("x", when(Form::Block, None))];
    one(&block, "workflow_form", "/steps/0/value/then");
}

/// A line without a name has a suggestion of a free one, and a line of a wrong
/// form has that refusal alone.
#[test]
fn a_line_without_a_name_and_an_empty_body_are_refused() {
    assert_eq!(
        one(&[], "workflow_form", "/steps"),
        "the body of the workflow must hold at least one line, such as `result <- f(x)`"
    );
    let unnamed = || line("", clean(vec![]));
    assert_eq!(
        one(&[unnamed()], "workflow_form", "/steps/0"),
        "line 1 must give its value a name: `result <- clean(raw)`"
    );
    let taken = [line("result", clean(vec![])), unnamed()];
    assert_eq!(
        one(&taken, "workflow_form", "/steps/1"),
        "line 2 must give its value a name: `step_2 <- clean(raw)`"
    );
    let mut long = unnamed();
    long.text = "clean(\n  raw\n)".into();
    assert_eq!(
        one(&[long], "workflow_form", "/steps/0"),
        "line 1 must give its value a name: `result <- ...`"
    );
    let form = [line("", Form::Other(OtherForm::Loop))];
    assert!(one(&form, "workflow_form", "/steps/0/value").starts_with("line 1 must be one call"));
}

#[test]
fn a_step_has_a_name_of_its_own() {
    let step = |n: &str| line(n, clean(vec![]));
    assert_eq!(
        one(&[step("raw.data")], "workflow_step_name", "/steps/0/name"),
        "the step name `raw.data` must be a letter followed by letters, digits, or underscores; choose another name, such as `raw_data`"
    );
    assert_eq!(
        one(&[step("file")], "workflow_step_name", "/steps/0/name"),
        "line 1 must have a name of its own, not `file`, the name of a parameter; choose another name, and read it in the lines after"
    );
    let repeated = [step("raw"), step("a"), step("raw")];
    assert_eq!(
        one(&repeated, "workflow_step_name", "/steps/2/name"),
        "line 3 must have a name of its own, not `raw`, the name of line 1; choose another name, and read it in the lines after"
    );
}

#[test]
fn a_step_calls_what_states_its_result() {
    let is = |function: &str, found, what: &str| {
        let lines = [line("x", call(function, found, vec![]))];
        let text = one(&lines, "workflow_callee", "/steps/0/value/callee");
        let must = "step `x` must call a typed function, a generic, or a constructor, not ";
        assert_eq!(text, format!("{must}{what}"));
    };
    let generic = |t: &str, m: &str| Found::Generic {
        trait_name: q(t),
        method: m.into(),
    };
    let undeclared =
        "`tidy()`, which is not declared; declare it with new_function() before the workflow";
    is("tidy", Found::Nothing, undeclared);
    is("tidy", Found::Function(q("demo::tidy")), undeclared);
    let untyped = "which states no `return_type`; add `return_type` to its declaration";
    is(
        "log_it",
        Found::Function(q("demo::log_it")),
        &format!("`log_it()`, {untyped}"),
    );
    is(
        "rim",
        generic("demo::Shape", "rim"),
        &format!("`rim()`, {untyped}"),
    );
    is(
        "w",
        Found::Workflow(q("demo::w")),
        "`w()`, which is a workflow; write the lines of that workflow here",
    );
    is(
        "Cohort",
        Found::Type(q("demo::Cohort")),
        "`Cohort`, which is a table type; declare a function with new_function() that returns the table",
    );
    is(
        "Kernel",
        Found::Type(q("demo::Kernel")),
        "`Kernel`, which is an enum; call the constructor of one of its variants",
    );
    is(
        "file",
        Found::Object,
        "`file`, which is not a function; give the name of a function declared with new_function()",
    );
    let plain = || Found::Plain(vec![("x".into(), None), ("n".into(), Some("2".into()))]);
    is(
        "drop_rows",
        plain(),
        "`drop_rows()`, which is a function without types; declare it as a typed function, with its types: `drop_rows <- new_function(\"drop_rows\", function(x = arg(...), n = arg(..., default = 2)) ..., return_type = ...)`",
    );
    is(
        "stats::sd",
        plain(),
        "`stats::sd()`, which is a function without types; declare it as a typed function, with its types: `sd <- new_function(\"sd\", function(x = arg(...), n = arg(..., default = 2)) stats::sd(x, n), return_type = ...)`",
    );
}

/// Each callee, by its qualified name, with the parameters that arguments
/// match. A method has the identifier of its own in place of its trait's name.
#[test]
fn a_callee_has_its_parameters() {
    let docs = docs();
    let of = |found: Found| {
        let t = target(&found, &docs).unwrap();
        (t.callee, t.function, t.params, t.positional, t.dots)
    };
    let method = |t: &str, m: &str| Found::Generic {
        trait_name: q(t),
        method: m.into(),
    };
    let v = |n: &str| Name::new(n).unwrap();
    assert_eq!(
        of(Found::Function(q("demo::clean"))),
        (
            Some(Callee::Function(q("demo::clean"))),
            "demo::clean".into(),
            vec![("x", true), ("n", true)],
            1,
            true
        )
    );
    assert_eq!(
        of(method("demo::Shape", "area.of")),
        (
            Some(Callee::Generic(q("demo::area_of"))),
            "demo::area.of".into(),
            vec![("x", true)],
            1,
            false
        )
    );
    let unit = of(method("demo::with_unit", "unit<-"));
    assert_eq!(unit.0, Some(Callee::Generic(q("demo::with_unit"))));
    let dose = vec![("mg", true), ("note", false)];
    assert_eq!(
        of(Found::Type(q("demo::Dose"))),
        (
            Some(Callee::Struct(q("demo::Dose"))),
            "demo::Dose".into(),
            dose.clone(),
            2,
            false
        )
    );
    let rbf = of(Found::Variant(q("demo::Kernel"), v("Rbf")));
    assert_eq!(rbf.0, Some(Callee::Variant(q("demo::Kernel"), v("Rbf"))));
    assert_eq!(rbf.2, [("sigma", true)]);
    // A newtype variant takes the fields of the struct that it wraps.
    assert_eq!(of(Found::Variant(q("demo::Kernel"), v("Fixed"))).2, dose);
    let unit = target(&Found::Variant(q("demo::Kernel"), v("Flat")), &docs);
    assert_eq!(unit.err(), Some(NoStep::NoFunction));
    let question = of(Found::Question);
    assert_eq!(
        (question.0, question.2),
        (None, vec![("type", true), ("show", false)])
    );
}

/// The verbs of R8 without a return type are steps, since their result
/// follows from their arguments; another generic of R8 without one is none.
#[test]
fn a_verb_of_r8_is_a_step() {
    let own = crate::registry::Registry::new().snapshot();
    for (verb, ok) in [
        ("map", true),
        ("select", true),
        ("drop", true),
        ("filter", false),
    ] {
        let found = Found::Generic {
            trait_name: q(&format!("R8::{verb}")),
            method: verb.into(),
        };
        assert_eq!(target(&found, &*own).is_ok(), ok, "{verb}");
    }
    let filter = Found::Function(q("R8::filter"));
    assert!(target(&filter, &*own).is_ok());
}

/// Every refusal of the first phase that has one, and none of a later phase.
#[test]
fn a_phase_gives_each_of_its_refusals_and_ends_the_check() {
    let lines = [
        line("raw.data", Form::Block),
        line("file", when(Form::Constant(1), Some(Form::Block))),
        line("a", call("tidy", Found::Nothing, vec![])),
    ];
    let codes = |lines: &[Line<i32>]| -> Vec<(&str, String)> {
        (refusals(lines, &Neutral).into_iter())
            .map(|(code, path, _)| (code, path))
            .collect()
    };
    let at = |code, paths: &[&str]| -> Vec<(&str, String)> {
        paths.iter().map(|p| (code, p.to_string())).collect()
    };
    let forms = [
        "/steps/0/value",
        "/steps/1/value/then",
        "/steps/1/value/otherwise",
    ];
    assert_eq!(codes(&lines), at("workflow_form", &forms));
    let tidy = || call("tidy", Found::Nothing, vec![]);
    let names = [line("raw.data", tidy()), line("file", tidy())];
    let paths = ["/steps/0/name", "/steps/1/name"];
    assert_eq!(codes(&names), at("workflow_step_name", &paths));
    let callees = [line("a", tidy()), line("b", when(tidy(), Some(tidy())))];
    let paths = [
        "/steps/0/value/callee",
        "/steps/1/value/then/callee",
        "/steps/1/value/otherwise/callee",
    ];
    assert_eq!(codes(&callees), at("workflow_callee", &paths));
}

/// The host-neutral sentence writes code in the neutral syntax.
#[test]
fn a_refusal_has_a_neutral_sentence() {
    let found = refusals(&[line("", clean(vec![]))], &Neutral);
    assert_eq!(
        found[0].2,
        "line 1 must give its value a name: `result = clean(raw)`"
    );
}
