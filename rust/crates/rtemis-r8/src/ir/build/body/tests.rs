use super::*;
use crate::problem::{Neutral, RSyntax, Syntax};
use crate::rules::{DocumentSet, NoLookup};

type F = Form<i32>;

pub(in crate::ir::build) fn q(s: &str) -> QualifiedName {
    QualifiedName::parse(s).unwrap()
}

pub(in crate::ir::build) fn docs() -> DocumentSet {
    DocumentSet::from_json(
        &[r#"{"$ir": 1, "namespace": "demo",
            "types": [
                {"kind": "struct", "name": "Dose", "version": 1, "fields": [
                    {"name": "mg", "type": {"kind": "double"}},
                    {"name": "note", "type": {"kind": "character"}, "default": "none"}]},
                {"kind": "table", "name": "Cohort", "version": 1, "columns": [
                    {"name": "age", "type": {"kind": "double"}}]},
                {"kind": "table", "name": "Visits", "version": 1, "columns": [
                    {"name": "day", "type": {"kind": "date"}},
                    {"name": "arm", "type": {"kind": "factor", "levels": ["x", "y"]}}]},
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
                {"name": "fit", "version": 1, "positional": 2, "params": [
                    "x", "size",
                    {"name": "seed", "type": {"kind": "double"}, "default": 1},
                    {"name": "steps", "type": {"kind": "double"}, "default": 2}],
                 "return_type": {"kind": "double"}},
                {"name": "log_it", "version": 1, "params": ["x"]}]}"#],
        &NoLookup,
    )
    .unwrap()
}

/// The declarations of `demo` beside R8's own.
pub(in crate::ir::build) struct Both(DocumentSet, std::sync::Arc<crate::compiled::Snapshot>);

impl Both {
    fn of(&self, q: &QualifiedName) -> &dyn TypeLookup {
        match q.namespace.as_str() {
            "R8" => &*self.1,
            _ => &self.0,
        }
    }
}

impl TypeLookup for Both {
    fn find(&self, q: &QualifiedName) -> Option<&TypeDef> {
        self.of(q).find(q)
    }
    fn trait_of(&self, q: &QualifiedName) -> Option<&crate::ir::TraitDef> {
        self.of(q).trait_of(q)
    }
    fn function_of(&self, q: &QualifiedName) -> Option<&crate::ir::FunctionDef> {
        self.of(q).function_of(q)
    }
    fn impls_of(&self, q: &QualifiedName) -> Vec<&crate::ir::ImplDef> {
        self.of(q).impls_of(q)
    }
    fn held_documents(&self) -> Vec<&crate::ir::IrDocument> {
        let mut out = self.0.held_documents();
        out.extend(TypeLookup::held_documents(&*self.1));
        out
    }
}

/// `docs` beside R8's own declarations.
pub(in crate::ir::build) fn beside(docs: DocumentSet) -> Both {
    Both(docs, crate::registry::Registry::new().snapshot())
}

pub(in crate::ir::build) fn both() -> Both {
    beside(docs())
}

pub(in crate::ir::build) fn name(n: &str) -> F {
    Form::Name(n.into(), Found::Nothing)
}

pub(in crate::ir::build) fn given(form: F) -> GivenArgument<i32> {
    GivenArgument {
        name: None,
        form,
        text: "a".into(),
    }
}

pub(in crate::ir::build) fn call(function: &str, found: Found, args: Vec<F>) -> F {
    Form::Call {
        function: function.into(),
        found,
        args: args.into_iter().map(given).collect(),
    }
}

/// `clean(...)`, a call that a step can make.
pub(in crate::ir::build) fn clean(args: Vec<F>) -> F {
    call("clean", Found::Function(q("demo::clean")), args)
}

pub(in crate::ir::build) fn when(then: F, otherwise: Option<F>) -> F {
    Form::If {
        condition: Ok(Logic::Null),
        then: Box::new(then),
        otherwise: otherwise.map(Box::new),
    }
}

pub(in crate::ir::build) fn line(name: &str, form: F) -> Line<i32> {
    Line {
        name: (!name.is_empty()).then(|| name.into()),
        form,
        text: "clean(raw)".into(),
    }
}

/// The refusals of `lines` in a workflow of the parameter `file`, each as its
/// code, its path, and its sentence in `s`.
pub(in crate::ir::build) fn refusals(
    lines: &[Line<i32>],
    s: &dyn Syntax,
) -> Vec<(&'static str, String, String)> {
    match read_body(
        &Body::new(lines.to_vec()),
        &["file".into()],
        &both(),
        &|_| None,
    ) {
        Ok(_) => Vec::new(),
        Err(e) => (e.into_iter())
            .map(|e| (e.code, e.path.clone(), e.message_in(s)))
            .collect(),
    }
}

/// The one refusal of `lines` in R, with its code and its path.
pub(in crate::ir::build) fn one(lines: &[Line<i32>], code: &str, path: &str) -> String {
    let mut found = refusals(lines, &RSyntax);
    assert_eq!(found.len(), 1, "{found:?}");
    let (c, p, text) = found.remove(0);
    assert_eq!((c, p.as_str()), (code, path), "{text}");
    text
}

/// Braces around `lines`.
fn block(lines: Vec<Line<i32>>) -> F {
    Form::Block(lines)
}

fn several() -> F {
    block(vec![line("a", clean(vec![])), line("b", clean(vec![]))])
}

/// Braces around one expression are read as the expression, wherever it
/// stands, and an `if` whose sides assign one name is the step of that name.
#[test]
fn braces_around_one_expression_are_what_they_hold() {
    let braced = |f: F| block(vec![line("", block(vec![line("", f)]))]);
    let call = || clean(vec![name("file")]);
    let read = |l: Line<i32>| Body::new(vec![l]);
    let same = |braces: F, plain: F| {
        assert_eq!(read(line("x", braces)), read(line("x", plain)));
    };
    same(braced(call()), call());
    same(clean(vec![braced(name("file"))]), call());
    let sides = || when(call(), Some(name("file")));
    same(when(braced(call()), Some(braced(name("file")))), sides());
    same(braced(sides()), sides());
    let to = |n: &str, f: F| block(vec![line(n, f)]);
    let step = read(line("x", sides()));
    let assigned = when(to("x", call()), Some(to("x", name("file"))));
    assert_eq!(read(line("", assigned.clone())), step);
    assert_eq!(read(line("", braced(assigned))), step);
    assert_eq!(read(line("", to("x", sides()))), step);
    let one_side = read(line("x", when(call(), None)));
    assert_eq!(read(line("", when(to("x", call()), None))), one_side);

    let side = "in step 1, the value after `if` and the value after `else` must each be one call or an earlier step, not ";
    let two = [line("", when(to("a", call()), Some(to("b", call()))))];
    let found = refusals(&two, &RSyntax);
    let paths: Vec<_> = found.iter().map(|f| (f.0, f.1.as_str())).collect();
    let at = |p| ("workflow_form", p);
    assert_eq!(
        paths,
        [at("/steps/0/value/then"), at("/steps/0/value/otherwise")]
    );
    assert_eq!(
        found[0].2,
        format!(
            "{side}an assignment of `a`; give `a` a step of its own, as `a <- if (condition) call()`"
        )
    );
    let half = [line("", when(to("a", call()), Some(name("file"))))];
    one(&half, "workflow_form", "/steps/0/value/then");
    let empty = [line("x", when(block(vec![]), None))];
    assert_eq!(
        one(&empty, "workflow_form", "/steps/0/value/then"),
        "in step `x`, the value after `if` must be one call or an earlier step, not an empty block; write one call in it"
    );
    let named = [line("x", to("y", call()))];
    assert!(one(&named, "workflow_form", "/steps/0/value").ends_with(
        "not an assignment of `y`; give `y` a step of its own, and read it in the steps after"
    ));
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
            format!("{step}`raw` alone; read `raw` itself in the steps after it"),
        ),
        (
            member(name("raw")),
            format!("{step}`raw$a` alone; read `raw$a` itself in the steps after it"),
        ),
        (
            member(clean(vec![])),
            "a step of a workflow must be one call, and step `x` has a call of `clean()` inside it; make that call a step of its own before step `x`, and write the name of the new step in place of the call".to_string(),
        ),
        (
            Form::Constant(1),
            format!("{step}a constant; write the constant in the call that reads it"),
        ),
        (
            several(),
            format!(
                "{step}a block of several lines; write each line as a step of its own, with the condition where it needs one"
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
                "{step}a pipe; give each call of the pipe a step of its own, which reads the step before it"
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
                "{step}a call of `return()`; leave `return()` out: the last step gives the result of the workflow"
            ),
        ),
        (
            Form::Other(OtherForm::Replacement("raw$a <- 1".into())),
            format!(
                "{step}`raw$a <- 1`, which changes a part of a value; call a function that returns the changed value, and give that value a new name"
            ),
        ),
    ];
    for (form, text) in cases {
        let lines = [line("x", form)];
        assert_eq!(one(&lines, "workflow_form", "/steps/0/value"), text);
    }
    let nested = [line("x", clean(vec![name("file"), clean(vec![])]))];
    assert_eq!(
        one(&nested, "workflow_form", "/steps/0/value/args/1/value"),
        "a step of a workflow must be one call, and step `x` has a call of `clean()` inside it; make that call a step of its own before step `x`, and write the name of the new step in place of the call"
    );
    let empty = [line(
        "x",
        clean(vec![Form::Other(OtherForm::EmptyArgument)]),
    )];
    assert_eq!(
        one(&empty, "workflow_form", "/steps/0/value/args/0/value"),
        "each argument of step `x` must be a parameter, an earlier step, a field of one, or a constant, not an empty argument; remove the comma that nothing follows"
    );
    let listed = [line(
        "x",
        clean(vec![Form::List(vec![given(plus())], None)]),
    )];
    one(
        &listed,
        "workflow_form",
        "/steps/0/value/args/0/value/args/0/value",
    );
    let side = "in step `x`, the value after `if` and the value after `else` must each be one call or an earlier step, not ";
    let chain = [line(
        "x",
        when(clean(vec![]), Some(when(clean(vec![]), None))),
    )];
    assert_eq!(
        one(&chain, "workflow_form", "/steps/0/value/otherwise"),
        format!(
            "{side}an `if` inside another `if`; give the inner `if` a step of its own, and write its name here"
        )
    );
    let block = [line("x", when(several(), None))];
    one(&block, "workflow_form", "/steps/0/value/then");
}

/// A line without a name has a suggestion of a free one, and a line of a wrong
/// form has that refusal alone.
#[test]
fn a_line_without_a_name_and_an_empty_body_are_refused() {
    assert_eq!(
        one(&[], "workflow_form", "/steps"),
        "the body of the workflow must hold at least one step, such as `result <- f(x)`"
    );
    let unnamed = || line("", clean(vec![]));
    assert_eq!(
        one(&[unnamed()], "workflow_form", "/steps/0"),
        "step 1 must give its value a name: `result <- clean(raw)`"
    );
    let taken = [line("result", clean(vec![])), unnamed()];
    assert_eq!(
        one(&taken, "workflow_form", "/steps/1"),
        "step 2 must give its value a name: `step_2 <- clean(raw)`"
    );
    let mut long = unnamed();
    long.text = "clean(\n  raw\n)".into();
    assert_eq!(
        one(&[long], "workflow_form", "/steps/0"),
        "step 1 must give its value a name: `result <- ...`"
    );
    let form = [line("", Form::Other(OtherForm::Loop))];
    assert!(one(&form, "workflow_form", "/steps/0/value").starts_with("step 1 must be one call"));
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
        "step 1 must have a name of its own, not `file`, the name of a parameter; choose another name, and read it in the steps after"
    );
    let repeated = [step("raw"), step("a"), step("raw")];
    assert_eq!(
        one(&repeated, "workflow_step_name", "/steps/2/name"),
        "step 3 must have a name of its own, not `raw`, the name of step 1; choose another name, and read it in the steps after"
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
        "`w()`, which is a workflow; write the steps of that workflow here",
    );
    is(
        "Cohort",
        Found::Type(q("demo::Cohort")),
        "`Cohort`, which is a table type; declare a function with new_function() that returns the table",
    );
    is(
        "Kernel",
        Found::Type(q("demo::Kernel")),
        "`Kernel`, which is an enum; call the constructor of a variant, such as `Kernel@Rbf()`",
    );
    is(
        "file",
        Found::Object,
        "`file`, which is not the name of a function; give the name of a function declared with new_function()",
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
    // `...` takes no type: `x` stands for a leading one.
    let dots = |before: &[&str]| {
        let names = before.iter().chain(&["...", "sep"]);
        Found::Plain(names.map(|n| (n.to_string(), None)).collect())
    };
    is(
        "base::paste",
        dots(&[]),
        "`base::paste()`, which is a function without types; declare it as a typed function, with its types: `paste <- new_function(\"paste\", function(x = arg(...)) base::paste(x), return_type = ...)`",
    );
    is(
        "stats::median",
        dots(&["y"]),
        "`stats::median()`, which is a function without types; declare it as a typed function, with its types: `median <- new_function(\"median\", function(y = arg(...)) stats::median(y), return_type = ...)`",
    );
}

/// Each callee, by its qualified name, with the parameters that arguments
/// match. A method has the identifier of its own in place of its trait's name.
#[test]
fn a_callee_has_its_parameters() {
    let docs = docs();
    let of = |found: Found| {
        let t = target(&found, &docs).unwrap();
        let params: Vec<_> = t.params.iter().map(|p| (p.name, p.required)).collect();
        (t.callee, t.function, params, t.positional, t.dots)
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
        line("raw.data", several()),
        line("file", when(Form::Constant(1), Some(several()))),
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
        "step 1 must give its value a name: `result = clean(raw)`"
    );
}

/// The arguments of a call, each a name (`""` for none), a value, and its
/// text.
pub(in crate::ir::build) fn with(function: &str, found: Found, args: Vec<(&str, F, &str)>) -> F {
    let args = (args.into_iter())
        .map(|(name, form, text)| GivenArgument {
            name: (!name.is_empty()).then(|| name.into()),
            form,
            text: text.into(),
        })
        .collect();
    Form::Call {
        function: function.into(),
        found,
        args,
    }
}

pub(in crate::ir::build) fn fit(args: Vec<(&str, F, &str)>) -> F {
    with("fit", Found::Function(q("demo::fit")), args)
}

pub(in crate::ir::build) fn map(args: Vec<(&str, F, &str)>) -> F {
    let found = Found::Generic {
        trait_name: q("R8::map"),
        method: "map".into(),
    };
    with("r8map", found, args)
}

pub(in crate::ir::build) fn list(items: Vec<(&str, F, &str)>) -> F {
    match with("list", Found::Nothing, items) {
        Form::Call { args, .. } => Form::List(args, None),
        _ => unreachable!("a call"),
    }
}

pub(in crate::ir::build) fn function(n: &str) -> F {
    Form::Name(n.into(), Found::Function(q(&format!("demo::{n}"))))
}

/// `raw <- fit(file, 1)`, which later lines read.
fn raw() -> Line<i32> {
    line(
        "raw",
        fit(vec![
            ("", name("file"), "file"),
            ("", Form::Constant(1), "1"),
        ]),
    )
}

/// The one refusal of `form` as the step `x`, the second line, after `raw`.
fn second(form: F, code: &str, path: &str) -> String {
    one(
        &[raw(), line("x", form)],
        code,
        &format!("/steps/1/value{path}"),
    )
}

fn path(names: &[&str]) -> FieldPath {
    FieldPath::new(names).unwrap()
}

/// Arguments match by full name, then by position, and stand in the order of
/// the parameters; those of `...` follow, by their names.
#[test]
fn a_body_gives_its_steps() {
    use ReadArgument as A;
    let brief = || Form::Member(Box::new(name("raw")), "brief".into());
    let kernel = Form::Name("Kernel".into(), Found::Type(q("demo::Kernel")));
    let question = with(
        "question",
        Found::Question,
        vec![("show", brief(), "raw$brief"), ("", kernel, "Kernel")],
    );
    let further = clean(vec![name("raw")]);
    let Form::Call { found, .. } = further else {
        unreachable!("a call")
    };
    let further = with(
        "clean",
        found,
        vec![
            ("by", Form::Constant(3), "3"),
            (
                "n",
                list(vec![
                    ("a", Form::Constant(4), "4"),
                    ("", Form::Constant(5), "5"),
                ]),
                "",
            ),
            ("", name("raw"), "raw"),
        ],
    );
    let mapped = map(vec![
        ("", name("raw"), "raw"),
        ("", function("fit"), "fit"),
        (
            "args",
            list(vec![("size", brief(), ""), ("seed", Form::Constant(6), "")]),
            "",
        ),
    ]);
    let lines = [
        line(
            "raw",
            fit(vec![
                ("size", name("file"), ""),
                ("", Form::Constant(1), ""),
            ]),
        ),
        line("asked", when(question, Some(brief()))),
        line("more", when(name("raw"), None)),
        line("cleaned", further),
        line("mapped", mapped),
    ];
    let (params, docs) = (["file".into()], both());
    let body = Body::new(lines.to_vec());
    let steps = read_body(&body, &params, &docs, &|_| None).unwrap();
    let names: Vec<&str> = steps.iter().map(|s| s.name.as_str()).collect();
    assert_eq!(names, ["raw", "asked", "more", "cleaned", "mapped"]);
    let call = |callee, args: Vec<(&str, A<'static, i32>)>| {
        let args = args.into_iter().map(|(n, a)| (n.into(), a)).collect();
        ReadValue::Always(ReadAction::Call(callee, args))
    };
    let f = |n: &str| Callee::Function(q(n));
    assert_eq!(
        steps[0].value,
        call(
            f("demo::fit"),
            vec![("x", A::Constant(&1)), ("size", A::Source(path(&["file"])))]
        )
    );
    assert_eq!(
        steps[1].value,
        ReadValue::If {
            condition: &Ok(Logic::Null),
            then: ReadBranch::Action(ReadAction::Question {
                ty: A::Type(FieldType::Named {
                    name: q("demo::Kernel")
                }),
                show: Some(path(&["raw", "brief"])),
            }),
            otherwise: Some(ReadBranch::Earlier(path(&["raw", "brief"]))),
        }
    );
    assert_eq!(
        steps[2].value,
        ReadValue::If {
            condition: &Ok(Logic::Null),
            then: ReadBranch::Earlier(path(&["raw"])),
            otherwise: None,
        }
    );
    let items = vec![(Some("a"), A::Constant(&4)), (None, A::Constant(&5))];
    assert_eq!(
        steps[3].value,
        call(
            f("demo::clean"),
            vec![
                ("x", A::Source(path(&["raw"]))),
                ("n", A::List(items, None)),
                ("by", A::Constant(&3))
            ]
        )
    );
    let named = vec![
        ("size".into(), A::Source(path(&["raw", "brief"]))),
        ("seed".into(), A::Constant(&6)),
    ];
    assert_eq!(
        steps[4].value,
        call(
            Callee::Generic(q("R8::map")),
            vec![
                ("x", A::Source(path(&["raw"]))),
                ("f", A::Function(q("demo::fit"))),
                ("args", A::Named(named))
            ]
        )
    );
}

/// An argument that matches no parameter, one given twice, and one left out.
#[test]
fn an_argument_matches_a_parameter_by_its_full_name_or_by_position() {
    let x = || ("", name("raw"), "raw");
    let two = || ("", Form::Constant(2), "2");
    let refused = |args, path: &str| second(fit(args), "workflow_argument", path);
    assert_eq!(
        refused(vec![x(), ("siz", Form::Constant(2), "2")], "/args/1"),
        "in step `x`, `siz` is not a parameter of `fit()`; write `size = 2`, the parameter whose name begins with `siz`"
    );
    assert_eq!(
        refused(vec![x(), two(), ("s", Form::Constant(2), "2")], "/args/2"),
        "in step `x`, `s` is not a parameter of `fit()`; write the full name of `seed` or `steps`, which both begin with `s`"
    );
    assert_eq!(
        refused(
            vec![x(), two(), ("sead", Form::Constant(2), "2")],
            "/args/2"
        ),
        "in step `x`, `sead` is not a parameter of `fit()`; use the parameter `seed`, whose name is nearest"
    );
    assert_eq!(
        refused(
            vec![x(), two(), ("other", Form::Constant(2), "2")],
            "/args/2"
        ),
        "in step `x`, `other` is not a parameter of `fit()`; give it as `seed` or `steps`, or leave it out"
    );
    assert_eq!(
        refused(vec![x(), two(), ("", Form::Constant(7), "7")], "/args/2"),
        "in step `x`, the argument `7` follows `size`, the last parameter of `fit()` that takes an argument by position; write `seed = 7`: the parameters after `size` take their arguments by name"
    );
    let dose = |args| with("Dose", Found::Type(q("demo::Dose")), args);
    let three = dose(vec![two(), two(), two()]);
    assert_eq!(
        second(three, "workflow_argument", "/args/2"),
        "in step `x`, the argument `2` follows `note`, the last parameter of `Dose()` that takes an argument by position; leave it out"
    );
    let size = || ("size", Form::Constant(2), "2");
    assert_eq!(
        refused(vec![x(), size(), size()], "/args/2"),
        "step `x` must give `size` to `fit()` once, not twice; remove one of the two arguments"
    );
    assert_eq!(
        refused(vec![x()], ""),
        "step `x` must give `size` to `fit()`, which has no default for it; add `size = ...` to the call"
    );
    assert_eq!(
        refused(vec![], ""),
        "step `x` must give `x` and `size` to `fit()`, which has no default for them; add `x = ...` and `size = ...` to the call"
    );
    assert_eq!(
        second(dose(vec![]), "workflow_argument", ""),
        "step `x` must give `mg` to `Dose()`, which has no default for it; add `mg = ...` to the call"
    );
    let rbf = Found::Variant(q("demo::Kernel"), Name::new("Rbf").unwrap());
    assert_eq!(
        second(with("Kernel@Rbf", rbf, vec![]), "workflow_argument", ""),
        "step `x` must give `sigma` to `Kernel@Rbf()`, which has no default for it; add `sigma = ...` to the call"
    );
}

/// `...` takes named arguments alone, each once.
#[test]
fn a_further_argument_has_a_name() {
    let clean = |args| with("clean", Found::Function(q("demo::clean")), args);
    let given = || vec![("", name("raw"), "raw"), ("n", Form::Constant(1), "1")];
    let mut unnamed = given();
    unnamed.push(("", Form::Constant(9), "9"));
    assert_eq!(
        second(clean(unnamed), "workflow_argument", "/args/2"),
        "in step `x`, the argument `9` must have a name, as each further argument of `clean()` does; write `name = 9`, with the name that the function gives it"
    );
    let mut twice = given();
    twice.extend([
        ("by", Form::Constant(1), "1"),
        ("by", Form::Constant(2), "2"),
    ]);
    second(clean(twice), "workflow_argument", "/args/3");
}

/// A name that a line reads is a parameter or an earlier step.
#[test]
fn a_name_that_gives_no_value_is_refused() {
    let read = |n: &str, found| {
        let form = Form::Name(n.into(), found);
        fit(vec![("", form, n), ("", Form::Constant(1), "1")])
    };
    let refused = |n: &str, found| {
        let lines = [
            raw(),
            line("x", read(n, found)),
            line("later", read("raw", Found::Nothing)),
        ];
        one(&lines, "workflow_source", "/steps/1/value/args/0/value")
    };
    let must = |n: &str, rest: &str| {
        format!("`{n}`, which step `x` reads, must be a parameter or an earlier step, not {rest}")
    };
    assert_eq!(
        refused("x", Found::Nothing),
        must("x", "the step itself; read an earlier step")
    );
    assert_eq!(
        refused("later", Found::Nothing),
        must("later", "a later step; move `later` before step `x`")
    );
    assert_eq!(
        refused("rawr", Found::Nothing),
        must(
            "rawr",
            "a name that the workflow lacks; use `raw`, whose name is nearest"
        )
    );
    assert_eq!(
        refused("threshold", Found::Nothing),
        must(
            "threshold",
            "a name that the workflow lacks; make `threshold` a parameter of the workflow"
        )
    );
    assert_eq!(
        refused("threshold", Found::Object),
        must(
            "threshold",
            "an object outside the workflow; write `val(threshold)` to use the value that it has now, or make `threshold` a parameter of the workflow"
        )
    );
    assert_eq!(
        refused("mean", Found::Plain(vec![])),
        must(
            "mean",
            "a function; call it in a step of its own, or give it as `f` of `r8map()`"
        )
    );
    // The mark of a value of a session is no part of the parameter's name.
    let lines = [raw(), line("x", read("@threshold", Found::SessionValue))];
    let text = format!("{:?}", refusals(&lines, &Neutral));
    let rest = "a value of the session; make `threshold` a parameter of the workflow";
    assert!(text.contains(&must("@threshold", rest)), "{text}");
    // A step of the name of an object of the host comes before the object.
    let lines = [raw(), line("x", read("raw", Found::Object))];
    assert_eq!(refusals(&lines, &RSyntax), []);
    // A side of a condition, and the field of a name, read as an argument does.
    let side = [line("x", when(name("raw"), None))];
    one(&side, "workflow_source", "/steps/0/value/then");
    let field = Form::Member(Box::new(name("rawr")), "a".into());
    let lines = [raw(), line("x", when(fit(vec![]), Some(field)))];
    let found = refusals(&lines, &RSyntax);
    let paths: Vec<&str> = found.iter().map(|f| f.1.as_str()).collect();
    assert_eq!(paths, ["/steps/1/value/then", "/steps/1/value/otherwise"]);
}

/// A list holds constants, except the further arguments of `map`, which have
/// names and may be steps.
#[test]
fn a_list_holds_constants() {
    let size = list(vec![("", list(vec![("", name("raw"), "raw")]), "")]);
    let nested = fit(vec![("", name("raw"), "raw"), ("", size, "")]);
    assert_eq!(
        second(
            nested,
            "workflow_constant",
            "/args/1/value/args/0/value/args/0/value"
        ),
        "the list for `size` in step `x` must hold constants alone, not `raw`; build the list in a typed function"
    );
    let mapped = |args| {
        map(vec![
            ("", name("raw"), "raw"),
            ("", function("fit"), "fit"),
            ("args", args, ""),
        ])
    };
    assert_eq!(
        second(
            mapped(list(vec![("", name("raw"), "raw")])),
            "workflow_argument",
            "/args/2/value/args/0/value"
        ),
        "each item of `args` in step `x` must have the name of a parameter of `f`, not `raw` without a name; write `name = raw`, with the name that `f` gives it"
    );
    let inner = list(vec![("size", list(vec![("", name("raw"), "raw")]), "")]);
    second(
        mapped(inner),
        "workflow_constant",
        "/args/2/value/args/0/value/args/0/value",
    );
}

/// `r8map()` calls a typed function, by its name.
#[test]
fn map_takes_a_typed_function() {
    let refused = |f: F| {
        let form = map(vec![("", name("raw"), "raw"), ("f", f, "f")]);
        second(form, "workflow_callee", "/args/1/value")
    };
    let must = "`f` of `r8map()` in step `x` must be a typed function, not ";
    assert_eq!(
        refused(Form::Name("Dose".into(), Found::Type(q("demo::Dose")))),
        format!(
            "{must}`Dose()`, which is a generic or a constructor; declare a function with new_function() that calls it, and give that one as `f`"
        )
    );
    assert!(refused(function("log_it")).contains("which states no `return_type`"));
    assert!(refused(Form::Name("sd".into(), Found::Plain(vec![]))).contains("without types"));
    assert!(refused(name("raw")).contains("`raw`, which is not the name of a function"));
    // Which constant it is, the check of the steps reads.
    let constant = vec![("", name("raw"), "raw"), ("f", Form::Constant(1), "1")];
    assert_eq!(refusals(&[raw(), line("x", map(constant))], &RSyntax), []);
    assert!(refused(name("quantify")).contains("`quantify()`, which is not declared"));
}

/// `question()` takes a type and shows a value.
#[test]
fn an_argument_of_another_kind_is_refused() {
    let question = |args| with("question", Found::Question, args);
    let kernel = || {
        let kernel = Form::Name("Kernel".into(), Found::Type(q("demo::Kernel")));
        ("", kernel, "Kernel")
    };
    assert_eq!(
        second(
            question(vec![("", name("raw"), "raw")]),
            "workflow_argument",
            "/type"
        ),
        "`type` of `question()` in step `x` must be a type, such as a struct or an enum, not a value of the workflow"
    );
    assert_eq!(
        second(
            question(vec![kernel(), ("show", Form::Constant(1), "1")]),
            "workflow_argument",
            "/show"
        ),
        "`show` of `question()` in step `x` must be a parameter, an earlier step, or a field of one, not a constant"
    );
    second(question(vec![]), "workflow_argument", "");
}

/// `...` as an argument is refused with an argument written by itself.
#[test]
fn dots_as_an_argument_are_refused() {
    let args = vec![("", name("..."), "..."), ("size", Form::Constant(1), "1")];
    let l = with("fit", Found::Function(q("demo::fit")), args);
    assert_eq!(
        second(l, "workflow_source", "/args/0/value"),
        "step `x` must name each of its arguments, not pass them on with `...`; write each argument by itself, such as `f(x = x)`"
    );
}
