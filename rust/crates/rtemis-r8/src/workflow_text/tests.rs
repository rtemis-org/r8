use super::*;
use crate::compiled::Snapshot;
use crate::ir::{CalcDef, IntegerType, IrDocument};
use crate::problem::RSyntax;
use crate::registry::Registry;

/// The types and the functions of `demo`.
const DECLARED: &str = r#"
    "types": [
        {"kind": "struct", "name": "Review", "version": 1, "fields": [
            {"name": "agreed", "type": {"kind": "logical"}}]},
        {"kind": "table", "name": "Visits", "version": 1, "open": true, "columns": [
            {"name": "age", "type": {"kind": "double"}}]}],
    "functions": [
        {"name": "read_visits", "version": 1, "return_type": {"kind": "named", "name": "demo::Visits"},
         "params": [{"name": "path", "type": {"kind": "character"}},
                    {"name": "sheet", "type": {"kind": "integer"}, "default": 1},
                    {"name": "skip", "type": {"kind": "integer"}, "default": 0}],
         "rules": [{"id": "SKIP", "invariant": {">=": [{"val": ["skip"]}, 0]}}]},
        {"name": "count", "version": 1, "return_type": {"kind": "integer"},
         "params": [{"name": "x", "type": {"kind": "named", "name": "demo::Visits"}}],
         "ensures": [{"invariant": {">=": [{"val": [".result"]}, 0]}}]},
        {"name": "report", "version": 1, "return_type": {"kind": "character"},
         "params": [{"name": "n", "type": {"kind": "integer"}},
                    {"name": "review", "type": {"kind": "option", "inner": {"kind": "named", "name": "demo::Review"}}}]}]"#;

fn call(callee: &str, args: &[(&str, &str)]) -> String {
    let (kind, name) = callee.split_once(' ').unwrap();
    let args: Vec<String> = (args.iter())
        .map(|(n, v)| format!(r#"{{"name": "{n}", "value": {v}}}"#))
        .collect();
    format!(
        r#"{{"kind": "call", "callee": {{"kind": "{kind}", "name": "{name}"}}, "args": [{}]}}"#,
        args.join(", ")
    )
}

fn source(path: &[&str]) -> String {
    format!(r#"{{"kind": "source", "path": {path:?}}}"#)
}

fn integer(i: i32) -> String {
    format!(
        r#"{{"kind": "constant", "constant": {{"kind": "value", "type": {{"kind": "integer"}}, "value": {i}}}}}"#
    )
}

/// The workflow `demo::w` of `params` and the steps `steps`, declared in a
/// registry, and the registry's declarations.
fn declared(params: &str, steps: &[(&str, String)]) -> (WorkflowDef, std::sync::Arc<Snapshot>) {
    let r = Registry::new();
    let read = |members: &str| {
        let text = format!(r#"{{"$ir": 1, "namespace": "demo", {members}}}"#);
        IrDocument::from_json(&text, &*r.snapshot()).unwrap()
    };
    let doc = read(DECLARED);
    for t in &doc.types {
        assert!(
            r.declare_type(&doc.namespace, t.clone())
                .unwrap()
                .problems
                .is_empty()
        );
    }
    for f in &doc.functions {
        let out = r.declare_function(&doc.namespace, f.clone()).unwrap();
        assert!(out.problems.is_empty(), "{:?}", out.problems);
    }
    let steps: Vec<String> = (steps.iter())
        .map(|(n, v)| format!(r#"{{"name": "{n}", "value": {v}}}"#))
        .collect();
    let doc = read(&format!(
        r#""workflows": [{{"name": "w", "params": [{params}], "steps": [{}]}}]"#,
        steps.join(", ")
    ));
    let def = doc.workflows[0].clone();
    let out = r.declare_workflow(&doc.namespace, def.clone()).unwrap();
    assert!(out.problems.is_empty(), "{:?}", out.problems);
    (def, r.snapshot())
}

const FILE: &str = r#"{"name": "file", "type": {"kind": "character"}}"#;

fn printed(params: &str, steps: &[(&str, String)], full: bool) -> Vec<String> {
    let (def, docs) = declared(params, steps);
    let q = QualifiedName::parse("demo::w").unwrap();
    let (none, more) = (HashMap::new(), "print(x, full = TRUE)");
    workflow_text(&q, &def, &*docs, &none, full, more, &RSyntax, 80).plain_lines()
}

fn line_of(params: &str, steps: &[(&str, String)], width: usize) -> String {
    let (def, docs) = declared(params, steps);
    let q = QualifiedName::parse("demo::w").unwrap();
    workflow_line(&q, &def, &*docs, &RSyntax, width)
}

fn cleaning() -> Vec<(&'static str, String)> {
    let rule = r#"{"kind": "constant", "constant": {"kind": "rule",
        "rule": {"invariant": {">=": [{"val": ["age"]}, 18]}}}}"#;
    let question = r#"{"kind": "if", "condition": {">": [{"val": ["n"]}, 0]}, "then":
        {"kind": "question", "type": {"kind": "named", "name": "demo::Review"}, "show": ["adults"]}}"#;
    let count = |x: &str| call("function demo::count", &[("x", &source(&[x]))]);
    vec![
        (
            "visits",
            call(
                "function demo::read_visits",
                &[("path", &source(&["file"])), ("skip", &integer(2))],
            ),
        ),
        (
            "adults",
            call(
                "function R8::filter",
                &[("x", &source(&["visits"])), ("rule", rule)],
            ),
        ),
        ("n", count("adults")),
        ("review", question.to_string()),
        (
            "total",
            format!(
                r#"{{"kind": "if", "condition": {{">": [{{"val": ["n"]}}, 9]}}, "then": {}, "otherwise": {}}}"#,
                count("adults"),
                count("visits")
            ),
        ),
        (
            "out",
            call(
                "function demo::report",
                &[("n", &source(&["total"])), ("review", &source(&["review"]))],
            ),
        ),
    ]
}

#[test]
fn a_print_states_each_step_with_its_arguments_and_types() {
    let text = r#"<r8 workflow demo::w>
w(file)
  file  character
  -> character, from out
6 steps, 1 question:
  visits <- read_visits(file, skip = 2L)
    path = file  character
    skip = 2L    integer
    -> demo::Visits
    rule SKIP: skip >= 0
  adults <- r8filter(visits, rule(age >= 18))
    x = visits              demo::Visits
    rule = rule(age >= 18)
    -> demo::Visits
  n <- count(adults)
    x = adults  demo::Visits
    -> integer
    ensures: .result >= 0
  review <- question(Review, show = adults)
    if n > 0
    show = adults  demo::Visits
    -> optional demo::Review
  total <- count(adults)
    if n > 9
      x = adults  demo::Visits
      ensures: .result >= 0
    otherwise count(visits)
      x = visits  demo::Visits
      ensures: .result >= 0
    -> integer
  out <- report(total, review)
    n = total        integer
    review = review  optional demo::Review
    -> character"#;
    let lines = printed(FILE, &cleaning(), false);
    assert_eq!(lines.join("\n"), text);
    // Up to `LONG` steps, the print is whole.
    assert_eq!(printed(FILE, &cleaning(), true), lines);
}

/// A map names its function and gives each further argument the type of that
/// function's parameter; an argument that its type does not decide is checked at
/// the run.
#[test]
fn a_print_states_a_map_and_what_the_run_checks() {
    let params = r#"{"name": "files", "type": {"kind": "vec", "element": {"kind": "character"}}},
        {"name": "skip", "type": {"kind": "option", "inner": {"kind": "integer"}}}"#;
    let named = format!(
        r#"{{"kind": "named", "args": [{{"name": "skip", "value": {}}}]}}"#,
        source(&["skip"])
    );
    let function = r#"{"kind": "function", "name": "demo::read_visits"}"#;
    let map = call(
        "generic R8::map",
        &[
            ("x", &source(&["files"])),
            ("f", function),
            ("args", &named),
        ],
    );
    let text = r#"<r8 workflow demo::w>
w(files, skip)
  files  vector of character
  skip   integer or NA
  -> vector of demo::Visits, from all
1 step:
  all <- r8map(files, read_visits, skip = skip)
    x = files        vector of character
    f = read_visits  function
    skip = skip      integer or NA, checked at the run
    -> vector of demo::Visits"#;
    assert_eq!(printed(params, &[("all", map)], false).join("\n"), text);
}

/// Above `LONG` steps each step is one line, cut at the width, and the last line
/// names the call that prints every line.
#[test]
fn a_long_workflow_prints_a_line_for_each_step() {
    let mut steps = cleaning();
    let names = ["a", "b", "c", "d", "e", "f", "g"];
    let count = || call("function demo::count", &[("x", &source(&["visits"]))]);
    steps.extend(names.map(|n| (n, count())));
    let lines = printed(FILE, &steps, false);
    let text = r#"<r8 workflow demo::w>
w(file)
  file  character
  -> integer, from g
13 steps, 1 question:
  visits <- read_visits(file, skip = 2L) -> demo::Visits
  adults <- r8filter(visits, rule(age >= 18)) -> demo::Visits
  n <- count(adults) -> integer
  review <- question(Review, show = adults) -> optional demo::Review, if n > 0
  total <- count(adults) -> integer, if n > 9, otherwise count(visits)
  out <- report(total, review) -> character
  a <- count(visits) -> integer
  b <- count(visits) -> integer
  c <- count(visits) -> integer
  d <- count(visits) -> integer
  e <- count(visits) -> integer
  f <- count(visits) -> integer
  g <- count(visits) -> integer
Every line: print(x, full = TRUE)"#;
    assert_eq!(lines.join("\n"), text);
    assert!(printed(FILE, &steps, true).len() > 40);
}

#[test]
fn a_line_states_the_parameters_the_result_and_the_counts() {
    let line = "<r8 workflow demo::w> (file: character) -> character, 6 steps, 1 question";
    assert_eq!(line_of(FILE, &cleaning(), 100), line);
    let line = "<r8 workflow demo::w> (file: character) -> demo::Visits, 1 step";
    assert_eq!(line_of(FILE, &cleaning()[..1], 100), line);
    // The counts stay whole where the width cuts the parameters.
    let line = line_of(FILE, &cleaning(), 50);
    assert_eq!(
        line,
        "<r8 workflow demo::w> (1 parameter) -> character, 6 steps, 1 question"
    );
}

/// Each kind of a constant is written as the call that gives it, and a long one
/// is cut.
#[test]
fn a_constant_is_written_as_its_call() {
    let text = |constant: Constant| {
        let (def, docs) = declared(FILE, &cleaning()[..1]);
        let reader = Reader {
            def: &def,
            namespace: "demo",
            lookup: &*docs,
            s: &RSyntax,
        };
        reader.constant(&constant)
    };
    let int = |i: i32| Constant::Value {
        ty: FieldType::Integer(IntegerType::default()),
        value: Literal::Integer(i),
    };
    let integer = FieldType::Integer(IntegerType::default());
    let path = |name: &str| Logic::Path(FieldPath::new(&[name]).unwrap());
    let calc = |ty, names| {
        Constant::Calc(CalcDef {
            expr: path("age"),
            ty,
            names,
        })
    };
    let texts = [
        text(int(2)),
        text(Constant::Type(integer.clone())),
        text(calc(None, None)),
        text(calc(Some(integer.clone()), Some(vec!["a".into()]))),
        text(Constant::List(vec![
            (None, int(1)),
            (Some("k".into()), int(2)),
        ])),
        text(Constant::List((0..30).map(|i| (None, int(i))).collect())),
    ];
    assert_eq!(
        texts,
        [
            "2L",
            "type_integer()",
            "calc(age)",
            "calc(age, type = type_integer(), name...",
            "list(1L, k = 2L)",
            "list(0L, 1L, 2L, 3L, 4L, 5L, 6L, 7L, ...",
        ]
    );
}

/// A constructor takes each field by its name, and its type is bare in the
/// workflow's own namespace.
#[test]
fn a_constructor_takes_its_fields_by_name() {
    let yes = r#"{"kind": "constant", "constant": {"kind": "value", "type": {"kind": "logical"}, "value": true}}"#;
    let made = call("struct demo::Review", &[("agreed", yes)]);
    let lines = printed(FILE, &[("review", made)], false);
    let step = [
        "  review <- Review(agreed = TRUE)",
        "    agreed = TRUE  logical",
        "    -> demo::Review",
    ];
    assert_eq!(lines[5..], step);
}
