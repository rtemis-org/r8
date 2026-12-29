use super::*;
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

/// A registry that holds the workflow `demo::w` of `params` and the steps
/// `steps`, and that workflow.
fn declared(params: &str, steps: &[(&str, String)]) -> (WorkflowDef, Registry) {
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
    (def, r)
}

/// A registry of the snapshot of another holds its workflow, with its digest, and a
/// declaration there leaves the snapshot as it is.
#[test]
fn a_registry_of_a_snapshot_holds_its_workflow() {
    let (def, r) = declared(FILE, &cleaning());
    let host = crate::name::Name::new("r8").unwrap();
    let of = Registry::of_snapshot(host, r.snapshot());
    let held = |r: &Registry| workflow_of(&r.snapshot(), &name()).unwrap().clone();
    assert_eq!(held(&of), held(&r));
    assert_eq!(workflow_digest(&held(&of)), workflow_digest(&def));
    let before = r.snapshot();
    let other = WorkflowDef {
        name: crate::name::Name::new("other").unwrap(),
        ..def
    };
    let out = of.declare_workflow(&name().namespace, other).unwrap();
    assert!(out.problems.is_empty(), "{:?}", out.problems);
    let count = |s: &Snapshot| s.namespace(&name().namespace).unwrap().workflows.len();
    assert_eq!((count(&before), count(&of.snapshot())), (1, 2));
}

const FILE: &str = r#"{"name": "file", "type": {"kind": "character"}}"#;

fn name() -> QualifiedName {
    QualifiedName::parse("demo::w").unwrap()
}

/// The workflow of `declared()` as the object that declared it holds it.
fn held(params: &str, steps: &[(&str, String)]) -> HeldWorkflow {
    let (def, r) = declared(params, steps);
    HeldWorkflow::of(&r, &name(), Some(&workflow_digest(&def)), None).unwrap()
}

fn printed(params: &str, steps: &[(&str, String)], full: bool) -> Vec<String> {
    let held = held(params, steps);
    held.text(&HashMap::new(), full, &RSyntax, 80).plain_lines()
}

fn line_of(params: &str, steps: &[(&str, String)], width: usize) -> String {
    held(params, steps).line(&RSyntax, width)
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
  -> character, from step out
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
    review = review  optional demo::Review, checked when it runs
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
  -> vector of demo::Visits, from step all
1 step:
  all <- r8map(files, read_visits, skip = skip)
    x = files        vector of character
    f = read_visits  function
    skip = skip      integer or NA, checked when it runs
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
  -> integer, from step g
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
        let (def, r) = declared(FILE, &cleaning()[..1]);
        let docs = r.snapshot();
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
        text(Constant::Each(Logic::Call {
            op: crate::ir::Operator::Each,
            args: Box::default(),
        })),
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
            "each()",
        ]
    );
}

/// A constructor takes each field by its name, and its type is bare in the
/// workflow's own namespace.
#[test]
fn a_default_of_a_file_is_written_as_its_call() {
    let params = r#"{"name": "reads", "type": {"kind": "file", "secondary_files": [".bai"]},
        "default": {"path": "s1.bam", "secondary_files": [".bai"]}}"#;
    let path = r#"{"kind": "constant", "constant": {"kind": "value",
        "type": {"kind": "character"}, "value": "visits.csv"}}"#;
    let steps = [("a", call("function demo::read_visits", &[("path", path)]))];
    let text = printed(params, &steps, true).join("\n");
    let (_, default) = text.split_once("reads = ").expect("a default");
    assert!(
        default.contains("(\"s1.bam\", secondary_files = \".bai\")"),
        "{text}"
    );
}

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

/// A copy whose declaration differs from the registry's is read from its own
/// record, and the registry stays as it is.
#[test]
fn a_copy_is_read_from_its_own_record() {
    let (def, maker) = declared(FILE, &cleaning());
    let digest = workflow_digest(&def);
    let record = maker.workflow_record(&name()).unwrap();
    let own = held(FILE, &cleaning());
    let (_, other) = declared(FILE, &cleaning()[..1]);
    let empty = Registry::new();
    let text = |w: &HeldWorkflow| w.text(&HashMap::new(), true, &RSyntax, 80).plain_lines();
    for registry in [&other, &empty] {
        let before = registry.snapshot();
        let copy = HeldWorkflow::of(registry, &name(), Some(&digest), Some(&record)).unwrap();
        assert_eq!(text(&copy), text(&own));
        assert_eq!(copy.line(&RSyntax, 100), own.line(&RSyntax, 100));
        let same = workflow_of(&before, &name()) == workflow_of(&registry.snapshot(), &name());
        assert!(same);
    }
    // Without a record, the reason states what the session holds, and with one
    // that does not read, what is wrong with it.
    let unheld = |r: &Registry, copy: Option<&Digest>, record: Option<&[u8]>| {
        HeldWorkflow::of(r, &name(), copy, record).unwrap_err()
    };
    assert_eq!(unheld(&other, Some(&digest), None), Unheld::Another);
    assert_eq!(unheld(&empty, Some(&digest), None), Unheld::Unregistered);
    assert_eq!(unheld(&other, None, None), Unheld::AttributesLost);
    let broken = |record: &[u8]| unheld(&other, Some(&digest), Some(record));
    assert_eq!(broken(&record[..record.len() - 1]), Unheld::Damaged);
    assert_eq!(broken(b"text"), Unheld::Damaged);
    let version = env!("CARGO_PKG_VERSION").as_bytes();
    let at = (record.windows(version.len())).position(|w| w == version);
    let mut newer = record.clone();
    newer[at.unwrap()] = b'9';
    assert_eq!(broken(&newer), Unheld::OtherVersion);
}

#[test]
fn a_print_without_steps_states_the_reason() {
    let lines = |why| {
        let params = vec!["file".to_string(), "n".to_string()];
        let defaults = HashMap::from([("n".to_string(), "2L".to_string())]);
        unheld_text(&name(), params, &defaults, why, &RSyntax, 80).plain_lines()
    };
    let again = "To see them, run its call of new_workflow() again.";
    let text = [
        "<r8 workflow demo::w>",
        "w(file, n = 2L)",
        "Steps not shown: this workflow was kept without its steps, and the `demo::w` of this session is another one.",
        again,
    ];
    assert_eq!(lines(Unheld::Another), text);
    let load = "Load the package that declares it, or run its call of new_workflow().";
    let reasons = [
        (
            Unheld::Unregistered,
            "`demo::w` is not declared in this session",
            load,
        ),
        (
            Unheld::AttributesLost,
            "this workflow was kept without its steps",
            again,
        ),
        (
            Unheld::OtherVersion,
            "another version of R8 saved this workflow, and this version cannot read it",
            again,
        ),
        (Unheld::Damaged, "the saved workflow is damaged", again),
    ];
    for (why, text, action) in reasons {
        let reason = format!("Steps not shown: {text}.");
        assert_eq!(lines(why)[2..], [reason, action.to_string()]);
    }
}

/// A copy whose type holds a type of a package reads in a session without that
/// package: the record leaves the package's declarations out.
#[test]
fn a_copy_reads_without_the_packages_of_its_types() {
    use crate::record::DeclarationRef;
    let types = r#"{"$ir": 1, "namespace": "demo", "types": [
        {"kind": "struct", "name": "Own", "version": 1, "fields": [
            {"name": "held", "type": {"kind": "named", "name": "pkg::Lacking"}}]}]}"#;
    let types = IrDocument::from_json(types, &crate::rules::NoLookup).unwrap();
    let (def, _) = declared(FILE, &cleaning()[..1]);
    let declarations = [
        DeclarationRef::Type(&types.types[0]),
        DeclarationRef::Workflow(&def),
    ];
    let record = crate::record::encode(declarations.map(|d| (&types.namespace, d)));
    let copy = HeldWorkflow::of(&Registry::new(), &name(), None, Some(&record)).unwrap();
    // The function of the step is in no declaration, so its result has no type.
    let line = "<r8 workflow demo::w> (file: character) -> unknown, 1 step";
    assert_eq!(copy.line(&RSyntax, 100), line);
}

/// The flowchart without its tooltips.
fn graph(chart: &str) -> Vec<&str> {
    let mut tooltip = false;
    let shown = |line: &&str| {
        let first = line.starts_with("  click ");
        let hidden = first || tooltip;
        tooltip = hidden && (first && line.matches('"').count() == 1 || !line.ends_with('"'));
        !hidden
    };
    chart.lines().filter(shown).collect()
}

#[test]
fn a_flowchart_states_each_node_and_each_arrow() {
    let chart = held(FILE, &cleaning()).mermaid(&RSyntax);
    let nodes = r#"flowchart TD
  p1("file"):::parameter
  s1["visits"]:::step
  p1 --> s1
  s2["adults"]:::step
  s1 --> s2
  s3["n"]:::step
  s2 --> s3
  s4{{"review<br/>optional demo::Review"}}:::question
  s2 --> s4
  s3 -.->|"n #gt; 0"| s4
  s5["total"]:::step
  s2 --> s5
  s1 --> s5
  s3 -.->|"n #gt; 9"| s5
  s3 -.->|"otherwise"| s5
  s6["out"]:::step
  style s6 stroke-width:4px
  s5 --> s6
  s4 --> s6"#;
    assert_eq!(graph(&chart).join("\n"), nodes);
    // A tooltip is the step's print, in Mermaid's entities.
    let tooltip = "  click s1 callback \"visits #lt;- read_visits(file, skip = 2L)
  path = file  character
  skip = 2L    integer
  -#gt; demo::Visits
  rule SKIP: skip #gt;= 0\"\n";
    assert!(chart.contains(tooltip), "{chart}");
}

/// An arrow names the field that a step reads, and a map its function and its
/// items.
#[test]
fn a_flowchart_names_a_field_and_a_map() {
    let params = r#"{"name": "files", "type": {"kind": "vec", "element": {"kind": "character"}}},
        {"name": "review", "type": {"kind": "named", "name": "demo::Review"}}"#;
    let function = r#"{"kind": "function", "name": "demo::read_visits"}"#;
    let map = call(
        "generic R8::map",
        &[("x", &source(&["files"])), ("f", function)],
    );
    let again = call(
        "struct demo::Review",
        &[("agreed", &source(&["review", "agreed"]))],
    );
    let chart = held(params, &[("end", map), ("again", again)]).mermaid(&RSyntax);
    let nodes = r#"flowchart TD
  p1("files"):::parameter
  p2("review"):::parameter
  s1@{ shape: procs, label: "end<br/>read_visits, each of files" }
  class s1 map
  p1 --> s1
  s2["again"]:::step
  style s2 stroke-width:4px
  p2 -->|"$agreed"| s2"#;
    assert_eq!(graph(&chart).join("\n"), nodes);
}

/// The tooltips shorten, and then go, where Mermaid would refuse the text.
#[test]
fn a_flowchart_fits_what_mermaid_draws() {
    let chart = |n: usize| {
        let names: Vec<String> = (0..n).map(|i| format!("s{i}")).collect();
        let of = || call("function demo::count", &[("x", &source(&["visits"]))]);
        let mut steps = cleaning();
        steps.extend(names.iter().map(|n| (n.as_str(), of())));
        held(FILE, &steps).mermaid(&RSyntax)
    };
    let tooltips = |chart: &str| chart.matches("  click ").count();
    let small = chart(9);
    assert!(!small.contains("%%"));
    let line = chart(400);
    let note = "  %% Each tooltip holds one line, since the whole ones pass 50,000 characters.";
    assert_eq!(line.lines().nth(1), Some(note));
    assert!(line.contains("\"s0 #lt;- count(visits) -#gt; integer\""));
    assert_eq!(tooltips(&line), 406);
    let without = chart(700);
    let note = "  %% The steps have no tooltips, since these pass 50,000 characters.";
    assert_eq!(without.lines().nth(1), Some(note));
    assert_eq!(tooltips(&without), 0);
}

/// The flowchart of an object without its steps is a node with the reason.
#[test]
fn a_flowchart_without_steps_states_the_reason() {
    let chart = unheld_mermaid(&name(), Unheld::Unregistered, &RSyntax);
    let text = "flowchart TD
  n1[\"Steps not shown: #96;demo::w#96; is not declared in this session.<br/>Load the package that declares it, or run its call of new_workflow().\"]
";
    assert_eq!(chart, text);
}

/// A step of `raw`, a file: two programs in a pipe, with a variable.
fn sorting(result: &str) -> String {
    format!(
        r#"{{"kind": "program", "stdin": ["raw"], "commands": [
            {{"program": "gzip", "args": [{{"kind": "text", "text": "-d"}}]}},
            {{"program": "samtools",
              "args": [{{"kind": "text", "text": "sort"}}, {{"kind": "source", "path": ["raw"]}}],
              "env": [{{"name": "THREADS", "value": {{"kind": "source", "path": ["n"]}}}}],
              "pass_env": ["HF_TOKEN"]}}],
            "result": {result}}}"#
    )
}

/// The constant null, for a parameter of an option.
const ASKED: &str = r#"{"kind": "constant", "constant": {"kind": "value",
    "type": {"kind": "option", "inner": {"kind": "named", "name": "demo::Review"}}, "value": null}}"#;

const RAW: &str = r#"{"name": "raw", "type": {"kind": "file"}},
    {"name": "n", "type": {"kind": "integer"}}"#;

/// A step of programs prints each call whole, what it reads with its type, and
/// the type of its result.
#[test]
fn a_print_states_the_calls_of_programs() {
    let bam = r#"{"kind": "written", "name": "a.bam", "type":
        {"kind": "file", "format": "bam", "secondary_files": [".bai"]}}"#;
    let steps = [("sorted", sorting(bam))];
    let lines = printed(RAW, &steps, false);
    let at = lines.iter().position(|l| l.contains("sorted <- ")).unwrap();
    assert_eq!(
        lines[at..at + 5],
        [
            "  sorted <- program(\"samtools\", list(\"sort\", raw), stdin = program(\"gzip\", c(\"-d\"), stdin = raw), result = output_file(\"a.bam\", secondary_files = c(\".bai\")), env = list(THREADS = n), pass_env = c(\"HF_TOKEN\"))",
            "    stdin = raw  file",
            "    raw          file",
            "    THREADS = n  integer",
            "    -> bam file with {\".bai\"}",
        ]
    );
    let (def, r) = declared(RAW, &steps);
    let docs = r.snapshot();
    let text = |s: &dyn Syntax| {
        super::steps(&name(), &def, &*docs, s)[0].source.text[0]
            .text
            .clone()
    };
    assert_eq!(
        text(&crate::problem::R8Syntax),
        "raw |> program(\"gzip\", \"-d\") |> program(\"samtools\", [\"sort\", raw], result = output_file(\"a.bam\", secondary_files = \".bai\"), env = {THREADS: n}, pass_env = \"HF_TOKEN\")"
    );
}

/// The call of an output states the format that its name does not, and several
/// results print by their names.
#[test]
fn a_print_states_each_output_as_its_call() {
    let of = |result: &str| {
        // The last step gives one value.
        let last = call(
            "function demo::report",
            &[("n", &source(&["n"])), ("review", ASKED)],
        );
        let (def, r) = declared(RAW, &[("out", sorting(result)), ("last", last)]);
        let docs = r.snapshot();
        let step = &super::steps(&name(), &def, &*docs, &crate::problem::R8Syntax)[0];
        let text = step.source.text[0].text.clone();
        let (_, call) = text.split_once("[\"sort\", raw], ").unwrap();
        let (call, _) = call.split_once(", env").unwrap();
        (call.to_string(), step.returns.clone())
    };
    let both = |call: &str, returns: &str| (call.to_string(), returns.to_string());
    let file =
        |name: &str| format!(r#""name": "{name}", "type": {{"kind": "file", "format": "bam"}}"#);
    assert_eq!(
        of(&format!(r#"{{"kind": "printed", {}}}"#, file("a.dat"))),
        both(
            "stdout = output_file(\"a.dat\", format = \"bam\")",
            "File(format = \"bam\")"
        )
    );
    let directory = r#""name": "index", "type": {"kind": "directory", "must_contain": ["i.json"]}"#;
    assert_eq!(
        of(&format!(r#"{{"kind": "written", {directory}}}"#)),
        both(
            "result = output_directory(\"index\", must_contain = \"i.json\")",
            "Directory(must_contain = [\"i.json\"])"
        )
    );
    let several = format!(
        r#"{{"kind": "several", "outputs": [{{"label": "a", {}}}, {{"label": "b", {directory}}}]}}"#,
        file("a.bam")
    );
    assert_eq!(
        of(&several),
        both(
            "result = {a: output_file(\"a.bam\"), b: output_directory(\"index\", must_contain = \"i.json\")}",
            "a: File(format = \"bam\"), b: Directory(must_contain = [\"i.json\"])"
        )
    );
}

/// A column that an open table's type does not declare has any type, and the
/// result of a function that no declaration gives has an unknown one.
#[test]
fn a_type_is_any_or_unknown() {
    let agreed = source(&["visits", "agreed"]);
    let made = call("struct demo::Review", &[("agreed", &agreed)]);
    let lines = printed(FILE, &[cleaning()[0].clone(), ("review", made)], true);
    assert_eq!(
        lines[lines.len() - 2..],
        [
            "    agreed = visits$agreed  any, checked when it runs",
            "    -> demo::Review",
        ]
    );
    let (def, _) = declared(FILE, &cleaning()[..2]);
    let bare = HeldWorkflow {
        name: name(),
        def,
        own: None,
        session: Registry::new().snapshot(),
    };
    let lines = bare.text(&HashMap::new(), true, &RSyntax, 80).plain_lines();
    let text = r#"<r8 workflow demo::w>
w(file)
  file  character
  -> implementor of R8::Table, from step adults
2 steps:
  visits <- read_visits(path = file, skip = 2L)
    path = file  character
    skip = 2L    integer
    -> unknown
  adults <- r8filter(visits, rule(age >= 18))
    x = visits              unknown, checked when it runs
    rule = rule(age >= 18)
    -> implementor of R8::Table"#;
    assert_eq!(lines.join("\n"), text);
}
