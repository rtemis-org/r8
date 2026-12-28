use super::super::tests::{call, clean, given, line, list, name, one, refusals, with};
use super::super::{Found, Line, OtherForm, ReadAction, ReadArgument, ReadValue, read_body};
use super::*;
use crate::ir::build::body::Body;
use crate::problem::RSyntax;
use crate::rules::NoLookup;

type F = Form<i32>;

fn output(args: Vec<(&str, F, &str)>) -> F {
    with("output_file", Found::OutputFile, args)
}

fn bam() -> F {
    output(vec![("", Form::Constant(9), "\"a.bam\"")])
}

fn program(args: Vec<(&str, F, &str)>) -> F {
    with("program", Found::Program, args)
}

/// `program(1, [2, file], result = output_file(9))` with `more`.
fn sort(more: Vec<(&'static str, F, &'static str)>) -> F {
    let args = list(vec![
        ("", Form::Constant(2), "2"),
        ("", name("file"), "file"),
    ]);
    let mut all = vec![("", Form::Constant(1), "1"), ("", args, "[2, file]")];
    all.extend(more);
    program(all)
}

fn result() -> (&'static str, F, &'static str) {
    ("result", bam(), "output_file(9)")
}

fn step(form: F) -> Vec<Line<i32>> {
    vec![line("x", form)]
}

fn fault(form: F, path: &str) -> String {
    let path = format!("/steps/0/value{path}");
    one(&step(form), "workflow_program", &path)
}

/// A program's name and its arguments.
type Read = (i32, Vec<String>);

/// The step's `stdin`, its programs with the numbers of their constants, and
/// the constant of its result.
fn read(form: F) -> (Option<String>, Vec<Read>, i32) {
    let body = Body::new(step(form));
    let params = ["file".into()];
    let steps = read_body(&body, &params, &NoLookup, &|_| None).unwrap();
    let ReadValue::Always(ReadAction::Program(p)) = &steps[0].value else {
        panic!("a program");
    };
    let text = |a: &ReadArgument<'_, i32>| match a {
        ReadArgument::Constant(c) => c.to_string(),
        ReadArgument::Source(p) => p.first().to_string(),
        a => panic!("{a:?}"),
    };
    let commands = p.commands.iter();
    let ReadResult::Written(output) = &p.result else {
        panic!("a file");
    };
    (
        p.stdin.as_ref().map(|p| p.first().to_string()),
        commands
            .map(|c| (*c.name, c.args.iter().map(text).collect()))
            .collect(),
        *output.name,
    )
}

#[test]
fn a_call_of_a_program_is_a_step() {
    let args = || vec!["2".to_string(), "file".into()];
    assert_eq!(read(sort(vec![result()])), (None, vec![(1, args())], 9));
    // The program before a pipe is the `stdin` of the one after it, and the
    // first of them reads a file.
    let first = sort(vec![("stdin", name("file"), "file")]);
    let second = program(vec![
        ("", Form::Constant(3), "3"),
        result(),
        ("stdin", first, "program()"),
    ]);
    let want = (Some("file".to_string()), vec![(1, args()), (3, vec![])], 9);
    assert_eq!(read(second), want);
    // One argument stands without a list, and by its name.
    let alone = program(vec![
        ("", Form::Constant(1), "1"),
        ("args", name("file"), "file"),
        result(),
    ]);
    assert_eq!(read(alone).1, [(1, vec!["file".to_string()])]);
}

#[test]
fn an_argument_is_one_value() {
    let with_item = |name: &str, form: F| {
        let args = list(vec![(name, form, "a")]);
        let form = program(vec![
            ("", Form::Constant(1), "1"),
            ("", args, "[a]"),
            result(),
        ]);
        fault(form, "/args/1/value/args/0/value")
    };
    let must = "each argument of a program in step `x` must be one text, one number, one file, or one directory, not ";
    let joined = format!(
        "{must}an expression that joins several values; give an option and its value as two arguments; where the program takes only the two joined, start it in a script that joins them"
    );
    assert_eq!(
        with_item("", call("paste0", Found::Plain(vec![]), vec![])),
        joined
    );
    let plus = Form::Other(OtherForm::Operator("+".into()));
    assert_eq!(with_item("", plus), joined);
    assert_eq!(
        with_item("threads", Form::Constant(8)),
        format!(
            "{must}an item with the name `threads`; write the option as an item of its own, such as \"--threads\""
        )
    );
    assert_eq!(
        with_item("", bam()),
        format!(
            "{must}a call of `output_file()`; write the name of the file as a text here, such as \"sorted.bam\", and give `output_file()` as `result`"
        )
    );
    let index = with("output_directory", Found::OutputDirectory, vec![]);
    assert!(with_item("", index).contains("the directory as a text here, such as \"index\""));
    assert_eq!(
        with_item("", list(vec![])),
        format!("{must}several together; write each one as an item of the list")
    );
    // A typed function is a step of its own.
    let args = list(vec![("", clean(vec![]), "clean()")]);
    let form = program(vec![("", Form::Constant(1), "1"), ("", args, ""), result()]);
    let path = "/steps/0/value/args/1/value/args/0/value";
    assert!(one(&step(form), "workflow_form", path).contains("a step of its own"));
}

#[test]
fn a_step_has_the_result_of_its_last_program() {
    let of =
        |param: &'static str, form| fault(sort(vec![(param, form, "\"a.bam\"")]), "/args/2/value");
    let must = "must be a call of `output_file()`, not \"a.bam\"; write";
    for param in ["result", "stdout"] {
        assert_eq!(
            of(param, Form::Constant(9)),
            format!("`{param}` in step `x` {must} `{param} = output_file(\"a.bam\")`")
        );
    }
    assert_eq!(
        of("result", name("file")),
        "`result` in step `x` must be a call of `output_file()`; write `result = output_file(\"sorted.bam\")`"
    );
    assert_eq!(
        fault(sort(vec![]), "/commands/0"),
        "step `x` must name the file that its program gives; write `result = output_file(\"sorted.bam\")` for a file that the program writes itself, or `stdout = output_file(\"aligned.sam\")` for what the program prints"
    );
    let printed = || ("stdout", bam(), "output_file(9)");
    assert_eq!(
        fault(sort(vec![result(), printed()]), "/commands/0"),
        "step `x` must have `result` or `stdout`, not both; keep `result` for a file that the program writes itself, or `stdout` for what the program prints"
    );
    for (param, given) in [("result", result()), ("stdout", printed())] {
        let second = sort(vec![("stdin", sort(vec![given]), "program()"), result()]);
        assert_eq!(
            fault(second, "/commands/0"),
            format!(
                "in step `x`, only the last program must have a `{param}`; remove it from the program before, whose output the next program reads"
            )
        );
    }
    // Another refusal of the call stands alone.
    let other = sort(vec![("output", Form::Constant(9), "9")]);
    one(
        &step(other),
        "workflow_argument",
        "/steps/0/value/commands/0/args/2",
    );
}

/// The results of `sort()` with the list `items` as its `result`.
fn several(items: Vec<(&str, F, &str)>) -> F {
    sort(vec![("result", list(items), "[]")])
}

#[test]
fn several_results_have_names() {
    let body = Body::new(step(several(vec![("r1", bam(), ""), ("r2", bam(), "")])));
    let params = ["file".into()];
    let steps = read_body(&body, &params, &NoLookup, &|_| None).unwrap();
    let ReadValue::Always(ReadAction::Program(p)) = &steps[0].value else {
        panic!("a program");
    };
    let ReadResult::Several(outputs) = &p.result else {
        panic!("several results");
    };
    let labels: Vec<_> = outputs.iter().map(|(l, _)| l.as_str()).collect();
    assert_eq!(labels, ["r1", "r2"]);

    let label = "/result/outputs/0/label";
    assert_eq!(
        fault(several(vec![("", bam(), "output_file(9)")]), label),
        "each of several results of step `x` must have a name, by which a later step reads it, not `output_file(9)` without one; write `index = output_file(9)`, with the name that you choose"
    );
    assert_eq!(
        fault(several(vec![("r 1", bam(), "")]), label),
        "in step `x`, the name of a result `r 1` must be a letter followed by letters, digits, or underscores"
    );
    let constant = several(vec![("r1", Form::Constant(9), "\"a.bam\"")]);
    assert_eq!(
        fault(constant, "/args/2/value/args/0/value"),
        "`r1` in step `x` must be a call of `output_file()`, not \"a.bam\"; write `r1 = output_file(\"a.bam\")`"
    );
}

#[test]
fn what_r8_reads_before_the_run_is_a_constant() {
    let of = |form: F, path: &str| one(&step(form), "workflow_argument", path);
    let tool = program(vec![("", name("file"), "file"), result()]);
    assert_eq!(
        of(tool, "/steps/0/value/commands/0/name"),
        "`name` of `program()` in step `x` must be a constant text, not a value of the workflow"
    );
    let named = output(vec![("", name("file"), "file")]);
    of(
        sort(vec![("result", named, "")]),
        "/steps/0/value/result/name",
    );
    let input = sort(vec![("stdin", Form::Constant(1), "1"), result()]);
    assert_eq!(
        of(input, "/steps/0/value/stdin"),
        "`stdin` of `program()` in step `x` must be a file that a parameter or an earlier step gives, or a program, not a constant"
    );
    let unknown = sort(vec![("output", Form::Constant(1), "1"), result()]);
    of(unknown, "/steps/0/value/commands/0/args/2");
    let twice = sort(vec![
        result(),
        ("stdin", name("file"), ""),
        ("stdin", name("file"), ""),
    ]);
    of(twice, "/steps/0/value/commands/0/args/4");
}

#[test]
fn the_system_shell_is_refused_with_a_program() {
    let system = || call("system", Found::System, vec![]);
    // Also where its line has no name, and its argument is an expression.
    let mut unnamed = line("", system());
    if let Form::Call { args, .. } = &mut unnamed.form {
        args.push(given(Form::Other(OtherForm::Operator("+".into()))));
    }
    let callee = "/steps/0/value/callee";
    let text = one(&[unnamed], "workflow_callee", callee);
    assert_eq!(
        text,
        "step 1 must call a typed function or a program, not `system()`, which gives a line to the system shell; name the program, give each of its arguments as an item of the list, and name the file that it writes: `program(\"samtools\", list(\"sort\", reads), result = output_file(\"sorted.bam\"))`"
    );
    let table = call(
        "read_table",
        Found::HostFunction,
        vec![("", name("file"), "")],
    );
    let text = one(&step(table), "workflow_callee", callee);
    assert_eq!(
        text,
        "step `x` must call `program()`, not `read_table()`, which is a function of r8, and a step can start programs alone; call it outside the workflow, on a file that the workflow gives"
    );
    let text = one(&step(bam()), "workflow_callee", callee);
    assert!(
        text.contains("which names a file that a program writes"),
        "{text}"
    );
    let mapped = with(
        "map",
        Found::Generic {
            trait_name: super::super::tests::q("R8::map"),
            method: "map".into(),
        },
        vec![
            ("", name("file"), "file"),
            ("f", Form::Name("program".into(), Found::Program), ""),
        ],
    );
    let found = refusals(&step(mapped), &RSyntax);
    assert!(
        found[0].2.contains("which starts a program once"),
        "{found:?}"
    );
}

#[test]
fn a_program_gets_variables() {
    let of = |param: &'static str, form| sort(vec![(param, form, ""), result()]);
    // In the order of the bytes of their names.
    let env = list(vec![
        ("B", Form::Constant(2), "2"),
        ("A", name("file"), "file"),
    ]);
    let pass = list(vec![("", Form::Constant(5), "5")]);
    let form = sort(vec![("env", env, ""), ("pass_env", pass, ""), result()]);
    let body = Body::new(step(form));
    let params = ["file".into()];
    let steps = read_body(&body, &params, &NoLookup, &|_| None).unwrap();
    let ReadValue::Always(ReadAction::Program(p)) = &steps[0].value else {
        panic!("a program");
    };
    let c = &p.commands[0];
    assert!(matches!(c.env[0], ("A", ReadArgument::Source(_))));
    assert!(matches!(c.env[1], ("B", ReadArgument::Constant(2))));
    assert!(matches!(c.pass_env[..], [ReadArgument::Constant(5)]));

    let value = "/args/2/value/args/0/value";
    assert_eq!(
        fault(of("env", list(vec![("", Form::Constant(4), "4")])), value),
        "each value of `env` in step `x` must have the name of a variable, not `4` without one; write `OMP_NUM_THREADS = 4`, with the name that the program reads"
    );
    let plus = Form::Other(OtherForm::Operator("+".into()));
    assert_eq!(
        fault(of("env", list(vec![("A", plus, "a + b")])), value),
        "the variable `A` of a program in step `x` must be one text or one number, not an expression that joins several values; write the text itself, or give a parameter that holds it"
    );
    let text = one(
        &step(of("env", Form::Constant(4))),
        "workflow_argument",
        "/steps/0/value/commands/0/env",
    );
    assert_eq!(
        text,
        "`env` of `program()` in step `x` must be a list of values, each with the name of a variable, not one value"
    );
    let source = step(of("pass_env", list(vec![("", name("file"), "file")])));
    let path = "/steps/0/value/commands/0/pass_env/args/0/value";
    one(&source, "workflow_constant", path);
}
