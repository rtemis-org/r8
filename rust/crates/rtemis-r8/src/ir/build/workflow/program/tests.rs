use super::super::super::body::{Form, Found, GivenArgument};
use super::super::tests::{F, Spec, built_of, number, sentences, value};
use super::super::*;
use super::*;
use crate::ir::FieldType;
use crate::ir::build::ConstantKind;
use crate::ir::workflow::{Action, StepValue};

fn text(t: &str) -> F {
    let kinds = [ConstantKind::Character];
    Form::Constant(value(Literal::Character(t.into()), true, &kinds))
}

fn call(function: &str, found: Found, args: Vec<(&str, F)>) -> F {
    let given = |(name, form): (&str, F)| GivenArgument {
        name: (!name.is_empty()).then(|| name.into()),
        form,
        text: "a".into(),
    };
    Form::Call {
        function: function.into(),
        found,
        args: args.into_iter().map(given).collect(),
    }
}

/// `program(name, [args], result = output_file(output))`.
fn program(name: F, args: Vec<F>, output: Vec<(&str, F)>) -> F {
    let output = call("output_file", Found::OutputFile, output);
    program_with(name, args, ("result", output))
}

/// `program(name, [args], output)`.
fn program_with(name: F, args: Vec<F>, output: (&str, F)) -> F {
    let item = |form| GivenArgument {
        name: None,
        form,
        text: "a".into(),
    };
    let args = Form::List(args.into_iter().map(item).collect(), None);
    call(
        "program",
        Found::Program,
        vec![("", name), ("", args), output],
    )
}

fn step(form: F) -> Result<ProgramStep, Vec<(&'static str, String, String)>> {
    let b = built_of("sorted", form).map_err(sentences)?;
    let StepValue::Always(Action::Program(p)) = b.decl.steps[0].value.clone() else {
        panic!("a program");
    };
    Ok(p)
}

fn sort(args: Vec<F>, output: Vec<(&str, F)>) -> F {
    program(text("samtools"), args, output)
}

fn refused(form: F) -> (&'static str, String, String) {
    let mut all = step(form).unwrap_err();
    assert_eq!(all.len(), 1, "{all:?}");
    all.remove(0)
}

fn integer(x: i32) -> Spec {
    value(Literal::Integer(x), true, &[ConstantKind::Integer])
}

#[test]
fn a_step_holds_the_text_of_each_argument() {
    let args = vec![
        text("sort"),
        Form::Constant(integer(8)),
        Form::Constant(number(8.0)),
        Form::Constant(number(0.00001)),
        Form::Name("x".into(), Found::Nothing),
    ];
    let p = step(sort(args, vec![("", text("sorted.bam"))])).unwrap();
    assert_eq!(&*p.commands[0].program, "samtools");
    let args: Vec<_> = (p.commands[0].args.iter())
        .map(|a| match a {
            ProgramArgument::Text(t) => t.to_string(),
            ProgramArgument::Source(p) => format!("<{}>", p.first()),
        })
        .collect();
    assert_eq!(args, ["sort", "8", "8", "0.00001", "<x>"]);
    let ProgramResult::Written(o) = &p.result else {
        panic!("a file");
    };
    assert_eq!(
        (&*o.name, &o.ty),
        ("sorted.bam", &file(Some("bam"), vec![]).unwrap())
    );
}

/// The type of the result `output_file(args)`.
fn output(args: Vec<(&str, F)>) -> FieldType {
    match step(sort(vec![], args)).unwrap().result {
        ProgramResult::Written(o) => o.ty,
        r => panic!("{r:?}"),
    }
}

#[test]
fn a_result_has_the_format_of_its_name_or_the_one_stated() {
    let of = |format, endings: &[&str]| {
        file(format, endings.iter().map(|e| e.to_string()).collect()).unwrap()
    };
    assert_eq!(
        output(vec![("", text("r1.fq.gz"))]),
        of(Some("fastq.gz"), &[])
    );
    assert_eq!(output(vec![("", text("log"))]), of(None, &[]));
    let stated = vec![
        ("", text("out.dat")),
        ("format", text("bam")),
        ("secondary_files", text(".bai")),
    ];
    assert_eq!(output(stated), of(Some("bam"), &[".bai"]));
    let (code, path, _) = refused(sort(
        vec![],
        vec![("", text("a.bam")), ("format", text("fa"))],
    ));
    assert_eq!(
        (code, &*path),
        ("declaration_argument", "/steps/0/value/result/type")
    );
}

#[test]
fn a_constant_that_is_no_argument_is_refused() {
    let of = |c: Spec| {
        let (code, path, text) = refused(sort(vec![Form::Constant(c)], vec![("", text("a.bam"))]));
        let at = "/steps/0/value/commands/0/args/0/text";
        assert_eq!((code, &*path), ("workflow_program", at));
        text.split_once(", not ").unwrap().1.to_string()
    };
    let logical = |l| value(l, true, &[ConstantKind::Logical]);
    assert_eq!(
        of(logical(Literal::Logical(true))),
        "a logical; write the string that the program takes, such as \"true\""
    );
    let missing = "a missing value; give a value, or leave the argument out";
    assert_eq!(of(logical(Literal::Null)), missing);
    assert_eq!(of(ConstantSpec::Null), missing);
    assert!(of(number(f64::INFINITY)).starts_with("a number that is not finite"));
    let two = Literal::List([Literal::double(1.0), Literal::double(2.0)].into());
    assert!(of(value(two, false, &[])).starts_with("several together"));
    assert!(of(value(Literal::Date(1), true, &[])).starts_with("a value of another kind"));
}

#[test]
fn the_name_of_a_program_is_a_text() {
    let eight = || Form::Constant(number(8.0));
    let (code, path, _) = refused(program(eight(), vec![], vec![("", text("a.bam"))]));
    assert_eq!(code, "workflow_constant");
    assert!(path.starts_with("/steps/0/value/commands/0/name"), "{path}");
    let (_, path, _) = refused(sort(vec![], vec![("", eight())]));
    assert!(path.starts_with("/steps/0/value/result/name"), "{path}");
}

#[test]
fn a_step_gives_a_directory_a_printed_file_or_several_results() {
    let of = |param: &str, form: F| {
        step(program_with(text("salmon"), vec![], (param, form))).map(|p| p.result)
    };
    let out = |name: &str, more: Vec<(&str, F)>| {
        let args = std::iter::once(("", text(name))).chain(more).collect();
        call("output_file", Found::OutputFile, args)
    };
    let index = |entry: &str| {
        let args = vec![("", text("index")), ("must_contain", text(entry))];
        call("output_directory", Found::OutputDirectory, args)
    };
    let output = |name: &str, ty: FieldType| Output {
        name: name.into(),
        ty,
    };
    let fastq = |name: &str| output(name, file(Some("fastq.gz"), vec![]).unwrap());
    let held = output("index", directory(vec!["info.json".into()]).unwrap());
    let written = ProgramResult::Written(held.clone());
    assert_eq!(of("result", index("info.json")), Ok(written));
    let printed = ProgramResult::Printed(fastq("a.fq.gz"));
    assert_eq!(of("stdout", out("a.fq.gz", vec![])), Ok(printed));

    let named = |name: &str, form| GivenArgument {
        name: Some(name.into()),
        form,
        text: "a".into(),
    };
    let both = |second: F| {
        let items = vec![named("r1", out("1.fq.gz", vec![])), named("index", second)];
        of("result", Form::List(items, None))
    };
    let label = |l: &str| crate::name::Name::new(l).unwrap();
    let several = vec![(label("r1"), fastq("1.fq.gz")), (label("index"), held)];
    assert_eq!(
        both(index("info.json")),
        Ok(ProgramResult::Several(several))
    );

    let refused = |r: Result<ProgramResult, Vec<(&'static str, String, String)>>| {
        let mut all = r.unwrap_err();
        assert_eq!(all.len(), 1, "{all:?}");
        all.remove(0).1
    };
    let path = "/steps/0/value/result/outputs/1/type";
    assert_eq!(refused(both(index("/info.json"))), path);
}

#[test]
fn a_variable_has_one_text() {
    let named = |name: &str, form| GivenArgument {
        name: Some(name.into()),
        form,
        text: "a".into(),
    };
    let of = |env: Vec<GivenArgument<Spec>>, pass: Vec<&str>| {
        let item = |t: &str| GivenArgument {
            name: None,
            form: text(t),
            text: "a".into(),
        };
        let pass = Form::List(pass.into_iter().map(item).collect(), None);
        let result = call("output_file", Found::OutputFile, vec![("", text("a.bam"))]);
        let args = vec![
            ("", text("p")),
            ("result", result),
            ("env", Form::List(env, None)),
            ("pass_env", pass),
        ];
        step(call("program", Found::Program, args)).map(|p| p.commands[0].clone())
    };
    let four = || Form::Constant(integer(4));
    let c = of(
        vec![named("N", four()), named("A", text("x"))],
        vec!["Z", "HF_TOKEN"],
    )
    .unwrap();
    let value = |t: &str| ProgramArgument::Text(t.into());
    assert_eq!(c.env, [("A".into(), value("x")), ("N".into(), value("4"))]);
    assert_eq!(c.pass_env, ["HF_TOKEN".into(), "Z".into()]);

    let missing = of(vec![named("A", Form::Constant(ConstantSpec::Null))], vec![]).unwrap_err();
    assert_eq!(
        (missing.len(), missing[0].1.as_str(), missing[0].2.as_str()),
        (
            1,
            "/steps/0/value/commands/0/env/0/value/text",
            "the variable `A` of a program in step `sorted` must be one string or one number, not a missing value; give a value, or leave the variable out"
        )
    );
}

#[test]
fn a_line_for_the_system_shell_is_answered_with_its_call() {
    let system = |form| refused(call("system", Found::System, vec![("", form)])).2;
    let of = system(text("sort ids.txt > s.txt"));
    let call = "`program(\"sort\", list(ids), stdout = output_file(\"s.txt\"))`";
    assert!(of.contains(call), "{of}");
    // Another constant has the general answer.
    let of = system(Form::Constant(number(1.0)));
    assert!(of.contains("name the program"), "{of}");
}
