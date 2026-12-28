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
    let item = |form| GivenArgument {
        name: None,
        form,
        text: "a".into(),
    };
    let args = Form::List(args.into_iter().map(item).collect(), None);
    let output = call("output_file", Found::OutputFile, output);
    call(
        "program",
        Found::Program,
        vec![("", name), ("", args), ("result", output)],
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
        let at = "/steps/0/value/commands/0/args/0/value";
        assert_eq!((code, &*path), ("workflow_program", at));
        text.split_once(", not ").unwrap().1.to_string()
    };
    let logical = |l| value(l, true, &[ConstantKind::Logical]);
    assert_eq!(
        of(logical(Literal::Logical(true))),
        "a logical; write the text that the program takes, such as \"true\""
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
