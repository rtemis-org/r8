use rtemis_r8::file_value::FileContents;
use rtemis_r8::ir::{IrDocument, WorkflowDef};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::registry::Registry;
use rtemis_r8::rules::NoLookup;
use rtemis_r8::validate::Options;
use rtemis_r8::value::{OwnedList, OwnedValue};

use super::*;

fn document(members: &str) -> IrDocument {
    let text = format!(r#"{{"$ir": 1, "namespace": "pa", {members}}}"#);
    IrDocument::from_json(&text, &NoLookup).expect("a document")
}

/// A workflow without parameters of the steps `steps`.
fn workflow(steps: &str) -> WorkflowDef {
    let doc = document(&format!(
        r#""workflows": [{{"name": "w", "params": [], "steps": [{steps}]}}]"#
    ));
    doc.workflows.into_iter().next().expect("a workflow")
}

fn name(s: &str) -> Name {
    Name::new(s).expect("a name")
}

fn a_file(basename: &str) -> Cell {
    let contents = FileContents {
        basename: basename.into(),
        digest: Digest::of(basename.as_bytes()),
        size: 1,
    };
    let path = Some(format!("/data/{basename}").into());
    let file = OwnedFile::new(contents, path, None, Vec::new());
    Cell::File(Arc::new(file.expect("a file")))
}

fn one(cell: Cell, ty: FieldType) -> Held {
    Held {
        given: Given::One(cell),
        ty: Some(ty),
        sensitive: false,
        origin: None,
    }
}

fn number(x: f64) -> Held {
    let ty = rtemis_r8::ir::build::double(Default::default()).expect("a type");
    one(Cell::double(x), ty)
}

fn logical(x: bool) -> Held {
    one(Cell::Logical(x), FieldType::Logical)
}

fn a_list(names: &[&str]) -> Held {
    let items = names.iter().map(|n| a_file(n)).collect();
    let list = OwnedList::new(items).expect("a list");
    Held {
        given: Given::One(Cell::List(Arc::new(list))),
        ty: None,
        sensitive: false,
        origin: None,
    }
}

/// The step `s` of the program `tool` with these arguments, given as JSON.
fn tool(args: &str) -> WorkflowDef {
    workflow(&format!(
        r#"{{"name": "s", "value": {{"kind": "program",
            "commands": [{{"program": "tool", "args": [{args}]}}],
            "result": {{"kind": "written", "name": "out.txt", "type": {{"kind": "file"}}}}}}}}"#
    ))
}

fn source(path: &str) -> String {
    let names: Vec<String> = path.split('$').map(|n| format!("{n:?}")).collect();
    format!(r#"{{"kind": "source", "path": [{}]}}"#, names.join(", "))
}

fn program(def: &WorkflowDef) -> &ProgramStep {
    match &def.steps[0].value {
        StepValue::Always(Action::Program(p)) => p,
        other => panic!("{other:?}"),
    }
}

/// What the program gets: each text, and `<i>` for the input `i`; and the names of the
/// inputs.
fn given(values: &Values, args: &str) -> Option<(Vec<String>, Vec<String>)> {
    let def = tool(args);
    let call = values.call(program(&def)).expect("no absent value")?;
    let texts = call.commands[0].arguments.iter().map(|a| match a {
        ArgumentValue::Text(x, _) => x.clone(),
        ArgumentValue::Input(i) => format!("<{i}>"),
    });
    let names = call.inputs.iter().map(|x| match x {
        InputValue::File(x) => x.contents().basename.to_string(),
        InputValue::Directory(x) => x.basename().to_string(),
    });
    Some((texts.collect(), names.collect()))
}

#[test]
fn an_argument_is_the_text_of_its_value_or_an_input() {
    let mut values = Values::default();
    values.add(name("threads"), number(8.0));
    values.add(name("rate"), number(0.5));
    values.add(name("reads"), a_list(&["a.fq", "b.fq"]));
    values.add(name("none"), a_list(&[]));
    values.add(name("ref"), one(a_file("r.fa"), FieldType::Logical));
    let sources = ["threads", "reads", "none", "ref", "rate"].map(source);
    let args = format!(
        r#"{{"kind": "text", "text": "-t"}}, {}"#,
        sources.join(", ")
    );
    let (texts, inputs) = given(&values, &args).expect("each value is known");
    assert_eq!(texts, ["-t", "8", "<0>", "<1>", "<2>", "0.5"]);
    assert_eq!(inputs, ["a.fq", "b.fq", "r.fa"]);
}

#[test]
fn a_step_reads_one_of_several_results_and_waits_for_one_that_has_not_run() {
    let mut values = Values::default();
    let results = vec![
        (name("bam"), a_file("s.bam")),
        (name("log"), a_file("s.log")),
    ];
    let several = Held {
        given: Given::Several(results),
        ty: None,
        sensitive: false,
        origin: None,
    };
    values.add(name("aligned"), several);
    values.add(name("sorted"), Held::later(&program(&tool("")).result));
    let (_, inputs) = given(&values, &source("aligned$log")).expect("it is known");
    assert_eq!(inputs, ["s.log"]);
    assert!(given(&values, &source("sorted")).is_none());
    // The results by name are no value.
    for path in ["aligned", "aligned$vcf"] {
        let def = tool(&source(path));
        let absent = values.call(program(&def)).expect_err(path);
        assert_eq!(absent.names().join("$"), path);
    }
}

#[test]
fn a_field_that_is_sensitive_marks_the_text_and_the_call() {
    let doc = document(
        r#""types": [{"kind": "struct", "name": "Login", "description": "", "version": 1,
            "fields": [{"name": "user", "type": {"kind": "character"}},
                {"name": "token", "type": {"kind": "character"}, "sensitive": true}]}]"#,
    );
    let registry = Registry::new();
    let ty = doc.types.into_iter().next().expect("a type");
    registry
        .declare_type(&name("pa"), ty)
        .expect("a declaration");
    let docs = registry.snapshot();
    let ty = QualifiedName::parse("pa::Login").expect("a name");
    let ty = docs.value_type(&ty).expect("the type");
    let cells = ["ada", "s3cret"].map(|x| Cell::Text(x.into())).to_vec();
    let made = OwnedValue::construct(&ty, 0, cells, &docs, Options::default());
    let mut values = Values::default();
    let login = Cell::Value(made.expect("a value").0);
    values.add(name("login"), one(login, FieldType::Logical));
    for (path, text, expected) in [
        ("login$user", "ada", false),
        ("login$token", "s3cret", true),
    ] {
        let def = tool(&source(path));
        let call = values.call(program(&def)).expect("a value").expect("known");
        assert_eq!(call.sensitive, expected, "{path}");
        let argument = &call.commands[0].arguments[0];
        assert!(matches!(argument, ArgumentValue::Text(x, s) if x == text && *s == expected));
    }
}

/// The side that the `if` of `condition` takes, with the otherwise `last`.
fn side(values: &Values, condition: &str, last: &str) -> String {
    let def = workflow(&format!(
        r#"{{"name": "s", "value": {{"kind": "if", "condition": {condition},
            "then": {{"kind": "earlier", "path": ["a"]}}{last}}}}}"#
    ));
    match values.side(&def.steps[0].value, &NoLookup) {
        Ok(Side::Earlier(p)) => p.first().to_string(),
        Ok(Side::Absent(_)) => "absent".into(),
        Ok(Side::Undecided(sides)) => format!("{} sides", sides.len()),
        Ok(Side::Action(_)) => "action".into(),
        Err(ConditionFault::Missing) => "missing".into(),
        Err(ConditionFault::NotLogical(kind)) => kind,
        Err(ConditionFault::Computed(e)) => panic!("{e:?}"),
    }
}

#[test]
fn a_condition_takes_a_side_once_each_value_that_it_reads_is_known() {
    let mut values = Values::default();
    values.add(name("a"), number(3.0));
    values.add(name("b"), number(5.0));
    values.add(name("yes"), logical(true));
    values.add(name("later"), Held::later(&program(&tool("")).result));
    let ty = Held::later(&program(&tool("")).result).ty;
    values.add(name("left_out"), Held::absent(ty.clone()));
    values.add(name("ref"), one(a_file("r.fa"), ty.expect("a type")));
    values.add(name("neither"), Held::absent(Some(FieldType::Logical)));
    let last = r#", "otherwise": {"kind": "earlier", "path": ["b"]}"#;
    let over = |n: u32| format!(r#"{{">": [{{"val": ["a"]}}, {n}]}}"#);
    assert_eq!(side(&values, &over(2), last), "a");
    assert_eq!(side(&values, &over(4), last), "b");
    assert_eq!(side(&values, &over(4), ""), "absent");
    assert_eq!(side(&values, r#"{"val": ["yes"]}"#, last), "a");
    assert_eq!(side(&values, r#"{"val": ["neither"]}"#, last), "missing");
    assert_eq!(side(&values, r#"{"val": ["a"]}"#, last), "a number");
    let is_a_file = r#"{"val": ["ref"]}"#;
    assert_eq!(side(&values, is_a_file, last), "a file");
    let is_left_out = r#"{"is_null": [{"val": ["left_out"]}]}"#;
    assert_eq!(side(&values, is_left_out, last), "a");
    let later = r#"{"is_null": [{"val": ["later"]}]}"#;
    assert_eq!(side(&values, later, last), "2 sides");
}

#[test]
fn a_step_as_a_line_names_each_file_by_its_path() {
    let def = workflow(
        r#"{"name": "s", "value": {"kind": "program", "commands": [
            {"program": "bwa", "args": [{"kind": "source", "path": ["threads"]},
                {"kind": "source", "path": ["reads"]}]},
            {"program": "samtools", "args": [{"kind": "text", "text": "sort"}]}],
            "stdin": ["ref"],
            "result": {"kind": "printed", "name": "s1.bam", "type": {"kind": "file"}}}}"#,
    );
    let values = [
        ("threads", Cell::Integer(4)),
        ("reads", a_file("s 1.fq")),
        ("ref", a_file("r.fa")),
    ];
    let given = values.map(|(n, x)| (name(n), x));
    assert_eq!(
        format_step(program(&def), given).expect("a line"),
        "bwa 4 '/data/s 1.fq' < /data/r.fa | samtools sort > s1.bam"
    );
    let absent = format_step(program(&def), []).expect_err("no value");
    assert_eq!(absent.first().to_string(), "ref");
}
