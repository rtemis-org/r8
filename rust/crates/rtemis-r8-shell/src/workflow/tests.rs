use super::*;
use crate::Transcript;
use rtemis_r8::ir::FileCall;

/// The form in one line: a name as itself with what it names, a constant by its text, and a
/// call with its arguments.
fn shown(f: &Form<Constant<'_>>) -> String {
    let all = |args: &[GivenArgument<Constant<'_>>]| {
        let one = |a: &GivenArgument<Constant<'_>>| match &a.name {
            Some(n) => format!("{n} = {}", shown(&a.form)),
            None => shown(&a.form),
        };
        args.iter().map(one).collect::<Vec<_>>().join(", ")
    };
    match f {
        Form::Name(n, Found::Nothing) => n.clone(),
        Form::Name(n, found) => format!("{n}<{found:?}>"),
        Form::Member(of, field) => format!("{}.{field}", shown(of)),
        Form::Call {
            function,
            found,
            args,
        } => {
            let found = match found {
                Found::Function(q) => q.to_string(),
                found => format!("{found:?}"),
            };
            format!("{function}<{found}>({})", all(args))
        }
        Form::If {
            condition,
            then,
            otherwise,
        } => {
            let condition = match condition {
                Ok(l) => rtemis_r8::rules::text::text(l),
                Err(_) => "refused".to_string(),
            };
            let otherwise = otherwise.as_ref().map_or(String::new(), |o| shown(o));
            format!(
                "if {condition} {{ {} }} else {{ {otherwise} }}",
                shown(then)
            )
        }
        Form::List(items, whole) => {
            let mark = if whole.is_some() { "" } else { "~" };
            format!("{mark}[{}]", all(items))
        }
        Form::Constant(ConstantSpec::Value { value, .. }) => match value.literal() {
            Some(Literal::Character(t)) => format!("{t:?}"),
            Some(Literal::Integer(i)) => format!("{i}L"),
            Some(Literal::Double(x)) => format!("{x:?}"),
            other => format!("{other:?}"),
        },
        Form::Constant(ConstantSpec::Null) => "nothing".to_string(),
        Form::Constant(ConstantSpec::Rule(r)) => match r {
            Ok(r) => format!("rule {}", rtemis_r8::rules::text::text(&r.invariant)),
            Err(_) => "rule refused".to_string(),
        },
        Form::Other(other) => format!("{other:?}"),
        other => panic!("{other:?}"),
    }
}

/// The lines of the workflow of the parameters `ref` and `n` with the steps `steps`, in a
/// session that holds `cutoff` and `n`.
fn lines(steps: &str) -> Vec<String> {
    let mut session = Session::new();
    let ran = session.run("cutoff = 10\nn = 2\n", &mut Transcript::default());
    ran.unwrap_or_else(|f| panic!("{}", f.error.headline));
    let text = format!("workflow w(ref: File, n: integer) -> File {{\n{steps}\n}}\n");
    let script = rtemis_r8_lang::parse(&text).unwrap_or_else(|e| panic!("{text}: {e}"));
    let StatementKind::Workflow(w) = script.statements()[0].kind() else {
        panic!("a workflow");
    };
    let held = Held::default();
    let Ok(body) = body(w, &text, &session, &held) else {
        panic!("{text}");
    };
    let line = |l: &Line<Constant<'_>>| {
        let name = l.name.as_deref().unwrap_or("?");
        format!("{name}: {}", shown(&l.form))
    };
    body.lines().iter().map(line).collect()
}

#[test]
fn a_step_is_a_line_and_a_pipe_gives_stdin() {
    let of = lines(
        "a = program(\"sort\", [\"-k\", n, ref], stdout = output_file(\"a.txt\"))\n\
         a |> program(\"head\", 5) |> program(\"wc\", result = output_directory(\"d\"))",
    );
    let want = [
        r#"a: program<Program>("sort", ~["-k", n, ref], stdout = output_file<OutputFile>("a.txt"))"#,
        r#"result: program<Program>("wc", result = output_directory<OutputDirectory>("d"), stdin = program<Program>("head", 5L, stdin = a))"#,
    ];
    assert_eq!(of, want);
    // The last step alone takes the name, where no other has it.
    assert_eq!(lines("f(ref)\nresult = f(ref)\nf(ref)").len(), 3);
    let of = lines("f(ref)\nresult = f(ref)\nf(ref)");
    assert!(
        of[0].starts_with("?: ") && of[2].starts_with("?: "),
        "{of:?}"
    );
}

#[test]
fn a_name_is_what_it_names() {
    for (step, want) in [
        // A parameter comes before a value of the session.
        ("f(n)", "f<Nothing>(n)"),
        ("f(cutoff)", "f<Nothing>(cutoff<SessionValue>)"),
        ("f(@n)", "f<Nothing>(@n<SessionValue>)"),
        ("f(filter)", "f<Nothing>(filter<Plain([])>)"),
        ("f(other)", "f<Nothing>(other)"),
        ("f(ref.size)", "f<Nothing>(ref.size)"),
        ("cutoff(1)", "cutoff<Object>(1L)"),
        ("system(\"ls\")", "system<System>(\"ls\")"),
        ("ref |> read_table()", "read_table<HostFunction>(ref)"),
        ("lab::clean(ref)", "lab::clean<lab::clean>(ref)"),
    ] {
        assert_eq!(lines(step), [format!("result: {want}")], "{step}");
    }
}

#[test]
fn a_constant_is_read_and_an_expression_is_none() {
    for (step, want) in [
        (
            "f(1.5, \"a\", true, nothing)",
            r#"f<Nothing>(1.5, "a", Some(Logical(true)), nothing)"#,
        ),
        ("f([1, 2])", "f<Nothing>([1L, 2L])"),
        (
            "f({A: \"4\", B: ref})",
            r#"f<Nothing>(~[A = "4", B = ref])"#,
        ),
        ("f(rule { crp > 10 })", "f<Nothing>(rule crp > 10)"),
        ("f(rule { crp > @cutoff })", "f<Nothing>(rule refused)"),
        ("f(n + 1)", "f<Nothing>(Operator(\"+\"))"),
        (
            "if n > 1 { ref } else if n > 0 { cutoff } else { ref }",
            "if n > 1 { ref } else { if n > 0 { cutoff<SessionValue> } else { ref } }",
        ),
    ] {
        assert_eq!(lines(step), [format!("result: {want}")], "{step}");
    }
}

/// What the statement `text` declares in the session `session`, or the text that its refusal
/// marks and the headline.
fn declared(text: &str, session: &Session) -> Result<Declared, (String, String)> {
    let script = rtemis_r8_lang::parse(text).unwrap_or_else(|e| panic!("{text}: {e}"));
    let StatementKind::Workflow(w) = script.statements()[0].kind() else {
        panic!("a workflow");
    };
    declare(w, text, session).map_err(|e| {
        let f = e.failure(text);
        let at = &text[f.at.start as usize..f.at.end as usize];
        (at.to_string(), f.error.headline)
    })
}

#[test]
fn a_workflow_enters_the_declarations_in_place_of_its_earlier_one() {
    let mut session = Session::new();
    let text = "workflow align(reads: File(format = \"fastq\"), n: integer = 4, \
                cutoff: double = 1, note: string(missing = true) = missing, \
                sites: Array<string> = [\"a\", \"b\"], dose: optional(Array<double>) = missing) \
                -> File {\n  program(\"minimap2\", [\"-t\", n, reads], stdout = output_file(\"a.sam\"))\n}";
    for text in [text.to_string(), text.replace("= 4", "= 8")] {
        let out = declared(&text, &session).unwrap_or_else(|e| panic!("{e:?}"));
        session.declarations = out.declarations;
    }
    let ns = Name::new(NAMESPACE).expect("a name");
    let doc = session.declarations.namespace(&ns).expect("the namespace");
    assert_eq!(doc.workflows.len(), 1);
    let w = &doc.workflows[0];
    assert_eq!(w.steps[0].name.as_str(), "result");
    let default = |i: usize| match &w.params[i] {
        rtemis_r8::ir::ParamDef::Full(p) => p.default.as_deref().cloned(),
        rtemis_r8::ir::ParamDef::Name(_) => None,
    };
    assert_eq!(default(0), None);
    assert_eq!(default(1), Some(Literal::Integer(8)));
    assert!(matches!(default(2), Some(Literal::Double(x)) if x.get() == 1.0));
    assert_eq!(default(3), Some(Literal::Null));
    assert_eq!(default(5), Some(Literal::Null));
}

#[test]
fn a_refusal_stands_at_its_part() {
    let mut session = Session::new();
    let ran = session.run("cutoff = 10\n", &mut Transcript::default());
    ran.unwrap_or_else(|f| panic!("{}", f.error.headline));
    let mut wrong = Vec::new();
    let sort = "program(\"sort\", [ref], stdout = output_file(\"a\"))";
    for (params, result, steps, at) in [
        ("ref: Fil", "File", sort, "Fil"),
        ("ref: File", "Fil", sort, "Fil"),
        (
            "ref: File, n: integer(min = 2, max = 1)",
            "File",
            sort,
            "integer(min = 2, max = 1)",
        ),
        ("ref: File, n: integer = \"a\"", "File", sort, "\"a\""),
        ("ref: File, n: integer = cutoff", "File", sort, "cutoff"),
        ("ref: File, n: integer = 1 + 1", "File", sort, "1 + 1"),
        ("ref: File, n: integer = missing", "File", sort, "missing"),
        ("ref: File, n: integer = nothing", "File", sort, "nothing"),
        ("ref: File = \"a.fa\"", "File", sort, "\"a.fa\""),
        ("ref: File = File(1)", "File", sort, "1"),
        ("ref: File = File(cutoff)", "File", sort, "cutoff"),
        (
            "ref: File = File(\"a.fa\", secondary_files = 2)",
            "File",
            sort,
            "2",
        ),
        (
            "ref: File(secondary_files = [\".fai\"]) = File(\"a.fa\")",
            "File",
            sort,
            "File(\"a.fa\")",
        ),
        (
            "ref: File = Directory(\"a\")",
            "File",
            sort,
            "Directory(\"a\")",
        ),
        (
            "ref: File, n: integer = File(\"a\")",
            "File",
            sort,
            "File(\"a\")",
        ),
        (
            "ref: File",
            "File",
            "program(\"a\", [\"-c\", cutoff], stdout = output_file(\"a\"))",
            "cutoff",
        ),
        (
            "ref: File",
            "File",
            "ref |> program(\"a\", [\"-c\", other], stdout = output_file(\"a\"))",
            "other",
        ),
        ("ref: File", "File", "ref |> read_table()", "read_table"),
        (
            "ref: File",
            "File",
            "program(\"a\", [ref]) |> program(\"b\", [\"-c\", cutoff], stdout = output_file(\"a\"))",
            "cutoff",
        ),
        (
            "ref: File",
            "File",
            "other |> program(\"b\", stdout = output_file(\"a\"))",
            "other",
        ),
        (
            "ref: File",
            "File",
            "ref |> program(\"b\", stdout = output_file(\"../a\"))",
            "\"../a\"",
        ),
        (
            "ref: File",
            "File",
            "a = sort(ref)\nref |> program(\"b\", stdout = output_file(\"a\"))",
            "sort",
        ),
    ] {
        let text = format!("workflow w({params}) -> {result} {{\n{steps}\n}}");
        let (marked, headline) = declared(&text, &session).expect_err(&text);
        println!("{marked}: {headline}");
        if marked != at {
            wrong.push((marked, at));
        }
    }
    assert!(wrong.is_empty(), "{wrong:?}");
}

#[test]
fn a_default_of_a_file_is_the_call_that_makes_it() {
    let text = "workflow w(ref: File(secondary_files = [\".fai\"]) = \
                File(\"a.fa\", secondary_files = [\".fai\"]), out: Directory = Directory(\"d\")) \
                -> File {\nprogram(\"a\", [ref, out], stdout = output_file(\"a\"))\n}";
    let made = declared(text, &Session::new()).unwrap_or_else(|e| panic!("{e:?}"));
    let call = |i: usize| match &made.workflow.held.def().params[i] {
        rtemis_r8::ir::ParamDef::Full(p) => {
            let ty = p.ty.as_ref().expect("a type");
            FileCall::of(ty, p.default.as_deref().expect("a default"))
        }
        rtemis_r8::ir::ParamDef::Name(_) => None,
    };
    let of = [0, 1].map(|i| call(i).expect("a call"));
    assert_eq!((&*of[0].path, of[0].secondary_files.len()), ("a.fa", 1));
    assert_eq!((&*of[1].path, of[1].secondary_files.len()), ("d", 0));
}

/// A name of a function of r8, whose call never reaches a workflow, names no workflow. A step
/// and a parameter can have one.
#[test]
fn a_workflow_has_a_name_of_its_own() {
    let step = "program(\"a\", [read], stdout = output_file(\"a\"))";
    let of = |name: &str| {
        let text = format!("workflow {name}(read: File) -> File {{\nprogram = {step}\n{step}\n}}");
        declared(&text, &Session::new()).map(|_| ())
    };
    assert_eq!(of("align"), Ok(()));
    for name in ["read_table", "count", "mean", "program", "system"] {
        let (at, headline) = of(name).expect_err(name);
        assert_eq!(at, name);
        assert!(headline.contains("must be another word"), "{headline}");
    }
}

/// r8 in a browser refuses `format_shell()`, whose line it could not run.
#[cfg(not(feature = "program"))]
#[test]
fn a_browser_writes_no_line_for_a_terminal() {
    let text = "format_shell(program(\"ls\", stdout = output_file(\"a.txt\")))";
    let failure = Session::new().run(text, &mut Transcript::default());
    let error = failure.expect_err("refused").error;
    assert_eq!(error.code, "statement_unsupported");
    assert!(
        error.headline.contains("in a browser"),
        "{}",
        error.headline
    );
}

/// The option of a type of one value is refused with the type that admits a missing value.
#[test]
fn an_option_of_one_value_is_refused_with_its_type() {
    let text = "workflow w(label: optional(string) = missing) -> File {\n\
                program(\"a\", [label], stdout = output_file(\"a\"))\n}";
    let failure = Session::new().run(text, &mut Transcript::default());
    let error = failure.expect_err("refused").error;
    assert_eq!(error.code, "option_atomic");
    let says = format!("{:?}", error.suggestions);
    assert!(says.contains("string(missing = true)"), "{says}");
}

/// `format_shell()` gives a file of the session by its whole path, also where it begins the
/// pipeline, and the line is a string that a later statement takes.
#[cfg(feature = "program")]
#[test]
fn a_line_for_a_terminal_names_a_file_by_its_whole_path() {
    let folder = std::env::temp_dir().join(format!("r8-line-{}", std::process::id()));
    std::fs::create_dir_all(&folder).expect("a folder");
    let path = folder.join("s 1.fq");
    std::fs::write(&path, "@r1\n").expect("a file");
    let path = path.canonicalize().expect("a path");
    let mut session = Session::new();
    let mut run = |text: &str| session.run(text, &mut Transcript::default());
    let bound = run(&format!("reads = File({:?})", path.display().to_string()));
    assert!(bound.is_ok());
    let call = "reads |> program(\"sort\", [\"-u\", reads], stdout = output_file(\"a.txt\"))";
    assert!(run(&format!("line = format_shell({call})")).is_ok());
    std::fs::remove_dir_all(&folder).expect("removed");
    let p = path.display();
    let line = session.get("line").and_then(|x| x.constant());
    let Some(Literal::Character(line)) = line.and_then(|l| literal(&l)) else {
        panic!("a string");
    };
    assert_eq!(*line, *format!("sort -u '{p}' < '{p}' > a.txt"));
}
