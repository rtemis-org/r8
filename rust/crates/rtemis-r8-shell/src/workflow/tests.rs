use super::*;
use crate::Transcript;
use crate::call::of_r8;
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
            Some(Literal::List(items)) => {
                let string = |l: &Literal| match l {
                    Literal::Character(t) => format!("{t:?}"),
                    other => format!("{other:?}"),
                };
                format!(
                    "[{}]",
                    items.iter().map(string).collect::<Vec<_>>().join(", ")
                )
            }
            other => format!("{other:?}"),
        },
        Form::Constant(ConstantSpec::Null) => "nothing".to_string(),
        Form::Constant(ConstantSpec::Rule(r)) => match r {
            Ok(r) => format!("rule {}", rtemis_r8::rules::text::text(&r.invariant)),
            Err(_) => "rule refused".to_string(),
        },
        Form::Constant(ConstantSpec::Calc(c)) => match c {
            Ok(c) => format!("calc {}", rtemis_r8::rules::text::text(&c.expr)),
            Err(_) => "calc refused".to_string(),
        },
        Form::Constant(ConstantSpec::Each(e)) => match e {
            Ok(e) => rtemis_r8::rules::text::text(e),
            Err(_) => "each refused".to_string(),
        },
        Form::Constant(ConstantSpec::Unheld(why)) => format!("{why:?}"),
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
        ("ref |> read_table()", "read_table<R8::read_table>(ref)"),
        (
            "ref |> R8::read_table()",
            "R8::read_table<R8::read_table>(ref)",
        ),
        ("ref |> inspect()", "inspect<HostFunction>(ref)"),
        (
            "write_table(ref, \"a.csv\")",
            "write_table<R8::write_table>(ref, \"a.csv\")",
        ),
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
        ("f(rule(crp > 10))", "f<Nothing>(rule crp > 10)"),
        ("f(rule(crp > @cutoff))", "f<Nothing>(rule refused)"),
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
                cutoff: double = 1, note: string(allow_missing = true) = missing, \
                sites: Array<string> = [\"a\", \"b\"], dose: optional(Array<double>) = nothing) \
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
    assert_eq!(default(3), Some(Literal::Missing));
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
        ("ref: File", "File", "ref |> inspect()", "inspect"),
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
            "a = write(ref, \"b\")\nref |> program(\"b\", stdout = output_file(\"a\"))",
            "write",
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

/// The default of an optional parameter is `nothing`, the absent value, and a missing value is
/// refused, for a string and for a file.
#[test]
fn an_optional_parameter_takes_no_missing_value_as_its_default() {
    let refused = |ty: &str| {
        let text = format!(
            "workflow w(label: optional({ty}) = missing) -> File {{\n\
             program(\"a\", [label], stdout = output_file(\"a\"))\n}}"
        );
        let failure = Session::new().run(&text, &mut Transcript::default());
        let error = failure.expect_err("refused").error;
        format!("{} {:?}", error.headline, error.suggestions)
    };
    assert_eq!(
        refused("string"),
        "The default of `label` must be `nothing`, because its type is `optional(string)`; leave the default out, or write the type as `string(allow_missing = true)` to keep the default. []"
    );
    assert_eq!(
        refused("File"),
        "The parameter `label` must have no default other than `nothing`, because its type is `optional(File)`; leave the default out, and give the file when the function is called. []"
    );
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

/// Each argument of a function of tables is read as its parameter takes it: a bare name is a
/// column in a condition, a calculation, and a list of columns, also where a parameter of the
/// workflow has the name, and one name is the list of it.
#[test]
fn an_argument_of_a_function_of_tables_is_read_as_its_parameter_takes_it() {
    let each = r#"each(base_type = "double")"#;
    for (step, want) in [
        ("t |> filter(n > 18)", "filter<R8::filter>(t, rule n > 18)"),
        (
            "filter(rule = rule(age > 18 && site == \"a\"), x = t)",
            r#"filter<R8::filter>(rule = rule age > 18 && site == "a", x = t)"#,
        ),
        (
            "filter(t, age > @n)",
            "filter<R8::filter>(t, rule age > @n)",
        ),
        (
            "t |> set({b: a / @n}, of = {b: a})",
            r#"set<R8::set>(t, ~[b = calc a / @n], of = ~[b = "a"])"#,
        ),
        (
            "filter(t, age > @cutoff)",
            "filter<R8::filter>(t, rule refused)",
        ),
        (
            "t |> summarize({mean_n: mean(n), n: n()}, by = site)",
            r#"summarize<R8::summarize>(t, ~[mean_n = calc mean(n), n = calc n()], by = ["site"])"#,
        ),
        (
            "t |> set({b: a + 1}, of = {b: a})",
            r#"set<R8::set>(t, ~[b = calc a + 1], of = ~[b = "a"])"#,
        ),
        (
            "t |> sort([age, \"site\"], descending = age)",
            r#"sort<R8::sort>(t, ["age", "site"], descending = ["age"])"#,
        ),
        (
            "join(t, u, by = \"id\")",
            r#"join<R8::join>(t, u, by = ["id"])"#,
        ),
        (
            "t |> rename(\"a\", \"b\")",
            r#"rename<R8::rename>(t, ["a"], ["b"])"#,
        ),
        (
            "ref |> read_table(columns = [id, age], filter = age > 1)",
            r#"read_table<R8::read_table>(ref, columns = ["id", "age"], filter = rule age > 1)"#,
        ),
    ] {
        assert_eq!(lines(step), [format!("result: {want}")], "{step}");
    }
    let of = |verb: &str| {
        format!(
            "Generic {{ trait_name: {:?}, method: {verb:?} }}",
            of_r8(verb)
        )
    };
    for (step, verb, want) in [
        (
            "t |> select([id, age])",
            "select",
            r#"["id", "age"]"#.to_string(),
        ),
        ("t |> drop(id)", "drop", r#"["id"]"#.to_string()),
        (&*format!("t |> select({each})"), "select", each.to_string()),
        (
            &*format!("t |> select([id, {each}])"),
            "select",
            format!(r#"~[["id"], {each}]"#),
        ),
        ("t |> select(@n)", "select", "Reads(\"n\")".to_string()),
    ] {
        let want = format!("result: {verb}<{}>(t, {want})", of(verb));
        assert_eq!(lines(step), [want], "{step}");
    }
}

/// A workflow takes steps of tables beside its programs, and `read_table()` reads the file that
/// a program writes.
#[test]
fn a_workflow_of_tables_is_declared() {
    let text = "workflow summary_of(reads: File, visits: File(format = \"csv\")) -> File {\n\
                counts = program(\"count_reads\", [reads], stdout = output_file(\"counts.csv\"))\n\
                labs = read_table(counts)\n\
                people = read_table(visits, descriptor = false)\n\
                adults = filter(people, age >= 18)\n\
                joined = join(adults, labs, by = \"id\")\n\
                sites = summarize(joined, {mean_n: mean(n)}, by = \"site\")\n\
                kept = select(sites, [site, each(base_type = \"double\")])\n\
                program(\"report\", [reads], stdout = output_file(\"sites.txt\"))\n}";
    let made = declared(text, &Session::new()).unwrap_or_else(|e| panic!("{e:?}"));
    let steps = &made.workflow.held.def().steps;
    assert_eq!(steps.len(), 8);
}

/// The file of `write_table()` is a value of the workflow, of the format that its name or
/// `format` states, which a program, a read, and the result take. The print writes its name as
/// the step does.
#[test]
fn a_step_writes_a_table_to_a_file() {
    let of = |ty: &str, call: &str| {
        let text = format!(
            "workflow w(ref: File, is: logical) -> {ty} {{\nt = read_table(ref)\nwritten = {call}\n\
             again = read_table(written)\n\
             n = program(\"count\", [written], stdout = output_file(\"n.txt\"))\n\
             if is {{ written }} else {{ written }}\n}}"
        );
        declared(&text, &Session::new())
    };
    let plain = "write_table(t, output_file(\"sites.csv\"))";
    for (ty, call) in [
        ("File", plain),
        ("File(format = \"csv\")", plain),
        (
            "File(format = \"tsv\")",
            "t |> write_table(output_file(name = \"a.txt\"), format = \"tsv\")",
        ),
        (
            "File(format = \"csv\", secondary_files = \".r8h\")",
            "write_table(t, output_file(\"sites.csv\"), descriptor = true)",
        ),
        (
            "File(format = \"parquet\")",
            "write_table(t, output_file(\"a.parquet\"), descriptor = true)",
        ),
    ] {
        of(ty, call).unwrap_or_else(|e| panic!("{ty} {call}: {e:?}"));
    }
    assert!(of("File(format = \"tsv\")", plain).is_err());
    let made = of("File", plain).expect("declared");
    let printed = crate::Value::Workflow(Box::new(made.workflow)).text();
    assert!(printed.contains(plain), "{printed}");
}

/// A refusal of an argument of a function of tables stands at the argument, whether the core
/// or the reader of the step gives it.
#[test]
fn a_refusal_of_a_step_of_tables_stands_at_its_argument() {
    let mut session = Session::new();
    let ran = session.run("cutoff = 10\n", &mut Transcript::default());
    ran.unwrap_or_else(|f| panic!("{}", f.error.headline));
    let mut wrong = Vec::new();
    for (step, at, says) in [
        (
            "read_table(\"a.csv\")",
            "\"a.csv\"",
            "`data: File = File(\"a.csv\")`",
        ),
        (
            "read_table(path)",
            "path",
            "declare the parameter as `path: File`",
        ),
        ("read_table(n)", "n", "`file` of `read_table()`"),
        (
            "read_table(ref, descriptor = \"a.r8h\")",
            "\"a.r8h\"",
            "must be `true` or `false`",
        ),
        // A path as a value, a file, and a table state no `true` or `false` either.
        (
            "read_table(ref, descriptor = path)",
            "path",
            "must be `true` or `false`, not the value of `path`",
        ),
        (
            "read_table(ref, descriptor = ref)",
            "ref",
            "must be `true` or `false`, not the value of `ref`",
        ),
        (
            "read_table(ref, descriptor = t)",
            "t",
            "must be `true` or `false`, not the value of `t`",
        ),
        (
            "read_table(ref, descriptor = 1)",
            "1",
            "must be `true` or `false`",
        ),
        ("read_table(ref, colums = id)", "id", "`colums`"),
        (
            "read_table(ref, limits = 2)",
            "2",
            "`limits` must be left out",
        ),
        (
            "t |> filter(age > @ref)",
            "age > @ref",
            "must be a logical, a number, a string",
        ),
        (
            "t |> filter(age > @n && a > @cutoff)",
            "age > @n && a > @cutoff",
            "a value of the session",
        ),
        (
            "t |> filter(age > @cutoff)",
            "age > @cutoff",
            "a value of the session",
        ),
        (
            "t |> filter([a, b])",
            "[a, b]",
            "a condition on the columns",
        ),
        ("t |> filter(\"a\")", "\"a\"", "`\"a\"`"),
        ("t |> filter(all(crp > 0))", "all(crp > 0)", "a list"),
        ("t |> summarize({m: nothing})", "nothing", "a calculation"),
        (
            "t |> summarize(mean(crp))",
            "mean(crp)",
            "names and calculations",
        ),
        ("t |> select([id, 1])", "1", "a name of a column"),
        ("t |> select(Sepal.Length)", "Sepal.Length", "backticks"),
        ("t |> select(each(@n))", "each(@n)", "reads `n`"),
        (
            "t |> set({a: 1}, round_to_microsecond = true)",
            "true",
            "left out",
        ),
        (
            "t |> set(types = {age: double})",
            "{age: double}",
            "in a workflow",
        ),
        ("ref |> filter(age > 1)", "ref", "`x` of `filter()`"),
        (
            "t |> write_table(\"out/a.csv\")",
            "\"out/a.csv\"",
            "write `output_file(\"a.csv\")`",
        ),
        (
            "write_table(t, path)",
            "path",
            "by `output_file()`, not the value of `path`",
        ),
        (
            "write_table(t, output_file(\"out/a.csv\"))",
            "output_file(\"out/a.csv\")",
            "a file without its folder, not \"out/a.csv\"",
        ),
        (
            "write_table(t, output_file(\"a.csv\", format = \"csv\"))",
            "output_file(\"a.csv\", format = \"csv\")",
            "the name of the file alone",
        ),
        (
            "write_table(t, output_directory(\"a\"))",
            "output_directory(\"a\")",
            "a call of `output_directory()`",
        ),
        (
            "write_table(ref, output_file(\"a.csv\"))",
            "ref",
            "`x` of `write_table()`",
        ),
        (
            "other |> filter(age > 1)",
            "other",
            "a name that the workflow lacks",
        ),
        (
            "t |> filter(age > 1) |> sort(age)",
            "filter(age > 1)",
            "a call of `filter()`",
        ),
    ] {
        let text = format!(
            "workflow w(ref: File, path: string, n: integer) -> File {{\n\
             t = read_table(ref)\nu = {step}\n\
             program(\"a\", [ref], stdout = output_file(\"a\"))\n}}"
        );
        match declared(&text, &session) {
            Ok(_) => wrong.push(format!("{step} is declared")),
            Err((marked, headline)) => {
                println!("{marked}: {headline}");
                if marked != at || !headline.contains(says) {
                    wrong.push(format!("{step}\n  at {marked}\n  {headline}"));
                }
            }
        }
    }
    assert!(wrong.is_empty(), "{}", wrong.join("\n"));
}

/// A step of several calls has no edit where the edit would lose a comment, where a part of it is
/// no step, where the edited workflow is refused, and where the step begins no line.
#[test]
fn a_step_of_several_calls_without_an_edit() {
    let session = Session::new();
    let correction = |steps: &str| {
        let text = format!("workflow w(a: File) -> File {{{steps}\n}}");
        let script = rtemis_r8_lang::parse(&text).expect(&text);
        let StatementKind::Workflow(w) = script.statements()[0].kind() else {
            panic!("a workflow")
        };
        let failure = declare(w, &text, &session).expect_err(&text).failure(&text);
        failure.correction.map(|c| c.new)
    };
    let last = "\n  write_table(high, output_file(\"o.csv\"))";
    let of = |step: &str| correction(&format!("\n  t = read_table(a)\n  high = {step}{last}"));
    assert!(of("t |> filter(crp > 1) |> sort(crp)").is_some());
    // A step of two programs and a step that reads their file.
    let programs = "program(\"cat\", [a]) |> program(\"sort\", stdout = output_file(\"s.csv\"))";
    assert_eq!(
        of(&format!("{programs} |> read_table()")).as_deref(),
        Some(
            "high_program = program(\"cat\", [a]) |>\n    \
             program(\"sort\", stdout = output_file(\"s.csv\"))\n  \
             high = read_table(high_program)",
        )
    );
    for step in [
        "t |> # the high ones\n    filter(crp > 1) |> sort(crp)",
        "t |> inspect() |> sort(crp)",
        "t |> filter(crp > 1) |> program(\"sort\", stdout = output_file(\"s.csv\"))",
        "join(t, y = [filter(t, crp > 1)], by = crp)",
        "t |> filter(crp > 1) |> sort(crp, 1, 2, 3, 4)",
    ] {
        assert_eq!(of(step), None, "{step}");
    }
    assert_eq!(
        correction(" read_table(a) |> write_table(output_file(\"o.csv\"))"),
        None
    );
    // Each of two such steps has an edit of its own, the first one first.
    let two = "\n  b = read_table(a) |> filter(crp > 1)\n  c = b |> sort(crp) |> filter(crp > 2)\n  \
               write_table(c, output_file(\"o.csv\"))";
    let first = correction(two).expect("an edit");
    assert!(
        first.starts_with("b_read_table = read_table(a)\n"),
        "{first}"
    );
}
