use super::*;
use crate::Transcript;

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
            format!("if {condition} {{ {} }} else {{ {otherwise} }}", shown(then))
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
    assert!(of[0].starts_with("?: ") && of[2].starts_with("?: "), "{of:?}");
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
        ("f(1.5, \"a\", true, nothing)", r#"f<Nothing>(1.5, "a", Some(Logical(true)), nothing)"#),
        ("f([1, 2])", "f<Nothing>([1L, 2L])"),
        ("f({A: \"4\", B: ref})", r#"f<Nothing>(~[A = "4", B = ref])"#),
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
