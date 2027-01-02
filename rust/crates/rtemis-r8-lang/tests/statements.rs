//! The trees and the refusals of texts of statements.

use rtemis_r8_lang::{
    Call, ExpectedPart, Script, StatementKind, SyntaxError, SyntaxErrorKind as K, TokenFound,
    Value, ValueKind, parse,
};

/// The tree of `text`, one statement a line: an expression between angle
/// brackets, as the text writes it.
fn tree(text: &str) -> String {
    let script: Script = parse(text).unwrap_or_else(|e| panic!("{text:?}: {e}"));
    let line = |s: &rtemis_r8_lang::Statement| match s.kind() {
        StatementKind::Binding {
            name,
            value,
            is_constant,
        } => {
            let word = if *is_constant { "const " } else { "" };
            format!("{word}{} = {}", name.name(), show(text, value))
        }
        StatementKind::Value(value) => show(text, value),
        StatementKind::Namespace(name) => format!("namespace {}", name.name()),
        other => panic!("{other:?}"),
    };
    let lines: Vec<String> = script.statements().iter().map(line).collect();
    lines.join("\n")
}

fn show(text: &str, value: &Value) -> String {
    match value.kind() {
        ValueKind::Expression(_) => format!("<{}>", at(text, value.span())),
        ValueKind::Call(call) => show_call(text, call),
        ValueKind::List(items) => {
            let items: Vec<String> = items.iter().map(|v| show(text, v)).collect();
            format!("[{}]", items.join(", "))
        }
        ValueKind::Record(entries) => {
            let entry = |e: &rtemis_r8_lang::Entry| {
                let name = e.name().map(|n| format!("{}: ", n.name()));
                name.unwrap_or_default() + &show(text, e.value())
            };
            let entries: Vec<String> = entries.iter().map(entry).collect();
            format!("{{{}}}", entries.join(", "))
        }
        ValueKind::Nothing => "nothing".into(),
        ValueKind::Pipeline { input, calls, .. } => {
            let calls = calls.iter().map(|c| format!(" |> {}", show_call(text, c)));
            show(text, input) + &calls.collect::<String>()
        }
        other => panic!("{other:?}"),
    }
}

fn show_call(text: &str, call: &Call) -> String {
    let namespace = call.namespace().map(|n| format!("{}::", n.name()));
    let argument = |a: &rtemis_r8_lang::Argument| {
        let name = a.name().map(|n| format!("{} = ", n.name()));
        name.unwrap_or_default() + &show(text, a.value())
    };
    let arguments: Vec<String> = call.arguments().iter().map(argument).collect();
    let name = call.name().name();
    format!(
        "{}{name}({})",
        namespace.unwrap_or_default(),
        arguments.join(", ")
    )
}

fn at(text: &str, span: rtemis_r8_lang::SourceSpan) -> &str {
    &text[span.start as usize..span.end as usize]
}

fn refusal(text: &str) -> SyntaxError {
    match parse(text) {
        Ok(script) => panic!("{text:?} reads as {script:?}"),
        Err(e) => e,
    }
}

/// Asserts that `text` is refused with `kind` at the text `place`.
fn refused(text: &str, kind: K, place: &str) {
    let e = refusal(text);
    assert_eq!((e.kind(), at(text, e.span())), (&kind, place), "{text:?}");
    assert!(!e.is_incomplete(), "{text:?}");
}

#[test]
fn a_text_without_statements_is_an_empty_script() {
    for text in ["", "\n\n", "# a comment\n", "  \n# a comment"] {
        assert_eq!(tree(text), "", "{text:?}");
    }
}

#[test]
fn a_statement_binds_a_name_or_gives_a_value() {
    assert_eq!(tree("cutoff = 10.0"), "cutoff = <10.0>");
    assert_eq!(
        tree("a = 1\n\nb = @a + 1 # sum\nb"),
        "a = <1>\nb = <@a + 1>\n<b>"
    );
    assert_eq!(tree("a =\n  1"), "a = <1>");
    assert_eq!(tree("a == 1"), "<a == 1>");
}

/// A constant is the one definition of its name in a text, where the steps of a workflow have
/// names of their own.
#[test]
fn a_constant_is_defined_once() {
    let text = "const a = 1\nconst b =\n  a |> f()\nc = 1\nc = 2";
    assert_eq!(
        tree(text),
        "const a = <1>\nconst b = <a> |> f()\nc = <1>\nc = <2>"
    );
    parse("const a = 1\nworkflow w(x: File) -> File {\n  a = f(x)\n}").expect("a step");
    for (text, lines) in [
        ("const a = 1\n\nconst a = 2", [1, 3]),
        ("const a = 1\nconst a = 1", [1, 2]),
        ("a = 1\nconst a = 2", [1, 2]),
        ("/// Why.\nconst a = 1\na = 2", [2, 3]),
        ("const a = 1\nremove(a)\na = 2", [1, 3]),
        ("const a = 1\na = f(\n  2\n)", [1, 2]),
        ("const a = 1\nworkflow a(x: File) -> File { f(x) }", [1, 2]),
    ] {
        let name = "a".into();
        assert_eq!(
            *refusal(text).kind(),
            K::ConstantRepeated { name, lines },
            "{text}"
        );
        // In an editor the second alone is refused.
        let found = rtemis_r8_lang::statements(text);
        let refused: Vec<_> = found.iter().filter_map(|s| Some((s, s.error()?))).collect();
        let [(s, e)] = refused[..] else {
            panic!("{text}: {refused:?}")
        };
        assert!(matches!(e.kind(), K::ConstantRepeated { lines: l, .. } if *l == lines));
        assert_eq!(at(at(text, s.span()), e.span()), "a", "{text}");
    }
    refused(
        "workflow w(x: File) -> File { const a = f(x) }",
        K::ConstantInWorkflow,
        "const",
    );
    let name = "a".into();
    refused("const a <- 1", K::ArrowBinding { name }, "<-");
    // A refused line before a constant ends above it.
    let found = rtemis_r8_lang::statements("a = labs |>\nconst b = 1");
    assert_eq!((found.len(), found[1].error()), (2, None));
}

/// The words of the declarations name columns and no value.
#[test]
fn a_word_of_a_declaration_names_no_value() {
    for word in ["const", "enum", "fn", "impl", "struct", "trait", "workflow"] {
        for text in [format!("{word} = 1"), format!("`{word}` = 1")] {
            let error = parse(&text).expect_err("a refusal");
            let name = word.into();
            assert_eq!(*error.kind(), K::NameNotIdentifier { name });
        }
        for text in [
            "labs |> filter(W == \"height\")",
            "labs |> set({W: 1})",
            "labs.W",
            "W",
        ] {
            parse(&text.replace('W', word)).expect(word);
        }
    }
}

#[test]
fn a_call_takes_values_by_position_and_then_by_name() {
    assert_eq!(
        tree("labs = read_table(\"labs.csv\", types = Labs,)"),
        "labs = read_table(<\"labs.csv\">, types = <Labs>)"
    );
    assert_eq!(tree("f()"), "f()");
    assert_eq!(tree("f(\n  g(1),\n  x = h()\n)"), "f(g(<1>), x = h())");
    assert_eq!(tree("io::read(\"a.csv\")"), "io::read(<\"a.csv\">)");
}

#[test]
fn a_function_of_the_dialect_is_an_expression() {
    assert_eq!(tree("log(crp) + 1"), "<log(crp) + 1>");
    assert_eq!(tree("f(mean(crp))"), "f(<mean(crp)>)");
    let text = "if (a) { 1 } else { 2 }";
    assert_eq!(tree(text), format!("<{text}>"));
}

#[test]
fn a_pipeline_goes_on_after_a_pipe_at_the_end_of_a_line() {
    let expected = "x = <labs> |> filter(<crp >= @cutoff>) |> head(<5>)";
    for text in [
        "x = labs |> filter(crp >= @cutoff) |> head(5)",
        "x = labs |>\n  filter(crp >= @cutoff) |>\n  # the first rows\n  head(5)\n",
    ] {
        assert_eq!(tree(text), expected);
    }
    assert_eq!(
        tree("a |> j(b |> f(1), by = c |> g(d |> h()))"),
        "<a> |> j(<b> |> f(<1>), by = <c> |> g(<d> |> h()))"
    );
    assert_eq!(
        tree("read(\"a\") |> io::write(\"b\")"),
        "read(<\"a\">) |> io::write(<\"b\">)"
    );
}

/// `nan_to_missing()` reads a number in a calculation, and a table where a statement calls it.
#[test]
fn a_function_of_both_is_a_call_and_an_operand() {
    assert_eq!(
        tree("nan_to_missing(labs, crp)"),
        "nan_to_missing(<labs>, <crp>)"
    );
    assert_eq!(
        tree("nan_to_missing(crp) > 1.0"),
        "<nan_to_missing(crp) > 1.0>"
    );
    assert_eq!(tree("nan_to_missing(-crp)"), "nan_to_missing(<-crp>)");
    assert_eq!(
        tree("mean(nan_to_missing(crp))"),
        "<mean(nan_to_missing(crp))>"
    );
    assert_eq!(
        tree("labs |> omit_missing([crp, age])"),
        "<labs> |> omit_missing([<crp>, <age>])"
    );
    assert_eq!(
        tree("require_nonmissing(crp) * 2"),
        "<require_nonmissing(crp) * 2>"
    );
}

/// A typed function's call on columns is an operand of the dialect; alone, it
/// is a call that also gives its expression.
#[test]
fn a_qualified_call_is_a_call_and_an_operand() {
    let text = "stats::scaled(x = crp)";
    assert_eq!(tree(text), "stats::scaled(x = <crp>)");
    let script = parse(text).unwrap();
    let StatementKind::Value(value) = script.statements()[0].kind() else {
        panic!("a value");
    };
    let ValueKind::Call(call) = value.kind() else {
        panic!("a call");
    };
    assert_eq!(call.expression().map(|e| at(text, e.span())), Some(text));
    assert_eq!(
        tree("stats::scaled(x = crp) > 1.0"),
        "<stats::scaled(x = crp) > 1.0>"
    );
    let name = "read".into();
    refused(
        "io::read(\"a\") + 1",
        K::CallAsOperand { name },
        "io::read(\"a\")",
    );
}

#[test]
fn a_statement_and_its_parts_state_their_places() {
    let text = "a = 1\nb = f(x) |> g()  # end\n";
    let script = parse(text).unwrap();
    let places: Vec<&str> = script
        .statements()
        .iter()
        .map(|s| at(text, s.span()))
        .collect();
    assert_eq!(places, ["a = 1", "b = f(x) |> g()"]);
}

/// `a` and then `- b` would read as two statements; `-1` alone is a value.
#[test]
fn an_operator_continues_no_statement() {
    for (text, operator) in [
        ("a\n|> f()", "|>"),
        ("a\n- b", "-"),
        ("a\n&& b", "&&"),
        ("* b", "*"),
    ] {
        let kind = K::OperatorAtStart {
            operator: operator.into(),
        };
        refused(text, kind, operator);
    }
    assert_eq!(tree("-1"), "<-1>");
    assert_eq!(tree("# a comment\n\n-x + 2\n!a"), "<-x + 2>\n<!a>");
}

/// A list alone is a list of values, and before an operator an operand.
#[test]
fn a_list_holds_any_values() {
    assert_eq!(tree("[]"), "[]");
    assert_eq!(
        tree("f([\"sex\", \"site\",], [1, [g(2)], nothing])"),
        "f([<\"sex\">, <\"site\">], [<1>, [g(<2>)], nothing])"
    );
    assert_eq!(tree("[1, 2] == a"), "<[1, 2] == a>");
    assert_eq!(tree("f([a] == b, 1)"), "f(<[a] == b>, <1>)");
    let K::Expression(_) = refusal("[f(1)] == a").kind() else {
        panic!("the refusal of an expression");
    };
}

#[test]
fn a_record_names_its_values() {
    assert_eq!(tree("{}"), "{}");
    assert_eq!(
        tree("set({\n  log_crp: log(crp),\n  `a b`: {c: f()},\n})"),
        "set({log_crp: <log(crp)>, a b: {c: f()}})"
    );
    let name = |n: &str| n.into();
    refused("{a: 1, a: 2}", K::EntryRepeated { name: name("a") }, "a");
    refused(
        "{`a`: 1}",
        K::EntryBackticksUnnecessary { name: name("a") },
        "`a`",
    );
    refused(
        "{true: 1}",
        K::EntryBackticksRequired { name: name("true") },
        "true",
    );
    refused(
        "{`$a`: 1}",
        K::EntryNameInvalid { name: name("$a") },
        "`$a`",
    );
}

/// `nothing` is a whole value, and no operand of an expression.
/// The braces of an argument take a calculation without a name, and no other
/// braces do.
#[test]
fn a_calculation_in_an_argument_needs_no_name() {
    assert_eq!(
        tree("summarize({n(), low: min(crp), crp / 2, crp, -1, `a b` in [1]}, by = [\"site\"])"),
        "summarize({<n()>, low: <min(crp)>, <crp / 2>, <crp>, <-1>, <`a b` in [1]>}, by = [<\"site\">])"
    );
    assert_eq!(tree("f(values = {stats::g()})"), "f(values = {stats::g()})");
    let colon = |found| K::Unexpected {
        found,
        expected: ExpectedPart::ColonAfterEntryName,
    };
    let mean = || TokenFound::Name("mean".into());
    refused("set({crp mean(crp)})", colon(mean()), "mean");
    refused("set({n = 1})", colon(TokenFound::Punctuation("=")), "=");
    let parenthesis = || TokenFound::Punctuation("(");
    refused("{mean(crp)}", colon(parenthesis()), "(");
    refused("set({a: {mean(crp)}})", colon(parenthesis()), "(");
    refused("set([{mean(crp)}])", colon(parenthesis()), "(");
}

#[test]
fn nothing_is_a_value() {
    assert_eq!(tree("f(x = nothing)"), "f(x = nothing)");
    assert_eq!(tree("a = nothing"), "a = nothing");
    let K::Expression(_) = refusal("nothing + 1").kind() else {
        panic!("the refusal of an expression");
    };
}

#[test]
fn a_namespace_is_the_first_statement() {
    assert_eq!(
        tree("# types\nnamespace trial\n\na = 1"),
        "namespace trial\na = <1>"
    );
    assert_eq!(
        tree("namespace = 1\nnamespace in [1]"),
        "namespace = <1>\n<namespace in [1]>"
    );
    refused("a = 1\nnamespace trial", K::NamespaceNotFirst, "namespace");
    refused(
        "namespace true",
        K::NameNotIdentifier {
            name: "true".into(),
        },
        "true",
    );
}

#[test]
fn a_binding_takes_an_identifier() {
    refused("a <- 1", K::ArrowBinding { name: "a".into() }, "<-");
    assert_eq!(tree("a < -1"), "<a < -1>");
    refused("a.b = 1", K::BindingTargetInvalid, "a.b");
    refused("f(x) = 1", K::BindingTargetInvalid, "f(x)");
    refused(
        "true = 1",
        K::NameNotIdentifier {
            name: "true".into(),
        },
        "true",
    );
    refused(
        "`a b` = 1",
        K::NameNotIdentifier { name: "a b".into() },
        "`a b`",
    );
}

#[test]
fn a_call_is_no_operand_and_no_argument_repeats() {
    let name = "read_table".into();
    refused(
        "read_table(\"a\") + 1",
        K::CallAsOperand { name },
        "read_table(\"a\")",
    );
    refused(
        "f(x = 1, x = 2)",
        K::ArgumentRepeated { name: "x".into() },
        "x",
    );
    refused(
        "io::f(x = 1, x = 2)",
        K::ArgumentRepeated { name: "x".into() },
        "x",
    );
    refused("f(x = 1, 2)", K::ArgumentPositionalAfterNamed, "2");
    refused("[1, a |> f()]", K::PipelineMisplaced, "a |> f()");
    refused(
        "s({n: a |> f(1) |> g()})",
        K::PipelineMisplaced,
        "a |> f(1) |> g()",
    );
    refused("a |> f", K::PipedNameWithoutCall { name: "f".into() }, "f");
}

#[test]
fn a_token_out_of_place_is_refused_with_what_the_grammar_takes() {
    let kind = |text| match refusal(text).kind() {
        K::Unexpected { expected, .. } => *expected,
        other => panic!("{text:?}: {other:?}"),
    };
    assert_eq!(kind("a = 1 b = 2"), ExpectedPart::EndOfStatement);
    assert_eq!(kind("a |> 1"), ExpectedPart::CallAfterPipe);
    assert_eq!(kind("f(g(1) 2)"), ExpectedPart::CommaOrClosingParenthesis);
    assert_eq!(kind("io::1"), ExpectedPart::FunctionName);
    assert_eq!(kind("io::f"), ExpectedPart::OpeningParenthesis);
    assert_eq!(kind("[1 2]"), ExpectedPart::CommaOrClosingBracket);
    assert_eq!(kind("{a: 1 b: 2}"), ExpectedPart::CommaOrClosingBrace);
    assert_eq!(kind("{1: 2}"), ExpectedPart::EntryName);
    assert_eq!(kind("{a = 1}"), ExpectedPart::ColonAfterEntryName);
}

/// A prompt reads another line while the statement is open, and an empty line
/// ends one that `|>`, `=`, or an operator left open.
#[test]
fn an_open_statement_is_incomplete() {
    for text in [
        "a =",
        "a =\n",
        "a |>",
        "a |>\n",
        "a |> # next\n",
        "a +",
        "a + # next\n",
        "f(",
        "f(1,\n",
        "f(1\n",
        "f(x =",
        "f(g(1)",
        "[",
        "[1,",
        "{",
        "{a",
        "{a:",
        "{a: 1",
        "(a + 1",
        "a in [1,",
        "f(io::",
        "a +\n  ",
        "a +\n# next",
        "f(\n\n",
    ] {
        assert!(refusal(text).is_incomplete(), "{text:?}: {}", refusal(text));
    }
    for text in [
        "a =\n\n",
        "a |>\n\n",
        "a +\n\n",
        "a = \"b",
        "io::",
        "io::f",
        "a = @",
        "a = b.",
        "f(1))",
        "a |>\n\n f()",
    ] {
        assert!(
            !refusal(text).is_incomplete(),
            "{text:?}: {}",
            refusal(text)
        );
    }
    let K::Unexpected { found, .. } = refusal("a |>\n\n").kind().clone() else {
        panic!("a token");
    };
    assert_eq!(found, TokenFound::EndOfLine);
}

#[test]
fn calls_nest_to_a_limit() {
    let nested = |n: usize| "f(".repeat(n) + &")".repeat(n);
    let limit = rtemis_r8_parser::MAX_EXPRESSION_DEPTH as usize;
    assert!(parse(&nested(limit)).is_ok());
    assert_eq!(refusal(&nested(limit + 1)).kind(), &K::TooDeep);
    assert_eq!(refusal(&nested(100_000)).kind(), &K::TooDeep);
    for (open, close) in [("[", "]"), ("{a: ", "}"), ("{a: [f(", ")]}")] {
        let text = open.repeat(100_000) + &close.repeat(100_000);
        assert_eq!(refusal(&text).kind(), &K::TooDeep, "{open}");
    }
    let qualified = "a::f(".repeat(100_000) + &")".repeat(100_000);
    assert!(parse(&qualified).is_err());
}

/// A pipeline that calls a function of the dialect is the expression of its calls, in every
/// place of a value, and one of tables stays a pipeline.
#[test]
fn a_pipeline_of_calculations_is_an_expression() {
    for (piped, calls) in [
        ("x |> mean()", "mean(x)"),
        ("x |> mean() + 1", "mean(x) + 1"),
        ("x |>\n  map(.x + 1) |>\n  mean()", "mean(map(x, .x + 1))"),
        ("map(x, sqrt) |> mean()", "mean(map(x, sqrt))"),
        (
            "[1, 4] |> map(sqrt) |> sum() > 2",
            "sum(map([1, 4], sqrt)) > 2",
        ),
        ("x |> map(.x + 1) * 2", "map(x, .x + 1) * 2"),
        ("y = x |> mean()", "y = mean(x)"),
        ("f(crp |> log() > 1)", "f(log(crp) > 1)"),
        ("f(n = crp |> log())", "f(n = log(crp))"),
        ("s({crp |> mean()})", "s({mean(crp)})"),
        ("s({n: crp |> mean() / 2})", "s({n: mean(crp) / 2})"),
        ("rule(crp |> log() > 1)", "rule(log(crp) > 1)"),
        ("[x |> mean(), 2]", "[mean(x), 2]"),
    ] {
        let read = |t: &str| parse(t).unwrap_or_else(|e| panic!("{t}: {e}"));
        let (a, b) = (read(piped), read(calls));
        assert!(a.statements()[0].is_same(&b.statements()[0]), "{piped}");
    }
    for (within, alone) in [
        ("(labs |> head(5))", "labs |> head(5)"),
        ("(labs |> filter(crp > 10))", "labs |> filter(crp > 10)"),
        ("((head(labs, 5)))", "head(labs, 5)"),
    ] {
        let read = |t: &str| parse(t).unwrap_or_else(|e| panic!("{t}: {e}"));
        let (a, b) = (read(within), read(alone));
        assert!(a.statements()[0].is_same(&b.statements()[0]), "{within}");
        assert_eq!(a.statements()[0].span().end as usize, within.len());
    }
    assert!(parse("(labs |> filter(crp > 10)) |> head(5)").is_ok());
    for text in [
        "labs |> head() |> mean()",
        "read_table(\"a.csv\") |> mean()",
    ] {
        let script = parse(text).expect(text);
        let kind = script.statements()[0].kind();
        assert!(
            matches!(kind, StatementKind::Value(v)
            if matches!(v.kind(), ValueKind::Pipeline { expression: None, .. })),
            "{text}"
        );
    }
    let before = |text: &str| match parse(text).expect_err(text).kind() {
        K::Expression(e) => matches!(
            e.kind(),
            rtemis_r8_parser::ParseErrorKind::OperatorBeforePipe { .. }
        ),
        _ => false,
    };
    for text in [
        "x + 1 |> map(.x * 10)",
        "1 + x |> mean()",
        "-x |> abs()",
        "!x |> any()",
        "x |> mean() + 1 |> log()",
        "labs + 1 |> head()",
        "f(x + 1 |> log())",
        "p::f(x = 1) + 1 |> log()",
    ] {
        assert!(before(text), "{text}");
    }
}

/// Two texts are the same statement where their trees differ in places alone.
#[test]
fn a_statement_is_the_same_wherever_it_stands() {
    let is_same = |a: &str, b: &str| {
        let [a, b] = [a, b].map(|text| parse(text).expect(text));
        a.statements()[0].is_same(&b.statements()[0])
    };
    let texts = [
        "namespace trial",
        "metadata {title: \"a\"}",
        "metadata {title: \"b\"}",
        "x = 10",
        "x = 10.0",
        "const x = 10",
        "y = 10",
        "10",
        "x = \"10\"",
        "x = missing",
        "x = nothing",
        "x = a.b",
        "x = @a.b",
        "x = [1, 2]",
        "x = [2, 1]",
        "x = f(a)",
        "x = g(a)",
        "x = f(a = a)",
        "x = f(a, 1)",
        "x = trial::f(a)",
        "x = a |> f()",
        "x = a |> f() |> g()",
        "x = f({n: 1})",
        "x = f({m: 1})",
        "f(x, rule(a > 1))",
        "f(x, rule(a >= 1))",
        "f(x, rule(a > 1 && b))",
        "x = mean(a)",
        "x = mean(a, skip_missing = true)",
    ];
    for (i, a) in texts.iter().enumerate() {
        for (j, b) in texts.iter().enumerate() {
            assert_eq!(is_same(a, b), i == j, "{a} and {b}");
        }
        let moved = format!("\n# a comment\n   {a} # another\n");
        assert!(is_same(a, &moved), "{moved}");
    }
}
