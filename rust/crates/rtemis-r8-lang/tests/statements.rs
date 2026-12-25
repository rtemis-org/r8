//! The trees and the refusals of texts of statements.

use rtemis_r8_lang::{
    Call, Expected, Script, StatementKind, SyntaxError, SyntaxErrorKind as K, TokenFound, Value,
    ValueKind, parse,
};

/// The tree of `text`, one statement a line: an expression between angle
/// brackets, as the text writes it.
fn tree(text: &str) -> String {
    let script: Script = parse(text).unwrap_or_else(|e| panic!("{text:?}: {e}"));
    let line = |s: &rtemis_r8_lang::Statement| match s.kind() {
        StatementKind::Binding { name, value } => {
            format!("{} = {}", name.name(), show(text, value))
        }
        StatementKind::Value(value) => show(text, value),
        other => panic!("{other:?}"),
    };
    let lines: Vec<String> = script.statements().iter().map(line).collect();
    lines.join("\n")
}

fn show(text: &str, value: &Value) -> String {
    match value.kind() {
        ValueKind::Expression(_) => format!("<{}>", at(text, value.span())),
        ValueKind::Call(call) => show_call(text, call),
        ValueKind::Pipeline { input, calls } => {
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
        tree("read(\"a\") |> io::write(\"b\")"),
        "read(<\"a\">) |> io::write(<\"b\">)"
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

#[test]
fn an_operator_starts_no_statement() {
    for (text, operator) in [("a\n|> f()", "|>"), ("a\n- b", "-"), ("a\n&& b", "&&")] {
        let kind = K::OperatorAtStart {
            operator: operator.into(),
        };
        refused(text, kind, operator);
    }
}

#[test]
fn a_binding_takes_an_identifier() {
    refused("a <- 1", K::ArrowBinding { name: "a".into() }, "<-");
    assert_eq!(tree("a < -1"), "<a < -1>");
    refused("a.b = 1", K::BindingTargetInvalid, "a.b");
    refused("f(x) = 1", K::BindingTargetInvalid, "f(x)");
    refused(
        "true = 1",
        K::BindingNameInvalid {
            name: "true".into(),
        },
        "true",
    );
    refused(
        "`a b` = 1",
        K::BindingNameInvalid { name: "a b".into() },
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
    refused("a |> f", K::PipedNameWithoutCall { name: "f".into() }, "f");
}

#[test]
fn a_token_out_of_place_is_refused_with_what_the_grammar_takes() {
    let kind = |text| match refusal(text).kind() {
        K::Unexpected { expected, .. } => *expected,
        other => panic!("{text:?}: {other:?}"),
    };
    assert_eq!(kind("a = 1 b = 2"), Expected::EndOfStatement);
    assert_eq!(kind("a |> 1"), Expected::CallAfterPipe);
    assert_eq!(kind("f(g(1) 2)"), Expected::CommaOrClosingParenthesis);
    assert_eq!(kind("io::1"), Expected::FunctionName);
    assert_eq!(kind("io::f"), Expected::OpeningParenthesis);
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
    let qualified = "a::f(".repeat(100_000) + &")".repeat(100_000);
    assert!(parse(&qualified).is_err());
}
