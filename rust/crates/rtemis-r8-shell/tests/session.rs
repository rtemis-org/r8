//! A session runs statements, holds their values, and refuses what it does not
//! run.

use rtemis_r8::diagnostic::catalog::{SHELL_ENTRIES, of_code};
use rtemis_r8::diagnostic::{Kind, Severity};
use rtemis_r8_shell::{Failure, Output, Session, Transcript, Value, message_text};

fn run(session: &mut Session, text: &str) -> (String, Result<(), Box<Failure>>) {
    let mut out = Transcript::default();
    let ran = session.run(text, &mut out);
    (out.text(), ran)
}

/// The output of `text` in a new session, which runs it whole.
fn printed(text: &str) -> String {
    let (out, ran) = run(&mut Session::new(), text);
    if let Err(e) = ran {
        panic!("{}", message_text(&e.error));
    }
    out
}

#[test]
fn a_binding_prints_its_line_and_a_value_prints_itself() {
    for (text, expected) in [
        ("cutoff = 10", "cutoff: 10\n"),
        ("cutoff = 10.0\ncutoff", "cutoff: 10.0\n10.0\n"),
        ("a = -3\n@a", "a: -3\n-3\n"),
        (
            "sites = [\"north\", \"south\"]\nsites",
            "sites: 2 values\n[\"north\", \"south\"]\n",
        ),
        ("x = missing", "x: missing\n"),
        (
            "a = 1\nb = a\na = 2\nb",
            "a: 1\nb: 1\na: 2, in place of its earlier value\n1\n",
        ),
        ("", ""),
        ("# a comment\n", ""),
    ] {
        assert_eq!(printed(text), expected, "{text}");
    }
}

/// A rule holds the value that the session holds where the rule is read.
#[test]
fn a_rule_holds_the_values_of_the_session() {
    let out = printed("low = 18\nrule { age >= @low }");
    assert!(out.ends_with("\nrule { age >= 18 }\n"), "{out}");
}

#[test]
fn a_list_takes_the_session_s_constants() {
    let out = printed("low = 1\n[low, 2, @low]");
    assert!(out.ends_with("\n[1, 2, 1]\n"), "{out}");
}

/// A sink takes a value as a value and a message as a record.
#[test]
fn a_sink_takes_typed_outputs() {
    let mut out = Transcript::default();
    let mut session = Session::new();
    session.run("a = true\na", &mut out).expect("a session");
    let [Output::Message(m), Output::Value(v)] = &out.outputs[..] else {
        panic!("{out:?}");
    };
    assert_eq!((&*m.code, m.severity), ("value_bound", Severity::Info));
    assert_eq!(Some(v), session.get("a"));
    assert!(matches!(v, Value::Constant(_)));
}

/// Each text that the session refuses, the code, the part marked, and the
/// first line of the message.
const REFUSED: &[(&str, &str, &str, &str)] = &[
    (
        "cutof",
        "session_value_unknown",
        "cutof",
        "`cutof` must name a value that the session holds.",
    ),
    (
        "rule { crp > @cutof }",
        "session_value_unknown",
        "@cutof",
        "`@cutof` must name a value that the session holds.",
    ),
    (
        "cutoff.low",
        "session_value_unknown",
        "cutoff.low",
        "`cutoff.low` must name a value that the session holds.",
    ),
    (
        "x = @cutoff * 2",
        "statement_unsupported",
        "@cutoff * 2",
        "A calculation must stand inside a function that takes a table.",
    ),
    (
        "[1, [2]]",
        "statement_unsupported",
        "[2]",
        "Each item of a list must be one constant, such as a number or a string.",
    ),
    (
        "{n: 1}",
        "statement_unsupported",
        "{n: 1}",
        "Names and values in braces must be given to a function.",
    ),
    (
        "x = nothing",
        "statement_unsupported",
        "nothing",
        "`nothing` must be given to a function, for an argument left out.",
    ),
    (
        "namespace trial",
        "statement_unsupported",
        "namespace trial",
        "`namespace` must be left out, since the shell cannot declare types.",
    ),
    (
        "cutoff |> head(5)",
        "function_unknown",
        "head",
        "`head` must be a function that the shell has.",
    ),
    (
        "x = [1",
        "token_unexpected",
        "",
        "The text must go on with `,` or `]`, not the end of the text.",
    ),
];

#[test]
fn a_refusal_marks_its_place_and_binds_nothing() {
    for (text, code, marked, sentence) in REFUSED {
        let mut session = Session::new();
        run(&mut session, "cutoff = 10").1.expect("a binding");
        let (out, ran) = run(&mut session, text);
        let failure = ran.expect_err(text);
        let at = failure.at.start as usize..failure.at.end as usize;
        assert_eq!(failure.error.code, *code, "{text}");
        assert_eq!(failure.error.kind, Kind::Syntax, "{text}");
        assert_eq!(&text[at], *marked, "{text}");
        assert_eq!(failure.error.headline, *sentence, "{text}");
        assert_eq!((out.as_str(), session.names().count()), ("", 1), "{text}");
    }
}

#[test]
fn a_refusal_prints_its_line_and_a_name_that_is_near() {
    let mut session = Session::new();
    let (out, ran) = run(&mut session, "cutoff = 10\ncutof\nx = 1");
    assert_eq!(out, "cutoff: 10\n");
    assert_eq!(
        message_text(&ran.expect_err("a name").error),
        "`cutof` must name a value that the session holds. [session_value_unknown]\n    \
         2 | cutof\n      | ^^^^^\n  Suggestion: write `cutoff`"
    );
    assert!(session.get("cutoff").is_some() && session.get("x").is_none());
}

/// A text with a syntax error runs none of its statements.
#[test]
fn a_text_is_read_whole_before_it_runs() {
    let mut session = Session::new();
    let (out, ran) = run(&mut session, "a = 1\nb = )");
    assert!(ran.is_err() && out.is_empty() && session.get("a").is_none());
}

/// Each code of the shell is one that a test of this file reaches.
#[test]
fn each_code_of_the_shell_is_reached() {
    for e in SHELL_ENTRIES {
        let reached = REFUSED.iter().any(|(_, code, ..)| *code == e.code);
        assert!(reached || e.code == "value_bound", "{}", e.code);
        assert!(of_code(e.code).is_some());
    }
}
