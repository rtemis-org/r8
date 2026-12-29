//! `assert`, the conditions that a run tests at their place in the text: in each row of a table,
//! or over values of the session.

use rtemis_r8::problem::Neutral;
use rtemis_r8_lang::{Assertion, SourceSpan, StatementKind, ValueKind, format, parse, statements};

const COHORT: &str = "\
assert cohort {
  @adult
  /// The trial needs 100 patients.
  n() >= 100
  # A comment.
  !is_missing(crp) &&
    crp < 200
}
";

fn at(text: &str, span: SourceSpan) -> &str {
    &text[span.start as usize..span.end as usize]
}

fn asserted(text: &str) -> Assertion {
    let script = parse(text).unwrap_or_else(|e| panic!("{text}: {e}"));
    match script.statements()[0].kind() {
        StatementKind::Assertion(a) => a.clone(),
        k => panic!("{k:?}"),
    }
}

/// The sentence of the refusal of `text`, with what it found and its suggestion, and the part of
/// the text that it marks.
fn refused(text: &str) -> (String, &str) {
    let e = parse(text).expect_err(text);
    let record = e.record(text, &Neutral);
    let suggestions = record.suggestions.iter().map(|s| s.text(&Neutral));
    let hint: String = suggestions.map(|s| format!(" | {s}")).collect();
    (record.headline + &hint, at(text, e.place(text)))
}

#[test]
fn each_line_holds_one_condition() {
    let of = asserted(COHORT);
    assert_eq!(of.table().map(|t| t.name()), Some("cohort"));
    let conditions: Vec<_> = of.conditions().iter().collect();
    let written = conditions.iter().map(|c| at(COHORT, c.value().span()));
    assert_eq!(
        written.collect::<Vec<_>>(),
        ["@adult", "n() >= 100", "!is_missing(crp) &&\n    crp < 200"]
    );
    let rationales = conditions.iter().map(|c| c.rationale().map(|r| r.text()));
    assert_eq!(
        rationales.collect::<Vec<_>>(),
        [None, Some("The trial needs 100 patients."), None]
    );
    let script = parse(COHORT).expect("a script");
    assert_eq!(at(COHORT, script.statements()[0].span()), COHORT.trim_end());
}

#[test]
fn values_of_the_session_stand_without_a_table() {
    let of = asserted("assert { mean_crp < 200 }");
    assert_eq!((of.table(), of.conditions().len()), (None, 1));
    let of = asserted("assert {\n\n  stats::holds(x = crp)\n\n  crp |> mean() < 200\n}");
    let kinds: Vec<_> = of.conditions().iter().map(|c| c.value().kind()).collect();
    assert!(matches!(
        kinds[..],
        [ValueKind::Call(_), ValueKind::Expression(_)]
    ));
}

#[test]
fn assert_is_a_name_elsewhere() {
    for text in [
        "assert = 3",
        "assert + 1",
        "f(assert)",
        "labs |> filter(assert > 1)",
        "assert(cohort, age >= 18)",
    ] {
        let script = parse(text).unwrap_or_else(|e| panic!("{text}: {e}"));
        let kind = script.statements()[0].kind();
        assert!(!matches!(kind, StatementKind::Assertion(_)), "{text}");
    }
}

/// Comments, layout, and rationales make no difference, and the table and each condition do.
#[test]
fn two_assertions_are_compared_by_their_conditions() {
    let one = parse(COHORT).expect("a script");
    let is_same = |text: &str| {
        let other = parse(text).unwrap_or_else(|e| panic!("{text}: {e}"));
        one.statements()[0].is_same(&other.statements()[0])
    };
    let line = "@adult\n n() >= 100\n !is_missing(crp) && crp < 200";
    assert!(is_same(&format!("assert cohort {{ {line} }}")));
    assert!(!is_same(&format!("assert labs {{ {line} }}")));
    assert!(!is_same(&format!("assert {{ {line} }}")));
    assert!(!is_same("assert cohort { @adult }"));
}

#[test]
fn the_formatter_writes_one_condition_on_a_line() {
    // A condition that takes one line is written on it.
    let formatted = COHORT.replace("&&\n    crp", "&& crp");
    assert_ne!(formatted, COHORT);
    assert_eq!(format(COHORT).as_deref(), Ok(&*formatted));
    for (text, laid_out) in [
        ("assert   { mean_crp<200 }", "assert { mean_crp < 200 }\n"),
        ("assert labs {\n  age>=18\n}", "assert labs { age >= 18 }\n"),
        (
            "assert labs { site in [\"north\", \"east\", \"south\"] || is_missing(crp) || crp < 200 && age > 18 }",
            "assert labs {\n  site in [\"north\", \"east\", \"south\"] || is_missing(crp) || crp < 200 && age > 18\n}\n",
        ),
        (
            "assert labs { age>=18\ncrp<200 }\nx=1",
            "assert labs {\n  age >= 18\n  crp < 200\n}\nx = 1\n",
        ),
        (
            "assert labs {\n  /// Why.\n  site in [\"a\",\"b\"]  # Two.\n\n  n() > 1 }",
            "assert labs {\n  /// Why.\n  site in [\"a\", \"b\"]  # Two.\n\n  n() > 1\n}\n",
        ),
    ] {
        let new = format(text).unwrap_or_else(|e| panic!("{text}: {e}"));
        assert_eq!(new, laid_out);
        assert_eq!(format(&new).as_deref(), Ok(laid_out));
    }
}

/// A prompt reads another line until the brace that closes the block.
#[test]
fn an_open_block_goes_on() {
    for text in [
        "assert {",
        "assert labs {",
        "assert labs {\n  age > 1",
        "assert labs {\n  age > 1\n",
        "assert labs {\n  age >",
        "assert labs {\n  /// Why.",
    ] {
        assert!(parse(text).is_err_and(|e| e.is_incomplete()), "{text}");
    }
    assert!(parse("assert labs {}").is_err_and(|e| !e.is_incomplete()));
}

/// A refused assertion leaves the statements after it as they are.
#[test]
fn an_editor_reads_the_statements_after_a_refused_one() {
    let text = "assert labs {\n  age > 1,\n  crp > 2\n}\nx = 1\nassert { x == 1 }";
    let found = statements(text);
    let read: Vec<_> = found
        .iter()
        .map(|s| (at(text, s.span()), s.error().is_none()))
        .collect();
    assert_eq!(
        read,
        [
            ("assert labs {\n  age > 1,\n  crp > 2\n}", false),
            ("x = 1", true),
            ("assert { x == 1 }", true)
        ]
    );
}

#[test]
fn each_mistake_has_its_sentence() {
    for (text, stated, marked) in [
        (
            "assert labs {\n}",
            "`assert` must have a condition in its braces. | write one as in `assert cohort { age >= 18 }`",
            "{\n}",
        ),
        (
            "assert labs {\n  age > 1,\n  crp > 2\n}",
            "The text must go on with an operator, the next line, or `}`, not `,`. | age > 1",
            ",",
        ),
        (
            "assert labs { age > 1 crp > 2 }",
            "The text must go on with an operator, the next line, or `}`, not `crp`.",
            "crp",
        ),
        (
            "assert labs { n = 3 }",
            "Each line of `assert` must hold a condition, not a value given to `n`. | write `==` to compare \
             two values, or move the line above `assert`",
            "n",
        ),
        (
            "assert labs { rule(age > 1) }",
            "A condition of `assert` must be written without `rule()`. | write the condition alone, such as \
             `age >= 18`",
            "rule(age > 1)",
        ),
        (
            "assert { [1, 2] }",
            "Each line of `assert` must hold a condition that is true or false, such as `age >= 18`.",
            "[1, 2]",
        ),
        (
            "assert labs[crp] { crp > 1 }",
            "`assert` must have the name of one table before `{`. | give the table a name on a line above, \
             and write it as in `assert cohort { age >= 18 }`",
            "[",
        ),
        (
            "assert labs |> filter(crp > 1) { age > 1 }",
            "`assert` must have the name of one table before `{`. | give the table a name on a line above, \
             and write it as in `assert cohort { age >= 18 }`",
            "|>",
        ),
        (
            "assert labs\n{ age > 1 }",
            "`{` must stand on the line of `assert`, after the name of the table. | write it as in \
             `assert cohort { age >= 18 }`",
            "\n",
        ),
        (
            "workflow f(x: File) -> File {\n  assert { x == 1 }\n}",
            "`assert` must stand outside the braces of a workflow. | test the values on a line before the \
             call of the workflow, or its result after it",
            "assert",
        ),
        (
            "/// Why.\nassert labs { age > 1 }",
            "`///` must stand in the braces of `assert`, above the condition that it explains, not above \
             `assert`. | move the line there, or write a comment here with `#`",
            "/// Why.",
        ),
        (
            "assert labs {\n  age > /// Why.\n  1\n}",
            "`///` must stand on a line of its own, above a condition. | move the line above the condition, \
             or write a comment there with `#`",
            "/// Why.",
        ),
        (
            "assert labs { /// Why.\n  age > 1\n}",
            "`///` must stand on a line of its own, above a condition. | move the line above the condition, \
             or write a comment there with `#`",
            "/// Why.",
        ),
    ] {
        let (sentence, place) = refused(text);
        assert_eq!(sentence, stated);
        assert_eq!(place, marked, "{text}");
    }
}
