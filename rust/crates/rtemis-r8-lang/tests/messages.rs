//! The messages of syntax errors, as a prompt prints them.

use rtemis_r8::diagnostic::catalog::{LANG_ENTRIES, of_code};
use rtemis_r8::diagnostic::{Diagnostic, Kind, Severity};
use rtemis_r8::problem::Neutral;
use rtemis_r8_lang::parse;

/// Each text with a refusal of its own.
const REFUSED: &[&str] = &[
    "assert labs {}",
    "assert labs[crp] { crp > 1 }",
    "workflow f(x: File) -> File { assert { x == 1 } }",
    "/// a\n\nb = 1",
    "cutoff <- 10",
    "labs$crp = 1",
    "a.b = 1",
    "true = 1",
    "labs = read_table(\"labs.csv\")\nnamespace trial",
    "labs\n|> head(5)",
    "a\n- b",
    "labs |> head",
    "labs |> 5",
    "set({a: crp + 1 |> log()})",
    "abs(crp |> log)",
    "[labs |> head()]",
    "read_table(\"labs.csv\") + 1",
    "filter(labs, by = \"site\", 5)",
    "filter(labs, by = \"a\", by = \"b\")",
    "set({`n`: 1})",
    "set({missing: 1})",
    "set({`$n`: 1})",
    "set({n: 1, n: 2})",
    "set({n = 1})",
    "set({, n: 1})",
    "set({n: 1 m: 2})",
    "a = 1 b = 2",
    "stats::1",
    "stats::scaled",
    "filter(labs crp)",
    "[1 2]",
    "x = )",
    "filter(labs, crp > .5)",
    "filter(labs, crp > 1 & age > 2)",
    "filter(labs, crp == NA)",
    "filter(labs, summ(crp) > 1)",
    "filter(labs, crp >)",
    "crp = \"abc",
    "x = 1\nmetadata {}",
    "metadata {title: labs}",
    "workflow f(x: File, x: File) -> File { g(x) }",
    "a = 1\nargs {}",
    "args { a: string, a: string }",
    "args { help: string }",
    "args { optional by: string }",
    "args { #[unt(\"mg\")] a: double }",
    "args { #[unit(\"mg\")] #[unit(\"mg\")] a: double }",
    "args { #[unit] a: double }",
    "#[unit(\"mg\")]\na = 1",
    "struct Visit { day: optional(integer) }",
    "struct Visit { optional day: integer = 1 }",
    "struct Visit { day: integer, rules { day > 0 } }",
    "workflow f(x: File) -> File { struct Visit { day: integer } }",
    "struct Visit { unique day: integer }",
    "table Visits { unique optional day: integer }",
    "table Visits { day: integer = 1 }",
    "struct Fitted { override cost = 10 }",
    "struct Fitted extends Svm { override cost: double }",
    "struct Fitted extends Svm { override cost }",
    "enum Kernel { Rbf(a, b) }",
    "const a = 1\na = 2",
    "workflow f(x: File) -> File { const a = h(x) }",
    "workflow f(x: File) -> File { workflow g(x: File) -> File { h(x) } }",
];

fn record(text: &str) -> Diagnostic {
    parse(text).expect_err(text).record(text, &Neutral)
}

/// Asserts the message of `text`, as a prompt prints it.
fn prints(text: &str, message: &str) {
    assert_eq!(record(text).render(&Neutral), message);
}

/// Each refusal is of the kind `syntax`, that of an expression included, and
/// each code of the catalog is that of a refusal.
#[test]
fn every_refusal_is_a_syntax_error() {
    let records: Vec<Diagnostic> = REFUSED.iter().map(|t| record(t)).collect();
    assert!(records.iter().all(|d| d.kind == Kind::Syntax));
    assert!(records.iter().any(|d| d.code == "rule_syntax"));
    for e in LANG_ENTRIES {
        assert!(records.iter().any(|d| d.code == e.code), "`{}`", e.code);
    }
}

/// One mistake has one code, of the kind `syntax` in a statement; the catalog
/// gives the same code its kind in a declaration or a value.
#[test]
fn an_expression_keeps_its_code_and_takes_the_kind_of_a_statement() {
    let deep = "f(".repeat(200);
    let parens = "(".repeat(200);
    for (text, code, elsewhere) in [
        (
            "abs(x, skip_missing = true)",
            "rule_na_rm",
            Kind::Declaration,
        ),
        ("1 + summ(x)", "unknown_rule_function", Kind::Declaration),
        (&deep, "too_deep", Kind::Value),
        (&parens, "too_deep", Kind::Value),
    ] {
        let d = record(text);
        assert_eq!((&*d.code, d.kind), (code, Kind::Syntax));
        assert_eq!(of_code(code), Some((elsewhere, Severity::Error)));
    }
}

/// Fourteen of the texts have a corrected line, each of which the parser reads; the
/// other suggestions are in words.
#[test]
fn a_corrected_line_reads() {
    let mut corrected = 0;
    for text in REFUSED {
        for s in record(text).suggestions {
            corrected += usize::from(parse(&s.gloss).is_ok());
        }
    }
    assert_eq!(corrected, 14);
}

/// The edit of a refusal gives the corrected line of its message. That of a rule with
/// a name is an example, and no edit.
#[test]
fn an_edit_gives_the_corrected_line() {
    let mut edits = 0;
    for text in REFUSED {
        let error = parse(text).expect_err(text);
        let Some(c) = error.correction(text) else {
            continue;
        };
        let mut edited = text.to_string();
        edited.replace_range(c.at.start as usize..c.at.end as usize, &c.new);
        assert_eq!(c.line, edited.trim());
        assert_eq!(record(text).suggestions[0].gloss, c.line);
        edits += 1;
    }
    assert_eq!(edits, 14);
}

#[test]
fn a_message_marks_the_place_and_corrects_the_line() {
    prints(
        "filter(labs, crp > 1 & age > 2)",
        "`&` must be written `&&`. [rule_syntax]\n    \
         filter(labs, crp > 1 & age > 2)\n                         ^\n  \
         Suggestion: filter(labs, crp > 1 && age > 2)",
    );
}

/// Of several lines, the message shows the one of the place, with its number;
/// a tab is one space.
#[test]
fn a_message_of_several_lines_numbers_its_line() {
    prints(
        "a = 1\n\nf(\n\t\"é\" b)\n",
        "The text must go on with `,` or `)`, not `b`. [token_unexpected]\n    \
         4 |  \"é\" b)\n      |      ^",
    );
}

/// The marked line and the corrected one write a character that a terminal obeys
/// as its escape, and the mark stands under its place after one and after a
/// character of two columns.
#[test]
fn a_message_holds_nothing_that_a_terminal_obeys() {
    prints(
        "f(\"\u{202e}東\", a & b) # \u{1b}[2J\u{7}",
        "`&` must be written `&&`. [rule_syntax]\n    \
         f(\"\\u{202e}東\", a & b) # \\u{1b}[2J\\u{7}\n                      ^\n  \
         Suggestion: f(\"\\u{202e}東\", a && b) # \\u{1b}[2J\\u{7}",
    );
}

/// A comparison with the missing value is corrected by `is_missing()`, and
/// never as `crp == missing`.
#[test]
fn a_comparison_with_na_is_no_corrected_line() {
    let of = |text| record(text).suggestions[0].gloss.clone();
    assert!(of("filter(labs, crp == NA)").contains("`is_missing(x)`"));
    assert_eq!(of("f(x = NA)"), "f(x = missing)");
}

/// A name in backticks takes fewer escapes than a string, and each message states
/// its own.
#[test]
fn a_name_in_backticks_names_its_two_escapes() {
    let of = |text: &str| record(text).render(&rtemis_r8::problem::R8Syntax);
    assert!(of("f(`a\\t`)").starts_with(
        "A backslash in a name must stand before another backslash or a backtick. [rule_syntax]"
    ));
    let tab = of("f(`a\tb`)");
    assert!(tab.starts_with("A name in backticks must hold no tab, no line break,"));
    assert!(!tab.contains("Suggestion"), "{tab}");
}

/// The marked line and the corrected line show no value of a variable that holds a secret.
#[test]
fn a_secret_is_left_out_of_the_shown_line() {
    use rtemis_r8_lang::{SourceSpan, marked};
    let text = r#"w = program("p", env = {A: "x", HF_TOKEN: "s3\"cret", N: 1}, b)"#;
    let start = text.find("b)").expect("a place") as u32;
    let at = SourceSpan {
        start,
        end: start + 1,
    };
    let shown = marked(text, at);
    let line = r#"    w = program("p", env = {A: "x", HF_TOKEN: "...", N: 1}, b)"#;
    let mark = format!("{}^", " ".repeat(line.find("b)").expect("a place")));
    assert_eq!(shown, format!("{line}\n{mark}"));
    for value in ["\"s3cret", "'s3cret'", "\"s3cret\""] {
        let text = format!("program(\"p\", env = {{API_KEY: {value}, A 1}})");
        let error = parse(&text).expect_err("an error");
        let shown = format!("{:?}", error.record(&text, &Neutral));
        assert!(!shown.contains("s3cret"), "{shown}");
    }
    // A name, and the value of another variable, stay.
    let text = "program(\"p\", env = {TOKEN: token, MAX_TOKENS: 5})";
    let shown = marked(text, SourceSpan { start: 0, end: 7 });
    assert!(shown.contains("{TOKEN: token, MAX_TOKENS: 5}"), "{shown}");
}

#[test]
fn a_misplaced_line_of_slashes_states_its_place() {
    let above = "`///` must stand directly above the statement that defines the name that it \
                 explains, such as `cutoff = 10`, not";
    for (text, headline, suggestion) in [
        (
            "/// a\n\nb = 1",
            format!("{above} above an empty line."),
            "remove the empty line below it, or write a comment with `#`",
        ),
        (
            "b = 1\n/// a",
            format!("{above} at the end of the text."),
            "write the statement below it, or write a comment with `#`",
        ),
        (
            "/// a\nlabs |> head()",
            format!("{above} above a statement that defines no name."),
            "# a",
        ),
        (
            "workflow w() -> File {\n  f()\n  /// a\n}",
            format!("{above} above a closing brace."),
            "# a",
        ),
        (
            "b = 1 /// a",
            "`///` must stand on a line of its own, above a whole statement.".to_string(),
            "move the line above the statement, or write a comment there with `#`",
        ),
    ] {
        let e = parse(text).expect_err(text).record(text, &Neutral);
        assert_eq!(e.headline, headline);
        assert_eq!(e.code, "triple_slash_misplaced");
        assert_eq!(e.suggestions[0].text(&Neutral), suggestion, "{text}");
    }
}

#[test]
fn a_refused_constant_states_what_to_write() {
    prints(
        "const min_age = 18\nmin_age = 21",
        "The constant `min_age` must be defined once, not on lines 1 and 2. [constant_repeated]\n    \
         2 | min_age = 21\n      | ^^^^^^^\n  \
         Suggestion: change the value on line 1, or give this one another name",
    );
    prints(
        "workflow f(x: File) -> File { const a = h(x) }",
        "`const` must stand outside the braces of a workflow, whose steps have names of their own. \
         [constant_in_workflow]\n    \
         workflow f(x: File) -> File { const a = h(x) }\n                                  ^^^^^\n  \
         Suggestion: workflow f(x: File) -> File { a = h(x) }",
    );
    let e = record("const min_age");
    assert_eq!(e.headline, "A constant must have a value on its line.");
}
