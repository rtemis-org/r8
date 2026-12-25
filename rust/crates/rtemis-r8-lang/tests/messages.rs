//! The messages of syntax errors, as a prompt prints them.

use rtemis_r8::diagnostic::catalog::{LANG_ENTRIES, of_code};
use rtemis_r8::diagnostic::{Diagnostic, Kind, Severity};
use rtemis_r8::problem::Neutral;
use rtemis_r8_lang::parse;

/// Each text with a refusal of its own.
const REFUSED: &[&str] = &[
    "cutoff <- 10",
    "adult = rule { age >= 18 }",
    "labs$crp = 1",
    "a.b = 1",
    "true = 1",
    "labs = read_table(\"labs.csv\")\nnamespace trial",
    "labs\n|> head(5)",
    "a\n- b",
    "labs |> head",
    "labs |> 5",
    "set({a: crp |> log()})",
    "[labs |> head()]",
    "read_table(\"labs.csv\") + 1",
    "filter(labs, by = \"site\", 5)",
    "filter(labs, by = \"a\", by = \"b\")",
    "set({`n`: 1})",
    "set({missing: 1})",
    "set({`$n`: 1})",
    "set({n: 1, n: 2})",
    "set({n = 1})",
    "set({1})",
    "set({n: 1 m: 2})",
    "a = 1 b = 2",
    "stats::1",
    "stats::scaled",
    "filter(labs crp)",
    "[1 2]",
    "rule { a b }",
    "x = )",
    "filter(labs, crp > .5)",
    "filter(labs, crp > 1 & age > 2)",
    "filter(labs, crp == NA)",
    "filter(labs, summ(crp) > 1)",
    "filter(labs, crp >)",
    "crp = \"abc",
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

/// Twelve of the texts have a corrected line, each of which the parser reads; the
/// other suggestions are in words.
#[test]
fn a_corrected_line_reads() {
    let mut corrected = 0;
    for text in REFUSED {
        for s in record(text).suggestions {
            corrected += usize::from(parse(&s.gloss).is_ok());
        }
    }
    assert_eq!(corrected, 12);
}

#[test]
fn a_message_marks_the_place_and_corrects_the_line() {
    prints(
        "filter(labs, crp > 1 & age > 2)",
        "`&` must be written `&&`. [rule_syntax]\n    \
         filter(labs, crp > 1 & age > 2)\n                         ^\n  \
         Suggestion: filter(labs, crp > 1 && age > 2)",
    );
    prints(
        "adult = rule { age >= 18 }",
        "The rule `adult` must be written without a name inside a function, since this \
         version of r8 does not read a rule with a name yet. [rule_bound]\n    \
         adult = rule { age >= 18 }\n    ^^^^^^^^^^^^^^^^^^^^^^^^^^\n  \
         Suggestion: filter(labs, age >= 18)",
    );
    prints(
        "rule adult when age >= 0 { age >= 18 }",
        "The rule `adult` must be written without a name inside a function, since this \
         version of r8 does not read a rule with a name yet. [rule_bound]\n    \
         rule adult when age >= 0 { age >= 18 }\n    ^^^^^^^^^^\n  \
         Suggestion: write the rule where it is used, such as `filter(labs, age >= 18)`",
    );
}

/// Of several lines, the message shows the one of the place, with its number;
/// a tab stays before the mark, and another control character is replaced.
#[test]
fn a_message_of_several_lines_numbers_its_line() {
    prints(
        "a = 1\n\nf(\n\t\"é\" b)\n",
        "The text must go on with `,` or `)`, not `b`. [token_unexpected]\n    \
         4 | \t\"é\" b)\n      | \t    ^",
    );
    let shown = record("f(\u{1}").detail.unwrap();
    assert!(!shown.contains('\u{1}'), "{shown:?}");
}

/// A comparison with the missing value is corrected by `is_missing()`, and
/// never as `crp == missing`.
#[test]
fn a_comparison_with_na_is_no_corrected_line() {
    let of = |text| record(text).suggestions[0].gloss.clone();
    assert!(of("filter(labs, crp == NA)").contains("`is_missing(x)`"));
    assert_eq!(of("f(x = NA)"), "f(x = missing)");
}
