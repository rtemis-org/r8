//! r8's rule text read into the IR: [`parse`] reads a text through
//! `rtemis_r8_parser::parse`, converts its tree into [`Logic`]
//! (`rules::parsed`), and words a refusal (`rules::parse_fault`).

use crate::ir::Logic;
use crate::rules::fault::{ExprPlace, Part, Phrase, phrase};
use crate::rules::parse_fault::ParseFault;
use crate::rules::parsed::from_parsed;
use crate::rules::session::SessionValues;
use rtemis_r8_parser::ParsedExpr;

/// The tree of the rule text `text`, standing at `place`, with each `@name`
/// replaced by its value in `values`, or the first refusal, worded with the
/// suggestions of its place. The parser refuses before a value is read, so a
/// refusal of a session's value is that of a text whose form is right.
/// `rtemis_r8_parser::parse()` gives the tree with the place of each node.
pub fn parse(
    text: &str,
    place: ExprPlace,
    values: &dyn SessionValues,
) -> Result<Logic, Box<ParseFault>> {
    from_parsed(&tree(text, place)?, place, values)
}

/// The tree of the parser for `text`, standing at `place`, or its refusal with the
/// suggestions of its place.
pub(crate) fn tree(text: &str, place: ExprPlace) -> Result<ParsedExpr, Box<ParseFault>> {
    rtemis_r8_parser::parse(text).map_err(|e| {
        let mut refused = ParseFault::of(&e, place);
        use rtemis_r8_parser::ParseErrorKind as K;
        // Another refusal states its own correction.
        if matches!(e.kind(), K::Unexpected { .. } | K::CharacterUnexpected) {
            let hint = other_spelling(text, e.span().start as usize);
            *refused.fault = refused.fault.hint_of(hint);
        }
        refused
    })
}

/// `(text, at) -> hint`: how r8 writes what stands in `text` at the byte `at`, where
/// the parser stopped, for an operator, a conditional, or a string of Python or SQL;
/// `None` for another text. `not a` stops after the word, at `a`.
fn other_spelling(text: &str, at: usize) -> Option<Phrase> {
    let (before, rest) = text.split_at_checked(at)?;
    let word = |t: &str| t.split(|c: char| !(c.is_alphanumeric() || c == '_')).next() == Some("");
    let starts = |w: &str| rest.strip_prefix(w).is_some_and(word);
    let previous = before
        .trim_end()
        .rsplit(|c: char| !(c.is_alphanumeric() || c == '_'));
    let previous = previous.into_iter().next().unwrap_or_default();
    let write = |code: &'static str| Some(phrase!["write ", Part::Token(code)]);
    if rest.starts_with('\'') {
        Some("write a string in double quotes".into())
    } else if rest.starts_with('*') && before.ends_with('*') {
        write("a ^ b")
    } else if rest.starts_with(',') && before.contains(" in (") {
        write("a in [b, c]")
    } else if starts("and") || starts("AND") {
        write("a && b")
    } else if starts("or") || starts("OR") {
        write("a || b")
    } else if starts("is") || starts("IS") {
        write("is_missing(a)")
    } else if starts("if") {
        write("if b { a } else { c }")
    } else if starts("not") || starts("NOT") {
        write("!(a in b)")
    } else if previous == "not" || previous == "NOT" {
        write("!a")
    } else {
        None
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::{Object, Received};
    use crate::rules::MAX_EXPRESSION_DEPTH;
    use crate::rules::fault::Fault;
    use crate::rules::session::{NoSession, SessionValue};
    use rtemis_r8_parser::SourceSpan;
    use serde_json::json;

    /// The tree of `text` as a rule's, the place of every text of these tests
    /// and of the corpus's `parse` cases.
    fn parse(text: &str) -> Result<Logic, Box<ParseFault>> {
        super::parse(text, ExprPlace::Rule, &NoSession)
    }

    /// An operator or a string as Python or SQL writes it names r8's spelling, and a
    /// field whose name begins as a word of Python does not.
    #[test]
    fn a_spelling_of_another_language_names_that_of_r8() {
        for (text, hint) in [
            ("a and b", Some("`a && b`")),
            ("a > 1 or b", Some("`a || b`")),
            ("not a", Some("`!a`")),
            ("a not in b", Some("`!(a in b)`")),
            ("a is None", Some("`is_missing(a)`")),
            ("a if b else c", Some("`if b { a } else { c }`")),
            ("a ** 2 > 1", Some("`a ^ b`")),
            ("a == 'x'", Some("double quotes")),
            (r#"a in ("x", "y")"#, Some("`a in [b, c]`")),
            ("a android", None),
            ("knot a", None),
            ("a <", None),
        ] {
            let said = parse(text).unwrap_err().to_string();
            match hint {
                Some(h) => assert!(said.contains(h), "{text}: {said}"),
                None => assert!(!said.contains("write"), "{text}: {said}"),
            }
        }
    }

    /// The session of a `parse` case: `input.values`.
    struct CorpusSession<'c>(&'c serde_json::Value);

    impl SessionValues for CorpusSession<'_> {
        fn value(&self, path: &[&str]) -> Option<SessionValue> {
            let (kind, held) = self.0.get(path.join("."))?.as_object()?.iter().next()?;
            Some(match kind.as_str() {
                "constant" => SessionValue::Constant(ir(held.clone())),
                "rule" => SessionValue::Rule(serde_json::from_value(held.clone()).expect("a rule")),
                _ => SessionValue::Other(Received::of(Object::Table)),
            })
        }

        fn names(&self) -> Vec<&str> {
            let held = self.0.as_object();
            held.map_or_else(Vec::new, |m| m.keys().map(String::as_str).collect())
        }
    }

    fn ir(v: serde_json::Value) -> Logic {
        serde_json::from_value(v).expect("a tree")
    }

    fn reads(text: &str, v: serde_json::Value) {
        assert_eq!(parse(text), Ok(ir(v)), "{text}");
    }

    fn refuses(text: &str, code: &str) -> SourceSpan {
        let e = parse(text).expect_err(text);
        assert_eq!(e.code, code, "{text}: {:?}", e.fault);
        assert!(!e.fault.sentence(&crate::problem::Neutral).is_empty());
        e.at
    }

    /// A refusal states what the text must hold and what it holds, then what
    /// to write.
    #[test]
    fn a_refusal_states_the_requirement_and_the_text() {
        for (text, sentence) in [
            (
                "crp >=",
                "the text must go on with a value, such as a name, a number, or a string, \
                 not the end of the text",
            ),
            (
                "(crp",
                "the text must go on with a closing `)`, not the end of the text",
            ),
            (
                "a b",
                "the text must go on with an operator, or end, not `b`",
            ),
            (
                ".5",
                "a number must start with a digit; write `0.5` for `.5`",
            ),
            ("a & b", "`&` must be written `&&`; write `a && b`"),
            (
                "if a { b }",
                "`if` must have an `else` with its last value; \
                 write `rule(b, when = a)` or `if a { b } else { true }`",
            ),
            (
                "a < b < c",
                "a comparison of a comparison must have parentheses; write `a < b && b < c`",
            ),
        ] {
            let e = parse(text).expect_err(text);
            assert_eq!(e.fault.sentence(&crate::problem::Neutral), sentence);
        }
    }

    fn i(n: i32) -> serde_json::Value {
        json!({"$integer": n})
    }

    #[test]
    fn reads_literals_and_paths() {
        reads("1", i(1));
        reads("-1", i(-1));
        reads("- 1", i(-1));
        reads("2147483647", i(2147483647));
        reads("-2147483647", i(-2147483647));
        reads("1.0", json!(1.0));
        reads("1e21", json!(1e21));
        reads("1.5e-3", json!(0.0015));
        reads("true", json!(true));
        reads("missing", json!(null));
        reads(r#""a\n\"\u{e9}""#, json!("a\n\"é"));
        reads("[]", json!([]));
        reads("[1.0, [missing], \"x\"]", json!([1.0, [null], "x"]));
        reads("a.b", json!({"val": ["a", "b"]}));
        reads("`.x`.b", json!({"val": [".x", "b"]}));
        // A name `.` or `.x` reads as written: `.x` in
        // backticks, and `.` in backticks wherever it stands.
        reads("a.`.x`", json!({"val": ["a", ".x"]}));
        reads(".result", json!({"val": [".result"]}));
        reads(".result.b", json!({"val": [".result", "b"]}));
        reads("a.`.result`", json!({"val": ["a", ".result"]}));
        reads("`.`", json!({"val": ["."]}));
        reads("`.`.b", json!({"val": [".", "b"]}));
        reads("a.`.`", json!({"val": ["a", "."]}));
        reads(
            "`Sepal.Length` > 5.0",
            json!({">": [{"val": ["Sepal.Length"]}, 5.0]}),
        );
        reads(
            "`true` == `a\\`b`",
            json!({"===": [{"val": ["true"]}, {"val": ["a`b"]}]}),
        );
    }

    #[test]
    fn a_minus_folds_into_one_number_token_alone() {
        reads("-(1)", json!({"-": [i(1)]}));
        reads("--1", json!({"-": [i(-1)]}));
        reads("-1^2", json!({"-": [{"^": [i(1), i(2)]}]}));
        reads("(-1)^2", json!({"^": [i(-1), i(2)]}));
        reads("a^-1", json!({"^": [{"val": ["a"]}, i(-1)]}));
        reads(
            "a^-1^2",
            json!({"^": [{"val": ["a"]}, {"-": [{"^": [i(1), i(2)]}]}]}),
        );
        reads("a-1", json!({"-": [{"val": ["a"]}, i(1)]}));
        reads("a - -1", json!({"-": [{"val": ["a"]}, i(-1)]}));
        reads("-a", json!({"-": [{"val": ["a"]}]}));
    }

    #[test]
    fn reads_precedence_and_grouping() {
        reads(
            "a + b * c",
            json!({"+": [{"val": ["a"]}, {"*": [{"val": ["b"]}, {"val": ["c"]}]}]}),
        );
        reads(
            "a - b - c",
            json!({"-": [{"-": [{"val": ["a"]}, {"val": ["b"]}]}, {"val": ["c"]}]}),
        );
        reads(
            "a ^ b ^ c",
            json!({"^": [{"val": ["a"]}, {"^": [{"val": ["b"]}, {"val": ["c"]}]}]}),
        );
        reads("!a ^ 2", json!({"!": [{"^": [{"val": ["a"]}, i(2)]}]}));
        reads(
            "a % b",
            json!({"floor_mod": [{"val": ["a"]}, {"val": ["b"]}]}),
        );
        reads("a in [1, 2]", json!({"in": [{"val": ["a"]}, [i(1), i(2)]]}));
        reads(
            "a || b && c",
            json!({"or": [{"val": ["a"]}, {"and": [{"val": ["b"]}, {"val": ["c"]}]}]}),
        );
        reads(
            "a && b && c",
            json!({"and": [{"and": [{"val": ["a"]}, {"val": ["b"]}]}, {"val": ["c"]}]}),
        );
        reads(
            "(a < b) == c",
            json!({"===": [{"<": [{"val": ["a"]}, {"val": ["b"]}]}, {"val": ["c"]}]}),
        );
        reads("a != b", json!({"!==": [{"val": ["a"]}, {"val": ["b"]}]}));
    }

    #[test]
    fn reads_calls() {
        reads(
            "floor_div(a, 2)",
            json!({"floor_div": [{"val": ["a"]}, i(2)]}),
        );
        reads("n()", json!({"n": []}));
        reads("is_nothing(x)", json!({"is_null": [{"val": ["x"]}]}));
        reads(
            "sum(x, skip_missing = true)",
            json!({"sum": [{"na_rm": [{"val": ["x"]}]}]}),
        );
        reads(
            "quantile(x, 0.9, skip_missing = true)",
            json!({"quantile": [{"na_rm": [{"val": ["x"]}, 0.9]}]}),
        );
        reads(
            "abs(x, y)",
            json!({"abs": [{"val": ["x"]}, {"val": ["y"]}]}),
        );
        reads(
            "pkg::f(p = 1, q = a)",
            json!({"call": ["pkg::f", "p", i(1), "q", {"val": ["a"]}]}),
        );
        reads("each()", json!({"each": []}));
        reads(
            r#"each("alpha", "beta", base_type = ["double"], exclude = ["a", "b"])"#,
            json!({"each": ["names", ["alpha", "beta"], "base_type", ["double"], "exclude", ["a", "b"]]}),
        );
        reads("each(names = [])", json!({"each": ["names", []]}));
    }

    /// `and`, `or`, `+`, and `*` of another count of operands than two are
    /// functions, which read as one call of that count; two operands are
    /// infix, and the function of two is refused as a second spelling, with
    /// the infix text as the expected form.
    #[test]
    fn reads_an_operator_of_another_count_than_two_as_a_function() {
        let (a, b, c) = (
            json!({"val": ["a"]}),
            json!({"val": ["b"]}),
            json!({"val": ["c"]}),
        );
        reads("and(a, b, c)", json!({"and": [a, b, c]}));
        reads("or(a)", json!({"or": [a]}));
        reads("and()", json!({"and": []}));
        reads("add(a, b, c)", json!({"+": [a, b, c]}));
        reads("mul(a, b, c, 2)", json!({"*": [a, b, c, i(2)]}));
        reads("add(a)", json!({"+": [a]}));
        reads(
            "!and(a, b, c) || d",
            json!({"or": [{"!": [{"and": [a, b, c]}]}, {"val": ["d"]}]}),
        );
        for (t, infix) in [
            ("and(a, b)", "a && b"),
            ("or(a, b)", "a || b"),
            ("add(a, b)", "a + b"),
            ("mul(a, 2)", "a * 2"),
        ] {
            assert_eq!(
                refuses(t, "rule_syntax"),
                SourceSpan {
                    start: 0,
                    end: t.len() as u32
                }
            );
            let e = parse(t).expect_err(t);
            let sentence = e.fault.sentence(&crate::problem::Neutral);
            assert!(sentence.contains(infix), "{t}: {sentence}");
        }
        for e in [
            json!({"and": [a, b, c]}),
            json!({"or": [a]}),
            json!({"+": [a, b, c]}),
            json!({"*": [a, {"+": [b, c, a]}, c]}),
            json!({"+": [{"and": [a, b, c]}, a]}),
        ] {
            let e = ir(e);
            let written = crate::rules::text::text(&e);
            assert_eq!(parse(&written), Ok(e), "{written}");
        }
    }

    #[test]
    fn reads_if_flat_nested_and_bare() {
        let v = |s: &str| json!({"val": [s]});
        let (a, b, c, d, e) = (v("a"), v("b"), v("c"), v("d"), v("e"));
        reads("if a { b } else { c }", json!({"if": [a, b, c]}));
        reads(
            "if a { b } else if c { d } else { e }",
            json!({"if": [a, b, c, d, e]}),
        );
        reads(
            "if a { b } else { if c { d } else { e } }",
            json!({"if": [a, b, {"if": [c, d, e]}]}),
        );
        reads(
            "1 + (if a { b } else { c })",
            json!({"+": [i(1), {"if": [a, b, c]}]}),
        );
        reads(
            "max(if a { b } else { c }, 1)",
            json!({"max": [{"if": [a, b, c]}, i(1)]}),
        );
    }

    #[test]
    fn whitespace_and_redundant_parentheses_read_to_one_tree() {
        let one = parse("a+b*c").expect("a tree");
        for t in ["a + b * c", " a\n+\tb * (c) ", "(a + (b * c))"] {
            assert_eq!(parse(t).expect("a tree"), one, "{t}");
        }
    }

    #[test]
    fn refuses_each_second_spelling_and_malformed_text() {
        for t in [
            "01",
            "+1",
            "a &&",
            "(a",
            "[1,]",
            "f(1,)",
            "`a`",
            "`.result`",
            "TRUE",
            "_a",
            "a.",
            "if a { b } else { c } + 1",
            "1 + if a { b } else { c }",
            "each(\"a\", base_type = 1)",
            "each(exclude = [\"a\"], base_type = [\"b\"])",
            "each(base_type = [\"b\"], \"a\")",
            "null",
            "nothing",
            "sum(x, y = 1)",
            "pkg::f(1)",
        ] {
            let e = parse(t).expect_err(t);
            let code = e.code;
            assert!(!e.fault.sentence(&crate::problem::Neutral).is_empty());
            assert!(["rule_syntax", "rule_call"].contains(&code), "{t}: {code}");
        }
        assert_eq!(
            refuses("a + )", "rule_syntax"),
            SourceSpan { start: 4, end: 5 }
        );
        assert_eq!(
            refuses("a b", "rule_syntax"),
            SourceSpan { start: 2, end: 3 }
        );
    }

    #[test]
    fn refuses_numbers_out_of_range_and_signed_zeros() {
        for t in [
            "2147483648",
            "-2147483648",
            "99999999999999999999",
            "1e400",
            "-0",
            "-0.0",
        ] {
            refuses(t, "rule_number");
        }
    }

    #[test]
    fn refuses_with_the_codes_of_the_dialect() {
        assert_eq!(
            refuses("a < b < c", "rule_comparison_chained"),
            SourceSpan { start: 6, end: 7 }
        );
        refuses("a == b <= c", "rule_comparison_chained");
        assert_eq!(
            refuses("val(x) > 1", "val_in_text"),
            SourceSpan { start: 0, end: 3 }
        );
        assert_eq!(
            refuses("cost < sums(x)", "unknown_rule_function"),
            SourceSpan { start: 7, end: 11 }
        );
        refuses("if a { b }", "rule_if_without_else");
        refuses("if a { b } else if c { d }", "rule_if_without_else");
        refuses("sum(x, skip_missing = false)", "rule_na_rm");
        refuses("sum(x, skip_missing = 1)", "rule_na_rm");
        refuses(
            "sum(x, skip_missing = true, skip_missing = true)",
            "rule_na_rm",
        );
        refuses("sum(skip_missing = true, x)", "rule_na_rm");
        refuses("abs(x, skip_missing = true)", "rule_na_rm");
        refuses("skip_missing(x)", "rule_na_rm");
        refuses("na_rm(x)", "rule_na_rm");
        refuses("sum(x, na_rm = true)", "rule_na_rm");
        refuses("na_count(x)", "unknown_rule_function");
        refuses("my_pkg::f(`p q` = 1)", "rule_syntax");
    }

    /// An ungrouped `!x` as the left operand of arithmetic, a comparison, or
    /// `in` is refused; elsewhere `!` binds tighter than every binary
    /// operator but `^`.
    #[test]
    fn refuses_an_ungrouped_negation_before_a_looser_operator() {
        assert_eq!(
            refuses("!a == b", "rule_negation_ambiguous"),
            SourceSpan { start: 0, end: 5 }
        );
        for t in [
            "!a < 1",
            "!a in [1, 2]",
            "!a + b",
            "!a - b",
            "!a * b",
            "!a / b",
            "!a % b",
            "!a ^ 2 == b",
            "!(a) == b",
            "a == !b + c",
            "a && !b <= c",
        ] {
            refuses(t, "rule_negation_ambiguous");
        }
        let e = parse("!a == b").expect_err("ambiguous");
        let sentence = e.fault.sentence(&crate::problem::Neutral);
        assert!(sentence.contains("!(a == b)"), "{sentence}");
        assert!(sentence.contains("(!a) == b"), "{sentence}");
        let a = || json!({"val": ["a"]});
        let b = || json!({"val": ["b"]});
        reads("!a && b", json!({"and": [{"!": [a()]}, b()]}));
        reads("!a || b", json!({"or": [{"!": [a()]}, b()]}));
        reads("a == !b", json!({"===": [a(), {"!": [b()]}]}));
        reads("(!a) == b", json!({"===": [{"!": [a()]}, b()]}));
        reads("!(a == b)", json!({"!": [{"===": [a(), b()]}]}));
        reads(
            "a * !b + c",
            json!({"+": [{"*": [a(), {"!": [b()]}]}, {"val": ["c"]}]}),
        );
        reads("-!a == b", json!({"===": [{"-": [{"!": [a()]}]}, b()]}));
        reads("!!a", json!({"!": [{"!": [a()]}]}));
    }

    /// The writer groups `!` so that the parser reads its text back to the
    /// same tree.
    #[test]
    fn the_written_negation_reads_back() {
        for t in [
            "(!a) == b",
            "!(a == b)",
            "(!a) + b",
            "!(a + b)",
            "!a && b",
            "!!a",
            "!a ^ 2",
            "-!a == b",
        ] {
            let tree = parse(t).expect(t);
            let written = crate::rules::text::text(&tree);
            let again = parse(&written);
            assert_eq!(again, Ok(tree), "{t} is written {written}");
        }
        let tree = |t| parse(t).expect(t);
        assert_eq!(crate::rules::text::text(&tree("(!a) == b")), "(!a) == b");
        assert_eq!(crate::rules::text::text(&tree("!(a == b)")), "!(a == b)");
    }

    #[test]
    fn the_unknown_function_names_the_nearest() {
        let e = parse("sums(x)").expect_err("unknown");
        assert!(
            matches!(&*e.fault, Fault::Unknown { nearest: Some(n), .. } if n == "sum"),
            "{:?}",
            e.fault
        );
    }

    /// The refusal of a word of another language, of a function by its key in
    /// the IR, and of a list without brackets names r8's own form, which
    /// parses.
    #[test]
    fn a_word_of_another_language_suggests_the_word_of_r8() {
        for (text, sentence, corrected) in [
            (
                "if a { null } else { b }",
                "`null` must be written `missing`; write `missing` for the value, `is_missing(x)` to test whether `x` is missing, \
                 or a column of that name in backticks",
                "if a { missing } else { b }",
            ),
            (
                "if a { nothing } else { b }",
                "an expression must give a value or `missing`, not `nothing`; write `missing` for a value that is not known; to test whether a field was left out, write `is_nothing()` around its name, such as `is_nothing(note)`",
                "if is_nothing(a) { missing } else { b }",
            ),
            (
                "is_na(x)",
                "`is_na()` must be written `is_missing()`; write `is_missing(x)`",
                "is_missing(x)",
            ),
            (
                "is_null(x)",
                "`is_null()` must be written `is_nothing()`; write `is_nothing(x)`",
                "is_nothing(x)",
            ),
            (
                "each(base_type = a)",
                "`base_type` of `each()` must be a string or a list of strings, not `a`; write `\"a\"`",
                "each(base_type = \"a\")",
            ),
            (
                "each(names = [\"a\"])",
                "the names of `each()` must be given by position, without `names =`; write `each(a)`",
                "each(a)",
            ),
        ] {
            let e = parse(text).expect_err(text);
            assert_eq!(e.fault.sentence(&crate::problem::Neutral), sentence);
            assert!(parse(corrected).is_ok(), "{corrected}");
        }
    }

    /// `each(crp)` and `each("crp")` are one expression, with one hash, that reads no cell
    /// of `crp`, and r8's text writes it bare.
    #[test]
    fn a_bare_name_of_each_is_the_string_of_the_name() {
        use crate::identity::{Form, Strip};
        let hashed = |e: &Logic| {
            let mut form = Form::new(b"test", Strip::Declaration);
            form.logic(e);
            form.into_bytes()
        };
        for (bare, quoted) in [
            ("each(crp)", r#"each("crp")"#),
            (
                "mean(each(crp, `n beds`, exclude = age))",
                r#"mean(each("crp", "n beds", exclude = "age"))"#,
            ),
            (
                "each(exclude = [crp, age])",
                r#"each(exclude = ["crp", "age"])"#,
            ),
        ] {
            let e = parse(bare).expect(bare);
            assert_eq!(e, parse(quoted).expect(quoted));
            assert_eq!(hashed(&e), hashed(&parse(quoted).expect(quoted)));
            assert!(crate::rules::reads(&e).is_empty(), "{bare}");
            assert_eq!(crate::rules::text::text(&e), bare);
        }
        for text in ["each(labs.crp)", "each(.x)", "each(crp + 1)"] {
            refuses(text, "rule_syntax");
        }
    }

    #[test]
    fn a_false_skip_missing_suggests_the_aggregate_without_it() {
        let e = parse("sum(x, skip_missing = false)").expect_err("false");
        let hint = e.fault.hint_text(&crate::problem::Neutral).expect("a hint");
        assert!(hint.contains("sum(x)"), "{hint}");
    }

    /// The words of R and of the IR are refused with the call in r8's words, which
    /// gives the tree that the corpus holds for R's.
    #[test]
    fn a_word_of_r_is_refused_with_the_call_in_r8_s_words() {
        for (text, headline, written) in [
            (
                "sum(x, na_rm = true, y)",
                "`na_rm` must be written `skip_missing`",
                "sum(x, y, skip_missing = true)",
            ),
            (
                "sum(x, na_rm = false)",
                "`na_rm` must be written `skip_missing`",
                "sum(x)",
            ),
            (
                "na_count(x) == 0",
                "`na_count()` must be written `n_missing()`",
                "n_missing(x)",
            ),
        ] {
            let e = parse(text).expect_err(text);
            let s = &crate::problem::R8Syntax;
            let sentence = e.fault.sentence(s);
            assert!(sentence.starts_with(headline), "{sentence}");
            let hint = e.fault.hint_text(s).expect("a hint");
            assert_eq!(hint, format!("write `{written}`"));
            assert!(parse(written).is_ok());
        }
    }

    #[test]
    fn a_call_is_one_level_of_the_depth() {
        let nested = |n: usize| format!("{}x{}", "abs(".repeat(n), ")".repeat(n));
        assert!(parse(&nested(MAX_EXPRESSION_DEPTH as usize - 1)).is_ok());
        refuses(&nested(MAX_EXPRESSION_DEPTH as usize), "too_deep");
    }

    #[test]
    fn the_depth_is_the_declaration_s_bound() {
        let nested = |n: usize| format!("{}x{}", "[".repeat(n), "]".repeat(n));
        assert!(parse(&nested(MAX_EXPRESSION_DEPTH as usize - 1)).is_ok());
        refuses(&nested(MAX_EXPRESSION_DEPTH as usize), "too_deep");
        let chain = |n: usize| vec!["x == 1"; n].join(" || ");
        assert!(parse(&chain(MAX_EXPRESSION_DEPTH as usize - 2)).is_ok());
        refuses(&chain(MAX_EXPRESSION_DEPTH as usize), "too_deep");
        refuses(
            &format!("{}x{}", "(".repeat(100_000), ")".repeat(100_000)),
            "too_deep",
        );
        refuses(&vec!["x"; 100_000].join(" + "), "too_deep");
    }

    #[test]
    fn an_if_in_a_branch_counts_its_depth_and_its_recursion() {
        let nested = |n: usize| format!("{}x{}", "if a { ".repeat(n), " } else { 0 }".repeat(n));
        let n = MAX_EXPRESSION_DEPTH as usize - 1;
        assert!(parse(&nested(n)).is_ok());
        refuses(&nested(n + 1), "too_deep");
        refuses(&nested(100_000), "too_deep");
    }

    #[test]
    fn the_depth_matches_the_declaration_s_check() {
        let check = |l: &Logic, levels: u32| -> bool {
            fn fits(l: &Logic, levels: u32) -> bool {
                let Some(inner) = levels.checked_sub(1) else {
                    return false;
                };
                match l {
                    Logic::Array(a) | Logic::Call { args: a, .. } => {
                        a.iter().all(|x| fits(x, inner))
                    }
                    _ => true,
                }
            }
            fits(l, levels)
        };
        // `n` arrays around a path are `n + 1` levels.
        let deepest = MAX_EXPRESSION_DEPTH as usize - 1;
        for n in [1, 2, 30, deepest - 1, deepest] {
            let t = format!("{}x{}", "[".repeat(n), "]".repeat(n));
            let l = parse(&t).expect("fits");
            assert!(check(&l, MAX_EXPRESSION_DEPTH), "{n}");
        }
    }

    /// The corpus's cases of r8's text (`conformance/parse/`), which this
    /// runner of `conformance/hosts.json` runs: each text reads to the case's
    /// tree, compared as the typed IR, or is refused with the case's code at
    /// its bytes, and the report of each case goes to
    /// `target/conformance/rtemis-r8-rules/report.jsonl`. And each
    /// host-neutral text of the corpus's `text` cases reads back to the case's
    /// tree.
    #[test]
    fn the_corpus_reads_in_r8s_text() {
        use serde_json::Value;
        use std::path::Path;
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../../conformance");
        let read = |p: &Path| -> Value {
            let text =
                std::fs::read_to_string(p).unwrap_or_else(|e| panic!("{}: {e}", p.display()));
            serde_json::from_str(&text).unwrap_or_else(|e| panic!("{}: {e}", p.display()))
        };
        let hosts = read(&root.join("hosts.json"));
        let runner = &hosts["hosts"]["rust"]["runners"]["rtemis-r8-rules"];
        assert_eq!(runner["path"], "rust/crates/rtemis-r8/src/rules/parse.rs");
        assert_eq!(runner["runs"], json!(["parse"]));
        let suites = |dir: &str| -> Vec<(String, Value)> {
            let mut files: Vec<_> = std::fs::read_dir(root.join(dir))
                .unwrap_or_else(|e| panic!("conformance/{dir}: {e}"))
                .map(|f| f.expect("an entry").path())
                .filter(|p| p.extension().is_some_and(|x| x == "json"))
                .collect();
            files.sort();
            files
                .iter()
                .map(|p| {
                    (
                        p.file_name().unwrap().to_string_lossy().into_owned(),
                        read(p),
                    )
                })
                .collect()
        };
        let mut failures = Vec::new();
        let mut report = Vec::new();
        let mut n = 0;
        for (file, suite) in suites("parse") {
            for case in suite["cases"].as_array().expect("cases") {
                let id = format!("parse/{file} {}", case["id"].as_str().unwrap_or("?"));
                assert_eq!(case["op"], "parse", "{id}");
                let text = case["input"]["text"].as_str().expect("`input.text`");
                let expect = &case["expect"];
                let got = super::parse(
                    text,
                    ExprPlace::Rule,
                    &CorpusSession(&case["input"]["values"]),
                );
                let read = |key: &str| {
                    let text = expect.get(key)?.as_str().expect("a text");
                    Some(parse(text).unwrap_or_else(|e| panic!("{id}: {text}: {}", e.code)))
                };
                if let (Some(same), Ok(p)) = (read("same"), &got) {
                    let digest = |l: &Logic| {
                        let rule = json!({"invariant": true});
                        let mut rule: crate::ir::RuleDef =
                            serde_json::from_value(rule).expect("a rule");
                        rule.invariant = l.clone();
                        rule.when = Some(l.clone());
                        crate::identity::rule_digest(&rule)
                    };
                    assert_eq!((p, digest(p)), (&same, digest(&same)), "{id}");
                }
                read("instead");
                let verdict = match (&got, expect.get("ir")) {
                    (Ok(p), Some(want)) => {
                        (p != &ir(want.clone())).then(|| format!("reads as {:?}", p))
                    }
                    (Err(e), None) => {
                        let at = json!([e.at.start, e.at.end]);
                        (e.code != expect["code"] || at != expect["at"])
                            .then(|| format!("refused as {} at {at}", e.code))
                    }
                    (Ok(p), None) => Some(format!("reads as {:?}", p)),
                    (Err(e), Some(_)) => Some(format!("refused as {} at {:?}", e.code, e.at)),
                };
                let mut line = json!({"suite": format!("parse/{file}"), "id": case["id"], "op": "parse", "status": "passed"});
                if let Some(v) = verdict {
                    line["status"] = json!("failed");
                    line["reason"] = json!(v);
                    failures.push(format!("{id}: {v}, expected {expect}"));
                }
                report.push(line.to_string());
                n += 1;
            }
        }
        for (file, suite) in suites("text") {
            for case in suite["cases"].as_array().expect("cases") {
                let id = format!("text/{file} {}", case["id"].as_str().unwrap_or("?"));
                let text = case["expect"]["text"].as_str().expect("`expect.text`");
                let want = ir(case["input"].clone());
                match parse(text) {
                    Ok(p) if p == want => {}
                    Ok(p) => failures.push(format!("{id}: {text} reads as {:?}", p)),
                    Err(e) => failures.push(format!("{id}: {text} is refused as {}", e.code)),
                }
                n += 1;
            }
        }
        let out = root.join("../target/conformance/rtemis-r8-rules");
        std::fs::create_dir_all(&out).expect("the report's directory");
        std::fs::write(out.join("report.jsonl"), report.join("\n") + "\n").expect("the report");
        assert!(failures.is_empty(), "{failures:#?}");
        assert!(n > 90, "{n} cases");
    }

    /// Each rule that a `#[derive(R8)]` of the workspace writes in r8's text
    /// reads as the JSONLogic that the attribute held before, so that the
    /// declarations, and their hashes, keep their IR: the tests, the test
    /// packages, the benchmark, and the derive's documentation.
    #[test]
    fn the_rules_of_the_derives_read_as_their_jsonlogic() {
        let v = |n: &str| json!({"val": [n]});
        let cases = [
            (
                "kernel.gamma <= 10.0",
                json!({"<=": [{"val": ["kernel", "gamma"]}, 10.0]}),
            ),
            ("cost <= 100.0", json!({"<=": [v("cost"), 100.0]})),
            (
                r#"is_variant(kernel, "Rbf")"#,
                json!({"is_variant": [v("kernel"), "Rbf"]}),
            ),
            ("abs(x) < 10.0", json!({"<": [{"abs": [v("x")]}, 10]})),
            (
                "sqrt(exp(log(pmax(x, 1.0)))) < 10.0",
                json!({"<": [{"sqrt": [{"exp": [{"log": [{"pmax": [v("x"), 1]}]}]}]}, 10]}),
            ),
            (
                "pmin(x, 1.0) < 2.0",
                json!({"<": [{"pmin": [v("x"), 1]}, 2]}),
            ),
            ("!is_missing(x)", json!({"!": [{"is_na": [v("x")]}]})),
            ("n_chars(s) < 10.0", json!({"<": [{"nchar": [v("s")]}, 10]})),
            (
                "mean(v) < sum(v)",
                json!({"<": [{"mean": [v("v")]}, {"sum": [v("v")]}]}),
            ),
            ("n < 10", json!({"<": [v("n"), i(10)]})),
            ("x < 10.0", json!({"<": [v("x"), 10]})),
            ("lo <= hi", json!({"<=": [v("lo"), v("hi")]})),
            (r#"label != """#, json!({"!==": [v("label"), ""]})),
            (
                "early_stopping_rounds < n_trees",
                json!({"<": [v("early_stopping_rounds"), v("n_trees")]}),
            ),
            (
                "!is_nothing(early_stopping_rounds)",
                json!({"!": [{"is_null": [v("early_stopping_rounds")]}]}),
            ),
            (
                r#"(objective == "multiclass") == !is_nothing(num_class)"#,
                json!({"===": [
                    {"===": [v("objective"), "multiclass"]},
                    {"!": [{"is_null": [v("num_class")]}]}
                ]}),
            ),
            ("seed < count", json!({"<": [v("seed"), v("count")]})),
            (
                "!is_nothing(seed)",
                json!({"!": [{"is_null": [v("seed")]}]}),
            ),
            (
                "length(weights) == length(index)",
                json!({"===": [{"length": [v("weights")]}, {"length": [v("index")]}]}),
            ),
            ("x >= y", json!({">=": [v("x"), v("y")]})),
        ];
        for (text, jsonlogic) in cases {
            let read = Logic::from_value(&jsonlogic).expect("the JSONLogic of the attribute");
            assert_eq!(parse(text), Ok(read), "{text}");
        }
    }
}
