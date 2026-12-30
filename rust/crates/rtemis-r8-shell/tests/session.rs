//! A session runs statements, holds their values, and refuses what it does not
//! run.

use std::sync::Arc;

use rtemis_r8::diagnostic::catalog::{SHELL_ENTRIES, of_code};
use rtemis_r8::diagnostic::{Kind, Severity};
use rtemis_r8::ir::{ColumnDef, FieldDef, FieldType, TableDef, TypeDef};
use rtemis_r8::metadata::{ColumnKind, TableMetadata};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::r8d::describe;
use rtemis_r8::registry::Registry;
use rtemis_r8::table::owned::{ConvertOptions, OwnedColumn, OwnedView, Settings, Table};
use rtemis_r8_lang::SourceSpan;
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
        ("a = -3\na", "a: -3\n-3\n"),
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
        ("metadata {title: \"Labs\"}\nx = 1\nx", "x: 1\n1\n"),
    ] {
        assert_eq!(printed(text), expected, "{text}");
    }
}

/// A rule holds the value that the session holds where the rule is read.
#[test]
fn a_rule_holds_the_values_of_the_session() {
    let out = printed("low = 18\nrule(age >= @low)");
    assert!(out.ends_with("\nrule(age >= 18)\n"), "{out}");
}

#[test]
fn a_list_takes_the_session_s_constants() {
    let out = printed("low = 1\n[low, 2, low]");
    assert!(out.ends_with("\n[1, 2, 1]\n"), "{out}");
}

/// A sink takes a value as a value and the line of a binding as a record, each
/// with the place of its statement.
#[test]
fn a_sink_takes_typed_outputs() {
    let mut out = Transcript::default();
    let mut session = Session::new();
    let text = "a = true\na";
    session.run(text, &mut out).expect("a session");
    let [(Output::Binding(m), first), (Output::Value(v), second)] = &out.outputs[..] else {
        panic!("{out:?}");
    };
    let at = |s: &SourceSpan| &text[s.start as usize..s.end as usize];
    assert_eq!((at(first), at(second)), ("a = true", "a"));
    assert_eq!((&*m.code, m.severity), ("value_bound", Severity::Info));
    assert_eq!(Some(v.text()), session.get("a").map(Value::text));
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
        "rule(crp > @cutof)",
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
        "x = 1 + @cutoff * 2",
        "statement_unsupported",
        "@cutoff",
        "`@cutoff` must be written without `@`, which marks a saved value among the columns of a table.",
    ),
    (
        "cutof * 2",
        "session_value_unknown",
        "cutof",
        "`cutof` must name a value that the session holds.",
    ),
    (
        "2 * n()",
        "rule_aggregate",
        "2 * n()",
        "`n()` must read the rows of a table.",
    ),
    (
        "\"a\" * 2",
        "rule_type",
        "\"a\" * 2",
        "`\"a\"` must be a number, not a string.",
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
        "`nothing` must be the value of a function's argument, which leaves the argument out.",
    ),
    (
        "namespace trial",
        "statement_unsupported",
        "namespace trial",
        "`namespace` must be left out, since this version of r8 cannot run it yet.",
    ),
    (
        "struct Visit { day: integer }",
        "statement_unsupported",
        "Visit",
        "The struct `Visit` must be left out, since r8 cannot make a value of a struct yet.",
    ),
    (
        "enum Kernel { Linear }",
        "statement_unsupported",
        "Kernel",
        "The enum `Kernel` must be left out, since r8 cannot make a value of an enum yet.",
    ),
    (
        "type Dose = double(min = 0)",
        "statement_unsupported",
        "Dose",
        "The type `Dose` must be left out, since r8 cannot use a declared type yet.",
    ),
    (
        "kernel = Kernel::Linear",
        "statement_unsupported",
        "Kernel::Linear",
        "`Kernel::Linear` must be left out, since r8 cannot make a value of an enum yet.",
    ),
    (
        "assert { length([1, 2]) }",
        "argument_form",
        "length([1, 2])",
        "The condition `length([1, 2])` must be `true` or `false`, not `2`.",
    ),
    (
        "assert cutoff { crp > 1 }",
        "argument_form",
        "cutoff",
        "`cutoff` must be a table, not `10`.",
    ),
    (
        "assert { cutoff > 20 }",
        "assertion_failed",
        "cutoff > 20",
        "",
    ),
    (
        "open table Visits { day: integer }",
        "statement_unsupported",
        "Visits",
        "The table `Visits` must be left out, since r8 cannot check a table against a declared \
         type yet.",
    ),
    (
        "cutoff |> head(5)",
        "function_unknown",
        "head",
        "The shell has no function `head`.",
    ),
    (
        "cutoff |> filter(crp > 1)",
        "argument_form",
        "cutoff",
        "The value before `|>` must be a table, not `10`.",
    ),
    ("cutoff |> filter()", "call_argument_missing", "filter", ""),
    (
        "cutoff |> filter([1])",
        "argument_form",
        "[1]",
        "`rule` must be a condition on the columns.",
    ),
    (
        "cutoff |> set([1])",
        "argument_form",
        "[1]",
        "`values` must be names and calculations in braces.",
    ),
    // A function that no calculation has is named, at its place.
    (
        "cutoff |> set({a: summ(crp)})",
        "unknown_rule_function",
        "summ",
        "",
    ),
    (
        "cutoff |> set({a: 1}, round_to_microsecond = true)",
        "statement_unsupported",
        "true",
        "`round_to_microsecond` must be left out, since this version of r8 does not read it.",
    ),
    (
        "cutoff |> filter(crp > 1, x = cutoff)",
        "argument_repeated",
        "x = cutoff",
        "The argument `x` must be given once, by its place or by its name.",
    ),
    (
        "cutoff |> sort([crp], desc = [\"crp\"])",
        "call_arguments_unmatched",
        "desc = [\"crp\"]",
        "",
    ),
    (
        "cutoff |> sort([crp], n_threads = 0)",
        "value_problems_argument",
        "0",
        "",
    ),
    (
        "cutoff |> join(cutoff, how = \"lefty\")",
        "value_problems_argument",
        "\"lefty\"",
        "",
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
        assert_eq!(&text[at], *marked, "{text}");
        // The core words the refusals of its own checks.
        if !sentence.is_empty() {
            assert_eq!(failure.error.headline, *sentence, "{text}");
            assert_eq!(failure.error.kind, Kind::Syntax, "{text}");
        }
        let detail = failure.error.detail.as_deref();
        assert!(detail.is_some_and(|d| d.contains('^')), "{text}");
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

/// A calculation prints its value, a name holds it, and a list takes it.
#[test]
fn a_calculation_gives_a_value() {
    for (text, expected) in [
        ("1 + 1", "2\n"),
        ("cutoff = 10\nx = cutoff * 2\nx", "cutoff: 10\nx: 20\n20\n"),
        ("a = 1\n[a + 1, 7 / 2, 4 / 2]", "a: 1\n[2.0, 3.5, 2.0]\n"),
        ("missing + 1", "missing\n"),
        ("x = missing + 1\nx", "x: missing\nmissing\n"),
        ("[1 + missing, 2.5]", "[missing, 2.5]\n"),
        ("x = 1 > 0 && missing", "x: missing\n"),
        ("[1, 2] * 2", "[2, 4]\n"),
        ("2 * mean([1, 2])", "3.0\n"),
        ("length([1, 2])", "2\n"),
        (
            "x = 1e308 * 10\n[x, -4 / 0, 1]",
            "x: Inf\n[Inf, -Inf, 1.0]\n",
        ),
        ("(1 + 1) in [1, 2]", "true\n"),
    ] {
        assert_eq!(printed(text), expected, "{text}");
    }
}

/// `NaN` is held and printed, with the message of the calculation that gives it. A call that
/// reads columns refuses it by its name.
#[test]
fn a_name_holds_nan_and_an_infinite_value() {
    let mut session = Session::new();
    let files = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files");
    let setup = format!(
        "labs = read_table({:?})\nx = 4 / 0\ny = 0 / 0",
        format!("{files}/labs.csv")
    );
    let (out, ran) = run(&mut session, &setup);
    ran.expect("the values");
    assert!(out.contains("x: Inf\n"), "{out}");
    let told = "`0 / 0` is NaN: division of 0 by 0.";
    assert!(out.contains(told) && out.ends_with("y: NaN\n"), "{out}");
    let (out, ran) = run(&mut session, "x - x");
    ran.expect("a value");
    let told =
        "`x - x` is NaN: a calculation with an infinite value that has no result (`x` is Inf).";
    assert!(out.contains(told), "{out}");
    for (text, given) in [
        ("filter(crp < @x)", "Inf"),
        ("filter(crp < @y)", "NaN"),
        ("set({z: crp * @x})", "Inf"),
    ] {
        let refused = run(&mut session, &format!("labs |> {text}")).1;
        let error = refused.expect_err(text).error;
        let name = if given == "Inf" { "@x" } else { "@y" };
        assert_eq!(error.code, "session_value_not_constant");
        assert!(
            error.headline.contains(name) && error.headline.contains(given),
            "{}",
            error.headline
        );
    }
}

/// Every name that lacks its mark gets one in the suggestion.
#[test]
fn a_refused_calculation_says_what_to_write() {
    for (text, shown) in [
        (
            "x = @cutoff * (2 + cutoff - @cutoff)",
            "write `x = cutoff * (2 + cutoff - cutoff)`",
        ),
        ("@cutoff / 0", "write `cutoff / 0`"),
        (
            "parse_date(\"May\")",
            "`parse_date()` must be given a string that holds a date, such as \"2026-01-31\", or a date in the form that its argument `date_format` states, not \"May\".",
        ),
        (
            "2147483647 + 1",
            "write a number with a point, such as `2.0`",
        ),
        (
            "x = []",
            "`x` must be an array with at least one value that is not missing",
        ),
        (
            "mean(2)",
            "`2` must be an array for `mean()`, not one value.",
        ),
        (
            "n()",
            "count the rows of a table with `n()` in `summarize()`",
        ),
        ("[1, 2] > 1", "write `any([1, 2], .x > 1)`"),
        ("any([1, 2] > 1)", "write `any([1, 2], .x > 1)`"),
    ] {
        let mut session = Session::new();
        run(&mut session, "cutoff = 10").1.expect("a binding");
        let found = message_text(&run(&mut session, text).1.expect_err(text).error);
        assert!(found.contains(shown), "{text}: {found}");
    }
}

/// Each argument that takes a list of names, and the list that the refusal
/// suggests.
#[test]
fn a_refused_list_of_names_is_written_as_one() {
    for (text, suggestion) in [
        (
            "sort([mean_crp], descending = true)",
            "descending = mean_crp",
        ),
        ("sort([a, b], descending = true)", "descending = crp"),
        ("sort(1)", "by = site"),
    ] {
        let mut session = Session::new();
        run(&mut session, "labs = 0\nkeys = [\"a\"]")
            .1
            .expect("a session");
        let ran = run(&mut session, &format!("labs |> {text}")).1;
        let shown = message_text(&ran.expect_err(text).error);
        assert!(
            shown.contains("must be a name of a column or a list of names"),
            "{shown}"
        );
        assert!(
            shown.contains(&format!("Suggestion: write it as in `{suggestion}`")),
            "{shown}"
        );
    }
}

/// An argument given twice is answered by the call that gives it once.
#[test]
fn a_refusal_shows_each_call_that_may_be_meant() {
    for (text, suggestion) in [
        ("labs |> sort(keys, by = [a])", "write `sort(keys)`"),
        (
            "labs |> filter(x = keys, rule = crp > 1)",
            "write `filter(rule = crp > 1)`",
        ),
    ] {
        let mut session = Session::new();
        run(&mut session, "labs = 0\nkeys = [\"a\"]")
            .1
            .expect("a session");
        let ran = run(&mut session, text).1;
        let shown = message_text(&ran.expect_err(text).error);
        assert!(
            shown.ends_with(&format!("Suggestion: {suggestion}")),
            "{shown}"
        );
    }
}

/// A name of no function is answered by the line with the function near it, then
/// with the one that shares a word, by those that do, or by all.
#[test]
fn an_unknown_function_names_those_that_the_shell_has() {
    for (text, suggestion) in [
        ("filtr(1)", "write `filter`"),
        (
            "labs = 0\nfiltr(labs, a > 1)",
            "Suggestion: filter(labs, a > 1)",
        ),
        (
            "x = load_table(\"a.csv\")",
            "Suggestion: x = read_table(\"a.csv\")",
        ),
        ("read_csv(\"a.csv\", sep = 1)", "write `read_table`"),
        ("stats::filter(1)", "write `filter`"),
        ("labs = 0\nfiler(labs, a > 1)", "filter(labs, a > 1)"),
        ("labs = 0\nlabs |> filer(a > 1)", "filter(a > 1)"),
        ("flie(\"s1.bam\")", "Suggestion: File(\"s1.bam\")"),
        ("directry(\"runs\")", "Suggestion: Directory(\"runs\")"),
        (
            "labs = 0\n[filtr(labs, a > 1),\n2]",
            "write `filter(labs, a > 1)`",
        ),
        (
            "labs = 0\nlabs |> dropna()",
            "write one of `Directory`, `File`, `calcs`, `deduplicate`, `distribution`, `draw_bar`, `draw_boxplot`, `draw_density`, `draw_heatmap`, `draw_histogram`, `draw_line`, `draw_scatter`, `draw_survival`, `draw_violin`, `drop`,",
        ),
        (
            "frame(1)",
            "write one of `Directory`, `File`, `calcs`, `deduplicate`, `distribution`, `draw_bar`, `draw_boxplot`, `draw_density`, `draw_heatmap`, `draw_histogram`, `draw_line`, `draw_scatter`, `draw_survival`, `draw_violin`, `drop`, `filter`, `format_shell`, `inspect`,",
        ),
        (
            "stats::scaled(1)",
            "write one of `Directory`, `File`, `calcs`, `deduplicate`, `distribution`, `draw_bar`, `draw_boxplot`, `draw_density`, `draw_heatmap`, `draw_histogram`, `draw_line`, `draw_scatter`, `draw_survival`, `draw_violin`, `drop`, `filter`, `format_shell`, `inspect`,",
        ),
    ] {
        let ran = run(&mut Session::new(), text).1;
        let shown = message_text(&ran.expect_err(text).error);
        assert!(shown.contains(suggestion), "{shown}");
    }
}

/// A file with a descriptor beside it gives the table that it describes, which the read
/// states; the cells alone, an option of the cells, and a file that changed are told
/// apart.
#[test]
fn a_file_with_a_descriptor_gives_its_table() {
    let file = std::env::temp_dir().join(format!("r8-described-{}.csv", std::process::id()));
    let beside = file.with_extension("csv.r8h");
    let path = file.to_str().expect("a path").replace('\\', "/");
    std::fs::write(&file, "x\n1\n").expect("a file");
    let mut session = Session::new();
    run(&mut session, &format!("t = read_table(\"{path}\")"))
        .1
        .expect("a table");
    let Some(Value::Table(t)) = session.get("t") else {
        panic!("a table")
    };
    let described = describe(OwnedView::new(t), t.type_name(), t.table_type(), 1);
    std::fs::write(&beside, described.expect("a descriptor").bytes).expect("a file");
    let read = |rest: &str| {
        let (out, ran) = run(
            &mut Session::new(),
            &format!("read_table(\"{path}\"{rest})"),
        );
        match ran {
            Ok(_) => out,
            Err(e) => message_text(&e.error),
        }
    };
    let (own, alone) = (read(""), read(", descriptor = false"));
    let (option, three) = (read(", delimiter = \",\""), read(", descriptor = 3"));
    std::fs::write(&file, "x\n2\n").expect("a file");
    let changed = read("");
    std::fs::remove_file(&file).expect("the file");
    std::fs::remove_file(&beside).expect("the file");
    assert!(own.contains("with the column types of"), "{own}");
    assert!(!alone.contains("descriptor"), "{alone}");
    assert!(option.contains("or `descriptor = false`"), "{option}");
    assert!(
        three.contains("must be `true`, `false`, or the path of a `.r8h` file, not `3`"),
        "{three}"
    );
    assert!(changed.contains("holds other cells than"), "{changed}");
}

/// The calls that a read states for texts of numbers with a decimal comma and of dates run
/// as the message writes them, also where a column has a missing cell.
#[test]
fn the_calls_for_the_forms_left_as_text_run() {
    let file = std::env::temp_dir().join(format!("r8-forms-{}.csv", std::process::id()));
    let path = file.to_str().expect("a path").replace('\\', "/");
    let text = "id;crp;crp_new;visit\na;0,3;1;13/02/2024\nb;NA;2;NA\n";
    std::fs::write(&file, text).expect("a file");
    let mut session = Session::new();
    let (out, ran) = run(&mut session, &format!("x = read_table(\"{path}\")"));
    std::fs::remove_file(&file).expect("the file");
    ran.expect("a table");
    let calls: Vec<&str> = (out.split('`').filter(|t| t.starts_with("set(x"))).collect();
    assert_eq!(calls.len(), 2, "{out}");
    for (call, column, kind) in [
        (calls[0], "crp_new2", ColumnKind::Double),
        (calls[1], "visit_new", ColumnKind::Date),
    ] {
        let (_, ran) = run(&mut session, &format!("y = {call}"));
        if let Err(e) = ran {
            panic!("{call}: {}", message_text(&e.error));
        }
        let Some(Value::Table(y)) = session.get("y") else {
            panic!("a table")
        };
        let at = y.names().iter().position(|n| n == column);
        let made = &y.columns()[at.expect("the new column")];
        assert_eq!(made.kind(), kind, "{call}");
    }
}

/// A read that fails after some of its columns are built binds nothing, and an earlier
/// value of the name stays.
#[test]
fn a_read_that_fails_at_a_later_column_leaves_no_part() {
    let file = std::env::temp_dir().join(format!("r8-part-{}.parquet", std::process::id()));
    let path = file.to_str().expect("a path").replace('\\', "/");
    let mut session = Session::new();
    let source = file.with_extension("csv");
    let rows: String = (0..2_000).map(|i| format!("{i},{}.25\n", i * 7)).collect();
    std::fs::write(&source, format!("id,crp\n{rows}")).expect("a file");
    let csv = source.to_str().expect("a path").replace('\\', "/");
    let text = format!("t = read_table(\"{csv}\")\nt |> write_table(\"{path}\", verbosity = 0)");
    run(&mut session, &text).1.expect("a file");
    std::fs::remove_file(&source).expect("the file");
    let mut bytes = std::fs::read(&file).expect("the file");
    // The cells of `crp` stand after those of `id` and before the footer, whose length is
    // in the last eight bytes.
    let end = bytes.len() - 8;
    let footer: [u8; 4] = bytes[end..end + 4].try_into().expect("four bytes");
    let cells = end - u32::from_le_bytes(footer) as usize;
    bytes[cells * 3 / 4..cells * 4 / 5].fill(0xFF);
    std::fs::write(&file, bytes).expect("a file");
    let ids = run(
        &mut session,
        &format!("read_table(\"{path}\", columns = [\"id\"])"),
    );
    let bound = run(&mut session, &format!("y = read_table(\"{path}\")"));
    let again = run(&mut session, &format!("t = read_table(\"{path}\")"));
    std::fs::remove_file(&file).expect("the file");
    ids.1.expect("the first column reads");
    let failure = bound.1.expect_err("a damaged column");
    assert_eq!(failure.error.code, "file_unreadable");
    assert!(again.1.is_err());
    assert!(session.get("y").is_none());
    assert_eq!(session.names().collect::<Vec<_>>(), ["t"]);
    let Some(Value::Table(t)) = session.get("t") else {
        panic!("a table")
    };
    assert_eq!(t.columns().len(), 2);
}

/// A text with a syntax error runs none of its statements.
#[test]
fn a_text_is_read_whole_before_it_runs() {
    let mut session = Session::new();
    let (out, ran) = run(&mut session, "a = 1\nb = )");
    assert!(ran.is_err() && out.is_empty() && session.get("a").is_none());
}

/// The session that `text` leaves after the read of eight patients as `cohort`.
fn over_patients(mut session: Session, text: &str) -> (Session, String, Option<Failure>) {
    let files = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files");
    let read = format!("cohort = read_table({:?})", format!("{files}/labs.csv"));
    run(&mut session, &read).1.expect("a table");
    let (out, ran) = run(&mut session, text);
    (session, out, ran.err().map(|f| *f))
}

/// A script goes on after an assertion that holds, without a line for it, and ends at the first
/// that fails, at the condition.
#[test]
fn an_assertion_ends_a_script_where_it_fails() {
    let holds = "assert cohort { n() == 8 }\nassert { 1 < 2 }\na = 1";
    let (_, out, failure) = over_patients(Session::of_file(), holds);
    assert_eq!((out.as_str(), failure.is_none()), ("a: 1\n", true));
    let fails = "a = 1\nassert cohort {\n  n() == 8\n  crp < 30 || is_missing(crp)\n}\nb = 2";
    let (session, out, failure) = over_patients(Session::of_file(), fails);
    let failure = failure.expect("a condition that fails");
    assert_eq!(out, "a: 1\n");
    assert!(session.get("a").is_some() && session.get("b").is_none());
    assert_eq!(failure.error.code, "assertion_failed");
    let at = failure.at.start as usize..failure.at.end as usize;
    assert_eq!(&fails[at], "crp < 30 || is_missing(crp)");
    // The statement that failed has no entry in the log.
    let entries = session.log().entries().iter();
    assert_eq!(entries.filter(|e| e.name().is_none()).count(), 0);
}

/// A script says that no row was tested, since a condition of rows then holds.
#[test]
fn an_assertion_over_no_rows_is_told_in_a_script() {
    let text = "old = cohort |> filter(age > 100, verbosity = 0)\nassert old { age >= 18 }";
    let (_, out, failure) = over_patients(Session::of_file(), text);
    assert!(failure.is_none());
    let told = "`old` has no rows, so `age >= 18` was not tested and counts as met.\n";
    assert!(out.ends_with(told), "{out}");
}

/// The log of a session holds an assertion with the statement that made its table, and the
/// saved script runs.
#[test]
fn an_assertion_reads_its_table_and_the_values_of_its_conditions() {
    let text = "low = 1\nassert cohort { crp > @low || is_missing(crp) }\nassert { low == 1 }";
    let (session, _, failure) = over_patients(Session::new(), text);
    assert!(failure.is_none());
    let reads: Vec<_> = (session.log().entries().iter())
        .map(|e| e.reads().to_vec())
        .collect();
    assert_eq!(reads, [vec![], vec![], vec![0, 1], vec![1]]);
}

/// No message of an assertion shows a value that comes from a sensitive column.
#[test]
fn an_assertion_shows_no_sensitive_value() {
    let before = "kept = set(cohort, sensitive = {age: true})\n\
                  oldest = max(kept[age], skip_missing = true)\n";
    for condition in [
        "assert { oldest < 50 }",
        "assert { oldest * 2 < 50 }",
        "assert { !(oldest > 50) }",
        "assert kept { age < 50 || is_missing(age) }",
        "assert kept { max(age, skip_missing = true) < 50 }",
        "assert kept { n() > @oldest }",
        "assert cohort { !(n() < @oldest) }",
        "assert cohort { crp > @oldest || is_missing(crp) }",
        "assert cohort { max(crp - @oldest) < 5 }",
        "assert cohort {\n  crp < @oldest\n  n() + @oldest < 2\n}",
        "assert kept { unknown > @oldest }",
        "assert cohort { site > @oldest }",
    ] {
        let (_, _, failure) = over_patients(Session::new(), &[before, condition].concat());
        let text = message_text(&failure.expect(condition).error);
        // The oldest patient is 70, and the doubled age is 140.
        assert!(!text.contains("70") && !text.contains("140"), "{text}");
    }
}

/// An assertion reads what the type of its table declares: the levels of a factor, the units
/// of two columns, and which column is sensitive.
#[test]
fn an_assertion_reads_the_type_of_its_table() {
    let of = |name: &str, ty: FieldType, unit: Option<&str>| {
        let mut field = FieldDef::new(Name::new(name).unwrap(), ty);
        field.unit = unit.map(Into::into);
        ColumnDef::new(field)
    };
    let levels = ["low", "high"].map(Into::into).into();
    let ordered = true;
    let grade = FieldType::Factor { levels, ordered };
    let number = || FieldType::Double(Default::default());
    let mut score = of("score", number(), None);
    score.field.sensitive = true;
    let columns = vec![
        of("grade", grade, None),
        of("weight", number(), Some("kg")),
        of("dose", number(), Some("mg")),
        score,
    ];
    let visits = TableDef::new(Name::new("Visits").unwrap(), columns);
    let registry = Registry::new();
    registry
        .declare_type(&Name::new("t").unwrap(), TypeDef::Table(Arc::new(visits)))
        .unwrap();
    let to = registry.table_type(&QualifiedName::parse("t::Visits").unwrap());
    let numbers = |of: [f64; 2]| OwnedColumn::Double(of.to_vec().into());
    let raven = Table::new(
        2,
        Arc::new(["grade", "weight", "dose", "score"].into_iter().collect()),
        vec![
            OwnedColumn::Character(["low", "high"].into_iter().map(Some).collect()),
            numbers([61.5, 70.0]),
            numbers([5.0, 7.5]),
            numbers([4321.0, 8765.0]),
        ],
        Arc::new(TableMetadata::empty(4)),
    )
    .unwrap();
    let options = ConvertOptions::default();
    let x = raven.convert(&to.unwrap(), &options, &Settings::default());
    let mut session = Session::new();
    session.give("visits", Value::Table(x.unwrap().0));
    let holds = "assert visits {\n  grade == \"low\" || weight > 65\n  grade >= \"low\"\n}";
    run(&mut session, holds).1.expect("conditions that hold");
    for (condition, code, says) in [
        ("grade == \"high\"", "assertion_failed", "`grade`"),
        ("grade == \"hihg\"", "expression_problems", "hihg"),
        ("weight > dose", "expression_problems", "mg"),
        ("score > 5000", "assertion_failed", "marked sensitive"),
    ] {
        let text = format!("assert visits {{ {condition} }}");
        let failure = run(&mut session, &text).1.expect_err(condition);
        let text = message_text(&failure.error);
        assert_eq!(failure.error.code, code, "{text}");
        assert!(text.contains(says) && !text.contains("4321"), "{text}");
        assert!(!text.contains("4,321"), "{text}");
    }
}

/// Each code of the shell is one that a test of this file reaches.
#[test]
fn each_code_of_the_shell_is_reached() {
    for e in SHELL_ENTRIES {
        let reached = REFUSED.iter().any(|(_, code, ..)| *code == e.code);
        // The tests of the warnings, and those of what a chart, a rank, and an extreme
        // refuse, are beside them.
        let is_of_columns = ["chart_", "extreme_", "rank_"]
            .iter()
            .any(|of| e.code.starts_with(of));
        let is_warning = e.severity == Severity::Warning;
        assert!(
            reached
                || is_warning
                || is_of_columns
                || matches!(
                    e.code,
                    "assertion_met"
                        | "assertion_untested"
                        | "constant_kept"
                        | "names_outdated"
                        | "value_bound"
                        | "value_hidden"
                        | "value_removed"
                        | "value_sensitive"
                ),
            "{}",
            e.code
        );
        assert!(of_code(e.code).is_some());
    }
}

/// A name with a dot that is a column of the table is refused with the column as its
/// place takes it, and with the edit that writes it so.
#[test]
fn a_column_with_a_dot_is_refused_with_its_right_form() {
    let files = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files");
    let mut session = Session::new();
    let read = format!(
        "iris = read_table({:?}) |> rename([\"crp\", \"age\"], [\"Sepal.Length\", \"crp.max\"])",
        format!("{files}/labs.csv")
    );
    run(&mut session, &read).1.expect("a table");
    let backticks = "must be in backticks, since it has a dot.";
    for (text, headline, right) in [
        (
            "iris |> filter(Sepal.Length > 7.5)",
            backticks,
            "iris |> filter(`Sepal.Length` > 7.5)",
        ),
        (
            "filter(iris, mean(Sepal.Length) > 1 && crp.max < 3)",
            backticks,
            "filter(iris, mean(`Sepal.Length`) > 1 && `crp.max` < 3)",
        ),
        (
            "filter(filter(iris, site == \"a\"), Sepal.Length > 1)",
            backticks,
            "filter(filter(iris, site == \"a\"), `Sepal.Length` > 1)",
        ),
        (
            "iris |> summarize({m: mean(Sepal.Length)}, by = site)",
            backticks,
            "iris |> summarize({m: mean(`Sepal.Length`)}, by = site)",
        ),
        (
            "iris |> draw_scatter(Sepal.Length, crp.max)",
            backticks,
            "iris |> draw_scatter(`Sepal.Length`, `crp.max`)",
        ),
        (
            "iris |> set(unit = {Sepal.Length: \"cm\"})",
            backticks,
            "iris |> set(unit = {`Sepal.Length`: \"cm\"})",
        ),
        (
            "iris |> select(Sepal.Length)",
            backticks,
            "iris |> select(`Sepal.Length`)",
        ),
        (
            "iris |> select([Sepal.Length, site])",
            backticks,
            "iris |> select([`Sepal.Length`, site])",
        ),
        (
            "iris |> sort(by = Sepal.Length)",
            backticks,
            "iris |> sort(by = `Sepal.Length`)",
        ),
    ] {
        let failure = run(&mut session, text).1.expect_err(text);
        assert!(
            failure.error.headline.ends_with(headline),
            "{}",
            failure.error.headline
        );
        let c = failure.correction.as_ref().expect(text);
        let (from, to) = (c.at.start as usize, c.at.end as usize);
        assert_eq!([&text[..from], &c.new, &text[to..]].concat(), right);
        let shown = message_text(&failure.error);
        assert!(shown.contains(right), "{shown}");
        run(&mut session, right).1.expect(right);
    }
    // A name with a dot that is no column.
    let failure = run(&mut session, "iris |> filter(Sepal.Width > 1)").1;
    let failure = failure.expect_err("no such column");
    assert_eq!(failure.error.headline, "The table has no column `Sepal`.");
    // The place of a wrong name beside that of the table's own.
    let failure = run(&mut session, "filter(iris, crpp > 1)")
        .1
        .expect_err("no column");
    assert_eq!((failure.at.start, failure.at.end), (13, 17));
}

/// `count()` of no column means the rows, and a longer name of a column that column.
#[test]
fn a_count_of_rows_and_a_longer_name_have_their_edits() {
    let files = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files");
    let mut session = Session::new();
    let read = format!(
        "labs = read_table({:?}) |> rename(\"crp\", \"bill_len\")",
        format!("{files}/labs.csv")
    );
    run(&mut session, &read).1.expect("a table");
    for (text, right) in [
        (
            "labs |> summarize({n: count()})",
            "labs |> summarize({n: n()})",
        ),
        (
            "labs |> summarize({n: count() + 1}, by = site)",
            "labs |> summarize({n: n() + 1}, by = site)",
        ),
        (
            "labs |> filter(bill_length > 5)",
            "labs |> filter(bill_len > 5)",
        ),
        ("labs |> select(bill_length)", "labs |> select(bill_len)"),
    ] {
        let failure = run(&mut session, text).1.expect_err(text);
        let c = failure.correction.as_ref().expect(text);
        let (from, to) = (c.at.start as usize, c.at.end as usize);
        assert_eq!([&text[..from], &c.new, &text[to..]].concat(), right);
        run(&mut session, right).1.expect(right);
    }
}

/// A join of a table of a named type states that a sensitive key of `y` makes its
/// result a raven.
#[test]
fn a_join_says_that_a_sensitive_key_makes_a_raven() {
    let site = FieldDef::new(
        Name::new("site").unwrap(),
        FieldType::Character(Default::default()),
    );
    let visits = TableDef::new(Name::new("Visits").unwrap(), vec![ColumnDef::new(site)]);
    let registry = Registry::new();
    registry
        .declare_type(&Name::new("t").unwrap(), TypeDef::Table(Arc::new(visits)))
        .unwrap();
    let to = registry.table_type(&QualifiedName::parse("t::Visits").unwrap());
    let sites = OwnedColumn::Character(["n", "s"].into_iter().map(Some).collect());
    let raven = Table::new(
        2,
        Arc::new(["site"].into_iter().collect()),
        vec![sites],
        Arc::new(TableMetadata::empty(1)),
    )
    .unwrap();
    let options = ConvertOptions::default();
    let x = raven.convert(&to.unwrap(), &options, &Settings::default());
    let mut session = Session::new();
    session.give("x", Value::Table(x.unwrap().0));
    session.give("y", Value::Table(raven));
    let text = "secret = set(y, sensitive = {site: true})\n\
                x |> join(secret, by = site, how = \"inner\")";
    let (out, ran) = run(&mut session, text);
    assert!(ran.is_ok());
    let why = "The result is a raven: the key `site` is sensitive in `y`, and `t::Visits` does not declare it as sensitive.";
    assert!(out.contains(why), "{out}");
}

/// A value calculated from a sensitive column stands in no output: neither where a call reads
/// it nor in the message of a call that is refused. The call that a message states shows it.
#[test]
fn no_output_shows_a_value_of_a_sensitive_column() {
    let files = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files");
    let mut session = Session::new();
    // The mean of `age` is 55.0, so that `m` is 61.1875.
    let setup = format!(
        "labs = set(read_table({:?}), sensitive = {{age: true, id: true}})\n\
         ages = labs[age]\nm = mean(labs[age], skip_missing = true) * 1.1125\nfirst = labs[id][1]\n\
         name = concat(first, \".csv\")\nis_old = m > 60",
        format!("{files}/labs.csv")
    );
    let (out, ran) = run(&mut session, &setup);
    ran.expect("the values");
    let secrets = ["61.1", "0.611", "p01", "41", "[true", "true\n"];
    let check = |out: &str, text: &str| {
        for secret in secrets {
            assert!(!out.contains(secret), "{text}\n{out}");
        }
    };
    check(&out, &setup);
    // `m` has a value: three patients are older.
    let (out, ran) = run(&mut session, "labs |> filter(age > @m)");
    ran.expect("a condition reads it");
    assert!(out.contains("3 rows"), "{out}");
    for text in [
        "m",
        "ages",
        "first",
        "is_old",
        "[m, 1.5]",
        "ages[1]",
        "map(ages, .x * 2)",
        "round(m)",
        "type_of(m)",
        "labs |> filter(age > @m)",
        "labs |> filter(site > @m)",
        "labs |> filter(site == @first)",
        "labs |> filter(age > @first)",
        "labs |> filter(crp > @m)",
        "labs |> set({x: age - @m})",
        "labs |> set({x: @first})",
        "labs |> summarize({x: mean(age) - @m})",
        "rule(age > @m)",
        "calcs({x: age - @m})",
        "labs |> filter(row_number() <= @m)",
        "rule(crp > 1, when = age > @m)",
        "filter(labs, rule(age > @m))",
        "labs |> filter(crp > 1, n_threads = m)",
        "read_table(name)",
        "read_table(@name)",
        "write_table(labs, name)",
        "labs |> draw_scatter(age, crp, title = name)",
        "m |> round() |> concat(\"a\")",
        "if m > 60 { 1 } else { 2 }",
        "ages[ages[1]]",
        "[1, 2][m]",
        "inspect(m)",
        "inspect(ages)",
    ] {
        let (out, ran) = run(&mut session, text);
        check(&out, text);
        if let Err(e) = ran {
            check(&message_text(&e.error), text);
        }
    }
    // A refusal that names the value writes `@m` in its place.
    let refused = run(&mut session, "labs |> filter(site > @m)").1;
    let shown = message_text(&refused.expect_err("a string and a number").error);
    assert!(
        shown.lines().next().is_some_and(|l| l.contains("@m")),
        "{shown}"
    );
    // An infinite value is one that no output shows.
    let text = "far = 1 / (m - m)\nfar\nfar - far\nlabs |> set({x: crp - @far})\nlabs |> filter(crp > @far)";
    for line in text.lines() {
        let (out, ran) = run(&mut session, line);
        let shown = ran.err().map(|e| message_text(&e.error));
        let shown = out + &shown.unwrap_or_default();
        assert!(!shown.contains("Inf"), "{line}\n{shown}");
    }
    let refused = run(&mut session, "labs |> set({x: @m})")
        .1
        .expect_err("a sensitive value");
    assert_eq!(refused.error.code, "value_sensitive");
    let (out, _) = run(&mut session, "mean(labs[age])");
    let way = "set(labs, sensitive = {age: false})";
    assert!(out.contains("<sensitive>") && out.contains(way), "{out}");
    let (out, ran) = run(&mut session, &format!("open = {way}\nopen[age][1]"));
    ran.expect("the call of the message");
    assert!(out.ends_with("41\n"), "{out}");
}
