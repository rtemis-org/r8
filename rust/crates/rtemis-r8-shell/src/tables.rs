//! The functions of tables: each call of the core's operation, and the record
//! of its refusal.

use std::borrow::Cow;

use rtemis_r8::Error;
use rtemis_r8::ir::Logic;
use rtemis_r8::table::correlation::Coefficient;
use rtemis_r8::table::facts::{Fact, MARKED, Statement};
use rtemis_r8::table::join::{How, Join, MustMatch, Relationship};
use rtemis_r8::table::owned::{Assignment, Notes, Settings, Values};
use rtemis_r8::table::reshape::pivot::Aggregate;
use rtemis_r8_lang::SourceSpan;

use crate::call::Arguments;
use crate::files;
use crate::refusal::Refusal;
use crate::session::SYNTAX;
use crate::value::{Table, Value};

/// What a function gives.
pub(crate) type Made = Result<(Value, Notes), Error>;

/// What an operation gives.
type MadeTable = Result<(Table, Notes), Error>;

/// The result of the function `name` of `a`; `None` for a function that this
/// version does not run.
pub(crate) fn run(name: &str, a: &Arguments) -> Option<Made> {
    let x = || a.table("x");
    let made = match name {
        "read" => return Some(files::read(a)),
        "write" => return Some(files::write(a)),
        "read_table" => return Some(files::read_cells(a)),
        "write_table" => return Some(files::write_cells(a)),
        "filter" => {
            let (rule, written) = a.condition("rule");
            let made = x().filter(rule, &settings(a));
            made.map(|(t, notes)| (t, as_written(notes, written)))
        }
        "set" => set(x(), a),
        "sort" => x().sort(&a.strings("by"), &a.strings("descending"), &settings(a)),
        "summarize" => named(x(), a, "aggregates", "R8::summarize").and_then(|entries| {
            let entries: Vec<_> = (entries.iter())
                .map(|(name, expr)| Aggregate {
                    name,
                    expr,
                    ty: None,
                })
                .collect();
            x().summarize(&entries, &a.strings("by"), &settings(a))
        }),
        "deduplicate" => x().deduplicate(a.strings_given("by").as_deref(), &settings(a)),
        "pairwise_cor" => {
            let coefficient = a.string("coefficient").map(Coefficient::parse);
            x().pairwise_cor(
                &a.strings("columns"),
                coefficient.and_then(Result::ok).unwrap_or_default(),
                a.flag("skip_missing"),
                &settings(a),
            )
        }
        "select" => x().select(&a.strings("columns"), &settings(a)),
        "drop" => x().drop(&a.strings("columns"), &settings(a)),
        "rename" => x().rename(&a.strings("from"), &a.strings("to"), &settings(a)),
        "set_levels" => {
            let levels = a.strings_given("levels");
            let column = a.string("column").unwrap_or_default();
            x().set_levels(column, levels.as_deref(), &settings(a))
        }
        "rename_levels" => {
            let column = a.string("column").unwrap_or_default();
            x().rename_levels(column, &a.strings("from"), &a.strings("to"), &settings(a))
        }
        "join" => join(x(), a),
        _ => return None,
    };
    Some(made.map(|(t, notes)| (Value::Table(t), notes)))
}

/// `(name, arguments, found) -> value`: the table that a `filter()` or a `sort()` takes,
/// with the messages and the refusals of the call, whose rows go into `found` as positions;
/// `None` for another function.
pub(crate) fn positions(name: &str, a: &Arguments, found: &mut Vec<u32>) -> Option<Made> {
    let (x, settings) = (a.table("x"), settings(a));
    let made = match name {
        "filter" => {
            let (rule, written) = a.condition("rule");
            let made = x.rows_where(rule, &settings);
            made.map(|(rows, notes)| (rows, as_written(notes, written)))
        }
        "sort" => x
            .row_order(&a.strings("by"), &a.strings("descending"), &settings)
            .map(|rows| (rows, Notes::default())),
        _ => return None,
    };
    Some(made.map(|(rows, notes)| {
        *found = rows;
        (Value::Table(x.clone()), notes)
    }))
}

/// `notes` with the condition as the call wrote it.
pub(crate) fn as_written(mut notes: Notes, written: Option<&str>) -> Notes {
    let missing = notes.rows_missing.take();
    notes.rows_missing = missing.map(|n| n.with_written(written.map(str::to_string)));
    notes
}

/// The join of `x` and the call's `y`. The declaration has checked each word.
fn join(x: &Table, a: &Arguments) -> MadeTable {
    let (by, by_y) = (a.strings_given("by"), a.strings_given("by_y"));
    let settings = settings(a);
    let mut call = Join::default();
    call.by = by.as_deref();
    call.by_y = by_y.as_deref();
    call.suffix_y = a.string("suffix_y");
    if let Some(how) = a.string("how").and_then(How::parse) {
        call = call.how(how);
    }
    if let Some(r) = a.string("relationship").and_then(Relationship::parse) {
        call = call.relationship(r);
    }
    if let Some(m) = a.string("must_match").and_then(MustMatch::parse) {
        call = call.must_match(m);
    }
    x.join(a.table("y"), &call, &settings)
}

/// The settings of a call: the threads that it names, and the built-in values.
pub(crate) fn settings(a: &Arguments) -> Settings {
    let mut settings = Settings::default();
    if let Some(n) = a.integer("n_threads") {
        settings.threads = usize::try_from(n).map_or(1, |n| n.max(1));
    }
    // At 0 the core counts no row for a message.
    match a.integer("verbosity") {
        Some(n) => settings.with_verbosity(u32::try_from(n).unwrap_or(0)),
        None => settings,
    }
}

/// `x` with the columns of the call's record, and the facts that the call states.
fn set(x: &Table, a: &Arguments) -> MadeTable {
    let columns = named(x, a, "values", "R8::set")?;
    let columns: Vec<_> = columns
        .iter()
        .map(|(column, expr)| Assignment {
            column,
            values: Values::Expr(expr),
            ty: None,
        })
        .collect();
    let facts = [
        Fact::Unit,
        Fact::Description,
        Fact::Of,
        Fact::Sensitive,
        Fact::Unique,
    ];
    let statements = facts.into_iter().flat_map(|fact| {
        let entries = a.entries(fact.name()).iter();
        entries.filter_map(move |(column, text)| {
            Some(Statement {
                column: column.as_ref()?.to_string(),
                fact,
                text: match text {
                    Logic::String(text) => Some(text.to_string()),
                    Logic::Bool(true) => Some(MARKED.to_string()),
                    _ => None,
                },
            })
        })
    });
    let statements: Vec<_> = statements.collect();
    x.assign_with_facts(&columns, &statements, &a.strings("by"), &settings(a))
}

/// The calculations of the parameter `parameter`, each with the name that the call
/// writes or that the core gives it.
fn named<'a>(
    x: &Table,
    a: &'a Arguments,
    parameter: &str,
    function: &'static str,
) -> Result<Vec<(Cow<'a, str>, &'a Logic)>, Error> {
    let by = a.strings("by");
    let entries = a.entries(parameter).iter();
    let entries = entries.map(|(name, expr)| {
        let name = match name {
            Some(name) => Cow::Borrowed(&**name),
            None => Cow::Owned(x.calculation_name(expr, &by, function)?),
        };
        Ok((name, expr))
    });
    entries.collect()
}

/// The refusal `error` of an operation called at `at`.
pub(crate) fn refused(error: &Error, at: SourceSpan) -> Refusal {
    Refusal::Record {
        error: Box::new(error.diagnostic(SYNTAX)),
        at,
    }
}

#[cfg(test)]
pub(crate) mod tests {
    use std::sync::Arc;

    use rtemis_r8::metadata::TableMetadata;
    use rtemis_r8::table::owned::{ArcSlice, OwnedColumn};

    use super::*;
    use crate::{Failure, Session, Transcript, Value, message_text};

    /// A session that holds `labs`, of four rows: `site`, `crp`, and `age`.
    pub(crate) fn session() -> Session {
        let texts = ["b", "a", "b", "a"].map(Some);
        let columns = vec![
            OwnedColumn::Character(texts.into_iter().collect()),
            OwnedColumn::Double(ArcSlice::from(vec![4.0, 12.0, 20.0, 8.0])),
            OwnedColumn::Integer(ArcSlice::from(vec![40, 52, 61, i32::MIN])),
        ];
        let names = Arc::new(["site", "crp", "age"].into_iter().collect());
        let metadata = Arc::new(TableMetadata::empty(3));
        let labs = Table::new(4, names, columns, metadata).expect("a table");
        let mut session = Session::new();
        session.bind("labs", Value::Table(labs));
        let columns = vec![
            OwnedColumn::Character(["a", "c"].map(Some).into_iter().collect()),
            OwnedColumn::Double(ArcSlice::from(vec![1.5, 2.5])),
        ];
        let names = Arc::new(["site", "crp"].into_iter().collect());
        let metadata = Arc::new(TableMetadata::empty(2));
        let sites = Table::new(2, names, columns, metadata).expect("a table");
        session.bind("sites", Value::Table(sites));
        session
    }

    fn run(session: &mut Session, text: &str) -> Result<String, Box<Failure>> {
        let mut out = Transcript::default();
        session.run(text, &mut out).map(|()| out.text())
    }

    /// The columns of the value of `text`, each its name and its cells.
    fn cells(text: &str) -> String {
        let mut session = session();
        let ran = run(&mut session, &format!("made = {text}"));
        if let Err(e) = ran {
            panic!("{text}: {}", message_text(&e.error));
        }
        let Some(Value::Table(t)) = session.get("made") else {
            panic!("{text}")
        };
        let shown = |c: &OwnedColumn| {
            let cell = |i| match c {
                OwnedColumn::Character(x) => x.get(i).unwrap_or("missing").to_string(),
                OwnedColumn::Double(x) if x[i].is_nan() => "missing".to_string(),
                OwnedColumn::Double(x) => x[i].to_string(),
                OwnedColumn::Integer(x) if x[i] == i32::MIN => "missing".to_string(),
                OwnedColumn::Integer(x) => x[i].to_string(),
                other => panic!("{other:?}"),
            };
            (0..t.rows()).map(cell).collect::<Vec<_>>().join(" ")
        };
        let columns = t.names().iter().zip(t.columns());
        let columns: Vec<_> = columns.map(|(n, c)| format!("{n}: {}", shown(c))).collect();
        columns.join("; ")
    }

    #[test]
    fn each_function_gives_the_table_of_the_core() {
        for (text, expected) in [
            ("labs |> filter(crp > 10) |> select([crp])", "crp: 12 20"),
            // A condition that is missing keeps no row.
            ("labs |> filter(age > 50) |> select([age])", "age: 52 61"),
            (
                "labs |> sort([site, crp], descending = [crp]) |> drop([age])",
                "site: a a b b; crp: 12 8 20 4",
            ),
            (
                "labs |> summarize({n: n(), mean_crp: mean(crp)}, by = [site]) |> sort([site])",
                "site: a b; n: 2 2; mean_crp: 10 12",
            ),
            (
                "labs |> set({half: crp / 2.0}) |> select([half])",
                "half: 2 6 10 4",
            ),
            (
                "labs |> rename([\"crp\"], [\"CRP\"]) |> select([CRP])",
                "CRP: 4 12 20 8",
            ),
            (
                "labs |> sort(crp) |> deduplicate(by = site)",
                "site: b a; crp: 4 8; age: 40 missing",
            ),
            (
                "labs |> pairwise_cor([crp, age], coefficient = \"spearman\", skip_missing = true)",
                "column_x: crp; column_y: age; correlation: 1; n_used: 3",
            ),
        ] {
            assert_eq!(cells(text), expected, "{text}");
        }
    }

    /// An aggregate in `set` is over the row's group, and `each()` gives a column
    /// for each that it selects.
    #[test]
    fn set_reads_groups_and_each() {
        assert_eq!(
            cells("labs |> set({top: max(crp)}, by = [site]) |> select([top])"),
            "top: 20 12 20 12"
        );
        assert_eq!(
            cells("labs |> set({half: each(crp) / 2.0}) |> select([crp_half])"),
            "crp_half: 2 6 10 4"
        );
    }

    /// A calculation outside a table gives the kind and the value that `set()`
    /// gives a cell.
    #[test]
    fn a_calculation_gives_what_set_gives() {
        for text in [
            "cutoff * 2",
            "cutoff / 4",
            "low * 3",
            "low + cutoff",
            "-cutoff",
            "cutoff > low",
            "cutoff == 10 && missing",
            "floor(low)",
            "\"a\" == \"b\"",
            "site",
            "missing",
        ] {
            let mut session = session();
            let given = "cutoff = 10\nlow = 2.5\nsite = \"a\"";
            let names = ["cutoff", "low", "site"];
            let marked = names
                .iter()
                .fold(text.to_string(), |t, n| t.replace(n, &["@", n].concat()));
            let all = format!("{given}\nx = {text}\nmade = labs |> set({{x: {marked}}})");
            run(&mut session, &all).unwrap_or_else(|e| panic!("{}", message_text(&e.error)));
            let (Some(x), Some(Value::Table(t))) = (session.get("x"), session.get("made")) else {
                panic!("{text}")
            };
            let cells = t.columns().last().expect("the column `x`");
            assert_eq!(
                crate::value::cell(cells, 0).as_ref(),
                x.constant().as_deref(),
                "{text}"
            );
        }
    }

    /// Each kind of join, and each word that checks its matches.
    #[test]
    fn a_join_takes_each_of_its_arguments() {
        let join = "labs |> join(sites, by = [site], suffix_y = \"_s\"";
        for (rest, expected) in [
            ("", "site: b a b a; crp_s: missing 1.5 missing 1.5"),
            (", how = \"inner\"", "site: a a; crp_s: 1.5 1.5"),
            (
                ", how = \"full\"",
                "site: b a b a c; crp_s: missing 1.5 missing 1.5 2.5",
            ),
        ] {
            let text = format!("{join}{rest}) |> select([site, crp_s])");
            assert_eq!(cells(&text), expected, "{text}");
        }
        let anti = "labs |> join(sites, by = [site], how = \"anti\") |> select([crp])";
        assert_eq!(cells(anti), "crp: 4 20");
        let keys = "sites |> rename([\"site\"], [\"id\"]) |> join(labs, by = [id], \
                    by_y = [site], how = \"semi\") |> select([id])";
        let refused = |rest: &str| {
            let failure = run(&mut session(), &format!("{join}{rest})"));
            let failure = failure.expect_err(rest);
            (failure.error.code, failure.at)
        };
        assert_eq!(cells(keys), "id: a");
        let (one_to_one, at) = refused(", relationship = \"one_to_one\"");
        assert_eq!((&*one_to_one, at.end - at.start), ("join_relationship", 12));
        assert_eq!(refused(", must_match = \"x\"").0, "join_must_match");
    }

    /// A join without keys takes the names that both tables have, with a message
    /// that `verbosity = 0` silences.
    #[test]
    fn a_join_states_the_keys_that_it_takes() {
        let joined =
            "sites |> rename([\"crp\"], [\"beds\"]) |> join(labs, relationship = \"many_to_many\"";
        for (rest, codes) in [(")", vec!["join_by_default"]), (", verbosity = 0)", vec![])] {
            let mut out = Transcript::default();
            let ran = session().run(&format!("{joined}{rest}"), &mut out);
            ran.unwrap_or_else(|e| panic!("{}", message_text(&e.error)));
            let of = |(o, _): &(crate::Output, SourceSpan)| match o {
                crate::Output::Message(m) => Some(m.code.to_string()),
                _ => None,
            };
            let found: Vec<_> = out.outputs.iter().filter_map(of).collect();
            assert_eq!(found, codes);
        }
    }

    #[test]
    fn a_name_that_holds_a_table_prints_its_extent() {
        let out = run(&mut session(), "high = labs |> filter(crp > 10)");
        assert_eq!(out.unwrap(), "high: 2 rows × 3 columns\n");
    }

    /// The refusal of an operation marks the argument that it names, or the call,
    /// and leaves the names as they were.
    #[test]
    fn a_refused_operation_marks_its_place() {
        for (text, called) in [
            ("labs |> filter(crpp > 10)", "crpp"),
            ("labs |> set({a: crpp})", "crpp"),
            ("labs |> set({a: 1, b: site * 2})", "site * 2"),
            ("labs |> filter(crp + 1)", "crp + 1"),
            ("labs |> select([crpp])", "crpp"),
            ("labs |> sort([crp], descending = [age])", "[age]"),
            ("labs |> summarize({a: mean(crpp)})", "crpp"),
            ("labs |> filter(labs > 1) |> drop([crpp])", "labs"),
            // Of two wrong names, the one that the refusal names.
            ("labs |> summarize({a: mean(crpp)}, by = sites)", "sites"),
            (
                "labs |> summarize({a: mean(crpp)}, by = [site, ages])",
                "ages",
            ),
            ("labs |> set({a: site * 2, b: crpp})", "site * 2"),
        ] {
            let mut session = session();
            let text = format!("made = {text}");
            let failure = run(&mut session, &text).expect_err(&text);
            let at = failure.at.start as usize..failure.at.end as usize;
            assert_eq!(&text[at], called, "{text}");
            assert!(!failure.error.headline.is_empty(), "{text}");
            assert!(session.get("made").is_none());
        }
    }

    /// A name that no column has is refused as such, with the nearest column, and with the
    /// mark of a value where the session holds one of the name.
    #[test]
    fn a_bare_name_that_is_no_column_is_refused_as_one() {
        for (text, called, sentence, right) in [
            (
                "labs |> select(age_years)",
                "age_years",
                "`age_years` is not a column of the table.",
                "labs |> select(age)",
            ),
            (
                "labs |> select([\"site\", crpp])",
                "crpp",
                "`crpp` is not a column of the table.",
                "labs |> select([\"site\", crp])",
            ),
            (
                "labs |> sort(cutoff)",
                "cutoff",
                "`cutoff` is not a column of the table.",
                "",
            ),
        ] {
            let mut session = session();
            assert!(run(&mut session, "cutoff = \"crp\"").is_ok());
            let failure = run(&mut session, text).expect_err(text);
            let at = failure.at.start as usize..failure.at.end as usize;
            assert_eq!((&text[at], &*failure.error.headline), (called, sentence));
            let made = failure.correction.map(|c| c.line);
            assert_eq!(made.as_deref().unwrap_or_default(), right, "{text}");
        }
    }

    #[test]
    fn a_refused_expression_is_the_first_sentence() {
        for (text, sentence) in [
            ("filter(crpp > 1)", "The table has no column `crpp`."),
            (
                "filter(crp + 1)",
                "The rule `crp + 1` must be a logical condition, not a number.",
            ),
            (
                "filter(is_missing(crp, age))",
                "`is_missing()` must take 1 argument, not 2.",
            ),
            (
                "set({a: site + 1})",
                "`a` cannot be computed: `site` must be a number, not a string.",
            ),
            (
                "filter(crp.unit > 1)",
                "`crp` is a number and has no field `unit`.",
            ),
        ] {
            let failure = run(&mut session(), &format!("labs |> {text}")).expect_err(text);
            assert_eq!(failure.error.headline, sentence, "{text}");
            assert_eq!(failure.error.problems.len(), 1, "{text}");
        }
    }

    /// The message of a refusal says what to do in r8's text, where the core has a
    /// function that the shell lacks.
    #[test]
    fn a_refusal_says_what_to_do_in_the_shell() {
        let kinds = "sites = labs |> set({d: age / 1}) |> select([d]) |> rename([\"d\"], [\"age\"])\n\
                     labs |> join(sites, by = [age], how = \"full\")";
        for (text, line) in [
            (
                "labs |> set({age: age / 2})",
                "Suggestion: give the result a new name, such as `age_new`, since a column keeps its type",
            ),
            (
                "labs |> set({age_new: age}) |> set({age: age / 2})",
                "such as `age_new2`,",
            ),
            (
                "labs |> summarize({a: quantile(crp)})",
                "as in `q90: quantile(x, 0.9)`",
            ),
            (
                "labs |> select()",
                "write it as in `labs |> select([id, crp])`",
            ),
            ("labs |> sort()", "Expected: a name of a column"),
            ("labs |> filter()", "Expected: a condition on the columns"),
            (
                "labs |> join(labs, by = [site])",
                "join(labs, y = labs, by = site, suffix_y = \"_y\") appends",
            ),
            (
                "labs |> rename([\"age\"], [\"n\"]) |> join(labs, by = [site])",
                "Suggestion: join(y = labs, by = site, suffix_y = \"_y\") appends",
            ),
            (
                "labs |> summarize({a: quantile(crp)})",
                "`quantile()` must take the values of `crp` and one probability, not the values alone",
            ),
            (
                "labs |> summarize({a: quantile(crp, age)})",
                "a constant or `@name`, not the values of `age`",
            ),
            (
                "labs |> set({a: round(crp, 2)})",
                "write `round(crp * 100) / 100` to round to decimal places",
            ),
            (
                "labs |> filter([1, 2] > crp)",
                "`[1, 2]` is an array of numbers",
            ),
            (
                "labs |> join(labs, by = [site])",
                "`y`, the table that is joined, has 2 columns besides its keys with names that `x` also has.",
            ),
            (
                kinds,
                "a row found only in `y` takes its key from `y`, but key `age` of `x` is",
            ),
            (
                kinds,
                "a join with `how` = \"left\" takes these keys, and leaves out the rows of `y`",
            ),
        ] {
            let failure = run(&mut session(), text).expect_err(text);
            let message = message_text(&failure.error);
            assert!(message.contains(line), "{text}: {message}");
            for other in ["calc(", "to_raven", "NA", "vector"] {
                assert!(!message.contains(other), "{text}: {message}");
            }
        }
    }

    /// `@labs` in an expression holds a table, which no expression takes.
    #[test]
    fn a_table_in_an_expression_is_refused() {
        let failure = run(&mut session(), "labs |> filter(crp > @labs)").unwrap_err();
        assert_eq!(failure.error.code, "session_value_not_constant");
        assert_eq!(
            failure.error.headline,
            "`@labs` must hold one value, a list of values, or a rule, not a table of 4 rows and 3 columns."
        );
    }
}
