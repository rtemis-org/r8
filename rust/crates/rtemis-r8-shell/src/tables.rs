//! The functions of tables: each call of the core's operation, and the record
//! of its refusal.

use rtemis_r8::diagnostic::{Diagnostic, Kind, Severity};
use rtemis_r8::rules::calc::expand;
use rtemis_r8::rules::each::{Entry, Naming};
use rtemis_r8::table::join::{How, Join, MustMatch, Relationship};
use rtemis_r8::table::owned::{Assignment, Notes, OwnedView, Settings, TableError, Values};
use rtemis_r8::table::reshape::pivot::Aggregate;
use rtemis_r8_lang::SourceSpan;

use crate::call::Arguments;
use crate::refusal::Refusal;
use crate::session::SYNTAX;
use crate::value::Table;

/// The table that an operation gives, or its refusal with the table that the
/// record of the refusal reads.
type Made<'a> = Result<(Table, Notes), (TableError, &'a Table)>;

/// The result of the function `name` of `a`; `None` for a function that this
/// version does not run.
pub(crate) fn run<'a>(name: &str, a: &'a Arguments) -> Option<Made<'a>> {
    let x = || a.table("x");
    let made = match name {
        "filter" => x().filter(a.condition("rule"), &settings(a)),
        "set" => set(x(), a),
        "sort" => x().sort(&a.strings("by"), &a.strings("descending"), &settings(a)),
        "summarize" => {
            let entries = a.entries("aggregates").iter();
            let entries: Vec<_> = entries
                .map(|(name, expr)| Aggregate {
                    name,
                    expr,
                    ty: None,
                })
                .collect();
            x().summarize(&entries, &a.strings("by"), &settings(a))
        }
        "select" => x().select(&a.strings("columns"), &settings(a)),
        "drop" => x().drop(&a.strings("columns"), &settings(a)),
        "rename" => x().rename(&a.strings("from"), &a.strings("to"), &settings(a)),
        "join" => join(x(), a),
        _ => return None,
    };
    Some(made.map_err(|e| (e, x())))
}

/// The join of `x` and the call's `y`. The declaration has checked each word.
fn join(x: &Table, a: &Arguments) -> Result<(Table, Notes), TableError> {
    let (by, by_y) = (a.strings_given("by"), a.strings_given("by_y"));
    let settings = settings(a);
    let call = Join {
        by: by.as_deref(),
        by_y: by_y.as_deref(),
        how: a.string("how").and_then(How::parse).unwrap_or(How::Left),
        relationship: a
            .string("relationship")
            .and_then(Relationship::parse)
            .unwrap_or(Relationship::ManyToOne),
        must_match: a
            .string("must_match")
            .and_then(MustMatch::parse)
            .unwrap_or(MustMatch::None),
        suffix_y: a.string("suffix_y"),
        memory_limit: settings.memory_limit,
        threads: settings.threads,
        ordered: None,
    };
    x.join(a.table("y"), &call, &settings)
}

/// The settings of a call: the threads that it names, and the built-in values.
fn settings(a: &Arguments) -> Settings {
    let mut settings = Settings::default();
    if let Some(n) = a.integer("n_threads") {
        settings.threads = usize::try_from(n).map_or(1, |n| n.max(1));
    }
    settings
}

// The two functions below do what a method of the core will do: `set()` the
// expansion of `each()` and its refusal, and `refused()` the records of the
// refusals that have a sentence alone.

/// `x` with the columns of the call's record, an entry with `each()` giving a
/// column for each that it selects.
fn set(x: &Table, a: &Arguments) -> Result<(Table, Notes), TableError> {
    let by = a.strings("by");
    let items = a.entries("values");
    let entries: Vec<Entry> = (items.iter())
        .map(|(name, expr)| Entry {
            name: Some(name),
            expr,
            names: None,
        })
        .collect();
    let view = OwnedView::new(x);
    let expanded = expand(view, x.table_type().def(), &by, &entries, Naming::Entries);
    let expanded = expanded.map_err(|why| TableError::NotComputed {
        columns: items.iter().map(|(n, _)| n.to_string()).collect(),
        groups: by.iter().map(ToString::to_string).collect(),
        why: Box::new(why),
        no_rows: false,
    })?;
    let columns = expanded.columns.iter();
    let columns: Vec<_> = columns
        .map(|c| Assignment {
            column: &c.name,
            values: Values::Expr(&c.expr),
            ty: None,
        })
        .collect();
    x.assign(&columns, &by, &settings(a))
}

/// The refusal `error` of the function `name` over `x`, called at `at`.
pub(crate) fn refused(error: &TableError, x: &Table, name: &str, at: SourceSpan) -> Refusal {
    let record = error.record(x, SYNTAX).unwrap_or_else(|| {
        // The refusal of the memory has no code of its own, and that of a table
        // of another declaration has no record.
        let code = error.code();
        let code = code.unwrap_or_else(|| format!("{name}_memory").into());
        let sentence = error.sentence(SYNTAX).unwrap_or_default();
        Diagnostic::new(code, Kind::Value, Severity::Error, sentence)
    });
    Refusal::Record {
        error: Box::new(record),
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
            (
                "labs |> filter(crp > 10) |> select([\"crp\"])",
                "crp: 12 20",
            ),
            // A condition that is missing keeps no row.
            (
                "labs |> filter(age > 50) |> select([\"age\"])",
                "age: 52 61",
            ),
            (
                "labs |> sort([\"site\", \"crp\"], descending = [\"crp\"]) |> drop([\"age\"])",
                "site: a a b b; crp: 12 8 20 4",
            ),
            (
                "labs |> summarize({n: n(), mean_crp: mean(crp)}, by = [\"site\"]) |> sort([\"site\"])",
                "site: a b; n: 2 2; mean_crp: 10 12",
            ),
            (
                "labs |> set({half: crp / 2.0}) |> select([\"half\"])",
                "half: 2 6 10 4",
            ),
            (
                "labs |> rename([\"crp\"], [\"CRP\"]) |> select([\"CRP\"])",
                "CRP: 4 12 20 8",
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
            cells("labs |> set({top: max(crp)}, by = [\"site\"]) |> select([\"top\"])"),
            "top: 20 12 20 12"
        );
        assert_eq!(
            cells("labs |> set({half: each(\"crp\") / 2.0}) |> select([\"crp_half\"])"),
            "crp_half: 2 6 10 4"
        );
    }

    /// A calculation outside a table gives the kind and the value that `set()`
    /// gives a cell.
    #[test]
    fn a_calculation_gives_what_set_gives() {
        for text in [
            "@cutoff * 2",
            "@cutoff / 4",
            "@low * 3",
            "@low + @cutoff",
            "-@cutoff",
            "@cutoff > @low",
            "@cutoff == 10 && missing",
            "floor(@low)",
            "\"a\" == \"b\"",
            "@site",
            "missing",
        ] {
            let mut session = session();
            let given = "cutoff = 10\nlow = 2.5\nsite = \"a\"";
            let all = format!("{given}\nx = {text}\nmade = labs |> set({{x: {text}}})");
            run(&mut session, &all).unwrap_or_else(|e| panic!("{}", message_text(&e.error)));
            let (Some(Value::Constant(x)), Some(Value::Table(t))) =
                (session.get("x"), session.get("made"))
            else {
                panic!("{text}")
            };
            let cells = t.columns().last().expect("the column `x`");
            assert_eq!(
                crate::calculation::constant(cells).as_ref(),
                Some(x),
                "{text}"
            );
        }
    }

    /// Each kind of join, and each word that checks its matches.
    #[test]
    fn a_join_takes_each_of_its_arguments() {
        let join = "labs |> join(sites, by = [\"site\"], suffix_y = \"_s\"";
        for (rest, expected) in [
            ("", "site: b a b a; crp_s: missing 1.5 missing 1.5"),
            (", how = \"inner\"", "site: a a; crp_s: 1.5 1.5"),
            (
                ", how = \"full\"",
                "site: b a b a c; crp_s: missing 1.5 missing 1.5 2.5",
            ),
        ] {
            let text = format!("{join}{rest}) |> select([\"site\", \"crp_s\"])");
            assert_eq!(cells(&text), expected, "{text}");
        }
        let anti = "labs |> join(sites, by = [\"site\"], how = \"anti\") |> select([\"crp\"])";
        assert_eq!(cells(anti), "crp: 4 20");
        let keys = "sites |> rename([\"site\"], [\"id\"]) |> join(labs, by = [\"id\"], \
                    by_y = [\"site\"], how = \"semi\") |> select([\"id\"])";
        let refused = |rest: &str| {
            let failure = run(&mut session(), &format!("{join}{rest})"));
            let failure = failure.expect_err(rest);
            (failure.error.code, failure.at)
        };
        assert_eq!(cells(keys), "id: a");
        let (one_to_one, at) = refused(", relationship = \"one_to_one\"");
        assert_eq!((&*one_to_one, at.start), ("join_relationship", 8));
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
    fn a_table_prints_its_extent() {
        let out = run(&mut session(), "high = labs |> filter(crp > 10)\nhigh");
        assert_eq!(out.unwrap(), "high: 2 rows, 3 columns\n2 rows, 3 columns\n");
    }

    /// The refusal of an operation marks the call and leaves the names as they
    /// were.
    #[test]
    fn a_refused_operation_marks_its_call() {
        for (text, called) in [
            ("labs |> filter(crpp > 10)", "filter"),
            ("labs |> set({a: crpp})", "set"),
            ("labs |> select([\"crpp\"])", "select"),
            ("labs |> sort([\"crp\"], descending = [\"age\"])", "sort"),
            ("labs |> summarize({a: mean(crpp)})", "summarize"),
            ("labs |> filter(labs > 1) |> drop([\"crpp\"])", "filter"),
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
        let kinds = "sites = labs |> set({d: age / 1}) |> select([\"d\"]) |> rename([\"d\"], [\"age\"])\n\
                     labs |> join(sites, by = [\"age\"], how = \"full\")";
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
            ("labs |> select()", "write it as in `select([\"crp\"])`"),
            ("labs |> sort()", "Expected: list of strings: "),
            ("labs |> filter()", "Expected: a condition on the columns"),
            (
                "labs |> join(labs, by = [\"site\"])",
                "join(labs, y = labs, by = [\"site\"], suffix_y = \"_y\") appends",
            ),
            (
                "labs |> rename([\"age\"], [\"n\"]) |> join(labs, by = [\"site\"])",
                "Suggestion: join(y = labs, by = [\"site\"], suffix_y = \"_y\") appends",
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
                "`[1, 2]` is a list of numbers",
            ),
            (
                "labs |> join(labs, by = [\"site\"])",
                "`y` has 2 columns besides its keys with names that `x` also has.",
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
