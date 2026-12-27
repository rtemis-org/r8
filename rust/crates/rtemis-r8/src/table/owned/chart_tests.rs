//! The document of a chart, what it refuses, and what it leaves out.

use std::sync::Arc;

use super::{ColumnNames, DateTimeColumn, Error, FactorColumn, LogicalColumn, OwnedColumn};
use super::{Notes, Table};
use crate::access::ColumnFacts;
use crate::ir::{Double, Literal, build};
use crate::metadata::TableMetadata;
use crate::problem::Neutral;
use crate::table::chart::{Chart, ChartKind, MOST_GROUPS, MOST_POINTS};

pub(super) const NONE: i32 = i32::MIN;

/// The table of `columns`, each with its name, with the facts `facts` of the first ones.
pub(super) fn table(columns: Vec<(&str, OwnedColumn)>, facts: Vec<ColumnFacts>) -> Table {
    let rows = columns[0].1.len();
    let names = Arc::new(columns.iter().map(|(n, _)| *n).collect::<ColumnNames>());
    let count = columns.len();
    let mut metadata = TableMetadata::builder(count);
    for (i, (_, c)) in columns.iter().enumerate() {
        let ty = match c {
            OwnedColumn::Factor(f) => Some(build::factor_of(
                f.levels()[..].into(),
                f.is_ordered(),
                true,
            )),
            OwnedColumn::DateTime(d) => {
                Some(build::posixct(d.zone(), false).and_then(build::option))
            }
            _ => None,
        };
        let ty = ty.map(|t| t.expect("a type"));
        metadata.push(ty, facts.get(i).cloned().unwrap_or_default());
    }
    let columns = columns.into_iter().map(|(_, c)| c).collect();
    Table::new(rows, names, columns, Arc::new(metadata.finish())).expect("a table")
}

pub(super) fn texts(of: &[Option<&str>]) -> OwnedColumn {
    OwnedColumn::Character(of.iter().copied().collect())
}

pub(super) fn integers(of: &[i32]) -> OwnedColumn {
    OwnedColumn::Integer(of.to_vec().into())
}

pub(super) fn doubles(of: &[f64]) -> OwnedColumn {
    OwnedColumn::Double(of.to_vec().into())
}

pub(super) fn factor(codes: &[i32], levels: &[&str]) -> OwnedColumn {
    let levels = levels.iter().map(|l| Box::from(*l)).collect();
    let made = FactorColumn::new(codes.to_vec().into(), levels, false);
    OwnedColumn::Factor(made.expect("a factor"))
}

/// The numbers that rtemis.draw draws of the data set `aml`, those of `quantity` for the
/// group `group` of the chart `chart`, `None` for a missing one: `bench/charts.R` writes them.
pub(super) fn drawn_in_r(chart: &str, group: &str, quantity: &str) -> Vec<Option<f64>> {
    let of = [chart, group, quantity];
    let mut lines = include_str!("chart/rtemis_draw.tsv").lines();
    let line = lines.find(|l| l.split('\t').take(3).eq(of));
    let values = line.expect("a line of the chart").split('\t').skip(3);
    values
        .map(|v| (v != "missing").then(|| v.parse().expect("a number")))
        .collect()
}

/// The remissions of acute myelogenous leukemia of Miller (1981), the data set `aml` of R's
/// package survival.
pub(super) fn remissions() -> Table {
    let weeks = [
        9, 13, 13, 18, 23, 28, 31, 34, 45, 48, 161, 5, 5, 8, 8, 12, 16, 23, 27, 30, 33, 43, 45,
    ];
    let relapsed = [
        1, 1, 0, 1, 1, 0, 1, 1, 0, 1, 0, 1, 1, 1, 1, 1, 0, 1, 1, 1, 1, 1, 1,
    ];
    let arms: Vec<i32> = (0..23).map(|i| if i < 11 { 1 } else { 2 }).collect();
    let unit = ColumnFacts {
        unit: Some("wk".into()),
        ..Default::default()
    };
    let relapsed = LogicalColumn::new(relapsed.to_vec().into()).expect("logical values");
    let columns = vec![
        ("weeks", integers(&weeks)),
        ("relapsed", OwnedColumn::Logical(relapsed)),
        ("arm", factor(&arms, &["Maintained", "Nonmaintained"])),
    ];
    table(columns, vec![unit])
}

pub(super) fn labs() -> Table {
    let unit = ColumnFacts {
        unit: Some("mg/L".into()),
        description: Some("C-reactive protein.".into()),
        ..Default::default()
    };
    table(
        vec![
            ("crp", doubles(&[1.25, f64::NAN, 0.1, f64::INFINITY])),
            ("age", integers(&[40, 52, 61, 33])),
            ("site", factor(&[3, 1, 1, NONE], &["b", "unused", "a"])),
            ("id", texts(&[Some("p\"1"), None, Some("<b>"), Some("p4")])),
        ],
        vec![unit],
    )
}

pub(super) fn text(s: &str) -> Literal {
    Literal::Character(s.into())
}

pub(super) fn list(of: &[&str]) -> Literal {
    Literal::List(of.iter().map(|s| text(s)).collect())
}

fn draw(x: &Table, arguments: &[(&str, Literal)]) -> Result<(Chart, Notes), Error> {
    x.draw(ChartKind::Scatter, arguments)
}

/// The chart of `y` by `x` with `options`.
fn chart(of: &Table, x: &str, y: &[&str], options: &[(&str, Literal)]) -> (Chart, Notes) {
    let mut arguments = vec![("x", text(x)), ("y", list(y))];
    arguments.extend(options.iter().cloned());
    draw(of, &arguments).unwrap_or_else(|e| panic!("{e:#}"))
}

/// The code and the first line of the refusal of the chart of `y` by `x` with `options`.
fn refused(of: &Table, x: &str, y: &[&str], options: &[(&str, Literal)]) -> (String, String) {
    let mut arguments = vec![("x", text(x)), ("y", list(y))];
    arguments.extend(options.iter().cloned());
    let e = draw(of, &arguments).expect_err("a refusal");
    (e.code().to_string(), first_line(&e))
}

/// The first line of a refusal, without its code.
pub(super) fn first_line(e: &Error) -> String {
    let line = e.to_string();
    let code = format!(" [{}]", e.code());
    line.strip_suffix(&code).unwrap_or(&line).into()
}

pub(super) fn said(notes: &Notes) -> Vec<String> {
    let of = notes.diagnostics(&Neutral);
    of.into_iter().map(|d| d.headline).collect()
}

#[test]
fn a_document_holds_the_bound_columns_and_the_options_given() {
    let (made, notes) = chart(
        &labs(),
        "age",
        &["crp"],
        &[("zoom", Literal::Logical(true))],
    );
    assert_eq!(
        made.document(),
        r#"{"type":"scatter","data":{"columns":{"age":[40,61],"crp":[1.25,0.1]},"levels":{},"types":{}},"config":{"x":"age","y":["crp"],"xlab":"age","ylab":"C-reactive protein (mg/L)","zoom":true}}"#
    );
    assert_eq!(made.to_string(), "scatter of crp by age, 2 points");
    assert_eq!(
        said(&notes),
        ["The chart leaves out 2 of 4 points, whose value of `crp` is missing or infinite."]
    );
}

/// The levels that occur stand in their order, and the label of a point is a text of its
/// own, with its quotes escaped.
#[test]
fn a_group_has_its_levels_and_a_label_is_text() {
    let options = [("group", text("site")), ("hover", text("id"))];
    let (made, notes) = chart(&labs(), "age", &["crp"], &options);
    let document = made.document();
    for part in [
        r#""site":["a","b"]"#,
        r#""id":["p\"1","<b>"]"#,
        r#""levels":{"site":["b","a"]}"#,
        r#""group":"site","hover":"id""#,
    ] {
        assert!(document.contains(part), "{part}: {document}");
    }
    assert_eq!(
        said(&notes),
        ["The chart leaves out 2 of 4 points, whose value of `site` or `crp` is missing."]
    );
    // Groups without levels of their own stand in the ascending order of their values, and
    // one of numbers keeps the column that places the points.
    let x = table(
        vec![
            ("n", doubles(&[10.0, 2.0, -0.0, f64::INFINITY, 0.0])),
            ("day", OwnedColumn::Date(vec![1, 0, 0, 1, 1].into())),
            (
                "name",
                texts(&[Some("b"), Some("é"), Some("a"), None, Some("B")]),
            ),
        ],
        Vec::new(),
    );
    for (group, expected) in [
        ("n", r#""n (label)":["0","2","10"]"#),
        ("n", r#""n (label)":["10","2","0","0"]"#),
        ("n", r#""group":"n (label)""#),
        ("day", r#""levels":{"day":["1970-01-01","1970-01-02"]}"#),
        ("name", r#""levels":{"name":["B","a","b","é"]}"#),
    ] {
        let (made, _) = chart(&x, "n", &["n"], &[("group", text(group))]);
        let document = made.document();
        assert!(document.contains(expected), "{expected}: {document}");
    }
    let (made, _) = chart(&labs(), "age", &["crp"], &[("hover", text("age"))]);
    let document = made.document();
    assert!(
        document.contains(r#""age (label)":["40","61"]"#),
        "{document}"
    );
}

/// A date is its milliseconds, and a date-time those of its reading in the zone of the
/// column, which the label of the axis names.
#[test]
fn times_are_milliseconds_of_their_reading() {
    let zone = Some(Arc::from("America/New_York"));
    // 2026-01-02 05:00:00.5 UTC, which reads 00:00:00.5 in New York.
    let at = 1_767_330_000_500_000;
    let times = DateTimeColumn::new(vec![at, i64::MIN].into(), zone).expect("a zone");
    let x = table(
        vec![
            ("day", OwnedColumn::Date(vec![1, NONE].into())),
            ("taken", OwnedColumn::DateTime(times)),
            ("n", integers(&[1, 2])),
            (
                "ok",
                OwnedColumn::Logical(LogicalColumn::new(vec![1, 0].into()).unwrap()),
            ),
        ],
        Vec::new(),
    );
    let (made, _) = chart(&x, "taken", &["n"], &[("group", text("ok"))]);
    let document = made.document();
    for part in [
        r#""taken":[1767312000500]"#,
        r#""types":{"taken":"time"}"#,
        r#""xlab":"taken (America/New_York)""#,
        r#""ok":["true"]"#,
        r#""levels":{"ok":["true"]}"#,
    ] {
        assert!(document.contains(part), "{part}: {document}");
    }
    let limits = ("xlim", list(&["1970-01-01", "1970-01-03 12:00"]));
    let (made, _) = chart(&x, "day", &["n"], &[limits]);
    let document = made.document();
    assert!(document.contains(r#""day":[86400000]"#), "{document}");
    assert!(document.contains(r#""xlim":[0,216000000]"#), "{document}");
    let (code, why) = refused(&x, "day", &["n"], &[("equal_axes", Literal::Logical(true))]);
    assert_eq!(code, "chart_arguments");
    assert_eq!(
        why,
        "`equal_axes` must be left out where `x` holds dates or date-times."
    );
}

/// A point of one series that is missing leaves the others, and each is counted. A row
/// without a point in any series is no row of the document.
#[test]
fn several_columns_of_y_are_several_series() {
    let x = table(
        vec![
            ("age", integers(&[1, 2, 3, 4])),
            ("a", integers(&[1, NONE, 3, NONE])),
            ("b b", integers(&[1, 2, NONE, NONE])),
            ("id", texts(&[None, Some("p2"), Some("p3"), Some("p4")])),
        ],
        Vec::new(),
    );
    let (made, notes) = chart(&x, "age", &["a", "b b"], &[("hover", text("id"))]);
    assert_eq!(made.to_string(), "scatter of a and `b b` by age, 4 points");
    let document = made.document();
    assert!(!document.contains("ylab"));
    let columns = r#"{"age":[1,2,3],"a":[1,null,3],"b b":[1,2,null],"id":["missing","p2","p3"]}"#;
    assert!(document.contains(columns), "{document}");
    assert_eq!(
        said(&notes),
        ["The chart leaves out 4 of 8 points, whose value of `a` or `b b` is missing."]
    );
}

/// No document and no message holds a cell of a sensitive column.
#[test]
fn a_sensitive_column_is_refused_in_every_place() {
    let marked = ColumnFacts {
        sensitive: true,
        ..Default::default()
    };
    let x = table(
        vec![("crp", integers(&[7007, 7008])), ("age", integers(&[1, 2]))],
        vec![marked],
    );
    let of = |place: &'static str| match place {
        "x" => draw(&x, &[("x", text("crp")), ("y", list(&["age"]))]),
        "y" => draw(&x, &[("x", text("age")), ("y", list(&["age", "crp"]))]),
        place => draw(
            &x,
            &[
                ("x", text("age")),
                ("y", list(&["age"])),
                (place, text("crp")),
            ],
        ),
    };
    for place in ["x", "y", "size", "group", "color", "hover"] {
        let e = of(place).expect_err(place);
        assert_eq!(e.code(), "chart_column_sensitive", "{place}");
        assert!(!format!("{e:#}").contains("700"), "{e:#}");
        assert_eq!(
            first_line(&e),
            format!(
                "`{place}` must be a column that is not sensitive, not `crp`, which the table marks as sensitive."
            )
        );
    }
    let (made, _) = chart(&x, "age", &["age"], &[]);
    assert!(!made.document().contains("crp"));
}

#[test]
fn what_no_chart_draws_is_refused() {
    let x = table(
        vec![
            ("age", integers(&[1, 2])),
            ("n", integers(&[-1, 2])),
            ("site", texts(&[Some("a"), Some("b")])),
            ("gone", integers(&[NONE, NONE])),
        ],
        Vec::new(),
    );
    let numbers =
        |a: f64, b: f64| Literal::List([a, b].map(|x| Literal::Double(Double::value(x))).into());
    // The column of `x`, those of `y`, the options, the code, and the first sentence.
    type Case<'a> = (
        &'a str,
        &'a [&'a str],
        Vec<(&'a str, Literal)>,
        &'a str,
        &'a str,
    );
    let cases: [Case; 9] = [
        (
            "site",
            &["n"],
            vec![],
            "chart_column_type",
            "`x` must be a column of numbers, dates, or date-times, not `site`, a character column.",
        ),
        (
            "age",
            &["site"],
            vec![],
            "chart_column_type",
            "`y` must be a column of numbers, not `site`, a character column.",
        ),
        (
            "age",
            &["n"],
            vec![("color", text("site"))],
            "chart_column_type",
            "`color` must be a column of numbers, not `site`, a character column.",
        ),
        (
            "age",
            &["n"],
            vec![("size", text("n"))],
            "chart_option",
            "`size` must be a column of numbers from 0 up, not `n`, which holds a negative number.",
        ),
        (
            "age",
            &["n"],
            vec![("color", text("n")), ("group", text("site"))],
            "chart_arguments",
            "`color` must be left out where `group` is given.",
        ),
        (
            "age",
            &["n", "age"],
            vec![("color", text("n"))],
            "chart_arguments",
            "`color` must be left out where `y` names several columns.",
        ),
        (
            "age",
            &["n"],
            vec![("xlim", numbers(5.0, 2.0))],
            "chart_option",
            "`xlim` must be a list of two numbers, the lower first, not [5, 2].",
        ),
        (
            "age",
            &["gone"],
            vec![],
            "chart_no_points",
            "`data` must be a table with a row in which `age` and `gone` are neither missing nor infinite, and it has no such row.",
        ),
        ("agee", &["n"], vec![], "unknown_column", ""),
    ];
    for (across, up, options, code, why) in cases {
        let found = refused(&x, across, up, &options);
        assert_eq!(found.0, code, "{}", found.1);
        assert!(why.is_empty() || found.1 == why, "{}", found.1);
    }
    let found = refused(
        &x,
        "age",
        &["n"],
        &[("point_alpha", Literal::Double(Double::value(2.0)))],
    );
    assert_eq!(found.0, "value_problems", "{}", found.1);
}

#[test]
fn a_chart_has_a_limit_of_points_and_of_groups() {
    let rows = MOST_POINTS as usize + 1;
    let mut cells = vec![1; rows];
    let of = |cells: &[i32]| table(vec![("a", integers(cells))], Vec::new());
    let (code, why) = refused(&of(&cells), "a", &["a"], &[]);
    assert_eq!(code, "chart_points");
    assert_eq!(
        why,
        "`data` must have at most 1,000,000 rows to draw, not 1,000,001."
    );
    // The count is that of the points, after the rows without one are left out.
    cells[0] = NONE;
    let (made, _) = chart(&of(&cells), "a", &["a"], &[]);
    assert_eq!(made.points(), MOST_POINTS);

    let of = |n: usize| of(&(0..n as i32).collect::<Vec<_>>());
    let group = [("group", text("a"))];
    chart(&of(MOST_GROUPS), "a", &["a"], &group);
    let (code, why) = refused(&of(MOST_GROUPS + 1), "a", &["a"], &group);
    assert_eq!(code, "chart_groups");
    assert_eq!(
        why,
        "`group` must be a column of at most 100 distinct values, not `a`, which has more."
    );
}

/// Every parameter but the table is an option that a chart takes, and has a description.
#[test]
fn each_parameter_is_declared_whole() {
    for kind in ChartKind::ALL {
        assert_eq!(ChartKind::of_function(kind.function()), Some(kind));
        let parameters = kind.parameters();
        assert_eq!(parameters[0].name(), "data");
        for p in parameters {
            let crate::ir::ParamDef::Full(p) = p else {
                panic!("{}", p.name())
            };
            assert!(p.description.ends_with('.'), "{}", p.name);
        }
    }
}
