//! The document of a histogram, its bins, what it refuses, and what it leaves out.

use crate::access::ColumnFacts;
use crate::canonical::date_days;
use crate::civil;
use crate::ir::{Double, Literal};
use crate::table::chart::{Chart, ChartKind, MOST_GROUPS, milliseconds};
use crate::table::owned::chart_tests::{
    NONE, doubles, factor, first_line, integers, labs, said, table, text, texts,
};
use crate::table::owned::{DateTimeColumn, Error, Notes, OwnedColumn, Table};

fn draw(of: &Table, arguments: &[(&str, Literal)]) -> Result<(Chart, Notes), Error> {
    of.draw(ChartKind::Histogram, arguments)
}

/// The histogram of `x` with `options`.
fn chart(of: &Table, x: &str, options: &[(&str, Literal)]) -> (Chart, Notes) {
    let arguments = [&[("x", text(x))], options].concat();
    draw(of, &arguments).unwrap_or_else(|e| panic!("{e:#}"))
}

/// The edges and the counts of the document of the histogram of one column.
fn bins(cells: OwnedColumn) -> String {
    let (made, _) = chart(&table(vec![("x", cells)], Vec::new()), "x", &[]);
    let document = made.document();
    let (_, data) = document.split_once(r#""data":"#).expect("the data");
    let (data, _) = data.split_once(r#","config""#).expect("the config");
    data.to_string()
}

#[test]
fn a_document_holds_the_edges_and_the_counts_of_each_group() {
    let options = [("bar_mode", text("stack")), ("group", text("site"))];
    let x = table(
        vec![
            ("crp", doubles(&[0.5, 9.0, 3.0, 4.0, 1.0, f64::NAN])),
            (
                "site",
                factor(&[3, 1, 1, NONE, 3, 1], &["b", "unused", "a"]),
            ),
        ],
        vec![ColumnFacts {
            unit: Some("mg/L".into()),
            ..Default::default()
        }],
    );
    let (made, notes) = chart(&x, "crp", &options);
    assert_eq!(
        made.document(),
        r#"{"type":"histogram","data":{"edges":[0,2,4,6,8,10],"samples":[{"name":"b","n":2,"counts":[0,1,0,0,1]},{"name":"a","n":2,"counts":[2,0,0,0,0]}]},"config":{"x":"crp","group":"site","xlab":"crp (mg/L)","ylab":"Count","bar_mode":"stack"}}"#
    );
    assert_eq!(made.to_string(), "histogram of crp by site, 4 values");
    assert_eq!(made.points(), 4);
    assert_eq!(
        said(&notes),
        ["The chart leaves out 2 of 6 rows, whose value of `crp` or `site` is missing."]
    );
    let (made, notes) = chart(&labs(), "crp", &[]);
    assert_eq!(made.to_string(), "histogram of crp, 2 values");
    assert_eq!(
        said(&notes),
        ["The chart leaves out 2 of 4 rows, whose value of `crp` is missing or infinite."]
    );
}

/// A bin holds its lower edge and not its upper one, each edge is the double nearest its
/// decimal text, and a column of one value has a bar with a width.
#[test]
fn the_bins_are_those_of_a_distribution() {
    let whole = |of: &[i32]| bins(integers(of));
    let real = |of: &[f64]| bins(doubles(of));
    let tens: Vec<i32> = (0..=10).flat_map(|i| [i; 10]).collect();
    assert_eq!(
        whole(&tens),
        r#"{"edges":[0,1,2,3,4,5,6,7,8,9,10,11],"samples":[{"n":110,"counts":[10,10,10,10,10,10,10,10,10,10,10]}]}"#
    );
    // A division puts 0.3 below the edge 0.3.
    assert_eq!(
        real(&[0.1, 0.2, 0.3, 0.3, 0.4, 0.5]),
        r#"{"edges":[0.1,0.2,0.3,0.4,0.5,0.6],"samples":[{"n":6,"counts":[1,1,2,1,1]}]}"#
    );
    assert_eq!(
        whole(&[4, 4]),
        r#"{"edges":[4,5],"samples":[{"n":2,"counts":[2]}]}"#
    );
    for (one, edges) in [
        (5.3, "[5,6]"),
        (0.034, "[0.03,0.04]"),
        (120.0, "[100,200]"),
        (1000.0, "[1000,2000]"),
        (-5.3, "[-6,-5]"),
        (-0.0, "[0,1]"),
    ] {
        let data = real(&[one, one]);
        assert_eq!(
            data,
            format!(r#"{{"edges":{edges},"samples":[{{"n":2,"counts":[2]}}]}}"#)
        );
    }
    // The ends of the doubles have edges that a page can read.
    for of in [
        [f64::MAX; 2],
        [f64::MIN; 2],
        [5e-324; 2],
        [f64::MIN, f64::MAX],
    ] {
        let data = real(&of);
        assert!(
            !data.contains("null") && data.contains(r#""n":2"#),
            "{data}"
        );
    }
}

/// `bins` is the most bins of the same rule, for whole numbers at least 1 wide.
#[test]
fn bins_is_the_most_bins() {
    let x = table(
        vec![
            ("n", integers(&[-3, 0, 2, 8])),
            ("x", doubles(&[-1.0, 0.25, 0.5, 1.0])),
        ],
        Vec::new(),
    );
    for (of, most, edges) in [
        ("n", 2, "[-10,0,10]"),
        ("n", 4, "[-5,0,5,10]"),
        ("n", 1000, "[-3,-2,-1,0,1,2,3,4,5,6,7,8,9]"),
        ("x", 2, "[-2,0,2]"),
        ("x", 5, "[-1,-0.5,0,0.5,1,1.5]"),
    ] {
        let (made, _) = chart(&x, of, &[("bins", Literal::Integer(most))]);
        let document = made.document();
        let expected = format!(r#""edges":{edges},"#);
        assert!(document.contains(&expected), "{of} {most}: {document}");
    }
    let (made, _) = chart(&x, "x", &[("bins", Literal::Integer(1000))]);
    assert!(made.document().contains(r#""edges":[-1,-0.995,-0.99,"#));
    for most in [1, 1001] {
        let bins = ("bins", Literal::Integer(most));
        let e = draw(&x, &[("x", text("n")), bins]).expect_err("a refusal");
        assert_eq!(e.code(), "value_problems", "{e:#}");
    }
}

/// The bins of times are those of the calendar, read in the zone of the column, with their
/// edges in milliseconds.
#[test]
fn times_have_the_bins_of_the_calendar() {
    let day = |text: &str| date_days(text) as i32;
    let at = |text: &str| civil::parse(text).expect("a date-time");
    let zoned = |cells: Vec<i64>| {
        OwnedColumn::DateTime(DateTimeColumn::new(cells.into(), Some("Asia/Tokyo".into())).unwrap())
    };
    let visits = ["2026-01-05", "2026-02-09", "2026-05-11", "2026-08-20"].map(day);
    let x = table(
        vec![
            (
                "visit",
                OwnedColumn::Date([&visits[..], &[i32::MIN]].concat().into()),
            ),
            (
                "site",
                texts(&[Some("a"), Some("b"), Some("a"), Some("a"), Some("a")]),
            ),
            (
                "taken",
                zoned(vec![
                    at("2026-01-12T00:30"),
                    at("2026-01-12T04:30"),
                    i64::MIN,
                    i64::MIN,
                    i64::MIN,
                ]),
            ),
            (
                "same",
                OwnedColumn::CivilDatetime(vec![at("2026-01-12T10:32:00"); 5].into()),
            ),
        ],
        Vec::new(),
    );
    let ms = |text: &str| milliseconds(at(text)).to_string();
    let data = |of: &str, options: &[(&str, Literal)]| {
        let document = chart(&x, of, options).0.document();
        let (_, data) = document.split_once(r#""data":"#).expect("the data");
        data.split_once(r#","config""#)
            .expect("the config")
            .0
            .to_string()
    };
    let edges = |of: &[&str]| of.iter().map(|t| ms(t)).collect::<Vec<_>>().join(",");
    // Three quarters, of 90, 91, and 92 days.
    let quarters = edges(&[
        "2026-01-01T00:00",
        "2026-04-01T00:00",
        "2026-07-01T00:00",
        "2026-10-01T00:00",
    ]);
    assert_eq!(
        data("visit", &[("group", text("site"))]),
        format!(
            r#"{{"edges":[{quarters}],"samples":[{{"name":"a","n":3,"counts":[1,1,1]}},{{"name":"b","n":1,"counts":[1,0,0]}}],"types":{{"visit":"time"}}}}"#
        )
    );
    let bins = ("bins", Literal::Integer(8));
    let months: Vec<String> = (1..=9)
        .map(|m| ms(&format!("2026-{m:02}-01T00:00")))
        .collect();
    let of_months = format!(
        r#"{{"edges":[{}],"samples":[{{"n":4,"counts":[1,1,0,0,1,0,0,1]}}],"#,
        months.join(",")
    );
    assert!(
        data("visit", &[bins]).starts_with(&of_months),
        "{of_months}"
    );
    // 00:30 in UTC is 09:30 in Tokyo.
    let hours = edges(&[
        "2026-01-12T09:00",
        "2026-01-12T10:00",
        "2026-01-12T11:00",
        "2026-01-12T12:00",
        "2026-01-12T13:00",
        "2026-01-12T14:00",
    ]);
    assert_eq!(
        data("taken", &[]),
        format!(
            r#"{{"edges":[{hours}],"samples":[{{"n":2,"counts":[1,0,0,0,1]}}],"types":{{"taken":"time"}}}}"#
        )
    );
    // Equal date-times take a bar of the last unit that is not zero.
    let minute = edges(&["2026-01-12T10:32", "2026-01-12T10:33"]);
    assert!(data("same", &[]).starts_with(&format!(r#"{{"edges":[{minute}],"#)));
    let (made, notes) = chart(&x, "taken", &[("normalization", text("percent"))]);
    assert_eq!(made.to_string(), "histogram of taken, 2 values");
    assert!(
        made.document()
            .contains(r#""xlab":"taken (Asia/Tokyo)","ylab":"Percent""#)
    );
    assert_eq!(
        said(&notes),
        ["The chart leaves out 3 of 5 rows, whose value of `taken` is missing."]
    );
}

#[test]
fn the_vertical_axis_says_what_a_bar_is() {
    for (normalization, label) in [
        ("count", "Count"),
        ("probability", "Probability"),
        ("percent", "Percent"),
        ("density", "Density"),
    ] {
        let (made, _) = chart(&labs(), "age", &[("normalization", text(normalization))]);
        let config = format!(r#""ylab":"{label}","normalization":"{normalization}""#);
        assert!(made.document().contains(&config), "{}", made.document());
    }
    let (made, _) = chart(&labs(), "age", &[("ylab", text("Patients"))]);
    assert!(made.document().contains(r#""ylab":"Patients""#));
    assert!(!made.document().contains("Count"));
}

/// The code and the first sentence of each refusal, which hold no cell of a sensitive
/// column.
#[test]
fn what_no_histogram_draws_is_refused() {
    let many: Vec<i32> = (0..=MOST_GROUPS as i32).collect();
    let rows = many.len();
    let x = table(
        vec![
            ("crp", integers(&vec![7007; rows])),
            ("n", integers(&many)),
            ("site", texts(&vec![Some("a"); rows])),
            ("day", OwnedColumn::Date(vec![1; rows].into())),
            ("gone", doubles(&vec![f64::NAN; rows])),
        ],
        vec![ColumnFacts {
            sensitive: true,
            ..Default::default()
        }],
    );
    let sensitive =
        "must be a column that is not sensitive, not `crp`, which the table marks as sensitive.";
    // The column of `x`, the options, the code, and the first sentence.
    type Case<'a> = (&'a str, Vec<(&'a str, Literal)>, &'a str, String);
    let cases: [Case; 9] = [
        ("crp", vec![], "chart_column_sensitive", format!("`x` {sensitive}")),
        (
            "n",
            vec![("group", text("crp"))],
            "chart_column_sensitive",
            format!("`group` {sensitive}"),
        ),
        (
            "site",
            vec![],
            "chart_column_type",
            "`x` must be a column of numbers, dates, or date-times, not `site`, a character column.".into(),
        ),
        (
            "day",
            vec![("normalization", text("density"))],
            "chart_option",
            "`normalization` must be \"count\", \"probability\", or \"percent\" where `x` holds dates or date-times, not \"density\".".into(),
        ),
        (
            "gone",
            vec![],
            "chart_no_points",
            "`data` must be a table with a row in which `gone` is neither missing nor infinite, and it has no such row.".into(),
        ),
        (
            "n",
            vec![("group", text("n"))],
            "chart_groups",
            "`group` must be a column of at most 100 distinct values, not `n`, which has more.".into(),
        ),
        ("m", vec![], "unknown_column", String::new()),
        ("n", vec![("normalization", text("counts"))], "value_problems", String::new()),
        (
            "n",
            vec![("fill_alpha", Literal::Double(Double::value(2.0)))],
            "value_problems",
            String::new(),
        ),
    ];
    for (of, options, code, why) in cases {
        let arguments = [vec![("x", text(of))], options].concat();
        let e = draw(&x, &arguments).expect_err(of);
        assert_eq!(e.code(), code, "{e:#}");
        assert!(why.is_empty() || first_line(&e) == why, "{e:#}");
        assert!(!format!("{e:#}").contains("7007"), "{e:#}");
    }
}
