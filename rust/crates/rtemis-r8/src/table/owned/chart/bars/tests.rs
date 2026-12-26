//! The document of a chart of bars, its order, what it refuses, and what it leaves out.

use crate::access::ColumnFacts;
use crate::ir::{Double, Literal};
use crate::table::chart::{Chart, ChartKind, MOST_CATEGORIES};
use crate::table::owned::chart_tests::{
    NONE, doubles, factor, first_line, integers, said, table, text, texts,
};
use crate::table::owned::{Error, Notes, OwnedColumn, Table};

fn draw(of: &Table, arguments: &[(&str, Literal)]) -> Result<(Chart, Notes), Error> {
    of.draw(ChartKind::Bars, arguments)
}

/// The chart of the bars of `category` with `options`.
fn chart(of: &Table, category: &str, options: &[(&str, Literal)]) -> (Chart, Notes) {
    let arguments = [&[("category", text(category))], options].concat();
    draw(of, &arguments).unwrap_or_else(|e| panic!("{e:#}"))
}

fn visits() -> Table {
    let unit = ColumnFacts {
        unit: Some("mg/L".into()),
        ..Default::default()
    };
    table(
        vec![
            ("crp", doubles(&[4.5, 2.0, f64::NAN, -1.0, 7.0])),
            (
                "site",
                texts(&[
                    Some("south"),
                    Some("north"),
                    Some("east"),
                    Some("west"),
                    None,
                ]),
            ),
            ("sex", factor(&[2, 1, 2, 2, 1], &["m", "f"])),
        ],
        vec![unit],
    )
}

/// Bars of values stand in the order of the rows, and a side takes the label of its role.
#[test]
fn a_bar_has_the_value_of_its_row() {
    let value = ("value", text("crp"));
    let (made, notes) = chart(&visits(), "site", std::slice::from_ref(&value));
    assert_eq!(
        made.document(),
        r#"{"type":"bar","data":{"columns":{"site":["south","north","west"],"crp":[4.5,2,-1]},"levels":{},"types":{}},"config":{"x":"site","y":["crp"],"xlab":"site","ylab":"crp (mg/L)"}}"#
    );
    assert_eq!(made.to_string(), "bar chart of crp by site, 3 bars");
    assert_eq!(
        said(&notes),
        ["The chart leaves out 2 of 5 rows, whose value of `site` or `crp` is missing."]
    );
    let limits = Literal::List([0, 10].map(Literal::Integer).into());
    let options = [
        value,
        ("horizontal", Literal::Logical(true)),
        ("category_label", text("Hospital")),
        ("value_limits", limits),
        ("order", text("decreasing")),
    ];
    let (made, _) = chart(&visits(), "site", &options);
    let document = made.document();
    let (_, config) = document.split_once(r#""config":"#).expect("the config");
    assert_eq!(
        config,
        r#"{"x":"site","y":["crp"],"xlab":"crp (mg/L)","ylab":"Hospital","ylim":[0,10],"horizontal":true,"order":"decreasing"}}"#
    );
}

/// Without a column of values a bar counts rows, in the order of a factor's levels, or
/// else in the ascending order of the values. A pair without a row has no bar.
#[test]
fn a_bar_without_a_value_counts_rows() {
    let x = table(
        vec![
            ("arm", factor(&[3, 1, 1, 3, 3, NONE], &["b", "unused", "a"])),
            ("year", integers(&[2026, 2025, 2026, 2026, 2025, 2026])),
            ("n", integers(&[1, 1, 1, 1, 1, 1])),
        ],
        Vec::new(),
    );
    let (made, notes) = chart(&x, "arm", &[]);
    assert_eq!(
        made.document(),
        r#"{"type":"bar","data":{"columns":{"arm":["b","a"],"n":[2,3]},"levels":{},"types":{}},"config":{"x":"arm","y":["n"],"xlab":"arm","ylab":"Count"}}"#
    );
    assert_eq!(made.to_string(), "bar chart of rows by arm, 2 bars");
    assert_eq!(
        said(&notes),
        ["The chart leaves out 1 of 6 rows, whose value of `arm` is missing."]
    );
    let (made, _) = chart(&x, "year", &[("group", text("arm"))]);
    assert_eq!(
        made.to_string(),
        "bar chart of rows by year and arm, 4 bars"
    );
    let document = made.document();
    let data = r#"{"columns":{"year":["2025","2025","2026","2026"],"n":[1,1,1,2],"arm":["b","a","b","a"]},"levels":{"arm":["b","a"]},"types":{}}"#;
    assert!(document.contains(data), "{document}");
    // The counts keep a name of their own beside a column `n`.
    let (made, _) = chart(&x, "n", &[]);
    let document = made.document();
    assert!(
        document.contains(r#"{"n":["1"],"n (label)":[6]}"#),
        "{document}"
    );
}

#[test]
fn what_no_bars_draw_is_refused() {
    let rows = MOST_CATEGORIES + 1;
    let ids: Vec<String> = (0..rows).map(|i| format!("p{i}")).collect();
    let ids: Vec<Option<&str>> = ids.iter().map(|i| Some(i.as_str())).collect();
    let sites: Vec<Option<&str>> = (0..rows).map(|i| Some(["a", "b"][i % 2])).collect();
    let x = table(
        vec![
            ("crp", integers(&vec![7007; rows])),
            ("id", texts(&ids)),
            ("site", texts(&sites)),
            ("n", integers(&(0..rows as i32).collect::<Vec<_>>())),
            ("day", OwnedColumn::Date(vec![1; rows].into())),
        ],
        vec![ColumnFacts {
            sensitive: true,
            ..Default::default()
        }],
    );
    let sensitive =
        "must be a column that is not sensitive, not `crp`, which the table marks as sensitive.";
    let number = |x: f64| Literal::Double(Double::value(x));
    // The category, the other options, the code, and the first sentence.
    type Case<'a> = (&'a str, &'a [(&'a str, Literal)], &'a str, String);
    let cases: [Case; 8] = [
        (
            "crp",
            &[],
            "chart_column_sensitive",
            format!("`category` {sensitive}"),
        ),
        (
            "site",
            &[("value", text("crp"))],
            "chart_column_sensitive",
            format!("`value` {sensitive}"),
        ),
        (
            "site",
            &[("value", text("day"))],
            "chart_column_type",
            "`value` must be a column of numbers, not `day`, a date column.".into(),
        ),
        (
            "id",
            &[],
            "chart_groups",
            "`category` must be a column of at most 1,000 distinct values, not `id`, which has more.".into(),
        ),
        (
            "site",
            &[("group", text("n"))],
            "chart_groups",
            "`group` must be a column of at most 100 distinct values, not `n`, which has more.".into(),
        ),
        (
            "site",
            &[("value", text("n"))],
            "chart_rows",
            "`data` must be a table with one row for each bar, not 501 rows where `site` is \"a\".".into(),
        ),
        (
            "site",
            &[("value_limits", Literal::List([number(5.0), number(1.0)].into()))],
            "chart_option",
            "`value_limits` must be a list of two numbers, the lower first, not [5, 1].".into(),
        ),
        ("sites", &[], "unknown_column", String::new()),
    ];
    for (category, options, code, why) in cases {
        let arguments = [&[("category", text(category))], options].concat();
        let e = draw(&x, &arguments).expect_err(category);
        assert_eq!(e.code(), code, "{e:#}");
        assert!(why.is_empty() || first_line(&e) == why, "{e:#}");
        assert!(!format!("{e:#}").contains("7007"), "{e:#}");
    }
}
