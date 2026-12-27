//! The document of a chart of lines, their order and their gaps, and what it refuses.

use std::collections::HashMap;

use crate::ir::Literal;
use crate::table::chart::{Chart, ChartKind, MOST_CATEGORIES};
use crate::table::owned::chart_tests::{
    NONE, doubles, drawn_in_r, factor, first_line, integers, list, remissions, said, table, text,
    texts,
};
use crate::table::owned::{DateTimeColumn, Error, Notes, OwnedColumn, Table};

fn draw(of: &Table, arguments: &[(&str, Literal)]) -> Result<(Chart, Notes), Error> {
    of.draw(ChartKind::Lines, arguments)
}

/// The document of the lines of `y` along `x` with `options`, and what it says.
fn document(of: &Table, x: &str, y: &[&str], options: &[(&str, Literal)]) -> (String, Vec<String>) {
    let mut arguments = vec![("x", text(x)), ("y", list(y))];
    arguments.extend(options.iter().cloned());
    let (chart, notes) = draw(of, &arguments).unwrap_or_else(|e| panic!("{e:#}"));
    (chart.document(), said(&notes))
}

/// The refusal of the lines of `y` along `x` with `options`, its first line.
fn refused(of: &Table, x: &str, y: &[&str], options: &[(&str, Literal)]) -> String {
    first_line(&refusal(of, x, y, options))
}

fn refusal(of: &Table, x: &str, y: &[&str], options: &[(&str, Literal)]) -> Error {
    let mut arguments = vec![("x", text(x)), ("y", list(y))];
    arguments.extend(options.iter().cloned());
    draw(of, &arguments).expect_err("a refusal")
}

const YES: Literal = Literal::Logical(true);

/// The visits of two patients, out of their order.
fn visits() -> Table {
    let day = integers(&[7, 1, 3, 3, 1, 7]);
    let patient = texts(&[Some("b"), Some("b"), Some("b"), Some("a"), Some("a"), None]);
    let crp = doubles(&[1.0, 2.0, f64::NAN, 4.0, 5.0, 6.0]);
    let ldh = integers(&[210, 220, 230, NONE, 250, 260]);
    table(
        vec![
            ("day", day),
            ("patient", patient),
            ("crp", crp),
            ("ldh", ldh),
        ],
        vec![],
    )
}

#[test]
fn a_line_joins_its_rows_in_the_order_of_the_axis() {
    let of = table(
        vec![
            ("day", integers(&[7, 1, 3])),
            ("crp", doubles(&[1.0, 2.0, 0.5])),
        ],
        vec![],
    );
    let (made, said) = document(&of, "day", &["crp"], &[("points", YES)]);
    assert_eq!(
        made,
        r#"{"type":"line","data":{"columns":{"day":[1,3,7],"crp":[2,0.5,1]},"levels":{},"types":{}},"config":{"x":"day","y":["crp"],"xlab":"day","ylab":"crp","points":true}}"#
    );
    assert!(said.is_empty());
}

#[test]
fn a_row_without_a_value_is_a_gap_and_one_without_a_group_is_left_out() {
    let by = [("group", text("patient"))];
    let (made, said) = document(&visits(), "day", &["crp"], &by);
    assert!(
        made.contains(
            r#""columns":{"day":[1,1,3,3,7],"crp":[5,2,4,null,1],"patient":["a","b","a","b","b"]},"levels":{"patient":["a","b"]}"#
        ),
        "{made}"
    );
    assert_eq!(
        said,
        [
            "The chart leaves out 1 of 6 rows, whose value of `patient` is missing.",
            "The chart has a gap at 1 of 5 points, since `crp` is missing."
        ]
    );
    let several = ["crp", "ldh"];
    let (made, said) = document(&visits(), "day", &several, &by);
    assert!(made.contains(r#""y":["crp","ldh"]"#) && !made.contains("ylab"));
    assert_eq!(
        said[1],
        "The chart has a gap at 2 of 10 points, since `crp` or `ldh` is missing."
    );
}

#[test]
fn categories_stand_by_their_levels_or_their_first_rows() {
    let arms = [Some("post"), Some("pre"), Some("late")];
    let of = table(
        vec![
            ("visit", texts(&arms)),
            ("phase", factor(&[2, 1, 3], &["pre", "post", "late"])),
            ("crp", doubles(&[1.0, 2.0, 3.0])),
        ],
        vec![],
    );
    let (by_row, _) = document(&of, "visit", &["crp"], &[]);
    assert!(
        by_row.contains(r#""visit":["post","pre","late"]"#),
        "{by_row}"
    );
    let (by_level, _) = document(&of, "phase", &["crp"], &[]);
    assert!(
        by_level.contains(r#""phase":["pre","post","late"],"crp":[2,1,3]"#),
        "{by_level}"
    );
    // The group and the axis may be one column, whose texts the document holds twice.
    let (same, _) = document(&of, "phase", &["crp"], &[("group", text("phase"))]);
    assert!(same.contains(r#""group":"phase (label)""#), "{same}");
}

#[test]
fn an_axis_has_at_most_a_thousand_categories() {
    let of = |n: usize| {
        let names: Vec<String> = (0..n).map(|i| format!("p{i}")).collect();
        let names: Vec<Option<&str>> = names.iter().map(|t| Some(&**t)).collect();
        let crp = doubles(&vec![1.0; n]);
        table(vec![("patient", texts(&names)), ("crp", crp)], vec![])
    };
    document(&of(MOST_CATEGORIES), "patient", &["crp"], &[]);
    let refused = refused(&of(MOST_CATEGORIES + 1), "patient", &["crp"], &[]);
    assert_eq!(
        refused,
        "`x` must be a column of at most 1,000 distinct values, not `patient`, which has more."
    );
}

#[test]
fn an_axis_of_times_is_in_milliseconds() {
    let day = OwnedColumn::Date(vec![1, 0].into());
    let of = table(vec![("day", day), ("crp", doubles(&[1.0, 2.0]))], vec![]);
    let limits = [("xlim", list(&["1970-01-01", "1970-01-03"]))];
    let (made, _) = document(&of, "day", &["crp"], &limits);
    assert!(
        made.contains(r#""day":[0,86400000],"crp":[2,1]},"levels":{},"types":{"day":"time"}"#)
            && made.contains(r#""xlim":[0,172800000]"#),
        "{made}"
    );
}

/// The hour from 05:00 in UTC on 2026-11-01 and the next are both 01:00 to 02:00 in New York,
/// whose clock is set back between them.
#[test]
fn an_hour_that_a_clock_shows_twice_is_two_hours() {
    const HOUR: i64 = 3_600_000_000;
    let first = 1_793_509_200_000_000;
    let of = |at: Vec<i64>| {
        let crp: Vec<f64> = (0..at.len()).map(|i| i as f64).collect();
        let zone = Some("America/New_York".into());
        let at = DateTimeColumn::new(at.into(), zone).expect("date-times");
        let columns = vec![("at", OwnedColumn::DateTime(at)), ("crp", doubles(&crp))];
        table(columns, vec![])
    };
    // An hourly series from 00:00, its rows out of order.
    let hourly = of([3, 0, 2, 1].map(|h| first + (h - 1) * HOUR).to_vec());
    let (made, said) = document(&hourly, "at", &["crp"], &[]);
    let midnight = 1_793_491_200_000_i64;
    let shown = format!(
        r#""at":[{midnight},{},{}.001,{}],"crp":[1,3,2,0]"#,
        midnight + 3_600_000,
        midnight + 3_600_000,
        midnight + 7_200_000
    );
    assert!(made.contains(&shown), "{made}, {shown}");
    assert!(said.is_empty());
    // The second hour goes back to its own readings.
    let quarters = of([0, 2, 4, 6].map(|q| first + q * HOUR / 4).to_vec());
    let (made, _) = document(&quarters, "at", &["crp"], &[]);
    let (hour, half) = (midnight + 3_600_000, midnight + 5_400_000);
    let shown = format!(r#""at":[{hour},{half},{hour}.001,{half}.001]"#);
    assert!(made.contains(&shown), "{made}, {shown}");
    // One instant is one place.
    assert_eq!(
        refused(&of(vec![first + HOUR; 2]), "at", &["crp"], &[]),
        r#"`data` must be a table with one row for each point of a line, not 2 rows where `at` is "2026-11-01 01:00:00"."#
    );
}

#[test]
fn two_rows_at_one_place_of_a_line_are_refused_with_their_summary() {
    let e = refusal(&visits(), "day", &["crp", "ldh"], &[]);
    let of = format!("{e:#}");
    assert!(
        of.contains(r#"one row for each point of a line, not 2 rows where `day` is 1."#)
            && of.contains(r#"`summarize(calcs(crp = mean(crp), ldh = mean(ldh)), by = "day")`"#),
        "{of}"
    );
    // Zero and negative zero are one place.
    let of = table(
        vec![("x", doubles(&[0.0, -0.0])), ("y", doubles(&[1.0, 2.0]))],
        vec![],
    );
    assert!(refused(&of, "x", &["y"], &[]).contains("2 rows"));
}

#[test]
fn what_does_not_fit_the_axis_or_the_lines_is_refused() {
    let limits = [Literal::Integer(0), Literal::Integer(1)];
    let limits = [("xlim", Literal::List(limits.into()))];
    assert_eq!(
        refused(&visits(), "patient", &["crp"], &limits),
        "`xlim` must be left out where `x` names a column of categories."
    );
    assert_eq!(
        refused(&visits(), "day", &["crp"], &[("stack", YES)]),
        "`stack` must be left out where `area` is left out."
    );
    assert_eq!(
        refused(&visits(), "day", &["patient"], &[]),
        "`y` must be a column of numbers, not `patient`, a character column."
    );
    let empty = table(
        vec![("x", integers(&[1])), ("y", doubles(&[f64::INFINITY]))],
        vec![],
    );
    assert!(refused(&empty, "x", &["y"], &[]).starts_with("`data` must be a table with a row"));
    let n = 101;
    let ids: Vec<i32> = (0..n).collect();
    let many = table(
        vec![
            ("id", integers(&ids)),
            ("day", integers(&vec![1; n as usize])),
            ("crp", integers(&ids)),
        ],
        vec![],
    );
    let e = format!(
        "{:#}",
        refusal(&many, "day", &["crp"], &[("group", text("id"))])
    );
    assert!(
        e.contains("draw one line of the means that `summarize()` gives"),
        "{e}"
    );
}

#[test]
fn filled_lines_stack() {
    let options = [("area", YES), ("stack", YES), ("group", text("patient"))];
    let (made, _) = document(&visits(), "day", &["crp"], &options);
    assert!(made.contains(r#""area":true,"stack":true"#), "{made}");
}

/// The part of the rows of `aml` with the event at each time. rtemis.draw calculates the means
/// itself and leaves them in the order of the rows, where a line here ascends.
#[test]
fn the_points_are_those_of_rtemis_draw() {
    let of = remissions();
    let [
        OwnedColumn::Integer(weeks),
        OwnedColumn::Logical(relapsed),
        ..,
    ] = of.columns()
    else {
        panic!("the columns of the data set");
    };
    let mut means: HashMap<i32, (i32, i32)> = HashMap::new();
    for (&at, &is) in weeks.iter().zip(relapsed.cells().iter()) {
        let of = means.entry(at).or_default();
        *of = (of.0 + is, of.1 + 1);
    }
    let (x, y): (Vec<i32>, Vec<f64>) = means
        .into_iter()
        .map(|(at, (sum, n))| (at, f64::from(sum) / f64::from(n)))
        .unzip();
    let of = table(vec![("x", integers(&x)), ("y", doubles(&y))], vec![]);
    let (made, _) = document(&of, "x", &["y"], &[]);

    let drawn = |quantity| drawn_in_r("line", "all", quantity).into_iter();
    let mut drawn: Vec<_> = (drawn("x").zip(drawn("y")))
        .map(|(x, y)| (x.expect("a time"), y.expect("a mean")))
        .collect();
    drawn.sort_by(|a, b| a.0.total_cmp(&b.0));
    let listed = |of: Vec<String>| format!("[{}]", of.join(","));
    let x = listed(drawn.iter().map(|at| at.0.to_string()).collect());
    let y = listed(drawn.iter().map(|at| at.1.to_string()).collect());
    assert!(
        made.contains(&format!(r#""x":{x},"y":{y}"#)),
        "{made}, {x}, {y}"
    );
}
