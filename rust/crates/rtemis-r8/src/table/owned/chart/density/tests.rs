//! The document of densities, their order, their bandwidths, and what they refuse.

use crate::ir::{Double, Literal};
use crate::table::chart::{Chart, ChartKind, Data, DensityCurve, MOST_GROUPS};
use crate::table::owned::chart_tests::{
    NONE, doubles, drawn_in_r, factor, first_line, integers, remissions, said, table, text, texts,
};
use crate::table::owned::{Error, Notes, OwnedColumn, Table};

fn draw(of: &Table, options: &[(&str, Literal)]) -> Result<(Chart, Notes), Error> {
    of.draw(ChartKind::Density, &[&[("x", text("x"))], options].concat())
}

/// The curves of `x` with `options`, the chart, and what it says.
fn drawn(of: &Table, options: &[(&str, Literal)]) -> (Chart, Vec<String>) {
    let (chart, notes) = draw(of, options).unwrap_or_else(|e| panic!("{e:#}"));
    (chart, said(&notes))
}

fn curves(chart: &Chart) -> &[DensityCurve] {
    match &chart.0.data {
        Data::Densities(curves) => curves,
        other => panic!("{other:?}"),
    }
}

fn refused(of: &Table, options: &[(&str, Literal)]) -> String {
    first_line(&draw(of, options).expect_err("a refusal"))
}

fn of(x: OwnedColumn, g: OwnedColumn) -> Table {
    table(vec![("x", x), ("g", g)], vec![])
}

fn group() -> (&'static str, Literal) {
    ("group", text("g"))
}

fn double(name: &'static str, x: f64) -> (&'static str, Literal) {
    (name, Literal::Double(Double::value(x)))
}

#[test]
fn a_document_holds_a_curve_for_each_group() {
    let x = doubles(&[1.0, 2.0, 4.0, 8.0, 9.0, f64::NAN, 5.0, f64::INFINITY]);
    let g = factor(&[2, 2, 1, 1, 1, 1, NONE, 1], &["b", "a"]);
    let (made, notes) = drawn(&of(x, g), &[group(), ("mode", text("ridge"))]);
    let names: Vec<_> = curves(&made).iter().map(|c| (&*c.name, c.n)).collect();
    assert_eq!(names, [("b", 3), ("a", 2)]);
    assert_eq!(made.to_string(), "density of x by g, 5 values");
    assert_eq!(
        notes,
        ["The chart leaves out 3 of 8 rows, whose value of `x` or `g` is missing or infinite."]
    );
    let document = made.document();
    let config = r#""config":{"x":"x","group":"g","xlab":"x","ylab":"Density","mode":"ridge"}}"#;
    assert!(document.ends_with(config), "{document}");
    let start = r#"{"type":"density","data":{"samples":[{"name":"b","n":3,"x":["#;
    assert!(document.starts_with(start), "{document}");
    let (made, _) = drawn(&of(integers(&[1, 2, 4]), integers(&[1; 3])), &[]);
    assert_eq!(curves(&made)[0].name, "x");
}

#[test]
fn a_bandwidth_widens_every_curve() {
    let x = of(doubles(&[1.0, 2.0, 4.0]), integers(&[1, 1, 1]));
    let ends = |options: &[(&str, Literal)]| {
        let (made, _) = drawn(&x, options);
        let x = &curves(&made)[0].x;
        (x[0], x[511])
    };
    assert_eq!(ends(&[double("bandwidth", 1.0)]), (-2.0, 7.0));
    let both = [double("bandwidth", 1.0), double("adjust", 2.0)];
    assert_eq!(ends(&both), (-5.0, 10.0));
}

#[test]
fn a_group_with_one_value_has_no_curve() {
    let x = doubles(&[1.0, 2.0, 4.0, 3.0, 3.0, 7.0]);
    let x = of(x, texts(&["a", "a", "a", "b", "b", "c"].map(Some)));
    let (made, notes) = drawn(&x, &[group()]);
    assert_eq!(curves(&made).len(), 1);
    assert_eq!(made.points(), 3);
    assert_eq!(
        notes,
        [
            "The chart has no curve for 2 of 3 groups, such as \"b\", since all its rows have one value of `x`."
        ]
    );
    // A bandwidth of the call gives each a curve.
    let (made, notes) = drawn(&x, &[group(), double("bandwidth", 0.5)]);
    assert_eq!((curves(&made).len(), notes.len()), (3, 0));
}

#[test]
fn the_curves_stand_by_the_mean_or_the_median_of_their_groups() {
    let x = doubles(&[1.0, 1.0, 9.0, 2.0, 2.5, 3.0]);
    let x = of(x, texts(&["a", "a", "a", "b", "b", "b"].map(Some)));
    let first = |order: &str| {
        let (made, _) = drawn(&x, &[group(), ("order", text(order))]);
        curves(&made)[0].name.clone()
    };
    assert_eq!(
        [first("input"), first("mean"), first("median")],
        ["a", "a", "b"]
    );
}

#[test]
fn what_has_no_density_is_refused() {
    let one = of(doubles(&[2.0, 2.0]), texts(&["a", "b"].map(Some)));
    assert_eq!(
        refused(&one, &[]),
        "`x` must be a column of at least 2 distinct values, not `x`, which has 1 distinct value."
    );
    assert_eq!(
        refused(&one, &[group()]),
        "`x` must be a column whose groups have at least 2 distinct values, not `x`, which has 1 distinct value in each group."
    );
    let days = of(OwnedColumn::Date(vec![1, 2].into()), integers(&[1, 2]));
    assert_eq!(
        refused(&days, &[]),
        "`x` must be a column of numbers, not `x`, a date column."
    );
    let missing = of(doubles(&[f64::NAN]), integers(&[1]));
    assert!(refused(&missing, &[]).starts_with("`data` must be a table with a row"));
    let ids: Vec<i32> = (0..=MOST_GROUPS as i32).collect();
    let many = of(integers(&ids), integers(&ids));
    assert!(refused(&many, &[group()]).starts_with("`group` must be a column of at most 100"));
}

/// The densities of the times of `aml` are those that `draw_density()` of rtemis.draw draws. R
/// approximates a density on 1,024 bins over the curve and some bandwidths past it.
#[test]
fn the_curves_are_those_of_rtemis_draw() {
    let options = [("x", text("weeks")), ("group", text("arm"))];
    let (made, _) =
        (remissions().draw(ChartKind::Density, &options)).unwrap_or_else(|e| panic!("{e:#}"));
    assert_eq!(curves(&made).len(), 2);
    for curve in curves(&made) {
        for (quantity, made) in [("x", &curve.x), ("y", &curve.y)] {
            let drawn = drawn_in_r("density", &curve.name, quantity);
            let made: Vec<f64> = made.iter().copied().step_by(20).collect();
            assert_eq!(made.len(), drawn.len());
            let largest = made.iter().fold(0.0, |a: f64, b| a.max(b.abs()));
            for (a, b) in made.iter().zip(drawn) {
                let b = b.expect("a number");
                assert!((a - b).abs() < 1e-3 * largest, "{quantity}: {a} {b}");
            }
        }
    }
}
