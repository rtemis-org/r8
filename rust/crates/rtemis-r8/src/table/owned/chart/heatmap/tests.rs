//! The document of a heatmap, the order of its sides, its empty cells, and what it refuses.

use crate::ir::Literal;
use crate::table::chart::{Chart, ChartKind};
use crate::table::owned::chart_tests::{
    NONE, doubles, drawn_in_r, factor, first_line, integers, said, table, text, texts,
};
use crate::table::owned::{Error, Notes, OwnedColumn, Table};

fn draw(of: &Table, options: &[(&str, Literal)]) -> Result<(Chart, Notes), Error> {
    let mut arguments = vec![("x", text("x")), ("y", text("y")), ("value", text("n"))];
    arguments.extend(options.iter().cloned());
    of.draw(ChartKind::Heatmap, &arguments)
}

fn document(of: &Table, options: &[(&str, Literal)]) -> (String, Vec<String>) {
    let (chart, notes) = draw(of, options).unwrap_or_else(|e| panic!("{e:#}"));
    (chart.document(), said(&notes))
}

fn refused(of: &Table, options: &[(&str, Literal)]) -> String {
    first_line(&draw(of, options).expect_err("a refusal"))
}

const SYMMETRIC: (&str, Literal) = ("symmetric", Literal::Logical(true));

/// The table of the pairs `x` and `y` with the numbers `n`.
fn pairs(x: OwnedColumn, y: OwnedColumn, n: OwnedColumn) -> Table {
    table(vec![("x", x), ("y", y), ("n", n)], vec![])
}

fn names(of: &[&str]) -> OwnedColumn {
    texts(&of.iter().copied().map(Some).collect::<Vec<_>>())
}

#[test]
fn a_cell_has_the_number_of_its_pair() {
    let of = pairs(
        names(&["south", "north", "south"]),
        factor(&[2, 1, 1], &["F", "M"]),
        integers(&[4, 3, 5]),
    );
    let (made, said) = document(&of, &[]);
    assert_eq!(
        made,
        r#"{"type":"heatmap","data":{"values":[[5,3],[4,null]],"row_names":["F","M"],"col_names":["south","north"]},"config":{"xlab":"x","ylab":"y","legend_title":"n","value_digits":0}}"#
    );
    assert!(said.is_empty());
    let (chart, _) = draw(&of, &[]).expect("a chart");
    assert_eq!(chart.to_string(), "heatmap of n by x and y, 3 cells");
}

#[test]
fn an_empty_cell_and_a_row_without_a_name_are_counted() {
    let of = pairs(
        texts(&[Some("a"), Some("a"), None, Some("b")]),
        names(&["u", "v", "u", "u"]),
        doubles(&[0.5, f64::NAN, 1.0, 2.0]),
    );
    let (made, said) = document(&of, &[]);
    assert!(
        made.contains(r#""values":[[0.5,2],[null,null]]"#) && !made.contains("value_digits"),
        "{made}"
    );
    assert_eq!(
        said,
        [
            "The chart leaves out 1 of 4 rows, whose value of `x` is missing.",
            "The chart leaves 1 of 3 cells empty, since `n` is missing."
        ]
    );
}

#[test]
fn a_symmetric_heatmap_has_one_order_and_an_empty_diagonal() {
    // The pairs of a triangle from its last corner, by their first appearance.
    let of = pairs(
        names(&["b", "c", "c"]),
        names(&["a", "b", "a"]),
        doubles(&[0.1, 0.3, 0.2]),
    );
    let (made, _) = document(&of, &[SYMMETRIC]);
    assert!(
        made.contains(
            r#""values":[[null,0.1,0.3],[0.1,null,0.2],[0.3,0.2,null]],"row_names":["b","a","c"],"col_names":["b","a","c"]"#
        ),
        "{made}"
    );
    // Factors of the same levels stand by them, and numbers ascend.
    let levels = ["a", "b", "c"];
    let of = pairs(
        factor(&[2, 3], &levels),
        factor(&[1, 1], &levels),
        doubles(&[0.1, 0.2]),
    );
    let (made, _) = document(&of, &[SYMMETRIC]);
    assert!(made.contains(r#""col_names":["a","b","c"]"#), "{made}");
    let of = pairs(integers(&[10, 9]), integers(&[2, 10]), doubles(&[0.1, 0.2]));
    let (made, _) = document(&of, &[SYMMETRIC]);
    assert!(made.contains(r#""col_names":["2","9","10"]"#), "{made}");
}

#[test]
fn both_orders_of_a_pair_have_one_number() {
    let of = |n: &[f64]| pairs(names(&["a", "b", "a"]), names(&["b", "a", "a"]), doubles(n));
    let (made, _) = document(&of(&[0.5, f64::NAN, 1.0]), &[SYMMETRIC]);
    assert!(made.contains(r#""values":[[1,0.5],[0.5,null]]"#), "{made}");
    document(&of(&[0.5, 0.5, 1.0]), &[SYMMETRIC]);
    assert_eq!(
        refused(&of(&[0.5, 0.25, 1.0]), &[SYMMETRIC]),
        r#"`symmetric` must be left out where the two orders of a pair have different values, such as 0.5 for "a" and "b", and 0.25 for "b" and "a"."#
    );
}

#[test]
fn whole_numbers_on_a_whole_scale_have_no_decimals() {
    let of = pairs(names(&["a"]), names(&["b"]), doubles(&[3.0]));
    let limits = |high: f64| {
        let of = [0.0, high].map(|x| Literal::Double(crate::ir::Double::value(x)));
        ("value_limits", Literal::List(of.into()))
    };
    let (made, _) = document(&of, &[limits(5.0)]);
    assert!(made.contains(r#""zlim":[0,5],"value_digits":0"#), "{made}");
    let (made, _) = document(&of, &[limits(0.5)]);
    assert!(!made.contains("value_digits"), "{made}");
    let (made, _) = document(&of, &[("value_digits", Literal::Integer(1))]);
    assert!(made.contains(r#""value_digits":1"#), "{made}");
}

#[test]
fn what_no_heatmap_draws_is_refused() {
    let of = pairs(names(&["a", "a"]), integers(&[1, 1]), doubles(&[0.1, 0.2]));
    let e = draw(&of, &[]).expect_err("a refusal");
    assert_eq!(
        first_line(&e),
        r#"`data` must be a table with one row for each cell, not 2 rows where `x` is "a" and `y` is 1."#
    );
    assert!(format!("{e:#}").contains(r#"by = ["x", "y"]"#), "{e:#}");
    let of = pairs(names(&["a"]), names(&["b"]), names(&["c"]));
    assert_eq!(
        refused(&of, &[]),
        "`value` must be a column of numbers, not `n`, a character column."
    );
    let of = pairs(names(&["a"]), names(&["b"]), integers(&[NONE]));
    assert!(refused(&of, &[]).starts_with("`data` must be a table with a row"));
    let ids: Vec<i32> = (0..501).collect();
    let of = pairs(integers(&ids), integers(&[1; 501]), integers(&ids));
    assert!(refused(&of, &[]).starts_with("`x` must"));
    // Each side has fewer names than the most, and both together more.
    let half: Vec<i32> = (0..300).collect();
    let other: Vec<i32> = (300..600).collect();
    let of = pairs(integers(&half), integers(&other), integers(&half));
    document(&of, &[]);
    assert!(refused(&of, &[SYMMETRIC]).starts_with("`x` must"));
}

/// The cells of the correlations of `aml` are those that `draw_heatmap()` of rtemis.draw draws of
/// the matrix of `cor()`, but its diagonal.
#[test]
fn the_cells_are_those_of_rtemis_draw() {
    let drawn: Vec<f64> = (drawn_in_r("heatmap", "all", "values").into_iter())
        .map(|x| x.expect("a number"))
        .collect();
    // By row: time, status, and arm.
    let of = pairs(
        names(&["time", "time", "status"]),
        names(&["status", "arm", "arm"]),
        doubles(&[drawn[1], drawn[2], drawn[5]]),
    );
    let (made, _) = document(&of, &[SYMMETRIC]);
    let row = |i: usize| {
        let cell = |j: usize| match i == j {
            true => "null".to_string(),
            false => drawn[i * 3 + j].to_string(),
        };
        format!("[{},{},{}]", cell(0), cell(1), cell(2))
    };
    let values = format!(r#""values":[{},{},{}]"#, row(0), row(1), row(2));
    assert!(made.contains(&values), "{made}, {values}");
}
