//! The rows at the extremes of columns, over a table and over its groups.

use crate::access::is_na_real;
use crate::memory::MemoryLimit;
use crate::table::owned::chart_tests::{NONE, doubles, factor, first_line, integers, table, texts};
use crate::table::owned::{
    DateTimeColumn, Error, FactorColumn, LogicalColumn, OwnedColumn, Settings, Table,
};

const NA: f64 = f64::from_bits(crate::abi::NA_DOUBLE_BITS);

fn rows(x: &Table, columns: &[&str], by: &[&str]) -> Vec<u32> {
    let rows = x.rows_at_extremes(columns, by, None, &Settings::default());
    rows.unwrap_or_else(|e| panic!("{e:#}"))
}

/// The code and the first line of a refusal.
fn said(of: Result<Vec<u32>, Error>) -> (String, String) {
    let e = of.expect_err("a refusal");
    (e.code().to_string(), first_line(&e))
}

fn labs() -> Table {
    table(
        vec![
            ("x", doubles(&[5.0, NA, 1.0, 9.0, 1.0, 9.0, f64::NAN, 3.0])),
            ("n", integers(&[NONE, 7, 7, 7, 2, 8, 0, NONE])),
            ("site", factor(&[1, 1, 1, 2, 2, 2, 1, NONE], &["b", "a"])),
            ("half", integers(&[1, 1, 1, 1, 2, 2, 2, 2])),
        ],
        Vec::new(),
    )
}

#[test]
fn the_first_of_equal_extremes_is_given_once() {
    let of = labs();
    assert_eq!(rows(&of, &["x"], &[]), [2, 3]);
    assert_eq!(rows(&of, &["n"], &[]), [5, 6]);
    assert_eq!(rows(&of, &["x", "n"], &[]), [2, 3, 5, 6]);
    assert_eq!(rows(&of, &["n", "x"], &[]), [2, 3, 5, 6]);
    assert!(rows(&of, &[], &["site"]).is_empty());
}

#[test]
fn only_the_rows_given_are_read() {
    let of = labs();
    let among = |rows: &[u32], by: &[&str]| {
        of.rows_at_extremes(&["x"], by, Some(rows), &Settings::default())
            .unwrap()
    };
    // The cells 5, 1, and 3 of the rows 0, 4, and 7, in any order.
    assert_eq!(among(&[7, 0, 4], &[]), [0, 4]);
    assert_eq!(among(&[7, 0, 4, 0], &["site"]), [0, 4, 7]);
    assert!(among(&[], &["site"]).is_empty());
    let outside = of.rows_at_extremes(&["x"], &[], Some(&[8]), &Settings::default());
    assert_eq!(said(outside).0, "index_out_of_range");
}

#[test]
fn each_group_has_its_extremes_and_a_missing_key_is_a_group() {
    let of = labs();
    // The rows 0, 1, 2, and 6; 3, 4, and 5; and 7.
    assert_eq!(rows(&of, &["x"], &["site"]), [0, 2, 3, 4, 7]);
    // The row 7 has no number in `n`.
    assert_eq!(rows(&of, &["n"], &["site"]), [1, 4, 5, 6]);
    // The rows 0, 1, and 2; 3; 4 and 5; 6; and 7.
    assert_eq!(rows(&of, &["x"], &["site", "half"]), [0, 2, 3, 4, 5, 7]);
}

#[test]
fn cells_that_are_missing_or_nan_give_no_row() {
    let of = table(
        vec![
            ("none", doubles(&[NA, f64::NAN, NA])),
            ("ends", doubles(&[f64::INFINITY, 0.0, f64::NEG_INFINITY])),
            ("zero", doubles(&[0.0, -0.0, 0.0])),
        ],
        Vec::new(),
    );
    assert!(rows(&of, &["none"], &[]).is_empty());
    assert_eq!(rows(&of, &["ends"], &[]), [0, 2]);
    assert_eq!(rows(&of, &["zero"], &[]), [0]);
    let empty = of.take(&[], &Settings::default()).unwrap().0;
    assert!(rows(&empty, &["ends"], &[]).is_empty());
    assert!(rows(&empty, &["ends"], &["zero"]).is_empty());
}

#[test]
fn the_extremes_of_many_groups_are_those_of_each_group_read_alone() {
    let n = 20_000;
    let cell = |i: usize, by: usize, of: usize| (i.wrapping_mul(by) >> 3) % of;
    let x: Vec<f64> = (0..n)
        .map(|i| match cell(i, 7_919, 50) {
            0 => NA,
            1 => f64::NAN,
            _ => cell(i, 104_729, 900) as f64 - 450.0,
        })
        .collect();
    let day: Vec<i32> = (0..n).map(|i| cell(i, 15_485_863, 700) as i32).collect();
    let g: Vec<i32> = (0..n).map(|i| cell(i, 32_452_843, 300) as i32).collect();
    let mut want = std::collections::BTreeSet::new();
    for k in 0..300 {
        let of: Vec<usize> = (0..n).filter(|&i| g[i] == k).collect();
        let first = |is: &dyn Fn(usize, usize) -> bool, cells: &[usize]| {
            cells
                .iter()
                .copied()
                .reduce(|a, b| if is(b, a) { b } else { a })
        };
        let numbers: Vec<usize> = of.iter().copied().filter(|&i| !x[i].is_nan()).collect();
        want.extend(first(&|a, b| x[a] < x[b], &numbers));
        want.extend(first(&|a, b| x[a] > x[b], &numbers));
        want.extend(first(&|a, b| day[a] < day[b], &of));
        want.extend(first(&|a, b| day[a] > day[b], &of));
    }
    let want: Vec<u32> = want.into_iter().map(|i| i as u32).collect();
    assert!(x.iter().any(|&v| is_na_real(v)));
    let of = table(
        vec![
            ("x", doubles(&x)),
            ("day", OwnedColumn::Date(day.into())),
            ("g", integers(&g)),
        ],
        Vec::new(),
    );
    assert_eq!(rows(&of, &["x", "day"], &["g"]), want);
}

#[test]
fn each_kind_with_an_order_has_extremes_and_another_is_refused() {
    let levels = ["low", "mid", "high"].map(Box::from);
    let grade = FactorColumn::new(vec![2, 3, NONE, 1].into(), levels.into(), true);
    let instants = vec![0i64, 9, i64::MIN, -9];
    let at = DateTimeColumn::new(instants.clone().into(), Some("UTC".into()));
    let seen = LogicalColumn::new(vec![1, 0, 1, 0].into());
    let of = table(
        vec![
            ("grade", OwnedColumn::Factor(grade.unwrap())),
            ("day", OwnedColumn::Date(vec![0, 9, NONE, -9].into())),
            ("at", OwnedColumn::DateTime(at.unwrap())),
            ("civil", OwnedColumn::CivilDatetime(instants.into())),
            ("site", factor(&[1, 2, 1, NONE], &["b", "a"])),
            ("name", texts(&[Some("a"), None, None, None])),
            ("seen", OwnedColumn::Logical(seen.unwrap())),
        ],
        Vec::new(),
    );
    for name in ["grade", "day", "at", "civil"] {
        assert_eq!(rows(&of, &[name], &[]), [1, 3], "{name}");
    }
    let settings = Settings::default();
    let must = "`columns` must name columns of numbers, dates, or date-times, or ordered factors";
    for (name, held) in [
        ("site", "a factor"),
        ("name", "a character"),
        ("seen", "a logical"),
    ] {
        assert_eq!(
            said(of.rows_at_extremes(&["day", name], &[], None, &settings)),
            (
                "extreme_column_type".to_string(),
                format!("{must}, not `{name}`, {held} column.")
            )
        );
    }
    let code =
        |columns: &[&str], by: &[&str]| said(of.rows_at_extremes(columns, by, None, &settings)).0;
    assert_eq!(code(&["dayy"], &[]), "unknown_column");
    assert_eq!(code(&["day"], &["sit"]), "unknown_column");
    assert_eq!(code(&["day", "day"], &[]), "index_repeated");
    let small = settings.with_memory_limit(MemoryLimit::Bytes(8));
    assert!(of.rows_at_extremes(&["day"], &[], None, &small).is_err());
    assert!(
        of.rows_at_extremes(&["day"], &["site"], None, &small)
            .is_err()
    );
}
