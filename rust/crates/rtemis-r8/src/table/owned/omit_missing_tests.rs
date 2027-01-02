//! `omit_missing()`, `require_nonmissing()`, and `n_nonmissing()` beside the operations that
//! state the same in other words, over tables and arrays of random cells.

use std::sync::Arc;

use super::{
    Aggregate, ArrayValue, ColumnNames, DateTimeColumn, LogicalColumn, OwnedColumn, Settings,
    Table, TextColumn,
};
use crate::access::ColumnFacts;
use crate::metadata::TableMetadata;
use crate::rules::{ExprPlace, NoSession, parse};

/// A generator of the tests: xorshift from `seed`.
fn draws(mut s: u64) -> impl FnMut(u64) -> u64 {
    move |below| {
        s ^= s << 13;
        s ^= s >> 7;
        s ^= s << 17;
        (s >> 32) % below
    }
}

/// The columns `x`, doubles with `NaN`, `n`, integers, `s`, strings, `b`, logicals, `d`,
/// dates, `t`, date-times, and `g`, integers without a missing one, of `n` rows, of which
/// `share` in 10 are missing.
fn columns(n: usize, share: u64, seed: u64) -> Vec<(&'static str, OwnedColumn)> {
    let mut next = draws(seed);
    let mut cells = |to: u64| -> Vec<Option<u64>> {
        let one = |_| (next(10) >= share).then(|| next(to));
        (0..n).map(one).collect()
    };
    let whole = |x: &[Option<u64>]| -> Vec<i32> {
        x.iter().map(|x| x.map_or(i32::MIN, |x| x as i32)).collect()
    };
    let na = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
    let double = |x: &Option<u64>| match x {
        None => na,
        Some(0) => f64::NAN,
        Some(x) => *x as f64 / 8.0,
    };
    let long = |x: &Option<u64>| x.map_or(i64::MIN, |x| x as i64 * 1_000_000);
    let text = |x: Option<u64>| x.map(|x| format!("s{x}"));
    let x: Vec<f64> = cells(40).iter().map(double).collect();
    let integers = whole(&cells(9));
    let texts: Vec<Option<String>> = cells(5).into_iter().map(text).collect();
    let logicals = LogicalColumn::new(whole(&cells(2)).into()).expect("logicals");
    let days = whole(&cells(30));
    let times: Vec<i64> = cells(30).iter().map(long).collect();
    let times = DateTimeColumn::new(times.into(), Some("UTC".into())).expect("date-times");
    let groups: Vec<i32> = (0..n).map(|i| (i * i % 7) as i32).collect();
    vec![
        ("x", OwnedColumn::Double(x.into())),
        ("n", OwnedColumn::Integer(integers.into())),
        (
            "s",
            OwnedColumn::Character(TextColumn::from_iter(texts.iter().map(|x| x.as_deref()))),
        ),
        ("b", OwnedColumn::Logical(logicals)),
        ("d", OwnedColumn::Date(days.into())),
        ("t", OwnedColumn::DateTime(times)),
        ("g", OwnedColumn::Integer(groups.into())),
    ]
}

fn table(columns: &[(&str, OwnedColumn)]) -> Table {
    let mut meta = TableMetadata::builder(columns.len());
    for (_, c) in columns {
        meta.push(c.stored_type(), ColumnFacts::default());
    }
    let names = Arc::new(ColumnNames::from_iter(columns.iter().map(|c| c.0)));
    let rows = columns[0].1.len();
    let cells = columns.iter().map(|c| c.1.clone()).collect();
    Table::new(rows, names, cells, Arc::new(meta.finish())).expect("a table")
}

/// The cells of `x`, in which two `NaN` are one text and a missing double is another.
fn shown(x: &OwnedColumn) -> String {
    match x {
        OwnedColumn::Double(x) => {
            let cell = |x: &f64| match crate::access::is_na_real(*x) {
                true => "missing".to_string(),
                false => format!("{x:?}"),
            };
            x.iter().map(cell).collect::<Vec<_>>().join(" ")
        }
        x => format!("{x:?}"),
    }
}

/// The value of `text` over the rows of `x`, for each group of `by`.
fn summary(x: &Table, text: &str, by: &[&str]) -> String {
    let expr = parse(text, ExprPlace::Calculation, &NoSession).expect(text);
    let (name, ty) = ("v", None);
    let entry = Aggregate {
        name,
        expr: &expr,
        ty,
    };
    let made = x.summarize(&[entry], by, &Settings::default());
    let (made, _) = made.unwrap_or_else(|e| panic!("{text}: {e:?}"));
    shown(made.columns().last().expect("the value"))
}

/// The value of `text` over the arrays `x`.
fn of_arrays(x: &[(&str, ArrayValue)], text: &str) -> ArrayValue {
    let expr = parse(text, ExprPlace::Arrays, &NoSession).expect(text);
    let names: Vec<_> = x.iter().map(|(n, x)| (*n, x)).collect();
    let made = ArrayValue::calculate(&expr, &names, &Settings::default());
    made.unwrap_or_else(|e| panic!("{text}: {e:?}")).0
}

/// The aggregates that leave missing values out, each with the columns that it takes.
const AGGREGATES: [(&str, &[&str]); 12] = [
    ("sum", &["x", "n"]),
    ("mean", &["x", "n"]),
    ("median", &["x", "n"]),
    ("sd", &["x", "n"]),
    ("variance", &["x", "n"]),
    ("quantile", &["x", "n"]),
    ("min", &["x", "n", "d", "t"]),
    ("max", &["x", "n", "d", "t"]),
    ("first", &["x", "n", "s", "b", "d", "t"]),
    ("last", &["x", "n", "s", "b", "d", "t"]),
    ("n_distinct", &["x", "n", "s", "b", "d", "t"]),
    ("count", &["b"]),
];

#[test]
fn an_aggregate_of_the_values_without_the_missing_ones_skips_them() {
    for (k, (n, share)) in [
        (0, 0),
        (1, 10),
        (7, 10),
        (50, 0),
        (300, 3),
        (5000, 1),
        (400, 9),
    ]
    .into_iter()
    .enumerate()
    {
        let cells = columns(n, share, 0x243f_6a88_85a3_08d3 + k as u64);
        let x = table(&cells);
        let arrays: Vec<_> = (cells.iter())
            .map(|(name, x)| (*name, ArrayValue::array(x.clone())))
            .collect();
        for (f, of) in AGGREGATES {
            for c in of {
                let p = if f == "quantile" { ", 0.3" } else { "" };
                let omits = format!("{f}(omit_missing({c}){p})");
                let skips = format!("{f}({c}{p}, skip_missing = true)");
                for by in [&[][..], &["g"]] {
                    let (a, b) = (summary(&x, &omits, by), summary(&x, &skips, by));
                    assert_eq!(a, b, "{omits} by {by:?} of {n} rows");
                }
                // No array has rows to count.
                if f != "count" {
                    let (a, b) = (of_arrays(&arrays, &omits), of_arrays(&arrays, &skips));
                    assert_eq!(shown(a.cells()), shown(b.cells()), "{omits} of {n} items");
                }
            }
        }
        for c in ["x", "n", "s", "b", "d", "t"] {
            let counted = format!("n_nonmissing({c})");
            for by in [&[][..], &["g"]] {
                let present = summary(&x, &format!("n() - n_missing({c})"), by);
                assert_eq!(summary(&x, &counted, by), present, "{counted} of {n} rows");
                let kept = summary(&x, &format!("n_nonmissing(omit_missing({c}))"), by);
                assert_eq!(kept, present);
                let none = summary(&x, &format!("n_missing(omit_missing({c}))"), by);
                assert_eq!(none, summary(&x, "n() - n()", by));
            }
            let omits = of_arrays(&arrays, &format!("omit_missing({c})"));
            let filters = of_arrays(&arrays, &format!("filter({c}, !is_missing(.x))"));
            assert!(omits.is_array());
            assert_eq!(shown(omits.cells()), shown(filters.cells()), "{c}");
            let present = of_arrays(&arrays, &counted);
            assert_eq!(shown(present.cells()), summary(&x, &counted, &[]));
            // A value that is required stays as it is, and a missing one is an error.
            let named = [("k", omits.clone())];
            let required = of_arrays(&named, "require_nonmissing(k)");
            assert_eq!(shown(required.cells()), shown(omits.cells()));
            let all = parse(
                &format!("require_nonmissing({c})"),
                ExprPlace::Arrays,
                &NoSession,
            )
            .expect("a call");
            let names: Vec<_> = arrays.iter().map(|(n, x)| (*n, x)).collect();
            let made = ArrayValue::calculate(&all, &names, &Settings::default());
            assert_eq!(made.is_ok(), omits.cells().len() == n, "{c} of {n} items");
        }
    }
}

/// The rows that `omit_missing()` keeps are those of a filter by `!is_missing()` of each
/// column, and each of its columns passes `require_nonmissing()`.
#[test]
fn the_rows_without_a_missing_value_are_those_of_a_filter() {
    let settings = Settings::default();
    for (n, share, seed) in [(0, 3, 1), (1, 9, 2), (57, 0, 3), (400, 1, 4), (400, 10, 5)] {
        let whole = table(&columns(n, share, seed));
        let halves = [whole.clone(), whole.slice(n / 3..n)];
        let coded = whole.to_codes().expect("the codes");
        for x in halves.iter().chain([&coded]) {
            for of in [&["x"][..], &["s", "b"], &["t", "d", "n"], &[]] {
                let every: Vec<&str> = x.names().iter().collect();
                let asked = (!of.is_empty()).then_some(of);
                let read = asked.unwrap_or(&every);
                let tests: Vec<String> = read.iter().map(|c| format!("!is_missing({c})")).collect();
                let rule =
                    parse(&tests.join(" && "), ExprPlace::Filter, &NoSession).expect("a rule");
                let (kept, _) = x.filter(&rule, &settings).expect("the rows");
                let (made, notes) = x.omit_missing(asked, &settings).expect("the rows");
                assert_eq!(made.rows(), kept.rows());
                assert_eq!(notes.rows_omitted.is_some(), made.rows() < x.rows());
                for (a, b) in made.columns().iter().zip(kept.columns()) {
                    assert_eq!(shown(a), shown(b));
                }
                let required = made.require_nonmissing(asked, &settings);
                assert_eq!(required.expect("the table").0.rows(), made.rows());
                assert_eq!(
                    x.require_nonmissing(asked, &settings).is_ok(),
                    made.rows() == x.rows()
                );
            }
        }
    }
}
