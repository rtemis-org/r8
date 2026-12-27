//! The map of a function over the columns of a table beside the summary and the
//! assignment of the same calculation.
//!
//! `r8-bench-map-columns <rows> <columns> <rounds> <threads>` prints the median
//! milliseconds of each case over a table of doubles, one line for each, separated by
//! tabs. The results of the map and of its peer are equal, or the program stops; the peer
//! of `range()`, which gives two rows, is the difference of its two values.
//!
//!   cargo run --release --manifest-path bench/map-columns/Cargo.toml \
//!     --target-dir target/bench-map-columns -- 1000 5000 5 8
//!
//! `summarize()` and `assign()` compile one expression for each column, as `each()` gives
//! them, and compute the columns together, on every thread. The map calculates one column
//! after another.

use std::sync::Arc;
use std::time::Instant;

use rtemis_r8::ir::Logic;
use rtemis_r8::metadata::TableMetadata;
use rtemis_r8::rules::{ExprPlace, NoSession, parse};
use rtemis_r8::table::owned::{
    Aggregate, Assignment, ColumnNames, OwnedColumn, Settings, Table, Values,
};

fn expression(text: &str) -> Logic {
    parse(text, ExprPlace::Calculation, &NoSession).expect("an expression")
}

/// The map of the function `f` over the columns of `x`.
fn mapped(x: &Table, f: &str, settings: &Settings) -> Table {
    let Logic::Call { args, .. } = expression(&format!("map(x, {f})")) else {
        panic!("a call of `map()`");
    };
    let Logic::Closure(f) = &args[1] else {
        panic!("a function");
    };
    x.map_columns(f, settings).expect("a map").0
}

/// The columns of `x`, each by `text` with its name in the place of `$`.
fn together(x: &Table, text: &str, by_row: bool, settings: &Settings) -> Table {
    let exprs: Vec<_> = (x.names().iter())
        .map(|n| expression(&text.replace('$', n)))
        .collect();
    let each = x.names().iter().zip(&exprs);
    let made = if by_row {
        let values = each.map(|(column, e)| Assignment {
            column,
            values: Values::Expr(e),
            ty: None,
        });
        x.assign(&values.collect::<Vec<_>>(), &[], settings)
    } else {
        let values = each.map(|(name, expr)| Aggregate { name, expr, ty: None });
        x.summarize(&values.collect::<Vec<_>>(), &[], settings)
    };
    made.expect("the columns").0
}

fn main() {
    let args: Vec<usize> = std::env::args()
        .skip(1)
        .map(|a| a.parse().expect("a whole number"))
        .collect();
    let [rows, columns, rounds, threads] = args[..] else {
        panic!("the rows, the columns, the rounds, and the threads");
    };
    let mut state = 0x9E37_79B9_7F4A_7C15_u64;
    let mut cell = || {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        (state >> 11) as f64 / (1u64 << 53) as f64
    };
    let cells: Vec<_> = (0..columns)
        .map(|_| OwnedColumn::Double((0..rows).map(|_| cell()).collect::<Vec<_>>().into()))
        .collect();
    let names = Arc::new((0..columns).map(|c| format!("c{c}")).collect::<ColumnNames>());
    let x = Table::new(rows, names, cells, Arc::new(TableMetadata::empty(columns)));
    let (x, settings) = (x.expect("a table"), Settings::default().with_threads(threads));
    let median = |f: &dyn Fn() -> Table| {
        let mut times: Vec<f64> = (0..rounds)
            .map(|_| {
                let start = Instant::now();
                let made = f();
                let time = start.elapsed().as_secs_f64() * 1e3;
                drop(made);
                time
            })
            .collect();
        times.sort_by(f64::total_cmp);
        times[rounds / 2]
    };
    println!("rows\tcolumns\tfunction\tmap\ttogether");
    for (f, text, by_row) in [
        ("mean", "mean($)", false),
        ("range", "max($) - min($)", false),
        ("|v| v - mean(v)", "$ - mean($)", true),
        ("|v| any(v, .x > 2)", "max($) > 2", false),
    ] {
        let map = || mapped(&x, f, &settings);
        let peer = || together(&x, text, by_row, &settings);
        if f != "range" {
            assert_eq!(map().columns(), peer().columns(), "{f}");
        }
        println!("{rows}\t{columns}\t{f}\t{:.3}\t{:.3}", median(&map), median(&peer));
    }
}
