//! The correlations of columns of doubles beside their means, and beside a correlation
//! whose sums are rounded at each addition.
//!
//! `correlation <rows> <rounds> <threads>` prints the milliseconds of each round, one
//! line for each case, separated by tabs. The correlations of the two kinds of sums
//! agree within 1e-9, or the program stops.
//!
//! The core's sums, those of its means included, are exact and rounded once. The
//! rounded correlation reads two arrays in two passes, one for the means and one for
//! the products, 8 numbers side by side, on one thread, and checks no cell for a
//! missing value.

use std::hint::black_box;
use std::sync::Arc;
use std::time::Instant;

use rtemis_r8::metadata::TableMetadata;
use rtemis_r8::rules::{ExprPlace, NoSession, parse};
use rtemis_r8::table::correlation::CorrelationMethod;
use rtemis_r8::table::owned::{Aggregate, ColumnNames, OwnedColumn, Settings, Table};

/// The columns of the table, `c0` to `c19`; every fourth misses a cell in 100.
const COLUMNS: usize = 20;
const LANES: usize = 8;

fn cells(rows: usize, column: usize) -> Vec<f64> {
    let mut state = (column as u64 + 1).wrapping_mul(0x9E37_79B9_7F4A_7C15);
    let mut shared = 0x2545_F491_4F6C_DD1D_u64;
    let next = |state: &mut u64| {
        *state ^= *state << 13;
        *state ^= *state >> 7;
        *state ^= *state << 17;
        (*state >> 11) as f64 / (1u64 << 53) as f64
    };
    let missing = f64::from_bits(rtemis_r8::abi::NA_DOUBLE_BITS);
    (0..rows)
        .map(|i| {
            let x = 100.0 * (next(&mut shared) + next(&mut state));
            if column % 4 == 3 && i % 100 == 7 { missing } else { x }
        })
        .collect()
}

/// The sum of the numbers that `f` gives, rounded at each addition, by lanes.
fn sum(n: usize, f: impl Fn(usize) -> f64) -> f64 {
    let mut lanes = [0.0; LANES];
    let whole = n - n % LANES;
    for lo in (0..whole).step_by(LANES) {
        for (c, lane) in lanes.iter_mut().enumerate() {
            *lane += f(lo + c);
        }
    }
    lanes.iter().sum::<f64>() + (whole..n).map(f).sum::<f64>()
}

fn rounded(x: &[f64], y: &[f64]) -> f64 {
    let n = x.len().min(y.len());
    let (x, y) = (&x[..n], &y[..n]);
    let (mx, my) = (sum(n, |i| x[i]) / n as f64, sum(n, |i| y[i]) / n as f64);
    let xy = sum(n, |i| (x[i] - mx) * (y[i] - my));
    let xx = sum(n, |i| (x[i] - mx) * (x[i] - mx));
    let yy = sum(n, |i| (y[i] - my) * (y[i] - my));
    xy / (xx * yy).sqrt()
}

fn main() {
    let args: Vec<usize> = std::env::args()
        .skip(1)
        .map(|a| a.parse().expect("a whole number"))
        .collect();
    let [rows, rounds, threads] = args[..] else {
        panic!("the rows, the rounds, and the threads");
    };
    let names: Vec<String> = (0..COLUMNS).map(|c| format!("c{c}")).collect();
    let columns: Vec<Vec<f64>> = (0..COLUMNS).map(|c| cells(rows, c)).collect();
    let owned = columns.iter().map(|c| OwnedColumn::Double(c.clone().into()));
    let table = Table::new(
        rows,
        Arc::new(names.iter().map(|n| &**n).collect::<ColumnNames>()),
        owned.collect(),
        Arc::new(TableMetadata::empty(COLUMNS)),
    )
    .expect("a table");
    let settings = Settings::default().with_threads(threads);

    let mean = |names: &[&str]| {
        let texts: Vec<String> = names.iter().map(|n| format!("mean({n})")).collect();
        let exprs: Vec<_> = (texts.iter())
            .map(|t| parse(t, ExprPlace::Calculation, &NoSession).expect("an expression"))
            .collect();
        let entries: Vec<_> = (names.iter().zip(&exprs))
            .map(|(name, expr)| Aggregate { name, expr, ty: None })
            .collect();
        let made = table.summarize(&entries, &[], &settings).expect("the means").0;
        first(&made, 0)
    };
    let correlations = |names: &[&str], method, skip_missing| {
        let made = table.correlations(names, method, skip_missing, &settings);
        first(&made.expect("the correlations").0, 2)
    };
    use CorrelationMethod::{Pearson, Spearman};
    let every: Vec<&str> = names.iter().map(|n| &**n).collect();
    let whole: Vec<&str> = (0..COLUMNS).filter(|c| c % 4 != 3).map(|c| every[c]).collect();
    let two = ["c0", "c1"];
    let near = correlations(&two, Pearson, false) - rounded(&columns[0], &columns[1]);
    assert!(near.abs() < 1e-9, "{near}");

    type Case<'a> = (String, Box<dyn Fn() -> f64 + 'a>);
    let pairs = |n: usize| n * (n - 1) / 2;
    let cases: Vec<Case<'_>> = vec![
        ("mean, 2 columns".into(), Box::new(|| mean(&two))),
        ("rounded, 1 pair".into(), Box::new(|| rounded(&columns[0], &columns[1]))),
        ("pearson, 1 pair".into(), Box::new(|| correlations(&two, Pearson, false))),
        ("spearman, 1 pair".into(), Box::new(|| correlations(&two, Spearman, false))),
        (format!("mean, {} columns", whole.len()), Box::new(|| mean(&whole))),
        (
            format!("pearson, {} pairs", pairs(whole.len())),
            Box::new(|| correlations(&whole, Pearson, false)),
        ),
        (
            format!("pearson, {} pairs, skip_missing", pairs(COLUMNS)),
            Box::new(|| correlations(&every, Pearson, true)),
        ),
    ];
    for (name, run) in &cases {
        // The first round warms the caches and is not printed.
        let ms: Vec<String> = (0..=rounds)
            .map(|_| {
                let start = Instant::now();
                black_box(run());
                format!("{:.3}", start.elapsed().as_secs_f64() * 1e3)
            })
            .skip(1)
            .collect();
        println!("{name}\t{}", ms.join("\t"));
    }
}

/// The first cell of the column `i` of `x`, a column of doubles.
fn first(x: &Table, i: usize) -> f64 {
    match &x.columns()[i] {
        OwnedColumn::Double(v) => v[0],
        other => panic!("a column of the kind {:?}", other.kind()),
    }
}
