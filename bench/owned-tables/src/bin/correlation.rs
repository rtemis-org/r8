//! The correlations of columns of doubles beside their means, and beside a correlation
//! whose sums are rounded at each addition.
//!
//! `correlation <rows> <rounds> <threads> [text]` prints the milliseconds of each round,
//! one line for each case whose name holds `text`, separated by tabs. The correlations of the two kinds of sums
//! agree within 1e-9, or the program stops.
//!
//! The core's sums, those of its means included, are exact and rounded once. The
//! rounded correlation reads two arrays in two passes, one for the means and one for
//! the products, 8 numbers side by side, on one thread, and checks no cell for a
//! missing value.
//!
//! The cases of `cor()` run in a summary of every row, and in one by a key of 1,000
//! groups, in the core and in polars, whose threads `POLARS_MAX_THREADS` states and whose
//! sums are rounded. Polars leaves out each row where a cell is missing, as
//! `skip_missing = true` does, and gives its groups in no order. A core without `cor()`
//! runs those of polars alone. The cases of `rank()` compute the column of the ranks of
//! `y`, whose missing cells have none, over every row and within each of those groups.
//! Equal cells have the mean of their places in both, polars' method `Average`. A
//! core without `rank()` runs those of polars alone.
//!
//! The cases of codes correlate a column of numbers with a balanced code of two groups,
//! each of half of the rows: 1 and -1, and 0.5 and -0.5, whose sum is 0, and 0 and 1 as
//! doubles and as integers.

use std::hint::black_box;
use std::sync::Arc;
use std::time::Instant;

use polars::prelude::{
    Column, DataFrame, DataType, IntoLazy, RankMethod, RankOptions, col, pearson_corr as polars_pearson,
    spearman_rank_corr as polars_spearman,
};
use rtemis_r8::metadata::TableMetadata;
use rtemis_r8::rules::{ExprPlace, NoSession, parse};
use rtemis_r8::table::correlation::Coefficient;
use rtemis_r8::table::owned::{
    Aggregate, Assignment, ColumnNames, OwnedColumn, Settings, Table, Values,
};

/// The columns of the table, `c0` to `c19`; every fourth misses a cell in 100.
const COLUMNS: usize = 20;
const LANES: usize = 8;
const GROUPS: usize = 1_000;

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
        .take(3)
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
    let correlations = |names: &[&str], coefficient, skip_missing| {
        let made = table.pairwise_cor(names, coefficient, skip_missing, &settings);
        first(&made.expect("the correlations").0, 2)
    };
    use Coefficient::{Pearson, Spearman};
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
    let code = |of: [f64; 2]| -> Vec<f64> { (0..rows).map(|i| of[i % 2]).collect() };
    let coded = [
        ("1 and -1", OwnedColumn::Double(code([1.0, -1.0]).into())),
        ("0.5 and -0.5", OwnedColumn::Double(code([0.5, -0.5]).into())),
        ("0 and 1, doubles", OwnedColumn::Double(code([0.0, 1.0]).into())),
        (
            "0 and 1, integers",
            OwnedColumn::Integer((0..rows).map(|i| (i % 2) as i32).collect::<Vec<_>>().into()),
        ),
    ];
    let coded = coded.map(|(name, codes)| {
        let table = Table::new(
            rows,
            Arc::new(["code", "y"].into_iter().collect::<ColumnNames>()),
            vec![codes, OwnedColumn::Double(columns[0].clone().into())],
            Arc::new(TableMetadata::empty(2)),
        );
        (name, table.expect("a table"))
    });
    // The two columns, one with missing cells, and the key of the groups.
    // The missing cells, at the rows 7, 107, 207, and so on, fall into every group.
    let key: Vec<i32> = (0..rows).map(|i| ((i + i / 100) % GROUPS) as i32).collect();
    let cors = Table::new(
        rows,
        Arc::new(["x", "y", "k"].into_iter().collect::<ColumnNames>()),
        vec![
            OwnedColumn::Double(columns[0].clone().into()),
            OwnedColumn::Double(columns[3].clone().into()),
            OwnedColumn::Integer(key.clone().into()),
        ],
        Arc::new(TableMetadata::empty(3)),
    )
    .expect("a table");
    let is_missing = |x: &f64| x.to_bits() == rtemis_r8::abi::NA_DOUBLE_BITS;
    let y: Vec<Option<f64>> = (columns[3].iter())
        .map(|x| (!is_missing(x)).then_some(*x))
        .collect();
    let frame = DataFrame::new(
        rows,
        vec![
            Column::new("x".into(), &columns[0]),
            Column::new("y".into(), y),
            Column::new("k".into(), key),
        ],
    )
    .expect("a frame");
    let of_codes = parse("cor(code, y)", ExprPlace::Calculation, &NoSession).ok();
    let mut cases = cases;
    for (name, table) in &coded {
        let settings = &settings;
        let Some(expr) = &of_codes else {
            continue;
        };
        let run = move || {
            let entry = Aggregate { name: "r", expr, ty: None };
            first(&table.summarize(&[entry], &[], settings).expect("cor()").0, 0)
        };
        cases.push((format!("cor(), pearson, code {name}"), Box::new(run)));
    }
    for (coefficient, by) in [
        ("pearson", false),
        ("pearson", true),
        ("spearman", false),
        ("spearman", true),
    ] {
        let of = if by { "1,000 groups" } else { "every row" };
        let text = format!("cor(x, y, coefficient = \"{coefficient}\", skip_missing = true)");
        let expr = parse(&text, ExprPlace::Calculation, &NoSession).ok();
        let (cors, settings, frame) = (&cors, &settings, &frame);
        let polars = move || {
            let of = match coefficient {
                "pearson" => polars_pearson(col("x"), col("y")),
                _ => polars_spearman(col("x"), col("y"), false),
            };
            let of = of.alias("r");
            let lazy = frame.clone().lazy();
            let made = match by {
                true => lazy.group_by([col("k")]).agg([of]).select([col("r").sum()]),
                false => lazy.select([of]),
            };
            let made = made.collect().expect("polars runs");
            let r = made.column("r").expect("the correlation");
            r.f64().expect("doubles").get(0).expect("a value")
        };
        if let Some(expr) = expr {
            let core = move || {
                let entry = Aggregate { name: "r", expr: &expr, ty: None };
                let keys: &[&str] = if by { &["k"] } else { &[] };
                let made = cors.summarize(&[entry], keys, settings).expect("cor()").0;
                match &made.columns()[keys.len()] {
                    OwnedColumn::Double(r) => r.iter().sum::<f64>(),
                    other => panic!("a column of the kind {:?}", other.kind()),
                }
            };
            let (own, peer) = (core(), polars());
            assert!((own - peer).abs() < 1e-6, "{text}, {of}: {own} and {peer}");
            cases.push((format!("cor(), {coefficient}, {of}, core"), Box::new(core)));
        }
        cases.push((format!("cor(), {coefficient}, {of}, polars"), Box::new(polars)));
    }
    for by in [false, true] {
        let of = if by { "1,000 groups" } else { "every row" };
        let (cors, settings, frame) = (&cors, &settings, &frame);
        let polars = move || {
            let average = RankOptions { method: RankMethod::Average, descending: false };
            let ranks = col("y").rank(average, None);
            let ranks = if by { ranks.over([col("k")]) } else { Ok(ranks) };
            let ranks = ranks.expect("the groups").cast(DataType::Float64).alias("r");
            let made = frame.clone().lazy().with_columns([ranks]).collect();
            let made = made.expect("polars runs");
            let r = made.column("r").expect("the ranks").f64().expect("doubles");
            r.get(0).expect("a value")
        };
        if let Ok(expr) = parse("rank(y)", ExprPlace::Calculation, &NoSession) {
            let core = move || {
                let entry = Assignment { column: "r", values: Values::Expr(&expr), ty: None };
                let keys: &[&str] = if by { &["k"] } else { &[] };
                first(&cors.assign(&[entry], keys, settings).expect("rank()").0, 3)
            };
            let (own, peer) = (core(), polars());
            assert!(own == peer, "rank(), {of}: {own} and {peer}");
            cases.push((format!("rank(), {of}, core"), Box::new(core)));
        }
        cases.push((format!("rank(), {of}, polars"), Box::new(polars)));
    }
    let text = std::env::args().nth(4).unwrap_or_default();
    for (name, run) in cases.iter().filter(|(name, _)| name.contains(&text)) {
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
