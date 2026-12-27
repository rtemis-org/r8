//! The functions of text over a column of texts and over a factor of the same
//! rows, in the core and in polars.
//!
//! `text <rows> <rounds> <threads> [call]` prints the milliseconds of each round, one
//! line for each function, column, and system, separated by tabs. `POLARS_MAX_THREADS`
//! states the threads of polars. The values of the two systems agree, or the program
//! stops.
//!
//! Each run is a mean of numbers, or a count of the rows where a condition is true,
//! over the answers for every row, which writes no column of texts: a function that
//! gives strings runs within `n_chars()`.
//! `==` stands beside the functions as the comparison that reads the same cells.
//! The core's mean is exact, and that of polars is a sum in the order of its
//! threads. The factor is an `Enum` in polars, whose functions of text take it
//! after a cast to texts.

use std::hint::black_box;
use std::sync::Arc;
use std::time::Instant;

use polars::prelude::*;
use rtemis_r8::access::ColumnFacts;
use rtemis_r8::ir::build::factor_of;
use rtemis_r8::metadata::TableMetadata;
use rtemis_r8::rules::{ExprPlace, NoSession, parse};
use rtemis_r8::table::owned::{
    Aggregate, ColumnNames, FactorColumn, OwnedColumn, Settings, Table, TextBuilder,
};

const WORDS: [&str; 12] = [
    "patient", "reports", "mild", "chest", "pain", "after", "exercise", "naïve", "dose", "of",
    "aspirin", "daily",
];
const LEVELS: usize = 1_000;

/// A text of 4 to 9 words and the number `k`, some with a space at the end, the same for
/// equal `k`.
fn text(k: usize) -> String {
    let mut state = (k as u64 + 1).wrapping_mul(0x9E37_79B9_7F4A_7C15);
    let mut next = |n: u64| {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        state % n
    };
    let mut out = String::new();
    for _ in 0..4 + next(6) {
        out.push_str(WORDS[next(WORDS.len() as u64) as usize]);
        out.push(' ');
    }
    // Every fourth text ends with a space, which `trim()` leaves out.
    let end = if k.is_multiple_of(4) { " " } else { "" };
    format!("{out}{k}{end}")
}

/// The core's table and polars' frame of one set of cells: `s`, a text for each
/// row, `f`, a factor of [`LEVELS`] levels, and `d`, the text of a date.
fn inputs(rows: usize) -> (Table, DataFrame) {
    let mut texts = TextBuilder::default();
    (0..rows).for_each(|i| texts.push(&text(i)));
    let texts = texts.finish().expect("the memory of the texts");
    let mut dates = TextBuilder::default();
    (0..rows).for_each(|i| {
        let k = i.wrapping_mul(7_919);
        dates.push(&format!("{}-{:02}-{:02}", 1950 + k % 76, 1 + k % 12, 1 + k % 28));
    });
    let dates = dates.finish().expect("the memory of the dates");
    let levels: Arc<[Box<str>]> = (0..LEVELS).map(|k| text(k).into_boxed_str()).collect();
    let code = |i: usize| (i.wrapping_mul(7_919) % LEVELS) as i32 + 1;
    let codes: Vec<i32> = (0..rows).map(code).collect();

    let s = StringChunked::from_iter_options("s".into(), texts.iter()).into_column();
    let d = StringChunked::from_iter_options("d".into(), dates.iter()).into_column();
    let labels = codes.iter().map(|&c| Some(&*levels[c as usize - 1]));
    let labels = StringChunked::from_iter_options("f".into(), labels).into_column();
    let of = FrozenCategories::new(levels.iter().map(|l| &**l)).expect("distinct levels");
    let f = labels.cast(&DataType::from_frozen_categories(of));
    let frame = DataFrame::new(rows, vec![s, f.expect("texts of the levels"), d]);

    let of = factor_of(levels.to_vec().into(), false, false).expect("a factor's type");
    let mut metadata = TableMetadata::builder(3);
    metadata.push(None, ColumnFacts::default());
    metadata.push(Some(of), ColumnFacts::default());
    metadata.push(None, ColumnFacts::default());
    let factor = FactorColumn::new(codes.into(), levels, false).expect("a factor");
    let columns = vec![
        OwnedColumn::Character(texts),
        OwnedColumn::Factor(factor),
        OwnedColumn::Character(dates),
    ];
    let names = Arc::new(ColumnNames::from_iter(["s", "f", "d"]));
    let table = Table::new(rows, names, columns, Arc::new(metadata.finish()));
    (table.expect("a table"), frame.expect("columns of one length"))
}

/// The call in the core over the column `c`, and in polars over its texts.
fn operations(c: &str) -> Vec<(String, Expr)> {
    let equal = text(17);
    let x = || match c {
        "f" => col(c).cast(DataType::String),
        _ => col(c),
    };
    let s = || x().str();
    vec![
        (format!("{c} == \"{equal}\""), col(c).eq(lit(equal))),
        (format!("contains({c}, \"chest pain\")"), s().contains_literal(lit("chest pain"))),
        (format!("starts_with({c}, \"patient\")"), s().starts_with(lit("patient"))),
        (format!("ends_with({c}, \"99\")"), s().ends_with(lit("99"))),
        (
            format!("matches({c}, \"pain.*(aspirin|dose)\")"),
            s().contains(lit("pain.*(aspirin|dose)"), true),
        ),
        (format!("n_chars({c})"), s().len_chars()),
        (format!("n_chars(trim({c}))"), s().strip_chars(lit(NULL)).str().len_chars()),
        (format!("n_chars(to_lowercase({c}))"), s().to_lowercase().str().len_chars()),
        (format!("n_chars(to_uppercase({c}))"), s().to_uppercase().str().len_chars()),
        (
            format!("n_chars(replace({c}, \"dose\", \"d.\"))"),
            s().replace_all(lit("dose"), lit("d."), true).str().len_chars(),
        ),
        (
            format!("n_chars(replace_matches({c}, \"([0-9])$\", \"<$1>\"))"),
            s().replace_all(lit("([0-9])$"), lit("<$1>"), false).str().len_chars(),
        ),
        (
            format!("n_chars(extract_match({c}, \"[0-9]+\"))"),
            s().extract(lit("[0-9]+"), 0).str().len_chars(),
        ),
        (
            format!("parse_double(extract_match({c}, \"[0-9]+\"))"),
            s().extract(lit("[0-9]+"), 0).cast(DataType::Float64),
        ),
        (
            format!("n_chars(extract_part({c}, \" \", 2))"),
            s().split(lit(" ")).list().get(lit(1), true).str().len_chars(),
        ),
        (
            format!("n_chars(concat({c}, \"-\", {c}))"),
            concat_str([x(), lit("-"), x()], "", false).str().len_chars(),
        ),
    ]
}

/// The conditions on the dates that the texts of the column `d` write, without a format
/// and by one.
fn dates() -> Vec<(String, Expr)> {
    let of = StrptimeOptions { format: Some("%Y-%m-%d".into()), ..Default::default() };
    let first = lit("2000-01-01").str().to_date(of.clone());
    let peer = col("d").str().to_date(of).gt_eq(first);
    vec![
        ("parse_date(d) >= \"2000-01-01\"".into(), peer.clone()),
        ("parse_date(d, date_format = \"%Y-%m-%d\") >= \"2000-01-01\"".into(), peer),
    ]
}

/// `(call) -> (milliseconds, value)`: one run, without the drop of its result.
fn timed(f: impl FnOnce() -> f64) -> (f64, f64) {
    let start = Instant::now();
    let mean = black_box(f());
    (start.elapsed().as_secs_f64() * 1e3, mean)
}

fn main() {
    let only = std::env::args().nth(4);
    let args: Vec<usize> = std::env::args()
        .skip(1)
        .take(3)
        .map(|a| a.parse().expect("a whole number"))
        .collect();
    let [rows, rounds, threads] = args[..] else {
        panic!("the rows, the rounds, and the threads");
    };
    let (table, frame) = inputs(rows);
    let settings = Settings::default().with_threads(threads);
    for (c, column) in [("s", "text"), ("f", "factor"), ("d", "date")] {
        let calls = if c == "d" { dates() } else { operations(c) };
        for (call, peer) in calls {
            if only.as_ref().is_some_and(|only| *only != call) {
                continue;
            }
            let is_number = call.starts_with("n_chars") || call.starts_with("parse_double");
            let aggregate = if is_number { "mean" } else { "count" };
            let text = format!("{aggregate}({call})");
            let expr = parse(&text, ExprPlace::Calculation, &NoSession);
            let expr = expr.expect("an expression");
            let core = || {
                let entry = Aggregate { name: "m", expr: &expr, ty: None };
                let made = table.summarize(&[entry], &[], &settings).expect("one value").0;
                match &made.columns()[0] {
                    OwnedColumn::Double(m) => m[0],
                    OwnedColumn::Integer(m) => f64::from(m[0]),
                    other => panic!("a value of the kind {:?}", other.kind()),
                }
            };
            let peer = if is_number { peer.mean() } else { peer.sum().cast(DataType::Float64) };
            let polars = || {
                let made = frame.clone().lazy().select([peer.clone().alias("m")]).collect();
                let made = made.expect("polars runs");
                let m = made.column("m").and_then(|m| m.f64()).expect("a mean");
                m.get(0).expect("a value")
            };
            // The first round warms the caches and is not printed.
            let mut times = [Vec::new(), Vec::new()];
            for round in 0..=rounds {
                let runs = [timed(core), timed(polars)];
                let [a, b] = [runs[0].1, runs[1].1];
                let near = (a - b).abs() <= 1e-9 * b.abs().max(1.0);
                assert!(near, "{call}: {a} in the core, and {b} in polars");
                if round > 0 {
                    let put = |(to, (ms, _)): (&mut Vec<String>, _)| to.push(format!("{ms:.3}"));
                    times.iter_mut().zip(runs).for_each(put);
                }
            }
            for (system, ms) in ["core", "polars"].iter().zip(&times) {
                println!("{call}\t{column}\t{system}\t{}", ms.join("\t"));
            }
        }
    }
}
