//! The count of the distinct texts of a column, `n_distinct()`, over every row and by a
//! group of 100.
//!
//! `distinct <rows> <rounds>` prints the median milliseconds and the range of each case
//! on one thread, separated by tabs.
//!
//!   cargo run --release --manifest-path bench/map-columns/Cargo.toml \
//!     --target-dir target/bench-map-columns --bin distinct -- 1000000 21
//!
//! The columns hold 3 and 40 texts in a random order and a text for each row. One cell in
//! 50 is missing. Each column is counted as the bytes of each cell, which a CSV file gives,
//! and as codes into its texts, which the dictionary of a Parquet file gives.

use std::hint::black_box;
use std::sync::Arc;
use std::time::Instant;

use rtemis_r8::metadata::TableMetadata;
use rtemis_r8::rules::{ExprPlace, NoSession, parse};
use rtemis_r8::table::owned::{Aggregate, ColumnNames, OwnedColumn, Settings, Table, TextBuilder};

fn main() {
    let args: Vec<usize> = std::env::args()
        .skip(1)
        .map(|a| a.parse().expect("a whole number"))
        .collect();
    let [rows, rounds] = args[..] else {
        panic!("the rows and the rounds");
    };
    let mut state = 0x9E37_79B9_7F4A_7C15_u64;
    let mut cell = |most: usize| {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        (state >> 11) as usize % most
    };
    let mut names = vec!["g".to_string()];
    let mut columns = vec![OwnedColumn::Integer(
        (0..rows)
            .map(|_| cell(100) as i32)
            .collect::<Vec<_>>()
            .into(),
    )];
    for texts in [3, 40, rows] {
        let mut x = TextBuilder::default();
        for i in 0..rows {
            let text = if texts == rows { i } else { cell(texts) };
            let text = format!("text {text}");
            match cell(50) {
                0 => x.push_missing(),
                _ => x.push(&text),
            }
        }
        names.push(format!("t{texts}"));
        columns.push(OwnedColumn::Character(x.finish().expect("the texts")));
    }
    let of = Arc::new(names.iter().cloned().collect::<ColumnNames>());
    let table = Table::new(rows, of, columns, Arc::new(TableMetadata::empty(4)));
    let table = table.expect("a table");
    let settings = Settings::default().with_threads(1);
    println!("texts\tcells\tby\tn_distinct\tms\tleast\tgreatest");
    let coded = table.to_codes().expect("the codes");
    for (cells, x) in [("bytes", &table), ("codes", &coded)] {
        for name in &names[1..] {
            let expr = parse(
                &format!("n_distinct({name})"),
                ExprPlace::Calculation,
                &NoSession,
            )
            .expect("an expression");
            let asked = [Aggregate {
                name: "n",
                expr: &expr,
                ty: None,
            }];
            for by in [&[][..], &["g"][..]] {
                let count = || x.summarize(&asked, by, &settings).expect("the counts").0;
                let counted = count();
                let OwnedColumn::Integer(n) = &counted.columns()[by.len()] else {
                    panic!("a count");
                };
                let n = n[0];
                let mut times: Vec<f64> = (0..rounds)
                    .map(|_| {
                        let start = Instant::now();
                        black_box(count());
                        start.elapsed().as_secs_f64() * 1e3
                    })
                    .collect();
                times.sort_by(f64::total_cmp);
                let (mid, last) = (times[rounds / 2], times[rounds - 1]);
                let by = by.first().unwrap_or(&"");
                println!(
                    "{name}\t{cells}\t{by}\t{n}\t{mid:.1}\t{:.1}\t{last:.1}",
                    times[0]
                );
            }
        }
    }
}
