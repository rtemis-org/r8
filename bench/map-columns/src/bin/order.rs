//! The order of the rows by a column of texts, `Table::row_order()`.
//!
//! `order <rows> <rounds> [<threads>]` prints the median milliseconds and the range of
//! each case, on one thread unless `threads` states more, separated by tabs.
//!
//!   cargo run --release --manifest-path bench/map-columns/Cargo.toml \
//!     --target-dir target/bench-map-columns --bin order -- 1000000 21
//!
//! The columns hold 40, 100,000, and 1,000,000 texts, one of as many as there are rows
//! (`many`), and another text in each row (`own`), all in a random order, such as
//! `note 123456`; texts of about 60 bytes that differ in their last ones alone (`long`);
//! and names of 8 to 24 letters (`names`). One cell in 50 is missing. Each column is ordered as the bytes
//! of each cell, which a CSV file gives, and as codes into its texts, which the
//! dictionary of a Parquet file gives. The last case of each orders by the 40 texts and
//! then by a column of doubles (`t40, x`).

use std::hint::black_box;
use std::sync::Arc;
use std::time::Instant;

use rtemis_r8::metadata::TableMetadata;
use rtemis_r8::table::owned::{ColumnNames, OwnedColumn, Settings, Table, TextBuilder};

fn main() {
    let args: Vec<usize> = std::env::args()
        .skip(1)
        .map(|a| a.parse().expect("a whole number"))
        .collect();
    let (rows, rounds) = (args[0], args[1]);
    let threads = args.get(2).copied().unwrap_or(1);
    let mut state = 0x9E37_79B9_7F4A_7C15_u64;
    let mut cell = |most: usize| {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        (state >> 11) as usize % most
    };
    let mut own: Vec<usize> = (0..rows).collect();
    for i in (1..rows).rev() {
        own.swap(i, cell(i + 1));
    }
    let names = ["t40", "t100000", "t1000000", "many", "own", "long", "names"];
    let columns = names.map(|name| {
        let mut x = TextBuilder::default();
        for &place in &own {
            let text = match name {
                "t40" => format!("note {}", cell(40)),
                "t100000" => format!("note {}", cell(100_000)),
                "t1000000" => format!("note {}", cell(1_000_000)),
                "many" => format!("note {}", cell(rows)),
                "own" => format!("note {place}"),
                "long" => {
                    format!("the visit of a patient of the cohort in the year 2026 {place:08}")
                }
                _ => {
                    let letters = (0..8 + cell(17)).map(|_| (b'a' + cell(26) as u8) as char);
                    letters.collect()
                }
            };
            match cell(50) {
                0 => x.push_missing(),
                _ => x.push(&text),
            }
        }
        OwnedColumn::Character(x.finish().expect("the texts"))
    });
    let doubles: Vec<f64> = (0..rows).map(|_| cell(rows) as f64 / 7.0).collect();
    let columns = Vec::from(columns).into_iter();
    let columns = columns.chain([OwnedColumn::Double(doubles.into())]);
    let of = Arc::new(names.into_iter().chain(["x"]).collect::<ColumnNames>());
    let metadata = Arc::new(TableMetadata::empty(names.len() + 1));
    let table = Table::new(rows, of, columns.collect(), metadata).expect("a table");
    let settings = Settings::default().with_threads(threads);
    println!("texts\tcells\tms\tleast\tgreatest");
    let coded = table.to_codes().expect("the codes");
    for (cells, x) in [("bytes", &table), ("codes", &coded)] {
        for by in names
            .iter()
            .map(std::slice::from_ref)
            .chain([&["t40", "x"][..]])
        {
            let mut times: Vec<f64> = (0..rounds)
                .map(|_| {
                    let start = Instant::now();
                    black_box(x.row_order(by, &[], &settings).expect("the order"));
                    start.elapsed().as_secs_f64() * 1e3
                })
                .collect();
            times.sort_by(f64::total_cmp);
            let (mid, last) = (times[rounds / 2], times[rounds - 1]);
            let name = by.join(", ");
            println!("{name}\t{cells}\t{mid:.1}\t{:.1}\t{last:.1}", times[0]);
        }
    }
}
