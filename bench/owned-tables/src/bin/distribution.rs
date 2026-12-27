//! The distributions of the columns of a table, one kind of column at a time.
//!
//! `distribution <rows> <rounds> <threads> [case]` prints the milliseconds of each round, one
//! line for each case, separated by tabs. The last case counts the rows of half of the
//! table beside every row.

use std::hint::black_box;
use std::sync::Arc;
use std::time::Instant;

use rtemis_r8::access::ColumnFacts;
use rtemis_r8::ir::FieldType;
use rtemis_r8::ir::build::{factor_of, option};
use rtemis_r8::metadata::TableMetadata;
use rtemis_r8::table::owned::{
    ColumnNames, DateTimeColumn, FactorColumn, LogicalColumn, OwnedColumn, Settings, Table,
    TextBuilder,
};

/// Microseconds of a day.
const DAY: i64 = 86_400_000_000;

fn columns(rows: usize) -> Vec<(&'static str, OwnedColumn)> {
    let mut state = 0x9E37_79B9_7F4A_7C15_u64;
    // One cell in 100 is missing.
    let mut cells = |most: u64| -> Vec<Option<u64>> {
        (0..rows)
            .map(|i| {
                state ^= state << 13;
                state ^= state >> 7;
                state ^= state << 17;
                (i % 100 != 7).then_some((state >> 11) % most)
            })
            .collect()
    };
    let integers = |cells: Vec<Option<u64>>| -> Vec<i32> {
        (cells.into_iter())
            .map(|x| x.map_or(i32::MIN, |x| x as i32))
            .collect()
    };
    let missing = f64::from_bits(rtemis_r8::abi::NA_DOUBLE_BITS);
    let doubles: Vec<f64> = (cells(1 << 50).into_iter())
        .map(|x| x.map_or(missing, |x| x as f64 / 1e12))
        .collect();
    let instants: Vec<i64> = (cells(900 * DAY as u64).into_iter())
        .map(|x| x.map_or(i64::MIN, |x| 19_000 * DAY + x as i64))
        .collect();
    let levels: Vec<Box<str>> = (0..12).map(|i| format!("level {i}").into()).collect();
    let codes: Vec<i32> = (cells(12).into_iter())
        .map(|x| x.map_or(i32::MIN, |x| x as i32 + 1))
        .collect();
    let mut texts = |most| {
        let mut builder = TextBuilder::default();
        for x in cells(most) {
            match x {
                Some(x) => builder.push(&format!("code {x}")),
                None => builder.push_missing(),
            }
        }
        OwnedColumn::Character(builder.finish().expect("the memory of the texts"))
    };
    let (few, many) = (texts(50), texts(rows as u64));
    let zoned = DateTimeColumn::new(instants.into(), Some("Europe/Athens".into()));
    let logical = LogicalColumn::new(integers(cells(2)).into());
    let factor = FactorColumn::new(codes.into(), levels.into(), false);
    vec![
        ("double", OwnedColumn::Double(doubles.into())),
        ("integer", OwnedColumn::Integer(integers(cells(90)).into())),
        ("logical", OwnedColumn::Logical(logical.expect("a logical"))),
        ("factor", OwnedColumn::Factor(factor.expect("a factor"))),
        ("date", OwnedColumn::Date(integers(cells(20_000)).into())),
        ("date-time", OwnedColumn::DateTime(zoned.expect("a zone"))),
        ("text, 50 distinct", few),
        ("text, most distinct", many),
    ]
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
    let (names, columns): (Vec<_>, Vec<_>) = columns(rows).into_iter().unzip();
    // The type of a factor states its levels, and that of a date-time its zone.
    let mut metadata = TableMetadata::builder(names.len());
    for column in &columns {
        let ty = match column {
            OwnedColumn::Factor(x) => {
                let ty = factor_of(x.levels().to_vec().into(), false, true);
                Some(ty.expect("the type of a factor"))
            }
            OwnedColumn::DateTime(x) => {
                let ty = FieldType::Posixct {
                    zone: x.zone().map(Into::into),
                    round_to_microsecond: false,
                };
                Some(option(ty).expect("an optional type"))
            }
            _ => None,
        };
        metadata.push(ty, ColumnFacts::default());
    }
    let table = Table::new(
        rows,
        Arc::new(names.iter().copied().collect::<ColumnNames>()),
        columns,
        Arc::new(metadata.finish()),
    )
    .expect("a table");
    let settings = Settings::default().with_threads(threads);
    let half: Vec<u32> = (0..rows as u32).step_by(2).collect();

    let time = |name: &str, columns: Option<&[&str]>, among: Option<&[u32]>| {
        if only.as_deref().is_some_and(|only| only != name) {
            return;
        }
        // The first round warms the caches and is not printed.
        let ms: Vec<String> = (0..=rounds)
            .map(|_| {
                let start = Instant::now();
                let made = table.distributions(columns, among, &settings);
                black_box(made.expect("the distributions"));
                format!("{:.3}", start.elapsed().as_secs_f64() * 1e3)
            })
            .skip(1)
            .collect();
        println!("{name}\t{}", ms.join("\t"));
    };
    for name in &names {
        time(name, Some(&[name]), None);
    }
    time("every column", None, None);
    time("every column, among half", None, Some(&half));
}
