//! The refusal of each call over a table where the allocator refuses a block
//! that grows with the rows. A call runs on the calling thread, since the
//! allocator refuses the blocks of that thread alone.
//!
//! A block of a fixed size needs no refusal, and no test here refuses one: the content
//! hash reads blocks of 65,536 cells, the comparison of two tables blocks of 4,096, and
//! the writer and the reader of a `.r8d` file stages of 256 KiB, below the blocks that the
//! tests of a file refuse.

use std::sync::Arc;

use super::test_support::every_kind;
use super::{Assignment, ColumnNames, Error, OwnedColumn, Settings, Table, Values};
use crate::access::ColumnFacts;
use crate::hash::SensitiveMode;
use crate::ir::Logic;
use crate::memory::MemoryLimit;
use crate::metadata::TableMetadata;
use crate::peak::refusing;
use crate::r8d::Reader;
use crate::registry::Registry;
use crate::rules::{ExprPlace, NoSession, parse};
use crate::table::join::{AsOf, How, Join, Ordered, Relationship, SearchDirection};
use crate::table::reshape::pivot::MAX_COLUMNS;
use crate::table::reshape::{Aggregate, Columns, Pivot, RowOrder, Unpivot};

/// The rows of the tables: the least bytes of a refused block, one byte a row,
/// so that no block of a fixed size counts as one of the rows.
const N: usize = 1 << 17;

/// The columns of [`every_kind()`] in no order of their cells, with `r`,
/// doubles that differ in every digit, `s`, a text of its own for each row,
/// `g`, 100 groups, and `arm`, 2 groups.
fn table() -> Table {
    let mut state = 0x2545_f491_4f6c_dd1du64;
    let draws: Vec<u64> = (0..N)
        .map(|_| {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            state
        })
        .collect();
    let rows: Vec<u32> = (0..N as u32)
        .map(|i| i.wrapping_mul(40_503) % N as u32)
        .collect();
    let (x, _) = every_kind(N).take(&rows, &settings()).unwrap();
    let mut columns = x.columns().to_vec();
    let doubles = |k: &u64| (k >> 11) as f64 / 7.0;
    columns.push(OwnedColumn::Double(
        draws.iter().map(doubles).collect::<Vec<_>>().into(),
    ));
    let texts: Vec<String> = draws.iter().map(|k| format!("{k:x}")).collect();
    columns.push(OwnedColumn::Character(
        texts.iter().map(|t| Some(t.as_str())).collect(),
    ));
    for groups in [100, 2] {
        let group = |k: &u64| (k % groups) as i32;
        columns.push(OwnedColumn::Integer(
            draws.iter().map(group).collect::<Vec<_>>().into(),
        ));
    }
    let mut metadata = TableMetadata::builder(columns.len());
    for c in &columns {
        metadata.push(c.stored_type(), ColumnFacts::default());
    }
    let names = x.names().iter().chain(["r", "s", "g", "arm"]);
    let names = Arc::new(ColumnNames::from_iter(names));
    Table::new(N, names, columns, Arc::new(metadata.finish())).unwrap()
}

/// The settings of a call on the calling thread, whose blocks the allocator
/// refuses, without a limit of its own.
fn settings() -> Settings {
    Settings::default()
        .with_threads(1)
        .with_memory_limit(MemoryLimit::Unlimited)
}

/// Calls `f` where the allocator gives it no large block, then one, and so on
/// until it gives a result: each call before is refused for its memory, in the
/// words of the call of `function`. Returns the refusals.
fn refused<T>(what: &str, function: &str, f: impl Fn() -> Result<T, Error>) -> usize {
    refused_from(N, what, function, f)
}

/// [`refused()`], where a large block has at least `least` bytes.
fn refused_from<T>(
    least: usize,
    what: &str,
    function: &str,
    f: impl Fn() -> Result<T, Error>,
) -> usize {
    for given in 0..500 {
        match refusing(least, given, &f) {
            Ok(_) => return given,
            Err(e) => {
                assert!(e.is_out_of_memory(), "{what}, {given}: {e}");
                let text = e.to_string();
                assert!(
                    text.starts_with(&format!("`{function}` ran out of memory: ")),
                    "{text}"
                );
            }
        }
    }
    panic!("{what}: no call was given its memory")
}

#[test]
fn a_sort_that_the_allocator_refuses_is_refused() {
    let x = table();
    for name in x.names().iter() {
        for down in [&[][..], &[name]] {
            let n = refused(name, "sort()", || x.sort(&[name], down, &settings()));
            assert!(n > x.columns().len(), "{name}: {n} refusals");
            // The order alone is refused in the same words, and copies no column.
            let of = refused(name, "sort()", || x.row_order(&[name], down, &settings()));
            assert!(
                (1..=n - x.columns().len()).contains(&of),
                "{name}: {of} of {n}"
            );
        }
    }
    refused("three", "sort()", || {
        x.sort(&["f", "s", "r"], &["s"], &settings())
    });
}

#[test]
fn an_extraction_that_the_allocator_refuses_is_refused() {
    let x = table();
    let rows: Vec<u32> = (0..N as u32).rev().collect();
    refused("index", "[", || x.index(&rows, &["r", "s"], &settings()));
    refused("take", "take()", || x.take(&rows, &settings()));
}

/// Holds that no refused call of `f` changes a cell of `x`.
fn unchanged(x: &Table, f: impl FnOnce(&Table)) {
    let before = x.content_hash(SensitiveMode::Include, &settings());
    f(x);
    assert_eq!(x.content_hash(SensitiveMode::Include, &settings()), before);
}

fn expr(text: &str, place: ExprPlace) -> Logic {
    parse(text, place, &NoSession).expect(text)
}

/// The aggregates of each way that the states of the groups are held: a kernel
/// over an array, an expression, gathered cells, distinct values, and one cell.
fn aggregates() -> Vec<Logic> {
    [
        "max(r)",
        "mean(r)",
        "sum(i)",
        "max(r + 1)",
        "mean(r + 1)",
        "max(at)",
        "median(r)",
        "sd(r + 1)",
        "n_distinct(s)",
        "n_distinct(r)",
        "last(s)",
        "n_missing(t1)",
        "max(rank(r))",
        "max(row_number())",
    ]
    .map(|text| expr(text, ExprPlace::Calculation))
    .into()
}

#[test]
fn a_filter_that_the_allocator_refuses_is_refused() {
    unchanged(&table(), |x| {
        for text in ["r > 0", "s != \"é\"", "f == \"low\"", "r > median(r)"] {
            let text = &format!("{text} ?? false");
            let rule = expr(text, ExprPlace::Filter);
            refused(text, "filter()", || x.filter(&rule, &settings()));
        }
    });
}

#[test]
fn a_computation_that_the_allocator_refuses_is_refused() {
    unchanged(&table(), |x| {
        let mut exprs = aggregates();
        exprs.extend(["r + 1", "r > 1"].map(|text| expr(text, ExprPlace::Calculation)));
        for (i, e) in exprs.iter().enumerate() {
            let column = [Assignment {
                column: "new",
                values: Values::Expr(e),
                ty: None,
            }];
            let aggregate = [Aggregate {
                name: "new",
                expr: e,
                ty: None,
            }];
            // Each row is a group of `s`, so that the states of the groups are large blocks.
            for by in [&[][..], &["s"]] {
                let what = format!("{e:?} {by:?}");
                // Both calls read the states alike, and `set()` spreads them over the rows.
                if by.is_empty() || i % 4 == 0 {
                    refused(&what, "set()", || x.assign(&column, by, &settings()));
                }
                if aggregates().contains(e) {
                    refused(&what, "summarize()", || {
                        x.summarize(&aggregate, by, &settings())
                    });
                }
            }
        }
    });
}

#[test]
fn a_pivot_that_the_allocator_refuses_is_refused() {
    unchanged(&table(), |x| {
        let call = Pivot {
            names_from: "arm",
            values_from: Some(&["r"]),
            aggregates: None,
            by: Some(&["s"]),
            separator: "_",
            max_columns: MAX_COLUMNS,
            memory_limit: MemoryLimit::Unlimited,
            threads: 1,
        };
        refused("values", "pivot()", || x.pivot(&call, None, &settings()));
        for e in aggregates().iter().step_by(3) {
            let aggregate = [Aggregate {
                name: "new",
                expr: e,
                ty: None,
            }];
            let call = Pivot {
                values_from: None,
                aggregates: Some(&aggregate),
                by: Some(&["i"]),
                ..call
            };
            refused(&format!("{e:?}"), "pivot()", || {
                x.pivot(&call, None, &settings())
            });
        }
    });
}

#[test]
fn a_write_of_cells_that_the_allocator_refuses_is_refused() {
    unchanged(&table(), |x| {
        let rows: Vec<u32> = (0..N as u32).collect();
        for name in ["r", "i", "s", "l", "f", "at"] {
            let k = x.names().find(name).first().unwrap();
            let cells = x.columns()[k].clone();
            refused(name, "write_cells()", || {
                x.write_cells(&rows, &[(name, &cells)], &settings())
            });
        }
    });
}

#[test]
fn an_unpivot_that_the_allocator_refuses_is_refused() {
    let x = table();
    for columns in [&["r"][..], &["i", "g"], &["t1", "s"]] {
        for drop_missing in [false, true] {
            let call = Unpivot {
                columns: Columns::One(columns),
                names_to: "which",
                values_to: None,
                labels: None,
                drop_missing,
                row_order: RowOrder::default(),
                memory_limit: MemoryLimit::Unlimited,
                threads: 1,
            };
            refused(
                &format!("unpivot {columns:?} {drop_missing}"),
                "unpivot()",
                || x.unpivot(&call, &settings()),
            );
        }
    }
}

#[test]
fn a_bind_that_the_allocator_refuses_is_refused() {
    let x = table();
    refused("bind", "bind()", || Table::bind(&[&x, &x], &settings()));
}

#[test]
fn a_join_that_the_allocator_refuses_is_refused() {
    let x = table();
    let (y, _) = x.select(&["g", "s", "r", "i"], &settings()).unwrap();
    for by in [&["s"][..], &["r"], &["s", "r"]] {
        let one = Join::default()
            .by(by)
            .threads(1)
            .memory_limit(MemoryLimit::Unlimited);
        let many = (one.how(How::Full).suffix_y("_y")).relationship(Relationship::ManyToMany);
        for call in [many, one.how(How::Semi)] {
            refused(&format!("join {by:?} {:?}", call.how), "join()", || {
                x.join(&y, &call, &settings())
            });
        }
    }
}

#[test]
fn an_as_of_join_that_the_allocator_refuses_is_refused() {
    let x = table();
    let (y, _) = x.select(&["g", "s", "r"], &settings()).unwrap();
    let nearest = Ordered::AsOf(AsOf {
        asof: "r",
        asof_y: None,
        search_direction: SearchDirection::Backward,
        allow_exact_matches: false,
        max_distance: None,
    });
    for by in [&["g"][..], &["s"], &["g", "s"]] {
        let call = Join::default()
            .by(by)
            .suffix_y("_y")
            .threads(1)
            .ordered(nearest)
            .memory_limit(MemoryLimit::Unlimited);
        // A sort of `y` that finds no memory runs in place, so a call that is given
        // fewer blocks may give a result.
        let join = || x.join(&y, &call, &settings());
        for given in 0..60 {
            if let Err(e) = refusing(N, given, join) {
                assert!(e.is_out_of_memory(), "{by:?}, {given}: {e}");
            }
        }
        assert!(join().is_ok());
    }
}

/// A read and a write of a file are refused at each block above the stage of 256 KiB. A
/// refused write leaves the earlier file as it is and no file beside it.
#[test]
fn a_file_that_the_allocator_refuses_is_refused() {
    const BLOCK: usize = (1 << 18) + 1;
    let dir = std::env::temp_dir().join(format!("r8-memory-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let path = dir.join("x.r8d");
    every_kind(3).write_file(&path, false).unwrap();
    let earlier = std::fs::read(&path).unwrap();
    let x = table();
    let writes = refused_from(BLOCK, "write", "write()", || {
        let written = x.write_file(&path, true);
        if written.is_err() {
            assert_eq!(std::fs::read(&path).unwrap(), earlier);
            assert_eq!(std::fs::read_dir(&dir).unwrap().count(), 1);
        }
        written
    });
    // The codes, the texts, and their codes by text are blocks of their own.
    assert!(writes > 3, "{writes} refusals");
    let reads = refused_from(BLOCK, "read", "read()", || {
        let mut file = Reader::open(std::fs::File::open(&path).unwrap()).unwrap();
        Table::from_file(&mut file, None, &Registry::new().snapshot())
    });
    assert!(reads > x.columns().len(), "{reads} refusals");
    let mut file = Reader::open(std::fs::File::open(&path).unwrap()).unwrap();
    let (y, _) = Table::from_file(&mut file, None, &Registry::new().snapshot()).unwrap();
    assert_eq!(x, y);
    std::fs::remove_dir_all(&dir).unwrap();
}
