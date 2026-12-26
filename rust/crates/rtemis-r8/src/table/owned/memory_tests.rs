//! The refusal of each call over a table where the allocator refuses a block
//! that grows with the rows. A call runs on the calling thread, since the
//! allocator refuses the blocks of that thread alone.
//!
//! A block of a fixed size needs no refusal, and no test here refuses one: the content
//! hash reads blocks of 65,536 cells, the comparison of two tables blocks of 4,096, and
//! the writer and the reader of a `.r8d` file stages of 256 KiB.

use std::sync::Arc;

use super::test_support::every_kind;
use super::{ColumnNames, Error, OwnedColumn, Settings, Table};
use crate::access::ColumnFacts;
use crate::memory::MemoryLimit;
use crate::metadata::TableMetadata;
use crate::peak::refusing;
use crate::table::join::{AsOf, How, Join, Ordered, Relationship, SearchDirection};
use crate::table::reshape::{Columns, RowOrder, Unpivot};

/// The rows of the tables: the least bytes of a refused block, one byte a row,
/// so that no block of a fixed size counts as one of the rows.
const N: usize = 1 << 17;

/// The columns of [`every_kind()`] in no order of their cells, with `r`,
/// doubles that differ in every digit, `s`, a text of its own for each row,
/// and `g`, 100 groups.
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
    let groups = |k: &u64| (k % 100) as i32;
    columns.push(OwnedColumn::Integer(
        draws.iter().map(groups).collect::<Vec<_>>().into(),
    ));
    let mut metadata = TableMetadata::builder(columns.len());
    for c in &columns {
        metadata.push(c.stored_type(), ColumnFacts::default());
    }
    let names = x.names().iter().chain(["r", "s", "g"]);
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
    for given in 0..500 {
        match refusing(N, given, &f) {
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
