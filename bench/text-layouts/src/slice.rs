//! The case 14: a window of the rows of a column that shares the cells of the
//! whole column (`OwnedColumn::slice()`), beside its copy into a storage of its
//! own (`OwnedColumn::to_compact()`) and one read of its cells. "own_bytes" are
//! those of the window's cells, and "kept_bytes" those that stay in memory once
//! no other column shares them.

use std::hint::black_box;
use std::time::Instant;

use rtemis_r8::memory::{Budget, MemoryLimit};
use rtemis_r8::table::owned::OwnedColumn;

use crate::{Case, Length};

/// The rows of a window, in thousandths of the column's.
const WINDOWS: [usize; 9] = [1, 5, 10, 50, 100, 200, 250, 333, 500];

/// One read of every cell: the sum of the numbers, or of the bytes of the texts.
fn read(x: &OwnedColumn) -> f64 {
    match x {
        OwnedColumn::Double(x) => x.iter().sum(),
        OwnedColumn::Integer(x) => x.iter().map(|&v| i64::from(v)).sum::<i64>() as f64,
        OwnedColumn::Character(x) => {
            let bytes = |t: Option<&str>| t.map_or(0, |t| t.bytes().map(u64::from).sum());
            x.iter().map(bytes).sum::<u64>() as f64
        }
        _ => unreachable!("the columns of the case"),
    }
}

/// The least and the median milliseconds of one call of `f`, over `runs` runs of
/// `calls` calls.
fn time<T>(runs: usize, calls: usize, f: impl Fn() -> T) -> (f64, f64) {
    let mut ms: Vec<f64> = (0..runs.max(3))
        .map(|_| {
            let start = Instant::now();
            (0..calls).for_each(|_| drop(black_box(f())));
            start.elapsed().as_secs_f64() * 1e3 / calls as f64
        })
        .collect();
    ms.sort_by(f64::total_cmp);
    (ms[0], ms[ms.len() / 2])
}

/// Times each window from the middle of columns of `rows` cells.
pub fn run(rows: usize, runs: usize) {
    let texts = |length| {
        let x = Case::new(length, rows, rows, true, false).x;
        OwnedColumn::Character((0..rows).map(|i| crate::Layout::get(&x, i)).collect())
    };
    let doubles: Vec<f64> = (0..rows).map(|i| i as f64 * 0.5).collect();
    let columns = [
        ("doubles", OwnedColumn::Double(doubles.into())),
        (
            "integers",
            OwnedColumn::Integer((0..rows as i32).collect::<Vec<_>>().into()),
        ),
        ("short texts", texts(Length::Short)),
        ("long texts", texts(Length::Long)),
    ];
    let budget = Budget::new("R8::slice", MemoryLimit::default());
    for (name, x) in &columns {
        for part in WINDOWS {
            let n = rows * part / 1000;
            let at = (rows - n) / 2;
            let window = x.slice(at..at + n);
            let copy = || window.to_compact(&budget).expect("the memory of a copy");
            assert_eq!(copy(), window);
            let calls = (100 / part).max(1);
            for (by, (least, median), kept) in [
                (
                    "share",
                    time(runs, calls * 100, || x.slice(at..at + n)),
                    x.held_bytes(),
                ),
                ("copy", time(runs, calls, copy), window.held_bytes()),
                (
                    "read",
                    time(runs, calls, || read(&window)),
                    window.held_bytes(),
                ),
            ] {
                println!(
                    "{name}\twindow {}%\towned\t{by}\t1\t{least:.6}\t{median:.6}\t{}\t{kept}",
                    part as f64 / 10.0,
                    window.held_bytes()
                );
            }
        }
    }
}
