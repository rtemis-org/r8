//! Times the documents of derived types: for each case of `cases.rs`, the
//! write and the read with the declarations checked on each call and once,
//! each as the least and the median of `runs` runs, in milliseconds an
//! operation. A run repeats the operation until it lasts 20 ms. Prints one
//! line a case and operation: `case operation least median repeats`.
//! Run as `r8-bench-encode [runs]`, 9 runs by default; `alloc` counts the
//! allocations of the same operations.
//! spec: R8/cleanup/log/design-2026-12-20-encode.md, "The oracle", item 7

mod cases;

use std::time::Instant;

fn time(op: &dyn Fn(), runs: usize) -> (f64, f64, u32) {
    let start = Instant::now();
    op();
    let once = start.elapsed().as_secs_f64();
    let repeats = ((0.02 / once.max(1e-9)).ceil() as u32).clamp(1, 10_000);
    let mut ms: Vec<f64> = (0..runs)
        .map(|_| {
            let start = Instant::now();
            for _ in 0..repeats {
                op();
            }
            start.elapsed().as_secs_f64() * 1e3 / f64::from(repeats)
        })
        .collect();
    ms.sort_by(f64::total_cmp);
    (ms[0], ms[runs / 2], repeats)
}

fn main() {
    let runs: usize = std::env::args()
        .nth(1)
        .map_or(9, |s| s.parse().expect("runs is a count"));
    for c in cases::all() {
        for (op, f) in [
            ("write_each", &c.write_each),
            ("read_each", &c.read_each),
            ("write_once", &c.write_once),
            ("read_once", &c.read_once),
        ] {
            let (least, median, repeats) = time(f.as_ref(), runs);
            println!("{} {op} {least:.4} {median:.4} {repeats}", c.name);
        }
    }
}
