//! Work over ranges of rows on several threads, and the kernels of
//! aggregates over a column that the host holds as one array.
//!
//! The calling thread takes the first range and the host's hook
//! (`crate::progress`), which may end the work by unwinding; the others take
//! the rest and stop at the next block when it does. Each kernel keeps states
//! for each group that merge exactly, so that a result is the same for any
//! number of threads.

use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::sync::atomic::{AtomicBool, Ordering};

use super::compile::Op;
use super::exact::PairSum;

/// The rows of a range below which work stays on one thread.
const ROWS_PER_THREAD: usize = 1 << 16;

/// The rows between two checks of the hook or of the cancel flag.
const STRIDE: usize = 1 << 14;

/// The threads that work over `rows` rows takes, of at most `threads`: one
/// for each range of at least `ROWS_PER_THREAD` rows.
pub fn threads_for(rows: usize, threads: usize) -> usize {
    threads.clamp(1, (rows / ROWS_PER_THREAD).max(1))
}

/// `f` of ranges of `0..rows`, in order, on at most `threads` threads. The
/// ranges are the same for the same `rows` and `threads`.
pub fn over_rows<T: Send>(
    rows: usize,
    threads: usize,
    f: impl Fn(usize, usize, &AtomicBool) -> T + Sync,
) -> Vec<T> {
    over_ranges(rows, threads_for(rows, threads), f)
}

/// `f` of `threads` ranges of `0..rows` of near-equal length, in order, each
/// on a thread of its own, the first on the calling thread.
pub(super) fn over_ranges<T: Send>(
    rows: usize,
    threads: usize,
    f: impl Fn(usize, usize, &AtomicBool) -> T + Sync,
) -> Vec<T> {
    let cancel = AtomicBool::new(false);
    let threads = threads.max(1);
    if threads == 1 {
        return vec![f(0, rows, &cancel)];
    }
    let bounds: Vec<(usize, usize)> = (0..threads)
        .map(|t| (rows * t / threads, rows * (t + 1) / threads))
        .collect();
    // A range that panics stops the others through the cancel flag.
    let run = |lo: usize, hi: usize| {
        let r = catch_unwind(AssertUnwindSafe(|| f(lo, hi, &cancel)));
        if r.is_err() {
            cancel.store(true, Ordering::Relaxed);
        }
        r
    };
    std::thread::scope(|s| {
        let others: Vec<_> = bounds[1..]
            .iter()
            .map(|&(lo, hi)| {
                let run = &run;
                // A platform without threads, such as webR, runs the range on
                // the calling thread.
                let handle = std::thread::Builder::new()
                    .spawn_scoped(s, move || run(lo, hi))
                    .ok();
                (handle, lo, hi)
            })
            .collect();
        let first = run(bounds[0].0, bounds[0].1);
        let rest: Vec<_> = others
            .into_iter()
            .map(|(handle, lo, hi)| match handle {
                Some(h) => h.join().unwrap_or_else(Err),
                None => run(lo, hi),
            })
            .collect();
        let mut out = vec![first.unwrap_or_else(|p| resume_unwind(p))];
        for r in rest {
            out.push(r.unwrap_or_else(|p| resume_unwind(p)));
        }
        out
    })
}

/// `f` of the parts of `out` that the ranges of [`over_rows`] over
/// `out.len()` rows give, in order: each range writes its own part, whose
/// first element is the element of the row that `f` receives.
pub fn over_parts<T: Send, R: Send>(
    out: &mut [T],
    threads: usize,
    f: impl Fn(usize, &mut [T], &AtomicBool) -> R + Sync,
) -> Vec<R> {
    let threads = threads_for(out.len(), threads);
    over_parts_on(out, threads, f)
}

/// `f` of the parts of `out` that `threads` ranges of [`over_ranges`] give, in
/// order, as in [`over_parts`].
fn over_parts_on<T: Send, R: Send>(
    out: &mut [T],
    threads: usize,
    f: impl Fn(usize, &mut [T], &AtomicBool) -> R + Sync,
) -> Vec<R> {
    /// The start of `out`, which the ranges share.
    struct Start<T>(*mut T);
    // SAFETY: each range of `over_rows` writes the elements of its own rows
    // alone, and the ranges of one call do not overlap.
    unsafe impl<T: Send> Sync for Start<T> {}
    let start = Start(out.as_mut_ptr());
    let start = &start;
    over_ranges(out.len(), threads, |lo, hi, cancel| {
        // SAFETY: `lo..hi` lies within `out`, which outlives the call, and no
        // other range reads or writes it.
        let part = unsafe { std::slice::from_raw_parts_mut(start.0.add(lo), hi - lo) };
        f(lo, part, cancel)
    })
}

/// The numbers of a column: R's missing double or `i32::MIN` missing, and
/// another `NaN` a value.
#[derive(Clone, Copy)]
pub(super) enum Cells<'a> {
    Doubles(&'a [f64]),
    Integers(&'a [i32]),
}

impl Cells<'_> {
    /// The number of row `r`, R's missing double where it is missing.
    #[inline]
    pub(super) fn at(self, r: usize) -> f64 {
        match self {
            Cells::Doubles(x) => x[r],
            Cells::Integers(x) => match x[r] {
                i32::MIN => super::rows::NA_NUMBER,
                v => f64::from(v),
            },
        }
    }
}

/// The states of an aggregate of one part of the rows, for each group.
pub(super) struct Part {
    pub sums: Vec<PairSum>,
    /// The least or the greatest number of each group as its key in the total
    /// order of `f64::total_cmp` ([`order_key`]), so that `-0` orders below
    /// `0` and a comparison takes integers alone; a group without a number
    /// holds the key of a `NaN` ([`NONE_LEAST`], [`NONE_GREATEST`]), which no
    /// number reaches, since a `NaN` cell never joins the states.
    extremes: Vec<i64>,
    /// The cells with a value of each group, of a sum or a mean.
    pub count: Vec<u64>,
    /// A group with a missing cell, which `skip` leaves out.
    pub missing: Vec<bool>,
    /// A group with a `NaN` other than R's missing double, which `skip`
    /// leaves out.
    pub nan: Vec<bool>,
}

impl Part {
    fn new(op: Op, g: usize) -> Part {
        let least = op == Op::Min;
        Part {
            sums: if matches!(op, Op::Sum | Op::Mean) {
                vec![PairSum::default(); g]
            } else {
                Vec::new()
            },
            extremes: if matches!(op, Op::Min | Op::Max) {
                vec![if least { NONE_LEAST } else { NONE_GREATEST }; g]
            } else {
                Vec::new()
            },
            count: vec![0; g],
            missing: vec![false; g],
            nan: vec![false; g],
        }
    }

    /// The states of `g` groups from those of `lanes` lanes for each, merged
    /// in order, with the count of a sum's numbers.
    fn lanes_merged(mut self, op: Op, g: usize, lanes: usize, least: bool) -> Part {
        if lanes > 1 {
            let mut out = Part::new(op, g);
            for k in 0..g {
                for l in k * lanes..(k + 1) * lanes {
                    if let (Some(a), Some(b)) = (out.sums.get_mut(k), self.sums.get(l)) {
                        a.merge(b);
                    }
                    if let (Some(a), Some(&b)) = (out.extremes.get_mut(k), self.extremes.get(l)) {
                        *a = if least { (*a).min(b) } else { (*a).max(b) };
                    }
                    out.count[k] += self.count[l];
                    out.missing[k] |= self.missing[l];
                    out.nan[k] |= self.nan[l];
                }
            }
            self = out;
        }
        if !self.sums.is_empty() {
            for (c, s) in self.count.iter_mut().zip(&self.sums) {
                *c = s.count();
            }
        }
        self
    }

    /// The least or the greatest number of group `k`, `None` where it has
    /// none.
    pub(super) fn extreme(&self, k: usize) -> Option<f64> {
        match self.extremes[k] {
            NONE_LEAST | NONE_GREATEST => None,
            key => Some(f64::from_bits(order_key(key) as u64)),
        }
    }

    /// Adds the states of `other`, of later rows, other than the sums, which
    /// [`merged`] merges by ranges of groups.
    fn merge_marks(&mut self, other: &Part, least: bool) {
        for (a, &b) in self.extremes.iter_mut().zip(&other.extremes) {
            *a = if least { (*a).min(b) } else { (*a).max(b) };
        }
        for (a, b) in self.count.iter_mut().zip(&other.count) {
            *a += b;
        }
        for (a, b) in self.missing.iter_mut().zip(&other.missing) {
            *a |= b;
        }
        for (a, b) in self.nan.iter_mut().zip(&other.nan) {
            *a |= b;
        }
    }
}

/// The key of a number in the total order of `f64::total_cmp`: its bits as an
/// integer, the bits but the sign reversed for a negative number. The map is
/// its own inverse.
#[inline(always)]
fn order_key(bits: i64) -> i64 {
    bits ^ (((bits >> 63) as u64) >> 1) as i64
}

/// The key of a group without a number for the least, above every number's.
const NONE_LEAST: i64 = i64::MAX;

/// The key of a group without a number for the greatest, below every
/// number's.
const NONE_GREATEST: i64 = i64::MIN;

/// The lanes of a sum or an extreme over few groups, or over none:
/// independent states of each group, which consecutive rows take in turn, so
/// that the additions to one group overlap; a range merges them in order.
const LANES: usize = 8;

/// The most groups whose states take [`LANES`] lanes. Above them, the rows of
/// one group lie far enough apart for their additions to overlap, and the
/// states of every lane would leave the processor's first cache.
const LANED_GROUPS: usize = 64;

/// The states of `sum`, `mean`, `min`, or `max` of the cells `x` in the groups
/// `ids` (one group without them), over `threads` threads.
pub(super) fn column_states(
    op: Op,
    x: Cells<'_>,
    ids: Option<&[u32]>,
    g: usize,
    rows: usize,
    skip: bool,
    threads: usize,
) -> Part {
    let least = op == Op::Min;
    let lanes = if g <= LANED_GROUPS { LANES } else { 1 };
    let threads = kernel_threads(rows, g, threads);
    let parts = over_ranges(rows, threads, |lo, hi, cancel| {
        let mut part = Part::new(op, g * lanes);
        let mut at = lo;
        while at < hi {
            if cancel.load(Ordering::Relaxed) {
                break;
            }
            crate::progress::tick_block();
            let end = (at + STRIDE).min(hi);
            let keys = ids.map(|ids| &ids[at..end]);
            let integer = |v: i32| {
                if v == i32::MIN {
                    super::rows::NA_NUMBER
                } else {
                    f64::from(v)
                }
            };
            let add = |p: &mut Part, k: usize, v: f64| p.sums[k].add(v);
            let least_of = |p: &mut Part, k: usize, v: f64| {
                p.extremes[k] = p.extremes[k].min(order_key(v.to_bits() as i64));
            };
            let greatest_of = |p: &mut Part, k: usize, v: f64| {
                p.extremes[k] = p.extremes[k].max(order_key(v.to_bits() as i64));
            };
            let rows = (at, lanes, skip);
            match (x, op) {
                (Cells::Doubles(v), Op::Sum | Op::Mean) => {
                    fold(&mut part, rows, &v[at..end], keys, |v| v, add)
                }
                (Cells::Doubles(v), Op::Min) => {
                    fold(&mut part, rows, &v[at..end], keys, |v| v, least_of)
                }
                (Cells::Doubles(v), _) => {
                    fold(&mut part, rows, &v[at..end], keys, |v| v, greatest_of)
                }
                (Cells::Integers(v), Op::Sum | Op::Mean) => {
                    fold(&mut part, rows, &v[at..end], keys, integer, add)
                }
                (Cells::Integers(v), Op::Min) => {
                    fold(&mut part, rows, &v[at..end], keys, integer, least_of)
                }
                (Cells::Integers(v), _) => {
                    fold(&mut part, rows, &v[at..end], keys, integer, greatest_of)
                }
            }
            at = end;
        }
        part.lanes_merged(op, g, lanes, least)
    });
    merged(parts, least, threads)
}

/// The threads that a kernel of `g` groups over `rows` rows takes, of at most
/// `threads`: one for each range of at least `ROWS_PER_THREAD` rows and of
/// at least `ROWS_PER_STATE` rows for each group, since each range keeps the
/// states of every group, and the ranges merge them.
pub fn kernel_threads(rows: usize, g: usize, threads: usize) -> usize {
    threads_for(rows, threads)
        .min(rows / g.max(1).saturating_mul(ROWS_PER_STATE))
        .max(1)
}

/// The rows of a range for each group, below which a range spends more on
/// the states of the groups and their merge than on its rows.
const ROWS_PER_STATE: usize = 4;

/// The merges of the sums of groups on one thread, below which the merge of
/// the parts stays on the calling thread.
const MERGES_PER_THREAD: usize = 1 << 14;

/// The states of the parts of consecutive ranges of rows, merged in order:
/// the sums of the groups by ranges of groups, on at most `threads` threads,
/// and the other states on the calling thread. Each group's sum merges the
/// parts in the order of their rows on any number of threads.
fn merged(parts: Vec<Part>, least: bool, threads: usize) -> Part {
    let mut parts = parts.into_iter();
    let mut out = parts.next().expect("one part at least");
    let rest: Vec<Part> = parts.collect();
    if rest.is_empty() {
        return out;
    }
    if !out.sums.is_empty() {
        let ranges = threads
            .min(out.sums.len() * rest.len() / MERGES_PER_THREAD)
            .max(1);
        let rest = &rest;
        over_parts_on(&mut out.sums, ranges, |lo, sums, _| {
            for p in rest {
                for (a, b) in sums.iter_mut().zip(&p.sums[lo..]) {
                    a.merge(b);
                }
            }
        });
    }
    for p in &rest {
        out.merge_marks(p, least);
    }
    out
}

/// Adds the cells `values` of the rows from `at`, in the groups `keys` (one
/// group without them), to the states of `part`, `lanes` for each group, each
/// number by `step`; with `skip`, a missing cell or a `NaN` is left out without
/// a mark. `rows` is `(at, lanes, skip)`. Each combination of the type of the
/// cells, the operation, and the keys takes a loop of its own.
#[inline(always)]
fn fold<V: Copy>(
    part: &mut Part,
    rows: (usize, usize, bool),
    values: &[V],
    keys: Option<&[u32]>,
    number: impl Fn(V) -> f64,
    step: impl Fn(&mut Part, usize, f64),
) {
    let (at, lanes, skip) = rows;
    let lane = lanes - 1;
    let mut one = |k: usize, v: f64| {
        if v.is_nan() {
            if !skip {
                if crate::access::is_na_real(v) {
                    part.missing[k] = true;
                } else {
                    part.nan[k] = true;
                }
            }
        } else {
            step(part, k, v);
        }
    };
    match keys {
        Some(keys) => {
            for (i, (&k, &c)) in keys.iter().zip(values).enumerate() {
                one(k as usize * lanes + ((at + i) & lane), number(c));
            }
        }
        None => {
            for (i, &c) in values.iter().enumerate() {
                one((at + i) & lane, number(c));
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The groups of the states of the tests.
    const GROUPS: usize = 20_000;

    /// 300,000 cells of magnitudes from 10^-6 to 10^6, so that the rounding
    /// of a sum depends on the order of its additions, in [`GROUPS`] groups:
    /// a missing cell in every 101st row and one `NaN` other than R's missing
    /// double.
    fn cells() -> (Vec<f64>, Vec<u32>) {
        let mut state: u64 = 0x2545_f491_4f6c_dd1d;
        let mut next = move || {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            state
        };
        let rows = 300_000;
        let mut x = Vec::with_capacity(rows);
        let mut ids = Vec::with_capacity(rows);
        for r in 0..rows {
            let v = ((next() % 1000) as f64 - 500.0) * 10f64.powi((next() % 13) as i32 - 6);
            x.push(match r {
                r if r % 101 == 5 => super::super::rows::NA_NUMBER,
                12_345 => f64::NAN,
                _ => v,
            });
            ids.push((next() % GROUPS as u64) as u32);
        }
        (x, ids)
    }

    /// The states of each group as bits: the sum, the count, the extreme,
    /// and the marks of a missing cell and of a `NaN`.
    type States = Vec<(Option<u64>, u64, Option<u64>, bool, bool)>;

    fn states(part: &Part, op: Op) -> States {
        (0..GROUPS)
            .map(|k| {
                let sum = part
                    .sums
                    .get(k)
                    .map(|s| s.value().map_or(u64::MAX, f64::to_bits));
                let extreme = matches!(op, Op::Min | Op::Max)
                    .then(|| part.extreme(k).map_or(u64::MAX, f64::to_bits));
                (sum, part.count[k], extreme, part.missing[k], part.nan[k])
            })
            .collect()
    }

    #[test]
    fn the_states_of_many_groups_are_the_same_on_one_thread_and_on_several() {
        let (x, ids) = cells();
        let rows = x.len();
        // Three ranges of rows, whose sums merge on two ranges of groups.
        assert_eq!(kernel_threads(rows, GROUPS, 4), 3);
        const { assert!(2 * GROUPS / MERGES_PER_THREAD >= 2) };
        for op in [Op::Sum, Op::Mean, Op::Min, Op::Max] {
            for skip in [false, true] {
                let on = |threads| {
                    let part = column_states(
                        op,
                        Cells::Doubles(&x),
                        Some(&ids),
                        GROUPS,
                        rows,
                        skip,
                        threads,
                    );
                    states(&part, op)
                };
                let one = on(1);
                assert_eq!(one, on(4), "{op:?}, skip {skip}");
                // `skip` leaves out the missing cells and the `NaN` without a
                // mark.
                assert_eq!(one.iter().any(|s| s.3), !skip);
                assert_eq!(one.iter().filter(|s| s.4).count(), usize::from(!skip));
            }
        }
    }

    #[test]
    fn a_kernel_takes_fewer_threads_where_the_groups_are_many() {
        assert_eq!(kernel_threads(1_000_000, 1, 5), 5);
        assert_eq!(kernel_threads(1_000_000, 1_000, 5), 5);
        assert_eq!(kernel_threads(1_000_000, 100_000, 5), 2);
        assert_eq!(kernel_threads(1_000_000, 300_000, 5), 1);
        assert_eq!(kernel_threads(100_000, 1, 5), 1);
    }
}
