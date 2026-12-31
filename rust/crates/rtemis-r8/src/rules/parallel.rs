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
use std::sync::{Arc, Mutex};

use super::compile::Op;
use super::exact::{Bias, BiasedSums, ExactSum, PairSum, PairSums};
use crate::memory::{MemoryRefusal, try_collect, try_push, try_vec, try_with_capacity, try_zeros};

/// The part of a call's memory that holds the state of each group for its aggregates.
pub(crate) const STATES: &str = "the states of the aggregates";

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

/// The results of the ranges `parts`, or the first refusal among them.
pub(super) fn all_of<T>(parts: Vec<Result<T, MemoryRefusal>>) -> Result<Vec<T>, MemoryRefusal> {
    parts.into_iter().collect()
}

/// The values of the ranges `parts` of `n` places, in order, in one vector.
pub(super) fn joined<T: Copy>(
    parts: Vec<Result<Vec<T>, MemoryRefusal>>,
    n: usize,
) -> Result<Vec<T>, MemoryRefusal> {
    let mut parts = all_of(parts)?;
    if parts.len() == 1 {
        return Ok(parts.remove(0));
    }
    let mut out = try_with_capacity(n, STATES)?;
    parts.iter().for_each(|p| out.extend_from_slice(p));
    Ok(out)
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
    // Each thread computes at the precision of the calling thread, so that a
    // result is the same for any number of threads.
    let control = crate::math::FloatControl::current();
    std::thread::scope(|s| {
        let others: Vec<_> = bounds[1..]
            .iter()
            .map(|&(lo, hi)| {
                let run = &run;
                // A platform without threads, such as webR, runs the range on
                // the calling thread.
                let handle = std::thread::Builder::new()
                    .spawn_scoped(s, move || {
                        control.apply();
                        run(lo, hi)
                    })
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

/// The states of an aggregate of a column over all rows, for each group: the
/// sums of a column of a pass of [`sum_states`], or the least or the
/// greatest numbers of [`column_states`], with the marks of the groups. The
/// columns of a pass share its states, which no part copies.
#[derive(Clone)]
pub(super) struct Part {
    /// The sums of the groups of the columns of a pass, of a sum or a mean.
    sums: Option<Arc<Pass>>,
    /// The least or the greatest number of each group as its key in the total
    /// order of `f64::total_cmp` ([`order_key`]), so that `-0` orders below
    /// `0` and a comparison takes integers alone; a group without a number
    /// holds the key of a `NaN` ([`NONE_LEAST`], [`NONE_GREATEST`]), which no
    /// number reaches, since a `NaN` cell never joins the states.
    extremes: Vec<i64>,
    marks: Arc<Marks>,
    /// The part's column among the columns of `sums` and `marks`.
    column: usize,
}

impl Part {
    /// The number of groups.
    pub(super) fn groups(&self) -> usize {
        self.marks.groups
    }

    /// The rounded sum of group `k` of `sizes` rows (one group of `rows`
    /// without them), of a sum or a mean; `None` where the pass's bound
    /// leaves it to the exact pass.
    #[cfg(test)]
    pub(super) fn value(&self, k: usize, sizes: Option<&[u32]>, rows: usize) -> Option<f64> {
        let pass = self.sums.as_ref().expect("the sums of a sum or a mean");
        let n = sizes.map_or(rows, |s| s[k] as usize);
        pass.sums.value(k, self.column, n)
    }

    /// The rounded sum of each group of `sizes` rows, of a sum or a mean, and
    /// the groups whose sum the pass's bound leaves to the exact pass, those
    /// whose `states` is 0 alone, in order. The first column of a pass to
    /// ask rounds the sums of every column of the pass in one reading of its
    /// states, and each column takes its own.
    pub(super) fn values(
        &self,
        sizes: Option<&[u32]>,
        states: &[u8],
    ) -> Result<(Vec<f64>, Vec<usize>), MemoryRefusal> {
        let pass = self.sums.as_ref().expect("the sums of a sum or a mean");
        let taken = {
            let mut held = pass.rounded.lock().unwrap_or_else(|e| e.into_inner());
            if held.is_none() {
                let all: Vec<usize> = (0..pass.width).collect();
                let rounded = pass.sums.round(sizes, &all)?;
                *held = Some(rounded.into_iter().map(Some).collect());
            }
            held.as_mut().and_then(|h| h[self.column].take())
        };
        // A column used twice rounds its sums again.
        let Rounded {
            values,
            mut undecided,
        } = match taken {
            Some(rounded) => rounded,
            None => {
                let mut again = pass.sums.round(sizes, &[self.column])?;
                again.pop().expect("the sums of the column")
            }
        };
        undecided.retain(|&k| states[k] == 0);
        Ok((values, undecided))
    }

    /// Whether the sums are biased pairs ([`BiasedSums`]).
    pub(super) fn biased(&self) -> bool {
        self.sums.as_ref().is_some_and(|p| p.biased)
    }

    /// Whether the cells left out of the sums are counted, of `skip`.
    pub(super) fn skips(&self) -> bool {
        !self.marks.skipped.is_empty()
    }

    /// Whether a group has a missing cell, a `NaN`, or a cell that `skip`
    /// leaves out: without, each group is neither missing nor `NaN`, and
    /// counts its rows.
    pub(super) fn marked(&self) -> bool {
        self.marks.marked[self.column]
    }

    /// Whether group `k` has a missing cell, which `skip` leaves out.
    pub(super) fn missing(&self, k: usize) -> bool {
        self.marks.missing[self.marks.at(k, self.column)]
    }

    /// Whether group `k` has a `NaN` other than R's missing double.
    pub(super) fn nan(&self, k: usize) -> bool {
        self.marks.nan[self.marks.at(k, self.column)]
    }

    /// The cells with a value of group `k` of `size` cells, of a sum or a
    /// mean whose group has no missing cell or leaves them out, and no `NaN`.
    pub(super) fn count(&self, k: usize, size: usize) -> usize {
        let left_out = self
            .marks
            .skipped
            .get(self.marks.at(k, self.column))
            .map_or(0, |&n| n as usize);
        size - left_out
    }

    /// The least or the greatest number of group `k`, `None` where it has
    /// none.
    pub(super) fn extreme(&self, k: usize) -> Option<f64> {
        match self.extremes[k] {
            NONE_LEAST | NONE_GREATEST => None,
            key => Some(f64::from_bits(order_key(key) as u64)),
        }
    }

    /// The parts of the `width` columns of a pass whose states are `sums` and
    /// `marks`.
    fn of_pass(sums: Box<dyn PassSums>, marks: Marks, width: usize, biased: bool) -> Vec<Part> {
        let pass = Arc::new(Pass {
            sums,
            width,
            biased,
            rounded: Mutex::new(None),
        });
        let marks = Arc::new(marks);
        (0..width)
            .map(|column| Part {
                sums: Some(Arc::clone(&pass)),
                extremes: Vec::new(),
                marks: Arc::clone(&marks),
                column,
            })
            .collect()
    }
}

/// The sums of the groups of the columns of a pass, with their rounded values
/// once a column asks for them.
struct Pass {
    sums: Box<dyn PassSums>,
    width: usize,
    biased: bool,
    /// The rounded sums of each column that no part has taken.
    rounded: Mutex<Option<Vec<Option<Rounded>>>>,
}

/// The rounded sum of each group of a column, R's missing double where the
/// bound leaves it, and the groups it leaves to the exact pass, in order.
struct Rounded {
    values: Vec<f64>,
    undecided: Vec<usize>,
}

/// The sums of the groups of the columns of a pass.
trait PassSums: Send + Sync {
    /// The rounded sum of group `k` of `n` rows in column `c`.
    #[cfg(test)]
    fn value(&self, k: usize, c: usize, n: usize) -> Option<f64>;

    /// The rounded sums of the columns `columns`, in one reading of the
    /// states of the groups, whose rows `sizes` counts (one group without
    /// it).
    fn round(
        &self,
        sizes: Option<&[u32]>,
        columns: &[usize],
    ) -> Result<Vec<Rounded>, MemoryRefusal>;
}

impl<const W: usize> PassSums for Vec<PairSums<W>> {
    #[cfg(test)]
    fn value(&self, k: usize, c: usize, _: usize) -> Option<f64> {
        self[k].column(c).value()
    }

    fn round(&self, _: Option<&[u32]>, columns: &[usize]) -> Result<Vec<Rounded>, MemoryRefusal> {
        rounded(self.len(), columns, |k, c| self[k].column(c).value())
    }
}

impl<const W: usize> PassSums for Vec<[i64; W]> {
    #[cfg(test)]
    fn value(&self, k: usize, c: usize, _: usize) -> Option<f64> {
        PairSum::of_integer(self[k][c]).value()
    }

    fn round(&self, _: Option<&[u32]>, columns: &[usize]) -> Result<Vec<Rounded>, MemoryRefusal> {
        rounded(self.len(), columns, |k, c| {
            PairSum::of_integer(self[k][c]).value()
        })
    }
}

/// The biased sums of the groups of `W` columns, with the bias of each
/// column, and the cells of each column kept aside, below its least
/// magnitude, with their groups, in order of the groups.
struct Biased<const W: usize> {
    states: Vec<BiasedSums<W>>,
    bias: [Bias; W],
    aside: [Vec<(u32, f64)>; W],
}

impl<const W: usize> Biased<W> {
    /// The exact sum, rounded once, of group `k` in column `c` with its
    /// cells kept aside `cells`; `None` where the sum is not finite.
    fn with_aside(&self, k: usize, c: usize, cells: &[(u32, f64)]) -> Option<f64> {
        let (s, sigma) = (&self.states[k], self.bias[c].sigma);
        let hi = s.hi(c);
        if !(hi >= sigma && hi < 2.0 * sigma) {
            return None;
        }
        // `hi - 1.5σ` is exact, and the certificate makes `lo` exact.
        let mut sum = ExactSum::default();
        sum.add(hi - 1.5 * sigma);
        sum.add(s.lo(c));
        cells.iter().for_each(|&(_, v)| sum.add(v));
        Some(sum.value())
    }
}

impl<const W: usize> PassSums for Biased<W> {
    #[cfg(test)]
    fn value(&self, k: usize, c: usize, n: usize) -> Option<f64> {
        let cells: Vec<(u32, f64)> = self.aside[c]
            .iter()
            .copied()
            .filter(|&(j, _)| j as usize == k)
            .collect();
        if cells.is_empty() {
            self.states[k].value(c, &self.bias[c], n)
        } else {
            self.with_aside(k, c, &cells)
        }
    }

    /// Rounds every column of the pass in one reading of the states, and
    /// returns those of `columns`. A sum that the certificate of its column
    /// covers, of at most `cap - extra` rows, takes one addition in the
    /// loop; the others take [`BiasedSums::value`]; and one with cells kept
    /// aside, which only a column with its certificate holds, takes the
    /// exact sum of the pair and the cells.
    fn round(
        &self,
        sizes: Option<&[u32]>,
        columns: &[usize],
    ) -> Result<Vec<Rounded>, MemoryRefusal> {
        let sizes = sizes.expect("the groups of a biased pass");
        let g = self.states.len();
        let certain: [usize; W] = std::array::from_fn(|c| {
            let b = &self.bias[c];
            if b.certified && !b.exact_only {
                b.cap.saturating_sub(b.extra as usize)
            } else {
                0
            }
        });
        let sigma = self.bias.map(|b| b.sigma);
        let mut values: [Vec<f64>; W] = std::array::from_fn(|_| Vec::new());
        for v in &mut values {
            *v = try_with_capacity(g, STATES)?;
        }
        let mut undecided: [Vec<usize>; W] = std::array::from_fn(|_| Vec::new());
        for (k, (s, &n)) in self.states.iter().zip(sizes).enumerate() {
            for c in 0..W {
                let hi = s.hi(c);
                let one = n as usize <= certain[c] && hi >= sigma[c] && hi < 2.0 * sigma[c];
                let v = if one {
                    (hi - 1.5 * sigma[c]) + s.lo(c)
                } else {
                    match s.value(c, &self.bias[c], n as usize) {
                        Some(v) => v,
                        None => {
                            try_push(&mut undecided[c], k, STATES)?;
                            super::rows::NA_NUMBER
                        }
                    }
                };
                values[c].push(v);
            }
        }
        for (c, aside) in self.aside.iter().enumerate() {
            for cells in aside.chunk_by(|a, b| a.0 == b.0) {
                let k = cells[0].0 as usize;
                if let Some(v) = self.with_aside(k, c, cells) {
                    values[c][k] = v;
                }
            }
        }
        let of = |&c: &usize| Rounded {
            values: std::mem::take(&mut values[c]),
            undecided: std::mem::take(&mut undecided[c]),
        };
        Ok(columns.iter().map(of).collect())
    }
}

/// The rounded sums of `g` groups of the columns `columns`, `value` giving
/// the sum of a group and a column, in one reading of the groups.
#[inline(always)]
fn rounded(
    g: usize,
    columns: &[usize],
    value: impl Fn(usize, usize) -> Option<f64>,
) -> Result<Vec<Rounded>, MemoryRefusal> {
    let mut out: Vec<Rounded> = Vec::with_capacity(columns.len());
    for _ in columns {
        out.push(Rounded {
            values: try_with_capacity(g, STATES)?,
            undecided: Vec::new(),
        });
    }
    for k in 0..g {
        for (o, &c) in out.iter_mut().zip(columns) {
            match value(k, c) {
                Some(v) => o.values.push(v),
                None => {
                    o.values.push(super::rows::NA_NUMBER);
                    try_push(&mut o.undecided, k, STATES)?;
                }
            }
        }
    }
    Ok(out)
}

/// The marks of a missing cell and of a `NaN` of each group and column of a
/// pass, at `k * width + c`, and with `skip` the cells left out.
#[derive(Clone)]
struct Marks {
    groups: usize,
    width: usize,
    missing: Vec<bool>,
    nan: Vec<bool>,
    skipped: Vec<u64>,
    /// Whether a group of each column has a mark or a cell left out, set
    /// with each mark, so that a column without one reads no mark.
    marked: Vec<bool>,
}

impl Marks {
    fn new(groups: usize, width: usize, skip: bool) -> Result<Marks, MemoryRefusal> {
        let n = groups * width;
        Ok(Marks {
            groups,
            width,
            missing: try_zeros(n, STATES)?,
            nan: try_zeros(n, STATES)?,
            skipped: try_zeros(if skip { n } else { 0 }, STATES)?,
            marked: vec![false; width],
        })
    }

    /// The place of group `k` in column `c`.
    #[inline(always)]
    fn at(&self, k: usize, c: usize) -> usize {
        k * self.width + c
    }

    /// Marks the cell `v` of group `k` in column `c`, a `NaN` or missing, or
    /// counts a missing one with `skip`.
    fn note(&mut self, k: usize, c: usize, v: f64, skip: bool) {
        let i = self.at(k, c);
        self.marked[c] = true;
        if !crate::access::is_na_real(v) {
            self.nan[i] = true;
        } else if skip {
            self.skipped[i] += 1;
        } else {
            self.missing[i] = true;
        }
    }

    /// Adds the marks of `other`, of other rows; marks without one read
    /// none of their cells.
    fn merge(&mut self, other: &Marks) {
        if !other.marked.contains(&true) {
            return;
        }
        for (a, b) in self.marked.iter_mut().zip(&other.marked) {
            *a |= b;
        }
        for (a, b) in self.missing.iter_mut().zip(&other.missing) {
            *a |= b;
        }
        for (a, b) in self.nan.iter_mut().zip(&other.nan) {
            *a |= b;
        }
        for (a, b) in self.skipped.iter_mut().zip(&other.skipped) {
            *a += b;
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

/// The most rows of a group whose biased sums decide their rounding by the
/// bound of the plain sum of the errors where the column has no
/// certificate. The bound grows as the cube of the rows: above them, a
/// column whose first rows hold a nonzero number below the least magnitude
/// of its bias takes the pair of TwoSums, whose bound follows each group.
const UNCERTIFIED_ROWS: usize = 256;

/// The cells below the least magnitude of its bias that a range keeps aside
/// in a column with its certificate, one in each 2^16 rows and at least
/// [`ASIDE_LEAST`]; past them, the column adds them and has no certificate.
/// Each stride with one is read twice.
const ASIDE_SHIFT: u32 = 16;

/// The least number of cells that a range keeps aside in a column.
const ASIDE_LEAST: usize = 16;

/// The least or the greatest numbers of the groups of one range of rows, as
/// keys, in lanes, with their marks.
struct Extremes {
    keys: Vec<i64>,
    marks: Marks,
}

/// The extremes that one pass over the rows keeps for each group: the least,
/// the greatest, or both, the least first.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Ends {
    Least,
    Greatest,
    Both,
}

impl Ends {
    /// The keys of a group's state.
    fn width(self) -> usize {
        if self == Ends::Both { 2 } else { 1 }
    }

    /// Whether key `j` of a group's state is its least number.
    fn least(self, j: usize) -> bool {
        self == Ends::Least || (self == Ends::Both && j == 0)
    }

    /// The key of `j` of a group without a number.
    fn none(self, j: usize) -> i64 {
        if self.least(j) {
            NONE_LEAST
        } else {
            NONE_GREATEST
        }
    }

    /// Key `j` of two states of one group, merged.
    fn merge(self, j: usize, a: i64, b: i64) -> i64 {
        if self.least(j) { a.min(b) } else { a.max(b) }
    }
}

/// The states of `min` or `max` of the cells `x` in the groups `ids` (one
/// group without them), over `threads` threads.
pub(super) fn column_states(
    op: Op,
    x: Cells<'_>,
    ids: Option<&[u32]>,
    g: usize,
    rows: usize,
    skip: bool,
    threads: usize,
) -> Result<Part, MemoryRefusal> {
    let ends = if op == Op::Min {
        Ends::Least
    } else {
        Ends::Greatest
    };
    let mut parts = extremes(ends, x, ids, g, rows, skip, threads)?;
    Ok(parts.pop().expect("the part of the column"))
}

/// The states of `min` and of `max` of the cells `x` in the groups `ids` (one
/// group without them), over `threads` threads, in one pass over the rows,
/// which reads each cell and its group once for both: the parts of
/// [`column_states`] of `min` and of `max`, which share their marks.
pub(super) fn column_extremes(
    x: Cells<'_>,
    ids: Option<&[u32]>,
    g: usize,
    rows: usize,
    skip: bool,
    threads: usize,
) -> Result<[Part; 2], MemoryRefusal> {
    let mut parts = extremes(Ends::Both, x, ids, g, rows, skip, threads)?.into_iter();
    let least = parts.next().expect("the part of the least");
    let greatest = parts.next().expect("the part of the greatest");
    Ok([least, greatest])
}

/// The states of the extremes `ends` of [`column_states`] and
/// [`column_extremes`], a part for each extreme: each group's state holds the
/// key of each, side by side.
fn extremes(
    ends: Ends,
    x: Cells<'_>,
    ids: Option<&[u32]>,
    g: usize,
    rows: usize,
    skip: bool,
    threads: usize,
) -> Result<Vec<Part>, MemoryRefusal> {
    let w = ends.width();
    let none = |n: usize| try_collect((0..n * w).map(|i| ends.none(i % w)), STATES);
    let lanes = if g <= LANED_GROUPS { LANES } else { 1 };
    let threads = kernel_threads(rows, g, threads);
    let parts = over_ranges(rows, threads, |lo, hi, cancel| {
        let mut part = Extremes {
            keys: none(g * lanes)?,
            marks: Marks::new(g * lanes, 1, false)?,
        };
        let mut at = lo;
        while at < hi {
            if cancel.load(Ordering::Relaxed) {
                break;
            }
            crate::progress::tick_block();
            let end = (at + STRIDE).min(hi);
            let keys = ids.map(|ids| &ids[at..end]);
            let least_of = |s: &mut [i64], k: usize, v: f64| {
                s[k] = s[k].min(order_key(v.to_bits() as i64));
            };
            let greatest_of = |s: &mut [i64], k: usize, v: f64| {
                s[k] = s[k].max(order_key(v.to_bits() as i64));
            };
            let both = |s: &mut [i64], k: usize, v: f64| {
                let key = order_key(v.to_bits() as i64);
                s[2 * k] = s[2 * k].min(key);
                s[2 * k + 1] = s[2 * k + 1].max(key);
            };
            let rows = (at, lanes, skip);
            match (x, ends) {
                (Cells::Doubles(v), Ends::Least) => {
                    fold(&mut part, rows, &v[at..end], keys, |v| v, least_of)
                }
                (Cells::Doubles(v), Ends::Greatest) => {
                    fold(&mut part, rows, &v[at..end], keys, |v| v, greatest_of)
                }
                (Cells::Doubles(v), Ends::Both) => {
                    fold(&mut part, rows, &v[at..end], keys, |v| v, both)
                }
                (Cells::Integers(v), Ends::Least) => {
                    fold(&mut part, rows, &v[at..end], keys, integer_number, least_of)
                }
                (Cells::Integers(v), Ends::Greatest) => fold(
                    &mut part,
                    rows,
                    &v[at..end],
                    keys,
                    integer_number,
                    greatest_of,
                ),
                (Cells::Integers(v), Ends::Both) => {
                    fold(&mut part, rows, &v[at..end], keys, integer_number, both)
                }
            }
            at = end;
        }
        // The lanes of each group, merged.
        if lanes == 1 {
            return Ok(part);
        }
        let mut out = Extremes {
            keys: none(g)?,
            marks: Marks::new(g, 1, false)?,
        };
        out.marks.marked = part.marks.marked.clone();
        let marked = out.marks.marked[0];
        for k in 0..g {
            for l in k * lanes..(k + 1) * lanes {
                for j in 0..w {
                    let a = &mut out.keys[k * w + j];
                    *a = ends.merge(j, *a, part.keys[l * w + j]);
                }
                if marked {
                    out.marks.missing[k] |= part.marks.missing[l];
                    out.marks.nan[k] |= part.marks.nan[l];
                }
            }
        }
        Ok(out)
    });
    let mut parts = all_of(parts)?.into_iter();
    let mut out = parts.next().expect("one part at least");
    for p in parts {
        for (i, (a, &b)) in out.keys.iter_mut().zip(&p.keys).enumerate() {
            *a = ends.merge(i % w, *a, b);
        }
        out.marks.merge(&p.marks);
    }
    let marks = Arc::new(out.marks);
    let part = |extremes: Vec<i64>| Part {
        sums: None,
        extremes,
        marks: Arc::clone(&marks),
        column: 0,
    };
    if w == 1 {
        return Ok(vec![part(out.keys)]);
    }
    (0..w)
        .map(|j| {
            let keys = out.keys.iter().skip(j).step_by(w).copied();
            try_collect(keys, STATES).map(part)
        })
        .collect()
}

/// The columns of a sum or a mean that one pass over the rows adds: the
/// additions of a row to them run side by side, and the pass reads the
/// group of each row once for all of them.
pub(super) const SUM_COLUMNS: usize = 4;

/// The states of `sum` and `mean` of each of the columns `cols` in the `g`
/// groups `ids` (one group without them), whose largest holds `largest`
/// rows, over `threads` threads, a part for each column in order. The
/// columns of one kind go [`SUM_COLUMNS`] at a time in one pass over the
/// rows: doubles in a [`BiasedSums`] for each group where the groups are
/// more than [`LANED_GROUPS`] ([`biased_columns`]), in a [`PairSum`]
/// otherwise, and whole numbers in an `i64`, exact, where the rows are
/// fewer than 2^32, so that the sum of the rows holds.
pub(super) fn sum_states(
    cols: &[Cells<'_>],
    ids: Option<&[u32]>,
    g: usize,
    largest: usize,
    rows: usize,
    skip: bool,
    threads: usize,
) -> Result<Vec<Part>, MemoryRefusal> {
    let threads = kernel_threads(rows, g, threads);
    let wide = (rows as u64) < 1 << 32;
    let mut out: Vec<Option<Part>> = (0..cols.len()).map(|_| None).collect();
    let mut doubles = Vec::new();
    let mut integers = Vec::new();
    let mut whole = Vec::new();
    for (c, x) in cols.iter().enumerate() {
        match x {
            Cells::Doubles(v) => doubles.push((c, *v)),
            Cells::Integers(v) if wide => whole.push((c, *v)),
            Cells::Integers(v) => integers.push((c, *v)),
        }
    }
    let at = Sums {
        ids,
        g,
        largest,
        rows,
        skip,
        threads,
    };
    let mut put = |chunk: &[usize], parts: Vec<Part>| {
        for (&c, p) in chunk.iter().zip(parts) {
            out[c] = Some(p);
        }
    };
    let biased = g > LANED_GROUPS && ids.is_some();
    let (biased_doubles, doubles) = biased_columns(&doubles, biased, largest, &|v| v);
    let (biased_integers, integers) = biased_columns(&integers, biased, largest, &integer_number);
    for chunk in biased_doubles.chunks(SUM_COLUMNS) {
        let at_c: Vec<usize> = chunk.iter().map(|b| b.0).collect();
        let xs: Vec<&[f64]> = chunk.iter().map(|b| b.1).collect();
        let starts: Vec<f64> = chunk.iter().map(|b| b.2).collect();
        put(&at_c, at.biased(&xs, &starts, |v| v)?);
    }
    for chunk in biased_integers.chunks(SUM_COLUMNS) {
        let at_c: Vec<usize> = chunk.iter().map(|b| b.0).collect();
        let xs: Vec<&[i32]> = chunk.iter().map(|b| b.1).collect();
        let starts: Vec<f64> = chunk.iter().map(|b| b.2).collect();
        put(&at_c, at.biased(&xs, &starts, integer_number)?);
    }
    for chunk in doubles.chunks(SUM_COLUMNS) {
        let (at_c, xs): (Vec<usize>, Vec<&[f64]>) = chunk.iter().copied().unzip();
        put(&at_c, at.pairs(&xs, |v| v)?);
    }
    for chunk in integers.chunks(SUM_COLUMNS) {
        let (at_c, xs): (Vec<usize>, Vec<&[i32]>) = chunk.iter().copied().unzip();
        put(&at_c, at.pairs(&xs, integer_number)?);
    }
    for chunk in whole.chunks(SUM_COLUMNS) {
        let (at_c, xs): (Vec<usize>, Vec<&[i32]>) = chunk.iter().copied().unzip();
        put(&at_c, at.integers(&xs)?);
    }
    let parts = out.into_iter().map(|p| p.expect("a part for each column"));
    Ok(parts.collect())
}

/// The states of `sum` and `mean` of column `x` as [`sum_states`] gives
/// them, in a [`PairSum`] for each group whatever the groups.
pub(super) fn paired_states(
    x: Cells<'_>,
    ids: Option<&[u32]>,
    g: usize,
    rows: usize,
    skip: bool,
    threads: usize,
) -> Result<Part, MemoryRefusal> {
    let at = Sums {
        ids,
        g,
        largest: rows,
        rows,
        skip,
        threads: kernel_threads(rows, g, threads),
    };
    let mut parts = match x {
        Cells::Doubles(v) => at.pairs(&[v], |v| v),
        Cells::Integers(v) => at.pairs(&[v], integer_number),
    }?;
    Ok(parts.pop().expect("the part of the column"))
}

/// The columns `xs` whose sums take a [`BiasedSums`] for each group, with
/// the largest magnitude of a finite cell of their first rows, and the
/// others. With `biased`, every column takes them but one that the bound
/// of its sums would not decide: a column whose first rows hold a number
/// past any bias, or, with more than [`UNCERTIFIED_ROWS`] rows in the
/// largest group, a nonzero number below the least magnitude of the bias
/// they give, so that the column has no certificate.
#[allow(clippy::type_complexity)]
fn biased_columns<'x, V: Copy>(
    xs: &[(usize, &'x [V])],
    biased: bool,
    largest: usize,
    number: &impl Fn(V) -> f64,
) -> (Vec<(usize, &'x [V], f64)>, Vec<(usize, &'x [V])>) {
    if !biased {
        return (Vec::new(), xs.to_vec());
    }
    let mut out = (Vec::new(), Vec::new());
    for &(c, x) in xs {
        let (most, least) = first_rows(&x[..STRIDE.min(x.len())], number);
        let most = f64::from_bits(most);
        let bias = Bias::new(most, largest);
        let small = least < bias.least_magnitude().to_bits() - 1;
        if bias.exact_only || (largest > UNCERTIFIED_ROWS && small) {
            out.1.push((c, x));
        } else {
            out.0.push((c, x, most));
        }
    }
    out
}

/// The bits of the largest finite magnitude of `cells`, and those of the
/// least nonzero magnitude less 1: a `NaN` and an infinity count as 0 for the
/// first, and 0 wraps above every magnitude for the second. Eight
/// accumulators, so that the comparisons of consecutive cells overlap.
fn first_rows<V: Copy>(cells: &[V], number: &impl Fn(V) -> f64) -> (u64, u64) {
    let mut most = [0u64; 8];
    let mut least = [u64::MAX; 8];
    let mut take = |j: usize, v: V| {
        let bits = number(v).to_bits() & MAGNITUDE;
        let finite = if bits < f64::INFINITY.to_bits() {
            bits
        } else {
            0
        };
        most[j] = most[j].max(finite);
        least[j] = least[j].min(bits.wrapping_sub(1));
    };
    let (chunks, rest) = cells.as_chunks::<8>();
    for chunk in chunks {
        chunk.iter().enumerate().for_each(|(j, &v)| take(j, v));
    }
    rest.iter().enumerate().for_each(|(j, &v)| take(j, v));
    (
        most.into_iter().fold(0, u64::max),
        least.into_iter().fold(u64::MAX, u64::min),
    )
}

/// A whole number as a double, R's missing double where it is missing.
#[inline(always)]
fn integer_number(v: i32) -> f64 {
    if v == i32::MIN {
        super::rows::NA_NUMBER
    } else {
        f64::from(v)
    }
}

/// Adds row `i` of the columns `block` to `state`, a missing cell or a `NaN`
/// as 0; whether the row holds one. A function rather than a closure, so that
/// the compiler inlines it into the loops of one lane of [`Sums::pairs_of`].
///
/// # Safety
///
/// Each slice of `block` holds more than `i` cells.
#[inline(always)]
unsafe fn add_row<V: Copy, const W: usize>(
    state: &mut PairSums<W>,
    block: &[&[V]; W],
    i: usize,
    number: &impl Fn(V) -> f64,
) -> bool {
    let mut x = [0.0; W];
    let mut any = false;
    for (v, b) in x.iter_mut().zip(block) {
        // SAFETY: the caller's.
        *v = number(unsafe { *b.get_unchecked(i) });
        any |= v.is_nan();
    }
    if any {
        for v in &mut x {
            if v.is_nan() {
                *v = 0.0;
            }
        }
    }
    state.add(x);
    any
}

/// The bits of a double's magnitude.
const MAGNITUDE: u64 = !(1 << 63);

/// Adds row `i` of the columns `block` to `state`, a cell whose magnitude's
/// bits lie outside its column's `bounds` ([`Bias::bounds`]) as 0; whether a
/// cell of the row lies outside them. A function, as [`add_row`] is.
///
/// # Safety
///
/// Each slice of `block` holds more than `i` cells.
#[inline(always)]
unsafe fn add_biased_row<V: Copy, const W: usize>(
    state: &mut BiasedSums<W>,
    block: &[&[V]; W],
    i: usize,
    number: &impl Fn(V) -> f64,
    bounds: &[(u64, u64); W],
) -> bool {
    let mut x = [0.0; W];
    let mut any = false;
    for c in 0..W {
        // SAFETY: the caller's.
        x[c] = number(unsafe { *block[c].get_unchecked(i) });
        let bits = x[c].to_bits() & MAGNITUDE;
        any |= (bits > bounds[c].0) | (bits.wrapping_sub(1) < bounds[c].1);
    }
    if any {
        for (v, b) in x.iter_mut().zip(bounds) {
            let bits = v.to_bits() & MAGNITUDE;
            if (bits > b.0) | (bits.wrapping_sub(1) < b.1) {
                *v = 0.0;
            }
        }
    }
    state.add(x);
    any
}

/// Holds column `c` of `states` against a `σ` that holds a cell of magnitude
/// `x`, and checks the cells `earlier` against the new `λ` where the column
/// keeps its certificate; leaves the column to the exact pass where no `σ`
/// holds the cell.
fn grow<V: Copy, const W: usize>(
    states: &mut [BiasedSums<W>],
    bias: &mut Bias,
    c: usize,
    x: f64,
    earlier: &[V],
    number: &impl Fn(V) -> f64,
) {
    let Some(to) = bias.grown(x) else {
        bias.give_up();
        return;
    };
    let (from, least) = (bias.sigma, bias.least_magnitude());
    states.iter_mut().for_each(|s| s.rebase(c, from, to));
    bias.take(to);
    if bias.certified && between(earlier, number, least, bias.least_magnitude()) {
        bias.certified = false;
    }
}

/// Whether a cell of `cells` has a magnitude of at least `from` and below
/// `to`: a cell of the sums of a column with its certificate that the
/// certificate of a larger `σ` does not cover, those below `from` being kept
/// aside.
fn between<V: Copy>(cells: &[V], number: &impl Fn(V) -> f64, from: f64, to: f64) -> bool {
    let (from, to) = (from.to_bits(), to.to_bits());
    cells.iter().any(|&v| {
        let bits = number(v).to_bits() & MAGNITUDE;
        bits >= from && bits < to
    })
}

/// Adds the cells of column `c` kept `aside` to their groups' `states`.
fn add_aside<const W: usize>(states: &mut [BiasedSums<W>], c: usize, aside: &mut Vec<(u32, f64)>) {
    for (k, v) in aside.drain(..) {
        states[k as usize].add_one(c, v);
    }
}

/// The rows and groups of [`sum_states`].
struct Sums<'i> {
    ids: Option<&'i [u32]>,
    g: usize,
    /// The rows of the largest group.
    largest: usize,
    rows: usize,
    skip: bool,
    threads: usize,
}

impl Sums<'_> {
    /// The parts of the columns `xs`, at most [`SUM_COLUMNS`], whose cells
    /// `number` gives as doubles, in a [`BiasedSums`] for each group, of
    /// groups with ids; `starts` holds the largest magnitude of the first
    /// rows of each column, of its first bias.
    fn biased<V: Copy + Sync>(
        &self,
        xs: &[&[V]],
        starts: &[f64],
        number: impl Fn(V) -> f64 + Sync,
    ) -> Result<Vec<Part>, MemoryRefusal> {
        let ids = self.ids.expect("the groups of biased sums");
        match xs.len() {
            1 => self.biased_of::<V, 1>(ids, xs, starts, number),
            2 => self.biased_of::<V, 2>(ids, xs, starts, number),
            3 => self.biased_of::<V, 3>(ids, xs, starts, number),
            _ => self.biased_of::<V, 4>(ids, xs, starts, number),
        }
    }

    /// The parts of the columns `xs`, at most [`SUM_COLUMNS`], whose cells
    /// `number` gives as doubles, in a [`PairSum`] for each group, in
    /// [`LANES`] lanes where the groups are at most [`LANED_GROUPS`].
    fn pairs<V: Copy + Sync>(
        &self,
        xs: &[&[V]],
        number: impl Fn(V) -> f64 + Sync,
    ) -> Result<Vec<Part>, MemoryRefusal> {
        let laned = self.g <= LANED_GROUPS;
        match (xs.len(), laned) {
            (1, true) => self.pairs_of::<V, 1, LANES>(xs, number),
            (2, true) => self.pairs_of::<V, 2, LANES>(xs, number),
            (3, true) => self.pairs_of::<V, 3, LANES>(xs, number),
            (_, true) => self.pairs_of::<V, 4, LANES>(xs, number),
            (1, false) => self.pairs_of::<V, 1, 1>(xs, number),
            (2, false) => self.pairs_of::<V, 2, 1>(xs, number),
            (3, false) => self.pairs_of::<V, 3, 1>(xs, number),
            (_, false) => self.pairs_of::<V, 4, 1>(xs, number),
        }
    }

    /// [`Sums::pairs`] of `W` columns in `L` lanes for each group.
    fn pairs_of<V: Copy + Sync, const W: usize, const L: usize>(
        &self,
        xs: &[&[V]],
        number: impl Fn(V) -> f64 + Sync,
    ) -> Result<Vec<Part>, MemoryRefusal> {
        let g = self.g;
        let skip = self.skip;
        let xs: [&[V]; W] = std::array::from_fn(|c| xs[c]);
        let parts = over_ranges(self.rows, self.threads, |lo, hi, cancel| {
            let mut states = try_vec(g * L, PairSums::<W>::default(), STATES)?;
            let mut marks = Marks::new(g, W, skip)?;
            let mut at = lo;
            while at < hi {
                if cancel.load(Ordering::Relaxed) {
                    break;
                }
                crate::progress::tick_block();
                let end = (at + STRIDE).min(hi);
                let n = end - at;
                let block: [&[V]; W] = xs.map(|x| &x[at..at + n]);
                let keys = self.ids.map(|ids| &ids[at..at + n]);
                // A missing cell or a `NaN` adds 0, and a block that holds
                // one is read again for the marks, so that the rows without
                // one take no branch but the test.
                let mut odd = false;
                // One lane takes a loop over the rows through `add_row()`, and
                // several lanes a closure for each row that holds the row's
                // code: in the package's release build (LTO, one codegen
                // unit), the loop takes 0.73 ns a cell over 5 groups in 8
                // lanes against 0.53 for the closure, and a closure 0.86 ns
                // over 10^5 groups in one lane against 0.71 for the loop.
                if L == 1 {
                    match keys {
                        Some(keys) => {
                            for i in 0..n {
                                // SAFETY: `keys` holds `n` groups, and `i < n`.
                                let k = unsafe { *keys.get_unchecked(i) } as usize;
                                // SAFETY: each slice of `block` holds `n`
                                // cells, and `i < n`.
                                odd |= unsafe { add_row(&mut states[k], &block, i, &number) };
                            }
                        }
                        None => {
                            for i in 0..n {
                                // SAFETY: as above.
                                odd |= unsafe { add_row(&mut states[0], &block, i, &number) };
                            }
                        }
                    }
                } else {
                    let mut one = |k: usize, i: usize| {
                        let mut x = [0.0; W];
                        let mut any = false;
                        for (v, b) in x.iter_mut().zip(&block) {
                            // SAFETY: each slice of `block` holds `n` cells,
                            // and `i < n`.
                            *v = number(unsafe { *b.get_unchecked(i) });
                            any |= v.is_nan();
                        }
                        if any {
                            odd = true;
                            for v in &mut x {
                                if v.is_nan() {
                                    *v = 0.0;
                                }
                            }
                        }
                        states[k * L + ((at + i) & (L - 1))].add(x);
                    };
                    match keys {
                        // SAFETY: `keys` holds `n` groups, and `i < n`.
                        Some(keys) => {
                            (0..n).for_each(|i| one(unsafe { *keys.get_unchecked(i) } as usize, i))
                        }
                        None => (0..n).for_each(|i| one(0, i)),
                    }
                }
                if odd {
                    for i in 0..n {
                        let k = keys.map_or(0, |keys| keys[i] as usize);
                        for (c, b) in block.iter().enumerate() {
                            let v = number(b[i]);
                            if v.is_nan() {
                                marks.note(k, c, v, skip);
                            }
                        }
                    }
                }
                at = end;
            }
            // The lanes of each group, merged in order.
            let states = if L == 1 {
                states
            } else {
                let merged = states.as_chunks::<L>().0.iter().map(|lanes| {
                    let mut s = lanes[0];
                    lanes[1..].iter().for_each(|l| s.merge(l));
                    s
                });
                try_collect(merged, STATES)?
            };
            Ok((states, marks))
        });
        let (sums, marks) = merged(all_of(parts)?, |a, b| a.merge(b), self.threads);
        Ok(Part::of_pass(Box::new(sums), marks, W, false))
    }

    /// [`Sums::biased`] of `W` columns in a [`BiasedSums`] for each group of
    /// `ids`. The bias of each column starts from `starts`, the largest
    /// magnitude of its first stride, which every range shares. A cell
    /// outside the bounds of its column adds 0 in the loop, and its stride
    /// is read again: a missing cell or a `NaN` is marked; an infinity makes
    /// its group's sum not finite, which the exact pass sums; a larger number
    /// grows `σ`, each group's sum held against the new one and the earlier
    /// rows checked against the new `λ`, and adds; and a nonzero number below
    /// `λ` is kept aside while the column has its certificate, up to the
    /// cells of [`ASIDE_SHIFT`], and adds otherwise. A column without its
    /// certificate adds the cells it kept aside.
    fn biased_of<V: Copy + Sync, const W: usize>(
        &self,
        ids: &[u32],
        xs: &[&[V]],
        starts: &[f64],
        number: impl Fn(V) -> f64 + Sync,
    ) -> Result<Vec<Part>, MemoryRefusal> {
        let g = self.g;
        let skip = self.skip;
        let xs: [&[V]; W] = std::array::from_fn(|c| xs[c]);
        let start: [Bias; W] = std::array::from_fn(|c| Bias::new(starts[c], self.largest));
        let parts = over_ranges(self.rows, self.threads, |lo, hi, cancel| {
            let mut bias = start;
            let mut states = try_vec(g, BiasedSums::<W>::new(&bias), STATES)?;
            let mut marks = Marks::new(g, W, skip)?;
            let mut aside: [Vec<(u32, f64)>; W] = std::array::from_fn(|_| Vec::new());
            let most = ((hi - lo) >> ASIDE_SHIFT).max(ASIDE_LEAST);
            let mut at = lo;
            while at < hi {
                if cancel.load(Ordering::Relaxed) {
                    break;
                }
                crate::progress::tick_block();
                let end = (at + STRIDE).min(hi);
                let n = end - at;
                let block: [&[V]; W] = xs.map(|x| &x[at..end]);
                let keys = &ids[at..end];
                let bounds = bias.map(|b| b.bounds());
                let mut odd = false;
                for i in 0..n {
                    // SAFETY: `keys` holds `n` groups, and `i < n`.
                    let k = unsafe { *keys.get_unchecked(i) } as usize;
                    // SAFETY: each slice of `block` holds `n` cells, and
                    // `i < n`.
                    odd |= unsafe { add_biased_row(&mut states[k], &block, i, &number, &bounds) };
                }
                if odd {
                    for (i, &k) in keys.iter().enumerate() {
                        let k = k as usize;
                        for c in 0..W {
                            let v = number(block[c][i]);
                            let bits = v.to_bits() & MAGNITUDE;
                            if bits <= bounds[c].0 {
                                // Added in the loop where at least `λ` or 0.
                                if bits.wrapping_sub(1) < bounds[c].1 {
                                    if bias[c].certified && aside[c].len() < most {
                                        aside[c].push((k as u32, v));
                                    } else {
                                        bias[c].certified = false;
                                        states[k].add_one(c, v);
                                    }
                                }
                            } else if v.is_nan() {
                                marks.note(k, c, v, skip);
                            } else if !bias[c].exact_only {
                                if v.is_finite() && v.abs() > bias[c].largest_magnitude() {
                                    let earlier = &xs[c][lo..end];
                                    grow(&mut states, &mut bias[c], c, v.abs(), earlier, &number);
                                }
                                if !bias[c].exact_only {
                                    states[k].add_one(c, v);
                                }
                            }
                        }
                    }
                }
                at = end;
            }
            for c in 0..W {
                if !bias[c].certified {
                    add_aside(&mut states, c, &mut aside[c]);
                }
            }
            Ok((states, marks, bias, lo..hi, aside))
        });
        // The ranges held against the largest `σ` of each column, their rows
        // checked against its `λ`: one more error for each range merged.
        let mut parts = all_of(parts)?;
        let mut bias = parts[0].2;
        for c in 0..W {
            if parts.iter().any(|p| p.2[c].exact_only) {
                bias[c].give_up();
            } else {
                let sigma = parts.iter().map(|p| p.2[c].sigma).fold(0.0, f64::max);
                for (states, _, b, rows, _) in parts.iter_mut() {
                    if b[c].sigma < sigma {
                        let (from, least) = (b[c].sigma, b[c].least_magnitude());
                        states.iter_mut().for_each(|s| s.rebase(c, from, sigma));
                        b[c].take(sigma);
                        if b[c].certified
                            && between(&xs[c][rows.clone()], &number, least, b[c].least_magnitude())
                        {
                            b[c].certified = false;
                        }
                    }
                }
                bias[c].sigma = sigma;
                bias[c].least = parts.iter().map(|p| p.2[c].least).fold(sigma, f64::min);
                bias[c].extra =
                    parts.iter().map(|p| p.2[c].extra).sum::<u32>() + parts.len() as u32 - 1;
                bias[c].certified = parts.iter().all(|p| p.2[c].certified)
                    && bias[c].extra as usize <= super::exact::EXTRA_ERRORS;
            }
            if !bias[c].certified {
                for (states, _, _, _, aside) in parts.iter_mut() {
                    add_aside(states, c, &mut aside[c]);
                }
            }
        }
        let sigma = bias.map(|b| b.sigma);
        let mut aside: [Vec<(u32, f64)>; W] =
            std::array::from_fn(|c| parts.iter_mut().flat_map(|p| p.4[c].drain(..)).collect());
        aside.iter_mut().for_each(|a| a.sort_by_key(|&(k, _)| k));
        let parts = parts.into_iter().map(|(s, m, ..)| (s, m)).collect();
        let (states, marks) = merged(parts, |a, b| a.merge(b, &sigma), self.threads);
        Ok(Part::of_pass(
            Box::new(Biased {
                states,
                bias,
                aside,
            }),
            marks,
            W,
            true,
        ))
    }

    /// The parts of the whole-number columns `xs`, at most [`SUM_COLUMNS`],
    /// in an `i64` for each group, which holds the sum of fewer than 2^32
    /// cells.
    fn integers(&self, xs: &[&[i32]]) -> Result<Vec<Part>, MemoryRefusal> {
        match xs.len() {
            1 => self.integers_of::<1>(xs),
            2 => self.integers_of::<2>(xs),
            3 => self.integers_of::<3>(xs),
            _ => self.integers_of::<4>(xs),
        }
    }

    /// [`Sums::integers`] of `W` columns.
    fn integers_of<const W: usize>(&self, xs: &[&[i32]]) -> Result<Vec<Part>, MemoryRefusal> {
        let g = self.g;
        let skip = self.skip;
        let xs: [&[i32]; W] = std::array::from_fn(|c| xs[c]);
        let parts = over_ranges(self.rows, self.threads, |lo, hi, cancel| {
            let mut sums: Vec<[i64; W]> = try_zeros(g, STATES)?;
            let mut marks = Marks::new(g, W, skip)?;
            let mut at = lo;
            while at < hi {
                if cancel.load(Ordering::Relaxed) {
                    break;
                }
                crate::progress::tick_block();
                let end = (at + STRIDE).min(hi);
                let n = end - at;
                let block: [&[i32]; W] = xs.map(|x| &x[at..at + n]);
                let keys = self.ids.map(|ids| &ids[at..at + n]);
                let mut odd = false;
                let mut one = |k: usize, i: usize| {
                    let mut any = false;
                    for (s, b) in sums[k].iter_mut().zip(&block) {
                        // SAFETY: each slice of `block` holds `n` cells, and
                        // `i < n`.
                        let v = unsafe { *b.get_unchecked(i) };
                        let missing = v == i32::MIN;
                        any |= missing;
                        *s += if missing { 0 } else { i64::from(v) };
                    }
                    odd |= any;
                };
                match keys {
                    // SAFETY: `keys` holds `n` groups, and `i < n`.
                    Some(keys) => {
                        (0..n).for_each(|i| one(unsafe { *keys.get_unchecked(i) } as usize, i))
                    }
                    None => (0..n).for_each(|i| one(0, i)),
                }
                if odd {
                    for i in 0..n {
                        let k = keys.map_or(0, |keys| keys[i] as usize);
                        for (c, b) in block.iter().enumerate() {
                            if b[i] == i32::MIN {
                                marks.note(k, c, super::rows::NA_NUMBER, skip);
                            }
                        }
                    }
                }
                at = end;
            }
            Ok((sums, marks))
        });
        // The rows are fewer than 2^32, so that each sum holds in an `i64`.
        let (sums, marks) = merged(
            all_of(parts)?,
            |a: &mut [i64; W], b| {
                for c in 0..W {
                    a[c] += b[c];
                }
            },
            self.threads,
        );
        Ok(Part::of_pass(Box::new(sums), marks, W, false))
    }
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

/// The merges of the states of groups on one thread, below which the merge
/// of the parts stays on the calling thread.
const MERGES_PER_THREAD: usize = 1 << 14;

/// The states of the groups of consecutive ranges of rows, with their marks,
/// merged in order by `merge`: by ranges of groups, on at most `threads`
/// threads, and the marks on the calling thread. Each group's state merges
/// the ranges in the order of their rows on any number of threads.
fn merged<T: Send + Sync>(
    parts: Vec<(Vec<T>, Marks)>,
    merge: impl Fn(&mut T, &T) + Sync,
    threads: usize,
) -> (Vec<T>, Marks) {
    let mut parts = parts.into_iter();
    let (mut out, mut marks) = parts.next().expect("one part at least");
    let rest: Vec<(Vec<T>, Marks)> = parts.collect();
    if rest.is_empty() {
        return (out, marks);
    }
    let ranges = threads
        .min(out.len() * rest.len() / MERGES_PER_THREAD)
        .max(1);
    let rest = &rest;
    over_parts_on(&mut out, ranges, |lo, states, _| {
        for (p, _) in rest {
            for (a, b) in states.iter_mut().zip(&p[lo..]) {
                merge(a, b);
            }
        }
    });
    for (_, m) in rest {
        marks.merge(m);
    }
    (out, marks)
}

/// Adds the cells `values` of the rows from `at`, in the groups `keys` (one
/// group without them), to the states of `part`, `lanes` for each group, each
/// number by `step`; with `skip`, a missing cell is left out without a mark. `rows`
/// is `(at, lanes, skip)`. Each combination of the type of the cells, the
/// operation, and the keys takes a loop of its own.
#[inline(always)]
fn fold<V: Copy>(
    part: &mut Extremes,
    rows: (usize, usize, bool),
    values: &[V],
    keys: Option<&[u32]>,
    number: impl Fn(V) -> f64,
    step: impl Fn(&mut [i64], usize, f64),
) {
    let (at, lanes, skip) = rows;
    let lane = lanes - 1;
    let states = &mut part.keys[..];
    let marks = &mut part.marks;
    match keys {
        Some(keys) => {
            for (i, (&k, &c)) in keys.iter().zip(values).enumerate() {
                let k = k as usize * lanes + ((at + i) & lane);
                fold_cell(states, marks, k, number(c), skip, &step);
            }
        }
        None => {
            for (i, &c) in values.iter().enumerate() {
                fold_cell(states, marks, (at + i) & lane, number(c), skip, &step);
            }
        }
    }
}

/// One cell of [`fold`], `v` in state `k`: a number to `states` by `step`, a
/// `NaN` to `marks`, and a missing cell too unless `skip`. Inlined into each loop of
/// [`fold`], which holds the address and the length of `states` in registers
/// for its rows; a call for each cell reads them again and saves its frame.
#[inline(always)]
fn fold_cell(
    states: &mut [i64],
    marks: &mut Marks,
    k: usize,
    v: f64,
    skip: bool,
    step: &impl Fn(&mut [i64], usize, f64),
) {
    if v.is_nan() {
        let is_missing = crate::access::is_na_real(v);
        if !(skip && is_missing) {
            marks.marked[0] = true;
            match is_missing {
                true => marks.missing[k] = true,
                false => marks.nan[k] = true,
            }
        }
    } else {
        step(states, k, v);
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

    /// The rows of each of `g` groups of `ids`.
    fn sizes_of(ids: &[u32], g: usize) -> Vec<u32> {
        let mut sizes = vec![0u32; g];
        ids.iter().for_each(|&k| sizes[k as usize] += 1);
        sizes
    }

    /// The sums of `cols` in the `g` groups `keys` (one without them) of
    /// `rows` rows.
    fn summed(
        cols: &[Cells],
        keys: Option<&[u32]>,
        g: usize,
        rows: usize,
        skip: bool,
        threads: usize,
    ) -> Vec<Part> {
        let largest = keys.map_or(rows, |k| *sizes_of(k, g).iter().max().unwrap() as usize);
        sum_states(cols, keys, g, largest, rows, skip, threads).unwrap()
    }

    /// The states of each group as bits: the sum, the cells left out, the
    /// extreme, and the marks of a missing cell and of a `NaN`.
    type States = Vec<(Option<u64>, u64, Option<u64>, bool, bool)>;

    fn states(part: &Part, op: Op, sizes: &[u32]) -> States {
        (0..GROUPS)
            .map(|k| {
                let summed = matches!(op, Op::Sum | Op::Mean);
                let sum = summed.then(|| {
                    let v = part.value(k, Some(sizes), 0);
                    v.map_or(u64::MAX, f64::to_bits)
                });
                let extreme = (!summed).then(|| part.extreme(k).map_or(u64::MAX, f64::to_bits));
                let left_out = if summed {
                    (1_000_000 - part.count(k, 1_000_000)) as u64
                } else {
                    0
                };
                (sum, left_out, extreme, part.missing(k), part.nan(k))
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
        let sizes = sizes_of(&ids, GROUPS);
        for op in [Op::Sum, Op::Mean, Op::Min, Op::Max] {
            for skip in [false, true] {
                let on = |threads| {
                    let cells = Cells::Doubles(&x);
                    let part = match op {
                        Op::Sum | Op::Mean => {
                            let mut parts =
                                summed(&[cells], Some(&ids), GROUPS, rows, skip, threads);
                            parts.remove(0)
                        }
                        _ => column_states(op, cells, Some(&ids), GROUPS, rows, skip, threads)
                            .unwrap(),
                    };
                    states(&part, op, &sizes)
                };
                let one = on(1);
                assert_eq!(one, on(4), "{op:?}, skip {skip}");
                // `skip` leaves out the missing cells without a mark, and keeps the
                // `NaN`.
                assert_eq!(one.iter().any(|s| s.3), !skip);
                assert_eq!(one.iter().filter(|s| s.4).count(), 1);
            }
        }
    }

    #[test]
    fn the_minimum_and_the_maximum_of_one_pass_are_those_of_a_pass_each() {
        let (x, ids) = cells();
        let rows = x.len();
        // The cells as whole numbers, a `NaN` missing.
        let whole: Vec<i32> = x
            .iter()
            .map(|v| {
                if v.is_nan() {
                    i32::MIN
                } else {
                    (v * 1e3) as i32
                }
            })
            .collect();
        // Many groups, few groups in lanes, and no groups.
        let few: Vec<u32> = ids.iter().map(|k| k % 10).collect();
        let shown = |p: &Part, g: usize| {
            (0..g)
                .map(|k| (p.extreme(k).map(f64::to_bits), p.missing(k), p.nan(k)))
                .collect::<Vec<_>>()
        };
        for cells in [Cells::Doubles(&x), Cells::Integers(&whole)] {
            for (keys, g) in [(Some(&ids[..]), GROUPS), (Some(&few[..]), 10), (None, 1)] {
                for (skip, threads) in [(false, 1), (true, 1), (false, 4), (true, 4)] {
                    let [least, greatest] =
                        column_extremes(cells, keys, g, rows, skip, threads).unwrap();
                    let alone =
                        |op| column_states(op, cells, keys, g, rows, skip, threads).unwrap();
                    let case = format!("{g} groups, skip {skip}, {threads} threads");
                    assert_eq!(shown(&least, g), shown(&alone(Op::Min), g), "{case}");
                    assert_eq!(shown(&greatest, g), shown(&alone(Op::Max), g), "{case}");
                }
            }
        }
    }

    /// The sum of each group of `sizes` rows (one of `rows` without them) as
    /// bits, `u64::MAX` where the bound leaves it, and the marks of each
    /// group.
    fn sums(part: &Part, sizes: Option<&[u32]>, rows: usize) -> Vec<(u64, usize, bool, bool)> {
        (0..part.groups())
            .map(|k| {
                let sum = part.value(k, sizes, rows).map_or(u64::MAX, f64::to_bits);
                // The cells left out, as the count of a group of 1,000,000.
                let left_out = 1_000_000 - part.count(k, 1_000_000);
                (sum, left_out, part.missing(k), part.nan(k))
            })
            .collect()
    }

    #[test]
    fn the_columns_of_one_pass_have_the_sums_of_each_column_alone() {
        let (x, ids) = cells();
        let rows = x.len();
        // Five columns of other magnitudes, which take a pass of four and a
        // pass of one.
        let cols: Vec<Vec<f64>> = (0..5)
            .map(|c| {
                x.iter()
                    .enumerate()
                    .map(|(r, v)| match c {
                        0 => *v,
                        _ => v * (c as f64 + 0.5) + (r % 7) as f64 * 1e-3,
                    })
                    .collect()
            })
            .collect();
        let cells: Vec<Cells> = cols.iter().map(|c| Cells::Doubles(c)).collect();
        // Many groups, few groups in lanes, and no groups.
        let few: Vec<u32> = ids.iter().map(|k| k % 40).collect();
        for (keys, g) in [(Some(&ids[..]), GROUPS), (Some(&few[..]), 40), (None, 1)] {
            let sizes = keys.map(|k| sizes_of(k, g));
            let sizes = sizes.as_deref();
            let sums = |part: &Part| sums(part, sizes, rows);
            for skip in [false, true] {
                let together = summed(&cells, keys, g, rows, skip, 1);
                for (c, x) in cells.iter().enumerate() {
                    let alone = summed(&[*x], keys, g, rows, skip, 1);
                    assert_eq!(sums(&together[c]), sums(&alone[0]), "{c}, {g}, {skip}");
                    let threads = summed(&[*x], keys, g, rows, skip, 4);
                    assert_eq!(sums(&threads[0]), sums(&alone[0]), "{c}, {g}, {skip}");
                }
                // Each decided sum is the exact sum of its group's numbers.
                let mut exact = vec![super::super::exact::ExactSum::default(); g];
                for (r, &v) in cols[1].iter().enumerate() {
                    if !v.is_nan() {
                        exact[keys.map_or(0, |k| k[r] as usize)].add(v);
                    }
                }
                for (k, exact) in exact.iter().enumerate() {
                    if let Some(v) = together[1].value(k, sizes, rows) {
                        assert_eq!(v.to_bits(), exact.value().to_bits());
                    }
                }
            }
        }
    }

    #[test]
    fn whole_numbers_sum_exactly_in_an_integer() {
        let (x, ids) = cells();
        let rows = x.len();
        // Whole numbers to 2^31 - 1, one missing in every 101st row.
        let ints: Vec<i32> = x
            .iter()
            .enumerate()
            .map(|(r, v)| match r % 101 {
                5 => i32::MIN,
                _ => ((v * 1e4) as i64 % i64::from(i32::MAX)) as i32,
            })
            .collect();
        let largest = *sizes_of(&ids, GROUPS).iter().max().unwrap() as usize;
        for skip in [false, true] {
            let at = Sums {
                ids: Some(&ids),
                g: GROUPS,
                largest,
                rows,
                skip,
                threads: 1,
            };
            let whole = at.integers(&[&ints]).unwrap();
            let doubles = at.pairs(&[&ints[..]], integer_number).unwrap();
            let sizes = sizes_of(&ids, GROUPS);
            let sums = |part: &Part| sums(part, Some(&sizes), rows);
            assert_eq!(sums(&whole[0]), sums(&doubles[0]), "{skip}");
            let mut want = vec![0i64; GROUPS];
            for (r, &v) in ints.iter().enumerate() {
                if v != i32::MIN {
                    want[ids[r] as usize] += i64::from(v);
                }
            }
            for (k, &want) in want.iter().enumerate() {
                assert_eq!(whole[0].value(k, Some(&sizes), rows), Some(want as f64));
            }
            assert_eq!((0..GROUPS).any(|k| whole[0].missing(k)), !skip);
            let left_out: usize = (0..GROUPS).map(|k| 1000 - whole[0].count(k, 1000)).sum();
            assert_eq!(left_out, if skip { (rows + 95) / 101 } else { 0 });
        }
    }

    /// The exact sum of each of `g` groups `ids` of the numbers `x`, without
    /// the `NaN`s.
    fn exact_of(x: &[f64], ids: &[u32], g: usize) -> Vec<f64> {
        let mut exact = vec![super::super::exact::ExactSum::default(); g];
        for (&v, &k) in x.iter().zip(ids) {
            if !v.is_nan() {
                exact[k as usize].add(v);
            }
        }
        exact.iter().map(|e| e.value()).collect()
    }

    /// The groups whose sum `part` decides, each checked against its exact
    /// sum, and the groups it leaves to the exact pass.
    fn decided(part: &Part, x: &[f64], ids: &[u32], g: usize) -> (usize, Vec<usize>) {
        let sizes = sizes_of(ids, g);
        let exact = exact_of(x, ids, g);
        let mut left = Vec::new();
        let mut n = 0;
        for (k, want) in exact.iter().enumerate() {
            match part.value(k, Some(&sizes), 0) {
                Some(v) => {
                    assert_eq!(v.to_bits(), want.to_bits(), "group {k}");
                    n += 1;
                }
                None => left.push(k),
            }
        }
        (n, left)
    }

    /// A random generator of the tests.
    fn random(seed: u64) -> impl FnMut() -> u64 {
        let mut state = seed;
        move || {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            state
        }
    }

    #[test]
    fn the_biased_sums_of_small_groups_decide_their_ties() {
        // Whole numbers from 2^51 to 2^52, of either sign: the sums of a
        // group of about 30 lie past 2^53, where one in two or more is a
        // tie, which the certificate of the column decides.
        let mut next = random(0x9e37_79b9_7f4a_7c15);
        let (rows, g) = (300_000, 10_000);
        let x: Vec<f64> = (0..rows)
            .map(|_| {
                let v = ((1u64 << 51) + (next() >> 13)) as f64;
                if next() & 1 == 0 { v } else { -v }
            })
            .collect();
        let ids: Vec<u32> = (0..rows).map(|_| (next() % g as u64) as u32).collect();
        for threads in [1, 4] {
            let part = summed(&[Cells::Doubles(&x)], Some(&ids), g, rows, false, threads);
            assert_eq!(decided(&part[0], &x, &ids, g), (g, vec![]), "{threads}");
        }
    }

    #[test]
    fn a_larger_number_grows_the_bias_of_its_column() {
        // Magnitudes that double every 20,000 rows, so that each range of
        // rows, and each stride after the first, holds larger numbers than
        // the first stride: every growth is a rebase of each group.
        let mut next = random(0x2545_f491_4f6c_dd1d);
        let (rows, g) = (300_000, 5_000);
        let x: Vec<f64> = (0..rows)
            .map(|r| {
                let unit = (next() >> 11) as f64 / (1u64 << 53) as f64 - 0.5;
                unit * 2f64.powf(r as f64 / 20_000.0)
            })
            .collect();
        let ids: Vec<u32> = (0..rows).map(|_| (next() % g as u64) as u32).collect();
        let sizes = sizes_of(&ids, g);
        let one = summed(&[Cells::Doubles(&x)], Some(&ids), g, rows, false, 1);
        let four = summed(&[Cells::Doubles(&x)], Some(&ids), g, rows, false, 4);
        let (n, left) = decided(&one[0], &x, &ids, g);
        assert!(n >= g - 2 && left.len() == g - n, "{n}");
        assert_eq!(
            sums(&one[0], Some(&sizes), rows),
            sums(&four[0], Some(&sizes), rows)
        );
        decided(&four[0], &x, &ids, g);
    }

    #[test]
    fn an_infinity_or_a_number_past_any_bias_leaves_sums_to_the_exact_pass() {
        let mut next = random(0x1234_5678_9abc_def1);
        let (rows, g) = (100_000, 1_000);
        let ids: Vec<u32> = (0..rows).map(|_| (next() % g as u64) as u32).collect();
        let base: Vec<f64> = (0..rows).map(|_| (next() >> 11) as f64 / 1e12).collect();
        // An infinity in group 7, two of opposite signs in group 9, a `NaN`
        // in group 11; a number past what any bias holds in another column;
        // and in a third, one number of 10^300, whose bias is far above the
        // sums of the other groups, which the bound leaves.
        let mut inf = base.clone();
        let at = |k: u32, nth: usize| {
            ids.iter()
                .enumerate()
                .filter(|(_, g)| **g == k)
                .nth(nth)
                .unwrap()
                .0
        };
        inf[at(7, 3)] = f64::INFINITY;
        inf[at(9, 0)] = f64::INFINITY;
        inf[at(9, 2)] = f64::NEG_INFINITY;
        inf[at(11, 1)] = f64::NAN;
        let mut huge = base.clone();
        huge[50_000] = 1e306;
        let mut large = base.clone();
        large[50_000] = 1e300;
        let cols = [
            Cells::Doubles(&inf),
            Cells::Doubles(&huge),
            Cells::Doubles(&large),
            Cells::Doubles(&base),
        ];
        for threads in [1, 4] {
            let parts = summed(&cols, Some(&ids), g, rows, false, threads);
            let (_, left) = decided(&parts[0], &inf, &ids, g);
            assert_eq!(left, vec![7, 9], "{threads}");
            assert!(parts[0].nan(11) && !parts[0].nan(7));
            assert_eq!(decided(&parts[1], &huge, &ids, g).0, 0);
            assert!(decided(&parts[2], &large, &ids, g).0 < g / 16);
            assert!(parts[2].biased());
            assert_eq!(decided(&parts[3], &base, &ids, g), (g, vec![]));
        }
    }

    #[test]
    fn a_number_below_the_least_magnitude_is_kept_aside_and_more_end_the_certificate() {
        // The ties of whole numbers past 2^53. One number of 2^-1000 is kept
        // aside in a column, and in another where a larger number later
        // grows the bias: every sum keeps its certificate. A hundred end the
        // certificate of their column alone, whose sums take the bound,
        // which leaves ties to the exact pass.
        let mut next = random(0x0bad_cafe_dead_beef);
        let (rows, g) = (200_000, 10_000);
        let x: Vec<f64> = (0..rows)
            .map(|_| ((1u64 << 51) + (next() >> 13)) as f64)
            .collect();
        let ids: Vec<u32> = (0..rows).map(|_| (next() % g as u64) as u32).collect();
        let mut one = x.clone();
        one[123_456] = 2f64.powi(-1000);
        let mut grown = one.clone();
        grown[150_000] = 2f64.powi(60);
        let mut many = x.clone();
        for r in 0..100 {
            many[400 * r + 7] = 2f64.powi(-1000);
        }
        for threads in [1, 4] {
            let parts = summed(
                &[
                    Cells::Doubles(&x),
                    Cells::Doubles(&one),
                    Cells::Doubles(&grown),
                    Cells::Doubles(&many),
                ],
                Some(&ids),
                g,
                rows,
                false,
                threads,
            );
            assert!(parts.iter().all(Part::biased));
            assert_eq!(decided(&parts[0], &x, &ids, g), (g, vec![]));
            assert_eq!(decided(&parts[1], &one, &ids, g), (g, vec![]));
            assert_eq!(decided(&parts[2], &grown, &ids, g), (g, vec![]));
            let (n, left) = decided(&parts[3], &many, &ids, g);
            assert!(n > 0 && !left.is_empty(), "{n}");
            // The rounding of the whole pass at once agrees.
            let sizes = sizes_of(&ids, g);
            let states = vec![0u8; g];
            for (part, cells) in parts.iter().zip([&x, &one, &grown]) {
                let (values, undecided) = part.values(Some(&sizes), &states).unwrap();
                assert!(undecided.is_empty());
                let exact = exact_of(cells, &ids, g);
                assert!(
                    values
                        .iter()
                        .zip(&exact)
                        .all(|(a, b)| a.to_bits() == b.to_bits())
                );
            }
        }
    }

    #[test]
    fn a_column_whose_first_rows_end_the_certificate_takes_the_pair_of_twosums() {
        // Uniform numbers; the fourth power of uniform numbers, whose first
        // rows hold numbers below the least magnitude of the bias; and a
        // number past any bias in the first rows. Groups of about 400 rows
        // take the pair of TwoSums for the last two, and groups of about 100
        // take the biased sums for the second.
        let mut next = random(0x5eed_f00d_a11c_01d5);
        let rows = 400_000;
        let uniform: Vec<f64> = (0..rows)
            .map(|_| (next() >> 11) as f64 / 2f64.powi(53))
            .collect();
        let small: Vec<f64> = uniform.iter().map(|v| v.powi(4)).collect();
        let mut huge = uniform.clone();
        huge[5] = 1e306;
        let cols = [
            Cells::Doubles(&uniform),
            Cells::Doubles(&small),
            Cells::Doubles(&huge),
        ];
        for (g, biased) in [(1_000, [true, false, false]), (4_000, [true, true, false])] {
            let ids: Vec<u32> = (0..rows).map(|_| (next() % g as u64) as u32).collect();
            let largest = *sizes_of(&ids, g).iter().max().unwrap() as usize;
            assert_eq!(largest > UNCERTIFIED_ROWS, g == 1_000);
            let parts = summed(&cols, Some(&ids), g, rows, false, 2);
            for ((part, x), biased) in parts.iter().zip([&uniform, &small]).zip(biased) {
                assert_eq!(part.biased(), biased, "{g}");
                assert_eq!(decided(part, x, &ids, g), (g, vec![]), "{g}");
            }
            assert!(!parts[2].biased());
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
