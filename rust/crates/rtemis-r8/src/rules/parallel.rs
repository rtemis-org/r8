//! Work over ranges of rows on several threads, and the kernels of
//! aggregates over a column that the host holds as one array.
//!
//! The calling thread takes the first range and the host's hook
//! (`crate::progress`), which may end the work by unwinding; the others take
//! the rest and stop at the next block when it does. Each kernel keeps states
//! for each group that merge exactly, so that a result is the same for any
//! number of threads.

use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

use super::compile::Op;
use super::exact::{PairSum, PairSums};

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

/// The states of an aggregate of a column over all rows, for each group: the
/// sums of a column of a pass of [`sum_states`], or the least or the
/// greatest numbers of [`column_states`], with the marks of the groups. The
/// columns of a pass share its states, which no part copies.
#[derive(Clone)]
pub(super) struct Part {
    /// The sums of the groups of the columns of a pass, of a sum or a mean.
    sums: Option<Arc<dyn PairColumns>>,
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

    /// The sum of group `k`, of a sum or a mean.
    #[cfg(test)]
    pub(super) fn sum(&self, k: usize) -> PairSum {
        self.sums
            .as_ref()
            .expect("the sums of a sum or a mean")
            .sum(k, self.column)
    }

    /// The rounded sum of each group whose `states` is 0, into `values`; the
    /// groups whose [`PairSum::value`] is `None` go to `undecided`, in order.
    /// One call for the column, whose loop is compiled for the width of its
    /// pass.
    pub(super) fn values(&self, states: &[u8], values: &mut [f64], undecided: &mut Vec<usize>) {
        self.sums
            .as_ref()
            .expect("the sums of a sum or a mean")
            .values(self.column, states, values, undecided);
    }

    /// Whether group `k` has a missing cell, which `skip` leaves out.
    pub(super) fn missing(&self, k: usize) -> bool {
        self.marks.missing[self.marks.at(k, self.column)]
    }

    /// Whether group `k` has a `NaN` other than R's missing double, which
    /// `skip` leaves out.
    pub(super) fn nan(&self, k: usize) -> bool {
        self.marks.nan[self.marks.at(k, self.column)]
    }

    /// The cells with a value of group `k` of `size` cells, of a sum or a
    /// mean whose group has neither a missing cell nor a `NaN` or leaves
    /// them out.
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
    fn of_pass(sums: Arc<dyn PairColumns>, marks: Marks, width: usize) -> Vec<Part> {
        let marks = Arc::new(marks);
        (0..width)
            .map(|column| Part {
                sums: Some(Arc::clone(&sums)),
                extremes: Vec::new(),
                marks: Arc::clone(&marks),
                column,
            })
            .collect()
    }
}

/// The sums of the groups of the columns of a pass.
trait PairColumns: Send + Sync {
    /// The sum of group `k` in column `c`.
    #[cfg(test)]
    fn sum(&self, k: usize, c: usize) -> PairSum;

    /// [`Part::values`] of column `c`.
    fn values(&self, c: usize, states: &[u8], values: &mut [f64], undecided: &mut Vec<usize>);
}

impl<const W: usize> PairColumns for Vec<PairSums<W>> {
    #[cfg(test)]
    fn sum(&self, k: usize, c: usize) -> PairSum {
        self[k].column(c)
    }

    fn values(&self, c: usize, states: &[u8], values: &mut [f64], undecided: &mut Vec<usize>) {
        rounded(self.iter().map(|s| s.column(c)), states, values, undecided);
    }
}

impl<const W: usize> PairColumns for Vec<[i64; W]> {
    #[cfg(test)]
    fn sum(&self, k: usize, c: usize) -> PairSum {
        PairSum::of_integer(self[k][c])
    }

    fn values(&self, c: usize, states: &[u8], values: &mut [f64], undecided: &mut Vec<usize>) {
        rounded(
            self.iter().map(|s| PairSum::of_integer(s[c])),
            states,
            values,
            undecided,
        );
    }
}

/// [`Part::values`] of the sums `sums`, one for each group.
#[inline(always)]
fn rounded(
    sums: impl Iterator<Item = PairSum>,
    states: &[u8],
    values: &mut [f64],
    undecided: &mut Vec<usize>,
) {
    for (k, ((sum, &state), value)) in sums.zip(states).zip(values.iter_mut()).enumerate() {
        if state == 0 {
            match sum.value() {
                Some(v) => *value = v,
                None => undecided.push(k),
            }
        }
    }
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
}

impl Marks {
    fn new(groups: usize, width: usize, skip: bool) -> Marks {
        let n = groups * width;
        Marks {
            groups,
            width,
            missing: vec![false; n],
            nan: vec![false; n],
            skipped: if skip { vec![0; n] } else { Vec::new() },
        }
    }

    /// The place of group `k` in column `c`.
    #[inline(always)]
    fn at(&self, k: usize, c: usize) -> usize {
        k * self.width + c
    }

    /// Marks the cell `v` of group `k` in column `c`, missing or a `NaN`, or
    /// counts it with `skip`.
    fn note(&mut self, k: usize, c: usize, v: f64, skip: bool) {
        let i = self.at(k, c);
        if skip {
            self.skipped[i] += 1;
        } else if crate::access::is_na_real(v) {
            self.missing[i] = true;
        } else {
            self.nan[i] = true;
        }
    }

    /// Adds the marks of `other`, of other rows.
    fn merge(&mut self, other: &Marks) {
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

/// The least or the greatest numbers of the groups of one range of rows, as
/// keys, in lanes, with their marks.
struct Extremes {
    keys: Vec<i64>,
    marks: Marks,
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
) -> Part {
    let least = op == Op::Min;
    let none = if least { NONE_LEAST } else { NONE_GREATEST };
    let lanes = if g <= LANED_GROUPS { LANES } else { 1 };
    let threads = kernel_threads(rows, g, threads);
    let parts = over_ranges(rows, threads, |lo, hi, cancel| {
        let mut part = Extremes {
            keys: vec![none; g * lanes],
            marks: Marks::new(g * lanes, 1, false),
        };
        let mut at = lo;
        while at < hi {
            if cancel.load(Ordering::Relaxed) {
                break;
            }
            crate::progress::tick_block();
            let end = (at + STRIDE).min(hi);
            let keys = ids.map(|ids| &ids[at..end]);
            let least_of = |p: &mut Extremes, k: usize, v: f64| {
                p.keys[k] = p.keys[k].min(order_key(v.to_bits() as i64));
            };
            let greatest_of = |p: &mut Extremes, k: usize, v: f64| {
                p.keys[k] = p.keys[k].max(order_key(v.to_bits() as i64));
            };
            let rows = (at, lanes, skip);
            match (x, op) {
                (Cells::Doubles(v), Op::Min) => {
                    fold(&mut part, rows, &v[at..end], keys, |v| v, least_of)
                }
                (Cells::Doubles(v), _) => {
                    fold(&mut part, rows, &v[at..end], keys, |v| v, greatest_of)
                }
                (Cells::Integers(v), Op::Min) => {
                    fold(&mut part, rows, &v[at..end], keys, integer_number, least_of)
                }
                (Cells::Integers(v), _) => fold(
                    &mut part,
                    rows,
                    &v[at..end],
                    keys,
                    integer_number,
                    greatest_of,
                ),
            }
            at = end;
        }
        // The lanes of each group, merged.
        if lanes == 1 {
            return part;
        }
        let mut out = Extremes {
            keys: vec![none; g],
            marks: Marks::new(g, 1, false),
        };
        for k in 0..g {
            for l in k * lanes..(k + 1) * lanes {
                let (a, b) = (&mut out.keys[k], part.keys[l]);
                *a = if least { (*a).min(b) } else { (*a).max(b) };
                out.marks.missing[k] |= part.marks.missing[l];
                out.marks.nan[k] |= part.marks.nan[l];
            }
        }
        out
    });
    let mut parts = parts.into_iter();
    let mut out = parts.next().expect("one part at least");
    for p in parts {
        for (a, &b) in out.keys.iter_mut().zip(&p.keys) {
            *a = if least { (*a).min(b) } else { (*a).max(b) };
        }
        out.marks.merge(&p.marks);
    }
    Part {
        sums: None,
        extremes: out.keys,
        marks: Arc::new(out.marks),
        column: 0,
    }
}

/// The columns of a sum or a mean that one pass over the rows adds: the
/// additions of a row to them run side by side, and the pass reads the
/// group of each row once for all of them.
pub(super) const SUM_COLUMNS: usize = 4;

/// The states of `sum` and `mean` of each of the columns `cols` in the groups
/// `ids` (one group without them), over `threads` threads, a part for each
/// column in order. The columns of one kind go [`SUM_COLUMNS`] at a time in
/// one pass over the rows: doubles in a [`PairSum`] for each, and whole
/// numbers in an `i64`, exact, where the rows are fewer than 2^32, so that
/// the sum of the rows holds. spec: R8/raven#summaries
pub(super) fn sum_states(
    cols: &[Cells<'_>],
    ids: Option<&[u32]>,
    g: usize,
    rows: usize,
    skip: bool,
    threads: usize,
) -> Vec<Part> {
    let threads = kernel_threads(rows, g, threads);
    let wide = rows < 1 << 32;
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
        rows,
        skip,
        threads,
    };
    let mut put = |chunk: &[usize], parts: Vec<Part>| {
        for (&c, p) in chunk.iter().zip(parts) {
            out[c] = Some(p);
        }
    };
    for chunk in doubles.chunks(SUM_COLUMNS) {
        let (at_c, xs): (Vec<usize>, Vec<&[f64]>) = chunk.iter().copied().unzip();
        put(&at_c, at.pairs(&xs, |v| v));
    }
    for chunk in integers.chunks(SUM_COLUMNS) {
        let (at_c, xs): (Vec<usize>, Vec<&[i32]>) = chunk.iter().copied().unzip();
        put(&at_c, at.pairs(&xs, integer_number));
    }
    for chunk in whole.chunks(SUM_COLUMNS) {
        let (at_c, xs): (Vec<usize>, Vec<&[i32]>) = chunk.iter().copied().unzip();
        put(&at_c, at.integers(&xs));
    }
    out.into_iter()
        .map(|p| p.expect("a part for each column"))
        .collect()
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

/// The rows and groups of [`sum_states`].
struct Sums<'i> {
    ids: Option<&'i [u32]>,
    g: usize,
    rows: usize,
    skip: bool,
    threads: usize,
}

impl Sums<'_> {
    /// The parts of the columns `xs`, at most [`SUM_COLUMNS`], whose cells
    /// `number` gives as doubles, in a [`PairSum`] for each group; in
    /// [`LANES`] lanes for each group where the groups are at most
    /// [`LANED_GROUPS`].
    fn pairs<V: Copy + Sync>(&self, xs: &[&[V]], number: impl Fn(V) -> f64 + Sync) -> Vec<Part> {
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
    ) -> Vec<Part> {
        let g = self.g;
        let skip = self.skip;
        let xs: [&[V]; W] = std::array::from_fn(|c| xs[c]);
        let parts = over_ranges(self.rows, self.threads, |lo, hi, cancel| {
            let mut states = vec![PairSums::<W>::default(); g * L];
            let mut marks = Marks::new(g, W, skip);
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
                states
                    .as_chunks::<L>()
                    .0
                    .iter()
                    .map(|lanes| {
                        let mut s = lanes[0];
                        lanes[1..].iter().for_each(|l| s.merge(l));
                        s
                    })
                    .collect()
            };
            (states, marks)
        });
        let (sums, marks) = merged(parts, |a, b| a.merge(b), self.threads);
        Part::of_pass(Arc::new(sums), marks, W)
    }

    /// The parts of the whole-number columns `xs`, at most [`SUM_COLUMNS`],
    /// in an `i64` for each group, which holds the sum of fewer than 2^32
    /// cells.
    fn integers(&self, xs: &[&[i32]]) -> Vec<Part> {
        match xs.len() {
            1 => self.integers_of::<1>(xs),
            2 => self.integers_of::<2>(xs),
            3 => self.integers_of::<3>(xs),
            _ => self.integers_of::<4>(xs),
        }
    }

    /// [`Sums::integers`] of `W` columns.
    fn integers_of<const W: usize>(&self, xs: &[&[i32]]) -> Vec<Part> {
        let g = self.g;
        let skip = self.skip;
        let xs: [&[i32]; W] = std::array::from_fn(|c| xs[c]);
        let parts = over_ranges(self.rows, self.threads, |lo, hi, cancel| {
            let mut sums = vec![[0i64; W]; g];
            let mut marks = Marks::new(g, W, skip);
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
            (sums, marks)
        });
        // The rows are fewer than 2^32, so that each sum holds in an `i64`.
        let (sums, marks) = merged(
            parts,
            |a: &mut [i64; W], b| {
                for c in 0..W {
                    a[c] += b[c];
                }
            },
            self.threads,
        );
        Part::of_pass(Arc::new(sums), marks, W)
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
/// number by `step`; with `skip`, a missing cell or a `NaN` is left out without
/// a mark. `rows` is `(at, lanes, skip)`. Each combination of the type of the
/// cells, the operation, and the keys takes a loop of its own.
#[inline(always)]
fn fold<V: Copy>(
    part: &mut Extremes,
    rows: (usize, usize, bool),
    values: &[V],
    keys: Option<&[u32]>,
    number: impl Fn(V) -> f64,
    step: impl Fn(&mut Extremes, usize, f64),
) {
    let (at, lanes, skip) = rows;
    let lane = lanes - 1;
    let mut one = |k: usize, v: f64| {
        if v.is_nan() {
            if !skip {
                if crate::access::is_na_real(v) {
                    part.marks.missing[k] = true;
                } else {
                    part.marks.nan[k] = true;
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

    /// The states of each group as bits: the sum, the cells left out, the
    /// extreme, and the marks of a missing cell and of a `NaN`.
    type States = Vec<(Option<u64>, u64, Option<u64>, bool, bool)>;

    fn states(part: &Part, op: Op) -> States {
        (0..GROUPS)
            .map(|k| {
                let summed = matches!(op, Op::Sum | Op::Mean);
                let sum = summed.then(|| part.sum(k).value().map_or(u64::MAX, f64::to_bits));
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
        for op in [Op::Sum, Op::Mean, Op::Min, Op::Max] {
            for skip in [false, true] {
                let on = |threads| {
                    let cells = Cells::Doubles(&x);
                    let part = match op {
                        Op::Sum | Op::Mean => {
                            let mut parts =
                                sum_states(&[cells], Some(&ids), GROUPS, rows, skip, threads);
                            parts.remove(0)
                        }
                        _ => column_states(op, cells, Some(&ids), GROUPS, rows, skip, threads),
                    };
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

    /// The sum of each group as bits, `u64::MAX` where the bound leaves it,
    /// and the marks of each group.
    fn sums(part: &Part) -> Vec<(u64, usize, bool, bool)> {
        (0..part.groups())
            .map(|k| {
                let sum = part.sum(k).value().map_or(u64::MAX, f64::to_bits);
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
            for skip in [false, true] {
                let together = sum_states(&cells, keys, g, rows, skip, 1);
                for (c, x) in cells.iter().enumerate() {
                    let alone = sum_states(&[*x], keys, g, rows, skip, 1);
                    assert_eq!(sums(&together[c]), sums(&alone[0]), "{c}, {g}, {skip}");
                    let threads = sum_states(&[*x], keys, g, rows, skip, 4);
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
                    if let Some(v) = together[1].sum(k).value() {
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
        for skip in [false, true] {
            let at = Sums {
                ids: Some(&ids),
                g: GROUPS,
                rows,
                skip,
                threads: 1,
            };
            let whole = at.integers(&[&ints]);
            let doubles = at.pairs(&[&ints[..]], integer_number);
            assert_eq!(sums(&whole[0]), sums(&doubles[0]), "{skip}");
            let mut want = vec![0i64; GROUPS];
            for (r, &v) in ints.iter().enumerate() {
                if v != i32::MIN {
                    want[ids[r] as usize] += i64::from(v);
                }
            }
            for (k, &want) in want.iter().enumerate() {
                assert_eq!(whole[0].sum(k).value(), Some(want as f64));
            }
            assert_eq!((0..GROUPS).any(|k| whole[0].missing(k)), !skip);
            let left_out: usize = (0..GROUPS).map(|k| 1000 - whole[0].count(k, 1000)).sum();
            assert_eq!(left_out, if skip { (rows + 95) / 101 } else { 0 });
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
