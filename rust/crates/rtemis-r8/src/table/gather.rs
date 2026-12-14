//! The gather of rows: new columns of the cells of a host's columns at
//! positions, the rows that a selection, a filter, a sort, a join, or a pivot
//! gives. The host holds the columns and allocates the new ones
//! ([`HostColumns`]); [`gather()`] reads the cells that the host holds as
//! arrays and writes the new columns, the numbers on the call's threads and
//! the texts on the calling thread, through the host. A position [`NONE`]
//! takes the column's fill value ([`FillValue`]).
//!
//! spec: R8/raven#operations, R8/joins#the-result, R8/reshape#the-wide-form

use std::hint::select_unpredictable;
use std::sync::{Mutex, PoisonError};

use crate::progress::tick_block;
use crate::table::NONE;
use crate::table::reshape::pivot::Pivoted;

/// The positions of a column of numbers between two ticks of progress.
const WALK: usize = 1 << 14;

/// The texts that the calling thread gathers into a buffer and the host
/// writes in one call of [`HostColumns::write_texts()`].
const TEXT_BLOCK: usize = 1 << 10;

/// The cells of the numbers of a call at which a second thread takes part.
const CELLS_FOR_THREADS: usize = 1 << 20;

/// The columns of a host, which [`gather()`] reads and whose new columns it
/// writes. A column whose cells the host holds as an array of doubles, of
/// integers, or of texts is read by the core; the host gathers any other
/// column itself ([`HostColumns::gather_unheld()`]). Only the calling thread
/// calls the host, of which [`gather()`] asks no `Sync`: the call's other
/// threads read and write the slices that the host gives.
///
/// A missing cell is written in band: R8's missing double and integer
/// ([`crate::abi::NA_DOUBLE_BITS`], [`crate::abi::NA_INTEGER`]), and the
/// host's missing text ([`HostColumns::missing_text()`]). A host that marks a
/// missing cell in a validity mask, as Arrow's arrays in Python do, writes
/// the mask of each new column in [`HostColumns::finish()`], from the
/// column's positions and fill: a cell is missing where the source's cell is,
/// or where its position is [`NONE`] and the fill is the missing value
/// ([`FillValue::missing()`]). That is one read of a position and of one bit
/// of the source's mask, and one write of one bit, per cell, on the calling
/// thread, beside the read of a position and the copy of 4 or 8 bytes per
/// cell of the core's gather.
pub trait HostColumns {
    /// A column of the host, such as R's vector.
    type Column: Copy;
    /// A new column, which [`HostColumns::allocate()`] gives and [`gather()`]
    /// writes.
    type NewColumn;
    /// A text of a column of texts, a handle that the core copies, such as
    /// R's string.
    type Text: Copy + Send + Sync;

    /// The doubles of `column`, where the host holds them as an array.
    fn f64_slice(&self, column: Self::Column) -> Option<&[f64]>;

    /// The integers of `column`, where the host holds them as an array: R's
    /// integers and logicals.
    fn i32_slice(&self, column: Self::Column) -> Option<&[i32]>;

    /// The texts of `column`, where the host holds them as an array.
    fn text_slice(&self, column: Self::Column) -> Option<&[Self::Text]>;

    /// A new column of the storage of `like`, of `len` cells.
    fn allocate(&mut self, like: Self::Column, len: usize) -> Self::NewColumn;

    /// The doubles of `new`, which a column whose doubles the host gives
    /// ([`HostColumns::f64_slice()`]) allocates.
    fn f64_slice_mut<'n>(&self, new: &'n mut Self::NewColumn) -> Option<&'n mut [f64]>;

    /// The integers of `new`, which a column whose integers the host gives
    /// ([`HostColumns::i32_slice()`]) allocates.
    fn i32_slice_mut<'n>(&self, new: &'n mut Self::NewColumn) -> Option<&'n mut [i32]>;

    /// Writes `texts` into `new`, a column of texts, from its cell `start`.
    /// [`gather()`] writes each new column of texts by blocks, in order, each
    /// cell once.
    fn write_texts(&self, new: &mut Self::NewColumn, start: usize, texts: &[Self::Text]);

    /// Writes into `new` the cells of `from`, a column whose cells the host
    /// holds in no array, such as one of R's ALTREP vectors, at `positions`,
    /// and the cell of `fill` at a position [`NONE`]. The host checks the
    /// positions against `from`, whose cells [`gather()`] does not read.
    /// [`gather()`] calls it before any other thread starts, so that a host
    /// whose read of a column leaves the call by a jump of its own, as an
    /// ALTREP class of R may, leaves no thread running.
    fn gather_unheld(
        &self,
        from: Self::Column,
        new: &mut Self::NewColumn,
        positions: &[u32],
        fill: Option<FillValue<Self::Text>>,
    );

    /// The text of a missing cell, such as R's `NA_character_`.
    fn missing_text(&self) -> Self::Text;

    /// Completes `new`, the cells of `column` at its positions, once every
    /// cell is written: the attributes of the column's source, such as R's
    /// class and levels, or a validity mask.
    fn finish(&mut self, new: &mut Self::NewColumn, column: &GatherColumn<'_, Self>);
}

/// A column to gather: the host's column `from`, the positions of its cells
/// that the new column takes, and the cell that a position [`NONE`] takes,
/// where the positions may hold it.
pub struct GatherColumn<'a, H: HostColumns + ?Sized> {
    /// The column whose cells the new column takes.
    pub from: H::Column,
    /// The positions of the cells, one for each cell of the new column.
    pub positions: GatherPositions<'a>,
    /// The cell at a position [`NONE`]; `None` where no position is `NONE`.
    pub fill: Option<FillValue<H::Text>>,
}

/// The positions of a column to gather.
#[derive(Debug, Clone, Copy)]
pub enum GatherPositions<'a> {
    /// The positions, which the call holds, such as the rows of a filter, a
    /// sort, or a join.
    Rows(&'a [u32]),
    /// The positions of the name `.1` of the pivot `.0`
    /// ([`Pivoted::positions()`]): a slice of the pivot's index of every
    /// cell, or the positions that the core writes into a buffer of the
    /// thread that gathers the column, so that a pivot that places the rows by
    /// name holds the positions of one name on each thread at a time.
    PivotName(&'a Pivoted, usize),
}

impl GatherPositions<'_> {
    /// The number of positions.
    pub fn len(&self) -> usize {
        match self {
            GatherPositions::Rows(at) => at.len(),
            GatherPositions::PivotName(p, _) => p.rows,
        }
    }

    /// Whether there is no position.
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// `f` of the positions: those that the call holds, or the name's, which
    /// the core may write into `buf`.
    fn with<R>(&self, buf: &mut Vec<u32>, f: impl FnOnce(&[u32]) -> R) -> R {
        match *self {
            GatherPositions::Rows(at) => f(at),
            GatherPositions::PivotName(p, j) => f(p.positions(j, buf)),
        }
    }
}

/// The cell that a position [`NONE`] of a gathered column takes, in each
/// storage: a double, an integer (an integer or a logical), and a text.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct FillValue<T> {
    /// The cell of a column of doubles.
    pub double: f64,
    /// The cell of a column of integers or of logicals.
    pub integer: i32,
    /// The cell of a column of texts.
    pub text: T,
}

impl<T: Copy> FillValue<T> {
    /// The missing cell of each storage: R8's missing double and integer, and
    /// the host's missing text.
    pub fn missing<H: HostColumns<Text = T> + ?Sized>(host: &H) -> FillValue<T> {
        FillValue {
            double: f64::from_bits(crate::abi::NA_DOUBLE_BITS),
            integer: crate::abi::NA_INTEGER,
            text: host.missing_text(),
        }
    }
}

/// The new columns of the cells of each of `columns` at its positions, in
/// order. Every new column is allocated first, and the columns that the host
/// holds in no array are gathered by the host; the columns of numbers are
/// then gathered on `threads` threads, where their cells are many, while the
/// calling thread writes the columns of texts through the host. The columns
/// of a join share one set of positions; the new columns of a pivot each take
/// the positions of their name.
///
/// Each position lies within the cells of its column, or is [`NONE`] in a
/// column with a fill value: a call that gives another panics, naming the
/// column and the position. The check reads the largest position: the
/// positions that the call holds once for each run of columns that share
/// them, and those of a pivot's name where they are computed.
pub fn gather<H: HostColumns>(
    columns: &[GatherColumn<'_, H>],
    host: &mut H,
    threads: usize,
) -> Vec<H::NewColumn> {
    gather_with(columns, host, threads, CELLS_FOR_THREADS)
}

/// The cells of a column of numbers to gather on any thread, and the new
/// column's, with its fill.
enum Numbers<'a> {
    Doubles(&'a [f64], &'a mut [f64], Option<f64>),
    Integers(&'a [i32], &'a mut [i32], Option<i32>),
}

impl Numbers<'_> {
    /// The cells of the column, and whether it has a fill.
    fn source(&self) -> (usize, bool) {
        match self {
            Numbers::Doubles(from, _, fill) => (from.len(), fill.is_some()),
            Numbers::Integers(from, _, fill) => (from.len(), fill.is_some()),
        }
    }

    /// Writes the cells at `at` into the new column ([`walk()`]).
    ///
    /// # Safety
    ///
    /// As [`walk()`].
    unsafe fn walk(&mut self, at: &[u32]) {
        // SAFETY: the caller's.
        unsafe {
            match self {
                Numbers::Doubles(from, to, fill) => walk(from, to, at, *fill),
                Numbers::Integers(from, to, fill) => walk(from, to, at, *fill),
            }
        }
    }
}

/// A column of numbers to gather on any thread: its cells, its positions,
/// and its place in the call.
type NumberJob<'a> = (Numbers<'a>, GatherPositions<'a>, usize);

/// A column of texts to gather on the calling thread: its texts, the new
/// column, the column, and its place in the call.
type Texts<'a, 'c, H> = (
    &'a [<H as HostColumns>::Text],
    &'a mut <H as HostColumns>::NewColumn,
    &'a GatherColumn<'c, H>,
    usize,
);

/// [`gather()`], where the call's threads take part from `cells_for_threads`
/// cells of numbers.
pub(crate) fn gather_with<H: HostColumns>(
    columns: &[GatherColumn<'_, H>],
    host: &mut H,
    threads: usize,
    cells_for_threads: usize,
) -> Vec<H::NewColumn> {
    let mut news: Vec<H::NewColumn> = columns
        .iter()
        .map(|c| host.allocate(c.from, c.positions.len()))
        .collect();
    let h: &H = host;
    let mut numbers: Vec<NumberJob<'_>> = Vec::new();
    let mut texts: Vec<Texts<'_, '_, H>> = Vec::new();
    let mut cells = 0usize;
    // The buffers of the positions of a pivot's name and of a block of texts
    // on the calling thread, allocated where a column needs them.
    let mut buf: Vec<u32> = Vec::new();
    let mut block: Vec<H::Text> = Vec::new();
    // The positions that the call holds, checked once for each run of
    // columns that share them: their address, their length, whether `NONE`
    // takes a fill, and the cells they need.
    let mut last: Option<(*const u32, usize, bool, u64)> = None;
    let mut check_rows = |positions: GatherPositions<'_>, filled: bool, len: usize, i: usize| {
        let GatherPositions::Rows(at) = positions else {
            return;
        };
        let need = match last {
            Some((p, n, f, need)) if p == at.as_ptr() && n == at.len() && f == filled => need,
            _ => {
                let need = needed(at, filled);
                last = Some((at.as_ptr(), at.len(), filled, need));
                need
            }
        };
        check(need, len, i);
    };
    for (i, (new, c)) in news.iter_mut().zip(columns).enumerate() {
        let m = c.positions.len();
        if m == 0 {
            continue;
        }
        let fill = c.fill;
        if let Some(from) = h.f64_slice(c.from) {
            check_rows(c.positions, fill.is_some(), from.len(), i);
            let to = h.f64_slice_mut(new).expect("a new column of doubles");
            assert_eq!(to.len(), m, "a new column of one cell for each position");
            // A column of no cells, of a table that a join fills, takes the
            // fill at every position, each of which is `NONE`.
            match fill {
                Some(f) if from.is_empty() => to.fill(f.double),
                _ => {
                    numbers.push((
                        Numbers::Doubles(from, to, fill.map(|f| f.double)),
                        c.positions,
                        i,
                    ));
                    cells += m;
                }
            }
        } else if let Some(from) = h.i32_slice(c.from) {
            check_rows(c.positions, fill.is_some(), from.len(), i);
            let to = h.i32_slice_mut(new).expect("a new column of integers");
            assert_eq!(to.len(), m, "a new column of one cell for each position");
            match fill {
                Some(f) if from.is_empty() => to.fill(f.integer),
                _ => {
                    numbers.push((
                        Numbers::Integers(from, to, fill.map(|f| f.integer)),
                        c.positions,
                        i,
                    ));
                    cells += m;
                }
            }
        } else if let Some(from) = h.text_slice(c.from) {
            check_rows(c.positions, fill.is_some(), from.len(), i);
            match fill {
                Some(f) if from.is_empty() => {
                    block.clear();
                    block.resize(TEXT_BLOCK.min(m), f.text);
                    for start in (0..m).step_by(TEXT_BLOCK) {
                        tick_block();
                        h.write_texts(new, start, &block[..TEXT_BLOCK.min(m - start)]);
                    }
                }
                _ => texts.push((from, new, c, i)),
            }
        } else {
            c.positions
                .with(&mut buf, |at| h.gather_unheld(c.from, new, at, fill));
        }
    }
    beside_host(
        &mut numbers,
        cells,
        !texts.is_empty(),
        threads,
        cells_for_threads,
        gather_numbers,
        || {
            for (from, new, c, i) in &mut texts {
                let fill = c.fill.map(|f| f.text);
                c.positions.with(&mut buf, |at| {
                    if let GatherPositions::PivotName(..) = c.positions {
                        check(needed(at, fill.is_some()), from.len(), *i);
                    }
                    // SAFETY: the positions are checked against `from`, here
                    // or once for the run of columns that share them.
                    unsafe { copy_texts(h, from, new, at, fill, &mut block) }
                });
            }
        },
    );
    drop((numbers, texts));
    for (new, c) in news.iter_mut().zip(columns) {
        host.finish(new, c);
    }
    news
}

/// Gathers the columns of numbers of `jobs`, with a buffer of the positions
/// of a pivot's name on this thread, whose positions it checks.
fn gather_numbers(jobs: &mut [NumberJob<'_>]) {
    let mut buf: Vec<u32> = Vec::new();
    for (n, positions, i) in jobs {
        positions.with(&mut buf, |at| {
            if let GatherPositions::PivotName(..) = positions {
                let (len, filled) = n.source();
                check(needed(at, filled), len, *i);
            }
            // SAFETY: the positions are checked against the column, here or
            // once for the run of columns that share them.
            unsafe { n.walk(at) }
        });
    }
}

/// Writes the cells of `from` at `at` into `to`, and `fill` at a position
/// [`NONE`], by blocks of [`WALK`] positions with a tick of progress before
/// each.
///
/// # Safety
///
/// Every position lies within `from`, other than `NONE` where `fill` is
/// given; `to` holds one cell for each position.
unsafe fn walk<T: Copy>(from: &[T], to: &mut [T], at: &[u32], fill: Option<T>) {
    for (part, out) in at.chunks(WALK).zip(to.chunks_mut(WALK)) {
        tick_block();
        // SAFETY: the caller's.
        unsafe {
            match fill {
                Some(f) => take_filled(from, out, part, f),
                None => take(from, out, part),
            }
        }
    }
}

/// Writes the texts of `from` at `at` into the new column `new` through the
/// host, and `fill` at a position [`NONE`], by blocks of [`TEXT_BLOCK`]
/// texts in `block`, in order.
///
/// # Safety
///
/// As [`walk()`].
unsafe fn copy_texts<H: HostColumns>(
    host: &H,
    from: &[H::Text],
    new: &mut H::NewColumn,
    at: &[u32],
    fill: Option<H::Text>,
    block: &mut Vec<H::Text>,
) {
    let n = TEXT_BLOCK.min(at.len());
    if block.len() < n {
        block.resize(n, host.missing_text());
    }
    for (b, part) in at.chunks(TEXT_BLOCK).enumerate() {
        tick_block();
        let out = &mut block[..part.len()];
        // SAFETY: the caller's.
        unsafe {
            match fill {
                Some(f) => take_filled(from, out, part, f),
                None => take(from, out, part),
            }
        }
        host.write_texts(new, b * TEXT_BLOCK, out);
    }
}

/// The cells that a column needs for its positions `at`: the largest
/// position plus 1, where a position [`NONE`] needs none in a column with a
/// fill (`filled`), by the wrapping of `NONE + 1` to 0, and more than any
/// column of positions of 32 bits holds in a column without one. One pass,
/// which the processor runs on vectors of positions: in a release build on
/// 2026-12-14, the median of 0.025 ms for 5 × 10^5 positions in the cache and
/// of 0.065 ms for 10^6 after a write of 64 MB, at most 1.1% of the calls of
/// 2.9 to 8.1 ms that gather them. A test of each position that stops at the
/// first outside runs on no vectors, 0.19 ms for 5 × 10^5.
/// spec: R8/raven#operations
fn needed(at: &[u32], filled: bool) -> u64 {
    if filled {
        u64::from(at.iter().map(|&k| k.wrapping_add(1)).max().unwrap_or(0))
    } else {
        at.iter().copied().max().map_or(0, |k| u64::from(k) + 1)
    }
}

/// Panics where the column `i` of the call, of `len` cells, holds fewer than
/// `needed` ([`needed()`]).
#[inline]
fn check(needed: u64, len: usize, i: usize) {
    if needed > len as u64 {
        outside(needed, len, i);
    }
}

/// The panic of a position outside the column `i` of `len` cells, or of
/// [`NONE`] in a column without a fill.
#[cold]
#[inline(never)]
fn outside(needed: u64, len: usize, i: usize) -> ! {
    if needed > u64::from(u32::MAX) {
        panic!("the column {i} of a gather takes the position `NONE` without a fill");
    }
    panic!(
        "the column {i} of a gather takes the position {}, outside its {len} cells",
        needed - 1
    );
}

/// Writes the cell of `from` at `at[i]` into `to[i]`, eight cells a step,
/// which LLVM compiles to paired loads of the positions and eight loads and
/// stores without a branch. A loop of one cell a step compiles to a branch
/// for every cell, about a fifth slower on a column that fits in the cache.
///
/// # Safety
///
/// Every position lies within `from`; `to` is as long as `at`.
#[inline(always)]
unsafe fn take<T: Copy>(from: &[T], to: &mut [T], at: &[u32]) {
    debug_assert_eq!(to.len(), at.len());
    let (steps, rest) = at.as_chunks::<8>();
    let (outs, out_rest) = to.as_chunks_mut::<8>();
    for (o, a) in outs.iter_mut().zip(steps) {
        for j in 0..8 {
            // SAFETY: the caller's.
            o[j] = unsafe { *from.get_unchecked(a[j] as usize) };
        }
    }
    for (o, &k) in out_rest.iter_mut().zip(rest) {
        // SAFETY: the caller's.
        *o = unsafe { *from.get_unchecked(k as usize) };
    }
}

/// [`take`], with `fill` at a position [`NONE`]. Each cell is a select of
/// the cell read at the position, or at 0 for `NONE`, and `fill`, through
/// [`select_unpredictable`]: where the rows that match none fall at random,
/// as in a join of which half of the rows match, a branch mispredicts on half
/// of them, and LLVM compiles a plain `if` of this loop to a branch.
///
/// # Safety
///
/// As [`take`], for every position other than `NONE`; `from` holds one cell
/// at least.
#[inline(always)]
unsafe fn take_filled<T: Copy>(from: &[T], to: &mut [T], at: &[u32], fill: T) {
    debug_assert_eq!(to.len(), at.len());
    let one = |k: u32| {
        let none = k == NONE;
        // SAFETY: the caller's.
        let v = unsafe { *from.get_unchecked(select_unpredictable(none, 0, k as usize)) };
        select_unpredictable(none, fill, v)
    };
    let (steps, rest) = at.as_chunks::<8>();
    let (outs, out_rest) = to.as_chunks_mut::<8>();
    for (o, a) in outs.iter_mut().zip(steps) {
        for j in 0..8 {
            o[j] = one(a[j]);
        }
    }
    for (o, &k) in out_rest.iter_mut().zip(rest) {
        *o = one(k);
    }
}

/// Runs `work` over `jobs` on `threads` threads, while the calling thread
/// runs `on_host`, the work that only the host's thread does, such as R's
/// writes of strings through its write barrier; the calling thread takes a
/// share of `jobs` only where `host_busy` is false. One thread does all where
/// `threads` is 1 or `cells` are fewer than `cells_for_threads`. A share whose
/// thread does not start, as on webR, or has not taken it when `on_host`
/// ends, runs on the calling thread. `std::thread::scope` joins every thread
/// before it returns, also where `on_host` unwinds on the user's interrupt;
/// a thread's panic, such as that of a position outside its column, is
/// raised again on the calling thread with its message.
pub(crate) fn beside_host<J: Send>(
    jobs: &mut [J],
    cells: usize,
    host_busy: bool,
    threads: usize,
    cells_for_threads: usize,
    work: impl Fn(&mut [J]) + Sync,
    on_host: impl FnOnce(),
) {
    if threads <= 1 || jobs.is_empty() || cells < cells_for_threads {
        work(jobs);
        on_host();
        return;
    }
    let workers = if host_busy {
        threads.min(jobs.len() + 1) - 1
    } else {
        threads.min(jobs.len()) - 1
    };
    let shares = workers + usize::from(!host_busy);
    let size = jobs.len().div_ceil(shares.max(1));
    // Each share once: the thread that takes it first gathers it.
    let slots: Vec<Mutex<Option<&mut [J]>>> =
        jobs.chunks_mut(size).map(|p| Mutex::new(Some(p))).collect();
    let run = |slot: &Mutex<Option<&mut [J]>>| {
        let part = slot.lock().unwrap_or_else(PoisonError::into_inner).take();
        if let Some(part) = part {
            work(part);
        }
    };
    std::thread::scope(|s| {
        // A thread that does not start leaves its share to the calling
        // thread.
        let started: Vec<_> = slots
            .iter()
            .take(workers)
            .filter_map(|slot| {
                let run = &run;
                std::thread::Builder::new()
                    .spawn_scoped(s, move || run(slot))
                    .ok()
            })
            .collect();
        on_host();
        for slot in &slots {
            run(slot);
        }
        // Joined here, so that the first thread's panic keeps its message,
        // which `std::thread::scope` replaces with its own.
        let mut panic = None;
        for handle in started {
            if let Err(p) = handle.join() {
                panic.get_or_insert(p);
            }
        }
        if let Some(p) = panic {
            std::panic::resume_unwind(p);
        }
    });
}

#[cfg(test)]
pub(crate) mod tests {
    //! [`gather()`] over a host of plain vectors.

    use std::cell::RefCell;
    use std::marker::PhantomData;

    use super::*;

    /// A column of the host of plain vectors: its doubles, integers, or
    /// texts, held as arrays, or integers that the host gathers itself.
    #[derive(Debug, Clone, PartialEq)]
    pub(crate) enum Col {
        Doubles(Vec<f64>),
        Integers(Vec<i32>),
        Texts(Vec<&'static str>),
        Unheld(Vec<i32>),
    }

    /// A host of plain vectors, which records the blocks of texts that it
    /// writes and the columns that it finishes. Its `RefCell` makes it not
    /// `Sync`, so that a call of it from another thread than the calling one
    /// does not compile.
    #[derive(Default)]
    pub(crate) struct Plain<'a> {
        /// The start and the length of each block of texts written.
        pub(crate) blocks: RefCell<Vec<(usize, usize)>>,
        /// The number of columns finished.
        pub(crate) finished: usize,
        cols: PhantomData<&'a Col>,
    }

    impl<'a> HostColumns for Plain<'a> {
        type Column = &'a Col;
        type NewColumn = Col;
        type Text = &'static str;

        fn f64_slice(&self, column: &'a Col) -> Option<&[f64]> {
            match column {
                Col::Doubles(v) => Some(v),
                _ => None,
            }
        }

        fn i32_slice(&self, column: &'a Col) -> Option<&[i32]> {
            match column {
                Col::Integers(v) => Some(v),
                _ => None,
            }
        }

        fn text_slice(&self, column: &'a Col) -> Option<&[&'static str]> {
            match column {
                Col::Texts(v) => Some(v),
                _ => None,
            }
        }

        fn allocate(&mut self, like: &'a Col, len: usize) -> Col {
            match like {
                Col::Doubles(_) => Col::Doubles(vec![0.0; len]),
                Col::Integers(_) => Col::Integers(vec![0; len]),
                Col::Texts(_) => Col::Texts(vec![""; len]),
                Col::Unheld(_) => Col::Unheld(vec![0; len]),
            }
        }

        fn f64_slice_mut<'n>(&self, new: &'n mut Col) -> Option<&'n mut [f64]> {
            match new {
                Col::Doubles(v) => Some(v),
                _ => None,
            }
        }

        fn i32_slice_mut<'n>(&self, new: &'n mut Col) -> Option<&'n mut [i32]> {
            match new {
                Col::Integers(v) => Some(v),
                _ => None,
            }
        }

        fn write_texts(&self, new: &mut Col, start: usize, texts: &[&'static str]) {
            let Col::Texts(v) = new else {
                panic!("{new:?}")
            };
            v[start..start + texts.len()].copy_from_slice(texts);
            self.blocks.borrow_mut().push((start, texts.len()));
        }

        fn gather_unheld(
            &self,
            from: &'a Col,
            new: &mut Col,
            positions: &[u32],
            fill: Option<FillValue<&'static str>>,
        ) {
            let (Col::Unheld(from), Col::Unheld(to)) = (from, new) else {
                panic!("{from:?}")
            };
            for (o, &k) in to.iter_mut().zip(positions) {
                *o = if k == NONE {
                    fill.unwrap().integer
                } else {
                    from[k as usize]
                };
            }
        }

        fn missing_text(&self) -> &'static str {
            "NA"
        }

        fn finish(&mut self, _: &mut Col, _: &GatherColumn<'_, Self>) {
            self.finished += 1;
        }
    }

    /// The cells of `c` at `at`, `fill` at `NONE`, by the definition.
    pub(crate) fn expected(c: &Col, at: &[u32], fill: Option<FillValue<&'static str>>) -> Col {
        fn pick<T: Copy>(v: &[T], at: &[u32], none: Option<T>) -> Vec<T> {
            at.iter()
                .map(|&k| {
                    if k == NONE {
                        none.unwrap()
                    } else {
                        v[k as usize]
                    }
                })
                .collect()
        }
        match c {
            Col::Doubles(v) => Col::Doubles(pick(v, at, fill.map(|f| f.double))),
            Col::Integers(v) => Col::Integers(pick(v, at, fill.map(|f| f.integer))),
            Col::Texts(v) => Col::Texts(pick(v, at, fill.map(|f| f.text))),
            Col::Unheld(v) => Col::Unheld(pick(v, at, fill.map(|f| f.integer))),
        }
    }

    /// One column of each storage, of `n` cells.
    pub(crate) fn columns(n: usize) -> Vec<Col> {
        const WORDS: [&str; 5] = ["a", "b", "c", "d", "e"];
        vec![
            Col::Doubles((0..n).map(|i| i as f64 + 0.5).collect()),
            Col::Integers((0..n).map(|i| i as i32 * 3).collect()),
            Col::Texts((0..n).map(|i| WORDS[i % 5]).collect()),
            Col::Unheld((0..n).map(|i| -(i as i32)).collect()),
        ]
    }

    /// The new columns of `cols` at `at` on `threads` threads, the call's
    /// threads taking part from `least` cells.
    pub(crate) fn run(
        cols: &[Col],
        at: GatherPositions<'_>,
        fill: Option<FillValue<&'static str>>,
        threads: usize,
        least: usize,
    ) -> (Vec<Col>, Vec<(usize, usize)>) {
        let mut host = Plain::default();
        let columns: Vec<GatherColumn<'_, Plain<'_>>> = cols
            .iter()
            .map(|from| GatherColumn {
                from,
                positions: at,
                fill,
            })
            .collect();
        let news = gather_with(&columns, &mut host, threads, least);
        assert_eq!(host.finished, cols.len());
        (news, host.blocks.take())
    }

    /// The fill of the tests: a value of each storage.
    pub(crate) const FILL: FillValue<&'static str> = FillValue {
        double: -1.5,
        integer: -7,
        text: "none",
    };

    #[test]
    fn each_storage_is_gathered_at_its_positions() {
        let cols = columns(40);
        let at: Vec<u32> = (0..40).rev().chain([3, 3, 0, 39]).collect();
        let (news, _) = run(
            &cols,
            GatherPositions::Rows(&at),
            None,
            1,
            CELLS_FOR_THREADS,
        );
        for (new, c) in news.iter().zip(&cols) {
            assert_eq!(*new, expected(c, &at, None));
        }
    }

    #[test]
    fn none_takes_the_fill_and_a_column_of_no_cells_is_filled() {
        let cols = columns(20);
        let at: Vec<u32> = (0..20).flat_map(|k| [k, NONE]).collect();
        let (news, _) = run(&cols, GatherPositions::Rows(&at), Some(FILL), 1, 0);
        for (new, c) in news.iter().zip(&cols) {
            assert_eq!(*new, expected(c, &at, Some(FILL)));
        }
        // A table of no rows that a join fills: every position is `NONE`.
        let empty = columns(0);
        let at = vec![NONE; TEXT_BLOCK + 3];
        let (news, blocks) = run(&empty, GatherPositions::Rows(&at), Some(FILL), 4, 0);
        for (new, c) in news.iter().zip(&empty) {
            assert_eq!(*new, expected(c, &at, Some(FILL)));
        }
        assert_eq!(blocks, [(0, TEXT_BLOCK), (TEXT_BLOCK, 3)]);
        // The missing fill: R8's missing double and integer, and the host's
        // text.
        let m = FillValue::missing(&Plain::default());
        assert_eq!(m.double.to_bits(), crate::abi::NA_DOUBLE_BITS);
        assert_eq!((m.integer, m.text), (i32::MIN, "NA"));
    }

    #[test]
    fn one_and_four_threads_give_the_same_columns() {
        // Three times as many positions as cells, with `NONE` among them, so
        // that each block of texts and each share of the numbers is full.
        let n = 3 * TEXT_BLOCK + 5;
        let cols: Vec<Col> = (0..3).flat_map(|_| columns(n)).collect();
        let at: Vec<u32> = (0..3 * n as u32)
            .map(|i| {
                if i % 7 == 0 {
                    NONE
                } else {
                    (i * 31) % n as u32
                }
            })
            .collect();
        let one = run(&cols, GatherPositions::Rows(&at), Some(FILL), 1, 0);
        for threads in [2, 4, 16] {
            assert_eq!(
                run(&cols, GatherPositions::Rows(&at), Some(FILL), threads, 0),
                one
            );
        }
        // Without texts, the calling thread takes a share of the numbers.
        let numbers: Vec<Col> = cols
            .iter()
            .filter(|c| !matches!(c, Col::Texts(_)))
            .cloned()
            .collect();
        let one = run(&numbers, GatherPositions::Rows(&at), Some(FILL), 1, 0);
        assert_eq!(
            run(&numbers, GatherPositions::Rows(&at), Some(FILL), 4, 0),
            one
        );
        assert!(one.1.is_empty());
    }

    /// The message of the panic of `f`.
    pub(crate) fn panic_of(f: impl FnOnce()) -> String {
        let p = std::panic::catch_unwind(std::panic::AssertUnwindSafe(f)).unwrap_err();
        p.downcast_ref::<String>()
            .cloned()
            .or_else(|| p.downcast_ref::<&str>().map(|s| s.to_string()))
            .unwrap()
    }

    #[test]
    fn a_position_outside_its_column_panics_with_the_column_and_the_position() {
        let cols = columns(10);
        // Each storage that the core reads, on one thread and on four: a
        // position past the column, and `NONE` without a fill.
        for c in 0..3 {
            for threads in [1, 4] {
                let one = &cols[c..c + 1];
                let said = panic_of(|| {
                    run(one, GatherPositions::Rows(&[2, 10, 3]), None, threads, 0);
                });
                assert_eq!(
                    said,
                    "the column 0 of a gather takes the position 10, outside its 10 cells"
                );
                let said = panic_of(|| {
                    run(one, GatherPositions::Rows(&[2, NONE]), None, threads, 0);
                });
                assert_eq!(
                    said,
                    "the column 0 of a gather takes the position `NONE` without a fill"
                );
                let said = panic_of(|| {
                    run(
                        one,
                        GatherPositions::Rows(&[NONE, 12]),
                        Some(FILL),
                        threads,
                        0,
                    );
                });
                assert_eq!(
                    said,
                    "the column 0 of a gather takes the position 12, outside its 10 cells"
                );
            }
        }
        // Columns that share their positions are each checked against their
        // own cells, and a column of no cells takes `NONE` alone.
        let two = [Col::Doubles(vec![0.0; 5]), Col::Integers(vec![0; 3])];
        let said = panic_of(|| {
            run(&two, GatherPositions::Rows(&[4, 0]), None, 1, 0);
        });
        assert_eq!(
            said,
            "the column 1 of a gather takes the position 4, outside its 3 cells"
        );
        let said = panic_of(|| {
            run(
                &columns(0),
                GatherPositions::Rows(&[NONE, 0]),
                Some(FILL),
                1,
                0,
            );
        });
        assert_eq!(
            said,
            "the column 0 of a gather takes the position 0, outside its 0 cells"
        );
    }

    #[test]
    fn the_host_writes_each_text_once_in_order() {
        let cols = [Col::Texts(vec!["x", "y"]), Col::Texts(vec!["z"])];
        let at = vec![1u32; 2 * TEXT_BLOCK + 1];
        let at0 = vec![0u32; 2 * TEXT_BLOCK + 1];
        let (news, blocks) = run(&cols[..1], GatherPositions::Rows(&at), None, 4, 0);
        assert_eq!(news, [Col::Texts(vec!["y"; 2 * TEXT_BLOCK + 1])]);
        assert_eq!(
            blocks,
            [
                (0, TEXT_BLOCK),
                (TEXT_BLOCK, TEXT_BLOCK),
                (2 * TEXT_BLOCK, 1)
            ]
        );
        let (news, _) = run(&cols[1..], GatherPositions::Rows(&at0), None, 1, 0);
        assert_eq!(news, [Col::Texts(vec!["z"; 2 * TEXT_BLOCK + 1])]);
        // No position gives a column of no cells, which the host does not
        // write.
        let (news, blocks) = run(&cols, GatherPositions::Rows(&[]), None, 4, 0);
        assert_eq!(news, [Col::Texts(vec![]), Col::Texts(vec![])]);
        assert!(blocks.is_empty());
    }
}
