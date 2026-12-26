//! The gather of rows: new columns of the cells of a host's columns at
//! positions, the rows that a selection, a filter, a sort, a join, or a pivot
//! gives. The host holds the columns and allocates the new ones
//! ([`HostColumns`]); [`gather()`] reads the cells that the host holds as
//! arrays and writes the new columns: the numbers on the call's threads, and
//! the texts through the host on the calling thread, which the call's other
//! threads gather ahead of it. A position [`NONE`] takes the column's fill
//! ([`Fill`]): a value of each storage, or the cell of another column.

use std::hint::select_unpredictable;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Mutex, PoisonError};

use crate::memory::MemoryRefusal;
use crate::progress::tick_block;
use crate::table::NONE;
use crate::table::reshape::kernel::Layout;
use crate::table::reshape::pivot::Pivoted;
use crate::table::reshape::unpivot::Unpivoted;

/// The positions of a column of numbers between two ticks of progress.
const WALK: usize = 1 << 14;

/// The texts of a block: a slot of the ring of texts gathered ahead
/// ([`Ahead`]), which the host writes in one call of
/// [`HostColumns::write_texts()`], and the texts that the calling thread
/// writes itself between two ticks of progress ([`write_at()`]).
const TEXT_BLOCK: usize = 1 << 10;

/// The blocks of texts that the call's other threads gather ahead of the
/// calling thread at most ([`Ahead`]): 32,768 texts, 256 KB of texts of 8
/// bytes. R writes a text through `SET_STRING_ELT()` in 1.3 to 4 ns, so that
/// the ring holds 40 to 130 microseconds of its writes; a thread fills the
/// ring again after each step of [`WALK`] numbers.
const AHEAD: usize = 32;

/// The cells of a call, its numbers and the texts whose positions it holds,
/// at which a second thread takes part.
pub(crate) const CELLS_FOR_THREADS: usize = 1 << 20;

/// The time for which a thread that gathers ahead sleeps while the ring is
/// full ([`Ahead::help()`]): about the time in which R's thread writes half
/// the ring at 1.3 ns a text. A block that no thread has taken when R's
/// thread reaches it is gathered by R's thread.
const NAP: std::time::Duration = std::time::Duration::from_micros(20);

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
/// where its position is [`NONE`] and the fill is the missing value
/// ([`FillValue::missing()`]), or where its position is [`NONE`] and the
/// fill column's cell at the cell's position of the fill is missing
/// ([`Fill::Column`]). That is one read of a position and of one bit
/// of the source's mask, and one write of one bit, per cell, on the calling
/// thread, beside the read of a position and the copy of 4 or 8 bytes per
/// cell of the core's gather.
pub trait HostColumns: Sized {
    /// A column of the host, such as R's vector.
    type Column: Copy;
    /// A new column, which [`HostColumns::allocate()`] gives and [`gather()`]
    /// writes.
    type NewColumn;
    /// A text of a column of texts, a handle that the core copies, such as
    /// R's string.
    type Text: Copy + Send + Sync;

    /// The storage of `column`, whether the host holds its cells as an array
    /// or not.
    fn storage(&self, column: Self::Column) -> CellStorage;

    /// The doubles of `column`, where the host holds them as an array.
    fn f64_slice(&self, column: Self::Column) -> Option<&[f64]>;

    /// The integers of `column`, where the host holds them as an array: R's
    /// integers and logicals.
    fn i32_slice(&self, column: Self::Column) -> Option<&[i32]>;

    /// The 64-bit integers of `column`, where the host holds them as an array:
    /// the microseconds of date-times and of civil date-times. A host without
    /// this storage, such as R, answers `None`.
    fn i64_slice(&self, column: Self::Column) -> Option<&[i64]>;

    /// The texts of `column`, where the host holds them as an array.
    fn text_slice(&self, column: Self::Column) -> Option<&[Self::Text]>;

    /// The text at `row` of `column`, a column of texts that the host may hold
    /// in no array; `None` where `row` lies outside its cells.
    fn text_cell(&self, column: Self::Column, row: usize) -> Option<Self::Text>;

    /// A new column of the storage of `like`, of `len` cells, or the refusal of
    /// its memory. A host whose allocation leaves the call by a jump of its
    /// own, such as R's, gives no refusal.
    fn allocate(
        &mut self,
        like: Self::Column,
        len: usize,
    ) -> Result<Self::NewColumn, MemoryRefusal>;

    /// The doubles of `new`, which a column whose doubles the host gives
    /// ([`HostColumns::f64_slice()`]) allocates.
    fn f64_slice_mut<'n>(&self, new: &'n mut Self::NewColumn) -> Option<&'n mut [f64]>;

    /// The integers of `new`, which a column whose integers the host gives
    /// ([`HostColumns::i32_slice()`]) allocates.
    fn i32_slice_mut<'n>(&self, new: &'n mut Self::NewColumn) -> Option<&'n mut [i32]>;

    /// The 64-bit integers of `new`, which a column whose 64-bit integers the
    /// host gives ([`HostColumns::i64_slice()`]) allocates.
    fn i64_slice_mut<'n>(&self, new: &'n mut Self::NewColumn) -> Option<&'n mut [i64]>;

    /// The texts of `new`, a new column of texts, where the host lets the
    /// core write them as an array, such as R's strings under
    /// `string_writes = "direct"`; `None` where the host writes each text
    /// ([`HostColumns::write_texts()`], [`HostColumns::scatter_texts()`]).
    /// [`Unpivoted::materialize()`] writes a column of texts through its
    /// array, on the call's threads, where the host gives one. Each call on
    /// one column gives the same answer.
    fn text_slice_mut<'n>(&self, new: &'n mut Self::NewColumn) -> Option<&'n mut [Self::Text]>;

    /// A new column of the codes of a factor, of `len` cells, which
    /// [`HostColumns::i32_slice_mut()`] gives as integers: the names column of
    /// an unpivot ([`Unpivoted::materialize()`]), whose levels
    /// [`HostColumns::finish_unpivoted()`] sets.
    fn allocate_codes(&mut self, len: usize) -> Result<Self::NewColumn, MemoryRefusal>;

    /// Writes `texts` into `new`, a column of texts, from its cell `start`.
    /// [`gather()`] writes each new column of texts in order, each cell once,
    /// in runs of at most 1,024 texts: a block that another thread gathered,
    /// or eight texts that the calling thread read itself.
    /// [`Unpivoted::materialize()`] writes each cell once, the cell 0 in its
    /// first call, in runs of at most 16,384 texts, or of the stacked columns
    /// of one row of `x` where they are more.
    fn write_texts(&self, new: &mut Self::NewColumn, start: usize, texts: &[Self::Text]);

    /// Writes `texts[i]` into the cell `positions[i]` of `new`, a column of
    /// texts; each position lies within `new`. [`Unpivoted::materialize()`]
    /// writes a repeated column of texts in row-major order by it, so that
    /// consecutive positions take different texts: a block of at most 1,024
    /// rows of `x`, one stacked position at a time. Each cell is written
    /// once, the cell 0 in the first call.
    fn scatter_texts(&self, new: &mut Self::NewColumn, positions: &[u32], texts: &[Self::Text]);

    /// Writes each new column of `columns`, the cells of its column at its
    /// positions, and the cell of its fill at a position [`NONE`]: the columns
    /// of the call whose cells, or whose fill's column's cells
    /// ([`Fill::Column`]), the host holds in no array, such as R's ALTREP
    /// vectors. The host checks the positions against the columns, whose
    /// cells [`gather()`] does not read. [`gather()`] calls it once, before
    /// any other thread starts, so that a host whose read of a column leaves
    /// the call by a jump of its own, as an ALTREP class of R may, leaves no
    /// thread running; a host whose columns any thread reads shares them
    /// among `threads` threads. The refusal is that of the memory of a new
    /// column.
    fn gather_unheld(
        &self,
        columns: &mut [Unheld<'_, '_, Self>],
        threads: usize,
    ) -> Result<(), MemoryRefusal>;

    /// Writes each new column of `columns`, the columns of texts of an unpivot
    /// of which the host holds a source in no array, the rows of `layout`, on
    /// `threads` threads: the row `r` takes the row `i` of the source `j`,
    /// `(i, j)` the place of `r` ([`Layout::place()`]), or the row `i` of the
    /// one source of a repeated column. The host checks the sources' cells
    /// against the rows of `layout`. [`Unpivoted::materialize()`] calls it
    /// once, before any other thread starts.
    fn unpivot_unheld(
        &self,
        columns: &mut [UnheldTexts<'_, Self>],
        layout: Layout<'_>,
        threads: usize,
    ) -> Result<(), MemoryRefusal>;

    /// The text of a missing cell, such as R's `NA_character_`.
    fn missing_text(&self) -> Self::Text;

    /// Completes `new`, the cells of `column` at its positions, once every
    /// cell is written: the attributes of the column's source, such as R's
    /// class and levels, or a validity mask.
    fn finish(&mut self, new: &mut Self::NewColumn, column: &GatherColumn<'_, Self>);

    /// Completes `new`, the column `column` of the unpivot `u`, once every
    /// cell is written: the attributes of `from`, its first source, such as
    /// R's class; for the names column, whose `from` is `None`, a factor of
    /// the levels `u.levels`; for a value column of combined levels
    /// ([`crate::table::reshape::unpivot::Recode`]), those levels; or a
    /// validity mask.
    fn finish_unpivoted(
        &mut self,
        new: &mut Self::NewColumn,
        from: Option<Self::Column>,
        u: &Unpivoted,
        column: usize,
    );
}

/// The storage of the cells of a host's column.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CellStorage {
    /// Doubles.
    Doubles,
    /// 32-bit integers: integers, logicals, a factor's codes, and the dates of
    /// a host that holds them as days.
    Integers,
    /// 64-bit integers: the microseconds of date-times.
    Integers64,
    /// Texts.
    Texts,
    /// Texts as 32-bit codes into a pool, copied as [`CellStorage::Integers`] are;
    /// the host gives a fill of such a column in the codes of its pool.
    TextCodes,
}

/// A column that the host gathers itself ([`HostColumns::gather_unheld()`]).
pub struct Unheld<'a, 'c, H: HostColumns> {
    /// The new column.
    pub new: &'a mut H::NewColumn,
    /// The column to gather, its positions, and its fill.
    pub column: &'a GatherColumn<'c, H>,
}

/// A column of texts of an unpivot that the host writes itself
/// ([`HostColumns::unpivot_unheld()`]).
pub struct UnheldTexts<'a, H: HostColumns> {
    /// The new column.
    pub new: &'a mut H::NewColumn,
    /// Its sources: the stacked columns of a value column, or the one column
    /// that a repeated column repeats.
    pub sources: Vec<H::Column>,
    /// Whether the column repeats its one source for each stacked column.
    pub repeated: bool,
}

/// A column to gather: the host's column `from`, the positions of its cells
/// that the new column takes, and the cells that a position [`NONE`] takes,
/// where the positions may hold it.
pub struct GatherColumn<'a, H: HostColumns> {
    /// The column whose cells the new column takes.
    pub from: H::Column,
    /// The positions of the cells, one for each cell of the new column.
    pub positions: GatherPositions<'a>,
    /// The cells at a position [`NONE`]; `None` where no position is `NONE`.
    pub fill: Option<Fill<'a, H::Column, H::Text>>,
}

/// The cells that the positions [`NONE`] of a gathered column take: a value
/// of the column's storage, the cells of another column of the host, or a
/// level that a factor's column lacks.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Fill<'a, C, T> {
    /// The value of the column's storage at every position `NONE`.
    Value(FillValue<T>),
    /// At the cell `j` of a position `NONE`, the cell of `column` at
    /// `positions[j]`: a column of the gathered column's storage, and one
    /// position within it for each cell of the new column, read only where
    /// the gathered column's position is `NONE`. The key of a right and a
    /// full join takes the key of `y` at the rows that only `y` has
    /// ([`crate::table::join::Joined::columns_to_gather()`]).
    Column {
        /// The column whose cells the positions `NONE` take.
        column: C,
        /// The position in `column` of each cell of the new column.
        positions: &'a [u32],
    },
    /// At every position `NONE` of a factor's column, the code of a level
    /// that the column's levels lack, after the last, which the kernels
    /// write as [`Fill::Value`]'s integer; the host appends `level` to the
    /// new column's levels in [`HostColumns::finish()`]. A pivot's `fill`
    /// outside an open factor's levels takes it
    /// ([`crate::table::reshape::pivot::Pivoted::columns_to_gather()`]).
    NewLevel {
        /// The code, the number of the column's levels and 1.
        code: i32,
        /// The level's label.
        level: &'a str,
    },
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
    /// the core may write into `buf`, a buffer of the calling thread, or the
    /// refusal of the buffer's memory.
    pub fn with<R>(
        &self,
        buf: &mut Vec<u32>,
        f: impl FnOnce(&[u32]) -> R,
    ) -> Result<R, MemoryRefusal> {
        Ok(match *self {
            GatherPositions::Rows(at) => f(at),
            GatherPositions::PivotName(p, j) => f(p.positions(j, buf)?),
        })
    }
}

/// The cell that a position [`NONE`] of a gathered column takes, in each
/// storage: a double, an integer (an integer or a logical), a 64-bit integer
/// (a date-time), and a text.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct FillValue<T> {
    /// The cell of a column of doubles.
    pub double: f64,
    /// The cell of a column of integers or of logicals.
    pub integer: i32,
    /// The cell of a column of 64-bit integers.
    pub integer64: i64,
    /// The cell of a column of texts.
    pub text: T,
}

impl<T: Copy> FillValue<T> {
    /// The missing cell of each storage: R8's missing double and integers, and
    /// the host's missing text.
    pub fn missing<H: HostColumns<Text = T>>(host: &H) -> FillValue<T> {
        FillValue {
            double: f64::from_bits(crate::abi::NA_DOUBLE_BITS),
            integer: crate::abi::NA_INTEGER,
            integer64: i64::MIN,
            text: host.missing_text(),
        }
    }
}

/// The new columns of the cells of each of `columns` at its positions, in
/// order, or the refusal of the memory of one. Every new column is allocated first, and the columns that the host
/// holds in no array are gathered by the host; the columns of numbers are
/// then gathered on `threads` threads, where the cells are many, while the
/// calling thread writes the columns of texts through the host, in blocks
/// that the other threads gather ahead of it and in steps of eight texts that
/// it reads itself. The columns of a join share
/// one set of positions; the new columns of a pivot each take the positions
/// of their name.
///
/// Each position lies within the cells of its column, or is [`NONE`] in a
/// column with a fill value: a call that gives another panics, naming the
/// column and the position. The thread that gathers a step of eight positions
/// compares the largest with the column's cells before it reads them.
pub fn gather<H: HostColumns>(
    columns: &[GatherColumn<'_, H>],
    host: &mut H,
    threads: usize,
) -> Result<Vec<H::NewColumn>, MemoryRefusal> {
    gather_with(columns, host, threads, CELLS_FOR_THREADS)
}

/// The cells of a column of numbers to gather on any thread, and the new
/// column's, with its fill.
enum Numbers<'a> {
    Doubles(&'a [f64], &'a mut [f64], CellFill<'a, f64>),
    Integers(&'a [i32], &'a mut [i32], CellFill<'a, i32>),
    Integers64(&'a [i64], &'a mut [i64], CellFill<'a, i64>),
}

/// The cells that the positions [`NONE`] of a column take in a kernel of one
/// storage: none, where no position is `NONE`; a value; or the cells of
/// another column at the positions of the same cells ([`Fill`]).
#[derive(Clone, Copy)]
enum CellFill<'a, T> {
    None,
    Value(T),
    Column(&'a [T], &'a [u32]),
}

/// The cells of `c`, the column `i` of the call, and its fill in a kernel of
/// one storage, whose arrays `slice` gives, whose value of a [`FillValue`]
/// `value` gives, and whose cell of a new level's code `code` gives, `None`
/// outside the storage of a factor's codes; `None` where the host holds the
/// column or its fill's column in no array, so that the host gathers it. A
/// fill's column of another storage panics: the key of `y` that fills a key
/// of `x` is of its kind, and two columns of one kind have one storage. A new
/// level in a column of numbers or texts panics: it fills a factor's codes.
fn cells_and_fill<'a, H: HostColumns, T>(
    h: &'a H,
    c: &GatherColumn<'a, H>,
    slice: impl Fn(&'a H, H::Column) -> Option<&'a [T]>,
    value: impl Fn(FillValue<H::Text>) -> T,
    code: impl Fn(i32) -> Option<T>,
    i: usize,
) -> Option<(&'a [T], CellFill<'a, T>)> {
    let fill = match c.fill {
        None => CellFill::None,
        Some(Fill::Value(f)) => CellFill::Value(value(f)),
        Some(Fill::NewLevel { code: c, .. }) => match code(c) {
            Some(v) => CellFill::Value(v),
            None => panic!("the column {i} of a gather takes a new level outside a factor's codes"),
        },
        Some(Fill::Column { column, positions }) => {
            if h.storage(column) != h.storage(c.from) {
                panic!("the column {i} of a gather takes its fill from a column of another storage")
            }
            CellFill::Column(slice(h, column)?, positions)
        }
    };
    Some((slice(h, c.from)?, fill))
}

/// The cells to gather, the array of the new column, and its fill.
type Gathered<'a, T> = (&'a [T], &'a mut [T], CellFill<'a, T>);

/// The cells `from` and the fill of `c`, the column `i` of the call, with the
/// array `to` of its new column, to gather on any thread. A column of no
/// cells, of a table that a join fills, takes a fill's value at every
/// position, each of which is [`NONE`]: it is written here, and the answer is
/// `None`.
fn number<'a, H: HostColumns, T: Copy>(
    (from, fill): (&'a [T], CellFill<'a, T>),
    to: Option<&'a mut [T]>,
    c: &GatherColumn<'_, H>,
    buf: &mut Vec<u32>,
    i: usize,
) -> Result<Option<Gathered<'a, T>>, MemoryRefusal> {
    let to = to.expect("a new column of the storage of its source");
    let m = c.positions.len();
    assert_eq!(to.len(), m, "a new column of one cell for each position");
    if let CellFill::Value(f) = fill
        && from.is_empty()
    {
        none_only(c.positions, buf, i)?;
        to.fill(f);
        return Ok(None);
    }
    Ok(Some((from, to, fill)))
}

impl Numbers<'_> {
    /// Writes the cells at `at` into the new column, the column `i` of the
    /// call ([`walk()`]).
    fn walk(&mut self, at: &[u32], i: usize, between: &dyn Fn()) {
        match self {
            Numbers::Doubles(from, to, fill) => walk(from, to, at, *fill, i, between),
            Numbers::Integers(from, to, fill) => walk(from, to, at, *fill, i, between),
            Numbers::Integers64(from, to, fill) => walk(from, to, at, *fill, i, between),
        }
    }
}

/// A column of numbers to gather on any thread: its cells, its positions,
/// and its place in the call.
type NumberJob<'a> = (Numbers<'a>, GatherPositions<'a>, usize);

/// A column of texts to gather on the calling thread: its texts, the new
/// column, the column, its fill, and its place in the call.
type Texts<'a, 'c, H> = (
    &'a [<H as HostColumns>::Text],
    &'a mut <H as HostColumns>::NewColumn,
    &'a GatherColumn<'c, H>,
    CellFill<'a, <H as HostColumns>::Text>,
    usize,
);

/// [`gather()`], where the call's threads take part from `cells_for_threads`
/// cells, of numbers and of texts whose positions the call holds.
pub(crate) fn gather_with<H: HostColumns>(
    columns: &[GatherColumn<'_, H>],
    host: &mut H,
    threads: usize,
    cells_for_threads: usize,
) -> Result<Vec<H::NewColumn>, MemoryRefusal> {
    let mut news: Vec<H::NewColumn> = columns
        .iter()
        .map(|c| host.allocate(c.from, c.positions.len()))
        .collect::<Result<_, _>>()?;
    let h: &H = host;
    let mut numbers: Vec<NumberJob<'_>> = Vec::new();
    // The columns of texts to gather, and the texts, the positions, and the
    // fill of those whose positions the call holds, which other threads read.
    let mut texts: Vec<Texts<'_, '_, H>> = Vec::new();
    let mut ahead: Vec<AheadColumn<'_, H::Text>> = Vec::new();
    let mut unheld: Vec<Unheld<'_, '_, H>> = Vec::new();
    let mut cells = 0usize;
    // The buffer of the positions of a pivot's name, allocated where a column
    // needs it.
    let mut buf: Vec<u32> = Vec::new();
    for (i, (new, c)) in news.iter_mut().zip(columns).enumerate() {
        let m = c.positions.len();
        if m == 0 {
            continue;
        }
        if let Some(Fill::Column { positions, .. }) = c.fill
            && positions.len() != m
        {
            panic!(
                "the column {i} of a gather has {} positions of its fill's column for {m} cells",
                positions.len()
            );
        }
        // A column that the host holds in no array, or whose fill's column
        // it holds in none, is gathered by the host.
        let job = match h.storage(c.from) {
            CellStorage::Doubles => {
                let Some(from) = cells_and_fill(h, c, H::f64_slice, |f| f.double, |_| None, i)
                else {
                    unheld.push(Unheld { new, column: c });
                    continue;
                };
                number(from, h.f64_slice_mut(new), c, &mut buf, i)?
                    .map(|(from, to, fill)| Numbers::Doubles(from, to, fill))
            }
            CellStorage::Integers | CellStorage::TextCodes => {
                let Some(from) = cells_and_fill(h, c, H::i32_slice, |f| f.integer, Some, i) else {
                    unheld.push(Unheld { new, column: c });
                    continue;
                };
                number(from, h.i32_slice_mut(new), c, &mut buf, i)?
                    .map(|(from, to, fill)| Numbers::Integers(from, to, fill))
            }
            CellStorage::Integers64 => {
                let Some(from) = cells_and_fill(h, c, H::i64_slice, |f| f.integer64, |_| None, i)
                else {
                    unheld.push(Unheld { new, column: c });
                    continue;
                };
                number(from, h.i64_slice_mut(new), c, &mut buf, i)?
                    .map(|(from, to, fill)| Numbers::Integers64(from, to, fill))
            }
            CellStorage::Texts => {
                let Some((from, fill)) =
                    cells_and_fill(h, c, H::text_slice, |f| f.text, |_| None, i)
                else {
                    unheld.push(Unheld { new, column: c });
                    continue;
                };
                match (fill, c.positions) {
                    (CellFill::Value(f), _) if from.is_empty() => {
                        none_only(c.positions, &mut buf, i)?;
                        let block = vec![f; TEXT_BLOCK.min(m)];
                        for start in (0..m).step_by(TEXT_BLOCK) {
                            tick_block();
                            h.write_texts(new, start, &block[..TEXT_BLOCK.min(m - start)]);
                        }
                    }
                    (fill, GatherPositions::Rows(at)) => {
                        ahead.push((from, at, fill, i));
                        texts.push((from, new, c, fill, i));
                        cells += m;
                    }
                    (fill, _) => texts.push((from, new, c, fill, i)),
                }
                None
            }
        };
        if let Some(job) = job {
            numbers.push((job, c.positions, i));
            cells += m;
        }
    }
    if !unheld.is_empty() {
        h.gather_unheld(&mut unheld, threads)?;
    }
    let threaded = threads > 1 && cells >= cells_for_threads;
    let ahead = Ahead::new(ahead, threaded, h.missing_text());
    let helps = ahead.blocks > 0;
    let help: &(dyn Fn() + Sync) = &|| ahead.help();
    // The first refusal of a thread's buffer of positions.
    let refused: Mutex<Option<MemoryRefusal>> = Mutex::new(None);
    let keep = |done: Result<(), MemoryRefusal>| {
        if let Err(r) = done {
            refused
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .get_or_insert(r);
        }
    };
    beside_host(
        &mut numbers,
        cells,
        helps || !texts.is_empty(),
        threads,
        cells_for_threads,
        |jobs| keep(gather_numbers(jobs, &|| ahead.gather_ahead())),
        helps.then_some(help),
        || {
            let held =
                |t: &&mut Texts<'_, '_, H>| matches!(t.2.positions, GatherPositions::Rows(_));
            let rows = texts.iter_mut().filter(held).map(|t| &mut *t.1);
            ahead.write(h, rows);
            // The columns of a pivot's names.
            for (from, new, c, fill, i) in texts.iter_mut().filter(|t| !held(t)) {
                let copy = |at: &[u32]| copy_texts(h, from, new, at, *fill, *i);
                keep(c.positions.with(&mut buf, copy));
            }
        },
    );
    drop((numbers, ahead, texts));
    if let Some(r) = refused.into_inner().unwrap_or_else(PoisonError::into_inner) {
        return Err(r);
    }
    for (new, c) in news.iter_mut().zip(columns) {
        host.finish(new, c);
    }
    Ok(news)
}

/// Gathers the columns of numbers of `jobs`, with a buffer of the positions
/// of a pivot's name on this thread, and runs `between` before each step of
/// [`WALK`] positions; the refusal is that of the buffer's memory.
fn gather_numbers(jobs: &mut [NumberJob<'_>], between: &dyn Fn()) -> Result<(), MemoryRefusal> {
    let mut buf: Vec<u32> = Vec::new();
    for (n, positions, i) in jobs {
        positions.with(&mut buf, |at| n.walk(at, *i, between))?;
    }
    Ok(())
}

/// Panics where `positions`, of the column `i` of the call, which holds no
/// cells, hold a position other than [`NONE`].
fn none_only(
    positions: GatherPositions<'_>,
    buf: &mut Vec<u32>,
    i: usize,
) -> Result<(), MemoryRefusal> {
    positions.with(buf, |at| {
        if let Some(&k) = at.iter().find(|&&k| k != NONE) {
            outside(u64::from(k) + 1, 0, i);
        }
    })
}

/// Writes the cells of `from`, the column `i` of the call, at `at` into
/// `to`, and the cells of `fill` at a position [`NONE`], by blocks of
/// [`WALK`] positions with a tick of progress and a call of `between` before
/// each.
fn walk<T: Copy>(
    from: &[T],
    to: &mut [T],
    at: &[u32],
    fill: CellFill<'_, T>,
    i: usize,
    between: &dyn Fn(),
) {
    for (b, (part, out)) in at.chunks(WALK).zip(to.chunks_mut(WALK)).enumerate() {
        tick_block();
        between();
        take_with(from, out, part, b * WALK, fill, i);
    }
}

/// Writes the texts of `from`, the column `i` of the call, at `at` into the
/// new column `new` through the host, and the texts of `fill` at a position
/// [`NONE`], in order, with a tick of progress every [`TEXT_BLOCK`] texts.
fn copy_texts<H: HostColumns>(
    host: &H,
    from: &[H::Text],
    new: &mut H::NewColumn,
    at: &[u32],
    fill: CellFill<'_, H::Text>,
    i: usize,
) {
    for (b, part) in at.chunks(TEXT_BLOCK).enumerate() {
        tick_block();
        write_at(host, new, b * TEXT_BLOCK, from, part, fill, i);
    }
}

/// Writes the texts of `from`, the column `i` of the call, at `at` into the
/// new column `new` from its cell `start`, and the texts of `fill` at a
/// position [`NONE`], eight a step: [`take_with()`] checks the step's
/// positions and reads its texts into an array on the stack, which the host
/// writes at once. The texts pass once from `from` to the host; a block of
/// 1,024 texts gathered first and then written takes a second pass over the
/// block.
fn write_at<H: HostColumns>(
    host: &H,
    new: &mut H::NewColumn,
    start: usize,
    from: &[H::Text],
    at: &[u32],
    fill: CellFill<'_, H::Text>,
    i: usize,
) {
    let mut step = [host.missing_text(); 8];
    let (steps, rest) = at.as_chunks::<8>();
    for (s, a) in steps.iter().enumerate() {
        take_with(from, &mut step, a, start + 8 * s, fill, i);
        host.write_texts(new, start + 8 * s, &step);
    }
    if !rest.is_empty() {
        let out = &mut step[..rest.len()];
        take_with(from, out, rest, start + 8 * steps.len(), fill, i);
        host.write_texts(new, start + 8 * steps.len(), out);
    }
}

/// A column of texts whose positions the call holds: its texts, its
/// positions, its fill, and its place in the call.
type AheadColumn<'a, T> = (&'a [T], &'a [u32], CellFill<'a, T>, usize);

/// The columns of texts whose positions the call holds, by blocks of
/// [`TEXT_BLOCK`] texts: the blocks of each column in order, column after
/// column. The calling thread writes every block through the host in order
/// ([`Ahead::write()`]); the call's other threads gather blocks ahead of it
/// into a ring of at most [`AHEAD`] blocks, between their steps of numbers
/// and after them ([`Ahead::gather_ahead()`], [`Ahead::help()`]). The first
/// thread that claims a block in `next` gathers it: the calling thread
/// gathers a block that no thread has taken, and waits only on one that
/// another thread is gathering.
struct Ahead<'a, T> {
    /// The columns.
    columns: Vec<AheadColumn<'a, T>>,
    /// The number of blocks.
    blocks: usize,
    /// The first block that no thread has taken.
    next: AtomicUsize,
    /// The blocks that the calling thread has written.
    written: AtomicUsize,
    /// Set where a thread leaves the call by a panic, so that no thread
    /// waits on it.
    stop: AtomicBool,
    /// The ring: block `b` in slot `b % ring.len()`, whose tag is `b + 1`
    /// once its texts are gathered; a block `b` is taken ahead only where
    /// `b < written + ring.len()`, so that its slot's block is written. No
    /// slot where the call runs on one thread.
    ring: Vec<(AtomicUsize, Mutex<Vec<T>>)>,
    /// The text that a new buffer holds.
    missing: T,
}

impl<'a, T: Copy + Send + Sync> Ahead<'a, T> {
    /// The blocks of `columns`, with a ring where the call is `threaded`.
    fn new(columns: Vec<AheadColumn<'a, T>>, threaded: bool, missing: T) -> Self {
        let blocks = columns
            .iter()
            .map(|(_, at, _, _)| at.len().div_ceil(TEXT_BLOCK))
            .sum();
        let slots = if threaded { AHEAD.min(blocks) } else { 0 };
        Ahead {
            columns,
            blocks,
            next: AtomicUsize::new(0),
            written: AtomicUsize::new(0),
            stop: AtomicBool::new(false),
            ring: (0..slots)
                .map(|_| (AtomicUsize::new(0), Mutex::new(Vec::new())))
                .collect(),
            missing,
        }
    }

    /// The column of block `b`, the cell of the column where it starts, and
    /// its positions.
    fn place(&self, mut b: usize) -> (usize, usize, &'a [u32]) {
        for (k, &(_, at, _, _)) in self.columns.iter().enumerate() {
            let n = at.len().div_ceil(TEXT_BLOCK);
            if b < n {
                let start = b * TEXT_BLOCK;
                return (k, start, &at[start..at.len().min(start + TEXT_BLOCK)]);
            }
            b -= n;
        }
        unreachable!("a block of the columns");
    }

    /// Gathers the texts of column `k` at `part`, a block of its positions
    /// from its cell `start`, into `out`.
    fn gather_block(&self, k: usize, start: usize, part: &[u32], out: &mut Vec<T>) {
        let (from, _, fill, i) = self.columns[k];
        if out.len() < part.len() {
            out.resize(TEXT_BLOCK, self.missing);
        }
        take_with(from, &mut out[..part.len()], part, start, fill, i);
    }

    /// The first block that no thread has taken, claimed for a thread other
    /// than the calling one, where it lies within the ring's length of the
    /// blocks written.
    fn claim(&self) -> Option<usize> {
        let mut b = self.next.load(Ordering::Relaxed);
        loop {
            let within = self.written.load(Ordering::Acquire) + self.ring.len();
            if b >= self.blocks || b >= within || self.stop.load(Ordering::Relaxed) {
                return None;
            }
            match self
                .next
                .compare_exchange_weak(b, b + 1, Ordering::Relaxed, Ordering::Relaxed)
            {
                Ok(_) => return Some(b),
                Err(now) => b = now,
            }
        }
    }

    /// Gathers each block that [`Ahead::claim()`] gives into its slot of the
    /// ring.
    fn gather_ahead(&self) {
        let _stop = StopOnPanic(&self.stop);
        while let Some(b) = self.claim() {
            let (k, start, part) = self.place(b);
            let slot = &self.ring[b % self.ring.len()];
            let mut out = slot.1.lock().unwrap_or_else(PoisonError::into_inner);
            self.gather_block(k, start, part, &mut out);
            drop(out);
            slot.0.store(b + 1, Ordering::Release);
        }
    }

    /// [`Ahead::gather_ahead()`] until every block is taken, the thread asleep
    /// for [`NAP`] each time it finds the ring full. A thread that yields in a
    /// loop instead holds its core: in a profile of `r8filter()` of 10^6 rows
    /// of 15 columns, threads that yielded spent 77% of their time in the
    /// system's yield while R's thread wrote.
    fn help(&self) {
        loop {
            self.gather_ahead();
            if self.next.load(Ordering::Relaxed) >= self.blocks || self.stop.load(Ordering::Relaxed)
            {
                return;
            }
            std::thread::sleep(NAP);
        }
    }

    /// Writes every block through the host, in order, into `news`, the new
    /// column of each column: a block that another thread has taken from the
    /// ring once its tag is set, and any other from its column here
    /// ([`write_at()`]).
    /// Ends where another thread leaves the call by a panic, which the call
    /// raises again once its threads are joined.
    fn write<'n, H: HostColumns<Text = T>>(
        &self,
        host: &H,
        news: impl Iterator<Item = &'n mut H::NewColumn>,
    ) where
        H::NewColumn: 'n,
    {
        let _stop = StopOnPanic(&self.stop);
        let mut b = 0;
        for (k, new) in news.enumerate() {
            let at = self.columns[k].1;
            for (part, start) in at.chunks(TEXT_BLOCK).zip((0..).step_by(TEXT_BLOCK)) {
                tick_block();
                let taken = self
                    .next
                    .compare_exchange(b, b + 1, Ordering::Relaxed, Ordering::Relaxed)
                    .is_err();
                if taken {
                    let slot = &self.ring[b % self.ring.len()];
                    let mut spins = 0u32;
                    while slot.0.load(Ordering::Acquire) != b + 1 {
                        if self.stop.load(Ordering::Relaxed) {
                            return;
                        }
                        // A thread that the system has descheduled gets the
                        // core.
                        spins += 1;
                        if spins.is_multiple_of(1 << 10) {
                            std::thread::yield_now();
                        }
                        std::hint::spin_loop();
                    }
                    let out = slot.1.lock().unwrap_or_else(PoisonError::into_inner);
                    host.write_texts(new, start, &out[..part.len()]);
                } else {
                    let (from, _, fill, i) = self.columns[k];
                    write_at(host, new, start, from, part, fill, i);
                }
                b += 1;
                self.written.store(b, Ordering::Release);
            }
        }
    }
}

/// Sets its flag where the thread that drops it unwinds from a panic, so
/// that the threads that wait on that thread stop.
struct StopOnPanic<'s>(&'s AtomicBool);

impl Drop for StopOnPanic<'_> {
    fn drop(&mut self) {
        if std::thread::panicking() {
            self.0.store(true, Ordering::Relaxed);
        }
    }
}

/// The panic of a position outside the column `i` of `len` cells, of which
/// a step needs `needed`, or of [`NONE`] in a column without a fill.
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

/// [`take()`] where no position is [`NONE`], [`take_filled()`] where the fill
/// is a value, and [`take_or_column()`] where it is a column, whose
/// positions for `at` start at `start`.
#[inline(always)]
fn take_with<T: Copy>(
    from: &[T],
    to: &mut [T],
    at: &[u32],
    start: usize,
    fill: CellFill<'_, T>,
    i: usize,
) {
    match fill {
        CellFill::None => take(from, to, at, i),
        CellFill::Value(f) => take_filled(from, to, at, f, i),
        CellFill::Column(other, other_at) => {
            take_or_column(from, to, at, other, &other_at[start..start + at.len()], i)
        }
    }
}

/// Writes the cell of `from`, the column `i` of the call, at `at[j]` into
/// `to[j]`, and the cell of `other` at `other_at[j]` where `at[j]` is
/// [`NONE`], one cell a step, each position checked against its column
/// ([`outside()`], [`outside_fill()`]): the key of a right and a full join,
/// one column of the call.
fn take_or_column<T: Copy>(
    from: &[T],
    to: &mut [T],
    at: &[u32],
    other: &[T],
    other_at: &[u32],
    i: usize,
) {
    debug_assert_eq!(to.len(), at.len());
    for ((o, &k), &q) in to.iter_mut().zip(at).zip(other_at) {
        *o = if k == NONE {
            *other
                .get(q as usize)
                .unwrap_or_else(|| outside_fill(u64::from(q) + 1, other.len(), i))
        } else {
            *from
                .get(k as usize)
                .unwrap_or_else(|| outside(u64::from(k) + 1, from.len(), i))
        };
    }
}

/// Writes the cell of `from`, the column `i` of the call, at `at[j]` into
/// `to[j]`, eight cells a step. Each step compares its largest position with
/// the cells of `from` before it reads them, and panics on a position outside
/// ([`outside()`]). LLVM compiles a step to two loads of four positions, their
/// maximum on vectors, one branch, and eight loads and stores; a loop of one
/// cell a step compiles to a branch for every cell, about a fifth slower on a
/// column that fits in the cache. In a release build on 2026-12-14, the check
/// costs no measurable time on 10^6 positions in order, 2.6% on 10^6 at
/// random, and 1.4% on 10^7 in order after a write of 256 MB; a pass of its
/// own over the positions costs 15%, 8%, and 19% of the same gathers.
#[inline(always)]
fn take<T: Copy>(from: &[T], to: &mut [T], at: &[u32], i: usize) {
    debug_assert_eq!(to.len(), at.len());
    let len = from.len();
    let (steps, rest) = at.as_chunks::<8>();
    let (outs, out_rest) = to.as_chunks_mut::<8>();
    for (o, a) in outs.iter_mut().zip(steps) {
        let top = a.iter().copied().fold(0, u32::max);
        if top as usize >= len {
            outside(u64::from(top) + 1, len, i);
        }
        for j in 0..8 {
            // SAFETY: every position of the step lies below `len`.
            o[j] = unsafe { *from.get_unchecked(a[j] as usize) };
        }
    }
    for (o, &k) in out_rest.iter_mut().zip(rest) {
        *o = *from
            .get(k as usize)
            .unwrap_or_else(|| outside(u64::from(k) + 1, len, i));
    }
}

/// The panic of a position outside the fill's column of the column `i`, of
/// `len` cells, of which a cell needs `needed`, or of [`NONE`] there.
#[cold]
#[inline(never)]
fn outside_fill(needed: u64, len: usize, i: usize) -> ! {
    if needed > u64::from(u32::MAX) {
        panic!("the column {i} of a gather takes the position `NONE` in its fill's column");
    }
    panic!(
        "the column {i} of a gather takes the position {} in its fill's column, outside its {len} cells",
        needed - 1
    );
}

/// [`take()`], with `fill` at a position [`NONE`]. Each step compares the
/// largest of its positions plus 1, in which `NONE + 1` wraps to 0, with the
/// cells of `from`, of which a position `NONE` needs one, the cell that it
/// reads at 0. Each cell is a select of the cell read at the position, or at
/// 0 for `NONE`, and `fill`, through [`select_unpredictable`]: where the rows
/// that match none fall at random, as in a join of which half of the rows
/// match, a branch mispredicts on half of them, and LLVM compiles a plain
/// `if` of this loop to a branch.
#[inline(always)]
fn take_filled<T: Copy>(from: &[T], to: &mut [T], at: &[u32], fill: T, i: usize) {
    debug_assert_eq!(to.len(), at.len());
    let len = from.len();
    // The cells that a step reads: its largest position plus 1, 1 at least.
    let check = |needed: u32| {
        if needed.max(1) as usize > len {
            outside(u64::from(needed.max(1)), len, i);
        }
    };
    let one = |k: u32| {
        let none = k == NONE;
        // SAFETY: the step's check: `k` lies below `len`, or is `NONE` and
        // `len` is 1 at least.
        let v = unsafe { *from.get_unchecked(select_unpredictable(none, 0, k as usize)) };
        select_unpredictable(none, fill, v)
    };
    let (steps, rest) = at.as_chunks::<8>();
    let (outs, out_rest) = to.as_chunks_mut::<8>();
    for (o, a) in outs.iter_mut().zip(steps) {
        check(a.iter().fold(0, |m, &k| m.max(k.wrapping_add(1))));
        for j in 0..8 {
            o[j] = one(a[j]);
        }
    }
    for (o, &k) in out_rest.iter_mut().zip(rest) {
        check(k.wrapping_add(1));
        *o = one(k);
    }
}

/// Runs `work` over `jobs` on `threads` threads, while the calling thread
/// runs `on_host`, the work that only the host's thread does, such as R's
/// writes of strings through its write barrier; the calling thread takes a
/// share of `jobs` only where `host_busy` is false. Each other thread runs
/// `help` after its share, the work that it does for `on_host`, which makes
/// one thread take part where `jobs` are none; a call with `help` has
/// `host_busy`. One thread does all where `threads` is 1 or `cells` are
/// fewer than `cells_for_threads`. After `on_host`, the calling thread runs
/// the shares from the last: its own first, then each share whose thread does
/// not start, as on webR, or has not taken it by then. The calling thread
/// reaches the shares before a spawned thread starts, so that an order from
/// the first share would give it the workers' shares and leave the workers
/// none. `std::thread::scope` joins every thread before it returns, also
/// where `on_host` unwinds on the user's interrupt; a thread's panic, such as
/// that of a position outside its column, is raised again on the calling
/// thread with its message.
#[allow(clippy::too_many_arguments)]
pub(crate) fn beside_host<J: Send>(
    jobs: &mut [J],
    cells: usize,
    host_busy: bool,
    threads: usize,
    cells_for_threads: usize,
    work: impl Fn(&mut [J]) + Sync,
    help: Option<&(dyn Fn() + Sync)>,
    on_host: impl FnOnce(),
) {
    let helpers = usize::from(help.is_some());
    if threads <= 1 || cells < cells_for_threads || jobs.len() + helpers == 0 {
        work(jobs);
        on_host();
        return;
    }
    let workers = if host_busy {
        threads.min(jobs.len().max(helpers) + 1) - 1
    } else {
        threads.min(jobs.len()) - 1
    };
    let shares = workers + usize::from(!host_busy);
    let size = jobs.len().div_ceil(shares.max(1)).max(1);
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
        // A thread that does not start leaves its share and its help to the
        // calling thread.
        let started: Vec<_> = (0..workers)
            .filter_map(|i| {
                let (run, slot) = (&run, slots.get(i));
                std::thread::Builder::new()
                    .spawn_scoped(s, move || {
                        if let Some(slot) = slot {
                            run(slot);
                        }
                        if let Some(help) = help {
                            help();
                        }
                    })
                    .ok()
            })
            .collect();
        on_host();
        for slot in slots.iter().rev() {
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

    /// A column of the host of plain vectors: its doubles, integers, 64-bit
    /// integers, or texts, held as arrays, or integers that the host gathers
    /// itself.
    #[derive(Debug, Clone, PartialEq)]
    pub(crate) enum Col {
        Doubles(Vec<f64>),
        Integers(Vec<i32>),
        Integers64(Vec<i64>),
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
        /// The start of a block whose write panics, as R's thread unwinds on
        /// the user's interrupt.
        pub(crate) interrupt_at: Option<usize>,
        /// The time that each write of a block of texts takes, a host slower
        /// than the threads that gather ahead.
        pub(crate) write_time: Option<std::time::Duration>,
        /// The number of columns finished.
        pub(crate) finished: usize,
        /// The column of an unpivot finished, in order, and whether it has a
        /// source.
        pub(crate) finished_unpivoted: Vec<(usize, bool)>,
        /// The number of calls of `scatter_texts()`.
        pub(crate) scattered: RefCell<usize>,
        /// Whether `text_slice_mut()` gives the array of a new column of
        /// texts.
        pub(crate) texts_held: bool,
        /// The most cells of a column that `allocate()` gives, `None` for any.
        pub(crate) allocates: Option<usize>,
        /// The level of each column finished with a fill of a new level, in
        /// order.
        pub(crate) levels_added: Vec<String>,
        cols: PhantomData<&'a Col>,
    }

    impl<'a> HostColumns for Plain<'a> {
        type Column = &'a Col;
        type NewColumn = Col;
        type Text = &'static str;

        fn storage(&self, column: &'a Col) -> CellStorage {
            match column {
                Col::Doubles(_) => CellStorage::Doubles,
                Col::Integers(_) | Col::Unheld(_) => CellStorage::Integers,
                Col::Integers64(_) => CellStorage::Integers64,
                Col::Texts(_) => CellStorage::Texts,
            }
        }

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

        fn i64_slice(&self, column: &'a Col) -> Option<&[i64]> {
            match column {
                Col::Integers64(v) => Some(v),
                _ => None,
            }
        }

        fn text_slice(&self, column: &'a Col) -> Option<&[&'static str]> {
            match column {
                Col::Texts(v) => Some(v),
                _ => None,
            }
        }

        fn text_cell(&self, column: &'a Col, row: usize) -> Option<&'static str> {
            self.text_slice(column)?.get(row).copied()
        }

        fn allocate(&mut self, like: &'a Col, len: usize) -> Result<Col, MemoryRefusal> {
            if self.allocates.is_some_and(|n| len > n) {
                let (part, bytes) = ("the new columns", len as u64);
                return Err(MemoryRefusal::Failed { part, bytes });
            }
            Ok(match like {
                Col::Doubles(_) => Col::Doubles(vec![0.0; len]),
                Col::Integers(_) => Col::Integers(vec![0; len]),
                Col::Texts(_) => Col::Texts(vec![""; len]),
                Col::Integers64(_) => Col::Integers64(vec![0; len]),
                Col::Unheld(_) => Col::Unheld(vec![0; len]),
            })
        }

        fn allocate_codes(&mut self, len: usize) -> Result<Col, MemoryRefusal> {
            Ok(Col::Integers(vec![0; len]))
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

        fn i64_slice_mut<'n>(&self, new: &'n mut Col) -> Option<&'n mut [i64]> {
            match new {
                Col::Integers64(v) => Some(v),
                _ => None,
            }
        }

        fn text_slice_mut<'n>(&self, new: &'n mut Col) -> Option<&'n mut [&'static str]> {
            match new {
                Col::Texts(v) if self.texts_held => Some(v),
                _ => None,
            }
        }

        fn write_texts(&self, new: &mut Col, start: usize, texts: &[&'static str]) {
            let Col::Texts(v) = new else {
                panic!("{new:?}")
            };
            if self.interrupt_at == Some(start) {
                panic!("interrupted at {start}");
            }
            if let Some(t) = self.write_time {
                std::thread::sleep(t);
            }
            v[start..start + texts.len()].copy_from_slice(texts);
            self.blocks.borrow_mut().push((start, texts.len()));
        }

        fn scatter_texts(&self, new: &mut Col, positions: &[u32], texts: &[&'static str]) {
            let Col::Texts(v) = new else {
                panic!("{new:?}")
            };
            assert_eq!(positions.len(), texts.len());
            for (&p, &t) in positions.iter().zip(texts) {
                v[p as usize] = t;
            }
            *self.scattered.borrow_mut() += 1;
        }

        fn gather_unheld(
            &self,
            columns: &mut [Unheld<'_, '_, Self>],
            _: usize,
        ) -> Result<(), MemoryRefusal> {
            let cells = |c: &Col| match c {
                Col::Unheld(v) | Col::Integers(v) => v.clone(),
                other => panic!("{other:?}"),
            };
            for Unheld { new, column } in columns {
                let from = cells(column.from);
                let (Col::Unheld(to) | Col::Integers(to)) = &mut **new else {
                    panic!("{new:?}")
                };
                column.positions.with(&mut Vec::new(), |at| {
                    for (j, (o, &k)) in to.iter_mut().zip(at).enumerate() {
                        *o = match (k == NONE, column.fill) {
                            (false, _) => from[k as usize],
                            (true, Some(Fill::Value(f))) => f.integer,
                            (true, Some(Fill::NewLevel { code, .. })) => code,
                            (true, Some(Fill::Column { column, positions })) => {
                                cells(column)[positions[j] as usize]
                            }
                            (true, None) => panic!("`NONE` without a fill"),
                        };
                    }
                })?;
            }
            Ok(())
        }

        fn unpivot_unheld(
            &self,
            _: &mut [UnheldTexts<'_, Self>],
            _: Layout<'_>,
            _: usize,
        ) -> Result<(), MemoryRefusal> {
            unreachable!("the host holds every column of texts as an array")
        }

        fn missing_text(&self) -> &'static str {
            "NA"
        }

        fn finish(&mut self, _: &mut Col, column: &GatherColumn<'_, Self>) {
            self.finished += 1;
            if let Some(Fill::NewLevel { level, .. }) = column.fill {
                self.levels_added.push(level.to_string());
            }
        }

        fn finish_unpivoted(
            &mut self,
            _: &mut Col,
            from: Option<&'a Col>,
            _: &Unpivoted,
            column: usize,
        ) {
            self.finished_unpivoted.push((column, from.is_some()));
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
            Col::Integers64(v) => Col::Integers64(pick(v, at, fill.map(|f| f.integer64))),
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
            Col::Integers64((0..n).map(|i| (i as i64) << 33).collect()),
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
                fill: fill.map(Fill::Value),
            })
            .collect();
        let news = gather_with(&columns, &mut host, threads, least).unwrap();
        assert_eq!(host.finished, cols.len());
        (news, host.blocks.take())
    }

    /// The fill of the tests: a value of each storage.
    pub(crate) const FILL: FillValue<&'static str> = FillValue {
        double: -1.5,
        integer: -7,
        integer64: -(1 << 40),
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
        assert_eq!((m.integer, m.integer64, m.text), (i32::MIN, i64::MIN, "NA"));
    }

    #[test]
    fn the_calling_thread_runs_its_own_share_first() {
        // Six jobs on three threads, with no work of the host: two workers
        // take the shares of jobs 0 and 1 and of jobs 2 and 3. The calling
        // thread runs its own share of jobs 4 and 5 before any other, whether
        // the workers have started or not.
        let caller = std::thread::current().id();
        let ran: Mutex<Vec<(usize, std::thread::ThreadId)>> = Mutex::new(Vec::new());
        let mut jobs: Vec<usize> = (0..6).collect();
        beside_host(
            &mut jobs,
            6,
            false,
            3,
            0,
            |part: &mut [usize]| {
                let me = std::thread::current().id();
                ran.lock().unwrap().extend(part.iter().map(|&j| (j, me)));
            },
            None,
            || {},
        );
        let ran = ran.into_inner().unwrap();
        let mut each: Vec<usize> = ran.iter().map(|&(j, _)| j).collect();
        each.sort_unstable();
        assert_eq!(each, (0..6).collect::<Vec<_>>());
        let first = ran.iter().find(|&&(_, t)| t == caller).map(|&(j, _)| j);
        assert_eq!(first, Some(4));
    }

    #[test]
    fn one_and_four_threads_give_the_same_columns() {
        // Three times as many positions as cells, with `NONE` among them, so
        // that each block of texts and each share of the numbers is full, and
        // the blocks of texts, 37 a column, fill the ring more than once.
        let n = 12 * TEXT_BLOCK + 5;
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
            let (news, blocks) = run(&cols, GatherPositions::Rows(&at), Some(FILL), threads, 0);
            assert_eq!(news, one.0);
            assert!(in_order(&blocks, at.len(), 3));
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

    #[test]
    fn the_blocks_taken_ahead_stay_within_the_ring() {
        let from: Vec<&'static str> = vec!["a", "b"];
        let at: Vec<u32> = vec![1; 40 * TEXT_BLOCK];
        let ahead = Ahead::new(vec![(&from[..], &at[..], CellFill::None, 0)], true, "NA");
        assert_eq!(ahead.blocks, 40);
        let taken: Vec<usize> = std::iter::from_fn(|| ahead.claim()).collect();
        assert_eq!(taken, (0..AHEAD).collect::<Vec<_>>());
        // The calling thread's write of a block frees its slot.
        ahead.written.store(1, Ordering::Release);
        assert_eq!((ahead.claim(), ahead.claim()), (Some(AHEAD), None));
        // One thread takes no ring.
        let alone = Ahead::new(vec![(&from[..], &at[..], CellFill::None, 0)], false, "NA");
        assert_eq!(alone.claim(), None);
    }

    #[test]
    fn an_interrupt_of_the_writes_of_texts_stops_the_threads_that_help() {
        // R's thread unwinds at the fifth block while the other threads
        // gather ahead of it; the call ends with its panic.
        let cols = [Col::Texts(vec!["x", "y"]), Col::Doubles(vec![1.0, 2.0])];
        let at = vec![1u32; 100 * TEXT_BLOCK];
        for threads in [1, 4] {
            let said = panic_of(|| {
                let mut host = Plain {
                    interrupt_at: Some(4 * TEXT_BLOCK),
                    ..Plain::default()
                };
                let columns: Vec<GatherColumn<'_, Plain<'_>>> = cols
                    .iter()
                    .map(|from| GatherColumn {
                        from,
                        positions: GatherPositions::Rows(&at),
                        fill: None,
                    })
                    .collect();
                gather_with(&columns, &mut host, threads, 0).unwrap();
            });
            assert_eq!(said, format!("interrupted at {}", 4 * TEXT_BLOCK));
        }
    }

    #[test]
    fn the_threads_that_help_wait_while_the_ring_is_full() {
        // A host that writes a block in 50 microseconds, so that the threads
        // fill the ring of 32 blocks and sleep until R's thread frees its
        // slots, over 80 blocks of texts in two columns.
        let from = Col::Texts((0..TEXT_BLOCK).map(|k| ["a", "b", "c"][k % 3]).collect());
        let cols = [from.clone(), from, Col::Doubles(vec![1.0; TEXT_BLOCK])];
        let at: Vec<u32> = (0..40 * TEXT_BLOCK as u32)
            .map(|i| (i * 7) % TEXT_BLOCK as u32)
            .collect();
        let gathered = |threads: usize| {
            let mut host = Plain {
                write_time: Some(std::time::Duration::from_micros(50)),
                ..Plain::default()
            };
            let columns: Vec<GatherColumn<'_, Plain<'_>>> = cols
                .iter()
                .map(|from| GatherColumn {
                    from,
                    positions: GatherPositions::Rows(&at),
                    fill: None,
                })
                .collect();
            let news = gather_with(&columns, &mut host, threads, 0).unwrap();
            (news, host.blocks.into_inner())
        };
        let (one, blocks) = gathered(1);
        assert!(in_order(&blocks, at.len(), 2));
        let (four, blocks) = gathered(4);
        assert_eq!(four, one);
        assert!(in_order(&blocks, at.len(), 2));
    }

    /// Whether `blocks`, the writes of texts of `columns` new columns of `n`
    /// cells each, write each cell of each column once, in order, column
    /// after column.
    fn in_order(blocks: &[(usize, usize)], n: usize, columns: usize) -> bool {
        let (mut next, mut done) = (0, 0);
        for &(start, len) in blocks {
            if start != next || len == 0 {
                return false;
            }
            next += len;
            if next == n {
                (next, done) = (0, done + 1);
            }
        }
        next == 0 && done == columns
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
        for c in 0..4 {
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
        // A position outside in the second step of eight, on the thread that
        // gathers it, and in a late block of texts, which another thread may
        // gather ahead of the calling one.
        let mut at: Vec<u32> = (0..20).map(|k| k % 10).collect();
        at[11] = 10;
        for c in 0..3 {
            for threads in [1, 4] {
                let said = panic_of(|| {
                    run(
                        &cols[c..c + 1],
                        GatherPositions::Rows(&at),
                        None,
                        threads,
                        0,
                    );
                });
                assert_eq!(
                    said,
                    "the column 0 of a gather takes the position 10, outside its 10 cells"
                );
            }
        }
        let mut long = vec![0u32; 40 * TEXT_BLOCK];
        long[37 * TEXT_BLOCK + 5] = 12;
        let said = panic_of(|| {
            run(&cols[2..3], GatherPositions::Rows(&long), None, 4, 0);
        });
        assert_eq!(
            said,
            "the column 0 of a gather takes the position 12, outside its 10 cells"
        );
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
        assert!(in_order(&blocks, at.len(), 1));
        // On one thread, the calling thread reads every text itself and
        // writes eight at a time.
        let (news, blocks) = run(&cols[1..], GatherPositions::Rows(&at0), None, 1, 0);
        assert_eq!(news, [Col::Texts(vec!["z"; 2 * TEXT_BLOCK + 1])]);
        assert!(in_order(&blocks, at0.len(), 1));
        assert!(blocks.iter().all(|&(_, len)| len <= 8));
        // No position gives a column of no cells, which the host does not
        // write.
        let (news, blocks) = run(&cols, GatherPositions::Rows(&[]), None, 4, 0);
        assert_eq!(news, [Col::Texts(vec![]), Col::Texts(vec![])]);
        assert!(blocks.is_empty());
    }

    /// The new columns of `cols` at `at`, each filled at `NONE` from its
    /// column of `others` at `other_at`, on `threads` threads, the call's
    /// threads taking part from every cell.
    fn run_filled(
        cols: &[Col],
        others: &[Col],
        at: &[u32],
        other_at: &[u32],
        threads: usize,
    ) -> (Vec<Col>, Vec<(usize, usize)>) {
        let mut host = Plain::default();
        let columns: Vec<GatherColumn<'_, Plain<'_>>> = cols
            .iter()
            .zip(others)
            .map(|(from, other)| GatherColumn {
                from,
                positions: GatherPositions::Rows(at),
                fill: Some(Fill::Column {
                    column: other,
                    positions: other_at,
                }),
            })
            .collect();
        let news = gather_with(&columns, &mut host, threads, 0).unwrap();
        assert_eq!(host.finished, cols.len());
        (news, host.blocks.take())
    }

    /// The cells of `c` at `at`, and of `other` at `other_at` where `at` is
    /// `NONE`, by the definition.
    fn expected_filled(c: &Col, other: &Col, at: &[u32], other_at: &[u32]) -> Col {
        fn pick<T: Copy>(v: &[T], w: &[T], at: &[u32], other_at: &[u32]) -> Vec<T> {
            at.iter()
                .zip(other_at)
                .map(|(&k, &q)| {
                    if k == NONE {
                        w[q as usize]
                    } else {
                        v[k as usize]
                    }
                })
                .collect()
        }
        match (c, other) {
            (Col::Doubles(v), Col::Doubles(w)) => Col::Doubles(pick(v, w, at, other_at)),
            (Col::Integers(v), Col::Integers(w)) => Col::Integers(pick(v, w, at, other_at)),
            (Col::Texts(v), Col::Texts(w)) => Col::Texts(pick(v, w, at, other_at)),
            (Col::Integers64(v), Col::Integers64(w)) => Col::Integers64(pick(v, w, at, other_at)),
            (Col::Unheld(v) | Col::Integers(v), Col::Unheld(w) | Col::Integers(w)) => {
                Col::Unheld(pick(v, w, at, other_at))
            }
            _ => panic!("{c:?} and {other:?}"),
        }
    }

    #[test]
    fn none_takes_the_cell_of_the_fills_column_at_its_position() {
        // The rows of a full join: the rows of `x`, some twice, then the rows
        // that only `y` has, whose key is `y`'s at its own row; enough blocks
        // of texts that the threads gather some ahead.
        let n = 3 * TEXT_BLOCK + 5;
        let cols = columns(n);
        let others: Vec<Col> = columns(n + 40)
            .into_iter()
            .map(|c| match c {
                Col::Doubles(v) => Col::Doubles(v.iter().map(|d| -d).collect()),
                Col::Texts(v) => Col::Texts(v.iter().rev().copied().collect()),
                other => other,
            })
            .collect();
        let at: Vec<u32> = (0..n as u32)
            .chain(0..9)
            .chain(std::iter::repeat_n(NONE, 2 * TEXT_BLOCK + 3))
            .collect();
        let other_at: Vec<u32> = (0..at.len() as u32)
            .map(|j| (j * 7) % (n as u32 + 40))
            .collect();
        let (one, _) = run_filled(&cols, &others, &at, &other_at, 1);
        for ((new, c), other) in one.iter().zip(&cols).zip(&others) {
            assert_eq!(*new, expected_filled(c, other, &at, &other_at));
        }
        for threads in [2, 4] {
            let (news, blocks) = run_filled(&cols, &others, &at, &other_at, threads);
            assert_eq!(news, one);
            assert!(in_order(&blocks, at.len(), 1));
        }
        // `NONE` among the rows, as the fill by a column admits anywhere.
        let mixed: Vec<u32> = (0..40).map(|j| if j % 3 == 0 { NONE } else { j }).collect();
        let mixed_at: Vec<u32> = (0..40).rev().collect();
        let (news, _) = run_filled(&cols, &others, &mixed, &mixed_at, 1);
        for ((new, c), other) in news.iter().zip(&cols).zip(&others) {
            assert_eq!(*new, expected_filled(c, other, &mixed, &mixed_at));
        }
    }

    #[test]
    fn a_column_of_no_cells_takes_every_cell_from_its_fills_column() {
        // A full join of a table `x` of no rows: every row is `y`'s alone.
        let empty = columns(0);
        let others = columns(6);
        let at = vec![NONE; 6];
        let other_at: Vec<u32> = vec![5, 4, 3, 2, 1, 0];
        for threads in [1, 4] {
            let (news, _) = run_filled(&empty, &others, &at, &other_at, threads);
            for ((new, c), other) in news.iter().zip(&empty).zip(&others) {
                assert_eq!(*new, expected_filled(c, other, &at, &other_at));
            }
        }
    }

    #[test]
    fn a_column_or_a_fills_column_that_the_host_holds_in_no_array_goes_to_the_host() {
        let at: Vec<u32> = vec![1, 0, NONE, NONE];
        let other_at: Vec<u32> = vec![0, 0, 1, 0];
        let unheld = Col::Unheld(vec![10, 11, 12]);
        let held = Col::Integers(vec![20, 21]);
        // An unheld column filled from a held one, and the reverse: the host
        // gathers both.
        for (from, other, gathered) in [
            (&unheld, &held, Col::Unheld(vec![11, 10, 21, 20])),
            (&held, &unheld, Col::Integers(vec![21, 20, 11, 10])),
        ] {
            let mut host = Plain::default();
            let columns = [GatherColumn::<'_, Plain<'_>> {
                from,
                positions: GatherPositions::Rows(&at),
                fill: Some(Fill::Column {
                    column: other,
                    positions: &other_at,
                }),
            }];
            let news = gather_with(&columns, &mut host, 4, 0).unwrap();
            assert_eq!(news, [gathered]);
            assert_eq!(host.finished, 1);
        }
    }

    #[test]
    fn a_refused_new_column_is_the_refusal_of_the_gather() {
        let cols = columns(4);
        let mut host = Plain {
            allocates: Some(3),
            ..Plain::default()
        };
        let columns = [GatherColumn::<'_, Plain<'_>> {
            from: &cols[0],
            positions: GatherPositions::Rows(&[0, 1, 2, 3]),
            fill: None,
        }];
        let refused = gather(&columns, &mut host, 1).unwrap_err();
        assert!(matches!(refused, MemoryRefusal::Failed { bytes: 4, .. }));
        assert_eq!(host.finished, 0);
    }

    #[test]
    fn a_fill_of_another_storage_or_another_length_panics() {
        let cols = columns(4);
        let at: Vec<u32> = vec![1, NONE];
        let said = panic_of(|| {
            run_filled(&cols[..1], &cols[1..2], &at, &[0, 0], 1);
        });
        assert_eq!(
            said,
            "the column 0 of a gather takes its fill from a column of another storage"
        );
        let said = panic_of(|| {
            run_filled(&cols[..1], &cols[..1], &at, &[0], 1);
        });
        assert_eq!(
            said,
            "the column 0 of a gather has 1 positions of its fill's column for 2 cells"
        );
        for c in 0..4 {
            for threads in [1, 4] {
                let one = &cols[c..c + 1];
                let said = panic_of(|| {
                    run_filled(one, one, &at, &[0, 9], threads);
                });
                assert_eq!(
                    said,
                    "the column 0 of a gather takes the position 9 in its fill's column, outside its 4 cells"
                );
                let said = panic_of(|| {
                    run_filled(one, one, &at, &[0, NONE], threads);
                });
                assert_eq!(
                    said,
                    "the column 0 of a gather takes the position `NONE` in its fill's column"
                );
            }
        }
    }
}
