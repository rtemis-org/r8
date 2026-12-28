//! The order of a table's rows by key columns, the sort of `r8sort()`: the keys
//! of each column, from [`super::keys`] ([`double_keys()`], [`integer_keys()`],
//! [`logical_keys()`], [`level_keys()`], and [`text_keys()`]), and a stable
//! order of the rows by them ([`order()`]). Numbers, dates, and date-times
//! order by value, logicals from `FALSE`, factors by level, and texts by their
//! code points in UTF-8; a missing cell, `NaN` among them, comes last, also in a
//! column that descends. [`order_rows()`] orders a table's rows by its key
//! columns ([`KeyColumns`]), each read by the kind of its type
//! ([`column_keys()`]) in the direction that [`directions()`] gives it; the
//! host gathers the rows of the result.

use std::borrow::Cow;

use hashbrown::hash_map::Entry;
use hashbrown::{HashMap, HashSet};

use super::keys::{MISSING_KEY, double_key, integer_key, level_key, logical_key, text_ranks};
use crate::access::Access;
use crate::diagnostic::tables::TableRefusal;
use crate::memory::{
    MemoryRefusal, hash_bytes, try_collect, try_push, try_with_capacity, try_zeros,
};
use crate::metadata::ColumnKind;
use crate::name_index::NameIndex;
use crate::progress::{self, tick_block};
use crate::rules::key_cells::{KeyCells, KeyColumns};
use crate::rules::parallel::{over_parts, over_rows, threads_for};

/// The positions of `rows` rows in the order of `by` key columns, the first
/// foremost; rows whose keys are equal in every column stay in the order they
/// are in. `keys(j)` gives the keys of column `j`, which the order takes from
/// the last column to the first, each over the order by the columns after it.
/// The order uses up to `threads` threads, and is the same for any number.
/// Every allocation that grows with the rows is reserved, in this function and in the
/// functions of the keys, and one that the allocator refuses is
/// [`MemoryRefusal::Failed`] of [`ORDER`].
pub fn order(
    rows: usize,
    by: usize,
    threads: usize,
    mut keys: impl FnMut(usize) -> Result<Vec<u64>, MemoryRefusal>,
) -> Result<Vec<u32>, MemoryRefusal> {
    let mut at: Vec<u32> = try_collect(0..rows as u32, ORDER)?;
    for j in (0..by).rev() {
        let keys = keys(j)?;
        progress::call();
        try_sort_by_keys(&mut at, &keys, threads, ORDER)?;
        progress::call();
    }
    Ok(at)
}

/// The part of a sort's memory that orders its rows: the positions of the
/// rows, the keys of a key column, and the vectors that order them.
pub const ORDER: &str = "the order of the rows";

/// The keys of a column of doubles, dates, date-times, or civil date-times
/// that descends: every key of a value reversed, and the key of a missing cell
/// above them as in a column that ascends.
fn descend(keys: &mut [u64]) {
    keys.iter_mut().for_each(|k| *k = descended(*k));
}

/// The key `k` in a column that descends ([`descend()`]).
#[inline]
fn descended(k: u64) -> u64 {
    if k < MISSING_KEY {
        MISSING_KEY - 1 - k
    } else {
        k
    }
}

/// The keys of a column of doubles ([`double_key()`]).
pub fn double_keys(
    x: impl ExactSizeIterator<Item = f64>,
    descending: bool,
) -> Result<Vec<u64>, MemoryRefusal> {
    if descending {
        try_collect(x.map(|v| descended(double_key(v))), ORDER)
    } else {
        try_collect(x.map(double_key), ORDER)
    }
}

/// The sort's key of a cell whose key of [`super::keys`] is `key`, in a column
/// whose values have the keys `least..=least + top`: `key - least`, reversed
/// as `top - (key - least)` in a column that descends, and `top + 1` for
/// [`MISSING_KEY`] in both directions. The keys of a column lie in
/// `0..=top + 1`, which the passes over the positions order in two digits of
/// 16 bits where `top + 1` is below 2^32 ([`by_passes()`]).
#[inline]
fn compact_key(key: u64, least: u64, top: u64, descending: bool) -> u64 {
    if key == MISSING_KEY {
        top + 1
    } else if descending {
        top - (key - least)
    } else {
        key - least
    }
}

/// The keys of a column of integers of 32 bits, `i32::MIN` missing: each
/// integer's [`integer_key()`] less that of `i32::MIN + 1`, the least integer
/// that is not missing, reversed in a column that descends, and 2^32 - 1 for a
/// missing cell in both directions, so that the keys lie below 2^32 and a
/// radix pass reads two digits of 16 bits where integers of both signs meet.
pub fn integer_keys(
    x: impl ExactSizeIterator<Item = i32>,
    descending: bool,
) -> Result<Vec<u64>, MemoryRefusal> {
    let least = integer_key(i64::from(i32::MIN) + 1);
    let top = integer_key(i64::from(i32::MAX)) - least;
    let keys = x.map(|v| {
        let key = if v == i32::MIN {
            MISSING_KEY
        } else {
            integer_key(i64::from(v))
        };
        compact_key(key, least, top, descending)
    });
    try_collect(keys, ORDER)
}

/// The keys of a column of logicals, `None` missing: [`logical_key()`],
/// `FALSE` 0 and `TRUE` 1, reversed in a column that descends, and 2 for a
/// missing cell in both directions.
pub fn logical_keys(
    x: impl Iterator<Item = Option<bool>>,
    descending: bool,
) -> impl Iterator<Item = u64> {
    x.map(move |v| compact_key(logical_key(v), 0, 1, descending))
}

/// The keys of a column of the codes of a factor of `levels` levels, from 1
/// as R numbers them: [`level_key()`] less 1, reversed in a column that
/// descends, and `levels` for a missing cell and for a code outside
/// `1..=levels`, in both directions.
pub fn level_keys(
    codes: impl Iterator<Item = i32>,
    levels: usize,
    descending: bool,
) -> impl Iterator<Item = u64> {
    let top = (levels as u64).saturating_sub(1);
    codes.map(move |c| compact_key(level_key(c, levels), 1, top, descending))
}

/// The keys of a column of `rows` texts, the ranks of their code points in
/// UTF-8 ([`text_ranks()`]), each text ranked once, reversed in a column that
/// descends, and a key above every rank for a missing cell, in both
/// directions. `host_keys(start, out)`
/// writes the host's key of each cell of a block from `start`, as
/// [`crate::access::Access::text_keys()`] does: one key, other than 0, for each
/// object that holds a text, and 0 for a missing cell; it returns whether the
/// host gives keys for the block. `texts(lo, hi)` gives the texts of the cells
/// `lo..hi`, `None` where one is missing: for the one cell of each key not
/// seen before, and for each block whose keys the host does not give, whose
/// texts are then found by their bytes, in a map of `hashbrown`'s hasher.
pub fn text_keys<'t>(
    rows: usize,
    mut host_keys: impl FnMut(usize, &mut [usize]) -> bool,
    mut texts: impl FnMut(usize, usize) -> Vec<Option<Cow<'t, str>>>,
    descending: bool,
) -> Result<Vec<u64>, MemoryRefusal> {
    // Each cell's place among the texts, from 1; 0 for a missing cell. A text
    // found both by a key and by its bytes is in `distinct` twice, and takes
    // one rank.
    let mut of: Vec<u32> = try_with_capacity(rows, ORDER)?;
    let mut distinct: Vec<Cow<'t, str>> = Vec::new();
    let mut places = Places::new();
    let mut found: HashMap<Cow<'t, str>, u32> = HashMap::new();
    let mut block = vec![0usize; BLOCK.min(rows)];
    for lo in (0..rows).step_by(BLOCK) {
        tick_block();
        let hi = (lo + BLOCK).min(rows);
        let keys = &mut block[..hi - lo];
        if host_keys(lo, keys) {
            // The first cell of each key not seen before is read alone.
            for (i, &key) in keys.iter().enumerate() {
                if key == 0 {
                    of.push(0);
                    continue;
                }
                of.push(
                    places.place(key, || match texts(lo + i, lo + i + 1).pop().flatten() {
                        Some(t) => {
                            try_push(&mut distinct, t, ORDER)?;
                            Ok(distinct.len() as u32)
                        }
                        None => Ok(0),
                    })?,
                );
            }
        } else {
            for t in texts(lo, hi) {
                of.push(match t {
                    Some(t) => {
                        // Room for one more text, so that its entry never
                        // grows the map.
                        if found.len() == found.capacity() {
                            let more = found.len().max(BLOCK);
                            found.try_reserve(more).map_err(|_| MemoryRefusal::Failed {
                                part: ORDER,
                                bytes: hash_bytes(
                                    found.len() + more,
                                    std::mem::size_of::<(Cow<'t, str>, u32)>() as u64,
                                ),
                            })?;
                        }
                        match found.entry(t) {
                            Entry::Occupied(e) => *e.get(),
                            Entry::Vacant(e) => {
                                try_push(&mut distinct, e.key().clone(), ORDER)?;
                                *e.insert(distinct.len() as u32)
                            }
                        }
                    }
                    None => 0,
                });
            }
        }
    }
    drop(found);
    let (ranks, count) = text_ranks(&distinct, ORDER)?;
    let last = (count as u64).saturating_sub(1);
    let mut rank = try_with_capacity(distinct.len() + 1, ORDER)?;
    rank.push(compact_key(MISSING_KEY, 0, last, descending));
    rank.extend(
        ranks
            .into_iter()
            .map(|r| compact_key(u64::from(r), 0, last, descending)),
    );
    try_collect(of.into_iter().map(|k| rank[k as usize]), ORDER)
}

/// The cells of a block of a column of texts, whose host keys are read at once.
const BLOCK: usize = 1024;

/// The rows of a block of the cells of a key column ([`KeyColumns::cells()`]).
const CELLS: usize = 4096;

/// The direction of each key column of `by`, `true` where it descends: where
/// `descending`, which names columns of `by`, names it. A name of
/// `descending` that `by` does not hold is [`TableRefusal::DescendingNotInBy`],
/// with its place in `descending`, boxed, since the refusal is the larger of
/// the two results. Each name is found once.
pub fn directions<S: AsRef<str>>(
    by: &[S],
    descending: &[S],
) -> Result<Vec<bool>, Box<TableRefusal>> {
    let index = NameIndex::new(by.len());
    let mut down = vec![false; by.len()];
    for (at, name) in descending.iter().enumerate() {
        match index.find(name.as_ref(), |i| by[i].as_ref()).first() {
            Some(k) => down[k] = true,
            None => {
                return Err(Box::new(TableRefusal::DescendingNotInBy {
                    name: name.as_ref().to_string(),
                    by: by.iter().map(|b| b.as_ref().to_string()).collect(),
                    at: (descending.len() > 1).then_some(at as u64),
                }));
            }
        }
    }
    Ok(down)
}

/// Calls `f` with each block of the cells of the key column `k` of `columns`
/// and its rows, in the order of the rows.
fn each_block<'a, A: Access<'a>>(
    columns: &KeyColumns<'a, A>,
    k: usize,
    mut f: impl FnMut(KeyCells<'_, 'a>, usize),
) {
    for lo in (0..columns.rows).step_by(CELLS) {
        tick_block();
        let hi = (lo + CELLS).min(columns.rows);
        f(columns.cells(k, lo, hi), hi - lo);
    }
}

/// The positions of the rows of a table in the order of its key columns
/// `columns`, the first foremost, each in its direction of `descending`
/// ([`directions()`]); rows whose keys are equal in every column stay in the
/// order they are in. Each column is read by the kind of its type
/// ([`column_keys()`]), and the order uses up to `threads` threads, the same
/// order for any number.
pub fn order_rows<'a, A: Access<'a>>(
    columns: &KeyColumns<'a, A>,
    descending: &[bool],
    threads: usize,
) -> Result<Vec<u32>, MemoryRefusal> {
    if let [key] = &columns.keys[..]
        && matches!(ColumnKind::of(&key.ty), Some(ColumnKind::Character))
    {
        let texts = |lo, hi| match columns.cells(0, lo, hi) {
            KeyCells::Texts(x) => x,
            _ => vec![None; hi - lo],
        };
        if go_by_texts(columns.rows, texts) {
            return order_of_texts(columns.rows, texts, descending[0], threads);
        }
    }
    order(columns.rows, columns.keys.len(), threads, |k| {
        column_keys(columns, k, descending[k])
    })
}

/// Whether a sort by a column of texts alone orders its rows by the texts themselves
/// ([`order_of_texts()`]), or by their ranks ([`text_keys()`]), which find the place of
/// each cell's text in a map.
///
/// The map takes less time where few texts repeat over the column. With more texts it
/// takes longer than the first bytes of each text, which alone order texts that end
/// within them. The rows of longer texts that repeat are compared too, so that the map
/// takes less time for those until about as many texts are in use as the column has cells.
///
/// The texts of [`SAMPLES`] blocks at equal distances stand for the column. The first
/// bytes decide where at least half of the sample's texts are distinct. Longer texts
/// repeat no more often than where each cell takes one of as many texts as the column has
/// cells with a text: `s` cells of `n` then hold about `s² / 2n` repeats. A column of
/// fewer rows than four times the sample goes by its ranks, and so does one whose sample
/// the allocator refuses. The choice changes no order.
fn go_by_texts<'t>(rows: usize, texts: impl Fn(usize, usize) -> Vec<Option<Cow<'t, str>>>) -> bool {
    if rows < 4 * SAMPLES * BLOCK {
        return false;
    }
    let mut seen = HashSet::new();
    if seen.try_reserve(SAMPLES * BLOCK).is_err() {
        return false;
    }
    let mut present = 0;
    for i in 0..SAMPLES {
        let lo = (rows - BLOCK) / (SAMPLES - 1) * i;
        for text in texts(lo, lo + BLOCK).into_iter().flatten() {
            present += 1;
            seen.insert(text);
        }
    }
    let distinct = seen.len();
    if present == 0 || 2 * distinct < present {
        return false;
    }
    // `s² / 2n`, where the column has `n = rows · s / sample` cells with a text.
    let repeats = (present - distinct) as u64;
    if repeats * 2 * rows as u64 <= (present * SAMPLES * BLOCK) as u64 {
        return true;
    }
    let common = shared_start(seen.iter().map(|t| t.as_bytes()));
    seen.iter().all(|t| ends_in_head(&t.as_bytes()[common..]))
}

/// The number of bytes with which every one of `texts` begins; 0 of none.
fn shared_start<'t>(mut texts: impl Iterator<Item = &'t [u8]>) -> usize {
    let first = texts.next().unwrap_or_default();
    texts.fold(first.len(), |common, text| {
        let both = first[..common].iter().zip(text);
        both.take_while(|(a, b)| a == b).count()
    })
}

/// Whether the first eight bytes of `rest`, with zero bytes after its end, stand for it
/// alone. The end of a text whose last byte is zero does not show in them.
fn ends_in_head(rest: &[u8]) -> bool {
    rest.len() <= 8 && rest.last() != Some(&0)
}

/// The blocks of a column of texts that stand for it ([`go_by_texts()`]).
const SAMPLES: usize = 16;

/// The positions of `rows` rows in the order of their texts, which `texts(lo, hi)` gives
/// for the rows `lo..hi`, `None` for a missing cell: by code point, or in the reverse
/// where `descending`. Rows of equal texts stay in the order they are in, and the
/// missing cells come last in both directions, as in the order by [`text_keys()`].
///
/// The rows are ordered by the eight bytes that follow the prefix that every text
/// shares, read as one number, and the texts of one number are then compared whole: a
/// text of fewer bytes has the number of the same text followed by zero bytes. Where the
/// number stands for the whole of each text ([`ends_in_head()`]), nothing is compared.
fn order_of_texts<'t>(
    rows: usize,
    texts: impl Fn(usize, usize) -> Vec<Option<Cow<'t, str>>>,
    descending: bool,
    threads: usize,
) -> Result<Vec<u32>, MemoryRefusal> {
    let mut cells: Vec<Option<Cow<'t, str>>> = try_with_capacity(rows, ORDER)?;
    let mut at: Vec<u32> = try_with_capacity(rows, ORDER)?;
    let mut missing: Vec<u32> = Vec::new();
    for lo in (0..rows).step_by(BLOCK) {
        tick_block();
        for text in texts(lo, (lo + BLOCK).min(rows)) {
            let row = cells.len() as u32;
            match text {
                Some(_) => at.push(row),
                None => try_push(&mut missing, row, ORDER)?,
            }
            cells.push(text);
        }
    }
    let common = shared_start(cells.iter().flatten().map(|t| t.as_bytes()));
    let mut are_whole = true;
    let head = |cell: &Option<Cow<'t, str>>| {
        let rest = cell.as_ref().map_or(&[][..], |t| &t.as_bytes()[common..]);
        are_whole = are_whole && ends_in_head(rest);
        let mut head = [0u8; 8];
        let n = rest.len().min(8);
        head[..n].copy_from_slice(&rest[..n]);
        let head = u64::from_be_bytes(head);
        if descending { !head } else { head }
    };
    let heads: Vec<u64> = try_collect(cells.iter().map(head), ORDER)?;
    // The texts take more room than the numbers, and the order by these needs none of them.
    if are_whole {
        cells = Vec::new();
    }
    progress::call();
    try_sort_by_keys(&mut at, &heads, threads, ORDER)?;
    progress::call();
    let text = |row: u32| cells[row as usize].as_deref().unwrap_or_default();
    let same_head = |&a: &u32, &b: &u32| heads[a as usize] == heads[b as usize];
    // The order by the numbers leaves the rows of one number as they are.
    let compared = if are_whole { &mut [] } else { &mut at[..] };
    for run in compared.chunk_by_mut(same_head) {
        if run.len() > 1 {
            tick_block();
            // The row decides last, in place of a stable sort, which allocates.
            run.sort_unstable_by(|&a, &b| {
                let order = text(a).cmp(text(b));
                let order = if descending { order.reverse() } else { order };
                order.then(a.cmp(&b))
            });
        }
    }
    // `at` has room for every row.
    at.extend(missing);
    Ok(at)
}

/// The keys of the key column `k` of `columns` in the order of `r8sort()`, by
/// the kind of its type ([`ColumnKind`]), the declared type of a declared
/// column: the keys of integers ([`integer_keys()`]), of doubles
/// ([`double_keys()`]), of logicals, of the codes of a factor by its levels,
/// of texts by their code points ([`text_keys()`]), and of the days or the
/// microseconds of dates, date-times, and civil date-times, reversed in a
/// column that descends. A column of integers or doubles that the host holds
/// as one array is read from it, and every other column by blocks of cells
/// ([`KeyColumns::cells()`]), an ALTREP vector by regions.
pub fn column_keys<'a, A: Access<'a>>(
    columns: &KeyColumns<'a, A>,
    k: usize,
    descending: bool,
) -> Result<Vec<u64>, MemoryRefusal> {
    let rows = columns.rows;
    let kind = ColumnKind::of(&columns.keys[k].ty).expect("a key column has a column type");
    match kind {
        ColumnKind::Integer => {
            if let Some(x) = columns.integers(k) {
                return integer_keys(x.iter().copied(), descending);
            }
            let mut ints: Vec<i32> = try_with_capacity(rows, ORDER)?;
            each_block(columns, k, |cells, n| match cells {
                KeyCells::Integers(x) => ints.extend_from_slice(x),
                // A double of an integer column is whole; a missing one is NaN.
                KeyCells::Numbers(x) => ints.extend(
                    x.iter()
                        .map(|&v| if v.is_nan() { i32::MIN } else { v as i32 }),
                ),
                _ => ints.resize(ints.len() + n, i32::MIN),
            });
            integer_keys(ints.into_iter(), descending)
        }
        ColumnKind::Double => {
            if let Some(x) = columns.doubles(k) {
                return double_keys(x.iter().copied(), descending);
            }
            let mut out: Vec<u64> = try_with_capacity(rows, ORDER)?;
            each_block(columns, k, |cells, n| match cells {
                KeyCells::Numbers(x) => out.extend(x.iter().map(|&v| double_key(v))),
                _ => out.resize(out.len() + n, MISSING_KEY),
            });
            if descending {
                descend(&mut out);
            }
            Ok(out)
        }
        ColumnKind::Logical => {
            let mut out: Vec<u64> = try_with_capacity(rows, ORDER)?;
            each_block(columns, k, |cells, n| match cells {
                KeyCells::Logicals(x) => out.extend(logical_keys(
                    x.iter().map(|&v| (v < 2).then_some(v == 1)),
                    descending,
                )),
                _ => out.resize(out.len() + n, compact_key(MISSING_KEY, 0, 1, descending)),
            });
            Ok(out)
        }
        ColumnKind::Factor { .. } => {
            let held = columns.levels(k).unwrap_or_default();
            let declared = (columns.keys[k].ty.factor_parts()).and_then(|(levels, _)| levels);
            // The code of each held level among the declared levels, where
            // the host holds them in another order, as JSON holds the levels
            // of its data; R holds a closed factor's declared levels.
            let recode: Option<Vec<i32>> = declared
                .filter(|d| !d.iter().map(|l| &**l).eq(held.iter().map(|l| l.as_ref())))
                .map(|d| {
                    let index = NameIndex::new(d.len());
                    held.iter()
                        .map(|l| {
                            index
                                .find(l, |i| &*d[i])
                                .first()
                                .map_or(i32::MIN, |p| p as i32 + 1)
                        })
                        .collect()
                });
            let levels = declared.map_or(held.len(), <[_]>::len);
            let code = |c: i32| match &recode {
                Some(r) if c >= 1 && c as usize <= r.len() => r[c as usize - 1],
                Some(_) => i32::MIN,
                None => c,
            };
            let mut out: Vec<u64> = try_with_capacity(rows, ORDER)?;
            each_block(columns, k, |cells, n| match cells {
                KeyCells::Codes(x) => {
                    out.extend(level_keys(x.iter().map(|&c| code(c)), levels, descending))
                }
                _ => out.extend(level_keys(
                    std::iter::repeat_n(i32::MIN, n),
                    levels,
                    descending,
                )),
            });
            Ok(out)
        }
        ColumnKind::Character => text_keys(
            rows,
            |lo, out| columns.text_keys(k, lo, out),
            |lo, hi| match columns.cells(k, lo, hi) {
                KeyCells::Texts(x) => x,
                _ => vec![None; hi - lo],
            },
            descending,
        ),
        ColumnKind::Date | ColumnKind::DateTime | ColumnKind::CivilDatetime => {
            // A host's array of days or seconds orders as the instants do:
            // the validation refuses a fraction of a day, a fraction of a
            // microsecond, and `NaN`.
            if let Some(x) = columns.instant_doubles(k) {
                return double_keys(x.iter().copied(), descending);
            }
            let mut out: Vec<u64> = try_with_capacity(rows, ORDER)?;
            each_block(columns, k, |cells, n| match cells {
                KeyCells::Instants(x) => out.extend(x.iter().map(|&t| {
                    if t == i64::MIN {
                        MISSING_KEY
                    } else {
                        integer_key(t)
                    }
                })),
                _ => out.resize(out.len() + n, MISSING_KEY),
            });
            if descending {
                descend(&mut out);
            }
            Ok(out)
        }
    }
}

/// The places of the texts of a column by the host's keys of their objects, such as
/// the addresses at which R keeps one object for each text of one encoding.
struct Places {
    /// A key and one more than its place; a key of 0 is free.
    held: Vec<(usize, u32)>,
    shift: u32,
    used: usize,
}

impl Places {
    fn new() -> Places {
        Places {
            held: vec![(0, 0); 1 << 10],
            shift: 64 - 10,
            used: 0,
        }
    }

    /// The slot of `key`: its own, or the free one where it goes.
    fn slot(&self, key: usize) -> usize {
        // An address is a multiple of 8; the product spreads its bits.
        let mut at = ((key as u64 >> 3).wrapping_mul(0x9e37_79b9_7f4a_7c15) >> self.shift) as usize;
        while self.held[at].0 != key && self.held[at].0 != 0 {
            at = (at + 1) & (self.held.len() - 1);
        }
        at
    }

    /// The place of `key`, which `new` gives where there is none.
    fn place(
        &mut self,
        key: usize,
        new: impl FnOnce() -> Result<u32, MemoryRefusal>,
    ) -> Result<u32, MemoryRefusal> {
        let at = self.slot(key);
        if self.held[at].0 == key {
            return Ok(self.held[at].1);
        }
        let place = new()?;
        self.held[at] = (key, place);
        self.used += 1;
        if self.used * 2 > self.held.len() {
            let grown = try_zeros(self.held.len() * 4, ORDER)?;
            let old = std::mem::replace(&mut self.held, grown);
            self.shift -= 2;
            for (k, v) in old.into_iter().filter(|(k, _)| *k != 0) {
                let at = self.slot(k);
                self.held[at] = (k, v);
            }
        }
        Ok(place)
    }
}

/// The rows above which more than one thread takes part in an order.
const ROWS_FOR_THREADS: usize = 1 << 19;

/// The bytes that [`try_sort_by_keys()`] allocates at most to order `rows`
/// positions on `threads` threads: two vectors of a key and a position, 16
/// bytes each with their padding, and the counts of the digits, 256 KiB for a
/// pass and 192 KiB for each range of a move to the buckets on several threads.
pub(crate) fn sort_bytes(rows: u64, threads: usize) -> u64 {
    let pair = std::mem::size_of::<(u64, u32)>() as u64;
    rows.saturating_mul(2 * pair)
        .saturating_add((1 << 18) + (threads as u64).saturating_mul(3 << 16))
}

/// Whether [`try_sort_by_keys()`] orders `rows` positions, whose keys differ from
/// the first in the bits `differ`, by its passes over the positions
/// ([`sort_part()`]): below 2^16 positions, or keys that differ in at most two
/// digits of 16 bits.
pub(crate) fn by_passes(rows: usize, differ: u64) -> bool {
    let digits = (0..64)
        .step_by(16)
        .filter(|s| (differ >> s) as u16 != 0)
        .count();
    rows < 1 << 16 || digits <= 2
}

/// The bytes that [`try_sort_by_keys()`] allocates at most to order `rows`
/// positions by its passes over them ([`by_passes()`]): a vector of
/// positions, 4 bytes each, and the counts of a pass, 256 KiB.
pub(crate) fn passes_bytes(rows: u64) -> u64 {
    rows.saturating_mul(4).saturating_add(1 << 18)
}

/// Orders the positions `at` by `keys`, and leaves those of one key in the order they
/// are in; above [`ROWS_FOR_THREADS`] positions, on the ranges of rows of `threads`
/// threads ([`over_rows()`]), which move the pairs of a key and a position to the
/// buckets of their first digit and then order the buckets that start in each range.
/// The order is the same for any number of threads. A vector that the
/// allocator refuses is the refusal [`MemoryRefusal::Failed`] of `part`: of
/// the pairs or of the positions of [`sort_part()`], it leaves `at` unchanged,
/// and of the counts of a later pass of [`sort_part()`], it leaves `at` the
/// same positions in the order of the passes before.
pub(crate) fn try_sort_by_keys(
    at: &mut Vec<u32>,
    keys: &[u64],
    threads: usize,
    part: &'static str,
) -> Result<(), MemoryRefusal> {
    sort_with(
        at,
        keys,
        threads,
        |n| try_zeros(n, part),
        |n| try_zeros(n, part),
    )
}

/// [`try_sort_by_keys()`], whose vectors of pairs `pairs_of` allocates and whose
/// vectors of positions and of counts of [`sort_part()`] `u32s_of` allocates.
fn sort_with(
    at: &mut Vec<u32>,
    keys: &[u64],
    threads: usize,
    pairs_of: impl Fn(usize) -> Result<Vec<(u64, u32)>, MemoryRefusal>,
    u32s_of: impl Fn(usize) -> Result<Vec<u32>, MemoryRefusal>,
) -> Result<(), MemoryRefusal> {
    let Some(&first) = at.first() else {
        return Ok(());
    };
    // Keys in order keep their positions, and keys in strictly reverse order,
    // which hold no tie, take theirs reversed.
    match in_order(at, keys) {
        Some(true) => return Ok(()),
        Some(false) => {
            at.reverse();
            return Ok(());
        }
        None => {}
    }
    let first = keys[first as usize];
    let differ = keys.iter().fold(0u64, |d, &k| d | (k ^ first));
    // Passes over the positions, of which each reads a key far from the last, serve
    // keys that differ in few bits. For others, the keys are moved along.
    if by_passes(at.len(), differ) {
        return sort_part(at, keys, u32s_of);
    }
    let threads = if at.len() >= ROWS_FOR_THREADS {
        threads
    } else {
        1
    };
    let n = at.len();
    let mut pairs = pairs_of(n)?;
    let mut spare = pairs_of(n)?;
    over_parts(&mut pairs, threads, |lo, part, _| {
        for (p, &k) in part.iter_mut().zip(&at[lo..]) {
            *p = (keys[k as usize], k);
        }
    });
    // The pairs by the buckets of their first digit, in `data`.
    let (bounds, mut data, mut scratch) = if threads_for(n, threads) > 1 {
        (to_first_digit(&pairs, &mut spare, threads), spare, pairs)
    } else {
        (by_first_digit(&mut pairs, &mut spare), pairs, spare)
    };
    // The buckets of the first digit are apart: each range orders the buckets
    // that start in it.
    let shared = Pairs(data.as_mut_ptr(), scratch.as_mut_ptr());
    let shared = &shared;
    let bounds = &bounds;
    over_rows(n, threads, |lo, hi, _| {
        let from = bounds.partition_point(|&b| b < lo);
        for w in bounds[from..].windows(2).take_while(|w| w[0] < hi) {
            let (a, b) = (w[0], w[1]);
            if b > a {
                // SAFETY: the bucket `a..b` starts in this range, and no other
                // range reads or writes it.
                let (part, scratch) = unsafe {
                    (
                        std::slice::from_raw_parts_mut(shared.0.add(a), b - a),
                        std::slice::from_raw_parts_mut(shared.1.add(a), b - a),
                    )
                };
                sort_bucket(part, scratch);
            }
        }
    });
    drop(scratch);
    let data = &data;
    over_parts(at, threads, |lo, part, _| {
        for (to, &(_, k)) in part.iter_mut().zip(&data[lo..]) {
            *to = k;
        }
    });
    Ok(())
}

/// Whether the keys of the positions `at` never decrease (`Some(true)`) or
/// always decrease (`Some(false)`) from the first position to the last; read
/// until both fail, which for keys in no order is within the first positions.
fn in_order(at: &[u32], keys: &[u64]) -> Option<bool> {
    let (mut up, mut down) = (true, true);
    for w in at.windows(2) {
        let (a, b) = (keys[w[0] as usize], keys[w[1] as usize]);
        up &= a <= b;
        down &= a > b;
        if !(up || down) {
            return None;
        }
    }
    Some(up)
}

/// The pairs being ordered and their scratch, which the ranges of an order share.
struct Pairs(*mut (u64, u32), *mut (u64, u32));
// SAFETY: each range reads and writes the buckets that start in it alone.
unsafe impl Sync for Pairs {}

/// Writes `pairs` into `out` by the buckets of the highest bits in which their
/// keys differ, in the order they are in, on the ranges of rows of `threads`
/// threads, and gives the bounds of the buckets, as [`by_first_digit()`] does on
/// one: each range counts its digits, then writes its pairs of each digit after
/// those of the ranges before it.
fn to_first_digit(pairs: &[(u64, u32)], out: &mut [(u64, u32)], threads: usize) -> Vec<usize> {
    let n = pairs.len();
    let first = pairs.first().map_or(0, |p| p.0);
    let differ = over_rows(n, threads, |lo, hi, _| {
        pairs[lo..hi].iter().fold(0u64, |d, p| d | (p.0 ^ first))
    })
    .into_iter()
    .fold(0u64, |a, b| a | b);
    if differ == 0 {
        out.copy_from_slice(pairs);
        return vec![0, n];
    }
    let bits = (usize::BITS - n.leading_zeros()).clamp(8, 16) - 3;
    let shift = (64 - differ.leading_zeros()).saturating_sub(bits);
    let mask = (1u64 << bits) - 1;
    let digit = |k: u64| ((k >> shift) & mask) as usize;
    let size = 1usize << bits;
    // The first row of each range, and its count of each digit.
    let counts = over_rows(n, threads, |lo, hi, _| {
        let mut c = vec![0usize; size];
        pairs[lo..hi].iter().for_each(|p| c[digit(p.0)] += 1);
        (lo, c)
    });
    let mut bounds = vec![0usize; size + 1];
    for (_, c) in &counts {
        for (b, &k) in c.iter().enumerate() {
            bounds[b + 1] += k;
        }
    }
    for i in 1..bounds.len() {
        bounds[i] += bounds[i - 1];
    }
    let mut next = bounds[..size].to_vec();
    let mut starts = Vec::with_capacity(counts.len());
    for (lo, c) in &counts {
        starts.push((*lo, next.clone()));
        for (to, &k) in next.iter_mut().zip(c) {
            *to += k;
        }
    }
    /// The pairs by digit, which the ranges share.
    struct Out(*mut (u64, u32));
    // SAFETY: each range writes the places of its own pairs, which the counts
    // of the ranges before it set apart.
    unsafe impl Sync for Out {}
    let o = Out(out.as_mut_ptr());
    let o = &o;
    let starts = &starts;
    // The ranges of `over_rows()` are the same for the same rows and threads.
    over_rows(n, threads, |lo, hi, _| {
        let at = starts.partition_point(|s| s.0 < lo);
        let mut next = starts[at].1.clone();
        for p in &pairs[lo..hi] {
            let to = &mut next[digit(p.0)];
            // SAFETY: `*to` lies in the places of this range's pairs of the
            // digit, within `out`.
            unsafe { *o.0.add(*to) = *p };
            *to += 1;
        }
    });
    bounds
}

/// Moves pairs to the buckets of the highest bits in which their keys differ, in the
/// order they are in, and gives the bounds of the buckets.
fn by_first_digit(pairs: &mut [(u64, u32)], spare: &mut [(u64, u32)]) -> Vec<usize> {
    let first = pairs.first().map_or(0, |p| p.0);
    let differ = pairs.iter().fold(0u64, |d, p| d | (p.0 ^ first));
    if differ == 0 {
        return vec![0, pairs.len()];
    }
    let bits = (usize::BITS - pairs.len().leading_zeros()).clamp(8, 16) - 3;
    let shift = (64 - differ.leading_zeros()).saturating_sub(bits);
    let mask = (1u64 << bits) - 1;
    let digit = |k: u64| ((k >> shift) & mask) as usize;
    let mut bounds = vec![0usize; (1 << bits) + 1];
    pairs.iter().for_each(|p| bounds[digit(p.0) + 1] += 1);
    for i in 1..bounds.len() {
        bounds[i] += bounds[i - 1];
    }
    let mut next = bounds.clone();
    for p in pairs.iter() {
        let to = &mut next[digit(p.0)];
        spare[*to] = *p;
        *to += 1;
    }
    pairs.copy_from_slice(spare);
    bounds
}

/// Orders pairs by their keys, and leaves those of one key in the order they are in.
fn sort_bucket(pairs: &mut [(u64, u32)], spare: &mut [(u64, u32)]) {
    tick_block();
    if pairs.len() < 1 << 10 {
        pairs.sort_by_key(|p| p.0);
        return;
    }
    if pairs.windows(2).all(|w| w[0].0 <= w[1].0) {
        return;
    }
    for w in by_first_digit(pairs, spare).windows(2) {
        sort_bucket(&mut pairs[w[0]..w[1]], &mut spare[w[0]..w[1]]);
    }
}

/// Orders the positions `at` by `keys` in one thread by [`sort_part()`]'s
/// passes, and leaves those of one key in the order they are in: the order of
/// the numbers of [`text_ranks()`], whose working memory is 4 bytes a position
/// beside `at` and the counts of a pass. A vector that the allocator refuses
/// is the refusal [`MemoryRefusal::Failed`] of `part`.
pub(crate) fn sort_by_passes(
    at: &mut Vec<u32>,
    keys: &[u64],
    part: &'static str,
) -> Result<(), MemoryRefusal> {
    sort_part(at, keys, |n| try_zeros(n, part))
}

/// Orders positions by their keys, as [`try_sort_by_keys()`], in one thread: by one pass
/// per 16 bits in which the keys differ, over the vector of positions and the
/// counts of each pass that `u32s_of` allocates.
fn sort_part(
    at: &mut Vec<u32>,
    keys: &[u64],
    u32s_of: impl Fn(usize) -> Result<Vec<u32>, MemoryRefusal>,
) -> Result<(), MemoryRefusal> {
    const BITS: u32 = 16;
    // The counts of a pass cost more than the comparisons of a short vector.
    if at.len() < 1 << 12 {
        at.sort_by_key(|&k| keys[k as usize]);
        return Ok(());
    }
    let first = keys[at[0] as usize];
    let differ = at.iter().fold(0u64, |d, &k| d | (keys[k as usize] ^ first));
    let mut next = u32s_of(at.len())?;
    for shift in (0..64).step_by(BITS as usize) {
        if (differ >> shift) as u16 == 0 {
            continue;
        }
        let digit = |k: u32| (keys[k as usize] >> shift) as u16 as usize;
        let mut count = u32s_of(1 << BITS)?;
        at.iter().for_each(|&k| count[digit(k)] += 1);
        let mut from = 0u32;
        for c in &mut count {
            from += std::mem::replace(c, from);
        }
        for &k in at.iter() {
            let c = &mut count[digit(k)];
            next[*c as usize] = k;
            *c += 1;
        }
        std::mem::swap(at, &mut next);
        progress::call();
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The order of `rows` rows by one column of the keys `keys`.
    fn by_one(rows: usize, threads: usize, keys: Vec<u64>) -> Vec<u32> {
        order(rows, 1, threads, |_| Ok(keys.clone())).unwrap()
    }

    /// The order of `keys` by a stable sort of the standard library.
    fn reference(keys: &[u64]) -> Vec<u32> {
        let mut at: Vec<u32> = (0..keys.len() as u32).collect();
        at.sort_by_key(|&k| keys[k as usize]);
        at
    }

    /// Every kind of double, in columns of several lengths, for the loop over a
    /// column compiles to vectors and a rest.
    #[test]
    fn the_keys_of_doubles_order_every_kind_of_cell_in_both_directions() {
        let na = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
        let inf = f64::INFINITY;
        // By rank: a cell and the next have one rank where they are equal.
        let ranked = [
            (-inf, 0),
            (f64::MIN, 1),
            (-1.5, 2),
            (-5e-324, 3),
            (-0.0, 4),
            (0.0, 4),
            (5e-324, 5),
            (2.0, 6),
            (f64::MAX, 7),
            (inf, 8),
        ];
        let last = [(f64::NAN, 100), (-f64::NAN, 100), (na, 100)];
        for n in 1..60 {
            let cells: Vec<(f64, i32)> = (0..n)
                .map(|i| *ranked.iter().chain(&last).nth(i * 5 % 13).unwrap())
                .collect();
            for descending in [false, true] {
                let keys = double_keys(cells.iter().map(|c| c.0), descending).unwrap();
                // The missing cells, `NaN` among them, are last in both directions.
                let rank = |r: i32| if descending && r < 100 { -r } else { r };
                for (a, x) in keys.iter().zip(&cells) {
                    for (b, y) in keys.iter().zip(&cells) {
                        assert_eq!(a.cmp(b), rank(x.1).cmp(&rank(y.1)), "{x:?} and {y:?}");
                    }
                }
            }
        }
    }

    #[test]
    fn the_bytes_of_an_order_bound_its_two_vectors_of_pairs() {
        let mut s = 0x2545_f491_4f6c_dd1du64;
        let n = 1usize << 17;
        let keys: Vec<u64> = (0..n)
            .map(|_| {
                s ^= s << 13;
                s ^= s >> 7;
                s ^= s << 17;
                s
            })
            .collect();
        for threads in [1, 4] {
            let mut at: Vec<u32> = (0..n as u32).collect();
            let asked = std::cell::Cell::new(0u64);
            sort_with(
                &mut at,
                &keys,
                threads,
                |m| {
                    asked.set(asked.get() + crate::memory::bytes(m as u64, 16));
                    Ok(vec![(0, 0); m])
                },
                |m| Ok(vec![0; m]),
            )
            .unwrap();
            assert_eq!(at, reference(&keys));
            assert_eq!(std::mem::size_of::<(u64, u32)>(), 16);
            assert_eq!(asked.get(), 2 * 16 * n as u64);
            let counts = (1 << 18) + threads as u64 * (3 << 16);
            assert_eq!(sort_bytes(n as u64, threads), asked.get() + counts);
        }
        // A refusal of the pairs leaves the positions unchanged.
        let mut at: Vec<u32> = (0..n as u32).collect();
        let refused = MemoryRefusal::Failed {
            part: "the pairs",
            bytes: 1,
        };
        assert_eq!(
            sort_with(
                &mut at,
                &keys,
                1,
                |_| Err(refused.clone()),
                |m| Ok(vec![0; m])
            ),
            Err(refused)
        );
        assert!(at.iter().enumerate().all(|(i, &r)| r == i as u32));
    }

    #[test]
    fn a_refusal_of_the_passes_over_the_positions_returns_the_positions() {
        // Keys that differ in two digits of 16 bits take the passes over the
        // positions ([`sort_part()`]), whose refusal of the positions leaves
        // them unchanged and whose refusal of the counts of the second pass
        // leaves them the same positions in the order of the first.
        let mut s = 0x2545_f491_4f6c_dd1du64;
        let n = 1usize << 17;
        let narrow: Vec<u64> = (0..n)
            .map(|_| {
                s ^= s << 13;
                s ^= s >> 7;
                s ^= s << 17;
                s >> 32
            })
            .collect();
        let refused = MemoryRefusal::Failed {
            part: "the positions",
            bytes: 1,
        };
        let mut at: Vec<u32> = (0..n as u32).collect();
        assert_eq!(
            sort_with(
                &mut at,
                &narrow,
                4,
                |_| Ok(Vec::new()),
                |_| Err(refused.clone())
            ),
            Err(refused.clone())
        );
        assert!(at.iter().enumerate().all(|(i, &r)| r == i as u32));
        let calls = std::cell::Cell::new(0);
        let third_refused = |m| {
            calls.set(calls.get() + 1);
            if calls.get() == 3 {
                Err(refused.clone())
            } else {
                Ok(vec![0; m])
            }
        };
        assert_eq!(
            sort_with(&mut at, &narrow, 4, |_| Ok(Vec::new()), third_refused),
            Err(refused)
        );
        assert!(
            at.windows(2)
                .all(|w| narrow[w[0] as usize] as u16 <= narrow[w[1] as usize] as u16)
        );
        at.sort_unstable();
        assert!(at.iter().enumerate().all(|(i, &r)| r == i as u32));
        let mut whole: Vec<u32> = (0..n as u32).collect();
        assert!(try_sort_by_keys(&mut whole, &narrow, 4, "the positions").is_ok());
        assert_eq!(whole, reference(&narrow));
    }

    #[test]
    fn numbers_order_by_value_then_the_missing_cells_in_both_directions() {
        let na = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
        let x = [2.0, na, f64::NAN, -0.0, -1.0, 0.0, f64::INFINITY];
        let up = by_one(x.len(), 1, double_keys(x.into_iter(), false).unwrap());
        assert_eq!(up, [4, 3, 5, 0, 6, 1, 2]);
        let down = by_one(x.len(), 1, double_keys(x.into_iter(), true).unwrap());
        assert_eq!(down, [6, 0, 3, 5, 4, 1, 2]);
        let i = [3, i32::MIN, -2, 0, i32::MAX, i32::MIN + 1];
        assert_eq!(
            by_one(i.len(), 1, integer_keys(i.into_iter(), false).unwrap()),
            [5, 2, 3, 0, 4, 1]
        );
        assert_eq!(
            by_one(i.len(), 1, integer_keys(i.into_iter(), true).unwrap()),
            [4, 0, 3, 2, 5, 1]
        );
        let l = [Some(true), None, Some(false)];
        assert_eq!(
            by_one(3, 1, logical_keys(l.into_iter(), false).collect()),
            [2, 0, 1]
        );
        assert_eq!(
            by_one(3, 1, logical_keys(l.into_iter(), true).collect()),
            [0, 2, 1]
        );
        let f = [2, i32::MIN, 1, 3];
        assert_eq!(
            by_one(4, 1, level_keys(f.into_iter(), 3, false).collect()),
            [2, 0, 3, 1]
        );
        assert_eq!(
            by_one(4, 1, level_keys(f.into_iter(), 3, true).collect()),
            [3, 0, 2, 1]
        );
    }

    #[test]
    fn texts_order_by_code_points_by_the_host_keys_or_by_their_bytes() {
        let x = [
            Some("b"),
            None,
            Some("a"),
            Some("b"),
            Some("\u{e9}"),
            Some("B"),
        ];
        // The host's key of each text: one object for each distinct text.
        let key = |t: Option<&str>| t.map_or(0, |t| 8 * (1 + t.len() + t.as_bytes()[0] as usize));
        let by_host = |start: usize, out: &mut [usize]| {
            for (o, t) in out.iter_mut().zip(&x[start..]) {
                *o = key(*t);
            }
            true
        };
        let text = |lo: usize, hi: usize| x[lo..hi].iter().map(|t| t.map(Cow::Borrowed)).collect();
        let up = text_keys(x.len(), by_host, text, false).unwrap();
        assert_eq!(by_one(x.len(), 1, up.clone()), [5, 2, 0, 3, 4, 1]);
        let bytes = text_keys(x.len(), |_, _| false, text, false).unwrap();
        assert_eq!(bytes, up);
        let down = text_keys(x.len(), by_host, text, true).unwrap();
        assert_eq!(by_one(x.len(), 1, down.clone()), [4, 0, 3, 2, 5, 1]);
    }

    /// The order by the texts themselves is the order by their ranks, in both directions
    /// and on any number of threads: over texts with and without a shared prefix, that
    /// share their first eight bytes, that end within them, that hold or end with U+0000, that
    /// repeat, and that are missing.
    #[test]
    fn texts_order_by_themselves_as_by_their_ranks() {
        let shapes: [&dyn Fn(u64) -> String; 9] = [
            &|r| format!("n{r}"),
            &|r| format!("a shared start {}", r % 5000),
            &|r| format!("{}same8byt{}", ["", "x"][r as usize % 2], r % 3000),
            &|r| ["", "a", "a\0", "a\0\0", "a\0b", "ab", "\0"][r as usize % 7].to_string(),
            &|r| format!("a\0{}", "\0".repeat(r as usize % 12)),
            // Texts that end within eight bytes after the shared ones, and a character of
            // two bytes at the eighth byte.
            &|r| format!("note {}", r % 3000),
            &|r| ["", "a", "ab", "é", "12345678", "1234567"][r as usize % 6].to_string(),
            &|r| {
                format!(
                    "{}{}",
                    ["1234567", "123456"][r as usize % 2],
                    ["é", "è"][r as usize % 3 % 2]
                )
            },
            &|r| char::from_u32(0x61 + (r % 0x9000) as u32).map_or("z".into(), String::from),
        ];
        let mut s = 0x2545_f491_4f6c_dd1du64;
        let mut next = || {
            s ^= s << 13;
            s ^= s >> 7;
            s ^= s << 17;
            s >> 11
        };
        for (k, shape) in shapes.iter().enumerate() {
            for (rows, some_missing) in [
                (0, false),
                (1, true),
                (900, true),
                (70_000, false),
                (70_000, true),
            ] {
                let cells: Vec<Option<String>> = (0..rows)
                    .map(|_| (!some_missing || next() % 9 > 0).then(|| shape(next())))
                    .collect();
                let texts = |lo: usize, hi: usize| -> Vec<Option<Cow<'_, str>>> {
                    let part = cells[lo..hi].iter();
                    part.map(|t| t.as_deref().map(Cow::Borrowed)).collect()
                };
                for descending in [false, true] {
                    let keys = text_keys(rows, |_, _| false, texts, descending).unwrap();
                    for threads in [1, 4] {
                        let made = order_of_texts(rows, texts, descending, threads).unwrap();
                        let case = (k, rows, some_missing, descending, threads);
                        assert!(made == reference(&keys), "{case:?}");
                    }
                }
            }
        }
        let all_missing = order_of_texts(3, |lo, hi| vec![None; hi - lo], true, 1);
        assert_eq!(all_missing.unwrap(), [0, 1, 2]);
    }

    #[test]
    fn the_repeats_of_a_sample_decide() {
        let rows = 4 * SAMPLES * BLOCK;
        let ending = |end: &'static str, rows: usize, f: &dyn Fn(usize) -> Option<usize>| {
            go_by_texts(rows, |lo, hi| {
                let text = |i| f(i).map(|k| Cow::Owned(format!("{end}{k}{end}")));
                (lo..hi).map(text).collect()
            })
        };
        let of = |rows, f: &dyn Fn(usize) -> Option<usize>| ending(" of nine bytes", rows, f);
        assert!(of(rows, &|i| Some(i)));
        assert!(!of(rows - 1, &|i| Some(i)));
        assert!(!of(rows, &|i| Some(i % 20)));
        assert!(!of(rows, &|_| None));
        // Missing cells do not count as repeats.
        assert!(of(rows, &|i| (i % 5 == 0).then_some(i)));
        // Each cell takes one of `count` texts, of which a sample repeats few.
        let one_of = |count: u64| {
            move |i: usize| {
                let mixed = (i as u64 + 1).wrapping_mul(0x9E37_79B9_7F4A_7C15);
                let mixed = (mixed ^ (mixed >> 29)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
                Some(((mixed ^ (mixed >> 32)) % count) as usize)
            }
        };
        for (count, is_direct) in [(50_000, false), (300_000, false), (100_000_000, true)] {
            assert_eq!(of(1_000_000, &one_of(count)), is_direct, "{count}");
        }
        // Texts that end within their first eight bytes go by them from the texts of which
        // half of the sample is distinct.
        for (count, is_direct) in [(40, false), (5_000, false), (50_000, true)] {
            assert_eq!(ending("", 1_000_000, &one_of(count)), is_direct, "{count}");
        }
        assert!(!ending("\0", 1_000_000, &one_of(50_000)));
        // The first rows alone would mislead.
        assert!(!of(rows, &|i| Some(if i < 4096 { i } else { 1 })));
    }

    /// The table `name` of the columns `columns`, each `(name, type)`, each
    /// with missing cells: a factor type with `missing`, another in an option.
    fn def(name: &str, columns: &[(&str, serde_json::Value)]) -> crate::ir::TableDef {
        let columns: Vec<serde_json::Value> = columns
            .iter()
            .map(|(n, t)| {
                let mut ty = serde_json::json!({"kind": "option", "inner": t});
                if t["kind"] == "factor" {
                    ty = t.clone();
                    ty["missing"] = true.into();
                }
                serde_json::json!({"name": n, "type": ty})
            })
            .collect();
        crate::ir::json::test_support::from_value(
            serde_json::json!({"name": name, "version": 1, "columns": columns}),
            &crate::rules::NoLookup,
        )
        .unwrap()
    }

    /// The order of the rows of `value`, a value of `def`, by `by`, the columns
    /// of `down` descending.
    fn rows_of(
        def: &crate::ir::TableDef,
        value: &serde_json::Value,
        by: &[&str],
        down: &[&str],
    ) -> Vec<u32> {
        let columns =
            crate::rules::key_cells::key_columns(crate::access::Json::new(value), def, by).unwrap();
        order_rows(&columns, &directions(by, down).unwrap(), 1).unwrap()
    }

    #[test]
    fn each_kind_of_key_column_orders_by_its_declared_type() {
        use serde_json::json;
        let t = def(
            "Kinds",
            &[
                ("i", json!({"kind": "integer"})),
                ("d", json!({"kind": "double", "nan": true})),
                ("l", json!({"kind": "logical"})),
                ("f", json!({"kind": "factor", "levels": ["z", "a"]})),
                ("s", json!({"kind": "character"})),
                ("day", json!({"kind": "date"})),
                ("at", json!({"kind": "posixct", "zone": "UTC"})),
            ],
        );
        let v = json!({
            "$length": 6,
            "i": [3, null, -1, 3, 0, -1],
            "d": [0.5, "NaN", null, -0.0, 0.0, -2.0],
            "l": [true, null, false, true, false, null],
            "f": ["a", "z", null, "a", "z", "a"],
            "s": ["b", null, "a", "\u{e9}", "B", "a"],
            "day": ["2026-01-02", null, "1969-12-31", "2026-01-02", "2026-01-01", null],
            "at": ["2026-01-02T00:00:00.000001Z", "2026-01-02T00:00:00.000000Z", null, "1969-12-31T23:59:59.999999Z", "2026-01-02T00:00:00.000001Z", null]
        });
        // Ties keep their order; a missing cell comes last, `NaN` among them, in
        // both directions; `-0` and `0` are one key; a factor orders by its
        // levels; texts by their code points.
        assert_eq!(rows_of(&t, &v, &["i"], &[]), [2, 5, 4, 0, 3, 1]);
        assert_eq!(rows_of(&t, &v, &["i"], &["i"]), [0, 3, 4, 2, 5, 1]);
        assert_eq!(rows_of(&t, &v, &["d"], &[]), [5, 3, 4, 0, 1, 2]);
        assert_eq!(rows_of(&t, &v, &["d"], &["d"]), [0, 3, 4, 5, 1, 2]);
        assert_eq!(rows_of(&t, &v, &["l"], &[]), [2, 4, 0, 3, 1, 5]);
        assert_eq!(rows_of(&t, &v, &["l"], &["l"]), [0, 3, 2, 4, 1, 5]);
        assert_eq!(rows_of(&t, &v, &["f"], &[]), [1, 4, 0, 3, 5, 2]);
        assert_eq!(rows_of(&t, &v, &["f"], &["f"]), [0, 3, 5, 1, 4, 2]);
        assert_eq!(rows_of(&t, &v, &["s"], &[]), [4, 2, 5, 0, 3, 1]);
        assert_eq!(rows_of(&t, &v, &["s"], &["s"]), [3, 0, 2, 5, 4, 1]);
        assert_eq!(rows_of(&t, &v, &["day"], &[]), [2, 4, 0, 3, 1, 5]);
        assert_eq!(rows_of(&t, &v, &["day"], &["day"]), [0, 3, 4, 2, 1, 5]);
        assert_eq!(rows_of(&t, &v, &["at"], &[]), [3, 1, 0, 4, 2, 5]);
        assert_eq!(rows_of(&t, &v, &["at"], &["at"]), [0, 4, 1, 3, 2, 5]);
        // Two keys, the first foremost, one descending; no key keeps the rows.
        assert_eq!(rows_of(&t, &v, &["f", "i"], &["i"]), [4, 1, 0, 3, 5, 2]);
        assert_eq!(rows_of(&t, &v, &[], &[]), [0, 1, 2, 3, 4, 5]);
    }

    #[test]
    fn a_descending_column_outside_by_is_refused_with_its_place() {
        assert_eq!(directions(&["a", "b"], &["b"]), Ok(vec![false, true]));
        assert_eq!(directions::<&str>(&[], &[]), Ok(vec![]));
        assert_eq!(
            directions(&["a", "b"], &["a", "c"]),
            Err(Box::new(TableRefusal::DescendingNotInBy {
                name: "c".to_string(),
                by: vec!["a".to_string(), "b".to_string()],
                at: Some(1),
            }))
        );
    }

    #[test]
    fn a_missing_cell_keeps_the_keys_of_a_column_within_the_digits_of_its_values() {
        // 2^17 rows, above the rows that the passes serve whatever the keys,
        // with a missing cell in every seventh row: the keys of each column
        // take the passes, and order its values, reversed where it
        // descends, then its missing cells, ties in place.
        let n = 1 << 17;
        let mut s = 0x9e37_79b9_7f4a_7c15u64;
        let mut next = move || {
            s ^= s << 13;
            s ^= s >> 7;
            s ^= s << 17;
            s
        };
        let draws: Vec<Option<i64>> = (0..n)
            .map(|r| {
                let v = next();
                (r % 7 != 0).then_some((v % 2001) as i64 - 1000)
            })
            .collect();
        let check = |keys: Vec<u64>, descending: bool, what: &str| {
            let differ = keys.iter().fold(0u64, |d, &k| d | (k ^ keys[0]));
            assert!(by_passes(n, differ), "{what}");
            let mut want: Vec<u32> = (0..n as u32).collect();
            want.sort_by_key(|&r| match draws[r as usize] {
                Some(v) => (false, if descending { -v } else { v }),
                None => (true, 0),
            });
            assert_eq!(by_one(n, 1, keys.clone()), want, "{what}");
        };
        for descending in [false, true] {
            let ints = draws.iter().map(|v| v.map_or(i32::MIN, |v| v as i32));
            check(
                integer_keys(ints, descending).unwrap(),
                descending,
                "integers",
            );
            // The draws as the codes of 2001 levels, from 1.
            let codes = draws
                .iter()
                .map(|v| v.map_or(i32::MIN, |v| v as i32 + 1001));
            check(
                level_keys(codes, 2001, descending).collect(),
                descending,
                "levels",
            );
            // Texts of 4 digits, which order as the draws.
            let texts: Vec<Option<String>> = draws
                .iter()
                .map(|v| v.map(|v| format!("{:04}", v + 1000)))
                .collect();
            let text = |lo: usize, hi: usize| {
                texts[lo..hi]
                    .iter()
                    .map(|t| t.as_deref().map(Cow::Borrowed))
                    .collect()
            };
            check(
                text_keys(n, |_, _| false, text, descending).unwrap(),
                descending,
                "texts",
            );
        }
        // Logicals: the draws' signs.
        let l: Vec<Option<bool>> = draws.iter().map(|v| v.map(|v| v > 0)).collect();
        for descending in [false, true] {
            let keys: Vec<u64> = logical_keys(l.iter().copied(), descending).collect();
            let differ = keys.iter().fold(0u64, |d, &k| d | (k ^ keys[0]));
            assert!(by_passes(n, differ), "logicals");
            let mut want: Vec<u32> = (0..n as u32).collect();
            want.sort_by_key(|&r| match l[r as usize] {
                Some(b) => (false, b != descending),
                None => (true, false),
            });
            assert_eq!(by_one(n, 1, keys.clone()), want, "logicals");
        }
    }

    #[test]
    fn keys_in_order_keep_their_positions_and_keys_in_reverse_take_them_reversed() {
        // 2^17 positions of every other row, on 1 and 4 threads.
        let n = 1 << 18;
        let up: Vec<u64> = (0..n as u64).map(|k| k / 3).collect();
        let down: Vec<u64> = (0..n as u64).rev().collect();
        let mut ties = down.clone();
        ties[n / 2] = ties[n / 2 + 1];
        let rows: Vec<u32> = (0..n as u32).step_by(2).collect();
        for threads in [1, 4] {
            let mut at = rows.clone();
            try_sort_by_keys(&mut at, &up, threads, ORDER).unwrap();
            assert_eq!(at, rows);
            assert_eq!(in_order(&rows, &up), Some(true));
            let mut at = rows.clone();
            try_sort_by_keys(&mut at, &down, threads, ORDER).unwrap();
            assert_eq!(at, rows.iter().rev().copied().collect::<Vec<_>>());
            assert_eq!(in_order(&rows, &down), Some(false));
            // A tie among keys that otherwise decrease keeps its order.
            let all: Vec<u32> = (0..n as u32).collect();
            assert_eq!(in_order(&all, &ties), None);
            let mut at = all.clone();
            try_sort_by_keys(&mut at, &ties, threads, ORDER).unwrap();
            assert_eq!(at, reference(&ties));
            assert_eq!(at[n / 2 - 2..n / 2], [n as u32 / 2, n as u32 / 2 + 1]);
        }
        // One position, and none.
        assert_eq!(in_order(&[3], &up), Some(true));
        assert_eq!(in_order(&[], &up), Some(true));
    }

    #[test]
    fn columns_order_the_first_foremost_and_keep_ties_in_place() {
        let a = [1, 0, 1, 0, 1];
        let b = [5.0, 7.0, 4.0, 7.0, 5.0];
        let at = order(5, 2, 1, |j| {
            if j == 0 {
                integer_keys(a.into_iter(), false)
            } else {
                double_keys(b.into_iter(), true)
            }
        });
        assert_eq!(at.unwrap(), [1, 3, 0, 4, 2]);
    }

    #[test]
    fn long_columns_order_alike_on_any_count_of_threads() {
        // Doubles whose keys differ in every digit take the moved keys, and
        // 2^20 rows take a range of each thread.
        let n = 1 << 20;
        let mut s = 0x2545_f491_4f6c_dd1du64;
        let x: Vec<f64> = (0..n)
            .map(|_| {
                s ^= s << 13;
                s ^= s >> 7;
                s ^= s << 17;
                (s % 1000) as f64 / 7.0 - 50.0
            })
            .collect();
        let keys = double_keys(x.iter().copied(), false).unwrap();
        let want = reference(&keys);
        for threads in [1, 2, 3, 4, 7] {
            assert_eq!(by_one(n, threads, keys.clone()), want, "{threads}");
        }
        // Integers of narrow range take the passes over the positions.
        let i: Vec<i32> = x.iter().map(|&v| v as i32).collect();
        let keys = integer_keys(i.iter().copied(), false).unwrap();
        assert_eq!(by_one(n, 2, keys.clone()), reference(&keys));
        // Positions of a part of the rows, with ties, keep their order.
        let keys = double_keys(x.iter().copied(), false).unwrap();
        let mut at: Vec<u32> = (0..n as u32).filter(|r| r % 3 != 0).collect();
        let mut want = at.clone();
        want.sort_by_key(|&r| keys[r as usize]);
        try_sort_by_keys(&mut at, &keys, 4, ORDER).unwrap();
        assert_eq!(at, want);
    }
}
