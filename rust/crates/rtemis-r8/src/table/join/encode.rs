//! The keys of a join: for each pair of key columns, one key of 64 bits for
//! each row of each table, equal where the two cells are equal by the join's
//! equality, then one key for each row from every pair ([`combine`]).
//!
//! Numbers compare by value, an integer against a double included: both
//! columns take the keys of integers ([`integer_key`]) where every double of
//! the pair is whole, whose range a direct index takes, and the keys of
//! doubles ([`double_key`]) otherwise. Texts and factors compare by label: two
//! factors of the same levels by their codes, two columns of texts by the
//! host's keys of their strings where the host has keys shared by every
//! sequence ([`crate::access::Access::shared_text_keys`]), and every other
//! pair by a dictionary of the labels of `y`, which the labels of `x` are
//! found in. The keys of the texts of `x` may be read unchecked
//! ([`PairKeys::unchecked`]): the rows of `x` that match none then take the
//! check ([`shared_at`]). Logicals, dates, date-times, and civil date-times compare by
//! value, date-times by instant. A missing cell is [`MISSING_KEY`], which
//! matches none, and a key of `x` that no row of `y` holds is [`MISSING_KEY`]
//! too.

use std::borrow::Cow;
use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, Ordering};

use super::MATCH;
use crate::access::Access;
use crate::memory::{MemoryRefusal, hash_bytes, try_collect, try_room, try_vec, try_with_capacity};
use crate::metadata::ColumnKind;
use crate::progress::tick_block;
use crate::rules::key_cells::{KeyCells, KeyColumns};
use crate::rules::parallel::over_parts;
use crate::table::keys::{
    KeyMap, MISSING_KEY, NAN_KEY, double_key, integer_key, level_key, logical_key,
};

/// The rows of a block.
const BLOCK: usize = 4096;

/// The largest magnitude below which every whole double is exact.
const EXACT: f64 = 9_007_199_254_740_992.0;

/// A key column whose cells are read by blocks of rows.
pub trait KeySource<'a> {
    /// The rows of its table.
    fn rows(&self) -> usize;
    /// The cells of the rows `lo..hi`.
    fn cells(&self, lo: usize, hi: usize) -> KeyCells<'_, 'a>;
    /// The levels of a factor, in order.
    fn levels(&self) -> Option<&[Cow<'a, str>]>;
    /// The whole numbers of a column of integers that the host holds as one
    /// array, `i32::MIN` missing.
    fn integers(&self) -> Option<&'a [i32]>;
    /// The doubles of a column of doubles that the host holds as one array.
    fn doubles(&self) -> Option<&'a [f64]>;
    /// The host's keys of the texts from the row `lo`, equal exactly where the
    /// texts are in every column of the host, 0 missing, as
    /// [`KeyColumns::shared_text_keys`].
    fn shared_text_keys(&self, lo: usize, out: &mut [usize]) -> bool;
    /// Whether the texts at the rows `rows` have the host's keys shared by
    /// every column, as [`KeyColumns::shared_text_keys_at`].
    fn shared_text_keys_at(&self, rows: &[u32]) -> bool;
    /// The host's keys of the texts from the row `lo`, of which equal ones
    /// have equal texts, 0 missing, as [`KeyColumns::text_keys`].
    fn text_keys(&self, lo: usize, out: &mut [usize]) -> bool;
}

/// The key `k` of a table's key columns.
pub struct Key<'c, 'a, A> {
    /// The key columns.
    pub columns: &'c KeyColumns<'a, A>,
    /// The key's place among them.
    pub k: usize,
}

impl<'a, A: Access<'a>> KeySource<'a> for Key<'_, 'a, A> {
    fn rows(&self) -> usize {
        self.columns.rows
    }
    fn cells(&self, lo: usize, hi: usize) -> KeyCells<'_, 'a> {
        self.columns.cells(self.k, lo, hi)
    }
    fn levels(&self) -> Option<&[Cow<'a, str>]> {
        self.columns.levels(self.k)
    }
    fn integers(&self) -> Option<&'a [i32]> {
        self.columns.integers(self.k)
    }
    fn doubles(&self) -> Option<&'a [f64]> {
        self.columns.doubles(self.k)
    }
    fn shared_text_keys(&self, lo: usize, out: &mut [usize]) -> bool {
        self.columns.shared_text_keys(self.k, lo, out)
    }
    fn shared_text_keys_at(&self, rows: &[u32]) -> bool {
        self.columns.shared_text_keys_at(self.k, rows)
    }
    fn text_keys(&self, lo: usize, out: &mut [usize]) -> bool {
        self.columns.text_keys(self.k, lo, out)
    }
}

/// The kinds of keys that compare: numbers, labels (texts and factors),
/// logicals, dates, date-times, and civil date-times.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Family {
    /// Logicals.
    Logical,
    /// Integers and doubles.
    Number,
    /// Texts and factors.
    Label,
    /// Dates.
    Date,
    /// Date-times.
    DateTime,
    /// Civil date-times.
    Civil,
}

impl Family {
    /// The family of a column of the kind `k`.
    pub fn of(k: ColumnKind) -> Family {
        match k {
            ColumnKind::Logical => Family::Logical,
            ColumnKind::Integer | ColumnKind::Double => Family::Number,
            ColumnKind::Character | ColumnKind::Factor { .. } => Family::Label,
            ColumnKind::Date => Family::Date,
            ColumnKind::DateTime => Family::DateTime,
            ColumnKind::CivilDatetime => Family::Civil,
        }
    }
}

/// The keys of the rows of `x` and of `y` of a pair of key columns.
#[derive(Debug)]
pub struct PairKeys {
    /// The keys of the rows of `x`.
    pub x: Vec<u64>,
    /// The keys of the rows of `y`.
    pub y: Vec<u64>,
    /// The keys of `x` are the host's keys of its texts, read without the
    /// check of [`KeySource::shared_text_keys_at`], beside the checked keys of
    /// `y`. A row of `x` that matches a row of `y` holds the string of that
    /// row, which has its shared key; a row that matches none may hold a text
    /// of another encoding, equal to a text of `y`, and takes the check
    /// ([`shared_at`]) before the match is read.
    pub unchecked: bool,
}

/// The keys of the rows of `x` and of `y` of a pair of key columns of the
/// kinds `kx` and `ky`, of one [`Family`], on at most `threads` threads; the
/// keys of the texts of `x` unchecked where `defer` ([`PairKeys::unchecked`]).
/// The keys reserve their memory by `try_reserve_exact()`, and a failure is
/// [`MemoryRefusal::Failed`] of [`MATCH`]; `admit` admits the maps of the
/// labels of texts before they grow ([`label_keys()`]).
pub fn pair_keys<'a>(
    x: &dyn KeySource<'a>,
    kx: ColumnKind,
    y: &dyn KeySource<'a>,
    ky: ColumnKind,
    threads: usize,
    defer: bool,
    admit: &dyn Fn(u64) -> Result<(), MemoryRefusal>,
) -> Result<PairKeys, MemoryRefusal> {
    debug_assert_eq!(Family::of(kx), Family::of(ky));
    let checked = |(x, y): (Vec<u64>, Vec<u64>)| PairKeys {
        x,
        y,
        unchecked: false,
    };
    Ok(match Family::of(kx) {
        Family::Number => {
            let mut a = number_keys(x, kx == ColumnKind::Integer, threads)?;
            let mut b = number_keys(y, ky == ColumnKind::Integer, threads)?;
            one_space(&mut a, &mut b, threads);
            checked((a.keys, b.keys))
        }
        Family::Label => label_keys(x, kx, y, ky, defer, admit)?,
        Family::Logical => checked((logical_keys(x)?, logical_keys(y)?)),
        Family::Date | Family::DateTime | Family::Civil => {
            checked((instant_keys(x)?, instant_keys(y)?))
        }
    })
}

/// Whether the texts of `c` at the rows `rows` have the host's keys shared by
/// every column ([`KeySource::shared_text_keys_at`]), by blocks of rows.
pub fn shared_at<'a>(c: &dyn KeySource<'a>, rows: &[u32]) -> bool {
    rows.chunks(BLOCK).all(|part| {
        tick_block();
        c.shared_text_keys_at(part)
    })
}

/// The blocks of the rows of `c`, each with its first row.
fn blocks<'c, 'a>(
    c: &'c dyn KeySource<'a>,
) -> impl Iterator<Item = (usize, KeyCells<'c, 'a>)> + 'c {
    let rows = c.rows();
    (0..rows).step_by(BLOCK).map(move |lo| {
        tick_block();
        (lo, c.cells(lo, (lo + BLOCK).min(rows)))
    })
}

/// The keys of a column of logicals.
fn logical_keys<'a>(c: &dyn KeySource<'a>) -> Result<Vec<u64>, MemoryRefusal> {
    let mut out = try_with_capacity(c.rows(), MATCH)?;
    for (lo, cells) in blocks(c) {
        match cells {
            KeyCells::Logicals(x) => {
                out.extend(x.iter().map(|&v| logical_key((v < 2).then_some(v == 1))))
            }
            _ => out.resize(lo + block(c, lo), MISSING_KEY),
        }
    }
    Ok(out)
}

/// The keys of a column of dates, date-times, or civil date-times: their
/// days or microseconds.
fn instant_keys<'a>(c: &dyn KeySource<'a>) -> Result<Vec<u64>, MemoryRefusal> {
    let mut out = try_with_capacity(c.rows(), MATCH)?;
    for (lo, cells) in blocks(c) {
        match cells {
            KeyCells::Instants(x) => out.extend(x.iter().map(|&t| {
                if t == i64::MIN {
                    MISSING_KEY
                } else {
                    integer_key(t)
                }
            })),
            _ => out.resize(lo + block(c, lo), MISSING_KEY),
        }
    }
    Ok(out)
}

/// The rows of the block that starts at the row `lo`.
fn block<'a>(c: &dyn KeySource<'a>, lo: usize) -> usize {
    (c.rows() - lo).min(BLOCK)
}

/// The space of the keys of a column of numbers.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Space {
    /// The keys of integers: of a column of integers, or of a column of
    /// doubles each of which is a whole number of magnitude below 2^53, `NaN`,
    /// or missing.
    Integer,
    /// The keys of doubles, of a column of doubles of which one at least is
    /// a fraction or of magnitude 2^53 or above.
    Double,
}

/// The keys of a column of numbers, and their space.
struct Numbers {
    keys: Vec<u64>,
    space: Space,
}

/// The key of the double `v` in the space of integers, and whether `v` has
/// one: a whole number below 2^53 in magnitude, or `NaN` and a missing value,
/// whose keys are their own.
#[inline]
fn whole_key(v: f64) -> (u64, bool) {
    if v.is_nan() {
        (double_key(v), true)
    } else {
        (integer_key(v as i64), v.fract() == 0.0 && v.abs() < EXACT)
    }
}

/// The keys of a column of numbers, of integers where `integer`, on at most
/// `threads` threads where the host holds them as one array. A column of
/// doubles takes the keys of integers in one pass where every double has one
/// ([`whole_key`]); its first other double stops the pass, and a second pass
/// writes the keys of doubles.
fn number_keys<'a>(
    c: &dyn KeySource<'a>,
    integer: bool,
    threads: usize,
) -> Result<Numbers, MemoryRefusal> {
    let rows = c.rows();
    let mut keys = try_vec(rows, MISSING_KEY, MATCH)?;
    if integer {
        if let Some(x) = c.integers() {
            over_parts(&mut keys, threads, |lo, part, cancel| {
                for (b, chunk) in part.chunks_mut(BLOCK).enumerate() {
                    if cancel.load(Ordering::Relaxed) {
                        return;
                    }
                    tick_block();
                    let at = lo + b * BLOCK;
                    for (o, &v) in chunk.iter_mut().zip(&x[at..]) {
                        if v != i32::MIN {
                            *o = integer_key(i64::from(v));
                        }
                    }
                }
            });
        } else {
            for (lo, cells) in blocks(c) {
                let out = &mut keys[lo..];
                match cells {
                    KeyCells::Integers(x) => {
                        for (o, &v) in out.iter_mut().zip(x) {
                            if v != i32::MIN {
                                *o = integer_key(i64::from(v));
                            }
                        }
                    }
                    // The whole numbers of a column of integers.
                    KeyCells::Numbers(x) => {
                        for (o, &v) in out.iter_mut().zip(x.iter()) {
                            if !v.is_nan() {
                                *o = integer_key(v as i64);
                            }
                        }
                    }
                    _ => {}
                }
            }
        }
        return Ok(Numbers {
            keys,
            space: Space::Integer,
        });
    }
    if let Some(x) = c.doubles() {
        // Every part stops at the first double without the key of an integer,
        // its own or another part's.
        let other = AtomicBool::new(false);
        over_parts(&mut keys, threads, |lo, part, cancel| {
            for (b, chunk) in part.chunks_mut(BLOCK).enumerate() {
                if cancel.load(Ordering::Relaxed) || other.load(Ordering::Relaxed) {
                    return;
                }
                tick_block();
                let at = lo + b * BLOCK;
                let mut all = true;
                for (o, &v) in chunk.iter_mut().zip(&x[at..]) {
                    let (k, whole) = whole_key(v);
                    *o = k;
                    all &= whole;
                }
                if !all {
                    other.store(true, Ordering::Relaxed);
                    return;
                }
            }
        });
        if !other.into_inner() {
            return Ok(Numbers {
                keys,
                space: Space::Integer,
            });
        }
        over_parts(&mut keys, threads, |lo, part, cancel| {
            for (b, chunk) in part.chunks_mut(BLOCK).enumerate() {
                if cancel.load(Ordering::Relaxed) {
                    return;
                }
                tick_block();
                let at = lo + b * BLOCK;
                for (o, &v) in chunk.iter_mut().zip(&x[at..]) {
                    *o = double_key(v);
                }
            }
        });
    } else {
        let mut all = true;
        for (lo, cells) in blocks(c) {
            if let KeyCells::Numbers(x) = cells {
                for (o, &v) in keys[lo..].iter_mut().zip(x.iter()) {
                    let (k, whole) = whole_key(v);
                    *o = k;
                    all &= whole;
                }
            }
            if !all {
                break;
            }
        }
        if all {
            return Ok(Numbers {
                keys,
                space: Space::Integer,
            });
        }
        for (lo, cells) in blocks(c) {
            if let KeyCells::Numbers(x) = cells {
                for (o, &v) in keys[lo..].iter_mut().zip(x.iter()) {
                    *o = double_key(v);
                }
            }
        }
    }
    Ok(Numbers {
        keys,
        space: Space::Double,
    })
}

/// Puts the keys of two columns of numbers in one space: the keys of
/// integers where both have them, and the keys of doubles otherwise. An
/// integer becomes the key of its double, which holds it exactly.
fn one_space(a: &mut Numbers, b: &mut Numbers, threads: usize) {
    if a.space == b.space {
        return;
    }
    let n = if a.space == Space::Integer { a } else { b };
    to_doubles(n, threads);
}

/// The keys of doubles of a column of numbers in the space of integers.
fn to_doubles(n: &mut Numbers, threads: usize) {
    over_parts(&mut n.keys, threads, |_, part, _| {
        for k in part.iter_mut().filter(|k| **k < NAN_KEY) {
            *k = double_key(((*k ^ (1 << 63)) as i64) as f64);
        }
    });
    n.space = Space::Double;
}

/// The keys of the ordered columns `columns` of an as-of or an overlap join,
/// each of its kind, all of one [`Family`] of numbers, dates, date-times, or
/// civil date-times, in one space that orders them by value, on at most
/// `threads` threads; and whether they are the keys of doubles, which
/// [`crate::table::keys::double_key`] gives. Consecutive values have
/// consecutive keys in each space: integers, days, and microseconds by
/// [`integer_key`], and doubles by their bits. The keys reserve their memory
/// by `try_reserve_exact()`, and a failure is [`MemoryRefusal::Failed`] of
/// [`MATCH`].
pub fn ordered_keys<'a>(
    columns: &[(&dyn KeySource<'a>, ColumnKind)],
    threads: usize,
) -> Result<(Vec<Vec<u64>>, bool), MemoryRefusal> {
    Ok(match columns.first().map(|c| Family::of(c.1)) {
        Some(Family::Number) => {
            let mut n: Vec<Numbers> = columns
                .iter()
                .map(|(c, k)| number_keys(*c, *k == ColumnKind::Integer, threads))
                .collect::<Result<_, _>>()?;
            let doubles = n.iter().any(|x| x.space == Space::Double);
            if doubles {
                for x in n.iter_mut().filter(|x| x.space == Space::Integer) {
                    to_doubles(x, threads);
                }
            }
            (n.into_iter().map(|x| x.keys).collect(), doubles)
        }
        _ => (
            columns
                .iter()
                .map(|(c, _)| instant_keys(*c))
                .collect::<Result<_, _>>()?,
            false,
        ),
    })
}

/// The keys of a pair of key columns of texts or factors, by label; the
/// host's keys of the texts of `x` unchecked where `defer`
/// ([`PairKeys::unchecked`]). The labels of `y` are numbered in a map, and
/// the texts of each column read once by the host's key in another; `admit`
/// admits both at their greatest size, a label for each level or row of `y`
/// and a host's key for each row of the larger table, before they grow.
fn label_keys<'a>(
    x: &dyn KeySource<'a>,
    kx: ColumnKind,
    y: &dyn KeySource<'a>,
    ky: ColumnKind,
    defer: bool,
    admit: &dyn Fn(u64) -> Result<(), MemoryRefusal>,
) -> Result<PairKeys, MemoryRefusal> {
    let factor = |k: ColumnKind| matches!(k, ColumnKind::Factor { .. });
    // Two factors of the same levels compare by code.
    if factor(kx)
        && factor(ky)
        && let (Some(a), Some(b)) = (x.levels(), y.levels())
        && a == b
    {
        return Ok(PairKeys {
            x: code_keys(x, a.len())?,
            y: code_keys(y, b.len())?,
            unchecked: false,
        });
    }
    // Two columns of texts compare by the host's keys of their strings.
    if !factor(kx)
        && !factor(ky)
        && let Some(b) = host_keys(y, true)?
        && let Some(a) = host_keys(x, !defer)?
    {
        return Ok(PairKeys {
            x: a,
            y: b,
            unchecked: defer,
        });
    }
    let labels_of_y = match y.levels() {
        Some(l) if factor(ky) => l.len(),
        _ => y.rows(),
    };
    admit(
        hash_bytes(
            labels_of_y,
            std::mem::size_of::<(Cow<'_, str>, u32)>() as u64,
        )
        .saturating_add(hash_bytes(x.rows().max(y.rows()), 16)),
    )?;
    let mut labels = Labels::default();
    let b = labels.keys(y, factor(ky), true)?;
    let a = labels.keys(x, factor(kx), false)?;
    Ok(PairKeys {
        x: a,
        y: b,
        unchecked: false,
    })
}

/// The keys of a factor of `levels` levels: its codes.
fn code_keys<'a>(c: &dyn KeySource<'a>, levels: usize) -> Result<Vec<u64>, MemoryRefusal> {
    let mut out = try_with_capacity(c.rows(), MATCH)?;
    for (lo, cells) in blocks(c) {
        match cells {
            KeyCells::Codes(x) => out.extend(x.iter().map(|&v| level_key(v, levels))),
            _ => out.resize(lo + block(c, lo), MISSING_KEY),
        }
    }
    Ok(out)
}

/// The host's keys of the texts of `c`, [`MISSING_KEY`] for a missing cell:
/// keys that every column of the host shares where `shared`
/// ([`KeySource::shared_text_keys`]), and keys of which equal ones have equal
/// texts otherwise ([`KeySource::text_keys`]); `None` where a block has none.
fn host_keys<'a>(c: &dyn KeySource<'a>, shared: bool) -> Result<Option<Vec<u64>>, MemoryRefusal> {
    let rows = c.rows();
    let mut keys = try_with_capacity(rows, MATCH)?;
    let mut block = try_vec(rows.min(BLOCK), 0usize, MATCH)?;
    for lo in (0..rows).step_by(BLOCK) {
        tick_block();
        let out = &mut block[..(rows - lo).min(BLOCK)];
        let read = if shared {
            c.shared_text_keys(lo, out)
        } else {
            c.text_keys(lo, out)
        };
        if !read {
            return Ok(None);
        }
        keys.extend(
            out.iter()
                .map(|&k| if k == 0 { MISSING_KEY } else { k as u64 }),
        );
    }
    Ok(Some(keys))
}

/// The labels of the key of `y`, each with its number from 0, in which the
/// labels of the key of `x` are found.
#[derive(Default)]
struct Labels<'a> {
    of: HashMap<Cow<'a, str>, u32, hashbrown::DefaultHashBuilder>,
}

impl<'a> Labels<'a> {
    /// The key of the label `t`: its number, given to it where `add` and it
    /// has none, and [`MISSING_KEY`] where it has none.
    fn key(&mut self, t: Cow<'a, str>, add: bool) -> Result<u64, MemoryRefusal> {
        if let Some(&n) = self.of.get(t.as_ref()) {
            return Ok(u64::from(n));
        }
        if !add {
            return Ok(MISSING_KEY);
        }
        try_room(&mut self.of, MATCH)?;
        let n = self.of.len() as u32;
        self.of.insert(t, n);
        Ok(u64::from(n))
    }

    /// The keys of the cells of `c`, a factor where `factor`, by label; a
    /// label that has no number takes one where `add`.
    fn keys(
        &mut self,
        c: &dyn KeySource<'a>,
        factor: bool,
        add: bool,
    ) -> Result<Vec<u64>, MemoryRefusal> {
        let mut out = try_with_capacity(c.rows(), MATCH)?;
        if factor {
            let labels = c.levels().unwrap_or_default();
            let mut levels: Vec<u64> = try_with_capacity(labels.len(), MATCH)?;
            for l in labels {
                levels.push(self.key(l.clone(), add)?);
            }
            for (lo, cells) in blocks(c) {
                match cells {
                    KeyCells::Codes(x) => out.extend(x.iter().map(|&v| {
                        match usize::try_from(v).ok().and_then(|v| v.checked_sub(1)) {
                            Some(i) if i < levels.len() => levels[i],
                            _ => MISSING_KEY,
                        }
                    })),
                    _ => out.resize(lo + block(c, lo), MISSING_KEY),
                }
            }
            return Ok(out);
        }
        // Each string of the host is read once, by its key.
        let mut seen: KeyMap<usize, u64> = KeyMap::default();
        let mut host = try_vec(BLOCK, 0usize, MATCH)?;
        for (lo, cells) in blocks(c) {
            let KeyCells::Texts(x) = cells else {
                out.resize(lo + block(c, lo), MISSING_KEY);
                continue;
            };
            let host = &mut host[..x.len()];
            let by_host = c.text_keys(lo, host);
            for (i, t) in x.into_iter().enumerate() {
                let Some(t) = t else {
                    out.push(MISSING_KEY);
                    continue;
                };
                let k = if by_host {
                    match seen.get(&host[i]) {
                        Some(&k) => k,
                        None => {
                            let k = self.key(t, add)?;
                            try_room(&mut seen, MATCH)?;
                            seen.insert(host[i], k);
                            k
                        }
                    }
                } else {
                    self.key(t, add)?
                };
                out.push(k);
            }
        }
        Ok(out)
    }
}

/// One key for each row of `x` and one for each row of `y`.
type RowKeys = (Vec<u64>, Vec<u64>);

/// One key for each row of `x` and of `y` from their keys of each pair, by
/// column: the keys packed into one number where the ranges of the keys of
/// `y` fit 64 bits, and the numbers of the distinct rows of keys of `y`
/// otherwise. A row with a missing key, and a row of `x` whose keys no row of
/// `y` holds, take [`MISSING_KEY`]. The keys reserve their memory by
/// `try_reserve_exact()`, and a failure is [`MemoryRefusal::Failed`] of
/// [`MATCH`]; `admit` admits the map of the rows of keys of `y` at its
/// greatest size, a row for each row of `y`, before it grows.
pub fn combine(
    mut x: Vec<Vec<u64>>,
    mut y: Vec<Vec<u64>>,
    admit: &dyn Fn(u64) -> Result<(), MemoryRefusal>,
) -> Result<RowKeys, MemoryRefusal> {
    if x.len() == 1 {
        return Ok((x.pop().unwrap_or_default(), y.pop().unwrap_or_default()));
    }
    match pack_keys(&x, &y)? {
        Some(p) => Ok(p),
        None => {
            let rows = y.first().map_or(0, Vec::len);
            admit(hash_bytes(rows, 24))?;
            number_key_rows(&x, &y)
        }
    }
}

/// The keys packed by the ranges of the keys of `y`, where those fit 64 bits:
/// each column's keys from its least, `NaN` above its greatest.
fn pack_keys(x: &[Vec<u64>], y: &[Vec<u64>]) -> Result<Option<RowKeys>, MemoryRefusal> {
    // Each column's least key, its places, and whether it holds `NaN`.
    let mut ranges = Vec::with_capacity(y.len());
    let mut width = 1u64;
    for c in y {
        let (lo, hi) = c
            .iter()
            .filter(|&&k| k < NAN_KEY)
            .fold((u64::MAX, 0u64), |(lo, hi), &k| (lo.min(k), hi.max(k)));
        let nan = c.contains(&NAN_KEY);
        let places = if lo > hi { 0 } else { hi - lo + 1 } + u64::from(nan);
        if places == 0 {
            // No row of `y` has a value in this column, so none matches.
            let none = |t: &[Vec<u64>]| try_vec(t.first().map_or(0, Vec::len), MISSING_KEY, MATCH);
            return Ok(Some((none(x)?, none(y)?)));
        }
        let Some(w) = width.checked_mul(places).filter(|&w| w < NAN_KEY) else {
            return Ok(None);
        };
        width = w;
        ranges.push((lo, hi, places));
    }
    let pack = |t: &[Vec<u64>]| -> Result<Vec<u64>, MemoryRefusal> {
        let rows = t.first().map_or(0, Vec::len);
        try_collect(
            (0..rows).map(|r| {
                let mut key = 0u64;
                for (c, &(lo, hi, places)) in t.iter().zip(&ranges) {
                    let place = match c[r] {
                        MISSING_KEY => return MISSING_KEY,
                        NAN_KEY if lo > hi || places > hi - lo + 1 => places - 1,
                        k if lo <= k && k <= hi => k - lo,
                        _ => return MISSING_KEY,
                    };
                    key = key * places + place;
                }
                key
            }),
            MATCH,
        )
    };
    Ok(Some((pack(x)?, pack(y)?)))
}

/// The numbers of the distinct rows of keys of `y`, column by column: each
/// row's number and its next key number the next column's pairs.
fn number_key_rows(x: &[Vec<u64>], y: &[Vec<u64>]) -> Result<RowKeys, MemoryRefusal> {
    let mut yk = try_collect(y[0].iter().copied(), MATCH)?;
    let mut xk = try_collect(x[0].iter().copied(), MATCH)?;
    for (cx, cy) in x.iter().zip(y).skip(1) {
        let mut at: KeyMap<(u64, u64), u64> = KeyMap::default();
        for (k, &v) in yk.iter_mut().zip(cy) {
            if *k == MISSING_KEY || v == MISSING_KEY {
                *k = MISSING_KEY;
                continue;
            }
            try_room(&mut at, MATCH)?;
            let next = at.len() as u64;
            *k = *at.entry((*k, v)).or_insert(next);
        }
        for (k, &v) in xk.iter_mut().zip(cx) {
            *k = if *k == MISSING_KEY || v == MISSING_KEY {
                MISSING_KEY
            } else {
                at.get(&(*k, v)).copied().unwrap_or(MISSING_KEY)
            };
        }
    }
    Ok((xk, yk))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A key column of the tests: cells by kind, and the host's keys of texts.
    #[derive(Default)]
    struct Cells {
        integers: Option<Vec<i32>>,
        doubles: Option<Vec<f64>>,
        texts: Option<Vec<Option<&'static str>>>,
        codes: Option<(Vec<i32>, Vec<Cow<'static, str>>)>,
        /// The host's keys of the texts, shared by every column, or not.
        host: Option<(Vec<usize>, bool)>,
        /// The host holds the integers or the doubles as one array.
        array: bool,
    }

    impl KeySource<'static> for Cells {
        fn rows(&self) -> usize {
            self.integers.as_ref().map(Vec::len).unwrap_or_else(|| {
                self.doubles.as_ref().map(Vec::len).unwrap_or_else(|| {
                    self.texts
                        .as_ref()
                        .map(Vec::len)
                        .unwrap_or_else(|| self.codes.as_ref().map_or(0, |c| c.0.len()))
                })
            })
        }
        fn cells(&self, lo: usize, hi: usize) -> KeyCells<'_, 'static> {
            if let Some(x) = &self.integers {
                return KeyCells::Integers(&x[lo..hi]);
            }
            if let Some(x) = &self.doubles {
                return KeyCells::Numbers(Cow::Borrowed(&x[lo..hi]));
            }
            if let Some(x) = &self.texts {
                return KeyCells::Texts(x[lo..hi].iter().map(|t| t.map(Cow::Borrowed)).collect());
            }
            match &self.codes {
                Some((x, _)) => KeyCells::Codes(Cow::Borrowed(&x[lo..hi])),
                None => KeyCells::Missing,
            }
        }
        fn levels(&self) -> Option<&[Cow<'static, str>]> {
            self.codes.as_ref().map(|c| &c.1[..])
        }
        fn integers(&self) -> Option<&'static [i32]> {
            let x = self.integers.as_ref().filter(|_| self.array)?;
            Some(Box::leak(x.clone().into_boxed_slice()))
        }
        fn doubles(&self) -> Option<&'static [f64]> {
            let x = self.doubles.as_ref().filter(|_| self.array)?;
            Some(Box::leak(x.clone().into_boxed_slice()))
        }
        fn shared_text_keys(&self, lo: usize, out: &mut [usize]) -> bool {
            match &self.host {
                Some((k, true)) => {
                    out.copy_from_slice(&k[lo..lo + out.len()]);
                    true
                }
                _ => false,
            }
        }
        fn shared_text_keys_at(&self, rows: &[u32]) -> bool {
            matches!(self.host, Some((_, true))) || rows.is_empty()
        }
        fn text_keys(&self, lo: usize, out: &mut [usize]) -> bool {
            match &self.host {
                Some((k, _)) => {
                    out.copy_from_slice(&k[lo..lo + out.len()]);
                    true
                }
                None => false,
            }
        }
    }

    const NA: f64 = f64::from_bits(crate::abi::NA_DOUBLE_BITS);

    /// The checked keys of a pair of key columns.
    fn keys(
        x: &Cells,
        kx: ColumnKind,
        y: &Cells,
        ky: ColumnKind,
        threads: usize,
    ) -> (Vec<u64>, Vec<u64>) {
        let p = pair_keys(x, kx, y, ky, threads, false, &|_| Ok(())).unwrap();
        assert!(!p.unchecked);
        (p.x, p.y)
    }

    /// The rows of `y` that each row of `x` matches by the keys.
    fn matched(x: &[u64], y: &[u64]) -> Vec<Vec<usize>> {
        x.iter()
            .map(|&k| {
                (0..y.len())
                    .filter(|&j| k != MISSING_KEY && y[j] == k)
                    .collect()
            })
            .collect()
    }

    #[test]
    fn integers_match_doubles_by_value() {
        let x = Cells {
            integers: Some(vec![1, 2, i32::MIN, 4]),
            ..Default::default()
        };
        let y = Cells {
            doubles: Some(vec![2.0, -0.0, 4.0, NA, 1.0, f64::NAN]),
            ..Default::default()
        };
        let (a, b) = keys(&x, ColumnKind::Integer, &y, ColumnKind::Double, 1);
        assert_eq!(matched(&a, &b), [vec![4], vec![0], vec![], vec![2]]);
        // Whole doubles take the keys of integers, which a direct index takes.
        assert_eq!(a[0], integer_key(1));
        // A double that is not whole puts both in the space of doubles.
        let y = Cells {
            doubles: Some(vec![2.0, 2.5, 1.0]),
            ..Default::default()
        };
        let (a, b) = keys(&x, ColumnKind::Integer, &y, ColumnKind::Double, 1);
        assert_eq!(matched(&a, &b), [vec![2], vec![0], vec![], vec![]]);
        assert_eq!(a[0], double_key(1.0));
    }

    #[test]
    fn a_double_without_the_key_of_an_integer_in_any_part_puts_the_column_among_doubles() {
        // Four parts of whole doubles on four threads, read as one array and
        // by blocks; a fraction, or 2^53, in the last row of the last part.
        let rows = 4 * (1 << 16) + 7;
        let whole: Vec<f64> = (0..rows).map(|i| i as f64).collect();
        let y = |array| Cells {
            integers: Some(vec![3, 7]),
            array,
            ..Default::default()
        };
        for array in [true, false] {
            for last in [None, Some(0.5), Some(EXACT)] {
                let mut d = whole.clone();
                if let Some(v) = last {
                    d[rows - 1] = v;
                }
                let x = Cells {
                    doubles: Some(d.clone()),
                    array,
                    ..Default::default()
                };
                let (a, b) = keys(&x, ColumnKind::Double, &y(array), ColumnKind::Integer, 4);
                let key: fn(f64) -> u64 = match last {
                    None => |v| integer_key(v as i64),
                    Some(_) => double_key,
                };
                assert!(a.iter().zip(&d).all(|(&k, &v)| k == key(v)));
                assert_eq!(b, [key(3.0), key(7.0)]);
            }
        }
    }

    #[test]
    fn nan_matches_nan_and_negative_zero_matches_zero() {
        let x = Cells {
            doubles: Some(vec![f64::NAN, -0.0, NA, 0.5]),
            ..Default::default()
        };
        let y = Cells {
            doubles: Some(vec![0.0, NA, f64::NAN, 0.5]),
            ..Default::default()
        };
        let (a, b) = keys(&x, ColumnKind::Double, &y, ColumnKind::Double, 1);
        assert_eq!(matched(&a, &b), [vec![2], vec![0], vec![], vec![3]]);
    }

    #[test]
    fn texts_match_by_shared_keys_by_bytes_and_against_factors_by_label() {
        let texts = |t: &[Option<&'static str>], host: Option<(Vec<usize>, bool)>| Cells {
            texts: Some(t.to_vec()),
            host,
            ..Default::default()
        };
        let want = [vec![1], vec![], vec![0, 2], vec![]];
        let x = [Some("b"), Some("c"), Some("a"), None];
        let y = [Some("a"), Some("b"), Some("a")];
        // Keys of the host that every column shares.
        let (hx, hy) = (vec![20, 30, 10, 0], vec![10, 20, 10]);
        let (a, b) = keys(
            &texts(&x, Some((hx.clone(), true))),
            ColumnKind::Character,
            &texts(&y, Some((hy.clone(), true))),
            ColumnKind::Character,
            1,
        );
        assert_eq!(matched(&a, &b), want);
        assert_eq!(a[0], 20);
        // Keys of one text that may differ between columns: by the texts.
        let (a, b) = keys(
            &texts(&x, Some((vec![7, 8, 9, 0], false))),
            ColumnKind::Character,
            &texts(&y, Some((hy, false))),
            ColumnKind::Character,
            1,
        );
        assert_eq!(matched(&a, &b), want);
        let (a, b) = keys(
            &texts(&x, None),
            ColumnKind::Character,
            &texts(&y, None),
            ColumnKind::Character,
            1,
        );
        assert_eq!(matched(&a, &b), want);
        // A factor against texts, and against a factor of other levels.
        let factor = |codes: Vec<i32>, levels: &[&'static str]| Cells {
            codes: Some((codes, levels.iter().map(|&l| Cow::Borrowed(l)).collect())),
            ..Default::default()
        };
        let kind = ColumnKind::Factor { ordered: false };
        let fy = factor(vec![1, 2, 1], &["a", "b"]);
        let (a, b) = keys(
            &texts(&x, Some((hx, true))),
            ColumnKind::Character,
            &fy,
            kind,
            1,
        );
        assert_eq!(matched(&a, &b), want);
        let fx = factor(vec![2, 3, 1, i32::MIN], &["a", "b", "c"]);
        let (a, b) = keys(&fx, kind, &fy, kind, 1);
        assert_eq!(matched(&a, &b), want);
        // Two factors of the same levels, by code.
        let fx = factor(vec![2, 2, 1, i32::MIN], &["a", "b"]);
        let (a, b) = keys(&fx, kind, &fy, kind, 1);
        assert_eq!(matched(&a, &b), [vec![1], vec![1], vec![0, 2], vec![]]);
        assert_eq!(a[0], level_key(2, 2));
    }

    #[test]
    fn keys_of_a_host_by_positions_in_each_column_match_by_text() {
        // A host whose keys are positions in each column's own dictionary
        // writes no shared keys: equal keys of `x` and `y` name other texts,
        // and the texts match by label, with the keys of `x` deferred and
        // checked alike.
        let x = Cells {
            texts: Some(vec![Some("b"), Some("c"), Some("a"), None]),
            host: Some((vec![1, 2, 3, 0], false)),
            ..Default::default()
        };
        let y = Cells {
            texts: Some(vec![Some("a"), Some("b"), Some("a")]),
            host: Some((vec![1, 2, 1], false)),
            ..Default::default()
        };
        for defer in [false, true] {
            let p = pair_keys(
                &x,
                ColumnKind::Character,
                &y,
                ColumnKind::Character,
                1,
                defer,
                &|_| Ok(()),
            )
            .unwrap();
            assert!(!p.unchecked);
            assert_eq!(matched(&p.x, &p.y), [vec![1], vec![], vec![0, 2], vec![]]);
        }
    }

    #[test]
    fn deferred_keys_of_texts_of_x_are_the_host_keys_unchecked() {
        let texts = |t: &[Option<&'static str>], host: (Vec<usize>, bool)| Cells {
            texts: Some(t.to_vec()),
            host: Some(host),
            ..Default::default()
        };
        // The texts of `x` have keys of the host, which a column of another
        // encoding does not share.
        let x = texts(&[Some("b"), Some("c"), None], (vec![20, 30, 0], false));
        let y = texts(&[Some("a"), Some("b")], (vec![10, 20], true));
        let p = pair_keys(
            &x,
            ColumnKind::Character,
            &y,
            ColumnKind::Character,
            1,
            true,
            &|_| Ok(()),
        )
        .unwrap();
        assert!(p.unchecked);
        assert_eq!(p.x, [20, 30, MISSING_KEY]);
        assert_eq!(p.y, [10, 20]);
        // The check of the rows that match none fails, and the keys by label
        // follow; no row is checked where every row matches.
        assert!(!shared_at(&x, &[1, 2]));
        assert!(shared_at(&x, &[]));
        // Checked keys of `y` that the host lacks give the keys by label.
        let y = texts(&[Some("a"), Some("b")], (vec![10, 20], false));
        let p = pair_keys(
            &x,
            ColumnKind::Character,
            &y,
            ColumnKind::Character,
            1,
            true,
            &|_| Ok(()),
        )
        .unwrap();
        assert!(!p.unchecked);
        assert_eq!(matched(&p.x, &p.y), [vec![1], vec![], vec![]]);
    }

    #[test]
    fn several_keys_combine_packed_or_numbered() {
        let k = |v: &[Option<i64>]| -> Vec<u64> {
            v.iter()
                .map(|v| v.map_or(MISSING_KEY, integer_key))
                .collect()
        };
        let x = vec![
            k(&[Some(1), Some(1), Some(2), None, Some(3)]),
            k(&[Some(10), Some(11), Some(10), Some(10), Some(10)]),
        ];
        let y = vec![
            k(&[Some(2), Some(1), Some(1), Some(1)]),
            k(&[Some(10), Some(11), None, Some(11)]),
        ];
        let want = [vec![], vec![1, 3], vec![0], vec![], vec![]];
        let (a, b) = combine(x.clone(), y.clone(), &|_| Ok(())).unwrap();
        assert_eq!(matched(&a, &b), want);
        let (a, b) = number_key_rows(&x, &y).unwrap();
        assert_eq!(matched(&a, &b), want);
        // Keys too wide to pack.
        let wide = |v: &[u64]| v.to_vec();
        let x = vec![wide(&[1 << 40, 5, 1 << 40]), wide(&[1 << 50, 1, 7])];
        let y = vec![wide(&[1 << 40, 0, 1 << 40]), wide(&[1 << 50, 1 << 62, 7])];
        assert!(pack_keys(&x, &y).unwrap().is_none());
        let (a, b) = combine(x, y, &|_| Ok(())).unwrap();
        assert_eq!(matched(&a, &b), [vec![0], vec![], vec![2]]);
        // `NaN` in one column of `y`.
        let x = vec![vec![NAN_KEY, integer_key(1)], k(&[Some(1), Some(1)])];
        let y = vec![vec![integer_key(1), NAN_KEY], k(&[Some(1), Some(1)])];
        let (a, b) = combine(x, y, &|_| Ok(())).unwrap();
        assert_eq!(matched(&a, &b), [vec![1], vec![0]]);
    }
}
