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
//! found in. Logicals, dates, date-times, and civil date-times compare by
//! value, date-times by instant. A missing cell is [`MISSING_KEY`], which
//! matches none, and a key of `x` that no row of `y` holds is [`MISSING_KEY`]
//! too.
//!
//! spec: R8/joins#keys

use std::borrow::Cow;
use std::collections::HashMap;
use std::sync::atomic::Ordering;

use crate::access::Access;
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

/// The keys of the rows of `x` and of `y` of a pair of key columns of the
/// kinds `kx` and `ky`, of one [`Family`], on at most `threads` threads.
pub fn pair_keys<'a>(
    x: &dyn KeySource<'a>,
    kx: ColumnKind,
    y: &dyn KeySource<'a>,
    ky: ColumnKind,
    threads: usize,
) -> (Vec<u64>, Vec<u64>) {
    debug_assert_eq!(Family::of(kx), Family::of(ky));
    match Family::of(kx) {
        Family::Number => {
            let mut a = number_keys(x, kx == ColumnKind::Integer, threads);
            let mut b = number_keys(y, ky == ColumnKind::Integer, threads);
            one_space(&mut a, &mut b, threads);
            (a.keys, b.keys)
        }
        Family::Label => label_keys(x, kx, y, ky),
        Family::Logical => (logical_keys(x), logical_keys(y)),
        Family::Date | Family::DateTime | Family::Civil => (instant_keys(x), instant_keys(y)),
    }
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
fn logical_keys<'a>(c: &dyn KeySource<'a>) -> Vec<u64> {
    let mut out = Vec::with_capacity(c.rows());
    for (lo, cells) in blocks(c) {
        match cells {
            KeyCells::Logicals(x) => {
                out.extend(x.iter().map(|&v| logical_key((v < 2).then_some(v == 1))))
            }
            _ => out.resize(lo + block(c, lo), MISSING_KEY),
        }
    }
    out
}

/// The keys of a column of dates, date-times, or civil date-times: their
/// days or microseconds.
fn instant_keys<'a>(c: &dyn KeySource<'a>) -> Vec<u64> {
    let mut out = Vec::with_capacity(c.rows());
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
    out
}

/// The rows of the block that starts at the row `lo`.
fn block<'a>(c: &dyn KeySource<'a>, lo: usize) -> usize {
    (c.rows() - lo).min(BLOCK)
}

/// The space of the keys of a column of numbers.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Space {
    /// The keys of integers.
    Integer,
    /// The keys of doubles; `whole` where every double is a whole number of
    /// magnitude below 2^53, `NaN`, or missing.
    Double { whole: bool },
}

/// The keys of a column of numbers, and their space.
struct Numbers {
    keys: Vec<u64>,
    space: Space,
}

/// Whether the double `v` takes the key of an integer: a whole number below
/// 2^53 in magnitude, or `NaN` and a missing value, whose keys are their own.
#[inline]
fn whole(v: f64) -> bool {
    v.is_nan() || (v.fract() == 0.0 && v.abs() < EXACT)
}

/// The double of the key `k` of a double other than `NaN` and a missing one,
/// the inverse of [`double_key`].
#[inline]
fn double_of(k: u64) -> f64 {
    if k >> 63 == 1 {
        f64::from_bits(k ^ (1 << 63))
    } else {
        f64::from_bits(!k)
    }
}

/// The keys of a column of numbers, of integers where `integer`, on at most
/// `threads` threads where the host holds them as one array.
fn number_keys<'a>(c: &dyn KeySource<'a>, integer: bool, threads: usize) -> Numbers {
    let rows = c.rows();
    let mut keys = vec![MISSING_KEY; rows];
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
        return Numbers {
            keys,
            space: Space::Integer,
        };
    }
    let whole_all = if let Some(x) = c.doubles() {
        over_parts(&mut keys, threads, |lo, part, cancel| {
            let mut all = true;
            for (b, chunk) in part.chunks_mut(BLOCK).enumerate() {
                if cancel.load(Ordering::Relaxed) {
                    break;
                }
                tick_block();
                let at = lo + b * BLOCK;
                for (o, &v) in chunk.iter_mut().zip(&x[at..]) {
                    *o = double_key(v);
                    all &= whole(v);
                }
            }
            all
        })
        .into_iter()
        .all(|w| w)
    } else {
        let mut all = true;
        for (lo, cells) in blocks(c) {
            if let KeyCells::Numbers(x) = cells {
                for (o, &v) in keys[lo..].iter_mut().zip(x.iter()) {
                    *o = double_key(v);
                    all &= whole(v);
                }
            }
        }
        all
    };
    Numbers {
        keys,
        space: Space::Double { whole: whole_all },
    }
}

/// Puts the keys of two columns of numbers in one space: the keys of
/// integers where every double of the two is whole, and the keys of doubles
/// otherwise.
fn one_space(a: &mut Numbers, b: &mut Numbers, threads: usize) {
    let whole = |n: &Numbers| match n.space {
        Space::Integer => true,
        Space::Double { whole } => whole,
    };
    let to = if whole(a) && whole(b) {
        Space::Integer
    } else {
        Space::Double { whole: false }
    };
    for n in [a, b] {
        let convert: fn(u64) -> u64 = match (n.space, to) {
            (Space::Integer, Space::Integer) | (Space::Double { .. }, Space::Double { .. }) => {
                continue;
            }
            // A whole double becomes the key of its integer.
            (Space::Double { .. }, Space::Integer) => |k| integer_key(double_of(k) as i64),
            // An integer becomes the key of its double, which holds it
            // exactly.
            (Space::Integer, Space::Double { .. }) => {
                |k| double_key(((k ^ (1 << 63)) as i64) as f64)
            }
        };
        over_parts(&mut n.keys, threads, |_, part, _| {
            for k in part.iter_mut().filter(|k| **k < NAN_KEY) {
                *k = convert(*k);
            }
        });
        n.space = to;
    }
}

/// The keys of a pair of key columns of texts or factors, by label.
fn label_keys<'a>(
    x: &dyn KeySource<'a>,
    kx: ColumnKind,
    y: &dyn KeySource<'a>,
    ky: ColumnKind,
) -> (Vec<u64>, Vec<u64>) {
    let factor = |k: ColumnKind| matches!(k, ColumnKind::Factor { .. });
    // Two factors of the same levels compare by code.
    if factor(kx)
        && factor(ky)
        && let (Some(a), Some(b)) = (x.levels(), y.levels())
        && a == b
    {
        return (code_keys(x, a.len()), code_keys(y, b.len()));
    }
    // Two columns of texts compare by the host's keys of their strings.
    if !factor(kx)
        && !factor(ky)
        && let Some(b) = shared_keys(y)
        && let Some(a) = shared_keys(x)
    {
        return (a, b);
    }
    let mut labels = Labels::default();
    let b = labels.keys(y, factor(ky), true);
    let a = labels.keys(x, factor(kx), false);
    (a, b)
}

/// The keys of a factor of `levels` levels: its codes.
fn code_keys<'a>(c: &dyn KeySource<'a>, levels: usize) -> Vec<u64> {
    let mut out = Vec::with_capacity(c.rows());
    for (lo, cells) in blocks(c) {
        match cells {
            KeyCells::Codes(x) => out.extend(x.iter().map(|&v| level_key(v, levels))),
            _ => out.resize(lo + block(c, lo), MISSING_KEY),
        }
    }
    out
}

/// The host's keys of the texts of `c` that every column of the host shares,
/// [`MISSING_KEY`] for a missing cell; `None` where a block has none.
fn shared_keys<'a>(c: &dyn KeySource<'a>) -> Option<Vec<u64>> {
    let rows = c.rows();
    let mut keys = vec![0usize; rows];
    for lo in (0..rows).step_by(BLOCK) {
        tick_block();
        let hi = (lo + BLOCK).min(rows);
        if !c.shared_text_keys(lo, &mut keys[lo..hi]) {
            return None;
        }
    }
    Some(
        keys.into_iter()
            .map(|k| if k == 0 { MISSING_KEY } else { k as u64 })
            .collect(),
    )
}

/// The labels of the key of `y`, each with its number from 0, in which the
/// labels of the key of `x` are found.
#[derive(Default)]
struct Labels<'a> {
    of: HashMap<Cow<'a, str>, u32>,
}

impl<'a> Labels<'a> {
    /// The key of the label `t`: its number, given to it where `add` and it
    /// has none, and [`MISSING_KEY`] where it has none.
    fn key(&mut self, t: Cow<'a, str>, add: bool) -> u64 {
        if let Some(&n) = self.of.get(t.as_ref()) {
            return u64::from(n);
        }
        if !add {
            return MISSING_KEY;
        }
        let n = self.of.len() as u32;
        self.of.insert(t, n);
        u64::from(n)
    }

    /// The keys of the cells of `c`, a factor where `factor`, by label; a
    /// label that has no number takes one where `add`.
    fn keys(&mut self, c: &dyn KeySource<'a>, factor: bool, add: bool) -> Vec<u64> {
        let mut out = Vec::with_capacity(c.rows());
        if factor {
            let levels: Vec<u64> = c
                .levels()
                .unwrap_or_default()
                .iter()
                .map(|l| self.key(l.clone(), add))
                .collect();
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
            return out;
        }
        // Each string of the host is read once, by its key.
        let mut seen: KeyMap<usize, u64> = KeyMap::default();
        let mut host = vec![0usize; BLOCK];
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
                            let k = self.key(t, add);
                            seen.insert(host[i], k);
                            k
                        }
                    }
                } else {
                    self.key(t, add)
                };
                out.push(k);
            }
        }
        out
    }
}

/// One key for each row of `x` and of `y` from their keys of each pair, by
/// column: the keys packed into one number where the ranges of the keys of
/// `y` fit 64 bits, and the numbers of the distinct rows of keys of `y`
/// otherwise. A row with a missing key, and a row of `x` whose keys no row of
/// `y` holds, take [`MISSING_KEY`].
pub fn combine(mut x: Vec<Vec<u64>>, mut y: Vec<Vec<u64>>) -> (Vec<u64>, Vec<u64>) {
    if x.len() == 1 {
        return (x.pop().unwrap_or_default(), y.pop().unwrap_or_default());
    }
    match pack_keys(&x, &y) {
        Some(p) => p,
        None => number_key_rows(&x, &y),
    }
}

/// The keys packed by the ranges of the keys of `y`, where those fit 64 bits:
/// each column's keys from its least, `NaN` above its greatest.
fn pack_keys(x: &[Vec<u64>], y: &[Vec<u64>]) -> Option<(Vec<u64>, Vec<u64>)> {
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
            let none = |t: &[Vec<u64>]| vec![MISSING_KEY; t.first().map_or(0, Vec::len)];
            return Some((none(x), none(y)));
        }
        width = width.checked_mul(places).filter(|&w| w < NAN_KEY)?;
        ranges.push((lo, hi, places));
    }
    let pack = |t: &[Vec<u64>]| -> Vec<u64> {
        let rows = t.first().map_or(0, Vec::len);
        (0..rows)
            .map(|r| {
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
            })
            .collect()
    };
    Some((pack(x), pack(y)))
}

/// The numbers of the distinct rows of keys of `y`, column by column: each
/// row's number and its next key number the next column's pairs.
fn number_key_rows(x: &[Vec<u64>], y: &[Vec<u64>]) -> (Vec<u64>, Vec<u64>) {
    let mut yk = y[0].clone();
    let mut xk = x[0].clone();
    for (cx, cy) in x.iter().zip(y).skip(1) {
        let mut at: KeyMap<(u64, u64), u64> = KeyMap::default();
        for (k, &v) in yk.iter_mut().zip(cy) {
            if *k == MISSING_KEY || v == MISSING_KEY {
                *k = MISSING_KEY;
                continue;
            }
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
    (xk, yk)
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
            None
        }
        fn doubles(&self) -> Option<&'static [f64]> {
            None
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
        let (a, b) = pair_keys(&x, ColumnKind::Integer, &y, ColumnKind::Double, 1);
        assert_eq!(matched(&a, &b), [vec![4], vec![0], vec![], vec![2]]);
        // Whole doubles take the keys of integers, which a direct index takes.
        assert_eq!(a[0], integer_key(1));
        // A double that is not whole puts both in the space of doubles.
        let y = Cells {
            doubles: Some(vec![2.0, 2.5, 1.0]),
            ..Default::default()
        };
        let (a, b) = pair_keys(&x, ColumnKind::Integer, &y, ColumnKind::Double, 1);
        assert_eq!(matched(&a, &b), [vec![2], vec![0], vec![], vec![]]);
        assert_eq!(a[0], double_key(1.0));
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
        let (a, b) = pair_keys(&x, ColumnKind::Double, &y, ColumnKind::Double, 1);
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
        let (a, b) = pair_keys(
            &texts(&x, Some((hx.clone(), true))),
            ColumnKind::Character,
            &texts(&y, Some((hy.clone(), true))),
            ColumnKind::Character,
            1,
        );
        assert_eq!(matched(&a, &b), want);
        assert_eq!(a[0], 20);
        // Keys of one text that may differ between columns: by the texts.
        let (a, b) = pair_keys(
            &texts(&x, Some((vec![7, 8, 9, 0], false))),
            ColumnKind::Character,
            &texts(&y, Some((hy, false))),
            ColumnKind::Character,
            1,
        );
        assert_eq!(matched(&a, &b), want);
        let (a, b) = pair_keys(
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
        let (a, b) = pair_keys(
            &texts(&x, Some((hx, true))),
            ColumnKind::Character,
            &fy,
            kind,
            1,
        );
        assert_eq!(matched(&a, &b), want);
        let fx = factor(vec![2, 3, 1, i32::MIN], &["a", "b", "c"]);
        let (a, b) = pair_keys(&fx, kind, &fy, kind, 1);
        assert_eq!(matched(&a, &b), want);
        // Two factors of the same levels, by code.
        let fx = factor(vec![2, 2, 1, i32::MIN], &["a", "b"]);
        let (a, b) = pair_keys(&fx, kind, &fy, kind, 1);
        assert_eq!(matched(&a, &b), [vec![1], vec![1], vec![0, 2], vec![]]);
        assert_eq!(a[0], level_key(2, 2));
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
        let (a, b) = combine(x.clone(), y.clone());
        assert_eq!(matched(&a, &b), want);
        let (a, b) = number_key_rows(&x, &y);
        assert_eq!(matched(&a, &b), want);
        // Keys too wide to pack.
        let wide = |v: &[u64]| v.to_vec();
        let x = vec![wide(&[1 << 40, 5, 1 << 40]), wide(&[1 << 50, 1, 7])];
        let y = vec![wide(&[1 << 40, 0, 1 << 40]), wide(&[1 << 50, 1 << 62, 7])];
        assert!(pack_keys(&x, &y).is_none());
        let (a, b) = combine(x, y);
        assert_eq!(matched(&a, &b), [vec![0], vec![], vec![2]]);
        // `NaN` in one column of `y`.
        let x = vec![vec![NAN_KEY, integer_key(1)], k(&[Some(1), Some(1)])];
        let y = vec![vec![integer_key(1), NAN_KEY], k(&[Some(1), Some(1)])];
        let (a, b) = combine(x, y);
        assert_eq!(matched(&a, &b), [vec![1], vec![0]]);
    }
}
