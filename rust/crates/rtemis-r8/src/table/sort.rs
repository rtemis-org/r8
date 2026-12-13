//! The order of a table's rows by key columns, the sort of `r8sort()`: the keys
//! of each column, from [`super::keys`] ([`double_keys()`], [`integer_keys()`],
//! [`logical_keys()`], [`level_keys()`], and [`text_keys()`]), and a stable
//! order of the rows by them ([`order()`]). Numbers, dates, and date-times
//! order by value, logicals from `FALSE`, factors by level, and texts by their
//! code points in UTF-8; `NaN` and then a missing cell come last, also in a
//! column that descends. A host reads its columns into the keys and gathers
//! the rows of the result.
//!
//! spec: R8/raven#operations

use std::borrow::Cow;
use std::collections::HashMap;

use super::keys::{
    MISSING_KEY, NAN_KEY, double_key, integer_key, level_key, logical_key, text_ranks,
};
use crate::progress::{self, tick_block};

/// The positions of `rows` rows in the order of `by` key columns, the first
/// foremost; rows whose keys are equal in every column stay in the order they
/// are in. `keys(j)` gives the keys of column `j`, which the order takes from
/// the last column to the first, each over the order by the columns after it.
/// The order uses up to `threads` threads, and is the same for any number.
pub fn order(
    rows: usize,
    by: usize,
    threads: usize,
    mut keys: impl FnMut(usize) -> Vec<u64>,
) -> Vec<u32> {
    let mut at: Vec<u32> = (0..rows as u32).collect();
    for j in (0..by).rev() {
        let keys = keys(j);
        progress::call();
        sort_by_keys(&mut at, &keys, threads);
        progress::call();
    }
    at
}

/// The keys of a column that descends: every key of a value reversed, and the
/// keys of `NaN` and of a missing cell above them as in a column that ascends.
fn descend(keys: &mut [u64]) {
    for k in keys.iter_mut().filter(|k| **k < NAN_KEY) {
        *k = NAN_KEY - 1 - *k;
    }
}

/// The keys of a column of doubles ([`double_key()`]).
pub fn double_keys(x: impl IntoIterator<Item = f64>, descending: bool) -> Vec<u64> {
    let mut out: Vec<u64> = x.into_iter().map(double_key).collect();
    if descending {
        descend(&mut out);
    }
    out
}

/// The keys of a column of integers of 32 bits, `i32::MIN` missing: each
/// integer's [`integer_key()`] less that of `i32::MIN`, so that the keys lie
/// below 2^32 and a radix pass reads two digits of 16 bits where integers of
/// both signs meet.
pub fn integer_keys(x: impl IntoIterator<Item = i32>, descending: bool) -> Vec<u64> {
    let least = integer_key(i64::from(i32::MIN));
    let mut out: Vec<u64> = x
        .into_iter()
        .map(|v| {
            if v == i32::MIN {
                MISSING_KEY
            } else {
                integer_key(i64::from(v)) - least
            }
        })
        .collect();
    if descending {
        descend(&mut out);
    }
    out
}

/// The keys of a column of logicals, `None` missing ([`logical_key()`]).
pub fn logical_keys(x: impl IntoIterator<Item = Option<bool>>, descending: bool) -> Vec<u64> {
    let mut out: Vec<u64> = x.into_iter().map(logical_key).collect();
    if descending {
        descend(&mut out);
    }
    out
}

/// The keys of a column of the codes of a factor of `levels` levels, from 1
/// ([`level_key()`]).
pub fn level_keys(
    codes: impl IntoIterator<Item = i32>,
    levels: usize,
    descending: bool,
) -> Vec<u64> {
    let mut out: Vec<u64> = codes.into_iter().map(|c| level_key(c, levels)).collect();
    if descending {
        descend(&mut out);
    }
    out
}

/// The keys of a column of `rows` texts, the ranks of their code points in
/// UTF-8 ([`text_ranks()`]), each text ranked once. `host_keys(start, out)`
/// writes the host's key of each cell of a block from `start`, as
/// [`crate::access::Access::text_keys()`] does: one key, other than 0, for each
/// object that holds a text, and 0 for a missing cell; it returns whether the
/// host gives keys for the block. `text(i)` gives the text of cell `i`, `None`
/// where it is missing: once for each key, and for every cell of a block whose
/// keys the host does not give, whose texts are then found by their bytes.
pub fn text_keys<'t>(
    rows: usize,
    mut host_keys: impl FnMut(usize, &mut [usize]) -> bool,
    mut text: impl FnMut(usize) -> Option<Cow<'t, str>>,
    descending: bool,
) -> Vec<u64> {
    // Each cell's place among the texts, from 1; 0 for a missing cell. A text
    // found both by a key and by its bytes is in `texts` twice, and takes one
    // rank.
    let mut of: Vec<u32> = Vec::with_capacity(rows);
    let mut texts: Vec<Cow<'t, str>> = Vec::new();
    let mut places = Places::new();
    let mut found: HashMap<Cow<'t, str>, u32> = HashMap::new();
    let mut block = vec![0usize; BLOCK.min(rows)];
    for lo in (0..rows).step_by(BLOCK) {
        tick_block();
        let hi = (lo + BLOCK).min(rows);
        let keys = &mut block[..hi - lo];
        if host_keys(lo, keys) {
            for (i, &key) in keys.iter().enumerate() {
                if key == 0 {
                    of.push(0);
                    continue;
                }
                of.push(places.place(key, || match text(lo + i) {
                    Some(t) => {
                        texts.push(t);
                        texts.len() as u32
                    }
                    None => 0,
                }));
            }
        } else {
            for i in lo..hi {
                of.push(match text(i) {
                    Some(t) => *found.entry(t).or_insert_with_key(|t| {
                        texts.push(t.clone());
                        texts.len() as u32
                    }),
                    None => 0,
                });
            }
        }
    }
    let (ranks, distinct) = text_ranks(&texts);
    let last = distinct.saturating_sub(1) as u32;
    let mut rank = Vec::with_capacity(texts.len() + 1);
    rank.push(MISSING_KEY);
    rank.extend(
        ranks
            .into_iter()
            .map(|r| u64::from(if descending { last - r } else { r })),
    );
    of.into_iter().map(|k| rank[k as usize]).collect()
}

/// The cells of a block of a column of texts, whose host keys are read at once.
const BLOCK: usize = 1024;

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
    fn place(&mut self, key: usize, new: impl FnOnce() -> u32) -> u32 {
        let at = self.slot(key);
        if self.held[at].0 == key {
            return self.held[at].1;
        }
        let place = new();
        self.held[at] = (key, place);
        self.used += 1;
        if self.used * 2 > self.held.len() {
            let old = std::mem::take(&mut self.held);
            self.held = vec![(0, 0); old.len() * 4];
            self.shift -= 2;
            for (k, v) in old.into_iter().filter(|(k, _)| *k != 0) {
                let at = self.slot(k);
                self.held[at] = (k, v);
            }
        }
        place
    }
}

/// The rows above which a second thread takes part in an order.
const ROWS_FOR_THREADS: usize = 1 << 19;

/// Orders the positions `at` by `keys`, and leaves those of one key in the order they
/// are in; above [`ROWS_FOR_THREADS`] positions, on two of `threads` threads.
pub(crate) fn sort_by_keys(at: &mut Vec<u32>, keys: &[u64], threads: usize) {
    let Some(&first) = at.first() else { return };
    let first = keys[first as usize];
    let differ = keys.iter().fold(0u64, |d, &k| d | (k ^ first));
    // Passes over the positions, of which each reads a key far from the last, serve
    // keys that differ in few bits. For others, the keys are moved along.
    let passes = (0..64)
        .step_by(16)
        .filter(|s| (differ >> s) as u16 != 0)
        .count();
    if at.len() < 1 << 16 || passes <= 2 {
        sort_part(at, keys);
        return;
    }
    let mut pairs: Vec<(u64, u32)> = at.iter().map(|&k| (keys[k as usize], k)).collect();
    let mut spare = vec![(0u64, 0u32); pairs.len()];
    let bounds = by_first_digit(&mut pairs, &mut spare);
    // The buckets of the first digit are apart, and go to the threads by halves.
    let half = match bounds.iter().position(|b| *b >= pairs.len() / 2) {
        Some(i) if threads > 1 && pairs.len() >= ROWS_FOR_THREADS => bounds[i],
        _ => pairs.len(),
    };
    let (low, high) = pairs.split_at_mut(half);
    let (spare_low, spare_high) = spare.split_at_mut(half);
    let each = |from: usize, part: &mut [(u64, u32)], spare: &mut [(u64, u32)]| {
        let end = from + part.len();
        for w in bounds.windows(2).filter(|w| w[0] >= from && w[1] <= end) {
            let (a, b) = (w[0] - from, w[1] - from);
            sort_bucket(&mut part[a..b], &mut spare[a..b]);
        }
    };
    let started = high.is_empty()
        || std::thread::scope(|s| {
            // A platform without threads, such as webR, orders in one.
            let other = std::thread::Builder::new()
                .spawn_scoped(s, || each(half, &mut *high, &mut *spare_high));
            each(0, &mut *low, &mut *spare_low);
            other.is_ok()
        });
    if high.is_empty() {
        each(0, low, spare_low);
    } else if !started {
        each(half, high, spare_high);
    }
    for (to, (_, k)) in at.iter_mut().zip(pairs) {
        *to = k;
    }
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

/// Orders positions by their keys, as [`sort_by_keys`], in one thread: by one pass
/// per 16 bits in which the keys differ.
fn sort_part(at: &mut Vec<u32>, keys: &[u64]) {
    const BITS: u32 = 16;
    // The counts of a pass cost more than the comparisons of a short vector.
    if at.len() < 1 << 12 {
        at.sort_by_key(|&k| keys[k as usize]);
        return;
    }
    let first = keys[at[0] as usize];
    let differ = at.iter().fold(0u64, |d, &k| d | (keys[k as usize] ^ first));
    let mut next = vec![0u32; at.len()];
    for shift in (0..64).step_by(BITS as usize) {
        if (differ >> shift) as u16 == 0 {
            continue;
        }
        let digit = |k: u32| (keys[k as usize] >> shift) as u16 as usize;
        let mut count = vec![0u32; 1 << BITS];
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
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The order of `keys` by a stable sort of the standard library.
    fn reference(keys: &[u64]) -> Vec<u32> {
        let mut at: Vec<u32> = (0..keys.len() as u32).collect();
        at.sort_by_key(|&k| keys[k as usize]);
        at
    }

    #[test]
    fn numbers_order_by_value_then_nan_then_missing_in_both_directions() {
        let na = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
        let x = [2.0, na, f64::NAN, -0.0, -1.0, 0.0, f64::INFINITY];
        let up = order(x.len(), 1, 1, |_| double_keys(x, false));
        assert_eq!(up, [4, 3, 5, 0, 6, 2, 1]);
        let down = order(x.len(), 1, 1, |_| double_keys(x, true));
        assert_eq!(down, [6, 0, 3, 5, 4, 2, 1]);
        let i = [3, i32::MIN, -2, 0, i32::MAX, i32::MIN + 1];
        assert_eq!(
            order(i.len(), 1, 1, |_| integer_keys(i, false)),
            [5, 2, 3, 0, 4, 1]
        );
        assert_eq!(
            order(i.len(), 1, 1, |_| integer_keys(i, true)),
            [4, 0, 3, 2, 5, 1]
        );
        let l = [Some(true), None, Some(false)];
        assert_eq!(order(3, 1, 1, |_| logical_keys(l, false)), [2, 0, 1]);
        assert_eq!(order(3, 1, 1, |_| logical_keys(l, true)), [0, 2, 1]);
        let f = [2, i32::MIN, 1, 3];
        assert_eq!(order(4, 1, 1, |_| level_keys(f, 3, false)), [2, 0, 3, 1]);
        assert_eq!(order(4, 1, 1, |_| level_keys(f, 3, true)), [3, 0, 2, 1]);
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
        let text = |i: usize| x[i].map(Cow::Borrowed);
        let up = text_keys(x.len(), by_host, text, false);
        assert_eq!(order(x.len(), 1, 1, |_| up.clone()), [5, 2, 0, 3, 4, 1]);
        let bytes = text_keys(x.len(), |_, _| false, text, false);
        assert_eq!(bytes, up);
        let down = text_keys(x.len(), by_host, text, true);
        assert_eq!(order(x.len(), 1, 1, |_| down.clone()), [4, 0, 3, 2, 5, 1]);
    }

    #[test]
    fn columns_order_the_first_foremost_and_keep_ties_in_place() {
        let a = [1, 0, 1, 0, 1];
        let b = [5.0, 7.0, 4.0, 7.0, 5.0];
        let at = order(5, 2, 1, |j| {
            if j == 0 {
                integer_keys(a, false)
            } else {
                double_keys(b, true)
            }
        });
        assert_eq!(at, [1, 3, 0, 4, 2]);
    }

    #[test]
    fn long_columns_order_alike_on_one_thread_and_on_two() {
        // Doubles whose keys differ in every digit take the moved keys, and
        // 2^20 rows take a second thread.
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
        let keys = double_keys(x.iter().copied(), false);
        let want = reference(&keys);
        assert_eq!(order(n, 1, 1, |_| keys.clone()), want);
        assert_eq!(order(n, 1, 2, |_| keys.clone()), want);
        // Integers of narrow range take the passes over the positions.
        let i: Vec<i32> = x.iter().map(|&v| v as i32).collect();
        let keys = integer_keys(i.iter().copied(), false);
        assert_eq!(order(n, 1, 2, |_| keys.clone()), reference(&keys));
    }
}
