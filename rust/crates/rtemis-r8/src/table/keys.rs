//! The keys of cells: one number of 64 bits for each cell of a column, whose
//! order is the order of a sort and whose equality is the equality of grouping,
//! of the set functions, and of joins. Numbers order by value, with `-0` and
//! `0` one key; logicals from `FALSE`; dates and date-times by instant, as
//! integers; factors by level; texts by their code points in UTF-8, as ranks
//! ([`text_ranks`]). The key of every value lies below [`NAN_KEY`], the key of
//! a `NaN` that is no `NA`, and [`MISSING_KEY`], the key of a missing cell,
//! orders last.
//!
//! spec: R8/raven#operations

use std::collections::HashMap;
use std::hash::{BuildHasherDefault, Hasher};

/// A hash of keys by one multiplication and shift, for maps whose keys are
/// keys of cells, places, or the host's keys of texts ([`KeyMap`]).
#[derive(Debug, Clone, Copy, Default)]
pub struct KeyHasher(u64);

impl Hasher for KeyHasher {
    fn finish(&self) -> u64 {
        self.0
    }
    fn write(&mut self, bytes: &[u8]) {
        for &b in bytes {
            self.write_u64(u64::from(b));
        }
    }
    fn write_u64(&mut self, x: u64) {
        let h = (self.0 ^ x).wrapping_mul(0x9e37_79b9_7f4a_7c15);
        self.0 = h ^ (h >> 29);
    }
    fn write_u32(&mut self, x: u32) {
        self.write_u64(u64::from(x));
    }
    fn write_usize(&mut self, x: usize) {
        self.write_u64(x as u64);
    }
}

/// A map whose keys are integers, hashed by [`KeyHasher`].
pub type KeyMap<K, V> = HashMap<K, V, BuildHasherDefault<KeyHasher>>;

/// The key of a missing cell, which orders last.
pub const MISSING_KEY: u64 = u64::MAX;

/// The key of a `NaN` that is no `NA`, which orders after every value and
/// before a missing cell.
pub const NAN_KEY: u64 = u64::MAX - 1;

/// The key of a double: the numbers by value, `-0` and `0` one key, then `NaN`
/// ([`NAN_KEY`]), then R's `NA` ([`crate::access::is_na_real()`],
/// [`MISSING_KEY`]). A cell whose state is missing takes [`MISSING_KEY`]
/// whatever its bits.
pub fn double_key(x: f64) -> u64 {
    if crate::access::is_na_real(x) {
        return MISSING_KEY;
    }
    if x.is_nan() {
        return NAN_KEY;
    }
    let bits = (x + 0.0).to_bits();
    if bits >> 63 == 1 {
        !bits
    } else {
        bits | 1 << 63
    }
}

/// The key of an integer, a count of days, or a count of microseconds: the
/// integer plus 2^63, so that consecutive integers have consecutive keys.
/// `i64::MAX - 1` and `i64::MAX` have the keys [`NAN_KEY`] and [`MISSING_KEY`];
/// a caller whose integers reach them keys them apart.
pub fn integer_key(x: i64) -> u64 {
    (x as u64) ^ (1 << 63)
}

/// The key of a logical: `FALSE` 0, `TRUE` 1, and a missing one
/// [`MISSING_KEY`].
pub fn logical_key(x: Option<bool>) -> u64 {
    x.map_or(MISSING_KEY, u64::from)
}

/// The key of the code of a factor of `levels` levels, from 1 as R numbers
/// them: the code itself, and [`MISSING_KEY`] for a code outside `1..=levels`.
pub fn level_key(code: i32, levels: usize) -> u64 {
    if code >= 1 && (code as usize) <= levels {
        code as u64
    } else {
        MISSING_KEY
    }
}

/// The rank of each text of `texts` in the order of their code points in UTF-8,
/// from 0, with one rank for equal texts, and the number of distinct texts.
/// The ranks of a column's distinct texts are the keys of its cells. Texts
/// compare by the eight bytes that follow the prefix that every text shares,
/// read as one number, then by the bytes after those, then by length, which
/// orders a text before the same text followed by zero bytes.
pub fn text_ranks<T: AsRef<str>>(texts: &[T]) -> (Vec<u32>, usize) {
    let bytes = |k: u32| texts[k as usize].as_ref().as_bytes();
    // What every text begins with says nothing of their order.
    let first = texts.first().map_or(&[][..], |t| t.as_ref().as_bytes());
    let common = texts.iter().fold(first.len(), |c, t| {
        let t = t.as_ref().as_bytes();
        (0..c.min(t.len()))
            .find(|&i| t[i] != first[i])
            .unwrap_or(c.min(t.len()))
    });
    let rest = |k: u32| &bytes(k)[common..];
    // The eight bytes that follow, as a number, decide most comparisons.
    let mut order: Vec<(u64, u32)> = (0..texts.len() as u32)
        .map(|k| {
            let t = rest(k);
            let mut head = [0u8; 8];
            let m = t.len().min(8);
            head[..m].copy_from_slice(&t[..m]);
            (u64::from_be_bytes(head), k)
        })
        .collect();
    let after = |k: u32| rest(k).get(8..).unwrap_or(&[]);
    order.sort_unstable_by(|a, b| {
        crate::progress::tick();
        a.0.cmp(&b.0)
            .then_with(|| after(a.1).cmp(after(b.1)))
            .then_with(|| rest(a.1).len().cmp(&rest(b.1).len()))
    });
    let mut rank = vec![0u32; texts.len()];
    let mut at = 0u32;
    for (i, &(head, k)) in order.iter().enumerate() {
        // One text in two encodings has one rank.
        if i > 0 {
            let (h, j) = order[i - 1];
            if h != head || rest(j) != rest(k) {
                at += 1;
            }
        }
        rank[k as usize] = at;
    }
    let distinct = if texts.is_empty() { 0 } else { at as usize + 1 };
    (rank, distinct)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn keys_order_the_values_then_nan_then_missing() {
        let na = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
        let x = [f64::NEG_INFINITY, -1.5, -0.0, 0.0, 2.0, f64::INFINITY];
        let k: Vec<u64> = x.iter().map(|&v| double_key(v)).collect();
        assert!(k.windows(2).all(|w| w[0] <= w[1]));
        assert_eq!(double_key(-0.0), double_key(0.0));
        assert!(double_key(f64::INFINITY) < NAN_KEY);
        assert_eq!(double_key(f64::NAN), NAN_KEY);
        assert_eq!(double_key(-f64::NAN), NAN_KEY);
        assert_eq!(double_key(na), MISSING_KEY);
        assert_eq!(integer_key(-1) + 1, integer_key(0));
        assert!(integer_key(i64::MIN) < integer_key(i64::MAX - 2));
        assert_eq!(integer_key(i64::MAX - 2), NAN_KEY - 1);
        assert_eq!(logical_key(Some(false)), 0);
        assert_eq!(logical_key(Some(true)), 1);
        assert_eq!(logical_key(None), MISSING_KEY);
        assert_eq!(level_key(2, 3), 2);
        assert_eq!(level_key(0, 3), MISSING_KEY);
        assert_eq!(level_key(4, 3), MISSING_KEY);
        assert_eq!(level_key(i32::MIN, 3), MISSING_KEY);
    }

    #[test]
    fn text_ranks_follow_code_points_with_one_rank_for_equal_texts() {
        // By bytes: "a" < "a\0" < "ab" < "a\u{e9}" (0x61 0xC3 0xA9) < "b".
        let (r, n) = text_ranks(&["b", "a", "b", "ab", "a\u{e9}", "a\u{0}"]);
        assert_eq!((r, n), (vec![4, 0, 4, 2, 3, 1], 5));
        // A prefix that every text shares.
        let shared = ["xxxxxxxxxx1", "xxxxxxxxxx0", "xxxxxxxxxx", "xxxxxxxxxx0"];
        assert_eq!(text_ranks(&shared), (vec![2, 1, 0, 1], 3));
        // Texts that differ after their first eight bytes.
        let after = ["a123456789z", "b", "a123456789a", "a123456789z"];
        assert_eq!(text_ranks(&after), (vec![1, 2, 0, 1], 3));
        assert_eq!(text_ranks::<&str>(&[]), (vec![], 0));
    }
}
