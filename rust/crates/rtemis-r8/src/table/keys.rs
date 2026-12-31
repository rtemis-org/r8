//! The keys of cells: one number of 64 bits for each cell of a column, whose
//! order is the order of a sort and whose equality is the equality of grouping,
//! of the set functions, and of joins. Numbers order by value, with `-0` and
//! `0` one key; logicals from `FALSE`; dates and date-times by instant, as
//! integers; factors by level; texts by their code points in UTF-8, as ranks
//! ([`text_ranks`]). The key of every value lies below [`NAN_KEY`], the key of
//! a `NaN` that is no `NA`, and [`MISSING_KEY`], the key of a missing cell,
//! orders last.

use std::collections::HashMap;
use std::hash::{BuildHasherDefault, Hasher};

use crate::memory::{MemoryRefusal, try_collect, try_vec, try_zeros};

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
#[inline]
pub fn double_key(x: f64) -> u64 {
    let bits = (x + 0.0).to_bits();
    // Each step is a selection and not a branch, so that a loop over a column
    // compiles to vectors: every bit of a negative number turns, and the sign of
    // another.
    let key = bits ^ ((bits as i64 >> 63) as u64 | 1 << 63);
    let key = if x.is_nan() { NAN_KEY } else { key };
    if crate::access::is_na_real(x) {
        MISSING_KEY
    } else {
        key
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
/// orders a text before the same text followed by zero bytes. The numbers are
/// ordered by the radix passes of [`super::sort`], and only the texts of one
/// number are compared, so that no comparison reads the texts of distinct
/// numbers. The working memory for each text is its number, its place and
/// the place of a pass, and its rank (`rules::calc`'s `TEXT_RANKS`); a vector
/// that the allocator refuses is the refusal [`MemoryRefusal::Failed`] of
/// `part`.
pub fn text_ranks<T: AsRef<str>>(
    texts: &[T],
    part: &'static str,
) -> Result<(Vec<u32>, usize), MemoryRefusal> {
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
    let head = |k: u32| {
        let t = rest(k);
        let mut head = [0u8; 8];
        let m = t.len().min(8);
        head[..m].copy_from_slice(&t[..m]);
        u64::from_be_bytes(head)
    };
    let heads: Vec<u64> = try_collect((0..texts.len() as u32).map(head), part)?;
    let mut order: Vec<u32> = try_collect(0..texts.len() as u32, part)?;
    super::sort::sort_by_passes(&mut order, &heads, part)?;
    // The texts of one number, by the bytes after it, then by length.
    let after = |k: u32| rest(k).get(8..).unwrap_or(&[]);
    for run in order.chunk_by_mut(|&a, &b| heads[a as usize] == heads[b as usize]) {
        if run.len() > 1 {
            crate::progress::tick_block();
            run.sort_unstable_by(|&a, &b| {
                after(a)
                    .cmp(after(b))
                    .then_with(|| rest(a).len().cmp(&rest(b).len()))
            });
        }
    }
    let mut rank: Vec<u32> = try_zeros(texts.len(), part)?;
    let mut at = 0u32;
    for (i, &k) in order.iter().enumerate() {
        // One text in two encodings has one rank.
        if i > 0 {
            let j = order[i - 1];
            if heads[j as usize] != heads[k as usize] || rest(j) != rest(k) {
                at += 1;
            }
        }
        rank[k as usize] = at;
    }
    let distinct = if texts.is_empty() { 0 } else { at as usize + 1 };
    Ok((rank, distinct))
}

/// The part of a call's memory that orders the cells of a column by their keys.
pub(crate) const RANKS: &str = "the ranks of the cells";

/// `(keys, threads) -> ranks`: the place of each cell in ascending order from 1, by its
/// key. Equal cells have the mean of their places. A missing cell
/// stays missing and `NaN` stays `NaN`, and neither is counted.
pub fn average_ranks(keys: &[u64], threads: usize) -> Result<Vec<f64>, MemoryRefusal> {
    let mut at: Vec<u32> = try_collect(0..keys.len() as u32, RANKS)?;
    super::sort::try_sort_by_keys(&mut at, keys, threads, RANKS)?;
    let missing = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
    let mut ranks = try_vec(keys.len(), missing, RANKS)?;
    let mut before = 0;
    // `NaN` and the missing cells are the last in the order.
    for equal in at.chunk_by(|&a, &b| keys[a as usize] == keys[b as usize]) {
        let rank = match keys[equal[0] as usize] {
            MISSING_KEY => break,
            NAN_KEY => f64::NAN,
            // The mean of the places `before + 1` to `before + equal.len()`.
            _ => before as f64 + (equal.len() + 1) as f64 / 2.0,
        };
        equal.iter().for_each(|&i| ranks[i as usize] = rank);
        before += equal.len();
    }
    Ok(ranks)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// [`text_ranks()`] of a call that its memory admits.
    fn ranked<T: AsRef<str>>(texts: &[T]) -> (Vec<u32>, usize) {
        text_ranks(texts, "the ranks").unwrap()
    }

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
        let (r, n) = ranked(&["b", "a", "b", "ab", "a\u{e9}", "a\u{0}"]);
        assert_eq!((r, n), (vec![4, 0, 4, 2, 3, 1], 5));
        // A prefix that every text shares.
        let shared = ["xxxxxxxxxx1", "xxxxxxxxxx0", "xxxxxxxxxx", "xxxxxxxxxx0"];
        assert_eq!(ranked(&shared), (vec![2, 1, 0, 1], 3));
        // Texts that differ after their first eight bytes.
        let after = ["a123456789z", "b", "a123456789a", "a123456789z"];
        assert_eq!(ranked(&after), (vec![1, 2, 0, 1], 3));
        assert_eq!(ranked::<&str>(&[]), (vec![], 0));
    }

    /// The ranks of `texts` by a sort of the standard library, which compares
    /// their bytes.
    fn reference_ranks(texts: &[String]) -> (Vec<u32>, usize) {
        let mut distinct: Vec<&str> = texts.iter().map(String::as_str).collect();
        distinct.sort_unstable();
        distinct.dedup();
        let rank = texts
            .iter()
            .map(|t| distinct.binary_search(&t.as_str()).unwrap() as u32)
            .collect();
        (rank, distinct.len())
    }

    #[test]
    fn text_ranks_by_radix_passes_equal_a_sort_of_the_bytes() {
        // Texts of every length to 20 bytes over a few letters, with runs of
        // one head, a shared prefix, and texts of more than 2^12 and 2^16, so
        // that the passes and the comparisons within a head both run.
        let mut state = 0x9e37_79b9_7f4a_7c15u64;
        let mut next = move || {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            state
        };
        for (n, prefix) in [(5_000usize, ""), (70_000, "id_"), (3_000, "same-prefix-")] {
            let texts: Vec<String> = (0..n)
                .map(|_| {
                    let len = (next() % 21) as usize;
                    let tail: String = (0..len)
                        .map(|_| ['a', 'b', 'z', '\u{e9}', '0'][(next() % 5) as usize])
                        .collect();
                    format!("{prefix}{tail}")
                })
                .collect();
            assert_eq!(ranked(&texts), reference_ranks(&texts), "{n} texts");
        }
    }
}
