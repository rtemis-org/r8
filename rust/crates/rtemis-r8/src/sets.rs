//! The distinct values of a vector, with one definition of equality for every
//! host: `-0` equals `0`; `NaN` is one value, apart from a missing one; texts
//! are equal by their code points in UTF-8. A missing value is no distinct
//! value. The kernel of R8's set functions, which the counts of reports use.
//!
//! spec: R8/base#design

use hashbrown::HashSet;

/// The widest range of integers that a set of bits holds, as the grouping of
/// tables holds its direct places: above it, a hash.
const DIRECT: u64 = 1 << 22;

/// The number of distinct values of `x` other than `missing`: by a set of bits
/// over their range where it is at most [`DIRECT`] or twice the length of `x`,
/// and by a hash otherwise.
pub fn distinct_integers(x: &[i32], missing: i32) -> u64 {
    let (lo, hi) = x
        .iter()
        .filter(|&&v| v != missing)
        .fold((i32::MAX, i32::MIN), |(lo, hi), &v| (lo.min(v), hi.max(v)));
    if lo > hi {
        return 0;
    }
    let width = (i64::from(hi) - i64::from(lo) + 1) as u64;
    if width <= DIRECT.max(2 * x.len() as u64) {
        let mut bits = vec![0u64; width.div_ceil(64) as usize];
        let mut n = 0u64;
        for &v in x {
            if v != missing {
                let at = (i64::from(v) - i64::from(lo)) as usize;
                let (word, bit) = (at / 64, 1u64 << (at % 64));
                n += u64::from(bits[word] & bit == 0);
                bits[word] |= bit;
            }
        }
        return n;
    }
    let mut seen: HashSet<i32> = HashSet::new();
    for &v in x {
        if v != missing {
            seen.insert(v);
        }
    }
    seen.len() as u64
}

/// The number of distinct values of `x` other than `missing`.
pub fn distinct_times(x: &[i64], missing: i64) -> u64 {
    let mut seen: HashSet<i64> = HashSet::new();
    for &v in x {
        if v != missing {
            seen.insert(v);
        }
    }
    seen.len() as u64
}

/// The number of distinct doubles of `x` other than R's missing value, whose bits
/// are [`crate::abi::NA_DOUBLE_BITS`].
pub fn distinct_doubles(x: &[f64]) -> u64 {
    let mut seen: HashSet<u64> = HashSet::new();
    for &v in x {
        if v.to_bits() == crate::abi::NA_DOUBLE_BITS {
            continue;
        }
        seen.insert(double_key(v));
    }
    seen.len() as u64
}

/// The key of a double for equality: `-0` and `0` are one key, and every `NaN` is
/// one key.
pub fn double_key(v: f64) -> u64 {
    if v.is_nan() {
        f64::NAN.to_bits()
    } else {
        (v + 0.0).to_bits()
    }
}

/// The number of distinct texts of `x`, `None` being missing.
pub fn distinct_texts<'a>(x: impl IntoIterator<Item = Option<&'a str>>) -> u64 {
    let mut seen: HashSet<&'a str> = HashSet::new();
    for t in x.into_iter().flatten() {
        seen.insert(t);
    }
    seen.len() as u64
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn distinct_values_have_one_definition_of_equality() {
        let na = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
        assert_eq!(
            distinct_doubles(&[0.0, -0.0, f64::NAN, -f64::NAN, na, 1.5]),
            3
        );
        assert_eq!(distinct_integers(&[1, 2, 1, i32::MIN], i32::MIN), 2);
        // A range wider than the set of bits takes the hash.
        assert_eq!(distinct_integers(&[i32::MAX, -i32::MAX, 0, 0], i32::MIN), 3);
        assert_eq!(distinct_integers(&[i32::MIN, i32::MIN], i32::MIN), 0);
        assert_eq!(distinct_times(&[5, 5, i64::MIN], i64::MIN), 1);
        assert_eq!(distinct_texts([Some("a"), None, Some("a"), Some("A")]), 2);
    }
}
