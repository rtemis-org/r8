//! The rows of a file that a read keeps.

use std::cell::OnceCell;
use std::ops::Range;

/// The rows of a file that a read keeps, by their places from 0, one bit a row.
#[derive(Debug, Clone)]
pub(crate) struct RowsKept {
    /// The bit `r % 64` of the word `r / 64` is the row `r`.
    words: Vec<u64>,
    /// The rows of the file.
    of_file: u64,
    /// The rows kept.
    count: u64,
    /// [`RowsKept::places()`], listed once.
    places: OnceCell<Vec<u32>>,
}

impl RowsKept {
    /// None of the `of_file` rows of a file.
    pub(crate) fn none(of_file: u64) -> RowsKept {
        let words = usize::try_from(of_file.div_ceil(64)).unwrap_or(usize::MAX);
        RowsKept {
            words: vec![0; words],
            of_file,
            count: 0,
            places: OnceCell::new(),
        }
    }

    /// The rows of a file of `of_file` rows, where a bound of them made
    /// [`RowsKept::none()`].
    pub(crate) fn of_rows(mut self, of_file: u64) -> RowsKept {
        assert!(of_file <= self.of_file, "at most the bound of the rows");
        self.words.truncate(of_file.div_ceil(64) as usize);
        self.of_file = of_file;
        self
    }

    /// The rows of `rows`, or every one of a file of `of_file` rows, at `places`, positions
    /// among them from 0 and in order.
    pub(crate) fn at(rows: Option<&RowsKept>, of_file: u64, places: &[u32]) -> RowsKept {
        let mut kept = RowsKept::none(of_file);
        let Some(rows) = rows else {
            places.iter().for_each(|r| kept.keep(u64::from(*r)));
            return kept;
        };
        let mut places = places.iter().peekable();
        for (k, row) in rows.rows().enumerate() {
            if places.next_if(|p| **p as usize == k).is_some() {
                kept.keep(row);
            }
        }
        kept
    }

    /// Keeps the row `row` of the file.
    pub(crate) fn keep(&mut self, row: u64) {
        assert!(row < self.of_file, "a row of the file");
        debug_assert!(self.places.get().is_none(), "the rows are not listed");
        let (word, bit) = ((row / 64) as usize, 1 << (row % 64));
        self.count += u64::from(self.words[word] & bit == 0);
        self.words[word] |= bit;
    }

    /// Keeps each row of `rows`.
    pub(crate) fn keep_range(&mut self, rows: Range<u64>) {
        rows.for_each(|r| self.keep(r));
    }

    /// Whether the row `row` is kept.
    #[inline]
    pub(crate) fn holds(&self, row: u64) -> bool {
        self.words[(row / 64) as usize] >> (row % 64) & 1 == 1
    }

    /// Whether a row of `rows` is kept.
    pub(crate) fn holds_any(&self, rows: Range<u64>) -> bool {
        self.next(rows.start).is_some_and(|r| r < rows.end)
    }

    /// The first row kept from `row` on.
    fn next(&self, row: u64) -> Option<u64> {
        let first = (row / 64) as usize;
        let word = self.words.get(first)? >> (row % 64);
        if word != 0 {
            return Some(row + u64::from(word.trailing_zeros()));
        }
        let later = self.words[first + 1..].iter().position(|w| *w != 0)?;
        let at = first + 1 + later;
        Some(at as u64 * 64 + u64::from(self.words[at].trailing_zeros()))
    }

    /// The number of rows kept.
    pub(crate) fn count(&self) -> u64 {
        self.count
    }

    /// The number of rows of the file, with those left out.
    pub(crate) fn of_file(&self) -> u64 {
        self.of_file
    }

    /// The place in the file of the row `k` of those kept, or the number of rows of the file
    /// where fewer are kept.
    pub(crate) fn row(&self, k: u64) -> u64 {
        let mut left = k;
        for (word, bits) in self.words.iter().enumerate() {
            let count = u64::from(bits.count_ones());
            if left < count {
                let mut rows = (0..64).filter(|bit| bits >> bit & 1 == 1);
                let bit = rows.nth(left as usize).unwrap_or(0);
                return word as u64 * 64 + bit;
            }
            left -= count;
        }
        self.of_file
    }

    /// The rows kept, in order.
    pub(crate) fn rows(&self) -> impl Iterator<Item = u64> {
        std::iter::successors(self.next(0), |r| self.next(r + 1))
    }

    /// The rows kept as the places of cells, one list for every column that a read cuts to
    /// them.
    pub(crate) fn places(&self) -> &[u32] {
        self.places.get_or_init(|| {
            let place = |r| u32::try_from(r).expect("a file of at most 2^31 - 1 rows");
            self.rows().map(place).collect()
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_rows_kept_are_given_in_order() {
        let mut kept = RowsKept::none(200);
        assert_eq!((kept.count(), kept.rows().count()), (0, 0));
        assert!(!kept.holds_any(0..200));
        kept.keep_range(62..66);
        kept.keep(199);
        kept.keep(63);
        assert_eq!(kept.rows().collect::<Vec<_>>(), [62, 63, 64, 65, 199]);
        assert_eq!((kept.count(), kept.of_file()), (5, 200));
        let places: Vec<u64> = (0..6).map(|k| kept.row(k)).collect();
        assert_eq!(places, [62, 63, 64, 65, 199, 200]);
        assert!(kept.holds(64) && !kept.holds(66));
        assert!(kept.holds_any(65..70) && !kept.holds_any(66..199) && kept.holds_any(199..200));
        let some = RowsKept::at(Some(&kept), 200, &[1, 4]);
        assert_eq!(some.rows().collect::<Vec<_>>(), [63, 199]);
        let of_every = RowsKept::at(None, 200, &[1, 4]);
        assert_eq!(of_every.rows().collect::<Vec<_>>(), [1, 4]);
        assert_eq!(of_every.places(), [1, 4]);
        // A bound of the rows, and the rows themselves.
        let of_bound = of_every.clone().of_rows(70);
        assert_eq!((of_bound.of_file(), of_bound.row(2)), (70, 70));
        // A file without a row.
        assert_eq!(RowsKept::none(0).rows().count(), 0);
    }
}
