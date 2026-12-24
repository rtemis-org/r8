//! A range of the elements of a shared vector.

use std::fmt;
use std::ops::{Deref, Range};
use std::sync::Arc;

use crate::memory::{MemoryRefusal, try_with_capacity};

/// A range of the elements of a vector that an [`Arc`] shares. A clone and a
/// slice raise the count of the vector and copy no element. The vector is
/// written before it is shared and never after, so that every thread reads it
/// without a lock.
///
/// The elements of two slices compare through `Deref`, by the equality that the
/// caller chooses: `==` of doubles holds no missing value equal to another.
///
/// A slice of a part of a vector keeps the whole vector in memory, except a
/// slice of no elements, which holds none.
///
/// ```
/// use rtemis_r8::table::owned::ArcSlice;
/// let days = ArcSlice::from(vec![19_000, 19_007, 19_014]);
/// assert_eq!(days.slice(1..3)[..], [19_007, 19_014]);
/// ```
pub struct ArcSlice<T> {
    owner: Arc<Vec<T>>,
    /// The position of the first element in `owner`; `start + len` is at most
    /// the length of `owner`.
    start: usize,
    len: usize,
}

impl<T> ArcSlice<T> {
    /// The elements at the positions `range` of this slice, without a copy.
    ///
    /// # Panics
    ///
    /// Panics where `range` ends before its start or beyond the slice, as the
    /// index of a slice does.
    pub fn slice(&self, range: Range<usize>) -> ArcSlice<T> {
        let len = self[range.clone()].len();
        if len == 0 {
            return ArcSlice::default();
        }
        ArcSlice {
            owner: Arc::clone(&self.owner),
            start: self.start + range.start,
            len,
        }
    }

    /// The bytes of the elements of the slice; the vector that it shares may
    /// hold more.
    pub fn held_bytes(&self) -> u64 {
        std::mem::size_of_val::<[T]>(self) as u64
    }

    /// The bytes allocated for the vector that the slice shares, its spare
    /// capacity included.
    pub fn allocated_bytes(&self) -> u64 {
        self.owner.capacity() as u64 * std::mem::size_of::<T>() as u64
    }
}

impl<T: Copy> ArcSlice<T> {
    /// The elements in a vector of their own, without spare capacity, or the
    /// refusal [`MemoryRefusal::Failed`] of `part`.
    pub(super) fn compacted(&self, part: &'static str) -> Result<ArcSlice<T>, MemoryRefusal> {
        let mut elements = try_with_capacity(self.len, part)?;
        elements.extend_from_slice(self);
        Ok(elements.into())
    }
}

/// The elements of a vector, moved without a copy; the vector keeps its spare
/// capacity.
impl<T> From<Vec<T>> for ArcSlice<T> {
    fn from(elements: Vec<T>) -> Self {
        ArcSlice {
            len: elements.len(),
            start: 0,
            owner: Arc::new(elements),
        }
    }
}

impl<T> Deref for ArcSlice<T> {
    type Target = [T];

    fn deref(&self) -> &[T] {
        &self.owner[self.start..self.start + self.len]
    }
}

impl<T> Clone for ArcSlice<T> {
    fn clone(&self) -> Self {
        ArcSlice {
            owner: Arc::clone(&self.owner),
            ..*self
        }
    }
}

/// The slice of no elements.
impl<T> Default for ArcSlice<T> {
    fn default() -> Self {
        ArcSlice::from(Vec::new())
    }
}

/// The elements, as a slice prints them.
impl<T: fmt::Debug> fmt::Debug for ArcSlice<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&**self, f)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_slice_of_a_slice_reads_the_vector_in_place() {
        let cells = vec![10, 11, 12, 13, 14, 15];
        let at = cells.as_ptr();
        let x = ArcSlice::from(cells);
        assert_eq!(x.as_ptr(), at, "the vector is moved, not copied");
        let y = x.slice(1..5);
        let z = y.slice(1..3);
        assert_eq!(y[..], [11, 12, 13, 14]);
        assert_eq!(z[..], [12, 13]);
        assert_eq!(z.as_ptr(), at.wrapping_add(2));
        assert_eq!(z.clone().as_ptr(), z.as_ptr());
        assert_eq!(z.allocated_bytes(), x.held_bytes(), "the whole vector");
        assert_eq!((x.held_bytes(), z.held_bytes()), (24, 8));
        drop((x, y));
        assert_eq!(z[..], [12, 13], "a slice outlives the slice it came from");
    }

    #[test]
    fn a_slice_of_no_elements_releases_the_vector() {
        let x = ArcSlice::from(vec![1.5, 2.5]);
        let vector = Arc::downgrade(&x.owner);
        let empty = [x.slice(0..0), x.slice(1..1), x.slice(2..2)];
        let part = x.slice(1..2);
        drop(x);
        assert!(vector.upgrade().is_some(), "a slice of a part holds it");
        drop(part);
        assert!(vector.upgrade().is_none());
        assert!(empty.iter().all(|e| e.is_empty()));
        assert!(ArcSlice::<i32>::default().slice(0..0).is_empty());
    }

    #[test]
    fn a_range_outside_the_slice_panics() {
        let x = ArcSlice::from(vec![1, 2, 3, 4]).slice(1..3);
        // The vector holds the position 2 of the slice; the slice does not.
        #[allow(clippy::reversed_empty_ranges)]
        for range in [0..3, 3..3, 2..1, 1..usize::MAX] {
            let sliced = std::panic::catch_unwind(|| x.slice(range.clone()));
            assert!(sliced.is_err(), "{range:?}");
        }
    }

    #[test]
    fn two_threads_read_one_vector() {
        let x = ArcSlice::from((0..1000i64).collect::<Vec<_>>());
        let halves = [x.slice(0..500), x.slice(500..1000)];
        let sums = halves.map(|h| std::thread::spawn(move || h.iter().sum::<i64>()));
        let total: i64 = sums.into_iter().map(|t| t.join().unwrap()).sum();
        assert_eq!(total, (0..1000).sum::<i64>());
    }
}
