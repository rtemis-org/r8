//! The storage of a column of texts. Every function that reads the offsets,
//! the bytes, or the validity bits stands in this file, so that the rest of the
//! crate and every host read a column through its cells.

use std::borrow::Cow;
use std::fmt;
use std::ops::Range;
use std::ptr;
use std::sync::Arc;

use super::text_cells::WALK;
use super::{Error, TableError};
use crate::abi::NA_INTEGER;
use crate::access::{MISSING_ANSWER, TextTest, count_where};
use crate::memory::{MemoryRefusal, try_collect, try_with_capacity, try_zeros};
use crate::message::group_digits;
use crate::progress::tick_block;

/// The texts of a column, of which a cell may be missing. A clone and a slice
/// share the texts and copy none; a slice of no cells holds none. A missing
/// cell is `None`, apart from the empty text. Two columns are equal where their
/// cells are, whatever each shares.
///
/// The storage is private, one of two: 64-bit offsets, the bytes of the texts in
/// UTF-8, and a bit for each cell, 0 where it is missing, which [`TextBuilder`]
/// makes; or 32-bit codes into a pool of texts, where texts repeat, which
/// [`TextColumn::from_dictionary()`] makes. No reader sees which one a column has.
#[derive(Clone, Default)]
pub struct TextColumn {
    /// The texts of the cells, or, beside `codes`, the pool, whose cells all hold
    /// a text.
    owner: Arc<TextBuilder>,
    /// The position of the first cell in `codes`, or in `owner` without them;
    /// `start + len` is at most the number of cells there.
    start: usize,
    len: usize,
    /// For each cell, the place of its text in the pool, from 1, or
    /// [`NA_INTEGER`], as a factor's codes; `None` where `owner` holds the cells.
    codes: Option<Arc<Vec<i32>>>,
}

/// A column holds codes where its cells are at least this many times the texts of
/// its pool: a code takes 4 bytes beside an offset's 8, and an operation reads a
/// repeated text once.
pub(super) const REPEATED: usize = 2;

/// The offsets, the bytes, and the validity bitmap of [`TextColumn::arrow_parts()`].
type ArrowParts<'a> = (Cow<'a, [u64]>, Cow<'a, [u8]>, Option<Vec<u8>>);

/// The texts of a pool that a column needs: the new code of each old one, 0 for a
/// text of no cell, their number, and the bytes of a pool of them alone.
struct Needed {
    map: Vec<i32>,
    texts: usize,
    bytes: u64,
}

/// The bytes of a pool of `texts` texts of `bytes` bytes.
fn pool_bytes(texts: usize, bytes: u64) -> u64 {
    (texts as u64 + 1) * 8 + bytes
}

/// Writes whether `f` holds for the start and the end of each text of `offsets`.
#[inline]
fn answer(offsets: &[u64], out: &mut [u8], f: impl Fn(usize, usize) -> bool) {
    for (to, w) in out.iter_mut().zip(offsets.windows(2)) {
        *to = u8::from(f(w[0] as usize, w[1] as usize));
    }
}

/// Whether the bytes are those of `t`, of one length. The first byte decides most
/// texts without a call of the comparison of memory.
#[inline]
fn same(x: &[u8], t: &[u8]) -> bool {
    x.first() == t.first() && x == t
}

/// The start and the end of the text of each cell in the bytes of the storage,
/// `None` for a missing cell. [`Iterator::fold()`] tells the two storages apart
/// once, and `next()` at each cell.
enum Bounds<'a> {
    /// `present` is the storage where it holds validity bits, and `at` the cell of
    /// the next window.
    Offsets {
        windows: std::slice::Windows<'a, u64>,
        present: Option<&'a TextBuilder>,
        at: usize,
    },
    Codes {
        codes: std::slice::Iter<'a, i32>,
        pool: &'a [u64],
    },
}

/// The bounds of the text of the code `code` in the pool of the offsets `pool`.
#[inline]
fn coded(code: i32, pool: &[u64]) -> Option<(u64, u64)> {
    (code != NA_INTEGER).then(|| (pool[code as usize - 1], pool[code as usize]))
}

impl Iterator for Bounds<'_> {
    type Item = Option<(u64, u64)>;

    #[inline]
    fn next(&mut self) -> Option<Self::Item> {
        match self {
            Bounds::Offsets {
                windows,
                present,
                at,
            } => {
                let w = windows.next()?;
                let i = *at;
                *at += 1;
                Some(
                    present
                        .is_none_or(|x| x.is_present(i))
                        .then(|| (w[0], w[1])),
                )
            }
            Bounds::Codes { codes, pool } => codes.next().map(|&c| coded(c, pool)),
        }
    }

    #[inline]
    fn size_hint(&self) -> (usize, Option<usize>) {
        let n = match self {
            Bounds::Offsets { windows, .. } => windows.len(),
            Bounds::Codes { codes, .. } => codes.len(),
        };
        (n, Some(n))
    }

    #[inline]
    fn fold<B, F: FnMut(B, Self::Item) -> B>(self, init: B, mut f: F) -> B {
        match self {
            // One loop with and without validity bits: the compiler writes a caller's
            // closure into few loops, and calls it for each cell where there are more.
            Bounds::Offsets {
                windows,
                present,
                at,
            } => windows.zip(at..).fold(init, |b, (w, i)| {
                let is_present = present.is_none_or(|x| x.is_present(i));
                f(b, is_present.then(|| (w[0], w[1])))
            }),
            Bounds::Codes { codes, pool } => codes.fold(init, |b, &c| f(b, coded(c, pool))),
        }
    }
}

impl ExactSizeIterator for Bounds<'_> {}

impl TextColumn {
    /// `(codes, texts) -> column`: the cells whose text is `texts[code - 1]`, or
    /// that are missing at the code `i32::MIN`, as a `.r8d` file and a dictionary
    /// of Arrow hold them. A text may stand twice in `texts`, or in no cell. The
    /// codes become the storage without a copy where the texts repeat.
    ///
    /// The refusals: a code that is no place in `texts`
    /// (`value_problems_argument`), and the memory of the texts.
    pub fn from_dictionary<T: AsRef<str>>(
        codes: Vec<i32>,
        texts: &[T],
    ) -> Result<TextColumn, Error> {
        let n = i32::try_from(texts.len()).unwrap_or(i32::MAX);
        let refused = |at: usize| {
            let (c, texts) = (codes[at], group_digits(n as u64));
            let at = group_digits(at as u64);
            Error::from(TableError::Parts(format!(
                "`codes` must hold the number of one of the {texts} texts, from 1, or `i32::MIN` for a missing cell, not {c} at position {at}, counted from 0"
            )))
        };
        let part = "the texts";
        if texts.len().saturating_mul(REPEATED) > codes.len() {
            let mut cells = TextBuilder::with_capacity(codes.len(), part)?;
            for (at, &c) in codes.iter().enumerate() {
                if c == NA_INTEGER {
                    cells.push_missing();
                    continue;
                }
                // A code below 1 wraps to a place beyond every text.
                match texts.get((c as usize).wrapping_sub(1)) {
                    Some(t) => cells.push(t.as_ref()),
                    None => return Err(refused(at)),
                }
            }
            return Ok(cells.finish()?);
        }
        // Every code is read, without a branch, so that the loop compiles to vectors.
        let outside = |&c: &i32| c != NA_INTEGER && (c < 1 || c > n);
        if codes.iter().fold(false, |any, c| any | outside(c)) {
            let at = codes.iter().position(outside).expect("a code outside");
            return Err(refused(at));
        }
        let bytes = texts.iter().map(|t| t.as_ref().len() as u64).sum();
        let mut pool = TextBuilder::with_capacity(texts.len(), part)?;
        pool.reserve_texts(bytes, part)?;
        texts.iter().for_each(|t| pool.push(t.as_ref()));
        Ok(TextColumn::of_codes(codes, &pool.finish()?))
    }

    /// The cells as a column of codes, whatever the number of their texts, each text
    /// at the place of its first cell: the second storage of the same cells, for the
    /// tests of an operation over both.
    #[doc(hidden)]
    pub fn to_codes(&self) -> Result<TextColumn, MemoryRefusal> {
        let mut index = std::collections::HashMap::new();
        let mut pool = TextBuilder::default();
        let code = |cell: Option<_>| match cell {
            None => NA_INTEGER,
            Some(t) => *index.entry(t).or_insert_with(|| {
                pool.push(t);
                pool.len() as i32
            }),
        };
        let codes: Vec<i32> = self.iter().map(code).collect();
        Ok(TextColumn::of_codes(codes, &pool.finish()?))
    }

    /// The column of `codes`, each a place in `pool` from 1 or [`NA_INTEGER`],
    /// where `pool` is a pool: a whole column of offsets without a missing cell.
    fn of_codes(codes: Vec<i32>, pool: &TextColumn) -> TextColumn {
        if codes.is_empty() {
            return TextColumn::default();
        }
        TextColumn {
            owner: Arc::clone(&pool.owner),
            start: 0,
            len: codes.len(),
            codes: Some(Arc::new(codes)),
        }
    }

    /// The codes of the cells, `None` for a column of offsets.
    pub(super) fn codes(&self) -> Option<&[i32]> {
        (self.codes.as_ref()).map(|codes| &codes[self.start..self.start + self.len])
    }

    /// The column of `codes`, places in the pool of this one, which holds codes. A
    /// pool that takes more bytes than the codes is replaced by the texts of the
    /// cells where they take less than half of its bytes, so that a column holds at
    /// most twice what its cells need; where the allocator refuses the smaller
    /// pool, the column shares the larger.
    pub(super) fn with_codes(&self, codes: Vec<i32>) -> TextColumn {
        debug_assert!(self.codes.is_some(), "a column of codes");
        let made = TextColumn {
            owner: Arc::clone(&self.owner),
            start: 0,
            len: codes.len(),
            codes: Some(Arc::new(codes)),
        };
        if made.is_empty() {
            return TextColumn::default();
        }
        match made.needed("the texts") {
            Ok(Some(needed)) => made.reduced(&needed, "the texts").unwrap_or(made),
            _ => made,
        }
    }

    /// The texts that the cells need, where a pool of them alone replaces the one
    /// of the column ([`TextColumn::with_codes()`]); `None` where the pool stays.
    fn needed(&self, part: &'static str) -> Result<Option<Needed>, MemoryRefusal> {
        let (Some(codes), pool) = (self.codes(), &*self.owner) else {
            return Ok(None);
        };
        let whole = pool_bytes(pool.len(), pool.bytes.len() as u64);
        if whole <= codes.len() as u64 * 4 {
            return Ok(None);
        }
        let mut map: Vec<i32> = try_zeros(pool.len(), part)?;
        for &c in codes.iter().filter(|&&c| c != NA_INTEGER) {
            map[c as usize - 1] = 1;
        }
        let (mut texts, mut bytes) = (0, 0);
        for (to, w) in map.iter_mut().zip(pool.offsets.windows(2)) {
            if *to != 0 {
                texts += 1;
                bytes += w[1] - w[0];
                *to = texts as i32;
            }
        }
        let bytes = pool_bytes(texts, bytes);
        Ok((bytes < whole / 2).then_some(Needed { map, texts, bytes }))
    }

    /// The cells in codes of their own over a pool of the texts `needed` alone.
    fn reduced(&self, needed: &Needed, part: &'static str) -> Result<TextColumn, MemoryRefusal> {
        let codes = self.codes().expect("a column of codes");
        let to = |&c: &i32| match c {
            NA_INTEGER => c,
            c => needed.map[c as usize - 1],
        };
        let codes: Vec<i32> = try_collect(codes.iter().map(to), part)?;
        let mut pool = TextBuilder::with_capacity(needed.texts, part)?;
        pool.reserve_texts(needed.bytes - pool_bytes(needed.texts, 0), part)?;
        for (i, _) in needed.map.iter().enumerate().filter(|(_, c)| **c != 0) {
            pool.push(self.owner.text(i));
        }
        Ok(TextColumn::of_codes(codes, &pool.finish()?))
    }

    /// The cells as a column of offsets, a column of codes copied into one.
    pub(super) fn expanded(&self, part: &'static str) -> Result<TextColumn, MemoryRefusal> {
        if self.codes.is_none() {
            return Ok(self.clone());
        }
        let mut made = TextBuilder::with_capacity(self.len, part)?;
        made.reserve_texts(self.text_bytes(), part)?;
        made.append(self);
        made.finish()
    }

    /// Whether the two columns share one pool.
    pub(super) fn shares_pool(&self, other: &TextColumn) -> bool {
        self.codes.is_some() && other.codes.is_some() && Arc::ptr_eq(&self.owner, &other.owner)
    }

    /// The number of texts of the pool, 0 for a column of offsets.
    pub(super) fn pool_len(&self) -> usize {
        self.codes.as_ref().map_or(0, |_| self.owner.len())
    }

    /// The texts of the pool in the order of their codes, or the cells of a column
    /// of offsets.
    pub(super) fn texts(&self) -> impl ExactSizeIterator<Item = Option<&str>> {
        let range = match self.codes {
            Some(_) => 0..self.owner.len(),
            None => self.start..self.start + self.len,
        };
        range.map(|i| self.owner.get(i))
    }

    /// The cells over the pool `pool`, which holds the text of the code `c` at the
    /// code `map[c - 1]`, or at `c` where `map` is `None`; those of a column of
    /// offsets have the codes `map`. `pool` is a column of codes, whose pool is
    /// meant, or a whole column of offsets.
    pub(super) fn over(
        &self,
        pool: &TextColumn,
        map: Option<Vec<i32>>,
        part: &'static str,
    ) -> Result<TextColumn, MemoryRefusal> {
        let codes = match (self.codes(), map) {
            (Some(_), None) => {
                return Ok(TextColumn {
                    owner: Arc::clone(&pool.owner),
                    ..self.clone()
                });
            }
            (Some(codes), Some(map)) => {
                let to = |&c: &i32| {
                    if c == NA_INTEGER {
                        c
                    } else {
                        map[c as usize - 1]
                    }
                };
                try_collect(codes.iter().map(to), part)?
            }
            (None, map) => map.unwrap_or_default(),
        };
        // A column of no cells holds codes too, for the operation reads the storage of
        // each column.
        Ok(TextColumn {
            owner: Arc::clone(&pool.owner),
            start: 0,
            len: codes.len(),
            codes: Some(Arc::new(codes)),
        })
    }

    /// The number of cells.
    pub fn len(&self) -> usize {
        self.len
    }

    /// Whether the column has no cell.
    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    /// The text of the cell `i`, `None` for a missing one.
    ///
    /// # Panics
    ///
    /// Panics where `i` is no position of the column.
    #[inline]
    pub fn get(&self, i: usize) -> Option<&str> {
        assert!(i < self.len, "cell {i} of a column of {} cells", self.len);
        match self.codes() {
            None => self.owner.get(self.start + i),
            Some(codes) => {
                let code = codes[i];
                (code != NA_INTEGER).then(|| self.owner.text(code as usize - 1))
            }
        }
    }

    /// The cells in order.
    #[inline]
    pub fn iter(&self) -> impl ExactSizeIterator<Item = Option<&str>> {
        self.iter_in(0..self.len)
    }

    /// The cells at the positions `range`, in order.
    #[inline]
    pub(super) fn iter_in(
        &self,
        range: Range<usize>,
    ) -> impl ExactSizeIterator<Item = Option<&str>> {
        self.bounds(range)
            .map(|w| w.map(|(start, end)| &self.owner.bytes[start as usize..end as usize]))
    }

    /// Writes the answers of `test` for the cells from `from` into `out`, as
    /// [`crate::access::Access::test_texts()`] states them; `false` for a column of
    /// codes. The lengths are compared first, so a text that is too short
    /// for the constant is not read.
    ///
    /// # Panics
    ///
    /// Panics where `out` ends beyond the column.
    pub(super) fn test_in(&self, from: usize, test: TextTest<'_>, out: &mut [u8]) -> bool {
        let range = from..from + out.len();
        assert!(range.end <= self.len, "{range:?} of {} cells", self.len);
        if self.codes.is_some() {
            return false;
        }
        let (x, first) = (&*self.owner, self.start + from);
        let offsets = &x.offsets[first..=first + out.len()];
        let bytes = x.bytes.as_bytes();
        // The constant is whole UTF-8, so equal bytes are equal characters.
        match test {
            TextTest::Equals(t) => {
                let t = t.as_bytes();
                answer(offsets, out, |a, b| {
                    b - a == t.len() && same(&bytes[a..b], t)
                });
            }
            TextTest::StartsWith(t) => {
                let t = t.as_bytes();
                answer(offsets, out, |a, b| {
                    b - a >= t.len() && same(&bytes[a..a + t.len()], t)
                });
            }
            TextTest::EndsWith(t) => {
                let t = t.as_bytes();
                answer(offsets, out, |a, b| {
                    b - a >= t.len() && same(&bytes[b - t.len()..b], t)
                });
            }
        }
        if !x.validity.is_empty() {
            for (i, to) in out.iter_mut().enumerate() {
                if !x.is_present(first + i) {
                    *to = MISSING_ANSWER;
                }
            }
        }
        true
    }

    /// The number of bytes of each text in order, `None` for a missing cell,
    /// without a read of the texts.
    #[inline]
    pub fn byte_lens(&self) -> impl ExactSizeIterator<Item = Option<u64>> {
        self.bounds(0..self.len)
            .map(|w| w.map(|(start, end)| end - start))
    }

    /// The number of bytes of the text of the cell `i`, 0 for a missing one,
    /// without a read of the text.
    ///
    /// # Panics
    ///
    /// Panics where `i` is no position of the column.
    #[inline]
    pub(super) fn byte_len(&self, i: usize) -> u64 {
        assert!(i < self.len, "cell {i} of a column of {} cells", self.len);
        let offsets = &self.owner.offsets;
        match self.codes() {
            None => offsets[self.start + i + 1] - offsets[self.start + i],
            Some(codes) => coded(codes[i], offsets).map_or(0, |(start, end)| end - start),
        }
    }

    /// Whether a cell is missing; a column whose storage holds no validity bit
    /// answers without a walk.
    pub(super) fn any_missing(&self) -> bool {
        if let Some(codes) = self.codes() {
            return codes.contains(&NA_INTEGER);
        }
        !self.owner.validity.is_empty() && self.bounds(0..self.len).any(|w| w.is_none())
    }

    /// The number of missing cells, from the codes or the validity bits alone.
    pub(super) fn count_missing(&self) -> usize {
        if let Some(codes) = self.codes() {
            return count_where(codes, |c| c == NA_INTEGER);
        }
        let x = &*self.owner;
        if x.validity.is_empty() {
            return 0;
        }
        let end = self.start + self.len;
        // The cells of whole bytes, and those before and after them.
        let from = self.start.next_multiple_of(8).min(end);
        let to = (end / 8 * 8).max(from);
        let single = |cells: Range<usize>| cells.filter(|&i| !x.is_present(i)).count();
        let whole = x.validity[from / 8..to / 8].iter();
        let whole: usize = whole.map(|bits| bits.count_zeros() as usize).sum();
        single(self.start..from) + whole + single(to..end)
    }

    /// Whether a text holds a NUL character, from one search of the bytes, and of
    /// the cells where the pool of their codes holds one.
    pub(super) fn any_nul(&self) -> bool {
        if self.codes.is_some() {
            let in_pool = self.owner.bytes.as_bytes().contains(&0);
            return in_pool && self.iter().flatten().any(|t| t.contains('\0'));
        }
        let offsets = &self.owner.offsets;
        let (from, to) = (offsets[self.start], offsets[self.start + self.len]);
        self.owner.bytes.as_bytes()[from as usize..to as usize].contains(&0)
    }

    /// The start and the end of each text of `range` in the bytes, `None` for a
    /// missing cell. The walk reads no validity bit where the storage holds none.
    #[inline]
    fn bounds(&self, range: Range<usize>) -> Bounds<'_> {
        assert!(range.end <= self.len, "the cells of a column");
        let x = &*self.owner;
        match self.codes() {
            Some(codes) => Bounds::Codes {
                codes: codes[range].iter(),
                pool: &x.offsets,
            },
            None => Bounds::Offsets {
                windows: x.offsets[self.start + range.start..=self.start + range.end].windows(2),
                present: (!x.validity.is_empty()).then_some(x),
                at: self.start + range.start,
            },
        }
    }

    /// The cells at the positions `range`, without a copy.
    ///
    /// # Panics
    ///
    /// Panics where `range` ends before its start or beyond the column.
    pub fn slice(&self, range: Range<usize>) -> TextColumn {
        assert!(
            range.start <= range.end && range.end <= self.len,
            "the cells {range:?} of a column of {} cells",
            self.len
        );
        if range.is_empty() {
            return TextColumn::default();
        }
        TextColumn {
            owner: Arc::clone(&self.owner),
            start: self.start + range.start,
            len: range.len(),
            codes: self.codes.clone(),
        }
    }

    /// The bytes that the cells of the column take: their offsets, their texts,
    /// and, where the column that they share has a missing cell, their bits; or
    /// their codes and the pool, of which the texts of the cells alone are counted
    /// where a copy holds these alone. The storage that the column shares may hold
    /// more.
    pub fn held_bytes(&self) -> u64 {
        if self.codes.is_some() {
            return self.coded_bytes();
        }
        let bits = match self.owner.validity.is_empty() {
            true => 0,
            false => self.len.div_ceil(8) as u64,
        };
        self.len as u64 * 8 + self.text_bytes() + bits
    }

    /// The bytes of the codes and of the pool of a copy of the cells.
    fn coded_bytes(&self) -> u64 {
        let pool = match self.needed("the texts") {
            Ok(Some(needed)) => needed.bytes,
            _ => pool_bytes(self.owner.len(), self.owner.bytes.len() as u64),
        };
        self.len as u64 * 4 + pool
    }

    /// The bytes of the texts of the cells, from the first offset and the last, or
    /// from a walk of the codes.
    pub(super) fn text_bytes(&self) -> u64 {
        if self.codes.is_some() {
            return self.byte_lens().map(Option::unwrap_or_default).sum();
        }
        let offsets = &self.owner.offsets;
        offsets[self.start + self.len] - offsets[self.start]
    }

    /// The bytes of the texts of a column of offsets at the positions `rows`, `None`
    /// where one lies outside the column. The loop reads one slice of the offsets, and
    /// tests the storage at no cell.
    pub(super) fn bytes_at(&self, rows: &[u32]) -> Option<u64> {
        debug_assert!(self.codes.is_none(), "the kernels gather codes");
        let from = &self.owner.offsets[self.start..=self.start + self.len];
        let mut sum = 0;
        for rows in rows.chunks(WALK) {
            tick_block();
            for &row in rows {
                let row = row as usize;
                sum += from.get(row + 1)? - from[row];
            }
        }
        Some(sum)
    }

    /// The bytes allocated for the storage that the column shares, its spare
    /// capacity included.
    pub(super) fn allocated_bytes(&self) -> u64 {
        let x = &*self.owner;
        let texts = x.offsets.capacity() * 8 + x.bytes.capacity() + x.validity.capacity();
        let codes = self.codes.as_ref().map_or(0, |codes| codes.capacity() * 4);
        (texts + codes) as u64
    }

    /// The bytes that [`TextColumn::compacted()`] allocates: an offset more
    /// than the cells, the texts, and the bits where a cell is missing; or the
    /// codes and the pool.
    pub(super) fn compact_bytes(&self) -> u64 {
        if self.codes.is_some() {
            return self.coded_bytes();
        }
        (self.len as u64 + 1) * 8 + self.text_bytes() + self.compact_bits() as u64
    }

    /// The bytes of the bits of the cells, 0 where none is missing.
    fn compact_bits(&self) -> usize {
        match self.any_missing() {
            true => self.len.div_ceil(8),
            false => 0,
        }
    }

    /// The first `n` bytes of the bits of the cells of a column of offsets, the first
    /// cell at the lowest bit of the first byte. A bit past the last cell may be 0 or 1.
    fn window_bits(&self, n: usize) -> impl ExactSizeIterator<Item = u8> {
        // Each byte of the bits takes the end of one byte of the storage and,
        // where the window starts within a byte, the start of the next.
        let (at, shift) = (self.start / 8, self.start % 8);
        let validity = &self.owner.validity;
        let bits = move |i: usize| u16::from(validity.get(i).copied().unwrap_or(u8::MAX));
        (0..n).map(move |i| ((bits(at + i) | (bits(at + i + 1) << 8)) >> shift) as u8)
    }

    /// The validity bitmap of the cells of a column of offsets, whose bits past the
    /// last cell are 0; `None` where no cell is missing.
    fn arrow_validity(&self, part: &'static str) -> Result<Option<Vec<u8>>, MemoryRefusal> {
        let n_bits = self.compact_bits();
        if n_bits == 0 {
            return Ok(None);
        }
        let mut bits = try_collect(self.window_bits(n_bits), part)?;
        if !self.len.is_multiple_of(8) {
            bits[n_bits - 1] &= (1 << (self.len % 8)) - 1;
        }
        Ok(Some(bits))
    }

    /// The offsets, the bytes, and the validity bitmap of the cells, as
    /// [`super::ArrowBuffers`] states them: the storage of a column of offsets,
    /// borrowed, or the texts of a column of codes written out in the memory of `part`.
    pub(super) fn arrow_parts(&self, part: &'static str) -> Result<ArrowParts<'_>, MemoryRefusal> {
        if self.codes.is_none() {
            let offsets = &self.owner.offsets[self.start..=self.start + self.len];
            let bytes = self.owner.bytes.as_bytes();
            return Ok((offsets.into(), bytes.into(), self.arrow_validity(part)?));
        }
        let made = self.expanded(part)?;
        let validity = made.arrow_validity(part)?;
        let owner = Arc::into_inner(made.owner).expect("a storage that no other column shares");
        Ok((
            owner.offsets.into(),
            owner.bytes.into_bytes().into(),
            validity,
        ))
    }

    /// The cells in a storage of their own, without spare capacity, or the
    /// refusal [`MemoryRefusal::Failed`] of `part`. Codes of their own share the
    /// pool, or hold a smaller one ([`TextColumn::with_codes()`]).
    pub(super) fn compacted(&self, part: &'static str) -> Result<TextColumn, MemoryRefusal> {
        if let Some(codes) = self.codes() {
            return match self.needed(part)? {
                Some(needed) => self.reduced(&needed, part),
                None => {
                    let codes = try_collect(codes.iter().copied(), part)?;
                    Ok(TextColumn::of_codes(codes, self))
                }
            };
        }
        let x = &*self.owner;
        let from = &x.offsets[self.start..=self.start + self.len];
        let (first, last) = (from[0], from[self.len]);
        let n_bits = self.compact_bits();
        let mut made = TextBuilder {
            offsets: try_collect(from.iter().map(|o| o - first), part)?,
            bytes: String::new(),
            validity: try_with_capacity(n_bits, part)?,
            part,
            refused: None,
        };
        let failed = |_| MemoryRefusal::Failed {
            part,
            bytes: last - first,
        };
        let texts = &x.bytes[first as usize..last as usize];
        made.bytes.try_reserve_exact(texts.len()).map_err(failed)?;
        made.bytes.push_str(texts);
        made.validity.extend(self.window_bits(n_bits));
        made.finish()
    }
}

impl TextColumn {
    /// The cells of a column of offsets at the positions `rows`, whose texts take
    /// `bytes` bytes, in a storage of their bytes, or the refusal of the memory of
    /// `part`: the offsets and the bits first, then the texts, so that the reads of
    /// the texts wait on no offset.
    ///
    /// # Panics
    ///
    /// Panics where a position lies outside the column, or the texts take another
    /// number of bytes.
    pub(super) fn taken(
        &self,
        rows: &[u32],
        bytes: u64,
        part: &'static str,
    ) -> Result<TextColumn, MemoryRefusal> {
        let x = &*self.owner;
        debug_assert!(self.codes.is_none(), "the kernels gather codes");
        let from = &x.offsets[self.start..=self.start + self.len];
        let room = usize::try_from(bytes).map_err(|_| MemoryRefusal::Failed { part, bytes })?;
        let out = try_with_capacity(room, part)?;
        let mut offsets: Vec<u64> = try_with_capacity(rows.len() + 1, part)?;
        offsets.push(0);
        let mut end = 0;
        offsets.extend(rows.iter().map(|&row| {
            end += from[row as usize + 1] - from[row as usize];
            end
        }));
        assert_eq!(end, bytes, "the bytes of the texts");
        let mut validity = Vec::new();
        if !x.validity.is_empty() {
            // The bit of a cell past the last row is 1, as `finish()` writes it.
            let missing = |&row: &u32| u8::from(!x.is_present(self.start + row as usize));
            let bits = |rows: &[u32]| {
                let missing = rows.iter().map(missing).enumerate();
                !missing.fold(0, |bits, (i, missing)| bits | (missing << i))
            };
            validity = try_collect(rows.chunks(8).map(bits), part)?;
            if validity.iter().all(|&bits| bits == u8::MAX) {
                validity = Vec::new();
            }
        }
        TextBuilder {
            bytes: joined(&x.bytes, from, rows, &offsets, out),
            offsets,
            validity,
            part,
            refused: None,
        }
        .finish()
    }
}

/// The bytes of a copy whose length the compiler knows, which most texts fit.
const COPIED: usize = 16;

/// The texts `rows` of `texts`, one after another: the text `i` stands at
/// `from[i]..from[i + 1]`, and the text of `rows[k]` goes to `to[k]..to[k + 1]`. A
/// text of at most [`COPIED`] bytes is copied as that many, where they end before
/// the last text of `from` does and before the last of `to`: the next text is
/// written over the bytes past its end.
///
/// `from` is a range of the offsets of a [`TextBuilder`], in order, each at the
/// start or the end of a text of `texts`; `to` holds the sums of the lengths, and
/// `out`, which is empty, has room for the last of them.
///
/// # Panics
///
/// Panics where `out` lacks that room.
fn joined(texts: &str, from: &[u64], rows: &[u32], to: &[u64], mut out: Vec<u8>) -> String {
    let (ends, len) = (from[from.len() - 1] as usize, to[rows.len()]);
    let texts = &texts[..ends];
    // Compared in 64 bits: a pointer of 32 bits would drop the high bits of `len`.
    assert!(out.capacity() as u64 >= len, "the room of the texts");
    let len = len as usize;
    let (read, write) = (texts.as_ptr(), out.as_mut_ptr());
    for (rows, to) in rows.chunks(WALK).zip(to.chunks(WALK)) {
        tick_block();
        for (&row, &at) in rows.iter().zip(to) {
            let (start, end) = (from[row as usize] as usize, from[row as usize + 1] as usize);
            let (at, n) = (at as usize, end - start);
            debug_assert!(start <= end && end <= ends && at + n <= len, "text {row}");
            // SAFETY: `start + n` is `end`, an offset of `from`, whose offsets are in
            // order, so it is at most `ends`, the length of `texts`. `at` is the sum of
            // the lengths of the texts before this one, and `len` that of them all, so
            // `at + n` is at most `len`, for which `out` has room: the assertion above
            // compares the two in 64 bits, so `len`, and every `at` below it, is a
            // `usize` without a loss on each target. The copy of `COPIED` bytes tests
            // both ends itself. `texts` is shared and `out` is new, so the two do not
            // overlap.
            unsafe {
                if n <= COPIED && start + COPIED <= ends && at + COPIED <= len {
                    ptr::copy_nonoverlapping(read.add(start), write.add(at), COPIED);
                } else {
                    ptr::copy_nonoverlapping(read.add(start), write.add(at), n);
                }
            }
        }
    }
    // SAFETY: the texts fill `0..len` without a gap, each written whole after the
    // bytes past the end of the one before it, so the `len` bytes are written. Each
    // is a text of a `str` between two of its boundaries, so each is valid UTF-8, and
    // so are the texts joined.
    unsafe {
        out.set_len(len);
        String::from_utf8_unchecked(out)
    }
}

impl PartialEq for TextColumn {
    fn eq(&self, other: &Self) -> bool {
        // Cells of one storage are equal where they share their place or their codes.
        // Other codes may stand for one text, which a pool may hold twice.
        let same = || {
            Arc::ptr_eq(&self.owner, &other.owner)
                && self.start == other.start
                && self.codes() == other.codes()
        };
        self.len == other.len && (same() || self.iter().eq(other.iter()))
    }
}

impl Eq for TextColumn {}

/// The cells, as a list of options prints them.
impl fmt::Debug for TextColumn {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_list().entries(self.iter()).finish()
    }
}

/// The column of the texts of an iterator, for a few cells: a text whose memory
/// the allocator refuses panics, where [`TextBuilder::finish()`] gives the
/// refusal.
impl<'a> FromIterator<Option<&'a str>> for TextColumn {
    fn from_iter<I: IntoIterator<Item = Option<&'a str>>>(cells: I) -> Self {
        let mut texts = TextBuilder::default();
        for cell in cells {
            texts.push_cell(cell);
        }
        texts.finish().expect("the memory of the texts")
    }
}

/// The texts of a column under construction, given in order.
///
/// The memory grows by doubling. Where the allocator refuses a growth, the
/// builder drops its cells and takes no other, and [`TextBuilder::finish()`]
/// gives the refusal, so that a reader checks it once for a column.
///
/// ```
/// use rtemis_r8::table::owned::TextBuilder;
/// let mut arm = TextBuilder::default();
/// arm.push("placebo");
/// arm.push_missing();
/// let arm = arm.finish()?;
/// assert_eq!((arm.get(0), arm.get(1)), (Some("placebo"), None));
/// # Ok::<(), rtemis_r8::memory::MemoryRefusal>(())
/// ```
#[derive(Debug)]
pub struct TextBuilder {
    /// The start of each text in `bytes`, and the end of the last: one more
    /// than the cells. A missing cell has the length 0.
    offsets: Vec<u64>,
    bytes: String,
    /// The bit `i % 8` of the byte `i / 8`, from the lowest, is 0 where the
    /// cell `i` is missing; empty where no cell is. A missing cell writes the
    /// bits up to its own, so that a text writes none: the cells beyond the
    /// last byte hold texts, and [`TextBuilder::finish()`] writes their bits.
    validity: Vec<u8>,
    /// The part of a call's memory that the texts take, which a refusal names.
    part: &'static str,
    /// The growth that the allocator refused. The vectors are then empty and
    /// without room, so that each later cell reaches [`TextBuilder::grow()`],
    /// which refuses it.
    refused: Option<MemoryRefusal>,
}

impl Default for TextBuilder {
    fn default() -> Self {
        TextBuilder {
            offsets: vec![0],
            bytes: String::new(),
            validity: Vec::new(),
            part: "the texts",
            refused: None,
        }
    }
}

impl TextBuilder {
    /// No text, with room for the offsets of `rows` cells, reserved by
    /// `try_reserve_exact()`: the refusal [`MemoryRefusal::Failed`] of `part`
    /// where the allocator refuses. The bytes grow as the texts are given, and
    /// the refusal of a growth names `part`.
    pub fn with_capacity(rows: usize, part: &'static str) -> Result<TextBuilder, MemoryRefusal> {
        let mut offsets = try_with_capacity(rows.saturating_add(1), part)?;
        offsets.push(0);
        Ok(TextBuilder {
            offsets,
            part,
            ..TextBuilder::default()
        })
    }

    /// Makes room for `bytes` more bytes of texts and for the bits of the rows
    /// of [`TextBuilder::with_capacity()`], or gives the refusal
    /// [`MemoryRefusal::Failed`] of `part` where the allocator refuses.
    pub(super) fn reserve_bytes(
        &mut self,
        bytes: u64,
        part: &'static str,
    ) -> Result<(), MemoryRefusal> {
        usize::try_from(bytes)
            .ok()
            .and_then(|n| self.bytes.try_reserve_exact(n).ok())
            .and_then(|()| {
                let bits = self.offsets.capacity().div_ceil(8);
                self.validity.try_reserve_exact(bits).ok()
            })
            .ok_or(MemoryRefusal::Failed { part, bytes })
    }

    /// Makes room for `bytes` more bytes of texts and for no bit, for cells of which
    /// none is missing, or gives the refusal of `part`.
    fn reserve_texts(&mut self, bytes: u64, part: &'static str) -> Result<(), MemoryRefusal> {
        let n = usize::try_from(bytes).ok();
        n.and_then(|n| self.bytes.try_reserve_exact(n).ok())
            .ok_or(MemoryRefusal::Failed { part, bytes })
    }

    /// Whether there is room for `cells` more cells, whose texts take `bytes`
    /// bytes, made where there is none; `false` after a refusal.
    #[inline]
    fn has_room(&mut self, cells: usize, bytes: usize) -> bool {
        let offsets = self.offsets.capacity() - self.offsets.len();
        let texts = self.bytes.capacity() - self.bytes.len();
        (offsets >= cells && texts >= bytes) || self.grow(cells, bytes)
    }

    /// Makes the room of [`TextBuilder::has_room()`], at least twice the
    /// present one, or keeps the refusal of the allocator.
    #[cold]
    fn grow(&mut self, cells: usize, bytes: usize) -> bool {
        if self.refused.is_some() {
            return false;
        }
        let made = self.offsets.try_reserve(cells).is_ok() && self.bytes.try_reserve(bytes).is_ok();
        if !made {
            let cells = (self.offsets.len() as u64).saturating_add(cells as u64);
            let bytes = (self.bytes.len() as u64).saturating_add(bytes as u64);
            self.refuse(cells.saturating_mul(8).saturating_add(bytes));
        }
        made
    }

    /// Keeps the refusal of `bytes` bytes and drops the cells.
    fn refuse(&mut self, bytes: u64) {
        let part = self.part;
        *self = TextBuilder {
            offsets: Vec::new(),
            bytes: String::new(),
            validity: Vec::new(),
            part,
            refused: Some(MemoryRefusal::Failed { part, bytes }),
        };
    }

    /// Adds a cell of the text `text`.
    #[inline]
    pub fn push(&mut self, text: &str) {
        if self.has_room(1, text.len()) {
            self.bytes.push_str(text);
            self.offsets.push(self.bytes.len() as u64);
        }
    }

    /// Adds a missing cell.
    #[inline]
    pub fn push_missing(&mut self) {
        if self.has_room(1, 0) && self.has_bits(self.len()) {
            self.mark_missing(self.len());
            self.offsets.push(self.bytes.len() as u64);
        }
    }

    /// Whether there is room for the bits up to that of the cell `row`, made
    /// where there is none; `false` where the allocator refuses it.
    #[inline]
    fn has_bits(&mut self, row: usize) -> bool {
        let more = (row / 8 + 1).saturating_sub(self.validity.len());
        if self.validity.capacity() - self.validity.len() >= more
            || self.validity.try_reserve(more).is_ok()
        {
            return true;
        }
        self.refuse(row as u64 / 8 + 1);
        false
    }

    /// Writes the bits up to that of the cell `row`, a missing one, which is
    /// after every missing cell marked before it, in the room that
    /// [`TextBuilder::has_bits()`] makes.
    #[inline]
    fn mark_missing(&mut self, row: usize) {
        self.validity.resize(row / 8 + 1, u8::MAX);
        self.validity[row / 8] &= !(1 << (row % 8));
    }

    /// Adds the cells of `x`, its texts as one block, or each text of a column of
    /// codes.
    pub(super) fn append(&mut self, x: &TextColumn) {
        if x.codes.is_some() {
            return x.iter().for_each(|cell| self.push_cell(cell));
        }
        let from = &x.owner.offsets[x.start..=x.start + x.len];
        let (first, last) = (from[0], from[x.len]);
        if !self.has_room(x.len, (last - first) as usize) {
            return;
        }
        let (rows, bytes) = (self.len(), self.bytes.len() as u64);
        if x.any_missing() {
            if !self.has_bits(rows + x.len - 1) {
                return;
            }
            let missing = x.bounds(0..x.len).enumerate().filter(|(_, w)| w.is_none());
            missing.for_each(|(i, _)| self.mark_missing(rows + i));
        }
        self.bytes
            .push_str(&x.owner.bytes[first as usize..last as usize]);
        self.offsets
            .extend(from[1..].iter().map(|o| o - first + bytes));
    }

    /// Adds a cell of the text `cell`, or a missing one.
    #[inline]
    pub(super) fn push_cell(&mut self, cell: Option<&str>) {
        match cell {
            Some(t) => self.push(t),
            None => self.push_missing(),
        }
    }

    /// The number of cells, 0 after a refusal of memory.
    pub fn len(&self) -> usize {
        self.offsets.len().saturating_sub(1)
    }

    /// Whether there is no cell.
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// The bytes that the cells take, as [`TextColumn::held_bytes()`] counts
    /// them; the spare capacity is left out.
    pub fn held_bytes(&self) -> u64 {
        let bits = match self.validity.is_empty() {
            true => 0,
            false => self.len().div_ceil(8) as u64,
        };
        self.len() as u64 * 8 + self.bytes.len() as u64 + bits
    }

    /// The column of the texts, without a copy, or the refusal of the memory of
    /// a cell given.
    pub fn finish(mut self) -> Result<TextColumn, MemoryRefusal> {
        if !self.validity.is_empty() && self.has_bits(self.len() - 1) {
            self.validity.resize(self.len().div_ceil(8), u8::MAX);
        }
        match self.refused.take() {
            Some(refused) => Err(refused),
            None => Ok(TextColumn {
                start: 0,
                len: self.len(),
                owner: Arc::new(self),
                codes: None,
            }),
        }
    }

    /// The text of the cell `i`, `None` for a missing one.
    #[inline]
    fn get(&self, i: usize) -> Option<&str> {
        self.is_present(i).then(|| self.text(i))
    }

    /// The text of the cell `i`, empty for a missing one.
    #[inline]
    fn text(&self, i: usize) -> &str {
        &self.bytes[self.offsets[i] as usize..self.offsets[i + 1] as usize]
    }

    /// Whether the cell `i` holds a text.
    #[inline]
    fn is_present(&self, i: usize) -> bool {
        (self.validity.get(i / 8)).is_none_or(|bits| bits & (1 << (i % 8)) != 0)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// 20 cells: every third missing, the others of 0 to 3 characters of 1 to
    /// 4 bytes.
    fn cells() -> Vec<Option<&'static str>> {
        let texts = ["", "a", "é", "治験", "🙂b", "NA", "xyz"];
        (0..20)
            .map(|i| (i % 3 != 2).then(|| texts[i % texts.len()]))
            .collect()
    }

    /// The cells in each storage: offsets, and codes.
    fn both<'a>(cells: impl IntoIterator<Item = Option<&'a str>>) -> [TextColumn; 2] {
        let x: TextColumn = cells.into_iter().collect();
        let coded = x.to_codes().unwrap();
        assert!(x.codes.is_none() && (coded.codes.is_some() || x.is_empty()));
        [x, coded]
    }

    #[test]
    fn a_column_gives_the_texts_of_its_builder() {
        let given = cells();
        for x in both(cells()) {
            assert_eq!(x.len(), 20);
            assert_eq!(x.iter().collect::<Vec<_>>(), given);
            assert_eq!(x.iter().next(), Some(given[0]));
            for (i, cell) in given.iter().enumerate() {
                assert_eq!(x.get(i), *cell, "cell {i}");
                assert_eq!(x.byte_len(i), cell.map_or(0, str::len) as u64);
            }
            assert_eq!(format!("{:?}", x.slice(1..3)), r#"[Some("a"), None]"#);
            let nul = [Some("a"), Some("\0"), Some("a"), Some("a")];
            for y in both(nul) {
                assert_eq!((y.any_nul(), y.slice(2..4).any_nul()), (true, false));
            }
            assert!(!x.any_nul());
        }
    }

    /// The answers in place are those of the texts read one by one, over a slice from
    /// each position, of a column that has missing cells and of one that has none.
    #[test]
    fn a_test_in_place_answers_as_the_texts_do() {
        let texts = [
            "",
            "a",
            "é",
            "治",
            "治験",
            "験",
            "🙂b",
            "b",
            "xyz",
            "xyz longer than each",
        ];
        let whole: TextColumn = cells().into_iter().flatten().map(Some).collect();
        let [some_missing, coded] = both(cells());
        assert!(whole.owner.validity.is_empty() && !some_missing.owner.validity.is_empty());
        for x in [whole, some_missing] {
            for start in 0..=x.len() {
                let part = x.slice(start..x.len());
                for t in texts {
                    type Test<'t> = (TextTest<'t>, fn(&str, &str) -> bool);
                    let tests: [Test<'_>; 3] = [
                        (TextTest::Equals(t), |x, t| x == t),
                        (TextTest::StartsWith(t), |x, t| x.starts_with(t)),
                        (TextTest::EndsWith(t), |x, t| x.ends_with(t)),
                    ];
                    for (test, holds) in tests {
                        let of = |x: Option<&str>| x.map_or(MISSING_ANSWER, |x| holds(x, t).into());
                        let want: Vec<u8> = part.iter().map(of).collect();
                        let from = part.len() / 2;
                        for from in [0, from] {
                            let mut out = vec![9; part.len() - from];
                            assert!(part.test_in(from, test, &mut out));
                            assert_eq!(out, want[from..], "{test:?} from {start} and {from}");
                        }
                    }
                }
            }
        }
        assert!(!coded.test_in(0, TextTest::Equals("a"), &mut [0]));
    }

    #[test]
    fn a_dictionary_becomes_codes_where_its_texts_repeat() {
        let texts = ["a", "b", "a", "unused"];
        let codes = vec![1, 2, 3, NA_INTEGER, 1, 1, 1, 1];
        let x = TextColumn::from_dictionary(codes.clone(), &texts).unwrap();
        let want = [Some("a"), Some("b"), Some("a"), None];
        assert_eq!(x.slice(0..4), want.into_iter().collect());
        assert_eq!(x.codes(), Some(&codes[..]));
        // Two codes of one text are equal cells.
        assert_eq!(x.slice(0..1), x.slice(2..3));
        let few = TextColumn::from_dictionary(codes[..4].to_vec(), &texts).unwrap();
        assert!(few.codes().is_none());
        assert_eq!(few, x.slice(0..4));
        let none = TextColumn::from_dictionary(Vec::new(), &texts).unwrap();
        assert!(none.is_empty() && none.codes().is_none());
        for code in [0, -1, 5, i32::MAX] {
            // Few cells, which become a column of offsets, and many, one of codes.
            for more in [0, 6] {
                let codes = [vec![1, code], vec![2; more]].concat();
                let refused = TextColumn::from_dictionary(codes, &texts).unwrap_err();
                let why = format!(
                    "`codes` must hold the number of one of the 4 texts, from 1, or `i32::MIN` for a missing cell, not {code} at position 1, counted from 0"
                );
                assert!(matches!(refused.why(), TableError::Parts(w) if *w == why));
            }
        }
    }

    #[test]
    fn a_pool_larger_than_the_codes_keeps_the_texts_of_the_cells_alone() {
        let texts: Vec<String> = (0..100).map(|i| format!("text {i}")).collect();
        let codes: Vec<i32> = (0..400).map(|i| i % 100 + 1).collect();
        let x = TextColumn::from_dictionary(codes, &texts).unwrap();
        // A pool no larger than the codes is shared.
        let wide = x.with_codes(vec![7; 1000]);
        assert!(wide.shares_pool(&x));
        // A larger one is shared while the cells need half of its texts.
        let most = x.with_codes((1..=90).collect());
        assert!(most.shares_pool(&x));
        let few = x.with_codes(vec![7, NA_INTEGER, 3, 7]);
        assert_eq!(
            (few.pool_len(), few.owner.bytes.as_str()),
            (2, "text 2text 6")
        );
        let want = [Some("text 6"), None, Some("text 2"), Some("text 6")];
        assert_eq!(few, want.into_iter().collect());
        // A slice shares the pool, and its compact copy does not.
        let y = x.slice(6..8);
        assert!(y.shares_pool(&x));
        let made = y.compacted("the copy").unwrap();
        assert_eq!((made.pool_len(), &made), (2, &y));
        assert_eq!(made.allocated_bytes(), y.compact_bytes());
        assert_eq!(y.held_bytes(), 2 * 4 + 3 * 8 + 12);
        assert!(x.with_codes(Vec::new()).codes().is_none());
    }

    #[test]
    fn an_empty_text_is_no_missing_cell() {
        let x: TextColumn = [Some(""), None, Some("NA")].into_iter().collect();
        assert_eq!((x.get(0), x.get(1), x.get(2)), (Some(""), None, Some("NA")));
        let y: TextColumn = [None, Some(""), Some("NA")].into_iter().collect();
        assert_ne!(x, y);
    }

    #[test]
    fn a_first_missing_cell_leaves_the_cells_before_it() {
        for at in [0, 7, 8, 9, 16] {
            for x in both((0..18).map(|i| (i != at).then_some("t"))) {
                for i in 0..18 {
                    assert_eq!(x.get(i).is_none(), i == at, "cell {i}, missing {at}");
                }
                let missing = [x.any_missing(), x.slice(at + 1..18).any_missing()];
                assert_eq!(missing, [true, false]);
            }
        }
    }

    #[test]
    fn a_slice_reads_the_texts_in_place() {
        let given = cells();
        for x in both(cells()) {
            for start in 0..=20 {
                for end in start..=20 {
                    let y = x.slice(start..end);
                    assert_eq!(y.iter().collect::<Vec<_>>(), given[start..end]);
                    let lens = given[start..end].iter().map(|t| t.map(|t| t.len() as u64));
                    assert!(y.byte_lens().eq(lens.clone()));
                    assert_eq!(y.text_bytes(), lens.flatten().sum::<u64>());
                    let missing = given[start..end].iter().filter(|t| t.is_none()).count();
                    assert_eq!(y.count_missing(), missing, "{start}..{end}");
                }
            }
            let y = x.slice(3..19).slice(1..4);
            assert_eq!(y.iter().collect::<Vec<_>>(), given[4..7]);
            assert_eq!(y.get(0).unwrap().as_ptr(), x.get(4).unwrap().as_ptr());
        }
    }

    #[test]
    fn a_slice_of_no_cells_releases_the_texts() {
        for x in both(cells()) {
            let texts = Arc::downgrade(&x.owner);
            let empty = x.slice(4..4);
            drop(x);
            assert!(texts.upgrade().is_none());
            assert!(empty.is_empty() && empty == TextColumn::default());
        }
    }

    #[test]
    fn a_compact_copy_holds_the_cells_of_its_window_alone() {
        let [x, coded] = both(cells());
        for start in 0..=20 {
            for end in start..=20 {
                let y = x.slice(start..end);
                let made = y.compacted("the copy").unwrap();
                assert_eq!(made, y, "{start}..{end}");
                assert_eq!(made.allocated_bytes(), y.compact_bytes());
                assert_eq!(made.owner.validity.is_empty(), !y.any_missing());
                assert_eq!(coded.slice(start..end).compacted("the copy").unwrap(), y);
            }
        }
    }

    #[test]
    fn an_appended_column_adds_the_cells_of_its_window() {
        let given = cells();
        for x in both(cells()) {
            for start in 0..=20 {
                for end in start..=20 {
                    let mut made = TextBuilder::default();
                    made.append(&x.slice(start..end));
                    made.push("é");
                    made.append(&x);
                    let want = given[start..end].iter().chain([&Some("é")]).chain(&given);
                    let made = made.finish().unwrap();
                    assert!(made.iter().eq(want.copied()), "{start}..{end}");
                }
            }
        }
    }

    /// Texts at each side of the length of a copy, of 1 to 4 bytes a character, over
    /// windows whose last text ends the storage, or not, against a copy of one text
    /// after another.
    #[test]
    fn the_texts_taken_are_those_of_a_plain_copy() {
        let long = "é".repeat(2048);
        let (edge, over, wide) = ("a".repeat(COPIED), "b".repeat(COPIED + 1), "治験🙂é1");
        let texts = [
            None,
            Some(""),
            Some("x"),
            Some(&edge[1..]),
            Some(&edge),
            None,
            Some(&over),
            Some(wide),
            Some(&long),
            Some("last"),
            None,
            Some("é"),
        ];
        let all: TextColumn = texts.into_iter().collect();
        let full: TextColumn = texts.into_iter().flatten().map(Some).collect();
        for x in [
            all.clone(),
            all.slice(1..11),
            all.slice(2..5),
            all.slice(5..6),
            full.clone(),
            full.slice(3..8),
        ] {
            let n = x.len() as u32;
            let last = [vec![n - 1], vec![n - 1; 9], vec![0, n - 1, 0]];
            let turned = [(0..n).collect(), (0..n).rev().collect(), Vec::new()];
            let many = (0..n * 9).map(|i| i * 7 % n).collect();
            for rows in last.into_iter().chain(turned).chain([many]) {
                let cells = || rows.iter().map(|&i| x.get(i as usize));
                let bytes = cells().flatten().map(|t| t.len() as u64).sum();
                assert_eq!(x.bytes_at(&rows), Some(bytes));
                let made = x.taken(&rows, bytes, "the texts").unwrap();
                let plain: TextColumn = cells().collect();
                assert_eq!(made, plain, "{rows:?} of {x:?}");
                assert_eq!(made.owner.offsets, plain.owner.offsets);
                assert_eq!(made.owner.bytes, plain.owner.bytes);
                assert_eq!(made.owner.validity, plain.owner.validity);
                assert_eq!(made.allocated_bytes(), made.compact_bytes());
            }
        }
        let x = all.slice(2..5);
        for (rows, bytes) in [([0, 3], 1), ([0, u32::MAX], 1), ([0, 0], 3)] {
            let taken = || x.taken(&rows, bytes, "the texts");
            assert!(std::panic::catch_unwind(taken).is_err(), "{rows:?}");
        }
    }

    #[test]
    #[should_panic(expected = "the room of the texts")]
    fn texts_that_pass_the_room_of_the_copy_are_not_written() {
        // More bytes than a pointer of 32 bits counts, in no storage at all.
        joined("ab", &[0, 2], &[0], &[0, (1 << 32) + 2], Vec::new());
    }

    #[test]
    fn columns_are_equal_by_their_cells() {
        let given = cells();
        let x: TextColumn = given.iter().copied().collect();
        // The same cells, at another offset of the bits and of the bytes.
        let shifted: TextColumn = [Some("before"), None, Some("")]
            .into_iter()
            .chain(given.iter().copied())
            .collect();
        assert_eq!(x, shifted.slice(3..23));
        assert_eq!(x, x.clone());
        assert_ne!(x, shifted.slice(2..22));
        assert_ne!(x, x.slice(0..19));
        // The same cells in codes, whose texts have other places in the pool.
        let coded = shifted.to_codes().unwrap();
        assert_eq!(coded.slice(3..23), x);
        assert_eq!(coded.slice(3..23), x.to_codes().unwrap());
        assert_ne!(coded.slice(2..22), x);
        // A column whose storage holds no bits, and one whose storage does.
        let full: TextColumn = [Some("a"), Some("b")].into_iter().collect();
        let part: TextColumn = [Some("a"), Some("b"), None].into_iter().collect();
        assert_eq!(full, part.slice(0..2));
        // The same bytes, divided into other texts.
        let other: TextColumn = [Some("ab"), Some("")].into_iter().collect();
        assert_ne!(full, other);
    }

    #[test]
    fn the_bytes_held_are_those_of_the_cells() {
        let full: TextColumn = [Some("a"), Some("é"), Some("")].into_iter().collect();
        assert_eq!(full.held_bytes(), 3 * 8 + 3);
        let mut b = TextBuilder::default();
        assert!(b.is_empty());
        b.push("abc");
        b.push_missing();
        b.push("de");
        assert_eq!((b.len(), b.held_bytes()), (3, 3 * 8 + 5 + 1));
        // The bits of texts after the last missing cell are counted and written.
        (0..6).for_each(|_| b.push(""));
        assert_eq!((b.len(), b.held_bytes()), (9, 9 * 8 + 5 + 2));
        assert_eq!(
            b.finish().unwrap().owner.validity,
            [0b1111_1101, 0b1111_1111]
        );
        let x: TextColumn = [Some("abc"), None, Some("de")].into_iter().collect();
        assert_eq!(x.held_bytes(), 3 * 8 + 5 + 1);
        assert_eq!(x.slice(1..3).held_bytes(), 2 * 8 + 2 + 1);
        assert_eq!(x.slice(1..1).held_bytes(), 0);
    }

    #[test]
    fn an_allocation_beyond_memory_is_refused() {
        let refused = TextBuilder::with_capacity(usize::MAX, "the texts").err();
        let part = match refused {
            Some(MemoryRefusal::Failed { part, .. }) => part,
            other => panic!("{other:?}"),
        };
        assert_eq!(part, "the texts");
        let mut b = TextBuilder::with_capacity(2, "the texts").unwrap();
        b.push("kept");
        assert_eq!(b.finish().unwrap(), [Some("kept")].into_iter().collect());
    }

    #[test]
    fn a_growth_that_the_allocator_refuses_is_given_at_the_end() {
        let grown: [fn(&mut TextBuilder) -> bool; 2] = [
            |b| b.has_room(1, usize::MAX),
            |b| b.has_bits(usize::MAX - 8),
        ];
        for grow in grown {
            let mut b = TextBuilder::with_capacity(4, "the column").unwrap();
            b.push("a");
            assert!(!grow(&mut b));
            // A later cell, though the allocator would give its memory.
            b.push("b");
            b.push_missing();
            b.append(&cells().into_iter().collect());
            assert_eq!((b.len(), b.is_empty()), (0, true));
            let refused = b.finish().unwrap_err();
            let named = matches!(refused, MemoryRefusal::Failed { part: "the column", bytes } if bytes > 1 << 32);
            assert!(named, "{refused:?}");
        }
    }

    #[test]
    fn a_position_outside_the_slice_panics() {
        let x: TextColumn = cells().into_iter().collect();
        // The storage holds each of these cells; the slice does not.
        let y = x.slice(2..5);
        assert!(std::panic::catch_unwind(|| y.get(3)).is_err());
        assert!(std::panic::catch_unwind(|| y.slice(1..4)).is_err());
        #[allow(clippy::reversed_empty_ranges)]
        let reversed = 2..1;
        assert!(std::panic::catch_unwind(|| y.slice(reversed)).is_err());
    }
}
