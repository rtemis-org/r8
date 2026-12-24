//! The storage of a column of texts. Every function that reads the offsets,
//! the bytes, or the validity bits stands in this file, so that the rest of the
//! crate and every host read a column through its cells.

use std::fmt;
use std::ops::Range;
use std::ptr;
use std::sync::Arc;

use super::text_cells::WALK;
use crate::memory::{MemoryRefusal, try_collect, try_with_capacity};
use crate::progress::tick_block;

/// The texts of a column, of which a cell may be missing. A clone and a slice
/// share the texts and copy none; a slice of no cells holds none. A missing
/// cell is `None`, apart from the empty text. Two columns are equal where their
/// cells are, whatever each shares.
///
/// The storage is private: 64-bit offsets, the bytes of the texts in UTF-8, and
/// a bit for each cell, 0 where it is missing. [`TextBuilder`] makes a column.
#[derive(Clone, Default)]
pub struct TextColumn {
    owner: Arc<TextBuilder>,
    /// The position of the first cell in `owner`; `start + len` is at most the
    /// number of cells of `owner`.
    start: usize,
    len: usize,
}

impl TextColumn {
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
        self.owner.get(self.start + i)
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
        let at = self.start + i;
        self.owner.offsets[at + 1] - self.owner.offsets[at]
    }

    /// Whether a cell is missing; a column whose storage holds no validity bit
    /// answers without a walk.
    pub(super) fn any_missing(&self) -> bool {
        !self.owner.validity.is_empty() && self.bounds(0..self.len).any(|w| w.is_none())
    }

    /// Whether a text holds a NUL character, from one search of the bytes.
    pub(super) fn any_nul(&self) -> bool {
        let offsets = &self.owner.offsets;
        let (from, to) = (offsets[self.start], offsets[self.start + self.len]);
        self.owner.bytes.as_bytes()[from as usize..to as usize].contains(&0)
    }

    /// The start and the end of each text of `range` in the bytes, `None` for a
    /// missing cell. The walk reads no validity bit where the storage holds none.
    #[inline]
    fn bounds(&self, range: Range<usize>) -> impl ExactSizeIterator<Item = Option<(u64, u64)>> {
        assert!(range.end <= self.len, "the cells of a column");
        let (x, start) = (&*self.owner, self.start + range.start);
        let no_bits = x.validity.is_empty();
        let offsets = &x.offsets[start..=self.start + range.end];
        offsets
            .windows(2)
            .enumerate()
            .map(move |(k, w)| (no_bits || x.is_present(start + k)).then(|| (w[0], w[1])))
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
        }
    }

    /// The bytes that the cells of the column take: their offsets, their texts,
    /// and, where the column that they share has a missing cell, their bits.
    /// The storage that the column shares may hold more.
    pub fn held_bytes(&self) -> u64 {
        let bits = match self.owner.validity.is_empty() {
            true => 0,
            false => self.len.div_ceil(8) as u64,
        };
        self.len as u64 * 8 + self.text_bytes() + bits
    }

    /// The bytes of the texts, from the first offset and the last.
    pub(super) fn text_bytes(&self) -> u64 {
        let offsets = &self.owner.offsets;
        offsets[self.start + self.len] - offsets[self.start]
    }

    /// The bytes allocated for the storage that the column shares, its spare
    /// capacity included.
    pub(super) fn allocated_bytes(&self) -> u64 {
        let x = &*self.owner;
        (x.offsets.capacity() * 8 + x.bytes.capacity() + x.validity.capacity()) as u64
    }

    /// The bytes that [`TextColumn::compacted()`] allocates: an offset more
    /// than the cells, the texts, and the bits where a cell is missing.
    pub(super) fn compact_bytes(&self) -> u64 {
        (self.len as u64 + 1) * 8 + self.text_bytes() + self.compact_bits() as u64
    }

    /// The bytes of the bits of the cells, 0 where none is missing.
    fn compact_bits(&self) -> usize {
        match self.any_missing() {
            true => self.len.div_ceil(8),
            false => 0,
        }
    }

    /// The cells in a storage of their own, without spare capacity, or the
    /// refusal [`MemoryRefusal::Failed`] of `part`.
    pub(super) fn compacted(&self, part: &'static str) -> Result<TextColumn, MemoryRefusal> {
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
        // Each byte of the bits takes the end of one byte of the storage and,
        // where the window starts within a byte, the start of the next.
        let (at, shift) = (self.start / 8, self.start % 8);
        let bits = |i: usize| u16::from(x.validity.get(i).copied().unwrap_or(u8::MAX));
        let bits = |i: usize| ((bits(at + i) | (bits(at + i + 1) << 8)) >> shift) as u8;
        made.validity.extend((0..n_bits).map(bits));
        made.finish()
    }
}

impl TextColumn {
    /// The cells at the positions `rows`, whose texts take `bytes` bytes, in a
    /// storage of their bytes, or the refusal of the memory of `part`: the offsets
    /// and the bits first, then the texts, so that the reads of the texts wait on no
    /// offset.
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
        self.len == other.len
            && ((Arc::ptr_eq(&self.owner, &other.owner) && self.start == other.start)
                || self.iter().eq(other.iter()))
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

    /// Adds the cells of `x`, its texts as one block.
    pub(super) fn append(&mut self, x: &TextColumn) {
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
            }),
        }
    }

    /// The text of the cell `i`, `None` for a missing one.
    #[inline]
    fn get(&self, i: usize) -> Option<&str> {
        self.is_present(i)
            .then(|| &self.bytes[self.offsets[i] as usize..self.offsets[i + 1] as usize])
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

    #[test]
    fn a_column_gives_the_texts_of_its_builder() {
        let given = cells();
        let x: TextColumn = given.iter().copied().collect();
        assert_eq!(x.len(), 20);
        assert_eq!(x.iter().collect::<Vec<_>>(), given);
        for (i, cell) in given.iter().enumerate() {
            assert_eq!(x.get(i), *cell, "cell {i}");
        }
        assert_eq!(format!("{:?}", x.slice(1..3)), r#"[Some("a"), None]"#);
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
            let x: TextColumn = (0..18).map(|i| (i != at).then_some("t")).collect();
            for i in 0..18 {
                assert_eq!(x.get(i).is_none(), i == at, "cell {i}, missing {at}");
            }
        }
    }

    #[test]
    fn a_slice_reads_the_texts_in_place() {
        let given = cells();
        let x: TextColumn = given.iter().copied().collect();
        for start in 0..=20 {
            for end in start..=20 {
                let y = x.slice(start..end);
                assert_eq!(y.iter().collect::<Vec<_>>(), given[start..end]);
                let lens = given[start..end].iter().map(|t| t.map(|t| t.len() as u64));
                assert!(y.byte_lens().eq(lens));
            }
        }
        let y = x.slice(3..19).slice(1..4);
        assert_eq!(y.iter().collect::<Vec<_>>(), given[4..7]);
        assert_eq!(y.get(0).unwrap().as_ptr(), x.get(4).unwrap().as_ptr());
    }

    #[test]
    fn a_slice_of_no_cells_releases_the_texts() {
        let x: TextColumn = cells().into_iter().collect();
        let texts = Arc::downgrade(&x.owner);
        let empty = x.slice(4..4);
        drop(x);
        assert!(texts.upgrade().is_none());
        assert!(empty.is_empty() && empty == TextColumn::default());
    }

    #[test]
    fn a_compact_copy_holds_the_cells_of_its_window_alone() {
        let x: TextColumn = cells().into_iter().collect();
        for start in 0..=20 {
            for end in start..=20 {
                let y = x.slice(start..end);
                let made = y.compacted("the copy").unwrap();
                assert_eq!(made, y, "{start}..{end}");
                assert_eq!(made.allocated_bytes(), y.compact_bytes());
                assert_eq!(made.owner.validity.is_empty(), !y.any_missing());
            }
        }
    }

    #[test]
    fn an_appended_column_adds_the_cells_of_its_window() {
        let (given, x) = (cells(), cells().into_iter().collect::<TextColumn>());
        for start in 0..=20 {
            for end in start..=20 {
                let mut made = TextBuilder::default();
                made.append(&x.slice(start..end));
                made.push("é");
                made.append(&x);
                let want = given[start..end].iter().chain([&Some("é")]).chain(&given);
                assert!(
                    made.finish().unwrap().iter().eq(want.copied()),
                    "{start}..{end}"
                );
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
