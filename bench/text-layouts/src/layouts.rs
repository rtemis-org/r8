//! Three layouts of a column of texts, each with the operations that depend on
//! the layout alone: the encoding from plain texts, the gather of rows, the
//! bind of two columns, and the compaction of a result.
//!
//! - [`Offsets`]: 64-bit offsets, bytes, and a bit for each valid cell, the
//!   layout of Arrow's `LargeUtf8`;
//! - [`Views`]: a view of 16 bytes for each cell, a text of up to 12 bytes
//!   inside it, and a bit for each valid cell, the layout of Arrow's
//!   `Utf8View`;
//! - [`Codes`]: a code of 32 bits for each cell, from 1, `i32::MIN` missing,
//!   into a pool of the distinct texts, the layout of a factor and of a
//!   `.r8d` file's texts; with [`APPENDED`] and [`SWITCH`], into a pool that
//!   may repeat texts.
//!
//! [`Temporary`] gives the texts of any layout codes for one call, by the
//! hash table and the hasher of the pool, without a copy of a text.

use std::borrow::Cow;
use std::collections::HashMap;
use std::hash::BuildHasher;
use std::sync::Arc;

use hashbrown::{DefaultHashBuilder, HashTable};
use rtemis_r8::memory::MemoryRefusal;
use rtemis_r8::rules::parallel::{over_parts, threads_for};
use rtemis_r8::table::gather::{
    CellStorage, GatherColumn, GatherPositions, HostColumns, Unheld, UnheldTexts,
    gather as core_gather,
};
use rtemis_r8::table::keys::text_ranks;
use rtemis_r8::table::reshape::kernel::Layout as Order;
use rtemis_r8::table::reshape::unpivot::Unpivoted;

/// The code of a missing cell.
pub const MISSING: i32 = i32::MIN;

/// A column of texts in one layout.
pub trait Layout: Sized + Sync {
    /// The layout's name in the report.
    const NAME: &'static str;
    /// Who gathers its rows: `core`, or `kernel` for the prototype.
    const GATHER: &'static str;
    /// The number of cells.
    fn len(&self) -> usize;
    /// The text of a cell, `None` where it is missing.
    fn get(&self, i: usize) -> Option<&str>;
    /// The keys of the cells from `start`, as `Access::text_keys()` states;
    /// `false` for a layout without keys.
    fn keys(&self, _start: usize, _out: &mut [usize]) -> bool {
        false
    }
    /// The keys that another column shares, as `Access::shared_text_keys()`.
    fn shared_keys(&self, _start: usize, _out: &mut [usize]) -> bool {
        false
    }
    /// The column of plain texts, which arrive as offsets and bytes.
    fn encode(plain: &Offsets) -> Self;
    /// The cells at the positions `at`.
    fn gather(&self, at: &[u32], threads: usize) -> Self;
    /// The cells of `self`, then those of `other`.
    fn bind(&self, other: &Self) -> Self;
    /// The column with no byte or text that no cell holds.
    fn compact(&self) -> Self;
    /// The rank of each cell's text by code point, from 0, [`MISSING`] for a
    /// missing cell.
    fn ranks(&self) -> Vec<i32> {
        let present: Vec<&str> = (0..self.len()).filter_map(|i| self.get(i)).collect();
        let mut ranks = text_ranks(&present, "the ranks").expect("memory").0.into_iter();
        (0..self.len())
            .map(|i| match self.get(i) {
                Some(_) => ranks.next().expect("a rank for each text") as i32,
                None => MISSING,
            })
            .collect()
    }
    /// The code of each cell in `t`, [`MISSING`] for a missing cell and,
    /// without `add`, for a text that `t` lacks.
    fn temporary<'t>(&'t self, t: &mut Temporary<'t>, add: bool) -> Vec<i32> {
        (0..self.len())
            .map(|i| self.get(i).map_or(MISSING, |x| t.code(x.as_bytes(), add)))
            .collect()
    }
    /// The codes that the cells of `self` and of `y` share, the keys of a join.
    fn join_codes<'c>(&'c self, y: &'c Self) -> (Cow<'c, [i32]>, Cow<'c, [i32]>) {
        join_by_texts(self, y)
    }
    /// [`Layout::ranks()`] by a code of each distinct text, so that each is
    /// ranked once.
    fn ranks_by_codes(&self) -> Vec<i32> {
        ranks_by_texts(self)
    }
    /// The column of a result, compacted where its cells are less than half
    /// the texts of its pool.
    fn settle(self) -> Self {
        self
    }
    /// The bytes allocated for the column alone, and those that it keeps
    /// alive and may share with other columns.
    fn bytes(&self) -> (usize, usize);
}

/// The text of bytes that an encoding copied from texts.
fn text(bytes: &[u8]) -> &str {
    debug_assert!(std::str::from_utf8(bytes).is_ok());
    // SAFETY: each layout copies whole texts from `&str` or from a column of
    // the same layout, and reads them back at the same bounds.
    unsafe { std::str::from_utf8_unchecked(bytes) }
}

/// The bytes allocated for `v`, its spare capacity included.
fn allocated<T>(v: &Vec<T>) -> usize {
    v.capacity() * size_of::<T>()
}

// --------------------------------------------------- codes for one call

/// The distinct texts met in a call, each by its place, and their codes from
/// 1 in the order of first use.
#[derive(Default)]
pub struct Temporary<'t> {
    texts: Vec<&'t str>,
    hashes: Vec<u64>,
    table: HashTable<u32>,
    hasher: DefaultHashBuilder,
}

impl<'t> Temporary<'t> {
    /// The code of `t`, new where no cell had it and `add`, or else
    /// [`MISSING`].
    #[inline]
    fn code(&mut self, t: &'t [u8], add: bool) -> i32 {
        let h = self.hasher.hash_one(t);
        let (texts, hashes) = (&mut self.texts, &mut self.hashes);
        let same = |&k: &u32| hashes[k as usize] == h && texts[k as usize].as_bytes() == t;
        if let Some(&k) = self.table.find(h, same) {
            return k as i32 + 1;
        }
        if !add {
            return MISSING;
        }
        let k = hashes.len() as u32;
        hashes.push(h);
        texts.push(text(t));
        self.table.insert_unique(h, k, |&k| hashes[k as usize]);
        k as i32 + 1
    }
}

/// [`Layout::join_codes()`] by a table of the texts of the shorter column.
fn join_by_texts<'c, L: Layout>(x: &'c L, y: &'c L) -> (Cow<'c, [i32]>, Cow<'c, [i32]>) {
    let mut t = Temporary::default();
    if x.len() <= y.len() {
        let of_x = x.temporary(&mut t, true);
        (of_x.into(), y.temporary(&mut t, false).into())
    } else {
        let of_y = y.temporary(&mut t, true);
        (x.temporary(&mut t, false).into(), of_y.into())
    }
}

fn ranks_by_texts<L: Layout>(x: &L) -> Vec<i32> {
    let mut t = Temporary::default();
    let mut codes = x.temporary(&mut t, true);
    let ranks = text_ranks(&t.texts, "the ranks").expect("memory").0;
    for c in codes.iter_mut().filter(|c| **c > 0) {
        *c = ranks[*c as usize - 1] as i32;
    }
    codes
}

// ---------------------------------------------------------- the valid cells

/// A bit for each cell, 1 where it holds a text; `None` where every cell does.
#[derive(Clone, Default)]
pub struct Valid(pub Option<Vec<u64>>);

impl Valid {
    fn of(n: usize, valid: impl Fn(usize) -> bool) -> Valid {
        if (0..n).all(&valid) {
            return Valid(None);
        }
        let mut words = vec![0u64; n.div_ceil(64)];
        for i in (0..n).filter(|&i| valid(i)) {
            words[i / 64] |= 1 << (i % 64);
        }
        Valid(Some(words))
    }

    #[inline]
    pub fn get(&self, i: usize) -> bool {
        self.0
            .as_ref()
            .is_none_or(|w| w[i / 64] >> (i % 64) & 1 == 1)
    }

    fn gather(&self, at: &[u32], threads: usize) -> Valid {
        let Some(from) = &self.0 else {
            return Valid(None);
        };
        let mut words = vec![0u64; at.len().div_ceil(64)];
        // Each thread writes whole words, from the first cell of its first.
        let per = words.len().div_ceil(threads_for(at.len(), threads)).max(1);
        let write = |part: &mut [u64], at: &[u32]| {
            for (w, cells) in part.iter_mut().zip(at.chunks(64)) {
                for (b, &p) in cells.iter().enumerate() {
                    *w |= (from[p as usize / 64] >> (p % 64) & 1) << b;
                }
            }
        };
        std::thread::scope(|s| {
            let mut parts = words.chunks_mut(per).zip(at.chunks(per * 64));
            let first = parts.next();
            for (part, at) in parts {
                s.spawn(move || write(part, at));
            }
            if let Some((part, at)) = first {
                write(part, at);
            }
        });
        Valid(Some(words))
    }

    /// The valid cells of `self`, of `n` cells, then those of `other`, of `m`.
    fn bind(&self, n: usize, other: &Valid, m: usize) -> Valid {
        if self.0.is_none() && other.0.is_none() {
            return Valid(None);
        }
        let mut words = match &self.0 {
            Some(w) => w.clone(),
            None => vec![u64::MAX; n.div_ceil(64)],
        };
        if !n.is_multiple_of(64) {
            words[n / 64] &= (1 << (n % 64)) - 1;
        }
        words.resize((n + m).div_ceil(64), 0);
        for i in 0..m {
            words[(n + i) / 64] |= u64::from(other.get(i)) << ((n + i) % 64);
        }
        Valid(Some(words))
    }

    fn bytes(&self) -> usize {
        self.0.as_ref().map_or(0, allocated)
    }
}

// ------------------------------------------------------- offsets and bytes

/// 64-bit offsets, one more than the cells, and bytes.
#[derive(Clone)]
pub struct Offsets {
    pub offsets: Vec<i64>,
    pub bytes: Vec<u8>,
    pub valid: Valid,
}

/// Copies `len` bytes of `src` at `s` to `dst` at `d`: 16 bytes at once for a
/// short text with room after it, whose further bytes the next text writes.
#[inline]
pub fn copy(dst: &mut [u8], d: usize, src: &[u8], s: usize, len: usize) {
    if len <= 16 && d + 16 <= dst.len() && s + 16 <= src.len() {
        dst[d..d + 16].copy_from_slice(&src[s..s + 16]);
    } else {
        dst[d..d + len].copy_from_slice(&src[s..s + len]);
    }
}

impl Offsets {
    /// The column of `cells`.
    pub fn of<'t>(cells: impl Iterator<Item = Option<&'t str>>) -> Offsets {
        let (mut offsets, mut bytes, mut valid) = (vec![0i64], Vec::new(), Vec::new());
        for t in cells {
            bytes.extend_from_slice(t.unwrap_or("").as_bytes());
            offsets.push(bytes.len() as i64);
            valid.push(t.is_some());
        }
        Offsets {
            offsets,
            bytes,
            valid: Valid::of(valid.len(), |i| valid[i]),
        }
    }

    /// The bytes of the cell `i`, none for a missing one.
    #[inline]
    fn at(&self, i: usize) -> &[u8] {
        &self.bytes[self.offsets[i] as usize..self.offsets[i + 1] as usize]
    }

    /// Writes the texts at `at` into `out`, and adds `base` to their ends.
    fn copy_part(&self, at: &[u32], ends: &mut [i64], base: i64, out: &mut [u8]) {
        let mut d = 0;
        for (e, &p) in ends.iter_mut().zip(at) {
            let (s, t) = (self.offsets[p as usize], self.offsets[p as usize + 1]);
            copy(out, d, &self.bytes, s as usize, (t - s) as usize);
            d += (t - s) as usize;
            *e += base;
        }
    }
}

impl Layout for Offsets {
    const NAME: &'static str = "offsets";
    const GATHER: &'static str = "kernel";

    fn len(&self) -> usize {
        self.offsets.len() - 1
    }

    #[inline]
    fn get(&self, i: usize) -> Option<&str> {
        self.valid.get(i).then(|| text(self.at(i)))
    }

    fn encode(plain: &Offsets) -> Self {
        let mut offsets = Vec::with_capacity(plain.len() + 1);
        let mut bytes = Vec::new();
        offsets.push(0);
        for i in 0..plain.len() {
            bytes.extend_from_slice(plain.at(i));
            offsets.push(bytes.len() as i64);
        }
        Offsets {
            offsets,
            bytes,
            valid: plain.valid.clone(),
        }
    }

    /// Two passes, each on the call's threads: the ends of the texts of each
    /// range from the range's start, then the bytes and the ranges' starts.
    fn gather(&self, at: &[u32], threads: usize) -> Self {
        let mut offsets = vec![0i64; at.len() + 1];
        let parts = over_parts(&mut offsets[1..], threads, |lo, part, _| {
            let mut sum = 0;
            for (o, &p) in part.iter_mut().zip(&at[lo..]) {
                sum += self.offsets[p as usize + 1] - self.offsets[p as usize];
                *o = sum;
            }
            (part.len(), sum)
        });
        let mut bytes = vec![0u8; parts.iter().map(|p| p.1 as usize).sum()];
        std::thread::scope(|s| {
            let (mut ends, mut out, mut at) = (&mut offsets[1..], &mut bytes[..], at);
            let mut base = 0;
            for (k, &(cells, len)) in parts.iter().enumerate() {
                let (e, o, p);
                (e, ends) = ends.split_at_mut(cells);
                (o, out) = out.split_at_mut(len as usize);
                (p, at) = at.split_at(cells);
                if k + 1 == parts.len() {
                    self.copy_part(p, e, base, o);
                } else {
                    s.spawn(move || self.copy_part(p, e, base, o));
                }
                base += len;
            }
        });
        Offsets {
            offsets,
            bytes,
            valid: self.valid.gather(at, threads),
        }
    }

    fn bind(&self, other: &Self) -> Self {
        let base = self.bytes.len() as i64;
        let mut offsets = Vec::with_capacity(self.offsets.len() + other.len());
        offsets.extend_from_slice(&self.offsets);
        offsets.extend(other.offsets[1..].iter().map(|o| o + base));
        Offsets {
            offsets,
            bytes: [&self.bytes[..], &other.bytes].concat(),
            valid: self.valid.bind(self.len(), &other.valid, other.len()),
        }
    }

    fn compact(&self) -> Self {
        self.clone()
    }

    fn bytes(&self) -> (usize, usize) {
        let own = allocated(&self.offsets) + allocated(&self.bytes) + self.valid.bytes();
        (own, 0)
    }
}

// ------------------------------------------------------------------- views

/// The length of a text, then the text where it is of up to 12 bytes, or its
/// first four bytes, its buffer, and its offset there.
#[derive(Clone, Copy, Default)]
#[repr(C, align(16))]
struct View {
    len: u32,
    data: [u8; 12],
}

impl View {
    /// The buffer and the offset of a text longer than 12 bytes.
    #[inline]
    fn place(&self) -> (usize, usize) {
        let n = |k: usize| u32::from_le_bytes(self.data[k..k + 4].try_into().expect("4 bytes"));
        (n(4) as usize, n(8) as usize)
    }

    /// The view of `t`, which lies at `offset` of `buffer` where it is long.
    #[inline]
    fn of(t: &[u8], buffer: usize, offset: usize) -> View {
        let mut data = [0u8; 12];
        if t.len() <= 12 {
            data[..t.len()].copy_from_slice(t);
        } else {
            data[..4].copy_from_slice(&t[..4]);
            data[4..8].copy_from_slice(&(buffer as u32).to_le_bytes());
            data[8..].copy_from_slice(&(offset as u32).to_le_bytes());
        }
        View {
            len: t.len() as u32,
            data,
        }
    }
}

/// Views over shared buffers of the texts longer than 12 bytes.
#[derive(Clone)]
pub struct Views {
    views: Vec<View>,
    buffers: Vec<Arc<Vec<u8>>>,
    valid: Valid,
}

impl Views {
    #[inline]
    fn at(&self, i: usize) -> &[u8] {
        let v = &self.views[i];
        let len = v.len as usize;
        if len <= 12 {
            &v.data[..len]
        } else {
            let (b, o) = v.place();
            &self.buffers[b][o..o + len]
        }
    }

    /// The column of `n` cells whose bytes `at` gives, in one new buffer.
    fn build<'t>(n: usize, at: impl Fn(usize) -> &'t [u8], valid: Valid) -> Views {
        let mut buffer: Vec<u8> = Vec::new();
        let views = (0..n)
            .map(|i| {
                let t = at(i);
                let v = View::of(t, 0, buffer.len());
                if t.len() > 12 {
                    buffer.extend_from_slice(t);
                }
                v
            })
            .collect();
        assert!(
            buffer.len() < i32::MAX as usize,
            "one buffer holds the texts"
        );
        Views {
            views,
            buffers: vec![Arc::new(buffer)],
            valid,
        }
    }
}

impl Layout for Views {
    const NAME: &'static str = "views";
    const GATHER: &'static str = "kernel";

    fn len(&self) -> usize {
        self.views.len()
    }

    #[inline]
    fn get(&self, i: usize) -> Option<&str> {
        self.valid.get(i).then(|| text(self.at(i)))
    }

    fn encode(plain: &Offsets) -> Self {
        Views::build(plain.len(), |i| plain.at(i), plain.valid.clone())
    }

    fn gather(&self, at: &[u32], threads: usize) -> Self {
        let mut views = vec![View::default(); at.len()];
        over_parts(&mut views, threads, |lo, part, _| {
            for (v, &p) in part.iter_mut().zip(&at[lo..]) {
                *v = self.views[p as usize];
            }
        });
        Views {
            views,
            buffers: self.buffers.clone(),
            valid: self.valid.gather(at, threads),
        }
    }

    fn bind(&self, other: &Self) -> Self {
        let shift = self.buffers.len();
        let mut views = Vec::with_capacity(self.len() + other.len());
        views.extend_from_slice(&self.views);
        views.extend(other.views.iter().map(|v| {
            let mut v = *v;
            if v.len > 12 {
                let b = v.place().0 + shift;
                v.data[4..8].copy_from_slice(&(b as u32).to_le_bytes());
            }
            v
        }));
        Views {
            views,
            buffers: [&self.buffers[..], &other.buffers].concat(),
            valid: self.valid.bind(self.len(), &other.valid, other.len()),
        }
    }

    fn compact(&self) -> Self {
        Views::build(self.len(), |i| self.at(i), self.valid.clone())
    }

    fn bytes(&self) -> (usize, usize) {
        (
            allocated(&self.views) + self.valid.bytes(),
            self.buffers.iter().map(|b| allocated(b)).sum(),
        )
    }
}

// ------------------------------------------------------- codes into a pool

/// The texts of a column, and whether each is known to be there once.
pub struct Pool {
    distinct: bool,
    texts: Offsets,
}

/// The pool of [`Codes`] holds each text once.
const DISTINCT: u8 = 0;
/// The pool holds each text once until it passes [`LOOKED_UP`] texts and half
/// the cells read, and from there one text for each cell.
pub const SWITCH: u8 = 1;
/// The pool holds one text for each cell that is not missing.
pub const APPENDED: u8 = 2;

/// The texts of a pool up to which [`SWITCH`] looks each cell's text up.
const LOOKED_UP: usize = 1 << 18;

/// The codes of cells into a shared pool, which `POOL` states.
#[derive(Clone)]
pub struct Codes<const POOL: u8 = DISTINCT> {
    codes: Vec<i32>,
    pool: Arc<Pool>,
}

/// A pool under construction: its texts, and the code of each by its hash.
#[derive(Default)]
struct Pooling {
    offsets: Vec<i64>,
    bytes: Vec<u8>,
    hashes: Vec<u64>,
    table: HashTable<u32>,
    hasher: DefaultHashBuilder,
}

impl Pooling {
    fn new() -> Pooling {
        Pooling {
            offsets: vec![0],
            ..Pooling::default()
        }
    }

    /// The code of `t`, new where the pool lacks it and `add`.
    #[inline]
    fn code(&mut self, t: &[u8], add: bool) -> i32 {
        let Pooling {
            offsets,
            bytes,
            hashes,
            table,
            hasher,
        } = self;
        let h = hasher.hash_one(t);
        let same = |&k: &u32| {
            let k = k as usize;
            hashes[k] == h && &bytes[offsets[k] as usize..offsets[k + 1] as usize] == t
        };
        if let Some(&k) = table.find(h, same) {
            return k as i32 + 1;
        }
        if !add {
            return MISSING;
        }
        let k = hashes.len() as u32;
        hashes.push(h);
        bytes.extend_from_slice(t);
        offsets.push(bytes.len() as i64);
        table.insert_unique(h, k, |&k| hashes[k as usize]);
        k as i32 + 1
    }

    /// The code of `t`, a new text of the pool without a lookup.
    #[inline]
    fn append(&mut self, t: &[u8]) -> i32 {
        self.bytes.extend_from_slice(t);
        self.offsets.push(self.bytes.len() as i64);
        self.offsets.len() as i32 - 1
    }

    fn finish(self, distinct: bool) -> Arc<Pool> {
        Arc::new(Pool {
            distinct,
            texts: Offsets {
                offsets: self.offsets,
                bytes: self.bytes,
                valid: Valid(None),
            },
        })
    }
}

impl<const POOL: u8> Codes<POOL> {
    /// The columns of `plain`, each in the codes of one pool.
    pub fn encode_together(plain: &[&Offsets]) -> Vec<Self> {
        let mut pooling = Pooling::new();
        let mut look_up = POOL != APPENDED;
        let mut read = 0;
        let codes: Vec<Vec<i32>> = plain
            .iter()
            .map(|p| {
                (0..p.len())
                    .map(|i| {
                        read += 1;
                        if !p.valid.get(i) {
                            return MISSING;
                        }
                        if !look_up {
                            return pooling.append(p.at(i));
                        }
                        let c = pooling.code(p.at(i), true);
                        let held = pooling.hashes.len();
                        look_up = POOL != SWITCH || held <= LOOKED_UP || held * 2 <= read;
                        c
                    })
                    .collect()
            })
            .collect();
        let pool = pooling.finish(look_up);
        let of = |codes| Codes {
            codes,
            pool: pool.clone(),
        };
        codes.into_iter().map(of).collect()
    }

    /// `f` of each cell's place in the pool from 0, [`MISSING`] where missing.
    fn map(&self, mut f: impl FnMut(usize) -> i32) -> Vec<i32> {
        let of = |&c: &i32| if c < 1 { MISSING } else { f(c as usize - 1) };
        self.codes.iter().map(of).collect()
    }

    /// The rows whose text `f` holds for: `f` of each text of the pool, then
    /// a read of each cell's code.
    pub fn rows_where(&self, f: impl Fn(&str) -> bool) -> Vec<u32> {
        let texts = &self.pool.texts;
        let mut holds = vec![0u8];
        holds.extend((0..texts.len()).map(|k| u8::from(f(text(texts.at(k))))));
        let mut out = vec![0u32; self.codes.len()];
        let mut n = 0;
        for (i, &c) in self.codes.iter().enumerate() {
            out[n] = i as u32;
            n += usize::from(holds[c.max(0) as usize]);
        }
        out.truncate(n);
        out
    }

    /// The codes of the cells.
    pub fn codes(&self) -> &[i32] {
        &self.codes
    }

    /// The codes of `y` in the pool of `self`, [`MISSING`] for a text that it
    /// lacks, which with the codes of `self` are the keys of a join: its own
    /// where the two share a pool, and otherwise by a table of the smaller
    /// pool.
    pub fn match_pools<'y>(&self, y: &'y Self) -> Cow<'y, [i32]> {
        if Arc::ptr_eq(&self.pool, &y.pool) {
            return Cow::Borrowed(&y.codes);
        }
        let (px, py) = (&self.pool.texts, &y.pool.texts);
        let x_smaller = px.len() <= py.len();
        let (small, large) = if x_smaller { (px, py) } else { (py, px) };
        let mut pooling = Pooling::new();
        (0..small.len()).for_each(|k| {
            pooling.code(small.at(k), true);
        });
        // A pool holds each text once, so a code of `small` is its place.
        let found: Vec<i32> = (0..large.len())
            .map(|k| pooling.code(large.at(k), false))
            .collect();
        let of_y: Vec<i32> = if x_smaller {
            found
        } else {
            let mut of_y = vec![MISSING; py.len()];
            for (k, &c) in found.iter().enumerate().filter(|(_, c)| **c > 0) {
                of_y[c as usize - 1] = k as i32 + 1;
            }
            of_y
        };
        Cow::Owned(y.map(|k| of_y[k]))
    }
}

impl<const POOL: u8> Layout for Codes<POOL> {
    const NAME: &'static str = match POOL {
        DISTINCT => "codes",
        SWITCH => "codes, switch",
        _ => "codes, appended",
    };
    const GATHER: &'static str = "core";

    fn len(&self) -> usize {
        self.codes.len()
    }

    #[inline]
    fn get(&self, i: usize) -> Option<&str> {
        let c = self.codes[i];
        (c > 0).then(|| text(self.pool.texts.at(c as usize - 1)))
    }

    /// The address of the text's entry in the pool, which no other text of a
    /// living pool has, in the width of the host's addresses; no key where the
    /// pool may repeat a text.
    fn keys(&self, start: usize, out: &mut [usize]) -> bool {
        let base = self.pool.texts.offsets.as_ptr() as usize;
        for (o, &c) in out.iter_mut().zip(&self.codes[start..]) {
            *o = if c > 0 {
                base + c as usize * size_of::<i64>()
            } else {
                0
            };
        }
        self.pool.distinct
    }

    /// By the pool's texts where the cells are as many, and otherwise by the
    /// cells'.
    fn temporary<'t>(&'t self, t: &mut Temporary<'t>, add: bool) -> Vec<i32> {
        let texts = &self.pool.texts;
        if texts.len() > self.codes.len() {
            let mut of = |k| t.code(texts.at(k), add);
            return self.map(&mut of);
        }
        let of: Vec<i32> = (0..texts.len()).map(|k| t.code(texts.at(k), add)).collect();
        self.map(|k| of[k])
    }

    fn join_codes<'c>(&'c self, y: &'c Self) -> (Cow<'c, [i32]>, Cow<'c, [i32]>) {
        if self.pool.distinct && y.pool.distinct {
            (Cow::Borrowed(&self.codes[..]), self.match_pools(y))
        } else {
            join_by_texts(self, y)
        }
    }

    fn ranks_by_codes(&self) -> Vec<i32> {
        if self.pool.distinct {
            self.ranks()
        } else {
            ranks_by_texts(self)
        }
    }

    fn settle(self) -> Self {
        if self.codes.len() * 2 < self.pool.texts.len() {
            self.compact()
        } else {
            self
        }
    }

    fn encode(plain: &Offsets) -> Self {
        Self::encode_together(&[plain]).remove(0)
    }

    fn gather(&self, at: &[u32], threads: usize) -> Self {
        let column = GatherColumn {
            from: &self.codes[..],
            positions: GatherPositions::Rows(at),
            fill: None,
        };
        Codes {
            codes: core_gather(
                &[column],
                &mut CodeColumns(self.codes.len(), std::marker::PhantomData),
                threads,
            )
            .expect("room for the codes")
            .remove(0),
            pool: self.pool.clone(),
        }
    }

    /// The codes of one pool follow each other; two pools become a new one,
    /// the texts of `self` and then those that `other` adds. Where a pool may
    /// repeat texts, two pools with more texts than half the cells, or one
    /// that repeats them already, follow each other without a lookup.
    fn bind(&self, other: &Self) -> Self {
        let mut codes = Vec::with_capacity(self.len() + other.len());
        codes.extend_from_slice(&self.codes);
        if Arc::ptr_eq(&self.pool, &other.pool) {
            codes.extend_from_slice(&other.codes);
            let pool = self.pool.clone();
            return Codes { codes, pool };
        }
        let (a, b) = (&self.pool.texts, &other.pool.texts);
        let distinct = self.pool.distinct && other.pool.distinct;
        let many = (a.len() + b.len()) * 2 > self.len() + other.len();
        if POOL != DISTINCT && (many || !distinct) {
            let first = a.len() as i32;
            codes.extend(other.map(|k| k as i32 + 1 + first));
            let texts = a.bind(b);
            let pool = Arc::new(Pool {
                distinct: false,
                texts,
            });
            return Codes { codes, pool };
        }
        let mut pooling = Pooling::new();
        (0..a.len()).for_each(|k| {
            pooling.code(a.at(k), true);
        });
        let of: Vec<i32> = (0..b.len()).map(|k| pooling.code(b.at(k), true)).collect();
        codes.extend(other.map(|k| of[k]));
        Codes {
            codes,
            pool: pooling.finish(true),
        }
    }

    /// The pool of the texts that the cells hold, in the order of first use:
    /// by an array of the pool's length, or by a map where the cells are few.
    fn compact(&self) -> Self {
        let from = &self.pool.texts;
        let (mut offsets, mut bytes) = (vec![0i64], Vec::new());
        let mut add = |c: i32| {
            bytes.extend_from_slice(from.at(c as usize - 1));
            offsets.push(bytes.len() as i64);
            offsets.len() as i32 - 1
        };
        let codes = if self.len() < from.len() / 16 {
            let mut of: HashMap<i32, i32> = HashMap::new();
            let mut code = |&c: &i32| match c {
                MISSING => MISSING,
                c => *of.entry(c).or_insert_with(|| add(c)),
            };
            self.codes.iter().map(&mut code).collect()
        } else {
            let mut of = vec![0i32; from.len()];
            self.map(|k| {
                if of[k] == 0 {
                    of[k] = add(k as i32 + 1);
                }
                of[k]
            })
        };
        let pool = Pooling {
            offsets,
            bytes,
            ..Pooling::default()
        };
        Codes {
            codes,
            pool: pool.finish(self.pool.distinct),
        }
    }

    /// The ranks of the pool's texts, read by each cell's code: they count
    /// the texts that no cell holds as well, and order the cells alike.
    fn ranks(&self) -> Vec<i32> {
        let texts = &self.pool.texts;
        let texts: Vec<&str> = (0..texts.len()).map(|k| text(texts.at(k))).collect();
        let (ranks, _) = text_ranks(&texts, "the ranks").expect("memory");
        self.map(|k| ranks[k] as i32)
    }

    fn bytes(&self) -> (usize, usize) {
        (allocated(&self.codes), self.pool.texts.bytes().0)
    }
}

/// A column whose keys every column of its pool shares, for the join and the
/// bind of two tables over one pool.
#[derive(Clone)]
pub struct Shared(pub Codes);

impl Layout for Shared {
    const NAME: &'static str = "codes, one pool";
    const GATHER: &'static str = <Codes>::GATHER;
    fn len(&self) -> usize {
        self.0.len()
    }
    fn get(&self, i: usize) -> Option<&str> {
        self.0.get(i)
    }
    fn keys(&self, start: usize, out: &mut [usize]) -> bool {
        self.0.keys(start, out)
    }
    fn shared_keys(&self, start: usize, out: &mut [usize]) -> bool {
        self.0.keys(start, out)
    }
    fn encode(plain: &Offsets) -> Self {
        Shared(<Codes>::encode(plain))
    }
    fn gather(&self, at: &[u32], threads: usize) -> Self {
        Shared(self.0.gather(at, threads))
    }
    fn bind(&self, other: &Self) -> Self {
        Shared(self.0.bind(&other.0))
    }
    fn compact(&self) -> Self {
        Shared(self.0.compact())
    }
    fn bytes(&self) -> (usize, usize) {
        self.0.bytes()
    }
}

/// The codes as a host's column of integers, of the length given, which the
/// core gathers.
struct CodeColumns<'c>(usize, std::marker::PhantomData<&'c ()>);

impl<'c> HostColumns for CodeColumns<'c> {
    type Column = &'c [i32];
    type NewColumn = Vec<i32>;
    type Text = ();

    fn storage(&self, _: Self::Column) -> CellStorage {
        CellStorage::Integers
    }
    fn f64_slice(&self, _: Self::Column) -> Option<&[f64]> {
        None
    }
    fn i32_slice(&self, column: Self::Column) -> Option<&[i32]> {
        debug_assert_eq!(column.len(), self.0);
        Some(column)
    }
    fn i64_slice(&self, _: Self::Column) -> Option<&[i64]> {
        None
    }
    fn text_cell(&self, _: Self::Column, _: usize) -> Option<()> {
        None
    }
    fn text_slice(&self, _: Self::Column) -> Option<&[()]> {
        None
    }
    fn allocate(&mut self, _: Self::Column, len: usize) -> Result<Vec<i32>, MemoryRefusal> {
        Ok(vec![0; len])
    }
    fn f64_slice_mut<'n>(&self, _: &'n mut Vec<i32>) -> Option<&'n mut [f64]> {
        None
    }
    fn i32_slice_mut<'n>(&self, new: &'n mut Vec<i32>) -> Option<&'n mut [i32]> {
        Some(new)
    }
    fn i64_slice_mut<'n>(&self, _: &'n mut Vec<i32>) -> Option<&'n mut [i64]> {
        None
    }
    fn text_slice_mut<'n>(&self, _: &'n mut Vec<i32>) -> Option<&'n mut [()]> {
        None
    }
    fn allocate_codes(&mut self, len: usize) -> Result<Vec<i32>, MemoryRefusal> {
        Ok(vec![0; len])
    }
    fn write_texts(&self, _: &mut Vec<i32>, _: usize, _: &[()]) {
        unreachable!("the column holds integers");
    }
    fn scatter_texts(&self, _: &mut Vec<i32>, _: &[u32], _: &[()]) {
        unreachable!("the column holds integers");
    }
    fn gather_unheld(&self, _: &mut [Unheld<'_, '_, Self>], _: usize) -> Result<(), MemoryRefusal> {
        unreachable!("the column holds an array");
    }
    fn unpivot_unheld(
        &self,
        _: &mut [UnheldTexts<'_, Self>],
        _: Order<'_>,
        _: usize,
    ) -> Result<(), MemoryRefusal> {
        unreachable!("the benchmark unpivots no table");
    }
    fn missing_text(&self) {}
    fn finish(&mut self, _: &mut Vec<i32>, _: &GatherColumn<'_, Self>) {}
    fn finish_unpivoted(
        &mut self,
        _: &mut Vec<i32>,
        _: Option<Self::Column>,
        _: &Unpivoted,
        _: usize,
    ) {
        unreachable!("the benchmark unpivots no table");
    }
}
