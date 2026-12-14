//! The matches of a join, from one key of 64 bits for each row of each table
//! ([`super::encode`]): the rows of `y` indexed by key, the index probed by the
//! rows of `x` on threads, and the pairs of rows that a join gives, in the
//! order of `x`, each row's matches in the order of `y`.
//!
//! The index of `y` is direct where the range of its keys is narrow, the first
//! row of each key at the key's offset from the least, and an open-addressing
//! table of the first row of each key otherwise. Where the keys of `y` are
//! unique, the probe gives each row of `x` its match; where they repeat, the
//! rows of `y` are bucketed by the first row of their key, and the pairs are
//! counted, then written, by the ranges of rows of `x`.
//!
//! spec: R8/joins#the-kernel

use std::hint::select_unpredictable;
use std::sync::atomic::{AtomicBool, AtomicU32, Ordering};

use super::MATCH;
use crate::memory::{
    MemoryRefusal, bytes, try_vec, try_with_capacity, try_zeros, try_zeros_with_room,
};
use crate::progress::tick_block;
use crate::rules::parallel::{over_parts, over_rows, threads_for};
use crate::table::keys::{MISSING_KEY, NAN_KEY};

/// The row of no table: the partner of a row that matches none.
pub const NONE: u32 = u32::MAX;

/// The places of a direct index at most, beside twice the rows of `y`.
const DIRECT: usize = 1 << 22;

/// The rows between two calls of the progress hook.
const BLOCK: usize = 4096;

/// How a key of `y` is hashed: its offset from the least key of `y`, without
/// the low bits that the offsets of every key of `y` share, multiplied by
/// 2^64 divided by the golden ratio, whose top `bits` bits are the place
/// (Fibonacci hashing). The product spreads keys in arithmetic progression,
/// such as the addresses of R's strings, over every place. R's 32-bit
/// constant 3141592653 maps the addresses of strings allocated one after
/// another, 128 bytes apart, to 43% of the places they would fill, and a
/// lookup then probes 15 places on average.
#[derive(Debug, Clone, Copy)]
struct Hash {
    lo: u64,
    shift: u32,
    bits: u32,
}

impl Hash {
    fn of(keys: &[u64], lo: u64, bits: u32) -> Hash {
        let or = keys
            .iter()
            .filter(|&&k| k < NAN_KEY)
            .fold(0u64, |a, &k| a | (k - lo));
        let shift = or.trailing_zeros().min(63);
        Hash { lo, shift, bits }
    }

    #[inline(always)]
    fn at(&self, k: u64) -> usize {
        let v = k.wrapping_sub(self.lo) >> self.shift;
        (v.wrapping_mul(0x9e37_79b9_7f4a_7c15) >> (64 - self.bits)) as usize
    }
}

/// How the first row of `y` of a key is found: its place holds the row plus
/// one, and 0 where no row of `y` holds the key.
#[derive(Debug)]
enum Find {
    /// No row of `y` holds a value other than `NaN`.
    Empty,
    /// The place of a key is its offset from the least key of `y`.
    Direct { lo: u64, slots: Vec<u32> },
    /// The place of a key is its hash, or the next free place after it.
    Open { hash: Hash, slots: Vec<u32> },
}

/// The rows of `y` by key.
#[derive(Debug)]
pub struct Index<'k> {
    keys: &'k [u64],
    find: Find,
    /// The first row of `NaN`, plus one, and 0 where no row holds it.
    nan: u32,
    /// The first row of the key of each row of `y`, [`NONE`] for a missing
    /// key.
    pub first: Vec<u32>,
    /// Some key is the key of two rows or more.
    pub repeated: bool,
}

impl<'k> Index<'k> {
    /// How a key finds its row: `"direct"`, by its offset from the least key
    /// of `y`; `"hash"`, by its hash; or `"empty"`, where no row of `y` holds
    /// a value other than `NaN`.
    pub fn kind(&self) -> &'static str {
        match self.find {
            Find::Empty => "empty",
            Find::Direct { .. } => "direct",
            Find::Open { .. } => "hash",
        }
    }

    /// The index of the rows of `y` whose keys are `keys`, [`MISSING_KEY`]
    /// for a row that matches none, built on at most `threads` threads where
    /// it is direct ([`direct_on_threads`]); the index is the same for any
    /// number of threads. Its bytes, 4 for each row's first row and 4 for each
    /// place, which follow from the range of the keys, pass through `admit`
    /// before they are allocated, and its refusal is the index's. Its vectors
    /// reserve their memory by `try_reserve_exact()`, and a failure is
    /// [`MemoryRefusal::Failed`] of [`MATCH`].
    pub fn of(
        keys: &'k [u64],
        threads: usize,
        admit: &dyn Fn(u64) -> Result<(), MemoryRefusal>,
    ) -> Result<Index<'k>, MemoryRefusal> {
        let n = keys.len();
        let (lo, hi) = over_rows(n, threads, |a, b, _| {
            keys[a..b]
                .iter()
                .filter(|&&k| k < NAN_KEY)
                .fold((u64::MAX, 0u64), |(lo, hi), &k| (lo.min(k), hi.max(k)))
        })
        .into_iter()
        .fold((u64::MAX, 0u64), |(lo, hi), (a, b)| (lo.min(a), hi.max(b)));
        let direct = lo <= hi && hi - lo < DIRECT.max(2 * n) as u64;
        let bits = (2 * n).next_power_of_two().trailing_zeros().max(4);
        let places = match (lo <= hi, direct) {
            (false, _) => 0,
            (true, true) => hi - lo + 1,
            (true, false) => 1 << bits,
        };
        admit(bytes(n as u64, 4).saturating_add(bytes(places, 4)))?;
        if direct && threads_for(n, threads) > 1 {
            return direct_on_threads(keys, lo, (hi - lo + 1) as usize, threads);
        }
        let mut first = try_vec(n, NONE, MATCH)?;
        let mut repeated = false;
        let mut nan = 0u32;
        // A place holds the first row plus one, or 0.
        let mut place = |slot: &mut u32, r: usize, first: &mut [u32]| {
            if *slot == 0 {
                *slot = r as u32 + 1;
            } else {
                repeated = true;
            }
            first[r] = *slot - 1;
        };
        let find = if lo > hi {
            for (r, &k) in keys.iter().enumerate() {
                if k == NAN_KEY {
                    place(&mut nan, r, &mut first);
                }
            }
            Find::Empty
        } else if direct {
            let mut slots: Vec<u32> = try_zeros(places as usize, MATCH)?;
            for (b, chunk) in keys.chunks(BLOCK).enumerate() {
                tick_block();
                for (i, &k) in chunk.iter().enumerate() {
                    let r = b * BLOCK + i;
                    match k {
                        MISSING_KEY => {}
                        NAN_KEY => place(&mut nan, r, &mut first),
                        k => place(&mut slots[(k - lo) as usize], r, &mut first),
                    }
                }
            }
            Find::Direct { lo, slots }
        } else {
            let mask = (1usize << bits) - 1;
            let mut slots: Vec<u32> = try_zeros(1 << bits, MATCH)?;
            let hash = Hash::of(keys, lo, bits);
            for (b, chunk) in keys.chunks(BLOCK).enumerate() {
                tick_block();
                for (i, &k) in chunk.iter().enumerate() {
                    let r = b * BLOCK + i;
                    match k {
                        MISSING_KEY => {}
                        NAN_KEY => place(&mut nan, r, &mut first),
                        k => {
                            let mut h = hash.at(k);
                            loop {
                                let s = slots[h];
                                if s == 0 || keys[s as usize - 1] == k {
                                    place(&mut slots[h], r, &mut first);
                                    break;
                                }
                                h = (h + 1) & mask;
                            }
                        }
                    }
                }
            }
            Find::Open { hash, slots }
        };
        Ok(Index {
            keys,
            find,
            nan,
            first,
            repeated,
        })
    }

    /// The first row of `y` whose key is each key of `x`, [`NONE`] where
    /// none is, written into `out`. The kind of index is matched once for
    /// all of `x`, so that the loop of each kind holds its fields in
    /// registers.
    pub fn get_into(&self, x: &[u64], out: &mut [u32]) {
        // `NaN` and a missing key, above every key of `y` in a range.
        let other = |k: u64| {
            if k == NAN_KEY {
                self.nan.wrapping_sub(1)
            } else {
                NONE
            }
        };
        match &self.find {
            Find::Empty => {
                for (o, &k) in out.iter_mut().zip(x) {
                    *o = other(k);
                }
            }
            Find::Direct { lo, slots } => {
                let (lo, len) = (*lo, slots.len() as u64);
                for (o, &k) in out.iter_mut().zip(x) {
                    // A select in place of a branch: where half of the keys
                    // of `x` fall outside the range at random, a branch
                    // mispredicts on half of the rows, and LLVM compiles a
                    // plain `if` here to a branch. `slots` holds one place at
                    // least.
                    let at = k.wrapping_sub(lo);
                    let inside = at < len;
                    let s = slots[select_unpredictable(inside, at as usize, 0)];
                    *o = select_unpredictable(inside, s.wrapping_sub(1), NONE);
                    if k == NAN_KEY {
                        *o = other(k);
                    }
                }
            }
            Find::Open { hash, slots } => {
                let (hash, mask) = (*hash, slots.len() - 1);
                for (o, &k) in out.iter_mut().zip(x) {
                    if k >= NAN_KEY {
                        *o = other(k);
                        continue;
                    }
                    let mut h = hash.at(k);
                    *o = loop {
                        let s = slots[h];
                        if s == 0 {
                            break NONE;
                        }
                        if self.keys[s as usize - 1] == k {
                            break s - 1;
                        }
                        h = (h + 1) & mask;
                    };
                }
            }
        }
    }
}

/// The direct index of `keys`, whose keys other than `NaN` lie in `lo` and
/// the `len - 1` keys above it, built on `threads` threads. Each range of rows
/// writes each of its keys' rows into the key's place by an atomic maximum of
/// the row's complement, `NONE - row`, so that a place holds the least row of
/// its key whatever the order in which the threads write; a second pass makes
/// each place the row plus one, and a third gives each row the first row of
/// its key. The index equals the one that one thread builds.
/// spec: R8/joins#the-kernel
fn direct_on_threads(
    keys: &[u64],
    lo: u64,
    len: usize,
    threads: usize,
) -> Result<Index<'_>, MemoryRefusal> {
    let n = keys.len();
    let mut slots: Vec<u32> = try_zeros(len, MATCH)?;
    let nan_rows = {
        // SAFETY: `AtomicU32` has the size, alignment, and bit validity of
        // `u32`, and `slots` is reached through these atomics alone while
        // they live.
        let places: &[AtomicU32] =
            unsafe { std::slice::from_raw_parts(slots.as_mut_ptr().cast::<AtomicU32>(), len) };
        over_rows(n, threads, |a, b, cancel| {
            let mut nan = NONE;
            for start in (a..b).step_by(BLOCK) {
                if cancel.load(Ordering::Relaxed) {
                    break;
                }
                tick_block();
                for (r, &k) in keys[start..(start + BLOCK).min(b)]
                    .iter()
                    .enumerate()
                    .map(|(i, k)| (start + i, k))
                {
                    match k {
                        MISSING_KEY => {}
                        NAN_KEY => nan = nan.min(r as u32),
                        k => {
                            places[(k - lo) as usize].fetch_max(NONE - r as u32, Ordering::Relaxed);
                        }
                    }
                }
            }
            nan
        })
    };
    let nan_row = nan_rows.into_iter().min().unwrap_or(NONE);
    over_parts(&mut slots, threads, |_, part, _| {
        for s in part.iter_mut().filter(|s| **s != 0) {
            *s = NONE - *s + 1;
        }
    });
    let mut first = try_vec(n, NONE, MATCH)?;
    let repeated = over_parts(&mut first, threads, |a, part, cancel| {
        let mut repeated = false;
        for (b, chunk) in part.chunks_mut(BLOCK).enumerate() {
            if cancel.load(Ordering::Relaxed) {
                break;
            }
            tick_block();
            let at = a + b * BLOCK;
            for (i, f) in chunk.iter_mut().enumerate() {
                *f = match keys[at + i] {
                    MISSING_KEY => NONE,
                    NAN_KEY => nan_row,
                    k => slots[(k - lo) as usize] - 1,
                };
                repeated |= *f != NONE && *f != (at + i) as u32;
            }
        }
        repeated
    })
    .into_iter()
    .any(|r| r);
    Ok(Index {
        keys,
        find: Find::Direct { lo, slots },
        nan: if nan_row == NONE { 0 } else { nan_row + 1 },
        first,
        repeated,
    })
}

/// Rows of `y` by group, each group's rows in the order of `y`: a counting
/// sort. A group is numbered by its first row of `y` in the groups of keys,
/// and by its row of `x` in the lists of an overlap join
/// ([`Found::Lists`]).
#[derive(Debug)]
pub struct Buckets {
    /// Where the rows of each group begin in `rows`, by the group's number,
    /// and their end.
    pub(super) offsets: Vec<u32>,
    /// The rows of `y`, by group.
    pub(super) rows: Vec<u32>,
}

impl Buckets {
    /// The rows of `y` of each group, where `first` gives the group of each
    /// row, [`NONE`] for none. Its vectors reserve their memory by
    /// `try_reserve_exact()`, and a failure is [`MemoryRefusal::Failed`] of
    /// [`MATCH`]: at most `12 n + 8` bytes for `n` rows.
    pub(super) fn of(first: &[u32]) -> Result<Buckets, MemoryRefusal> {
        let n = first.len();
        let mut offsets: Vec<u32> = try_zeros(n + 1, MATCH)?;
        for &g in first.iter().filter(|&&g| g != NONE) {
            offsets[g as usize + 1] += 1;
        }
        for g in 0..n {
            offsets[g + 1] += offsets[g];
        }
        let mut next = try_with_capacity(n + 1, MATCH)?;
        next.extend_from_slice(&offsets);
        let mut rows: Vec<u32> = try_zeros(offsets[n] as usize, MATCH)?;
        for (r, &g) in first.iter().enumerate() {
            if g != NONE {
                rows[next[g as usize] as usize] = r as u32;
                next[g as usize] += 1;
            }
        }
        Ok(Buckets { offsets, rows })
    }

    /// The lists of the rows of `y` of each row of `x`: the list of the row
    /// `i` is `rows[offsets[i]..offsets[i + 1]]`.
    pub(super) fn of_lists(offsets: Vec<u32>, rows: Vec<u32>) -> Buckets {
        Buckets { offsets, rows }
    }

    /// The rows of the group `g`, in order.
    pub fn rows_of(&self, g: u32) -> &[u32] {
        let g = g as usize;
        &self.rows[self.offsets[g] as usize..self.offsets[g + 1] as usize]
    }

    /// The number of rows of the group `g`.
    #[inline]
    fn len_of(&self, g: u32) -> u32 {
        self.offsets[g as usize + 1] - self.offsets[g as usize]
    }
}

/// What each row of `x` matches.
#[derive(Debug)]
pub struct Matches {
    /// The group of each row of `y`: the first row of `y` of its key, of its
    /// key and its ordered value in an as-of join, and the row itself in an
    /// overlap join; [`NONE`] for a row that no row of `x` matches.
    pub first: Vec<u32>,
    /// How the rows of `x` find their rows of `y`, as the plan states it:
    /// [`Index::kind()`] in a join by equal keys, and the ordered match's
    /// kind otherwise (`super::search`).
    pub index: &'static str,
    /// What the rows of `x` match.
    pub found: Found,
}

/// What the rows of `x` match.
#[derive(Debug)]
pub enum Found {
    /// Each row of `x` matches the rows of one group of `y`, or none.
    Groups {
        /// The group of `y` that each row of `x` matches, [`NONE`] for none.
        hit: Vec<u32>,
        /// The rows of `y` by group, where a group holds several.
        buckets: Option<Buckets>,
    },
    /// Each row of `x` matches a list of rows of `y`, in the order of `y`:
    /// the lists, numbered by the row of `x`.
    Lists(Buckets),
}

impl Buckets {
    /// The bytes that the buckets hold.
    fn bytes(&self) -> u64 {
        crate::memory::bytes((self.offsets.len() + self.rows.len()) as u64, 4)
    }
}

impl Matches {
    /// The bytes that the matches hold: the groups of `y`, what each row of
    /// `x` matches, and the rows of `y` by group or the lists.
    pub fn bytes(&self) -> u64 {
        let first = crate::memory::bytes(self.first.len() as u64, 4);
        first.saturating_add(match &self.found {
            Found::Groups { hit, buckets } => crate::memory::bytes(hit.len() as u64, 4)
                .saturating_add(buckets.as_ref().map_or(0, Buckets::bytes)),
            Found::Lists(l) => l.bytes(),
        })
    }

    /// The rows of `x`.
    pub fn rows(&self) -> usize {
        match &self.found {
            Found::Groups { hit, .. } => hit.len(),
            Found::Lists(l) => l.offsets.len() - 1,
        }
    }

    /// The number of rows of `y` that the row `i` of `x` matches.
    #[inline]
    pub fn count(&self, i: usize) -> u32 {
        match &self.found {
            Found::Groups { hit, buckets } => match (hit[i], buckets) {
                (NONE, _) => 0,
                (g, Some(b)) => b.len_of(g),
                (_, None) => 1,
            },
            Found::Lists(l) => l.len_of(i as u32),
        }
    }

    /// The rows of `y` that the row `i` of `x` matches, in order.
    pub fn rows_of(&self, i: usize) -> &[u32] {
        match &self.found {
            Found::Groups { hit, buckets } => match (hit[i], buckets) {
                (NONE, _) => &[],
                (g, Some(b)) => b.rows_of(g),
                (_, None) => std::slice::from_ref(&hit[i]),
            },
            Found::Lists(l) => l.rows_of(i as u32),
        }
    }

    /// What a refusal of `relationship` counts once among the rows of `x`
    /// that match several rows: the row's group of `y`, or the row itself
    /// where it matches a list.
    pub fn counted(&self, i: usize) -> usize {
        match &self.found {
            Found::Groups { hit, .. } => hit[i] as usize,
            Found::Lists(_) => i,
        }
    }

    /// Whether the row `i` of `x` matches the group `g` of `y`.
    pub fn matches_group(&self, i: usize, g: u32) -> bool {
        match &self.found {
            Found::Groups { hit, .. } => hit[i] == g,
            Found::Lists(l) => l.rows_of(i as u32).binary_search(&g).is_ok(),
        }
    }

    /// The row of `y` of each row of `x` that matches one row at most,
    /// [`NONE`] for none, appended to `out`.
    pub fn extend_partners(&self, out: &mut Vec<u32>) {
        match &self.found {
            Found::Groups { hit, .. } => out.extend_from_slice(hit),
            Found::Lists(_) => out
                .extend((0..self.rows()).map(|i| self.rows_of(i).first().copied().unwrap_or(NONE))),
        }
    }
}

/// The matches of the rows of `x`, whose keys are `x`, among the rows of `y`,
/// whose keys are `y`, on at most `threads` threads. Each vector reserves its
/// memory by `try_reserve_exact()`, and a failure is
/// [`MemoryRefusal::Failed`] of [`MATCH`]; the index's bytes pass through
/// `admit` ([`Index::of()`]).
pub fn matches(
    x: &[u64],
    y: &[u64],
    threads: usize,
    admit: &dyn Fn(u64) -> Result<(), MemoryRefusal>,
) -> Result<Matches, MemoryRefusal> {
    let index = Index::of(y, threads, admit)?;
    let hit = probe(&index, x, threads)?;
    let buckets = match index.repeated {
        true => Some(Buckets::of(&index.first)?),
        false => None,
    };
    Ok(Matches {
        index: index.kind(),
        first: index.first,
        found: Found::Groups { hit, buckets },
    })
}

/// The first row of `y` whose key is each key of `x` in `index`, [`NONE`]
/// for none, on at most `threads` threads; the refusal
/// [`MemoryRefusal::Failed`] of [`MATCH`] where the allocator refuses.
pub fn probe(index: &Index<'_>, x: &[u64], threads: usize) -> Result<Vec<u32>, MemoryRefusal> {
    let mut hit = try_vec(x.len(), NONE, MATCH)?;
    over_parts(&mut hit, threads, |lo, part, cancel| {
        for (b, chunk) in part.chunks_mut(BLOCK).enumerate() {
            if cancel.load(Ordering::Relaxed) {
                return;
            }
            tick_block();
            let at = lo + b * BLOCK;
            index.get_into(&x[at..at + chunk.len()], chunk);
        }
    });
    Ok(hit)
}

/// The counts of the matches of the rows of `x`.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct Counts {
    /// The rows that match no row of `y`.
    pub unmatched: u64,
    /// The rows that match two rows of `y` or more.
    pub several: u64,
    /// The pairs of rows that match.
    pub pairs: u64,
}

/// The counts of the matches of the rows of `x`, on at most `threads`
/// threads.
pub fn counts(m: &Matches, threads: usize) -> Counts {
    over_rows(m.rows(), threads, |lo, hi, cancel| {
        let mut c = Counts::default();
        for start in (lo..hi).step_by(BLOCK) {
            if cancel.load(Ordering::Relaxed) {
                break;
            }
            tick_block();
            let end = (start + BLOCK).min(hi);
            match &m.found {
                // Each group of `y` of one row: a row matches one row or none.
                Found::Groups { hit, buckets: None } => {
                    let hit = &hit[start..end];
                    let none = hit.iter().filter(|&&g| g == NONE).count() as u64;
                    c.unmatched += none;
                    c.pairs += hit.len() as u64 - none;
                }
                Found::Groups {
                    hit,
                    buckets: Some(b),
                } => {
                    for &g in &hit[start..end] {
                        let n = if g == NONE { 0 } else { b.len_of(g) };
                        c.add(n);
                    }
                }
                Found::Lists(l) => {
                    for i in start..end {
                        c.add(l.len_of(i as u32));
                    }
                }
            }
        }
        c
    })
    .into_iter()
    .fold(Counts::default(), |a, c| Counts {
        unmatched: a.unmatched + c.unmatched,
        several: a.several + c.several,
        pairs: a.pairs + c.pairs,
    })
}

impl Counts {
    /// Counts a row of `x` that matches `n` rows of `y`.
    #[inline]
    fn add(&mut self, n: u32) {
        self.unmatched += u64::from(n == 0);
        self.several += u64::from(n > 1);
        self.pairs += u64::from(n);
    }
}

/// The groups of `y` that rows of `x` match ([`Matches::first`]): those
/// matched once or more, and those matched twice or more.
#[derive(Debug)]
pub struct Hits {
    once: Vec<u64>,
    more: Vec<u64>,
}

impl Hits {
    /// The bytes that the sets hold.
    pub fn bytes(&self) -> u64 {
        crate::memory::bytes((self.once.len() + self.more.len()) as u64, 8)
    }

    /// Whether a row of `x` matches the group `g`.
    #[inline]
    pub fn has_match(&self, g: u32) -> bool {
        g != NONE && (self.once[g as usize / 64] >> (g % 64)) & 1 == 1
    }

    /// Whether two rows of `x` or more match the group `g`.
    #[inline]
    pub fn several(&self, g: u32) -> bool {
        g != NONE && (self.more[g as usize / 64] >> (g % 64)) & 1 == 1
    }
}

/// The groups of `y` that the rows of `x` match, on at most `threads`
/// threads: each range keeps its own sets, which merge. The sets reserve
/// their memory by `try_reserve_exact()`, and a failure is
/// [`MemoryRefusal::Failed`] of [`MATCH`]: `16 ceil(n / 64)` bytes for each
/// range, of `n` rows of `y` ([`hits_bytes()`]).
pub fn hits(m: &Matches, threads: usize) -> Result<Hits, MemoryRefusal> {
    let words = m.first.len().div_ceil(64);
    let parts = over_rows(m.rows(), threads, |lo, hi, cancel| {
        let mut once: Vec<u64> = try_zeros(words, MATCH)?;
        let mut more: Vec<u64> = try_zeros(words, MATCH)?;
        let mut mark = |g: u32| {
            if g != NONE {
                let (w, bit) = (g as usize / 64, 1u64 << (g % 64));
                more[w] |= once[w] & bit;
                once[w] |= bit;
            }
        };
        for start in (lo..hi).step_by(BLOCK) {
            if cancel.load(Ordering::Relaxed) {
                break;
            }
            tick_block();
            let end = (start + BLOCK).min(hi);
            match &m.found {
                Found::Groups { hit, .. } => hit[start..end].iter().for_each(|&g| mark(g)),
                Found::Lists(l) => {
                    (start..end).for_each(|i| l.rows_of(i as u32).iter().for_each(|&g| mark(g)))
                }
            }
        }
        Ok((once, more))
    });
    let mut parts = parts.into_iter();
    let (mut once, mut more) = parts.next().transpose()?.unwrap_or_default();
    for part in parts {
        let (o, m) = part?;
        for w in 0..words {
            more[w] |= m[w] | (once[w] & o[w]);
            once[w] |= o[w];
        }
    }
    Ok(Hits { once, more })
}

/// The bytes that [`hits()`] allocates at most for `n` rows of `y` on
/// `threads` threads.
pub(super) fn hits_bytes(n: u64, threads: usize) -> u64 {
    crate::memory::bytes(n.div_ceil(64), 16).saturating_mul(threads.max(1) as u64)
}

/// The pairs of a join, as two columns of rows: of `x`, and of `y`.
#[derive(Debug, Default, PartialEq, Eq)]
pub struct Pairs {
    /// The row of `x` of each pair, [`NONE`] for a row of `y` alone.
    pub x: Vec<u32>,
    /// The row of `y` of each pair, [`NONE`] for a row of `x` alone.
    pub y: Vec<u32>,
}

/// The pairs of the rows of `x` and their matches, in the order of `x`, each
/// row's matches in the order of `y`, with a pair of each row of `x` that
/// matches none and [`NONE`] where `unmatched`; `rows` is their number, and
/// each column has room for `room` more, the rows of `y` alone that a right or
/// a full join appends. Each range of rows of `x` writes its pairs at the
/// place that the counts of the ranges before it give, on at most `threads`
/// threads, by a loop of the kind of [`Found`] that the range chooses once.
/// Each column is allocated zeroed ([`try_zeros_with_room()`]), so that no
/// pass writes the zeros, and a failure is [`MemoryRefusal::Failed`] of
/// [`super::PAIRS`].
/// spec: R8/joins#the-kernel
pub fn pairs(
    m: &Matches,
    unmatched: bool,
    rows: usize,
    room: usize,
    threads: usize,
) -> Result<Pairs, MemoryRefusal> {
    let n = m.rows();
    let size = |i: usize| match m.count(i) {
        0 => u32::from(unmatched),
        c => c,
    } as usize;
    // The pairs of each range, and where they start.
    let sizes = over_rows(n, threads, |lo, hi, _| {
        (lo, (lo..hi).map(size).sum::<usize>())
    });
    let mut starts = Vec::with_capacity(sizes.len());
    let mut at = 0usize;
    for (lo, s) in sizes {
        starts.push((lo, at));
        at += s;
    }
    debug_assert_eq!(at, rows);
    let column = || try_zeros_with_room::<u32>(rows, room, super::PAIRS);
    let mut out = Pairs {
        x: column()?,
        y: column()?,
    };
    let o = PairColumns(out.x.as_mut_ptr(), out.y.as_mut_ptr());
    let o = &o;
    over_rows(n, threads, |lo, hi, cancel: &AtomicBool| {
        let Ok(k) = starts.binary_search_by_key(&lo, |&(l, _)| l) else {
            unreachable!("the ranges of two calls of `over_rows` over the same rows are one")
        };
        let p = starts[k].1;
        // SAFETY: the range writes its own pairs, from `p` to the start of
        // the next range, within the `rows` pairs of each column.
        unsafe {
            match &m.found {
                Found::Groups { hit, buckets: None } => {
                    write_single(o, p, lo, hi, cancel, unmatched, hit)
                }
                Found::Groups {
                    hit,
                    buckets: Some(b),
                } => write_lists(o, p, lo, hi, cancel, unmatched, |i| match hit[i] {
                    NONE => &[],
                    g => b.rows_of(g),
                }),
                Found::Lists(l) => {
                    write_lists(o, p, lo, hi, cancel, unmatched, |i| l.rows_of(i as u32))
                }
            }
        }
    });
    Ok(out)
}

/// The columns of the pairs, which the ranges of [`pairs()`] share.
struct PairColumns(*mut u32, *mut u32);

// SAFETY: each range writes the pairs of its own rows of `x`, at the places
// that the counts of the ranges before it give, which do not overlap.
unsafe impl Sync for PairColumns {}

/// Writes the pairs of the rows `lo..hi` of `x` from the pair `p`, where each
/// row matches the one row `hit[i]` of `y`, or none ([`NONE`]), which a pair
/// holds where `unmatched`.
///
/// # Safety
///
/// The pairs from `p` to the start of the next range lie within both columns
/// of `o`, and no other range writes them.
#[inline(always)]
unsafe fn write_single(
    o: &PairColumns,
    mut p: usize,
    lo: usize,
    hi: usize,
    cancel: &AtomicBool,
    unmatched: bool,
    hit: &[u32],
) {
    for start in (lo..hi).step_by(BLOCK) {
        if cancel.load(Ordering::Relaxed) {
            return;
        }
        tick_block();
        let end = (start + BLOCK).min(hi);
        for (i, &g) in hit[start..end].iter().enumerate() {
            if g != NONE || unmatched {
                // SAFETY: as the function states.
                unsafe {
                    *o.0.add(p) = (start + i) as u32;
                    *o.1.add(p) = g;
                }
                p += 1;
            }
        }
    }
}

/// Writes the pairs of the rows `lo..hi` of `x` from the pair `p`, each row
/// `i` with each of the rows `rows_of(i)` of `y`, in order, and with
/// [`NONE`] where it matches none and `unmatched`.
///
/// # Safety
///
/// As [`write_single()`].
#[inline(always)]
unsafe fn write_lists<'r>(
    o: &PairColumns,
    mut p: usize,
    lo: usize,
    hi: usize,
    cancel: &AtomicBool,
    unmatched: bool,
    rows_of: impl Fn(usize) -> &'r [u32],
) {
    for start in (lo..hi).step_by(BLOCK) {
        if cancel.load(Ordering::Relaxed) {
            return;
        }
        tick_block();
        for i in start..(start + BLOCK).min(hi) {
            let ys = rows_of(i);
            if ys.is_empty() && !unmatched {
                continue;
            }
            let ys: &[u32] = if ys.is_empty() { &[NONE] } else { ys };
            for &j in ys {
                // SAFETY: as the function states.
                unsafe {
                    *o.0.add(p) = i as u32;
                    *o.1.add(p) = j;
                }
                p += 1;
            }
        }
    }
}

/// The rows of `x` whose number of matches `keep` keeps, in order, `rows` of
/// them, the rows of a semi or an anti join: each range of rows of `x` writes
/// its rows at the place that the counts of the ranges before it give, on at
/// most `threads` threads. The rows reserve their memory by
/// `try_reserve_exact()`, and a failure is [`MemoryRefusal::Failed`] of
/// [`super::PAIRS`].
pub fn chosen(
    m: &Matches,
    keep: impl Fn(u32) -> bool + Sync,
    rows: usize,
    threads: usize,
) -> Result<Vec<u32>, MemoryRefusal> {
    chosen_of(m, keep, rows, threads, super::PAIRS)
}

/// [`chosen()`], whose failure of a reservation is of `part`.
fn chosen_of(
    m: &Matches,
    keep: impl Fn(u32) -> bool + Sync,
    rows: usize,
    threads: usize,
    part: &'static str,
) -> Result<Vec<u32>, MemoryRefusal> {
    let n = m.rows();
    let sizes = over_rows(n, threads, |lo, hi, _| {
        (lo, (lo..hi).filter(|&i| keep(m.count(i))).count())
    });
    let mut starts = Vec::with_capacity(sizes.len());
    let mut at = 0usize;
    for (lo, s) in sizes {
        starts.push((lo, at));
        at += s;
    }
    debug_assert_eq!(at, rows);
    let mut out = try_vec(rows, 0u32, part)?;
    /// The rows, which the ranges share.
    struct Out(*mut u32);
    // SAFETY: each range writes its own rows of `x`, at the places that the
    // counts of the ranges before it give, which do not overlap.
    unsafe impl Sync for Out {}
    let o = Out(out.as_mut_ptr());
    let o = &o;
    over_rows(n, threads, |lo, hi, cancel: &AtomicBool| {
        let Ok(k) = starts.binary_search_by_key(&lo, |&(l, _)| l) else {
            unreachable!("the ranges of two calls of `over_rows` over the same rows are one")
        };
        let mut p = starts[k].1;
        for start in (lo..hi).step_by(BLOCK) {
            if cancel.load(Ordering::Relaxed) {
                return;
            }
            tick_block();
            for i in start..(start + BLOCK).min(hi) {
                if keep(m.count(i)) {
                    // SAFETY: `p` is below the start of the next range, so
                    // within the rows, and no other range writes it.
                    unsafe { *o.0.add(p) = i as u32 };
                    p += 1;
                }
            }
        }
    });
    Ok(out)
}

/// The rows of `x` whose number of matches `keep` keeps, in order, on at
/// most `threads` threads: counted, then written ([`chosen()`]); the refusal
/// [`MemoryRefusal::Failed`] of [`MATCH`] where the allocator refuses.
pub fn choose(
    m: &Matches,
    keep: impl Fn(u32) -> bool + Sync,
    threads: usize,
) -> Result<Vec<u32>, MemoryRefusal> {
    let rows = over_rows(m.rows(), threads, |lo, hi, _| {
        (lo..hi).filter(|&i| keep(m.count(i))).count()
    })
    .into_iter()
    .sum();
    chosen_of(m, keep, rows, threads, MATCH)
}

/// The rows of `y` that no row of `x` matches, in order: those that no row
/// can match ([`NONE`] in [`Matches::first`]), and those of the groups that
/// no row of `x` matches; the refusal [`MemoryRefusal::Failed`] of [`MATCH`]
/// where the allocator refuses.
pub fn unmatched_rows(m: &Matches, hits: &Hits) -> Result<Vec<u32>, MemoryRefusal> {
    let alone = |g: &u32| !hits.has_match(*g);
    let mut out = try_with_capacity(m.first.iter().filter(|g| alone(g)).count(), MATCH)?;
    out.extend(
        m.first
            .iter()
            .enumerate()
            .filter(|(_, g)| alone(g))
            .map(|(r, _)| r as u32),
    );
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::table::keys::integer_key;

    fn keys(x: &[Option<i64>]) -> Vec<u64> {
        x.iter()
            .map(|v| v.map_or(MISSING_KEY, integer_key))
            .collect()
    }

    /// The pairs of a left join by a plain search, for comparison.
    fn searched(x: &[u64], y: &[u64]) -> (Vec<u32>, Vec<u32>) {
        let (mut a, mut b) = (Vec::new(), Vec::new());
        for (i, &k) in x.iter().enumerate() {
            let ys: Vec<u32> = (0..y.len() as u32)
                .filter(|&j| k != MISSING_KEY && y[j as usize] == k)
                .collect();
            if ys.is_empty() {
                a.push(i as u32);
                b.push(NONE);
            }
            for j in ys {
                a.push(i as u32);
                b.push(j);
            }
        }
        (a, b)
    }

    fn left(x: &[u64], y: &[u64], threads: usize) -> (Vec<u32>, Vec<u32>) {
        let m = matches(x, y, threads, &|_| Ok(())).unwrap();
        let c = counts(&m, threads);
        let rows = (c.pairs + c.unmatched) as usize;
        let p = pairs(&m, true, rows, 0, threads).unwrap();
        (p.x, p.y)
    }

    #[test]
    fn a_missing_key_matches_none_and_nan_matches_nan() {
        let y = vec![integer_key(1), NAN_KEY, MISSING_KEY, integer_key(2)];
        let x = vec![MISSING_KEY, NAN_KEY, integer_key(2), integer_key(3)];
        let m = matches(&x, &y, 1, &|_| Ok(())).unwrap();
        let mut hit = Vec::new();
        m.extend_partners(&mut hit);
        assert_eq!(hit, [NONE, 1, 3, NONE]);
        assert!(matches!(m.found, Found::Groups { buckets: None, .. }));
        let h = hits(&m, 1).unwrap();
        assert_eq!(unmatched_rows(&m, &h).unwrap(), [0, 2]);
    }

    #[test]
    fn repeated_keys_pair_in_the_order_of_y() {
        let y = keys(&[Some(1), Some(2), Some(1), None, Some(2), Some(1)]);
        let x = keys(&[Some(2), Some(9), Some(1), None]);
        let m = matches(&x, &y, 1, &|_| Ok(())).unwrap();
        assert!(matches!(
            m.found,
            Found::Groups {
                buckets: Some(_),
                ..
            }
        ));
        assert_eq!(m.rows_of(0), [1, 4]);
        assert_eq!(m.rows_of(2), [0, 2, 5]);
        let c = counts(&m, 1);
        assert_eq!(
            c,
            Counts {
                unmatched: 2,
                several: 2,
                pairs: 5
            }
        );
        assert_eq!(left(&x, &y, 1), searched(&x, &y));
        let h = hits(&m, 1).unwrap();
        assert!(h.has_match(0) && h.has_match(1) && !h.several(0));
        assert_eq!(unmatched_rows(&m, &h).unwrap(), [3]);
        assert_eq!(choose(&m, |n| n == 0, 1).unwrap(), [1, 3]);
        assert_eq!(chosen(&m, |n| n == 0, 2, 1).unwrap(), [1, 3]);
        assert_eq!(chosen(&m, |n| n > 0, 2, 1).unwrap(), [0, 2]);
    }

    #[test]
    fn the_pairs_reserve_room_and_a_refused_reservation_names_its_part() {
        let y = keys(&[Some(1), Some(2), Some(1)]);
        let x = keys(&[Some(2), Some(9), Some(1)]);
        let m = matches(&x, &y, 1, &|_| Ok(())).unwrap();
        let p = pairs(&m, true, 4, 2, 1).unwrap();
        assert_eq!(
            (p.x.as_slice(), p.y.as_slice()),
            (&[0, 1, 2, 2][..], &[1, NONE, 0, 2][..])
        );
        assert!(p.x.capacity() >= 6 && p.y.capacity() >= 6);
        match pairs(&m, true, 4, usize::MAX / 2, 1) {
            Err(MemoryRefusal::Failed { part, .. }) => assert_eq!(part, super::super::PAIRS),
            other => panic!("{other:?}"),
        }
    }

    #[test]
    fn a_direct_index_built_on_threads_equals_the_one_of_one_thread() {
        // 3 x 2^17 rows, so that four threads take a range each: keys that
        // repeat in random order, a missing key, and `NaN` at rows of several
        // ranges.
        let n = 3 << 17;
        let mut y: Vec<u64> = (0..n as u64)
            .map(|i| integer_key(((i * 2_654_435_761) % 100_003) as i64))
            .collect();
        for r in [5, 200_000, 390_000] {
            y[r] = NAN_KEY;
        }
        for r in [7, 150_000, 300_001] {
            y[r] = MISSING_KEY;
        }
        let one = Index::of(&y, 1, &|_| Ok(())).unwrap();
        let four = Index::of(&y, 4, &|_| Ok(())).unwrap();
        let slots = |i: &Index<'_>| match &i.find {
            Find::Direct { lo, slots } => (*lo, slots.clone()),
            other => panic!("{other:?}"),
        };
        assert_eq!(slots(&one), slots(&four));
        assert_eq!((one.nan, one.repeated), (four.nan, four.repeated));
        assert_eq!(one.first, four.first);
        assert_eq!(four.nan, 6);
        let unique: Vec<u64> = (0..n as u64).rev().map(|i| integer_key(i as i64)).collect();
        let four = Index::of(&unique, 4, &|_| Ok(())).unwrap();
        assert!(!four.repeated && four.nan == 0);
        assert_eq!(four.first, (0..n as u32).collect::<Vec<_>>());
    }

    #[test]
    fn wide_keys_take_the_open_table_and_narrow_ones_the_direct_index() {
        let wide: Vec<u64> = (0..1000).map(|i| integer_key(i * 2_000_000 - 7)).collect();
        assert!(matches!(
            Index::of(&wide, 1, &|_| Ok(())).unwrap().find,
            Find::Open { .. }
        ));
        let narrow: Vec<u64> = (0..1000).map(integer_key).collect();
        assert!(matches!(
            Index::of(&narrow, 1, &|_| Ok(())).unwrap().find,
            Find::Direct { .. }
        ));
        let x: Vec<u64> = (0..3000)
            .map(|i| integer_key((i % 1500) * 2_000_000 - 7))
            .collect();
        assert_eq!(left(&x, &wide, 1), searched(&x, &wide));
        let x: Vec<u64> = (0..3000).map(|i| integer_key(i % 1500)).collect();
        assert_eq!(left(&x, &narrow, 1), searched(&x, &narrow));
    }

    #[test]
    fn long_joins_pair_alike_on_one_thread_and_on_several() {
        // 2^18 rows of x take more than one range; keys of y repeat.
        let mut s = 0x9e37_79b9_7f4a_7c15u64;
        let mut next = || {
            s ^= s << 13;
            s ^= s >> 7;
            s ^= s << 17;
            s
        };
        let y: Vec<u64> = (0..50_000)
            .map(|_| integer_key((next() % 40_000) as i64))
            .collect();
        let x: Vec<u64> = (0..1 << 18)
            .map(|_| match next() % 100 {
                0 => MISSING_KEY,
                _ => integer_key((next() % 45_000) as i64),
            })
            .collect();
        let one = left(&x, &y, 1);
        assert_eq!(one, left(&x, &y, 4));
        let unmatched = counts(&matches(&x, &y, 1, &|_| Ok(())).unwrap(), 1).unmatched as usize;
        let (m1, m4) = (
            matches(&x, &y, 1, &|_| Ok(())).unwrap(),
            matches(&x, &y, 4, &|_| Ok(())).unwrap(),
        );
        assert_eq!(
            chosen(&m1, |n| n == 0, unmatched, 1).unwrap(),
            chosen(&m4, |n| n == 0, unmatched, 4).unwrap()
        );
        assert_eq!(
            chosen(&m4, |n| n == 0, unmatched, 4).unwrap(),
            choose(&m4, |n| n == 0, 4).unwrap()
        );
        let m1 = matches(&x, &y, 1, &|_| Ok(())).unwrap();
        let m4 = matches(&x, &y, 4, &|_| Ok(())).unwrap();
        let (h1, h4) = (hits(&m1, 1).unwrap(), hits(&m4, 4).unwrap());
        assert_eq!((h1.once.clone(), h1.more.clone()), (h4.once, h4.more));
        assert_eq!(counts(&m1, 1), counts(&m4, 4));
        // Every pair of the search, by a sample of rows of x.
        let (sx, sy) = searched(&x[..2000], &y);
        let k = sx.len();
        assert_eq!((&one.0[..k], &one.1[..k]), (&sx[..], &sy[..]));
    }

    #[test]
    fn each_kind_of_match_pairs_as_its_rows_state_on_one_thread_and_on_several() {
        // 3 x 2^16 rows of x, so that four threads take three ranges; a
        // tenth of the rows of x match none.
        let n = 3 << 16;
        let x: Vec<u64> = (0..n)
            .map(|i| {
                integer_key(if i % 10 == 3 {
                    -1
                } else {
                    (i * 7919 % 50_000) as i64
                })
            })
            .collect();
        let unique: Vec<u64> = (0..50_000).map(integer_key).collect();
        let repeated: Vec<u64> = (0..100_000).map(|j| integer_key(j % 50_000)).collect();
        // Lists of 0 to 2 rows of `y`, by row of `x`.
        let mut offsets = vec![0u32];
        let mut rows = Vec::new();
        for i in 0..n as u32 {
            rows.extend((0..i % 3).map(|k| i * 2 + k));
            offsets.push(rows.len() as u32);
        }
        let kinds = [
            matches(&x, &unique, 1, &|_| Ok(())).unwrap(),
            matches(&x, &repeated, 1, &|_| Ok(())).unwrap(),
            Matches {
                first: Vec::new(),
                index: "lists",
                found: Found::Lists(Buckets::of_lists(offsets, rows)),
            },
        ];
        assert!(matches!(
            kinds[0].found,
            Found::Groups { buckets: None, .. }
        ));
        assert!(matches!(
            kinds[1].found,
            Found::Groups {
                buckets: Some(_),
                ..
            }
        ));
        for m in &kinds {
            for unmatched in [false, true] {
                // The pairs that the rows of each row of `x` state.
                let (mut a, mut b) = (Vec::new(), Vec::new());
                for i in 0..m.rows() {
                    let ys = m.rows_of(i);
                    if ys.is_empty() && unmatched {
                        a.push(i as u32);
                        b.push(NONE);
                    }
                    for &j in ys {
                        a.push(i as u32);
                        b.push(j);
                    }
                }
                for threads in [1, 4] {
                    let p = pairs(m, unmatched, a.len(), 3, threads).unwrap();
                    assert_eq!((&p.x, &p.y), (&a, &b), "{} {unmatched} {threads}", m.index);
                    assert!(p.x.capacity() >= a.len() + 3 && p.y.capacity() >= a.len() + 3);
                }
            }
        }
    }
}
