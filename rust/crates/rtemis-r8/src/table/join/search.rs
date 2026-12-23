//! The matches of an as-of join and of an overlap join
//! ([`super::ordered`]): the rows of `y` grouped by the keys of `by` (the
//! index of a join by equal keys, [`super::kernel::Index`]), each group's
//! rows ordered by their ordered value, and each row of `x` searched in its
//! group on the call's threads.
//!
//! An as-of join gives each row of `x` the rows of `y` tied at the matched
//! value, as a group of `y` ([`Found::Groups`]): the rows of one key and one
//! ordered value, numbered by their first row. Where the groups of `y` are
//! large, the rows of `x` are merged with each group of `y` in place of the
//! searches: as they are where they are in order, and sorted by their group
//! and value otherwise ([`kernel()`]).
//!
//! An overlap join gives each row of `x` a list of rows of `y`, in the order
//! of `y` ([`Found::Lists`]), counted, then written. The intervals of `y` in a
//! group are an implicit augmented interval tree: sorted by start, each node
//! holding the greatest end of its subtree (Heng Li's cgranges), which a point
//! searches in time logarithmic in the group's rows plus its matches. The
//! points of `y` in a group are sorted, and the matches of an interval of
//! `x` are the points between its ends.
//!
//! spec: R8/joins#ordered-joins

use std::sync::atomic::{AtomicBool, Ordering};

use super::kernel::{Buckets, Found, Index, Matches, probe};
use super::ordered::{Bounds, SortedInPlace, Within};
use super::{INDEX, JoinRefusal, MATCH, MATCHES, MAX_ROWS, SORT_X, SORT_Y};
use crate::memory::{
    Budget, MemoryRefusal, bytes, try_collect, try_vec, try_with_capacity, try_zeros,
};
use crate::progress::tick_block;
use crate::rules::parallel::{over_parts, over_rows};
use crate::table::NONE;
use crate::table::keys::NAN_KEY;

/// The rows between two calls of the progress hook.
const BLOCK: usize = 4096;

/// The rows of `y` at or above which an as-of join sorts `x` and merges, where
/// `x` also holds [`MERGE_X_ROWS`] rows and the groups of `y` [`MERGE_GROUP`]
/// rows on average ([`kernel()`]).
const MERGE_Y_ROWS: usize = 1 << 21;

/// The rows of `x` at or above which an as-of join sorts `x` and merges.
const MERGE_X_ROWS: usize = 1 << 16;

/// The rows of a group of `y` on average at or above which an as-of join
/// sorts `x` and merges.
const MERGE_GROUP: usize = 1 << 6;

/// The rows of `x` a group of `y` on average at or above which an as-of join
/// merges an `x` in order ([`in_order()`]) as it is.
const IN_ORDER_GROUP: usize = 1 << 13;

/// The rows of `x` whose searches advance together ([`search_lanes()`]): the
/// reads of one step of each are apart, so the processor waits for them at
/// once.
const LANES: usize = 16;

/// The rows of each window of `x` that [`in_order()`] reads, and the windows,
/// spread over `x`; a smaller `x` is read whole.
const ORDER_WINDOW: usize = 256;
const ORDER_WINDOWS: usize = 64;

/// [`in_order()`] reads `x` as in order where at most `1 / ORDER_FALLS` of
/// the consecutive rows of a group hold a value below that of the row before.
const ORDER_FALLS: usize = 64;

/// [`in_order()`] reads `x` as in order where its runs of one group hold
/// `ORDER_RUN` rows or more on average, as the windows of [`order_of()`] read
/// them. From runs of 8 rows, the merge as is and the search of one row at a
/// time take at most 1.25 times the least time of the searches of [`LANES`]
/// rows and the sorted merge.
const ORDER_RUN: usize = 8;

/// The kernel of an as-of match.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Kernel {
    /// Binary searches of its group of `y` for the rows of `x`, which
    /// advance together ([`asof_searched()`]).
    Search,
    /// A binary search of its group of `y` for each row of `x` in turn
    /// ([`asof_searched_in_order()`]).
    SearchInOrder,
    /// A merge of the rows of `x` sorted by group and ordered value
    /// ([`asof_merged()`]).
    Merge,
    /// A merge of the rows of `x` as they are ([`asof_merged_in_order()`]).
    MergeInOrder,
}

/// The kernel of an as-of join of the rows of `x` of the groups `gx` and the
/// ordered values `ox` with the `ny` rows of `y`, `sorted`, whatever the
/// threads. An `x` in order ([`in_order()`]) is merged as it is where it holds
/// [`IN_ORDER_GROUP`] rows a group of `y` on average and searched a row at a
/// time otherwise: consecutive searches read neighboring keys, which the
/// cache holds, and take the same branches. Another `x` is sorted and merged
/// where `y` reaches [`MERGE_Y_ROWS`], `x` [`MERGE_X_ROWS`], and the groups of
/// `y` [`MERGE_GROUP`]: the merge reads both tables in order, where a search
/// of a large group misses the cache at most of its steps. Any other `x`
/// takes the searches of [`LANES`] rows that advance together. The
/// thresholds follow the times of `times_of_the_search_and_the_merge()`, and
/// the held-out result of the rule is in the spec. The rows a group are a
/// quotient, so that no product of sizes exceeds the `usize` of 32 bits of
/// WebAssembly.
/// spec: R8/joins#ordered-joins
fn kernel(gx: &[u32], ox: &[u64], ny: usize, sorted: &Sorted) -> Kernel {
    let nx = gx.len();
    let y_a_group = rows_a_group(sorted.rows.len(), sorted.groups);
    let sort = ny >= MERGE_Y_ROWS && nx >= MERGE_X_ROWS && y_a_group >= MERGE_GROUP;
    if in_order(gx, ox) {
        if rows_a_group(nx, sorted.groups) >= IN_ORDER_GROUP {
            Kernel::MergeInOrder
        } else {
            Kernel::SearchInOrder
        }
    } else if sort {
        Kernel::Merge
    } else {
        Kernel::Search
    }
}

/// The rows of `rows` in `groups` groups on average, `rows` where no group
/// holds a row: a quotient, which lies within the type of its sizes at any
/// width, where a product of a threshold and the groups exceeds a `usize` of
/// 32 bits at 2^19 groups.
fn rows_a_group<T: Copy + PartialOrd + std::ops::Div<Output = T> + From<u8>>(
    rows: T,
    groups: T,
) -> T {
    let one = T::from(1);
    rows / if groups < one { one } else { groups }
}

/// The group of each row of `y` and of each row of `x` from the keys of `by`,
/// on at most `threads` threads, and the count of the groups: the keys of `y`
/// numbered from 0 in the order of their first rows ([`numbered()`]), so that
/// the offsets of [`Sorted`] take a place for each group, not for each row of
/// `y`; [`NONE`] for a missing key of `y` and for a key of `x` that no row of
/// `y` holds. Every row is of one group where `by` names no column (`None`).
/// The index's bytes pass through `admit` ([`Index::of()`]). The keys of
/// `by` are freed as the groups replace them: those of `x` once probed, those
/// of `y` with the index, so that the kernels run without them. Each vector
/// reserves its memory by `try_reserve_exact()`, and a failure is
/// [`MemoryRefusal::Failed`] of [`MATCH`]. spec: R8/joins#memory
fn groups(
    by: Option<(Vec<u64>, Vec<u64>)>,
    nx: usize,
    ny: usize,
    threads: usize,
    admit: &dyn Fn(u64) -> Result<(), MemoryRefusal>,
) -> Result<(Vec<u32>, Vec<u32>, usize), MemoryRefusal> {
    Ok(match by {
        Some((kx, ky)) => {
            let index = Index::of(&ky, threads, admit)?;
            let mut gx = probe(&index, &kx, threads)?;
            drop(kx);
            let (gy, count) = numbered(&index.first, threads)?;
            drop(index);
            drop(ky);
            let gy_ref = &gy;
            over_parts(&mut gx, threads, |_, part, _| {
                for g in part.iter_mut().filter(|g| **g != NONE) {
                    *g = gy_ref[*g as usize];
                }
            });
            (gy, gx, count)
        }
        None => (
            try_zeros(ny, MATCH)?,
            try_vec(nx, if ny == 0 { NONE } else { 0 }, MATCH)?,
            usize::from(ny > 0),
        ),
    })
}

/// The number of the group of each row of `first`, which holds the first row
/// of each row's key or [`NONE`], on at most `threads` threads, and the count
/// of the groups: a row that is its own first row takes the count of such
/// rows before it, and another row the number of its first row. The numbers
/// reserve their memory by `try_reserve_exact()`, and a failure is
/// [`MemoryRefusal::Failed`] of [`MATCH`].
fn numbered(first: &[u32], threads: usize) -> Result<(Vec<u32>, usize), MemoryRefusal> {
    let n = first.len();
    let lead = |r: usize| first[r] == r as u32;
    let leads = over_rows(n, threads, |lo, hi, _| {
        (lo, (lo..hi).filter(|&r| lead(r)).count())
    });
    let mut starts = Vec::with_capacity(leads.len());
    let mut count = 0;
    for (lo, c) in leads {
        starts.push((lo, count));
        count += c;
    }
    let mut g = try_vec(n, NONE, MATCH)?;
    let starts = &starts;
    over_parts(&mut g, threads, |lo, part, _| {
        // The ranges of `over_parts()` and `over_rows()` agree for the same
        // rows and threads; the count from the range's start covers any other.
        let (s, before) = starts[starts.partition_point(|&(s, _)| s <= lo) - 1];
        let mut next = before + (s..lo).filter(|&r| lead(r)).count();
        for (r, out) in (lo..).zip(part.iter_mut()) {
            if lead(r) {
                *out = next as u32;
                next += 1;
            }
        }
    });
    /// The numbers, which the ranges share.
    struct Out(*mut u32);
    // SAFETY: each range writes the numbers of its own rows that are not
    // their own first rows, and reads those of first rows, which no range
    // writes.
    unsafe impl Sync for Out {}
    let out = Out(g.as_mut_ptr());
    let out = &out;
    over_rows(n, threads, |lo, hi, _| {
        for (r, &f) in (lo..).zip(&first[lo..hi]) {
            if f != NONE && f != r as u32 {
                // SAFETY: `r` is a row of this range alone; `f` is a first
                // row, whose number the pass above wrote.
                unsafe { *out.0.add(r) = *out.0.add(f as usize) };
            }
        }
    });
    Ok((g, count))
}

/// The rows of a table by group, each group's rows ordered by their keys
/// and, among equal keys, by row: those of a group ([`groups()`]) whose
/// `keep` holds.
pub(super) struct Sorted {
    /// Where the rows of each group begin, by the group's first row of `y`,
    /// and their end.
    offsets: Vec<u32>,
    /// The rows; in the index of an as-of join, after [`runs()`], the first
    /// row of the run of each row's key.
    rows: Vec<u32>,
    /// The key of each row of `rows`.
    keys: Vec<u64>,
    /// The groups that hold a row.
    groups: usize,
}

/// The rows of `rows` and their keys, which the ranges of the sort share.
struct Shared(*mut u32, *mut u64);
// SAFETY: each range writes the rows and keys of the groups that start in it,
// which no other range writes.
unsafe impl Sync for Shared {}

impl Sorted {
    /// The rows of the groups `g`, of `groups` groups, whose `keep` holds,
    /// ordered by `key` in each group on at most `threads` threads. A group in
    /// order keeps its rows; a group of 2^16 rows or more takes R8's radix
    /// sort of rows ([`crate::table::sort::try_sort_by_keys`]) over its own
    /// keys, on the share of `threads` of its rows, so that the sorts of the
    /// ranges together take about `threads` threads. A large group out of
    /// order sorts in its range, each range one group at a time, so that at
    /// most `threads` sorts allocate at once, in proportion to their rows:
    /// `admit` admits the bytes of the `threads` costliest of them
    /// ([`Sorted::large_bytes()`]) before they allocate, each charged as a
    /// sort that moves pairs and, where `admit` refuses that, as its own radix
    /// sort, which the keys of each group read once more to find; a `g` whose
    /// large groups are in order admits none. Each vector reserves its memory by
    /// `try_reserve_exact()`, and a failure is [`MemoryRefusal::Failed`] of
    /// `part`; [`Sorted::fixed_bytes()`] bounds the vectors other than the
    /// sorts'.
    fn of(
        groups: usize,
        g: &[u32],
        key: &[u64],
        keep: impl Fn(usize) -> bool,
        threads: usize,
        part: &'static str,
        admit: impl Fn(u64) -> Result<(), MemoryRefusal>,
    ) -> Result<Sorted, MemoryRefusal> {
        Sorted::with(groups, g, key, keep, threads, part, admit, false).map(|(s, _)| s)
    }

    /// [`Sorted::of()`], where a refusal of `admit`, or a failed reservation
    /// of a sort of a large group, sorts each large group out of order in
    /// place ([`sort_in_place()`]), which allocates nothing: a refusal of
    /// `admit` all of them, a failed reservation its own group. The second
    /// value states the groups sorted in place, with the first refusal.
    /// spec: R8/joins#memory
    fn of_or_in_place(
        groups: usize,
        g: &[u32],
        key: &[u64],
        keep: impl Fn(usize) -> bool,
        threads: usize,
        part: &'static str,
        admit: impl Fn(u64) -> Result<(), MemoryRefusal>,
    ) -> Result<(Sorted, Option<SortedInPlace>), MemoryRefusal> {
        Sorted::with(groups, g, key, keep, threads, part, admit, true)
    }

    /// [`Sorted::of()`], and [`Sorted::of_or_in_place()`] where `in_place`
    /// holds.
    #[allow(clippy::too_many_arguments)]
    fn with(
        groups: usize,
        g: &[u32],
        key: &[u64],
        keep: impl Fn(usize) -> bool,
        threads: usize,
        part: &'static str,
        admit: impl Fn(u64) -> Result<(), MemoryRefusal>,
        in_place: bool,
    ) -> Result<(Sorted, Option<SortedInPlace>), MemoryRefusal> {
        let mut offsets = try_vec(groups + 1, 0u32, part)?;
        for (r, &gr) in g.iter().enumerate() {
            if gr != NONE && keep(r) {
                offsets[gr as usize + 1] += 1;
            }
        }
        for i in 0..groups {
            offsets[i + 1] += offsets[i];
        }
        let total = offsets[groups] as usize;
        let mut next = try_with_capacity(groups + 1, part)?;
        next.extend_from_slice(&offsets);
        let mut rows = try_vec(total, 0u32, part)?;
        for (r, &gr) in g.iter().enumerate() {
            if gr != NONE && keep(r) {
                rows[next[gr as usize] as usize] = r as u32;
                next[gr as usize] += 1;
            }
        }
        drop(next);
        // Each large group and whether it is out of order, read on the
        // call's threads; the sorts of those out of order, the largest
        // `threads` of them, admit before the ranges sort.
        let mut large: Vec<(usize, bool)> = (0..groups)
            .filter(|&gr| offsets[gr + 1] - offsets[gr] >= LARGE_GROUP as u32)
            .map(|gr| (gr, false))
            .collect();
        let (rows_ref, offsets_ref) = (&rows, &offsets);
        over_parts(&mut large, threads, |_, part, _| {
            for (gr, out) in part.iter_mut() {
                let at = &rows_ref[offsets_ref[*gr] as usize..offsets_ref[*gr + 1] as usize];
                *out = !at
                    .windows(2)
                    .all(|w| key[w[0] as usize] <= key[w[1] as usize]);
            }
        });
        // Each large group out of order, its rows, and whether R8's radix
        // sort orders it by its passes over the positions, which need less
        // memory than its moves of pairs.
        let mut sorts: Vec<(usize, u64, bool)> = large
            .iter()
            .filter(|&&(_, out)| out)
            .map(|&(gr, _)| (gr, u64::from(offsets[gr + 1] - offsets[gr]), false))
            .collect();
        // The refusal of `admit`, where the large groups sort in place.
        let mut refused = None;
        if !sorts.is_empty() {
            let admitted = admit(Sorted::large_bytes(&mut sorts, threads)).or_else(|_| {
                over_parts(&mut sorts, threads, |_, part, _| {
                    for (gr, _, passes) in part.iter_mut() {
                        let at =
                            &rows_ref[offsets_ref[*gr] as usize..offsets_ref[*gr + 1] as usize];
                        let first = key[at[0] as usize];
                        let differ = at.iter().fold(0u64, |d, &r| d | (key[r as usize] ^ first));
                        *passes = crate::table::sort::by_passes(at.len(), differ);
                    }
                });
                admit(Sorted::large_bytes(&mut sorts, threads))
            });
            match admitted {
                Ok(()) => {}
                Err(memory) if in_place => refused = Some(memory),
                Err(memory) => return Err(memory),
            }
        }
        let all_in_place = refused.is_some();
        let large = &large;
        let mut keys = try_vec(total, 0u64, part)?;
        let shared = Shared(rows.as_mut_ptr(), keys.as_mut_ptr());
        let shared = &shared;
        let ranges = over_rows(total, threads, |lo, hi, cancel: &AtomicBool| {
            let first = offsets_ref.partition_point(|&o| (o as usize) < lo);
            let last = offsets_ref.partition_point(|&o| (o as usize) < hi);
            let mut range = Range::default();
            for gr in first..last.min(groups) {
                if cancel.load(Ordering::Relaxed) {
                    return Ok(range);
                }
                let (a, b) = (offsets_ref[gr] as usize, offsets_ref[gr + 1] as usize);
                if a == b {
                    continue;
                }
                range.held += 1;
                tick_block();
                // SAFETY: the group `gr` starts in this range, and no other
                // range writes its rows `a..b`.
                let rows = unsafe { std::slice::from_raw_parts_mut(shared.0.add(a), b - a) };
                let large_group = rows.len() >= LARGE_GROUP;
                let out = if large_group {
                    large[large.partition_point(|&(lg, _)| lg < gr)].1
                } else {
                    !rows
                        .windows(2)
                        .all(|w| key[w[0] as usize] <= key[w[1] as usize])
                };
                let mut sort_here = false;
                if out && !large_group {
                    rows.sort_unstable_by_key(|&r| (key[r as usize], r));
                } else if out && all_in_place {
                    sort_here = true;
                } else if out {
                    match sort_large(rows, key, (threads, total), part) {
                        Ok(()) => {}
                        Err(memory) if in_place => {
                            range.failed.get_or_insert(memory);
                            sort_here = true;
                        }
                        Err(memory) => return Err(memory),
                    }
                }
                // SAFETY: as above, for the keys of the rows `a..b`.
                let to = unsafe { std::slice::from_raw_parts_mut(shared.1.add(a), b - a) };
                for (k, &r) in to.iter_mut().zip(rows.iter()) {
                    *k = key[r as usize];
                }
                if sort_here {
                    let start = std::time::Instant::now();
                    sort_in_place(to, rows);
                    range.in_place.2 += start.elapsed();
                    range.in_place.0 += 1;
                    range.in_place.1 += rows.len() as u64;
                }
            }
            Ok(range)
        });
        let (mut held, mut placed) = (0, (0, 0, std::time::Duration::ZERO));
        for range in ranges {
            let range = range?;
            held += range.held;
            placed.0 += range.in_place.0;
            placed.1 += range.in_place.1;
            placed.2 = placed.2.max(range.in_place.2);
            refused = refused.or(range.failed);
        }
        let in_place = refused.map(|refusal| SortedInPlace {
            refusal,
            groups: placed.0,
            rows: placed.1,
            time: placed.2,
        });
        let sorted = Sorted {
            offsets,
            rows,
            keys,
            groups: held,
        };
        Ok((sorted, in_place))
    }

    /// The bytes that [`Sorted::of()`] allocates for `rows` rows of `groups`
    /// groups beside the sorts of its large groups: the offsets of the groups
    /// and their copy, and the rows and their keys.
    pub(super) fn fixed_bytes(groups: u64, rows: u64) -> u64 {
        bytes(groups.saturating_add(1), 8).saturating_add(bytes(rows, 12))
    }

    /// The bytes that the sorts of the large groups `sorts`, each its group,
    /// its rows, and whether R8's radix sort orders it by its passes over the
    /// positions, allocate at most on `threads` threads, which run at once:
    /// the `threads` costliest sorts ([`Sorted::group_bytes()`]), and the
    /// counts that the moves of pairs on several threads share where one
    /// sort moves pairs ([`crate::table::sort::sort_bytes()`] of no rows).
    fn large_bytes(sorts: &mut [(usize, u64, bool)], threads: usize) -> u64 {
        let shared = if sorts.iter().any(|&(_, _, passes)| !passes) {
            crate::table::sort::sort_bytes(0, threads)
        } else {
            0
        };
        sorts.sort_unstable_by_key(|&(gr, rows, passes)| {
            (std::cmp::Reverse(Sorted::group_bytes(rows, passes)), gr)
        });
        sorts
            .iter()
            .take(threads.max(1))
            .fold(shared, |b, &(_, rows, passes)| {
                b.saturating_add(Sorted::group_bytes(rows, passes))
            })
    }

    /// The bytes that the sort of a large group of `rows` rows allocates at
    /// most beside the counts that sorts share ([`Sorted::large_bytes()`]):
    /// its keys, positions, and order ([`sort_large()`]), 16 bytes a row, and
    /// R8's radix sort's vectors: where `passes`, those of its passes over
    /// the positions ([`crate::table::sort::passes_bytes()`]), 4 bytes a row
    /// and the counts of a pass; otherwise its two vectors of pairs, 32 bytes
    /// a row, and the counts of a pass and of a move of the pairs.
    fn group_bytes(rows: u64, passes: bool) -> u64 {
        let radix = if passes {
            crate::table::sort::passes_bytes(rows)
        } else {
            bytes(rows, 32).saturating_add((1 << 18) + (3 << 16))
        };
        bytes(rows, 16).saturating_add(radix)
    }

    /// The count of the numbers of groups, empty groups included.
    fn numbers(&self) -> usize {
        self.offsets.len() - 1
    }

    /// The bounds in `rows` of the group `g`.
    #[inline]
    fn range(&self, g: u32) -> (usize, usize) {
        (
            self.offsets[g as usize] as usize,
            self.offsets[g as usize + 1] as usize,
        )
    }
}

/// The rows of a group of `y` or of `x` at or above which [`Sorted::of()`]
/// orders it by R8's radix sort ([`sort_large()`]).
const LARGE_GROUP: usize = 1 << 16;

/// Orders the rows `rows` of a group of 2^16 rows or more by their keys of
/// `key`, and among equal keys by row, by R8's radix sort over the group's own
/// keys, on its share of `threads` of the `total` rows of all groups. Each
/// vector reserves its memory by `try_reserve_exact()`, and a failure is
/// [`MemoryRefusal::Failed`] of `part`, with `rows` unchanged.
fn sort_large(
    rows: &mut [u32],
    key: &[u64],
    (threads, total): (usize, usize),
    part: &'static str,
) -> Result<(), MemoryRefusal> {
    let mut own = try_with_capacity(rows.len(), part)?;
    own.extend(rows.iter().map(|&r| key[r as usize]));
    let mut at = try_with_capacity(rows.len(), part)?;
    at.extend(0..rows.len() as u32);
    let share = (threads as u64 * rows.len() as u64).div_ceil(total.max(1) as u64);
    crate::table::sort::try_sort_by_keys(&mut at, &own, share as usize, part)?;
    drop(own);
    let mut ordered = try_with_capacity(rows.len(), part)?;
    ordered.extend(at.iter().map(|&p| rows[p as usize]));
    rows.copy_from_slice(&ordered);
    Ok(())
}

/// What one range of [`Sorted::with()`] did: the groups that hold a row, the
/// large groups sorted in place, their rows, and the time of their sorts, and
/// the first failed reservation of a sort of a large group that sorted in
/// place.
#[derive(Default)]
struct Range {
    held: usize,
    in_place: (u64, u64, std::time::Duration),
    failed: Option<MemoryRefusal>,
}

/// Orders the rows `rows` of a group and their keys `keys`, each the key of
/// the row at its place, by key and, among equal keys, by row, in place: a
/// most-significant-digit radix sort of bytes that permutes the pairs within
/// their own slices (the American flag sort; McIlroy, Bostic, and McIlroy,
/// "Engineering radix sort", Computing Systems 6, 1993), with the counts of
/// each pass on the stack, then a sort of the rows of each run of equal keys.
/// It allocates nothing. spec: R8/joins#memory
fn sort_in_place(keys: &mut [u64], rows: &mut [u32]) {
    let Some(&first) = keys.first() else {
        return;
    };
    let differ = keys.iter().fold(0u64, |d, &k| d | (k ^ first));
    if differ != 0 {
        flag_sort(keys, rows, (63 - differ.leading_zeros()) / 8 * 8);
    }
    let mut s = 0;
    while s < keys.len() {
        let mut e = s + 1;
        while e < keys.len() && keys[e] == keys[s] {
            e += 1;
        }
        if e - s > 1 {
            rows[s..e].sort_unstable();
        }
        s = e;
    }
}

/// The pairs at and below which [`flag_sort()`] orders by insertion: 64, of
/// 32, 64, and 128, the one of the least time that
/// `times_of_the_sorts_of_a_large_group` measured (`joins/log/notes.md`,
/// "The review's fixes of J27").
const INSERTION: usize = 64;

/// Orders the pairs of `keys` and `rows` by key, whose bits above `shift + 8`
/// are equal, by the byte at `shift` and then the bytes below it; after each
/// pass over 2^16 pairs or more it calls the host's hook
/// ([`crate::progress::call()`]), as R8's radix sort does after each pass.
fn flag_sort(keys: &mut [u64], rows: &mut [u32], shift: u32) {
    if keys.len() <= INSERTION {
        for i in 1..keys.len() {
            let (k, r) = (keys[i], rows[i]);
            let mut j = i;
            while j > 0 && keys[j - 1] > k {
                keys[j] = keys[j - 1];
                rows[j] = rows[j - 1];
                j -= 1;
            }
            keys[j] = k;
            rows[j] = r;
        }
        return;
    }
    let digit = |k: u64| (k >> shift) as u8 as usize;
    let mut ends = [0usize; 256];
    for &k in keys.iter() {
        ends[digit(k)] += 1;
    }
    // A byte that every key shares moves nothing: the sort goes on at the
    // highest byte below it in which the keys differ, and ends where they are
    // equal.
    if ends.contains(&keys.len()) {
        let first = keys[0];
        let differ = keys.iter().fold(0u64, |d, &k| d | (k ^ first));
        if differ != 0 {
            flag_sort(keys, rows, (63 - differ.leading_zeros()) / 8 * 8);
        }
        return;
    }
    let mut starts = [0usize; 256];
    let mut sum = 0;
    for d in 0..256 {
        starts[d] = sum;
        sum += ends[d];
        ends[d] = sum;
    }
    let mut heads = starts;
    for d in 0..256 {
        while heads[d] < ends[d] {
            let at = heads[d];
            let t = digit(keys[at]);
            if t == d {
                heads[d] += 1;
            } else {
                keys.swap(at, heads[t]);
                rows.swap(at, heads[t]);
                heads[t] += 1;
            }
        }
    }
    if keys.len() >= LARGE_GROUP {
        crate::progress::call();
    }
    if shift > 0 {
        for d in 0..256 {
            let (a, b) = (starts[d], ends[d]);
            if b - a > 1 {
                flag_sort(&mut keys[a..b], &mut rows[a..b], shift - 8);
            }
        }
    }
}

/// The rule of an as-of match.
#[derive(Debug, Clone, Copy)]
pub(super) struct AsOfRule {
    /// Whether it searches forward.
    pub forward: bool,
    /// Whether an equal value matches.
    pub exact: bool,
    /// The greatest distance; `None` for none.
    pub within: Option<Within>,
}

impl AsOfRule {
    /// Whether the key `k` of `y` lies before the place of the value `o`:
    /// below it, or at it where the rule searches backward with an exact match
    /// or forward without one. The keys of a group that lie before `o` are a
    /// prefix of them.
    #[inline]
    fn below(&self, k: u64, o: u64) -> bool {
        k < self.bound(o)
    }

    /// The bound of `o` against which a key lies before it: `k` lies before
    /// `o` where `k` is below the bound ([`AsOfRule::below()`]). `o` lies
    /// below [`NAN_KEY`], so the bound does not overflow.
    #[inline]
    fn bound(&self, o: u64) -> u64 {
        o + u64::from(self.forward != self.exact)
    }

    /// The count of the ordered keys `keys` of a group that lie before the
    /// value `o`, from the count `done` of those that lie before a value at or
    /// below `o`: an exponential search from `done`, where the keys at and
    /// below `done + step / 2` lie before `o` and the key at `done + step`
    /// does not or lies past the end.
    #[inline]
    fn step(&self, keys: &[u64], done: usize, o: u64) -> usize {
        if done >= keys.len() || !self.below(keys[done], o) {
            return done;
        }
        let mut step = 1;
        while done + step < keys.len() && self.below(keys[done + step], o) {
            step *= 2;
        }
        let from = done + step / 2 + 1;
        let to = (done + step).min(keys.len());
        from + keys[from..to].partition_point(|&k| self.below(k, o))
    }

    /// The place of the match of the value `o` in the ordered keys `keys` of
    /// a group, any row of its run, by a binary search of the predicate of
    /// the rule's pair of direction and exactness; `None` for none. A search
    /// of one row at a time against [`AsOfRule::bound()`] in place of the
    /// four predicates takes 1.15 to 1.25 times as long
    /// (`times_of_the_calls_of_a_search`). spec: R8/joins#ordered-joins
    #[inline]
    fn find(&self, keys: &[u64], o: u64) -> Option<usize> {
        let at = match (self.forward, self.exact) {
            (false, true) => keys.partition_point(|&k| k <= o).checked_sub(1),
            (false, false) => keys.partition_point(|&k| k < o).checked_sub(1),
            (true, true) => Some(keys.partition_point(|&k| k < o)).filter(|&p| p < keys.len()),
            (true, false) => Some(keys.partition_point(|&k| k <= o)).filter(|&p| p < keys.len()),
        }?;
        self.near(keys[at], o).then_some(at)
    }

    /// The place of the match of the value `o` in the ordered keys `keys` of
    /// a group, `done` of which lie before it; `None` for none.
    #[inline]
    fn at(&self, keys: &[u64], done: usize, o: u64) -> Option<usize> {
        let at = if self.forward {
            Some(done).filter(|&p| p < keys.len())
        } else {
            done.checked_sub(1)
        };
        at.filter(|&p| self.near(keys[p], o))
    }

    /// Whether the value `k` of `y` is within the distance of the value `o`.
    #[inline]
    fn near(&self, k: u64, o: u64) -> bool {
        match self.within {
            None => true,
            Some(w) if self.forward => w.holds(k, o),
            Some(w) => w.holds(o, k),
        }
    }
}

/// The budgets of an ordered match ([`MATCH`]), each with the need of the
/// match held: `keyed` holds it with the keys of `by` and admits the index of
/// `y` ([`INDEX`]); `grouped` holds it without them, which the match frees
/// once its groups replace them ([`groups()`]), and admits the sorts of `y`
/// and `x` ([`SORT_Y`], [`SORT_X`]) and the lists of an overlap join
/// ([`MATCHES`]). spec: R8/joins#memory
#[derive(Clone, Copy)]
pub(super) struct Budgets<'b, 'f> {
    /// The budget that holds the need of the match with the keys of `by`.
    pub(super) keyed: &'b Budget<'f>,
    /// The budget that holds the need of the match without the keys of `by`.
    pub(super) grouped: &'b Budget<'f>,
}

/// The matches of an as-of join of the rows of `x`, whose ordered keys are
/// `ox`, among the rows of `y`, whose ordered keys are `oy`, with the keys of
/// `by` of each table where it names columns, on at most `threads` threads.
/// A row matches the rows of `y` of its group tied at the value that `rule`
/// finds: a group of [`Matches`] of one key and one ordered value, numbered by
/// its first row. `budgets` hold the need of the match ([`Budgets`]) and
/// admit the index of `y` and the sorts whose bytes follow from the sizes of
/// the groups: those of the large groups of `y` ([`SORT_Y`]), whose refusal,
/// or a refused reservation of one, sorts the groups in place
/// ([`Sorted::of_or_in_place()`]), and the sort of `x` of the sorted merge
/// ([`SORT_X`]), whose refusal, or a refused reservation of it, takes the
/// search. Both give the same matches; the second value states the sorts
/// that memory refused ([`Refused`]). spec: R8/joins#memory
pub(super) fn asof(
    by: Option<(Vec<u64>, Vec<u64>)>,
    ox: &[u64],
    oy: &[u64],
    rule: AsOfRule,
    threads: usize,
    budgets: Budgets<'_, '_>,
) -> Result<(Matches, Refused), JoinRefusal> {
    let (nx, ny) = (ox.len(), oy.len());
    let refused = |memory| match_refusal(memory, nx);
    let (gy, gx, count) =
        groups(by, nx, ny, threads, &|b| budgets.keyed.admit(INDEX, b)).map_err(refused)?;
    let (mut sorted, y) = Sorted::of_or_in_place(
        count,
        &gy,
        oy,
        |r| oy[r] < NAN_KEY,
        threads,
        MATCH,
        |b| budgets.grouped.admit(SORT_Y, b),
    )
    .map_err(refused)?;
    drop(gy);
    let (first, repeated) = runs(&mut sorted, ny).map_err(refused)?;
    let mut hit = try_vec(nx, NONE, MATCH).map_err(refused)?;
    let mut x = None;
    let kernel = match kernel(&gx, ox, ny, &sorted) {
        Kernel::Search => {
            asof_searched::<LANES>(&gx, ox, &sorted, rule, threads, &mut hit);
            Kernel::Search
        }
        Kernel::SearchInOrder => {
            asof_searched_in_order(&gx, ox, &sorted, rule, threads, &mut hit);
            Kernel::SearchInOrder
        }
        Kernel::Merge => {
            match asof_merged(&gx, ox, &sorted, rule, threads, budgets.grouped, &mut hit) {
                Ok(()) => Kernel::Merge,
                Err(memory) => {
                    x = Some(memory);
                    asof_searched::<LANES>(&gx, ox, &sorted, rule, threads, &mut hit);
                    Kernel::Search
                }
            }
        }
        Kernel::MergeInOrder => {
            asof_merged_in_order(&gx, ox, &sorted, rule, threads, &mut hit);
            Kernel::MergeInOrder
        }
    };
    let buckets = match repeated {
        true => Some(Buckets::of(&first).map_err(refused)?),
        false => None,
    };
    let m = Matches {
        first,
        index: match kernel {
            Kernel::Search | Kernel::SearchInOrder => "search",
            Kernel::Merge | Kernel::MergeInOrder => "merge",
        },
        found: Found::Groups { hit, buckets },
    };
    Ok((m, Refused { x, y }))
}

/// The sorts of an as-of match that memory refused ([`asof()`]), each with
/// the path that the match took in its place.
#[derive(Debug, Default)]
pub(super) struct Refused {
    /// The refusal of the sort of `x` of the sorted merge, in whose place the
    /// match searched `y` for each row of `x`.
    pub(super) x: Option<MemoryRefusal>,
    /// The large groups of `y` that sorted in place.
    pub(super) y: Option<SortedInPlace>,
}

/// The refusal `join_memory` of a match of the rows of `nx` rows of `x` that
/// its memory refuses, before it counts the rows of the result.
fn match_refusal(memory: MemoryRefusal, nx: usize) -> JoinRefusal {
    JoinRefusal::Memory {
        memory,
        rows: None,
        x_rows: nx as u64,
    }
}

/// The group of each row of the `ny` rows of `y` with its key and value, the
/// first row of its run in its group of `sorted`, or [`NONE`] for a row of no
/// group; and whether a run holds several rows. Each place of a run in
/// `sorted.rows` takes the run's first row, so that a kernel reads a match in
/// one step.
fn runs(sorted: &mut Sorted, ny: usize) -> Result<(Vec<u32>, bool), MemoryRefusal> {
    let mut first = try_vec(ny, NONE, MATCH)?;
    let mut repeated = false;
    for g in 0..sorted.numbers() {
        let (a, b) = sorted.range(g as u32);
        let mut s = a;
        while s < b {
            let mut e = s + 1;
            while e < b && sorted.keys[e] == sorted.keys[s] {
                e += 1;
            }
            let lead = sorted.rows[s];
            for r in &mut sorted.rows[s..e] {
                first[*r as usize] = lead;
                *r = lead;
            }
            repeated |= e - s > 1;
            s = e;
        }
    }
    Ok((first, repeated))
}

/// The group of `y` that each row of `x` matches, by a binary search of its
/// group of `y` for each row in turn: for an `x` in order ([`in_order()`]),
/// whose consecutive searches read neighboring keys, written into `hit`,
/// which holds [`NONE`] for each row.
fn asof_searched_in_order(
    gx: &[u32],
    ox: &[u64],
    sorted: &Sorted,
    rule: AsOfRule,
    threads: usize,
    hit: &mut [u32],
) {
    over_parts(hit, threads, |lo, part, cancel| {
        for (b, chunk) in part.chunks_mut(BLOCK).enumerate() {
            if cancel.load(Ordering::Relaxed) {
                return;
            }
            tick_block();
            let at = lo + b * BLOCK;
            for (i, h) in (at..).zip(chunk.iter_mut()) {
                let (g, o) = (gx[i], ox[i]);
                if g == NONE || o >= NAN_KEY {
                    continue;
                }
                let (a, e) = sorted.range(g);
                if let Some(p) = rule.find(&sorted.keys[a..e], o) {
                    *h = sorted.rows[a + p];
                }
            }
        }
    });
}

/// The group of `y` that each row of `x` matches, by binary searches of its
/// group of `y`, [`search_lanes()`] of `L` rows at a time, written into
/// `hit`, which holds [`NONE`] for each row.
fn asof_searched<const L: usize>(
    gx: &[u32],
    ox: &[u64],
    sorted: &Sorted,
    rule: AsOfRule,
    threads: usize,
    hit: &mut [u32],
) {
    if sorted.keys.is_empty() {
        return;
    }
    over_parts(hit, threads, |lo, part, cancel| {
        for (b, chunk) in part.chunks_mut(BLOCK).enumerate() {
            if cancel.load(Ordering::Relaxed) {
                return;
            }
            tick_block();
            let at = lo + b * BLOCK;
            for (c, lanes) in chunk.chunks_mut(L).enumerate() {
                search_lanes::<L>(at + c * L, lanes, gx, ox, sorted, rule);
            }
        }
    });
}

/// The matches of the rows of `x` from `from`, one for each element of
/// `hit`, by binary searches of their groups of `y` that advance a step of
/// each in turn: a step halves a lane's span and keeps the upper half where
/// its middle key lies before the value, with no branch on the comparison, so
/// that the reads of the lanes are apart. A lane of a row of no group or no
/// value spans no key and matches none. `sorted.keys` holds a key.
#[inline]
fn search_lanes<const L: usize>(
    from: usize,
    hit: &mut [u32],
    gx: &[u32],
    ox: &[u64],
    sorted: &Sorted,
    rule: AsOfRule,
) {
    let keys = &sorted.keys;
    let mut base = [0usize; L];
    let mut span = [0usize; L];
    let mut bound = [0u64; L];
    let mut widest = 0;
    for (l, i) in (from..from + hit.len()).enumerate() {
        let (g, o) = (gx[i], ox[i]);
        if g == NONE || o >= NAN_KEY {
            continue;
        }
        let (a, e) = sorted.range(g);
        if e > a {
            (base[l], span[l], bound[l]) = (a, e - a, rule.bound(o));
            widest = widest.max(e - a);
        }
    }
    while widest > 1 {
        for l in 0..L {
            let half = span[l] / 2;
            base[l] += half * usize::from(keys[base[l] + half] < bound[l]);
            span[l] -= half;
        }
        widest -= widest / 2;
    }
    for (l, (i, h)) in (from..).zip(hit.iter_mut()).enumerate() {
        if span[l] == 0 {
            continue;
        }
        let (a, e) = sorted.range(gx[i]);
        let done = base[l] - a + usize::from(keys[base[l]] < bound[l]);
        if let Some(p) = rule.at(&keys[a..e], done, ox[i]) {
            *h = sorted.rows[a + p];
        }
    }
}

/// What the check of order reads of the rows of `x` ([`order_of()`]): the
/// rows with a group and a value, the runs of one group among them, the
/// consecutive rows that share a group, those of them whose value falls below
/// that of the row before, and the starts of runs whose group falls below the
/// group of the run before.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
struct OrderReading {
    rows: usize,
    runs: usize,
    pairs: usize,
    falls: usize,
    group_falls: usize,
}

impl OrderReading {
    /// Whether the rows read as in order: at most `1 / ORDER_FALLS` of the
    /// consecutive rows of a group fall, and the runs of one group hold
    /// `least` rows or more on average or follow in the order of their
    /// groups. An `x` sorted by group and value reads as in order with runs
    /// of any length.
    fn in_order(&self, least: usize) -> bool {
        self.rows > 0
            && self.falls.saturating_mul(ORDER_FALLS) <= self.pairs
            && (self.runs.saturating_mul(least) <= self.rows || self.sorted())
    }

    /// Whether the runs of one group follow in the order of their groups.
    fn sorted(&self) -> bool {
        self.group_falls == 0
    }

    /// The rows of a run of one group on average, as the windows read them.
    #[cfg(test)]
    fn run_rows(&self) -> f64 {
        self.rows as f64 / self.runs.max(1) as f64
    }
}

/// The reading of order of the rows of `x` of the groups `gx` and the ordered
/// values `ox`, from [`ORDER_WINDOWS`] windows of [`ORDER_WINDOW`] rows spread
/// over `x`, or from every row of a smaller `x`. A run that a window's edge
/// cuts counts as a run of the window, so that runs longer than a window read
/// as runs of at most [`ORDER_WINDOW`] rows.
fn order_of(gx: &[u32], ox: &[u64]) -> OrderReading {
    let n = gx.len();
    let read = ORDER_WINDOW * ORDER_WINDOWS;
    let windows = if n <= read { 1 } else { ORDER_WINDOWS };
    let mut r = OrderReading::default();
    for w in 0..windows {
        let (lo, hi) = if n <= read {
            (0, n)
        } else {
            let lo = ((n - ORDER_WINDOW) as u64 * w as u64 / (ORDER_WINDOWS as u64 - 1)) as usize;
            (lo, lo + ORDER_WINDOW)
        };
        let mut last = (NONE, 0u64);
        for (&g, &o) in gx[lo..hi].iter().zip(&ox[lo..hi]) {
            if g == NONE || o >= NAN_KEY {
                continue;
            }
            if g == last.0 {
                r.pairs += 1;
                r.falls += usize::from(o < last.1);
            } else {
                r.runs += 1;
                r.group_falls += usize::from(last.0 != NONE && g < last.0);
            }
            last = (g, o);
            r.rows += 1;
        }
    }
    r
}

/// Whether the rows of `x` of the groups `gx` and the ordered values `ox` read
/// as in order ([`order_of()`]): at most `1 / ORDER_FALLS` of the consecutive
/// rows of a group fall, and the runs of one group hold [`ORDER_RUN`] rows or
/// more on average or follow in the order of their groups, whose numbers
/// follow the first rows of `y`. A table sorted by group and ordered value,
/// with any rows a group, or whose groups lie in long runs in any order of
/// the groups, reads as in order; a table whose runs of one group are short
/// and in another order of the groups reads as one in random order, for which
/// the searches of [`LANES`] rows and the sorted merge take less time.
/// The windows predict the cost of [`asof_merged_in_order()`] and
/// [`asof_searched_in_order()`], which are correct for any order.
fn in_order(gx: &[u32], ox: &[u64]) -> bool {
    order_of(gx, ox).in_order(ORDER_RUN)
}

/// The group of `y` that each row of `x` matches, by a merge of the rows of
/// `x` sorted by group and ordered value ([`Sorted::of()`] on the groups of
/// `y`) with each group of `y`: each range's first row of a group starts with
/// a search, and each next row steps from there ([`AsOfRule::step()`]).
fn asof_merged(
    gx: &[u32],
    ox: &[u64],
    sorted: &Sorted,
    rule: AsOfRule,
    threads: usize,
    budget: &Budget<'_>,
    hit: &mut [u32],
) -> Result<(), MemoryRefusal> {
    // The sort's bytes beside those of its large groups, admitted before the
    // offsets allocate, and with them where `x` holds a large group.
    let (groups, nx) = (sorted.numbers() as u64, gx.len() as u64);
    let fixed = Sorted::fixed_bytes(groups, nx);
    budget.admit(SORT_X, fixed)?;
    let xs = Sorted::of(
        sorted.numbers(),
        gx,
        ox,
        |r| ox[r] < NAN_KEY,
        threads,
        SORT_X,
        |large| budget.admit(SORT_X, fixed.saturating_add(large)),
    )?;
    /// The matches, which the ranges share.
    struct Out(*mut u32);
    // SAFETY: each range writes the rows of `x` of its own places of `xs`,
    // each row at one place.
    unsafe impl Sync for Out {}
    let out = Out(hit.as_mut_ptr());
    let out = &out;
    let xs = &xs;
    over_rows(xs.rows.len(), threads, |lo, hi, cancel| {
        // The end of the places of the group of the last row of `x`, the
        // bounds of its group of `y`, and the count of their keys that lie
        // before the last value.
        let (mut end, mut a, mut e, mut done) = (lo, 0, 0, 0);
        for j in lo..hi {
            if (j - lo) % BLOCK == 0 {
                if cancel.load(Ordering::Relaxed) {
                    return;
                }
                tick_block();
            }
            let o = xs.keys[j];
            if j >= end {
                let g = xs.offsets.partition_point(|&s| s as usize <= j) - 1;
                end = xs.offsets[g + 1] as usize;
                (a, e) = sorted.range(g as u32);
                done = sorted.keys[a..e].partition_point(|&k| rule.below(k, o));
            } else {
                done = rule.step(&sorted.keys[a..e], done, o);
            }
            if let Some(p) = rule.at(&sorted.keys[a..e], done, o) {
                // SAFETY: `xs.rows[j]` is a row of `x`, which this range alone
                // writes.
                unsafe { *out.0.add(xs.rows[j] as usize) = sorted.rows[a + p] };
            }
        }
    });
    Ok(())
}

/// The group of `y` that each row of `x` matches, by a merge of the rows of
/// `x` as they are with each group of `y`: a row of another group than the
/// row before, or of a value below it, starts with a search, and another row
/// steps from the last ([`AsOfRule::step()`]). Correct for any order of `x`,
/// and a merge where `x` is in order ([`in_order()`]). The matches are
/// written into `hit`, which holds [`NONE`] for each row.
fn asof_merged_in_order(
    gx: &[u32],
    ox: &[u64],
    sorted: &Sorted,
    rule: AsOfRule,
    threads: usize,
    hit: &mut [u32],
) {
    over_parts(hit, threads, |lo, part, cancel| {
        // The group of the last row, its value, the bounds of its group of
        // `y`, and the count of their keys that lie before the value.
        let (mut group, mut last, mut a, mut e, mut done) = (NONE, 0u64, 0, 0, 0);
        for (b, chunk) in part.chunks_mut(BLOCK).enumerate() {
            if cancel.load(Ordering::Relaxed) {
                return;
            }
            tick_block();
            for (i, h) in (lo + b * BLOCK..).zip(chunk.iter_mut()) {
                let (g, o) = (gx[i], ox[i]);
                if g == NONE || o >= NAN_KEY {
                    continue;
                }
                if g != group || o < last {
                    if g != group {
                        group = g;
                        (a, e) = sorted.range(g);
                    }
                    done = sorted.keys[a..e].partition_point(|&k| rule.below(k, o));
                } else {
                    done = rule.step(&sorted.keys[a..e], done, o);
                }
                last = o;
                if let Some(p) = rule.at(&sorted.keys[a..e], done, o) {
                    *h = sorted.rows[a + p];
                }
            }
        }
    });
}

/// The interval of `start` and `end` with the ends that `bounds` excludes
/// taken out, as inclusive keys: consecutive values have consecutive keys;
/// `None` for an interval that holds no value.
#[inline]
fn inclusive(start: u64, end: u64, bounds: Bounds) -> Option<(u64, u64)> {
    let s = if bounds.start_in() { start } else { start + 1 };
    let e = if bounds.end_in() {
        end
    } else {
        end.checked_sub(1)?
    };
    (s <= e).then_some((s, e))
}

/// The matches of an overlap join of the points of `x`, whose keys are `px`,
/// in the intervals of `y`, whose keys are `sy` and `ey`, with the keys of `by`
/// of each table where it names columns, on at most `threads` threads. An
/// interval of a missing or `NaN` endpoint, or that holds no value under
/// `bounds`, matches none; the caller refuses an inverted one. The large
/// groups of `y`, by start, sort in place where memory refuses their copies
/// ([`Sorted::of_or_in_place()`]), which the second value states.
/// spec: R8/joins#memory
pub(super) fn points_in_intervals(
    by: Option<(Vec<u64>, Vec<u64>)>,
    px: &[u64],
    (sy, ey): (&[u64], &[u64]),
    bounds: Bounds,
    threads: usize,
    budgets: Budgets<'_, '_>,
) -> Result<(Matches, Option<SortedInPlace>), JoinRefusal> {
    let (nx, ny) = (px.len(), sy.len());
    let refused = |memory| match_refusal(memory, nx);
    let (gy, gx, count) =
        groups(by, nx, ny, threads, &|b| budgets.keyed.admit(INDEX, b)).map_err(refused)?;
    let ends: Vec<Option<(u64, u64)>> = try_collect(
        sy.iter().zip(ey).map(|(&s, &e)| {
            (s < NAN_KEY && e < NAN_KEY)
                .then(|| inclusive(s, e, bounds))
                .flatten()
        }),
        MATCH,
    )
    .map_err(refused)?;
    let starts: Vec<u64> =
        try_collect(ends.iter().map(|v| v.map_or(u64::MAX, |(s, _)| s)), MATCH).map_err(refused)?;
    let (sorted, in_place) = Sorted::of_or_in_place(
        count,
        &gy,
        &starts,
        |r| ends[r].is_some(),
        threads,
        MATCH,
        |b| budgets.grouped.admit(SORT_Y, b),
    )
    .map_err(refused)?;
    drop(starts);
    let first: Vec<u32> = try_collect(
        (0..ny as u32).map(|r| {
            if gy[r as usize] != NONE && ends[r as usize].is_some() {
                r
            } else {
                NONE
            }
        }),
        MATCH,
    )
    .map_err(refused)?;
    drop(gy);
    // The end of each interval in the order of `rows`, and the greatest end
    // of each node's subtree.
    let end: Vec<u64> = try_collect(
        sorted
            .rows
            .iter()
            .map(|&r| ends[r as usize].map_or(0, |(_, e)| e)),
        MATCH,
    )
    .map_err(refused)?;
    drop(ends);
    let mut max = try_with_capacity(end.len(), MATCH).map_err(refused)?;
    max.extend_from_slice(&end);
    for g in 0..sorted.numbers() {
        let (a, b) = sorted.range(g as u32);
        if b > a {
            augment(&end[a..b], &mut max[a..b]);
        }
    }
    let tree = Tree {
        sorted: &sorted,
        end: &end,
        max: &max,
    };
    let lists = lists(
        nx,
        threads,
        budgets.grouped,
        |i| {
            let (g, p) = (gx[i], px[i]);
            if g == NONE || p >= NAN_KEY {
                return 0;
            }
            let mut n = 0u32;
            tree.search(g, p, |_| n += 1);
            n
        },
        |i, out| {
            let (g, p) = (gx[i], px[i]);
            if g == NONE || p >= NAN_KEY {
                return;
            }
            let mut k = 0;
            tree.search(g, p, |r| {
                out[k] = r;
                k += 1;
            });
            out.sort_unstable();
        },
    )?;
    let m = Matches {
        first,
        index: "interval tree",
        found: Found::Lists(lists),
    };
    Ok((m, in_place))
}

/// The intervals of `y` of each group, sorted by start, as an implicit
/// augmented interval tree.
struct Tree<'t> {
    /// The rows of `y` by group, sorted by the start of their intervals, and
    /// the starts.
    sorted: &'t Sorted,
    /// The end of each interval, in the order of `sorted.rows`.
    end: &'t [u64],
    /// The greatest end of the subtree of each node ([`augment()`]).
    max: &'t [u64],
}

impl Tree<'_> {
    /// `found` of each row of `y` of the group `g` whose interval holds the
    /// point `p`, in the order of their starts: a search of the implicit tree
    /// from its root, which skips a left subtree whose greatest end is below
    /// `p` and the nodes whose start is above it, and reads a subtree of 15
    /// nodes or fewer in order.
    fn search(&self, g: u32, p: u64, mut found: impl FnMut(u32)) {
        let (a, b) = self.sorted.range(g);
        let n = b - a;
        if n == 0 {
            return;
        }
        let (start, end, max, rows) = (
            &self.sorted.keys[a..b],
            &self.end[a..b],
            &self.max[a..b],
            &self.sorted.rows[a..b],
        );
        let root = (usize::BITS - 1 - n.leading_zeros()) as usize;
        // A node, its level, and whether its left subtree is searched.
        let mut stack = [(0usize, 0usize, false); 64];
        stack[0] = ((1 << root) - 1, root, false);
        let mut t = 1;
        while t > 0 {
            t -= 1;
            let (x, k, left_done) = stack[t];
            if k <= 3 {
                let i0 = x >> k << k;
                let i1 = (i0 + (1 << (k + 1)) - 1).min(n);
                for i in i0..i1 {
                    if start[i] > p {
                        break;
                    }
                    if p <= end[i] {
                        found(rows[i]);
                    }
                }
            } else if !left_done {
                let y = x - (1 << (k - 1));
                stack[t] = (x, k, true);
                t += 1;
                if y >= n || max[y] >= p {
                    stack[t] = (y, k - 1, false);
                    t += 1;
                }
            } else if x < n && start[x] <= p {
                if p <= end[x] {
                    found(rows[x]);
                }
                stack[t] = (x + (1 << (k - 1)), k - 1, false);
                t += 1;
            }
        }
    }
}

/// The greatest end of the subtree of each node of the implicit tree of the
/// intervals of one group, sorted by start, whose ends are `end`, written into
/// `max`, which holds `end`: the leaves at the even places, and the nodes of
/// level `k` at the places `2^k - 1` apart by `2^(k + 1)`. A node past the
/// last place takes the greatest end of the rightmost node below it
/// (cgranges' `cr_index_core()`).
fn augment(end: &[u64], max: &mut [u64]) {
    let n = end.len();
    let mut last_i = (n - 1) & !1;
    let mut last = max[last_i];
    let mut k = 1;
    while 1usize << k <= n {
        let x = 1usize << (k - 1);
        let (i0, step) = ((x << 1) - 1, x << 2);
        let mut i = i0;
        while i < n {
            let el = max[i - x];
            let er = if i + x < n { max[i + x] } else { last };
            max[i] = end[i].max(el).max(er);
            i += step;
        }
        last_i = if (last_i >> k) & 1 == 1 {
            last_i - x
        } else {
            last_i + x
        };
        if last_i < n && max[last_i] > last {
            last = max[last_i];
        }
        k += 1;
    }
}

/// The matches of an overlap join of the intervals of `x`, whose keys are
/// `sx` and `ex`, holding the points of `y`, whose keys are `py`, with the
/// keys of `by` of each table where it names columns, on at most `threads`
/// threads. An interval of a missing or `NaN` endpoint, or that holds no value
/// under `bounds`, matches none; the caller refuses an inverted one. The large
/// groups of `y`, by point, sort in place where memory refuses their copies
/// ([`Sorted::of_or_in_place()`]), which the second value states.
/// spec: R8/joins#memory
pub(super) fn intervals_holding_points(
    by: Option<(Vec<u64>, Vec<u64>)>,
    (sx, ex): (&[u64], &[u64]),
    py: &[u64],
    bounds: Bounds,
    threads: usize,
    budgets: Budgets<'_, '_>,
) -> Result<(Matches, Option<SortedInPlace>), JoinRefusal> {
    let (nx, ny) = (sx.len(), py.len());
    let refused = |memory| match_refusal(memory, nx);
    let (gy, gx, count) =
        groups(by, nx, ny, threads, &|b| budgets.keyed.admit(INDEX, b)).map_err(refused)?;
    let (sorted, in_place) = Sorted::of_or_in_place(
        count,
        &gy,
        py,
        |r| py[r] < NAN_KEY,
        threads,
        MATCH,
        |b| budgets.grouped.admit(SORT_Y, b),
    )
    .map_err(refused)?;
    let first: Vec<u32> = try_collect(
        (0..ny as u32).map(|r| {
            if gy[r as usize] != NONE && py[r as usize] < NAN_KEY {
                r
            } else {
                NONE
            }
        }),
        MATCH,
    )
    .map_err(refused)?;
    drop(gy);
    // The places in the sorted points of the group of the row `i` of `x`
    // between the ends of its interval.
    let span = |i: usize| -> Option<(usize, usize)> {
        let g = gx[i];
        if g == NONE || sx[i] >= NAN_KEY || ex[i] >= NAN_KEY {
            return None;
        }
        let (s, e) = inclusive(sx[i], ex[i], bounds)?;
        let (a, b) = sorted.range(g);
        let keys = &sorted.keys[a..b];
        let lo = keys.partition_point(|&k| k < s);
        let hi = keys.partition_point(|&k| k <= e);
        (hi > lo).then_some((a + lo, a + hi))
    };
    let lists = lists(
        nx,
        threads,
        budgets.grouped,
        |i| span(i).map_or(0, |(lo, hi)| (hi - lo) as u32),
        |i, out| {
            if let Some((lo, hi)) = span(i) {
                out.copy_from_slice(&sorted.rows[lo..hi]);
                out.sort_unstable();
            }
        },
    )?;
    let m = Matches {
        first,
        index: "sorted points",
        found: Found::Lists(lists),
    };
    Ok((m, in_place))
}

/// The lists of the rows of `y` of the `nx` rows of `x`: `count` of each row
/// of `x`, then `fill` of each, which writes its rows into a slice of its
/// count, on at most `threads` threads. A total above [`MAX_ROWS`] is the
/// refusal `join_rows`; the rows of the lists, whose bytes follow from their
/// total, are admitted within `budget` as [`MATCHES`], and a refused
/// admission or allocation is the refusal `join_memory`.
fn lists(
    nx: usize,
    threads: usize,
    budget: &Budget<'_>,
    count: impl Fn(usize) -> u32 + Sync,
    fill: impl Fn(usize, &mut [u32]) + Sync,
) -> Result<Buckets, JoinRefusal> {
    let mut offsets: Vec<u32> =
        try_zeros(nx + 1, MATCH).map_err(|memory| match_refusal(memory, nx))?;
    over_parts(&mut offsets[1..], threads, |lo, part, cancel| {
        for (b, chunk) in part.chunks_mut(BLOCK).enumerate() {
            if cancel.load(Ordering::Relaxed) {
                return;
            }
            tick_block();
            let at = lo + b * BLOCK;
            for (i, c) in (at..).zip(chunk.iter_mut()) {
                *c = count(i);
            }
        }
    });
    let mut total = 0u64;
    for o in offsets.iter_mut().skip(1) {
        total += u64::from(*o);
        if total > MAX_ROWS {
            return Err(JoinRefusal::Rows {
                rows: total,
                table: None,
            });
        }
        *o = total as u32;
    }
    let refused = |memory| JoinRefusal::Memory {
        memory,
        rows: Some(total),
        x_rows: nx as u64,
    };
    budget.admit(MATCHES, bytes(total, 4)).map_err(refused)?;
    let mut rows = try_vec(total as usize, 0u32, MATCHES).map_err(refused)?;
    /// The rows of the lists, which the ranges share.
    struct Out(*mut u32);
    // SAFETY: each range writes the lists of its own rows of `x`, which do not
    // overlap.
    unsafe impl Sync for Out {}
    let out = Out(rows.as_mut_ptr());
    let out = &out;
    let offsets_ref = &offsets;
    over_rows(nx, threads, |lo, hi, cancel| {
        for start in (lo..hi).step_by(BLOCK) {
            if cancel.load(Ordering::Relaxed) {
                return;
            }
            tick_block();
            for i in start..(start + BLOCK).min(hi) {
                let (a, b) = (offsets_ref[i] as usize, offsets_ref[i + 1] as usize);
                if b > a {
                    // SAFETY: the list of the row `i` is `a..b`, within the
                    // rows, and no other range writes it.
                    fill(i, unsafe {
                        std::slice::from_raw_parts_mut(out.0.add(a), b - a)
                    });
                }
            }
        }
    });
    Ok(Buckets::of_lists(offsets, rows))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::table::keys::{MISSING_KEY, integer_key};

    fn k(v: i64) -> u64 {
        integer_key(v)
    }

    fn rows(m: &Matches) -> Vec<Vec<u32>> {
        (0..m.rows()).map(|i| m.rows_of(i).to_vec()).collect()
    }

    /// The as-of matches of a plain search, for comparison.
    fn searched(gx: &[u64], ox: &[u64], gy: &[u64], oy: &[u64], rule: AsOfRule) -> Vec<Vec<u32>> {
        (0..gx.len())
            .map(|i| {
                let o = ox[i];
                let candidates: Vec<usize> = (0..gy.len())
                    .filter(|&j| {
                        gy[j] == gx[i]
                            && gx[i] != MISSING_KEY
                            && oy[j] < NAN_KEY
                            && o < NAN_KEY
                            && match (rule.forward, rule.exact) {
                                (false, true) => oy[j] <= o,
                                (false, false) => oy[j] < o,
                                (true, true) => oy[j] >= o,
                                (true, false) => oy[j] > o,
                            }
                    })
                    .collect();
                let best = if rule.forward {
                    candidates.iter().map(|&j| oy[j]).min()
                } else {
                    candidates.iter().map(|&j| oy[j]).max()
                };
                match best {
                    Some(v) if rule.near(v, o) => candidates
                        .into_iter()
                        .filter(|&j| oy[j] == v)
                        .map(|j| j as u32)
                        .collect(),
                    _ => Vec::new(),
                }
            })
            .collect()
    }

    #[test]
    fn an_asof_match_takes_every_row_tied_at_the_value_in_the_order_of_y() {
        // Two patients; `y` out of order, with a tie at 5 for patient 1.
        let gy = [k(1), k(1), k(2), k(1), k(1), MISSING_KEY];
        let oy = [k(5), k(1), k(3), k(5), NAN_KEY, k(0)];
        let gx = [k(1), k(1), k(2), k(1), k(3), k(1)];
        let ox = [k(6), k(5), k(2), k(0), k(9), MISSING_KEY];
        let back = AsOfRule {
            forward: false,
            exact: true,
            within: None,
        };
        let m = asof(
            Some((gx.to_vec(), gy.to_vec())),
            &ox,
            &oy,
            back,
            1,
            both(&unlimited()),
        )
        .unwrap()
        .0;
        assert_eq!(
            rows(&m),
            [vec![0, 3], vec![0, 3], vec![], vec![], vec![], vec![]]
        );
        assert_eq!(m.first, [0, 1, 2, 0, NONE, NONE]);
        let strict = AsOfRule {
            exact: false,
            ..back
        };
        let m = asof(
            Some((gx.to_vec(), gy.to_vec())),
            &ox,
            &oy,
            strict,
            1,
            both(&unlimited()),
        )
        .unwrap()
        .0;
        assert_eq!(rows(&m)[1], [1]);
        let ahead = AsOfRule {
            forward: true,
            ..back
        };
        let m = asof(
            Some((gx.to_vec(), gy.to_vec())),
            &ox,
            &oy,
            ahead,
            1,
            both(&unlimited()),
        )
        .unwrap()
        .0;
        assert_eq!(rows(&m)[..4], [vec![], vec![0, 3], vec![2], vec![1]]);
        let near = AsOfRule {
            within: Some(Within::Keys(1)),
            ..back
        };
        let m = asof(
            Some((gx.to_vec(), gy.to_vec())),
            &ox,
            &oy,
            near,
            1,
            both(&unlimited()),
        )
        .unwrap()
        .0;
        assert_eq!(rows(&m)[..2], [vec![0, 3], vec![0, 3]]);
        let m = asof(
            Some((vec![k(1)], gy.to_vec())),
            &[k(7)],
            &oy,
            near,
            1,
            both(&unlimited()),
        )
        .unwrap()
        .0;
        assert_eq!(rows(&m), [Vec::<u32>::new()]);
        // Without `by`, every row is of one group.
        let m = asof(None, &[k(4)], &oy, back, 1, both(&unlimited()))
            .unwrap()
            .0;
        assert_eq!(rows(&m), [vec![2]]);
    }

    /// The index of `y` of an as-of join, with each run's first row in its
    /// places, and the groups of `x`.
    fn index_of(
        gx: &[u64],
        gy: &[u64],
        oy: &[u64],
        threads: usize,
    ) -> (Sorted, Vec<u32>, Vec<u32>) {
        let (gyi, gxi, count) = groups(
            Some((gx.to_vec(), gy.to_vec())),
            gx.len(),
            gy.len(),
            threads,
            &|_| Ok(()),
        )
        .unwrap();
        let mut sorted = Sorted::of(
            count,
            &gyi,
            oy,
            |r| oy[r] < NAN_KEY,
            threads,
            MATCH,
            |_| Ok(()),
        )
        .unwrap();
        let (first, _) = runs(&mut sorted, gy.len()).unwrap();
        (sorted, gxi, first)
    }

    /// The matches of a search of each row of `x` by the standard library's
    /// `partition_point()`, for comparison.
    fn plain(gx: &[u32], ox: &[u64], sorted: &Sorted, rule: AsOfRule) -> Vec<u32> {
        (0..gx.len())
            .map(|i| {
                let (g, o) = (gx[i], ox[i]);
                if g == NONE || o >= NAN_KEY {
                    return NONE;
                }
                let (a, e) = sorted.range(g);
                let keys = &sorted.keys[a..e];
                let done = keys.partition_point(|&k| rule.below(k, o));
                rule.at(keys, done, o).map_or(NONE, |p| sorted.rows[a + p])
            })
            .collect()
    }

    /// The matches of every kernel of `x` against the index of `y`, each
    /// asserted equal to those of [`plain()`], on `threads` threads.
    fn every_kernel(gx: &[u32], ox: &[u64], sorted: &Sorted, rule: AsOfRule, threads: usize) {
        let want = plain(gx, ox, sorted, rule);
        type Fill<'k> = &'k dyn Fn(&mut [u32]);
        let found = |f: Fill<'_>| {
            let mut hit = vec![NONE; gx.len()];
            f(&mut hit);
            hit
        };
        let kernels: [(&str, Fill<'_>); 6] = [
            ("lanes", &|h| {
                asof_searched::<LANES>(gx, ox, sorted, rule, threads, h)
            }),
            ("one lane", &|h| {
                asof_searched::<1>(gx, ox, sorted, rule, threads, h)
            }),
            ("three lanes", &|h| {
                asof_searched::<3>(gx, ox, sorted, rule, threads, h)
            }),
            ("in order", &|h| {
                asof_searched_in_order(gx, ox, sorted, rule, threads, h)
            }),
            ("merge", &|h| {
                asof_merged(gx, ox, sorted, rule, threads, &unlimited(), h).unwrap()
            }),
            ("merge as is", &|h| {
                asof_merged_in_order(gx, ox, sorted, rule, threads, h)
            }),
        ];
        for (name, kernel) in kernels {
            assert_eq!(found(kernel), want, "{name} {rule:?}");
        }
    }

    /// A budget of no limit.
    fn unlimited() -> Budget<'static> {
        Budget::new("", crate::memory::MemoryLimit::Unlimited)
    }

    /// The budgets of an ordered match that both admit within `b`.
    fn both<'b>(b: &'b Budget<'static>) -> Budgets<'b, 'static> {
        Budgets {
            keyed: b,
            grouped: b,
        }
    }

    #[test]
    fn the_sorted_merge_runs_without_the_keys_of_by() {
        // 2^20 rows of `x` at random and 2^21 of `y` in 4,096 groups of 512
        // rows, each of its own ordered value: sizes that call for the merge.
        // The match frees the keys of `by`, 8 bytes a row of each table, once
        // it numbers the groups, so that at the merge it holds 8 bytes a row
        // of `y` beyond them (the rows and keys of `y` by group and the first
        // row of each run, 16, less its keys) and 12 a row of `x` (the sort
        // of `x`, 12, and its groups and matches, 8, less its keys), with
        // the offsets of the groups; the keys held as well would add 8 bytes
        // a row of each table.
        let mut s = 0x9e37_79b9_7f4a_7c15u64;
        let mut next = || {
            s ^= s << 13;
            s ^= s >> 7;
            s ^= s << 17;
            s
        };
        let (nx, ny) = (1usize << 20, MERGE_Y_ROWS);
        let ky: Vec<u64> = (0..ny).map(|r| k((r % 4096) as i64)).collect();
        let oy: Vec<u64> = (0..ny).map(|r| k(r as i64)).collect();
        let kx: Vec<u64> = (0..nx).map(|_| k((next() % 4096) as i64)).collect();
        let ox: Vec<u64> = (0..nx).map(|_| k((next() % (ny as u64)) as i64)).collect();
        let rule = AsOfRule {
            forward: false,
            exact: true,
            within: None,
        };
        let ((m, refused), peak) = crate::peak::peak_of(|| {
            asof(Some((kx, ky)), &ox, &oy, rule, 1, both(&unlimited())).unwrap()
        });
        assert_eq!(
            (m.index, refused.x, refused.y.is_none()),
            ("merge", None, true)
        );
        let held = bytes(ny as u64, 8) + bytes(nx as u64, 12);
        assert!(
            peak <= held + (1 << 20),
            "peak {peak} B, the merge's {held} B without the keys of `by`"
        );
    }

    /// The keys of `by` and the ordered keys of 2^20 rows of `x` at random
    /// and of 2^21 of `y` in 4,096 groups of 512 rows: sizes that call for
    /// the sorted merge.
    fn merge_sized() -> (Vec<u64>, Vec<u64>, Vec<u64>, Vec<u64>) {
        let mut s = 0x9e37_79b9_7f4a_7c15u64;
        let mut next = || {
            s ^= s << 13;
            s ^= s >> 7;
            s ^= s << 17;
            s
        };
        let (n, ny) = (1 << 20, MERGE_Y_ROWS);
        let ky: Vec<u64> = (0..ny).map(|r| k((r % 4096) as i64)).collect();
        let oy: Vec<u64> = (0..ny).map(|_| k((next() % 1_000_000) as i64)).collect();
        let kx: Vec<u64> = (0..n).map(|_| k((next() % 4096) as i64)).collect();
        let ox: Vec<u64> = (0..n).map(|_| k((next() % 1_000_000) as i64)).collect();
        (kx, ky, ox, oy)
    }

    /// The rule of a backward as-of match with exact matches and no
    /// distance.
    const BACKWARD: AsOfRule = AsOfRule {
        forward: false,
        exact: true,
        within: None,
    };

    #[test]
    fn a_sort_of_x_that_the_budget_refuses_takes_the_search_and_states_the_refusal() {
        use crate::memory::MemoryLimit;
        // A limit of 10 MiB admits the index of `y`, 8 MiB, and refuses the
        // sort of `x`, 12 MiB.
        let (kx, ky, ox, oy) = merge_sized();
        let n = kx.len();
        let rule = BACKWARD;
        let run = |limit| {
            asof(
                Some((kx.to_vec(), ky.to_vec())),
                &ox,
                &oy,
                rule,
                1,
                both(&Budget::new("", limit)),
            )
            .unwrap()
        };
        let (merged, none) = run(MemoryLimit::Unlimited);
        assert_eq!((merged.index, none.x), ("merge", None));
        let (searched, refused) = run(MemoryLimit::Bytes(10 << 20));
        assert_eq!((searched.index, refused.y.is_none()), ("search", true));
        match refused.x {
            Some(MemoryRefusal::Over { need, .. }) => {
                assert_eq!(
                    need.fixed_parts(),
                    [(SORT_X, crate::memory::bytes(4097, 8) + bytes(n as u64, 12))]
                );
            }
            other => panic!("{other:?}"),
        }
        assert_eq!(rows(&searched), rows(&merged));
    }

    #[test]
    fn the_sorts_of_large_groups_admit_those_out_of_order_the_largest_first() {
        use std::cell::Cell;
        // Four large groups: one in order, and three out of order of 2^17,
        // 2^16, and 2^18 rows. On 2 threads, at most the two largest of
        // those sort at once.
        let sizes = [1usize << 17, 1 << 17, 1 << 16, 1 << 18];
        let (mut g, mut key) = (Vec::new(), Vec::new());
        for (gr, &n) in sizes.iter().enumerate() {
            for i in 0..n {
                g.push(gr as u32);
                key.push(if gr == 0 { i } else { n - i } as u64);
            }
        }
        let asked = Cell::new(None);
        let sorted = Sorted::of(
            4,
            &g,
            &key,
            |_| true,
            2,
            MATCH,
            |b| {
                asked.set(Some(b));
                Ok(())
            },
        )
        .unwrap();
        let two = Sorted::large_bytes(&mut [(3, 1 << 18, false), (1, 1 << 17, false)], 2);
        assert_eq!(asked.get(), Some(two));
        let three = [
            (3, 1 << 18, false),
            (1, 1 << 17, false),
            (2, 1 << 16, false),
        ];
        assert_eq!(Sorted::large_bytes(&mut three.clone(), 2), two);
        assert!(two < Sorted::large_bytes(&mut three.clone(), 3));
        for gr in 0..4 {
            let at = sorted.offsets[gr] as usize..sorted.offsets[gr + 1] as usize;
            assert!(sorted.keys[at].windows(2).all(|w| w[0] <= w[1]));
        }
        // A large group in order admits nothing.
        let n = sizes[0];
        let asked = Cell::new(None);
        Sorted::of(
            1,
            &g[..n],
            &key[..n],
            |_| true,
            2,
            MATCH,
            |b| {
                asked.set(Some(b));
                Ok(())
            },
        )
        .unwrap();
        assert_eq!(asked.get(), None);
    }

    #[test]
    fn a_refused_charge_of_pairs_charges_each_sort_by_its_own_radix_path() {
        use std::cell::RefCell;
        // Two large groups out of order of 2^17 and 2^16 rows, whose keys
        // differ in two digits of 16 bits (`narrow`) or in four (`wide`).
        let sizes = [1usize << 17, 1 << 16];
        let mut g = Vec::new();
        let mut narrow = Vec::new();
        for (gr, &n) in sizes.iter().enumerate() {
            for i in 0..n {
                g.push(gr as u32);
                narrow.push((n - i) as u64);
            }
        }
        let wide: Vec<u64> = narrow.iter().map(|&k| k * 0x0001_0001_0001).collect();
        let charged = Sorted::large_bytes(&mut [(0, 1 << 17, true), (1, 1 << 16, true)], 2);
        let pairs = Sorted::large_bytes(&mut [(0, 1 << 17, false), (1, 1 << 16, false)], 2);
        assert_eq!(
            charged,
            (16 + 4) * ((1 << 17) + (1 << 16)) + 2 * (1 << 18),
            "keys, positions, order, the positions of the passes, and their counts"
        );
        assert!(2 * charged < pairs);
        // A budget that admits the passes and refuses the pairs: the narrow
        // keys sort by R8's radix sort, the wide keys are refused, or sort in
        // place.
        let asked = RefCell::new(Vec::new());
        let admit = |b: u64| {
            asked.borrow_mut().push(b);
            if b <= charged {
                Ok(())
            } else {
                Budget::new("", crate::memory::MemoryLimit::Bytes(charged)).admit(SORT_Y, b)
            }
        };
        let sorted = Sorted::of(2, &g, &narrow, |_| true, 2, MATCH, admit).unwrap();
        assert_eq!(*asked.borrow(), [pairs, charged]);
        for gr in 0..2 {
            let at = sorted.offsets[gr] as usize..sorted.offsets[gr + 1] as usize;
            assert!(sorted.keys[at].windows(2).all(|w| w[0] <= w[1]));
        }
        asked.borrow_mut().clear();
        assert!(Sorted::of(2, &g, &wide, |_| true, 2, MATCH, admit).is_err());
        assert_eq!(*asked.borrow(), [pairs, pairs]);
        let (placed, in_place) =
            Sorted::of_or_in_place(2, &g, &wide, |_| true, 2, MATCH, admit).unwrap();
        assert_eq!(in_place.map(|p| (p.groups, p.rows)), Some((2, 3 << 16)));
        for gr in 0..2 {
            let at = placed.offsets[gr] as usize..placed.offsets[gr + 1] as usize;
            assert!(placed.keys[at].windows(2).all(|w| w[0] <= w[1]));
        }
    }

    /// A generator of the tests: xorshift from `seed`.
    fn draws(mut s: u64) -> impl FnMut() -> u64 {
        move || {
            s ^= s << 13;
            s ^= s >> 7;
            s ^= s << 17;
            s
        }
    }

    #[test]
    fn a_sort_in_place_orders_the_pairs_by_key_and_row() {
        let mut next = draws(0x243f_6a88_85a3_08d3);
        // Keys of every byte, of the low bytes alone, of a few values, and
        // of a few values that differ in the highest and the lowest bytes,
        // whose ties order by row; sizes about the sort by insertion.
        let kinds: [fn(u64) -> u64; 4] = [
            |v| v,
            |v| v % 70_000,
            |v| (v % 5) << 40,
            |v| ((v % 5) << 61) | (v % 3),
        ];
        for n in [0usize, 1, 2, INSERTION, INSERTION + 1, 1000, 1 << 17] {
            for kind in kinds {
                let mut rows: Vec<u32> = (0..n as u32).map(|r| r * 3).collect();
                for i in (1..n).rev() {
                    rows.swap(i, (next() % (i as u64 + 1)) as usize);
                }
                let mut keys: Vec<u64> = (0..n).map(|_| kind(next())).collect();
                let mut want: Vec<(u64, u32)> =
                    keys.iter().copied().zip(rows.iter().copied()).collect();
                want.sort_unstable();
                sort_in_place(&mut keys, &mut rows);
                let got: Vec<(u64, u32)> = keys.into_iter().zip(rows).collect();
                assert_eq!(got, want, "{n} rows");
            }
        }
    }

    #[test]
    fn large_groups_that_memory_refuses_sort_in_place_to_the_same_order() {
        // Four large groups: one in order, and three out of order of 2^17,
        // 2^16, and 2^18 rows, whose keys tie in threes.
        let sizes = [1usize << 17, 1 << 17, 1 << 16, 1 << 18];
        let (mut g, mut key) = (Vec::new(), Vec::new());
        for (gr, &n) in sizes.iter().enumerate() {
            for i in 0..n {
                g.push(gr as u32);
                key.push(if gr == 0 { i } else { (n - i) / 3 } as u64);
            }
        }
        let sort = |admit: &dyn Fn(u64) -> Result<(), MemoryRefusal>, in_place| {
            Sorted::with(4, &g, &key, |_| true, 2, MATCH, admit, in_place)
        };
        let refuse = |b| Budget::new("", crate::memory::MemoryLimit::Bytes(1)).admit(SORT_Y, b);
        let (radix, none) = sort(&|_| Ok(()), true).unwrap();
        assert!(none.is_none());
        let (placed, refused) = sort(&refuse, true).unwrap();
        let refused = refused.unwrap();
        assert!(matches!(refused.refusal, MemoryRefusal::Over { .. }));
        let out_of_order = sizes[1..].iter().sum::<usize>() as u64;
        assert_eq!((refused.groups, refused.rows), (3, out_of_order));
        assert_eq!(
            (placed.offsets, placed.rows, placed.keys, placed.groups),
            (radix.offsets, radix.rows, radix.keys, radix.groups)
        );
        // Without the sort in place, the refusal refuses.
        assert!(sort(&refuse, false).is_err());
    }

    #[test]
    fn an_asof_match_whose_sorts_of_y_memory_refuses_sorts_them_in_place() {
        // One large group of `y` out of order: a budget that admits the index
        // of `y` and refuses the sorts gives the matches of an unlimited one.
        let mut next = draws(0x1319_8a2e_0370_7344);
        let ny = 1usize << 17;
        let oy: Vec<u64> = (0..ny).map(|_| k((next() % 50_000) as i64)).collect();
        let ox: Vec<u64> = (0..1000).map(|_| k((next() % 50_000) as i64)).collect();
        let free = unlimited();
        let none = Budget::new("", crate::memory::MemoryLimit::Bytes(1));
        for rule in rules() {
            let (want, refused) = asof(None, &ox, &oy, rule, 2, both(&free)).unwrap();
            assert!(refused.y.is_none());
            let budgets = Budgets {
                keyed: &free,
                grouped: &none,
            };
            let (got, refused) = asof(None, &ox, &oy, rule, 2, budgets).unwrap();
            let y = refused.y.expect("the sort in place");
            assert_eq!((y.groups, y.rows), (1, ny as u64));
            assert!(y.time > std::time::Duration::ZERO);
            assert_eq!(rows(&got), rows(&want), "{rule:?}");
        }
    }

    #[test]
    fn overlap_matches_whose_sorts_of_y_memory_refuses_sort_them_in_place() {
        // One large group of `y` out of order, of intervals and of points
        // of both signs, whose keys differ in every digit: a budget of 4 MiB
        // that admits the index of `y` and the lists of the matches, at most
        // 1 MiB, and refuses the sorts, about 7 MiB, gives the matches of an
        // unlimited one.
        let mut next = draws(0xa409_3822_299f_31d0);
        let ny = 1usize << 17;
        let sy: Vec<u64> = (0..ny)
            .map(|_| k((next() % 50_000) as i64 - 25_000))
            .collect();
        let ey: Vec<u64> = sy.iter().map(|&s| s + next() % 40).collect();
        let px: Vec<u64> = (0..1000)
            .map(|_| k((next() % 50_000) as i64 - 25_000))
            .collect();
        let free = unlimited();
        let tight = Budget::new("", crate::memory::MemoryLimit::Bytes(4 << 20));
        let refusing = Budgets {
            keyed: &free,
            grouped: &tight,
        };
        for bounds in [Bounds::Closed, Bounds::ClosedOpen] {
            let (want, none_placed) =
                points_in_intervals(None, &px, (&sy, &ey), bounds, 2, both(&free)).unwrap();
            assert!(none_placed.is_none());
            let (got, placed) =
                points_in_intervals(None, &px, (&sy, &ey), bounds, 2, refusing).unwrap();
            // The intervals that hold a value under `bounds`.
            let held = sy
                .iter()
                .zip(&ey)
                .filter(|&(&s, &e)| inclusive(s, e, bounds).is_some())
                .count();
            let placed = placed.expect("the sort in place");
            assert_eq!((placed.groups, placed.rows), (1, held as u64));
            assert!(placed.time > std::time::Duration::ZERO);
            assert_eq!(rows(&got), rows(&want));
            // The points of `y` in the intervals of `x`.
            let (sx, ex): (Vec<u64>, Vec<u64>) = px.iter().map(|&p| (p, p + 100)).unzip();
            let (want, _) =
                intervals_holding_points(None, (&sx, &ex), &sy, bounds, 2, both(&free)).unwrap();
            let (got, placed) =
                intervals_holding_points(None, (&sx, &ex), &sy, bounds, 2, refusing).unwrap();
            assert_eq!(placed.map(|p| (p.groups, p.rows)), Some((1, ny as u64)));
            assert_eq!(rows(&got), rows(&want));
        }
    }

    #[test]
    fn the_sort_of_x_admits_beside_the_match_without_the_keys_of_by() {
        use crate::memory::MemoryLimit;
        // The keys of `by`, 8 bytes a row of each table, 24 MiB, are held
        // while the index of `y` admits, 8 MiB, and freed before the sort of
        // `x`, 12 MiB. Under a limit of 34 MiB the sort fits beside the match
        // without the keys, and beside the keys it would not.
        let (kx, ky, ox, oy) = merge_sized();
        let base = Budget::new("", MemoryLimit::Bytes(34 << 20));
        let keyed = base.holding(MATCH, bytes((kx.len() + ky.len()) as u64, 8));
        let grouped = base.holding(MATCH, 0);
        let run = |grouped: &Budget<'_>| {
            let budgets = Budgets {
                keyed: &keyed,
                grouped,
            };
            let (m, refused) = asof(
                Some((kx.to_vec(), ky.to_vec())),
                &ox,
                &oy,
                BACKWARD,
                1,
                budgets,
            )
            .unwrap();
            (m.index, refused.x.is_some())
        };
        assert_eq!(run(&grouped), ("merge", false));
        assert_eq!(run(&keyed), ("search", true));
    }

    /// The four rules of an as-of match, each without and with a distance.
    fn rules() -> Vec<AsOfRule> {
        let mut out = Vec::new();
        for forward in [false, true] {
            for exact in [false, true] {
                for within in [None, Some(Within::Keys(3))] {
                    out.push(AsOfRule {
                        forward,
                        exact,
                        within,
                    });
                }
            }
        }
        out
    }

    #[test]
    fn the_search_and_the_merge_give_the_matches_of_a_plain_search() {
        let mut s = 0x2545_f491_4f6c_dd1du64;
        let mut next = || {
            s ^= s << 13;
            s ^= s >> 7;
            s ^= s << 17;
            s
        };
        let n = 3000;
        let gy: Vec<u64> = (0..n).map(|_| k((next() % 7) as i64)).collect();
        let oy: Vec<u64> = (0..n)
            .map(|_| match next() % 50 {
                0 => NAN_KEY,
                _ => k((next() % 400) as i64),
            })
            .collect();
        let gx: Vec<u64> = (0..n).map(|_| k((next() % 8) as i64)).collect();
        let ox: Vec<u64> = (0..n)
            .map(|_| match next() % 60 {
                0 => MISSING_KEY,
                _ => k((next() % 420) as i64),
            })
            .collect();
        for rule in rules() {
            let want = searched(&gx, &ox, &gy, &oy, rule);
            let m = asof(
                Some((gx.to_vec(), gy.to_vec())),
                &ox,
                &oy,
                rule,
                4,
                both(&unlimited()),
            )
            .unwrap()
            .0;
            assert_eq!(rows(&m), want, "{rule:?}");
            let (sorted, gxi, _) = index_of(&gx, &gy, &oy, 1);
            every_kernel(&gxi, &ox, &sorted, rule, 4);
            // `x` in runs of its groups, each in order, the groups out of the
            // order of their keys.
            let mut order: Vec<usize> = (0..n).collect();
            order.sort_by_key(|&i| (gx[i] % 3, gx[i], ox[i]));
            let rx: Vec<u32> = order.iter().map(|&i| gxi[i]).collect();
            let ro: Vec<u64> = order.iter().map(|&i| ox[i]).collect();
            assert!(!in_order(&gxi, &ox));
            assert!(in_order(&rx, &ro));
            every_kernel(&rx, &ro, &sorted, rule, 4);
        }
    }

    #[test]
    fn the_kernels_agree_over_the_ranges_of_threads_and_large_groups() {
        // 300,000 rows of `y` in 3 groups of 2^16 rows or more out of order,
        // which the radix sort orders on a share of the threads, and 50 small
        // groups; values of 12 bits, so that runs of tied rows are long; a
        // group of `x` that `y` lacks; rows of `x` in random order, in order,
        // and in short runs of a group.
        let mut s = 0x9e37_79b9_7f4a_7c15u64;
        let mut next = || {
            s ^= s << 13;
            s ^= s >> 7;
            s ^= s << 17;
            s
        };
        let n = 300_000usize;
        let group = |r: u64| {
            if r.is_multiple_of(4) {
                3 + (r >> 8) % 50
            } else {
                (r >> 8) % 3
            }
        };
        let gy: Vec<u64> = (0..n).map(|_| k(group(next()) as i64)).collect();
        let oy: Vec<u64> = (0..n).map(|_| k((next() % 4096) as i64)).collect();
        let gx: Vec<u64> = (0..n)
            .map(|_| k((group(next()) + u64::from(next() % 97 == 0) * 100) as i64))
            .collect();
        let ox: Vec<u64> = (0..n).map(|_| k((next() % 4200) as i64)).collect();
        let (sorted, gxi, _) = index_of(&gx, &gy, &oy, 4);
        assert_eq!(sorted.groups, 53);
        let (sorted_one, _, _) = index_of(&gx, &gy, &oy, 1);
        assert_eq!(sorted.rows, sorted_one.rows);
        assert_eq!(sorted.keys, sorted_one.keys);
        // One group of every row, which the radix sort orders on every thread.
        let one = vec![k(0); n];
        for threads in [2, 4] {
            let (whole, _, _) = index_of(&one, &one, &oy, threads);
            let (whole_one, _, _) = index_of(&one, &one, &oy, 1);
            assert_eq!(whole.rows, whole_one.rows);
        }
        let mut order: Vec<usize> = (0..n).collect();
        order.sort_by_key(|&i| (gxi[i], ox[i]));
        let rx: Vec<u32> = order.iter().map(|&i| gxi[i]).collect();
        let ro: Vec<u64> = order.iter().map(|&i| ox[i]).collect();
        let short: Vec<usize> = (0..n)
            .map(|i| order[(i / 3 * 7919 % (n / 3)) * 3 + i % 3])
            .collect();
        let sx: Vec<u32> = short.iter().map(|&i| gxi[i]).collect();
        let so: Vec<u64> = short.iter().map(|&i| ox[i]).collect();
        for rule in [rules()[0], rules()[3], rules()[5]] {
            for threads in [1, 3, 4] {
                every_kernel(&gxi, &ox, &sorted, rule, threads);
                every_kernel(&rx, &ro, &sorted, rule, threads);
                every_kernel(&sx, &so, &sorted, rule, threads);
            }
        }
    }

    #[test]
    fn the_order_of_x_reads_from_windows_spread_over_it() {
        for n in [1000usize, ORDER_WINDOW * ORDER_WINDOWS, 300_000] {
            let g: Vec<u32> = (0..n).map(|i| (i * 40 / n) as u32).collect();
            let o: Vec<u64> = (0..n).map(|i| k(i as i64)).collect();
            assert!(in_order(&g, &o), "{n}");
            // A value that falls every 10 rows of a group is out of order;
            // one every 1,000 rows lies within the share of falls.
            let fall = |every: usize| -> Vec<u64> {
                (0..n)
                    .map(|i| {
                        if i % every == every - 1 {
                            o[i] - 2
                        } else {
                            o[i]
                        }
                    })
                    .collect()
            };
            assert!(!in_order(&g, &fall(10)), "{n}");
            assert!(in_order(&g, &fall(1000)), "{n}");
            // Missing values and rows of no group are skipped.
            let mut gm = g.clone();
            let mut om = o.clone();
            gm[n / 2] = NONE;
            om[n / 2 + 1] = NAN_KEY;
            assert!(in_order(&gm, &om), "{n}");
            // Runs of one row: consecutive rows of two groups in turn.
            let alternate: Vec<u32> = (0..n).map(|i| (i % 2) as u32).collect();
            assert!(!in_order(&alternate, &o), "{n}");
            // Runs of 4 rows of two groups in turn read as out of order, and
            // runs of 16 rows as in order, at `ORDER_RUN`.
            let runs_of =
                |rows: usize| -> Vec<u32> { (0..n).map(|i| (i / rows % 2) as u32).collect() };
            assert!(!in_order(&runs_of(4), &o), "{n}");
            assert!(in_order(&runs_of(16), &o), "{n}");
            // Runs of 1 and of 4 rows in the order of their groups read as in
            // order; a fall of a group every 100 rows reads as out of order.
            let sorted_of =
                |rows: usize| -> Vec<u32> { (0..n).map(|i| (i / rows) as u32).collect() };
            assert!(in_order(&sorted_of(1), &o), "{n}");
            assert!(in_order(&sorted_of(4), &o), "{n}");
            assert!(order_of(&sorted_of(1), &o).sorted(), "{n}");
            let mut fallen = sorted_of(4);
            for i in (50..n).step_by(100) {
                fallen[i] = 0;
            }
            assert!(!order_of(&fallen, &o).sorted(), "{n}");
            assert!(!in_order(&fallen, &o), "{n}");
            // Runs of 8 rows of two groups in turn read as runs of 7 to 8
            // rows, in order at a least run of 7 and out of order at 9: a run
            // that a window's edge cuts counts as a run of the window.
            let eights: Vec<u32> = (0..n).map(|i| (i / 8 % 2) as u32).collect();
            let reading = order_of(&eights, &o);
            assert!(
                reading.in_order(7) && !reading.in_order(9),
                "{n}: {reading:?}"
            );
            assert!(
                (7.0..=8.0).contains(&reading.run_rows()),
                "{n}: {reading:?}"
            );
        }
        // An `x` with no row of a group and a value reads as out of order.
        assert!(!in_order(&[NONE; 4], &[k(1); 4]));
        assert!(!in_order(&[], &[]));
    }

    #[test]
    fn consecutive_rows_of_one_group_are_one_run_whose_falls_read_as_out_of_order() {
        // A run ends only where the group changes, so two runs in a row are
        // of two groups, and a value that falls within a group is a fall of
        // that run: `x` sorted by group whose values fall in one of every 4
        // rows a group reads its groups as sorted and itself as out of order.
        let g: Vec<u32> = (0..4096).map(|i| (i / 4) as u32).collect();
        let o: Vec<u64> = (0..4096)
            .map(|i| k(if i % 4 == 3 { 0 } else { i as i64 }))
            .collect();
        let reading = order_of(&g, &o);
        assert_eq!(
            (
                reading.runs,
                reading.pairs,
                reading.falls,
                reading.group_falls
            ),
            (1024, 3072, 1024, 0)
        );
        assert!(reading.sorted());
        assert!(!in_order(&g, &o));
        // A row of no group between two rows of one group leaves one run.
        let reading = order_of(&[0, NONE, 0, 1], &[k(1), k(2), k(3), k(4)]);
        assert_eq!(
            (reading.runs, reading.pairs, reading.group_falls),
            (2, 1, 0)
        );
    }

    #[test]
    fn the_groups_take_numbers_in_the_order_of_their_first_rows_on_any_threads() {
        // 300,000 rows of `y` of 1,000 keys and missing keys, and `x` of keys
        // of `y` and of others; the keys of a narrow range take the direct
        // index, and those spread by a factor of 10^6 the hash.
        let mut s = 0x9e37_79b9_7f4a_7c15u64;
        let mut next = move || {
            s ^= s << 13;
            s ^= s >> 7;
            s ^= s << 17;
            s
        };
        for spread in [1i64, 1_000_003] {
            let ky: Vec<u64> = (0..300_000)
                .map(|_| match next() % 1001 {
                    1000 => MISSING_KEY,
                    v => k(v as i64 * spread),
                })
                .collect();
            let kx: Vec<u64> = (0..50_000)
                .map(|_| k((next() % 1200) as i64 * spread))
                .collect();
            let one = groups(
                Some((kx.to_vec(), ky.to_vec())),
                kx.len(),
                ky.len(),
                1,
                &|_| Ok(()),
            )
            .unwrap();
            for threads in [2, 3, 4] {
                assert_eq!(
                    groups(
                        Some((kx.to_vec(), ky.to_vec())),
                        kx.len(),
                        ky.len(),
                        threads,
                        &|_| Ok(())
                    )
                    .unwrap(),
                    one,
                    "{spread} {threads}"
                );
            }
            let (gy, gx, count) = one;
            let mut seen = std::collections::HashMap::new();
            for (r, &key) in ky.iter().enumerate() {
                if key == MISSING_KEY {
                    assert_eq!(gy[r], NONE);
                    continue;
                }
                let n = seen.len() as u32;
                assert_eq!(gy[r], *seen.entry(key).or_insert(n), "{spread} {r}");
            }
            assert_eq!(count, seen.len());
            for (i, key) in kx.iter().enumerate() {
                assert_eq!(gx[i], seen.get(key).copied().unwrap_or(NONE));
            }
        }
    }

    #[test]
    fn the_kernel_follows_the_order_of_x_and_the_sizes_of_the_tables() {
        // `y` of `ny` rows in groups of `a` rows, and the groups of the rows
        // of `x` in an order of steps of 7,919 groups, so that `x` holds runs
        // of one row whose groups fall.
        let grouped = |ny: usize, ox: &[u64], a: usize, threads: usize| {
            let oy: Vec<u64> = (0..ny).map(|i| k(i as i64)).collect();
            let ky: Vec<u64> = (0..ny).map(|i| (i / a) as u64).collect();
            let kx: Vec<u64> = (0..ox.len())
                .map(|i| (i * 7919 % (ny / a)) as u64)
                .collect();
            let (gy, gx, count) = groups(
                Some((kx.to_vec(), ky.to_vec())),
                ox.len(),
                ny,
                threads,
                &|_| Ok(()),
            )
            .unwrap();
            let sorted = Sorted::of(
                count,
                &gy,
                &oy,
                |r| oy[r] < NAN_KEY,
                threads,
                MATCH,
                |_| Ok(()),
            )
            .unwrap();
            kernel(&gx, ox, ny, &sorted)
        };
        let choose = |ny: usize, ox: &[u64], threads: usize| {
            let oy: Vec<u64> = (0..ny).map(|i| k(i as i64)).collect();
            let (gy, gx, count) = groups(None, ox.len(), ny, threads, &|_| Ok(())).unwrap();
            let sorted = Sorted::of(
                count,
                &gy,
                &oy,
                |r| oy[r] < NAN_KEY,
                threads,
                MATCH,
                |_| Ok(()),
            )
            .unwrap();
            kernel(&gx, ox, ny, &sorted)
        };
        let ordered: Vec<u64> = (0..1000).map(|i| k(i * 7)).collect();
        let random: Vec<u64> = (0..1000).map(|i| k((i * 7919) % 1000)).collect();
        let long: Vec<u64> = (0..IN_ORDER_GROUP as i64).map(|i| k(i * 7)).collect();
        let x_rows = |rows: usize| -> Vec<u64> {
            (0..rows as i64)
                .map(|i| k((i * 7919) % rows as i64))
                .collect()
        };
        // A group of 2^21 rows of `y`: an `x` in order of `IN_ORDER_GROUP`
        // rows merges as it is, a smaller one searches a row at a time, an
        // `x` in random order of `MERGE_X_ROWS` rows sorts and merges, and a
        // smaller one searches.
        assert_eq!(choose(MERGE_Y_ROWS, &long, 4), Kernel::MergeInOrder);
        assert_eq!(choose(MERGE_Y_ROWS, &ordered, 4), Kernel::SearchInOrder);
        assert_eq!(
            choose(MERGE_Y_ROWS, &x_rows(MERGE_X_ROWS), 4),
            Kernel::Merge
        );
        assert_eq!(
            choose(MERGE_Y_ROWS, &x_rows(MERGE_X_ROWS - 1), 4),
            Kernel::Search
        );
        assert_eq!(choose(MERGE_Y_ROWS, &random, 4), Kernel::Search);
        // Below `MERGE_Y_ROWS` rows of `y`, `x` in random order searches.
        assert_eq!(
            choose(MERGE_Y_ROWS - 1, &x_rows(MERGE_X_ROWS), 1),
            Kernel::Search
        );
        assert_eq!(choose(1 << 20, &long, 1), Kernel::MergeInOrder);
        // Groups of 64 rows of `y` sort and merge, and groups of 32 rows
        // search, on one thread and on four.
        for (rows, threads) in [(1 << 16, 1), (1 << 18, 4)] {
            assert_eq!(
                grouped(MERGE_Y_ROWS, &x_rows(rows), MERGE_GROUP, threads),
                Kernel::Merge
            );
            assert_eq!(
                grouped(MERGE_Y_ROWS, &x_rows(rows), MERGE_GROUP / 2, threads),
                Kernel::Search
            );
        }
        // An `x` sorted by group and value with one row a group searches a
        // row at a time.
        let sorted_x: Vec<u64> = (0..1 << 16).map(|i| k(i * 3)).collect();
        assert_eq!(
            {
                let ny = MERGE_Y_ROWS;
                let oy: Vec<u64> = (0..ny).map(|i| k(i as i64)).collect();
                let ky: Vec<u64> = (0..ny).map(|i| (i / 32) as u64).collect();
                let kx: Vec<u64> = (0..sorted_x.len() as u64).collect();
                let (gy, gx, count) =
                    groups(Some((kx.to_vec(), ky.to_vec())), kx.len(), ny, 4, &|_| {
                        Ok(())
                    })
                    .unwrap();
                let sorted =
                    Sorted::of(count, &gy, &oy, |r| oy[r] < NAN_KEY, 4, MATCH, |_| Ok(())).unwrap();
                kernel(&gx, &sorted_x, ny, &sorted)
            },
            Kernel::SearchInOrder
        );
        // An `x` in order below `IN_ORDER_GROUP` rows a group searches a row
        // at a time, and another `x` in lanes.
        assert_eq!(choose(1000, &ordered, 1), Kernel::SearchInOrder);
        assert_eq!(choose(1000, &random, 1), Kernel::Search);
    }

    #[test]
    fn the_rows_a_group_of_the_kernel_hold_on_a_usize_of_32_bits() {
        // 2^20 rows of `y` in 2^19 groups, at the 32 bits of WebAssembly's
        // `usize`: the product of the threshold of 2^13 rows and the groups
        // overflows, and the quotient gives 2 rows a group.
        let (rows, groups) = (1u32 << 20, 1u32 << 19);
        assert!((IN_ORDER_GROUP as u32).checked_mul(groups).is_none());
        assert_eq!(rows_a_group(rows, groups), 2);
        assert_eq!(rows_a_group(rows, 0), rows);
        assert_eq!(rows_a_group(1usize << 20, 1 << 19), 2);
    }

    #[test]
    fn a_point_matches_each_interval_that_holds_it_under_bounds() {
        // Intervals of `y`: [1, 3], [3, 5], [4, 4], [6, 2] (refused by the
        // caller), [NaN, 9], and [2, 8] of another group.
        let sy = [k(1), k(3), k(4), k(6), NAN_KEY, k(2)];
        let ey = [k(3), k(5), k(4), k(2), k(9), k(8)];
        let gy = [k(1), k(1), k(1), k(1), k(1), k(2)];
        let gx = [k(1), k(1), k(1), k(1), k(2), k(1)];
        let px = [k(3), k(4), k(0), NAN_KEY, k(8), k(5)];
        let expect = |bounds, want: &[&[u32]]| {
            let m = points_in_intervals(
                Some((gx.to_vec(), gy.to_vec())),
                &px,
                (&sy, &ey),
                bounds,
                1,
                both(&unlimited()),
            )
            .unwrap()
            .0;
            let want: Vec<Vec<u32>> = want.iter().map(|w| w.to_vec()).collect();
            assert_eq!(rows(&m), want, "{bounds:?}");
            let m = intervals_holding_points(
                Some((gy.to_vec(), gx.to_vec())),
                (&sy, &ey),
                &px,
                bounds,
                1,
                both(&unlimited()),
            )
            .unwrap()
            .0;
            assert_eq!(m.rows(), 6);
        };
        expect(Bounds::Closed, &[&[0, 1], &[1, 2], &[], &[], &[5], &[1]]);
        expect(Bounds::ClosedOpen, &[&[1], &[1], &[], &[], &[], &[]]);
        expect(Bounds::OpenClosed, &[&[0], &[1], &[], &[], &[5], &[1]]);
        expect(Bounds::Open, &[&[], &[1], &[], &[], &[], &[]]);
    }

    #[test]
    fn an_interval_matches_the_points_between_its_ends_in_the_order_of_y() {
        let py = [k(5), k(1), k(3), NAN_KEY, k(3), k(9)];
        let sx = [k(1), k(3), k(4), MISSING_KEY, k(6)];
        let ex = [k(3), k(5), k(4), k(9), k(2)];
        let m =
            intervals_holding_points(None, (&sx, &ex), &py, Bounds::Closed, 1, both(&unlimited()))
                .unwrap()
                .0;
        assert_eq!(
            rows(&m),
            [vec![1, 2, 4], vec![0, 2, 4], vec![], vec![], vec![]]
        );
        let m = intervals_holding_points(
            None,
            (&sx, &ex),
            &py,
            Bounds::ClosedOpen,
            1,
            both(&unlimited()),
        )
        .unwrap()
        .0;
        assert_eq!(rows(&m)[..2], [vec![1], vec![2, 4]]);
    }

    #[test]
    fn the_tree_finds_the_intervals_of_a_plain_search() {
        let mut s = 0x9e37_79b9_7f4a_7c15u64;
        let mut next = || {
            s ^= s << 13;
            s ^= s >> 7;
            s ^= s << 17;
            s
        };
        for n in [1usize, 2, 3, 7, 8, 9, 100, 1000] {
            let sy: Vec<u64> = (0..n).map(|_| k((next() % 500) as i64)).collect();
            let ey: Vec<u64> = sy
                .iter()
                .map(|&s| match next() % 20 {
                    // One interval in 20 is long, and the greatest ends of
                    // its subtrees carry it.
                    0 => s + 400,
                    _ => s + next() % 30,
                })
                .collect();
            let px: Vec<u64> = (0..500).map(|_| k((next() % 560) as i64)).collect();
            let m =
                points_in_intervals(None, &px, (&sy, &ey), Bounds::Closed, 3, both(&unlimited()))
                    .unwrap()
                    .0;
            for (i, &p) in px.iter().enumerate() {
                let want: Vec<u32> = (0..n as u32)
                    .filter(|&j| sy[j as usize] <= p && p <= ey[j as usize])
                    .collect();
                assert_eq!(m.rows_of(i), want, "n = {n}, p = {p}");
            }
        }
    }

    /// The times of the kernels of a backward as-of join, the least of 3 runs
    /// each, as CSV, which set the thresholds of [`kernel()`]: the check of
    /// order ([`in_order()`]); the search of one row at a time
    /// ([`asof_searched_in_order()`]); the searches of 8 and of [`LANES`]
    /// lanes; the merge that sorts `x`; and, where `x` reads as in order, the
    /// merge of `x` as it is. A cell is a shape, the rows of `y` and of `x`,
    /// and the count of the keys' groups ([`draw()`]). The environment sets the
    /// run: `R8_TIMES_SEED`, the seed; `R8_TIMES_CELLS`, a file of lines
    /// `shape,y_rows,x_rows,groups`; `R8_TIMES_THREADS`, counts of threads
    /// separated by commas; and `R8_TIMES_SHAPES`, the shapes timed, separated
    /// by commas, whose cells alone are timed while every cell is drawn, so
    /// that a cell's tables are those of the whole grid. Without them, the run
    /// takes the seed and the grid of `j10-times-2026-12-13.csv`, on 1, 2, and
    /// 4 threads, the built-in count ([`crate::settings::builtin_threads()`]),
    /// and the logical cores. The column `chosen` names the kernel that
    /// [`kernel()`] takes, and `loss` gives its time with that of the check
    /// over the least time of a kernel. A release build runs the default grid
    /// in about four minutes: `cargo test --release -p rtemis-r8 --lib --
    /// --ignored --nocapture times_of_the_search_and_the_merge` in `rust/`.
    #[test]
    #[ignore = "a measurement, which a release build runs"]
    fn times_of_the_search_and_the_merge() {
        let mut s = std::env::var("R8_TIMES_SEED").map_or(0x6a09_e667_f3bc_c909u64, |v| {
            let v = v.trim().replace('_', "");
            match v.strip_prefix("0x") {
                Some(h) => u64::from_str_radix(h, 16),
                None => v.parse(),
            }
            .expect("R8_TIMES_SEED is a number")
        });
        let mut next = move || {
            s ^= s << 13;
            s ^= s >> 7;
            s ^= s << 17;
            s
        };
        let rule = AsOfRule {
            forward: false,
            exact: true,
            within: None,
        };
        fn least<T>(mut f: impl FnMut() -> T) -> (f64, T) {
            let mut ms = f64::INFINITY;
            let mut out = None;
            for _ in 0..3 {
                let t = std::time::Instant::now();
                out = Some(f());
                ms = ms.min(t.elapsed().as_secs_f64() * 1e3);
            }
            (ms, out.unwrap())
        }
        let counts: Vec<usize> = match std::env::var("R8_TIMES_THREADS") {
            Ok(v) => v
                .split(',')
                .map(|t| t.trim().parse().expect("a count of threads"))
                .collect(),
            Err(_) => {
                let cores = std::thread::available_parallelism().map_or(1, |n| n.get());
                let mut counts = vec![1, 2, 4, crate::settings::builtin_threads(), cores];
                counts.sort_unstable();
                counts.dedup();
                counts
            }
        };
        let cells: Vec<(String, usize, usize, u64)> = match std::env::var("R8_TIMES_CELLS") {
            Ok(path) => std::fs::read_to_string(path)
                .expect("the file of R8_TIMES_CELLS")
                .lines()
                .map(str::trim)
                .filter(|l| !l.is_empty() && !l.starts_with('#'))
                .map(|l| {
                    let f: Vec<&str> = l.split(',').map(str::trim).collect();
                    let number = |i: usize| f[i].parse::<u64>().expect("a number of a cell");
                    (
                        f[0].to_string(),
                        number(1) as usize,
                        number(2) as usize,
                        number(3),
                    )
                })
                .collect(),
            Err(_) => {
                let mut cells = Vec::new();
                for shape in ["random", "ordered", "small", "tenth"] {
                    for n in [100_000usize, 1_000_000, 2_000_000, 4_000_000, 10_000_000] {
                        for groups in [1u64, 10, 100, 1_000, 10_000, 100_000, 1_000_000] {
                            if groups as usize > n / 10 {
                                continue;
                            }
                            let nx = match shape {
                                "small" => n / 100,
                                "tenth" => n / 10,
                                _ => n,
                            };
                            cells.push((shape.to_string(), n, nx, groups));
                        }
                    }
                }
                cells
            }
        };
        let timed: Option<Vec<String>> = std::env::var("R8_TIMES_SHAPES")
            .ok()
            .map(|v| v.split(',').map(|s| s.trim().to_string()).collect());
        println!(
            "shape,n,nx,groups,threads,check_ms,search1_ms,search8_ms,search_ms,merge_ms,in_order_ms,chosen,loss,run_rows,sorted"
        );
        for (shape, n, nx, groups) in cells {
            let (gy, gx, oy, ox) = draw(&shape, n, nx, groups, &mut next);
            if timed.as_ref().is_some_and(|t| !t.contains(&shape)) {
                continue;
            }
            for &threads in &counts {
                let (gyi, gxi, count) = groups_of(&gx, &gy, threads);
                let mut sorted = Sorted::of(
                    count,
                    &gyi,
                    &oy,
                    |r| oy[r] < NAN_KEY,
                    threads,
                    MATCH,
                    |_| Ok(()),
                )
                .unwrap();
                runs(&mut sorted, n).unwrap();
                // The paths of order are timed wherever runs of 2 rows or more,
                // or runs in the order of their groups, read as in order, so
                // that a least run above 2 is scored from the times and the
                // columns `run_rows` and `sorted`.
                let (check, reading) = least(|| order_of(&gxi, &ox));
                let ordered = reading.in_order(2);
                let budget = unlimited();
                let found = |f: &dyn Fn(&mut [u32])| {
                    let mut hit = vec![NONE; gxi.len()];
                    f(&mut hit);
                    hit
                };
                let (search1, a) = least(|| {
                    found(&|h| asof_searched_in_order(&gxi, &ox, &sorted, rule, threads, h))
                });
                let (search8, b) =
                    least(|| found(&|h| asof_searched::<8>(&gxi, &ox, &sorted, rule, threads, h)));
                let (search, c) = least(|| {
                    found(&|h| asof_searched::<LANES>(&gxi, &ox, &sorted, rule, threads, h))
                });
                let (merge, d) = least(|| {
                    found(&|h| asof_merged(&gxi, &ox, &sorted, rule, threads, &budget, h).unwrap())
                });
                assert!(a == b && a == c && a == d);
                let as_is = ordered.then(|| {
                    let (ms, e) = least(|| {
                        found(&|h| asof_merged_in_order(&gxi, &ox, &sorted, rule, threads, h))
                    });
                    assert_eq!(a, e);
                    ms
                });
                let (chosen, time) = match kernel(&gxi, &ox, n, &sorted) {
                    Kernel::MergeInOrder => ("in_order", as_is.unwrap_or(f64::NAN)),
                    Kernel::Merge => ("merge", merge),
                    Kernel::Search => ("search", search),
                    Kernel::SearchInOrder => ("search_in_order", search1),
                };
                let fastest = search
                    .min(merge)
                    .min(as_is.unwrap_or(f64::INFINITY))
                    .min(if ordered { search1 } else { f64::INFINITY });
                let loss = (check + time) / fastest;
                let as_is = as_is.map_or(String::new(), |ms| format!("{ms:.2}"));
                println!(
                    "{shape},{n},{nx},{groups},{threads},{check:.3},{search1:.2},{search8:.2},{search:.2},{merge:.2},{as_is},{chosen},{loss:.3},{:.1},{}",
                    reading.run_rows(),
                    u8::from(reading.sorted())
                );
            }
        }
    }

    /// The times of the sort of one large group of `n` rows out of order, the
    /// least of 3 runs each, in ms, as CSV: R8's radix sort ([`sort_large()`])
    /// on 1 thread and on each count of threads, and the sort in place of the
    /// rows and their keys ([`sort_in_place()`]) with the fill of the keys
    /// from the rows, each from the same order and timed after the copies of
    /// the rows and of a vector of keys that a call of a join holds. The keys
    /// are those of:
    /// - `integer`: random integers of both signs, whose keys differ in every
    ///   bit;
    /// - `integer_narrow`: random integers in [0, 2^31), whose keys differ in
    ///   two digits of 16 bits, which R8's radix sort orders by its passes
    ///   over the rows on one thread;
    /// - `integer_1e3`, `integer_1e6`: random integers in [0, 10^3) and
    ///   [0, 10^6), each held by many rows, as days are;
    /// - `double`: random doubles over the times of 2000 to 2030 in seconds;
    /// - `double_1e3`, `double_1e6`: 10^3 and 10^6 times evenly spaced over
    ///   those years, whole seconds each held by many rows.
    ///
    /// The group holds every row of its table (`whole`) or every 8th row of a
    /// table of `8 n` rows (`spread`), whose keys its sort reads apart.
    /// `R8_TIMES_SIZES` gives the sizes, separated by commas (default 2^16,
    /// 2^20, and 2^23; `spread` to 2^20); `R8_TIMES_THREADS` the counts of
    /// threads of the radix sort beside 1 (default
    /// [`crate::settings::builtin_threads()`]), empty for the sort in place
    /// alone; and `R8_TIMES_KEYS` the kinds of keys (default all):
    /// `cargo test --release -p rtemis-r8 --lib -- --ignored --nocapture
    /// times_of_the_sorts_of_a_large_group` in `rust/`.
    #[test]
    #[ignore = "a measurement, which a release build runs"]
    fn times_of_the_sorts_of_a_large_group() {
        use crate::table::keys::double_key;
        /// The least time of 3 runs of `f` on what `setup` gives, in ms, and
        /// the state of the last.
        fn least<S>(mut setup: impl FnMut() -> S, mut f: impl FnMut(&mut S)) -> (f64, S) {
            let mut ms = f64::INFINITY;
            let mut out = None;
            for _ in 0..3 {
                let mut state = setup();
                let t = std::time::Instant::now();
                f(&mut state);
                ms = ms.min(t.elapsed().as_secs_f64() * 1e3);
                out = Some(state);
            }
            (ms, out.expect("3 runs"))
        }
        /// The items of the variable `var`, separated by commas.
        fn items(var: &str) -> Option<Vec<String>> {
            std::env::var(var).ok().map(|v| {
                v.split(',')
                    .map(|x| x.trim().to_string())
                    .filter(|x| !x.is_empty())
                    .collect()
            })
        }
        let sizes: Vec<usize> = items("R8_TIMES_SIZES").map_or_else(
            || vec![1 << 16, 1 << 20, 1 << 23],
            |v| v.iter().map(|n| n.parse().expect("a size")).collect(),
        );
        let threads: Vec<usize> = items("R8_TIMES_THREADS").map_or_else(
            || vec![crate::settings::builtin_threads()],
            |v| {
                v.iter()
                    .map(|t| t.parse().expect("a count of threads"))
                    .collect()
            },
        );
        let radix: Vec<usize> = if threads.is_empty() {
            Vec::new()
        } else {
            std::iter::once(1).chain(threads).collect()
        };
        let kinds: Vec<String> = items("R8_TIMES_KEYS").unwrap_or_else(|| {
            [
                "integer",
                "integer_narrow",
                "integer_1e3",
                "integer_1e6",
                "double",
                "double_1e3",
                "double_1e6",
            ]
            .map(String::from)
            .to_vec()
        });
        let (start, span) = (946_684_800.0, 9.5e8);
        let mut next = draws(0xa409_3822_299f_31d0);
        let header: String = radix.iter().map(|t| format!("radix_{t},")).collect();
        println!("n,keys,layout,{header}in_place");
        for &n in &sizes {
            for kind in &kinds {
                for (layout, stride) in [("whole", 1usize), ("spread", 8)] {
                    if stride > 1 && n > 1 << 20 {
                        continue;
                    }
                    let key: Vec<u64> = (0..n * stride)
                        .map(|_| match kind.as_str() {
                            "integer" => k((next() >> 33) as i64 - (1 << 30)),
                            "integer_narrow" => k((next() >> 33) as i64),
                            "integer_1e3" => k((next() % 1_000) as i64),
                            "integer_1e6" => k((next() % 1_000_000) as i64),
                            "double" => double_key(
                                start + (next() >> 11) as f64 / (1u64 << 53) as f64 * span,
                            ),
                            "double_1e3" => {
                                double_key(start + (next() % 1_000) as f64 * (span / 1e3))
                            }
                            "double_1e6" => {
                                double_key(start + (next() % 1_000_000) as f64 * (span / 1e6))
                            }
                            other => panic!("no kind of keys `{other}`"),
                        })
                        .collect();
                    let from: Vec<u32> = (0..n).map(|i| (i * stride) as u32).collect();
                    let mut want = from.clone();
                    sort_large(&mut want, &key, (1, n), MATCH).unwrap();
                    let mut cells = String::new();
                    for &t in &radix {
                        let (ms, got) = least(
                            || from.clone(),
                            |rows| sort_large(rows, &key, (t, n), MATCH).unwrap(),
                        );
                        assert_eq!(got, want);
                        cells.push_str(&format!("{ms:.2},"));
                    }
                    let (ms, (_, got)) = least(
                        || {
                            (
                                from.iter().map(|&r| key[r as usize]).collect(),
                                from.clone(),
                            )
                        },
                        |(keys, rows): &mut (Vec<u64>, Vec<u32>)| {
                            for (k, &r) in keys.iter_mut().zip(rows.iter()) {
                                *k = key[r as usize];
                            }
                            sort_in_place(keys, rows);
                        },
                    );
                    assert_eq!(got, want);
                    println!("{n},{kind},{layout},{cells}{ms:.2}");
                }
            }
        }
    }

    /// The times of the search of one row at a time in three forms, the least
    /// of 3 runs each, as CSV: run 3's, with a partition for each pair of
    /// direction and exactness (`searched_by_case()`); one against the bound
    /// of the rule (`searched_by_bound()`); and
    /// [`asof_searched_in_order()`]. Each is called with the rule a constant,
    /// then with the rule behind [`std::hint::black_box()`], as a call of a
    /// join reads it. A release build runs it in under a minute:
    /// `cargo test --release -p rtemis-r8 --lib -- --ignored --nocapture
    /// times_of_the_calls_of_a_search` in `rust/`.
    #[test]
    #[ignore = "a measurement, which a release build runs"]
    fn times_of_the_calls_of_a_search() {
        let mut s = 0x6a09_e667_f3bc_c909u64;
        let mut next = move || {
            s ^= s << 13;
            s ^= s >> 7;
            s ^= s << 17;
            s
        };
        let rule = AsOfRule {
            forward: false,
            exact: true,
            within: None,
        };
        fn least<T>(mut f: impl FnMut() -> T) -> (f64, T) {
            let mut ms = f64::INFINITY;
            let mut out = None;
            for _ in 0..3 {
                let t = std::time::Instant::now();
                out = Some(f());
                ms = ms.min(t.elapsed().as_secs_f64() * 1e3);
            }
            (ms, out.unwrap())
        }
        /// The search of one row at a time of run 3: a partition for each
        /// pair of direction and exactness, by blocks of [`BLOCK`] rows with
        /// the check of cancellation and the progress.
        fn searched_by_case(
            gx: &[u32],
            ox: &[u64],
            sorted: &Sorted,
            rule: AsOfRule,
            threads: usize,
            hit: &mut [u32],
        ) {
            over_parts(hit, threads, |lo, part, cancel| {
                for (b, chunk) in part.chunks_mut(BLOCK).enumerate() {
                    if cancel.load(Ordering::Relaxed) {
                        return;
                    }
                    tick_block();
                    let at = lo + b * BLOCK;
                    for (i, h) in (at..).zip(chunk.iter_mut()) {
                        let (g, o) = (gx[i], ox[i]);
                        if g == NONE || o >= NAN_KEY {
                            continue;
                        }
                        let (a, e) = sorted.range(g);
                        let keys = &sorted.keys[a..e];
                        let at =
                            match (rule.forward, rule.exact) {
                                (false, true) => keys.partition_point(|&k| k <= o).checked_sub(1),
                                (false, false) => keys.partition_point(|&k| k < o).checked_sub(1),
                                (true, true) => Some(keys.partition_point(|&k| k < o))
                                    .filter(|&p| p < keys.len()),
                                (true, false) => Some(keys.partition_point(|&k| k <= o))
                                    .filter(|&p| p < keys.len()),
                            };
                        if let Some(p) = at.filter(|&p| rule.near(keys[p], o)) {
                            *h = sorted.rows[a + p];
                        }
                    }
                }
            });
        }
        /// The search of one row at a time against the bound of the rule
        /// ([`AsOfRule::bound()`], [`AsOfRule::at()`]), by blocks.
        fn searched_by_bound(
            gx: &[u32],
            ox: &[u64],
            sorted: &Sorted,
            rule: AsOfRule,
            threads: usize,
            hit: &mut [u32],
        ) {
            over_parts(hit, threads, |lo, part, cancel| {
                for (b, chunk) in part.chunks_mut(BLOCK).enumerate() {
                    if cancel.load(Ordering::Relaxed) {
                        return;
                    }
                    tick_block();
                    let at = lo + b * BLOCK;
                    for (i, h) in (at..).zip(chunk.iter_mut()) {
                        let (g, o) = (gx[i], ox[i]);
                        if g == NONE || o >= NAN_KEY {
                            continue;
                        }
                        let (a, e) = sorted.range(g);
                        let keys = &sorted.keys[a..e];
                        let bound = rule.bound(o);
                        let done = keys.partition_point(|&k| k < bound);
                        if let Some(p) = rule.at(keys, done, o) {
                            *h = sorted.rows[a + p];
                        }
                    }
                }
            });
        }
        println!(
            "shape,n,nx,groups,threads,case_ms,bound_ms,in_order_ms,case_opaque_ms,bound_opaque_ms,in_order_opaque_ms"
        );
        let cells = [
            ("ordered", 1_000_000usize, 100u64),
            ("ordered", 1_000_000, 10_000),
            ("ordered", 4_000_000, 1_000),
            ("random", 1_000_000, 1_000),
        ];
        for (shape, n, groups) in cells {
            let (gy, gx, oy, ox) = draw(shape, n, n, groups, &mut next);
            for threads in [1, 4] {
                let (gyi, gxi, count) = groups_of(&gx, &gy, threads);
                let mut sorted = Sorted::of(
                    count,
                    &gyi,
                    &oy,
                    |r| oy[r] < NAN_KEY,
                    threads,
                    MATCH,
                    |_| Ok(()),
                )
                .unwrap();
                runs(&mut sorted, n).unwrap();
                type Search = fn(&[u32], &[u64], &Sorted, AsOfRule, usize, &mut [u32]);
                let searches: [Search; 3] =
                    [searched_by_case, searched_by_bound, asof_searched_in_order];
                let mut times = Vec::new();
                let mut want = None;
                for opaque in [false, true] {
                    for search in searches {
                        let (ms, hit) = least(|| {
                            let mut hit = vec![NONE; gxi.len()];
                            let rule = if opaque {
                                std::hint::black_box(rule)
                            } else {
                                rule
                            };
                            search(&gxi, &ox, &sorted, rule, threads, &mut hit);
                            hit
                        });
                        assert_eq!(want.get_or_insert_with(|| hit.clone()), &hit);
                        times.push(format!("{ms:.2}"));
                    }
                }
                println!("{shape},{n},{n},{groups},{threads},{}", times.join(","));
            }
        }
    }

    /// The keys of `by` and the ordered values of `y` of `n` rows and of `x`
    /// of `nx` rows, drawn by `next` in this order, of `groups` groups and
    /// values of 40 bits, in the shape `shape`: `ordered`, both tables sorted
    /// by key and value, as visits and laboratory results are stored;
    /// `x_ordered`, `x` sorted and `y` in random order; `by_value`, both
    /// sorted by value alone with the groups interleaved, the order of the
    /// as-of joins of pandas and polars; `zipf`, the groups of both drawn with
    /// weights `1 / k`, in random order; `runs`, `x` in runs of 2 to 4 rows of
    /// one group in order, the groups of the runs at random, and `runs16`, in
    /// runs of 16 rows, for any number of rows; `patients`, each group of `x`
    /// whole and in order, the groups in random order, as visits are stored
    /// by patient, and `patients_zipf`, so with the groups drawn as in `zipf`;
    /// any other name, such as `random`, `small`, or `tenth`, both in random
    /// order.
    fn draw(
        shape: &str,
        n: usize,
        nx: usize,
        groups: u64,
        next: &mut impl FnMut() -> u64,
    ) -> (Vec<u64>, Vec<u64>, Vec<u64>, Vec<u64>) {
        let weights: Vec<f64> = if shape == "zipf" || shape == "patients_zipf" {
            (1..=groups)
                .scan(0.0, |w, g| {
                    *w += 1.0 / g as f64;
                    Some(*w)
                })
                .collect()
        } else {
            Vec::new()
        };
        let pick = |r: u64| -> u64 {
            match weights.last() {
                Some(&total) => {
                    let u = (r >> 11) as f64 / (1u64 << 53) as f64 * total;
                    weights.partition_point(|&w| w < u).min(groups as usize - 1) as u64
                }
                None => r % groups,
            }
        };
        let gy: Vec<u64> = (0..n).map(|_| k(pick(next()) as i64)).collect();
        let gx: Vec<u64> = (0..nx).map(|_| k(pick(next()) as i64)).collect();
        let oy: Vec<u64> = (0..n).map(|_| k((next() >> 24) as i64)).collect();
        let ox: Vec<u64> = (0..nx).map(|_| k((next() >> 24) as i64)).collect();
        match shape {
            "ordered" => {
                let (gy, oy) = sorted_pairs(gy, oy);
                let (gx, ox) = sorted_pairs(gx, ox);
                (gy, gx, oy, ox)
            }
            "x_ordered" => {
                let (gx, ox) = sorted_pairs(gx, ox);
                (gy, gx, oy, ox)
            }
            "by_value" => {
                let (oy, gy) = sorted_pairs(oy, gy);
                let (ox, gx) = sorted_pairs(ox, gx);
                (gy, gx, oy, ox)
            }
            _ if shape.starts_with("runs") || shape.starts_with("patients") => {
                let length: Option<usize> = shape.strip_prefix("runs").and_then(|l| l.parse().ok());
                let (gx, ox) = sorted_pairs(gx, ox);
                let mut runs: Vec<(usize, usize)> = Vec::new();
                let mut s = 0;
                while s < nx {
                    // A run of 2 to 4 rows, of `length` rows, or of the whole
                    // group, which ends at the end of its group.
                    let e = match length {
                        _ if shape.starts_with("patients") => nx,
                        Some(l) => s + l.max(1),
                        None => s + 2 + (next() % 3) as usize,
                    }
                    .min(nx);
                    let e = (s..e).find(|&i| gx[i] != gx[s]).unwrap_or(e);
                    runs.push((s, e));
                    s = e;
                }
                for i in (1..runs.len()).rev() {
                    runs.swap(i, (next() % (i as u64 + 1)) as usize);
                }
                let at: Vec<usize> = runs.iter().flat_map(|&(s, e)| s..e).collect();
                let gx = at.iter().map(|&i| gx[i]).collect();
                let ox = at.iter().map(|&i| ox[i]).collect();
                (gy, gx, oy, ox)
            }
            _ => (gy, gx, oy, ox),
        }
    }

    /// The keys `g` and the ordered values `o`, sorted by key and value.
    fn sorted_pairs(g: Vec<u64>, o: Vec<u64>) -> (Vec<u64>, Vec<u64>) {
        let mut rows: Vec<(u64, u64)> = g.into_iter().zip(o).collect();
        rows.sort_unstable();
        rows.into_iter().unzip()
    }

    /// The groups of `y` and of `x` by the keys `gy` and `gx`, and their
    /// count.
    fn groups_of(gx: &[u64], gy: &[u64], threads: usize) -> (Vec<u32>, Vec<u32>, usize) {
        groups(
            Some((gx.to_vec(), gy.to_vec())),
            gx.len(),
            gy.len(),
            threads,
            &|_| Ok(()),
        )
        .unwrap()
    }
}
