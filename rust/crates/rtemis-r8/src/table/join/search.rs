//! The matches of an as-of join and of an overlap join
//! ([`super::ordered`]): the rows of `y` grouped by the keys of `by` (the
//! index of a join by equal keys, [`super::kernel::Index`]), each group's
//! rows ordered by their ordered value, and each row of `x` searched in its
//! group on the call's threads.
//!
//! An as-of join gives each row of `x` the rows of `y` tied at the matched
//! value, as a group of `y` ([`Found::Groups`]): the rows of one key and one
//! ordered value, numbered by their first row. Where both tables and the
//! groups of `y` are large, the rows of `x` are sorted by their group and
//! value and merged with each group of `y` in place of the searches
//! ([`merges()`]).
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

use super::kernel::{Buckets, Found, Index, Matches, NONE, probe};
use super::ordered::{Bounds, Within};
use super::{JoinRefusal, MAX_ROWS};
use crate::memory::try_vec;
use crate::progress::tick_block;
use crate::rules::parallel::over_rows;
use crate::table::keys::NAN_KEY;

/// The rows between two calls of the progress hook.
const BLOCK: usize = 4096;

/// The rows of each table at or above which an as-of join merges, on one
/// thread and on several, where the groups of `y` also hold [`MERGE_GROUP`]
/// rows on average ([`merges()`]).
pub(super) const MERGE_ROWS: [usize; 2] = [1 << 20, 1 << 21];

/// The rows of a group of `y` on average at or above which an as-of join of
/// large tables merges, on one thread and on several.
pub(super) const MERGE_GROUP: [usize; 2] = [1 << 8, 1 << 13];

/// Whether an as-of join of `nx` rows of `x` and `ny` of `y`, whose `rows`
/// rows with a group and an ordered value form `groups` groups, merges on
/// `threads` threads: where both tables reach [`MERGE_ROWS`] and the groups
/// [`MERGE_GROUP`]. The merge reads both tables in order, where a search of a
/// large group misses the cache at most of its steps. The thresholds follow
/// the times of `times_of_the_search_and_the_merge()`: the merge gains on one
/// thread from smaller tables and groups than on several, where the search
/// runs on each thread and the merge sorts `x` first.
/// spec: R8/joins#ordered-joins
fn merges(nx: usize, ny: usize, rows: usize, groups: usize, threads: usize) -> bool {
    let t = usize::from(threads > 1);
    nx >= MERGE_ROWS[t] && ny >= MERGE_ROWS[t] && rows >= MERGE_GROUP[t] * groups.max(1)
}

/// The group of each row of `y`, the first row of `y` of its key or [`NONE`]
/// for a missing key, and the group of each row of `x`, from the keys of
/// `by`; every row is of one group where `by` names no column (`None`).
fn groups(
    by: Option<(&[u64], &[u64])>,
    nx: usize,
    ny: usize,
    threads: usize,
) -> (Vec<u32>, Vec<u32>) {
    match by {
        Some((kx, ky)) => {
            let index = Index::of(ky, threads);
            let gx = probe(&index, kx, threads);
            (index.first, gx)
        }
        None => (vec![0; ny], vec![if ny == 0 { NONE } else { 0 }; nx]),
    }
}

/// The rows of `y` by group, each group's rows ordered by their keys `key`
/// and, among equal keys, by row: those of a group ([`groups()`]) whose `keep`
/// holds.
struct Sorted {
    /// Where the rows of each group begin, by the group's first row, and
    /// their end.
    offsets: Vec<u32>,
    /// The rows.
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
    /// The rows of `y` of the groups `gy` whose `keep` holds, ordered by
    /// `key` in each group on at most `threads` threads. A group in order
    /// keeps its rows; a group of 2^16 rows or more takes R8's radix sort of
    /// rows ([`crate::table::sort::sort_by_keys`]).
    fn of(gy: &[u32], key: &[u64], keep: impl Fn(usize) -> bool, threads: usize) -> Sorted {
        let n = gy.len();
        let mut offsets = vec![0u32; n + 1];
        for (r, &g) in gy.iter().enumerate() {
            if g != NONE && keep(r) {
                offsets[g as usize + 1] += 1;
            }
        }
        for g in 0..n {
            offsets[g + 1] += offsets[g];
        }
        let total = offsets[n] as usize;
        let mut next = offsets.clone();
        let mut rows = vec![0u32; total];
        for (r, &g) in gy.iter().enumerate() {
            if g != NONE && keep(r) {
                rows[next[g as usize] as usize] = r as u32;
                next[g as usize] += 1;
            }
        }
        drop(next);
        let mut keys = vec![0u64; total];
        let shared = Shared(rows.as_mut_ptr(), keys.as_mut_ptr());
        let shared = &shared;
        let offsets_ref = &offsets;
        let groups = over_rows(total, threads, |lo, hi, cancel: &AtomicBool| {
            let first = offsets_ref.partition_point(|&o| (o as usize) < lo);
            let last = offsets_ref.partition_point(|&o| (o as usize) < hi);
            let mut groups = 0usize;
            for g in first..last.min(n) {
                if cancel.load(Ordering::Relaxed) {
                    return groups;
                }
                let (a, b) = (offsets_ref[g] as usize, offsets_ref[g + 1] as usize);
                if a == b {
                    continue;
                }
                groups += 1;
                tick_block();
                // SAFETY: the group `g` starts in this range, and no other
                // range writes its rows `a..b`.
                let part = unsafe { std::slice::from_raw_parts_mut(shared.0.add(a), b - a) };
                if !part
                    .windows(2)
                    .all(|w| key[w[0] as usize] <= key[w[1] as usize])
                {
                    if part.len() >= 1 << 16 {
                        let mut at = part.to_vec();
                        crate::table::sort::sort_by_keys(&mut at, key, threads);
                        part.copy_from_slice(&at);
                    } else {
                        part.sort_unstable_by_key(|&r| (key[r as usize], r));
                    }
                }
                // SAFETY: as above, for the keys of the rows `a..b`.
                let to = unsafe { std::slice::from_raw_parts_mut(shared.1.add(a), b - a) };
                for (k, &r) in to.iter_mut().zip(part.iter()) {
                    *k = key[r as usize];
                }
            }
            groups
        })
        .into_iter()
        .sum();
        Sorted {
            offsets,
            rows,
            keys,
            groups,
        }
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
    /// The place in the ordered keys `keys` of a group of the run of rows that
    /// the value `o` matches, any row of it; `None` for none.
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

/// The matches of an as-of join of the rows of `x`, whose ordered keys are
/// `ox`, among the rows of `y`, whose ordered keys are `oy`, with the keys of
/// `by` of each table where it names columns, on at most `threads` threads.
/// A row matches the rows of `y` of its group tied at the value that `rule`
/// finds: a group of [`Matches`] of one key and one ordered value, numbered by
/// its first row.
pub(super) fn asof(
    by: Option<(&[u64], &[u64])>,
    ox: &[u64],
    oy: &[u64],
    rule: AsOfRule,
    threads: usize,
) -> Matches {
    let (nx, ny) = (ox.len(), oy.len());
    let (gy, gx) = groups(by, nx, ny, threads);
    let sorted = Sorted::of(&gy, oy, |r| oy[r] < NAN_KEY, threads);
    drop(gy);
    let (first, repeated) = runs(&sorted, ny);
    let merge = merges(nx, ny, sorted.rows.len(), sorted.groups, threads);
    let hit = if merge {
        asof_merged(&gx, ox, &sorted, &first, rule, threads)
    } else {
        asof_searched(&gx, ox, &sorted, &first, rule, threads)
    };
    let buckets = repeated.then(|| Buckets::of(&first));
    Matches {
        first,
        index: if merge { "merge" } else { "search" },
        found: Found::Groups { hit, buckets },
    }
}

/// The group of each row of the `ny` rows of `y` with its key and value, the
/// first row of its run in its group of `sorted`, or [`NONE`] for a row of no
/// group; and whether a run holds several rows.
fn runs(sorted: &Sorted, ny: usize) -> (Vec<u32>, bool) {
    let mut first = vec![NONE; ny];
    let mut repeated = false;
    for g in 0..ny {
        let (a, b) = sorted.range(g as u32);
        let mut s = a;
        while s < b {
            let mut e = s + 1;
            while e < b && sorted.keys[e] == sorted.keys[s] {
                e += 1;
            }
            repeated |= e - s > 1;
            for &r in &sorted.rows[s..e] {
                first[r as usize] = sorted.rows[s];
            }
            s = e;
        }
    }
    (first, repeated)
}

/// The group of `y` that each row of `x` matches, by a search of its group
/// of `y`.
fn asof_searched(
    gx: &[u32],
    ox: &[u64],
    sorted: &Sorted,
    first: &[u32],
    rule: AsOfRule,
    threads: usize,
) -> Vec<u32> {
    let mut hit = vec![NONE; gx.len()];
    crate::rules::parallel::over_parts(&mut hit, threads, |lo, part, cancel| {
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
                    *h = first[sorted.rows[a + p] as usize];
                }
            }
        }
    });
    hit
}

/// The group of `y` that each row of `x` matches, by a merge: the rows of
/// `x` sorted by group and ordered value, each range of them starting with a
/// search and stepping through its group of `y` from there.
fn asof_merged(
    gx: &[u32],
    ox: &[u64],
    sorted: &Sorted,
    first: &[u32],
    rule: AsOfRule,
    threads: usize,
) -> Vec<u32> {
    let nx = gx.len();
    let order = crate::table::sort::order(nx, 2, threads, |j| match j {
        0 => gx.iter().map(|&g| u64::from(g)).collect(),
        _ => ox.to_vec(),
    });
    let mut hit = vec![NONE; nx];
    /// The matches, which the ranges share.
    struct Out(*mut u32);
    // SAFETY: each range writes the rows of `x` of its own part of `order`,
    // a permutation of the rows.
    unsafe impl Sync for Out {}
    let out = Out(hit.as_mut_ptr());
    let out = &out;
    over_rows(nx, threads, |lo, hi, cancel| {
        // The group of the last row, and the count of the keys of its group
        // that the predicate of the rule holds for: the place that the next
        // row's search starts at.
        let mut group = NONE;
        let mut done = 0usize;
        let below = |k: u64, o: u64| {
            if rule.forward != rule.exact {
                k <= o
            } else {
                k < o
            }
        };
        for start in (lo..hi).step_by(BLOCK) {
            if cancel.load(Ordering::Relaxed) {
                return;
            }
            tick_block();
            for &i in &order[start..(start + BLOCK).min(hi)] {
                let (g, o) = (gx[i as usize], ox[i as usize]);
                if g == NONE || o >= NAN_KEY {
                    continue;
                }
                let (a, e) = sorted.range(g);
                let keys = &sorted.keys[a..e];
                if g != group {
                    group = g;
                    done = keys.partition_point(|&k| below(k, o));
                } else {
                    while done < keys.len() && below(keys[done], o) {
                        done += 1;
                    }
                }
                let at = if rule.forward {
                    Some(done).filter(|&p| p < keys.len())
                } else {
                    done.checked_sub(1)
                };
                if let Some(p) = at.filter(|&p| rule.near(keys[p], o)) {
                    // SAFETY: `i` is a row of `x`, which this range alone
                    // writes.
                    unsafe { *out.0.add(i as usize) = first[sorted.rows[a + p] as usize] };
                }
            }
        }
    });
    hit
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
/// `bounds`, matches none; the caller refuses an inverted one.
pub(super) fn points_in_intervals(
    by: Option<(&[u64], &[u64])>,
    px: &[u64],
    (sy, ey): (&[u64], &[u64]),
    bounds: Bounds,
    threads: usize,
) -> Result<Matches, JoinRefusal> {
    let (nx, ny) = (px.len(), sy.len());
    let (gy, gx) = groups(by, nx, ny, threads);
    let ends: Vec<Option<(u64, u64)>> = sy
        .iter()
        .zip(ey)
        .map(|(&s, &e)| {
            (s < NAN_KEY && e < NAN_KEY)
                .then(|| inclusive(s, e, bounds))
                .flatten()
        })
        .collect();
    let starts: Vec<u64> = ends
        .iter()
        .map(|v| v.map_or(u64::MAX, |(s, _)| s))
        .collect();
    let sorted = Sorted::of(&gy, &starts, |r| ends[r].is_some(), threads);
    drop(starts);
    let first: Vec<u32> = (0..ny as u32)
        .map(|r| {
            if gy[r as usize] != NONE && ends[r as usize].is_some() {
                r
            } else {
                NONE
            }
        })
        .collect();
    drop(gy);
    // The end of each interval in the order of `rows`, and the greatest end
    // of each node's subtree.
    let end: Vec<u64> = sorted
        .rows
        .iter()
        .map(|&r| ends[r as usize].map_or(0, |(_, e)| e))
        .collect();
    drop(ends);
    let mut max = end.clone();
    for g in 0..ny {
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
    Ok(Matches {
        first,
        index: "interval tree",
        found: Found::Lists(lists),
    })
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
/// under `bounds`, matches none; the caller refuses an inverted one.
pub(super) fn intervals_holding_points(
    by: Option<(&[u64], &[u64])>,
    (sx, ex): (&[u64], &[u64]),
    py: &[u64],
    bounds: Bounds,
    threads: usize,
) -> Result<Matches, JoinRefusal> {
    let (nx, ny) = (sx.len(), py.len());
    let (gy, gx) = groups(by, nx, ny, threads);
    let sorted = Sorted::of(&gy, py, |r| py[r] < NAN_KEY, threads);
    let first: Vec<u32> = (0..ny as u32)
        .map(|r| {
            if gy[r as usize] != NONE && py[r as usize] < NAN_KEY {
                r
            } else {
                NONE
            }
        })
        .collect();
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
        |i| span(i).map_or(0, |(lo, hi)| (hi - lo) as u32),
        |i, out| {
            if let Some((lo, hi)) = span(i) {
                out.copy_from_slice(&sorted.rows[lo..hi]);
                out.sort_unstable();
            }
        },
    )?;
    Ok(Matches {
        first,
        index: "sorted points",
        found: Found::Lists(lists),
    })
}

/// The lists of the rows of `y` of the `nx` rows of `x`: `count` of each row
/// of `x`, then `fill` of each, which writes its rows into a slice of its
/// count, on at most `threads` threads. A total above [`MAX_ROWS`] is the
/// refusal `join_rows`, and a refused allocation `join_memory`.
fn lists(
    nx: usize,
    threads: usize,
    count: impl Fn(usize) -> u32 + Sync,
    fill: impl Fn(usize, &mut [u32]) + Sync,
) -> Result<Buckets, JoinRefusal> {
    let mut offsets = vec![0u32; nx + 1];
    crate::rules::parallel::over_parts(&mut offsets[1..], threads, |lo, part, cancel| {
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
    let mut rows =
        try_vec(total as usize, 0u32, super::PAIRS).map_err(|memory| JoinRefusal::Memory {
            memory,
            rows: total,
            x_rows: nx as u64,
        })?;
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
        let m = asof(Some((&gx, &gy)), &ox, &oy, back, 1);
        assert_eq!(
            rows(&m),
            [vec![0, 3], vec![0, 3], vec![], vec![], vec![], vec![]]
        );
        assert_eq!(m.first, [0, 1, 2, 0, NONE, NONE]);
        let strict = AsOfRule {
            exact: false,
            ..back
        };
        let m = asof(Some((&gx, &gy)), &ox, &oy, strict, 1);
        assert_eq!(rows(&m)[1], [1]);
        let ahead = AsOfRule {
            forward: true,
            ..back
        };
        let m = asof(Some((&gx, &gy)), &ox, &oy, ahead, 1);
        assert_eq!(rows(&m)[..4], [vec![], vec![0, 3], vec![2], vec![1]]);
        let near = AsOfRule {
            within: Some(Within::Keys(1)),
            ..back
        };
        let m = asof(Some((&gx, &gy)), &ox, &oy, near, 1);
        assert_eq!(rows(&m)[..2], [vec![0, 3], vec![0, 3]]);
        let m = asof(Some((&[k(1)], &gy)), &[k(7)], &oy, near, 1);
        assert_eq!(rows(&m), [Vec::<u32>::new()]);
        // Without `by`, every row is of one group.
        let m = asof(None, &[k(4)], &oy, back, 1);
        assert_eq!(rows(&m), [vec![2]]);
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
        for forward in [false, true] {
            for exact in [false, true] {
                for within in [None, Some(Within::Keys(3))] {
                    let rule = AsOfRule {
                        forward,
                        exact,
                        within,
                    };
                    let want = searched(&gx, &ox, &gy, &oy, rule);
                    let (gyi, gxi) = groups(Some((&gx, &gy)), n, n, 1);
                    let sorted = Sorted::of(&gyi, &oy, |r| oy[r] < NAN_KEY, 1);
                    let m = asof(Some((&gx, &gy)), &ox, &oy, rule, 4);
                    assert_eq!(rows(&m), want, "{rule:?}");
                    let merged = asof_merged(&gxi, &ox, &sorted, &m.first, rule, 4);
                    let searched = asof_searched(&gxi, &ox, &sorted, &m.first, rule, 1);
                    assert_eq!(merged, searched, "{rule:?}");
                }
            }
        }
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
            let m = points_in_intervals(Some((&gx, &gy)), &px, (&sy, &ey), bounds, 1).unwrap();
            let want: Vec<Vec<u32>> = want.iter().map(|w| w.to_vec()).collect();
            assert_eq!(rows(&m), want, "{bounds:?}");
            let m = intervals_holding_points(Some((&gy, &gx)), (&sy, &ey), &px, bounds, 1).unwrap();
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
        let m = intervals_holding_points(None, (&sx, &ex), &py, Bounds::Closed, 1).unwrap();
        assert_eq!(
            rows(&m),
            [vec![1, 2, 4], vec![0, 2, 4], vec![], vec![], vec![]]
        );
        let m = intervals_holding_points(None, (&sx, &ex), &py, Bounds::ClosedOpen, 1).unwrap();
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
            let m = points_in_intervals(None, &px, (&sy, &ey), Bounds::Closed, 3).unwrap();
            for (i, &p) in px.iter().enumerate() {
                let want: Vec<u32> = (0..n as u32)
                    .filter(|&j| sy[j as usize] <= p && p <= ey[j as usize])
                    .collect();
                assert_eq!(m.rows_of(i), want, "n = {n}, p = {p}");
            }
        }
    }

    /// The times of the search and the merge of a backward as-of join of `x`
    /// and `y` of `n` rows each, by keys of `groups` values drawn at random
    /// and ordered values of 40 bits, `y` in random order, the least time of
    /// 3 runs on 1 and on 4 threads, as CSV, which sets [`MERGE_ROWS`] and
    /// [`MERGE_GROUP`]. A release build runs it in about two minutes:
    /// `cargo test --release -p rtemis-r8 --lib -- --ignored --nocapture
    /// times_of_the_search_and_the_merge` in `rust/`.
    #[test]
    #[ignore = "a measurement, which a release build runs"]
    fn times_of_the_search_and_the_merge() {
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
        let best = |f: &mut dyn FnMut() -> Vec<u32>| {
            let mut out = Vec::new();
            let mut ms = f64::INFINITY;
            for _ in 0..3 {
                let t = std::time::Instant::now();
                out = f();
                ms = ms.min(t.elapsed().as_secs_f64() * 1e3);
            }
            (ms, out)
        };
        println!("n,groups,threads,search_ms,merge_ms");
        for n in [100_000usize, 1_000_000, 2_000_000, 4_000_000, 10_000_000] {
            for groups in [1u64, 10, 100, 1_000, 10_000, 100_000, 1_000_000] {
                if groups as usize > n / 10 {
                    continue;
                }
                let gy: Vec<u64> = (0..n).map(|_| k((next() % groups) as i64)).collect();
                let gx: Vec<u64> = (0..n).map(|_| k((next() % groups) as i64)).collect();
                let oy: Vec<u64> = (0..n).map(|_| k((next() >> 24) as i64)).collect();
                let ox: Vec<u64> = (0..n).map(|_| k((next() >> 24) as i64)).collect();
                for threads in [1usize, 4] {
                    let (gyi, gxi) = groups_of(&gx, &gy, threads);
                    let sorted = Sorted::of(&gyi, &oy, |r| oy[r] < NAN_KEY, threads);
                    let (first, _) = runs(&sorted, n);
                    let (search, a) =
                        best(&mut || asof_searched(&gxi, &ox, &sorted, &first, rule, threads));
                    let (merge, b) =
                        best(&mut || asof_merged(&gxi, &ox, &sorted, &first, rule, threads));
                    assert_eq!(a, b);
                    println!("{n},{groups},{threads},{search:.1},{merge:.1}");
                }
            }
        }
    }

    /// The groups of `y` and of `x` by the keys `gy` and `gx`.
    fn groups_of(gx: &[u64], gy: &[u64], threads: usize) -> (Vec<u32>, Vec<u32>) {
        groups(Some((gx, gy)), gx.len(), gy.len(), threads)
    }
}
