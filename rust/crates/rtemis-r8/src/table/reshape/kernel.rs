//! The kernels of the long form: the cells of a table written in the order of
//! [`super::unpivot()`], each row of `x` giving its `k` rows together, in the
//! order of the stacked columns. A row of the long form is `i * k + j`, the
//! row `i` of `x` and the stacked column `j`; with `drop_missing`, the result
//! holds the rows that [`super::Unpivoted::kept`] lists, in order.
//!
//! A host calls the kernels with the arrays that it holds, and writes the
//! cells that it holds otherwise, such as R's texts, in the same order.
//! Each kernel writes each row's `k` cells as one array of a length fixed at
//! compile time where `k` is at most 16, and by tiles of rows above, which a
//! measurement put within 5% of the copy of whole columns for 3 and 10
//! columns (`notes.md` of the reshape plan, "The long form's order of rows").
//! The rows of `x` are split among the call's threads, each writing its own
//! part of the result, so that the result is the same for any number of
//! threads.
//!
//! spec: R8/reshape#the-long-form

use std::sync::atomic::{AtomicBool, Ordering};

use crate::progress::tick_block;
use crate::rules::parallel::over_rows;

/// The rows of `x` between two checks of the cancel flag and two ticks of
/// progress.
const BLOCK: usize = 4096;

/// The rows of a tile, where each row's cells are more than 16.
const TILE: usize = 256;

/// The start of an output that the ranges of rows share.
struct Start<T>(*mut T);

// SAFETY: each range writes the elements of its own rows alone, and the
// ranges of one call do not overlap.
unsafe impl<T: Send> Sync for Start<T> {}

/// `f` of the ranges of the `n` rows of `x`, each with its part of `out`,
/// `width` elements for each row, on at most `threads` threads.
fn over_row_parts<T: Send>(
    out: &mut [T],
    n: usize,
    width: usize,
    threads: usize,
    f: impl Fn(usize, &mut [T], &AtomicBool) + Sync,
) {
    assert_eq!(
        out.len(),
        n * width,
        "the output holds `width` cells for each row"
    );
    let start = Start(out.as_mut_ptr());
    let start = &start;
    over_rows(n, threads, |lo, hi, cancel| {
        // SAFETY: `lo * width..hi * width` lies within `out`, which outlives
        // the call, and no other range reads or writes it.
        let part =
            unsafe { std::slice::from_raw_parts_mut(start.0.add(lo * width), (hi - lo) * width) };
        f(lo, part, cancel);
    });
}

/// Repeats each element of `src` `k` times into `out`, of `src.len() * k`
/// elements: `out[i * k + j]` is `src[i]`. The cells of a repeated column.
pub fn repeat_each<T: Copy + Send + Sync>(src: &[T], k: usize, out: &mut [T], threads: usize) {
    fn fixed<T: Copy, const K: usize>(src: &[T], part: &mut [T]) {
        for (o, &v) in part.as_chunks_mut::<K>().0.iter_mut().zip(src) {
            *o = [v; K];
        }
    }
    if k == 0 {
        return;
    }
    over_row_parts(out, src.len(), k, threads, |lo, part, cancel| {
        for (b, chunk) in part.chunks_mut(BLOCK * k).enumerate() {
            if cancel.load(Ordering::Relaxed) {
                return;
            }
            tick_block();
            let at = lo + b * BLOCK;
            let src = &src[at..at + chunk.len() / k];
            macro_rules! by_k {
                ($($n:literal),*) => {
                    match k {
                        $($n => fixed::<T, $n>(src, chunk),)*
                        _ => {
                            for (o, &v) in chunk.chunks_exact_mut(k).zip(src) {
                                o.fill(v);
                            }
                        }
                    }
                };
            }
            by_k!(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16);
        }
    });
}

/// Writes the cells of `sources`, `k` columns of one length, row by row into
/// `out`: `out[i * k + j]` is `sources[j][i]`. The cells of a value column.
pub fn interleave<T: Copy + Send + Sync>(sources: &[&[T]], out: &mut [T], threads: usize) {
    interleave_by(sources, out, threads, |_, v| v);
}

/// [`interleave`] of the codes of factors, each code mapped to the levels of
/// the value column by the map of its stacked column ([`recode()`]).
pub fn interleave_codes(sources: &[&[i32]], maps: &[&[i32]], out: &mut [i32], threads: usize) {
    interleave_by(sources, out, threads, |j, c| recode(maps[j], c));
}

/// The code of the value column of the code `c` of a stacked column, whose
/// map `map` gives the code in the value column's levels of each of its
/// codes, from 1. A code outside its levels, R's missing code included, stays
/// as it is.
#[inline(always)]
pub fn recode(map: &[i32], c: i32) -> i32 {
    match usize::try_from(c.wrapping_sub(1)) {
        Ok(i) if i < map.len() => map[i],
        _ => c,
    }
}

/// [`interleave`] with each cell of the stacked column `j` given by
/// `f(j, cell)`.
fn interleave_by<T: Copy + Send + Sync>(
    sources: &[&[T]],
    out: &mut [T],
    threads: usize,
    f: impl Fn(usize, T) -> T + Sync,
) {
    #[inline(always)]
    fn fixed<T: Copy, const K: usize>(
        sources: &[&[T]],
        lo: usize,
        part: &mut [T],
        f: &impl Fn(usize, T) -> T,
    ) {
        let cs: [&[T]; K] = std::array::from_fn(|j| &sources[j][lo..]);
        for (i, o) in part.as_chunks_mut::<K>().0.iter_mut().enumerate() {
            *o = std::array::from_fn(|j| f(j, cs[j][i]));
        }
    }
    fn tiled<T: Copy>(sources: &[&[T]], lo: usize, part: &mut [T], f: &impl Fn(usize, T) -> T) {
        let k = sources.len();
        let rows = part.len() / k;
        let mut t0 = 0;
        while t0 < rows {
            let t1 = (t0 + TILE).min(rows);
            for (j, c) in sources.iter().enumerate() {
                for i in t0..t1 {
                    part[i * k + j] = f(j, c[lo + i]);
                }
            }
            t0 = t1;
        }
    }
    let k = sources.len();
    if k == 0 {
        return;
    }
    let n = sources[0].len();
    over_row_parts(out, n, k, threads, |lo, part, cancel| {
        for (b, chunk) in part.chunks_mut(BLOCK * k).enumerate() {
            if cancel.load(Ordering::Relaxed) {
                return;
            }
            tick_block();
            let at = lo + b * BLOCK;
            macro_rules! by_k {
                ($($n:literal),*) => {
                    match k {
                        $($n => fixed::<T, $n>(sources, at, chunk, &f),)*
                        _ => tiled(sources, at, chunk, &f),
                    }
                };
            }
            by_k!(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16);
        }
    });
}

/// Writes the codes of the names column into `out`, of `n * k` elements: the
/// code of the stacked column of each row, from 1, as R numbers the levels of
/// a factor: `out[i * k + j]` is `j + 1`.
pub fn codes(k: usize, out: &mut [i32], threads: usize) {
    if k == 0 {
        return;
    }
    // The codes repeat every `k` cells: a pattern of `BLOCK` rows, or of the
    // rows of `x` where they are fewer, copied.
    let n = out.len() / k;
    if n == 0 {
        return;
    }
    let pattern: Vec<i32> = (0..BLOCK.min(n) * k).map(|c| (c % k) as i32 + 1).collect();
    over_row_parts(out, n, k, threads, |_, part, cancel| {
        for chunk in part.chunks_mut(pattern.len()) {
            if cancel.load(Ordering::Relaxed) {
                return;
            }
            tick_block();
            chunk.copy_from_slice(&pattern[..chunk.len()]);
        }
    });
}

/// `$body` with the constant `$K` set to `$k` where `$k` is 1 to 16, so that
/// a division by `k` compiles to a multiplication and a shift, and to 0
/// otherwise, where the kernel divides by `k` at run time.
macro_rules! with_k {
    ($k:expr, $K:ident => $body:expr) => {
        match $k {
            1 => {
                const $K: usize = 1;
                $body
            }
            2 => {
                const $K: usize = 2;
                $body
            }
            3 => {
                const $K: usize = 3;
                $body
            }
            4 => {
                const $K: usize = 4;
                $body
            }
            5 => {
                const $K: usize = 5;
                $body
            }
            6 => {
                const $K: usize = 6;
                $body
            }
            7 => {
                const $K: usize = 7;
                $body
            }
            8 => {
                const $K: usize = 8;
                $body
            }
            9 => {
                const $K: usize = 9;
                $body
            }
            10 => {
                const $K: usize = 10;
                $body
            }
            11 => {
                const $K: usize = 11;
                $body
            }
            12 => {
                const $K: usize = 12;
                $body
            }
            13 => {
                const $K: usize = 13;
                $body
            }
            14 => {
                const $K: usize = 14;
                $body
            }
            15 => {
                const $K: usize = 15;
                $body
            }
            16 => {
                const $K: usize = 16;
                $body
            }
            _ => {
                const $K: usize = 0;
                $body
            }
        }
    };
}

/// `K` where it is not 0, and `k` otherwise: the width of a row of `x` in the
/// long form, a constant where [`with_k`] gives one.
#[inline(always)]
fn width<const K: usize>(k: usize) -> usize {
    if K == 0 { k } else { K }
}

/// [`repeat_each`] at the rows `at` of the long form, each `i * k + j`:
/// `out[r]` is `src[at[r] / k]`.
pub fn repeat_at<T: Copy + Send + Sync>(
    src: &[T],
    k: usize,
    at: &[u32],
    out: &mut [T],
    threads: usize,
) {
    fn by<T: Copy, const K: usize>(src: &[T], k: usize, at: &[u32], out: &mut [T]) {
        let k = width::<K>(k);
        for (o, &p) in out.iter_mut().zip(at) {
            *o = src[p as usize / k];
        }
    }
    over_row_parts(out, at.len(), 1, threads, |lo, part, cancel| {
        for (b, chunk) in part.chunks_mut(BLOCK).enumerate() {
            if cancel.load(Ordering::Relaxed) {
                return;
            }
            tick_block();
            let at = &at[lo + b * BLOCK..];
            with_k!(k, K => by::<_, K>(src, k, at, chunk));
        }
    });
}

/// [`interleave`] at the rows `at` of the long form: `out[r]` is
/// `sources[at[r] % k][at[r] / k]`.
pub fn interleave_at<T: Copy + Send + Sync>(
    sources: &[&[T]],
    at: &[u32],
    out: &mut [T],
    threads: usize,
) {
    interleave_at_by(sources, at, out, threads, |_, v| v);
}

/// [`interleave_codes`] at the rows `at` of the long form.
pub fn interleave_codes_at(
    sources: &[&[i32]],
    maps: &[&[i32]],
    at: &[u32],
    out: &mut [i32],
    threads: usize,
) {
    interleave_at_by(sources, at, out, threads, |j, c| recode(maps[j], c));
}

/// [`interleave_at`] with each cell of the stacked column `j` given by
/// `f(j, cell)`.
fn interleave_at_by<T: Copy + Send + Sync>(
    sources: &[&[T]],
    at: &[u32],
    out: &mut [T],
    threads: usize,
    f: impl Fn(usize, T) -> T + Sync,
) {
    #[inline(always)]
    fn by<T: Copy, const K: usize>(
        sources: &[&[T]],
        at: &[u32],
        out: &mut [T],
        f: &impl Fn(usize, T) -> T,
    ) {
        let k = width::<K>(sources.len());
        for (o, &p) in out.iter_mut().zip(at) {
            let p = p as usize;
            let j = p % k;
            *o = f(j, sources[j][p / k]);
        }
    }
    let k = sources.len();
    over_row_parts(out, at.len(), 1, threads, |lo, part, cancel| {
        for (b, chunk) in part.chunks_mut(BLOCK).enumerate() {
            if cancel.load(Ordering::Relaxed) {
                return;
            }
            tick_block();
            let at = &at[lo + b * BLOCK..];
            with_k!(k, K => by::<_, K>(sources, at, chunk, &f));
        }
    });
}

/// [`codes`] at the rows `at` of the long form: `out[r]` is `at[r] % k + 1`.
pub fn codes_at(k: usize, at: &[u32], out: &mut [i32], threads: usize) {
    fn by<const K: usize>(k: usize, at: &[u32], out: &mut [i32]) {
        let k = width::<K>(k);
        for (o, &p) in out.iter_mut().zip(at) {
            *o = (p as usize % k) as i32 + 1;
        }
    }
    over_row_parts(out, at.len(), 1, threads, |lo, part, cancel| {
        for (b, chunk) in part.chunks_mut(BLOCK).enumerate() {
            if cancel.load(Ordering::Relaxed) {
                return;
            }
            tick_block();
            let at = &at[lo + b * BLOCK..];
            with_k!(k, K => by::<K>(k, at, chunk));
        }
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The long form of `sources` by the definition, cell by cell.
    fn by_definition(sources: &[Vec<f64>]) -> Vec<f64> {
        let k = sources.len();
        let n = sources[0].len();
        (0..n * k).map(|r| sources[r % k][r / k]).collect()
    }

    #[test]
    fn every_width_and_thread_count_writes_the_cells_by_the_definition() {
        // Widths of the fixed lengths and of tiles; rows across blocks and
        // threads.
        for k in [1usize, 2, 3, 7, 16, 17, 40] {
            for n in [0usize, 1, 5, 4097, 70_000] {
                let sources: Vec<Vec<f64>> = (0..k)
                    .map(|j| (0..n).map(|i| (i * 100 + j) as f64).collect())
                    .collect();
                let want = by_definition(&sources);
                let refs: Vec<&[f64]> = sources.iter().map(Vec::as_slice).collect();
                let ids: Vec<i32> = (0..n as i32).collect();
                for threads in [1, 4] {
                    let mut out = vec![0.0; n * k];
                    interleave(&refs, &mut out, threads);
                    assert_eq!(out, want, "k = {k}, n = {n}, threads = {threads}");
                    let mut rep = vec![0i32; n * k];
                    repeat_each(&ids, k, &mut rep, threads);
                    assert!(rep.iter().enumerate().all(|(r, &v)| v as usize == r / k));
                    let mut c = vec![0i32; n * k];
                    codes(k, &mut c, threads);
                    assert!(c.iter().enumerate().all(|(r, &v)| v as usize == r % k + 1));
                    // The kernels at rows, at two rows of every three: the
                    // widths 1 to 16 as constants, and 17 and 40 at run time.
                    let at: Vec<u32> = (0..(n * k) as u32).filter(|r| r % 3 != 1).collect();
                    let mut v = vec![0.0; at.len()];
                    interleave_at(&refs, &at, &mut v, threads);
                    assert!(at.iter().zip(&v).all(|(&r, &x)| x == want[r as usize]));
                    let mut rep = vec![0i32; at.len()];
                    repeat_at(&ids, k, &at, &mut rep, threads);
                    assert!(
                        at.iter()
                            .zip(&rep)
                            .all(|(&r, &x)| x as usize == r as usize / k)
                    );
                    let mut c = vec![0i32; at.len()];
                    codes_at(k, &at, &mut c, threads);
                    assert!(
                        at.iter()
                            .zip(&c)
                            .all(|(&r, &x)| x as usize == r as usize % k + 1)
                    );
                }
            }
        }
    }

    #[test]
    fn the_kernels_at_rows_write_those_rows_alone() {
        let sources = [vec![1.0, 2.0, 3.0], vec![10.0, 20.0, 30.0]];
        let refs: Vec<&[f64]> = sources.iter().map(Vec::as_slice).collect();
        // Rows 0 to 5 of the long form are (0, 0), (0, 1), (1, 0), ...
        let at = [1u32, 2, 5];
        let mut v = vec![0.0; 3];
        interleave_at(&refs, &at, &mut v, 1);
        assert_eq!(v, [10.0, 2.0, 30.0]);
        let mut r = vec![0i32; 3];
        repeat_at(&[7, 8, 9], 2, &at, &mut r, 1);
        assert_eq!(r, [7, 8, 9]);
        let mut c = vec![0i32; 3];
        codes_at(2, &at, &mut c, 1);
        assert_eq!(c, [2, 1, 2]);
    }

    #[test]
    fn the_codes_of_factors_map_to_the_levels_of_the_value_column() {
        // Levels `a`, `b` and `b`, `c`, combined as `a`, `b`, `c`; R's missing
        // code and a code outside the levels stay.
        let f = [1, 2, i32::MIN];
        let g = [2, 1, 9];
        let maps: [&[i32]; 2] = [&[1, 2], &[2, 3]];
        let sources: [&[i32]; 2] = [&f, &g];
        for threads in [1, 4] {
            let mut out = vec![0i32; 6];
            interleave_codes(&sources, &maps, &mut out, threads);
            assert_eq!(out, [1, 3, 2, 2, i32::MIN, 9]);
        }
        let mut out = vec![0i32; 2];
        interleave_codes_at(&sources, &maps, &[1, 4], &mut out, 1);
        assert_eq!(out, [3, i32::MIN]);
    }
}
