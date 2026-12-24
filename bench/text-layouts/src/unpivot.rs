//! Case 13: an unpivot of columns of texts in the layout of offsets, by one
//! kernel of two passes ([`write()`]) over the texts of the sources, or over an
//! array of texts that the core's reshape kernels stage; and a gather by it.

use std::collections::HashMap;
use std::ops::Range;

use rtemis_r8::table::reshape::kernel::{self, Layout as Order};

use crate::layouts::{Layout, Offsets, Valid, copy};
use crate::{Case, Length, Report, THREADS};

/// A cell of a new column: its text's buffer, start, and length, and whether
/// it holds a text.
type Cell<'t> = (&'t [u8], usize, usize, bool);

/// The cell `i` of `x`.
#[inline]
fn cell(x: &Offsets, i: usize) -> Cell<'_> {
    let from = x.offsets[i] as usize;
    let len = x.offsets[i + 1] as usize - from;
    (&x.bytes, from, len, x.valid.get(i))
}

/// The cells of a new column of texts, in order over a range of its rows.
trait Cells: Sync {
    fn each<'t>(&'t self, rows: Range<usize>, f: impl FnMut(Cell<'t>));
}

/// The cells of `.1` at the positions `.0`.
struct Gathered<'c>(&'c [u32], &'c Offsets);
impl Cells for Gathered<'_> {
    fn each<'t>(&'t self, rows: Range<usize>, mut f: impl FnMut(Cell<'t>)) {
        self.0[rows]
            .iter()
            .for_each(|&p| f(cell(self.1, p as usize)));
    }
}

/// The cells that the threads staged.
struct Staged<'c>(Vec<Option<&'c str>>);
impl Cells for Staged<'_> {
    fn each<'t>(&'t self, rows: Range<usize>, mut f: impl FnMut(Cell<'t>)) {
        for t in &self.0[rows] {
            let text = t.unwrap_or("").as_bytes();
            f((text, 0, text.len(), t.is_some()));
        }
    }
}

/// The cells of the stacked columns `.0`, or of one repeated column: by a loop
/// for each order where `LOOPS`, or else by a division for each row.
struct Unpivot<'c, const LOOPS: bool>(&'c [Offsets], Order<'c>);
impl<const LOOPS: bool> Cells for Unpivot<'_, LOOPS> {
    fn each<'t>(&'t self, rows: Range<usize>, mut f: impl FnMut(Cell<'t>)) {
        let (mut r, last) = (rows.start, self.0.len() - 1);
        while r < rows.end {
            let ((i, j), left) = (self.1.place(r), rows.end - r);
            r += match self.1 {
                Order::RowMajor { k, .. } if LOOPS => {
                    let m = left.min(k - j);
                    (j..j + m).for_each(|j| f(cell(&self.0[j.min(last)], i)));
                    m
                }
                Order::ColumnMajor { n, .. } if LOOPS => {
                    let (m, c) = (left.min(n - i), &self.0[j.min(last)]);
                    (i..i + m).for_each(|i| f(cell(c, i)));
                    m
                }
                _ => {
                    f(cell(&self.0[j.min(last)], i));
                    1
                }
            };
        }
    }
}

/// The column of `len` cells: a pass writes the ends of the texts from the
/// start of each thread's rows, and the valid bits in whole words; the next
/// copies the bytes and adds each range's start.
fn write(len: usize, threads: usize, cells: &impl Cells) -> Offsets {
    let per = len.div_ceil(64).div_ceil(threads).max(1) * 64;
    let rows = |part: usize| part * per..(part * per + per).min(len);
    let (mut offsets, mut words) = (vec![0i64; len + 1], vec![0u64; len.div_ceil(64)]);
    let mut sizes = vec![0; len.div_ceil(per)];
    std::thread::scope(|s| {
        let parts = offsets[1..].chunks_mut(per).zip(words.chunks_mut(per / 64));
        for (p, ((ends, words), size)) in parts.zip(&mut sizes).enumerate() {
            s.spawn(move || {
                let (mut sum, mut c) = (0, 0);
                cells.each(rows(p), |(_, _, len, valid)| {
                    sum += len;
                    ends[c] = sum as i64;
                    words[c / 64] |= u64::from(valid) << (c % 64);
                    c += 1;
                });
                *size = sum;
            });
        }
    });
    let mut bytes = vec![0u8; sizes.iter().sum()];
    std::thread::scope(|s| {
        let (mut rest, mut base) = (&mut bytes[..], 0);
        for (p, (ends, &size)) in offsets[1..].chunks_mut(per).zip(&sizes).enumerate() {
            let (out, next) = rest.split_at_mut(size);
            rest = next;
            s.spawn(move || {
                let (mut to, mut c) = (0, 0);
                cells.each(rows(p), |(text, from, len, _)| {
                    copy(out, to, text, from, len);
                    to += len;
                    ends[c] += base;
                    c += 1;
                });
            });
            base += size as i64;
        }
    });
    let valid = Valid(Some(words));
    Offsets {
        offsets,
        bytes,
        valid,
    }
}

/// Times each route for `rows` new cells, of 10 and of 100 stacked columns.
pub fn run(rows: usize, runs: usize, ms: f64) {
    for (length, case) in [(Length::Short, "short"), (Length::Mixed, "mixed")] {
        let x = Case::new(length, rows, rows, true, false).x;
        let results = HashMap::new();
        let mut r = Report {
            case,
            runs,
            ms,
            results,
        };
        let hash = |i: &u32| i.wrapping_mul(0x9e37_79b9) >> 31 == 0;
        let half: Vec<u32> = (0..rows as u32).filter(hash).collect();
        for t in THREADS {
            let op = "gather, half";
            r.column(op, "prototype", t, || x.gather(&half, t));
            r.column(op, "kernel", t, || {
                write(half.len(), t, &Gathered(&half, &x))
            });
        }
        for (what, m, k) in [("stack", 10, 10), ("stack", 100, 100), ("repeat", 1, 10)] {
            let n = rows / k;
            let part = |j| Offsets::of((j * n..j * n + n).map(|i| x.get(i)));
            let cs = &(0..m).map(part).collect::<Vec<Offsets>>()[..];
            let (by_rows, by_columns) = (Order::RowMajor { n, k }, Order::ColumnMajor { n, k });
            for (order, by) in [(by_rows, "rows"), (by_columns, "columns")] {
                let op = &format!("{what} {k}, by {by}");
                let staged = |t| {
                    let texts: Vec<Option<&str>> = (0..m * n).map(|i| x.get(i)).collect();
                    let sources: Vec<&[_]> = texts.chunks(n).collect();
                    let mut out = vec![None; rows];
                    match m {
                        1 => kernel::repeat(sources[0], order, &mut out, t),
                        _ => kernel::values(&sources, order, &mut out, t),
                    }
                    write(rows, t, &Staged(out))
                };
                let (place, loops) = (Unpivot::<false>(cs, order), Unpivot::<true>(cs, order));
                for t in THREADS {
                    r.column(op, "kernel, place", t, || write(rows, t, &place));
                    r.column(op, "kernel, loops", t, || write(rows, t, &loops));
                    r.column(op, "staged", t, || staged(t));
                }
            }
        }
    }
}
