//! The distribution of a column as a plot of block characters in the header of a
//! table's print, as wide as the column. A plot shows a shape and states no number, so
//! it reads [`SAMPLED`] rows of a longer column.

use std::borrow::Cow;
use std::collections::HashMap;

use crate::access::Access;
use crate::ir::FieldType;

/// The most rows that a plot reads. A bin with a fifth of the rows then has a standard
/// error of 2% of its count, below the 6% of the tallest bar that a step stands for.
pub(crate) const SAMPLED: usize = 10_000;
/// The most distinct texts that have bars.
const MOST_TEXTS: usize = 20;
/// The blocks of 1 to 8 eighths of a line, from below.
pub(crate) const BLOCKS: [char; 8] = ['▁', '▂', '▃', '▄', '▅', '▆', '▇', '█'];
/// The characters of ASCII from the lightest to the darkest.
const SHADES: [char; 7] = ['.', ':', '-', '=', '+', '*', '#'];

/// `rows -> positions`: the rows that a plot reads of a column of `n` rows: every one up
/// to [`SAMPLED`], and otherwise one of each of as many equal parts, at an offset that
/// the part's number gives. A sorted column is covered, a pattern that repeats in the
/// rows is not followed, and one table gives one plot.
pub(crate) fn sampled(n: usize) -> Vec<usize> {
    if n <= SAMPLED {
        return (0..n).collect();
    }
    let start = |k: usize| (k as u128 * n as u128 / SAMPLED as u128) as usize;
    (0..SAMPLED)
        .map(|k| start(k) + (mixed(k as u64) % (start(k + 1) - start(k)) as u64) as usize)
        .collect()
}

/// The output `k` of the generator SplitMix64 of the seed 0.
pub(crate) fn mixed(k: u64) -> u64 {
    let x = (k + 1).wrapping_mul(0x9e37_79b9_7f4a_7c15);
    let x = (x ^ (x >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
    let x = (x ^ (x >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
    x ^ (x >> 31)
}

/// `(type, cells, rows, width) -> lines`: the plot of the cells at `rows` of a column of
/// the type `ty`, in lines of `width` characters from the top: two of blocks, or one of
/// ASCII where `unicode` does not hold. Bars narrower than the column stand at its right
/// where `right` holds, as its cells do. Each count above 0 shows at least the lowest
/// mark. An empty line stands for a line without a mark: that of a column without a
/// present cell, of texts that are distinct or many, and of a type without a
/// distribution.
pub(crate) fn plot<'a, A: Access<'a>>(
    ty: &FieldType,
    cells: A,
    rows: &[usize],
    width: usize,
    right: bool,
    unicode: bool,
) -> Vec<String> {
    let present = || {
        rows.iter()
            .map(|&i| cells.item(i))
            .filter(|x| !x.is_absent())
    };
    let factor =
        (ty.factor_parts()).and_then(|(levels, ordered)| cells.factor(levels, ordered).ok());
    let bars = match (ty, &factor) {
        (FieldType::Double(_), _) => {
            by_position(present().filter_map(|x| x.double().ok()).collect(), width)
        }
        (FieldType::Integer(_), _) => {
            by_value(present().filter_map(|x| x.integer().ok()).collect(), width)
        }
        (FieldType::Date, _) => by_value(present().filter_map(|x| x.date().ok()).collect(), width),
        (FieldType::Posixct { .. } | FieldType::PosixctOpen { .. }, _) => {
            let micros = present().filter_map(|x| x.datetime().ok());
            by_position(micros.map(|x| x as f64).collect(), width)
        }
        (FieldType::CivilDatetime, _) => {
            let micros = present().filter_map(|x| x.civil_datetime().ok());
            by_position(micros.map(|x| x as f64).collect(), width)
        }
        (FieldType::Logical, _) => {
            let mut counts = [0; 2];
            for x in present().filter_map(|x| x.logical().ok()) {
                counts[usize::from(x)] += 1;
            }
            by_level(&counts, width)
        }
        (FieldType::Character(_), _) => {
            let mut count: HashMap<Cow<'a, str>, usize> = HashMap::new();
            for x in present().filter_map(|x| x.character().ok()) {
                *count.entry(x).or_default() += 1;
                if count.len() > MOST_TEXTS {
                    break;
                }
            }
            let mut texts: Vec<_> = count.into_iter().collect();
            texts.sort_by(|a, b| b.1.cmp(&a.1).then_with(|| a.0.cmp(&b.0)));
            let counts: Vec<usize> = texts.into_iter().map(|(_, n)| n).collect();
            match counts.first() {
                Some(2..) if counts.len() <= MOST_TEXTS => by_level(&counts, width),
                _ => Bars::default(),
            }
        }
        (_, Some(f)) => {
            let mut counts = vec![0; f.levels.len()];
            for &i in rows {
                let mut code = [0];
                f.codes.read(i, &mut code);
                let at = usize::try_from(code[0]).ok().and_then(|c| c.checked_sub(1));
                if let Some(count) = at.and_then(|at| counts.get_mut(at)) {
                    *count += 1;
                }
            }
            by_level(&counts, width)
        }
        _ => Bars::default(),
    };
    bars.lines(width, right, unicode)
}

/// `(counts, unicode) -> line`: a bar for each count, in a line of blocks, or of ASCII
/// where `unicode` does not hold. A count above 0 shows at least the lowest mark.
pub(crate) fn bar_line(counts: &[u64], unicode: bool) -> String {
    let counts: Vec<usize> = counts.iter().map(|&n| n as usize).collect();
    let bars = Bars {
        counts,
        is_cut: false,
    };
    let width = bars.counts.len();
    bars.in_lines(1, width, false, unicode).concat()
}

/// The lines of a sensitive column, which is not read.
pub(crate) fn withheld(unicode: bool) -> Vec<String> {
    let mut lines = vec![String::new(); usize::from(unicode)];
    lines.push("<sensitive>".to_string());
    lines
}

/// The count that each character of a line stands for, and whether levels are left out
/// after them, which `…` marks.
#[derive(Default)]
struct Bars {
    counts: Vec<usize>,
    is_cut: bool,
}

/// One bin for each character, over the range of the finite numbers `x`.
fn by_position(mut x: Vec<f64>, width: usize) -> Bars {
    x.retain(|x| x.is_finite());
    let lo = x.iter().copied().fold(f64::INFINITY, f64::min);
    let hi = x.iter().copied().fold(f64::NEG_INFINITY, f64::max);
    let mut counts = vec![0; width];
    // The halves keep the difference of two numbers near the largest double finite.
    let range = hi / 2.0 - lo / 2.0;
    for x in &x {
        let at = (x / 2.0 - lo / 2.0) / range * width as f64;
        counts[(at as usize).min(width - 1)] += 1;
    }
    if range == 0.0 {
        counts = vec![x.len(); width];
    }
    Bars {
        counts,
        is_cut: false,
    }
}

/// Bars that each stand for as many whole numbers as the others, so that no bar is
/// taller for holding one value more; the last can reach past the range.
fn by_value(x: Vec<i64>, width: usize) -> Bars {
    let (Some(&lo), Some(&hi)) = (x.iter().min(), x.iter().max()) else {
        return Bars::default();
    };
    let span = hi.abs_diff(lo) + 1;
    let values = span.div_ceil(width as u64);
    let mut counts = vec![0; span.div_ceil(values) as usize];
    for x in x {
        counts[(x.abs_diff(lo) / values) as usize] += 1;
    }
    let wide = width / counts.len();
    let counts = counts
        .into_iter()
        .flat_map(|n| std::iter::repeat_n(n, wide));
    Bars {
        counts: counts.collect(),
        is_cut: false,
    }
}

/// A bar for each level, all of one width with a blank between two. Where they do not
/// fit, the most frequent levels have one, in the order of the levels.
fn by_level(counts: &[usize], width: usize) -> Bars {
    let fit = width.div_ceil(2);
    let is_cut = counts.len() > fit;
    let mut at: Vec<usize> = (0..counts.len()).collect();
    if is_cut {
        // The mark of the cut takes the place of a bar.
        at.sort_by_key(|&i| std::cmp::Reverse(counts[i]));
        at.truncate((width / 2).max(1));
        at.sort_unstable();
    }
    let wide = match at.len() {
        0 => return Bars::default(),
        _ if is_cut => 1,
        n => (width + 1) / n - 1,
    };
    let bar = |i: usize| std::iter::repeat_n(counts[i], wide).chain([0]);
    let mut counts: Vec<usize> = at.into_iter().flat_map(bar).collect();
    if !is_cut {
        counts.pop();
    }
    Bars { counts, is_cut }
}

impl Bars {
    fn lines(&self, width: usize, right: bool, unicode: bool) -> Vec<String> {
        self.in_lines(if unicode { 2 } else { 1 }, width, right, unicode)
    }

    /// The bars in `height` lines.
    fn in_lines(&self, height: usize, width: usize, right: bool, unicode: bool) -> Vec<String> {
        let most = self.counts.iter().copied().max().unwrap_or(0);
        if most == 0 {
            return vec![String::new(); height];
        }
        let marks = if unicode { &BLOCKS[..] } else { &SHADES };
        let steps = height * marks.len();
        let line = |below: usize| {
            let mark = |&n: &usize| match (n * steps).div_ceil(most).saturating_sub(below) {
                0 => ' ',
                step => marks[step.min(marks.len()) - 1],
            };
            let mut line: String = self.counts.iter().take(width).map(mark).collect();
            if self.is_cut && below == 0 && width > 1 {
                line = line.chars().take(width - 1).collect();
                line.push(if unicode { '…' } else { '~' });
            }
            match right {
                true => format!("{line:>width$}"),
                false => format!("{line:<width$}"),
            }
        };
        (0..height).rev().map(|k| line(k * marks.len())).collect()
    }
}
