//! The kinds that `"smart"` decides from samples of a column's cells.
//!
//! A CSV file is sampled at 100 places spaced evenly by byte, 100 rows at each,
//! with its first and last rows; a file of at most 10,000 rows is sampled whole.
//! A place starts at a line end and is taken where its rows split and each has the
//! header's width; otherwise the next line end is tried, up to 10 times. Where fewer
//! than half of the places are taken, the sample is the first 10,000 rows. The
//! stored cells of a Parquet file are sampled at the same places by row index.
//!
//! spec: R8/io#the-crate

use crate::csv::{Cell, Csv, Rows};
use crate::read::{ColumnSpec, Kind, ReadOptions, Scalar};
use crate::text;
use rtemis_r8::civil::Zone;

/// The places of a file.
const PLACES: usize = 100;

/// The rows of a place.
const PLACE_ROWS: usize = 100;

/// The line ends tried for the start of a place.
const TRIES: usize = 10;

/// The most rows of a file that is sampled whole, and of the sample where too few
/// places are taken.
const ALL: usize = 10_000;

/// The fewest sampled cells, other than missing ones, on which a kind is decided.
const FEWEST: u64 = 10;

/// The places of a CSV file that a sample took.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Places {
    /// The places taken.
    pub taken: usize,
    /// The places tried.
    pub of: usize,
}

impl Places {
    /// Whether the sample is the first rows of the file, since fewer than half of
    /// the places were taken.
    pub fn first_rows(&self) -> bool {
        self.taken < self.of / 2
    }
}

/// The counts of the sampled cells of a column, by the kinds they fit.
#[derive(Debug, Clone, Default)]
pub(crate) struct Decider {
    /// The cells that are not missing.
    pub sampled: u64,
    logical: u64,
    /// Numbers, limits included.
    numbers: u64,
    /// Whole numbers in the domain of R8's integers.
    integers: u64,
    limits: u64,
    dates: u64,
    datetimes: u64,
    civils: u64,
    /// Whether a cell is a number of the declared grammar alone.
    pub marked: bool,
}

impl Decider {
    /// Counts a sampled cell. A missing code is left out; a text of `recode` counts
    /// as the kind of its value. A text without an offset counts as a civil
    /// date-time where `zone` is `None`, and as a date-time where the zone shows
    /// it once.
    pub fn add(&mut self, spec: &ColumnSpec, t: &str, zone: Option<&Zone>) {
        if spec
            .missing
            .iter()
            .chain(&spec.missing_here)
            .any(|m| m == t)
        {
            return;
        }
        self.sampled += 1;
        if let Some((_, v)) = spec.recode.iter().find(|(from, _)| from == t) {
            match v {
                Scalar::Logical(_) => self.logical += 1,
                Scalar::Integer(_) => {
                    self.numbers += 1;
                    self.integers += 1;
                }
                Scalar::Double(_) => self.numbers += 1,
                Scalar::Date(_) => self.dates += 1,
                Scalar::DateTime(_) => self.datetimes += 1,
                Scalar::Civil(_) => self.civils += 1,
                Scalar::Text(_) => {}
            }
            return;
        }
        let t = text::trimmed(t);
        if text::logical(t).is_some() {
            self.logical += 1;
        } else if text::integer(t, false).is_some() {
            self.numbers += 1;
            self.integers += 1;
        } else if text::double(t, false).is_some() {
            // `NaN` and the infinite values among them.
            self.numbers += 1;
        } else if text::limit(t).is_some() {
            self.numbers += 1;
            self.limits += 1;
        } else if text::date(t).is_some() {
            self.dates += 1;
        } else if text::datetime(t).is_some() {
            self.datetimes += 1;
        } else if let Some(c) = text::clock(t) {
            match zone {
                None => self.civils += 1,
                Some(z) if z.instant(c).is_ok() => self.datetimes += 1,
                Some(_) => {}
            }
        } else if text::marks_identifier(t) {
            self.marked = true;
        }
    }

    /// The kind decided, and the sampled cells that fit it: the first of logical,
    /// number, date, date-time, and civil date-time that 90% of the sampled cells fit, and text
    /// otherwise or where a cell marks identifiers. A number is an integer where
    /// every one is a whole number in R8's domain and none is a limit. A column of
    /// fewer than 10 sampled cells is [`Kind::Infer`], which reads every cell.
    pub fn decision(&self) -> (Kind, u64) {
        if self.sampled < FEWEST {
            return (Kind::Infer, 0);
        }
        if self.marked {
            return (Kind::Text, 0);
        }
        let number = if self.integers == self.numbers && self.limits == 0 {
            Kind::Integer
        } else {
            Kind::Double
        };
        for (fits, kind) in [
            (self.logical, Kind::Logical),
            (self.numbers, number),
            (self.dates, Kind::Date),
            (self.datetimes, Kind::DateTime),
            (self.civils, Kind::Civil),
        ] {
            if fits * 10 >= self.sampled * 9 {
                return (kind, fits);
            }
        }
        (Kind::Text, 0)
    }
}

/// The counts of the sampled rows of a CSV file, for each column whose kind is
/// [`Kind::Smart`], and the places taken; `None` where the file was sampled whole.
pub(crate) fn sample_csv(
    csv: &Csv<'_>,
    specs: &[ColumnSpec],
    options: &ReadOptions,
) -> (Vec<Decider>, Option<Places>) {
    let width = csv.header().len();
    let mut deciders = vec![Decider::default(); specs.len()];
    let feed = |cells: &[Cell<'_>], deciders: &mut [Decider]| {
        for ((spec, cell), d) in specs.iter().zip(cells).zip(deciders.iter_mut()) {
            if spec.kind == Kind::Smart {
                d.add(spec, &cell.text(), options.zone.as_ref());
            }
        }
    };
    let mut cells = Vec::new();
    let mut rows = csv.rows();
    let mut n = 0;
    while n <= ALL && matches!(rows.next(&mut cells), Ok(true)) {
        n += 1;
    }
    if n <= ALL || options.every_cell {
        each_row(csv.rows(), usize::MAX, width, |c| feed(c, &mut deciders));
        return (deciders, None);
    }
    let (text, start) = csv.body();
    let b = text.as_bytes();
    let len = b.len() - start;
    let last = last_rows(b, start, PLACE_ROWS);
    let mut taken = Vec::new();
    let mut after = start;
    for k in 0..PLACES {
        let mut at = match k {
            0 => start,
            k if k == PLACES - 1 => last,
            k => next_line(b, start + k * len / PLACES),
        }
        .max(after);
        for _ in 0..TRIES {
            if at >= b.len() {
                break;
            }
            if let Some(end) = place(csv.rows_at(at), width) {
                taken.push(at);
                after = end;
                break;
            }
            at = next_line(b, at);
        }
    }
    let places = Places {
        taken: taken.len(),
        of: PLACES,
    };
    if places.first_rows() {
        each_row(csv.rows(), ALL, width, |c| feed(c, &mut deciders));
    } else {
        for at in taken {
            each_row(csv.rows_at(at), PLACE_ROWS, width, |c| {
                feed(c, &mut deciders)
            });
        }
    }
    (deciders, Some(places))
}

/// Calls `f` with each of the first `most` rows of the header's width; a malformed
/// row ends the rows.
fn each_row(mut rows: Rows<'_>, most: usize, width: usize, mut f: impl FnMut(&[Cell<'_>])) {
    let mut cells = Vec::new();
    let mut n = 0;
    while n < most && matches!(rows.next(&mut cells), Ok(true)) {
        if cells.len() == width {
            f(&cells);
            n += 1;
        }
    }
}

/// The end of a place's rows where each splits and has the header's width; a line
/// without a character is no row.
fn place(mut rows: Rows<'_>, width: usize) -> Option<usize> {
    let mut cells = Vec::new();
    let mut n = 0;
    while n < PLACE_ROWS {
        match rows.next(&mut cells) {
            Ok(true) if cells.len() == 1 && cells[0].is_empty() => {}
            Ok(true) if cells.len() == width => n += 1,
            Ok(false) if n > 0 => break,
            _ => return None,
        }
    }
    Some(rows.at())
}

/// The place after the first line end at or after `from`, or the end of the text.
fn next_line(b: &[u8], from: usize) -> usize {
    match memchr::memchr2(b'\n', b'\r', &b[from.min(b.len())..]) {
        Some(i) => {
            let i = from + i;
            i + 1 + usize::from(b[i] == b'\r' && b.get(i + 1) == Some(&b'\n'))
        }
        None => b.len(),
    }
}

/// The start of the last `n` lines after `start`.
fn last_rows(b: &[u8], start: usize, n: usize) -> usize {
    let mut end = b.len();
    while end > start && matches!(b[end - 1], b'\n' | b'\r') {
        end -= 1;
    }
    for _ in 0..n {
        match memchr::memrchr(b'\n', &b[start..end]) {
            Some(i) => end = start + i,
            None => return start,
        }
    }
    end + 1
}

/// The rows of a column of `rows` stored cells that a sample takes: the 100 places
/// by row index, or every row where `rows` is at most 10,000 or `every_cell` holds.
pub(crate) fn stored_places(rows: u64, every_cell: bool) -> Option<Vec<(u64, u64)>> {
    if every_cell || rows <= ALL as u64 {
        return None;
    }
    let (places, of) = (PLACES as u64, PLACE_ROWS as u64);
    let mut out: Vec<(u64, u64)> = (0..places - 1)
        .map(|k| (k * rows / places, k * rows / places + of))
        .collect();
    out.push((rows - of, rows));
    Some(out)
}

/// Whether row `r` is in one of `places`, which are in order.
pub(crate) fn in_places(places: &Option<Vec<(u64, u64)>>, r: u64) -> bool {
    match places {
        None => true,
        Some(p) => {
            let k = p.partition_point(|(start, _)| *start <= r);
            k > 0 && r < p[k - 1].1
        }
    }
}
