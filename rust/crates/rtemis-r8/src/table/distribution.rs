//! The distribution of one column: the counts of its cells in bins of numbers,
//! dates, and date-times, or by level. Every row is counted, and every level is
//! kept. The module `text` writes it as lines of bars, and merges levels there.

use std::borrow::Cow;

use hashbrown::HashMap;

use crate::access::{Access, MISSING_CODE, Read, count_missing, is_na_real};
use crate::canonical::{civil_from_days, days_from_civil};
use crate::ir::FieldType;
use crate::layout::{qualifier, zone_name};
use crate::rules::Statistics;
use crate::table::chart::reading;
use crate::table::keys::text_ranks;

pub(crate) mod text;

/// The distributions of columns of a table, as [`Table::distributions()`] gives them: a
/// value that prints itself, a chart of each column or a line for each, and whose counts
/// a host reads by [`Distributions::columns()`].
///
/// [`Table::distributions()`]: crate::table::owned::Table::distributions
#[derive(Debug, Clone, PartialEq)]
pub struct Distributions {
    /// The rows of the table.
    pub(crate) rows: u64,
    /// The columns asked for, of which those past the first [`MOST_LINES`] are not
    /// counted, since no print shows them.
    pub(crate) asked: usize,
    /// Whether the call named no column, so that they are those of the table.
    pub(crate) is_whole: bool,
    pub(crate) columns: Vec<ColumnDistribution>,
}

impl Distributions {
    /// The columns that are counted, in the order of the call: at most 128.
    pub fn columns(&self) -> &[ColumnDistribution] {
        &self.columns
    }
}

/// The most columns that print as a chart each.
pub(crate) const MOST_CHARTS: usize = 4;
/// The most columns that print as a line each.
pub(crate) const MOST_LINES: usize = 128;

/// A column with the counts of its cells.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct ColumnDistribution {
    /// The name of the column.
    pub name: String,
    /// The type of the cells, without its option.
    pub(crate) ty: FieldType,
    pub(crate) unit: Option<String>,
    /// What the heading states after the type: the number of levels or the zone.
    pub(crate) qualifier: Option<String>,
    /// The rows of the table.
    pub rows: u64,
    /// The missing cells, the one count that a sensitive column has, as in the header of a
    /// table's print.
    pub missing: u64,
    /// The missing cells of the rows `among`; `None` where the call names none.
    pub missing_among: Option<MissingAmong>,
    /// The counts by bin or level, or why the column has none.
    pub counts: Result<Distribution, NoDistribution>,
}

/// The number of missing cells in the rows `among` of a column.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MissingAmong {
    /// Of a column that is not sensitive.
    Count(u64),
    /// The column is sensitive, and the count of one row tells whether its cell is missing.
    Withheld,
}

impl ColumnDistribution {
    /// `(name, type, unit, cells, rows, among, is it sensitive) -> distribution`: the counts
    /// of every row of a column, and of a sensitive one its missing cells alone. `among`
    /// holds a mark for each row, and the marked rows are counted a second time.
    pub fn of<'a, A: Access<'a>>(
        name: &str,
        ty: &FieldType,
        unit: Option<&str>,
        cells: A,
        n: usize,
        among: Option<&[bool]>,
        is_sensitive: bool,
    ) -> ColumnDistribution {
        let ty = match ty {
            FieldType::Option { inner, .. } => inner.as_ref(),
            ty => ty,
        };
        // The levels of a factor are values of its cells.
        let withheld = match ty.factor_parts() {
            Some((_, ordered)) if is_sensitive => Some(FieldType::FactorOpen {
                ordered,
                missing: true,
            }),
            _ => None,
        };
        let ty = withheld.as_ref().unwrap_or(ty);
        let qualifier = match ty {
            _ if is_sensitive => None,
            FieldType::PosixctOpen { .. } => {
                Some(zone_name(ty, cells).unwrap_or_else(|| "zone unset".to_string()))
            }
            ty => qualifier(None, ty),
        };
        let counts = Distribution::of(ty, cells, n, among, is_sensitive);
        let missing = match (&counts, ty.factor_parts()) {
            (Ok(d), _) => d.every_row.missing_in_all(),
            (Err(_), Some((levels, ordered))) => match cells.factor(levels, ordered) {
                Ok(f) => f.codes.count_missing() as u64,
                Err(_) => 0,
            },
            (Err(_), None) => count_missing(cells, ty, n) as u64,
        };
        let missing_among = among.map(|marks| match &counts {
            _ if is_sensitive => MissingAmong::Withheld,
            Ok(Distribution {
                among: Some(among), ..
            }) => MissingAmong::Count(among.missing_in_all()),
            _ => {
                let marked = (0..n).filter(|&i| marks[i]);
                MissingAmong::Count(marked.filter(|&i| cells.item(i).is_absent()).count() as u64)
            }
        });
        ColumnDistribution {
            name: name.to_string(),
            ty: ty.clone(),
            unit: unit.map(str::to_string),
            qualifier,
            rows: n as u64,
            missing,
            missing_among,
            counts,
        }
    }
}

/// The most bins of a column of many values.
const MOST_BINS: usize = 20;

/// The most bins of `n` values: twice the square root of `n`, between 5 and
/// [`MOST_BINS`], so that a column of few values has bins that hold several of them.
/// From 100 values on, it is [`MOST_BINS`].
fn most_bins(n: usize) -> usize {
    (n.saturating_mul(4)).isqrt().clamp(5, MOST_BINS)
}

const MILLISECOND: i64 = 1000;
const SECOND: i64 = 1000 * MILLISECOND;
const MINUTE: i64 = 60 * SECOND;
const HOUR: i64 = 60 * MINUTE;
/// The microseconds of a day.
pub(crate) const DAY: i64 = 24 * HOUR;

/// Why a column has no distribution.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum NoDistribution {
    /// The column is sensitive, and a bin of one row gives its cell away.
    Sensitive,
    /// The column's type has neither an order of numbers nor levels.
    Type,
    /// A cell does not read as the column's type.
    Unread,
}

/// The counts of the cells of a column by bin or level.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct Distribution {
    /// The bins or the levels of every row, by which the rows `among` are counted too.
    pub classes: Classes,
    /// The levels that share the last count of each group, after those of the levels in
    /// `classes`: 0 where every level has its own. The column has as many levels as the
    /// two together.
    pub merged: u64,
    /// Every row of the table.
    pub every_row: Group,
    /// The rows that the call names; `None` where it names none.
    pub among: Option<Group>,
}

/// What the cells that have a value are counted by.
#[derive(Debug, Clone, PartialEq)]
pub enum Classes {
    /// None where no cell of the column is a finite number or a date.
    Bins(Vec<Bin>),
    /// The levels of a factor in their order, `false` and `true`, or the distinct texts
    /// by falling count and then in the order of their code points.
    Levels(Vec<String>),
}

/// The counts of the cells of a group of rows.
#[derive(Debug, Clone, PartialEq, Default)]
#[non_exhaustive]
pub struct Group {
    /// The rows of the group.
    pub rows: u64,
    /// The missing cells other than `NaN`.
    pub missing: u64,
    /// The cells of a column of doubles that are `NaN`, which are missing too.
    pub nan: u64,
    /// The cells of a column of doubles that are negative infinity.
    pub negative_infinite: u64,
    /// The cells of a column of doubles that are positive infinity.
    pub positive_infinite: u64,
    /// The cells of each bin or level, in the order of [`Distribution::classes`].
    pub counts: Vec<u64>,
    /// The statistics of the finite cells of a column of numbers, where it has any. A
    /// column of dates, of levels, or of texts has none, and neither have the rows `among`.
    pub(crate) statistics: Option<Statistics>,
}

/// A bin, which holds the cells from `lower` to below `upper`, those of the drawn
/// histogram. The one bin of a column of doubles, or of date-times, that all have one value
/// is labeled with that value.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct Bin {
    /// The least number that the bin may hold.
    pub lower: Edge,
    /// The lower edge of the next bin.
    pub upper: Edge,
    /// The cells that the bin holds, as a reader names them: `0 to <5`, `20 to 24`,
    /// `2026-01`.
    pub label: String,
}

/// An edge of a bin: its exact text, and the double nearest to it, in the unit
/// of the column's cells: days since 1970-01-01 of a date, and microseconds of the
/// civil reading of a date-time, in the zone of its column.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct Edge {
    /// The exact text of the edge.
    pub text: String,
    /// The double nearest to the edge, or the largest double where the edge is past it.
    pub value: f64,
}

impl Distribution {
    /// `(type, cells, rows, among, is it sensitive) -> distribution`: the counts of the
    /// first `n` cells of a column of the type `ty`, and of those that `among` marks.
    pub(crate) fn of<'a, A: Access<'a>>(
        ty: &FieldType,
        cells: A,
        n: usize,
        among: Option<&[bool]>,
        is_sensitive: bool,
    ) -> Result<Distribution, NoDistribution> {
        if is_sensitive {
            return Err(NoDistribution::Sensitive);
        }
        match among {
            Some(marks) => Distribution::counted::<_, 2>(ty, cells, n, marks),
            None => Distribution::counted::<_, 1>(ty, cells, n, &[]),
        }
    }

    /// [`Distribution::of()`] of a column that is not sensitive, by `GROUPS` groups of rows:
    /// every row, and with 2 those that `marks` marks. The loop over the cells is compiled
    /// for each number, so that a call without marks tests none at a cell.
    fn counted<'a, A: Access<'a>, const GROUPS: usize>(
        ty: &FieldType,
        cells: A,
        n: usize,
        marks: &[bool],
    ) -> Result<Distribution, NoDistribution> {
        let ty = match ty {
            FieldType::Option { inner, .. } => inner.as_ref(),
            ty => ty,
        };
        let mut tally = Tally::<GROUPS> {
            marks,
            groups: std::array::from_fn(|_| Counting::default()),
            is_unread: false,
        };
        let whole = |x: Read<Option<i64>>| x.map(|x| x.map(|x| x as f64));
        let classes = match ty {
            FieldType::Double(_) => {
                cells.each_double(n, |i, x| tally.double(i, x));
                number_bins(&tally.groups[0].values, false)
            }
            FieldType::Integer(_) => {
                cells.each_integer(n, |i, x| tally.add(i, whole(x)));
                number_bins(&tally.groups[0].values, true)
            }
            FieldType::Date => {
                cells.each_date(n, |i, x| tally.add(i, whole(x)));
                calendar_bins(&tally.groups[0].values, true)
            }
            FieldType::CivilDatetime => {
                cells.each_civil_datetime(n, |i, x| tally.add(i, whole(x)));
                calendar_bins(&tally.groups[0].values, false)
            }
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
                // An unset zone, and a name that the database lacks, read as UTC.
                let read = reading(zone_name(ty, cells).as_deref());
                cells.each_datetime(n, |i, x| {
                    tally.add(i, x.map(|x| x.map(|x| read(x) as f64)));
                });
                calendar_bins(&tally.groups[0].values, false)
            }
            FieldType::Logical => {
                tally.set_levels(2);
                cells.each_logical(n, |i, x| {
                    if let Some(x) = tally.seen(i, x) {
                        tally.level(i, usize::from(x));
                    }
                });
                Classes::Levels(["false", "true"].map(str::to_string).into())
            }
            FieldType::Character(_) => {
                // The cells of each text in each group.
                let mut count: HashMap<Cow<'a, str>, [u64; GROUPS]> = HashMap::new();
                let mut add = |text: Cow<'a, str>, cells: [u64; GROUPS]| {
                    let counts = count.entry(text).or_insert([0; GROUPS]);
                    counts.iter_mut().zip(cells).for_each(|(n, of)| *n += of);
                };
                if let Some((codes, texts)) = cells.text_codes() {
                    let mut counts = vec![[0; GROUPS]; texts.len()];
                    for (i, &c) in codes.iter().enumerate() {
                        match usize::try_from(c) {
                            Ok(c) => {
                                for (group, n) in counts[c - 1].iter_mut().enumerate() {
                                    *n += u64::from(tally.holds(group, i));
                                }
                            }
                            Err(_) => tally.each(i, |t| t.counted.missing += 1),
                        }
                    }
                    // A text without a cell is no level, and one that is twice in the pool
                    // is one level.
                    let held = texts.into_iter().zip(counts).filter(|(_, n)| n[0] > 0);
                    held.for_each(|(text, n)| add(text.into(), n));
                } else {
                    cells.each_character(n, |i, x| {
                        if let Some(x) = tally.seen(i, x) {
                            let of = std::array::from_fn(|group| tally.holds(group, i).into());
                            add(x, of);
                        }
                    });
                }
                let (texts, counts) = by_text(count);
                for (k, group) in tally.groups.iter_mut().enumerate() {
                    group.counted.counts = counts.iter().map(|c| c[k]).collect();
                }
                Classes::Levels(texts)
            }
            _ => {
                let Some((declared, is_ordered)) = ty.factor_parts() else {
                    return Err(NoDistribution::Type);
                };
                let f = (cells.factor(declared, is_ordered)).map_err(|_| NoDistribution::Unread)?;
                let levels = f.levels.len();
                tally.set_levels(levels);
                f.codes.each_in(0, n, |i, c| match usize::try_from(c) {
                    Ok(c) if (1..=levels).contains(&c) => tally.level(i, c - 1),
                    _ if c == MISSING_CODE => tally.each(i, |t| t.counted.missing += 1),
                    _ => tally.is_unread = true,
                });
                Classes::Levels(f.levels.into_iter().map(Cow::into_owned).collect())
            }
        };
        if tally.is_unread {
            return Err(NoDistribution::Unread);
        }
        let has_statistics = matches!(ty, FieldType::Double(_) | FieldType::Integer(_));
        let mut groups = tally.groups.into_iter();
        let mut group = |rows, has_statistics| {
            let group = groups.next()?;
            Some(group.group(&classes, rows, has_statistics))
        };
        let every_row = group(n, has_statistics).expect("the group of every row");
        let among = group(marks.iter().filter(|is| **is).count(), false);
        Ok(Distribution {
            classes,
            merged: 0,
            every_row,
            among,
        })
    }

    /// `(distribution, most) -> distribution`: the counts by at most `most` bars, 1 at
    /// least. Above that number of levels, the most frequent ones in every row stay, in
    /// their order, the first of a tie before the later, and the last count of each group
    /// is that of the [`merged`](Distribution::merged) others. Bins, and levels
    /// that are merged already, stay as they are.
    pub fn with_most_levels(&self, most: usize) -> Distribution {
        let merged = most_frequent(&self.every_row.counts, most);
        let (Classes::Levels(levels), 0, Some((kept, others))) =
            (&self.classes, self.merged, merged)
        else {
            return self.clone();
        };
        let group = |g: &Group| {
            let of = |at: &[usize]| at.iter().map(|&i| g.counts[i]).collect::<Vec<_>>();
            let mut counts = of(&kept);
            counts.push(of(&others).iter().sum());
            Group {
                counts,
                statistics: g.statistics.clone(),
                ..*g
            }
        };
        Distribution {
            classes: Classes::Levels(kept.iter().map(|&i| levels[i].clone()).collect()),
            merged: others.len() as u64,
            every_row: group(&self.every_row),
            among: self.among.as_ref().map(group),
        }
    }
}

/// `(counts, most) -> (kept, others)`: the positions of the `most - 1` highest counts, in
/// ascending order, the first of a tie before the later, and those of the others; `None`
/// where there are at most `most` counts.
fn most_frequent(counts: &[u64], most: usize) -> Option<(Vec<usize>, Vec<usize>)> {
    let most = most.max(1);
    if counts.len() <= most {
        return None;
    }
    let mut at: Vec<usize> = (0..counts.len()).collect();
    at.sort_by_key(|&i| std::cmp::Reverse(counts[i]));
    let others = at.split_off(most - 1);
    at.sort_unstable();
    Some((at, others))
}

impl Group {
    /// The number of cells that a percentage is of: every one that is not missing, the
    /// infinite numbers included. Each percentage of a bin or a level takes it from here.
    pub fn denominator(&self) -> u64 {
        self.rows - self.missing_in_all()
    }

    /// The number of missing cells, `NaN` among them.
    fn missing_in_all(&self) -> u64 {
        self.missing + self.nan
    }
}

/// The cells of a group of rows of a column while they are read.
#[derive(Default)]
struct Counting {
    /// The finite cells of a column of numbers or dates.
    values: Vec<f64>,
    counted: Group,
}

impl Counting {
    /// The counts of the group, of `rows` rows, by the bins or the levels `classes`.
    fn group(mut self, classes: &Classes, rows: usize, has_statistics: bool) -> Group {
        if let Classes::Bins(bins) = classes {
            let edges = (bins.iter().take(1).map(|b| b.lower.value))
                .chain(bins.iter().map(|b| b.upper.value));
            self.counted.counts = match bins[..] {
                [] => Vec::new(),
                _ => counts(&edges.collect::<Vec<_>>(), &self.values),
            };
        }
        let statistics = has_statistics.then(|| Statistics::of(&mut self.values));
        Group {
            rows: rows as u64,
            statistics: statistics.flatten(),
            ..self.counted
        }
    }
}

/// The cells of a column while they are read: those of every row, and, where `GROUPS` is 2,
/// those of the rows that `marks` marks.
struct Tally<'m, const GROUPS: usize> {
    marks: &'m [bool],
    groups: [Counting; GROUPS],
    is_unread: bool,
}

impl<const GROUPS: usize> Tally<'_, GROUPS> {
    /// Whether the group at `group` holds the row `row`.
    fn holds(&self, group: usize, row: usize) -> bool {
        group == 0 || self.marks[row]
    }

    /// Applies `f` to each group that holds the row `row`.
    fn each(&mut self, row: usize, f: impl Fn(&mut Counting)) {
        for group in 0..GROUPS {
            if self.holds(group, row) {
                f(&mut self.groups[group]);
            }
        }
    }

    /// The value of the cell of `row`; a missing one is counted.
    fn seen<T, E>(&mut self, row: usize, cell: Result<Option<T>, E>) -> Option<T> {
        match cell {
            Ok(Some(x)) => return Some(x),
            Ok(None) => self.each(row, |t| t.counted.missing += 1),
            Err(_) => self.is_unread = true,
        }
        None
    }

    fn add<E>(&mut self, row: usize, cell: Result<Option<f64>, E>) {
        if let Some(x) = self.seen(row, cell) {
            self.each(row, |t| t.values.push(x));
        }
    }

    fn double<E>(&mut self, row: usize, cell: Result<Option<f64>, E>) {
        let Some(x) = self.seen(row, cell) else {
            return;
        };
        self.each(row, |t| {
            if x.is_finite() {
                t.values.push(x);
            } else if is_na_real(x) {
                t.counted.missing += 1;
            } else if x.is_nan() {
                t.counted.nan += 1;
            } else if x < 0.0 {
                t.counted.negative_infinite += 1;
            } else {
                t.counted.positive_infinite += 1;
            }
        });
    }

    /// Counts the cells of a column of `n` levels.
    fn set_levels(&mut self, n: usize) {
        for group in &mut self.groups {
            group.counted.counts = vec![0; n];
        }
    }

    fn level(&mut self, row: usize, level: usize) {
        self.each(row, |t| t.counted.counts[level] += 1);
    }
}

/// The least and the greatest of `values`, `None` where there are none.
fn range(values: &[f64]) -> Option<(f64, f64)> {
    let first = *values.first()?;
    Some((values.iter()).fold((first, first), |(lo, hi), &x| (lo.min(x), hi.max(x))))
}

/// `(edges, values) -> counts`: how many of `values`, which all lie between the first edge
/// and the last, each bin holds, from its lower edge to below its upper one. The last bin
/// holds its upper edge too. A value is placed by comparison with the edges: a division
/// would put 0.3 below the edge 0.3.
pub(crate) fn counts(edges: &[f64], values: &[f64]) -> Vec<u64> {
    let mut count = vec![0u64; edges.len() - 1];
    for x in values {
        let at = edges.partition_point(|e| e <= x);
        count[at.clamp(1, edges.len() - 1) - 1] += 1;
    }
    count
}

/// `(values, are they whole, most) -> edges`: the edges of the bins of a drawn histogram,
/// those of [`Distribution`], or of at most `most` bins, at least 2; none where there are no
/// values. Doubles that all equal one number take the bin of its power of ten, 5 to 6 for
/// 5.3, since a bar has a width.
pub(crate) fn drawn_edges(values: &[f64], is_whole: bool, most: Option<usize>) -> Vec<f64> {
    let Some((lo, hi)) = range(values) else {
        return Vec::new();
    };
    let most = most.unwrap_or_else(|| most_bins(values.len()));
    let edges = number_edges(lo, hi, is_whole, most);
    edges.into_iter().map(|e| e.value).collect()
}

/// `(values, are they dates, most) -> edges`: the edges of the bins of a drawn histogram of
/// times, as `values` in microseconds of their civil reading, by the calendar: the smallest
/// width that gives at most `most` bins, at least 2, or as many as those of [`Distribution`];
/// none where there are no values. Date-times that all equal one take the bin of its last unit
/// that is not zero, 10:32 to 10:33 for 10:32:00.
pub(crate) fn drawn_times(values: &[f64], is_days: bool, most: Option<usize>) -> Vec<f64> {
    let Some((lo, hi)) = range(values) else {
        return Vec::new();
    };
    let (lo, hi) = (lo as i64, hi as i64);
    let most = most.unwrap_or_else(|| most_bins(values.len()));
    let (_, edges) = calendar_edges(lo, hi, is_days, most);
    edges.into_iter().map(|e| e as f64).collect()
}

/// The bins of the edges `edges`, in ascending order.
fn bins(edges: &[Edge], labels: Vec<String>) -> Classes {
    let ends = edges.iter().zip(&edges[1..]);
    let bin = |((lower, upper), label): ((&Edge, &Edge), String)| Bin {
        lower: lower.clone(),
        upper: upper.clone(),
        label,
    };
    Classes::Bins(ends.zip(labels).map(bin).collect())
}

/// A bin width of numbers, `digit` times ten to the power `exponent`.
#[derive(Clone, Copy)]
struct Width {
    digit: i128,
    exponent: i32,
}

impl Width {
    /// The edge at `k` widths from 0.
    fn edge(self, k: i128) -> Edge {
        let text = decimal_text(k * self.digit, self.exponent);
        let value = text.parse().expect("the text of an edge is a number");
        Edge { text, value }
    }

    /// The number of widths from 0 to the last edge at or below `x`.
    fn below(self, x: f64) -> i128 {
        let width = self.edge(1).value;
        let mut k = (x / width).floor() as i128;
        while self.edge(k).value > x {
            k -= 1;
        }
        while self.edge(k + 1).value <= x {
            k += 1;
        }
        k
    }

    /// The edges of the bins that hold `lo` to `hi`, `None` where they are more
    /// than `most` bins, or where two edges are one double.
    fn edges(self, lo: f64, hi: f64, most: usize) -> Option<Vec<Edge>> {
        let width = self.edge(1).value;
        // The halves keep the difference of two numbers near the largest double finite.
        if width == 0.0 || (hi / 2.0 - lo / 2.0) / width > most as f64 {
            return None;
        }
        let (first, last) = (self.below(lo), self.below(hi));
        let edges: Vec<Edge> = (first..=last + 1).map(|k| self.edge(k)).collect();
        let is_distinct = edges.is_sorted_by(|a, b| a.value < b.value);
        (edges.len() <= most + 1 && is_distinct).then_some(edges)
    }
}

/// The bins of numbers: the smallest width of 1, 2, or 5 times a power of ten that
/// gives at most [`most_bins()`] bins, with edges at its multiples. Bins of whole
/// numbers are at least 1 wide.
fn number_bins(values: &[f64], is_whole: bool) -> Classes {
    let Some((lo, hi)) = range(values) else {
        return Classes::Bins(Vec::new());
    };
    let edges = number_edges(lo, hi, is_whole, most_bins(values.len()));
    if lo == hi && !is_whole {
        let (digits, exponent) = decimal(lo);
        return bins(&edges, vec![decimal_text(digits, exponent)]);
    }
    let labels = (edges.iter().zip(&edges[1..]))
        .map(|(a, b)| match is_whole {
            true if b.value - a.value == 1.0 => a.text.clone(),
            true => format!("{} to {}", a.text, b.value - 1.0),
            false => format!("{} to <{}", a.text, b.text),
        })
        .collect();
    bins(&edges, labels)
}

/// The edges of the bins of numbers from `lo` to `hi`, at most `most` bins, which is 2 or
/// more: numbers on both sides of 0 have an edge between them at every width. Doubles that
/// all equal one number take the bin of its power of ten, 5 to 6 for 5.3, since a bar has
/// a width. An edge past the largest double stands at it.
fn number_edges(lo: f64, hi: f64, is_whole: bool, most: usize) -> Vec<Edge> {
    let mut edges = if lo == hi && !is_whole {
        let (digits, exponent) = decimal(lo);
        let places = digits.unsigned_abs().to_string().len() as i32;
        let exponent = match digits {
            0 => 0,
            // The text of 1e-324 reads as 0, which is no width.
            _ => (exponent + places - 1).max(-323),
        };
        let width = Width { digit: 1, exponent };
        let k = width.below(lo);
        vec![width.edge(k), width.edge(k + 1)]
    } else {
        let least = if is_whole { 0 } else { -324 };
        // A power of ten below the width that divides the range into the most bins.
        let start = (hi / most as f64 - lo / most as f64).log10().floor() - 1.0;
        let start = (start as i32).max(least);
        (start..)
            .flat_map(|exponent| [1, 2, 5].map(|digit| Width { digit, exponent }))
            .find_map(|width| width.edges(lo, hi, most))
            .expect("a width as large as the range gives two bins at most")
    };
    for edge in &mut edges {
        edge.value = edge.value.clamp(f64::MIN, f64::MAX);
    }
    edges
}

/// The digits and the power of ten of the shortest decimal that reads back as `x`.
fn decimal(x: f64) -> (i128, i32) {
    let text = format!("{x:e}");
    let (digits, exponent) = text.split_once('e').expect("a number in scientific form");
    let places = digits.split_once('.').map_or(0, |(_, after)| after.len());
    let whole = digits.replace('.', "");
    let exponent: i32 = exponent.parse().expect("the exponent is a whole number");
    let digits = whole.parse().expect("the digits are a whole number");
    (digits, exponent - places as i32)
}

/// The exact text of `digits` times ten to the power `exponent`, as a message writes
/// a number: in scientific form below 1e-6 and from 1e15.
fn decimal_text(digits: i128, exponent: i32) -> String {
    if digits == 0 {
        return "0".to_string();
    }
    let sign = if digits < 0 { "-" } else { "" };
    let all = digits.unsigned_abs().to_string();
    let first = exponent + all.len() as i32 - 1;
    let text = crate::problem::r::decimal(all.trim_end_matches('0'), first);
    format!("{sign}{text}")
}

/// A bin width of the calendar.
#[derive(Clone, Copy)]
enum Step {
    /// A number of microseconds, from the first midnight on a Monday before 1970.
    Micros(i64),
    /// A number of months, from January of the year 0.
    Months(i64),
}

/// The widths of the calendar, ascending: parts of a second, seconds, minutes, and
/// hours that divide the next larger unit; 1 or 2 days; a week, from Monday; a month,
/// a quarter; and 1, 2, or 5 times a power of ten years.
fn steps() -> impl Iterator<Item = Step> {
    let decimals = |up_to: u32| (0..up_to).flat_map(|e| [1, 2, 5].map(|d| d * 10i64.pow(e)));
    let sixtieths = |unit: i64| [1, 2, 5, 10, 15, 30].map(|n| Step::Micros(n * unit));
    (decimals(6).map(Step::Micros))
        .chain(sixtieths(SECOND))
        .chain(sixtieths(MINUTE))
        .chain([1, 2, 3, 6, 12].map(|n| Step::Micros(n * HOUR)))
        .chain([1, 2, 7].map(|n| Step::Micros(n * DAY)))
        .chain([1, 3].map(Step::Months))
        .chain(decimals(4).map(|years| Step::Months(12 * years)))
}

/// Monday, 1969-12-29.
const MONDAY: i64 = -3 * DAY;

impl Step {
    /// The number of widths from the origin to the last edge at or below `x`.
    fn below(self, x: i64) -> i64 {
        match self {
            Step::Micros(width) => (x - MONDAY).div_euclid(width),
            Step::Months(width) => {
                let (y, m, _) = civil_from_days(x.div_euclid(DAY));
                (y * 12 + i64::from(m) - 1).div_euclid(width)
            }
        }
    }

    /// The edge at `k` widths from the origin.
    fn edge(self, k: i64) -> i64 {
        match self {
            Step::Micros(width) => MONDAY + k * width,
            Step::Months(width) => {
                let months = k * width;
                days_from_civil(months.div_euclid(12), months.rem_euclid(12) + 1, 1) * DAY
            }
        }
    }

    /// The cells of the bin from `lower` to below `upper`, as a reader names them.
    fn label(self, lower: i64, upper: i64) -> String {
        let (y, m, _) = civil_from_days(lower.div_euclid(DAY));
        match self {
            Step::Micros(width) if width < DAY => {
                let end = match upper.rem_euclid(DAY) {
                    0 => "24:00".to_string(),
                    time => time_text(time),
                };
                format!("{} to <{end}", instant(lower))
            }
            Step::Micros(DAY) => day(lower),
            Step::Micros(_) => format!("{} to {}", day(lower), day(upper - DAY)),
            Step::Months(1) => format!("{y:04}-{m:02}"),
            Step::Months(3) => format!("{y:04}-Q{}", m.div_ceil(3)),
            Step::Months(12) => format!("{y:04}"),
            Step::Months(width) => format!("{y:04} to {:04}", y + width / 12 - 1),
        }
    }
}

fn day(micros: i64) -> String {
    let (y, m, d) = civil_from_days(micros.div_euclid(DAY));
    format!("{y:04}-{m:02}-{d:02}")
}

/// The time of a day at `micros` after midnight: `06:00`, with seconds and their
/// fraction where they are not zero.
fn time_text(micros: i64) -> String {
    let text = crate::civil::display(micros);
    let (_, time) = text.split_once(' ').expect("a day and a time");
    time.strip_suffix(":00").unwrap_or(time).to_string()
}

fn instant(micros: i64) -> String {
    format!("{} {}", day(micros), time_text(micros.rem_euclid(DAY)))
}

/// The smallest width of the calendar that gives the microseconds from `lo` to `hi` at most
/// `most` bins, at least 2, with the edges of these bins. Those of dates are whole days.
/// Date-times that are all one instant take the bin of the largest unit that begins there,
/// from a day to a millisecond, since a bar has a width.
fn calendar_edges(lo: i64, hi: i64, is_days: bool, most: usize) -> (Step, Vec<i64>) {
    if lo == hi && !is_days {
        let units = [DAY, HOUR, MINUTE, SECOND, MILLISECOND];
        let width = units.into_iter().find(|unit| lo % unit == 0);
        let width = width.unwrap_or(MILLISECOND);
        let lower = lo.div_euclid(width) * width;
        return (Step::Micros(width), vec![lower, lower + width]);
    }
    let (step, first, last) = steps()
        .filter(|step| !is_days || !matches!(step, Step::Micros(width) if *width < DAY))
        .map(|step| (step, step.below(lo), step.below(hi)))
        .find(|(_, first, last)| last - first < most as i64)
        .expect("the widest step holds every year in 2 bins");
    (step, (first..=last + 1).map(|k| step.edge(k)).collect())
}

/// The bins of dates, in days, or of date-times, in microseconds, by the smallest
/// width of the calendar that gives at most [`most_bins()`] bins.
fn calendar_bins(values: &[f64], is_days: bool) -> Classes {
    let Some((lo, hi)) = range(values) else {
        return Classes::Bins(Vec::new());
    };
    let unit = if is_days { DAY } else { 1 };
    let (lo, hi) = (lo as i64 * unit, hi as i64 * unit);
    let (step, at) = calendar_edges(lo, hi, is_days, most_bins(values.len()));
    let labels = match lo == hi && !is_days {
        true => vec![instant(lo)],
        false => (at.iter().zip(&at[1..]))
            .map(|(a, b)| step.label(*a, *b))
            .collect(),
    };
    let edge = |at: &i64| Edge {
        text: if is_days { day(*at) } else { instant(*at) },
        value: (at / unit) as f64,
    };
    bins(&at.iter().map(edge).collect::<Vec<_>>(), labels)
}

/// The distinct texts with the counts of each, by falling count in every row, the first
/// group, and then in the order of their code points.
fn by_text<const GROUPS: usize>(
    count: HashMap<Cow<'_, str>, [u64; GROUPS]>,
) -> (Vec<String>, Vec<[u64; GROUPS]>) {
    let (texts, counts): (Vec<Cow<'_, str>>, Vec<[u64; GROUPS]>) = count.into_iter().unzip();
    let mut order: Vec<usize> = (0..texts.len()).collect();
    match text_ranks(&texts, "the order of the texts") {
        // The texts are distinct, and so are their ranks.
        Ok((ranks, _)) => (ranks.iter().enumerate()).for_each(|(i, &r)| order[r as usize] = i),
        // The comparisons take no memory beside the order.
        Err(_) => order.sort_unstable_by(|&a, &b| texts[a].cmp(&texts[b])),
    }
    order.sort_by_key(|&i| std::cmp::Reverse(counts[i][0]));
    let text = |&i: &usize| texts[i].to_string();
    let count = |&i: &usize| counts[i];
    (
        order.iter().map(text).collect(),
        order.iter().map(count).collect(),
    )
}

#[cfg(test)]
mod tests;
