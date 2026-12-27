//! The distribution of one column: the counts of its cells in bins of numbers,
//! dates, and date-times, or by level. Every row is counted, and every level is
//! kept. The module `text` writes it as lines of bars, and merges levels there.

use std::borrow::Cow;
use std::collections::HashMap;

use crate::access::{Access, MISSING_CODE, is_na_real};
use crate::canonical::{civil_from_days, days_from_civil};
use crate::civil::Zone;
use crate::ir::FieldType;
use crate::layout::{qualifier, zone_name};
use crate::rules::Statistics;

pub(crate) mod text;

/// The distributions of columns of a table, as [`Table::distributions()`] gives them: a
/// value that prints itself, a chart of each column or a line for each.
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

/// The most columns that print as a chart each.
pub(crate) const MOST_CHARTS: usize = 4;
/// The most columns that print as a line each.
pub(crate) const MOST_LINES: usize = 128;

/// A column with the counts of its cells.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct ColumnDistribution {
    pub name: String,
    /// The type of the cells, without its option.
    pub ty: FieldType,
    pub unit: Option<String>,
    /// What the heading states after the type: the number of levels or the zone.
    pub qualifier: Option<String>,
    pub rows: u64,
    /// The missing cells, the one count that a sensitive column has, as in the header of a
    /// table's print.
    pub missing: u64,
    pub counts: Result<Distribution, NoDistribution>,
}

impl ColumnDistribution {
    /// `(name, type, unit, cells, rows, is it sensitive) -> distribution`: the counts of
    /// every row of a column, and of a sensitive one its missing cells alone.
    pub fn of<'a, A: Access<'a>>(
        name: &str,
        ty: &FieldType,
        unit: Option<&str>,
        cells: A,
        n: usize,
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
        let counts = Distribution::of(ty, cells, n, is_sensitive);
        let missing = match (&counts, ty.factor_parts()) {
            (Ok(d), _) => d.groups.iter().map(|g| g.missing).sum(),
            (Err(_), Some((levels, ordered))) => match cells.factor(levels, ordered) {
                Ok(f) => f.codes.count_missing() as u64,
                Err(_) => 0,
            },
            (Err(_), None) => cells.count_absent(n) as u64,
        };
        ColumnDistribution {
            name: name.to_string(),
            ty: ty.clone(),
            unit: unit.map(str::to_string),
            qualifier,
            rows: n as u64,
            missing,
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
pub(crate) enum NoDistribution {
    /// The column is sensitive, and a bin of one row gives its cell away.
    Sensitive,
    /// The column's type has neither an order of numbers nor levels.
    Type,
    /// A cell does not read as the column's type.
    Unread,
}

/// The counts of the cells of a column, by bin or level and by group of rows.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct Distribution {
    pub classes: Classes,
    /// The groups of the rows; one of every row where the call names none.
    pub groups: Vec<Group>,
}

/// What the cells that have a value are counted by.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum Classes {
    Bins(Vec<Bin>),
    /// The levels of a factor in their order, `false` and `true`, or the distinct texts
    /// by falling count and then in the order of their code points.
    Levels(Vec<String>),
}

/// The counts of the cells of a group of rows.
#[derive(Debug, Clone, PartialEq, Default)]
pub(crate) struct Group {
    pub rows: u64,
    pub missing: u64,
    /// The cells of a column of doubles that are no finite number.
    pub nan: u64,
    pub negative_infinite: u64,
    pub positive_infinite: u64,
    /// The cells of each bin or level, in the order of [`Distribution::classes`].
    pub counts: Vec<u64>,
    /// The statistics of the finite cells of a column of numbers, where it has any. A
    /// column of dates, of levels, or of texts has none.
    pub statistics: Option<Statistics>,
}

/// A bin, which holds the cells from `lower` to below `upper`. The one bin of a
/// column of doubles that all equal one number has that number as both edges.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct Bin {
    pub lower: Edge,
    pub upper: Edge,
    /// The cells that the bin holds, as a reader names them: `0 to <5`, `20 to 24`,
    /// `2026-01`.
    pub label: String,
}

/// An edge of a bin: its exact text, and the double nearest to it, in the unit
/// of the column's cells: days since 1970-01-01 of a date, and microseconds of the
/// civil reading of a date-time, in the zone of its column.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct Edge {
    pub text: String,
    pub value: f64,
}

/// Bins or levels, with the count of each.
type Counted = (Classes, Vec<u64>);

impl Distribution {
    /// `(type, cells, rows, is it sensitive) -> distribution`: the counts of the
    /// first `n` cells of a column of the type `ty`.
    pub fn of<'a, A: Access<'a>>(
        ty: &FieldType,
        cells: A,
        n: usize,
        is_sensitive: bool,
    ) -> Result<Distribution, NoDistribution> {
        if is_sensitive {
            return Err(NoDistribution::Sensitive);
        }
        let ty = match ty {
            FieldType::Option { inner, .. } => inner.as_ref(),
            ty => ty,
        };
        let mut tally = Tally::default();
        let mut statistics = None;
        let (classes, counts) = match ty {
            FieldType::Double(_) => {
                cells.each_double(n, |_, x| tally.double(x));
                let counted = number_bins(&tally.values, false);
                statistics = Statistics::of(&mut tally.values);
                counted
            }
            FieldType::Integer(_) => {
                cells.each_integer(n, |_, x| tally.add(x.map(|x| x.map(|x| x as f64))));
                let counted = number_bins(&tally.values, true);
                statistics = Statistics::of(&mut tally.values);
                counted
            }
            FieldType::Date => {
                cells.each_date(n, |_, x| tally.add(x.map(|x| x.map(|x| x as f64))));
                calendar_bins(&tally.values, true)
            }
            FieldType::CivilDatetime => {
                cells.each_civil_datetime(n, |_, x| tally.add(x.map(|x| x.map(|x| x as f64))));
                calendar_bins(&tally.values, false)
            }
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
                // An unset zone, and a name that the database lacks, read as UTC.
                let zone = zone_name(ty, cells).and_then(|z| Zone::from_name(&z).ok());
                let civil = |x: i64| match &zone {
                    // A reading past the range of civil date-times stays at its limit.
                    Some(zone) => zone.civil(x).unwrap_or(x),
                    None => x,
                };
                cells.each_datetime(n, |_, x| tally.add(x.map(|x| x.map(|x| civil(x) as f64))));
                calendar_bins(&tally.values, false)
            }
            FieldType::Logical => {
                let mut count = [0u64; 2];
                cells.each_logical(n, |_, x| {
                    if let Some(x) = tally.seen(x) {
                        count[usize::from(x)] += 1;
                    }
                });
                let levels = ["false", "true"].map(str::to_string);
                (Classes::Levels(levels.into()), count.into())
            }
            FieldType::Character(_) => {
                let mut count: HashMap<Cow<'a, str>, u64> = HashMap::new();
                cells.each_character(n, |_, x| {
                    if let Some(x) = tally.seen(x) {
                        *count.entry(x).or_default() += 1;
                    }
                });
                by_text(count)
            }
            _ => {
                let Some((declared, is_ordered)) = ty.factor_parts() else {
                    return Err(NoDistribution::Type);
                };
                let f = (cells.factor(declared, is_ordered)).map_err(|_| NoDistribution::Unread)?;
                let mut count = vec![0u64; f.levels.len()];
                f.codes.each_in(0, n, |_, c| match usize::try_from(c) {
                    Ok(c) if (1..=count.len()).contains(&c) => count[c - 1] += 1,
                    _ if c == MISSING_CODE => tally.others.missing += 1,
                    _ => tally.is_unread = true,
                });
                let levels = f.levels.into_iter().map(Cow::into_owned).collect();
                (Classes::Levels(levels), count)
            }
        };
        if tally.is_unread {
            return Err(NoDistribution::Unread);
        }
        let every_row = Group {
            rows: n as u64,
            counts,
            statistics,
            ..tally.others
        };
        let groups = vec![every_row];
        Ok(Distribution { classes, groups })
    }
}

impl Group {
    /// The number of cells that a percentage is of: every one that is not missing, `NaN`
    /// and the infinite numbers included. Each percentage of a bin or a level takes it
    /// from here.
    pub fn denominator(&self) -> u64 {
        self.rows - self.missing
    }
}

/// The finite cells of a column of numbers, and the counts of the others.
#[derive(Default)]
struct Tally {
    values: Vec<f64>,
    others: Group,
    is_unread: bool,
}

impl Tally {
    /// The value of a cell; a missing one is counted.
    fn seen<T, E>(&mut self, cell: Result<Option<T>, E>) -> Option<T> {
        match cell {
            Ok(Some(x)) => return Some(x),
            Ok(None) => self.others.missing += 1,
            Err(_) => self.is_unread = true,
        }
        None
    }

    fn add<E>(&mut self, cell: Result<Option<f64>, E>) {
        if let Some(x) = self.seen(cell) {
            self.values.push(x);
        }
    }

    fn double<E>(&mut self, cell: Result<Option<f64>, E>) {
        let Some(x) = self.seen(cell) else {
            return;
        };
        if x.is_finite() {
            self.values.push(x);
        } else if is_na_real(x) {
            self.others.missing += 1;
        } else if x.is_nan() {
            self.others.nan += 1;
        } else if x < 0.0 {
            self.others.negative_infinite += 1;
        } else {
            self.others.positive_infinite += 1;
        }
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
    let edges = if lo == hi && !is_whole {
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
        let most = most.unwrap_or_else(|| most_bins(values.len()));
        number_edges(lo, hi, is_whole, most)
    };
    // An edge past the largest double stands at it.
    let within = |e: Edge| e.value.clamp(f64::MIN, f64::MAX);
    edges.into_iter().map(within).collect()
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
    let edges = if lo == hi && !is_days {
        let units = [DAY, HOUR, MINUTE, SECOND, MILLISECOND];
        let width = units.into_iter().find(|unit| lo % unit == 0);
        let width = width.unwrap_or(MILLISECOND);
        let lower = lo.div_euclid(width) * width;
        vec![lower, lower + width]
    } else {
        let most = most.unwrap_or_else(|| most_bins(values.len()));
        calendar_edges(lo, hi, is_days, most).1
    };
    edges.into_iter().map(|e| e as f64).collect()
}

/// The bins of the edges `edges`, in ascending order, with the counts of `values`,
/// which all lie between the first edge and the last.
fn counted(edges: Vec<Edge>, labels: Vec<String>, values: &[f64]) -> Counted {
    let count = counts(&edges.iter().map(|e| e.value).collect::<Vec<_>>(), values);
    let ends = edges.iter().zip(&edges[1..]);
    let bin = |((lower, upper), label): ((&Edge, &Edge), String)| Bin {
        lower: lower.clone(),
        upper: upper.clone(),
        label,
    };
    (Classes::Bins(ends.zip(labels).map(bin).collect()), count)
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
fn number_bins(values: &[f64], is_whole: bool) -> Counted {
    let Some((lo, hi)) = range(values) else {
        return (Classes::Bins(Vec::new()), Vec::new());
    };
    if lo == hi && !is_whole {
        let (digits, exponent) = decimal(lo);
        let text = decimal_text(digits, exponent);
        let edge = Edge { text, value: lo };
        let label = edge.text.clone();
        return counted(vec![edge.clone(), edge], vec![label], values);
    }
    let edges = number_edges(lo, hi, is_whole, most_bins(values.len()));
    let labels = (edges.iter().zip(&edges[1..]))
        .map(|(a, b)| match is_whole {
            true if b.value - a.value == 1.0 => a.text.clone(),
            true => format!("{} to {}", a.text, b.value - 1.0),
            false => format!("{} to <{}", a.text, b.text),
        })
        .collect();
    counted(edges, labels, values)
}

/// The edges of the bins of numbers from `lo` to `hi`, at most `most` bins, which is 2 or
/// more: numbers on both sides of 0 have an edge between them at every width.
fn number_edges(lo: f64, hi: f64, is_whole: bool, most: usize) -> Vec<Edge> {
    let least = if is_whole { 0 } else { -324 };
    // A power of ten below the width that divides the range into the most bins.
    let start = (hi / most as f64 - lo / most as f64).log10().floor() - 1.0;
    let start = (start as i32).max(least);
    (start..)
        .flat_map(|exponent| [1, 2, 5].map(|digit| Width { digit, exponent }))
        .find_map(|width| width.edges(lo, hi, most))
        .expect("a width as large as the range gives two bins at most")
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
fn calendar_edges(lo: i64, hi: i64, is_days: bool, most: usize) -> (Step, Vec<i64>) {
    let (step, first, last) = steps()
        .filter(|step| !is_days || !matches!(step, Step::Micros(width) if *width < DAY))
        .map(|step| (step, step.below(lo), step.below(hi)))
        .find(|(_, first, last)| last - first < most as i64)
        .expect("the widest step holds every year in 2 bins");
    (step, (first..=last + 1).map(|k| step.edge(k)).collect())
}

/// The bins of dates, in days, or of date-times, in microseconds, by the smallest
/// width of the calendar that gives at most [`most_bins()`] bins.
fn calendar_bins(values: &[f64], is_days: bool) -> Counted {
    let Some((lo, hi)) = range(values) else {
        return (Classes::Bins(Vec::new()), Vec::new());
    };
    let unit = if is_days { DAY } else { 1 };
    let (lo, hi) = (lo as i64 * unit, hi as i64 * unit);
    let (step, at) = calendar_edges(lo, hi, is_days, most_bins(values.len()));
    let labels = (at.iter().zip(&at[1..]))
        .map(|(a, b)| step.label(*a, *b))
        .collect();
    let edge = |at: &i64| Edge {
        text: if is_days { day(*at) } else { instant(*at) },
        value: (at / unit) as f64,
    };
    counted(at.iter().map(edge).collect(), labels, values)
}

/// The distinct texts, by falling count and then in the order of their code points.
fn by_text(count: HashMap<Cow<'_, str>, u64>) -> Counted {
    let mut texts: Vec<(Cow<'_, str>, u64)> = count.into_iter().collect();
    texts.sort_by(|a, b| b.1.cmp(&a.1).then_with(|| a.0.cmp(&b.0)));
    let (texts, counts) = (texts.into_iter())
        .map(|(text, count)| (text.into_owned(), count))
        .unzip();
    (Classes::Levels(texts), counts)
}

#[cfg(test)]
mod tests;
