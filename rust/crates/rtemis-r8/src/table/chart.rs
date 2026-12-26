//! The charts of a table: the columns that a chart binds, its options, and the document
//! that a page draws with the builders of `@rtemis/draw`.
//!
//! A [`Chart`] holds the columns as the table does. [`Chart::document()`] writes the JSON
//! text that the page reads, at each call, so that a chart which is never shown costs no
//! text.

use std::borrow::Cow;
use std::collections::BTreeMap;
use std::fmt;
use std::sync::Arc;

use crate::access::MISSING_CODE;
use crate::canonical::date_text;
use crate::civil::{self, Zone};
use crate::emit::{Writer, number_text};
use crate::ir::{Literal, ParamDef};
use crate::message::pluralize;
use crate::name::is_identifier;
use crate::problem::{Neutral, Syntax, and_list};
use crate::table::owned::OwnedColumn;

mod options;
pub(crate) mod refusal;

pub use options::FIT_OPTIONS;

/// The most points of a chart. The page draws every point, and a million take it about
/// ten seconds.
pub const MOST_POINTS: u64 = 1_000_000;
/// The most groups of a chart, each a series with its color and its entry in the legend.
pub const MOST_GROUPS: usize = 100;
/// The milliseconds of a day.
const DAY: f64 = 86_400_000.0;

/// A kind of chart, each of which has its function in every host.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum ChartKind {
    /// Points at the values of two columns.
    Scatter,
}

impl ChartKind {
    /// Every kind.
    pub const ALL: [ChartKind; 1] = [ChartKind::Scatter];

    /// The kind that the function `name` draws.
    pub fn of_function(name: &str) -> Option<ChartKind> {
        ChartKind::ALL.into_iter().find(|k| k.function() == name)
    }

    /// The name of the function that draws the kind.
    pub const fn function(self) -> &'static str {
        match self {
            ChartKind::Scatter => "draw_scatter",
        }
    }

    /// The name of the function with its namespace.
    pub(crate) fn qualified(self) -> &'static str {
        match self {
            ChartKind::Scatter => "R8::draw_scatter",
        }
    }

    /// The name of the kind in a document and in the line of a chart.
    fn name(self) -> &'static str {
        match self {
            ChartKind::Scatter => "scatter",
        }
    }

    /// The parameters of the function: the table, `data`, then the columns, then the
    /// options. Every host takes the names, the types, and the descriptions from here.
    pub fn parameters(self) -> &'static [ParamDef] {
        match self {
            ChartKind::Scatter => &options::SCATTER,
        }
    }

    /// How many parameters take an argument by position, the table among them.
    pub fn positional(self) -> usize {
        match self {
            ChartKind::Scatter => 3,
        }
    }
}

/// A chart of columns of a table, which [`Table::draw()`] gives. A clone shares the
/// columns.
///
/// `{}` writes one line, such as `scatter of crp by age, 1,204 points`.
///
/// [`Table::draw()`]: crate::table::owned::Table::draw
#[derive(Debug, Clone)]
pub struct Chart(pub(crate) Arc<Parts>);

/// What a chart holds.
#[derive(Debug)]
pub(crate) struct Parts {
    pub kind: ChartKind,
    /// The column along the horizontal axis.
    pub x: String,
    /// The columns along the vertical axis.
    pub y: Vec<String>,
    pub columns: Vec<ChartColumn>,
    /// The options with a value, by their names in a document.
    pub config: Vec<(&'static str, Literal)>,
    pub points: u64,
}

/// A column of a chart, by its name in the document.
#[derive(Debug)]
pub(crate) struct ChartColumn {
    pub name: String,
    pub cells: OwnedColumn,
    pub role: Role,
}

/// What a document writes of the cells of a column.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Role {
    /// The values that an axis, a scale, or a size reads.
    Values,
    /// The texts of the labels of points, `missing` for a missing cell.
    Label,
    /// The texts of the groups, with their order in `levels`.
    Group,
}

impl Chart {
    /// `chart -> number`: the points that it draws.
    pub fn points(&self) -> u64 {
        self.0.points
    }

    /// `chart -> text`: the document that a page draws, as JSON:
    /// `{"type", "data": {"columns", "levels", "types"}, "config"}`.
    ///
    /// A number is its shortest text that reads back the same, and `null` where it is
    /// missing, `NaN`, or infinite. A date and a date-time are the milliseconds from 1970 to
    /// their reading in the column's zone, or in UTC where the column has no zone, with
    /// `"time"` in `types`. A column of groups is its texts, whatever its kind, with those
    /// that occur in `levels`: in the order of a factor's levels, or else in the ascending
    /// order of the values, which is that of a summary of groups.
    pub fn document(&self) -> String {
        let chart = &*self.0;
        let mut w = Writer::new(String::new(), false);
        w.begin_object();
        w.key("type");
        w.string(chart.kind.name());
        w.key("data");
        w.begin_object();
        w.key("columns");
        w.begin_object();
        for c in &chart.columns {
            w.key(&c.name);
            w.begin_array();
            match c.role {
                Role::Values => cells(&c.cells, &mut w),
                Role::Label => {
                    let label = label(&c.cells);
                    for i in 0..c.cells.len() {
                        w.string(label(i).as_deref().unwrap_or("missing"));
                    }
                }
                Role::Group => {
                    let label = label(&c.cells);
                    for i in 0..c.cells.len() {
                        match label(i).filter(|_| is_group(&c.cells, i)) {
                            Some(text) => w.string(&text),
                            None => w.null(),
                        }
                    }
                }
            }
            w.end_array();
        }
        w.end_object();
        w.key("levels");
        w.begin_object();
        for c in chart.columns.iter().filter(|c| c.role == Role::Group) {
            w.key(&c.name);
            w.begin_array();
            let label = label(&c.cells);
            let mut texts: Vec<Cow<'_, str>> = Vec::new();
            for text in groups(&c.cells).into_iter().filter_map(&label) {
                // Two instants of a clock set back have one reading.
                if !texts.contains(&text) {
                    texts.push(text);
                }
            }
            texts.iter().for_each(|t| w.string(t));
            w.end_array();
        }
        w.end_object();
        w.key("types");
        w.begin_object();
        for c in &chart.columns {
            if c.role == Role::Values && is_time(&c.cells) {
                w.key(&c.name);
                w.string("time");
            }
        }
        w.end_object();
        w.end_object();
        w.key("config");
        w.begin_object();
        for (name, value) in &chart.config {
            w.key(name);
            option(value, &mut w);
        }
        w.end_object();
        w.end_object();
        w.out
    }
}

impl fmt::Display for Chart {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let chart = &*self.0;
        // A name with a space keeps its backticks.
        let name = |n: &String| match is_identifier(n) {
            true => n.clone(),
            false => Neutral.name(n),
        };
        let y: Vec<String> = chart.y.iter().map(name).collect();
        write!(
            f,
            "{} of {} by {}, {}",
            chart.kind.name(),
            and_list(&y),
            name(&chart.x),
            pluralize(chart.points, "point", "points")
        )
    }
}

/// Whether the cells of `column` are dates or date-times.
pub(crate) fn is_time(column: &OwnedColumn) -> bool {
    matches!(
        column,
        OwnedColumn::Date(_) | OwnedColumn::DateTime(_) | OwnedColumn::CivilDatetime(_)
    )
}

/// Whether the cells of `column` are numbers.
pub(crate) fn is_number(column: &OwnedColumn) -> bool {
    matches!(column, OwnedColumn::Integer(_) | OwnedColumn::Double(_))
}

/// `column -> function`: the reading of an instant in the zone of a column of
/// date-times, in UTC where the column has none.
fn reading(zone: Option<&str>) -> impl Fn(i64) -> i64 {
    let zone = zone.and_then(|z| Zone::from_name(z).ok());
    move |micros| {
        let read = zone.as_ref().and_then(|z| z.civil(micros).ok());
        read.unwrap_or(micros)
    }
}

/// The milliseconds of `micros` microseconds.
pub(crate) fn milliseconds(micros: i64) -> f64 {
    micros as f64 / 1000.0
}

/// Writes the number `x`, or `null` where it is `None` or not finite.
fn number(x: Option<f64>, w: &mut Writer<String>) {
    match x.filter(|x| x.is_finite()) {
        Some(x) => w.number(x),
        None => w.null(),
    }
}

/// Writes the cells of `column` as an axis, a scale, or a group reads them.
fn cells(column: &OwnedColumn, w: &mut Writer<String>) {
    let whole = |c: &i32| (*c != i32::MIN).then_some(f64::from(*c));
    match column {
        OwnedColumn::Integer(x) => x.iter().for_each(|c| number(whole(c), w)),
        OwnedColumn::Double(x) => x.iter().for_each(|&c| number(Some(c), w)),
        OwnedColumn::Date(x) => x.iter().for_each(|c| number(whole(c).map(|d| d * DAY), w)),
        OwnedColumn::DateTime(x) => {
            let read = reading(x.zone());
            x.cells().iter().for_each(|&c| {
                let at = (c != i64::MIN).then(|| milliseconds(read(c)));
                number(at, w);
            });
        }
        OwnedColumn::CivilDatetime(x) => x
            .iter()
            .for_each(|&c| number((c != i64::MIN).then(|| milliseconds(c)), w)),
        _ => (0..column.len()).for_each(|i| match text(column, i) {
            Some(t) => w.string(t),
            None => w.null(),
        }),
    }
}

/// The text of the cell `i` of a column of texts, logical values, or a factor; `None` for a
/// missing one.
pub(crate) fn text(column: &OwnedColumn, i: usize) -> Option<&str> {
    match column {
        OwnedColumn::Character(x) => x.get(i),
        OwnedColumn::Logical(x) => match x.cells()[i] {
            0 => Some("false"),
            1 => Some("true"),
            _ => None,
        },
        OwnedColumn::Factor(x) => match x.codes()[i] {
            MISSING_CODE => None,
            code => Some(&x.levels()[code as usize - 1]),
        },
        _ => None,
    }
}

/// `column -> function`: the text of a cell of the column, by its row; `None` for a missing
/// one.
fn label<'a>(column: &'a OwnedColumn) -> impl Fn(usize) -> Option<Cow<'a, str>> {
    let read = match column {
        OwnedColumn::DateTime(x) => Some(reading(x.zone())),
        _ => None,
    };
    move |i| {
        let made = match column {
            OwnedColumn::Integer(x) => (x[i] != i32::MIN).then(|| x[i].to_string()),
            OwnedColumn::Double(x) => match x[i] {
                x if x.is_nan() => None,
                x if x.is_infinite() => Some(if x > 0.0 { "Inf" } else { "-Inf" }.to_string()),
                // Zero and negative zero are one text.
                x => Some(number_text(x + 0.0)),
            },
            OwnedColumn::Date(x) => (x[i] != i32::MIN).then(|| date_text(i64::from(x[i]))),
            OwnedColumn::DateTime(x) => {
                let (c, read) = (x.cells()[i], read.as_ref().expect("the zone's reading"));
                (c != i64::MIN).then(|| civil::display(read(c)))
            }
            OwnedColumn::CivilDatetime(x) => (x[i] != i64::MIN).then(|| civil::display(x[i])),
            _ => return text(column, i).map(Cow::Borrowed),
        };
        made.map(Cow::Owned)
    }
}

/// Whether the cell `i` of `column` puts its row in a group: it is neither missing nor
/// infinite.
fn is_group(column: &OwnedColumn, i: usize) -> bool {
    match column {
        OwnedColumn::Double(x) => x[i].is_finite(),
        _ => true,
    }
}

/// The first row of each group of `column`, in the order of the groups.
fn groups(column: &OwnedColumn) -> Vec<usize> {
    /// The first row of each value, in the ascending order of the values.
    fn first<T: Ord>(values: impl Iterator<Item = Option<T>>) -> Vec<usize> {
        let mut rows = BTreeMap::new();
        for (i, v) in values.enumerate() {
            if let Some(v) = v {
                rows.entry(v).or_insert(i);
            }
        }
        rows.into_values().collect()
    }
    let whole = |&c: &i32| (c != i32::MIN).then_some(c);
    let instant = |&c: &i64| (c != i64::MIN).then_some(c);
    match column {
        OwnedColumn::Integer(x) | OwnedColumn::Date(x) => first(x.iter().map(whole)),
        OwnedColumn::Double(x) => first(x.iter().map(|&c| {
            // The bits of finite doubles in the order of `f64::total_cmp()`.
            let bits = (c + 0.0).to_bits() as i64;
            c.is_finite()
                .then_some(bits ^ (((bits >> 63) as u64) >> 1) as i64)
        })),
        OwnedColumn::DateTime(x) => first(x.cells().iter().map(instant)),
        OwnedColumn::CivilDatetime(x) => first(x.iter().map(instant)),
        OwnedColumn::Factor(x) => {
            first(x.codes().iter().map(|&c| (c != MISSING_CODE).then_some(c)))
        }
        _ => first((0..column.len()).map(|i| text(column, i))),
    }
}

/// Writes the value of an option.
fn option(value: &Literal, w: &mut Writer<String>) {
    match value {
        Literal::Logical(b) => w.bool(*b),
        Literal::Integer(i) => w.number(f64::from(*i)),
        Literal::Double(x) => number(Some(x.get()), w),
        Literal::Character(s) => w.string(s),
        Literal::List(items) => {
            w.begin_array();
            items.iter().for_each(|l| option(l, w));
            w.end_array();
        }
        _ => w.null(),
    }
}
