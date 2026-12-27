//! The charts of a table: the columns that a chart binds, its options, and the document
//! that a page draws with the builders of `@rtemis/draw`.
//!
//! A [`Chart`] holds the columns as the table does. [`Chart::document()`] writes the JSON
//! text that the page reads, at each call, so that a chart which is never shown costs no
//! text.

use std::borrow::Cow;
use std::collections::{BTreeMap, HashMap};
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
use fit::Fit;

pub(crate) mod density;
pub(crate) mod fit;
mod options;
pub(crate) mod refusal;

/// The most points of a chart. The page draws every point, and a million take it about
/// ten seconds.
pub const MOST_POINTS: u64 = 1_000_000;
/// The most groups of a chart, each a series with its color and its entry in the legend.
pub const MOST_GROUPS: usize = 100;
/// The most categories of a chart of bars. The page zooms into as many, and draws no
/// readable label for more.
pub const MOST_CATEGORIES: usize = 1000;
/// The most columns of a heatmap, and its most rows. The page draws 500 by 500 cells in about
/// a second, and answers the pointer in less than half of one.
pub const MOST_SIDE: usize = 500;
/// The most points beside the boxes of a box plot.
pub const MOST_BOX_POINTS: u64 = 10_000;
/// The milliseconds of a day.
const DAY: f64 = 86_400_000.0;

/// A kind of chart, each of which has its function in every host.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum ChartKind {
    /// Points at the values of two columns.
    Scatter,
    /// Lines through the values of columns, along the values of another.
    Lines,
    /// Bars of the counts of a column of numbers or times, by ranges of its values.
    Histogram,
    /// Curves of the density of a column of numbers.
    Density,
    /// Bars of a number for each category, or of the count of its rows.
    Bars,
    /// A box of the quartiles of numbers for each category.
    Boxes,
    /// A violin of the density of numbers for each category.
    Violins,
    /// A cell for each pair of two columns, whose number is its color.
    Heatmap,
    /// Curves of the part of the rows that an event has not reached, by time.
    Survival,
}

impl ChartKind {
    /// Every kind.
    pub const ALL: [ChartKind; 9] = [
        ChartKind::Scatter,
        ChartKind::Lines,
        ChartKind::Histogram,
        ChartKind::Density,
        ChartKind::Bars,
        ChartKind::Boxes,
        ChartKind::Violins,
        ChartKind::Heatmap,
        ChartKind::Survival,
    ];

    /// The kind that the function `name` draws.
    pub fn of_function(name: &str) -> Option<ChartKind> {
        ChartKind::ALL.into_iter().find(|k| k.function() == name)
    }

    /// The name of the function that draws the kind.
    pub const fn function(self) -> &'static str {
        match self {
            ChartKind::Scatter => "draw_scatter",
            ChartKind::Lines => "draw_line",
            ChartKind::Histogram => "draw_histogram",
            ChartKind::Density => "draw_density",
            ChartKind::Bars => "draw_bar",
            ChartKind::Boxes => "draw_boxplot",
            ChartKind::Violins => "draw_violin",
            ChartKind::Heatmap => "draw_heatmap",
            ChartKind::Survival => "draw_survival",
        }
    }

    /// The name of the function with its namespace.
    pub(crate) fn qualified(self) -> &'static str {
        match self {
            ChartKind::Scatter => "R8::draw_scatter",
            ChartKind::Lines => "R8::draw_line",
            ChartKind::Histogram => "R8::draw_histogram",
            ChartKind::Density => "R8::draw_density",
            ChartKind::Bars => "R8::draw_bar",
            ChartKind::Boxes => "R8::draw_boxplot",
            ChartKind::Violins => "R8::draw_violin",
            ChartKind::Heatmap => "R8::draw_heatmap",
            ChartKind::Survival => "R8::draw_survival",
        }
    }

    /// The name of the kind in a document.
    fn name(self) -> &'static str {
        match self {
            ChartKind::Scatter => "scatter",
            ChartKind::Lines => "line",
            ChartKind::Histogram => "histogram",
            ChartKind::Density => "density",
            ChartKind::Bars => "bar",
            // One builder draws both.
            ChartKind::Boxes | ChartKind::Violins => "boxplot",
            ChartKind::Heatmap => "heatmap",
            ChartKind::Survival => "survival",
        }
    }

    /// What a chart draws, in the singular and in the plural.
    fn drawn(self) -> (&'static str, &'static str) {
        match self {
            ChartKind::Scatter | ChartKind::Lines => ("point", "points"),
            ChartKind::Histogram | ChartKind::Density => ("value", "values"),
            ChartKind::Bars => ("bar", "bars"),
            ChartKind::Boxes | ChartKind::Violins => ("value", "values"),
            ChartKind::Heatmap => ("cell", "cells"),
            ChartKind::Survival => ("row", "rows"),
        }
    }

    /// The parameters of the function: the table, `data`, then the columns, then the
    /// options. Every host takes the names, the types, and the descriptions from here.
    pub fn parameters(self) -> &'static [ParamDef] {
        match self {
            ChartKind::Scatter => &options::SCATTER,
            ChartKind::Lines => &options::LINES,
            ChartKind::Histogram => &options::HISTOGRAM,
            ChartKind::Density => &options::DENSITY,
            ChartKind::Bars => &options::BARS,
            ChartKind::Boxes => &options::BOXES,
            ChartKind::Violins => &options::VIOLINS,
            ChartKind::Heatmap => &options::HEATMAP,
            ChartKind::Survival => &options::SURVIVAL,
        }
    }

    /// How many parameters take an argument by position, the table among them.
    pub fn positional(self) -> usize {
        match self {
            ChartKind::Scatter => 3,
            ChartKind::Lines => 3,
            ChartKind::Histogram | ChartKind::Density => 2,
            ChartKind::Bars => 3,
            ChartKind::Boxes | ChartKind::Violins => 3,
            ChartKind::Heatmap => 4,
            ChartKind::Survival => 3,
        }
    }
}

/// A chart of columns of a table, which [`Table::draw()`] gives. A clone shares the
/// columns.
///
/// `{}` writes one line, such as `scatter of crp by age, 1,204 points`,
/// `line chart of crp by day and patient, 1,204 points`,
/// `histogram of crp by site, 1,204 values`, `density of crp by site, 1,204 values`,
/// `bar chart of rows by site and sex, 6 bars`, `box plot of crp by site, 1,204 values`,
/// `violin plot of crp by site, 1,204 values`, `heatmap of n by site and sex, 6 cells`, or
/// `survival of months by arm, 240 rows`.
///
/// [`Table::draw()`]: crate::table::owned::Table::draw
#[derive(Debug, Clone)]
pub struct Chart(pub(crate) Arc<Parts>);

/// What a chart holds.
#[derive(Debug)]
pub(crate) struct Parts {
    pub kind: ChartKind,
    /// The columns whose values the chart draws; none where bars count rows.
    pub of: Vec<String>,
    /// The columns that they are drawn by: that of the horizontal axis of a scatter, those
    /// of the axis and the groups of lines, that of the groups of a histogram or of curves,
    /// and those of the categories and the groups of bars.
    pub by: Vec<String>,
    pub data: Data,
    /// The options with a value, by their names in a document.
    pub config: Vec<(&'static str, Literal)>,
    /// How many points or bars it draws, how many values the bars of a histogram count or
    /// the curves of a density describe, or how many rows survival curves estimate.
    pub points: u64,
}

/// The data that a page draws.
#[derive(Debug)]
pub(crate) enum Data {
    /// Columns with a cell for each row, and the curves fitted to their points.
    Columns {
        columns: Vec<ChartColumn>,
        fits: Vec<FitCurve>,
    },
    /// The counts of the values between two edges, for each group of rows.
    Bins {
        /// The edges, ascending. A bin holds its lower one.
        edges: Vec<f64>,
        samples: Vec<Sample>,
        /// The column whose values are times, with the edges in milliseconds.
        time: Option<String>,
    },
    /// The density of the values of each group.
    Densities(Vec<DensityCurve>),
    /// The boxes of the values of each name along the axis, and of each level beside it.
    Boxes {
        names: Vec<String>,
        levels: Option<Vec<String>>,
        cells: Vec<BoxCell>,
    },
    /// The number of each pair of a column and a row of cells, by row; `None` for an empty cell.
    Cells {
        columns: Vec<String>,
        rows: Vec<String>,
        values: Vec<Option<f64>>,
    },
    /// The survival curve of each group of rows.
    Curves {
        curves: Vec<Curve>,
        risk: Option<Risk>,
    },
}

/// Writes the numbers of a heatmap by row, and the names of its sides.
fn cells_of(columns: &[String], rows: &[String], values: &[Option<f64>], w: &mut Writer<String>) {
    w.begin_object();
    w.key("values");
    w.begin_array();
    for row in values.chunks(columns.len()) {
        list(row.iter().copied(), w);
    }
    w.end_array();
    for (key, names) in [("row_names", rows), ("col_names", columns)] {
        w.key(key);
        w.begin_array();
        names.iter().for_each(|n| w.string(n));
        w.end_array();
    }
    w.end_object();
}

/// The curve fitted to the points of a column of values, and of a group of rows where each
/// has its own.
#[derive(Debug)]
pub(crate) struct FitCurve {
    pub y: String,
    pub group: Option<String>,
    pub fit: Fit,
    /// Whether the family of the fit has a part of the variance that the curve explains.
    pub has_rsq: bool,
}

/// A box, of one value at least.
#[derive(Debug)]
pub(crate) struct BoxCell {
    /// The position of its name along the axis, and that of its level.
    pub name: usize,
    pub level: usize,
    /// The end of the lower whisker, the quartiles, and the end of the upper whisker.
    pub stats: [f64; 5],
    /// The number of its values, the least and the greatest, and the mean.
    pub n: u64,
    pub range: (f64, f64),
    pub mean: f64,
    /// The outline of its violin: places along the axis of the values, ascending, and the width
    /// at each, of which the widest is 1.
    pub profile: Option<(Vec<f64>, Vec<f64>)>,
    /// The values that have a point of their own, each with its row in the table, from 0.
    pub points: Vec<(u32, f64)>,
}

/// The survival curve of a group of rows, or of every row, which has no name. The vectors
/// have an element for each time, which ascend.
#[derive(Debug)]
pub(crate) struct Curve {
    pub name: Option<String>,
    pub time: Vec<f64>,
    pub survival: Vec<f64>,
    /// The confidence interval of the survival, where it has one.
    pub band: Vec<Option<(f64, f64)>>,
    /// The rows whose time ends there without the event.
    pub n_censor: Vec<u64>,
    /// The rows that reach the time without the event.
    pub n_risk: Vec<u64>,
}

/// The table under survival curves: how many rows of each curve reach each time.
#[derive(Debug)]
pub(crate) struct Risk {
    pub times: Vec<f64>,
    /// The counts at the times, for each curve.
    pub counts: Vec<Vec<u64>>,
}

/// The density of the values of a group of rows, or of a column.
#[derive(Debug)]
pub(crate) struct DensityCurve {
    pub name: String,
    /// The number of the values.
    pub n: u64,
    /// The places along the axis, ascending, and the density at each.
    pub x: Vec<f64>,
    pub y: Vec<f64>,
}

/// The counts of a group of rows, or of every row, which has no name.
#[derive(Debug)]
pub(crate) struct Sample {
    pub name: Option<String>,
    pub counts: Vec<u64>,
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
    /// The texts of the groups, none missing, with their order in `levels`.
    Group,
}

impl ChartColumn {
    /// Adds `cells` to `columns`, and gives their name there: `name`, marked as a label
    /// where a column of the chart has it.
    pub fn add(
        columns: &mut Vec<ChartColumn>,
        mut name: String,
        cells: OwnedColumn,
        role: Role,
    ) -> String {
        while columns.iter().any(|c| c.name == name) {
            name.push_str(" (label)");
        }
        let given = name.clone();
        columns.push(ChartColumn { name, cells, role });
        given
    }
}

impl Chart {
    /// `chart -> number`: the points or the bars that it draws, the values that the bars
    /// of a histogram count or a box plot draws, or the rows that survival curves estimate.
    pub fn points(&self) -> u64 {
        self.0.points
    }

    /// `chart -> text`: the document that a page draws, as JSON:
    /// `{"type", "data", "config"}`. The data of a scatter, of lines, and of bars are
    /// `{"columns", "levels", "types"}`, with the fitted curves in `"fits": [{"y", "group", "x",
    /// "fitted", "lower", "upper", "rsq"}]`, and those of a histogram
    /// `{"edges", "samples": [{"name", "n", "counts"}]}`, with `types` where the edges are times.
    /// Those of densities are `{"samples": [{"name", "n", "x", "y"}]}`.
    /// Those of a box plot are `{"variables", "levels", "cells": [{"variable", "level", "stats",
    /// "n", "range", "mean", "points": [{"value", "id", "index"}]}]}`, with the ends of the
    /// whiskers and the quartiles in `stats`, and the row of a point, from 1, in `id`. A
    /// violin has its outline in `"profile": {"position", "width"}`.
    /// Those of survival curves are `{"curves": [{"name", "time", "survival", "lower", "upper",
    /// "n_censor", "n_risk"}]}`, with `"risk": {"time", "counts"}` for the table under them.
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
        match &chart.data {
            Data::Columns { columns, fits } => columns_of(columns, fits, &mut w),
            Data::Bins {
                edges,
                samples,
                time,
            } => bins(edges, samples, time.as_deref(), &mut w),
            Data::Densities(curves) => densities(curves, &mut w),
            Data::Boxes {
                names,
                levels,
                cells,
            } => boxes(names, levels.as_deref(), cells, &mut w),
            Data::Cells {
                columns,
                rows,
                values,
            } => cells_of(columns, rows, values, &mut w),
            Data::Curves { curves, risk } => curves_of(curves, risk.as_ref(), &mut w),
        }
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

/// `column -> texts`: the texts of the groups of `column`, each once, in the order of the groups.
fn group_texts(column: &OwnedColumn) -> Vec<Cow<'_, str>> {
    let label = label(column);
    let mut texts: Vec<Cow<'_, str>> = Vec::new();
    for text in groups(column).into_iter().filter_map(&label) {
        // Two instants of a clock set back have one reading.
        if !texts.contains(&text) {
            texts.push(text);
        }
    }
    texts
}

/// Writes the cells of `columns`, the order of their groups, which hold times, and the curves
/// fitted to their points.
fn columns_of(columns: &[ChartColumn], fits: &[FitCurve], w: &mut Writer<String>) {
    w.begin_object();
    w.key("columns");
    w.begin_object();
    for c in columns {
        w.key(&c.name);
        w.begin_array();
        match c.role {
            Role::Values => cells(&c.cells, w),
            Role::Label | Role::Group => {
                let label = label(&c.cells);
                for i in 0..c.cells.len() {
                    w.string(label(i).as_deref().unwrap_or("missing"));
                }
            }
        }
        w.end_array();
    }
    w.end_object();
    w.key("levels");
    w.begin_object();
    for c in columns.iter().filter(|c| c.role == Role::Group) {
        w.key(&c.name);
        w.begin_array();
        group_texts(&c.cells).iter().for_each(|t| w.string(t));
        w.end_array();
    }
    w.end_object();
    w.key("types");
    w.begin_object();
    for c in columns {
        if c.role == Role::Values && is_time(&c.cells) {
            w.key(&c.name);
            w.string("time");
        }
    }
    w.end_object();
    if !fits.is_empty() {
        w.key("fits");
        w.begin_array();
        fits.iter().for_each(|f| fit_of(f, w));
        w.end_array();
    }
    w.end_object();
}

/// Writes a fitted curve.
fn fit_of(of: &FitCurve, w: &mut Writer<String>) {
    let all = |x: &[f64], w: &mut Writer<String>| list(x.iter().copied().map(Some), w);
    w.begin_object();
    w.key("y");
    w.string(&of.y);
    if let Some(group) = &of.group {
        w.key("group");
        w.string(group);
    }
    w.key("x");
    all(&of.fit.x, w);
    w.key("fitted");
    all(&of.fit.fitted, w);
    if let Some((lower, upper)) = &of.fit.band {
        w.key("lower");
        all(lower, w);
        w.key("upper");
        all(upper, w);
    }
    if of.has_rsq {
        w.key("rsq");
        number(of.fit.rsq, w);
    }
    w.end_object();
}

/// Writes the edges of the bins, the counts of each group, and the column `time` whose values
/// are times.
fn bins(edges: &[f64], samples: &[Sample], time: Option<&str>, w: &mut Writer<String>) {
    w.begin_object();
    w.key("edges");
    w.begin_array();
    edges.iter().for_each(|&e| w.number(e));
    w.end_array();
    w.key("samples");
    w.begin_array();
    for s in samples {
        w.begin_object();
        if let Some(name) = &s.name {
            w.key("name");
            w.string(name);
        }
        w.key("n");
        w.number(s.counts.iter().sum::<u64>() as f64);
        w.key("counts");
        w.begin_array();
        s.counts.iter().for_each(|&c| w.number(c as f64));
        w.end_array();
        w.end_object();
    }
    w.end_array();
    if let Some(name) = time {
        w.key("types");
        w.begin_object();
        w.key(name);
        w.string("time");
        w.end_object();
    }
    w.end_object();
}

/// Writes the densities of the groups.
fn densities(curves: &[DensityCurve], w: &mut Writer<String>) {
    w.begin_object();
    w.key("samples");
    w.begin_array();
    for c in curves {
        w.begin_object();
        w.key("name");
        w.string(&c.name);
        w.key("n");
        w.number(c.n as f64);
        for (key, numbers) in [("x", &c.x), ("y", &c.y)] {
            w.key(key);
            list(numbers.iter().copied().map(Some), w);
        }
        w.end_object();
    }
    w.end_array();
    w.end_object();
}

/// Writes `numbers` as a list.
fn list(numbers: impl IntoIterator<Item = Option<f64>>, w: &mut Writer<String>) {
    w.begin_array();
    numbers.into_iter().for_each(|x| number(x, w));
    w.end_array();
}

/// Writes the names along the axis, the levels, and the boxes.
fn boxes(names: &[String], levels: Option<&[String]>, cells: &[BoxCell], w: &mut Writer<String>) {
    let texts = |of: &[String], w: &mut Writer<String>| {
        w.begin_array();
        of.iter().for_each(|t| w.string(t));
        w.end_array();
    };
    w.begin_object();
    w.key("variables");
    texts(names, w);
    if let Some(levels) = levels {
        w.key("levels");
        texts(levels, w);
    }
    w.key("cells");
    w.begin_array();
    for c in cells {
        w.begin_object();
        w.key("variable");
        w.string(&names[c.name]);
        if let Some(levels) = levels {
            w.key("level");
            w.string(&levels[c.level]);
        }
        w.key("stats");
        list(c.stats.map(Some), w);
        w.key("n");
        w.number(c.n as f64);
        w.key("range");
        list([Some(c.range.0), Some(c.range.1)], w);
        w.key("mean");
        number(Some(c.mean), w);
        if let Some((places, widths)) = &c.profile {
            w.key("profile");
            w.begin_object();
            for (key, numbers) in [("position", places), ("width", widths)] {
                w.key(key);
                list(numbers.iter().copied().map(Some), w);
            }
            w.end_object();
        }
        w.key("points");
        w.begin_array();
        for &(row, value) in &c.points {
            let row = u64::from(row) + 1;
            w.begin_object();
            w.key("value");
            number(Some(value), w);
            w.key("id");
            w.string(&row.to_string());
            w.key("index");
            w.number(row as f64);
            w.end_object();
        }
        w.end_array();
        w.end_object();
    }
    w.end_array();
    w.end_object();
}

/// Writes survival curves and the table under them.
fn curves_of(curves: &[Curve], risk: Option<&Risk>, w: &mut Writer<String>) {
    let whole = |n: &u64| Some(*n as f64);
    w.begin_object();
    w.key("curves");
    w.begin_array();
    for c in curves {
        w.begin_object();
        if let Some(name) = &c.name {
            w.key("name");
            w.string(name);
        }
        w.key("time");
        list(c.time.iter().copied().map(Some), w);
        w.key("survival");
        list(c.survival.iter().copied().map(Some), w);
        w.key("lower");
        list(c.band.iter().map(|b| b.map(|b| b.0)), w);
        w.key("upper");
        list(c.band.iter().map(|b| b.map(|b| b.1)), w);
        w.key("n_censor");
        list(c.n_censor.iter().map(whole), w);
        w.key("n_risk");
        list(c.n_risk.iter().map(whole), w);
        w.end_object();
    }
    w.end_array();
    if let Some(risk) = risk {
        w.key("risk");
        w.begin_object();
        w.key("time");
        list(risk.times.iter().copied().map(Some), w);
        w.key("counts");
        w.begin_array();
        for of in &risk.counts {
            list(of.iter().map(whole), w);
        }
        w.end_array();
        w.end_object();
    }
    w.end_object();
}

impl fmt::Display for Chart {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let chart = &*self.0;
        // A name with a space keeps its backticks.
        let name = |n: &String| match is_identifier(n) {
            true => n.clone(),
            false => Neutral.name(n),
        };
        let names = |of: &[String]| and_list(&of.iter().map(name).collect::<Vec<_>>());
        let kind = match chart.kind {
            ChartKind::Lines => "line chart",
            ChartKind::Bars => "bar chart",
            ChartKind::Boxes => "box plot",
            ChartKind::Violins => "violin plot",
            ChartKind::Heatmap => "heatmap",
            kind => kind.name(),
        };
        match &chart.of[..] {
            [] => write!(f, "{kind} of rows")?,
            of => write!(f, "{kind} of {}", names(of))?,
        }
        if !chart.by.is_empty() {
            write!(f, " by {}", names(&chart.by))?;
        }
        let (one, several) = chart.kind.drawn();
        write!(f, ", {}", pluralize(chart.points, one, several))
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
pub(crate) fn reading(zone: Option<&str>) -> impl Fn(i64) -> i64 + use<> {
    let read = (zone.and_then(|z| Zone::from_name(z).ok())).map(Zone::readings);
    // A reading past the range of civil date-times stays at its limit.
    move |micros| {
        read.as_ref()
            .and_then(|read| read(micros))
            .unwrap_or(micros)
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
    if !each_number(column, |x| number(x, w)) {
        (0..column.len()).for_each(|i| match text(column, i) {
            Some(t) => w.string(t),
            None => w.null(),
        });
    }
}

/// Gives `take` each cell of a column of numbers, or of times as milliseconds, and `None`
/// for a missing one; `false` for another column, whose cells it does not read.
pub(crate) fn each_number(column: &OwnedColumn, mut take: impl FnMut(Option<f64>)) -> bool {
    let whole = |c: &i32| (*c != i32::MIN).then_some(f64::from(*c));
    match column {
        OwnedColumn::Integer(x) => x.iter().for_each(|c| take(whole(c))),
        OwnedColumn::Double(x) => x.iter().for_each(|&c| take(Some(c))),
        OwnedColumn::Date(x) => x.iter().for_each(|c| take(whole(c).map(|d| d * DAY))),
        OwnedColumn::DateTime(x) => {
            let read = reading(x.zone());
            x.cells().iter().for_each(|&c| {
                take((c != i64::MIN).then(|| milliseconds(read(c))));
            });
        }
        OwnedColumn::CivilDatetime(x) => x
            .iter()
            .for_each(|&c| take((c != i64::MIN).then(|| milliseconds(c)))),
        _ => return false,
    }
    true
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

/// `column -> (names, positions)`: the texts of the groups of `column`, in the order of the
/// groups, and the position among them of the group of each row. No cell is missing.
pub(crate) fn grouped(column: &OwnedColumn) -> (Vec<String>, Vec<usize>) {
    let texts = group_texts(column);
    let at: HashMap<&str, usize> = texts.iter().enumerate().map(|(i, t)| (&**t, i)).collect();
    let label = label(column);
    let of_row = |i| at[&*label(i).expect("the text of a group")];
    let rows = (0..column.len()).map(of_row).collect();
    (texts.iter().map(|t| t.to_string()).collect(), rows)
}

/// The text of the cell `i` of `column` as a chart labels a group; `None` for a missing one.
pub(crate) fn cell_text(column: &OwnedColumn, i: usize) -> Option<String> {
    label(column)(i).map(Cow::into_owned)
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

/// The first row of each group of `column`, in the order of the groups. A chart holds no
/// row whose group is missing or infinite.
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
            Some(bits ^ (((bits >> 63) as u64) >> 1) as i64)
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
