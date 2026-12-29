//! What a chart refuses, and what it says of the points that it leaves out.

use super::fit::{FEWEST_PLACES, FEWEST_POINTS, Family, NoFit};
use super::{ChartKind, MOST_BOX_POINTS, MOST_POINTS};
use crate::diagnostic::call::{CallExpr, call, reference};
use crate::diagnostic::{
    Diagnostic, MISSING_VALUES, Object, PairKind, Received, Refusal, Severity, Suggestion,
};
use crate::emit::number_text;
use crate::message::{group_digits, pluralize};
use crate::metadata::ColumnKind;
use crate::problem::{Syntax, and_list, listed_names, or_list};

/// The code of a column of another kind than its argument takes.
pub(crate) const COLUMN_TYPE: &str = "chart_column_type";
/// The code of a table that gives no point.
pub(crate) const NO_POINTS: &str = "chart_no_points";

/// The refusal of a call that draws a chart.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct ChartRefusal {
    pub kind: ChartKind,
    /// The parameter whose argument is refused.
    pub argument: &'static str,
    pub why: Why,
}

/// Why a chart refuses an argument.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum Why {
    /// The column named is sensitive.
    Sensitive { column: String },
    /// The column named is of another kind than the argument takes.
    Kind {
        column: String,
        held: ColumnKind,
        /// Whether the argument takes dates and date-times as well as numbers.
        takes_times: bool,
    },
    /// The column named does not say of each row whether the event happened.
    NoEvent { column: String, held: ColumnKind },
    /// The column named holds a number below zero.
    Negative { column: String },
    /// The column named has more distinct values than a chart has groups.
    Groups {
        column: String,
        is_number: bool,
        most: usize,
    },
    /// Several rows have the same category and group, or the same place on a line, so that
    /// one bar or one point has several values.
    Rows {
        /// The rows of the first such bar or point.
        rows: u64,
        /// The columns that tell the bars or the points apart, each with its cell in those rows.
        by: Vec<At>,
        /// The columns of the values.
        values: Vec<String>,
    },
    /// Two orders of one pair have different values, of which a symmetric heatmap has one.
    Asymmetric { pairs: [Pair; 2] },
    /// Another argument that the call gives excludes this one.
    Excluded { by: Excluded },
    /// The height of a bar is a density, and the bars of times differ in width.
    DensityOfTimes,
    /// The limits of an axis are not two values of the axis, the lower first.
    Limits {
        /// The argument, as the core writes it.
        given: String,
        is_time: bool,
    },
    /// Every value beside its box is asked for, and they are more than a box plot draws.
    EveryValue { values: u64 },
    /// The times to label are not numbers from 0 up; the argument, as the core writes it.
    Landmarks { given: String },
    /// Points have no fit.
    Fit { of: FitRefused },
    /// The family stated is another than that of logical values.
    FamilyOfLogical { column: String, family: Family },
    /// The column named holds a value that the family does not take.
    Outcomes { column: String, family: Family },
    /// The chart has more points than a page draws.
    Points {
        points: u64,
        /// Whether each row is one point.
        of_rows: bool,
    },
    /// No row has a value in each column.
    NoPoints { rows: u64, columns: Vec<String> },
}

/// The number of a pair of names.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct Pair {
    pub names: (String, String),
    pub value: f64,
}

/// The cell that several rows have in one column.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct At {
    pub column: String,
    pub text: String,
    /// Whether the cell is a number, which a message writes without quotes.
    pub is_number: bool,
}

/// What excludes an argument.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Excluded {
    /// `group`, which sets the color of a point too.
    Group,
    /// Several columns of `y`, whose points the color tells apart.
    SeveralY,
    /// Several columns of `value`, each of which has its own place along the axis.
    SeveralValues,
    /// A horizontal axis of dates or date-times, whose unit is another than that of `y`.
    Times,
    /// A horizontal axis of categories, which has no range.
    Categories,
    /// Lines without `area`, whose fill shows the part of each in a sum.
    NoArea,
    /// Points without `fit`, which alone draws a curve.
    NoFit,
    /// A family that has no part of the variance explained.
    NoVariance,
}

/// Points without a fit: why, and the columns of their two axes.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct FitRefused {
    pub why: NoFit,
    pub x: String,
    pub y: String,
}

impl FitRefused {
    /// What the argument must be, and what was given.
    fn parts(&self, s: &dyn Syntax) -> (String, String) {
        let (x, y) = (s.name(&self.x), s.name(&self.y));
        match self.why {
            NoFit::Rows(n) => (
                format!("a table of at least {FEWEST_POINTS} points for a fit"),
                format!("of {n}"),
            ),
            NoFit::OnePlace => (
                "a column of at least 2 distinct values for a fit".to_string(),
                format!("{x}, which has 1 distinct value"),
            ),
            NoFit::Places(n) => (
                format!("a column of at least {FEWEST_PLACES} distinct values for a smooth curve"),
                format!(
                    "{x}, which has {}",
                    pluralize(n, "distinct value", "distinct values")
                ),
            ),
            NoFit::OneOutcome => (
                "a column of at least 2 distinct values for a fit".to_string(),
                format!("{y}, which has 1 distinct value"),
            ),
            NoFit::Separated => (
                format!("a column that changes more than once along {x}"),
                format!("{y}, which changes at one value of {x} alone"),
            ),
            NoFit::Alike { in_groups } => match in_groups {
                true => (
                    "a column whose groups have at least 2 distinct values".to_string(),
                    format!("{y}, which has 1 distinct value in each group"),
                ),
                false => (
                    "a column of at least 2 distinct values".to_string(),
                    format!("{y}, which has 1 distinct value"),
                ),
            },
            NoFit::Steps => (
                format!(
                    "{} for points that are too few or change too abruptly for a smooth curve",
                    s.string("glm")
                ),
                s.string("gam"),
            ),
            NoFit::Unsteady => (
                "left out for points whose curve cannot be calculated".to_string(),
                "given".to_string(),
            ),
        }
    }

    /// Why a group of points has no curve, as a clause.
    fn reason(&self, s: &dyn Syntax) -> String {
        let (x, y) = (s.name(&self.x), s.name(&self.y));
        match self.why {
            NoFit::Rows(n) => {
                let of = pluralize(n, "point", "points");
                format!("it has {of}, and a fit needs at least {FEWEST_POINTS}")
            }
            NoFit::OnePlace => format!("all its points have one value of {x}"),
            NoFit::Places(n) => format!(
                "it has {n} distinct values of {x}, and a smooth curve needs at least {FEWEST_PLACES}"
            ),
            NoFit::OneOutcome => format!("all its points have one value of {y}"),
            NoFit::Separated => format!("its {y} changes at one value of {x} alone"),
            NoFit::Alike { .. } => format!("all its rows have one value of {y}"),
            NoFit::Steps => {
                "its points are too few or change too abruptly for a smooth curve".to_string()
            }
            NoFit::Unsteady => "its curve cannot be calculated".to_string(),
        }
    }
}

/// The text of a family, as `fit_family` takes it.
fn family_text(family: Family) -> &'static str {
    match family {
        Family::Gaussian => "gaussian",
        Family::Binomial => "binomial",
        Family::Poisson => "poisson",
    }
}

impl Why {
    /// What the argument must be, and what was given.
    fn parts(&self, kind: ChartKind, s: &dyn Syntax) -> (String, String) {
        match self {
            Why::Sensitive { column } => (
                "a column that is not sensitive".to_string(),
                format!("{}, which the table marks as sensitive", s.name(column)),
            ),
            Why::Kind {
                column,
                held,
                takes_times,
            } => (
                match takes_times {
                    true => "a column of numbers, dates, or date-times",
                    false => "a column of numbers",
                }
                .to_string(),
                format!("{}, {} column", s.name(column), held.noun_in(s)),
            ),
            Why::NoEvent { column, held } => (
                "a column of logical values".to_string(),
                format!("{}, {} column", s.name(column), held.noun_in(s)),
            ),
            Why::Negative { column } => (
                "a column of numbers from 0 up".to_string(),
                format!("{}, which holds a negative number", s.name(column)),
            ),
            Why::Groups { column, most, .. } => (
                format!(
                    "a column of at most {} distinct values",
                    group_digits(*most as u64)
                ),
                format!("{}, which has more", s.name(column)),
            ),
            Why::Rows { rows, by, .. } => {
                let of = |at: &At| {
                    let cell = match at.is_number {
                        true => at.text.clone(),
                        false => s.string(&at.text),
                    };
                    format!("{} is {cell}", s.name(&at.column))
                };
                let of: Vec<String> = by.iter().map(of).collect();
                (
                    format!("a table with one row for each {}", each(kind)),
                    format!(
                        "{} where {}",
                        pluralize(*rows, "row", "rows"),
                        and_list(&of)
                    ),
                )
            }
            Why::Asymmetric { pairs } => {
                let of = |pair: &Pair| {
                    let (x, y) = &pair.names;
                    let value = number_text(pair.value);
                    format!("{value} for {} and {}", s.string(x), s.string(y))
                };
                (
                    "left out where the two orders of a pair have different values".to_string(),
                    format!("{}, and {}", of(&pairs[0]), of(&pairs[1])),
                )
            }
            Why::Excluded { by } => (
                match by {
                    Excluded::Group => "left out where `group` is given",
                    Excluded::SeveralY => "left out where `y` names several columns",
                    Excluded::SeveralValues => "left out where `value` names several columns",
                    Excluded::Times => "left out where `x` holds dates or date-times",
                    Excluded::Categories => "left out where `x` names a column of categories",
                    Excluded::NoArea => "left out where `area` is left out",
                    Excluded::NoFit => "left out where `fit` is left out",
                    Excluded::NoVariance => "left out for a curve of logical values or of counts",
                }
                .to_string(),
                "given".to_string(),
            ),
            Why::DensityOfTimes => (
                format!(
                    "{} where `x` holds dates or date-times",
                    or_list(&["count", "probability", "percent"].map(|n| s.string(n)))
                ),
                s.string("density"),
            ),
            Why::Limits { given, is_time } => (
                match is_time {
                    true => "a list of two dates in quotes, the earlier first",
                    false => "a list of two numbers, the lower first",
                }
                .to_string(),
                given.clone(),
            ),
            Why::EveryValue { values } => (
                format!(
                    "{} for more than {} values",
                    or_list(&["outliers", "none"].map(|n| s.string(n))),
                    group_digits(MOST_BOX_POINTS)
                ),
                format!("{} for {}", s.string("all"), group_digits(*values)),
            ),
            Why::Landmarks { given } => (
                "a number or a list of numbers, from 0 up".to_string(),
                given.clone(),
            ),
            Why::Fit { of } => of.parts(s),
            Why::FamilyOfLogical { column, family } => (
                format!(
                    "{} for the logical values of {}",
                    s.string("binomial"),
                    s.name(column)
                ),
                s.string(family_text(*family)),
            ),
            Why::Outcomes { column, family } => (
                format!(
                    "{} for the family {}",
                    match family {
                        Family::Binomial => "a column of logical values, or of 0 and 1,",
                        _ => "a column of whole numbers from 0 up",
                    },
                    s.string(family_text(*family))
                ),
                format!(
                    "{}, which holds {}",
                    s.name(column),
                    match family {
                        Family::Binomial => "other numbers",
                        _ => "a negative number or a fraction",
                    }
                ),
            ),
            Why::Points { points, of_rows } => {
                let what = if *of_rows { "rows" } else { "points" };
                (
                    format!("a table of at most {} {what}", group_digits(MOST_POINTS)),
                    format!("of {}", group_digits(*points)),
                )
            }
            Why::NoPoints { rows, columns } => (
                match &listed_names(columns, s)[..] {
                    [one] => {
                        format!("a table with a row in which {one} is neither missing nor infinite")
                    }
                    some => format!(
                        "a table with a row in which {} are neither missing nor infinite",
                        and_list(some)
                    ),
                },
                match rows {
                    0 => "a table without rows".to_string(),
                    n => format!("{} without one", pluralize(*n, "row", "rows")),
                },
            ),
        }
    }
}

/// What a chart of the kind `kind` draws of one row, in the singular.
fn each(kind: ChartKind) -> &'static str {
    match kind {
        ChartKind::Lines => "point of a line",
        ChartKind::Heatmap => "cell",
        _ => "bar",
    }
}

impl Refusal for ChartRefusal {
    fn code(&self) -> String {
        match self.why {
            Why::Sensitive { .. } => "chart_column_sensitive",
            Why::Kind { .. } | Why::NoEvent { .. } => COLUMN_TYPE,
            Why::Negative { .. }
            | Why::Limits { .. }
            | Why::Landmarks { .. }
            | Why::EveryValue { .. }
            | Why::FamilyOfLogical { .. }
            | Why::Outcomes { .. }
            | Why::DensityOfTimes => "chart_option",
            Why::Groups { .. } => "chart_groups",
            Why::Rows { .. } => "chart_rows",
            Why::Excluded { .. } | Why::Asymmetric { .. } => "chart_arguments",
            Why::Points { .. } => "chart_points",
            Why::Fit { .. } => "chart_fit",
            Why::NoPoints { .. } => NO_POINTS,
        }
        .to_string()
    }

    fn kind(&self) -> PairKind {
        PairKind::Argument
    }

    fn headline(&self, s: &dyn Syntax) -> String {
        let (expected, given) = self.why.parts(self.kind, s);
        let name = s.name(self.argument);
        match self.why {
            Why::Excluded { .. }
            | Why::Fit {
                of:
                    FitRefused {
                        why: NoFit::Unsteady,
                        ..
                    },
            } => format!("{name} must be {expected}."),
            Why::Asymmetric { .. } => format!("{name} must be {expected}, such as {given}."),
            Why::Points { points, of_rows } => format!(
                "{name} must have at most {} {} to draw, not {}.",
                group_digits(MOST_POINTS),
                if of_rows { "rows" } else { "points" },
                group_digits(points)
            ),
            Why::NoPoints { rows, .. } => format!(
                "{name} must be {expected}, and {}.",
                match rows {
                    0 => "it has no rows",
                    _ => "it has no such row",
                }
            ),
            _ => format!("{name} must be {expected}, not {given}."),
        }
    }

    fn expected(&self, s: &dyn Syntax) -> String {
        self.why.parts(self.kind, s).0
    }

    fn received(&self, s: &dyn Syntax) -> Received {
        Received {
            text: Some(self.why.parts(self.kind, s).1),
            ..Received::of(Object::Other)
        }
    }

    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        let words = match &self.why {
            Why::Sensitive { .. } => "name another column, since a chart shows each value",
            Why::Kind { .. } if self.argument == "color" => {
                "write `group` in place of `color` for a column that is not of numbers"
            }
            Why::Kind {
                held: ColumnKind::Logical,
                ..
            } if self.kind == ChartKind::Scatter && self.argument == "y" => {
                "write `fit = \"glm\"` too, whose curve is the probability along `x`"
            }
            // A histogram has bars of the calendar.
            Why::Kind {
                column,
                held: ColumnKind::Date | ColumnKind::DateTime | ColumnKind::CivilDatetime,
                ..
            } if self.kind == ChartKind::Density => {
                let name = s.name(column);
                let words = format!("draw the counts of {name} with `draw_histogram()`");
                return vec![Suggestion::words(words)];
            }
            // A distribution has a bar for each category.
            Why::Kind { column, .. }
                if matches!(self.kind, ChartKind::Histogram | ChartKind::Density)
                    && s.has("R8::distribution") =>
            {
                let name = s.name(column);
                let words = format!("count the values of {name} with `distribution()`");
                return vec![Suggestion::words(words)];
            }
            Why::NoEvent { column, held } => {
                // Code that holds a name in backticks stands without a pair around it.
                let (name, mark) = match s.is_identifier(column) {
                    true => (column.clone(), "`"),
                    false => (s.name(column), ""),
                };
                let value = match held {
                    ColumnKind::Integer | ColumnKind::Double => "1".to_string(),
                    ColumnKind::Character | ColumnKind::Factor { .. } => s.string("yes"),
                    _ => return Vec::new(),
                };
                return vec![Suggestion::words(format!(
                    "calculate such a column first, as {mark}set({{is_event: {name} == {value}}}){mark} does where {value} stands for the event"
                ))];
            }
            Why::Kind { .. } | Why::Negative { .. } => return Vec::new(),
            Why::Groups {
                is_number: true, ..
            } if self.argument == "category" => {
                "write `draw_histogram()` for the counts of a column of many numbers"
            }
            Why::Groups { .. } if ["category", "x", "y"].contains(&self.argument) => {
                "keep the rows of fewer categories with `filter()` before the chart"
            }
            // The mean of the values of each, as the most frequent chart draws it.
            Why::Rows { by, values, .. } => {
                let mean = |v: &String| call("mean", &[("", reference(v))]);
                let means: Vec<(&str, CallExpr)> = values.iter().map(|v| (&**v, mean(v))).collect();
                let mut columns: Vec<CallExpr> = by.iter().map(|at| (&at.column).into()).collect();
                let columns = match columns.len() {
                    1 => columns.remove(0),
                    _ => CallExpr::Vector(columns),
                };
                let summary = s.call(&call(
                    "R8::summarize",
                    &[("", call("R8::calcs", &means)), ("by", columns)],
                ));
                // Code that holds a name in backticks stands without a pair around it.
                let mark = if summary.contains('`') { "" } else { "`" };
                let each = each(self.kind);
                let mut of = Vec::new();
                // The rows of several lines, of which the call names no column.
                if self.kind == ChartKind::Lines && by.len() == 1 {
                    of.push(Suggestion::words(
                        "name the column that tells the lines apart, such as the patient, in `group`",
                    ));
                }
                of.push(Suggestion::words(format!(
                    "calculate one value for each {each} first, such as {mark}{summary}{mark}"
                )));
                return of;
            }
            Why::Groups {
                is_number: true, ..
            } if self.kind == ChartKind::Scatter => {
                "write `color` in place of `group` for a column of many numbers"
            }
            Why::Groups { .. } if self.kind == ChartKind::Lines => {
                "keep the rows of fewer groups with `filter()` before the chart, or draw one line of the means that `summarize()` gives for each value of `x`"
            }
            Why::Groups { .. } => "keep the rows of fewer groups with `filter()` before the chart",
            Why::Excluded { by } => match by {
                Excluded::Group => "leave out `color` or `group`, since both color the points",
                Excluded::SeveralY => {
                    "leave out `color`, or name one column in `y`, since the color of a point tells the columns apart"
                }
                Excluded::SeveralValues => {
                    "write `group` in place of `category`, or name one column in `value`"
                }
                Excluded::Times if self.argument == "fit" => {
                    "add a column of the days since a first date, and name it in `x`"
                }
                Excluded::Times => "leave out `equal_axes`",
                Excluded::Categories => {
                    "leave out `xlim`, and choose the categories with `filter()` before the chart"
                }
                Excluded::NoFit => "write `fit` too, such as `fit = \"gam\"`",
                Excluded::NoVariance => "leave out `rsq`",
                Excluded::NoArea => {
                    "write `area` too, whose fill shows the part of each line in the sum"
                }
            },
            Why::DensityOfTimes => {
                "write `\"percent\"`, since the bars of the calendar differ in width"
            }
            Why::Limits { is_time: true, .. } => {
                "write the limits as in `[\"2026-01-01\", \"2026-12-31\"]`"
            }
            Why::Limits { .. } => "write the limits as in `[0, 100]`",
            Why::EveryValue { .. } => "leave out `points` to draw the outliers alone",
            Why::Asymmetric { .. } => "leave out `symmetric`",
            Why::Landmarks { .. } => "write the times as in `[12, 24]`",
            Why::Fit { of } => match of.why {
                NoFit::Places(_) | NoFit::Steps => "write `fit = \"glm\"` for a straight line",
                NoFit::Separated => "leave out `fit`, since no curve can follow a sudden step",
                NoFit::Alike { .. } => {
                    "write `bandwidth` too, such as `bandwidth = 1`, for a curve around each value"
                }
                _ => "leave out `fit`",
            },
            Why::FamilyOfLogical { .. } => "leave out `fit_family`",
            Why::Outcomes { .. } => "leave out `fit_family` for a curve of numbers",
            Why::Points { .. } => "keep fewer rows with `filter()` before the chart",
            Why::NoPoints { rows: 0, .. } => return Vec::new(),
            Why::NoPoints { .. } => "name columns that have their values in the same rows",
        };
        vec![Suggestion::words(words)]
    }

    fn function(&self) -> Option<String> {
        Some(self.kind.qualified().to_string())
    }

    fn argument(&self) -> Option<&str> {
        Some(self.argument)
    }
}

/// The points that a chart leaves out.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct PointsMissing {
    pub kind: ChartKind,
    pub left_out: u64,
    /// The points of the chart with those left out, or the rows of a histogram.
    pub of: u64,
    /// Whether a chart of several columns of values counts each value of a row.
    pub of_values: bool,
    /// The columns in which a value is missing.
    pub columns: Vec<String>,
    /// Whether an infinite value leaves one of them out.
    pub is_infinite: bool,
}

impl PointsMissing {
    /// The message, for information.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let left_out = group_digits(self.left_out);
        let columns = or_list(&listed_names(&self.columns, s));
        let state = missing(self.is_infinite);
        // "Of 8 values, whose value" would give one word two meanings.
        let headline = match (self.of_values, self.kind) {
            (true, _) => {
                let of = pluralize(self.of, "value", "values");
                format!("The chart leaves out {left_out} of {of}, since {columns} is {state}.")
            }
            (false, kind) => {
                let of = match kind {
                    ChartKind::Scatter => pluralize(self.of, "point", "points"),
                    _ => pluralize(self.of, "row", "rows"),
                };
                format!(
                    "The chart leaves out {left_out} of {of}, whose value of {columns} is {state}."
                )
            }
        };
        Diagnostic {
            function: Some(self.kind.qualified().to_string()),
            ..Diagnostic::new(
                "chart_points_missing",
                MISSING_VALUES,
                Severity::Info,
                headline,
            )
        }
    }
}

/// The breaks of lines at the rows without a value.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct GapsMissing {
    pub kind: ChartKind,
    pub gaps: u64,
    /// The points of the lines, or the cells that a row gives, with those that lack a value.
    pub of: u64,
    /// The columns in which a value is missing.
    pub columns: Vec<String>,
    /// Whether one of the values is infinite.
    pub is_infinite: bool,
}

impl GapsMissing {
    /// The message, for information.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let gaps = group_digits(self.gaps);
        let what = match self.kind {
            ChartKind::Heatmap => {
                let cells = pluralize(self.of, "cell", "cells");
                format!("The chart leaves {gaps} of {cells} empty")
            }
            _ => {
                let points = pluralize(self.of, "point", "points");
                format!("The chart has a gap at {gaps} of {points}")
            }
        };
        let columns = or_list(&listed_names(&self.columns, s));
        let missing = missing(self.is_infinite);
        let headline = format!("{what}, since {columns} is {missing}.");
        Diagnostic {
            function: Some(self.kind.qualified().to_string()),
            ..Diagnostic::new("chart_gaps", MISSING_VALUES, Severity::Info, headline)
        }
    }
}

/// The groups of points without a curve, where others of the chart have one.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct Curveless {
    pub kind: ChartKind,
    pub missing: u64,
    /// The groups of points, with those that have a curve.
    pub of: u64,
    /// The first group without a curve; `None` where its points are those of a column.
    pub group: Option<String>,
    pub first: FitRefused,
}

impl Curveless {
    /// The message, for information.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let first = match &self.group {
            Some(group) => s.string(group),
            None => s.name(&self.first.y),
        };
        let groups = match self.kind {
            ChartKind::Density => "groups",
            _ => "groups of points",
        };
        let without = match self.missing {
            1 => first,
            n => format!(
                "{} of {} {groups}, such as {first}",
                group_digits(n),
                group_digits(self.of)
            ),
        };
        let reason = self.first.reason(s);
        let headline = format!("The chart has no curve for {without}, since {reason}.");
        Diagnostic {
            function: Some(self.kind.qualified().to_string()),
            ..Diagnostic::new("chart_no_curve", MISSING_VALUES, Severity::Info, headline)
        }
    }
}

/// What the values are that a chart does not draw.
fn missing(is_infinite: bool) -> &'static str {
    match is_infinite {
        true => "missing or infinite",
        false => "missing",
    }
}

/// The outliers that a box plot leaves out, since they are more than it draws.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct OutliersMissing {
    pub kind: ChartKind,
    pub outliers: u64,
}

impl OutliersMissing {
    /// The message, for information.
    pub fn record(&self, _: &dyn Syntax) -> Diagnostic {
        let headline = format!(
            "The chart draws its {} without their {} outliers, since it draws at most {} points.",
            match self.kind {
                ChartKind::Violins => "violins",
                _ => "boxes",
            },
            group_digits(self.outliers),
            group_digits(MOST_BOX_POINTS)
        );
        let function = self.kind.qualified().to_string();
        Diagnostic {
            function: Some(function),
            ..Diagnostic::new("chart_outliers", MISSING_VALUES, Severity::Info, headline)
        }
    }
}
