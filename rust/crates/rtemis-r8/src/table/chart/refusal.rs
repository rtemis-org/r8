//! What a chart refuses, and what it says of the points that it leaves out.

use super::{ChartKind, MOST_BOX_POINTS, MOST_POINTS};
use crate::diagnostic::{
    Diagnostic, MISSING_VALUES, Object, PairKind, Received, Refusal, Severity, Suggestion,
};
use crate::message::{group_digits, pluralize};
use crate::metadata::ColumnKind;
use crate::problem::{Syntax, and_list, listed_names, or_list};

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
    /// Several rows have the same category and group, so that one bar has several values.
    Rows {
        /// The rows of the first such bar.
        rows: u64,
        /// The columns of the categories and the groups, each with its text in those rows.
        by: Vec<(String, String)>,
        /// The column of the values.
        value: String,
    },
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
    /// The chart has more points than a page draws.
    Points {
        points: u64,
        /// Whether each row is one point.
        of_rows: bool,
    },
    /// No row has a value in each column.
    NoPoints { rows: u64, columns: Vec<String> },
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
}

impl Why {
    /// What the argument must be, and what was given.
    fn parts(&self, s: &dyn Syntax) -> (String, String) {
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
                format!("{}, {} column", s.name(column), held.noun()),
            ),
            Why::NoEvent { column, held } => (
                "a column of logical values".to_string(),
                format!("{}, {} column", s.name(column), held.noun()),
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
                let of = |(column, text): &(String, String)| {
                    format!("{} is {}", s.name(column), s.string(text))
                };
                let of: Vec<String> = by.iter().map(of).collect();
                (
                    "a table with one row for each bar".to_string(),
                    format!(
                        "{} where {}",
                        pluralize(*rows, "row", "rows"),
                        and_list(&of)
                    ),
                )
            }
            Why::Excluded { by } => (
                match by {
                    Excluded::Group => "left out where `group` is given",
                    Excluded::SeveralY => "left out where `y` names several columns",
                    Excluded::SeveralValues => "left out where `value` names several columns",
                    Excluded::Times => "left out where `x` holds dates or date-times",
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

impl Refusal for ChartRefusal {
    fn code(&self) -> String {
        match self.why {
            Why::Sensitive { .. } => "chart_column_sensitive",
            Why::Kind { .. } | Why::NoEvent { .. } => "chart_column_type",
            Why::Negative { .. }
            | Why::Limits { .. }
            | Why::Landmarks { .. }
            | Why::EveryValue { .. }
            | Why::DensityOfTimes => "chart_option",
            Why::Groups { .. } => "chart_groups",
            Why::Rows { .. } => "chart_rows",
            Why::Excluded { .. } => "chart_arguments",
            Why::Points { .. } => "chart_points",
            Why::NoPoints { .. } => "chart_no_points",
        }
        .to_string()
    }

    fn kind(&self) -> PairKind {
        PairKind::Argument
    }

    fn headline(&self, s: &dyn Syntax) -> String {
        let (expected, given) = self.why.parts(s);
        let name = s.name(self.argument);
        match self.why {
            Why::Excluded { .. } => format!("{name} must be {expected}."),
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
        self.why.parts(s).0
    }

    fn received(&self, s: &dyn Syntax) -> Received {
        Received {
            text: Some(self.why.parts(s).1),
            ..Received::of(Object::Other)
        }
    }

    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        let words = match &self.why {
            Why::Sensitive { .. } => "name another column, since a chart shows each value",
            Why::Kind { .. } if self.argument == "color" => {
                "write `group` in place of `color` for a column that is not of numbers"
            }
            // A distribution has a bar for each category.
            Why::Kind { column, .. }
                if self.kind == ChartKind::Histogram && s.has("R8::distribution") =>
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
            Why::Groups { .. } if self.argument == "category" => {
                "keep the rows of fewer categories with `filter()` before the chart"
            }
            // The mean of the values of each bar, as the most frequent chart draws it.
            Why::Rows { by, value, .. } => {
                let bare = |n: &str| match s.is_identifier(n) {
                    true => n.to_string(),
                    false => s.name(n),
                };
                let names: Vec<String> = by.iter().map(|(column, _)| bare(column)).collect();
                let mut read = by.iter().map(|(column, _)| column).chain([value]);
                let mark = if read.all(|n| s.is_identifier(n)) {
                    "`"
                } else {
                    ""
                };
                let by = match &names[..] {
                    [one] => one.clone(),
                    some => format!("[{}]", some.join(", ")),
                };
                // Code that holds a name in backticks stands without a pair around it.
                let value = bare(value);
                return vec![Suggestion::words(format!(
                    "calculate one value for each bar first, such as {mark}summarize({{{value}: mean({value})}}, by = {by}){mark}"
                ))];
            }
            Why::Groups {
                is_number: true, ..
            } if self.kind == ChartKind::Scatter => {
                "write `color` in place of `group` for a column of many numbers"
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
                Excluded::Times => "leave out `equal_axes`",
            },
            Why::DensityOfTimes => {
                "write `\"percent\"`, since the bars of the calendar differ in width"
            }
            Why::Limits { is_time: true, .. } => {
                "write the limits as in `[\"2026-01-01\", \"2026-12-31\"]`"
            }
            Why::Limits { .. } => "write the limits as in `[0, 100]`",
            Why::EveryValue { .. } => "leave out `points` to draw the outliers alone",
            Why::Landmarks { .. } => "write the times as in `[12, 24]`",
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
        let state = match self.is_infinite {
            true => "missing or infinite",
            false => "missing",
        };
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

/// The outliers that a box plot leaves out, since they are more than it draws.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct OutliersMissing {
    pub outliers: u64,
}

impl OutliersMissing {
    /// The message, for information.
    pub fn record(&self, _: &dyn Syntax) -> Diagnostic {
        let headline = format!(
            "The chart draws its boxes without their {} outliers, since it draws at most {} points.",
            group_digits(self.outliers),
            group_digits(MOST_BOX_POINTS)
        );
        let function = ChartKind::Boxes.qualified().to_string();
        Diagnostic {
            function: Some(function),
            ..Diagnostic::new("chart_outliers", MISSING_VALUES, Severity::Info, headline)
        }
    }
}
