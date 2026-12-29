//! The refusals of a join: arguments that name no keys or keys of kinds that
//! do not compare, tables that share no name where `by` is not given, names
//! that the result would hold twice, matches that breach the call's
//! `relationship` or `must_match`, a result of more rows than a table
//! holds, and a need of memory above the setting `memory_limit`. Each is a record of the catalog's codes `join_*`; a refusal of a
//! call whose keys are the names that both tables share also says so
//! ([`JoinRefusal::SharedKeys`]).

use super::ordered::{Arg, Bounds, DistanceProblem};
use super::{How, MustMatch, Relationship, Side};
use crate::diagnostic::call::{CallExpr, call, field_type, reference};
use crate::diagnostic::{Object, PairKind, Received, Refusal, Suggestion};
use crate::ir::FieldType;
use crate::ir::notation::notation;
use crate::memory::{self, MemoryRefusal, refusal_of, result_rows_text};
use crate::message::{group_digits, pluralize};
use crate::metadata::ColumnKind;
use crate::problem::{
    Lit, Position, Syntax, and_list, column_levels, hides_content, neutral_of, others, series,
};
use crate::rules::{Shown, TableNotRead};

/// The rows that a record lists at most.
pub const LISTED: usize = 5;

/// The arguments of a call of a join that a suggested call repeats.
#[derive(Debug, Clone, PartialEq)]
pub struct Given {
    /// The qualified name of the function: `R8::join`, `R8::join_asof`, or
    /// `R8::join_overlap`.
    pub function: &'static str,
    /// The kind of join.
    pub how: How,
    /// The keys of `x`, as the call names them or, where it does not give
    /// `by`, the names that both tables share, in the order of `x`.
    pub by: Box<[String]>,
    /// The keys of `y`, where the call names them by `by_y`.
    pub by_y: Option<Box<[String]>>,
    /// Whether the call took its keys by default, as the names that both
    /// tables share.
    pub shared: bool,
    /// The arguments of the ordered match of an as-of or an overlap join that
    /// the call gives, in the order of the function's parameters
    /// (`Ordered::given()`).
    pub ordered: Vec<(&'static str, Arg)>,
}

impl Given {
    /// The arguments of a call of `r8join()`, without an ordered match.
    pub fn of_join(
        how: How,
        by: Box<[String]>,
        by_y: Option<Box<[String]>>,
        shared: bool,
    ) -> Given {
        Given {
            function: "R8::join",
            how,
            by,
            by_y,
            shared,
            ordered: Vec::new(),
        }
    }

    /// The call of a join with the given call's tables, its keys by name, the
    /// arguments of its ordered match, its kind where it is not the default,
    /// and `more`.
    pub(crate) fn call(&self, more: &[(&str, CallExpr)]) -> CallExpr {
        let mut args = vec![
            ("x", reference("x")),
            ("y", reference("y")),
            ("by", keys_value(&self.by)),
        ];
        if let Some(by_y) = &self.by_y {
            args.push(("by_y", keys_value(by_y)));
        }
        for (name, a) in &self.ordered {
            args.push((name, arg_value(a)));
        }
        if self.how != How::Left && !more.iter().any(|(k, _)| *k == "how") {
            args.push(("how", text_value(self.how.name())));
        }
        args.extend(more.iter().cloned());
        call(self.function, &args)
    }
}

/// The value of an argument of a suggested call: a text, texts, a logical,
/// an integer, a number, or a duration of the number and the unit that the
/// call gives, which each host's syntax writes ([`CallExpr::Duration`]).
pub(crate) fn arg_value(a: &Arg) -> CallExpr {
    match a {
        Arg::Text(t) => CallExpr::from(t),
        Arg::Texts(t) => keys_value(t),
        Arg::Flag(b) => CallExpr::from(*b),
        Arg::Integer(n) => CallExpr::Integer(i64::from(*n)),
        Arg::Number(n) => CallExpr::from(*n),
        Arg::Duration { value, unit } => CallExpr::Duration {
            value: *value,
            unit: *unit,
        },
    }
}

/// The value of the text `t` in a suggested call.
fn text_value(t: &str) -> CallExpr {
    arg_value(&Arg::Text(t.to_string()))
}

/// A key whose matches breach a relationship: its value in each key column,
/// the first row that holds it, and the rows of the other table that it
/// matches.
#[derive(Debug, Clone, PartialEq)]
pub struct Breach {
    /// The key's value in each key column, by the column's name.
    pub key: Vec<(String, Shown)>,
    /// The first row that holds it, from 0.
    pub row: u64,
    /// The first rows of the other table that it matches, from 0.
    pub matches: Vec<u64>,
    /// The number of rows of the other table that it matches.
    pub count: u64,
}

/// A row that matches no row of the other table: its place, from 0, and its
/// key's value in each key column.
#[derive(Debug, Clone, PartialEq)]
pub struct Unmatched {
    /// The row, from 0.
    pub row: u64,
    /// Its key's value in each key column, by the column's name.
    pub key: Vec<(String, Shown)>,
}

/// A join that the call's arguments or the tables' rows refuse.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum JoinRefusal {
    /// `by` names no column.
    ByEmpty,
    /// `by_y` holds another number of names than `by`.
    ByCount {
        /// The names of `by`.
        by: u64,
        /// The names of `by_y`.
        by_y: u64,
    },
    /// An argument of keys that names a column twice.
    KeyRepeated {
        /// The argument, `by` or `by_y`.
        argument: String,
        /// The name.
        name: String,
        /// Its second position in the argument, from 0.
        at: u64,
    },
    /// A key that is no column of its table.
    KeyUnknown {
        /// The table.
        table: Side,
        /// The argument that names it, `by` or `by_y`.
        argument: String,
        /// The name.
        name: String,
        /// The nearest name of a column of the table, where one is near.
        nearest: Option<String>,
    },
    /// A key column whose cells do not read.
    KeyUnread {
        /// The table.
        table: Side,
        /// The column.
        name: String,
        /// Why its cells do not read.
        why: TableNotRead,
    },
    /// A table that does not read.
    TableUnread {
        /// The table.
        table: Side,
        /// Why it does not read.
        why: TableNotRead,
    },
    /// A key column of a type that no join compares.
    KeyType {
        /// The table.
        table: Side,
        /// The column.
        name: String,
        /// Its type.
        ty: Box<FieldType>,
    },
    /// Two keys of kinds that do not compare.
    KeyKinds {
        /// The key of `x`.
        x: String,
        /// The key of `y`.
        y: String,
        /// The kind of the key of `x`.
        x_kind: ColumnKind,
        /// The kind of the key of `y`.
        y_kind: ColumnKind,
    },
    /// Two keys whose units differ.
    KeyUnits {
        /// The key of `x`.
        x: String,
        /// The key of `y`.
        y: String,
        /// The unit of the key of `x`.
        x_unit: String,
        /// The unit of the key of `y`.
        y_unit: String,
    },
    /// Keys of a right or a full join of two kinds.
    OuterKinds {
        /// The kind of join.
        how: How,
        /// The key of `x`.
        x: String,
        /// The key of `y`.
        y: String,
        /// The kind of the key of `x`.
        x_kind: ColumnKind,
        /// The kind of the key of `y`.
        y_kind: ColumnKind,
        /// The type of the key of `x`, which a conversion of the key of `y`
        /// takes.
        x_type: Box<FieldType>,
        /// The type of `x` or of `y` marks the key `sensitive`.
        sensitive: bool,
    },
    /// Factor keys of a right or a full join of other levels, another order
    /// of them, or another ordered flag.
    OuterLevels {
        /// The kind of join.
        how: How,
        /// The key of `x`.
        x: String,
        /// The key of `y`.
        y: String,
        /// The levels of the key of `y`, in order.
        y_levels: Vec<String>,
        /// Whether the key of `y` is ordered.
        y_ordered: bool,
        /// The type of the key of `x`, which a conversion of the key of `y`
        /// takes.
        x_type: Box<FieldType>,
        /// The type of `x` or of `y` marks the key `sensitive`.
        sensitive: bool,
    },
    /// Columns of `y` outside its keys whose names `x` holds.
    Names {
        /// The names.
        names: Vec<String>,
        /// The refused call's arguments.
        given: Box<Given>,
    },
    /// Names that the result holds twice with `suffix_y`.
    SuffixNames {
        /// The suffix.
        suffix: String,
        /// The names.
        names: Vec<String>,
    },
    /// Matches that breach `relationship`.
    Relationship {
        /// The relationship.
        relationship: Relationship,
        /// The strictest relationship that admits the matches of the two tables.
        admits: Relationship,
        /// The table whose rows match several rows of the other.
        side: Side,
        /// The number of keys that match several rows.
        keys: u64,
        /// The first of those keys.
        first: Breach,
        /// The refused call's arguments.
        given: Box<Given>,
    },
    /// Rows that match no row of the other table, against `must_match`.
    MustMatch {
        /// The value of `must_match`.
        must_match: MustMatch,
        /// The table of the rows.
        side: Side,
        /// Their number.
        count: u64,
        /// The first of them.
        first: Vec<Unmatched>,
        /// The refused call's arguments.
        given: Box<Given>,
    },
    /// A result of more rows than a table holds, or a table of more rows than
    /// a join reads.
    Rows {
        /// The rows.
        rows: u64,
        /// The table of those rows, or `None` for the result.
        table: Option<Side>,
    },
    /// A need of memory that the limit refuses, or an allocation that the
    /// allocator refused.
    Memory {
        /// The refusal of the memory, with the need by part.
        memory: MemoryRefusal,
        /// The rows of the result; `None` for a match of the rows refused
        /// before it counts them.
        rows: Option<u64>,
        /// The rows of `x`.
        x_rows: u64,
    },
    /// An argument that a semi or an anti join does not take.
    Filtering {
        /// The kind of join.
        how: How,
        /// The argument: `relationship`, `must_match`, or `suffix_y`.
        argument: String,
    },
    /// A call without `by` of tables that share no name, other than the
    /// ordered columns of an as-of or an overlap join.
    ByNone {
        /// The names of the columns of `x`.
        x: Vec<String>,
        /// The names of the columns of `y`.
        y: Vec<String>,
        /// The ordered columns of an as-of or an overlap join, which a call
        /// without `by` leaves out of its keys; empty for `r8join()`.
        ordered: Vec<String>,
    },
    /// A call that gives `by_y` without `by`.
    ByYAlone,
    /// A call that gives `suffix_y` without `by`, whose keys are every name
    /// that both tables share, so that no column of `y` takes the suffix.
    SuffixYAlone {
        /// The suffix.
        suffix: String,
    },
    /// An ordered column of an as-of or an overlap join of a kind that the
    /// join does not order: logicals, texts, or a factor.
    OrderedType {
        /// The table.
        table: Side,
        /// The argument that names the column.
        argument: String,
        /// The column.
        name: String,
        /// Its kind.
        kind: ColumnKind,
    },
    /// Two ordered columns of an as-of or an overlap join of kinds that do not
    /// order together.
    OrderedKinds {
        /// The ordered column of `x`.
        x: String,
        /// The ordered column of `y`.
        y: String,
        /// The kind of the column of `x`.
        x_kind: ColumnKind,
        /// The kind of the column of `y`.
        y_kind: ColumnKind,
    },
    /// Two ordered columns of an as-of or an overlap join whose units differ.
    OrderedUnits {
        /// The ordered column of `x`.
        x: String,
        /// The ordered column of `y`.
        y: String,
        /// The unit of the column of `x`.
        x_unit: String,
        /// The unit of the column of `y`.
        y_unit: String,
    },
    /// An overlap join that names no point of one table with the interval of
    /// the other.
    OverlapSides {
        /// The arguments of points and endpoints that the call gives.
        given: Vec<String>,
    },
    /// An argument of endpoints of other than two names.
    EndpointsCount {
        /// The argument, `endpoints` or `endpoints_y`.
        argument: String,
        /// Its names.
        count: u64,
    },
    /// An overlap join that does not state `bounds`.
    BoundsMissing,
    /// Intervals whose start is after their end.
    EndpointsInverted {
        /// The table of the intervals.
        table: Side,
        /// The columns of the start and the end.
        columns: [String; 2],
        /// The rows.
        count: u64,
        /// The first of them: the row, from 0, its start, and its end.
        first: Vec<(u64, Shown, Shown)>,
    },
    /// A `max_distance` that the as-of column refuses.
    MaxDistance {
        /// The as-of column of `x`.
        column: String,
        /// What it gives.
        problem: Box<DistanceProblem>,
    },
    /// The refusal `refusal` of a call without `by`, whose keys are the names
    /// that both tables share: its code and its text, with the keys taken.
    SharedKeys {
        /// The keys, in the order of `x`.
        keys: Vec<String>,
        /// The refusal.
        refusal: Box<JoinRefusal>,
    },
}

/// The most rows of a table: R's longest vector of a column, 2^31 - 1.
pub const MAX_ROWS: u64 = i32::MAX as u64;

/// A column of the kind `k` in words: `a column of integers`, `a factor`.
fn kind_text(k: ColumnKind) -> &'static str {
    match k {
        ColumnKind::Logical => "a column of logicals",
        ColumnKind::Integer => "a column of integers",
        ColumnKind::Double => "a column of doubles",
        ColumnKind::Character => "a column of strings",
        ColumnKind::Date => "a column of dates",
        ColumnKind::DateTime => "a column of date-times",
        ColumnKind::CivilDatetime => "a column of civil date-times",
        ColumnKind::Factor { ordered: false } => "a factor",
        ColumnKind::Factor { ordered: true } => "an ordered factor",
    }
}

/// The unit of whole distances of an ordered column of the kind `k`: days
/// for dates, microseconds for date-times and civil date-times.
fn time_unit(k: ColumnKind) -> &'static str {
    match k {
        ColumnKind::Date => "days",
        _ => "microseconds",
    }
}

/// What `bounds = b` does, as a suggestion: which ends are in an interval,
/// and what a point on the end that two intervals share, and on an
/// interval's end, matches.
fn bounds_text(b: Bounds, s: &dyn Syntax) -> String {
    let (ends, shared, end) = match b {
        Bounds::Closed => ("both ends are in an interval", "matches both", "matches it"),
        Bounds::ClosedOpen => (
            "the start is in an interval and the end is not",
            "matches the later interval",
            "does not match it",
        ),
        Bounds::OpenClosed => (
            "the end is in an interval and the start is not",
            "matches the earlier interval",
            "matches it",
        ),
        Bounds::Open => (
            "neither end is in an interval",
            "matches neither",
            "does not match it",
        ),
    };
    format!(
        "give `bounds = {}` where {ends}: a point on the end that two intervals share {shared}, and a point on an interval's end {end}",
        s.lit(&Lit::Str(b.name().to_string()))
    )
}

/// The rows `rows`, from 0, as a message lists them in the host's
/// convention: `rows 1, 2, and 4` in R, and the number of the others where
/// `count` is more.
fn rows_text(rows: &[u64], count: u64, s: &dyn Syntax) -> String {
    let mut items: Vec<String> = rows
        .iter()
        .map(|&r| group_digits(Position(r).number(s)))
        .collect();
    let rest = count.saturating_sub(rows.len() as u64);
    if rest > 0 {
        items.push(others(rest as usize));
    }
    let noun = if count == 1 { "row" } else { "rows" };
    format!("{noun} {}", and_list(&items))
}

/// The names `keys` as a value of a call: one name, a vector of several, or
/// the call `character()` of none.
pub(crate) fn keys_value(keys: &[String]) -> CallExpr {
    match keys {
        [] => call("character", &[]),
        [one] => CallExpr::from(one),
        _ => CallExpr::from(keys),
    }
}

/// The names `names` of a table as a message lists them
/// ([`crate::problem::listed_names`]).
fn names_text(names: &[String], s: &dyn Syntax) -> String {
    if names.is_empty() {
        return "no column".to_string();
    }
    and_list(&crate::problem::listed_names(names, s))
}

/// A key's value in each key column: `id = 1, visit = 2`.
fn key_text(key: &[(String, Shown)], s: &dyn Syntax) -> String {
    key.iter()
        .map(|(c, v)| format!("{} = {}", s.name(c), s.shown(v)))
        .collect::<Vec<_>>()
        .join(", ")
}

impl JoinRefusal {
    /// The kind of join of a refusal that names one.
    fn how_text(how: How, s: &dyn Syntax) -> String {
        format!(
            "{} = {}",
            s.name("how"),
            s.lit(&Lit::Str(how.name().to_string()))
        )
    }
}

/// The second table, with what it is to the call, for the sentence that names it.
fn joined(s: &dyn Syntax) -> String {
    format!("{}, the table that is joined", s.name("y"))
}

/// The suggestion for a join whose result has too many rows.
fn more_keys(s: &dyn Syntax) -> Suggestion {
    Suggestion::words(format!(
        "add to {} another column that both tables have, so that each row of {} matches fewer rows of {}",
        s.name("by"),
        s.name("x"),
        s.name("y")
    ))
}

impl Refusal for JoinRefusal {
    fn code(&self) -> String {
        match self {
            JoinRefusal::ByEmpty => "join_by_empty",
            JoinRefusal::ByCount { .. } => "join_by_count",
            JoinRefusal::KeyRepeated { .. } => "join_key_repeated",
            JoinRefusal::KeyUnknown { .. } => "join_key_unknown",
            JoinRefusal::KeyUnread { .. } => "join_key_unread",
            JoinRefusal::TableUnread { .. } => "join_table_unread",
            JoinRefusal::KeyType { .. } => "join_key_type",
            JoinRefusal::KeyKinds { .. } => "join_key_kinds",
            JoinRefusal::KeyUnits { .. } => "join_key_units",
            JoinRefusal::OuterKinds { .. } => "join_outer_kinds",
            JoinRefusal::OuterLevels { .. } => "join_outer_levels",
            JoinRefusal::Names { .. } => "join_names",
            JoinRefusal::SuffixNames { .. } => "join_suffix_names",
            JoinRefusal::Relationship { .. } => "join_relationship",
            JoinRefusal::MustMatch { .. } => "join_must_match",
            JoinRefusal::Rows { .. } => "join_rows",
            JoinRefusal::Memory { .. } => refusal_of("R8::join").0,
            JoinRefusal::Filtering { .. } => "join_filtering",
            JoinRefusal::ByNone { .. } => "join_by_none",
            JoinRefusal::ByYAlone => "join_by_y_alone",
            JoinRefusal::SuffixYAlone { .. } => "join_suffix_y_alone",
            JoinRefusal::OrderedType { .. } => "join_ordered_type",
            JoinRefusal::OrderedKinds { .. } => "join_ordered_kinds",
            JoinRefusal::OrderedUnits { .. } => "join_ordered_units",
            JoinRefusal::OverlapSides { .. } => "join_overlap_sides",
            JoinRefusal::EndpointsCount { .. } => "join_endpoints_count",
            JoinRefusal::BoundsMissing => "join_bounds_missing",
            JoinRefusal::EndpointsInverted { .. } => "join_endpoints_inverted",
            JoinRefusal::MaxDistance { .. } => "join_max_distance",
            JoinRefusal::SharedKeys { refusal, .. } => return refusal.code(),
        }
        .to_string()
    }

    fn kind(&self) -> PairKind {
        match self {
            JoinRefusal::SharedKeys { refusal, .. } => refusal.kind(),
            JoinRefusal::Relationship { .. }
            | JoinRefusal::MustMatch { .. }
            | JoinRefusal::EndpointsInverted { .. }
            | JoinRefusal::Rows { .. }
            | JoinRefusal::Memory { .. }
            | JoinRefusal::TableUnread { .. }
            | JoinRefusal::KeyUnread { .. } => PairKind::Value,
            _ => PairKind::Argument,
        }
    }

    fn headline(&self, s: &dyn Syntax) -> String {
        match self {
            JoinRefusal::SharedKeys { refusal, .. } => refusal.headline(s),
            JoinRefusal::ByNone { ordered, .. } if ordered.is_empty() => format!(
                "{} and {}, share no column name, so {} has no default.",
                s.name("x"),
                joined(s),
                s.name("by")
            ),
            JoinRefusal::ByNone { ordered, .. } => format!(
                "{} and {}, share no column name other than {}, so {} has no default.",
                s.name("x"),
                joined(s),
                and_list(&ordered.iter().map(|n| s.name(n)).collect::<Vec<_>>()),
                s.name("by")
            ),
            JoinRefusal::OrderedType {
                table,
                argument,
                name,
                kind,
            } => format!(
                "{} names {} of {}, {}.",
                s.name(argument),
                s.name(name),
                s.name(table.name()),
                kind_text(*kind)
            ),
            JoinRefusal::OrderedKinds {
                x,
                y,
                x_kind,
                y_kind,
            } => format!(
                "Ordered column {} of {} is {}, and {} of {} {}.",
                s.name(x),
                s.name("x"),
                kind_text(*x_kind),
                s.name(y),
                s.name("y"),
                kind_text(*y_kind)
            ),
            JoinRefusal::OrderedUnits {
                x,
                y,
                x_unit,
                y_unit,
            } => format!(
                "Ordered column {} of {} is in {}, and {} of {} in {}.",
                s.name(x),
                s.name("x"),
                s.lit(&Lit::Str(x_unit.clone())),
                s.name(y),
                s.name("y"),
                s.lit(&Lit::Str(y_unit.clone()))
            ),
            JoinRefusal::OverlapSides { given } => format!(
                "The call gives {}, and an overlap join takes {} with {}, or {} with {}.",
                if given.is_empty() {
                    "no point and no endpoints".to_string()
                } else {
                    and_list(&given.iter().map(|n| s.name(n)).collect::<Vec<_>>())
                },
                s.name("point"),
                s.name("endpoints_y"),
                s.name("endpoints"),
                s.name("point_y")
            ),
            JoinRefusal::EndpointsCount { argument, count } => format!(
                "{} holds {}, and an interval has a start and an end.",
                s.name(argument),
                pluralize(*count, "name", "names")
            ),
            JoinRefusal::BoundsMissing => format!(
                "{} is not given, and an overlap join takes no default.",
                s.name("bounds")
            ),
            JoinRefusal::EndpointsInverted {
                table,
                columns,
                count,
                ..
            } => {
                let its = if *count == 1 { "its" } else { "their" };
                format!(
                    "{} of {} {} {its} {} after {its} {}.",
                    pluralize(*count, "row", "rows"),
                    s.name(table.name()),
                    if *count == 1 { "has" } else { "have" },
                    s.name(&columns[0]),
                    s.name(&columns[1])
                )
            }
            JoinRefusal::MaxDistance { column, problem } => {
                let d = s.name("max_distance");
                match problem.as_ref() {
                    DistanceProblem::NotADistance(_) => {
                        format!("{d} is neither a number nor a duration.")
                    }
                    DistanceProblem::Negative(_) => format!("{d} is negative."),
                    DistanceProblem::NotFinite(_) => format!("{d} is not finite."),
                    DistanceProblem::NumberForTimes { kind, .. } => format!(
                        "{d} is a number, and {} is {}, whose distance is a duration.",
                        s.name(column),
                        kind_text(*kind)
                    ),
                    DistanceProblem::DurationForNumbers { .. } => format!(
                        "{d} is a duration, and {} is a column of numbers, whose distance is a number.",
                        s.name(column)
                    ),
                    DistanceProblem::NotWhole(_) => format!(
                        "{d} is not a whole number, and {} is a column of integers.",
                        s.name(column)
                    ),
                    DistanceProblem::NotExact { kind, .. } => format!(
                        "{d} is not a whole number of {}, the unit of {}, {}.",
                        time_unit(*kind),
                        s.name(column),
                        kind_text(*kind)
                    ),
                }
            }
            JoinRefusal::ByYAlone => {
                format!(
                    "{}, the keys of the table that is joined, is given without {}.",
                    s.name("by_y"),
                    s.name("by")
                )
            }
            JoinRefusal::SuffixYAlone { .. } => format!(
                "{} is given without {}: every name that both tables share is a key, and no column takes a suffix.",
                s.name("suffix_y"),
                s.name("by")
            ),
            JoinRefusal::ByEmpty => format!("{} names no column.", s.name("by")),
            JoinRefusal::ByCount { by, by_y } => format!(
                "{}, the keys of the table that is joined, holds {}, and {} {}.",
                s.name("by_y"),
                pluralize(*by_y, "name", "names"),
                s.name("by"),
                group_digits(*by)
            ),
            JoinRefusal::KeyRepeated { argument, name, .. } => {
                format!("{} names {} twice.", s.name(argument), s.name(name))
            }
            JoinRefusal::KeyUnknown {
                table,
                argument,
                name,
                ..
            } => format!(
                "{} names {}, which is not a column of {}.",
                s.name(argument),
                s.name(name),
                match table {
                    Side::X => s.name("x"),
                    Side::Y => joined(s),
                }
            ),
            JoinRefusal::KeyUnread { table, name, .. } => format!(
                "The cells of key {} of {} do not read.",
                s.name(name),
                s.name(table.name())
            ),
            JoinRefusal::TableUnread { table, .. } => {
                format!("{} does not read as a table.", s.name(table.name()))
            }
            JoinRefusal::KeyType { table, name, ty } => format!(
                "Key {} of {} is of `{}`, a type whose cells a join does not compare.",
                s.name(name),
                s.name(table.name()),
                notation(ty, s)
            ),
            JoinRefusal::KeyKinds {
                x,
                y,
                x_kind,
                y_kind,
            } => format!(
                "Key {} of {} is {}, and key {} of {}, is {}.",
                s.name(x),
                s.name("x"),
                kind_text(*x_kind),
                s.name(y),
                joined(s),
                kind_text(*y_kind)
            ),
            JoinRefusal::KeyUnits {
                x,
                y,
                x_unit,
                y_unit,
            } => format!(
                "Key {} of {} is in {}, and key {} of {}, is in {}.",
                s.name(x),
                s.name("x"),
                s.lit(&Lit::Str(x_unit.clone())),
                s.name(y),
                joined(s),
                s.lit(&Lit::Str(y_unit.clone()))
            ),
            JoinRefusal::OuterKinds {
                how,
                x,
                y,
                x_kind,
                y_kind,
                ..
            } => format!(
                "With {}, a row found only in {} takes its key from {}, but key {} of {} is {} and key {} of {} is {}.",
                Self::how_text(*how, s),
                s.name("y"),
                s.name("y"),
                s.name(x),
                s.name("x"),
                kind_text(*x_kind),
                s.name(y),
                s.name("y"),
                kind_text(*y_kind)
            ),
            JoinRefusal::OuterLevels { how, x, y, .. } => format!(
                "With {}, a row found only in {} takes its key from {}, but the factor {} of {} has other levels than {} of {}.",
                Self::how_text(*how, s),
                s.name("y"),
                s.name("y"),
                s.name(y),
                s.name("y"),
                s.name(x),
                s.name("x")
            ),
            JoinRefusal::Names { names, .. } => format!(
                "{}, has {} besides its keys with {} that {} also has.",
                joined(s),
                pluralize(names.len() as u64, "column", "columns"),
                match names.len() {
                    1 => "a name",
                    _ => "names",
                },
                s.name("x")
            ),
            JoinRefusal::SuffixNames { suffix, names } => format!(
                "With {} = {}, the result holds {} twice.",
                s.name("suffix_y"),
                s.lit(&Lit::Str(suffix.clone())),
                if names.len() == 1 {
                    format!("the name {}", s.name(&names[0]))
                } else {
                    pluralize(names.len() as u64, "name", "names")
                }
            ),
            JoinRefusal::Relationship { side, keys, .. } => {
                let other = side.other();
                format!(
                    "{} of {} {} more than one row of {}.",
                    pluralize(*keys, "key", "keys"),
                    s.name(side.name()),
                    if *keys == 1 { "matches" } else { "match" },
                    s.name(other.name())
                )
            }
            JoinRefusal::MustMatch { side, count, .. } => format!(
                "{} of {} {} no row of {}.",
                pluralize(*count, "row", "rows"),
                s.name(side.name()),
                if *count == 1 { "matches" } else { "match" },
                s.name(side.other().name())
            ),
            JoinRefusal::Rows { rows, table } => format!(
                "{} at most {} rows, not {}.",
                table.as_ref().map_or_else(
                    || "The join must give".to_string(),
                    |t| s.name(t.name()) + " must have"
                ),
                group_digits(MAX_ROWS),
                group_digits(*rows)
            ),
            JoinRefusal::Memory { memory, .. } => memory.headline("The join", Some("R8::join"), s),
            JoinRefusal::Filtering { how, argument } => format!(
                "A {} join takes no {}: it keeps rows of {} and adds no column.",
                how.name(),
                s.name(argument),
                s.name("x")
            ),
        }
    }

    fn expected(&self, s: &dyn Syntax) -> String {
        match self {
            JoinRefusal::SharedKeys { refusal, .. } => refusal.expected(s),
            JoinRefusal::ByNone { .. } => format!(
                "a column name that both tables hold, or the keys in {}",
                s.name("by")
            ),
            JoinRefusal::OrderedType { .. } => {
                "a column of numbers, dates, date-times, or civil date-times".to_string()
            }
            JoinRefusal::OrderedKinds { .. } => {
                "ordered columns of one kind: numbers with numbers, and dates, date-times, or civil date-times with their own kind"
                    .to_string()
            }
            JoinRefusal::OrderedUnits { .. } => "ordered columns of one unit".to_string(),
            JoinRefusal::OverlapSides { .. } => format!(
                "{} with {}, or {} with {}",
                s.name("point"),
                s.name("endpoints_y"),
                s.name("endpoints"),
                s.name("point_y")
            ),
            JoinRefusal::EndpointsCount { .. } => "two names: the start, then the end".to_string(),
            JoinRefusal::BoundsMissing => format!(
                "one of {}: whether the start and the end of an interval are in it",
                crate::problem::or_list(
                    &Bounds::ALL
                        .iter()
                        .map(|b| s.lit(&Lit::Str(b.name().to_string())))
                        .collect::<Vec<_>>()
                )
            ),
            JoinRefusal::EndpointsInverted { .. } => {
                "each interval's start at or before its end".to_string()
            }
            JoinRefusal::MaxDistance { problem, .. } => match problem.as_ref() {
                DistanceProblem::NotExact { kind, .. } => {
                    format!("a whole number of {}", time_unit(*kind))
                }
                DistanceProblem::NumberForTimes { .. } => {
                    "a duration, finite and at least 0".to_string()
                }
                DistanceProblem::NotWhole(_) => "a whole number, at least 0".to_string(),
                DistanceProblem::DurationForNumbers { .. } => {
                    "a number, finite and at least 0".to_string()
                }
                _ => "a number for numbers, or a duration for dates and date-times, finite and at least 0"
                    .to_string(),
            },
            JoinRefusal::ByYAlone => format!(
                "{}, the keys of {}, in the order of {}",
                s.name("by"),
                s.name("x"),
                s.name("by_y")
            ),
            JoinRefusal::SuffixYAlone { .. } => format!(
                "{} that names the keys, where a column of {} outside them shares its name with {}",
                s.name("by"),
                s.name("y"),
                s.name("x")
            ),
            JoinRefusal::ByEmpty => format!("the names of the key columns of {}", s.name("x")),
            JoinRefusal::ByCount { by, .. } => format!(
                "{}, one key of {} for each name of {}",
                pluralize(*by, "name", "names"),
                s.name("y"),
                s.name("by")
            ),
            JoinRefusal::KeyRepeated { .. } => "each column once".to_string(),
            JoinRefusal::KeyUnknown { table, .. } => {
                format!("the name of a column of {}", s.name(table.name()))
            }
            JoinRefusal::KeyUnread { .. } => "a key column whose cells read".to_string(),
            JoinRefusal::TableUnread { .. } => "an R8 table".to_string(),
            JoinRefusal::KeyType { .. } => {
                "a key column of logicals, numbers, strings, a factor, dates, date-times, or civil date-times"
                    .to_string()
            }
            JoinRefusal::KeyKinds { .. } => {
                "keys that compare by value: numbers with numbers, strings and factors with strings and factors, and logicals, dates, date-times, or civil date-times with their own kind"
                    .to_string()
            }
            JoinRefusal::KeyUnits { .. } => "keys of one unit".to_string(),
            JoinRefusal::OuterKinds { how, .. } => {
                format!("keys of one kind with {}", Self::how_text(*how, s))
            }
            JoinRefusal::OuterLevels { how, .. } => format!(
                "factor keys of one type with {}: the same levels in the same order, ordered alike",
                Self::how_text(*how, s)
            ),
            JoinRefusal::Names { .. } => format!(
                "columns of {} besides its keys with names that {} does not have, or {}",
                s.name("y"),
                s.name("x"),
                s.name("suffix_y")
            ),
            JoinRefusal::SuffixNames { .. } => {
                "a suffix after which every column of the result has a name of its own"
                    .to_string()
            }
            JoinRefusal::Relationship {
                relationship, side, ..
            } => format!(
                "each row of {} matching at most one row of {}, as {} = {} states",
                s.name(side.name()),
                s.name(side.other().name()),
                s.name("relationship"),
                s.lit(&Lit::Str(relationship.name().to_string()))
            ),
            JoinRefusal::MustMatch {
                must_match, side, ..
            } => format!(
                "every row of {} matching a row of {}, as {} = {} states",
                s.name(side.name()),
                s.name(side.other().name()),
                s.name("must_match"),
                s.lit(&Lit::Str(must_match.name().to_string()))
            ),
            JoinRefusal::Rows { .. } => format!("at most {} rows", group_digits(MAX_ROWS)),
            JoinRefusal::Memory { memory, .. } => memory.expected(s),
            JoinRefusal::Filtering { argument, .. } => {
                format!("no {}, which a join that adds columns takes", s.name(argument))
            }
        }
    }

    fn received(&self, s: &dyn Syntax) -> Received {
        let text = |t: String| Received {
            text: Some(t),
            ..Received::of(Object::Other)
        };
        let syntax = neutral_of(s);
        match self {
            JoinRefusal::SharedKeys { refusal, .. } => refusal.received(s),
            JoinRefusal::ByNone { x, y, .. } => text(format!(
                "columns {} of {} and {} of {}",
                names_text(x, &syntax),
                syntax.name("x"),
                names_text(y, &syntax),
                syntax.name("y")
            )),
            JoinRefusal::ByYAlone => text(format!("no {}", syntax.name("by"))),
            JoinRefusal::OrderedType { kind, .. } => text(kind_text(*kind).to_string()),
            JoinRefusal::OrderedKinds { y_kind, .. } => text(kind_text(*y_kind).to_string()),
            JoinRefusal::OrderedUnits { y_unit, .. } => text(y_unit.clone()),
            JoinRefusal::OverlapSides { given } => text(if given.is_empty() {
                "none".to_string()
            } else {
                names_text(given, &syntax)
            }),
            JoinRefusal::EndpointsCount { count, .. } => text(pluralize(*count, "name", "names")),
            JoinRefusal::BoundsMissing => text("none".to_string()),
            JoinRefusal::EndpointsInverted {
                columns,
                count,
                first,
                ..
            } => {
                let mut items: Vec<String> = first
                    .iter()
                    .map(|(r, a, b)| {
                        format!(
                            "{} = {} and {} = {} in row {}",
                            syntax.name(&columns[0]),
                            syntax.shown(a),
                            syntax.name(&columns[1]),
                            syntax.shown(b),
                            group_digits(Position(*r).number(s))
                        )
                    })
                    .collect();
                let rest = count.saturating_sub(first.len() as u64);
                if rest > 0 {
                    items.push(others(rest as usize));
                }
                text(and_list(&items))
            }
            JoinRefusal::MaxDistance { problem, .. } => match problem.as_ref() {
                DistanceProblem::NotADistance(r) => r.clone(),
                DistanceProblem::Negative(v)
                | DistanceProblem::NotFinite(v)
                | DistanceProblem::NotWhole(v)
                | DistanceProblem::NumberForTimes { value: v, .. } => text(s.lit(&Lit::Num(*v))),
                DistanceProblem::DurationForNumbers { value, unit }
                | DistanceProblem::NotExact { value, unit, .. } => {
                    text(format!("{} {}", s.lit(&Lit::Num(*value)), unit.name()))
                }
            },
            JoinRefusal::SuffixYAlone { suffix } => text(syntax.lit(&Lit::Str(suffix.clone()))),
            JoinRefusal::ByEmpty => Received {
                length: Some(0),
                ..Received::of(Object::Text)
            },
            JoinRefusal::ByCount { by_y, .. } => Received {
                length: Some(*by_y),
                ..Received::of(Object::Text)
            },
            JoinRefusal::KeyRepeated { name, at, .. } => {
                Received::element(Object::Text, name.clone(), *at)
            }
            JoinRefusal::KeyUnknown { name, .. } => text(name.clone()),
            JoinRefusal::KeyUnread { why, .. } | JoinRefusal::TableUnread { why, .. } => {
                text(why.text(s))
            }
            JoinRefusal::KeyType { ty, .. } => text(notation(ty, s)),
            JoinRefusal::KeyKinds { y_kind, .. } | JoinRefusal::OuterKinds { y_kind, .. } => {
                text(kind_text(*y_kind).to_string())
            }
            JoinRefusal::KeyUnits { y_unit, .. } => text(y_unit.clone()),
            JoinRefusal::OuterLevels {
                sensitive,
                y_levels,
                y_ordered,
                ..
            } => {
                let levels = column_levels(y_levels, *sensitive || hides_content(s));
                let ordered = if *y_ordered {
                    "an ordered factor"
                } else {
                    "a factor"
                };
                text(format!("{ordered} of {levels}"))
            }
            JoinRefusal::Names { names, .. } | JoinRefusal::SuffixNames { names, .. } => {
                let names: Vec<String> = names.iter().map(|n| format!("`{n}`")).collect();
                text(series(&names, "and"))
            }
            JoinRefusal::Relationship { side, first, .. } => text(format!(
                "{}, first in row {} of {}, matches {} of {}",
                key_text(&first.key, &syntax),
                group_digits(Position(first.row).number(s)),
                syntax.name(side.name()),
                rows_text(&first.matches, first.count, s),
                syntax.name(side.other().name())
            )),
            JoinRefusal::MustMatch { first, count, .. } => {
                let keys: Vec<String> = first
                    .iter()
                    .map(|u| {
                        format!(
                            "{} in row {}",
                            key_text(&u.key, &syntax),
                            group_digits(Position(u.row).number(s))
                        )
                    })
                    .collect();
                let mut items = keys;
                let rest = count.saturating_sub(first.len() as u64);
                if rest > 0 {
                    items.push(others(rest as usize));
                }
                text(and_list(&items))
            }
            JoinRefusal::Rows { rows, .. } => text(format!("{} rows", group_digits(*rows))),
            JoinRefusal::Memory {
                memory,
                rows,
                x_rows,
            } => text(match rows {
                Some(rows) => format!(
                    "{}; {} of the result from the {} of {}",
                    memory.need_text(),
                    pluralize(*rows, "row", "rows"),
                    pluralize(*x_rows, "row", "rows"),
                    s.name("x")
                ),
                None => format!(
                    "{}; {} of {}",
                    memory.need_text(),
                    pluralize(*x_rows, "row", "rows"),
                    s.name("x")
                ),
            }),
            JoinRefusal::Filtering { argument, .. } => text(argument.clone()),
        }
    }

    fn detail(&self, s: &dyn Syntax) -> Option<String> {
        let JoinRefusal::Memory {
            memory,
            rows,
            x_rows,
        } = self
        else {
            return None;
        };
        memory.detail(|| match rows {
            Some(rows) => result_rows_text(*rows, *x_rows, s),
            None => memory::rows_text(*x_rows, s),
        })
    }

    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        match self {
            JoinRefusal::SharedKeys { keys, refusal } => {
                let mut out = refusal.suggestions(s);
                let names: Vec<String> = keys.iter().map(|k| s.name(k)).collect();
                out.push(Suggestion::words(format!(
                    "state the keys in {}, which the join took as the {} that {} and {} share, {}",
                    s.name("by"),
                    if keys.len() == 1 { "name" } else { "names" },
                    s.name("x"),
                    s.name("y"),
                    and_list(&names)
                )));
                out
            }
            JoinRefusal::ByNone { x, y, ordered } => {
                // A name of `y` that a name of `x` writes in another case or
                // with other accents (`name::folded`), or else one near a name
                // of `x`.
                let keyed: Vec<(&str, String)> = x
                    .iter()
                    .map(|a| (a.as_str(), crate::name::folded(a)))
                    .collect();
                let near = y
                    .iter()
                    .find_map(|b| {
                        let key = crate::name::folded(b);
                        keyed.iter().find(|(_, k)| *k == key).map(|&(a, _)| (a, b))
                    })
                    .or_else(|| {
                        y.iter()
                            .find_map(|b| crate::name::nearest_keyed(b, &keyed).map(|a| (a, b)))
                    });
                let mut out = Vec::new();
                if !ordered.is_empty() {
                    out.push(Suggestion::words(format!(
                        "give {} no names, which matches by {} alone",
                        s.name("by"),
                        and_list(&ordered.iter().map(|n| s.name(n)).collect::<Vec<_>>())
                    )));
                } else if let Some((a, b)) = near {
                    out.push(Suggestion::call(
                        call(
                            "R8::join",
                            &[
                                ("x", reference("x")),
                                ("y", reference("y")),
                                ("by", text_value(a)),
                                ("by_y", text_value(b)),
                            ],
                        ),
                        format!(
                            "joins {} of {} to {} of {}",
                            s.name(a),
                            s.name("x"),
                            s.name(b),
                            s.name("y")
                        ),
                    ));
                }
                out.push(Suggestion::words(format!(
                    "name the keys of {} in {}, and those of {} in {} where their names differ",
                    s.name("x"),
                    s.name("by"),
                    s.name("y"),
                    s.name("by_y")
                )));
                out
            }
            // A key of `x` that `y` holds under another name.
            JoinRefusal::KeyUnknown {
                table: Side::Y,
                argument,
                nearest,
                name,
            } if argument == "by" => {
                let form = format!(
                    "name the key of {} in {}",
                    s.name("y"),
                    s.name("by_y")
                );
                let differs = format!("where its name differs from the one in {}", s.name("by"));
                vec![Suggestion::words(match nearest {
                    Some(n) => format!(
                        "{form}, such as {near}, {differs}, or rename the column {near} of {} to {}",
                        s.name("y"),
                        s.name(name),
                        near = s.name(n)
                    ),
                    None => format!("{form}, {differs}"),
                })]
            }
            JoinRefusal::KeyUnknown {
                table,
                name,
                nearest: Some(n),
                ..
            } => vec![Suggestion::words(format!(
                "use the column {} of {}, {}",
                s.name(n),
                s.name(table.name()),
                crate::name::nearest_clause(name, n)
            ))],
            // A call that writes the levels of a factor is left out where they
            // are withheld.
            JoinRefusal::OuterKinds {
                sensitive, x_type, ..
            }
            | JoinRefusal::OuterLevels {
                sensitive, x_type, ..
            } if (*sensitive || hides_content(s))
                && matches!(ColumnKind::of(x_type), Some(ColumnKind::Factor { .. })) =>
            {
                Vec::new()
            }
            JoinRefusal::OuterKinds { .. } | JoinRefusal::OuterLevels { .. }
                if !s.has("R8::to_raven") =>
            {
                vec![Suggestion::words(format!(
                    "a join with {} = {} takes these keys, and leaves out the rows of {} that match no row of {}",
                    s.name("how"),
                    s.lit(&Lit::Str("left".to_string())),
                    s.name("y"),
                    s.name("x")
                ))]
            }
            // The conversion where its call holds at most `SUGGESTED` values
            // (`call::suggested()`), and in words where it holds more.
            JoinRefusal::OuterKinds { y, x_type, .. }
            | JoinRefusal::OuterLevels { y, x_type, .. } => field_type(x_type)
                .map(|t| {
                    let types = CallExpr::record([(y.as_str(), t)]);
                    let c = call("R8::to_raven", &[("x", reference("y")), ("types", types)]);
                    vec![match crate::diagnostic::call::suggested(c) {
                        Some(c) => Suggestion::call(
                            c,
                            format!(
                                "converts the key of {} to the type of the key of {}, refusing a value that the conversion would change",
                                s.name("y"),
                                s.name("x")
                            ),
                        ),
                        None => Suggestion::words(format!(
                            "convert the column {} of {} to {}, the type of the key of {}, with {}, refusing a value that the conversion would change",
                            s.name(y),
                            s.name("y"),
                            crate::ir::notation::notation(x_type, s),
                            s.name("x"),
                            s.call(&call("R8::to_raven", &[]))
                        )),
                    }]
                })
                .unwrap_or_default(),
            JoinRefusal::Names { names, given } => vec![
                Suggestion::call(
                    given.call(&[("suffix_y", text_value("_y"))]),
                    format!("appends `_y` to those names of {}", s.name("y")),
                ),
                Suggestion::call(
                    call(
                        "R8::drop",
                        &[("x", reference("y")), ("columns", keys_value(names))],
                    ),
                    format!("leaves those columns out of {}", s.name("y")),
                ),
                Suggestion::words(format!(
                    "name in {} each column of both tables that is a key",
                    s.name("by")
                )),
            ],
            JoinRefusal::Relationship {
                admits,
                side,
                given,
                ..
            } => {
                vec![
                    Suggestion::call(
                        given.call(&[("relationship", text_value(admits.name()))]),
                        format!(
                            "admits rows of {} that match several rows of {}",
                            s.name(side.name()),
                            s.name(side.other().name())
                        ),
                    ),
                    Suggestion::words(format!(
                        "add to {} another column that both tables have, such as a date, so that each row matches only one",
                        s.name("by")
                    )),
                ]
            }
            JoinRefusal::MustMatch {
                side: Side::X,
                given,
                ..
            } => vec![Suggestion::call(
                given.call(&[("how", text_value(How::Anti.name()))]),
                format!(
                    "gives the rows of {} that match no row of {}",
                    s.name("x"),
                    s.name("y")
                ),
            )],
            JoinRefusal::BoundsMissing => Bounds::ALL
                .iter()
                .map(|&b| Suggestion::words(bounds_text(b, s)))
                .collect(),
            JoinRefusal::EndpointsInverted { table, columns, .. } => {
                vec![Suggestion::words(format!(
                    "keep the rows of {} whose {} is at or before their {}, or swap the two columns where the source records them the other way",
                    s.name(table.name()),
                    s.name(&columns[0]),
                    s.name(&columns[1])
                ))]
            }
            JoinRefusal::MaxDistance { problem, .. } => match problem.as_ref() {
                DistanceProblem::NumberForTimes { kind, .. }
                | DistanceProblem::NotExact { kind, .. } => vec![Suggestion::words(format!(
                    "give a duration of a whole number of {}, such as 30 days",
                    time_unit(*kind)
                ))],
                DistanceProblem::DurationForNumbers { .. } => vec![Suggestion::words(
                    "give the distance as a number in the unit of the column".to_string(),
                )],
                DistanceProblem::NotWhole(v) => vec![Suggestion::words(format!(
                    "give the whole number {}, which matches the same rows of a column of integers",
                    s.lit(&Lit::Num(v.floor()))
                ))],
                _ => Vec::new(),
            },
            JoinRefusal::Rows { table: None, .. } => vec![more_keys(s)],
            JoinRefusal::Rows { table: Some(t), .. } => vec![Suggestion::words(format!(
                "keep fewer rows of {} with {} before the join",
                s.name(t.name()),
                s.call(&call("R8::filter", &[]))
            ))],
            JoinRefusal::Memory { memory, rows, .. } => {
                // A match refused before it counts the result's rows needs
                // memory by the rows of the tables, which no key column
                // lowers.
                let mut out = Vec::new();
                if rows.is_some() {
                    out.push(more_keys(s));
                }
                out.extend(memory.suggestion(s));
                out
            }
            _ => Vec::new(),
        }
    }
    fn argument(&self) -> Option<&str> {
        match self {
            JoinRefusal::KeyRepeated { argument, .. }
            | JoinRefusal::KeyUnknown { argument, .. }
            | JoinRefusal::Filtering { argument, .. }
            | JoinRefusal::OrderedType { argument, .. }
            | JoinRefusal::EndpointsCount { argument, .. } => Some(argument),
            JoinRefusal::ByEmpty | JoinRefusal::ByNone { .. } => Some("by"),
            JoinRefusal::ByCount { .. } | JoinRefusal::ByYAlone => Some("by_y"),
            JoinRefusal::SuffixNames { .. } | JoinRefusal::SuffixYAlone { .. } => Some("suffix_y"),
            JoinRefusal::Relationship { .. } => Some("relationship"),
            JoinRefusal::MustMatch { .. } => Some("must_match"),
            JoinRefusal::BoundsMissing => Some("bounds"),
            JoinRefusal::MaxDistance { .. } => Some("max_distance"),
            _ => None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::Diagnostic;
    use crate::problem::Neutral;

    #[test]
    fn each_refusal_has_a_code_of_the_catalog() {
        let given = Given::of_join(How::Left, Box::new(["id".into()]), None, false);
        let key = vec![("id".to_string(), Shown::Number("1".to_string()))];
        let all = [
            JoinRefusal::ByEmpty,
            JoinRefusal::ByCount { by: 1, by_y: 2 },
            JoinRefusal::KeyRepeated {
                argument: "by".into(),
                name: "id".into(),
                at: 2,
            },
            JoinRefusal::KeyUnknown {
                table: Side::Y,
                argument: "by".into(),
                name: "id".into(),
                nearest: Some("ids".into()),
            },
            JoinRefusal::KeyUnread {
                table: Side::X,
                name: "id".into(),
                why: TableNotRead::RepeatedName("id".into()),
            },
            JoinRefusal::TableUnread {
                table: Side::X,
                why: TableNotRead::RepeatedName("id".into()),
            },
            JoinRefusal::KeyType {
                table: Side::X,
                name: "id".into(),
                ty: Box::new(FieldType::SemiStructured),
            },
            JoinRefusal::KeyKinds {
                x: "id".into(),
                y: "id".into(),
                x_kind: ColumnKind::Integer,
                y_kind: ColumnKind::Character,
            },
            JoinRefusal::KeyUnits {
                x: "w".into(),
                y: "w".into(),
                x_unit: "kg".into(),
                y_unit: "lb".into(),
            },
            JoinRefusal::OuterKinds {
                how: How::Full,
                x: "id".into(),
                y: "id".into(),
                x_kind: ColumnKind::Integer,
                y_kind: ColumnKind::Double,
                x_type: Box::new(FieldType::Integer(Default::default())),
                sensitive: false,
            },
            JoinRefusal::OuterLevels {
                how: How::Right,
                x: "f".into(),
                y: "f".into(),
                y_levels: vec!["a".into(), "b".into()],
                y_ordered: false,
                x_type: Box::new(FieldType::Integer(Default::default())),
                sensitive: false,
            },
            JoinRefusal::Names {
                names: vec!["sex".into()],
                given: Box::new(given.clone()),
            },
            JoinRefusal::SuffixNames {
                suffix: "_y".into(),
                names: vec!["a_y".into()],
            },
            JoinRefusal::Relationship {
                relationship: Relationship::OneToMany,
                admits: Relationship::ManyToOne,
                side: Side::Y,
                keys: 2,
                first: Breach {
                    key: key.clone(),
                    row: 0,
                    matches: vec![0, 1],
                    count: 2,
                },
                given: Box::new(given.clone()),
            },
            JoinRefusal::MustMatch {
                must_match: MustMatch::X,
                side: Side::X,
                count: 7,
                first: vec![Unmatched { row: 4, key }],
                given: Box::new(given),
            },
            JoinRefusal::Rows {
                rows: 3_000_000_000,
                table: None,
            },
            JoinRefusal::Memory {
                memory: MemoryRefusal::Over {
                    need: crate::memory::Need::default().part("the result's columns", 1 << 40),
                    limit: crate::memory::Limit::Setting(1 << 30),
                },
                rows: Some(3_000_000),
                x_rows: 1_000,
            },
            JoinRefusal::Filtering {
                how: How::Semi,
                argument: "relationship".into(),
            },
            JoinRefusal::ByNone {
                x: vec!["Patient_ID".into()],
                y: vec!["patient_id".into()],
                ordered: Vec::new(),
            },
            JoinRefusal::ByYAlone,
            JoinRefusal::SuffixYAlone {
                suffix: "_y".into(),
            },
            JoinRefusal::SharedKeys {
                keys: vec!["id".into()],
                refusal: Box::new(JoinRefusal::ByEmpty),
            },
            JoinRefusal::ByNone {
                x: vec!["t".into()],
                y: vec!["t".into()],
                ordered: vec!["t".into()],
            },
            JoinRefusal::OrderedType {
                table: Side::X,
                argument: "asof".into(),
                name: "visit".into(),
                kind: ColumnKind::Character,
            },
            JoinRefusal::OverlapSides {
                given: vec!["point".into(), "endpoints".into()],
            },
            JoinRefusal::EndpointsCount {
                argument: "endpoints_y".into(),
                count: 3,
            },
            JoinRefusal::BoundsMissing,
            JoinRefusal::OrderedKinds {
                x: "visit".into(),
                y: "lab".into(),
                x_kind: ColumnKind::Date,
                y_kind: ColumnKind::DateTime,
            },
            JoinRefusal::OrderedUnits {
                x: "t".into(),
                y: "t".into(),
                x_unit: "h".into(),
                y_unit: "min".into(),
            },
            JoinRefusal::EndpointsInverted {
                table: Side::Y,
                columns: ["start".into(), "end".into()],
                count: 2,
                first: vec![(
                    4,
                    Shown::Number("9".to_string()),
                    Shown::Number("3".to_string()),
                )],
            },
            JoinRefusal::MaxDistance {
                column: "t".into(),
                problem: Box::new(DistanceProblem::Negative(-1.0)),
            },
            JoinRefusal::MaxDistance {
                column: "t".into(),
                problem: Box::new(DistanceProblem::NotWhole(1.5)),
            },
        ];
        for r in &all {
            let d = Diagnostic::refusal(r, &Neutral);
            assert!(
                crate::diagnostic::catalog::record_entry(&d.code).is_some(),
                "`{}` is not a record of the catalog",
                d.code
            );
            assert!(d.headline.ends_with('.'), "{}", d.headline);
        }
    }

    #[test]
    fn a_distance_that_is_not_whole_for_a_column_of_integers_names_the_whole_number() {
        let r = JoinRefusal::MaxDistance {
            column: "day".into(),
            problem: Box::new(DistanceProblem::NotWhole(30.5)),
        };
        let d = Diagnostic::refusal(&r, &Neutral);
        assert_eq!(d.code, "join_max_distance");
        assert_eq!(
            d.headline,
            "`max_distance` is not a whole number, and `day` is a column of integers."
        );
        let said: Vec<String> = d.suggestions.iter().map(|g| g.text(&Neutral)).collect();
        assert_eq!(
            said,
            ["give the whole number 30, which matches the same rows of a column of integers"]
        );
    }

    #[test]
    fn a_call_without_by_names_the_shared_keys_or_the_names_near_each_other() {
        let r = JoinRefusal::ByNone {
            x: vec!["Patient_ID".into(), "sbp".into()],
            y: vec!["patient_id".into(), "sex".into()],
            ordered: Vec::new(),
        };
        let d = Diagnostic::refusal(&r, &Neutral);
        assert_eq!(d.code, "join_by_none");
        assert_eq!(
            d.headline,
            "`x` and `y`, the table that is joined, share no column name, so `by` has no default."
        );
        let said: Vec<String> = d.suggestions.iter().map(|g| g.text(&Neutral)).collect();
        assert!(
            said[0].contains("Patient_ID") && said[0].contains("patient_id"),
            "{said:?}"
        );
        // Names of one character are near no other: no pair of unrelated
        // columns is suggested, and the form of `by` and `by_y` stands alone.
        let r = JoinRefusal::ByNone {
            x: vec!["k".into(), "a".into()],
            y: vec!["z".into()],
            ordered: Vec::new(),
        };
        let said: Vec<String> = Diagnostic::refusal(&r, &Neutral)
            .suggestions
            .iter()
            .map(|g| g.text(&Neutral))
            .collect();
        assert_eq!(
            said,
            ["name the keys of `x` in `by`, and those of `y` in `by_y` where their names differ"]
        );
        // A refusal of a call without `by` keeps its code and names the keys.
        let r = JoinRefusal::SharedKeys {
            keys: vec!["id".into(), "day".into()],
            refusal: Box::new(JoinRefusal::KeyKinds {
                x: "day".into(),
                y: "day".into(),
                x_kind: ColumnKind::Date,
                y_kind: ColumnKind::Character,
            }),
        };
        let d = Diagnostic::refusal(&r, &Neutral);
        assert_eq!(d.code, "join_key_kinds");
        let last = d.suggestions.last().unwrap().text(&Neutral);
        assert_eq!(
            last,
            "state the keys in `by`, which the join took as the names that `x` and `y` share, `id` and `day`"
        );
    }

    #[test]
    fn a_breach_names_its_key_and_its_rows() {
        let r = JoinRefusal::Relationship {
            relationship: Relationship::OneToOne,
            admits: Relationship::ManyToOne,
            side: Side::Y,
            keys: 2,
            first: Breach {
                key: vec![("id".to_string(), Shown::Number("1".to_string()))],
                row: 0,
                matches: vec![0, 1, 2, 3, 4],
                count: 7,
            },
            given: Box::new(Given::of_join(
                How::Inner,
                Box::new(["id".into()]),
                None,
                false,
            )),
        };
        let d = Diagnostic::refusal(&r, &Neutral);
        assert_eq!(d.headline, "2 keys of `y` match more than one row of `x`.");
        assert_eq!(
            d.received.and_then(|r| r.text).as_deref(),
            Some(
                "`id` = 1, first in row 0 of `y`, matches rows 0, 1, 2, 3, 4, and 2 others of `x`"
            )
        );
        // R counts the rows from 1.
        let d = Diagnostic::refusal(&r, &crate::problem::RSyntax);
        assert_eq!(
            d.received.and_then(|r| r.text).as_deref(),
            Some(
                "`id` = 1, first in row 1 of `y`, matches rows 1, 2, 3, 4, 5, and 2 others of `x`"
            )
        );
    }

    /// A conversion whose call holds more than `SUGGESTED` values is a
    /// suggestion in words, which was none, and the refusal keeps its every
    /// other part.
    #[test]
    fn a_conversion_of_more_than_suggested_values_is_in_words() {
        let refusal = |n: usize| {
            let levels = (1..=n).map(|i| format!("L{i:02}").into()).collect();
            let r = JoinRefusal::OuterLevels {
                how: How::Full,
                x: "f".into(),
                y: "f".into(),
                y_levels: vec!["a".into()],
                y_ordered: false,
                x_type: Box::new(FieldType::Factor {
                    levels,
                    ordered: false,
                    missing: false,
                }),
                sensitive: false,
            };
            Diagnostic::refusal(&r, &crate::problem::RSyntax)
        };
        let (fits, past) = (
            refusal(crate::problem::SUGGESTED),
            refusal(crate::problem::SUGGESTED + 1),
        );
        assert_eq!(fits.suggestions.len(), 1);
        let x_type = |n: usize| FieldType::Factor {
            levels: (1..=n).map(|i| format!("L{i:02}").into()).collect(),
            ordered: false,
            missing: false,
        };
        let words: Vec<String> = past
            .suggestions
            .iter()
            .map(|x| x.text(&crate::problem::RSyntax))
            .collect();
        assert_eq!(
            words,
            [format!(
                "convert the column `f` of `y` to {}, the type of the key of `x`, with r8to_raven(), refusing a value that the conversion would change",
                crate::ir::notation::notation(
                    &x_type(crate::problem::SUGGESTED + 1),
                    &crate::problem::RSyntax
                )
            )]
        );
        assert_eq!(
            (
                &past.code,
                &past.headline,
                &past.detail,
                &past.expected,
                &past.received
            ),
            (
                &fits.code,
                &fits.headline,
                &fits.detail,
                &fits.expected,
                &fits.received
            )
        );
    }

    #[test]
    fn the_levels_of_y_are_written_as_the_host_writes_a_string() {
        let r = JoinRefusal::OuterLevels {
            how: How::Full,
            x: "f".into(),
            y: "f".into(),
            y_levels: vec!["a\"b".into(), "c\\d".into()],
            y_ordered: false,
            x_type: Box::new(FieldType::Integer(Default::default())),
            sensitive: false,
        };
        let d = Diagnostic::refusal(&r, &crate::problem::RSyntax);
        assert_eq!(
            d.received.and_then(|r| r.text).as_deref(),
            Some(r#"a factor of the levels "a\"b" and "c\\d""#)
        );
    }
}
