//! The refusals of a pivot: neither or both of `values_from` and
//! `aggregates`, columns that `x` does not hold, that the arguments name
//! twice, or whose cells do not read, a names column of a type whose values
//! name no column or that holds a missing value, a value column of a type
//! that no table holds, more new columns than the setting
//! `pivot_max_columns`, a new name that is no column name or that the result
//! holds twice, a cell that two rows give, and a `fill` that a new column's
//! type does not admit. Each is a record of the catalog's codes `pivot_*`.
//!
//! spec: R8/reshape#refusals

use serde_json::json;

use crate::diagnostic::call::{call, hole, reference};
use crate::diagnostic::{Object, PairKind, Received, Refusal, Suggestion};
use crate::message::{group_digits, pluralize};
use crate::metadata::ColumnKind;
use crate::problem::{Lit, Syntax};

/// Why a new column's name is refused.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NameProblem {
    /// It is empty, begins with `$`, or holds a control character.
    Invalid,
    /// An id column holds it.
    InBy,
    /// Another new column takes it.
    Repeated,
}

/// A pivot that the call's arguments or the table refuse.
#[derive(Debug, Clone, PartialEq)]
pub enum PivotRefusal {
    /// Neither `values_from` nor `aggregates`, or one that names nothing.
    ValuesNone {
        /// The names column, which the suggested calls repeat.
        names_from: String,
    },
    /// Both `values_from` and `aggregates`.
    ValuesBoth,
    /// A name of an argument that is no column of `x`.
    ColumnUnknown {
        /// The argument: `names_from`, `values_from`, or `by`.
        argument: String,
        /// The name.
        name: String,
        /// The nearest name of a column of `x`, where one is near.
        nearest: Option<String>,
    },
    /// A column that one argument names twice, or that two name.
    ColumnRepeated {
        /// The column.
        name: String,
        /// The arguments of its two places, in order; one argument twice.
        arguments: (String, String),
    },
    /// A column whose cells do not read.
    ColumnUnread {
        /// The column.
        name: String,
        /// Why its cells do not read.
        why: String,
    },
    /// A table that does not read.
    TableUnread {
        /// Why it does not read.
        why: String,
    },
    /// A names column of a type whose values name no column.
    NamesType {
        /// The column.
        name: String,
        /// Its type, in the notation of types.
        ty: String,
        /// Its kind, `None` for a type that no table holds.
        kind: Option<ColumnKind>,
    },
    /// A names column that holds a missing value.
    NamesMissing {
        /// The column.
        name: String,
        /// The rows whose name is missing.
        count: u64,
        /// The rows of `x`.
        rows: u64,
    },
    /// A value column of a type that no table holds.
    ValueType {
        /// The column.
        name: String,
        /// Its type, in the notation of types.
        ty: String,
    },
    /// More new columns than the setting `pivot_max_columns`.
    Columns {
        /// The new columns.
        columns: u64,
        /// The names, the values of the names column.
        names: u64,
        /// The names column.
        names_from: String,
        /// The setting.
        max: u64,
    },
    /// A new column's name that is refused.
    Name {
        /// The name.
        name: String,
        /// The value column or the entry that the name begins with, where
        /// the call gives several.
        value: Option<String>,
        /// The name, a value of the names column, that the name holds.
        label: String,
        /// Why it is refused.
        why: NameProblem,
    },
    /// Cells that two rows or more give, with `values_from`.
    CellsRepeated {
        /// The cells.
        cells: u64,
        /// The names column.
        names_from: String,
        /// The name of the first cell, in the order of the result.
        name: String,
        /// The first two rows of the first cell, from 0.
        rows: (u64, u64),
        /// The first value column, which the suggestions read.
        value: String,
    },
    /// A `fill` that a new column's type does not admit.
    Fill {
        /// The first new column whose type refuses it.
        column: String,
        /// That type, in the form that admits no missing cell, in the
        /// notation of types.
        ty: String,
        /// The validator's message.
        why: String,
    },
}

/// The kind of a column in words: `a column of doubles`.
fn kind_text(k: Option<ColumnKind>) -> &'static str {
    match k {
        Some(ColumnKind::Logical) => "a column of logicals",
        Some(ColumnKind::Integer) => "a column of integers",
        Some(ColumnKind::Double) => "a column of doubles",
        Some(ColumnKind::Character) => "a column of texts",
        Some(ColumnKind::Date) => "a column of dates",
        Some(ColumnKind::DateTime) => "a column of date-times",
        Some(ColumnKind::CivilDatetime) => "a column of civil date-times",
        Some(ColumnKind::Factor { ordered: false }) => "a factor",
        Some(ColumnKind::Factor { ordered: true }) => "an ordered factor",
        None => "a column of no kind of a table",
    }
}

impl Refusal for PivotRefusal {
    fn code(&self) -> String {
        match self {
            PivotRefusal::ValuesNone { .. } => "pivot_values_none",
            PivotRefusal::ValuesBoth => "pivot_values_both",
            PivotRefusal::ColumnUnknown { .. } => "pivot_column_unknown",
            PivotRefusal::ColumnRepeated { .. } => "pivot_column_repeated",
            PivotRefusal::ColumnUnread { .. } => "pivot_column_unread",
            PivotRefusal::TableUnread { .. } => "pivot_table_unread",
            PivotRefusal::NamesType { .. } => "pivot_names_type",
            PivotRefusal::NamesMissing { .. } => "pivot_names_missing",
            PivotRefusal::ValueType { .. } => "pivot_value_type",
            PivotRefusal::Columns { .. } => "pivot_columns",
            PivotRefusal::Name { .. } => "pivot_name",
            PivotRefusal::CellsRepeated { .. } => "pivot_cells_repeated",
            PivotRefusal::Fill { .. } => "pivot_fill",
        }
        .to_string()
    }

    fn kind(&self) -> PairKind {
        match self {
            PivotRefusal::ColumnUnread { .. }
            | PivotRefusal::TableUnread { .. }
            | PivotRefusal::NamesMissing { .. }
            | PivotRefusal::Columns { .. }
            | PivotRefusal::Name { .. }
            | PivotRefusal::CellsRepeated { .. } => PairKind::Value,
            _ => PairKind::Argument,
        }
    }

    fn headline(&self, s: &dyn Syntax) -> String {
        match self {
            PivotRefusal::ValuesNone { .. } => format!(
                "The call gives neither {} nor {}.",
                s.name("values_from"),
                s.name("aggregates")
            ),
            PivotRefusal::ValuesBoth => format!(
                "The call gives both {} and {}.",
                s.name("values_from"),
                s.name("aggregates")
            ),
            PivotRefusal::ColumnUnknown { argument, name, .. } => format!(
                "{} names {}, which is not a column of {}.",
                s.name(argument),
                s.name(name),
                s.name("x")
            ),
            PivotRefusal::ColumnRepeated {
                name,
                arguments: (a, b),
            } if a == b => format!("{} names {} twice.", s.name(a), s.name(name)),
            PivotRefusal::ColumnRepeated {
                name,
                arguments: (a, b),
            } => format!(
                "{} and {} each name {}.",
                s.name(a),
                s.name(b),
                s.name(name)
            ),
            PivotRefusal::ColumnUnread { name, .. } => format!(
                "The cells of column {} of {} do not read.",
                s.name(name),
                s.name("x")
            ),
            PivotRefusal::TableUnread { .. } => {
                format!("{} does not read as a table.", s.name("x"))
            }
            PivotRefusal::NamesType { name, kind, .. } => format!(
                "The names column {} is {}, whose values name no column.",
                s.name(name),
                kind_text(*kind)
            ),
            PivotRefusal::NamesMissing { name, count, .. } => format!(
                "The names column {} is missing in {}.",
                s.name(name),
                pluralize(*count, "row", "rows")
            ),
            PivotRefusal::ValueType { name, .. } => format!(
                "The value column {} is of a type that no column of a table holds.",
                s.name(name)
            ),
            PivotRefusal::Columns {
                columns,
                names,
                names_from,
                ..
            } => format!(
                "The pivot gives {}: {} holds {}.",
                pluralize(*columns, "new column", "new columns"),
                s.name(names_from),
                pluralize(*names, "value", "values")
            ),
            PivotRefusal::Name { name, why, .. } => match why {
                NameProblem::Invalid => format!(
                    "A new column takes the name {}, which is no column name.",
                    s.lit(&Lit::Str(name.clone()))
                ),
                NameProblem::InBy => format!(
                    "A new column takes the name {}, which an id column holds.",
                    s.name(name)
                ),
                NameProblem::Repeated => {
                    format!("Two new columns take the name {}.", s.name(name))
                }
            },
            PivotRefusal::CellsRepeated { cells, .. } => format!(
                "{} given by more than one row.",
                pluralize(*cells, "cell of the result is", "cells of the result are")
            ),
            PivotRefusal::Fill { column, .. } => format!(
                "{} is not a value of the new column {}.",
                s.name("fill"),
                s.name(column)
            ),
        }
    }

    fn expected(&self, s: &dyn Syntax) -> String {
        match self {
            PivotRefusal::ValuesNone { .. } | PivotRefusal::ValuesBoth => format!(
                "exactly one of {}, the value columns, and {}, the entries that reduce the rows of each cell",
                s.name("values_from"),
                s.name("aggregates")
            ),
            PivotRefusal::ColumnUnknown { .. } => {
                format!("the name of a column of {}", s.name("x"))
            }
            PivotRefusal::ColumnRepeated { .. } => {
                "each column once among the arguments".to_string()
            }
            PivotRefusal::ColumnUnread { .. } => "a column whose cells read".to_string(),
            PivotRefusal::TableUnread { .. } => "an R8 table".to_string(),
            PivotRefusal::NamesType { .. } => {
                "a names column of texts, integers, dates, or a factor".to_string()
            }
            PivotRefusal::NamesMissing { .. } => "a name in every row".to_string(),
            PivotRefusal::ValueType { .. } => {
                "value columns of logicals, numbers, texts, a factor, dates, date-times, or civil date-times"
                    .to_string()
            }
            PivotRefusal::Columns { max, .. } => format!(
                "at most {} new columns, the setting {}",
                group_digits(*max),
                s.lit(&Lit::Str("pivot_max_columns".to_string()))
            ),
            PivotRefusal::Name { .. } => {
                "a name of its own for each column of the result, not empty, not beginning with `$`, and without a control character"
                    .to_string()
            }
            PivotRefusal::CellsRepeated { .. } => {
                "at most one row for each cell, the pair of a group of the id columns and a name"
                    .to_string()
            }
            PivotRefusal::Fill { ty, .. } => format!("a value of `{ty}`"),
        }
    }

    fn received(&self, _s: &dyn Syntax) -> Received {
        let text = |t: String| Received {
            text: Some(t),
            ..Received::of(Object::Other)
        };
        let syntax = crate::problem::Neutral;
        match self {
            PivotRefusal::ValuesNone { .. } => text("neither".to_string()),
            PivotRefusal::ValuesBoth => text("both".to_string()),
            PivotRefusal::ColumnUnknown { name, .. }
            | PivotRefusal::ColumnRepeated { name, .. } => text(name.clone()),
            PivotRefusal::ColumnUnread { why, .. } | PivotRefusal::TableUnread { why } => {
                text(why.clone())
            }
            PivotRefusal::NamesType { ty, .. } | PivotRefusal::ValueType { ty, .. } => {
                text(ty.clone())
            }
            PivotRefusal::NamesMissing { count, rows, .. } => text(format!(
                "{} missing of {}",
                group_digits(*count),
                pluralize(*rows, "row", "rows")
            )),
            PivotRefusal::Columns { columns, .. } => {
                text(pluralize(*columns, "new column", "new columns"))
            }
            PivotRefusal::Name {
                name, value, label, ..
            } => text(match value {
                Some(v) => format!(
                    "{}, from {} and the name {}",
                    syntax.lit(&Lit::Str(name.clone())),
                    syntax.name(v),
                    syntax.lit(&Lit::Str(label.clone()))
                ),
                None => format!(
                    "{}, from the name {}",
                    syntax.lit(&Lit::Str(name.clone())),
                    syntax.lit(&Lit::Str(label.clone()))
                ),
            }),
            PivotRefusal::CellsRepeated {
                cells,
                names_from,
                name,
                rows: (a, b),
                ..
            } => text(format!(
                "{}; the first, where {} is {}, given by rows {} and {}",
                pluralize(*cells, "cell", "cells"),
                syntax.name(names_from),
                syntax.lit(&Lit::Str(name.clone())),
                group_digits(a + 1),
                group_digits(b + 1)
            )),
            PivotRefusal::Fill { why, .. } => text(why.clone()),
        }
    }

    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        match self {
            PivotRefusal::ValuesNone { names_from } => vec![
                Suggestion::call(
                    call(
                        "R8::pivot",
                        &[
                            ("x", reference("x")),
                            ("names_from", json!(names_from)),
                            ("values_from", hole("the value columns")),
                        ],
                    ),
                    "spreads the value columns, one row for each cell",
                ),
                Suggestion::words(format!(
                    "{}, a list of entries of {}, reduces the rows of each cell.",
                    s.name("aggregates"),
                    s.call(&call("R8::calc", &[]))
                )),
            ],
            PivotRefusal::ValuesBoth => vec![Suggestion::words(format!(
                "{} spreads the value columns, and {} reduces the rows of each cell; the call gives one.",
                s.name("values_from"),
                s.name("aggregates")
            ))],
            PivotRefusal::ColumnUnknown {
                nearest: Some(n), ..
            } => vec![Suggestion::words(format!(
                "The nearest column of {} is {}.",
                s.name("x"),
                s.name(n)
            ))],
            PivotRefusal::NamesType { name, .. } => vec![Suggestion::words(format!(
                "A conversion of {} to texts, integers, dates, or a factor, by {} or {}, names the new columns.",
                s.name(name),
                s.call(&call("R8::to_raven", &[])),
                s.call(&call("R8::set", &[]))
            ))],
            PivotRefusal::NamesMissing { name, .. } => vec![Suggestion::words(format!(
                "{} of the rows whose {} is not missing, before the pivot, gives each row a name.",
                s.call(&call("R8::filter", &[])),
                s.name(name)
            ))],
            PivotRefusal::Columns { names_from, .. } => vec![
                Suggestion::words(format!(
                    "{} names the new columns by its values: a pivot over an id column gives one column for each id.",
                    s.name(names_from)
                )),
                Suggestion::words(format!(
                    "{} raises the limit.",
                    s.call(&call("R8::setting", &[("key", json!("pivot_max_columns"))]))
                )),
            ],
            PivotRefusal::Name { why, .. } => vec![Suggestion::words(match why {
                NameProblem::Invalid | NameProblem::Repeated => format!(
                    "Another {}, or {} of the values of the names column before the pivot, gives each new column a name of its own.",
                    s.name("separator"),
                    s.call(&call("R8::set", &[]))
                ),
                NameProblem::InBy => format!(
                    "{} of the id column before the pivot gives each column a name of its own.",
                    s.call(&call("R8::rename", &[]))
                ),
            })],
            PivotRefusal::CellsRepeated { value, .. } => vec![
                Suggestion::words(format!(
                    "{} reduces the rows of each cell: {} keeps the last row, {} averages them, and {} counts them.",
                    s.name("aggregates"),
                    format_args!("`last({value})`"),
                    format_args!("`mean({value})`"),
                    "`n()`"
                )),
                Suggestion::words(format!(
                    "{} with the columns that tell the rows of a cell apart gives each row a cell of its own.",
                    s.name("by")
                )),
            ],
            PivotRefusal::Fill { .. } => vec![Suggestion::words(format!(
                "A {} of the kind of every new column, within its type, fills the cells that no row gives.",
                s.name("fill")
            ))],
            _ => Vec::new(),
        }
    }

    fn function(&self) -> Option<String> {
        Some("R8::pivot".to_string())
    }
}
