//! The refusals of a pivot: neither or both of `values_from` and
//! `aggregates`, columns that `x` does not hold, that the arguments name
//! twice, or whose cells do not read, a names column of a type whose values
//! name no column or that holds a missing value, a value column of a type
//! that no table holds, more new columns than the setting
//! `pivot_max_columns`, a new name that is no column name or that the result
//! holds twice, a cell that two rows give, a `fill` that a new column's
//! type does not admit, more rows of `x` than a result's column holds, and a
//! need of memory above the setting `memory_limit`. Each is a record of the
//! catalog's codes `pivot_*`.

use crate::diagnostic::call::{CallExpr, call, hole, reference};
use crate::diagnostic::{Object, PairKind, Received, Refusal, Suggestion};
use crate::ir::FieldType;
use crate::ir::notation::column_notation;
use crate::memory::{MemoryRefusal, refusal_of, result_rows_text, rows_text};
use crate::message::{group_digits, pluralize};
use crate::metadata::ColumnKind;
use crate::problem::{Lit, Position, Syntax, ValuesHidden, hides_content};
use crate::rules::{Shown, TableNotRead};
use crate::table::join::MAX_ROWS;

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
#[non_exhaustive]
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
        why: TableNotRead,
    },
    /// A table that does not read.
    TableUnread {
        /// Why it does not read.
        why: TableNotRead,
    },
    /// A names column of a type whose values name no column.
    NamesType {
        /// The column.
        name: String,
        /// Its type.
        ty: Box<FieldType>,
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
        /// Its type.
        ty: Box<FieldType>,
    },
    /// A names column that is sensitive, whose values a print would show as the names of
    /// columns.
    NamesSensitive {
        /// The column.
        name: String,
        /// Whether the type of the table declares the column, whose mark a raven of the
        /// table can lose.
        declared: bool,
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
        /// The names column, whose value the name holds.
        names_from: String,
    },
    /// Cells that two rows or more give, with `values_from`.
    CellsRepeated {
        /// The cells.
        cells: u64,
        /// The names column.
        names_from: String,
        /// The name of the first cell, in the order of the result.
        name: Shown,
        /// The group of the first cell: the value of each id column at its
        /// first row.
        group: Vec<(String, Shown)>,
        /// The first two rows of the first cell, from 0, as the placement
        /// numbers the rows of `x`.
        rows: (u32, u32),
        /// The first value column, which the suggestions read.
        value: String,
    },
    /// A `fill` that a new column's type does not admit.
    Fill {
        /// The first new column whose type refuses it.
        column: String,
        /// That type, in the form that admits no missing cell.
        ty: Box<FieldType>,
        /// The validator's message, which can state the levels of `ty`.
        why: String,
        /// The value that the validator found.
        found: Option<Shown>,
        /// The type of the table marks a column `sensitive`.
        sensitive: bool,
    },
    /// More rows of `x` than [`MAX_ROWS`].
    Rows {
        /// The rows of `x`.
        rows: u64,
    },
    /// A need of memory that the limit refuses, or an allocation that the
    /// allocator refused.
    Memory {
        /// The refusal of the memory, with the need by part; boxed, as the
        /// need and the reading are larger than the other refusals.
        memory: Box<MemoryRefusal>,
        /// The cells of the new columns: the result's rows times its new
        /// columns.
        cells: u64,
        /// The rows of the result.
        rows: u64,
        /// The new columns.
        columns: u64,
        /// The rows of `x`.
        x_rows: u64,
        /// The names, the values of the names column.
        names: u64,
        /// The names column.
        names_from: String,
    },
    /// A need of memory of the grouping of the rows of `x`, before the rows
    /// are grouped, that the limit refuses.
    GroupingMemory {
        /// The refusal of the memory, with the need by part.
        memory: Box<MemoryRefusal>,
        /// The rows of `x`.
        x_rows: u64,
    },
}

/// The share of the cells `cells` that `rows` rows fill at most, in words,
/// where it is under 1%: `0.04%`, `less than 0.01%`; `None` from 1%.
fn small_share(rows: u64, cells: u64) -> Option<String> {
    if cells == 0 || rows.saturating_mul(100) >= cells {
        return None;
    }
    let pct = rows as f64 / cells as f64 * 100.0;
    Some(if pct < 0.01 {
        "less than 0.01%".to_string()
    } else if pct < 0.1 {
        format!("{pct:.3}%")
    } else {
        format!("{pct:.2}%")
    })
}

/// The kind of a column in words: `a column of doubles`.
fn kind_text(k: Option<ColumnKind>) -> &'static str {
    match k {
        Some(ColumnKind::Logical) => "a column of logicals",
        Some(ColumnKind::Integer) => "a column of integers",
        Some(ColumnKind::Double) => "a column of doubles",
        Some(ColumnKind::Character) => "a column of strings",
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
            PivotRefusal::NamesSensitive { .. } => "pivot_names_sensitive",
            PivotRefusal::NamesMissing { .. } => "pivot_names_missing",
            PivotRefusal::ValueType { .. } => "pivot_value_type",
            PivotRefusal::Columns { .. } => "pivot_columns",
            PivotRefusal::Name { .. } => "pivot_name",
            PivotRefusal::CellsRepeated { .. } => "pivot_cells_repeated",
            PivotRefusal::Fill { .. } => "pivot_fill",
            PivotRefusal::Rows { .. } => "pivot_rows",
            PivotRefusal::Memory { .. } | PivotRefusal::GroupingMemory { .. } => {
                refusal_of("R8::pivot").0
            }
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
            | PivotRefusal::CellsRepeated { .. }
            | PivotRefusal::Rows { .. }
            | PivotRefusal::Memory { .. }
            | PivotRefusal::GroupingMemory { .. } => PairKind::Value,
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
            PivotRefusal::NamesSensitive { name, .. } => format!(
                "The names column {} is sensitive, and the pivot would show its values as the names of columns.",
                s.name(name)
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
                max,
                ..
            } => format!(
                "The pivot must give at most {}, not {}: {} holds {}.",
                pluralize(*max, "new column", "new columns"),
                group_digits(*columns),
                s.name(names_from),
                pluralize(*names, "value", "values")
            ),
            // The name holds a cell, so that the column of the cell stands for it
            // where values are withheld.
            PivotRefusal::Name {
                why, names_from, ..
            } if hides_content(s) => {
                let from = format!("made from a value of {}", s.name(names_from));
                match why {
                    NameProblem::Invalid => {
                        format!("A new column takes a name {from}, which is not a column name.")
                    }
                    NameProblem::InBy => {
                        format!("A new column takes a name {from}, which an id column holds.")
                    }
                    NameProblem::Repeated => {
                        format!("Two new columns would have the same name, {from}.")
                    }
                }
            }
            PivotRefusal::Name { name, why, .. } => match why {
                NameProblem::Invalid => format!(
                    "A new column takes the name {}, which is not a column name.",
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
            PivotRefusal::Fill {
                column, sensitive, ..
            } => format!(
                "{} is not a value of {}.",
                s.name("fill"),
                if *sensitive || hides_content(s) {
                    "a new column".to_string()
                } else {
                    format!("the new column {}", s.name(column))
                }
            ),
            PivotRefusal::Rows { rows } => format!(
                "{} must have at most {} rows, not {}.",
                s.name("x"),
                group_digits(MAX_ROWS),
                group_digits(*rows)
            ),
            PivotRefusal::Memory { memory, .. } | PivotRefusal::GroupingMemory { memory, .. } => {
                memory.headline("The pivot", Some("R8::pivot"), s)
            }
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
                "a names column of strings, integers, dates, or a factor".to_string()
            }
            PivotRefusal::NamesSensitive { .. } => "a names column that is not sensitive".to_string(),
            PivotRefusal::NamesMissing { .. } => "a name in every row".to_string(),
            PivotRefusal::ValueType { .. } => {
                "value columns of logicals, numbers, strings, a factor, dates, date-times, or civil date-times"
                    .to_string()
            }
            PivotRefusal::Columns { max, .. } if !s.has("R8::setting") => {
                let max = group_digits(*max);
                format!("at most {max} new columns, {}", s.name("max_columns"))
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
            PivotRefusal::Fill { ty, sensitive, .. } => {
                format!("a value of `{}`", column_notation(ty, *sensitive, s))
            }
            PivotRefusal::Rows { .. } => format!("at most {} rows", group_digits(MAX_ROWS)),
            PivotRefusal::Memory { memory, .. } | PivotRefusal::GroupingMemory { memory, .. } => {
                memory.expected(s)
            }
        }
    }

    fn received(&self, s: &dyn Syntax) -> Received {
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
                text(why.text(s))
            }
            PivotRefusal::NamesType { ty, .. } | PivotRefusal::ValueType { ty, .. } => {
                text(crate::ir::notation::notation(ty, s))
            }
            PivotRefusal::NamesSensitive { .. } => text("a sensitive column".to_string()),
            PivotRefusal::NamesMissing { count, rows, .. } => text(format!(
                "{} missing of {}",
                group_digits(*count),
                pluralize(*rows, "row", "rows")
            )),
            PivotRefusal::Columns { columns, .. } => {
                text(pluralize(*columns, "new column", "new columns"))
            }
            PivotRefusal::Name { names_from, .. } if hides_content(s) => text(format!(
                "a name made from a value of {}",
                syntax.name(names_from)
            )),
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
                group,
                rows: (a, b),
                ..
            } => {
                let of_group = if group.is_empty() {
                    String::new()
                } else {
                    let keys: Vec<String> = group
                        .iter()
                        .map(|(c, v)| format!("{} = {}", s.name(c), s.shown(v)))
                        .collect();
                    format!(" in the group {}", keys.join(", "))
                };
                text(format!(
                    "{}; the first, {} = {}{of_group}, given by rows {} and {}",
                    pluralize(*cells, "cell", "cells"),
                    s.name(names_from),
                    s.shown(name),
                    group_digits(Position(u64::from(*a)).number(s)),
                    group_digits(Position(u64::from(*b)).number(s))
                ))
            }
            PivotRefusal::Fill {
                found, sensitive, ..
            } if *sensitive || hides_content(s) => {
                let s = ValuesHidden {
                    syntax: s,
                    hidden: true,
                };
                text(found.as_ref().map_or("a value".into(), |f| s.shown(f)))
            }
            PivotRefusal::Fill { why, .. } => text(why.clone()),
            PivotRefusal::Rows { rows } => text(pluralize(*rows, "row", "rows")),
            PivotRefusal::Memory {
                memory,
                cells,
                rows,
                columns,
                x_rows,
                ..
            } => {
                let fill = small_share(*x_rows, *cells).map_or_else(String::new, |share| {
                    format!(
                        ", of which the {} of {} fill at most {share}",
                        pluralize(*x_rows, "row", "rows"),
                        s.name("x")
                    )
                });
                text(format!(
                    "{}; {}, {} by {}{fill}",
                    memory.need_text(),
                    pluralize(*cells, "cell", "cells"),
                    pluralize(*rows, "row", "rows"),
                    pluralize(*columns, "new column", "new columns"),
                ))
            }
            PivotRefusal::GroupingMemory { memory, x_rows } => text(format!(
                "{}; the {} of {}",
                memory.need_text(),
                pluralize(*x_rows, "row", "rows"),
                s.name("x")
            )),
        }
    }

    fn detail(&self, s: &dyn Syntax) -> Option<String> {
        match self {
            PivotRefusal::Memory {
                memory,
                rows,
                x_rows,
                ..
            } => memory.detail(|| result_rows_text(*rows, *x_rows, s)),
            PivotRefusal::GroupingMemory { memory, x_rows } => {
                memory.detail(|| rows_text(*x_rows, s))
            }
            _ => None,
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
                            ("names_from", CallExpr::from(names_from)),
                            ("values_from", hole("the value columns")),
                        ],
                    ),
                    "spreads the value columns, one row for each cell",
                ),
                Suggestion::words(match s.has("R8::calc") {
                    true => format!(
                        "give {}, a list of entries of {}, which reduce the rows of each cell",
                        s.name("aggregates"),
                        s.call(&call("R8::calc", &[]))
                    ),
                    false => format!(
                        "give {}, the calculations that reduce the rows of each cell",
                        s.name("aggregates")
                    ),
                }),
            ],
            PivotRefusal::ValuesBoth => vec![Suggestion::words(format!(
                "keep one of the two: {} spreads the value columns, and {} reduces the rows of each cell",
                s.name("values_from"),
                s.name("aggregates")
            ))],
            PivotRefusal::ColumnUnknown {
                name,
                nearest: Some(n),
                ..
            } => vec![Suggestion::words(format!(
                "use the column {} of {}, {}",
                s.name(n),
                s.name("x"),
                crate::name::nearest_clause(name, n)
            ))],
            PivotRefusal::NamesType { name, .. } => vec![Suggestion::words(format!(
                "convert {} to strings, integers, dates, or a factor with {}, so that its values name the new columns",
                s.name(name),
                ["R8::to_raven", "R8::set"]
                    .into_iter()
                    .filter(|f| s.has(f))
                    .map(|f| s.call(&call(f, &[])))
                    .collect::<Vec<_>>()
                    .join(" or ")
            ))],
            PivotRefusal::NamesSensitive { name, declared } => {
                let raven = || call("R8::to_raven", &[("x", reference("x"))]);
                let table = declared.then(raven).unwrap_or_else(|| reference("x"));
                let marks = CallExpr::record([(name.as_str(), CallExpr::from(false))]);
                vec![
                    Suggestion::words(format!(
                        "take the names from a column of codes in place of {}",
                        s.name(name)
                    )),
                    Suggestion::call(
                        call("R8::set", &[("x", table), ("sensitive", marks)]),
                        format!(
                            "gives a table to pivot that shows the values of {}",
                            s.name(name)
                        ),
                    ),
                ]
            }
            PivotRefusal::NamesMissing { name, .. } => vec![Suggestion::words(format!(
                "keep the rows whose {} is not missing with {} before the pivot",
                s.name(name),
                s.call(&call("R8::filter", &[]))
            ))],
            PivotRefusal::Columns { names_from, .. } => vec![
                Suggestion::words(format!(
                    "check {}: each of its values names a new column, and an id column gives one column for each id",
                    s.name(names_from)
                )),
                Suggestion::words(match s.has("R8::setting") {
                    true => format!(
                        "raise the setting {}, whose sources {} lists",
                        s.lit(&Lit::Str("pivot_max_columns".to_string())),
                        s.call(&call(
                            "R8::setting",
                            &[("key", CallExpr::from("pivot_max_columns"))]
                        ))
                    ),
                    false => format!(
                        "raise {}, the number of columns that the call may make",
                        s.name("max_columns")
                    ),
                }),
            ],
            PivotRefusal::Name { why, .. } => vec![Suggestion::words(match why {
                NameProblem::Invalid | NameProblem::Repeated => format!(
                    "give another {}, or change the values of the names column with {} before the pivot, so that each new column has a name of its own",
                    s.name("separator"),
                    s.call(&call("R8::set", &[]))
                ),
                NameProblem::InBy => format!(
                    "rename the id column with {} before the pivot",
                    s.call(&call("R8::rename", &[]))
                ),
            })],
            PivotRefusal::CellsRepeated { value, .. } => vec![
                Suggestion::words(format!(
                    "give {} to reduce the rows of each cell: {} keeps the last row, {} averages them, and {} counts them",
                    s.name("aggregates"),
                    format_args!("`last({value})`"),
                    format_args!("`mean({value})`"),
                    "`n()`"
                )),
                Suggestion::words(format!(
                    "add to {} the columns that tell the rows of a cell apart",
                    s.name("by")
                )),
            ],
            PivotRefusal::Fill { .. } => vec![Suggestion::words(format!(
                "give a {} that the type of every new column admits",
                s.name("fill")
            ))],
            PivotRefusal::Rows { .. } => vec![Suggestion::words(format!(
                "pivot the rows of {} in parts, each of at most {} rows",
                s.name("x"),
                group_digits(MAX_ROWS)
            ))],
            PivotRefusal::Memory {
                memory,
                x_rows,
                names,
                names_from,
                ..
            } => {
                let mut out = vec![
                    Suggestion::words(format!(
                        "keep the long form, which holds the same values in {}",
                        pluralize(*x_rows, "row", "rows")
                    )),
                    Suggestion::words(format!(
                        "pivot fewer names: {} holds {}",
                        s.name(names_from),
                        pluralize(*names, "value", "values")
                    )),
                    Suggestion::words(format!("group by fewer id columns with {}", s.name("by"))),
                ];
                out.extend(memory.suggestion(s));
                out
            }
            PivotRefusal::GroupingMemory { memory, x_rows } => {
                let mut out = vec![
                    Suggestion::words(format!(
                        "keep the long form, which holds the same values in {}",
                        pluralize(*x_rows, "row", "rows")
                    )),
                    Suggestion::words(format!("group by fewer id columns with {}", s.name("by"))),
                ];
                out.extend(memory.suggestion(s));
                out
            }
            _ => Vec::new(),
        }
    }

    fn function(&self) -> Option<String> {
        Some("R8::pivot".to_string())
    }
    fn argument(&self) -> Option<&str> {
        match self {
            PivotRefusal::ColumnUnknown { argument, .. } => Some(argument),
            PivotRefusal::ColumnRepeated { arguments, .. } => Some(&arguments.1),
            PivotRefusal::ValuesNone { .. } => Some("values_from"),
            PivotRefusal::ValuesBoth => Some("aggregates"),
            PivotRefusal::NamesType { .. }
            | PivotRefusal::NamesSensitive { .. }
            | PivotRefusal::NamesMissing { .. } => Some("names_from"),
            PivotRefusal::Fill { .. } => Some("fill"),
            _ => None,
        }
    }
}
