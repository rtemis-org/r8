//! The refusals of a join: arguments that name no keys or keys of kinds that
//! do not compare, tables that share no name where `by` is not given, names
//! that the result would hold twice, matches that breach the call's
//! `relationship` or `must_match`, a result of more rows than a table
//! holds, and a need of memory above the setting `memory_limit`. Each is a record of the catalog's codes `join_*`; a refusal of a
//! call whose keys are the names that both tables share also says so
//! ([`JoinRefusal::SharedKeys`]).
//!
//! spec: R8/joins#refusals

use serde_json::{Value, json};

use super::{How, MustMatch, Relationship, Side};
use crate::diagnostic::call::{call, field_type, reference};
use crate::diagnostic::{Object, PairKind, Received, Refusal, Suggestion};
use crate::ir::FieldType;
use crate::memory::MemoryRefusal;
use crate::message::{group_digits, pluralize};
use crate::metadata::ColumnKind;
use crate::problem::{Lit, Position, Syntax, and_list, others, series};
use crate::rules::Shown;

/// The rows that a record lists at most.
pub const LISTED: usize = 5;

/// The arguments of a call of a join that a suggested call repeats.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Given {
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
}

impl Given {
    /// The call of a join with the given call's tables, its keys by name, its
    /// kind where it is not the default, and `more`.
    pub(crate) fn call(&self, more: &[(&str, Value)]) -> Value {
        let mut args = vec![
            ("x", reference("x")),
            ("y", reference("y")),
            ("by", keys_value(&self.by)),
        ];
        if let Some(by_y) = &self.by_y {
            args.push(("by_y", keys_value(by_y)));
        }
        if self.how != How::Left && !more.iter().any(|(k, _)| *k == "how") {
            args.push(("how", json!(self.how.name())));
        }
        args.extend(more.iter().cloned());
        call("R8::join", &args)
    }
}

/// A key whose matches breach a relationship: its value in each key column,
/// the first row that holds it, and the rows of the other table that it
/// matches.
#[derive(Debug, Clone, PartialEq, Eq)]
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
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Unmatched {
    /// The row, from 0.
    pub row: u64,
    /// Its key's value in each key column, by the column's name.
    pub key: Vec<(String, Shown)>,
}

/// A join that the call's arguments or the tables' rows refuse.
#[derive(Debug, Clone, PartialEq)]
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
        why: String,
    },
    /// A table that does not read.
    TableUnread {
        /// The table.
        table: Side,
        /// Why it does not read.
        why: String,
    },
    /// A key column of a type that no join compares.
    KeyType {
        /// The table.
        table: Side,
        /// The column.
        name: String,
        /// Its type, in the notation of types.
        ty: String,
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
    },
    /// Columns of `y` outside its keys whose names `x` holds.
    Names {
        /// The names.
        names: Vec<String>,
        /// The refused call's arguments.
        given: Given,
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
        /// The table whose rows match several rows of the other.
        side: Side,
        /// The number of keys that match several rows.
        keys: u64,
        /// The first of those keys.
        first: Breach,
        /// The refused call's arguments.
        given: Given,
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
        given: Given,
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
        /// The rows of the result.
        rows: u64,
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
    /// A call without `by` of tables that share no name.
    ByNone {
        /// The names of the columns of `x`.
        x: Vec<String>,
        /// The names of the columns of `y`.
        y: Vec<String>,
    },
    /// A call that gives `by_y` without `by`.
    ByYAlone,
    /// A call that gives `suffix_y` without `by`, whose keys are every name
    /// that both tables share, so that no column of `y` takes the suffix.
    SuffixYAlone {
        /// The suffix.
        suffix: String,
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
        ColumnKind::Character => "a column of texts",
        ColumnKind::Date => "a column of dates",
        ColumnKind::DateTime => "a column of date-times",
        ColumnKind::CivilDatetime => "a column of civil date-times",
        ColumnKind::Factor { ordered: false } => "a factor",
        ColumnKind::Factor { ordered: true } => "an ordered factor",
    }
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

/// The names `keys` as a value of a call: one name, or a vector of several.
pub(crate) fn keys_value(keys: &[String]) -> Value {
    match keys {
        [one] => json!(one),
        _ => json!(keys),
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
            JoinRefusal::Memory { .. } => "join_memory",
            JoinRefusal::Filtering { .. } => "join_filtering",
            JoinRefusal::ByNone { .. } => "join_by_none",
            JoinRefusal::ByYAlone => "join_by_y_alone",
            JoinRefusal::SuffixYAlone { .. } => "join_suffix_y_alone",
            JoinRefusal::SharedKeys { refusal, .. } => return refusal.code(),
        }
        .to_string()
    }

    fn kind(&self) -> PairKind {
        match self {
            JoinRefusal::SharedKeys { refusal, .. } => refusal.kind(),
            JoinRefusal::Relationship { .. }
            | JoinRefusal::MustMatch { .. }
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
            JoinRefusal::ByNone { .. } => format!(
                "{} and {} share no column name, so {} has no default.",
                s.name("x"),
                s.name("y"),
                s.name("by")
            ),
            JoinRefusal::ByYAlone => {
                format!("{} is given without {}.", s.name("by_y"), s.name("by"))
            }
            JoinRefusal::SuffixYAlone { .. } => format!(
                "{} is given without {}: every name that both tables share is a key, and no column takes a suffix.",
                s.name("suffix_y"),
                s.name("by")
            ),
            JoinRefusal::ByEmpty => format!("{} names no column.", s.name("by")),
            JoinRefusal::ByCount { by, by_y } => format!(
                "{} holds {}, and {} {}.",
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
                s.name(table.name())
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
                "Key {} of {} is of `{ty}`, a type whose cells a join does not compare.",
                s.name(name),
                s.name(table.name())
            ),
            JoinRefusal::KeyKinds {
                x,
                y,
                x_kind,
                y_kind,
            } => format!(
                "Key {} of {} is {}, and key {} of {} {}.",
                s.name(x),
                s.name("x"),
                kind_text(*x_kind),
                s.name(y),
                s.name("y"),
                kind_text(*y_kind)
            ),
            JoinRefusal::KeyUnits {
                x,
                y,
                x_unit,
                y_unit,
            } => format!(
                "Key {} of {} is in {}, and key {} of {} in {}.",
                s.name(x),
                s.name("x"),
                s.lit(&Lit::Str(x_unit.clone())),
                s.name(y),
                s.name("y"),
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
                "With {}, the rows that only {} has take its key, and key {} of {} is {}, and key {} of {} {}.",
                Self::how_text(*how, s),
                s.name("y"),
                s.name(x),
                s.name("x"),
                kind_text(*x_kind),
                s.name(y),
                s.name("y"),
                kind_text(*y_kind)
            ),
            JoinRefusal::OuterLevels { how, x, y, .. } => format!(
                "With {}, the rows that only {} has take its key, and key {} of {} is a factor of other levels than key {} of {}.",
                Self::how_text(*how, s),
                s.name("y"),
                s.name(y),
                s.name("y"),
                s.name(x),
                s.name("x")
            ),
            JoinRefusal::Names { names, .. } => format!(
                "{} holds {} outside its keys whose names {} holds.",
                s.name("y"),
                pluralize(names.len() as u64, "column", "columns"),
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
            JoinRefusal::Rows { rows, table: None } => {
                format!("The join gives {} rows.", group_digits(*rows))
            }
            JoinRefusal::Rows {
                rows,
                table: Some(t),
            } => format!("{} has {} rows.", s.name(t.name()), group_digits(*rows)),
            JoinRefusal::Memory { memory, .. } => memory.headline("The join", s),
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
                "a key column of logicals, numbers, texts, a factor, dates, date-times, or civil date-times"
                    .to_string()
            }
            JoinRefusal::KeyKinds { .. } => {
                "keys that compare by value: numbers with numbers, texts and factors with texts and factors, and logicals, dates, date-times, or civil date-times with their own kind"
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
                "columns of {} outside its keys whose names {} does not hold, or {}",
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
        let syntax = crate::problem::Neutral;
        match self {
            JoinRefusal::SharedKeys { refusal, .. } => refusal.received(s),
            JoinRefusal::ByNone { x, y } => text(format!(
                "columns {} of {} and {} of {}",
                names_text(x, &syntax),
                syntax.name("x"),
                names_text(y, &syntax),
                syntax.name("y")
            )),
            JoinRefusal::ByYAlone => text(format!("no {}", syntax.name("by"))),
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
                text(why.clone())
            }
            JoinRefusal::KeyType { ty, .. } => text(ty.clone()),
            JoinRefusal::KeyKinds { y_kind, .. } | JoinRefusal::OuterKinds { y_kind, .. } => {
                text(kind_text(*y_kind).to_string())
            }
            JoinRefusal::KeyUnits { y_unit, .. } => text(y_unit.clone()),
            JoinRefusal::OuterLevels {
                y_levels,
                y_ordered,
                ..
            } => {
                let (shown, n) = crate::problem::listed_values(y_levels);
                let mut items: Vec<String> = shown.iter().map(|l| format!("\"{l}\"")).collect();
                if n > items.len() {
                    items.push(others(n - items.len()));
                }
                let ordered = if *y_ordered {
                    "an ordered factor"
                } else {
                    "a factor"
                };
                text(format!("{ordered} of the levels {}", and_list(&items)))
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
            } => text(format!(
                "{}; {} of the result from the {} of {}",
                memory.need_text(),
                pluralize(*rows, "row", "rows"),
                pluralize(*x_rows, "row", "rows"),
                s.name("x")
            )),
            JoinRefusal::Filtering { argument, .. } => text(argument.clone()),
        }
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
            JoinRefusal::ByNone { x, y } => {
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
                if let Some((a, b)) = near {
                    out.push(Suggestion::call(
                        call(
                            "R8::join",
                            &[
                                ("x", reference("x")),
                                ("y", reference("y")),
                                ("by", json!(a)),
                                ("by_y", json!(b)),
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
                nearest: Some(n),
                name,
            } if argument == "by" => vec![Suggestion::call(
                call(
                    "R8::rename",
                    &[
                        ("x", reference("y")),
                        ("from", json!(n)),
                        ("to", json!(name)),
                    ],
                ),
                format!(
                    "names the column {} of {} as the key of {}",
                    s.name(n),
                    s.name("y"),
                    s.name("x")
                ),
            )],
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
            JoinRefusal::OuterKinds { y, x_type, .. }
            | JoinRefusal::OuterLevels { y, x_type, .. } => field_type(x_type)
                .map(|t| {
                    vec![Suggestion::call(
                        call(
                            "R8::to_raven",
                            &[("x", reference("y")), ("types", json!({ y.as_str(): t }))],
                        ),
                        format!(
                            "converts the key of {} to the type of the key of {}, refusing a value that the conversion would change",
                            s.name("y"),
                            s.name("x")
                        ),
                    )]
                })
                .unwrap_or_default(),
            JoinRefusal::Names { names, given } => vec![
                Suggestion::call(
                    given.call(&[("suffix_y", json!("_y"))]),
                    format!("appends `_y` to those names of {}", s.name("y")),
                ),
                Suggestion::call(
                    call(
                        "R8::drop",
                        &[("x", reference("y")), ("columns", json!(names))],
                    ),
                    format!("leaves those columns out of {}", s.name("y")),
                ),
                Suggestion::words(format!(
                    "name in {} each column of both tables that is a key",
                    s.name("by")
                )),
            ],
            JoinRefusal::Relationship {
                relationship,
                side,
                given,
                ..
            } => {
                // The relationship that admits the matches of this side.
                let admits = match (relationship, side) {
                    (Relationship::OneToOne, Side::X) => Relationship::OneToMany,
                    (Relationship::OneToOne, Side::Y) => Relationship::ManyToOne,
                    _ => Relationship::ManyToMany,
                };
                vec![
                    Suggestion::call(
                        given.call(&[("relationship", json!(admits.name()))]),
                        format!(
                            "admits rows of {} that match several rows of {}",
                            s.name(side.name()),
                            s.name(side.other().name())
                        ),
                    ),
                    Suggestion::words(format!(
                        "add to {} a column of both tables that tells the matches apart",
                        s.name("by")
                    )),
                ]
            }
            JoinRefusal::MustMatch {
                side: Side::X,
                given,
                ..
            } => vec![Suggestion::call(
                given.call(&[("how", json!(How::Anti.name()))]),
                format!(
                    "gives the rows of {} that match no row of {}",
                    s.name("x"),
                    s.name("y")
                ),
            )],
            JoinRefusal::Memory { memory, .. } => {
                let mut out = vec![Suggestion::words(format!(
                    "add to {} a column of both tables that tells the matches apart, so that each row of {} matches fewer rows of {}",
                    s.name("by"),
                    s.name("x"),
                    s.name("y")
                ))];
                out.extend(memory.setting_suggestion(s));
                out
            }
            _ => Vec::new(),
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
        let given = Given {
            how: How::Left,
            by: Box::new(["id".into()]),
            by_y: None,
            shared: false,
        };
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
                why: "a list".into(),
            },
            JoinRefusal::TableUnread {
                table: Side::X,
                why: "a list".into(),
            },
            JoinRefusal::KeyType {
                table: Side::X,
                name: "id".into(),
                ty: "R8::json()".into(),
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
            },
            JoinRefusal::OuterLevels {
                how: How::Right,
                x: "f".into(),
                y: "f".into(),
                y_levels: vec!["a".into(), "b".into()],
                y_ordered: false,
                x_type: Box::new(FieldType::Integer(Default::default())),
            },
            JoinRefusal::Names {
                names: vec!["sex".into()],
                given: given.clone(),
            },
            JoinRefusal::SuffixNames {
                suffix: "_y".into(),
                names: vec!["a_y".into()],
            },
            JoinRefusal::Relationship {
                relationship: Relationship::ManyToOne,
                side: Side::Y,
                keys: 2,
                first: Breach {
                    key: key.clone(),
                    row: 0,
                    matches: vec![0, 1],
                    count: 2,
                },
                given: given.clone(),
            },
            JoinRefusal::MustMatch {
                must_match: MustMatch::X,
                side: Side::X,
                count: 7,
                first: vec![Unmatched { row: 4, key }],
                given,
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
                rows: 3_000_000,
                x_rows: 1_000,
            },
            JoinRefusal::Filtering {
                how: How::Semi,
                argument: "relationship".into(),
            },
            JoinRefusal::ByNone {
                x: vec!["Patient_ID".into()],
                y: vec!["patient_id".into()],
            },
            JoinRefusal::ByYAlone,
            JoinRefusal::SuffixYAlone {
                suffix: "_y".into(),
            },
            JoinRefusal::SharedKeys {
                keys: vec!["id".into()],
                refusal: Box::new(JoinRefusal::ByEmpty),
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
    fn a_call_without_by_names_the_shared_keys_or_the_names_near_each_other() {
        let r = JoinRefusal::ByNone {
            x: vec!["Patient_ID".into(), "sbp".into()],
            y: vec!["patient_id".into(), "sex".into()],
        };
        let d = Diagnostic::refusal(&r, &Neutral);
        assert_eq!(d.code, "join_by_none");
        assert_eq!(
            d.headline,
            "`x` and `y` share no column name, so `by` has no default."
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
            side: Side::Y,
            keys: 2,
            first: Breach {
                key: vec![("id".to_string(), Shown::Number("1".to_string()))],
                row: 0,
                matches: vec![0, 1, 2, 3, 4],
                count: 7,
            },
            given: Given {
                how: How::Inner,
                by: Box::new(["id".into()]),
                by_y: None,
                shared: false,
            },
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
}
