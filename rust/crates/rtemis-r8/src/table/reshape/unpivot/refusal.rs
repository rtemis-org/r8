//! The refusals of an unpivot: arguments that name no columns, columns that
//! `x` does not hold or that `columns` names twice, entries of a list of
//! different lengths, `labels` that do not name each stacked column once,
//! names that are no column names or that the result holds twice, stacked
//! columns of a type that no unpivot stacks, or of other kinds, units, zones,
//! or levels, a result of more rows than a table holds, and a need of memory
//! above the setting `memory_limit`. Each is a record of the catalog's codes
//! `unpivot_*`.

use crate::diagnostic::bind::{one_class, retyped};
use crate::diagnostic::call::{CallExpr, call, reference, type_text};
use crate::diagnostic::{Object, PairKind, Received, Refusal, Suggestion};
use crate::ir::FieldType;
use crate::ir::notation::notation;
use crate::memory::{MemoryRefusal, refusal_of, result_rows_text};
use crate::message::{group_digits, pluralize};
use crate::metadata::ColumnKind;
use crate::problem::{Lit, Syntax, and_list, column_levels, hides_content};
use crate::rules::TableNotRead;
use crate::table::join::MAX_ROWS;

/// An unpivot that the call's arguments or the table refuse.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum UnpivotRefusal {
    /// `columns` names no column: an empty selection, a list without
    /// entries, or an entry that names none.
    ColumnsEmpty {
        /// The entry that names none, for a list with entries.
        entry: Option<String>,
    },
    /// A name of `columns` that is no column of `x`.
    ColumnUnknown {
        /// The name.
        name: String,
        /// The nearest name of a column of `x`, where one is near.
        nearest: Option<String>,
    },
    /// A column that `columns` names twice.
    ColumnRepeated {
        /// The column.
        name: String,
        /// The entries of the two places, for a list.
        entries: Option<(String, String)>,
    },
    /// A stacked column whose cells do not read.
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
    /// A stacked column of a type that no unpivot stacks.
    ColumnType {
        /// The column.
        name: String,
        /// Its type.
        ty: Box<FieldType>,
    },
    /// Entries of a list of different numbers of columns.
    EntryLengths {
        /// Each entry and its number of columns, in order.
        entries: Vec<(String, u64)>,
    },
    /// A list of `columns` without `labels`.
    LabelsRequired {
        /// The columns of each entry, by entry, in order, from which a
        /// suggestion reads labels.
        entries: Vec<(String, Vec<String>)>,
    },
    /// `labels` of another length than the stacked columns, or than the
    /// columns of each entry of a list.
    LabelsLength {
        /// The labels.
        labels: u64,
        /// The stacked columns, or the columns of each entry.
        columns: u64,
        /// Whether `columns` is a list of entries.
        entries: bool,
    },
    /// An empty label, which the names column would hold as a level that
    /// prints as nothing and that a pivot refuses as a column's name.
    LabelEmpty {
        /// Its position in `labels`, from 0.
        at: u64,
    },
    /// A label that `labels` holds twice.
    LabelsRepeated {
        /// The label.
        label: String,
        /// Its second position in `labels`, from 0.
        at: u64,
    },
    /// `values_to` with a list of `columns`.
    ValuesToEntries,
    /// A name of a new column that is no column name.
    ColumnName {
        /// The argument that gives it: `names_to`, `values_to`, or
        /// `columns`, whose entries name the value columns.
        argument: String,
        /// The name.
        name: String,
    },
    /// Names that two columns of the result take.
    Names {
        /// The names, in the order of the result.
        names: Vec<String>,
    },
    /// Stacked columns, or the columns of an entry, of other kinds.
    Kinds {
        /// The entry, for a list.
        entry: Option<String>,
        /// Each kind and its columns, in the order of the first column of
        /// each.
        kinds: Vec<(ColumnKind, Vec<String>)>,
        /// The stacked columns that the table's type declares, of which no call
        /// states a type.
        declared: Vec<String>,
        /// The type of the first column of doubles, which a conversion of the
        /// columns of integers takes, or of the first column where none holds
        /// doubles.
        to: Box<FieldType>,
    },
    /// Stacked columns, or the columns of an entry, of other units.
    Units {
        /// The entry, for a list.
        entry: Option<String>,
        /// Each unit, `None` for none, and its columns, in the order of the
        /// first column of each.
        units: Vec<(Option<String>, Vec<String>)>,
        /// The stacked columns that the table's type declares, of which no call
        /// states a unit.
        declared: Vec<String>,
    },
    /// Stacked date-times, or the date-times of an entry, of other zones.
    Zones {
        /// The entry, for a list.
        entry: Option<String>,
        /// Each zone, `None` for the unset zone, and its columns, in the order
        /// of the first column of each.
        zones: Vec<(Option<String>, Vec<String>)>,
        /// Whether the type of a column admits missing cells.
        missing: bool,
        /// The stacked columns that the table's type declares.
        declared: Vec<String>,
    },
    /// Stacked factors, or the factors of an entry, of other levels: of a type
    /// that states its levels, or ordered.
    Levels {
        /// The entry, for a list.
        entry: Option<String>,
        /// The first column whose levels differ from those of the first
        /// column.
        column: String,
        /// The levels of `column`, in order.
        levels: Vec<String>,
        /// The type of the table marks `column` or the first column `sensitive`.
        sensitive: bool,
        /// Whether the factors are ordered.
        ordered: bool,
        /// The stacked columns, or the columns of the entry, in order, which a
        /// conversion to `type_factor_open()` takes.
        columns: Vec<String>,
        /// The type of the first column, which a conversion of the others
        /// takes where the factors are ordered.
        to: Box<FieldType>,
        /// Whether the table's type declares one of the stacked columns.
        declared: bool,
    },
    /// A result of more rows than a table holds.
    Rows {
        /// The rows of the long form.
        rows: u64,
    },
    /// A need of memory that the limit refuses, or an allocation that the
    /// allocator refused.
    Memory {
        /// The refusal of the memory, with the need by part.
        memory: MemoryRefusal,
        /// The rows of the long form.
        rows: u64,
        /// The rows of `x`.
        x_rows: u64,
    },
}

/// The stacked columns as a headline names them: `the stacked columns`, or
/// `the columns of the entry `sbp``.
fn columns_text(entry: &Option<String>, s: &dyn Syntax) -> String {
    match entry {
        None => "The stacked columns".to_string(),
        Some(e) => format!(
            "The columns of the entry {} of {}",
            s.name(e),
            s.name("columns")
        ),
    }
}

/// The names `names` as a message lists them
/// ([`crate::problem::listed_names`]).
fn names_text(names: &[String], s: &dyn Syntax) -> String {
    and_list(&crate::problem::listed_names(names, s))
}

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

/// The parts of the stacked columns, each with its columns: `` `a` and `b`: kg; `c`: no
/// unit ``.
fn parts_text<T>(
    parts: &[(T, Vec<String>)],
    what: impl Fn(&T) -> String,
    s: &dyn Syntax,
) -> String {
    parts
        .iter()
        .map(|(t, columns)| format!("{}: {}", names_text(columns, s), what(t)))
        .collect::<Vec<_>>()
        .join("; ")
}

/// The labels of a list of `columns` that the names of its columns suggest:
/// for each place, the end that the names of the entries' columns at that
/// place share, after its first `_` or `.`, where each is not empty and the
/// labels are distinct: `v1` for `sbp_v1` and `dbp_v1`.
fn labels_from(entries: &[(String, Vec<String>)]) -> Option<Vec<String>> {
    let k = entries.first()?.1.len();
    let mut out = Vec::with_capacity(k);
    for j in 0..k {
        let names: Vec<&str> = entries
            .iter()
            .map(|(_, c)| c.get(j).map(String::as_str))
            .collect::<Option<_>>()?;
        let first = names[0];
        // The longest end that every name shares, by characters.
        let mut end = first.len();
        for (b, _) in first.char_indices().rev() {
            if names.iter().all(|n| n.ends_with(&first[b..])) {
                end = b;
            } else {
                break;
            }
        }
        let shared = &first[end..];
        let label = shared.find(['_', '.']).map(|p| &shared[p + 1..])?;
        if label.is_empty() {
            return None;
        }
        out.push(label.to_string());
    }
    let distinct = out.iter().enumerate().all(|(i, l)| !out[..i].contains(l));
    distinct.then_some(out)
}

impl Refusal for UnpivotRefusal {
    fn code(&self) -> String {
        match self {
            UnpivotRefusal::ColumnsEmpty { .. } => "unpivot_columns_empty",
            UnpivotRefusal::ColumnUnknown { .. } => "unpivot_column_unknown",
            UnpivotRefusal::ColumnRepeated { .. } => "unpivot_column_repeated",
            UnpivotRefusal::ColumnUnread { .. } => "unpivot_column_unread",
            UnpivotRefusal::TableUnread { .. } => "unpivot_table_unread",
            UnpivotRefusal::ColumnType { .. } => "unpivot_column_type",
            UnpivotRefusal::EntryLengths { .. } => "unpivot_entry_lengths",
            UnpivotRefusal::LabelsRequired { .. } => "unpivot_labels_required",
            UnpivotRefusal::LabelsLength { .. } => "unpivot_labels_length",
            UnpivotRefusal::LabelEmpty { .. } => "unpivot_label_empty",
            UnpivotRefusal::LabelsRepeated { .. } => "unpivot_labels_repeated",
            UnpivotRefusal::ValuesToEntries => "unpivot_values_to_entries",
            UnpivotRefusal::ColumnName { .. } => "unpivot_column_name",
            UnpivotRefusal::Names { .. } => "unpivot_names",
            UnpivotRefusal::Kinds { .. } => "unpivot_kinds",
            UnpivotRefusal::Units { .. } => "unpivot_units",
            UnpivotRefusal::Zones { .. } => "unpivot_zones",
            UnpivotRefusal::Levels { .. } => "unpivot_levels",
            UnpivotRefusal::Rows { .. } => "unpivot_rows",
            UnpivotRefusal::Memory { .. } => refusal_of("R8::unpivot").0,
        }
        .to_string()
    }

    fn kind(&self) -> PairKind {
        match self {
            UnpivotRefusal::ColumnUnread { .. }
            | UnpivotRefusal::TableUnread { .. }
            | UnpivotRefusal::Rows { .. }
            | UnpivotRefusal::Memory { .. } => PairKind::Value,
            _ => PairKind::Argument,
        }
    }

    fn headline(&self, s: &dyn Syntax) -> String {
        match self {
            UnpivotRefusal::ColumnsEmpty { entry: None } => {
                format!("{} names no column.", s.name("columns"))
            }
            UnpivotRefusal::ColumnsEmpty { entry: Some(e) } => format!(
                "The entry {} of {} names no column.",
                s.name(e),
                s.name("columns")
            ),
            UnpivotRefusal::ColumnUnknown { name, .. } => format!(
                "{} names {}, which is not a column of {}.",
                s.name("columns"),
                s.name(name),
                s.name("x")
            ),
            UnpivotRefusal::ColumnRepeated {
                name,
                entries: None,
            } => format!("{} names {} twice.", s.name("columns"), s.name(name)),
            UnpivotRefusal::ColumnRepeated {
                name,
                entries: Some((a, b)),
            } if a == b => format!(
                "The entry {} of {} names {} twice.",
                s.name(a),
                s.name("columns"),
                s.name(name)
            ),
            UnpivotRefusal::ColumnRepeated {
                name,
                entries: Some((a, b)),
            } => format!(
                "The entries {} and {} of {} each name {}.",
                s.name(a),
                s.name(b),
                s.name("columns"),
                s.name(name)
            ),
            UnpivotRefusal::ColumnUnread { name, .. } => format!(
                "The cells of column {} of {} do not read.",
                s.name(name),
                s.name("x")
            ),
            UnpivotRefusal::TableUnread { .. } => {
                format!("{} does not read as a table.", s.name("x"))
            }
            UnpivotRefusal::ColumnType { name, ty } => format!(
                "Column {} of {} is of `{}`, a type whose cells an unpivot does not stack.",
                s.name(name),
                s.name("x"),
                notation(ty, s)
            ),
            UnpivotRefusal::EntryLengths { .. } => format!(
                "The entries of {} name different numbers of columns.",
                s.name("columns")
            ),
            UnpivotRefusal::LabelsRequired { .. } => format!(
                "{} must be given where {} names its value columns.",
                s.name("labels"),
                s.name("columns")
            ),
            UnpivotRefusal::LabelsLength {
                labels,
                columns,
                entries,
            } => format!(
                "{} holds {}, and {}{} names {}.",
                s.name("labels"),
                pluralize(*labels, "label", "labels"),
                if *entries { "each entry of " } else { "" },
                s.name("columns"),
                pluralize(*columns, "column", "columns")
            ),
            UnpivotRefusal::LabelEmpty { .. } => {
                format!("{} holds an empty label.", s.name("labels"))
            }
            UnpivotRefusal::LabelsRepeated { label, .. } => format!(
                "{} holds {} twice.",
                s.name("labels"),
                s.lit(&Lit::Str(label.clone()))
            ),
            UnpivotRefusal::ValuesToEntries => format!(
                "{} is given with a list of {}, whose entries name the value columns.",
                s.name("values_to"),
                s.name("columns")
            ),
            UnpivotRefusal::ColumnName { argument, name } => format!(
                "{} gives a new column the name {}: a name is not empty, does not begin with `$`, and holds no control character.",
                if argument == "columns" {
                    format!("An entry of {}", s.name("columns"))
                } else {
                    s.name(argument)
                },
                s.lit(&Lit::Str(name.clone()))
            ),
            UnpivotRefusal::Names { names } => match names.as_slice() {
                [one] => format!("The result holds two columns named {}.", s.name(one)),
                _ => format!(
                    "The result holds two columns of each of the names {}.",
                    names_text(names, s)
                ),
            },
            UnpivotRefusal::Kinds { entry, kinds, .. } => format!(
                "{} are of {} kinds.",
                columns_text(entry, s),
                group_digits(kinds.len() as u64)
            ),
            UnpivotRefusal::Units { entry, units, .. } => format!(
                "{} are of {} units.",
                columns_text(entry, s),
                group_digits(units.len() as u64)
            ),
            UnpivotRefusal::Zones { entry, zones, .. } => format!(
                "{} are date-times of {} zones.",
                columns_text(entry, s),
                group_digits(zones.len() as u64)
            ),
            UnpivotRefusal::Levels {
                column,
                ordered,
                columns,
                ..
            } => format!(
                "Column {} is {} of other levels than column {}.",
                s.name(column),
                if *ordered {
                    "an ordered factor"
                } else {
                    "a factor"
                },
                s.name(&columns[0])
            ),
            UnpivotRefusal::Rows { rows } => format!(
                "The unpivot must give at most {} rows, not {}.",
                group_digits(MAX_ROWS),
                group_digits(*rows)
            ),
            UnpivotRefusal::Memory { memory, .. } => {
                memory.headline("The unpivot", Some("R8::unpivot"), s)
            }
        }
    }

    fn expected(&self, s: &dyn Syntax) -> String {
        match self {
            UnpivotRefusal::ColumnsEmpty { .. } if !s.has("R8::each") => {
                "the names of the columns to stack".to_string()
            }
            UnpivotRefusal::ColumnsEmpty { .. } => format!(
                "the names of the columns to stack, or an {} that selects them",
                s.call(&call("R8::each", &[]))
            ),
            UnpivotRefusal::ColumnUnknown { .. } => {
                format!("the name of a column of {}", s.name("x"))
            }
            UnpivotRefusal::ColumnRepeated { .. } => "each column once".to_string(),
            UnpivotRefusal::ColumnUnread { .. } => "a column whose cells read".to_string(),
            UnpivotRefusal::TableUnread { .. } => "an R8 table".to_string(),
            UnpivotRefusal::ColumnType { .. } => {
                "columns of logicals, numbers, strings, a factor, dates, date-times, or civil date-times"
                    .to_string()
            }
            UnpivotRefusal::EntryLengths { .. } => {
                "entries of one length: the stacked columns of one label at one place in each"
                    .to_string()
            }
            UnpivotRefusal::LabelsRequired { entries } => {
                let example = labels_from(entries)
                    .map(|l| format!(", such as {}", s.call(&CallExpr::from(l))));
                format!(
                    "one label for each position in the list's entries{}",
                    example.unwrap_or_default()
                )
            }
            UnpivotRefusal::LabelsLength {
                columns, entries, ..
            } => format!(
                "{}, one for each {}",
                pluralize(*columns, "label", "labels"),
                if *entries {
                    "column of an entry"
                } else {
                    "stacked column"
                }
            ),
            UnpivotRefusal::LabelEmpty { .. } => "labels of one character or more".to_string(),
            UnpivotRefusal::LabelsRepeated { .. } => "distinct labels".to_string(),
            UnpivotRefusal::ValuesToEntries => format!(
                "no {}: each entry of {} names its value column",
                s.name("values_to"),
                s.name("columns")
            ),
            UnpivotRefusal::ColumnName { .. } => {
                "a name that is not empty, does not begin with `$`, and holds no control character"
                    .to_string()
            }
            UnpivotRefusal::Names { .. } => format!(
                "new columns, named by {}, {}, or the entries of {}, whose names no other column of the result holds",
                s.name("names_to"),
                s.name("values_to"),
                s.name("columns")
            ),
            UnpivotRefusal::Kinds { .. } => "stacked columns of one kind".to_string(),
            UnpivotRefusal::Units { .. } => "stacked columns of one unit".to_string(),
            UnpivotRefusal::Zones { .. } => "stacked date-times of one zone".to_string(),
            UnpivotRefusal::Levels { ordered, .. } => {
                if *ordered {
                    "ordered factors of the same levels in the same order".to_string()
                } else {
                    format!(
                        "factors of the same levels in the same order, or factors of {}, whose levels an unpivot combines",
                        s.call(&call("R8::factor_open", &[]))
                    )
                }
            }
            UnpivotRefusal::Rows { .. } => format!("at most {} rows", group_digits(MAX_ROWS)),
            UnpivotRefusal::Memory { memory, .. } => memory.expected(s),
        }
    }

    fn received(&self, s: &dyn Syntax) -> Received {
        let text = |t: String| Received {
            text: Some(t),
            ..Received::of(Object::Other)
        };
        let syntax = crate::problem::Neutral;
        match self {
            UnpivotRefusal::ColumnsEmpty { .. } => Received {
                length: Some(0),
                ..Received::of(Object::Text)
            },
            UnpivotRefusal::ColumnUnknown { name, .. }
            | UnpivotRefusal::ColumnRepeated { name, .. } => text(name.clone()),
            UnpivotRefusal::ColumnUnread { why, .. } | UnpivotRefusal::TableUnread { why } => {
                text(why.text(s))
            }
            UnpivotRefusal::ColumnType { ty, .. } => text(notation(ty, s)),
            UnpivotRefusal::EntryLengths { entries } => text(
                entries
                    .iter()
                    .map(|(e, n)| {
                        format!("{}: {}", syntax.name(e), pluralize(*n, "column", "columns"))
                    })
                    .collect::<Vec<_>>()
                    .join("; "),
            ),
            UnpivotRefusal::LabelsRequired { .. } => text(format!("no {}", syntax.name("labels"))),
            UnpivotRefusal::LabelsLength { labels, .. } => Received {
                length: Some(*labels),
                ..Received::of(Object::Text)
            },
            UnpivotRefusal::LabelEmpty { at } => {
                Received::element(Object::Text, String::new(), *at)
            }
            UnpivotRefusal::LabelsRepeated { label, at } => {
                Received::element(Object::Text, label.clone(), *at)
            }
            UnpivotRefusal::ValuesToEntries => text(syntax.name("values_to")),
            UnpivotRefusal::ColumnName { name, .. } => text(syntax.lit(&Lit::Str(name.clone()))),
            UnpivotRefusal::Names { names } => text(names_text(names, &syntax)),
            UnpivotRefusal::Kinds { kinds, .. } => {
                text(parts_text(kinds, |k| kind_text(*k).to_string(), &syntax))
            }
            UnpivotRefusal::Units { units, .. } => text(parts_text(
                units,
                |u| match u {
                    Some(u) => syntax.lit(&Lit::Str(u.clone())),
                    None => "no unit".to_string(),
                },
                &syntax,
            )),
            UnpivotRefusal::Zones { zones, .. } => text(parts_text(
                zones,
                |z| match z {
                    Some(z) => syntax.lit(&Lit::Str(z.clone())),
                    None => "the unset zone".to_string(),
                },
                &syntax,
            )),
            UnpivotRefusal::Levels {
                levels, sensitive, ..
            } => text(column_levels(levels, *sensitive || hides_content(s))),
            UnpivotRefusal::Rows { rows } => text(format!("{} rows", group_digits(*rows))),
            UnpivotRefusal::Memory {
                memory,
                rows,
                x_rows,
            } => text(format!(
                "{}; {} of the long form from the {} of {}",
                memory.need_text(),
                pluralize(*rows, "row", "rows"),
                pluralize(*x_rows, "row", "rows"),
                s.name("x")
            )),
        }
    }

    fn detail(&self, s: &dyn Syntax) -> Option<String> {
        let UnpivotRefusal::Memory {
            memory,
            rows,
            x_rows,
        } = self
        else {
            return None;
        };
        memory.detail(|| result_rows_text(*rows, *x_rows, s))
    }

    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        // A conversion of the columns `columns` of `x` to the type `t`, where
        // its call holds at most `SUGGESTED` values (`call::suggested()`), and
        // in words where it holds more; with the argument `flag`, such as
        // `convert_zones`, as `TRUE`. Where the table's type declares one of them,
        // a host without ravens converts the table to a class.
        let convert = |columns: &[String], t: &FieldType, flag: Option<&str>, gloss: String| {
            let is_declared = match self {
                UnpivotRefusal::Kinds { declared, .. } | UnpivotRefusal::Zones { declared, .. } => {
                    columns.iter().any(|c| declared.contains(c))
                }
                UnpivotRefusal::Levels { declared, .. } => *declared,
                _ => false,
            };
            if !s.has("R8::to_raven") && is_declared {
                let is_factor = matches!(ColumnKind::of(t), Some(ColumnKind::Factor { .. }));
                let t = type_text(&t.split_missing().0, s);
                let what = format!("{} the type `{t}`", names_text(columns, s));
                return (!is_factor).then(|| one_class(&what, &s.name("x"), flag, s));
            }
            retyped(columns, t, flag, s).map(|c| {
                let function = match &c {
                    CallExpr::Call { function, .. } => function.clone(),
                    _ => String::new(),
                };
                let flags: Vec<_> = flag.map(|f| (f, true.into())).into_iter().collect();
                match crate::diagnostic::call::suggested(c) {
                    Some(c) => Suggestion::call(c, gloss),
                    None => Suggestion::words(format!(
                        "convert {} {} of {} to {} with {}",
                        if columns.len() == 1 {
                            "the column"
                        } else {
                            "the columns"
                        },
                        names_text(columns, s),
                        s.name("x"),
                        crate::ir::notation::notation(t, s),
                        s.call(&call(&function, &flags))
                    )),
                }
            })
        };
        match self {
            UnpivotRefusal::ColumnUnknown {
                name,
                nearest: Some(n),
                ..
            } => vec![Suggestion::words(format!(
                "use the column {} of {}, {}",
                s.name(n),
                s.name("x"),
                crate::name::nearest_clause(name, n)
            ))],
            UnpivotRefusal::LabelsRequired { entries } => {
                vec![Suggestion::words(match labels_from(entries) {
                    Some(labels) => format!(
                        "add {} to the call: the endings that the columns' names share",
                        crate::diagnostic::messages::named_argument(
                            s,
                            "labels",
                            &CallExpr::from(labels)
                        )
                    ),
                    None => format!(
                        "add {} to the call, one for each position, which the names column of the result holds",
                        s.name("labels")
                    ),
                })]
            }
            UnpivotRefusal::LabelEmpty { .. } => vec![Suggestion::words(
                "give each stacked column a label of one character or more",
            )],
            UnpivotRefusal::ValuesToEntries => vec![Suggestion::words(format!(
                "leave out {}: the names of the entries of {} name the value columns",
                s.name("values_to"),
                s.name("columns")
            ))],
            UnpivotRefusal::Names { .. } => vec![Suggestion::words(format!(
                "give the names column, by {}, and the value columns, by {} or the entries of {}, names that no column outside {} holds",
                s.name("names_to"),
                s.name("values_to"),
                s.name("columns"),
                s.name("columns")
            ))],
            // Of integers and doubles, the conversion of the integers to the
            // doubles' type, whatever the order of the columns: a conversion
            // of doubles to integers refuses every fraction.
            UnpivotRefusal::Kinds { kinds, to, .. }
                if kinds
                    .iter()
                    .all(|(k, _)| matches!(k, ColumnKind::Integer | ColumnKind::Double)) =>
            {
                let of = |kind: ColumnKind| -> Vec<String> {
                    kinds
                        .iter()
                        .filter(|(k, _)| *k == kind)
                        .flat_map(|(_, c)| c.clone())
                        .collect()
                };
                let doubles = of(ColumnKind::Double);
                convert(
                    &of(ColumnKind::Integer),
                    to,
                    None,
                    format!(
                        "converts the columns of integers to the type of {}, refusing a value that the type does not admit",
                        names_text(&doubles[..1], s)
                    ),
                )
                .into_iter()
                .collect()
            }
            UnpivotRefusal::Kinds { entry, .. } => vec![Suggestion::words(format!(
                "name in {}{} columns of one kind, and leave out of {} a column that every row of the result keeps",
                if entry.is_some() { "each entry of " } else { "" },
                s.name("columns"),
                s.name("columns")
            ))],
            UnpivotRefusal::Units {
                units, declared, ..
            } => {
                // The columns without a unit, where the others share one.
                let stated: Vec<&String> = units.iter().filter_map(|(u, _)| u.as_ref()).collect();
                let bare: Vec<String> = units
                    .iter()
                    .filter(|(u, _)| u.is_none())
                    .flat_map(|(_, c)| c.clone())
                    .collect();
                match stated.as_slice() {
                    [unit] => {
                        // No call states the unit of a column that a type declares.
                        let mut x = reference("x");
                        if bare.iter().any(|c| declared.contains(c)) {
                            if !s.has("R8::to_raven") {
                                let what = format!(
                                    "{} the unit {}, where their cells are in it",
                                    names_text(&bare, s),
                                    s.lit(&Lit::Str((*unit).clone()))
                                );
                                return vec![one_class(&what, &s.name("x"), None, s)];
                            }
                            x = call("R8::to_raven", &[("x", x)]);
                        }
                        let units =
                            CallExpr::record(bare.iter().map(|c| (c.clone(), CallExpr::from(*unit))));
                        vec![Suggestion::call(
                            call(
                                "R8::set",
                                &[
                                    ("x", x),
                                    ("unit", units),
                                ],
                            ),
                            format!(
                                "states the unit {} of the columns without one, where their cells are in it",
                                s.lit(&Lit::Str((*unit).clone()))
                            ),
                        )]
                    }
                    _ => vec![Suggestion::words(
                        "convert the cells of each column to one unit, and state that unit for each column"
                            .to_string(),
                    )],
                }
            }
            UnpivotRefusal::Zones { zones, missing, .. } => {
                let first = zones.first().and_then(|(z, _)| z.clone());
                let others: Vec<String> =
                    (zones.iter().skip(1)).flat_map(|(_, c)| c.clone()).collect();
                let gloss = format!(
                    "gives the instants of {} {} of the first column",
                    if others.len() == 1 {
                        "the other column"
                    } else {
                        "the other columns"
                    },
                    match &first {
                        Some(z) => format!("the zone {}", s.lit(&Lit::Str(z.clone()))),
                        None => "the unset zone".to_string(),
                    }
                );
                let mut ty = FieldType::Posixct {
                    zone: first.map(Into::into),
                    round_to_microsecond: false,
                };
                if *missing {
                    ty = FieldType::Option { inner: Box::new(ty) };
                }
                convert(&others, &ty, Some("convert_zones"), gloss).into_iter().collect()
            }
            UnpivotRefusal::Levels {
                ordered: false,
                columns,
                ..
            } => convert(
                columns,
                &FieldType::FactorOpen {
                    ordered: false,
                    missing: false,
                },
                None,
                "gives the factors the open type, whose levels an unpivot combines in the order of the columns".to_string(),
            )
            .into_iter()
            .collect(),
            UnpivotRefusal::Levels { sensitive, .. } if *sensitive || hides_content(s) => {
                Vec::new()
            }
            UnpivotRefusal::Levels {
                ordered: true,
                columns,
                levels,
                to,
                ..
            } => {
                // No call decides the order of levels that the first column lacks.
                let sorted = |all: &mut Vec<&str>| all.sort_unstable();
                let mut found: Vec<&str> = levels.iter().map(String::as_str).collect();
                let first = to.factor_parts().and_then(|(l, _)| l);
                let mut first: Vec<&str> = first.unwrap_or_default().iter().map(|l| &**l).collect();
                sorted(&mut found);
                sorted(&mut first);
                if found != first {
                    return Vec::new();
                }
                let others: Vec<String> = columns.iter().skip(1).cloned().collect();
                convert(
                    &others,
                    to,
                    Some("reorder_levels"),
                    format!(
                        "gives the other factors the order of the levels of {}",
                        s.name(&columns[0])
                    ),
                )
                .into_iter()
                .collect()
            }
            UnpivotRefusal::Rows { .. } => vec![Suggestion::words(format!(
                "keep fewer rows of {} with {} before the unpivot, or stack fewer columns",
                s.name("x"),
                s.call(&call("R8::filter", &[]))
            ))],
            UnpivotRefusal::Memory { memory, .. } => {
                let mut out = vec![Suggestion::words(format!(
                    "keep fewer rows of {} with {} before the unpivot, or stack fewer columns",
                    s.name("x"),
                    s.call(&call("R8::filter", &[]))
                ))];
                out.extend(memory.suggestion(s));
                out
            }
            _ => Vec::new(),
        }
    }
    fn argument(&self) -> Option<&str> {
        match self {
            UnpivotRefusal::ColumnName { argument, .. } => Some(argument),
            UnpivotRefusal::ColumnUnknown { .. }
            | UnpivotRefusal::ColumnRepeated { .. }
            | UnpivotRefusal::ColumnType { .. }
            | UnpivotRefusal::EntryLengths { .. } => Some("columns"),
            UnpivotRefusal::LabelsRequired { .. }
            | UnpivotRefusal::LabelsLength { .. }
            | UnpivotRefusal::LabelEmpty { .. }
            | UnpivotRefusal::LabelsRepeated { .. } => Some("labels"),
            UnpivotRefusal::ValuesToEntries => Some("values_to"),
            _ => None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::Diagnostic;
    use crate::problem::Neutral;

    fn integer() -> Box<FieldType> {
        Box::new(FieldType::Integer(Default::default()))
    }

    #[test]
    fn each_refusal_has_a_code_of_the_catalog() {
        let all = [
            UnpivotRefusal::ColumnsEmpty { entry: None },
            UnpivotRefusal::ColumnsEmpty {
                entry: Some("sbp".into()),
            },
            UnpivotRefusal::ColumnUnknown {
                name: "sbp_v4".into(),
                nearest: Some("sbp_v1".into()),
            },
            UnpivotRefusal::ColumnRepeated {
                name: "a".into(),
                entries: None,
            },
            UnpivotRefusal::ColumnRepeated {
                name: "a".into(),
                entries: Some(("p".into(), "q".into())),
            },
            UnpivotRefusal::ColumnUnread {
                name: "a".into(),
                why: TableNotRead::RepeatedName("id".into()),
            },
            UnpivotRefusal::TableUnread {
                why: TableNotRead::RepeatedName("id".into()),
            },
            UnpivotRefusal::ColumnType {
                name: "a".into(),
                ty: Box::new(FieldType::SemiStructured),
            },
            UnpivotRefusal::EntryLengths {
                entries: vec![("sbp".into(), 3), ("dbp".into(), 2)],
            },
            UnpivotRefusal::LabelsRequired {
                entries: vec![
                    ("sbp".into(), vec!["sbp_v1".into(), "sbp_v2".into()]),
                    ("dbp".into(), vec!["dbp_v1".into(), "dbp_v2".into()]),
                ],
            },
            UnpivotRefusal::LabelsLength {
                labels: 2,
                columns: 3,
                entries: true,
            },
            UnpivotRefusal::LabelsRepeated {
                label: "v1".into(),
                at: 1,
            },
            UnpivotRefusal::ValuesToEntries,
            UnpivotRefusal::ColumnName {
                argument: "names_to".into(),
                name: String::new(),
            },
            UnpivotRefusal::ColumnName {
                argument: "columns".into(),
                name: "$x".into(),
            },
            UnpivotRefusal::Names {
                names: vec!["id".into()],
            },
            UnpivotRefusal::Kinds {
                entry: None,
                declared: Vec::new(),
                kinds: vec![
                    (ColumnKind::Integer, vec!["a".into()]),
                    (ColumnKind::Double, vec!["b".into()]),
                ],
                to: integer(),
            },
            UnpivotRefusal::Units {
                entry: None,
                declared: Vec::new(),
                units: vec![
                    (Some("kg".into()), vec!["a".into()]),
                    (None, vec!["b".into()]),
                ],
            },
            UnpivotRefusal::Zones {
                entry: Some("t".into()),
                declared: Vec::new(),
                zones: vec![
                    (Some("UTC".into()), vec!["a".into()]),
                    (None, vec!["b".into()]),
                ],
                missing: true,
            },
            UnpivotRefusal::Levels {
                entry: None,
                declared: false,
                column: "b".into(),
                levels: vec!["x".into(), "y".into()],
                sensitive: false,
                ordered: false,
                columns: vec!["a".into(), "b".into()],
                to: integer(),
            },
            UnpivotRefusal::Rows {
                rows: 3_000_000_000,
            },
            UnpivotRefusal::Memory {
                memory: MemoryRefusal::AddressSpace {
                    need: crate::memory::Need::default().part("the value columns", u64::MAX),
                },
                rows: 3_000_000,
                x_rows: 1_000_000,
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
    fn labels_read_from_the_shared_ends_of_the_names_where_each_place_has_one() {
        let e = |a: &[&str], b: &[&str]| {
            vec![
                ("sbp".to_string(), a.iter().map(|s| s.to_string()).collect()),
                ("dbp".to_string(), b.iter().map(|s| s.to_string()).collect()),
            ]
        };
        assert_eq!(
            labels_from(&e(&["sbp_v1", "sbp_v2"], &["dbp_v1", "dbp_v2"])),
            Some(vec!["v1".to_string(), "v2".to_string()])
        );
        assert_eq!(
            labels_from(&e(
                &["sbp.visit_1", "sbp.visit_2"],
                &["dbp.visit_1", "dbp.visit_2"]
            )),
            Some(vec!["visit_1".to_string(), "visit_2".to_string()])
        );
        // No separator in the shared end, and labels that repeat.
        assert_eq!(labels_from(&e(&["sbp1", "sbp2"], &["dbp1", "dbp2"])), None);
        assert_eq!(labels_from(&e(&["a_x", "b_x"], &["c_x", "d_x"])), None);
    }

    #[test]
    fn a_refusal_of_other_kinds_names_the_columns_of_each_and_the_conversion() {
        let r = UnpivotRefusal::Kinds {
            entry: Some("sbp".into()),
            declared: Vec::new(),
            kinds: vec![
                (ColumnKind::Double, vec!["sbp_v1".into(), "sbp_v3".into()]),
                (ColumnKind::Integer, vec!["sbp_v2".into()]),
            ],
            to: Box::new(FieldType::Double(Default::default())),
        };
        let d = Diagnostic::refusal(&r, &Neutral);
        assert_eq!(d.code, "unpivot_kinds");
        assert_eq!(
            d.headline,
            "The columns of the entry `sbp` of `columns` are of 2 kinds."
        );
        assert_eq!(
            d.received.and_then(|r| r.text).as_deref(),
            Some("`sbp_v1` and `sbp_v3`: a column of doubles; `sbp_v2`: a column of integers")
        );
        let said = d.suggestions[0].text(&Neutral);
        assert!(
            said.contains("to_raven") && said.contains("sbp_v2"),
            "{said}"
        );
        // Integers first: the integers convert to the doubles' type, which
        // holds for every integer.
        let r = UnpivotRefusal::Kinds {
            entry: None,
            declared: Vec::new(),
            kinds: vec![
                (ColumnKind::Integer, vec!["a".into()]),
                (ColumnKind::Double, vec!["b".into()]),
            ],
            to: Box::new(FieldType::Double(Default::default())),
        };
        let d = Diagnostic::refusal(&r, &Neutral);
        assert_eq!(
            d.suggestions[0].text(&Neutral),
            "to_raven(x, types = {a: double()}) converts the columns of integers to the type of `b`, refusing a value that the type does not admit"
        );
        // A factor among doubles: no conversion holds for its labels.
        let r = UnpivotRefusal::Kinds {
            entry: None,
            declared: Vec::new(),
            kinds: vec![
                (ColumnKind::Double, vec!["sbp".into(), "dbp".into()]),
                (ColumnKind::Factor { ordered: false }, vec!["sex".into()]),
            ],
            to: Box::new(FieldType::Double(Default::default())),
        };
        let d = Diagnostic::refusal(&r, &Neutral);
        assert_eq!(d.suggestions.len(), 1);
        let said = d.suggestions[0].text(&Neutral);
        assert!(!said.contains("to_raven"), "{said}");
        assert_eq!(
            said,
            "name in `columns` columns of one kind, and leave out of `columns` a column that every row of the result keeps"
        );
        // The columns of an entry of a list: the entry of `columns`.
        let r = UnpivotRefusal::Kinds {
            entry: Some("sbp".into()),
            declared: Vec::new(),
            kinds: vec![
                (ColumnKind::Double, vec!["sbp".into(), "dbp".into()]),
                (ColumnKind::Factor { ordered: false }, vec!["sex".into()]),
            ],
            to: Box::new(FieldType::Double(Default::default())),
        };
        assert_eq!(
            Diagnostic::refusal(&r, &Neutral).suggestions[0].text(&Neutral),
            "name in each entry of `columns` columns of one kind, and leave out of `columns` a column that every row of the result keeps"
        );
        // `labels` of another length: the stacked columns, or each entry.
        for (entries, headline, expected) in [
            (
                false,
                "`labels` holds 2 labels, and `columns` names 3 columns.",
                "3 labels, one for each stacked column",
            ),
            (
                true,
                "`labels` holds 2 labels, and each entry of `columns` names 3 columns.",
                "3 labels, one for each column of an entry",
            ),
        ] {
            let r = UnpivotRefusal::LabelsLength {
                labels: 2,
                columns: 3,
                entries,
            };
            let d = Diagnostic::refusal(&r, &Neutral);
            assert_eq!(d.headline, headline);
            assert_eq!(d.expected.as_deref(), Some(expected));
        }
    }

    #[test]
    fn the_levels_are_written_as_the_host_writes_a_string() {
        let r = UnpivotRefusal::Levels {
            entry: None,
            declared: false,
            column: "r2".into(),
            levels: vec!["a\"b".into(), "c\\d".into()],
            sensitive: false,
            ordered: false,
            columns: vec!["r1".into(), "r2".into()],
            to: integer(),
        };
        let d = Diagnostic::refusal(&r, &crate::problem::RSyntax);
        assert_eq!(
            d.received.and_then(|r| r.text).as_deref(),
            Some(r#"the levels "a\"b" and "c\\d""#)
        );
    }

    /// The conversion of the other factors is a call where it holds at most
    /// `SUGGESTED` values and words where it holds more, which named no
    /// suggestion.
    #[test]
    fn a_conversion_past_the_bound_is_in_words() {
        let factor = |n: usize| FieldType::Factor {
            levels: (1..=n).map(|i| format!("L{i}").into()).collect(),
            ordered: true,
            missing: false,
        };
        let texts = |n: usize| -> Vec<String> {
            UnpivotRefusal::Levels {
                entry: None,
                declared: false,
                column: "b".into(),
                levels: (1..=n).rev().map(|i| format!("L{i}")).collect(),
                sensitive: false,
                ordered: true,
                columns: vec!["a".into(), "b".into()],
                to: Box::new(factor(n)),
            }
            .suggestions(&crate::problem::RSyntax)
            .iter()
            .map(|x| x.text(&crate::problem::RSyntax))
            .collect()
        };
        assert!(
            texts(3)[0].starts_with("r8to_raven(x, types = list(b = type_factor("),
            "{:?}",
            texts(3)
        );
        assert_eq!(
            texts(60),
            [format!(
                "convert the column `b` of `x` to {} with r8to_raven(reorder_levels = TRUE)",
                crate::ir::notation::notation(&factor(60), &crate::problem::RSyntax)
            )]
        );
    }
}
