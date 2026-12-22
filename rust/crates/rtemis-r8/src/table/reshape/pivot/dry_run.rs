//! The dry run of a pivot, `r8dry_run(r8pivot(...))` in R: the description of
//! the result that [`super::pivot()`] would give, from the same checks, which
//! read the id columns and the names column, without a cell of a new column.
//!
//! The description holds each column of `x`, with what the pivot does to it
//! and its types in `x` and in the result, then the new columns; the rows of
//! `x` and of the result; the names; the cells of the new columns' rows and
//! names and those that no row gives; and the rules of `x`, each with whether
//! the result keeps it.
//!
//! spec: R8/reshape#the-dry-run

use super::{Checked, Source};
use crate::access::{Access, typed_columns};
use crate::ir::notation::column_notation;
use crate::ir::{FieldType, TableDef};
use crate::metadata::ColumnKind;

/// What a pivot does to a column.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Change {
    /// An id column, which the result holds once for each group.
    Kept,
    /// The names column, whose values name the new columns.
    Names,
    /// A value column, whose cells the new columns hold.
    Spread,
    /// A column that the aggregates read, outside the id columns.
    Read,
    /// A column that the result leaves.
    Dropped,
    /// A new column.
    Added,
}

impl Change {
    /// The change's name, as `R8::ChangedColumns` writes it: `"kept"`,
    /// `"names"`, `"spread"`, `"read"`, `"dropped"`, or `"added"`.
    pub fn name(self) -> &'static str {
        match self {
            Change::Kept => "kept",
            Change::Names => "names",
            Change::Spread => "spread",
            Change::Read => "read",
            Change::Dropped => "dropped",
            Change::Added => "added",
        }
    }
}

/// A column of `x` or of the result, and what the pivot does to it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ChangedColumn {
    /// The column's name in `x`, `None` for a new column.
    pub column: Option<String>,
    /// Its name in the result, `None` for a column that the result lacks.
    pub to: Option<String>,
    /// What the pivot does to it.
    pub change: Change,
    /// Its type in `x`, as [`column_notation()`] writes it, with the number of
    /// the levels of a factor that the type of `x` marks `sensitive`; `None` for
    /// a new column.
    pub ty: Option<String>,
    /// Its type in the result; `None` for a column that the result lacks.
    pub ty_to: Option<String>,
}

/// A rule of `x` and whether the result keeps it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct KeptRule {
    /// Its position among the rules of `x`, from 0.
    pub position: usize,
    /// Its ID, `None` for a rule without one.
    pub id: Option<String>,
    /// Whether the result keeps it: it reads the id columns alone.
    pub kept: bool,
}

/// The description of a pivot's result, which [`super::dry_run()`] gives.
#[derive(Debug, Clone, PartialEq)]
pub struct PivotChanges {
    /// The rows of `x`.
    pub rows: u64,
    /// The rows of the result.
    pub rows_after: u64,
    /// Each column of `x`, in order, then the new columns.
    pub columns: Vec<ChangedColumn>,
    /// The names, in order.
    pub names: Vec<String>,
    /// The cells of the result's rows and names: rows times names.
    pub cells: u64,
    /// The cells that no row gives.
    pub cells_absent: u64,
    /// Whether the call took the id columns by default.
    pub by_default: bool,
    /// Each rule of `x`, in order.
    pub rules: Vec<KeptRule>,
}

/// The type `t` of a column of the result as the description writes it, the
/// default of its kind `kind` where `None`, whose levels are withheld where
/// `sensitive`.
fn shown(
    t: &Option<FieldType>,
    kind: Option<ColumnKind>,
    sensitive: bool,
    s: &dyn crate::problem::Syntax,
) -> Option<String> {
    t.clone()
        .or_else(|| kind.and_then(ColumnKind::default_type))
        .as_ref()
        .map(|t| column_notation(t, sensitive, s))
}

/// The description of the result of the checked pivot `c` of `x`.
/// spec: R8/reshape#the-dry-run
pub(super) fn describe<'a, A: Access<'a>>(
    c: &Checked<'a, A>,
    x: A,
    x_def: &TableDef,
    s: &dyn crate::problem::Syntax,
) -> PivotChanges {
    let p = &c.pivoted;
    let x_types: Vec<(String, FieldType, bool)> = typed_columns(&x_def.columns, x_def.open, x)
        .into_iter()
        .map(|t| (t.name.into_owned(), t.ty, t.sensitive))
        .collect();
    let names_from = &c.cols.keys[0].name;
    let values: Vec<&str> = c.cols.keys[1..].iter().map(|k| k.name.as_str()).collect();
    let mut columns: Vec<ChangedColumn> = x_types
        .iter()
        .map(|(name, ty, sensitive)| {
            let at_by = c.by.iter().position(|b| b == name);
            let change = if at_by.is_some() {
                Change::Kept
            } else if name == names_from {
                Change::Names
            } else if values.contains(&name.as_str()) {
                Change::Spread
            } else if c.reads.contains(name) {
                Change::Read
            } else {
                Change::Dropped
            };
            ChangedColumn {
                column: Some(name.clone()),
                to: at_by.map(|_| name.clone()),
                change,
                ty: Some(column_notation(ty, *sensitive, s)),
                ty_to: at_by.and_then(|k| shown(&c.types[k], ColumnKind::of(ty), *sensitive, s)),
            }
        })
        .collect();
    for (k, col) in p.columns.iter().enumerate() {
        if matches!(col.source, Source::By(_)) {
            continue;
        }
        // An entry of aggregates reads any column.
        let (kind, sensitive) = match col.source {
            Source::Value { column, .. } => x_types
                .get(column)
                .map_or((None, false), |(_, t, marked)| (ColumnKind::of(t), *marked)),
            _ => (
                c.types[k].as_ref().and_then(ColumnKind::of),
                p.types.sensitive,
            ),
        };
        columns.push(ChangedColumn {
            column: None,
            to: Some(col.name.clone()),
            change: Change::Added,
            ty: None,
            ty_to: shown(&c.types[k], kind, sensitive, s),
        });
    }
    let dropped: Vec<usize> = p.rules.rules.iter().map(|r| r.position).collect();
    PivotChanges {
        rows: p.x_rows as u64,
        rows_after: p.rows as u64,
        columns,
        names: p.names.clone(),
        cells: (p.rows as u64).saturating_mul(p.names.len() as u64),
        cells_absent: p.cells_absent,
        by_default: p.by_default.is_some(),
        rules: c
            .rule_ids
            .iter()
            .enumerate()
            .map(|(i, id)| KeptRule {
                position: i,
                id: id.clone(),
                kept: !dropped.contains(&i),
            })
            .collect(),
    }
}
