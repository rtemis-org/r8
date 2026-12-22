//! The dry run of an unpivot, `r8dry_run(r8unpivot(...))` in R: the
//! description of the result that [`super::unpivot()`] would give, from the
//! same checks, without its cells.
//!
//! The description follows from the call and the table's types. It holds
//! each column of `x`, kept or stacked into its value column, with its types
//! in `x` and in the result, then the names column and the value columns that
//! the result adds; the rows of `x` and of the result, whose count reads the
//! stacked columns only with `drop_missing`; the levels of the names column;
//! and the rules of `x`, each with whether the result keeps it.
//!
//! spec: R8/reshape#the-dry-run

use super::{Checked, Source};
use crate::access::{Access, typed_columns};
use crate::ir::TableDef;
use crate::ir::notation::{column_notation, notation};

/// What an unpivot does to a column.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Change {
    /// A column of `x` that the result repeats, under its name, of its type.
    Kept,
    /// A column of `x` whose cells the value column `to` holds.
    Stacked,
    /// A column of the result that `x` lacks: the names column or a value
    /// column.
    Added,
}

impl Change {
    /// The change's name, as `R8::ChangedColumns` writes it: `"kept"`,
    /// `"stacked"`, or `"added"`.
    pub fn name(self) -> &'static str {
        match self {
            Change::Kept => "kept",
            Change::Stacked => "stacked",
            Change::Added => "added",
        }
    }
}

/// A column of `x` or of the result, and what the unpivot does to it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ChangedColumn {
    /// The column's name in `x`, `None` for a column added.
    pub column: Option<String>,
    /// Its name in the result: the value column of a stacked column.
    pub to: String,
    /// What the unpivot does to it.
    pub change: Change,
    /// Its type in `x`, as [`column_notation()`] writes it, with the number of
    /// the levels of a factor that the type of `x` marks `sensitive`; `None` for
    /// a column
    /// added.
    pub ty: Option<String>,
    /// The type of its column in the result; `None` for a value column of a
    /// kind without a type of its own.
    pub ty_to: Option<String>,
}

/// A rule of `x` and whether the result keeps it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct KeptRule {
    /// Its position among the rules of `x`, from 0.
    pub position: usize,
    /// Its ID, `None` for a rule without one.
    pub id: Option<String>,
    /// Whether the result keeps it: it reads the repeated columns alone.
    pub kept: bool,
}

/// The description of an unpivot's result, which [`super::dry_run()`] gives.
#[derive(Debug, Clone, PartialEq)]
pub struct UnpivotChanges {
    /// The rows of `x`.
    pub rows: u64,
    /// The rows of the result.
    pub rows_after: u64,
    /// Each column of `x`, in order, then the names column and the value
    /// columns.
    pub columns: Vec<ChangedColumn>,
    /// The levels of the names column, in order.
    pub levels: Vec<String>,
    /// Each rule of `x`, in order.
    pub rules: Vec<KeptRule>,
}

/// The description of the result of the checked unpivot `c` of `x`, of
/// `rows` rows. spec: R8/reshape#the-dry-run
pub(super) fn describe<'a, A: Access<'a>>(
    c: &Checked<'a, A>,
    x: A,
    x_def: &TableDef,
    rows: usize,
    s: &dyn crate::problem::Syntax,
) -> UnpivotChanges {
    let x_types: Vec<(String, String, bool)> = typed_columns(&x_def.columns, x_def.open, x)
        .into_iter()
        .map(|t| {
            let ty = column_notation(&t.ty, t.sensitive, s);
            (t.name.into_owned(), ty, t.sensitive)
        })
        .collect();
    // The value column of each stacked column of `x`, by its place, with
    // its type.
    let mut stacked: Vec<Option<(&str, Option<String>)>> = vec![None; x_types.len()];
    let mut added: Vec<ChangedColumn> = Vec::new();
    let mut g = 0;
    for col in &c.columns {
        let ty_to = match &col.source {
            Source::Repeated(_) => continue,
            // Its levels are names of columns.
            Source::Names => Some(notation(&c.names_type, s)),
            Source::Values(v) => {
                let marked = v.columns.iter().any(|&i| x_types[i].2);
                let ty = (c.value_types[g].as_ref()).map(|t| column_notation(t, marked, s));
                g += 1;
                for &i in &v.columns {
                    stacked[i] = Some((col.name.as_str(), ty.clone()));
                }
                ty
            }
        };
        added.push(ChangedColumn {
            column: None,
            to: col.name.clone(),
            change: Change::Added,
            ty: None,
            ty_to,
        });
    }
    let mut columns: Vec<ChangedColumn> = x_types
        .iter()
        .zip(&stacked)
        .map(|((name, ty, _), into)| match into {
            Some((to, ty_to)) => ChangedColumn {
                column: Some(name.clone()),
                to: to.to_string(),
                change: Change::Stacked,
                ty: Some(ty.clone()),
                ty_to: ty_to.clone(),
            },
            None => ChangedColumn {
                column: Some(name.clone()),
                to: name.clone(),
                change: Change::Kept,
                ty: Some(ty.clone()),
                ty_to: Some(ty.clone()),
            },
        })
        .collect();
    columns.extend(added);
    let dropped: Vec<usize> = c.rules.rules.iter().map(|r| r.position).collect();
    UnpivotChanges {
        rows: c.x_rows as u64,
        rows_after: rows as u64,
        columns,
        levels: c.levels.clone(),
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
