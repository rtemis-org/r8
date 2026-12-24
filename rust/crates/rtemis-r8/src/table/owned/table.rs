//! A table that the core holds in its own memory.

use std::collections::HashSet;
use std::ops::Range;
use std::sync::Arc;

use super::{ColumnNames, OwnedColumn};
use crate::ir::FieldType;
use crate::message::group_digits;
use crate::metadata::{ColumnKind, TableMetadata, saved_column_difference};
use crate::name::QualifiedName;
use crate::table::join::MAX_ROWS;

/// A table: its columns, their names, and its metadata, the type that each
/// column stores among it. A clone shares each of them, and a slice of rows
/// shares the cells.
///
/// [`OwnedTable::new()`] refuses a table whose parts disagree. The limits and
/// the missing cells of a type, the rules, the names that repeat, and the
/// declaration of a named type are checked by the validator, which holds the
/// declarations ([`crate::validate`]).
#[derive(Debug, Clone)]
pub struct OwnedTable {
    type_name: Option<QualifiedName>,
    rows: usize,
    names: Arc<ColumnNames>,
    columns: Arc<[OwnedColumn]>,
    metadata: Arc<TableMetadata>,
}

impl OwnedTable {
    /// The table of the type `type_name`, `None` where no type is named, of
    /// `rows` rows, which a table without columns has as well. Columns of a
    /// factor with equal levels share one list of them.
    ///
    /// The refusals, each a sentence: more rows than [`MAX_ROWS`]; names or
    /// metadata of another number of columns; a column of another number of
    /// cells; and a column of another kind, other levels, or another zone than
    /// the type that it stores. A column that stores no type has the default
    /// type of its kind ([`ColumnKind::default_type()`]), whose zone is unset
    /// and of which a factor has none, except in a table of a named type other
    /// than `R8::Raven`, where the declaration may state it.
    pub fn new(
        type_name: Option<QualifiedName>,
        rows: usize,
        names: Arc<ColumnNames>,
        mut columns: Vec<OwnedColumn>,
        metadata: Arc<TableMetadata>,
    ) -> Result<OwnedTable, String> {
        if rows as u64 > MAX_ROWS {
            return Err(format!(
                "the table has {} rows, more than the {} of a table",
                group_digits(rows as u64),
                group_digits(MAX_ROWS)
            ));
        }
        let count = columns.len();
        for (what, len) in [
            ("names", names.len()),
            ("columns of the metadata", metadata.len()),
        ] {
            if len != count {
                return Err(format!(
                    "the number of columns is {count}, and that of the {what} is {len}"
                ));
            }
        }
        share_levels(&mut columns);
        let declared = type_name
            .as_ref()
            .is_some_and(|t| t.to_string() != "R8::Raven");
        // The levels and the entry of the type that agreed last, so that
        // columns that share both compare their levels once.
        let mut agreed: Option<(&Arc<[Box<str>]>, u32)> = None;
        for (i, column) in columns.iter().enumerate() {
            if column.len() != rows {
                return Err(format!(
                    "column `{}` has {} cells, and the table has {rows} rows",
                    names.get(i),
                    column.len()
                ));
            }
            let stored = metadata.stored_type(i);
            if stored.is_none() && declared {
                continue;
            }
            if let OwnedColumn::Factor(x) = column {
                let entry = metadata.entry(i);
                if agreed.is_some_and(|(l, e)| e == entry && Arc::ptr_eq(l, x.levels())) {
                    continue;
                }
                agreed = Some((x.levels(), entry));
            }
            if !agrees(column, stored) {
                return Err(difference(names.get(i), column, stored));
            }
        }
        Ok(OwnedTable {
            type_name,
            rows,
            names,
            columns: columns.into(),
            metadata,
        })
    }

    /// The qualified name of the table's type, `None` where no type is named.
    pub fn type_name(&self) -> Option<&QualifiedName> {
        self.type_name.as_ref()
    }

    /// The number of rows.
    pub fn rows(&self) -> usize {
        self.rows
    }

    /// The names of the columns.
    pub fn names(&self) -> &Arc<ColumnNames> {
        &self.names
    }

    /// The columns, in order.
    pub fn columns(&self) -> &[OwnedColumn] {
        &self.columns
    }

    /// The metadata: the type that each column stores, the facts of the
    /// columns, and the table's own rules.
    pub fn metadata(&self) -> &Arc<TableMetadata> {
        &self.metadata
    }

    /// The rows at the positions `range`, without a copy of a cell, with the
    /// type and the metadata of the table.
    ///
    /// # Panics
    ///
    /// Panics where `range` ends before its start or beyond the rows.
    pub fn slice(&self, range: Range<usize>) -> OwnedTable {
        assert!(
            range.start <= range.end && range.end <= self.rows,
            "the rows {range:?} of a table of {} rows",
            self.rows
        );
        OwnedTable {
            type_name: self.type_name.clone(),
            rows: range.len(),
            names: Arc::clone(&self.names),
            columns: self
                .columns
                .iter()
                .map(|c| c.slice(range.clone()))
                .collect(),
            metadata: Arc::clone(&self.metadata),
        }
    }

    /// The columns at the positions `at`, in that order, without a copy of a
    /// cell, as a table of the type `type_name` and the metadata `metadata`,
    /// which [`crate::table::extract::extract()`] decides for a selection; or
    /// what is wrong with them, as [`OwnedTable::new()`] states it.
    ///
    /// # Panics
    ///
    /// Panics where a position is that of no column.
    pub fn select(
        &self,
        at: &[usize],
        type_name: Option<QualifiedName>,
        metadata: Arc<TableMetadata>,
    ) -> Result<OwnedTable, String> {
        let names = at.iter().map(|&i| self.names.get(i)).collect();
        let columns = at.iter().map(|&i| self.columns[i].clone()).collect();
        OwnedTable::new(type_name, self.rows, Arc::new(names), columns, metadata)
    }
}

/// Gives the columns of a factor whose levels are equal one list of them.
fn share_levels(columns: &mut [OwnedColumn]) {
    let mut lists: HashSet<Arc<[Box<str>]>> = HashSet::new();
    let mut last: Option<Arc<[Box<str>]>> = None;
    for column in columns {
        let OwnedColumn::Factor(x) = column else {
            continue;
        };
        if last.as_ref().is_some_and(|l| Arc::ptr_eq(l, x.levels())) {
            continue;
        }
        match lists.get(&x.levels()[..]) {
            Some(shared) => x.share_levels(shared),
            None => {
                lists.insert(Arc::clone(x.levels()));
            }
        }
        last = Some(Arc::clone(x.levels()));
    }
}

/// `ty` without its option.
fn inner(ty: &FieldType) -> &FieldType {
    match ty {
        FieldType::Option { inner } => inner,
        other => other,
    }
}

/// Whether the cells of `column` have the kind, the levels, and the zone of the
/// type `ty`, `None` for the default type of the kind.
fn agrees(column: &OwnedColumn, ty: Option<&FieldType>) -> bool {
    match (column, ty.map(inner)) {
        (OwnedColumn::Factor(_), None) => false,
        (OwnedColumn::DateTime(x), None) => x.zone().is_none(),
        (_, None) => true,
        (OwnedColumn::Factor(x), Some(FieldType::Factor { levels, .. })) => {
            x.levels()[..] == levels[..]
        }
        (OwnedColumn::DateTime(x), Some(FieldType::Posixct { zone, .. })) => {
            x.zone() == zone.as_deref()
        }
        (_, Some(ty)) => ColumnKind::of(ty) == Some(kind_beside(column, ty)),
    }
}

/// The kind of `column`, a factor ordered where the type `ty` states it, since
/// the type alone states the order.
fn kind_beside(column: &OwnedColumn, ty: &FieldType) -> ColumnKind {
    match (column.kind(), ty.factor_parts()) {
        (ColumnKind::Factor { .. }, Some((_, ordered))) => ColumnKind::Factor { ordered },
        (kind, _) => kind,
    }
}

/// How the column `name` differs from the type `ty`, with which it does not
/// agree ([`agrees()`]).
fn difference(name: &str, column: &OwnedColumn, ty: Option<&FieldType>) -> String {
    let (levels, zone): (Vec<&str>, Option<&str>) = match column {
        OwnedColumn::Factor(x) => (x.levels().iter().map(|l| &**l).collect(), None),
        OwnedColumn::DateTime(x) => (Vec::new(), x.zone()),
        _ => (Vec::new(), None),
    };
    let kind = ty.map_or(column.kind(), |t| kind_beside(column, inner(t)));
    saved_column_difference(name, ty, Some(kind), &levels, zone).unwrap_or_else(|| {
        let want = ty
            .and_then(ColumnKind::of)
            .map_or("another", ColumnKind::noun);
        format!(
            "column `{name}` holds {} vector, and its type is {want}",
            kind.noun()
        )
    })
}

#[cfg(test)]
mod tests;
