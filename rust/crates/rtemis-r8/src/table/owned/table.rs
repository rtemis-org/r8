//! A table that the core holds in its own memory.

use std::collections::HashSet;
use std::ops::Range;
use std::sync::Arc;

use super::{ColumnNames, FactorColumn, OwnedColumn};
use crate::ir::{ColumnDef, FieldType, TableDef};
use crate::message::group_digits;
use crate::metadata::{ColumnKind, TableMetadata, saved_column_difference};
use crate::name::QualifiedName;
use crate::name_index::{NameIndex, find_at};
use crate::table::join::MAX_ROWS;

/// A table: its columns, their names, and its metadata, the type that each
/// column stores among it. A clone shares each of them, and a slice of rows
/// shares the cells.
///
/// [`OwnedTable::new()`] refuses a table whose parts disagree. The validator
/// ([`crate::validate`]) checks the limits and the missing cells of a type, the
/// rules, the names that repeat, and the declared columns that a table lacks.
#[derive(Debug, Clone)]
pub struct OwnedTable {
    type_name: Option<QualifiedName>,
    rows: usize,
    names: Arc<ColumnNames>,
    columns: Arc<Vec<OwnedColumn>>,
    metadata: Arc<TableMetadata>,
}

impl OwnedTable {
    /// The table of the type `declared`, its qualified name and its
    /// declaration, `None` where no type is named, of `rows` rows, which a table
    /// without columns has as well. Columns of a factor with equal levels share
    /// one list of them.
    ///
    /// The refusals, each a sentence: more rows than [`MAX_ROWS`]; names or
    /// metadata of another number of columns; a column of another number of
    /// cells; and a column of another kind, an ordered factor for an unordered
    /// one among them, other levels, or another zone than its type: the one that it stores, or else the one that `declared` gives
    /// the column of its name, or else the default type of its kind
    /// ([`ColumnKind::default_type()`]), whose zone is unset and of which a
    /// factor has none. The sentence quotes no level, which is content of the
    /// column.
    pub fn new(
        declared: Option<(QualifiedName, &TableDef)>,
        rows: usize,
        names: Arc<ColumnNames>,
        columns: Vec<OwnedColumn>,
        metadata: Arc<TableMetadata>,
    ) -> Result<OwnedTable, String> {
        let (type_name, declared) = match declared {
            Some((name, def)) => (Some(name), &def.columns[..]),
            None => (None, &[][..]),
        };
        OwnedTable::of_type(type_name, declared, rows, names, columns, metadata)
    }

    /// [`OwnedTable::new()`] of the type `type_name`, which declares the columns
    /// `declared`.
    pub(super) fn of_type(
        type_name: Option<QualifiedName>,
        declared: &[ColumnDef],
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
        let index = NameIndex::new(declared.len());
        // The levels and the type that agreed last, so that columns that share
        // both, of one ordered flag, compare their levels once.
        let mut agreed: Option<(&FactorColumn, &FieldType)> = None;
        for (i, column) in columns.iter().enumerate() {
            if column.len() != rows {
                return Err(format!(
                    "column `{}` has {} cells, and the table has {rows} rows",
                    names.get(i),
                    column.len()
                ));
            }
            let ty = metadata.stored_type(i).or_else(|| {
                let at = |j: usize| declared[j].name.as_str();
                find_at(&index, i, names.get(i), at).map(|j| &declared[j].ty)
            });
            if let (OwnedColumn::Factor(x), Some(ty)) = (column, ty) {
                if agreed.is_some_and(|(y, t)| {
                    std::ptr::eq(t, ty)
                        && Arc::ptr_eq(y.levels(), x.levels())
                        && y.is_ordered() == x.is_ordered()
                }) {
                    continue;
                }
                agreed = Some((x, ty));
            }
            if !agrees(column, ty) {
                return Err(difference(names.get(i), column, ty));
            }
        }
        Ok(OwnedTable {
            type_name,
            rows,
            names,
            columns: Arc::new(columns),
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

    /// The table of `columns`, the cells of `rows` rows taken from its own
    /// columns, with its type, its names, and its metadata.
    pub(super) fn with_rows(&self, rows: usize, columns: Vec<OwnedColumn>) -> OwnedTable {
        OwnedTable {
            type_name: self.type_name.clone(),
            rows,
            names: Arc::clone(&self.names),
            columns: Arc::new(columns),
            metadata: Arc::clone(&self.metadata),
        }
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
        let columns = self.columns.iter();
        let columns = columns.map(|c| c.slice(range.clone())).collect();
        OwnedTable {
            type_name: self.type_name.clone(),
            rows: range.len(),
            names: Arc::clone(&self.names),
            columns: Arc::new(columns),
            metadata: Arc::clone(&self.metadata),
        }
    }

    /// The columns at the positions `at`, in that order, without a copy of a
    /// cell, as a table of the type `declared` and the metadata `metadata`,
    /// which [`crate::table::extract::extract()`] decides for a selection; or
    /// what is wrong with them, as [`OwnedTable::new()`] states it.
    ///
    /// # Panics
    ///
    /// Panics where a position is that of no column.
    pub fn select(
        &self,
        at: &[usize],
        declared: Option<(QualifiedName, &TableDef)>,
        metadata: Arc<TableMetadata>,
    ) -> Result<OwnedTable, String> {
        let names = at.iter().map(|&i| self.names.get(i)).collect();
        let columns = at.iter().map(|&i| self.columns[i].clone()).collect();
        OwnedTable::new(declared, self.rows, Arc::new(names), columns, metadata)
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
        (
            OwnedColumn::Factor(x),
            Some(FieldType::Factor {
                levels, ordered, ..
            }),
        ) => x.is_ordered() == *ordered && x.levels()[..] == levels[..],
        (OwnedColumn::DateTime(x), Some(FieldType::Posixct { zone, .. })) => {
            x.zone() == zone.as_deref()
        }
        (_, Some(ty)) => ColumnKind::of(ty) == Some(column.kind()),
    }
}

/// How the column `name` differs from the type `ty`, with which it does not
/// agree ([`agrees()`]).
fn difference(name: &str, column: &OwnedColumn, ty: Option<&FieldType>) -> String {
    if let (OwnedColumn::Factor(x), Some(FieldType::Factor { levels, .. })) =
        (column, ty.map(inner))
        && x.levels()[..] != levels[..]
    {
        let same = x.levels().iter().zip(levels).take_while(|(a, b)| a == b);
        return format!(
            "column `{name}` is a factor of {} levels, and its type has {}; the first that differs is at index {}, from 0",
            x.levels().len(),
            levels.len(),
            same.count()
        );
    }
    let zone = match column {
        OwnedColumn::DateTime(x) => x.zone(),
        _ => None,
    };
    let kind = column.kind();
    saved_column_difference(name, ty, Some(kind), &[], zone).unwrap_or_else(|| {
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
