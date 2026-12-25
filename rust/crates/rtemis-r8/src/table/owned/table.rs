//! A table that the core holds in its own memory.

use std::collections::HashSet;
use std::ops::Range;
use std::sync::{Arc, LazyLock};

use super::results::limits;
use super::{ColumnNames, FactorColumn, OwnedColumn, TableError};
use crate::compiled::Snapshot;
use crate::ir::dispatch::RAVEN;
use crate::ir::{ColumnDef, FieldType, TypeDef};
use crate::memory::MemoryRefusal;
use crate::message::group_digits;
use crate::metadata::{ColumnKind, TableMetadata, saved_column_difference};
use crate::name::QualifiedName;
use crate::name_index::{NameIndex, find_at};
use crate::rules::TypeLookup;
use crate::table::join::MAX_ROWS;
use crate::update::MadeUnder;

/// The type of a table.
#[derive(Debug, Clone)]
pub(super) enum Of {
    /// `R8::Raven`, which its name alone states: each host declares it alike, an
    /// open table without a column or a rule.
    Raven,
    /// A declared type, with the declaration that the table was made under.
    Declared(Arc<MadeUnder>),
}

/// The name `R8::Raven`.
pub(super) fn raven() -> &'static QualifiedName {
    static NAME: LazyLock<QualifiedName> =
        LazyLock::new(|| QualifiedName::parse(RAVEN).expect("a qualified name"));
    &NAME
}

impl Of {
    /// The table type `name` as `docs` holds it; `None` where it holds no such
    /// table type.
    pub(super) fn registered(name: &QualifiedName, docs: &Snapshot) -> Option<Of> {
        match docs.find(name)? {
            TypeDef::Table(_) if name == raven() => Some(Of::Raven),
            TypeDef::Table(_) => docs.made_under(name).cloned().map(Of::Declared),
            _ => None,
        }
    }

    fn name(&self) -> &QualifiedName {
        match self {
            Of::Raven => raven(),
            Of::Declared(made) => made.name(),
        }
    }
}

/// A table: its columns, their names, and its metadata, the type that each
/// column stores among it. A clone shares each of them, and a slice of rows
/// shares the cells.
///
/// A table of a declared type keeps the declaration that it was made under
/// ([`MadeUnder`]), so that an operation refuses a table of another declaration
/// than the registered one ([`super::TypedTable`]). Such a table is the result of
/// an operation, of [`OwnedTable::from_access()`], or of
/// [`OwnedTable::from_file()`], which check a host's value and a file's whole.
#[derive(Debug, Clone)]
pub struct OwnedTable {
    of: Option<Of>,
    rows: usize,
    names: Arc<ColumnNames>,
    columns: Arc<Vec<OwnedColumn>>,
    metadata: Arc<TableMetadata>,
}

impl OwnedTable {
    /// The table of `columns` named `names`, of no type, of `rows` rows, which a
    /// table without columns has as well. Columns of a factor with equal levels
    /// share one list of them.
    ///
    /// The refusals: parts that disagree ([`TableError::Parts`]), which are more
    /// rows than [`MAX_ROWS`], names or metadata of another number of columns, a
    /// column of another number of cells, and a column of another kind, an
    /// ordered factor for an unordered one among them, other levels, or another
    /// zone than its type; and a cell beyond the limits that every type of its
    /// kind has ([`TableError::Invalid`]), which are the range of a date and of a
    /// date-time, and a text without a NUL character. The type of a column is the
    /// one that `metadata` stores, or else the default type of its kind
    /// ([`ColumnKind::default_type()`]), whose zone is unset and of which a factor
    /// has none. No refusal quotes a level or a cell.
    ///
    /// The other constraints of the stored types, the missing cells, the names
    /// that repeat, and the rules of `metadata` are not checked:
    /// [`OwnedTable::from_access()`] and [`crate::validate`] check them.
    pub fn new(
        rows: usize,
        names: Arc<ColumnNames>,
        columns: Vec<OwnedColumn>,
        metadata: Arc<TableMetadata>,
    ) -> Result<OwnedTable, TableError> {
        let made = OwnedTable::of_type(None, &[], rows, names, columns, metadata);
        let made = made.map_err(TableError::Parts)?;
        for (name, column) in made.names.iter().zip(&*made.columns) {
            limits(column, name, true)?;
        }
        Ok(made)
    }

    /// The table of the type `of`, `None` for no type, which declares the columns
    /// `declared`, or the sentence of the parts that disagree, as
    /// [`OwnedTable::new()`] states them; the type of a column that `metadata`
    /// stores no type for is the one that `declared` gives the column of its
    /// name. No cell is read.
    pub(super) fn of_type(
        of: Option<Of>,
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
            of,
            rows,
            names,
            columns: Arc::new(columns),
            metadata,
        })
    }

    /// The table of no type of the parts given, which no check reads: the part of
    /// a call's result that the validator then checks
    /// ([`crate::table::part::check_part()`]).
    pub(super) fn of_part(
        rows: usize,
        names: ColumnNames,
        columns: Vec<OwnedColumn>,
        metadata: TableMetadata,
    ) -> OwnedTable {
        OwnedTable {
            of: None,
            rows,
            names: Arc::new(names),
            columns: Arc::new(columns),
            metadata: Arc::new(metadata),
        }
    }

    /// The qualified name of the table's type, `None` where no type is named.
    pub fn type_name(&self) -> Option<&QualifiedName> {
        self.of.as_ref().map(Of::name)
    }

    /// The type of the table, with the declaration that it was made under.
    pub(super) fn of(&self) -> Option<&Of> {
        self.of.as_ref()
    }

    /// The table with the type `of` in place of its own.
    pub(super) fn with_type(self, of: Of) -> OwnedTable {
        OwnedTable {
            of: Some(of),
            ..self
        }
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
            of: self.of.clone(),
            rows,
            names: Arc::clone(&self.names),
            columns: Arc::new(columns),
            metadata: Arc::clone(&self.metadata),
        }
    }

    /// The table with each column of texts in codes (`TextColumn::to_codes()`), for
    /// the tests of an operation over both storages.
    #[doc(hidden)]
    pub fn to_codes(&self) -> Result<OwnedTable, MemoryRefusal> {
        let columns = self.columns.iter().map(|c| match c {
            OwnedColumn::Character(x) => x.to_codes().map(OwnedColumn::Character),
            c => Ok(c.clone()),
        });
        Ok(self.with_rows(self.rows, columns.collect::<Result<_, _>>()?))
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
        self.with_rows(range.len(), columns)
    }
}

/// Gives the columns of a factor whose levels are equal one list of them.
pub(super) fn share_levels(columns: &mut [OwnedColumn]) {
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
pub(super) fn inner(ty: &FieldType) -> &FieldType {
    match ty {
        FieldType::Option { inner } => inner,
        other => other,
    }
}

/// Whether the cells of `column` have the kind, the levels, and the zone of the
/// type `ty`, `None` for the default type of the kind.
pub(super) fn agrees(column: &OwnedColumn, ty: Option<&FieldType>) -> bool {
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
pub(super) fn difference(name: &str, column: &OwnedColumn, ty: Option<&FieldType>) -> String {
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
