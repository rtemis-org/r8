//! A table that the core holds in its own memory.

use std::collections::HashSet;
use std::ops::Range;
use std::sync::Arc;

use super::results::limits;
use super::{ColumnNames, Error, FactorColumn, OwnedColumn, OwnedView, TableError};
use crate::access::is_sensitive;
use crate::compiled::Snapshot;
use crate::diagnostic::exits::{Exit, SensitiveExit};
use crate::diagnostic::{Object, Received};
use crate::ir::{ColumnDef, FieldType, TableDef};
use crate::memory::MemoryRefusal;
use crate::message::group_digits;
use crate::metadata::{ColumnKind, Distinct, TableMetadata, saved_column_difference};
use crate::name::QualifiedName;
use crate::name_index::{NameIndex, find_at};
use crate::table::join::MAX_ROWS;
use crate::table_type::TableType;
use crate::validate::{Options, RuleCache, check_access};

/// A table: its columns, their names, and its metadata, the type that each
/// column stores among it. A clone shares each of them, and a slice of rows
/// shares the cells.
///
/// A table holds its type with its whole definition ([`TableType`]), under which
/// its cells were checked and its operations run. Where a type can be declared
/// again, as in a session, a host gives each table that enters a call the
/// registered definition first ([`Table::with_registered_type()`]).
#[derive(Debug, Clone)]
pub struct Table {
    /// `None` for the parts of a table that the validator then checks.
    of: Option<TableType>,
    rows: usize,
    names: Arc<ColumnNames>,
    columns: Arc<Vec<OwnedColumn>>,
    metadata: Arc<TableMetadata>,
}

impl Table {
    /// The table of `columns` named `names`, a raven, of `rows` rows, which a
    /// table without columns has as well. Columns of a factor with equal levels
    /// share one list of them. The table is checked whole, its names, its cells
    /// under the types that `metadata` stores, and the rules of `metadata`;
    /// [`Table::convert()`] gives it a declared type.
    ///
    /// The refusals: those of the parts ([`Table::of_parts()`]), and the problems
    /// of the table (`value_problems`).
    pub fn new(
        rows: usize,
        names: Arc<ColumnNames>,
        columns: Vec<OwnedColumn>,
        metadata: Arc<TableMetadata>,
    ) -> Result<Table, Error> {
        let raven = TableType::raven();
        let made = Table::of_parts(rows, names, columns, metadata)?;
        let made = made.with_type(raven.clone());
        let (view, cache) = (OwnedView::new(&made), &mut RuleCache::new());
        let found = check_access(view, raven.name(), raven, cache, Options::default());
        match found.errors.is_empty() {
            true => Ok(made),
            false => Err(TableError::Invalid(found.errors).of_type(None, raven)),
        }
    }

    /// The parts of a table, of no type, which no operation takes: for the tests of
    /// a check over a table that it refuses. [`Table::table_type()`] panics
    /// for one.
    ///
    /// The refusals: parts that disagree (`value_problems_argument`), which are
    /// more rows than [`MAX_ROWS`], names or metadata of another number of columns,
    /// a column of another number of cells, and a column of another kind, an
    /// ordered factor for an unordered one among them, other levels, or another
    /// zone than its type; and a cell beyond the limits that every type of its kind
    /// has (`value_problems`), which are the range of a date and of a date-time,
    /// and a text without a NUL character. The type of a column is the one that
    /// `metadata` stores, or else the default type of its kind
    /// ([`ColumnKind::default_type()`]), whose zone is unset and of which a factor
    /// has none. No refusal quotes a level or a cell.
    ///
    /// The other constraints of the stored types, the missing cells, the names
    /// that repeat, and the rules of `metadata` are not checked.
    #[doc(hidden)]
    pub fn of_parts(
        rows: usize,
        names: Arc<ColumnNames>,
        columns: Vec<OwnedColumn>,
        metadata: Arc<TableMetadata>,
    ) -> Result<Table, Error> {
        let made = Table::of_type(None, &[], rows, names, columns, metadata);
        let made = made.map_err(TableError::Parts)?;
        for (name, column) in made.names.iter().zip(&*made.columns) {
            limits(column, name, true)?;
        }
        Ok(made)
    }

    /// The table of the type `of`, `None` for no type, which declares the columns
    /// `declared`, or the sentence of the parts that disagree, as
    /// [`Table::of_parts()`] states them; the type of a column that `metadata`
    /// stores no type for is the one that `declared` gives the column of its
    /// name. No cell is read.
    pub(super) fn of_type(
        of: Option<TableType>,
        declared: &[ColumnDef],
        rows: usize,
        names: Arc<ColumnNames>,
        mut columns: Vec<OwnedColumn>,
        metadata: Arc<TableMetadata>,
    ) -> Result<Table, String> {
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
        Ok(Table {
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
    ) -> Table {
        Table {
            of: None,
            rows,
            names: Arc::new(names),
            columns: Arc::new(columns),
            metadata: Arc::new(metadata),
        }
    }

    /// `table -> table type`: the type, with the definition that the cells were
    /// checked against.
    pub fn table_type(&self) -> &TableType {
        self.of.as_ref().expect("the type of a table")
    }

    /// The qualified name of the table's type.
    pub fn type_name(&self) -> &QualifiedName {
        self.table_type().name()
    }

    /// The definition of the table's type.
    pub(super) fn def(&self) -> &TableDef {
        self.table_type().def()
    }

    /// The type, `None` for the parts of a table.
    pub(crate) fn of(&self) -> Option<&TableType> {
        self.of.as_ref()
    }

    /// `table -> columns`: the columns that are sensitive, in order, each its name and
    /// whether the table's type declares it, or else the table itself marks it
    /// ([`is_sensitive()`]).
    pub fn sensitive_columns(&self) -> Vec<(String, bool)> {
        let declared = &self.def().columns;
        let index = NameIndex::new(declared.len());
        let sensitive = |(i, name): (usize, &str)| {
            let own = find_at(&index, i, name, |j| declared[j].name.as_str());
            is_sensitive(own.map(|j| &declared[j].field), self.metadata(), i)
                .then(|| (name.to_string(), own.is_some()))
        };
        self.names()
            .iter()
            .enumerate()
            .filter_map(sensitive)
            .collect()
    }

    /// `(table, exit) -> refusal`: that of a call that gives the cells of the table out
    /// of R8 as `exit`; `None` where no column is sensitive.
    pub fn exit_refusal(&self, exit: Exit) -> Option<SensitiveExit> {
        let columns = self.columns().len();
        SensitiveExit::of(exit, self.sensitive_columns(), columns, || self.received())
    }

    /// `(table, i) -> refusal`: that of a read of column `i` alone; `None` where the
    /// column is not sensitive.
    pub fn read_refusal(&self, i: usize) -> Option<SensitiveExit> {
        let name = self.names().get(i);
        let declared = &self.def().columns;
        let index = NameIndex::new(declared.len());
        let own = find_at(&index, i, name, |j| declared[j].name.as_str());
        if !is_sensitive(own.map(|j| &declared[j].field), self.metadata(), i) {
            return None;
        }
        let read = vec![(name.to_string(), own.is_some())];
        SensitiveExit::of(Exit::Column, read, self.columns().len(), || self.received())
    }

    /// The table as a refusal describes what it received.
    pub fn received(&self) -> Received {
        Received {
            rows: Some(self.rows() as u64),
            columns: Some(self.columns().len() as u64),
            class: Some(self.type_name().to_string()),
            ..Received::of(Object::Value)
        }
    }

    /// Whether a column is sensitive, so that no message shows a cell
    /// computed from the table.
    pub(super) fn has_sensitive(&self) -> bool {
        self.def().columns.iter().any(|c| c.sensitive) || self.metadata().has_sensitive()
    }

    /// `(table, declarations) -> table`: the table under the registered definition
    /// of its type, which shares its columns. A host whose declarations can change
    /// calls it where a table enters a call.
    ///
    /// The table is returned as it is where `docs` defines its type alike, and
    /// where `docs` holds no such type, which contradicts nothing. Where the
    /// definitions differ in nothing that a value holds, the result has the
    /// registered one: a column that it marks `sensitive` is hidden from then on.
    /// Any other difference is refused (`declaration_changed`).
    pub fn with_registered_type(&self, docs: &Snapshot) -> Result<Table, Error> {
        let of = self.table_type().registered(docs);
        let of = of.map_err(TableError::from)?;
        Ok(self.clone().with_type(of))
    }

    /// `(table, declarations) -> table`: the table as a print and a read show it, which
    /// withholds each column that `docs` marks as sensitive, whatever else `docs` declares
    /// otherwise; `None` where the table has every mark.
    pub fn marked(&self, docs: &Snapshot) -> Option<Table> {
        Some(self.clone().with_type(self.table_type().marked(docs)?))
    }

    /// The table with the type `of` in place of its own.
    pub(super) fn with_type(self, of: TableType) -> Table {
        Table {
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

    /// `table -> columns`: the columns, in order, of a table that the caller is done with,
    /// so that a host that converts them frees each one after its conversion. Cells that
    /// another table shares stay.
    pub fn into_columns(self) -> Vec<OwnedColumn> {
        Arc::unwrap_or_clone(self.columns)
    }

    /// The metadata: the type that each column stores, the facts of the
    /// columns, and the table's own rules.
    pub fn metadata(&self) -> &Arc<TableMetadata> {
        &self.metadata
    }

    /// The table of `columns`, the cells of `rows` rows taken from its own
    /// columns, with its type, its names, and its metadata. The caller states why no
    /// value of a `unique` column repeats in them.
    pub(super) fn with_rows(
        &self,
        rows: usize,
        columns: Vec<OwnedColumn>,
        _why: Distinct,
    ) -> Table {
        Table {
            of: self.of.clone(),
            rows,
            names: Arc::clone(&self.names),
            columns: Arc::new(columns),
            metadata: Arc::clone(&self.metadata),
        }
    }

    /// The table with the metadata `metadata`, whose types hold for the cells and whose
    /// rules are those of its own.
    pub(super) fn with_metadata(self, metadata: TableMetadata) -> Table {
        debug_assert_eq!(metadata.len(), self.columns.len());
        Table {
            metadata: Arc::new(metadata),
            ..self
        }
    }

    /// The table with each column of texts in codes (`TextColumn::to_codes()`), for
    /// the tests of an operation over both storages.
    #[doc(hidden)]
    pub fn to_codes(&self) -> Result<Table, MemoryRefusal> {
        let columns = self.columns.iter().map(|c| match c {
            OwnedColumn::Character(x) => x.to_codes().map(OwnedColumn::Character),
            c => Ok(c.clone()),
        });
        let columns = columns.collect::<Result<_, _>>()?;
        Ok(self.with_rows(self.rows, columns, Distinct::RowsOnce))
    }

    /// The rows at the positions `range`, without a copy of a cell, with the
    /// type and the metadata of the table.
    ///
    /// # Panics
    ///
    /// Panics where `range` ends before its start or beyond the rows.
    pub fn slice(&self, range: Range<usize>) -> Table {
        assert!(
            range.start <= range.end && range.end <= self.rows,
            "the rows {range:?} of a table of {} rows",
            self.rows
        );
        let columns = self.columns.iter();
        let columns = columns.map(|c| c.slice(range.clone())).collect();
        self.with_rows(range.len(), columns, Distinct::RowsOnce)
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
    ty.present()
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
