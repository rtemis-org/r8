//! The table of the core from a `.r8d` file, and from the cells of a table file
//! with a descriptor.

use std::borrow::Cow;
use std::collections::HashMap;
use std::io::{Read, Seek};
use std::sync::Arc;

use super::extract::columns_at;
use super::table::inner;
use super::{ColumnBuilder, ColumnNames, Notes, OwnedColumn, OwnedView, Settings, Table};
use super::{Error, TableError, TextColumn};
use crate::compiled::Snapshot;
use crate::diagnostic::rules_dropped::RulesDropped;
use crate::diagnostic::types::TypeChanged;
use crate::identity::declaration_hash;
use crate::ir::{ColumnDef, FieldType, TypeDef};
use crate::memory::try_vec;
use crate::metadata::{ColumnKind, TableMetadata};
use crate::name::QualifiedName;
use crate::r8d::{Buffer, Cells, Reader};
use crate::r8d::{Contents, Descriptor, R8dError, TableContents};
use crate::table::extract::{ExtractCall, Extracted, Rows, extract};
use crate::table_type::TableType;
use crate::validate::{Options, RuleCache, ValueError, check_access};

/// The part of a call's memory that the columns of a file take.
const READ: &str = "the columns of the file";

impl Table {
    /// `(file, columns, declarations) -> (table, notes)`: the table that the file of
    /// `reader` holds, or its columns `columns`, as [`super::Table::select()`]
    /// orders them; no cell of another column is read. A selection without a column
    /// that the file's type requires is a raven.
    ///
    /// The table is made under the declarations of `docs` where they declare its type
    /// as the file does ([`crate::r8d::Contents::declared_alike()`]), and otherwise
    /// under those of the file, so that [`Table::with_registered_type()`] refuses it
    /// with what differs. It is checked whole under them, its cells, its rules, and
    /// its facts. A column of texts keeps the codes of the file where they take less
    /// memory ([`TextColumn::from_dictionary()`]).
    ///
    /// The notes hold the rules that read a column left out, and the change of
    /// type. The refusals: a value of another type than a table (`r8d_not_table`),
    /// a name that no column has or that `columns` repeats, a damaged file, or a
    /// date or a date-time that is not whole, at its row, the problems of the table
    /// (`value_problems`), and the memory of the columns.
    pub fn from_file<S: Read + Seek>(
        reader: &mut Reader<S>,
        columns: Option<&[&str]>,
        docs: &Snapshot,
    ) -> Result<(Table, Notes), Error> {
        let q = &reader.contents().type_name.clone();
        let refused = |why: TableError| why.of_named(READS, q, None);
        let taken = taken(reader.contents(), columns, docs, ExtractCall::Read).map_err(refused)?;
        let rows = taken.table.rows as usize;
        let (order, taken) = (taken.order, taken.made);
        let read = order.iter().map(|&k| column(reader.column(k), rows));
        let columns = read.collect::<Result<Vec<_>, _>>().map_err(refused)?;
        let made = taken.of_columns(rows, columns).map_err(refused)?;
        let notes = Notes {
            rules_dropped: taken.rules_dropped,
            type_changed: taken.type_changed,
            ..checked(&made, &taken.of, READS)?
        };
        Ok((made, notes.of(q)))
    }

    /// `(contents, columns, declarations) -> table`: the table that
    /// [`Table::from_file()`] gives of a file with the footer `contents`, or that a
    /// descriptor with them describes, without its rows: its columns, their types and
    /// facts, and its rules. No cell is read. An open factor has no levels, and an open
    /// date-time no zone, since the cells hold them.
    pub fn without_rows(
        contents: &Contents,
        columns: Option<&[&str]>,
        docs: &Snapshot,
    ) -> Result<Table, Error> {
        let refused = |why: TableError| why.of_named(READS, &contents.type_name, None);
        let taken = taken(contents, columns, docs, ExtractCall::Read).map_err(refused)?;
        let columns = taken.order.iter().map(|&k| {
            let c = &taken.table.columns[k];
            empty_column(c.form.kind, &c.ty)
        });
        let columns = columns.collect::<Result<Vec<_>, _>>().map_err(refused)?;
        taken.made.of_columns(0, columns).map_err(refused)
    }

    /// `(descriptor, names, described, rows, columns, declarations, settings) -> (table,
    /// notes)`: the table that `d` describes, of the cells `columns` that a table file
    /// holds under `names`, each read as [`Descriptor::declared_columns()`] declares it.
    /// With [`DescribedPart::is_part`], `names` are some of the columns described, and the
    /// result is what [`super::Table::select()`] gives of the whole table, with its notes.
    /// With [`DescribedPart::rows_of`], `columns` hold some of its rows: the digests, each of a
    /// whole column, are left unchecked, and the rules are checked over the rows given.
    ///
    /// The table has the type, the facts, and the rules of the descriptor, under the
    /// declarations of `docs` or the descriptor's own, as [`Table::from_file()`]
    /// chooses them, and is checked whole. The refusals: other names or another
    /// number of rows than the descriptor's (`descriptor_columns`,
    /// `descriptor_rows`), cells of another digest (`descriptor_cells`), and the
    /// problems of the table (`value_problems`).
    pub fn from_descriptor(
        d: &Descriptor,
        names: &[&str],
        described: DescribedPart,
        rows: usize,
        columns: Vec<OwnedColumn>,
        docs: &Snapshot,
        settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        const READS: Option<&str> = Some("R8::read_table");
        let q = &d.contents().type_name;
        let refused = |why: TableError| why.of_named(READS, q, None);
        let DescribedPart { is_part, rows_of } = described;
        let rows_read = rows_of.unwrap_or(rows as u64);
        let shape = match is_part {
            true => d.check_rows(rows_read),
            false => d.check_shape(names, rows_read),
        };
        shape.map_err(|e| refused(e.into()))?;
        let asked = is_part.then_some(names);
        let taken = taken(d.contents(), asked, docs, ExtractCall::ReadTable).map_err(refused)?;
        // The columns in the order of the result, which declared columns begin.
        let columns = match is_part {
            true => {
                let mut given: HashMap<&str, OwnedColumn> =
                    names.iter().copied().zip(columns).collect();
                let of = |&k: &usize| given.remove(&*taken.table.columns[k].name);
                taken.order.iter().filter_map(of).collect()
            }
            false => columns,
        };
        let taken = taken.made;
        let made = taken.of_columns(rows, columns).map_err(refused)?;
        if rows_of.is_none() {
            let cells = OwnedView::new(&made);
            d.check_cells(cells, taken.of.name(), &taken.of, settings.threads)
                .map_err(|e| refused(e.into()))?;
        }
        let notes = Notes {
            rules_dropped: taken.rules_dropped,
            type_changed: taken.type_changed,
            ..checked(&made, &taken.of, READS)?
        };
        Ok((made, notes.of(q)))
    }
}

/// What the cells given to [`Table::from_descriptor()`] are of the table described.
#[derive(Debug, Clone, Copy, Default)]
pub struct DescribedPart {
    /// The columns are some of those described.
    pub is_part: bool,
    /// The number of rows of the file, where the cells are of some of its rows.
    pub rows_of: Option<u64>,
}

/// The function that a refusal of a `.r8d` file names.
const READS: Option<&str> = Some("R8::read");

/// The columns that a read takes of the table `table` of a file, at `order` there.
struct Taken<'c> {
    table: &'c TableContents,
    order: Vec<usize>,
    made: Made,
}

/// The table of the columns that a read takes, without the columns.
struct Made {
    of: TableType,
    names: Arc<ColumnNames>,
    meta: Arc<TableMetadata>,
    rules_dropped: Option<RulesDropped>,
    type_changed: Option<TypeChanged>,
}

impl Made {
    fn of_columns(&self, rows: usize, columns: Vec<OwnedColumn>) -> Result<Table, TableError> {
        let (names, meta) = (self.names.clone(), self.meta.clone());
        let def = &self.of.def().columns;
        Table::of_type(Some(self.of.clone()), def, rows, names, columns, meta)
            .map_err(TableError::Parts)
    }
}

/// The columns `asked`, every one where `None`, of the table that `contents` states, for
/// the read `call`.
fn taken<'c>(
    contents: &'c Contents,
    asked: Option<&[&str]>,
    docs: &Snapshot,
    call: ExtractCall,
) -> Result<Taken<'c>, TableError> {
    let q = &contents.type_name;
    let (TypeDef::Table(def), Some(table)) = (contents.def(), &contents.table) else {
        return Err(R8dError::NotTable(q.clone()).into());
    };
    let names: ColumnNames = table.columns.iter().map(|c| c.name.as_str()).collect();
    let at = match asked {
        Some(asked) => columns_at(&names, asked, "columns")?,
        None => (0..names.len()).collect(),
    };
    let Extracted {
        columns: order,
        keeps_columns,
        keeps_type,
        meta,
        rules_dropped,
        type_changed,
        ..
    } = extract(
        def,
        q,
        TableType::raven(),
        &table.metadata,
        &|name| names.find(name).first(),
        &|i| Cow::Borrowed(names.get(i)),
        &at,
        Rows::Every,
        call,
    )
    .expect("the type of a raven finds itself");
    let of = match keeps_type {
        true => declared(contents, docs)?,
        false => TableType::raven().clone(),
    };
    let names = match keeps_columns {
        true => names,
        false => order.iter().map(|&k| names.get(k)).collect(),
    };
    Ok(Taken {
        table,
        order,
        made: Made {
            of,
            names: Arc::new(names),
            meta: Arc::new(meta.into_owned()),
            rules_dropped,
            type_changed,
        },
    })
}

/// A column of the kind `kind` and the type `ty` without a cell.
fn empty_column(kind: ColumnKind, ty: &FieldType) -> Result<OwnedColumn, TableError> {
    let ty = inner(ty);
    let mut out = ColumnBuilder::with_capacity(kind, 0, READ)?;
    match &mut out {
        ColumnBuilder::DateTime { zone, .. } => {
            if let FieldType::Posixct { zone: stated, .. } = ty {
                *zone = stated.as_deref().map(Arc::from);
            }
        }
        ColumnBuilder::Factor { levels, .. } => {
            let stated = ty.factor_parts().and_then(|(levels, _)| levels);
            *levels = stated.map(Into::into).unwrap_or_default();
        }
        _ => {}
    }
    Ok(out.finish()?)
}

/// The type of the table that `contents` states: that of `docs` where they declare it
/// as the contents do, and that of the contents otherwise.
fn declared(contents: &Contents, docs: &Snapshot) -> Result<TableType, TableError> {
    let q = &contents.type_name;
    let hash = |q: &QualifiedName| match docs.find_table_type(q) {
        Some(of) => of.hash(),
        None => declaration_hash(q, docs),
    };
    let of = if contents.declared_alike(docs, hash) {
        docs.find_table_type(q)
    } else {
        Snapshot::new(Arc::new(contents.lookup.clone())).find_table_type(q)
    };
    of.ok_or_else(|| ValueError::unknown_type(String::new(), q).into())
}

/// The notes of the whole check of `made` under `of`, or its problems, as those of the
/// function `reads`.
fn checked(made: &Table, of: &TableType, reads: Option<&'static str>) -> Result<Notes, Error> {
    let (view, cache) = (OwnedView::new(made), &mut RuleCache::new());
    let found = check_access(view, of.name(), of, cache, Options::default());
    if !found.errors.is_empty() {
        return Err(TableError::Invalid(found.errors).of_type(reads, of));
    }
    Ok(Notes {
        changes: found.changes,
        ..Notes::default()
    })
}

impl Table {
    /// The table of the type `of`, `None` for that of a field that declares its columns,
    /// from the columns that a file holds, each of its type in `declared`; no cell is read.
    pub(crate) fn of_file(
        of: Option<TableType>,
        declared: &[ColumnDef],
        rows: usize,
        names: Arc<ColumnNames>,
        columns: Vec<OwnedColumn>,
        metadata: Arc<TableMetadata>,
    ) -> Result<Table, Error> {
        let made = Table::of_type(of, declared, rows, names, columns, metadata);
        Ok(made.map_err(TableError::Parts)?)
    }
}

/// [`column()`] for the value of another type than a table.
pub(crate) fn file_column(cells: Cells<'_>, rows: usize) -> Result<OwnedColumn, Error> {
    Ok(column(cells, rows)?)
}

/// The `rows` cells of a column of a file in the storage of its kind.
fn column(cells: Cells<'_>, rows: usize) -> Result<OwnedColumn, TableError> {
    let (ty, kind, buffer) = (cells.ty(), cells.form().kind, cells.buffer());
    if buffer == Buffer::Texts {
        let codes = try_vec(rows, 0, READ)?;
        let made = cells.dictionary_into(codes, |codes, texts| {
            TextColumn::from_dictionary(codes, texts)
        })?;
        return Ok(OwnedColumn::Character(made));
    }
    let mut out = ColumnBuilder::with_capacity(kind, rows, READ)?;
    match &mut out {
        ColumnBuilder::Logical(x) => {
            x.resize(rows, 0);
            cells.logicals(x, |v| v.map_or(i32::MIN, i32::from))?;
        }
        ColumnBuilder::Integer(x) => {
            x.resize(rows, 0);
            cells.i32s(x)?;
        }
        ColumnBuilder::Double(x) => {
            x.resize(rows, 0.0);
            cells.f64s(x)?;
        }
        ColumnBuilder::Character(_) => unreachable!("a column of texts has a buffer of texts"),
        ColumnBuilder::Date(x) => {
            x.resize(rows, 0);
            cells.days(x)?;
        }
        ColumnBuilder::DateTime { cells: x, zone } => {
            x.resize(rows, 0);
            let open = cells.micros(x)?;
            *zone = match ty {
                FieldType::Posixct { zone, .. } => zone.as_deref().map(Arc::from),
                _ => open.filter(|z| !z.is_empty()).map(Arc::from),
            };
        }
        ColumnBuilder::CivilDatetime(x) => {
            x.resize(rows, 0);
            cells.i64s(x, |v| v.unwrap_or(i64::MIN))?;
        }
        ColumnBuilder::Factor { codes, levels, .. } => {
            codes.resize(rows, 0);
            *levels = if buffer == Buffer::Levels {
                let read = cells.dictionary(codes)?;
                read.into_iter().map(String::into_boxed_str).collect()
            } else {
                cells.i32s(codes)?;
                let stated = ty.factor_parts().and_then(|(levels, _)| levels);
                stated.expect("the levels of a fixed factor").into()
            };
        }
    }
    Ok(out.finish()?)
}

#[cfg(test)]
mod tests;
