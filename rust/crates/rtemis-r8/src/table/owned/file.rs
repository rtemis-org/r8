//! The table of the core from a `.r8d` file, and from the cells of a table file
//! with a descriptor.

use std::borrow::Cow;
use std::io::{Read, Seek};
use std::sync::Arc;

use super::extract::columns_at;
use super::{ColumnBuilder, ColumnNames, Notes, OwnedColumn, OwnedView, Settings, Table};
use super::{Error, TableError, TextColumn};
use crate::access::Form;
use crate::compiled::Snapshot;
use crate::identity::declaration_hash;
use crate::ir::{FieldType, TypeDef};
use crate::memory::try_vec;
use crate::name::QualifiedName;
use crate::problem::ValueKind;
use crate::r8d::{Buffer, Cells, Reader};
use crate::r8d::{Contents, Descriptor};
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
    /// type. The refusals: a value of another type than a table (`type_mismatch`),
    /// a name that no column has or that `columns` repeats, a damaged file, or a
    /// date or a date-time that is not whole, at its row, the problems of the table
    /// (`value_problems`), and the memory of the columns.
    pub fn from_file<S: Read + Seek>(
        reader: &mut Reader<S>,
        columns: Option<&[&str]>,
        docs: &Snapshot,
    ) -> Result<(Table, Notes), Error> {
        const READS: Option<&str> = Some("R8::read");
        let contents = reader.contents();
        let q = &contents.type_name.clone();
        let refused = |why: TableError| why.of_named(READS, q, None);
        let (TypeDef::Table(def), Some(table)) = (contents.def(), &contents.table) else {
            let found = Form::mismatch(ValueKind::Table, None, &format!("a value of `{q}`"));
            return Err(refused(ValueError::of_form(found, Vec::new()).into()));
        };
        let names: ColumnNames = table.columns.iter().map(|c| c.name.as_str()).collect();
        let at = match columns {
            Some(asked) => columns_at(&names, asked, "columns").map_err(refused)?,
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
            ExtractCall::Read,
        )
        .expect("the type of a raven finds itself");
        let of = match keeps_type {
            true => declared(contents, docs).map_err(refused)?,
            false => TableType::raven().clone(),
        };
        let rows = table.rows as usize;
        let names = match keeps_columns {
            true => names,
            false => order.iter().map(|&k| names.get(k)).collect(),
        };
        let meta = Arc::new(meta.into_owned());
        let read = order.iter().map(|&k| column(reader.column(k), rows));
        let columns = read.collect::<Result<Vec<_>, _>>().map_err(refused)?;
        let made = Table::of_type(
            Some(of.clone()),
            &of.def().columns,
            rows,
            Arc::new(names),
            columns,
            meta,
        );
        let made = made.map_err(TableError::Parts).map_err(refused)?;
        let notes = Notes {
            rules_dropped,
            type_changed,
            ..checked(&made, &of, READS)?
        };
        Ok((made, notes.of(q)))
    }

    /// `(descriptor, names, rows, columns, declarations, settings) -> (table, notes)`:
    /// the table that `d` describes, of the cells `columns` that a table file holds
    /// under `names`, each read as [`Descriptor::declared_columns()`] declares it.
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
        rows: usize,
        columns: Vec<OwnedColumn>,
        docs: &Snapshot,
        settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        const READS: Option<&str> = Some("R8::read_table");
        let q = &d.contents().type_name;
        let refused = |why: TableError| why.of_named(READS, q, None);
        d.check_shape(names, rows as u64)
            .map_err(|e| refused(e.into()))?;
        let of = declared(d.contents(), docs).map_err(refused)?;
        let names = Arc::new(names.iter().copied().collect::<ColumnNames>());
        let meta = Arc::new(d.table().metadata.clone());
        let def = &of.def().columns;
        let made = Table::of_type(Some(of.clone()), def, rows, names, columns, meta);
        let made = made.map_err(TableError::Parts).map_err(refused)?;
        d.check_cells(OwnedView::new(&made), &of, settings.threads)
            .map_err(|e| refused(e.into()))?;
        let notes = checked(&made, &of, READS)?;
        Ok((made, notes.of(q)))
    }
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

/// The `rows` cells of a column of a file in the storage of its kind.
fn column(cells: Cells<'_>, rows: usize) -> Result<OwnedColumn, TableError> {
    let (ty, kind, buffer) = (cells.ty(), cells.form().kind, cells.buffer());
    if buffer == Buffer::Texts {
        let mut codes = try_vec(rows, 0, READ)?;
        let texts = cells.dictionary(&mut codes)?;
        let made = TextColumn::from_dictionary(codes, &texts)?;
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
