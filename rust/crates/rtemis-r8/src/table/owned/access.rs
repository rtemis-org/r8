//! The table and the column of the core from a host's value.

use std::collections::HashMap;
use std::sync::Arc;

use super::table::agrees;
use super::{ColumnBuilder, ColumnNames, Error, Notes, OwnedColumn, Table, TableError, TextColumn};
use crate::abi::NA_DOUBLE_BITS;
use crate::access::{Access, Form, HostZone, Read, column_type};
use crate::compiled::Snapshot;
use crate::ir::{ColumnDef, FieldType};
use crate::memory::try_collect;
use crate::metadata::{ColumnKind, Distinct, column_order};
use crate::name::QualifiedName;
use crate::name_index::NameIndex;
use crate::problem::ValueKind;
use crate::table_type::TableType;
use crate::validate::{Options, RuleCache, ValueError, check_access};
use crate::value::Cell;

/// The part of a call's memory that the columns of a host's value take.
const COPIED: &str = "the columns of the table";

/// The problem `form` of a value at its root.
fn at_root(form: Form) -> TableError {
    ValueError::of_form(form, Vec::new()).into()
}

impl Table {
    /// `(value, type) -> (table, notes)`: the table of the type `ty` of `docs`
    /// that a host's value `v` holds, copied into the memory of the core, its
    /// declared columns first, with the changes of storage that the type makes to
    /// it in the notes. The value is checked whole first, as [`check_access()`] checks it
    /// under `options`: its cells, its rules, and its facts. The parts of
    /// a table, read by their view, take the type so.
    ///
    /// The refusals: the problems of the value (`value_problems`), a type that
    /// `docs` does not hold among them (`unknown_type`) and one that is no table
    /// type (`type_mismatch`), and the memory of the columns.
    pub fn from_access<'a, A: Access<'a>>(
        v: A,
        ty: &QualifiedName,
        docs: &Snapshot,
        options: Options,
    ) -> Result<(Table, Notes), Error> {
        let refused = |why: TableError| why.of_named(None, ty, docs.find_table_type(ty));
        let found = check_access(v, ty, docs, &mut RuleCache::new(), options);
        if !found.errors.is_empty() {
            return Err(refused(TableError::Invalid(found.errors)));
        }
        let Some(of) = docs.find_table_type(ty) else {
            let found = format!("a value of `{ty}`");
            let form = Form::mismatch(ValueKind::Table, None, &found);
            return Err(refused(at_root(form)));
        };
        let def = of.def();
        let made = Table::copied(v, Some(of.clone()), &def.columns, def.open);
        let made = made.map_err(refused)?;
        let notes = Notes {
            changes: found.changes,
            ..Notes::default()
        };
        Ok((made, notes.of(ty)))
    }

    /// `(value, type, columns) -> table`: the table that `v` holds, a value of a type
    /// that declares `declared`, or of the field type of an anonymous table where `of` is
    /// `None`, which a check has accepted: its declared columns first, each in the storage
    /// of its type.
    pub(crate) fn copied<'a, A: Access<'a>>(
        v: A,
        of: Option<TableType>,
        declared: &[ColumnDef],
        open: bool,
    ) -> Result<Table, TableError> {
        let table = v.table(declared, open).map_err(at_root)?;
        let meta = v.table_metadata(declared, &table).map_err(at_root)?;
        let names: Vec<&str> = table.columns.iter().map(|(n, _)| &**n).collect();
        let order = column_order(declared, &names);
        let rows = table.rows as usize;
        let mut columns = Vec::with_capacity(order.len());
        let index = NameIndex::new(declared.len());
        for &i in &order {
            let (name, cells) = (names[i], table.columns[i].1);
            let own = index.find(name, |j| declared[j].name.as_str());
            let own = own.first().map(|j| &declared[j].ty);
            let held = column_type(&meta, i, name, own, v, cells).map_err(at_root)?;
            columns.push(OwnedColumn::from_access(cells, &held, rows)?);
        }
        let names = Arc::new(order.iter().map(|&i| names[i]).collect::<ColumnNames>());
        let kept = meta
            .gather(&order)
            .keep_unique(&meta, |k| Some(order[k]), Distinct::RowsOnce);
        let meta = Arc::new(kept);
        Table::of_type(of, declared, rows, names, columns, meta).map_err(TableError::Parts)
    }
}

impl OwnedColumn {
    /// `(cells, type, rows) -> column`: the first `rows` cells of a host's sequence
    /// in the storage of `ty`, or the first cell that has no form in it
    /// (`value_problems_argument`), or the refusal of their memory. The limits of
    /// `ty` are not checked. A factor takes the levels that `ty` states, and those
    /// of the cells under an open type; a date-time takes its zone so. A column of the
    /// core that is stored so shares its cells.
    pub fn from_access<'a, A: Access<'a>>(
        cells: A,
        ty: &FieldType,
        rows: usize,
    ) -> Result<OwnedColumn, Error> {
        let ty = &*ty.split_missing().0;
        if let Some(Cell::Column(x)) = cells.owned_cell()
            && x.len() == rows
            && agrees(&x, Some(ty))
        {
            return Ok((*x).clone());
        }
        let kind = ColumnKind::of(ty)
            .ok_or_else(|| TableError::Parts("the type is that of no column".into()))?;
        if kind == ColumnKind::Character
            && let Some((codes, texts)) = cells.text_codes().filter(|c| c.0.len() == rows)
        {
            let codes = try_collect(codes.iter().copied(), COPIED)?;
            let made = TextColumn::from_dictionary(codes, &texts)?;
            return Ok(OwnedColumn::Character(made));
        }
        let mut out = ColumnBuilder::with_capacity(kind, rows, COPIED)?;
        // The first cell without a form, and why.
        let mut failed: Option<(usize, &'static str)> = None;
        const KIND: &str = "is of another kind than the column";
        /// Adds the cells that `$each` gives to `$x`, each by `$to`, which gives
        /// `None` for one beyond the storage.
        macro_rules! put {
            ($each:ident, $x:expr, $na:expr, $to:expr) => {
                cells.$each(rows, |i, r: Read<Option<_>>| {
                    $x.push(match r {
                        Ok(None) => $na,
                        Ok(Some(v)) => $to(v).unwrap_or_else(|| {
                            failed.get_or_insert((i, "is beyond the storage of the column"));
                            $na
                        }),
                        Err(_) => {
                            failed.get_or_insert((i, KIND));
                            $na
                        }
                    })
                })
            };
        }
        let narrow = |v: i64| i32::try_from(v).ok().filter(|&v| v != i32::MIN);
        match &mut out {
            ColumnBuilder::Logical(x) => {
                put!(each_logical, x, i32::MIN, |v| Some(i32::from(v)));
            }
            ColumnBuilder::Integer(x) => match cells.i32_slice().filter(|c| c.len() == rows) {
                Some(cells) => x.extend_from_slice(cells),
                None => put!(each_integer, x, i32::MIN, narrow),
            },
            ColumnBuilder::Double(x) => match cells.f64_slice().filter(|c| c.len() == rows) {
                Some(cells) => x.extend_from_slice(cells),
                None => put!(each_double, x, f64::from_bits(NA_DOUBLE_BITS), Some),
            },
            ColumnBuilder::Character(x) => cells.each_character(rows, |i, r| match r {
                Ok(Some(t)) => x.push(&t),
                Ok(None) => x.push_missing(),
                Err(_) => {
                    failed.get_or_insert((i, KIND));
                }
            }),
            ColumnBuilder::Date(x) => put!(each_date, x, i32::MIN, narrow),
            ColumnBuilder::DateTime { cells: x, zone } => {
                put!(each_datetime, x, i64::MIN, Some);
                *zone = match ty {
                    FieldType::Posixct { zone, .. } => zone.as_deref().map(Arc::from),
                    _ => match cells.datetime_zone() {
                        Some(HostZone::Named(z)) => Some(Arc::from(&*z)),
                        _ => None,
                    },
                };
            }
            ColumnBuilder::CivilDatetime(x) => put!(each_civil_datetime, x, i64::MIN, Some),
            ColumnBuilder::Factor { codes, levels, .. } => {
                let (declared, ordered) = ty.factor_parts().expect("a factor type");
                let f = cells.factor(declared, ordered).map_err(at_root)?;
                *levels = match declared {
                    Some(l) => l.into(),
                    None => f.levels.iter().map(|l| Box::from(&**l)).collect(),
                };
                // The code of each level that the cells state among the type's.
                let codes_of: HashMap<&str, i32> = levels.iter().map(|l| &**l).zip(1..).collect();
                let place: Vec<Option<i32>> = f
                    .levels
                    .iter()
                    .map(|l| codes_of.get(&**l).copied())
                    .collect();
                f.codes.each_in(0, f.codes.len(), |i, c| {
                    let at = usize::try_from(c).ok().and_then(|c| c.checked_sub(1));
                    codes.push(match at.map(|c| place.get(c).copied().flatten()) {
                        None => i32::MIN,
                        Some(Some(code)) => code,
                        Some(None) => {
                            failed.get_or_insert((i, "has a level that the type lacks"));
                            i32::MIN
                        }
                    });
                });
            }
        }
        match failed {
            Some((i, why)) => Err(Error::from(TableError::Parts(format!(
                "the cell at index {i}, from 0, {why}"
            )))),
            None => out.finish(),
        }
    }
}

#[cfg(test)]
mod tests;
