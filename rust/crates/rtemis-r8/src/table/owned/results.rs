//! The tables that the core's operations give over the tables that it owns.

use std::collections::HashMap;
use std::sync::Arc;

use super::host::NEW;
use super::table::{agrees, difference, share_levels};
use super::{
    ArcSlice, ColumnNames, DateTimeColumn, FactorColumn, LogicalColumn, OwnedColumn, Table,
};
use super::{OwnedView, TableError, TextBuilder, TextColumn};
use crate::abi::NA_DOUBLE_BITS;
use crate::access::{ColumnFacts, Form, is_na_real};
use crate::ir::build::with_missing;
use crate::ir::{ColumnDef, FieldType};
use crate::memory::{MemoryRefusal, try_collect, try_vec};
use crate::metadata::{ColumnKind, Distinct, TableMetadata, column_order, is_default};
use crate::name_index::NameIndex;
use crate::problem::{Held, Problem, Segment};
use crate::rules::NoLookup;
use crate::rules::calc::{COMPUTED, Computed, Data};
use crate::table::assign::{Assigned, Source};
use crate::table::part::{Part, PartChecked};
use crate::table_type::TableType;
use crate::validate::{Change, ERROR_LIMIT, Options, RuleCache, ValueError, check_column};

impl OwnedColumn {
    /// The column `name` that an expression computes, `c`, in its zone and in the
    /// storage of `ty`, the type that the call states for it, or of its own kind
    /// where the call states none. Integers become doubles, whole doubles integers,
    /// and texts the levels of a factor that states them; each cell is then valid
    /// under `ty`, a missing one only where `ty` takes it, or within the limits of
    /// its kind. The refusal is that of its memory, or of a cell or a kind that the
    /// type does not take; it withholds each cell found where the column is
    /// `sensitive`. The doubles of a column of doubles are taken without a copy. A
    /// column whose cells the host's buffer holds is refused
    /// (`value_problems_argument`).
    pub(super) fn from_computed(
        c: Computed,
        name: &str,
        ty: Option<&FieldType>,
        sensitive: bool,
    ) -> Result<OwnedColumn, TableError> {
        let data = c.data.ok_or_else(|| {
            TableError::Parts(format!("a buffer of the host holds the cells of `{name}`"))
        })?;
        let own = OwnedColumn::of_data(data, c.zone, c.levels, name)?;
        let Some(ty) = ty else {
            limits(&own, name, sensitive)?;
            return Ok(own);
        };
        checked(&own, name, ty, false, sensitive)?;
        match agrees(&own, Some(ty)) {
            true => Ok(own),
            false => stored_as(&own, name, ty, COMPUTED),
        }
    }

    /// The column of the computed cells `data`, named `name`, in the storage of
    /// their kind, date-times in the zone `zone`, and strings among the names `levels`, an
    /// ordered factor of them; or the refusal of its memory, or of the first dates beyond an
    /// `i32`. The limits of the kind are not checked.
    pub(super) fn of_data(
        data: Data,
        zone: Option<Box<str>>,
        levels: Option<&[&str]>,
        name: &str,
    ) -> Result<OwnedColumn, TableError> {
        fn cells<T, R>(
            x: Vec<Option<T>>,
            missing: R,
            to: impl Fn(T) -> R,
        ) -> Result<ArcSlice<R>, MemoryRefusal>
        where
            R: Copy,
        {
            let read = |v: Option<T>| v.map_or(missing, &to);
            Ok(try_collect(x.into_iter().map(read), COMPUTED)?.into())
        }
        // `i32::MIN` marks a missing cell.
        let day = |d: i64| i32::try_from(d).ok().filter(|&d| d != i32::MIN);
        Ok(match data {
            Data::Logical(x) => {
                OwnedColumn::Logical(LogicalColumn::of_kernel(cells(x, i32::MIN, i32::from)?))
            }
            Data::Integer(x) => OwnedColumn::Integer(cells(x, i32::MIN, |v| v)?),
            Data::Double(x) => OwnedColumn::Double(x.into()),
            Data::Character(x) => match levels {
                Some(levels) => {
                    let code = |text: String| {
                        let at = levels.iter().position(|l| *l == text);
                        at.expect("one of the names") as i32 + 1
                    };
                    let names = levels.iter().map(|&l| l.into()).collect();
                    let codes = cells(x, i32::MIN, code)?;
                    OwnedColumn::Factor(FactorColumn::of_kernel(codes, names, true))
                }
                None => OwnedColumn::Character(texts(&x)?),
            },
            Data::Date(x) => {
                let beyond = |d: &Option<i64>| d.is_some_and(|d| day(d).is_none());
                let at = x.iter().enumerate().filter(|(_, d)| beyond(d));
                let out: Vec<_> = at
                    .map(|(i, _)| date_range(name, i))
                    .take(ERROR_LIMIT)
                    .collect();
                if !out.is_empty() {
                    return Err(TableError::Invalid(out));
                }
                OwnedColumn::Date(cells(x, i32::MIN, |d| day(d).unwrap_or(i32::MIN))?)
            }
            Data::DateTime(x) => OwnedColumn::DateTime(DateTimeColumn::of_kernel(
                cells(x, i64::MIN, |v| v)?,
                zone.map(Arc::from),
            )),
            Data::Civil(x) => OwnedColumn::CivilDatetime(cells(x, i64::MIN, |v| v)?),
        })
    }
}

/// The problem of a date outside the years 0000 to 9999 at the cell `i` of the
/// column `name`, as the validator states it.
fn date_range(name: &str, i: usize) -> ValueError {
    let form = Form::problem("invalid_date", Problem::DateRange, None);
    let cell = Segment::Element(i as u64, Held::Unboxed);
    ValueError::of_form(form, vec![Segment::Column(name.into()), cell])
}

/// The first problems of the cells of `x`, the column `name`, beyond the limits
/// that every type of its kind has ([`OwnedColumn::within_limits()`]).
pub(super) fn limits(x: &OwnedColumn, name: &str, sensitive: bool) -> Result<(), TableError> {
    if x.within_limits() {
        return Ok(());
    }
    let ty = match x {
        OwnedColumn::DateTime(t) => with_missing(
            FieldType::Posixct {
                zone: t.zone().map(Box::from),
                round_to_microsecond: false,
            },
            true,
        ),
        _ => x
            .kind()
            .default_type()
            .expect("the type of a kind with limits"),
    };
    validated(x, name, &ty, false, sensitive).map(|_| ())
}

/// The changes of storage that the type `ty` makes to the cells of `x`, given
/// for the column `name`, as the validator states them
/// ([`crate::validate::Change`]), or its first problems, which withhold each
/// cell found where the column is `sensitive`; `unique` as the column declares.
pub(super) fn checked(
    x: &OwnedColumn,
    name: &str,
    ty: &FieldType,
    unique: bool,
    sensitive: bool,
) -> Result<Vec<Change>, TableError> {
    // The default type of a kind has the limits of the kind alone.
    if !unique && is_default(ty) && agrees(x, Some(ty)) && x.within_limits() {
        return Ok(Vec::new());
    }
    validated(x, name, ty, unique, sensitive)
}

/// [`checked()`] by the validator, which reads the cells.
fn validated(
    x: &OwnedColumn,
    name: &str,
    ty: &FieldType,
    unique: bool,
    sensitive: bool,
) -> Result<Vec<Change>, TableError> {
    let options = Options {
        sensitive,
        ..Options::default()
    };
    // A column's type names no other type.
    let (cells, rows) = (OwnedView::of_column(x), x.len() as u64);
    let (lookup, cache, limit) = (&NoLookup, &mut RuleCache::new(), ERROR_LIMIT);
    let found = check_column(name, ty, unique, cells, rows, lookup, cache, limit, options);
    match found.errors {
        e if e.is_empty() => Ok(found.changes),
        e => Err(TableError::Invalid(e)),
    }
}

/// The columns of `columns` at the positions of `taken`, which `checked` holds
/// valid under their declarations there, stored as those state, without a second
/// read of a cell that keeps its storage; the changes of storage, or the refusal
/// of the memory of a new column.
pub(super) fn store_checked(
    columns: &mut [OwnedColumn],
    taken: &[(usize, &ColumnDef)],
    checked: PartChecked,
) -> Result<Vec<Change>, TableError> {
    store(columns, taken)?;
    Ok(checked.into_changes())
}

/// Stores each valid column of `columns` at a position of `taken` as its
/// declaration there states.
fn store(columns: &mut [OwnedColumn], taken: &[(usize, &ColumnDef)]) -> Result<(), TableError> {
    for &(i, c) in taken {
        if !agrees(&columns[i], Some(&c.ty)) {
            columns[i] = stored_as(&columns[i], c.name.as_str(), &c.ty, NEW)?;
        }
    }
    Ok(())
}

/// The columns of the part `part` of a call's result, of `rows` rows, as a table
/// of no type: `column` gives the name of the column at a place of the part, its
/// cells, and the type that it stores, which one that the part declares does not.
pub(super) fn part_table<'t>(
    part: &Part,
    rows: usize,
    column: impl Fn(usize) -> (&'t str, &'t OwnedColumn, Option<&'t FieldType>),
) -> Table {
    let declared = &part.declared;
    let index = NameIndex::new(declared.len());
    let count = part.columns.len();
    let mut stored = TableMetadata::builder(count);
    let (mut names, mut columns) = (Vec::with_capacity(count), Vec::with_capacity(count));
    for (name, cells, ty) in (0..count).map(column) {
        let own = index.find(name, |d| declared[d].name.as_str()).first();
        let ty = ty.filter(|_| own.is_none()).cloned();
        stored.push(ty, ColumnFacts::default());
        names.push(name);
        columns.push(cells.clone());
    }
    let metadata = part.meta.clone().unwrap_or_else(|| stored.finish());
    Table::of_part(rows, names.into_iter().collect(), columns, metadata)
}

/// The table that `assigned` describes, of `rows` rows, of the type of `x`: the
/// columns that it leaves are those of `x`, shared, and each other one is that of
/// `given`, which `store` puts in the storage of its declaration in the part of
/// the result. `store` takes the columns of the result, and the position of each
/// given one with its declaration.
pub(super) fn assembled<T>(
    x: &Table,
    assigned: Assigned<'_>,
    rows: usize,
    given: &[(&str, OwnedColumn)],
    store: impl FnOnce(&mut [OwnedColumn], &[(usize, &ColumnDef)]) -> Result<T, TableError>,
) -> Result<(Table, T), TableError> {
    // The declarations of the part name each given column that has a type.
    let declared = &assigned.part.declared;
    let index = NameIndex::new(declared.len());
    let (mut names, mut columns, mut taken) = (Vec::new(), Vec::new(), Vec::new());
    for (k, source) in assigned.columns.iter().enumerate() {
        let (name, column) = match *source {
            Source::X(i) => (x.names().get(i), &x.columns()[i]),
            Source::Given(j) => {
                let found = index.find(given[j].0, |d| declared[d].name.as_str());
                taken.extend(found.first().map(|d| (k, &declared[d])));
                (given[j].0, &given[j].1)
            }
        };
        names.push(name);
        columns.push(column.clone());
    }
    let stored = store(&mut columns, &taken)?;
    if assigned.keeps_identity {
        share_levels(&mut columns);
        return Ok((x.with_rows(rows, columns, Distinct::Checked), stored));
    }
    let meta = assigned.meta.into_owned();
    let made = table(Some(x), rows, names.into_iter(), columns, meta);
    Ok((made, stored))
}

/// The table of the type `to` that a conversion of `x` gives, whose
/// metadata is `meta` in the order of the columns of `x`, and whose declared
/// columns `store` puts in the storage of their declarations: it takes the columns
/// of the result, and the position of each one to store with its declaration, those
/// that `cells` marks by their positions in `x` among them.
pub(super) fn converted_as(
    x: &Table,
    meta: &TableMetadata,
    cells: &[bool],
    to: &TableType,
    store: impl FnOnce(&mut [OwnedColumn], &[(usize, &ColumnDef)]) -> Result<Vec<Change>, TableError>,
) -> Result<(Table, Vec<Change>), TableError> {
    let to_def = to.def();
    let names: Vec<&str> = x.names().iter().collect();
    let order = column_order(&to_def.columns, &names);
    let mut columns: Vec<_> = order.iter().map(|&i| x.columns()[i].clone()).collect();
    let index = NameIndex::new(to_def.columns.len());
    let mut taken = Vec::new();
    for (k, &i) in order.iter().enumerate() {
        let found = index.find(names[i], |j| to_def.columns[j].name.as_str());
        let declared = found.first().map(|j| &to_def.columns[j]);
        let stored = |c: &&ColumnDef| cells[i] || !agrees(&columns[k], Some(&c.ty));
        taken.extend(declared.filter(stored).map(|c| (k, c)));
    }
    let changes = store(&mut columns, &taken)?;
    let made = Table::of_type(
        Some(to.clone()),
        &to_def.columns,
        x.rows(),
        Arc::new(order.iter().map(|&i| names[i]).collect()),
        columns,
        Arc::new(
            meta.gather(&order)
                .keep_unique(meta, |k| Some(order[k]), Distinct::RowsOnce),
        ),
    );
    Ok((made.unwrap_or_else(|why| panic!("{why}")), changes))
}

/// The column `x`, named `name`, whose cells are valid under `ty` ([`checked()`]), in the
/// storage of `ty`: integers as doubles, whole doubles as integers, texts, and the
/// codes of other levels, as the codes of a factor whose levels `ty` states,
/// date-times in its zone at the same instants, and logicals, all missing, as the
/// missing cells of any other kind; or the refusal of its memory, the part `what`
/// of the call's, or of a type of another form (`column_type`).
pub(super) fn stored_as(
    x: &OwnedColumn,
    name: &str,
    ty: &FieldType,
    what: &'static str,
) -> Result<OwnedColumn, TableError> {
    let ty = ty.split_missing().0;
    Ok(match (x, &*ty) {
        (OwnedColumn::Integer(x), FieldType::Double(_)) => {
            let double = |&v: &i32| match v {
                i32::MIN => f64::from_bits(NA_DOUBLE_BITS),
                v => f64::from(v),
            };
            OwnedColumn::Double(try_collect(x.iter().map(double), what)?.into())
        }
        (OwnedColumn::Double(x), FieldType::Integer(_)) => {
            let integer = |&v: &f64| if is_na_real(v) { i32::MIN } else { v as i32 };
            OwnedColumn::Integer(try_collect(x.iter().map(integer), what)?.into())
        }
        (
            OwnedColumn::Character(x),
            FieldType::Factor {
                levels, ordered, ..
            },
        ) => {
            let codes: HashMap<&str, i32> = levels.iter().map(|l| &**l).zip(1..).collect();
            let code = |t: Option<&str>| t.map_or(i32::MIN, |t| codes[t]);
            let cells = try_collect(x.iter().map(code), what)?.into();
            let levels = levels.iter().cloned().collect();
            OwnedColumn::Factor(FactorColumn::of_kernel(cells, levels, *ordered))
        }
        (
            OwnedColumn::Factor(x),
            FieldType::Factor {
                levels, ordered, ..
            },
        ) if x.is_ordered() == *ordered => {
            // A level that the type lacks is one that no cell holds.
            let codes: HashMap<&str, i32> = levels.iter().map(|l| &**l).zip(1..).collect();
            let own = x.levels().iter();
            let own: Vec<_> = own.map(|l| codes.get(&**l).copied()).collect();
            let code = |&c: &i32| match c {
                i32::MIN => i32::MIN,
                c => own[c as usize - 1].expect("a cell of a declared level"),
            };
            let cells = try_collect(x.codes().iter().map(code), what)?.into();
            let levels = levels.iter().cloned().collect();
            OwnedColumn::Factor(FactorColumn::of_kernel(cells, levels, *ordered))
        }
        (OwnedColumn::DateTime(x), FieldType::Posixct { zone, .. }) => {
            let zone = zone.as_deref().map(Arc::from);
            OwnedColumn::DateTime(DateTimeColumn::of_kernel(x.cells().clone(), zone))
        }
        (OwnedColumn::Logical(x), ty) if x.all_missing() && ColumnKind::of(ty).is_some() => {
            missing(ty, x.cells().len(), what)?
        }
        _ => {
            let form = Form::new("column_type", difference(name, x, Some(&ty)));
            return Err(ValueError::of_form(form, vec![Segment::Column(name.into())]).into());
        }
    })
}

/// The column of `n` missing cells in the storage of `ty`, a type of a column
/// other than an open factor's, without its missing value.
pub(super) fn missing(
    ty: &FieldType,
    n: usize,
    what: &'static str,
) -> Result<OwnedColumn, TableError> {
    let i32s = || try_vec(n, i32::MIN, what).map(ArcSlice::from);
    let i64s = || try_vec(n, i64::MIN, what).map(ArcSlice::from);
    Ok(match ty {
        FieldType::Integer(_) => OwnedColumn::Integer(i32s()?),
        FieldType::Double(_) => {
            OwnedColumn::Double(try_vec(n, f64::from_bits(NA_DOUBLE_BITS), what)?.into())
        }
        FieldType::Character(_) => {
            let mut out = TextBuilder::with_capacity(n, what)?;
            (0..n).for_each(|_| out.push_missing());
            OwnedColumn::Character(out.finish()?)
        }
        FieldType::Date => OwnedColumn::Date(i32s()?),
        FieldType::Posixct { zone, .. } => {
            let zone = zone.as_deref().map(Arc::from);
            OwnedColumn::DateTime(DateTimeColumn::of_kernel(i64s()?, zone))
        }
        FieldType::PosixctOpen { .. } => {
            OwnedColumn::DateTime(DateTimeColumn::of_kernel(i64s()?, None))
        }
        FieldType::CivilDatetime => OwnedColumn::CivilDatetime(i64s()?),
        FieldType::Factor {
            levels, ordered, ..
        } => {
            let levels = levels.iter().cloned().collect();
            OwnedColumn::Factor(FactorColumn::of_kernel(i32s()?, levels, *ordered))
        }
        _ => OwnedColumn::Logical(LogicalColumn::of_kernel(i32s()?)),
    })
}

/// The column of the texts `x`, whose bytes are reserved first.
fn texts(x: &[Option<String>]) -> Result<TextColumn, MemoryRefusal> {
    let mut out = TextBuilder::with_capacity(x.len(), COMPUTED)?;
    let bytes = x.iter().flatten().map(|t| t.len() as u64).sum();
    out.reserve_bytes(bytes, COMPUTED)?;
    x.iter().for_each(|t| out.push_cell(t.as_deref()));
    out.finish()
}

/// The table of `columns` named `names`, a raven, which names each column's
/// type in `metadata` alone, or a table of the type of `like`.
///
/// # Panics
///
/// Panics where the parts disagree ([`Table::of_parts()`]): the operation that
/// gives them states each column's type from the column that it takes.
pub(super) fn table<'n>(
    like: Option<&Table>,
    rows: usize,
    names: impl Iterator<Item = &'n str>,
    columns: Vec<OwnedColumn>,
    metadata: TableMetadata,
) -> Table {
    let (of, declared): (_, &[ColumnDef]) = match like {
        Some(x) => (x.table_type(), &x.def().columns),
        None => (TableType::raven(), &[]),
    };
    let names = Arc::new(names.collect::<ColumnNames>());
    let made = Table::of_type(
        Some(of.clone()),
        declared,
        rows,
        names,
        columns,
        Arc::new(metadata),
    );
    made.unwrap_or_else(|why| panic!("{why}"))
}

#[cfg(test)]
mod tests;
