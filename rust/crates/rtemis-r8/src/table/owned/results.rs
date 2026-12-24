//! The tables that the core's operations give over the tables that it owns.

use std::borrow::Cow;
use std::collections::HashMap;
use std::sync::Arc;

use super::host::{NEW, OwnedColumns, gathered, stored_bytes, unpivoted};
use super::table::{Of, agrees, difference, share_levels};
use super::{
    ArcSlice, ColumnNames, DateTimeColumn, FactorColumn, LogicalColumn, OwnedColumn, OwnedTable,
};
use super::{OwnedView, TableError, TextBuilder, TextColumn, TypedTable};
use crate::abi::NA_DOUBLE_BITS;
use crate::access::{ColumnFacts, Form, is_na_real};
use crate::compiled::Snapshot;
use crate::ir::build::with_na;
use crate::ir::{ColumnDef, FieldType, TypeDef};
use crate::memory::{Budget, MemoryRefusal, try_collect, try_vec};
use crate::metadata::{ColumnKind, TableMetadata, column_order, is_default};
use crate::name::QualifiedName;
use crate::name_index::NameIndex;
use crate::problem::{Held, Problem, Segment};
use crate::rules::calc::{Computed, Data};
use crate::rules::{NoLookup, TypeLookup};
use crate::table::assign::{Assigned, Source};
use crate::table::convert::Converted;
use crate::table::extract::{Extracted, Rows};
use crate::table::gather::{FillValue, GatherColumn, GatherPositions};
use crate::table::join::{self, Joined, MAX_ROWS, PAIRS};
use crate::table::part::{Part, PartChecked};
use crate::table::reshape::pivot::{AGGREGATES, PLACEMENT, value_fill};
use crate::table::reshape::unpivot::KEPT;
use crate::table::reshape::{Pivoted, Unpivoted};
use crate::table::summary::{Summary, SummaryColumn};
use crate::validate::{Change, ERROR_LIMIT, Options, RuleCache, ValueError, check_column};

/// The part of a call's memory that the columns of an expression take.
pub(super) const COMPUTED: &str = "the computed columns";

/// The part of a call's memory that the first row of each group takes.
const GROUPS: &str = "the rows of the groups";

impl OwnedColumn {
    /// The column `name` that an expression computes, `c`, in its zone and in
    /// the storage of `ty`, the type that the call states for it, or of its own
    /// kind where the call states none. Integers become doubles, whole doubles
    /// integers, and texts the levels of a factor that states them; each cell
    /// is then valid under `ty`, a missing one only where `ty` takes it, or
    /// within the limits of its kind. The refusal is that of its memory, or of a
    /// cell or a kind that the type does not take; it withholds each cell found where the column is `sensitive`.
    /// The doubles of a column of doubles are taken without a copy. A column whose
    /// cells the host's buffer holds is refused ([`TableError::Parts`]).
    pub fn from_computed(
        c: Computed,
        name: &str,
        ty: Option<&FieldType>,
        sensitive: bool,
    ) -> Result<OwnedColumn, TableError> {
        let data = c.data.ok_or_else(|| {
            TableError::Parts(format!("a buffer of the host holds the cells of `{name}`"))
        })?;
        let own = OwnedColumn::of_data(data, c.zone, name)?;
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
    /// their kind, date-times in the zone `zone`; or the refusal of its memory, or
    /// of the first dates beyond an `i32`. The limits of the kind are not checked.
    pub(super) fn of_data(
        data: Data,
        zone: Option<Box<str>>,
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
            Data::Character(x) => OwnedColumn::Character(texts(&x)?),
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
        OwnedColumn::DateTime(t) => with_na(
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

/// The columns of `columns` at the positions of `taken`, each held against its
/// declaration there and stored as it states; the changes of storage of all, in
/// that order; or the first problems of all, or the refusal of the memory of the
/// new columns, which `budget` admits before it makes one.
pub(super) fn store_declared(
    columns: &mut [OwnedColumn],
    taken: &[(usize, &ColumnDef)],
    budget: &Budget<'_>,
) -> Result<Vec<Change>, TableError> {
    let (mut changes, mut errors) = (Vec::new(), Vec::new());
    for &(i, c) in taken {
        match checked(&columns[i], c.name.as_str(), &c.ty, c.unique, c.sensitive) {
            Ok(made) => changes.extend(made),
            Err(TableError::Invalid(e)) => errors.extend(e),
            Err(other) => return Err(other),
        }
    }
    if !errors.is_empty() {
        errors.truncate(ERROR_LIMIT);
        return Err(TableError::Invalid(errors));
    }
    let to_store =
        |columns: &[OwnedColumn], &(i, c): &(usize, &ColumnDef)| !agrees(&columns[i], Some(&c.ty));
    let new = taken.iter().filter(|t| to_store(columns, t));
    budget.admit(
        NEW,
        new.map(|(i, c)| stored_bytes(&c.ty, columns[*i].len()))
            .sum(),
    )?;
    store(columns, taken)?;
    Ok(changes)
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
) -> OwnedTable {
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
    OwnedTable::of_part(rows, names.into_iter().collect(), columns, metadata)
}

/// The table that `assigned` describes, of `rows` rows, of the type of `x`: the
/// columns that it leaves are those of `x`, shared, and each other one is that of
/// `given`, which `store` puts in the storage of its declaration in the part of
/// the result. `store` takes the columns of the result, and the position of each
/// given one with its declaration.
pub(super) fn assembled<T>(
    x: &TypedTable<'_>,
    assigned: Assigned<'_>,
    rows: usize,
    given: &[(&str, OwnedColumn)],
    store: impl FnOnce(&mut [OwnedColumn], &[(usize, &ColumnDef)]) -> Result<T, TableError>,
) -> Result<(OwnedTable, T), TableError> {
    let (typed, x) = (x, x.table);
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
        return Ok((typed.with_rows(rows, columns), stored));
    }
    let meta = assigned.meta.into_owned();
    let made = table(Some(typed), rows, names.into_iter(), columns, meta);
    Ok((made, stored))
}

/// The table of the type `to` of `docs` that a conversion of `x` gives, whose
/// metadata is `meta` in the order of the columns of `x`, and whose declared
/// columns `store` puts in the storage of their declarations: it takes the columns
/// of the result, and the position of each one to store with its declaration, those
/// that `cells` marks by their positions in `x` among them.
pub(super) fn converted_as(
    x: &OwnedTable,
    meta: &TableMetadata,
    cells: &[bool],
    to: &QualifiedName,
    docs: &Snapshot,
    store: impl FnOnce(&mut [OwnedColumn], &[(usize, &ColumnDef)]) -> Result<Vec<Change>, TableError>,
) -> Result<(OwnedTable, Vec<Change>), TableError> {
    let (Some(TypeDef::Table(to_def)), Some(of)) = (docs.find(to), Of::registered(to, docs)) else {
        return Err(ValueError::unknown_type(String::new(), to).into());
    };
    let names: Vec<&str> = x.names().iter().collect();
    let order = column_order(to_def, &names);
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
    let made = OwnedTable::of_type(
        Some(of),
        &to_def.columns,
        x.rows(),
        Arc::new(order.iter().map(|&i| names[i]).collect()),
        columns,
        Arc::new(meta.gather(&order)),
    );
    Ok((made.unwrap_or_else(|why| panic!("{why}")), changes))
}

/// The column `x`, named `name`, whose cells are valid under `ty` ([`checked()`]), in the
/// storage of `ty`: integers as doubles, whole doubles as integers, texts as the
/// codes of a factor whose levels `ty` states, and logicals, all missing, as the
/// missing cells of any other kind; or the refusal of its memory,
/// the part `what` of the call's, or of a type of another form, such as another
/// zone (`column_type`).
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
fn missing(ty: &FieldType, n: usize, what: &'static str) -> Result<OwnedColumn, TableError> {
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
/// type in `metadata` alone, or a table of the type of `like` as its declarations
/// hold it.
///
/// # Panics
///
/// Panics where the parts disagree ([`OwnedTable::new()`]): the operation that
/// gives them states each column's type from the column that it takes.
pub(super) fn table<'n>(
    like: Option<&TypedTable<'_>>,
    rows: usize,
    names: impl Iterator<Item = &'n str>,
    columns: Vec<OwnedColumn>,
    metadata: TableMetadata,
) -> OwnedTable {
    let (of, declared): (_, &[ColumnDef]) = match like {
        Some(x) => (x.of(), &x.def.columns),
        None => (Of::Raven, &[]),
    };
    let names = Arc::new(names.collect::<ColumnNames>());
    let made = OwnedTable::of_type(Some(of), declared, rows, names, columns, Arc::new(metadata));
    made.unwrap_or_else(|why| panic!("{why}"))
}

impl OwnedTable {
    /// The rows of the table at `rows`, from 0, in that order, with its type
    /// and its metadata: the rows that a filter or a sort gives, on `threads`
    /// threads; or the refusal of their memory, which `budget` admits.
    ///
    /// # Panics
    ///
    /// Panics where a position is that of no row, and where `rows` are more than
    /// the 2,147,483,647 of a table.
    pub fn take(
        &self,
        rows: &[u32],
        budget: &Budget<'_>,
        threads: usize,
    ) -> Result<OwnedTable, MemoryRefusal> {
        let within = |&row: &u32| (row as usize) < self.rows();
        assert!(
            rows.len() as u64 <= MAX_ROWS
                && (!self.columns().is_empty() || rows.iter().all(within)),
            "a position for each of at most {MAX_ROWS} rows, each of a row"
        );
        let column = |from| GatherColumn {
            from,
            positions: GatherPositions::Rows(rows),
            fill: None,
        };
        let columns: Vec<_> = self.columns().iter().map(column).collect();
        let columns = gathered(&columns, budget, threads)?;
        Ok(self.with_rows(rows.len(), columns))
    }

    /// The rows `rows` and the columns of the extract `extracted` of `x`: what an index, a select, a drop, and a sort give, a value of
    /// the type of `x` where the extract keeps it, and a raven otherwise; or the
    /// refusal of the memory of the rows, which `budget` admits. A result of
    /// every row shares the columns of `x`.
    ///
    /// # Panics
    ///
    /// Panics where `extracted` or `rows` is of another table.
    pub fn from_extract(
        x: &TypedTable<'_>,
        extracted: Extracted<'_>,
        rows: Rows<'_>,
        budget: &Budget<'_>,
        threads: usize,
    ) -> Result<OwnedTable, MemoryRefusal> {
        let (like, x) = (extracted.keeps_type.then_some(x), x.table);
        let at = &extracted.columns;
        let kept: Vec<OwnedColumn> = at.iter().map(|&i| x.columns()[i].clone()).collect();
        let names = at.iter().map(|&i| x.names().get(i));
        let meta = extracted.meta.into_owned();
        let made = table(like, x.rows(), names, kept, meta);
        match rows {
            Rows::Every => Ok(made),
            Rows::At(rows) | Rows::Once(rows) => made.take(rows, budget, threads),
        }
    }

    /// The result `assigned` of a call that writes the columns `given`, each with
    /// its name, in `x`: a table of the type of `x` that
    /// shares the columns that the call leaves, and holds each given column at its
    /// place, stored as its declaration or the type that it takes states, with the
    /// changes of storage, from which a host words its message
    /// ([`crate::diagnostic::conversions`]). The refusal is that of
    /// the memory of the new columns, which `budget` admits, or of the given
    /// columns whose cells their types do not take.
    ///
    /// The function checks no rule: the caller holds the part `assigned.part`
    /// against its rules first, so that a table that breaks them is not made.
    ///
    /// # Panics
    ///
    /// Panics where `assigned` is of another table or of other columns, and where
    /// a given column has another number of cells than the rows of `x`.
    pub fn from_assign(
        x: &TypedTable<'_>,
        assigned: Assigned<'_>,
        given: &[(&str, OwnedColumn)],
        budget: &Budget<'_>,
    ) -> Result<(OwnedTable, Vec<Change>), TableError> {
        let rows = x.table.rows();
        let whole = given.iter().all(|(_, c)| c.len() == rows);
        assert!(whole, "a cell for each row in each given column");
        assembled(x, assigned, rows, given, |columns, taken| {
            store_declared(columns, taken, budget)
        })
    }

    /// The result `converted` of a conversion of `x` to the table type `to` of
    /// `docs`: a table of that type, its declared columns first,
    /// that shares the columns whose types follow from those of `x`, and stores
    /// every other declared column as declared, with the changes of storage of
    /// [`OwnedTable::from_assign()`]. The refusal is that of the memory of the new
    /// columns, which `budget` admits; of the columns whose cells their
    /// declarations do not take; of a type that `docs` does not hold as a table type
    /// (`unknown_type`); or of a table that lacks a required column or has
    /// one that a closed type does not admit.
    ///
    /// The function checks no rule and no unit: the caller has passed
    /// [`crate::table::part::units_refusal()`], and holds `converted.part`
    /// against its rules, so that a table that breaks them is not made.
    ///
    /// # Panics
    ///
    /// Panics where `converted` is of another table or another type.
    pub fn from_convert(
        x: &OwnedTable,
        converted: Converted,
        to: &QualifiedName,
        docs: &Snapshot,
        budget: &Budget<'_>,
    ) -> Result<(OwnedTable, Vec<Change>), TableError> {
        if converted.part.is_none() {
            return Err(TableError::Parts(format!(
                "the table lacks a column that `{to}` requires, or has one that it does not admit"
            )));
        }
        let (meta, cells) = (&converted.meta, &converted.cells);
        converted_as(x, meta, cells, to, docs, |columns, taken| {
            store_declared(columns, taken, budget)
        })
    }

    /// The result `joined` of a join of `x` and `y`: a
    /// value of the type of `x` where the join keeps it, and a raven otherwise;
    /// or the refusal of the memory of its columns, which `budget` admits
    /// beside the rows that `joined` holds. A result whose rows are those of
    /// `x` shares the columns of `x`. The call raises `memory_share` once: that
    /// of `budget` where it has one ([`Budget::share()`]), and else that of
    /// `joined`.
    pub fn from_join(
        x: &TypedTable<'_>,
        y: &OwnedTable,
        joined: Joined,
        budget: &Budget<'_>,
        threads: usize,
    ) -> Result<OwnedTable, MemoryRefusal> {
        let (like, x) = (joined.table.keeps_type.then_some(x), x.table);
        let rows = [&joined.x_rows, &joined.y_rows].into_iter().flatten();
        let budget = budget.holding(PAIRS, rows.map(|r| r.len() as u64 * 4).sum());
        let (xs, ys): (Vec<_>, Vec<_>) =
            (x.columns().iter().collect(), y.columns().iter().collect());
        let missing = FillValue::missing(&OwnedColumns::new(&budget));
        let to_gather = joined.columns_to_gather(&xs, &ys, missing);
        let mut news = gathered(&to_gather, &budget, threads)?.into_iter();
        let shared = |source: &join::Source| match source {
            join::Source::X(i) | join::Source::Key { x: i, .. } if joined.x_rows.is_none() => {
                Some(xs[*i])
            }
            _ => None,
        };
        let sources = joined.columns.iter().map(|c| shared(&c.source));
        let columns = sources
            .map(|x| {
                x.cloned()
                    .or_else(|| news.next())
                    .expect("a column of the join")
            })
            .collect();
        let names = joined.columns.iter().map(|c| c.name.as_str());
        Ok(table(like, joined.rows, names, columns, joined.table.meta))
    }

    /// The result `pivoted` of a pivot of `x`, a raven, or the refusal of the
    /// memory of its columns, which `budget` admits beside the rows and the
    /// aggregates that the call holds, with the one `memory_share` of
    /// [`OwnedTable::from_join()`]. `aggregates` holds the columns of the
    /// call's aggregates over the cells that rows give
    /// ([`crate::table::reshape::pivot::aggregate()`]) and `no_rows` those over
    /// no rows, each one cell, where a cell takes them
    /// ([`crate::table::reshape::pivot::aggregate_of_no_rows()`]), each column
    /// as [`OwnedColumn::from_computed()`] gives it for the entry's type, whose
    /// optional form `no_rows` takes ([`crate::table::join::optional()`]); both
    /// are empty for a pivot of values. `fill` is the call's `fill`, a column of
    /// one cell.
    pub fn from_pivot(
        x: &OwnedTable,
        pivoted: Pivoted,
        aggregates: &[OwnedColumn],
        no_rows: &[OwnedColumn],
        fill: Option<&OwnedColumn>,
        budget: &Budget<'_>,
        threads: usize,
    ) -> Result<OwnedTable, MemoryRefusal> {
        let budget = budget
            .holding(PLACEMENT, pivoted.held_bytes())
            .holding(AGGREGATES, aggregates.iter().map(|c| c.held_bytes()).sum());
        let over: Vec<&OwnedColumn> = aggregates.iter().collect();
        let none: Vec<&OwnedColumn> = no_rows.iter().collect();
        let host = OwnedColumns::new(&budget);
        let from = |i: usize| &x.columns()[i];
        // The level of the cell that no row gives, for an entry of a factor type.
        let level = |(entry, over): (usize, &OwnedColumn)| {
            let cell = fill.or(no_rows.get(entry))?;
            let OwnedColumn::Factor(f) = over else {
                return None;
            };
            let levels: Vec<_> = f.levels().iter().map(|l| Cow::Borrowed(&**l)).collect();
            Some(value_fill(OwnedView::of_cell(cell, 0), Some(&levels)))
        };
        let levels: Vec<_> = aggregates.iter().enumerate().map(level).collect();
        let to_gather =
            pivoted.columns_to_gather_with_levels(&from, &over, &none, fill, &levels, &host);
        let columns = gathered(&to_gather, &budget, threads)?;
        let names = pivoted.columns.iter().map(|c| c.name.as_str());
        Ok(table(None, pivoted.rows, names, columns, pivoted.meta))
    }

    /// The result `long` of an unpivot of `x`, a raven, or the refusal of the
    /// memory of its columns, which `budget` admits beside the rows kept, with
    /// the one `memory_share` of [`OwnedTable::from_join()`].
    pub fn from_unpivot(
        x: &OwnedTable,
        long: Unpivoted,
        budget: &Budget<'_>,
        threads: usize,
    ) -> Result<OwnedTable, MemoryRefusal> {
        let kept = long.kept.as_ref().map_or(0, |k| k.len() as u64 * 4);
        let columns = unpivoted(&long, x.columns(), &budget.holding(KEPT, kept), threads)?;
        let names = long.columns.iter().map(|c| c.name.as_str());
        Ok(table(None, long.rows, names, columns, long.meta))
    }

    /// The result `summary` of a summary of `x`, a raven: the key columns at
    /// `first`, the first row of each group, from 0, empty without keys, then
    /// `computed`, the computed columns, each as
    /// [`OwnedColumn::from_computed()`] gives it for its stated type; or the
    /// refusal of the memory of the key columns, which `budget` admits beside
    /// `first` and `computed`.
    ///
    /// # Panics
    ///
    /// Panics where a key names no column of `x`, and where `computed` are not
    /// the computed columns of `summary`, each of one cell for each group.
    pub fn from_summary(
        x: &OwnedTable,
        summary: Summary<'_>,
        first: &[u32],
        computed: Vec<OwnedColumn>,
        budget: &Budget<'_>,
        threads: usize,
    ) -> Result<OwnedTable, MemoryRefusal> {
        let budget = budget
            .holding(GROUPS, first.len() as u64 * 4)
            .holding(COMPUTED, computed.iter().map(|c| c.held_bytes()).sum());
        let key = |k: &SummaryColumn<'_>| GatherColumn {
            from: &x.columns()[k.at.expect("a key names a column of the table")],
            positions: GatherPositions::Rows(first),
            fill: None,
        };
        let keys: Vec<_> = summary.key_columns().iter().map(key).collect();
        let rows = match keys.is_empty() {
            true => computed.first().map_or(0, |c| c.len()),
            false => first.len(),
        };
        let mut columns = gathered(&keys, &budget, threads)?;
        columns.extend(computed);
        let mut metadata = TableMetadata::builder(columns.len());
        let names: Vec<&str> = summary.columns.iter().map(|c| c.name).collect();
        for c in summary.columns {
            metadata.push(c.ty, c.facts);
        }
        let names = names.into_iter();
        Ok(table(None, rows, names, columns, metadata.finish()))
    }
}

#[cfg(test)]
mod tests;
