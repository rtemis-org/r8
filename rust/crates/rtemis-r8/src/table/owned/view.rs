//! The value-access trait over a table that the core owns.

use std::borrow::Cow;
use std::collections::HashMap;

use super::table::inner;
use super::{OwnedColumn, OwnedTable};
use crate::access::{
    Access, Codes, ColumnsByName, Dense, Factor, Form, HostZone, MISSING_CODE, Read, SemiNode,
    Sparse, Storage, Table, Unnamed, integer_of_double, is_na_real,
};
use crate::ir::{Column, EnumDef, FieldType};
use crate::metadata::{ColumnKind, TableMetadata};
use crate::name::QualifiedName;
use crate::problem::{Problem, ValueKind};
use crate::rules::{Shown, TypeLookup};

/// A handle into an [`OwnedTable`] for the value-access trait ([`Access`]), so
/// that validation, the rules, the hash, equality, and the writers read a table
/// of the core as they read a host's: the table, one of its columns, a cell, or
/// a row.
///
/// A column reads whole, from its array, as its own kind; a column of integers
/// as doubles too, one of doubles as integers where each is whole, and one of
/// texts as a factor of declared levels, so that the validator checks a column
/// given for a type of the other storage in its own words and states the change
/// that its stored form makes ([`Access::storage()`]). A date is a whole number
/// of days, and the other kinds have one storage each.
#[derive(Debug, Clone, Copy)]
pub struct OwnedView<'a>(At<'a>);

/// What a handle names. A position is one of a table, below
/// [`crate::table::join::MAX_ROWS`].
#[derive(Debug, Clone, Copy)]
enum At<'a> {
    Table(&'a OwnedTable),
    Column(&'a OwnedColumn),
    /// A cell of a column, and whether it is a value given alone, whose storage
    /// no column reports.
    Cell(&'a OwnedColumn, u32, bool),
    Row(&'a OwnedTable, u32),
    /// A column that the table lacks, or a cell beyond a column.
    Missing,
}

/// Calls `f` with each cell of `start..end` of `cells`, `None` for a missing one.
#[inline]
fn each<T: Copy, R>(
    cells: &[T],
    start: usize,
    end: usize,
    is_missing: impl Fn(T) -> bool,
    read: impl Fn(T) -> R,
    mut f: impl FnMut(usize, Read<Option<R>>),
) {
    for (i, &x) in (start..end).zip(&cells[start..end]) {
        f(i, Ok((!is_missing(x)).then(|| read(x))));
    }
}

impl<'a> OwnedView<'a> {
    /// The handle of `table`.
    pub fn new(table: &'a OwnedTable) -> Self {
        OwnedView(At::Table(table))
    }

    /// The handle of the cell of `column` at `row`, from 0, such as the `fill`
    /// of a pivot: a scalar, or a factor of one cell, as which a text reads too;
    /// a missing column where `column` has no such row.
    pub fn of_cell(column: &'a OwnedColumn, row: usize) -> Self {
        OwnedView(match OwnedView::of_column(column).item(row).0 {
            At::Cell(c, i, _) => At::Cell(c, i, true),
            other => other,
        })
    }

    /// The handle of the cells of `column`.
    pub(super) fn of_column(column: &'a OwnedColumn) -> Self {
        OwnedView(At::Column(column))
    }

    fn table_at(self) -> Option<&'a OwnedTable> {
        match self.0 {
            At::Table(t) => Some(t),
            _ => None,
        }
    }

    fn column_at(self) -> Option<&'a OwnedColumn> {
        match self.0 {
            At::Column(c) => Some(c),
            _ => None,
        }
    }

    /// What the handle names, as a refusal states the value found.
    fn found(self) -> String {
        match self.0 {
            At::Table(_) => "a table".to_string(),
            At::Column(c) => format!("{} vector", c.kind().noun()),
            At::Cell(..) if self.is_absent() => "a missing cell".to_string(),
            At::Cell(c, ..) => c.kind().noun().to_string(),
            At::Row(..) => "a row of a table".to_string(),
            At::Missing => "a missing column".to_string(),
        }
    }

    /// `type_mismatch`: the handle does not name what `want` states.
    fn mismatch(self, want: ValueKind) -> Form {
        Form::mismatch(want, None, &self.found())
    }

    /// `type_mismatch`: the handle names no value of the type `name`.
    fn not_value_of(self, name: &QualifiedName) -> Form {
        let found = match self.0 {
            At::Table(t) => match t.type_name() {
                Some(t) => format!("a value of `{t}`"),
                None => "a table without a type".to_string(),
            },
            _ => self.found(),
        };
        let value = Problem::ValueOf {
            of: name.clone(),
            form: None,
            relation: None,
        };
        Form::type_mismatch(value, Some(Shown::Kind(found)))
    }

    /// The present cell that the handle names, which `read` gives for a column
    /// of the kind `want`.
    fn cell<T>(
        self,
        want: ValueKind,
        read: impl FnOnce(&'a OwnedColumn, usize) -> Option<T>,
    ) -> Read<T> {
        match self.0 {
            At::Cell(c, i, _) if !self.is_absent() => read(c, i as usize),
            _ => None,
        }
        .ok_or_else(|| self.mismatch(want))
    }

    /// The cells `start..end` of a column of another kind: each missing in one of
    /// missing logicals alone ([`Access::all_missing()`]), and otherwise the
    /// refusal of each.
    fn each_mismatch<R>(
        self,
        want: ValueKind,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize, Read<Option<R>>),
    ) {
        match self.all_missing() {
            true => (start..end).for_each(|i| f(i, Ok(None))),
            false => (start..end).for_each(|i| f(i, Err(self.mismatch(want)))),
        }
    }
}

impl<'a> Access<'a> for OwnedView<'a> {
    /// The core counts positions from 0. No kind of column holds one.
    const POSITION_BASE: i64 = 0;

    fn is_absent(self) -> bool {
        match self.0 {
            At::Missing => true,
            At::Cell(c, i, _) => {
                let i = i as usize;
                match c {
                    OwnedColumn::Logical(x) => x.cells()[i] == i32::MIN,
                    OwnedColumn::Integer(x) | OwnedColumn::Date(x) => x[i] == i32::MIN,
                    OwnedColumn::Double(x) => is_na_real(x[i]),
                    OwnedColumn::Character(x) => x.get(i).is_none(),
                    OwnedColumn::DateTime(x) => x.cells()[i] == i64::MIN,
                    OwnedColumn::CivilDatetime(x) => x[i] == i64::MIN,
                    OwnedColumn::Factor(x) => x.codes()[i] == i32::MIN,
                }
            }
            _ => false,
        }
    }

    fn is_omitted(self) -> bool {
        matches!(self.0, At::Missing)
    }

    /// A column of missing logicals alone.
    fn all_missing(self) -> bool {
        matches!(self.column_at(), Some(OwnedColumn::Logical(x)) if x.all_missing())
    }

    fn logical(self) -> Read<bool> {
        self.cell(ValueKind::Logical, |c, i| match c {
            OwnedColumn::Logical(x) => Some(x.cells()[i] == 1),
            _ => None,
        })
    }

    fn integer(self) -> Read<i64> {
        self.cell(ValueKind::Integer, |c, i| match c {
            OwnedColumn::Integer(x) => Some(Ok(i64::from(x[i]))),
            OwnedColumn::Double(x) => Some(integer_of_double(x[i])),
            _ => None,
        })?
    }

    fn double(self) -> Read<f64> {
        self.cell(ValueKind::Double, |c, i| match c {
            OwnedColumn::Double(x) => Some(x[i]),
            OwnedColumn::Integer(x) => Some(f64::from(x[i])),
            _ => None,
        })
    }

    fn character(self) -> Read<Cow<'a, str>> {
        self.cell(ValueKind::Character, |c, i| match c {
            OwnedColumn::Character(x) => x.get(i).map(Cow::Borrowed),
            _ => None,
        })
    }

    fn date(self) -> Read<i64> {
        self.cell(ValueKind::Date, |c, i| match c {
            OwnedColumn::Date(x) => Some(i64::from(x[i])),
            _ => None,
        })
    }

    fn datetime(self) -> Read<i64> {
        self.cell(ValueKind::DATETIME, |c, i| match c {
            OwnedColumn::DateTime(x) => Some(x.cells()[i]),
            _ => None,
        })
    }

    fn civil_datetime(self) -> Read<i64> {
        self.cell(ValueKind::CIVIL_DATETIME, |c, i| match c {
            OwnedColumn::CivilDatetime(x) => Some(x[i]),
            _ => None,
        })
    }

    /// The zone of a column of date-times and of its cells.
    fn datetime_zone(self) -> Option<HostZone<'a>> {
        match self.0 {
            At::Column(OwnedColumn::DateTime(x)) | At::Cell(OwnedColumn::DateTime(x), ..) => {
                Some(match x.zone() {
                    Some(z) => HostZone::Named(Cow::Borrowed(z)),
                    None => HostZone::Unset,
                })
            }
            _ => None,
        }
    }

    fn raw(self) -> Read<()> {
        Err(self.mismatch(ValueKind::Raw))
    }

    fn bytes(self) -> Read<Cow<'a, [u8]>> {
        Err(self.mismatch(ValueKind::Raw))
    }

    fn semi_structured(self) -> Read<SemiNode<'a, Self>> {
        Err(Form::new(
            "not_semi_structured",
            "a table of the core holds no value of type_semi_structured()",
        ))
    }

    fn host_class(self, _host: &str, _class: &str, _package: Option<&str>) -> Read<()> {
        Err(Form::new(
            "host_only",
            "a table of the core holds no host-only value",
        ))
    }

    /// The storage of a column, or of a cell given alone, of numbers or of texts,
    /// which a type of another kind admits ([`ColumnKind::admits()`]).
    fn storage(self) -> Option<Storage> {
        let (At::Column(column) | At::Cell(column, _, true)) = self.0 else {
            return None;
        };
        match column {
            OwnedColumn::Integer(_) => Some(Storage::Integers),
            OwnedColumn::Double(_) => Some(Storage::Doubles),
            OwnedColumn::Character(_) => Some(Storage::Atomic),
            _ => None,
        }
    }

    /// A column whose kind is that of `element`, or of numbers in the other
    /// storage, or one of missing logicals alone where `element` takes them
    /// ([`FieldType::takes_untyped_missing()`]): the number of its cells.
    fn vec(self, element: &FieldType) -> Read<usize> {
        let admits = |c: &&OwnedColumn| {
            ColumnKind::of(element).is_some_and(|k| {
                k.admits(c.kind()) && !matches!(k, ColumnKind::Factor { .. } if k != c.kind())
            }) || (inner(element).takes_untyped_missing() && self.all_missing())
        };
        self.column_at()
            .filter(admits)
            .map(OwnedColumn::len)
            .ok_or_else(|| self.mismatch(ValueKind::Vec))
    }

    fn item(self, i: usize) -> Self {
        OwnedView(match self.0 {
            At::Column(c) if i < c.len() => At::Cell(c, i as u32, false),
            _ => At::Missing,
        })
    }

    /// The cells of a column of doubles alone: dates are held as `i32`, and
    /// date-times as `i64` ([`Access::i64_slice`]).
    fn f64_slice(self) -> Option<&'a [f64]> {
        match self.column_at()? {
            OwnedColumn::Double(x) => Some(x),
            _ => None,
        }
    }

    /// The cells of a column of date-times or of civil date-times.
    fn i64_slice(self) -> Option<&'a [i64]> {
        match self.column_at()? {
            OwnedColumn::DateTime(x) => Some(x.cells()),
            OwnedColumn::CivilDatetime(x) => Some(x),
            _ => None,
        }
    }

    fn text_codes(self) -> Option<(&'a [i32], Vec<&'a str>)> {
        match self.column_at()? {
            OwnedColumn::Character(x) => Some((x.codes()?, x.texts().flatten().collect())),
            _ => None,
        }
    }

    /// The place of the text of each cell in the pool of the column, 0 for a
    /// missing cell; `false` for a column of offsets. The keys of one column mean
    /// nothing in another, so the view has no shared ones.
    fn text_keys(self, start: usize, out: &mut [usize]) -> bool {
        let codes = match self.column_at() {
            Some(OwnedColumn::Character(x)) => x.codes(),
            _ => None,
        };
        let Some(codes) = codes else {
            return false;
        };
        for (to, &code) in out.iter_mut().zip(&codes[start..]) {
            *to = usize::try_from(code).unwrap_or(0);
        }
        true
    }

    /// The cells of a column of integers, and the codes of a factor.
    fn i32_slice(self) -> Option<&'a [i32]> {
        match self.column_at()? {
            OwnedColumn::Integer(x) => Some(x),
            OwnedColumn::Factor(x) => Some(x.codes()),
            _ => None,
        }
    }

    fn each_double_in(self, start: usize, end: usize, f: impl FnMut(usize, Read<Option<f64>>)) {
        match self.column_at() {
            Some(OwnedColumn::Double(x)) => each(x, start, end, is_na_real, |x| x, f),
            Some(OwnedColumn::Integer(x)) => {
                each(x, start, end, |x| x == i32::MIN, f64::from, f);
            }
            _ => self.each_mismatch(ValueKind::Double, start, end, f),
        }
    }

    fn each_integer_in(
        self,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize, Read<Option<i64>>),
    ) {
        match self.column_at() {
            Some(OwnedColumn::Integer(x)) => {
                each(x, start, end, |x| x == i32::MIN, i64::from, f);
            }
            Some(OwnedColumn::Double(x)) => {
                for (i, &x) in (start..end).zip(&x[start..end]) {
                    let read = (!is_na_real(x)).then(|| integer_of_double(x));
                    f(i, read.transpose());
                }
            }
            _ => self.each_mismatch(ValueKind::Integer, start, end, f),
        }
    }

    fn each_logical_in(self, start: usize, end: usize, f: impl FnMut(usize, Read<Option<bool>>)) {
        match self.column_at() {
            Some(OwnedColumn::Logical(x)) => {
                each(x.cells(), start, end, |x| x == i32::MIN, |x| x == 1, f);
            }
            _ => self.each_mismatch(ValueKind::Logical, start, end, f),
        }
    }

    fn each_character_in(
        self,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize, Read<Option<Cow<'a, str>>>),
    ) {
        match self.column_at() {
            Some(OwnedColumn::Character(x)) => {
                // `for_each()` tells the storages apart once, and a loop at each cell.
                let cells = x.iter_in(start..end).enumerate();
                cells.for_each(|(i, t)| f(start + i, Ok(t.map(Cow::Borrowed))));
            }
            _ => self.each_mismatch(ValueKind::Character, start, end, f),
        }
    }

    fn each_date_in(self, start: usize, end: usize, f: impl FnMut(usize, Read<Option<i64>>)) {
        match self.column_at() {
            Some(OwnedColumn::Date(x)) => each(x, start, end, |x| x == i32::MIN, i64::from, f),
            _ => self.each_mismatch(ValueKind::Date, start, end, f),
        }
    }

    fn each_datetime_in(self, start: usize, end: usize, f: impl FnMut(usize, Read<Option<i64>>)) {
        match self.column_at() {
            Some(OwnedColumn::DateTime(x)) => {
                each(x.cells(), start, end, |x| x == i64::MIN, |x| x, f);
            }
            _ => self.each_mismatch(ValueKind::DATETIME, start, end, f),
        }
    }

    fn each_civil_datetime_in(
        self,
        start: usize,
        end: usize,
        f: impl FnMut(usize, Read<Option<i64>>),
    ) {
        match self.column_at() {
            Some(OwnedColumn::CivilDatetime(x)) => {
                each(x, start, end, |x| x == i64::MIN, |x| x, f);
            }
            _ => self.each_mismatch(ValueKind::CIVIL_DATETIME, start, end, f),
        }
    }

    fn map(self, _value: &FieldType, ordered: bool) -> Read<usize> {
        Err(self.mismatch(ValueKind::Map { ordered }))
    }

    fn each_entry(self, _f: impl FnMut(usize, Read<(Cow<'a, str>, Self)>)) {}

    /// Whether the table names no type, as a host's plain data frame.
    fn is_untyped_table(self) -> bool {
        self.table_at().is_some_and(|t| t.type_name().is_none())
    }

    /// A column of a factor, its codes in place and its levels its own
    /// statement of them; a column of texts where the type declares levels, whose
    /// levels are its distinct texts in their order of appearance; one of missing
    /// logicals alone, whose cells are missing in a factor of declared levels; or
    /// one cell of either of the first two, a text the one level.
    fn factor(self, declared: Option<&[Box<str>]>, ordered: bool) -> Read<Factor<'a, Self>> {
        let (x, codes) = match self.0 {
            At::Column(OwnedColumn::Factor(x)) => (x, Codes::Host(self, x.codes().len())),
            At::Cell(OwnedColumn::Factor(x), i, _) => {
                (x, Codes::Owned(vec![x.codes()[i as usize]]))
            }
            At::Column(OwnedColumn::Character(x)) if declared.is_some() => {
                let mut at: HashMap<&str, i32> = HashMap::new();
                let mut levels = Vec::new();
                let code = |t: Option<&'a str>| {
                    t.map_or(MISSING_CODE, |t| {
                        *at.entry(t).or_insert_with(|| {
                            levels.push(Cow::Borrowed(t));
                            levels.len() as i32
                        })
                    })
                };
                let codes = Codes::Owned(x.iter().map(code).collect());
                return Ok(Factor {
                    levels,
                    codes,
                    problems: Vec::new(),
                    stated: false,
                });
            }
            At::Column(OwnedColumn::Logical(x)) if declared.is_some() && x.all_missing() => {
                return Ok(Factor {
                    levels: Vec::new(),
                    codes: Codes::Owned(vec![MISSING_CODE; x.cells().len()]),
                    problems: Vec::new(),
                    stated: false,
                });
            }
            At::Cell(OwnedColumn::Character(x), i, _) => {
                let level = x.get(i as usize);
                return Ok(Factor {
                    levels: level.into_iter().map(Cow::Borrowed).collect(),
                    codes: Codes::Owned(vec![level.map_or(MISSING_CODE, |_| 1)]),
                    problems: Vec::new(),
                    stated: false,
                });
            }
            _ => return Err(self.mismatch(ValueKind::Factor { ordered: None })),
        };
        if x.is_ordered() != ordered {
            let kind = |o| ValueKind::Factor { ordered: Some(o) };
            let found = ColumnKind::Factor {
                ordered: x.is_ordered(),
            };
            return Err(Form::type_mismatch(
                Problem::Kind {
                    kind: kind(ordered),
                    form: None,
                },
                Some(Shown::Kind(found.noun().to_string())),
            ));
        }
        Ok(Factor {
            levels: x.levels().iter().map(|l| Cow::Borrowed(&**l)).collect(),
            codes,
            problems: Vec::new(),
            stated: true,
        })
    }

    fn dense(self, _element: &FieldType) -> Read<Dense<Self>> {
        Err(self.mismatch(ValueKind::Dense))
    }

    fn sparse(self, _element: &FieldType) -> Read<Sparse<Self>> {
        Err(self.mismatch(ValueKind::Sparse))
    }

    fn table<C: Column>(self, _columns: &[C], _open: bool) -> Read<Table<'a, Self>> {
        let t = self
            .table_at()
            .ok_or_else(|| self.mismatch(ValueKind::Table))?;
        let columns = (t.names().iter().zip(t.columns()))
            .map(|(n, c)| (Cow::Borrowed(n), OwnedView(At::Column(c))))
            .collect();
        Ok(Table::new(t.rows() as u64, columns, Vec::new()))
    }

    fn column_kind(self, _name: &str, cells: Self) -> Read<ColumnKind> {
        cells
            .column_at()
            .map(OwnedColumn::kind)
            .ok_or_else(|| cells.mismatch(ValueKind::Vec))
    }

    fn table_metadata<C: Column>(
        self,
        _columns: &[C],
        _table: &Table<'a, Self>,
    ) -> Read<Cow<'a, TableMetadata>> {
        self.table_at()
            .map(|t| Cow::Borrowed(&**t.metadata()))
            .ok_or_else(|| self.mismatch(ValueKind::Table))
    }

    /// The columns `names`, each found by the index of the table's names, so
    /// that a call reads no other name and makes no entry for another column.
    fn columns_by_name<C: Column>(
        self,
        _columns: &[C],
        _open: bool,
        names: &[&str],
    ) -> Read<ColumnsByName<'a, Self>> {
        let t = self
            .table_at()
            .ok_or_else(|| self.mismatch(ValueKind::Table))?;
        let column = |name: &&str| {
            let found = t.names().find(name);
            let cells = found.first().map(|i| At::Column(&t.columns()[i]));
            (found, cells.map(OwnedView))
        };
        Ok(ColumnsByName {
            rows: t.rows() as u64,
            width: t.columns().len(),
            columns: names.iter().map(column).collect(),
            meta: Cow::Borrowed(&**t.metadata()),
        })
    }

    /// The type that the table names, and its metadata.
    fn table_value(self) -> Option<(QualifiedName, Cow<'a, TableMetadata>)> {
        let t = self.table_at()?;
        Some((t.type_name()?.clone(), Cow::Borrowed(&**t.metadata())))
    }

    /// Whether the column holds the kind of `ty`, a type that admits each of
    /// its values: one of [`crate::validate::is_unconstrained()`], or a character
    /// type without a pattern and a closed set of values, where no text holds
    /// a NUL character, which no character type admits.
    fn holds_only(self, ty: &FieldType) -> bool {
        let Some(c) = self.column_at() else {
            return false;
        };
        let admits = match ty {
            FieldType::Character(t) => t.pattern.is_none() && t.values.is_none(),
            _ => crate::validate::is_unconstrained(ty),
        };
        let nul = |c: &OwnedColumn| matches!(c, OwnedColumn::Character(x) if x.any_nul());
        admits && ColumnKind::of(ty) == Some(c.kind()) && !nul(c)
    }

    fn none_absent(self, n: usize) -> Option<bool> {
        let c = self.column_at().filter(|c| c.len() == n)?;
        let i32s = |x: &[i32]| x.iter().fold(true, |ok, &c| ok & (c != i32::MIN));
        let i64s = |x: &[i64]| x.iter().fold(true, |ok, &c| ok & (c != i64::MIN));
        Some(match c {
            OwnedColumn::Logical(x) => i32s(x.cells()),
            OwnedColumn::Integer(x) | OwnedColumn::Date(x) => i32s(x),
            OwnedColumn::Double(x) => !x.iter().any(|&x| is_na_real(x)),
            OwnedColumn::Character(x) => !x.any_missing(),
            OwnedColumn::DateTime(x) => i64s(x.cells()),
            OwnedColumn::CivilDatetime(x) => i64s(x),
            OwnedColumn::Factor(x) => i32s(x.codes()),
        })
    }

    fn row(self, i: usize) -> Self {
        OwnedView(match self.0 {
            At::Table(t) if i < t.rows() => At::Row(t, i as u32),
            _ => At::Missing,
        })
    }

    /// Whether the table names the type `name`, or no type, as a document names
    /// none, so that a check holds its columns against the type that a caller
    /// states ([`OwnedTable::from_access()`]).
    fn record(self, name: &QualifiedName) -> Read<()> {
        match self.table_at().map(OwnedTable::type_name) {
            Some(t) if t.is_none_or(|t| t == name) => Ok(()),
            _ => Err(self.not_value_of(name)),
        }
    }

    /// The first column named `name`, or its cell in the row.
    fn member(self, name: &str) -> Self {
        let (At::Table(t) | At::Row(t, _)) = self.0 else {
            return OwnedView(At::Missing);
        };
        let Some(k) = t.names().find(name).first() else {
            return OwnedView(At::Missing);
        };
        let c = &t.columns()[k];
        OwnedView(match self.0 {
            At::Row(_, i) => At::Cell(c, i, false),
            _ => At::Column(c),
        })
    }

    fn members(self) -> Vec<Cow<'a, str>> {
        match self.0 {
            At::Table(t) | At::Row(t, _) => t.names().iter().map(Cow::Borrowed).collect(),
            _ => Vec::new(),
        }
    }

    fn variant(self, name: &QualifiedName, _def: &EnumDef) -> Read<Cow<'a, str>> {
        Err(self.not_value_of(name))
    }

    fn implementor(
        self,
        _trait: &QualifiedName,
        _lookup: &dyn TypeLookup,
    ) -> Result<(QualifiedName, Option<String>), Unnamed> {
        self.value_type_name()
    }

    /// The type that the table names; no column names it.
    fn value_type_name(self) -> Result<(QualifiedName, Option<String>), Unnamed> {
        self.table_at()
            .and_then(OwnedTable::type_name)
            .map(|t| (t.clone(), None))
            .ok_or_else(|| Unnamed::NotValue("a table without a type".to_string()))
    }

    fn same(self, other: Self) -> bool {
        match (self.0, other.0) {
            (At::Table(a), At::Table(b)) => std::ptr::eq(a, b),
            (At::Column(a), At::Column(b)) => std::ptr::eq(a, b),
            _ => false,
        }
    }
}

#[cfg(test)]
mod tests;
