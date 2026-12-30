//! The value-access trait over a table that the core owns.

use std::borrow::Cow;
use std::collections::HashMap;
use std::sync::Arc;

use super::table::inner;
use super::{OwnedColumn, Table};
use crate::access::{
    self, Access, Codes, ColumnsByName, Dense, Dimnames, Factor, Form, HostZone, Indices,
    MISSING_CODE, Names, Read, SemiNode, Sparse, Storage, TextTest, Unnamed, count_where,
    integer_of_double, is_na_real,
};
use crate::file_value::{OwnedDirectory, OwnedFile, not_a_file};
use crate::ir::{Column, EnumDef, FieldDef, FieldType, Literal};
use crate::metadata::{ColumnKind, TableMetadata};
use crate::name::QualifiedName;
use crate::problem::{Problem, ValueKind};
use crate::rules::{Shown, TypeLookup};
use crate::semi_structured::literal_node;
use crate::value::{Cell, OwnedValue};

/// A handle into a [`Table`] or a value of a struct or an enum ([`OwnedValue`]) for
/// the value-access trait ([`Access`]), so that validation, the rules, the hash,
/// equality, and the writers read a value of the core as they read a host's: a table,
/// one of its columns, a cell, or a row; a value, or the cell of a field ([`Cell`]).
///
/// A column reads whole, from its array, as its own kind; a column of integers
/// as doubles too, one of doubles as integers where each is whole, and one of
/// texts as a factor of declared levels, so that the validator checks a column
/// given for a type of the other storage in its own words and states the change
/// that its stored form makes ([`Access::storage()`]). A date is a whole number
/// of days, and the other kinds have one storage each.
#[derive(Debug, Clone, Copy)]
pub struct OwnedView<'a>(At<'a>);

/// The values that an expression reads, by name: the operands of a calculation over arrays,
/// or the parameters and the steps of a workflow. [`OwnedView::of_names()`] gives the handle
/// that the evaluator reads, in which each value is the member of its name, and a name that
/// is not here is an absent one.
#[derive(Debug)]
pub struct NamedViews<'a>(pub Vec<(&'a str, OwnedView<'a>)>);

/// What a handle names. A position is one of a table, below
/// [`crate::table::join::MAX_ROWS`].
#[derive(Debug, Clone, Copy)]
enum At<'a> {
    Table(&'a Table),
    Column(&'a OwnedColumn),
    /// A cell of a column, and whether it is a value given alone, whose storage
    /// no column reports.
    Cell(&'a OwnedColumn, u32, bool),
    Row(&'a Table, u32),
    /// A value of a struct or an enum.
    Value(&'a OwnedValue),
    /// A cell of no place above: a scalar, a list, a map, a matrix, or a
    /// semi-structured value ([`OwnedView::of()`]).
    Held(&'a Cell),
    /// A node within a semi-structured value.
    Node(&'a Literal),
    /// The values that an expression reads, by name.
    Names(&'a NamedViews<'a>),
    /// A column that the table lacks, a cell beyond a column, or a field that a value
    /// under construction is not given.
    Missing,
}

impl<'a> At<'a> {
    /// The item of a list within a semi-structured value.
    fn item(self, i: usize) -> At<'a> {
        match self {
            At::Node(Literal::List(xs)) => xs.get(i).map_or(At::Missing, At::Node),
            _ => At::Missing,
        }
    }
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
    pub fn new(table: &'a Table) -> Self {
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
    pub(crate) fn of_column(column: &'a OwnedColumn) -> Self {
        OwnedView(At::Column(column))
    }

    /// The handle of the values that an expression reads, by name, for
    /// [`crate::rules::evaluate_computed_access()`]. It has members alone: it is no value
    /// of a type.
    pub fn of_names(names: &'a NamedViews<'a>) -> Self {
        OwnedView(At::Names(names))
    }

    /// The handle of the value `x`.
    pub fn of_value(x: &'a OwnedValue) -> Self {
        OwnedView(At::Value(x))
    }

    /// The handle of the cell `x`: a vector is read as a column of a table is, and a
    /// table and a value as those given whole.
    pub fn of(x: &'a Cell) -> Self {
        OwnedView(match x {
            Cell::Column(c) => At::Column(c),
            Cell::Table(t) => At::Table(t),
            Cell::Value(v) => At::Value(v),
            Cell::Omitted => At::Missing,
            other => At::Held(other),
        })
    }

    /// The items of a list.
    fn list_at(self) -> Option<&'a [Cell]> {
        match self.0 {
            At::Held(Cell::List(x)) => Some(x.items()),
            _ => None,
        }
    }

    /// The value, where it is one of the type `name`.
    fn value_at(self, name: &QualifiedName) -> Read<&'a OwnedValue> {
        match self.0 {
            At::Value(x) if x.value_type().name() == name => Ok(x),
            _ => Err(self.not_value_of(name)),
        }
    }

    fn table_at(self) -> Option<&'a Table> {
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

    /// `type_mismatch`: the handle names no value of `ty`, a type of a file or of a
    /// directory.
    fn no_file(self, ty: &FieldType) -> Form {
        let text = self.character().ok();
        let found = match &text {
            Some(t) => Shown::string(t),
            None => Shown::Kind(self.found()),
        };
        not_a_file(ty, text.as_deref(), found)
    }

    /// What the handle names, as a refusal states the value found.
    fn found(self) -> String {
        match self.0 {
            At::Table(_) => "a table".to_string(),
            At::Column(c) => format!("{} vector", c.kind().noun()),
            At::Cell(..) if self.is_absent() => "a missing cell".to_string(),
            At::Cell(c, ..) => c.kind().noun().to_string(),
            At::Row(..) => "a row of a table".to_string(),
            At::Value(x) => format!("a value of `{}`", x.value_type().name()),
            At::Held(x) => x.noun().to_string(),
            At::Node(l) => l.kind().to_string(),
            At::Names(_) => "the values of a calculation".to_string(),
            At::Missing => "a missing column".to_string(),
        }
    }

    /// `type_mismatch`: the handle does not name what `want` states.
    fn mismatch(self, want: ValueKind) -> Form {
        let kind = match self.0 {
            At::Column(c) => Some(c.kind()),
            At::Cell(c, ..) if !self.is_absent() => Some(c.kind()),
            _ => None,
        };
        let found = match kind {
            Some(kind) => Shown::values(kind, self.found()),
            None => Shown::Kind(self.found()),
        };
        Form::mismatch_shown(want, None, found)
    }

    /// `type_mismatch`: the handle names no value of the type `name`.
    fn not_value_of(self, name: &QualifiedName) -> Form {
        let found = match self.0 {
            At::Table(t) => match t.of() {
                Some(t) => format!("a value of `{}`", t.name()),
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

    /// The items `start..end` of a list, each given by `read`, and the cells of a column
    /// of another kind: each missing in one of missing logicals alone
    /// ([`Access::all_missing()`]), and otherwise the refusal of each.
    fn each_other<R>(
        self,
        want: ValueKind,
        start: usize,
        end: usize,
        read: impl Fn(Self) -> Read<R>,
        mut f: impl FnMut(usize, Read<Option<R>>),
    ) {
        if let Some(items) = self.list_at() {
            for (i, x) in (start..end).zip(&items[start..end]) {
                let x = OwnedView::of(x);
                f(i, (!x.is_absent()).then(|| read(x)).transpose());
            }
            return;
        }
        match self.all_missing() {
            true => (start..end).for_each(|i| f(i, Ok(None))),
            false => (start..end).for_each(|i| f(i, Err(self.mismatch(want)))),
        }
    }

    /// The factor of the texts `cells` under declared levels, whose levels are the
    /// distinct texts in their order of appearance.
    fn factor_of(cells: impl Iterator<Item = Option<&'a str>>) -> Factor<'a, Self> {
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
        let codes = Codes::Owned(cells.map(code).collect());
        Factor {
            levels,
            codes,
            problems: Vec::new(),
            stated: false,
        }
    }

    /// The names of the dimensions of a matrix or an array.
    fn dimnames(names: Option<&'a [Option<OwnedColumn>]>) -> Option<Dimnames<Self>> {
        let of = |n: &'a OwnedColumn| Names {
            seq: OwnedView(At::Column(n)),
            len: n.len(),
        };
        Some(names?.iter().map(|n| n.as_ref().map(of)).collect())
    }
}

impl OwnedView<'_> {
    /// Whether the value is missing, and not absent: a missing cell, or the missing value of
    /// one field or argument.
    fn is_missing(self) -> bool {
        match self.0 {
            At::Cell(..) => self.is_absent(),
            At::Held(x) => matches!(x, Cell::Missing),
            At::Node(l) => matches!(l, Literal::Missing),
            _ => false,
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
            At::Held(Cell::Absent | Cell::Missing) => true,
            At::Node(l) => !l.is_value(),
            At::Held(Cell::SemiStructured(x)) => *x.value().as_literal() == Literal::Null,
            _ => false,
        }
    }

    fn is_absent_of(self, _: &FieldType) -> bool {
        self.is_absent() && !self.is_missing()
    }

    fn is_null_of(self, _: &FieldType) -> bool {
        self.is_missing()
    }

    fn is_omitted(self) -> bool {
        matches!(self.0, At::Missing)
    }

    /// A column of missing logicals alone.
    fn all_missing(self) -> bool {
        matches!(self.column_at(), Some(OwnedColumn::Logical(x)) if x.all_missing())
    }

    fn logical(self) -> Read<bool> {
        if let At::Held(Cell::Logical(x)) = self.0 {
            return Ok(*x);
        }
        self.cell(ValueKind::Logical, |c, i| match c {
            OwnedColumn::Logical(x) => Some(x.cells()[i] == 1),
            _ => None,
        })
    }

    fn integer(self) -> Read<i64> {
        match self.0 {
            At::Held(Cell::Integer(x)) => return Ok(i64::from(*x)),
            At::Held(Cell::Double(x)) => return integer_of_double(*x),
            _ => {}
        }
        self.cell(ValueKind::Integer, |c, i| match c {
            OwnedColumn::Integer(x) => Some(Ok(i64::from(x[i]))),
            OwnedColumn::Double(x) => Some(integer_of_double(x[i])),
            _ => None,
        })?
    }

    /// A position, or an integer, which counts from 0 as well.
    fn position(self) -> Read<i64> {
        match self.0 {
            At::Held(Cell::Position(x)) => Ok(i64::from(*x)),
            _ => self.integer(),
        }
    }

    fn double(self) -> Read<f64> {
        match self.0 {
            At::Held(Cell::Double(x)) => return Ok(*x),
            At::Held(Cell::Integer(x)) => return Ok(f64::from(*x)),
            _ => {}
        }
        self.cell(ValueKind::Double, |c, i| match c {
            OwnedColumn::Double(x) => Some(x[i]),
            OwnedColumn::Integer(x) => Some(f64::from(x[i])),
            _ => None,
        })
    }

    fn character(self) -> Read<Cow<'a, str>> {
        if let At::Held(Cell::Text(x)) = self.0 {
            return Ok(Cow::Borrowed(x));
        }
        self.cell(ValueKind::Character, |c, i| match c {
            OwnedColumn::Character(x) => x.get(i).map(Cow::Borrowed),
            _ => None,
        })
    }

    fn date(self) -> Read<i64> {
        if let At::Held(Cell::Date(x)) = self.0 {
            return Ok(i64::from(*x));
        }
        self.cell(ValueKind::Date, |c, i| match c {
            OwnedColumn::Date(x) => Some(i64::from(x[i])),
            _ => None,
        })
    }

    fn datetime(self) -> Read<i64> {
        if let At::Held(Cell::Datetime(x)) = self.0 {
            return Ok(x.micros);
        }
        self.cell(ValueKind::DATETIME, |c, i| match c {
            OwnedColumn::DateTime(x) => Some(x.cells()[i]),
            _ => None,
        })
    }

    fn civil_datetime(self) -> Read<i64> {
        if let At::Held(Cell::CivilDatetime(x)) = self.0 {
            return Ok(*x);
        }
        self.cell(ValueKind::CIVIL_DATETIME, |c, i| match c {
            OwnedColumn::CivilDatetime(x) => Some(x[i]),
            _ => None,
        })
    }

    /// The zone of a column of date-times and of its cells, and that of the first
    /// date-time of a list, whose others state the same ([`Access::each_datetime_in()`]).
    fn datetime_zone(self) -> Option<HostZone<'a>> {
        let named = |z: Option<&'a str>| match z {
            Some(z) => HostZone::Named(Cow::Borrowed(z)),
            None => HostZone::Unset,
        };
        match self.0 {
            At::Column(OwnedColumn::DateTime(x)) | At::Cell(OwnedColumn::DateTime(x), ..) => {
                Some(named(x.zone()))
            }
            At::Held(Cell::Datetime(x)) => Some(named(x.zone.as_deref())),
            At::Held(Cell::List(x)) => x.items().iter().find_map(|x| match x {
                Cell::Datetime(x) => Some(named(x.zone.as_deref())),
                _ => None,
            }),
            // The values of a sorted map, whose one zone a map without entries keeps.
            At::Held(Cell::Map(x)) => match x.values() {
                Cell::Column(c) => OwnedView(At::Column(c)).datetime_zone(),
                _ => None,
            },
            _ => None,
        }
    }

    fn raw(self) -> Read<()> {
        self.bytes().map(|_| ())
    }

    fn bytes(self) -> Read<Cow<'a, [u8]>> {
        match self.0 {
            At::Held(Cell::Raw(x)) => Ok(Cow::Borrowed(x)),
            _ => Err(self.mismatch(ValueKind::Raw)),
        }
    }

    /// A node of a semi-structured value, or a scalar, a list, or a map of the seven
    /// kinds given for one.
    fn semi_structured(self) -> Read<SemiNode<'a, Self>> {
        let node = |l: &'a Literal| literal_node(l, |x| OwnedView(At::Node(x)));
        Ok(match self.0 {
            At::Node(l) => return node(l),
            At::Held(Cell::SemiStructured(x)) => return node(x.value().as_literal()),
            At::Missing | At::Held(Cell::Absent) => SemiNode::Null,
            At::Held(Cell::Logical(_)) | At::Cell(OwnedColumn::Logical(_), ..) => {
                SemiNode::Logical(self.logical()?)
            }
            At::Held(Cell::Integer(x)) => SemiNode::Integer(*x),
            At::Cell(OwnedColumn::Integer(x), i, _) => SemiNode::Integer(x[i as usize]),
            At::Held(Cell::Double(_)) | At::Cell(OwnedColumn::Double(_), ..) => {
                SemiNode::Double(self.double()?)
            }
            At::Held(Cell::Text(_)) | At::Cell(OwnedColumn::Character(_), ..) => {
                SemiNode::Character(self.character()?)
            }
            At::Held(Cell::List(x)) => SemiNode::List(x.items().len()),
            At::Held(Cell::Map(x)) => {
                let mut entries = Vec::with_capacity(x.names().len());
                self.each_entry(&FieldType::SemiStructured, false, |_, e| entries.extend(e));
                SemiNode::Map(entries)
            }
            _ => {
                let why = format!("{} is not a value of type_semi_structured()", self.found());
                return Err(Form::new("not_semi_structured", why));
            }
        })
    }

    fn file(self, ty: &FieldType) -> Read<Arc<OwnedFile>> {
        match self.0 {
            At::Held(Cell::File(x)) => Ok(x.clone()),
            _ => Err(self.no_file(ty)),
        }
    }

    fn directory(self, ty: &FieldType) -> Read<Arc<OwnedDirectory>> {
        match self.0 {
            At::Held(Cell::Directory(x)) => Ok(x.clone()),
            _ => Err(self.no_file(ty)),
        }
    }

    fn host_class(self, _host: &str, _class: &str, _package: Option<&str>) -> Read<()> {
        Err(Form::new(
            "host_only",
            "a value of the core holds no host-only value",
        ))
    }

    /// The storage of a column, or of a cell given alone, of numbers or of texts,
    /// which a type of another kind admits ([`ColumnKind::admits()`]).
    fn storage(self) -> Option<Storage> {
        let column = match self.0 {
            At::Column(column) | At::Cell(column, _, true) => column,
            At::Held(Cell::Integer(_)) => return Some(Storage::Integers),
            At::Held(Cell::Double(_)) => return Some(Storage::Doubles),
            At::Held(Cell::Text(_)) => return Some(Storage::Atomic),
            _ => return None,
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
    /// ([`FieldType::takes_untyped_missing()`]): the number of its cells. A list is a
    /// vector of any element, whose items the check reads one by one.
    fn vec(self, element: &FieldType) -> Read<usize> {
        if let Some(items) = self.list_at() {
            return Ok(items.len());
        }
        // A position is held as an integer from 0.
        let kind = match inner(element) {
            FieldType::Position => Some(ColumnKind::Integer),
            _ => ColumnKind::of(element),
        };
        let admits = |c: &&OwnedColumn| {
            kind.is_some_and(|k| {
                k.admits(c.kind()) && !matches!(k, ColumnKind::Factor { .. } if k != c.kind())
            }) || (inner(element).takes_untyped_missing() && self.all_missing())
        };
        self.column_at()
            .filter(admits)
            .map(OwnedColumn::len)
            .ok_or_else(|| self.mismatch(kind.map_or(ValueKind::Vec, ValueKind::Column)))
    }

    fn item(self, i: usize) -> Self {
        OwnedView(match self.0 {
            At::Column(c) if i < c.len() => At::Cell(c, i as u32, false),
            At::Held(Cell::List(x)) => {
                return x
                    .items()
                    .get(i)
                    .map_or(OwnedView(At::Missing), OwnedView::of);
            }
            At::Held(Cell::SemiStructured(x)) => At::Node(x.value().as_literal()).item(i),
            At::Node(_) => self.0.item(i),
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

    /// `false` for a column of codes, whose cells have keys.
    fn test_texts(self, start: usize, test: TextTest<'_>, out: &mut [u8]) -> bool {
        match self.column_at() {
            Some(OwnedColumn::Character(x)) => x.test_in(start, test, out),
            _ => false,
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
            _ => self.each_other(ValueKind::Double, start, end, Self::double, f),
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
                    // A `NaN` is missing too, without its reason among integers.
                    let read = (!x.is_nan()).then(|| integer_of_double(x));
                    f(i, read.transpose());
                }
            }
            _ => self.each_other(ValueKind::Integer, start, end, Self::integer, f),
        }
    }

    fn each_position_in(self, start: usize, end: usize, f: impl FnMut(usize, Read<Option<i64>>)) {
        match self.list_at() {
            Some(_) => self.each_other(ValueKind::Position, start, end, Self::position, f),
            None => self.each_integer_in(start, end, f),
        }
    }

    fn each_logical_in(self, start: usize, end: usize, f: impl FnMut(usize, Read<Option<bool>>)) {
        match self.column_at() {
            Some(OwnedColumn::Logical(x)) => {
                each(x.cells(), start, end, |x| x == i32::MIN, |x| x == 1, f);
            }
            _ => self.each_other(ValueKind::Logical, start, end, Self::logical, f),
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
            _ => self.each_other(ValueKind::Character, start, end, Self::character, f),
        }
    }

    fn each_date_in(self, start: usize, end: usize, f: impl FnMut(usize, Read<Option<i64>>)) {
        match self.column_at() {
            Some(OwnedColumn::Date(x)) => each(x, start, end, |x| x == i32::MIN, i64::from, f),
            _ => self.each_other(ValueKind::Date, start, end, Self::date, f),
        }
    }

    fn each_datetime_in(self, start: usize, end: usize, f: impl FnMut(usize, Read<Option<i64>>)) {
        match self.column_at() {
            Some(OwnedColumn::DateTime(x)) => {
                each(x.cells(), start, end, |x| x == i64::MIN, |x| x, f);
            }
            _ => {
                // A vector has one zone.
                let zone = self.datetime_zone();
                let read = |x: Self| match (x.datetime_zone(), &zone) {
                    (Some(a), Some(b)) if a != *b => {
                        let zones = [b, &a].map(|z| z.name().map(str::to_string));
                        let found = Some(Shown::Zones(Box::new(zones)));
                        Err(Form::problem("zones_differ", Problem::OneZone, found))
                    }
                    _ => x.datetime(),
                };
                self.each_other(ValueKind::DATETIME, start, end, read, f);
            }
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
            _ => self.each_other(
                ValueKind::CIVIL_DATETIME,
                start,
                end,
                Self::civil_datetime,
                f,
            ),
        }
    }

    /// `true`: a map holds its names in the order given, or in that of its type.
    fn has_ordered_names(self) -> bool {
        true
    }

    fn map(self, _value: &FieldType, ordered: bool) -> Read<usize> {
        match self.0 {
            At::Held(Cell::Map(x)) => Ok(x.names().len()),
            _ => Err(self.mismatch(ValueKind::Map { ordered })),
        }
    }

    fn each_entry(
        self,
        _value: &FieldType,
        _ordered: bool,
        mut f: impl FnMut(usize, Read<(Cow<'a, str>, Self)>),
    ) {
        if let At::Held(Cell::Map(x)) = self.0 {
            let values = OwnedView::of(x.values());
            for (i, name) in x.names().iter().enumerate() {
                f(i, Ok((Cow::Borrowed(name), values.item(i))));
            }
        }
    }

    fn owned_cell(self) -> Option<Cell> {
        match self.0 {
            At::Held(x) => Some(x.clone()),
            At::Value(x) => Some(Cell::Value(x.clone())),
            At::Table(x) => Some(Cell::Table(Arc::new(x.clone()))),
            At::Column(x) => Cell::column(x.clone()).ok(),
            At::Cell(x, i, _) => Some(Cell::item_of(x, i as usize)),
            At::Row(..) | At::Node(_) | At::Names(_) | At::Missing => None,
        }
    }

    /// Whether the table names no type, as a host's plain data frame.
    fn is_untyped_table(self) -> bool {
        self.table_at().is_some_and(|t| t.of().is_none())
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
                return Ok(OwnedView::factor_of(x.iter()));
            }
            At::Held(Cell::List(x)) if declared.is_some() => {
                let text = |x: &'a Cell| match x {
                    Cell::Text(t) => Ok(Some(&**t)),
                    Cell::Absent | Cell::Missing => Ok(None),
                    x => Err(OwnedView::of(x).mismatch(ValueKind::Level)),
                };
                let texts = x.items().iter().map(text).collect::<Read<Vec<_>>>()?;
                return Ok(OwnedView::factor_of(texts.into_iter()));
            }
            At::Held(Cell::Text(x)) => {
                return Ok(OwnedView::factor_of(std::iter::once(Some(&**x))));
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
                return Ok(OwnedView::factor_of(std::iter::once(x.get(i as usize))));
            }
            _ => {
                let ordered = ordered.then_some(true);
                return Err(self.mismatch(ValueKind::Factor { ordered }));
            }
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
        match self.0 {
            At::Held(Cell::Dense(x)) => Ok(Dense {
                shape: x.shape().to_vec(),
                data: OwnedView(At::Column(x.data())),
                dimnames: OwnedView::dimnames(x.names()),
                len: x.data().len(),
                problems: Vec::new(),
            }),
            _ => Err(self.mismatch(ValueKind::Dense)),
        }
    }

    fn sparse(self, _element: &FieldType) -> Read<Sparse<Self>> {
        let At::Held(Cell::Sparse(x)) = self.0 else {
            return Err(self.mismatch(ValueKind::Sparse));
        };
        let indices = |x: &'a OwnedColumn| Indices {
            seq: OwnedView(At::Column(x)),
            len: x.len(),
        };
        Ok(Sparse {
            shape: x.shape(),
            data: OwnedView(At::Column(x.data())),
            len: x.data().len(),
            indptr: indices(x.offsets()),
            indices: indices(x.rows()),
            dimnames: OwnedView::dimnames(x.names()),
            problems: Vec::new(),
        })
    }

    fn table<C: Column>(self, _columns: &[C], _open: bool) -> Read<access::Table<'a, Self>> {
        let t = self
            .table_at()
            .ok_or_else(|| self.mismatch(ValueKind::Table))?;
        let columns = (t.names().iter().zip(t.columns()))
            .map(|(n, c)| (Cow::Borrowed(n), OwnedView(At::Column(c))))
            .collect();
        Ok(access::Table::new(t.rows() as u64, columns, Vec::new()))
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
        _table: &access::Table<'a, Self>,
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
        Some((t.of()?.name().clone(), Cow::Borrowed(&**t.metadata())))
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
            OwnedColumn::Double(x) => !x.iter().any(|x| x.is_nan()),
            OwnedColumn::Character(x) => !x.any_missing(),
            OwnedColumn::DateTime(x) => i64s(x.cells()),
            OwnedColumn::CivilDatetime(x) => i64s(x),
            OwnedColumn::Factor(x) => i32s(x.codes()),
        })
    }

    fn count_nan_as_missing(self, ty: &FieldType, n: usize) -> usize {
        match self.column_at() {
            Some(OwnedColumn::Double(x)) if x.len() == n && !matches!(ty, FieldType::Double(_)) => {
                count_where(x, |x| x.is_nan() && !is_na_real(x))
            }
            _ => 0,
        }
    }

    fn count_absent(self, n: usize) -> usize {
        let Some(c) = self.column_at().filter(|c| c.len() == n) else {
            return (0..n).filter(|&i| self.item(i).is_absent()).count();
        };
        let i32s = |x: &[i32]| count_where(x, |c| c == i32::MIN);
        let i64s = |x: &[i64]| count_where(x, |c| c == i64::MIN);
        match c {
            OwnedColumn::Logical(x) => i32s(x.cells()),
            OwnedColumn::Integer(x) | OwnedColumn::Date(x) => i32s(x),
            OwnedColumn::Double(x) => count_where(x, is_na_real),
            OwnedColumn::Character(x) => x.count_missing(),
            OwnedColumn::DateTime(x) => i64s(x.cells()),
            OwnedColumn::CivilDatetime(x) => i64s(x),
            OwnedColumn::Factor(x) => i32s(x.codes()),
        }
    }

    fn row(self, i: usize) -> Self {
        OwnedView(match self.0 {
            At::Table(t) if i < t.rows() => At::Row(t, i as u32),
            _ => At::Missing,
        })
    }

    /// Whether the table names the type `name`, or no type, as a document names
    /// none, so that a check holds its columns against the type that a caller
    /// states ([`Table::from_access()`]).
    fn record(self, name: &QualifiedName) -> Read<()> {
        if let At::Value(_) = self.0 {
            return self.value_at(name).map(|_| ());
        }
        match self.table_at().map(Table::of) {
            Some(t) if t.is_none_or(|t| t.name() == name) => Ok(()),
            _ => Err(self.not_value_of(name)),
        }
    }

    /// The first column named `name`, or its cell in the row, or the field `name`.
    fn member(self, name: &str) -> Self {
        if let At::Value(x) = self.0 {
            let found = x
                .fields()
                .zip(x.cells())
                .find(|(f, _)| f.name.as_str() == name);
            return found.map_or(OwnedView(At::Missing), |(_, x)| OwnedView::of(x));
        }
        let (At::Table(t) | At::Row(t, _)) = self.0 else {
            return match self.0 {
                At::Names(NamedViews(names)) => (names.iter().find(|(n, _)| *n == name))
                    .map_or(OwnedView(At::Missing), |(_, x)| *x),
                _ => OwnedView(At::Missing),
            };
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
            At::Value(x) => {
                let given = |(f, x): (&'a FieldDef, &Cell)| match x {
                    Cell::Omitted => None,
                    _ => Some(Cow::Borrowed(f.name.as_str())),
                };
                x.fields().zip(x.cells()).filter_map(given).collect()
            }
            _ => Vec::new(),
        }
    }

    /// The field at `index`, where the value's own declaration names it so.
    fn member_at(self, index: usize, name: &str) -> Self {
        if let At::Value(x) = self.0
            && let Some(f) = x.field_defs().get(index)
            && f.name.as_str() == name
        {
            return OwnedView::of(&x.cells()[index]);
        }
        self.member(name)
    }

    /// Whether `fields` are those that the value holds, which its cells follow.
    fn members_in_order(self, fields: &[FieldDef]) -> bool {
        match self.0 {
            At::Value(x) if std::ptr::eq(x.field_defs(), fields) => true,
            _ => {
                let members = self.members();
                let mut pairs = members.iter().zip(fields);
                members.len() <= fields.len() && pairs.all(|(k, f)| k == f.name.as_str())
            }
        }
    }

    /// A value of the struct that a newtype variant holds is a value of that variant.
    fn variant(self, name: &QualifiedName, def: &EnumDef) -> Read<Cow<'a, str>> {
        if let At::Value(x) = self.0
            && let Some(v) = def.newtype_of(x.value_type().name())
        {
            return Ok(Cow::Owned(v.name.to_string()));
        }
        let x = self.value_at(name)?;
        let variant = x.variant().ok_or_else(|| self.not_value_of(name))?;
        Ok(Cow::Borrowed(variant))
    }

    fn implementor(
        self,
        _trait: &QualifiedName,
        _lookup: &dyn TypeLookup,
    ) -> Result<(QualifiedName, Option<String>), Unnamed> {
        self.value_type_name()
    }

    /// The type of the value, or the one that the table names; no member names it.
    fn value_type_name(self) -> Result<(QualifiedName, Option<String>), Unnamed> {
        if let At::Value(x) = self.0 {
            return Ok((x.value_type().name().clone(), None));
        }
        if self.table_at().is_none() {
            return Err(Unnamed::NotValue(self.found()));
        }
        self.table_at()
            .and_then(Table::of)
            .map(|t| (t.name().clone(), None))
            .ok_or_else(|| Unnamed::NotValue("a table without a type".to_string()))
    }

    fn same(self, other: Self) -> bool {
        match (self.0, other.0) {
            (At::Table(a), At::Table(b)) => std::ptr::eq(a, b),
            (At::Column(a), At::Column(b)) => std::ptr::eq(a, b),
            (At::Value(a), At::Value(b)) => a.is_shared(b),
            (At::Held(a), At::Held(b)) => std::ptr::eq(a, b),
            (At::Node(a), At::Node(b)) => std::ptr::eq(a, b),
            _ => false,
        }
    }
}

#[cfg(test)]
mod tests;
