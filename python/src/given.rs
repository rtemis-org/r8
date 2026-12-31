//! The members of a call that makes a value of a struct or a table, read through the
//! value-access trait before the core stores them.
//!
//! [`Arg`] is one handle over the call itself, whose members are the fields or the
//! columns of its class; an object of Python ([`PyView`]); and a value that the core
//! holds already ([`OwnedView`]), such as a struct within a struct, a default, or a
//! `Vec`.

use std::borrow::Cow;
use std::sync::Arc;

use rtemis_r8::access::{
    Access, Codes, ColumnFacts, Dense, Dimnames, Factor, HostZone, Indices, Names, Read, SemiNode,
    Sparse, Storage, Table, Unnamed, infer_column_type, is_na_real,
};
use rtemis_r8::ir::{Column, EnumDef, FieldDef, FieldType};
use rtemis_r8::metadata::{ColumnKind, TableMetadata};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::ValueKind;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::table::owned::OwnedView;
use rtemis_r8::value::{Cell, OwnedDirectory, OwnedFile};

use crate::capture::Node;
use crate::view::PyView;

/// A field of a call.
#[derive(Debug)]
pub enum Slot {
    /// The object that the call gives.
    Given(Node),
    /// A cell of the core: a default, or the field of the value that a change
    /// starts from.
    Held(Cell),
    /// The call leaves the field out, which has no default.
    Omitted,
}

/// The members of a call: each field of the class in declared order, and the
/// members that name no field.
#[derive(Debug)]
pub struct Call<'c> {
    /// The name of the variant whose class is called; `None` for a struct.
    pub variant: Option<&'c str>,
    /// The declarations of the fields.
    pub defs: &'c [FieldDef],
    /// The fields.
    pub slots: Vec<Slot>,
    /// The members of other names.
    pub unknown: Vec<(String, Node)>,
}

/// The columns of a call that makes a table.
#[derive(Debug)]
pub struct Columns {
    /// The number of rows, that of the first column with a length.
    pub rows: u64,
    /// The name and the cells of each column that the call gives, in its order.
    pub columns: Vec<(String, Node)>,
}

/// A handle to a call, an object, or a value of the core.
#[derive(Debug, Clone, Copy)]
pub enum Arg<'a> {
    /// The call that makes a value of a struct.
    Call(&'a Call<'a>),
    /// The call that makes a table.
    Table(&'a Columns),
    /// A row of its columns, from 0.
    Row(&'a Columns, usize),
    /// An object of Python, or a member that is left out.
    Object(PyView<'a>),
    /// A value of the core.
    Held(OwnedView<'a>),
}

use Arg::{Held, Object};

/// A member that is no part of the call.
static OMITTED: Cell = Cell::Omitted;

impl<'a> Arg<'a> {
    /// The handle of the node `n`.
    pub fn new(n: &'a Node) -> Self {
        Arg::of(PyView::new(n))
    }

    fn of(v: PyView<'a>) -> Self {
        match v.held() {
            Some(x) => Held(OwnedView::of(x)),
            None => Object(v),
        }
    }

    /// The handle of the field `s`.
    pub fn of_slot(s: &'a Slot) -> Self {
        match s {
            Slot::Given(n) => Arg::new(n),
            Slot::Held(x) => Held(OwnedView::of(x)),
            Slot::Omitted => Held(OwnedView::of(&OMITTED)),
        }
    }

    /// The handle of what is no call; a call has the reads of a record or of a table
    /// alone.
    fn leaf(self) -> Self {
        match self {
            Arg::Call(_) | Arg::Table(_) | Arg::Row(..) => Held(OwnedView::of(&OMITTED)),
            other => other,
        }
    }

    fn is_call(self) -> bool {
        matches!(self, Arg::Call(_) | Arg::Table(_) | Arg::Row(..))
    }
}

/// Evaluates `$body` with `$v`, the handle of an object or of a value of the core.
macro_rules! read {
    ($arg:expr, |$v:ident| $body:expr) => {
        match $arg.leaf() {
            Object($v) => $body,
            Held($v) => $body,
            _ => unreachable!(),
        }
    };
}

/// The same, where the result holds handles: `$of` makes an [`Arg`] of each.
macro_rules! read_parts {
    ($arg:expr, |$v:ident, $of:ident| $body:expr) => {
        match $arg.leaf() {
            Object($v) => {
                let $of = Arg::of;
                $body
            }
            Held($v) => {
                let $of = Held;
                $body
            }
            _ => unreachable!(),
        }
    };
}

/// The parts of a matrix or an array as handles of [`Arg`].
fn names<'a, A>(x: Option<Dimnames<A>>, of: impl Fn(A) -> Arg<'a>) -> Option<Dimnames<Arg<'a>>> {
    let one = |n: Names<A>| Names {
        seq: of(n.seq),
        len: n.len,
    };
    x.map(|x| x.into_iter().map(|n| n.map(one)).collect())
}

fn indices<'a, A>(x: Indices<A>, of: impl Fn(A) -> Arg<'a>) -> Indices<Arg<'a>> {
    Indices {
        seq: of(x.seq),
        len: x.len,
    }
}

impl<'a> Access<'a> for Arg<'a> {
    /// Python and the core count positions from 0.
    const POSITION_BASE: i64 = 0;

    fn is_absent(self) -> bool {
        !self.is_call() && read!(self, |v| v.is_absent())
    }
    fn is_absent_of(self, inner: &FieldType) -> bool {
        !self.is_call() && read!(self, |v| v.is_absent_of(inner))
    }
    fn is_null_of(self, inner: &FieldType) -> bool {
        !self.is_call() && read!(self, |v| v.is_null_of(inner))
    }
    fn is_missing_item(self) -> bool {
        !self.is_call() && read!(self, |v| v.is_missing_item())
    }
    fn is_omitted(self) -> bool {
        !self.is_call() && read!(self, |v| v.is_omitted())
    }
    fn all_missing(self) -> bool {
        read!(self, |v| v.all_missing())
    }
    fn logical(self) -> Read<bool> {
        read!(self, |v| v.logical())
    }
    fn integer(self) -> Read<i64> {
        read!(self, |v| v.integer())
    }
    fn position(self) -> Read<i64> {
        read!(self, |v| v.position())
    }
    fn double(self) -> Read<f64> {
        read!(self, |v| v.double())
    }
    fn character(self) -> Read<Cow<'a, str>> {
        read!(self, |v| v.character())
    }
    fn date(self) -> Read<i64> {
        read!(self, |v| v.date())
    }
    fn datetime(self) -> Read<i64> {
        read!(self, |v| v.datetime())
    }
    fn civil_datetime(self) -> Read<i64> {
        read!(self, |v| v.civil_datetime())
    }
    fn datetime_zone(self) -> Option<HostZone<'a>> {
        read!(self, |v| v.datetime_zone())
    }
    fn has_several_zones(self) -> bool {
        read!(self, |v| v.has_several_zones())
    }
    fn raw(self) -> Read<()> {
        read!(self, |v| v.raw())
    }
    fn bytes(self) -> Read<Cow<'a, [u8]>> {
        read!(self, |v| v.bytes())
    }

    fn semi_structured(self) -> Read<SemiNode<'a, Self>> {
        read_parts!(self, |v, of| Ok(match v.semi_structured()? {
            SemiNode::Null => SemiNode::Null,
            SemiNode::Logical(x) => SemiNode::Logical(x),
            SemiNode::Integer(x) => SemiNode::Integer(x),
            SemiNode::Double(x) => SemiNode::Double(x),
            SemiNode::Character(x) => SemiNode::Character(x),
            SemiNode::List(n) => SemiNode::List(n),
            SemiNode::Map(m) => SemiNode::Map(m.into_iter().map(|(k, x)| (k, of(x))).collect()),
        }))
    }

    fn file(self, ty: &FieldType) -> Read<Arc<OwnedFile>> {
        read!(self, |v| v.file(ty))
    }
    fn directory(self, ty: &FieldType) -> Read<Arc<OwnedDirectory>> {
        read!(self, |v| v.directory(ty))
    }
    fn host_class(self, host: &str, class: &str, package: Option<&str>) -> Read<()> {
        read!(self, |v| v.host_class(host, class, package))
    }

    fn vec(self, element: &FieldType) -> Read<usize> {
        read!(self, |v| v.vec(element))
    }
    fn item(self, i: usize) -> Self {
        read_parts!(self, |v, of| of(v.item(i)))
    }
    fn f64_slice(self) -> Option<&'a [f64]> {
        read!(self, |v| v.f64_slice())
    }
    fn i32_slice(self) -> Option<&'a [i32]> {
        read!(self, |v| v.i32_slice())
    }
    fn text_codes(self) -> Option<(&'a [i32], Vec<&'a str>)> {
        read!(self, |v| v.text_codes())
    }
    fn each_double_in(self, start: usize, end: usize, f: impl FnMut(usize, Read<Option<f64>>)) {
        read!(self, |v| v.each_double_in(start, end, f))
    }
    /// A `NaN` of a `Vec` of doubles is a missing integer, as one of a list is.
    fn each_integer_in(
        self,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize, Read<Option<i64>>),
    ) {
        match (self, self.f64_slice()) {
            (Held(v), Some(x)) => v.each_integer_in(start, end, |i, read| {
                f(i, if x[i].is_nan() { Ok(None) } else { read })
            }),
            _ => read!(self, |v| v.each_integer_in(start, end, f)),
        }
    }

    fn count_nan_as_missing(self, ty: &FieldType, n: usize) -> usize {
        match (self, self.f64_slice()) {
            (Held(_), Some(x)) if !matches!(ty, FieldType::Double(_)) => {
                x.iter().filter(|&&x| x.is_nan() && !is_na_real(x)).count()
            }
            _ => read!(self, |v| v.count_nan_as_missing(ty, n)),
        }
    }

    /// An `int` object that a double holds is stored for one without a message, so
    /// the numbers of a list have the storage of the core only where one is a
    /// `float`: a `float` given for an integer is reported, also in a list. An
    /// array and a `Vec` state the storage of their cells.
    fn storage(self) -> Option<Storage> {
        match self.leaf() {
            Object(v) => v.storage_of_objects(),
            Held(v) => v.storage(),
            _ => None,
        }
    }

    fn has_ordered_names(self) -> bool {
        read!(self, |v| v.has_ordered_names())
    }
    fn map(self, value: &FieldType, ordered: bool) -> Read<usize> {
        read!(self, |v| v.map(value, ordered))
    }
    fn each_entry(
        self,
        value: &FieldType,
        ordered: bool,
        mut f: impl FnMut(usize, Read<(Cow<'a, str>, Self)>),
    ) {
        read_parts!(self, |v, of| v
            .each_entry(value, ordered, |i, e| f(i, e.map(|(k, x)| (k, of(x))))))
    }

    /// A factor of declared levels takes a list of labels, and one whose values state their
    /// levels a `Categorical` or an `Ordinal` alone.
    fn factor(self, declared: Option<&[Box<str>]>, ordered: bool) -> Read<Factor<'a, Self>> {
        if let Object(v) = self
            && (declared.is_none() || !v.is_list())
        {
            let ordered = declared.is_none().then_some(ordered);
            return Err(v.mismatch(ValueKind::Factor { ordered }));
        }
        read_parts!(self, |v, of| {
            let f = v.factor(declared, ordered)?;
            Ok(Factor {
                levels: f.levels,
                codes: match f.codes {
                    Codes::Host(x, n) => Codes::Host(of(x), n),
                    Codes::Owned(x) => Codes::Owned(x),
                },
                problems: f.problems,
                stated: f.stated,
            })
        })
    }

    fn dense(self, element: &FieldType) -> Read<Dense<Self>> {
        read_parts!(self, |v, of| {
            let d = v.dense(element)?;
            Ok(Dense {
                shape: d.shape,
                data: of(d.data),
                dimnames: names(d.dimnames, of),
                len: d.len,
                problems: d.problems,
            })
        })
    }

    fn sparse(self, element: &FieldType) -> Read<Sparse<Self>> {
        read_parts!(self, |v, of| {
            let s = v.sparse(element)?;
            Ok(Sparse {
                shape: s.shape,
                data: of(s.data),
                len: s.len,
                indptr: indices(s.indptr, of),
                indices: indices(s.indices, of),
                dimnames: names(s.dimnames, of),
                problems: s.problems,
            })
        })
    }

    fn table<C: Column>(self, columns: &[C], open: bool) -> Read<Table<'a, Self>> {
        if let Arg::Table(t) = self {
            let column = |(k, n): &'a (String, Node)| (Cow::Borrowed(&**k), Arg::new(n));
            let columns = t.columns.iter().map(column).collect();
            return Ok(Table::new(t.rows, columns, Vec::new()));
        }
        read_parts!(self, |v, of| {
            let t = v.table(columns, open)?;
            let columns = t.columns.into_iter().map(|(k, x)| (k, of(x)));
            Ok(Table::new(t.rows, columns.collect(), t.problems))
        })
    }

    /// A table keeps the types and the facts of its columns. A call stores the type of
    /// each column that the class does not declare, such as the zone of its date-times.
    fn table_metadata<C: Column>(
        self,
        columns: &[C],
        table: &Table<'a, Self>,
    ) -> Read<Cow<'a, TableMetadata>> {
        if let Held(v) = self {
            return v.table_metadata(columns, &v.table(columns, true)?);
        }
        let mut out = TableMetadata::builder(table.columns.len());
        for (name, cells) in &table.columns {
            let declared = columns.iter().any(|c| c.field().name.as_str() == &**name);
            let ty = match declared {
                true => None,
                false => infer_column_type(self, name, *cells),
            };
            out.push(ty, ColumnFacts::default());
        }
        Ok(Cow::Owned(out.finish()))
    }

    fn column_kind(self, name: &str, cells: Self) -> Read<ColumnKind> {
        match (self, cells) {
            (Object(v), Object(cells)) => v.column_kind(name, cells),
            (_, cells) => read!(cells, |x| x.column_kind(name, x)),
        }
    }

    fn row(self, i: usize) -> Self {
        if let Arg::Table(t) = self {
            return Arg::Row(t, i);
        }
        read_parts!(self, |v, of| of(v.row(i)))
    }

    /// A field of a struct takes a value of its class, and refuses a dictionary.
    fn record(self, name: &QualifiedName) -> Read<()> {
        match self {
            Object(v) => Err(v.not_value_of(name)),
            Held(v) => v.record(name),
            _ => Ok(()),
        }
    }

    fn member(self, name: &str) -> Self {
        let column = |t: &'a Columns| t.columns.iter().find(|(k, _)| k == name);
        let column = |t| column(t).map(|(_, n)| Arg::new(n));
        let omitted = Held(OwnedView::of(&OMITTED));
        let c = match self {
            Arg::Call(c) => c,
            Arg::Table(t) => return column(t).unwrap_or(omitted),
            Arg::Row(t, i) => return column(t).map_or(omitted, |x| x.item(i)),
            _ => return read_parts!(self, |v, of| of(v.member(name))),
        };
        let at = c.defs.iter().position(|f| f.name.as_str() == name);
        let unknown = || c.unknown.iter().find(|(k, _)| k == name);
        match at {
            Some(i) => Arg::of_slot(&c.slots[i]),
            None => unknown().map_or(omitted, |(_, n)| Arg::new(n)),
        }
    }

    fn member_at(self, index: usize, name: &str) -> Self {
        match self {
            Arg::Call(c) if c.defs.get(index).is_some_and(|f| f.name.as_str() == name) => {
                Arg::of_slot(&c.slots[index])
            }
            call if call.is_call() => self.member(name),
            other => read_parts!(other, |v, of| of(v.member_at(index, name))),
        }
    }

    fn members(self) -> Vec<Cow<'a, str>> {
        let c = match self {
            Arg::Call(c) => c,
            Arg::Table(t) | Arg::Row(t, _) => {
                let names = t.columns.iter().map(|(k, _)| Cow::Borrowed(&**k));
                return names.collect();
            }
            _ => return read!(self, |v| v.members()),
        };
        let given = c.defs.iter().zip(&c.slots);
        let given = given.filter(|(_, s)| !matches!(s, Slot::Omitted));
        let names = given.map(|(f, _)| f.name.as_str());
        let names = names.chain(c.unknown.iter().map(|(k, _)| k.as_str()));
        names.map(Cow::Borrowed).collect()
    }

    fn members_in_order(self, fields: &[FieldDef]) -> bool {
        match self {
            Arg::Call(c) => c.unknown.is_empty() && c.defs.len() == fields.len(),
            other => read!(other, |v| v.members_in_order(fields)),
        }
    }

    fn variant(self, name: &QualifiedName, def: &EnumDef) -> Read<Cow<'a, str>> {
        match self {
            Arg::Call(Call {
                variant: Some(v), ..
            }) => Ok(Cow::Borrowed(v)),
            other => read!(other, |v| v.variant(name, def)),
        }
    }

    fn implementor(
        self,
        r#trait: &QualifiedName,
        lookup: &dyn TypeLookup,
    ) -> Result<(QualifiedName, Option<String>), Unnamed> {
        read!(self, |v| v.implementor(r#trait, lookup))
    }

    fn value_type_name(self) -> Result<(QualifiedName, Option<String>), Unnamed> {
        read!(self, |v| v.value_type_name())
    }

    fn owned_cell(self) -> Option<Cell> {
        match self {
            Held(v) => v.owned_cell(),
            _ => None,
        }
    }

    fn same(self, other: Self) -> bool {
        match (self, other) {
            (Arg::Call(a), Arg::Call(b)) => std::ptr::eq(a, b),
            (Arg::Table(a), Arg::Table(b)) => std::ptr::eq(a, b),
            (Arg::Row(a, i), Arg::Row(b, j)) => std::ptr::eq(a, b) && i == j,
            (Object(a), Object(b)) => a.same(b),
            (Held(a), Held(b)) => a.same(b),
            _ => false,
        }
    }
}
