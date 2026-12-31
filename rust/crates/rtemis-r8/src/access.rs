//! The value-access trait: a read-only view of a value in R8's data model.
//!
//! [`Access`] is implemented once per host form of a value: [`Json`] reads a
//! value's JSON form, and the R package reads R objects in place. The
//! validator ([`crate::validate`]) and the rule evaluator are generic over the
//! trait, so every host checks the same constraints and rules, and errors
//! carry the JSON Pointer of the JSON form whatever the host form.
//!
//! An implementation reads its own form and reports a problem with that form
//! as a [`Form`] error, such as a date string that is not canonical or an R
//! value with extra attributes. The validator checks the declared constraints
//! on what the implementation reads: bounds, lengths, patterns, levels,
//! uniqueness, and rules.
//!
//! A handle is `Copy`. A handle that names an absent member is valid and
//! reports [`Access::is_absent`].
//!
//! The trait is public so that host bindings can implement it. Before 1.0, a
//! new minor version may change its shape.

use std::borrow::Cow;

pub use crate::canonical::{Json, json_kind};
use crate::canonical::{civil_datetime_micros, date_days, datetime_micros};
use crate::ir::{EnumDef, FieldDef, FieldType, VariantKind};
use crate::metadata::{ColumnKind, TableMetadata};
use crate::name::QualifiedName;
use crate::name_index::{Found, NameIndex};
use crate::problem::{Problem, ValueForm, ValueKind};
use crate::rules::TypeLookup;

/// An attribute that a host form carries beyond its stored form: its name,
/// and the attribute that holds it where it is an attribute of an attribute
/// that the stored form keeps without it, such as the names of R's
/// `dimnames`; or a bit of the host's object that the stored form does not
/// set, such as R's S4 bit.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HostAttribute {
    /// The attribute's name, or the bit's, such as `S4`.
    pub name: String,
    /// The attribute that holds it, `None` for an attribute of the form.
    pub of: Option<String>,
    /// Whether it is a bit of the host's object rather than an attribute.
    pub bit: bool,
}

impl HostAttribute {
    /// An attribute of the form.
    pub fn new(name: impl Into<String>) -> Self {
        HostAttribute {
            name: name.into(),
            of: None,
            bit: false,
        }
    }

    /// The attribute `name` of the attribute `of`.
    pub fn of(name: impl Into<String>, of: impl Into<String>) -> Self {
        HostAttribute {
            name: name.into(),
            of: Some(of.into()),
            bit: false,
        }
    }

    /// The bit `name` of the host's object, such as R's S4 bit.
    pub fn bit(name: impl Into<String>) -> Self {
        HostAttribute {
            name: name.into(),
            of: None,
            bit: true,
        }
    }
}

/// The attributes that a host form carries beyond those of its stored form
/// ([`Access::attributes`]).
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct HostAttributes {
    /// The attributes, in the host's order; empty where the form carries none.
    pub attributes: Vec<HostAttribute>,
    /// Whether the form without them holds the same values: `false` where an
    /// attribute makes it another kind of object, such as R's `class` of a
    /// factor or of a `difftime`, or the `dim` of a matrix, which the
    /// validator refuses whatever its options.
    pub removable: bool,
}

/// A table given in a form of the host other than a plain data frame, such
/// as R's tibble or `data.table` ([`Access::host_table`]): the stored form
/// keeps its columns and rows, and drops the form's class and what the form
/// keeps beside its columns (`stored_as_data_frame`).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HostTable {
    /// The host's name of the form given, such as `"grouped tibble"` or
    /// `"data.table"`.
    pub form: String,
    /// What the form declares over its columns, which the stored form drops.
    pub dropped: Vec<TableMeta>,
}

/// A declaration of a host's table over its columns, which a data frame does
/// not hold ([`HostTable`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TableMeta {
    /// Groups by the columns named, such as R's `dplyr::group_by()`; none for
    /// a grouping of each row.
    Groups(Vec<String>),
    /// A key on the columns named, by which the rows are sorted, such as R's
    /// `data.table::setkey()`.
    Key(Vec<String>),
}

/// The classes of a host form of a date or a date-time that differ from those
/// of its stored form ([`Access::held_class`]): R's `c("POSIXt", "POSIXct")`,
/// the stored form's classes in another order (`class_reordered`), or a
/// subclass before them, such as `data.table`'s `c("IDate", "Date")`
/// (`class_dropped`). The stored form keeps every item and takes its own
/// classes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HeldClass {
    /// The host form's classes, in the host's order.
    pub given: Vec<String>,
    /// The stored form's classes, in their order.
    pub stored: Vec<String>,
}

impl HeldClass {
    /// Whether the classes given are those of the stored form in another
    /// order, so that the stored form drops none of them.
    pub fn is_reordered(&self) -> bool {
        self.given.len() == self.stored.len() && self.given.iter().all(|c| self.stored.contains(c))
    }
}

/// A node of a value of `type_semi_structured()` as its host form holds it
/// ([`Access::semi_structured`]): one of the seven kinds of a value without
/// a declared type, with a scalar's value, the length of a list, whose items
/// [`Access::item`] reads, or the entries of a map in the host's order, each
/// name with a handle to its value. [`crate::semi_structured`] walks the
/// nodes for every reader of the value.
#[derive(Debug, Clone)]
pub enum SemiNode<'a, A> {
    /// No value.
    Null,
    /// A logical.
    Logical(bool),
    /// An integer of R8's domain, -2147483647 to 2147483647.
    Integer(i32),
    /// A finite double; `-0` reads as itself.
    Double(f64),
    /// A string.
    Character(Cow<'a, str>),
    /// A list of this many items.
    List(usize),
    /// A map: each name with its value, in the host's order.
    Map(Vec<(Cow<'a, str>, A)>),
}

impl<A> SemiNode<'_, A> {
    /// The node's kind, as a message names it: "null", "a logical", "an
    /// integer", "a double", "a string", "a list", or "a map".
    pub fn kind(&self) -> &'static str {
        match self {
            SemiNode::Null => "null",
            SemiNode::Logical(_) => "a logical",
            SemiNode::Integer(_) => "an integer",
            SemiNode::Double(_) => "a double",
            SemiNode::Character(_) => "a string",
            SemiNode::List(_) => "a list",
            SemiNode::Map(_) => "a map",
        }
    }
}

/// A problem with a value's host form.
#[derive(Debug, Clone, PartialEq)]
pub struct Form {
    /// A stable code, such as `invalid_date` or `unknown_attributes`.
    pub code: &'static str,
    /// A JSON Pointer suffix below the value read, empty for the value itself.
    pub suffix: String,
    /// The parts of the problem: what the value fails, and the value found.
    /// A reader that states the problem as text gives [`Problem::Text`].
    /// Boxed, so a read's result stays small.
    pub parts: Box<(Problem, Option<crate::rules::Shown>)>,
}

impl Form {
    /// A problem with the value itself, with the code `code`, stated as the
    /// text `message`.
    pub fn new(code: &'static str, message: impl Into<String>) -> Self {
        Form::problem(code, crate::problem::Problem::Text(message.into()), None)
    }

    /// `(code, form, found) -> Form`: the text `found` of a document is not of
    /// the form `form` ([`crate::problem::Problem::TextForm`]). The text is the
    /// value found, which a `sensitive` field withholds.
    fn text_form(code: &'static str, form: String, found: &str) -> Self {
        let found = crate::rules::Shown::string(found);
        Form::problem(code, crate::problem::Problem::TextForm(form), Some(found))
    }

    /// A problem with the value itself, stated by its parts. Its message is
    /// worded when it is read ([`Form::message`]), so that a validation
    /// words only the problems it lists.
    pub fn problem(
        code: &'static str,
        problem: crate::problem::Problem,
        found: Option<crate::rules::Shown>,
    ) -> Self {
        Form {
            code,
            suffix: String::new(),
            parts: Box::new((problem, found)),
        }
    }

    /// `(difference, form) -> Form`: `declaration_changed`, the refusal of a value or a
    /// table made under another declaration than the registered one, where a field takes
    /// one of the registered. `form` is the host's form of a value of the type.
    pub fn other_declaration(
        difference: crate::update::OtherDeclaration,
        form: Option<crate::problem::ValueForm>,
    ) -> Self {
        let expected = crate::problem::Problem::ValueOf {
            of: difference.name.clone(),
            form,
            relation: Some(crate::problem::ValueRelation::OtherDeclaration(Box::new(
                difference,
            ))),
        };
        Form::problem("declaration_changed", expected, None)
    }

    /// `number -> Form`: `not_exact`, a host's whole number that a double does
    /// not hold exactly, written in digits or by its size.
    pub fn not_exact(number: &str) -> Self {
        let sentence =
            |x: &str| format!("{x} is a whole number that a double does not hold exactly");
        let problem = Problem::Quoted {
            text: sentence(number),
            withheld: sentence("the value"),
        };
        Form::problem("not_exact", problem, None)
    }

    /// `ty -> Form`: `na_value`, the host's `NA`, the missing value of every
    /// atomic type, given for a value of the field type `ty`, which admits
    /// none.
    pub fn na_value(ty: &crate::ir::FieldType) -> Self {
        Form::missing_value(ty, crate::rules::Shown::Missing)
    }

    /// `(ty, found) -> Form`: [`Form::na_value()`] of a missing value that the host shows
    /// as `found`, such as its `NaN`.
    pub fn missing_value(ty: &crate::ir::FieldType, found: crate::rules::Shown) -> Self {
        let present = Problem::Present(Box::new(ty.clone()));
        Form::problem("na_value", present, Some(found))
    }

    /// `ty -> Form`: the problem of a `NaN` that a host gives for a value of the type `ty`,
    /// `not_integer` for a whole number and `nan_value` for a date or a date-time, whose
    /// storage holds no `NaN`. `None` for a type that no host writes as a double, and for
    /// a double, whose bounds alone refuse a `NaN`.
    pub fn nan(ty: &crate::ir::FieldType) -> Option<Self> {
        use crate::ir::FieldType as F;
        use crate::problem::ValueKind as K;
        let kind = match ty.present() {
            F::Integer(_) | F::Position => return Some(not_integer(f64::NAN)),
            F::Date => K::Date,
            F::CivilDatetime => K::CIVIL_DATETIME,
            t if t.is_posixct() => K::DATETIME,
            _ => return None,
        };
        let problem = Problem::Kind { kind, form: None };
        let found = crate::rules::Shown::number(f64::NAN);
        Some(Form::problem("nan_value", problem, Some(found)))
    }

    /// The message in the host-neutral syntax: the text of a problem stated
    /// as text, the sentence of its parts otherwise.
    pub fn message(&self) -> Cow<'_, str> {
        match &*self.parts {
            (Problem::Text(t) | Problem::Quoted { text: t, .. }, _) => Cow::Borrowed(t),
            _ => Cow::Owned(self.sentence(&crate::problem::Neutral)),
        }
    }

    /// The message in the syntax `s`: the text of a problem stated as text,
    /// the sentence of its parts otherwise.
    pub fn sentence(&self, s: &dyn crate::problem::Syntax) -> String {
        match &*self.parts {
            (Problem::Text(t), _) => t.clone(),
            (Problem::Quoted { text, withheld }, _) => {
                crate::problem::quoted(text, withheld, s).to_string()
            }
            (problem, found) => problem.sentence(&[], found.as_ref(), None, None, s),
        }
    }

    /// Withholds the value found ([`crate::rules::Shown::Sensitive`]).
    pub fn withhold(&mut self) {
        self.parts.0.withhold();
        if let Some(f) = &mut self.parts.1 {
            *f = crate::rules::Shown::Sensitive;
        }
    }

    /// [`Form::message`], taking the form.
    pub fn into_message(self) -> String {
        match *self.parts {
            (Problem::Text(t) | Problem::Quoted { text: t, .. }, _) => t,
            (problem, found) => {
                problem.sentence(&[], found.as_ref(), None, None, &crate::problem::Neutral)
            }
        }
    }

    /// The same problem, at `suffix` below the value read.
    pub fn at(mut self, suffix: impl Into<String>) -> Self {
        self.suffix = suffix.into();
        self
    }

    /// `type_mismatch`: the value, read in `form`, is not of the kind `want`;
    /// `found` names the value found.
    pub fn mismatch(
        want: crate::problem::ValueKind,
        form: Option<crate::problem::ValueForm>,
        found: &str,
    ) -> Self {
        Form::mismatch_shown(want, form, crate::rules::Shown::Kind(found.to_string()))
    }

    /// [`Form::mismatch`] of the value found as a typed value, such as a
    /// host's class ([`crate::rules::Shown::Class`]).
    pub fn mismatch_shown(
        want: crate::problem::ValueKind,
        form: Option<crate::problem::ValueForm>,
        found: crate::rules::Shown,
    ) -> Self {
        Form::type_mismatch(
            crate::problem::Problem::Kind { kind: want, form },
            Some(found),
        )
    }

    /// `(expected, found) -> Form`: the problem `type_mismatch`, a value that
    /// is not what `expected` states, such as a kind ([`Form::mismatch`]), a
    /// value of a named type, or a host's class; `found` names the value
    /// found.
    pub fn type_mismatch(
        expected: crate::problem::Problem,
        found: Option<crate::rules::Shown>,
    ) -> Self {
        Form::problem("type_mismatch", expected, found)
    }
}

/// A read from a host form.
pub type Read<T> = Result<T, Form>;

/// Why a value of a `dyn()` or `subtype()` type does not name its type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Unnamed {
    /// The value names no type, or one that is not known.
    Unknown(crate::rules::ImplementorError),
    /// The host's object is not a value of an R8 type: what it is.
    NotValue(String),
}

/// The names of the dimensions of a matrix or an array: per dimension, a
/// handle over its names, or `None` for a dimension without names.
pub type Dimnames<A> = Vec<Option<Names<A>>>;

/// A sequence handle over the names of one dimension, and their number,
/// read in place; a missing name reads as `NA`.
pub struct Names<A> {
    /// A sequence handle over strings.
    pub seq: A,
    /// The number of names.
    pub len: usize,
}

/// The problem of a value that nests deeper than a value may.
pub fn too_deep() -> Form {
    let max = crate::validate::MAX_NESTING;
    Form::new(
        "too_deep",
        format!(
            "a value must nest at most {max} levels deep, so that every JSON parser reads its document; hold a longer chain in a type_vec()"
        ),
    )
}

impl<'a, A: Access<'a>> Names<A> {
    /// Calls `f` with consecutive blocks of at most 4096 names, in order.
    pub fn each_block(&self, mut f: impl FnMut(&[Cow<'a, str>])) {
        let mut buf: Vec<Cow<'a, str>> = Vec::with_capacity(self.len.min(BLOCK));
        let mut start = 0;
        while start < self.len {
            let end = (start + BLOCK).min(self.len);
            buf.clear();
            self.seq.each_character_in(start, end, |_, r| {
                buf.push(match r {
                    Ok(Some(s)) => s,
                    _ => Cow::Borrowed("NA"),
                })
            });
            f(&buf);
            start = end;
        }
    }

    /// Whether two sequences hold the same names.
    pub fn same<B: Access<'a>>(&self, other: &Names<B>) -> bool {
        if self.len != other.len {
            return false;
        }
        let mut start = 0;
        let mut same = true;
        self.each_block(|a| {
            if same {
                let end = start + a.len();
                let mut k = 0;
                other.seq.each_character_in(start, end, |_, r| {
                    let b = match &r {
                        Ok(Some(s)) => s.as_ref(),
                        _ => "NA",
                    };
                    same &= a[k] == b;
                    k += 1;
                });
                start = end;
            }
        });
        same
    }
}

/// Whether two matrices' dimension names are the same: equal in number, and
/// per dimension both absent or the same names.
pub fn same_dimnames<'a, A: Access<'a>>(x: &Option<Dimnames<A>>, y: &Option<Dimnames<A>>) -> bool {
    match (x, y) {
        (None, None) => true,
        (Some(x), Some(y)) => {
            x.len() == y.len()
                && x.iter().zip(y).all(|(a, b)| match (a, b) {
                    (None, None) => true,
                    (Some(a), Some(b)) => a.same(b),
                    _ => false,
                })
        }
        _ => false,
    }
}

/// The names of the dimensions of the matrix document `m`, of either form,
/// whose extents are `shape`; `None` where no dimension has names. Names that do
/// not fit the extents are a problem ([`dimnames_form`]).
fn document_dimnames<'a, N: Node<'a>>(
    m: N,
    shape: &[u64],
    problems: &mut Vec<Form>,
) -> Option<Dimnames<JsonOf<N>>> {
    let dn = m.get("dimnames")?;
    let ok = dn.array_len().is_some_and(|n| {
        n == shape.len()
            && shape.iter().enumerate().all(|(i, &len)| {
                let names = dn.item(i).expect("an item below the array's length");
                names.is_null()
                    || names.array_len().is_some_and(|a| {
                        a as u64 == len
                            && (0..a).all(|j| names.item(j).is_some_and(Node::is_string))
                    })
            })
    });
    if !ok {
        problems.push(dimnames_form());
    }
    let names: Dimnames<JsonOf<N>> = (0..dn.array_len()?)
        .map(|i| {
            let names = dn.item(i).expect("an item below the array's length");
            names.array_len().map(|len| Names {
                seq: JsonOf::V(names),
                len,
            })
        })
        .collect();
    names.iter().any(Option::is_some).then_some(names)
}

/// A dense matrix or array: its shape and a sequence handle over its values
/// in column-major order.
pub struct Dense<A> {
    /// The extent of each dimension.
    pub shape: Vec<u64>,
    /// A sequence handle over the values.
    pub data: A,
    /// The names of the dimensions, when the matrix has them.
    pub dimnames: Option<Dimnames<A>>,
    /// The number of values `data` holds.
    pub len: usize,
    /// Problems with the host form that leave the data readable.
    pub problems: Vec<Form>,
}

/// A sparse matrix in compressed sparse column form, whose structure the
/// implementation has checked: its shape and a sequence handle over its
/// stored values.
pub struct Sparse<A> {
    /// The number of rows and columns.
    pub shape: [u64; 2],
    /// A sequence handle over the stored values.
    pub data: A,
    /// The number of stored values.
    pub len: usize,
    /// The `ncol + 1` offsets of the columns' values.
    pub indptr: Indices<A>,
    /// The row index of each value.
    pub indices: Indices<A>,
    /// The names of the rows and of the columns, when the matrix has them, as
    /// a dense matrix holds them.
    pub dimnames: Option<Dimnames<A>>,
    /// Problems with the host form that leave the data readable.
    pub problems: Vec<Form>,
}

/// The problem of names that do not fit the dimensions of a matrix or an
/// array, of either form.
pub fn dimnames_form() -> Form {
    Form::new(
        "matrix_form",
        "`dimnames` must hold null or one string per index for each dimension",
    )
    .at("/dimnames")
}

/// A sequence handle over the offsets or the row indices of a sparse
/// matrix, and their number. The validator checks the compressed sparse
/// column structure with [`is_csc_well_formed`]; an item that is not a
/// non-negative whole number reads as [`INVALID_INDEX`].
pub struct Indices<A> {
    /// A sequence handle over whole numbers.
    pub seq: A,
    /// The number of items.
    pub len: usize,
}

/// The message of the `sparse_form` problem that [`is_csc_well_formed`]
/// detects.
pub const CSC_FORM: &str = "a sparse matrix must be in compressed sparse column form: `indptr` holds ncol + 1 non-decreasing offsets from 0 to the number of values, and the row `indices` of each column increase and lie below nrow";

/// The value read for an item of [`Indices`] that is not a non-negative
/// whole number.
pub const INVALID_INDEX: u64 = u64::MAX;

impl<'a, A: Access<'a>> Indices<A> {
    /// The number of items.
    pub fn len(&self) -> usize {
        self.len
    }

    /// Whether the sequence has no items.
    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    /// Calls `f` with each item of `start..end`, in order.
    pub fn each_in(&self, start: usize, end: usize, mut f: impl FnMut(usize, u64)) {
        if let Some(s) = self.seq.i32_slice() {
            for (k, &x) in s[start..end].iter().enumerate() {
                f(start + k, u64::try_from(x).unwrap_or(INVALID_INDEX));
            }
            return;
        }
        self.seq.each_integer_in(start, end, |i, r| {
            f(
                i,
                match r {
                    Ok(Some(x)) => u64::try_from(x).unwrap_or(INVALID_INDEX),
                    _ => INVALID_INDEX,
                },
            )
        });
    }

    /// Reads items `start..start + buf.len()` into `buf`, and returns how
    /// many it read.
    pub fn read(&self, start: usize, buf: &mut [u64]) -> usize {
        let end = (start + buf.len()).min(self.len);
        self.each_in(start, end, |i, x| buf[i - start] = x);
        end.saturating_sub(start)
    }

    /// Calls `f` with consecutive blocks of at most 4096 items, in order.
    pub fn each_block(&self, mut f: impl FnMut(&[u64])) {
        let mut buf = vec![0u64; self.len.min(BLOCK)];
        let mut start = 0;
        while start < self.len {
            let got = self.read(start, &mut buf);
            if got == 0 {
                break;
            }
            f(&buf[..got]);
            start += got;
        }
    }

    /// Whether two sequences hold the same items.
    pub fn same<B: Access<'a>>(&self, other: &Indices<B>) -> bool {
        if self.len != other.len {
            return false;
        }
        let mut b = vec![0u64; self.len.min(BLOCK)];
        let mut start = 0;
        let mut same = true;
        self.each_block(|a| {
            if same {
                other.read(start, &mut b[..a.len()]);
                same = a == &b[..a.len()];
                start += a.len();
            }
        });
        same
    }
}

/// The number of items a reader of [`Indices`] holds at once.
const BLOCK: usize = 4096;

/// A table: its number of rows and its columns, each a sequence handle over
/// the column's cells, in the host's order.
pub struct Table<'a, A> {
    /// The number of rows.
    pub rows: u64,
    /// Each column's name and a sequence handle over its cells.
    pub columns: Vec<(Cow<'a, str>, A)>,
    /// Problems with the host form of the table as a whole.
    pub problems: Vec<Form>,
    /// The positions of the columns' names, for [`Table::find`].
    index: NameIndex,
}

impl<'a, A: Copy> Table<'a, A> {
    /// A table of `rows` rows and the columns `columns`, with the problems of
    /// its host form.
    pub fn new(rows: u64, columns: Vec<(Cow<'a, str>, A)>, problems: Vec<Form>) -> Self {
        let index = NameIndex::new(columns.len());
        Table {
            rows,
            columns,
            problems,
            index,
        }
    }

    /// Where the column `name` is among the columns, in time that does not
    /// grow with the columns ([`crate::name_index`]).
    pub fn find(&self, name: &str) -> Found {
        self.index.find(name, |i| &self.columns[i].0)
    }

    /// The handle of the first column named `name`.
    pub fn column(&self, name: &str) -> Option<A> {
        self.find(name).first().map(|i| self.columns[i].1)
    }
}

/// The columns of a table that a call names, read by
/// [`Access::columns_by_name()`]: for each name, where the whole table holds
/// it and the handle of its first column, beside the table's rows, its width,
/// and the metadata of all its columns.
#[derive(Debug)]
pub struct ColumnsByName<'a, A> {
    /// The number of rows.
    pub rows: u64,
    /// The number of columns of the whole table.
    pub width: usize,
    /// Each name asked for, in order: where the table holds it, by its
    /// position among all the table's columns, and the handle of the first
    /// column of the name.
    pub columns: Vec<(Found, Option<A>)>,
    /// The metadata of all the table's columns, by position
    /// ([`Access::table_metadata()`]).
    pub meta: Cow<'a, TableMetadata>,
}

impl<'a, A: Copy> ColumnsByName<'a, A> {
    /// The columns `names` of the table `t`, read whole, whose metadata is
    /// `meta`.
    pub fn of_table(t: &Table<'a, A>, meta: Cow<'a, TableMetadata>, names: &[&str]) -> Self {
        let columns = names
            .iter()
            .map(|n| {
                let found = t.find(n);
                (found, found.first().map(|i| t.columns[i].1))
            })
            .collect();
        ColumnsByName {
            rows: t.rows,
            width: t.columns.len(),
            columns,
            meta,
        }
    }

    /// The columns `names` of `table`, read whole ([`Access::table()`] and
    /// [`Access::table_metadata()`]): the default of
    /// [`Access::columns_by_name()`], and the path of a host's override for a
    /// table that it does not read by name.
    pub fn read_whole<C: crate::ir::Column>(
        table: A,
        columns: &[C],
        open: bool,
        names: &[&str],
    ) -> Read<Self>
    where
        A: Access<'a>,
    {
        let t = table.table(columns, open)?;
        let meta = table.table_metadata(columns, &t)?;
        Ok(Self::of_table(&t, meta, names))
    }
}

/// What a value says of a column of a table beyond its type: the facts that
/// the table's metadata holds for the column
/// ([`crate::metadata::TableMetadata::facts`]).
#[derive(Debug, Clone, Default, PartialEq)]
#[non_exhaustive]
pub struct ColumnFacts {
    /// The unit of the cells.
    pub unit: Option<String>,
    /// The description.
    pub description: Option<String>,
    /// The column whose original texts this column holds, as a companion column
    /// of a read holds those of the cells that the read replaced.
    pub of: Option<String>,
    /// The name that the column had before a cleaning of names
    /// (`name::clean`), where the cleaning keeps it.
    pub source_name: Option<String>,
    /// Whether the column is sensitive: a print, a message, and a report withhold its
    /// cells, and a column computed from it is sensitive too.
    pub sensitive: bool,
}

impl ColumnFacts {
    /// The facts of a column that is sensitive and has no other fact.
    pub const SENSITIVE: ColumnFacts = ColumnFacts {
        unit: None,
        description: None,
        of: None,
        source_name: None,
        sensitive: true,
    };

    /// Whether the column has no fact.
    pub fn is_empty(&self) -> bool {
        !self.sensitive && !self.has_texts()
    }

    /// Whether the column has a fact that is a text.
    pub(crate) fn has_texts(&self) -> bool {
        !(self.unit.is_none()
            && self.description.is_none()
            && self.of.is_none()
            && self.source_name.is_none())
    }
}

/// A column of a table as the checks of facts read it: whether it holds texts,
/// and the column that its fact `of` names.
#[derive(Debug, Clone, Copy)]
pub struct FactColumn<'a> {
    /// Whether its cells are texts.
    pub text: bool,
    /// The column that its fact `of` names.
    pub of: Option<&'a str>,
}

impl ColumnFacts {
    /// The first fact of the column `name` that does not hold, as the code of its
    /// problem and its message, where `column` gives a column of its table by name: a unit
    /// is not empty and has no surrounding spaces (`unit_blank`); a description is
    /// not empty (`description_blank`); a source name is not empty
    /// (`source_name_blank`); and `of` names another column of the table,
    /// which holds no `of` of its own, from a column of text (`column_of`).
    pub fn refusal<'a>(
        &self,
        name: &str,
        column: impl Fn(&str) -> Option<FactColumn<'a>>,
    ) -> Option<(&'static str, String)> {
        self.fault(name, column)
            .map(|f| (f.code(), f.message(name)))
    }

    /// The first fact of the column `name` that does not hold, as
    /// [`ColumnFacts::refusal`] states it.
    pub fn fault<'a>(
        &self,
        name: &str,
        column: impl Fn(&str) -> Option<FactColumn<'a>>,
    ) -> Option<crate::diagnostic::tables::FactFault> {
        use crate::diagnostic::tables::FactFault;
        if let Some(unit) = &self.unit
            && (unit.is_empty() || unit.trim() != unit)
        {
            return Some(FactFault::UnitBlank);
        }
        if self.description.as_deref() == Some("") {
            return Some(FactFault::DescriptionBlank);
        }
        if self.source_name.as_deref() == Some("") {
            return Some(FactFault::SourceNameBlank);
        }
        // A column whose facts name no other column is valid without a lookup
        // among the columns.
        let of = self.of.as_deref()?;
        match column(of) {
            None => Some(FactFault::OfUnknown(of.to_string())),
            Some(_) if of == name => Some(FactFault::OfItself),
            Some(_) if column(name).is_some_and(|c| !c.text) => Some(FactFault::OfNotText),
            Some(c) if c.of.is_some() => Some(FactFault::OfChained {
                of: of.to_string(),
                its: c.of.unwrap_or_default().to_string(),
            }),
            Some(_) => None,
        }
    }

    /// The facts that the column has, each by its name in `"$facts"`, in
    /// the order of their names.
    pub fn iter(&self) -> impl Iterator<Item = (&'static str, &str)> {
        [
            ("description", &self.description),
            ("of", &self.of),
            ("source_name", &self.source_name),
            ("unit", &self.unit),
        ]
        .into_iter()
        .filter_map(|(k, v)| v.as_deref().map(|v| (k, v)))
    }
}

/// Whether `name` is the name of a column of a table ([`crate::name::is_column_name`]).
pub fn is_column_name(name: &str) -> bool {
    crate::name::is_column_name(name)
}

/// The 1-based codes of a factor: `i32::MIN` for a missing cell, and, in
/// codes read from another form, 0 for a cell whose problem is among the
/// factor's `problems`. The validator checks that every other code lies in
/// `1..=levels.len()`; readers of an unvalidated value check each lookup.
pub enum Codes<A> {
    /// A sequence handle over the host's integer codes, and their number,
    /// read in place by `each_in()`.
    Host(A, usize),
    /// Codes read from another form.
    Owned(Vec<i32>),
}

/// The marker of a missing cell among a factor's codes.
pub const MISSING_CODE: i32 = i32::MIN;

impl<'a, A: Access<'a>> Codes<A> {
    /// The number of cells.
    pub fn len(&self) -> usize {
        match self {
            Codes::Host(_, n) => *n,
            Codes::Owned(v) => v.len(),
        }
    }

    /// Whether the factor has no cells.
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// The codes as one array, where the host holds them as one.
    pub fn slice<'s>(&'s self) -> Option<&'s [i32]>
    where
        'a: 's,
    {
        match self {
            Codes::Host(a, _) => a.i32_slice(),
            Codes::Owned(v) => Some(v),
        }
    }

    /// The number of missing cells.
    pub(crate) fn count_missing(&self) -> usize {
        if let Some(codes) = self.slice() {
            return count_where(codes, |c| c == MISSING_CODE);
        }
        let mut missing = 0;
        self.each_in(0, self.len(), |_, c| {
            missing += usize::from(c == MISSING_CODE);
        });
        missing
    }

    /// Calls `f` with the code of each cell of `start..end`, in order.
    pub fn each_in(&self, start: usize, end: usize, mut f: impl FnMut(usize, i32)) {
        if let Some(s) = self.slice() {
            for (k, &c) in s[start..end].iter().enumerate() {
                f(start + k, c);
            }
            return;
        }
        if let Codes::Host(a, _) = self {
            a.each_integer_in(start, end, |i, r| {
                f(
                    i,
                    match r {
                        Ok(Some(v)) => i32::try_from(v).unwrap_or(0),
                        Ok(None) => MISSING_CODE,
                        Err(_) => 0,
                    },
                )
            });
        }
    }

    /// Reads the codes of cells `start..start + buf.len()` into `buf`, and
    /// returns how many it read.
    pub fn read(&self, start: usize, buf: &mut [i32]) -> usize {
        let end = (start + buf.len()).min(self.len());
        let n = end.saturating_sub(start);
        if let Some(s) = self.slice() {
            buf[..n].copy_from_slice(&s[start..end]);
            return n;
        }
        self.each_in(start, end, |i, c| buf[i - start] = c);
        n
    }
}

/// A factor: its levels and the code of each cell.
pub struct Factor<'a, A> {
    /// The levels, in order.
    pub levels: Vec<Cow<'a, str>>,
    /// The code of each cell.
    pub codes: Codes<A>,
    /// Problems with the host form that leave the other cells readable.
    pub problems: Vec<Form>,
    /// Whether the levels are the host form's own statement of them, as R's
    /// factor states its `levels`, which the validator compares with a fixed
    /// type's levels (`levels_order`, `levels_absent`, `levels_undeclared`);
    /// `false` where they are an encoding of the cells' labels, as the labels
    /// of a JSON document, decoded against the declared levels.
    pub stated: bool,
}

/// How a host form holds a value, where a host holds one value in more than
/// one form: the validator compares it with the stored form of the value's
/// type and reports the difference as a change of storage
/// ([`crate::validate::Change`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Storage {
    /// Whole numbers held as integers: R's integer vector, and a `Date` or a
    /// `POSIXct` of integers.
    Integers,
    /// Numbers held as doubles.
    Doubles,
    /// Another atomic vector, such as R's logical or character vector.
    Atomic,
    /// A list of items, such as R's list.
    List,
}

impl<A> Factor<'_, A> {
    /// The level of code `c`, `None` for a missing cell or a code outside
    /// the levels.
    pub fn level(&self, c: i32) -> Option<&str> {
        usize::try_from(c)
            .ok()
            .and_then(|c| c.checked_sub(1))
            .and_then(|k| self.levels.get(k))
            .map(|l| l.as_ref())
    }
}

/// The zone that the host form of a date-time states.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum HostZone<'a> {
    /// No zone: R's `tzone = ""` or a vector without `tzone`.
    Unset,
    /// A stated zone, by its name.
    Named(Cow<'a, str>),
    /// An instant written in UTC that names no zone, as Python's
    /// `datetime.timezone.utc`: a value of an unset zone, and of the zone "UTC",
    /// whose clock times are the same.
    Utc,
}

impl HostZone<'_> {
    /// The zone's name, `None` where it is unset.
    pub fn name(&self) -> Option<&str> {
        match self {
            HostZone::Unset | HostZone::Utc => None,
            HostZone::Named(n) => Some(n),
        }
    }

    /// Whether a date-time of a type of the zone `zone`, `None` where it is
    /// unset, holds the instant without a conversion.
    pub fn fits(&self, zone: Option<&str>) -> bool {
        self.name() == zone || matches!((self, zone), (HostZone::Utc, Some("UTC")))
    }
}

/// The greatest position, from 0: one below the greatest `i32`, so that a
/// position from 1 in R is an element of an integer vector.
pub const MAX_POSITION: i64 = i32::MAX as i64 - 1;

/// The positions of a sequence that its host holds as one array of `i32`,
/// read from 0: the array and the host's [`Access::POSITION_BASE`], which
/// each read subtracts. A missing item is `None`.
#[derive(Debug, Clone, Copy)]
pub struct Positions<'a> {
    raw: &'a [i32],
    base: i32,
}

impl<'a> Positions<'a> {
    /// The number of items.
    pub fn len(&self) -> usize {
        self.raw.len()
    }

    /// Whether the sequence holds no item.
    pub fn is_empty(&self) -> bool {
        self.raw.is_empty()
    }

    /// The first `n` items.
    pub fn take(self, n: usize) -> Positions<'a> {
        Positions {
            raw: &self.raw[..n.min(self.raw.len())],
            base: self.base,
        }
    }

    /// The items `start..end`.
    pub fn range(self, start: usize, end: usize) -> Positions<'a> {
        Positions {
            raw: &self.raw[start..end],
            base: self.base,
        }
    }

    /// Item `i`, from 0; `None` for a missing item.
    pub fn get(&self, i: usize) -> Option<i64> {
        let x = self.raw[i];
        (x != i32::MIN).then(|| i64::from(x) - i64::from(self.base))
    }

    /// The items, each from 0; `None` for a missing item.
    pub fn iter(&self) -> impl Iterator<Item = Option<i64>> + 'a {
        let base = i64::from(self.base);
        self.raw
            .iter()
            .map(move |&x| (x != i32::MIN).then(|| i64::from(x) - base))
    }

    /// Whether every item is a position from 0 to [`MAX_POSITION`], a
    /// missing item passing when `optional`. Each block of 64 items is
    /// tested without a branch per item.
    pub fn all_valid(&self, optional: bool) -> bool {
        let lo = self.base;
        let hi = (MAX_POSITION + i64::from(self.base)).min(i64::from(i32::MAX)) as i32;
        let item = |x: i32| {
            if x == i32::MIN {
                optional
            } else {
                x >= lo && x <= hi
            }
        };
        let fits = |b: &[i32; 64]| -> bool {
            b.iter().fold(0u32, |f, &x| {
                f | u32::from(!(((x >= lo) & (x <= hi)) | (optional & (x == i32::MIN))))
            }) == 0
        };
        let (blocks, rest) = self.raw.as_chunks::<64>();
        blocks.iter().all(|b| fits(b) || b.iter().all(|&x| item(x)))
            && rest.iter().all(|&x| item(x))
    }

    /// The array and the base, for a scan of the crate that subtracts the
    /// base from each item it reads.
    pub(crate) fn raw_parts(&self) -> (&'a [i32], i32) {
        (self.raw, self.base)
    }

    /// Whether `self` and `other` hold the same positions: their arrays
    /// compared whole where they share a base.
    pub fn same(&self, other: &Positions<'_>) -> bool {
        if self.base == other.base {
            self.raw == other.raw
        } else {
            self.raw.len() == other.raw.len() && self.iter().eq(other.iter())
        }
    }
}

/// What [`Access::test_texts()`] writes for a missing item.
pub const MISSING_ANSWER: u8 = 2;

/// A comparison of a string with a constant, byte by byte.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TextTest<'t> {
    /// The string is the constant.
    Equals(&'t str),
    /// The string begins with the constant.
    StartsWith(&'t str),
    /// The string ends with the constant.
    EndsWith(&'t str),
}

/// A read-only view of a value in one host form.
pub trait Access<'a>: Copy + 'a {
    /// The value is absent: an omitted member or `null` in JSON; `NULL`, or
    /// `NA` as an element of a vector, in R.
    fn is_absent(self) -> bool;

    /// The value is a member that its object does not hold, which takes its
    /// field's default ([`takes_default`]): an omitted member in JSON, and an
    /// omitted member or a `NULL` one in R, whose `NULL` is no value of an
    /// atomic type. A host's null that is a value, such as JSON's `null` and
    /// Python's `None`, the null of every option, is absent and not omitted:
    /// it is the missing value of an option, and `missing_value` at a field
    /// of any other type even where the field has a default. Each host states
    /// it: a default of [`Access::is_absent`] would read that `null` as
    /// omitted.
    fn is_omitted(self) -> bool;

    /// The value is the absent value of `optional(inner)`: R's `NULL`, Python's `None`, an
    /// omitted member, and JSON's `null` where `inner` admits no missing value. A form whose
    /// [`Access::is_absent`] also holds for its missing value states the two apart.
    fn is_absent_of(self, inner: &FieldType) -> bool {
        let _ = inner;
        self.is_absent()
    }

    /// The value is the missing value of `inner` with `allow_missing = true`: a missing
    /// item of a sequence, and at one value JSON's `null`, or the missing value of the host's
    /// own where `inner` is a scalar type ([`FieldType::is_scalar`]), such as R's typed `NA`
    /// or its logical `NA`. A host's null, such as R's `NULL`, is absent and never missing.
    /// [`state_at`] reads it at a position of any type.
    fn is_null_of(self, inner: &FieldType) -> bool {
        let _ = inner;
        self.is_absent() && !self.is_omitted()
    }

    /// An item of a sequence of any type but doubles is missing: it is absent, or a `NaN`
    /// that the host reads as a missing value ([`Access::count_nan_as_missing`]).
    fn is_missing_item(self) -> bool {
        self.is_absent()
    }

    /// The value is a host's vector of missing values of no type of their
    /// own, which are the missing items of a sequence of any scalar type, and
    /// the missing cells of a factor of declared levels: R's logical vector whose every element is `NA`, as `c(NA, NA)` and an empty
    /// column of `read.csv()`. `false` in a host without such a vector.
    fn all_missing(self) -> bool {
        false
    }

    /// A logical.
    fn logical(self) -> Read<bool>;
    /// A whole number. The validator checks the range of `type_integer()`;
    /// a host reports a whole number that an `i64` does not hold with
    /// [`out_of_range`], and a number that is not whole with [`not_integer`]
    /// ([`integer_of_double`] reads a double).
    fn integer(self) -> Read<i64>;
    /// The number from which the host counts positions: 1 in R, 0 in Python
    /// and in JSON. The core reads a value of `type_position()` through
    /// [`Access::position`], [`Access::position_slice`],
    /// [`Access::position_region`], and [`Access::each_position`], which
    /// subtract it, and never through the reads of integers, so every
    /// position the core holds counts from 0.
    const POSITION_BASE: i64;
    /// A position, from 0: the host's whole number less
    /// [`Access::POSITION_BASE`]. The validator checks that it is at least 0
    /// and at most [`MAX_POSITION`].
    fn position(self) -> Read<i64> {
        self.integer().map(|x| x - Self::POSITION_BASE)
    }
    /// A double, non-finite values included; the validator checks whether the type
    /// admits it.
    fn double(self) -> Read<f64>;
    /// A string.
    fn character(self) -> Read<Cow<'a, str>>;
    /// Days since 1970-01-01.
    fn date(self) -> Read<i64>;
    /// Microseconds since 1970-01-01T00:00:00Z.
    fn datetime(self) -> Read<i64>;
    /// Whether one date-time has the form of its type `ty`, before
    /// [`Access::datetime()`] reads it: in a JSON document, a text where the type
    /// states the zone, and an object with the zone and the instant where the type
    /// is `type_posixct_open()`. A host whose form is the same under both types
    /// checks nothing here.
    fn instant_form(self, _ty: &FieldType) -> Read<()> {
        Ok(())
    }
    /// Microseconds since the civil reading 1970-01-01T00:00:00 of a
    /// `type_civil_datetime()` value.
    fn civil_datetime(self) -> Read<i64>;
    /// The zone that the host form of a date-time, or of a sequence of
    /// date-times, states: R's `tzone`, which a vector holds for all its
    /// items. `None` where the form carries no zone of its own, as the JSON
    /// text of a date-time, in UTC, whose zone is its type's. The validator
    /// compares it with the zone of the type (`Problem::Zone`).
    fn datetime_zone(self) -> Option<HostZone<'a>> {
        None
    }
    /// Whether the items of a sequence of date-times state zones that differ,
    /// as those of a list in Python can: the validator then compares the zone of
    /// each item, and `datetime_zone()` is that of the first. `false` for a form
    /// that holds one zone for all its items.
    fn has_several_zones(self) -> bool {
        false
    }
    /// Whether the host form of a date-time, or of a sequence of date-times,
    /// whose zone is unset states no zone at all, as an R `POSIXct` without
    /// `tzone`, where another states an empty one, `tzone = ""`. A `.r8d`
    /// file records the difference ([`crate::r8d::Form`]). `false` for a form
    /// without such a statement, as JSON.
    fn is_datetime_zone_unstated(self) -> bool {
        false
    }
    /// A `type_raw()` value in its host form.
    fn raw(self) -> Read<()>;
    /// The bytes of a `type_raw()` value.
    fn bytes(self) -> Read<Cow<'a, [u8]>>;
    /// A node of a value of `type_semi_structured()` ([`SemiNode`]); an omitted member
    /// reads as null. A form outside the seven kinds is refused: R's `NA`, a
    /// number that is not finite, an atomic vector of a length other than
    /// one, and an object of another kind (`not_semi_structured`), and a string that is
    /// no UTF-8 text (`not_utf8`). The validator reads the attributes of each
    /// node through [`Access::attributes`].
    fn semi_structured(self) -> Read<SemiNode<'a, Self>>;
    /// A present value of a host-only field, an object of the class `class`
    /// of the host `host`; with `package`, an object that states that the
    /// package defines the class, as an S4 object of R does.
    fn host_class(self, host: &str, class: &str, package: Option<&str>) -> Read<()>;

    /// A file, or the refusal of another value given for one of the type `ty`. The default
    /// refuses each value: it serves a form that holds no file.
    fn file(self, ty: &FieldType) -> Read<std::sync::Arc<crate::file_value::OwnedFile>> {
        Err(crate::ir::files::no_value(ty))
    }

    /// A directory, as [`Access::file()`] gives a file.
    fn directory(self, ty: &FieldType) -> Read<std::sync::Arc<crate::file_value::OwnedDirectory>> {
        Err(crate::ir::files::no_value(ty))
    }

    /// A `vec()` of `element`: the number of items.
    fn vec(self, element: &FieldType) -> Read<usize>;
    /// Item `i` of a sequence: a `vec()`, the data of a matrix, or a column.
    fn item(self, i: usize) -> Self;

    /// The doubles of a sequence held as one array, where the host form has
    /// one; a missing item is R's `NA_real_`, the `NaN` whose low word is
    /// 1954. Dates held so are days, date-times seconds, and civil
    /// date-times microseconds, a missing one a `NaN`. The validator scans
    /// the array and reads items one by one only to report a problem.
    fn f64_slice(self) -> Option<&'a [f64]> {
        None
    }

    /// The date-times or the civil date-times of a sequence held as one array
    /// of `i64`, where the host form has one: whole microseconds, not the
    /// seconds of [`Access::f64_slice`], since 1970-01-01T00:00:00, in UTC
    /// for a date-time; a missing item is `i64::MIN`. `None`, the default,
    /// sends a reader to the items.
    fn i64_slice(self) -> Option<&'a [i64]> {
        None
    }

    /// The whole numbers of a sequence held as one array of `i32`, where the
    /// host form has one; a missing item is `i32::MIN`.
    fn i32_slice(self) -> Option<&'a [i32]> {
        None
    }

    /// The positions of a sequence held as one array of `i32`, read from 0
    /// ([`Positions`]), where the host form has one.
    fn position_slice(self) -> Option<Positions<'a>> {
        self.i32_slice().map(|raw| Positions {
            raw,
            base: Self::POSITION_BASE as i32,
        })
    }

    /// Copies positions of a sequence from item `start` into `buf`, as
    /// [`Access::i32_region`] copies whole numbers, each from 0; a missing
    /// item is `i32::MIN`.
    fn position_region(self, start: usize, buf: &mut [i32]) -> Option<usize> {
        let got = self.i32_region(start, buf)?;
        let base = Self::POSITION_BASE as i32;
        for x in &mut buf[..got] {
            if *x != i32::MIN {
                *x -= base;
            }
        }
        Some(got)
    }

    /// Copies doubles of a sequence from item `start` into `buf`, where the
    /// host form reads a sequence by region (an R vector that ALTREP holds),
    /// and returns how many it copied; `None` where it does not.
    fn f64_region(self, _start: usize, _buf: &mut [f64]) -> Option<usize> {
        None
    }

    /// Copies whole numbers of a sequence from item `start` into `buf`, as
    /// [`Access::f64_region`] copies doubles; a missing item is `i32::MIN`.
    fn i32_region(self, _start: usize, _buf: &mut [i32]) -> Option<usize> {
        None
    }

    /// The strings of a sequence as the host holds them where they are codes into
    /// texts: for each item, the place of its text among the texts, from 1, or
    /// `i32::MIN` where it is missing. `None` where the host holds no codes.
    fn text_codes(self) -> Option<(&'a [i32], Vec<&'a str>)> {
        None
    }

    /// Writes the answer of `test` for each string of a sequence from item `start`
    /// into `out`, where the host compares its strings without making a [`Cow`] of
    /// each: 1 where the string passes, 0 where it does not, and
    /// [`MISSING_ANSWER`] where the item is missing, which passes no test and
    /// fails none. An empty string is present. `out` ends within the
    /// sequence. `false` where the host has no such comparison, and `out` may
    /// then hold any value; the caller reads the strings one by one.
    fn test_texts(self, _start: usize, _test: TextTest<'_>, _out: &mut [u8]) -> bool {
        false
    }

    /// Writes a key of each string of a sequence from item `start` into `out`,
    /// where the host holds one object for each text: items with one key are
    /// one text, and 0 is a missing item. `false` where the host has no keys.
    /// A key that this function writes and that equals a key that
    /// [`Access::shared_text_keys`] writes for another sequence is the key of
    /// the same text: a join compares the keys of `x` that this function
    /// writes with the shared keys of `y`, and checks only the rows that match
    /// none. A host whose keys are positions in each sequence's own dictionary
    /// meets this where it writes no shared keys.
    fn text_keys(self, _start: usize, _out: &mut [usize]) -> bool {
        false
    }

    /// Writes a key of each string of a sequence from item `start` into `out`,
    /// as [`Access::text_keys`], where every string of the range has the one
    /// key that the host gives its text in every sequence, so that the keys of
    /// two sequences are equal exactly where their texts are. In R, the key
    /// is the address of the object that R's cache of strings holds once for
    /// the text in UTF-8: the string's own object for a string in ASCII or
    /// marked as UTF-8, and for a string of another encoding the object of
    /// its text in UTF-8, which the join's call makes and keeps until it
    /// returns. `false` where a string of the range has no such key, as a
    /// string whose bytes are no text. A key that [`Access::text_keys`]
    /// writes for any sequence equals a key that this function writes only
    /// where the two texts are equal.
    fn shared_text_keys(self, _start: usize, _out: &mut [usize]) -> bool {
        false
    }

    /// Whether the key that [`Access::text_keys`] writes for each item of
    /// `rows` of a sequence is the key that [`Access::shared_text_keys`]
    /// writes for it, the key that the host gives its text in every sequence;
    /// a missing item's is. A join reads the keys of the texts of `x` by
    /// [`Access::text_keys`] and checks with this function the rows that
    /// match none.
    fn shared_text_keys_at(self, rows: &[u32]) -> bool {
        let (mut own, mut shared) = ([0usize], [0usize]);
        rows.iter().all(|&r| {
            let r = r as usize;
            self.text_keys(r, &mut own) && self.shared_text_keys(r, &mut shared) && own == shared
        })
    }

    /// `Some(true)` when the host records the sequence as sorted in
    /// increasing order and without missing items, `Some(false)` sorted in
    /// decreasing order and without missing items, and `None` otherwise. Its
    /// smallest and largest items are then its first and last.
    fn sortedness_without_na(self) -> Option<bool> {
        None
    }

    /// Items `0..n` of a sequence of doubles, `Ok(None)` for a missing item.
    fn each_double(self, n: usize, f: impl FnMut(usize, Read<Option<f64>>)) {
        self.each_double_in(0, n, f)
    }

    /// Items `start..end` of a sequence of `each_double`'s kind.
    fn each_double_in(self, start: usize, end: usize, mut f: impl FnMut(usize, Read<Option<f64>>)) {
        for i in start..end {
            let x = self.item(i);
            f(
                i,
                if x.is_absent() {
                    Ok(None)
                } else {
                    x.double().map(Some)
                },
            );
        }
    }

    /// Items `0..n` of a sequence of whole numbers.
    fn each_integer(self, n: usize, f: impl FnMut(usize, Read<Option<i64>>)) {
        self.each_integer_in(0, n, f)
    }

    /// Items `start..end` of a sequence of `each_integer`'s kind.
    fn each_integer_in(
        self,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize, Read<Option<i64>>),
    ) {
        for i in start..end {
            let x = self.item(i);
            f(
                i,
                if x.is_missing_item() {
                    Ok(None)
                } else {
                    x.integer().map(Some)
                },
            );
        }
    }

    /// Items `0..n` of a sequence of positions, each from 0.
    fn each_position(self, n: usize, f: impl FnMut(usize, Read<Option<i64>>)) {
        self.each_position_in(0, n, f)
    }

    /// Items `start..end` of a sequence of positions, each from 0.
    fn each_position_in(
        self,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize, Read<Option<i64>>),
    ) {
        let base = Self::POSITION_BASE;
        self.each_integer_in(start, end, |i, r| f(i, r.map(|x| x.map(|x| x - base))))
    }

    /// Items `0..n` of a sequence of logicals.
    fn each_logical(self, n: usize, f: impl FnMut(usize, Read<Option<bool>>)) {
        self.each_logical_in(0, n, f)
    }

    /// Items `start..end` of a sequence of `each_logical`'s kind.
    fn each_logical_in(
        self,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize, Read<Option<bool>>),
    ) {
        for i in start..end {
            let x = self.item(i);
            f(
                i,
                if x.is_missing_item() {
                    Ok(None)
                } else {
                    x.logical().map(Some)
                },
            );
        }
    }

    /// Items `0..n` of a sequence of strings.
    fn each_character(self, n: usize, f: impl FnMut(usize, Read<Option<Cow<'a, str>>>)) {
        self.each_character_in(0, n, f)
    }

    /// Items `start..end` of a sequence of `each_character`'s kind.
    fn each_character_in(
        self,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize, Read<Option<Cow<'a, str>>>),
    ) {
        for i in start..end {
            let x = self.item(i);
            f(
                i,
                if x.is_missing_item() {
                    Ok(None)
                } else {
                    x.character().map(Some)
                },
            );
        }
    }

    /// Items `0..n` of a sequence of dates.
    fn each_date(self, n: usize, f: impl FnMut(usize, Read<Option<i64>>)) {
        self.each_date_in(0, n, f)
    }

    /// Items `start..end` of a sequence of `each_date`'s kind.
    fn each_date_in(self, start: usize, end: usize, mut f: impl FnMut(usize, Read<Option<i64>>)) {
        for i in start..end {
            let x = self.item(i);
            f(
                i,
                if x.is_missing_item() {
                    Ok(None)
                } else {
                    x.date().map(Some)
                },
            );
        }
    }

    /// Items `0..n` of a sequence of date-times.
    fn each_datetime(self, n: usize, f: impl FnMut(usize, Read<Option<i64>>)) {
        self.each_datetime_in(0, n, f)
    }

    /// Items `start..end` of a sequence of `each_datetime`'s kind.
    fn each_datetime_in(
        self,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize, Read<Option<i64>>),
    ) {
        for i in start..end {
            let x = self.item(i);
            f(
                i,
                if x.is_missing_item() {
                    Ok(None)
                } else {
                    x.datetime().map(Some)
                },
            );
        }
    }

    /// Items `0..n` of a sequence of civil date-times.
    fn each_civil_datetime(self, n: usize, f: impl FnMut(usize, Read<Option<i64>>)) {
        self.each_civil_datetime_in(0, n, f)
    }

    /// Items `start..end` of a sequence of `each_civil_datetime`'s kind.
    fn each_civil_datetime_in(
        self,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize, Read<Option<i64>>),
    ) {
        for i in start..end {
            let x = self.item(i);
            f(
                i,
                if x.is_missing_item() {
                    Ok(None)
                } else {
                    x.civil_datetime().map(Some)
                },
            );
        }
    }

    /// How the host form holds the value, where the host holds one value in
    /// more than one form ([`Storage`]): R's whole vectors. `None` for a form
    /// of one storage, such as JSON, and for an item of a sequence, whose
    /// sequence reports it.
    fn storage(self) -> Option<Storage> {
        None
    }

    /// The classes of the host form of a value of the date or date-time type
    /// `ft` where they differ from those of its stored form ([`HeldClass`]):
    /// R's whole vectors. `None` for a form of the stored form's classes, for
    /// a host without classes, such as JSON, and for an item of a sequence,
    /// whose sequence reports them.
    fn held_class(self, _ft: &FieldType) -> Option<HeldClass> {
        None
    }

    /// The attributes that the host form of a value of `ft` carries beyond
    /// those of its stored form ([`HostAttributes`]), such as the `names` of an
    /// R vector given for a scalar: the validator refuses them
    /// (`unknown_attributes`), or, where they are removable, records their removal
    /// under [`crate::validate::Options::remove_attributes`]
    /// (`attributes_removed`) and reads the value past them. A form that the
    /// type's read refuses for another reason, such as a vector of another type
    /// given for a factor, reports none, so that the read states that reason.
    /// None for a host without attributes, such as JSON, and for an item of a
    /// sequence.
    fn attributes(self, _ft: &FieldType) -> HostAttributes {
        HostAttributes::default()
    }

    /// The form of a table given for a table field, where the host form is
    /// a table of the host other than a plain data frame, such as R's tibble
    /// or `data.table` ([`HostTable`]); `None` for a plain data frame, for
    /// another object, and for a host without such forms, such as JSON.
    fn host_table(self) -> Option<HostTable> {
        None
    }

    /// A value of an R8 table type given for a table field: its type and the
    /// metadata that it holds, its stored types, facts, and own rules; `None`
    /// for a host form that is no such value, such as a data frame or JSON.
    fn table_value(self) -> Option<(QualifiedName, Cow<'a, TableMetadata>)> {
        None
    }

    /// The items among `0..n` of a date-time, or of a sequence of date-times,
    /// that are not a whole number of microseconds, where the host form holds
    /// finer times, as R's seconds of a double do: their number, the first,
    /// and its seconds since 1970-01-01T00:00:00Z. `None` where every item is
    /// a whole number of microseconds, or where the form holds microseconds.
    fn sub_microsecond(self, _n: usize) -> Option<(usize, usize, f64)> {
        None
    }

    /// Whether the order of a map's names is the host form's own, as the order
    /// of R's names is, so that the names of a `type_btree_map()` that are not
    /// sorted by code point are put into that order, a change of storage
    /// (`names_sorted`); `false` where the form's names have no order, as the
    /// members of a JSON object.
    fn has_ordered_names(self) -> bool {
        false
    }

    /// A `btree_map()` (`ordered = false`) or an `index_map()` of `value`:
    /// the number of entries.
    fn map(self, value: &FieldType, ordered: bool) -> Read<usize>;
    /// Each entry of a map, in the host's order: its key and its value. A
    /// [`Form`] error's suffix is relative to the entry.
    fn each_entry(
        self,
        value: &FieldType,
        ordered: bool,
        f: impl FnMut(usize, Read<(Cow<'a, str>, Self)>),
    );

    /// Whether the value is a table of the host that states no R8 type, such as
    /// R's data frame, which a `dyn()` value can be: a rule reads it as an open
    /// table without declared columns ([`Access::table`]). `false` for a host
    /// whose every `dyn()` value states its type, as a document's does.
    fn is_untyped_table(self) -> bool {
        false
    }

    /// A factor; `declared` holds the levels its type declares, and
    /// `ordered` whether it is an ordered factor.
    fn factor(self, declared: Option<&[Box<str>]>, ordered: bool) -> Read<Factor<'a, Self>>;
    /// A matrix or an array of `element`.
    fn dense(self, element: &FieldType) -> Read<Dense<Self>>;
    /// A sparse matrix of `element`.
    fn sparse(self, element: &FieldType) -> Read<Sparse<Self>>;
    /// A table whose type declares `columns`; `open` admits other columns.
    fn table<C: crate::ir::Column>(self, columns: &[C], open: bool) -> Read<Table<'a, Self>>;
    /// The names of the columns of a table that [`Access::table`] reads, in
    /// place, where the host holds them in one vector of strings.
    fn column_names(self) -> Option<Names<Self>> {
        None
    }
    /// The kind of the column `name` of a table, from the host form of its
    /// cells, `cells`; an error for a column that no kind holds.
    fn column_kind(self, name: &str, cells: Self) -> Read<ColumnKind>;
    /// The metadata of a table value whose type declares `columns` and whose
    /// columns are those of `table`, in that order: the type that each column
    /// stores and its facts ([`TableMetadata`]). The default is the structure
    /// of no stored type and no fact.
    fn table_metadata<C: crate::ir::Column>(
        self,
        _columns: &[C],
        table: &Table<'a, Self>,
    ) -> Read<Cow<'a, TableMetadata>> {
        Ok(Cow::Owned(TableMetadata::empty(table.columns.len())))
    }
    /// The columns `names` of a table whose type declares `columns`, where
    /// `open` admits other columns ([`ColumnsByName`]). The default reads
    /// the whole table ([`Access::table()`] and [`Access::table_metadata()`]);
    /// a host overrides it where it finds a column by name without reading
    /// the others, and refuses exactly what `table()` refuses.
    fn columns_by_name<C: crate::ir::Column>(
        self,
        columns: &[C],
        open: bool,
        names: &[&str],
    ) -> Read<ColumnsByName<'a, Self>> {
        ColumnsByName::read_whole(self, columns, open, names)
    }
    /// The problems with the order of the extra columns of a value of a named
    /// table, in a host form whose members have no order.
    fn column_order(self, _extra: &[Cow<'a, str>]) -> Vec<Form> {
        Vec::new()
    }
    /// Whether every item of a sequence is known, from its host form, to be a
    /// value of the scalar type `ty` or missing, so that no item has anything to
    /// check: for a type of [`crate::validate::is_unconstrained`], a sequence
    /// of its host type, and for another, a sequence that the host knows to
    /// satisfy it, such as a column of numbers that it computed. The validator
    /// asks where the type is not unique and a missing item is valid, or
    /// [`Access::none_absent`] finds none.
    fn holds_only(self, _ty: &FieldType) -> bool {
        false
    }
    /// Whether none of the `n` items of a sequence is missing, from a scan of its host
    /// form, such as a comparison of each element of an R character
    /// vector with `NA`; `None` where the host form gives no such scan. With
    /// [`Access::holds_only`], it settles a sequence of a type that refuses a
    /// missing item without a read of each item.
    fn none_absent(self, _n: usize) -> Option<bool> {
        None
    }
    /// `(sequence, n) -> count`: the number of missing items among the `n` items of a
    /// sequence. A column of a table that the core owns counts in its array, and one of
    /// texts in its codes or its validity bits. A host without a count of its own reads its
    /// array of doubles, or asks a handle for each item.
    fn count_absent(self, n: usize) -> usize {
        if let Some(x) = self.f64_slice().filter(|x| x.len() == n) {
            return count_where(x, is_na_real);
        }
        (0..n).filter(|&i| self.item(i).is_absent()).count()
    }
    /// `(value or sequence, type, n) -> count`: the number of `NaN` that the host reads as
    /// missing values of the scalar type or the factor `ty`, whose storage holds no `NaN`,
    /// so that each loses its reason (`stored_as_missing`): the value itself, or those among
    /// the `n` items of a sequence. 0 for a type of doubles, and in a host that refuses a
    /// `NaN` for another type.
    fn count_nan_as_missing(self, _ty: &FieldType, _n: usize) -> usize {
        0
    }
    /// Row `i` of a table, whose members are the row's cells.
    fn row(self, i: usize) -> Self;

    /// A value of the struct `name`.
    fn record(self, name: &QualifiedName) -> Read<()>;
    /// The member `name` of a struct value, a struct variant, or a row.
    fn member(self, name: &str) -> Self;
    /// The member `name` of a record, which the declaration lists at
    /// `index`; a host form that keeps members in declaration order reads
    /// that position first.
    fn member_at(self, _index: usize, name: &str) -> Self {
        self.member(name)
    }
    /// The member `name`, which the form holds at `entry` among its members
    /// ([`Access::members`]); a form that reads a member by its position
    /// reads it there, so that a record of many members read out of
    /// declared order takes one lookup a member.
    fn member_at_entry(self, _entry: usize, name: &str) -> Self {
        self.member(name)
    }
    /// The names of the members present, for the check of unknown members.
    fn members(self) -> Vec<Cow<'a, str>>;
    /// Whether the members present are the first of `fields`, by name and
    /// in their order, so that the value holds no unknown member. A host
    /// form that keeps its names in place compares them there; the default
    /// reads [`Access::members`].
    fn members_in_order(self, fields: &[FieldDef]) -> bool {
        let members = self.members();
        members.len() <= fields.len()
            && members
                .iter()
                .zip(fields)
                .all(|(k, f)| k == f.name.as_str())
    }
    /// Whether the form is required to hold a record's members in declared
    /// order, each once, as a typed literal is ([`crate::ir::LiteralRef`]):
    /// the validator refuses a member out of that order
    /// (`member_out_of_order`) or given twice (`member_repeated`). A
    /// document's members and a host's are read in any order.
    fn is_member_order_required(self) -> bool {
        false
    }
    /// The variant of a value of the enum `name`.
    fn variant(self, name: &QualifiedName, def: &EnumDef) -> Read<Cow<'a, str>>;
    /// The concrete type of a `dyn(trait)` value, and the member of the
    /// value that names it, if the host form has one.
    fn implementor(
        self,
        r#trait: &QualifiedName,
        lookup: &dyn TypeLookup,
    ) -> Result<(QualifiedName, Option<String>), Unnamed>;
    /// The type a value of a `subtype(Parent)` field names, and the member of
    /// the value that names it, if the host form has one.
    fn value_type_name(self) -> Result<(QualifiedName, Option<String>), Unnamed>;

    /// The number of the declaration that a value of a struct holds: two
    /// values have one number only where they hold one declaration, so a walk
    /// reads [`Access::ancestors`] once for each number. `None` for a value
    /// that holds no declaration, such as a JSON document.
    fn declaration_number(self) -> Option<usize> {
        None
    }

    /// The qualified names of the ancestors that the type of a value of a
    /// struct had when the value was made, the nearest first, where the value
    /// holds its declaration ([`Access::declaration_number`]).
    fn ancestors(self) -> Option<Vec<String>> {
        None
    }

    /// The value as a cell of the core, where the core holds it: a conversion
    /// ([`crate::value::Cell::of()`]) shares one that is in the form of its type.
    fn owned_cell(self) -> Option<crate::value::Cell> {
        None
    }

    /// Whether two handles name the same object, which is then equal to
    /// itself without a read.
    fn same(self, _other: Self) -> bool {
        false
    }

    /// Whether two present values of a host-only field are identical in the
    /// host. The default compares none as identical: it serves a host form
    /// that holds no host-only value, such as JSON, whose read of a present
    /// one ([`Access::host_class`]) refuses it.
    fn identical(self, _other: Self) -> bool {
        false
    }
}

/// The concrete type of a value of the field type `ft`, and the member of
/// the value that names it: a trait's implementor for `dyn(Trait)`, the named
/// struct for `subtype(Parent)`, and `None` for any other field type.
pub fn concrete<'a, A: Access<'a>>(
    v: A,
    ft: &FieldType,
    lookup: &dyn TypeLookup,
) -> Option<Result<(QualifiedName, Option<String>), Unnamed>> {
    match ft {
        FieldType::Dyn { r#trait } => Some(v.implementor(r#trait, lookup)),
        FieldType::Subtype { .. } => Some(v.value_type_name()),
        _ => None,
    }
}

/// The effective type of column `i` of a table whose metadata is `meta`: the
/// type that the column stores, or else its default, the type `declared` of a
/// column that the table's type declares, and the default of its kind for any
/// other, which the host gives from the column's cells
/// ([`Access::column_kind`]). The one accessor of a column's type for
/// validation, rules, schemas, equality, the hash, records, and documents. An
/// open column's type is the open type, `type_factor_open()` or
/// `type_posixct_open()`, whether declared or stored: the value's cells hold
/// its levels or its zone. An error is a column that no kind holds, or a
/// factor column that stores no type: a factor's type states its levels.
pub fn column_type<'m, 'a, A: Access<'a>>(
    meta: &'m TableMetadata,
    i: usize,
    name: &str,
    declared: Option<&'m FieldType>,
    v: A,
    cells: A,
) -> Read<Cow<'m, FieldType>> {
    if let Some(t) = meta.stored_type(i) {
        return Ok(Cow::Borrowed(t));
    }
    let default = match declared {
        Some(d) => Some(Cow::Borrowed(d)),
        None => v.column_kind(name, cells)?.default_of().map(Cow::Borrowed),
    };
    default.ok_or_else(|| {
        Form::new(
            "column_type",
            format!("column `{name}` is a factor, and its table states no levels for it"),
        )
    })
}

/// The type that the column `cells` of the table `v`, named `name`, holds in
/// its host form: a factor's type of its levels, in their order, with its
/// ordered flag, or the open factor of that flag where the levels make no type
/// (none, a missing level, or one repeated); a date-time of the zone that its
/// host form states ([`Access::datetime_zone`]); and the default type of any
/// other kind ([`ColumnKind::default_type`]); each admits a missing
/// cell. `None` for a column that no kind holds.
/// [`column_type`] reads the stored type, then the declared type, then the
/// kind's default, and so reads neither the levels nor the zone of the host
/// form.
pub fn infer_column_type<'a, A: Access<'a>>(v: A, name: &str, cells: A) -> Option<FieldType> {
    let base = match v.column_kind(name, cells).ok()? {
        ColumnKind::Factor { ordered } => cells
            .factor(None, ordered)
            .ok()
            .filter(|f| f.problems.is_empty())
            .and_then(|f| {
                let levels = f.levels.iter().map(|l| Box::from(&**l)).collect();
                crate::ir::build::factor_of(levels, ordered, false).ok()
            })
            .unwrap_or(FieldType::FactorOpen { ordered }),
        ColumnKind::DateTime => FieldType::Posixct {
            zone: cells.datetime_zone().and_then(|z| z.name().map(Box::from)),
            round_to_microsecond: false,
        },
        kind => return kind.default_type(),
    };
    Some(crate::ir::build::with_missing(base, true))
}

/// A column of a table as [`typed_columns`] gives it: its name, its cells,
/// whether the table's type declares it, its effective type, and its facts.
#[derive(Debug, Clone)]
pub struct TypedColumn<'a, A> {
    /// The name.
    pub name: Cow<'a, str>,
    /// The cells.
    pub cells: A,
    /// Whether the table's type declares the column.
    pub declared: bool,
    /// Whether the column is sensitive ([`is_sensitive()`]).
    pub sensitive: bool,
    /// Whether the table's metadata marks the column `unique`.
    pub unique: bool,
    /// The effective type ([`column_type`]).
    pub ty: FieldType,
    /// The facts.
    pub facts: ColumnFacts,
}

/// Whether column `i` of a table is sensitive: as `declared`, its declaration in the
/// table's type, states it, or as `meta`, the table's metadata, does for a column that
/// the type does not declare. Every reader of the mark asks here.
pub fn is_sensitive(declared: Option<&FieldDef>, meta: &TableMetadata, i: usize) -> bool {
    match declared {
        Some(c) => c.sensitive,
        None => meta.is_sensitive(i),
    }
}

/// The columns of a table in the order of the value, each with its effective
/// type and its facts; a column whose type does not read is left out. Empty
/// where the table does not read. Each column finds its declaration at its own
/// position by one comparison, and otherwise through an index of the declared
/// names.
pub fn typed_columns<'a, A: Access<'a>, C: crate::ir::Column>(
    columns: &[C],
    open: bool,
    v: A,
) -> Vec<TypedColumn<'a, A>> {
    let Ok(t) = v.table(columns, open) else {
        return Vec::new();
    };
    let Ok(meta) = v.table_metadata(columns, &t) else {
        return Vec::new();
    };
    let mut out = Vec::with_capacity(t.columns.len());
    let index = crate::name_index::NameIndex::new(columns.len());
    for (i, (name, cells)) in t.columns.iter().enumerate() {
        let declared =
            crate::name_index::find_at(&index, i, name, |j| columns[j].field().name.as_str())
                .map(|j| columns[j].field());
        let Ok(ty) = column_type(&meta, i, name, declared.map(|f| &f.ty), v, *cells) else {
            continue;
        };
        out.push(TypedColumn {
            name: name.clone(),
            cells: *cells,
            declared: declared.is_some(),
            sensitive: is_sensitive(declared, &meta, i),
            unique: meta.is_unique(i),
            ty: ty.into_owned(),
            facts: meta.facts(i).cloned().unwrap_or_default(),
        });
    }
    out
}

/// The extra columns of a table, those that its type does not declare, in the
/// order of the value.
pub fn extra_columns<'a, A: Access<'a>, C: crate::ir::Column>(
    columns: &[C],
    open: bool,
    v: A,
) -> Vec<TypedColumn<'a, A>> {
    let mut extra = typed_columns(columns, open, v);
    extra.retain(|c| !c.declared);
    extra
}

/// What stands at a position of a type ([`state_at`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum State {
    /// Nothing: a field, a parameter, or a result that was not given.
    Absent,
    /// The one missing value of an atomic type that admits it.
    Missing,
    /// A value.
    Value,
}

/// `(v, type) -> state`: what `v`, a valid value of the type `ft`, holds. A null that a host
/// holds at an atomic type which admits a missing value, such as Python's `None` as the value
/// of a map, reads as missing.
pub fn state_at<'a, A: Access<'a>>(v: A, ft: &FieldType) -> State {
    match ft {
        FieldType::Option { inner } => match v.is_absent_of(inner) {
            true => State::Absent,
            false => state_at(v, inner),
        },
        FieldType::AllowMissing { inner } if inner.is_scalar() => {
            match v.is_null_of(inner) || v.is_absent() {
                true => State::Missing,
                false => State::Value,
            }
        }
        _ => match v.is_absent() {
            true => State::Absent,
            false => State::Value,
        },
    }
}

/// Whether `v`, at a position of the type `ft`, is absent or the one missing value of its
/// type ([`state_at`]).
pub fn absent_at<'a, A: Access<'a>>(v: A, ft: &FieldType) -> bool {
    state_at(v, ft) != State::Value
}

/// Whether `v`, the member of the field `f`, takes the field's default: a
/// member omitted ([`Access::is_omitted`]) at a field with a default. A host's
/// null is a value: the missing value of an option, and `missing_value` at a
/// field of any other type (`validate`). The writer, the hash, equality, and
/// the `.r8d` writer each read a field through it, so a value has one reading
/// in every host.
pub fn takes_default<'a, A: Access<'a>>(v: A, f: &FieldDef) -> bool {
    f.default.is_some() && v.is_omitted()
}

/// Whether `cells` hold a `NaN`, that of a missing double included. One test per
/// item, OR'd without a branch, which a compiler vectorizes.
#[inline(always)]
pub fn has_nan(cells: &[f64]) -> bool {
    cells.iter().fold(0u64, |f, x| f | u64::from(x.is_nan())) != 0
}

/// R's `NA_real_`: a `NaN` whose low word is 1954. The test compares the
/// exponent and the low word under one mask, which a compiler vectorizes; the
/// exponent of all ones with a low word that is not zero is a `NaN`, whatever
/// its sign and whether it is quiet.
#[inline(always)]
pub fn is_na_real(x: f64) -> bool {
    (x.to_bits() & 0x7FF0_0000_FFFF_FFFF) == 0x7FF0_0000_0000_07A2
}

/// The number of `cells` for which `is` holds. Each block counts in 32 bits, of which a
/// vector register holds twice as many as of a `usize`.
#[inline]
pub(crate) fn count_where<T: Copy>(cells: &[T], is: impl Fn(T) -> bool) -> usize {
    let block = |b: &[T]| b.iter().map(|&x| u32::from(is(x))).sum::<u32>() as usize;
    cells.chunks(1 << 16).map(block).sum()
}

fn digits(s: &str) -> Option<u32> {
    (!s.is_empty() && s.bytes().all(|b| b.is_ascii_digit())).then(|| s.parse().ok())?
}

/// The range of `type_posixct()`: microsecond counts of magnitude below 2^52,
/// which a double holds exactly as seconds.
pub const POSIXCT_MIN: &str = "1827-04-16T00:06:12.629505Z";
/// The latest value of `type_posixct()`.
pub const POSIXCT_MAX: &str = "2112-09-17T23:53:47.370495Z";
/// The largest magnitude of a `type_posixct()` value in microseconds.
pub const POSIXCT_MICROS: i64 = (1 << 52) - 1;

/// A magnitude of whole seconds below 2^53 / 10^6, whose counts of
/// microseconds are exact doubles.
pub const EXACT_SECONDS: f64 = 9.0e9;

/// The count of whole microseconds `m` whose seconds, `m as f64 / 1e6`, are
/// the double `s`, or `None` where no count gives `s`, such as for a fraction
/// of a microsecond, a value that is not finite, or one far outside the range.
/// The product `s * 1e6` rounds to `m` or to a neighbor of `m`, so the count
/// is the one of `round(s * 1e6)` and its two neighbors that gives `s` back:
/// every count of magnitude at most [`POSIXCT_MICROS`] survives the round trip
/// through seconds.
#[inline]
pub fn micros_of_seconds(s: f64) -> Option<i64> {
    // A whole number of seconds below 2^53 / 10^6 in magnitude: its product
    // with 10^6 is exact, and so is the quotient back.
    if s.fract() == 0.0 && s.abs() < EXACT_SECONDS {
        return Some(s as i64 * 1_000_000);
    }
    let r = (s * 1e6).round();
    if !r.is_finite() || r.abs() > 9.0e18 {
        return None;
    }
    let r = r as i64;
    [r, r - 1, r + 1].into_iter().find(|&m| m as f64 / 1e6 == s)
}

/// Whether every value of `cells` is a whole number of seconds at most
/// `max_abs` in magnitude, or R's missing value, `NA_real_`: the common case
/// of a vector of date-times, in two passes without a branch, which compile
/// to vector instructions. With `max_abs` below 2^53 / 10^6, each value is a
/// count of microseconds that [`micros_of_seconds()`] gives exactly. `false`
/// sends a caller to the test of each value.
pub fn whole_seconds_or_na(cells: &[f64], max_abs: f64) -> bool {
    let whole = cells.iter().fold(true, |ok, &v| {
        ok & (((v.trunc() == v) & (v.abs() <= max_abs)) | v.is_nan())
    });
    whole
        && cells
            .iter()
            .fold(true, |ok, &v| ok & (!v.is_nan() | is_na_real(v)))
}

/// The count of whole microseconds nearest to the seconds `s`: the exact
/// count of [`micros_of_seconds()`] where one exists, and otherwise the
/// product `s * 1e6`, a double, rounded to the nearest whole number, a tie
/// to the even one (`round_ties_even()`). R's `round()` rounds a tie to the
/// even number as well, so that `.POSIXct(round(unclass(x) * 1e6) / 1e6)`,
/// the expression that the refusal `not_microsecond` suggests, gives the same
/// counts; Python's `round()` and numpy's `rint()` do too. `s` is finite.
pub fn micros_nearest(s: f64) -> i64 {
    micros_of_seconds(s).unwrap_or_else(|| (s * 1e6).round_ties_even() as i64)
}
/// The days of 0000-01-01 and 9999-12-31, the range of `type_date()`.
pub const DATE_MIN_DAYS: i64 = -719_528;
/// The day of 9999-12-31.
pub const DATE_MAX_DAYS: i64 = 2_932_896;

/// The problem of a number given for an integer that is not a whole number:
/// a fraction, an infinity, or a NaN that is not a missing value
/// (`not_integer`). Every host reports it with this code; a whole number
/// that an `i64` holds reads as itself, and the validator reports one beyond
/// the range of `type_integer()` (`out_of_range`).
pub fn not_integer(x: f64) -> Form {
    Form::problem(
        "not_integer",
        crate::problem::Problem::WholeNumber,
        Some(crate::rules::Shown::number(x)),
    )
}

/// The problem of a whole number given for an integer that an `i64` does not
/// hold, such as the double `1e30` or Python's `2**100` (`out_of_range`), with
/// `found`, the number as the host holds it. The validator reports a number
/// of an `i64` beyond the range of `type_integer()` with the same code and
/// problem, so every host words both alike.
pub fn out_of_range(found: crate::rules::Shown) -> Form {
    Form::problem(
        "out_of_range",
        crate::problem::Problem::IntegerRange {
            semi_structured: false,
        },
        Some(found),
    )
}

/// The integer that a double given for an integer holds: [`not_integer`] for
/// a fraction, an infinity, or a NaN, and [`out_of_range`] for a whole number
/// beyond an `i64`, shown as the double. A host that reads its numbers as
/// doubles, such as JSON and R's numeric vectors, reads an integer with it.
pub fn integer_of_double(x: f64) -> Read<i64> {
    // 2^63: `i64::MIN` is -2^63, and no double lies between `i64::MAX` and
    // 2^63.
    const BOUND: f64 = 9_223_372_036_854_775_808.0;
    if !(x.is_finite() && x.fract() == 0.0) {
        Err(not_integer(x))
    } else if !(-BOUND..BOUND).contains(&x) {
        Err(out_of_range(crate::rules::Shown::number(x)))
    } else {
        Ok(x as i64)
    }
}

/// A full-date `YYYY-MM-DD` in the proleptic Gregorian calendar, year 0000 to
/// 9999.
pub fn valid_date(s: &str) -> bool {
    crate::cell_text::date(s).is_some()
}

/// The canonical date-time form, `YYYY-MM-DDTHH:MM:SS.ffffffZ`, within the
/// domain of `type_posixct()`.
pub fn valid_posixct(s: &str) -> bool {
    let b = s.as_bytes();
    if b.len() != 27
        || b[10] != b'T'
        || b[13] != b':'
        || b[16] != b':'
        || b[19] != b'.'
        || b[26] != b'Z'
    {
        return false;
    }
    let ok = valid_date(&s[0..10])
        && digits(&s[11..13]).is_some_and(|h| h <= 23)
        && digits(&s[14..16]).is_some_and(|m| m <= 59)
        && digits(&s[17..19]).is_some_and(|x| x <= 59)
        && digits(&s[20..26]).is_some();
    ok && (POSIXCT_MIN..=POSIXCT_MAX).contains(&s)
}

/// The canonical civil date-time form, `YYYY-MM-DDTHH:MM:SS.ffffff`, within
/// the domain of `type_civil_datetime()`: the form and the range of
/// [`valid_posixct()`] without `Z`.
pub fn valid_civil_datetime(s: &str) -> bool {
    s.len() == 26 && s.is_ascii() && {
        let mut t = String::with_capacity(27);
        t.push_str(s);
        t.push('Z');
        valid_posixct(&t)
    }
}

/// The earliest value of `type_civil_datetime()`.
pub const CIVIL_DATETIME_MIN: &str = "1827-04-16T00:06:12.629505";
/// The latest value of `type_civil_datetime()`.
pub const CIVIL_DATETIME_MAX: &str = "2112-09-17T23:53:47.370495";

/// Canonical base64 (RFC 4648 section 4): the standard alphabet, padding to
/// a multiple of four, and zero bits after the last character's data.
pub fn valid_base64(s: &str) -> bool {
    let b = s.as_bytes();
    if !b.len().is_multiple_of(4) {
        return false;
    }
    let pad = b.iter().rev().take_while(|&&c| c == b'=').count();
    if pad > 2 {
        return false;
    }
    let val = |c: u8| match c {
        b'A'..=b'Z' => Some(c - b'A'),
        b'a'..=b'z' => Some(c - b'a' + 26),
        b'0'..=b'9' => Some(c - b'0' + 52),
        b'+' => Some(62),
        b'/' => Some(63),
        _ => None,
    };
    let body = &b[..b.len() - pad];
    if body.iter().any(|&c| val(c).is_none()) {
        return false;
    }
    match (pad, body.last()) {
        (1, Some(&c)) => val(c).unwrap() & 0b11 == 0,
        (2, Some(&c)) => val(c).unwrap() & 0b1111 == 0,
        _ => true,
    }
}

/// Whether compressed sparse column offsets and row indices describe a
/// matrix of `shape` with `nnz` stored values: `ncol + 1` non-decreasing
/// offsets from 0 to `nnz`, and within each column, row indices that
/// increase and lie below `nrow`. Reads both sequences once, in blocks.
pub fn is_csc_well_formed<'a, A: Access<'a>>(
    shape: [u64; 2],
    indptr: &Indices<A>,
    indices: &Indices<A>,
    nnz: u64,
) -> bool {
    if indptr.len() as u64 != shape[1].saturating_add(1) || indices.len() as u64 != nnz {
        return false;
    }
    let mut rows = vec![0u64; indices.len().min(BLOCK)];
    // `rows` holds the items `held..held + got` of `indices`.
    let (mut held, mut got) = (0usize, 0usize);
    let mut pos = 0usize;
    let mut prev: Option<u64> = None;
    let mut ok = true;
    indptr.each_block(|block| {
        for &p in block {
            if !ok {
                return;
            }
            match prev {
                None if p != 0 => ok = false,
                Some(q) if p < q || p > nnz => ok = false,
                _ => {
                    let mut last: Option<u64> = None;
                    while (pos as u64) < p {
                        if pos >= held + got {
                            held = pos;
                            got = indices.read(pos, &mut rows);
                            if got == 0 {
                                ok = false;
                                return;
                            }
                        }
                        let r = rows[pos - held];
                        if r >= shape[0] || last.is_some_and(|l| r <= l) {
                            ok = false;
                            return;
                        }
                        last = Some(r);
                        pos += 1;
                    }
                }
            }
            prev = Some(p);
        }
    });
    ok && prev == Some(nnz)
}

/// The bytes of canonical padded base64 text, which [`valid_base64`] has
/// checked.
pub fn base64_decode(s: &str) -> Vec<u8> {
    let val = |c: u8| -> u32 {
        match c {
            b'A'..=b'Z' => u32::from(c - b'A'),
            b'a'..=b'z' => u32::from(c - b'a' + 26),
            b'0'..=b'9' => u32::from(c - b'0' + 52),
            b'+' => 62,
            b'/' => 63,
            _ => 0,
        }
    };
    let b = s.as_bytes();
    let mut out = Vec::with_capacity(b.len() / 4 * 3);
    for chunk in b.chunks(4) {
        let pad = chunk.iter().filter(|&&c| c == b'=').count();
        let n = chunk.iter().fold(0u32, |acc, &c| (acc << 6) | val(c));
        let bytes = [(n >> 16) as u8, (n >> 8) as u8, n as u8];
        out.extend_from_slice(&bytes[..3 - pad]);
    }
    out
}

/// Canonical padded base64 text of `bytes` (RFC 4648 section 4).
pub fn base64_encode(bytes: &[u8]) -> String {
    const A: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    let mut out = String::with_capacity(bytes.len().div_ceil(3) * 4);
    for chunk in bytes.chunks(3) {
        let n = chunk
            .iter()
            .enumerate()
            .fold(0u32, |acc, (i, &c)| acc | (u32::from(c) << (16 - 8 * i)));
        for i in 0..4 {
            if i <= chunk.len() {
                out.push(A[((n >> (18 - 6 * i)) & 63) as usize] as char);
            } else {
                out.push('=');
            }
        }
    }
    out
}

fn esc(s: &str) -> String {
    s.replace('~', "~0").replace('/', "~1")
}

// --------------------------------------------------------------------- JSON

/// A JSON node that [`JsonOf`] reads: a `serde_json::Value`, or a node of
/// the compact tree of a document read (`crate::tree`). One implementation
/// of the value-access trait serves both.
pub trait Node<'a>: Copy + std::fmt::Debug + 'a {
    /// `null`.
    fn is_null(self) -> bool;
    /// A boolean.
    fn as_bool(self) -> Option<bool>;
    /// A JSON number, as a double.
    fn number(self) -> Option<f64>;
    /// A JSON number that is a non-negative integer.
    fn as_u64(self) -> Option<u64>;
    /// A JSON number that is an integer of `i64`'s range.
    fn as_i64(self) -> Option<i64>;
    /// A string.
    fn as_str(self) -> Option<&'a str>;
    /// An array's length; `None` for any other node.
    fn array_len(self) -> Option<usize>;
    /// An array's item `i`.
    fn item(self, i: usize) -> Option<Self>;
    /// An object's member `key`.
    fn get(self, key: &str) -> Option<Self>;
    /// An object's members, in order; `None` for any other node.
    fn entries(self) -> Option<Vec<(&'a str, Self)>>;
    /// An object's member at position `i`, with its name; `None` for a
    /// node that reads no member by its position, whose members are read by
    /// name ([`Node::get`]).
    fn get_index(self, _i: usize) -> Option<(&'a str, Self)> {
        None
    }
    /// An object's number of members; `None` for any other node.
    fn object_len(self) -> Option<usize>;
    /// The node's kind, for a message: "null", "a number", and so on.
    fn kind(self) -> &'static str;
    /// The doubles of an array that the node holds as one run.
    fn f64_slice(self) -> Option<&'a [f64]> {
        None
    }
    /// The two handles name the same node.
    fn same(self, other: Self) -> bool;

    /// A JSON number.
    fn is_number(self) -> bool {
        self.number().is_some()
    }
    /// A string.
    fn is_string(self) -> bool {
        self.as_str().is_some()
    }
    /// An array.
    fn is_array(self) -> bool {
        self.array_len().is_some()
    }
}

/// The member of a document that states the zone of date-times whose type leaves it open.
pub(crate) const ZONE: &str = "zone";
/// The member of a document that holds one instant, beside [`ZONE`].
pub(crate) const INSTANT: &str = "instant";
/// The member of a document that holds several instants of one [`ZONE`].
pub(crate) const INSTANTS: &str = "instants";

/// Whether `ty` is `type_posixct_open()`, with or without missing values, so that a
/// document states the zone beside the instant.
pub(crate) fn is_open_instant(ty: &FieldType) -> bool {
    let inner = ty.present();
    matches!(inner, FieldType::PosixctOpen { .. })
}

/// The node of the instants of `v`, a checked document of the type `ty`, and the name of
/// their zone: the member that a date-time, or several, of `type_posixct_open()` hold
/// beside `zone`, whose `null` is an unset zone. A document of another type is its own node,
/// without a zone.
pub fn document_instants<'a, N: Node<'a>>(v: N, ty: &FieldType) -> (N, Option<&'a str>) {
    let of = v.get(INSTANT).or_else(|| v.get(INSTANTS));
    match of.filter(|_| is_open_instant(ty)) {
        Some(of) => (of, v.get(ZONE).and_then(Node::as_str)),
        None => (v, None),
    }
}

/// The type under which [`JsonOf`] reads the values of a host whose date-times state their
/// zones themselves, for a value of the type `ty`: such a host has no object that states a
/// zone beside instants, so date-times of `type_posixct_open()` have the form of a type that
/// states its zone.
pub fn zone_in_value(ty: &FieldType) -> Cow<'_, FieldType> {
    match is_open_instant(ty) {
        true => Cow::Owned(FieldType::Posixct {
            zone: None,
            round_to_microsecond: false,
        }),
        false => Cow::Borrowed(ty),
    }
}

/// A handle into a value's JSON form, over the nodes `N`.
#[derive(Debug, Clone, Copy)]
pub enum JsonOf<N> {
    /// A JSON value.
    V(N),
    /// An omitted member.
    Missing,
    /// Row `i` of a table object.
    Row(N, usize),
    /// Cell `i` of a table column: an array, a factor's
    /// `{"levels", "codes"}`, or the `{"zone", "instants"}` of date-times whose
    /// type leaves the zone open.
    Cell(N, usize),
    /// Instants whose document states their zone beside them, and the zone: the
    /// text of one, or the array of a sequence.
    Instants(N, N),
    /// The cells of an extra column of a table document, with the column's
    /// type in `"$columns"`, which the column's kind reads without a lookup
    /// ([`Access::column_kind()`]).
    Column(N, N),
}

impl<'a, N: Node<'a>> JsonOf<N> {
    /// A handle to a node.
    pub fn of(n: N) -> Self {
        JsonOf::V(n)
    }

    /// The node the handle names, if it names one.
    fn val(self) -> Option<N> {
        match self {
            JsonOf::V(v) | JsonOf::Column(v, _) | JsonOf::Instants(v, _) => Some(v),
            JsonOf::Cell(c, i) if c.is_array() => c.item(i),
            JsonOf::Cell(c, i) => c.get(INSTANTS)?.item(i),
            _ => None,
        }
    }

    /// The text of the member `key` of the object the handle names, if it
    /// names an object whose member `key` is a string.
    fn member_text(self, key: &str) -> Option<&'a str> {
        self.val()?.get(key)?.as_str()
    }

    fn kind(self) -> &'static str {
        match self {
            JsonOf::Row(..) => "a table row",
            JsonOf::Cell(c, _) if c.get("codes").is_some() => "a factor code",
            _ => self.val().map_or("null", Node::kind),
        }
    }

    /// `type_mismatch`: the node is not of the kind `want`, named in the words
    /// of a JSON document.
    fn mismatch(self, want: ValueKind) -> Form {
        self.refused(Problem::Kind {
            kind: want,
            form: Some(ValueForm::Json),
        })
    }

    /// `type_mismatch`: the node does not meet `problem`.
    fn refused(self, problem: Problem) -> Form {
        Form::problem(
            "type_mismatch",
            problem,
            Some(crate::rules::Shown::Kind(self.kind().to_string())),
        )
    }

    /// The member `member`, `"instant"` or `"instants"`, of an object that states a zone
    /// beside it; `None` for every other form.
    fn member_of_zone(self, member: &str) -> Option<N> {
        let (JsonOf::V(v) | JsonOf::Column(v, _)) = self else {
            return None;
        };
        v.get(ZONE).and_then(|_| v.get(member))
    }

    /// The member `member`, `"instant"` or `"instants"`, and the member `"zone"` of the
    /// object that a date-time, or several, of `type_posixct_open()` have in a document;
    /// `zone_form` for another form.
    fn with_zone(self, member: &str) -> Read<(N, N)> {
        let v = self.val();
        let members = v.and_then(Node::entries);
        if let (Some(v), Some(2)) = (v, members.as_ref().map(Vec::len))
            && let (Some(cells), Some(zone)) = (v.get(member), v.get(ZONE))
        {
            return match zone.is_null() || zone.is_string() {
                true => Ok((cells, zone)),
                false => Err(Form::problem(
                    "zone_form",
                    Problem::TextForm("the name of a time zone, or `null`".to_string()),
                    Some(crate::rules::Shown::Kind(zone.kind().to_string())),
                )
                .at(format!("/{ZONE}"))),
            };
        }
        let example = match member {
            INSTANT => r#""2026-12-28T07:30:00.000000Z""#,
            _ => r#"["2026-12-28T07:30:00.000000Z"]"#,
        };
        let form = format!(
            r#"an object with the members `zone` and `{member}` alone, such as {{"zone": "UTC", "{member}": {example}}}, whose `zone` is `null` where the zone is unset"#
        );
        let found = match (v.and_then(Node::as_str), &members) {
            (Some(s), _) => crate::rules::Shown::string(s),
            (None, Some(of)) if !of.is_empty() => {
                let names: Vec<String> = of.iter().map(|(k, _)| format!("`{k}`")).collect();
                let noun = if of.len() == 1 { "member" } else { "members" };
                let found = format!(
                    "an object with the {noun} {}",
                    crate::problem::and_list(&names)
                );
                crate::rules::Shown::content(found, "an object")
            }
            _ => crate::rules::Shown::Kind(self.kind().to_string()),
        };
        Err(Form::problem(
            "zone_form",
            Problem::TextForm(form),
            Some(found),
        ))
    }

    /// The instant of a text.
    fn instant(self) -> Read<i64> {
        let s = self.string(ValueKind::DATETIME)?;
        if valid_posixct(s) {
            Ok(datetime_micros(s))
        } else {
            let form = format!(
                "a date-time of the form YYYY-MM-DDTHH:MM:SS.ffffffZ from {POSIXCT_MIN} to {POSIXCT_MAX}"
            );
            Err(Form::text_form("invalid_posixct", form, s))
        }
    }

    /// The string of the node, which writes a value of the kind `want`.
    fn string(self, want: ValueKind) -> Read<&'a str> {
        self.val()
            .and_then(Node::as_str)
            .ok_or_else(|| self.mismatch(want))
    }
}

/// `table document -> rules`: the own rules that the table document `v`
/// lists in `"$rules"`, each in the form of the IR, none where it lists none.
/// An error, at the rule, is a member that is no array, a rule that does not
/// read, and a rule that names a type that it is inherited from, which only
/// the flattened rules of a type hold.
pub fn document_rules<'a, N: Node<'a>>(v: N) -> Read<Vec<crate::ir::RuleDef>> {
    let Some(listed) = v.get("$rules") else {
        return Ok(Vec::new());
    };
    let n = listed.array_len().ok_or_else(|| {
        Form::new("table_form", "`$rules` must be an array of rules").at("/$rules")
    })?;
    (0..n)
        .filter_map(|i| listed.item(i).map(|rule| (i, rule)))
        .map(|(i, rule)| {
            let rule: crate::ir::RuleDef = crate::node_de::from_node(rule).map_err(|e| {
                Form::new(
                    "table_form",
                    format!("an entry of `$rules` does not read as a rule: {e}"),
                )
                .at(format!("/$rules/{i}"))
            })?;
            match rule.inherited_from {
                None => Ok(rule),
                Some(_) => Err(Form::new(
                    "table_form",
                    "a rule of a table must not have the member `inherited_from`",
                )
                .at(format!("/$rules/{i}/inherited_from"))),
            }
        })
        .collect()
}

/// A column of a table document, as [`document_columns()`] reads it: its name,
/// its cells, and what the document's type and its members `"$columns"`,
/// `"$facts"`, and `"$order"` state of it.
#[derive(Debug, Clone, Copy)]
pub struct DocumentColumn<'a, N> {
    /// The column's name.
    pub name: &'a str,
    /// The column's cells.
    pub cells: N,
    /// The position of the column's declaration among the columns that the
    /// document's type declares.
    pub declared: Option<usize>,
    /// The column's type in `"$columns"`.
    pub listed: Option<N>,
    /// The column's facts in `"$facts"`.
    pub facts: Option<N>,
    /// The column's position in `"$order"`, among its items.
    pub order: Option<usize>,
}

impl<'a, N: Node<'a>> DocumentColumn<'a, N> {
    /// The column's place in a value of a named table type that declares
    /// `declared` columns: a declared column at its declaration, and an extra
    /// column after every declared one, in the order of `"$order"`. A sort of
    /// the columns by their places, which keeps the document's order of equal
    /// places, gives the value's order of its columns.
    pub fn place(&self, declared: usize) -> usize {
        self.declared
            .unwrap_or_else(|| declared + self.order.unwrap_or(0))
    }

    /// The column's type in `"$columns"`, `None` where it lists none. An
    /// error, at the listed type, is a type that does not read or is no
    /// column type, and a column type that fails the checks of a declared one
    /// ([`crate::ir::check_column_type`]).
    pub fn listed_type(&self) -> Read<Option<FieldType>> {
        listed_type(self.name, self.listed)
    }

    /// The type of an extra column: its type in `"$columns"`; an error is a
    /// type that does not read, or none listed.
    pub fn extra_type(&self) -> Read<FieldType> {
        self.listed_type()?.ok_or_else(|| needs_type(self.name))
    }

    /// The column's facts in `"$facts"`, and whether they mark it `unique`, for
    /// the check of its cells. An error, at the facts, is a member that names
    /// no fact, a text that is no string, or a mark that is not `true`.
    pub fn column_facts(&self) -> Read<(ColumnFacts, bool)> {
        column_facts(self.name, self.facts)
    }
}

/// The columns of the table document `v`, whose type declares `columns`, in
/// the order of the document: each member whose name starts with no `$`, with
/// the position of its declaration, and its type, its facts, and its position
/// in `"$order"` where the document lists them. The document's members, its
/// `"$columns"`, its `"$facts"`, and its `"$order"` are each read once, and a
/// name is found among them through a [`NameIndex`], so that the time is
/// linear in the number of columns. A name that a member of `"$columns"` or
/// of `"$facts"` lists twice finds its first entry, as [`Node::get()`] does.
pub fn document_columns<'a, N: Node<'a>, C: crate::ir::Column>(
    v: N,
    columns: &[C],
) -> Vec<DocumentColumn<'a, N>> {
    let members = v.entries().unwrap_or_default();
    let member = |key: &str| members.iter().find(|(k, _)| *k == key).map(|(_, x)| *x);
    let types = member("$columns")
        .and_then(Node::entries)
        .unwrap_or_default();
    let facts = member("$facts").and_then(Node::entries).unwrap_or_default();
    let order: Vec<Option<&'a str>> = member("$order")
        .map(|o| {
            (0..o.array_len().unwrap_or(0))
                .map(|i| o.item(i).and_then(Node::as_str))
                .collect()
        })
        .unwrap_or_default();
    let (declared, typed, faceted, ordered) = (
        NameIndex::new(columns.len()),
        NameIndex::new(types.len()),
        NameIndex::new(facts.len()),
        NameIndex::new(order.len()),
    );
    members
        .iter()
        .filter(|(k, _)| !k.starts_with('$'))
        .enumerate()
        .map(|(i, &(name, cells))| DocumentColumn {
            name,
            cells,
            declared: crate::name_index::find_at(&declared, i, name, |j| {
                columns[j].field().name.as_str()
            }),
            listed: typed.find(name, |j| types[j].0).first().map(|j| types[j].1),
            facts: faceted
                .find(name, |j| facts[j].0)
                .first()
                .map(|j| facts[j].1),
            order: ordered
                .find(name, |j| order[j].unwrap_or_default())
                .first()
                .filter(|&j| order[j].is_some()),
        })
        .collect()
}

/// The text of `column_type` for a column of an open table whose type
/// `"$columns"` does not list, or lists as one of no column.
pub(crate) fn needs_type_text(name: &str) -> String {
    format!(
        r#"column `{name}` must have its type in `$columns`, such as `"{name}": {{"kind": "double", "allow_missing": true}}`, where `allow_missing` admits missing cells"#
    )
}

/// `column_type`: a column of an open table whose type `"$columns"` does not
/// list.
fn needs_type(name: &str) -> Form {
    Form::new("column_type", needs_type_text(name)).at(format!("/$columns/{}", esc(name)))
}

/// The type `listed` that a table document lists for its column `name` in
/// `"$columns"`, `None` where it lists none. An error, at the listed type, is
/// a type that does not read or is no column type, and a column type that
/// fails the checks of a declared one ([`crate::ir::check_column_type`]), such
/// as a factor of no levels or a zone that the zone database does not name.
fn listed_type<'a, N: Node<'a>>(name: &str, listed: Option<N>) -> Read<Option<FieldType>> {
    let Some(listed) = listed else {
        return Ok(None);
    };
    let ty = crate::node_de::from_node::<FieldType, _>(listed).map_err(|e| {
        Form::new(
            "column_type",
            format!("the type of column `{name}` in `$columns` does not read as a type: {e}"),
        )
        .at(format!("/$columns/{}", esc(name)))
    })?;
    if !crate::ir::is_column_type(&ty) {
        return Err(needs_type(name));
    }
    match crate::ir::check_column_type(&ty).into_iter().next() {
        None => Ok(Some(ty)),
        Some(e) => Err(Form::new(
            e.code,
            format!(
                "the type of column `{name}` in `$columns`: {}",
                e.message_in(&crate::problem::Neutral)
            ),
        )
        .at(format!("/$columns/{}{}", esc(name), e.path))),
    }
}

/// The facts `of` that a table document holds for its column `name` in
/// `"$facts"`, and whether they mark it `unique`, as
/// [`DocumentColumn::column_facts()`] gives them.
fn column_facts<'a, N: Node<'a>>(name: &str, of: Option<N>) -> Read<(ColumnFacts, bool)> {
    let (mut facts, mut unique) = (ColumnFacts::default(), false);
    for (k, v) in of.and_then(Node::entries).unwrap_or_default() {
        let fact = match k {
            "unique" if v.as_bool() == Some(true) => {
                unique = true;
                continue;
            }
            "unique" => {
                return Err(Form::new("column_facts", "`unique` must be `true`")
                    .at(format!("/$facts/{}/{k}", esc(name))));
            }
            "unit" => &mut facts.unit,
            "description" => &mut facts.description,
            "of" => &mut facts.of,
            "source_name" => &mut facts.source_name,
            _ => {
                return Err(Form::new(
                    "column_facts",
                    format!(
                        "a fact of a column must be `unit`, `description`, `of`, `source_name`, or `unique`, not `{k}`"
                    ),
                )
                .at(format!("/$facts/{}", esc(name))));
            }
        };
        *fact = match v.as_str() {
            Some(s) => Some(s.to_string()),
            None => {
                return Err(Form::new("column_facts", format!("`{k}` must be a string"))
                    .at(format!("/$facts/{}/{k}", esc(name))));
            }
        };
    }
    Ok((facts, unique))
}

impl<'a, N: Node<'a>> Access<'a> for JsonOf<N> {
    const POSITION_BASE: i64 = 0;

    fn is_omitted(self) -> bool {
        matches!(self, JsonOf::Missing)
    }

    fn is_absent(self) -> bool {
        match self {
            JsonOf::Missing => true,
            JsonOf::Row(..) => false,
            JsonOf::Cell(c, i) if c.get("codes").is_some() => c
                .get("codes")
                .and_then(|codes| codes.item(i))
                .is_none_or(Node::is_null),
            _ => self.val().is_none_or(Node::is_null),
        }
    }

    /// A `null` is the missing value of a type that admits one, and absent otherwise.
    fn is_absent_of(self, inner: &FieldType) -> bool {
        self.is_omitted() || (self.is_absent() && !inner.is_missing_whole())
    }

    fn logical(self) -> Read<bool> {
        self.val()
            .and_then(Node::as_bool)
            .ok_or_else(|| self.mismatch(ValueKind::Logical))
    }

    fn integer(self) -> Read<i64> {
        let x = self
            .val()
            .and_then(Node::number)
            .ok_or_else(|| self.mismatch(ValueKind::Integer))?;
        integer_of_double(x)
    }

    fn double(self) -> Read<f64> {
        let v = self.val();
        if let Some(x) = v.and_then(Node::number) {
            return Ok(x);
        }
        match v.and_then(Node::as_str) {
            Some("Infinity") => Ok(f64::INFINITY),
            Some("-Infinity") => Ok(f64::NEG_INFINITY),
            Some("NaN") => Ok(f64::NAN),
            _ => Err(self.mismatch(ValueKind::Double)),
        }
    }

    fn character(self) -> Read<Cow<'a, str>> {
        self.string(ValueKind::Character).map(Cow::Borrowed)
    }

    fn date(self) -> Read<i64> {
        let s = self.string(ValueKind::Date)?;
        if valid_date(s) {
            Ok(date_days(s))
        } else {
            let form = "a date of the form YYYY-MM-DD".to_string();
            Err(Form::text_form("invalid_date", form, s))
        }
    }

    /// The instant of a text, or of the object that states its zone beside it.
    fn datetime(self) -> Read<i64> {
        match self.member_of_zone(INSTANT) {
            Some(x) => JsonOf::V(x)
                .instant()
                .map_err(|e| e.at(format!("/{INSTANT}"))),
            None => self.instant(),
        }
    }

    fn instant_form(self, ty: &FieldType) -> Read<()> {
        match self {
            JsonOf::V(_) if is_open_instant(ty) => self.with_zone(INSTANT).map(|_| ()),
            _ if self.val().is_some_and(Node::is_string) => Ok(()),
            _ => Err(self.mismatch(ValueKind::DATETIME)),
        }
    }

    /// The zone that an object of an instant, or of several, states; `None` for a
    /// text and an array, whose zone is their type's.
    fn datetime_zone(self) -> Option<HostZone<'a>> {
        let zone = match self {
            JsonOf::Instants(_, zone) => Some(zone),
            JsonOf::Cell(c, _) => c.get(INSTANTS).and_then(|_| c.get(ZONE)),
            _ => [INSTANT, INSTANTS]
                .into_iter()
                .find_map(|k| self.member_of_zone(k))
                .and_then(|_| self.val()?.get(ZONE)),
        }?;
        Some(match zone.as_str() {
            Some(name) => HostZone::Named(Cow::Borrowed(name)),
            None => HostZone::Unset,
        })
    }

    /// The items of a sequence are texts alone: the zone stands once, beside them.
    fn each_datetime_in(
        self,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize, Read<Option<i64>>),
    ) {
        for i in start..end {
            let x = self.item(i);
            f(
                i,
                match x.is_absent() {
                    true => Ok(None),
                    false => x.instant().map(Some),
                },
            );
        }
    }

    fn civil_datetime(self) -> Read<i64> {
        let s = self.string(ValueKind::CIVIL_DATETIME)?;
        if valid_civil_datetime(s) {
            Ok(civil_datetime_micros(s))
        } else {
            let form = format!(
                "a civil date-time of the form YYYY-MM-DDTHH:MM:SS.ffffff from {CIVIL_DATETIME_MIN} to {CIVIL_DATETIME_MAX}"
            );
            Err(Form::text_form("invalid_civil_datetime", form, s))
        }
    }

    fn raw(self) -> Read<()> {
        let s = self.string(ValueKind::Raw)?;
        if valid_base64(s) {
            Ok(())
        } else {
            Err(Form::new(
                "invalid_base64",
                "bytes must be written in canonical padded base64 (RFC 4648 section 4)",
            ))
        }
    }

    fn bytes(self) -> Read<Cow<'a, [u8]>> {
        self.raw()?;
        let s = self.string(ValueKind::Raw)?;
        Ok(Cow::Owned(base64_decode(s)))
    }

    fn file(self, ty: &FieldType) -> Read<std::sync::Arc<crate::file_value::OwnedFile>> {
        crate::file_value::document::read_file(self.val(), ty).map(Into::into)
    }

    fn directory(self, ty: &FieldType) -> Read<std::sync::Arc<crate::file_value::OwnedDirectory>> {
        crate::file_value::document::read_directory(self.val(), ty).map(Into::into)
    }

    /// A node of a document: a number is a double, and an object whose one
    /// member is `$integer` is the integer that the member holds
    /// ([`crate::semi_structured::tagged_integer`]).
    fn semi_structured(self) -> Read<SemiNode<'a, Self>> {
        let Some(n) = self.val().filter(|n| !n.is_null()) else {
            return Ok(SemiNode::Null);
        };
        if let Some(b) = n.as_bool() {
            return Ok(SemiNode::Logical(b));
        }
        if let Some(x) = n.number() {
            return Ok(SemiNode::Double(x));
        }
        if let Some(s) = n.as_str() {
            return Ok(SemiNode::Character(Cow::Borrowed(s)));
        }
        if let Some(len) = n.array_len() {
            return Ok(SemiNode::List(len));
        }
        let Some(members) = n.entries() else {
            return Err(self.mismatch(ValueKind::SemiStructured));
        };
        match members.as_slice() {
            [(k, x)] if *k == crate::semi_structured::INTEGER_TAG => {
                crate::semi_structured::tagged_integer(JsonOf::V(*x)).map(SemiNode::Integer)
            }
            _ => Ok(SemiNode::Map(
                members
                    .into_iter()
                    .map(|(k, x)| (Cow::Borrowed(k), JsonOf::V(x)))
                    .collect(),
            )),
        }
    }

    fn host_class(self, _host: &str, _class: &str, _package: Option<&str>) -> Read<()> {
        Err(Form::new(
            "host_only",
            "a host-only R value has no JSON form; the member must be null or omitted",
        ))
    }

    fn vec(self, element: &FieldType) -> Read<usize> {
        let of = match is_open_instant(element) {
            true => {
                let (cells, _) = self.with_zone(INSTANTS)?;
                let len = cells.array_len();
                return len.ok_or_else(|| {
                    let cells = JsonOf::V(cells).mismatch(ValueKind::Vec);
                    cells.at(format!("/{INSTANTS}"))
                });
            }
            false => self,
        };
        of.val()
            .and_then(Node::array_len)
            .ok_or_else(|| self.mismatch(ValueKind::Vec))
    }

    fn item(self, i: usize) -> Self {
        if let Some(x) = self.val().and_then(|v| v.item(i)) {
            return match self {
                JsonOf::Instants(_, zone) => JsonOf::Instants(x, zone),
                _ => JsonOf::V(x),
            };
        }
        // The items of the object that states their zone beside them.
        let cells = self.member_of_zone(INSTANTS).and_then(|c| c.item(i));
        match (cells, self.val().and_then(|v| v.get(ZONE))) {
            (Some(x), Some(zone)) => JsonOf::Instants(x, zone),
            _ => JsonOf::Missing,
        }
    }

    fn f64_slice(self) -> Option<&'a [f64]> {
        self.val().and_then(Node::f64_slice)
    }

    fn map(self, value: &FieldType, ordered: bool) -> Read<usize> {
        if !ordered && is_open_instant(value) {
            let (cells, _) = self.with_zone(INSTANTS)?;
            return cells.object_len().ok_or_else(|| {
                let cells = JsonOf::V(cells).mismatch(ValueKind::Map { ordered });
                cells.at(format!("/{INSTANTS}"))
            });
        }
        let v = self.val();
        match (
            ordered,
            v.and_then(Node::object_len),
            v.and_then(Node::array_len),
        ) {
            (false, Some(n), _) => Ok(n),
            (true, _, Some(n)) => Ok(n),
            (false, ..) => Err(self.mismatch(ValueKind::Map { ordered: false })),
            (true, ..) => Err(self.mismatch(ValueKind::Map { ordered: true })),
        }
    }

    fn each_entry(
        self,
        value: &FieldType,
        ordered: bool,
        mut f: impl FnMut(usize, Read<(Cow<'a, str>, Self)>),
    ) {
        if !ordered && is_open_instant(value) {
            let Ok((cells, zone)) = self.with_zone(INSTANTS) else {
                return;
            };
            for (i, (k, x)) in cells.entries().unwrap_or_default().into_iter().enumerate() {
                f(i, Ok((Cow::Borrowed(k), JsonOf::Instants(x, zone))));
            }
            return;
        }
        let Some(v) = self.val() else { return };
        if let Some(members) = v.entries() {
            for (i, (k, x)) in members.into_iter().enumerate() {
                f(i, Ok((Cow::Borrowed(k), JsonOf::V(x))));
            }
            return;
        }
        let Some(n) = v.array_len() else { return };
        for i in 0..n {
            let pair = v.item(i).expect("an item below the array's length");
            let entry = match (pair.object_len(), pair.get("name"), pair.get("value")) {
                (Some(2), Some(name), Some(value)) => match name.as_str() {
                    Some(k) => Ok((Cow::Borrowed(k), JsonOf::V(value))),
                    None => {
                        Err(
                            Form::mismatch(ValueKind::MapKey, Some(ValueForm::Json), name.kind())
                                .at("/name"),
                        )
                    }
                },
                _ => Err(Form::new(
                    "type_mismatch",
                    "an entry of an ordered map must be an object with exactly `name` and `value`",
                )),
            };
            f(i, entry);
        }
    }

    fn factor(self, declared: Option<&[Box<str>]>, _ordered: bool) -> Read<Factor<'a, Self>> {
        let form = || {
            Form::new(
                "factor_form",
                "a factor whose levels come from the data must be {\"levels\": [...], \"codes\": [...]}",
            )
        };
        let v = self.val();
        match (
            declared,
            v.and_then(Node::array_len),
            v.and_then(Node::object_len),
        ) {
            (Some(_), Some(n), _) => {
                let v = v.expect("an array");
                let mut levels: Vec<Cow<'a, str>> = Vec::new();
                let mut index: std::collections::HashMap<&'a str, i32> =
                    std::collections::HashMap::new();
                let mut codes = Vec::with_capacity(n);
                let mut problems = Vec::new();
                for i in 0..n {
                    let x = v.item(i).expect("an item below the array's length");
                    if x.is_null() {
                        codes.push(MISSING_CODE);
                    } else if let Some(s) = x.as_str() {
                        let code = *index.entry(s).or_insert_with(|| {
                            levels.push(Cow::Borrowed(s));
                            levels.len() as i32
                        });
                        codes.push(code);
                    } else {
                        problems.push(
                            Form::mismatch(ValueKind::Level, Some(ValueForm::Json), x.kind())
                                .at(format!("/{i}")),
                        );
                        codes.push(0);
                    }
                }
                Ok(Factor {
                    levels,
                    codes: Codes::Owned(codes),
                    problems,
                    stated: false,
                })
            }
            (None, _, Some(len)) => {
                let m = v.expect("an object");
                let (Some(lv), Some(codes)) = (
                    m.get("levels").filter(|l| l.is_array()),
                    m.get("codes").filter(|c| c.is_array()),
                ) else {
                    return Err(form());
                };
                let mut problems = Vec::new();
                if len != 2 {
                    problems.push(Form::new(
                        "factor_form",
                        "a factor must hold `levels` and `codes` only",
                    ));
                }
                let n_levels = lv.array_len().unwrap_or(0);
                let level_nodes: Vec<N> = (0..n_levels).filter_map(|i| lv.item(i)).collect();
                // A level that is no string refuses the factor before its
                // levels are compared, so that no other level reads as its
                // repetition.
                let levels = level_nodes
                    .iter()
                    .map(|l| l.as_str().map(Cow::Borrowed))
                    .collect::<Option<Vec<_>>>()
                    .ok_or_else(|| {
                        Form::new("factor_form", "levels must be strings").at("/levels")
                    })?;
                let n_codes = codes.array_len().unwrap_or(0);
                let mut out = Vec::with_capacity(n_codes);
                for i in 0..n_codes {
                    let c = codes.item(i).expect("an item below the array's length");
                    match c.as_u64() {
                        Some(k) if k >= 1 && (k as usize) <= n_levels => out.push(k as i32),
                        _ if c.is_null() => out.push(MISSING_CODE),
                        _ => {
                            problems.push(
                                Form::new(
                                    "invalid_code",
                                    format!("a code must be an integer from 1 to {n_levels}"),
                                )
                                .at(format!("/codes/{i}")),
                            );
                            out.push(0);
                        }
                    }
                }
                Ok(Factor {
                    levels,
                    codes: Codes::Owned(out),
                    problems,
                    stated: false,
                })
            }
            (Some(_), ..) => Err(Form::new(
                "factor_form",
                "a factor with declared levels must be an array of strings",
            )),
            (None, ..) => Err(form()),
        }
    }

    fn dense(self, element: &FieldType) -> Read<Dense<Self>> {
        let m = self
            .val()
            .filter(|v| v.object_len().is_some())
            .ok_or_else(|| self.mismatch(ValueKind::Dense))?;
        let shape = m
            .get("shape")
            .and_then(|s| {
                (0..s.array_len()?)
                    .map(|i| s.item(i).and_then(Node::as_u64))
                    .collect::<Option<Vec<u64>>>()
            })
            .ok_or_else(|| {
                Form::new(
                    "matrix_form",
                    "`shape` must be an array of non-negative integers",
                )
            })?;
        let mut problems = Vec::new();
        if m.entries()
            .unwrap_or_default()
            .iter()
            .any(|(k, _)| !matches!(*k, "shape" | "data" | "dimnames"))
        {
            problems.push(Form::new(
                "matrix_form",
                "a matrix must hold `shape`, `data`, and optionally `dimnames`, and no other member",
            ));
        }
        let data = m
            .get("data")
            .filter(|d| d.is_array() || is_open_instant(element))
            .ok_or_else(|| Form::new("matrix_form", "`data` must be an array"))?;
        let len = JsonOf::V(data).vec(element).map_err(|e| {
            let place = format!("/data{}", e.suffix);
            e.at(place)
        })?;
        let dimnames = document_dimnames(m, &shape, &mut problems);
        Ok(Dense {
            shape,
            len,
            data: JsonOf::V(data),
            dimnames,
            problems,
        })
    }

    fn sparse(self, _element: &FieldType) -> Read<Sparse<Self>> {
        let m = self
            .val()
            .filter(|v| v.object_len().is_some())
            .ok_or_else(|| self.mismatch(ValueKind::Sparse))?;
        let ints = |k: &str| {
            m.get(k).and_then(|a| {
                (0..a.array_len()?)
                    .map(|i| a.item(i).and_then(Node::as_u64))
                    .collect::<Option<Vec<u64>>>()
            })
        };
        let shape = ints("shape").ok_or_else(|| {
            Form::new(
                "matrix_form",
                "`shape` must be an array of non-negative integers",
            )
        })?;
        if shape.len() != 2 {
            return Err(Form::new(
                "matrix_form",
                format!(
                    "a sparse matrix must have two dimensions, not {}",
                    shape.len()
                ),
            )
            .at("/shape"));
        }
        let shape = [shape[0], shape[1]];
        let array = |k: &str| m.get(k).filter(|d| d.is_array());
        let (Some(indptr), Some(indices), Some(data)) =
            (array("indptr"), array("indices"), array("data"))
        else {
            return Err(Form::new(
                "sparse_form",
                "a sparse matrix must hold `shape`, `indptr`, `indices`, and `data`",
            ));
        };
        let len = |v: N| v.array_len().unwrap_or(0);
        let mut problems = Vec::new();
        if m.entries()
            .unwrap_or_default()
            .iter()
            .any(|(k, _)| !matches!(*k, "shape" | "indptr" | "indices" | "data" | "dimnames"))
        {
            problems.push(Form::new(
                "sparse_form",
                "a sparse matrix must hold `shape`, `indptr`, `indices`, `data`, and optionally `dimnames`, and no other member",
            ));
        }
        let dimnames = document_dimnames(m, &shape, &mut problems);
        Ok(Sparse {
            shape,
            data: JsonOf::V(data),
            len: len(data),
            indptr: Indices {
                seq: JsonOf::V(indptr),
                len: len(indptr),
            },
            indices: Indices {
                seq: JsonOf::V(indices),
                len: len(indices),
            },
            dimnames,
            problems,
        })
    }

    fn table<C: crate::ir::Column>(self, columns: &[C], open: bool) -> Read<Table<'a, Self>> {
        let m = self
            .val()
            .filter(|v| v.object_len().is_some())
            .ok_or_else(|| self.mismatch(ValueKind::Table))?;
        let rows = m.get("$length").and_then(Node::as_u64).ok_or_else(|| {
            Form::new(
                "table_form",
                "a table must hold `$length`, its number of rows",
            )
        })?;
        let mut problems = Vec::new();
        if let Some(t) = m.get("$columns") {
            match t.entries().filter(|_| open) {
                None => problems.push(
                    Form::new(
                        "table_form",
                        "`$columns` must be an object of column types, and only an open table holds it",
                    )
                    .at("/$columns"),
                ),
                Some(listed) => {
                    let index = NameIndex::new(columns.len());
                    let declared = |k: &str| {
                        index.find(k, |j| columns[j].field().name.as_str()) != Found::Absent
                    };
                    let members = m.entries().unwrap_or_default();
                    let at = NameIndex::new(members.len());
                    let member = |k: &str| at.find(k, |i| members[i].0) != Found::Absent;
                    for (k, _) in listed
                        .into_iter()
                        .filter(|(k, _)| !member(k) || declared(k))
                    {
                        problems.push(
                            Form::new(
                                "column_type",
                                format!("`$columns` lists `{k}`, which is not an extra column of the table"),
                            )
                            .at(format!("/$columns/{}", esc(k))),
                        );
                    }
                }
            }
        }
        let mut read = document_columns(m, columns);
        // A document of a named table holds the order of its extra columns,
        // which follow the declared ones: a column that `$order` lists takes
        // its place there after every other column, which keeps its place in
        // the document.
        if open {
            read.sort_by_key(|c| c.order.map_or(0, |i| i + 1));
        }
        let columns = read
            .into_iter()
            .map(|c| {
                let cells = match (c.declared, c.listed) {
                    (None, Some(t)) => JsonOf::Column(c.cells, t),
                    _ => JsonOf::V(c.cells),
                };
                (Cow::Borrowed(c.name), cells)
            })
            .collect();
        Ok(Table::new(rows, columns, problems))
    }

    /// The kind that `"$columns"` lists for the column `name`: the type that
    /// the handle `cells` holds where [`Access::table()`] made it, and
    /// otherwise a lookup of `name`.
    fn column_kind(self, name: &str, cells: Self) -> Read<ColumnKind> {
        let listed = match cells {
            JsonOf::Column(_, t) => Some(t),
            _ => self
                .val()
                .and_then(|v| v.get("$columns"))
                .and_then(|c| c.get(name)),
        };
        listed_type(name, listed)?
            .as_ref()
            .and_then(ColumnKind::of)
            .ok_or_else(|| needs_type(name))
    }

    /// The metadata of a document's table: each extra column's type from
    /// `"$columns"`, stored where it differs from the default of its kind,
    /// each column's facts and its mark `unique` from `"$facts"`, whose cells the
    /// check of the table reads, and the table's own rules from
    /// `"$rules"`. A declared column stores no type:
    /// the cells of a declared `type_factor_open()` column state its levels,
    /// `{"levels", "codes"}`.
    fn table_metadata<C: crate::ir::Column>(
        self,
        _columns: &[C],
        table: &Table<'a, Self>,
    ) -> Read<Cow<'a, TableMetadata>> {
        // The facts of `$facts`, read once, and each extra column's type from
        // the handle that `table()` made of its cells (`JsonOf::Column`).
        let listed = self
            .val()
            .and_then(|v| v.get("$facts"))
            .and_then(Node::entries)
            .unwrap_or_default();
        let index = NameIndex::new(listed.len());
        let mut b = TableMetadata::builder(table.columns.len());
        let mut marks = Vec::with_capacity(table.columns.len());
        for (name, cells) in &table.columns {
            let of = index.find(name, |j| listed[j].0).first();
            let (facts, unique) = column_facts(name, of.map(|j| listed[j].1))?;
            // A listed type that fails its checks stores nothing, and the
            // column's kind (`column_kind()`) reports it.
            let ty = match cells {
                JsonOf::Column(_, t) => listed_type(name, Some(*t)).ok().flatten(),
                _ => None,
            };
            b.push(ty, facts);
            marks.push(unique);
        }
        let meta = b.finish().with_unique(|i| marks[i]);
        let rules = self.val().map(document_rules).transpose()?;
        Ok(Cow::Owned(meta.with_rules(rules.unwrap_or_default())))
    }

    fn column_order(self, extra: &[Cow<'a, str>]) -> Vec<Form> {
        let Some(m) = self.val() else {
            return Vec::new();
        };
        let mut out = Vec::new();
        if let Some(listed) = m.get("$facts").and_then(Node::entries) {
            let index = NameIndex::new(extra.len());
            for (k, _) in listed {
                if index.find(k, |i| &extra[i]) == Found::Absent {
                    out.push(
                        Form::new(
                            "column_facts",
                            format!(
                                "`$facts` lists `{k}`, which is not an extra column of the table"
                            ),
                        )
                        .at(format!("/$facts/{}", esc(k))),
                    );
                }
            }
        }
        let listed: Option<Vec<&str>> = m.get("$order").map(|o| {
            (0..o.array_len().unwrap_or(0))
                .filter_map(|i| o.item(i).and_then(Node::as_str))
                .collect()
        });
        let same = match &listed {
            None => extra.len() < 2,
            Some(l) => {
                let mut a = l.clone();
                let mut b: Vec<&str> = extra.iter().map(|e| e.as_ref()).collect();
                a.sort_unstable();
                b.sort_unstable();
                a == b
            }
        };
        if !same {
            out.push(
                Form::new(
                    "column_order",
                    "`$order` must list the extra columns of the table, each once",
                )
                .at("/$order"),
            );
        }
        out
    }

    fn row(self, i: usize) -> Self {
        match self.val() {
            Some(v) if v.object_len().is_some() => JsonOf::Row(v, i),
            _ => JsonOf::Missing,
        }
    }

    fn record(self, _name: &QualifiedName) -> Read<()> {
        match self.val() {
            Some(v) if v.object_len().is_some() => Ok(()),
            _ => Err(self.mismatch(ValueKind::Record)),
        }
    }

    fn member(self, name: &str) -> Self {
        match self {
            JsonOf::Row(m, i) => m.get(name).map_or(JsonOf::Missing, |c| JsonOf::Cell(c, i)),
            _ => match self.val().and_then(|v| v.get(name)) {
                Some(x) => JsonOf::V(x),
                None => JsonOf::Missing,
            },
        }
    }

    fn member_at(self, index: usize, name: &str) -> Self {
        self.member_at_entry(index, name)
    }

    fn member_at_entry(self, entry: usize, name: &str) -> Self {
        match self {
            JsonOf::V(v) => match v.get_index(entry) {
                Some((k, x)) if k == name => JsonOf::V(x),
                _ => self.member(name),
            },
            _ => self.member(name),
        }
    }

    fn members(self) -> Vec<Cow<'a, str>> {
        self.val()
            .and_then(Node::entries)
            .map(|m| m.into_iter().map(|(k, _)| Cow::Borrowed(k)).collect())
            .unwrap_or_default()
    }

    fn variant(self, name: &QualifiedName, def: &EnumDef) -> Read<Cow<'a, str>> {
        let unit_only = def
            .variants
            .iter()
            .all(|x| matches!(x.kind, VariantKind::Unit));
        let tag = def.tag.as_str();
        // Inside `dyn()`, a unit-only enum's value is an object holding the
        // type member and its tag.
        let object = self.val().is_some_and(|v| v.object_len().is_some());
        if unit_only && !object {
            return self
                .val()
                .and_then(Node::as_str)
                .ok_or_else(|| self.refused(Problem::VariantName(name.clone())))
                .map(Cow::Borrowed);
        }
        match self.val() {
            Some(v) if v.object_len().is_some() => match v.get(tag).and_then(Node::as_str) {
                Some(s) => Ok(Cow::Borrowed(s)),
                None => Err(Form::new(
                    "missing_tag",
                    format!("a `{name}` value must name its variant in `{tag}`"),
                )),
            },
            _ => Err(self.refused(Problem::ValueOf {
                of: name.clone(),
                form: Some(ValueForm::Json),
                relation: None,
            })),
        }
    }

    fn implementor(
        self,
        r#trait: &QualifiedName,
        lookup: &dyn TypeLookup,
    ) -> Result<(QualifiedName, Option<String>), Unnamed> {
        lookup
            .implementor(r#trait, &|k: &str| self.member_text(k))
            .map(|(ty, member)| (ty, Some(member)))
            .map_err(Unnamed::Unknown)
    }

    fn value_type_name(self) -> Result<(QualifiedName, Option<String>), Unnamed> {
        crate::rules::dollar_type(&|k: &str| self.member_text(k))
            .map(|(ty, member)| (ty, Some(member)))
            .map_err(Unnamed::Unknown)
    }

    fn same(self, other: Self) -> bool {
        match (self, other) {
            (JsonOf::V(a) | JsonOf::Column(a, _), JsonOf::V(b) | JsonOf::Column(b, _)) => a.same(b),
            _ => false,
        }
    }
}

#[cfg(test)]
mod tests {
    use serde_json::{Map, Value};

    use super::*;

    #[test]
    fn a_nan_is_a_double_and_no_integer_or_date() {
        use crate::ir::FieldType;
        let refused = |kind: &str| {
            let ty: FieldType = crate::ir::json::test_support::from_value(
                serde_json::json!({"kind": kind}),
                &crate::rules::NoLookup,
            )
            .unwrap();
            Form::nan(&ty).map(|f| f.code.to_string())
        };
        assert_eq!(refused("double"), None);
        assert_eq!(refused("integer").as_deref(), Some("not_integer"));
        assert_eq!(refused("date").as_deref(), Some("nan_value"));
        assert_eq!(refused("civil_datetime").as_deref(), Some("nan_value"));
    }

    /// Every count of whole microseconds in the range survives the round trip
    /// through seconds, including those whose product `s * 1e6` rounds to a
    /// neighbor.
    #[test]
    fn microseconds_survive_seconds() {
        for m in [
            0,
            1,
            -1,
            4_503_599_627_370_486,
            -4_503_599_627_370_486,
            4_424_640_373_798_288,
            -4_302_543_486_927_139,
            -4_489_325_964_652_535,
            POSIXCT_MICROS,
            -POSIXCT_MICROS,
        ] {
            let s = m as f64 / 1e6;
            assert_eq!(micros_of_seconds(s), Some(m), "{m}");
            assert_eq!(micros_nearest(s), m, "{m}");
        }
        // A sample across the range, by a linear congruential generator.
        let mut x: u64 = 0x2545_f491_4f6c_dd1d;
        for _ in 0..200_000 {
            x = x
                .wrapping_mul(6_364_136_223_846_793_005)
                .wrapping_add(1_442_695_040_888_963_407);
            let m = (x >> 11) as i64 % POSIXCT_MICROS;
            let m = if x & 1 == 0 { m } else { -m };
            assert_eq!(micros_of_seconds(m as f64 / 1e6), Some(m), "{m}");
        }
        assert_eq!(micros_of_seconds(0.000_000_5), None);
        assert_eq!(micros_nearest(1.000_000_4), 1_000_000);
        // A tie, a count of nanoseconds ending in 500 whose product with 1e6
        // is the double of a half, goes to the even count, as R's `round()`.
        for (s, m) in [
            (0.000_001_5, 2),
            (0.000_002_5, 2),
            (-0.000_002_5, -2),
            (1_700_000_000.000_002_5, 1_700_000_000_000_002),
        ] {
            assert_eq!(micros_nearest(s), m, "{s}");
        }
        assert_eq!(micros_of_seconds(f64::NAN), None);
        assert_eq!(micros_of_seconds(f64::INFINITY), None);
    }

    /// `document_columns()` reads each column of a table document with its
    /// declaration, its type, its facts, and its place in `$order`, through
    /// the name index past `SCAN_LEN` names, and `place()` orders a value's
    /// columns: the declared ones in the order of their declarations, then
    /// the extra ones in the order of `$order`.
    #[test]
    fn document_columns_read_each_column_once() {
        use crate::ir::{ColumnDef, FieldDef};
        use crate::name::Name;
        let declared: Vec<ColumnDef> = ["a", "b"]
            .iter()
            .map(|k| {
                ColumnDef::new(FieldDef::new(
                    Name::column(*k).expect("a name"),
                    FieldType::Double(Default::default()),
                ))
            })
            .collect();
        let extra: Vec<String> = (0..20).map(|i| format!("x{i}")).collect();
        let mut doc = Map::new();
        doc.insert("$length".into(), 1.into());
        // The document holds the extra columns first, in reverse, and the
        // declared ones out of the order of their declarations.
        for k in extra.iter().rev() {
            doc.insert(k.clone(), serde_json::json!([1.0]));
        }
        doc.insert("b".into(), serde_json::json!([1.0]));
        doc.insert("a".into(), serde_json::json!([1.0]));
        let types: Map<String, Value> = extra
            .iter()
            .map(|k| (k.clone(), serde_json::json!({"kind": "double"})))
            .collect();
        doc.insert("$columns".into(), Value::Object(types));
        doc.insert("$facts".into(), serde_json::json!({"x3": {"unit": "mg"}}));
        let mut order = vec![Value::Null];
        order.extend(extra.iter().map(|k| Value::from(k.as_str())));
        doc.insert("$order".into(), Value::Array(order));
        let doc = Value::Object(doc);
        let tree = crate::ir::json::test_support::tree(&doc);
        let of_json: Vec<_> = document_columns(&doc, &declared)
            .iter()
            .map(|c| (c.name, c.declared, c.listed.is_some(), c.order))
            .collect();
        let of_tree: Vec<_> = document_columns(crate::tree::TreeRef::new(&tree), &declared)
            .iter()
            .map(|c| (c.name, c.declared, c.listed.is_some(), c.order))
            .collect();
        assert_eq!(of_json, of_tree);
        assert_eq!(of_json.len(), 22);
        assert_eq!(of_json[0], ("x19", None, true, Some(20)));
        assert_eq!(of_json[20], ("b", Some(1), false, None));
        assert_eq!(of_json[21], ("a", Some(0), false, None));
        let read = document_columns(&doc, &declared);
        let x3 = read.iter().find(|c| c.name == "x3").expect("x3");
        assert_eq!(
            x3.column_facts().expect("facts").0.unit.as_deref(),
            Some("mg")
        );
        assert_eq!(
            x3.extra_type().expect("a type"),
            FieldType::Double(Default::default())
        );
        let mut at: Vec<usize> = (0..read.len()).collect();
        at.sort_by_key(|&i| read[i].place(declared.len()));
        let ordered: Vec<&str> = at.iter().map(|&i| read[i].name).collect();
        let mut want = vec!["a", "b"];
        want.extend(extra.iter().map(String::as_str));
        assert_eq!(ordered, want);
        // An extra column that `$columns` does not list has no type.
        let bare = serde_json::json!({"$length": 1, "y": [1.0]});
        let read = document_columns(&bare, &declared);
        assert_eq!(
            read[0].extra_type().expect_err("no type").code,
            "column_type"
        );
    }
}
