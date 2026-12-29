//! The capture of a Python value: a tree that one walk of the value builds,
//! and that the value-access trait reads ([`crate::view`]).
//!
//! A handle of `rtemis_r8::access::Access` is `Copy` and outlives the read
//! that returned it, and Python returns a new reference for the item of a
//! list, so the tree holds what the handles point to. A scalar is copied, a
//! text and bytes are held by reference, and the cells of a contiguous array
//! of `float64` or `int32` are read in place through the buffer protocol. A
//! list that a later statement of Python changes leaves the tree as it was.
//!
//! A struct, an enum value, a map, a table, and an open factor have the shape
//! of their JSON form, in dictionaries and lists, whose leaves are Python's
//! own objects.

use std::borrow::Cow;
use std::ffi::CStr;
use std::sync::Arc;

use pyo3::buffer::{Element, ElementType, PyBuffer, PyUntypedBuffer};
use pyo3::exceptions::{PyBufferError, PyValueError};
use pyo3::prelude::*;
use pyo3::pybacked::{PyBackedBytes, PyBackedStr};
use pyo3::types::{
    PyBool, PyByteArray, PyBytes, PyDate, PyDateAccess, PyDateTime, PyDelta, PyDeltaAccess, PyDict,
    PyFloat, PyInt, PyList, PyMemoryView, PyRange, PyString, PyTimeAccess, PyTuple, PyTzInfo,
    PyTzInfoAccess,
};
use rtemis_r8::access::{Form, is_na_real, too_deep};
use rtemis_r8::canonical::days_from_civil;
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::ir::FieldType;
use rtemis_r8::problem::{Held, PythonSyntax, Segment, ValueForm, ValueKind};
use rtemis_r8::rules::Shown;
use rtemis_r8::table::owned::{OwnedView, Table, TableError};
use rtemis_r8::validate::MAX_NESTING;
use rtemis_r8::value::{Cell, OwnedList, OwnedValue, Within};

use crate::categorical::Labels;
use crate::declare::{redeclared, registry};
use crate::file_value::file_cell;
use crate::missing::is_missing;
use crate::table::Column;
use crate::tables::TableValue;
use crate::value::Value;

/// The zone of an aware `datetime`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Zone {
    /// `datetime.timezone.utc`: an instant, of no zone of its own.
    Utc,
    /// A zone of the IANA database, by the `key` of its `zoneinfo.ZoneInfo`.
    Named(String),
    /// A `tzinfo` without a name in the IANA database, such as a fixed
    /// offset: its text.
    Unnamed(String),
}

/// A node of the tree.
#[derive(Debug)]
pub enum Node {
    /// `None`.
    None,
    /// `r8.missing`.
    Missing,
    /// A `bool`.
    Bool(bool),
    /// An `int` within the range of `i64`.
    Int(i64),
    /// An `int` beyond it.
    BigInt(BigInt),
    /// A `float`. A `NaN` is the missing value whose reason is "NaN"
    /// ([`Node::is_nan()`]).
    Float(f64),
    /// A `str`.
    Str(PyBackedStr),
    /// A `datetime.date`, in days since 1970-01-01.
    Date(i64),
    /// An aware `datetime.datetime`, in microseconds since
    /// 1970-01-01T00:00:00Z, with its zone.
    Instant(i64, Zone),
    /// A naive `datetime.datetime`, in microseconds since the civil reading
    /// 1970-01-01T00:00:00.
    Civil(i64),
    /// `bytes` or a `bytearray`.
    Bytes(PyBackedBytes),
    /// A `list` or a `tuple`.
    List(Vec<Node>),
    /// A `dict` of `str` keys, in its order.
    Dict(Vec<(PyBackedStr, Node)>),
    /// An array of one dimension or more that exports its buffer.
    Array(Array),
    /// A `str` that holds a lone surrogate, which has no UTF-8 text.
    Surrogate,
    /// A file or a directory, and a value of a struct, a vector, or a factor that the core
    /// holds, shared ([`capture_held()`]).
    Held(Cell),
    /// Another object, by the name of its class, and, for an array, that of the type of
    /// its cells.
    Other(String, Option<String>),
}

/// An `int` beyond the range of `i64`.
#[derive(Debug)]
pub struct BigInt {
    /// Its digits after its sign, where Python writes them: an `int` of 4,300
    /// digits at most by default.
    digits: Option<String>,
    /// The bits of its magnitude.
    bits: u64,
    /// The double of the same number, where there is one.
    pub double: Option<f64>,
}

impl Node {
    /// Whether an item of a sequence is missing: `None`, `r8.missing`, or a `NaN`.
    pub fn is_missing_item(&self) -> bool {
        matches!(self, Node::None | Node::Missing) || self.is_nan()
    }

    /// Whether the node is a missing value that a field or an item of the type `ty` holds
    /// without a reason: `r8.missing` of a single value, and a `NaN` of one that is no
    /// double. A double holds a `NaN` as it is, with its reason.
    pub fn is_missing_of(&self, ty: &FieldType) -> bool {
        match self {
            Node::Missing => ty.is_scalar(),
            _ => self.is_nan() && ty.is_scalar() && !matches!(ty, FieldType::Double(_)),
        }
    }

    /// Whether the node is a `NaN`.
    pub fn is_nan(&self) -> bool {
        matches!(self, Node::Float(x) if x.is_nan())
    }
}

impl BigInt {
    fn new(i: &Bound<'_, PyInt>) -> PyResult<BigInt> {
        // The number of an object of a subclass, whose methods can differ.
        // SAFETY: `i` is a live object, and the function gives a new reference.
        let i =
            unsafe { Bound::from_owned_ptr_or_err(i.py(), pyo3::ffi::PyNumber_Index(i.as_ptr()))? };
        let digits = i.str().ok().map(|s| s.to_string());
        let bits = i.call_method0("bit_length")?.extract()?;
        // Python compares a `float` and an `int` exactly.
        let double = match i.extract::<f64>() {
            Ok(x) if PyFloat::new(i.py(), x).as_any().eq(&i)? => Some(x),
            _ => None,
        };
        Ok(BigInt {
            digits,
            bits,
            double,
        })
    }

    /// The number as a message shows it: its digits, or its size where Python
    /// writes no digits of it.
    pub fn shown(&self) -> Shown {
        match &self.digits {
            Some(d) => Shown::Number(d.clone()),
            None => Shown::BitLength(self.bits),
        }
    }

    /// `u64 -> BigInt`: a cell of a `uint64` array beyond the range of `i64`,
    /// read as Python reads it, an `int`.
    fn of_u64(x: u64) -> BigInt {
        BigInt {
            digits: Some(x.to_string()),
            bits: u64::from(u64::BITS - x.leading_zeros()),
            // The nearest double, where it is the number: `u128` holds 2^64.
            double: Some(x as f64).filter(|&d| d as u128 == u128::from(x)),
        }
    }
}

/// The cells of an array, in column-major order.
#[derive(Debug)]
pub enum Cells {
    /// Contiguous `float64` cells, read in place. None is a `NaN` of the bits that
    /// the core reads as a missing item without a reason (`is_na_real()`): a `NaN` of
    /// any bits has the reason "NaN" in Python, so an array that holds one is copied.
    Float64(PyBuffer<f64>),
    /// Contiguous `int32` cells, read in place. `i32::MIN` is none of them:
    /// the core reads it in an array of `i32` as a missing item, and it is a
    /// number in Python, so an array that holds it is copied to `i64`.
    Int32(PyBuffer<i32>),
    /// Floating-point cells of another width or layout, as `f64`.
    Doubles(Vec<f64>),
    /// Integer cells of another width or layout, as `i64`.
    Integers(Vec<i64>),
    /// Boolean cells.
    Bools(Vec<bool>),
    /// The cells of a `uint64` array that holds a number beyond the range of
    /// `i64`, each such cell read as an `int` beyond it ([`Node::BigInt`]).
    Unsigned(Vec<u64>),
}

/// An array: its cells and its extents.
#[derive(Debug)]
pub struct Array {
    /// The cells.
    pub cells: Cells,
    /// The extent of each dimension.
    pub shape: Vec<usize>,
    /// The number of cells.
    pub len: usize,
}

impl Array {
    /// The cells as one array of doubles, where the array holds them so.
    pub fn f64s(&self) -> Option<&[f64]> {
        match &self.cells {
            Cells::Float64(b) => {
                let p = b.as_fortran_slice_ptr()?;
                // SAFETY: the buffer is contiguous and aligned for `f64`
                // (`as_fortran_slice_ptr()`), and `self` holds its export, so
                // the memory lives as long as `self`. The thread is attached to
                // the interpreter for the whole call that captured the array,
                // and the module declares that it uses the GIL, so no Python
                // code writes a cell meanwhile.
                Some(unsafe { p.as_ref() })
            }
            Cells::Doubles(v) => Some(v),
            _ => None,
        }
    }

    /// The cells as one array of `i32`, where the array holds them so and
    /// none is `i32::MIN`.
    pub fn i32s(&self) -> Option<&[i32]> {
        match &self.cells {
            Cells::Int32(b) => {
                let p = b.as_fortran_slice_ptr()?;
                // SAFETY: as in `f64s()`.
                Some(unsafe { p.as_ref() })
            }
            _ => None,
        }
    }

    /// Cell `i` as a scalar node; `None` beyond the cells.
    pub fn cell(&self, i: usize) -> Option<Node> {
        match &self.cells {
            Cells::Float64(_) | Cells::Doubles(_) => self.f64s()?.get(i).copied().map(Node::Float),
            Cells::Int32(_) => self.i32s()?.get(i).map(|&x| Node::Int(i64::from(x))),
            Cells::Integers(v) => v.get(i).copied().map(Node::Int),
            Cells::Unsigned(v) => v.get(i).map(|&x| match i64::try_from(x) {
                Ok(x) => Node::Int(x),
                Err(_) => Node::BigInt(BigInt::of_u64(x)),
            }),
            Cells::Bools(v) => v.get(i).copied().map(Node::Bool),
        }
    }
}

/// The microseconds of a day.
const DAY: i64 = 86_400_000_000;

/// The tree of the value `x`.
pub fn capture(x: &Bound<'_, PyAny>) -> Result<Node, Refused> {
    node(x, 0, false)
}

/// [`capture()`], where a value of a struct, a `Vec`, and labels are nodes of their own
/// ([`Node::Held`]), which [`crate::given::Arg`] reads.
pub fn capture_held(x: &Bound<'_, PyAny>) -> Result<Node, Refused> {
    node(x, 0, true)
}

/// Why a value is not captured: an exception that Python raised, or the
/// refusal of an object, the problem of its form at the segments of its path,
/// which R8 raises as a value's problem ([`ValueError::of_form`]).
pub enum Refused {
    /// An exception that Python raised.
    Python(PyErr),
    /// The problem of an object's form, and the segments of its path.
    Form(Form, Vec<Segment>),
}

impl From<PyErr> for Refused {
    fn from(e: PyErr) -> Self {
        Refused::Python(e)
    }
}

impl Refused {
    /// The refusal of a child at the segment `s` of its parent's path, which
    /// a refusal meets once, at a depth of at most `2 * MAX_NESTING`.
    fn under(mut self, s: impl FnOnce() -> Segment) -> Self {
        if let Refused::Form(_, path) = &mut self {
            path.insert(0, s());
        }
        self
    }
}

fn node(x: &Bound<'_, PyAny>, depth: u32, held: bool) -> Result<Node, Refused> {
    // The validator refuses a value that nests deeper than `MAX_NESTING`
    // (`too_deep`); a container in itself, which has no depth, ends here.
    if depth > 2 * MAX_NESTING {
        return Err(Refused::Form(too_deep(), Vec::new()));
    }
    if x.is_none() {
        return Ok(Node::None);
    }
    // `bool` is a subclass of `int`, and `datetime` one of `date`.
    if let Ok(b) = x.cast::<PyBool>() {
        return Ok(Node::Bool(b.is_true()));
    }
    if let Ok(i) = x.cast::<PyInt>() {
        return match i.extract::<i64>() {
            Ok(v) => Ok(Node::Int(v)),
            Err(_) => Ok(Node::BigInt(BigInt::new(i)?)),
        };
    }
    if let Ok(f) = x.cast::<PyFloat>() {
        return Ok(Node::Float(number(f.value())));
    }
    if let Ok(s) = x.cast::<PyString>() {
        return Ok(match PyBackedStr::try_from(s.clone()) {
            Ok(s) => Node::Str(s),
            Err(_) => Node::Surrogate,
        });
    }
    if let Ok(t) = x.cast::<PyDateTime>() {
        return Ok(datetime(t)?);
    }
    if let Ok(d) = x.cast::<PyDate>() {
        return Ok(Node::Date(days(d)));
    }
    if let Ok(b) = x.cast::<PyBytes>() {
        return Ok(Node::Bytes(b.clone().into()));
    }
    if let Ok(b) = x.cast::<PyByteArray>() {
        return Ok(Node::Bytes(b.clone().into()));
    }
    let item = |(i, x): (usize, Bound<'_, PyAny>)| {
        node(&x, depth + 1, held).map_err(|r| r.under(|| Segment::Element(i as u64, Held::Boxed)))
    };
    if let Ok(l) = x.cast::<PyList>() {
        return l
            .iter()
            .enumerate()
            .map(item)
            .collect::<Result<_, _>>()
            .map(Node::List);
    }
    if let Ok(t) = x.cast::<PyTuple>() {
        return t
            .iter()
            .enumerate()
            .map(item)
            .collect::<Result<_, _>>()
            .map(Node::List);
    }
    // A longer range has more items than a vector holds, and is refused by its class
    // before its items take memory.
    if x.is_instance_of::<PyRange>()
        && let Ok(n) = x.len()
        && i32::try_from(n).is_ok()
    {
        let items = x.try_iter()?.enumerate();
        return items
            .map(|(i, x)| item((i, x?)))
            .collect::<Result<_, _>>()
            .map(Node::List);
    }
    if let Ok(d) = x.cast::<PyDict>() {
        // A copy, since the capture of an item can run Python code.
        return d
            .copy()?
            .iter()
            .enumerate()
            .map(|(i, (k, v))| {
                let Ok(k) = k.cast::<PyString>() else {
                    let found = Shown::Class(k.get_type().name()?.to_string());
                    let f = Form::mismatch_shown(ValueKind::MapKey, Some(ValueForm::Python), found);
                    return Err(Refused::Form(f, Vec::new()));
                };
                let k = PyBackedStr::try_from(k.clone())?;
                let v = node(&v, depth + 1, held)
                    .map_err(|r| r.under(|| Segment::Key(k.to_string(), Some(i as u64))))?;
                Ok((k, v))
            })
            .collect::<Result<_, _>>()
            .map(Node::Dict);
    }
    if is_missing(x)? {
        return Ok(Node::Missing);
    }
    if let Some(cell) = file_cell(x) {
        return Ok(Node::Held(cell));
    }
    if held && let Some(cell) = held_cell(x) {
        return as_registered(cell).map(Node::Held);
    }
    if let Some(n) = array(x, depth)? {
        return Ok(n);
    }
    Ok(Node::Other(x.get_type().name()?.to_string(), cells_type(x)))
}

/// The name of the type of the cells of an array, `x.dtype.name`; `None` for an object
/// without one.
fn cells_type(x: &Bound<'_, PyAny>) -> Option<String> {
    let has_cells = x.getattr_opt("ndim").ok()??.extract::<usize>().ok()? > 0;
    let dtype = x.getattr_opt("dtype").ok()??;
    dtype
        .getattr("name")
        .ok()?
        .extract()
        .ok()
        .filter(|_| has_cells)
}

/// The cell of an object that shares what the core holds.
pub(crate) fn held_cell(x: &Bound<'_, PyAny>) -> Option<Cell> {
    if let Ok(v) = x.cast::<Value>() {
        return Some(Cell::Value(v.get().0.clone()));
    }
    if let Ok(t) = x.cast::<TableValue>() {
        return Some(Cell::Table(Arc::new(t.get().0.clone())));
    }
    if let Ok(x) = x.cast::<Labels>() {
        return x.get().cell();
    }
    x.cast::<Column>().ok()?.get().items.cell()
}

/// The cell `x`, a table of it under the registered declaration of its type. A table and a
/// value made under a declaration that differs in what a value holds are refused
/// (`declaration_changed`), as R refuses them. A value of a class whose statement ran again
/// unchanged is of the registered declaration.
pub(crate) fn as_registered(x: Cell) -> Result<Cell, Refused> {
    let docs = registry().snapshot();
    let other = |differs| {
        let form = Form::other_declaration(differs, Some(ValueForm::Python));
        Refused::Form(form, Vec::new())
    };
    let registered = |x: &Cell| match x {
        Cell::Table(t) => match t.with_registered_type(&docs) {
            Ok(t) => Ok(Cell::Table(Arc::new(t))),
            Err(e) => match e.why() {
                TableError::Other(o) => Err(other(o.difference(&PythonSyntax))),
                _ => unreachable!(),
            },
        },
        Cell::Value(v) => match v.value_type().difference(&docs, &PythonSyntax) {
            Some(differs) => Err(other(differs)),
            None => Ok(under_registered(v, &docs).unwrap_or_else(|| x.clone())),
        },
        x => Ok(x.clone()),
    };
    let Cell::List(items) = &x else {
        return registered(&x);
    };
    let named = |x: &Cell| matches!(x, Cell::Table(_) | Cell::Value(_));
    if !items.items().iter().any(named) {
        return Ok(x);
    }
    let item = |(i, x): (usize, &Cell)| {
        registered(x).map_err(|r| r.under(|| Segment::Element(i as u64, Held::Boxed)))
    };
    let items = items.items().iter().enumerate().map(item);
    let items = OwnedList::new(items.collect::<Result<_, _>>()?).expect("items");
    Ok(Cell::List(Arc::new(items)))
}

/// `value -> value`: `x` as a read or a print shows it, which withholds each field that a
/// later class statement marks as sensitive ([`OwnedValue::marked()`]).
pub(crate) fn as_shown(x: &OwnedValue) -> Cow<'_, OwnedValue> {
    let marked = redeclared().and_then(|docs| x.marked(&docs));
    marked.map_or(Cow::Borrowed(x), Cow::Owned)
}

/// [`as_shown()`] of a table.
pub(crate) fn table_as_shown(x: &Table) -> Cow<'_, Table> {
    let marked = redeclared().and_then(|docs| x.marked(&docs));
    marked.map_or(Cow::Borrowed(x), Cow::Owned)
}

/// The value `x` under the declaration of its type in `docs`, whose sensitive fields are
/// withheld from then on; `None` where it is of that declaration already, and where `docs`
/// holds no such type.
fn under_registered(x: &OwnedValue, docs: &Snapshot) -> Option<Cell> {
    let now = docs.value_type(x.value_type().name())?;
    if now.is_same(x.value_type()) {
        return None;
    }
    Cell::of_named(OwnedView::of_value(x), now.name(), &Within::session(docs)).ok()
}

/// The number `x`, whose `NaN` is the one whose reason is "NaN".
fn number(x: f64) -> f64 {
    if x.is_nan() { f64::NAN } else { x }
}

/// The days of a date since 1970-01-01.
fn days(d: &impl PyDateAccess) -> i64 {
    days_from_civil(
        i64::from(d.get_year()),
        i64::from(d.get_month()),
        i64::from(d.get_day()),
    )
}

/// A `datetime`: civil where it is naive, and an instant where it is aware,
/// that is, where its `utcoffset()` gives an offset.
fn datetime(t: &Bound<'_, PyDateTime>) -> PyResult<Node> {
    let time =
        i64::from(t.get_hour()) * 3600 + i64::from(t.get_minute()) * 60 + i64::from(t.get_second());
    let civil = days(t) * DAY + time * 1_000_000 + i64::from(t.get_microsecond());
    let offset = t.call_method0("utcoffset")?;
    let Ok(offset) = offset.cast::<PyDelta>() else {
        return Ok(Node::Civil(civil));
    };
    let offset = i64::from(offset.get_days()) * DAY
        + i64::from(offset.get_seconds()) * 1_000_000
        + i64::from(offset.get_microseconds());
    let zone = match t.get_tzinfo() {
        Some(z) if z.is(&*PyTzInfo::utc(t.py())?) => Zone::Utc,
        Some(z) => match z.getattr("key").and_then(|k| k.extract::<String>()) {
            Ok(key) => Zone::Named(key),
            Err(_) => Zone::Unnamed(z.str()?.to_string()),
        },
        None => Zone::Utc,
    };
    Ok(Node::Instant(civil - offset, zone))
}

/// An object that exports a buffer of numbers or booleans: an array, or the
/// scalar of a buffer without dimensions, such as `numpy.int64(1)`. `None`
/// for an object that exports none, or one of other cells, such as an array
/// of `datetime64`. The error of an export that fails otherwise is raised.
fn array(x: &Bound<'_, PyAny>, depth: u32) -> Result<Option<Node>, Refused> {
    let py = x.py();
    // SAFETY: `x` is a live object.
    if unsafe { pyo3::ffi::PyObject_CheckBuffer(x.as_ptr()) } == 0 {
        return Ok(None);
    }
    if let Some(n) = masked(x, depth)? {
        return Ok(Some(n));
    }
    // The memory view is the one export of `x`, which every read below shares.
    let view = match PyMemoryView::from(x) {
        Ok(v) => v,
        // `numpy` raises `ValueError` for cells that a buffer does not describe.
        Err(e) if e.is_instance_of::<PyBufferError>(py) || e.is_instance_of::<PyValueError>(py) => {
            return Ok(None);
        }
        Err(e) => return Err(e.into()),
    };
    // A number of `numpy`, such as an item of an array, is one value.
    if view.getattr("ndim")?.extract::<usize>()? == 0 {
        return match x.getattr_opt("item")? {
            Some(item) => node(&item.call0()?, depth + 1, false).map(Some),
            None => Ok(None),
        };
    }
    let b = PyUntypedBuffer::get(&view)?;
    // `numpy.datetime64` exports the bytes of its count, which are no numbers.
    if matches!(
        ElementType::from_format(b.format()),
        ElementType::UnsignedInteger { bytes: 1 }
    ) && let Some(dtype) = x.getattr_opt("dtype")?
        && matches!(&*dtype.getattr("kind")?.extract::<String>()?, "M" | "m")
    {
        return Ok(None);
    }
    let shape = b.shape().to_vec();
    let len = b.item_count();
    let in_place = order(b.format()).is_none();
    let cells = match ElementType::from_format(b.format()) {
        ElementType::Float { bytes: 8 } if in_place => {
            let a = Array {
                cells: Cells::Float64(b.into_typed::<f64>()?),
                shape: Vec::new(),
                len,
            };
            let plain = a.f64s().is_some_and(|s| !s.iter().any(|&x| is_na_real(x)));
            match a.cells {
                Cells::Float64(b) if !plain => {
                    Cells::Doubles(b.to_fortran_vec(py)?.into_iter().map(number).collect())
                }
                cells => cells,
            }
        }
        ElementType::SignedInteger { bytes: 4 } if in_place => {
            let a = Array {
                cells: Cells::Int32(b.into_typed::<i32>()?),
                shape: Vec::new(),
                len,
            };
            let plain = a.i32s().is_some_and(|s| !s.contains(&i32::MIN));
            match a.cells {
                Cells::Int32(b) if !plain => {
                    Cells::Integers(b.to_fortran_vec(py)?.into_iter().map(i64::from).collect())
                }
                cells => cells,
            }
        }
        ElementType::Float { bytes: 8 } => Cells::Doubles(copied(&view, b, number)?),
        ElementType::Float { bytes: 4 } => {
            Cells::Doubles(copied(&view, b, |x: f32| number(f64::from(x)))?)
        }
        ElementType::SignedInteger { bytes: 8 } => Cells::Integers(copied(&view, b, |x: i64| x)?),
        ElementType::SignedInteger { bytes: 4 } => {
            Cells::Integers(copied(&view, b, |x: i32| x.into())?)
        }
        ElementType::SignedInteger { bytes: 2 } => {
            Cells::Integers(copied(&view, b, |x: i16| x.into())?)
        }
        ElementType::SignedInteger { bytes: 1 } => {
            Cells::Integers(copied(&view, b, |x: i8| x.into())?)
        }
        ElementType::UnsignedInteger { bytes: 1 } => {
            Cells::Integers(copied(&view, b, |x: u8| x.into())?)
        }
        ElementType::UnsignedInteger { bytes: 2 } => {
            Cells::Integers(copied(&view, b, |x: u16| x.into())?)
        }
        ElementType::UnsignedInteger { bytes: 4 } => {
            Cells::Integers(copied(&view, b, |x: u32| x.into())?)
        }
        ElementType::UnsignedInteger { bytes: 8 } => {
            let v = copied(&view, b, |x: u64| x)?;
            match v.iter().map(|&x| i64::try_from(x)).collect() {
                Ok(v) => Cells::Integers(v),
                Err(_) => Cells::Unsigned(v),
            }
        }
        ElementType::Bool => Cells::Bools(
            bytes_of(&view)?
                .as_bytes()
                .iter()
                .map(|&b| b != 0)
                .collect(),
        ),
        _ => return Ok(None),
    };
    let array = Array { cells, shape, len };
    if array.shape.is_empty() {
        return Ok(array.cell(0));
    }
    Ok(Some(Node::Array(array)))
}

/// The tree of an array of `numpy.ma`, whose masked cells are missing items;
/// `None` for another object. Its buffer holds a number in a masked cell.
fn masked(x: &Bound<'_, PyAny>, depth: u32) -> Result<Option<Node>, Refused> {
    let modules = x.py().import("sys")?.getattr("modules")?;
    let Ok(ma) = modules.get_item("numpy.ma") else {
        return Ok(None);
    };
    if !x.is_instance(&ma.getattr("MaskedArray")?)? {
        return Ok(None);
    }
    let cells = if ma.call_method1("is_masked", (x,))?.is_truthy()? {
        x.call_method0("tolist")?
    } else {
        x.getattr("data")?
    };
    node(&cells, depth + 1, false).map(Some)
}

/// The order of bytes that a format states, as that of an array of `numpy` in
/// the order of another machine does, and that of every array of `ctypes`:
/// whether it is big-endian. PyO3 0.30 takes `>` for the order of a
/// little-endian machine, so its typed buffers read a format without one.
fn order(format: &CStr) -> Option<bool> {
    match format.to_bytes() {
        [b'<', ..] => Some(false),
        [b'>' | b'!', ..] => Some(true),
        _ => None,
    }
}

/// A number as the bytes of a cell hold it.
trait Number: Element {
    /// The number of `bytes`, as many as its width.
    fn read(bytes: &[u8], big: bool) -> Self;
}

macro_rules! number {
    ($($t:ty)*) => {$(
        impl Number for $t {
            fn read(bytes: &[u8], big: bool) -> Self {
                let mut b = [0; size_of::<$t>()];
                b.copy_from_slice(bytes);
                if big { <$t>::from_be_bytes(b) } else { <$t>::from_le_bytes(b) }
            }
        }
    )*};
}
number!(f32 f64 i8 i16 i32 i64 u8 u16 u32 u64);

/// The cells of `view`, whose buffer is `b`, in column-major order, each as `f`
/// gives it.
fn copied<T: Number, U>(
    view: &Bound<'_, PyMemoryView>,
    b: PyUntypedBuffer,
    f: impl Fn(T) -> U,
) -> PyResult<Vec<U>> {
    Ok(match order(b.format()) {
        None => {
            let v = b.into_typed::<T>()?.to_fortran_vec(view.py())?;
            v.into_iter().map(f).collect()
        }
        Some(big) => {
            let bytes = bytes_of(view)?;
            let cells = bytes.as_bytes().chunks_exact(size_of::<T>());
            cells.map(|c| f(T::read(c, big))).collect()
        }
    })
}

/// The bytes of the cells of `view` in column-major order.
fn bytes_of<'py>(view: &Bound<'py, PyMemoryView>) -> PyResult<Bound<'py, PyBytes>> {
    Ok(view
        .call_method1("tobytes", ("F",))?
        .cast_into::<PyBytes>()?)
}
