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
//!
//! spec: R8/python#forms

use pyo3::buffer::{ElementType, PyBuffer, PyUntypedBuffer};
use pyo3::exceptions::{PyRecursionError, PyTypeError, PyValueError};
use pyo3::prelude::*;
use pyo3::pybacked::{PyBackedBytes, PyBackedStr};
use pyo3::types::{
    PyBool, PyByteArray, PyBytes, PyDate, PyDateAccess, PyDateTime, PyDelta, PyDeltaAccess, PyDict,
    PyFloat, PyInt, PyList, PyString, PyTimeAccess, PyTuple, PyTzInfo, PyTzInfoAccess,
};
use rtemis_r8::access::is_na_real;
use rtemis_r8::canonical::days_from_civil;
use rtemis_r8::validate::MAX_NESTING;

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
    /// A `bool`.
    Bool(bool),
    /// An `int` within the range of `i64`.
    Int(i64),
    /// An `int` beyond it: its sign and its digits.
    BigInt(bool, String),
    /// A `float`.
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
    /// Another object, by the name of its class.
    Other(String),
}

/// The cells of an array, in column-major order.
#[derive(Debug)]
pub enum Cells {
    /// Contiguous `float64` cells, read in place. None is a `NaN` that the
    /// core reads in an array of doubles as a missing item (`is_na_real()`): a
    /// `NaN` of any bits is a number in Python, so an array that holds one is
    /// copied.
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
            Cells::Bools(v) => v.get(i).copied().map(Node::Bool),
        }
    }
}

/// The microseconds of a day.
const DAY: i64 = 86_400_000_000;

/// The tree of the value `x`.
pub fn capture(x: &Bound<'_, PyAny>) -> PyResult<Node> {
    node(x, 0)
}

fn node(x: &Bound<'_, PyAny>, depth: u32) -> PyResult<Node> {
    // The validator refuses a value that nests deeper than `MAX_NESTING`
    // (`too_deep`); a container in itself, which has no depth, ends here.
    if depth > 2 * MAX_NESTING {
        return Err(PyRecursionError::new_err(
            "the value nests without end or deeper than an R8 value may",
        ));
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
            Err(_) => Ok(Node::BigInt(i.lt(0)?, i.str()?.to_string())),
        };
    }
    if let Ok(f) = x.cast::<PyFloat>() {
        return Ok(Node::Float(number(f.value())));
    }
    if let Ok(s) = x.cast::<PyString>() {
        return Ok(match PyBackedStr::try_from(s.clone()) {
            Ok(s) => Node::Str(s),
            Err(_) => Node::Other("a `str` that holds a lone surrogate".to_string()),
        });
    }
    if let Ok(t) = x.cast::<PyDateTime>() {
        return datetime(t);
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
    if let Ok(l) = x.cast::<PyList>() {
        return l
            .iter()
            .map(|x| node(&x, depth + 1))
            .collect::<PyResult<_>>()
            .map(Node::List);
    }
    if let Ok(t) = x.cast::<PyTuple>() {
        return t
            .iter()
            .map(|x| node(&x, depth + 1))
            .collect::<PyResult<_>>()
            .map(Node::List);
    }
    if let Ok(d) = x.cast::<PyDict>() {
        return d
            .iter()
            .map(|(k, v)| {
                let k = k.cast::<PyString>().map_err(|_| {
                    PyTypeError::new_err("the keys of a dictionary given to R8 are strings")
                })?;
                Ok((PyBackedStr::try_from(k.clone())?, node(&v, depth + 1)?))
            })
            .collect::<PyResult<_>>()
            .map(Node::Dict);
    }
    if let Some(n) = array(x)? {
        return Ok(n);
    }
    Ok(Node::Other(format!("a `{}`", x.get_type().name()?)))
}

/// The number `x`, whose `NaN` is the one `NaN` that is no missing value.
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
/// for an object that exports none.
fn array(x: &Bound<'_, PyAny>) -> PyResult<Option<Node>> {
    let Ok(b) = PyUntypedBuffer::get(x) else {
        return Ok(None);
    };
    let py = x.py();
    let shape = b.shape().to_vec();
    let len = b.item_count();
    let cells = match ElementType::from_format(b.format()) {
        ElementType::Float { bytes: 8 } => {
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
        ElementType::Float { bytes: 4 } => {
            let v = b.into_typed::<f32>()?.to_fortran_vec(py)?;
            Cells::Doubles(v.into_iter().map(|x| number(f64::from(x))).collect())
        }
        ElementType::SignedInteger { bytes: 4 } => {
            let b = b.into_typed::<i32>()?;
            let a = Array {
                cells: Cells::Int32(b),
                shape: Vec::new(),
                len,
            };
            let plain = a.i32s().is_some_and(|s| !s.contains(&i32::MIN));
            match a.cells {
                Cells::Int32(b) if !plain => Cells::Integers(widened(b, py)?),
                cells => cells,
            }
        }
        ElementType::SignedInteger { bytes: 8 } => {
            Cells::Integers(b.into_typed::<i64>()?.to_fortran_vec(py)?)
        }
        ElementType::SignedInteger { bytes: 2 } => {
            Cells::Integers(widened(b.into_typed::<i16>()?, py)?)
        }
        ElementType::SignedInteger { bytes: 1 } => {
            Cells::Integers(widened(b.into_typed::<i8>()?, py)?)
        }
        ElementType::UnsignedInteger { bytes: 1 } => {
            Cells::Integers(widened(b.into_typed::<u8>()?, py)?)
        }
        ElementType::UnsignedInteger { bytes: 2 } => {
            Cells::Integers(widened(b.into_typed::<u16>()?, py)?)
        }
        ElementType::UnsignedInteger { bytes: 4 } => {
            Cells::Integers(widened(b.into_typed::<u32>()?, py)?)
        }
        ElementType::UnsignedInteger { bytes: 8 } => {
            let v = b.into_typed::<u64>()?.to_fortran_vec(py)?;
            let v: Result<Vec<i64>, _> = v.into_iter().map(i64::try_from).collect();
            Cells::Integers(v.map_err(|_| {
                PyValueError::new_err(
                    "an array of `uint64` holds a number beyond the range of `int64`",
                )
            })?)
        }
        // PyO3 has no `bool` element: `numpy` gives the bytes of the cells.
        ElementType::Bool => {
            let bytes = x.call_method1("astype", ("uint8",))?;
            let v = PyBuffer::<u8>::get(&bytes)?.to_fortran_vec(py)?;
            Cells::Bools(v.into_iter().map(|b| b != 0).collect())
        }
        _ => return Ok(None),
    };
    let array = Array { cells, shape, len };
    if array.shape.is_empty() {
        return Ok(array.cell(0));
    }
    Ok(Some(Node::Array(array)))
}

fn widened<T>(b: PyBuffer<T>, py: Python<'_>) -> PyResult<Vec<i64>>
where
    T: pyo3::buffer::Element,
    i64: From<T>,
{
    Ok(b.to_fortran_vec(py)?.into_iter().map(i64::from).collect())
}
