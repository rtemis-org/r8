//! The arguments of a value, and the value-access trait over its cells and over
//! an argument in another form than the stored one. It reads the types of the
//! benchmark: logicals, integers, doubles, strings, options, and vectors of
//! numbers given as a `list`, a `tuple`, a vector of another value, or an array
//! of native `float64`, `int32`, or `int64`.
//!
//! [`take`] reads an argument once, and can run Python code: the `__buffer__` of
//! a class. A view runs none, so the core reads every field in one state.

use std::borrow::Cow;
use std::ffi::c_int;

use pyo3::buffer::PyUntypedBuffer;
use pyo3::exceptions::{PyBufferError, PyRuntimeError, PyValueError};
use pyo3::ffi;
use pyo3::prelude::*;
use pyo3::types::PyString;
use rtemis_r8::access::{
    Access, Dense, Factor, Form, Read, SemiNode, Sparse, Storage, Table, Unnamed, not_integer,
};
use rtemis_r8::ir::{Column, EnumDef, FieldType};
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::TypeLookup;
use serde_json::{Map, Value};

use crate::Object;
use crate::cells::{Cell, Text, Vector, utf8};
use crate::plan::Plan;

/// An argument in another form than its field is stored in, with a reference to
/// each object that it holds.
pub enum Arg {
    Object(Py<PyAny>),
    /// The items of a `list` or a `tuple`.
    Items(Vec<Py<PyAny>>),
    /// The integers of an array, one of which 32 bits do not hold.
    Wide(Vec<i64>),
    /// A vector of the other storage, or the cell of a field that changes.
    Cell(Cell),
}

/// The type of a present value of `ty`.
fn present(ty: &FieldType) -> &FieldType {
    match ty {
        FieldType::Option { inner, .. } => inner,
        ty => ty,
    }
}

/// Whether `ty` is a vector of doubles, and `None` for another type than a
/// vector of numbers.
fn doubles(ty: &FieldType) -> Option<bool> {
    match ty {
        FieldType::Vec { element, .. } => match **element {
            FieldType::Double(_) => Some(true),
            FieldType::Integer(_) => Some(false),
            _ => None,
        },
        _ => None,
    }
}

/// Whether a field of `ty` is read and stored here.
pub fn is_read(ty: &FieldType) -> bool {
    let ty = present(ty);
    matches!(
        ty,
        FieldType::Logical | FieldType::Integer(_) | FieldType::Double(_) | FieldType::Character(_)
    ) || doubles(ty).is_some()
}

/// The number `x`, whose `NaN` is the one `NaN` that is no missing value.
fn number(x: f64) -> f64 {
    if x.is_nan() { f64::NAN } else { x }
}

/// The exact `float` `x`.
fn real(x: Object) -> Option<f64> {
    // SAFETY: `x` is a live object.
    let exact = unsafe { ffi::PyFloat_CheckExact(x) } != 0;
    exact.then(|| number(float(x)))
}

/// The exact `int` `x` that 32 bits hold.
fn whole(x: Object) -> Option<i32> {
    // SAFETY: `x` is a live object.
    let exact = unsafe { ffi::PyLong_CheckExact(x) } != 0;
    exact.then(|| narrow(int(x)))?
}

/// `i` as a cell holds it.
fn narrow(i: i64) -> Option<i32> {
    i32::try_from(i).ok().filter(|&i| i != i32::MIN)
}

/// The argument `x` of a field of `ty`, read once: its cell where the class of
/// `x` is one that the field is stored from, and otherwise the form in which the
/// core reads it. `None` is the missing value of an option, and a field not given
/// for another type (`spec: R8/python#open-questions`).
#[inline]
pub fn take(ty: &FieldType, x: &Bound<'_, PyAny>) -> PyResult<Result<Cell, Arg>> {
    let p = x.as_ptr();
    if x.is_none() {
        let optional = matches!(ty, FieldType::Option { .. });
        return Ok(Ok(if optional { Cell::Null } else { Cell::Absent }));
    }
    let ty = present(ty);
    let cell = match ty {
        FieldType::Double(_) => real(p).map(Cell::Double),
        FieldType::Integer(_) => whole(p).map(Cell::Integer),
        FieldType::Logical => logical(p).map(Cell::Logical),
        FieldType::Character(_) => {
            let text = x.cast::<PyString>().ok().and_then(Text::of);
            text.map(Cell::Text)
        }
        ty => match doubles(ty) {
            Some(doubles) => return vector(x, doubles),
            None => None,
        },
    };
    Ok(cell.ok_or_else(|| Arg::Object(x.clone().unbind())))
}

/// The argument `x` of a vector of doubles, or of integers.
fn vector(x: &Bound<'_, PyAny>, doubles: bool) -> PyResult<Result<Cell, Arg>> {
    let py = x.py();
    let of = |cell: Cell| {
        if matches!(cell, Cell::Doubles(_)) == doubles {
            Ok(cell)
        } else {
            Err(Arg::Cell(cell))
        }
    };
    if let Some(s) = items(x.as_ptr()) {
        let cell = if doubles {
            Vector::collect(py, s.len(), |i| real(s[i]))?.map(Cell::Doubles)
        } else {
            Vector::collect(py, s.len(), |i| whole(s[i]))?.map(Cell::Integers)
        };
        // SAFETY: no Python code has run since `items()` read the container,
        // which keeps its items alive.
        let held = |&x: &Object| unsafe { Bound::from_borrowed_ptr(py, x).unbind() };
        return Ok(cell.ok_or_else(|| Arg::Items(s.iter().map(held).collect())));
    }
    if let Some(v) = Vector::of(x) {
        return Ok(of(Cell::Doubles(v)));
    }
    if let Some(v) = Vector::of(x) {
        return Ok(of(Cell::Integers(v)));
    }
    let object = || Ok(Err(Arg::Object(x.clone().unbind())));
    // SAFETY: `x` is a live object.
    if unsafe { ffi::PyObject_CheckBuffer(x.as_ptr()) } == 0 {
        return object();
    }
    if let Some(cells) = unmasked(x)? {
        return vector(&cells, doubles);
    }
    let b = match PyUntypedBuffer::get(x) {
        Ok(b) => b,
        // `numpy` raises `ValueError` for cells that a buffer does not describe.
        Err(e) if e.is_instance_of::<PyBufferError>(py) || e.is_instance_of::<PyValueError>(py) => {
            return object();
        }
        Err(e) => return Err(e),
    };
    if b.dimensions() != 1 || !b.is_c_contiguous() {
        return object();
    }
    let (p, n) = (b.buf_ptr(), b.item_count());
    // The formats of numbers in the machine's order of bytes.
    // SAFETY: the export, which `b` holds, is `n` contiguous numbers of the
    // format's type.
    unsafe {
        match (b.format().to_bytes(), b.item_size()) {
            (b"d", 8) => {
                let p = p.cast::<f64>();
                let v = Vector::collect(py, n, |i| Some(number(p.add(i).read_unaligned())))?;
                Ok(of(v.map_or(Cell::Absent, Cell::Doubles)))
            }
            (b"i" | b"l", 4) => Ok(integers(py, p.cast::<i32>(), n)?.and_then(of)),
            (b"l" | b"q", 8) => Ok(integers(py, p.cast::<i64>(), n)?.and_then(of)),
            _ => object(),
        }
    }
}

/// The vector of the `n` integers at `p`, or the integers as `i64` where 32 bits
/// do not hold one of them.
unsafe fn integers<T: Copy + Into<i64>>(
    py: Python<'_>,
    p: *const T,
    n: usize,
) -> PyResult<Result<Cell, Arg>> {
    let read = |i| -> i64 { unsafe { p.add(i).read_unaligned() }.into() };
    // Each number is read once, and no number ends the loop, which the compiler
    // then computes in blocks.
    let mut fits = true;
    let v = Vector::collect(py, n, |i| {
        let x = read(i);
        fits &= x > i32::MIN.into() && x <= i32::MAX.into();
        Some(x as i32)
    })?;
    Ok(match v {
        Some(v) if fits => Ok(Cell::Integers(v)),
        _ => Err(Arg::Wide((0..n).map(read).collect())),
    })
}

/// The cells of an array of `numpy.ma`, whose buffer holds a number in a masked
/// cell: a `list` with `None` for each masked cell, or the array without its
/// mask. `None` for another object.
fn unmasked<'py>(x: &Bound<'py, PyAny>) -> PyResult<Option<Bound<'py, PyAny>>> {
    // `MaskedArray` is a class of Python code, and `ndarray` is not.
    // SAFETY: `x` is a live object.
    if unsafe { ffi::PyType_GetFlags(x.get_type_ptr()) } & ffi::Py_TPFLAGS_HEAPTYPE == 0 {
        return Ok(None);
    }
    let modules = x.py().import("sys")?.getattr("modules")?;
    let Ok(ma) = modules.get_item("numpy.ma") else {
        return Ok(None);
    };
    if !x.is_instance(&ma.getattr("MaskedArray")?)? {
        return Ok(None);
    }
    if ma.call_method1("is_masked", (x,))?.is_truthy()? {
        x.call_method0("tolist").map(Some)
    } else {
        x.getattr("data").map(Some)
    }
}

impl Arg {
    /// The cell of the argument, which the core has admitted as a value of `ty`
    /// with its conversions.
    pub fn into_cell(self, py: Python<'_>, ty: &FieldType) -> PyResult<Cell> {
        let ty = present(ty);
        let doubles = doubles(ty);
        if let Arg::Cell(cell) = self {
            let converts = match cell {
                Cell::Doubles(_) => doubles == Some(false),
                Cell::Integers(_) => doubles == Some(true),
                _ => false,
            };
            if !converts {
                return Ok(cell);
            }
            return Arg::converted(View::Cell(&cell), py, ty);
        }
        Arg::converted(View::of(&self), py, ty)
    }

    fn converted(v: View<'_>, py: Python<'_>, ty: &FieldType) -> PyResult<Cell> {
        let unread = |why: String| {
            PyRuntimeError::new_err(format!("the core admits a value that has no cell: {why}"))
        };
        let integer = |v: View<'_>| v.integer().ok().and_then(narrow);
        let cell = match ty {
            FieldType::Integer(_) => integer(v).map(Cell::Integer),
            FieldType::Double(_) => v.double().ok().map(Cell::Double),
            ty => {
                let n = v.len().unwrap_or(0);
                match doubles(ty) {
                    Some(true) => {
                        Vector::collect(py, n, |i| v.item(i).double().ok())?.map(Cell::Doubles)
                    }
                    Some(false) => {
                        Vector::collect(py, n, |i| integer(v.item(i)))?.map(Cell::Integers)
                    }
                    None => None,
                }
            }
        };
        cell.ok_or_else(|| unread(v.kind()))
    }
}

/// The fields of a value: its cells, and in place of some of them the arguments
/// given in another form, each with the position of its field.
pub struct Fields<'a> {
    pub plan: &'a Plan,
    pub cells: &'a [Cell],
    pub given: &'a [(usize, Arg)],
}

/// A handle into a value.
#[derive(Clone, Copy)]
pub enum View<'a> {
    Absent,
    Struct(&'a Fields<'a>),
    Cell(&'a Cell),
    Object(&'a Py<PyAny>),
    Items(&'a Vec<Py<PyAny>>),
    Wide(&'a Vec<i64>),
    Integer(i64),
    Double(f64),
}

/// The items of a `list` or a `tuple`, until Python code runs.
fn items<'a>(x: Object) -> Option<&'a [Object]> {
    // SAFETY: `x` is live, and only Python code changes it.
    unsafe {
        if ffi::PyList_Check(x) != 0 {
            let n = ffi::PyList_GET_SIZE(x) as usize;
            let p = (*x.cast::<ffi::PyListObject>()).ob_item;
            // The items of an empty list are a null pointer.
            Some(if n == 0 {
                &[]
            } else {
                std::slice::from_raw_parts(p, n)
            })
        } else if ffi::PyTuple_Check(x) != 0 {
            let n = ffi::PyTuple_GET_SIZE(x) as usize;
            let p = (*x.cast::<ffi::PyTupleObject>()).ob_item.as_ptr();
            Some(std::slice::from_raw_parts(p, n))
        } else {
            None
        }
    }
}

/// The class of `x`, for a message.
fn class(x: Object) -> String {
    // SAFETY: `x` is a live object. CPython gives the name of a class without a
    // call of Python code, also where the name is of a subclass of `str`.
    unsafe {
        let name = ffi::PyType_GetName(ffi::Py_TYPE(x));
        if name.is_null() {
            ffi::PyErr_Clear();
            return "an object".into();
        }
        let text = match utf8(name) {
            Some("int") => "an `int`".into(),
            Some("bytes") => "`bytes`".into(),
            Some(name) => format!("a `{name}`"),
            None => "an object".into(),
        };
        ffi::Py_DECREF(name);
        text
    }
}

fn is_float(x: Object) -> bool {
    // SAFETY: `x` is a live object.
    unsafe { ffi::PyFloat_Check(x) != 0 }
}

/// An `int` that is no `bool`.
fn is_int(x: Object) -> bool {
    // SAFETY: `x` is a live object.
    unsafe { ffi::PyLong_Check(x) != 0 && ffi::PyBool_Check(x) == 0 }
}

fn logical(x: Object) -> Option<bool> {
    // SAFETY: `x` is a live object, and `True` is a static one.
    unsafe { (ffi::PyBool_Check(x) != 0).then(|| x == ffi::Py_True()) }
}

/// The `int` `x`, the nearest `i64` beyond its range.
fn int(x: Object) -> i64 {
    let mut over: c_int = 0;
    // SAFETY: `x` is a live `int`.
    let i = unsafe { ffi::PyLong_AsLongLongAndOverflow(x, &mut over) };
    match over {
        0 => i,
        o if o < 0 => i64::MIN,
        _ => i64::MAX,
    }
}

fn float(x: Object) -> f64 {
    // SAFETY: `x` is a live `float`.
    unsafe { ffi::PyFloat_AS_DOUBLE(x) }
}

/// The double of the same number as `i`.
fn exact(i: i64) -> Read<f64> {
    let x = i as f64;
    if x as i128 == i128::from(i) {
        Ok(x)
    } else {
        Err(not_exact(&i.to_string()))
    }
}

/// The double of the same number as the `int` `x`.
fn exact_int(x: Object) -> Read<f64> {
    let i = int(x);
    if i != i64::MIN && i != i64::MAX {
        return exact(i);
    }
    // SAFETY: `x` is a live `int`, and the functions of an exact `int` and of a
    // `float` run no Python code.
    unsafe {
        // The number of an object of a subclass, whose methods can differ.
        let i = ffi::PyNumber_Index(x);
        if i.is_null() {
            ffi::PyErr_Clear();
            return Err(not_exact("An `int`"));
        }
        let read = exact_big(i);
        ffi::Py_DECREF(i);
        read
    }
}

/// The double of the same number as `i`, an exact `int` beyond the range of
/// `i64`.
unsafe fn exact_big(i: Object) -> Read<f64> {
    unsafe {
        let nearest = ffi::PyLong_AsDouble(i);
        if ffi::PyErr_Occurred().is_null() {
            let float = ffi::PyFloat_FromDouble(nearest);
            // Python compares a `float` and an `int` exactly.
            let same = !float.is_null() && ffi::PyObject_RichCompareBool(float, i, ffi::Py_EQ) == 1;
            ffi::Py_XDECREF(float);
            if same {
                return Ok(nearest);
            }
        }
        ffi::PyErr_Clear();
        let digits = ffi::PyNumber_ToBase(i, 10);
        if digits.is_null() {
            // Python writes an `int` of 4,300 digits at most by default.
            ffi::PyErr_Clear();
            return Err(not_exact("An `int` of more digits than Python writes"));
        }
        let e = not_exact(utf8(digits).unwrap_or_default());
        ffi::Py_DECREF(digits);
        Err(e)
    }
}

/// The problem of an `int` that a double does not hold.
fn not_exact(digits: &str) -> Form {
    Form::new(
        "not_exact",
        format!("{digits} is a whole number that a double does not hold exactly"),
    )
}

/// The whole number `x` as an integer.
fn from_double(x: f64) -> Read<i64> {
    if x.fract() == 0.0 {
        Ok(x as i64)
    } else {
        Err(not_integer(x))
    }
}

impl<'a> View<'a> {
    pub fn of(a: &'a Arg) -> View<'a> {
        match a {
            Arg::Object(x) => View::Object(x),
            Arg::Items(v) => View::Items(v),
            Arg::Wide(v) => View::Wide(v),
            Arg::Cell(c) => View::Cell(c),
        }
    }

    fn kind(self) -> String {
        match self {
            View::Absent | View::Cell(Cell::Absent | Cell::Null) => "`None`".into(),
            View::Struct(_) => "a struct".into(),
            View::Object(x) => class(x.as_ptr()),
            View::Items(_) => "a `list`".into(),
            View::Wide(_) => "an array of integers".into(),
            View::Cell(Cell::Logical(_)) => "a `bool`".into(),
            View::Cell(Cell::Text(_)) => "a `str`".into(),
            View::Cell(Cell::Integers(_) | Cell::Doubles(_)) => "a vector".into(),
            View::Cell(Cell::Integer(_)) | View::Integer(_) => "an `int`".into(),
            View::Cell(Cell::Double(_)) | View::Double(_) => "a `float`".into(),
        }
    }

    fn mismatch(self, want: &str) -> Form {
        Form::mismatch(want, &self.kind())
    }

    fn len(self) -> Option<usize> {
        match self {
            View::Cell(Cell::Doubles(x)) => Some(x.numbers().len()),
            View::Cell(Cell::Integers(x)) => Some(x.numbers().len()),
            View::Items(v) => Some(v.len()),
            View::Wide(v) => Some(v.len()),
            _ => None,
        }
    }
}

impl<'a> Access<'a> for View<'a> {
    const POSITION_BASE: i64 = 0;

    fn is_absent(self) -> bool {
        match self {
            View::Absent | View::Cell(Cell::Absent) => true,
            // SAFETY: `None` is a static object.
            View::Object(x) => x.as_ptr() == unsafe { ffi::Py_None() },
            _ => false,
        }
    }

    /// A field not given; Python's `None` is a value, the null of an option.
    fn is_omitted(self) -> bool {
        matches!(self, View::Absent | View::Cell(Cell::Absent))
    }

    fn is_null_of(self, _inner: &FieldType) -> bool {
        matches!(self, View::Cell(Cell::Null)) || self.is_absent()
    }

    fn logical(self) -> Read<bool> {
        match self {
            View::Cell(Cell::Logical(b)) => Some(*b),
            View::Object(x) => logical(x.as_ptr()),
            _ => None,
        }
        .ok_or_else(|| self.mismatch("a logical"))
    }

    fn integer(self) -> Read<i64> {
        match self {
            View::Cell(Cell::Integer(i)) => Ok(i64::from(*i)),
            View::Integer(i) => Ok(i),
            View::Double(x) => from_double(x),
            View::Object(x) if is_int(x.as_ptr()) => Ok(int(x.as_ptr())),
            View::Object(x) if is_float(x.as_ptr()) => from_double(float(x.as_ptr())),
            _ => Err(self.mismatch("an integer")),
        }
    }

    fn double(self) -> Read<f64> {
        match self {
            View::Cell(Cell::Double(x)) => Ok(*x),
            View::Double(x) => Ok(x),
            View::Integer(i) => exact(i),
            View::Object(x) if is_float(x.as_ptr()) => Ok(number(float(x.as_ptr()))),
            View::Object(x) if is_int(x.as_ptr()) => exact_int(x.as_ptr()),
            _ => Err(self.mismatch("a number")),
        }
    }

    fn character(self) -> Read<Cow<'a, str>> {
        match self {
            View::Cell(Cell::Text(x)) => Ok(Cow::Borrowed(x.as_str())),
            // SAFETY: `x` is a live object.
            View::Object(x) if unsafe { ffi::PyUnicode_Check(x.as_ptr()) } != 0 => {
                utf8(x.as_ptr()).map(Cow::Borrowed).ok_or_else(|| {
                    Form::new(
                        "not_utf8",
                        "the `str` holds a lone surrogate, a code point that UTF-8 text does not hold",
                    )
                })
            }
            _ => Err(self.mismatch("a string")),
        }
    }

    fn date(self) -> Read<i64> {
        Err(self.mismatch("a date"))
    }
    fn datetime(self) -> Read<i64> {
        Err(self.mismatch("a date-time"))
    }
    fn civil_datetime(self) -> Read<i64> {
        Err(self.mismatch("a civil date-time"))
    }
    fn raw(self) -> Read<()> {
        Err(self.mismatch("bytes"))
    }
    fn bytes(self) -> Read<Cow<'a, [u8]>> {
        Err(self.mismatch("bytes"))
    }
    fn semi_structured(self) -> Read<SemiNode<'a, Self>> {
        Err(self.mismatch("a JSON value"))
    }
    fn host_class(self, _host: &str, _class: &str) -> Read<()> {
        Err(self.mismatch("an object of the host"))
    }

    fn vec(self, _element: &FieldType) -> Read<usize> {
        self.len().ok_or_else(|| self.mismatch("a sequence"))
    }

    fn item(self, i: usize) -> Self {
        match self {
            View::Cell(Cell::Doubles(x)) => x.numbers().get(i).map(|&x| View::Double(x)),
            View::Cell(Cell::Integers(x)) => x.numbers().get(i).map(|&x| View::Integer(x.into())),
            View::Items(v) => v.get(i).map(View::Object),
            View::Wide(v) => v.get(i).map(|&x| View::Integer(x)),
            _ => None,
        }
        .unwrap_or(View::Absent)
    }

    fn f64_slice(self) -> Option<&'a [f64]> {
        match self {
            View::Cell(Cell::Doubles(x)) => Some(x.numbers()),
            _ => None,
        }
    }

    fn i32_slice(self) -> Option<&'a [i32]> {
        match self {
            View::Cell(Cell::Integers(x)) => Some(x.numbers()),
            _ => None,
        }
    }

    fn storage(self) -> Option<Storage> {
        let of = |x: &Py<PyAny>| {
            if is_float(x.as_ptr()) {
                Some(Storage::Doubles)
            } else if is_int(x.as_ptr()) {
                Some(Storage::Integers)
            } else {
                None
            }
        };
        match self {
            View::Double(_) | View::Cell(Cell::Double(_) | Cell::Doubles(_)) => {
                Some(Storage::Doubles)
            }
            View::Integer(_) | View::Wide(_) | View::Cell(Cell::Integer(_) | Cell::Integers(_)) => {
                Some(Storage::Integers)
            }
            View::Object(x) => of(x),
            View::Items(v) => {
                let first = of(v.first()?)?;
                v.iter().all(|x| of(x) == Some(first)).then_some(first)
            }
            _ => None,
        }
    }

    fn map(self, _value: &FieldType, _ordered: bool) -> Read<usize> {
        Err(self.mismatch("a dictionary"))
    }
    fn each_entry(self, _f: impl FnMut(usize, Read<(Cow<'a, str>, Self)>)) {}
    fn factor(self, _declared: Option<&[Box<str>]>, _ordered: bool) -> Read<Factor<'a, Self>> {
        Err(self.mismatch("a factor"))
    }
    fn dense(self, _element: &FieldType) -> Read<Dense<Self>> {
        Err(self.mismatch("an array"))
    }
    fn sparse(self, _element: &FieldType) -> Read<Sparse<Self>> {
        Err(self.mismatch("a sparse matrix"))
    }
    fn table<C: Column>(self, _columns: &[C], _open: bool) -> Read<Table<'a, Self>> {
        Err(self.mismatch("a table"))
    }
    fn column_kind(self, _name: &str, _cells: Self) -> Read<ColumnKind> {
        Err(self.mismatch("a column"))
    }
    fn row(self, _i: usize) -> Self {
        View::Absent
    }

    fn record(self, _name: &QualifiedName) -> Read<()> {
        match self {
            View::Struct(_) => Ok(()),
            _ => Err(self.mismatch("a struct")),
        }
    }

    fn member(self, name: &str) -> Self {
        let View::Struct(f) = self else {
            return View::Absent;
        };
        let index = f.plan.fields.iter().position(|f| f.name.as_str() == name);
        index.map_or(View::Absent, |i| self.member_at(i, name))
    }

    fn member_at(self, index: usize, _name: &str) -> Self {
        let View::Struct(f) = self else {
            return View::Absent;
        };
        match f.given.iter().find(|(i, _)| *i == index) {
            Some((_, a)) => View::of(a),
            None => f.cells.get(index).map_or(View::Absent, View::Cell),
        }
    }

    fn members(self) -> Vec<Cow<'a, str>> {
        let View::Struct(f) = self else {
            return Vec::new();
        };
        let names = f.plan.fields.iter().map(|f| f.name.as_str());
        names.map(Cow::Borrowed).collect()
    }

    fn variant(self, _name: &QualifiedName, _def: &EnumDef) -> Read<Cow<'a, str>> {
        Err(self.mismatch("an enum value"))
    }

    fn implementor(
        self,
        _trait: &QualifiedName,
        _lookup: &dyn TypeLookup,
    ) -> Result<(QualifiedName, Option<String>), Unnamed> {
        Err(Unnamed::NotValue(self.kind()))
    }

    fn value_type_name(self) -> Result<(QualifiedName, Option<String>), Unnamed> {
        Err(Unnamed::NotValue(self.kind()))
    }

    #[allow(clippy::only_used_in_recursion)]
    fn to_value(self, ft: &FieldType, lookup: &dyn TypeLookup) -> Value {
        if self.is_null_of(ft) {
            return Value::Null;
        }
        if let View::Struct(f) = self {
            let fields = f.plan.fields.iter().enumerate();
            return Value::Object(
                fields
                    .map(|(i, f)| {
                        let x = self.member_at(i, f.name.as_str());
                        (f.name.to_string(), x.to_value(&f.ty, lookup))
                    })
                    .collect::<Map<_, _>>(),
            );
        }
        if let Some(n) = self.len() {
            return (0..n).map(|i| self.item(i).to_value(ft, lookup)).collect();
        }
        if let Ok(b) = self.logical() {
            return b.into();
        }
        if let Ok(s) = self.character() {
            return s.into();
        }
        match (self.storage(), self.integer(), self.double()) {
            (Some(Storage::Integers), Ok(i), _) => i.into(),
            (_, _, Ok(x)) => x.into(),
            _ => Value::Null,
        }
    }
}
