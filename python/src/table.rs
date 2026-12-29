//! A table that the core holds in its own memory, and a column of it, as
//! Python's objects: [`Table`], which `Declarations.table()` makes, and
//! [`Column`], Python's `Vec`, an immutable sequence that shares the cells of its
//! table.
//!
//! The names and the methods are those of the probe, without a public
//! interface.

use std::ffi::{CStr, c_int, c_void};
use std::hash::{DefaultHasher, Hasher};
use std::ops::Range;
use std::ptr::null_mut;
use std::sync::Arc;

use pyo3::IntoPyObjectExt;
use pyo3::exceptions::PyTypeError;
use pyo3::ffi;
use pyo3::prelude::*;
use pyo3::pyclass::CompareOp;
use pyo3::type_object::PyTypeInfo;
use pyo3::types::{
    PyDict, PyFloat, PyInt, PyList, PyMemoryView, PySlice, PyTuple, PyType, PyTzInfo,
};
use rtemis_r8::diagnostic::messages::class_statement::{VecEquality, VecOperator};
use rtemis_r8::diagnostic::python_text::{MISSING, items_shown, vec_text};
use rtemis_r8::diagnostic::tables::{IndexRefusal, Part};
use rtemis_r8::diagnostic::{Object, Received};
use rtemis_r8::index::IndexFault;
use rtemis_r8::problem::PythonSyntax;
use rtemis_r8::table::owned::{self, ArrayCells, OwnedColumn};
use rtemis_r8::value::{Cell, OwnedList, equal_cells, hash_cells, hash_column};

use crate::missing::missing;
use crate::objects::{date, datetime, instant};
use crate::value::{object, raised, shown};
use crate::{Declarations, buffer_refusal, index_refusal, refused};

/// Python's call that reads a column as a list, which the refusal of its buffer
/// names.
const AS_LIST: &str = "list(column)";

/// A table of a declared type in the memory of the core, with the declarations that
/// hold its type. Its methods are the operations of [`crate::operations`].
#[pyclass(frozen, module = "rtemis.r8._core")]
pub struct Table {
    /// The table.
    pub cells: owned::Table,
    /// The declarations that hold its type.
    pub declarations: Py<Declarations>,
}

/// The items of a `Vec`: the cells of a column, or a range of the items of a vector
/// of vectors or of values.
pub enum Items {
    Column(OwnedColumn),
    List(Arc<OwnedList>, Range<usize>),
}

impl Items {
    fn len(&self) -> usize {
        match self {
            Items::Column(x) => x.len(),
            Items::List(_, at) => at.len(),
        }
    }

    /// The items `at`, which share the cells.
    fn slice(&self, at: Range<usize>) -> Items {
        match self {
            Items::Column(x) => Items::Column(x.slice(at)),
            Items::List(x, of) => Items::List(x.clone(), of.start + at.start..of.start + at.end),
        }
    }

    /// The items at the positions `at`, copied.
    fn taken(&self, at: &[u32]) -> Result<Items, owned::Error> {
        Ok(match self {
            Items::Column(x) => Items::Column(x.take(at)?),
            Items::List(x, of) => {
                let item = |&i: &u32| x.items()[of.start + i as usize].clone();
                let items = OwnedList::new(at.iter().map(item).collect());
                let n = at.len();
                Items::List(Arc::new(items.expect("items")), 0..n)
            }
        })
    }

    /// Whether both hold equal items ([`equal_cells()`]).
    fn is_equal(&self, other: &Items) -> bool {
        match (self, other) {
            (Items::Column(x), Items::Column(y)) => x.equal_but_reasons(y),
            (Items::List(x, a), Items::List(y, b)) => {
                equal_cells(&x.items()[a.clone()], &y.items()[b.clone()])
            }
            _ => false,
        }
    }

    /// Whether an array of numbers can hold the items.
    fn are_numbers(&self) -> bool {
        matches!(
            self,
            Items::Column(OwnedColumn::Integer(_) | OwnedColumn::Double(_))
        )
    }

    /// The cells as an array, or why no array holds them.
    fn array(&self) -> PyResult<ArrayCells<'_>> {
        match self {
            Items::Column(x) => x.array(AS_LIST),
            Items::List(..) => Err(OwnedList::array_refusal(AS_LIST)),
        }
        .map_err(buffer_refusal)
    }

    /// The items as the cell of a field, which shares them.
    pub fn cell(&self) -> Option<Cell> {
        match self {
            Items::Column(x) => Cell::column(x.clone()).ok(),
            Items::List(x, at) if at.len() == x.items().len() => Some(Cell::List(x.clone())),
            Items::List(x, at) => {
                let items = OwnedList::new(x.items()[at.clone()].to_vec()).ok()?;
                Some(Cell::List(Arc::new(items)))
            }
        }
    }
}

/// The items of a column or of a vector field: an immutable sequence. A slice shares the cells. `numpy` and the other readers of a
/// buffer read logicals, integers, and doubles without a copy, where none is missing but
/// as a `NaN`, which reads as `r8.missing` here and as `nan` in the array. An
/// array of integers holds 32 bits a number, so that a product beyond 2,147,483,647 wraps.
///
/// It has no arithmetic: `np.asarray(x) * 2` computes with an array.
#[pyclass(frozen, name = "Vec", module = "rtemis.r8")]
pub struct Column {
    pub items: Items,
    /// Whether a missing item reads `None`, as in the probe's table, and not
    /// `r8.missing`.
    pub none: bool,
}

impl Column {
    /// The `Vec` of the vector of a field.
    pub fn of_field(items: Items) -> Column {
        Column { items, none: false }
    }

    /// The items `items` of this one.
    fn part(&self, items: Items) -> Column {
        Column {
            items,
            none: self.none,
        }
    }

    /// The item at `i`, `None` for a missing one.
    fn item<'py>(&self, py: Python<'py>, i: usize) -> PyResult<Option<Bound<'py, PyAny>>> {
        match &self.items {
            Items::Column(x) => cell(py, x, i),
            Items::List(x, at) => match &x.items()[at.start + i] {
                Cell::Missing => Ok(None),
                Cell::Double(x) if x.is_nan() => Ok(None),
                x => object(py, x).map(Some),
            },
        }
    }

    /// The text of the item at `i`.
    fn text(&self, py: Python<'_>, i: usize) -> PyResult<String> {
        if let Items::List(x, at) = &self.items {
            return shown(py, &x.items()[at.start + i]);
        }
        Ok(match self.item(py, i)? {
            Some(x) => x.repr()?.to_string(),
            None if self.none => "None".to_string(),
            None => MISSING.to_string(),
        })
    }

    fn operator_refusal(&self, py: Python<'_>, operator: &str, right: bool) -> PyErr {
        let m = VecOperator {
            operator: operator.to_string(),
            right,
            numbers: self.items.are_numbers(),
        };
        raised::<PyTypeError>(py, &m)
    }

    /// Refuses the arithmetic of a `Vec` with `other`, on its right where `right`.
    fn no_operator(&self, other: &Bound<'_, PyAny>, operator: &str, right: bool) -> PyResult<()> {
        Err(self.operator_refusal(other.py(), operator, right))
    }
}

#[pymethods]
impl Column {
    /// `r8.Vec[float]`, the annotation of a field whose items are of the class `item`.
    #[classmethod]
    fn __class_getitem__<'py>(
        cls: &Bound<'py, PyType>,
        item: &Bound<'py, PyAny>,
    ) -> PyResult<Bound<'py, PyAny>> {
        let alias = cls.py().import("types")?.getattr("GenericAlias")?;
        alias.call1((cls, item))
    }

    fn __len__(&self) -> usize {
        self.items.len()
    }

    /// `Vec([1.0, 2.0])`. A longer one shows its first items and the count of the
    /// others, in a text that is no code.
    fn __repr__(&self, py: Python<'_>) -> PyResult<String> {
        let n = self.items.len();
        let text = |i| self.text(py, i);
        let items: Vec<String> = (0..items_shown(n)).map(text).collect::<PyResult<_>>()?;
        Ok(vec_text(&items, n))
    }

    /// The items in order, by Python's iterator over the positions of a sequence.
    fn __iter__<'py>(slf: &Bound<'py, Self>) -> PyResult<Bound<'py, PyAny>> {
        // SAFETY: `slf` is a live sequence, and the function gives a new reference.
        unsafe { Bound::from_owned_ptr_or_err(slf.py(), ffi::PySeqIter_New(slf.as_ptr())) }
    }

    /// The item at a position from 0, a negative one from the end, or the slice
    /// of a range of positions, which shares the cells. A slice of another step than 1
    /// copies them. An index of another class is refused, as
    /// a list refuses it.
    fn __getitem__<'py>(
        &self,
        py: Python<'py>,
        index: &Bound<'py, PyAny>,
    ) -> PyResult<Bound<'py, PyAny>> {
        let items = match position(index, self.items.len())? {
            At::Range(at) => self.items.slice(at),
            At::Steps(at) => self.items.taken(&at).map_err(|e| refused(py, &e))?,
            At::Item(i) => {
                return match self.item(py, i)? {
                    Some(x) => Ok(x),
                    None if self.none => Ok(py.None().into_bound(py)),
                    None => missing(py),
                };
            }
        };
        self.part(items).into_bound_py_any(py)
    }

    /// Whether another `Vec` holds equal items of the same type. A list, a tuple, an
    /// array, and a number are refused, since each could ask for one answer or for one
    /// answer an item; an object of another class is unequal. A `Vec` has no order.
    fn __richcmp__(&self, other: &Bound<'_, PyAny>, op: CompareOp) -> PyResult<Py<PyAny>> {
        let py = other.py();
        let is_equal = match op {
            CompareOp::Eq => true,
            CompareOp::Ne => false,
            CompareOp::Lt => return Err(self.operator_refusal(py, "<", false)),
            CompareOp::Le => return Err(self.operator_refusal(py, "<=", false)),
            CompareOp::Gt => return Err(self.operator_refusal(py, ">", false)),
            CompareOp::Ge => return Err(self.operator_refusal(py, ">=", false)),
        };
        if let Ok(x) = other.cast::<Column>() {
            return (self.items.is_equal(&x.get().items) == is_equal).into_py_any(py);
        }
        let list = other.is_instance_of::<PyList>() || other.is_instance_of::<PyTuple>();
        let number = other.is_instance_of::<PyInt>() || other.is_instance_of::<PyFloat>();
        if !(list || number || other.hasattr("__array_interface__")?) {
            return Ok(py.NotImplemented());
        }
        let class = match (other.is_instance_of::<PyTuple>(), list) {
            (true, _) => "tuple".to_string(),
            (_, true) => "list".to_string(),
            _ => other.get_type().name()?.to_string(),
        };
        Err(raised::<PyTypeError>(
            py,
            &VecEquality {
                class,
                array: !list,
            },
        ))
    }

    /// A hash that equal vectors share, in one process.
    fn __hash__(&self) -> u64 {
        let mut h = DefaultHasher::new();
        match &self.items {
            Items::Column(x) => hash_column(x, &mut h),
            Items::List(x, at) => hash_cells(&x.items()[at.clone()], &mut h),
        }
        h.finish()
    }

    /// The position of the first item equal to `value` from `start` to `stop`.
    #[pyo3(signature = (value, start = 0, stop = isize::MAX))]
    fn index<'py>(
        slf: &Bound<'py, Self>,
        value: &Bound<'py, PyAny>,
        start: isize,
        stop: isize,
    ) -> PyResult<Bound<'py, PyAny>> {
        in_tuple(slf.as_any(), "index", (value, start, stop))
    }

    /// The number of items equal to `value`.
    fn count<'py>(
        slf: &Bound<'py, Self>,
        value: &Bound<'py, PyAny>,
    ) -> PyResult<Bound<'py, PyAny>> {
        in_tuple(slf.as_any(), "count", (value,))
    }

    /// The array of the values that `f`, a text of r8, gives for the items, of the same
    /// length: `x.map(".x * 2")`, `x.map("sqrt")`, or `x.map(t"(.x - {mean}) / {sd}")`.
    /// `[f(v) for v in x]` calls a function of Python. `verbosity=0` silences the messages.
    #[pyo3(signature = (f, *, verbosity = None))]
    fn map(&self, f: &Bound<'_, PyAny>, verbosity: Option<&Bound<'_, PyAny>>) -> PyResult<Column> {
        crate::verbs::map_items(self, f, verbosity)
    }

    /// The vector itself, which never changes.
    fn __copy__(slf: Py<Self>) -> Py<Self> {
        slf
    }

    /// The vector itself, whose items never change.
    fn __deepcopy__(slf: Py<Self>, memo: &Bound<'_, PyAny>) -> Py<Self> {
        let _ = memo;
        slf
    }

    /// Gives the operators of `numpy` between an array and a `Vec` to the `Vec`, which
    /// refuses them.
    #[classattr]
    fn __array_priority__() -> f64 {
        1000.0
    }

    fn __add__(&self, other: &Bound<'_, PyAny>) -> PyResult<()> {
        self.no_operator(other, "+", false)
    }
    fn __radd__(&self, other: &Bound<'_, PyAny>) -> PyResult<()> {
        self.no_operator(other, "+", true)
    }
    fn __sub__(&self, other: &Bound<'_, PyAny>) -> PyResult<()> {
        self.no_operator(other, "-", false)
    }
    fn __rsub__(&self, other: &Bound<'_, PyAny>) -> PyResult<()> {
        self.no_operator(other, "-", true)
    }
    fn __mul__(&self, other: &Bound<'_, PyAny>) -> PyResult<()> {
        self.no_operator(other, "*", false)
    }
    fn __rmul__(&self, other: &Bound<'_, PyAny>) -> PyResult<()> {
        self.no_operator(other, "*", true)
    }
    fn __truediv__(&self, other: &Bound<'_, PyAny>) -> PyResult<()> {
        self.no_operator(other, "/", false)
    }
    fn __rtruediv__(&self, other: &Bound<'_, PyAny>) -> PyResult<()> {
        self.no_operator(other, "/", true)
    }
    fn __floordiv__(&self, other: &Bound<'_, PyAny>) -> PyResult<()> {
        self.no_operator(other, "//", false)
    }
    fn __rfloordiv__(&self, other: &Bound<'_, PyAny>) -> PyResult<()> {
        self.no_operator(other, "//", true)
    }
    fn __mod__(&self, other: &Bound<'_, PyAny>) -> PyResult<()> {
        self.no_operator(other, "%", false)
    }
    fn __rmod__(&self, other: &Bound<'_, PyAny>) -> PyResult<()> {
        self.no_operator(other, "%", true)
    }
    fn __matmul__(&self, other: &Bound<'_, PyAny>) -> PyResult<()> {
        self.no_operator(other, "@", false)
    }
    fn __rmatmul__(&self, other: &Bound<'_, PyAny>) -> PyResult<()> {
        self.no_operator(other, "@", true)
    }
    fn __pow__(
        &self,
        other: &Bound<'_, PyAny>,
        _modulo: Option<&Bound<'_, PyAny>>,
    ) -> PyResult<()> {
        self.no_operator(other, "**", false)
    }
    fn __rpow__(
        &self,
        other: &Bound<'_, PyAny>,
        _modulo: Option<&Bound<'_, PyAny>>,
    ) -> PyResult<()> {
        self.no_operator(other, "**", true)
    }

    /// The items from the last to the first.
    fn __reversed__<'py>(&self, py: Python<'py>) -> PyResult<Bound<'py, PyAny>> {
        let at: Vec<u32> = (0..self.items.len() as u32).rev().collect();
        let items = self.items.taken(&at).map_err(|e| refused(py, &e))?;
        self.part(items)
            .into_bound_py_any(py)?
            .call_method0("__iter__")
    }

    /// The array of `numpy` of the cells, over their buffer. `numpy` asks for it
    /// where the buffer is refused, before it reads a sequence item by item, so
    /// the refusal of the buffer is raised here: an array of objects is another
    /// form of the column.
    #[pyo3(signature = (dtype = None, copy = None))]
    fn __array__<'py>(
        slf: &Bound<'py, Self>,
        dtype: Option<Bound<'py, PyAny>>,
        copy: Option<bool>,
    ) -> PyResult<Bound<'py, PyAny>> {
        slf.get().items.array()?;
        let (py, view) = (slf.py(), PyMemoryView::from(slf)?);
        let options = PyDict::new(py);
        options.set_item("dtype", dtype)?;
        options.set_item("copy", copy)?;
        py.import("numpy")?
            .call_method("array", (view,), Some(&options))
    }

    /// The buffer of the cells ([`OwnedColumn::array()`]), read-only: `float64`,
    /// `int32`, or `bool`. A logical is held in four bytes, of which the buffer
    /// names the one that holds 0 or 1, by its stride.
    ///
    /// # Safety
    ///
    /// CPython calls it with a `view` to fill.
    unsafe fn __getbuffer__(
        slf: Bound<'_, Self>,
        view: *mut ffi::Py_buffer,
        flags: c_int,
    ) -> PyResult<()> {
        let cells = slf.get().items.array()?;
        let (start, n, format, size, stride): (*const u8, usize, &CStr, usize, usize) = match cells
        {
            ArrayCells::Logical(x) => {
                let low = if cfg!(target_endian = "big") { 3 } else { 0 };
                (
                    x.as_ptr().cast::<u8>().wrapping_add(low),
                    x.len(),
                    c"?",
                    1,
                    4,
                )
            }
            ArrayCells::Integer(x) => (x.as_ptr().cast(), x.len(), c"i", 4, 4),
            ArrayCells::Double(x) => (x.as_ptr().cast(), x.len(), c"d", 8, 8),
        };
        let has = |flag: c_int| flags & flag == flag;
        let contiguous = [
            ffi::PyBUF_C_CONTIGUOUS,
            ffi::PyBUF_F_CONTIGUOUS,
            ffi::PyBUF_ANY_CONTIGUOUS,
        ];
        if stride != size && (!has(ffi::PyBUF_STRIDES) || contiguous.into_iter().any(has)) {
            // A reader of bytes side by side, which the logicals are not.
            return Err(buffer_refusal(String::new()));
        }
        // SAFETY: `view` is the one to fill, and the cells live as long as `slf`,
        // to which the view holds a reference and which no code writes. A failure
        // sets Python's exception: a request to write is refused here.
        let filled = unsafe {
            let bytes = (n * size) as ffi::Py_ssize_t;
            let start = start.cast_mut().cast::<c_void>();
            ffi::PyBuffer_FillInfo(view, slf.as_ptr(), start, bytes, 1, flags)
        };
        if filled != 0 {
            return Err(PyErr::fetch(slf.py()));
        }
        let sizes = Box::new([n as ffi::Py_ssize_t, stride as ffi::Py_ssize_t]);
        let sizes = Box::into_raw(sizes).cast::<ffi::Py_ssize_t>();
        // SAFETY: the view is filled, and `__releasebuffer__()` frees `sizes`, an
        // extent and a stride.
        unsafe {
            (*view).internal = sizes.cast();
            (*view).itemsize = size as ffi::Py_ssize_t;
            if has(ffi::PyBUF_FORMAT) {
                (*view).format = format.as_ptr().cast_mut();
            }
            if has(ffi::PyBUF_ND) {
                (*view).shape = sizes;
            }
            if has(ffi::PyBUF_STRIDES) {
                (*view).strides = sizes.add(1);
            }
        }
        Ok(())
    }

    /// # Safety
    ///
    /// CPython calls it once for each view that `__getbuffer__()` filled.
    unsafe fn __releasebuffer__(&self, view: *mut ffi::Py_buffer) {
        // SAFETY: `internal` is the box of `__getbuffer__()`.
        unsafe {
            let sizes = (*view).internal.cast::<[ffi::Py_ssize_t; 2]>();
            (*view).internal = null_mut();
            drop(Box::from_raw(sizes));
        }
    }
}

/// What an index of a sequence states.
pub enum At {
    /// One item, by its position from 0.
    Item(usize),
    /// A slice of step 1.
    Range(Range<usize>),
    /// The positions of a slice of another step.
    Steps(Vec<u32>),
}

/// `(index, count) -> positions`: what `index` states of a sequence of `n` items: a
/// position from 0, or from the end where it is negative, or a slice. A position beyond
/// the items raises `IndexError`, and an index of another class is refused as a list
/// refuses it.
pub fn position(index: &Bound<'_, PyAny>, n: usize) -> PyResult<At> {
    if let Ok(s) = index.cast::<PySlice>() {
        let s = s.indices(isize::try_from(n)?)?;
        if s.step != 1 {
            let at = (0..s.slicelength).map(|k| (s.start + k as isize * s.step) as u32);
            return Ok(At::Steps(at.collect()));
        }
        // The bounds of a slice of step 1 are not negative.
        let start = s.start.unsigned_abs();
        return Ok(At::Range(start..start + s.slicelength));
    }
    let i: isize = index.extract()?;
    let from_start = if i < 0 {
        i.checked_add_unsigned(n)
    } else {
        Some(i)
    };
    if let Some(i) = from_start.and_then(|i| usize::try_from(i).ok())
        && i < n
    {
        return Ok(At::Item(i));
    }
    let refused = IndexRefusal {
        argument: "index".to_string(),
        part: Part::Item,
        count: n as u64,
        fault: IndexFault::OutOfRange {
            value: i as f64,
            at: 0,
        },
        index: Received::elements(Object::Number, 1),
        names: Vec::new(),
        one: false,
    };
    Err(index_refusal(&refused.record(&PythonSyntax)))
}

/// The method `name` of a tuple of the items of `x`, called with `arguments`.
pub fn in_tuple<'py>(
    x: &Bound<'py, PyAny>,
    name: &str,
    arguments: impl pyo3::call::PyCallArgs<'py>,
) -> PyResult<Bound<'py, PyAny>> {
    let items = PyTuple::type_object(x.py()).call1((x,))?;
    items.call_method1(name, arguments)
}

/// The Python object of the cell `i` of `column`, `None` for a missing one, a `NaN`
/// included, in the forms that [`crate::capture`] reads; the cell of a factor is its level.
fn cell<'py>(
    py: Python<'py>,
    column: &OwnedColumn,
    i: usize,
) -> PyResult<Option<Bound<'py, PyAny>>> {
    let whole = |x: i32| (x != i32::MIN).then_some(x);
    let micros = |x: i64| (x != i64::MIN).then_some(x);
    let object = match column {
        OwnedColumn::Logical(x) => whole(x.cells()[i]).map(|x| (x != 0).into_bound_py_any(py)),
        OwnedColumn::Integer(x) => whole(x[i]).map(|x| x.into_bound_py_any(py)),
        OwnedColumn::Double(x) => (!x[i].is_nan()).then(|| x[i].into_bound_py_any(py)),
        OwnedColumn::Character(x) => x.get(i).map(|x| x.into_bound_py_any(py)),
        OwnedColumn::Date(x) => whole(x[i]).map(|x| date(py, i64::from(x))),
        OwnedColumn::DateTime(x) => micros(x.cells()[i]).map(|m| {
            let zone = x.zone().map(|z| PyTzInfo::timezone(py, z)).transpose()?;
            instant(py, m, zone.as_ref())
        }),
        OwnedColumn::CivilDatetime(x) => {
            micros(x[i]).map(|m| Ok(datetime(py, m, false)?.into_any()))
        }
        // A code of a factor is the place of its level, from 1.
        OwnedColumn::Factor(x) => whole(x.codes()[i]).map(|c| {
            let level: &str = &x.levels()[c as usize - 1];
            level.into_bound_py_any(py)
        }),
        _ => unreachable!(),
    };
    object.transpose()
}
