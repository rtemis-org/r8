//! A table that the core holds in its own memory, and a column of it, as
//! Python's objects: [`Table`], which `Declarations.table()` makes, and
//! [`Column`], Python's `Vec`, an immutable sequence that shares the cells of its
//! table.
//!
//! The names and the methods are those of the probe, without a public
//! interface.

use std::ffi::{CStr, c_int, c_void};
use std::ptr::null_mut;

use pyo3::IntoPyObjectExt;
use pyo3::ffi;
use pyo3::prelude::*;
use pyo3::types::{PyDict, PyMemoryView, PySlice, PyTzInfo};
use rtemis_r8::access::is_na_real;
use rtemis_r8::diagnostic::tables::{IndexRefusal, Part};
use rtemis_r8::diagnostic::{Object, Received};
use rtemis_r8::index::IndexFault;
use rtemis_r8::problem::Neutral;
use rtemis_r8::table::owned::{ArrayCells, OwnedColumn, OwnedTable};

use crate::objects::{date, datetime, instant};
use crate::{buffer_refusal, index_refusal, recorded, step_refusal};

/// Python's call that reads a column as a list, which the refusal of its buffer
/// names.
const AS_LIST: &str = "list(column)";

/// A table of a declared type in the memory of the core.
#[pyclass(frozen, module = "rtemis.r8._core")]
pub struct Table(pub OwnedTable);

#[pymethods]
impl Table {
    /// The qualified name of its type.
    #[getter]
    fn r#type(&self) -> Option<String> {
        self.0.type_name().map(ToString::to_string)
    }

    /// The number of rows.
    #[getter]
    fn rows(&self) -> usize {
        self.0.rows()
    }

    /// The names of the columns, the declared ones first.
    #[getter]
    fn names(&self) -> Vec<&str> {
        self.0.names().iter().collect()
    }

    /// The column `name`, which shares the cells of the table. Raises `R8Error`
    /// (`unknown_column`) for a name of no column.
    fn column(&self, py: Python<'_>, name: &str) -> PyResult<Column> {
        let names = self.0.names();
        if let Some(i) = names.find(name).first() {
            return Ok(Column(self.0.columns()[i].clone()));
        }
        let fault = IndexFault::Unknown {
            name: name.to_string(),
            at: 0,
        };
        let refused = IndexRefusal {
            argument: "name".to_string(),
            part: Part::Column,
            count: names.len() as u64,
            fault,
            index: Received::element(Object::Text, name, 0),
            names: names.iter().map(str::to_string).collect(),
            one: true,
        };
        Err(recorded(py, &refused.record(&Neutral)))
    }
}

/// The cells of a column: an immutable sequence, whose missing items read
/// `None`. A slice shares the cells. `numpy` and the other readers of a buffer
/// read logicals, integers, and doubles without a copy, where none is missing.
#[pyclass(frozen, name = "Vec", module = "rtemis.r8._core")]
pub struct Column(OwnedColumn);

#[pymethods]
impl Column {
    fn __len__(&self) -> usize {
        self.0.len()
    }

    /// The items in order, by Python's iterator over the positions of a sequence.
    fn __iter__<'py>(slf: &Bound<'py, Self>) -> PyResult<Bound<'py, PyAny>> {
        // SAFETY: `slf` is a live sequence, and the function gives a new reference.
        unsafe { Bound::from_owned_ptr_or_err(slf.py(), ffi::PySeqIter_New(slf.as_ptr())) }
    }

    /// The item at a position from 0, a negative one from the end, or the slice
    /// of a range of positions. A slice of another step than 1 shares no range of
    /// the cells and is not implemented; an index of another class is refused, as
    /// a list refuses it.
    fn __getitem__<'py>(
        &self,
        py: Python<'py>,
        index: &Bound<'py, PyAny>,
    ) -> PyResult<Bound<'py, PyAny>> {
        let n = self.0.len();
        if let Ok(s) = index.cast::<PySlice>() {
            let s = s.indices(isize::try_from(n)?)?;
            if s.step != 1 {
                return Err(step_refusal());
            }
            // The bounds of a slice of step 1 are not negative.
            let start = s.start.unsigned_abs();
            return Column(self.0.slice(start..start + s.slicelength)).into_bound_py_any(py);
        }
        let i: isize = index.extract()?;
        let from_start = if i < 0 {
            i.checked_add_unsigned(n)
        } else {
            Some(i)
        };
        match from_start.and_then(|i| usize::try_from(i).ok()) {
            Some(i) if i < n => cell(py, &self.0, i),
            _ => {
                let fault = IndexFault::OutOfRange {
                    value: i as f64,
                    at: 0,
                };
                let refused = IndexRefusal {
                    argument: "index".to_string(),
                    part: Part::Row,
                    count: n as u64,
                    fault,
                    index: Received::element(Object::Number, i.to_string(), 0),
                    names: Vec::new(),
                    one: false,
                };
                Err(index_refusal(&refused.record(&Neutral)))
            }
        }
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
        slf.get().0.array(AS_LIST).map_err(buffer_refusal)?;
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
        let cells = slf.get().0.array(AS_LIST).map_err(buffer_refusal)?;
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

/// The Python object of the cell `i` of `column`, `None` for a missing one, in the
/// forms that [`crate::capture`] reads; the cell of a factor is its level.
fn cell<'py>(py: Python<'py>, column: &OwnedColumn, i: usize) -> PyResult<Bound<'py, PyAny>> {
    let whole = |x: i32| (x != i32::MIN).then_some(x);
    let micros = |x: i64| (x != i64::MIN).then_some(x);
    let object = match column {
        OwnedColumn::Logical(x) => whole(x.cells()[i]).map(|x| (x != 0).into_bound_py_any(py)),
        OwnedColumn::Integer(x) => whole(x[i]).map(|x| x.into_bound_py_any(py)),
        OwnedColumn::Double(x) => (!is_na_real(x[i])).then(|| x[i].into_bound_py_any(py)),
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
    object.unwrap_or_else(|| Ok(py.None().into_bound(py)))
}
