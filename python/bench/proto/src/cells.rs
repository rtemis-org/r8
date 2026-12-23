//! The cells of a value, which Python cannot change. A number is held as such,
//! a string as a `str`, and a vector as one allocation of an object header, a
//! count, and the numbers: both the storage of the field and the object that a
//! read of it gives, a sequence that exports its numbers as a read-only buffer.

use std::ffi::{CStr, c_int, c_uint, c_void};
use std::marker::PhantomData;
use std::ptr::null_mut;

use pyo3::exceptions::PyMemoryError;
use pyo3::ffi;
use pyo3::prelude::*;
use pyo3::sync::PyOnceLock;
use pyo3::types::PyString;

use crate::Object;

const HEAD: usize = size_of::<ffi::PyVarObject>();

/// A field of a value. A zeroed cell is `Absent`, a field not given, so that an
/// object that CPython allocated holds valid cells. `Null` is the missing value of
/// an option, which differs from a field not given where the option has a default. No cell holds the bits that the core reads as a
/// missing item: `i32::MIN`, and a `NaN` other than [`f64::NAN`].
#[derive(Clone)]
#[repr(C, u8)]
pub enum Cell {
    Absent,
    Null,
    Logical(bool),
    Integer(i32),
    Double(f64),
    Text(Text),
    Integers(Vector<i32>),
    Doubles(Vector<f64>),
}

/// A reference that a cell owns, to an object that does not change.
#[repr(transparent)]
struct Owned(Object);

impl Clone for Owned {
    fn clone(&self) -> Self {
        // SAFETY: the cell keeps its object alive, and a cell is copied and
        // dropped with the GIL held.
        unsafe { ffi::Py_INCREF(self.0) };
        Owned(self.0)
    }
}

impl Drop for Owned {
    fn drop(&mut self) {
        // SAFETY: as for `clone()`.
        unsafe { ffi::Py_DECREF(self.0) }
    }
}

/// An exact `str` that has UTF-8 text.
#[derive(Clone)]
#[repr(transparent)]
pub struct Text(Owned);

impl Text {
    /// The text of `x`: `x` itself where its class is `str`, and a copy of an
    /// object of a subclass, which can have attributes. `None` for a `str` that
    /// holds a lone surrogate.
    pub fn of(x: &Bound<'_, PyString>) -> Option<Text> {
        let text = utf8(x.as_ptr())?;
        let exact = if x.is_exact_instance_of::<PyString>() {
            x.clone()
        } else {
            PyString::new(x.py(), text)
        };
        Some(Text(Owned(exact.into_ptr())))
    }

    pub fn as_str(&self) -> &str {
        // `of()` has read the text.
        utf8(self.0.0).unwrap_or_default()
    }

    /// A new reference to the object.
    pub fn object(&self) -> Object {
        new_reference(&self.0)
    }
}

/// The UTF-8 text of the live `str` `x`, which keeps it for as long as it lives;
/// `None` where it holds a lone surrogate. Runs no Python code.
pub fn utf8<'a>(x: Object) -> Option<&'a str> {
    // SAFETY: as stated above; CPython writes valid UTF-8.
    unsafe {
        let mut n = 0;
        let p = ffi::PyUnicode_AsUTF8AndSize(x, &mut n);
        if p.is_null() {
            ffi::PyErr_Clear();
            return None;
        }
        let bytes = std::slice::from_raw_parts(p.cast(), n as usize);
        Some(std::str::from_utf8_unchecked(bytes))
    }
}

fn new_reference(x: &Owned) -> Object {
    let copy = x.clone();
    let object = copy.0;
    std::mem::forget(copy);
    object
}

/// A number of a vector.
pub trait Number: Copy + 'static {
    const NAME: &'static CStr;
    /// The format of the buffer protocol.
    const FORMAT: &'static CStr;

    /// The class of the vectors of this number, which [`init`] sets.
    fn class() -> &'static PyOnceLock<Py<PyAny>>;

    /// A new object of the number; null after an error.
    fn object(self) -> Object;
}

impl Number for f64 {
    const NAME: &'static CStr = c"r8_proto.Doubles";
    const FORMAT: &'static CStr = c"d";

    fn class() -> &'static PyOnceLock<Py<PyAny>> {
        static CLASS: PyOnceLock<Py<PyAny>> = PyOnceLock::new();
        &CLASS
    }

    fn object(self) -> Object {
        // SAFETY: the GIL is held.
        unsafe { ffi::PyFloat_FromDouble(self) }
    }
}

impl Number for i32 {
    const NAME: &'static CStr = c"r8_proto.Integers";
    const FORMAT: &'static CStr = c"i";

    fn class() -> &'static PyOnceLock<Py<PyAny>> {
        static CLASS: PyOnceLock<Py<PyAny>> = PyOnceLock::new();
        &CLASS
    }

    fn object(self) -> Object {
        // SAFETY: the GIL is held.
        unsafe { ffi::PyLong_FromLong(self.into()) }
    }
}

/// Makes the classes of the vectors.
pub fn init(py: Python<'_>) -> PyResult<()> {
    f64::class().get_or_try_init(py, || class::<f64>(py))?;
    i32::class().get_or_try_init(py, || class::<i32>(py))?;
    Ok(())
}

/// A vector of numbers of `T`.
#[repr(transparent)]
pub struct Vector<T>(Owned, PhantomData<T>);

impl<T> Clone for Vector<T> {
    fn clone(&self) -> Self {
        Vector(self.0.clone(), PhantomData)
    }
}

impl<T: Number> Vector<T> {
    /// The vector that `x` is, which the caller and the cell then share.
    pub fn of(x: &Bound<'_, PyAny>) -> Option<Vector<T>> {
        let class = T::class().get(x.py())?;
        (x.get_type_ptr().cast() == class.as_ptr())
            .then(|| Vector(Owned(x.clone().into_ptr()), PhantomData))
    }

    /// The vector of the `n` numbers that `f` gives by position, or `None` where
    /// it gives none for one of them. `f` runs no Python code.
    pub fn collect(
        py: Python<'_>,
        n: usize,
        mut f: impl FnMut(usize) -> Option<T>,
    ) -> PyResult<Option<Vector<T>>> {
        // The numbers follow the header.
        const { assert!(HEAD.is_multiple_of(align_of::<T>())) };
        let memory = || PyMemoryError::new_err(());
        let class = T::class().get(py).ok_or_else(memory)?;
        let size = n
            .checked_mul(size_of::<T>())
            .and_then(|s| s.checked_add(HEAD))
            .filter(|&s| isize::try_from(s).is_ok())
            .ok_or_else(memory)?;
        // SAFETY: the allocation holds the header and `n` numbers, each written
        // before the header makes the allocation an object.
        unsafe {
            let x: Object = ffi::PyObject_Malloc(size).cast();
            if x.is_null() {
                return Err(memory());
            }
            let to: *mut T = x.byte_add(HEAD).cast();
            for i in 0..n {
                let Some(number) = f(i) else {
                    ffi::PyObject_Free(x.cast());
                    return Ok(None);
                };
                to.add(i).write(number);
            }
            ffi::PyObject_InitVar(x.cast(), class.as_ptr().cast(), n as ffi::Py_ssize_t);
            Ok(Some(Vector(Owned(x), PhantomData)))
        }
    }

    pub fn numbers(&self) -> &[T] {
        // SAFETY: `collect()` made the object, of numbers of `T`.
        unsafe { numbers(self.0.0) }
    }

    /// A new reference to the object.
    pub fn object(&self) -> Object {
        new_reference(&self.0)
    }
}

/// The numbers of the vector `x` of `T`.
unsafe fn numbers<'a, T>(x: Object) -> &'a [T] {
    unsafe {
        let n = (*x.cast::<ffi::PyVarObject>()).ob_size as usize;
        std::slice::from_raw_parts(x.byte_add(HEAD).cast(), n)
    }
}

fn class<T: Number>(py: Python<'_>) -> PyResult<Py<PyAny>> {
    let slot = |slot: c_int, pfunc: *mut c_void| ffi::PyType_Slot { slot, pfunc };
    let mut table = [
        slot(ffi::Py_tp_dealloc, free as *mut c_void),
        slot(ffi::Py_sq_length, length as *mut c_void),
        slot(ffi::Py_sq_item, item::<T> as *mut c_void),
        slot(ffi::Py_bf_getbuffer, export::<T> as *mut c_void),
        slot(0, null_mut()),
    ];
    let mut spec = ffi::PyType_Spec {
        name: T::NAME.as_ptr(),
        basicsize: HEAD as c_int,
        itemsize: size_of::<T>() as c_int,
        flags: (ffi::Py_TPFLAGS_DEFAULT
            | ffi::Py_TPFLAGS_DISALLOW_INSTANTIATION
            | ffi::Py_TPFLAGS_IMMUTABLETYPE) as c_uint,
        slots: table.as_mut_ptr(),
    };
    // SAFETY: the specification is complete, and its texts are static.
    unsafe { Bound::from_owned_ptr_or_err(py, ffi::PyType_FromSpec(&mut spec)).map(Bound::unbind) }
}

// SAFETY of the functions below: CPython calls each with an object of its
// class and the GIL held.

unsafe extern "C" fn free(x: Object) {
    unsafe {
        let ty = ffi::Py_TYPE(x);
        ffi::PyObject_Free(x.cast());
        ffi::Py_DECREF(ty.cast());
    }
}

unsafe extern "C" fn length(x: Object) -> ffi::Py_ssize_t {
    unsafe { (*x.cast::<ffi::PyVarObject>()).ob_size }
}

unsafe extern "C" fn item<T: Number>(x: Object, i: ffi::Py_ssize_t) -> Object {
    unsafe {
        // CPython adds the length to a negative index before the call.
        match usize::try_from(i).ok().and_then(|i| numbers::<T>(x).get(i)) {
            Some(number) => number.object(),
            None => {
                let message = c"the index is outside the vector";
                ffi::PyErr_SetString(ffi::PyExc_IndexError, message.as_ptr());
                null_mut()
            }
        }
    }
}

unsafe extern "C" fn export<T: Number>(
    x: Object,
    view: *mut ffi::Py_buffer,
    flags: c_int,
) -> c_int {
    unsafe {
        let s = numbers::<T>(x);
        let (buf, len) = (s.as_ptr().cast_mut().cast(), size_of_val(s));
        // Refuses a writable buffer, and fills in the bytes.
        if ffi::PyBuffer_FillInfo(view, x, buf, len as ffi::Py_ssize_t, 1, flags) != 0 {
            return -1;
        }
        let view = &mut *view;
        view.itemsize = size_of::<T>() as ffi::Py_ssize_t;
        if flags & ffi::PyBUF_FORMAT == ffi::PyBUF_FORMAT {
            view.format = T::FORMAT.as_ptr().cast_mut();
        }
        if flags & ffi::PyBUF_ND == ffi::PyBUF_ND {
            view.shape = &raw mut (*x.cast::<ffi::PyVarObject>()).ob_size;
        }
        if flags & ffi::PyBUF_STRIDES == ffi::PyBUF_STRIDES {
            view.strides = &raw mut view.itemsize;
        }
        0
    }
}
