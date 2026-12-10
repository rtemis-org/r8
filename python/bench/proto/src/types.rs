//! The class of a struct, made with CPython's type interface. A value is an
//! object header and one [`Cell`] for each field: a getter makes an object of a
//! number, and gives the one that holds a string or a vector. A value does not
//! change, and `copy.replace()` gives a changed copy. The class keeps its compiled
//! type ([`Plan`]) as its token. A class and its compiled type live as long as the
//! process.

use std::any::Any;
use std::ffi::{CString, c_int, c_uint, c_void};
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::ptr::null_mut;

use pyo3::exceptions::{PyOverflowError, PyTypeError};
use pyo3::ffi;
use pyo3::panic::PanicException;
use pyo3::prelude::*;

use crate::Object;
use crate::cells::{Cell, Number};
use crate::plan::{Plan, positional, unchanging};
use crate::view::{Fields, take};

const HEAD: usize = size_of::<ffi::PyObject>();

/// The compiled type of a class made by [`class`].
///
/// # Safety
///
/// `ty` is such a class.
unsafe fn plan_of(ty: *mut ffi::PyTypeObject) -> &'static Plan {
    unsafe { &*ffi::PyType_GetSlot(ty, ffi::Py_tp_token).cast::<Plan>() }
}

/// The cells of the value `x`.
///
/// # Safety
///
/// `x` is a value of `n` fields, which lives as long as the slice.
unsafe fn cells<'a>(x: Object, n: usize) -> &'a [Cell] {
    unsafe { std::slice::from_raw_parts(x.byte_add(HEAD).cast(), n) }
}

/// A new value of the class `ty`, of `plan`, whose cells are absent, with the
/// cells: no other code holds the value until the caller gives it.
///
/// # Safety
///
/// `ty` is the class of `plan`.
unsafe fn allocate<'a, 'py>(
    py: Python<'py>,
    ty: *mut ffi::PyTypeObject,
    plan: &Plan,
) -> PyResult<(Bound<'py, PyAny>, &'a mut [Cell])> {
    const { assert!(HEAD.is_multiple_of(align_of::<Cell>())) };
    unsafe {
        // CPython zeroes the memory, and a zeroed cell is absent.
        let x = Bound::from_owned_ptr_or_err(py, ffi::PyType_GenericAlloc(ty, 0))?;
        let held = x.as_ptr().byte_add(HEAD).cast();
        let held = std::slice::from_raw_parts_mut(held, plan.fields.len());
        Ok((x, held))
    }
}

/// The class of the values of `plan`.
pub fn class<'py>(py: Python<'py>, plan: Plan) -> PyResult<Bound<'py, PyAny>> {
    let n = plan.fields.len();
    let size = n
        .checked_mul(size_of::<Cell>())
        .and_then(|s| c_int::try_from(s.checked_add(HEAD)?).ok())
        .ok_or_else(|| PyOverflowError::new_err("the struct has too many fields"))?;
    let mut getters = Vec::with_capacity(n + 1);
    for (i, f) in plan.fields.iter().enumerate() {
        getters.push(ffi::PyGetSetDef {
            name: CString::new(f.name.as_str())?.into_raw(),
            get: Some(read),
            set: None,
            doc: std::ptr::null(),
            closure: i as *mut c_void,
        });
    }
    // SAFETY: a definition of null pointers ends the table.
    getters.push(unsafe { std::mem::zeroed() });
    let getters = Box::leak(getters.into_boxed_slice()).as_mut_ptr();
    let replace = ffi::PyMethodDef {
        ml_name: c"__replace__".as_ptr(),
        ml_meth: ffi::PyMethodDefPointer {
            PyCFunctionFastWithKeywords: replace,
        },
        ml_flags: ffi::METH_FASTCALL | ffi::METH_KEYWORDS,
        ml_doc: std::ptr::null(),
    };
    let methods = Box::leak(Box::new([replace, ffi::PyMethodDef::zeroed()])).as_mut_ptr();
    let plan: &'static Plan = Box::leak(Box::new(plan));
    let slot = |slot: c_int, pfunc: *mut c_void| ffi::PyType_Slot { slot, pfunc };
    let mut table = [
        slot(ffi::Py_tp_token, std::ptr::from_ref(plan).cast_mut().cast()),
        slot(ffi::Py_tp_vectorcall, construct as *mut c_void),
        slot(ffi::Py_tp_setattro, assign as *mut c_void),
        slot(ffi::Py_tp_getset, getters.cast()),
        slot(ffi::Py_tp_methods, methods.cast()),
        slot(ffi::Py_tp_dealloc, free as *mut c_void),
        slot(0, null_mut()),
    ];
    let mut spec = ffi::PyType_Spec {
        name: c"r8_proto.Value".as_ptr(),
        basicsize: size,
        itemsize: 0,
        flags: (ffi::Py_TPFLAGS_DEFAULT | ffi::Py_TPFLAGS_DISALLOW_INSTANTIATION) as c_uint,
        slots: table.as_mut_ptr(),
    };
    // SAFETY: the specification is complete, and what the class keeps of it is
    // leaked.
    unsafe { Bound::from_owned_ptr_or_err(py, ffi::PyType_FromSpec(&mut spec)) }
}

/// Runs `f` for CPython. An error of `f` is raised, and so is a panic, which
/// does not unwind into C; `failed` then tells CPython so.
///
/// # Safety
///
/// CPython calls with the GIL held.
unsafe fn entry<T>(failed: T, f: impl FnOnce(Python<'_>) -> PyResult<T>) -> T {
    let py = unsafe { Python::assume_attached() };
    let raised = match catch_unwind(AssertUnwindSafe(|| f(py))) {
        Ok(Ok(x)) => return x,
        Ok(Err(e)) => e,
        Err(panic) => PanicException::new_err(panic_message(&*panic)),
    };
    raised.restore(py);
    failed
}

fn panic_message(panic: &(dyn Any + Send)) -> String {
    match (panic.downcast_ref::<&str>(), panic.downcast_ref::<String>()) {
        (Some(s), _) => (*s).into(),
        (_, Some(s)) => s.clone(),
        _ => "a panic of R8".into(),
    }
}

/// The constructor: `T(field = value, ...)`.
unsafe extern "C" fn construct(
    ty: Object,
    args: *const Object,
    nargsf: usize,
    names: Object,
) -> Object {
    unsafe { entry(null_mut(), |py| new(py, ty.cast(), args, nargsf, names)) }
}

/// Writes the cell of each argument whose class is one that its field is stored
/// from, and keeps the others as given. The core checks the two together, and
/// states the conversions or the refusal; the others are then stored.
unsafe fn new(
    py: Python<'_>,
    ty: *mut ffi::PyTypeObject,
    args: *const Object,
    nargsf: usize,
    names: Object,
) -> PyResult<Object> {
    unsafe {
        let plan = plan_of(ty);
        if ffi::PyVectorcall_NARGS(nargsf) != 0 {
            return Err(positional());
        }
        let (x, held) = allocate(py, ty, plan)?;
        let mut given = Vec::new();
        let count = if names.is_null() {
            0
        } else {
            ffi::PyTuple_GET_SIZE(names) as usize
        };
        for k in 0..count {
            let key = ffi::PyTuple_GET_ITEM(names, k as ffi::Py_ssize_t);
            let i = plan.find(Bound::ref_from_ptr(py, &key), k)?;
            match take(&plan.fields[i].ty, Bound::ref_from_ptr(py, &*args.add(k)))? {
                Ok(cell) => held[i] = cell,
                Err(a) => given.push((i, a)),
            }
        }
        plan.complete(py, held, given)?;
        Ok(x.into_ptr())
    }
}

/// `x.field = value` and `del x.field`, which are refused.
unsafe extern "C" fn assign(_x: Object, key: Object, _value: Object) -> c_int {
    unsafe { entry(-1, |py| Err(unchanging(Bound::ref_from_ptr(py, &key)))) }
}

/// `x.__replace__(field = value, ...)`, which `copy.replace()` calls: a new value
/// that shares the objects of the other fields.
unsafe extern "C" fn replace(
    x: Object,
    args: *const Object,
    count: ffi::Py_ssize_t,
    names: Object,
) -> Object {
    unsafe {
        entry(null_mut(), |py| {
            if count != 0 {
                return Err(positional());
            }
            let ty = ffi::Py_TYPE(x);
            let plan = plan_of(ty);
            let count = if names.is_null() {
                0
            } else {
                ffi::PyTuple_GET_SIZE(names) as usize
            };
            let mut given = Vec::with_capacity(count);
            for k in 0..count {
                let key = ffi::PyTuple_GET_ITEM(names, k as ffi::Py_ssize_t);
                let i = plan.find(Bound::ref_from_ptr(py, &key), usize::MAX)?;
                given.push((
                    i,
                    plan.argument(i, Bound::ref_from_ptr(py, &*args.add(k)))?,
                ));
            }
            let (y, held) = allocate(py, ty, plan)?;
            plan.change(py, cells(x, plan.fields.len()), held, given)?;
            Ok(y.into_ptr())
        })
    }
}

/// The getter of the field whose position is `closure`.
unsafe extern "C" fn read(x: Object, closure: *mut c_void) -> Object {
    // SAFETY: CPython gives a value of the class that holds the getter.
    unsafe {
        match &*x.byte_add(HEAD).cast::<Cell>().add(closure as usize) {
            Cell::Absent | Cell::Null => ffi::Py_NewRef(ffi::Py_None()),
            Cell::Logical(b) => ffi::PyBool_FromLong((*b).into()),
            Cell::Integer(i) => i.object(),
            Cell::Double(d) => d.object(),
            Cell::Text(x) => x.object(),
            Cell::Integers(x) => x.object(),
            Cell::Doubles(x) => x.object(),
        }
    }
}

unsafe extern "C" fn free(x: Object) {
    // SAFETY: CPython gives the value with its last reference.
    unsafe {
        let ty = ffi::Py_TYPE(x);
        let held: *mut Cell = x.byte_add(HEAD).cast();
        let held = std::ptr::slice_from_raw_parts_mut(held, plan_of(ty).fields.len());
        std::ptr::drop_in_place(held);
        ffi::PyObject_Free(x.cast());
        ffi::Py_DECREF(ty.cast());
    }
}

/// Runs `f` on the fields of the value `x`; raises `TypeError` for another
/// object.
pub fn with_fields<T>(x: &Bound<'_, PyAny>, f: impl FnOnce(&Fields<'_>) -> T) -> PyResult<T> {
    let plan = plan_of_value(x)?;
    // SAFETY: the value is of the class of `plan`, and `f` runs no Python code.
    let cells = unsafe { cells(x.as_ptr(), plan.fields.len()) };
    Ok(f(&Fields {
        plan,
        cells,
        given: &[],
    }))
}

fn plan_of_value(x: &Bound<'_, PyAny>) -> PyResult<&'static Plan> {
    let ty = x.get_type_ptr();
    // SAFETY: a class whose constructor is `construct()` was made by `class()`.
    unsafe {
        if ffi::PyType_GetSlot(ty, ffi::Py_tp_vectorcall) != construct as *mut c_void {
            return Err(PyTypeError::new_err("the object is not a value of R8"));
        }
        Ok(plan_of(ty))
    }
}
