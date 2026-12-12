//! A prototype of an R8 value in Python, for the benchmark of `python/bench`: a
//! value whose fields are typed cells of Rust, which is how a value of the
//! interface lives (`spec: R8/python#design`). `compile_type()` makes the class of
//! a struct with CPython's type interface. Its constructor takes its keywords as
//! an array, a value does not change, `copy.replace()` checks the fields that
//! change and the rules that read them, and every check is the core's. This crate
//! is deleted when the interface takes its place in the benchmark.
//!
//! spec: R8/python#milestones

use pyo3::ffi;
use pyo3::prelude::*;

mod cells;
mod plan;
mod types;
mod view;

use plan::Plan;

/// The class of the struct `name` of the IR document `json`.
#[pyfunction]
fn compile_type<'py>(py: Python<'py>, json: &str, name: &str) -> PyResult<Bound<'py, PyAny>> {
    types::class(py, Plan::new(py, json, name)?)
}

/// Checks the value `x` whole.
#[pyfunction]
fn validate(py: Python<'_>, x: &Bound<'_, PyAny>) -> PyResult<()> {
    types::with_fields(x, |f| f.plan.check(py, f))?
}

/// The content hash of the value `x`.
#[pyfunction]
fn content_hash(x: &Bound<'_, PyAny>) -> PyResult<String> {
    types::with_fields(x, |f| f.plan.hash(f))
}

#[pymodule(gil_used = true)]
mod r8_proto {
    use pyo3::prelude::*;

    #[pymodule_export]
    use super::plan::R8Error;
    #[pymodule_export]
    use super::{compile_type, content_hash, validate};

    #[pymodule_init]
    fn init(m: &Bound<'_, PyModule>) -> PyResult<()> {
        super::cells::init(m.py())
    }
}

/// A pointer to a Python object.
type Object = *mut ffi::PyObject;
