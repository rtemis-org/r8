//! `r8.missing`, the missing value of a scalar type as Python's object, whose class
//! `rtemis.r8._missing` defines, and the refusals of its operators.

use pyo3::exceptions::PyTypeError;
use pyo3::prelude::*;
use pyo3::sync::PyOnceLock;
use rtemis_r8::diagnostic::messages::class_statement::{
    MissingCondition, MissingItems, MissingOperator,
};

use crate::value::raised;

/// The object `r8.missing`.
pub fn missing(py: Python<'_>) -> PyResult<Bound<'_, PyAny>> {
    static OBJECT: PyOnceLock<Py<PyAny>> = PyOnceLock::new();
    let read = || {
        Ok(py
            .import("rtemis.r8._missing")?
            .getattr("missing")?
            .unbind())
    };
    let object: PyResult<_> = OBJECT.get_or_try_init(py, read);
    Ok(object?.bind(py).clone())
}

/// Whether `x` is `r8.missing`.
pub fn is_missing(x: &Bound<'_, PyAny>) -> PyResult<bool> {
    Ok(x.is(&missing(x.py())?))
}

/// Refuses the operator `operator` with `r8.missing`, or, for `None`, `r8.missing` as a
/// condition.
#[pyfunction]
pub fn refuse_missing(py: Python<'_>, operator: Option<String>) -> PyResult<()> {
    Err(match operator {
        Some(operator) => raised::<PyTypeError>(py, &MissingOperator { operator }),
        None => raised::<PyTypeError>(py, &MissingCondition {}),
    })
}

/// Refuses `r8.is_missing()` of an object of the class `class`, which holds several values.
#[pyfunction]
pub fn refuse_missing_items(py: Python<'_>, class: String) -> PyResult<()> {
    Err(raised::<PyTypeError>(py, &MissingItems { class }))
}
