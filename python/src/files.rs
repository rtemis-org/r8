//! `r8.read()` and `r8.write()`: the `.r8d` file of a value, by the reader and the writer
//! of the core.
//!
//! A path of no file, a file that a write would replace, and a refusal of the file system
//! raise Python's own exceptions of files; a damaged file and one that this version does
//! not read raise `DocumentError`.

use std::ffi::OsString;
use std::path::{Path, PathBuf};
use std::time::Instant;

use pyo3::exceptions::{
    PyFileExistsError, PyFileNotFoundError, PyIsADirectoryError, PyOSError, PyTypeError,
    PyValueError,
};
use pyo3::prelude::*;
use pyo3::sync::PyOnceLock;
use pyo3::type_object::PyTypeInfo;
use pyo3::types::{PyList, PyString, PyType};
use rtemis_r8::diagnostic::facts::{EmptyPath, Takes, WrongKind};
use rtemis_r8::diagnostic::messages::class_statement::Unbuilt;
use rtemis_r8::diagnostic::problems::{Attempt, Context, NoObjects, Site, value_refusal};
use rtemis_r8::diagnostic::python_text::FileException;
use rtemis_r8::diagnostic::{Diagnostic, Object, Received};
use rtemis_r8::file::write_message;
use rtemis_r8::problem::PythonSyntax;
use rtemis_r8::r8d::{FileRefused, R8dError, open_file, read_message};
use rtemis_r8::table::owned::{Settings, TableError};
use rtemis_r8::value::{Cell, Refused};

use crate::declare::{Declaration, declaration_of, registry, unbuilt_error};
use crate::types::received_of;
use crate::value::{Value, invalid, object};
use crate::{argument_problem, coded, exception};

/// `record -> exception`: the refusal of the file `place`, of the class that the core
/// states ([`FileException`]).
fn refused(py: Python<'_>, d: &Diagnostic, place: &Path) -> PyErr {
    static DOCUMENT: PyOnceLock<Py<PyType>> = PyOnceLock::new();
    static OTHER: PyOnceLock<Py<PyType>> = PyOnceLock::new();
    let (code, text) = (&*d.code, d.render(&PythonSyntax));
    let own = |held: &'static PyOnceLock<Py<PyType>>, name| {
        let class = held.import(py, "rtemis.r8._errors", name);
        class.cloned()
    };
    let class = match FileException::of(d) {
        FileException::NotFound if place.is_dir() => {
            return exception::<PyIsADirectoryError>(py, code, text);
        }
        FileException::NotFound => return exception::<PyFileNotFoundError>(py, code, text),
        FileException::Exists => return exception::<PyFileExistsError>(py, code, text),
        FileException::System => return exception::<PyOSError>(py, code, text),
        FileException::Document => own(&DOCUMENT, "DocumentError"),
        FileException::Other => own(&OTHER, "Error"),
    };
    match class {
        Ok(class) => coded(py, PyErr::from_type(class, text), code),
        Err(failed) => failed,
    }
}

/// `record -> exception`: the refusal of an argument, of the class `E`.
fn declined<E: PyTypeInfo>(py: Python<'_>, d: &Diagnostic) -> PyErr {
    exception::<E>(py, &d.code, d.render(&PythonSyntax))
}

/// `argument -> (path, label)`: the path that `x`, a `str` or an `os.PathLike`, names,
/// with the user's home directory in place of `~`, and the path as the call gives it.
fn path_of(x: &Bound<'_, PyAny>) -> PyResult<(PathBuf, String)> {
    let py = x.py();
    let os = py.import("os")?;
    let text = os.call_method1("fspath", (x,)).ok();
    let Some(text) = text.filter(|t| t.is_instance_of::<PyString>()) else {
        let (code, text) = argument_problem("string", "file", x)?.unwrap_or_default();
        return Err(exception::<PyTypeError>(py, &code, text));
    };
    let label: OsString = text.extract()?;
    if label.is_empty() {
        let d = Diagnostic::refusal(
            &EmptyPath {
                argument: "file".to_string(),
                received: received_of(&text),
            },
            &PythonSyntax,
        );
        return Err(declined::<PyValueError>(py, &d));
    }
    let place = os.getattr("path")?.call_method1("expanduser", (text,))?;
    Ok((place.extract()?, label.to_string_lossy().into_owned()))
}

/// Gives the message `d` of a read or a write to the logger `rtemis.r8`, or prints it
/// where the application has set no handler.
fn report(py: Python<'_>, d: &Diagnostic) -> PyResult<()> {
    let messages = py.import("rtemis.r8._messages")?;
    let run = messages.call_method0("run_that_prints")?;
    let changes = PyList::empty(py);
    messages.call_method1("report", (d.render(&PythonSyntax), changes, !run.is_none()))?;
    Ok(())
}

/// Writes `x`, a value of a struct, with its declaration as the `.r8d` file `file`.
#[pyfunction]
pub fn write(
    x: &Bound<'_, PyAny>,
    file: &Bound<'_, PyAny>,
    overwrite: &Bound<'_, PyAny>,
) -> PyResult<()> {
    let py = x.py();
    let Ok(value) = x.cast::<Value>() else {
        let refused = WrongKind {
            argument: "x".to_string(),
            takes: Takes::Value,
            received: received_of(x),
        };
        return Err(declined::<PyTypeError>(py, &refused.record(&PythonSyntax)));
    };
    if let Some((code, text)) = argument_problem("flag", "overwrite", overwrite)? {
        return Err(exception::<PyTypeError>(py, &code, text));
    }
    let overwrite = overwrite.is_truthy()?;
    let (place, label) = path_of(file)?;
    let value = &value.get().0;
    let written = py.detach(|| value.write_file(&place, overwrite));
    let bytes = written.map_err(|e| refused(py, &e.diagnostic(&PythonSyntax), &place))?;
    let what = Received {
        class: Some(value.value_type().name().to_string()),
        ..Received::of(Object::Value)
    };
    let message = write_message(&label, &what, "r8d", bytes, None, &PythonSyntax);
    report(py, &message)
}

/// The value that the `.r8d` file `file` holds.
#[pyfunction]
pub fn read<'py>(file: &Bound<'py, PyAny>) -> PyResult<Bound<'py, PyAny>> {
    let (py, start) = (file.py(), Instant::now());
    let (place, label) = path_of(file)?;
    let damaged = |error: &R8dError| {
        let d = FileRefused::at(error, &label).record(&PythonSyntax);
        refused(py, &d, &place)
    };
    let docs = &*registry().snapshot();
    let read = py.detach(|| {
        let mut reader = open_file(&place).map_err(|e| Refused::Failed(e.into()))?;
        Cell::from_file(&mut reader, docs)
    });
    let (cell, _) = read.map_err(|r| match r {
        Refused::Failed(e) => match e.why() {
            TableError::File(why) => damaged(why),
            _ => refused(py, &e.diagnostic(&PythonSyntax), &place),
        },
        Refused::Invalid(errors) => {
            let mut context = Context::of(Site::File, &label);
            context.attempt = Attempt::Read;
            let (code, text) = value_refusal(&errors, &context, &NoObjects, docs, &PythonSyntax);
            invalid(py, &code, text, &errors)
        }
    })?;
    let x = match &cell {
        Cell::Value(x) => x,
        _ => return Err(unbuilt_error(py, Unbuilt::Table { file: &label })),
    };
    let made = object(py, &cell)?;
    let name = x.value_type().name().to_string();
    let lines = x.declaration_lines(docs, &PythonSyntax);
    let seconds = start.elapsed().as_secs_f64();
    let message = read_message(&label, Some(&name), None, None, None, seconds, &lines);
    report(py, &message)?;
    Ok(made)
}

/// The content hash of the value `x`, `sha256:<hex>`, which every host gives an equal
/// value. The tests compare the hosts by it.
#[pyfunction]
pub fn content_hash(x: &Bound<'_, Value>) -> String {
    x.get().0.content_hash(&Settings::default())
}

/// The declaration hash of the class `x`, `sha256:<hex>`; `None` for another object.
#[pyfunction]
pub fn declaration_hash(x: &Bound<'_, PyAny>) -> Option<String> {
    declaration_of(x).map(|d: Bound<'_, Declaration>| d.get().ty.hash().to_string())
}
