//! `r8.read()` and `r8.write()`: the `.r8d` file of a value or a table, by the reader and the writer
//! of the core.
//!
//! A path of no file, a file that a write would replace, and a refusal of the file system
//! raise Python's own exceptions of files; a damaged file and one that this version does
//! not read raise `DocumentError`.

use std::ffi::OsString;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::time::Instant;

use pyo3::exceptions::{
    PyFileExistsError, PyFileNotFoundError, PyIsADirectoryError, PyNotADirectoryError, PyOSError,
    PyTypeError, PyValueError,
};
use pyo3::prelude::*;
use pyo3::sync::PyOnceLock;
use pyo3::type_object::PyTypeInfo;
use pyo3::types::{PyList, PyString, PyTuple, PyType};
use rtemis_r8::diagnostic::facts::{EmptyPath, Takes, WrongKind};
use rtemis_r8::diagnostic::problems::{Attempt, Context, NoObjects, Site, value_refusal};
use rtemis_r8::diagnostic::python_text::FileException;
use rtemis_r8::diagnostic::{Diagnostic, Object, Received};
use rtemis_r8::file::write_message;
use rtemis_r8::hash::SensitiveMode;
use rtemis_r8::problem::PythonSyntax;
use rtemis_r8::r8d::{FileRefused, R8dError, open_file, read_message};
use rtemis_r8::table::owned::{Settings, Table, TableError};
use rtemis_r8::validate::ValueError;
use rtemis_r8::value::{Cell, Refused};

use crate::capture::as_registered;
use crate::declare::{declaration_of, note_redeclared, registry};
use crate::tables::{TableValue, not_found, table_declaration_of, table_instance};
use crate::types::received_of;
use crate::value::{Value, invalid, object};
use crate::{argument_problem, coded, exception};

/// `record -> exception`: the refusal of the file `place`, of the class that the core
/// states ([`FileException`]).
pub fn refused(py: Python<'_>, d: &Diagnostic, place: &Path) -> PyErr {
    static OTHER: PyOnceLock<Py<PyType>> = PyOnceLock::new();
    let (code, text) = (&*d.code, d.render(&PythonSyntax));
    match FileException::of(d) {
        FileException::NotFound if place.is_dir() => {
            exception::<PyIsADirectoryError>(py, code, text)
        }
        FileException::NoDirectory if place.exists() => {
            exception::<PyNotADirectoryError>(py, code, text)
        }
        FileException::NotFound | FileException::NoDirectory => {
            exception::<PyFileNotFoundError>(py, code, text)
        }
        FileException::Exists => exception::<PyFileExistsError>(py, code, text),
        FileException::System | FileException::Unreadable => exception::<PyOSError>(py, code, text),
        FileException::Document => unread(py, code, text),
        FileException::Other => own(py, &OTHER, "Error", code, text),
    }
}

/// `(code, message) -> DocumentError`: the refusal of a file or a document.
pub fn unread(py: Python<'_>, code: &str, text: String) -> PyErr {
    static DOCUMENT: PyOnceLock<Py<PyType>> = PyOnceLock::new();
    own(py, &DOCUMENT, "DocumentError", code, text)
}

/// The exception of the package's class `name`, which `held` keeps.
fn own(
    py: Python<'_>,
    held: &'static PyOnceLock<Py<PyType>>,
    name: &str,
    code: &str,
    text: String,
) -> PyErr {
    match held.import(py, "rtemis.r8._errors", name) {
        Ok(class) => coded(py, PyErr::from_type(class.clone(), text), code),
        Err(failed) => failed,
    }
}

/// `record -> exception`: the refusal of an argument, of the class `E`.
fn declined<E: PyTypeInfo>(py: Python<'_>, d: &Diagnostic) -> PyErr {
    exception::<E>(py, &d.code, d.render(&PythonSyntax))
}

/// `(argument, object) -> (path, label)`: the path that `x`, a `str` or an `os.PathLike` given
/// for the argument `argument`, that of a directory where `is_directory`, names,
/// with the user's home directory in place of `~`, and the path as the call gives it.
pub fn path_of(
    argument: &str,
    x: &Bound<'_, PyAny>,
    is_directory: bool,
) -> PyResult<(PathBuf, String)> {
    let py = x.py();
    let os = py.import("os")?;
    let text = os.call_method1("fspath", (x,)).ok();
    let Some(text) = text.filter(|t| t.is_instance_of::<PyString>()) else {
        let (code, text) = argument_problem("string", argument, x)?.unwrap_or_default();
        return Err(exception::<PyTypeError>(py, &code, text));
    };
    let label: OsString = text.extract()?;
    if label.is_empty() {
        let d = Diagnostic::refusal(
            &EmptyPath {
                argument: argument.to_string(),
                is_directory,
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
pub fn report(py: Python<'_>, d: &Diagnostic) -> PyResult<()> {
    let messages = py.import("rtemis.r8._messages")?;
    let run = messages.call_method0("run_that_prints")?;
    let changes = PyList::empty(py);
    messages.call_method1("report", (d.render(&PythonSyntax), changes, !run.is_none()))?;
    Ok(())
}

/// Writes `x`, a value of a struct or a table, with its declaration as the `.r8d` file `file`.
#[pyfunction]
pub fn write(
    x: &Bound<'_, PyAny>,
    file: &Bound<'_, PyAny>,
    overwrite: &Bound<'_, PyAny>,
) -> PyResult<()> {
    let py = x.py();
    let (value, table) = (x.cast::<Value>().ok(), x.cast::<TableValue>().ok());
    if value.is_none() && table.is_none() {
        let refused = WrongKind {
            argument: "x".to_string(),
            takes: Takes::Value,
            received: received_of(x),
        };
        return Err(declined::<PyTypeError>(py, &refused.record(&PythonSyntax)));
    }
    if let Some((code, text)) = argument_problem("flag", "overwrite", overwrite)? {
        return Err(exception::<PyTypeError>(py, &code, text));
    }
    let overwrite = overwrite.is_truthy()?;
    let (place, label) = path_of("file", file, false)?;
    let value = value.map(|x| &x.get().0);
    let table = table.map(|x| &x.get().0);
    let written = py.detach(|| match (value, table) {
        (Some(x), _) => x.write_file(&place, overwrite),
        (_, Some(x)) => x.write_file(&place, overwrite),
        _ => unreachable!(),
    });
    let bytes = written.map_err(|e| refused(py, &e.diagnostic(&PythonSyntax), &place))?;
    let what = Received {
        class: value.map(|x| x.value_type().name().to_string()),
        rows: table.map(|x| x.rows() as u64),
        columns: table.map(|x| x.columns().len() as u64),
        ..Received::of(match table {
            Some(_) => Object::Table,
            None => Object::Value,
        })
    };
    let message = write_message(&label, &what, "r8d", bytes, None, &PythonSyntax);
    report(py, &message)
}

/// The names `x`, each once, given for the argument `name`: one string, or a list of
/// strings; `None` for `None`.
pub fn distinct_names_of(name: &str, x: &Bound<'_, PyAny>) -> PyResult<Option<Vec<String>>> {
    if x.is_none() {
        return Ok(None);
    }
    if let Ok(one) = x.cast::<PyString>() {
        return Ok(Some(vec![one.extract()?]));
    }
    match argument_problem("distinct_strings", name, x)? {
        None => x
            .try_iter()?
            .map(|x| x?.extract())
            .collect::<PyResult<_>>()
            .map(Some),
        Some((code, text)) => Err(
            match x.cast::<PyList>().is_ok() || x.cast::<PyTuple>().is_ok() {
                true => exception::<PyValueError>(x.py(), &code, text),
                false => exception::<PyTypeError>(x.py(), &code, text),
            },
        ),
    }
}

/// The value or the table that the `.r8d` file `file` holds, or the columns `columns` of
/// its table, whose other cells are not read.
#[pyfunction]
pub fn read<'py>(
    file: &Bound<'py, PyAny>,
    columns: &Bound<'py, PyAny>,
) -> PyResult<Bound<'py, PyAny>> {
    let (py, start) = (file.py(), Instant::now());
    let columns = distinct_names_of("columns", columns)?;
    let (place, label) = path_of("file", file, false)?;
    let damaged = |error: &R8dError| {
        let d = FileRefused::at(error, &label).record(&PythonSyntax);
        refused(py, &d, &place)
    };
    let docs = &*registry().snapshot();
    let outside = |errors: &[ValueError]| {
        let mut context = Context::of(Site::File, &label);
        context.attempt = Attempt::Read;
        let (code, text) = value_refusal(errors, &context, &NoObjects, docs, &PythonSyntax);
        invalid(py, &code, text, errors)
    };
    let read = py.detach(|| {
        let mut reader = open_file(&place).map_err(|e| Refused::Failed(e.into()))?;
        let Some(columns) = &columns else {
            return Cell::from_file(&mut reader, docs);
        };
        let names: Vec<&str> = columns.iter().map(String::as_str).collect();
        let (x, notes) =
            Table::from_file(&mut reader, Some(&names), docs).map_err(Refused::Failed)?;
        Ok((Cell::Table(Arc::new(x)), notes))
    });
    let (cell, notes) = read.map_err(|r| match r {
        Refused::Failed(e) => match e.why() {
            TableError::File(why) => damaged(why),
            TableError::Invalid(errors) => outside(errors),
            // A read takes its columns by name alone.
            TableError::Index(_) => not_found(py, &e.diagnostic(&PythonSyntax)),
            _ => refused(py, &e.diagnostic(&PythonSyntax), &place),
        },
        Refused::Invalid(errors) => outside(&errors),
    })?;
    // A file whose declaration differs in nothing that a value holds gives a value of the
    // registered one, which withholds the fields that it marks as sensitive.
    let cell = as_registered(cell.clone()).unwrap_or(cell);
    let (made, name, shape, lines) = match &cell {
        Cell::Table(x) => {
            let shape = (x.rows() as u64, x.columns().len() as u64);
            let name = (!x.table_type().is_raven()).then(|| x.type_name().to_string());
            let lines = x.declaration_lines(docs, &PythonSyntax);
            (table_instance(py, (**x).clone())?, name, Some(shape), lines)
        }
        Cell::Value(x) => {
            let name = Some(x.value_type().name().to_string());
            let lines = x.declaration_lines(docs, &PythonSyntax);
            (object(py, &cell)?, name, None, lines)
        }
        _ => unreachable!(),
    };
    if !lines.is_empty() {
        note_redeclared();
    }
    let (name, seconds) = (name.as_deref(), start.elapsed().as_secs_f64());
    let message = read_message(&label, name, None, shape, None, seconds, &lines);
    report(py, &message)?;
    for d in notes.diagnostics(&PythonSyntax) {
        report(py, &d)?;
    }
    Ok(made)
}

/// The content hash of the value or the table `x`, `sha256:<hex>`, its sensitive content
/// included, which every host gives an equal value; `None` for another object. The tests compare the hosts by it.
#[pyfunction]
pub fn content_hash(x: &Bound<'_, PyAny>) -> Option<String> {
    let (mode, settings) = (SensitiveMode::Include, Settings::default());
    let hash = match x.cast::<TableValue>() {
        Ok(x) => x.get().0.content_hash(mode, &settings),
        Err(_) => x
            .cast::<Value>()
            .ok()?
            .get()
            .0
            .content_hash(mode, &settings),
    };
    hash.ok()
}

/// The declaration hash of the class `x`, `sha256:<hex>`; `None` for another object.
#[pyfunction]
pub fn declaration_hash(x: &Bound<'_, PyAny>) -> Option<String> {
    let own = declaration_of(x).map(|d| d.get().ty.hash());
    let table = || table_declaration_of(x).map(|d| d.get().hash());
    own.or_else(table).map(|h| h.to_string())
}
