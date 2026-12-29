//! `r8.read_table()` and `r8.write_table()`: the table of a CSV, TSV, or Parquet file, by the
//! reader and the writer of `rtemis-r8-io`.
//!
//! A path of no file and a refusal of the file system raise Python's own exceptions of
//! files, a file that no table is read from `DocumentError`, a name that no column has
//! `ColumnNotFoundError`, a read that passes the limit of memory `MemoryError`, and cells
//! or arguments that do not fit `ValidationError`.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use pyo3::exceptions::PyTypeError;
use pyo3::prelude::*;
use pyo3::types::{PyBool, PyDict};
use rtemis_r8::Error;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::Kind;
use rtemis_r8::diagnostic::facts::Takes;
use rtemis_r8::diagnostic::problems::{Attempt, Context, NoObjects, Site, value_refusal};
use rtemis_r8::diagnostic::python_text::{FileException, MISSING_STRINGS_IN};
use rtemis_r8::problem::PythonSyntax;
use rtemis_r8::rules::ExprPlace;
use rtemis_r8::table::owned::{Table, TableError, TableType};
use rtemis_r8::value::Cell;
use rtemis_r8_io::arguments::InferTypes;
use rtemis_r8_io::format::Format;
use rtemis_r8_io::records::IoRefusal;
use rtemis_r8_io::{Encoding, ReadCall, ReadTableOptions, WriteTableOptions};

use crate::capture::as_registered;
use crate::declare::{note_redeclared, registry};
use crate::exception;
use crate::files::{self, distinct_names_of, path_of};
use crate::tables::{table_declaration_of, table_instance};
use crate::types::received_of;
use crate::value::invalid;
use crate::verbs::{
    Arguments, entry_of, expression, failed, names_of, table_of, tell, text_given, wrong,
};

/// The registered type of the class `x`, given for the argument `type`; `None` for `None`.
fn type_of(x: &Bound<'_, PyAny>) -> PyResult<Option<TableType>> {
    let py = x.py();
    if x.is_none() {
        return Ok(None);
    }
    let d = table_declaration_of(x).ok_or_else(|| wrong("type", Takes::TableType, x))?;
    d.get().current(py)?;
    let ty = registry().snapshot().table_type(d.get().type_name());
    ty.map(Some).map_err(|e| failed(py, &e))
}

/// `(options, argument) -> options`: with the descriptor that `x` names: `True` for the file's
/// own, `False` for none, or the path of a `.r8h` file.
fn with_descriptor(options: ReadTableOptions, x: &Bound<'_, PyAny>) -> PyResult<ReadTableOptions> {
    if x.is_instance_of::<PyBool>() {
        return Ok(options.descriptor(x.extract()?));
    }
    if x.py().import("os")?.call_method1("fspath", (x,)).is_err() {
        let received = received_of(x);
        let d = Diagnostic::refusal(&IoRefusal::DescriptorInvalid { received }, &PythonSyntax);
        return Err(exception::<PyTypeError>(
            x.py(),
            &d.code,
            d.render(&PythonSyntax),
        ));
    }
    let (place, _) = path_of("descriptor", x, false)?;
    Ok(options.descriptor_file(place.to_string_lossy()))
}

/// The options that the call `a` states, and the condition of `filter` as it writes it.
/// An argument left out is `None`, or the default that changes nothing: a file with a
/// descriptor refuses each option of the cells that the call states.
fn options_of(a: &Arguments<'_, '_>) -> PyResult<(ReadTableOptions, Option<String>)> {
    let py = a.0.py();
    let mut options = with_descriptor(ReadTableOptions::default(), &a.given("descriptor")?)?;
    if let Some(columns) = distinct_names_of("columns", &a.given("columns")?)? {
        options = options.columns(columns);
    }
    if let Some(f) = a.text("format")?.and_then(|f| Format::from_name(&f)) {
        options = options.format(f);
    }
    if let Some(e) = a.text("encoding")?.and_then(|e| Encoding::from_name(&e)) {
        options = options.encoding(e);
    }
    if let Some(i) = a
        .text("infer_types")?
        .and_then(|i| InferTypes::from_name(&i))
    {
        options = options.infer_types(i);
    }
    if !a.given("header")?.is_none() {
        options = options.header(a.checked("header")?.extract()?);
    }
    if let Some(d) = a.text("delimiter")? {
        options = options.delimiter(d);
    }
    if let Some(z) = a.text("time_zone")? {
        options = options.time_zone(z);
    }
    if let Some(texts) = a.names_given("missing_strings")? {
        options = options.missing_strings(texts);
    }
    let texts =
        |column: &str, x: &Bound<'_, PyAny>| names_of(&entry_of("missing_strings_in", column), x);
    for (column, texts) in a.by_column("missing_strings_in", MISSING_STRINGS_IN, texts)? {
        options = options.missing_strings_in(column, texts);
    }
    if !a.checked("missing_if_quoted")?.is_truthy()? {
        options = options.missing_if_quoted(false);
    }
    let filter = a.given("filter")?;
    if filter.is_none() {
        return Ok((options, None));
    }
    let text = text_given("filter", &filter)?;
    let written = text.plain();
    let rule = expression(py, "filter", text, ExprPlace::Filter)?;
    Ok((options.filter(rule), written))
}

/// The exception of the refusal `e` of a read or a write of the file `label` at `place`,
/// of a table of the type `ty` where a read gives one.
fn refused(py: Python<'_>, e: &Error, label: &str, place: &Path, ty: Option<&TableType>) -> PyErr {
    if let (TableError::Invalid(errors), Some(ty)) = (e.why(), ty) {
        let mut context = Context::of(Site::File, label);
        context.attempt = Attempt::Read;
        let docs = &ty.snapshot();
        let (code, text) = value_refusal(errors, &context, &NoObjects, docs, &PythonSyntax);
        return invalid(py, &code, text, errors);
    }
    let d = e.diagnostic(&PythonSyntax);
    let is_opened = || std::fs::File::open(place).is_ok();
    match d.kind {
        Kind::File if FileException::of(&d) == FileException::Unreadable && is_opened() => {
            files::unread(py, &d.code, d.render(&PythonSyntax))
        }
        Kind::File => files::refused(py, &d, place),
        _ => failed(py, e),
    }
}

/// The table of the CSV, TSV, or Parquet file `file`, of the class `type`, or without one with the
/// types that its cells have.
#[pyfunction]
#[pyo3(signature = (file, r#type, /, **arguments))]
pub fn read_table<'py>(
    file: &Bound<'py, PyAny>,
    r#type: &Bound<'py, PyAny>,
    arguments: Option<&Bound<'py, PyDict>>,
) -> PyResult<Bound<'py, PyAny>> {
    let Some(arguments) = arguments else {
        unreachable!();
    };
    let (py, a) = (file.py(), Arguments(arguments));
    let settings = &a.settings()?;
    let (place, label): (PathBuf, String) = path_of("file", file, false)?;
    let ty = type_of(r#type)?;
    let (options, written) = options_of(&a)?;
    let read = py.detach(|| {
        let call = ReadCall {
            function: "R8::read_table",
            path: &place,
            label: &label,
            ty: ty.as_ref(),
            options: &options,
        };
        let read = call.cells(settings)?;
        match read.failure(None) {
            Some(why) => Err(why.error("R8::read_table")),
            None => read.into_table_and_message(settings),
        }
    });
    let (made, mut notes, said) = read.map_err(|e| refused(py, &e, &label, &place, ty.as_ref()))?;
    let made: Table = match as_registered(Cell::Table(Arc::new(made.clone()))) {
        Ok(Cell::Table(x)) => Arc::unwrap_or_clone(x),
        _ => made,
    };
    let lines = made.declaration_lines(&registry().snapshot(), &PythonSyntax);
    if !lines.is_empty() {
        note_redeclared();
    }
    if settings.verbosity > 0 {
        let shape = (made.rows() as u64, made.columns().len() as u64);
        files::report(
            py,
            &said.record(made.table_type(), shape, lines, &PythonSyntax),
        )?;
        let missing = notes.rows_missing.take();
        notes.rows_missing = missing.map(|n| n.with_written(written));
        tell(py, &notes.diagnostics(&PythonSyntax))?;
    }
    table_instance(py, made)
}

/// Writes the cells of the table `x` as the CSV, TSV, or Parquet file `file`.
#[pyfunction]
#[pyo3(signature = (x, file, /, **arguments))]
pub fn write_table(
    x: &Bound<'_, PyAny>,
    file: &Bound<'_, PyAny>,
    arguments: Option<&Bound<'_, PyDict>>,
) -> PyResult<()> {
    let Some(arguments) = arguments else {
        unreachable!();
    };
    let (py, a) = (x.py(), Arguments(arguments));
    let (x, verbosity) = (table_of("x", x)?, a.settings()?.verbosity);
    let (place, label) = path_of("file", file, false)?;
    let mut options = WriteTableOptions::default()
        .descriptor(a.checked("descriptor")?.is_truthy()?)
        .overwrite(a.checked("overwrite")?.is_truthy()?);
    if let Some(f) = a.text("format")?.and_then(|f| Format::from_name(&f)) {
        options = options.format(f);
    }
    if let Some(d) = a.text("delimiter")? {
        options = options.delimiter(d);
    }
    let written = py.detach(|| rtemis_r8_io::write_table(&x, &place, &options));
    let notes = written.map_err(|e| refused(py, &e, &label, &place, None))?;
    match verbosity {
        0 => Ok(()),
        _ => tell(py, &notes.diagnostics(&PythonSyntax)),
    }
}
