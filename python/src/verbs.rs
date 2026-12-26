//! The methods of `r8.Table` that make a table of another, such as `visits.filter()`:
//! the arguments of a call, the operation of the core, its messages, and its refusals.
//!
//! An argument of another kind than the core declares raises `TypeError`, and one of that
//! kind outside its values `ValueError`. A name that no column has raises
//! `ColumnNotFoundError`, a call whose result passes the limit of memory `MemoryError`,
//! and every other refusal `ValidationError`.

use std::collections::HashSet;
use std::sync::{Arc, Mutex, PoisonError};

use pyo3::exceptions::{PyMemoryError, PyTypeError, PyValueError};
use pyo3::prelude::*;
use pyo3::types::{PyBool, PyDict, PyFloat, PyInt, PyList, PyString, PyTuple};
use rtemis_r8::Error;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::messages::class_statement::{ColumnsNotDict, RenamePairs};
use rtemis_r8::diagnostic::problems::{Context, NoObjects, Site, value_refusal};
use rtemis_r8::ir::Logic;
use rtemis_r8::memory::MemoryLimit;
use rtemis_r8::problem::PythonSyntax;
use rtemis_r8::rules::ExprPlace;
use rtemis_r8::table::owned::{
    Assignment, Notes, OwnedColumn, Settings, Table, TableError, Values,
};
use rtemis_r8::table::reshape::Aggregate;
use rtemis_r8::validate::ValueError;
use rtemis_r8::value::Cell;

use crate::capture::{Refused, as_registered};
use crate::declare::{expression_of, registry};
use crate::files;
use crate::operations::texts;
use crate::tables::{TableValue, cells_of, not_found, table_instance};
use crate::value::{self, invalid, raised};
use crate::{argument_problem, exception};

/// The table and the messages, or the refusal, of an operation of the core.
type Done = Result<(Table, Notes), Error>;

/// `argument -> key`: the key by which the core declares the type of the argument `name`
/// of a verb ([`rtemis_r8::arguments::field_type()`]).
fn key(name: &str) -> &'static str {
    match name {
        "n_threads" => "threads",
        "verbosity" => "count",
        "memory_limit" => "bytes",
        "rule" => "string",
        _ => "strings",
    }
}

/// `x`, given for the argument or the entry `name`, which the type of `key` admits.
fn checked<'a, 'py>(
    name: &str,
    key: &str,
    x: &'a Bound<'py, PyAny>,
) -> PyResult<&'a Bound<'py, PyAny>> {
    let Some((code, text)) = argument_problem(key, name, x)? else {
        return Ok(x);
    };
    let is_kind = match key {
        "string" => x.is_instance_of::<PyString>(),
        "strings" => x.is_instance_of::<PyList>() || x.is_instance_of::<PyTuple>(),
        "bytes" if x.is_instance_of::<PyFloat>() => true,
        _ => x.is_instance_of::<PyInt>() && !x.is_instance_of::<PyBool>(),
    };
    Err(match is_kind {
        true => exception::<PyValueError>(x.py(), &code, text),
        false => exception::<PyTypeError>(x.py(), &code, text),
    })
}

/// The arguments of a call by name; `None` is an argument left out.
struct Arguments<'a, 'py>(&'a Bound<'py, PyDict>);

impl<'py> Arguments<'_, 'py> {
    /// The argument `name` as the call gives it.
    fn given(&self, name: &str) -> PyResult<Bound<'py, PyAny>> {
        let none = || self.0.py().None().into_bound(self.0.py());
        Ok(self.0.get_item(name)?.unwrap_or_else(none))
    }

    /// The argument `name`, which its declared type admits.
    fn checked(&self, name: &str) -> PyResult<Bound<'py, PyAny>> {
        let x = self.given(name)?;
        checked(name, key(name), &x)?;
        Ok(x)
    }

    /// The names of the argument `name`: one string, or a list of strings.
    fn names(&self, name: &str) -> PyResult<Vec<String>> {
        if let Ok(one) = self.given(name)?.cast::<PyString>() {
            return Ok(vec![one.extract()?]);
        }
        self.checked(name)?
            .try_iter()?
            .map(|x| x?.extract())
            .collect()
    }

    /// The names of the argument `name`; none where the call leaves it out.
    fn names_or_none(&self, name: &str) -> PyResult<Vec<String>> {
        match self.given(name)?.is_none() {
            true => Ok(Vec::new()),
            false => self.names(name),
        }
    }

    /// The entries of the argument `name`, a dictionary by the names of columns; none
    /// where the call leaves it out. `example` is a call that works.
    fn entries(&self, name: &str, example: &str) -> PyResult<Vec<(String, Bound<'py, PyAny>)>> {
        let refused = |x: &Bound<'py, PyAny>, key: bool| {
            let given = x.get_type().name().map(|n| n.to_string());
            let m = ColumnsNotDict {
                argument: name.to_string(),
                given: given.unwrap_or_default(),
                key,
                example: example.to_string(),
            };
            raised::<PyTypeError>(x.py(), &m)
        };
        let x = self.given(name)?;
        let entries = x.cast::<PyDict>().map_err(|_| refused(&x, false))?;
        let entry = |(k, v): (Bound<'py, PyAny>, _)| match k.cast::<PyString>() {
            Ok(name) => Ok((name.extract()?, v)),
            Err(_) => Err(refused(&k, true)),
        };
        entries.iter().map(entry).collect()
    }

    /// The settings of the call.
    fn settings(&self) -> PyResult<Settings> {
        let mut settings = Settings::default();
        if !self.given("n_threads")?.is_none() {
            settings = settings.with_threads(self.checked("n_threads")?.extract()?);
        }
        if !self.given("memory_limit")?.is_none() {
            let bytes = self.checked("memory_limit")?.extract()?;
            settings =
                settings.with_memory_limit(MemoryLimit::of_number(bytes).unwrap_or_default());
        }
        Ok(settings.with_verbosity(self.checked("verbosity")?.extract()?))
    }
}

/// The expression of the text `text`, given for `name`, the argument or the column that it
/// computes.
fn expression(py: Python<'_>, name: &str, text: &str, place: ExprPlace) -> PyResult<Logic> {
    expression_of(py, name, text, place, |py, d| refusal(py, d, &[]))
}

/// `(record, problems) -> ValidationError`.
fn refusal(py: Python<'_>, d: &Diagnostic, errors: &[ValueError]) -> PyErr {
    invalid(py, &d.code, d.render(&PythonSyntax), errors)
}

/// The exception of the refusal `e` of the core.
fn failed(py: Python<'_>, e: &Error) -> PyErr {
    let d = e.diagnostic(&PythonSyntax);
    match e.why() {
        _ if e.is_unknown_column() => not_found(py, &d),
        _ if e.is_out_of_memory() => {
            exception::<PyMemoryError>(py, &d.code, d.render(&PythonSyntax))
        }
        TableError::Invalid(errors) => refusal(py, &d, errors),
        _ => refusal(py, &d, &[]),
    }
}

/// The table `x` under the registered declaration of its type, whose marks of sensitive
/// columns the result then has. A table made under a declaration that differs in what a
/// table holds is refused.
fn registered(py: Python<'_>, x: &Table) -> PyResult<Table> {
    let name = x.type_name().to_string();
    match as_registered(Cell::Table(Arc::new(x.clone()))) {
        Ok(Cell::Table(x)) => Ok(Arc::unwrap_or_clone(x)),
        Ok(_) => unreachable!(),
        Err(Refused::Python(e)) => Err(e),
        Err(Refused::Form(f, path)) => {
            let errors = [ValueError::of_form(f, path)];
            let (context, docs) = (Context::of(Site::Value, &name), registry().snapshot());
            let (code, text) = value_refusal(&errors, &context, &NoObjects, &*docs, &PythonSyntax);
            Err(invalid(py, &code, text, &errors))
        }
    }
}

/// Gives the messages of a call to the logger, or prints each text once in a run.
fn say(py: Python<'_>, x: &Table, mut notes: Notes) -> PyResult<()> {
    static PRINTED: Mutex<Option<(i64, HashSet<String>)>> = Mutex::new(None);
    value::report(py, x.type_name(), std::mem::take(&mut notes.changes))?;
    let records = notes.diagnostics(&PythonSyntax);
    if records.is_empty() {
        return Ok(());
    }
    let messages = py.import("rtemis.r8._messages")?;
    let run: Option<i64> = messages.call_method0("run_that_prints")?.extract()?;
    for d in &records {
        if let Some(run) = run {
            let mut held = PRINTED.lock().unwrap_or_else(PoisonError::into_inner);
            let held = match &mut *held {
                Some(held) if held.0 == run => held,
                held => held.insert((run, HashSet::new())),
            };
            if !held.1.insert(d.render(&PythonSyntax)) {
                continue;
            }
        }
        files::report(py, d)?;
    }
    Ok(())
}

/// The table that the method `verb` of the table `x` makes with the arguments
/// `arguments`, of the class that declares its type. The core works without the lock of
/// the interpreter.
#[pyfunction]
#[pyo3(signature = (x, verb, /, **arguments))]
pub fn table_verb<'py>(
    x: &Bound<'py, TableValue>,
    verb: &str,
    arguments: Option<&Bound<'py, PyDict>>,
) -> PyResult<Bound<'py, PyAny>> {
    let (py, a) = (x.py(), Arguments(arguments.expect("the arguments")));
    let x = &registered(py, &x.get().0)?;
    let settings = &a.settings()?;
    let run = |f: &(dyn Fn() -> Done + Sync)| py.detach(f);
    let done = match verb {
        "filter" => {
            let text: String = a.checked("rule")?.extract()?;
            let rule = expression(py, "rule", &text, ExprPlace::Filter)?;
            run(&|| x.filter(&rule, settings)).map(|(made, mut notes)| {
                let missing = notes.rows_missing.take();
                notes.rows_missing = missing.map(|n| n.with_written(Some(text)));
                (made, notes)
            })
        }
        "select" => {
            let columns = a.names("columns")?;
            run(&|| x.select(&texts(&columns), settings))
        }
        "drop" => {
            let columns = a.names("columns")?;
            run(&|| x.drop(&texts(&columns), settings))
        }
        "set" => {
            enum Given {
                Cells(OwnedColumn),
                Expr(Logic),
            }
            let (mut columns, mut changed) = (Vec::new(), Vec::new());
            for (name, value) in a.entries("values", r#"x.set({"ratio": "a / b"})"#)? {
                let given = if let Ok(text) = value.cast::<PyString>() {
                    let place = ExprPlace::Calculation;
                    Given::Expr(expression(py, &name, &text.to_cow()?, place)?)
                } else {
                    let (cells, changes) = cells_of(x, &name, &value)?;
                    changed.extend(changes);
                    Given::Cells(cells)
                };
                columns.push((name, given));
            }
            let by = a.names_or_none("by")?;
            let columns: Vec<_> = (columns.iter())
                .map(|(column, given)| Assignment {
                    column,
                    values: match given {
                        Given::Cells(c) => Values::Cells(c),
                        Given::Expr(e) => Values::Expr(e),
                    },
                    ty: None,
                })
                .collect();
            run(&|| x.assign(&columns, &texts(&by), settings)).map(|(made, mut notes)| {
                notes.changes.splice(..0, changed);
                (made, notes)
            })
        }
        "summarize" => {
            let read = a.entries("aggregates", r#"x.summarize({"n": "n()"})"#)?;
            let entry = |(name, x): &(String, Bound<'_, PyAny>)| {
                let text: String = checked(name, "string", x)?.extract()?;
                expression(py, name, &text, ExprPlace::Calculation)
            };
            let exprs: Vec<Logic> = read.iter().map(entry).collect::<PyResult<_>>()?;
            let by = a.names_or_none("by")?;
            let entries: Vec<_> = (read.iter().zip(&exprs))
                .map(|((name, _), expr)| Aggregate {
                    name,
                    expr,
                    ty: None,
                })
                .collect();
            run(&|| x.summarize(&entries, &texts(&by), settings))
        }
        "sort" => {
            let (by, descending) = (a.names("by")?, a.names_or_none("descending")?);
            run(&|| x.sort(&texts(&by), &texts(&descending), settings))
        }
        "rename" => {
            if let Ok(pairs) = a.given("from")?.cast::<PyDict>() {
                let pair = pairs.items().get_item(0).and_then(|p| p.extract());
                let (from, to) = pair.unwrap_or_else(|_| ("a".into(), "b".into()));
                return Err(raised::<PyTypeError>(py, &RenamePairs { from, to }));
            }
            let (from, to) = (a.names("from")?, a.names("to")?);
            run(&|| x.rename(&texts(&from), &texts(&to), settings))
        }
        _ => unreachable!("the method `{verb}`"),
    };
    let (made, notes) = done.map_err(|e| failed(py, &e))?;
    if settings.verbosity > 0 {
        say(py, x, notes)?;
    }
    table_instance(py, made)
}
