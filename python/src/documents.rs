//! `r8.to_json()`, `r8.from_json()`, and `r8.to_json_schema()`: the JSON documents of values,
//! tables, and types, by the writer and the reader of the core.

use pyo3::exceptions::{PyTypeError, PyValueError};
use pyo3::prelude::*;
use pyo3::types::PyString;
use rtemis_r8::canonical::type_document;
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::diagnostic::facts::{Takes, WrongKind};
use rtemis_r8::diagnostic::messages::sensitive::json_refusal;
use rtemis_r8::diagnostic::problems::{Attempt, Context, NoObjects, Site, value_refusal};
use rtemis_r8::diagnostic::python_text::is_document_refused;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::PythonSyntax;
use rtemis_r8::validate::ValueError;
use rtemis_r8::value::{Cell, JsonContent, Refused, Within};
use rtemis_r8::value_schema::json_schema_text;

use crate::capture::{Refused as Changed, as_registered, held_cell};
use crate::declare::{Declaration, declaration_of, registry};
use crate::files::unread;
use crate::tables::{TableDeclaration, TableValue, table_declaration_of, table_instance};
use crate::types::received_of;
use crate::value::{Value, current, invalid, object};
use crate::{argument_problem, exception};

/// The type that a class declares.
enum Of<'py> {
    Value(Bound<'py, Declaration>),
    Table(Bound<'py, TableDeclaration>),
}

impl<'py> Of<'py> {
    /// `class -> type`: `None` for another object, and for a variant of an enum, which is
    /// no type of its own.
    fn declared_by(x: &Bound<'py, PyAny>) -> Option<Of<'py>> {
        if let Some(d) = declaration_of(x) {
            return d.get().variant().is_none().then_some(Of::Value(d));
        }
        table_declaration_of(x).map(Of::Table)
    }

    /// The name of the type, and its definitions before those of `docs`.
    fn within<'a>(&'a self, docs: &'a Snapshot) -> (&'a QualifiedName, Within<'a>) {
        match self {
            Of::Value(d) => (d.get().ty.name(), Within::new(&d.get().ty, docs)),
            Of::Table(d) => (d.get().type_name(), Within::session(d.get().docs())),
        }
    }
}

/// The refusal of `x`, given for the argument `argument`, which takes `takes`.
fn wrong(argument: &str, takes: Takes, x: &Bound<'_, PyAny>) -> PyErr {
    let refused = WrongKind {
        argument: argument.to_string(),
        takes,
        received: received_of(x),
    };
    let d = refused.record(&PythonSyntax);
    exception::<PyTypeError>(x.py(), &d.code, d.render(&PythonSyntax))
}

/// The text `x`, given for the argument `name`, one of those that the core declares under
/// `key`.
fn one_of(key: &str, name: &str, x: &Bound<'_, PyAny>) -> PyResult<String> {
    let Some((code, text)) = argument_problem(key, name, x)? else {
        return x.extract();
    };
    Err(match x.is_instance_of::<PyString>() {
        true => exception::<PyValueError>(x.py(), &code, text),
        false => exception::<PyTypeError>(x.py(), &code, text),
    })
}

/// The JSON document of `x`, a value or a table, or the IR document of the type that the
/// class `x` declares.
#[pyfunction]
pub fn write_document(
    x: &Bound<'_, PyAny>,
    declarations: &Bound<'_, PyAny>,
    sensitive: &Bound<'_, PyAny>,
) -> PyResult<String> {
    let py = x.py();
    if let Some((code, text)) = argument_problem("flag", "declarations", declarations)? {
        return Err(exception::<PyTypeError>(py, &code, text));
    }
    let sensitive = one_of("json_sensitive", "sensitive", sensitive)?;
    let holds = JsonContent {
        declarations: declarations.is_truthy()?,
        sensitive: sensitive == "write",
        paths: false,
    };
    let written = if x.is_instance_of::<Value>() || x.is_instance_of::<TableValue>() {
        let held = held_cell(x).expect("held");
        let (name, held) = match &held {
            Cell::Value(x) => (x.value_type().name().clone(), as_registered(held.clone())),
            Cell::Table(x) => (x.table_type().name().clone(), as_registered(held.clone())),
            _ => unreachable!(),
        };
        // A value of another declaration than the registered one has no document.
        let held = held.map_err(|r| match r {
            Changed::Python(e) => e,
            Changed::Form(f, path) => {
                let errors = [ValueError::of_form(f, path)];
                let mut context = Context::of(Site::Value, &name.to_string());
                context.attempt = Attempt::Write;
                let docs = &*registry().snapshot();
                let (code, text) =
                    value_refusal(&errors, &context, &NoObjects, docs, &PythonSyntax);
                invalid(py, &code, text, &errors)
            }
        })?;
        py.detach(|| match &held {
            Cell::Value(x) => x.to_document(holds),
            Cell::Table(x) => x.to_document(holds),
            _ => unreachable!(),
        })
    } else {
        let of = Of::declared_by(x).ok_or_else(|| wrong("x", Takes::Json, x))?;
        let docs = &*registry().snapshot();
        let (name, within) = of.within(docs);
        return Ok(type_document(name, &within).expect("declared"));
    };
    written.map_err(|found| {
        let d = json_refusal(&found, None, &PythonSyntax);
        exception::<PyValueError>(py, &d.code, d.render(&PythonSyntax))
    })
}

/// The value or the table of the class `type` that the JSON document `json` holds.
#[pyfunction]
pub fn read_document<'py>(
    r#type: &Bound<'py, PyAny>,
    json: &Bound<'py, PyAny>,
    declaration: &Bound<'py, PyAny>,
) -> PyResult<Bound<'py, PyAny>> {
    let py = json.py();
    let of = Of::declared_by(r#type).ok_or_else(|| wrong("type", Takes::Type, r#type))?;
    if let Some((code, text)) = argument_problem("string", "json", json)? {
        return Err(exception::<PyTypeError>(py, &code, text));
    }
    let any = one_of("declaration", "declaration", declaration)? == "any";
    let text: &str = json.extract()?;
    match &of {
        Of::Value(d) => current(py, d.get())?,
        Of::Table(d) => d.get().current(py)?,
    }
    let docs = &*registry().snapshot();
    let (name, within) = of.within(docs);
    let refused = |errors: &[ValueError]| {
        let mut context = Context::of(Site::Value, &name.to_string());
        context.attempt = Attempt::Read;
        let (code, text) = value_refusal(errors, &context, &NoObjects, &within, &PythonSyntax);
        match is_document_refused(errors) {
            true => unread(py, &code, text),
            false => invalid(py, &code, text, errors),
        }
    };
    let read = py.detach(|| Cell::from_document(text, name, any, &within));
    match read {
        Ok(Cell::Table(x)) => table_instance(py, (*x).clone()),
        Ok(x) => object(py, &x),
        Err(Refused::Invalid(errors)) => Err(refused(&errors)),
        Err(Refused::Failed(e)) => {
            let d = e.diagnostic(&PythonSyntax);
            Err(invalid(py, &d.code, d.render(&PythonSyntax), &[]))
        }
    }
}

/// The JSON Schema of the values of the class `type`.
#[pyfunction]
pub fn type_schema(r#type: &Bound<'_, PyAny>) -> PyResult<String> {
    let of = Of::declared_by(r#type).ok_or_else(|| wrong("type", Takes::Type, r#type))?;
    let docs = &*registry().snapshot();
    let (name, within) = of.within(docs);
    Ok(json_schema_text(name, &within, false))
}
