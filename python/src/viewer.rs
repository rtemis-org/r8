//! The tables that a notebook shows in viewers: their pages, and their rows in an order, as
//! the core's [`Viewers`] answers them. `_viewer.py` holds the connection to the front end.
//!
//! What a viewer asks and is told are the documents of the core's viewers, as Python's
//! dictionaries.

use std::sync::Arc;

use pyo3::exceptions::PyRuntimeError;
use pyo3::prelude::*;
use pythonize::{depythonize, pythonize};
use rtemis_r8::diagnostic::call::CallExpr;
use rtemis_r8::diagnostic::messages::class_statement::NoNotebook;
use rtemis_r8::problem::{PythonSyntax, Syntax};
use rtemis_r8::table::owned::{Settings, Table};
use rtemis_r8::table::view::{self, Arrangement, Rows, document};

use crate::capture::table_as_shown;
use crate::operations::texts;
use crate::tables::TableValue;
use crate::value::raised;

/// Refuses a call of `view()` outside a notebook.
#[pyfunction]
pub fn refuse_view(py: Python<'_>) -> PyResult<()> {
    Err(raised::<PyRuntimeError>(py, &NoNotebook {}))
}

/// What a viewer says where the session lacks its table.
#[pyfunction]
pub fn table_not_held() -> String {
    view::not_held(None)
}

/// The tables of the viewers of a session, each under a number.
#[pyclass(frozen, module = "rtemis.r8._core")]
pub struct Viewers(view::Viewers);

#[pymethods]
impl Viewers {
    /// `tell` is called with the answer to each `r8/arrange`, on the thread that found the
    /// rows. What it raises is written as Python writes an exception that nothing can catch.
    #[new]
    fn new(tell: Py<PyAny>) -> Viewers {
        let viewers = view::Viewers::new(&PythonSyntax);
        viewers.tell_by(Some(Arc::new(move |told| {
            // An interpreter that ends takes no answer.
            Python::try_attach(|py| {
                let told = pythonize(py, &told).map_err(PyErr::from);
                if let Err(e) = told.and_then(|told| tell.call1(py, (told,))) {
                    e.write_unraisable(py, None);
                }
            });
        })));
        Viewers(viewers)
    }

    /// `(table, name) -> (number, text)`: keeps `x`, which the variable `name` holds, for a
    /// viewer, whose title is `text`: the name, and the type of a table that has none.
    #[pyo3(signature = (x, name, /))]
    fn keep(&self, x: &Bound<'_, TableValue>, name: Option<&str>) -> (usize, String) {
        let table = table_as_shown(&x.get().0).into_owned();
        let text = name.map_or_else(|| view::kind(&table), str::to_string);
        let output = self.0.keep(&text, name.unwrap_or_default(), table);
        (output, text)
    }

    /// Lets the table `output` go.
    fn close(&self, output: usize) {
        self.0.close(output);
    }

    /// The answer to the question `method` on the table `output`: `r8/page`, `r8/arrange`,
    /// which the caller of `tell` hears of later, or `r8/role_styles`. `None` for another
    /// question, and for a table that is let go. A table whose type is declared again with
    /// another sensitive column is let go, since its viewer holds cells that r8 withholds.
    #[pyo3(signature = (output, method, params, /))]
    fn ask<'py>(
        &self,
        output: usize,
        method: &str,
        params: &Bound<'py, PyAny>,
    ) -> PyResult<Option<Bound<'py, PyAny>>> {
        let py = params.py();
        if method == "r8/role_styles" {
            return Ok(Some(pythonize(py, &document::role_styles())?));
        }
        let Some((table, name)) = self.0.table(output) else {
            return Ok(None);
        };
        if matches!(table_as_shown(&table), std::borrow::Cow::Owned(_)) {
            self.0.close(output);
            return Ok(None);
        }
        let of = depythonize(params)?;
        let answer = match method {
            "r8/page" => py.detach(|| self.0.page(output, &of)),
            "r8/arrange" => {
                let host = Order {
                    is_named: !name.is_empty(),
                };
                (self.0.arrange(output, &of, host)).map(|()| of["request"].clone())
            }
            _ => None,
        };
        Ok(answer.map(|a| pythonize(py, &a)).transpose()?)
    }
}

/// Finds the rows of an order. A viewer of Python has no condition.
struct Order {
    /// Whether a variable holds the table, which a statement then names.
    is_named: bool,
}

impl Rows for Order {
    fn find(
        &self,
        table: &Table,
        _name: &str,
        arrangement: &mut Arrangement,
        is_new: bool,
    ) -> Result<(Vec<u32>, String), String> {
        arrangement.condition.clear();
        let told = match is_new {
            true => arrangement.keep_columns_of(table),
            false => String::new(),
        };
        if arrangement.by.is_empty() {
            return Ok(((0..table.rows() as u32).collect(), told));
        }
        let [by, down] = columns_of(arrangement);
        let rows = table.row_order(&texts(&by), &texts(&down), &Settings::default());
        let rows = rows.map_err(|e| e.diagnostic(&PythonSyntax).render(&PythonSyntax))?;
        Ok((rows, told))
    }

    /// `labs.sort(by=["sex", "crp"], descending="crp")`.
    fn statement(&self, text: &str, arrangement: &Arrangement) -> Option<String> {
        if !self.is_named || arrangement.by.is_empty() {
            return None;
        }
        let names = |names: Vec<String>| match <[String; 1]>::try_from(names) {
            Ok([name]) => CallExpr::Text(name),
            Err(names) => CallExpr::Vector(names.into_iter().map(CallExpr::Text).collect()),
        };
        let [by, down] = columns_of(arrangement);
        let mut arguments = vec![
            ("x".to_string(), CallExpr::Variable(text.to_string())),
            ("by".to_string(), names(by)),
        ];
        if !down.is_empty() {
            arguments.push(("descending".to_string(), names(down)));
        }
        Some(PythonSyntax.call(&CallExpr::Call {
            function: "R8::sort".to_string(),
            arguments,
        }))
    }
}

/// The columns of an order, and those of them that descend.
fn columns_of(arrangement: &Arrangement) -> [Vec<String>; 2] {
    let by = arrangement.by.iter();
    let down = by.clone().filter(|(_, descends)| *descends);
    [
        by.map(|(name, _)| name.clone()).collect(),
        down.map(|(name, _)| name.clone()).collect(),
    ]
}
