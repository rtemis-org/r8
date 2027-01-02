//! The tables that a notebook shows in viewers: their pages, and their rows of a condition
//! in an order, as the core's [`Viewers`] answers them. `_viewer.py` holds the connection to the front end.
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
use rtemis_r8::rules::ExprPlace;
use rtemis_r8::rules::template::TextGiven;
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

    /// The condition that the field of the table `output` shows before one is written,
    /// `age > 10`; `None` for a table without a column of numbers.
    fn example(&self, output: usize) -> Option<String> {
        view::example(&self.0.table(output)?.0)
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

/// Finds the rows of a condition in an order. The condition is the text that `filter()` takes,
/// which reads the columns alone.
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
        let mut said = String::new();
        let mut find = |of: &mut Arrangement| rows_of(table, of, &mut said);
        let (rows, told) = match is_new {
            true => arrangement.find_again(table, find)?,
            false => (find(arrangement)?, String::new()),
        };
        Ok((rows, told + &said))
    }

    /// `labs.filter(t"age > 60").sort(by=["sex", "crp"], descending="crp")`.
    fn statement(&self, text: &str, arrangement: &Arrangement) -> Option<String> {
        let condition = arrangement.decided();
        if !self.is_named || (condition.is_empty() && arrangement.by.is_empty()) {
            return None;
        }
        let call = |function: &str, x, arguments: Vec<(&str, CallExpr)>| CallExpr::Call {
            function: function.to_string(),
            arguments: [("x", x)]
                .into_iter()
                .chain(arguments)
                .map(|(name, value)| (name.to_string(), value))
                .collect(),
        };
        let names = |names: Vec<String>| match <[String; 1]>::try_from(names) {
            Ok([name]) => CallExpr::Text(name),
            Err(names) => CallExpr::Vector(names.into_iter().map(CallExpr::Text).collect()),
        };
        let mut made = CallExpr::Variable(text.to_string());
        if !condition.is_empty() {
            let rule = PythonSyntax.template(&[condition.to_string()], &[]);
            let rule = CallExpr::Source(rule.unwrap_or_default());
            made = call("R8::filter", made, vec![("", rule)]);
        }
        let [by, down] = columns_of(arrangement);
        if !by.is_empty() {
            let mut arguments = vec![("by", names(by))];
            if !down.is_empty() {
                arguments.push(("descending", names(down)));
            }
            made = call("R8::sort", made, arguments);
        }
        Some(PythonSyntax.call(&made))
    }
}

/// The positions in `table` of the rows of `arrangement`, as `filter()` and then `sort()` give
/// them. A row where the condition is missing, which `filter()` refuses, is counted in
/// `arrangement`. `said` takes the messages of `filter()`. The error is a refusal of either.
fn rows_of(
    table: &Table,
    arrangement: &mut Arrangement,
    said: &mut String,
) -> Result<Vec<u32>, String> {
    const S: &PythonSyntax = &PythonSyntax;
    let in_field = |d| view::field_text(d, table, S);
    let settings = Settings::default();
    arrangement.undecided = 0;
    let condition = arrangement.condition.trim();
    let kept = if condition.is_empty() {
        None
    } else {
        let text = TextGiven::plain(condition);
        let rule = text.parse(ExprPlace::Filter, S);
        let rule = rule.map_err(|e| in_field(text.refused("filter", &e, S)))?;
        let kept = table.rows_shown(&rule, &settings);
        let (kept, undecided, notes) = kept.map_err(|e| in_field(e.diagnostic(S)))?;
        arrangement.undecided = undecided;
        for d in notes.diagnostics(S) {
            *said += &in_field(d);
            said.push('\n');
        }
        Some(kept)
    };
    let [by, down] = columns_of(arrangement);
    arrangement.sorted(table, kept, S, |keys| {
        let order = keys.row_order(&texts(&by), &texts(&down), &settings);
        order.map_err(|e| e.diagnostic(S).render(S))
    })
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
