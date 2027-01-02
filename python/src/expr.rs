//! The objects by which Python writes an expression of r8: `col`, whose attributes name
//! columns, and [`Expr`], which an operator of Python makes of a column. Each holds the
//! core's tree, which the core builds and checks ([`Operation`]).

use pyo3::exceptions::{PyAttributeError, PyTypeError};
use pyo3::prelude::*;
use pyo3::pyclass::CompareOp;
use pyo3::types::PyTuple;
use rtemis_r8::diagnostic::messages::expression::{
    ExpressionAttribute, ExpressionCalled, ExpressionCondition, ExpressionItems, ExpressionMember,
    ExpressionName, ExpressionPower,
};
use rtemis_r8::ir::{FieldPath, Logic, Operator};
use rtemis_r8::problem::{PythonSyntax, Syntax};
use rtemis_r8::rules::SessionValue;
use rtemis_r8::rules::operation::Operation;
use rtemis_r8::rules::text::text_in;

use crate::exception;
use crate::tables::ColumnKey;
use crate::template::value;
use crate::types::received_of;
use crate::value::raised;

/// An expression of r8 over the columns of a table or the fields of a struct.
///
/// The operators of Python make one of another: arithmetic, comparisons, and `&`, `|`,
/// and `~` between conditions. An expression has no hash and no truth value, and `==`
/// makes an expression.
#[pyclass(frozen, module = "rtemis.r8")]
pub struct Expr(pub(crate) Logic);

/// The expression of the operator `op`, written `symbol`, between `operands`.
fn operation(
    py: Python<'_>,
    op: Operator,
    symbol: &'static str,
    operands: Vec<SessionValue>,
) -> PyResult<Expr> {
    let made = Operation {
        op,
        symbol,
        operands,
    }
    .read(&PythonSyntax);
    made.map(Expr)
        .map_err(|d| exception::<PyTypeError>(py, &d.code, d.render(&PythonSyntax)))
}

/// A column or a field of one, by `names` and the name `name` after them, which Python
/// gives as an attribute or in brackets.
fn named(names: &[Box<str>], name: &Bound<'_, PyAny>) -> PyResult<Expr> {
    let refused = || {
        let given = received_of(name).words(&PythonSyntax);
        raised::<PyTypeError>(name.py(), &ExpressionName { given })
    };
    let last: String = name.extract().map_err(|_| refused())?;
    let names: Vec<&str> = (names.iter().map(|n| &**n)).chain([&*last]).collect();
    (FieldPath::new(&names).map(|p| Expr(Logic::Path(p)))).map_err(|_| refused())
}

/// Whether Python or a library asks for the attribute `name` by a protocol, such as
/// `__array__` or `_repr_html_`. A column of such a name stands in brackets.
fn is_protocol(name: &str) -> bool {
    name.starts_with('_')
}

/// The refusal of the attribute `name` of a protocol.
fn unnamed(py: Python<'_>, name: String) -> PyErr {
    raised::<PyAttributeError>(py, &ExpressionAttribute { name })
}

impl Expr {
    pub(crate) fn text(&self) -> String {
        text_in(&self.0, &PythonSyntax)
    }

    fn held(&self) -> SessionValue {
        SessionValue::Expr(Box::new(self.0.clone()))
    }

    /// The names of the column; `None` for another expression.
    fn names(&self) -> Option<&[Box<str>]> {
        match &self.0 {
            Logic::Path(p) => Some(p.names()),
            _ => None,
        }
    }

    /// The expression of `op` with the other operand, `self` on the left where `first`.
    fn with(
        &self,
        op: Operator,
        symbol: &'static str,
        other: &Bound<'_, PyAny>,
        first: bool,
    ) -> PyResult<Expr> {
        if let Ok(key) = other.cast::<ColumnKey>() {
            return Err(key.get().compared(other.py()));
        }
        let mut operands = vec![self.held(), value(other)?];
        if !first {
            operands.swap(0, 1);
        }
        operation(other.py(), op, symbol, operands)
    }

    fn items_refused(&self, py: Python<'_>) -> PyErr {
        raised::<PyTypeError>(py, &ExpressionItems { given: self.text() })
    }
}

#[pymethods]
impl Expr {
    fn __add__(&self, other: &Bound<'_, PyAny>) -> PyResult<Expr> {
        self.with(Operator::Add, "+", other, true)
    }
    fn __radd__(&self, other: &Bound<'_, PyAny>) -> PyResult<Expr> {
        self.with(Operator::Add, "+", other, false)
    }
    fn __sub__(&self, other: &Bound<'_, PyAny>) -> PyResult<Expr> {
        self.with(Operator::Sub, "-", other, true)
    }
    fn __rsub__(&self, other: &Bound<'_, PyAny>) -> PyResult<Expr> {
        self.with(Operator::Sub, "-", other, false)
    }
    fn __mul__(&self, other: &Bound<'_, PyAny>) -> PyResult<Expr> {
        self.with(Operator::Mul, "*", other, true)
    }
    fn __rmul__(&self, other: &Bound<'_, PyAny>) -> PyResult<Expr> {
        self.with(Operator::Mul, "*", other, false)
    }
    fn __truediv__(&self, other: &Bound<'_, PyAny>) -> PyResult<Expr> {
        self.with(Operator::Div, "/", other, true)
    }
    fn __rtruediv__(&self, other: &Bound<'_, PyAny>) -> PyResult<Expr> {
        self.with(Operator::Div, "/", other, false)
    }
    fn __floordiv__(&self, other: &Bound<'_, PyAny>) -> PyResult<Expr> {
        self.with(Operator::FloorDiv, "//", other, true)
    }
    fn __rfloordiv__(&self, other: &Bound<'_, PyAny>) -> PyResult<Expr> {
        self.with(Operator::FloorDiv, "//", other, false)
    }
    fn __mod__(&self, other: &Bound<'_, PyAny>) -> PyResult<Expr> {
        self.with(Operator::FloorMod, "%", other, true)
    }
    fn __rmod__(&self, other: &Bound<'_, PyAny>) -> PyResult<Expr> {
        self.with(Operator::FloorMod, "%", other, false)
    }
    fn __and__(&self, other: &Bound<'_, PyAny>) -> PyResult<Expr> {
        self.with(Operator::And, "&", other, true)
    }
    fn __rand__(&self, other: &Bound<'_, PyAny>) -> PyResult<Expr> {
        self.with(Operator::And, "&", other, false)
    }
    fn __or__(&self, other: &Bound<'_, PyAny>) -> PyResult<Expr> {
        self.with(Operator::Or, "|", other, true)
    }
    fn __ror__(&self, other: &Bound<'_, PyAny>) -> PyResult<Expr> {
        self.with(Operator::Or, "|", other, false)
    }
    fn __pow__(
        &self,
        other: &Bound<'_, PyAny>,
        _modulo: Option<&Bound<'_, PyAny>>,
    ) -> PyResult<Expr> {
        self.with(Operator::Pow, "**", other, true)
    }
    fn __rpow__(
        &self,
        other: &Bound<'_, PyAny>,
        _modulo: Option<&Bound<'_, PyAny>>,
    ) -> PyResult<Expr> {
        self.with(Operator::Pow, "**", other, false)
    }
    fn __xor__(&self, other: &Bound<'_, PyAny>) -> PyResult<Expr> {
        Err(raised::<PyTypeError>(other.py(), &ExpressionPower {}))
    }
    fn __rxor__(&self, other: &Bound<'_, PyAny>) -> PyResult<Expr> {
        Err(raised::<PyTypeError>(other.py(), &ExpressionPower {}))
    }
    fn __neg__(&self, py: Python<'_>) -> PyResult<Expr> {
        operation(py, Operator::Sub, "-", vec![self.held()])
    }
    fn __invert__(&self, py: Python<'_>) -> PyResult<Expr> {
        operation(py, Operator::Not, "~", vec![self.held()])
    }

    fn __richcmp__(&self, other: &Bound<'_, PyAny>, op: CompareOp) -> PyResult<Expr> {
        let (op, symbol) = match op {
            CompareOp::Lt => (Operator::Lt, "<"),
            CompareOp::Le => (Operator::Le, "<="),
            CompareOp::Eq => (Operator::StrictEq, "=="),
            CompareOp::Ne => (Operator::StrictNe, "!="),
            CompareOp::Gt => (Operator::Gt, ">"),
            CompareOp::Ge => (Operator::Ge, ">="),
        };
        self.with(op, symbol, other, true)
    }

    /// numpy leaves an operator with an array to the expression.
    #[classattr]
    fn __array_ufunc__(py: Python<'_>) -> Py<PyAny> {
        py.None()
    }

    #[classattr]
    fn __hash__(py: Python<'_>) -> Py<PyAny> {
        py.None()
    }

    fn __bool__(&self, py: Python<'_>) -> PyResult<bool> {
        Err(raised::<PyTypeError>(
            py,
            &ExpressionCondition { given: self.text() },
        ))
    }

    /// The template string of the expression, which a method of a table takes too.
    fn __repr__(&self) -> String {
        PythonSyntax
            .template(&[self.text()], &[])
            .unwrap_or_default()
    }

    /// A field of a column that holds structs, `col.visit.age`.
    fn __getattr__(&self, name: &Bound<'_, PyAny>) -> PyResult<Expr> {
        let written: String = name.extract()?;
        match self.names() {
            _ if is_protocol(&written) => Err(unnamed(name.py(), written)),
            Some(names) => named(names, name),
            None => {
                let m = ExpressionMember {
                    name: written,
                    given: self.text(),
                };
                Err(raised::<PyAttributeError>(name.py(), &m))
            }
        }
    }

    fn __getitem__(&self, name: &Bound<'_, PyAny>) -> PyResult<Expr> {
        match (self.names(), name.extract::<String>()) {
            (Some(names), Ok(_)) => named(names, name),
            (None, Ok(written)) => {
                let m = ExpressionMember {
                    name: written,
                    given: self.text(),
                };
                Err(raised::<PyTypeError>(name.py(), &m))
            }
            (_, Err(_)) => Err(self.items_refused(name.py())),
        }
    }

    fn __iter__(&self, py: Python<'_>) -> PyResult<Py<PyAny>> {
        Err(self.items_refused(py))
    }

    fn __len__(&self, py: Python<'_>) -> PyResult<usize> {
        Err(self.items_refused(py))
    }

    fn __contains__(&self, item: &Bound<'_, PyAny>) -> PyResult<bool> {
        Err(self.items_refused(item.py()))
    }

    #[pyo3(signature = (*arguments, **_named))]
    fn __call__(
        &self,
        arguments: &Bound<'_, PyTuple>,
        _named: Option<&Bound<'_, pyo3::types::PyDict>>,
    ) -> PyResult<Py<PyAny>> {
        let names = self.names().unwrap_or_default();
        let names: Vec<_> = names.iter().map(|n| n.to_string()).collect();
        let m = ExpressionCalled { names, given: None };
        Err(raised::<PyTypeError>(arguments.py(), &m))
    }
}

/// The names of columns: `col.age` and `col["body mass"]` name a column of the table, or
/// a field of the struct, that reads the expression.
#[pyclass(frozen, module = "rtemis.r8")]
pub struct Columns;

#[pymethods]
impl Columns {
    fn __repr__(&self) -> &'static str {
        "col"
    }

    fn __getattr__(&self, name: &Bound<'_, PyAny>) -> PyResult<Expr> {
        let written: String = name.extract()?;
        match is_protocol(&written) {
            true => Err(unnamed(name.py(), written)),
            false => named(&[], name),
        }
    }

    fn __getitem__(&self, name: &Bound<'_, PyAny>) -> PyResult<Expr> {
        named(&[], name)
    }

    fn __iter__(&self, py: Python<'_>) -> PyResult<Py<PyAny>> {
        let given = "col".to_string();
        Err(raised::<PyTypeError>(py, &ExpressionItems { given }))
    }

    #[pyo3(signature = (*arguments, **_named))]
    fn __call__(
        &self,
        arguments: &Bound<'_, PyTuple>,
        _named: Option<&Bound<'_, pyo3::types::PyDict>>,
    ) -> PyResult<Py<PyAny>> {
        let given = arguments.get_item(0).ok().and_then(|x| x.extract().ok());
        let m = ExpressionCalled {
            names: Vec::new(),
            given,
        };
        Err(raised::<PyTypeError>(arguments.py(), &m))
    }
}

/// The object `col`.
#[pyfunction]
pub fn columns() -> Columns {
    Columns
}
