//! The texts of r8 that Python gives: a `str`, or a template string,
//! `t"sbp > {limit}"`, whose values the core puts into the expression.

use pyo3::prelude::*;
use pyo3::pybacked::PyBackedStr;
use pyo3::sync::PyOnceLock;
use pyo3::types::{PyBool, PyList, PyString, PyType};
use rtemis_r8::canonical::{civil_datetime_text, date_text, datetime_text};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::messages::Message;
use rtemis_r8::diagnostic::messages::expression::{ExpressionConstant, ExpressionForm};
use rtemis_r8::ir::{Closure, Double, Logic};
use rtemis_r8::problem::PythonSyntax;
use rtemis_r8::rules::template::{Interpolation, TextGiven};
use rtemis_r8::rules::{ExprPlace, INTEGER_MIN, ParseFault, SessionValue};

use crate::capture::{Node, Refused, capture};
use crate::declare::Rule;
use crate::expr::Expr;
use crate::table::Column;
use crate::types::received_of;

/// Whether `x` is an expression of r8 by its class: an [`Expr`] or a template string.
pub(crate) fn is_expression(x: &Bound<'_, PyAny>) -> PyResult<bool> {
    Ok(x.is_instance_of::<Expr>() || is_template(x)?)
}

/// The refusal of `x`, given for `name`, where an expression stands: of `True` or `False`,
/// of a `str`, which is no text of r8 until it is a template string, and of another object.
/// `None` for an expression.
pub(crate) fn no_expression(
    name: &str,
    x: &Bound<'_, PyAny>,
) -> PyResult<Option<Box<dyn Message>>> {
    if is_expression(x)? {
        return Ok(None);
    }
    let argument = name.to_string();
    Ok(Some(match x.cast::<PyBool>() {
        Ok(given) => Box::new(ExpressionConstant {
            argument,
            given: given.is_true(),
        }),
        Err(_) => Box::new(form(argument, x)?),
    }))
}

/// The refusal of `x`, given for the function `name` of `map()`; `None` for a template
/// string and an [`Expr`], which the caller refuses in its own words. `is_vec` is true for
/// the `map()` of a `Vec`, which takes no function of Python.
pub(crate) fn no_function(
    name: &str,
    x: &Bound<'_, PyAny>,
    is_vec: bool,
) -> PyResult<Option<ExpressionForm>> {
    match is_expression(x)? {
        true => Ok(None),
        false => Ok(Some(ExpressionForm {
            function: true,
            is_vec,
            ..form(name.to_string(), x)?
        })),
    }
}

fn form(argument: String, x: &Bound<'_, PyAny>) -> PyResult<ExpressionForm> {
    Ok(ExpressionForm {
        argument,
        given: received_of(x).words(&PythonSyntax),
        text: match x.cast::<PyString>() {
            Ok(text) => Some(text.extract()?),
            Err(_) => None,
        },
        function: false,
        is_vec: false,
    })
}

/// Whether `x` is a template string.
fn is_template(x: &Bound<'_, PyAny>) -> PyResult<bool> {
    static CLASS: PyOnceLock<Py<PyType>> = PyOnceLock::new();
    x.is_instance(CLASS.import(x.py(), "string.templatelib", "Template")?)
}

/// The text of a call: its parts, one more than its values. A `str` has one part, and an
/// [`Expr`] is the one value of a text without words.
pub(crate) struct GivenText {
    literals: Vec<PyBackedStr>,
    values: Vec<Interpolation>,
}

impl GivenText {
    /// `x -> text`, where `x` is a `str`, a template string, or an [`Expr`].
    pub(crate) fn of(x: &Bound<'_, PyAny>) -> PyResult<GivenText> {
        if let Ok(text) = x.cast::<PyString>() {
            let (literals, values) = (vec![text.clone().try_into()?], Vec::new());
            return Ok(GivenText { literals, values });
        }
        if let Ok(e) = x.cast::<Expr>() {
            let empty: PyBackedStr = PyString::new(x.py(), "").try_into()?;
            let held = Interpolation {
                source: e.get().text(),
                conversion: None,
                format: String::new(),
                value: value(x)?,
            };
            return Ok(GivenText {
                literals: vec![empty.clone_ref(x.py()), empty],
                values: vec![held],
            });
        }
        let values = x.getattr("interpolations")?.try_iter()?;
        Ok(GivenText {
            literals: x.getattr("strings")?.extract()?,
            values: values
                .map(|i| interpolation(&i?))
                .collect::<PyResult<_>>()?,
        })
    }

    /// The text of a `str`; `None` for a template string and an [`Expr`].
    pub(crate) fn plain(&self) -> Option<String> {
        match &self.literals[..] {
            [text] => Some(text.to_string()),
            _ => None,
        }
    }

    /// The expression of the text, given for the argument or the column `name`. A text
    /// that is no expression of r8 raises the exception that `refused` makes of the
    /// record.
    pub(crate) fn expression(
        self,
        py: Python<'_>,
        name: &str,
        place: ExprPlace,
        refused: impl Fn(Python<'_>, &Diagnostic) -> PyErr,
    ) -> PyResult<Logic> {
        self.read(py, name, refused, |text| text.parse(place, &PythonSyntax))
    }

    /// The function of the text, given for the argument `name`, as `map()` takes it.
    pub(crate) fn function(
        self,
        py: Python<'_>,
        name: &str,
        place: ExprPlace,
        refused: impl Fn(Python<'_>, &Diagnostic) -> PyErr,
    ) -> PyResult<Closure> {
        self.read(py, name, refused, |text| {
            text.parse_function(place, &PythonSyntax)
        })
    }

    fn read<T>(
        self,
        py: Python<'_>,
        name: &str,
        refused: impl Fn(Python<'_>, &Diagnostic) -> PyErr,
        parsed: impl FnOnce(&TextGiven<'_>) -> Result<T, Box<ParseFault>>,
    ) -> PyResult<T> {
        let literals = self.literals.iter().map(|t| &**t).collect();
        let text = TextGiven::template(literals, self.values);
        parsed(&text).map_err(|e| refused(py, &text.refused(name, &e, &PythonSyntax)))
    }
}

/// `string.templatelib.Interpolation -> Interpolation`.
fn interpolation(x: &Bound<'_, PyAny>) -> PyResult<Interpolation> {
    Ok(Interpolation {
        source: x.getattr("expression")?.extract()?,
        conversion: x.getattr("conversion")?.extract()?,
        format: x.getattr("format_spec")?.extract()?,
        value: value(&x.getattr("value")?)?,
    })
}

/// The value `x` as an expression reads it: an expression, a rule, one constant, or a list of
/// constants, such as a `tuple`, an array of one dimension, or an `r8.Vec`. A whole number
/// among doubles in a list is a double, as in r8's text.
pub(crate) fn value(x: &Bound<'_, PyAny>) -> PyResult<SessionValue> {
    if let Ok(e) = x.cast::<Expr>() {
        return Ok(SessionValue::Expr(Box::new(e.get().0.clone())));
    }
    if let Ok(rule) = x.cast::<Rule>() {
        return Ok(SessionValue::Rule(Box::new(rule.get().0.clone())));
    }
    let other = || SessionValue::Other(received_of(x));
    // Its items as Python reads them, since its array marks a missing one.
    let node = match x.is_instance_of::<Column>() {
        true => {
            let items: Vec<_> = x.try_iter()?.collect::<PyResult<_>>()?;
            capture(PyList::new(x.py(), items)?.as_any())
        }
        false => capture(x),
    };
    let node = match node {
        Ok(node) => node,
        Err(Refused::Form(..)) => return Ok(other()),
        Err(Refused::Python(e)) => return Err(e),
    };
    let constants = match &node {
        Node::List(items) => {
            // The first item of another kind is what the refusal states.
            let at = items
                .iter()
                .position(|n| matches!(constant(n), Err(Unfit::Kind)));
            if let Some(i) = at {
                let item = x.try_iter()?.nth(i).transpose()?;
                return Ok(item.map_or_else(other, |x| SessionValue::OtherItem(received_of(&x))));
            }
            items.iter().map(constant).collect()
        }
        Node::Array(a) if a.shape.len() == 1 => (0..a.len)
            .filter_map(|i| a.cell(i))
            .map(|n| constant(&n))
            .collect(),
        one => {
            return Ok(match constant(one) {
                Ok(l) => SessionValue::Constant(l),
                Err(Unfit::Integer) => SessionValue::IntegerOutOfRange,
                Err(Unfit::Kind) => other(),
            });
        }
    };
    let constants: Result<Box<[Logic]>, Unfit> = constants;
    Ok(match constants {
        Ok(items) => SessionValue::Constant(Logic::array(items)),
        Err(Unfit::Integer) => SessionValue::IntegerOutOfRange,
        Err(Unfit::Kind) => other(),
    })
}

/// Why a value is no constant of an expression.
enum Unfit {
    /// An integer beyond the 32 bits of r8's.
    Integer,
    /// Another kind of value.
    Kind,
}

/// The constant `x`. A date and a date-time are the texts that r8 writes for them. A
/// `float` that is not finite stays as it is, and the core refuses it.
fn constant(x: &Node) -> Result<Logic, Unfit> {
    Ok(match x {
        Node::Bool(b) => Logic::Bool(*b),
        Node::Int(i) => match i32::try_from(*i) {
            Ok(i) if i >= INTEGER_MIN => Logic::Integer(i),
            _ => return Err(Unfit::Integer),
        },
        Node::BigInt(_) => return Err(Unfit::Integer),
        Node::Float(x) => Logic::Double(Double::constant(*x).unwrap_or(Double::value(*x))),
        Node::Str(s) => Logic::String((&**s).into()),
        Node::Date(days) => Logic::String(date_text(*days).into()),
        Node::Instant(micros, _) => Logic::String(datetime_text(*micros).into()),
        Node::Civil(micros) => Logic::String(civil_datetime_text(*micros).into()),
        _ => return Err(Unfit::Kind),
    })
}
