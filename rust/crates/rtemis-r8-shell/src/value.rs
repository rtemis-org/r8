//! The values that a session holds.

use rtemis_r8::ir::{Logic, RuleDef};
use rtemis_r8::rules::SessionValue;
use rtemis_r8::rules::text::text;

/// A value that a statement gives, and that a name of a session holds.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum Value {
    /// A constant, or a list of constants, as an expression holds it.
    Constant(Logic),
    /// A rule.
    Rule(Box<RuleDef>),
}

impl Value {
    /// The value in r8's text, as a prompt prints it: `10`, `["a", "b"]`, or
    /// `rule { age >= 18 }`.
    pub fn text(&self) -> String {
        match self {
            Value::Constant(l) => text(l),
            Value::Rule(r) => format!("rule {{ {} }}", text(&r.invariant)),
        }
    }

    /// The value on the line of a binding: a list by its count of values, and
    /// every other value by its text.
    pub fn summary(&self) -> String {
        match self {
            Value::Constant(Logic::Array(items)) => {
                rtemis_r8::message::pluralize(items.len() as u64, "value", "values")
            }
            _ => self.text(),
        }
    }

    /// The value as an expression reads it by `@name`.
    pub(crate) fn in_expression(&self) -> SessionValue {
        match self {
            Value::Constant(l) => SessionValue::Constant(l.clone()),
            Value::Rule(r) => SessionValue::Rule(r.clone()),
        }
    }
}

/// Whether `l` is one constant, no list.
pub(crate) fn is_scalar(l: &Logic) -> bool {
    !matches!(l, Logic::Array(_) | Logic::Path(_) | Logic::Call { .. })
}
