//! The values that a session holds.

use rtemis_r8::diagnostic::{Object, Received};
use rtemis_r8::ir::{Literal, Logic, RuleDef};
use rtemis_r8::layout::LayoutOptions;
use rtemis_r8::message::pluralize;
use rtemis_r8::rules::SessionValue;
use rtemis_r8::rules::text::text;
use rtemis_r8::text::{Role, Text, encode_plain, span_text};

use crate::session::SYNTAX;

/// The rows up to which a print shows a table whole.
const ROWS: usize = 20;

/// A table, as the core holds it.
pub use rtemis_r8::table::owned::Table;

/// A value that a statement gives, and that a name of a session holds.
#[derive(Debug, Clone)]
#[non_exhaustive]
pub enum Value {
    /// A constant, or a list of constants, as an expression holds it.
    Constant(Logic),
    /// A rule.
    Rule(Box<RuleDef>),
    /// A table. A clone shares its columns.
    Table(Table),
}

impl Value {
    /// The value in r8's text, as a prompt prints it: `10`, `["a", "b"]`, or
    /// `rule { age >= 18 }`.
    pub fn text(&self) -> String {
        match self {
            Value::Constant(l) => text(l),
            Value::Rule(r) => format!("rule {{ {} }}", text(&r.invariant)),
            Value::Table(_) => encode_plain(&self.layout(80)),
        }
    }

    /// The value as a host prints it, whose spans take the host's styles, with the
    /// lines of a table in `width` characters: every other value as its text.
    pub fn layout(&self, width: usize) -> Text {
        match self {
            Value::Table(t) => t.layout(
                &LayoutOptions::default()
                    .width(width)
                    .rows(ROWS)
                    .base(1)
                    .syntax(SYNTAX),
            ),
            _ => span_text(&self.text(), Role::Scalar),
        }
    }

    /// The value on the line of a binding: a list by its count of values, a table by
    /// its rows and columns, and every other value by its text.
    pub fn summary(&self) -> String {
        match self {
            Value::Constant(Logic::Array(items)) => {
                pluralize(items.len() as u64, "value", "values")
            }
            Value::Table(t) => extent(t),
            _ => self.text(),
        }
    }

    /// The value as an expression reads it by `@name`.
    pub(crate) fn in_expression(&self) -> SessionValue {
        match self {
            Value::Constant(l) => SessionValue::Constant(l.clone()),
            Value::Rule(r) => SessionValue::Rule(r.clone()),
            Value::Table(t) => SessionValue::Other(Received {
                text: Some(format!("a table of {}", extent(t).replace(", ", " and "))),
                ..Received::of(Object::Other)
            }),
        }
    }
}

/// The rows and the columns of `t`: `212 rows, 9 columns`.
fn extent(t: &Table) -> String {
    let rows = pluralize(t.rows() as u64, "row", "rows");
    let columns = pluralize(t.columns().len() as u64, "column", "columns");
    format!("{rows}, {columns}")
}

/// Whether `l` is one constant, no list.
pub(crate) fn is_scalar(l: &Logic) -> bool {
    !matches!(l, Logic::Array(_) | Logic::Path(_) | Logic::Call { .. })
}

/// The constant `l`, or the list of constants, as an argument of a declared
/// type holds it; `None` for an expression.
pub(crate) fn literal(l: &Logic) -> Option<Literal> {
    Some(match l {
        Logic::Null => Literal::Null,
        Logic::Bool(b) => Literal::Logical(*b),
        Logic::Integer(i) => Literal::Integer(*i),
        Logic::Double(x) => Literal::Double(*x),
        Logic::String(s) => Literal::Character(s.as_ref().into()),
        Logic::Array(items) => Literal::List(items.iter().map(literal).collect::<Option<_>>()?),
        Logic::Path(_) | Logic::Call { .. } => return None,
    })
}
