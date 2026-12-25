//! The values that a session holds.

use rtemis_r8::diagnostic::{Object, Received};
use rtemis_r8::ir::build::constant_type;
use rtemis_r8::ir::notation::held_notation;
use rtemis_r8::ir::{Literal, LiteralRef, Logic, RuleDef};
use rtemis_r8::layout::LayoutOptions;
use rtemis_r8::message::pluralize;
use rtemis_r8::problem::series;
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
    /// The type of a value, as [`type_of()`] words it.
    Type(Text),
}

impl Value {
    /// The value in r8's text, as a prompt prints it: `10`, `["a", "b"]`, or
    /// `rule { age >= 18 }`.
    pub fn text(&self) -> String {
        match self {
            Value::Constant(l) => text(l),
            Value::Rule(r) => format!("rule {{ {} }}", text(&r.invariant)),
            Value::Table(_) | Value::Type(_) => encode_plain(&self.layout(80)),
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
            Value::Type(t) => t.clone(),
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
            // The name of a table's type, without its columns.
            Value::Type(t) => {
                let name = t.lines.first().cloned();
                encode_plain(&Text {
                    lines: name.into_iter().collect(),
                })
            }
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
            Value::Type(_) => SessionValue::Other(Received {
                text: Some("a type".to_string()),
                ..Received::of(Object::Other)
            }),
        }
    }
}

/// The notation of the type of the constant `l`; `None` for `missing`, which states
/// no kind.
fn kind_of(l: &Logic) -> Option<String> {
    let l = literal(l).filter(|l| *l != Literal::Null)?;
    let ty = constant_type(LiteralRef::new(&l), true)?;
    Some(held_notation(&ty, SYNTAX))
}

/// `value -> type`: the type of `x` in the notation of the core: `integer`, `list
/// of strings`, or a table's name and its columns, each with its type and its
/// unit. A list of
/// several kinds names each.
pub(crate) fn type_of(x: &Value) -> Text {
    let named = |name: &str| span_text(name, Role::TypeName);
    match x {
        Value::Table(t) => t.type_layout(&LayoutOptions::default().syntax(SYNTAX)),
        Value::Rule(_) => named("rule"),
        Value::Type(_) => named("type"),
        Value::Constant(Logic::Null) => named("missing"),
        Value::Constant(l) => named(&match l {
            // The kinds of the values, in the order in which the list has them.
            Logic::Array(items) => {
                let mut kinds: Vec<String> = Vec::new();
                for kind in items.iter().filter_map(kind_of) {
                    if !kinds.contains(&kind) {
                        kinds.push(kind);
                    }
                }
                match (items.is_empty(), kinds.is_empty()) {
                    (true, _) => "empty list".to_string(),
                    (_, true) => SYNTAX.vector_of("missing"),
                    _ => SYNTAX.vector_of(&series(&kinds, "and")),
                }
            }
            l => kind_of(l).unwrap_or_else(|| "missing".to_string()),
        }),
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
