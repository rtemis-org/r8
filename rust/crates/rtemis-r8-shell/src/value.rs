//! The values that a session holds.

use rtemis_r8::diagnostic::{Object, Received};
use rtemis_r8::ir::build::constant_type;
use rtemis_r8::ir::notation::{held_notation, list_notation};
use rtemis_r8::ir::{Literal, LiteralRef, Logic, RuleDef};
use rtemis_r8::layout::{LayoutOptions, display_width, layout_items};
use rtemis_r8::message::{cut_text, pluralize};
use rtemis_r8::rules::SessionValue;
use rtemis_r8::rules::text::text;
use rtemis_r8::text::{Role, Text, encode_plain, span_text};

use crate::complete::{bare, columns_of};
use crate::session::{SYNTAX, Session};

/// The rows up to which a print shows a table whole.
const ROWS: usize = 20;

use rtemis_r8::table::owned::Distributions;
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
    /// The type of a value, as `type_of()` words it.
    Type(String),
    /// The structure of a value, as `inspect()` shows it: the value, and the number
    /// of the values of each part. A host lays it out in its width.
    Structure(Box<Value>, usize),
    /// The distributions of columns, as `distribution()` gives them, and the name that
    /// its call gives the table. A host lays them out in its width.
    Distributions(Box<Distributions>, String),
    /// A value that only a run gives, such as the table of a file, in a session that
    /// follows a text ([`Session::follow()`]). No session that runs one holds it.
    Unknown,
}

impl Value {
    /// The value in r8's text, as a prompt prints it: `10`, `["a", "b"]`, or
    /// `rule { age >= 18 }`.
    pub fn text(&self) -> String {
        match self {
            Value::Constant(l) => text(l),
            Value::Rule(r) => format!("rule {{ {} }}", text(&r.invariant)),
            Value::Table(_) | Value::Structure(..) | Value::Distributions(..) => {
                encode_plain(&self.layout(80))
            }
            Value::Type(t) => t.clone(),
            Value::Unknown => String::new(),
        }
    }

    /// The value as a host prints it, whose spans take the host's styles, with the
    /// lines of a table in `width` characters: every other value as its text.
    pub fn layout(&self, width: usize) -> Text {
        self.layout_with(width, false)
    }

    /// [`Value::layout()`], the header of a table with a plot of each column where `plots`
    /// holds.
    pub fn layout_with(&self, width: usize, plots: bool) -> Text {
        match self {
            Value::Table(t) => t.layout(
                &LayoutOptions::default()
                    .width(width)
                    .rows(ROWS)
                    .distributions(plots)
                    .base(1)
                    .syntax(SYNTAX),
            ),
            Value::Type(t) => span_text(t, Role::TypeName),
            Value::Structure(of, head) => structure(of, *head, width),
            Value::Distributions(d, table) => {
                d.layout(table, &LayoutOptions::default().width(width).syntax(SYNTAX))
            }
            Value::Unknown => Text::default(),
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
            Value::Structure(..) | Value::Distributions(..) => type_of(self),
            _ => self.text(),
        }
    }

    /// The type of the value as a line shows it before the statement runs: the words of
    /// `type_of()`, and a table's size, whose rows only a run tells: `table, ? rows × 5 columns`,
    /// `list of character`. Empty for a value that only a run gives, and for the answers
    /// of `type_of()`, `inspect()`, and `distribution()`, whose kind tells nothing.
    pub fn type_line(&self) -> String {
        match self {
            Value::Table(t) => format!("{}, ? rows × {}", type_of(self), columns_count(t)),
            Value::Type(_) | Value::Structure(..) | Value::Distributions(..) => String::new(),
            _ => type_of(self),
        }
    }

    /// `count -> text`: the first `count` columns of a table, a line for each with its
    /// type, `crp: double`, and the number of the others; `None` for another value.
    pub fn columns_text(&self, count: usize) -> Option<String> {
        let Value::Table(t) = self else {
            return None;
        };
        let lines = columns_of(t).take(count);
        let lines = lines.map(|(name, ty)| format!("{}: {ty}", bare(&name)));
        let mut lines: Vec<String> = lines.collect();
        if let Some(others @ 1..) = t.columns().len().checked_sub(count) {
            lines.push(format!(
                "and {}",
                pluralize(others as u64, "more column", "more columns")
            ));
        }
        Some(lines.join("\n"))
    }

    /// The type of the value, then the size of a table or a list, or the value itself:
    /// `table, 8 rows × 5 columns`, `list of character, 2 values`, `double, 10`.
    pub fn line(&self) -> String {
        let of = type_of(self);
        let more = match self {
            Value::Table(t) => extent(t).replace(", ", " × "),
            Value::Constant(Logic::Array(items)) if items.is_empty() => return of,
            Value::Constant(Logic::Null) | Value::Structure(..) | Value::Distributions(..) => {
                return of;
            }
            _ => self.summary(),
        };
        [of, more].join(", ")
    }

    /// What a message calls the answer of `type_of()`, `inspect()`, or `distribution()`, which no
    /// function of tables and no calculation takes; `None` for every other value.
    pub(crate) fn printed_kind(&self) -> Option<&'static str> {
        match self {
            Value::Type(_) => Some("a type"),
            Value::Structure(..) => Some("a structure"),
            Value::Distributions(..) => Some("a distribution"),
            _ => None,
        }
    }

    /// The value as an expression reads it by `@name`.
    pub(crate) fn in_expression(&self) -> SessionValue {
        match self {
            Value::Constant(l) => SessionValue::Constant(l.clone()),
            Value::Rule(r) => SessionValue::Rule(r.clone()),
            Value::Unknown => SessionValue::Constant(Logic::Null),
            Value::Table(t) => SessionValue::Other(Received {
                text: Some(format!("a table of {}", extent(t).replace(", ", " and "))),
                ..Received::of(Object::Other)
            }),
            Value::Type(_) | Value::Structure(..) | Value::Distributions(..) => {
                SessionValue::Other(Received {
                    text: self.printed_kind().map(str::to_string),
                    ..Received::of(Object::Other)
                })
            }
        }
    }
}

impl Session {
    /// `width -> text`: the values that the session holds as the command `:values` prints
    /// them: a line for each name, in the order in which each was first bound, with the
    /// type of its value and its size or the value, cut to `width` characters of the
    /// terminal. A session without values gives a sentence that says so.
    pub fn values(&self, width: usize) -> String {
        let widest = self.names().map(display_width).max();
        let Some(widest) = widest else {
            return "No name holds a value yet.\n  Suggestion: give one a value, such as \
                    `labs = read_table(\"labs.csv\")`\n"
                .to_string();
        };
        let line = |(name, value): (&str, &Value)| {
            let pad = " ".repeat(widest - display_width(name));
            cut_text(&[name, &pad, "  ", &value.line()].concat(), width) + "\n"
        };
        self.bindings().map(line).collect()
    }
}

/// The notation of the type of the constant `l`; `None` for `missing`, which states
/// no kind.
fn kind_of(l: &Logic) -> Option<String> {
    let l = literal(l).filter(|l| *l != Literal::Null)?;
    let ty = constant_type(LiteralRef::new(&l), true)?;
    Some(held_notation(&ty, SYNTAX))
}

/// `value -> type`: the type of `x` in one line, in the notation of the core:
/// `integer`, `list of character`, `table`, or the name of a table's declared type,
/// `labkit::Visits`. A list of several kinds names each.
pub(crate) fn type_of(x: &Value) -> String {
    match x {
        Value::Table(t) if t.table_type().is_raven() => "table".to_string(),
        Value::Table(t) => t.table_type().name().to_string(),
        Value::Rule(_) => "rule".to_string(),
        Value::Type(_) => "type".to_string(),
        Value::Structure(..) => "structure".to_string(),
        Value::Distributions(..) => crate::call::DISTRIBUTION.to_string(),
        Value::Unknown => String::new(),
        Value::Constant(Logic::Null) => "missing".to_string(),
        Value::Constant(l) => match l {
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
                    (_, true) => list_notation(&["missing".to_string()]),
                    _ => list_notation(&kinds),
                }
            }
            l => kind_of(l).unwrap_or_else(|| "missing".to_string()),
        },
    }
}

/// `(value, head, width) -> text`: the structure of `x`: of a table, a line for each
/// column with its type and its first `head` cells; of any other value, one line with
/// its type and its first `head` values.
fn structure(x: &Value, head: usize, width: usize) -> Text {
    let options = LayoutOptions::default()
        .inspect(true)
        .head(head)
        .width(width)
        .syntax(SYNTAX);
    let (items, length) = match x {
        Value::Table(t) => return t.layout(&options),
        Value::Constant(Logic::Array(items)) => (&items[..], Some(items.len()).filter(|n| *n > 0)),
        Value::Constant(l) if *l != Logic::Null => (std::slice::from_ref(l), None),
        Value::Rule(r) => (std::slice::from_ref(&r.invariant), None),
        _ => (&[][..], None),
    };
    let first: Vec<String> = items.iter().take(head).map(text).collect();
    layout_items(&type_of(x), &first, length, &options)
}

/// The rows and the columns of `t`: `212 rows, 9 columns`.
fn extent(t: &Table) -> String {
    let rows = pluralize(t.rows() as u64, "row", "rows");
    format!("{rows}, {}", columns_count(t))
}

/// The number of the columns of `t`: `9 columns`.
fn columns_count(t: &Table) -> String {
    pluralize(t.columns().len() as u64, "column", "columns")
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

#[cfg(test)]
mod tests {
    use crate::{Session, Transcript};

    #[test]
    fn each_name_has_a_line_with_its_type_and_its_value() {
        let mut session = Session::new();
        assert!(session.values(80).starts_with("No name holds a value yet."));
        let place = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files");
        let text = format!(
            "labs = read_table(\"{place}/labs.csv\")\n\
             cutoff = 9\n\
             sites = [\"north\", \"east\"]\n\
             gone = []\n\
             note = \"a\\tb\\u{{1b}}[1m\"\n\
             kind = type_of(labs)\n\
             shape = inspect(labs)\n\
             cutoff = 10.5\n"
        );
        let ran = session.run(&text, &mut Transcript::default());
        ran.unwrap_or_else(|f| panic!("{}", f.error.headline));
        assert_eq!(
            session.values(80),
            "labs    table, 8 rows × 5 columns\n\
             cutoff  double, 10.5\n\
             sites   list of character, 2 values\n\
             gone    empty list\n\
             note    character, \"a\\tb\\u{1b}[1m\"\n\
             kind    type, table\n\
             shape   structure\n"
        );
        assert!(session.values(20).starts_with("labs    table, 8 ...\n"));
    }
}
