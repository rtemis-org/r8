//! The values that a session holds.

use std::borrow::Cow;
use std::collections::HashMap;
use std::sync::Arc;

use rtemis_r8::chart::Chart;
use rtemis_r8::diagnostic::{Object, Received};
use rtemis_r8::ir::build::{self, constant_type};
use rtemis_r8::ir::notation::held_notation;
use rtemis_r8::ir::{Double, Literal, LiteralRef, Logic, ParamDef, RuleDef};
use rtemis_r8::layout::{LayoutOptions, display_width, layout_field, layout_items, number};
use rtemis_r8::message::{cut_text, group_digits, pluralize};
use rtemis_r8::rules::text::text;
use rtemis_r8::rules::{Fault, NoLookup, Part, SessionValue, mixed_items};
use rtemis_r8::table::view::{self, extent};
use rtemis_r8::text::{Role, Text, encode_plain, span_text};
use rtemis_r8::value::{Cell, OwnedDirectory, OwnedFile};
use rtemis_r8_run::tables::{Entries, constant_of_cell};

use crate::complete::{bare, columns_of};
use crate::session::{SYNTAX, Session};
use crate::workflow::{DeclaredWorkflow, default_text};

/// What a print shows in place of a sensitive value.
const HIDDEN: &str = "<sensitive>";

/// The items up to which a print shows an array whole.
const ITEMS: usize = 100;

/// The rows up to which a print shows a table whole.
const ROWS: usize = 20;

/// A table, as the core holds it.
pub use rtemis_r8::table::owned::Table;
use rtemis_r8::table::owned::{ArrayValue, Distributions, OwnedColumn, OwnedView};

/// A value that a statement gives, and that a name of a session holds.
#[derive(Debug, Clone)]
#[non_exhaustive]
pub enum Value {
    /// One constant, as an expression holds it, or the list of constants of an argument.
    /// `missing`, `[]`, and `[missing]` state no type, and stand here as well.
    Constant(Logic),
    /// An array, whose items have one type, or one missing value with its type, as
    /// `missing + 1` gives it. A clone shares the items.
    Typed(ArrayValue),
    /// A rule.
    Rule(Box<RuleDef>),
    /// Named calculations, as `calcs()` keeps them. A clone shares them.
    Calculations(Arc<Entries>),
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
    /// A chart, which a host draws or shows as its one line.
    Chart(Chart),
    /// A file, as `File()` gives it from one read of its contents.
    File(Arc<OwnedFile>),
    /// A directory with the files in it, as `Directory()` gives it.
    Directory(Arc<OwnedDirectory>),
    /// A workflow that the session declared.
    Workflow(Box<DeclaredWorkflow>),
    /// A value that only a run gives, such as the table of a file, in a session that
    /// follows a text ([`Session::follow()`]). No session that runs one holds it.
    Unknown,
}

impl Value {
    /// What the value itself says that it is, wherever it goes: the `description` of a rule.
    pub(crate) fn description(&self) -> Option<&str> {
        match self {
            Value::Rule(r) => r.description.as_deref(),
            _ => None,
        }
    }

    /// The value in r8's text, as a prompt prints it: `10`, `["a", "b"]`, or
    /// `rule(age >= 18)`.
    pub fn text(&self) -> String {
        match self {
            Value::Constant(l) => text(l),
            Value::Typed(x) if x.is_sensitive() => HIDDEN.to_string(),
            Value::Typed(x) => text(&logic(x, usize::MAX)),
            Value::Rule(r) => rule_call(r),
            Value::Calculations(kept) => format!("calcs({{{}}})", entry_texts(kept).join(", ")),
            Value::Table(_)
            | Value::Structure(..)
            | Value::Distributions(..)
            | Value::File(_)
            | Value::Directory(_)
            | Value::Workflow(_) => encode_plain(&self.layout(80)),
            Value::Type(t) => t.clone(),
            Value::Chart(c) => c.to_string(),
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
            Value::File(_) | Value::Directory(_) => {
                file_layout(self, &LayoutOptions::default().width(width).syntax(SYNTAX))
            }
            Value::Workflow(w) => w.held.text(&defaults(w), true, SYNTAX, width),
            Value::Unknown => Text::default(),
            Value::Typed(x) if !x.is_sensitive() && x.cells().len() > ITEMS => {
                let first = text(&logic(x, ITEMS));
                let count = pluralize(x.cells().len() as u64, "value", "values");
                let first = first.strip_suffix(']').unwrap_or(&first);
                span_text(&format!("{first}, ...]\n{count}"), Role::Scalar)
            }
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
            Value::Typed(x) if x.is_array() => pluralize(x.cells().len() as u64, "value", "values"),
            Value::Table(t) => extent(t),
            Value::Structure(..) | Value::Distributions(..) => type_of(self),
            Value::File(_) | Value::Directory(_) => {
                let text = self.text();
                text.split_once(' ').map_or("", |(_, x)| x).to_string()
            }
            Value::Workflow(w) => {
                let steps = pluralize(w.held.def().steps.len() as u64, "step", "steps");
                format!("workflow, {steps}")
            }
            _ => self.text(),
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
    /// `table, 8 rows × 5 columns`, `Array<string>, 2 values`, `double, 10`.
    pub fn line(&self) -> String {
        let of = type_of(self);
        let more = match self {
            Value::Table(t) => return view::line(t),
            Value::Workflow(_) => return self.summary(),
            Value::Constant(Logic::Array(items)) if items.is_empty() => return of,
            Value::Constant(Logic::Null) | Value::Structure(..) | Value::Distributions(..) => {
                return of;
            }
            _ => self.summary(),
        };
        [of, more].join(", ")
    }

    /// The type of the value, with the size of a table or a list or the value itself, for a
    /// label beside a line of a script.
    pub fn type_label(&self) -> TypeLabel {
        /// The most characters of a value.
        const WIDTH: usize = 24;
        let detail = match self {
            Value::Table(t) => return TypeLabel::of_table(type_of(self), Some(t.rows()), Some(t)),
            Value::Workflow(w) => pluralize(w.held.def().steps.len() as u64, "step", "steps"),
            Value::Constant(Logic::Array(items)) if items.is_empty() => String::new(),
            Value::Constant(Logic::Null)
            | Value::Structure(..)
            | Value::Distributions(..)
            | Value::Chart(_)
            | Value::Unknown => String::new(),
            _ => match self.constant().as_deref() {
                // At most 7 significant digits. The console prints the whole number.
                Some(Logic::Double(x)) => number(x.get()),
                _ => cut_text(&self.summary(), WIDTH),
            },
        };
        TypeLabel {
            type_name: type_of(self),
            detail,
        }
    }

    /// What a message calls a file, a directory, a workflow, a chart, and the answer of
    /// `type_of()`, `inspect()`, or
    /// `distribution()`, which no function of tables and no calculation takes; `None` for every other value.
    pub(crate) fn printed_kind(&self) -> Option<&'static str> {
        match self {
            Value::Type(_) => Some("a type"),
            Value::Structure(..) => Some("a structure"),
            Value::Distributions(..) => Some("a distribution"),
            Value::Chart(_) => Some("a chart"),
            Value::File(_) => Some("a file"),
            Value::Directory(_) => Some("a directory"),
            Value::Workflow(_) => Some("a workflow"),
            Value::Calculations(_) => Some("calculations"),
            _ => None,
        }
    }

    /// The value as an expression reads it by `@name`.
    pub(crate) fn in_expression(&self) -> SessionValue {
        match self {
            Value::Constant(l) => SessionValue::Constant(l.clone()),
            Value::Typed(x) if x.is_sensitive() => SessionValue::Other(Received {
                text: Some("a sensitive value".to_string()),
                ..Received::of(Object::Other)
            }),
            Value::Typed(x) => SessionValue::Constant(logic(x, usize::MAX)),
            Value::Rule(r) => SessionValue::Rule(r.clone()),
            Value::Unknown => SessionValue::Constant(Logic::Null),
            Value::Table(t) => SessionValue::Other(Received {
                text: Some(format!("a table of {}", extent(t).replace(" × ", " and "))),
                ..Received::of(Object::Other)
            }),
            Value::Type(_)
            | Value::Structure(..)
            | Value::Distributions(..)
            | Value::Calculations(_)
            | Value::Chart(_)
            | Value::File(_)
            | Value::Directory(_)
            | Value::Workflow(_) => SessionValue::Other(Received {
                text: self.printed_kind().map(str::to_string),
                ..Received::of(Object::Other)
            }),
        }
    }
}

impl Value {
    /// Whether no print and no message shows the value: an array or one value calculated
    /// from a sensitive column.
    pub(crate) fn is_sensitive(&self) -> bool {
        matches!(self, Value::Typed(x) if x.is_sensitive())
    }

    /// The value as the condition of a `filter()` reads it by `@name`, a sensitive one too,
    /// which only decides there which rows stay.
    pub(crate) fn in_condition(&self) -> SessionValue {
        match self {
            Value::Typed(x) => SessionValue::Constant(logic(x, usize::MAX)),
            value => value.in_expression(),
        }
    }

    /// `value -> constant`: the constant, or the list of constants, as an expression and
    /// an argument read it; `None` for a value of another kind, and for a sensitive one,
    /// whose mark a constant would lose. A missing value states no type there.
    pub(crate) fn constant(&self) -> Option<Cow<'_, Logic>> {
        Some(match self {
            Value::Constant(l) => Cow::Borrowed(l),
            Value::Typed(x) if !x.is_sensitive() => Cow::Owned(logic(x, usize::MAX)),
            _ => return None,
        })
    }

    /// The value with an array or a missing value as [`Value::constant()`] gives it; a
    /// sensitive one as it is.
    pub(crate) fn into_constant(self) -> Value {
        match self {
            Value::Typed(x) if !x.is_sensitive() => Value::Constant(logic(&x, usize::MAX)),
            value => value,
        }
    }

    /// Whether [`Value::constant()`] gives one.
    pub(crate) fn is_constant(&self) -> bool {
        matches!(self, Value::Constant(_) | Value::Typed(_))
    }

    /// `items -> array`: the value of a list of the text, whose items are one constant
    /// each. An array of whole numbers and doubles is one of doubles, and a missing item
    /// takes the type of the others. A list in which no item states a type stays a
    /// constant. The refusal of an item that has another type than the first one, by its
    /// position.
    pub(crate) fn of_items(items: &[Value]) -> Result<Value, (usize, Box<Fault>)> {
        let constant = |x: &Value| match x.in_condition() {
            SessionValue::Constant(l) => l,
            _ => Logic::Null,
        };
        let is_sensitive = items.iter().any(Value::is_sensitive);
        let mut typed: Vec<Logic> = items.iter().map(constant).collect();
        // A missing item with a type enters the check, and the choice of the array's
        // type, by a value of its type after the last item.
        let mut positions: Vec<usize> = (0..items.len()).collect();
        for (i, item) in items.iter().enumerate() {
            if let Value::Typed(x) = item {
                typed.push(of_type(x.cells()));
                positions.push(i);
            }
        }
        if let Some((at, mut fault)) = mixed_items(&typed) {
            typed.truncate(items.len());
            if let Fault::Wrong { subject, .. } = &mut fault {
                let written = subject.0.iter_mut().find_map(|p| match p {
                    Part::Expr(e) => Some(e),
                    _ => None,
                });
                written
                    .into_iter()
                    .for_each(|e| **e = Logic::Array(std::mem::take(&mut typed).into()));
            }
            return Err((positions[at], Box::new(fault)));
        }
        let made = Logic::array(typed.into());
        Ok(match ArrayValue::of_literal(&made) {
            Some(x) => {
                let items = x.cells().slice(0..items.len());
                Value::Typed(ArrayValue::array(items).with_sensitive(is_sensitive))
            }
            None => Value::Constant(made),
        })
    }
}

/// The value `x`, an array by its first `count` items, as an expression holds it. An
/// infinite number and `NaN`, which no constant of a rule holds, are values.
fn logic(x: &ArrayValue, count: usize) -> Logic {
    let cell = |x: &OwnedColumn, i: usize| match (constant_of_cell(x, i), x) {
        (Some(x), _) => x,
        (None, OwnedColumn::Double(x)) => Logic::Double(Double::value(x[i])),
        (None, _) => unreachable!(),
    };
    let cells = x.cells();
    match x.is_array() {
        false => cell(cells, 0),
        true => Logic::Array(
            (0..count.min(cells.len()))
                .map(|i| cell(cells, i))
                .collect(),
        ),
    }
}

/// A constant of the type of `x`.
fn of_type(x: &OwnedColumn) -> Logic {
    match x {
        OwnedColumn::Logical(_) => Logic::Bool(false),
        OwnedColumn::Integer(_) => Logic::Integer(0),
        OwnedColumn::Double(_) => Logic::Double(Double::value(0.0)),
        _ => Logic::String("".into()),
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

/// The default of each parameter of `w` that has one, by name.
fn defaults(w: &DeclaredWorkflow) -> HashMap<String, String> {
    let default = |p: &ParamDef| match p {
        ParamDef::Full(d) => Some((d.name.clone(), default_text(d)?)),
        ParamDef::Name(_) => None,
    };
    w.held.def().params.iter().filter_map(default).collect()
}

/// `rule -> text`: the call that gives the rule: `rule(dilution > 1, when = crp > 200)`.
fn rule_call(r: &RuleDef) -> String {
    let string = |s: &str| text(&Logic::String(s.into()));
    let named = [
        ("when", r.when.as_ref().map(text)),
        ("description", r.description.as_deref().map(string)),
        ("id", r.id.as_ref().map(|id| string(id.as_str()))),
    ];
    let mut out = format!("rule({}", text(&r.invariant));
    for (name, value) in named {
        if let Some(value) = value {
            out += &format!(", {name} = {value}");
        }
    }
    out + ")"
}

/// The text of each of the calculations `kept`: `mean_crp: mean(crp)`.
fn entry_texts(kept: &Entries) -> Vec<String> {
    let entry = |(name, l): &(Option<Box<str>>, Logic)| match name {
        Some(name) => format!("{}: {}", bare(name), text(l)),
        None => text(l),
    };
    kept.iter().map(entry).collect()
}

/// The notation of the type of the constant `l`; `None` for `missing`, which states
/// no kind.
fn kind_of(l: &Logic) -> Option<String> {
    let l = literal(l).filter(Literal::is_value)?;
    let ty = constant_type(LiteralRef::new(&l), true)?;
    Some(held_notation(&ty, SYNTAX))
}

/// `value -> type`: the type of `x` in one line, in the notation of the core:
/// `integer`, `Array<string>`, `table`, or the name of a table's declared type,
/// `labkit::Visits`.
pub(crate) fn type_of(x: &Value) -> String {
    match x {
        Value::Table(t) if t.table_type().is_raven() => "table".to_string(),
        Value::Table(t) => t.table_type().name().to_string(),
        Value::Rule(_) => "rule".to_string(),
        Value::Calculations(_) => "calculations".to_string(),
        Value::Type(_) => "type".to_string(),
        Value::Structure(..) => "structure".to_string(),
        Value::Distributions(..) => crate::call::DISTRIBUTION.to_string(),
        Value::Chart(_) => "chart".to_string(),
        Value::File(_) => "File".to_string(),
        Value::Directory(_) => "Directory".to_string(),
        Value::Workflow(_) => "workflow".to_string(),
        Value::Unknown => String::new(),
        Value::Constant(Logic::Null) => "missing".to_string(),
        Value::Typed(x) => {
            let kind = kind_of(&of_type(x.cells())).unwrap_or_default();
            match x.is_array() {
                false => kind,
                true => format!("Array<{kind}>"),
            }
        }
        Value::Constant(l) => match l {
            Logic::Array(items) if items.is_empty() => "empty array".to_string(),
            Logic::Array(_) => "array of missing values".to_string(),
            l => kind_of(l).unwrap_or_else(|| "missing".to_string()),
        },
    }
}

/// `(value, head, width) -> text`: the structure of `of`: of a table, a line for each
/// column with its type and its first `head` cells; of any other value, one line with
/// its type and its first `head` values.
fn structure(of: &Value, head: usize, width: usize) -> Text {
    let options = LayoutOptions::default()
        .inspect(true)
        .head(head)
        .width(width)
        .syntax(SYNTAX);
    let shown;
    let (items, length) = match of {
        Value::Table(t) => return t.layout(&options),
        Value::File(_) | Value::Directory(_) => return file_layout(of, &options),
        Value::Calculations(kept) => {
            let first = &entry_texts(kept)[..kept.len().min(head)];
            return layout_items(&type_of(of), first, Some(kept.len()), &options);
        }
        Value::Constant(Logic::Array(items)) => (&items[..], Some(items.len()).filter(|n| *n > 0)),
        Value::Typed(x) if x.is_sensitive() => {
            let length = x.is_array().then(|| x.cells().len());
            return layout_items(&type_of(of), &[HIDDEN.to_string()], length, &options);
        }
        Value::Typed(x) => {
            shown = logic(x, head);
            match &shown {
                Logic::Array(items) => (&items[..], Some(x.cells().len())),
                one => (std::slice::from_ref(one), None),
            }
        }
        Value::Constant(l) if *l != Logic::Null => (std::slice::from_ref(l), None),
        Value::Rule(r) => (std::slice::from_ref(&r.invariant), None),
        _ => (&[][..], None),
    };
    let first: Vec<String> = items.iter().take(head).map(text).collect();
    layout_items(&type_of(of), &first, length, &options)
}

/// The line of a file or of a directory as the core lays it out: its type, its name, and
/// the size of its contents.
fn file_layout(x: &Value, options: &LayoutOptions) -> Text {
    let (ty, cell) = match x {
        Value::File(x) => (build::file(None, Vec::new()), Cell::File(x.clone())),
        Value::Directory(x) => (build::directory(Vec::new()), Cell::Directory(x.clone())),
        _ => return Text::default(),
    };
    let ty = ty.expect("a type without a requirement");
    layout_field(
        &ty,
        OwnedView::of(&cell),
        &NoLookup,
        options,
        &mut |_, _, _| None,
    )
}

/// The type of a value in two parts, for a label that shows them apart: `table` and
/// `344 × 8`, `double` and `43.9`, `Array<string>` and `2 values`.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct TypeLabel {
    /// The type, in the words of `type_of()`.
    pub type_name: String,
    /// The size of a table, its rows and then its columns, the size of a list, or the
    /// value itself. Empty where the type says all.
    pub detail: String,
}

impl TypeLabel {
    /// The label of a table, with `?` for a size that only a run tells.
    pub(crate) fn of_table(type_name: String, rows: Option<usize>, table: Option<&Table>) -> Self {
        let size = |n: Option<usize>| n.map_or("?".into(), |n| group_digits(n as u64));
        let columns = table.map(|t| t.columns().len());
        TypeLabel {
            type_name,
            detail: [size(rows), " × ".into(), size(columns)].concat(),
        }
    }
}

/// The number of the columns of `t`: `9 columns`.
pub(crate) fn columns_count(t: &Table) -> String {
    pluralize(t.columns().len() as u64, "column", "columns")
}

/// Whether `l` is one constant, no list.
pub(crate) fn is_scalar(l: &Logic) -> bool {
    matches!(
        l,
        Logic::Null | Logic::Bool(_) | Logic::Integer(_) | Logic::Double(_) | Logic::String(_)
    )
}

/// The constant `l`, or the list of constants, as an argument of a declared
/// type holds it; `None` for an expression.
pub(crate) fn literal(l: &Logic) -> Option<Literal> {
    Some(match l {
        Logic::Null => Literal::Missing,
        Logic::Bool(b) => Literal::Logical(*b),
        Logic::Integer(i) => Literal::Integer(*i),
        Logic::Double(x) => Literal::Double(*x),
        Logic::String(s) => Literal::Character(s.as_ref().into()),
        Logic::Array(items) => Literal::List(items.iter().map(literal).collect::<Option<_>>()?),
        Logic::Path(_)
        | Logic::Call { .. }
        | Logic::Closure(_)
        | Logic::Element(_)
        | Logic::Source(_) => return None,
    })
}

#[cfg(test)]
mod tests {
    use rtemis_r8::rules::SessionValue;
    use rtemis_r8::table::owned::{ArrayValue, OwnedColumn};

    use super::{Value, literal, structure};
    use crate::{Session, Transcript};

    /// Each form in which a value leaves the session, of a sensitive array and of one sensitive
    /// value: its text, its lines, its structure, and the constant that a call reads.
    #[test]
    fn no_form_of_a_sensitive_value_shows_it() {
        let items = OwnedColumn::Double(vec![61.1875, 41.5].into());
        let array = ArrayValue::array(items).with_sensitive(true);
        let first = array.item(0).expect("an item");
        for value in [Value::Typed(array), Value::Typed(first)] {
            let mut session = Session::new();
            session.give("m", value.clone());
            let shown = [
                value.text(),
                value.layout(80).to_string(),
                value.layout_with(80, true).to_string(),
                value.summary(),
                value.line(),
                value.type_label().detail,
                value.columns_text(5).unwrap_or_default(),
                structure(&value, 5, 80).to_string(),
                session.values(80),
                format!("{:?}", value.constant().and_then(|l| literal(&l))),
                match value.in_expression() {
                    SessionValue::Other(x) => x.text.unwrap_or_default(),
                    _ => panic!("a constant"),
                },
            ];
            for text in shown {
                assert!(!text.contains("61") && !text.contains("41"), "{text}");
            }
            assert!(value.clone().into_constant().is_sensitive());
            let list = Value::of_items(&[value.clone(), value.clone()]);
            if !matches!(&value, Value::Typed(x) if x.is_array()) {
                assert!(list.expect("an array").is_sensitive());
            }
        }
    }

    #[test]
    fn each_name_has_a_line_with_its_type_and_its_value() {
        let mut session = Session::new();
        assert!(session.values(80).starts_with("No name holds a value yet."));
        let place =
            crate::tests::path_text(concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files"));
        let text = format!(
            "labs = read_table(\"{place}/labs.csv\")\n\
             cutoff = 9\n\
             sites = [\"north\", \"east\"]\n\
             gone = missing + 1.5\n\
             note = \"a\\tb\\u{{1b}}[1m\"\n\
             kind = type_of(labs)\n\
             shape = inspect(labs)\n\
             cutoff = 10.5\n\
             third = 10 / 3\n"
        );
        let ran = session.run(&text, &mut Transcript::default());
        ran.unwrap_or_else(|f| panic!("{}", f.error.headline));
        assert_eq!(
            session.values(80),
            "labs    table, 8 rows × 5 columns\n\
             cutoff  double, 10.5\n\
             sites   Array<string>, 2 values\n\
             gone    double, missing\n\
             note    string, \"a\\tb\\u{1b}[1m\"\n\
             kind    type, table\n\
             shape   structure\n\
             third   double, 3.3333333333333335\n"
        );
        let labels = session.bindings().map(|(_, v)| v.type_label());
        let labels: Vec<_> = labels.map(|l| [l.type_name, l.detail].join("|")).collect();
        let expected = [
            "table|8 × 5",
            "double|10.5",
            "Array<string>|2 values",
            "double|missing",
            "string|\"a\\tb\\u{1b}[1m\"",
            "type|table",
            "structure|",
            "double|3.333333",
        ];
        assert_eq!(labels, expected);
        assert!(session.values(20).starts_with("labs    table, 8 ...\n"));
    }
}
