//! The print of a dry run's changes, a value of `R8::Changes`
//! (`r8dry_run()` in R): a header of the call, the rows before and after,
//! and the count of the columns by change; a grid of the columns that change,
//! each type in its short notation ([`crate::layout::short_notation`]); and
//! a line for each `each()` of the call, each fact that changes, and each
//! part of a join, an unpivot, and a pivot. A part without content writes no
//! line.
//!
//! [`text_of()`] reads the value through [`Access`] and composes its text, so
//! every host prints one value the same way: R's binding passes its view of
//! the value and the declarations of R8's types, and Python's binding would
//! pass its own view of the same value with the same declarations and its
//! options of a print ([`LayoutOptions`]).

use std::borrow::Cow;

use crate::access::{Access, absent_at};
use crate::ir::{FieldDef, FieldType, TypeDef};
use crate::layout::{
    ALL_ROWS, CUT_FLOOR, END_ROWS, GridColumn, LayoutOptions, TableStyle, box_lines, cut,
    display_width, narrow_widths, number, plain_lines, quote, short_notation,
};
use crate::message::group_digits;
use crate::name::QualifiedName;
use crate::problem::Neutral;
use crate::rules::{MissingRows, TypeLookup};
use crate::text::{Line, Role, Span, Text};

/// A column of the call's table, or one that its result adds, as
/// `R8::ChangedColumns` holds it.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ColumnChange {
    /// The table that holds the column before: `"x"`, `"y"` for the second
    /// table of a join, `None` for a column added.
    pub table: Option<String>,
    /// Its name before, `None` for a column added.
    pub column: Option<String>,
    /// Its name after, `None` for a column that the result does not hold.
    pub to: Option<String>,
    /// What the call does to it, as `R8::ChangedColumns` names it.
    pub change: String,
    /// Its type before, as its notation.
    pub ty: Option<String>,
    /// Its type after, as its notation.
    pub ty_to: Option<String>,
}

/// A column that an `each()` of the call considers, as `R8::Selections`
/// holds it.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Selection {
    /// The position of the call's entry that holds the `each()`, `None` for
    /// one selection.
    pub entry: Option<i64>,
    /// The `each()` as written.
    pub each: String,
    /// The column.
    pub column: String,
    /// The `each()` selects it.
    pub selected: bool,
    /// The argument of `each()` that leaves it out, or `"key"`.
    pub left_out: Option<String>,
}

/// A fact of a column that the call changes, as `R8::ChangedFacts` holds it.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct FactChange {
    /// The column.
    pub column: String,
    /// The fact, by its name ([`crate::table::facts::Fact::name()`]).
    pub fact: String,
    /// The fact before, `None` for none.
    pub from: Option<String>,
    /// The fact after, `None` for none.
    pub to: Option<String>,
}

/// A rule of a table of the call, and whether the result keeps it, as
/// `R8::JoinRules` and `R8::KeptRules` hold it.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct RuleKept {
    /// The table that holds the rule, `"x"` or `"y"`, `None` for the one
    /// table of a reshape.
    pub table: Option<String>,
    /// Its position among the rules of its table, in the host's convention
    /// as the value holds it: from 1 in R.
    pub position: i64,
    /// Its ID.
    pub id: Option<String>,
    /// The result keeps it.
    pub kept: bool,
    /// Its ID in the result.
    pub id_to: Option<String>,
    /// The position of the rule of `x` as which the result holds it, as
    /// `position` counts.
    pub equal_to: Option<i64>,
}

/// A key of a join, as `R8::JoinKeys` holds it.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct JoinKey {
    /// The key of `x`.
    pub x: String,
    /// The key of `y` that it pairs with.
    pub y: String,
    /// The type of the key of `x`, as its notation.
    pub type_x: String,
    /// The type of the key of `y`, as its notation.
    pub type_y: String,
}

/// What a join would give, as `R8::JoinChanges` holds it.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct JoinPart {
    /// The keys.
    pub keys: Vec<JoinKey>,
    /// The keys are the names that both tables share.
    pub by_default: bool,
    /// The rows of `y`.
    pub rows_y: i64,
    /// The rows of `x` that match no row of `y`.
    pub x_unmatched: i64,
    /// The rows of `x` that match two or more rows of `y`.
    pub x_several: i64,
    /// The rows of `y` that no row of `x` matches.
    pub y_unmatched: i64,
    /// The rows of `y` that two or more rows of `x` match.
    pub y_several: i64,
    /// The strictest relationship that the matches satisfy.
    pub relationship_found: String,
    /// The qualified name of the result's type.
    pub result_type: String,
    /// The rules of both tables.
    pub rules: Vec<RuleKept>,
    /// The ordered match of an as-of or an overlap join.
    pub ordered: Option<OrderedPart>,
}

/// The ordered match of an as-of or an overlap join, as
/// `R8::OrderedJoinChanges` holds it.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct OrderedPart {
    /// The match, as the plan labels it.
    pub condition: String,
    /// The greatest distance of an as-of match, as the call gives it.
    pub max_distance: Option<String>,
    /// The rows of `x` that match no row for a missing ordered value.
    pub x_missing: i64,
    /// The rows of `y` that no row matches for a missing ordered value.
    pub y_missing: i64,
}

/// What an unpivot would give, as `R8::UnpivotChanges` holds it.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct UnpivotPart {
    /// The levels of the names column.
    pub levels: Vec<String>,
    /// The rules of `x`.
    pub rules: Vec<RuleKept>,
}

/// What a pivot would give, as `R8::PivotChanges` holds it.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct PivotPart {
    /// The names, in order.
    pub names: Vec<String>,
    /// The cells of the result's rows and names.
    pub cells: f64,
    /// The cells that no row gives.
    pub cells_absent: f64,
    /// The call took its id columns by default.
    pub by_default: bool,
    /// The rules of `x`.
    pub rules: Vec<RuleKept>,
}

/// What a call of a table function would change, as `R8::Changes` holds
/// it.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Changes {
    /// The call's text.
    pub call: String,
    /// The table's rows.
    pub rows: i64,
    /// The result's rows, `None` where the dry run does not count them.
    pub rows_after: Option<i64>,
    /// Each column of the table, then each column that the result adds.
    pub columns: Vec<ColumnChange>,
    /// The columns that each `each()` of the call considers.
    pub selections: Vec<Selection>,
    /// The facts that the call changes.
    pub facts: Vec<FactChange>,
    /// The rows that a filter would leave out because its condition is missing
    /// in them, each column without the number of its rows.
    pub filter: Option<MissingRows>,
    /// What a join would give.
    pub join: Option<JoinPart>,
    /// What an unpivot would give.
    pub unpivot: Option<UnpivotPart>,
    /// What a pivot would give.
    pub pivot: Option<PivotPart>,
}

/// The text of the value `v` of `R8::Changes`, named `ty`, whose declarations
/// `lookup` holds ([`read`], [`text`]); `None` where `v` does not read as a
/// value of it.
pub fn text_of<'a, A: Access<'a>>(
    v: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
) -> Option<Text> {
    read(v, ty, lookup).map(|c| text(&c, ty, options))
}

/// The members of a value of a struct type and their declarations.
struct Members<'l, A> {
    v: A,
    fields: &'l [FieldDef],
    lookup: &'l dyn TypeLookup,
}

impl<'a, 'l, A: Access<'a>> Members<'l, A> {
    /// The members of `v`, a value of the struct type `ty`.
    fn of(v: A, ty: &QualifiedName, lookup: &'l dyn TypeLookup) -> Option<Self> {
        match lookup.find(ty)? {
            TypeDef::Struct(s) => Some(Members {
                v,
                fields: &s.fields,
                lookup,
            }),
            _ => None,
        }
    }

    /// The member `name` and its type, `None` where it is absent; an
    /// optional type is given as its inner type.
    fn get(&self, name: &str) -> Option<(&'l FieldType, A)> {
        let (i, f) = self
            .fields
            .iter()
            .enumerate()
            .find(|(_, f)| f.name.as_str() == name)?;
        let x = self.v.member_at(i, name);
        if absent_at(x, &f.ty) {
            return None;
        }
        let ty = match &f.ty {
            FieldType::Option { inner } => inner.as_ref(),
            other => other,
        };
        Some((ty, x))
    }

    /// The member `name`, a string.
    fn text(&self, name: &str) -> Option<String> {
        let (_, x) = self.get(name)?;
        x.character().ok().map(Cow::into_owned)
    }

    /// The member `name`, an integer.
    fn integer(&self, name: &str) -> Option<i64> {
        let (_, x) = self.get(name)?;
        x.integer().ok()
    }

    /// The member `name`, a double.
    fn double(&self, name: &str) -> Option<f64> {
        let (_, x) = self.get(name)?;
        x.double().ok()
    }

    /// The member `name`, a logical.
    fn logical(&self, name: &str) -> Option<bool> {
        let (_, x) = self.get(name)?;
        x.logical().ok()
    }

    /// The items of the member `name`, a vector of strings.
    fn texts(&self, name: &str) -> Option<Vec<String>> {
        let (ty, x) = self.get(name)?;
        let FieldType::Vec { element, .. } = ty else {
            return None;
        };
        let n = x.vec(element).ok()?;
        let mut out = Vec::with_capacity(n);
        x.each_character(n, |_, r| {
            out.push(r.ok().flatten().map(Cow::into_owned).unwrap_or_default())
        });
        Some(out)
    }

    /// The member `name`, a value of a named struct type.
    fn nested(&self, name: &str) -> Option<Members<'l, A>> {
        let (ty, x) = self.get(name)?;
        let FieldType::Named { name } = ty else {
            return None;
        };
        Members::of(x, name, self.lookup)
    }

    /// The member `name`, a value of a named table type.
    fn table(&self, name: &str) -> Option<Columns<'a, A>> {
        let (ty, x) = self.get(name)?;
        let FieldType::Named { name } = ty else {
            return None;
        };
        let Some(TypeDef::Table(def)) = self.lookup.find(name) else {
            return None;
        };
        let t = x.table(&def.columns, def.open).ok()?;
        Some(Columns {
            rows: t.rows as usize,
            columns: t.columns,
        })
    }
}

/// The columns of a table member, read by name.
struct Columns<'a, A> {
    rows: usize,
    columns: Vec<(Cow<'a, str>, A)>,
}

impl<'a, A: Access<'a>> Columns<'a, A> {
    /// The cells of the column `name`.
    fn cells(&self, name: &str) -> Option<A> {
        self.columns
            .iter()
            .find(|(n, _)| n.as_ref() == name)
            .map(|(_, c)| *c)
    }

    /// The cells of the column `name`, a column of strings; `None` for a
    /// missing cell, and for each cell of a column that the table lacks.
    fn texts(&self, name: &str) -> Vec<Option<String>> {
        let mut out = vec![None; self.rows];
        if let Some(c) = self.cells(name) {
            c.each_character(self.rows, |i, r| {
                out[i] = r.ok().flatten().map(Cow::into_owned)
            });
        }
        out
    }

    /// The cells of the column `name`, integers.
    fn integers(&self, name: &str) -> Vec<Option<i64>> {
        let mut out = vec![None; self.rows];
        if let Some(c) = self.cells(name) {
            c.each_integer(self.rows, |i, r| out[i] = r.ok().flatten());
        }
        out
    }

    /// The cells of the column `name`, logicals, a missing cell `false`.
    fn logicals(&self, name: &str) -> Vec<bool> {
        let mut out = vec![false; self.rows];
        if let Some(c) = self.cells(name) {
            c.each_logical(self.rows, |i, r| out[i] = r.ok().flatten() == Some(true));
        }
        out
    }

    /// The rules of a table of rules, `R8::JoinRules` or `R8::KeptRules`.
    fn rules(&self) -> Vec<RuleKept> {
        let table = self.texts("table");
        let position = self.integers("position");
        let id = self.texts("id");
        let kept = self.logicals("kept");
        let id_to = self.texts("id_to");
        let equal_to = self.integers("equal_to");
        (0..self.rows)
            .map(|i| RuleKept {
                table: table[i].clone(),
                position: position[i].unwrap_or(0),
                id: id[i].clone(),
                kept: kept[i],
                id_to: id_to[i].clone(),
                equal_to: equal_to[i],
            })
            .collect()
    }
}

/// The value `v` of `R8::Changes`, named `ty`, whose declarations `lookup`
/// holds; `None` where `v` does not read as a value of it.
pub fn read<'a, A: Access<'a>>(
    v: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
) -> Option<Changes> {
    let m = Members::of(v, ty, lookup)?;
    let columns = m.table("columns")?;
    let (table, column, to) = (
        columns.texts("table"),
        columns.texts("column"),
        columns.texts("to"),
    );
    let (change, types, types_to) = (
        columns.texts("change"),
        columns.texts("type"),
        columns.texts("type_to"),
    );
    let columns: Vec<ColumnChange> = (0..columns.rows)
        .map(|i| ColumnChange {
            table: table[i].clone(),
            column: column[i].clone(),
            to: to[i].clone(),
            change: change[i].clone().unwrap_or_default(),
            ty: types[i].clone(),
            ty_to: types_to[i].clone(),
        })
        .collect();
    let selections = m.table("selections").map_or_else(Vec::new, |t| {
        let (entry, each, column) = (t.integers("entry"), t.texts("each"), t.texts("column"));
        let (selected, left_out) = (t.logicals("selected"), t.texts("left_out"));
        (0..t.rows)
            .map(|i| Selection {
                entry: entry[i],
                each: each[i].clone().unwrap_or_default(),
                column: column[i].clone().unwrap_or_default(),
                selected: selected[i],
                left_out: left_out[i].clone(),
            })
            .collect()
    });
    let facts = m.table("facts").map_or_else(Vec::new, |t| {
        let (column, fact) = (t.texts("column"), t.texts("fact"));
        let (from, to) = (t.texts("from"), t.texts("to"));
        (0..t.rows)
            .map(|i| FactChange {
                column: column[i].clone().unwrap_or_default(),
                fact: fact[i].clone().unwrap_or_default(),
                from: from[i].clone(),
                to: to[i].clone(),
            })
            .collect()
    });
    let join = m.nested("join").map(|j| {
        let keys = j.table("keys").map_or_else(Vec::new, |t| {
            let (x, y) = (t.texts("x"), t.texts("y"));
            let (type_x, type_y) = (t.texts("type_x"), t.texts("type_y"));
            (0..t.rows)
                .map(|i| JoinKey {
                    x: x[i].clone().unwrap_or_default(),
                    y: y[i].clone().unwrap_or_default(),
                    type_x: type_x[i].clone().unwrap_or_default(),
                    type_y: type_y[i].clone().unwrap_or_default(),
                })
                .collect()
        });
        let n = |name: &str| j.integer(name).unwrap_or(0);
        JoinPart {
            keys,
            by_default: j.logical("by_default").unwrap_or(false),
            rows_y: n("rows_y"),
            x_unmatched: n("x_unmatched"),
            x_several: n("x_several"),
            y_unmatched: n("y_unmatched"),
            y_several: n("y_several"),
            relationship_found: j.text("relationship_found").unwrap_or_default(),
            result_type: j.text("result_type").unwrap_or_default(),
            rules: j.table("rules").map_or_else(Vec::new, |t| t.rules()),
            ordered: j.nested("ordered").map(|o| OrderedPart {
                condition: o.text("condition").unwrap_or_default(),
                max_distance: o.text("max_distance"),
                x_missing: o.integer("x_missing").unwrap_or(0),
                y_missing: o.integer("y_missing").unwrap_or(0),
            }),
        }
    });
    let filter = m.nested("filter").and_then(|f| {
        Some(MissingRows {
            count: u64::try_from(f.integer("rows_missing")?).ok()?,
            columns: f
                .texts("columns")
                .unwrap_or_default()
                .into_iter()
                .map(|c| (c, 0))
                .collect(),
        })
    });
    let unpivot = m.nested("unpivot").map(|u| UnpivotPart {
        levels: u.texts("levels").unwrap_or_default(),
        rules: u.table("rules").map_or_else(Vec::new, |t| t.rules()),
    });
    let pivot = m.nested("pivot").map(|p| PivotPart {
        names: p.texts("names").unwrap_or_default(),
        cells: p.double("cells").unwrap_or(0.0),
        cells_absent: p.double("cells_absent").unwrap_or(0.0),
        by_default: p.logical("by_default").unwrap_or(false),
        rules: p.table("rules").map_or_else(Vec::new, |t| t.rules()),
    });
    Some(Changes {
        call: m.text("call")?,
        rows: m.integer("rows")?,
        rows_after: m.integer("rows_after"),
        columns,
        selections,
        facts,
        filter,
        join,
        unpivot,
        pivot,
    })
}

/// The changes of a column, in the order that the count of the columns
/// lists them: the changes of the columns that the result holds, those of the
/// columns that it leaves, and the columns kept last. A change that the list
/// lacks follows them, in the order of the columns.
const CHANGE_ORDER: [&str; 11] = [
    "renamed", "added", "replaced", "retyped", "merged", "stacked", "names", "spread", "read",
    "dropped", "kept",
];

/// `1 row` or `n rows`, of the noun `what`.
fn of(n: usize, what: &str) -> String {
    format!(
        "{} {what}{}",
        group_digits(n as u64),
        if n == 1 { "" } else { "s" }
    )
}

/// A count of rows, of cells, or of columns as the value holds it.
fn whole(n: i64) -> String {
    if n < 0 {
        n.to_string()
    } else {
        group_digits(n as u64)
    }
}

/// A count held as a double: [`group_digits()`] of a whole number, and the
/// number otherwise.
fn cells_count(x: f64) -> String {
    if x >= 0.0 && x.fract() == 0.0 && x < 9.0e15 {
        group_digits(x as u64)
    } else {
        number(x)
    }
}

/// The role of a type's short notation: the role of the base type that it
/// names, as the header of a table's grid gives it.
fn type_role(short: &str) -> Role {
    match short.split([' ', '<']).next().unwrap_or_default() {
        "double" => Role::TypeNumber,
        "integer" | "position" => Role::TypeInteger,
        "factor" | "categorical" | "ordinal" => Role::TypeCategorical,
        "character" | "string" => Role::TypeString,
        "logical" => Role::TypeBoolean,
        "Date" | "date" | "POSIXct" | "civil_datetime" => Role::TypeDatetime,
        _ => Role::TypeOther,
    }
}

/// A line of a label in the role `role` and a text after it, the text cut to
/// the width, and the label too where the width holds no more than it.
fn labeled(label: &str, role: Role, text: &str, options: &LayoutOptions) -> Line {
    let head = display_width(label) + 2;
    if head + 1 >= options.width {
        let all = cut(&format!("{label}: {text}"), options.width, options.unicode);
        return Line::new(0, vec![Span::new(all, role)]);
    }
    let text = cut(text, options.width - head, options.unicode);
    Line::new(
        0,
        vec![
            Span::new(label.to_string(), role),
            Span::new(": ", Role::Plain),
            Span::new(text, Role::Plain),
        ],
    )
}

/// The text of a call, `text`, in lines of at most `first` display columns
/// for the first and `rest` for the others, broken after a comma that a
/// space follows, as R's `deparse()` breaks a call, and at the spaces of a
/// part between two such commas that is wider than a line; a word wider than
/// a line takes a line of its own.
fn wrap(text: &str, first: usize, rest: usize) -> Vec<String> {
    let mut parts: Vec<&str> = Vec::new();
    for part in text.split_inclusive(", ") {
        let part = part.strip_suffix(' ').unwrap_or(part);
        if display_width(part) > rest {
            parts.extend(part.split(' '));
        } else {
            parts.push(part);
        }
    }
    let mut lines: Vec<String> = Vec::new();
    let mut line = String::new();
    for part in parts {
        let room = if lines.is_empty() { first } else { rest };
        if !line.is_empty() && display_width(&line) + 1 + display_width(part) > room {
            lines.push(std::mem::take(&mut line));
        } else if !line.is_empty() {
            line.push(' ');
        }
        line.push_str(part);
    }
    lines.push(line);
    lines
}

/// The name of a column in the grid: its name where the call keeps it, its
/// name after for a column added, and `a -> b` for a column whose name
/// changes.
fn column_name(c: &ColumnChange, arrow: &str) -> String {
    match (c.column.as_deref(), c.to.as_deref()) {
        (Some(a), Some(b)) if a != b => format!("{a}{arrow}{b}"),
        (Some(a), _) => a.to_string(),
        (None, Some(b)) => b.to_string(),
        (None, None) => String::new(),
    }
}

/// The type of a column in the grid, in short notation: its type where the
/// result does not hold it, its type after for a column added, and `a -> b`
/// where its short notation changes, or in full notation where a column
/// `retyped` changes its type and not its short notation, such as `double
/// [0, 300] -> double or NA`; `unknown` for a type that the value lacks.
fn column_type(c: &ColumnChange, arrow: &str, s: &dyn crate::problem::Syntax) -> (String, Role) {
    let short = |t: &Option<String>| {
        t.as_deref()
            .map_or_else(|| "unknown".to_string(), |t| short_notation(t, s))
    };
    let one = |s: String| {
        let role = type_role(&s);
        (s, role)
    };
    match (&c.column, &c.to) {
        (Some(_), None) => one(short(&c.ty)),
        (None, _) => one(short(&c.ty_to)),
        (Some(_), Some(_)) => {
            let (a, b) = (short(&c.ty), short(&c.ty_to));
            match (&c.ty, &c.ty_to) {
                (Some(x), Some(y)) if a == b && x != y && c.change == "retyped" => {
                    (format!("{x}{arrow}{y}"), Role::Plain)
                }
                _ if a == b => one(a),
                _ => (format!("{a}{arrow}{b}"), Role::Plain),
            }
        }
    }
}

/// The name of a rule: its ID, or `rule n` by its position, then `of x` or
/// `of y` for a rule of a join.
fn rule_name(r: &RuleKept) -> String {
    let name =
        r.id.clone()
            .unwrap_or_else(|| format!("rule {}", r.position));
    match &r.table {
        Some(t) => format!("{name} of {t}"),
        None => name,
    }
}

/// The lines of the rules of a join or a reshape: `rules kept`, each rule
/// that the result keeps, with the ID it takes in the result or the rule of
/// `x` as which the result holds it, and `rules left`, each rule that it
/// leaves; no line for no rule. Where `y_dropped` holds, the result holds no
/// column of `y`, and the rules of `y` are on a line of their own, `not in
/// the result`. The join's caller reads `y_dropped` from the columns: a
/// column of `y` is `dropped` only in a semi and an anti join, which drop
/// every column of `y`, keys included.
fn rules_lines(rules: &[RuleKept], y_dropped: bool, options: &LayoutOptions) -> Vec<Line> {
    let kept: Vec<String> = rules
        .iter()
        .filter(|r| r.kept)
        .map(|r| {
            let mut s = rule_name(r);
            if let Some(p) = r.equal_to
                && let Some(x) = rules
                    .iter()
                    .find(|x| x.table.as_deref() == Some("x") && x.position == p)
            {
                s.push_str(&format!(" as {}", rule_name(x)));
            } else if let Some(to) = &r.id_to
                && r.id.as_ref() != Some(to)
            {
                s.push_str(&format!(" as {to}"));
            }
            s
        })
        .collect();
    let absent = |r: &&RuleKept| y_dropped && r.table.as_deref() == Some("y");
    let left: Vec<String> = rules
        .iter()
        .filter(|r| !r.kept && !absent(r))
        .map(rule_name)
        .collect();
    let not_in: Vec<String> = rules.iter().filter(absent).map(rule_name).collect();
    let mut lines = Vec::new();
    for (label, names) in [
        ("rules kept", kept),
        ("rules left", left),
        ("rules not in the result", not_in),
    ] {
        if !names.is_empty() {
            lines.push(labeled(label, Role::FieldName, &names.join(", "), options));
        }
    }
    lines
}

/// The text of a quoted list of strings, separated by commas.
fn quoted(items: &[String]) -> String {
    items
        .iter()
        .map(|s| quote(s))
        .collect::<Vec<_>>()
        .join(", ")
}

/// The text of the changes `c`, a value of the type named `ty`.
///
/// The header is the type and the call, broken after its commas to the
/// width; the rows, `150 -> 1`, `150` where they do not change, and
/// `150 -> unknown` where the dry run does not count them; and the count of
/// the columns by change, the changes of the columns that the result holds
/// first and `kept` last. The grid lists the columns that change and, in a
/// join, every column of `y`, which the result adds to those of `x`, with the
/// table of each in a join, the name (`a -> b` where it changes), the change,
/// and the type in short notation (`a -> b` where it changes), in the style
/// of a table's grid: up to 12 columns, or the first and the last 5 and the
/// count of the others. Then one line for each `each()` of the call, with
/// the columns that it selects and those that it leaves out, with the
/// argument that leaves each out; one for each fact that changes; for a
/// join, the keys, the matches of the rows of each table, the relationship
/// and the result's type, and the rules kept and left; for an unpivot, the
/// levels of the names column and the rules; and for a pivot, the id
/// columns, the names, the cells, and the rules. Each line other than the
/// header's is cut to the width, and the arrow is `→` where
/// [`LayoutOptions::unicode`] holds.
pub fn text(c: &Changes, ty: &QualifiedName, options: &LayoutOptions) -> Text {
    let arrow = if options.unicode {
        " \u{2192} "
    } else {
        " -> "
    };
    let mut lines = Vec::new();
    // The header: the type, then the call, broken to the width.
    let head = vec![
        Span::new("<", Role::Bracket),
        Span::new(format!("{}::", ty.namespace), Role::Muted),
        Span::new(ty.name.to_string(), Role::TypeName),
        Span::new(">", Role::Bracket),
    ];
    let lead = display_width(&format!("<{}::{}> ", ty.namespace, ty.name));
    let call = wrap(
        &c.call,
        options.width.saturating_sub(lead),
        options.width.saturating_sub(2),
    );
    for (i, part) in call.into_iter().enumerate() {
        if i == 0 {
            let mut first = head.clone();
            first.push(Span::new(" ", Role::Plain));
            first.push(Span::new(part, Role::Plain));
            lines.push(Line::new(0, first));
        } else {
            lines.push(Line::new(1, vec![Span::new(part, Role::Plain)]));
        }
    }
    // The rows before and after.
    let mut rows = vec![
        Span::new("rows", Role::FieldName),
        Span::new(": ", Role::Plain),
        Span::new(whole(c.rows), Role::Summary),
    ];
    match c.rows_after {
        Some(n) if n == c.rows => {}
        after => {
            rows.push(Span::new(arrow, Role::Plain));
            rows.push(Span::new(
                after.map_or_else(|| "unknown".to_string(), whole),
                Role::Summary,
            ));
        }
    }
    if let Some(f) = &c.filter {
        let (count, because) = (group_digits(f.count), f.because(&Neutral));
        rows.push(Span::new(
            format!(" ({count} left out {because})"),
            Role::Plain,
        ));
    }
    lines.push(Line::new(0, rows));
    // The count of the columns by change.
    let mut changes: Vec<&str> = CHANGE_ORDER.to_vec();
    for col in &c.columns {
        if !changes.contains(&col.change.as_str()) {
            changes.push(&col.change);
        }
    }
    let counted: Vec<String> = changes
        .iter()
        .filter_map(|&ch| {
            let n = c.columns.iter().filter(|col| col.change == ch).count();
            (n > 0).then(|| format!("{} {ch}", group_digits(n as u64)))
        })
        .collect();
    if !counted.is_empty() {
        lines.push(labeled(
            "columns",
            Role::FieldName,
            &counted.join(", "),
            options,
        ));
    }
    grid(c, options, arrow, &mut lines);
    // The selections of each each(), in the order of their first column.
    let mut groups: Vec<(Option<i64>, &str)> = Vec::new();
    for s in &c.selections {
        if !groups.contains(&(s.entry, s.each.as_str())) {
            groups.push((s.entry, s.each.as_str()));
        }
    }
    for (entry, each) in groups {
        let of_group: Vec<&Selection> = c
            .selections
            .iter()
            .filter(|s| s.entry == entry && s.each == each)
            .collect();
        let selected: Vec<&str> = of_group
            .iter()
            .filter(|s| s.selected)
            .map(|s| s.column.as_str())
            .collect();
        let left: Vec<String> = of_group
            .iter()
            .filter(|s| !s.selected)
            .map(|s| match &s.left_out {
                Some(why) => format!("{} ({why})", s.column),
                None => s.column.clone(),
            })
            .collect();
        let mut text = if selected.is_empty() {
            "selects no column".to_string()
        } else {
            format!("selects {}", selected.join(", "))
        };
        if !left.is_empty() {
            text.push_str(&format!("; leaves out {}", left.join(", ")));
        }
        let label = match entry {
            Some(e) => format!("entry {e}, {each}"),
            None => each.to_string(),
        };
        lines.push(labeled(&label, Role::Plain, &text, options));
    }
    // The facts that change.
    for f in &c.facts {
        let side = |s: &Option<String>| s.as_deref().map_or_else(|| "none".to_string(), quote);
        let text = format!("{}{arrow}{}", side(&f.from), side(&f.to));
        let label = format!("{} of {}", f.fact, f.column);
        lines.push(labeled(&label, Role::FieldName, &text, options));
    }
    if let Some(j) = &c.join {
        join_lines(c, j, options, &mut lines);
    }
    if let Some(u) = &c.unpivot {
        if !u.levels.is_empty() {
            lines.push(labeled(
                "levels",
                Role::FieldName,
                &quoted(&u.levels),
                options,
            ));
        }
        lines.extend(rules_lines(&u.rules, false, options));
    }
    if let Some(p) = &c.pivot {
        let ids: Vec<&str> = c
            .columns
            .iter()
            .filter(|col| col.change == "kept")
            .filter_map(|col| col.column.as_deref())
            .collect();
        if !ids.is_empty() || p.by_default {
            let mut text = if ids.is_empty() {
                "none".to_string()
            } else {
                ids.join(", ")
            };
            if p.by_default {
                text.push_str(" (by default)");
            }
            lines.push(labeled("id columns", Role::FieldName, &text, options));
        }
        if !p.names.is_empty() {
            lines.push(labeled(
                "names",
                Role::FieldName,
                &quoted(&p.names),
                options,
            ));
        }
        let cells = format!(
            "{}, {} absent",
            cells_count(p.cells),
            cells_count(p.cells_absent)
        );
        lines.push(labeled("cells", Role::FieldName, &cells, options));
        lines.extend(rules_lines(&p.rules, false, options));
    }
    Text { lines }
}

/// The lines of a join: its keys, the ordered match of an as-of or an
/// overlap join, the matches of the rows of `x` and of `y`, the rows of a
/// missing ordered value, its relationship and its result's type, and its
/// rules.
fn join_lines(c: &Changes, j: &JoinPart, options: &LayoutOptions, lines: &mut Vec<Line>) {
    if !j.keys.is_empty() {
        let short = |t: &str| short_notation(t, options.syntax);
        let keys: Vec<String> = j
            .keys
            .iter()
            .map(|k| {
                let (tx, ty) = (short(&k.type_x), short(&k.type_y));
                match (k.x == k.y, tx == ty) {
                    (true, true) => k.x.clone(),
                    (false, true) => format!("{} = {}", k.x, k.y),
                    (_, false) => format!("{} ({tx}) = {} ({ty})", k.x, k.y),
                }
            })
            .collect();
        let mut text = keys.join(", ");
        if j.by_default {
            text.push_str(" (by default)");
        }
        lines.push(labeled("keys", Role::FieldName, &text, options));
    }
    if let Some(o) = &j.ordered {
        let text = match &o.max_distance {
            Some(d) => format!("{}, within {d}", o.condition),
            None => o.condition.clone(),
        };
        lines.push(labeled("match", Role::FieldName, &text, options));
    }
    let matches = |unmatched: i64, rows: i64, several: i64| {
        format!(
            "{} of {} unmatched, {} matched more than once",
            whole(unmatched),
            if rows == 1 {
                "1 row".to_string()
            } else {
                format!("{} rows", whole(rows))
            },
            whole(several)
        )
    };
    let x = matches(j.x_unmatched, c.rows, j.x_several);
    lines.push(labeled("x", Role::FieldName, &x, options));
    let y = matches(j.y_unmatched, j.rows_y, j.y_several);
    lines.push(labeled("y", Role::FieldName, &y, options));
    if let Some(o) = j.ordered.as_ref().filter(|o| o.x_missing + o.y_missing > 0) {
        let rows = |n: i64, table: &str| match n {
            1 => format!("1 row of {table}"),
            n => format!("{} rows of {table}", whole(n)),
        };
        let text = format!(
            "{} and {} hold a missing ordered value",
            rows(o.x_missing, "x"),
            rows(o.y_missing, "y")
        );
        lines.push(labeled("missing", Role::FieldName, &text, options));
    }
    let text = format!("{}; result type: {}", j.relationship_found, j.result_type);
    lines.push(labeled("relationship", Role::FieldName, &text, options));
    let y_dropped = c
        .columns
        .iter()
        .any(|col| col.table.as_deref() == Some("y") && col.change == "dropped");
    lines.extend(rules_lines(&j.rules, y_dropped, options));
}

/// A column of the grid of the columns that change: its header, whether a
/// narrowing cuts its cells, and the text and role of each cell shown.
struct GridSpec(&'static str, bool, Vec<(String, Role)>);

/// The grid of the columns that change, in the style of a table's grid
/// ([`LayoutOptions::table_style`]); no line where no column changes.
fn grid(c: &Changes, options: &LayoutOptions, arrow: &str, lines: &mut Vec<Line>) {
    let listed: Vec<&ColumnChange> = c
        .columns
        .iter()
        .filter(|col| col.change != "kept" || col.table.as_deref() == Some("y"))
        .collect();
    let n = listed.len();
    if n == 0 {
        return;
    }
    let shown: Vec<usize> = if n <= ALL_ROWS {
        (0..n).collect()
    } else {
        (0..END_ROWS).chain(n - END_ROWS..n).collect()
    };
    let two_tables = c
        .columns
        .iter()
        .any(|col| col.table.as_deref() == Some("y"));
    let mut specs: Vec<GridSpec> = Vec::new();
    if two_tables {
        let cells = shown
            .iter()
            .map(|&i| (listed[i].table.clone().unwrap_or_default(), Role::Muted))
            .collect();
        specs.push(GridSpec("table", false, cells));
    }
    let names = shown
        .iter()
        .map(|&i| (column_name(listed[i], arrow), Role::ColumnName))
        .collect();
    specs.push(GridSpec("column", true, names));
    let changes = shown
        .iter()
        .map(|&i| (listed[i].change.clone(), Role::Plain))
        .collect();
    specs.push(GridSpec("change", false, changes));
    let types = shown
        .iter()
        .map(|&i| column_type(listed[i], arrow, options.syntax))
        .collect();
    specs.push(GridSpec("type", true, types));
    let mut roles: Vec<Vec<Role>> = Vec::new();
    let mut columns: Vec<GridColumn> = specs
        .into_iter()
        .map(|GridSpec(header, cut_by_narrowing, cells)| {
            let width = cells
                .iter()
                .map(|(s, _)| display_width(s))
                .chain(std::iter::once(display_width(header)))
                .max()
                .unwrap_or(0);
            let floor = if cut_by_narrowing {
                width.min(CUT_FLOOR).max(display_width(header))
            } else {
                width
            };
            roles.push(cells.iter().map(|(_, r)| *r).collect());
            GridColumn {
                name: header.to_string(),
                ty: String::new(),
                role: Role::Plain,
                qualifier: None,
                missing: 0,
                cells: cells.into_iter().map(|(s, _)| Some(s)).collect(),
                decimals: None,
                missing_text: "",
                right: false,
                width,
                floor,
            }
        })
        .collect();
    let boxed = options.unicode && options.table_style == TableStyle::Box;
    // A box takes a line and a space before each cell, a space after it, and
    // the closing line; a grid takes two spaces before each cell.
    let (lead, gap) = if boxed { (1, 3) } else { (0, 2) };
    let widths = narrow_widths(&columns, options.width.saturating_sub(lead), gap);
    for (col, w) in columns.iter_mut().zip(widths) {
        if w < col.width {
            for cell in col.cells.iter_mut().flatten() {
                *cell = cut(cell, w, options.unicode);
            }
            col.width = w;
        }
    }
    let header: Vec<(String, Role)> = columns
        .iter()
        .map(|col| (col.name.clone(), Role::Muted))
        .collect();
    let position: Vec<&str> = columns.iter().map(|col| col.name.as_str()).collect();
    let cell_of = |col: &GridColumn, i: usize| -> (String, Role) {
        let k = position
            .iter()
            .position(|&name| name == col.name)
            .unwrap_or(0);
        (col.cells[i].clone().unwrap_or_default(), roles[k][i])
    };
    let hidden = n - shown.len();
    let not_shown = format!("{} not shown", of(hidden, "column"));
    if boxed {
        box_lines(lines, &columns, &[header], &shown, hidden, 0, 0, &cell_of);
        if hidden > 0 {
            lines.push(Line::new(0, vec![Span::new(not_shown, Role::Muted)]));
        }
    } else {
        plain_lines(
            lines,
            &columns,
            &[header],
            &shown,
            (hidden, &not_shown),
            0,
            0,
            &cell_of,
        );
    }
}

#[cfg(test)]
mod tests;
