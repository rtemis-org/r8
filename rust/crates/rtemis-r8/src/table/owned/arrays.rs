//! Calculations over arrays and single values outside a table.
//!
//! The kernels of a table compute them: arrays of one length are the columns of a table
//! that lives for the calculation, so that `(x - mean(x)) / sd(x)` has one meaning in a
//! table and outside, integers stay integers, and a missing item is a missing cell. A
//! summary, and an operation over whole arrays, is computed first, over the length of its
//! own operands, and enters the expression around it as one value.

use std::cell::RefCell;
use std::sync::Arc;

use super::builder::ColumnBuilder;
use super::error::TableError;
use super::results::missing;
use super::view::NamedViews;
use super::{Assignment, Error, Notes, OwnedColumn, OwnedView, Settings, Table, Values};
use crate::access::{Access, is_na_real};
use crate::diagnostic::calculation_nan::{CalculationNan, NanPlaces, NanSubject};
use crate::diagnostic::comparison_nan::ComparisonNan;
use crate::ir::build::is_constant;
use crate::ir::closure::ELEMENT;
use crate::ir::{CLOSURE_BODY, Double, FieldDef, FieldPath, FieldType, Logic, Operator};
use crate::message::{group_digits, in_backticks};
use crate::metadata::{ColumnKind, TableMetadata};
use crate::name::Name;
use crate::problem::{Syntax, pointer_token};
use crate::rules::calc::NotComputed;
use crate::rules::fault::{Part, expr, phrase};
use crate::rules::guarded::guarded;
use crate::rules::shapes::{
    ArrayShape, Reading, of_single_values, one_length, operand_path, reading, shape_of,
};
use crate::rules::text::shown_in;
use crate::rules::{
    ComputedError, EvalError, Fault, RowError, RowsUndecided, RuleError, Scalar, Shape, Undefined,
    evaluate_over_arrays, mixed_items, text,
};
use crate::table::reshape::Aggregate;

/// A value outside a table: one value, or an array of one type, with the facts that hold of
/// it whole.
#[derive(Debug, Clone, PartialEq)]
pub struct ArrayValue {
    items: Items,
    /// `None` where nothing is stated.
    facts: Option<Arc<Facts>>,
}

/// What is stated of a value outside a table.
#[derive(Debug, Default, PartialEq)]
struct Facts {
    /// Whether no print and no message shows the value.
    sensitive: bool,
}

impl ArrayValue {
    /// The one value of `cell`, a column of one cell, which keeps its type where it is
    /// missing.
    pub fn single(cell: OwnedColumn) -> ArrayValue {
        Items::Single(cell).into()
    }

    /// The array of `items`.
    pub fn array(items: OwnedColumn) -> ArrayValue {
        Items::Array(items).into()
    }

    /// The value with the mark `sensitive`, which each value calculated from it has too.
    pub fn with_sensitive(self, sensitive: bool) -> ArrayValue {
        let facts = sensitive.then(|| Arc::new(Facts { sensitive }));
        ArrayValue { facts, ..self }
    }

    /// Whether the value is sensitive, so that no print and no message shows it.
    pub fn is_sensitive(&self) -> bool {
        self.facts.as_ref().is_some_and(|f| f.sensitive)
    }

    /// The items, or the one value.
    pub fn cells(&self) -> &OwnedColumn {
        self.items.cells()
    }

    /// Whether the value is an array, of one item or of none too.
    pub fn is_array(&self) -> bool {
        matches!(self.items, Items::Array(_))
    }

    /// The shape of the value.
    pub fn shape(&self) -> ArrayShape {
        self.items.shape()
    }

    /// `(array, place) -> value`: the item at `place`, from 0, with the facts of the array;
    /// `None` past its end.
    pub fn item(&self, place: usize) -> Option<ArrayValue> {
        if place >= self.cells().len() {
            return None;
        }
        let cell = self.cells().slice(place..place + 1);
        let facts = self.facts.clone();
        let items = Items::Single(cell);
        Some(ArrayValue { items, facts })
    }

    /// `expression -> value`: a constant, or an array literal, of one type; `None` for
    /// another expression, and for one without a type: `missing`, and an array in which
    /// no item states it.
    pub fn of_literal(e: &Logic) -> Option<ArrayValue> {
        Items::of_literal(e).map(ArrayValue::from)
    }

    /// `(expression, names, settings) -> (value, notes)`: the value of `e`, whose names are
    /// those of `names`; and where an operation gives `NaN`, if a value of
    /// the result is `NaN` or missing ([`Notes::nan_results`]).
    ///
    /// An operation that gives a number, a text, or a date goes item by item; a summary
    /// gives one value, which for an empty array is 0 for `sum()`, `NaN` for `mean()`, and missing for `max()`; `map()` gives
    /// a value for each item, `range()` the smallest and the largest item, which are missing
    /// where an item is, unless `skip_missing` leaves it out, and `filter()` the items for
    /// which its condition is true; `any()` and `all()` test every item, and are missing
    /// where a missing one leaves them undecided.
    ///
    /// The value is sensitive where one of `names` is, and a refusal then shows no value.
    ///
    /// The refusals: those of [`shape_of()`], before anything is computed, and those of
    /// [`Table::assign()`] and [`Table::summarize()`], whose rows are items here.
    ///
    /// ```
    /// use rtemis_r8::rules::{ExprPlace, NoSession, parse};
    /// use rtemis_r8::table::owned::{ArrayValue, OwnedColumn, Settings};
    ///
    /// let x = ArrayValue::array(OwnedColumn::Integer(vec![1, 2, 6].into()));
    /// let e = parse("x - mean(x)", ExprPlace::Calculation, &NoSession).unwrap();
    /// let (made, _) = ArrayValue::calculate(&e, &[("x", &x)], &Settings::default())?;
    /// let expected = OwnedColumn::Double(vec![-2.0, -1.0, 3.0].into());
    /// assert_eq!(made, ArrayValue::array(expected));
    /// # Ok::<(), rtemis_r8::Error>(())
    /// ```
    pub fn calculate(
        e: &Logic,
        names: &[(&str, &ArrayValue)],
        settings: &Settings,
    ) -> Result<(ArrayValue, Notes), Error> {
        let sensitive = names.iter().any(|(_, x)| x.is_sensitive());
        let items = items_of(names);
        let (made, notes) = Items::calculated(e, &items, sensitive, settings)?;
        Ok((ArrayValue::from(made).with_sensitive(sensitive), notes))
    }

    /// `(expression, names, error) -> sentence`: the sentence of the operation of `e` that
    /// has no value, with the values that it takes: "`a * 2` gave 4,000,000,000, which is
    /// too large for an integer. The largest is 2,147,483,647." `error` is that of
    /// [`ArrayValue::calculate()`] over the same names, and `written` is the text of `e` as
    /// its user wrote it. `None` where the operation is not certain, such as one inside an
    /// `if`, for an error whose cause says all, and where one of `names` is sensitive.
    pub fn without_value(
        e: &Logic,
        names: &[(&str, &ArrayValue)],
        error: &RowError,
        written: &str,
        settings: &Settings,
        s: &dyn Syntax,
    ) -> Option<String> {
        let Logic::Call { op, args } = e else {
            return None;
        };
        if names.iter().any(|(_, x)| x.is_sensitive()) {
            return None;
        }
        if matches!(
            op,
            Operator::If
                | Operator::And
                | Operator::Or
                | Operator::Coalesce
                | Operator::Map
                | Operator::Filter
                | Operator::All
                | Operator::Any
        ) {
            return None;
        }
        if let (Operator::RequireNonmissing, Undefined::MissingValue, [x]) =
            (op, error.cause, &args[..])
            && let Ok((of, _)) = ArrayValue::calculate(x, names, settings)
        {
            let of = (shown_in(x, s), of.is_array());
            return Some(required_value(of, error));
        }
        // The operation that fails is the innermost: each of its operands has a value.
        let mut operands = Vec::new();
        for x in &**args {
            if is_constant(x) {
                operands.push(Some(x.clone()));
                continue;
            }
            match ArrayValue::calculate(x, names, settings) {
                Ok((made, _)) => operands.push(made.items.constant_at(error.row)),
                Err(why) => {
                    let TableError::NotComputed { why, .. } = why.why() else {
                        return None;
                    };
                    let NotComputed::Row { error: inner, .. } = &**why else {
                        return None;
                    };
                    let is_same = inner.cause == error.cause;
                    let written = shown_in(x, s);
                    let sentence =
                        || ArrayValue::without_value(x, names, inner, &written, settings, s);
                    return is_same.then(sentence).flatten();
                }
            }
        }
        let operands: Vec<Logic> = operands.into_iter().collect::<Option<_>>()?;
        error.cause.over(*op, &operands, written, s)
    }
}

impl From<Items> for ArrayValue {
    fn from(items: Items) -> ArrayValue {
        ArrayValue { items, facts: None }
    }
}

/// The items of each of `names`.
fn items_of<'a>(names: &[(&'a str, &'a ArrayValue)]) -> Vec<(&'a str, &'a Items)> {
    names.iter().map(|(n, x)| (*n, &x.items)).collect()
}

/// The cells of a value outside a table, by its shape.
#[derive(Debug, Clone, PartialEq)]
pub(super) enum Items {
    /// One value, the cell of a column of one, which keeps its type where it is missing.
    Single(OwnedColumn),
    /// The items of an array, of one item or of none too.
    Array(OwnedColumn),
}

impl Items {
    /// The items, or the one value.
    fn cells(&self) -> &OwnedColumn {
        match self {
            Items::Single(x) | Items::Array(x) => x,
        }
    }

    /// [`Items::cells()`], taken out of the value.
    pub(super) fn into_cells(self) -> OwnedColumn {
        match self {
            Items::Single(x) | Items::Array(x) => x,
        }
    }

    /// The shape of the value.
    fn shape(&self) -> ArrayShape {
        match self {
            Items::Single(_) => ArrayShape::Single,
            Items::Array(x) => ArrayShape::Array(Some(x.len())),
        }
    }

    /// `expression -> value`: a constant, or an array literal, of one type; `None` for
    /// another expression, and for one without a type: `missing`, and an array in which
    /// no item states it.
    fn of_literal(e: &Logic) -> Option<Items> {
        match e {
            Logic::Array(items) => column_of(items).map(Items::Array),
            e => column_of(std::slice::from_ref(e)).map(Items::Single),
        }
    }

    /// `array -> array`: the items that are not missing, in their order; `NaN` stays.
    fn without_missing(self) -> Result<Items, Error> {
        let cells = self.into_cells();
        let n = cells.len();
        let is_present = |i: &u32| !OwnedView::of_cell(&cells, *i as usize).is_absent();
        let present: Vec<u32> = (0..n as u32).filter(is_present).collect();
        let whole = present.len() == n;
        let kept = (!whole).then(|| cells.take(&present)).transpose()?;
        Ok(Items::Array(kept.unwrap_or(cells)))
    }

    /// The constant of the item `i`, or of the one value; `None` for a value that no
    /// constant writes, such as a date.
    fn constant_at(&self, i: usize) -> Option<Logic> {
        let i = match self {
            Items::Single(_) => 0,
            Items::Array(_) => i,
        };
        match self.cells() {
            OwnedColumn::Integer(x) => x.get(i).map(|x| Logic::Integer(*x)),
            OwnedColumn::Double(x) => Double::constant(*x.get(i)?).ok().map(Logic::Double),
            OwnedColumn::Character(x) => x.get(i).map(|x| Logic::String(x.into())),
            _ => None,
        }
    }

    /// [`Items::calculate()`], whose refusals show no value of `names` where
    /// `withholds`: an operand is then read by its name, and never written as a constant.
    pub(super) fn calculated(
        e: &Logic,
        names: &[(&str, &Items)],
        withholds: bool,
        settings: &Settings,
    ) -> Result<(Items, Notes), Error> {
        let shapes: Vec<_> = names.iter().map(|(n, x)| (*n, x.shape())).collect();
        if let Err(mut why) = shape_of(e, &shapes) {
            // The shapes state no type, so that a call that a suggestion shows can be
            // refused itself, as `any(x, .x > 1)` over strings is.
            if let Fault::Wrong { hint, .. } = &mut *why.fault {
                hint.take_if(|h| {
                    h.0.iter().any(|part| match part {
                        Part::Expr(x) if !x.reads_element(0) => {
                            shape_of(x, &shapes).is_err()
                                || Items::calculated(x, names, withholds, settings).is_err()
                        }
                        _ => false,
                    })
                });
            }
            return Err(refused(e, why));
        }
        let nan = RefCell::default();
        let compared = RefCell::default();
        let calculation = Calculation {
            names,
            shapes,
            settings,
            withholds,
            elements: Vec::new(),
            nan: &nan,
            compared: &compared,
        };
        let made = calculation.value(e, "").map_err(outside_a_table)?;
        // A part whose `NaN` reaches no value of the result is one that `e` tests.
        let cells = made.cells();
        let is_nan = |x: &f64| x.is_nan() && !crate::access::is_na_real(*x);
        let has_nan = matches!(cells, OwnedColumn::Double(x) if x.iter().any(is_nan));
        let mut nan_results: Vec<CalculationNan> = nan.into_inner();
        nan_results.retain(|_| has_nan);
        let notes = Notes {
            nan_results,
            comparisons_nan: compared.into_inner(),
            ..Notes::default()
        };
        Ok((made, notes))
    }
}

/// The refusal `e` of a calculation, whose comparison with `missing` is missing for its
/// values, and for no row of a table.
fn outside_a_table(e: Error) -> Error {
    let mut why = TableError::from(e);
    if let TableError::NotComputed { why, .. } = &mut why
        && let NotComputed::Rule { errors, .. } = &mut **why
    {
        for e in errors {
            if let Fault::ComparesMissing { is_of_rows, .. } = &mut *e.fault {
                *is_of_rows = false;
            }
        }
    }
    why.into()
}

/// The refusal `why` of the expression `e`.
fn refused(e: &Logic, why: RuleError) -> Error {
    let errors = vec![why];
    not_computed(e, NotComputed::Rule { at: 0, errors })
}

/// The sentence of `require_nonmissing()` of the calculation `text`, an array where
/// `is_array`, whose items or whose value `error` states as missing.
fn required_value((text, is_array): (String, bool), error: &RowError) -> String {
    let text = in_backticks(&text);
    if !is_array {
        return format!("{text} must have a value, not a missing one.");
    }
    let [count, first] = [error.count, error.row + 1].map(|n| group_digits(n as u64));
    let found = match error.count {
        0 | 1 => format!("a missing one in item {first}"),
        _ => format!("{count} missing ones, the first in item {first}"),
    };
    format!("{text} must have a value in every item, not {found}.")
}

/// The refusal of `filter()`, whose condition `f` at `place` is missing for `missing` of `n`
/// items, the first of them at `first`, from 0.
fn undecided(f: &Logic, place: String, (missing, first, n): (usize, usize, usize)) -> RuleError {
    let of = phrase!["the condition of ", Operator::Filter];
    let fault = Fault::wrong(
        Shape::Operand,
        of,
        "must be",
        "true or false for every item",
    );
    let items = crate::message::pluralize(n as u64, "item", "items");
    let (missing, first) = (missing as u64, first as u64 + 1);
    let [count, first] = [missing, first].map(crate::message::group_digits);
    let (found, these) = match missing {
        1 => (
            format!("missing for 1 of {items}, item {first}"),
            "this item",
        ),
        _ => (
            format!("missing for {count} of {items}, first for item {first}"),
            "these items",
        ),
    };
    let decided = crate::ir::build::call(Operator::Coalesce, vec![f.clone(), Logic::Bool(false)]);
    let hint = phrase![
        "leave ",
        Part::Words(these),
        " out with ",
        Part::Expr(Box::new(decided))
    ];
    RuleError::new(
        RowsUndecided::CODE,
        place,
        fault.found(Part::Cause(found)).hint(hint),
    )
}

/// The refusal of `e`, which its text names, as a column is named by its name.
fn not_computed(e: &Logic, why: NotComputed) -> Error {
    super::assign::not_computed(&[&text::text(e)], &[], why, false).into()
}

/// The refusal `e` of a part at `at`, with each path from the whole expression.
fn below(e: Error, at: &str) -> Error {
    let mut why = TableError::from(e);
    if let TableError::NotComputed { why, .. } = &mut why
        && let NotComputed::Rule { errors, .. } = &mut **why
    {
        errors.iter_mut().for_each(|e| e.path.insert_str(0, at));
    }
    why.into()
}

/// The refusal `e` of an end of a `range()` at `at`, whose operand stands at `end`, with
/// each path in the operand of `range()`.
fn of_range(e: Error, end: &str, at: &str) -> Error {
    let mut why = TableError::from(e);
    if let TableError::NotComputed { why, .. } = &mut why
        && let NotComputed::Rule { errors, .. } = &mut **why
    {
        for e in errors {
            if let Some(rest) = e.path.strip_prefix(end) {
                e.path = operand_path(at, Operator::Range, 0) + rest;
            }
        }
    }
    why.into()
}

/// The refusal `why` of `e` with the operations of each path as `e` writes them: `max()`
/// of single values is computed by `pmax()`.
fn as_written(why: Error, e: &Logic) -> Error {
    let mut why = TableError::from(why);
    if let TableError::NotComputed { why, .. } = &mut why
        && let NotComputed::Rule { errors, .. } = &mut **why
    {
        for error in errors {
            let mut parts: Vec<String> = error.path.split('/').map(str::to_string).collect();
            let mut of = Some(e);
            for pair in parts[1..].chunks_mut(2) {
                let (Some(Logic::Call { op, args }), [name, i]) = (of, pair) else {
                    break;
                };
                *name = pointer_token(op.as_str()).to_string();
                of = i.parse().ok().and_then(|i: usize| args.get(i));
            }
            error.path = parts.join("/");
        }
    }
    why.into()
}

/// The refusal `why` of an operation item by item, whose suggestion reads the item of a
/// function as `.x`, which its operand is named after.
fn with_element(why: Error) -> Error {
    let mut why = TableError::from(why);
    if let TableError::NotComputed { why, .. } = &mut why
        && let NotComputed::Row {
            guarded: Some(e), ..
        } = &mut **why
        && let Ok(item) = FieldPath::new(&[ELEMENT])
    {
        **e = e.replaced(&Logic::Path(item), &Logic::element());
    }
    why.into()
}

/// The error `e` of one item, the item `i` of an array.
fn at_item(e: Error, i: usize) -> Error {
    let mut why = TableError::from(e);
    if let TableError::NotComputed { why, .. } = &mut why
        && let NotComputed::Row { error, .. } = &mut **why
    {
        error.row = i;
    }
    why.into()
}

/// The cells of `parts`, one after another.
fn joined(
    parts: impl IntoIterator<Item = OwnedColumn>,
    settings: &Settings,
) -> Result<OwnedColumn, Error> {
    let table = |cells| {
        let mut part = Operands::default();
        part.read("item".to_string(), Items::Array(cells));
        part.table()
    };
    let tables = parts
        .into_iter()
        .map(table)
        .collect::<Result<Vec<_>, _>>()?;
    let (made, _) = Table::bind(&tables.iter().collect::<Vec<_>>(), settings)?;
    Ok(made.columns()[0].clone())
}

/// The constants `items`, of which a missing one takes the type of the others.
fn column_of(items: &[Logic]) -> Option<OwnedColumn> {
    let kind = items.iter().find_map(|x| match x {
        Logic::Bool(_) => Some(ColumnKind::Logical),
        Logic::Integer(_) => Some(ColumnKind::Integer),
        Logic::Double(_) => Some(ColumnKind::Double),
        Logic::String(_) => Some(ColumnKind::Character),
        _ => None,
    })?;
    let mut made = ColumnBuilder::with_capacity(kind, items.len(), "the items").ok()?;
    for x in items {
        match (&mut made, x) {
            (made, Logic::Null) => made.push_missing(),
            (ColumnBuilder::Logical(c), Logic::Bool(x)) => c.push(i32::from(*x)),
            (ColumnBuilder::Integer(c), Logic::Integer(x)) => c.push(*x),
            (ColumnBuilder::Double(c), Logic::Double(x)) => c.push(x.get()),
            (ColumnBuilder::Character(c), Logic::String(x)) => c.push(x),
            _ => return None,
        }
    }
    made.finish().ok()
}

/// The cell `i` of `x` as a constant; `None` for a missing one, whose constant has no type,
/// and for a value that no constant holds, such as a date or an infinite double.
fn constant(x: &OwnedColumn, i: usize) -> Option<Logic> {
    Some(match x {
        OwnedColumn::Logical(x) if x.cells()[i] != i32::MIN => Logic::Bool(x.cells()[i] != 0),
        OwnedColumn::Integer(x) if x[i] != i32::MIN => Logic::Integer(x[i]),
        OwnedColumn::Double(x) if !is_na_real(x[i]) => Logic::Double(Double::constant(x[i]).ok()?),
        OwnedColumn::Character(x) => Logic::String(x.get(i)?.into()),
        _ => return None,
    })
}

/// The operands of a part of an expression, each under a name that the part reads.
#[derive(Default)]
struct Operands {
    names: Vec<String>,
    values: Vec<Items>,
}

impl Operands {
    /// The operand `x`, written `text`, as the expression that reads it.
    fn read(&mut self, text: String, x: Items) -> Logic {
        let path = |name: &str| FieldPath::new(&[name]).map_or(Logic::Null, Logic::Path);
        let mut name = text;
        while let Some(k) = self.names.iter().position(|n| *n == name) {
            if self.values[k] == x {
                return path(&name);
            }
            name.push('_');
        }
        let read = path(&name);
        self.names.push(name);
        self.values.push(x);
        read
    }

    /// The table of the operands of `e`, the part at `at`, whose arrays must have one length.
    fn table_of(self, e: &Logic, at: &str) -> Result<Table, Error> {
        let shapes: Vec<_> = self.values.iter().map(Items::shape).collect();
        one_length(e, &shapes, at).map_err(|why| refused(e, why))?;
        self.table()
    }

    /// The table of the operands, a row for each item, and a single value in each row.
    fn table(self) -> Result<Table, Error> {
        let array = self.values.iter().find(|x| x.shape().is_array());
        let rows = array.map_or(1, |x| x.cells().len());
        let columns = self.values.into_iter().map(|x| match x {
            Items::Single(x) if rows != 1 => x.take(&vec![0; rows]),
            Items::Single(x) | Items::Array(x) => Ok(x),
        });
        let columns = columns.collect::<Result<Vec<_>, _>>()?;
        let mut metadata = TableMetadata::builder(columns.len());
        for x in &columns {
            metadata.push(x.stored_type(), Default::default());
        }
        let names = Arc::new(self.names.iter().map(|n| &**n).collect());
        Table::new(rows, names, columns, Arc::new(metadata.finish()))
    }
}

/// A calculation, whose shapes are checked.
struct Calculation<'c> {
    names: &'c [(&'c str, &'c Items)],
    shapes: Vec<(&'c str, ArrayShape)>,
    settings: &'c Settings,
    /// Whether no value of a name is written as a constant, which a refusal would show.
    withholds: bool,
    /// The items of the functions around the expression, the nearest last: one item, or
    /// every item of an array where the body goes item by item.
    elements: Vec<Items>,
    /// Where an operation gives `NaN`.
    nan: &'c RefCell<Vec<CalculationNan>>,
    /// The comparisons with `NaN` of each part.
    compared: &'c RefCell<Vec<ComparisonNan>>,
}

impl Calculation<'_> {
    fn reading(&self, e: &Logic) -> Reading {
        // `.x in y` for every item of `x` at once is the test of each item.
        if let (Some(Items::Array(_)), Logic::Call { op, args }) = (self.elements.last(), e)
            && (*op == Operator::In && args[0].reads_element(0))
        {
            return Reading::Test(1);
        }
        self.reading_of_one(e)
    }

    /// How `e` reads its operands where each item of a function is one value.
    fn reading_of_one(&self, e: &Logic) -> Reading {
        let Logic::Call { op, args } = e else {
            return Reading::Items;
        };
        let shapes = self.shapes_of(args);
        match of_single_values(*op, args, &shapes) {
            Some(_) => Reading::Items,
            None => reading(*op, &shapes),
        }
    }

    fn shapes_of(&self, args: &[Logic]) -> Vec<ArrayShape> {
        let shape = |x| shape_of(x, &self.shapes).unwrap_or(ArrayShape::Single);
        args.iter().map(shape).collect()
    }

    /// The value that `e`, a name or the item of a function, reads.
    fn held(&self, e: &Logic) -> Option<&Items> {
        if let Logic::Element(x) = e {
            return self.elements.iter().rev().nth(usize::from(x.depth()));
        }
        let Logic::Path(p) = e else { return None };
        let name = p.names().join(".");
        let found = self.names.iter().find(|(n, _)| *n == name);
        found.map(|(_, x)| *x)
    }

    /// The value of `e`, which stands at `at` in the whole expression.
    fn value(&self, e: &Logic, at: &str) -> Result<Items, Error> {
        if let Some(x) = self.held(e) {
            return Ok(x.clone());
        }
        if let Some(x) = Items::of_literal(e) {
            return Ok(x);
        }
        if let Logic::Array(items) = e {
            if let Some((_, fault)) = mixed_items(items) {
                return Err(refused(e, RuleError::new("rule_type", at, fault)));
            }
            let an_item = "an item that is not missing, so that its type is known";
            let fault = Fault::wrong(Shape::Form, expr(e), "must have", an_item);
            return Err(refused(e, RuleError::new("rule_array_literal", at, fault)));
        }
        match self.reading(e) {
            Reading::Whole => self.whole(e, at),
            Reading::Summary(_) => self.summary(e, at),
            Reading::Each => self.each(e, at),
            _ => self.items(e, at),
        }
    }

    /// `e` over `operands`: each operation that goes item by item as it is written, and
    /// every other part as the name of its value.
    fn part(&self, e: &Logic, at: &str, operands: &mut Operands) -> Result<Logic, Error> {
        let Logic::Call { op, args } = e else {
            return Ok(match (self.held(e), e) {
                (Some(x), _) => self.operand(e, x.clone(), operands),
                (None, Logic::Array(_)) => self.operand(e, self.value(e, at)?, operands),
                (None, e) => e.clone(),
            });
        };
        let first = match self.reading(e) {
            Reading::Items => args.len(),
            // The texts and the values that a test seeks are constants.
            Reading::Test(n) => n.min(args.len()),
            _ => return Ok(self.operand(e, self.value(e, at)?, operands)),
        };
        let mut made = Vec::with_capacity(args.len());
        for (i, x) in args.iter().enumerate() {
            made.push(match self.held(x) {
                Some(Items::Array(of)) if i >= first => self.constants(x, of, operands),
                _ if i >= first && matches!(x, Logic::Array(_)) => x.clone(),
                _ => self.part(x, &operand_path(at, *op, i), operands)?,
            });
        }
        let of = of_single_values(*op, args, &self.shapes_of(args));
        Ok(crate::ir::build::call(of.unwrap_or(*op), made))
    }

    /// The array `x`, which `e` reads, as an array literal, where constants hold it.
    fn constants(&self, e: &Logic, x: &OwnedColumn, operands: &mut Operands) -> Logic {
        let items = (0..x.len()).map(|i| constant(x, i).filter(|_| !self.withholds));
        let items: Option<Vec<Logic>> = items.collect();
        match items {
            Some(items) => Logic::Array(items.into()),
            None => operands.read(text::text(e), Items::Array(x.clone())),
        }
    }

    /// The operand `x`, the value of `e`: a constant where one holds it, which a parameter
    /// such as the probability of `quantile()` has to be.
    fn operand(&self, e: &Logic, x: Items, operands: &mut Operands) -> Logic {
        let name = match e {
            Logic::Path(p) if p.item_text().is_none() => p.names().join("."),
            e => text::text(e),
        };
        match &x {
            Items::Single(of) if !self.withholds => {
                constant(of, 0).unwrap_or_else(|| operands.read(name, x.clone()))
            }
            _ => operands.read(name, x),
        }
    }

    /// The value of `e`, an operation that goes item by item.
    fn items(&self, e: &Logic, at: &str) -> Result<Items, Error> {
        let mut operands = Operands::default();
        let logic = self.part(e, at, &mut operands)?;
        let is_array = operands.values.iter().any(|x| x.shape().is_array());
        let mut column = text::text(e);
        while operands.names.contains(&column) {
            column.push('_');
        }
        let values = Assignment {
            column: &column,
            values: Values::Expr(&logic),
            ty: None,
        };
        let made = operands
            .table_of(e, at)?
            .assign(&[values], &[], self.settings);
        let (made, notes) = made.map_err(|why| below(with_element(as_written(why, e)), at))?;
        let places = match is_array {
            true => NanPlaces::Items,
            false => NanPlaces::One,
        };
        self.note_nan(notes, (e, at), &places);
        let cells = made.columns().last().cloned();
        let cells = cells.expect("the column that the assignment adds");
        Ok(match is_array {
            true => Items::Array(cells),
            false => Items::Single(cells),
        })
    }

    /// Notes where `e`, the part at `at`, gives or compares `NaN` in `places`, as `notes` of its call
    /// over a table of its operands state it.
    fn note_nan(&self, notes: Notes, (e, at): (&Logic, &str), places: &NanPlaces) {
        for n in notes.comparisons_nan {
            let made = ComparisonNan {
                subject: NanSubject::Calculation(e.clone()),
                places: match n.places {
                    // The items of an operand of a summary.
                    NanPlaces::Rows if n.of > 1 => NanPlaces::Items,
                    _ => places.clone(),
                },
                path: at.to_string(),
                ..n
            };
            made.added_to(&mut self.compared.borrow_mut());
        }
        let read = crate::rules::reads(e);
        for n in notes.nan_results {
            // The names of the user's values, whose constants the table does not hold.
            let infinite = |(name, x): &(&str, &Items)| {
                let (Items::Array(cells) | Items::Single(cells)) = x;
                let at = if x.shape().is_array() {
                    n.first as usize
                } else {
                    0
                };
                match cells {
                    OwnedColumn::Double(v) if read.iter().any(|r| r == name) => v
                        .get(at)
                        .filter(|v| v.is_infinite())
                        .map(|v| (name.to_string(), *v)),
                    _ => None,
                }
            };
            let shows = n.cause == Undefined::InfiniteValues && !self.withholds;
            let named = self.names.iter().filter(|_| shows);
            let made = CalculationNan {
                subject: NanSubject::Calculation(e.clone()),
                places: places.clone(),
                guarded: guarded(e, n.cause),
                infinite: named.filter_map(infinite).collect(),
                path: at.to_string(),
                ..n
            };
            made.added_to(&mut self.nan.borrow_mut());
        }
    }

    /// The value of `e`, a summary.
    fn summary(&self, e: &Logic, at: &str) -> Result<Items, Error> {
        let mut operands = Operands::default();
        let Logic::Call { op, args } = e else {
            return self.items(e, at);
        };
        if *op == Operator::Range {
            let ends = [Operator::Min, Operator::Max].map(|of| {
                let end = crate::ir::build::call(of, args.to_vec());
                let made = self.summary(&end, at).map(Items::into_cells);
                made.map_err(|e| of_range(e, &operand_path(at, of, 0), at))
            });
            let [low, high] = ends;
            return joined([low?, high?], self.settings).map(Items::Array);
        }
        if *op == Operator::OmitMissing {
            let of = self.value(&args[0], &operand_path(at, *op, 0))?;
            return of.without_missing();
        }
        let mut made = Vec::with_capacity(args.len());
        for (i, x) in args.iter().enumerate() {
            made.push(self.part(x, &operand_path(at, *op, i), &mut operands)?);
        }
        let logic = crate::ir::build::call(*op, made);
        let summary = Aggregate {
            name: &text::text(e),
            expr: &logic,
            ty: None,
        };
        let made = operands
            .table_of(e, at)?
            .summarize(&[summary], &[], self.settings);
        let (made, notes) = made.map_err(|e| below(e, at))?;
        self.note_nan(notes, (e, at), &NanPlaces::One);
        Ok(Items::Single(made.columns()[0].clone()))
    }

    /// The value of `e`, an operation over whole arrays, by the evaluator of rules.
    fn whole(&self, e: &Logic, at: &str) -> Result<Items, Error> {
        let mut operands = Operands::default();
        let Logic::Call { op, args } = e else {
            return self.items(e, at);
        };
        let mut made = Vec::with_capacity(args.len());
        for (i, x) in args.iter().enumerate() {
            made.push(match x {
                x if x.is_constant() && !matches!(x, Logic::Call { .. }) => x.clone(),
                x => {
                    let value = self.value(x, &operand_path(at, *op, i))?;
                    match (x, self.operand(x, value.clone(), &mut operands)) {
                        // The evaluator reads no field of the name `.x`.
                        (Logic::Element(_), Logic::Path(_)) => {
                            operands.read("item".to_string(), value)
                        }
                        (_, read) => read,
                    }
                }
            });
        }
        let logic = crate::ir::build::call(*op, made);
        let field = |(name, x): (&String, &Items)| {
            let ty = x.cells().stored_type().or(x.cells().kind().default_type());
            let ty = ty.expect("a type of each kind of column");
            let ty = match x {
                Items::Single(_) => ty,
                Items::Array(_) => FieldType::Vec {
                    element: Box::new(ty),
                    min_length: None,
                    max_length: None,
                    unique: false,
                },
            };
            Name::column(name.as_str()).map(|name| FieldDef::new(name, ty))
        };
        let fields = operands.names.iter().zip(&operands.values).map(field);
        let fields = fields.collect::<Result<Vec<_>, _>>();
        let fields = fields.expect("the name of an operand, which a column can have");
        let views = (operands.names.iter().zip(&operands.values)).map(|(name, x)| {
            let view = match x {
                Items::Single(x) => OwnedView::of_cell(x, 0),
                Items::Array(x) => OwnedView::of_column(x),
            };
            (&**name, view)
        });
        let scope = NamedViews(views.collect());
        let value = evaluate_over_arrays(&logic, &fields, OwnedView::of_names(&scope));
        let single = |x: Logic| Items::of_literal(&x).expect("a constant that has a type");
        match value {
            Ok(None) => {
                let mut cells = ColumnBuilder::Logical(Vec::new());
                cells.push_missing();
                Ok(Items::Single(cells.finish()?))
            }
            Ok(Some(Scalar::Bool(x))) => Ok(single(Logic::Bool(x))),
            // The one number that an operation over whole arrays gives is a length.
            Ok(Some(Scalar::Num(x))) if x <= f64::from(i32::MAX) => {
                Ok(single(Logic::Integer(x as i32)))
            }
            Ok(Some(x)) => {
                let fault = Fault::wrong(Shape::Form, expr(e), "must give", "true or false");
                let fault = fault.found(Part::Cause(x.kind()));
                Err(refused(e, RuleError::new("rule_type", at, fault)))
            }
            Err(ComputedError::Compile(mut errors)) => {
                // The hints of a comparison are those of a rule over the fields of a value.
                for why in &mut errors {
                    if let Fault::Wrong { hint, .. } = &mut *why.fault {
                        *hint = None;
                    }
                }
                let why = not_computed(e, NotComputed::Rule { at: 0, errors });
                Err(below(why, at))
            }
            Err(ComputedError::Eval(why)) => Err(match *why {
                EvalError::Undefined(cause) => {
                    let (row, count) = (0, 1);
                    let error = RowError { row, count, cause };
                    let first_row = None;
                    not_computed(
                        e,
                        NotComputed::Row {
                            at: 0,
                            error,
                            first_row,
                            guarded: None,
                        },
                    )
                }
                why => {
                    let fault = Fault::NoValue(Box::new(why));
                    refused(e, RuleError::new("rule_error", at, fault))
                }
            }),
        }
    }

    /// The value of `e`, a call of `map()`, `filter()`, `any()`, or `all()`, which gives
    /// each item of its first operand to the function that is its second.
    fn each(&self, e: &Logic, at: &str) -> Result<Items, Error> {
        let Logic::Call { op, args } = e else {
            return self.items(e, at);
        };
        let of = self.value(&args[0], &operand_path(at, *op, 0))?;
        let (of, n) = (of.cells(), of.cells().len());
        let f = args[1].body();
        let place = format!("{}{CLOSURE_BODY}", operand_path(at, *op, 1));
        let truth = |x: Option<bool>| {
            let mut cells = ColumnBuilder::Logical(Vec::new());
            match (x, &mut cells) {
                (Some(x), ColumnBuilder::Logical(c)) => c.push(i32::from(x)),
                (_, cells) => cells.push_missing(),
            }
            cells.finish().map(Items::Single)
        };
        match op {
            Operator::Map => return self.mapped(of, f, &place).map(Items::Array),
            Operator::Filter if n == 0 => return Ok(Items::Array(of.clone())),
            _ if n == 0 => return truth(Some(*op == Operator::All)),
            _ => {}
        }
        let made = self.mapped(of, f, &place)?;
        let OwnedColumn::Logical(test) = &made else {
            let what = phrase!["the condition of ", *op];
            let fault = Fault::wrong(Shape::Operand, what, "must be", "true or false");
            let found = Part::Cause(format!("of the type {}", made.kind().base_type()));
            let why = RuleError::new("rule_not_logical", place, fault.found(found));
            return Err(refused(e, why));
        };
        let holds = |of: i32| test.cells().contains(&of);
        // One item decides `any()` where it is true and `all()` where it is false, and a
        // missing one leaves the test undecided.
        let decides = *op == Operator::Any;
        match op {
            Operator::Filter => {
                let kept = (0..n as u32).filter(|i| test.cells()[*i as usize] == 1);
                if let Some(first) = test.cells().iter().position(|x| *x == i32::MIN) {
                    let missing = test.cells().iter().filter(|x| **x == i32::MIN).count();
                    return Err(refused(e, undecided(f, place, (missing, first, n))));
                }
                Ok(Items::Array(of.take(&kept.collect::<Vec<_>>())?))
            }
            _ if holds(i32::from(decides)) => truth(Some(decides)),
            _ if holds(i32::MIN) => truth(None),
            _ => truth(Some(!decides)),
        }
    }

    /// The value of `f`, the body of a function at `at`, for each item of `of`: over the
    /// whole array where every operation of the item goes item by item, and otherwise one
    /// item after another. An array without items takes the type of the value for a
    /// missing item.
    fn mapped(&self, of: &OwnedColumn, f: &Logic, at: &str) -> Result<OwnedColumn, Error> {
        let value = |x: Items| {
            let elements = self.elements.iter().cloned().chain([x]).collect();
            let shapes = self.shapes.clone();
            Calculation {
                elements,
                shapes,
                ..*self
            }
            .value(f, at)
        };
        let n = of.len();
        if self.goes_by_item(f) {
            return match value(Items::Array(of.clone()))? {
                Items::Array(x) => Ok(x),
                Items::Single(x) => x.take(&vec![0; n]),
            };
        }
        if n == 0 {
            let ty = of.stored_type().or(of.kind().default_type());
            let ty = match ty.expect("a type of each kind of column") {
                FieldType::Option { inner, .. } | FieldType::AllowMissing { inner, .. } => *inner,
                ty => ty,
            };
            let item = missing(&ty, 1, "an item")?;
            let nan = self.nan.borrow().clone();
            let compared = self.compared.borrow().clone();
            let made = value(Items::Single(item));
            *self.nan.borrow_mut() = nan;
            *self.compared.borrow_mut() = compared;
            return made.and_then(|x| x.cells().take(&[])).map_err(|_| {
                let known = "an item, so that the type of its values is known";
                let of = phrase!["the array of ", Operator::Map];
                let fault = Fault::wrong(Shape::Form, of, "must have", known);
                refused(f, RuleError::new("rule_array_literal", at, fault))
            });
        }
        let mut cells = Vec::with_capacity(n);
        let (mut nan, mut compared) = (self.nan.take(), self.compared.take());
        for i in 0..n as u32 {
            let item = Items::Single(of.take(&[i])?);
            let made = value(item).map_err(|e| at_item(e, i as usize))?;
            cells.push(made.into_cells());
            // A value of the item is one place of the array.
            for x in self.nan.take() {
                let of_item = CalculationNan {
                    places: NanPlaces::Items,
                    count: 1,
                    of: n as u64,
                    first: u64::from(i),
                    ..x
                };
                of_item.added_to(&mut nan);
            }
            for x in self.compared.take() {
                let of_item = ComparisonNan {
                    places: NanPlaces::Items,
                    count: 1,
                    of: n as u64,
                    first: u64::from(i),
                    ..x
                };
                of_item.added_to(&mut compared);
            }
        }
        self.nan.replace(nan);
        self.compared.replace(compared);
        joined(cells, self.settings)
    }

    /// Whether `e`, a part of the body of a function, gives the value for each item over
    /// the whole array of the items at once: the item stands in operations that go item by
    /// item alone, and in no place that a constant takes.
    fn goes_by_item(&self, e: &Logic) -> bool {
        use Operator as O;
        let Logic::Call { op, args } = e else {
            return !matches!(e, Logic::Array(_)) || !e.reads_element(0);
        };
        let by_item = match (self.reading_of_one(e), op) {
            (Reading::Items, O::Replace | O::ReplaceMatches) => 1,
            (Reading::Items, O::ParseDate | O::ParseLogical | O::ParseInstant) => 1,
            (Reading::Items, O::ExtractMatch | O::ExtractPart | O::WithTimeZone) => 1,
            (Reading::Items, _) => args.len(),
            (Reading::Test(n), _) => n,
            (Reading::Whole, O::In) if self.is_constants(&args[1]) => 1,
            _ => 0,
        };
        let mut args = args.iter().enumerate();
        args.all(|(i, x)| match i < by_item {
            true => self.goes_by_item(x),
            false => !x.reads_element(0),
        })
    }

    /// Whether `e` is an array of constants, none of them missing.
    fn is_constants(&self, e: &Logic) -> bool {
        match (e, self.held(e)) {
            (Logic::Array(items), _) => !items.is_empty() && !items.contains(&Logic::Null),
            (_, Some(Items::Array(x))) if !x.is_empty() => {
                (0..x.len()).all(|i| constant(x, i).is_some())
            }
            _ => false,
        }
    }
}
