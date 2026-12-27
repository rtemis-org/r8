//! Calculations over arrays and single values outside a table.
//!
//! The kernels of a table compute them: arrays of one length are the columns of a table
//! that lives for the calculation, so that `(x - mean(x)) / sd(x)` has one meaning in a
//! table and outside, integers stay integers, and a missing item is a missing cell. A
//! summary, and an operation over whole arrays, is computed first, over the length of its
//! own operands, and enters the expression around it as one value.

use std::sync::Arc;

use super::builder::ColumnBuilder;
use super::error::TableError;
use super::view::NamedViews;
use super::{Assignment, Error, OwnedColumn, OwnedView, Settings, Table, Values};
use crate::access::is_na_real;
use crate::ir::{Double, FieldDef, FieldPath, FieldType, Logic};
use crate::metadata::{ColumnKind, TableMetadata};
use crate::name::Name;
use crate::rules::calc::NotComputed;
use crate::rules::fault::expr;
use crate::rules::shapes::{ArrayShape, Reading, operand_path, reading, shape_of};
use crate::rules::{
    ComputedError, EvalError, Fault, RowError, RuleError, Scalar, Shape, evaluate_over_arrays, text,
};
use crate::table::reshape::Aggregate;

/// A value outside a table: one value, or an array of one type.
#[derive(Debug, Clone, PartialEq)]
pub enum ArrayValue {
    /// One value, the cell of a column of one, which keeps its type where it is missing.
    Single(OwnedColumn),
    /// The items of an array, of one item or of none too.
    Array(OwnedColumn),
}

impl ArrayValue {
    /// The items, or the one value.
    pub fn cells(&self) -> &OwnedColumn {
        match self {
            ArrayValue::Single(x) | ArrayValue::Array(x) => x,
        }
    }

    /// The shape of the value.
    pub fn shape(&self) -> ArrayShape {
        match self {
            ArrayValue::Single(_) => ArrayShape::Single,
            ArrayValue::Array(x) => ArrayShape::Array(Some(x.len())),
        }
    }

    /// `expression -> value`: a constant, or an array literal, of one type; `None` for
    /// another expression, and for one without a type: `missing`, and an array in which
    /// no item states it.
    pub fn of_literal(e: &Logic) -> Option<ArrayValue> {
        match e {
            Logic::Array(items) => column_of(items).map(ArrayValue::Array),
            e => column_of(std::slice::from_ref(e)).map(ArrayValue::Single),
        }
    }

    /// `(expression, names, settings) -> value`: the value of `e`, whose names are those
    /// of `names`.
    ///
    /// An operation that gives a number, a text, or a date goes item by item; a summary
    /// gives one value, which for an empty array is missing, and 0 for `sum()`; `any()` and
    /// `all()` are missing where a missing item leaves them undecided.
    ///
    /// The refusals: those of [`shape_of()`], before anything is computed, and those of
    /// [`Table::assign()`] and [`Table::summarize()`], whose rows are items here.
    ///
    /// ```
    /// use rtemis_r8::rules::{ExprPlace, NoSession, parse};
    /// use rtemis_r8::table::owned::{ArrayValue, OwnedColumn, Settings};
    ///
    /// let x = ArrayValue::Array(OwnedColumn::Integer(vec![1, 2, 6].into()));
    /// let e = parse("x - mean(x)", ExprPlace::Calculation, &NoSession).unwrap();
    /// let made = ArrayValue::calculate(&e, &[("x", &x)], &Settings::default())?;
    /// let expected = OwnedColumn::Double(vec![-2.0, -1.0, 3.0].into());
    /// assert_eq!(made, ArrayValue::Array(expected));
    /// # Ok::<(), rtemis_r8::Error>(())
    /// ```
    pub fn calculate(
        e: &Logic,
        names: &[(&str, &ArrayValue)],
        settings: &Settings,
    ) -> Result<ArrayValue, Error> {
        let shapes: Vec<_> = names.iter().map(|(n, x)| (*n, x.shape())).collect();
        shape_of(e, &shapes).map_err(|why| refused(e, why))?;
        let calculation = Calculation {
            names,
            shapes,
            settings,
        };
        calculation.value(e, "")
    }
}

/// The refusal `why` of the expression `e`.
fn refused(e: &Logic, why: RuleError) -> Error {
    let errors = vec![why];
    not_computed(e, NotComputed::Rule { at: 0, errors })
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
    values: Vec<ArrayValue>,
}

impl Operands {
    /// The operand `x`, written `text`, as the expression that reads it.
    fn read(&mut self, text: String, x: ArrayValue) -> Logic {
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

    /// The table of the operands, a row for each item, and a single value in each row.
    fn table(self) -> Result<Table, Error> {
        let array = self.values.iter().find(|x| x.shape().is_array());
        let rows = array.map_or(1, |x| x.cells().len());
        let columns = self.values.into_iter().map(|x| match x {
            ArrayValue::Single(x) if rows != 1 => x.take(&vec![0; rows]),
            ArrayValue::Single(x) | ArrayValue::Array(x) => Ok(x),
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
    names: &'c [(&'c str, &'c ArrayValue)],
    shapes: Vec<(&'c str, ArrayShape)>,
    settings: &'c Settings,
}

impl Calculation<'_> {
    fn reading(&self, e: &Logic) -> Reading {
        let Logic::Call { op, args } = e else {
            return Reading::Items;
        };
        let shape = |x| shape_of(x, &self.shapes).unwrap_or(ArrayShape::Single);
        reading(*op, &args.iter().map(shape).collect::<Vec<_>>())
    }

    fn held(&self, e: &Logic) -> Option<&ArrayValue> {
        let Logic::Path(p) = e else { return None };
        let name = p.names().join(".");
        let found = self.names.iter().find(|(n, _)| *n == name);
        found.map(|(_, x)| *x)
    }

    /// The value of `e`, which stands at `at` in the whole expression.
    fn value(&self, e: &Logic, at: &str) -> Result<ArrayValue, Error> {
        if let Some(x) = self.held(e) {
            return Ok(x.clone());
        }
        if let Some(x) = ArrayValue::of_literal(e) {
            return Ok(x);
        }
        if let Logic::Array(_) = e {
            let an_item = "an item that is not missing, so that its type is known";
            let fault = Fault::wrong(Shape::Form, expr(e), "must have", an_item);
            return Err(refused(e, RuleError::new("rule_array_literal", at, fault)));
        }
        match self.reading(e) {
            Reading::Whole => self.whole(e, at),
            Reading::Summary(_) => self.summary(e, at),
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
                Some(ArrayValue::Array(of)) if i >= first => self.constants(x, of, operands),
                _ if i >= first && matches!(x, Logic::Array(_)) => x.clone(),
                _ => self.part(x, &operand_path(at, *op, i), operands)?,
            });
        }
        Ok(crate::ir::build::call(*op, made))
    }

    /// The array `x`, which `e` reads, as an array literal, where constants hold it.
    fn constants(&self, e: &Logic, x: &OwnedColumn, operands: &mut Operands) -> Logic {
        let items: Option<Vec<Logic>> = (0..x.len()).map(|i| constant(x, i)).collect();
        match items {
            Some(items) => Logic::Array(items.into()),
            None => operands.read(text::text(e), ArrayValue::Array(x.clone())),
        }
    }

    /// The operand `x`, the value of `e`: a constant where one holds it, which a parameter
    /// such as the probability of `quantile()` has to be.
    fn operand(&self, e: &Logic, x: ArrayValue, operands: &mut Operands) -> Logic {
        let name = match e {
            Logic::Path(p) => p.names().join("."),
            e => text::text(e),
        };
        match &x {
            ArrayValue::Single(of) => {
                constant(of, 0).unwrap_or_else(|| operands.read(name, x.clone()))
            }
            ArrayValue::Array(_) => operands.read(name, x),
        }
    }

    /// The value of `e`, an operation that goes item by item.
    fn items(&self, e: &Logic, at: &str) -> Result<ArrayValue, Error> {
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
        let made = operands.table()?.assign(&[values], &[], self.settings);
        let (made, _) = made.map_err(|e| below(e, at))?;
        let cells = made.columns().last().cloned();
        let cells = cells.expect("the column that the assignment adds");
        Ok(match is_array {
            true => ArrayValue::Array(cells),
            false => ArrayValue::Single(cells),
        })
    }

    /// The value of `e`, a summary.
    fn summary(&self, e: &Logic, at: &str) -> Result<ArrayValue, Error> {
        let mut operands = Operands::default();
        let Logic::Call { op, args } = e else {
            return self.items(e, at);
        };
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
        let made = operands.table()?.summarize(&[summary], &[], self.settings);
        let (made, _) = made.map_err(|e| below(e, at))?;
        Ok(ArrayValue::Single(made.columns()[0].clone()))
    }

    /// The value of `e`, an operation over whole arrays, by the evaluator of rules.
    fn whole(&self, e: &Logic, at: &str) -> Result<ArrayValue, Error> {
        let mut operands = Operands::default();
        let Logic::Call { op, args } = e else {
            return self.items(e, at);
        };
        let mut made = Vec::with_capacity(args.len());
        for (i, x) in args.iter().enumerate() {
            made.push(match x {
                Logic::Closure(_) => {
                    self.read_names(x, &mut operands);
                    x.clone()
                }
                x if x.is_constant() && !matches!(x, Logic::Call { .. }) => x.clone(),
                x => {
                    let value = self.value(x, &operand_path(at, *op, i))?;
                    self.operand(x, value, &mut operands)
                }
            });
        }
        let logic = crate::ir::build::call(*op, made);
        let field = |(name, x): (&String, &ArrayValue)| {
            let ty = x.cells().stored_type().or(x.cells().kind().default_type());
            let ty = ty.expect("a type of each kind of column");
            let ty = match x {
                ArrayValue::Single(_) => ty,
                ArrayValue::Array(_) => FieldType::Vec {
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
                ArrayValue::Single(x) => OwnedView::of_cell(x, 0),
                ArrayValue::Array(x) => OwnedView::of_column(x),
            };
            (&**name, view)
        });
        let scope = NamedViews(views.collect());
        let value = evaluate_over_arrays(&logic, &fields, OwnedView::of_names(&scope));
        let single = |x: Logic| ArrayValue::of_literal(&x).expect("a constant that has a type");
        match value {
            Ok(None) => {
                let mut cells = ColumnBuilder::Logical(Vec::new());
                cells.push_missing();
                Ok(ArrayValue::Single(cells.finish()?))
            }
            Ok(Some(Scalar::Bool(x))) => Ok(single(Logic::Bool(x))),
            // The one number that an operation over whole arrays gives is a length.
            Ok(Some(Scalar::Num(x))) if x <= f64::from(i32::MAX) => {
                Ok(single(Logic::Integer(x as i32)))
            }
            Ok(Some(x)) => {
                let fault = Fault::wrong(Shape::Form, expr(e), "must give", "true or false");
                let fault = fault.found(crate::rules::Part::Cause(x.kind()));
                Err(refused(e, RuleError::new("rule_type", at, fault)))
            }
            Err(ComputedError::Compile(errors)) => {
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

    /// Adds the values that the body of the function `e` reads to `operands`.
    fn read_names(&self, e: &Logic, operands: &mut Operands) {
        if let (Some(x), Logic::Path(p)) = (self.held(e), e) {
            operands.read(p.names().join("."), x.clone());
        }
        match e {
            Logic::Closure(c) => self.read_names(c.body(), operands),
            e => (e.operands().iter()).for_each(|x| self.read_names(x, operands)),
        }
    }
}
