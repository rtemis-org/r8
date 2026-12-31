//! The map of a function over the columns of a table.

use super::arrays::Items;
use super::error::TableError;
use super::results::table;
use super::{Error, Notes, Settings, Table};
use crate::access::ColumnFacts;
use crate::diagnostic::calculation_nan::{CalculationNan, NanSubject};
use crate::diagnostic::call::{call, expression};
use crate::diagnostic::comparison_nan::ComparisonNan;
use crate::ir::{Closure, Element, FieldPath, Logic, Operator, Spelling, build};
use crate::metadata::TableMetadata;
use crate::rules::calc::NotComputed;
use crate::rules::fault::{Part, Phrase, expr, names, phrase};
use crate::rules::shapes::{ArrayShape, shape_of};
use crate::rules::{Among, Fault, ItemsMissing, RuleError, Shape};

/// The function, by its qualified name.
const MAP: &str = "R8::map";

/// The most columns that the suggestion of a refusal names.
const NAMED: usize = 3;

/// The cells that each `filter()` of a function leaves out, with the column that its
/// condition reads.
type LeftOut = Vec<(ItemsMissing, Logic)>;

impl Table {
    /// `(table, function, settings) -> (table, notes)`: a column for each column of the
    /// table, of its name, that holds the value of `function` for it; the cells that each
    /// `filter()` in the function leaves out because its condition is missing; and where an
    /// operation gives `NaN`.
    ///
    /// The element of `function` is a column, an array, and every other name in it is a
    /// column of the table. The result has the rows of the function's value: one row for
    /// one value, such as `mean()`, two for `range()`, and the rows of the table for
    /// `|v| v - mean(v)`. It is a raven: the type, the rules, the units, and the
    /// descriptions of the table are of its own values. A column computed from a sensitive
    /// column is sensitive.
    ///
    /// The refusals: those of [`shape_of()`]; a name that is no column; a function whose
    /// values differ in number between columns; the columns that the function cannot
    /// read, named together; and a value that is undefined ([`super::ArrayValue::calculate()`]).
    ///
    /// ```
    /// use rtemis_r8::ir::Logic;
    /// use rtemis_r8::rules::{ExprPlace, NoSession, parse};
    /// use rtemis_r8::table::owned::{OwnedColumn, Settings, Table};
    /// # use rtemis_r8::metadata::TableMetadata;
    /// # use rtemis_r8::table::owned::ColumnNames;
    /// # use std::sync::Arc;
    /// # let columns = vec![OwnedColumn::Integer(vec![61, 40, 52].into())];
    /// # let names = Arc::new(ColumnNames::from_iter(["age"]));
    /// # let visits = Table::new(3, names, columns, Arc::new(TableMetadata::empty(1))).unwrap();
    ///
    /// let Logic::Call { args, .. } = parse("map(x, range)", ExprPlace::Calculation, &NoSession).unwrap()
    /// else { unreachable!() };
    /// let Logic::Closure(range) = &args[1] else { unreachable!() };
    /// let (ends, _) = visits.map_columns(range, &Settings::default())?;
    /// assert_eq!(ends.columns()[0], OwnedColumn::Integer(vec![40, 61].into()));
    /// # Ok::<(), rtemis_r8::Error>(())
    /// ```
    pub fn map_columns(
        &self,
        function: &Closure,
        settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        let element = Element::new(0, &[] as &[&str], function.written().clone());
        let made = self.mapped(function.body(), function.written().name(), settings);
        let made = made.map(|(t, mut left_out, of_nan)| {
            // The conditions name the element, which stands for each column.
            if let Ok(element) = element {
                let element = Logic::Element(Box::new(element));
                for (x, column) in &mut left_out {
                    x.condition = x.condition.replaced(column, &element);
                }
            }
            let mut all = Vec::new();
            left_out.into_iter().for_each(|(x, _)| x.added_to(&mut all));
            let notes = Notes {
                items_missing: all,
                ..of_nan
            };
            (t, notes)
        });
        made.map_err(|why| TableError::from(why).of_call(MAP, self))
    }

    fn mapped(
        &self,
        f: &Logic,
        element: &str,
        settings: &Settings,
    ) -> Result<(Table, LeftOut, Notes), Error> {
        let rows = self.mapped_rows(f, element)?;
        let sensitive = self.sensitive_places();
        let is_sensitive = |i: usize| sensitive.binary_search(&i).is_ok();
        let mut read = Vec::new();
        for name in crate::rules::reads(f) {
            read.extend(self.names().find(&name).first().map(|i| (name, i)));
        }
        let reads_sensitive = read.iter().any(|(_, i)| is_sensitive(*i));
        let read: Vec<_> = (read.iter())
            .map(|(name, i)| (&**name, Items::Array(self.columns()[*i].clone())))
            .collect();
        let mut left_out = Vec::new();
        let mut notes = Notes::default();
        let mut columns = Vec::with_capacity(self.columns().len());
        let mut metadata = TableMetadata::builder(self.columns().len());
        let mut refused = Vec::new();
        for (i, (name, x)) in self.names().iter().zip(self.columns()).enumerate() {
            let of = path(name).expect("the name of a column");
            let e = f.with_element(&of);
            let e = e.expect("a function whose shape is checked");
            let x = Items::Array(x.clone());
            let mut values = vec![(name, &x)];
            values.extend(read.iter().map(|(n, x)| (*n, x)));
            let sensitive = reads_sensitive || is_sensitive(i);
            match Items::calculated(&e, &values, sensitive, settings) {
                Ok((made, n)) if refused.is_empty() => {
                    left_out.extend(n.items_missing.into_iter().map(|x| (x, of.clone())));
                    let compared = n.comparisons_nan.into_iter().next();
                    notes
                        .comparisons_nan
                        .extend(compared.map(|x| ComparisonNan {
                            subject: NanSubject::Column(name.to_string()),
                            ..x
                        }));
                    let nan = n.nan_results.into_iter().next();
                    notes.nan_results.extend(nan.map(|x| CalculationNan {
                        subject: NanSubject::Column(name.to_string()),
                        guarded: None,
                        ..x
                    }));
                    let made = made.into_cells();
                    let facts = ColumnFacts {
                        sensitive,
                        ..ColumnFacts::default()
                    };
                    metadata.push(made.stored_type(), facts);
                    columns.push(made);
                }
                Ok(_) => {}
                Err(why) => refused.push((i, fault_of(why)?)),
            }
        }
        if !refused.is_empty() {
            return Err(refusal(self.not_read(&refused)));
        }
        let made = table(None, rows, self.names().iter(), columns, metadata.finish());
        Ok((made, left_out, notes))
    }

    /// The places of the sensitive columns, in order.
    fn sensitive_places(&self) -> Vec<usize> {
        if !self.has_sensitive() {
            return Vec::new();
        }
        let columns = self.sensitive_columns();
        let found = columns.iter().map(|(n, _)| self.names().find(n).first());
        found.flatten().collect()
    }

    /// The number of values that `f`, the body of a function whose element is written
    /// `element`, gives for each column.
    fn mapped_rows(&self, f: &Logic, element: &str) -> Result<usize, Error> {
        let shape = self.mapped_shape(f, element).map_err(|mut why| {
            match &mut *why.fault {
                // `.x.dose`, which is read as a field of one item.
                Fault::NoFields { held, .. } => *held = phrase!["an array"],
                Fault::Unknown { name, .. } => {
                    *why.fault = Fault::unknown(name, Among::Columns, self.names().iter());
                }
                // `any(.x, .x > 2)` reads two elements of one name.
                Fault::Wrong {
                    hint: hint @ Some(_),
                    ..
                } if element == crate::ir::closure::ELEMENT => *hint = self.hint_with_name(f),
                _ => {}
            }
            refusal(why)
        })?;
        match shape {
            ArrayShape::Single => Ok(1),
            ArrayShape::Array(Some(n)) => Ok(n),
            ArrayShape::Array(None) => {
                let what = phrase!["the function of ", Operator::Map];
                let kept = phrase![
                    "the values that ",
                    Operator::Filter,
                    " keeps, which can be more for one column than for another"
                ];
                let fault =
                    Fault::wrong(Shape::Operand, what, "must give", "columns of one length");
                // The function whole, so that the suggestion runs as `f`.
                let count = build::call(Operator::Length, vec![f.clone()]);
                let count = Closure::new(Spelling::of(element), count);
                let count = expr(&Logic::Closure(Box::new(count)));
                let fault = (fault.found(kept)).hint(phrase!["to count them, write ", count]);
                Err(refusal(RuleError::new("rule_type", "", fault)))
            }
        }
    }

    /// The shape of `f`, whose element, a column, is read by the name `element`.
    fn mapped_shape(&self, f: &Logic, element: &str) -> Result<ArrayShape, RuleError> {
        let column = ArrayShape::Array(Some(self.rows()));
        let mut names = vec![(element, column)];
        names.extend(self.names().iter().map(|n| (n, column)));
        let e = path(element).and_then(|of| f.with_element(&of));
        shape_of(e.as_ref().unwrap_or(f), &names)
    }

    /// The hint of the refusal of `f`, a function without a name for its element, that
    /// gives the element one.
    fn hint_with_name(&self, f: &Logic) -> Option<Phrase> {
        let mut own = "col".to_string();
        while self.names().find(&own).first().is_some() {
            own.push('_');
        }
        let why = self.mapped_shape(f, &own).err()?;
        let Fault::Wrong { hint: Some(h), .. } = *why.fault else {
            return None;
        };
        // Each call that the hint shows stands in the function, `|col| any(col, .x > 2)`.
        let (of, spelling) = (path(&own)?, Spelling::of(&own));
        let element = Element::new(0, &[] as &[&str], spelling.clone()).ok()?;
        let element = Logic::Element(Box::new(element));
        let named = |part| match part {
            Part::Expr(x) => {
                let body = x.replaced(&of, &element);
                expr(&Logic::Closure(Box::new(Closure::new(
                    spelling.clone(),
                    body,
                ))))
            }
            part => part,
        };
        Some(Phrase(h.0.into_iter().map(named).collect()))
    }

    /// The one refusal of the columns `refused`, each at its place with why the function
    /// does not read it: the first reason, with every column that it holds of.
    fn not_read(&self, refused: &[(usize, RuleError)]) -> RuleError {
        let parts = |(i, why): &(usize, RuleError)| match &*why.fault {
            Fault::Wrong {
                subject,
                verb,
                expected,
                found,
                ..
            } if *subject == Phrase(vec![expr(&path(self.names().get(*i))?)]) => {
                Some((*verb, expected.clone(), found.clone()))
            }
            _ => None,
        };
        let mut first = refused[0].1.clone();
        let Some((verb, expected, _)) = parts(&refused[0]) else {
            return first;
        };
        let (mut places, mut found) = (Vec::new(), Vec::new());
        for x in refused {
            if let Some((_, _, kind)) = parts(x).filter(|p| (p.0, &p.1) == (verb, &expected)) {
                places.push(x.0);
                let kind = kind.map(|k| Part::Group(k.0));
                found.extend(kind.filter(|k| !found.contains(k)));
            }
        }
        let name = |i: &usize| self.names().get(*i);
        let subject = match &places[..] {
            [_] => phrase![names(places.iter().map(name), "and")],
            _ => phrase!["each of ", names(places.iter().map(name), "and")],
        };
        let mut fault = Fault::wrong(Shape::Operand, subject, verb, expected);
        if !found.is_empty() {
            fault = fault.found(Part::Series(found, "or"));
        }
        let refused: Vec<usize> = refused.iter().map(|x| x.0).collect();
        first.fault = Box::new(fault.hint_of(self.keeping(&refused)));
        first
    }

    /// How to leave the columns at `refused` out before the map: a selection of the base
    /// type of the others where they have one that no refused column has, and else the names
    /// of a few columns; `None` where no column is left, or where the names are many.
    fn keeping(&self, refused: &[usize]) -> Option<Phrase> {
        let kind = |i: usize| self.columns()[i].kind().base_type();
        let kept = (0..self.columns().len()).filter(|i| refused.binary_search(i).is_err());
        let mut kinds: Vec<_> = kept.map(kind).collect();
        kinds.sort_unstable();
        kinds.dedup();
        let to = match refused.len() {
            1 => "to leave it out, first write ",
            _ => "to leave them out, first write ",
        };
        let names: Vec<&str> = refused.iter().map(|i| self.names().get(*i)).collect();
        let by_name = call("R8::drop", &[("columns", names.into())]);
        match &kinds[..] {
            [] => None,
            [one] if refused.iter().all(|i| kind(*i) != *one) => {
                let doubles = [
                    Logic::String("base_type".into()),
                    Logic::Array([Logic::String((*one).into())].into()),
                ];
                let each = expression(&build::call(Operator::Each, doubles.into()));
                let by_type = call("R8::select", &[("columns", each)]);
                Some(phrase![to, Part::Choice(Box::new([by_type, by_name]))])
            }
            _ if refused.len() <= NAMED => Some(phrase![to, Part::Call(Box::new(by_name))]),
            _ => None,
        }
    }
}

/// The path of the column `name`.
fn path(name: &str) -> Option<Logic> {
    FieldPath::new(&[name]).ok().map(Logic::Path)
}

/// The refusal `why` of a map, which states what it refuses.
fn refusal(why: RuleError) -> Error {
    let errors = vec![why];
    let why = NotComputed::Entry { at: 0, errors };
    super::assign::not_computed(&[], &[], why, false).into()
}

/// Why a column does not fit the function; every other error is that of the map.
fn fault_of(e: Error) -> Result<RuleError, Error> {
    let mut why = TableError::from(e);
    if let TableError::NotComputed { why, .. } = &mut why
        && let NotComputed::Rule { errors, .. } = &mut **why
        && !errors.is_empty()
    {
        return Ok(errors.swap_remove(0));
    }
    Err(why.into())
}
