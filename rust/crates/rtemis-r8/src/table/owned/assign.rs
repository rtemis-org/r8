//! The assignment of columns to a table of the core.

use std::borrow::Cow;

use super::call::{Notes, Settings};
use super::results::{COMPUTED, assembled, store_checked};
use super::{OwnedColumn, OwnedTable, OwnedView, TableError, TypedTable};
use crate::access::{ColumnFacts, column_type, infer_column_type};
use crate::diagnostic::tables::Taking;
use crate::ir::{FieldType, Logic};
use crate::memory::{Budget, try_zeros};
use crate::metadata::{TableMetadata, is_default};
use crate::name_index::NameIndex;
use crate::problem::Segment;
use crate::rules::calc::{Data, Grouping, NoFunctions, Output, compute_grouped_into};
use crate::table::assign::{AssignCall, Assigned, GivenColumn, NotAssigned, Source, assign};
use crate::table::part::{check_part, units_refusal};

/// The qualified name of the function of an assignment.
const FUNCTION: &str = "R8::set";

/// A column that a call gives a table ([`TypedTable::assign()`]).
#[derive(Debug, Clone, Copy)]
pub struct Assignment<'a> {
    /// The name of the column.
    pub column: &'a str,
    /// Its cells.
    pub values: Values<'a>,
    /// The type that the call states for it.
    pub ty: Option<&'a FieldType>,
}

/// The cells that a call gives a column.
#[derive(Debug, Clone, Copy)]
pub enum Values<'a> {
    /// These cells.
    Cells(&'a OwnedColumn),
    /// The value of this expression in each row, without an `each()`, which
    /// [`crate::rules::calc::expand()`] replaces by an expression for each column
    /// of its selection.
    Expr(&'a Logic),
}

/// The buffers of the core for the computed columns of doubles, one for each
/// expression. The compiled kernel runs only over a buffer that the caller of
/// the computation gives.
struct Buffers(Vec<Vec<f64>>);

impl Output for Buffers {
    fn doubles(&mut self, at: usize, n: usize) -> Option<&mut [f64]> {
        Some(&mut self.0[at])
            .filter(|b| b.len() == n)
            .map(|b| &mut **b)
    }
}

/// The cells of an assignment, with the unit of its expression.
struct Assigning {
    cells: OwnedColumn,
    unit: Option<String>,
}

impl TypedTable<'_> {
    /// `(table, columns) -> (table, notes)`: the table with each column of
    /// `assignments` replaced or added, a table of the same type that shares the
    /// other columns.
    ///
    /// An expression reads the columns of this table, and an aggregate in it is
    /// over the row's group by the columns `by`, or over the table without them.
    /// A replaced column keeps its type and an added one takes the type of its
    /// cells, unless the assignment states a type, which a column that the table's
    /// type declares does not take. The given columns are checked against their
    /// types, with the rules that read them and the columns that those rules read,
    /// in one pass, and are stored as their types state.
    ///
    /// The refusals: an expression that computes no column
    /// ([`TableError::NotComputed`]), a typed function that it calls among them; a
    /// computed column in another unit than its declaration's
    /// ([`TableError::Refused`]); the problems of the names, the types, the cells,
    /// and the rules, and a given column of another length than the table
    /// (`column_length`), one cell included ([`TableError::Invalid`]); and the memory
    /// ([`TableError::Memory`]). `memory_limit` covers the grouping by `by`; the
    /// allocator alone refuses the memory of the columns.
    ///
    /// The notes state no change of storage of a column whose type the assignment
    /// states.
    pub fn assign(
        &self,
        assignments: &[Assignment<'_>],
        by: &[&str],
        settings: &Settings,
    ) -> Result<(OwnedTable, Notes), TableError> {
        let (x, def) = (self.table, self.def);
        let name = x.type_name().expect("the type of a typed table");
        let budget = Budget::new(FUNCTION, settings.memory_limit);
        let assigning = self.assigning(assignments, by, settings, &budget)?;
        let given: Vec<GivenColumn<'_>> = assignments
            .iter()
            .zip(&assigning)
            .map(|(a, c)| given_column(a, c))
            .collect();
        let units = given.iter().map(|g| (g.name, g.unit));
        if let Some(r) = units_refusal(units, &def.columns, name, |_| Taking::Computed) {
            return Err(TableError::Refused(Box::new(r)));
        }
        let held = |i: usize| {
            let cells = OwnedView::of_column(&x.columns()[i]);
            let ty = column_type(x.metadata(), i, x.names().get(i), None, cells, cells);
            ty.ok().map(Cow::into_owned)
        };
        let mut a = assign(
            def,
            name,
            x.metadata(),
            &|n| x.names().find(n).first(),
            &|i| Cow::Borrowed(x.names().get(i)),
            &held,
            &given,
            true,
            true,
            AssignCall::Set {
                facts: None,
                statements: &[],
            },
        )
        .map_err(|e| match e {
            NotAssigned::Problems(p) => TableError::Invalid(p),
            NotAssigned::Refused(_) => unreachable!("a write alone refuses its names"),
        })?;
        // A table whose columns all change takes the length of the first column of
        // the result, against which the check of the part refuses another length
        // (`column_length`); no length is recycled.
        let keeps = a.columns.iter().any(|s| matches!(s, Source::X(_)));
        let rows = match a.columns.first() {
            Some(&Source::Given(j)) if !keeps && !(x.columns().is_empty() && x.rows() > 0) => {
                assigning[j].cells.len()
            }
            _ => x.rows(),
        };
        let cells: Vec<(&str, OwnedColumn)> = assignments
            .iter()
            .zip(&assigning)
            .map(|(a, c)| (a.column, c.cells.clone()))
            .collect();
        let part = part_table(x, &a, &given, &cells, rows);
        let own = x.metadata().rules();
        let checked = check_part(OwnedView::new(&part), &a.part, def, own, self.docs)
            .map_err(TableError::Invalid)?;
        let facts_dropped = std::mem::take(&mut a.dropped);
        let (made, mut changes) = assembled(self, a, rows, &cells, |columns, taken| {
            store_checked(columns, taken, checked)
        })?;
        changes.retain(|c| {
            let stated = |name: &str| {
                assignments
                    .iter()
                    .any(|a| a.column == name && a.ty.is_some())
            };
            c.is_permitted() || !matches!(c.segments.first(), Some(Segment::Column(n)) if stated(n))
        });
        let notes = Notes {
            changes,
            facts_dropped,
            memory_share: budget.share(),
        };
        Ok((made, notes))
    }

    /// The cells of each of `assignments`, those of its expression computed in one
    /// pass over the table.
    fn assigning(
        &self,
        assignments: &[Assignment<'_>],
        by: &[&str],
        settings: &Settings,
        budget: &Budget<'_>,
    ) -> Result<Vec<Assigning>, TableError> {
        let (mut names, mut exprs, mut types) = (Vec::new(), Vec::new(), Vec::new());
        for a in assignments {
            if let Values::Expr(e) = a.values {
                names.push(a.column);
                exprs.push(e);
                types.push(a.ty.cloned());
            }
        }
        let mut computed = Vec::new().into_iter();
        if !exprs.is_empty() {
            // Each buffer is reserved before a cell is computed, zeroed by the
            // allocator, so that one that a column of another kind leaves is
            // never written.
            let rows = self.table.rows();
            let buffers = exprs.iter().map(|_| try_zeros(rows, COMPUTED));
            let mut buffers = Buffers(buffers.collect::<Result<_, _>>()?);
            let made = compute_grouped_into(
                OwnedView::new(self.table),
                self.def,
                Grouping::By(by, (!by.is_empty()).then_some(budget)),
                &exprs,
                &types,
                self.docs,
                &NoFunctions,
                false,
                settings.threads,
                &mut buffers,
                None,
            )
            .map_err(|why| TableError::NotComputed {
                columns: names.iter().map(|n| n.to_string()).collect(),
                why: Box::new(why),
            })?;
            let columns = made.columns.into_iter().zip(buffers.0).zip(names);
            computed = columns
                .map(|((c, buffer), name)| {
                    let data = c.data.unwrap_or(Data::Double(buffer));
                    let cells = OwnedColumn::of_data(data, c.zone, name)?;
                    Ok(Assigning {
                        cells,
                        unit: c.unit,
                    })
                })
                .collect::<Result<Vec<_>, TableError>>()?
                .into_iter();
        }
        let cells = |a: &Assignment<'_>| match a.values {
            Values::Cells(x) => Assigning {
                cells: x.clone(),
                unit: None,
            },
            Values::Expr(_) => computed.next().expect("a column for each expression"),
        };
        Ok(assignments.iter().map(cells).collect())
    }
}

/// The description of the assignment `a` of the cells of `c`.
fn given_column<'a>(a: &Assignment<'a>, c: &'a Assigning) -> GivenColumn<'a> {
    let cells = OwnedView::of_column(&c.cells);
    let is_computed = matches!(a.values, Values::Expr(_));
    GivenColumn {
        name: a.column,
        stated_type: a.ty.cloned(),
        computed_type: is_computed.then(|| c.cells.kind().default_type()).flatten(),
        unit: c.unit.as_deref(),
        inferred_type: infer_column_type(cells, a.column, cells).filter(|t| !is_default(t)),
        ..GivenColumn::default()
    }
}

/// The columns of `x` and of `cells` that the check of the part `a.part` reads,
/// of `rows` rows, as a table of no type: a column that the part declares stores
/// no type, one of `x` keeps its type, and a given one takes that of its cells.
fn part_table(
    x: &OwnedTable,
    a: &Assigned<'_>,
    given: &[GivenColumn<'_>],
    cells: &[(&str, OwnedColumn)],
    rows: usize,
) -> OwnedTable {
    let (part, declared) = (&a.part, &a.part.declared);
    let index = NameIndex::new(declared.len());
    let mut stored = TableMetadata::builder(part.columns.len());
    let mut names = Vec::with_capacity(part.columns.len());
    let mut columns = Vec::with_capacity(part.columns.len());
    for &k in &part.columns {
        let (name, column, ty) = match a.columns[k] {
            Source::X(i) => (
                x.names().get(i),
                &x.columns()[i],
                x.metadata().stored_type(i),
            ),
            Source::Given(j) => (cells[j].0, &cells[j].1, given[j].inferred_type.as_ref()),
        };
        let own = index.find(name, |d| declared[d].name.as_str()).first();
        let ty = ty.filter(|_| own.is_none()).cloned();
        stored.push(ty, ColumnFacts::default());
        names.push(name);
        columns.push(column.clone());
    }
    let metadata = part.meta.clone().unwrap_or_else(|| stored.finish());
    OwnedTable::of_part(rows, names.into_iter().collect(), columns, metadata)
}

#[cfg(test)]
mod tests;
