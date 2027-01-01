//! The assignment of columns to a table of the core.

use std::borrow::Cow;

use super::call::{Notes, Settings};
use super::nan_results::{comparisons_nan, explained, nan_results};
use super::results::{assembled, part_table, store_checked};
use super::{ConvertOptions, Error, OwnedColumn, OwnedView, Table, TableError};
use crate::access::{ColumnFacts, column_type, infer_column_type};
use crate::diagnostic::Suggestion;
use crate::diagnostic::calculation_nan::NanPlaces;
use crate::diagnostic::call::{CallExpr, call, field_type, logical, reference, suggested};
use crate::diagnostic::tables::Taking;
use crate::ir::build::with_missing;
use crate::ir::{FieldType, Logic, Operator};
use crate::memory::{Budget, try_zeros};
use crate::metadata::{ColumnKind, is_default};
use crate::name_index::NameIndex;
use crate::problem::{Problem, Segment};
use crate::rules::calc::{
    COMPUTED, ComputedType, Data, Entry, Expansion, Grouping, Naming, NoFunctions, NotComputed,
    Output, compute_grouped_into, expand, holds_each, kinds,
};
use crate::rules::fault::{Fault, Part, Shape, phrase};
use crate::rules::{RuleError, calls};
use crate::table::assign::{AssignCall, Assigned, GivenColumn, NotAssigned, Source, assign};
use crate::table::facts::{Facts, Statement, StatementFault, stated_unit_refusal, unknown_column};
use crate::table::part::{Numbers, check_part, sensitive_refusal, units_refusal};
use crate::table::text_marks::TextMarks;
use crate::validate::ValueError;

/// The qualified name of the function of an assignment.
pub(super) const FUNCTION: &str = "R8::set";

/// A column that a call gives a table ([`Table::assign()`]).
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
    /// The cells that the table has in the column of this name, converted to the type
    /// that the call states, which keeps the facts of the column.
    Held,
    /// These cells, to which the call converts those that the table has in the column of
    /// this name, which keeps its facts.
    Converted(ConvertedCells<'a>),
    /// The value of this expression in each row; with an `each()`, a column for each
    /// column of its selection, named after that column and the assignment's name.
    Expr(&'a Logic),
}

/// The cells to which a call converts those of a column. A conversion of this crate alone
/// states that distinct cells stay distinct, so that a unique column keeps its mark without
/// a check of its cells.
#[derive(Debug, Clone, Copy)]
pub struct ConvertedCells<'a> {
    pub(super) cells: &'a OwnedColumn,
    pub(super) keeps_distinct: bool,
}

impl<'a> ConvertedCells<'a> {
    /// The cells `cells`, of which two may be equal where those of the table are distinct.
    pub fn new(cells: &'a OwnedColumn) -> ConvertedCells<'a> {
        ConvertedCells {
            cells,
            keeps_distinct: false,
        }
    }

    /// The cells `cells` of a conversion that gives distinct cells for distinct ones,
    /// missing cells aside, so that a unique column stays unique.
    pub(super) fn distinct(cells: &'a OwnedColumn) -> ConvertedCells<'a> {
        ConvertedCells {
            cells,
            keeps_distinct: true,
        }
    }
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

/// The cells of each column that a call gives, with its name.
type Cells<'a> = Vec<(&'a str, OwnedColumn)>;

/// The expressions of a call, in order.
pub(super) struct Expressions<'a> {
    /// The column of each.
    pub names: Vec<&'a str>,
    pub exprs: Vec<&'a Logic>,
    /// The type that the call states for each.
    pub types: Vec<Option<FieldType>>,
}

impl Expressions<'_> {
    /// The refusal of the expressions, each of one value of a group by `groups`,
    /// that compute no column.
    pub(super) fn refused(&self, groups: &[&str], why: NotComputed) -> TableError {
        not_computed(&self.names, groups, why, false)
    }
}

/// The refusal of the first of `exprs` that calls a typed function (`rule_call`):
/// the core holds the body of none, and the type of a table, which the expressions
/// are compiled under, declares none.
pub(super) fn without_calls<'a>(
    exprs: impl IntoIterator<Item = &'a Logic>,
) -> Result<(), NotComputed> {
    for (at, e) in exprs.into_iter().enumerate() {
        if let Some(f) = calls(e).first() {
            let f = Part::TypedFunction(f.to_string());
            let fault = Fault::required(
                Shape::Place,
                "the expression",
                "must call",
                phrase!["the functions of ", Part::Function("R8::calc"), " alone"],
            )
            .found(f.clone())
            .hint(phrase![
                "call ",
                f,
                " first, and use its result as a column"
            ]);
            let errors = vec![RuleError::new("rule_call", "", fault)];
            return Err(NotComputed::Rule { at, errors });
        }
    }
    Ok(())
}

/// The refusal `why` of the expressions that compute no columns `names`, each of
/// one value of a group by `groups`, over no rows where `no_rows`.
pub(super) fn not_computed(
    names: &[&str],
    groups: &[&str],
    why: NotComputed,
    no_rows: bool,
) -> TableError {
    TableError::NotComputed {
        columns: names.iter().map(ToString::to_string).collect(),
        groups: groups.iter().map(ToString::to_string).collect(),
        why: Box::new(why),
        no_rows,
    }
}

impl Table {
    /// `(table, columns) -> (table, notes)`: the table with each column of
    /// `assignments` replaced or added, a table of the same type that shares the
    /// other columns. An expression that holds an `each()` gives a column for each
    /// column of its selection, of the type that the assignment states, as
    /// [`Table::summarize()`] names them.
    ///
    /// An expression reads the columns of this table, and an aggregate in it is
    /// over the row's group by the columns `by`, or over the table without them.
    /// A column computed from a sensitive column is sensitive, and so are the new cells of
    /// a sensitive column.
    /// A replaced column keeps its type and an added one takes the type of its
    /// cells, unless the assignment states a type, which a column that the table's
    /// type declares does not take. The given columns are checked against their
    /// types, with the rules that read them and the columns that those rules read,
    /// in one pass, and are stored as their types state. A name, a type, or a unit
    /// that the table does not take is refused before an expression is computed.
    ///
    /// An expression that calls a typed function is refused, as
    /// [`Table::summarize()`] refuses it.
    ///
    /// The refusals: an expression that computes no column; a computed column in
    /// another unit than its declaration's; one that reads a sensitive column, where the
    /// table's type declares the computed column without `sensitive`
    /// (`sensitive_undeclared`); the problems of the names, the types,
    /// the cells, and the rules, and a given column of another length than the
    /// table (`column_length`), one cell included (`value_problems`); and the
    /// memory ([`Error::is_out_of_memory()`]). `memory_limit` covers the grouping
    /// by `by`; the allocator alone refuses the memory of the columns.
    ///
    /// The notes state no change of storage of a column whose type the assignment
    /// states.
    pub fn assign(
        &self,
        assignments: &[Assignment<'_>],
        by: &[&str],
        settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        self.assign_with_facts(assignments, &[], by, settings)
    }

    /// `(table, columns, facts) -> (table, notes)`: the table with the columns of
    /// `assignments`, as [`Table::assign()`] gives it, and with the facts that
    /// `statements` states: the unit, the description, the column whose original
    /// texts the column holds, or that the column is sensitive. A statement without a
    /// text removes the fact. The
    /// statements apply after the columns, so that one of them can name a column that
    /// the call adds, and in their order.
    ///
    /// The refusals beside those of [`Table::assign()`], each before a cell is
    /// computed: a statement of a name that is no column of the result
    /// (`unknown_column`), or of a column that the table's type declares
    /// (`facts_of_declared`); a unit that differs from that of the column's expression
    /// (`unit_differs`); and a fact that does not hold, such as an `of` that names no
    /// column. The notes list no fact that a statement removes.
    ///
    /// ```
    /// use std::sync::Arc;
    /// use rtemis_r8::metadata::TableMetadata;
    /// use rtemis_r8::table::facts::{Fact, Statement};
    /// use rtemis_r8::table::owned::{ArcSlice, OwnedColumn, Settings, Table};
    ///
    /// let names = Arc::new(["crp"].into_iter().collect());
    /// let columns = vec![OwnedColumn::Double(ArcSlice::from(vec![4.0, 12.0]))];
    /// let labs = Table::new(2, names, columns, Arc::new(TableMetadata::empty(1)))?;
    /// let unit = Statement {
    ///     column: "crp".to_string(),
    ///     fact: Fact::Unit,
    ///     text: Some("mg/L".to_string()),
    /// };
    /// let (labs, _) = labs.assign_with_facts(&[], &[unit], &[], &Settings::default())?;
    /// let facts = labs.metadata().facts(0).expect("the facts of `crp`");
    /// assert_eq!(facts.unit.as_deref(), Some("mg/L"));
    /// # Ok::<(), Box<dyn std::error::Error>>(())
    /// ```
    pub fn assign_with_facts(
        &self,
        assignments: &[Assignment<'_>],
        statements: &[Statement],
        by: &[&str],
        settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        let options = ConvertOptions::default();
        self.assign_with_options(assignments, statements, by, &options, settings)
    }

    /// [`Table::assign_with_facts()`] with the changes that `options` admits in the
    /// cells of the columns that the call gives or converts: levels in another order,
    /// and date-times in another zone.
    pub fn assign_with_options(
        &self,
        assignments: &[Assignment<'_>],
        statements: &[Statement],
        by: &[&str],
        options: &ConvertOptions,
        settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        self.done(
            "R8::set",
            self.assigned(assignments, statements, by, options, settings),
        )
    }

    /// The facts of the columns of the result, in order, after the call gives the
    /// columns `given` of `assignments` and states `statements`, with the columns of
    /// texts whose marks the statements decide.
    fn facts_after(
        &self,
        assignments: &[Assignment<'_>],
        given: &[GivenColumn<'_>],
        statements: &[Statement],
    ) -> Result<(Vec<ColumnFacts>, TextMarks), TableError> {
        let refused = |r| TableError::Refused(Box::new(r));
        let (x, declared) = (self, &self.def().columns);
        let units = || given.iter().map(|g| (g.name, g.unit));
        let cells = given.iter().filter(|g| !g.converts);
        let cells = cells.map(|g| (g.name, g.unit, g.sensitive));
        let kind = |g: &GivenColumn<'_>| {
            let ty = g.stated_type.as_ref().or(g.computed_type.as_ref());
            ty.and_then(ColumnKind::of)
        };
        let is_texts = |g: &GivenColumn<'_>| kind(g) == Some(ColumnKind::Character);
        let converted = given.iter().filter(|g| g.converts);
        let held = |i| x.metadata().facts(i).cloned().unwrap_or_default();
        let names: Vec<&str> = x.names().iter().collect();
        let mut facts = Facts::new(names, (0..x.columns().len()).map(held).collect());
        facts.set_cells(cells, declared);
        facts.convert(converted.map(|g| (g.name, is_texts(g))));
        let stated = statements.iter().map(|s| s.column.as_str());
        if let Some(fault) = facts.columns_fault(stated, declared, x.type_name()) {
            return Err(fault.into());
        }
        if let Some(r) = stated_unit_refusal(statements, units()) {
            return Err(refused(r));
        }
        facts.state(statements, declared);
        let index = NameIndex::new(given.len());
        let is_text = |i: usize| match index.find(facts.names()[i], |j| given[j].name).first() {
            Some(j) => match assignments[j].values {
                Values::Cells(c) | Values::Converted(ConvertedCells { cells: c, .. }) => {
                    matches!(c, OwnedColumn::Character(_))
                }
                Values::Held | Values::Expr(_) => is_texts(&given[j]),
            },
            None => matches!(x.columns()[i], OwnedColumn::Character(_)),
        };
        match facts.fault(is_text) {
            Some(r) => Err(refused(r)),
            None => {
                let marks = facts.text_marks().clone();
                Ok((facts.into_facts(), marks))
            }
        }
    }

    /// The result of [`Table::assign_with_options()`].
    pub(super) fn assigned(
        &self,
        assignments: &[Assignment<'_>],
        statements: &[Statement],
        by: &[&str],
        options: &ConvertOptions,
        settings: &Settings,
    ) -> Result<(Table, Notes), TableError> {
        if let Some(expansion) = self.expanded(assignments, by)? {
            let columns = columns_of(assignments, &expansion);
            return self.assigned(&columns, statements, by, options, settings);
        }
        let (x, def) = (self, self.def());
        let name = x.type_name();
        let budget = Budget::new(FUNCTION, settings.memory_limit);
        let exprs = expressions(assignments);
        without_calls(exprs.exprs.iter().copied()).map_err(|why| exprs.refused(&[], why))?;
        // What each expression computes, and in which unit, without a cell read.
        let computed = match exprs.exprs.is_empty() {
            true => Vec::new(),
            false => {
                let (v, types) = (OwnedView::new(x), &exprs.types);
                kinds(v, def, &exprs.exprs, types, self.table_type(), false)
                    .map_err(|why| exprs.refused(&[], why))?
            }
        };
        let mut kinds = computed.iter();
        let given: Vec<GivenColumn<'_>> = (assignments.iter())
            .map(|a| given_column(self, a, &mut kinds))
            .collect::<Result<_, _>>()?;
        let units = given.iter().map(|g| (g.name, g.unit));
        if let Some(r) = units_refusal(units, &def.columns, name, |_| Taking::Computed) {
            return Err(TableError::Refused(Box::new(r)));
        }
        let marks = given.iter().map(|g| (g.name, g.sensitive));
        if let Some(r) = sensitive_refusal(marks, &def.columns, name, |_| Taking::Computed) {
            return Err(TableError::Refused(Box::new(r)));
        }
        let (facts, text_marks) = match statements {
            [] => (None, TextMarks::default()),
            _ => {
                let (facts, marks) = self.facts_after(assignments, &given, statements)?;
                (Some(facts), marks)
            }
        };
        let call = AssignCall::Set {
            facts: facts.as_deref(),
            statements,
        };
        let mut a = self.described(&given, call).map_err(|why| match why {
            TableError::Invalid(errors) => {
                TableError::Invalid(with_conversions(errors, assignments))
            }
            why => why,
        })?;
        let (cells, of_nan) = self.cells(assignments, &exprs, by, settings, &budget)?;
        // A table whose columns all change takes the length of the first column of
        // the result, against which the check of the part refuses another length
        // (`column_length`); no length is recycled.
        let keeps = a.columns.iter().any(|s| matches!(s, Source::X(_)));
        let rows = match a.columns.first() {
            Some(&Source::Given(j)) if !keeps && !(x.columns().is_empty() && x.rows() > 0) => {
                cells[j].1.len()
            }
            _ => x.rows(),
        };
        let part = part_table(&a.part, rows, |j| match a.columns[a.part.columns[j]] {
            Source::X(i) => (
                x.names().get(i),
                &x.columns()[i],
                x.metadata().stored_type(i),
            ),
            Source::Given(j) => (cells[j].0, &cells[j].1, given[j].inferred_type.as_ref()),
        });
        let checked = check_part(
            OwnedView::new(&part),
            &a.part,
            def.open,
            self.table_type(),
            options.of_check(),
        )
        .map_err(|errors| {
            let why = TableError::Invalid(with_calls(errors, assignments));
            explained(why, &of_nan.nan_results)
        })?;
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
            text_marks,
            memory_share: budget.share(),
            ..of_nan
        };
        Ok((made, notes))
    }

    /// The columns of the expressions of `assignments` grouped by `by`, where one of
    /// them holds an `each()`.
    fn expanded(
        &self,
        assignments: &[Assignment<'_>],
        by: &[&str],
    ) -> Result<Option<Expansion>, TableError> {
        let exprs = expressions(assignments);
        if !exprs.exprs.iter().any(|e| holds_each(e)) {
            return Ok(None);
        }
        let entry = |(&name, &expr)| Entry {
            name: Some(name),
            expr,
            names: None,
        };
        let entries: Vec<_> = exprs.names.iter().zip(&exprs.exprs).map(entry).collect();
        let made = expand(
            OwnedView::new(self),
            self.def(),
            by,
            &entries,
            Naming::Entries,
        );
        made.map(Some).map_err(|why| exprs.refused(by, why))
    }

    /// The result of the call `call` that writes the columns `given` of the table,
    /// as [`assign()`] describes it before a cell of theirs is read, or the problems
    /// of their names and types.
    pub(super) fn described(
        &self,
        given: &[GivenColumn<'_>],
        call: AssignCall<'_>,
    ) -> Result<Assigned<'_>, TableError> {
        let x = self;
        let held = |i: usize| {
            let cells = OwnedView::of_column(&x.columns()[i]);
            let ty = column_type(x.metadata(), i, x.names().get(i), None, cells, cells);
            ty.ok().map(Cow::into_owned)
        };
        assign(
            self.def(),
            self.table_type().declared_names(),
            x.type_name(),
            x.metadata(),
            &|n| x.names().find(n).first(),
            &|i| Cow::Borrowed(x.names().get(i)),
            &held,
            given,
            true,
            true,
            call,
        )
        .map_err(|e| match e {
            NotAssigned::Problems(p) => TableError::Invalid(p),
            NotAssigned::Refused(r) => TableError::Write(r),
            NotAssigned::Memory(r) => TableError::Memory(r),
        })
    }

    /// The cells of each of `assignments`, with its name, those of the expressions
    /// `exprs` computed in one pass over the table, and where these give `NaN`.
    fn cells<'a>(
        &self,
        assignments: &[Assignment<'a>],
        exprs: &Expressions<'_>,
        by: &[&str],
        settings: &Settings,
        budget: &Budget<'_>,
    ) -> Result<(Cells<'a>, Notes), TableError> {
        let mut computed = Vec::new().into_iter();
        let mut notes = Notes::default();
        if !exprs.exprs.is_empty() {
            // Each buffer is reserved before a cell is computed, zeroed by the
            // allocator, so that one that a column of another kind leaves is
            // never written.
            let rows = self.rows();
            let buffers = exprs.exprs.iter().map(|_| try_zeros(rows, COMPUTED));
            let mut buffers = Buffers(buffers.collect::<Result<_, _>>()?);
            let made = compute_grouped_into(
                OwnedView::new(self),
                self.def(),
                Grouping::By(by, (!by.is_empty()).then_some(budget)),
                &exprs.exprs,
                &exprs.types,
                self.table_type(),
                &NoFunctions,
                false,
                settings.threads,
                &mut buffers,
                None,
            )
            .map_err(|why| exprs.refused(&[], why))?;
            let (made_of, names) = (&made.columns, &exprs.names);
            notes.nan_results = nan_results(made_of, names, (self, &[]), &NanPlaces::Rows);
            notes.comparisons_nan = comparisons_nan(made_of, names, (self, &[]));
            let columns = made.columns.into_iter().zip(buffers.0).zip(&exprs.names);
            computed = columns
                .map(|((c, buffer), name)| {
                    let data = c.data.unwrap_or(Data::Double(buffer));
                    OwnedColumn::of_data(data, c.zone, c.levels, name)
                })
                .collect::<Result<Vec<_>, TableError>>()?
                .into_iter();
        }
        let cells = |a: &Assignment<'a>| match a.values {
            Values::Cells(x) | Values::Converted(ConvertedCells { cells: x, .. }) => {
                (a.column, x.clone())
            }
            Values::Held => {
                let at = self.names().find(a.column).first().expect("a column");
                (a.column, self.columns()[at].clone())
            }
            Values::Expr(_) => {
                let cells = computed.next().expect("a column for each expression");
                (a.column, cells)
            }
        };
        Ok((assignments.iter().map(cells).collect(), notes))
    }
}

/// The problems `errors` of the cells of `assignments`, where a problem of a column whose
/// type the call states suggests the call that converts the column: with missing values
/// admitted, with `reorder_levels`, or with both.
fn with_calls(mut errors: Vec<ValueError>, assignments: &[Assignment<'_>]) -> Vec<ValueError> {
    for a in assignments {
        let Some(ty) = a.ty else { continue };
        let of = |e: &ValueError, code| {
            let column = e.segments.first();
            e.code == code && matches!(column, Some(Segment::Column(n)) if n == a.column)
        };
        let is_missing = errors.iter().any(|e| of(e, "missing_value"));
        let is_reordered = errors.iter().any(|e| of(e, "levels_order"));
        let gloss = match (is_missing, is_reordered) {
            (true, false) => "admits the missing values",
            (false, true) => "puts the levels in the order of the type",
            (true, true) => {
                "admits the missing values, and puts the levels in the order of the type"
            }
            (false, false) => continue,
        };
        let admitting = is_missing.then(|| with_missing(ty.clone(), true));
        let flag = is_reordered.then_some("reorder_levels");
        let call = set_type(a.column, admitting.as_ref().unwrap_or(ty), flag);
        let first = (errors.iter_mut())
            .find(|e| of(e, "missing_value") || of(e, "levels_order"))
            .expect("a problem");
        if let Some(call) = call {
            first.suggestion = Some(Suggestion::call(call, gloss));
        }
    }
    errors
}

/// The problems `errors` of the types of `assignments`, where `as_double(a)` for a column `a` of integers suggests the call that changes its type.
fn with_conversions(
    mut errors: Vec<ValueError>,
    assignments: &[Assignment<'_>],
) -> Vec<ValueError> {
    for e in &mut errors {
        let (Some(Problem::ColumnType { held, computed, .. }), [Segment::Column(name)]) =
            (&e.problem, &*e.segments)
        else {
            continue;
        };
        let is_conversion = |a: &Assignment<'_>| {
            a.column == name
                && matches!(a.values, Values::Expr(Logic::Call { op: Operator::AsDouble, args })
                    if matches!(&args[..], [Logic::Path(p)] if matches!(p.names(), [n] if **n == **name)))
        };
        if matches!(
            (&**held, &**computed),
            (FieldType::Integer(_), FieldType::Double(_))
        ) && assignments.iter().any(is_conversion)
        {
            let ty = with_missing(FieldType::Double(Default::default()), true);
            let call = set_type(name, &ty, None);
            e.suggestion = call.map(|c| Suggestion::call(c, "changes the type of the column"));
        }
    }
    errors
}

/// The call that gives the column `name` of `x` the type `ty`, with the argument `flag`
/// as `true`; `None` where it holds more values than a suggestion writes.
fn set_type(name: &str, ty: &FieldType, flag: Option<&str>) -> Option<CallExpr> {
    let types = CallExpr::record([(name, field_type(ty)?)]);
    let mut arguments = vec![("x", reference("x")), ("types", types)];
    arguments.extend(flag.map(|f| (f, logical(true))));
    suggested(call(FUNCTION, &arguments))
}

/// `assignments` with an assignment for each column of `expansion` in place of the
/// expression that gives it.
fn columns_of<'a>(assignments: &[Assignment<'a>], expansion: &'a Expansion) -> Vec<Assignment<'a>> {
    let mut columns = expansion.columns.iter().peekable();
    let mut out = Vec::with_capacity(assignments.len());
    let mut entry = 0;
    for a in assignments {
        if !matches!(a.values, Values::Expr(_)) {
            out.push(*a);
            continue;
        }
        while let Some(c) = columns.next_if(|c| c.entry == entry) {
            out.push(Assignment {
                column: &c.name,
                values: Values::Expr(&c.expr),
                ty: a.ty,
            });
        }
        entry += 1;
    }
    out
}

/// The expressions of `assignments`.
fn expressions<'a>(assignments: &[Assignment<'a>]) -> Expressions<'a> {
    let mut out = Expressions {
        names: Vec::new(),
        exprs: Vec::new(),
        types: Vec::new(),
    };
    for a in assignments {
        if let Values::Expr(e) = a.values {
            out.names.push(a.column);
            out.exprs.push(e);
            out.types.push(a.ty.cloned());
        }
    }
    out
}

/// The description of the assignment `a` to the table `x`, whose expression takes the
/// next of `kinds`, what each expression computes; the refusal of a conversion of a
/// column that the table lacks (`unknown_column`).
fn given_column<'a>(
    x: &Table,
    a: &Assignment<'a>,
    kinds: &mut impl Iterator<Item = &'a ComputedType>,
) -> Result<GivenColumn<'a>, TableError> {
    let of_cells = |c| {
        let cells = OwnedView::of_column(c);
        let own = infer_column_type(cells, a.column, cells);
        (None, Numbers::Data, None, false, own)
    };
    let (computed_type, numbers, unit, sensitive, own) = match a.values {
        Values::Cells(c) | Values::Converted(ConvertedCells { cells: c, .. }) => of_cells(c),
        Values::Held => match x.names().find(a.column).first() {
            Some(at) => of_cells(&x.columns()[at]),
            None => {
                let names: Vec<&str> = x.names().iter().collect();
                let unknown = unknown_column(a.column, &names);
                return Err(StatementFault::Unknown(unknown).into());
            }
        },
        Values::Expr(e) => {
            let c = kinds.next().expect("a type for each expression");
            let kind = ColumnKind::of(&c.ty).and_then(ColumnKind::default_type);
            // An integer constant marks its kind in R alone.
            let numbers = Numbers::of(e, false);
            (
                kind,
                numbers,
                c.unit.as_deref(),
                c.sensitive,
                Some(c.ty.clone()),
            )
        }
    };
    Ok(GivenColumn {
        name: a.column,
        converts: matches!(a.values, Values::Held | Values::Converted(_)),
        keeps_distinct: matches!(a.values, Values::Converted(c) if c.keeps_distinct),
        stated_type: a.ty.cloned(),
        computed_type,
        numbers,
        unit,
        sensitive,
        inferred_type: own.filter(|t| !is_default(t)),
        ..GivenColumn::default()
    })
}

#[cfg(test)]
mod tests;
