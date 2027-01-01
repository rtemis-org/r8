//! Rules over the rows of a table, evaluated by column.
//!
//! [`RowRule`] holds a rule whose names are the columns of a table. It is
//! evaluated over blocks of rows: an operator reads the cells of each operand
//! of a block and writes those of its result, so that the cost of the
//! expression is per block. Aggregates are evaluated first, over all rows.
//!
//! A cell is a value, missing, or an error, such as a division by zero. A
//! number is missing where it is R's missing double; another `NaN` is a value
//! of an operation on numbers ([`nan_of`]), and a comparison with it is false, and
//! true by `!=`. Every operator gives an error for an operand that
//! is one, and otherwise a missing cell for an operand that is missing, except
//! `is_missing()`, and an `and` or an `or` that another operand decides. A check
//! fails where its rule is false, and a filter keeps the rows where it is
//! true.

use std::borrow::Cow;
use std::cell::{Cell as Flag, RefCell};
use std::collections::HashMap;
use std::collections::hash_map::Entry;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};

use hashbrown::HashSet;

use super::aggregate_na::{AggregateNa, Chosen};
use super::calc::{self, Argument, CallValue, Data, Functions, Kind};
use super::changed::{Change, ChangedLevels, Written, changed_cell};
use super::compile::{
    ArgValue, CallArg, Cell, Expr, Op, RowScope, Rows, RuleError, compile_rows, declared_cell,
    has_value_of_each_row,
};
use super::correlation::{Coefficient, correlation_of};
use super::date_parts::{TimePart, TimeUnit, clock_of_date, years_in_zone};
use super::diagnose::{Diagnosis, ValueRead, is_comparison, reads_any, shown_scalar};
use super::eval::{
    INTEGER_MAX, Scalar, extreme, floor_div, floored_mod, median, one_or, power_of,
    power_undefined, quantile7, sd, variance,
};
use super::eval_error::Undefined;
use super::exact::{ExactSum, PairSum};
use super::extremes::ExtremeBatch;
use super::fault::ExprPlace;
use super::nan_causes;
use super::nan_causes::ComparedNan;
use super::parallel::{self, Cells, Part, STATES};
use super::rows_missing::MissingRows;
use super::sums::SumBatch;
use super::{NanMeaning, Shown, TypeLookup};
use crate::access::{Access, Factor, MISSING_ANSWER, Read, Table, TextTest, is_na_real};
use crate::canonical::{civil_datetime_text, date_text, datetime_text};
use crate::civil::Zone;
use crate::emit::number_text;
use crate::ir::{FieldType, Logic, RuleDef, TableDef};
use crate::math::{cube, fourth_power, is_beyond_exact_products};
use crate::memory::{
    self, MemoryRefusal, hash_bytes, try_collect, try_grow, try_push, try_reserve_text, try_vec,
    try_with_capacity, try_zeros,
};
use crate::name::Name;
use crate::name::QualifiedName;
use crate::name_index::{self, NameIndex};
use crate::problem::Segment;
use crate::table::keys::{MISSING_KEY, RANKS, average_ranks, double_key, integer_key, level_key};

/// The part of the memory that an expression keeps for each level of a factor.
const LEVELS: &str = "the levels of the factor";

/// The part of a call's memory that `row_number()` takes.
const NUMBERS: &str = "the numbers of the rows";

/// The part of a call's memory that holds the rows it keeps.
pub(crate) const KEPT: &str = "the rows kept";

/// The rows of a block.
pub(super) const BLOCK: usize = 1024;

/// The rows of a table that fail a row rule ([`RowRule::failing`]).
#[derive(Debug, Default)]
pub struct Failing {
    /// The first [`ERROR_LIMIT`](crate::validate::ERROR_LIMIT) rows that fail,
    /// in order, each with the error of a row that has one.
    pub rows: Vec<(usize, Option<Undefined>)>,
    /// The number of rows that fail.
    pub total: u64,
}

/// The exact sums of the ranges of an exact pass, 568 bytes each, at most:
/// the ranges are fewer where the groups that the pass sums are many.
const EXACT_STATES: usize = 1 << 16;

/// The states of a cell without a value: missing, and the errors.
pub(super) const MISSING: u8 = 1;
/// The cause of each state of a cell without a value: none for a cell with a
/// value and for a missing one, and the cause of each error.
pub(super) const CAUSES: [Option<Undefined>; 26] = [
    None,
    None,
    Some(Undefined::DivisionByZero),
    Some(Undefined::NegativeRoot),
    Some(Undefined::NegativeLog),
    Some(Undefined::NegativePower),
    Some(Undefined::IntegerOverflow),
    Some(Undefined::NotWhole),
    Some(Undefined::NotNumber),
    Some(Undefined::EmptyText),
    Some(Undefined::NotDate),
    Some(Undefined::NotLogical),
    Some(Undefined::NotDateTime),
    Some(Undefined::LacksOffset),
    Some(Undefined::HasOffset),
    Some(Undefined::SkippedReading),
    Some(Undefined::RepeatedReading),
    Some(Undefined::RemainderByZero),
    Some(Undefined::IntegerDivisionByZero),
    Some(Undefined::InfiniteValues),
    None,
    Some(Undefined::NoNumbers),
    Some(Undefined::TooFewNumbers),
    Some(Undefined::NoCorrelation),
    Some(Undefined::IntegerOfNan),
    Some(Undefined::MissingValue),
];
const ZERO_STATE: u8 = 2;
const ROOT_STATE: u8 = 3;
const LOG_STATE: u8 = 4;
const POWER_STATE: u8 = 5;
pub(super) const OVERFLOW_STATE: u8 = 6;
const NOT_WHOLE_STATE: u8 = 7;
const REMAINDER_STATE: u8 = 17;
const INTEGER_DIVISION_STATE: u8 = 18;
pub(super) const INFINITE_STATE: u8 = 19;
/// A comparison with a `NaN` that the table holds, where these are sought
/// ([`OnNan::Compares`]).
pub(super) const NAN_STATE: u8 = 20;
const INTEGER_OF_NAN_STATE: u8 = 24;

/// The logical of a cell in state `s`: 0 is false and 1 true, so that the
/// result of an `and` without a false operand, and of an `or` without a true
/// one, is the greatest.
pub(super) const fn logical_of_state(s: u8) -> u8 {
    s + 1
}
pub(super) const NA: u8 = logical_of_state(MISSING);
const _: () = assert!(NA == MISSING_ANSWER, "a host answers as a block does");

/// A missing number: R's missing double, a `NaN` of its own bits.
pub(super) const NA_NUMBER: f64 = f64::from_bits(crate::abi::NA_DOUBLE_BITS);

/// The result `v` of an operation on numbers whose operands are `a` and `b`:
/// where `v` is `NaN`, R's missing double if an operand is missing, and `NaN`
/// otherwise. A missing operand gives a missing cell, in either order, and a
/// `NaN` operand, or an operation without a real value such as `Inf - Inf`,
/// gives `NaN`, which a column whose type admits it keeps.
#[inline]
pub(super) fn nan_of(v: f64, a: f64, b: f64) -> f64 {
    if !v.is_nan() {
        v
    } else if is_na_real(a) || is_na_real(b) {
        NA_NUMBER
    } else {
        f64::NAN
    }
}

/// Whether one of `x` is the `NaN` that [`nan_of()`] gives where no operand is missing. The
/// comparison of the bits vectorizes.
fn has_made_nan(x: &[f64]) -> bool {
    let is_nan = |x: &f64| u64::from(x.to_bits() == f64::NAN.to_bits());
    x.iter().fold(0, |any, x| any | is_nan(x)) != 0
}

/// The cause of the state `s` of a cell, one of [`CAUSES`]' errors.
pub(super) fn cause_of_state(s: u8) -> Undefined {
    CAUSES[s as usize].unwrap_or(Undefined::NegativePower)
}

/// The state of a cell whose error is `cause`.
pub(super) fn state_of_cause(cause: Undefined) -> u8 {
    let at = CAUSES.iter().position(|s| *s == Some(cause));
    at.expect("each cause has a state") as u8
}

/// A row whose rule is an error.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RowError {
    /// The row, from 0.
    pub row: usize,
    /// The number of rows with an error.
    pub count: usize,
    /// Why the first of them has no value.
    pub cause: Undefined,
}

/// A rule compiled against the columns of a table.
pub struct RowRule {
    /// The rule's ID, if it has one.
    pub id: Option<Name>,
    /// The rule's description, if it has one.
    pub description: Option<String>,
    rows: Rows,
}

impl std::fmt::Debug for RowRule {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("RowRule")
            .field("id", &self.id)
            .field("invariant", &self.rows.invariant)
            .finish_non_exhaustive()
    }
}

impl RowRule {
    /// Compiles a rule that the rows of a table satisfy. Error paths are
    /// relative to the rule (`/invariant/...`, `/when/...`).
    pub fn compile(
        rule: &RuleDef,
        columns: &dyn RowScope,
        lookup: &dyn TypeLookup,
    ) -> Result<RowRule, Vec<RuleError>> {
        Ok(RowRule {
            id: rule.id.clone(),
            description: rule.description.clone(),
            rows: compile_rows(
                &rule.invariant,
                rule.when.as_ref(),
                columns,
                lookup,
                false,
                ExprPlace::Rule,
            )?,
        })
    }

    /// Compiles a condition that chooses rows of a table, which may read whole
    /// columns with `mean`, `sum`, `min`, and `max`.
    pub fn filter(
        condition: &Logic,
        columns: &dyn RowScope,
        lookup: &dyn TypeLookup,
    ) -> Result<RowRule, Vec<RuleError>> {
        Ok(RowRule {
            id: None,
            description: None,
            rows: compile_rows(condition, None, columns, lookup, true, ExprPlace::Filter)?,
        })
    }

    /// The compiled condition.
    pub(super) fn rows(&self) -> &Rows {
        &self.rows
    }

    /// The path of a row's problem, relative to the table: the cell of the
    /// first column that the rule reads, or the row alone, a record of the
    /// table's values.
    pub fn path(&self, row: usize) -> Vec<Segment> {
        use crate::problem::Held;
        match self.rows.cells.first() {
            Some(c) => vec![
                Segment::Column(c.name.to_string()),
                Segment::Element(row as u64, Held::of_column(&c.ty)),
            ],
            None => vec![Segment::Element(row as u64, Held::Boxed)],
        }
    }

    /// The rows of `0..rows` that fail the rule: every row is evaluated, the
    /// first [`ERROR_LIMIT`](crate::validate::ERROR_LIMIT) that fail are kept
    /// with the error of a row that has one, and the others are counted. A
    /// row where the rule is `NA` holds it.
    pub fn failing<'a, A: Access<'a>>(
        &self,
        table: A,
        rows: usize,
    ) -> Result<Failing, RowsNotEvaluated> {
        let mut out = Failing::default();
        if rows == 0 {
            return Ok(out);
        }
        let eval = Eval::new(&self.rows, &|n| table.member(n), rows, None, 1)?;
        let limit = crate::validate::ERROR_LIMIT;
        for lo in (0..rows).step_by(BLOCK) {
            let hi = (lo + BLOCK).min(rows);
            let holds = eval.holds(&self.rows, lo, hi)?;
            // One pass counts a block's failing rows; its rows are walked
            // only while fewer than the limit are kept.
            let failing = holds.iter().filter(|&&v| v != 1 && v != NA).count();
            out.total += failing as u64;
            if failing == 0 || out.rows.len() == limit {
                continue;
            }
            for (i, &v) in holds.iter().enumerate() {
                if v != 1 && v != NA {
                    out.rows
                        .push((lo + i, if v == 0 { None } else { CAUSES[v as usize - 1] }));
                    if out.rows.len() == limit {
                        break;
                    }
                }
            }
        }
        Ok(out)
    }

    /// The rows of `0..rows` where the rule is true, in order, the aggregates of
    /// the rule whose value is missing ([`super::AggregateNa`]), and the rows
    /// where the rule is missing ([`MissingRows`]); where `counts` is true, the
    /// rows too in which a comparison met a `NaN`, which only a message states.
    pub fn choose<'a, A: Access<'a>>(
        &self,
        table: A,
        rows: usize,
        counts: bool,
    ) -> Result<Result<Chosen, RowError>, RowsNotEvaluated> {
        let mut out: Vec<u32> = Vec::new();
        if rows == 0 {
            return Ok(Ok(Chosen::default()));
        }
        if u32::try_from(rows).is_err() {
            return Err(RowsNotEvaluated::TooManyRows(rows));
        }
        let mut error: Option<RowError> = None;
        let eval = Eval::new(&self.rows, &|n| table.member(n), rows, None, 1)?;
        let mut missing = MissingCount::default();
        // The aggregates are evaluated, and the rows of the condition are not.
        let in_operands = eval.compares_nan.swap(false, Ordering::Relaxed);
        let mut compared = ComparedNan::of(rows);
        for lo in (0..rows).step_by(BLOCK) {
            let hi = (lo + BLOCK).min(rows);
            let found = eval.holds(&self.rows, lo, hi)?;
            // Of the blocks alone in which a comparison met a `NaN`.
            if eval.compares_nan.swap(false, Ordering::Relaxed) && counts {
                eval.add_condition(&self.rows, lo..hi, &mut compared)?;
            }
            let from = out.len();
            // Each row is written, and kept where the rule is true.
            try_grow(&mut out, found.len(), KEPT)?;
            out.resize(from + found.len(), 0);
            let mut at = from;
            let mut highest = 0;
            for (i, &v) in found.iter().enumerate() {
                out[at] = (lo + i) as u32;
                at += usize::from(v == 1);
                highest = highest.max(v);
            }
            out.truncate(at);
            if highest >= NA {
                missing.add(&eval, &self.rows, &found, lo)?;
            }
            if highest > NA {
                for (i, &v) in found.iter().enumerate().filter(|(_, v)| **v > NA) {
                    match &mut error {
                        Some(e) => e.count += 1,
                        None => {
                            error = Some(RowError {
                                row: lo + i,
                                count: 1,
                                cause: cause_of_state(v - 1),
                            })
                        }
                    }
                }
            }
        }
        let mut compared = Vec::from_iter((compared.count > 0).then_some(compared));
        if counts && in_operands {
            compared.extend(eval.compared_in_operands(&self.rows, rows)?);
        }
        Ok(match error {
            Some(e) => Err(e),
            None => Ok(Chosen {
                rows: out,
                na_aggregates: eval.na_aggregates(&self.rows),
                compared,
                missing: missing.rows(&self.rows),
            }),
        })
    }

    /// Compiles a rule over the rows of a table for a report, which may read
    /// whole columns.
    pub fn report(
        rule: &RuleDef,
        columns: &dyn RowScope,
        lookup: &dyn TypeLookup,
    ) -> Result<RowRule, Vec<RuleError>> {
        Ok(RowRule {
            id: rule.id.clone(),
            description: rule.description.clone(),
            rows: compile_rows(
                &rule.invariant,
                rule.when.as_ref(),
                columns,
                lookup,
                true,
                ExprPlace::Rule,
            )?,
        })
    }

    /// Compiles a condition of an assertion over the rows of a table, a rule that
    /// admits what a condition of a filter does, such as whole columns and
    /// `parse_date()`. As in every rule, an operation that gives `NaN` is an error.
    pub fn assertion(
        rule: &RuleDef,
        columns: &dyn RowScope,
        lookup: &dyn TypeLookup,
    ) -> Result<RowRule, Vec<RuleError>> {
        let (condition, when) = (&rule.invariant, rule.when.as_ref());
        let rows = compile_rows(condition, when, columns, lookup, true, ExprPlace::Filter)?;
        Ok(RowRule {
            id: rule.id.clone(),
            description: rule.description.clone(),
            rows: Rows {
                refuses_nan: true,
                ..rows
            },
        })
    }

    /// The columns that the rule reads, in the order it reads them.
    pub fn columns(&self) -> impl Iterator<Item = &str> {
        self.rows.cells.iter().map(|c| &*c.name)
    }

    /// Withholds the cells of the columns whose names `sensitive` holds for, and
    /// what the rule computes of them, beside those of its scope's `sensitive`
    /// columns.
    pub(crate) fn withhold(&mut self, sensitive: impl Fn(&str) -> bool) {
        for c in &mut self.rows.cells {
            c.sensitive |= sensitive(&c.name);
        }
    }

    /// Counts the rows of `0..rows` by what the rule is in them, and gives the
    /// first `limit` rows where it is false, the first `limit` where it is an
    /// error, each with the values it reads there, and the first `limit` where it
    /// is missing. A rule that reads whole columns only is read once, for the
    /// table, also for one without rows, where `n() > 0` is false.
    pub fn tally<'a, A: Access<'a>>(
        &self,
        table: A,
        rows: usize,
        limit: usize,
    ) -> Result<Tally, RowsNotEvaluated> {
        let by_row =
            reads_row(&self.rows.invariant) || self.rows.when.as_ref().is_some_and(reads_row);
        let mut out = Tally {
            is_of_rows: by_row,
            ..Tally::default()
        };
        if rows == 0 && (by_row || self.rows.aggregates == 0) {
            return Ok(out);
        }
        let eval = Eval::new(&self.rows, &|n| table.member(n), rows, None, 1)?;
        let mut missing = MissingCount::default();
        let mut errors_found = 0;
        let last = if by_row { rows } else { 1 };
        out.checked = last as u64;
        for lo in (0..last).step_by(BLOCK) {
            let hi = (lo + BLOCK).min(last);
            let results = eval.results(&self.rows, lo, hi)?;
            if by_row && results.contains(&NA) {
                missing.add(&eval, &self.rows, &results, lo)?;
            }
            for (i, &v) in results.iter().enumerate() {
                let error = match v {
                    1 => continue,
                    NA => {
                        out.missing += 1;
                        if by_row && out.missing_rows.len() < limit {
                            out.missing_rows.push(lo + i);
                        }
                        continue;
                    }
                    0 => {
                        out.failed += 1;
                        None
                    }
                    e => {
                        out.errors += 1;
                        CAUSES[e as usize - 1]
                    }
                };
                let of_kind = match error {
                    Some(_) => errors_found,
                    None => out.found.len() - errors_found,
                };
                if of_kind < limit {
                    let mut d = self.diagnosis(&eval, lo + i);
                    if error.is_some() {
                        d.operands.clear();
                        errors_found += 1;
                    }
                    out.found.push((by_row.then_some(lo + i), error, d));
                }
            }
        }
        out.missing_cells = missing.rows(&self.rows);
        out.na_aggregates = eval.na_aggregates(&self.rows);
        Ok(out)
    }

    /// The values that the rule reads in the row `row`, and the computed
    /// operands of the comparison that it tests.
    pub fn diagnose<'a, A: Access<'a>>(&self, table: A, rows: usize, row: usize) -> Diagnosis {
        match Eval::new(&self.rows, &|n| table.member(n), rows, None, 1) {
            Ok(eval) => self.diagnosis(&eval, row),
            Err(_) => Diagnosis::default(),
        }
    }

    fn diagnosis<'a, A: Access<'a>>(&self, eval: &Eval<'a, A>, row: usize) -> Diagnosis {
        let withheld = |e: &Expr| {
            reads_any(e, &[], &|r| match r {
                ValueRead::Cell(k) => self.rows.cells[k].sensitive,
                ValueRead::Path(_) | ValueRead::Unknown | ValueRead::Element(_) => true,
            })
        };
        let mut out = Diagnosis {
            reads_sensitive: withheld(&self.rows.invariant)
                || self.rows.when.as_ref().is_some_and(withheld),
            ..Default::default()
        };
        let shown = |e: &Expr| match eval.block(e, row, row + 1) {
            _ if withheld(e) => Shown::Sensitive,
            Ok(b) => match b.scalar() {
                Some(s) => shown_scalar(s),
                None => Shown::Missing,
            },
            Err(_) => Shown::Other,
        };
        let mut read = vec![false; self.rows.cells.len()];
        read_cells(&self.rows.invariant, &mut read);
        if let Some(w) = &self.rows.when {
            read_cells(w, &mut read);
        }
        for (k, c) in self.rows.cells.iter().enumerate().filter(|(k, _)| read[*k]) {
            out.fields.push((
                vec![Segment::Field(c.name.to_string())],
                shown(&Expr::Cell(k)),
            ));
        }
        if let Expr::Op(op, args) = &self.rows.invariant
            && is_comparison(*op)
        {
            for (i, x) in args.iter().enumerate() {
                if !matches!(x, Expr::Cell(_) | Expr::Lit(_)) {
                    out.operands.push((vec![i], shown(x)));
                }
            }
        }
        out
    }
}

/// What a rule is in the rows of a table.
#[derive(Debug, Clone, Default)]
pub struct Tally {
    /// The rows read: one for a rule that reads whole columns only.
    pub checked: u64,
    /// Whether the rule is read in each row, and not once for the table.
    pub is_of_rows: bool,
    /// The rows where the rule is false.
    pub failed: u64,
    /// The rows where it is missing.
    pub missing: u64,
    /// The rows where it is an error.
    pub errors: u64,
    /// The first rows where it is false, and the first where it is an error, in
    /// the order of the rows: the row, unless the rule is of the table, the error,
    /// and the values that the rule reads.
    pub found: Vec<(Option<usize>, Option<Undefined>, Diagnosis)>,
    /// The first rows where it is missing, none for a rule of the table.
    pub missing_rows: Vec<usize>,
    /// The columns that are missing in the rows where the rule is missing; `None`
    /// where it is missing in none, and for a rule of the table.
    pub missing_cells: Option<MissingRows>,
    /// The aggregates of the rule whose value is missing.
    pub na_aggregates: Vec<super::AggregateNa>,
}

impl Tally {
    /// Whether the rule is true wherever it is read: false nowhere, missing
    /// nowhere, and without an error.
    pub fn is_true(&self) -> bool {
        self.failed == 0 && self.missing == 0 && self.errors == 0
    }
}

/// Marks the cells of the row that an expression reads, without those of columns
/// that it reads as a whole only.
fn read_cells(e: &Expr, out: &mut [bool]) {
    match e {
        Expr::Cell(k) => out[*k] = true,
        Expr::If(xs) | Expr::And(xs) | Expr::Or(xs) | Expr::Op(_, xs) => {
            xs.iter().for_each(|x| read_cells(x, out));
        }
        Expr::IsNa(x) | Expr::IsNan(x) | Expr::IsNull(x) => read_cells(x, out),
        _ => {}
    }
}

/// Whether an expression has a value for each row, since it reads a cell of the row
/// or the row's rank or number, and not only whole columns.
fn reads_row(e: &Expr) -> bool {
    match e {
        Expr::Cell(_)
        | Expr::Aggregate {
            op: Op::Rank | Op::RowNumber,
            ..
        } => true,
        Expr::If(xs) | Expr::And(xs) | Expr::Or(xs) | Expr::Op(_, xs) => xs.iter().any(reads_row),
        Expr::IsNa(x) | Expr::IsNan(x) | Expr::IsNull(x) => reads_row(x),
        _ => false,
    }
}

/// Why a condition chooses no rows of a table.
#[derive(Debug, Clone, PartialEq)]
pub enum NotChosen {
    /// The condition does not fit the columns; paths are relative to it.
    Rule(Vec<RuleError>),
    /// The condition is an error in a row.
    Row(RowError),
    /// The condition is missing in a row.
    Undecided(Box<super::RowsUndecided>),
    /// The table does not read.
    Table(TableNotRead),
    /// The memory of the rows kept, or of the condition's aggregates, is refused.
    Memory(Box<MemoryRefusal>),
}

/// The columns that a table has: those that a type declares with its types, and
/// the others with their effective types ([`crate::access::column_type`]). A
/// column is found by its name through the index of the table's names
/// ([`Table::find`]), and its declaration at the same position of the declared
/// columns, where the declared columns lead, or else through an index of their
/// names, so that a lookup of each column of a table of many columns takes
/// time that grows with the columns alone.
pub(crate) struct Held<'t, 'a, A, C> {
    declared: &'t [C],
    table: A,
    t: &'t Table<'a, A>,
    meta: &'t crate::metadata::TableMetadata,
    declared_index: NameIndex,
    nearest: super::compile::Nearest,
    nan: NanMeaning,
}

impl<'t, 'a, A: Access<'a>, C: crate::ir::Column> Held<'t, 'a, A, C> {
    /// The columns of the table `t`, read from `table`, whose type declares
    /// `declared`, and whose metadata is `meta`.
    pub(crate) fn new(
        declared: &'t [C],
        table: A,
        t: &'t Table<'a, A>,
        meta: &'t crate::metadata::TableMetadata,
    ) -> Self {
        Held {
            nearest: Default::default(),
            declared,
            table,
            t,
            meta,
            declared_index: NameIndex::new(declared.len()),
            nan: NanMeaning::Core,
        }
    }

    /// The columns as expressions read them where a `NaN` has the meaning `nan`.
    pub(crate) fn with_nan(self, nan: NanMeaning) -> Self {
        Held { nan, ..self }
    }

    /// The column at position `i`, or an error where its cells do not read
    /// or where another column has its name.
    pub(crate) fn column_at(&self, i: usize) -> Result<(Cell, Option<String>), TableNotRead> {
        let name: &str = &self.t.columns[i].0;
        match self.t.find(name) {
            name_index::Found::Repeated(_) => Err(TableNotRead::RepeatedName(name.to_string())),
            _ => self.typed(i, name),
        }
    }

    /// The cell and the unit of the column `name` at position `i`: its
    /// declaration, or its effective type.
    pub(crate) fn typed(
        &self,
        i: usize,
        name: &str,
    ) -> Result<(Cell, Option<String>), TableNotRead> {
        typed_column(
            self.declared,
            &self.declared_index,
            self.meta,
            self.table,
            i,
            name,
            self.t.columns[i].1,
        )
    }
}

/// The cell and the unit of the column `name` at position `i` of the table
/// `table`, whose cells are `cells`: its declaration among `declared`, whose
/// names `declared_index` finds, or its effective type by the metadata `meta`
/// ([`crate::access::column_type`]).
pub(crate) fn typed_column<'a, A: Access<'a>, C: crate::ir::Column>(
    declared: &[C],
    declared_index: &NameIndex,
    meta: &crate::metadata::TableMetadata,
    table: A,
    i: usize,
    name: &str,
    cells: A,
) -> Result<(Cell, Option<String>), TableNotRead> {
    let at = match declared.get(i) {
        Some(c) if c.field().name.as_str() == name => Some(i),
        _ => declared_index
            .find(name, |j| declared[j].field().name.as_str())
            .first(),
    };
    if let Some(at) = at {
        return Ok(declared_cell(declared[at].field()));
    }
    match crate::access::column_type(meta, i, name, None, table, cells) {
        Ok(ty) => {
            let cell = Cell {
                name: name.into(),
                ty: ty.into_owned(),
                sensitive: meta.is_sensitive(i),
            };
            let unit = meta.facts(i).and_then(|f| f.unit.clone());
            Ok((cell, unit))
        }
        Err(f) => Err(TableNotRead::Form(f)),
    }
}

impl<'a, A: Access<'a>, C: crate::ir::Column> RowScope for Held<'_, 'a, A, C> {
    fn column(&self, name: &str) -> Option<Result<(Cell, Option<String>), TableNotRead>> {
        match self.t.find(name) {
            name_index::Found::Absent => None,
            name_index::Found::Repeated(_) => {
                Some(Err(TableNotRead::RepeatedName(name.to_string())))
            }
            name_index::Found::One(i) => Some(self.typed(i, name)),
        }
    }

    fn names(&self) -> Box<dyn Iterator<Item = &str> + '_> {
        Box::new(self.t.columns.iter().map(|(k, _)| &**k))
    }

    fn seeks_nearest(&self) -> bool {
        self.nearest.seeks_next()
    }

    fn held_zone(&self, name: &str) -> super::zones::Zone {
        let cells = self.t.column(name)?;
        cells.datetime_zone().and_then(|z| z.name().map(Into::into))
    }

    fn held_levels(&self, name: &str) -> Option<Vec<Box<str>>> {
        levels_held(self.t.column(name)?)
    }

    fn nan_meaning(&self) -> NanMeaning {
        self.nan
    }
}

/// The levels of the factor `cells` in their order, `None` for another value and for a
/// host form that encodes the labels of its cells.
fn levels_held<'a, A: Access<'a>>(cells: A) -> Option<Vec<Box<str>>> {
    let f = cells.factor(None, true).ok()?;
    f.stated
        .then(|| f.levels.iter().map(|l| (**l).into()).collect())
}

/// The columns of a table that a computation reads: those of the names
/// `names`, read by [`Access::columns_by_name()`], and the whole table, read
/// once by [`Access::table()`] on the first call for another name or for
/// every name. A column's type is found as [`Held`] finds it. Where the host
/// finds a column by its name, a computation over a wide table that reads a
/// few columns reads no other name.
pub(crate) struct Named<'t, 'a, A, C> {
    declared: &'t [C],
    open: bool,
    table: A,
    names: &'t [&'t str],
    by_name: crate::access::ColumnsByName<'a, A>,
    whole: std::cell::OnceCell<Result<Table<'a, A>, TableNotRead>>,
    declared_index: NameIndex,
    names_index: NameIndex,
    nearest: super::compile::Nearest,
    nan: NanMeaning,
}

impl<'t, 'a, A: Access<'a>, C: crate::ir::Column> Named<'t, 'a, A, C> {
    /// The columns `names` of `table`, whose type declares `declared`, where
    /// `open` admits other columns; an error where the table does not read.
    pub(crate) fn new(declared: &'t [C], open: bool, table: A, names: &'t [&'t str]) -> Read<Self> {
        Ok(Named {
            nearest: Default::default(),
            declared,
            open,
            table,
            names,
            by_name: table.columns_by_name(declared, open, names)?,
            whole: std::cell::OnceCell::new(),
            declared_index: NameIndex::new(declared.len()),
            names_index: NameIndex::new(names.len()),
            nan: NanMeaning::Core,
        })
    }

    /// The columns as expressions read them where a `NaN` has the meaning `nan`.
    pub(crate) fn with_nan(self, nan: NanMeaning) -> Self {
        Named { nan, ..self }
    }

    /// The number of rows.
    pub(crate) fn rows(&self) -> u64 {
        self.by_name.rows
    }

    /// The whole table, read on the first call.
    fn whole(&self) -> Result<&Table<'a, A>, &TableNotRead> {
        self.whole
            .get_or_init(|| {
                self.table
                    .table(self.declared, self.open)
                    .map_err(TableNotRead::Form)
            })
            .as_ref()
    }

    /// Where the table holds the column `name`, and the handle of its first
    /// column. The name is found among `names` by their index, which hashes
    /// them above [`name_index::SCAN_LEN`], so that a scope of many keys finds
    /// each in constant time.
    fn found(&self, name: &str) -> Result<(name_index::Found, Option<A>), &TableNotRead> {
        match self.names_index.find(name, |k| self.names[k]).first() {
            Some(k) => Ok(self.by_name.columns[k]),
            None => {
                let t = self.whole()?;
                Ok((t.find(name), t.column(name)))
            }
        }
    }

    /// The handle of the cells of the column `name`: the table's, where it
    /// holds the column, and the host's answer for an absent member otherwise.
    pub(crate) fn cells(&self, name: &str) -> A {
        match self.found(name) {
            Ok((_, Some(c))) => c,
            _ => self.table.member(name),
        }
    }
}

impl<'a, A: Access<'a>, C: crate::ir::Column> RowScope for Named<'_, 'a, A, C> {
    fn column(&self, name: &str) -> Option<Result<(Cell, Option<String>), TableNotRead>> {
        let (found, cells) = match self.found(name) {
            Ok(f) => f,
            Err(why) => return Some(Err(why.clone())),
        };
        match (found, cells) {
            (name_index::Found::One(i), Some(cells)) => Some(typed_column(
                self.declared,
                &self.declared_index,
                &self.by_name.meta,
                self.table,
                i,
                name,
                cells,
            )),
            (name_index::Found::Repeated(_), _) => {
                Some(Err(TableNotRead::RepeatedName(name.to_string())))
            }
            _ => None,
        }
    }

    fn names(&self) -> Box<dyn Iterator<Item = &str> + '_> {
        match self.whole() {
            Ok(t) => Box::new(t.columns.iter().map(|(k, _)| &**k)),
            Err(_) => Box::new(std::iter::empty()),
        }
    }

    fn seeks_nearest(&self) -> bool {
        self.nearest.seeks_next()
    }

    fn held_zone(&self, name: &str) -> super::zones::Zone {
        let cells = self.found(name).ok()?.1?;
        cells.datetime_zone().and_then(|z| z.name().map(Into::into))
    }

    fn held_levels(&self, name: &str) -> Option<Vec<Box<str>>> {
        levels_held(self.found(name).ok()?.1?)
    }

    fn nan_meaning(&self) -> NanMeaning {
        self.nan
    }
}

/// The refusal of a rule that chooses rows and states a condition `when`: a
/// rule that chooses rows is one condition, whose parts `&&` joins.
pub fn when_refusal() -> RuleError {
    use super::fault::{Fault, Shape, name, phrase};
    RuleError::new(
        "rule_when",
        "/when",
        Fault::wrong(
            Shape::Form,
            "a rule that chooses rows",
            "must be",
            phrase!["one condition, without ", name("when")],
        )
        .hint(phrase!["join the parts with ", crate::ir::Operator::And]),
    )
}

/// The rows of a valid value of the table `def` where `condition` is true, from
/// 0 and in order, the aggregates of the condition whose value is missing
/// ([`super::AggregateNa`]), and, where `counts` is true, the rows where a comparison met a
/// `NaN`, which only a message states. A condition that is missing in a row is refused
/// ([`NotChosen::Undecided`]). A name in the condition is a column that the value has, and a
/// `NaN` has the meaning `nan`.
pub fn choose_rows<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    condition: &Logic,
    nan: NanMeaning,
    lookup: &dyn TypeLookup,
    counts: bool,
) -> Result<Chosen, NotChosen> {
    let (chosen, rows) = choose_true_rows(table, def, condition, nan, lookup, counts)?;
    match chosen.missing {
        None => Ok(chosen),
        Some(missing) => Err(NotChosen::Undecided(Box::new(super::RowsUndecided {
            condition: condition.clone(),
            written: None,
            missing,
            aggregates: chosen.na_aggregates,
            rows,
        }))),
    }
}

/// What [`choose_rows()`] gives, with the rows where the condition is missing in place of
/// their refusal, and the number of the table's rows.
pub fn choose_true_rows<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    condition: &Logic,
    nan: NanMeaning,
    lookup: &dyn TypeLookup,
    counts: bool,
) -> Result<(Chosen, u64), NotChosen> {
    let unread = |f: crate::access::Form| NotChosen::Table(f.into());
    let t = table.table(&def.columns, def.open).map_err(unread)?;
    let meta = table.table_metadata(&def.columns, &t).map_err(unread)?;
    let rows = t.rows as usize;
    let held = Held::new(&def.columns, table, &t, &meta).with_nan(nan);
    RowRule::filter(condition, &held, lookup)
        .map_err(NotChosen::Rule)?
        .choose(table, rows, counts)
        .map_err(|e| match e {
            RowsNotEvaluated::Memory(refused) => NotChosen::Memory(refused),
            e => NotChosen::Table(TableNotRead::Rows(e)),
        })?
        .map(|chosen| (chosen, rows as u64))
        .map_err(NotChosen::Row)
}

/// `condition` compiled against the columns of a valid value of the table `def`, as
/// [`choose_rows()`] compiles it.
pub(crate) fn row_rule<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    condition: &Logic,
    nan: NanMeaning,
    lookup: &dyn TypeLookup,
) -> Result<RowRule, NotChosen> {
    let unread = |f: crate::access::Form| NotChosen::Table(f.into());
    let t = table.table(&def.columns, def.open).map_err(unread)?;
    let meta = table.table_metadata(&def.columns, &t).map_err(unread)?;
    let held = Held::new(&def.columns, table, &t, &meta).with_nan(nan);
    RowRule::filter(condition, &held, lookup).map_err(NotChosen::Rule)
}

/// The zone among the operands of a function of times, its last.
fn zone_among(args: &[Expr]) -> Option<&Zone> {
    match args.last() {
        Some(Expr::Lit(Scalar::Zone(zone))) => Some(zone),
        _ => None,
    }
}

/// The `part` of each of the `n` times of `x`: of an instant as a clock of `zone` reads it,
/// and of a date and a civil date-time, without a zone, as they are written.
fn part_of_times<'e, 'a>(
    part: TimePart,
    x: &Block<'_, '_>,
    zone: Option<&Zone>,
    n: usize,
) -> Block<'e, 'a> {
    let clock = zone.map(|zone| zone.clone().clocks());
    let is_date = x.instant() == Some(Instant::Date);
    let read = |t: i64| match &clock {
        _ if is_date => Some(clock_of_date(t)),
        Some(clock) => clock(t),
        None => Some(t),
    };
    let mut states: States = None;
    let mut parts = |i: usize| {
        let reading = x.time(i).and_then(|t| read(t).ok_or(MISSING));
        reading.map_or_else(
            |state| {
                states.get_or_insert_with(|| vec![0; n])[i] = state;
                None
            },
            |t| Some(part.of(t)),
        )
    };
    if part == TimePart::Date {
        let days = (0..n).map(|i| parts(i).unwrap_or(0)).collect();
        return Block::Time(days, states, Instant::Date);
    }
    if let Some(names) = part.names() {
        let codes: Vec<i32> = (0..n)
            .map(|i| parts(i).map_or(i32::MIN, |code| code as i32))
            .collect();
        let texts = names.iter().map(|&name| Cow::Borrowed(name)).collect();
        // A block of labels holds no error of a row.
        return match states {
            Some(states) if states.iter().any(|&s| s > MISSING) => {
                let text =
                    |&code: &i32| Cow::Borrowed(*names.get(code as usize - 1).unwrap_or(&""));
                Block::Text(codes.iter().map(text).collect(), Some(states))
            }
            _ => {
                let none = Vec::new();
                let levels = Levels::Changed(Arc::new(ChangedLevels { texts, none }));
                Block::Label(Cow::Owned(codes), levels)
            }
        };
    }
    let numbers = (0..n).map(|i| parts(i).map_or(f64::NAN, |part| part as f64));
    let numbers = numbers.collect();
    Block::Number(Numbers::Own(numbers), states)
}

/// The states of the cells of a block; `None` where each has a value.
pub(super) type States = Option<Vec<u8>>;

/// Marks the cell `i` of a block of `n` cells as missing.
#[inline(never)]
fn mark_missing(states: &mut States, n: usize, i: usize) {
    states.get_or_insert_with(|| vec![0; n])[i] = MISSING;
}

/// The time from each of the `n` times of `x` to that of `y`, in `unit`: of two instants,
/// whose years the calendar of `zone` holds, or of two dates.
fn time_between<'e, 'a>(
    unit: TimeUnit,
    x: &Block<'_, '_>,
    y: &Block<'_, '_>,
    zone: Option<&Zone>,
    n: usize,
) -> Block<'e, 'a> {
    let clock = zone.map(|zone| zone.clone().clocks());
    let is_of = |block: &Block<'_, '_>| block.instant() == Some(Instant::Date);
    let of_dates = is_of(x) || is_of(y);
    let mut states: States = None;
    let times = (0..n).map(|i| match (x.time(i), y.time(i)) {
        (Ok(x), Ok(y)) if of_dates => unit.between_dates(x, y),
        (Ok(x), Ok(y)) => match &clock {
            Some(clock) => years_in_zone(x, y, clock).unwrap_or(f64::NAN),
            None => unit.between(x, y),
        },
        (x, y) => {
            let state = x.err().max(y.err()).unwrap_or(MISSING);
            states.get_or_insert_with(|| vec![0; n])[i] = state;
            f64::NAN
        }
    });
    let times = times.collect();
    Block::Number(Numbers::Own(times), states)
}

/// What the instants of a block are.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum Instant {
    Date,
    DateTime,
    Civil,
}

impl Instant {
    /// The instant `t` in ISO 8601.
    fn text(self, t: i64) -> String {
        match self {
            Instant::Date => date_text(t),
            Instant::DateTime => datetime_text(t),
            Instant::Civil => civil_datetime_text(t),
        }
    }

    fn scalar(self, t: i64) -> Scalar {
        match self {
            Instant::Date => Scalar::Date(t),
            Instant::DateTime => Scalar::DateTime(t),
            Instant::Civil => Scalar::Civil(t),
        }
    }
}

/// The numbers of a block: R's missing double is missing, and another `NaN`
/// is a value.
pub(super) enum Numbers<'a> {
    Host(&'a [f64]),
    Own(Vec<f64>),
}

impl Numbers<'_> {
    pub(super) fn all(&self) -> &[f64] {
        match self {
            Numbers::Host(x) => x,
            Numbers::Own(x) => x,
        }
    }
}

/// The cells of one expression in a block of rows.
pub(super) enum Block<'e, 'a> {
    /// Logicals, by `logical_of_state()`.
    Bool(Vec<u8>),
    /// The number of a cell whose state is missing is `NaN`.
    Number(Numbers<'a>, States),
    /// Days of dates, or microseconds of date-times.
    Time(Vec<i64>, States, Instant),
    Text(Vec<Cow<'a, str>>, States),
    /// The strings that a function wrote, which the cells of a column are not.
    Written(Written, States),
    /// The labels of a factor: 1-based codes, and those outside the levels
    /// missing.
    Label(Cow<'e, [i32]>, Levels<'e, 'a>),
    /// One value for every row.
    One(Scalar),
    /// One state for every row.
    Nothing(u8),
}

/// The levels of a block of labels.
pub(super) enum Levels<'e, 'a> {
    /// Those of a column.
    Column(&'e [Cow<'a, str>]),
    /// What a function gives for each level of a column, of which two may be one
    /// text.
    Changed(Arc<ChangedLevels>),
}

impl<'a> std::ops::Deref for Levels<'_, 'a> {
    type Target = [Cow<'a, str>];

    fn deref(&self) -> &[Cow<'a, str>] {
        match self {
            Levels::Column(levels) => levels,
            Levels::Changed(levels) => &levels.texts,
        }
    }
}

impl<'e, 'a> Block<'e, 'a> {
    /// Whether each cell is true or false.
    fn has_every_logical(&self) -> bool {
        matches!(self, Block::Bool(x) if x.iter().fold(0, |most, &v| most.max(v)) < NA)
    }

    /// Whether a cell can be an error, whose state a number has beside it.
    fn has_states(&self) -> bool {
        !matches!(self, Block::Number(_, None) | Block::One(_))
    }

    /// The value of a block of one row, or of every row.
    pub(super) fn scalar(&self) -> Option<Scalar> {
        let set = |s: &States| s.as_ref().is_none_or(|s| s[0] == 0);
        match self {
            Block::Bool(x) => (x[0] < NA).then_some(Scalar::Bool(x[0] == 1)),
            Block::Number(x, s) => {
                let x = x.all()[0];
                (set(s) && !is_na_real(x)).then_some(Scalar::Num(x))
            }
            Block::Time(x, s, of) => set(s).then(|| of.scalar(x[0])),
            Block::Text(x, s) => set(s).then(|| Scalar::Str(x[0].to_string())),
            Block::Written(x, s) => set(s).then(|| Scalar::Str(x.get(0).to_string())),
            Block::Label(codes, levels) => {
                label(levels, codes[0]).map(|l| Scalar::Str(l.to_string()))
            }
            Block::One(s) => Some(s.clone()),
            Block::Nothing(_) => None,
        }
    }

    /// The logicals of a condition.
    pub(super) fn logicals(self, n: usize) -> Result<Vec<u8>, RowsNotEvaluated> {
        match self {
            Block::Bool(x) => Ok(x),
            Block::One(Scalar::Bool(b)) => Ok(vec![u8::from(b); n]),
            Block::Nothing(s) => Ok(vec![logical_of_state(s); n]),
            _ => Err(RowsNotEvaluated::Internal(OperandFault::LogicalKind)),
        }
    }

    /// The block with `other` in the place of each missing value: of logicals and a logical,
    /// and of numbers and a number. `None` for any other two.
    fn filled(self, other: &Scalar) -> Option<Self> {
        // Every cell is written, so that each loop runs over vectors.
        match (self, other) {
            (Block::Bool(mut x), Scalar::Bool(other)) => {
                let other = u8::from(*other);
                x.iter_mut()
                    .for_each(|v| *v = if *v == NA { other } else { *v });
                Some(Block::Bool(x))
            }
            (Block::Number(x, mut states), Scalar::Num(other)) => {
                let of = |x: f64| if is_na_real(x) { *other } else { x };
                let mut x = match x {
                    Numbers::Host(x) => x.iter().map(|x| of(*x)).collect(),
                    Numbers::Own(mut x) => {
                        x.iter_mut().for_each(|x| *x = of(*x));
                        x
                    }
                };
                let states_of = states.iter_mut().flatten();
                for (x, s) in x.iter_mut().zip(states_of).filter(|(_, s)| **s == MISSING) {
                    (*x, *s) = (*other, 0);
                }
                Some(Block::Number(Numbers::Own(x), states))
            }
            _ => None,
        }
    }

    /// The numbers, or the one of every row, and the states.
    fn numbers(&self, n: usize) -> Result<(Operand<'_>, States), RowsNotEvaluated> {
        match self {
            Block::Number(x, s) => Ok((Operand::Many(x.all()), s.clone())),
            Block::One(Scalar::Num(x)) => Ok((Operand::One(*x), None)),
            Block::Nothing(s) => Ok((Operand::One(NA_NUMBER), (*s > MISSING).then(|| vec![*s; n]))),
            _ => Err(RowsNotEvaluated::Internal(OperandFault::NumberKind)),
        }
    }

    /// The text of cell `i`, `Err` its state.
    pub(super) fn text(&self, i: usize) -> Result<&str, u8> {
        match self {
            Block::Text(x, s) => match s.as_ref().map_or(0, |s| s[i]) {
                0 => Ok(&x[i]),
                s => Err(s),
            },
            Block::Written(x, s) => match s.as_ref().map_or(0, |s| s[i]) {
                0 => Ok(x.get(i)),
                s => Err(s),
            },
            Block::Label(codes, levels) => label(levels, codes[i]).ok_or(MISSING),
            Block::One(Scalar::Str(t)) => Ok(t),
            Block::Nothing(s) => Err(*s),
            _ => Err(MISSING),
        }
    }

    /// The instant of cell `i`, `Err` its state.
    pub(super) fn time(&self, i: usize) -> Result<i64, u8> {
        match self {
            Block::Time(x, s, _) => match s.as_ref().map_or(0, |s| s[i]) {
                0 => Ok(x[i]),
                s => Err(s),
            },
            Block::One(Scalar::Date(x) | Scalar::DateTime(x) | Scalar::Civil(x)) => Ok(*x),
            Block::Nothing(s) => Err(*s),
            _ => Err(MISSING),
        }
    }

    fn is_text(&self) -> bool {
        matches!(
            self,
            Block::Text(..) | Block::Written(..) | Block::Label(..) | Block::One(Scalar::Str(_))
        )
    }

    /// What the instants of the block are, if it holds some.
    fn instant(&self) -> Option<Instant> {
        match self {
            Block::Time(_, _, of) => Some(*of),
            Block::One(Scalar::Date(_)) => Some(Instant::Date),
            Block::One(Scalar::DateTime(_)) => Some(Instant::DateTime),
            Block::One(Scalar::Civil(_)) => Some(Instant::Civil),
            _ => None,
        }
    }

    /// The instant of every row.
    fn one_time(&self) -> Option<i64> {
        match self {
            Block::One(Scalar::Date(x) | Scalar::DateTime(x) | Scalar::Civil(x)) => Some(*x),
            _ => None,
        }
    }

    fn is_time(&self) -> bool {
        self.instant().is_some()
    }

    pub(super) fn is_number(&self) -> bool {
        matches!(self, Block::Number(..) | Block::One(Scalar::Num(_)))
    }
}

/// The level of a code, `None` for one outside the levels.
fn label<'s>(levels: &'s [Cow<'_, str>], code: i32) -> Option<&'s str> {
    let at = usize::try_from(code).ok()?.checked_sub(1)?;
    levels.get(at).map(|l| &**l)
}

/// The numbers of an operand.
#[derive(Clone, Copy)]
enum Operand<'s> {
    Many(&'s [f64]),
    One(f64),
}

impl Operand<'_> {
    /// `f` of each pair of cells.
    #[inline]
    fn with<T>(self, other: Operand<'_>, n: usize, f: impl Fn(f64, f64) -> T) -> Vec<T> {
        match (self, other) {
            (Operand::Many(a), Operand::Many(b)) => {
                a.iter().zip(b).map(|(&a, &b)| f(a, b)).collect()
            }
            (Operand::Many(a), Operand::One(b)) => a.iter().map(|&a| f(a, b)).collect(),
            (Operand::One(a), Operand::Many(b)) => b.iter().map(|&b| f(a, b)).collect(),
            (Operand::One(a), Operand::One(b)) => (0..n).map(|_| f(a, b)).collect(),
        }
    }

    /// `f` of each pair of cells, written into `out` as it is.
    #[inline]
    fn fill(self, other: Operand<'_>, out: &mut [f64], f: impl Fn(f64, f64) -> f64) {
        match (self, other) {
            (Operand::Many(a), Operand::Many(b)) => {
                for ((o, &a), &b) in out.iter_mut().zip(a).zip(b) {
                    *o = f(a, b);
                }
            }
            (Operand::Many(a), Operand::One(b)) => {
                for (o, &a) in out.iter_mut().zip(a) {
                    *o = f(a, b);
                }
            }
            (Operand::One(a), Operand::Many(b)) => {
                for (o, &b) in out.iter_mut().zip(b) {
                    *o = f(a, b);
                }
            }
            (Operand::One(a), Operand::One(b)) => out.fill(f(a, b)),
        }
    }

    /// Whether `f` holds for a cell. It reads each one, so that the loop
    /// vectorizes.
    #[inline]
    fn any(self, f: impl Fn(f64) -> bool) -> bool {
        match self {
            Operand::Many(x) => x.iter().fold(false, |any, &x| any | f(x)),
            Operand::One(x) => f(x),
        }
    }

    /// The cell `i`.
    #[inline]
    fn at(self, i: usize) -> f64 {
        match self {
            Operand::Many(x) => x[i],
            Operand::One(x) => x,
        }
    }

    fn each<T>(self, n: usize, f: impl Fn(f64) -> T) -> Vec<T> {
        self.with(Operand::One(0.0), n, |a, _| f(a))
    }

    /// `f` of each pair of cells, an operation on numbers, whose `NaN`
    /// [`nan_of`] decides.
    fn numbers_with(self, other: Operand<'_>, n: usize, f: impl Fn(f64, f64) -> f64) -> Vec<f64> {
        self.with(other, n, |a, b| nan_of(f(a, b), a, b))
    }

    /// `f` of each cell, an operation on numbers, whose `NaN` [`nan_of`]
    /// decides.
    fn numbers_each(self, n: usize, f: impl Fn(f64) -> f64) -> Vec<f64> {
        self.each(n, |x| nan_of(f(x), x, x))
    }

    /// `f` of each pair of cells, written into `out`, with its `NaN` as
    /// [`nan_of`] decides; whether a written value is an infinity, and
    /// whether one is a `NaN` other than R's missing double, found in the same
    /// loop, so that no pass over `out` follows.
    fn write_with(
        self,
        other: Operand<'_>,
        out: &mut [f64],
        f: impl Fn(f64, f64) -> f64,
    ) -> calc::NonFinite {
        // A select, which the compiler vectorizes, where a store under a
        // condition stays scalar. The greatest absolute value, which
        // `f64::max` takes over the numbers and past `NaN`, is infinite where
        // a value is: a maximum vectorizes, where an OR of a comparison's
        // results does not. A `NaN` of `nan_of()` has the bits of `f64::NAN`,
        // so that 1 where a cell has them, 0 elsewhere, has a maximum of 1
        // where a written value is `NaN`.
        let mut most = 0.0f64;
        let mut nan = 0.0f64;
        let nan_bits = f64::NAN.to_bits();
        let is_nan = |v: f64| if v.to_bits() == nan_bits { 1.0 } else { 0.0 };
        match (self, other) {
            (Operand::Many(a), Operand::Many(b)) => {
                for ((o, &a), &b) in out.iter_mut().zip(a).zip(b) {
                    let v = nan_of(f(a, b), a, b);
                    *o = v;
                    most = most.max(v.abs());
                    nan = nan.max(is_nan(v));
                }
            }
            (Operand::Many(a), Operand::One(b)) => {
                for (o, &a) in out.iter_mut().zip(a) {
                    let v = nan_of(f(a, b), a, b);
                    *o = v;
                    most = most.max(v.abs());
                    nan = nan.max(is_nan(v));
                }
            }
            (Operand::One(a), Operand::Many(b)) => {
                for (o, &b) in out.iter_mut().zip(b) {
                    let v = nan_of(f(a, b), a, b);
                    *o = v;
                    most = most.max(v.abs());
                    nan = nan.max(is_nan(v));
                }
            }
            (Operand::One(a), Operand::One(b)) => {
                let v = nan_of(f(a, b), a, b);
                out.fill(v);
                if !out.is_empty() {
                    most = v.abs();
                    nan = is_nan(v);
                }
            }
        }
        calc::NonFinite {
            infinite: most == f64::INFINITY,
            nan: nan == 1.0,
        }
    }

    /// `x^k` of each cell, for the exponent 3 or 4, written into `out` as
    /// [`Operand::write_with`] writes it. Neither power has an error. Cells
    /// that all have exact products, or are `NaN`, take a loop without a branch,
    /// which the compiler vectorizes: the products of a `NaN` are `NaN`, and
    /// [`nan_of`] tells a missing cell from it.
    fn write_products(self, k: f64, out: &mut [f64]) -> calc::NonFinite {
        let takes = |x: f64| !is_beyond_exact_products(x);
        let exact = match self {
            Operand::Many(x) => x.iter().fold(true, |all, &x| all & takes(x)),
            Operand::One(x) => takes(x),
        };
        let exponent = Operand::One(k);
        if !exact {
            let power = crate::math::power();
            self.write_with(exponent, out, |x, k| power_of(power, x, k))
        } else if k == 3.0 {
            self.write_with(exponent, out, |x, _| cube(x))
        } else {
            self.write_with(exponent, out, |x, _| fourth_power(x))
        }
    }
}

/// The numbers of the operand `x` with the states `s`, each missing by its
/// state made R's missing double, as a missing cell of a column is, and its
/// state cleared; `None` where no state is missing. An aggregate, a count of
/// characters, and an `if` give their missing cells by a state.
fn missing_as_cells(x: Operand<'_>, s: &mut States) -> Option<Vec<f64>> {
    let states = s.as_mut().filter(|s| s.contains(&MISSING))?;
    let mut out = x.each(states.len(), |x| x);
    for (o, s) in out.iter_mut().zip(states) {
        if *s == MISSING {
            (*o, *s) = (NA_NUMBER, 0);
        }
    }
    Some(out)
}

/// `x^y` of each pair of cells, written into `out` as [`Operand::write_with`]
/// writes it, and the states of the cells: those of the operands, `s` and `t`,
/// with the errors of the power ([`power_undefined`]) where `refuses_nan`. A
/// power with a missing operand is missing, `missing ^ 0` and `1 ^ missing`
/// included.
///
/// The loop that calls the platform's power does nothing else where no operand
/// has a `NaN`, a missing cell included: a value that it keeps for each cell
/// across the call costs a tenth of its time.
fn power_into(
    (x, mut s): (Operand<'_>, States),
    (y, mut t): (Operand<'_>, States),
    out: &mut [f64],
    refuses_nan: bool,
) -> (States, calc::NonFinite) {
    let cells = (missing_as_cells(x, &mut s), missing_as_cells(y, &mut t));
    let x = cells.0.as_deref().map_or(x, Operand::Many);
    let y = cells.1.as_deref().map_or(y, Operand::Many);
    let mut states = merge(s, t);
    match y {
        // A square is one product, without an error.
        Operand::One(2.0) => return (states, x.write_with(y, out, |x, _| x * x)),
        Operand::One(k @ (3.0 | 4.0)) => return (states, x.write_products(k, out)),
        _ => {}
    }
    let power = crate::math::power();
    // An error needs a negative base and a fraction; each comparison lets a
    // `NaN` pass.
    let may_fail = match y {
        Operand::One(k) => k.fract() != 0.0 && x.any(|x| x < 0.0),
        Operand::Many(_) => x.any(|x| x < 0.0),
    };
    let failed = (refuses_nan && may_fail).then(|| x.with(y, out.len(), power_undefined));
    let has_nan = x.any(f64::is_nan) || y.any(f64::is_nan);
    match (y, has_nan) {
        // A constant exponent other than 2, 3, and 4 takes the platform's
        // power without a test of its own.
        (Operand::One(_), false) => x.fill(y, out, |x, y| power.of(x, y)),
        (_, false) => x.fill(y, out, |x, y| power_of(power, x, y)),
        (Operand::One(_), true) => x.fill(y, out, |x, y| of_present(x, y, |x, y| power.of(x, y))),
        (_, true) => x.fill(y, out, |x, y| {
            of_present(x, y, |x, y| power_of(power, x, y))
        }),
    }
    // The library's `NaN` of a power without a real value has the sign bit on x86-64, and
    // `nan_of()` gives the bits that a column keeps and that a search for `NaN` compares.
    if may_fail && !has_nan {
        for o in out.iter_mut() {
            *o = if o.is_nan() { f64::NAN } else { *o };
        }
    }
    // The library gives `-Inf` for `-0` to a negative odd power.
    let may_divide = match y {
        Operand::One(k) => k < 0.0,
        Operand::Many(_) => true,
    };
    if may_divide && x.any(|x| x == 0.0) {
        let infinite = x.with(y, out.len(), |x, y| x == 0.0 && y < 0.0);
        for (o, _) in out.iter_mut().zip(infinite).filter(|(_, is)| *is) {
            *o = f64::INFINITY;
        }
    }
    if let Some(failed) = failed {
        states = mark(states, &failed, POWER_STATE);
    }
    (states, super::kernel::found(out))
}

/// `x^y` by `power` where `x` or `y` may be a `NaN`: missing where one is
/// missing, and as [`one_or()`] gives it elsewhere.
#[inline(always)]
fn of_present(x: f64, y: f64, power: impl FnOnce(f64, f64) -> f64) -> f64 {
    match is_na_real(x) || is_na_real(y) {
        true => NA_NUMBER,
        false => nan_of(one_or(x, y, || power(x, y)), x, y),
    }
}

/// The cells `x op y` of two finite or infinite numbers that have no value, for
/// `op` a division, a floored division, or a remainder, and their state.
fn undefined_quotients(op: Op, x: Operand<'_>, y: Operand<'_>, n: usize) -> (Vec<bool>, u8) {
    match op {
        Op::FloorMod | Op::IntegerMod | Op::IntegerDiv => {
            let state = match op {
                Op::IntegerDiv => INTEGER_DIVISION_STATE,
                _ => REMAINDER_STATE,
            };
            (x.with(y, n, |a, b| b == 0.0 && !a.is_nan()), state)
        }
        _ => (x.with(y, n, |a, b| b == 0.0 && a == 0.0), ZERO_STATE),
    }
}

/// What [`Eval::numbers_into`] gives: numbers written into the caller's
/// cells, with their states, or the block of an expression that it does not
/// compute in place.
pub(super) enum Placed<'e, 'a> {
    /// The numbers are in the caller's cells, `NA_NUMBER` where missing,
    /// with the states of the cells, and whether a written number is an
    /// infinity or a `NaN` other than R's missing double (a cell that its
    /// state then makes missing may count).
    Written(States, calc::NonFinite),
    /// The expression's block.
    Block(Block<'e, 'a>),
}

/// The states of a result: the greatest of the operands', since an error is
/// above a missing cell.
fn merge(a: States, b: States) -> States {
    match (a, b) {
        (None, s) | (s, None) => s,
        (Some(mut a), Some(b)) => {
            a.iter_mut().zip(&b).for_each(|(a, &b)| *a = (*a).max(b));
            Some(a)
        }
    }
}

/// Marks the cells of `states` where `is` as `state`, unless they are an
/// error.
fn mark(states: States, is: &[bool], state: u8) -> States {
    // It reads each cell, so that the loop vectorizes.
    if !is.iter().fold(false, |any, &x| any | x) {
        return states;
    }
    let mut s = states.unwrap_or_else(|| vec![0; is.len()]);
    for (s, &is) in s.iter_mut().zip(is) {
        if is && *s <= MISSING {
            *s = state;
        }
    }
    Some(s)
}

/// A logical for each cell with a value, and the state of another.
fn overlay(mut x: Vec<u8>, states: States) -> Vec<u8> {
    if let Some(s) = states {
        for (x, &s) in x.iter_mut().zip(&s) {
            if s != 0 {
                *x = logical_of_state(s);
            }
        }
    }
    x
}

/// A comparison of numbers, missing where one is `NaN`; [`settle_nan()`] gives the answer
/// where a `NaN` is no missing value.
#[inline]
fn compare_numbers(
    a: Operand<'_>,
    b: Operand<'_>,
    n: usize,
    f: impl Fn(f64, f64) -> bool,
) -> Vec<u8> {
    a.with(b, n, |x, y| {
        let missing = u8::from(x.is_nan() | y.is_nan());
        (u8::from(f(x, y)) & (1 - missing)) | (missing * NA)
    })
}

/// [`compare_numbers()`] by the comparison `op`.
fn compared_by(op: Op, x: Operand<'_>, y: Operand<'_>, n: usize) -> Vec<u8> {
    match op {
        Op::Eq => compare_numbers(x, y, n, |x, y| x == y),
        Op::Ne => compare_numbers(x, y, n, |x, y| x != y),
        Op::Lt => compare_numbers(x, y, n, |x, y| x < y),
        Op::Le => compare_numbers(x, y, n, |x, y| x <= y),
        Op::Gt => compare_numbers(x, y, n, |x, y| x > y),
        _ => compare_numbers(x, y, n, |x, y| x >= y),
    }
}

/// `x` for `e`, the call `nan_to_missing(x)`, and `e` for a number that is no `NaN`: what a
/// comparison reads where a `NaN` makes it missing.
fn missing_for_nan(e: &Expr) -> Option<&Expr> {
    match e {
        Expr::Op(Op::NanToMissing, xs) => Some(&xs[0]),
        Expr::Lit(Scalar::Num(k)) if !k.is_nan() => Some(e),
        _ => None,
    }
}

/// Writes `answer`, that of an operation with a `NaN`, to each missing cell of `out` that
/// has a `NaN` other than a missing value among its operands, of which `is_missing` tells a
/// missing one; gives the places of these cells.
fn settle_nan(out: &mut [u8], answer: bool, is_missing: impl Fn(usize) -> bool) -> Vec<u32> {
    // Of the cells of a word at once, those with the bit of a missing one, the only state
    // that a comparison writes; the lowest byte is the first cell.
    const WORD: usize = size_of::<u128>();
    const MISSING_CELLS: u128 = u128::from_le_bytes([NA; WORD]);
    let mut met = Vec::new();
    let mut settle = |at: usize, v: &mut u8| {
        if *v == NA && !is_missing(at) {
            *v = u8::from(answer);
            met.push(at as u32);
        }
    };
    let (words, rest) = out.as_chunks_mut::<WORD>();
    let from = words.len() * WORD;
    for (k, cells) in words.iter_mut().enumerate() {
        let mut left = u128::from_le_bytes(*cells) & MISSING_CELLS;
        while left != 0 {
            let i = left.trailing_zeros() as usize / 8;
            settle(k * WORD + i, &mut cells[i]);
            left &= left - 1;
        }
    }
    for (i, v) in rest.iter_mut().enumerate() {
        settle(from + i, v);
    }
    met
}

const _: () = assert!(
    NA.is_power_of_two(),
    "one bit tells a missing cell from an answer"
);

/// The literals of an `in`, each kind apart, so that a needle matches an item
/// exactly where the eager path's equality (`eval::scalar_eq()`) holds: a
/// number a number; a string a string, or a date, a date-time, or a civil
/// date-time that the string writes; an instant an instant of its kind, or a
/// string that writes it; and a logical a logical. A null item matches
/// nothing, since a missing needle makes the `in` missing first, and an item
/// of another kind, such as an array, matches no needle of a column.
///
/// The sets are those of `hashbrown`, whose hasher reads a short text in a few
/// nanoseconds: a condition hashes every cell of its column. A comparison with each
/// item in turn takes longer from three items on, and from one on where the texts have
/// one length.
#[derive(Default)]
struct Set<'e> {
    numbers: Vec<u64>,
    texts: HashSet<&'e str>,
    bools: [bool; 2],
    /// The days, microseconds, and civil microseconds of the items of each
    /// kind of instant.
    instants: [HashSet<i64>; 3],
    /// Whether an item is an instant, which a string needle can write.
    has_instants: bool,
}

/// A number as a key: equal numbers have one, and 0 and -0.
fn key(x: f64) -> u64 {
    (x + 0.0).to_bits()
}

/// The place of the kind of instant `of` in [`Set::instants`].
fn slot(of: Instant) -> usize {
    match of {
        Instant::Date => 0,
        Instant::DateTime => 1,
        Instant::Civil => 2,
    }
}

/// The instant of each kind that the string `s` writes, where it writes one.
fn written_instants(s: &str) -> [Option<i64>; 3] {
    use crate::access::{valid_civil_datetime, valid_date, valid_posixct};
    use crate::canonical::{civil_datetime_micros, date_days, datetime_micros};
    [
        valid_date(s).then(|| date_days(s)),
        valid_posixct(s).then(|| datetime_micros(s)),
        valid_civil_datetime(s).then(|| civil_datetime_micros(s)),
    ]
}

/// Whether the string `x` writes an instant item of `xs`, a date, a
/// date-time, or a civil date-time, as the eager path's equality reads a
/// string compared with an instant.
fn text_writes_an_item(x: &str, xs: &[Scalar]) -> bool {
    let mut written = None;
    xs.iter().any(|y| {
        let (k, t) = match y {
            Scalar::Date(t) => (0, t),
            Scalar::DateTime(t) => (1, t),
            Scalar::Civil(t) => (2, t),
            _ => return false,
        };
        written.get_or_insert_with(|| written_instants(x))[k] == Some(*t)
    })
}

impl<'e> Set<'e> {
    fn of(xs: &'e [Scalar]) -> Set<'e> {
        let mut set = Set::default();
        for x in xs {
            match x {
                // No number equals `NaN`.
                Scalar::Num(x) if x.is_nan() => {}
                Scalar::Num(x) => set.numbers.push(key(*x)),
                Scalar::Str(t) => {
                    set.texts.insert(t.as_str());
                }
                Scalar::Bool(b) => set.bools[usize::from(*b)] = true,
                Scalar::Date(t) | Scalar::DateTime(t) | Scalar::Civil(t) => {
                    let k = match x {
                        Scalar::Date(_) => 0,
                        Scalar::DateTime(_) => 1,
                        _ => 2,
                    };
                    set.instants[k].insert(*t);
                    set.has_instants = true;
                }
                _ => {}
            }
        }
        set.numbers.sort_unstable();
        set
    }

    fn number(&self, x: f64) -> bool {
        if self.numbers.len() <= 8 {
            self.numbers.contains(&key(x))
        } else {
            self.numbers.binary_search(&key(x)).is_ok()
        }
    }

    /// Whether the string `t` is an item, or writes an instant of an item.
    #[inline]
    fn text(&self, t: &str) -> bool {
        self.texts.contains(t)
            || (self.has_instants
                && written_instants(t)
                    .into_iter()
                    .zip(&self.instants)
                    .any(|(w, k)| w.is_some_and(|w| k.contains(&w))))
    }

    /// The instants of the kind `of` that an item is or writes.
    fn instants_of(&self, of: Instant) -> HashSet<i64> {
        let k = slot(of);
        let mut out = self.instants[k].clone();
        out.extend(self.texts.iter().filter_map(|t| written_instants(t)[k]));
        out
    }
}

/// A column as the host holds it.
enum Column<'a, A> {
    Double(A, Option<&'a [f64]>),
    Integer(A, Option<&'a [i32]>),
    Logical(A),
    Character(A),
    Date(A),
    Datetime(A),
    Civil(A),
    /// A factor, with the place of each level in the declared order where the host's levels
    /// are an encoding of the labels.
    Factor(Factor<'a, A>, Option<DeclaredOrder>),
    Absent,
}

/// The rows of a table in groups, which the order of their keys numbers from
/// 0.
#[derive(Debug, Clone)]
pub struct Groups {
    /// The group of each row.
    pub ids: Vec<u32>,
    /// The number of groups.
    pub count: usize,
    /// The first row of each group.
    pub first: Vec<u32>,
    /// The row of each group whose keys a summary shows: the first whose
    /// numbers hold no negative zero, or the first row, so that the keys of a
    /// group of `0` and `-0` do not depend on the order of its rows.
    pub shown: Vec<u32>,
    /// The number of rows of each group.
    sizes: Vec<u32>,
    /// The rows of the largest group.
    largest: usize,
    /// The rows of each group in order, made when a median asks for them.
    order: std::sync::OnceLock<GroupRows>,
}

/// The rows of each of [`Groups`], in order: those of group `k` are
/// `rows[starts[k]..starts[k + 1]]`.
#[derive(Debug, Clone)]
pub(super) struct GroupRows {
    starts: Vec<u32>,
    rows: Vec<u32>,
}

impl GroupRows {
    /// The rows of group `k`, in order.
    pub(super) fn of(&self, k: usize) -> &[u32] {
        &self.rows[self.starts[k] as usize..self.starts[k + 1] as usize]
    }
}

/// The groups up to which [`Groups::new()`] counts the rows of each group in
/// four counts, whose 16 bytes a group stay in the core's cache.
const FEW_GROUPS: usize = 4096;

/// The size `sizes` and the first row `first` of each group of `ids`, from
/// four counts of each group in `counts`, zero, four times the groups: the
/// count `j` of a group counts its rows `r` with `r % 4 == j`. `first` holds
/// `u32::MAX` at each group before its first row.
fn count_few(ids: &[u32], sizes: &mut [u32], first: &mut [u32], counts: &mut [u32]) {
    let groups = sizes.len();
    let mut found = 0;
    for (r, &k) in ids.iter().enumerate() {
        if found == groups {
            break;
        }
        let f = &mut first[k as usize];
        if *f == u32::MAX {
            *f = r as u32;
            found += 1;
        }
    }
    let (c0, rest) = counts.split_at_mut(groups);
    let (c1, rest) = rest.split_at_mut(groups);
    let (c2, c3) = rest.split_at_mut(groups);
    let (fours, rest) = ids.as_chunks::<4>();
    for &[a, b, c, d] in fours {
        c0[a as usize] += 1;
        c1[b as usize] += 1;
        c2[c as usize] += 1;
        c3[d as usize] += 1;
    }
    for &k in rest {
        c0[k as usize] += 1;
    }
    for (g, s) in sizes.iter_mut().enumerate() {
        *s = c0[g] + c1[g] + c2[g] + c3[g];
    }
}

impl Groups {
    /// The groups of `ids`, which number `count` groups from 0, each with a
    /// row. The facts of each group are reserved by `try_reserve()`, and a
    /// failure is [`MemoryRefusal::Failed`] of `part`. Up to
    /// `FEW_GROUPS` groups, a pass finds the first row of each group and
    /// stops once each has one, and four counts of each group, one for each
    /// row of every four, give the sizes: the rows that follow each other
    /// then add to different counts, where one count of a group would make
    /// each row wait for the row before it of the same group.
    pub fn new(ids: Vec<u32>, count: usize, part: &'static str) -> Result<Groups, MemoryRefusal> {
        let mut sizes: Vec<u32> = try_zeros(count, part)?;
        let mut first = try_vec(count, u32::MAX, part)?;
        if count <= FEW_GROUPS {
            let mut counts: Vec<u32> = try_zeros(4 * count, part)?;
            count_few(&ids, &mut sizes, &mut first, &mut counts);
        } else {
            for (r, &k) in ids.iter().enumerate() {
                let k = k as usize;
                if sizes[k] == 0 {
                    first[k] = r as u32;
                }
                sizes[k] += 1;
            }
        }
        Groups::from_parts(ids, sizes, first, part)
    }

    /// The groups of `ids`, with the number of rows and the first row of
    /// each. The row that each group shows, its first, is reserved by
    /// `try_reserve()`, and a failure is [`MemoryRefusal::Failed`] of `part`.
    pub(super) fn from_parts(
        ids: Vec<u32>,
        sizes: Vec<u32>,
        first: Vec<u32>,
        part: &'static str,
    ) -> Result<Groups, MemoryRefusal> {
        let mut shown = try_with_capacity(first.len(), part)?;
        shown.extend_from_slice(&first);
        Ok(Groups {
            ids,
            count: sizes.len(),
            shown,
            first,
            largest: sizes.iter().max().map_or(0, |&n| n as usize),
            sizes,
            order: std::sync::OnceLock::new(),
        })
    }

    /// The groups with the rows they show: of each group, the first row that
    /// `odd` does not mark, or its first row. The mark of each group is
    /// reserved by `try_reserve()`, and a failure is
    /// [`MemoryRefusal::Failed`] of `part`.
    pub(super) fn showing(
        mut self,
        odd: &[bool],
        part: &'static str,
    ) -> Result<Groups, MemoryRefusal> {
        let mut found = try_vec(self.count, false, part)?;
        for (g, &r) in self.first.iter().enumerate() {
            found[g] = !odd[r as usize];
        }
        for (r, &g) in self.ids.iter().enumerate() {
            let g = g as usize;
            if !found[g] && !odd[r] {
                self.shown[g] = r as u32;
                found[g] = true;
            }
        }
        Ok(self)
    }

    /// The rows of each group, in order, made at the first call and kept, or
    /// the refusal of their memory.
    pub(super) fn rows(&self) -> Result<&GroupRows, MemoryRefusal> {
        if let Some(held) = self.order.get() {
            return Ok(held);
        }
        let mut starts: Vec<u32> = try_zeros(self.count + 1, STATES)?;
        for k in 0..self.count {
            starts[k + 1] = starts[k] + self.sizes[k];
        }
        let mut next = try_collect(starts[..self.count].iter().copied(), STATES)?;
        let mut rows: Vec<u32> = try_zeros(self.ids.len(), STATES)?;
        for (r, &k) in self.ids.iter().enumerate() {
            rows[next[k as usize] as usize] = r as u32;
            next[k as usize] += 1;
        }
        Ok(self.order.get_or_init(|| GroupRows { starts, rows }))
    }

    /// The rows of the largest group, 0 without a group.
    pub fn largest(&self) -> usize {
        self.largest
    }

    /// The number of rows of each group.
    pub fn sizes(&self) -> impl ExactSizeIterator<Item = usize> + '_ {
        self.sizes.iter().map(|&n| n as usize)
    }
}

/// The values of an aggregate or a call for each group, or for the table.
pub(super) enum Values {
    Numbers(Vec<f64>),
    Times(Vec<i64>, Instant),
    Logicals(Vec<bool>),
    Texts(Vec<String>),
}

/// Why the evaluator of a rule's or an expression's rows gives no result. Its
/// `Display` writes the text that a message states after its subject.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum RowsNotEvaluated {
    /// A choice of rows indexes at most `u32::MAX` rows; the table has this
    /// many.
    TooManyRows(usize),
    /// A cell of an argument of a call of a typed function is an error.
    Row(RowError),
    /// A call of a typed function gives no values.
    Call {
        /// The function's qualified name.
        function: String,
        /// The group, from 0, or 0 for every call.
        group: usize,
        /// Why the call gives no values.
        cause: CallCause,
    },
    /// The memory of the cells of an argument of a call of a typed function is
    /// refused.
    Memory(Box<crate::memory::MemoryRefusal>),
    /// An operand is of another kind or shape than its operator reads, which
    /// the compilation of the rule rules out.
    Internal(OperandFault),
}

/// An operand of the evaluator of rows of another kind or shape than its
/// operator reads, which the compilation of a rule or an expression rules
/// out.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum OperandFault {
    /// A condition gives values of another kind than logical.
    LogicalKind,
    /// An operand read as numbers gives values of another kind.
    NumberKind,
    /// The operand of `first()` or `last()` has no kind.
    ExtremeKind,
    /// An expression reads a whole field, where the evaluator reads cells.
    WholeField,
    /// The branches of an `if` give values of more than one kind.
    BranchKinds,
    /// The operands of a comparison are of two kinds.
    CompareKinds,
    /// The operand of `in` (R's `%in%`) gives no cells.
    MemberOperand,
    /// The cells of an operand are of more than one kind.
    CellKinds,
}

impl OperandFault {
    /// `self` and the syntax `s` -> the fault, as a message states it after
    /// its subject, an operator by its spelling in `s`
    /// ([`super::text::operator_in`]): `in` in the host-neutral syntax and
    /// `%in%` in R.
    pub fn text(self, s: &dyn crate::problem::Syntax) -> String {
        let fixed = match self {
            OperandFault::LogicalKind => "a condition gives values of another kind than logical",
            OperandFault::NumberKind => "an operand read as numbers gives values of another kind",
            OperandFault::ExtremeKind => "the operand of `first()` or `last()` has no kind",
            OperandFault::WholeField => {
                "an expression reads a whole field, where the evaluator reads cells"
            }
            OperandFault::BranchKinds => {
                "the branches of an `if` give values of more than one kind"
            }
            OperandFault::CompareKinds => "the operands of a comparison are of two kinds",
            OperandFault::MemberOperand => {
                return format!(
                    "the operand of `{}` gives no cells",
                    super::text::operator_in(crate::ir::Operator::In, s)
                );
            }
            OperandFault::CellKinds => "the cells of the operand are of more than one kind",
        };
        fixed.to_string()
    }
}

/// Why a call of a typed function gives no values.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum CallCause {
    /// The function's error as the host states it: the text of a user's
    /// function, which the host converts and the core carries as given.
    Host(String),
    /// The host gives `given` values for `calls` calls.
    Count {
        /// The values the host gives.
        given: usize,
        /// The calls.
        calls: usize,
    },
    /// The function gives a value of another kind than its declared return
    /// type; `Display` words the two kinds.
    Kind {
        /// The value given.
        given: CallValue,
        /// The declared return type's kind.
        declared: Kind,
    },
}

impl RowsNotEvaluated {
    /// `self` and the syntax `s` -> the cause, as a message states it after
    /// its subject, an operator by its spelling in `s`.
    pub fn text(&self, s: &dyn crate::problem::Syntax) -> String {
        match self {
            RowsNotEvaluated::TooManyRows(rows) => format!(
                "rows are chosen in a table of at most 4,294,967,295; this one has {}",
                crate::message::group_digits(*rows as u64)
            ),
            RowsNotEvaluated::Row(e) => e.cause.text().to_string(),
            RowsNotEvaluated::Call { cause, .. } => cause.to_string(),
            RowsNotEvaluated::Memory(refused) => refused.need_text(),
            RowsNotEvaluated::Internal(fault) => fault.text(s),
        }
    }
}

impl From<Box<MemoryRefusal>> for RowsNotEvaluated {
    fn from(refused: Box<MemoryRefusal>) -> Self {
        RowsNotEvaluated::Memory(refused)
    }
}

impl From<MemoryRefusal> for RowsNotEvaluated {
    fn from(refused: MemoryRefusal) -> Self {
        RowsNotEvaluated::Memory(Box::new(refused))
    }
}

/// The cause in the host-neutral syntax ([`RowsNotEvaluated::text`]).
impl std::fmt::Display for RowsNotEvaluated {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.text(&crate::problem::Neutral))
    }
}

/// Why the table of a computation or of a choice of rows does not read: the
/// cause of the record `internal` of [`crate::diagnostic::tables::Check::TableRead`],
/// and of the refusals `join_table_unread`, `pivot_table_unread`, and
/// `unpivot_table_unread`, worded in the syntax of the record
/// ([`TableNotRead::text()`]).
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum TableNotRead {
    /// The value does not read as the table, its metadata, or a column's
    /// type: the problem of the access.
    Form(crate::access::Form),
    /// Two columns of the table have the name.
    RepeatedName(String),
    /// The column of the name has a type of no column kind.
    NoColumnType(String),
    /// A grouping of rows indexes at most `u32::MAX` rows; the table has this
    /// many.
    TooManyRowsToGroup(usize),
    /// The evaluator of the rows gives no result.
    Rows(RowsNotEvaluated),
}

impl TableNotRead {
    /// `self` and the syntax `s` -> the cause, as a message states it after
    /// its subject: the access's problem in `s`, "two columns are named `a`",
    /// a column of no column kind, the limit of a grouping's rows, or the evaluator's text.
    pub fn text(&self, s: &dyn crate::problem::Syntax) -> String {
        match self {
            TableNotRead::Form(f) => f.sentence(s),
            TableNotRead::RepeatedName(name) => format!("two columns are named {}", s.name(name)),
            TableNotRead::NoColumnType(name) => {
                format!("the column {} has a type of no column kind", s.name(name))
            }
            TableNotRead::TooManyRowsToGroup(rows) => {
                format!(
                    "rows are grouped in a table of at most 4,294,967,295; this one has {}",
                    crate::message::group_digits(*rows as u64)
                )
            }
            TableNotRead::Rows(e) => e.text(s),
        }
    }
}

impl From<crate::access::Form> for TableNotRead {
    fn from(f: crate::access::Form) -> Self {
        TableNotRead::Form(f)
    }
}

impl std::fmt::Display for CallCause {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            CallCause::Host(message) => f.write_str(message),
            CallCause::Count { given, calls } => {
                write!(f, "the host gives {given} values for {calls} calls")
            }
            CallCause::Kind { given, declared } => write!(
                f,
                "the function gives {}, and its declared return type is {}",
                given.noun(),
                declared.noun()
            ),
        }
    }
}

/// An aggregate or a call of an expression, at its place.
pub(super) enum Found<'e> {
    Aggregate(Op, &'e [Expr], bool),
    Call(&'e QualifiedName, &'e [CallArg], Kind),
}

/// An aggregate's value for each group, or `rank()`'s for each row, and its state, 0 where
/// it has a value.
pub(super) struct Aggregated {
    pub(super) values: Values,
    pub(super) states: Vec<u8>,
    /// Whether a cell that each group reads is `NaN`; empty where none is, and where the
    /// aggregate does not record it.
    pub(super) reads_nan: Vec<bool>,
}

/// An evaluator that the threads of an evaluation by ranges of rows share,
/// made by [`Eval::as_shared`] for an expression that [`Eval::arrays_only`]
/// admits.
pub(super) struct Shared<'r, 'a, A>(&'r Eval<'a, A>);

impl<'r, 'a, A> Shared<'r, 'a, A> {
    /// The evaluator, for the expression that it was made for.
    pub(super) fn eval(&self) -> &'r Eval<'a, A> {
        self.0
    }
}

// SAFETY: `Eval::as_shared()` alone makes a `Shared`, for an expression whose
// blocks read the arrays of the host's columns, `aggregates`, `groups`,
// `over_groups`, and `on_nan` (`Eval::arrays_only()`), each written before the threads
// start and read alone while they run; the evaluation of such an expression
// neither calls the host's access `A` nor borrows the caches `levels`,
// `met`, and `causes`, of which the last is read where `on_nan` is `Traces` alone,
// on one thread.
unsafe impl<A> Sync for Shared<'_, '_, A> {}

/// What an operation on numbers does where its result is `NaN` and no operand is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum OnNan {
    /// It gives `NaN`.
    Computes,
    /// It is an error of its cause ([`Rows::refuses_nan`]).
    Refuses,
    /// Its cause is the state of its cell, over the values that the evaluation holds.
    Traces,
    /// It gives `NaN`, and a comparison with a `NaN` is the state of its cause.
    Compares,
}

/// The columns of a table, and the results of the aggregates over them.
pub(super) struct Eval<'a, A> {
    columns: Vec<Column<'a, A>>,
    pub(super) rows: usize,
    /// The groups of the rows, if they are in groups.
    pub(super) groups: Option<Arc<Groups>>,
    /// Each aggregate's value for each group, or for the table.
    pub(super) aggregates: Vec<Aggregated>,
    /// The rows of a block are groups, whose cells are the aggregates'.
    pub(super) over_groups: Flag<bool>,
    /// What an operation does that gives `NaN` of operands that are not.
    pub(super) on_nan: Flag<OnNan>,
    /// Whether a block of a comparison over several operations held a missing cell, after
    /// which each block is evaluated once, with the tests of `NaN` at each operation: a
    /// missing cell can hide a `NaN` of another operation.
    meets_missing: AtomicBool,
    /// Whether a comparison met a `NaN`, whose places a second evaluation finds.
    pub(super) compares_nan: AtomicBool,
    /// The number of cells in which the last comparison that met a `NaN` met one, and the
    /// row of the first, for an evaluation on one thread.
    pub(super) last_met: (AtomicUsize, AtomicUsize),
    /// By the place of an aggregate or a call, the cause of a `NaN` in its operands, for
    /// each group, as a state ([`super::nan_causes`]).
    pub(super) causes: RefCell<HashMap<usize, Arc<Vec<u8>>>>,
    /// The threads that the aggregates of a column may run on.
    threads: usize,
    /// By the address of a comparison with literals, what it is for each level
    /// of the factor compared.
    levels: RefCell<HashMap<usize, LevelAnswers>>,
    /// By the address of a comparison with literals, what it is for strings
    /// that it met, at a place that their key gives.
    met: RefCell<HashMap<usize, Vec<(usize, u8)>>>,
    /// The number that a function of a string gives for each level of a factor, with its
    /// state, by the place of the call.
    numbers_of_levels: RefCell<HashMap<usize, Vec<(f64, u8)>>>,
    /// What a function of a string gives for each level of a factor, by the place of
    /// the call.
    changed: RefCell<HashMap<usize, Arc<ChangedLevels>>>,
}

/// The values of an aggregate as its rows are read.
struct Acc {
    op: Op,
    skip: bool,
    least: bool,
    /// The cells with a value, of each group.
    count: Vec<u64>,
    sums: Vec<PairSum>,
    extremes: Vec<f64>,
    states: Vec<u8>,
    /// A group with a `NaN` other than R's missing double.
    nan: Vec<bool>,
    /// The value of each row, for a gathered aggregate: `NaN` where it has
    /// none.
    by_row: Vec<f64>,
}

impl Acc {
    /// A missing cell of group `k`, which `skip` leaves out, or an error.
    fn note(&mut self, k: usize, s: u8) {
        if s > MISSING || !self.skip {
            self.states[k] = self.states[k].max(s);
        }
    }

    /// A value of group `k`, of the row `r` for a gathered aggregate.
    fn push(&mut self, k: usize, x: f64, r: Option<usize>) {
        self.count[k] += 1;
        match self.op {
            Op::Sum | Op::Mean => self.sums[k].add(x),
            Op::Count => {}
            Op::Min | Op::Max => self.extremes[k] = extreme(self.least, self.extremes[k], x),
            _ => {
                if let Some(r) = r {
                    self.by_row[r] = x;
                }
            }
        }
    }
}

/// The answer of a comparison with literals for each level of a factor: 1, or 0.
struct LevelAnswers {
    of: Vec<u8>,
    /// The place from 0 of the one level that has another answer than every other.
    apart: Option<u32>,
}

impl LevelAnswers {
    fn new(of: Vec<u8>) -> LevelAnswers {
        let trues = of.iter().filter(|&&x| x == 1).count();
        let apart = match trues {
            1 => Some(1),
            _ if trues + 1 == of.len() => Some(0),
            _ => None,
        };
        let apart = apart.and_then(|x| of.iter().position(|&y| y == x));
        LevelAnswers {
            of,
            apart: apart.and_then(|k| u32::try_from(k).ok()),
        }
    }

    /// The answer of each of `codes`, from 1, and [`NA`] for a code without a level. A
    /// level apart is compared with the codes, which reads no answer by its place.
    fn of_codes(&self, codes: &[i32]) -> Vec<u8> {
        // The missing code is past every level once it is read without a sign.
        let place = |c: i32| (c as u32).wrapping_sub(1);
        let Some(apart) = self.apart else {
            let of = |&c: &i32| self.of.get(place(c) as usize).copied().unwrap_or(NA);
            return codes.iter().map(of).collect();
        };
        let (own, count) = (self.of[apart as usize], self.of.len() as u32);
        let of = |&c: &i32| match place(c) {
            k if k >= count => NA,
            k => own ^ u8::from(k != apart),
        };
        codes.iter().map(of).collect()
    }
}

/// `(answers) -> (trues, last)`: how many of the answers of a condition are true, and the
/// largest of them, which is above 1 where a row has no answer.
fn trues_and_last(answers: &[u8]) -> (u64, u8) {
    // A part of at most 255 answers, whose count is within a byte, so that the sums
    // compile to vectors of bytes.
    answers.chunks(255).fold((0, 0), |(trues, last), part| {
        let (n, most) = part.iter().fold((0u8, 0u8), |(n, most), &x| {
            (n + u8::from(x == 1), most.max(x))
        });
        (trues + u64::from(n), last.max(most))
    })
}

/// The strings that a comparison with literals keeps the result of.
const MET: usize = 4096;

impl<'a, A: Access<'a>> Eval<'a, A> {
    /// The columns that `of` reads, over `rows` rows, whose handles `cells`
    /// gives by name: [`Held::cells`] for a table read whole, and the host's
    /// member otherwise.
    pub(super) fn new(
        of: &Rows,
        cells: &dyn Fn(&str) -> A,
        rows: usize,
        groups: Option<Arc<Groups>>,
        threads: usize,
    ) -> Result<Self, RowsNotEvaluated> {
        Self::with_functions(
            of,
            cells,
            rows,
            groups,
            threads,
            &calc::NoFunctions,
            None,
            None,
            false,
            &mut |_, _, _| {},
        )
    }

    /// [`Eval::new`], whose expressions call typed functions through
    /// `functions`, and take the sums and means of a column that `batch`
    /// holds from it and the minimum and the maximum of a column that
    /// `extremes` holds from it, giving `done` the place `at` of each aggregate and call
    /// among the rule's, the time it started, and whether it gave a
    /// value, as each ends. Where `of_no_rows`, each group is a cell without rows, in which
    /// a mean, a spread, and a correlation are missing, also for an aggregate that reads one.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn with_functions(
        of: &Rows,
        cells: &dyn Fn(&str) -> A,
        rows: usize,
        groups: Option<Arc<Groups>>,
        threads: usize,
        functions: &dyn Functions,
        batch: Option<&SumBatch<'a>>,
        extremes: Option<&ExtremeBatch<'a>>,
        of_no_rows: bool,
        done: &mut dyn FnMut(usize, std::time::Instant, bool),
    ) -> Result<Self, RowsNotEvaluated> {
        let columns = of
            .cells
            .iter()
            .map(|c| Self::column(c, cells(&c.name)))
            .collect();
        let mut eval = Eval {
            columns,
            rows,
            groups,
            aggregates: Vec::with_capacity(of.aggregates),
            over_groups: Flag::new(false),
            on_nan: Flag::new(match of.refuses_nan {
                true => OnNan::Refuses,
                false => OnNan::Computes,
            }),
            meets_missing: AtomicBool::new(false),
            compares_nan: AtomicBool::new(false),
            last_met: Default::default(),
            causes: RefCell::default(),
            threads,
            levels: RefCell::default(),
            met: RefCell::default(),
            numbers_of_levels: RefCell::default(),
            changed: RefCell::default(),
        };
        for (at, f) in aggregates_of(of) {
            let started = std::time::Instant::now();
            // Whether no rows leave it without an answer.
            let has_no_answer = matches!(
                f,
                Found::Aggregate(
                    Op::Mean | Op::Median | Op::Quantile | Op::Sd | Op::Variance | Op::Cor,
                    ..,
                )
            );
            let v = match f {
                Found::Aggregate(op, operands, skip) => {
                    let batched = match (op, operands) {
                        (Op::Sum | Op::Mean, [Expr::Cell(k)]) => match batch {
                            Some(b) => b.take(&of.cells[*k].name, skip)?,
                            None => None,
                        },
                        (Op::Min | Op::Max, [Expr::Cell(k)]) => match extremes {
                            Some(b) => b.take(&of.cells[*k].name, skip, op)?,
                            None => None,
                        },
                        _ => None,
                    };
                    match batched {
                        Some((part, x)) => eval.finish_column(op, &part, x),
                        None => eval.aggregate(op, operands, skip),
                    }
                }
                Found::Call(function, args, kind) => {
                    eval.call(function, args, kind, &of.cells, functions)
                }
            };
            done(at, started, v.is_ok());
            let mut v = v?;
            if of_no_rows && has_no_answer {
                v.states.fill(MISSING);
            }
            eval.aggregates.push(v);
        }
        Ok(eval)
    }

    /// The aggregates of `of` outside `is.na()` that keep their missing cells
    /// and whose value is missing over the table, each with the columns that
    /// it reads: the facts of the message `rule_aggregate_na`. An aggregate
    /// inside `is.na()` is one whose missing value the rule tests.
    pub(super) fn na_aggregates(&self, of: &Rows) -> Vec<AggregateNa> {
        let mut found: Vec<(usize, &[Expr])> = Vec::new();
        kept_missing(&of.invariant, &mut found);
        if let Some(w) = &of.when {
            kept_missing(w, &mut found);
        }
        // The value of one that the expression holds in several places is one value.
        let mut seen = std::collections::HashSet::new();
        found.retain(|(at, _)| seen.insert(*at));
        found
            .into_iter()
            .filter(|(at, _)| {
                self.aggregates
                    .get(*at)
                    .is_some_and(|a| a.states.contains(&MISSING))
            })
            .filter_map(|(at, operands)| {
                let (_, expr) = of.kept_missing.iter().find(|(k, _)| *k == at)?;
                let mut cells = Vec::new();
                operands.iter().for_each(|e| cells_of(e, &mut cells));
                Some(AggregateNa {
                    expr: expr.clone(),
                    columns: cells
                        .into_iter()
                        .map(|k| of.cells[k].name.to_string())
                        .collect(),
                })
            })
            .collect()
    }

    /// The value of a call of `function` over all rows, or for each group:
    /// the cells of each argument of `vec(T)` in the rows of the group, and
    /// the constants and defaults of the others.
    fn call(
        &self,
        function: &QualifiedName,
        args: &[CallArg],
        kind: Kind,
        cells: &[Cell],
        functions: &dyn Functions,
    ) -> Result<Aggregated, RowsNotEvaluated> {
        // The cells of each argument that is not one column, of every row,
        // with the zone of its date-times.
        let mut data: Vec<Option<(Data, Option<&str>)>> = Vec::with_capacity(args.len());
        for a in args {
            data.push(match &a.value {
                ArgValue::Cells {
                    expr: Expr::Cell(_),
                    ..
                } => None,
                ArgValue::Cells { expr, kind, zone } => {
                    let mut out = calc::empty(*kind, self.rows)
                        .map_err(|refused| RowsNotEvaluated::Memory(Box::new(refused)))?;
                    let mut error = None;
                    for lo in (0..self.rows).step_by(BLOCK) {
                        let hi = (lo + BLOCK).min(self.rows);
                        let b = self.block(expr, lo, hi)?;
                        calc::append(&mut out, &b, lo, hi - lo, &mut error);
                    }
                    if let Some(e) = error {
                        return Err(RowsNotEvaluated::Row(e));
                    }
                    Some((out, zone.as_deref()))
                }
                _ => None,
            });
        }
        let by_group = self.groups.as_deref().map(Groups::rows).transpose()?;
        let all = self.every_row(by_group.is_none())?;
        let g = self.group_count();
        let mut calls: Vec<calc::Call<'_>> = try_with_capacity(g, STATES)?;
        for k in 0..g {
            if k % 256 == 255 {
                crate::progress::tick_block();
            }
            let rows = by_group.map_or(&all[..], |x| x.of(k));
            let given: calc::Call<'_> = args
                .iter()
                .zip(&data)
                .map(|(a, d)| {
                    let arg = match (&a.value, d) {
                        (ArgValue::Cells { .. }, Some((data, zone))) => Argument::Cells {
                            data,
                            rows,
                            zone: *zone,
                        },
                        (
                            ArgValue::Cells {
                                expr: Expr::Cell(c),
                                ..
                            },
                            None,
                        ) => Argument::Column {
                            name: &cells[*c].name,
                            rows,
                        },
                        (ArgValue::Constant(c), _) => Argument::Constant(c),
                        (ArgValue::Default(d), _) => Argument::Default(d),
                        (ArgValue::Cells { .. }, None) => unreachable!("gathered above"),
                    };
                    (&*a.name, arg)
                })
                .collect();
            calls.push(given);
        }
        let got = functions
            .call(function, &calls)
            .map_err(|f| RowsNotEvaluated::Call {
                function: function.to_string(),
                group: f.at,
                cause: CallCause::Host(f.message),
            })?;
        if got.len() != g {
            return Err(RowsNotEvaluated::Call {
                function: function.to_string(),
                group: 0,
                cause: CallCause::Count {
                    given: got.len(),
                    calls: g,
                },
            });
        }
        let mut values = CallValues::new(kind, g)?;
        for (k, v) in got.into_iter().enumerate() {
            values.set(k, v).map_err(|cause| RowsNotEvaluated::Call {
                function: function.to_string(),
                group: k,
                cause,
            })?;
        }
        Ok(values.into_aggregated())
    }

    /// Every row of the table, in order, where `asked`; none otherwise.
    fn every_row(&self, asked: bool) -> Result<Vec<u32>, MemoryRefusal> {
        try_collect(0..if asked { self.rows as u32 } else { 0 }, STATES)
    }

    /// The number of groups: 1 for rows without groups.
    pub(super) fn group_count(&self) -> usize {
        self.groups.as_ref().map_or(1, |g| g.count)
    }

    /// Evaluates blocks whose rows are groups, or rows of the table.
    pub(super) fn set_over_groups(&self, on: bool) {
        self.over_groups.set(on);
    }

    /// The text of the row `r` of the column `k` of strings, `None` where it
    /// is missing, borrowed from the host where the host holds it in UTF-8.
    pub(super) fn text_at(&self, k: usize, r: usize) -> Option<Cow<'a, str>> {
        let Column::Character(a) = &self.columns[k] else {
            return None;
        };
        let mut out = None;
        a.each_character_in(r, r + 1, |_, t| {
            if let Ok(Some(t)) = t {
                out = Some(t);
            }
        });
        out
    }

    /// The integers of the column `k`, where the host holds them as one
    /// array, `i32::MIN` missing.
    pub(super) fn integers(&self, k: usize) -> Option<&'a [i32]> {
        match &self.columns[k] {
            Column::Integer(_, Some(x)) if x.len() >= self.rows => Some(x),
            _ => None,
        }
    }

    /// The codes of the column `k` of a factor, `i32::MIN` missing, where the
    /// host holds them as one array, with the number of its levels.
    pub(super) fn factor_codes(&self, k: usize) -> Option<(&[i32], usize)> {
        match &self.columns[k] {
            Column::Factor(f, _) => f
                .codes
                .slice()
                .filter(|x| x.len() >= self.rows)
                .map(|x| (x, f.levels.len())),
            _ => None,
        }
    }

    /// The doubles of the column `k`, where the host holds them as one array,
    /// R's missing double missing.
    pub(super) fn doubles(&self, k: usize) -> Option<&'a [f64]> {
        match &self.columns[k] {
            Column::Double(_, Some(x)) if x.len() >= self.rows => Some(x),
            _ => None,
        }
    }

    /// The days of the column `k` of dates, or the seconds of the column `k`
    /// of date-times, where the host holds them as one array of doubles.
    pub(super) fn instant_doubles(&self, k: usize) -> Option<&'a [f64]> {
        match &self.columns[k] {
            Column::Date(a) | Column::Datetime(a) => a.f64_slice().filter(|x| x.len() >= self.rows),
            _ => None,
        }
    }

    /// Whether the column `k` is of doubles, the one kind of column that holds
    /// a negative zero or a `NaN`.
    pub(super) fn is_double(&self, k: usize) -> bool {
        matches!(self.columns[k], Column::Double(..))
    }

    /// The host's keys of the strings of the column `k` from the row `lo`, of
    /// which equal ones have equal texts, where the host has them.
    pub(super) fn text_keys(&self, k: usize, lo: usize, out: &mut [usize]) -> bool {
        match &self.columns[k] {
            Column::Character(a) => a.text_keys(lo, out),
            _ => false,
        }
    }

    /// The host's keys of the strings of the column `k` from the row `lo`,
    /// equal exactly where the texts are, in this column and in any other
    /// (`Access::shared_text_keys()`), where the host has them.
    pub(super) fn shared_text_keys(&self, k: usize, lo: usize, out: &mut [usize]) -> bool {
        match &self.columns[k] {
            Column::Character(a) => a.shared_text_keys(lo, out),
            _ => false,
        }
    }

    /// Whether the strings of the column `k` at the rows `rows` have the
    /// host's keys shared by every column (`Access::shared_text_keys_at()`).
    pub(super) fn shared_text_keys_at(&self, k: usize, rows: &[u32]) -> bool {
        match &self.columns[k] {
            Column::Character(a) => a.shared_text_keys_at(rows),
            _ => false,
        }
    }

    /// The levels of the column `k` of a factor, in order.
    pub(super) fn levels(&self, k: usize) -> Option<&[Cow<'a, str>]> {
        match &self.columns[k] {
            Column::Factor(f, _) => Some(&f.levels),
            _ => None,
        }
    }

    /// The cell of the row `r` of the column `k`, as a diagnosis shows it.
    pub(super) fn shown_cell(&self, k: usize, r: usize) -> super::Shown {
        self.cells(k, r, r + 1)
            .scalar()
            .map_or(super::Shown::Missing, super::diagnose::shown_scalar)
    }

    fn column(c: &Cell, a: A) -> Column<'a, A> {
        if a.is_absent() {
            return Column::Absent;
        }
        match c.ty.present() {
            FieldType::Double(_) => Column::Double(a, a.f64_slice()),
            FieldType::Integer(_) => Column::Integer(a, a.i32_slice()),
            FieldType::Logical => Column::Logical(a),
            FieldType::Character(_) => Column::Character(a),
            FieldType::Date => Column::Date(a),
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => Column::Datetime(a),
            FieldType::CivilDatetime => Column::Civil(a),
            t @ (FieldType::Factor { .. } | FieldType::FactorOpen { .. }) => {
                let (levels, ordered) = t.factor_parts().unwrap_or((None, false));
                match a.factor(levels, ordered) {
                    Ok(f) => {
                        let declared = levels.filter(|_| ordered && !f.stated);
                        let order = declared.map(|declared| DeclaredOrder {
                            places: places_in(&f.levels, declared),
                            levels: declared.into(),
                        });
                        Column::Factor(f, order)
                    }
                    Err(_) => Column::Absent,
                }
            }
            _ => Column::Absent,
        }
    }

    /// What the rule is in each row of `lo..hi`: true where its `when` is
    /// false or missing.
    fn holds(&self, of: &Rows, lo: usize, hi: usize) -> Result<Vec<u8>, RowsNotEvaluated> {
        let mut out = self.results(of, lo, hi)?;
        if of.when.is_some() {
            out.iter_mut().filter(|x| **x == NA).for_each(|x| *x = 1);
        }
        Ok(out)
    }

    /// What the rule is in each row of `lo..hi`: true where its `when` is
    /// false, and missing where that is.
    fn results(&self, of: &Rows, lo: usize, hi: usize) -> Result<Vec<u8>, RowsNotEvaluated> {
        crate::progress::tick_block();
        let mut out = self.block(&of.invariant, lo, hi)?.logicals(hi - lo)?;
        if let Some(w) = &of.when {
            let when = self.block(w, lo, hi)?.logicals(hi - lo)?;
            for (x, w) in out.iter_mut().zip(when) {
                match w {
                    1 => {}
                    0 => *x = 1,
                    e => *x = e,
                }
            }
        }
        Ok(out)
    }

    /// The cells of column `k` in the rows `lo..hi`.
    pub(super) fn cells(&self, k: usize, lo: usize, hi: usize) -> Block<'_, 'a> {
        let n = hi - lo;
        match &self.columns[k] {
            Column::Absent => Block::Nothing(MISSING),
            Column::Double(_, Some(x)) if x.len() >= hi => {
                Block::Number(Numbers::Host(&x[lo..hi]), None)
            }
            Column::Double(a, _) => {
                let mut out = vec![NA_NUMBER; n];
                if a.f64_region(lo, &mut out) != Some(n) {
                    out.fill(NA_NUMBER);
                    a.each_double_in(lo, hi, |i, r| {
                        out[i - lo] = r.ok().flatten().unwrap_or(NA_NUMBER)
                    });
                }
                Block::Number(Numbers::Own(out), None)
            }
            Column::Integer(_, Some(x)) if x.len() >= hi => Block::Number(
                Numbers::Own(
                    x[lo..hi]
                        .iter()
                        .map(|&v| {
                            if v == i32::MIN {
                                NA_NUMBER
                            } else {
                                f64::from(v)
                            }
                        })
                        .collect(),
                ),
                None,
            ),
            Column::Integer(a, _) => {
                let mut out = vec![NA_NUMBER; n];
                a.each_integer_in(lo, hi, |i, r| {
                    out[i - lo] = r.ok().flatten().map_or(NA_NUMBER, |v| v as f64)
                });
                Block::Number(Numbers::Own(out), None)
            }
            Column::Logical(a) => {
                let mut out = vec![NA; n];
                a.each_logical_in(lo, hi, |i, r| {
                    out[i - lo] = r.ok().flatten().map_or(NA, u8::from)
                });
                Block::Bool(out)
            }
            Column::Character(a) => {
                let mut out: Vec<Cow<'a, str>> = Vec::with_capacity(n);
                let mut states: States = None;
                // Small enough that the compiler writes it into the host's loop of each
                // storage of texts.
                a.each_character_in(lo, hi, |i, r| {
                    out.push(match r {
                        Ok(Some(t)) => t,
                        _ => {
                            mark_missing(&mut states, n, i - lo);
                            Cow::Borrowed("")
                        }
                    })
                });
                Block::Text(out, states)
            }
            Column::Date(a) | Column::Datetime(a) | Column::Civil(a) => {
                let of = match self.columns[k] {
                    Column::Date(_) => Instant::Date,
                    Column::Civil(_) => Instant::Civil,
                    _ => Instant::DateTime,
                };
                if let Some(x) = a.i64_slice().and_then(|x| x.get(lo..hi)) {
                    return instants(x.to_vec(), of);
                }
                // Days, seconds, or whole microseconds of a civil date-time,
                // where the host holds them as one array.
                if let Some(x) = a.f64_slice().and_then(|x| x.get(lo..hi)) {
                    let out = x
                        .iter()
                        .map(|&v| match of {
                            _ if v.is_nan() => i64::MIN,
                            Instant::Date => v.round() as i64,
                            Instant::Civil => v as i64,
                            Instant::DateTime => crate::access::micros_nearest(v),
                        })
                        .collect::<Vec<i64>>();
                    return instants(out, of);
                }
                let mut out = vec![0; n];
                let put = |i: usize, r: Read<Option<i64>>| {
                    out[i - lo] = r.ok().flatten().unwrap_or(i64::MIN);
                };
                match of {
                    Instant::Date => a.each_date_in(lo, hi, put),
                    Instant::Civil => a.each_civil_datetime_in(lo, hi, put),
                    Instant::DateTime => a.each_datetime_in(lo, hi, put),
                }
                instants(out, of)
            }
            Column::Factor(f, _) => Block::Label(
                match f.codes.slice() {
                    Some(x) => Cow::Borrowed(&x[lo..hi]),
                    None => {
                        let mut out = vec![0; n];
                        f.codes.read(lo, &mut out);
                        Cow::Owned(out)
                    }
                },
                Levels::Column(&f.levels),
            ),
        }
    }

    /// The value of an aggregate for each group, or for the table, and its
    /// state. An operand that reads no cell outside an aggregate has one
    /// value for each group, which counts once.
    fn aggregate(
        &self,
        op: Op,
        operands: &[Expr],
        skip: bool,
    ) -> Result<Aggregated, RowsNotEvaluated> {
        let g = self.group_count();
        let groups = self.groups.clone();
        let group = |r: usize| groups.as_ref().map_or(0, |x| x.ids[r] as usize);
        if op == Op::N {
            let counts = match &groups {
                Some(x) => try_collect(x.sizes().map(|n| n as f64), STATES)?,
                None => vec![self.rows as f64],
            };
            return Ok(Aggregated {
                values: Values::Numbers(counts),
                states: try_zeros(g, STATES)?,
                reads_nan: Vec::new(),
            });
        }
        if matches!(
            op,
            Op::First | Op::Last | Op::NDistinct | Op::NaCount | Op::NNonmissing
        ) {
            if let (Op::NDistinct, Expr::Cell(k)) = (op, &operands[0])
                && let Some(counted) = self.distinct_texts(*k, skip)?
            {
                return Ok(counted);
            }
            return self.cell_aggregate(op, &operands[0], skip);
        }
        if op == Op::Cor {
            return self.correlation(operands, skip);
        }
        if op == Op::Rank {
            return self.ranks(&operands[0]);
        }
        if op == Op::RowNumber {
            return self.row_numbers();
        }
        // A column that the host holds as one array: a kernel over its rows.
        if matches!(op, Op::Sum | Op::Mean | Op::Min | Op::Max)
            && let [Expr::Cell(k)] = operands
            && let Some(x) = self.array(*k)
        {
            let ids = groups.as_ref().map(|g| &g.ids[..]);
            let part = if matches!(op, Op::Sum | Op::Mean) {
                let largest = groups.as_ref().map_or(self.rows, |g| g.largest());
                let mut parts =
                    parallel::sum_states(&[x], ids, g, largest, self.rows, skip, self.threads)?;
                parts.remove(0)
            } else {
                parallel::column_states(op, x, ids, g, self.rows, skip, self.threads)?
            };
            return self.finish_column(op, &part, x);
        }
        // The same column, for an aggregate of the gathered cells of each
        // group: the cells read from the array on the group's thread.
        let column = match (op, operands) {
            (Op::Quantile, [Expr::Cell(k), Expr::Lit(Scalar::Num(p))]) => Some((*k, *p)),
            (Op::Median | Op::Sd | Op::Variance, [Expr::Cell(k)]) => Some((*k, 0.0)),
            _ => None,
        };
        if let Some((k, p)) = column
            && let Some(x) = self.array(k)
        {
            return self.gathered_column(op, x, p, skip);
        }
        let gather = matches!(op, Op::Median | Op::Sd | Op::Variance | Op::Quantile);
        // The probability of `quantile()`, a literal that the compiler checks.
        let (read, p) = match (op, operands) {
            (Op::Quantile, [x, Expr::Lit(Scalar::Num(p))]) => (std::slice::from_ref(x), *p),
            _ => (operands, 0.0),
        };
        let summed = matches!(op, Op::Sum | Op::Mean);
        let least = op == Op::Min;
        let mut acc = Acc {
            op,
            skip,
            least,
            count: try_zeros(g, STATES)?,
            sums: try_vec(if summed { g } else { 0 }, PairSum::default(), STATES)?,
            extremes: try_vec(
                g,
                if least {
                    f64::INFINITY
                } else {
                    f64::NEG_INFINITY
                },
                STATES,
            )?,
            states: try_zeros(g, STATES)?,
            nan: try_zeros(g, STATES)?,
            by_row: try_vec(if gather { self.rows } else { 0 }, f64::NAN, STATES)?,
        };
        let mut times: Option<(Vec<i64>, Instant)> = None;
        for e in read {
            let once = !has_value_of_each_row(e);
            let (n_rows, at_group): (usize, bool) =
                if once { (g, true) } else { (self.rows, false) };
            self.over_groups.set(at_group);
            for lo in (0..n_rows).step_by(BLOCK) {
                crate::progress::tick_block();
                let hi = (lo + BLOCK).min(n_rows);
                let n = hi - lo;
                let b = self.block(e, lo, hi);
                let b = match b {
                    Ok(b) => b,
                    Err(m) => {
                        self.over_groups.set(false);
                        return Err(m);
                    }
                };
                let key = |i: usize| if at_group { lo + i } else { group(lo + i) };
                if op == Op::Count {
                    let x = b.logicals(n)?;
                    if groups.is_none() && !at_group {
                        let (trues, last) = trues_and_last(&x);
                        acc.count[0] += trues;
                        if last > 1 {
                            acc.note(0, last - 1);
                        }
                        continue;
                    }
                    for (i, &v) in x.iter().enumerate() {
                        match v {
                            1 => acc.push(key(i), 0.0, None),
                            0 => {}
                            v => acc.note(key(i), v - 1),
                        }
                    }
                    continue;
                }
                if let Some(of) = b.instant() {
                    let (ts, _) = match &mut times {
                        Some(t) => t,
                        None => {
                            let none = if least { i64::MAX } else { i64::MIN };
                            times.insert((try_vec(g, none, STATES)?, of))
                        }
                    };
                    for i in 0..n {
                        match b.time(i) {
                            Ok(t) => {
                                let k = key(i);
                                acc.count[k] += 1;
                                ts[k] = if least { ts[k].min(t) } else { ts[k].max(t) };
                            }
                            Err(s) => acc.note(key(i), s),
                        }
                    }
                    continue;
                }
                let (x, st) = b.numbers(n)?;
                for i in 0..n {
                    let k = key(i);
                    let s = st.as_ref().map_or(0, |s| s[i]);
                    let v = match x {
                        Operand::Many(xs) => xs[i],
                        Operand::One(v) => v,
                    };
                    if s != 0 || is_na_real(v) {
                        acc.note(k, s.max(MISSING));
                    } else if v.is_nan() {
                        acc.nan[k] = true;
                    } else {
                        acc.push(k, v, (!at_group).then_some(lo + i));
                    }
                }
            }
            self.over_groups.set(false);
        }
        let Acc {
            count,
            sums,
            extremes,
            mut states,
            nan,
            by_row,
            ..
        } = acc;
        let missing_where_none = |values: &mut Vec<f64>, states: &mut Vec<u8>| {
            for k in 0..g {
                if count[k] == 0 && states[k] == 0 && !nan[k] {
                    states[k] = MISSING;
                    values[k] = NA_NUMBER;
                }
            }
        };
        if let Some((mut ts, of)) = times {
            for k in 0..g {
                if count[k] == 0 && states[k] == 0 {
                    states[k] = MISSING;
                }
                if states[k] != 0 {
                    ts[k] = i64::MIN;
                }
            }
            return Ok(Aggregated {
                values: Values::Times(ts, of),
                states,
                reads_nan: Vec::new(),
            });
        }
        let mut values: Vec<f64> = match op {
            Op::Count => try_collect(count.iter().map(|&c| c as f64), STATES)?,
            Op::Min | Op::Max => {
                let mut v = extremes;
                missing_where_none(&mut v, &mut states);
                v
            }
            Op::Sum | Op::Mean => {
                let mut v: Vec<f64> = try_zeros(g, STATES)?;
                // The groups whose bound does not decide the rounding, each
                // with its exact sum.
                let mut exact: Vec<u32> = try_vec(g, u32::MAX, STATES)?;
                let mut again: Vec<ExactSum> = Vec::new();
                let mut beyond = Vec::new();
                for k in 0..g {
                    match sums[k].value() {
                        Some(x) => v[k] = x,
                        None if states[k] == 0 => {
                            exact[k] = again.len() as u32;
                            try_push(&mut again, ExactSum::default(), STATES)?;
                        }
                        None => {}
                    }
                }
                if !again.is_empty() {
                    self.each_number(&operands[0], |k, x| {
                        if exact[k] != u32::MAX {
                            again[exact[k] as usize].add(x);
                        }
                    })?;
                    for k in 0..g {
                        if exact[k] != u32::MAX {
                            let sum = &again[exact[k] as usize];
                            v[k] = sum.value();
                            if op == Op::Mean && v[k].is_infinite() {
                                try_push(&mut beyond, (k, sum.mean(count[k])), STATES)?;
                            }
                        }
                    }
                }
                if op == Op::Mean {
                    for k in 0..g {
                        v[k] /= count[k] as f64;
                    }
                    for (k, mean) in beyond {
                        v[k] = mean;
                    }
                }
                v
            }
            _ => {
                // The median, the standard deviation, the variance, and the
                // quantile: the rows of each group, gathered in order.
                let by_group = groups.as_deref().map(Groups::rows).transpose()?;
                let whole = by_group.is_none();
                let all = self.every_row(whole)?;
                // Each range of groups on a thread of its own, with a buffer
                // of its own; each group's value is that of one thread.
                let threads = if whole {
                    1
                } else {
                    parallel::threads_for(self.rows, self.threads).min(g)
                };
                let (states_in, nan_in) = (&states, &nan);
                let parts = parallel::over_ranges(g, threads, |lo, hi, _| {
                    let mut cells: Vec<f64> = Vec::new();
                    let mut out = try_with_capacity(hi - lo, STATES)?;
                    for k in lo..hi {
                        if states_in[k] != 0 || nan_in[k] {
                            out.push(0.0);
                            continue;
                        }
                        let rows = by_group.map_or(&all[..], |x| x.of(k));
                        cells.clear();
                        try_grow(&mut cells, rows.len(), STATES)?;
                        cells.extend(
                            rows.iter()
                                .map(|&r| by_row[r as usize])
                                .filter(|x| !x.is_nan()),
                        );
                        out.push(gathered_of(op, p, &mut cells));
                    }
                    Ok(out)
                });
                parallel::joined(parts, g)?
            }
        };
        // A group with a missing cell is missing, and one without, with a
        // `NaN` or of too few numbers, is `NaN`.
        for k in 0..g {
            if states[k] != 0 {
                values[k] = NA_NUMBER;
            } else if nan[k] || values[k].is_nan() {
                values[k] = f64::NAN;
            }
        }
        Ok(Aggregated {
            values: Values::Numbers(values),
            states,
            reads_nan: nan,
        })
    }

    /// `n_distinct()` of the column `k` of each group or of the table, as
    /// [`Self::cell_aggregate()`] counts it. Where the host has a key of each cell, and
    /// the keys repeat, the text of a key is read and hashed once. `None` for a column of
    /// another kind than text, and for one with a cell that has no reading.
    fn distinct_texts(&self, k: usize, skip: bool) -> Result<Option<Aggregated>, RowsNotEvaluated> {
        let Column::Character(cells) = &self.columns[k] else {
            return Ok(None);
        };
        let g = self.group_count();
        let mut counts: Vec<u64> = try_zeros(g, STATES)?;
        let mut missing: Vec<bool> = try_zeros(g, STATES)?;
        // The place of each key and of each text among the distinct texts, and the
        // pairs of a group and a place.
        let mut of_key: hashbrown::HashMap<usize, u32> = hashbrown::HashMap::new();
        let mut of_text: hashbrown::HashMap<Cow<'a, str>, u32> = hashbrown::HashMap::new();
        let mut seen: HashSet<(u32, u32)> = HashSet::new();
        let mut keys = vec![0usize; BLOCK];
        let mut is_keyed = self.rows > 0 && cells.text_keys(0, &mut keys[..1]);
        // The place of the text of each cell of a block.
        let mut places: Vec<u32> = Vec::with_capacity(BLOCK);
        self.over_groups.set(false);
        for lo in (0..self.rows).step_by(BLOCK) {
            crate::progress::tick_block();
            let hi = (lo + BLOCK).min(self.rows);
            let (n, texts) = (hi - lo, of_text.len());
            of_text
                .try_reserve(n)
                .map_err(|_| no_room::<(Cow<'_, str>, u32)>(texts, n))?;
            let mut place = |text: Cow<'a, str>| {
                let next = of_text.len() as u32;
                *of_text.entry(text).or_insert(next)
            };
            let mut is_read = true;
            places.clear();
            // Where most cells have a key of their own, the keys save no text.
            is_keyed &= lo < 8 * BLOCK || of_key.len() < lo / 2;
            if is_keyed {
                let keys = &mut keys[..n];
                if !cells.text_keys(lo, keys) {
                    return Ok(None);
                }
                of_key
                    .try_reserve(n)
                    .map_err(|_| no_room::<(usize, u32)>(of_key.len(), n))?;
                let mut read = |i: usize| {
                    self.text_at(k, lo + i).map_or_else(
                        || {
                            is_read = false;
                            u32::MAX
                        },
                        &mut place,
                    )
                };
                for (i, &key) in keys.iter().enumerate() {
                    places.push(match key {
                        0 => u32::MAX,
                        _ => *of_key.entry(key).or_insert_with(|| read(i)),
                    });
                }
            } else {
                cells.each_character_in(lo, hi, |_, text| {
                    places.push(match text {
                        Ok(text) => text.map_or(u32::MAX, &mut place),
                        Err(_) => {
                            is_read = false;
                            u32::MAX
                        }
                    });
                });
            }
            if !is_read {
                return Ok(None);
            }
            match &self.groups {
                None => missing[0] |= places.contains(&u32::MAX),
                Some(groups) => {
                    seen.try_reserve(n)
                        .map_err(|_| no_room::<(u32, u32)>(seen.len(), n))?;
                    for (&group, &place) in groups.ids[lo..hi].iter().zip(&places) {
                        if place == u32::MAX {
                            missing[group as usize] = true;
                        } else if seen.insert((group, place)) {
                            counts[group as usize] += 1;
                        }
                    }
                }
            }
        }
        if self.groups.is_none() {
            counts[0] = of_text.len() as u64;
        }
        let counts = counts.iter().zip(&missing);
        let values = counts.map(|(&n, &missing)| (n + u64::from(missing && !skip)) as f64);
        Ok(Some(Aggregated {
            values: Values::Numbers(try_collect(values, STATES)?),
            states: try_zeros(g, STATES)?,
            reads_nan: Vec::new(),
        }))
    }

    /// `first()`, `last()`, `n_distinct()`, and `na_count()` of the cells of
    /// `e`, read in the order of the rows, of each group or of the table.
    /// Without `skip`, the first or the last cell decides `first()` or
    /// `last()`, missing or not, and the missing cells count as one distinct
    /// value; with it, they are left out. `NaN` is a value, and one distinct value.
    /// A cell that is an error makes its group's value that error.
    fn cell_aggregate(&self, op: Op, e: &Expr, skip: bool) -> Result<Aggregated, RowsNotEvaluated> {
        let g = self.group_count();
        let groups = self.groups.clone();
        let group = |r: usize| groups.as_ref().map_or(0, |x| x.ids[r] as usize);
        let mut states: Vec<u8> = try_zeros(g, STATES)?;
        // Of each group: whether a cell decided `first()` or `last()`; whether
        // that cell, or for `n_distinct()` any cell, is missing; and the count
        // of `na_count()` or `n_distinct()`.
        let mut decided: Vec<bool> = try_zeros(g, STATES)?;
        let mut missing: Vec<bool> = try_zeros(g, STATES)?;
        let mut counts: Vec<u64> = try_zeros(g, STATES)?;
        // The values of `first()` or `last()`, of the kind of the first block
        // with a value.
        let mut values: Option<Values> = None;
        // The pairs of a group and a value's key that `n_distinct()` met, and
        // the key of each text.
        let mut seen: HashSet<(u32, u64)> = HashSet::new();
        let mut texts: hashbrown::HashMap<String, u64> = hashbrown::HashMap::new();
        self.over_groups.set(false);
        for lo in (0..self.rows).step_by(BLOCK) {
            crate::progress::tick_block();
            let hi = (lo + BLOCK).min(self.rows);
            let b = self.block(e, lo, hi)?;
            if op == Op::NDistinct {
                // Room for each cell of the block, so that no entry grows a map.
                let (set, map) = (seen.len(), texts.len());
                seen.try_reserve(hi - lo)
                    .map_err(|_| no_room::<(u32, u64)>(set, hi - lo))?;
                if b.is_text() {
                    texts
                        .try_reserve(hi - lo)
                        .map_err(|_| no_room::<(String, u64)>(map, hi - lo))?;
                }
            }
            for i in 0..hi - lo {
                let k = group(lo + i);
                let s = calc::cell_state(&b, i);
                if s > MISSING {
                    states[k] = states[k].max(s);
                    continue;
                }
                match op {
                    Op::NaCount => counts[k] += u64::from(s == MISSING && !skip),
                    Op::NNonmissing => counts[k] += u64::from(s != MISSING),
                    Op::NDistinct if s == MISSING => {
                        missing[k] = true;
                    }
                    Op::NDistinct => {
                        if seen.insert((k as u32, distinct_key(&b, i, &mut texts)?)) {
                            counts[k] += 1;
                        }
                    }
                    _ => {
                        let first = op == Op::First;
                        if (first && decided[k]) || (s == MISSING && skip) {
                            continue;
                        }
                        decided[k] = true;
                        missing[k] = s == MISSING;
                        if s == 0 {
                            let v = match &mut values {
                                Some(v) => v,
                                None => values.insert(values_like(&b, g)?.ok_or(
                                    RowsNotEvaluated::Internal(OperandFault::ExtremeKind),
                                )?),
                            };
                            put_cell(v, k, &b, i)?;
                        }
                    }
                }
            }
        }
        let values = match op {
            Op::NaCount | Op::NNonmissing => {
                Values::Numbers(try_collect(counts.iter().map(|&c| c as f64), STATES)?)
            }
            Op::NDistinct => Values::Numbers(try_collect(
                (0..g).map(|k| (counts[k] + u64::from(missing[k] && !skip)) as f64),
                STATES,
            )?),
            _ => {
                for k in 0..g {
                    if states[k] == 0 && (!decided[k] || missing[k]) {
                        states[k] = MISSING;
                    }
                }
                match values {
                    Some(values) => values,
                    None => Values::Numbers(try_vec(g, NA_NUMBER, STATES)?),
                }
            }
        };
        Ok(Aggregated {
            values,
            states,
            reads_nan: Vec::new(),
        })
    }

    /// The cells of `e` in the rows `lo..hi`.
    pub(super) fn block<'e>(
        &'e self,
        e: &'e Expr,
        lo: usize,
        hi: usize,
    ) -> Result<Block<'e, 'a>, RowsNotEvaluated> {
        let n = hi - lo;
        match e {
            Expr::Lit(Scalar::Null) => Ok(Block::Nothing(MISSING)),
            Expr::Lit(s) => Ok(Block::One(s.clone())),
            Expr::Cell(k) => Ok(self.cells(*k, lo, hi)),
            Expr::Aggregate {
                op: Op::Rank | Op::RowNumber,
                at,
                ..
            } => {
                if self.on_nan.get() == OnNan::Traces {
                    return self.traced(e, *at, lo, hi);
                }
                let of = &self.aggregates[*at];
                let states = &of.states[lo..hi];
                let states = states.iter().any(|&s| s != 0).then(|| states.to_vec());
                Ok(values_of(of, lo..hi, states))
            }
            Expr::Aggregate { at, .. } | Expr::Call { at, .. } => {
                if self.on_nan.get() == OnNan::Traces {
                    return self.traced(e, *at, lo, hi);
                }
                Ok(self.aggregate_block(&self.aggregates[*at], lo, hi))
            }
            Expr::And(parts) | Expr::Or(parts) => {
                let decides = u8::from(matches!(e, Expr::Or(_)));
                let mut out = vec![1 - decides; n];
                for p in parts {
                    let x = self.block(p, lo, hi)?.logicals(n)?;
                    for (o, x) in out.iter_mut().zip(x) {
                        *o = if *o == decides || x == decides {
                            decides
                        } else {
                            (*o).max(x)
                        };
                    }
                }
                Ok(Block::Bool(out))
            }
            Expr::IsNa(inner) => Ok(Block::Bool(match self.tested(inner, lo, hi)? {
                Block::Bool(x) => x
                    .into_iter()
                    .map(|v| if v > NA { v } else { u8::from(v == NA) })
                    .collect(),
                Block::Label(codes, levels) => codes
                    .iter()
                    .map(|&c| u8::from(label(&levels, c).is_none()))
                    .collect(),
                b => {
                    let mut out = match &b {
                        Block::Number(x, _) => x
                            .all()
                            .iter()
                            .map(|&x| u8::from(is_na_real(x)))
                            .collect::<Vec<u8>>(),
                        Block::One(Scalar::Num(x)) => vec![u8::from(is_na_real(*x)); n],
                        Block::Nothing(MISSING) => vec![1; n],
                        _ => vec![0; n],
                    };
                    let states = match b {
                        Block::Number(_, s)
                        | Block::Time(_, s, _)
                        | Block::Text(_, s)
                        | Block::Written(_, s) => s,
                        Block::Nothing(s) if s > MISSING => Some(vec![s; n]),
                        _ => None,
                    };
                    for (o, s) in out.iter_mut().zip(states.into_iter().flatten()) {
                        match s {
                            0 => {}
                            MISSING => *o = 1,
                            s => *o = logical_of_state(s),
                        }
                    }
                    out
                }
            })),
            // A missing number is a `NaN` too, by its payload or its state.
            Expr::IsNan(inner) => Ok(Block::Bool(match self.tested(inner, lo, hi)? {
                Block::Number(x, states) => {
                    let nan = |x: f64| u8::from(x.is_nan() && !is_na_real(x));
                    let mut out: Vec<u8> = x.all().iter().map(|&x| nan(x)).collect();
                    for (o, s) in out.iter_mut().zip(states.into_iter().flatten()) {
                        match s {
                            0 => {}
                            MISSING => *o = 0,
                            s => *o = logical_of_state(s),
                        }
                    }
                    out
                }
                Block::One(Scalar::Num(x)) => vec![u8::from(x.is_nan()); n],
                Block::Nothing(s) if s > MISSING => vec![logical_of_state(s); n],
                _ => vec![0; n],
            })),
            Expr::If(parts) => {
                // `x ?? 0` computes `x` once. Where a `NaN` is refused or traced, `is.na()`
                // reads other cells than `x` gives ([`Eval::tested`]).
                let is_one_pass = !matches!(self.on_nan.get(), OnNan::Refuses | OnNan::Traces);
                if is_one_pass
                    && let Some((x, other @ (Expr::Lit(_) | Expr::Aggregate { .. }))) =
                        e.as_or_else()
                    && let Block::One(other) = self.block(other, lo, hi)?
                    && matches!(other, Scalar::Bool(_) | Scalar::Num(_))
                    && let Some(filled) = self.block(x, lo, hi)?.filled(&other)
                {
                    return Ok(filled);
                }
                self.choice(parts, lo, hi)
            }
            Expr::Op(op, args) => {
                let marks_nan = matches!(self.on_nan.get(), OnNan::Refuses | OnNan::Traces);
                self.operation(e, *op, args, (lo, hi), marks_nan)
            }
            _ => Err(RowsNotEvaluated::Internal(OperandFault::WholeField)),
        }
    }

    /// The numbers of `e` over the rows `lo..hi`, as [`Eval::block`] gives
    /// them: an addition, a subtraction, a product, a quotient, or a power of
    /// two operands of numbers is computed into `out`, without a block of its
    /// own, and gives its states; any other expression gives its block. It serves a
    /// computed column, whose operations give `NaN` ([`OnNan::Computes`]).
    pub(super) fn numbers_into<'e>(
        &'e self,
        e: &'e Expr,
        lo: usize,
        hi: usize,
        out: &mut [f64],
    ) -> Result<Placed<'e, 'a>, RowsNotEvaluated> {
        let n = hi - lo;
        let (op, [x, y]) = match e {
            Expr::Op(op @ (Op::Add | Op::Sub | Op::Mul | Op::Div | Op::Pow), args) => {
                match &args[..] {
                    [x, y] => (*op, [x, y]),
                    _ => return self.block(e, lo, hi).map(Placed::Block),
                }
            }
            _ => return self.block(e, lo, hi).map(Placed::Block),
        };
        let (a, b) = (self.block(x, lo, hi)?, self.block(y, lo, hi)?);
        let ((x, s), (y, t)) = (a.numbers(n)?, b.numbers(n)?);
        if op == Op::Pow {
            let (states, found) = power_into((x, s), (y, t), out, false);
            return Ok(Placed::Written(states, found));
        }
        let states = merge(s, t);
        let found = match op {
            Op::Add => x.write_with(y, out, |a, b| a + b),
            Op::Sub => x.write_with(y, out, |a, b| a - b),
            Op::Mul => x.write_with(y, out, |a, b| a * b),
            _ => x.write_with(y, out, |a, b| a / b),
        };
        Ok(Placed::Written(states, found))
    }

    /// The evaluator, shared by the threads of an evaluation of `e` by ranges
    /// of rows, where [`Eval::arrays_only`] admits `e`; `None` otherwise.
    pub(super) fn as_shared(&self, e: &Expr) -> Option<Shared<'_, 'a, A>> {
        self.arrays_only(e).then_some(Shared(self))
    }

    /// Whether the blocks of `e` read only numbers: literals, the columns that
    /// the host holds as arrays of the table's rows, and the values of
    /// aggregates and calls, through the operations of numbers whose blocks
    /// read nothing else. Such an evaluation reads the arrays, `aggregates`,
    /// `groups`, and `over_groups`, and neither the host's access nor the
    /// caches of comparisons (`levels`, `met`).
    fn arrays_only(&self, e: &Expr) -> bool {
        match e {
            Expr::Lit(Scalar::Num(_)) => true,
            Expr::Cell(k) => self.array(*k).is_some(),
            Expr::Aggregate { .. } | Expr::Call { .. } => true,
            Expr::Op(op, args) => {
                matches!(
                    op,
                    Op::Add
                        | Op::Sub
                        | Op::Mul
                        | Op::Div
                        | Op::FloorMod
                        | Op::FloorDiv
                        | Op::IntegerMod
                        | Op::IntegerDiv
                        | Op::Min
                        | Op::Max
                        | Op::Pow
                        | Op::Floor
                        | Op::Ceiling
                        | Op::Round
                        | Op::Abs
                        | Op::Sqrt
                        | Op::Log
                        | Op::Log10
                        | Op::Log2
                        | Op::Log1p
                        | Op::Sign
                        | Op::Trunc
                        | Op::NanToMissing
                        | Op::Exp
                        | Op::AsInteger
                ) && args.iter().all(|a| self.arrays_only(a))
            }
            _ => false,
        }
    }

    /// The numbers of the column `c`, whose handle is `a`, where the host
    /// holds them as one array of `rows` rows, as [`Eval::array`] gives them.
    pub(super) fn array_of(c: &Cell, a: A, rows: usize) -> Option<Cells<'a>> {
        match Self::column(c, a) {
            Column::Double(_, Some(x)) if x.len() >= rows => Some(Cells::Doubles(x)),
            Column::Integer(_, Some(x)) if x.len() >= rows => Some(Cells::Integers(x)),
            _ => None,
        }
    }

    /// The numbers of the column `k`, where the host holds them as one array of
    /// the table's rows.
    pub(super) fn array(&self, k: usize) -> Option<Cells<'a>> {
        match &self.columns[k] {
            Column::Double(_, Some(x)) if x.len() >= self.rows => Some(Cells::Doubles(x)),
            Column::Integer(_, Some(x)) if x.len() >= self.rows => Some(Cells::Integers(x)),
            _ => None,
        }
    }

    /// The median, the quantile at `p`, the standard deviation, or the
    /// variance of each group of the column `x`, which the host holds as one
    /// array: the groups in ranges of equal count, on up to `threads_for()`
    /// threads and at most one for each group, each range reading the cells
    /// of each of its groups into a buffer of its own. A group with a missing
    /// cell is missing, unless `skip` leaves it out, and one without, with a `NaN`, is
    /// `NaN`.
    fn gathered_column(
        &self,
        op: Op,
        x: Cells<'a>,
        p: f64,
        skip: bool,
    ) -> Result<Aggregated, RowsNotEvaluated> {
        let has_nan = AtomicBool::new(false);
        let parts: Vec<(f64, u8, bool)> = match self.groups.as_deref() {
            None => {
                let mut cells = Vec::new();
                let made = gathered_value(op, p, skip, x, 0..self.rows, &mut cells)?;
                has_nan.store(made.2, Ordering::Relaxed);
                vec![made]
            }
            Some(groups) => {
                let g = groups.count;
                // The rows of each group, ordered before the threads read them.
                let by_group = groups.rows()?;
                let threads = parallel::threads_for(self.rows, self.threads).min(g);
                let ranges = parallel::over_ranges(g, threads, |lo, hi, cancel| {
                    let mut cells: Vec<f64> = Vec::new();
                    let mut out = try_with_capacity(hi - lo, STATES)?;
                    let mut read = 0usize;
                    for k in lo..hi {
                        let rows = by_group.of(k);
                        read += rows.len();
                        if read >= BLOCK {
                            if cancel.load(Ordering::Relaxed) {
                                break;
                            }
                            crate::progress::tick_block();
                            read = 0;
                        }
                        let rows = rows.iter().map(|&r| r as usize);
                        let made = gathered_value(op, p, skip, x, rows, &mut cells)?;
                        if made.2 {
                            has_nan.store(true, Ordering::Relaxed);
                        }
                        out.push(made);
                    }
                    Ok(out)
                });
                parallel::joined(ranges, g)?
            }
        };
        Ok(Aggregated {
            values: Values::Numbers(try_collect(parts.iter().map(|p| p.0), STATES)?),
            states: try_collect(parts.iter().map(|p| p.1), STATES)?,
            reads_nan: match has_nan.into_inner() {
                true => try_collect(parts.iter().map(|p| p.2), STATES)?,
                false => Vec::new(),
            },
        })
    }

    /// `cor()` of the operands `x`, `y`, and the name of a coefficient other than
    /// Pearson's, over the rows of each group or of the table ([`correlation_of()`]). A
    /// correlation that does not exist, of fewer than two rows or of equal numbers, is
    /// `NaN`.
    fn correlation(&self, operands: &[Expr], skip: bool) -> Result<Aggregated, RowsNotEvaluated> {
        let g = self.group_count();
        let mut states: Vec<u8> = try_zeros(g, STATES)?;
        let mut read = |e: &Expr| -> Result<Cow<'_, [f64]>, RowsNotEvaluated> {
            if let Expr::Cell(k) = e
                && let Some(x) = self.doubles(*k)
            {
                return Ok(Cow::Borrowed(&x[..self.rows]));
            }
            let mut out = try_with_capacity(self.rows, STATES)?;
            for lo in (0..self.rows).step_by(BLOCK) {
                crate::progress::tick_block();
                let hi = (lo + BLOCK).min(self.rows);
                let b = self.block(e, lo, hi)?;
                let (x, st) = b.numbers(hi - lo)?;
                for i in 0..hi - lo {
                    let s = st.as_ref().map_or(0, |s| s[i]);
                    if s > MISSING {
                        let k = self.groups.as_ref().map_or(0, |g| g.ids[lo + i] as usize);
                        states[k] = states[k].max(s);
                    }
                    out.push(match x {
                        _ if s != 0 => NA_NUMBER,
                        Operand::Many(xs) => xs[i],
                        Operand::One(v) => v,
                    });
                }
            }
            Ok(Cow::Owned(out))
        };
        self.over_groups.set(false);
        let (x, y) = (read(&operands[0])?, read(&operands[1])?);
        let coefficient = match operands.get(2) {
            Some(Expr::Lit(Scalar::Str(name))) => Coefficient::parse(name).unwrap_or_default(),
            _ => Coefficient::default(),
        };
        let of = |x: &[f64], y: &[f64], threads: usize| -> Result<f64, MemoryRefusal> {
            let made = correlation_of(x, y, coefficient, skip, threads)?;
            Ok(made.value.unwrap_or(NA_NUMBER))
        };
        let mut values = match self.groups.as_deref() {
            None => vec![of(&x, &y, self.threads)?],
            Some(groups) => {
                let by_group = groups.rows()?;
                let threads = parallel::threads_for(self.rows, self.threads).min(g);
                let parts = parallel::over_ranges(g, threads, |lo, hi, _| {
                    let mut cells = [Vec::new(), Vec::new()];
                    let mut out = try_with_capacity(hi - lo, STATES)?;
                    for k in lo..hi {
                        let rows = by_group.of(k);
                        for (cells, column) in cells.iter_mut().zip([&x, &y]) {
                            cells.clear();
                            try_grow(cells, rows.len(), STATES)?;
                            cells.extend(rows.iter().map(|&r| column[r as usize]));
                        }
                        out.push(of(&cells[0], &cells[1], 1)?);
                    }
                    Ok(out)
                });
                parallel::joined(parts, g)?
            }
        };
        for (value, state) in values.iter_mut().zip(&mut states) {
            if *state != 0 {
                *value = NA_NUMBER;
            } else if is_na_real(*value) {
                *state = MISSING;
            }
        }
        Ok(Aggregated {
            values: Values::Numbers(values),
            states,
            reads_nan: Vec::new(),
        })
    }

    /// `row_number()`: the place of each row among the rows of its group, or of the table,
    /// in their order, from 1.
    fn row_numbers(&self) -> Result<Aggregated, RowsNotEvaluated> {
        let numbers = match self.groups.as_deref() {
            None => try_collect((0..self.rows).map(|r| (r + 1) as f64), NUMBERS)?,
            Some(groups) => {
                let mut counted: Vec<u32> = try_zeros(groups.count, NUMBERS)?;
                let number = |&id: &u32| {
                    counted[id as usize] += 1;
                    f64::from(counted[id as usize])
                };
                try_collect(groups.ids.iter().map(number), NUMBERS)?
            }
        };
        Ok(Aggregated {
            values: Values::Numbers(numbers),
            states: try_zeros(self.rows, STATES)?,
            reads_nan: Vec::new(),
        })
    }

    /// `rank()` of the operand `e`, a value for each row: the place of its cell in
    /// ascending order among the cells of its group, or of the table, from 1. Equal cells
    /// have the mean of their places. A missing cell stays missing, `NaN` stays `NaN`, a
    /// cell with an error keeps it, and none of them is counted.
    fn ranks(&self, e: &Expr) -> Result<Aggregated, RowsNotEvaluated> {
        let mut keys: Vec<u64> = try_with_capacity(self.rows, RANKS)?;
        let mut states: Vec<u8> = try_zeros(self.rows, STATES)?;
        // The levels of a factor in their order, where the codes of the host have another.
        let places = match e {
            Expr::Cell(k) => match &self.columns[*k] {
                Column::Factor(_, order) => order.as_ref().map(|o| &*o.places),
                _ => None,
            },
            _ => None,
        };
        self.over_groups.set(false);
        for lo in (0..self.rows).step_by(BLOCK) {
            crate::progress::tick_block();
            let hi = (lo + BLOCK).min(self.rows);
            let b = self.block(e, lo, hi)?;
            if !has_order(&b) {
                return Err(RowsNotEvaluated::Internal(OperandFault::NumberKind));
            }
            for (i, state) in states[lo..hi].iter_mut().enumerate() {
                keys.push(match order_key(&b, places, i) {
                    Ok(key) => key,
                    Err(s) => {
                        *state = s;
                        MISSING_KEY
                    }
                });
            }
        }
        let ranks = match self.groups.as_deref() {
            None => average_ranks(&keys, self.threads)?,
            Some(groups) => {
                let g = groups.count;
                let by_group = groups.rows()?;
                let threads = parallel::threads_for(self.rows, self.threads).min(g);
                // The ranks of the rows in the order of their groups.
                let parts = parallel::over_ranges(g, threads, |lo, hi, _| {
                    let mut cells: Vec<u64> = Vec::new();
                    let of_range = by_group.starts[hi] - by_group.starts[lo];
                    let mut out = try_with_capacity(of_range as usize, RANKS)?;
                    for k in lo..hi {
                        let rows = by_group.of(k);
                        cells.clear();
                        try_grow(&mut cells, rows.len(), RANKS)?;
                        cells.extend(rows.iter().map(|&r| keys[r as usize]));
                        out.extend(average_ranks(&cells, 1)?);
                    }
                    Ok(out)
                });
                let in_order = parallel::joined(parts, self.rows)?;
                let mut ranks = try_vec(self.rows, NA_NUMBER, RANKS)?;
                for (&r, rank) in by_group.rows.iter().zip(in_order) {
                    ranks[r as usize] = rank;
                }
                ranks
            }
        };
        for (&rank, state) in ranks.iter().zip(&mut states) {
            if *state == 0 && is_na_real(rank) {
                *state = MISSING;
            }
        }
        Ok(Aggregated {
            values: Values::Numbers(ranks),
            states,
            reads_nan: Vec::new(),
        })
    }

    /// The values of an aggregate of a column from its states: a sum that the
    /// bound of its pair does not decide is summed exactly, in a pass of its
    /// own ([`Eval::exact_sums`]).
    pub(super) fn finish_column(
        &self,
        op: Op,
        part: &Part,
        x: Cells<'a>,
    ) -> Result<Aggregated, RowsNotEvaluated> {
        let g = part.groups();
        // Without a mark in the column, no group is missing or `NaN`, and
        // each counts its rows.
        let marked = part.marked();
        let mut states: Vec<u8> = if marked {
            try_collect((0..g).map(|k| u8::from(part.missing(k)) * MISSING), STATES)?
        } else {
            try_zeros(g, STATES)?
        };
        let mut values = match op {
            Op::Sum | Op::Mean => {
                let sizes = self.groups.as_ref().map(|g| &g.sizes[..]);
                let (mut values, mut undecided) = part.values(sizes, &states)?;
                // The means of the groups whose sum is beyond the doubles. No bound
                // decides such a sum, so that the exact pass finds each.
                let mut beyond = Vec::new();
                // A biased column whose bound leaves more than a sixteenth of
                // the groups, such as one whose few large numbers set its
                // bias far above the sums of most groups, is added again in a
                // pair of TwoSums, whose bound follows each group's sum, so
                // that the exact pass sums few groups.
                if part.biased() && undecided.len() > g / 16 {
                    let ids = self.groups.as_ref().map(|g| &g.ids[..]);
                    let skip = part.skips();
                    let paired = parallel::paired_states(x, ids, g, self.rows, skip, self.threads)?;
                    (values, undecided) = paired.values(sizes, &states)?;
                }
                if !undecided.is_empty() {
                    let mut exact: Vec<u32> = try_vec(g, u32::MAX, STATES)?;
                    for (i, &k) in undecided.iter().enumerate() {
                        exact[k] = i as u32;
                    }
                    let again = self.exact_sums(&exact, undecided.len(), x)?;
                    for (s, &k) in again.iter().zip(&undecided) {
                        values[k] = s.value();
                        if op == Op::Mean && values[k].is_infinite() {
                            let size = sizes.map_or(self.rows, |s| s[k] as usize);
                            try_push(&mut beyond, (k, s.mean(part.count(k, size) as u64)), STATES)?;
                        }
                    }
                }
                if op == Op::Mean && marked {
                    for (k, value) in values.iter_mut().enumerate() {
                        let size = sizes.map_or(self.rows, |s| s[k] as usize);
                        *value /= part.count(k, size) as f64;
                    }
                } else if op == Op::Mean {
                    // Each group counts its rows, and one of none is `NaN`.
                    match sizes {
                        Some(sizes) => {
                            for (value, &n) in values.iter_mut().zip(sizes) {
                                *value /= n as f64;
                            }
                        }
                        None => values[0] /= self.rows as f64,
                    }
                }
                for (k, mean) in beyond {
                    values[k] = mean;
                }
                values
            }
            _ => {
                let extremes = (0..g).map(|k| {
                    let v = part.extreme(k);
                    if v.is_none() && states[k] == 0 && !part.nan(k) {
                        states[k] = MISSING;
                    }
                    v.unwrap_or(NA_NUMBER)
                });
                try_collect(extremes, STATES)?
            }
        };
        // A group with a missing cell is missing, and one without, with a
        // `NaN`, a sum without a real value, such as `Inf` and `-Inf`, or a
        // mean of no numbers, is `NaN`.
        let mut reads_nan = Vec::new();
        if marked {
            reads_nan = try_collect((0..g).map(|k| part.nan(k)), STATES)?;
            for k in 0..g {
                if states[k] != 0 {
                    values[k] = NA_NUMBER;
                } else if part.nan(k) || values[k].is_nan() {
                    values[k] = f64::NAN;
                }
            }
        } else {
            for (value, &state) in values.iter_mut().zip(&states) {
                *value = if state != 0 {
                    NA_NUMBER
                } else if value.is_nan() {
                    f64::NAN
                } else {
                    *value
                };
            }
        }
        Ok(Aggregated {
            values: Values::Numbers(values),
            states,
            reads_nan,
        })
    }

    /// The exact sums of the cells of `x` with a value in the `n` groups that
    /// `exact` numbers from 0 (the others `u32::MAX`), over ranges of the rows
    /// on up to `threads_for()` threads, as many as hold [`EXACT_STATES`]
    /// sums, whose sums merge.
    fn exact_sums(
        &self,
        exact: &[u32],
        n: usize,
        x: Cells<'a>,
    ) -> Result<Vec<ExactSum>, MemoryRefusal> {
        let ids = self.groups.as_ref().map(|g| &g.ids[..]);
        let threads = parallel::threads_for(self.rows, self.threads).min((EXACT_STATES / n).max(1));
        let ranges = parallel::over_ranges(self.rows, threads, |lo, hi, cancel| {
            let mut sums = try_vec(n, ExactSum::default(), STATES)?;
            let mut add = |r: usize, v: f64| {
                let k = ids.map_or(0, |ids| ids[r] as usize);
                if exact[k] != u32::MAX && !v.is_nan() {
                    sums[exact[k] as usize].add(v);
                }
            };
            for at in (lo..hi).step_by(BLOCK) {
                if cancel.load(Ordering::Relaxed) {
                    break;
                }
                crate::progress::tick_block();
                let end = (at + BLOCK).min(hi);
                match x {
                    Cells::Doubles(v) => (at..end).for_each(|r| add(r, v[r])),
                    Cells::Integers(_) => (at..end).for_each(|r| add(r, x.at(r))),
                }
            }
            Ok(sums)
        });
        let mut ranges = parallel::all_of(ranges)?.into_iter();
        let mut out = ranges.next().expect("one range at least");
        for r in ranges {
            for (a, b) in out.iter_mut().zip(&r) {
                a.merge(b);
            }
        }
        Ok(out)
    }

    /// Calls `f` with the group and the number of each row of `e` that has
    /// one.
    fn each_number(&self, e: &Expr, mut f: impl FnMut(usize, f64)) -> Result<(), RowsNotEvaluated> {
        for lo in (0..self.rows).step_by(BLOCK) {
            crate::progress::tick_block();
            let hi = (lo + BLOCK).min(self.rows);
            let b = self.block(e, lo, hi)?;
            let (x, st) = b.numbers(hi - lo)?;
            for i in 0..hi - lo {
                let v = match x {
                    Operand::Many(xs) => xs[i],
                    Operand::One(v) => v,
                };
                if st.as_ref().is_none_or(|s| s[i] == 0) && !v.is_nan() {
                    f(
                        self.groups.as_ref().map_or(0, |g| g.ids[lo + i] as usize),
                        v,
                    );
                }
            }
        }
        Ok(())
    }

    /// The cells of an aggregate in the rows `lo..hi`: its one value for rows
    /// without groups, the value of each row's group, or, over groups, the
    /// value of each group.
    fn aggregate_block<'e>(&'e self, a: &'e Aggregated, lo: usize, hi: usize) -> Block<'e, 'a> {
        let over = self.over_groups.get();
        match (&self.groups, over) {
            (None, false) => match (&a.values, a.states[0]) {
                (_, s) if s != 0 => Block::Nothing(s),
                (Values::Numbers(v), _) => Block::One(Scalar::Num(v[0])),
                (Values::Times(t, of), _) => Block::One(of.scalar(t[0])),
                (Values::Logicals(v), _) => Block::One(Scalar::Bool(v[0])),
                (Values::Texts(v), _) => Block::One(Scalar::Str(v[0].clone())),
            },
            (_, true) => {
                let s = &a.states[lo..hi];
                let st = s.iter().any(|&x| x != 0).then(|| s.to_vec());
                match &a.values {
                    Values::Numbers(v) => Block::Number(Numbers::Own(v[lo..hi].to_vec()), st),
                    _ => values_of(a, lo..hi, st),
                }
            }
            (Some(g), false) => {
                let ids = &g.ids[lo..hi];
                let s: Vec<u8> = ids.iter().map(|&k| a.states[k as usize]).collect();
                let st = s.iter().any(|&x| x != 0).then_some(s);
                values_of(a, ids.iter().map(|&k| k as usize), st)
            }
        }
    }

    /// `if`: in each row the value of the first condition that is true.
    fn choice<'e>(
        &'e self,
        parts: &'e [Expr],
        lo: usize,
        hi: usize,
    ) -> Result<Block<'e, 'a>, RowsNotEvaluated> {
        let n = hi - lo;
        // The branch of each row, or the state of the condition that has none.
        let last = parts.len() / 2;
        let mut branch = vec![last; n];
        let mut state = vec![0u8; n];
        let mut open = vec![true; n];
        let mut values = Vec::with_capacity(last + 1);
        let mut i = 0;
        while i + 1 < parts.len() {
            let c = self.block(&parts[i], lo, hi)?.logicals(n)?;
            for k in 0..n {
                if open[k] && c[k] != 0 {
                    open[k] = false;
                    if c[k] == 1 {
                        branch[k] = i / 2;
                    } else {
                        state[k] = c[k] - 1;
                    }
                }
            }
            values.push(self.block(&parts[i + 1], lo, hi)?);
            i += 2;
        }
        values.push(self.block(&parts[i], lo, hi)?);
        let bools = |b: &Block| matches!(b, Block::Bool(_) | Block::One(Scalar::Bool(_)));
        let any = |f: &dyn Fn(&Block) -> bool| values.iter().any(f);
        let of = |k: usize| &values[branch[k]];
        if any(&|b| b.is_number()) {
            let mut out = vec![f64::NAN; n];
            let parts = values
                .iter()
                .map(|b| b.numbers(n))
                .collect::<Result<Vec<_>, _>>()?;
            for k in (0..n).filter(|&k| state[k] == 0).collect::<Vec<_>>() {
                let (x, s) = &parts[branch[k]];
                out[k] = match x {
                    Operand::Many(x) => x[k],
                    Operand::One(x) => *x,
                };
                state[k] = s.as_ref().map_or(0, |s| s[k]);
            }
            return Ok(Block::Number(Numbers::Own(out), Some(state)));
        }
        if any(&|b| b.is_text()) {
            let mut out = vec![Cow::Borrowed(""); n];
            for k in (0..n).filter(|&k| state[k] == 0).collect::<Vec<_>>() {
                match of(k).text(k) {
                    Ok(t) => out[k] = Cow::Owned(t.to_string()),
                    Err(s) => state[k] = s,
                }
            }
            return Ok(Block::Text(out, Some(state)));
        }
        if let Some(kind) = values.iter().find_map(Block::instant) {
            let mut out = vec![0; n];
            for k in (0..n).filter(|&k| state[k] == 0).collect::<Vec<_>>() {
                match of(k).time(k) {
                    Ok(t) => out[k] = t,
                    Err(s) => state[k] = s,
                }
            }
            return Ok(Block::Time(out, Some(state), kind));
        }
        if values
            .iter()
            .all(|b| bools(b) || matches!(b, Block::Nothing(_)))
        {
            let values = values
                .into_iter()
                .map(|b| b.logicals(n))
                .collect::<Result<Vec<_>, _>>()?;
            return Ok(Block::Bool(
                (0..n)
                    .map(|k| match state[k] {
                        0 => values[branch[k]][k],
                        s => logical_of_state(s),
                    })
                    .collect(),
            ));
        }
        Err(RowsNotEvaluated::Internal(OperandFault::BranchKinds))
    }

    /// The cells of an operation in the rows `lo..hi`. With `marks_nan`, a cell where it
    /// gives `NaN` of operands that are not has the state of its cause.
    fn operation<'e>(
        &'e self,
        e: &'e Expr,
        op: Op,
        args: &'e [Expr],
        (lo, hi): (usize, usize),
        marks_nan: bool,
    ) -> Result<Block<'e, 'a>, RowsNotEvaluated> {
        let n = hi - lo;
        let computed = |k: usize| match &args[k] {
            Expr::Op(op, of) => self.operation(&args[k], *op, of, (lo, hi), false),
            x => self.block(x, lo, hi),
        };
        let one = |k: usize| match marks_nan {
            true => self.block(&args[k], lo, hi),
            false => computed(k),
        };
        match op {
            Op::Not => Ok(Block::Bool(
                one(0)?
                    .logicals(n)?
                    .into_iter()
                    .map(|v| v ^ u8::from(v < NA))
                    .collect(),
            )),
            Op::Eq | Op::Ne | Op::Lt | Op::Le | Op::Gt | Op::Ge => {
                if let ([Expr::Cell(k), Expr::Lit(Scalar::Str(t))], Op::Eq | Op::Ne)
                | ([Expr::Lit(Scalar::Str(t)), Expr::Cell(k)], Op::Eq | Op::Ne) = (args, op)
                    && let Some(mut x) =
                        self.each_text(e, (*k, lo, hi), Some(TextTest::Equals(t)), |x| x == t)
                {
                    if op == Op::Ne {
                        x.iter_mut().for_each(|v| *v ^= u8::from(*v < NA));
                    }
                    return Ok(Block::Bool(x));
                }
                if !matches!(op, Op::Eq | Op::Ne)
                    && let Some(x) = self.compare_levels(e, op, args, lo..hi)?
                {
                    return Ok(Block::Bool(x));
                }
                // `nan_to_missing(x) > 8` in one pass over `x`.
                if let [a, b] = args
                    && [a, b].iter().any(|e| matches!(e, Expr::Op(..)))
                    && let (Some(a), Some(b)) = (missing_for_nan(a), missing_for_nan(b))
                {
                    let (a, b) = (self.tested(a, lo, hi)?, self.tested(b, lo, hi)?);
                    let ((x, s), (y, t)) = (a.numbers(n)?, b.numbers(n)?);
                    return Ok(Block::Bool(overlay(compared_by(op, x, y, n), merge(s, t))));
                }
                if self.on_nan.get() == OnNan::Traces {
                    // A comparison has a value where an operand is NaN.
                    return self.with_mode(OnNan::Computes, || {
                        self.operation(e, op, args, (lo, hi), false)
                    });
                }
                // A comparison that refuses NaN computes its operands without a test of
                // each operation: only a block in which it meets a NaN, or a missing cell
                // that can hide one, is evaluated with the tests.
                let is_refusing = self.on_nan.get() == OnNan::Refuses;
                if is_refusing && !self.meets_missing.load(Ordering::Relaxed) {
                    let (is_nested, passes) = nan_causes::passes_nan_on(args);
                    if passes {
                        let (a, b) = (computed(0)?, computed(1)?);
                        let (made, met) = self.compare(e, op, &a, &b, n)?;
                        let is_settled = met.is_empty()
                            && (made.has_every_logical()
                                || !is_nested && !a.has_states() && !b.has_states());
                        if is_settled {
                            return Ok(made);
                        }
                        if is_nested {
                            self.meets_missing.store(true, Ordering::Relaxed);
                        }
                    }
                }
                let (a, b) = (one(0)?, one(1)?);
                match self.compare(e, op, &a, &b, n)? {
                    (Block::Bool(made), met) => {
                        (self.answers_with_nan(made, &met, args, (lo, hi))).map(Block::Bool)
                    }
                    (made, _) => Ok(made),
                }
            }
            Op::In => {
                if let [Expr::Cell(k), Expr::Lit(Scalar::Array(xs))] = args
                    && let Some(x) = self.by_key(e, *k, lo, hi, |x| {
                        xs.iter().any(|y| matches!(y, Scalar::Str(y) if y == x))
                            || text_writes_an_item(x, xs)
                    })
                {
                    return Ok(Block::Bool(x));
                }
                if let [Expr::Cell(k), Expr::Lit(Scalar::Array(xs))] = args {
                    let set = Set::of(xs);
                    if let Some(x) = self.in_place(*k, lo, hi, |x| set.text(x)) {
                        return Ok(Block::Bool(x));
                    }
                }
                let needle = one(0)?;
                match &args[1] {
                    Expr::Lit(Scalar::Array(xs))
                        if needle.is_number() || matches!(needle, Block::Nothing(_)) =>
                    {
                        let (made, met) = numbers_among(&needle, xs, n)?;
                        (self.answers_with_nan(made, &met, &args[..1], (lo, hi))).map(Block::Bool)
                    }
                    Expr::Lit(Scalar::Array(xs)) => self.member(e, &needle, xs, n),
                    _ => Err(RowsNotEvaluated::Internal(OperandFault::MemberOperand)),
                }
            }
            Op::Nchar | Op::ParseDouble => {
                let (x, states) = match op {
                    Op::Nchar => {
                        self.number_of_text(e, &args[0], lo, hi, |t| Ok(t.chars().count() as f64))?
                    }
                    _ => self.number_of_text(e, &args[0], lo, hi, super::read_text::double)?,
                };
                Ok(Block::Number(Numbers::Own(x), states))
            }
            Op::ParseDate => {
                let format = match args.get(1) {
                    Some(Expr::Lit(Scalar::DateFormat(format))) => Some(&**format),
                    _ => None,
                };
                let day = |t: &str| super::read_text::date(t, format).map(f64::from);
                let (days, states) = self.number_of_text(e, &args[0], lo, hi, day)?;
                let days = days.into_iter().map(|day| day as i64).collect();
                Ok(Block::Time(days, states, Instant::Date))
            }
            Op::ParseInstant | Op::ParseCivilDatetime => {
                let zone = match args.get(1) {
                    Some(Expr::Lit(Scalar::Zone(zone))) => Some(&**zone),
                    _ => None,
                };
                let (read, instant): (fn(&str, Option<&Zone>) -> _, _) = match op {
                    Op::ParseInstant => (super::read_text::instant, Instant::DateTime),
                    _ => (|t, _| super::read_text::civil(t), Instant::Civil),
                };
                // A double holds every microsecond of the range of a date-time.
                let micros = |t: &str| read(t, zone).map(|m: i64| m as f64);
                let (times, states) = self.number_of_text(e, &args[0], lo, hi, micros)?;
                let times = times.into_iter().map(|t| t as i64).collect();
                Ok(Block::Time(times, states, instant))
            }
            // The zone of the result is a fact of the whole column (`super::zones`).
            Op::WithTimeZone => one(0),
            Op::Between(unit) => {
                let zone = zone_among(args);
                Ok(time_between(unit, &one(0)?, &one(1)?, zone, n))
            }
            Op::Part(part) => {
                let zone = zone_among(args);
                Ok(part_of_times(part, &one(0)?, zone, n))
            }
            Op::ParseLogical => {
                let words = match args.get(1) {
                    Some(Expr::Lit(Scalar::LogicalStrings(words))) => Some(&**words),
                    _ => None,
                };
                let read = |t: &str| super::read_text::logical(t, words).map(f64::from);
                let (read, states) = self.number_of_text(e, &args[0], lo, hi, read)?;
                let state = |i: usize| states.as_ref().map_or(0, |s| s[i]);
                let of = |(i, x): (usize, f64)| match state(i) {
                    0 => u8::from(x == 1.0),
                    s => logical_of_state(s),
                };
                Ok(Block::Bool(read.into_iter().enumerate().map(of).collect()))
            }
            Op::Required => Ok(Block::Nothing(state_of_cause(Undefined::MissingValue))),
            Op::NanToMissing => {
                let b = self.tested(&args[0], lo, hi)?;
                let (x, states) = b.numbers(n)?;
                let states = mark(states, &x.each(n, f64::is_nan), MISSING);
                let out = x.numbers_each(n, |x| if x.is_nan() { NA_NUMBER } else { x });
                Ok(Block::Number(Numbers::Own(out), states))
            }
            Op::Trim | Op::ToLowercase | Op::ToUppercase => {
                self.changed(e, Change::Of(op), one(0)?, None, n)
            }
            Op::Replace | Op::ReplaceMatches | Op::ExtractMatch | Op::ExtractPart => {
                let Some(Expr::Lit(Scalar::Rewrite(rewrite))) = args.get(1) else {
                    return Err(RowsNotEvaluated::Internal(OperandFault::WholeField));
                };
                let to = match args.len() {
                    3 => Some(one(2)?),
                    _ => None,
                };
                self.changed(e, Change::By(rewrite), one(0)?, to, n)
            }
            Op::Contains | Op::StartsWith | Op::EndsWith | Op::Matches => {
                if let [Expr::Cell(k), Expr::Lit(Scalar::Sought(sought))] = args
                    && let Some(x) =
                        self.each_text(e, (*k, lo, hi), sought.test(), |t| sought.is_in(t))
                {
                    return Ok(Block::Bool(x));
                }
                let x = one(0)?;
                let sought = match &args[1] {
                    Expr::Lit(Scalar::Sought(sought)) => sought,
                    _ => {
                        let part = one(1)?;
                        let holds = |i: usize| match (x.text(i), part.text(i)) {
                            (Ok(t), Ok(part)) => {
                                u8::from(super::sought::holds(op.operator(), t, part))
                            }
                            (Err(s), Err(t)) => logical_of_state(s.max(t)),
                            (Err(s), _) | (_, Err(s)) => logical_of_state(s),
                        };
                        return Ok(Block::Bool((0..n).map(holds).collect()));
                    }
                };
                if let Block::Label(codes, levels) = &x {
                    let found = self.by_level(e, levels, codes, |l| sought.is_in(l))?;
                    return Ok(Block::Bool(found));
                }
                let found = |i: usize| match x.text(i) {
                    Ok(t) => u8::from(sought.is_in(t)),
                    Err(s) => logical_of_state(s),
                };
                Ok(Block::Bool((0..n).map(found).collect()))
            }
            Op::Cat => {
                let parts = (0..args.len()).map(one).collect::<Result<Vec<_>, _>>()?;
                let mut out = Written::with_capacity(n)?;
                let mut states: States = None;
                for i in 0..n {
                    let mut state = 0;
                    for b in &parts {
                        match append(&mut out, b, i)? {
                            Ok(()) => {}
                            Err(s) => state = state.max(s),
                        }
                    }
                    if state != 0 {
                        out.clear_row();
                        states.get_or_insert_with(|| vec![0; n])[i] = state;
                    }
                    out.end_row()?;
                }
                Ok(Block::Written(out, states))
            }
            Op::Pow => {
                let (a, b) = (one(0)?, one(1)?);
                let ((x, s), (y, t)) = (a.numbers(n)?, b.numbers(n)?);
                // A square is one product, without an error, collected in one
                // pass: filling the block with zeros first, and looking for
                // infinities, would take longer than the products.
                if let Operand::One(2.0) = y {
                    return Ok(Block::Number(
                        Numbers::Own(x.numbers_each(n, |v| v * v)),
                        merge(s, t),
                    ));
                }
                let mut out = vec![0.0; n];
                let (states, _) = power_into((x, s), (y, t), &mut out, marks_nan);
                Ok(Block::Number(Numbers::Own(out), states))
            }
            Op::Add
            | Op::Sub
            | Op::Mul
            | Op::Div
            | Op::FloorMod
            | Op::FloorDiv
            | Op::IntegerMod
            | Op::IntegerDiv
            | Op::Min
            | Op::Max
                if args.len() > 1 =>
            {
                let first = one(0)?;
                let (x, mut states) = first.numbers(n)?;
                let mut acc = match x {
                    Operand::Many(x) => Cow::Borrowed(x),
                    Operand::One(x) => Cow::Owned(vec![x; n]),
                };
                for k in 1..args.len() {
                    let b = one(k)?;
                    let (y, s) = b.numbers(n)?;
                    states = merge(states, s);
                    let a = Operand::Many(&acc);
                    let next = match op {
                        Op::Add => a.numbers_with(y, n, |a, b| a + b),
                        Op::Sub => a.numbers_with(y, n, |a, b| a - b),
                        Op::Mul => a.numbers_with(y, n, |a, b| a * b),
                        Op::Min => a.numbers_with(y, n, |a, b| extreme(true, a, b)),
                        Op::Max => a.numbers_with(y, n, |a, b| extreme(false, a, b)),
                        _ => {
                            // A zero divisor is rare: its cells are marked once
                            // one is found.
                            let is_checked =
                                marks_nan || matches!(op, Op::IntegerMod | Op::IntegerDiv);
                            let any = is_checked
                                && match y {
                                    Operand::Many(ys) => ys.contains(&0.0),
                                    Operand::One(b) => b == 0.0,
                                };
                            if any {
                                let (is, state) = undefined_quotients(op, a, y, n);
                                states = mark(states, &is, state);
                            }
                            match op {
                                Op::Div => a.numbers_with(y, n, |a, b| a / b),
                                Op::FloorMod | Op::IntegerMod => a.numbers_with(y, n, floored_mod),
                                _ => a.numbers_with(y, n, floor_div),
                            }
                        }
                    };
                    if marks_nan && has_made_nan(&next) {
                        let is = |(i, v): (usize, &f64)| {
                            let y = match y {
                                Operand::Many(y) => y[i],
                                Operand::One(y) => y,
                            };
                            v.is_nan() && !acc[i].is_nan() && !y.is_nan()
                        };
                        let is: Vec<bool> = next.iter().enumerate().map(is).collect();
                        states = mark(states, &is, INFINITE_STATE);
                    }
                    acc = Cow::Owned(next);
                }
                Ok(Block::Number(Numbers::Own(acc.into_owned()), states))
            }
            Op::Sub
            | Op::Add
            | Op::Mul
            | Op::Floor
            | Op::Ceiling
            | Op::Round
            | Op::Abs
            | Op::Sqrt
            | Op::Log
            | Op::Log10
            | Op::Log2
            | Op::Log1p
            | Op::Sign
            | Op::Trunc
            | Op::Exp
            | Op::AsInteger => {
                let b = one(0)?;
                let (x, mut states) = b.numbers(n)?;
                let out = match op {
                    Op::Sub => x.numbers_each(n, |x| -x),
                    Op::Floor => x.numbers_each(n, f64::floor),
                    Op::Ceiling => x.numbers_each(n, f64::ceil),
                    Op::Round => match args.get(1) {
                        // The compiler takes a constant alone.
                        Some(Expr::Lit(Scalar::Num(digits))) => {
                            let digits = *digits as i32;
                            x.numbers_each(n, |x| crate::math::round_to(x, digits))
                        }
                        _ => x.numbers_each(n, f64::round_ties_even),
                    },
                    Op::Trunc => x.numbers_each(n, f64::trunc),
                    Op::Abs => x.numbers_each(n, f64::abs),
                    Op::Sign => x.numbers_each(n, super::eval::sign),
                    Op::Sqrt => {
                        if marks_nan {
                            states = mark(states, &x.each(n, |x| x < 0.0), ROOT_STATE);
                        }
                        x.numbers_each(n, f64::sqrt)
                    }
                    Op::Log | Op::Log10 | Op::Log2 => {
                        if marks_nan {
                            states = mark(states, &x.each(n, |x| x < 0.0), LOG_STATE);
                        }
                        x.numbers_each(
                            n,
                            match op {
                                Op::Log => crate::math::log,
                                Op::Log10 => crate::math::log10,
                                _ => crate::math::log2,
                            },
                        )
                    }
                    Op::Log1p => {
                        if marks_nan {
                            states = mark(states, &x.each(n, |x| x < -1.0), LOG_STATE);
                        }
                        x.numbers_each(n, crate::math::log1p)
                    }
                    Op::Exp => x.numbers_each(n, crate::math::exp),
                    Op::AsInteger => {
                        let whole = |x: f64| x.is_finite() && x.fract() != 0.0;
                        states = mark(states, &x.each(n, whole), NOT_WHOLE_STATE);
                        states = mark(
                            states,
                            &x.each(n, |x| x.abs() > INTEGER_MAX),
                            OVERFLOW_STATE,
                        );
                        // A missing double is missing, and not `NaN`.
                        let mut is_nan = x.each(n, |x| x.is_nan() && !is_na_real(x));
                        // A cell whose state is missing holds a `NaN` too.
                        for (is, &s) in is_nan.iter_mut().zip(states.iter().flatten()) {
                            *is &= s == 0;
                        }
                        states = mark(states, &is_nan, INTEGER_OF_NAN_STATE);
                        x.numbers_each(n, |x| x)
                    }
                    _ => x.numbers_each(n, |x| x),
                };
                Ok(Block::Number(Numbers::Own(out), states))
            }
            _ => Err(RowsNotEvaluated::Internal(OperandFault::WholeField)),
        }
    }

    /// The number that `f` gives for each string of `arg`, or its error, with the
    /// state of each row. The
    /// levels of a factor are read once for the evaluation.
    fn number_of_text<'e>(
        &'e self,
        e: &Expr,
        arg: &'e Expr,
        lo: usize,
        hi: usize,
        f: impl Fn(&str) -> Result<f64, Undefined>,
    ) -> Result<(Vec<f64>, States), RowsNotEvaluated> {
        let of = |t: &str| f(t).map_or_else(|cause| (f64::NAN, state_of_cause(cause)), |v| (v, 0));
        let n = hi - lo;
        let mut out = vec![f64::NAN; n];
        let mut states: States = None;
        let mut put = |i: usize, (v, state): (f64, u8)| {
            out[i] = v;
            if state != 0 {
                states.get_or_insert_with(|| vec![0; n])[i] = state;
            }
        };
        if let Expr::Cell(k) = arg
            && let Column::Character(a) = &self.columns[*k]
        {
            a.each_character_in(lo, hi, |i, r| {
                put(
                    i - lo,
                    match r {
                        Ok(Some(t)) => of(&t),
                        _ => (f64::NAN, MISSING),
                    },
                );
            });
            return Ok((out, states));
        }
        let x = &self.block(arg, lo, hi)?;
        if let Block::Label(codes, levels) = x {
            let mut held = self.numbers_of_levels.borrow_mut();
            let read = match held.entry(std::ptr::from_ref(e) as usize) {
                Entry::Occupied(read) => read.into_mut(),
                Entry::Vacant(place) => {
                    place.insert(memory::try_collect(levels.iter().map(|l| of(l)), LEVELS)?)
                }
            };
            for (i, &c) in codes.iter().enumerate() {
                let level = usize::try_from(c).ok().and_then(|c| c.checked_sub(1));
                let read = level.and_then(|k| read.get(k).copied());
                put(i, read.unwrap_or((f64::NAN, MISSING)));
            }
        } else {
            for i in 0..n {
                put(i, x.text(i).map_or_else(|state| (f64::NAN, state), of));
            }
        }
        Ok((out, states))
    }

    /// The strings that `change` gives for the block `x`, with the strings `to` of the
    /// rows where `replace()` takes them. The levels of a factor are changed once for
    /// the evaluation, and a part of a cell that the host holds is no new text.
    fn changed<'e>(
        &'e self,
        e: &Expr,
        change: Change<'_>,
        x: Block<'e, 'a>,
        to: Option<Block<'e, 'a>>,
        n: usize,
    ) -> Result<Block<'e, 'a>, RowsNotEvaluated> {
        match (x, to) {
            (Block::Label(mut codes, levels), None) => {
                let mut held = self.changed.borrow_mut();
                let of = match held.entry(std::ptr::from_ref(e) as usize) {
                    Entry::Occupied(of) => of.into_mut(),
                    Entry::Vacant(place) => {
                        place.insert(Arc::new(ChangedLevels::new(change, &levels, LEVELS)?))
                    }
                };
                // A level for which the function gives none is a missing cell.
                if !of.none.is_empty() {
                    let none = |c: i32| {
                        let k = usize::try_from(c).ok().and_then(|c| c.checked_sub(1));
                        k.is_some_and(|k| of.none.binary_search(&k).is_ok())
                    };
                    for c in codes.to_mut() {
                        if none(*c) {
                            *c = i32::MIN;
                        }
                    }
                }
                Ok(Block::Label(codes, Levels::Changed(Arc::clone(of))))
            }
            (Block::Text(x, mut states), None) if change.gives_part() => {
                let mut out = Vec::with_capacity(n);
                for (i, text) in x.into_iter().enumerate() {
                    let given = changed_cell(change, text)?;
                    if given.is_none() && states.as_ref().is_none_or(|s| s[i] == 0) {
                        mark_missing(&mut states, n, i);
                    }
                    out.push(given.unwrap_or_default());
                }
                Ok(Block::Text(out, states))
            }
            (x, to) => {
                let mut out = Written::with_capacity(n)?;
                let mut states: States = None;
                for i in 0..n {
                    let to = to.as_ref().map(|to| to.text(i)).transpose();
                    let state = match (x.text(i), to) {
                        (Ok(text), Ok(to)) => match out.push(change, text, to)? {
                            true => continue,
                            false => MISSING,
                        },
                        (x, to) => {
                            out.end_row()?;
                            x.err().max(to.err()).unwrap_or(MISSING)
                        }
                    };
                    states.get_or_insert_with(|| vec![0; n])[i] = state;
                }
                Ok(Block::Written(out, states))
            }
        }
    }

    /// What each level of a factor is under `f`, once for the evaluation.
    fn by_level(
        &self,
        e: &Expr,
        levels: &[Cow<'a, str>],
        codes: &[i32],
        f: impl Fn(&str) -> bool,
    ) -> Result<Vec<u8>, RowsNotEvaluated> {
        self.by_place(e, levels.len(), codes, |i| f(&levels[i]))
    }

    /// What each of the `count` levels of a factor is under `f`, which takes its place
    /// from 0, once for the evaluation.
    fn by_place(
        &self,
        e: &Expr,
        count: usize,
        codes: &[i32],
        f: impl Fn(usize) -> bool,
    ) -> Result<Vec<u8>, RowsNotEvaluated> {
        let mut held = self.levels.borrow_mut();
        let of = match held.entry(std::ptr::from_ref(e) as usize) {
            Entry::Occupied(of) => of.into_mut(),
            Entry::Vacant(place) => {
                let answers = (0..count).map(|i| u8::from(f(i)));
                place.insert(LevelAnswers::new(memory::try_collect(answers, LEVELS)?))
            }
        };
        Ok(of.of_codes(codes))
    }

    /// The comparison `op` of two operands of which one is a column of an ordered factor,
    /// by the order of its levels, and the other one of its levels or a factor of the same
    /// levels; `None` for other operands.
    fn compare_levels(
        &self,
        e: &Expr,
        op: Op,
        args: &[Expr],
        rows: std::ops::Range<usize>,
    ) -> Result<Option<Vec<u8>>, RowsNotEvaluated> {
        let factor = |e: &Expr| match e {
            Expr::Cell(k) => match &self.columns[*k] {
                Column::Factor(f, order) => Some((*k, f, order.as_ref())),
                _ => None,
            },
            _ => None,
        };
        let [a, b] = args else { return Ok(None) };
        // Whether the literal is the first operand, which turns the comparison round.
        let (column, text, turned) = match (factor(a), factor(b), a, b) {
            (Some(x), None, _, Expr::Lit(Scalar::Str(t))) => (x, t, false),
            (None, Some(x), Expr::Lit(Scalar::Str(t)), _) => (x, t, true),
            (Some((i, _, x)), Some((j, _, y)), ..) => {
                let (x, y) = (x.map(|o| &*o.places), y.map(|o| &*o.places));
                let a = self.cells(i, rows.start, rows.end);
                let b = self.cells(j, rows.start, rows.end);
                let key =
                    |b: &Block<'_, '_>, places, i| order_key(b, places, i).unwrap_or(MISSING_KEY);
                let answers = (0..rows.len()).map(|i| match (key(&a, x, i), key(&b, y, i)) {
                    (MISSING_KEY, _) | (_, MISSING_KEY) => NA,
                    (x, y) => u8::from(holds(op, x.cmp(&y))),
                });
                return Ok(Some(answers.collect()));
            }
            _ => return Ok(None),
        };
        let (k, f, order) = column;
        // Sought once for the evaluation, with the answers of the levels.
        let sought = std::cell::LazyCell::new(|| {
            let at = match order {
                Some(o) => o.levels.iter().position(|l| **l == **text),
                None => f.levels.iter().position(|l| **l == **text),
            };
            at.map_or(0, |at| at as i32 + 1)
        });
        let Block::Label(codes, levels) = self.cells(k, rows.start, rows.end) else {
            return Ok(None);
        };
        let answer = |i: usize| {
            let at = order.map_or(i as i32 + 1, |o| o.places[i]);
            let found = at.cmp(&*sought);
            holds(op, if turned { found.reverse() } else { found })
        };
        self.by_place(e, levels.len(), &codes, answer).map(Some)
    }

    /// What the strings of the column `k` in the rows `lo..hi` are under `f`, and under
    /// `test`, the same comparison where it is one: by the host's keys, by its own
    /// comparison, or from each string in place. `None` for a column of another kind.
    fn each_text(
        &self,
        e: &Expr,
        (k, lo, hi): (usize, usize, usize),
        test: Option<TextTest<'_>>,
        f: impl Fn(&str) -> bool,
    ) -> Option<Vec<u8>> {
        let Column::Character(a) = &self.columns[k] else {
            return None;
        };
        if let Some(x) = self.by_key(e, k, lo, hi, &f) {
            return Some(x);
        }
        if let Some(test) = test {
            let mut out = vec![0; hi - lo];
            if a.test_texts(lo, test, &mut out) {
                return Some(out);
            }
        }
        self.in_place(k, lo, hi, f)
    }

    /// What the strings of the column `k` are under `f`, each read where the host holds
    /// it, without a list of the block's strings; `None` for a column of another kind.
    fn in_place(
        &self,
        k: usize,
        lo: usize,
        hi: usize,
        f: impl Fn(&str) -> bool,
    ) -> Option<Vec<u8>> {
        let Column::Character(a) = &self.columns[k] else {
            return None;
        };
        let mut out = vec![NA; hi - lo];
        a.each_character_in(lo, hi, |i, r| {
            if let Ok(Some(t)) = r {
                out[i - lo] = u8::from(f(&t));
            }
        });
        Some(out)
    }

    /// What the strings of the column `k` are under `f`, for a host that has
    /// keys of them: each text is read once, while its place holds it.
    fn by_key(
        &self,
        e: &Expr,
        k: usize,
        lo: usize,
        hi: usize,
        f: impl Fn(&str) -> bool,
    ) -> Option<Vec<u8>> {
        let Column::Character(a) = &self.columns[k] else {
            return None;
        };
        let mut keys = vec![0usize; hi - lo];
        if !a.text_keys(lo, &mut keys) {
            return None;
        }
        let mut held = self.met.borrow_mut();
        let met = held
            .entry(std::ptr::from_ref(e) as usize)
            .or_insert_with(|| vec![(0, NA); MET]);
        Some(
            keys.iter()
                .enumerate()
                .map(|(i, &key)| {
                    // A key is an address, whose low bits are zero.
                    let place = (key >> 4).wrapping_mul(0x9e37_79b9) >> 8;
                    let at = &mut met[place % MET];
                    if at.0 != key {
                        let mut found = NA;
                        a.each_character_in(lo + i, lo + i + 1, |_, r| {
                            if let Ok(Some(t)) = r {
                                found = u8::from(f(&t));
                            }
                        });
                        *at = (key, found);
                    }
                    at.1
                })
                .collect(),
        )
    }

    /// The answers of the comparison `e` of the cells of `a` and `b`, and the places in which
    /// it meets a `NaN`: it is false there, and one by `!=` true.
    fn compare<'e>(
        &'e self,
        e: &Expr,
        op: Op,
        a: &Block<'e, 'a>,
        b: &Block<'e, 'a>,
        n: usize,
    ) -> Result<(Block<'e, 'a>, Vec<u32>), RowsNotEvaluated> {
        // Two lists of constants are compared whole, as a rule compares two arrays.
        if let (Block::One(x @ Scalar::Array(_)), Block::One(y @ Scalar::Array(_))) = (a, b)
            && matches!(op, Op::Eq | Op::Ne)
        {
            let holds = super::eval::scalar_eq(x, y) == (op == Op::Eq);
            return Ok((Block::Bool(vec![u8::from(holds); n]), Vec::new()));
        }
        if a.is_number() || b.is_number() {
            let ((x, s), (y, t)) = (a.numbers(n)?, b.numbers(n)?);
            let states = merge(s, t);
            let mut out = compared_by(op, x, y, n);
            let is_missing = |i: usize| {
                states.as_ref().is_some_and(|s| s[i] != 0)
                    || is_na_real(x.at(i))
                    || is_na_real(y.at(i))
            };
            let met = settle_nan(&mut out, op == Op::Ne, is_missing);
            return Ok((Block::Bool(overlay(out, states)), met));
        }
        self.compare_others(e, op, a, b, n)
            .map(|made| (made, Vec::new()))
    }

    /// [`Eval::compare()`] of operands that are no numbers.
    fn compare_others<'e>(
        &'e self,
        e: &Expr,
        op: Op,
        a: &Block<'e, 'a>,
        b: &Block<'e, 'a>,
        n: usize,
    ) -> Result<Block<'e, 'a>, RowsNotEvaluated> {
        use std::cmp::Ordering;
        let ordered = |o: Ordering| holds(op, o);
        let cell = |x: Result<bool, u8>| match x {
            Ok(b) => u8::from(b),
            Err(s) => logical_of_state(s),
        };
        let both = |x: Result<bool, u8>, y: Option<u8>| match (x, y) {
            (Err(s), Some(t)) => Err(s.max(t)),
            (x, _) => x,
        };
        if let (Block::Time(x, s, _), Some(y)) = (a, b.one_time()) {
            let out = x.iter().map(|x| u8::from(ordered(x.cmp(&y)))).collect();
            return Ok(Block::Bool(overlay(out, s.clone())));
        }
        if a.is_time() || b.is_time() {
            return Ok(Block::Bool(
                (0..n)
                    .map(|i| {
                        let (x, y) = (a.time(i), b.time(i));
                        let v = x.and_then(|x| y.map(|y| ordered(x.cmp(&y))));
                        cell(both(v, y.err()))
                    })
                    .collect(),
            ));
        }
        if a.is_text() || b.is_text() {
            match (a, b) {
                (Block::Label(codes, levels), Block::One(Scalar::Str(t)))
                | (Block::One(Scalar::Str(t)), Block::Label(codes, levels)) => {
                    return Ok(Block::Bool(
                        self.by_level(e, levels, codes, |l| (l == t) == (op == Op::Eq))?,
                    ));
                }
                (Block::Text(x, s), Block::One(Scalar::Str(t)))
                | (Block::One(Scalar::Str(t)), Block::Text(x, s)) => {
                    let out = x
                        .iter()
                        .map(|x| u8::from((**x == **t) == (op == Op::Eq)))
                        .collect();
                    return Ok(Block::Bool(overlay(out, s.clone())));
                }
                _ => {}
            }
            return Ok(Block::Bool(
                (0..n)
                    .map(|i| {
                        let (x, y) = (a.text(i), b.text(i));
                        let v = x.and_then(|x| y.map(|y| ordered(x.cmp(y))));
                        cell(both(v, y.err()))
                    })
                    .collect(),
            ));
        }
        let logicals = |b: &Block<'e, 'a>| match b {
            Block::Bool(x) => Ok(x.clone()),
            Block::One(s) => Block::One(s.clone()).logicals(n),
            Block::Nothing(s) => Block::Nothing(*s).logicals(n),
            _ => Err(RowsNotEvaluated::Internal(OperandFault::CompareKinds)),
        };
        let (x, y) = (logicals(a)?, logicals(b)?);
        Ok(Block::Bool(
            x.into_iter()
                .zip(y)
                .map(|(x, y)| {
                    if x >= NA || y >= NA {
                        // A logical is below every state.
                        x.max(y)
                    } else {
                        u8::from((x == y) == (op == Op::Eq))
                    }
                })
                .collect(),
        ))
    }

    /// Whether each cell, which is no number, is one of the literals `xs`.
    fn member<'e>(
        &'e self,
        e: &'e Expr,
        needle: &Block<'e, 'a>,
        xs: &'e [Scalar],
        n: usize,
    ) -> Result<Block<'e, 'a>, RowsNotEvaluated> {
        let set = Set::of(xs);
        if let Block::Label(codes, levels) = needle {
            return Ok(Block::Bool(
                self.by_level(e, levels, codes, |l| set.text(l))?,
            ));
        }
        if let Some(of) = needle.instant() {
            let items = set.instants_of(of);
            return Ok(Block::Bool(
                (0..n)
                    .map(|i| match needle.time(i) {
                        Ok(t) => u8::from(items.contains(&t)),
                        Err(s) => logical_of_state(s),
                    })
                    .collect(),
            ));
        }
        if needle.is_text() {
            return Ok(Block::Bool(
                (0..n)
                    .map(|i| match needle.text(i) {
                        Ok(t) => u8::from(set.text(t)),
                        Err(s) => logical_of_state(s),
                    })
                    .collect(),
            ));
        }
        match needle {
            Block::Bool(x) => Ok(Block::Bool(
                x.iter()
                    .map(|&v| match v {
                        0 | 1 => u8::from(set.bools[v as usize]),
                        v => v,
                    })
                    .collect(),
            )),
            _ => Err(RowsNotEvaluated::Internal(OperandFault::MemberOperand)),
        }
    }
}

/// Whether each cell of the numbers `needle` is one of the literals `xs`, and the places of
/// a `NaN`, which is none.
fn numbers_among(
    needle: &Block<'_, '_>,
    xs: &[Scalar],
    n: usize,
) -> Result<(Vec<u8>, Vec<u32>), RowsNotEvaluated> {
    let set = Set::of(xs);
    let (x, s) = needle.numbers(n)?;
    let mut out = x.each(n, |x| match x.is_nan() {
        true => NA,
        false => u8::from(set.number(x)),
    });
    let is_missing = |i: usize| s.as_ref().is_some_and(|s| s[i] != 0) || is_na_real(x.at(i));
    let met = settle_nan(&mut out, false, is_missing);
    Ok((overlay(out, s), met))
}

/// A block of instants of the kind `of`, where the least `i64` is missing.
fn instants<'e, 'a>(x: Vec<i64>, of: Instant) -> Block<'e, 'a> {
    let states = x.contains(&i64::MIN).then(|| {
        x.iter()
            .map(|&t| u8::from(t == i64::MIN) * MISSING)
            .collect()
    });
    Block::Time(x, states, of)
}

/// The block of the values of `a` at the places `at`, with their states.
pub(super) fn values_of<'e, 'a>(
    a: &'e Aggregated,
    at: impl Iterator<Item = usize>,
    st: States,
) -> Block<'e, 'a> {
    match &a.values {
        Values::Numbers(v) => Block::Number(Numbers::Own(at.map(|k| v[k]).collect()), st),
        Values::Times(t, of) => Block::Time(at.map(|k| t[k]).collect(), st, *of),
        Values::Logicals(v) => Block::Bool(
            at.map(|k| match a.states[k] {
                0 => u8::from(v[k]),
                s => logical_of_state(s),
            })
            .collect(),
        ),
        Values::Texts(v) => Block::Text(at.map(|k| Cow::Owned(v[k].clone())).collect(), st),
    }
}

/// The declared order of the levels of a factor whose host form encodes the labels of its
/// cells, whose codes are then in another order.
struct DeclaredOrder {
    /// The place of each level of the encoding in the declared order ([`places_in()`]).
    places: Vec<i32>,
    levels: Box<[Box<str>]>,
}

/// Whether the comparison `op` holds of two operands in the order `o`.
fn holds(op: Op, o: std::cmp::Ordering) -> bool {
    match op {
        Op::Eq => o.is_eq(),
        Op::Ne => o.is_ne(),
        Op::Lt => o.is_lt(),
        Op::Le => o.is_le(),
        Op::Gt => o.is_gt(),
        _ => o.is_ge(),
    }
}

/// The place of each of `levels`, an encoding of the labels of a column's cells, in the
/// order of the levels `declared`, from 1. A label that is none of them follows them all.
fn places_in(levels: &[Cow<'_, str>], declared: &[Box<str>]) -> Vec<i32> {
    let mut others = 0;
    let mut place = |level: &Cow<'_, str>| {
        let at = declared.iter().position(|l| **l == **level);
        at.unwrap_or_else(|| {
            others += 1;
            declared.len() + others - 1
        }) as i32
            + 1
    };
    levels.iter().map(&mut place).collect()
}

/// Whether the cells of `b` have an order: numbers, instants, the labels of a factor by
/// their codes, and a block without a value.
fn has_order(b: &Block<'_, '_>) -> bool {
    b.is_number() || b.is_time() || matches!(b, Block::Label(..) | Block::Nothing(_))
}

/// The key of cell `i` of `b`, whose cells have an order, a label by its level's place
/// among `places` or by its code, in ascending order
/// ([`crate::table::keys`]), or the state of a cell without a value.
fn order_key(b: &Block<'_, '_>, places: Option<&[i32]>, i: usize) -> Result<u64, u8> {
    match b {
        Block::Number(x, states) => match states.as_ref().map_or(0, |s| s[i]) {
            0 => Ok(double_key(x.all()[i])),
            s => Err(s),
        },
        Block::One(Scalar::Num(x)) => Ok(double_key(*x)),
        Block::Label(codes, levels) => Ok(match (level_key(codes[i], levels.len()), places) {
            (MISSING_KEY, _) | (_, None) => level_key(codes[i], levels.len()),
            (code, Some(places)) => places[code as usize - 1] as u64,
        }),
        _ => b.time(i).map(integer_key),
    }
}

/// Whether cell `i` of `b` is a number `NaN` other than R's missing double.
pub(super) fn is_nan_value(b: &Block<'_, '_>, i: usize) -> bool {
    let x = match b {
        Block::Number(x, s) if s.as_ref().is_none_or(|s| s[i] == 0) => x.all()[i],
        Block::One(Scalar::Num(x)) => *x,
        _ => return false,
    };
    x.is_nan() && !is_na_real(x)
}

/// Values of `g` places of the kind of the cells of `b`, each missing;
/// `None` for a block without a value.
fn values_like(b: &Block<'_, '_>, g: usize) -> Result<Option<Values>, MemoryRefusal> {
    Ok(Some(if let Some(of) = b.instant() {
        Values::Times(try_vec(g, i64::MIN, STATES)?, of)
    } else if b.is_text() {
        Values::Texts(try_vec(g, String::new(), STATES)?)
    } else if b.is_number() {
        Values::Numbers(try_vec(g, NA_NUMBER, STATES)?)
    } else if matches!(b, Block::Bool(_) | Block::One(Scalar::Bool(_))) {
        Values::Logicals(try_zeros(g, STATES)?)
    } else {
        return Ok(None);
    }))
}

/// Sets place `k` of `v` to cell `i` of `b`, a cell with a value.
fn put_cell(v: &mut Values, k: usize, b: &Block<'_, '_>, i: usize) -> Result<(), RowsNotEvaluated> {
    let other = || RowsNotEvaluated::Internal(OperandFault::CellKinds);
    match v {
        Values::Numbers(x) if b.is_number() => x[k] = calc::number(b, i),
        Values::Times(x, _) => x[k] = b.time(i).map_err(|_| other())?,
        Values::Texts(x) => {
            let t = b.text(i).map_err(|_| other())?;
            // The buffer of the place, kept, so that `last()` allocates once
            // for each group.
            x[k].clear();
            try_reserve_text(&mut x[k], t.len(), STATES)?;
            x[k].push_str(t);
        }
        Values::Logicals(x) => {
            x[k] = match b {
                Block::Bool(c) => c[i] == 1,
                Block::One(Scalar::Bool(t)) => *t,
                _ => return Err(other()),
            }
        }
        Values::Numbers(_) => return Err(other()),
    }
    Ok(())
}

/// The key of cell `i` of `b`, a cell with a value, among the distinct values
/// of its kind: the bits of a number, with `-0` as `0` and one `NaN`; an instant; a
/// logical; or the place of a text in `texts`, which gains each new text, or
/// the refusal of its memory.
fn distinct_key(
    b: &Block<'_, '_>,
    i: usize,
    texts: &mut hashbrown::HashMap<String, u64>,
) -> Result<u64, Box<MemoryRefusal>> {
    Ok(if b.is_text() {
        let t = b.text(i).unwrap_or_default();
        if let Some(&key) = texts.get(t) {
            return Ok(key);
        }
        let key = texts.len() as u64;
        let mut own = String::new();
        try_reserve_text(&mut own, t.len(), STATES)?;
        own.push_str(t);
        texts.insert(own, key);
        key
    } else if b.is_time() {
        b.time(i).unwrap_or(i64::MIN) as u64
    } else if b.is_number() {
        crate::hash::double_bits(calc::number(b, i))
    } else {
        match b {
            Block::Bool(c) => u64::from(c[i]),
            Block::One(Scalar::Bool(t)) => u64::from(*t),
            _ => u64::MAX,
        }
    })
}

/// The refusal of a hash of entries `T`, `held` of them, that has no room for
/// `more`.
#[cold]
fn no_room<T>(held: usize, more: usize) -> MemoryRefusal {
    MemoryRefusal::Failed {
        part: STATES,
        bytes: hash_bytes(held + more, std::mem::size_of::<T>() as u64),
    }
}

/// The values of a call for each group, as they come.
struct CallValues {
    kind: Kind,
    values: Values,
    states: Vec<u8>,
}

impl CallValues {
    fn new(kind: Kind, n: usize) -> Result<CallValues, MemoryRefusal> {
        let times = || try_vec(n, i64::MIN, STATES);
        let values = match kind {
            Kind::Logical => Values::Logicals(try_zeros(n, STATES)?),
            Kind::Integer | Kind::Double => Values::Numbers(try_vec(n, NA_NUMBER, STATES)?),
            Kind::Character => Values::Texts(try_vec(n, String::new(), STATES)?),
            Kind::Date => Values::Times(times()?, Instant::Date),
            Kind::DateTime => Values::Times(times()?, Instant::DateTime),
            Kind::Civil => Values::Times(times()?, Instant::Civil),
        };
        Ok(CallValues {
            kind,
            values,
            states: try_vec(n, MISSING, STATES)?,
        })
    }

    /// The value of group `k`; the error of a value of another kind.
    fn set(&mut self, k: usize, v: CallValue) -> Result<(), CallCause> {
        match (&mut self.values, v) {
            (_, CallValue::Missing) => return Ok(()),
            (Values::Numbers(_), CallValue::Number(n)) if is_na_real(n) => return Ok(()),
            (Values::Numbers(x), CallValue::Number(n)) => x[k] = n,
            (Values::Logicals(x), CallValue::Logical(b)) => x[k] = b,
            (Values::Texts(x), CallValue::Text(t)) => x[k] = t,
            (Values::Times(x, Instant::Date), CallValue::Date(d)) => x[k] = d,
            (Values::Times(x, Instant::DateTime), CallValue::DateTime(t)) => x[k] = t,
            (Values::Times(x, Instant::Civil), CallValue::Civil(t)) => x[k] = t,
            (_, v) => {
                return Err(CallCause::Kind {
                    given: v,
                    declared: self.kind,
                });
            }
        }
        self.states[k] = 0;
        Ok(())
    }

    fn into_aggregated(self) -> Aggregated {
        Aggregated {
            values: self.values,
            states: self.states,
            reads_nan: Vec::new(),
        }
    }
}

/// The value and the state of a group whose cells are those of `x` at `rows`, and whether
/// one that it reads is `NaN`, for `gathered_of()`, gathered in `cells`: missing, with the state
/// `MISSING`, where a cell is missing, unless `skip` leaves it out, and otherwise
/// `NaN` where a cell is a `NaN` or the numbers are too few.
fn gathered_value(
    op: Op,
    p: f64,
    skip: bool,
    x: Cells<'_>,
    rows: impl ExactSizeIterator<Item = usize>,
    cells: &mut Vec<f64>,
) -> Result<(f64, u8, bool), MemoryRefusal> {
    cells.clear();
    try_grow(cells, rows.len(), STATES)?;
    let mut nan = false;
    for r in rows {
        let v = x.at(r);
        if is_na_real(v) {
            if !skip {
                return Ok((NA_NUMBER, MISSING, nan));
            }
        } else if v.is_nan() {
            nan = true;
        } else {
            cells.push(v);
        }
    }
    if nan {
        return Ok((f64::NAN, 0, true));
    }
    Ok((gathered_of(op, p, cells), 0, false))
}

/// The median, the quantile at `p`, the standard deviation, or the variance
/// of `cells`, which it may reorder: `NaN` where `cells` is empty, and for
/// the deviation and the variance, where it holds one cell.
fn gathered_of(op: Op, p: f64, cells: &mut [f64]) -> f64 {
    if cells.is_empty() {
        return f64::NAN;
    }
    match op {
        Op::Sd => sd(cells).unwrap_or(f64::NAN),
        Op::Variance => variance(cells).unwrap_or(f64::NAN),
        Op::Quantile => quantile7(cells, p),
        _ => median(cells),
    }
}

/// The aggregates and the calls of `of` with their places, in the order of their places:
/// one within the operand of another comes before it. The compiler writes the operand of
/// `??` and of `is_finite()` in several places of the expression, with the place
/// of its aggregate in each: such an aggregate is one of the list.
pub(super) fn aggregates_of(of: &Rows) -> Vec<(usize, Found<'_>)> {
    let mut found = Vec::with_capacity(of.aggregates);
    aggregates(&of.invariant, &mut found);
    if let Some(w) = &of.when {
        aggregates(w, &mut found);
    }
    found.sort_by_key(|(at, _)| *at);
    found.dedup_by_key(|(at, _)| *at);
    found
}

/// The aggregates of `of` over one column, each as its operation, the
/// column's place among `of.cells`, and `skip`, in the order in which
/// [`Eval::with_functions`] evaluates them.
pub(super) fn column_aggregates(of: &Rows) -> Vec<(Op, usize, bool)> {
    aggregates_of(of)
        .into_iter()
        .filter_map(|(_, f)| match f {
            Found::Aggregate(op, [Expr::Cell(k)], skip) => Some((op, *k, skip)),
            _ => None,
        })
        .collect()
}

/// The aggregates of `e` outside `is.na()` that keep their missing cells,
/// each with its place and its operands, in the order of their places.
fn kept_missing<'e>(e: &'e Expr, out: &mut Vec<(usize, &'e [Expr])>) {
    match e {
        Expr::Aggregate {
            operands, at, skip, ..
        } => {
            operands.iter().for_each(|x| kept_missing(x, out));
            if !skip {
                out.push((*at, operands));
            }
        }
        Expr::Call { args, .. } => {
            for a in args {
                if let ArgValue::Cells { expr, .. } = &a.value {
                    kept_missing(expr, out);
                }
            }
        }
        Expr::If(xs) | Expr::And(xs) | Expr::Or(xs) | Expr::Op(_, xs) => {
            xs.iter().for_each(|x| kept_missing(x, out));
        }
        Expr::IsNull(x) => kept_missing(x, out),
        _ => {}
    }
}

/// The columns whose missing cell can make `e` missing in its row, each once, by
/// its place among the rule's columns, in the order it reads them: those outside
/// `is.na()`, `is.nan()`, and `is.null()`, whose value is never missing, and
/// outside the aggregates and the calls, whose value is that of every row. The rank of a
/// missing cell is missing in its row.
fn cells_kept(e: &Expr, out: &mut Vec<usize>) {
    match e {
        Expr::Aggregate {
            op: Op::Rank,
            operands,
            ..
        } => operands.iter().for_each(|x| cells_kept(x, out)),
        Expr::Cell(k) => {
            if !out.contains(k) {
                out.push(*k);
            }
        }
        Expr::If(xs) | Expr::And(xs) | Expr::Or(xs) | Expr::Op(_, xs) => {
            xs.iter().for_each(|x| cells_kept(x, out));
        }
        _ => {}
    }
}

/// Whether `e` is missing only in a row that misses a cell that it reads: a
/// logical cell, a comparison of cells and constants, and what `!`, `&&`, and
/// `||` make of these. Arithmetic is not: the difference of two infinite numbers
/// is missing.
fn missing_by_cells(e: &Expr) -> bool {
    match e {
        Expr::Cell(_) => true,
        Expr::And(xs) | Expr::Or(xs) | Expr::Op(Op::Not, xs) => xs.iter().all(missing_by_cells),
        Expr::Op(Op::Eq | Op::Ne | Op::Lt | Op::Le | Op::Gt | Op::Ge, xs) => {
            xs.iter().all(|x| matches!(x, Expr::Cell(_) | Expr::Lit(_)))
        }
        _ => false,
    }
}

/// The rows where a condition is missing, as its blocks are read.
#[derive(Default)]
struct MissingCount {
    count: u64,
    /// The first of them.
    first: u64,
    /// Each column of [`cells_kept()`], as the test whether it is missing, with
    /// its place and its number of these rows; empty until a block holds one.
    columns: Vec<(Expr, usize, u64)>,
    /// The number of the last of `columns` that test for `NaN`: those of the columns that
    /// `nan_to_missing()` reads.
    nan: usize,
    /// The test of a row for a `NaN` that a calculation gives, and its number of these rows.
    calculated: Option<(Expr, u64)>,
    /// Whether the condition reads one column, whose missing cells alone make it
    /// missing ([`missing_by_cells()`]), so that no cell is read again.
    one: bool,
}

impl MissingCount {
    /// Adds the rows of the block from `lo` where the condition of `of`, whose
    /// values are `found`, is missing.
    fn add<'a, A: Access<'a>>(
        &mut self,
        eval: &Eval<'a, A>,
        of: &Rows,
        found: &[u8],
        lo: usize,
    ) -> Result<(), RowsNotEvaluated> {
        if self.count == 0 {
            let mut cells = Vec::new();
            cells_kept(&of.invariant, &mut cells);
            self.columns = cells
                .into_iter()
                .map(|k| (Expr::IsNa(Box::new(Expr::Cell(k))), k, 0))
                .collect();
            let (mut nan, mut calculated) = (Vec::new(), Vec::new());
            cells_of_nan_to_missing(&of.invariant, &mut nan, &mut calculated);
            self.calculated = (!calculated.is_empty()).then_some((Expr::Or(calculated), 0));
            self.nan = nan.len();
            let tests = nan.into_iter();
            (self.columns).extend(tests.map(|k| (Expr::IsNan(Box::new(Expr::Cell(k))), k, 0)));
            self.one = self.columns.len() == 1
                && self.calculated.is_none()
                && missing_by_cells(&of.invariant);
        }
        let here = found.iter().filter(|&&v| v == NA).count() as u64;
        if self.count == 0 {
            let first = found.iter().position(|&v| v == NA);
            self.first = first.map_or(0, |i| (lo + i) as u64);
        }
        self.count += here;
        if self.one {
            self.columns[0].2 = self.count;
            return Ok(());
        }
        let columns = self.columns.iter_mut().map(|(test, _, n)| (test, n));
        let calculated = self.calculated.iter_mut().map(|(test, n)| (test, n));
        for (test, n) in columns.chain(calculated).filter(|_| here > 0) {
            let is_missing = eval
                .block(test, lo, lo + found.len())?
                .logicals(found.len())?;
            let both = found.iter().zip(&is_missing);
            *n += both.filter(|&(&v, &m)| v == NA && m == 1).count() as u64;
        }
        Ok(())
    }

    /// The rows, with the columns that are missing in one of them.
    fn rows(self, of: &Rows) -> Option<MissingRows> {
        let named = |columns: &[(Expr, usize, u64)]| {
            (columns.iter().filter(|(_, _, n)| *n > 0))
                .map(|(_, k, n)| (of.cells[*k].name.to_string(), *n))
                .collect()
        };
        let (missing, nan) = self.columns.split_at(self.columns.len() - self.nan);
        (self.count > 0).then(|| MissingRows {
            count: self.count,
            first: self.first,
            columns: named(missing),
            nan: named(nan),
            calculated_nan: self.calculated.as_ref().map_or(0, |(_, n)| *n),
        })
    }
}

/// The columns whose cells `nan_to_missing()` takes in `e` outside its aggregates and the
/// tests of a missing value, each once, by its place among the rule's columns, and in
/// `calculated`, for each calculation that it takes, the test of a `NaN` of cells that are
/// none.
fn cells_of_nan_to_missing(e: &Expr, out: &mut Vec<usize>, calculated: &mut Vec<Expr>) {
    match e {
        Expr::Op(Op::NanToMissing, xs) => {
            for x in xs {
                let mut cells = Vec::new();
                cells_kept(x, &mut cells);
                if !matches!(x, Expr::Cell(_)) {
                    let given = |k: &usize| {
                        let is_nan = Expr::IsNan(Box::new(Expr::Cell(*k)));
                        Expr::Op(Op::Not, vec![is_nan])
                    };
                    let mut tests = vec![Expr::IsNan(Box::new(x.clone()))];
                    tests.extend(cells.iter().map(given));
                    calculated.push(Expr::And(tests));
                }
                for k in cells {
                    if !out.contains(&k) {
                        out.push(k);
                    }
                }
            }
        }
        Expr::Op(_, xs) | Expr::And(xs) | Expr::Or(xs) | Expr::If(xs) => {
            xs.iter()
                .for_each(|x| cells_of_nan_to_missing(x, out, calculated));
        }
        _ => {}
    }
}

/// The columns that `e` reads, each once, by its place among the rule's
/// columns, in the order it reads them.
fn cells_of(e: &Expr, out: &mut Vec<usize>) {
    match e {
        Expr::Cell(k) => {
            if !out.contains(k) {
                out.push(*k);
            }
        }
        Expr::Aggregate { operands: xs, .. }
        | Expr::If(xs)
        | Expr::And(xs)
        | Expr::Or(xs)
        | Expr::Op(_, xs) => xs.iter().for_each(|x| cells_of(x, out)),
        Expr::IsNa(x) | Expr::IsNan(x) | Expr::IsNull(x) => cells_of(x, out),
        _ => {}
    }
}

/// The aggregates and calls of `e`, with their places.
fn aggregates<'e>(e: &'e Expr, out: &mut Vec<(usize, Found<'e>)>) {
    match e {
        Expr::Aggregate {
            op,
            operands,
            at,
            skip,
        } => {
            operands.iter().for_each(|x| aggregates(x, out));
            out.push((*at, Found::Aggregate(*op, operands, *skip)));
        }
        Expr::Call {
            function,
            args,
            kind,
            at,
            ..
        } => {
            for a in args {
                if let ArgValue::Cells { expr, .. } = &a.value {
                    aggregates(expr, out);
                }
            }
            out.push((*at, Found::Call(function, args, *kind)));
        }
        Expr::If(xs) | Expr::And(xs) | Expr::Or(xs) | Expr::Op(_, xs) => {
            xs.iter().for_each(|x| aggregates(x, out));
        }
        Expr::IsNa(x) | Expr::IsNan(x) | Expr::IsNull(x) => aggregates(x, out),
        _ => {}
    }
}

/// Adds cell `i` of an operand of `concat()` to the string of its row, as text: a
/// number by its shortest text, and an instant in ISO 8601. The inner `Err` is the
/// state of a cell without a value.
fn append(to: &mut Written, b: &Block<'_, '_>, i: usize) -> Result<Result<(), u8>, MemoryRefusal> {
    let x = match b {
        Block::Number(x, s) => match s.as_ref().map_or(0, |s| s[i]) {
            0 => x.all()[i],
            s => return Ok(Err(s)),
        },
        Block::One(Scalar::Num(x)) => *x,
        b => {
            if let Some(of) = b.instant() {
                return match b.time(i) {
                    Ok(t) => to.push_str(&of.text(t)).map(Ok),
                    Err(s) => Ok(Err(s)),
                };
            }
            return match b.text(i) {
                Ok(text) => to.push_str(text).map(Ok),
                Err(s) => Ok(Err(s)),
            };
        }
    };
    match is_na_real(x) {
        true => Ok(Err(MISSING)),
        false => to.push_str(&number_text(x)).map(Ok),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::access::Json;
    use serde_json::json;

    /// The table `T` of the columns `a`, an integer, and `b`, a character, and
    /// a value of it with the extra column `c` of doubles.
    fn def() -> TableDef {
        let column = |n: &str, kind: &str| json!({"name": n, "type": {"kind": kind}});
        crate::ir::json::test_support::from_value(
            json!({"name": "T", "version": 1, "open": true, "columns": [
                column("a", "integer"), column("b", "character")
            ]}),
            &crate::rules::NoLookup,
        )
        .unwrap()
    }

    #[test]
    fn a_scope_by_name_reads_the_whole_table_only_for_another_name() {
        let (t, v) = (
            def(),
            json!({"$length": 2, "a": [2, 1], "b": ["x", "y"], "c": [0.5, 1.5]}),
        );
        let x = Json::new(&v);
        let whole = x.table(&t.columns, t.open).unwrap();
        let meta = x.table_metadata(&t.columns, &whole).unwrap();
        let held = Held::new(&t.columns, x, &whole, &meta);
        let named = Named::new(&t.columns, t.open, x, &["c", "a"]).unwrap();
        assert_eq!(named.rows(), 2);
        // A listed name reads no other column, whether declared or extra.
        for n in ["c", "a"] {
            assert_eq!(named.column(n), held.column(n));
        }
        assert!(named.held_zone("c").is_none());
        assert!(named.whole.get().is_none());
        // Another name, and every name, read the whole table once.
        assert_eq!(named.column("b"), held.column("b"));
        assert_eq!(named.column("z"), None);
        assert!(named.whole.get().is_some());
        assert_eq!(named.names().collect::<Vec<_>>(), ["a", "b", "c"]);
    }

    #[test]
    fn a_scope_by_name_finds_each_of_many_names_by_its_index() {
        let (t, v) = (
            def(),
            json!({"$length": 2, "a": [2, 1], "b": ["x", "y"], "c": [0.5, 1.5]}),
        );
        let x = Json::new(&v);
        let whole = x.table(&t.columns, t.open).unwrap();
        let meta = x.table_metadata(&t.columns, &whole).unwrap();
        let held = Held::new(&t.columns, x, &whole, &meta);
        // More names than `SCAN_LEN`, which the index hashes.
        let more: Vec<String> = (0..crate::name_index::SCAN_LEN)
            .map(|i| format!("z{i}"))
            .collect();
        let mut names: Vec<&str> = more.iter().map(String::as_str).collect();
        names.extend(["c", "a"]);
        let named = Named::new(&t.columns, t.open, x, &names).unwrap();
        for n in ["a", "c", "a", "c"] {
            assert_eq!(named.column(n), held.column(n));
        }
        assert_eq!(named.column("z3"), None);
        assert!(named.whole.get().is_none());
    }
}
