//! Where an operation of a computed column gives `NaN` of operands that are not, and why.
//!
//! An evaluation computes its blocks without a record of causes. Only a block whose result
//! holds a `NaN`, or a missing cell that can come of one, is evaluated a second time, over
//! the values of the aggregates and of the calls that the evaluation holds, so that no
//! function runs twice. In this evaluation ([`OnNan::Traces`]) the cause of a `NaN` is the
//! state of its cell: `if` drops that of a branch that a row does not take, `&&` and `||`
//! that of an operand which another one decides, and `is_nan()` and `is_missing()` read
//! `NaN` as a value.

use std::ops::Range;
use std::sync::Arc;
use std::sync::atomic::Ordering;

use super::calc::{self, Data, NanEffect};
use super::compile::{ArgValue, Expr, Op, Rows};
use super::eval::Scalar;
use super::parallel::STATES;
use super::rows::{
    BLOCK, Block, Eval, Found, INFINITE_STATE, MISSING, OnNan, RowError, RowsNotEvaluated, Values,
    aggregates, is_nan_value, values_of,
};
use crate::access::{Access, is_na_real};
use crate::memory::try_zeros;

/// Whether an operation of `e` can give `NaN` of operands that are not, in a value of `e`.
pub(super) fn can_be_nan(e: &Expr) -> bool {
    has(e, &|op, n| {
        has_fault(op)
            || matches!(op, Op::Add | Op::Sub | Op::Mul) && n > 1
            || takes_infinite_cells(op)
    })
}

/// Whether `e` can be missing where a division, a root, a logarithm, or a power in it gives
/// `NaN`, as a comparison is. A sum of infinite values is left out: a missing cell is
/// frequent, and each comparison of a sum would be read again for it.
pub(super) fn is_missing_by_nan(e: &Expr) -> bool {
    let of_nan = |xs: &[Expr]| xs.iter().any(|x| has(x, &|op, _| has_fault(op)));
    match e {
        Expr::Op(op, xs) => (!is_of_numbers(*op) && of_nan(xs)) || xs.iter().any(is_missing_by_nan),
        Expr::If(xs) | Expr::And(xs) | Expr::Or(xs) => xs.iter().any(is_missing_by_nan),
        Expr::Aggregate { op, operands, .. } => {
            (!is_of_numbers(*op) && of_nan(operands)) || operands.iter().any(is_missing_by_nan)
        }
        _ => false,
    }
}

/// Whether one of `operands`, those of a comparison, holds an operation on the result of
/// another, and whether the result of every operation in them is `NaN` where an operand is
/// `NaN`, so that the comparison is missing there.
pub(super) fn passes_nan_on(operands: &[Expr]) -> (bool, bool) {
    fn passes(e: &Expr) -> bool {
        match e {
            Expr::Op(op, xs) => {
                let is_passed = match op {
                    Op::Add | Op::Sub | Op::Mul | Op::Div | Op::FloorDiv | Op::FloorMod => true,
                    Op::Sqrt | Op::Log | Op::Log2 | Op::Log10 | Op::Log1p | Op::Exp => true,
                    Op::Abs | Op::Floor | Op::Ceiling | Op::Trunc | Op::Round => true,
                    // `NaN ^ 0` is 1.
                    Op::Pow => matches!(xs[1], Expr::Lit(Scalar::Num(k)) if k != 0.0),
                    _ => false,
                };
                is_passed && xs.iter().all(passes)
            }
            Expr::Lit(_) | Expr::Cell(_) | Expr::Aggregate { .. } => true,
            _ => false,
        }
    }
    let is_op = |e: &Expr| matches!(e, Expr::Op(..));
    let is_nested = |e: &Expr| match e {
        Expr::Op(_, xs) => xs.len() > 2 || xs.iter().any(is_op),
        _ => false,
    };
    let is_calculated = operands.iter().any(is_op);
    (
        operands.iter().all(is_op) || operands.iter().any(is_nested),
        is_calculated && operands.iter().all(passes),
    )
}

/// Whether comparisons whose operands pass a `NaN` on are the only operations of `e` that a
/// `NaN` makes missing.
fn is_by_comparison(e: &Expr) -> bool {
    match e {
        _ if !is_missing_by_nan(e) => true,
        Expr::Op(Op::Eq | Op::Ne | Op::Lt | Op::Le | Op::Gt | Op::Ge, xs) => passes_nan_on(xs).1,
        Expr::Op(op, xs) => *op == Op::Not && xs.iter().all(is_by_comparison),
        Expr::If(xs) | Expr::And(xs) | Expr::Or(xs) => xs.iter().all(is_by_comparison),
        _ => false,
    }
}

/// Whether `test` holds for an operation of `e`, with the number of its operands, whose
/// result reaches the value of `e`.
fn has(e: &Expr, test: &dyn Fn(Op, usize) -> bool) -> bool {
    let any = |xs: &[Expr]| xs.iter().any(|x| has(x, test));
    match e {
        Expr::Op(op, xs) => test(*op, xs.len()) || any(xs),
        Expr::Aggregate { op, operands, .. } => test(*op, operands.len()) || any(operands),
        Expr::If(xs) | Expr::And(xs) | Expr::Or(xs) => any(xs),
        Expr::Call { .. } => cells_given(e).iter().any(|x| has(x, test)),
        _ => false,
    }
}

/// Whether `op` has no result for some finite numbers.
fn has_fault(op: Op) -> bool {
    matches!(
        op,
        Op::Div
            | Op::FloorDiv
            | Op::FloorMod
            | Op::Sqrt
            | Op::Log
            | Op::Log2
            | Op::Log10
            | Op::Log1p
            | Op::Pow
    )
}

/// Whether the aggregate `op` can be `NaN` over infinite cells.
fn takes_infinite_cells(op: Op) -> bool {
    matches!(
        op,
        Op::Sum | Op::Mean | Op::Median | Op::Sd | Op::Variance | Op::Quantile
    )
}

/// Whether `op` of a `NaN` is `NaN`, and no missing value.
fn is_of_numbers(op: Op) -> bool {
    has_fault(op)
        || takes_infinite_cells(op)
        || matches!(
            op,
            Op::Add
                | Op::Sub
                | Op::Mul
                | Op::Min
                | Op::Max
                | Op::Abs
                | Op::Sign
                | Op::Floor
                | Op::Ceiling
                | Op::Trunc
                | Op::Round
                | Op::Exp
                | Op::AsDouble
                | Op::First
                | Op::Last
                | Op::Rank
                | Op::Cor
        )
}

/// The operands of an aggregate, or the calculations whose cells a call takes.
fn cells_given(e: &Expr) -> Vec<&Expr> {
    match e {
        Expr::Aggregate { operands, .. } => operands.iter().collect(),
        Expr::Call { args, .. } => (args.iter())
            .filter_map(|a| match &a.value {
                ArgValue::Cells { expr, .. } => Some(expr),
                _ => None,
            })
            .collect(),
        _ => Vec::new(),
    }
}

impl<'a, A: Access<'a>> Eval<'a, A> {
    /// The cells of the row `row` that `of` reads and that are infinite, by their columns.
    pub(super) fn infinite_cells(&self, of: &Rows, row: usize) -> Vec<(String, f64)> {
        let cell = |(k, c): (usize, &super::compile::Cell)| {
            let cell = Expr::Cell(k);
            let block = self.block(&cell, row, row + 1).ok()?;
            match block.scalar()? {
                Scalar::Num(x) if x.is_infinite() => Some((c.name.to_string(), x)),
                _ => None,
            }
        };
        of.cells.iter().enumerate().filter_map(cell).collect()
    }

    /// Whether a missing cell of `e`, whose blocks are evaluated, can come of a `NaN`. The
    /// comparisons of an evaluation tell it where they alone turn a `NaN` into a missing
    /// value, so that missing cells of a column cost no second evaluation.
    pub(super) fn lacks_by_nan(&self, e: &Expr) -> bool {
        is_missing_by_nan(e) && (self.lacks_by_nan.load(Ordering::Relaxed) || !is_by_comparison(e))
    }

    /// What `f` gives where operations on numbers do `on_nan`.
    fn with_mode<T>(&self, on_nan: OnNan, f: impl FnOnce() -> T) -> T {
        let before = self.on_nan.replace(on_nan);
        let made = f();
        self.on_nan.set(before);
        made
    }

    /// The cells of `e`, the operand of `is_missing()` or `is_nan()`, which read a `NaN` as
    /// a value where causes are traced.
    pub(super) fn tested<'e>(
        &'e self,
        e: &'e Expr,
        lo: usize,
        hi: usize,
    ) -> Result<Block<'e, 'a>, RowsNotEvaluated> {
        match self.on_nan.get() {
            OnNan::Traces => self.with_mode(OnNan::Computes, || self.block(e, lo, hi)),
            _ => self.block(e, lo, hi),
        }
    }

    /// Adds to `found` the rows of `rows` for which `lacks` holds and an operation of `e`
    /// gives `NaN`.
    pub(super) fn nan_among(
        &self,
        e: &Expr,
        rows: Range<usize>,
        lacks: impl Fn(usize) -> bool,
        found: &mut Option<RowError>,
    ) -> Result<(), RowsNotEvaluated> {
        self.with_mode(OnNan::Traces, || {
            for lo in rows.clone().step_by(BLOCK) {
                let hi = (lo + BLOCK).min(rows.end);
                // The rows from the first that lacks a value to the last.
                let Some(first) = (lo..hi).find(|&row| lacks(row)) else {
                    continue;
                };
                let hi = 1 + (first..hi).rfind(|&row| lacks(row)).unwrap_or(first);
                let lo = first;
                crate::progress::tick_block();
                let b = self.block(e, lo, hi)?;
                for row in (lo..hi).filter(|&row| lacks(row)) {
                    let s = calc::cell_state(&b, row - lo);
                    if s > MISSING {
                        calc::note_error(found, row, s);
                    }
                }
            }
            Ok(())
        })
    }

    /// Where an operation of `e` gives `NaN` in the column `cells` of its values, with what
    /// the first of these cells is; `has_nan` states whether one is `NaN`.
    pub(super) fn nan_in_doubles(
        &self,
        e: &Expr,
        cells: &[f64],
        has_nan: bool,
    ) -> Result<Option<(NanEffect, RowError)>, RowsNotEvaluated> {
        let missing_by_nan = self.lacks_by_nan(e);
        if !(has_nan && can_be_nan(e) || missing_by_nan) {
            return Ok(None);
        }
        let mut found = None;
        let lacks = |i: usize| cells[i].is_nan() && (missing_by_nan || !is_na_real(cells[i]));
        self.nan_among(e, 0..cells.len(), lacks, &mut found)?;
        Ok(found.map(|found| match is_na_real(cells[found.row]) {
            true => (NanEffect::Missing, found),
            false => (NanEffect::Nan, found),
        }))
    }

    /// [`Eval::nan_among()`] over the missing cells of a column. A pass over the cells of a
    /// block, which the compiler vectorizes, finds the blocks that hold one.
    fn nan_among_missing<T>(
        &self,
        e: &Expr,
        cells: &[Option<T>],
        found: &mut Option<RowError>,
    ) -> Result<(), RowsNotEvaluated> {
        for (k, block) in cells.chunks(BLOCK).enumerate() {
            if block.iter().fold(false, |any, x| any | x.is_none()) {
                let lo = k * BLOCK;
                let lacks = |i: usize| cells[i].is_none();
                self.nan_among(e, lo..lo + block.len(), lacks, found)?;
            }
        }
        Ok(())
    }

    /// [`Eval::nan_in_doubles()`] in a column of any kind.
    pub(super) fn nan_in(
        &self,
        e: &Expr,
        data: &Data,
    ) -> Result<Option<(NanEffect, RowError)>, RowsNotEvaluated> {
        if let Data::Double(cells) = data {
            return self.nan_in_doubles(e, cells, true);
        }
        if !self.lacks_by_nan(e) {
            return Ok(None);
        }
        let mut found = None;
        match data {
            Data::Double(_) => unreachable!("returned above"),
            Data::Logical(x) => self.nan_among_missing(e, x, &mut found),
            Data::Integer(x) => self.nan_among_missing(e, x, &mut found),
            Data::Character(x) => self.nan_among_missing(e, x, &mut found),
            Data::Date(x) | Data::DateTime(x) | Data::Civil(x) => {
                self.nan_among_missing(e, x, &mut found)
            }
        }?;
        Ok(found.map(|found| (NanEffect::Missing, found)))
    }

    /// The rows that an aggregate of `of` leaves out, since an operation of its operand gives
    /// `NaN` in them: those of the first aggregate with such a row.
    pub(super) fn left_out_as_nan(&self, of: &Rows) -> Result<Option<RowError>, RowsNotEvaluated> {
        if self.skipping.is_empty() {
            return Ok(None);
        }
        let mut found = Vec::new();
        aggregates(&of.invariant, &mut found);
        for (at, f) in found {
            let Found::Aggregate(_, operands, _) = f else {
                continue;
            };
            if !self.skipping.contains(&at) {
                continue;
            }
            let states = self.states_of_rows(&operands.iter().collect::<Vec<_>>())?;
            let mut left_out = None;
            for (row, &s) in states.iter().enumerate().filter(|(_, s)| **s > MISSING) {
                calc::note_error(&mut left_out, row, s);
            }
            if left_out.is_some() {
                return Ok(left_out);
            }
        }
        Ok(None)
    }

    /// For each row of the table, the cause of a `NaN` in a cell of `operands` as a state,
    /// `MISSING` for a `NaN` that the table holds, and 0 for a row without one.
    fn states_of_rows(&self, operands: &[&Expr]) -> Result<Vec<u8>, RowsNotEvaluated> {
        let mut states: Vec<u8> = try_zeros(self.rows, STATES)?;
        let over_groups = self.over_groups.replace(false);
        let made = self.with_mode(OnNan::Traces, || {
            for e in operands {
                for lo in (0..self.rows).step_by(BLOCK) {
                    crate::progress::tick_block();
                    let hi = (lo + BLOCK).min(self.rows);
                    let b = self.block(e, lo, hi)?;
                    for (i, state) in states[lo..hi].iter_mut().enumerate() {
                        *state = (*state).max(match calc::cell_state(&b, i) {
                            s if s > MISSING => s,
                            _ => u8::from(is_nan_value(&b, i)) * MISSING,
                        });
                    }
                }
            }
            Ok(())
        });
        self.over_groups.set(over_groups);
        made.map(|()| states)
    }

    /// For each group, the cause of a `NaN` that the aggregate or the call `e` at the place
    /// `at` reads, as a state, and 0 for a group without one: that of the first row, or for
    /// `first()` and `last()` of the row that gives the value.
    fn causes_of(&self, e: &Expr, at: usize) -> Result<Arc<[u8]>, RowsNotEvaluated> {
        if let Some(known) = self.causes.borrow().get(&at) {
            return Ok(known.clone());
        }
        let op = match e {
            Expr::Aggregate { op, .. } => Some(*op),
            _ => None,
        };
        let rows = self.states_of_rows(&cells_given(e))?;
        let mut causes: Vec<u8> = try_zeros(self.group_count(), STATES)?;
        let mut is_met: Vec<bool> = try_zeros(self.group_count(), STATES)?;
        for (row, &s) in rows.iter().enumerate() {
            let k = self.groups.as_ref().map_or(0, |g| g.ids[row] as usize);
            match op {
                Some(Op::First) if is_met[k] => {}
                Some(Op::First | Op::Last) => causes[k] = s,
                _ if causes[k] <= MISSING => causes[k] = causes[k].max(s),
                _ => {}
            }
            is_met[k] = true;
        }
        // A `NaN` of cells that are none follows from infinite ones.
        let of_infinite = op.is_some_and(takes_infinite_cells);
        for s in &mut causes {
            *s = match *s {
                0 if of_infinite => INFINITE_STATE,
                s if s <= MISSING => 0,
                s => s,
            };
        }
        let causes: Arc<[u8]> = causes.into();
        self.causes.borrow_mut().insert(at, causes.clone());
        Ok(causes)
    }

    /// The cells of the aggregate or the call `e` at the place `at` in the rows `lo..hi`,
    /// where a `NaN` or a missing value has the state of its cause.
    pub(super) fn traced<'e>(
        &'e self,
        e: &'e Expr,
        at: usize,
        lo: usize,
        hi: usize,
    ) -> Result<Block<'e, 'a>, RowsNotEvaluated> {
        let of = &self.aggregates[at];
        let lacks = |k: usize| match &of.values {
            Values::Numbers(x) if of.states[k] == 0 => x[k].is_nan(),
            _ => of.states[k] == MISSING,
        };
        let by_row = matches!(
            e,
            Expr::Aggregate {
                op: Op::Rank | Op::RowNumber,
                ..
            }
        );
        let place = |row: usize| match &self.groups {
            _ if by_row || self.over_groups.get() => row,
            None => 0,
            Some(g) => g.ids[row] as usize,
        };
        let places: Vec<usize> = (lo..hi).map(place).collect();
        let mut states: Vec<u8> = places.iter().map(|&k| of.states[k]).collect();
        if places.iter().any(|&k| lacks(k)) {
            let mut mark = |cause: &dyn Fn(usize) -> u8| {
                for (i, s) in states
                    .iter_mut()
                    .enumerate()
                    .filter(|(i, _)| lacks(places[*i]))
                {
                    *s = (*s).max(cause(i));
                }
            };
            if let (true, [x]) = (by_row, &cells_given(e)[..]) {
                let b = self.block(x, lo, hi)?;
                mark(&|i| match calc::cell_state(&b, i) {
                    s if s > MISSING => s,
                    _ => 0,
                });
            } else if !by_row {
                let causes = self.causes_of(e, at)?;
                mark(&|i| causes[places[i]]);
            }
        }
        Ok(values_of(of, places.into_iter(), Some(states)))
    }
}
