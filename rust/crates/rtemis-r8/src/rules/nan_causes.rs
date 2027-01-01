//! Where an operation of a computed column gives `NaN` of operands that are not, and why.
//!
//! An evaluation computes its blocks without a record of causes. Only a block whose result
//! holds a `NaN` is evaluated a second time, over
//! the values of the aggregates and of the calls that the evaluation holds, so that no
//! function runs twice. In this evaluation ([`OnNan::Traces`]) the cause of a `NaN` is the
//! state of its cell: `if` drops that of a branch that a row does not take, `&&` and `||`
//! that of an operand which another one decides, and `is_nan()` and `is_missing()` read
//! `NaN` as a value, as a comparison does.
//!
//! A comparison with `NaN` is false, and one by `!=` true. An evaluation that met one is
//! evaluated a second time as well ([`OnNan::Compares`]), in which the answer of the
//! comparison is a state, so that the places are those whose value it decides.

use std::ops::Range;
use std::sync::Arc;
use std::sync::atomic::Ordering;

use super::Undefined;
use super::calc;
use super::compile::{ArgValue, CallArg, Expr, Op, Rows};
use super::eval::Scalar;
use super::parallel::STATES;
use super::rows::{
    BLOCK, Block, Eval, Found, INFINITE_STATE, MISSING, NAN_STATE, OnNan, RowError,
    RowsNotEvaluated, Values, aggregates_of, is_nan_value, logical_of_state, state_of_cause,
    values_of,
};
use crate::access::{Access, is_na_real};
use crate::memory::{try_collect, try_vec, try_zeros};

/// Whether an operation of `e` can give `NaN` of operands that are not, in a value of `e`.
pub(super) fn can_be_nan(e: &Expr) -> bool {
    has(e, &|op, n| {
        has_fault(op)
            || matches!(op, Op::Add | Op::Sub | Op::Mul) && n > 1
            || of_numbers(op).is_some()
    })
}

/// Whether one of `operands`, those of a comparison, holds an operation on the result of
/// another, and whether the result of every operation in them is `NaN` where an operand is
/// `NaN`, so that the comparison meets it.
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

/// Whether `e` is a comparison whose operands hold none.
fn is_one_comparison(e: &Expr) -> bool {
    fn compares(op: &Op) -> bool {
        use Op::{Eq, Ge, Gt, In, Le, Lt, Ne};
        matches!(op, Eq | Ne | Lt | Le | Gt | Ge | In)
    }
    fn has_none(e: &Expr) -> bool {
        match e {
            // The value of an aggregate is known before the rows are evaluated.
            Expr::Cell(_) | Expr::Lit(_) | Expr::Aggregate { .. } => true,
            Expr::Op(op, xs) => !compares(op) && xs.iter().all(has_none),
            _ => false,
        }
    }
    matches!(e, Expr::Op(op, xs) if compares(op) && xs.iter().all(has_none))
}

/// Whether `test` holds for an operation of `e`, with the number of its operands, whose
/// result reaches the value of `e`.
fn has(e: &Expr, test: &dyn Fn(Op, usize) -> bool) -> bool {
    let any = |xs: &[Expr]| xs.iter().any(|x| has(x, test));
    match e {
        Expr::Op(Op::NanToMissing, _) => false,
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

/// The fewest numbers of which the aggregate `op` has a result, and why it is `NaN` of
/// fewer; `None` for an operation that is `NaN` only where an operand is.
fn of_numbers(op: Op) -> Option<(usize, Undefined)> {
    Some(match op {
        Op::Sum => (0, Undefined::NoNumbers),
        Op::Mean | Op::Median | Op::Quantile => (1, Undefined::NoNumbers),
        Op::Sd | Op::Variance => (2, Undefined::TooFewNumbers),
        Op::Cor => (2, Undefined::NoCorrelation),
        _ => return None,
    })
}

/// The operands of an aggregate, or the calculations whose cells a call takes.
fn cells_given(e: &Expr) -> Vec<&Expr> {
    match e {
        Expr::Aggregate { operands, .. } => operands.iter().collect(),
        Expr::Call { args, .. } => cells_of_args(args),
        _ => Vec::new(),
    }
}

/// The calculations among the arguments of a call.
fn cells_of_args(args: &[CallArg]) -> Vec<&Expr> {
    let cells = args.iter().filter_map(|a| match &a.value {
        ArgValue::Cells { expr, .. } => Some(expr),
        _ => None,
    });
    cells.collect()
}

/// The state of a row that an aggregate with `skip_missing` leaves out, above every other.
const LEFT_OUT: u8 = u8::MAX;

/// For each aggregate and call by its place, whether each group reads its value; empty for
/// one that no group reads.
type GroupsRead = Vec<Vec<bool>>;

/// What the cells hold that an aggregate reads of a row.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Held {
    /// Finite numbers, or cells of another kind.
    Finite,
    /// An infinite number.
    Infinite,
    /// A missing cell or a `NaN`.
    Nothing,
}

/// Where a comparison with `NaN` decides a value: it is false, and one by `!=` true.
#[derive(Debug, Clone, PartialEq)]
pub struct ComparedNan {
    /// Whether the places are groups of rows, and not rows.
    pub by_group: bool,
    /// The first place, from 0.
    pub first: usize,
    /// The number of these places.
    pub count: usize,
    /// The number of places read.
    pub of: usize,
    /// Why the first is `NaN`; `None` for a `NaN` that the table holds.
    pub cause: Option<Undefined>,
}

impl ComparedNan {
    /// No place of `of` rows.
    pub(super) fn of(of: usize) -> ComparedNan {
        ComparedNan {
            by_group: false,
            first: 0,
            count: 0,
            of,
            cause: None,
        }
    }

    fn add(&mut self, place: usize, cause: Option<Undefined>) {
        if self.count == 0 {
            (self.first, self.cause) = (place, cause);
        }
        self.count += 1;
    }

    /// The places of one condition over the rows of both, each of another part of them.
    pub fn joined(self, more: ComparedNan) -> ComparedNan {
        let first = if self.count > 0 { &self } else { &more };
        ComparedNan {
            first: first.first,
            cause: first.cause,
            by_group: self.by_group,
            count: self.count + more.count,
            of: self.of + more.of,
        }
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

    /// What `f` gives where operations on numbers do `on_nan`.
    pub(super) fn with_mode<T>(&self, on_nan: OnNan, f: impl FnOnce() -> T) -> T {
        let before = self.on_nan.replace(on_nan);
        let made = f();
        self.on_nan.set(before);
        made
    }

    /// The cells of `e`, the operand of `is_missing()`, `is_nan()`, or `nan_to_missing()`,
    /// which ask for the answer of a calculation without one: a `NaN` is a value, in a rule
    /// and where causes are traced too.
    pub(super) fn tested<'e>(
        &'e self,
        e: &'e Expr,
        lo: usize,
        hi: usize,
    ) -> Result<Block<'e, 'a>, RowsNotEvaluated> {
        match self.on_nan.get() {
            OnNan::Refuses | OnNan::Traces => {
                self.with_mode(OnNan::Computes, || self.block(e, lo, hi))
            }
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

    /// Where an operation of `e` gives `NaN` in the column `cells` of its values;
    /// `has_nan` states whether one is `NaN`.
    pub(super) fn nan_in_doubles(
        &self,
        e: &Expr,
        cells: &[f64],
        has_nan: bool,
    ) -> Result<Option<RowError>, RowsNotEvaluated> {
        if !(has_nan && can_be_nan(e)) {
            return Ok(None);
        }
        let mut found = None;
        let lacks = |i: usize| cells[i].is_nan() && !is_na_real(cells[i]);
        self.nan_among(e, 0..cells.len(), lacks, &mut found)?;
        Ok(found)
    }

    /// Where a comparison with `NaN` decides the values of `of`, the rows or groups `0..n`:
    /// the places of the expression itself, and the rows of each of its aggregates and calls
    /// whose operands hold such a comparison. Empty where no comparison met a `NaN`.
    pub(super) fn compared_with_nan(
        &self,
        of: &Rows,
        n: usize,
    ) -> Result<Vec<ComparedNan>, RowsNotEvaluated> {
        if !self.compares_nan.load(Ordering::Relaxed) {
            return Ok(Vec::new());
        }
        let mut places = ComparedNan {
            by_group: self.over_groups.get(),
            ..ComparedNan::of(n)
        };
        self.with_mode(OnNan::Compares, || {
            self.add_compared(&[&of.invariant], 0..n, &|_| true, &mut places)
        })?;
        let mut found = self.compared_in_operands(of, n)?;
        if places.count > 0 {
            found.insert(0, places);
        }
        Ok(found)
    }

    /// [`Eval::compared_with_nan()`] of the operands of the aggregates and the calls alone,
    /// of those whose value the rows or groups `0..n` read.
    pub(super) fn compared_in_operands(
        &self,
        of: &Rows,
        n: usize,
    ) -> Result<Vec<ComparedNan>, RowsNotEvaluated> {
        let mut read: GroupsRead = vec![Vec::new(); of.aggregates];
        self.with_mode(OnNan::Computes, || {
            for lo in (0..n).step_by(BLOCK) {
                let hi = (lo + BLOCK).min(n);
                self.add_read(&of.invariant, lo, &vec![true; hi - lo], &mut read)?;
            }
            Ok::<(), RowsNotEvaluated>(())
        })?;
        let over_groups = self.over_groups.replace(false);
        let made = self.compared_in_those_read(of, read);
        self.over_groups.set(over_groups);
        made
    }

    /// The group of the row `row`, or `row` itself where the evaluation is over the groups.
    fn group_at(&self, row: usize) -> usize {
        match &self.groups {
            _ if self.over_groups.get() => row,
            None => 0,
            Some(g) => g.ids[row] as usize,
        }
    }

    /// [`Eval::compared_in_operands()`] of the aggregates and the calls that `read` marks,
    /// each over the rows of the groups that read it, and of those that their operands read.
    fn compared_in_those_read(
        &self,
        of: &Rows,
        mut read: GroupsRead,
    ) -> Result<Vec<ComparedNan>, RowsNotEvaluated> {
        let mut found = Vec::new();
        // An aggregate within the operand of another has a place before it.
        for (at, f) in aggregates_of(of).into_iter().rev() {
            let groups = std::mem::take(&mut read[at]);
            if groups.is_empty() {
                continue;
            }
            let operands: Vec<&Expr> = match f {
                Found::Aggregate(_, operands, _) => operands.iter().collect(),
                Found::Call(_, args, _) => cells_of_args(args),
            };
            let giving = match f {
                Found::Aggregate(op @ (Op::First | Op::Last), [x], skip) => {
                    Some(self.rows_giving(op, x, skip)?)
                }
                _ => None,
            };
            let is_read = |row: usize| {
                let group = self.group_at(row);
                groups[group] && giving.as_ref().is_none_or(|of| of[group] == row)
            };
            let mut places = ComparedNan::of(self.rows);
            self.with_mode(OnNan::Compares, || {
                self.add_compared(&operands, 0..self.rows, &is_read, &mut places)
            })?;
            if places.count > 0 {
                found.push(places);
            }
            self.with_mode(OnNan::Computes, || {
                for lo in (0..self.rows).step_by(BLOCK) {
                    let hi = (lo + BLOCK).min(self.rows);
                    let reads: Vec<bool> = (lo..hi).map(is_read).collect();
                    for x in &operands {
                        self.add_read(x, lo, &reads, &mut read)?;
                    }
                }
                Ok::<(), RowsNotEvaluated>(())
            })?;
        }
        found.reverse();
        Ok(found)
    }

    /// For each group, the row that gives the value of `first()`, or of `last()`, of `x`,
    /// as `op` states: of the rows with a value where `skip`. A group without such a row has
    /// `usize::MAX`.
    fn rows_giving(&self, op: Op, x: &Expr, skip: bool) -> Result<Vec<usize>, RowsNotEvaluated> {
        let mut giving: Vec<usize> = try_vec(self.group_count(), usize::MAX, STATES)?;
        self.with_mode(OnNan::Computes, || {
            for lo in (0..self.rows).step_by(BLOCK) {
                let hi = (lo + BLOCK).min(self.rows);
                let b = self.block(x, lo, hi)?;
                for row in lo..hi {
                    let of = &mut giving[self.group_at(row)];
                    if (op == Op::Last || *of == usize::MAX)
                        && !(skip && calc::cell_state(&b, row - lo) == MISSING)
                    {
                        *of = row;
                    }
                }
            }
            Ok(giving)
        })
    }

    /// Marks in `read` the groups in which a row reads the value of each aggregate and call
    /// of `e`, of the rows or groups from `lo` that `reads` marks, those that read `e`: a
    /// branch that is not taken reads none, nor an operand of `&&` and `||` that another one
    /// decides.
    fn add_read(
        &self,
        e: &Expr,
        lo: usize,
        reads: &[bool],
        read: &mut GroupsRead,
    ) -> Result<(), RowsNotEvaluated> {
        if !reads.contains(&true) {
            return Ok(());
        }
        let n = reads.len();
        let answers = |x: &Expr| self.block(x, lo, lo + n)?.logicals(n);
        let with = |reads: &[bool], keeps: &dyn Fn(usize) -> bool| -> Vec<bool> {
            let of = reads.iter().enumerate();
            of.map(|(i, &r)| r && keeps(i)).collect()
        };
        match e {
            Expr::Aggregate { at, .. } | Expr::Call { at, .. } => {
                let groups = &mut read[*at];
                if groups.is_empty() {
                    *groups = try_zeros(self.group_count(), STATES)?;
                }
                for i in (0..n).filter(|&i| reads[i]) {
                    groups[self.group_at(lo + i)] = true;
                }
            }
            Expr::If(parts) => {
                let mut left = reads.to_vec();
                for pair in parts.chunks(2) {
                    let [condition, value] = pair else {
                        return self.add_read(&pair[0], lo, &left, read);
                    };
                    self.add_read(condition, lo, &left, read)?;
                    let answers = answers(condition)?;
                    let taken = with(&left, &|i| answers[i] == 1);
                    self.add_read(value, lo, &taken, read)?;
                    left = with(&left, &|i| answers[i] == 0);
                }
            }
            Expr::And(parts) | Expr::Or(parts) => {
                let decides = u8::from(matches!(e, Expr::Or(_)));
                let all = parts.iter().map(answers);
                let all: Vec<Vec<u8>> = all.collect::<Result<_, _>>()?;
                for (k, x) in parts.iter().enumerate() {
                    let is_open = |i: usize| {
                        let others = all.iter().enumerate().filter(|(j, _)| *j != k);
                        others.into_iter().all(|(_, a)| a[i] != decides)
                    };
                    self.add_read(x, lo, &with(reads, &is_open), read)?;
                }
            }
            Expr::Op(_, xs) => {
                for x in xs {
                    self.add_read(x, lo, reads, read)?;
                }
            }
            Expr::IsNa(x) | Expr::IsNan(x) | Expr::IsNull(x) => {
                self.add_read(x, lo, reads, read)?;
            }
            _ => {}
        }
        Ok(())
    }

    /// Adds to `places` the rows of `rows` for which `is_read` holds and in which a
    /// comparison with `NaN` decides the value of one of `of`. The evaluation has the mode
    /// [`OnNan::Compares`].
    fn add_compared(
        &self,
        of: &[&Expr],
        rows: Range<usize>,
        is_read: &dyn Fn(usize) -> bool,
        places: &mut ComparedNan,
    ) -> Result<(), RowsNotEvaluated> {
        for lo in rows.clone().step_by(BLOCK) {
            crate::progress::tick_block();
            let hi = (lo + BLOCK).min(rows.end);
            if !(lo..hi).any(is_read) {
                continue;
            }
            let blocks = of.iter().map(|e| self.block(e, lo, hi));
            let blocks = blocks.collect::<Result<Vec<_>, _>>()?;
            for i in (0..hi - lo).filter(|&i| is_read(lo + i)) {
                let state = blocks.iter().map(|b| calc::cell_state(b, i)).max();
                if let Some(s) = state.filter(|s| *s > MISSING) {
                    places.add(lo + i, super::rows::CAUSES[s as usize]);
                }
            }
        }
        Ok(())
    }

    /// [`Eval::compared_with_nan()`] of the condition `of` over the block `rows`, in whose
    /// evaluation, the last one, a comparison met a `NaN`, for a call that chooses rows on
    /// one thread. A condition that is one comparison counted the rows in that evaluation,
    /// so that the first row alone is evaluated again, for its cause.
    pub(super) fn add_condition(
        &self,
        of: &Rows,
        rows: Range<usize>,
        places: &mut ComparedNan,
    ) -> Result<(), RowsNotEvaluated> {
        let (count, first) = &self.last_met;
        let (count, first) = (count.load(Ordering::Relaxed), first.load(Ordering::Relaxed));
        let is_counted = of.when.is_none() && is_one_comparison(&of.invariant);
        if is_counted && places.count > 0 {
            places.count += count;
            return Ok(());
        }
        let read = if is_counted { first..first + 1 } else { rows };
        self.with_mode(OnNan::Compares, || {
            self.add_compared(&[&of.invariant], read, &|_| true, places)
        })?;
        if is_counted {
            places.count = count;
        }
        // A comparison evaluated for a cause is none of the next block.
        self.compares_nan.store(false, Ordering::Relaxed);
        Ok(())
    }

    /// The answers `made` of a comparison of `operands` in the rows from `lo`, which met a
    /// `NaN` at the places `met`. Where the evaluation finds such comparisons
    /// ([`OnNan::Compares`]), an answer there is the state of the cause of its `NaN`.
    pub(super) fn answers_with_nan(
        &self,
        mut made: Vec<u8>,
        met: &[u32],
        operands: &[Expr],
        (lo, hi): (usize, usize),
    ) -> Result<Vec<u8>, RowsNotEvaluated> {
        if met.is_empty() {
            return Ok(made);
        }
        if self.on_nan.get() != OnNan::Compares {
            self.compares_nan.store(true, Ordering::Relaxed);
            self.last_met.0.store(met.len(), Ordering::Relaxed);
            (self.last_met.1).store(lo + met[0] as usize, Ordering::Relaxed);
            return Ok(made);
        }
        if !operands.iter().any(can_be_nan) {
            for &i in met {
                made[i as usize] = logical_of_state(NAN_STATE);
            }
            return Ok(made);
        }
        let causes: Vec<Block<'_, '_>> = self.with_mode(OnNan::Traces, || {
            let numbers = operands.iter().filter(|x| !matches!(x, Expr::Lit(_)));
            numbers
                .map(|x| self.block(x, lo, hi))
                .collect::<Result<_, _>>()
        })?;
        for &i in met {
            let i = i as usize;
            let state = causes.iter().map(|b| calc::cell_state(b, i)).max();
            let state = state.filter(|s| *s > MISSING).unwrap_or(NAN_STATE);
            made[i] = logical_of_state(state);
        }
        Ok(made)
    }

    /// For each row of the table, the cause of a `NaN` in a cell of `operands` as a state,
    /// `MISSING` for a `NaN` that the table holds, 0 for a row without one, and [`LEFT_OUT`]
    /// for a row with a missing cell where `skip`; and whether the cells of the row are
    /// finite numbers, infinite ones, or none. A cell that is missing or a number, as
    /// `NaN ^ 0` is, has no cause, also where an operand of it is `NaN`.
    fn states_of_rows(
        &self,
        operands: &[&Expr],
        skip: bool,
    ) -> Result<(Vec<u8>, Vec<Held>), RowsNotEvaluated> {
        let mut states: Vec<u8> = try_zeros(self.rows, STATES)?;
        let mut held: Vec<Held> = try_vec(self.rows, Held::Finite, STATES)?;
        let over_groups = self.over_groups.replace(false);
        let made = self.with_mode(OnNan::Traces, || {
            for e in operands {
                for lo in (0..self.rows).step_by(BLOCK) {
                    crate::progress::tick_block();
                    let hi = (lo + BLOCK).min(self.rows);
                    let b = self.block(e, lo, hi)?;
                    let has_cause = (0..hi - lo).any(|i| calc::cell_state(&b, i) > MISSING);
                    let cells = match has_cause {
                        true => Some(self.with_mode(OnNan::Computes, || self.block(e, lo, hi))?),
                        false => None,
                    };
                    let rows = states[lo..hi].iter_mut().zip(&mut held[lo..hi]);
                    for (i, (state, held)) in rows.enumerate() {
                        // The cell, and the state of its cause.
                        let (b, s) = match (calc::cell_state(&b, i), &cells) {
                            (s, Some(c)) if s > MISSING => match calc::cell_state(c, i) {
                                0 if c.is_number() && !is_nan_value(c, i) => (c, 0),
                                MISSING => (c, MISSING),
                                _ => (&b, s),
                            },
                            (s, _) => (&b, s),
                        };
                        *held = (*held).max(match s {
                            0 if !b.is_number() => Held::Finite,
                            0 => match calc::number(b, i) {
                                x if x.is_infinite() => Held::Infinite,
                                x if x.is_nan() => Held::Nothing,
                                _ => Held::Finite,
                            },
                            _ => Held::Nothing,
                        });
                        *state = (*state).max(match s {
                            s if s > MISSING => s,
                            MISSING if skip => LEFT_OUT,
                            _ => u8::from(is_nan_value(b, i)) * MISSING,
                        });
                    }
                }
            }
            Ok(())
        });
        self.over_groups.set(over_groups);
        made.map(|()| (states, held))
    }

    /// For each group, the cause of a `NaN` that the aggregate or the call `e` at the place
    /// `at` reads, as a state, and 0 for a group without one: that of the first row, or for
    /// `first()` and `last()` of the row that gives the value. A row that the aggregate
    /// leaves out for a missing cell gives no cause.
    fn causes_of(&self, e: &Expr, at: usize) -> Result<Arc<Vec<u8>>, RowsNotEvaluated> {
        if let Some(known) = self.causes.borrow().get(&at) {
            return Ok(known.clone());
        }
        let (op, skip) = match e {
            Expr::Aggregate { op, skip, .. } => (Some(*op), *skip),
            _ => (None, false),
        };
        let group = |row: usize| self.groups.as_ref().map_or(0, |g| g.ids[row] as usize);
        // The numbers of each group, and whether one is infinite.
        let mut numbers: Vec<usize> = match self.groups.as_deref() {
            Some(g) => try_collect(g.sizes(), STATES)?,
            None => vec![self.rows],
        };
        let mut is_infinite: Vec<bool> = try_zeros(self.group_count(), STATES)?;
        let (rows, held) = self.states_of_rows(&cells_given(e), skip)?;
        let mut causes: Vec<u8> = try_zeros(self.group_count(), STATES)?;
        let mut is_met: Vec<bool> = try_zeros(self.group_count(), STATES)?;
        for (row, (&s, held)) in rows.iter().zip(held).enumerate() {
            let k = group(row);
            numbers[k] -= usize::from(held == Held::Nothing);
            if s == LEFT_OUT {
                continue;
            }
            is_infinite[k] |= held == Held::Infinite;
            match op {
                Some(Op::First) if is_met[k] => {}
                Some(Op::First | Op::Last) => causes[k] = s,
                _ if causes[k] <= MISSING => causes[k] = causes[k].max(s),
                _ => {}
            }
            is_met[k] = true;
        }
        // A `NaN` of cells that are none follows from their number, or from infinite ones.
        let of_numbers = op.and_then(of_numbers);
        for (k, s) in causes.iter_mut().enumerate() {
            *s = match (*s, of_numbers) {
                (0, Some((fewest, cause))) if numbers[k] < fewest || !is_infinite[k] => {
                    state_of_cause(cause)
                }
                (0, Some(_)) => INFINITE_STATE,
                (s, _) if s <= MISSING => 0,
                (s, _) => s,
            };
        }
        let causes = Arc::new(causes);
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
            Values::Numbers(x) => of.states[k] == 0 && x[k].is_nan(),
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
        let places: Vec<usize> = try_collect((lo..hi).map(place), STATES)?;
        let mut states = try_collect(places.iter().map(|&k| of.states[k]), STATES)?;
        // A `NaN` that a group reads of the table itself has no cause to find.
        let can_have_cause = cells_given(e).into_iter().any(can_be_nan);
        let is_of_table = |k: usize| !can_have_cause && of.reads_nan.get(k) == Some(&true);
        if places.iter().any(|&k| lacks(k) && !is_of_table(k)) {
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
