//! Which blocks of rows a condition can keep, by the bounds of their cells: a file of row
//! groups that states them leaves the other groups unread.

use std::cmp::Ordering;

use super::compile::{Cell, Expr, Op};
use super::eval::Scalar;
use super::rows::RowRule;
use crate::ir::FieldType;

/// What is known of the cells of a column in a block of rows, without reading them.
#[derive(Debug, Clone, Default)]
#[non_exhaustive]
pub struct CellBounds {
    /// Two values, of the type of the cells, between which every cell lies that has a value
    /// and is not `NaN`; a cell need not equal either. `None` where they are not known.
    pub range: Option<(Scalar, Scalar)>,
    /// Whether a cell is missing; `None` where it is not known.
    pub has_missing: Option<bool>,
    /// Every cell is missing.
    pub is_all_missing: bool,
}

impl CellBounds {
    /// The bounds of a block whose cells all lie from `least` to `greatest`, but for the
    /// missing ones and `NaN`.
    pub fn between(least: Scalar, greatest: Scalar) -> CellBounds {
        CellBounds {
            range: Some((least, greatest)),
            ..CellBounds::default()
        }
    }

    /// With `has_missing`.
    pub fn missing(mut self, has_missing: Option<bool>) -> CellBounds {
        self.has_missing = has_missing;
        self
    }

    /// The bounds of a block whose every cell is missing.
    pub fn all_missing() -> CellBounds {
        CellBounds {
            range: None,
            has_missing: Some(true),
            is_all_missing: true,
        }
    }
}

/// The answers that a condition can give in the rows of a block.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Answers {
    /// It can be true.
    yes: bool,
    /// It can be false.
    no: bool,
    /// It can be missing.
    missing: bool,
}

impl Answers {
    /// Nothing is known.
    const ANY: Answers = Answers {
        yes: true,
        no: true,
        missing: true,
    };
    /// It is missing in every row.
    const MISSING: Answers = Answers {
        yes: false,
        no: false,
        missing: true,
    };

    /// The one answer `yes`.
    fn of(yes: bool) -> Answers {
        Answers {
            yes,
            no: !yes,
            missing: false,
        }
    }

    fn not(self) -> Answers {
        Answers {
            yes: self.no,
            no: self.yes,
            missing: self.missing,
        }
    }

    /// Those of `self && other`, which is missing where one is missing and neither false.
    fn and(self, other: Answers) -> Answers {
        Answers {
            yes: self.yes && other.yes,
            no: self.no || other.no,
            missing: self.missing && (other.yes || other.missing) || other.missing && self.yes,
        }
    }

    fn or(self, other: Answers) -> Answers {
        self.not().and(other.not()).not()
    }
}

impl RowRule {
    /// Whether the condition has a value or is missing in every row, whatever the cells
    /// are, and reads its own row alone. A condition that can be an error, such as one that
    /// divides, refuses the whole call where a row has the error, and one with an aggregate
    /// reads every row, so that no block is left out of either.
    pub(crate) fn is_decided_by_row(&self) -> bool {
        let rows = self.rows();
        rows.aggregates == 0 && rows.when.is_none() && never_fails(&rows.invariant)
    }

    /// Whether the condition can be true or missing in a row of a block whose cells of the
    /// column named have the bounds that `bounds` gives. A block is excluded only where the
    /// condition is false in every row: one in which it can be missing is read, since a
    /// filter refuses such a row.
    pub(crate) fn can_hold_in(&self, bounds: &dyn Fn(&str) -> CellBounds) -> bool {
        let rows = self.rows();
        let of_cell = |k: usize| match &rows.cells[k] {
            // A position is held from 0, and a host writes it in its own convention.
            c if *c.ty.present() == FieldType::Position => CellBounds::default(),
            c => bounds(&c.name),
        };
        let block = Block {
            cells: &rows.cells,
            bounds: &of_cell,
        };
        let answers = block.answers(&rows.invariant);
        answers.yes || answers.missing
    }
}

/// Whether `e` has a value or is missing for every value of its operands, as
/// [`RowRule::is_decided_by_row()`] states. Every other expression is taken to fail.
fn never_fails(e: &Expr) -> bool {
    match e {
        Expr::Lit(_) | Expr::Cell(_) => true,
        Expr::If(xs) | Expr::And(xs) | Expr::Or(xs) => xs.iter().all(never_fails),
        Expr::Op(op, xs) => !op.can_fail() && xs.iter().all(never_fails),
        Expr::IsNull(x) | Expr::IsNa(x) | Expr::IsNan(x) => never_fails(x),
        _ => false,
    }
}

/// The column whose cell `e` is, or whose cell it is with a missing value for `NaN`: a
/// comparison of the second is missing for `NaN`, and otherwise that of the cell.
fn cell_of(e: &Expr) -> Option<usize> {
    match e {
        Expr::Cell(k) => Some(*k),
        Expr::Op(Op::NanToMissing, xs) => cell_of(&xs[0]),
        _ => None,
    }
}

/// The bounds of a block, by the places of the columns that a condition reads.
struct Block<'a> {
    cells: &'a [Cell],
    bounds: &'a dyn Fn(usize) -> CellBounds,
}

impl Block<'_> {
    /// The answers that `e`, a condition, can give; [`Answers::ANY`] of each expression
    /// that no bounds decide.
    fn answers(&self, e: &Expr) -> Answers {
        if let Some((a, b)) = e.as_or_else() {
            let (a, b) = (self.answers(a), self.answers(b));
            return Answers {
                yes: a.yes || a.missing && b.yes,
                no: a.no || a.missing && b.no,
                missing: a.missing && b.missing,
            };
        }
        match e {
            Expr::Lit(Scalar::Bool(b)) => Answers::of(*b),
            Expr::And(xs) => {
                let xs = xs.iter().map(|x| self.answers(x));
                xs.fold(Answers::of(true), Answers::and)
            }
            Expr::Or(xs) => {
                let xs = xs.iter().map(|x| self.answers(x));
                xs.fold(Answers::of(false), Answers::or)
            }
            Expr::Op(Op::Not, xs) => self.answers(&xs[0]).not(),
            Expr::Op(op, xs) => match (op, xs.as_slice()) {
                (Op::In, [Expr::Cell(k), Expr::Lit(Scalar::Array(items))]) => {
                    let items = items.iter().filter(|x| !matches!(x, Scalar::Null));
                    let items = items.map(|x| self.compared(Op::Eq, *k, x, false));
                    items.fold(self.compared_with_none(*k), Answers::or)
                }
                (op, [e, Expr::Lit(x)]) => match cell_of(e) {
                    Some(k) => self.compared(*op, k, x, !matches!(e, Expr::Cell(_))),
                    None => Answers::ANY,
                },
                (op, [Expr::Lit(x), e]) => match (turned(*op), cell_of(e)) {
                    (Some(op), Some(k)) => self.compared(op, k, x, !matches!(e, Expr::Cell(_))),
                    _ => Answers::ANY,
                },
                _ => Answers::ANY,
            },
            Expr::Cell(k) => self.compared(Op::Eq, *k, &Scalar::Bool(true), false),
            Expr::IsNa(x) => match **x {
                Expr::Cell(k) => {
                    let of = (self.bounds)(k);
                    Answers {
                        yes: of.has_missing != Some(false),
                        no: !of.is_all_missing,
                        missing: false,
                    }
                }
                _ => Answers::ANY,
            },
            _ => Answers::ANY,
        }
    }

    /// The answers of `in` a list of no item: false where the cell of the column `k` has a
    /// value.
    fn compared_with_none(&self, k: usize) -> Answers {
        let of = (self.bounds)(k);
        Answers {
            yes: false,
            no: !of.is_all_missing,
            missing: of.has_missing != Some(false),
        }
    }

    /// The answers of the comparison `op` of the cell of the column `k` with the constant
    /// `with`; where `is_nan_missing`, of the cell with a missing value for `NaN`.
    fn compared(&self, op: Op, k: usize, with: &Scalar, is_nan_missing: bool) -> Answers {
        let of = (self.bounds)(k);
        if !matches!(op, Op::Eq | Op::Ne | Op::Lt | Op::Le | Op::Gt | Op::Ge) {
            return Answers::ANY;
        }
        if of.is_all_missing {
            return Answers::MISSING;
        }
        let is_double = matches!(self.cells[k].ty.present(), FieldType::Double(_));
        // No bounds state whether a column of doubles holds `NaN`.
        let missing = of.has_missing != Some(false) || is_nan_missing && is_double;
        let either = Answers {
            missing,
            ..Answers::ANY
        };
        // The labels of a factor are in the order of its levels, and not of their texts.
        let is_factor = matches!(self.cells[k].ty.present(), FieldType::Factor { .. });
        if is_factor && !matches!(op, Op::Eq | Op::Ne) {
            return either;
        }
        let Some((least, greatest)) = &of.range else {
            return either;
        };
        let (Some(low), Some(high)) = (order(least, with), order(greatest, with)) else {
            return either;
        };
        // Whether a cell from `least` to `greatest` can be below, equal to, and above.
        let below = low == Ordering::Less;
        let above = high == Ordering::Greater;
        let equal = low != Ordering::Greater && high != Ordering::Less;
        let (mut yes, mut no) = match op {
            Op::Eq => (equal, below || above),
            Op::Ne => (below || above, equal),
            Op::Lt => (below, equal || above),
            Op::Le => (below || equal, above),
            Op::Gt => (above, below || equal),
            _ => (equal || above, below),
        };
        // The bounds leave out the `NaN` that a column of doubles can hold, with which a
        // comparison is false, and one by `!=` true.
        if is_double {
            match op {
                Op::Ne => yes = true,
                _ => no = true,
            }
        }
        Answers { yes, no, missing }
    }
}

/// The comparison `op` with its operands exchanged; `None` for another operation.
fn turned(op: Op) -> Option<Op> {
    Some(match op {
        Op::Eq | Op::Ne => op,
        Op::Lt => Op::Gt,
        Op::Le => Op::Ge,
        Op::Gt => Op::Lt,
        Op::Ge => Op::Le,
        _ => return None,
    })
}

/// The order of the bound `x` and the constant `y`, as a condition orders two values of one
/// type; `None` for values of two types, and for `NaN`.
fn order(x: &Scalar, y: &Scalar) -> Option<Ordering> {
    match (x, y) {
        (Scalar::Num(x), Scalar::Num(y)) => x.partial_cmp(y),
        (Scalar::Date(x), Scalar::Date(y))
        | (Scalar::DateTime(x), Scalar::DateTime(y))
        | (Scalar::Civil(x), Scalar::Civil(y)) => Some(x.cmp(y)),
        (Scalar::Str(x), Scalar::Str(y)) => Some(x.cmp(y)),
        (Scalar::Bool(x), Scalar::Bool(y)) => Some(x.cmp(y)),
        _ => None,
    }
}
