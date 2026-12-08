//! The kernel of a computed column of numbers: an expression of sums,
//! differences, products, quotients, negations, absolute values, and squares
//! of number literals and of the numeric columns that the host holds as
//! arrays, evaluated a block of rows at a time, each step into a buffer that
//! the evaluation reuses.
//!
//! Each step computes IEEE 754 operations alone, and marks whether one of its
//! values is infinite or `NaN` ([`mark`]). A block whose values are finite
//! holds the cells of the evaluation by blocks ([`Eval::numbers_into`]): both
//! compute the same operations, and that evaluation changes only a `NaN`. A
//! block with a `NaN` in its result settles each one ([`Kernel::settle`]):
//! every operation of a kernel gives `NaN` from a `NaN` operand, so the
//! result is `NaN` where a column of the expression is missing in its row,
//! and [`nan_of`](super::rows::nan_of), applied at each step, makes that cell
//! missing and each other `NaN` the `NaN` of [`f64::NAN`]'s bits. A quotient
//! whose divisor is zero, an error of its row, marks its value, and a block
//! with one goes to the evaluation by blocks, which reports the error.
//! spec: R8/raven#summaries

use super::calc::NonFinite;
use super::compile::{Expr, Op};
use super::eval::Scalar;
use super::parallel::Cells;
use super::rows::{Eval, NA_NUMBER};
use crate::access::{Access, is_na_real};

/// An operand of a step.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Src {
    /// A column of doubles, by its place in [`Kernel::doubles`].
    Doubles(usize),
    /// A number of every row.
    One(f64),
    /// A buffer of the evaluation.
    Reg(usize),
}

/// Where a step writes.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Dst {
    Reg(usize),
    /// The cells of the result.
    Out,
}

/// An operation of two operands.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Two {
    Add,
    Sub,
    Mul,
    Div,
}

/// An operation of one operand.
#[derive(Clone, Copy, Debug, PartialEq)]
enum One {
    Neg,
    Abs,
    Square,
}

#[derive(Clone, Copy, Debug, PartialEq)]
enum Step {
    Two(Two, Src, Src, Dst),
    One(One, Src, Dst),
    /// The integers of a column, by its place in [`Kernel::integers`], as
    /// doubles, R's missing double where an integer is missing.
    Integers(usize, Dst),
}

/// The steps of an expression of numbers, over the arrays of its columns.
#[derive(Debug)]
pub(super) struct Kernel<'a> {
    /// The columns of doubles of the expression, each once.
    doubles: Vec<&'a [f64]>,
    /// The columns of integers of the expression, each once.
    integers: Vec<&'a [i32]>,
    steps: Vec<Step>,
    /// The buffers that the steps write, each of a block of rows.
    regs: usize,
}

/// The buffers of one evaluation, each of a block of rows.
pub(super) struct Scratch(Vec<Vec<f64>>);

impl<'a> Kernel<'a> {
    /// The kernel of `e`, an operation whose leaves are finite number literals
    /// and columns that the host holds as arrays of the table's rows; `None`
    /// for another expression, and for a column or a literal alone, which the
    /// evaluation by blocks writes in one pass.
    pub(super) fn compile<A: Access<'a>>(eval: &Eval<'a, A>, e: &Expr) -> Option<Kernel<'a>> {
        if !matches!(e, Expr::Op(..)) {
            return None;
        }
        let mut c = Compiler {
            eval,
            kernel: Kernel {
                doubles: Vec::new(),
                integers: Vec::new(),
                steps: Vec::new(),
                regs: 0,
            },
            free: Vec::new(),
        };
        let root = c.operand(e)?;
        let mut kernel = c.kernel;
        // The last step writes the root's value: into the result's cells.
        let last = kernel.steps.last_mut()?;
        let dst = match last {
            Step::Two(_, _, _, d) | Step::One(_, _, d) | Step::Integers(_, d) => d,
        };
        if Src::Reg(match dst {
            Dst::Reg(r) => *r,
            Dst::Out => return None,
        }) != root
        {
            return None;
        }
        *dst = Dst::Out;
        Some(kernel)
    }

    /// The buffers of an evaluation of blocks of up to `block` rows.
    pub(super) fn scratch(&self, block: usize) -> Scratch {
        Scratch((0..self.regs).map(|_| vec![0.0; block]).collect())
    }

    /// Writes the cells of the rows `lo..lo + out.len()` into `out`, those of
    /// the evaluation by blocks, with the infinities and the `NaN` of the
    /// result; `None` where a divisor is zero, with `out` for the evaluation by
    /// blocks to write.
    pub(super) fn write(
        &self,
        lo: usize,
        out: &mut [f64],
        scratch: &mut Scratch,
    ) -> Option<NonFinite> {
        let n = out.len();
        let regs = &mut scratch.0;
        let mut marks = 0;
        for step in &self.steps {
            let dst = match step {
                Step::Two(_, _, _, d) | Step::One(_, _, d) | Step::Integers(_, d) => *d,
            };
            // The buffer written leaves `regs` during the step, so that the
            // step reads the others.
            let mut held = match dst {
                Dst::Reg(r) => std::mem::take(&mut regs[r]),
                Dst::Out => Vec::new(),
            };
            let target: &mut [f64] = match dst {
                Dst::Reg(_) => &mut held[..n],
                Dst::Out => &mut *out,
            };
            marks = match *step {
                Step::Two(op, a, b, _) => {
                    let (a, b) = (
                        self.input(regs, a, dst, lo, n),
                        self.input(regs, b, dst, lo, n),
                    );
                    two(op, target, a, b)
                }
                Step::One(op, a, _) => one(op, target, self.input(regs, a, dst, lo, n)),
                Step::Integers(i, _) => integers(target, &self.integers[i][lo..lo + n]),
            };
            if let Dst::Reg(r) = dst {
                regs[r] = held;
            }
            // The operands of a quotient stay in their buffers.
            if let Step::Two(Two::Div, a, b, _) = *step
                && !is_finite(marks)
                && divides_by_zero(
                    self.input(regs, a, dst, lo, n),
                    self.input(regs, b, dst, lo, n),
                )
            {
                return None;
            }
        }
        if is_finite(marks) {
            return Some(NonFinite::default());
        }
        self.settle(lo, out);
        Some(found(out))
    }

    /// The cells of the operand `s` of a step that writes `dst`, over the rows
    /// `lo..lo + n`.
    fn input<'s>(&'s self, regs: &'s [Vec<f64>], s: Src, dst: Dst, lo: usize, n: usize) -> In<'s> {
        match s {
            Src::Doubles(i) => In::Many(&self.doubles[i][lo..lo + n]),
            Src::One(v) => In::One(v),
            Src::Reg(r) if Dst::Reg(r) == dst => In::Same,
            Src::Reg(r) => In::Many(&regs[r][..n]),
        }
    }

    /// Settles each `NaN` of `out`, the result of the rows from `lo`: R's
    /// missing double where a column of the expression is missing in its row,
    /// and the `NaN` of [`f64::NAN`]'s bits elsewhere.
    fn settle(&self, lo: usize, out: &mut [f64]) {
        let hi = lo + out.len();
        let mut first = true;
        for d in &self.doubles {
            missing_where(out, &d[lo..hi], is_na_real, first);
            first = false;
        }
        for i in &self.integers {
            missing_where(out, &i[lo..hi], |x| x == i32::MIN, first);
            first = false;
        }
        if first {
            for o in out.iter_mut() {
                *o = if o.is_nan() { f64::NAN } else { *o };
            }
        }
    }
}

struct Compiler<'k, 'a, A> {
    eval: &'k Eval<'a, A>,
    kernel: Kernel<'a>,
    /// The buffers that no live value holds.
    free: Vec<usize>,
}

impl<'a, A: Access<'a>> Compiler<'_, 'a, A> {
    fn reg(&mut self) -> usize {
        self.free.pop().unwrap_or_else(|| {
            self.kernel.regs += 1;
            self.kernel.regs - 1
        })
    }

    /// The operand that holds the value of `e`, after the steps that compute
    /// it.
    fn operand(&mut self, e: &Expr) -> Option<Src> {
        match e {
            Expr::Lit(Scalar::Num(v)) if v.is_finite() => Some(Src::One(*v)),
            Expr::Cell(k) => match self.eval.array(*k)? {
                Cells::Doubles(x) => Some(Src::Doubles(place(&mut self.kernel.doubles, x))),
                Cells::Integers(x) => {
                    let i = place(&mut self.kernel.integers, x);
                    let r = self.reg();
                    self.kernel.steps.push(Step::Integers(i, Dst::Reg(r)));
                    Some(Src::Reg(r))
                }
            },
            Expr::Op(op, args) => match (op, &args[..]) {
                (Op::Add | Op::Mul, [x]) => self.operand(x),
                (Op::Sub, [x]) => self.one(One::Neg, x),
                (Op::Abs, [x]) => self.one(One::Abs, x),
                (Op::Pow, [x, Expr::Lit(Scalar::Num(p))]) if *p == 2.0 => self.one(One::Square, x),
                (Op::Add | Op::Sub | Op::Mul | Op::Div, [first, rest @ ..]) if !rest.is_empty() => {
                    let op = match op {
                        Op::Add => Two::Add,
                        Op::Sub => Two::Sub,
                        Op::Mul => Two::Mul,
                        _ => Two::Div,
                    };
                    let mut acc = self.operand(first)?;
                    for y in rest {
                        let b = self.operand(y)?;
                        let r = match (acc, b) {
                            // A quotient writes a buffer of its own, so that
                            // its operands stay for the test of a zero
                            // divisor.
                            _ if op == Two::Div => {
                                let r = self.reg();
                                for s in [acc, b] {
                                    if let Src::Reg(s) = s {
                                        self.free.push(s);
                                    }
                                }
                                r
                            }
                            (Src::Reg(r), Src::Reg(s)) => {
                                self.free.push(s);
                                r
                            }
                            (Src::Reg(r), _) | (_, Src::Reg(r)) => r,
                            _ => self.reg(),
                        };
                        self.kernel.steps.push(Step::Two(op, acc, b, Dst::Reg(r)));
                        acc = Src::Reg(r);
                    }
                    Some(acc)
                }
                _ => None,
            },
            _ => None,
        }
    }

    fn one(&mut self, op: One, x: &Expr) -> Option<Src> {
        let a = self.operand(x)?;
        let r = match a {
            Src::Reg(r) => r,
            _ => self.reg(),
        };
        self.kernel.steps.push(Step::One(op, a, Dst::Reg(r)));
        Some(Src::Reg(r))
    }
}

/// The place of `cells` in `columns`, which takes them where they are not
/// yet there.
fn place<'a, T>(columns: &mut Vec<&'a [T]>, cells: &'a [T]) -> usize {
    match columns.iter().position(|c| std::ptr::eq(*c, cells)) {
        Some(i) => i,
        None => {
            columns.push(cells);
            columns.len() - 1
        }
    }
}

/// An input of a step over a block.
#[derive(Clone, Copy)]
enum In<'s> {
    Many(&'s [f64]),
    One(f64),
    /// The cells that the step writes, read before each is written.
    Same,
}

/// The bits of a double's exponent, all set where it is infinite or `NaN`.
const EXPONENT: u64 = 0x7ff0_0000_0000_0000;
/// The lowest bit of the exponent.
const STEP: u64 = 0x0010_0000_0000_0000;
/// The sign bit.
const SIGN: u64 = 0x8000_0000_0000_0000;

/// A mark of `v` whose sign bit is set where `v` is infinite or `NaN`: its
/// exponent plus one step, which reaches the sign bit from the exponent of
/// all bits set alone. An OR of the marks of a step's values, which the
/// compiler vectorizes, tells whether one is not finite.
#[inline(always)]
fn mark(v: f64) -> u64 {
    (v.to_bits() & EXPONENT) + STEP
}

/// Whether the OR of the marks of a step's values marks every value finite.
#[inline(always)]
fn is_finite(marks: u64) -> bool {
    marks & SIGN == 0
}

fn two(op: Two, out: &mut [f64], a: In<'_>, b: In<'_>) -> u64 {
    match op {
        Two::Add => two_with(out, a, b, |x, y| x + y),
        Two::Sub => two_with(out, a, b, |x, y| x - y),
        Two::Mul => two_with(out, a, b, |x, y| x * y),
        Two::Div => two_with(out, a, b, |x, y| x / y),
    }
}

fn one(op: One, out: &mut [f64], a: In<'_>) -> u64 {
    match op {
        One::Neg => two_with(out, a, In::One(0.0), |x, _| -x),
        One::Abs => two_with(out, a, In::One(0.0), |x, _| x.abs()),
        One::Square => two_with(out, a, In::One(0.0), |x, _| x * x),
    }
}

/// `f` of the inputs into `out`, with the OR of the marks of the values.
#[inline(always)]
fn two_with(out: &mut [f64], a: In<'_>, b: In<'_>, f: impl Fn(f64, f64) -> f64) -> u64 {
    let n = out.len();
    let mut marks = 0u64;
    let mut each = |o: &mut f64, x: f64, y: f64| {
        let v = f(x, y);
        *o = v;
        marks |= mark(v);
    };
    match (a, b) {
        (In::Many(a), In::Many(b)) => {
            for ((o, &x), &y) in out.iter_mut().zip(&a[..n]).zip(&b[..n]) {
                each(o, x, y);
            }
        }
        (In::Many(a), In::One(y)) => {
            for (o, &x) in out.iter_mut().zip(&a[..n]) {
                each(o, x, y);
            }
        }
        (In::One(x), In::Many(b)) => {
            for (o, &y) in out.iter_mut().zip(&b[..n]) {
                each(o, x, y);
            }
        }
        (In::Same, In::Many(b)) => {
            for (o, &y) in out.iter_mut().zip(&b[..n]) {
                let x = *o;
                each(o, x, y);
            }
        }
        (In::Many(a), In::Same) => {
            for (o, &x) in out.iter_mut().zip(&a[..n]) {
                let y = *o;
                each(o, x, y);
            }
        }
        (In::Same, In::One(y)) => {
            for o in out.iter_mut() {
                let x = *o;
                each(o, x, y);
            }
        }
        (In::One(x), In::Same) => {
            for o in out.iter_mut() {
                let y = *o;
                each(o, x, y);
            }
        }
        (In::One(x), In::One(y)) => {
            let mut v = 0.0;
            each(&mut v, x, y);
            out.fill(v);
        }
        // The compiler gives each operand of a step its own buffer.
        (In::Same, In::Same) => unreachable!("two operands of one buffer"),
    }
    marks
}

/// The integers `a` as doubles, R's missing double where one is missing, with
/// the OR of the marks of the values.
fn integers(out: &mut [f64], a: &[i32]) -> u64 {
    let mut marks = 0u64;
    let n = out.len();
    for (o, &x) in out.iter_mut().zip(&a[..n]) {
        *o = if x == i32::MIN {
            NA_NUMBER
        } else {
            f64::from(x)
        };
        marks |= mark(*o);
    }
    marks
}

/// Whether a row of the quotient of `a` by `b` divides a value that is not
/// `NaN` by zero, which the evaluation by blocks makes an error of the row.
fn divides_by_zero(a: In<'_>, b: In<'_>) -> bool {
    match (a, b) {
        (In::Many(a), In::Many(b)) => {
            a.iter()
                .zip(b)
                .fold(0u64, |z, (&x, &y)| z | u64::from((y == 0.0) & !x.is_nan()))
                != 0
        }
        (In::Many(a), In::One(y)) => y == 0.0 && a.iter().any(|x| !x.is_nan()),
        (In::One(x), In::Many(b)) => !x.is_nan() && b.contains(&0.0),
        (In::One(x), In::One(y)) => y == 0.0 && !x.is_nan(),
        _ => unreachable!("a quotient writes a buffer of its own"),
    }
}

/// Settles the `NaN` of `out` by the cells of a column of the expression,
/// those of a row where `missing` holds becoming R's missing double. The
/// `first` column also gives each other `NaN` the bits of [`f64::NAN`]; a
/// later one makes missing a `NaN` that an earlier one left. Each loop is a
/// select, which the compiler vectorizes.
fn missing_where<T: Copy>(out: &mut [f64], cells: &[T], missing: impl Fn(T) -> bool, first: bool) {
    if first {
        for (o, &x) in out.iter_mut().zip(cells) {
            let v = *o;
            let nan = if missing(x) { NA_NUMBER } else { f64::NAN };
            *o = if v.is_nan() { nan } else { v };
        }
    } else {
        let nan_bits = f64::NAN.to_bits();
        for (o, &x) in out.iter_mut().zip(cells) {
            let v = *o;
            *o = if (v.to_bits() == nan_bits) & missing(x) {
                NA_NUMBER
            } else {
                v
            };
        }
    }
}

/// The infinities and the `NaN` other than R's missing double of a settled
/// block, by counts of each, which the compiler vectorizes.
fn found(out: &[f64]) -> NonFinite {
    let nan_bits = f64::NAN.to_bits();
    let mut infinite = 0u64;
    let mut nan = 0u64;
    for &v in out {
        infinite += u64::from(v.abs() == f64::INFINITY);
        nan += u64::from(v.to_bits() == nan_bits);
    }
    NonFinite {
        infinite: infinite > 0,
        nan: nan > 0,
    }
}
