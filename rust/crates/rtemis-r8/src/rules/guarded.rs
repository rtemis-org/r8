//! The calculation that gives a missing value where an operation of it has no value:
//! `if age - 70 == 0 { missing } else { crp / (age - 70) }` for `crp / (age - 70)`.

use super::Undefined;
use crate::ir::build::call;
use crate::ir::{Closure, Logic, Operator};
use Operator as O;

/// `(calculation, why it has no value) -> calculation`: `e` with the condition of the
/// fault before the operation that has it. The condition stands before the whole
/// calculation, or within the nearest operation that reads missing values in its own way,
/// such as an aggregate, `coalesce()`, and a branch of `if`. `None` for a cause that no
/// comparison states, and where no operation of `e`, or more than one, can have the fault.
pub(crate) fn guarded(e: &Logic, cause: Undefined) -> Option<Logic> {
    let mut faults = Vec::new();
    find(e, cause, &mut faults);
    let [Some(condition)] = &faults[..] else {
        return None;
    };
    let (e, is_open) = placed(e, cause, condition)?;
    Some(if is_open { missing_if(condition, e) } else { e })
}

/// The condition of each operation of `e` that can have the fault `cause`; `None` for one
/// that no comparison states.
fn find(e: &Logic, cause: Undefined, out: &mut Vec<Option<Logic>>) {
    out.extend(fault(e, cause));
    let e = e.body();
    e.operands().iter().for_each(|x| find(x, cause, out));
}

/// The condition of the fault `cause` of the operation `e` itself, `Some(None)` where no
/// comparison states it, and `None` where the operation cannot have the fault.
fn fault(e: &Logic, cause: Undefined) -> Option<Option<Logic>> {
    let Logic::Call { op, args } = e else {
        return None;
    };
    let to = |x: &Logic, with: Operator, bound: i32| {
        let bound = Logic::Integer(bound);
        (!x.is_constant()).then(|| Some(call(with, vec![x.clone(), bound])))
    };
    let compare = |x: &Logic, with: Operator| to(x, with, 0);
    let is_zero = |x: &Logic| compare(x, O::StrictEq);
    match (cause, op, &args[..]) {
        (Undefined::DivisionByZero, O::Div | O::FloorDiv, [x, by]) => {
            match (number(x), number(by)) {
                (Some(x), _) if x != 0.0 => None,
                (_, Some(by)) if by != 0.0 => None,
                (Some(_), _) => is_zero(by),
                (_, Some(_)) => is_zero(x),
                // `x / x` has one condition.
                _ if x == by => is_zero(x),
                _ => match (is_zero(x), is_zero(by)) {
                    (Some(Some(x)), Some(Some(by))) => Some(Some(call(O::And, vec![x, by]))),
                    _ => Some(None),
                },
            }
        }
        (Undefined::RemainderByZero, O::FloorMod, [_, by])
        | (Undefined::IntegerDivisionByZero, O::FloorDiv, [_, by]) => is_zero(by),
        (Undefined::NegativePower, O::Pow, [x, y]) => match number(y) {
            Some(y) if y.fract() == 0.0 => None,
            Some(_) => compare(x, O::Lt),
            None => Some(None),
        },
        (Undefined::NegativeRoot, O::Sqrt, [x]) => compare(x, O::Lt),
        (Undefined::NegativeLog, O::Log | O::Log2 | O::Log10, [x]) => compare(x, O::Lt),
        (Undefined::NegativeLog, O::Log1p, [x]) => to(x, O::Lt, -1),
        _ => None,
    }
}

/// The number that `e` writes.
fn number(e: &Logic) -> Option<f64> {
    match e {
        Logic::Integer(x) => Some(f64::from(*x)),
        Logic::Double(x) => Some(x.get()),
        Logic::Call { op: O::Sub, args } => match &args[..] {
            [x] => number(x).map(|x| -x),
            _ => None,
        },
        _ => None,
    }
}

/// `if condition { missing } else { e }`.
fn missing_if(condition: &Logic, e: Logic) -> Logic {
    call(O::If, vec![condition.clone(), Logic::Null, e])
}

/// `e` with `condition` placed within it, and whether it has still to be placed before
/// `e`: the operation with the fault gives `true`, and so does each operation above it that
/// is missing where an operand is. `None` for a fault in the condition of an `if`.
fn placed(e: &Logic, cause: Undefined, condition: &Logic) -> Option<(Logic, bool)> {
    if fault(e, cause).is_some() {
        return Some((e.clone(), true));
    }
    let (op, args) = match e {
        Logic::Call { op, args } => (op, args),
        Logic::Closure(c) => {
            let (body, is_open) = placed(c.body(), cause, condition)?;
            let body = if is_open {
                missing_if(condition, body)
            } else {
                body
            };
            let c = Closure::new(c.written().clone(), body);
            return Some((Logic::Closure(Box::new(c)), false));
        }
        _ => return Some((e.clone(), false)),
    };
    let mut is_open = false;
    let mut out = Vec::with_capacity(args.len());
    for (i, x) in args.iter().enumerate() {
        let (x, below) = placed(x, cause, condition)?;
        let is_kept = below && is_missing_with_an_operand(*op);
        is_open |= is_kept;
        if below && *op == O::If && i == 0 {
            return None;
        }
        out.push(match below && !is_kept {
            true => missing_if(condition, x),
            false => x,
        });
    }
    let args = out.into_boxed_slice();
    Some((Logic::Call { op: *op, args }, is_open))
}

/// Whether `op` gives a missing value for a missing operand, in the same row.
fn is_missing_with_an_operand(op: Operator) -> bool {
    matches!(
        op,
        O::Add
            | O::Sub
            | O::Mul
            | O::Div
            | O::FloorDiv
            | O::FloorMod
            | O::Pow
            | O::Abs
            | O::Sign
            | O::Floor
            | O::Ceiling
            | O::Trunc
            | O::NanToMissing
            | O::Round
            | O::Sqrt
            | O::Exp
            | O::Log
            | O::Log2
            | O::Log10
            | O::Log1p
            | O::AsInteger
            | O::AsDouble
            | O::Not
            | O::StrictEq
            | O::StrictNe
            | O::Lt
            | O::Le
            | O::Gt
            | O::Ge
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::rules::text::text;
    use crate::rules::{ExprPlace, NoSession};

    fn written(e: &str, cause: Undefined) -> Option<String> {
        let e = crate::rules::parse(e, ExprPlace::Calculation, &NoSession)
            .unwrap_or_else(|x| panic!("{e}: {x:?}"));
        guarded(&e, cause).map(|e| text(&e))
    }

    #[test]
    fn a_calculation_gives_a_missing_value_where_an_operation_has_none() {
        use Undefined as U;
        for (e, cause, expected) in [
            (
                "crp / (age - 70)",
                U::DivisionByZero,
                "if crp == 0 && age - 70 == 0 { missing } else { crp / (age - 70) }",
            ),
            (
                "round(crp / age) + 1",
                U::DivisionByZero,
                "if crp == 0 && age == 0 { missing } else { round(crp / age) + 1 }",
            ),
            (
                "sum(crp) / sum(age)",
                U::DivisionByZero,
                "if sum(crp) == 0 && sum(age) == 0 { missing } else { sum(crp) / sum(age) }",
            ),
            (
                "mean(crp / age, skip_missing = true)",
                U::DivisionByZero,
                "mean(if crp == 0 && age == 0 { missing } else { crp / age }, skip_missing = true)",
            ),
            (
                "coalesce(crp / age, 0)",
                U::DivisionByZero,
                "coalesce(if crp == 0 && age == 0 { missing } else { crp / age }, 0)",
            ),
            (
                "log(crp) * 2",
                U::NegativeLog,
                "if crp < 0 { missing } else { log(crp) * 2 }",
            ),
            (
                "sqrt(crp - 1)",
                U::NegativeRoot,
                "if crp - 1 < 0 { missing } else { sqrt(crp - 1) }",
            ),
            (
                "crp ^ 0.5",
                U::NegativePower,
                "if crp < 0 { missing } else { crp^0.5 }",
            ),
            (
                "crp % age",
                U::RemainderByZero,
                "if age == 0 { missing } else { crp % age }",
            ),
            (
                "floor_div(crp, age)",
                U::IntegerDivisionByZero,
                "if age == 0 { missing } else { floor_div(crp, age) }",
            ),
            (
                "crp / crp",
                U::DivisionByZero,
                "if crp == 0 { missing } else { crp / crp }",
            ),
            (
                "log1p(crp)",
                U::NegativeLog,
                "if crp < -1 { missing } else { log1p(crp) }",
            ),
        ] {
            assert_eq!(written(e, cause).as_deref(), Some(expected), "{e}");
        }
    }

    #[test]
    fn a_calculation_with_no_one_fault_has_none() {
        use Undefined as U;
        for (e, cause) in [
            ("crp / age + crp / sbp", U::DivisionByZero),
            ("1 / age", U::DivisionByZero),
            ("crp / 2", U::DivisionByZero),
            ("crp ^ -1", U::DivisionByZero),
            ("crp ^ age", U::NegativePower),
            ("if crp / age > 1 { 1 } else { 2 }", U::DivisionByZero),
            ("crp * 2", U::IntegerOverflow),
        ] {
            assert_eq!(written(e, cause), None, "{e}");
        }
    }
}
