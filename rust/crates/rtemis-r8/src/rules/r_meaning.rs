//! The meaning of an expression that R captures, written out in the core's form.
//!
//! R takes a `NaN` as a missing value where it compares it, where `is.na()` tests it, and
//! where `na.rm = TRUE` leaves the missing values out. The core tells the two apart, so the
//! expression over the columns of a table takes `nan_to_missing()` around each operand of
//! doubles in these places:
//!
//! | R | The core's form |
//! |---|---|
//! | `x > 0` | `nan_to_missing(x) > 0.0` |
//! | `is.na(x)` | `is_missing(nan_to_missing(x))` |
//! | `mean(x, na.rm = TRUE)` | `mean(nan_to_missing(x), skip_missing = true)` |
//!
//! `%in%` is as it is, since R's gives no missing value. The rule of a type has the core's
//! meaning in every host, since one type is one check.

use super::compile::doubles_tested;
use super::{ExprPlace, RowScope, TypeLookup};
use crate::ir::build::call;
use crate::ir::{Logic, Operator};

/// Whether R takes a `NaN` among the operands of `op` as a missing value: in a comparison, in
/// `is.na()`, and beside `na.rm = TRUE`.
fn takes_nan_as_missing(op: Operator) -> bool {
    use Operator as O;
    matches!(
        op,
        O::StrictEq | O::StrictNe | O::Lt | O::Le | O::Gt | O::Ge | O::IsNa | O::NaRm
    )
}

/// Whether `e` holds an operation of [`takes_nan_as_missing()`].
pub(super) fn differs(e: &Logic) -> bool {
    match e {
        Logic::Call { op, args } => takes_nan_as_missing(*op) || args.iter().any(differs),
        Logic::Closure(c) => differs(c.body()),
        _ => false,
    }
}

/// `(expression of R, columns) -> the core's form`: `e` with `nan_to_missing()` around each
/// operand of doubles whose `NaN` R takes as a missing value. An expression that does not
/// compile is given back as it is, for the refusal of the call that takes it.
pub(super) fn r_meaning(
    e: &Logic,
    columns: &dyn RowScope,
    lookup: &dyn TypeLookup,
    place: ExprPlace,
) -> Logic {
    match doubles_tested(e, columns, lookup, place) {
        Some(at) if !at.is_empty() => within(e, &at),
        _ => e.clone(),
    }
}

/// `e` with `nan_to_missing()` around each part whose address is among `at`.
fn within(e: &Logic, at: &[*const Logic]) -> Logic {
    let inner = e.map_operands(&mut |x| within(x, at));
    match at.contains(&std::ptr::from_ref(e)) {
        true => call(Operator::NanToMissing, vec![inner]),
        false => inner,
    }
}

/// `(the core's form) -> expression of R`: `e` without the `nan_to_missing()` that
/// [`r_meaning`] writes, for a message of a call in R.
pub(super) fn as_r_writes(e: &Logic) -> Logic {
    let takes = matches!(e, Logic::Call { op, .. } if takes_nan_as_missing(*op));
    e.map_operands(&mut |x| match x {
        Logic::Call {
            op: Operator::NanToMissing,
            args,
        } if takes && args.len() == 1 => as_r_writes(&args[0]),
        x => as_r_writes(x),
    })
}

#[cfg(test)]
mod tests {
    use crate::access::Json;
    use crate::ir::TableDef;
    use crate::problem::{Neutral, RSyntax};
    use crate::rules::calc::r_meanings;
    use crate::rules::text::{call_text_in, text_in};
    use crate::rules::{ExprPlace, NoLookup, NoSession, parse};
    use serde_json::json;

    /// The form of `text`, r8's text of a calculation, over a column of doubles `x`, of
    /// integers `n`, and of strings `s`, and its text in R.
    fn meant(text: &str) -> (String, String) {
        let column = |n: &str, kind: &str| json!({"name": n, "type": {"kind": kind}});
        let def: TableDef = crate::ir::json::test_support::from_value(
            json!({"name": "T", "version": 1, "columns": [
                column("x", "double"), column("n", "integer"), column("s", "character")
            ]}),
            &NoLookup,
        )
        .unwrap();
        let rows = json!({"$length": 1, "x": [0.5], "n": [1], "s": ["a"]});
        let e = parse(text, ExprPlace::Calculation, &NoSession).unwrap();
        let place = ExprPlace::Calculation;
        let meant = r_meanings(Json::new(&rows), &def, &[&e], place, &NoLookup).remove(0);
        assert_eq!(call_text_in(&meant, &RSyntax), text_in(&e, &RSyntax));
        (text_in(&meant, &Neutral), call_text_in(&meant, &Neutral))
    }

    #[test]
    fn a_nan_is_missing_where_r_compares_tests_or_leaves_out() {
        for (given, form) in [
            ("x > 0", "nan_to_missing(x) > 0"),
            ("is_missing(x)", "is_missing(nan_to_missing(x))"),
            (
                "mean(x, skip_missing = true)",
                "mean(nan_to_missing(x), skip_missing = true)",
            ),
            ("x / n > x", "nan_to_missing(x / n) > nan_to_missing(x)"),
        ] {
            let (meant, in_r8) = meant(given);
            assert_eq!(meant, form);
            assert_eq!(in_r8, form, "r8's own text keeps each call");
        }
    }

    #[test]
    fn an_expression_whose_nan_r_and_the_core_take_alike_is_as_given() {
        for text in [
            "n > 0",
            "s == \"a\"",
            "is_nan(x)",
            "x + 1",
            "mean(x)",
            "x > \"a\"",
        ] {
            assert_eq!(meant(text).0, text);
        }
    }
}
