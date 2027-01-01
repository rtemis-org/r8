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

/// Whose meaning a `NaN` has in the expression of a filter or of a calculation.
///
/// The compilation of an expression of R gives the same form as that of its core's form,
/// which [`r_meanings()`](super::calc::r_meanings) writes, so that a call compiles its
/// expressions once. A plan holds the core's form, whose hash tells the two meanings apart.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum NanMeaning {
    /// A `NaN` is a number, which a comparison reads and a test for missing values does not.
    #[default]
    Core,
    /// A `NaN` is a missing value where R takes it as one: in a comparison, in `is.na()`, and
    /// beside `na.rm = TRUE`.
    R,
}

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
    use crate::ir::{Logic, TableDef};
    use crate::problem::{Neutral, RSyntax};
    use crate::rules::calc::r_meanings;
    use crate::rules::compile::{Cell, compile_calc, compile_rows};
    use crate::rules::rows::TableNotRead;
    use crate::rules::text::{call_text_in, text_in};
    use crate::rules::{ExprPlace, NanMeaning, NoLookup, NoSession, RowScope, parse};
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
        for place in [ExprPlace::Calculation, ExprPlace::Filter] {
            let columns = def.columns.as_slice();
            assert_eq!(
                compiled(&e, &OfR(&columns), place),
                compiled(&meant, &columns, place),
                "{text}"
            );
        }
        (text_in(&meant, &Neutral), call_text_in(&meant, &Neutral))
    }

    /// The columns of a scope as the expressions of R read them.
    struct OfR<'a>(&'a dyn RowScope);

    impl RowScope for OfR<'_> {
        fn column(&self, name: &str) -> Option<Result<(Cell, Option<String>), TableNotRead>> {
            self.0.column(name)
        }
        fn names(&self) -> Box<dyn Iterator<Item = &str> + '_> {
            self.0.names()
        }
        fn nan_meaning(&self) -> NanMeaning {
            NanMeaning::R
        }
    }

    /// The compiled form of `e`, or the codes and the places of its errors.
    fn compiled(e: &Logic, columns: &dyn RowScope, place: ExprPlace) -> String {
        let rows = match place {
            ExprPlace::Filter => compile_rows(e, None, columns, &NoLookup, true, place),
            _ => compile_calc(e, columns, &NoLookup, false, None, None).map(|calc| calc.rows),
        };
        match rows {
            Ok(rows) => format!("{:?}", rows.invariant),
            Err(errors) => {
                let at = errors.iter().map(|e| (&e.code, &e.path));
                format!("{:?}", at.collect::<Vec<_>>())
            }
        }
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
            ("mean(omit_missing(x))", "mean(omit_missing(x))"),
            ("require_nonmissing(x)", "require_nonmissing(x)"),
            ("1 < x", "1 < nan_to_missing(x)"),
            ("x != 2", "nan_to_missing(x) != 2"),
            (
                "cor(x, n, skip_missing = true)",
                "cor(nan_to_missing(x), n, skip_missing = true)",
            ),
            (
                "if x > 0 { mean(x, skip_missing = true) } else { x }",
                "if nan_to_missing(x) > 0 { mean(nan_to_missing(x), skip_missing = true) } else { x }",
            ),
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
