//! `x[[i]]` of a table with one number: the column at the position `i`, which
//! the core checks ([`rtemis_r8::index::position()`]): a whole number from 1
//! to the number of columns.

use extendr_api::prelude::*;
use rtemis_r8::diagnostic::tables::{IndexRefusal, Part};
use rtemis_r8::problem::{RSyntax, Syntax};

use super::refusal;
use crate::diagnostic::received_of;

/// The position `i` of a column among the columns `names`, checked, for `x[[i]]` of a
/// table, or the refusal of the position. The names are read for the refusal alone, so
/// that the time of a read is the same for a table of any number of columns.
///
/// @param names Character: The names of the table's columns.
/// @param i A number of length 1, a double or an integer.
/// @return Integer: the position, from 1, or a refusal (class `r8_refused`).
/// @keywords internal
/// @noRd
#[extendr]
fn r8_column_at(names: Robj, i: Robj) -> Robj {
    let value = match (i.as_real_slice(), i.as_integer_slice()) {
        (Some(d), _) => d.first().copied().unwrap_or(f64::NAN),
        (_, Some(k)) => k
            .first()
            .filter(|&&k| k != i32::MIN)
            .map_or(f64::NAN, |&k| f64::from(k)),
        _ => f64::NAN,
    };
    let s = RSyntax;
    match rtemis_r8::index::position(value, names.len(), s.base()) {
        Ok(at) => Robj::from(at as i32 + 1),
        Err(fault) => refusal(
            &IndexRefusal {
                argument: "i".to_string(),
                part: Part::Column,
                count: names.len() as u64,
                fault,
                index: received_of(unsafe { i.get() }),
                names: names
                    .as_str_iter()
                    .map(|it| it.map(str::to_string).collect())
                    .unwrap_or_default(),
                one: true,
            }
            .record(&s),
        ),
    }
}

extendr_module! {
    mod column;
    fn r8_column_at;
}
