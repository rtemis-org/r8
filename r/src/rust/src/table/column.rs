//! `x[[i]]` of a table with one number: the column at the position `i`, which
//! the core checks ([`rtemis_r8::index::position()`]): a whole number from 1
//! to the number of columns.
//!
//! spec: R8/raven#operations

use extendr_api::prelude::*;
use rtemis_r8::diagnostic::tables::{IndexRefusal, Part};
use rtemis_r8::problem::{RSyntax, Syntax};

use super::refusal;
use crate::diagnostic::received_of;

/// The name of the column at the position `i` among the columns `names`, for
/// `x[[i]]` of a table, or the refusal of the position.
///
/// @param names Character: The names of the table's columns.
/// @param i A number of length 1, a double or an integer.
/// @return Character: the column's name, or a refusal (class `r8_refused`).
/// @keywords internal
/// @noRd
#[extendr]
fn r8_column_at(names: Robj, i: Robj) -> Robj {
    let names: Vec<String> = names
        .as_str_iter()
        .map(|it| it.map(str::to_string).collect())
        .unwrap_or_default();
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
        Ok(at) => Robj::from(names[at as usize].as_str()),
        Err(fault) => refusal(
            &IndexRefusal {
                argument: "i".to_string(),
                part: Part::Column,
                count: names.len() as u64,
                fault,
                index: received_of(unsafe { i.get() }),
                names,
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
