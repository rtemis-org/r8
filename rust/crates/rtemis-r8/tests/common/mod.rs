//! The reader of the IR from a JSON value of its form, shared by the
//! integration tests.

use rtemis_r8::ir::{Mirrored, ReadError};
use rtemis_r8::rules::TypeLookup;

/// The IR of `value`, the JSON value of the form, as `Mirrored::from_form()`
/// reads it.
pub fn from_value<T: Mirrored>(
    value: serde_json::Value,
    lookup: &dyn TypeLookup,
) -> Result<T, ReadError> {
    let form = serde_json::from_value(value).map_err(ReadError::Json)?;
    T::from_form(form, lookup)
}
