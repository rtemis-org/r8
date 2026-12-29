//! The reader of the IR from a JSON value of its form and the document of a type, shared by
//! the integration tests, each of which uses a part of them.
#![allow(dead_code)]

use rtemis_r8::ir::{Mirrored, ReadError};
use rtemis_r8::rules::TypeLookup;

/// The document of the type `ty` with a null: `allow_missing` of an atomic type, and
/// `option` of another.
pub fn nullable(ty: serde_json::Value) -> serde_json::Value {
    let kind = ty["kind"].as_str().unwrap_or_default();
    if !rtemis_r8::ir::build::ATOMIC_KINDS.contains(&kind) {
        return serde_json::json!({"kind": "option", "inner": ty});
    }
    let mut ty = ty;
    ty["allow_missing"] = true.into();
    ty
}

/// The IR of `value`, the JSON value of the form, as `Mirrored::from_form()`
/// reads it.
pub fn from_value<T: Mirrored>(
    value: serde_json::Value,
    lookup: &dyn TypeLookup,
) -> Result<T, ReadError> {
    let form = serde_json::from_value(value).map_err(ReadError::Json)?;
    T::from_form(form, lookup)
}
