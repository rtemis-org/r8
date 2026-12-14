//! Python's words for the kinds of value that its view reads
//! (`python/src/view.rs`): the noun of each kind in a Python object.
//! spec: R8/cleanup#typed-messages

use super::kind::{ValueKind, dims_noun};
use std::borrow::Cow;

/// The noun of `kind` in a Python object, `None` for a kind that Python's view
/// does not read.
pub(super) fn form_noun(kind: ValueKind) -> Option<Cow<'static, str>> {
    Some(Cow::Borrowed(match kind {
        ValueKind::Logical => "a logical",
        ValueKind::Integer => "an integer",
        ValueKind::Double => "a number",
        ValueKind::Character => "a string",
        ValueKind::Date => "a date",
        ValueKind::Datetime { .. } => "a date-time with a zone",
        ValueKind::CivilDatetime { .. } => "a date-time without a zone",
        ValueKind::Raw => "bytes",
        ValueKind::Vec => "a sequence",
        ValueKind::Map { .. } => "a dictionary",
        ValueKind::DenseItems => "an array of the type's items",
        ValueKind::DenseDims(n) => return Some(dims_noun(n)),
        ValueKind::Position
        | ValueKind::ZoneAttribute
        | ValueKind::Atomic
        | ValueKind::SemiStructured
        | ValueKind::UnnamedList
        | ValueKind::NamedList
        | ValueKind::MapKey
        | ValueKind::Factor { .. }
        | ValueKind::Level
        | ValueKind::Dense
        | ValueKind::Sparse
        | ValueKind::Table
        | ValueKind::Record
        | ValueKind::Value
        | ValueKind::Extensions => return None,
    }))
}
