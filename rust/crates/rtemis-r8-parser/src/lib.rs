//! The parser of R8's rule text, below the runtime (`rtemis-r8`) and its
//! procedural macros (`rtemis-r8-macros`), so that both read one notation of
//! rules.
//!
//! The crate holds the operators of the rule dialect ([`Operator`]), which
//! `rtemis-r8` re-exports as `rtemis_r8::ir::Operator`; the bounds of a rule's
//! expression ([`MAX_EXPRESSION_DEPTH`] and [`INTEGER_MIN`]); and the rules
//! of names ([`check_name`], [`is_identifier`], and [`is_column_name`]). It depends on the
//! standard library alone.
//! spec: R8/cleanup#aggregates-if-val-and--in-r8s-rule-text

mod name;
mod operator;

pub use name::{
    NameErrorKind, R_RESERVED, RUST_UNESCAPABLE, check_name, is_column_name, is_identifier,
};
pub use operator::Operator;

/// The levels that a rule's expression nests at most: a call, an array, and
/// a leaf are one level each. In JSON a level takes at most two containers
/// (`{"op": [...]}`, `{"val": ["a"]}`), and the deepest envelope of an
/// expression, a variant's computed field in a value document's `"$ir"`
/// (the document, `$ir`, the IR document, `types`, the type, `variants`, the
/// variant, `fields`, the field, and `resolve`), ten: 10 + 2 * 58 = 126,
/// within the 127 containers that serde_json reads. The declaration's check
/// (`too_deep`), r8's parser, the record's reader, and the compilers of
/// filters and calculations read it. `rtemis_r8::validate::MAX_NESTING`
/// bounds a value and a field type.
/// spec: R8/cleanup#the-depth-of-a-rule
pub const MAX_EXPRESSION_DEPTH: u32 = 58;

/// The least integer of R8, `-2147483647`: R's integers, whose `i32::MIN` is
/// the missing value.
pub const INTEGER_MIN: i32 = -i32::MAX;
