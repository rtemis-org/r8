//! The declaration IR: the typed form of structs, enums, traits, and impls
//! that every host builds its types from.
//!
//! A type declared in R reaches `rtemis-r8` as the typed IR, which the
//! binding reads from R's objects; a type declared in Rust with
//! `#[derive(R8)]` gives the same IR; and a package registers its
//! declarations as the binary record of [`crate::record`]. An [`IrDocument`]
//! holds a namespace's declarations, and its JSON form is an export.
//! [`check_document`] reports the problems a document holds on its own.

pub mod build;
mod check;
mod decl;
mod decl_error;
pub(crate) use decl_error::{DeclErrorKind, DefaultsOf};
pub mod dispatch;
mod document;
mod double;
mod failed;
pub mod fit;
mod impl_key;
pub mod json;
pub mod literal;
mod logic;
mod lower;
pub mod notation;
mod number;
pub mod source;
mod tagged;
mod tags;
mod types;

pub use check::ambiguity_error;
pub(crate) use check::extension_value_invalid_error;
pub use check::{
    DeclError, RSourceRefusal, check_column_type, check_document, check_document_records,
    check_function, check_r_source, check_trait, check_type, column_type, declared_column_type,
    is_column_type, is_missing_factor, problem_line, problem_lines, rule_set, trait_defaults,
};
pub(crate) use decl::params_scope;
pub use decl::{
    BaseElement, BaseShape, ClassSystem, Column, ColumnDef, CopySource, EnumDef, FieldDef,
    FunctionDef, HostDefault, ImplDef, ImplMethod, MethodDef, NullArgument, Param, ParamDef,
    RequiredField, ReturnType, RuleDef, SelfMarker, StructDef, TableDef, TraitDef, TypeRef, Typed,
    TypedImplMethod, VariantDef, VariantKind, copy_refusal, field_default, field_default_null,
    like_columns, null_default, same_rules,
};
pub use document::{IR_VERSION, IrDocument, ReadError, TypeDef};
pub use double::{ConstantError, Double};
pub use failed::{RulesOf, declaration_refusal};
pub use fit::fits;
pub use impl_key::ImplKey;
pub use json::Mirrored;
pub(crate) use json::read_set;
pub use literal::{Literal, LiteralError, LiteralRef, VariantValue};
pub use logic::{FieldPath, Logic, Operator};
pub(crate) use lower::rules_over_defaults;
pub use lower::{
    InheritedChange, check_default_cycles, check_defaults, check_extends, extend, find_parent,
};
pub use number::{EXACT_DOUBLE, Number};
pub use tags::check_tags;
pub use types::{Bound, CharacterType, DoubleType, FieldType, IntegerType, Pattern, Resolve};

/// The JSON Schema (draft 2020-12) of the IR document, generated from the
/// forms that read it (`json::forms`). `schemas/ir-v1.schema.json` holds the
/// published copy, and a test keeps the two identical.
#[cfg(feature = "schema")]
pub fn schema() -> serde_json::Value {
    let mut schema = schemars::schema_for!(json::forms::DocumentForm);
    schema.insert(
        "title".to_string(),
        serde_json::json!(format!("R8 IR document, version {IR_VERSION}")),
    );
    schema.to_value()
}
