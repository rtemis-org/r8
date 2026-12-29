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
pub(crate) mod closure;
mod decl;
mod decl_error;
pub(crate) use decl_error::{DeclErrorKind, DefaultsOf};
pub mod dispatch;
mod document;
mod double;
mod failed;
mod file_call;
pub(crate) mod files;
pub mod fit;
mod impl_key;
pub mod json;
pub mod literal;
pub(crate) mod logic;
mod lower;
pub mod notation;
mod number;
pub(crate) mod program;
mod references;
pub mod source;
mod tagged;
mod tags;
pub mod type_text;
pub(crate) mod types;
mod variant;
mod workflow;

pub(crate) use check::extension_value_invalid_error;
pub use check::{
    DeclError, RSourceRefusal, check_column_type, check_document, check_document_records,
    check_function, check_r_source, check_table_rules, check_trait, check_type, check_workflow,
    is_column_type, problem_line, problem_lines, rule_set, trait_defaults,
};
pub(crate) use check::{Holder, field_table_problems, names_in, problem_line_in};
pub use check::{ambiguity_error, check_nesting};
pub use closure::{Closure, Element, Spelling};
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
pub(crate) use failed::workflow_changed_refusal;
pub use failed::{RulesOf, declaration_refusal};
pub(crate) use file_call::CallFault;
pub use file_call::FileCall;
pub use files::FileFault;
#[doc(hidden)]
pub use files::no_value as no_file_value;
pub use fit::{Connection, connection, fits};
pub use impl_key::ImplKey;
pub use json::Mirrored;
#[cfg(feature = "schema")]
pub use json::schema;
pub use literal::{Literal, LiteralError, LiteralRef, VariantValue};
pub(crate) use logic::CLOSURE_BODY;
pub use logic::{FieldPath, Logic, Operator};
pub(crate) use lower::rules_over_defaults;
pub use lower::{
    InheritedChange, check_default_cycles, check_defaults, check_extends, extend, find_parent,
};
pub use number::{EXACT_DOUBLE, Number};
pub(crate) use program::ProgramFault;
pub use program::{
    Command, Output, ProgramArgument, ProgramInput, ProgramResult, ProgramStep, is_secret_variable,
    number_text, written_table,
};
pub use references::Reference;
pub use tags::check_tags;
pub use types::{Bound, CharacterType, DoubleType, FieldType, IntegerType, Pattern, Resolve};
pub use workflow::{
    Action, Argument, Branch, CalcDef, Callee, Constant, QuestionDef, Step, StepCall, StepValue,
    WorkflowDef,
};
