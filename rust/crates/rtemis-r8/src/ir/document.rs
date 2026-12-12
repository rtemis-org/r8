//! The IR document: a namespace's declarations under the IR's version. Its
//! JSON form is the export of declarations (`r8_declaration()`, the corpus);
//! packages and hosts carry declarations as typed values and the binary
//! record of [`crate::record`].

use serde::{Deserialize, Serialize};

use super::check::DeclError;
use super::decl::{EnumDef, FunctionDef, ImplDef, StructDef, TableDef, TraitDef};
use crate::name::Name;
use crate::rules::TypeLookup;

/// The version of the IR document format that this crate reads and writes.
pub const IR_VERSION: u32 = 1;

/// A struct, an enum, or a table.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum TypeDef {
    /// A struct.
    Struct(StructDef),
    /// An enum.
    Enum(EnumDef),
    /// A table.
    Table(TableDef),
}

impl TypeDef {
    /// The declared name.
    pub fn name(&self) -> &Name {
        match self {
            TypeDef::Struct(s) => &s.name,
            TypeDef::Enum(e) => &e.name,
            TypeDef::Table(t) => &t.name,
        }
    }

    /// The declared version.
    pub fn version(&self) -> u32 {
        match self {
            TypeDef::Struct(s) => s.version,
            TypeDef::Enum(e) => e.version,
            TypeDef::Table(t) => t.version,
        }
    }
}

/// The declarations of one namespace.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[serde(deny_unknown_fields)]
pub struct IrDocument {
    /// The IR format version.
    #[serde(rename = "$ir")]
    #[cfg_attr(feature = "schema", schemars(extend("const" = 1)))]
    pub ir_version: u32,
    /// The namespace the declarations belong to.
    pub namespace: Name,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    /// The structs, the enums, and the tables.
    pub types: Vec<TypeDef>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    /// The traits.
    pub traits: Vec<TraitDef>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    /// The impls.
    pub impls: Vec<ImplDef>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    /// The functions.
    pub functions: Vec<FunctionDef>,
}

/// Why a document could not be read.
#[derive(Debug)]
pub enum ReadError {
    /// The text is not a well-formed IR document.
    Json(serde_json::Error),
    /// The document's format version is not [`IR_VERSION`].
    Version {
        /// The version the document states.
        found: u32,
    },
    /// The document's defaults that are no values of their types, each
    /// `default_invalid` at its JSON Pointer, and the defaults of parameters
    /// without a type, each `param_default`.
    Declaration(Vec<DeclError>),
    /// The document at `index` of a set does not read.
    Document {
        /// The document's position in the set, from 0.
        index: usize,
        /// Why it does not read.
        error: Box<ReadError>,
    },
}

impl std::fmt::Display for ReadError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ReadError::Json(e) => write!(f, "invalid IR document: {e}"),
            ReadError::Version { found } => write!(
                f,
                "IR document version {found} is not supported; this rtemis-r8 reads version {IR_VERSION}"
            ),
            ReadError::Declaration(problems) => {
                f.write_str("invalid IR document:")?;
                for e in problems {
                    write!(f, "\n- {e}")?;
                }
                Ok(())
            }
            ReadError::Document { index, error } => write!(f, "document {index}: {error}"),
        }
    }
}

impl std::error::Error for ReadError {}

impl IrDocument {
    /// Reads an IR document from JSON text, its defaults by their types:
    /// the types that the document declares, then those of `external`
    /// ([`crate::rules::NoLookup`] where the document holds every type that
    /// a default reaches). A default that is no value of its type, or of a
    /// type that neither declares, is [`ReadError::Declaration`].
    /// spec: R8/class-system#ir-document
    pub fn from_json(text: &str, external: &dyn TypeLookup) -> Result<Self, ReadError> {
        super::json::read_document(text, external)
    }

    /// Writes the document as JSON text, with members in declaration order.
    pub fn to_json(&self) -> String {
        serde_json::to_string(self).expect("an IR document always serializes")
    }
}
