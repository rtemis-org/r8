//! The JSON form of IR documents, an export: the reader of one document
//! ([`crate::ir::IrDocument::from_json`]) and of a set of documents
//! ([`crate::rules::DocumentSet::from_json`]), the writer of a document
//! ([`crate::ir::IrDocument::to_json`]), and [`Mirrored`], which turns each
//! type of the IR that holds a default or a field type into its form
//! ([`forms`]) and back.
//!
//! A read lowers the forms of each document to the typed IR twice. The
//! first lowering gives the declarations without their defaults; the second
//! reads each default by its type ([`super::Literal::from_tree`]) against the types
//! of the first and then the caller's lookup, so that a default of a struct
//! declared in another document of the set reads by that struct's members.
//! A default without a literal refuses the read with `default_invalid` at
//! its place, and the read returns no document. The writer writes each
//! default in the document form of its type ([`super::Literal::to_tree`]), against
//! the document's types and then the caller's lookup.

pub mod forms;
mod lift;
mod lower;
mod self_describing;

use serde::Deserialize;
use serde::Serialize;
use serde::de::DeserializeOwned;
use serde_json::Value;

use forms::{
    ColumnForm, DocumentForm, EnumForm, FieldForm, FieldTypeForm, FunctionForm, ImplForm,
    MethodForm, ParamDefForm, RequiredFieldForm, StructForm, TableForm, TraitForm, TypeForm,
    WorkflowForm,
};
pub(crate) use lift::Lift;
use lower::Lower;

use super::document::{IR_VERSION, IrDocument, ReadError};
use super::{
    ColumnDef, DeclError, EnumDef, FieldDef, FieldType, FunctionDef, ImplDef, LiteralError, Logic,
    MethodDef, ParamDef, RequiredField, StructDef, TableDef, TraitDef, TypeDef, WorkflowDef,
};
use crate::name::QualifiedName;
use crate::rules::{DocumentSet, NoLookup, TypeLookup};
use crate::tree::Exact;

/// A type of the IR whose JSON form is a type of [`forms`], each default
/// in the document form of its type: the types of the IR that hold a
/// default or a field type. A binding whose declarations cross through
/// serde reads and writes the form, as R's binding does with its lists.
pub trait Mirrored: Sized {
    /// The form of the type.
    type Form: Serialize + DeserializeOwned;

    /// The IR of `form`, each default read by its type against `lookup`. A
    /// default that is no value of its type is [`ReadError::Declaration`],
    /// with the path of each problem below the form.
    fn from_form(form: Self::Form, lookup: &dyn TypeLookup) -> Result<Self, ReadError>;

    /// The form of `self`, each default written by its type against
    /// `lookup`. An error is a default of a type that `lookup` does not
    /// hold, where its form needs the type: a struct, an enum, or the
    /// implementor of a trait.
    fn to_form(&self, lookup: &dyn TypeLookup) -> Result<Self::Form, LiteralError>;
}

/// The IR of one form at the root, its defaults read against `lookup`.
fn lowered<F, T>(lookup: &dyn TypeLookup, lower: F) -> Result<T, ReadError>
where
    F: FnOnce(&mut Lower<'_>) -> T,
{
    let mut problems = Vec::new();
    let out = lower(&mut Lower {
        doc: 0,
        lookup: Some(lookup),
        problems: &mut problems,
        seen: 0,
    });
    if problems.is_empty() {
        Ok(out)
    } else {
        Err(ReadError::Declaration(
            problems.into_iter().map(|(_, e)| e).collect(),
        ))
    }
}

/// The writer of `lookup`, which refuses a default that does not write.
fn writer(lookup: &dyn TypeLookup) -> Lift<'_> {
    Lift {
        lookup,
        lenient: false,
    }
}

macro_rules! mirrored {
    ($ir:ty, $form:ty, $lower:ident, $lift:ident) => {
        impl Mirrored for $ir {
            type Form = $form;

            fn from_form(form: $form, lookup: &dyn TypeLookup) -> Result<Self, ReadError> {
                lowered(lookup, |l| l.$lower(form, ""))
            }

            fn to_form(&self, lookup: &dyn TypeLookup) -> Result<$form, LiteralError> {
                writer(lookup).$lift(self)
            }
        }
    };
}

mirrored!(TypeDef, TypeForm, type_def, type_def);
mirrored!(StructDef, StructForm, struct_def, struct_def);
mirrored!(EnumDef, EnumForm, enum_def, enum_def);
mirrored!(TableDef, TableForm, table_def, table_def);
mirrored!(FieldDef, FieldForm, field, field);
mirrored!(ColumnDef, ColumnForm, column, column);
mirrored!(
    RequiredField,
    RequiredFieldForm,
    required_field,
    required_field
);
mirrored!(FieldType, FieldTypeForm, field_type, field_type);
mirrored!(TraitDef, TraitForm, trait_def, trait_def);
mirrored!(MethodDef, MethodForm, method, method);
mirrored!(ParamDef, ParamDefForm, param, param);
mirrored!(FunctionDef, FunctionForm, function, function);
mirrored!(ImplDef, ImplForm, impl_def, impl_def);
mirrored!(WorkflowDef, WorkflowForm, workflow, workflow);

impl Mirrored for IrDocument {
    type Form = DocumentForm;

    /// The document of `form`, its defaults read against its own types and
    /// then `lookup`.
    fn from_form(form: DocumentForm, lookup: &dyn TypeLookup) -> Result<Self, ReadError> {
        if form.ir_version != IR_VERSION {
            return Err(ReadError::Version {
                found: form.ir_version,
            });
        }
        let shape = lower_shape(0, form.clone());
        let chain = Chain {
            first: &shape,
            then: lookup,
        };
        lowered(&chain, |l| l.document(form))
    }

    /// The form of the document, its defaults written against its own types
    /// and then `lookup`.
    fn to_form(&self, lookup: &dyn TypeLookup) -> Result<DocumentForm, LiteralError> {
        writer(&Chain {
            first: self,
            then: lookup,
        })
        .document(self)
    }
}

/// The writer of the forms that the hashes of declarations and the `$ir`
/// of a value document read: each default written against `lookup`, and
/// `null` where it does not write, a default of a type that `lookup` does
/// not hold.
pub(crate) fn lenient_writer(lookup: &dyn TypeLookup) -> Lift<'_> {
    Lift {
        lookup,
        lenient: true,
    }
}

/// The document of `form` without its defaults: the lookup of the second
/// lowering.
fn lower_shape(doc: usize, form: DocumentForm) -> IrDocument {
    Lower {
        doc,
        lookup: None,
        problems: &mut Vec::new(),
        seen: 0,
    }
    .document(form)
}

/// The forms of the document `text`, of the IR's version.
fn parse(text: &str) -> Result<DocumentForm, ReadError> {
    let form: DocumentForm = serde_json::from_str(text).map_err(ReadError::Json)?;
    if form.ir_version != IR_VERSION {
        return Err(ReadError::Version {
            found: form.ir_version,
        });
    }
    Ok(form)
}

/// The document `text`, its defaults read against its own types and then
/// `external`.
pub(super) fn read_document(
    text: &str,
    external: &dyn TypeLookup,
) -> Result<IrDocument, ReadError> {
    IrDocument::from_form(parse(text)?, external)
}

/// The documents `texts` as one set, their defaults read against the types
/// of every document of the set and then `external`. A problem of a
/// document's form is [`ReadError::Document`] with the document's
/// position; a default without a literal is [`ReadError::Declaration`], its
/// path led by the document's position, as a JSON Pointer into the array of
/// the documents.
fn read_set<S: AsRef<str>>(
    texts: &[S],
    external: &dyn TypeLookup,
) -> Result<DocumentSet, ReadError> {
    let forms = (texts.iter().enumerate())
        .map(|(i, t)| {
            parse(t.as_ref()).map_err(|e| ReadError::Document {
                index: i,
                error: Box::new(e),
            })
        })
        .collect::<Result<Vec<_>, _>>()?;
    let shape = DocumentSet::from(
        (forms.iter().enumerate())
            .map(|(i, f)| lower_shape(i, f.clone()))
            .collect::<Vec<_>>(),
    );
    let chain = Chain {
        first: &shape,
        then: external,
    };
    let mut problems = Vec::new();
    let docs: Vec<IrDocument> = (forms.into_iter().enumerate())
        .map(|(i, f)| {
            Lower {
                doc: i,
                lookup: Some(&chain),
                problems: &mut problems,
                seen: 0,
            }
            .document(f)
        })
        .collect();
    if problems.is_empty() {
        Ok(DocumentSet::from(docs))
    } else {
        Err(ReadError::Declaration(
            problems
                .into_iter()
                .map(|(i, e)| DeclError {
                    path: format!("/{i}{}", e.path),
                    ..e
                })
                .collect(),
        ))
    }
}

impl serde::Serialize for FieldType {
    /// The form of the type ([`Mirrored::to_form`]), each default of a
    /// column written without a lookup; a column holds a scalar or a factor,
    /// whose form needs none.
    fn serialize<S: serde::Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        self.to_form(&NoLookup)
            .map_err(serde::ser::Error::custom)?
            .serialize(s)
    }
}

impl<'de> serde::Deserialize<'de> for FieldType {
    /// The type of its form ([`Mirrored::from_form`]), each default of a
    /// column read without a lookup.
    fn deserialize<D: serde::Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        let form = <FieldTypeForm as serde::Deserialize>::deserialize(d)?;
        FieldType::from_form(form, &NoLookup).map_err(serde::de::Error::custom)
    }
}

#[cfg(feature = "schema")]
impl schemars::JsonSchema for FieldType {
    fn schema_name() -> std::borrow::Cow<'static, str> {
        FieldTypeForm::schema_name()
    }
    fn json_schema(g: &mut schemars::SchemaGenerator) -> schemars::Schema {
        FieldTypeForm::json_schema(g)
    }
}

/// The declarations of `first`, such as those of the documents read, then those
/// of `then`.
pub(crate) struct Chain<'a> {
    pub(crate) first: &'a dyn TypeLookup,
    pub(crate) then: &'a dyn TypeLookup,
}

impl Chain<'_> {
    /// The lookup that declares the trait `tr`: `first` where it declares it or
    /// `then` does not.
    fn of_trait(&self, tr: &QualifiedName) -> &dyn TypeLookup {
        if self.first.trait_of(tr).is_none() && self.then.trait_of(tr).is_some() {
            self.then
        } else {
            self.first
        }
    }
}

impl TypeLookup for Chain<'_> {
    fn find(&self, name: &QualifiedName) -> Option<&TypeDef> {
        self.first.find(name).or_else(|| self.then.find(name))
    }

    fn implementor<'v>(
        &self,
        tr: &QualifiedName,
        member: &dyn Fn(&str) -> Option<&'v str>,
    ) -> Result<(QualifiedName, String), crate::rules::ImplementorError> {
        self.of_trait(tr).implementor(tr, member)
    }

    fn type_member(&self, tr: &QualifiedName) -> &str {
        self.of_trait(tr).type_member(tr)
    }

    fn impls_of(&self, tr: &QualifiedName) -> Vec<&ImplDef> {
        let mut out = self.first.impls_of(tr);
        out.extend(self.then.impls_of(tr));
        out
    }

    fn trait_of(&self, tr: &QualifiedName) -> Option<&TraitDef> {
        self.first.trait_of(tr).or_else(|| self.then.trait_of(tr))
    }

    fn function_of(&self, f: &QualifiedName) -> Option<&FunctionDef> {
        self.first
            .function_of(f)
            .or_else(|| self.then.function_of(f))
    }

    fn held_documents(&self) -> Vec<&IrDocument> {
        let mut out = self.first.held_documents();
        out.extend(self.then.held_documents());
        out
    }

    fn descendants_of(&self, ty: &QualifiedName) -> Vec<QualifiedName> {
        let mut out = self.first.descendants_of(ty);
        out.extend(self.then.descendants_of(ty));
        out
    }

    fn is_stale(&self, ty: &QualifiedName) -> bool {
        self.first.is_stale(ty) || self.then.is_stale(ty)
    }
}

#[cfg(test)]
mod tests;

/// The readers of the IR from a JSON value of its form, for the crate's
/// tests; the crate `rtemis-r8-tests` holds its own (`tests/common/mod.rs`).
/// The JSON Schema (draft 2020-12) of the IR document, generated from the
/// forms that read it ([`forms`]). `schemas/ir-v1.schema.json` holds the
/// published copy, and a test keeps the two identical.
#[cfg(feature = "schema")]
pub fn schema() -> serde_json::Value {
    let mut schema = schemars::schema_for!(DocumentForm);
    schema.insert(
        "title".to_string(),
        serde_json::json!(format!("R8 IR document, version {IR_VERSION}")),
    );
    schema.to_value()
}

impl DocumentSet {
    /// Reads the IR documents `texts`, JSON text, as one set: the defaults
    /// of each by their types, those that the set declares and then those
    /// of `external` ([`crate::rules::NoLookup`] where the set holds every
    /// type that a default reaches). A document that does not read is
    /// [`crate::ir::ReadError::Document`] with its position; a default that
    /// is no value of its type is [`crate::ir::ReadError::Declaration`], its
    /// path led by its document's position.
    pub fn from_json<S: AsRef<str>>(
        texts: &[S],
        external: &dyn TypeLookup,
    ) -> Result<DocumentSet, ReadError> {
        read_set(texts, external)
    }

    /// Whether the IR documents `written` read to the declarations of the
    /// IR documents `original`, each set read as [`DocumentSet::from_json`]
    /// reads it: `None` where `original` does not read, and `Some(false)`
    /// where `written` does not read or reads to other declarations. The two
    /// sets are equal by `==` of their typed IR, each type's declaration by
    /// [`crate::identity::equal_declaration`], under which a default of `-0`
    /// and one of `0` are one declaration, with one declaration hash. The
    /// test of a round trip of IR documents through another tool's JSON, such
    /// as JavaScript's, jsonlite, and Python's `json`.
    pub fn reads_same<S: AsRef<str>>(original: &[S], written: &[S]) -> Option<bool> {
        let read = |texts: &[S]| DocumentSet::from_json(texts, &NoLookup).ok();
        let same = |a: &IrDocument, b: &IrDocument| {
            a == b
                || (a.ir_version == b.ir_version
                    && a.namespace == b.namespace
                    && a.traits == b.traits
                    && a.impls == b.impls
                    && a.functions == b.functions
                    && a.workflows == b.workflows
                    && a.types.len() == b.types.len()
                    && (a.types.iter().zip(&b.types))
                        .all(|(x, y)| crate::identity::equal_declaration(x, y)))
        };
        let original = read(original)?;
        Some(read(written).is_some_and(|w| {
            let (a, b) = (original.documents(), w.documents());
            a.len() == b.len() && a.iter().zip(b).all(|(x, y)| same(x, y))
        }))
    }
}

impl Logic {
    /// The expression as a JSON value, in R8's JSON form of a number without
    /// a declared type: an integer as `{"$integer": n}`, a double plain.
    pub fn to_value(&self) -> Value {
        serde_json::to_value(self).expect("an expression serializes")
    }

    /// The expression of a JSON value, its numbers in R8's JSON form
    /// ([`crate::semi_structured::read_json_numbers`]), or every refusal of a
    /// form outside the dialect, each at its JSON Pointer from the value's
    /// root ([`crate::rules::read()`]).
    pub fn from_value(v: &Value) -> Result<Logic, Vec<crate::rules::RuleError>> {
        let mut t = Exact::deserialize(v).expect("a JSON value is a tree").0;
        crate::semi_structured::read_json_numbers(&mut t);
        crate::rules::read(&t, "")
    }
}

#[cfg(test)]
pub(crate) mod test_support {
    use serde::Deserialize;

    use super::{LiteralError, Mirrored, ReadError, TypeLookup};
    use crate::tree::{Exact, Tree};

    /// The tree of the JSON value `v`, its numbers kept as written.
    pub(crate) fn tree(v: &serde_json::Value) -> Tree {
        Exact::deserialize(v).expect("a JSON value is a tree").0
    }

    /// The document of the type `ty` with a null: `allow_missing` of an atomic type, and
    /// `option` of another.
    pub(crate) fn nullable(ty: serde_json::Value) -> serde_json::Value {
        let kind = ty["kind"].as_str().unwrap_or_default();
        if !crate::ir::build::ATOMIC_KINDS.contains(&kind) {
            return serde_json::json!({"kind": "option", "inner": ty});
        }
        let mut ty = ty;
        ty["allow_missing"] = true.into();
        ty
    }

    /// The IR of `value`, the JSON value of the form, as
    /// [`Mirrored::from_form`] reads it.
    pub(crate) fn from_value<T: Mirrored>(
        value: serde_json::Value,
        lookup: &dyn TypeLookup,
    ) -> Result<T, ReadError> {
        let form = serde_json::from_value(value).map_err(ReadError::Json)?;
        T::from_form(form, lookup)
    }

    /// The JSON value of the form of `x`, as [`Mirrored::to_form`] writes
    /// it.
    pub(crate) fn to_value<T: Mirrored>(
        x: &T,
        lookup: &dyn TypeLookup,
    ) -> Result<serde_json::Value, LiteralError> {
        let form = x.to_form(lookup)?;
        Ok(serde_json::to_value(form).expect("a form serializes"))
    }

    /// Validates a value's JSON form against a field type, as a field's default
    /// is checked; `null` is valid for `option()` only. The tests' entry to
    /// [`crate::validate::validate_field_access`].
    pub(crate) fn validate_field(
        value: &serde_json::Value,
        ty: &crate::ir::FieldType,
        lookup: &dyn TypeLookup,
    ) -> Vec<crate::validate::ValueError> {
        let mut cache = crate::validate::RuleCache::new();
        let value = crate::access::Json::new(value);
        crate::validate::validate_field_access(value, ty, lookup, &mut cache)
    }
}
