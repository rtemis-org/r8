//! The forms of an IR document: one type for each type of the IR that holds
//! a default or a field type, in the members of the document's JSON, with
//! each default as the [`Tree`] that the document writes. A form is read
//! and written by its derives, and [`super::Mirrored`] turns it into its IR
//! type and back, each default by its type; a binding whose declarations
//! cross through serde reads and writes the forms, as R's binding does with
//! its lists. An extension's value takes the form of a literal in the kinds
//! without a declared type ([`SelfDescribing`]). The other types of the IR
//! (bounds, names, rules, positions of impls) are read and written by their
//! own derives. Each form
//! takes its IR type's name in the JSON Schema of the document
//! (`crate::ir::schema()`, of the feature `schema`).

use std::collections::BTreeMap;
use std::fmt;

use serde::de::{self, Unexpected, Visitor};
use serde::{Deserialize, Deserializer, Serialize};
#[cfg(feature = "schema")]
use serde_json::Value;

pub use super::self_describing::SelfDescribing;
pub use crate::ir::decl::ColumnName;
use crate::ir::decl::{default_tag, is_false, is_true, is_zero, yes};
use crate::ir::types::is_default_keys;
use crate::ir::{
    CharacterType, ClassSystem, DoubleType, FieldPath, HostDefault, IntegerType, Logic, Resolve,
    SelfMarker, TypeRef, Typed,
};
use crate::name::{MethodName, Name, QualifiedName};
use crate::tree::Tree;

/// Namespaced extensions, each value in the form of a literal in the kinds
/// without a declared type.
pub type Extensions = BTreeMap<String, SelfDescribing>;

/// A field's extensions, or `None` for an empty object.
#[allow(clippy::box_collection)]
fn extensions_or_none<'de, D: serde::Deserializer<'de>>(
    d: D,
) -> Result<Option<Box<Extensions>>, D::Error> {
    let m = Extensions::deserialize(d)?;
    Ok((!m.is_empty()).then(|| Box::new(m)))
}

/// A count of a type (`min_length`, `max_length`, `nrow`, `ncol`, and an
/// extent of `dim`): a whole number from 0 to 4,294,967,295. A document writes
/// an integer; a host's form may hold a whole double as well
/// ([`crate::semi_structured::in_host_form`]), as R holds a count from 2^31,
/// which serde's buffer of a tagged type gives as a double.
struct Count(u32);

impl<'de> Deserialize<'de> for Count {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        struct V;
        impl Visitor<'_> for V {
            type Value = Count;
            fn expecting(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
                f.write_str("u32")
            }
            fn visit_u64<E: de::Error>(self, v: u64) -> Result<Count, E> {
                (u32::try_from(v).map(Count))
                    .map_err(|_| E::invalid_value(Unexpected::Unsigned(v), &self))
            }
            fn visit_i64<E: de::Error>(self, v: i64) -> Result<Count, E> {
                (u32::try_from(v).map(Count))
                    .map_err(|_| E::invalid_value(Unexpected::Signed(v), &self))
            }
            fn visit_f64<E: de::Error>(self, v: f64) -> Result<Count, E> {
                let whole = v.fract() == 0.0 && (0.0..=f64::from(u32::MAX)).contains(&v);
                if whole && crate::semi_structured::reads_host_form() {
                    Ok(Count(v as u32))
                } else {
                    Err(E::invalid_type(Unexpected::Float(v), &self))
                }
            }
        }
        // serde's buffer gives a double to no integer method.
        d.deserialize_any(V)
    }
}

/// The [`Count`] of a member, or `None` for `null`.
fn count<'de, D: Deserializer<'de>>(d: D) -> Result<Option<u32>, D::Error> {
    Ok(Option::<Count>::deserialize(d)?.map(|c| c.0))
}

/// The [`Count`]s of a member, or `None` for `null`.
fn counts<'de, D: Deserializer<'de>>(d: D) -> Result<Option<Box<[u32]>>, D::Error> {
    let xs = Option::<Vec<Count>>::deserialize(d)?;
    Ok(xs.map(|xs| xs.into_iter().map(|c| c.0).collect()))
}

/// The declarations of one namespace.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "IrDocument"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct DocumentForm {
    /// The IR format version.
    #[serde(rename = "$ir")]
    #[cfg_attr(feature = "schema", schemars(extend("const" = 1)))]
    pub ir_version: u32,
    /// The namespace the declarations belong to.
    pub namespace: Name,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    /// The structs, the enums, and the tables.
    pub types: Vec<TypeForm>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    /// The traits.
    pub traits: Vec<TraitForm>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    /// The impls.
    pub impls: Vec<ImplForm>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    /// The functions.
    pub functions: Vec<FunctionForm>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    /// The workflows.
    pub workflows: Vec<WorkflowForm>,
}

/// A struct, an enum, or a table.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "TypeDef"))]
#[serde(tag = "kind", rename_all = "snake_case", remote = "Self")]
pub enum TypeForm {
    /// A struct.
    Struct(StructForm),
    /// An enum.
    Enum(EnumForm),
    /// A table.
    Table(TableForm),
}

crate::ir::tagged::text_tagged!(TypeForm, "kind");

/// A field of a struct, a struct variant, or a trait's required fields, and
/// the field of a table column.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "FieldDef"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct FieldForm {
    /// The field's name.
    pub name: Name,
    #[serde(rename = "type")]
    /// The field's type.
    pub ty: FieldTypeForm,
    /// The field's default in the document form of its type, its numbers
    /// kept as written; `null` is a member present, the null of an option,
    /// which the reader holds as the default of an option of a scalar type
    /// and as no default of an option of another type.
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "crate::tree::exact_present"
    )]
    #[cfg_attr(feature = "schema", schemars(with = "Option<Value>"))]
    pub default: Option<Box<Tree>>,
    #[serde(default)]
    /// The field's description.
    pub description: Box<str>,
    #[serde(default, skip_serializing_if = "is_false")]
    /// The value is withheld in prints, problems, rule violations, and
    /// messages; the declaration record keeps the flag.
    pub sensitive: bool,
    /// The unit as it is written for a reader, such as `"mg/L"` or `"mmHg"`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub unit: Option<Box<str>>,
    /// Who fills the absent value of a struct field of type `option()`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub resolve: Option<Resolve>,
    /// The ancestor that declared the field, for a field that `extends`
    /// flattened into a child.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub inherited_from: Option<Box<QualifiedName>>,
    /// Namespaced extensions, such as `"rtemis:tunable"`, which R8 stores and
    /// exports and does not interpret.
    #[allow(clippy::box_collection)]
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "extensions_or_none"
    )]
    #[cfg_attr(
        feature = "schema",
        schemars(with = "BTreeMap<String, crate::semi_structured::SemiStructuredForm>")
    )]
    pub extensions: Option<Box<Extensions>>,
}

/// The form of a [`crate::ir::ColumnDef`]: the members of its field, with
/// `unique` and `required`.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "ColumnDef"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct ColumnForm {
    /// The column's name.
    pub name: ColumnName,
    /// The column's type.
    #[serde(rename = "type")]
    pub ty: FieldTypeForm,
    /// The column's default, as a field's.
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "crate::tree::exact_present"
    )]
    #[cfg_attr(feature = "schema", schemars(with = "Option<Value>"))]
    pub default: Option<Box<Tree>>,
    /// The column's description.
    #[serde(default)]
    pub description: Box<str>,
    /// The column's cells are withheld in prints, problems, rule violations,
    /// and messages; the declaration record keeps the flag.
    #[serde(default, skip_serializing_if = "is_false")]
    pub sensitive: bool,
    /// The unit as it is written for a reader, such as `"mg/L"` or `"mmHg"`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub unit: Option<Box<str>>,
    /// The column's values are distinct.
    #[serde(default, skip_serializing_if = "is_false")]
    pub unique: bool,
    /// The column is present in every table.
    #[serde(default = "yes", skip_serializing_if = "is_true")]
    pub required: bool,
    /// Namespaced extensions that R8 stores and exports and does not
    /// interpret.
    #[allow(clippy::box_collection)]
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "extensions_or_none"
    )]
    #[cfg_attr(
        feature = "schema",
        schemars(with = "BTreeMap<String, crate::semi_structured::SemiStructuredForm>")
    )]
    pub extensions: Option<Box<Extensions>>,
}

/// A field that every implementor of a trait has: a struct field of this
/// name whose type fits `ty` ([`crate::ir::fit::fits`]).
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "RequiredField"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct RequiredFieldForm {
    /// The field's name.
    pub name: Name,
    /// The type the implementor's field fits.
    #[serde(rename = "type")]
    pub ty: FieldTypeForm,
    /// What the field holds.
    #[serde(default)]
    pub description: Box<str>,
}

/// `new_struct()`: a product type.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "StructDef"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct StructForm {
    /// The struct's name.
    pub name: Name,
    #[serde(default)]
    /// The struct's description.
    pub description: String,
    /// The struct's version, which a document of a value records in `$types`.
    pub version: u32,
    /// The fields, in declaration order.
    pub fields: Vec<FieldForm>,
    /// The parent, whose fields are flattened into `fields`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub extends: Option<QualifiedName>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    /// The rules every value satisfies.
    pub rules: Vec<RuleForm>,
    /// Namespaced extensions that R8 stores and exports and does not
    /// interpret.
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    #[cfg_attr(
        feature = "schema",
        schemars(with = "BTreeMap<String, crate::semi_structured::SemiStructuredForm>")
    )]
    pub extensions: Extensions,
}

/// `new_table_type()`: a table type, whose values hold their columns, each a
/// vector of the cells of one type, all of one length.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "TableDef"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct TableForm {
    /// The table's name.
    pub name: Name,
    #[serde(default)]
    /// The table's description.
    pub description: String,
    /// The table's version, which a document of a value records in `$types`.
    pub version: u32,
    /// The declared columns, in declaration order.
    pub columns: Vec<ColumnForm>,
    /// Columns other than the declared ones are admitted, after them.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub open: bool,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    /// The rules every row satisfies, which read the row's cells by name.
    pub rules: Vec<RuleForm>,
    /// Namespaced extensions that R8 stores and exports and does not
    /// interpret.
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    #[cfg_attr(
        feature = "schema",
        schemars(with = "BTreeMap<String, crate::semi_structured::SemiStructuredForm>")
    )]
    pub extensions: Extensions,
}

/// The kind of an enum variant.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "VariantKind"))]
#[serde(
    tag = "kind",
    rename_all = "snake_case",
    deny_unknown_fields,
    remote = "Self"
)]
pub enum VariantKindForm {
    /// A unit variant, written as its name.
    Unit,
    /// A struct variant, written as an object with the enum's tag member.
    Struct {
        /// The variant's fields.
        fields: Vec<FieldForm>,
        #[serde(default, skip_serializing_if = "Vec::is_empty")]
        /// The rules every value of the variant satisfies.
        rules: Vec<RuleForm>,
    },
    /// A newtype variant, `variant(of = S)`: one value of the named struct
    /// `of`, written as that struct's object with the enum's tag member added.
    /// In R the value is the struct's value itself.
    Newtype {
        /// The wrapped struct.
        of: QualifiedName,
    },
}

crate::ir::tagged::text_tagged!(VariantKindForm, "kind");

/// A variant of an enum.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "VariantDef"))]
#[serde(remote = "Self")]
pub struct VariantForm {
    /// The variant's name.
    pub name: Name,
    #[serde(default)]
    /// The variant's description.
    pub description: String,
    #[serde(flatten)]
    /// The variant's kind and its members.
    pub kind: VariantKindForm,
}

/// `new_enum()`: a sum type.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "EnumDef"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct EnumForm {
    /// The enum's name.
    pub name: Name,
    #[serde(default)]
    /// The enum's description.
    pub description: String,
    /// The member that holds the variant name of a struct variant.
    #[serde(default = "default_tag")]
    pub tag: Name,
    /// The enum's version, which a document of a value records in `$types`.
    pub version: u32,
    /// The variants, in declaration order.
    pub variants: Vec<VariantForm>,
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    /// Namespaced extensions that R8 stores and exports and does not interpret.
    #[cfg_attr(
        feature = "schema",
        schemars(with = "BTreeMap<String, crate::semi_structured::SemiStructuredForm>")
    )]
    pub extensions: Extensions,
}

/// A trait method's parameter: its name, or an object that also gives
/// whether the method dispatches on it, its type, its default, or its
/// description.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "ParamDef"))]
#[serde(untagged)]
pub enum ParamDefForm {
    /// An untyped parameter that is not marked as dispatched.
    Name(String),
    /// A parameter with any of a dispatch mark, a type, a default, and a
    /// description; the check refuses this form with the name alone.
    Full(ParamForm),
}

/// The object form of a [`crate::ir::ParamDef`].
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "Param"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct ParamForm {
    /// The parameter's name, a syntactic R name or `...`.
    pub name: String,
    /// The method dispatches on the type of the parameter's argument.
    #[serde(default, skip_serializing_if = "is_false")]
    pub dispatch: bool,
    /// The parameter's type, which every argument satisfies.
    #[serde(rename = "type", default, skip_serializing_if = "Option::is_none")]
    pub ty: Option<FieldTypeForm>,
    /// The parameter's default in its JSON form, for a typed parameter: a
    /// value of its type, or `null` at a parameter of type `option()`, which
    /// is the missing value of an option of a scalar type and no value of an
    /// option of another type, whose one default it is. A parameter with
    /// none of `default`, `decided_default`, and `host_default` is
    /// required.
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "crate::tree::exact_present"
    )]
    #[cfg_attr(feature = "schema", schemars(with = "Option<Value>"))]
    pub default: Option<Box<Tree>>,
    /// The parameter's default as an expression of one host's language,
    /// evaluated at each call that omits the argument, for a parameter
    /// without a type. A call from that host may omit the argument; a call
    /// from any other host supplies it.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub host_default: Option<HostDefault>,
    /// The function decides the value of the argument where a call omits
    /// it: the body receives the host's null (R's `NULL`, Python's `None`)
    /// and decides the value from the other arguments and the system it
    /// runs on, by the rule that `description` states. A parameter so
    /// marked has a type that is no option, a description, and no other
    /// default; the IR holds no expression of the value.
    #[serde(default, skip_serializing_if = "is_false")]
    pub decided_default: bool,
    /// The parameter's default as an expression of the rule dialect over the
    /// typed parameters, which every host evaluates the same; reserved, and
    /// refused by the check.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub compute: Option<Logic>,
    /// The parameter's description.
    #[serde(default, skip_serializing_if = "str::is_empty")]
    pub description: Box<str>,
    /// The earlier parameter, of a table type or of `dyn(R8::Table)`, whose
    /// columns this parameter's strings name.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub columns_of: Option<Box<str>>,
}

/// The value a method returns: a field type, or `Self`, the type of the
/// method's first dispatched argument.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "ReturnType"))]
#[serde(untagged)]
pub enum ReturnTypeForm {
    /// `"Self"`.
    SelfType(SelfMarker),
    /// A field type.
    Type(Box<FieldTypeForm>),
}

/// A trait method's signature.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "MethodDef"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct MethodForm {
    /// The method's name.
    pub name: MethodName,
    #[serde(default)]
    /// The method's description.
    pub description: String,
    /// The parameters, in order; `...`, through which each method takes
    /// named arguments of its own, is last. Without a dispatch mark on any
    /// parameter, the method dispatches on its first.
    pub params: Vec<ParamDefForm>,
    /// The number of parameters, from the first, that an argument matches
    /// by its position or by its name; each later parameter, other than
    /// `...`, matches an argument by its full name alone, and a call refuses
    /// an argument by position beyond them. Absent, every parameter is
    /// positional. R writes the boundary as `...` in the generic's formals,
    /// and Python as `*`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub positional: Option<usize>,
    /// The type of the value the method returns, which every call
    /// satisfies.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub return_type: Option<ReturnTypeForm>,
    /// The method draws random numbers.
    #[serde(default, skip_serializing_if = "is_false")]
    pub stochastic: bool,
    /// The trait supplies a default implementation.
    #[serde(default, skip_serializing_if = "is_false")]
    pub has_default_impl: bool,
    /// The rules over the typed parameters, which every call satisfies after
    /// each argument satisfies its type.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub rules: Vec<RuleForm>,
    /// The guarantees over the typed parameters and `.result`, the value
    /// returned, which every call satisfies after the value satisfies
    /// `return_type`. Their IDs are a set of their own.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub ensures: Vec<RuleForm>,
}

/// `new_trait()`: behavior that types implement.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "TraitDef"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct TraitForm {
    /// The trait's name.
    pub name: Name,
    #[serde(default)]
    /// The trait's description.
    pub description: String,
    /// The methods.
    pub methods: Vec<MethodForm>,
    /// Fields every implementing struct has, each of a type that the
    /// struct's field fits.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub required_fields: Vec<RequiredFieldForm>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    /// The traits every implementor also implements.
    pub supertraits: Vec<QualifiedName>,
    /// The member that names an implementor in JSON; without it, `"$type"`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub tag: Option<Name>,
    /// The trait of a generic declared by `generic()`: one method, named as
    /// the trait.
    #[serde(default, skip_serializing_if = "is_false")]
    pub generic: bool,
    /// The number of type parameters the trait declares beside its
    /// dispatched positions, which an impl gives after the dispatched types
    /// in `type_args`: 1 for the standard trait `From(source)`.
    #[serde(default, skip_serializing_if = "is_zero")]
    pub extra_type_params: u8,
}

/// The version of a function whose document states none.
fn first_version() -> u32 {
    1
}

fn is_first_version(version: &u32) -> bool {
    *version == first_version()
}

/// `new_function()`: a function with typed parameters, called by its name.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "FunctionDef"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct FunctionForm {
    /// The function's name.
    pub name: Name,
    #[serde(default)]
    /// The function's description.
    pub description: String,
    /// The function's version, from 1. The author raises it where equal
    /// arguments give another result, and not for a release of the package, a
    /// change of its speed, or another message.
    #[serde(default = "first_version", skip_serializing_if = "is_first_version")]
    pub version: u32,
    /// The parameters, in order; none dispatches, and `...`, through which
    /// the body takes further arguments, is last.
    pub params: Vec<ParamDefForm>,
    /// The number of parameters, from the first, that an argument matches
    /// by its position or by its name, as for a method
    /// ([`crate::ir::MethodDef::positional`]). Absent, every parameter is positional.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub positional: Option<usize>,
    /// The type of the value the function returns, which every call
    /// satisfies; a field type, never `Self`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub return_type: Option<ReturnTypeForm>,
    /// The rules over the typed parameters, which every call satisfies after
    /// each argument satisfies its type.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub rules: Vec<RuleForm>,
    /// The guarantees over the typed parameters and `.result`, the value
    /// returned, which every call satisfies after the value satisfies
    /// `return_type`. Their IDs are a set of their own.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub ensures: Vec<RuleForm>,
    /// What the function requires of its parameters' types.
    #[serde(default, skip_serializing_if = "Typed::is_mixed")]
    pub typed: Typed,
    /// The function draws random numbers.
    #[serde(default, skip_serializing_if = "is_false")]
    pub stochastic: bool,
    /// The type that the function belongs to, for a function on a type;
    /// reserved, and refused by the check.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub on: Option<QualifiedName>,
}

/// `new_workflow()`: a workflow, called by its name with typed arguments.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "WorkflowDef"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct WorkflowForm {
    /// The workflow's name.
    pub name: Name,
    #[serde(default)]
    /// The workflow's description.
    pub description: String,
    /// The parameters, in order, each with a type; none dispatches, and none
    /// is `...`.
    pub params: Vec<ParamDefForm>,
    /// The number of parameters, from the first, that an argument matches
    /// by its position or by its name, as for a function. Absent, every
    /// parameter is positional.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub positional: Option<usize>,
    /// The type of the workflow's result as the declaration states it.
    /// Absent, the result has the type of the last step.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub return_type: Option<FieldTypeForm>,
    /// The rules over the parameters, which every call satisfies after each
    /// argument satisfies its type.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub rules: Vec<RuleForm>,
    /// The steps, in the order of the body's lines. The value of the last is
    /// the workflow's result.
    pub steps: Vec<StepForm>,
}

/// A step of a workflow: a line of its body, `name <- value`.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "Step"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct StepForm {
    /// The step's name.
    pub name: Name,
    /// What gives the step its value.
    pub value: StepValueForm,
}

/// What gives a step its value.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "StepValue"))]
#[serde(
    tag = "kind",
    rename_all = "snake_case",
    deny_unknown_fields,
    remote = "Self"
)]
pub enum StepValueForm {
    /// A call.
    Call(StepCallForm),
    /// A question.
    Question(QuestionForm),
    /// Command line programs.
    Program(ProgramForm),
    /// `if (condition) then else otherwise`.
    If {
        /// The condition, over the parameters and the earlier steps, which
        /// gives one logical.
        #[serde(
            deserialize_with = "crate::semi_structured::untyped",
            serialize_with = "crate::semi_structured::serialize_untyped"
        )]
        #[cfg_attr(feature = "schema", schemars(with = "crate::ir::Logic"))]
        condition: Tree,
        /// What gives the value where the condition holds.
        then: BranchForm,
        /// What gives the value where the condition does not hold. Without
        /// it, the step is then absent.
        #[serde(default, skip_serializing_if = "Option::is_none")]
        otherwise: Option<BranchForm>,
    },
}

/// A side of a condition: what gives the step its value there.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "Branch"))]
#[serde(
    tag = "kind",
    rename_all = "snake_case",
    deny_unknown_fields,
    remote = "Self"
)]
pub enum BranchForm {
    /// A call.
    Call(StepCallForm),
    /// A question.
    Question(QuestionForm),
    /// Command line programs.
    Program(ProgramForm),
    /// The value of an earlier step or of a field of one.
    Earlier {
        /// The step's name, then the names of the fields that lead to the
        /// value.
        path: PathForm,
    },
}

/// A call that a step makes.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "StepCall"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct StepCallForm {
    /// What the step calls.
    pub callee: CalleeForm,
    /// The arguments that the call gives, in the order that the callee
    /// declares; an argument that the callee's `...` takes follows the others.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub args: Vec<StepArgumentForm>,
}

/// `question(type, show = )`: a step whose value a person or a model gives
/// during the run, or the caller in advance.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "QuestionDef"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct QuestionForm {
    /// The type of the answer.
    #[serde(rename = "type")]
    pub ty: FieldTypeForm,
    /// What the question shows: the name of a parameter or of an earlier
    /// step, then the names of the fields that lead to the value.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub show: Option<PathForm>,
}

/// `program()`, and the programs that `|>` joins to it: the files that command
/// line programs write.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "ProgramStep"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct ProgramForm {
    /// The file that the first program reads as its standard input: the name
    /// of a parameter or of an earlier step, then the names of the fields that
    /// lead to the file.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub stdin: Option<PathForm>,
    /// The programs, each reading what the one before it prints.
    pub commands: Vec<CommandForm>,
    /// What the step gives.
    pub result: ProgramResultForm,
}

/// A program that a step starts.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "Command"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct CommandForm {
    /// The program's name, by which the machine finds it.
    pub program: Box<str>,
    /// The arguments, in order.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub args: Vec<ProgramArgumentForm>,
    /// The environment variables that the call sets, in the order of the bytes
    /// of their names.
    /// A run saves each value, so that a name whose last word is `TOKEN`,
    /// `SECRET`, `PASSWORD`, or `API_KEY`, and the value of a `sensitive`
    /// field, are refused.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub env: Vec<VariableForm>,
    /// The names of the user's own environment variables that the program
    /// gets, in the order of their bytes.
    /// A run saves the names and no value, so that a secret is given here.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub pass_env: Vec<Box<str>>,
}

/// An environment variable with its value.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "Variable"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct VariableForm {
    /// The variable's name.
    pub name: Box<str>,
    /// Its value.
    pub value: ProgramArgumentForm,
}

/// An argument of a program, or the value of an environment variable.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "ProgramArgument"))]
#[serde(
    tag = "kind",
    rename_all = "snake_case",
    deny_unknown_fields,
    remote = "Self"
)]
pub enum ProgramArgumentForm {
    /// A text, or a number as its text.
    Text {
        /// The text.
        text: Box<str>,
    },
    /// The value of a parameter or of an earlier step, or of a field of one.
    Source {
        /// The name of the parameter or of the step, then the names of the
        /// fields that lead to the value.
        path: PathForm,
    },
}

/// What a step of programs gives.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "ProgramResult"))]
#[serde(
    tag = "kind",
    rename_all = "snake_case",
    deny_unknown_fields,
    remote = "Self"
)]
pub enum ProgramResultForm {
    /// The file or the directory that the last program writes.
    Written(OutputForm),
    /// The file that keeps what the last program prints.
    Printed(OutputForm),
    /// Several files and directories, each by its label.
    Several {
        /// The files and the directories, in order.
        outputs: Vec<LabeledOutputForm>,
    },
}

/// A file or a directory that a program writes.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "Output"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct OutputForm {
    /// Its name, without a folder.
    pub name: Box<str>,
    /// Its type, a file or a directory.
    #[serde(rename = "type")]
    pub ty: FieldTypeForm,
}

/// One of several files and directories that a program writes.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "LabeledOutput"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct LabeledOutputForm {
    /// The name under which a later step reads it.
    pub label: Name,
    /// Its own name, without a folder.
    pub name: Box<str>,
    /// Its type, a file or a directory.
    #[serde(rename = "type")]
    pub ty: FieldTypeForm,
}

/// What a step calls, by its qualified name.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "Callee"))]
#[serde(
    tag = "kind",
    rename_all = "snake_case",
    deny_unknown_fields,
    remote = "Self"
)]
pub enum CalleeForm {
    /// A typed function.
    Function {
        /// The function's qualified name.
        name: QualifiedName,
    },
    /// The generic of a trait's method.
    Generic {
        /// The trait's namespace and the method's identifier in the bindings
        /// other than R, which names one method of the namespace.
        name: QualifiedName,
    },
    /// The constructor of a struct.
    Struct {
        /// The struct's qualified name.
        name: QualifiedName,
    },
    /// The constructor of an enum's variant.
    Variant {
        /// The enum's qualified name.
        name: QualifiedName,
        /// The variant's name.
        variant: Name,
    },
}

/// An argument of a step's call, by its name.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "StepArgument"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct StepArgumentForm {
    /// The full name of the parameter or of the field.
    pub name: Box<str>,
    /// What the call gives for it.
    pub value: ArgumentForm,
}

/// What a call gives for a parameter.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "Argument"))]
#[serde(
    tag = "kind",
    rename_all = "snake_case",
    deny_unknown_fields,
    remote = "Self"
)]
pub enum ArgumentForm {
    /// The value of a parameter or of an earlier step, or of a field of one.
    Source {
        /// The name of the parameter or of the step, then the names of the
        /// fields that lead to the value.
        path: PathForm,
    },
    /// A constant.
    Constant {
        /// The constant.
        constant: ConstantForm,
    },
    /// The typed function that `map` calls for each item.
    Function {
        /// The function's qualified name.
        name: QualifiedName,
    },
    /// The further arguments that `map` gives that function.
    Named {
        /// The arguments, each by the name of its parameter.
        args: Vec<StepArgumentForm>,
    },
}

/// A constant of a workflow's body.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "Constant"))]
#[serde(
    tag = "kind",
    rename_all = "snake_case",
    deny_unknown_fields,
    remote = "Self"
)]
pub enum ConstantForm {
    /// A value.
    Value {
        /// The value's type.
        #[serde(rename = "type")]
        ty: FieldTypeForm,
        /// The value in the document form of its type.
        #[serde(deserialize_with = "exact")]
        #[cfg_attr(feature = "schema", schemars(with = "Value"))]
        value: Tree,
    },
    /// `rule()`.
    Rule {
        /// The rule.
        rule: RuleForm,
    },
    /// `calc()`.
    Calc(CalcForm),
    /// `each()`: a selection of columns, held as the expression that `calc()`
    /// holds for it.
    Each {
        /// The expression.
        #[serde(
            deserialize_with = "crate::semi_structured::untyped",
            serialize_with = "crate::semi_structured::serialize_untyped"
        )]
        #[cfg_attr(feature = "schema", schemars(with = "crate::ir::Logic"))]
        expr: Tree,
    },
    /// `type_*()`.
    Type {
        /// The type.
        #[serde(rename = "type")]
        ty: FieldTypeForm,
    },
    /// `list()`.
    List {
        /// The items, in order.
        items: Vec<ConstantItemForm>,
    },
}

/// An item of a constant `list()`.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "ConstantItem"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct ConstantItemForm {
    /// The item's name, where it has one.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub name: Option<Box<str>>,
    /// The item.
    pub constant: ConstantForm,
}

/// `calc(expr, type = , names = )`: an expression that computes columns.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "CalcDef"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct CalcForm {
    /// The expression, over the columns of a table.
    #[serde(
        deserialize_with = "crate::semi_structured::untyped",
        serialize_with = "crate::semi_structured::serialize_untyped"
    )]
    #[cfg_attr(feature = "schema", schemars(with = "crate::ir::Logic"))]
    pub expr: Tree,
    /// The type of the computed columns, where the declaration states it.
    #[serde(rename = "type", default, skip_serializing_if = "Option::is_none")]
    pub ty: Option<FieldTypeForm>,
    /// The names of the computed columns, where the declaration states them.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub names: Option<Vec<Box<str>>>,
}

/// The value of a member that is present, `null` included, with its numbers
/// kept as written.
fn exact<'de, D: Deserializer<'de>>(d: D) -> Result<Tree, D::Error> {
    crate::tree::Exact::deserialize(d).map(|e| e.0)
}

/// The path of a value: at least one name, each a name that a column can
/// take ([`FieldPath`]).
#[derive(Clone)]
pub struct PathForm(pub FieldPath);

impl Serialize for PathForm {
    fn serialize<S: serde::Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        self.0.names().serialize(s)
    }
}

impl<'de> Deserialize<'de> for PathForm {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        let names = Vec::<ColumnName>::deserialize(d)?;
        let names: Vec<&str> = names.iter().map(|n| n.0.as_str()).collect();
        FieldPath::new(&names)
            .map(PathForm)
            .map_err(|_| de::Error::invalid_length(0, &"at least one name"))
    }
}

#[cfg(feature = "schema")]
impl schemars::JsonSchema for PathForm {
    fn schema_name() -> std::borrow::Cow<'static, str> {
        "FieldPath".into()
    }
    fn json_schema(g: &mut schemars::SchemaGenerator) -> schemars::Schema {
        schemars::json_schema!({
            "description": "The path of a value: a name, then the names of the fields that lead to the value.",
            "type": "array",
            "items": g.subschema_for::<ColumnName>(),
            "minItems": 1
        })
    }
}

/// `impl()`: a trait implemented for a type.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "ImplDef"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct ImplForm {
    /// The implemented trait.
    pub r#trait: QualifiedName,
    /// The types of the trait's positions after the first: its dispatched
    /// positions after the first, in order, then its type parameters, such
    /// as the source of `From(source)`. Rust writes the impl
    /// `impl Trait<B> for A`.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub type_args: Vec<TypeRef>,
    /// What the trait is implemented for: its first dispatched position.
    pub target: TypeRef,
    /// The value of the trait's tag member; defaults to the type's name.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub tag_value: Option<String>,
    /// The methods this impl defines; the others take the trait's default
    /// implementations.
    pub methods: Vec<ImplMethodForm>,
}

/// A method an impl defines: its name, or an object that also gives the
/// type of the value this impl's method returns, which fits the trait
/// method's return type.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "ImplMethod"))]
#[serde(untagged)]
pub enum ImplMethodForm {
    /// A method that returns the trait method's return type.
    Name(MethodName),
    /// A method with its own return type.
    Typed(TypedImplMethodForm),
}

/// The object form of an [`crate::ir::ImplMethod`].
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "TypedImplMethod"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct TypedImplMethodForm {
    /// The method's name.
    pub name: MethodName,
    /// The type of the value the method returns.
    pub return_type: FieldTypeForm,
}

/// A field type.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "FieldType"))]
#[serde(
    tag = "kind",
    rename_all = "snake_case",
    deny_unknown_fields,
    remote = "Self"
)]
#[cfg_attr(feature = "schema", schemars(transform = state_allow_missing))]
pub enum FieldTypeForm {
    /// `type_logical()`: a boolean, not `NA`.
    Logical,
    /// `type_integer()`.
    Integer(IntegerType),
    /// `type_position()`: the position of an element in a sequence, a whole
    /// number held from 0, which each host reads and writes in its own
    /// convention, from 1 in R and from 0 in Python (`problem::Syntax::base`).
    /// It takes no bounds: a rule bounds it (`in_bounds()`).
    Position,
    /// `type_double()`.
    Double(DoubleType),
    /// `type_character()`: a string without U+0000, not `NA`.
    Character(CharacterType),
    /// `type_raw()`: bytes, written as padded base64 (RFC 4648 section 4).
    Raw,
    /// `type_date()`: a calendar date from 0000-01-01 to 9999-12-31.
    Date,
    /// `type_posixct(zone = )`: an instant, in whole microseconds since
    /// 1970-01-01T00:00:00Z, from 1827-04-16T00:06:12.629505Z to
    /// 2112-09-17T23:53:47.370495Z, at most 2^52 - 1 microseconds from 1970
    /// (`access::POSIXCT_MICROS`), the range in which a double of seconds
    /// holds each microsecond. Its zone is a member of the type: a name of
    /// the IANA database bundled in the crate (`zone::is_known()`), or unset
    /// (`None`), which R holds as `tzone = ""` or no `tzone`. A value of a
    /// stated zone fits only that zone, and an unset value only the unset
    /// type; the instant is the same in every zone, and the zone decides how
    /// it reads as a date and a time of day.
    Posixct {
        #[serde(default, skip_serializing_if = "Option::is_none")]
        /// The zone's name, or `None` for an unset zone.
        zone: Option<Box<str>>,
        #[serde(default, skip_serializing_if = "is_false")]
        /// A date-time below the microsecond is a form of the value, read as
        /// its nearest whole count of microseconds without a change to
        /// report: the declaration states the rounding, which is lossy.
        round_to_microsecond: bool,
    },
    /// `type_posixct_open()`: an instant of a stated or an unset zone, which
    /// keeps its zone; the declaration states that the zone is not part of
    /// the type, so equality and the hash compare the instants.
    PosixctOpen {
        #[serde(default, skip_serializing_if = "is_false")]
        /// A date-time below the microsecond is a form of the value, read as
        /// its nearest whole count of microseconds without a change to
        /// report: the declaration states the rounding, which is lossy.
        round_to_microsecond: bool,
    },
    /// `type_civil_datetime()`: a civil date-time, a calendar date and a time
    /// of day without a zone, the same reading in every zone, in whole
    /// microseconds from the civil reading 1970-01-01T00:00:00. Its range is
    /// that of `type_posixct()` read as a civil reading, from
    /// 1827-04-16T00:06:12.629505 to 2112-09-17T23:53:47.370495, at most
    /// 2^52 - 1 microseconds from 1970 (`access::POSIXCT_MICROS`), so that
    /// each reading converts to an instant in UTC within that range. R holds
    /// it as R8's class `r8_civil_datetime`, a double of whole microseconds.
    CivilDatetime,
    /// `type_factor(levels, ordered = )`: a vector of categorical values whose
    /// levels, in order, unused ones included, and ordered flag are part of
    /// the type. A factor has at least one level (`factor_no_levels`), each
    /// distinct (`duplicate_level`).
    Factor {
        /// The levels, in order.
        levels: Box<[Box<str>]>,
        #[serde(default, skip_serializing_if = "is_false")]
        /// An ordered factor.
        ordered: bool,
    },
    /// `type_factor_open(ordered = )`: a factor whose levels each value carries,
    /// at least one, with the declared ordered flag; a type of struct fields,
    /// typed arguments, items of `type_vec()`, and table columns. In a table,
    /// each value's column has its own levels, and a bind combines them in
    /// the order of R's `c()`: the first value's levels, then each new level
    /// of a later value in its order.
    FactorOpen {
        #[serde(default, skip_serializing_if = "is_false")]
        /// An ordered factor.
        ordered: bool,
    },
    /// `type_matrix(type = T, nrow = , ncol = )`: a dense matrix of a scalar type.
    Matrix {
        /// The element type.
        element: Box<FieldTypeForm>,
        #[serde(
            default,
            skip_serializing_if = "Option::is_none",
            deserialize_with = "count"
        )]
        /// The number of rows, when declared.
        nrow: Option<u32>,
        #[serde(
            default,
            skip_serializing_if = "Option::is_none",
            deserialize_with = "count"
        )]
        /// The number of columns, when declared.
        ncol: Option<u32>,
    },
    /// `type_array(type = T, dim = )`: a dense array of a scalar type.
    Array {
        /// The element type.
        element: Box<FieldTypeForm>,
        #[serde(
            default,
            skip_serializing_if = "Option::is_none",
            deserialize_with = "counts"
        )]
        /// The extent of each dimension, when declared.
        dim: Option<Box<[u32]>>,
    },
    /// `type_sparse_matrix(type = T)`: a matrix in compressed sparse column form,
    /// `dgCMatrix` in R and `{"shape", "indptr", "indices", "data"}` in JSON.
    SparseMatrix {
        /// The element type.
        element: Box<FieldTypeForm>,
        #[serde(
            default,
            skip_serializing_if = "Option::is_none",
            deserialize_with = "count"
        )]
        /// The number of rows, when declared.
        nrow: Option<u32>,
        #[serde(
            default,
            skip_serializing_if = "Option::is_none",
            deserialize_with = "count"
        )]
        /// The number of columns, when declared.
        ncol: Option<u32>,
    },
    /// `type_matrix(of = S)`: a matrix whose columns are the fields of the struct
    /// `of`, all of one scalar type.
    MatrixOf {
        /// The struct whose fields are the columns.
        of: QualifiedName,
    },
    /// `type_table(columns = , open = , rules = )`: a data.frame of equal-length
    /// columns. An open table also accepts columns the declaration does not
    /// name, each of a column type, whose types its JSON records in
    /// `"$columns"`. Each rule runs once per row and reads the row's columns
    /// by name.
    Table {
        /// The declared columns.
        columns: Box<[ColumnForm]>,
        #[serde(default, skip_serializing_if = "is_false")]
        /// Columns the declaration does not list are admitted.
        open: bool,
        #[serde(default, skip_serializing_if = "<[_]>::is_empty")]
        /// The rules every row satisfies.
        rules: Box<[RuleForm]>,
    },
    /// `type_table(of = S)`: a data.frame whose columns are the fields of the
    /// struct `of`.
    TableOf {
        /// The struct whose fields are the columns.
        of: QualifiedName,
    },
    /// `type_semi_structured()`: a value of R8's seven kinds without a
    /// declared type: null, a logical, an integer, a double, a string, a list,
    /// or a map.
    SemiStructured,
    /// `type_file(format = , secondary_files = )`: a file, known by its
    /// contents.
    File {
        /// The format of the contents, such as `bam`, where one is required.
        #[serde(default, skip_serializing_if = "Option::is_none")]
        format: Option<Box<str>>,
        /// The endings of the files that stand beside it, such as `.bai`,
        /// each distinct, in any order; an ending after
        /// `^` replaces the last ending of the file's name.
        #[serde(default, skip_serializing_if = "<[_]>::is_empty")]
        secondary_files: Box<[Box<str>]>,
    },
    /// `type_directory(must_contain = )`: a directory, known by the contents
    /// of its files and their paths in it.
    Directory {
        /// The relative paths that it holds, with `/` between the names,
        /// each distinct, in any order.
        #[serde(default, skip_serializing_if = "<[_]>::is_empty")]
        must_contain: Box<[Box<str>]>,
    },
    /// `option(host_class(class))`: a value of a class of another class
    /// system of the host language, such as R's `lm`, held by the host and
    /// absent from documents (host-only); the members of
    /// [`crate::ir::TypeRef::HostClass`].
    HostClass {
        /// The host language, such as `"r"`.
        host: Box<str>,
        /// The package that defines the class, when the declaration names
        /// one.
        #[serde(default, skip_serializing_if = "str::is_empty")]
        package: Box<str>,
        /// The class name.
        class: Box<str>,
        /// The class system.
        system: ClassSystem,
    },
    /// `vec(T, min_length, max_length, unique)`.
    Vec {
        /// The element type.
        element: Box<FieldTypeForm>,
        #[serde(
            default,
            skip_serializing_if = "Option::is_none",
            deserialize_with = "count"
        )]
        /// The fewest elements.
        min_length: Option<u32>,
        #[serde(
            default,
            skip_serializing_if = "Option::is_none",
            deserialize_with = "count"
        )]
        /// The most elements.
        max_length: Option<u32>,
        #[serde(default, skip_serializing_if = "is_false")]
        /// The elements are distinct.
        unique: bool,
    },
    /// `option(T)`: the value may be absent, `Option<T>`.
    Option {
        /// The type of a present value.
        inner: Box<FieldTypeForm>,
    },
    /// A type whose object has the member `"allow_missing": true`, which [`FieldTypeForm`]
    /// writes and reads beside the members of the type.
    #[serde(skip)]
    #[cfg_attr(feature = "schema", schemars(skip))]
    AllowMissing(Box<FieldTypeForm>),
    /// `btree_map(T, keys)`: `BTreeMap<String, T>`, string keys in code-point
    /// order, equal by key.
    BtreeMap {
        /// The value type.
        value: Box<FieldTypeForm>,
        #[serde(default, skip_serializing_if = "is_default_keys")]
        /// The constraints on keys.
        keys: CharacterType,
    },
    /// `index_map(T, keys)`: unique string keys in insertion order; a named
    /// list in R and an array of `{"name", "value"}` pairs in JSON. Order is
    /// part of the value.
    IndexMap {
        /// The value type.
        value: Box<FieldTypeForm>,
        #[serde(default, skip_serializing_if = "is_default_keys")]
        /// The constraints on keys.
        keys: CharacterType,
    },
    /// A named struct or enum, by its qualified name.
    Named {
        /// The type's qualified name.
        name: QualifiedName,
    },
    /// `dyn(Trait)`: any type that implements the trait.
    Dyn {
        /// The trait.
        r#trait: QualifiedName,
    },
    /// `subtype(Parent)`: the struct `of` or any struct that extends a
    /// subtype of it.
    Subtype {
        /// The struct.
        of: QualifiedName,
    },
}

/// The member of the types that can admit a missing value.
const ALLOW_MISSING: &str = "allow_missing";

impl FieldTypeForm {
    /// Whether the type takes the member `allow_missing`: an atomic type or a factor type.
    fn takes_missing(&self) -> bool {
        matches!(
            self,
            FieldTypeForm::Logical
                | FieldTypeForm::Integer(_)
                | FieldTypeForm::Position
                | FieldTypeForm::Double(_)
                | FieldTypeForm::Character(_)
                | FieldTypeForm::Date
                | FieldTypeForm::Posixct { .. }
                | FieldTypeForm::PosixctOpen { .. }
                | FieldTypeForm::CivilDatetime
                | FieldTypeForm::Factor { .. }
                | FieldTypeForm::FactorOpen { .. }
        )
    }
}

impl Serialize for FieldTypeForm {
    fn serialize<S: serde::Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        /// The type without the member. It calls the derived function, whose serializer is
        /// `S` alone, where the trait's would nest this one without end.
        struct Members<'a>(&'a FieldTypeForm);
        impl Serialize for Members<'_> {
            fn serialize<S: serde::Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
                FieldTypeForm::serialize(self.0, s)
            }
        }
        #[derive(Serialize)]
        struct Admitting<'a> {
            #[serde(flatten)]
            ty: Members<'a>,
            allow_missing: bool,
        }
        match self {
            FieldTypeForm::AllowMissing(ty) => {
                let (ty, allow_missing) = (Members(ty), true);
                Admitting { ty, allow_missing }.serialize(s)
            }
            ty => FieldTypeForm::serialize(ty, s),
        }
    }
}

impl<'de> Deserialize<'de> for FieldTypeForm {
    fn deserialize<D: serde::Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        let stated = std::cell::Cell::new(None);
        let d = crate::ir::tagged::TagIsText::with_flag(d, "kind", ALLOW_MISSING, &stated);
        let ty = FieldTypeForm::deserialize(d)?;
        match stated.get() {
            Some(_) if !ty.takes_missing() => Err(serde::de::Error::custom(
                "unknown field `allow_missing`: a type of a single value or of a factor takes it",
            )),
            Some(true) => Ok(FieldTypeForm::AllowMissing(Box::new(ty))),
            _ => Ok(ty),
        }
    }
}

/// Adds the member `allow_missing` to the schema of each type that takes it.
#[cfg(feature = "schema")]
fn state_allow_missing(schema: &mut schemars::Schema) {
    const KINDS: [&str; 2] = ["factor", "factor_open"];
    let forms = schema.get_mut("oneOf").and_then(|x| x.as_array_mut());
    for form in forms.into_iter().flatten() {
        let kind = form
            .pointer("/properties/kind/const")
            .and_then(|k| k.as_str());
        let takes =
            kind.is_some_and(|k| crate::ir::build::ATOMIC_KINDS.contains(&k) || KINDS.contains(&k));
        let members = form
            .pointer_mut("/properties")
            .and_then(|p| p.as_object_mut());
        if let (true, Some(members)) = (takes, members) {
            members.insert(
                ALLOW_MISSING.to_string(),
                serde_json::json!({
                    "description": "The value may be missing, R's `NA`, and in a factor its codes may be.",
                    "type": "boolean"
                }),
            );
        }
    }
}

// The form holds each expression as its document tree, which the lowering
// reads with `crate::rules::read`, each form outside the dialect a problem at
// its JSON Pointer. A document writes and reads
// the tree's numbers in R8's JSON form, an integer as `{"$integer": n}` and a
// double plain, and a host's form keeps each number's kind
// (`crate::semi_structured::untyped`). The doc comments are `RuleDef`'s, which
// the published schema gives.
/// `rule(invariant, when = , description = , id = )`: what must hold.
///
/// A rule holds when `when` is `false` or when a field that `invariant` or
/// `when` reads is absent, and reports a violation when `invariant` is
/// `false`. The IR stores both expressions as declared.
#[derive(Clone, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[cfg_attr(feature = "schema", schemars(rename = "RuleDef"))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct RuleForm {
    /// The rule's ID, unique within its scope: the stable handle by which
    /// code refers to the rule.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub id: Option<Name>,
    /// The condition that holds for a valid value.
    #[serde(
        deserialize_with = "crate::semi_structured::untyped",
        serialize_with = "crate::semi_structured::serialize_untyped"
    )]
    #[cfg_attr(feature = "schema", schemars(with = "crate::ir::Logic"))]
    pub invariant: Tree,
    /// The condition under which the rule applies.
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "crate::semi_structured::untyped_option",
        serialize_with = "crate::semi_structured::serialize_untyped_option"
    )]
    #[cfg_attr(feature = "schema", schemars(with = "Option<crate::ir::Logic>"))]
    pub when: Option<Tree>,
    /// What holds, stated for the user; a violation of a rule without one
    /// shows its invariant, rendered by the host.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub description: Option<String>,
    /// The ancestor that declared the rule, for a rule that `extends`
    /// flattened into a child.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub inherited_from: Option<Box<QualifiedName>>,
}

impl RuleForm {
    /// The form of the rule `r`.
    pub fn of(r: &crate::ir::RuleDef) -> RuleForm {
        RuleForm {
            id: r.id.clone(),
            invariant: r.invariant.to_tree(),
            when: r.when.as_ref().map(crate::ir::Logic::to_tree),
            description: r.description.clone(),
            inherited_from: r.inherited_from.clone(),
        }
    }
}

crate::ir::tagged::map_only!(
    DocumentForm,
    FieldForm,
    ColumnForm,
    RequiredFieldForm,
    StructForm,
    TableForm,
    VariantForm,
    EnumForm,
    ParamForm,
    MethodForm,
    TraitForm,
    FunctionForm,
    ImplForm,
    TypedImplMethodForm,
    RuleForm,
    WorkflowForm,
    StepForm,
    StepCallForm,
    QuestionForm,
    ProgramForm,
    CommandForm,
    VariableForm,
    OutputForm,
    LabeledOutputForm,
    StepArgumentForm,
    CalcForm,
    ConstantItemForm
);

crate::ir::tagged::text_tagged!(StepValueForm, "kind");
crate::ir::tagged::text_tagged!(BranchForm, "kind");
crate::ir::tagged::text_tagged!(CalleeForm, "kind");
crate::ir::tagged::text_tagged!(ArgumentForm, "kind");
crate::ir::tagged::text_tagged!(ConstantForm, "kind");
crate::ir::tagged::text_tagged!(ProgramArgumentForm, "kind");
crate::ir::tagged::text_tagged!(ProgramResultForm, "kind");
