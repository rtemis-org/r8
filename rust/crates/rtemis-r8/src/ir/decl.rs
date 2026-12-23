//! Declarations of the IR: structs, enums, tables, traits, impls, fields, and
//! rules.

use std::collections::BTreeMap;

use serde::{Deserialize, Serialize};

use super::check::DeclError;
use super::decl_error::{DeclErrorKind as K, LikeGiven};
use super::document::TypeDef;
use super::literal::Literal;
use super::logic::Logic;
use super::types::FieldType;
use crate::name::{MethodName, Name, QualifiedName};
use crate::rules::TypeLookup;

pub(super) fn is_zero(n: &u8) -> bool {
    *n == 0
}

pub(super) fn is_false(b: &bool) -> bool {
    !*b
}

pub(super) fn default_tag() -> Name {
    Name::new("type").expect("`type` is a valid name")
}

/// A field of a struct, a struct variant, or a trait's required fields, and
/// the field of a table column.
#[derive(Debug, Clone, PartialEq)]
pub struct FieldDef {
    /// The field's name.
    pub name: Name,
    /// The field's type.
    pub ty: FieldType,
    /// The field's default, a literal of its type ([`Literal`]), which an
    /// omitted member of a value takes: built by the field's type where the
    /// IR is built, and never the null of an option, which an omitted member
    /// of an option holds without a default. spec:
    /// R8/class-system#typed-literals
    pub default: Option<Box<Literal>>,
    /// The field's description.
    pub description: Box<str>,
    /// The value is withheld in prints, problems, rule violations, and
    /// messages; the declaration record keeps the flag.
    pub sensitive: bool,
    /// A unit code, by convention UCUM, such as `"mg"`.
    pub unit: Option<Box<str>>,
    /// Who fills the absent value of a struct field of type `option()`.
    pub resolve: Option<super::types::Resolve>,
    /// The ancestor that declared the field, for a field that `extends`
    /// flattened into a child.
    pub inherited_from: Option<Box<QualifiedName>>,
    /// Namespaced extensions, such as `"rtemis:tunable"`, which R8 stores and
    /// exports and does not interpret: each value a literal in the kinds
    /// without a declared type (null, logical, integer, double, character,
    /// list, and map). spec: R8/class-system#typed-literals
    // `None` when there are none: 8 bytes inline on every field, against 24
    // for a map, and a box only on the rare field that has extensions.
    #[allow(clippy::box_collection)]
    pub extensions: Option<Box<BTreeMap<String, Literal>>>,
}

/// A column of `type_table(columns = )`: its field, and the facts a column alone
/// takes. Its JSON form is the field's members with `unique` and `required`;
/// a column takes no `resolve` and no `inherited_from`.
#[derive(Debug, Clone, PartialEq)]
pub struct ColumnDef {
    /// The column's name, type, default, description, and other facts.
    pub field: FieldDef,
    /// The column's values are distinct.
    pub unique: bool,
    /// The column is present in every table; `false` for a column that may
    /// be absent, as distinct from a present column with missing cells,
    /// which is `option()`.
    pub required: bool,
}

impl FieldDef {
    /// The field `name` of the type `ty`, with the defaults of a field that
    /// states nothing else: no default value, the description `""`, not
    /// sensitive, and no unit, `resolve`, ancestor, or extensions.
    pub fn new(name: Name, ty: FieldType) -> FieldDef {
        FieldDef {
            name,
            ty,
            default: None,
            description: "".into(),
            sensitive: false,
            unit: None,
            resolve: None,
            inherited_from: None,
            extensions: None,
        }
    }
}

impl ColumnDef {
    /// The column of the field `field`, with the defaults of a column that
    /// states nothing else: not unique, and required.
    pub fn new(field: FieldDef) -> ColumnDef {
        ColumnDef {
            field,
            unique: false,
            required: true,
        }
    }

    /// The column of the field `field` declared at `path` of a table's
    /// columns, `unique` and `required` as declared. A fill policy is
    /// refused (`resolve_position` at `{path}/resolve`): a column takes its
    /// values from the table's rows, and only the fields of a struct or a
    /// struct variant are filled. The column's type is the
    /// field's: a factor whose codes may be missing gives a column whose cells
    /// may be missing, and the check of the table refuses `optional()` of a
    /// factor type (`table_column` at `{path}/type`,
    /// [`super::is_column_type`]). spec: R8/class-system#ir-document
    pub fn from_field(
        field: FieldDef,
        unique: bool,
        required: bool,
        path: &str,
    ) -> Result<ColumnDef, DeclError> {
        if field.resolve.is_some() {
            return Err(DeclError::of_kind(
                format!("{path}/resolve"),
                K::ResolvePosition {
                    field: field.name.to_string(),
                    column: true,
                },
            ));
        }
        Ok(ColumnDef {
            field,
            unique,
            required,
        })
    }
}

/// The columns of the table type that `like` of a table type names at
/// `path`: a `type_table()` field type, or a registered table type by its
/// name in `lookup`, as [`CopySource`] reads each. A field type of another
/// kind, a type of another kind, and `None`, an object that is no type, are
/// refused (`field_type`).
/// spec: R8/class-system#declaring-types-in-r
pub fn like_columns(
    like: Option<&FieldType>,
    lookup: &dyn TypeLookup,
    path: &str,
) -> Result<Vec<ColumnDef>, DeclError> {
    let given = match like {
        Some(FieldType::Named { name }) => {
            match CopySource::registered(name, lookup).and_then(|s| s.table_columns()) {
                Some(columns) => return Ok(columns.to_vec()),
                None => LikeGiven::Type(name.to_string()),
            }
        }
        Some(ty) => match CopySource::field_type(ty).table_columns() {
            Some(columns) => return Ok(columns.to_vec()),
            None => LikeGiven::FieldType,
        },
        None => LikeGiven::Other,
    };
    Err(DeclError::of_kind(path, K::LikeNotTable { given }))
}

/// The type object whose parts a declaration copies: `like` of
/// `new_table_type()`, whose columns the new type takes first, or a type
/// object given as `columns` of `new_table_type()` or `fields` of
/// `new_struct()`. It holds the parts that [`copy_refusal`] reads: the
/// object's kind, its rules, its openness, and its columns.
/// spec: R8/class-system#declaring-types-in-r
#[derive(Debug, Clone, Copy)]
pub struct CopySource<'a> {
    /// The registered type's qualified name; none for a field type.
    name: Option<&'a QualifiedName>,
    /// `table`, `struct`, `enum`, or the kind of a field type.
    kind: &'static str,
    /// The number of the table type's rules.
    rules: usize,
    /// The table type admits columns that it does not declare.
    open: bool,
    /// The table type's columns.
    columns: &'a [ColumnDef],
}

impl<'a> CopySource<'a> {
    /// `(qualified name, declarations) -> source`: the type `name` that
    /// `lookup` declares, or `None` where it declares no such type.
    pub fn registered(name: &'a QualifiedName, lookup: &'a dyn TypeLookup) -> Option<Self> {
        let (kind, rules, open, columns): (_, _, _, &[ColumnDef]) = match lookup.find(name)? {
            TypeDef::Struct(s) => ("struct", s.rules.len(), false, &[]),
            TypeDef::Table(t) => ("table", t.rules.len(), t.open, &t.columns),
            TypeDef::Enum(_) => ("enum", 0, false, &[]),
        };
        Some(CopySource {
            name: Some(name),
            kind,
            rules,
            open,
            columns,
        })
    }

    /// `field type -> source`: a field type, of its own kind
    /// ([`FieldType::kind`]); a table type of `type_table()` holds its rules,
    /// its openness, and its columns. A [`FieldType::Named`] is a field type
    /// of kind `named` here: a registered type is read by [`Self::registered`].
    pub fn field_type(ty: &'a FieldType) -> Self {
        let (rules, open, columns): (_, _, &[ColumnDef]) = match ty {
            FieldType::Table {
                rules,
                open,
                columns,
            } => (rules.len(), *open, columns),
            _ => (0, false, &[]),
        };
        CopySource {
            name: None,
            kind: ty.kind(),
            rules,
            open,
            columns,
        }
    }

    /// The columns of a table type, or `None` for a source of another kind.
    pub(crate) fn table_columns(&self) -> Option<&'a [ColumnDef]> {
        (self.kind == "table").then_some(self.columns)
    }
}

/// `(source, argument, call, syntax) -> refusal`: the refusal of the type
/// object `source` given to the declaration of `name` in the argument `arg`
/// (`like`, `columns`, or `fields`), or `None`. `no_rules` and `no_open` state
/// that the call gives no `rules` and no `open`, and `columns` is the names of
/// the call's `columns`. A copy of `like` takes a table type's columns alone,
/// so the checks run in this order and the first that fails refuses:
///
/// 1. `copy_source_kind`: `source` given as `columns` or `fields`, which take
///    a named list, or given as `like` and of another kind than a table.
/// 2. `copy_omits_rules`: `like` holds rules and the call states none.
/// 3. `copy_omits_open`: `like` is open and the call does not state `open`.
/// 4. `column_declared_twice`: names of `columns` that `like` declares, in
///    the order of `columns`.
///
/// spec: R8/class-system#declaring-types-in-r
pub fn copy_refusal(
    source: &CopySource<'_>,
    arg: &str,
    no_rules: bool,
    no_open: bool,
    name: &str,
    columns: &[&str],
    syntax: &dyn crate::problem::Syntax,
) -> Option<crate::diagnostic::Diagnostic> {
    use crate::diagnostic::Diagnostic;
    use crate::diagnostic::messages::declaration::{
        ColumnDeclaredTwice, CopyOmitsOpen, CopyOmitsRules, CopySourceKind,
    };
    let refused =
        |m: &dyn crate::diagnostic::messages::Message| Some(Diagnostic::message(m, syntax));
    let qualified = source.name.map(ToString::to_string);
    let name = name.to_string();
    let Some(held) = source.table_columns().filter(|_| arg == "like") else {
        return refused(&CopySourceKind {
            arg: arg.to_string(),
            name,
            source: qualified,
            kind: source.kind.to_string(),
        });
    };
    if source.rules > 0 && no_rules {
        return refused(&CopyOmitsRules {
            name,
            source: qualified,
            rules: source.rules as i64,
        });
    }
    if source.open && no_open {
        return refused(&CopyOmitsOpen {
            name,
            source: qualified,
        });
    }
    let index = crate::name_index::NameIndex::new(held.len());
    let twice: Vec<String> = columns
        .iter()
        .filter(|n| index.find(n, |j| held[j].name.as_str()).first().is_some())
        .map(|n| n.to_string())
        .collect();
    if twice.is_empty() {
        return None;
    }
    refused(&ColumnDeclaredTwice {
        name,
        source: qualified,
        columns: twice,
    })
}

/// A table's column as the code that reads tables sees it: a declared
/// column of `type_table(columns = )`, or a struct's field in
/// `type_table(of = S)`, which is required and not unique.
pub trait Column {
    /// The column's field.
    fn field(&self) -> &FieldDef;
    /// The column is present in every table.
    fn is_required(&self) -> bool {
        true
    }
    /// The column's values are distinct.
    fn unique(&self) -> bool {
        false
    }
}

impl Column for FieldDef {
    fn field(&self) -> &FieldDef {
        self
    }
}

impl Column for ColumnDef {
    fn field(&self) -> &FieldDef {
        &self.field
    }
    fn is_required(&self) -> bool {
        self.required
    }
    fn unique(&self) -> bool {
        self.unique
    }
}

impl std::ops::Deref for ColumnDef {
    type Target = FieldDef;
    fn deref(&self) -> &FieldDef {
        &self.field
    }
}

pub(super) fn is_true(b: &bool) -> bool {
    *b
}

pub(super) fn yes() -> bool {
    true
}

/// The name of a declared column, any name of a column
/// ([`crate::name::is_column_name`]), in place of the identifier of a field.
#[derive(Clone)]
pub struct ColumnName(pub Name);

impl Serialize for ColumnName {
    fn serialize<S: serde::Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        self.0.serialize(s)
    }
}

impl<'de> Deserialize<'de> for ColumnName {
    fn deserialize<D: serde::Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        let s = String::deserialize(d)?;
        Name::column(s)
            .map(ColumnName)
            .map_err(serde::de::Error::custom)
    }
}

#[cfg(feature = "schema")]
impl schemars::JsonSchema for ColumnName {
    fn schema_name() -> std::borrow::Cow<'static, str> {
        "ColumnName".into()
    }
    fn json_schema(_: &mut schemars::SchemaGenerator) -> schemars::Schema {
        schemars::json_schema!({
            "description": "The name of a column: not empty, not beginning with `$`, and without a control character.",
            "type": "string",
            "pattern": "^[^$\\u0000-\\u001f\\u007f-\\u009f][^\\u0000-\\u001f\\u007f-\\u009f]*$"
        })
    }
}

/// The default of a field of type `ty` whose default is `d`. The null of an
/// option of a scalar type, R's `default = NA`, is a default, without which
/// the field is required ([`FieldDef::is_required`]). The null of an option of
/// another type is none, since an omitted member of such an option holds it
/// without a default, so that the two are one form. spec:
/// R8/class-system#typed-literals
pub fn field_default(d: Option<Box<Literal>>, ty: &FieldType) -> Option<Box<Literal>> {
    d.filter(|l| {
        !(matches!(**l, Literal::Null)
            && matches!(ty, FieldType::Option { inner } if !inner.is_scalar()))
    })
}

/// The refusal of R's `NULL` as the default of the field `field` of type
/// `ty`, declared at `path` (`default_null`): `NULL` is a value of an option of
/// a type other than a scalar, where it is no default
/// ([`field_default`]), of `type_semi_structured()`, and of a class of a host;
/// `None` for these. The refusal at a type whose option is `optional(T)` names
/// that option, except for a column (`in_table`), whose cells alone may be
/// missing. spec: R8/class-system#typed-literals
pub fn field_default_null(
    ty: &FieldType,
    field: &str,
    path: &str,
    in_table: bool,
) -> Option<DeclError> {
    let missing = match ty {
        FieldType::Option { inner } if inner.is_scalar() => true,
        FieldType::Option { .. } | FieldType::SemiStructured | FieldType::HostClass { .. } => {
            return None;
        }
        _ => false,
    };
    Some(DeclError::of_kind(
        path,
        K::DefaultNull {
            param: field.to_string(),
            ty: Box::new(ty.clone()),
            missing,
            whole: (!missing && !ty.is_scalar() && !in_table).then(|| Box::new(ty.clone())),
        },
    ))
}

/// A field that every implementor of a trait has: a struct field of this
/// name whose type fits `ty` ([`super::fit::fits`]).
#[derive(Debug, Clone, PartialEq)]
pub struct RequiredField {
    /// The field's name.
    pub name: Name,
    /// The type the implementor's field fits.
    pub ty: FieldType,
    /// What the field holds.
    pub description: Box<str>,
}

impl RequiredField {
    /// The required field of the field `field` declared at `path` of a
    /// trait's required fields: its name, type, and description. A default,
    /// a fill policy, `sensitive`, a unit, or extensions are refused
    /// (`required_field_form`), since they belong to the implementor's
    /// field.
    /// spec: R8/class-system#ir-document
    pub fn from_field(field: FieldDef, path: &str) -> Result<RequiredField, DeclError> {
        if field.default.is_some()
            || field.resolve.is_some()
            || field.sensitive
            || field.unit.is_some()
            || field.extensions.is_some()
        {
            return Err(DeclError::of_kind(
                path,
                K::RequiredFieldForm {
                    field: field.name.to_string(),
                },
            ));
        }
        Ok(RequiredField {
            name: field.name,
            ty: field.ty,
            description: field.description,
        })
    }
}

/// `rule(invariant, when = , description = , id = )`: what must hold.
///
/// A rule holds when `when` is `false` or when a field that `invariant` or
/// `when` reads is absent, and reports a violation when `invariant` is
/// `false`. The IR stores both expressions as declared.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct RuleDef {
    /// The rule's ID, unique within its scope: the stable handle by which
    /// code refers to the rule.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub id: Option<Name>,
    /// The condition that holds for a valid value.
    pub invariant: Logic,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// The condition under which the rule applies.
    pub when: Option<Logic>,
    /// What holds, stated for the user; a violation of a rule without one
    /// shows its invariant, rendered by the host.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub description: Option<String>,
    /// The ancestor that declared the rule, for a rule that `extends`
    /// flattened into a child.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub inherited_from: Option<Box<QualifiedName>>,
}

impl RuleDef {
    /// Whether two rules state one condition: equal invariants and equal
    /// conditions `when`, by `==` over the typed expressions, so that
    /// `a < 10L` and `a < 10` are two conditions.
    /// spec: R8/class-system#table-metadata
    pub fn same_condition(&self, other: &RuleDef) -> bool {
        self.invariant == other.invariant && self.when == other.when
    }

    /// Whether two rules are one rule in equality, the hash, binds, and the
    /// check of duplicates: one condition, one ID, and one description; the
    /// marks of inheritance are not compared.
    /// spec: R8/class-system#table-metadata
    pub fn same_rule(&self, other: &RuleDef) -> bool {
        self.same_condition(other) && self.id == other.id && self.description == other.description
    }
}

/// Whether two lists of rules are one: the same rules ([`RuleDef::same_rule`])
/// in the same order.
pub fn same_rules(a: &[RuleDef], b: &[RuleDef]) -> bool {
    a.len() == b.len() && a.iter().zip(b).all(|(x, y)| x.same_rule(y))
}

/// `new_struct()`: a product type.
#[derive(Debug, Clone, PartialEq)]
pub struct StructDef {
    /// The struct's name.
    pub name: Name,
    /// The struct's description.
    pub description: String,
    /// The struct's version, which a document of a value records in `$types`.
    pub version: u32,
    /// The fields, in declaration order.
    pub fields: Vec<FieldDef>,
    /// The parent, whose fields are flattened into `fields`.
    pub extends: Option<QualifiedName>,
    /// The rules every value satisfies.
    pub rules: Vec<RuleDef>,
    /// Namespaced extensions that R8 stores and exports and does not
    /// interpret, each value a literal in the kinds without a declared type.
    pub extensions: BTreeMap<String, Literal>,
}

/// `new_table_type()`: a table type, whose values hold their columns, each a
/// vector of the cells of one type, all of one length.
#[derive(Debug, Clone, PartialEq)]
pub struct TableDef {
    /// The table's name.
    pub name: Name,
    /// The table's description.
    pub description: String,
    /// The table's version, which a document of a value records in `$types`.
    pub version: u32,
    /// The declared columns, in declaration order.
    pub columns: Vec<ColumnDef>,
    /// Columns other than the declared ones are admitted, after them.
    pub open: bool,
    /// The rules every row satisfies, which read the row's cells by name.
    pub rules: Vec<RuleDef>,
    /// Namespaced extensions that R8 stores and exports and does not
    /// interpret, each value a literal in the kinds without a declared type.
    pub extensions: BTreeMap<String, Literal>,
}

/// The kind of an enum variant.
#[derive(Debug, Clone, PartialEq)]
pub enum VariantKind {
    /// A unit variant, written as its name.
    Unit,
    /// A struct variant, written as an object with the enum's tag member.
    Struct {
        /// The variant's fields.
        fields: Vec<FieldDef>,
        /// The rules every value of the variant satisfies.
        rules: Vec<RuleDef>,
    },
    /// A newtype variant, `variant(of = S)`: one value of the named struct
    /// `of`, written as that struct's object with the enum's tag member added.
    /// In R the value is the struct's value itself.
    Newtype {
        /// The wrapped struct.
        of: QualifiedName,
    },
}

/// A variant of an enum.
#[derive(Debug, Clone, PartialEq)]
pub struct VariantDef {
    /// The variant's name.
    pub name: Name,
    /// The variant's description.
    pub description: String,
    /// The variant's kind and its members.
    pub kind: VariantKind,
}

/// `new_enum()`: a sum type.
#[derive(Debug, Clone, PartialEq)]
pub struct EnumDef {
    /// The enum's name.
    pub name: Name,
    /// The enum's description.
    pub description: String,
    /// The member that holds the variant name of a struct variant.
    pub tag: Name,
    /// The enum's version, which a document of a value records in `$types`.
    pub version: u32,
    /// The variants, in declaration order.
    pub variants: Vec<VariantDef>,
    /// Namespaced extensions that R8 stores and exports and does not
    /// interpret, each value a literal in the kinds without a declared type.
    pub extensions: BTreeMap<String, Literal>,
}

/// A trait method's parameter: its name, or an object that also gives
/// whether the method dispatches on it, its type, its default, or its
/// description.
#[derive(Debug, Clone, PartialEq)]
pub enum ParamDef {
    /// An untyped parameter that is not marked as dispatched.
    Name(String),
    /// A parameter with any of a dispatch mark, a type, a default, and a
    /// description; the check refuses this form with the name alone.
    Full(Param),
}

/// The object form of a [`ParamDef`].
#[derive(Debug, Clone, PartialEq)]
pub struct Param {
    /// The parameter's name, a syntactic R name or `...`.
    pub name: String,
    /// The method dispatches on the type of the parameter's argument.
    pub dispatch: bool,
    /// The parameter's type, which every argument satisfies.
    pub ty: Option<FieldType>,
    /// The parameter's default, a literal of its type ([`Literal`]), for a
    /// typed parameter: a value of its type, or [`Literal::Null`] at a
    /// parameter of type `option()`, which is the missing value of an option
    /// of a scalar type and no value of an option of another type, whose one
    /// default it is. A parameter with none of `default`, `decided_default`,
    /// and `host_default` is required.
    pub default: Option<Box<Literal>>,
    /// The parameter's default as an expression of one host's language,
    /// evaluated at each call that omits the argument, for a parameter
    /// without a type. A call from that host may omit the argument; a call
    /// from any other host supplies it.
    pub host_default: Option<HostDefault>,
    /// The function decides the value of the argument where a call omits
    /// it: the body receives the host's null (R's `NULL`, Python's `None`)
    /// and decides the value from the other arguments and the system it
    /// runs on, by the rule that `description` states. A parameter so
    /// marked has a type that is no option, a description, and no other
    /// default; the IR holds no expression of the value.
    pub decided_default: bool,
    /// The parameter's default as an expression of the rule dialect over the
    /// typed parameters, which every host evaluates the same; reserved, and
    /// refused by the check.
    pub compute: Option<Logic>,
    /// The parameter's description.
    pub description: Box<str>,
    /// The earlier parameter, of a table type or of `dyn(R8::Table)`, whose
    /// columns this parameter's strings name.
    pub columns_of: Option<Box<str>>,
}

/// What a host's null, given as the argument of a parameter, means
/// ([`Param::null_argument`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NullArgument {
    /// A value: the null of the parameter's option, or, at a parameter
    /// without a type, the host's null itself.
    Value,
    /// The argument not given: the parameter's default where it has a
    /// value as its default, the host's null that the function's body
    /// receives where the function decides it (`decided_default`), and a
    /// missing required argument where it has no default.
    NotGiven,
}

impl Param {
    /// The parameter has none of `default`, `decided_default`, and
    /// `host_default`, and a call gives its argument
    /// ([`crate::diagnostic::relations::argument_missing`]).
    /// spec: R8/class-system#parameters
    pub fn is_required(&self) -> bool {
        self.default.is_none() && self.host_default.is_none() && !self.decided_default
    }

    /// What the host's null given as this parameter's argument means: a
    /// value where the parameter's type is an option whose null the host's
    /// null spells, or where it has no type, and the argument not given
    /// otherwise. `scalar_null`: the host's null is the null of an option of
    /// a scalar type, as Python's `None` is; R's `NULL` is not, since R spells
    /// that null `NA`. spec: R8/class-system#parameters
    pub fn null_argument(&self, scalar_null: bool) -> NullArgument {
        match &self.ty {
            None => NullArgument::Value,
            Some(FieldType::Option { inner }) if scalar_null || !inner.is_scalar() => {
                NullArgument::Value
            }
            Some(_) => NullArgument::NotGiven,
        }
    }
}

/// The default of the parameter `param` of type `ty`, declared at `path`,
/// whose default is the host's null: the null of `ty`'s option, or `None`
/// where `ty` is no option and the function decides the default
/// (`decided_default`). `scalar_null`: the host's null is the null of an
/// option of a scalar type, as Python's `None` is; R's `NULL` is not, and as
/// the default of an option of a scalar type it is refused (`default_null`),
/// since R spells that null `NA` ([`Param::null_argument`]).
/// spec: R8/class-system#parameters
pub fn null_default(
    ty: &FieldType,
    scalar_null: bool,
    param: &str,
    path: &str,
) -> Result<Option<Literal>, DeclError> {
    match ty {
        FieldType::Option { inner } if !scalar_null && inner.is_scalar() => {
            Err(DeclError::of_kind(
                path,
                K::DefaultNull {
                    param: param.to_string(),
                    ty: Box::new(ty.clone()),
                    missing: true,
                    whole: None,
                },
            ))
        }
        FieldType::Option { .. } => Ok(Some(Literal::Null)),
        _ => Ok(None),
    }
}

/// A parameter's default written in a host's language, such as R's
/// `length(x)`.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[serde(remote = "Self", deny_unknown_fields)]
pub struct HostDefault {
    /// The host language, such as `"r"`.
    pub host: Box<str>,
    /// The expression's source text.
    pub text: Box<str>,
}

impl ParamDef {
    /// The parameter's name.
    pub fn name(&self) -> &str {
        match self {
            ParamDef::Name(n) => n,
            ParamDef::Full(p) => &p.name,
        }
    }

    /// `true` for a parameter marked as dispatched.
    pub fn is_dispatch(&self) -> bool {
        matches!(self, ParamDef::Full(p) if p.dispatch)
    }

    /// The parameter's type, when it has one.
    pub fn ty(&self) -> Option<&FieldType> {
        match self {
            ParamDef::Name(_) => None,
            ParamDef::Full(p) => p.ty.as_ref(),
        }
    }

    /// `true` for a parameter that a call gives: a parameter of its name
    /// alone, which has no default, or one that [`Param::is_required`] holds.
    /// spec: R8/class-system#parameters
    pub fn is_required(&self) -> bool {
        match self {
            ParamDef::Name(_) => true,
            ParamDef::Full(p) => p.is_required(),
        }
    }
}

impl From<Param> for ParamDef {
    /// The name alone for a parameter with nothing else, the form the check
    /// requires, and the object form otherwise.
    fn from(p: Param) -> Self {
        if !p.dispatch
            && p.ty.is_none()
            && p.default.is_none()
            && p.host_default.is_none()
            && !p.decided_default
            && p.compute.is_none()
            && p.description.is_empty()
            && p.columns_of.is_none()
        {
            ParamDef::Name(p.name)
        } else {
            ParamDef::Full(p)
        }
    }
}

impl From<&str> for ParamDef {
    fn from(name: &str) -> Self {
        ParamDef::Name(name.to_string())
    }
}

/// The value a method returns: a field type, or `Self`, the type of the
/// method's first dispatched argument.
#[derive(Debug, Clone, PartialEq)]
pub enum ReturnType {
    /// `"Self"`.
    SelfType(SelfMarker),
    /// A field type.
    Type(Box<FieldType>),
}

/// The marker of [`ReturnType::SelfType`], written `"Self"`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
pub enum SelfMarker {
    /// The type of the method's first dispatched argument.
    #[serde(rename = "Self")]
    SelfType,
}

/// A trait method's signature.
#[derive(Debug, Clone, PartialEq)]
pub struct MethodDef {
    /// The method's name.
    pub name: MethodName,
    /// The method's description.
    pub description: String,
    /// The parameters, in order; `...`, through which each method takes
    /// named arguments of its own, is last. Without a dispatch mark on any
    /// parameter, the method dispatches on its first.
    pub params: Vec<ParamDef>,
    /// The number of parameters, from the first, that an argument matches
    /// by its position or by its name; each later parameter, other than
    /// `...`, matches an argument by its full name alone, and a call refuses
    /// an argument by position beyond them. Absent, every parameter is
    /// positional. R writes the boundary as `...` in the generic's formals,
    /// and Python as `*`.
    pub positional: Option<usize>,
    /// The type of the value the method returns, which every call
    /// satisfies.
    pub return_type: Option<ReturnType>,
    /// The method draws random numbers.
    pub stochastic: bool,
    /// The trait supplies a default implementation.
    pub has_default_impl: bool,
    /// The rules over the typed parameters, which every call satisfies after
    /// each argument satisfies its type.
    pub rules: Vec<RuleDef>,
    /// The guarantees over the typed parameters and `.result`, the value
    /// returned, which every call satisfies after the value satisfies
    /// `return_type`. Their IDs are a set of their own.
    /// spec: R8/class-system#guarantees
    pub ensures: Vec<RuleDef>,
}

impl MethodDef {
    /// The typed parameters as the fields that the rules read.
    pub fn rule_scope(&self) -> Vec<FieldDef> {
        params_scope(&self.params)
    }

    /// The positions of the parameters the method dispatches on: those
    /// marked, or else the first parameter.
    pub fn dispatch_positions(&self) -> Vec<usize> {
        let marked: Vec<usize> = (0..self.params.len())
            .filter(|&i| self.params[i].is_dispatch())
            .collect();
        if !marked.is_empty() {
            return marked;
        }
        match self.params.first() {
            Some(p) if p.name() != "..." => vec![0],
            _ => Vec::new(),
        }
    }

    /// The parameters' names, in order.
    pub fn param_names(&self) -> impl Iterator<Item = &str> {
        self.params.iter().map(ParamDef::name)
    }

    /// The parameters that match an argument by its full name alone, after
    /// the positional ones, `...` left out.
    pub fn keyword_params(&self) -> &[ParamDef] {
        keyword_params(&self.params, self.positional)
    }
}

/// `new_trait()`: behavior that types implement.
#[derive(Debug, Clone, PartialEq)]
pub struct TraitDef {
    /// The trait's name.
    pub name: Name,
    /// The trait's description.
    pub description: String,
    /// The methods.
    pub methods: Vec<MethodDef>,
    /// Fields every implementing struct has, each of a type that the
    /// struct's field fits.
    pub required_fields: Vec<RequiredField>,
    /// The traits every implementor also implements.
    pub supertraits: Vec<QualifiedName>,
    /// The member that names an implementor in JSON; without it, `"$type"`.
    pub tag: Option<Name>,
    /// The trait of a generic declared by `generic()`: one method, named as
    /// the trait.
    pub generic: bool,
    /// The number of type parameters the trait declares beside its
    /// dispatched positions, which an impl gives after the dispatched types
    /// in `type_args`: 1 for the standard trait `From(source)`.
    pub extra_type_params: u8,
}

impl TraitDef {
    /// The number of positions the trait's methods dispatch on: that of its
    /// first method, which the check requires of every method.
    pub fn dispatch_arity(&self) -> usize {
        self.methods
            .first()
            .map_or(1, |m| m.dispatch_positions().len().max(1))
    }
}

/// What a function requires of its parameters' types.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[serde(rename_all = "snake_case")]
pub enum Typed {
    /// Parameters without a type, and `...`, are admitted.
    #[default]
    Mixed,
    /// Every parameter has a type, and there is no `...`.
    Strict,
}

impl Typed {
    pub(super) fn is_mixed(&self) -> bool {
        *self == Typed::Mixed
    }
}

/// `new_function()`: a function with typed parameters, called by its name.
#[derive(Debug, Clone, PartialEq)]
pub struct FunctionDef {
    /// The function's name.
    pub name: Name,
    /// The function's description.
    pub description: String,
    /// The function's version, from 1. The author raises it where equal
    /// arguments give another result, and not for a release of the package, a
    /// change of its speed, or another message.
    pub version: u32,
    /// The parameters, in order; none dispatches, and `...`, through which
    /// the body takes further arguments, is last.
    pub params: Vec<ParamDef>,
    /// The number of parameters, from the first, that an argument matches
    /// by its position or by its name, as for a method
    /// ([`MethodDef::positional`]). Absent, every parameter is positional.
    pub positional: Option<usize>,
    /// The type of the value the function returns, which every call
    /// satisfies; a field type, never `Self`.
    pub return_type: Option<ReturnType>,
    /// The rules over the typed parameters, which every call satisfies after
    /// each argument satisfies its type.
    pub rules: Vec<RuleDef>,
    /// The guarantees over the typed parameters and `.result`, the value
    /// returned, which every call satisfies after the value satisfies
    /// `return_type`. Their IDs are a set of their own.
    /// spec: R8/class-system#guarantees
    pub ensures: Vec<RuleDef>,
    /// What the function requires of its parameters' types.
    pub typed: Typed,
    /// The function draws random numbers.
    pub stochastic: bool,
    /// The type that the function belongs to, for a function on a type;
    /// reserved, and refused by the check.
    pub on: Option<QualifiedName>,
}

impl FunctionDef {
    /// The typed parameters as the fields that the rules read.
    pub fn rule_scope(&self) -> Vec<FieldDef> {
        params_scope(&self.params)
    }

    /// The parameters that match an argument by its full name alone, after
    /// the positional ones, `...` left out.
    pub fn keyword_params(&self) -> &[ParamDef] {
        keyword_params(&self.params, self.positional)
    }
}

/// The parameters of `params` after the first `positional`, `...` left out:
/// none where `positional` is absent.
fn keyword_params(params: &[ParamDef], positional: Option<usize>) -> &[ParamDef] {
    let named = match params.last() {
        Some(p) if p.name() == "..." => &params[..params.len() - 1],
        _ => params,
    };
    match positional {
        Some(k) if k < named.len() => &named[k..],
        _ => &[],
    }
}

/// Typed parameters as fields, for the rules that read them.
pub(crate) fn params_scope(params: &[ParamDef]) -> Vec<FieldDef> {
    params
        .iter()
        .filter_map(|p| {
            let ty = p.ty()?.clone();
            let name = Name::new(p.name()).ok()?;
            Some(FieldDef {
                name,
                ty,
                default: None,
                description: Box::from(""),
                sensitive: false,
                unit: None,
                resolve: None,
                inherited_from: None,
                extensions: None,
            })
        })
        .collect()
}

/// The class system of a host class.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[serde(rename_all = "snake_case")]
pub enum ClassSystem {
    /// An S3 class: a name in an object's `class` attribute.
    S3,
    /// An S4 class: a class defined with `methods::setClass()`.
    S4,
    /// An implicit class: a name that `.class2()` derives from an object's
    /// type and `dim` attribute, such as `"matrix"` or `"NULL"`.
    Implicit,
    /// An S7 class: its name in an object's `class` attribute, qualified by
    /// its package, `pkg::Class`, as S7 writes it.
    S7,
}

impl ClassSystem {
    /// Every class system, in the order of this enum.
    pub const ALL: [ClassSystem; 4] = [
        ClassSystem::S3,
        ClassSystem::S4,
        ClassSystem::Implicit,
        ClassSystem::S7,
    ];

    /// The class system's name, as the IR writes it: `s3`.
    pub fn name(self) -> &'static str {
        match self {
            ClassSystem::S3 => "s3",
            ClassSystem::S4 => "s4",
            ClassSystem::Implicit => "implicit",
            ClassSystem::S7 => "s7",
        }
    }

    /// The class system of the name `name` ([`ClassSystem::name`]).
    pub fn from_name(name: &str) -> Option<ClassSystem> {
        ClassSystem::ALL.into_iter().find(|s| s.name() == name)
    }
}

/// A type an impl names: its target, or one of its type arguments.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[serde(
    tag = "kind",
    rename_all = "snake_case",
    deny_unknown_fields,
    remote = "Self"
)]
pub enum TypeRef {
    /// An R8 type, by its qualified name.
    Named {
        /// The type's qualified name.
        name: QualifiedName,
    },
    /// A class of another class system of the host language, such as R's
    /// `data.frame` or `dgCMatrix`.
    HostClass {
        /// The host language, such as `"r"`.
        host: String,
        /// The package that defines the class, when the declaration names
        /// one.
        #[serde(default, skip_serializing_if = "String::is_empty")]
        package: String,
        /// The class name.
        class: String,
        /// The class system.
        system: ClassSystem,
    },
    /// An object of a base kind of the host, without a class: a vector, a
    /// matrix, or an array of a storage type, as a field type writes it.
    Base {
        /// The shape.
        shape: BaseShape,
        /// The storage type of the elements; `None` for any.
        #[serde(default, skip_serializing_if = "Option::is_none")]
        element: Option<BaseElement>,
    },
    /// Any value: a dispatched position that an impl does not specialize.
    Any,
}

crate::ir::tagged::text_tagged!(TypeRef, "kind");

/// The shape of an object of a base kind, by its `dim`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[serde(rename_all = "snake_case")]
pub enum BaseShape {
    /// Without `dim`.
    Vector,
    /// With a `dim` of two.
    Matrix,
    /// With a `dim` of one or of more than two.
    Array,
}

/// The storage type of the elements of an object of a base kind, of a
/// scalar field type.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[cfg_attr(feature = "schema", derive(schemars::JsonSchema))]
#[serde(rename_all = "snake_case")]
pub enum BaseElement {
    /// Logical values.
    Logical,
    /// Integers.
    Integer,
    /// Doubles.
    Double,
    /// Strings.
    Character,
    /// Bytes.
    Raw,
}

impl BaseElement {
    /// Every storage type, in the order of this enum.
    pub const ALL: [BaseElement; 5] = [
        BaseElement::Logical,
        BaseElement::Integer,
        BaseElement::Double,
        BaseElement::Character,
        BaseElement::Raw,
    ];

    /// The storage type's name, as a field type's kind and the host's type
    /// name write it: `double`.
    pub fn name(self) -> &'static str {
        match self {
            BaseElement::Logical => "logical",
            BaseElement::Integer => "integer",
            BaseElement::Double => "double",
            BaseElement::Character => "character",
            BaseElement::Raw => "raw",
        }
    }

    /// The storage type of the name `name` ([`BaseElement::name`]).
    pub fn from_name(name: &str) -> Option<BaseElement> {
        BaseElement::ALL.into_iter().find(|e| e.name() == name)
    }
}

impl BaseShape {
    /// The shape's name: `vector`, `matrix`, or `array`.
    pub fn name(self) -> &'static str {
        match self {
            BaseShape::Vector => "vector",
            BaseShape::Matrix => "matrix",
            BaseShape::Array => "array",
        }
    }

    /// The shape of the name `name` ([`BaseShape::name`]).
    pub fn from_name(name: &str) -> Option<BaseShape> {
        [BaseShape::Vector, BaseShape::Matrix, BaseShape::Array]
            .into_iter()
            .find(|s| s.name() == name)
    }

    /// The shape of an object whose `dim` has `dims` elements.
    pub fn of_dims(dims: usize) -> BaseShape {
        match dims {
            0 => BaseShape::Vector,
            2 => BaseShape::Matrix,
            _ => BaseShape::Array,
        }
    }
}

impl std::fmt::Display for TypeRef {
    /// The qualified name of an R8 type, the class name of a host class, a
    /// base kind in the notation of types (`vector of double`, `matrix`), or
    /// `any`.
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            TypeRef::Named { name } => write!(f, "{name}"),
            TypeRef::HostClass { class, .. } => f.write_str(class),
            TypeRef::Base { shape, element } => match element {
                Some(e) => write!(f, "{} of {}", shape.name(), e.name()),
                None => f.write_str(shape.name()),
            },
            TypeRef::Any => f.write_str("any"),
        }
    }
}

/// `impl()`: a trait implemented for a type.
#[derive(Debug, Clone, PartialEq)]
pub struct ImplDef {
    /// The implemented trait.
    pub r#trait: QualifiedName,
    /// The types of the trait's positions after the first: its dispatched
    /// positions after the first, in order, then its type parameters, such
    /// as the source of `From(source)`. Rust writes the impl
    /// `impl Trait<B> for A`.
    pub type_args: Vec<TypeRef>,
    /// What the trait is implemented for: its first dispatched position.
    pub target: TypeRef,
    /// The value of the trait's tag member; defaults to the type's name.
    pub tag_value: Option<String>,
    /// The methods this impl defines; the others take the trait's default
    /// implementations.
    pub methods: Vec<ImplMethod>,
}

impl ImplDef {
    /// The impl as a refusal names it, `impl demo::Fit for demo::Linear`.
    pub fn title(&self) -> String {
        format!("impl {} for {}", self.r#trait, self.target)
    }
}

/// A method an impl defines: its name, or an object that also gives the
/// type of the value this impl's method returns, which fits the trait
/// method's return type.
#[derive(Debug, Clone, PartialEq)]
pub enum ImplMethod {
    /// A method that returns the trait method's return type.
    Name(MethodName),
    /// A method with its own return type.
    Typed(TypedImplMethod),
}

/// The object form of an [`ImplMethod`].
#[derive(Debug, Clone, PartialEq)]
pub struct TypedImplMethod {
    /// The method's name.
    pub name: MethodName,
    /// The type of the value the method returns.
    pub return_type: FieldType,
}

impl ImplMethod {
    /// The method's name.
    pub fn name(&self) -> &MethodName {
        match self {
            ImplMethod::Name(n) => n,
            ImplMethod::Typed(t) => &t.name,
        }
    }

    /// The method's own return type, when it declares one.
    pub fn return_type(&self) -> Option<&FieldType> {
        match self {
            ImplMethod::Name(_) => None,
            ImplMethod::Typed(t) => Some(&t.return_type),
        }
    }
}

impl From<MethodName> for ImplMethod {
    fn from(name: MethodName) -> Self {
        ImplMethod::Name(name)
    }
}

crate::ir::tagged::map_only!(RuleDef, HostDefault);
