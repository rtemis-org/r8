//! The declarations of types: `struct` with its fields, `table` with its columns, the rules of
//! each, and the attributes above each part.

use rtemis_r8_parser::{ParsedExpr, ParsedType, ParsedTypeKind, SourceSpan};

use super::{Identifier, Parameter, Rationale, Value, are_same, is_same_name};

/// `struct name { fields, rules { ... } }`, the declaration of a type whose values have one
/// value for each field.
///
/// The parser reads the form alone. Whether each type exists, whether a default is a value of
/// its type, and what a rule can read, the core decides.
#[derive(Debug, Clone, PartialEq)]
pub struct Struct {
    pub(crate) name: Identifier,
    pub(crate) attributes: Box<[Attribute]>,
    pub(crate) members: Members,
}

/// The words of the attributes that a declaration of a type takes.
pub(crate) const OF_DECLARATION: [&str; 3] = ["description", "version", "extension"];

impl Struct {
    /// The words of the attributes that a struct takes.
    pub const ATTRIBUTES: [&'static str; 3] = OF_DECLARATION;

    /// The name.
    pub fn name(&self) -> &Identifier {
        &self.name
    }

    /// The attributes above the word `struct`, in the text's order: no two of one word, but
    /// for `extension`, of which no two have one key.
    pub fn attributes(&self) -> &[Attribute] {
        &self.attributes
    }

    /// The fields, no two of one name, in the text's order.
    pub fn fields(&self) -> &[Field] {
        &self.members.fields
    }

    /// The rules of the block `rules`, in the text's order.
    pub fn rules(&self) -> &[DeclaredRule] {
        self.members.rules()
    }

    pub(super) fn is_same(&self, other: &Struct) -> bool {
        self.name.name == other.name.name
            && are_same(&self.attributes, &other.attributes, Attribute::is_same)
            && self.members.is_same(&other.members)
    }
}

/// `table name { columns, rules { ... } }`, the declaration of the type of a table, or
/// `open table`, which admits other columns too.
///
/// The parser reads the form alone, as that of a [`Struct`].
#[derive(Debug, Clone, PartialEq)]
pub struct Table {
    pub(crate) name: Identifier,
    pub(crate) attributes: Box<[Attribute]>,
    pub(crate) columns: Columns,
}

impl Table {
    /// The words of the attributes that a table takes.
    pub const ATTRIBUTES: [&'static str; 3] = OF_DECLARATION;

    /// The name.
    pub fn name(&self) -> &Identifier {
        &self.name
    }

    /// The attributes above the declaration, in the text's order: no two of one word, but for
    /// `extension`, of which no two have one key.
    pub fn attributes(&self) -> &[Attribute] {
        &self.attributes
    }

    /// The columns and the rules.
    pub fn columns(&self) -> &Columns {
        &self.columns
    }

    pub(super) fn is_same(&self, other: &Table) -> bool {
        self.name.name == other.name.name
            && are_same(&self.attributes, &other.attributes, Attribute::is_same)
            && self.columns.is_same(&other.columns)
    }
}

/// The columns of a table and its rules: those of a declaration [`Table`], or of a type in
/// place, `Table { day: integer }`.
#[derive(Debug, Clone, PartialEq)]
pub struct Columns {
    pub(crate) is_open: bool,
    pub(crate) members: Members,
}

impl Columns {
    /// The columns, no two of one name, in the text's order. None has a default.
    pub fn columns(&self) -> &[Field] {
        &self.members.fields
    }

    /// The rules of the block `rules`, in the text's order, which each row satisfies.
    pub fn rules(&self) -> &[DeclaredRule] {
        self.members.rules()
    }

    /// Whether the table admits other columns, as `open` states.
    pub fn is_open(&self) -> bool {
        self.is_open
    }

    /// The place of the braces.
    pub fn span(&self) -> SourceSpan {
        self.members.braces
    }

    pub(super) fn is_same(&self, other: &Columns) -> bool {
        self.is_open == other.is_open && self.members.is_same(&other.members)
    }
}

/// The braces of a declaration: its fields or columns, and then its rules.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct Members {
    pub(crate) fields: Box<[Field]>,
    pub(crate) rules: Option<Rules>,
    /// The place of the braces.
    pub(crate) braces: SourceSpan,
}

impl Members {
    fn rules(&self) -> &[DeclaredRule] {
        self.rules.as_ref().map_or(&[], |r| &r.rules)
    }

    fn is_same(&self, other: &Members) -> bool {
        are_same(&self.fields, &other.fields, Field::is_same)
            && are_same(self.rules(), other.rules(), DeclaredRule::is_same)
    }
}

/// Gives `take` the place of the braces of each table in place that `ty` holds, in the text's
/// order.
pub(crate) fn braces_of(ty: &ParsedType, take: &mut impl FnMut(bool, SourceSpan)) {
    match &ty.kind {
        ParsedTypeKind::Optional(inner) => braces_of(inner, take),
        ParsedTypeKind::Table { is_open, braces } => take(*is_open, *braces),
        ParsedTypeKind::Named { members, .. } => {
            members.iter().for_each(|m| braces_of(m, take));
        }
    }
}

/// A field of a [`Struct`]: a name, its type, and its default, below its attributes; or a column
/// of a table.
#[derive(Debug, Clone, PartialEq)]
pub struct Field {
    pub(crate) parameter: Parameter,
    pub(crate) is_optional: bool,
    pub(crate) is_unique: bool,
    pub(crate) attributes: Box<[Attribute]>,
    pub(crate) rationale: Option<Rationale>,
}

impl Field {
    /// The words of the attributes that a field takes.
    pub const ATTRIBUTES: [&'static str; 5] =
        ["description", "unit", "sensitive", "extension", "resolve"];

    /// The words of the attributes that a column takes.
    pub const ATTRIBUTES_OF_COLUMN: [&'static str; 4] =
        ["description", "unit", "sensitive", "extension"];

    /// The name.
    pub fn name(&self) -> &Identifier {
        &self.parameter.name
    }

    /// The type, without the word `optional`.
    pub fn ty(&self) -> &ParsedType {
        &self.parameter.ty
    }

    /// The value after `=`, which a value of the struct takes where it states none.
    pub fn default(&self) -> Option<&Value> {
        self.parameter.default.as_ref()
    }

    /// Whether `optional` stands before the name: the field can hold `nothing`, and holds it
    /// where a value of the struct leaves the field out. Such a field has no default. A table
    /// can lack such a column.
    pub fn is_optional(&self) -> bool {
        self.is_optional
    }

    /// Whether `unique` stands before the name of a column, whose cells are then distinct.
    pub fn is_unique(&self) -> bool {
        self.is_unique
    }

    /// The columns of each table in place, `Table { ... }`, that the type holds, in the text's
    /// order.
    pub fn tables(&self) -> &[Columns] {
        &self.parameter.tables
    }

    /// The attributes above the name, in the text's order: no two of one word, but for
    /// `extension`, of which no two have one key.
    pub fn attributes(&self) -> &[Attribute] {
        &self.attributes
    }

    /// The lines of `///` directly above the field: why the struct has it.
    pub fn rationale(&self) -> Option<&Rationale> {
        self.rationale.as_ref()
    }

    fn is_same(&self, other: &Field) -> bool {
        (self.is_optional, self.is_unique) == (other.is_optional, other.is_unique)
            && self.parameter.is_same(&other.parameter)
            && are_same(&self.attributes, &other.attributes, Attribute::is_same)
    }
}

/// The block `rules { ... }` after the fields.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct Rules {
    pub(crate) rules: Box<[DeclaredRule]>,
    /// The place of the braces.
    pub(crate) braces: SourceSpan,
}

/// A rule of the block `rules`: `name = rule(condition)`, `rule(condition)`, or `@name`, a rule
/// that a statement before has named.
#[derive(Debug, Clone, PartialEq)]
pub struct DeclaredRule {
    pub(crate) name: Option<Identifier>,
    pub(crate) value: Value,
    pub(crate) rationale: Option<Rationale>,
}

impl DeclaredRule {
    /// The name before `=`, or after `@`; `None` for a call alone.
    pub fn name(&self) -> Option<&Identifier> {
        self.name.as_ref()
    }

    /// The call of `rule()`, or `@name`.
    pub fn value(&self) -> &Value {
        &self.value
    }

    /// The lines of `///` directly above the name.
    pub fn rationale(&self) -> Option<&Rationale> {
        self.rationale.as_ref()
    }

    /// The first byte, that of the name or of the value.
    pub(crate) fn start(&self) -> u32 {
        let value = self.value.span.start;
        self.name
            .as_ref()
            .map_or(value, |n| value.min(n.span.start))
    }

    fn is_same(&self, other: &DeclaredRule) -> bool {
        is_same_name(self.name(), other.name()) && self.value.is_same(&other.value)
    }
}

/// `#[word]` or `#[word(value)]` above a part of a declaration, a fact of it apart from its type.
#[derive(Debug, Clone, PartialEq)]
pub struct Attribute {
    pub(crate) word: Identifier,
    pub(crate) value: AttributeValue,
    pub(crate) span: SourceSpan,
}

/// What an [`Attribute`] states beside its word, which decides the variant.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum AttributeValue {
    /// Nothing: `#[sensitive]`.
    Flag,
    /// `#[description("...")]` or `#[unit("...")]`: one line with a character that prints.
    String(Box<str>),
    /// `#[version(2)]`, from 1.
    Version(i32),
    /// `#[extension("lab:tunable", true)]`: a key, and its value.
    Extension {
        /// The key.
        key: Box<str>,
        /// The value.
        value: Value,
    },
    /// `#[resolve(context)]`: the context of a call fills the field.
    Context,
    /// `#[resolve(compute = 1 / cost)]`: the calculation over the other fields that fills it.
    Compute(ParsedExpr),
}

impl Attribute {
    /// The word, one of those that the declaration takes.
    pub fn word(&self) -> &Identifier {
        &self.word
    }

    /// What stands in the parentheses.
    pub fn value(&self) -> &AttributeValue {
        &self.value
    }

    /// The place from `#[` to `]`.
    pub fn span(&self) -> SourceSpan {
        self.span
    }

    /// The string of the attribute `word` among `attributes`.
    pub(super) fn string_of<'a>(attributes: &'a [Attribute], word: &str) -> Option<&'a str> {
        let found = attributes.iter().find(|a| a.word.name() == word)?;
        match &found.value {
            AttributeValue::String(s) => Some(s),
            _ => None,
        }
    }

    /// The key of an extension.
    pub(crate) fn key(&self) -> Option<&str> {
        match &self.value {
            AttributeValue::Extension { key, .. } => Some(key),
            _ => None,
        }
    }

    pub(super) fn is_same(&self, other: &Attribute) -> bool {
        use AttributeValue as V;
        let is_same_value = match (&self.value, &other.value) {
            (V::Extension { key: k, value: a }, V::Extension { key: l, value: b }) => {
                k == l && a.is_same(b)
            }
            (V::Compute(a), V::Compute(b)) => a.is_same(b),
            (a, b) => a == b,
        };
        self.word.name == other.word.name && is_same_value
    }
}
