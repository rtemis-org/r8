//! The kind of value that a read expects, the form in which the reader reads
//! it, and the noun of the pair: a double is "a numeric vector" in an R
//! object, "a number" in a JSON document and in a Python object, and "a
//! double" in a declaration's literal. The form is a fact of the problem, so
//! the noun is the same under every syntax of a message.

use std::borrow::Cow;

use crate::metadata::ColumnKind;

/// The kind of value that a read expects: a type without its parameters, or
/// a part of a type's form, such as a key of a map or a level of a factor.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ValueKind {
    /// A logical.
    Logical,
    /// An integer.
    Integer,
    /// A position (`type_position()`).
    Position,
    /// A double.
    Double,
    /// A string.
    Character,
    /// A date.
    Date,
    /// A date-time; `civil_given`, whether the value found is a civil
    /// date-time, whose conversion in a zone R's noun names.
    Datetime {
        /// Whether the value found is a civil date-time.
        civil_given: bool,
    },
    /// A civil date-time; `instant_given`, whether the value found is a
    /// date-time, whose conversion in a zone R's noun names.
    CivilDatetime {
        /// Whether the value found is a date-time.
        instant_given: bool,
    },
    /// A date-time whose attribute of its zone states one zone.
    ZoneAttribute,
    /// A vector of scalars of any type.
    Atomic,
    /// Bytes.
    Raw,
    /// A value of `type_semi_structured()`.
    SemiStructured,
    /// A vector.
    Vec,
    /// A vector of the cells of a column of this kind.
    Column(ColumnKind),
    /// A list without names.
    UnnamedList,
    /// A list with names: R's form of a map whose values are not scalars.
    NamedList,
    /// A map; `ordered`, whether it holds its entries in their order
    /// (`type_index_map()`).
    Map {
        /// Whether the map holds its entries in their order.
        ordered: bool,
    },
    /// A key of a map.
    MapKey,
    /// A factor: ordered, unordered, or either (`None`).
    Factor {
        /// Whether the factor is ordered; `None` for either.
        ordered: Option<bool>,
    },
    /// A level of a factor.
    Level,
    /// A dense matrix or array.
    Dense,
    /// An array whose items are of the kind of the type's items.
    DenseItems,
    /// An array of this many dimensions.
    DenseDims(u32),
    /// A sparse matrix.
    Sparse,
    /// A table.
    Table,
    /// A value of a struct type.
    Record,
    /// A value of any kind, not a missing one.
    Value,
    /// Cells of the kinds that a column holds.
    Cells,
    /// A map of a declaration's extensions, by name.
    Extensions,
}

/// The form in which a reader reads a value, whose words name each kind:
/// an R object, a Python object, a JSON document, or a declaration's
/// literal.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ValueForm {
    /// An R object, read by R's view.
    R,
    /// A Python object, read by Python's view.
    Python,
    /// A JSON document ([`crate::access::JsonOf`]).
    Json,
    /// A declaration's literal ([`crate::ir::Literal`]), named in R8's nouns.
    Literal,
}

impl ValueKind {
    /// A date-time, where no civil date-time is given.
    pub const DATETIME: ValueKind = ValueKind::Datetime { civil_given: false };

    /// A civil date-time, where no date-time is given.
    pub const CIVIL_DATETIME: ValueKind = ValueKind::CivilDatetime {
        instant_given: false,
    };

    /// The kinds of time, whose values admit no `NaN` (`nan_value`), each
    /// named by R8's noun.
    pub const TIMES: [ValueKind; 3] = [
        ValueKind::Date,
        ValueKind::DATETIME,
        ValueKind::CIVIL_DATETIME,
    ];

    /// The noun of the kind, with its article, in the words of `form`, or in
    /// R8's own words where `form` is `None` or names the kind as R8 does.
    pub fn noun(self, form: Option<ValueForm>) -> Cow<'static, str> {
        form.and_then(|f| f.noun(self))
            .unwrap_or_else(|| self.r8_noun())
    }

    /// R8's own noun of the kind, with its article: the words of a
    /// declaration's literal, and of a problem whose form has no words of
    /// its own for the kind.
    pub fn r8_noun(self) -> Cow<'static, str> {
        Cow::Borrowed(match self {
            ValueKind::Logical => "a logical",
            ValueKind::Integer => "an integer",
            ValueKind::Position => "a position",
            ValueKind::Double => "a double",
            ValueKind::Character => "a string",
            ValueKind::Date => "a date",
            ValueKind::Datetime { .. } => "a date-time",
            ValueKind::CivilDatetime { .. } => "a civil date-time",
            ValueKind::ZoneAttribute => "a date-time that states one zone",
            ValueKind::Atomic => "a vector of scalars",
            ValueKind::Raw => "bytes",
            ValueKind::SemiStructured => "a free-form value",
            ValueKind::Vec => "a vector",
            ValueKind::Column(kind) => return Cow::Owned(format!("{} vector", kind.noun())),
            ValueKind::UnnamedList => "a list without names",
            ValueKind::NamedList => "a list with names",
            ValueKind::Map { .. } => "a map",
            ValueKind::MapKey => "a string key",
            ValueKind::Factor { ordered: None } => "a factor",
            ValueKind::Factor {
                ordered: Some(true),
            } => "an ordered factor",
            ValueKind::Factor {
                ordered: Some(false),
            } => "an unordered factor",
            ValueKind::Level => "a level",
            ValueKind::Dense => "a matrix",
            ValueKind::DenseItems => "an array of the type's items",
            ValueKind::DenseDims(n) => return dims_noun(n),
            ValueKind::Sparse => "a sparse matrix",
            ValueKind::Table => "a table",
            ValueKind::Record => "a record",
            ValueKind::Value => "a value",
            ValueKind::Cells => "cells of one kind of column",
            ValueKind::Extensions => "a named list of extensions",
        })
    }
}

impl ValueForm {
    /// The noun of `kind` in the words of the form, `None` for a kind that no
    /// reader of the form expects, which R8's noun names
    /// ([`ValueKind::r8_noun`]). Each form's match lists every kind, so that a
    /// new kind takes a decision in each.
    pub fn noun(self, kind: ValueKind) -> Option<Cow<'static, str>> {
        match self {
            ValueForm::R => super::r::form_noun(kind),
            ValueForm::Python => super::python::form_noun(kind),
            ValueForm::Json => json_noun(kind),
            ValueForm::Literal => Some(kind.r8_noun()),
        }
    }
}

/// An array of `n` dimensions: "an array of one dimension", "an array of 3
/// dimensions".
pub(super) fn dims_noun(n: u32) -> Cow<'static, str> {
    match n {
        1 => Cow::Borrowed("an array of one dimension"),
        n => Cow::Owned(format!("an array of {n} dimensions")),
    }
}

/// The noun of `kind` in a JSON document, as R8's JSON form writes each
/// type ([`crate::access::JsonOf`]).
fn json_noun(kind: ValueKind) -> Option<Cow<'static, str>> {
    Some(Cow::Borrowed(match kind {
        ValueKind::Logical => "a logical",
        ValueKind::Integer => "an integer",
        ValueKind::Double => "a number",
        ValueKind::Character => "a string",
        ValueKind::Date => "a date string",
        ValueKind::Datetime { .. } => "a date-time string",
        ValueKind::CivilDatetime { .. } => "a civil date-time string",
        ValueKind::Raw => "a base64 string",
        ValueKind::SemiStructured => "a JSON value",
        ValueKind::Vec => "an array",
        ValueKind::Map { ordered: false } | ValueKind::Record => "an object",
        ValueKind::Map { ordered: true } => "an array of {\"name\", \"value\"} pairs",
        ValueKind::MapKey => "a string key",
        ValueKind::Level => "a level",
        ValueKind::Dense | ValueKind::Sparse => "an object with `shape`",
        ValueKind::Table => "a table object",
        ValueKind::Position
        | ValueKind::ZoneAttribute
        | ValueKind::Atomic
        | ValueKind::UnnamedList
        | ValueKind::NamedList
        | ValueKind::Factor { .. }
        | ValueKind::DenseItems
        | ValueKind::DenseDims(_)
        | ValueKind::Value
        | ValueKind::Column(_)
        | ValueKind::Cells
        | ValueKind::Extensions => return None,
    }))
}

/// How the R object found where a value of a named type is expected relates
/// to a value of that type, which the expectation states after it, with the
/// call that gives the value of the type where one does.
#[derive(Debug, Clone, PartialEq)]
pub enum ValueRelation {
    /// A value of the type made under another declaration than the registered
    /// one: what differs, and whether `update` converts it.
    OtherDeclaration(Box<crate::update::OtherDeclaration>),
    /// A value of the descendant of the type, by its qualified name, whose
    /// value of the type `r8upcast()` gives.
    Descendant(String),
    /// A value of the table type of this qualified name, given for
    /// `R8::Raven`, whose raven `r8upcast(x, Raven)` gives.
    TableForRaven(String),
    /// A list with the class of a value of the type, which is no value.
    ClassAlone,
}

impl ValueRelation {
    /// The clause that follows the expectation of a value of `of`, in the
    /// syntax `s`.
    pub(super) fn clause(&self, of: &crate::name::QualifiedName, s: &dyn super::Syntax) -> String {
        match self {
            ValueRelation::OtherDeclaration(o) => format!(", found one {}", o.message(s)),
            ValueRelation::Descendant(child) => format!(
                ", found one of its descendant `{child}`; r8upcast() gives its value of `{of}`"
            ),
            ValueRelation::TableForRaven(table) => format!(
                ", found a table of `{table}`; r8upcast(x, Raven) gives its raven"
            ),
            ValueRelation::ClassAlone => ", found a list with the class of one, as dput() and a write of its elements in C code give it; construct the value with its type".to_string(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Every kind, with one count of dimensions.
    const ALL: [ValueKind; 35] = [
        ValueKind::Logical,
        ValueKind::Integer,
        ValueKind::Position,
        ValueKind::Double,
        ValueKind::Character,
        ValueKind::Date,
        ValueKind::Datetime { civil_given: false },
        ValueKind::Datetime { civil_given: true },
        ValueKind::CivilDatetime {
            instant_given: false,
        },
        ValueKind::CivilDatetime {
            instant_given: true,
        },
        ValueKind::ZoneAttribute,
        ValueKind::Atomic,
        ValueKind::Raw,
        ValueKind::SemiStructured,
        ValueKind::Vec,
        ValueKind::Column(ColumnKind::Character),
        ValueKind::UnnamedList,
        ValueKind::NamedList,
        ValueKind::Map { ordered: false },
        ValueKind::Map { ordered: true },
        ValueKind::MapKey,
        ValueKind::Factor { ordered: None },
        ValueKind::Factor {
            ordered: Some(true),
        },
        ValueKind::Factor {
            ordered: Some(false),
        },
        ValueKind::Level,
        ValueKind::Dense,
        ValueKind::DenseItems,
        ValueKind::DenseDims(1),
        ValueKind::DenseDims(3),
        ValueKind::Sparse,
        ValueKind::Table,
        ValueKind::Record,
        ValueKind::Value,
        ValueKind::Cells,
        ValueKind::Extensions,
    ];

    /// The kinds that no reader of each form expects, which R8's noun names: a
    /// new kind, or a reader of a form that comes to expect one of these,
    /// changes this list with the form's words.
    #[test]
    fn each_form_names_the_kinds_its_readers_expect() {
        let unnamed = |form: ValueForm| -> Vec<ValueKind> {
            ALL.iter()
                .copied()
                .filter(|k| form.noun(*k).is_none())
                .collect()
        };
        assert_eq!(
            unnamed(ValueForm::R),
            [
                ValueKind::SemiStructured,
                ValueKind::Column(ColumnKind::Character),
                ValueKind::MapKey,
                ValueKind::Level,
                ValueKind::DenseItems,
                ValueKind::DenseDims(1),
                ValueKind::DenseDims(3),
                ValueKind::Record,
                ValueKind::Cells,
                ValueKind::Extensions,
            ]
        );
        assert_eq!(
            unnamed(ValueForm::Python),
            [
                ValueKind::Position,
                ValueKind::ZoneAttribute,
                ValueKind::Atomic,
                ValueKind::SemiStructured,
                ValueKind::Column(ColumnKind::Character),
                ValueKind::UnnamedList,
                ValueKind::NamedList,
                ValueKind::MapKey,
                ValueKind::Level,
                ValueKind::Dense,
                ValueKind::Sparse,
                ValueKind::Table,
                ValueKind::Record,
                ValueKind::Value,
                ValueKind::Extensions,
            ]
        );
        assert_eq!(
            unnamed(ValueForm::Json),
            [
                ValueKind::Position,
                ValueKind::ZoneAttribute,
                ValueKind::Atomic,
                ValueKind::Column(ColumnKind::Character),
                ValueKind::UnnamedList,
                ValueKind::NamedList,
                ValueKind::Factor { ordered: None },
                ValueKind::Factor {
                    ordered: Some(true),
                },
                ValueKind::Factor {
                    ordered: Some(false),
                },
                ValueKind::DenseItems,
                ValueKind::DenseDims(1),
                ValueKind::DenseDims(3),
                ValueKind::Value,
                ValueKind::Cells,
                ValueKind::Extensions,
            ]
        );
        assert!(unnamed(ValueForm::Literal).is_empty());
    }

    #[test]
    fn a_column_is_named_by_the_kind_of_its_cells() {
        let noun = |kind| ValueKind::Column(kind).noun(None).into_owned();
        assert_eq!(noun(ColumnKind::Character), "a character vector");
        assert_eq!(noun(ColumnKind::Integer), "an integer vector");
        assert_eq!(
            noun(ColumnKind::Factor { ordered: true }),
            "an ordered factor vector"
        );
    }

    #[test]
    fn the_kinds_of_time_take_r8s_nouns() {
        let nouns: Vec<Cow<str>> = ValueKind::TIMES.iter().map(|k| k.noun(None)).collect();
        assert_eq!(nouns, ["a date", "a date-time", "a civil date-time"]);
    }
}
