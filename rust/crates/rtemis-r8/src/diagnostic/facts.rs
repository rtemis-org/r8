//! The facts of the messages worded as records, each a Rust type: an argument
//! error or a value error implements [`Refusal`], and an error of state or a
//! warning implements [`Condition`].
//!
//! The family of refusals of an argument of the wrong kind has one code for
//! each pair of what the function takes ([`Takes`]) and what it got
//! ([`Object`]): `<takes>_is_<object>`, such as `struct_type_is_value`
//! ([`refused_code`]).
//!
//! spec: R8/class-system#declaring-types-in-r

use serde_json::json;

use super::call::{call, reference, splice, type_object};
use super::{Condition, Object, PairKind, Received, Refusal, Severity, StateKind, Suggestion};
use crate::problem::Syntax;

/// What a function takes as an argument, in a refusal of an argument of the
/// wrong kind.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Takes {
    /// An R8 type object.
    Type,
    /// An R8 struct type object.
    StructType,
    /// An R8 struct type object or a value of one.
    StructTypeOrValue,
    /// A value of an R8 struct.
    StructValue,
    /// An R8 value.
    Value,
    /// A typed function.
    TypedFunction,
    /// A list of typed functions.
    TypedFunctions,
    /// A function written in R.
    RFunction,
    /// A function.
    Function,
    /// A trait object.
    Trait,
    /// A generic or a trait object.
    GenericOrTrait,
    /// A named list of fields.
    NamedFields,
    /// A named list of the values of context fields.
    Context,
    /// A number of rows.
    Rows,
    /// A table.
    Table,
    /// A value of `dyn(R8::Tabular)`.
    Tabular,
    /// A table type.
    TableType,
    /// A list of rules.
    Rules,
    /// A value to lay out.
    Layout,
    /// A rule.
    Rule,
    /// A named list of columns.
    ColumnsList,
    /// The name of a new column.
    ColumnName,
    /// A compression of a file.
    Compression,
    /// A type of doubles that admits non-finite values.
    FlagsType,
    /// A type of doubles that admits infinite values.
    FlagInfinite,
    /// A named list of types of doubles that admit non-finite values.
    FlagsTypes,
    /// What has a schema.
    Schema,
    /// What has a JSON form.
    Json,
    /// What has a JSON Schema.
    JsonSchema,
    /// The type of a method of a generic.
    MethodType,
    /// The struct whose fields are the columns of a table or a matrix type.
    StructColumns,
}

impl Takes {
    /// Every kind of argument, in the order of this enum.
    pub const ALL: [Takes; 31] = [
        Takes::Type,
        Takes::StructType,
        Takes::StructTypeOrValue,
        Takes::StructValue,
        Takes::Value,
        Takes::TypedFunction,
        Takes::TypedFunctions,
        Takes::RFunction,
        Takes::Function,
        Takes::Trait,
        Takes::GenericOrTrait,
        Takes::NamedFields,
        Takes::Context,
        Takes::Rows,
        Takes::Table,
        Takes::Tabular,
        Takes::TableType,
        Takes::Rules,
        Takes::Layout,
        Takes::Rule,
        Takes::ColumnsList,
        Takes::ColumnName,
        Takes::Compression,
        Takes::FlagsType,
        Takes::FlagInfinite,
        Takes::FlagsTypes,
        Takes::Schema,
        Takes::Json,
        Takes::JsonSchema,
        Takes::MethodType,
        Takes::StructColumns,
    ];

    /// The kind of argument that a host's key names, such as `"struct_type"`;
    /// `"tabular_qualified"` is [`Takes::Tabular`] for a function of another
    /// package, and `"check_type"` [`Takes::TableType`].
    pub fn from_key(key: &str) -> Option<Takes> {
        Some(match key {
            "type" => Takes::Type,
            "struct_type" => Takes::StructType,
            "struct_type_or_value" => Takes::StructTypeOrValue,
            "struct_value" => Takes::StructValue,
            "value" => Takes::Value,
            "typed_function" => Takes::TypedFunction,
            "typed_functions" => Takes::TypedFunctions,
            "function_body" => Takes::RFunction,
            "function" => Takes::Function,
            "trait" => Takes::Trait,
            "generic_or_trait" => Takes::GenericOrTrait,
            "named_fields" => Takes::NamedFields,
            "context" => Takes::Context,
            "rows" => Takes::Rows,
            "table" => Takes::Table,
            "tabular" | "tabular_qualified" => Takes::Tabular,
            "check_type" => Takes::TableType,
            "rules" => Takes::Rules,
            "layout" => Takes::Layout,
            "rule" => Takes::Rule,
            "columns_list" => Takes::ColumnsList,
            "column_name" => Takes::ColumnName,
            "compression" => Takes::Compression,
            "flags_type" => Takes::FlagsType,
            "flag_infinite" => Takes::FlagInfinite,
            "flags_types" => Takes::FlagsTypes,
            "schema" => Takes::Schema,
            "json" => Takes::Json,
            "json_schema" => Takes::JsonSchema,
            "method_type" => Takes::MethodType,
            "struct_columns" => Takes::StructColumns,
            _ => return None,
        })
    }

    /// The name of the kind of argument in a code.
    pub fn name(self) -> &'static str {
        match self {
            Takes::Type => "type",
            Takes::StructType => "struct_type",
            Takes::StructTypeOrValue => "struct_type_or_value",
            Takes::StructValue => "struct_value",
            Takes::Value => "value",
            Takes::TypedFunction => "typed_function",
            Takes::TypedFunctions => "typed_functions",
            Takes::RFunction => "r_function",
            Takes::Function => "function",
            Takes::Trait => "trait",
            Takes::GenericOrTrait => "generic_or_trait",
            Takes::NamedFields => "named_fields",
            Takes::Context => "context",
            Takes::Rows => "rows",
            Takes::Table => "table",
            Takes::Tabular => "tabular",
            Takes::TableType => "table_type",
            Takes::Rules => "rules",
            Takes::Layout => "layout",
            Takes::Rule => "rule",
            Takes::ColumnsList => "columns_list",
            Takes::ColumnName => "column_name",
            Takes::Compression => "compression",
            Takes::FlagsType => "flags_type",
            Takes::FlagInfinite => "flag_infinite",
            Takes::FlagsTypes => "flags_types",
            Takes::Schema => "schema",
            Takes::Json => "json",
            Takes::JsonSchema => "json_schema",
            Takes::MethodType => "method_type",
            Takes::StructColumns => "struct_columns",
        }
    }

    /// The kind of a refusal of the argument: an argument of the wrong kind,
    /// or an argument of a declaration, of a dispatched call, of a function's
    /// options, or of text output.
    pub fn kind(self) -> super::Kind {
        use super::Kind;
        match self {
            Takes::RFunction | Takes::Function | Takes::Trait | Takes::StructColumns => {
                Kind::Declaration
            }
            Takes::MethodType => Kind::Dispatch,
            Takes::Layout => Kind::Text,
            Takes::Rows
            | Takes::Tabular
            | Takes::TableType
            | Takes::Rules
            | Takes::Rule
            | Takes::ColumnsList
            | Takes::ColumnName
            | Takes::FlagsType
            | Takes::FlagInfinite
            | Takes::FlagsTypes => Kind::Argument,
            _ => Kind::Type,
        }
    }

    /// What the function takes, as the line Expected and a refusal state it.
    pub fn phrase(self) -> &'static str {
        match self {
            Takes::Type | Takes::MethodType => "an R8 type object",
            Takes::StructType | Takes::StructColumns => "an R8 struct type object",
            Takes::StructTypeOrValue => "an R8 struct type object or a value of one",
            Takes::StructValue => "a value of an R8 struct",
            Takes::Value => "an R8 value",
            Takes::TypedFunction => "a typed function of new_function()",
            Takes::TypedFunctions => "a list of typed functions of new_function()",
            Takes::RFunction => "a function written in R, such as function(x = arg_double()) x",
            Takes::Function => "a function",
            Takes::Trait => "a trait object of new_trait()",
            Takes::GenericOrTrait => "a generic of generic() or a trait object",
            Takes::NamedFields => "a named list of fields",
            Takes::Context => "a named list of the values of context fields",
            Takes::Rows => "a number of rows, such as 1000",
            Takes::Table => "a table, such as r8to_raven(data), or a data frame",
            Takes::Tabular => "a value of dyn(R8::Tabular), such as a data frame or a table",
            Takes::TableType => "a table type, an R8 table type object or type_table()",
            Takes::Rules => "a list of rules, such as list(rule(age >= 0))",
            Takes::Layout => "an R8 value, a list, or a data frame",
            Takes::Rule => "a rule, such as rule(age >= 18)",
            Takes::ColumnsList => "a named list, such as list(bmi = w / h^2)",
            Takes::ColumnName => "the name of a new column, one string",
            Takes::Compression => "one of \"gzip\", \"none\", \"bzip2\", and \"xz\"",
            Takes::FlagsType => {
                "type_double() with `infinite = TRUE`, `nan = TRUE`, or both, and no bounds"
            }
            Takes::FlagInfinite => {
                "type_double(infinite = TRUE), with no bounds; a rule's expression gives no NaN, which it reads as missing"
            }
            Takes::FlagsTypes => {
                "a named list of type_double() with `infinite = TRUE`, `nan = TRUE`, or both, by column"
            }
            Takes::Schema => "an R8 type, a typed function of new_function(), or an R8 value",
            Takes::Json => {
                "an R8 value, an R8 type, a field type, or a typed function of new_function()"
            }
            Takes::JsonSchema => "an R8 type or a typed function of new_function()",
        }
    }
}

/// The code of the refusal of `object` where a function takes `takes`:
/// `<takes>_is_<object>`.
pub fn refused_code(takes: Takes, object: Object) -> String {
    format!("{}_is_{}", takes.name(), object.name())
}

/// A type object that a function takes, where a call gave a value.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TypeTakes {
    /// [`Takes::Type`].
    Type,
    /// [`Takes::StructType`].
    StructType,
    /// [`Takes::StructTypeOrValue`].
    StructTypeOrValue,
}

impl TypeTakes {
    /// The kind of argument, if it is a type object of an argument of the wrong
    /// kind.
    pub fn of(takes: Takes) -> Option<TypeTakes> {
        match takes {
            Takes::Type => Some(TypeTakes::Type),
            Takes::StructType => Some(TypeTakes::StructType),
            Takes::StructTypeOrValue => Some(TypeTakes::StructTypeOrValue),
            _ => None,
        }
    }

    fn takes(self) -> Takes {
        match self {
            TypeTakes::Type => Takes::Type,
            TypeTakes::StructType => Takes::StructType,
            TypeTakes::StructTypeOrValue => Takes::StructTypeOrValue,
        }
    }

    fn noun(self) -> &'static str {
        match self {
            TypeTakes::Type => "a type",
            TypeTakes::StructType | TypeTakes::StructTypeOrValue => "a struct type",
        }
    }
}

/// A value where a function takes a type object: `` `type` is a value, not a
/// struct type. [struct_type_is_value] ``.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ValueForType {
    /// The argument.
    pub argument: String,
    /// What the function takes.
    pub takes: TypeTakes,
    /// The value, as the host describes it.
    pub received: Received,
}

impl Refusal for ValueForType {
    fn code(&self) -> String {
        refused_code(self.takes.takes(), Object::Value)
    }
    fn kind(&self) -> PairKind {
        PairKind::Type
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        format!(
            "{} is a value, not {}.",
            s.name(&self.argument),
            self.takes.noun()
        )
    }
    fn expected(&self, _s: &dyn Syntax) -> String {
        self.takes.takes().phrase().to_string()
    }
    fn received(&self) -> Received {
        self.received.clone()
    }
    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        vec![Suggestion::call(
            call("R8::schema", &[("x", reference(&self.argument))]),
            "gives the type of a value",
        )]
    }
}

/// What a table constructor got as its one argument without a name.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OneArgument {
    /// A table, or another value that gives named columns.
    Table,
    /// A list.
    List,
    /// A matrix.
    Matrix,
    /// Another value, a column without a name.
    Column,
}

/// A table constructor given one argument without a name: `Raven(iris)`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RavenInput {
    /// The constructor's type, by its qualified name, such as `R8::Raven`.
    pub constructor: String,
    /// What the argument is.
    pub argument: OneArgument,
    /// The argument, as the host describes it.
    pub received: Received,
}

impl RavenInput {
    fn raven(&self) -> bool {
        self.constructor == "R8::Raven"
    }
}

impl Refusal for RavenInput {
    fn code(&self) -> String {
        match self.argument {
            OneArgument::Table => "raven_one_table",
            OneArgument::List => "raven_one_list",
            OneArgument::Matrix => "raven_one_matrix",
            OneArgument::Column => "raven_unnamed_column",
        }
        .to_string()
    }
    fn kind(&self) -> PairKind {
        PairKind::Value
    }
    fn headline(&self, _s: &dyn Syntax) -> String {
        match self.argument {
            OneArgument::Table => "One argument is a table, not a column.",
            OneArgument::List => "One argument is a list, not a column.",
            OneArgument::Matrix => "One argument is a matrix, not a column.",
            OneArgument::Column => "The column has no name.",
        }
        .to_string()
    }
    fn expected(&self, s: &dyn Syntax) -> String {
        format!(
            "columns by name, such as {}",
            s.call(&call(&self.constructor, &[("a", json!([1, 2]))]))
        )
    }
    fn received(&self) -> Received {
        self.received.clone()
    }
    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        let convert = |x: serde_json::Value| {
            if self.raven() {
                call("R8::to_raven", &[("x", x)])
            } else {
                call(
                    "R8::convert",
                    &[("x", x), ("type", type_object(&self.constructor))],
                )
            }
        };
        match self.argument {
            OneArgument::Table => vec![Suggestion::call(
                convert(reference("x")),
                "converts a data frame or a table",
            )],
            OneArgument::List => vec![Suggestion::call(
                splice(&self.constructor, reference("x")),
                "takes a named list of columns",
            )],
            OneArgument::Matrix => vec![Suggestion::call(
                convert(call("as.data.frame", &[("x", reference("x"))])),
                "converts a matrix",
            )],
            OneArgument::Column => Vec::new(),
        }
    }
    fn function(&self) -> Option<String> {
        Some(self.constructor.clone())
    }
}

/// A name that is not a column of a table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnknownColumn {
    /// The name.
    pub name: String,
    /// The table's columns.
    pub columns: Vec<String>,
    /// The name, as the host describes it.
    pub received: Received,
}

/// The most columns that the line Expected lists.
const LISTED_COLUMNS: usize = 8;

impl Refusal for UnknownColumn {
    fn code(&self) -> String {
        "unknown_column".to_string()
    }
    fn kind(&self) -> PairKind {
        PairKind::Value
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        format!("{} is not a column of the table.", s.name(&self.name))
    }
    fn expected(&self, s: &dyn Syntax) -> String {
        let n = self.columns.len();
        match n {
            0 => "a column; the table has none".to_string(),
            1 => format!("the column {}", s.name(&self.columns[0])),
            _ if n <= LISTED_COLUMNS => {
                let names: Vec<String> = self.columns.iter().map(|c| s.name(c)).collect();
                format!("one of the columns {}", or_list(&names))
            }
            _ => format!(
                "one of the {} columns of the table",
                crate::message::grouped(n as u64)
            ),
        }
    }
    fn received(&self) -> Received {
        self.received.clone()
    }
    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        crate::name::nearest(&self.name, self.columns.iter().map(String::as_str))
            .map(|near| {
                vec![Suggestion::words(format!(
                    "use the column {}, whose name is nearest",
                    s.name(near)
                ))]
            })
            .unwrap_or_default()
    }
}

/// The table functions whose changes `preview(call)` gives, by qualified name.
pub const PREVIEWED: [&str; 8] = [
    "R8::rename",
    "R8::clean_names",
    "R8::select",
    "R8::drop",
    "R8::set",
    "R8::map",
    "R8::summarize",
    "R8::filter",
];

/// An argument of `preview()` that is not a call of a table function whose
/// changes it gives ([`PREVIEWED`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PreviewCall {
    /// The argument, as the host describes it.
    pub received: Received,
}

impl Refusal for PreviewCall {
    fn code(&self) -> String {
        "preview_call".to_string()
    }
    fn kind(&self) -> PairKind {
        PairKind::Argument
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        format!(
            "{} takes a call of a table function.",
            s.call(&call("R8::preview", &[]))
        )
    }
    fn expected(&self, s: &dyn Syntax) -> String {
        let calls: Vec<String> = PREVIEWED.iter().map(|f| s.call(&call(f, &[]))).collect();
        format!("a call of {}", or_list(&calls))
    }
    fn received(&self) -> Received {
        self.received.clone()
    }
    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        vec![Suggestion::call(
            call(
                "R8::preview",
                &[(
                    "call",
                    call(
                        "R8::rename",
                        &[
                            ("x", reference("x")),
                            ("from", serde_json::Value::from("a")),
                            ("to", serde_json::Value::from("b")),
                        ],
                    ),
                )],
            ),
            format!(
                "gives what the call would change; {} gives how a call runs",
                s.call(&call("R8::explain", &[]))
            ),
        )]
    }
    fn function(&self) -> Option<String> {
        Some("R8::preview".to_string())
    }
}

/// A style of clean names that is not one of the six
/// ([`crate::name::clean::Style`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnknownStyle {
    /// The style given, where it is one string.
    pub style: Option<String>,
    /// The argument, as the host describes it.
    pub received: Received,
}

impl Refusal for UnknownStyle {
    fn code(&self) -> String {
        "clean_names_style".to_string()
    }
    fn kind(&self) -> PairKind {
        PairKind::Argument
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        format!("{} is not a style of clean names.", s.name("style"))
    }
    fn expected(&self, _s: &dyn Syntax) -> String {
        let names: Vec<String> = crate::name::clean::Style::ALL
            .iter()
            .map(|(n, _)| format!("\"{n}\""))
            .collect();
        format!("one of {}", or_list(&names))
    }
    fn received(&self) -> Received {
        self.received.clone()
    }
    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        let styles = crate::name::clean::Style::ALL.iter().map(|(n, _)| *n);
        let near = self
            .style
            .as_deref()
            .and_then(|t| crate::name::nearest(t, styles))
            .unwrap_or("snake");
        vec![Suggestion::call(
            call(
                "R8::clean_names",
                &[
                    ("x", reference("x")),
                    ("style", serde_json::Value::from(near)),
                ],
            ),
            "cleans the names in that style",
        )]
    }
    fn function(&self) -> Option<String> {
        Some("R8::clean_names".to_string())
    }
}

/// Items separated by commas, the last after `or`.
fn or_list(items: &[String]) -> String {
    match items {
        [] => String::new(),
        [a] => a.clone(),
        [a, b] => format!("{a} or {b}"),
        _ => format!(
            "{}, or {}",
            items[..items.len() - 1].join(", "),
            items[items.len() - 1]
        ),
    }
}

/// Items separated by commas, the last after `and`.
fn and_list(items: &[String]) -> String {
    match items {
        [] => String::new(),
        [a] => a.clone(),
        [a, b] => format!("{a} and {b}"),
        _ => format!(
            "{}, and {}",
            items[..items.len() - 1].join(", "),
            items[items.len() - 1]
        ),
    }
}

/// A declaration that leaves structs stale, which extend an earlier
/// declaration of the declared type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LeavesStale {
    /// The declared type, by its qualified name.
    pub qname: String,
    /// The stale structs, by their qualified names.
    pub stale: Vec<String>,
}

impl Condition for LeavesStale {
    fn code(&self) -> String {
        "declaration_leaves_stale".to_string()
    }
    fn kind(&self) -> StateKind {
        StateKind::Stale
    }
    fn severity(&self) -> Severity {
        Severity::Warning
    }
    fn headline(&self, _s: &dyn Syntax) -> String {
        let stale: Vec<String> = self.stale.iter().map(|n| format!("`{n}`")).collect();
        format!(
            "The declaration of `{}` leaves {} stale: {} an earlier declaration.",
            self.qname,
            and_list(&stale),
            if self.stale.len() == 1 {
                "it extends"
            } else {
                "each extends"
            }
        )
    }
    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        let stale: Vec<String> = self.stale.iter().map(|n| format!("`{n}`")).collect();
        vec![Suggestion::words(format!(
            "declare {} again, parent before child",
            and_list(&stale)
        ))]
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::Diagnostic;
    use crate::problem::Neutral;

    #[test]
    fn a_value_for_a_type_reads_as_a_record() {
        let f = ValueForType {
            argument: "type".into(),
            takes: TypeTakes::StructType,
            received: Received {
                class: Some("demo::Point".into()),
                ..Received::of(Object::Value)
            },
        };
        assert_eq!(
            Diagnostic::refusal(&f, &Neutral).render(&Neutral),
            "`type` is a value, not a struct type. [struct_type_is_value]\n  \
             Expected:   an R8 struct type object\n  \
             Received:   a value of `demo::Point`\n  \
             Suggestion: schema(type) gives the type of a value"
        );
    }

    #[test]
    fn a_table_for_a_column_suggests_its_conversion() {
        let f = RavenInput {
            constructor: "R8::Raven".into(),
            argument: OneArgument::Table,
            received: Received {
                class: Some("data.frame".into()),
                rows: Some(150),
                columns: Some(5),
                ..Received::of(Object::Table)
            },
        };
        assert_eq!(
            Diagnostic::refusal(&f, &Neutral).function.as_deref(),
            Some("R8::Raven")
        );
        assert_eq!(
            Diagnostic::refusal(&f, &Neutral).render(&Neutral),
            "One argument is a table, not a column. [raven_one_table]\n  \
             Expected:   columns by name, such as Raven(a = [1, 2])\n  \
             Received:   a `data.frame` of 150 rows and 5 columns\n  \
             Suggestion: to_raven(x) converts a data frame or a table"
        );
    }

    #[test]
    fn an_unknown_column_names_the_nearest() {
        let f = UnknownColumn {
            name: "agee".into(),
            columns: vec!["age".into(), "sex".into(), "bmi".into()],
            received: Received {
                length: Some(1),
                text: Some("agee".into()),
                ..Received::of(Object::Text)
            },
        };
        assert_eq!(
            Diagnostic::refusal(&f, &Neutral).render(&Neutral),
            "`agee` is not a column of the table. [unknown_column]\n  \
             Expected:   one of the columns `age`, `sex`, or `bmi`\n  \
             Received:   the text \"agee\"\n  \
             Suggestion: use the column `age`, whose name is nearest"
        );
    }

    #[test]
    fn a_stale_struct_is_a_warning_with_its_action() {
        let f = LeavesStale {
            qname: "demo::A".into(),
            stale: vec!["demo::B".into()],
        };
        let d = Diagnostic::condition(&f, &Neutral);
        assert_eq!(d.severity, Severity::Warning);
        assert_eq!(
            d.render(&Neutral),
            "The declaration of `demo::A` leaves `demo::B` stale: it extends an earlier declaration. [declaration_leaves_stale]\n  \
             Suggestion: declare `demo::B` again, parent before child"
        );
    }

    /// The suggested calls of the records, in the neutral syntax.
    #[test]
    fn writes_the_suggested_calls_in_the_neutral_syntax() {
        let table = |argument, constructor: &str| RavenInput {
            constructor: constructor.into(),
            argument,
            received: Received::of(Object::Table),
        };
        let calls = |f: &dyn Refusal| -> Vec<String> {
            f.suggestions(&Neutral)
                .iter()
                .map(|s| s.text(&Neutral))
                .collect()
        };
        assert_eq!(
            calls(&table(OneArgument::List, "R8::Raven")),
            ["Raven(...x) takes a named list of columns"]
        );
        assert_eq!(
            calls(&table(OneArgument::Matrix, "R8::Raven")),
            ["to_raven(as.data.frame(x)) converts a matrix"]
        );
        assert_eq!(
            calls(&table(OneArgument::Table, "demo::Vitals")),
            ["convert(x, type = Vitals) converts a data frame or a table"]
        );
    }
}
