//! The facts of the messages worded as records, each a Rust type: an argument
//! error or a value error implements [`Refusal`], and an error of state or a
//! warning implements [`Condition`].
//!
//! The refusal of an argument of the wrong kind of object has one code for each
//! kind that the function takes ([`Takes`]): `not_<takes>`, such as
//! `not_struct_value` ([`WrongKind`]).

use super::call::{CallExpr, call, expression, hole, reference, splice, type_object};
use super::{Condition, Object, PairKind, Received, Refusal, Severity, StateKind, Suggestion};
use crate::ir::{Logic, Operator};
use crate::problem::{Segment, Syntax, and_list, or_list};

/// What a function takes as an argument, in a refusal of an argument of the
/// wrong kind: a kind of object that no field type states.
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
    /// A value of an R8 enum.
    EnumValue,
    /// An R8 value.
    Value,
    /// A typed function.
    TypedFunction,
    /// A list of typed functions.
    TypedFunctions,
    /// A function written in the host's language, such as an R closure
    /// (`not_host_function`).
    HostFunction,
    /// A function.
    Function,
    /// A trait object.
    Trait,
    /// A generic or a trait object.
    GenericOrTrait,
    /// A list of fields, each member named once.
    NamedFields,
    /// A named list of the values of context fields.
    Context,
    /// A table.
    Table,
    /// A raven, a value of `R8::Raven`.
    Raven,
    /// A value of `dyn(R8::Tabular)`.
    Tabular,
    /// A table type.
    TableType,
    /// A list of rules.
    Rules,
    /// A value whose structure `r8inspect()` shows.
    Inspect,
    /// A rule.
    Rule,
    /// The values of `r8set()`: a list of vectors and calc() values.
    Values,
    /// A named list of column types by column.
    ColumnTypes,
    /// What has a schema.
    Schema,
    /// What has a JSON form.
    Json,
    /// What has a JSON Schema.
    JsonSchema,
    /// What declares or satisfies rules.
    RulesHolder,
    /// The type of a method of a generic.
    MethodType,
    /// The struct whose fields are the columns of a table or a matrix type.
    StructColumns,
    /// The hooks of the progress of a long call.
    ProgressHook,
    /// A theme of text.
    Theme,
    /// A list of calc() values.
    Calcs,
    /// A calc() value.
    Calc,
    /// The facts of columns, by column.
    ColumnFacts,
    /// Whether columns have a mark, by column.
    ColumnMarks,
    /// A named list of the constant arguments of a map's calls.
    Args,
    /// A plain list of new values of fields.
    PlainList,
    /// A value of `R8::limits()`.
    Limits,
    /// A named list by the names of columns.
    ByColumn,
    /// Values named by their texts.
    Recodes,
    /// A named list of field types by column.
    Types,
    /// An index of rows: positions, a logical vector, or one rule.
    RowIndex,
    /// An index of columns: names, positions, or a logical vector.
    ColumnIndex,
    /// An item of a list that selects columns: a name, or an `each()`.
    SelectItem,
    /// A field type: a `type_*()` call or an R8 type object.
    FieldType,
    /// A column type: an atomic type or a factor type, with `na = TRUE` or
    /// without it.
    ColumnType,
    /// A character type, `type_character()`.
    CharacterType,
    /// The condition of an R8 error or warning.
    Condition,
    /// Date-times of R, a `POSIXct`.
    Posixct,
    /// Civil date-times, an `r8_civil_datetime`.
    CivilDatetime,
    /// What gives civil date-times: their texts, a `POSIXct`, or an
    /// `r8_civil_datetime`.
    CivilSource,
}

/// The call that converts `x`, a named list of columns or a data frame, to a
/// raven:
/// `r8to_raven(x)` in R, which converts a list by R8's impl of `From` of a
/// list for `R8::Raven`.
pub fn list_to_raven(x: CallExpr) -> CallExpr {
    call("R8::to_raven", &[("x", x)])
}

/// The qualified name of the raven's type.
pub(crate) const RAVEN: &str = "R8::Raven";

/// `type -> words`: a value of the type `q` as a sentence names it: `a raven`,
/// and `` a `demo::V` `` for a type of another name.
pub(crate) fn type_words(q: &str) -> String {
    if q == RAVEN {
        "a raven".to_string()
    } else {
        format!("a `{q}`")
    }
}

/// `type -> words`: a value of the type `q` where a sentence sets it beside
/// values of other types: `a raven`, and `` a value of `demo::V` `` for a type
/// of another name.
pub(crate) fn value_words(q: &str) -> String {
    if q == RAVEN {
        type_words(q)
    } else {
        format!("a value of `{q}`")
    }
}

/// `kind -> words`: a class or a base kind of the host as a sentence names an
/// object of it: `a double vector` for `vector of double`, `a typed function`
/// for the class `r8_function`, and `` an object of class `factor` `` for a
/// class without a word of its own.
pub(crate) fn class_words(kind: &str) -> String {
    let word = match kind {
        "r8_function" => "a typed function",
        "r8_calc" => "a calc()",
        "r8_each" => "an each()",
        "data.frame" => "a data frame",
        "list" => "a list",
        "function" => "a function",
        "matrix" => "a matrix",
        "vector" => "a vector",
        "NULL" => "NULL",
        _ => {
            return match kind.split_once(" of ") {
                Some((shape, element)) => format!(
                    "{} {element} {shape}",
                    super::conversions::indefinite_article(element)
                ),
                None if kind.contains("::") => type_words(kind),
                None => format!("an object of class `{kind}`"),
            };
        }
    };
    word.to_string()
}

/// The plain phrase of an R8 value of a type that implements R8's trait `tr`,
/// which a record writes before the trait: `an R8 table` for `R8::Table`;
/// `None` for another trait, whose record names the trait alone.
pub fn trait_phrase(tr: &str) -> Option<&'static str> {
    match tr {
        "R8::Table" => Some("an R8 table"),
        _ => None,
    }
}

/// The Expected of a value that the validator refuses under `type_dyn(tr)`.
/// The validator admits R8 values alone, as a field, a result, and a document
/// do: the plain phrase of the trait, where R8 has one, `an R8 table`; the
/// trait alone otherwise, `a value of an R8 type that
/// implements `R8::Tabular``. A parameter that also takes a host's object
/// through an impl for its class words its refusal by what it takes
/// ([`Takes::phrase`]), `a data frame or an R8 table` for `R8::Tabular` in R.
pub fn implementor_expected(tr: &str) -> String {
    trait_phrase(tr).map_or_else(
        || format!("a value of an R8 type that implements `{tr}`"),
        str::to_string,
    )
}

impl Takes {
    /// Every kind of argument, in the order of this enum.
    pub const ALL: [Takes; 51] = [
        Takes::Type,
        Takes::StructType,
        Takes::StructTypeOrValue,
        Takes::StructValue,
        Takes::EnumValue,
        Takes::Value,
        Takes::TypedFunction,
        Takes::TypedFunctions,
        Takes::HostFunction,
        Takes::Function,
        Takes::Trait,
        Takes::GenericOrTrait,
        Takes::NamedFields,
        Takes::Context,
        Takes::Table,
        Takes::Raven,
        Takes::Tabular,
        Takes::TableType,
        Takes::Rules,
        Takes::Inspect,
        Takes::Rule,
        Takes::Values,
        Takes::ColumnTypes,
        Takes::Schema,
        Takes::Json,
        Takes::JsonSchema,
        Takes::RulesHolder,
        Takes::MethodType,
        Takes::StructColumns,
        Takes::ProgressHook,
        Takes::Theme,
        Takes::Calcs,
        Takes::Calc,
        Takes::ColumnFacts,
        Takes::ColumnMarks,
        Takes::Args,
        Takes::PlainList,
        Takes::Limits,
        Takes::ByColumn,
        Takes::Recodes,
        Takes::Types,
        Takes::RowIndex,
        Takes::ColumnIndex,
        Takes::SelectItem,
        Takes::FieldType,
        Takes::ColumnType,
        Takes::CharacterType,
        Takes::Condition,
        Takes::Posixct,
        Takes::CivilDatetime,
        Takes::CivilSource,
    ];

    /// The kind of argument that a host's key names, its name
    /// ([`Takes::name`]), such as `"struct_type"`.
    pub fn from_key(key: &str) -> Option<Takes> {
        Takes::ALL.into_iter().find(|t| t.name() == key)
    }

    /// The name of the kind of argument, which its code holds.
    pub fn name(self) -> &'static str {
        match self {
            Takes::Type => "type",
            Takes::StructType => "struct_type",
            Takes::StructTypeOrValue => "struct_type_or_value",
            Takes::StructValue => "struct_value",
            Takes::EnumValue => "enum_value",
            Takes::Value => "value",
            Takes::TypedFunction => "typed_function",
            Takes::TypedFunctions => "typed_functions",
            Takes::HostFunction => "host_function",
            Takes::Function => "function",
            Takes::Trait => "trait",
            Takes::GenericOrTrait => "generic_or_trait",
            Takes::NamedFields => "named_fields",
            Takes::Context => "context",
            Takes::Table => "r8_table",
            Takes::Raven => "raven",
            Takes::Tabular => "tabular",
            Takes::TableType => "table_type",
            Takes::Rules => "rules",
            Takes::Inspect => "inspect",
            Takes::Rule => "rule",
            Takes::Values => "values",
            Takes::ColumnTypes => "column_types",
            Takes::Schema => "schema",
            Takes::Json => "json",
            Takes::JsonSchema => "json_schema",
            Takes::RulesHolder => "rules_holder",
            Takes::MethodType => "method_type",
            Takes::StructColumns => "struct_columns",
            Takes::ProgressHook => "progress_hook",
            Takes::Theme => "theme",
            Takes::Calcs => "calcs",
            Takes::Calc => "calc",
            Takes::ColumnFacts => "column_facts",
            Takes::ColumnMarks => "column_marks",
            Takes::Args => "args",
            Takes::PlainList => "plain_list",
            Takes::Limits => "limits",
            Takes::ByColumn => "by_column",
            Takes::RowIndex => "row_index",
            Takes::ColumnIndex => "column_index",
            Takes::SelectItem => "select_item",
            Takes::Recodes => "recodes",
            Takes::Types => "types",
            Takes::FieldType => "field_type",
            Takes::ColumnType => "column_type",
            Takes::CharacterType => "character_type",
            Takes::Condition => "r8_condition",
            Takes::Posixct => "posixct",
            Takes::CivilDatetime => "civil_datetime",
            Takes::CivilSource => "civil_source",
        }
    }

    /// The code of the refusal of an argument where a function takes this
    /// kind: `not_<name>`, such as `not_struct_value`.
    pub fn code(self) -> String {
        format!("not_{}", self.name())
    }

    /// The kind of argument whose refusal has the code `code`
    /// ([`Takes::code`]), or `None` for a code outside the family.
    pub fn from_code(code: &str) -> Option<Takes> {
        code.strip_prefix("not_").and_then(Takes::from_key)
    }

    /// The kind of a refusal of the argument, the one place that decides it,
    /// which [`WrongKind::record`] and [`Refusal::kind`] read: an argument
    /// error, an argument of the wrong kind (a type error), or an argument of
    /// a declaration, of a dispatched call, or of text output. Each refusal
    /// of the family is an argument error as well, whose class follows the
    /// class of its kind (`super::condition_classes()`).
    pub fn kind(self) -> super::Kind {
        use super::Kind;
        match self {
            Takes::HostFunction | Takes::Function | Takes::Trait | Takes::StructColumns => {
                Kind::Declaration
            }
            Takes::MethodType => Kind::Dispatch,
            Takes::Inspect => Kind::Text,
            Takes::Tabular
            | Takes::TableType
            | Takes::Rules
            | Takes::Rule
            | Takes::Values
            | Takes::ColumnTypes
            | Takes::ProgressHook
            | Takes::Theme
            | Takes::Calcs
            | Takes::Calc
            | Takes::ColumnFacts
            | Takes::ColumnMarks
            | Takes::Args
            | Takes::Limits
            | Takes::ByColumn
            | Takes::RowIndex
            | Takes::ColumnIndex
            | Takes::SelectItem
            | Takes::Recodes
            | Takes::Types
            | Takes::Posixct
            | Takes::CivilDatetime
            | Takes::CivilSource
            | Takes::PlainList => Kind::Argument,
            _ => Kind::Type,
        }
    }

    /// What the function takes, as the line Expected states it, a function
    /// of the host in the words of the host `s` ([`Syntax::host`]): `a
    /// function written in R, such as function(x = arg(type_double())) x` in
    /// R.
    pub fn phrase(self, s: &dyn Syntax) -> String {
        if let Takes::HostFunction = self {
            let noun = self.noun(s);
            return match s.function_example() {
                Some(example) => format!("{noun}, such as {example}"),
                None => noun,
            };
        }
        if let Takes::SelectItem = self {
            let doubles = [
                Logic::String("base_type".into()),
                Logic::Array([Logic::String("double".into())].into()),
            ];
            let each = expression(&crate::ir::build::call(Operator::Each, doubles.into()));
            return format!(
                "the name of one column, or an each(), such as {}",
                s.call(&each)
            );
        }
        if let Takes::FieldType = self {
            return format!(
                "a field type: a type_*() call, such as {}, or an R8 type object",
                s.function("R8::double")
            );
        }
        if let Takes::CharacterType = self {
            let pattern = CallExpr::from("^[a-z]+$");
            return format!(
                "a character type, {}, such as {}",
                s.function("R8::character"),
                s.call(&call("R8::character", &[("pattern", pattern)]))
            );
        }
        if let Takes::ColumnType = self
            && !s.has("R8::double(na)")
        {
            let levels = CallExpr::from(vec!["lo".to_string(), "hi".to_string()]);
            return format!(
                "a column type: an atomic type or a factor type, such as {} or {}",
                s.function("R8::double"),
                s.call(&call("R8::factor", &[("levels", levels)]))
            );
        }
        // A host without type objects of its own declares a type by a class.
        if !s.has("R8::schema") && matches!(self, Takes::Type | Takes::Json) {
            let class = "a class of `r8.Struct`, `r8.Enum`, or `r8.Table`".to_string();
            return match self {
                Takes::Json => format!("a value, a table, or {class}"),
                _ => class,
            };
        }
        match self {
            Takes::Type | Takes::MethodType => "an R8 type object",
            Takes::StructType | Takes::StructColumns => "an R8 struct type object",
            Takes::StructTypeOrValue => "an R8 struct type object or a value of one",
            Takes::StructValue => "a value of an R8 struct",
            Takes::EnumValue => "a value of an R8 enum",
            Takes::Value => "an R8 value",
            Takes::TypedFunction => "a typed function of new_function()",
            Takes::TypedFunctions => "a list of typed functions of new_function()",
            Takes::HostFunction
            | Takes::SelectItem
            | Takes::FieldType
            | Takes::CharacterType => unreachable!("worded above"),
            Takes::Function => "a function",
            Takes::Trait => "a trait object of new_trait()",
            Takes::GenericOrTrait => "a generic of generic() or a trait object",
            Takes::NamedFields => "a list of fields, each named once",
            Takes::Context => "a named list of the values of context fields",
            Takes::Table => "an R8 table",
            Takes::Raven => "a raven, such as r8to_raven(data)",
            Takes::Tabular => "a data frame or an R8 table",
            Takes::TableType => "a table type, an R8 table type object or type_table()",
            Takes::Rules => "a list of rules, such as list(rule(age >= 0))",
            Takes::Inspect => "an R8 value, a list, a data frame, or an atomic vector",
            Takes::Rule => "a rule, such as rule(age >= 18)",
            Takes::Values => {
                "a list of vectors, each named by its column, and calc() values, such as list(flag = flags, bmi = calc(weight / height^2))"
            }
            Takes::ColumnTypes => {
                "a named list of column types by column, such as list(ratio = type_double(na = TRUE))"
            }
            Takes::Schema => "an R8 type, a typed function of new_function(), or an R8 value",
            Takes::Json => {
                "an R8 value, an R8 type, a field type, or a typed function of new_function()"
            }
            Takes::JsonSchema => "an R8 type or a typed function of new_function()",
            Takes::RulesHolder => {
                "an R8 value, a struct type, a table type, a variant of an enum, such as Kernel@Rbf, a typed function of new_function(), or a generic of generic()"
            }
            Takes::ProgressHook => {
                "NULL or a list of the functions `begin`, `update`, and `end`, and optionally `message` and `stages`"
            }
            Takes::Theme => "a theme of r8theme()",
            Takes::Calcs => "a list of calc() values, such as calcs(n = n(), mean(sbp))",
            Takes::Calc => "a calc() value, such as calc(mean(sbp))",
            Takes::ColumnFacts => {
                "a character vector named by columns, such as c(age = \"years\"), with NA to remove a fact"
            }
            Takes::ColumnMarks => {
                "a logical vector named by columns, such as c(name = TRUE), with FALSE to remove the mark"
            }
            Takes::Args => {
                "a named list of the constant arguments of every call, such as args = list(trim = 0.2)"
            }
            Takes::PlainList => "a plain list of one new value per field, such as list(v, w)",
            Takes::Limits => {
                "the result of limits(), such as limits(below = 0.5), which reads \"<0.3\" as 0.15"
            },
            Takes::ByColumn => "a list named by the names of columns, each name once",
            Takes::RowIndex => {
                "positions of rows, a logical vector of one value for each row, or one rule()"
            }
            Takes::ColumnIndex => {
                "names of columns, their positions, or a logical vector of one value for each column"
            }
            Takes::Recodes => {
                "a named vector that gives each text its value, such as c(\"<0.1\" = 0.1)"
            },
            Takes::Types => {
                "a named list of field types by column, such as r8infer() gives in `$types`"
            }
            Takes::ColumnType => {
                "a column type: an atomic type or a factor type, such as type_r_double() or type_factor(c(\"lo\", \"hi\"))"
            }
            Takes::Condition => {
                "the condition of an R8 error or warning, such as tryCatch(f(), error = identity) gives"
            }
            Takes::Posixct => {
                "a POSIXct, date-times of R, such as as.POSIXct(\"2026-01-31 10:00\", tz = \"UTC\")"
            }
            Takes::CivilDatetime => {
                "an r8_civil_datetime, civil date-times, such as r8as_civil(\"2026-01-31 10:00\")"
            }
            Takes::CivilSource => {
                "the texts of civil date-times, such as \"2026-01-31 10:00\", a POSIXct, or an r8_civil_datetime"
            }
        }
        .to_string()
    }

    /// The kind as the headline names it, after `not`: `a struct type`; a
    /// function of the host in the words of the host `s`, `a function
    /// written in R` in R.
    pub fn noun(self, s: &dyn Syntax) -> String {
        if let Takes::HostFunction = self {
            return format!("a function written in {}", s.host());
        }
        if matches!(self, Takes::Json) && !s.has("R8::schema") {
            return "a value or a class of r8".to_string();
        }
        match self {
            Takes::Type | Takes::MethodType => "a type",
            Takes::StructType | Takes::StructColumns => "a struct type",
            Takes::StructTypeOrValue => "a struct type or a struct value",
            Takes::StructValue => "a struct value",
            Takes::EnumValue => "an enum value",
            Takes::Value => "an R8 value",
            Takes::TypedFunction => "a typed function",
            Takes::TypedFunctions => "a list of typed functions",
            Takes::HostFunction => unreachable!("worded above"),
            Takes::Function => "a function",
            Takes::Trait => "a trait",
            Takes::GenericOrTrait => "a generic or a trait",
            Takes::NamedFields => "a list of fields, each named once",
            Takes::Context => "a named list of context fields",
            Takes::Table => "an R8 table",
            Takes::Raven => "a raven",
            Takes::Tabular => "a data frame or an R8 table",
            Takes::TableType => "a table type",
            Takes::Rules => "a list of rules",
            Takes::Inspect => "a value to inspect",
            Takes::Rule => "a rule",
            Takes::Values => "a list of vectors and calc() values",
            Takes::ColumnTypes => "a named list of column types",
            Takes::Schema => "a value with a schema",
            Takes::Json => "a value with a JSON form",
            Takes::JsonSchema => "a type with a JSON Schema",
            Takes::RulesHolder => {
                "an R8 value, type, function, or generic, whose rules r8rules() lists"
            }
            Takes::ProgressHook => "a progress hook",
            Takes::Theme => "a theme",
            Takes::Calcs => "a list of calc() values",
            Takes::Calc => "a calc() value",
            Takes::ColumnFacts => "a named character vector",
            Takes::ColumnMarks => "a named logical vector",
            Takes::Args => "a named list of arguments",
            Takes::PlainList => "a plain list",
            Takes::Limits => "the result of limits()",
            Takes::ByColumn => "a list by column",
            Takes::RowIndex => "an index of rows",
            Takes::ColumnIndex => "an index of columns",
            Takes::SelectItem => "the name of one column or an each()",
            Takes::Recodes => "a named vector",
            Takes::Types => "a named list of types",
            Takes::FieldType => "a field type",
            Takes::ColumnType => "a column type",
            Takes::CharacterType => "a character type",
            Takes::Condition => "an R8 condition",
            Takes::Posixct => "a POSIXct",
            Takes::CivilDatetime => "an r8_civil_datetime",
            Takes::CivilSource => "text, a POSIXct, or an r8_civil_datetime",
        }
        .to_string()
    }
}

/// The entry of the column `column` of the argument `argument`, a list by
/// column, as the host writes it in code: `` types$`body mass` `` in R, and
/// `/types/body mass` in the host-neutral syntax. [`WrongKind::argument`]
/// takes it.
pub fn entry_of(argument: &str, column: &str, s: &dyn Syntax) -> String {
    let path = [
        Segment::Field(argument.to_string()),
        Segment::Field(column.to_string()),
    ];
    let code = s.path(&path);
    let code = code.strip_prefix('`').and_then(|c| c.strip_suffix('`'));
    code.map_or_else(|| s.path(&path), str::to_string)
}

/// An argument of the wrong kind of object: `` `x` must be a struct value, not
/// a list. [not_struct_value] ``.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WrongKind {
    /// The argument.
    pub argument: String,
    /// What the function takes.
    pub takes: Takes,
    /// The argument, as the host describes it.
    pub received: Received,
}

impl WrongKind {
    /// The record, of the kind of what the function takes ([`Takes::kind`]).
    pub fn record(&self, s: &dyn Syntax) -> super::Diagnostic {
        super::Diagnostic::refusal_of(self, self.takes.kind(), s)
    }

    /// Whether the argument names a part of one, such as `types$ratio`: an
    /// expression of the host, written as the host gave it.
    fn of_part(&self) -> bool {
        self.argument.contains(['$', '[', '/'])
    }

    /// The kind that the text states: a column type for one element of a list
    /// of column types, whose code is the list's, and the kind itself
    /// otherwise.
    fn stated(&self) -> Takes {
        match self.takes {
            Takes::ColumnTypes if self.of_part() => Takes::ColumnType,
            t => t,
        }
    }
}

impl Refusal for WrongKind {
    fn code(&self) -> String {
        self.takes.code()
    }
    fn kind(&self) -> PairKind {
        match self.takes.kind() {
            super::Kind::Argument => PairKind::Argument,
            _ => PairKind::Type,
        }
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        let noun = self.received.object.noun();
        let takes = self.stated().noun(s);
        let what = match self.received.object {
            // "A table" names a data frame and an R8 table alike: the class
            // and the size tell them apart.
            Object::Other | Object::Null | Object::Table | Object::Expression => {
                self.received.words(s)
            }
            Object::FieldType if self.received.text.is_some() => self.received.words(s),
            _ if noun == takes => self.received.words(s),
            // A list, where the function takes a list of another form.
            Object::List if takes.contains("list") => self.received.words(s),
            // A value and a type by the name of the type: "a struct type, not
            // a type" would not tell a wrong type from a right one.
            Object::Value | Object::Type if self.received.class.is_some() => self.received.words(s),
            _ => noun.to_string(),
        };
        let argument = if self.of_part() {
            format!("`{}`", self.argument)
        } else {
            s.name(&self.argument)
        };
        format!("{argument} must be {takes}, not {what}.")
    }
    fn expected(&self, s: &dyn Syntax) -> String {
        self.stated().phrase(s)
    }
    fn received(&self, _s: &dyn Syntax) -> Received {
        self.received.clone()
    }
    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        use Takes as T;
        let has_raven = s.has("R8::to_raven");
        let x = || reference(&self.argument);
        let object = self.received.object;
        let class = self.received.class.as_deref().unwrap_or_default();
        let short = super::call::short_name(class);
        let table = object == Object::Table;
        let list = object == Object::List;
        let function = object == Object::Function;
        let of_list = || list_to_raven(x());
        let typed = || Suggestion::call(call("R8::new_function", &[]), "declares a typed function");
        let one = |c: CallExpr, gloss: &str| vec![Suggestion::call(c, gloss)];
        match self.takes {
            T::Raven if table || (object == Object::Value && self.received.rows.is_some()) => one(
                call("R8::to_raven", &[("x", x())]),
                "gives a raven of the table's columns",
            ),
            T::Type if object == Object::Value && !s.has("R8::schema") => {
                vec![Suggestion::words(format!("give its class, `{short}`"))]
            }
            T::Type | T::StructType | T::StructTypeOrValue | T::MethodType | T::StructColumns
                if object == Object::Value =>
            {
                one(
                    call("R8::schema", &[("x", x())]),
                    "gives the type of a value",
                )
            }
            T::Value | T::StructValue | T::EnumValue if object == Object::Type => {
                vec![Suggestion::words(format!(
                    "construct a value with its type object, such as `{short}(...)`"
                ))]
            }
            // A host that converts no other object makes a value by its class.
            T::Value if !has_raven => vec![Suggestion::words(
                "declare a table type or a struct for the data, call it with the data, and give the result",
            )],
            T::Value | T::Table | T::RulesHolder if table => one(
                call("R8::to_raven", &[("x", x())]),
                "makes a raven, an R8 table, of a data frame",
            ),
            T::Value | T::Table | T::Tabular if list => one(
                of_list(),
                "makes a raven, an R8 table, of a named list of columns",
            ),
            T::Tabular if object == Object::Matrix => one(
                call("as.data.frame", &[("x", x())]),
                "gives a data frame of a matrix",
            ),
            // A data.table changes its columns in place; a raven of it holds
            // copies, which a later change of the data.table leaves as they are.
            T::Values if class == "data.table" => one(
                call("as.list", &[("x", call("R8::to_raven", &[("x", x())]))]),
                "gives the named list of copies of its columns",
            ),
            T::Values if table || self.received.rows.is_some() => one(
                call("as.list", &[("x", x())]),
                "gives the named list of its columns",
            ),
            // R's class of a rule.
            T::Rules if class == "r8_rule" => {
                one(CallExpr::Vector(vec![x()]), "gives a list of one rule")
            }
            // R's class of a rule.
            T::TableType if list || class == "r8_rule" => {
                vec![Suggestion::words("give rules as `rules`, a list of rules")]
            }
            T::TypedFunction
            | T::TypedFunctions
            | T::Schema
            | T::Json
            | T::JsonSchema
            | T::RulesHolder
                if function =>
            {
                vec![typed()]
            }
            T::TypedFunctions if object == Object::TypedFunction => one(
                CallExpr::Vector(vec![x()]),
                "gives a list of the typed function",
            ),
            T::Schema if table => one(
                call("R8::schema", &[("x", call("R8::to_raven", &[("x", x())]))]),
                "gives the schema of its columns",
            ),
            T::Schema if list => one(
                call("R8::schema", &[("x", of_list())]),
                "gives the schema of its columns",
            ),
            T::Json if table => one(
                call("R8::to_json", &[("x", call("R8::to_raven", &[("x", x())]))]),
                "writes it as a table",
            ),
            T::Json if list => one(
                call("R8::to_json", &[("x", of_list())]),
                "writes it as a table",
            ),
            T::JsonSchema if table || object == Object::Value => one(
                call(
                    "R8::new_table_type",
                    &[
                        ("name", hole("the type's name")),
                        ("columns", call("R8::schema", &[("x", x())])),
                    ],
                ),
                "declares the type of a table first",
            ),
            // An instant and a civil date-time convert only in a zone.
            T::Posixct if class == "r8_civil_datetime" => one(
                call(
                    "R8::as_instant",
                    &[("x", x()), ("zone", hole("a zone, such as \"UTC\""))],
                ),
                "gives the instants at which a zone's clocks read the civil date-times",
            ),
            T::CivilDatetime if class == "POSIXct" => one(
                call(
                    "R8::as_civil",
                    &[("x", x()), ("zone", hole("a zone, such as \"UTC\""))],
                ),
                "gives the civil date-times that a zone's clocks read at the instants",
            ),
            T::CivilDatetime if object == Object::Text => one(
                call("R8::as_civil", &[("x", x())]),
                "reads the texts as civil date-times",
            ),
            T::JsonSchema if object == Object::FieldType => one(
                call(
                    "R8::new_table_type",
                    &[("name", hole("the type's name")), ("columns", x())],
                ),
                "declares a type of it first",
            ),
            // An option of the session, which a call reads where its argument
            // is NULL: its setter, as every refusal of an option gives.
            T::Theme if self.argument.starts_with("r8.") => one(
                call("options", &[(self.argument.as_str(), CallExpr::Nothing)]),
                "uses R8's theme",
            ),
            T::ProgressHook if self.argument.starts_with("r8.") => one(
                call("options", &[(self.argument.as_str(), CallExpr::Nothing)]),
                "removes the hook",
            ),
            _ => Vec::new(),
        }
    }
    fn argument(&self) -> Option<&str> {
        Some(&self.argument)
    }
}

/// The refusal of a table type given as `columns` of `type_table()`, which
/// takes a named list of column types (`table_of_table_type`), so that the
/// argument has one declared type: the table type is itself the type of a
/// table, and `new_table_type(like = )` declares a named table type that takes
/// its columns first.
///
/// ```text
/// `columns` of `type_table()` is a named list of column types; `demo::Labs` is a table type. [table_of_table_type]
///     Expected: a named list of column types, such as list(age = type_double())
///     Received: the R8 type `demo::Labs`
///   Suggestion: Labs is the table type itself;
///               new_table_type(name = , like = Labs) declares a named table type of its columns
/// ```
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TableOfTableType {
    /// The qualified name of a declared table type; `None` for a table type
    /// of `type_table()`.
    pub type_name: Option<String>,
    /// The expression of the argument as the call gave it, where it is a name,
    /// such as `labs`, which the suggestions write for a table type of
    /// `type_table()`.
    pub given: Option<String>,
    /// The argument, as the host describes it.
    pub received: Received,
}

impl TableOfTableType {
    /// The record, of the kind `declaration`, as `table_of_struct` is.
    pub fn record(&self, s: &dyn Syntax) -> super::Diagnostic {
        super::Diagnostic::refusal_of(self, super::Kind::Declaration, s)
    }
}

impl Refusal for TableOfTableType {
    fn code(&self) -> String {
        "table_of_table_type".to_string()
    }
    fn kind(&self) -> PairKind {
        PairKind::Type
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        let subject = match &self.type_name {
            Some(q) => format!("`{q}`"),
            None => "the field type".to_string(),
        };
        format!(
            "{} of `{}` is a named list of column types; {subject} is a table type.",
            s.name("columns"),
            s.call(&call("R8::table", &[]))
        )
    }
    fn expected(&self, s: &dyn Syntax) -> String {
        format!(
            "a named list of column types, such as {}",
            s.call(&call("list", &[("age", call("R8::double", &[]))]))
        )
    }
    fn received(&self, _s: &dyn Syntax) -> Received {
        self.received.clone()
    }
    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        // The table type as a suggestion writes it: the type object of a
        // declared type, or the name that the call gave.
        let table_type = match (&self.type_name, &self.given) {
            (Some(q), _) => Some(type_object(q)),
            (None, Some(g)) => Some(reference(g)),
            (None, None) => None,
        };
        match table_type {
            Some(t) => vec![
                Suggestion::call(t.clone(), "is the table type itself"),
                Suggestion::call(
                    call("R8::new_table_type", &[("name", hole("name")), ("like", t)]),
                    "declares a named table type of its columns",
                ),
            ],
            None => vec![Suggestion::words(format!(
                "give the table type itself in place of `{}`",
                s.call(&call("R8::table", &[("columns", hole("columns"))]))
            ))],
        }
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
            s.call(&call(
                &self.constructor,
                &[("a", CallExpr::from(vec![1, 2]))]
            ))
        )
    }
    fn received(&self, _s: &dyn Syntax) -> Received {
        self.received.clone()
    }
    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        let convert = |x: CallExpr| {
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
            OneArgument::List if self.raven() => vec![Suggestion::call(
                list_to_raven(reference("x")),
                "converts a named list of columns",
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

/// What a list given as the columns of a table holds other than columns each
/// named once ([`crate::table::list::shape()`]).
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum ListFault {
    /// Every element is a list: records, such as a parser of JSON gives, one
    /// list of fields for each row (`list_of_records`).
    Records,
    /// The elements at the positions `at`, counted from 0, have no name: the
    /// list has no names, or an empty or missing name at each
    /// (`list_without_names`).
    Unnamed {
        /// The positions of the elements without a name, counted from 0.
        at: Vec<usize>,
        /// The number of elements of the list.
        n: usize,
    },
}

/// A list given as the columns of a raven, `r8convert(x, Raven)`, that holds no
/// columns each named once ([`ListFault`]). A list of vectors of several
/// lengths, or with a name repeated, is refused by the check of the columns:
/// `column_length` and `duplicate_column`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ListColumns {
    /// The argument, such as `x`.
    pub argument: String,
    /// What the list holds.
    pub fault: ListFault,
    /// The list, as the host describes it.
    pub received: Received,
}

impl Refusal for ListColumns {
    fn code(&self) -> String {
        match self.fault {
            ListFault::Records => "list_of_records",
            ListFault::Unnamed { .. } => "list_without_names",
        }
        .to_string()
    }
    fn kind(&self) -> PairKind {
        PairKind::Argument
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        let argument = s.name(&self.argument);
        match &self.fault {
            ListFault::Records => {
                format!("{argument} is a list of records, not a list of columns.")
            }
            ListFault::Unnamed { at, n } if at.len() == *n => {
                format!("The elements of {argument} have no names.")
            }
            ListFault::Unnamed { at, .. } => {
                const SHOWN: usize = 5;
                let base = s.base() as usize;
                let mut items: Vec<String> = at
                    .iter()
                    .take(SHOWN)
                    .map(|i| (i + base).to_string())
                    .collect();
                if at.len() > SHOWN {
                    items.push(format!("{} more", at.len() - SHOWN));
                }
                let (noun, verb) = if at.len() == 1 {
                    ("Element", "has")
                } else {
                    ("Elements", "have")
                };
                format!("{noun} {} of {argument} {verb} no name.", and_list(&items))
            }
        }
    }
    fn expected(&self, s: &dyn Syntax) -> String {
        format!(
            "a list of columns, each named once, such as {}",
            s.call(&CallExpr::record([
                ("a", CallExpr::from(vec![1, 2])),
                ("b", CallExpr::from(vec!["x", "y"]))
            ]))
        )
    }
    fn received(&self, _s: &dyn Syntax) -> Received {
        self.received.clone()
    }
    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        match self.fault {
            ListFault::Records => vec![Suggestion::words(
                "give one column for each field, the vector of its values in every record",
            )],
            ListFault::Unnamed { .. } => Vec::new(),
        }
    }
    fn argument(&self) -> Option<&str> {
        Some(&self.argument)
    }
}

/// An index of the fields of a value by position, where they are read and
/// replaced by name, or an index of `x[[i]]` of a table other than one name or
/// one position, where a column is read by its name or its position
/// ([`crate::index::position()`]) and replaced by name.
#[derive(Debug, Clone, PartialEq)]
pub struct NotByName {
    /// The value, as the caller's code names it, or `x`.
    pub of: String,
    /// The operator, `[[` or `[`.
    pub op: String,
    /// The rest of the call, such as ` <- value`; empty for a read.
    pub then: String,
    /// The names of the fields or the columns.
    pub fields: Vec<String>,
    /// The index where it is numeric: each element and its text.
    pub positions: Vec<(Option<f64>, String)>,
    /// Whether the value is a table.
    pub table: bool,
    /// The index, as the host describes it.
    pub received: Received,
}

impl NotByName {
    /// The part that the index names: `field` or `column`.
    fn part(&self) -> &'static str {
        if self.table { "column" } else { "field" }
    }

    /// Whether the index reads one part.
    fn one(&self) -> bool {
        self.op == "[["
    }

    /// Whether the call names one part: `x[[i]]`, or `x[i]` of one position.
    fn names_one(&self) -> bool {
        self.one() || self.positions.len() == 1
    }

    /// Whether the index reads one column of a table, which a position also
    /// reads.
    fn column_read(&self) -> bool {
        self.table && self.one() && self.then.is_empty()
    }

    /// The call by the names `names`, in the host's syntax.
    fn call(&self, names: &[String], s: &dyn Syntax) -> String {
        let quoted: Vec<String> = names
            .iter()
            .map(|n| s.lit(&crate::problem::Lit::Str(n.clone())))
            .collect();
        let quoted = quoted.join(", ");
        let index = if self.one() || names.len() == 1 {
            quoted
        } else {
            format!("c({quoted})")
        };
        let close = if self.one() { "]]" } else { "]" };
        format!("{}{}{index}{close}{}", self.of, self.op, self.then)
    }

    /// The parts that the positions name, where each is a whole number among
    /// the parts, at most five.
    fn named_parts(&self) -> Option<Vec<String>> {
        let n = self.fields.len() as f64;
        let whole = !self.positions.is_empty()
            && self.positions.len() <= 5
            && (!self.one() || self.positions.len() == 1)
            && self
                .positions
                .iter()
                .all(|(v, _)| v.is_some_and(|v| v == v.trunc() && v >= 1.0 && v <= n));
        whole.then(|| {
            self.positions
                .iter()
                .map(|(v, _)| self.fields[v.unwrap_or(1.0) as usize - 1].clone())
                .collect()
        })
    }
}

impl Refusal for NotByName {
    fn code(&self) -> String {
        "not_by_name".to_string()
    }
    fn kind(&self) -> PairKind {
        PairKind::Argument
    }
    fn headline(&self, _s: &dyn Syntax) -> String {
        let (part, one) = (self.part(), self.names_one());
        let verb = if self.then.is_empty() {
            "read"
        } else {
            "replace"
        };
        if self.column_read() {
            return "The column to read must be given by its name or its position.".to_string();
        }
        let by = match self.positions.len() {
            0 => "",
            1 => ", not by a number",
            _ => ", not by numbers",
        };
        if one {
            format!("The {part} to {verb} must be given by its name{by}.")
        } else {
            format!("The {part}s to {verb} must be given by their names{by}.")
        }
    }
    fn expected(&self, s: &dyn Syntax) -> String {
        let what = if self.column_read() {
            "the name or the position of a column".to_string()
        } else if self.one() {
            format!("the name of a {}", self.part())
        } else {
            format!("names of {}s", self.part())
        };
        let n = self.fields.len();
        if n == 0 {
            return format!("{what}; `{}` has none", self.of);
        }
        let names = crate::problem::listed_names(&self.fields, s);
        if self.column_read() {
            let last = n as u64 - 1 + s.base();
            return format!(
                "the name of a column, {}, or its position from {} to {}",
                or_list(&names),
                s.base(),
                crate::message::group_digits(last)
            );
        }
        if self.names_one() {
            return or_list(&names);
        }
        format!("{what}: {}", and_list(&names))
    }
    fn received(&self, _s: &dyn Syntax) -> Received {
        match &self.positions[..] {
            [(_, n)] if self.names_one() => Received {
                text: Some(format!("the number {n}")),
                ..Received::of(Object::Number)
            },
            _ => self.received.clone(),
        }
    }
    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        let mut out = Vec::new();
        match self.named_parts() {
            Some(names) => {
                let positions: Vec<&str> = self.positions.iter().map(|(_, t)| t.as_str()).collect();
                let which = if names.len() == 1 {
                    format!("{} {} is {}", self.part(), positions[0], s.name(&names[0]))
                } else {
                    let quoted: Vec<String> = names.iter().map(|n| s.name(n)).collect();
                    format!(
                        "{}s {} are {}",
                        self.part(),
                        positions.join(", "),
                        quoted.join(", ")
                    )
                };
                out.push(Suggestion::words(format!(
                    "write {}: {which}",
                    self.call(&names, s)
                )));
            }
            None if self.fields.is_empty() => {}
            None if self.column_read() && self.positions.len() > 1 => {
                let texts: Vec<&str> = self.positions.iter().map(|(_, t)| t.as_str()).collect();
                out.push(Suggestion::words(format!(
                    "write {}[, c({})]: `[[` reads one column, and `[` several",
                    self.of,
                    texts.join(", ")
                )));
            }
            None => {
                let shown: Vec<String> = if self.names_one() {
                    vec![self.fields[0].clone()]
                } else {
                    self.fields.iter().take(2).cloned().collect()
                };
                let what = if self.names_one() { "name" } else { "names" };
                out.push(Suggestion::words(format!(
                    "write the {what}, as in {}",
                    self.call(&shown, s)
                )));
            }
        }
        if self.then.is_empty() {
            out.push(Suggestion::words(format!(
                "list the {} names with names({})",
                self.part(),
                self.of
            )));
        }
        out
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
            _ => format!(
                "one of the columns {}",
                or_list(&crate::problem::listed_names(&self.columns, s))
            ),
        }
    }
    fn received(&self, _s: &dyn Syntax) -> Received {
        self.received.clone()
    }
    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        crate::name::nearest_column(&self.name, self.columns.iter().map(String::as_str))
            .map(|near| {
                vec![Suggestion::words(format!(
                    "use the column {}, {}",
                    s.name(near),
                    crate::name::nearest_clause(&self.name, near)
                ))]
            })
            .unwrap_or_default()
    }
}

/// The table functions whose changes `dry_run(call)` gives, by qualified name.
pub const DRY_RUN_FUNCTIONS: [&str; 13] = [
    "R8::rename",
    "R8::clean_names",
    "R8::select",
    "R8::drop",
    "R8::set",
    "R8::map",
    "R8::summarize",
    "R8::filter",
    "R8::join",
    "R8::join_asof",
    "R8::join_overlap",
    "R8::unpivot",
    "R8::pivot",
];

/// An argument of `dry_run()` that is not a call of a table function whose
/// changes it gives ([`DRY_RUN_FUNCTIONS`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DryRunCall {
    /// The argument, as the host describes it.
    pub received: Received,
}

impl Refusal for DryRunCall {
    fn code(&self) -> String {
        "dry_run_call".to_string()
    }
    fn kind(&self) -> PairKind {
        PairKind::Argument
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        format!(
            "{} takes a call of a table function.",
            s.call(&call("R8::dry_run", &[]))
        )
    }
    fn expected(&self, s: &dyn Syntax) -> String {
        let calls: Vec<String> = DRY_RUN_FUNCTIONS
            .iter()
            .map(|f| s.call(&call(f, &[])))
            .collect();
        format!("a call of {}", or_list(&calls))
    }
    fn received(&self, _s: &dyn Syntax) -> Received {
        self.received.clone()
    }
    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        vec![Suggestion::call(
            call(
                "R8::dry_run",
                &[(
                    "call",
                    call(
                        "R8::rename",
                        &[
                            ("x", reference("x")),
                            ("from", CallExpr::from("a")),
                            ("to", CallExpr::from("b")),
                        ],
                    ),
                )],
            ),
            format!(
                "gives what the call would change; {} gives the plan of how a call runs",
                s.call(&call("R8::explain", &[]))
            ),
        )]
    }
    fn function(&self) -> Option<String> {
        Some("R8::dry_run".to_string())
    }
}

/// An empty string where a function takes the path of a file or of a directory.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EmptyPath {
    /// The argument.
    pub argument: String,
    /// Whether the path is that of a directory.
    pub is_directory: bool,
    /// The argument, as the host describes it.
    pub received: Received,
}

impl Refusal for EmptyPath {
    fn code(&self) -> String {
        "path_empty".to_string()
    }
    fn kind(&self) -> PairKind {
        PairKind::Argument
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        format!("{} is an empty string, not a path.", s.name(&self.argument))
    }
    fn expected(&self, _s: &dyn Syntax) -> String {
        match self.is_directory {
            true => "the path of a directory".to_string(),
            false => "the path of a file".to_string(),
        }
    }
    fn received(&self, _s: &dyn Syntax) -> Received {
        self.received.clone()
    }
    fn argument(&self) -> Option<&str> {
        Some(&self.argument)
    }
}

/// A declaration that leaves structs stale: they extend the type that is declared
/// again, each by itself or through another of them.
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
        match stale.as_slice() {
            [one] => format!(
                "{one} is out of date, since its parent `{}` was declared again.",
                self.qname
            ),
            _ => format!(
                "{} are out of date, since `{}` was declared again.",
                and_list(&stale),
                self.qname
            ),
        }
    }
    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        vec![Suggestion::words(match self.stale.as_slice() {
            [one] => format!("declare `{one}` again"),
            _ => "declare them again, parents before children".to_string(),
        })]
    }
}

/// The suggestion for the field type `ty` given where a column type is
/// taken and refused, in the syntax `s`: for `optional()` of a factor type,
/// the factor type with `na = TRUE`, the one spelling of a factor column with
/// missing cells ([`crate::ir::is_column_type`]); `None` for another type.
pub fn column_type_suggestion(ty: &crate::ir::FieldType, s: &dyn Syntax) -> Option<Suggestion> {
    let factor = match ty {
        crate::ir::FieldType::Option { inner } if inner.is_factor() => {
            crate::ir::build::with_na((**inner).clone(), true)
        }
        _ => return None,
    };
    // The call where it holds at most `SUGGESTED` values
    // (`call::suggested()`), and the argument alone where it holds more.
    Some(
        match super::call::suggested(super::call::field_type(&factor)?) {
            Some(c) => Suggestion::call(c, "declares a factor column whose cells may be missing"),
            None => Suggestion::words(format!(
                "declare a factor column whose cells may be missing with `{}` in the factor type, without `{}`",
                super::messages::named_argument(s, "na", &super::call::logical(true)),
                s.function("R8::option")
            )),
        },
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::Diagnostic;
    use crate::problem::Neutral;

    #[test]
    fn a_table_type_given_as_columns_suggests_itself_and_like() {
        let f = TableOfTableType {
            type_name: Some("demo::Labs".into()),
            given: None,
            received: Received {
                class: Some("demo::Labs".into()),
                ..Received::of(Object::Type)
            },
        };
        let d = f.record(&Neutral);
        assert_eq!(d.code, "table_of_table_type");
        assert_eq!(d.kind, crate::diagnostic::Kind::Declaration);
        assert_eq!(
            d.headline,
            "`columns` of `table()` is a named list of column types; `demo::Labs` is a table type."
        );
        let r = crate::problem::r::RSyntax;
        assert_eq!(
            f.record(&r).render(&r),
            "`columns` of `type_table()` is a named list of column types; `demo::Labs` is a table type. [table_of_table_type]\n    \
             Expected: a named list of column types, such as list(age = type_double())\n    \
             Received: the R8 type `demo::Labs`\n  \
             Suggestion: Labs is the table type itself;\n              \
             new_table_type(name = , like = Labs) declares a named table type of its columns"
        );
        let texts: Vec<String> = f
            .record(&r)
            .suggestions
            .iter()
            .map(|x| x.text(&r))
            .collect();
        assert_eq!(
            texts,
            [
                "Labs is the table type itself",
                "new_table_type(name = , like = Labs) declares a named table type of its columns"
            ]
        );
        let g = TableOfTableType {
            type_name: None,
            given: Some("labs".into()),
            received: Received::of(Object::FieldType),
        };
        let d = g.record(&r);
        assert_eq!(
            d.headline,
            "`columns` of `type_table()` is a named list of column types; the field type is a table type."
        );
        assert_eq!(
            d.suggestions[1].text(&r),
            "new_table_type(name = , like = labs) declares a named table type of its columns"
        );
        let h = TableOfTableType { given: None, ..g };
        assert_eq!(
            h.record(&r).suggestions[0].text(&r),
            "give the table type itself in place of `type_table(columns = )`"
        );
    }

    #[test]
    fn an_argument_of_the_wrong_kind_reads_as_a_record() {
        let f = WrongKind {
            argument: "type".into(),
            takes: Takes::StructType,
            received: Received {
                class: Some("demo::Point".into()),
                ..Received::of(Object::Value)
            },
        };
        assert_eq!(
            f.record(&Neutral).render(&Neutral),
            "`type` must be a struct type, not a value of `demo::Point`. [not_struct_type]\n    \
             Expected: an R8 struct type object\n    \
             Received: a value of `demo::Point`\n  \
             Suggestion: schema(type) gives the type of a value"
        );
        let f = WrongKind {
            argument: "x".into(),
            takes: Takes::StructValue,
            received: Received {
                length: Some(3),
                ..Received::of(Object::List)
            },
        };
        let d = f.record(&Neutral);
        assert_eq!(d.kind, crate::diagnostic::Kind::Type);
        assert_eq!(
            d.render(&Neutral),
            "`x` must be a struct value, not a list. [not_struct_value]\n    \
             Expected: a value of an R8 struct\n    \
             Received: a list of 3 elements"
        );
        let f = WrongKind {
            argument: "x".into(),
            takes: Takes::Tabular,
            received: Received {
                class: Some("factor".into()),
                ..Received::of(Object::Other)
            },
        };
        assert_eq!(
            f.headline(&Neutral),
            "`x` must be a data frame or an R8 table, not an object of class `factor`."
        );
        assert_eq!(f.record(&Neutral).kind, crate::diagnostic::Kind::Argument);
        // An argument that names a part of one is written as the host gave
        // it, in R's syntax too.
        let f = WrongKind {
            argument: "types$ratio".into(),
            takes: Takes::ColumnType,
            received: Received::of(Object::Number),
        };
        for s in [&Neutral as &dyn Syntax, &crate::problem::RSyntax] {
            assert_eq!(
                f.headline(s),
                "`types$ratio` must be a column type, not a number."
            );
        }
        // One element of a list of column types is worded as a column type,
        // with the code of the list.
        let f = WrongKind {
            takes: Takes::ColumnTypes,
            ..f
        };
        let d = f.record(&crate::problem::RSyntax);
        assert_eq!(d.code, "not_column_types");
        assert_eq!(
            d.headline,
            "`types$ratio` must be a column type, not a number."
        );
        assert_eq!(
            d.expected.as_deref(),
            Some(Takes::ColumnType.phrase(&Neutral).as_str())
        );
        // An entry of a list by column, in each host's code.
        let headline = |column: &str, s: &dyn Syntax| {
            WrongKind {
                argument: entry_of("limits_in", column, s),
                takes: Takes::Limits,
                received: Received::of(Object::Number),
            }
            .headline(s)
        };
        let r = &crate::problem::RSyntax;
        let rest = "must be the result of limits(), not a number.";
        assert_eq!(headline("age", r), format!("`limits_in$age` {rest}"));
        assert_eq!(
            headline("body mass", r),
            format!("`limits_in$`body mass`` {rest}")
        );
        assert_eq!(
            headline("age", &Neutral),
            format!("`/limits_in/age` {rest}")
        );
    }

    /// `optional()` of a factor type as a column type suggests the factor
    /// type with `na = TRUE`, and the argument alone where the type holds more
    /// than `SUGGESTED` values.
    #[test]
    fn an_option_of_a_factor_suggests_the_argument_na() {
        use crate::ir::FieldType;
        use crate::problem::RSyntax;
        let option = |n: usize, missing: bool| FieldType::Option {
            inner: Box::new(FieldType::Factor {
                levels: (1..=n).map(|i| format!("L{i}").into()).collect(),
                ordered: false,
                missing,
            }),
        };
        let text =
            |t: &FieldType| super::column_type_suggestion(t, &RSyntax).map(|x| x.text(&RSyntax));
        for missing in [false, true] {
            assert_eq!(
                text(&option(2, missing)).as_deref(),
                Some(
                    "type_factor(levels = c(\"L1\", \"L2\"), na = TRUE) declares a factor column whose cells may be missing"
                )
            );
        }
        assert_eq!(
            text(&option(60, false)).as_deref(),
            Some(
                "declare a factor column whose cells may be missing with `na = TRUE` in the factor type, without `optional()`"
            )
        );
        assert_eq!(text(&FieldType::Logical), None);
    }

    /// Each kind of argument has its code, `not_` and its name, and a name that
    /// reads back as the kind.
    #[test]
    fn each_kind_of_argument_has_its_code() {
        for t in Takes::ALL {
            assert_eq!(Takes::from_key(t.name()), Some(t));
            assert_eq!(t.code(), format!("not_{}", t.name()));
            assert_eq!(Takes::from_code(&t.code()), Some(t));
        }
        assert_eq!(Takes::from_code("not_ancestor"), None);
        assert_eq!(Takes::from_code("struct_value"), None);
    }

    /// Every refusal of an argument of the wrong kind is an argument error,
    /// after the class of its kind where its kind has one of its own, and its
    /// record's kind is the one of `Takes::kind()`.
    #[test]
    fn every_refusal_of_the_wrong_kind_is_an_argument_error() {
        use crate::diagnostic::{Kind, condition_classes};
        for t in Takes::ALL {
            let classes = condition_classes(&t.code(), t.kind(), Severity::Error);
            assert!(classes.contains(&"r8_argument_error"), "{}", t.name());
            let own = t.kind().classes(Severity::Error);
            assert_eq!(&classes[..own.len()], own, "{}", t.name());
            let f = WrongKind {
                argument: "x".into(),
                takes: t,
                received: Received::of(Object::Number),
            };
            assert_eq!(f.record(&Neutral).kind, t.kind(), "{}", t.name());
        }
        let of = |t: Takes| condition_classes(&t.code(), t.kind(), Severity::Error);
        assert_eq!(
            of(Takes::StructValue),
            ["r8_type_error", "r8_argument_error"]
        );
        assert_eq!(
            of(Takes::Trait),
            ["r8_declaration_error", "r8_argument_error"]
        );
        assert_eq!(of(Takes::Tabular), ["r8_argument_error", "r8_value_error"]);
        assert_eq!(
            of(Takes::PlainList),
            ["r8_argument_error", "r8_value_error"]
        );
        // A code of the kind `Type` outside the family keeps its kind's class.
        assert_eq!(
            condition_classes("not_ancestor", Kind::Type, Severity::Error),
            ["r8_type_error"]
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
            "One argument is a table, not a column. [raven_one_table]\n    \
             Expected: columns by name, such as Raven(a = [1, 2])\n    \
             Received: a data frame of 150 rows and 5 columns\n  \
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
            "`agee` is not a column of the table. [unknown_column]\n    \
             Expected: one of the columns `age`, `sex`, or `bmi`\n    \
             Received: the text \"agee\"\n  \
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
            "`demo::B` is out of date, since its parent `demo::A` was declared again. [declaration_leaves_stale]\n  \
             Suggestion: declare `demo::B` again"
        );
        let f = LeavesStale {
            qname: "demo::A".into(),
            stale: vec!["demo::B".into(), "demo::C".into()],
        };
        assert_eq!(
            Diagnostic::condition(&f, &Neutral).render(&Neutral),
            "`demo::B` and `demo::C` are out of date, since `demo::A` was declared again. [declaration_leaves_stale]\n  \
             Suggestion: declare them again, parents before children"
        );
    }

    /// An upcast of a stale type names the ancestor that changed, and the
    /// types to declare again, each parent before its child.
    #[test]
    fn a_stale_type_names_the_ancestor_that_changed() {
        use crate::diagnostic::relations::Relation;
        let text = |parent: &str, through: &[&str]| {
            let r = Relation::TypeStale {
                type_name: "demo::C".into(),
                parent: parent.into(),
                through: through.iter().map(|t| t.to_string()).collect(),
                received: Received {
                    class: Some("demo::C".into()),
                    ..Received::of(Object::Type)
                },
            };
            Diagnostic::refusal(&r, &Neutral).render(&Neutral)
        };
        assert_eq!(
            text("demo::P", &[]),
            "`demo::C` is out of date: its parent `demo::P` has changed since `demo::C` was declared. [type_stale]\n    \
             Expected: a type declared since `demo::P` last changed\n    \
             Received: the R8 type `demo::C`\n  \
             Suggestion: declare `demo::C` again, or reinstall the package that declares it"
        );
        assert_eq!(
            text("demo::A", &["demo::B"]),
            "`demo::C` is out of date: `demo::A`, which it extends through `demo::B`, has changed. [type_stale]\n    \
             Expected: a type declared since `demo::A` last changed\n    \
             Received: the R8 type `demo::C`\n  \
             Suggestion: declare `demo::B` and then `demo::C` again, or reinstall the packages that declare them"
        );
        assert!(
            text("demo::A", &["demo::B2", "demo::B1"])
                .contains("through `demo::B2` and `demo::B1`, has changed.")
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
            ["to_raven(x) converts a named list of columns"]
        );
        assert_eq!(
            calls(&table(OneArgument::List, "demo::Vitals")),
            ["Vitals(...x) takes a named list of columns"]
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

    /// The suggestion for a data.table as `values` copies its columns, which
    /// the data.table changes in place; that for a data frame lists them.
    #[test]
    fn the_values_of_a_data_table_are_copies_of_its_columns() {
        let values = |class: &str| {
            WrongKind {
                argument: "values".into(),
                takes: Takes::Values,
                received: Received {
                    class: Some(class.into()),
                    rows: Some(2),
                    ..Received::of(Object::Table)
                },
            }
            .suggestions(&Neutral)
            .iter()
            .map(|s| s.text(&Neutral))
            .collect::<Vec<_>>()
        };
        assert_eq!(
            values("data.table"),
            ["as.list(to_raven(values)) gives the named list of copies of its columns"]
        );
        assert_eq!(
            values("data.frame"),
            ["as.list(values) gives the named list of its columns"]
        );
    }
}
