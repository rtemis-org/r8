//! The typed problems of a declaration: one variant of [`DeclErrorKind`] for
//! each problem that [`super::check`] finds, with the facts of the problem,
//! and one writer of its sentence ([`DeclErrorKind::sentence`]), so that the
//! code of a problem derives from its variant ([`DeclErrorKind::code`]) and a
//! host words it through its own syntax.
//! spec: R8/cleanup#typed-messages

use super::check::{POSITION_COLUMN, RESERVED_VARIANT};
use super::decl::TypeRef;
use super::dispatch::tuple_text;
use crate::problem::{Syntax, and_list, neutral_string};
use crate::validate::MAX_NESTING;

/// What a name of a declaration names, as a problem's sentence states it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Item {
    /// A type: a struct, a table, or an enum.
    Type,
    /// A trait.
    Trait,
    /// A variant of an enum.
    Variant,
    /// A field of a struct or a variant, or a column of a table.
    Field,
    /// A level of a factor.
    FactorLevel,
    /// A method of a trait.
    Method,
    /// A parameter of a function or a method.
    Parameter,
}

impl Item {
    /// The noun of the item in a sentence.
    fn noun(self) -> &'static str {
        match self {
            Item::Type => "type",
            Item::Trait => "trait",
            Item::Variant => "variant",
            Item::Field => "field",
            Item::FactorLevel => "factor level",
            Item::Method => "method",
            Item::Parameter => "parameter",
        }
    }
}

/// The two bounds of a constraint where the lower exceeds the upper.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum Bounds {
    /// `min` and `max` of an integer.
    Integer(i32, i32),
    /// `min` and `max` of a double.
    Double(f64, f64),
    /// `min_length` and `max_length` of a vector.
    Length(u64, u64),
}

/// The trait or the generic that declares a method, as a problem names it.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum Owner {
    /// A generic, by the name of its method.
    Generic(String),
    /// A trait, by its name.
    Trait(String),
}

impl std::fmt::Display for Owner {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Owner::Generic(m) => write!(f, "generic `{m}`"),
            Owner::Trait(t) => write!(f, "trait `{t}`"),
        }
    }
}

/// A problem of a declaration, with its facts. The code of each variant is
/// [`DeclErrorKind::code`], and its sentence [`DeclErrorKind::sentence`].
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum DeclErrorKind {
    /// A name that a binding writes as a class name and that Rust, Python,
    /// or ECMAScript reserves.
    NameHostKeyword { item: Item, name: String },
    /// A name declared twice among the fields, the levels, the methods, the
    /// variants, or the parameters of one declaration.
    Duplicate { item: Item, name: String },
    /// A type's version 0.
    VersionZero,
    /// A computed field that depends on itself.
    ComputedCycle { field: String },
    /// A fill policy on a field outside a struct or a struct variant.
    ResolvePosition { field: String },
    /// A fill policy on a field that is no option.
    ResolveOption { field: String },
    /// A fill policy on a field that holds an R value.
    HostResolve { field: String },
    /// A blank unit, or one with surrounding spaces.
    UnitBlank { field: String },
    /// An extension's key without a namespace.
    ExtensionNamespace { key: String },
    /// A lower bound above the upper.
    BoundsInverted(Bounds),
    /// A bound of a double that is not finite.
    BoundNotFinite { bound: &'static str },
    /// `infinite` on a double whose values are listed (`listed`) or whose
    /// range is bounded on both sides.
    InfiniteUnused { listed: bool },
    /// A factor without levels.
    FactorNoLevels,
    /// A zone that the bundled database does not name, with its nearest name.
    ZoneUnknown {
        zone: String,
        nearest: Option<String>,
    },
    /// A matrix or an array of positions (`position`), or of another type
    /// that is no scalar.
    MatrixElement { position: bool },
    /// `host_class()` outside an option of a field.
    HostOutsideOption { class: String },
    /// `type_option()` of an option.
    OptionOption,
    /// A sparse matrix of a type other than doubles or logicals.
    SparseElement,
    /// `type_dyn()` of a trait that dispatches on several parameters.
    DynDispatch { r#trait: String, arity: usize },
    /// A pattern that does not compile.
    PatternInvalid { why: String },
    /// `columns_of` on a parameter that is no string or vector of strings.
    ColumnsOfType { param: String, target: String },
    /// `columns_of` naming no earlier parameter of a table type.
    ColumnsOfTarget { param: String, target: String },
    /// A parameter name that is not a syntactic R name.
    ParamName { name: String },
    /// A dispatched parameter after the positional parameters.
    DispatchKeyword {
        method: String,
        param: String,
        positional: usize,
    },
    /// A dispatch mark on the first parameter alone.
    DispatchImplicit { method: String },
    /// A method with no parameter to dispatch on.
    DispatchNone { method: String },
    /// A dispatched parameter of a type that names no type of values.
    DispatchParamType { param: String },
    /// A replacement method whose last parameter is not `value`.
    ReplacementValue { method: String },
    /// A replacement method that dispatches on another parameter than its
    /// first alone.
    DispatchReplacement { method: String },
    /// A return type on a replacement method.
    ReturnTypeReplacement { method: String },
    /// `...` before another parameter.
    DotsLast,
    /// `positional` below the count of the parameters other than `...`.
    PositionalCount { positional: usize, named: usize },
    /// `host_class()` of a class whose objects a field type states.
    HostClassFieldType {
        class: String,
        field_type: &'static str,
    },
    /// A parameter `verbosity` of another type.
    ParamVerbosity,
    /// A parameter written as its name alone.
    ParamForm { param: String },
    /// A dispatch mark on `...`.
    DispatchDots,
    /// `...` with a type or a default.
    ParamDots,
    /// A computed default.
    ParamCompute { param: String },
    /// More than one kind of default, each by its member's name.
    ParamDefaults {
        param: String,
        kinds: Vec<&'static str>,
    },
    /// A default written in a host's language at a typed parameter.
    ParamHostDefault {
        param: String,
        host: String,
        text: String,
    },
    /// A default that the function decides, at a parameter without a type.
    DecidedUntyped { param: String },
    /// A default that the function decides, at an option of a scalar type
    /// (`scalar`) or of another type.
    DecidedOption { param: String, scalar: bool },
    /// A default that the function decides, without a description.
    DecidedDescription { param: String },
    /// A default other than `null` at an option of a type that is no scalar.
    OptionDefault { param: String },
    /// A default on a column of a table.
    ColumnDefault { column: String },
    /// A factor column that admits a missing cell through `type_option()`,
    /// of a table (`column`) or alone.
    ColumnFactorMissing { column: Option<String> },
    /// A column of a table of positions (`position`), or of a type that is no
    /// scalar.
    TableColumn { column: String, position: bool },
    /// A column type of positions (`position`), or of a type that is no
    /// scalar.
    ColumnType { position: bool },
    /// A struct wrapped by two variants.
    DuplicateNewtype { of: String },
    /// A wrapped struct with a field named as the enum's tag member.
    NewtypeFieldIsTag { of: String, tag: String },
    /// A field of a struct variant named as the enum's tag member.
    VariantFieldIsTag { tag: String, variant: String },
    /// A required field named as the trait's tag member.
    RequiredFieldIsTag { tag: String },
    /// A newtype variant of an enum (`table` false) or of a table.
    NewtypeNotStruct { of: String, table: bool },
    /// A newtype variant of an undeclared type.
    NewtypeUnknown { of: String, namespace: String },
    /// A function named as another declaration of the namespace.
    DuplicateFunction { name: String, namespace: String },
    /// A dispatch mark on a parameter of a function.
    FunctionDispatch { function: String },
    /// A parameter without a type (`param`), or `...` (`None`), of a strictly
    /// typed function.
    UntypedParam {
        function: String,
        param: Option<String>,
    },
    /// `Self` as the return type of a function.
    ReturnTypeSelf { function: String },
    /// A function on a type.
    FunctionOn { function: String, on: String },
    /// Two methods of one trait whose identifier is the same.
    DuplicateMethodId {
        first: String,
        second: String,
        id: String,
    },
    /// Methods of one trait that dispatch on different numbers of arguments.
    DispatchArity {
        method: String,
        arity: usize,
        first: String,
        first_arity: usize,
    },
    /// A trait of several dispatched positions with a tag member.
    DispatchTag { r#trait: String, arity: usize },
    /// The trait of a generic with other methods than its one.
    GenericMethods { name: String },
    /// The trait of a generic with a member that a generic does not take.
    GenericMember { name: String, member: String },
    /// A type or a trait declared twice, with the generic whose trait it is
    /// (`generic`).
    DuplicateType {
        name: String,
        generic: Option<String>,
    },
    /// A method of two traits, with the other name that shares its
    /// identifier (`shared`).
    DuplicateGeneric {
        method: String,
        owner: Owner,
        other: Owner,
        shared: Option<(String, String)>,
    },
    /// An enum without variants.
    EnumEmpty { name: String },
    /// The variant name that converts to the enum through its `From` impls.
    NameReserved { r#enum: String },
    /// A field type nested deeper than [`MAX_NESTING`].
    TooDeep,
    /// An expression nested deeper than [`crate::rules::MAX_EXPRESSION_DEPTH`].
    ExpressionTooDeep,
    /// Two rules of one ID.
    DuplicateRuleId { id: String },
    /// A rule without an ID that repeats an earlier one.
    RuleRepeated,
    /// A blank description of a rule.
    RuleDescriptionEmpty,
    /// A default given with its type.
    ParamDefault { param: String },
    /// A default that its type refuses, with the reason.
    DefaultInvalid { name: String, why: String },
    /// An extension's value that its declaration refuses, with the reason.
    ExtensionValueInvalid { key: String, why: String },
    /// Two impls each more specific in one position.
    DispatchAmbiguous {
        r#trait: String,
        first: Vec<TypeRef>,
        second: Vec<TypeRef>,
        meet: Vec<TypeRef>,
    },
    /// A declaration that does not read, with the reader's reason.
    NotRead { why: String },
    /// A JSON text of the IR where no declared type decides a number's kind.
    JsonTextUntyped,
}

impl DeclErrorKind {
    /// The stable code of the problem.
    pub(crate) fn code(&self) -> &'static str {
        use DeclErrorKind as K;
        match self {
            K::NameHostKeyword { .. } => "name_host_keyword",
            K::Duplicate { item, .. } => match item {
                Item::Field => "duplicate_field",
                Item::FactorLevel => "duplicate_level",
                Item::Method => "duplicate_method",
                Item::Variant => "duplicate_variant",
                Item::Parameter => "duplicate_param",
                Item::Type | Item::Trait => "duplicate_type",
            },
            K::VersionZero => "version_zero",
            K::ComputedCycle { .. } => "computed_cycle",
            K::ResolvePosition { .. } => "resolve_position",
            K::ResolveOption { .. } => "resolve_option",
            K::HostResolve { .. } => "host_resolve",
            K::UnitBlank { .. } => "unit_blank",
            K::ExtensionNamespace { .. } => "extension_namespace",
            K::BoundsInverted(_) => "bounds_inverted",
            K::BoundNotFinite { .. } => "bound_not_finite",
            K::InfiniteUnused { .. } => "infinite_unused",
            K::FactorNoLevels => "factor_no_levels",
            K::ZoneUnknown { .. } => "zone_unknown",
            K::MatrixElement { .. } => "matrix_element",
            K::HostOutsideOption { .. } => "host_outside_option",
            K::OptionOption => "option_option",
            K::SparseElement => "sparse_element",
            K::DynDispatch { .. } => "dyn_dispatch",
            K::PatternInvalid { .. } => "pattern_invalid",
            K::ColumnsOfType { .. } | K::ColumnsOfTarget { .. } => "param_columns_of",
            K::ParamName { .. } => "param_name",
            K::DispatchKeyword { .. } => "dispatch_keyword",
            K::DispatchImplicit { .. } => "dispatch_implicit",
            K::DispatchNone { .. } => "dispatch_none",
            K::DispatchParamType { .. } => "dispatch_param_type",
            K::ReplacementValue { .. } => "replacement_value",
            K::DispatchReplacement { .. } => "dispatch_replacement",
            K::ReturnTypeReplacement { .. } => "return_type_replacement",
            K::DotsLast => "dots_last",
            K::PositionalCount { .. } => "positional_count",
            K::HostClassFieldType { .. } => "host_class_field_type",
            K::ParamVerbosity => "param_verbosity",
            K::ParamForm { .. } => "param_form",
            K::DispatchDots => "dispatch_dots",
            K::ParamDots => "param_dots",
            K::ParamCompute { .. } => "param_compute",
            K::ParamDefaults { .. } => "param_defaults",
            K::ParamHostDefault { .. } => "param_host_default",
            K::DecidedUntyped { .. } => "decided_untyped",
            K::DecidedOption { .. } => "decided_option",
            K::DecidedDescription { .. } => "decided_description",
            K::OptionDefault { .. } => "option_default",
            K::ColumnDefault { .. } => "column_default",
            K::ColumnFactorMissing { .. } => "column_factor_missing",
            K::TableColumn { .. } => "table_column",
            K::ColumnType { .. } => "column_type",
            K::DuplicateNewtype { .. } => "duplicate_newtype",
            K::NewtypeFieldIsTag { .. }
            | K::VariantFieldIsTag { .. }
            | K::RequiredFieldIsTag { .. } => "field_is_tag",
            K::NewtypeNotStruct { .. } => "newtype_not_struct",
            K::NewtypeUnknown { .. } => "newtype_unknown",
            K::DuplicateFunction { .. } => "duplicate_function",
            K::FunctionDispatch { .. } => "function_dispatch",
            K::UntypedParam { .. } => "untyped_param",
            K::ReturnTypeSelf { .. } => "return_type_self",
            K::FunctionOn { .. } => "function_on",
            K::DuplicateMethodId { .. } => "duplicate_method",
            K::DispatchArity { .. } => "dispatch_arity",
            K::DispatchTag { .. } => "dispatch_tag",
            K::GenericMethods { .. } => "generic_methods",
            K::GenericMember { .. } => "generic_member",
            K::DuplicateType { .. } => "duplicate_type",
            K::DuplicateGeneric { .. } => "duplicate_generic",
            K::EnumEmpty { .. } => "enum_empty",
            K::NameReserved { .. } => "name_reserved",
            K::TooDeep | K::ExpressionTooDeep => "too_deep",
            K::DuplicateRuleId { .. } | K::RuleRepeated => "duplicate_rule",
            K::RuleDescriptionEmpty => "rule_description_empty",
            K::ParamDefault { .. } => "param_default",
            K::DefaultInvalid { .. } => "default_invalid",
            K::ExtensionValueInvalid { .. } => "extension_value_invalid",
            K::DispatchAmbiguous { .. } => "dispatch_ambiguous",
            K::NotRead { .. } | K::JsonTextUntyped => "declaration_not_read",
        }
    }

    /// The sentence of the problem in the syntax `s`. Every variant writes
    /// the host-neutral sentence; `ParamHostDefault` names the language of
    /// the default's host, and `ExpressionTooDeep` writes the functions of
    /// any count of operands in `s`'s spelling.
    pub(crate) fn sentence(&self, s: &dyn Syntax) -> String {
        use DeclErrorKind as K;
        match self {
            K::NameHostKeyword { item, name } => format!(
                "{} name `{name}` is a reserved word of Rust, Python, or ECMAScript, where it becomes a class name; choose another name",
                item.noun()
            ),
            K::Duplicate { item, name } => format!("duplicate {} `{name}`", item.noun()),
            K::VersionZero => "a type's version starts at 1".to_string(),
            K::ComputedCycle { field } => format!(
                "computed field `{field}` depends on itself through other computed fields"
            ),
            K::ResolvePosition { field } => format!(
                "field `{field}` has a fill policy, which the fields of a struct or a struct variant take"
            ),
            K::ResolveOption { field } => format!(
                "field `{field}` has a fill policy, which applies to an absent value: declare it type_option()"
            ),
            K::HostResolve { field } => format!(
                "field `{field}` holds an R value, which is filled from a context; use context = TRUE or none"
            ),
            K::UnitBlank { field } => {
                format!("unit of field `{field}` is empty or has surrounding spaces")
            }
            K::ExtensionNamespace { key } => format!(
                "extension `{key}` is not namespaced; write it as `namespace:name`, such as `rtemis:tunable`"
            ),
            K::BoundsInverted(b) => match b {
                Bounds::Integer(lo, hi) => format!("min {lo} exceeds max {hi}"),
                Bounds::Double(lo, hi) => format!("min {lo} exceeds max {hi}"),
                Bounds::Length(lo, hi) => format!("min_length {lo} exceeds max_length {hi}"),
            },
            K::BoundNotFinite { bound } => format!("{bound} must be a finite number"),
            K::InfiniteUnused { listed } => format!(
                "`infinite` admits no infinity: the {}",
                if *listed {
                    "values are listed, and finite"
                } else {
                    "range is bounded on both sides"
                }
            ),
            K::FactorNoLevels => "a factor has at least one level".to_string(),
            K::ZoneUnknown { zone, nearest } => format!(
                "{} names no time zone of {}{}",
                neutral_string(zone),
                crate::zone::database_text(),
                nearest
                    .as_deref()
                    .map(|n| format!("; the nearest name is {}", neutral_string(n)))
                    .unwrap_or_default()
            ),
            K::MatrixElement { position: true } => {
                format!("a matrix or array holds no {POSITION_COLUMN}")
            }
            K::MatrixElement { position: false } => {
                "a matrix or array element is a scalar base type, or `type_option()` of one"
                    .to_string()
            }
            K::HostOutsideOption { class } => format!(
                "`host_class({c})` is host-only, absent from documents; declare the field `type_option(host_class({c}))`",
                c = neutral_string(class)
            ),
            K::OptionOption => {
                "`type_option(type_option(T))` has two meanings of absent; declare `type_option(T)`"
                    .to_string()
            }
            K::SparseElement => {
                "a sparse matrix holds doubles or logicals, as `dgCMatrix` and `lgCMatrix` do"
                    .to_string()
            }
            K::DynDispatch { r#trait, arity } => format!(
                "`{trait}` dispatches on {arity} parameters; `type_dyn()` takes a trait that dispatches on one"
            ),
            K::PatternInvalid { why } => format!("pattern does not compile: {why}"),
            K::ColumnsOfType { param, target } => format!(
                "parameter `{param}` names columns of `{target}`, and is of a string or a vector of strings"
            ),
            K::ColumnsOfTarget { param, target } => format!(
                "`{target}`, whose columns parameter `{param}` names, is an earlier parameter of a table type or of `dyn(R8::Table)`"
            ),
            K::ParamName { name } => format!("`{name}` is not a syntactic R name"),
            K::DispatchKeyword {
                method,
                param,
                positional,
            } => format!(
                "method `{method}` dispatches on `{param}`, which follows its {positional} positional parameters; a dispatched parameter is positional"
            ),
            K::DispatchImplicit { method } => format!(
                "method `{method}` dispatches on its first parameter alone, which is written without a dispatch mark"
            ),
            K::DispatchNone { method } => format!(
                "method `{method}` dispatches on at least one parameter, its first unless others are marked"
            ),
            K::DispatchParamType { param } => format!(
                "dispatched parameter `{param}` has a type that names its values' types: an R8 type, `type_subtype()`, `type_dyn()`, or `host_class()`"
            ),
            K::ReplacementValue { method } => format!(
                "replacement method `{method}` takes `value` as its last parameter, as R passes it by that name"
            ),
            K::DispatchReplacement { method } => {
                format!("replacement method `{method}` dispatches on its first parameter only")
            }
            K::ReturnTypeReplacement { method } => format!(
                "replacement method `{method}` returns a value of its first argument's type and declares no return type"
            ),
            K::DotsLast => "`...` is the last parameter; `positional` counts the parameters that an argument matches by position".to_string(),
            K::PositionalCount { positional, named } => format!(
                "`positional` is {positional}, and counts fewer than the {named} parameters other than `...`; it is absent where every parameter is positional"
            ),
            K::HostClassFieldType { class, field_type } => format!(
                "`host_class({})` names objects that a field type states; declare `{field_type}` in its place",
                neutral_string(class)
            ),
            K::ParamVerbosity => "parameter `verbosity` governs R8's messages of its call, and is declared `type_integer(min = 0L, whole_doubles = TRUE)`".to_string(),
            K::ParamForm { param } => {
                format!("parameter `{param}` has its name only, which is written as a string")
            }
            K::DispatchDots => "a method dispatches on named parameters, not on `...`".to_string(),
            K::ParamDots => "`...` takes no type and no default".to_string(),
            K::ParamCompute { param } => format!(
                "parameter `{param}` has a computed default, which R8 does not evaluate yet"
            ),
            K::ParamDefaults { param, kinds } => format!(
                "parameter `{param}` has more than one kind of default, {}; a parameter has one",
                and_list(&kinds.iter().map(|k| format!("`{k}`")).collect::<Vec<_>>())
            ),
            K::ParamHostDefault { param, host, text } => host_default(param, host, text),
            K::DecidedUntyped { param } => format!(
                "parameter `{param}` has no type; a default that the function decides belongs to a typed parameter"
            ),
            K::DecidedOption {
                param,
                scalar: true,
            } => format!(
                "parameter `{param}` is an option of a scalar type, whose default is its missing value, `null`, or a value of the type; the function receives the missing value and decides what it means"
            ),
            K::DecidedOption {
                param,
                scalar: false,
            } => format!(
                "parameter `{param}` is an option, whose one default is `null`, which the function receives"
            ),
            K::DecidedDescription { param } => format!(
                "the default of parameter `{param}` is decided by the function, and its description states the rule"
            ),
            K::OptionDefault { param } => format!(
                "parameter `{param}` is an option of a type other than a scalar, whose one default is `null`"
            ),
            K::ColumnDefault { column } => format!("column `{column}` of a table has no default"),
            K::ColumnFactorMissing { column } => format!(
                "{} admits a missing cell with `type_option()` of the factor type, without `missing = TRUE`",
                column.as_deref().map_or_else(
                    || "a factor column".to_string(),
                    |c| format!("column `{c}` of a table")
                )
            ),
            K::TableColumn {
                column,
                position: true,
            } => format!("column `{column}` of a table holds no {POSITION_COLUMN}"),
            K::TableColumn {
                column,
                position: false,
            } => format!(
                "column `{column}` of a table holds a scalar, a factor, or `type_option()` of a scalar"
            ),
            K::ColumnType { position: true } => format!("a column holds no {POSITION_COLUMN}"),
            K::ColumnType { position: false } => {
                "a column's type is a scalar, a factor, or type_option() of one".to_string()
            }
            K::DuplicateNewtype { of } => {
                format!("`{of}` is wrapped by two variants; a value would not name its variant")
            }
            K::NewtypeFieldIsTag { of, tag } => format!(
                "`{of}` has a field named `{tag}`, the enum's tag member, which the flattened variant would write twice"
            ),
            K::VariantFieldIsTag { tag, variant } => format!(
                "field `{tag}` of variant `{variant}` has the name of the enum's tag member; rename the field or set `tag =`"
            ),
            K::RequiredFieldIsTag { tag } => {
                format!("required field `{tag}` has the name of the trait's tag member")
            }
            K::NewtypeNotStruct { of, table } => format!(
                "`{of}` is {}; a newtype variant wraps a struct",
                if *table { "a table" } else { "an enum" }
            ),
            K::NewtypeUnknown { of, namespace } => {
                format!("`{of}` is not declared in namespace `{namespace}`")
            }
            K::DuplicateFunction { name, namespace } => format!(
                "`{name}` names another function, a type, a trait, or a generic of namespace `{namespace}`"
            ),
            K::FunctionDispatch { function } => {
                format!("function `{function}` dispatches on no parameter; a generic does")
            }
            K::UntypedParam {
                function,
                param: None,
            } => format!("function `{function}` is strictly typed, and takes no `...`"),
            K::UntypedParam {
                function,
                param: Some(p),
            } => format!(
                "parameter `{p}` of the strictly typed function `{function}` has no type"
            ),
            K::ReturnTypeSelf { function } => format!(
                "function `{function}` dispatches on no argument, whose type `Self` would be"
            ),
            K::FunctionOn { function, on } => format!(
                "function `{function}` on the type `{on}`: functions on a type are not declared yet"
            ),
            K::DuplicateMethodId { first, second, id } => format!(
                "methods `{first}` and `{second}` share the identifier `{id}` of the other bindings"
            ),
            K::DispatchArity {
                method,
                arity,
                first,
                first_arity,
            } => format!(
                "method `{method}` dispatches on {arity} parameters and `{first}` on {first_arity}; the methods of a trait dispatch on the same number of parameters"
            ),
            K::DispatchTag { r#trait, arity } => format!(
                "trait `{trait}` dispatches on {arity} parameters and has no tag member; a `type_dyn()` value implements a trait of one"
            ),
            K::GenericMethods { name } => format!(
                "the trait of generic `{name}` has exactly one method, named `{name}`, or `f<-` when the trait is `with_f`"
            ),
            K::GenericMember { name, member } => {
                format!("the trait of generic `{name}` has no `{member}`")
            }
            K::DuplicateType { name, generic } => format!(
                "duplicate type or trait `{name}`{}",
                generic
                    .as_deref()
                    .map(|m| format!("; `{name}` is the trait of generic `{m}`"))
                    .unwrap_or_default()
            ),
            K::DuplicateGeneric {
                method,
                owner,
                other,
                shared,
            } => format!(
                "`{method}` of {owner} is also a method of {other}{}; a namespace has one generic per name",
                shared
                    .as_ref()
                    .map(|(name, id)| format!(
                        " (as `{name}`, by the identifier `{id}` of the other bindings)"
                    ))
                    .unwrap_or_default()
            ),
            K::EnumEmpty { name } => format!("enum `{name}` has no variants"),
            K::NameReserved { r#enum } => format!(
                "variant name `{RESERVED_VARIANT}` is reserved: `{enum}@{RESERVED_VARIANT}` converts to the enum through its `From` impls"
            ),
            K::TooDeep => format!(
                "a field type nests at most {} levels deep",
                crate::message::group_digits(u64::from(MAX_NESTING))
            ),
            K::ExpressionTooDeep => {
                use crate::ir::Operator as O;
                use crate::rules::spelling::Form;
                let f = |op| format!("{}(...)", s.spelling(op, Form::Function).unwrap_or("?"));
                format!(
                    "an expression nests at most {} levels, a call, an array, and a value one level each; {}, {}, {}, and {} take any count of operands in one level",
                    crate::message::group_digits(u64::from(crate::rules::MAX_EXPRESSION_DEPTH)),
                    f(O::And),
                    f(O::Or),
                    f(O::Add),
                    f(O::Mul)
                )
            }
            K::DuplicateRuleId { id } => format!("duplicate rule ID `{id}`"),
            K::RuleRepeated => "the rule repeats an earlier rule without an ID".to_string(),
            K::RuleDescriptionEmpty => "the rule's description is blank".to_string(),
            K::ParamDefault { param } => {
                format!("the default of parameter `{param}` is given with its type")
            }
            K::DefaultInvalid { name, why } => {
                format!("the default of `{name}` is invalid: {why}")
            }
            K::ExtensionValueInvalid { key, why } => {
                format!("the value of extension `{key}` is invalid: {why}")
            }
            K::DispatchAmbiguous {
                r#trait,
                first,
                second,
                meet,
            } => format!(
                "the impls of `{trait}` for ({}) and for ({}) are each more specific in one position, so a call on ({}) is ambiguous; implement `{trait}` for ({})",
                tuple_text(first),
                tuple_text(second),
                tuple_text(meet),
                tuple_text(meet)
            ),
            K::NotRead { why } => format!("the declaration does not read: {why}"),
            K::JsonTextUntyped => "a JSON text of the IR reads in a declaration only where a declared type decides each number's kind, as in a default".to_string(),
        }
    }
}

/// The sentence of a default written in a host's language at a typed
/// parameter, which names the default's language through the syntax of its
/// host (`Syntax::host()`): R's names R and writes the body that decides the
/// value in R; the host-neutral syntax names the host's language and the
/// host. spec: R8/class-system#parameters
fn host_default(param: &str, host: &str, text: &str) -> String {
    if host == "r" {
        format!(
            "parameter `{param}` has a default written in {l}, `{text}`; the default of a typed parameter is a value of its type, or `NULL` where the function decides the value, as `arg(type, NULL, description = \"...\")` with `if (is.null({param})) {param} <- {text}` in the body",
            l = crate::problem::RSyntax.host(),
        )
    } else {
        format!(
            "parameter `{param}` has a default written in {} `{host}`, `{text}`; the default of a typed parameter is a value of its type, or one that the function decides (`decided_default`), whose rule its description states",
            crate::problem::Neutral.host(),
        )
    }
}
