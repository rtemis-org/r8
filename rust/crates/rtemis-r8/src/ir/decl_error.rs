//! The typed problems of a declaration: one variant of [`DeclErrorKind`] for
//! each problem that [`super::check`] finds, with the facts of the problem,
//! and one writer of its sentence ([`DeclErrorKind::sentence`]), so that the
//! code of a problem derives from its variant ([`DeclErrorKind::code`]) and a
//! host words it through its own syntax.

use super::build::{ArgumentRefusal, BuildError};
use super::check::{POSITION_COLUMN, RESERVED_VARIANT, VALUE_VARIANT};
use super::decl::TypeRef;
use super::dispatch::tuple_text;
use super::types::FieldType;
use crate::diagnostic::messages::Message;
use crate::diagnostic::messages::declaration::StaleNames;
use crate::diagnostic::{Object, Received};
use crate::name::NameError;
use crate::problem::action::HostAction;
use crate::problem::{Held, Notation, Problem, Segment, Syntax, and_list, neutral_string};
use crate::validate::{MAX_NESTING, ValueError};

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
    Length(u32, u32),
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

/// Where a member marked inherited stands out of order.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum OrderCause {
    /// A field of a child declaration given as inherited.
    ChildField { field: String },
    /// A rule of a child declaration given as inherited, by its position.
    ChildRule { index: usize },
    /// An inherited member of a struct without `extends`; `what` is
    /// `fields` or `rules`.
    NoParent { name: String, what: &'static str },
    /// An inherited member after one of the struct's own.
    AfterOwn { name: String, what: &'static str },
}

/// Why an impl's method may not declare its return type: the trait's
/// method replaces its value, declares no return type, returns `Self`, or
/// declares one that the impl's does not fit.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Unfit {
    Replaces,
    Undeclared,
    ReturnsSelf,
    NotFitting,
}

impl Unfit {
    /// The clause after the trait's method.
    fn clause(self) -> &'static str {
        match self {
            Unfit::Replaces => "replaces its value, whose type is `Self`",
            Unfit::Undeclared => "declares no return type to narrow",
            Unfit::ReturnsSelf => "returns `Self`",
            Unfit::NotFitting => "declares a return type that this one does not fit",
        }
    }
}

/// Whose defaults violate a rule: a struct's fields, by the struct's
/// qualified name, its constructor's name, and whether it has a required
/// field, or a function's parameters.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum DefaultsOf {
    Struct {
        name: String,
        constructor: String,
        required: bool,
    },
    Call,
}

/// The place of a type whose value is never absent.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum Placed {
    /// A cell of the column of this name.
    Cell(String),
    /// An element of a vector, a matrix, an array, or a sparse matrix.
    Element,
    /// A value of a map.
    MapValue,
}

/// What `like` of a table type names where it names no table: a field type
/// of another kind, a registered type of another kind, by its qualified
/// name, or no type.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum LikeGiven {
    FieldType,
    Type(String),
    Other,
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
    /// A fill policy on a field outside a struct or a struct variant; a
    /// column of a table where `column`.
    ResolvePosition { field: String, column: bool },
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
    /// A bound of a double that is no number, or an infinity that leaves no
    /// finite number within it.
    BoundNotFinite { bound: &'static str },
    /// An item of a double's `values`, at `index` from 0, that is not finite.
    ValueNotFinite { index: usize },
    /// A factor without levels.
    FactorNoLevels,
    /// A zone that the bundled database does not name, with its nearest name.
    ZoneUnknown {
        zone: String,
        nearest: Option<String>,
    },
    /// An argument of the type of a file or of a directory.
    FileType(super::FileFault),
    /// A matrix or an array of the type `ty`, positions or a type that is no
    /// scalar.
    MatrixElement { ty: Box<FieldType> },
    /// `host_class()` outside an option of a field.
    HostOutsideOption {
        /// The field or the parameter; empty for a return type.
        name: String,
        /// Whether the type is that of a part of another type.
        nested: bool,
        /// The type as its call ([`host_class_text`]).
        ty: String,
    },
    /// A field that is not sensitive and holds a data frame, or a matrix where
    /// `matrix`, whose column `column` is; `of` names the struct of
    /// `type_table(of = )` or `type_matrix(of = )`.
    FieldTableSensitive {
        field: String,
        column: String,
        of: Option<String>,
        matrix: bool,
    },
    /// `optional()` of an option.
    OptionOption,
    /// `optional(inner)` at a place that is never absent.
    OptionalMisplaced {
        inner: Box<FieldType>,
        place: Placed,
    },
    /// A sparse matrix of the type `ty`, other than doubles or logicals.
    SparseElement { ty: Box<FieldType> },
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
    /// A parameter named `.result`, the name of the function's value in
    /// `ensures`.
    ParamNameResult,
    /// `ensures` of a function without a return type.
    EnsuresReturnType { of: String },
    /// `ensures` of a method, which no call checks.
    EnsuresMethod { method: String },
    /// A guarantee whose invariant does not read `.result`; `id` is the
    /// guarantee's ID.
    EnsuresResult { id: Option<String> },
    /// A guarantee that reads the whole value `part` of an argument, of the type
    /// `ty`, a struct or an enum where `fields`.
    EnsuresArgument {
        id: Option<String>,
        part: Box<crate::ir::Logic>,
        ty: Box<crate::rules::Ty>,
        fields: bool,
    },
    /// A guarantee that reads the value `part`, whose type the parameter `param`
    /// does not declare.
    EnsuresUndeclared {
        id: Option<String>,
        part: Box<crate::ir::Logic>,
        param: String,
    },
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
        ty: Box<FieldType>,
    },
    /// A default other than `null` at a field or a parameter of an option of
    /// the type `inner`, which is no scalar.
    OptionDefault {
        name: String,
        inner: Box<FieldType>,
        /// Whether the default is a missing value, which `inner` does not admit.
        missing: bool,
    },
    /// A default on a column of a table.
    ColumnDefault { column: String },
    /// A column of a table of the type `ty`, which no column takes: positions,
    /// or a type that is no scalar.
    TableColumn { column: String, ty: Box<FieldType> },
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
    /// A variant of a name that no variant takes: [`RESERVED_VARIANT`], which converts to
    /// the enum through its `From` impls, or [`VALUE_VARIANT`].
    NameReserved { r#enum: String, variant: String },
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
    /// A default that its type refuses, with the problem, whose segments
    /// start at the default.
    DefaultInvalid {
        name: String,
        error: Box<ValueError>,
    },
    /// The value of the extension `key` that no value of
    /// `type_semi_structured()` is, with the problem, whose segments start at
    /// the value.
    ExtensionValueInvalid { key: String, error: Box<ValueError> },
    /// The constant that a step of a workflow gives for the parameter `param`,
    /// which its type refuses, with the problem, whose segments start at the
    /// constant.
    WorkflowConstant {
        param: String,
        error: Box<ValueError>,
    },
    /// A line of a workflow's body that no workflow holds.
    WorkflowBody(Box<super::build::body_fault::BodyFault>),
    /// Two impls each more specific in one position.
    DispatchAmbiguous {
        r#trait: String,
        first: Vec<TypeRef>,
        second: Vec<TypeRef>,
        meet: Vec<TypeRef>,
    },
    /// An impl of `R8::Table` other than R8's own.
    ImplSealed {
        namespace: String,
        tuple: Vec<TypeRef>,
    },
    /// An impl outside its trait's namespace that names no type of its own
    /// namespace after types only.
    ImplOrphan {
        r#trait: String,
        namespace: String,
        tuple: Vec<TypeRef>,
    },
    /// An impl of a trait that requires fields, for a target that is no
    /// struct.
    RequiredFieldTarget { r#trait: String, target: TypeRef },
    /// A required field that the impl's target does not have.
    RequiredFieldMissing {
        r#trait: String,
        field: String,
        target: String,
    },
    /// A required field of another type than the requirement's.
    RequiredFieldType {
        r#trait: String,
        field: String,
        target: String,
    },
    /// A position of an impl that its method's dispatched parameter does not
    /// admit.
    ImplParamType {
        param: String,
        r#trait: String,
        method: String,
        position: TypeRef,
    },
    /// An impl's method with a return type that its trait's method does not
    /// let it declare.
    ReturnTypeUnfit {
        method: String,
        r#trait: String,
        target: TypeRef,
        why: Unfit,
    },
    /// An impl of another count of types than its trait takes.
    ImplArity {
        r#trait: String,
        given: usize,
        arity: usize,
        type_params: u8,
    },
    /// An impl of any in every position.
    ImplAllAny { r#trait: String },
    /// Any as a type parameter of an impl.
    ImplTypeParam { r#trait: String },
    /// An impl of one trait and tuple that another namespace declares.
    DuplicateImpl {
        r#trait: String,
        tuple: Vec<TypeRef>,
        namespace: String,
    },
    /// An impl of a class of a host that a call cannot tell apart from the
    /// class of another impl of the trait.
    ConflictingImpls {
        r#trait: String,
        /// The name of the two classes.
        class: String,
        /// The package that the impl states, empty for none.
        package: String,
        /// The package that the other impl states, empty for none.
        held: String,
    },
    /// A field of a child declaration that its parent declares.
    FieldInherited { field: String, parent: String },
    /// A field named twice among a child's changed defaults.
    DefaultNamedTwice { field: String },
    /// A member marked inherited out of order.
    ExtendsOrder(OrderCause),
    /// A rule of a child declaration whose ID its parent's rule holds.
    RuleInherited { id: String, parent: String },
    /// A changed default of a field that the parent does not declare, with
    /// the parent's fields.
    InheritedUnknown {
        field: String,
        parent: String,
        fields: Vec<String>,
    },
    /// The removal of the default of a field that is no option.
    DefaultRemoved { field: String, missing: bool },
    /// `extends` naming an enum, or a table (`table`).
    ExtendsNotStruct { parent: String, table: bool },
    /// `extends` naming no registered type; the sentence names the child
    /// `name` in its suggestion where one is given.
    ExtendsUnknown {
        parent: String,
        name: Option<String>,
    },
    /// `extends` naming no qualified name.
    ExtendsUnreadable { error: NameError },
    /// A chain of parents that returns to the struct.
    ExtendsCycle { name: String, parent: String },
    /// A child built against another declaration of its parent.
    ExtendsStale { name: String, parent: String },
    /// Inherited fields that differ from the parent's.
    ExtendsFieldChanged { name: String, parent: String },
    /// Inherited rules that differ from the parent's.
    ExtendsRuleChanged { name: String, parent: String },
    /// A default that holds a value leaving the same field to its default,
    /// without end.
    DefaultRecursive { field: String, name: String },
    /// A rule that the defaults violate, and whose defaults they are.
    DefaultViolatesRule {
        violation: Box<super::lower::DefaultViolation>,
        of: DefaultsOf,
    },
    /// A tag value on an impl of a trait without a tag member.
    TagWithoutMember { r#trait: String, target: String },
    /// A tag value outside the name grammar.
    TagValueInvalid { value: String, target: String },
    /// An implementor whose `member` (a field, a variant field, a possible
    /// column, or its own tag) is named as the trait's tag member.
    ImplementorFieldIsTag {
        ty: String,
        member: &'static str,
        tag: String,
        r#trait: String,
    },
    /// Two implementors that write one tag value.
    DuplicateTag {
        ty: String,
        other: String,
        value: String,
        r#trait: String,
    },
    /// A table's own rule that repeats a rule of its type, by ID (`id`) or
    /// without one.
    TableRuleRepeated { id: Option<String> },
    /// A declaration that does not read, with the reader's reason.
    NotRead { why: String },
    /// A member of a declaration read from a host's objects that does not
    /// read, such as its extensions, with the reason in the host's syntax.
    MemberNotRead { why: String },
    /// An argument of a declaration function that does not build.
    Build {
        /// The mistake of the argument.
        error: BuildError,
        /// What the host was given in its place.
        given: Option<Received>,
    },
    /// A default of a field or a parameter of an R8 type that is no value of
    /// an R8 type.
    DefaultNotValue {
        /// The field or the parameter.
        name: String,
        /// The type.
        ty: String,
        /// What the host was given.
        given: Option<Received>,
    },
    /// A name of a declaration outside the grammar of its names.
    Name { error: NameError },
    /// A default of a parameter of the type of a file or of a directory that is no call
    /// which makes the value.
    DefaultCall {
        /// The parameter.
        name: String,
        /// Whether the type is of a directory.
        is_directory: bool,
        /// The problem.
        fault: Box<super::CallFault>,
    },
    /// A default of a type whose values no declaration holds: a host's class,
    /// a table, or a sparse matrix.
    DefaultUnheld {
        /// The name of the field, the parameter, or the column.
        name: String,
        /// Where the default is declared.
        site: DefaultSite,
        /// The type as its call, such as `type_table(...)`.
        ty: String,
        /// Whether the declared type is an option of `ty`.
        option: bool,
        /// Whether `ty` is the declared type, and not that of a part.
        whole: bool,
    },
    /// `like` of a table type that names no table type.
    LikeNotTable { given: LikeGiven },
    /// A required field of a trait that states more than its type and its
    /// description.
    RequiredFieldForm { field: String },
    /// `NULL` as the default of the parameter or the field `param`, whose type
    /// is an option of a scalar type where `missing`; `whole` is the type of a
    /// field whose option is `optional(T)`.
    DefaultNull {
        param: String,
        missing: bool,
        whole: Option<Box<FieldType>>,
    },
    /// An argument of a call that declares, refused under a code of its own,
    /// with the host's description of the object.
    Argument {
        refusal: ArgumentRefusal,
        received: Option<crate::diagnostic::Received>,
    },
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
            K::ValueNotFinite { .. } => "value_not_finite",
            K::FactorNoLevels => "factor_no_levels",
            K::ZoneUnknown { .. } => "zone_unknown",
            K::FileType(fault) => fault.code(),
            K::MatrixElement { .. } => "matrix_element",
            K::HostOutsideOption { .. } => "host_outside_option",
            K::FieldTableSensitive { matrix: true, .. } => "field_matrix_sensitive",
            K::FieldTableSensitive { .. } => "field_table_sensitive",
            K::OptionOption => "option_option",
            K::OptionalMisplaced { .. } => "optional_misplaced",
            K::SparseElement { .. } => "sparse_element",
            K::DynDispatch { .. } => "dyn_dispatch",
            K::PatternInvalid { .. } => "pattern_invalid",
            K::ColumnsOfType { .. } | K::ColumnsOfTarget { .. } => "param_columns_of",
            K::ParamName { .. } => "param_name",
            K::ParamNameResult => "param_name_result",
            K::EnsuresReturnType { .. } => "ensures_return_type",
            K::EnsuresMethod { .. } => "ensures_method",
            K::EnsuresResult { .. } => "ensures_result",
            K::EnsuresArgument { .. } => "ensures_argument",
            K::EnsuresUndeclared { .. } => "ensures_undeclared",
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
            K::OptionDefault { .. } => "option_default",
            K::ColumnDefault { .. } => "column_default",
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
            K::WorkflowConstant { .. } => "workflow_constant",
            K::WorkflowBody(fault) => fault.code(),
            K::DispatchAmbiguous { .. } => "dispatch_ambiguous",
            K::ImplSealed { .. } => "impl_sealed",
            K::ImplOrphan { .. } => "impl_orphan",
            K::RequiredFieldTarget { .. } => "required_field_target",
            K::RequiredFieldMissing { .. } => "required_field_missing",
            K::RequiredFieldType { .. } => "required_field_type",
            K::ImplParamType { .. } => "dispatch_param_type",
            K::ReturnTypeUnfit { .. } => "return_type_unfit",
            K::ImplArity { .. } => "impl_arity",
            K::ImplAllAny { .. } => "impl_all_any",
            K::ImplTypeParam { .. } => "impl_type_param",
            K::DuplicateImpl { .. } => "duplicate_impl",
            K::ConflictingImpls { .. } => "conflicting_impls",
            K::FieldInherited { .. } | K::DefaultNamedTwice { .. } => "duplicate_field",
            K::ExtendsOrder(_) => "extends_order",
            K::RuleInherited { .. } | K::TableRuleRepeated { .. } => "duplicate_rule",
            K::InheritedUnknown { .. } => "inherited_unknown",
            K::DefaultRemoved { .. } => "default_removed",
            K::ExtendsNotStruct { .. } => "extends_not_struct",
            K::ExtendsUnknown { .. } => "extends_unknown",
            K::ExtendsCycle { .. } => "extends_cycle",
            K::ExtendsStale { .. } => "extends_stale",
            K::ExtendsFieldChanged { .. } => "extends_field_changed",
            K::ExtendsRuleChanged { .. } => "extends_rule_changed",
            K::DefaultRecursive { .. } => "default_recursive",
            K::DefaultViolatesRule { .. } => "default_violates_rule",
            K::TagWithoutMember { .. } => "tag_without_member",
            K::TagValueInvalid { .. } => "tag_value_invalid",
            K::ImplementorFieldIsTag { .. } => "field_is_tag",
            K::DuplicateTag { .. } => "duplicate_tag",
            K::NotRead { .. } | K::MemberNotRead { .. } => "declaration_not_read",
            K::DefaultNotValue { .. } => "field_default",
            K::Build { error, .. } => match error {
                BuildError::NotFieldType => "field_type",
                BuildError::DefaultNotValue => "field_default",
                BuildError::ColumnOutsideTable => "column_position",
                BuildError::NotVariant { .. } => "variant_declaration",
                _ => "declaration_argument",
            },
            K::Name { error } => match error {
                NameError::Column(_) => "column_name",
                NameError::Reserved(_) => "name_reserved",
                _ => "name_pattern",
            },
            K::ExtendsUnreadable { .. } => "extends_unknown",
            K::DefaultCall { .. } | K::DefaultUnheld { .. } => "default_invalid",
            K::LikeNotTable { .. } => "field_type",
            K::RequiredFieldForm { .. } => "required_field_form",
            K::DefaultNull { .. } => "default_null",
            K::Argument { refusal, .. } => refusal.code(),
        }
    }

    /// The sentence of the problem in the syntax `s`. Every variant writes
    /// the host-neutral sentence; `ParamHostDefault` names the language of
    /// the default's host, `ExpressionTooDeep` writes the functions of any
    /// count of operands in `s`'s spelling, and `Build` writes R8's
    /// functions and values in `s`.
    pub(crate) fn sentence(&self, s: &dyn Syntax) -> String {
        use DeclErrorKind as K;
        match self {
            K::NameHostKeyword { item, name } => format!(
                "the {0} name `{name}` must not be a reserved word of Rust, Python, or JavaScript, since the {0}'s name is a class name there; choose another name",
                item.noun()
            ),
            K::Duplicate { item, name } => format!("duplicate {} `{name}`", item.noun()),
            K::VersionZero => "`version` must be at least 1".to_string(),
            K::ComputedCycle { field } => format!(
                "`compute` of field `{field}` must not read `{field}`, also through another computed field; give one of the fields a value"
            ),
            K::ResolvePosition { field, column } => format!(
                "{} `{field}` must have no `compute` and no `context`, which a field of a struct takes",
                if *column { "column" } else { "field" }
            ),
            K::ResolveOption { field } => format!(
                "field `{field}` has a fill policy, which applies to an absent value: declare an atomic type with `allow_missing = TRUE`, and another type as `optional()` of it"
            ),
            K::HostResolve { field } => format!(
                "field `{field}` holds an R value, which is filled from a context; use context = TRUE or none"
            ),
            K::UnitBlank { field } => format!(
                "the unit of field `{field}` must not be empty or begin or end with a space; leave `unit` out for a field without a unit"
            ),
            K::ExtensionNamespace { key } => format!(
                "the name of extension `{key}` must have the form `namespace:name`, such as `lab:{}`",
                if key.contains([':', ' ']) { "name" } else { key }
            ),
            K::BoundsInverted(b) => {
                let (of, lo, hi) = match b {
                    Bounds::Integer(lo, hi) => ("", lo.to_string(), hi.to_string()),
                    Bounds::Double(lo, hi) => ("", lo.to_string(), hi.to_string()),
                    Bounds::Length(lo, hi) => ("_length", lo.to_string(), hi.to_string()),
                };
                format!(
                    "`min{of}` must be at most `max{of}`: `min{of}` is {lo}, and `max{of}` is {hi}"
                )
            }
            K::BoundNotFinite { bound } => format!("{bound} must be a finite number"),
            K::ValueNotFinite { index } => {
                format!("item {} of `values` must be a finite number", index + 1)
            }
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
            K::FileType(fault) => fault.sentence(s),
            K::MatrixElement { ty } if super::check::is_position(ty) => {
                format!("a matrix or array must not have elements of the type {POSITION_COLUMN}")
            }
            K::MatrixElement { ty } => format!(
                "the elements of a matrix or an array must have an atomic type, such as {}{}",
                s.function("R8::double"),
                not_type(ty, s)
            ),
            K::HostOutsideOption {
                name,
                ty,
                nested: false,
            } => format!(
                "the field `{name}` must be declared as `optional({ty})`, because JSON holds no such object: {} writes `null`, and the field is `{}` in a value read from it",
                s.function("R8::to_json"),
                absent(s)
            ),
            K::HostOutsideOption { name, ty, .. } => {
                let of = match name.as_str() {
                    "" => "the return type".to_string(),
                    n => format!("the type of `{n}`"),
                };
                format!(
                    "{of} must not hold `{ty}` inside another type; a field takes `optional({ty})`, and a parameter `{ty}`"
                )
            }
            K::FieldTableSensitive {
                field,
                column,
                of,
                matrix,
            } => {
                use crate::diagnostic::call;
                let (noun, stored, constructor) = if *matrix {
                    ("matrix", "matrix", "R8::matrix")
                } else {
                    ("table", "data frame", "R8::table")
                };
                let whole = call::call(
                    "R8::field",
                    &[
                        ("", call::call(constructor, &[("", call::elided())])),
                        ("sensitive", call::logical(true)),
                    ],
                );
                let whole = s.call(&whole);
                let new_table_type = s.function("R8::new_table_type");
                match of {
                    None => format!(
                        "the column `{column}` of the field `{field}` must not be sensitive, since `{field}` stores a {stored}, which prints every value, those of a sensitive column too; give the table type a name with {new_table_type} and declare the field with it, or mark the whole field, `{whole}`"
                    ),
                    // A matrix type has no name of its own, and no other form.
                    Some(of) => format!(
                        "the field `{field}` must be sensitive as a whole, since it stores a {noun} of `{of}`, whose field `{column}` is sensitive, and a {stored} prints every value; write `{whole}`{}",
                        if *matrix {
                            String::new()
                        } else {
                            format!(", or declare the field with a table type of {new_table_type}")
                        }
                    ),
                }
            }
            K::OptionOption => {
                let option = s.function("R8::option");
                let null = absent(s);
                format!("{option} must not hold {option}, since `{null}` would have two meanings; write {option} once")
            }
            K::OptionalMisplaced { inner, place } => optional_misplaced(inner, place, s),
            K::SparseElement { ty } => format!(
                "the elements of a sparse matrix must be of {} or {}{}",
                s.function("R8::double"),
                s.function("R8::logical"),
                not_type(ty, s)
            ),
            K::DynDispatch { r#trait, arity } => format!(
                "`{trait}` dispatches on {arity} parameters; `type_dyn()` takes a trait that dispatches on one"
            ),
            K::PatternInvalid { why } => format!("pattern does not compile: {why}"),
            K::ColumnsOfType { param, target } => format!(
                "parameter `{param}` names columns of `{target}`, and is of a string or a vector of strings"
            ),
            K::ColumnsOfTarget { param, target } => format!(
                "`{target}`, whose columns parameter `{param}` names, is an earlier parameter of a table type or of `dyn(R8::Table)`, or an earlier dispatched one without a type"
            ),
            K::ParamName { name } => format!("`{name}` is not a syntactic R name"),
            K::ParamNameResult => {
                "`.result` is reserved: it names the function's value in `ensures`".to_string()
            }
            K::EnsuresReturnType { of } => format!(
                "`{of}` has `ensures` and no `return_type`; a guarantee reads a value of a declared type"
            ),
            K::EnsuresMethod { method } => format!(
                "method `{method}` has `ensures`, which a call of a method does not check; state the guarantee on a typed function"
            ),
            K::EnsuresResult { id } => format!(
                "{} does not read `.result`; a condition on the arguments alone is one of `rules`",
                guarantee(id)
            ),
            K::EnsuresArgument {
                id,
                part,
                ty,
                fields,
            } => format!(
                "{} reads the whole of {}, {}, which a call does not copy at its entry; it reads {}",
                guarantee(id),
                crate::message::in_backticks(&crate::rules::text::text_in(part, s)),
                ty.describe_in(s),
                if *fields {
                    "a declared field"
                } else {
                    "its sizes, its names, its column types, or a declared column"
                }
            ),
            K::EnsuresUndeclared { id, part, param } => format!(
                "{} reads {}, whose type `{param}` does not declare; declare the column in the parameter's type",
                guarantee(id),
                crate::message::in_backticks(&crate::rules::text::text_in(part, s)),
            ),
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
            K::ParamHostDefault {
                param,
                host,
                text,
                ty,
            } => host_default(param, host, text, ty, s),
            K::OptionDefault {
                name,
                inner,
                missing,
            } => {
                let text = |ty: &FieldType| match s.has_type_text() {
                    true => super::type_text::print(ty),
                    false => written(ty).map(|t| s.call(&t)),
                };
                let option = match s.has_type_text() {
                    true => (text(inner)).map_or("an option".into(), |t| format!("`optional({t})`")),
                    false => option_of(inner, s),
                };
                let kept = match missing {
                    true => &FieldType::AllowMissing {
                        inner: inner.clone(),
                    },
                    false => &**inner,
                };
                let (is, write) = match text(kept) {
                    Some(t) => (option, format!("the type as `{t}`")),
                    None => ("an option".into(), format!("the type without {option}")),
                };
                let leave = match s.has_type_text() {
                    true => "leave the default out",
                    false => "leave `default` out",
                };
                format!(
                    "the default of `{name}` must be `{}`, because its type is {is}; {leave}, or write {write} to keep the default",
                    absent(s)
                )
            }
            K::ColumnDefault { column } => format!(
                "column `{column}` must have no default; leave `default` out, and give the column when the table is built"
            ),
            K::TableColumn { column, ty } if super::check::is_position(ty) => {
                format!("column `{column}` must not have the type {POSITION_COLUMN}")
            }
            // For `optional()` of a factor type, with the factor type of
            // `allow_missing = TRUE` that declares such a column.
            K::TableColumn { column, ty } => format!(
                "{}{}",
                column_types(Some(column), type_text(ty, s).as_deref(), s),
                crate::diagnostic::facts::column_type_suggestion(ty, s)
                    .map_or_else(String::new, |x| format!("; {}", x.text(s)))
            ),
            K::ColumnType { position: true } => {
                format!("a column must not have the type {POSITION_COLUMN}")
            }
            K::ColumnType { position: false } => column_types(None, None, s),
            K::DuplicateNewtype { of } => {
                format!("two variants must not have the same `of`, `{of}`: a value would not name its variant")
            }
            K::NewtypeFieldIsTag { of, tag } => format!(
                "the struct `{of}` must not have a field named `{tag}`, because a JSON document of the enum gives the variant's name under `{tag}`; rename the field, or give another name in `tag =`"
            ),
            K::VariantFieldIsTag { tag, variant } => format!(
                "field `{tag}` of variant `{variant}` must have another name, because a JSON document of the enum gives the variant's name under `{tag}`; rename the field, or give another name in `tag =`"
            ),
            K::RequiredFieldIsTag { tag } => format!(
                "required field `{tag}` must have another name, because the trait's tag is `{tag}`; rename the field, or set `tag =`"
            ),
            K::NewtypeNotStruct { of, table } => format!(
                "`of` must be a struct type, not the {} `{of}`",
                if *table { "table type" } else { "enum" }
            ),
            K::NewtypeUnknown { of, namespace } => {
                format!("`{of}` is not declared in namespace `{namespace}`")
            }
            K::DuplicateFunction { name, namespace } => format!(
                "`{name}` names another function, a workflow, a type, a trait, or a generic of namespace `{namespace}`"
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
            K::NameReserved { r#enum, variant } if variant == VALUE_VARIANT => format!(
                "the variant name `{VALUE_VARIANT}` must be another name, because `{enum}.{VALUE_VARIANT}` is the type of the enum's values in Python"
            ),
            K::NameReserved { r#enum, .. } => format!(
                "the variant name `{RESERVED_VARIANT}` must be another name, because `{enum}@{RESERVED_VARIANT}()` is the enum's own function, which makes a value of the enum from another value"
            ),
            K::TooDeep => format!(
                "a field type must nest at most {} levels deep",
                crate::message::group_digits(u64::from(MAX_NESTING))
            ),
            K::ExpressionTooDeep => {
                use crate::ir::Operator as O;
                use crate::rules::spelling::Form;
                let f = |op| format!("{}(...)", s.spelling(op, Form::Function).unwrap_or("?"));
                format!(
                    "an expression must nest at most {} levels, a call, an array, and a value one level each; {}, {}, {}, and {} take any count of operands in one level",
                    crate::message::group_digits(u64::from(crate::rules::MAX_EXPRESSION_DEPTH)),
                    f(O::And),
                    f(O::Or),
                    f(O::Add),
                    f(O::Mul)
                )
            }
            K::DuplicateRuleId { id } => format!("each rule must have an ID of its own; `{id}` is the ID of an earlier rule"),
            K::RuleRepeated => "each rule must be given once; the rule repeats an earlier one".to_string(),
            K::RuleDescriptionEmpty => "the rule's description is blank".to_string(),
            K::ParamDefault { param } => {
                format!("the default of parameter `{param}` is given with its type")
            }
            K::DefaultInvalid { name, error } => {
                refused_value(&format!("the default of `{name}`"), name, error, s)
            }
            K::ExtensionValueInvalid { key, error } => {
                refused_value(&format!("the value of extension `{key}`"), key, error, s)
            }
            K::WorkflowConstant { param, error } => {
                refused_value(&format!("the constant for `{param}`"), param, error, s)
            }
            K::WorkflowBody(fault) => fault.sentence(s),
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
            K::ImplSealed { namespace, tuple } => format!(
                "`{}` is implemented by R8 alone, for every table type through `{}`; this impl of the namespace `{namespace}` is for ({})",
                super::dispatch::TABLE,
                super::dispatch::RAVEN,
                tuple_text(tuple)
            ),
            K::ImplOrphan {
                r#trait,
                namespace,
                tuple,
            } => format!(
                "an impl of `{trait}` outside its namespace names a type of the declaring namespace `{namespace}` in one of its positions, after types only (Rust's orphan rule); this impl is for ({})",
                tuple_text(tuple)
            ),
            K::RequiredFieldTarget { r#trait, target } => format!(
                "`{trait}` requires fields, which a struct holds; its impl for {target} names no struct"
            ),
            K::RequiredFieldMissing {
                r#trait,
                field,
                target,
            } => format!("`{trait}` requires the field `{field}`, which `{target}` does not have"),
            K::RequiredFieldType {
                r#trait,
                field,
                target,
            } => format!(
                "`{trait}` requires the field `{field}` of a type that fits the required one; the field of `{target}` is of another type"
            ),
            K::ImplParamType {
                param,
                r#trait,
                method,
                position,
            } => format!("the parameter `{param}` of `{trait}@{method}` admits no value of {position}"),
            K::ReturnTypeUnfit {
                method,
                r#trait,
                target,
                why,
            } => format!(
                "the method `{method}` of the impl of `{trait}` for {target} declares a return type; `{trait}@{method}` {}",
                why.clause()
            ),
            K::ImplArity {
                r#trait,
                given,
                arity,
                type_params,
            } => format!(
                "an impl of `{trait}` gives {given} types after its target; the trait dispatches on {arity} parameters and has {type_params} type parameters"
            ),
            K::ImplAllAny { r#trait } => {
                format!("an impl of `{trait}` names a type in at least one position")
            }
            K::ImplTypeParam { r#trait } => {
                format!("a type parameter of `{trait}` is a type or a class, not any")
            }
            K::DuplicateImpl {
                r#trait,
                tuple,
                namespace,
            } => format!(
                "the impl of `{trait}` for ({}) is also declared in the namespace `{namespace}`; a trait has one impl per tuple of types",
                tuple_text(tuple)
            ),
            K::ConflictingImpls {
                r#trait,
                class,
                package,
                held,
            } => {
                let of = |p: &str| match p {
                    "" => "without a package".to_string(),
                    p => format!("of the package `{p}`"),
                };
                format!(
                    "`{trait}` has an impl for the class `{class}` {}, and an object does not state the package of its class: a call cannot tell it from the class `{class}` {}",
                    of(held),
                    of(package)
                )
            }
            K::FieldInherited { field, parent } => format!(
                "`fields` must leave out `{field}`, which `{parent}` gives; change its default with `defaults = list({field} = ...)`"
            ),
            K::DefaultNamedTwice { field } => format!("`{field}` is named twice"),
            K::ExtendsOrder(cause) => match cause {
                OrderCause::ChildField { field } => {
                    format!("field `{field}` of a child declaration is its own")
                }
                OrderCause::ChildRule { index } => {
                    let rule = crate::problem::Ordinal(*index as u64 + 1);
                    format!("rule {rule} of a child declaration is its own")
                }
                OrderCause::NoParent { name, what } => {
                    format!("`{name}` extends no struct; its {what} are its own")
                }
                OrderCause::AfterOwn { name, what } => {
                    format!("the inherited {what} of `{name}` precede its own")
                }
            },
            K::RuleInherited { id, parent } => format!(
                "the rule ID `{id}` must be another one, because `{parent}`, which this type extends, has a rule of that ID, and its rules hold here too"
            ),
            K::InheritedUnknown {
                field,
                parent,
                fields,
            } => format!(
                "`defaults` must {}",
                match fields.as_slice() {
                    [] => format!("be left out, because `{parent}` has no fields"),
                    fields => {
                        let names: Vec<_> = fields.iter().map(|f| format!("`{f}`")).collect();
                        let names = crate::problem::or_list(&names);
                        format!("name fields of `{parent}`, {names}, not `{field}`")
                    }
                }
            ),
            K::DefaultRemoved { field, missing } => format!(
                "the default of the inherited field `{field}` must be {}, not `{}`: a child changes a default and does not remove it",
                if *missing {
                    format!("`{}` or another value of its type", s.missing_code())
                } else {
                    "a value of its type".to_string()
                },
                absent(s)
            ),
            K::ExtendsNotStruct { parent, table } => format!(
                "`{parent}` is {}; `extends` names a struct",
                if *table { "a table" } else { "an enum" }
            ),
            K::ExtendsUnknown { parent, name } => match name {
                Some(name) => format!(
                    "`{parent}` is not a registered type; declare it, or load the package that declares it, before `{name}`"
                ),
                None => format!("`{parent}` is not a registered type"),
            },
            K::ExtendsUnreadable { error } => error.to_string(),
            K::ExtendsCycle { name, parent } => {
                format!("`{name}` extends `{parent}`, which extends `{name}`")
            }
            K::ExtendsStale { name, parent } => format!(
                "{}; reinstall the package that declares `{name}`",
                StaleNames {
                    type_name: name,
                    changed: parent,
                    through: &[],
                }
                .fact()
            ),
            K::ExtendsFieldChanged { name, parent } => format!(
                "the inherited fields of `{name}` differ from the fields of `{parent}`; a child changes an inherited field's default, description, or `sensitive` only"
            ),
            K::ExtendsRuleChanged { name, parent } => format!(
                "the inherited rules of `{name}` differ from the rules of `{parent}`; a child adds rules and changes none"
            ),
            K::DefaultRecursive { field, name } => format!(
                "the default of `{field}` holds a value of `{name}` that leaves `{field}` to its default, without end; give it in the default, or declare the field without one"
            ),
            K::DefaultViolatesRule { violation, of } => {
                default_violation(&violation.text(s), &violation.read, of)
            }
            K::TagWithoutMember { r#trait, target } => format!(
                "the impl of `{trait}` for `{target}` gives a tag value, but `{trait}` has no tag member"
            ),
            K::TagValueInvalid { value, target } => format!(
                "tag value `{value}` of `{target}` is not a name: a letter, then letters, digits, and underscores"
            ),
            K::ImplementorFieldIsTag {
                ty,
                member,
                tag,
                r#trait,
            } => format!(
                "`{ty}` has {member} named `{tag}`, the tag member of `{trait}`, which a `type_dyn({trait})` value would write twice"
            ),
            K::DuplicateTag {
                ty,
                other,
                value,
                r#trait,
            } => format!(
                "`{ty}` and `{other}` write the tag value `{value}` for `{trait}`; give one of them another `tag_value`"
            ),
            K::TableRuleRepeated { id } => match id {
                Some(id) => format!(
                    "the rule ID `{id}` must be another one, because the table's type has a rule of that ID; choose another ID"
                ),
                None => "the rule must be left out: the table's type has it already".to_string(),
            },
            K::NotRead { why } => format!("the declaration does not read: {why}"),
            K::MemberNotRead { why } => why.clone(),
            K::Build { error, given } => build_sentence(error, None, given.as_ref(), s),
            K::DefaultNotValue { name, ty, given } => format!(
                "the default of `{name}` must be a value of `{ty}`{}",
                not_given(given.as_ref(), s)
            ),
            K::Name { error } => name_sentence(error, "name"),
            K::DefaultCall {
                name,
                is_directory,
                fault,
            } => fault.sentence(name, *is_directory, s),
            K::DefaultUnheld {
                name,
                site,
                ty,
                option,
                whole,
            } => unheld_default(name, *site, ty, *option, *whole, s),
            K::LikeNotTable { given } => {
                let takes = "`like` takes a table type";
                match given {
                    LikeGiven::FieldType => format!("the field type is not a table; {takes}"),
                    LikeGiven::Type(q) => format!("`{q}` is not a table type; {takes}"),
                    LikeGiven::Other => takes.to_string(),
                }
            }
            K::RequiredFieldForm { field } => format!(
                "required field `{field}` has a type and a description; its default, fill policy, sensitivity, unit, and extensions belong to a struct's field"
            ),
            K::DefaultNull {
                param,
                missing,
                whole,
            } => {
                let write = match whole {
                    Some(t) => format!(", or write the type as {}", option_of(t, s)),
                    None if *missing => format!(", or write `{}`", s.missing_code()),
                    None => String::new(),
                };
                format!(
                    "the default of `{param}` must be a value of its type, not `{}`; leave `default` out{write}",
                    absent(s)
                )
            }
            K::Argument { refusal, .. } => refusal.text(s),
        }
    }
}

/// The end of a sentence that states what a declaration was given: `, not 1`;
/// a function that builds a type, whose call the host gives as the text, ends
/// in the call to write.
fn not_given(given: Option<&Received>, s: &dyn Syntax) -> String {
    given.map_or_else(String::new, |r| match (&r.object, &r.text) {
        (Object::Function, Some(call)) => format!(", not a function; write `{call}`"),
        _ => format!(", not {}", r.words(s)),
    })
}

/// `(mistake, what) -> sentence`: the sentence of a name of a declaration that
/// is outside the grammar of its names; `what` it names, such as `field name`.
pub(crate) fn name_sentence(error: &NameError, what: &str) -> String {
    match error {
        NameError::Pattern(n) => {
            format!("the {what} `{n}` must be a letter followed by letters, digits, or underscores")
        }
        NameError::Reserved(n) => {
            format!("the {what} `{n}` must not be a reserved word of R or Rust")
        }
        error => error.to_string(),
    }
}

/// `(mistake, member, object, syntax) -> sentence`: the sentence of a member of
/// a declaration that does not build: of the member `of`, such as
/// `` field `a` ``, where the problem names it, and that was `given`.
pub(crate) fn build_sentence(
    error: &BuildError,
    of: Option<&str>,
    given: Option<&Received>,
    s: &dyn Syntax,
) -> String {
    let not = not_given(given, s);
    match (error, of) {
        (BuildError::NotFieldType, Some(of)) => format!(
            "{of} must have a field type, such as {}, or an R8 type{not}",
            s.function("R8::double")
        ),
        (BuildError::ColumnOutsideTable, Some(of)) => format!(
            "{of} must be declared with {}, not {}, which declares a column of a table",
            s.function("R8::field"),
            s.function("R8::column")
        ),
        (BuildError::VariantOf, Some(of)) => {
            format!("`of` of {of} must be a struct type{not}")
        }
        (BuildError::NotVariant { name }, _) => {
            let variant = s.function("R8::variant");
            format!("variant `{name}` must be a call of {variant}, as in `{name} = {variant}`{not}")
        }
        _ => error.text(s),
    }
}

/// The guarantee of the ID `id` as the subject of a sentence.
fn guarantee(id: &Option<String>) -> String {
    match id {
        Some(id) => format!("guarantee `{id}`"),
        None => "the guarantee".to_string(),
    }
}

/// The host's value of an absent field: `NULL` in R, and `null` in the
/// host-neutral syntax.
fn absent(s: &dyn Syntax) -> String {
    s.shown(&crate::rules::Shown::Absent)
}

/// `T` -> its type as a declaration writes it, or `None` where the call is not
/// written in full ([`crate::diagnostic::call::suggested`]).
fn written(ty: &FieldType) -> Option<crate::diagnostic::call::CallExpr> {
    use crate::diagnostic::call;
    call::suggested(match ty {
        FieldType::Named { name } => call::type_object(&name.to_string()),
        t => call::field_type(t)?,
    })
}

/// `T` -> `optional(T)` in backticks, with `T` as a declaration writes it, or
/// in words where the call is not written in full
/// ([`crate::diagnostic::call::suggested`]).
fn option_of(ty: &FieldType, s: &dyn Syntax) -> String {
    use crate::diagnostic::call;
    written(ty)
        .and_then(|t| call::suggested(call::call("R8::option", &[("type", t)])))
        .map_or_else(
            || format!("an option, by `{}`", s.function("R8::option")),
            |c| format!("`{}`", s.call(&c)),
        )
}

/// The sentence of [`DeclErrorKind::OptionalMisplaced`]. A type that can admit a missing
/// value is given with it, and another type as it stands.
fn optional_misplaced(inner: &FieldType, place: &Placed, s: &dyn Syntax) -> String {
    let (of, part, parts) = match place {
        Placed::Cell(column) => (format!("the type of column `{column}`"), "a cell", "cells"),
        Placed::Element => (
            "the type of the elements".to_string(),
            "an element",
            "elements",
        ),
        Placed::MapValue => (
            "the type of the values of a map".to_string(),
            "a value of a map",
            "values",
        ),
    };
    let option = s.function("R8::option");
    let admits = inner.is_scalar() || inner.is_factor() || inner.admits_missing();
    let ty = crate::ir::build::with_missing(inner.clone(), admits);
    let fix = match written(&ty).map(|t| s.call(&t)) {
        Some(t) if admits => format!("write `{t}` to admit missing {parts}"),
        Some(t) => format!("write `{t}`"),
        None => format!("leave {option} out"),
    };
    format!("{of} must not be an option, because {part} is never absent; {fix}")
}

/// The end of a sentence that refuses the type `ty` of an element, as a
/// declaration writes it: `` , not `type_character()` ``; empty where its call
/// does not fit a message.
fn not_type(ty: &FieldType, s: &dyn Syntax) -> String {
    type_text(ty, s).map_or_else(String::new, |t| format!(", not `{t}`"))
}

/// The sentence of a rule that the defaults `of` violate: the violation's
/// `sentence`, then what fails, and the defaults to give the names `read`.
fn default_violation(sentence: &str, read: &[String], of: &DefaultsOf) -> String {
    let names: Vec<String> = read.iter().map(|n| format!("`{n}`")).collect();
    let names = crate::problem::series(&names, "and");
    match of {
        DefaultsOf::Struct {
            name,
            constructor,
            required,
        } => {
            let consequence = if read.is_empty() {
                format!("so every value of `{name}` fails")
            } else if !required {
                format!("so `{constructor}()` fails")
            } else {
                format!("so a value that leaves {names} to the defaults fails")
            };
            let fix = match read.len() {
                0 => String::new(),
                1 => format!("; give {names} a default that satisfies the rule"),
                _ => format!("; give {names} defaults that satisfy the rule"),
            };
            format!("{sentence}, {consequence}{fix}")
        }
        DefaultsOf::Call => {
            let consequence = if read.is_empty() {
                "so every call fails".to_string()
            } else {
                let defaults = if read.len() == 1 {
                    "a default that satisfies"
                } else {
                    "defaults that satisfy"
                };
                format!("so a call that omits {names} fails; give {names} {defaults} the rule")
            };
            format!("{sentence}, {consequence}")
        }
    }
}

/// The sentence of [`DeclErrorKind::ParamHostDefault`]: the default of the
/// parameter `param` of the type `ty`, written as the expression `text`.
fn host_default(param: &str, host: &str, text: &str, ty: &FieldType, s: &dyn Syntax) -> String {
    let (inner, option) = match ty {
        FieldType::Option { inner } | FieldType::AllowMissing { inner } => (&**inner, true),
        ty => (ty, false),
    };
    if let Some(ty) = unheld_type(inner) {
        return unheld_default(param, DefaultSite::Param, &ty, option, true, s);
    }
    if host == "r8" {
        return format!(
            "the default of parameter `{param}` must be a constant, such as `0.05` or `[1, 2]`, not `{text}`; give another value in the call"
        );
    }
    if host != "r" {
        return format!(
            "the default of parameter `{param}` must be a value of its type, not the expression `{text}`, written in {} `{host}`",
            crate::problem::Neutral.host(),
        );
    }
    let (call, body) = decided_in_r(param, text, ty);
    format!(
        "the default of parameter `{param}` must be a constant, such as 1 or c(1, 2), not the expression `{text}`; write `{call}`, and `{body}` in the body"
    )
}

/// `(parameter, expression, type) -> call of arg(), statement`: how a function
/// in R computes a default itself: the call that declares the parameter, and
/// the statement that replaces the absent value, or the missing one at a type
/// that admits it.
fn decided_in_r(param: &str, text: &str, ty: &FieldType) -> (&'static str, String) {
    let (call, is) = match ty {
        FieldType::Option { .. } => ("arg(type)", "is.null"),
        ty if ty.is_missing_whole() => ("arg(type, NA)", "is.na"),
        _ => ("arg(optional(type))", "is.null"),
    };
    (call, format!("if ({is}({param})) {param} <- {text}"))
}

/// `host's class -> its call`: the type `ty` as the declaration writes it, with
/// the package and the system that the class's name does not imply; empty for
/// another type.
pub(super) fn host_class_text(ty: &crate::ir::FieldType) -> String {
    use crate::ir::ClassSystem as C;
    let crate::ir::FieldType::HostClass {
        package,
        class,
        system,
        ..
    } = ty
    else {
        return String::new();
    };
    let quoted = crate::problem::neutral_string;
    let name = crate::ir::types::host_class_name(class, package);
    let mut text = format!("host_class({}", quoted(name));
    if !package.is_empty() {
        text += &format!(", package = {}", quoted(package));
    }
    if matches!(system, C::S4 | C::S7) {
        text += &format!(", system = {}", quoted(system.name()));
    }
    text + ")"
}

/// The call of the type `ty`, whose values no declaration holds, with its
/// arguments left out for a table and a sparse matrix; `None` for another type.
pub(super) fn unheld_type(ty: &FieldType) -> Option<String> {
    match ty {
        FieldType::HostClass { .. } => Some(host_class_text(ty)),
        FieldType::Table { .. } | FieldType::TableOf { .. } => Some("type_table(...)".into()),
        FieldType::SparseMatrix { .. } => Some("type_sparse_matrix(...)".into()),
        FieldType::File { .. } => Some("type_file(...)".into()),
        FieldType::Directory { .. } => Some("type_directory(...)".into()),
        _ => None,
    }
}

/// The type `ty` as a declaration writes it, where its call fits a message.
fn type_text(ty: &FieldType, s: &dyn Syntax) -> Option<String> {
    let optional = match ty {
        FieldType::Option { inner } | FieldType::AllowMissing { inner } => {
            unheld_type(inner).map(|t| format!("optional({t})"))
        }
        _ => None,
    };
    (unheld_type(ty).or(optional)).or_else(|| written(ty).map(|t| s.call(&t)))
}

/// The types that a column takes, each with an example: the requirement of
/// the column `name`, or of any column, which was given the type `given`.
fn column_types(name: Option<&str>, given: Option<&str>, s: &dyn Syntax) -> String {
    use crate::diagnostic::call::{CallExpr, call};
    let levels = CallExpr::Vector(vec!["a".into(), "b".into()]);
    format!(
        "{} must have an atomic type, such as {}, or a factor type, such as {}{}",
        name.map_or_else(|| "a column".to_string(), |n| format!("column `{n}`")),
        s.call(&call("R8::double", &[])),
        s.call(&call("R8::factor", &[("levels", levels)])),
        given.map_or_else(String::new, |t| format!(", not `{t}`"))
    )
}

/// Where a default is declared, which decides what its refusal names and when
/// the value is given in its place.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum DefaultSite {
    /// A field of a struct.
    Field,
    /// A field of a variant of an enum.
    Variant,
    /// An inherited field, whose default `defaults` changes.
    Inherited,
    /// A column of a table type.
    Column,
    /// A parameter of a function or a method.
    Param,
}

impl DefaultSite {
    /// The site of the default at the JSON Pointer `path` of a declaration.
    pub(crate) fn of(path: &str) -> DefaultSite {
        let within = |member: &str| path.split('/').any(|t| t == member);
        if within("params") {
            DefaultSite::Param
        } else if within("columns") {
            DefaultSite::Column
        } else if within("defaults") {
            DefaultSite::Inherited
        } else if within("variants") {
            DefaultSite::Variant
        } else {
            DefaultSite::Field
        }
    }
}

/// The sentence of [`DeclErrorKind::DefaultUnheld`]: the default to leave out,
/// and when the value is given in its place. An object of a host's class is of
/// an optional field alone (`host_outside_option`), and a column holds neither
/// type (`table_column`).
fn unheld_default(
    name: &str,
    site: DefaultSite,
    ty: &str,
    option: bool,
    whole: bool,
    s: &dyn Syntax,
) -> String {
    use DefaultSite as D;
    let host = ty.starts_with("host_class(");
    let what = match ty {
        _ if host => "object",
        "type_table(...)" => "table",
        "type_file(...)" => "file",
        "type_directory(...)" => "directory",
        _ => "sparse matrix",
    };
    let ty = match ty {
        "type_table(...)" if s.has_type_text() => "table",
        "type_file(...)" if s.has_type_text() => "File",
        "type_directory(...)" if s.has_type_text() => "Directory",
        _ => ty,
    };
    if site == D::Column && whole {
        return column_types(Some(name), Some(ty), s);
    }
    let leave = match site {
        D::Inherited => format!("leave `{name}` out of `defaults`"),
        D::Param => "leave the default out".to_string(),
        _ => "leave `default` out".to_string(),
    };
    let give = match site {
        D::Field | D::Inherited => "when the struct is built",
        D::Variant => "when the variant is built",
        D::Column => "when the table is built",
        D::Param => "when the function is called",
    };
    let then = format!("{leave}, and give the {what} {give}");
    if !whole {
        let part = if host {
            format!("object of `{ty}`")
        } else {
            what.to_string()
        };
        return format!("the default of `{name}` must hold no {part}; {then}");
    }
    let item = if site == D::Param {
        "parameter"
    } else {
        "field"
    };
    let null = s.shown(&crate::rules::Shown::Absent);
    if option {
        return format!(
            "the {item} `{name}` must have no default other than `{null}`, because its type is `optional({ty})`; {then}"
        );
    }
    let because = format!("the {item} `{name}` must have no default, because its type is `{ty}`");
    match site {
        D::Field | D::Variant if host => {
            format!("{because}; declare it as `optional({ty})`, {then}")
        }
        D::Field | D::Variant | D::Param => {
            format!(
                "{because}; {then}, or declare it as `optional({ty})`, whose default is `{null}`"
            )
        }
        _ => format!("{because}; {then}"),
    }
}

/// `(segments, name, syntax) -> segments`: the path of a part of the value
/// `name`, from the value, as [`refused_value`] writes it. R's `[[` reads an
/// element of a vector and of a list alike, so each part is a subscript in R,
/// and a part that R writes as a call, such as the levels, is one of the
/// value's name: `levels(v)[[2]]`.
fn part_of_value(segments: &[Segment], name: &str, s: &dyn Syntax) -> Vec<Segment> {
    if s.notation() != Notation::R {
        return segments.to_vec();
    }
    let is_call = |p: &Segment| matches!(p, Segment::Form(f) if matches!(f.as_str(), "/levels" | "/shape" | "/name"));
    let of = (segments.iter().any(is_call)).then(|| Segment::Field(name.to_string()));
    let parts = segments.iter().map(|part| match part {
        Segment::Field(k) | Segment::Column(k) => Segment::Key(k.clone(), None),
        Segment::Element(i, _) => Segment::Element(*i, Held::Boxed),
        part => part.clone(),
    });
    of.into_iter().chain(parts).collect()
}

/// `(of, name, error, syntax) -> sentence`: the problem `error` of a value that
/// a declaration states, `of` (``the default of `v` ``), whose name is `name`.
/// The subject is the value, or the part of it that the problem is of, by its
/// access in the syntax `s`: ``element `[[2]]` of the default of `v` `` in R, and
/// a JSON Pointer from the value in the host-neutral syntax. A requirement
/// reads `{subject} must {requirement}, not {found}`, and then what the user
/// can do; a fact that states no requirement reads
/// `{subject} is invalid: {fact}`.
fn refused_value(of: &str, name: &str, error: &ValueError, s: &dyn Syntax) -> String {
    let at = part_of_value(&error.segments, name, s);
    let subject = |at: &[Segment]| match crate::diagnostic::problems::host_path(at, s) {
        Some(p) if matches!(at.last(), Some(Segment::Form(_))) => format!("{p} of {of}"),
        Some(p) => format!("element {p} of {of}"),
        None => of.to_string(),
    };
    let Some(problem) = &error.problem else {
        return format!("{} is invalid: {}", subject(&at), error.message);
    };
    // The value that holds the part, for a requirement of its parts together:
    // the segments before the part, and before the form that lists it.
    let holder = || {
        let segments = &error.segments;
        let form = |p: &Segment| matches!(p, Segment::Form(f) if f != "/name");
        let last = segments.len().saturating_sub(match segments.last() {
            Some(Segment::Form(_)) => 2,
            _ => 1,
        });
        let end = segments.iter().position(form).unwrap_or(last);
        subject(&part_of_value(&segments[..end], name, s))
    };
    let of_form = |f: &str| (error.segments.iter()).any(|p| *p == Segment::Form(f.to_string()));
    let found = error.found.as_ref().filter(|f| !s.hides(f));
    let near = error.nearest_shown(s);
    let action =
        (error.suggestion.as_ref()).map_or_else(String::new, |a| format!("; {}", a.text(s)));
    match problem {
        Problem::RepeatedValue => {
            let again = crate::diagnostic::problems::host_path(&at, s)
                .map_or_else(String::new, |p| format!(", first again at {p}"));
            let fact = crate::problem::repeated_value_text(found, s);
            return format!("{} must hold each value once; {fact}{again}", holder());
        }
        Problem::Repeats { first } => {
            let must = match (of_form("/name"), of_form("/levels")) {
                (true, _) => "have distinct names",
                (_, true) => "have distinct levels",
                _ => "hold each value once",
            };
            let (again, first) = (s.path(&at), s.path(&part_of_value(first, name, s)));
            return format!("{} must {must}; {again} repeats {first}", holder());
        }
        // The empty name is of the map that holds it, where the problem names
        // the entry.
        Problem::NonEmptyKey => {
            let map = match error.segments.last() {
                Some(Segment::Key(k, _)) if k.is_empty() => holder(),
                Some(Segment::Form(_)) => holder(),
                _ => subject(&at),
            };
            return format!("{map} must have a name for every element");
        }
        Problem::Attributes(found) | Problem::ValueAttributes { found, .. } => {
            let given = crate::problem::attributes_phrase(&found.attributes, s);
            let subject = subject(&at);
            return format!(
                "{subject} must not have {given}, which its type does not hold{action}"
            );
        }
        Problem::ReservedName { name } => {
            let what = match s.notation() {
                Notation::R => "list",
                _ => "map",
            };
            return format!(
                "{} must not be a {what} whose only name is `{name}`, which R8 keeps for its own use when it writes JSON; give the element another name",
                subject(&at)
            );
        }
        // The entry of a map of declared keys is the place, and the map itself
        // that of a free-form value.
        Problem::Quoted { text, withheld } if error.code == "duplicate_key" => {
            let text = crate::problem::quoted(text, withheld, s);
            let fact = text.split_once(';').map_or(text, |(fact, _)| fact);
            let map = if text.contains("keys of a map") {
                holder()
            } else {
                subject(&at)
            };
            return format!("{map} must have distinct names; {fact}");
        }
        Problem::Text(t) if error.code == "dimension_mismatch" => {
            if let Some((_, must)) = t.split_once(" must have ") {
                return format!("{} must have {must}", holder());
            }
        }
        _ => {}
    }
    let Some(requirement) = problem.requirement(s) else {
        let sentence = |at: &[Segment]| {
            let text = problem.sentence(at, found, near, error.suggestion.as_ref(), s);
            text.trim_end_matches('.').to_string()
        };
        // A problem of the value's form is a text of its own.
        return match sentence(&[]).strip_prefix("The value: ") {
            Some(text) => format!("{} is invalid: {text}", subject(&at)),
            None => format!("{of} is invalid: {}", sentence(&at)),
        };
    };
    let subject = subject(&at);
    let not = found.map_or_else(String::new, |f| format!(", not {}", s.shown(f)));
    let remedy = match problem {
        Problem::SemiStructured { vector: true, .. } => {
            format!("; {}", HostAction::VectorAsList { path: at }.text(s))
        }
        Problem::IntegerRange {
            semi_structured: true,
        } => {
            format!("; {}", HostAction::IntegerAsDouble { path: at }.text(s))
        }
        p => p.remedy(near, s),
    };
    format!("{subject} must {requirement}{not}{remedy}{action}")
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::name::QualifiedName;
    use crate::problem::Neutral;

    /// The refusal of a value states the requirement, the place of the part
    /// in the host's syntax, and the value found, then what the user can do; a
    /// fact without a requirement reads "is invalid".
    #[test]
    fn a_refused_value_states_its_requirement_its_place_and_what_was_given() {
        use crate::problem::{Lit, RSyntax};
        use crate::rules::Shown;
        let one = || vec![Segment::Element(1, Held::Unboxed)];
        let key = || vec![Segment::Key("high".into(), None)];
        let forms = |vector| Problem::SemiStructured {
            forms: "a list".into(),
            vector,
        };
        let inf = || Some(Shown::Kind("Inf".into()));
        let two = || Some(Shown::Kind("a vector of 2 numbers".into()));
        let zero = || Some(Shown::Number("0".into()));
        let least = || Problem::AtLeast(Lit::Num(1.0));
        let level = || Problem::OneOf {
            values: vec![Lit::Str("a".into()), Lit::Str("c".into())],
            total: 2,
        };
        let cases = [
            (least(), vec![], zero(), "it must be at least 1, not 0"),
            (
                least(),
                one(),
                zero(),
                "element `[[2]]` of it must be at least 1, not 0",
            ),
            (
                Problem::RepeatedValue,
                one(),
                zero(),
                "it must hold each value once; 0 appears more than once, first again at `[[2]]`",
            ),
            (forms(false), vec![], inf(), "it must be a list, not Inf"),
            (
                forms(false),
                key(),
                inf(),
                "element `[[\"high\"]]` of it must be a list, not Inf",
            ),
            (
                forms(true),
                key(),
                two(),
                "element `[[\"high\"]]` of it must be a list, not a vector of 2 numbers; give `[[\"high\"]]` as a list of its items, with `as.list()`",
            ),
            (
                level(),
                vec![
                    Segment::Form("/levels".into()),
                    Segment::Element(0, Held::Unboxed),
                ],
                Some(Shown::string("b")),
                "element `levels(v)[[1]]` of it must be one of \"a\" or \"c\", not \"b\"; the nearest value is \"a\"",
            ),
            (
                Problem::Text("the enum declares no variant `z`".into()),
                vec![Segment::Field("k".into())],
                None,
                "element `[[\"k\"]]` of it is invalid: the enum declares no variant `z`",
            ),
        ];
        for (problem, segments, found, text) in cases {
            let nearest = matches!(problem, Problem::OneOf { .. }).then(|| "a".to_string());
            let e = ValueError {
                segments,
                problem: Some(problem),
                found,
                nearest,
                ..Default::default()
            };
            assert_eq!(refused_value("it", "v", &e, &RSyntax), text);
        }
        let e = ValueError {
            segments: one(),
            problem: Some(least()),
            found: zero(),
            ..Default::default()
        };
        assert_eq!(
            refused_value("it", "v", &e, &Neutral),
            "element `/1` of it must be at least 1, not 0"
        );
    }

    /// A default at an option of a type other than a scalar names the member
    /// and the two ways out, in the host's words, and an inner type that a
    /// sentence does not write in full by the constructor to leave out.
    #[test]
    fn a_default_of_an_option_names_the_two_ways_out() {
        use crate::problem::RSyntax;
        let kind = |inner| DeclErrorKind::OptionDefault {
            name: "w".to_string(),
            inner: Box::new(inner),
            missing: false,
        };
        let doubles: FieldType =
            serde_json::from_str(r#"{"kind": "vec", "element": {"kind": "double"}}"#).unwrap();
        assert_eq!(
            kind(doubles.clone()).sentence(&RSyntax),
            "the default of `w` must be `NULL`, because its type is `optional(type_vec(type_double()))`; leave `default` out, or write the type as `type_vec(type_double())` to keep the default"
        );
        assert_eq!(
            kind(doubles).sentence(&Neutral),
            "the default of `w` must be `null`, because its type is `option(vec(double()))`; leave `default` out, or write the type as `vec(double())` to keep the default"
        );
    }

    /// Each kind of the IR's other modules gives its code and the sentence
    /// that its site writes, word for word.
    #[test]
    fn the_kinds_of_the_other_modules_of_the_ir_state_their_sentences() {
        let violation = |index: usize, read: &[String]| {
            Box::new(crate::ir::lower::DefaultViolation {
                index,
                id: None,
                description: None,
                read: read.to_vec(),
                values: Vec::new(),
                failed: None,
            })
        };
        use DeclErrorKind as K;
        let named = |q: &str| TypeRef::Named {
            name: QualifiedName::parse(q).unwrap(),
        };
        let s = |x: &str| x.to_string();
        let read = |names: &[&str]| Box::new(crate::ir::build::path(names).unwrap());
        let cases: Vec<(K, &str, &str)> = vec![
            (
                K::ImplSealed {
                    namespace: s("pkg"),
                    tuple: vec![named("pkg::A")],
                },
                "impl_sealed",
                "`R8::Table` is implemented by R8 alone, for every table type through `R8::Raven`; this impl of the namespace `pkg` is for (pkg::A)",
            ),
            (
                K::ImplOrphan {
                    r#trait: s("lib::T"),
                    namespace: s("pkg"),
                    tuple: vec![named("lib::A"), TypeRef::Any],
                },
                "impl_orphan",
                "an impl of `lib::T` outside its namespace names a type of the declaring namespace `pkg` in one of its positions, after types only (Rust's orphan rule); this impl is for (lib::A, any)",
            ),
            (
                K::RequiredFieldTarget {
                    r#trait: s("pkg::T"),
                    target: TypeRef::Any,
                },
                "required_field_target",
                "`pkg::T` requires fields, which a struct holds; its impl for any names no struct",
            ),
            (
                K::RequiredFieldMissing {
                    r#trait: s("pkg::T"),
                    field: s("x"),
                    target: s("pkg::A"),
                },
                "required_field_missing",
                "`pkg::T` requires the field `x`, which `pkg::A` does not have",
            ),
            (
                K::RequiredFieldType {
                    r#trait: s("pkg::T"),
                    field: s("x"),
                    target: s("pkg::A"),
                },
                "required_field_type",
                "`pkg::T` requires the field `x` of a type that fits the required one; the field of `pkg::A` is of another type",
            ),
            (
                K::ImplParamType {
                    param: s("y"),
                    r#trait: s("pkg::T"),
                    method: s("f"),
                    position: named("pkg::B"),
                },
                "dispatch_param_type",
                "the parameter `y` of `pkg::T@f` admits no value of pkg::B",
            ),
            (
                K::ReturnTypeUnfit {
                    method: s("f"),
                    r#trait: s("pkg::T"),
                    target: named("pkg::A"),
                    why: Unfit::ReturnsSelf,
                },
                "return_type_unfit",
                "the method `f` of the impl of `pkg::T` for pkg::A declares a return type; `pkg::T@f` returns `Self`",
            ),
            (
                K::ImplArity {
                    r#trait: s("pkg::T"),
                    given: 0,
                    arity: 2,
                    type_params: 1,
                },
                "impl_arity",
                "an impl of `pkg::T` gives 0 types after its target; the trait dispatches on 2 parameters and has 1 type parameters",
            ),
            (
                K::ImplAllAny {
                    r#trait: s("pkg::T"),
                },
                "impl_all_any",
                "an impl of `pkg::T` names a type in at least one position",
            ),
            (
                K::ImplTypeParam {
                    r#trait: s("pkg::T"),
                },
                "impl_type_param",
                "a type parameter of `pkg::T` is a type or a class, not any",
            ),
            (
                K::DuplicateImpl {
                    r#trait: s("pkg::T"),
                    tuple: vec![named("pkg::A")],
                    namespace: s("other"),
                },
                "duplicate_impl",
                "the impl of `pkg::T` for (pkg::A) is also declared in the namespace `other`; a trait has one impl per tuple of types",
            ),
            (
                K::ConflictingImpls {
                    r#trait: s("pkg::T"),
                    class: s("Track"),
                    package: s("audio"),
                    held: s(""),
                },
                "conflicting_impls",
                "`pkg::T` has an impl for the class `Track` without a package, and an object does not state the package of its class: a call cannot tell it from the class `Track` of the package `audio`",
            ),
            (
                K::FieldInherited {
                    field: s("x"),
                    parent: s("pkg::P"),
                },
                "duplicate_field",
                "`fields` must leave out `x`, which `pkg::P` gives; change its default with `defaults = list(x = ...)`",
            ),
            (
                K::DefaultNamedTwice { field: s("x") },
                "duplicate_field",
                "`x` is named twice",
            ),
            (
                K::ExtendsOrder(OrderCause::ChildField { field: s("x") }),
                "extends_order",
                "field `x` of a child declaration is its own",
            ),
            (
                K::ExtendsOrder(OrderCause::ChildRule { index: 2 }),
                "extends_order",
                "rule 3 of a child declaration is its own",
            ),
            (
                K::ExtendsOrder(OrderCause::NoParent {
                    name: s("S"),
                    what: "rules",
                }),
                "extends_order",
                "`S` extends no struct; its rules are its own",
            ),
            (
                K::ExtendsOrder(OrderCause::AfterOwn {
                    name: s("S"),
                    what: "fields",
                }),
                "extends_order",
                "the inherited fields of `S` precede its own",
            ),
            (
                K::RuleInherited {
                    id: s("R"),
                    parent: s("pkg::P"),
                },
                "duplicate_rule",
                "the rule ID `R` must be another one, because `pkg::P`, which this type extends, has a rule of that ID, and its rules hold here too",
            ),
            (
                K::InheritedUnknown {
                    field: s("z"),
                    parent: s("pkg::P"),
                    fields: vec![s("x"), s("y")],
                },
                "inherited_unknown",
                "`defaults` must name fields of `pkg::P`, `x` or `y`, not `z`",
            ),
            (
                K::InheritedUnknown {
                    field: s("z"),
                    parent: s("pkg::P"),
                    fields: vec![],
                },
                "inherited_unknown",
                "`defaults` must be left out, because `pkg::P` has no fields",
            ),
            (
                K::ParamNameResult,
                "param_name_result",
                "`.result` is reserved: it names the function's value in `ensures`",
            ),
            (
                K::EnsuresReturnType { of: s("f") },
                "ensures_return_type",
                "`f` has `ensures` and no `return_type`; a guarantee reads a value of a declared type",
            ),
            (
                K::EnsuresMethod {
                    method: s("scaled"),
                },
                "ensures_method",
                "method `scaled` has `ensures`, which a call of a method does not check; state the guarantee on a typed function",
            ),
            (
                K::EnsuresResult {
                    id: Some(s("ROWS")),
                },
                "ensures_result",
                "guarantee `ROWS` does not read `.result`; a condition on the arguments alone is one of `rules`",
            ),
            (
                K::EnsuresArgument {
                    id: Some(s("ROWS")),
                    part: read(&["x"]),
                    ty: Box::new(crate::rules::Ty::Table {
                        columns: Box::default(),
                        open: true,
                    }),
                    fields: false,
                },
                "ensures_argument",
                "guarantee `ROWS` reads the whole of `x`, a table, which a call does not copy at its entry; it reads its sizes, its names, its column types, or a declared column",
            ),
            (
                K::EnsuresArgument {
                    id: None,
                    part: read(&["x", "fit"]),
                    ty: Box::new(crate::rules::Ty::Named(
                        crate::name::QualifiedName::parse("p::Fit").unwrap(),
                    )),
                    fields: true,
                },
                "ensures_argument",
                "the guarantee reads the whole of `x.fit`, a `p::Fit`, which a call does not copy at its entry; it reads a declared field",
            ),
            (
                K::EnsuresUndeclared {
                    id: Some(s("ROWS")),
                    part: read(&["x", "id"]),
                    param: s("x"),
                },
                "ensures_undeclared",
                "guarantee `ROWS` reads `x.id`, whose type `x` does not declare; declare the column in the parameter's type",
            ),
            (
                K::DefaultRemoved {
                    field: s("x"),
                    missing: false,
                },
                "default_removed",
                "the default of the inherited field `x` must be a value of its type, not `null`: a child changes a default and does not remove it",
            ),
            (
                K::DefaultRemoved {
                    field: s("x"),
                    missing: true,
                },
                "default_removed",
                "the default of the inherited field `x` must be `missing` or another value of its type, not `null`: a child changes a default and does not remove it",
            ),
            (
                K::ExtendsNotStruct {
                    parent: s("pkg::E"),
                    table: false,
                },
                "extends_not_struct",
                "`pkg::E` is an enum; `extends` names a struct",
            ),
            (
                K::ExtendsNotStruct {
                    parent: s("pkg::T"),
                    table: true,
                },
                "extends_not_struct",
                "`pkg::T` is a table; `extends` names a struct",
            ),
            (
                K::ExtendsUnknown {
                    parent: s("pkg::P"),
                    name: Some(s("pkg::C")),
                },
                "extends_unknown",
                "`pkg::P` is not a registered type; declare it, or load the package that declares it, before `pkg::C`",
            ),
            (
                K::ExtendsCycle {
                    name: s("pkg::C"),
                    parent: s("pkg::P"),
                },
                "extends_cycle",
                "`pkg::C` extends `pkg::P`, which extends `pkg::C`",
            ),
            (
                K::ExtendsStale {
                    name: s("pkg::C"),
                    parent: s("pkg::P"),
                },
                "extends_stale",
                "`pkg::C` is out of date: its parent `pkg::P` has changed since `pkg::C` was declared; reinstall the package that declares `pkg::C`",
            ),
            (
                K::ExtendsFieldChanged {
                    name: s("pkg::C"),
                    parent: s("pkg::P"),
                },
                "extends_field_changed",
                "the inherited fields of `pkg::C` differ from the fields of `pkg::P`; a child changes an inherited field's default, description, or `sensitive` only",
            ),
            (
                K::ExtendsRuleChanged {
                    name: s("pkg::C"),
                    parent: s("pkg::P"),
                },
                "extends_rule_changed",
                "the inherited rules of `pkg::C` differ from the rules of `pkg::P`; a child adds rules and changes none",
            ),
            (
                K::DefaultRecursive {
                    field: s("x"),
                    name: s("pkg::S"),
                },
                "default_recursive",
                "the default of `x` holds a value of `pkg::S` that leaves `x` to its default, without end; give it in the default, or declare the field without one",
            ),
            (
                K::DefaultViolatesRule {
                    violation: violation(0, &[s("a"), s("b")]),
                    of: DefaultsOf::Struct {
                        name: s("pkg::S"),
                        constructor: s("S"),
                        required: true,
                    },
                },
                "default_violates_rule",
                "the defaults violate rule 1, so a value that leaves `a` and `b` to the defaults fails; give `a` and `b` defaults that satisfy the rule",
            ),
            (
                K::DefaultViolatesRule {
                    violation: violation(0, &[s("a")]),
                    of: DefaultsOf::Struct {
                        name: s("pkg::S"),
                        constructor: s("S"),
                        required: false,
                    },
                },
                "default_violates_rule",
                "the defaults violate rule 1, so `S()` fails; give `a` a default that satisfies the rule",
            ),
            (
                K::DefaultViolatesRule {
                    violation: violation(0, &[]),
                    of: DefaultsOf::Struct {
                        name: s("pkg::S"),
                        constructor: s("S"),
                        required: true,
                    },
                },
                "default_violates_rule",
                "the defaults violate rule 1, so every value of `pkg::S` fails",
            ),
            (
                K::DefaultViolatesRule {
                    violation: violation(1, &[s("n")]),
                    of: DefaultsOf::Call,
                },
                "default_violates_rule",
                "the defaults violate rule 2, so a call that omits `n` fails; give `n` a default that satisfies the rule",
            ),
            (
                K::DefaultViolatesRule {
                    violation: violation(1, &[]),
                    of: DefaultsOf::Call,
                },
                "default_violates_rule",
                "the defaults violate rule 2, so every call fails",
            ),
            (
                K::TagWithoutMember {
                    r#trait: s("pkg::T"),
                    target: s("pkg::A"),
                },
                "tag_without_member",
                "the impl of `pkg::T` for `pkg::A` gives a tag value, but `pkg::T` has no tag member",
            ),
            (
                K::TagValueInvalid {
                    value: s("1a"),
                    target: s("pkg::A"),
                },
                "tag_value_invalid",
                "tag value `1a` of `pkg::A` is not a name: a letter, then letters, digits, and underscores",
            ),
            (
                K::ImplementorFieldIsTag {
                    ty: s("pkg::A"),
                    member: "a field",
                    tag: s("kind"),
                    r#trait: s("pkg::T"),
                },
                "field_is_tag",
                "`pkg::A` has a field named `kind`, the tag member of `pkg::T`, which a `type_dyn(pkg::T)` value would write twice",
            ),
            (
                K::DuplicateTag {
                    ty: s("pkg::A"),
                    other: s("pkg::B"),
                    value: s("a"),
                    r#trait: s("pkg::T"),
                },
                "duplicate_tag",
                "`pkg::A` and `pkg::B` write the tag value `a` for `pkg::T`; give one of them another `tag_value`",
            ),
            (
                K::TableRuleRepeated { id: Some(s("R")) },
                "duplicate_rule",
                "the rule ID `R` must be another one, because the table's type has a rule of that ID; choose another ID",
            ),
            (
                K::TableRuleRepeated { id: None },
                "duplicate_rule",
                "the rule must be left out: the table's type has it already",
            ),
            (
                K::MemberNotRead {
                    why: s("the extensions are not a named list"),
                },
                "declaration_not_read",
                "the extensions are not a named list",
            ),
        ];
        for (kind, code, sentence) in cases {
            assert_eq!(kind.code(), code, "{kind:?}");
            assert_eq!(kind.sentence(&Neutral), sentence, "{kind:?}");
        }
    }

    /// Each kind of a host's reader of its own objects gives its code and
    /// the sentence that R's reader states, word for word; a build error
    /// and a name state the error's own text.
    #[test]
    fn the_kinds_of_a_host_s_reader_state_their_sentences() {
        use DeclErrorKind as K;
        let s = |x: &str| x.to_string();
        let cases = [
            (
                K::Build {
                    error: BuildError::VariantOf,
                    given: None,
                },
                "declaration_argument",
                "`of` must be a struct type.",
            ),
            (
                K::DefaultNotValue {
                    name: s("a"),
                    ty: s("demo::P"),
                    given: None,
                },
                "field_default",
                "the default of `a` must be a value of `demo::P`",
            ),
            (
                K::Name {
                    error: NameError::Reserved(s("if")),
                },
                "name_reserved",
                "the name `if` must not be a reserved word of R or Rust",
            ),
            (
                K::NameReserved {
                    r#enum: s("Kernel"),
                    variant: s("Value"),
                },
                "name_reserved",
                "the variant name `Value` must be another name, because `Kernel.Value` is the type of the enum's values in Python",
            ),
            (
                K::Name {
                    error: NameError::Column(s("$a")),
                },
                "column_name",
                "the name of a column must not be empty, begin with `$`, or hold a control character, as `$a` does",
            ),
            (
                K::ResolvePosition {
                    field: s("a"),
                    column: true,
                },
                "resolve_position",
                "column `a` must have no `compute` and no `context`, which a field of a struct takes",
            ),
            (
                K::ExtendsUnknown {
                    parent: s("pkg::P"),
                    name: None,
                },
                "extends_unknown",
                "`pkg::P` is not a registered type",
            ),
            (
                K::DefaultUnheld {
                    name: s("v"),
                    site: DefaultSite::Field,
                    ty: s("host_class(\"lm\")"),
                    option: false,
                    whole: true,
                },
                "default_invalid",
                "the field `v` must have no default, because its type is `host_class(\"lm\")`; declare it as `optional(host_class(\"lm\"))`, leave `default` out, and give the object when the struct is built",
            ),
            (
                K::DefaultUnheld {
                    name: s("v"),
                    site: DefaultSite::Param,
                    ty: s("type_file(...)"),
                    option: true,
                    whole: true,
                },
                "default_invalid",
                "the parameter `v` must have no default other than `null`, because its type is `optional(type_file(...))`; leave the default out, and give the file when the function is called",
            ),
            (
                K::LikeNotTable {
                    given: LikeGiven::FieldType,
                },
                "field_type",
                "the field type is not a table; `like` takes a table type",
            ),
            (
                K::LikeNotTable {
                    given: LikeGiven::Type(s("pkg::S")),
                },
                "field_type",
                "`pkg::S` is not a table type; `like` takes a table type",
            ),
            (
                K::LikeNotTable {
                    given: LikeGiven::Other,
                },
                "field_type",
                "`like` takes a table type",
            ),
            (
                K::RequiredFieldForm { field: s("a") },
                "required_field_form",
                "required field `a` has a type and a description; its default, fill policy, sensitivity, unit, and extensions belong to a struct's field",
            ),
            (
                K::TableColumn {
                    column: s("arm"),
                    ty: Box::new(FieldType::Option {
                        inner: Box::new(FieldType::FactorOpen { ordered: false }),
                    }),
                },
                "table_column",
                "column `arm` must have an atomic type, such as double(), or a factor type, such as factor(levels = [\"a\", \"b\"]), not `option(factor_open())`; factor_open(allow_missing = true) declares a factor column whose cells may be missing",
            ),
            (
                K::DefaultNull {
                    param: s("n"),
                    missing: false,
                    whole: None,
                },
                "default_null",
                "the default of `n` must be a value of its type, not `null`; leave `default` out",
            ),
            (
                K::DefaultNull {
                    param: s("w"),
                    missing: false,
                    whole: Some(Box::new(FieldType::Vec {
                        element: Box::new(FieldType::Logical),
                        min_length: None,
                        max_length: None,
                        unique: false,
                    })),
                },
                "default_null",
                "the default of `w` must be a value of its type, not `null`; leave `default` out, or write the type as `option(vec(logical()))`",
            ),
            (
                K::MemberNotRead {
                    why: s("/0: a declaration holds no NA"),
                },
                "declaration_not_read",
                "/0: a declaration holds no NA",
            ),
        ];
        for (kind, code, sentence) in cases {
            assert_eq!(kind.code(), code, "{kind:?}");
            assert_eq!(kind.sentence(&Neutral), sentence, "{kind:?}");
        }
        let unread = QualifiedName::parse("P").expect_err("one part");
        let kind = K::ExtendsUnreadable {
            error: unread.clone(),
        };
        assert_eq!(kind.code(), "extends_unknown");
        assert_eq!(kind.sentence(&Neutral), unread.to_string());
    }
}
