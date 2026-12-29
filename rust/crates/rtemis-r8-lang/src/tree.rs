//! The tree of a text of statements, each node with its place in the text.
//!
//! Only the parser builds a tree, so every tree holds its invariants: a name
//! bound is an identifier, no call repeats an argument's name, no record
//! repeats an entry's, an argument by position stands before those by name, a constant is
//! the one definition of its name, and
//! a namespace is the first statement, but for the blocks `metadata` and `args` before it.

use rtemis_r8_parser::{LimitValue, ParsedExpr, ParsedType, ParsedTypeKind, SourceSpan};

mod declaration;

pub use declaration::{
    Attribute, AttributeValue, Columns, DeclaredRule, Enum, Field, NamedType, Override, Struct,
    Table, TypeName, Variant, VariantFields, VariantKind,
};
pub(crate) use declaration::{Members, OF_DECLARATION, Rules, braces_of};

/// The statements of a text, in order.
#[derive(Debug, Clone, PartialEq)]
pub struct Script {
    pub(crate) statements: Vec<Statement>,
}

impl Script {
    /// The statements.
    pub fn statements(&self) -> &[Statement] {
        &self.statements
    }
}

/// A statement and its place.
#[derive(Debug, Clone, PartialEq)]
pub struct Statement {
    pub(crate) kind: StatementKind,
    pub(crate) span: SourceSpan,
    pub(crate) rationale: Option<Rationale>,
}

impl Statement {
    /// The statement's variant.
    pub fn kind(&self) -> &StatementKind {
        &self.kind
    }

    /// The statement's place, without the lines of `///` above it and the end of its line.
    pub fn span(&self) -> SourceSpan {
        self.span
    }

    /// The lines of `///` directly above the statement; `None` where it has none.
    pub fn rationale(&self) -> Option<&Rationale> {
        self.rationale.as_ref()
    }

    /// Whether `other` is the same statement, wherever the two stand: `==` compares the
    /// places too. Comments and layout are in no tree, so they make no difference, the lines of
    /// `///` make none, since they change no value, and the
    /// order of arguments and entries does.
    pub fn is_same(&self, other: &Statement) -> bool {
        use StatementKind as K;
        match (&self.kind, &other.kind) {
            (K::Namespace(a), K::Namespace(b)) => a.name == b.name,
            (K::Metadata(a), K::Metadata(b)) | (K::Value(a), K::Value(b)) => a.is_same(b),
            (
                K::Binding {
                    name: n,
                    value: a,
                    is_constant: c,
                },
                K::Binding {
                    name: m,
                    value: b,
                    is_constant: d,
                },
            ) => n.name == m.name && c == d && a.is_same(b),
            (K::Workflow(a), K::Workflow(b)) => a.is_same(b),
            (K::Struct(a), K::Struct(b)) => a.is_same(b),
            (K::Table(a), K::Table(b)) => a.is_same(b),
            (K::Enum(a), K::Enum(b)) => a.is_same(b),
            (K::Type(a), K::Type(b)) => a.is_same(b),
            (K::Assertion(a), K::Assertion(b)) => a.is_same(b),
            (K::Arguments(a), K::Arguments(b)) => are_same(a, b, ScriptArgument::is_same),
            (
                K::Namespace(_)
                | K::Metadata(_)
                | K::Arguments(_)
                | K::Value(_)
                | K::Binding { .. }
                | K::Workflow(_)
                | K::Struct(_)
                | K::Table(_)
                | K::Enum(_)
                | K::Type(_)
                | K::Assertion(_),
                _,
            ) => false,
        }
    }
}

/// The word for the text of the lines of `///`, as an editor and a document of a script name
/// it. The rationale of a name states why it is in this script: what it is used for, and why it
/// is defined so. It belongs to the name, and is apart from the `description` that a value can
/// have, which says what the value is and travels with it.
pub const RATIONALE: &str = "rationale";

/// The lines of `///` directly above a statement.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Rationale {
    pub(crate) text: Box<str>,
    pub(crate) span: SourceSpan,
}

impl Rationale {
    /// The text without its marks, line for line.
    pub fn text(&self) -> &str {
        &self.text
    }

    /// The place of the lines, from the first mark to the end of the last line's text.
    pub fn span(&self) -> SourceSpan {
        self.span
    }

    /// The paragraphs, which lines of `///` alone divide, each on one line. The first is the
    /// short form of the text.
    pub fn paragraphs(text: &str) -> Vec<String> {
        let lines: Vec<&str> = text.lines().map(str::trim).collect();
        let parts = lines.split(|l| l.is_empty()).filter(|p| !p.is_empty());
        parts.map(|p| p.join(" ")).collect()
    }

    /// The lines of `text` as a script writes them, each after its mark and with its end.
    pub fn written(text: &str) -> String {
        let line = |l: &str| format!("{}\n", format!("/// {l}").trim_end());
        text.lines().map(line).collect()
    }
}

/// Whether two optional names are the same.
fn is_same_name(a: Option<&Identifier>, b: Option<&Identifier>) -> bool {
    a.map(Identifier::name) == b.map(Identifier::name)
}

/// Whether two optional values are the same.
fn is_same_value(a: Option<&Value>, b: Option<&Value>) -> bool {
    match (a, b) {
        (Some(a), Some(b)) => a.is_same(b),
        (a, b) => a.is_none() && b.is_none(),
    }
}

/// Whether two lists have the same items in the same order, by `is_same`.
fn are_same<T>(a: &[T], b: &[T], is_same: impl Fn(&T, &T) -> bool) -> bool {
    a.len() == b.len() && a.iter().zip(b).all(|(a, b)| is_same(a, b))
}

/// The variant of a [`Statement`].
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum StatementKind {
    /// `namespace name`, the first statement of a text but for the blocks `metadata` and
    /// `args`, whose declarations belong to the namespace.
    Namespace(Identifier),
    /// `metadata {name: value}`, what a script says of itself: a record of constants that
    /// `R8::ScriptMetadata` admits (`rtemis_r8::script`). It stands once, before every
    /// other statement, and no statement reads it.
    Metadata(Value),
    /// `args {name: type = value}`, the arguments that a run of the script takes. It stands
    /// once, before every other statement but the block `metadata`. Each argument is a
    /// constant of the script: no other statement of the text gives its name a value.
    Arguments(Box<[ScriptArgument]>),
    /// `name = value`, which binds the name in the session, or `const name = value`.
    Binding {
        /// The name.
        name: Identifier,
        /// The value.
        value: Value,
        /// Whether `const` stands before the name. No other statement of the text then gives
        /// the name a value, and in a session a statement with `const` alone gives it a new one.
        is_constant: bool,
    },
    /// `workflow name(parameters) -> type { steps }`, which declares a workflow.
    Workflow(Workflow),
    /// `struct name { fields }`, which declares a type.
    Struct(Struct),
    /// `table name { columns }` or `open table name { columns }`, which declares the type of a
    /// table.
    Table(Table),
    /// `enum name { variants }`, which declares a type.
    Enum(Enum),
    /// `type name = type`, which gives a type a name.
    Type(NamedType),
    /// `assert table { conditions }` or `assert { conditions }`, which stops a run where a
    /// condition does not hold.
    Assertion(Assertion),
    /// A value alone, which a prompt prints.
    Value(Value),
}

/// The conditions that a run tests at their place in the text: in each row of a table, or over
/// values of the session.
#[derive(Debug, Clone, PartialEq)]
pub struct Assertion {
    pub(crate) table: Option<Identifier>,
    /// The first byte of the braces.
    pub(crate) opening: u32,
    pub(crate) conditions: Box<[AssertedCondition]>,
}

impl Assertion {
    /// The name of the table whose rows the conditions test; a bare name in them is a column of
    /// it. `None` where they test values of the session, which a bare name then is.
    pub fn table(&self) -> Option<&Identifier> {
        self.table.as_ref()
    }

    /// The conditions, at least one, in the text's order.
    pub fn conditions(&self) -> &[AssertedCondition] {
        &self.conditions
    }

    fn is_same(&self, other: &Assertion) -> bool {
        is_same_name(self.table(), other.table())
            && are_same(&self.conditions, &other.conditions, |a, b| {
                a.value.is_same(&b.value)
            })
    }
}

/// A condition of an [`Assertion`], on a line of its own.
#[derive(Debug, Clone, PartialEq)]
pub struct AssertedCondition {
    pub(crate) value: Value,
    pub(crate) rationale: Option<Rationale>,
}

impl AssertedCondition {
    /// The condition: an expression, `@name` of a rule alone among them, or the call of a typed
    /// function.
    pub fn value(&self) -> &Value {
        &self.value
    }

    /// The lines of `///` directly above the condition: why it must hold.
    pub fn rationale(&self) -> Option<&Rationale> {
        self.rationale.as_ref()
    }
}

/// The declaration of a workflow: its parameters, the type of its result, and its steps.
///
/// The parser reads the form alone. Which calls a step can make, and whether each name
/// that a step reads is a parameter or an earlier step, the core decides.
#[derive(Debug, Clone, PartialEq)]
pub struct Workflow {
    pub(crate) name: Identifier,
    pub(crate) parameters: Box<[Parameter]>,
    pub(crate) result: ParsedType,
    pub(crate) tables: Box<[Columns]>,
    pub(crate) steps: Box<[Statement]>,
}

impl Workflow {
    /// The name.
    pub fn name(&self) -> &Identifier {
        &self.name
    }

    /// The parameters, no two of one name, in the text's order.
    pub fn parameters(&self) -> &[Parameter] {
        &self.parameters
    }

    /// The type of the result.
    pub fn result(&self) -> &ParsedType {
        &self.result
    }

    /// The steps, at least one, in the text's order: each a [`StatementKind::Binding`]
    /// or a [`StatementKind::Value`].
    pub fn steps(&self) -> &[Statement] {
        &self.steps
    }

    fn is_same(&self, other: &Workflow) -> bool {
        self.name.name == other.name.name
            && are_same(&self.parameters, &other.parameters, Parameter::is_same)
            && is_same_type(&self.result, &other.result)
            && are_same(&self.tables, &other.tables, Columns::is_same)
            && are_same(&self.steps, &other.steps, Statement::is_same)
    }
}

/// A parameter of a declaration, `cutoff: double = 0.05`.
#[derive(Debug, Clone, PartialEq)]
pub struct Parameter {
    pub(crate) name: Identifier,
    pub(crate) ty: ParsedType,
    /// The columns of each table in place that the type holds, in the text's order.
    pub(crate) tables: Box<[Columns]>,
    pub(crate) default: Option<Value>,
}

impl Parameter {
    /// The name.
    pub fn name(&self) -> &Identifier {
        &self.name
    }

    /// The type.
    pub fn ty(&self) -> &ParsedType {
        &self.ty
    }

    /// The value after `=`; `None` for a parameter that every call gives.
    pub fn default(&self) -> Option<&Value> {
        self.default.as_ref()
    }

    fn is_same(&self, other: &Parameter) -> bool {
        self.name.name == other.name.name
            && is_same_type(&self.ty, &other.ty)
            && are_same(&self.tables, &other.tables, Columns::is_same)
            && is_same_value(self.default(), other.default())
    }
}

/// An argument of a script, an item of the block `args`: a name, its type, and its default,
/// below its attributes.
#[derive(Debug, Clone, PartialEq)]
pub struct ScriptArgument {
    pub(crate) parameter: Parameter,
    pub(crate) attributes: Box<[Attribute]>,
    pub(crate) rationale: Option<Rationale>,
}

impl ScriptArgument {
    /// The words of the attributes that an argument takes.
    pub const ATTRIBUTES: [&'static str; 2] = ["description", "unit"];

    /// The name, the type, and the default. An argument without a default is one that every
    /// run gives.
    pub fn parameter(&self) -> &Parameter {
        &self.parameter
    }

    /// The attributes above the name, no two of one word, in the text's order.
    pub fn attributes(&self) -> &[Attribute] {
        &self.attributes
    }

    /// `#[description("...")]`: what the argument is, for the reader of the script's help.
    pub fn description(&self) -> Option<&str> {
        Attribute::string_of(&self.attributes, "description")
    }

    /// `#[unit("...")]`: the unit of the value.
    pub fn unit(&self) -> Option<&str> {
        Attribute::string_of(&self.attributes, "unit")
    }

    /// The lines of `///` directly above the argument: why the script takes it.
    pub fn rationale(&self) -> Option<&Rationale> {
        self.rationale.as_ref()
    }

    fn is_same(&self, other: &ScriptArgument) -> bool {
        self.parameter.is_same(&other.parameter)
            && are_same(&self.attributes, &other.attributes, Attribute::is_same)
    }
}

/// Whether two types have the same form, wherever they stand in their texts, but for the
/// columns of the tables that they declare in place.
fn is_same_type(a: &ParsedType, b: &ParsedType) -> bool {
    use ParsedTypeKind as T;
    match (&a.kind, &b.kind) {
        (T::Optional(a), T::Optional(b)) => is_same_type(a, b),
        (
            T::Named {
                namespace: a_namespace,
                name: a_name,
                members: a_members,
                n_dims: a_dims,
                limits: a_limits,
                ..
            },
            T::Named {
                namespace,
                name,
                members,
                n_dims,
                limits,
                ..
            },
        ) => {
            a_namespace == namespace
                && a_name == name
                && are_same(a_members, members, is_same_type)
                && a_dims.map(|(n, _)| n) == n_dims.map(|(n, _)| n)
                && are_same(a_limits, limits, |a, b| {
                    a.name == b.name && is_same_limit(&a.value, &b.value)
                })
        }
        (T::Table { is_open: a, .. }, T::Table { is_open: b, .. }) => a == b,
        (T::Optional(_) | T::Table { .. } | T::Named { .. }, _) => false,
    }
}

fn is_same_limit(a: &LimitValue, b: &LimitValue) -> bool {
    match (a, b) {
        (LimitValue::List(a), LimitValue::List(b)) => {
            are_same(a, b, |(a, _), (b, _)| is_same_limit(a, b))
        }
        (a, b) => a == b,
    }
}

/// A name and its place.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Identifier {
    pub(crate) name: Box<str>,
    pub(crate) span: SourceSpan,
}

impl Identifier {
    /// The name.
    pub fn name(&self) -> &str {
        &self.name
    }

    /// The name's place.
    pub fn span(&self) -> SourceSpan {
        self.span
    }
}

/// A value and its place.
#[derive(Debug, Clone, PartialEq)]
pub struct Value {
    pub(crate) kind: ValueKind,
    pub(crate) span: SourceSpan,
}

impl Value {
    /// The value's variant.
    pub fn kind(&self) -> &ValueKind {
        &self.kind
    }

    /// The value's place.
    pub fn span(&self) -> SourceSpan {
        self.span
    }

    /// The value as an expression: an expression, or a pipeline that is one.
    pub fn expression(&self) -> Option<&ParsedExpr> {
        match &self.kind {
            ValueKind::Expression(e) => Some(e),
            ValueKind::Pipeline { expression, .. } => expression.as_deref(),
            _ => None,
        }
    }

    /// Whether `other` is the same value, as [`Statement::is_same()`] compares two statements.
    pub fn is_same(&self, other: &Value) -> bool {
        use ValueKind as K;
        if let (Some(a), Some(b)) = (self.expression(), other.expression()) {
            return a.is_same(b);
        }
        match (&self.kind, &other.kind) {
            (K::Expression(a), K::Expression(b)) => a.is_same(b),
            (K::Call(a), K::Call(b)) => a.is_same(b),
            (K::List(a), K::List(b)) => are_same(a, b, Value::is_same),
            (K::Record(a), K::Record(b)) => are_same(a, b, |a, b| {
                is_same_name(a.name(), b.name()) && a.value.is_same(&b.value)
            }),
            (K::Nothing, K::Nothing) => true,
            (K::Variant { of: a, name: n }, K::Variant { of: b, name: m }) => {
                n.name == m.name && a.is_same(b)
            }
            (
                K::Pipeline {
                    input: a, calls: f, ..
                },
                K::Pipeline {
                    input: b, calls: g, ..
                },
            ) => a.is_same(b) && are_same(f, g, Call::is_same),
            (
                K::Expression(_)
                | K::Call(_)
                | K::List(_)
                | K::Record(_)
                | K::Nothing
                | K::Variant { .. }
                | K::Pipeline { .. },
                _,
            ) => false,
        }
    }
}

/// The variant of a [`Value`].
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum ValueKind {
    /// An expression of the rule dialect: a constant, a name, or an operation.
    /// The parameter that takes it decides whether a name is a column, a value
    /// of the session, or a type.
    Expression(ParsedExpr),
    /// A call of a function that is no function of the dialect.
    Call(Call),
    /// `[value, value]`, a list that stands as a whole value, of any values: a
    /// list of constants is one as well. A list that is an operand,
    /// `site in ["a", "b"]`, is a part of its expression.
    List(Box<[Value]>),
    /// `{name: value, name: value}`, its entries in the text's order.
    Record(Box<[Entry]>),
    /// `nothing`, the value of an argument or a field left out.
    Nothing,
    /// `Kernel::Linear`, a variant of an enum without values of its own. A variant with values
    /// has the form of a call, `Kernel::Polynomial(degree = 3)`. The name of the enum begins
    /// with a capital.
    Variant {
        /// The enum.
        of: TypeName,
        /// The name of the variant.
        name: Identifier,
    },
    /// `value |> call |> call`: each call takes the value before it as its
    /// first argument.
    Pipeline {
        /// The value that enters the first call.
        input: Box<Value>,
        /// The calls, at least one, in order.
        calls: Box<[Call]>,
        /// The pipeline as an expression, where a call of it is one of a function of the
        /// dialect: `mean(x)` of `x |> mean()`. A table before that call has none.
        expression: Option<Box<ParsedExpr>>,
    },
}

/// An entry of a record: `name: value`, or, in an argument of a call, a
/// calculation without a name, `mean(crp)`.
#[derive(Debug, Clone, PartialEq)]
pub struct Entry {
    pub(crate) name: Option<Identifier>,
    pub(crate) value: Value,
}

impl Entry {
    /// The name, which the text writes in backticks where it is no identifier;
    /// `None` for a calculation without one.
    pub fn name(&self) -> Option<&Identifier> {
        self.name.as_ref()
    }

    /// The value.
    pub fn value(&self) -> &Value {
        &self.value
    }
}

/// A call `name(...)` or `namespace::name(...)`, and its place.
#[derive(Debug, Clone, PartialEq)]
pub struct Call {
    pub(crate) namespace: Option<Identifier>,
    pub(crate) name: Identifier,
    pub(crate) arguments: Box<[Argument]>,
    pub(crate) expression: Option<Box<ParsedExpr>>,
    pub(crate) span: SourceSpan,
}

impl Call {
    /// Whether `other` is the same call. The two can differ in a last comma alone, which
    /// decides whether a call with a namespace is an expression too.
    fn is_same(&self, other: &Call) -> bool {
        let expression = match (&self.expression, &other.expression) {
            (Some(a), Some(b)) => a.is_same(b),
            (a, b) => a.is_none() && b.is_none(),
        };
        expression
            && self.name.name == other.name.name
            && is_same_name(self.namespace(), other.namespace())
            && are_same(&self.arguments, &other.arguments, |a, b| {
                is_same_name(a.name(), b.name()) && a.value.is_same(&b.value)
            })
    }

    /// The namespace before `::`.
    pub fn namespace(&self) -> Option<&Identifier> {
        self.namespace.as_ref()
    }

    /// The function's name.
    pub fn name(&self) -> &Identifier {
        &self.name
    }

    /// The arguments, those by position first.
    pub fn arguments(&self) -> &[Argument] {
        &self.arguments
    }

    /// The call as an expression, where the dialect reads it as one:
    /// `stats::scaled(x = crp)`, the call of a typed function on columns. What
    /// the call stands for depends on its place, which the tree does not read.
    pub fn expression(&self) -> Option<&ParsedExpr> {
        self.expression.as_deref()
    }

    /// The call's place.
    pub fn span(&self) -> SourceSpan {
        self.span
    }
}

/// An argument of a [`Call`].
#[derive(Debug, Clone, PartialEq)]
pub struct Argument {
    pub(crate) name: Option<Identifier>,
    pub(crate) value: Value,
}

impl Argument {
    /// The name before `=`; `None` for an argument by position.
    pub fn name(&self) -> Option<&Identifier> {
        self.name.as_ref()
    }

    /// The value.
    pub fn value(&self) -> &Value {
        &self.value
    }
}
