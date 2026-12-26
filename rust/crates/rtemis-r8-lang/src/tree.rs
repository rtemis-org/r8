//! The tree of a text of statements, each node with its place in the text.
//!
//! Only the parser builds a tree, so every tree holds its invariants: a name
//! bound is an identifier, no call repeats an argument's name, no record
//! repeats an entry's, an argument by position stands before those by name, and
//! a namespace is the first statement, but for the block `metadata` before it.

use rtemis_r8_parser::{ParsedExpr, SourceSpan};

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
}

impl Statement {
    /// The statement's variant.
    pub fn kind(&self) -> &StatementKind {
        &self.kind
    }

    /// The statement's place, without the end of its line.
    pub fn span(&self) -> SourceSpan {
        self.span
    }
}

/// The variant of a [`Statement`].
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum StatementKind {
    /// `namespace name`, the first statement of a text but for the block `metadata`,
    /// whose declarations belong to the namespace.
    Namespace(Identifier),
    /// `metadata {name: value}`, what a script says of itself: a record of constants that
    /// `R8::ScriptMetadata` admits (`rtemis_r8::script`). It stands once, before every
    /// other statement, and no statement reads it.
    Metadata(Value),
    /// `name = value`, which binds the name in the session.
    Binding {
        /// The name.
        name: Identifier,
        /// The value.
        value: Value,
    },
    /// A value alone, which a prompt prints.
    Value(Value),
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

    /// The value as `text`, from which it was read, writes it, and a pipeline as
    /// calls inside one another: `f(a, 1)` for `a |> f(1)`.
    pub fn call_form(&self, text: &str) -> String {
        let of = |at: SourceSpan| &text[at.start as usize..at.end as usize];
        let ValueKind::Pipeline { input, calls } = &self.kind else {
            return of(self.span).to_string();
        };
        calls.iter().fold(input.call_form(text), |value, c| {
            let name_end = (c.name.span.end - c.span.start) as usize;
            let (name, rest) = of(c.span).split_at(name_end);
            let rest = rest.trim_start();
            let rest = rest.strip_prefix('(').unwrap_or(rest);
            let comma = if c.arguments.is_empty() { "" } else { ", " };
            format!("{name}({value}{comma}{rest}")
        })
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
    /// `rule { expression }`, a rule without a name.
    Rule(ParsedExpr),
    /// `nothing`, the value of an argument or a field left out.
    Nothing,
    /// `value |> call |> call`: each call takes the value before it as its
    /// first argument.
    Pipeline {
        /// The value that enters the first call.
        input: Box<Value>,
        /// The calls, at least one, in order.
        calls: Box<[Call]>,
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
