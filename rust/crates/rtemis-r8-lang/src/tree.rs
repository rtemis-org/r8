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

    /// Whether `other` is the same statement, wherever the two stand: `==` compares the
    /// places too. Comments and layout are in no tree, so they make no difference, and the
    /// order of arguments and entries does.
    pub fn is_same(&self, other: &Statement) -> bool {
        use StatementKind as K;
        match (&self.kind, &other.kind) {
            (K::Namespace(a), K::Namespace(b)) => a.name == b.name,
            (K::Metadata(a), K::Metadata(b)) | (K::Value(a), K::Value(b)) => a.is_same(b),
            (K::Binding { name: n, value: a }, K::Binding { name: m, value: b }) => {
                n.name == m.name && a.is_same(b)
            }
            (K::Namespace(_) | K::Metadata(_) | K::Value(_) | K::Binding { .. }, _) => false,
        }
    }
}

/// Whether two optional names are the same.
fn is_same_name(a: Option<&Identifier>, b: Option<&Identifier>) -> bool {
    a.map(Identifier::name) == b.map(Identifier::name)
}

/// Whether two lists have the same items in the same order, by `is_same`.
fn are_same<T>(a: &[T], b: &[T], is_same: impl Fn(&T, &T) -> bool) -> bool {
    a.len() == b.len() && a.iter().zip(b).all(|(a, b)| is_same(a, b))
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

    /// Whether `other` is the same value, as [`Statement::is_same()`] compares two statements.
    pub fn is_same(&self, other: &Value) -> bool {
        use ValueKind as K;
        match (&self.kind, &other.kind) {
            (K::Expression(a), K::Expression(b)) | (K::Rule(a), K::Rule(b)) => a.is_same(b),
            (K::Call(a), K::Call(b)) => a.is_same(b),
            (K::List(a), K::List(b)) => are_same(a, b, Value::is_same),
            (K::Record(a), K::Record(b)) => are_same(a, b, |a, b| {
                is_same_name(a.name(), b.name()) && a.value.is_same(&b.value)
            }),
            (K::Nothing, K::Nothing) => true,
            (K::Pipeline { input: a, calls: f }, K::Pipeline { input: b, calls: g }) => {
                a.is_same(b) && are_same(f, g, Call::is_same)
            }
            (
                K::Expression(_)
                | K::Rule(_)
                | K::Call(_)
                | K::List(_)
                | K::Record(_)
                | K::Nothing
                | K::Pipeline { .. },
                _,
            ) => false,
        }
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
            // `x |> mean` has no parentheses.
            let rest = rest.strip_prefix('(').unwrap_or(")");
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
