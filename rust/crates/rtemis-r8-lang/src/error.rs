//! The refusals of r8's statements: each a typed kind with its facts and the
//! place in the text, without words.

use std::fmt;

use rtemis_r8_parser::{ParseError, ParseErrorKind, SourceSpan, TokenFound};

/// A refusal of a text of statements: what the text gets wrong, and its place.
#[derive(Debug, Clone, PartialEq)]
pub struct SyntaxError {
    kind: Box<SyntaxErrorKind>,
    span: SourceSpan,
    incomplete: bool,
}

impl SyntaxError {
    /// The refusal `kind` at `span`.
    pub(crate) fn new(kind: SyntaxErrorKind, span: SourceSpan) -> SyntaxError {
        SyntaxError {
            kind: Box::new(kind),
            span,
            incomplete: false,
        }
    }

    /// What the text gets wrong.
    pub fn kind(&self) -> &SyntaxErrorKind {
        &self.kind
    }

    /// The place in the text.
    pub fn span(&self) -> SourceSpan {
        self.span
    }

    /// Whether another line can complete the statement, so that a prompt reads
    /// one: the text ends inside a bracket, or after an operator, a `|>`, or a
    /// `=`. A string without its closing quote is no such text, since a string
    /// holds no line's end, and neither is `io::`, whose function stands on
    /// the same line.
    pub fn is_incomplete(&self) -> bool {
        self.incomplete
    }

    /// The refusal, marked as one that another line can complete.
    pub(crate) fn into_incomplete(self) -> SyntaxError {
        SyntaxError {
            incomplete: true,
            ..self
        }
    }

    /// Whether the token refused is the end of the text.
    pub(crate) fn is_at_end(&self) -> bool {
        let found = match &*self.kind {
            SyntaxErrorKind::Unexpected { found, .. } => found,
            SyntaxErrorKind::Expression(e) => match e.kind() {
                ParseErrorKind::Unexpected { found, .. } => found,
                _ => return false,
            },
            _ => return false,
        };
        *found == TokenFound::EndOfText
    }
}

/// The refusal of an expression stands at the expression's own place.
impl From<ParseError> for SyntaxError {
    fn from(e: ParseError) -> SyntaxError {
        let span = e.span();
        SyntaxError::new(SyntaxErrorKind::Expression(e), span)
    }
}

/// Writes the kind and the byte range.
impl fmt::Display for SyntaxError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let SourceSpan { start, end } = self.span;
        write!(f, "{:?} at bytes {start}..{end}", self.kind)
    }
}

impl std::error::Error for SyntaxError {}

/// What a statement gets wrong, with its facts.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum SyntaxErrorKind {
    /// An expression, or a token, that the parser of expressions refuses.
    Expression(ParseError),
    /// A token where the grammar takes another.
    Unexpected {
        /// What the grammar takes.
        expected: Expected,
        /// The token found.
        found: TokenFound,
    },
    /// A statement that begins with `|>` or a binary operator, `- b` on a line
    /// of its own, which the line before does not take as its continuation.
    OperatorAtStart {
        /// The operator.
        operator: Box<str>,
    },
    /// `name <- value`, R's binding, which r8's expressions would read as
    /// `name < -value`.
    ArrowBinding {
        /// The name.
        name: Box<str>,
    },
    /// A binding of anything but a name: `a.b = 1`, `@a = 1`, or `f(x) = 1`.
    BindingTargetInvalid,
    /// A binding of a name that is no identifier of r8's text: a reserved word,
    /// or a name in backticks.
    BindingNameInvalid {
        /// The name.
        name: Box<str>,
    },
    /// `value |> name`, without the parentheses of a call.
    PipedNameWithoutCall {
        /// The name.
        name: Box<str>,
    },
    /// A call as an operand, `read_table("a.csv") + 1`, where an expression
    /// takes its own functions alone.
    CallAsOperand {
        /// The function's name.
        name: Box<str>,
    },
    /// An argument by position after one by name.
    ArgumentPositionalAfterNamed,
    /// Two arguments of one name.
    ArgumentRepeated {
        /// The name.
        name: Box<str>,
    },
    /// Calls nested deeper than [`crate::parse()`] reads.
    TooDeep,
}

/// What the grammar of statements takes where it refuses a token.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum Expected {
    /// A value.
    Value,
    /// A call after `|>`.
    CallAfterPipe,
    /// A function's name after `namespace::`.
    FunctionName,
    /// `(` after `namespace::name`.
    OpeningParenthesis,
    /// `,` or `)` after an argument.
    CommaOrClosingParenthesis,
    /// The end of the line, or `|>`, after a statement's value.
    EndOfStatement,
}
