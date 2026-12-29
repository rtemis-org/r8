//! The refusals of r8's statements: each a typed kind with its facts and the
//! place in the text, without words.

use std::fmt;

use rtemis_r8::validate::ValueError;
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
    /// one: the text ends inside a bracket, in a passage of prose, or after an operator,
    /// a `|>`, or a `=`, or with a line of `///`. A string without its closing quote is no such text, since a string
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

    /// The refusal with its place counted from the byte `start`, which stands at or
    /// before it.
    pub(crate) fn counted_from(mut self, start: u32) -> SyntaxError {
        self.span.start -= start;
        self.span.end -= start;
        self
    }

    /// The refusal of a statement of a longer text, which stands after `lines` lines of it.
    pub(crate) fn after_lines(mut self, lines: u32) -> SyntaxError {
        if let SyntaxErrorKind::Expression(e) = &mut *self.kind {
            *e = e.clone().after_lines(lines);
        }
        self
    }

    /// Whether a passage of prose lacks the mark that ends it.
    pub(crate) fn is_open_passage(&self) -> bool {
        let SyntaxErrorKind::Expression(e) = &*self.kind else {
            return false;
        };
        matches!(e.kind(), ParseErrorKind::PassageOpen { .. })
    }

    /// The token refused, where the refusal is of one.
    pub(crate) fn found(&self) -> Option<&TokenFound> {
        match &*self.kind {
            SyntaxErrorKind::Unexpected { found, .. } => Some(found),
            SyntaxErrorKind::Expression(e) => match e.kind() {
                ParseErrorKind::Unexpected { found, .. } => Some(found),
                _ => None,
            },
            _ => None,
        }
    }

    /// Whether the text ends where the refusal asks for more.
    pub(crate) fn is_at_end(&self) -> bool {
        *self.kind == SyntaxErrorKind::RationaleMisplaced(RationalePlace::AboveEnd)
            || self.found() == Some(&TokenFound::EndOfText)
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
        expected: ExpectedPart,
        /// The token found.
        found: TokenFound,
    },
    /// A statement that begins with `|>` or a binary operator, which the line
    /// before does not take as its continuation. `-` begins the first statement
    /// of a text, `-1`, and none after another, where `a` and then `- b` would
    /// read as two statements.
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
    /// A binding, or a namespace, of a name that is no identifier of r8's text:
    /// a reserved word, or a name in backticks.
    NameNotIdentifier {
        /// The name.
        name: Box<str>,
    },
    /// A second definition of a name in one text, where either of the two is `const name = value`.
    ConstantRepeated {
        /// The name.
        name: Box<str>,
        /// The lines of the first definition and of this one, from 1.
        lines: [usize; 2],
    },
    /// `const name = value` as a step of a workflow.
    ConstantInWorkflow,
    /// `namespace name` after another statement.
    NamespaceNotFirst,
    /// A line of `///` that stands directly above no statement that gives a name a value.
    RationaleMisplaced(RationalePlace),
    /// A `workflow` within the braces of another one.
    WorkflowNested,
    /// Two parameters of one name in a declaration.
    ParameterRepeated {
        /// The name.
        name: Box<str>,
    },
    /// The block `metadata` after another statement, or a second one.
    MetadataNotFirst,
    /// The block `args` after another statement than the block `metadata`, or a second one.
    ArgumentsNotFirst,
    /// Two arguments of one name in the block `args`.
    ScriptArgumentRepeated {
        /// The name.
        name: Box<str>,
    },
    /// An argument of a script by the name `help`, whose option prints the script's help.
    ScriptArgumentReserved,
    /// The word `optional` before the name of an argument of a script.
    ScriptArgumentOptional {
        /// The name.
        name: Box<str>,
    },
    /// `#[word]` of a word that the declaration takes as no attribute.
    AttributeUnknown {
        /// The word.
        word: Box<str>,
        /// The attributes that the declaration takes.
        known: &'static [&'static str],
    },
    /// Two attributes of one word above one part of a declaration, or two extensions of one key.
    AttributeRepeated {
        /// The word.
        word: Box<str>,
        /// The key of the extension.
        key: Option<Box<str>>,
    },
    /// An attribute above a statement that declares no type.
    AttributeMisplaced,
    /// An attribute without what its word takes after it, such as one string of one line in
    /// parentheses.
    AttributeValue {
        /// The word.
        word: Box<str>,
    },
    /// A declaration of a type within the braces of a workflow.
    DeclarationInWorkflow {
        /// The word that declares the type, such as `struct`.
        word: &'static str,
    },
    /// A field or a column `name: Option<T>` or `name: optional(T)`.
    FieldTypeOptional {
        /// The name.
        name: Box<str>,
        /// What the name is a member of.
        of: MemberOf,
    },
    /// A field or a column without `:` and a type after its name.
    MemberWithoutType {
        /// The name.
        name: Box<str>,
        /// What the name is a member of.
        of: MemberOf,
    },
    /// The word `override` in a declaration without a parent.
    OverrideWithoutParent,
    /// `override name: T`, where the field keeps the type of the parent.
    OverrideWithType {
        /// The name.
        name: Box<str>,
    },
    /// `override name` without a default and without an attribute.
    OverrideWithoutChange {
        /// The name.
        name: Box<str>,
    },
    /// Parentheses after the name of a variant that hold no name of one struct.
    VariantForm {
        /// The name.
        name: Box<str>,
    },
    /// The word `unique` before the name of a field of a struct.
    FieldUnique,
    /// `unique optional name`, whose words stand in the other order.
    OptionalAfterUnique,
    /// A default of a column.
    ColumnDefault {
        /// The name.
        name: Box<str>,
    },
    /// A default of a field `optional name: T`, which holds `nothing` where a value leaves it out.
    FieldOptionalDefault {
        /// The name.
        name: Box<str>,
    },
    /// `assert` as a step of a workflow.
    AssertionInWorkflow,
    /// Something else than the name of one table between `assert` and its braces.
    AssertionOfValue,
    /// The braces of an `assert` without a condition.
    AssertionEmpty,
    /// `name = value` in the braces of an `assert`.
    AssertionBinding {
        /// The name.
        name: Box<str>,
    },
    /// A list, a record, `nothing`, a variant of an enum, or a call of `rule()` in the place of a
    /// condition of an `assert`.
    AssertionForm {
        /// Whether it is a call of `rule()`.
        is_rule: bool,
    },
    /// An item of the block `rules` that is neither a call of `rule()` nor `@name`.
    RuleForm,
    /// An entry of the block `metadata` that is no constant, or an entry of its `custom`
    /// that is none of the values that `custom` takes.
    MetadataValue {
        /// The entry's name.
        name: Box<str>,
        /// Whether the entry is one of `custom`.
        is_custom: bool,
        /// What the text writes.
        found: WrittenForm,
    },
    /// A value of the block `metadata` that its declaration refuses
    /// (`rtemis_r8::script`).
    MetadataInvalid {
        /// The problem, whose code is the refusal's.
        error: Box<ValueError>,
        /// The form of the value refused.
        found: WrittenForm,
    },
    /// `value |> name`, without the parentheses of a call.
    PipedNameWithoutCall {
        /// The name.
        name: Box<str>,
    },
    /// A pipeline as an item of a list or an entry of a record,
    /// `[labs |> head()]`, or as an operand, `crp |> log() > 1`.
    PipelineMisplaced,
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
    /// An entry's name that r8's text writes in backticks.
    EntryBackticksRequired {
        /// The name.
        name: Box<str>,
    },
    /// An entry's identifier in backticks, which r8's text writes without them.
    EntryBackticksUnnecessary {
        /// The name.
        name: Box<str>,
    },
    /// An entry's name that names no column: an empty name, one that begins
    /// with `$`, or one with a control character.
    EntryNameInvalid {
        /// The name.
        name: Box<str>,
    },
    /// Two entries of one name in a record, or two fields, two columns, two variants, or two
    /// rules of one name.
    EntryRepeated {
        /// The name.
        name: Box<str>,
    },
    /// Calls, lists, and records nested deeper than [`crate::parse()`] reads.
    TooDeep,
}

/// The declaration that a field, a column, or a variant belongs to.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum MemberOf {
    /// A `struct`, whose members are fields.
    Struct,
    /// A `table`, or a table in place, whose members are columns.
    Table,
    /// An `enum`, whose members are variants.
    Enum,
    /// A variant of an `enum`, whose members are fields.
    Variant,
}

/// Where a line of `///` stands that belongs to no name.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum RationalePlace {
    /// Within a statement, or after one on its line.
    InStatement,
    /// Above an empty line.
    AboveEmptyLine,
    /// Above the end of the text.
    AboveEnd,
    /// Above the closing brace of a workflow, of an `assert`, of the block `args`, or of a
    /// declaration.
    AboveClosingBrace,
    /// Above a statement that gives no name a value.
    AboveUnnamed,
    /// Above an `assert`, whose conditions take it one by one.
    AboveAssertion,
    /// In the braces of an `assert`, within a condition or after a part of one on its line.
    InCondition,
    /// In the block `args` or in a declaration, below an attribute or after a part of a member on its
    /// line.
    InMember,
}

/// The form of a value that a text writes.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum WrittenForm {
    /// A string in quotes.
    Text,
    /// A string in quotes that holds a tab, a line break, or another control character.
    TextWithControl,
    /// A number.
    Number,
    /// `true` or `false`.
    Logical(bool),
    /// `missing`.
    Missing,
    /// `nothing`.
    Nothing,
    /// A name, or `@name`, as the text writes it.
    Name(Box<str>),
    /// A calculation, a call, a pipeline, or a rule.
    Calculation,
    /// A list.
    List,
    /// A list in a list.
    ListInList,
    /// A list of values of several kinds.
    ListOfKinds,
    /// A record.
    Record,
}

/// What the grammar of statements takes where it refuses a token.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum ExpectedPart {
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
    /// `,` or `]` after an item of a list.
    CommaOrClosingBracket,
    /// `,` or `}` after an entry of a record.
    CommaOrClosingBrace,
    /// The name of a record's entry.
    EntryName,
    /// `:` after the name of a record's entry.
    ColonAfterEntryName,
    /// `(` and the parameters after the name of a workflow.
    ParametersOfWorkflow,
    /// The name of a parameter.
    ParameterName,
    /// `:` and the type after the name of a parameter.
    TypeOfParameter,
    /// The name of an argument of a script.
    ArgumentName,
    /// `:` and the type after the name of an argument of a script.
    TypeOfArgument,
    /// The word of an attribute after `#[`.
    AttributeWord,
    /// `]` after an attribute.
    ClosingBracketOfAttribute,
    /// A declaration below its attributes.
    Declaration,
    /// The name of a declared type.
    NameOf(MemberOf),
    /// `{` and the fields of a struct, the columns of a table, or the variants of an enum.
    MembersOf(MemberOf),
    /// The name of a struct after `extends`.
    NameOfParent,
    /// `=` and the type after the name of a `type`.
    TypeAfterName,
    /// The name of a field, a column, or a variant.
    MemberName(MemberOf),
    /// `:` and the type after the name of a field or a column.
    TypeOfMember(MemberOf),
    /// The end of the line, or `}`, after a rule.
    EndOfRule,
    /// `{` and the conditions of an `assert`, on its line.
    ConditionsOfAssertion,
    /// An operator, the end of the line, or `}`, after a condition of an `assert`.
    EndOfCondition,
    /// `}` after the block `rules`.
    ClosingBraceAfterRules(MemberOf),
    /// `->` and the type of a workflow's result.
    TypeOfResult,
    /// `{` and the steps of a workflow.
    StepsOfWorkflow,
    /// A step of a workflow, where its braces hold none.
    Step,
    /// `}` after the last step of a workflow.
    ClosingBraceOfWorkflow,
    /// `=` and the value after the name of a constant.
    ValueOfConstant,
    /// The end of the line, or `|>`, after a statement's value.
    EndOfStatement,
}
