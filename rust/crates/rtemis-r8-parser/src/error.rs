//! The refusals of r8's rule text: each a typed kind with its facts and the
//! place in the text, without words. `rtemis-r8` words each kind
//! (`rules::parse_fault`).

use std::fmt;

use crate::Operator;
use crate::expr::ParsedExpr;
use crate::lex::SourceSpan;
use crate::name::NameErrorKind;

/// A refusal of a rule text: what the text gets wrong, and its place.
#[derive(Debug, Clone, PartialEq)]
pub struct ParseError {
    kind: Box<ParseErrorKind>,
    span: SourceSpan,
}

impl ParseError {
    /// The refusal `kind` at `span`.
    pub(crate) fn new(kind: ParseErrorKind, span: SourceSpan) -> ParseError {
        ParseError {
            kind: Box::new(kind),
            span,
        }
    }

    /// What the text gets wrong.
    pub fn kind(&self) -> &ParseErrorKind {
        &self.kind
    }

    /// The place in the text.
    pub fn span(&self) -> SourceSpan {
        self.span
    }

    /// The refusal with the lines that it names counted from `lines` lines before the text.
    pub fn after_lines(mut self, lines: u32) -> ParseError {
        if let ParseErrorKind::PassageOpen { lines: marks, .. } = &mut *self.kind {
            marks.iter_mut().for_each(|n| *n += lines);
        }
        self
    }
}

/// Writes the code and the byte range, `rule_syntax at bytes 4..5`.
impl fmt::Display for ParseError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "{} at bytes {}..{}",
            self.kind.code(),
            self.span.start,
            self.span.end
        )
    }
}

impl std::error::Error for ParseError {}

/// A token that the parser found where it expected another.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum TokenFound {
    /// A number.
    Number,
    /// A string.
    String,
    /// A bare name or a name in backticks.
    Name(Box<str>),
    /// An operator or a bracket.
    Punctuation(&'static str),
    /// A line of `///`.
    Rationale,
    /// The end of a line, in a text of statements.
    EndOfLine,
    /// The end of the text.
    EndOfText,
}

/// What the parser expected where it refuses a token.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum Expected {
    /// An operator or the end of the text, after a whole expression.
    OperatorOrEnd,
    /// `)` after the inside of parentheses.
    ClosingParenthesis,
    /// `x` or `result` after a path's first `.`.
    DottedName,
    /// The name of the element of a closure, after its first bar: `|dose|`.
    ClosureParameter,
    /// The bar after the name of the element of a closure.
    ClosureBar,
    /// A name after a `.` of a path.
    NameAfterDot,
    /// The name of a session's value after `@`.
    NameAfterAt,
    /// `,` or `)` after an argument.
    CommaOrClosingParenthesis,
    /// `,` or `]` after an item of an array.
    CommaOrClosingBracket,
    /// An item after a `,`.
    ItemAfterComma,
    /// `{` after the condition of an `if`.
    OpeningBraceAfterCondition,
    /// `}` after a branch's value.
    ClosingBrace,
    /// `{` or `if` after `else`.
    OpeningBraceOrIfAfterElse,
    /// The name of a typed function after `pkg::`.
    TypedFunctionName,
    /// `(` after the name of a typed function.
    OpeningParenthesisAfterTypedFunction,
    /// A call after `|>`.
    CallAfterPipe,
    /// An operand.
    Operand,
    /// A type.
    Type,
    /// `,` or `>` after a type inside `<>`.
    CommaOrClosingAngle,
    /// The name of a limit of a type.
    LimitName,
    /// `=` after the name of a limit.
    EqualsAfterLimit,
    /// The value of a limit.
    LimitValue,
    /// The end of the text, after a whole type.
    EndOfType,
}

/// What a rule text gets wrong, with its facts. [`ParseErrorKind::code`]
/// gives the code of the catalog.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum ParseErrorKind {
    /// The text is longer than 4,294,967,295 bytes.
    TextTooLong,
    /// A number starts with `0` and another digit: `01`.
    LeadingZero,
    /// A decimal point has no digit after it: `1.`.
    FractionDigitsMissing,
    /// An exponent has no digit: `1e`.
    ExponentDigitsMissing,
    /// A number is followed directly by a letter, `_`, or `.`: `1a`.
    NumberSuffixed,
    /// A number is written in another base than 10, as other languages write it:
    /// `0x10`, `0b11`, `0o17`.
    NumberOfOtherBase {
        /// 2, 8, or 16.
        base: u32,
        /// The number, `None` where it exceeds the integers of r8.
        value: Option<i32>,
    },
    /// A number starts with its decimal point: `.5`.
    LeadingDigitMissing,
    /// The first character of `&&` or `||` stands alone: `a & b`.
    LogicalOperatorIncomplete {
        /// `&&` or `||`.
        op: Operator,
    },
    /// A character that starts no token: `a # b`.
    CharacterUnexpected,
    /// A backslash and a character that is no escape, in a string or, where
    /// `in_name`, in a name in backticks.
    EscapeInvalid {
        /// Whether the escape is in a name in backticks.
        in_name: bool,
    },
    /// `\u{...}` that names no Unicode scalar value.
    UnicodeEscapeInvalid,
    /// A control character in a string or a name in backticks, other than by
    /// an escape, which a name does not take.
    ControlCharacterUnescaped {
        /// Whether the character is in a name in backticks.
        in_name: bool,
    },
    /// A string or a name in backticks has no closing quote.
    QuoteUnclosed,
    /// A passage of prose without the mark that ends it.
    PassageOpen {
        /// The count of the quotes of its first mark, `"""`.
        quotes: u32,
        /// The lines of the text that hold the mark of a passage, from 1.
        lines: Vec<u32>,
    },
    /// `"""` elsewhere than alone on a line between two statements.
    PassageMisplaced,
    /// A token other than the one the grammar takes.
    Unexpected {
        /// What the grammar takes.
        expected: Expected,
        /// The token found.
        found: TokenFound,
    },
    /// An `if` as an operand, without parentheses, and the token after it,
    /// where the `if` is a whole expression followed by an operator.
    IfOperandUnparenthesized {
        /// The token after the `if`.
        found: Option<TokenFound>,
    },
    /// An operation before `|>`, which takes one value: `x + 1 |> f()`, and `-x |> f()`.
    OperatorBeforePipe {
        /// The pipeline of the last operand alone, `1 |> f()`; `None` where its calls are
        /// refused.
        piped: Option<SourceSpan>,
    },
    /// `x |> name`, without the parentheses of a call.
    PipedNameWithoutCall {
        /// The name.
        name: Box<str>,
    },
    /// Brackets after a name that hold several parts or none, `x[1, 2]`, where `x[i]`
    /// takes one element of `x`.
    ElementNotOne {
        /// The value before the brackets.
        of: ParsedExpr,
        /// What the brackets hold, without the empty parts.
        items: Vec<ParsedExpr>,
    },
    /// The levels of `categorical` or `ordinal` without the name `levels`:
    /// `categorical("south", "north")`.
    LevelsUnnamed {
        /// The name of the type.
        ty: &'static str,
        /// The levels.
        levels: Vec<Box<str>>,
    },
    /// A prefix `+`: `+1`.
    PrefixPlus,
    /// A comparison as the left operand of another, `a < b < c`.
    ComparisonChained {
        /// The first comparison, `a < b`.
        first: ParsedExpr,
        /// The second comparison's operator.
        next_op: Operator,
        /// Its right operand, where the text goes on with one.
        last: Option<ParsedExpr>,
    },
    /// `!x` as the left operand of arithmetic, a comparison, or `in`, which
    /// R reads with `!` around the whole operation.
    NegationAmbiguous {
        /// The negation, `!x`.
        negation: ParsedExpr,
        /// The operator after it.
        op: Operator,
        /// The operator's right operand.
        right: ParsedExpr,
    },
    /// Arithmetic without parentheses beside `??`, as in `a ?? 0.0 + 1.0`.
    CoalesceAmbiguous {
        /// The arithmetic, `0.0 + 1.0`.
        operand: ParsedExpr,
        /// What the text can mean, the likelier reading first: `(a ?? 0.0) + 1.0` and
        /// `a ?? (0.0 + 1.0)`.
        readings: Vec<ParsedExpr>,
    },
    /// An `if` without its final `else`.
    IfWithoutElse {
        /// Each condition and its value.
        branches: Vec<(ParsedExpr, ParsedExpr)>,
    },
    /// The tree nests deeper than `MAX_EXPRESSION_DEPTH` levels.
    TooDeep,
    /// The parser's recursion exceeds twice `MAX_EXPRESSION_DEPTH`, as in
    /// nested parentheses around a shallow tree.
    RecursionLimitExceeded,
    /// `val()`, R's form of an outside value, which r8's text writes `@name`.
    ValCall,
    /// `//`, which other languages write for a comment or for the whole part of
    /// a quotient.
    SlashesDoubled,
    /// A function of no operator of the dialect (`unknown_rule_function`, the
    /// code of R's reader for the same mistake).
    FunctionUnknown {
        /// The function's name.
        name: Box<str>,
    },
    /// A function called by its key in the IR, which the text names by another
    /// word, as `is_na(x)` for `is_missing(x)`, or by the name of another
    /// language ([`crate::foreign_function()`]), as `grepl("a", x)` for
    /// `matches(x, "a")`.
    FunctionRenamed {
        /// The name in the text.
        name: Box<str>,
        /// The function's operator, whose name `r8_spelling()` gives.
        op: Operator,
        /// Its arguments, in the order of `op`; none where an argument of
        /// another language has no counterpart.
        args: Vec<ParsedExpr>,
    },
    /// `nothing`, the absent value, as an operand. The constants of an
    /// expression hold the missing value alone.
    NothingAsOperand,
    /// A word of another language for a missing or an absent value: `null`,
    /// `na`, `none`, `NULL`, or `NA`.
    MissingWordForeign {
        /// The word.
        word: Box<str>,
    },
    /// `skip_missing()` written as a function.
    NaRmAsFunction {
        /// The function's name: `skip_missing`, or `na_rm`.
        name: &'static str,
        /// Its arguments.
        args: Vec<ParsedExpr>,
    },
    /// An argument by position after `skip_missing`.
    NaRmNotLast {
        /// The aggregate.
        op: Operator,
    },
    /// `skip_missing` given twice.
    NaRmRepeated {
        /// The aggregate.
        op: Operator,
    },
    /// `skip_missing` given to an operator that takes none.
    NaRmNotAllowed {
        /// The argument's name: `skip_missing`, or `na_rm`.
        name: &'static str,
        /// The operator.
        op: Operator,
    },
    /// `na_rm`, the word of the IR, which the text writes `skip_missing`.
    NaRmRenamed {
        /// The aggregate.
        op: Operator,
        /// The value given.
        value: ParsedExpr,
        /// The other operands, for the call with `skip_missing`.
        operands: Vec<ParsedExpr>,
    },
    /// `skip_missing` with another value than `true`, `false`, and a name.
    NaRmNotLogical {
        /// The aggregate.
        op: Operator,
        /// The value given.
        value: ParsedExpr,
    },
    /// An argument that has a name in every call, such as the `group` of
    /// `extract_match()`, given without it, twice, or before another argument.
    ArgumentNameRequired {
        /// The function.
        op: Operator,
        /// The argument's name.
        name: &'static str,
        /// The arguments of the call to write, the one with a name last.
        args: Vec<ParsedExpr>,
    },
    /// An argument by the name that it has in another language, such as the `method` and
    /// the `use` of R's `cor()`.
    ArgumentRenamed {
        /// The function.
        op: Operator,
        /// The argument's name in the other language.
        name: &'static str,
        /// The name of the argument that does its task.
        to: &'static str,
        /// The arguments of the call to write, the one with a name last.
        args: Vec<ParsedExpr>,
    },
    /// An argument by a name that the function does not take.
    ArgumentNameNotAllowed {
        /// The function.
        op: Operator,
        /// The argument's name.
        name: Box<str>,
    },
    /// An argument by its place after one by its name: `quantile(x = crp, 0.9)`.
    ArgumentPositionalAfterNamed,
    /// An argument that both its place and its name give, or its name twice.
    ArgumentRepeated {
        /// The argument's name.
        name: &'static str,
    },
    /// A call that gives a later argument by its name and leaves out an earlier one:
    /// `quantile(p = 0.9)`.
    ArgumentMissing {
        /// The function.
        op: Operator,
        /// The name of the argument left out.
        name: &'static str,
    },
    /// A variadic operator called as a function of two operands, which the
    /// text writes as infix: `and(a, b)`.
    InfixRequired {
        /// The operator.
        op: Operator,
        /// The two operands.
        args: [ParsedExpr; 2],
    },
    /// A name of `each()` by position after an argument by name.
    EachPositionalAfterKey,
    /// A name of `each()` by position that is neither a name nor a string.
    EachNameNotString,
    /// An argument of `each()` by an unknown name.
    EachKeyUnknown {
        /// The name.
        key: Box<str>,
    },
    /// An argument of `each()` out of the order of its keys.
    EachKeyOutOfOrder {
        /// The key.
        key: Box<str>,
    },
    /// The names of `each()` after `names = `, which the text takes by
    /// position: `each(names = [a])` for `each(a)`. An empty list alone
    /// stands there.
    EachNamesByKey {
        /// The names given: a string, a list of them, or a session's value.
        names: ParsedExpr,
    },
    /// A key of `each()` given neither a string nor a list.
    EachValueNotStrings {
        /// The key.
        key: Box<str>,
        /// The value.
        value: ParsedExpr,
    },
    /// An argument of a typed function's call by position.
    TypedCallArgumentPositional,
    /// A namespace, a function, or a parameter of a typed function's call
    /// that is no name.
    TypedCallNameInvalid {
        /// The name.
        name: Box<str>,
        /// The rule of a name it breaks.
        reason: NameErrorKind,
    },
    /// An integer outside `INTEGER_MIN..=i32::MAX`.
    IntegerOutOfRange,
    /// `-0` or `-0.0`.
    NegativeZero {
        /// Whether the zero is a double.
        is_double: bool,
    },
    /// A double that is not finite: `1e999`.
    DoubleNotFinite,
    /// A name in backticks that the text writes bare, `.x` included.
    NameBackticksUnnecessary {
        /// The name.
        name: Box<str>,
    },
    /// A bare name that the text writes in backticks.
    NameBackticksRequired {
        /// The name.
        name: Box<str>,
    },
    /// A name of a path that is no column name.
    PathNameInvalid {
        /// The name.
        name: Box<str>,
    },
}

impl ParseErrorKind {
    /// Every code that [`ParseErrorKind::code`] gives, in code-point order;
    /// each is an entry of the core's catalog or of its table of a rule's
    /// codes (`rtemis_r8::diagnostic::catalog::RULE_CODES`).
    pub const CODES: &[&str] = &[
        "pipe_without_call",
        "pipeline_misplaced",
        "rule_call",
        "rule_coalesce_ambiguous",
        "rule_comparison_chained",
        "rule_if_without_else",
        "rule_na_rm",
        "rule_negation_ambiguous",
        "rule_number",
        "rule_path",
        "rule_syntax",
        "too_deep",
        "unknown_rule_function",
        "val_in_text",
    ];

    /// The code that names the refusal, one of [`ParseErrorKind::CODES`].
    pub fn code(&self) -> &'static str {
        use ParseErrorKind as K;
        match self {
            K::ComparisonChained { .. } => "rule_comparison_chained",
            K::NegationAmbiguous { .. } => "rule_negation_ambiguous",
            K::CoalesceAmbiguous { .. } => "rule_coalesce_ambiguous",
            K::OperatorBeforePipe { .. } => "pipeline_misplaced",
            K::PipedNameWithoutCall { .. } => "pipe_without_call",
            K::IfWithoutElse { .. } => "rule_if_without_else",
            K::TooDeep | K::RecursionLimitExceeded => "too_deep",
            K::ValCall => "val_in_text",
            K::FunctionUnknown { .. } | K::FunctionRenamed { .. } => "unknown_rule_function",
            K::NaRmAsFunction { .. }
            | K::NaRmNotLast { .. }
            | K::NaRmRepeated { .. }
            | K::NaRmNotAllowed { .. }
            | K::NaRmRenamed { .. }
            | K::NaRmNotLogical { .. } => "rule_na_rm",
            K::TypedCallArgumentPositional | K::TypedCallNameInvalid { .. } => "rule_call",
            K::IntegerOutOfRange | K::NegativeZero { .. } | K::DoubleNotFinite => "rule_number",
            K::PathNameInvalid { .. } => "rule_path",
            K::TextTooLong
            | K::LeadingZero
            | K::FractionDigitsMissing
            | K::ExponentDigitsMissing
            | K::NumberSuffixed
            | K::NumberOfOtherBase { .. }
            | K::LeadingDigitMissing
            | K::LogicalOperatorIncomplete { .. }
            | K::CharacterUnexpected
            | K::SlashesDoubled
            | K::EscapeInvalid { .. }
            | K::UnicodeEscapeInvalid
            | K::ControlCharacterUnescaped { .. }
            | K::QuoteUnclosed
            | K::PassageOpen { .. }
            | K::PassageMisplaced
            | K::Unexpected { .. }
            | K::IfOperandUnparenthesized { .. }
            | K::ElementNotOne { .. }
            | K::PrefixPlus
            | K::ArgumentNameNotAllowed { .. }
            | K::ArgumentNameRequired { .. }
            | K::ArgumentPositionalAfterNamed
            | K::ArgumentRepeated { .. }
            | K::ArgumentMissing { .. }
            | K::ArgumentRenamed { .. }
            | K::InfixRequired { .. }
            | K::EachPositionalAfterKey
            | K::EachNameNotString
            | K::EachKeyUnknown { .. }
            | K::EachKeyOutOfOrder { .. }
            | K::EachNamesByKey { .. }
            | K::EachValueNotStrings { .. }
            | K::NothingAsOperand
            | K::LevelsUnnamed { .. }
            | K::MissingWordForeign { .. }
            | K::NameBackticksUnnecessary { .. }
            | K::NameBackticksRequired { .. } => "rule_syntax",
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parse;
    use ParseErrorKind as K;

    /// A refused text, the test of its kind, and a text beside it that
    /// parses.
    type Case = (&'static str, fn(&ParseErrorKind) -> bool, &'static str);

    /// One refused text for each kind, and one for each `Expected`.
    #[rustfmt::skip]
    fn cases() -> Vec<Case> {
        vec![
            ("01", |k| *k == K::LeadingZero, "1"),
            ("1.", |k| *k == K::FractionDigitsMissing, "1.0"),
            ("1e", |k| *k == K::ExponentDigitsMissing, "1e2"),
            ("1a", |k| *k == K::NumberSuffixed, "1 * a"),
            ("0x10", |k| *k == K::NumberOfOtherBase { base: 16, value: Some(16) }, "16"),
            (".5", |k| *k == K::LeadingDigitMissing, "0.5"),
            ("a & b", |k| matches!(k, K::LogicalOperatorIncomplete { op: Operator::And }), "a && b"),
            ("a | b", |k| matches!(k, K::LogicalOperatorIncomplete { op: Operator::Or }), "a || b"),
            ("a # b", |k| *k == K::CharacterUnexpected, "a"),
            ("a // b", |k| *k == K::SlashesDoubled, "floor_div(a, b)"),
            ("\"\\q\"", |k| *k == K::EscapeInvalid { in_name: false }, "\"\\n\""),
            ("`a\\q`", |k| *k == K::EscapeInvalid { in_name: true }, "`a\\``"),
            ("\"\\u{zz}\"", |k| *k == K::UnicodeEscapeInvalid, "\"\\u{e9}\""),
            ("`a \u{1}`", |k| *k == K::ControlCharacterUnescaped { in_name: true }, "`a b`"),
            ("\"a\u{1}\"", |k| *k == K::ControlCharacterUnescaped { in_name: false }, "\"a\\u{1}\""),
            ("\"abc", |k| *k == K::QuoteUnclosed, "\"abc\""),
            ("a b", |k| matches!(k, K::Unexpected { expected: Expected::OperatorOrEnd, found: TokenFound::Name(n) } if &**n == "b"), "a + b"),
            ("(a", |k| matches!(k, K::Unexpected { expected: Expected::ClosingParenthesis, found: TokenFound::EndOfText }), "(a)"),
            (".y", |k| matches!(k, K::Unexpected { expected: Expected::DottedName, .. }), ".x"),
            ("a.(", |k| matches!(k, K::Unexpected { expected: Expected::NameAfterDot, found: TokenFound::Punctuation("(") }), "a.b"),
            ("@", |k| matches!(k, K::Unexpected { expected: Expected::NameAfterAt, found: TokenFound::EndOfText }), "@a"),
            ("@1", |k| matches!(k, K::Unexpected { expected: Expected::NameAfterAt, found: TokenFound::Number }), "@a.b"),
            ("a @b", |k| matches!(k, K::Unexpected { expected: Expected::OperatorOrEnd, found: TokenFound::Punctuation("@") }), "a + @b"),
            ("@if", |k| matches!(k, K::NameBackticksRequired { name } if &**name == "if"), "@`if`"),
            ("sum(x, skip_missing = [@a])", |k| matches!(k, K::NaRmNotLogical { .. }), "sum(x, skip_missing = @a)"),
            ("each(names = @a)", |k| matches!(k, K::EachNamesByKey { .. }), "each(@a, exclude = @b)"),
            ("each(names = [1])", |k| *k == K::EachNameNotString, "each(names = [])"),
            ("f(a b", |k| matches!(k, K::Unexpected { expected: Expected::CommaOrClosingParenthesis, .. }), "abs(a)"),
            ("[1, 2", |k| matches!(k, K::Unexpected { expected: Expected::CommaOrClosingBracket, .. }), "[1, 2]"),
            ("[1,]", |k| matches!(k, K::Unexpected { expected: Expected::ItemAfterComma, found: TokenFound::Punctuation("]") }), "[1]"),
            ("if a b", |k| matches!(k, K::Unexpected { expected: Expected::OpeningBraceAfterCondition, .. }), "if a { b } else { c }"),
            ("all(x, | > 0)", |k| matches!(k, K::Unexpected { expected: Expected::ClosureParameter, .. }), "all(x, |v| v > 0)"),
            ("all(x, || v > 0)", |k| matches!(k, K::Unexpected { expected: Expected::ClosureParameter, .. }), "all(x, |v| v > 0)"),
            ("all(x, |`.x`| .x > 0)", |k| matches!(k, K::Unexpected { expected: Expected::ClosureParameter, .. }), "all(x, .x > 0)"),
            ("all(x, |v v > 0)", |k| matches!(k, K::Unexpected { expected: Expected::ClosureBar, .. }), "all(x, |v| v > 0)"),
            ("if a { b c", |k| matches!(k, K::Unexpected { expected: Expected::ClosingBrace, .. }), "if a { b } else { c }"),
            ("if a { b } else c", |k| matches!(k, K::Unexpected { expected: Expected::OpeningBraceOrIfAfterElse, .. }), "if a { b } else { c }"),
            ("p::1", |k| matches!(k, K::Unexpected { expected: Expected::TypedFunctionName, found: TokenFound::Number }), "p::f()"),
            ("p::f", |k| matches!(k, K::Unexpected { expected: Expected::OpeningParenthesisAfterTypedFunction, .. }), "p::f()"),
            (")", |k| matches!(k, K::Unexpected { expected: Expected::Operand, found: TokenFound::Punctuation(")") }), "1"),
            ("abs(\"a\" b", |k| matches!(k, K::Unexpected { found: TokenFound::Name(_), .. }), "abs(\"a\")"),
            ("[\"a\" \"b\"]", |k| matches!(k, K::Unexpected { found: TokenFound::String, .. }), "[\"a\", \"b\"]"),
            ("if a { b } else { c } + 1", |k| matches!(k, K::IfOperandUnparenthesized { found: Some(TokenFound::Punctuation("+")) }), "(if a { b } else { c }) + 1"),
            ("1 + if a { b } else { c }", |k| matches!(k, K::IfOperandUnparenthesized { found: None }), "1 + (if a { b } else { c })"),
            ("+1", |k| *k == K::PrefixPlus, "1"),
            ("x[1, 2]", |k| matches!(k, K::ElementNotOne { items, .. } if items.len() == 2), "x[1]"),
            ("x[a > 1, ]", |k| matches!(k, K::ElementNotOne { items, .. } if items.len() == 1), "x[a]"),
            ("x[]", |k| matches!(k, K::ElementNotOne { items, .. } if items.is_empty()), "x[@a][2]"),
            ("a < b < c", |k| matches!(k, K::ComparisonChained { next_op: Operator::Lt, .. }), "a < b && b < c"),
            ("a + 1 |> abs()", |k| matches!(k, K::OperatorBeforePipe { piped: Some(at) } if (at.start, at.end) == (4, 14)), "(a + 1) |> abs()"),
            ("-a |> abs()", |k| matches!(k, K::OperatorBeforePipe { .. }), "(-a) |> abs()"),
            ("a |> sum() + 1 |> log()", |k| matches!(k, K::OperatorBeforePipe { .. }), "a |> sum() + 1"),
            ("a + b |> head()", |k| *k == K::OperatorBeforePipe { piped: None }, "a + abs(b)"),
            ("a |> abs", |k| matches!(k, K::PipedNameWithoutCall { name } if &**name == "abs"), "a |> abs()"),
            ("a |> 1", |k| matches!(k, K::Unexpected { expected: Expected::CallAfterPipe, .. }), "a |> abs()"),
            ("if a { b } else { c } |> abs()", |k| matches!(k, K::IfOperandUnparenthesized { .. }), "(if a { b } else { c }) |> abs()"),
            ("a |> p::f()", |k| *k == K::TypedCallArgumentPositional, "p::f(p = a)"),
            ("a |> val()", |k| *k == K::ValCall, "a |> abs()"),
            ("!a == b", |k| matches!(k, K::NegationAmbiguous { op: Operator::StrictEq, .. }), "!(a == b)"),
            ("a ?? 0.0 + 1.0", |k| matches!(k, K::CoalesceAmbiguous { readings, .. } if readings.len() == 2), "(a ?? 0.0) + 1.0"),
            ("a / b ?? 0.0", |k| matches!(k, K::CoalesceAmbiguous { readings, .. } if readings.len() == 2), "(a / b) ?? 0.0"),
            ("a ?? 0.0 + b ?? 0.0", |k| matches!(k, K::CoalesceAmbiguous { readings, .. } if readings.len() == 1), "(a ?? 0.0) + (b ?? 0.0)"),
            ("coalesce(a, b, 0.0)", |k| matches!(k, K::FunctionRenamed { op: Operator::Coalesce, args, .. } if args.len() == 2), "a ?? b ?? 0.0"),
            ("if a { b } else if c { d }", |k| matches!(k, K::IfWithoutElse { branches } if branches.len() == 2), "if a { b } else if c { d } else { e }"),
            ("val(x)", |k| *k == K::ValCall, "@x"),
            ("summ(x)", |k| matches!(k, K::FunctionUnknown { name } if &**name == "summ"), "sum(x)"),
            ("is_na(x)", |k| matches!(k, K::FunctionRenamed { op: Operator::IsNa, args, .. } if args.len() == 1), "is_missing(x)"),
            ("is_null(x)", |k| matches!(k, K::FunctionRenamed { op: Operator::IsNull, .. }), "is_nothing(x)"),
            ("nchar(x)", |k| matches!(k, K::FunctionRenamed { op: Operator::Nchar, args, .. } if args.len() == 1), "n_chars(x)"),
            ("trimws(x, which = \"left\")", |k| matches!(k, K::FunctionRenamed { op: Operator::Trim, args, .. } if args.is_empty()), "trim(x)"),
            ("toupper(x)", |k| matches!(k, K::FunctionRenamed { op: Operator::ToUppercase, args, .. } if args.len() == 1), "to_uppercase(x)"),
            ("grepl(\"a\", x)", |k| matches!(k, K::FunctionRenamed { op: Operator::Matches, args, .. } if args.len() == 2), "matches(x, \"a\")"),
            ("grepl(\"a\", x, fixed = true)", |k| matches!(k, K::FunctionRenamed { op: Operator::Contains, args, .. } if args.len() == 2), "contains(x, \"a\")"),
            ("grepl(\"a\", x, perl = true)", |k| matches!(k, K::FunctionRenamed { op: Operator::Matches, args, .. } if args.is_empty()), "matches(x, \"a\")"),
            ("n_unique(x)", |k| matches!(k, K::FunctionRenamed { op: Operator::NDistinct, args, .. } if args.len() == 1), "n_distinct(x)"),
            ("n_unique(x, skip_missing = true)", |k| matches!(k, K::FunctionRenamed { op: Operator::NDistinct, args, .. } if matches!(args[0].kind(), crate::ParsedExprKind::Call { op: Operator::NaRm, .. })), "n_distinct(x, skip_missing = true)"),
            ("if a { nothing } else { b }", |k| *k == K::NothingAsOperand, "if a { missing } else { b }"),
            ("[1, null]", |k| matches!(k, K::MissingWordForeign { word } if &**word == "null"), "[1, missing]"),
            ("a == na", |k| matches!(k, K::MissingWordForeign { word } if &**word == "na"), "a == `na`"),
            ("none", |k| matches!(k, K::MissingWordForeign { word } if &**word == "none"), "`none`"),
            ("NA", |k| matches!(k, K::MissingWordForeign { word } if &**word == "NA"), "`NA`"),
            ("NULL", |k| matches!(k, K::MissingWordForeign { word } if &**word == "NULL"), "`NULL`"),
            ("a.missing", |k| matches!(k, K::NameBackticksRequired { name } if &**name == "missing"), "a.`missing`"),
            ("na_count(x)", |k| matches!(k, K::FunctionRenamed { op: Operator::NaCount, .. }), "n_missing(x)"),
            ("skip_missing(x)", |k| matches!(k, K::NaRmAsFunction { name: "skip_missing", .. }), "sum(x, skip_missing = true)"),
            ("sum(x, na_rm = true, y)", |k| matches!(k, K::NaRmRenamed { op: Operator::Sum, operands, .. } if operands.len() == 2), "sum(x, y, skip_missing = true)"),
            ("abs(x, na_rm = true)", |k| matches!(k, K::NaRmNotAllowed { name: "na_rm", .. }), "abs(x)"),
            ("na_rm(x, 1)", |k| matches!(k, K::NaRmAsFunction { args, .. } if args.len() == 2), "sum(x, skip_missing = true)"),
            ("sum(x, skip_missing = true, y)", |k| matches!(k, K::NaRmNotLast { op: Operator::Sum }), "sum(x, y, skip_missing = true)"),
            ("sum(x, skip_missing = true, skip_missing = true)", |k| matches!(k, K::NaRmRepeated { op: Operator::Sum }), "sum(x, skip_missing = true)"),
            ("abs(x, skip_missing = true)", |k| matches!(k, K::NaRmNotAllowed { op: Operator::Abs, .. }), "abs(x)"),
            ("sum(x, skip_missing = 0)", |k| matches!(k, K::NaRmNotLogical { op: Operator::Sum, .. }), "sum(x, skip_missing = false)"),
            ("cor(x, y, \"spearman\")", |k| matches!(k, K::ArgumentNameRequired { op: Operator::Cor, name: "coefficient", args } if args.len() == 3), "cor(x, y, coefficient = \"spearman\")"),
            ("cor(x, y, method = \"spearman\")", |k| matches!(k, K::ArgumentRenamed { name: "method", to: "coefficient", args, .. } if args.len() == 3), "cor(x, y, coefficient = \"spearman\")"),
            ("cor(x, y, method = \"spearman\", skip_missing = true)", |k| matches!(k, K::ArgumentRenamed { name: "method", args, .. } if args.len() == 1), "cor(x, y, coefficient = \"spearman\", skip_missing = true)"),
            ("cor(x, y, use = \"everything\")", |k| matches!(k, K::ArgumentRenamed { name: "use", args, .. } if args.len() == 2), "cor(x, y)"),
            ("corr(x, y, use = \"pairwise\")", |k| matches!(k, K::FunctionRenamed { op: Operator::Cor, args, .. } if args.len() == 1), "cor(x, y, skip_missing = true)"),
            ("cor(x, y, use = \"complete.obs\")", |k| matches!(k, K::ArgumentRenamed { name: "use", to: "skip_missing", args, .. } if args.len() == 1), "cor(x, y, skip_missing = true)"),
            ("cor(x, y, coefficient = \"spearman\", na_rm = true)", |k| matches!(k, K::NaRmRenamed { op: Operator::Cor, operands, .. } if operands.len() == 3), "cor(x, y, coefficient = \"spearman\", skip_missing = true)"),
            ("cor(x, y, skip_missing = missing)", |k| matches!(k, K::NaRmNotLogical { op: Operator::Cor, .. }), "cor(x, y, skip_missing = false)"),
            ("cor(x, skip_missing = true, y)", |k| matches!(k, K::NaRmNotLast { op: Operator::Cor }), "cor(x, y, skip_missing = true)"),
            ("cor(x, y, skip_missing = true, skip_missing = true)", |k| matches!(k, K::NaRmRepeated { op: Operator::Cor }), "cor(x, y, skip_missing = true)"),
            ("corr(x, y, method = \"spearman\")", |k| matches!(k, K::FunctionRenamed { op: Operator::Cor, args, .. } if args.len() == 3), "cor(x, y, coefficient = \"spearman\")"),
            ("sum(x, y = 1)", |k| matches!(k, K::ArgumentNameNotAllowed { name, .. } if &**name == "y"), "sum(x)"),
            ("quantile(x = a, 0.9)", |k| *k == K::ArgumentPositionalAfterNamed, "quantile(x = a, p = 0.9)"),
            ("quantile(skip_missing = true, a, p = 0.9)", |k| *k == K::ArgumentPositionalAfterNamed, "quantile(a, p = 0.9, skip_missing = true)"),
            ("a |> mean(x = b)", |k| *k == K::ArgumentRepeated { name: "x" }, "a |> mean()"),
            ("round(a, digits = 1, digits = 2)", |k| *k == K::ArgumentRepeated { name: "digits" }, "round(a, digits = 1)"),
            ("quantile(p = 0.9)", |k| matches!(k, K::ArgumentMissing { name: "x", .. }), "quantile(x = a, p = 0.9)"),
            ("extract_match(x, \"(a)\", 1)", |k| matches!(k, K::ArgumentNameRequired { args, .. } if args.len() == 3), "extract_match(x, \"(a)\", group = 1)"),
            ("extract_match(x, group = 1, \"(a)\")", |k| matches!(k, K::ArgumentNameRequired { name: "group", .. }), "extract_match(x, \"(a)\", group = 1)"),
            ("extract_match(x, \"(a)\", group = 1, group = 0)", |k| matches!(k, K::ArgumentNameRequired { args, .. } if args.len() == 3), "extract_match(x, \"(a)\", group = 1)"),
            ("cat(x, \"a\")", |k| matches!(k, K::FunctionRenamed { op: Operator::Cat, args, .. } if args.len() == 2), "concat(x, \"a\")"),
            ("gsub(\"a\", \"b\", x)", |k| matches!(k, K::FunctionRenamed { op: Operator::ReplaceMatches, args, .. } if args.len() == 3), "replace_matches(x, \"a\", \"b\")"),
            ("gsub(\"(a)\", \"\\\\1x$\", x)", |k| matches!(k, K::FunctionRenamed { args, .. } if args.len() == 3), "replace_matches(x, \"(a)\", \"${1}x$$\")"),
            ("gsub(\".\", \"$\", x, fixed = true)", |k| matches!(k, K::FunctionRenamed { op: Operator::Replace, .. }), "replace(x, \".\", \"$\")"),
            ("sub(\"a\", \"b\", x)", |k| matches!(k, K::FunctionRenamed { op: Operator::ReplaceMatches, args, .. } if args.is_empty()), "replace_matches(x, \"a\", \"b\")"),
            ("and(a, b)", |k| matches!(k, K::InfixRequired { op: Operator::And, .. }), "a && b"),
            ("each(base_type = [\"x\"], \"a\")", |k| *k == K::EachPositionalAfterKey, "each(\"a\", base_type = [\"x\"])"),
            ("each(1)", |k| *k == K::EachNameNotString, "each(\"a\")"),
            ("each(foo = 1)", |k| matches!(k, K::EachKeyUnknown { key } if &**key == "foo"), "each()"),
            ("each(exclude = [\"a\"], base_type = [\"b\"])", |k| matches!(k, K::EachKeyOutOfOrder { key } if &**key == "base_type"), "each(base_type = [\"b\"], exclude = [\"a\"])"),
            ("each(names = [\"a\"])", |k| matches!(k, K::EachNamesByKey { .. }), "each(\"a\")"),
            ("each(names = [\"a\", \"b\"])", |k| matches!(k, K::EachNamesByKey { .. }), "each(\"a\", \"b\")"),
            ("each(exclude = 1)", |k| matches!(k, K::EachValueNotStrings { key, .. } if &**key == "exclude"), "each(exclude = a)"),
            ("each(names = \"a\")", |k| matches!(k, K::EachNamesByKey { .. }), "each(\"a\")"),
            ("p::f(1)", |k| *k == K::TypedCallArgumentPositional, "p::f(p = 1)"),
            ("p::f(if = 1)", |k| matches!(k, K::TypedCallNameInvalid { reason: NameErrorKind::Reserved, .. }), "p::f(p = 1)"),
            ("p::f(_a = 1)", |k| matches!(k, K::TypedCallNameInvalid { reason: NameErrorKind::Pattern, .. }), "p::f(a = 1)"),
            ("3000000000", |k| *k == K::IntegerOutOfRange, "2147483647"),
            ("-2147483648", |k| *k == K::IntegerOutOfRange, "-2147483647"),
            ("-0", |k| *k == K::NegativeZero { is_double: false }, "0"),
            ("-0.0", |k| *k == K::NegativeZero { is_double: true }, "0.0"),
            ("1e999", |k| *k == K::DoubleNotFinite, "1e300"),
            ("`a`", |k| matches!(k, K::NameBackticksUnnecessary { name } if &**name == "a"), "a"),
            ("`.result`", |k| matches!(k, K::NameBackticksUnnecessary { name } if &**name == ".result"), ".result"),
            ("`.`x", |k| matches!(k, K::Unexpected { expected: Expected::OperatorOrEnd, .. }), "`.`"),
            ("else", |k| matches!(k, K::NameBackticksRequired { name } if &**name == "else"), "`else`"),
            ("`$a`", |k| matches!(k, K::PathNameInvalid { name } if &**name == "$a"), "`a$`"),
        ]
    }

    /// Asserts that `text` is refused with a kind that `is` accepts, and that
    /// `accepted` parses; gives the kind's code.
    fn refuses(text: &str, is: fn(&ParseErrorKind) -> bool, accepted: &str) -> &'static str {
        let e = parse(text).expect_err(text);
        assert!(is(e.kind()), "{text}: {:?}", e.kind());
        assert!(parse(accepted).is_ok(), "{accepted}");
        e.kind().code()
    }

    /// Each refusal of the lexer and the parser gives its kind and the kind's
    /// code, and the text beside it that the kind does not refuse parses; the
    /// codes of the refusals are [`ParseErrorKind::CODES`].
    #[test]
    fn each_refusal_gives_its_kind() {
        let mut codes = std::collections::BTreeSet::new();
        for (text, is, accepted) in cases() {
            codes.insert(refuses(text, is, accepted));
        }
        let deep_parens = format!("{}a{}", "(".repeat(130), ")".repeat(130));
        codes.insert(refuses(
            &deep_parens,
            |k| *k == K::RecursionLimitExceeded,
            "(((a)))",
        ));
        let deep_calls = format!("{}a{}", "abs(".repeat(60), ")".repeat(60));
        codes.insert(refuses(&deep_calls, |k| *k == K::TooDeep, "abs(abs(a))"));
        assert_eq!(codes.into_iter().collect::<Vec<_>>(), ParseErrorKind::CODES);
    }
}
