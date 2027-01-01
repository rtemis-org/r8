//! The parser of R8's rule text, below the runtime (`rtemis-r8`) and its
//! procedural macros (`rtemis-r8-macros`), so that both read one notation of
//! rules.
//!
//! [`parse()`] gives the tree of a rule text ([`ParsedExpr`]), each node with
//! its place in the text ([`SourceSpan`]), or its first refusal
//! ([`ParseError`]), a typed kind without words that `rtemis-r8` words.
//! [`Tokens`] is the cursor by which a grammar of statements reads the same
//! expressions among its own tokens ([`Mode::Statements`]), and the types
//! ([`Tokens::type_expression`]); [`parse_type()`] gives the form of one type
//! ([`ParsedType`]). The crate also holds the operators of the rule dialect ([`Operator`]), which
//! `rtemis-r8` re-exports as `rtemis_r8::ir::Operator`, and their spellings in
//! r8's text ([`r8_spelling`]) with the parentheses that an operand takes
//! ([`is_r8_parentheses_required`]); the bounds of a rule's expression
//! ([`MAX_EXPRESSION_DEPTH`] and [`INTEGER_MIN`]); and the rules of names
//! ([`check_name`], [`is_identifier`], and [`is_column_name`]). It depends on
//! the standard library alone.

mod error;
mod expr;
mod lex;
mod name;
mod operator;
mod parse;
mod spelling;
mod ty;

pub use error::{Expected, ParseError, ParseErrorKind, TokenFound};
pub use expr::{ParsedExpr, ParsedExprKind};
pub use lex::{Aside, Mode, SourceSpan, Token, asides, passage_length};
pub use name::{
    NameErrorKind, R_RESERVED, RUST_UNESCAPABLE, check_name, is_column_name, is_identifier,
};
pub use operator::Operator;
pub use parse::{
    DEFAULT_COEFFICIENT, Tokens, infix_precedence, is_dotted_name, is_expression_function,
    is_infix, is_of_complete_rows, parse,
};
pub use spelling::{
    ArgumentOrder, Form, foreign_function, foreign_replacement, is_arithmetic, is_na_rm_allowed,
    is_r8_parentheses_required, is_without_counterpart, named_arguments, operand_names,
    r8_function, r8_spelling,
};
pub use ty::{LimitValue, ParsedLimit, ParsedType, ParsedTypeKind, parse_type};

/// The levels that a rule's expression nests at most: a call, an array, the
/// function that `all()` and `any()` take, and a leaf are one level each. In JSON a level takes at most two containers
/// (`{"op": [...]}`, `{"val": ["a"]}`), and the deepest envelope of an
/// expression, a variant's computed field in a value document's `"$ir"`
/// (the document, `$ir`, the IR document, `types`, the type, `variants`, the
/// variant, `fields`, the field, and `resolve`), ten: 10 + 2 * 58 = 126,
/// within the 127 containers that serde_json reads. The declaration's check
/// (`too_deep`), r8's parser, the record's reader, and the compilers of
/// filters and calculations read it. `rtemis_r8::validate::MAX_NESTING`
/// bounds a value and a field type.
pub const MAX_EXPRESSION_DEPTH: u32 = 58;

/// The least integer of R8, `-2147483647`: R's integers, whose `i32::MIN` is
/// the missing value.
pub const INTEGER_MIN: i32 = -i32::MAX;

/// The version of this crate. `#[derive(R8)]` checks at compile time that the
/// parser of the macros, which checks a rule's text, and the parser of the
/// core, which reads it into the IR, are one version
/// (`rtemis_r8::derive::assert_parser_version`).
pub const VERSION: &str = env!("CARGO_PKG_VERSION");
