//! The grammar of r8's statements, over the parser of R8's expressions
//! (`rtemis-r8-parser`).
//!
//! [`parse()`] reads a text of statements into a [`Script`], or gives its first
//! refusal, a [`SyntaxError`], which [`SyntaxError::record`] words. The tree is of the text alone: it
//! resolves no name and reads no registry, so one text has one tree in every
//! session.
//!
//! ```text
//! cutoff = 10.0
//! by_site = labs |>
//!   filter(crp >= @cutoff) |>
//!   sort(by = [crp])
//! ```
//!
//! A statement ends at the end of its line, unless a bracket is open or the
//! line ends in an operator or in `|>`.
//!
//! A text can begin with the block `metadata {title: "Labs cleaning"}`, what a script says
//! of itself, whose fields `rtemis_r8::script` declares.
//!
//! The block `args {cutoff: double = 10.0}` below it declares the arguments that a run of the
//! script takes. Each is a constant of the script, with the attributes above its name,
//! `#[description("...")]` and `#[unit("...")]`.
//!
//! Lines of `///` directly above a statement give the rationale of the name that it defines:
//! why it is in this script, what it is used for, and why it is defined so. They belong to the
//! name ([`Statement::rationale()`]), and change no value.
//!
//! `workflow name(reads: File) -> File { ... }` declares a workflow, whose braces hold its
//! steps, each a statement on its own line.
//!
//! An editor reads a text that is still being written: [`statements()`] takes it
//! apart into statements, each with its own refusal, and [`sections()`] gives the
//! sections and the cells that its comments begin. [`format()`] lays a text out in
//! r8's one style, and [`indentation()`] gives the spaces of a line that is to be written.

mod error;
mod format;
mod habits;
mod indent;
mod message;
mod metadata;
mod parse;
mod recipe;
mod sections;
mod split;
mod tree;

pub use error::{
    ExpectedPart, MemberOf, RationalePlace, SyntaxError, SyntaxErrorKind, WrittenForm,
};
pub use format::format;
pub use indent::indentation;
pub use message::{Correction, corrected, marked, refusal, shown};
pub use parse::parse;
pub use recipe::{RecipeCall, RecipeFault};
pub use rtemis_r8_parser::{ParseError, ParsedExpr, ParsedType, SourceSpan, TokenFound};
pub use sections::{Section, SectionKind, passages, sections};
pub use split::{StatementText, statements};
pub use tree::{
    Argument, AssertedCondition, Assertion, Attribute, AttributeValue, Call, Columns, DeclaredRule,
    Entry, Enum, Field, Identifier, NamedType, Override, Parameter, RATIONALE, Rationale, Script,
    ScriptArgument, Statement, StatementKind, Struct, Table, TypeName, Value, ValueKind, Variant,
    VariantFields, VariantKind, Workflow,
};

/// The line and the column of the byte `offset` of `text`, each from 1, the
/// column counted in characters. An offset past the text is its end.
pub fn line_column(text: &str, offset: u32) -> (usize, usize) {
    let before = text.get(..offset as usize).unwrap_or(text);
    let line_start = before.rfind('\n').map_or(0, |i| i + 1);
    let line = before.matches('\n').count() + 1;
    (line, before[line_start..].chars().count() + 1)
}

#[cfg(test)]
mod tests {
    use super::line_column;

    #[test]
    fn a_column_counts_characters_from_its_line() {
        let text = "a\né = b";
        assert_eq!(line_column(text, 0), (1, 1));
        assert_eq!(line_column(text, 1), (1, 2));
        assert_eq!(line_column(text, 2), (2, 1));
        assert_eq!(line_column(text, 5), (2, 3));
        assert_eq!(line_column(text, 99), (2, 6));
    }
}
