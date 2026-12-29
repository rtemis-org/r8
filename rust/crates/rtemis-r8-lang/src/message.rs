//! The record of a syntax error, worded once for every host: the requirement
//! and what the text holds, the line with a mark under the place, and the
//! corrected line, or how to write the text instead.

use std::borrow::Cow;
use std::ops::Range;

use rtemis_r8::diagnostic::{Condition, Diagnostic, Severity, StateKind, Suggestion};
use rtemis_r8::ir::is_secret_variable;
use rtemis_r8::layout::display_width;
use rtemis_r8::name::{is_one_edit, nearest};
use rtemis_r8::problem::Syntax;
use rtemis_r8::rules::fault::{must, phrase_of as phrase};
use rtemis_r8::rules::{ExprPlace, Fault, ParseFault, Part, Phrase};
use rtemis_r8::text::escape_controls;
use rtemis_r8_parser::{
    Form, NameErrorKind, Operator, ParseErrorKind as P, SourceSpan, TokenFound, check_name,
    is_expression_function, r8_spelling,
};

use crate::error::{ExpectedPart, MemberOf, RationalePlace, SyntaxError, SyntaxErrorKind as K};
use crate::habits::{after_if, habit, windows_path};
use crate::line_column;
use crate::metadata::{invalid_fault, value_fault};
use crate::parse::parse;

impl SyntaxError {
    /// The record of the refusal of `text`, the text that was read, in the
    /// host's syntax `s`: its code, of the kind `syntax`; the sentence; the line
    /// with a mark under the place; and a suggestion, the corrected line where
    /// one edit corrects the text.
    pub fn record(&self, text: &str, s: &dyn Syntax) -> Diagnostic {
        let (at, code, fault, correction) = self.read(text);
        worded(text, at, code, &fault, correction.map(|c| c.line), s)
    }

    /// The edit of `text`, the text that was read, that gives the corrected line of
    /// [`SyntaxError::record`]. `None` where no one edit corrects the text.
    pub fn correction(&self, text: &str) -> Option<Correction> {
        self.read(text).3
    }

    /// The part of `text`, the text that was read, that [`SyntaxError::record`] marks:
    /// `%>%` as a whole, where [`SyntaxError::span`] is the place inside it at which
    /// the parser stops.
    pub fn place(&self, text: &str) -> SourceSpan {
        self.read(text).0
    }

    /// The place, the code, the sentence's parts, and the correction.
    fn read(&self, text: &str) -> (SourceSpan, &'static str, Fault, Option<Correction>) {
        let (code, fault) = self.fault(text);
        let span = self.span();
        let start = span.start as usize;
        // Each of these errors is of a text whose words r8 reads.
        let is_read = matches!(
            self.kind(),
            K::EntryRepeated { .. }
                | K::ArgumentRepeated { .. }
                | K::MetadataNotFirst
                | K::ArgumentsNotFirst
                | K::ScriptArgumentRepeated { .. }
                | K::AttributeRepeated { .. }
                | K::RationaleMisplaced(_)
                | K::MetadataValue { .. }
                | K::MetadataInvalid { .. }
        ) || matches!(self.kind(), K::Expression(e) if matches!(e.kind(), P::InfixRequired { .. }));
        let lacks_else =
            matches!(self.kind(), K::Expression(e) if matches!(e.kind(), P::IfWithoutElse { .. }));
        let is_escape = matches!(self.kind(), K::Expression(e) if matches!(
            e.kind(),
            P::EscapeInvalid { in_name: false } | P::UnicodeEscapeInvalid
        ));
        let word = match (lacks_else, is_escape) {
            (true, _) => Some(after_if(text, span.end as usize)),
            (_, true) => Some(windows_path(text, start)),
            _ => None,
        };
        if let Some(h) = word
            .unwrap_or_else(|| habit(text, start))
            .filter(|_| !is_read)
        {
            let corrected = h.new.and_then(|new| corrected(text, h.at.clone(), &new));
            let marked = h.mark.unwrap_or(h.at);
            let at = SourceSpan {
                start: marked.start as u32,
                end: marked.end as u32,
            };
            return (at, code, h.fault, corrected);
        }
        let edit = edit(self, text, start..span.end as usize);
        let corrected = edit.and_then(|(at, new)| corrected(text, at, &new));
        (span, code, fault, corrected)
    }

    /// The code and the sentence's parts. An expression is worded as a
    /// calculation, whose suggestions hold in every place of a statement.
    fn fault(&self, text: &str) -> (&'static str, Fault) {
        match self.kind() {
            // R's and other languages' access of a column, `labs$crp`.
            K::Expression(e) if text[e.span().start as usize..].starts_with('$') => {
                (e.kind().code(), dollar())
            }
            K::Expression(e) if matches!(e.kind(), P::NameBackticksRequired { name } if matches!(&**name, "Inf" | "NaN")) =>
            {
                let written =
                    Part::Name(text[e.span().start as usize..e.span().end as usize].into());
                let fault = must("a number", "must be", "finite in r8's text");
                (e.kind().code(), fault.found(written))
            }
            K::Expression(e) => {
                let worded = ParseFault::of(e, ExprPlace::Calculation);
                (worded.code, *worded.fault)
            }
            kind => (code(kind), fault(kind)),
        }
    }
}

/// The record of the refusal `fault` of the part `at` of `text`, a text whose
/// form is right, in the host's syntax `s`, in the form of
/// [`SyntaxError::record`]: a session refuses by it a statement that it does
/// not run, such as one that names a value it lacks. `code` is an entry of the
/// catalog of the kind `syntax`, or a code of a refused expression.
pub fn refusal(
    text: &str,
    at: SourceSpan,
    code: &'static str,
    fault: &Fault,
    s: &dyn Syntax,
) -> Diagnostic {
    worded(text, at, code, fault, None, s)
}

fn worded(
    text: &str,
    at: SourceSpan,
    code: &'static str,
    fault: &Fault,
    corrected: Option<String>,
    s: &dyn Syntax,
) -> Diagnostic {
    let worded = Worded {
        text,
        at,
        code,
        fault,
        corrected,
    };
    Diagnostic::condition(&worded, s)
}

struct Worded<'a> {
    text: &'a str,
    at: SourceSpan,
    code: &'static str,
    fault: &'a Fault,
    corrected: Option<String>,
}

impl Condition for Worded<'_> {
    fn code(&self) -> String {
        self.code.into()
    }

    /// That of a refused type is a declaration, as in the hosts whose calls build it.
    fn kind(&self) -> StateKind {
        match self.code {
            "type_unknown"
            | "type_members_invalid"
            | "type_limit_unknown"
            | "type_limit_invalid"
            | "option_atomic" => StateKind::Declaration,
            _ => StateKind::Syntax,
        }
    }

    fn severity(&self) -> Severity {
        Severity::Error
    }

    fn headline(&self, s: &dyn Syntax) -> String {
        let requirement = self.fault.requirement(s);
        let sentence = requirement.unwrap_or_else(|| self.fault.first_sentence(s));
        self.fault.capitalized(&sentence) + "."
    }

    fn detail(&self, _: &dyn Syntax) -> Option<String> {
        Some(marked(self.text, self.at))
    }

    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        let near = || {
            self.fault
                .nearest()
                .map(|(_, n)| format!("write {}", s.name(n)))
        };
        let line = self.corrected.clone();
        let line = line.or_else(|| self.fault.hint_text(s)).or_else(near);
        line.map(Suggestion::words).into_iter().collect()
    }
}

/// A part of a user's text as a message shows it, which holds nothing that a
/// terminal obeys: a tab as one space, and every other character that R8
/// escapes in a text of the data ([`escape_controls()`]) as that escape, but for
/// a line break.
pub fn shown(text: &str) -> String {
    let text = text.replace('\t', " ");
    let lines: Vec<_> = text.split('\n').map(escape_controls).collect();
    lines.join("\n")
}

/// The line of `text` that holds the start of `at`, with a mark under the part
/// of `at` on it, and with its number where the text has several lines. The
/// end of the text is marked after its last character.
pub fn marked(text: &str, at: SourceSpan) -> String {
    let text = text.trim_end();
    let start = (at.start as usize).min(text.len());
    let (number, column) = line_column(text, start as u32);
    let line = text.lines().nth(number - 1).unwrap_or("");
    let before: String = line.chars().take(column - 1).collect();
    let rest = &text[start..(at.end as usize).clamp(start, text.len())];
    let until = [&before, rest.lines().next().unwrap_or("")].concat();
    let shown = |l: &str| shown(&without_secrets(l, text));
    let pad = display_width(&shown(&before));
    let width = display_width(&shown(&until)).saturating_sub(pad);
    let pad = " ".repeat(pad);
    let line = shown(line);
    let mark = "^".repeat(width.max(1));
    let (label, under) = if text.contains('\n') {
        let label = format!("{number} | ");
        let under = format!("{:>1$}", "| ", label.len());
        (label, under)
    } else {
        Default::default()
    };
    format!("    {label}{line}\n    {under}{pad}{mark}")
}

/// `(line, text) -> line`: the line of `text` with `"..."` in place of each value that it gives
/// a variable of a program whose name says that it holds a secret ([`is_secret_variable()`]).
fn without_secrets<'a>(line: &'a str, text: &str) -> Cow<'a, str> {
    if !(text.contains("program(") && text.contains("env")) {
        return line.into();
    }
    let mut out = String::new();
    let mut rest = line;
    while let Some(colon) = rest.find(':') {
        let (before, after) = rest.split_at(colon + 1);
        out += before;
        rest = after;
        let name = before[..colon].trim_end().trim_end_matches('`');
        let start = name.rfind(|c: char| !(c.is_ascii_alphanumeric() || c == '_'));
        let value = after.trim_start();
        let first = value.chars().next();
        if !is_secret_variable(&name[start.map_or(0, |i| i + 1)..])
            || !first.is_some_and(|c| matches!(c, '"' | '\'' | '-') || c.is_ascii_digit())
        {
            continue;
        }
        let quote = first.filter(|c| matches!(c, '"' | '\''));
        let mut is_escaped = false;
        let ends = |c: char| match quote {
            Some(_) if is_escaped => {
                is_escaped = false;
                false
            }
            Some(q) => {
                is_escaped = c == '\\';
                c == q
            }
            None => matches!(c, ',' | '}'),
        };
        let within = &value[quote.map_or(0, char::len_utf8)..];
        let end = within
            .find(ends)
            .map(|i| i + quote.map_or(0, char::len_utf8));
        out += &after[..after.len() - value.len()];
        out += "\"...\"";
        rest = end.map_or("", |i| &within[i..]);
    }
    out += rest;
    out.into()
}

/// One edit that corrects a refused text.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct Correction {
    /// The part of the text that the edit replaces.
    pub at: SourceSpan,
    /// The text in its place.
    pub new: String,
    /// The lines that the edit changes, corrected, as a message shows them
    /// ([`shown()`]).
    pub line: String,
}

/// The edit of `text` that puts `new` in the place of `at`, where the parser then
/// reads past it; `None` for an edit that does not correct the text.
pub fn corrected(text: &str, at: Range<usize>, new: &str) -> Option<Correction> {
    let whole = [&text[..at.start], new, &text[at.end..]].concat();
    let end = at.start + new.len();
    if parse(&whole).is_err_and(|again| (again.span().start as usize) < end) {
        return None;
    }
    let first = whole[..at.start].rfind('\n').map_or(0, |i| i + 1);
    let last = whole[end..].find('\n').map_or(whole.len(), |i| end + i);
    Some(Correction {
        at: SourceSpan {
            start: at.start as u32,
            end: at.end as u32,
        },
        new: new.to_string(),
        line: shown(&without_secrets(whole[first..last].trim(), &whole)),
    })
}

/// The names that R, pandas, and polars give the argument `skip_missing`, and one near
/// it.
const SKIPS_MISSING: [&str; 7] = [
    "exclude_missing",
    "na_rm",
    "skipna",
    "skip_na",
    "drop_na",
    "ignore_nulls",
    "skip_nulls",
];

/// The bytes of `text` that the correction of `e` replaces, and their text.
fn edit(e: &SyntaxError, text: &str, at: Range<usize>) -> Option<(Range<usize>, String)> {
    use RationalePlace::{AboveClosingBrace, AboveUnnamed};

    let held = &text[at.clone()];
    let ticked = |name: &str| format!("`{}`", name.replace('\\', "\\\\").replace('`', "\\`"));
    let spaces = |to: usize| text[..to].trim_end_matches(' ').len();
    // R's `na.omit`, a name that r8 reads up to its point.
    let goes_on = text[at.end..].starts_with('.');
    let new = match e.kind() {
        K::ArrowBinding { .. } => "=".into(),
        K::PipedNameWithoutCall { name } if !goes_on => format!("{name}()"),
        K::ConstantInWorkflow => {
            let rest = &text[at.end..];
            let name = at.end + (rest.len() - rest.trim_start().len());
            return Some((at.start..name, String::new()));
        }
        // A comment stands above any statement, and after one.
        K::AttributeUnknown { word, known } if attribute_place(word).is_none() => {
            nearest(word, known.iter().copied())?.to_string()
        }
        K::RationaleMisplaced(AboveUnnamed | AboveClosingBrace) if !held.contains('\n') => {
            held.replacen("///", "#", 1)
        }
        K::Unexpected {
            expected: ExpectedPart::EndOfCondition,
            found: TokenFound::Punctuation(","),
        } => String::new(),
        K::EntryBackticksRequired { name } => ticked(name),
        K::EntryBackticksUnnecessary { name } => name.to_string(),
        K::Unexpected {
            expected: ExpectedPart::ColonAfterEntryName,
            found: TokenFound::Punctuation("="),
        } => {
            return Some((spaces(at.start)..at.end, ":".into()));
        }
        K::CallAsOperand { name } => {
            let start = at.start;
            return Some((start..start + name.len(), nearest_function(name)?.into()));
        }
        // `-x` is meant as a statement of its own, which no change of the line before gives.
        K::OperatorAtStart { .. }
            if held == "-" && !text[at.end..].starts_with(char::is_whitespace) =>
        {
            return None;
        }
        // The operator ends the line before, unless a comment does.
        K::OperatorAtStart { .. } => {
            let before = text[..at.start].trim_end();
            let line = before
                .rsplit('\n')
                .next()
                .filter(|l| !l.is_empty() && !l.contains('#'))?;
            let rest =
                at.end + (text[at.end..].len() - text[at.end..].trim_start_matches(' ').len());
            return Some((
                before.len() - line.len()..rest,
                format!("{line} {held}\n  "),
            ));
        }
        K::Expression(e) => match e.kind() {
            P::LogicalOperatorIncomplete { op: Operator::And } => "&&".into(),
            P::LogicalOperatorIncomplete { .. } => "||".into(),
            P::OperatorBeforePipe { .. } => format!("({held})"),
            P::PipedNameWithoutCall { name } if !goes_on => format!("{name}()"),
            P::LeadingDigitMissing => format!("0{held}"),
            P::FractionDigitsMissing => format!("{held}0"),
            // A comparison with the missing value takes `is_missing()`.
            P::MissingWordForeign { .. } if !goes_on && !is_compared(&text[..at.start]) => {
                "missing".into()
            }
            P::NameBackticksRequired { name }
                if !matches!(&**name, "if" | "else" | "in" | "Inf" | "NaN") =>
            {
                ticked(name)
            }
            P::NameBackticksUnnecessary { name } => name.to_string(),
            P::ArgumentNameNotAllowed { .. } => {
                let (name, value) = held.split_once('=')?;
                if !SKIPS_MISSING.contains(&name.trim()) || value.trim() != "true" {
                    return None;
                }
                "skip_missing = true".into()
            }
            P::FunctionUnknown { .. } => {
                let fault = ParseFault::of(e, ExprPlace::Calculation).fault;
                fault.nearest()?.1.to_string()
            }
            _ => return None,
        },
        _ => return None,
    };
    Some((at, new))
}

/// The sentence of a line of `///` at `place`, which belongs to no name.
fn rationale_fault(place: RationalePlace) -> Fault {
    const COMMENT: &str = "write a comment with ";
    let (found, hint) = match place {
        RationalePlace::InStatement => {
            let whole = "on a line of its own, above a whole statement";
            return must(Part::Token("///"), "must stand", whole).hint(phrase([
                Part::Words("move the line above the statement, or write a comment there with "),
                Part::Token("#"),
            ]));
        }
        RationalePlace::InCondition => {
            let whole = "on a line of its own, above a condition";
            return must(Part::Token("///"), "must stand", whole).hint(phrase([
                Part::Words("move the line above the condition, or write a comment there with "),
                Part::Token("#"),
            ]));
        }
        RationalePlace::AboveAssertion => {
            let within = phrase([
                Part::Words("in the braces of "),
                Part::Token("assert"),
                Part::Words(", above the condition that it explains"),
            ]);
            return must(Part::Token("///"), "must stand", within)
                .found(phrase([Part::Words("above "), Part::Token("assert")]))
                .hint(phrase([
                    Part::Words("move the line there, or write a comment here with "),
                    Part::Token("#"),
                ]));
        }
        RationalePlace::InMember => {
            let whole = "on a line of its own, above a name and its attributes";
            return must(Part::Token("///"), "must stand", whole).hint(phrase([
                Part::Words("move the line above the name, or write a comment there with "),
                Part::Token("#"),
            ]));
        }
        RationalePlace::AboveEmptyLine => (
            "above an empty line",
            "remove the empty line below it, or write a comment with ",
        ),
        RationalePlace::AboveEnd => (
            "at the end of the text",
            "write the statement below it, or write a comment with ",
        ),
        RationalePlace::AboveClosingBrace => ("above a closing brace", COMMENT),
        RationalePlace::AboveUnnamed => ("above a statement that defines no name", COMMENT),
    };
    let above = phrase([
        Part::Words(
            "directly above the statement that defines the name that it explains, such as ",
        ),
        Part::Token("cutoff = 10"),
    ]);
    must(Part::Token("///"), "must stand", above)
        .found(found)
        .hint(phrase([Part::Words(hint), Part::Token("#")]))
}

/// Whether `before` ends in an operator of comparison.
fn is_compared(before: &str) -> bool {
    let before = before.trim_end();
    ["==", "!=", "<", "<=", ">", ">="]
        .iter()
        .any(|op| before.ends_with(op))
}

/// The function of the dialect of which `name` is a typing error, where `name`
/// has four characters or more: a shorter one is near many.
fn nearest_function(name: &str) -> Option<&'static str> {
    if name.chars().count() < 4 {
        return None;
    }
    let functions = Operator::ALL.iter();
    let functions = functions.filter_map(|op| r8_spelling(*op, Form::Function));
    let near = nearest(name, functions.filter(|f| is_expression_function(f)));
    near.filter(|f| is_one_edit(name, f))
}

/// The code of a refusal: an entry of `catalog::LANG_ENTRIES`, the parser's, or the
/// validator's.
fn code(kind: &K) -> &'static str {
    match kind {
        K::Expression(e) => e.kind().code(),
        K::Unexpected { .. } => "token_unexpected",
        K::OperatorAtStart { .. } => "operator_at_start",
        K::ArrowBinding { .. } => "binding_arrow",
        K::BindingTargetInvalid => "binding_target",
        K::NameNotIdentifier { .. } => "name_not_identifier",
        K::ConstantRepeated { .. } => "constant_repeated",
        K::ConstantInWorkflow => "constant_in_workflow",
        K::NamespaceNotFirst => "namespace_not_first",
        K::RationaleMisplaced(_) => "triple_slash_misplaced",
        K::WorkflowNested => "workflow_nested",
        K::ParameterRepeated { .. } => "parameter_repeated",
        K::MetadataNotFirst => "metadata_not_first",
        K::ArgumentsNotFirst => "args_not_first",
        K::ScriptArgumentRepeated { .. } => "script_argument_repeated",
        K::ScriptArgumentReserved => "script_argument_reserved",
        K::ScriptArgumentOptional { .. } => "script_argument_optional",
        K::AttributeUnknown { .. } => "attribute_unknown",
        K::AttributeRepeated { .. } => "attribute_repeated",
        K::AttributeMisplaced => "attribute_misplaced",
        K::DeclarationInWorkflow { .. } => "declaration_in_workflow",
        K::MemberWithoutType { .. } => "token_unexpected",
        K::OverrideWithoutParent => "override_without_parent",
        K::OverrideWithType { .. } => "override_with_type",
        K::OverrideWithoutChange { .. } => "override_without_change",
        K::VariantForm { .. } => "variant_form",
        K::FieldUnique => "field_unique",
        K::OptionalAfterUnique => "optional_after_unique",
        K::ColumnDefault { .. } => "column_default",
        K::FieldTypeOptional { .. } => "field_type_optional",
        K::FieldOptionalDefault { .. } => "field_optional_default",
        K::RuleForm => "rule_form",
        K::AssertionInWorkflow => "assertion_in_workflow",
        K::AssertionOfValue => "assertion_of_value",
        K::AssertionEmpty | K::AssertionBinding { .. } | K::AssertionForm { .. } => {
            "assertion_form"
        }
        K::AttributeValue { .. } => "attribute_value",
        K::MetadataValue { .. } => "metadata_value",
        K::MetadataInvalid { error, .. } => error.code,
        K::PipedNameWithoutCall { .. } => "pipe_without_call",
        K::PipelineMisplaced => "pipeline_misplaced",
        K::CallAsOperand { .. } => "call_as_operand",
        K::ArgumentPositionalAfterNamed => "argument_positional_after_named",
        K::ArgumentRepeated { .. } => "argument_repeated",
        K::EntryBackticksRequired { .. } => "entry_backticks_required",
        K::EntryBackticksUnnecessary { .. } => "entry_backticks_unnecessary",
        K::EntryNameInvalid { .. } => "entry_name",
        K::EntryRepeated { .. } => "entry_repeated",
        K::TooDeep => "too_deep",
    }
}

fn dollar() -> Fault {
    use Part::{Token, Words};
    must(
        Words("a column"),
        "must be",
        phrase([Words("written by its name alone, without "), Token("$")]),
    )
    .hint(phrase([
        Words("give the table to a function and name the column there, such as "),
        Token("filter(labs, crp > 10)"),
        Words(", or write "),
        Token("labs[crp]"),
        Words(" for its values as an array"),
    ]))
}

fn fault(kind: &K) -> Fault {
    use Part::{Token, Words};
    let name = |n: &str| Part::Name(n.to_string());
    match kind {
        K::Expression(_) => unreachable!("the core words an expression"),
        // The part that the declaration lacks says more than the text found in its place.
        K::Unexpected {
            expected: ExpectedPart::TypeOfResult,
            ..
        } => must("a workflow", "must state", "the type of its result").hint(phrase([
            Words("write "),
            Token("-> File"),
            Words(" before "),
            Token("{"),
        ])),
        K::Unexpected {
            expected: ExpectedPart::TypeOfParameter,
            ..
        } => must("a parameter", "must state", "its type")
            .hint(phrase([Words("write "), Token("reads: File")])),
        K::Unexpected {
            expected: ExpectedPart::TypeOfArgument,
            ..
        } => must("an argument", "must state", "its type")
            .hint(phrase([Words("write "), Token("min_age: integer")])),
        K::Unexpected {
            expected: ExpectedPart::TypeOfMember(of),
            ..
        } => without_type(Words(match of {
            MemberOf::Table => "each column",
            _ => "each field",
        })),
        K::Unexpected {
            expected: ExpectedPart::MembersOf(of),
            ..
        } => must(
            Token("{"),
            "must stand",
            match of {
                MemberOf::Struct => "on the line of the name of the struct, after the name",
                MemberOf::Table => "on the line of the name of the table, after the name",
                MemberOf::Enum => "on the line of the name of the enum, after the name",
                MemberOf::Variant => "on the line of the name of the variant, after the name",
            },
        )
        .hint(phrase([Words("write it as in "), example_of(*of)])),
        K::Unexpected {
            expected: ExpectedPart::ClosingBraceAfterRules(of),
            ..
        } => {
            let (place, hint) = match of {
                MemberOf::Variant => (
                    "below every field, without a comma after it",
                    "move the block to the end of the variant",
                ),
                MemberOf::Struct | MemberOf::Enum => (
                    "below every field, without a comma after it",
                    "move the block to the end of the struct",
                ),
                MemberOf::Table => (
                    "below every column, without a comma after it",
                    "move the block to the end of the table",
                ),
            };
            must(
                phrase([Words("the block "), Token("rules")]),
                "must stand",
                place,
            )
            .hint(hint)
        }
        K::Unexpected {
            expected: ExpectedPart::ConditionsOfAssertion,
            ..
        } => must(
            Token("{"),
            "must stand",
            phrase([
                Words("on the line of "),
                Token("assert"),
                Words(", after the name of the table"),
            ]),
        )
        .hint(phrase([
            Words("write it as in "),
            Token("assert cohort { age >= 18 }"),
        ])),
        K::Unexpected {
            expected: ExpectedPart::ValueOfConstant,
            ..
        } => must("a constant", "must have", "a value on its line").hint(phrase([
            Words("write it after "),
            Token("="),
            Words(", such as "),
            Token("const min_age = 18"),
        ])),
        K::Unexpected { expected, found } => {
            must("the text", "must go on with", expectation(*expected)).found(found)
        }
        K::OperatorAtStart { .. } => must(
            "an operator that continues a line",
            "must stand",
            "at the end of that line, not at the start of the next",
        ),
        K::ArrowBinding { name: n } => must(
            name(n),
            "must be",
            phrase([Words("given its value with "), Token("=")]),
        )
        .found(Token("<-")),
        K::BindingTargetInvalid => must(
            phrase([Words("the left side of "), Token("=")]),
            "must be",
            "one name",
        )
        .hint(phrase([
            Words("write "),
            Token("=="),
            Words(" to compare two values"),
        ])),
        K::NameNotIdentifier { name: n } if check_name(n) != Err(NameErrorKind::Pattern) => must(
            phrase([Words("the name "), name(n)]),
            "must be",
            "another word, since r8 reserves this one",
        )
        .hint("choose another name"),
        K::NameNotIdentifier { name: n } => must(
            phrase([Words("the name "), name(n)]),
            "must be",
            "made of letters, digits, and underscores, and start with a letter",
        )
        .hint("choose another name"),
        K::ConstantRepeated {
            name: n,
            lines: [first, second],
        } => {
            let line = |n: &usize| Part::Integer(*n as i128);
            must(
                phrase([Words("the constant "), name(n)]),
                "must be",
                "defined once",
            )
            .found(phrase([
                Words("on lines "),
                line(first),
                Words(" and "),
                line(second),
            ]))
            .hint(phrase([
                Words("change the value on line "),
                line(first),
                Words(", or give this one another name"),
            ]))
        }
        K::ConstantInWorkflow => must(
            Token("const"),
            "must stand",
            "outside the braces of a workflow, whose steps have names of their own",
        ),
        K::NamespaceNotFirst => must(Token("namespace"), "must stand", "before every other statement")
            .hint(phrase([
                Words("move the line to the top of the text, or directly below the block "),
                Token("metadata"),
            ])),
        K::RationaleMisplaced(place) => rationale_fault(*place),
        K::WorkflowNested => must(
            Token("workflow"),
            "must stand",
            "outside the braces of another workflow",
        )
        .hint("move this workflow above the other one"),
        K::ParameterRepeated { name: n } => must(
            phrase([Words("the parameter "), name(n)]),
            "must be",
            "declared once",
        )
        .hint("give one of the two another name"),
        K::MetadataNotFirst => must(
            phrase([Words("the block "), Token("metadata")]),
            "must stand",
            "once, at the top of the text",
        )
        .hint("move the block above every other line of code, or join it with the block there"),
        K::ArgumentsNotFirst => must(
            phrase([Words("the block "), Token("args")]),
            "must stand",
            phrase([
                Words("once, at the top of the text, or directly below the block "),
                Token("metadata"),
                Words(" where the text has one"),
            ]),
        )
        .hint("move the block above every other line of code, or join it with the block there"),
        K::ScriptArgumentRepeated { name: n } => must(
            phrase([Words("the argument "), name(n)]),
            "must be",
            "declared once",
        )
        .hint("give one of the two another name"),
        K::ScriptArgumentReserved => must(
            phrase([Words("the argument "), name("help")]),
            "must have",
            phrase([
                Words("another name, since "),
                Token("r8 study.r8 --help"),
                Words(" prints the help of the script"),
            ]),
        )
        .hint("choose another name"),
        K::ScriptArgumentOptional { name: n } => must(
            phrase([Words("the argument "), name(n)]),
            "must have",
            phrase([
                Words("a default in place of the word "),
                Token("optional"),
            ]),
        )
        .hint(phrase([
            Words("write the value that a run without this argument takes after its type, as in "),
            Token("cutoff: double = 0.5"),
        ])),
        K::AttributeUnknown { word, known } => {
            let attribute = phrase([Words("the attribute "), name(word)]);
            match attribute_place(word) {
                Some(place) => {
                    must(attribute, "must stand", place).hint("move it there, or remove it")
                }
                None => {
                    let known = known.iter().map(|w| Token(w)).collect();
                    must(attribute, "must be", Part::Series(known, "or"))
                }
            }
        }
        K::AttributeRepeated { word, key } => must(
            match key {
                Some(key) => phrase([Words("the extension "), name(key)]),
                None => phrase([Words("the attribute "), name(word)]),
            },
            "must be",
            "written once above a name",
        )
        .hint("keep one of the two"),
        K::AttributeMisplaced => must(
            "an attribute",
            "must stand",
            phrase([
                Words("directly above a "),
                Token("struct"),
                Words(", a "),
                Token("table"),
                Words(", or an "),
                Token("enum"),
                Words(", above a field, a column, or a variant, or above an argument of the block "),
                Token("args"),
            ]),
        )
        .hint(phrase([
            Words("remove it, or write a comment with "),
            Token("#"),
        ])),
        K::AttributeValue { word } => attribute_fault(word),
        K::DeclarationInWorkflow { word } => must(
            Token(word),
            "must stand",
            "outside the braces of a workflow",
        )
        .hint("move this declaration above the workflow"),
        K::FieldTypeOptional {
            name: n,
            of: MemberOf::Struct | MemberOf::Enum | MemberOf::Variant,
        } => must(
            phrase([Words("the field "), name(n)]),
            "must have",
            phrase([
                Words("the word "),
                Token("optional"),
                Words(" before its name, not in its type"),
            ]),
        )
        .hint(phrase([
            Words("write it as in "),
            Token("optional weight: double"),
        ])),
        K::FieldTypeOptional {
            name: n,
            of: MemberOf::Table,
        } => must(
            phrase([Words("the type of the column "), name(n)]),
            "must be",
            phrase([
                Words("written without "),
                Token("Option<>"),
                Words(" and without "),
                Token("optional()"),
            ]),
        )
        .hint(phrase([
            Words("where cells can be missing, write "),
            Token("double(allow_missing = true)"),
            Words("; where a table can lack the whole column, write "),
            Token("optional"),
            Words(" before its name"),
        ])),
        K::MemberWithoutType { name: n, of } => {
            let member = match of {
                MemberOf::Table => "the column ",
                _ => "the field ",
            };
            without_type(phrase([Words(member), name(n)]))
        }
        K::OverrideWithoutParent => must(
            Token("override"),
            "must stand",
            phrase([
                Words("in a "),
                Token("struct"),
                Words(" that extends another struct, as in "),
                Token("struct Fitted extends Svm"),
            ]),
        )
        .hint(phrase([
            Words("write "),
            Token("extends"),
            Words(" and the other struct after the name, or a field with its type, such as "),
            Token("cost: double = 10"),
        ])),
        K::OverrideWithType { name: n } => must(
            phrase([Words("the field "), name(n)]),
            "must keep",
            phrase([
                Words("the type that it has in the struct after "),
                Token("extends"),
            ]),
        )
        .hint(phrase([
            Words("remove the colon and the type, and give a new default as in "),
            Token("override cost = 10"),
        ])),
        K::OverrideWithoutChange { name: n } => must(
            phrase([Token("override"), Words(" before "), name(n)]),
            "must state",
            "what changes in the field",
        )
        .hint(phrase([
            Words("give a new default, as in "),
            Token("override cost = 10"),
            Words(", write "),
            Token("#[sensitive]"),
            Words(" or "),
            Token("#[description(\"...\")]"),
            Words(" above it, or remove the line"),
        ])),
        K::VariantForm { name: n } => must(
            phrase([Words("the variant "), name(n)]),
            "must have",
            "the name of one struct in its parentheses",
        )
        .hint(phrase([
            Words("write it as in "),
            Token("Rbf(RbfKernel)"),
            Words(", or write fields in braces, as in "),
            Token("Rbf { gamma: double }"),
        ])),
        K::FieldUnique => must(
            phrase([Words("the word "), Token("unique")]),
            "must stand",
            phrase([Words("before the name of a column of a "), Token("table")]),
        )
        .hint("remove it, since a field holds one value"),
        K::OptionalAfterUnique => must(
            phrase([Words("the word "), Token("optional")]),
            "must stand",
            phrase([Words("before the word "), Token("unique")]),
        )
        .hint(phrase([
            Words("write it as in "),
            Token("optional unique id: string"),
        ])),
        K::ColumnDefault { name: n } => must(
            phrase([Words("the column "), name(n)]),
            "must be",
            "declared without a default",
        )
        .hint(phrase([
            Words("remove "),
            Token("="),
            Words(" and the value after it, and give the column its values when the table is made"),
        ])),
        K::FieldOptionalDefault { name: n } => must(
            phrase([Words("the field "), name(n)]),
            "must have",
            phrase([
                Words("either the word "),
                Token("optional"),
                Words(" or a default"),
            ]),
        )
        .hint(phrase([
            Words("remove the default, so that a field left out holds "),
            Token("nothing"),
            Words(", or remove the word "),
            Token("optional"),
        ])),
        K::AssertionInWorkflow => must(
            Token("assert"),
            "must stand",
            "outside the braces of a workflow",
        )
        .hint("test the values on a line before the call of the workflow, or its result after it"),
        K::AssertionOfValue => must(
            Token("assert"),
            "must have",
            phrase([Words("the name of one table before "), Token("{")]),
        )
        .hint(phrase([
            Words("give the table a name on a line above, and write it as in "),
            Token("assert cohort { age >= 18 }"),
        ])),
        K::AssertionEmpty => must(Token("assert"), "must have", "a condition in its braces")
            .hint(phrase([
                Words("write one as in "),
                Token("assert cohort { age >= 18 }"),
            ])),
        K::AssertionBinding { name: n } => must(
            phrase([Words("each line of "), Token("assert")]),
            "must hold",
            "a condition",
        )
        .found(phrase([Words("a value given to "), name(n)]))
        .hint(phrase([
            Words("write "),
            Token("=="),
            Words(" to compare two values, or move the line above "),
            Token("assert"),
        ])),
        K::AssertionForm { is_rule: true } => must(
            phrase([Words("a condition of "), Token("assert")]),
            "must be",
            phrase([Words("written without "), Token("rule()")]),
        )
        .hint(phrase([
            Words("write the condition alone, such as "),
            Token("age >= 18"),
        ])),
        K::AssertionForm { is_rule: false } => must(
            phrase([Words("each line of "), Token("assert")]),
            "must hold",
            phrase([
                Words("a condition that is true or false, such as "),
                Token("age >= 18"),
            ]),
        ),
        K::RuleForm => must(
            phrase([Words("each line of the block "), Token("rules")]),
            "must hold",
            phrase([Words("one rule, written with "), Token("rule()")]),
        )
        .hint(phrase([
            Words("write it as in "),
            Token("adult = rule(age >= 18)"),
        ])),
        K::MetadataValue {
            name: n,
            is_custom,
            found,
        } => value_fault(n, *is_custom, found),
        K::MetadataInvalid { error, found } => invalid_fault(error, found),
        K::PipedNameWithoutCall { name: n } => must(
            name(n),
            "must have",
            phrase([
                Words("parentheses after it, as every function after "),
                Token("|>"),
            ]),
        ),
        K::PipelineMisplaced => must(
            phrase([Words("a pipeline of "), Token("|>")]),
            "must be",
            "an argument of a function or a value of its own, not a part of a list, a record, or a calculation",
        )
        .hint(phrase([
            Words("save its result under a name on a line of its own and use the name here, or write it as a call, such as "),
            Token("filter(labs, crp > 10)"),
        ])),
        K::CallAsOperand { name: n } => match nearest_function(n) {
            Some(near) => must(
                name(n),
                "must be",
                phrase([
                    Words("a function that an operator can follow, such as "),
                    Token(near),
                ]),
            ),
            None => must(
                phrase([Words("the result of "), name(n)]),
                "must have",
                "a name before an operator takes it",
            )
            .hint(phrase([
                Words("give the result a name on a line of its own, "),
                Token("x = ..."),
                Words(", and write "),
                Token("@x"),
                Words(" here"),
            ])),
        },
        K::ArgumentPositionalAfterNamed => must(
            "an argument without a name",
            "must come",
            "before the arguments with names",
        )
        .hint("move it to the front, or write its name before it"),
        K::ArgumentRepeated { name: n } => must(
            phrase([Words("the argument "), name(n)]),
            "must be",
            "given once",
        ),
        K::EntryBackticksRequired { name: n } => must(
            name(n),
            "must be",
            "written in backticks, since it is a word of r8 or holds other characters than letters, digits, and underscores",
        ),
        K::EntryBackticksUnnecessary { name: n } => {
            must(name(n), "must be", "written without backticks")
        }
        K::EntryNameInvalid { .. } => must(
            "a name in backticks",
            "must have",
            phrase([
                Words("a character, no "),
                Token("$"),
                Words(" at its start, and no tab or line break"),
            ]),
        ),
        K::EntryRepeated { name: n } => must(
            phrase([Words("the name "), name(n)]),
            "must be",
            "given once between the braces",
        ),
        K::TooDeep => must(
            "calls and brackets",
            "must stand",
            phrase([
                Words("at most "),
                Part::Count(
                    rtemis_r8_parser::MAX_EXPRESSION_DEPTH as usize,
                    "level",
                    "levels",
                ),
                Words(" inside one another"),
            ]),
        )
        .hint("give an inner value a name on a line of its own"),
    }
}

/// The sentence of a `member` that states no type.
fn without_type(member: impl Into<Phrase>) -> Fault {
    must(member, "must have", "a type after its name").hint(phrase([
        Part::Words("write a colon and the type after the name, as in "),
        Part::Token("age: integer"),
    ]))
}

/// A short declaration of the kind `of`.
fn example_of(of: MemberOf) -> Part {
    Part::Token(match of {
        MemberOf::Struct => "struct Visit { day: integer }",
        MemberOf::Table => "table Visits { day: integer }",
        MemberOf::Enum | MemberOf::Variant => "enum Kernel { Linear, Radial { gamma: double } }",
    })
}

/// The parts of a text that take the attribute `word`, where not every declaration does.
fn attribute_place(word: &str) -> Option<Phrase> {
    use Part::{Token, Words};
    Some(match word {
        "unit" => phrase([
            Words("above a field, a column, or an argument of the block "),
            Token("args"),
        ]),
        "tag" => phrase([Words("above an "), Token("enum")]),
        "sensitive" => phrase([
            Words("above a field of a "),
            Token("struct"),
            Words(" or a column of a "),
            Token("table"),
        ]),
        "resolve" => phrase([Words("above a field of a "), Token("struct")]),
        "version" => phrase([
            Words("above a "),
            Token("struct"),
            Words(", a "),
            Token("table"),
            Words(", or an "),
            Token("enum"),
        ]),
        "extension" => phrase([
            Words("above a "),
            Token("struct"),
            Words(", a "),
            Token("table"),
            Words(", or an "),
            Token("enum"),
            Words(", or above a field or a column"),
        ]),
        _ => return None,
    })
}

/// The sentence of the attribute `word` without what it takes after it.
fn attribute_fault(word: &str) -> Fault {
    use Part::{Token, Words};
    let of = phrase([Words("the attribute "), Part::Name(word.into())]);
    let (what, example) = match word {
        "sensitive" => {
            let alone = "written without parentheses";
            return must(of, "must be", alone)
                .hint(phrase([Words("write "), Token("#[sensitive]")]));
        }
        "version" => (
            "a whole number from 1 in parentheses after it",
            "#[version(2)]",
        ),
        "extension" => (
            "a key in quotes and its value in parentheses after it",
            "#[extension(\"lab:tunable\", true)]",
        ),
        "resolve" => {
            let source = "in parentheses where the value of the field comes from";
            return must(of, "must state", source).hint(phrase([
                Words("write "),
                Token("#[resolve(context)]"),
                Words(" for a value that you give later, or "),
                Token("#[resolve(compute = weight / height)]"),
                Words(" for one that r8 calculates from other fields"),
            ]));
        }
        "unit" => (
            "one string of one line in parentheses after it",
            "#[unit(\"mg/L\")]",
        ),
        "tag" => (
            "one string of one line in parentheses after it",
            "#[tag(\"kind\")]",
        ),
        _ => (
            "one string of one line in parentheses after it",
            "#[description(\"The age at the first visit.\")]",
        ),
    };
    must(of, "must have", what).hint(phrase([Words("write "), Token(example)]))
}

/// What the grammar takes, after "must go on with".
fn expectation(e: ExpectedPart) -> Phrase {
    use Part::{Token, Words};
    match e {
        ExpectedPart::Value => "a value, such as a name, a number, or a call".into(),
        ExpectedPart::CallAfterPipe => phrase([
            Words("a function after "),
            Token("|>"),
            Words(", such as "),
            Token("filter(crp > 10)"),
        ]),
        ExpectedPart::FunctionName => phrase([Words("the name of a function after "), Token("::")]),
        ExpectedPart::OpeningParenthesis => {
            phrase([Token("("), Words(" after the function's name")])
        }
        ExpectedPart::CommaOrClosingParenthesis => phrase([Token(","), Words(" or "), Token(")")]),
        ExpectedPart::CommaOrClosingBracket => phrase([Token(","), Words(" or "), Token("]")]),
        ExpectedPart::CommaOrClosingBrace => phrase([Token(","), Words(" or "), Token("}")]),
        ExpectedPart::EntryName => {
            phrase([Words("a name and its value, such as "), Token("n: n()")])
        }
        ExpectedPart::ColonAfterEntryName => phrase([Token(":"), Words(" after the name")]),
        ExpectedPart::ParametersOfWorkflow => phrase([
            Words("the parameters in parentheses, such as "),
            Token("(reads: File)"),
        ]),
        ExpectedPart::ParameterName => phrase([
            Words("the name and the type of a parameter, such as "),
            Token("reads: File"),
        ]),
        ExpectedPart::ArgumentName => phrase([
            Words("the name and the type of an argument, such as "),
            Token("min_age: integer"),
        ]),
        ExpectedPart::AttributeWord => {
            phrase([Words("an attribute, such as "), Token("unit(\"mg/L\")")])
        }
        ExpectedPart::ClosingBracketOfAttribute => Token("]").into(),
        ExpectedPart::TypeOfParameter
        | ExpectedPart::TypeOfArgument
        | ExpectedPart::TypeOfMember(_)
        | ExpectedPart::MembersOf(_)
        | ExpectedPart::ClosingBraceAfterRules(_)
        | ExpectedPart::ConditionsOfAssertion
        | ExpectedPart::TypeOfResult
        | ExpectedPart::ValueOfConstant => {
            unreachable!("a sentence of its own")
        }
        ExpectedPart::Declaration => phrase([
            Words("the declaration that the attribute belongs to, such as "),
            Token("struct Visit { day: integer }"),
        ]),
        ExpectedPart::NameOf(MemberOf::Struct) => {
            phrase([Words("the name of the struct, such as "), Token("Visit")])
        }
        ExpectedPart::NameOf(MemberOf::Table) => {
            phrase([Words("the name of the table, such as "), Token("Visits")])
        }
        ExpectedPart::NameOf(MemberOf::Enum | MemberOf::Variant) => {
            phrase([Words("the name of the enum, such as "), Token("Kernel")])
        }
        ExpectedPart::NameOfParent => {
            phrase([Words("the name of a struct, such as "), Token("Svm")])
        }
        ExpectedPart::TypeAfterName => phrase([
            Token("="),
            Words(" and a type, as in "),
            Token("type Dose = double(min = 0)"),
        ]),
        ExpectedPart::MemberName(MemberOf::Enum) => {
            phrase([Words("the name of a variant, such as "), Token("Linear")])
        }
        ExpectedPart::MemberName(MemberOf::Struct | MemberOf::Variant) => phrase([
            Words("the name and the type of a field, such as "),
            Token("age: integer"),
        ]),
        ExpectedPart::MemberName(MemberOf::Table) => phrase([
            Words("the name and the type of a column, such as "),
            Token("age: integer"),
        ]),
        ExpectedPart::EndOfCondition => {
            phrase([Words("an operator, the next line, or "), Token("}")])
        }
        ExpectedPart::EndOfRule => phrase([Words("the next line, or "), Token("}")]),
        ExpectedPart::StepsOfWorkflow => {
            phrase([Token("{"), Words(" and the steps of the workflow")])
        }
        ExpectedPart::Step => {
            phrase([Words("a step, such as "), Token("sorted = sort(labs, crp)")])
        }
        ExpectedPart::ClosingBraceOfWorkflow => {
            phrase([Token("}"), Words(" after the last step of the workflow")])
        }
        ExpectedPart::EndOfStatement => phrase([
            Words("an operator, "),
            Token("|>"),
            Words(", or the next line"),
        ]),
    }
}
