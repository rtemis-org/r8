//! The record of a syntax error, worded once for every host: the requirement
//! and what the text holds, the line with a mark under the place, and the
//! corrected line, or how to write the text instead.

use std::ops::Range;

use rtemis_r8::diagnostic::{Condition, Diagnostic, Severity, StateKind, Suggestion};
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

use crate::error::{ExpectedPart, SyntaxError, SyntaxErrorKind as K};
use crate::habits::{after_if, habit, windows_path};
use crate::line_column;
use crate::metadata::{invalid_fault, value_fault};
use crate::parse::parse;
use crate::tree::{Call, StatementKind, ValueKind};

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
    /// [`SyntaxError::record`]. `None` where no one edit corrects the text, and for a
    /// rule with a name, whose corrected line is an example on a table `labs`.
    pub fn correction(&self, text: &str) -> Option<Correction> {
        match self.kind() {
            K::RuleBound { .. } => None,
            _ => self.read(text).3,
        }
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
            K::Expression(e)
                if matches!(
                    e.kind(),
                    P::Unexpected {
                        expected: rtemis_r8_parser::Expected::ClosingParenthesis,
                        found: TokenFound::Punctuation("|>")
                    }
                ) =>
            {
                (e.kind().code(), parenthesized())
            }
            K::Expression(e) if matches!(e.kind(), P::NameBackticksRequired { name } if matches!(&**name, "Inf" | "NaN")) =>
            {
                let written =
                    Part::Name(text[e.span().start as usize..e.span().end as usize].into());
                let fault = must("a number", "must be", "finite in r8's text");
                (e.kind().code(), fault.found(written))
            }
            K::Expression(e) => {
                let place = match e.kind() {
                    P::FunctionRenamed { .. } if in_rule(text, e.span()) => ExprPlace::Rule,
                    _ => ExprPlace::Calculation,
                };
                let worded = ParseFault::of(e, place);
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

    fn kind(&self) -> StateKind {
        StateKind::Syntax
    }

    fn severity(&self) -> Severity {
        Severity::Error
    }

    fn headline(&self, s: &dyn Syntax) -> String {
        let requirement = self.fault.requirement(s);
        let sentence = requirement.unwrap_or_else(|| self.fault.first_sentence(s));
        let mut chars = sentence.chars();
        let first = chars.next().map(|c| c.to_ascii_uppercase());
        first.into_iter().chain(chars).chain(['.']).collect()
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
    let pad = " ".repeat(display_width(&shown(&before)));
    let rest = &text[start..(at.end as usize).clamp(start, text.len())];
    let width = rest.lines().next().map_or(0, |l| display_width(&shown(l)));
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
        line: shown(whole[first..last].trim()),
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
    let held = &text[at.clone()];
    let ticked = |name: &str| format!("`{}`", name.replace('\\', "\\\\").replace('`', "\\`"));
    let spaces = |to: usize| text[..to].trim_end_matches(' ').len();
    // R's `na.omit`, a name that r8 reads up to its point.
    let goes_on = text[at.end..].starts_with('.');
    let new = match e.kind() {
        K::ArrowBinding { .. } => "=".into(),
        // The rule's body in the call that a rule without a name can stand in.
        K::RuleBound { .. } => {
            let line = text[at.start..].lines().next()?;
            let (open, close) = (line.find('{')?, line.rfind('}')?);
            if line[..open].contains(" when ") {
                return None;
            }
            let body = line.get(open + 1..close)?.trim();
            let new = format!("filter(labs, {body})");
            return Some((at.start..at.start + close + 1, new));
        }
        K::PipedNameWithoutCall { name } if !goes_on => format!("{name}()"),
        K::EntryBackticksRequired { name } => ticked(name),
        K::EntryBackticksUnnecessary { name } => name.to_string(),
        K::Unexpected {
            expected: ExpectedPart::ColonAfterEntryName,
            found: TokenFound::Punctuation("="),
        } => {
            return Some((spaces(at.start)..at.end, ":".into()));
        }
        // The functions of a calculation take their value in parentheses.
        K::PipelineMisplaced => {
            let script = parse(held).ok()?;
            let [s] = script.statements() else {
                return None;
            };
            let StatementKind::Value(v) = s.kind() else {
                return None;
            };
            let ValueKind::Pipeline { calls, .. } = v.kind() else {
                return None;
            };
            let is_known = |c: &Call| is_expression_function(c.name().name());
            calls.iter().all(is_known).then(|| v.call_form(held))?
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
        // `(labs |> filter(crp > 10))`, which takes no parentheses.
        K::Expression(_) if held.starts_with("|>") => {
            let open = unmatched(text[..at.start].char_indices().rev(), ')', '(')?;
            let after = text[at.end..].char_indices();
            let close = at.end + unmatched(after, '(', ')')?;
            // `mean(x |> map(.x + 1))` calls the function on the value of the calls.
            if text[..open].ends_with(|c: char| c.is_alphanumeric() || matches!(c, '_' | '`')) {
                let held = &text[open + 1..close];
                let ends = held.match_indices(',').map(|(i, _)| i);
                let piped = ends.chain([held.len()]).find_map(|end| {
                    let script = parse(&held[..end]).ok()?;
                    let [s] = script.statements() else {
                        return None;
                    };
                    let StatementKind::Value(v) = s.kind() else {
                        return None;
                    };
                    let ValueKind::Pipeline { calls, .. } = v.kind() else {
                        return None;
                    };
                    // `filter(crp > 10)` gives a table, which no calculation takes.
                    let is_of_array = |c: &Call| {
                        let at = c.span();
                        let c_text = &held[at.start as usize..at.end as usize];
                        match c.name().name() {
                            "map" => true,
                            "filter" => c_text.contains(".x") || c_text.contains('|'),
                            name => is_expression_function(name),
                        }
                    };
                    (calls.iter().all(is_of_array)).then(|| (end, v.call_form(held)))
                });
                let (end, new) = piped?;
                return Some((open + 1..open + 1 + end, new));
            }
            return Some((open..close + 1, text[open + 1..close].trim().to_string()));
        }
        K::Expression(e) => match e.kind() {
            P::LogicalOperatorIncomplete { op: Operator::And } => "&&".into(),
            P::LogicalOperatorIncomplete { .. } => "||".into(),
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

/// The place of the first `end` of `chars` that no `start` before it matches.
fn unmatched(chars: impl Iterator<Item = (usize, char)>, start: char, end: char) -> Option<usize> {
    let mut depth = 0;
    for (i, c) in chars {
        if c == start {
            depth += 1;
        } else if c == end && depth == 0 {
            return Some(i);
        } else if c == end {
            depth -= 1;
        }
    }
    None
}

/// Whether `before` ends in an operator of comparison.
fn is_compared(before: &str) -> bool {
    let before = before.trim_end();
    ["==", "!=", "<", "<=", ">", ">="]
        .iter()
        .any(|op| before.ends_with(op))
}

/// Whether the part `at` of `text` is in the braces of a `rule`.
fn in_rule(text: &str, at: SourceSpan) -> bool {
    let mut before = &text[..at.start as usize];
    let mut depth = 0;
    while let Some(i) = before.rfind(['{', '}']) {
        match (&before[i..=i], depth) {
            ("}", _) => depth += 1,
            (_, 0) if before[..i].trim_end().ends_with("rule") => return true,
            (_, 0) => {}
            _ => depth -= 1,
        }
        before = &before[..i];
    }
    false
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
        K::RuleBound { .. } => "rule_bound",
        K::NamespaceNotFirst => "namespace_not_first",
        K::MetadataNotFirst => "metadata_not_first",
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

/// `(labs |> filter(crp > 10))`: a pipeline in parentheses that are no call's.
fn parenthesized() -> Fault {
    must(
        "parentheses that call no function",
        "must hold",
        phrase([
            Part::Words("a calculation, not a pipeline of "),
            Part::Token("|>"),
            Part::Words(", which is written without parentheses"),
        ]),
    )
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
        Token("select(labs, [crp])"),
        Words(", or "),
        Token("filter(labs, crp > 10)"),
    ]))
}

fn fault(kind: &K) -> Fault {
    use Part::{Token, Words};
    let name = |n: &str| Part::Name(n.to_string());
    match kind {
        K::Expression(_) => unreachable!("the core words an expression"),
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
        K::RuleBound { name: n } => must(
            phrase([Words("the rule "), name(n)]),
            "must be",
            "written without a name inside a function, since this version of r8 does not read a rule with a name yet",
        )
        .hint(phrase([
            Words("write the rule where it is used, such as "),
            Token("filter(labs, age >= 18)"),
        ])),
        K::NamespaceNotFirst => must(Token("namespace"), "must stand", "before every other statement")
            .hint(phrase([
                Words("move the line to the top of the text, or directly below the block "),
                Token("metadata"),
            ])),
        K::MetadataNotFirst => must(
            phrase([Words("the block "), Token("metadata")]),
            "must stand",
            "once, at the top of the text",
        )
        .hint("move the block above every other line of code, or join it with the block there"),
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
        ExpectedPart::ClosingBraceOfRule => phrase([Words("an operator, or "), Token("}")]),
        ExpectedPart::EndOfStatement => phrase([
            Words("an operator, "),
            Token("|>"),
            Words(", or the next line"),
        ]),
    }
}
