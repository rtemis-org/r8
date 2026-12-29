//! A script with a mark in the place of each value that the user typed, for a reader that
//! must not have the values, such as a model on a server.
//!
//! `labs |> filter(patient == "MRN-004417")` becomes
//! `labs |> filter(patient == "<hidden 1>")`. Hidden are every comment and passage of prose; every text in quotes,
//! but for a word of r8's own that its place takes, such as `"left"`, and the name of a
//! column that the table there is known to have; each number that `==`, `!=`, or `in`
//! compares, also through a name that the script binds, or that the type of a parameter lists;
//! and each number of a statement that does not parse. Names, and every other number, stay:
//! that of `age > 60`, and that of a side which computes from a column, `id - 4417 == 0`.
//!
//! The messages about the script come from following the text with the marks, so that no part
//! of a message holds a value: r8 words each from the marks. A fault that the text with the
//! marks does not have in the same place has its code alone.

use std::collections::VecDeque;
use std::ops::Range;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex, PoisonError};

use rtemis_r8::diagnostic::Severity;
use rtemis_r8_lang::{
    Call, ParsedExpr, Script, ScriptArgument, SourceSpan, Statement, StatementKind,
    Value as Written, ValueKind, parse, statements,
};
use rtemis_r8_parser::{Operator, ParsedExprKind, ParsedType, ParsedTypeKind, passage_length};

use crate::follow::Followed;
use crate::known::{FileColumns, FileRead, KnownFiles};
use crate::session::{Failure, Session};

/// A script with marks in the place of its values ([`Session::hide()`]).
#[derive(Debug, Clone)]
#[non_exhaustive]
pub struct HiddenScript {
    /// The script with the marks, line for line.
    pub text: String,
    /// The errors and the warnings of the script.
    pub faults: Vec<HiddenFault>,
    /// What each statement gives, in order, as the text with the marks tells it. `None` where
    /// that text has an error that the script does not have.
    pub followed: Vec<Option<Followed>>,
}

/// A fault of a script whose values are hidden.
#[derive(Debug, Clone)]
#[non_exhaustive]
pub struct HiddenFault {
    /// The place in the script as the user wrote it.
    pub at: SourceSpan,
    /// The severity.
    pub severity: Severity,
    /// The condition of the fault, such as `rule_syntax`.
    pub code: String,
    /// The fault as r8 finds it in the text with the marks; `None` where that text has none of
    /// this condition in the same place.
    pub told: Option<Failure>,
}

impl HiddenFault {
    /// What a reader without the values learns of a fault that has no message.
    pub fn withheld(&self) -> String {
        format!(
            "r8 finds a fault here, `{}`, and withholds its message, which depends on a hidden \
             value.\n  Suggestion: ask the user what the message beside this line says",
            self.code
        )
    }
}

impl Session {
    /// `(text, values) -> script`: `text`, a script that this session follows from its start,
    /// with its values hidden. `values` are those that the marks stand for, in the order of
    /// their numbers, each as the script writes it: a value that is in it takes its mark, and
    /// a further one is added.
    pub fn hide(&self, text: &str, values: &mut Vec<String>) -> HiddenScript {
        let found = statements(text);
        let scripts: Vec<Option<Script>> = found
            .iter()
            .map(|s| {
                parse(part(text, s.span()))
                    .ok()
                    .filter(|_| s.error().is_none())
            })
            .collect();
        let compared = Compared::of(&scripts);
        let (mut session, answers) = self.recording();
        let mut followed: Vec<(Followed, Vec<Option<FileColumns>>)> = Vec::new();
        let mut changes: Vec<Change> = Vec::new();
        let mut parts = literals(text).into_iter().peekable();
        let mut hide = |of: Literal, source: &str| {
            let number = values.iter().position(|v| v == source).unwrap_or_else(|| {
                values.push(source.to_string());
                values.len() - 1
            });
            let new = of.marked(source, number + 1);
            changes.push(Change { at: of.at, new });
        };
        for (s, script) in found.iter().zip(&scripts) {
            let (start, end) = (s.span().start as usize, s.span().end as usize);
            let own = &text[start..end];
            // The words that r8 knows at the last text, which are those of its whole list, and
            // where that text ends in a list.
            let mut words = Vec::new();
            let mut list_end = None;
            let numbers = script.as_ref().map(|script| compared.numbers(script));
            while let Some(l) = parts.next_if(|l| l.at.start < end) {
                let source = &text[l.at.clone()];
                let stays = l.at.start >= start
                    && match l.kind {
                        Kind::Comment => false,
                        Kind::Text => {
                            let (from, to) = (l.at.start - start, l.at.end - start);
                            let goes_on = list_end.is_some_and(|end| own[end..from].trim() == ",");
                            if script.is_some() && !goes_on {
                                words = session.words_at(own, from);
                            }
                            let is_in_list = goes_on || own[..from].trim_end().ends_with('[');
                            list_end = is_in_list.then_some(to);
                            !holds_mark(source) && words.iter().any(|w| w == source)
                        }
                        Kind::Number => numbers.as_ref().is_some_and(|hidden| {
                            let at = l.at.start - start;
                            !hidden.iter().any(|h| h.contains(&at))
                        }),
                    };
                if !stays {
                    hide(l, source);
                }
            }
            if let Some(a) = &answers {
                a.take();
            }
            let f = session.follow(s, text);
            followed.push((f, answers.as_ref().map(|a| a.take()).unwrap_or_default()));
        }
        parts.for_each(|l| {
            let source = &text[l.at.clone()];
            hide(l, source);
        });
        let hidden = changed(text, &changes);
        let (faults, followed) = self.follow_hidden(&hidden, &changes, followed);
        HiddenScript {
            text: hidden,
            faults,
            followed,
        }
    }

    /// The faults of `followed`, the statements of a script, and what each statement gives, both
    /// from `hidden`, the script after `changes`. No value of `followed` enters the session that
    /// gives them, but the columns of files.
    fn follow_hidden(
        &self,
        hidden: &str,
        changes: &[Change],
        followed: Vec<(Followed, Vec<Option<FileColumns>>)>,
    ) -> (Vec<HiddenFault>, Vec<Option<Followed>>) {
        let mut session = self.clone();
        let found = statements(hidden);
        let is_same = found.len() == followed.len();
        let mut faults = Vec::new();
        let mut given = Vec::new();
        for (i, (mut real, columns)) in followed.into_iter().enumerate() {
            let mut told = Vec::new();
            let mut gives = None;
            if let Some(s) = found.get(i).filter(|_| is_same) {
                session.known = session
                    .known
                    .take()
                    .map(|k| Arc::new(Answers::given(k.folder(), columns)) as _);
                let f = session.follow(s, hidden);
                told.extend(f.failure.iter().chain(&f.warnings).cloned());
                let fails_alone = f.failure.is_some() && real.failure.is_none();
                gives = (!fails_alone).then_some(f);
            }
            given.push(gives);
            let all = real
                .failure
                .take()
                .into_iter()
                .chain(real.warnings.drain(..));
            faults.extend(all.map(|f| {
                let at = place(f.at, changes);
                let same = |t: &Failure| {
                    Some(t.at) == at
                        && t.error.code == f.error.code
                        && t.error.severity == f.error.severity
                };
                HiddenFault {
                    at: f.at,
                    severity: f.error.severity,
                    told: told.iter().position(same).map(|i| told.swap_remove(i)),
                    code: f.error.code.to_string(),
                }
            }));
        }
        (faults, given)
    }

    /// This session, and what it is told of files from here on.
    fn recording(&self) -> (Session, Option<Arc<Answers>>) {
        let mut session = self.clone();
        let answers = session.known.take().map(|files| {
            Arc::new(Answers {
                folder: files.folder().into(),
                files: Some(files),
                columns: Mutex::default(),
            })
        });
        session.known = answers.clone().map(|a| a as _);
        (session, answers)
    }
}

/// `(text, values) -> script`: `text`, a script with marks, with the values in their places.
/// `values` are those of [`Session::hide()`]. The refusal is for the writer of `text`.
pub fn restore(text: &str, values: &[String]) -> Result<String, String> {
    let mut changes = Vec::new();
    let mut end = 0;
    for l in literals(text) {
        bare_marks(text, end..l.at.start, values, &mut changes)?;
        end = l.at.end;
        let source = &text[l.at.clone()];
        if l.kind == Kind::Number || !holds_mark(source) {
            continue;
        }
        let inner = match l.kind {
            Kind::Comment => source.trim_matches(['#', '/', '"', '\n', '\r', ' ', '\t']),
            _ => l.inner(source),
        };
        let Some(n) = number_of(inner) else {
            return Err(not_alone(source));
        };
        let new = value_of(n, l.kind == Kind::Comment, values)?;
        // A text in other quotes, or without its last one, where the mark has both.
        let of = literals(new).into_iter().next();
        let of = of.filter(|_| l.kind != Kind::Comment);
        let new = match of {
            Some(of) if source.ends_with('"') && !new.starts_with(|c: char| c.is_ascii_digit()) => {
                match new.starts_with('"') && of.is_closed {
                    true => new.to_string(),
                    false => ["\"", &of.inner(new).replace('"', "\\\""), "\""].concat(),
                }
            }
            _ => new.to_string(),
        };
        changes.push(Change { at: l.at, new });
    }
    bare_marks(text, end..text.len(), values, &mut changes)?;
    changes.sort_by_key(|c| c.at.start);
    Ok(changed(text, &changes))
}

/// Adds the value of each mark that stands in `text` at `within` without quotes.
fn bare_marks(
    text: &str,
    within: Range<usize>,
    values: &[String],
    changes: &mut Vec<Change>,
) -> Result<(), String> {
    // The number of a mark is a literal of its own, so `within` ends before it.
    if !text[within.clone()].ends_with(BEGINS) {
        return Ok(());
    }
    let start = within.end - BEGINS.len();
    let end = text[start..]
        .find('>')
        .map_or(text.len(), |n| start + n + 1);
    if let Some(n) = number_of(&text[start..end]) {
        let new = value_of(n, false, values)?.to_string();
        changes.push(Change {
            at: start..end,
            new,
        });
    }
    Ok(())
}

/// The value of the mark `n`, a comment or no comment.
fn value_of(n: usize, is_comment: bool, values: &[String]) -> Result<&str, String> {
    let value = n.checked_sub(1).and_then(|i| values.get(i));
    let Some(value) = value else {
        return Err(format!(
            "`{}` must be a mark of the script, not a new one.\n  \
             Suggestion: write a value of your own as it is, such as `\"A\"` or `10`",
            mark(n)
        ));
    };
    if (value.starts_with(['#', '/']) || value.starts_with(PASSAGE)) != is_comment {
        let (form, written) = match is_comment {
            true => ("value", format!("\"{}\"", mark(n))),
            false => ("comment", format!("# {}", mark(n))),
        };
        return Err(format!(
            "`{}` must be written as a {form}, `{written}`, since it stands for a {form} of the \
             script.",
            mark(n)
        ));
    }
    Ok(value)
}

/// The refusal of `source`, a text or a comment that holds more than a mark.
fn not_alone(source: &str) -> String {
    let mark = mark(1);
    format!(
        "A mark must be the whole text in its quotes, `\"{mark}\"`, or the whole comment, \
         `# {mark}`. `{source}` holds more than a mark."
    )
}

const BEGINS: &str = "<hidden ";

/// The least mark on the line before a passage of prose and on the line after it.
const PASSAGE: &str = "\"\"\"";

/// The mark of the number `n`, from 1.
fn mark(n: usize) -> String {
    format!("{BEGINS}{n}>")
}

/// The number of the mark that `text` is.
fn number_of(text: &str) -> Option<usize> {
    let n = text.strip_prefix(BEGINS)?.strip_suffix('>')?;
    n.bytes()
        .all(|b| b.is_ascii_digit())
        .then(|| n.parse().ok())?
}

/// Whether a part of `text` has the form of a mark.
fn holds_mark(text: &str) -> bool {
    text.match_indices(BEGINS).any(|(i, _)| {
        let end = text[i..].find('>').map(|n| i + n + 1);
        end.is_some_and(|end| number_of(&text[i..end]).is_some())
    })
}

/// A part of a text that takes the place of another.
#[derive(Debug)]
struct Change {
    at: Range<usize>,
    new: String,
}

/// `text` after `changes`, which stand in its order.
fn changed(text: &str, changes: &[Change]) -> String {
    let mut out = String::with_capacity(text.len());
    let mut end = 0;
    for c in changes {
        out.push_str(&text[end..c.at.start]);
        out.push_str(&c.new);
        end = c.at.end;
    }
    out.push_str(&text[end..]);
    out
}

/// The place of `at` after `changes`; `None` for one that begins or ends within a change.
fn place(at: SourceSpan, changes: &[Change]) -> Option<SourceSpan> {
    let moved = |offset: u32| {
        let offset = offset as usize;
        let before = changes.iter().take_while(|c| c.at.end <= offset);
        let (old, new) = before.fold((0, 0), |(o, n), c| (o + c.at.len(), n + c.new.len()));
        let is_within = |c: &Change| c.at.start < offset && offset < c.at.end;
        (!changes.iter().any(is_within)).then(|| (offset - old + new) as u32)
    };
    Some(SourceSpan {
        start: moved(at.start)?,
        end: moved(at.end)?,
    })
}

fn part(text: &str, at: SourceSpan) -> &str {
    &text[at.start as usize..at.end as usize]
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Kind {
    /// A text in quotes, in those of another language too.
    Text,
    Number,
    /// `#`, `///`, or `//` to the end of the line, or a passage of prose with its marks.
    Comment,
}

/// A value or a comment that a text writes.
#[derive(Debug, Clone)]
struct Literal {
    kind: Kind,
    at: Range<usize>,
    /// Whether a text has its last quote.
    is_closed: bool,
}

impl Literal {
    /// What the literal `source` holds between its quotes.
    fn inner<'a>(&self, source: &'a str) -> &'a str {
        let mut chars = source.chars();
        chars.next();
        if self.is_closed {
            chars.next_back();
        }
        chars.as_str()
    }

    /// The mark `n` in the form of the literal `source`: its quotes or its `#`, so that the
    /// text has the same faults. A number becomes a text.
    fn marked(&self, source: &str, n: usize) -> String {
        let mark = mark(n);
        let last = source.chars().next_back().filter(|_| self.is_closed);
        match self.kind {
            Kind::Number => ["\"", &mark, "\""].concat(),
            // The mark `"""`, a mark of the value, and as many lines as the passage has.
            Kind::Comment if source.starts_with('"') => {
                let quotes = source.lines().next().unwrap_or_default().trim_end();
                let (least, end) = if self.is_closed { (2, quotes) } else { (1, "") };
                let lines = "\n".repeat(source.matches('\n').count().max(least) - 1);
                [quotes, "\n", &mark, &lines, end].concat()
            }
            Kind::Comment => {
                let rest =
                    source.trim_start_matches(if source.starts_with('/') { '/' } else { '#' });
                [&source[..source.len() - rest.len()], " ", &mark].concat()
            }
            Kind::Text => {
                let first = source.chars().next().into_iter();
                first.chain(mark.chars()).chain(last).collect()
            }
        }
    }
}

/// The texts, the numbers, and the comments of `text`, in order, also in a text that r8
/// refuses. A passage of prose alone goes on after its line. A name in backticks is none of
/// them.
fn literals(text: &str) -> Vec<Literal> {
    let mut found = Vec::new();
    let mut i = 0;
    while let Some(c) = text[i..].chars().next() {
        let rest = &text[i..];
        let line = &rest[..rest.find(['\n', '\r']).unwrap_or(rest.len())];
        let quote = match c {
            '"' | '\'' | '`' => Some(c),
            '“' | '”' => Some('”'),
            '‘' | '’' => Some('’'),
            _ => None,
        };
        let mut is_closed = true;
        let begins_line = text[..i].rsplit('\n').next().unwrap_or_default();
        let is_passage = rest.starts_with(PASSAGE)
            && begins_line.trim().is_empty()
            && line.trim_end().bytes().all(|c| c == b'"');
        let (kind, length) = if is_passage {
            let length = passage_length(rest);
            is_closed = length.is_some();
            let length = length.unwrap_or(rest.len());
            // A passage of two marks alone holds nothing.
            let is_empty = rest[..length]
                .bytes()
                .all(|c| c == b'"' || c.is_ascii_whitespace());
            ((!is_empty).then_some(Kind::Comment), length)
        } else if let Some(quote) = quote {
            let end = closing(&line[c.len_utf8()..], quote);
            is_closed = end.is_some();
            let length = end.map_or(line.len(), |n| c.len_utf8() + n);
            ((c != '`' || !is_closed).then_some(Kind::Text), length)
        } else if c == '#' && !rest.starts_with("#[") || rest.starts_with("//") {
            (Some(Kind::Comment), line.trim_end().len())
        } else if c.is_ascii_digit() {
            (Some(Kind::Number), number_length(line))
        } else if c.is_alphabetic() || c == '_' {
            let is_part = |c: char| c.is_alphanumeric() || c == '_';
            (None, line.find(|c| !is_part(c)).unwrap_or(line.len()))
        } else {
            (None, c.len_utf8())
        };
        let at = i..i + length;
        i = at.end;
        found.extend(kind.map(|kind| Literal {
            kind,
            at,
            is_closed,
        }));
    }
    found
}

/// The byte after the first `quote` of `text` that no `\` precedes.
fn closing(text: &str, quote: char) -> Option<usize> {
    let mut chars = text.char_indices();
    while let Some((i, c)) = chars.next() {
        match c {
            '\\' => _ = chars.next(),
            c if c == quote => return Some(i + c.len_utf8()),
            _ => {}
        }
    }
    None
}

/// The length of the number with which `text` begins, with the letters that r8 refuses in it:
/// `1.5e-3`, `004417`, and `10L`.
fn number_length(text: &str) -> usize {
    let mut before = ' ';
    let is_end = |c: char| {
        let is_sign = matches!(c, '+' | '-') && matches!(before, 'e' | 'E');
        before = c;
        !(c.is_alphanumeric() || matches!(c, '.' | '_') || is_sign)
    };
    text.find(is_end).unwrap_or(text.len())
}

/// The names of a script whose values `==`, `!=`, or `in` compares, and those of its
/// workflows, whose arguments a comparison can read.
struct Compared<'a> {
    names: Vec<&'a str>,
    workflows: Vec<&'a str>,
}

impl<'a> Compared<'a> {
    /// The names that a comparison in `scripts` reads, and those from which they are computed.
    fn of(scripts: &'a [Option<Script>]) -> Compared<'a> {
        let all = || scripts.iter().flatten().flat_map(Script::statements);
        let mut names = Vec::new();
        let mut workflows = Vec::new();
        let mut bound: Vec<(&str, &Written)> = Vec::new();
        for s in all() {
            of_statement(s, &mut |part| match part {
                Part::Expression(e) => {
                    compared_operands(e, &mut |operand| names_of(operand, &mut names));
                }
                Part::Bound(name, value) => bound.push((name, value)),
                Part::Call(_) | Part::Type(_) | Part::Unknown(_) => {}
            });
            if let StatementKind::Workflow(w) = s.kind() {
                workflows.push(w.name().name());
            }
        }
        let mut read = 0;
        while let Some(name) = names.get(read).copied() {
            read += 1;
            for (_, value) in bound.iter().filter(|(n, _)| *n == name) {
                let mut more = Vec::new();
                of_value(value, &mut |part| {
                    if let Part::Expression(e) = part {
                        names_of(e, &mut more);
                    }
                });
                more.retain(|n| !names.contains(n));
                names.extend(more);
            }
        }
        Compared { names, workflows }
    }

    /// The places in the statement `script` whose numbers are hidden.
    fn numbers(&self, script: &Script) -> Vec<Range<usize>> {
        let mut found = Vec::new();
        let mut add = |at: SourceSpan| found.push(at.start as usize..at.end as usize);
        for s in script.statements() {
            of_statement(s, &mut |part| match part {
                Part::Expression(e) => compared_operands(e, &mut |operand| {
                    // The numbers of `age %% 2 == 0` that compute from a column stay.
                    if !reads_column(operand) {
                        add(operand.span());
                    }
                }),
                Part::Bound(name, value) if self.names.contains(&name) => add(value.span()),
                Part::Call(c) if self.workflows.contains(&c.name().name()) => {
                    c.arguments().iter().for_each(|a| add(a.value().span()));
                }
                Part::Type(ty) => listed_values(ty, &mut add),
                Part::Unknown(at) => add(at),
                Part::Bound(..) | Part::Call(_) => {}
            });
        }
        found
    }
}

/// A part of a statement.
enum Part<'a> {
    Expression(&'a ParsedExpr),
    Call(&'a Call),
    /// A name and the value that a binding or a default gives it.
    Bound(&'a str, &'a Written),
    Type(&'a ParsedType),
    /// The place of a form that the walk does not know, whose numbers are all hidden.
    Unknown(SourceSpan),
}

/// Gives `take` each part of `s`.
fn of_statement<'a>(s: &'a Statement, take: &mut impl FnMut(Part<'a>)) {
    match s.kind() {
        StatementKind::Metadata(v) | StatementKind::Value(v) => of_value(v, take),
        StatementKind::Binding { name, value, .. } => {
            take(Part::Bound(name.name(), value));
            of_value(value, take);
        }
        StatementKind::Workflow(w) => {
            take(Part::Type(w.result()));
            for p in w.parameters() {
                take(Part::Type(p.ty()));
                if let Some(value) = p.default() {
                    take(Part::Bound(p.name().name(), value));
                }
            }
            w.steps().iter().for_each(|s| of_statement(s, take));
        }
        StatementKind::Arguments(arguments) => {
            for p in arguments.iter().map(ScriptArgument::parameter) {
                take(Part::Type(p.ty()));
                if let Some(value) = p.default() {
                    take(Part::Bound(p.name().name(), value));
                }
            }
        }
        StatementKind::Assertion(a) => {
            a.conditions()
                .iter()
                .for_each(|c| of_value(c.value(), take));
        }
        StatementKind::Namespace(_) => {}
        _ => take(Part::Unknown(s.span())),
    }
}

/// Gives `take` the call `c` and each part of its arguments.
fn of_call<'a>(c: &'a Call, take: &mut impl FnMut(Part<'a>)) {
    take(Part::Call(c));
    c.arguments().iter().for_each(|a| of_value(a.value(), take));
}

/// Gives `take` each expression and each call in `v`.
fn of_value<'a>(v: &'a Written, take: &mut impl FnMut(Part<'a>)) {
    match v.kind() {
        ValueKind::Expression(e) => take(Part::Expression(e)),
        ValueKind::Call(c) => of_call(c, take),
        ValueKind::List(items) => items.iter().for_each(|v| of_value(v, take)),
        ValueKind::Record(entries) => entries.iter().for_each(|e| of_value(e.value(), take)),
        ValueKind::Pipeline {
            input,
            calls,
            expression,
        } => {
            of_value(input, take);
            calls.iter().for_each(|c| of_call(c, take));
            if let Some(e) = expression {
                take(Part::Expression(e));
            }
        }
        ValueKind::Nothing | ValueKind::Variant { .. } => {}
        _ => take(Part::Unknown(v.span())),
    }
}

/// Gives `take` the place of each list of values that `ty` admits, `integer(values = [1, 2])`.
fn listed_values(ty: &ParsedType, take: &mut impl FnMut(SourceSpan)) {
    match &ty.kind {
        ParsedTypeKind::Optional(inner) => listed_values(inner, take),
        ParsedTypeKind::Table { braces, .. } => take(*braces),
        ParsedTypeKind::Named {
            members, limits, ..
        } => {
            members.iter().for_each(|m| listed_values(m, take));
            let lists = limits.iter().filter(|l| &*l.name == "values");
            lists.for_each(|l| take(l.value_span));
        }
    }
}

/// Gives `take` each operand in `e` of a comparison for equality.
fn compared_operands<'a>(e: &'a ParsedExpr, take: &mut impl FnMut(&'a ParsedExpr)) {
    use Operator as O;
    if let ParsedExprKind::Call { op, args } = e.kind()
        && matches!(
            op,
            O::StrictEq
                | O::StrictNe
                | O::LooseEq
                | O::LooseNe
                | O::In
                | O::Subset
                | O::Disjoint
                | O::Contains
        )
    {
        args.iter().for_each(&mut *take);
    }
    for x in e.operands() {
        compared_operands(x, take);
    }
}

/// Adds the names that `e` reads to `names`.
fn names_of<'a>(e: &'a ParsedExpr, names: &mut Vec<&'a str>) {
    if let ParsedExprKind::SessionValue(of) | ParsedExprKind::Path(of) = e.kind()
        && let Some((name, _)) = of.first()
        && !names.contains(&&**name)
    {
        names.push(name);
    }
    e.operands().iter().for_each(|x| names_of(x, names));
}

/// Whether `e` reads a column or the item of a function.
fn reads_column(e: &ParsedExpr) -> bool {
    matches!(
        e.kind(),
        ParsedExprKind::Path(_) | ParsedExprKind::Element(_)
    ) || e.operands().iter().any(reads_column)
}

/// The columns of the files that the statements of one text read, in the order of the reads:
/// kept as the host gives them, or given again for the same statement with marks, whose paths
/// name no file. The names of files are never given.
#[derive(Debug)]
struct Answers {
    folder: PathBuf,
    /// The host's files, whose answers are kept; `None` where the kept ones are given.
    files: Option<Arc<dyn KnownFiles>>,
    columns: Mutex<VecDeque<Option<FileColumns>>>,
}

impl Answers {
    fn given(folder: &Path, columns: Vec<Option<FileColumns>>) -> Answers {
        Answers {
            folder: folder.into(),
            files: None,
            columns: Mutex::new(columns.into()),
        }
    }

    /// The answers kept so far, which it forgets.
    fn take(&self) -> Vec<Option<FileColumns>> {
        let mut kept = self.columns.lock().unwrap_or_else(PoisonError::into_inner);
        std::mem::take(&mut *kept).into()
    }
}

impl KnownFiles for Answers {
    fn folder(&self) -> &Path {
        &self.folder
    }

    fn columns(&self, read: &FileRead) -> Option<FileColumns> {
        let given = self.files.as_ref().map(|files| files.columns(read));
        let mut kept = self.columns.lock().unwrap_or_else(PoisonError::into_inner);
        match given {
            Some(columns) => {
                kept.push_back(columns.clone());
                columns
            }
            None => kept.pop_front().flatten(),
        }
    }

    fn beside(&self, _: &str, _: &str) -> Vec<String> {
        Vec::new()
    }
}

#[cfg(test)]
pub(crate) mod tests;
