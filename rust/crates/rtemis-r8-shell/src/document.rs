//! What a statement gives, as JSON documents for a reader outside r8, such as the script
//! of a web page.
//!
//! Each output is a document of its own, so that a host shows it as it comes, and a last
//! one ends the statement. The core words and lays out every text, and the host draws it:
//! a span is `[text, role]`, and a table is a page of its cells as texts. A place is a
//! line, from 0, and the UTF-16 units before it there, as an editor counts. A reader
//! skips a document whose `kind` it does not know.

use rtemis_r8::chart::Chart;
use rtemis_r8::diagnostic::{Diagnostic, Severity, styled};
use rtemis_r8::layout::Decimals;
use rtemis_r8::message::cut_text;
use rtemis_r8::table::owned::{Cells, OwnedColumn, PageColumn, TablePage};
use rtemis_r8::text::{self, Line, Role, Span, Text};
use rtemis_r8_lang::SourceSpan;
use serde_json::{Value as Json, json};

use crate::banner::{LOGO, LOGO_WIDTH, page_lines, shade};
use crate::help::{HelpPart, HelpText};
use crate::highlight::Highlight;
use crate::{
    CallHelp, ColumnSummary, Completion, Entry, Failure, Session, Value, column_summaries, editing,
    message_text,
};

pub mod typed;

/// One output of a statement, or the end of one.
#[derive(Debug)]
#[non_exhaustive]
pub enum OutputDocument<'a> {
    /// The start of a statement, the first document that it gives.
    Started {
        /// The statement in the text that runs.
        at: SourceSpan,
        /// The text that runs.
        text: &'a str,
    },
    /// A page of a table, which the host keeps under the number `output`.
    Table {
        /// The number by which the reader asks for another page.
        output: usize,
        /// The page.
        page: &'a TablePage,
    },
    /// A value that is no table, as the prompt prints it.
    Value(&'a Text),
    /// A chart, with the line that the prompt prints for it.
    Chart(&'a Chart, &'a Text),
    /// The line of a name that takes a value.
    Binding(&'a Diagnostic),
    /// A message of a statement that goes on.
    Message(&'a Diagnostic),
    /// The error that ends the text `text`.
    Error {
        /// The error, with its place and the edit that corrects it.
        failure: &'a Failure,
        /// The text that ran.
        text: &'a str,
    },
    /// The end of a statement.
    Ended(End<'a>),
}

/// How a statement ended.
#[derive(Debug)]
#[non_exhaustive]
pub enum End<'a> {
    /// It ran whole.
    Whole {
        /// Its entry in the log of the session.
        entry: &'a Entry,
        /// The position of the entry, from 0.
        position: usize,
        /// The statement in the text that ran.
        at: SourceSpan,
        /// The text that ran.
        text: &'a str,
        /// A table that it gave or bound, in one line, `table, 344 rows × 8 columns`.
        table: Option<&'a str>,
    },
    /// An error ended it, which has a document of its own.
    Failed,
    /// The user stopped it.
    Stopped,
    /// r8 itself ended with it, and the page started r8 again.
    Restarted {
        /// Whether the user stopped the statement, which a page without shared memory does
        /// by a new start. Otherwise the statement ended r8, as where the memory is full.
        is_stopped: bool,
        /// The names whose values the page could not restore.
        lost: &'a [&'a str],
    },
    /// A fault of r8 at this place ended it, `calculation.rs:47`.
    Fault(&'a str),
}

impl OutputDocument<'_> {
    /// `(document, statement) -> json`: the document of the statement `statement` of the
    /// text that runs, from 0.
    pub fn json(&self, statement: usize) -> String {
        let mut of = match self {
            OutputDocument::Started { at, text } => {
                json!({"kind": "started", "at": range(text, *at)})
            }
            OutputDocument::Table { output, page } => self::page(*output, page),
            OutputDocument::Value(text) => json!({"kind": "value", "lines": lines(&text.lines)}),
            OutputDocument::Chart(chart, text) => json!({
                "kind": "chart",
                "lines": lines(&text.lines),
                "chart": chart.document(),
            }),
            OutputDocument::Binding(m) => message("binding", m),
            OutputDocument::Message(m) => message("message", m),
            OutputDocument::Error { failure, text } => {
                let mut of = message("error", &failure.error);
                of["at"] = range(text, failure.at);
                of["correction"] = match &failure.correction {
                    Some(c) => json!({"at": range(text, c.at), "new": c.new}),
                    None => Json::Null,
                };
                of
            }
            OutputDocument::Ended(end) => ended(end),
        };
        of["statement"] = json!(statement);
        of.to_string()
    }
}

/// `(output, page) -> json`: another page of the table that the host keeps under the
/// number `output`.
pub fn page_json(output: usize, page: &TablePage) -> String {
    self::page(output, page).to_string()
}

/// `(output, page) -> document`: a page of the table that the host keeps under the number
/// `output`, as [`page_json()`] writes it.
pub fn page(output: usize, page: &TablePage) -> Json {
    let mut of = table(page);
    of["output"] = json!(output);
    of
}

/// `help -> json`: a help in its lines, each part with what it is.
pub fn help_json(help: &HelpText) -> String {
    let line = |line: &Vec<(HelpPart, String)>| -> Json {
        let part = |(part, text): &(HelpPart, String)| json!([text, part_name(*part)]);
        line.iter().map(part).collect()
    };
    let lines: Json = help.lines.iter().map(line).collect();
    json!({"kind": "help", "topic": help.topic, "title": help.title, "lines": lines}).to_string()
}

/// `() -> json`: what a prompt shows as it starts, for a page: the logo in lines of at most
/// `width` characters, whose columns go from the first of `colors` to the second, and the
/// lines that stand beside it from its second line on.
pub fn banner_json() -> String {
    let lines: Json = page_lines().iter().map(|line| spans(line)).collect();
    let colors = [0, LOGO_WIDTH - 1].map(|column| shade(column).hex());
    let logo: Vec<_> = LOGO.lines().collect();
    json!({
        "kind": "banner", "logo": logo, "width": LOGO_WIDTH, "colors": colors, "lines": lines,
    })
    .to_string()
}

/// `message -> json`: a message that belongs to no statement, such as the one of a topic
/// that no help explains.
pub fn message_json(text: &str, severity: Severity) -> String {
    let lines = lines(&styled::message_text(text, severity).lines);
    json!({"kind": "message", "severity": severity_name(severity), "lines": lines}).to_string()
}

/// `message -> json`: the message of a session that `:reset` started over, with
/// `is_reset`: the positions of statements that `reads` names start at 0 again.
pub fn reset_json(text: &str) -> String {
    let lines = lines(&styled::message_text(text, Severity::Info).lines);
    let severity = severity_name(Severity::Info);
    json!({"kind": "message", "severity": severity, "lines": lines, "is_reset": true}).to_string()
}

/// `(text, completions) -> json`: the completions of `text`, each with the part of it that
/// it replaces, and the closing half of a bracket or a quote that it opens, which follows the
/// cursor; `""` for none.
pub fn completions_json(text: &str, completions: &[Completion]) -> String {
    let of = |c: &Completion| {
        let (at, closing) = editing::completion_place(text, c);
        let closing = closing.map(String::from).unwrap_or_default();
        json!({"text": c.text, "at": range(text, at), "closing": closing, "about": c.about})
    };
    let of: Json = completions.iter().map(of).collect();
    json!({"kind": "completions", "completions": of}).to_string()
}

/// The completions of a condition at most. The list narrows with each character.
const MOST_COMPLETIONS: usize = 100;

/// `(session, call, condition, cursor) -> document`: what a field needs while a user writes
/// `condition` in it, with the cursor at a byte of it. `session` and `call` are those of
/// [`Session::at_condition()`], so that the field does what the prompt does inside
/// `labs |> filter()`: the `parts` of the text, each with what it is; the `completions`, each
/// with the UTF-16 units `at` that it replaces and the `closing` half after the cursor; the
/// opening halves that take along their closing half at the cursor, in `opens`; those that,
/// typed at the cursor, move `over` the same character; and whether Backspace removes a pair.
pub fn condition(session: &Session, call: &str, condition: &str, cursor: usize) -> Json {
    let text = [call, condition, ")"].concat();
    let (from, at) = (call.len(), call.len() + cursor);
    let mut end = 0;
    let mut parts = Vec::new();
    for (part, of) in session.highlight(&text, Some(at)) {
        let start = end.max(from);
        end += of.len();
        let of = text.get(start..end.min(from + condition.len()));
        if let Some(of) = of.filter(|t| !t.is_empty()) {
            parts.push(json!([of, part_name(HelpPart::Code(part))]));
        }
    }
    let units = |byte: u32| place(condition, byte as usize - from).1;
    let completions = session.completions(&text, at).into_iter().filter_map(|c| {
        // `filter()` has arguments that are no part of a condition.
        if c.text.ends_with(" = ") {
            return None;
        }
        let (at, closing) = editing::completion_place(&text, &c);
        let closing = closing.map(String::from).unwrap_or_default();
        let at = [units(at.start), units(at.end)];
        Some(json!({"text": c.text, "at": at, "closing": closing, "about": c.about}))
    });
    let completions: Json = completions.take(MOST_COMPLETIONS).collect();
    let takes = editing::takes_closing_half(&text, at);
    let opens = editing::PAIRS.iter().filter(|_| takes);
    let opens: serde_json::Map<_, _> = opens
        .map(|(open, close)| (open.to_string(), json!(close)))
        .collect();
    let [before, after] = [
        condition[..cursor].chars().last(),
        condition[cursor..].chars().next(),
    ];
    let over = after.filter(|c| {
        editing::PAIRS.iter().any(|(_, close)| close == c) && editing::is_typed_over(&text, at, *c)
    });
    let is_pair = editing::PAIRS
        .iter()
        .any(|(o, c)| Some(*o) == before && Some(*c) == after);
    json!({
        "parts": parts, "completions": completions, "opens": opens, "over": over,
        "is_pair": is_pair && editing::is_removed_as_pair(&text, at),
    })
}

/// `is_complete -> json`: whether a text runs as it stands, or goes on in a further line.
pub fn is_complete_json(is_complete: bool) -> String {
    json!({"kind": "is_complete", "is_complete": is_complete}).to_string()
}

/// `call -> json`: the function in whose parentheses a user writes, and its
/// arguments, each with its help; without a function where the place is in no call.
pub fn call_help_json(call: Option<&CallHelp>) -> String {
    let Some(call) = call else {
        return json!({"kind": "call_help", "function": null}).to_string();
    };
    let argument = |(name, about): &(String, String)| json!({"name": name, "about": about});
    let arguments: Json = call.arguments.iter().map(argument).collect();
    json!({
        "kind": "call_help",
        "function": call.function,
        "about": call.about,
        "arguments": arguments,
        "active": call.active,
    })
    .to_string()
}

/// `session -> document`: the names that hold a value, as [`values()`] gives them.
pub fn values_json(session: &Session, width: usize) -> String {
    of_kind("values", values(session, width))
}

/// `(session, name, from, count) -> document`: columns of the table that `name` holds, as
/// [`columns()`] gives them.
pub fn columns_json(session: &Session, name: &str, from: usize, count: usize) -> String {
    of_kind("columns", columns(session, name, from, count))
}

/// `(session, name) -> document`: each factor of the table that `name` holds, with its
/// levels in order, which are values of the data, so that a sensitive column is left out. A
/// name that holds no table has none.
pub fn levels_json(session: &Session, name: &str) -> String {
    let mut columns = Vec::new();
    if let Some(Value::Table(t)) = session.get(name) {
        let sensitive = t.sensitive_columns();
        for (name, column) in t.names().iter().zip(t.columns()) {
            if let OwnedColumn::Factor(x) = column
                && !sensitive.iter().any(|(s, _)| s == name)
            {
                let (levels, ordered) = (&x.levels()[..], x.is_ordered());
                columns.push(json!({"name": name, "levels": levels, "is_ordered": ordered}));
            }
        }
    }
    of_kind("levels", json!({"columns": columns}))
}

/// `session -> document`: the statements that ran, each with the name that it bound and
/// the positions, from 0, of those that it read. An empty log states it in `message`.
pub fn log_json(session: &Session) -> String {
    let log = session.log();
    let entry = |e: &Entry| json!({"text": e.text(), "name": e.name(), "reads": e.reads()});
    let entries: Vec<Json> = log.entries().iter().map(entry).collect();
    let none = entries.is_empty().then(|| log.text());
    of_kind("log", json!({"entries": entries, "message": none}))
}

fn of_kind(kind: &str, members: Json) -> String {
    let mut of = json!({"kind": kind});
    if let (Json::Object(of), Json::Object(members)) = (&mut of, members) {
        of.extend(members);
    }
    of.to_string()
}

/// `(entry, position) -> members`: what a statement that ran whole did, from its entry at
/// `position` of the log: the name that it bound, and the positions of those that it read.
pub fn ran(entry: &Entry, position: usize) -> Json {
    json!({
        "state": "value",
        "name": entry.name(),
        "position": position,
        "reads": entry.reads(),
    })
}

/// `(session, width) -> members`: the names that hold a value, each with the line that
/// `:values` prints of its value in `width` characters, and the number of columns of a
/// table. A session without a name states it in `message`.
pub fn values(session: &Session, width: usize) -> Json {
    let value = |(name, value): (&str, &Value)| {
        let columns = match value {
            Value::Table(t) => Some(t.columns().len()),
            _ => None,
        };
        json!({"name": name, "line": cut_text(&value.line(), width), "columns": columns})
    };
    let values: Vec<Json> = session.bindings().map(value).collect();
    let none = values.is_empty().then(|| session.values(width));
    json!({"values": values, "message": none})
}

/// `(session, name, from, count) -> members`: at most `count` columns of the table that
/// `name` holds, from the position `from`, without a cell of them, and the number of all.
/// A name that holds no table has none.
pub fn columns(session: &Session, name: &str, from: usize, count: usize) -> Json {
    let (all, columns) = match session.get(name) {
        Some(Value::Table(t)) => (t.columns().len(), column_summaries(t, from, count)),
        _ => (0, Vec::new()),
    };
    let columns: Json = columns.iter().map(column_members).collect();
    json!({"count": all, "columns": columns})
}

fn column_members(c: &ColumnSummary) -> Json {
    json!({
        "name": c.name,
        "type": c.ty,
        "unit": c.unit,
        "description": c.description,
    })
}

/// The CSS declarations of each styled role on a light and on a dark page, by the names that
/// the spans and the columns of a document state.
pub fn role_styles() -> Json {
    let of = |(role, [light, dark]): (Role, [String; 2])| {
        (
            role.name().to_string(),
            json!({"light": light, "dark": dark}),
        )
    };
    Json::Object(text::role_styles().map(of).collect())
}

/// The document of [`role_styles()`], for a page that draws the other documents.
pub fn role_styles_json() -> String {
    of_kind("role_styles", json!({"styles": role_styles()})).to_string()
}

fn table(page: &TablePage) -> Json {
    let columns: Json = page.page.iter().map(column).collect();
    json!({
        "kind": "table",
        "header": spans(&page.header.spans),
        "rows": page.rows,
        "columns": page.columns,
        "first_row": page.row_range.start,
        "first_column": page.first_column,
        "first_number": page.first_number,
        "missing_word": page.missing_word,
        "page": columns,
        "rules": lines(&page.rules),
    })
}

/// A column of a page: a sensitive one has no cells, and a missing cell is `null`.
fn column(c: &PageColumn) -> Json {
    let mut of = json!({
        "name": c.name,
        "type": c.ty,
        "role": c.role.name(),
        "unit": c.unit,
        "qualifier": c.qualifier,
        "description": c.description,
        "missing": c.missing,
        "missing_text": c.missing_text,
        "is_number": c.is_number,
    });
    match c.decimals {
        Some(Decimals::Each) => of["decimals"] = json!("each"),
        Some(Decimals::Same(d)) => of["decimals"] = json!(d),
        None => {}
    }
    if let Some(lines) = &c.plot {
        of["plot"] = json!(lines);
    }
    match &c.cells {
        Cells::Withheld => of["sensitive"] = json!(true),
        Cells::Texts { shown, exact } => {
            of["cells"] = json!(shown);
            if !exact.is_empty() {
                of["exact"] = json!(exact);
            }
        }
    }
    of
}

fn message(kind: &str, m: &Diagnostic) -> Json {
    json!({
        "kind": kind,
        "severity": severity_name(m.severity),
        "code": m.code,
        "headline": m.headline,
        "lines": lines(&styled::message_text(&message_text(m), m.severity).lines),
    })
}

fn ended(end: &End) -> Json {
    let told = |state: &str, text: &str| {
        let lines = lines(&styled::message_text(text, Severity::Error).lines);
        json!({"kind": "ended", "state": state, "lines": lines})
    };
    match end {
        End::Whole {
            entry,
            position,
            at,
            text,
            table,
        } => {
            let mut of = ran(entry, *position);
            of["kind"] = json!("ended");
            of["at"] = range(text, *at);
            of["table"] = json!(table);
            of
        }
        End::Failed => json!({"kind": "ended", "state": "failed"}),
        End::Stopped => told("stopped", &crate::stopped_text()),
        End::Restarted { is_stopped, lost } => {
            let state = if *is_stopped { "stopped" } else { "lost" };
            told(state, &crate::restarted_text(*is_stopped, lost))
        }
        End::Fault(place) => told("fault", &crate::fault_text(place, true)),
    }
}

fn severity_name(severity: Severity) -> &'static str {
    match severity {
        Severity::Error => "error",
        Severity::Warning => "warning",
        Severity::Info => "info",
    }
}

fn lines(lines: &[Line]) -> Json {
    let line = |l: &Line| match l.indent() {
        indent if indent.is_empty() => spans(&l.spans),
        indent => {
            let all = [&[Span::new(indent, Role::Plain)], &l.spans[..]].concat();
            spans(&all)
        }
    };
    lines.iter().map(line).collect()
}

fn spans(spans: &[Span]) -> Json {
    let span = |s: &Span| json!([s.text, s.role.name()]);
    spans.iter().map(span).collect()
}

fn part_name(part: HelpPart) -> &'static str {
    match part {
        HelpPart::Plain | HelpPart::Code(Highlight::Plain) => "plain",
        HelpPart::Strong => "strong",
        HelpPart::Muted => "muted",
        HelpPart::Function | HelpPart::Code(Highlight::Function) => "function",
        HelpPart::Argument => "argument",
        HelpPart::Code(Highlight::String) => "string",
        HelpPart::Code(Highlight::Number) => "number",
        HelpPart::Code(Highlight::Constant) => "constant",
        HelpPart::Code(Highlight::Word) => "word",
        HelpPart::Code(Highlight::Comment) => "comment",
        HelpPart::Code(Highlight::SessionValue) => "session_value",
        HelpPart::Code(Highlight::Parameter) => "parameter",
        HelpPart::Code(Highlight::Unknown) => "unknown",
        HelpPart::Code(Highlight::Error) => "error",
    }
}

/// The places of the bytes `at` of `text`.
fn range(text: &str, at: SourceSpan) -> Json {
    let place = |offset: u32| {
        let (line, character) = place(text, offset as usize);
        json!({"line": line, "character": character})
    };
    json!({"start": place(at.start), "end": place(at.end)})
}

/// The starts of the lines of `text`, each of which `\n`, `\r\n`, or `\r` ends.
fn line_starts(text: &str) -> impl Iterator<Item = usize> {
    let bytes = text.as_bytes();
    let ends = move |i: &usize| match bytes[*i] {
        b'\n' => true,
        b'\r' => bytes.get(i + 1) != Some(&b'\n'),
        _ => false,
    };
    [0].into_iter()
        .chain((0..bytes.len()).filter(ends).map(|i| i + 1))
}

/// `(text, byte) -> (line, units)`: the line of a byte of `text`, from 0, and the UTF-16
/// units before it there.
pub fn place(text: &str, offset: usize) -> (usize, usize) {
    let before = line_starts(text).take_while(|start| *start <= offset);
    let (line, start) = before.enumerate().last().unwrap_or_default();
    (line, text[start..offset].encode_utf16().count())
}

/// `(text, line, units) -> byte`: the byte of a place of `text`: one past the end of its
/// line is that end, and one past the last line the end of the text.
pub fn offset(text: &str, line: usize, character: usize) -> usize {
    let Some(start) = line_starts(text).nth(line) else {
        return text.len();
    };
    let of = text[start..].split(['\r', '\n']).next().unwrap_or_default();
    let mut units = 0;
    let before = of.chars().take_while(|c| {
        units += c.len_utf16();
        units <= character
    });
    start + before.map(char::len_utf8).sum::<usize>()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_place_counts_utf_16_units_from_its_line() {
        let text = "a\r\né日😀b\rc\n";
        for (c, at) in [('é', (1, 0)), ('😀', (1, 2)), ('b', (1, 4)), ('c', (2, 0))] {
            let byte = text.find(c).expect("the character");
            assert_eq!(place(text, byte), at, "{c}");
            assert_eq!(offset(text, at.0, at.1), byte, "{c}");
        }
        assert_eq!(place(text, text.len()), (3, 0));
        assert_eq!(offset(text, 0, 9), 1);
        assert_eq!(offset(text, 9, 0), text.len());
        // A place within a character of two units is the start of the character.
        assert_eq!(offset(text, 1, 3), text.find('😀').expect("the character"));
    }

    /// A session, and the text before a condition on a table of it with the columns `id`,
    /// `my dose`, and `other_1` to `other_4998`.
    fn at_condition(columns: usize) -> (Session, String) {
        let name = format!("r8-condition-{}-{columns}.csv", std::process::id());
        let file = std::env::temp_dir().join(name);
        let others = |of: fn(usize) -> String| (1..columns - 1).map(of).collect::<String>();
        let names = others(|n| format!(",other_{n}"));
        std::fs::write(
            &file,
            format!("id,my dose{names}\na,1.5{}\n", others(|_| ",2".into())),
        )
        .expect("a file");
        let mut session = Session::new();
        let path = crate::tests::path_text(&file);
        let read = format!("labs = read_table(\"{path}\")\ncutoff = 1");
        let mut said = crate::Transcript::default();
        session.run(&read, &mut said).expect("a table");
        std::fs::remove_file(&file).expect("the file");
        let Some(Value::Table(table)) = session.get("labs").cloned() else {
            panic!("a table");
        };
        session.at_condition(table, "labs")
    }

    #[test]
    fn a_condition_has_the_colors_the_completions_and_the_pairs_of_the_prompt() {
        let (session, call) = at_condition(4);
        // The text before `|` and the one after it, with the cursor between them.
        let of = |text: &str| {
            let cursor = text.find('|').expect("a cursor");
            condition(&session, &call, &text.replacen('|', "", 1), cursor)
        };
        let words = |of: &Json| -> Vec<String> {
            let all = of["completions"].as_array().expect("completions");
            let word = |c: &Json| c["text"].as_str().expect("a text").to_string();
            all.iter().map(word).collect()
        };
        let whole = of("`my dose` > mean(other_1, skip_missing = true)|");
        assert_eq!(
            whole["parts"],
            json!([
                ["`my dose` > ", "plain"],
                ["mean", "function"],
                ["(other_1, skip_missing = ", "plain"],
                ["true", "constant"],
                [")", "plain"],
            ])
        );
        assert_eq!(
            of("@nowhere > 1|")["parts"][0],
            json!(["@nowhere", "unknown"])
        );

        // A column, in backticks where its name needs them, and a function with both brackets.
        assert_eq!(words(&of("oth|")), ["other_1", "other_2"]);
        let dose = of("id == \"é\" && my|");
        assert_eq!(dose["completions"][0]["text"], "`my dose`");
        assert_eq!(dose["completions"][0]["at"], json!([13, 15]));
        let mean = &of("mea|")["completions"][0];
        assert_eq!(
            (&mean["text"], &mean["closing"]),
            (&json!("mean("), &json!(")"))
        );
        assert_eq!(words(&of("@cut|")), ["cutoff"]);
        assert_eq!(words(&of("mean(other_1, |)"))[0], "skip_missing = true");
        // The arguments of `filter()` are no part of the condition.
        assert!(
            !words(&of("|")).iter().any(|w| w.contains("verbosity")),
            "{:?}",
            words(&of("|"))
        );

        let keys = |text: &str| {
            let of = of(text);
            let opens = of["opens"].as_object().expect("pairs").len();
            (opens, of["over"].clone(), of["is_pair"] == true)
        };
        assert_eq!(keys("mean(|)"), (5, json!(")"), true));
        assert_eq!(keys("mean(other_1|"), (5, Json::Null, false));
        assert_eq!(keys("(mean(id|)"), (5, Json::Null, false));
        assert_eq!(keys("id == \"|\""), (0, json!("\""), true));
        assert_eq!(keys("|id"), (0, Json::Null, false));
    }
}
