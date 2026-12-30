//! r8 in the browser: a session whose outputs are documents of JSON, for the script of a
//! page. `src/main.rs` exports its functions from a module of WebAssembly.

mod given;
mod guard;
mod levels;
mod typed;
mod whole;

use std::cell::RefCell;
use std::collections::BTreeMap;
use std::ops::Range;

use rtemis_r8::diagnostic::{Diagnostic, Severity, Suggestion};
use rtemis_r8::problem::R8Syntax;
use rtemis_r8::table::owned::PageOptions;
use rtemis_r8::table::view::{STOPPED, Viewers};
use rtemis_r8_lang::SourceSpan;
use rtemis_r8_shell::document::viewer::{keep, unanswered_json, view_json, viewer_json};
use rtemis_r8_shell::document::{
    End, OutputDocument, call_help_json, columns_json, completions_json, help_json,
    is_complete_json, levels_json, log_json, message_json, offset, page_json, reset_json,
    value_json, values_json,
};
use rtemis_r8_shell::server::Local;
use rtemis_r8_shell::{
    Command, Entry, HelpText, HelpTitle, Session, Sink, Transcript, TypeLabel, Value,
    call_fault_text, stopped_text,
};

pub use given::GiveBytes;
use guard::{Ended, guarded};
pub use rtemis_r8_shell::document::{banner_json, role_styles_json};
use typed::Held;
pub use typed::TakeBytes;
pub use whole::{files_of_open, files_of_text};

/// The rows and the columns of a table that its output shows. The page asks for others.
const FIRST_PAGE: (usize, usize) = (50, 20);
/// The characters of a line of a table and of the structure of a value.
const WIDTH: usize = 80;

/// The answer for an output whose table the page let go.
const GONE: &str = "This output was cleared, so that r8 cannot show more of its table. Each name \
                    keeps its value.\n  Suggestion: run the statement again";

/// What a page has in the place of a directory that is not there.
const NO_DIRECTORIES: &str = "name one of the files added to this page with `File()`; in the \
                              browser, r8 has these files, and no directories";

/// The answer to a call of the page while another call goes on.
const BUSY: &str = "r8 still runs a statement.\n  \
                    Suggestion: ask again once the statement has ended";

/// `(host, send, call)`: gives `call` the host and `send`, which takes its documents. A
/// call that `send` itself makes finds the host in use, and gets a message in place of
/// its answer.
pub fn with_host(
    host: &RefCell<Host>,
    send: &mut dyn FnMut(String),
    call: impl FnOnce(&mut Host, &mut dyn FnMut(String)),
) {
    match host.try_borrow_mut() {
        Ok(mut host) => call(&mut host, send),
        Err(_) => send(message_json(BUSY, Severity::Error)),
    }
}

/// `call -> document`: the answer of `call`, or the message of the stop or of the fault of
/// r8 that ended it, after which the session goes on.
fn answered(call: impl FnOnce() -> String) -> String {
    let error = |text: &str| message_json(text, Severity::Error);
    match guarded(call) {
        Ended::Whole(document) => document,
        Ended::Stopped => error(&stopped_text()),
        Ended::Fault(place) => error(&call_fault_text(&place)),
    }
}

/// Where the messages say that a command of the terminal has no use.
const PLACE: &str = "on a web page";

/// A session, and the tables that the page holds: those of outputs, and those of typed
/// functions.
#[derive(Default)]
pub struct Host {
    session: Session,
    /// The server of the editor on the page, from its first message.
    server: Option<Local>,
    /// Each table under its number, that of its output for one that an output shows. A table
    /// shares its columns with the session's.
    tables: BTreeMap<usize, Held>,
    /// The number of tables that the page has held.
    shown: usize,
    /// The tables of the page's viewers, each with the rows that it shows.
    viewers: Viewers,
}

/// Adds to the refusal of a directory that is not there what a page has in its place, where
/// the refusal suggests nothing nearer.
fn suggest_file(error: &mut Diagnostic) {
    if error.code == "directory_missing" && error.suggestions.is_empty() {
        error.suggestions.push(Suggestion::words(NO_DIRECTORIES));
    }
}

impl Host {
    /// Runs the statements of `text`, and gives `send` a document for each output as it
    /// comes, and one at the end of each statement. A stop, a fault, and an error end the
    /// text, and the session keeps the values of the statements before. A command, such as
    /// `:values`, gives one document of its answer, which names no statement.
    pub fn run(&mut self, text: &str, send: &mut dyn FnMut(String)) {
        let command = Command::of(text);
        if command != Some(Command::Reset) {
            self.session.forget_reset();
        }
        if let Some(Command::View(table)) = command {
            return self.view(table, send);
        }
        if let Some(command) = command {
            return send(self.command(command));
        }
        let names = self.server.as_ref().map(Local::script_bindings);
        self.session.set_script_bindings(names.unwrap_or_default());
        let options = options(&self.session);
        let mut page = Page {
            options,
            tables: &mut self.tables,
            shown: &mut self.shown,
            text,
            statement: 0,
            label: None,
            has_chart: false,
            n_logged: self.session.log().entries().len(),
            send,
        };
        let mut ran = guarded(|| self.session.run(text, &mut page));
        if let Ended::Whole(Err(failure)) = &mut ran {
            suggest_file(&mut failure.error);
        }
        match &ran {
            Ended::Whole(Ok(())) => {}
            Ended::Whole(Err(failure)) => {
                page.send(&OutputDocument::Error { failure, text });
                page.send(&OutputDocument::Ended(End::Failed));
            }
            Ended::Stopped => page.send(&OutputDocument::Ended(End::Stopped)),
            Ended::Fault(place) => page.send(&OutputDocument::Ended(End::Fault(place))),
        }
    }

    /// Runs the statements of a script as [`Host::run()`] does, with values for the arguments of
    /// its block `args`. `asked` holds the script, and then the name and the text of each value,
    /// with a NUL before each of them.
    pub fn run_with_arguments(&mut self, asked: &str, send: &mut dyn FnMut(String)) {
        let mut parts = asked.split('\0');
        let text = parts.next().unwrap_or_default();
        let mut values = Vec::new();
        while let (Some(name), Some(value)) = (parts.next(), parts.next()) {
            values.push((name.to_string(), value.to_string()));
        }
        self.session.give_arguments(Some(values));
        self.run(text, send);
        self.session.give_arguments(None);
    }

    /// `command -> document`: the answer to a command. A page saves and opens files by its
    /// own controls, and ends with its tab.
    fn command(&mut self, command: Command) -> String {
        answered(|| match (command.help(&self.session), command) {
            (Some(help), _) => help_or_message(help),
            (None, Command::Values) => values_json(&self.session, WIDTH),
            (None, Command::Log) => log_json(&self.session),
            (None, Command::Reset) => match self.session.reset(false) {
                Ok(message) => reset_json(&message),
                Err(message) => message_json(&message, Severity::Error),
            },
            (None, Command::Distributions(argument)) => match self.session.set_plots(argument) {
                Ok(message) => message_json(&message, Severity::Info),
                Err(message) => message_json(&message, Severity::Error),
            },
            (None, other) => message_json(&other.at_terminal_text(PLACE), Severity::Error),
        })
    }

    /// Gives `send` the table that `text` after `:view` gives, for a viewer that the page opens,
    /// after the messages of `text`.
    fn view(&self, text: &str, send: &mut dyn FnMut(String)) {
        let text = text.trim();
        let mut said = Transcript::default();
        let told = answered(|| match self.session.view(text, &mut said) {
            Ok(table) => view_json(keep(&self.viewers, &self.session, text, table), text, PLACE),
            Err(message) => message_json(&message, Severity::Error),
        });
        let said = said.text();
        if !said.trim().is_empty() {
            send(message_json(said.trim_end(), Severity::Info));
        }
        send(told);
    }

    /// `question -> document`: the answer to the page of a viewer. A stop ends a sort and a
    /// condition as it ends a statement, and the viewer keeps the rows that it shows.
    pub fn viewer(&self, question: &str) -> String {
        let unanswered = |why: &str| unanswered_json(&self.viewers, question, why);
        let shown = |output| self.tables.get(&output).map(|held| held.table.clone());
        match guarded(|| viewer_json(&self.viewers, &self.session, shown, question)) {
            Ended::Whole(answer) => answer,
            Ended::Stopped => unanswered(STOPPED),
            Ended::Fault(place) => unanswered(&call_fault_text(&place)),
        }
    }

    /// `(output, rows, columns) -> document`: another page of the table of an output, or a
    /// message for an output that holds none.
    pub fn page(&self, output: usize, rows: Range<usize>, columns: Range<usize>) -> String {
        answered(|| match self.tables.get(&output) {
            Some(t) => page_json(output, &t.page(rows, columns, &options(&self.session))),
            None => message_json(GONE, Severity::Error),
        })
    }

    /// `(output, width) -> document`: the table of an output as r8's prompt prints it in
    /// lines of `width` characters, or a message for an output that holds none.
    pub fn layout(&self, output: usize, width: usize) -> String {
        answered(|| match self.tables.get(&output) {
            Some(t) => value_json(&Value::Table(t.table.clone()).layout(width)),
            None => message_json(GONE, Severity::Error),
        })
    }

    /// Lets the table of an output go, whose place on the page is cleared.
    pub fn release(&mut self, output: usize) {
        self.tables.remove(&output);
    }

    /// Removes a name whose latest value a page could not restore, and with it an earlier
    /// value that a statement would read in its place.
    pub fn remove(&mut self, name: &str) {
        self.session.remove(name);
    }

    /// `topic -> document`: the help of `topic`, or of r8 for an empty one.
    pub fn help(&self, topic: &str) -> String {
        answered(|| help_or_message(self.session.help(topic)))
    }

    /// Takes `message` of an editor on the page, one of the Language Server Protocol as JSON,
    /// and gives `send` the messages that answer it, as `r8 lsp` does. The server follows the
    /// texts of the editor, and reads the columns of the page's files, but no value of the
    /// session.
    pub fn editor(&mut self, message: &str, send: &mut dyn FnMut(String)) {
        let server = self.server.get_or_insert_with(|| {
            Local::new(|run| match guarded(run) {
                Ended::Whole(()) => None,
                Ended::Stopped => Some(String::new()),
                Ended::Fault(place) => Some(place),
            })
        });
        if let Err(reason) = server.take(message, send) {
            send(message_json(&reason, Severity::Error));
        }
    }

    /// `(text, line, character) -> document`: the completions of `text` at a place, a line
    /// from 0 and the UTF-16 units before it there. A fault of r8 gives none.
    pub fn complete(&self, text: &str, line: usize, character: usize) -> String {
        let at = offset(text, line, character);
        match guarded(|| self.session.completions(text, at)) {
            Ended::Whole(found) => completions_json(text, &found),
            _ => completions_json(text, &[]),
        }
    }

    /// `(text, line, character) -> document`: the function in whose parentheses a place of
    /// `text` stands, and its arguments. A fault of r8 gives none.
    pub fn call_help(&self, text: &str, line: usize, character: usize) -> String {
        let at = offset(text, line, character);
        match guarded(|| self.session.call_help(text, at)) {
            Ended::Whole(call) => call_help_json(call.as_ref()),
            _ => call_help_json(None),
        }
    }

    /// `text -> document`: whether `text` is a command, or statements that no further line
    /// continues. A text with a mistake is complete, since its run states the mistake, and so
    /// is one at which r8 itself fails. The document gives the indentation of a further line too.
    pub fn is_complete(&self, text: &str) -> String {
        let goes_on = || rtemis_r8_lang::parse(text).is_err_and(|e| e.is_incomplete());
        let goes_on = Command::of(text).is_none() && matches!(guarded(goes_on), Ended::Whole(true));
        is_complete_json(!goes_on, text)
    }

    /// `host -> document`: the names of the session, each with its value in a line.
    pub fn values(&self) -> String {
        answered(|| values_json(&self.session, WIDTH))
    }

    /// `(name, from, count) -> document`: columns of the table that `name` holds, without a
    /// cell of them.
    pub fn columns(&self, name: &str, from: usize, count: usize) -> String {
        answered(|| columns_json(&self.session, name, from, count))
    }

    /// `name -> document`: the levels of each factor of the table that `name` holds.
    pub fn levels(&self, name: &str) -> String {
        answered(|| levels_json(&self.session, name))
    }
}

/// `(path, name, fields) -> message`: writes the descriptor of the Parquet file at `path`,
/// which the message names `name`, with the levels that `fields` states: for each column its
/// name, `1` for an ordered factor and `0` for another, the number of its levels, and the
/// levels, each with U+0000 after it. `None` once the descriptor is written.
pub fn describe(path: &str, name: &str, fields: &str) -> Option<String> {
    let mut is_written = false;
    let told = answered(|| match levels::write_levels(path, name, fields) {
        Ok(()) => {
            is_written = true;
            String::new()
        }
        Err(message) => message_json(&message, Severity::Error),
    });
    (!is_written).then_some(told)
}

/// `(lost, statement, is_stopped) -> document`: the end of the statement `statement` of a
/// text, from 0, with which the worker before this one ended. `lost` holds the names, each
/// on a line, whose values the page could not restore.
pub fn restarted(lost: &str, statement: usize, is_stopped: bool) -> String {
    let lost: Vec<&str> = lost.lines().collect();
    let end = End::Restarted {
        is_stopped,
        lost: &lost,
    };
    OutputDocument::Ended(end).json(statement)
}

fn help_or_message(help: Result<HelpText, String>) -> String {
    match help {
        Ok(help) => help_json(&help),
        Err(message) => message_json(&message, Severity::Error),
    }
}

fn options(session: &Session) -> PageOptions {
    let options = PageOptions::default().syntax(&R8Syntax).base(1).exact(true);
    options.distributions(session.plots())
}

/// The page, which takes the outputs of a text that runs.
struct Page<'a> {
    /// The settings of the pages of its tables.
    options: PageOptions,
    tables: &'a mut BTreeMap<usize, Held>,
    shown: &'a mut usize,
    text: &'a str,
    /// The statement that runs, from 0.
    statement: usize,
    /// The type of the value that the statement printed.
    label: Option<TypeLabel>,
    /// Whether the statement drew a chart.
    has_chart: bool,
    /// The entries of the log when the statement began.
    n_logged: usize,
    send: &'a mut dyn FnMut(String),
}

impl Page<'_> {
    fn send(&mut self, document: &OutputDocument) {
        (self.send)(document.json(self.statement));
    }
}

impl Sink for Page<'_> {
    fn started(&mut self, at: SourceSpan) {
        let text = self.text;
        self.send(&OutputDocument::Started { at, text });
    }

    fn value(&mut self, value: &Value, _: SourceSpan) {
        self.label = Some(value.type_label());
        let table = match value {
            Value::Table(table) => table,
            Value::Chart(chart) => {
                self.has_chart = true;
                return self.send(&OutputDocument::Chart(chart, &value.layout(WIDTH)));
            }
            _ => return self.send(&OutputDocument::Value(&value.layout(WIDTH))),
        };
        *self.shown += 1;
        let output = *self.shown;
        let (rows, columns) = FIRST_PAGE;
        let page = &table.page(0..rows, 0..columns, &self.options);
        self.tables.insert(output, Held::whole(table.clone()));
        let text = &value.layout(WIDTH);
        self.send(&OutputDocument::Table { output, page, text });
    }

    fn binding(&mut self, line: &Diagnostic, _: SourceSpan) {
        self.send(&OutputDocument::Binding(line));
    }

    fn title(&mut self, title: &HelpTitle, _: SourceSpan) {
        self.send(&OutputDocument::Title(title));
    }

    fn message(&mut self, message: &Diagnostic, _: SourceSpan) {
        self.send(&OutputDocument::Message(message));
    }

    fn ended(&mut self, session: &Session, at: SourceSpan) {
        let entries = session.log().entries();
        let added = entries.get(self.n_logged..).unwrap_or_default();
        self.n_logged = entries.len();
        let logged = added.last().map(|entry| (entry, entries.len() - 1));
        let names: Vec<_> = added.iter().filter_map(Entry::name).collect();
        let bound = logged.and_then(|(entry, _)| session.get(entry.name()?));
        let given = bound.map(Value::type_label).or(self.label.take());
        let is_block = added.first().is_none_or(Entry::is_argument);
        let drawn = logged.filter(|_| std::mem::take(&mut self.has_chart));
        let code = drawn.map(|(_, position)| session.log().code_as_written(position));
        let text = self.text;
        self.send(&OutputDocument::Ended(End::Whole {
            logged,
            names: &names,
            at,
            text,
            label: given.as_ref().filter(|_| !is_block),
            code: code.as_deref(),
        }));
        self.statement += 1;
    }
}

#[cfg(test)]
mod tests;
