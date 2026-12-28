//! The channel to the editor whose terminal holds the prompt: what each statement gave.
//!
//! The editor listens at a local address, a Unix socket or a named pipe of Windows, which it
//! gives in r8's environment beside a secret. The messages are notifications of JSON-RPC, as
//! the language server's. A thread writes them, so that no statement waits for the editor,
//! and a second one answers what the session holds, over a connection of its own. Without the
//! two variables there is no thread and no message.

use std::cell::RefCell;
use std::io::{self, BufReader, Read, Write};
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering::Relaxed};
use std::sync::mpsc::{Receiver, SyncSender, channel, sync_channel};
use std::sync::{Arc, Mutex, MutexGuard, PoisonError};
use std::thread::JoinHandle;
use std::time::Duration;

use lsp_server::{Message, Notification, Request, Response};
use rtemis_r8::chart::Chart;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::layout::Decimals;
use rtemis_r8::message::cut_text;
use rtemis_r8::problem::R8Syntax;
use rtemis_r8::progress;
use rtemis_r8::table::owned::{PageOptions, Settings};
use rtemis_r8_lang::{SourceSpan, parse};
use rtemis_r8_shell::{
    Arrangement, ChangeAnswer, Entry, Failure, FunctionHelp, Session, Sink, Table, Transcript,
    Value, call_fault_text, document, message_text, server::help,
};
use serde_json::{Value as Json, json};

use crate::browser::Pages;
use crate::{Terminal, print_message};

/// The variables of the editor's address, and of the secret that it gave this terminal.
const VARIABLES: [&str; 2] = ["R8_EDITOR_ADDRESS", "R8_EDITOR_SECRET"];
/// The messages that wait for the editor at most. Above them the channel closes.
pub const MOST_WAITING: usize = 64;
/// The bytes of a message at most. A longer one is left out.
const MOST_BYTES: usize = 64 << 20;
/// The columns of the line of a value at most.
const WIDEST: usize = 80;
/// How long the end of r8 waits for the messages that are not written yet.
const LAST_WAIT: Duration = Duration::from_secs(1);
/// The columns of a table that one answer holds at most.
const MOST_COLUMNS: usize = 500;
/// The rows and the columns of a page of a table at most.
const LARGEST_PAGE: (usize, usize) = (200, 50);
/// How often, and how many times, an r8 whose editor has closed the connection asks for it
/// again while no statement runs. A window that is loaded again takes a few seconds.
const AGAIN: (Duration, usize) = (Duration::from_secs(1), 30);

/// The prompt's end of the channel, which does nothing where no editor listens.
pub struct Channel {
    queue: Option<SyncSender<Notification>>,
    /// Closes once every message is written.
    written: Receiver<()>,
    /// The number of the input that runs, from 1.
    input: usize,
    /// How many statements of the input have ended.
    ended: usize,
    /// The line of the value that the statement printed.
    line: String,
    /// The messages of the statement, as the prompt words them.
    messages: Vec<String>,
    held: Held,
    /// The title that the terminal's tab has.
    title: Option<String>,
    /// The charts of a prompt without an editor.
    pages: Pages,
}

/// What the thread that answers reads.
pub type Held = Arc<Mutex<Holding>>;

/// The session after the last input that ended, with the number of that input, and the
/// tables that the editor shows. Each shares its columns with the prompt's session.
#[derive(Default)]
pub struct Holding {
    input: usize,
    pub session: Session,
    /// The tables of the editor's tabs, each with its number `output`.
    views: Vec<(usize, View)>,
    /// The number of the last one, from 1.
    last: usize,
    /// Takes what the thread of an arrangement tells, until the channel closes.
    pub queue: Option<SyncSender<Notification>>,
}

/// A table of a tab, with the rows that the tab shows of it.
struct View {
    table: Table,
    /// What gave the table, `labs |> filter(age >= 18)`.
    text: String,
    /// What the messages call the table.
    name: String,
    /// The number of the arrangement that the tab asked for last, [`GONE`] once the tab has
    /// closed. The thread of an earlier one ends.
    asked: Arc<AtomicU64>,
    /// The number of the arrangement that the pages have, and the positions of its rows;
    /// `None` for the table as it is.
    rows: Option<(u64, Arc<Vec<u32>>)>,
}

/// The number of no arrangement, which ends that of a tab that has closed.
const GONE: u64 = u64::MAX;

impl Drop for View {
    fn drop(&mut self) {
        self.asked.store(GONE, Relaxed);
    }
}

impl Holding {
    /// Keeps `table`, which `text` gave, for a tab of the editor, and gives its number.
    pub fn keep(&mut self, text: &str, table: Table) -> usize {
        self.last += 1;
        let is_name = self.session.get(text).is_some();
        let view = View {
            table,
            text: text.to_string(),
            name: if is_name { text } else { "table" }.to_string(),
            asked: Arc::default(),
            rows: None,
        };
        self.views.push((self.last, view));
        self.last
    }

    fn view(&mut self, output: usize) -> Option<&mut View> {
        let view = self.views.iter_mut().find(|(n, _)| *n == output);
        view.map(|(_, view)| view)
    }
}

impl Channel {
    /// The channel to the editor that the environment names. Both variables leave the
    /// environment, so that no program that r8 starts reads them.
    ///
    /// # Safety
    ///
    /// No other thread of the program runs yet.
    pub unsafe fn open() -> Channel {
        let [address, secret] = VARIABLES.map(|name| {
            let value = std::env::var(name).ok().filter(|v| !v.is_empty());
            // SAFETY: the caller states that no other thread reads the environment.
            unsafe { std::env::remove_var(name) };
            value
        });
        Channel::to(address.zip(secret))
    }

    /// The channel to the editor at an address, which gave this secret.
    pub fn to(editor: Option<(String, String)>) -> Channel {
        let (done, written) = channel();
        let held = Held::default();
        let queue = editor.map(|(address, secret)| {
            let (queue, messages) = sync_channel(MOST_WAITING);
            self::held(&held).queue = Some(queue.clone());
            let held = Arc::clone(&held);
            std::thread::spawn(move || {
                write_to(Editor { address, secret }, &messages, &held);
                drop(done);
            });
            queue
        });
        Channel {
            queue,
            written,
            input: 0,
            ended: 0,
            line: String::new(),
            messages: Vec::new(),
            held,
            title: None,
            pages: Pages::default(),
        }
    }

    fn send(&mut self, method: &str, message: impl FnOnce() -> Json) {
        if let Some(queue) = &self.queue {
            let message = Notification::new(method.to_string(), message());
            if queue.try_send(message).is_err() {
                self.queue = None;
            }
        }
    }

    /// Tells that the prompt reads what the terminal gets, which until then writes it on the
    /// screen as it comes.
    pub fn stands(&mut self) {
        let input = self.input;
        self.send("r8/prompt", || json!({"input": input}));
    }

    /// Tells that the input `text` runs. A command of the system's shell stays in r8, since
    /// it can hold a password.
    pub fn begin(&mut self, text: &str) {
        self.input += 1;
        self.ended = 0;
        self.clear();
        let input = self.input;
        if !text.trim_start().starts_with(';') {
            self.send("r8/input", || json!({"input": input, "text": text}));
        }
    }

    /// Tells that no statement of the input follows, after which the editor asks for the
    /// values of `session`.
    pub fn end(&mut self, session: &Session) {
        let input = self.input;
        if self.queue.is_some() {
            let mut held = held(&self.held);
            (held.input, held.session) = (input, session.clone());
        }
        self.send("r8/ready", || json!({"input": input}));
    }

    /// Tells that the session started over: the positions in its log start at 0 again. The
    /// tables of the open tabs stay.
    pub fn reset(&mut self) {
        let input = self.input;
        self.send("r8/reset", || json!({"input": input}));
    }

    /// Asks the editor to give the terminal's tab the title of the session, or its own name
    /// again for `None`, and tells whether that changes the tab.
    pub fn title(&mut self, title: Option<&str>) -> bool {
        if self.title.as_deref() == title {
            return false;
        }
        self.title = title.map(str::to_string);
        let input = self.input;
        self.send("r8/title", || json!({"input": input, "title": title}));
        true
    }

    /// Whether an editor takes the messages.
    pub fn is_open(&self) -> bool {
        self.queue.is_some()
    }

    /// Asks the editor to show `table`, which `text` gave, in a tab. The message holds the
    /// number by which the tab asks for its cells, and none of them.
    pub fn view(&mut self, text: &str, table: Table) {
        let output = held(&self.held).keep(text.trim(), table);
        let input = self.input;
        self.send(
            "r8/view",
            || json!({"input": input, "output": output, "text": text}),
        );
    }

    /// Asks the editor to show the page of `about` beside the script, and tells whether an
    /// editor took it. The message holds the whole page, so that the editor asks no server.
    pub fn help(&mut self, about: &FunctionHelp) -> bool {
        let input = self.input;
        self.send(
            "r8/help",
            || json!({"input": input, "html": help::page(about)}),
        );
        self.is_open()
    }

    /// Gives the editor `chart` to draw under `title`, the text of the statement that ended
    /// last in `session`, with the code that draws it again, or opens the chart in the browser
    /// where no editor listens. The statement stands at the lines `lines` of the input, or in
    /// the file `script`, given by its path and the lines there. Prints what there is to say
    /// under the line of the chart.
    fn draw(
        &mut self,
        chart: &Chart,
        session: &Session,
        title: &str,
        lines: Option<Json>,
        script: Option<Json>,
    ) {
        if self.queue.is_none() {
            if let Some(told) = self.pages.show(chart) {
                print_message(told);
            }
            return;
        }
        let log = session.log();
        let code = log.code_of(log.entries().len() - 1);
        let document = chart.document();
        // A message holds the document as a string, in which each quote takes two bytes.
        let quotes = document
            .bytes()
            .filter(|b| matches!(b, b'"' | b'\\'))
            .count();
        if document.len() + quotes + (title.len() + code.len()) * 2 > MOST_BYTES - 1024 {
            print_message(TOO_LONG.to_string());
            return;
        }
        let input = self.input;
        self.send("r8/chart", || {
            json!({
                "input": input,
                "lines": lines,
                "script": script,
                "title": title,
                "code": code,
                "document": document,
            })
        });
    }

    /// Waits for the last messages, for [`LAST_WAIT`] at most.
    pub fn close(mut self) {
        held(&self.held).queue = None;
        if self.queue.take().is_some() {
            let _ = self.written.recv_timeout(LAST_WAIT);
        }
    }

    /// Tells what the statement at `at` of `text` gave, the last one in the log of `session`.
    fn gave(&mut self, session: &Session, text: &str, at: SourceSpan) {
        self.ended += 1;
        let entries = session.log().entries();
        if let (Some(entry), true) = (entries.last(), self.queue.is_some()) {
            let line = match entry.name().and_then(|n| session.get(n)) {
                Some(value) => line_of(value),
                None => std::mem::take(&mut self.line),
            };
            let mut told = self.told(entry, entries.len() - 1, &line);
            told["lines"] = lines(text, at);
            self.send("r8/statement", || told);
        }
        self.clear();
    }

    /// Tells the statements that the log of `session` holds from the position `from` on,
    /// those of a file, which stand in no line of the input.
    pub fn gained(&mut self, session: &Session, from: usize) {
        for (i, entry) in session.log().entries().iter().enumerate().skip(from) {
            let told = self.told(entry, i, "");
            self.send("r8/statement", || told);
        }
    }

    fn told(&self, entry: &Entry, position: usize, line: &str) -> Json {
        let mut told = document::ran(entry, position);
        told["input"] = json!(self.input);
        told["text"] = json!(line);
        told["messages"] = json!(self.messages);
        told
    }

    /// Tells that the statement of `text` after those that ended gave no value: it `state`,
    /// `failed` or `stopped`, with `line` and the whole `message`. A text that is not
    /// written right has no statement, and its error stands at `at`.
    pub fn broke(
        &mut self,
        text: &str,
        state: &str,
        line: &str,
        message: &str,
        at: Option<SourceSpan>,
    ) {
        self.messages.push(message.to_string());
        let statement = parse(text)
            .ok()
            .and_then(|s| s.statements().get(self.ended).map(|s| s.span()));
        let told = json!({
            "input": self.input,
            "state": state,
            "text": line,
            "messages": self.messages,
            "lines": statement.or(at).map(|at| lines(text, at)),
            "reads": [],
        });
        self.send("r8/statement", || told);
        self.clear();
    }

    /// Tells the error that ended `text`.
    pub fn failed(&mut self, text: &str, failure: &Failure) {
        let error = &failure.error;
        let whole = message_text(error);
        self.broke(text, "failed", &error.headline, &whole, Some(failure.at));
    }

    fn clear(&mut self) {
        self.line.clear();
        self.messages.clear();
    }
}

/// The first and the last line of the part `at` of `text`, from 0.
fn lines(text: &str, at: SourceSpan) -> Json {
    let line = |end: u32| text[..end as usize].matches('\n').count();
    json!([line(at.start), line(at.end)])
}

/// The value as the command `:values` prints it, with its type, and the answer of
/// `type_of()` as it is; the first line of that, cut at [`WIDEST`].
fn line_of(value: &Value) -> String {
    let line = match value {
        Value::Type(_) => value.summary(),
        _ => value.line(),
    };
    cut_text(line.lines().next().unwrap_or_default(), WIDEST)
}

/// What the prompt says of a chart whose document is longer than a message.
const TOO_LONG: &str = "The chart is not drawn, since its data are too large for the editor.\n  \
    Suggestion: keep fewer rows with `filter()` before the chart";

/// The terminal, whose statements the editor learns as well.
pub struct Told<'a> {
    pub terminal: Terminal,
    pub channel: &'a mut Channel,
    /// The text that runs.
    pub text: &'a str,
    /// The chart of the statement that runs, which is drawn once the log holds the statement.
    pub drawn: Option<Chart>,
}

impl Sink for Told<'_> {
    fn value(&mut self, value: &Value, at: SourceSpan) {
        self.terminal.value(value, at);
        if self.channel.queue.is_some() {
            self.channel.line = line_of(value);
        }
        if let Value::Chart(chart) = value {
            self.drawn = Some(chart.clone());
        }
    }

    fn binding(&mut self, line: &Diagnostic, at: SourceSpan) {
        self.terminal.binding(line, at);
    }

    fn message(&mut self, message: &Diagnostic, at: SourceSpan) {
        self.terminal.message(message, at);
        self.channel.messages.push(message_text(message));
    }

    fn progress(&mut self, line: &str) {
        self.terminal.progress(line);
    }

    fn is_interrupted(&mut self) -> bool {
        self.terminal.is_interrupted()
    }

    fn ask(&mut self, text: &str) -> Option<bool> {
        self.terminal.ask(text)
    }

    fn ask_change(&mut self, text: &str) -> ChangeAnswer {
        self.terminal.ask_change(text)
    }

    fn ended(&mut self, session: &Session, at: SourceSpan) {
        if let Some(chart) = self.drawn.take() {
            let title = &self.text[at.start as usize..at.end as usize];
            let lines = Some(lines(self.text, at));
            self.channel.draw(&chart, session, title, lines, None);
        }
        self.channel.gave(session, self.text, at);
    }
}

/// The terminal for the statements of a file that the prompt runs, whose charts are drawn as
/// those of the prompt.
pub struct Ran<'a> {
    pub terminal: Terminal,
    pub channel: &'a mut Channel,
    /// The path and the text of the file, once it is read.
    pub script: Option<(PathBuf, String)>,
    /// The chart of the statement that runs, which is drawn once the log holds the statement.
    pub drawn: Option<Chart>,
}

impl Sink for Ran<'_> {
    fn value(&mut self, value: &Value, at: SourceSpan) {
        self.terminal.value(value, at);
        if let Value::Chart(chart) = value {
            self.drawn = Some(chart.clone());
        }
    }

    fn binding(&mut self, line: &Diagnostic, at: SourceSpan) {
        self.terminal.binding(line, at);
    }

    fn message(&mut self, message: &Diagnostic, at: SourceSpan) {
        self.terminal.message(message, at);
    }

    fn progress(&mut self, line: &str) {
        self.terminal.progress(line);
    }

    fn is_interrupted(&mut self) -> bool {
        self.terminal.is_interrupted()
    }

    fn ask(&mut self, text: &str) -> Option<bool> {
        self.terminal.ask(text)
    }

    fn ask_change(&mut self, text: &str) -> ChangeAnswer {
        self.terminal.ask_change(text)
    }

    fn script(&mut self, path: &Path, text: &str) {
        self.script = Some((path.to_path_buf(), text.to_string()));
    }

    fn ended(&mut self, session: &Session, at: SourceSpan) {
        if let (Some(chart), Some((path, text))) = (self.drawn.take(), &self.script) {
            let title = &text[at.start as usize..at.end as usize];
            let script = json!({"path": path.display().to_string(), "lines": lines(text, at)});
            self.channel
                .draw(&chart, session, title, None, Some(script));
        }
    }
}

/// The address of the editor, and the secret that it gave.
#[derive(Clone)]
struct Editor {
    address: String,
    secret: String,
}

impl Editor {
    /// A connection, whose first message states whether r8 `answers` over it, or tells.
    fn connected(&self, answers: bool) -> io::Result<impl Read + Write + use<>> {
        let mut stream = connect(&self.address)?;
        let hello = json!({
            "secret": self.secret,
            "version": env!("CARGO_PKG_VERSION"),
            "process": std::process::id(),
            "answers": answers,
        });
        let hello = Notification::new("r8/hello".to_string(), hello);
        write(&mut stream, Message::Notification(hello))?;
        Ok(stream)
    }
}

/// Writes each of `messages` to `editor`. An editor that has closed the connection, as at a
/// reload of its window, is asked again at each message. Another thread answers beside it,
/// so that no answer waits for a message.
///
/// The system can take a message after the editor has closed the connection, and it is then
/// lost without an error. The first message of a new connection is therefore the start of the
/// input that runs, which also gives its text to a window that opens during a long statement.
fn write_to(editor: Editor, messages: &Receiver<Notification>, held: &Held) {
    let mut answers: Option<JoinHandle<()>> = None;
    let mut connected = || {
        let stream = editor.connected(false).ok()?;
        if answers.as_ref().is_none_or(JoinHandle::is_finished) {
            let (editor, held) = (editor.clone(), Arc::clone(held));
            answers = Some(std::thread::spawn(move || answer_to(&editor, &held)));
        }
        Some(stream)
    };
    let mut stream = connected();
    let mut started = None;
    for message in messages {
        let is_written = |stream: &mut Option<_>| {
            let message = Message::Notification(message.clone());
            let stream = stream.as_mut();
            stream.is_some_and(|s| write(s, message).is_ok())
        };
        if !is_written(&mut stream) {
            stream = connected();
            let input = started.clone().filter(|_| message.method != "r8/input");
            let is_whole = input.is_none_or(|input| {
                let input = Message::Notification(input);
                stream.as_mut().is_some_and(|s| write(s, input).is_ok())
            });
            if !is_whole || !is_written(&mut stream) {
                stream = None;
            }
        }
        match &*message.method {
            "r8/input" => started = Some(message),
            "r8/ready" => started = None,
            _ => {}
        }
    }
}

/// Answers the questions of `editor` from the session `held`, also while a statement runs.
fn answer_to(editor: &Editor, held: &Held) {
    let mut left = AGAIN.1;
    while left > 0 {
        left -= 1;
        // One that closes the connection without a question counts as one that is not there.
        let mut stream = editor.connected(true).map(BufReader::new);
        while let Ok(stream) = &mut stream
            && let Ok(Some(message)) = Message::read(stream)
        {
            let Message::Request(asked) = message else {
                continue;
            };
            left = AGAIN.1;
            let answer = answer(&asked, held);
            let response = Response::new_ok(asked.id, answer);
            if write(stream.get_mut(), Message::Response(response)).is_err() {
                break;
            }
        }
        // The tabs of a window that is gone went with it.
        self::held(held).views.clear();
        std::thread::sleep(AGAIN.0);
    }
}

/// The answer to a question, or `null` to one that this r8 does not know, and to one at
/// which r8 has a fault.
pub fn answer(asked: &Request, held: &Held) -> Option<Json> {
    let of = &asked.params;
    let number = |name: &str| of[name].as_u64().unwrap_or_default() as usize;
    match &*asked.method {
        "r8/values" => {
            let (input, session) = last(held);
            let mut of = document::values(&session, WIDEST);
            of["input"] = json!(input);
            Some(of)
        }
        "r8/columns" => {
            let (input, session) = last(held);
            let name = of["name"].as_str()?;
            let mut of = document::columns(&session, name, number("from"), MOST_COLUMNS);
            of["input"] = json!(input);
            Some(of)
        }
        "r8/role_styles" => Some(document::role_styles()),
        // The table that a name holds, for a tab of its own; no number for another value.
        "r8/open" => {
            let mut held = self::held(held);
            let table = match held.session.get(of["name"].as_str()?) {
                Some(Value::Table(table)) => Some(table.clone()),
                _ => None,
            };
            let output = table.map(|t| held.keep(of["name"].as_str().unwrap_or_default(), t));
            Some(json!({"input": held.input, "output": output}))
        }
        "r8/close" => {
            let output = number("output");
            self::held(held).views.retain(|(n, _)| *n != output);
            Some(json!({"output": output}))
        }
        "r8/page" => {
            let output = number("output");
            // No statement waits for the page.
            let (table, rows) = {
                let mut held = self::held(held);
                let view = held.view(output)?;
                (view.table.clone(), view.rows.clone())
            };
            let mut page = page(&table, rows, output, of)?;
            page["line"] = json!(Value::Table(table).line());
            Some(page)
        }
        // What the field of a tab's condition shows at the place `cursor`, in UTF-16 units.
        "r8/condition" => {
            let (session, table, name) = {
                let mut held = self::held(held);
                let session = held.session.clone();
                let view = held.view(number("output"))?;
                (session, view.table.clone(), view.name.clone())
            };
            let text = of["text"].as_str()?;
            let cursor = document::offset(text, 0, number("cursor"));
            let find = || {
                let (session, call) = session.at_condition(table, &name);
                document::condition(&session, &call, text, cursor)
            };
            catch_unwind(AssertUnwindSafe(find)).ok()
        }
        "r8/arrange" => {
            arrange(held, number("output"), of)?;
            Some(json!({"output": number("output"), "request": of["request"]}))
        }
        _ => None,
    }
}

thread_local! {
    /// The arrangement that this thread finds: the number that its tab asked for last, and
    /// its own.
    static FINDS: RefCell<Option<(Arc<AtomicU64>, u64)>> = const { RefCell::new(None) };
}

/// Ends the walk of an arrangement once its tab has asked for another one or has closed.
fn end_if_late() {
    let is_late = |f: &Option<(Arc<AtomicU64>, u64)>| {
        (f.as_ref()).is_some_and(|(asked, own)| asked.load(Relaxed) != *own)
    };
    if FINDS.with_borrow(is_late) {
        resume_unwind(Box::new(()));
    }
}

/// Finds, on a thread of its own, the rows that the tab `output` asks for by `of`: `request`,
/// a number above that of its last question; `condition`, a text of r8, or `null`; and `by`,
/// the columns that order the rows, `{"name": "crp", "descending": true}` each. A table that
/// `is_new` takes what it can of them, those of the table before it in the tab. The
/// notification `r8/arranged` then gives the number of the rows, or `null` where the
/// condition is refused: r8 then filtered nothing, and the pages keep the rows that they had; the `condition` and the
/// order `by` that gave them; the `total` of the table's rows; what r8 says; and the
/// `statement` that gives the rows in a script. A question that a later one follows gets
/// none. Without a condition and a column, the pages are those of the table as it is.
fn arrange(held: &Held, output: usize, of: &Json) -> Option<()> {
    let request = of["request"].as_u64().filter(|n| *n != GONE)?;
    let columns = of["by"].as_array().into_iter().flatten();
    let column = |c: &Json| Some((c["name"].as_str()?.to_string(), c["descending"] == true));
    let is_new = of["is_new"] == true;
    let mut arrangement = Arrangement {
        condition: of["condition"].as_str().unwrap_or_default().to_string(),
        by: columns.map(column).collect::<Option<_>>()?,
    };
    let (session, table, name, text, asked) = {
        let mut held = self::held(held);
        let session = held.session.clone();
        let view = held.view(output)?;
        view.asked.store(request, Relaxed);
        let asked = Arc::clone(&view.asked);
        let text = view.text.clone();
        (session, view.table.clone(), view.name.clone(), text, asked)
    };
    let held = Arc::clone(held);
    std::thread::spawn(move || {
        FINDS.set(Some((asked, request)));
        progress::set_hook(Some(end_if_late));
        let mut said = Transcript::default();
        let find = || match is_new {
            true => session.arranged_rows_again(&table, &name, &mut arrangement, &mut said),
            false => (session.arranged_rows(&table, &name, &arrangement, &mut said))
                .map(|rows| (rows, String::new())),
        };
        let found = catch_unwind(AssertUnwindSafe(find));
        let mut held = self::held(&held);
        let Some(view) = held.view(output) else {
            return;
        };
        if view.asked.load(Relaxed) != request {
            return;
        }
        let is_as_it_is = arrangement == Arrangement::default();
        let (rows, message) = match found {
            Ok(Ok((rows, told))) => (Some(rows.len()), {
                view.rows = (!is_as_it_is).then(|| (request, Arc::new(rows)));
                told + &said.text()
            }),
            Ok(Err(message)) => (None, message),
            Err(_) => (None, call_fault_text("channel.rs:arrange")),
        };
        let Arrangement { condition, by } = &arrangement;
        let by = by
            .iter()
            .map(|(name, down)| json!({"name": name, "descending": down}));
        let told = json!({
            "output": output, "request": request, "rows": rows, "total": table.rows(),
            "condition": Some(condition).filter(|c| !c.is_empty()), "by": by.collect::<Json>(),
            "message": message.trim(),
            "statement": rows.and_then(|_| arrangement.statement(&text)),
        });
        if let Some(queue) = &held.queue {
            let _ = queue.try_send(Notification::new("r8/arranged".to_string(), told));
        }
    });
    Some(())
}

/// The page of `table` that the editor asks for by `of`: `rows` and `columns`, each a first
/// position and one after the last, at most [`LARGEST_PAGE`]; `decimals`, those that an
/// earlier page gave each of these columns, or `null`; and whether to `count_missing`, over
/// every row of the table, and to give the `distributions`, a `plot` of each whole column. Where the tab shows an arrangement, `rows` are positions in it,
/// `request` is its number, and `numbers` are those of its rows in the table, from 1.
/// The answer has in `line` the type and the size of the whole table, as [`Value::line()`]
/// words them. A cell of a table leaves r8 here alone, and none of a sensitive column does.
fn page(
    table: &Table,
    arranged: Option<(u64, Arc<Vec<u32>>)>,
    output: usize,
    of: &Json,
) -> Option<Json> {
    let range = |name: &str, most: usize| {
        let [from, to] = [0, 1].map(|i| of[name][i].as_u64().unwrap_or_default() as usize);
        from..to.clamp(from, from.saturating_add(most))
    };
    let decimals = |d: &Json| match d.as_str() {
        Some("each") => Some(Decimals::Each),
        _ => Some(Decimals::Same(d.as_u64()?.try_into().ok()?)),
    };
    let given = of["decimals"].as_array();
    let given = given.map(|d| d.iter().map(decimals).collect());
    let options = PageOptions::default()
        .syntax(&R8Syntax)
        .base(1)
        .exact(true)
        .decimals(given.unwrap_or_default());
    let whole = options
        .clone()
        .count_missing(of["count_missing"] == true)
        .distributions(of["distributions"] == true);
    let (rows, columns) = LARGEST_PAGE;
    let (rows, columns) = (range("rows", rows), range("columns", columns));
    let find = || {
        let Some((request, found)) = arranged else {
            return Some(document::page(output, &table.page(rows, columns, &whole)));
        };
        let rows = rows.start.min(found.len())..rows.end.min(found.len());
        let shown = &found[rows.clone()];
        // The header is that of the table, and the cells are those of the rows shown.
        let mut page = table.page(0..0, columns, &whole);
        let names: Vec<&str> = page.page.iter().map(|c| &*c.name).collect();
        let (cells, _) = table.index(shown, &names, &Settings::default()).ok()?;
        let cells = cells.page(0..shown.len(), 0..names.len(), &options);
        for (column, of) in page.page.iter_mut().zip(cells.page) {
            (column.cells, column.decimals) = (of.cells, of.decimals);
        }
        (page.rows, page.row_range) = (found.len(), rows);
        let mut page = document::page(output, &page);
        page["request"] = json!(request);
        page["numbers"] = shown.iter().map(|r| u64::from(*r) + 1).collect();
        Some(page)
    };
    catch_unwind(AssertUnwindSafe(find)).ok()?
}

/// The session after the last input that ended, and the number of that input.
fn last(held: &Held) -> (usize, Session) {
    let held = self::held(held);
    (held.input, held.session.clone())
}

pub fn held(held: &Held) -> MutexGuard<'_, Holding> {
    held.lock().unwrap_or_else(PoisonError::into_inner)
}

fn write(stream: &mut impl Write, message: Message) -> io::Result<()> {
    let mut bytes = Vec::new();
    message.write(&mut bytes)?;
    match bytes.len() <= MOST_BYTES {
        true => stream.write_all(&bytes),
        false => Ok(()),
    }
}

/// Connects where the socket's folder is the user's alone. In any other folder, another
/// user could listen in the editor's place.
#[cfg(unix)]
fn connect(address: &str) -> io::Result<impl Read + Write + use<>> {
    use std::os::unix::fs::MetadataExt;

    unsafe extern "C" {
        safe fn geteuid() -> u32;
    }
    let folder = std::path::Path::new(address).parent();
    let folder = folder
        .ok_or(io::ErrorKind::InvalidInput)?
        .symlink_metadata()?;
    if !folder.is_dir() || folder.uid() != geteuid() || folder.mode() & 0o077 != 0 {
        return Err(io::ErrorKind::PermissionDenied.into());
    }
    std::os::unix::net::UnixStream::connect(address)
}

#[cfg(windows)]
fn connect(address: &str) -> io::Result<impl Read + Write + use<>> {
    std::fs::File::options()
        .read(true)
        .write(true)
        .open(address)
}

#[cfg(unix)]
#[cfg(test)]
mod tests {
    use std::io::BufReader;
    use std::os::unix::fs::PermissionsExt;
    use std::os::unix::net::{UnixListener, UnixStream};
    use std::path::PathBuf;
    use std::sync::Arc;

    use rtemis_r8::ir::build::call;
    use rtemis_r8::ir::{ColumnDef, FieldPath, FieldType, Logic, Operator, RuleDef, TypeDef};
    use rtemis_r8::ir::{FieldDef, TableDef};
    use rtemis_r8::metadata::TableMetadata;
    use rtemis_r8::name::{Name, QualifiedName};
    use rtemis_r8::registry::Registry;
    use rtemis_r8::table::owned::{ArcSlice, ConvertOptions, FactorColumn, OwnedColumn, Settings};

    use super::*;
    use crate::prompt::enter;
    use crate::system::System;

    /// The folder and the socket of an editor, and a channel to it.
    struct Editor {
        /// The connections that came before the one of the other kind.
        early: Vec<(bool, BufReader<UnixStream>)>,
        folder: PathBuf,
        listener: UnixListener,
        channel: Channel,
        session: Session,
    }

    impl Editor {
        fn new(name: &str) -> Editor {
            let folder = std::env::temp_dir().join(format!("r8-{name}-{}", std::process::id()));
            let _ = std::fs::remove_dir_all(&folder);
            std::fs::create_dir_all(&folder).expect("a folder");
            let own = std::fs::Permissions::from_mode(0o700);
            std::fs::set_permissions(&folder, own).expect("the folder's mode");
            let address = folder.join("r8");
            let listener = UnixListener::bind(&address).expect("a socket");
            let address = address.display().to_string();
            Editor {
                early: Vec::new(),
                channel: Channel::to(Some((address, "s".to_string()))),
                folder,
                listener,
                session: Session::new(),
            }
        }

        /// The connection over which r8 tells, after its first message.
        fn connection(&mut self) -> BufReader<UnixStream> {
            self.connected(false)
        }

        fn connected(&mut self, answers: bool) -> BufReader<UnixStream> {
            loop {
                if let Some(i) = self.early.iter().position(|(a, _)| *a == answers) {
                    return self.early.remove(i).1;
                }
                let (stream, _) = self.listener.accept().expect("a connection");
                let mut stream = BufReader::new(stream);
                let (method, hello) = next(&mut stream);
                assert_eq!((&*method, &hello["secret"]), ("r8/hello", &json!("s")));
                assert_eq!(hello["process"], std::process::id());
                self.early.push((hello["answers"] == true, stream));
            }
        }

        fn enter(&mut self, text: &str) {
            let mut system = System::default();
            assert!(enter(
                &mut self.session,
                &mut system,
                &mut self.channel,
                text
            ));
        }
    }

    impl Drop for Editor {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.folder);
        }
    }

    /// Closes `stream`, also where a process that another test starts at the same time has
    /// inherited it.
    fn close(stream: BufReader<UnixStream>) {
        let closed = stream.get_ref().shutdown(std::net::Shutdown::Both);
        closed.expect("the connection closes");
    }

    fn next(stream: &mut BufReader<UnixStream>) -> (String, Json) {
        match Message::read(stream) {
            Ok(Some(Message::Notification(n))) => (n.method, n.params),
            other => panic!("a notification, not {other:?}"),
        }
    }

    /// What r8 answers to a question.
    fn ask(stream: &mut BufReader<UnixStream>, method: &str, params: Json) -> Json {
        let asked = Request::new(1.into(), method.to_string(), params);
        write(stream.get_mut(), Message::Request(asked)).expect("a question");
        match Message::read(stream) {
            Ok(Some(Message::Response(r))) => r.response_result.expect("a result"),
            other => panic!("an answer, not {other:?}"),
        }
    }

    /// The statements of the next input, whose number and text come first.
    fn statements(stream: &mut BufReader<UnixStream>, input: usize, text: &str) -> Vec<Json> {
        let told = json!({"input": input, "text": text});
        assert_eq!(next(stream), ("r8/input".to_string(), told));
        let mut of = Vec::new();
        loop {
            match next(stream) {
                (method, told) if method == "r8/statement" => of.push(told),
                (method, told) => {
                    assert_eq!((&*method, told), ("r8/ready", json!({"input": input})));
                    return of;
                }
            }
        }
    }

    /// The state, the text, the lines, the name, and the statements read.
    fn brief(told: &Json) -> String {
        let of = |name: &str| told[name].to_string().replace('"', "");
        ["state", "text", "lines", "name", "position", "reads"]
            .map(of)
            .join(" | ")
    }

    /// A chart goes to the editor where a statement prints it, and not where a name takes it.
    #[test]
    fn an_editor_shows_the_help_of_a_function_and_the_prompt_every_other_answer() {
        let mut editor = Editor::new("help");
        let mut stream = editor.connection();
        for (input, text) in ["?read", ":help mean"].into_iter().enumerate() {
            editor.enter(text);
            let told = json!({"input": input + 1, "text": text});
            assert_eq!(next(&mut stream), ("r8/input".to_string(), told));
            let (method, told) = next(&mut stream);
            assert_eq!((&*method, &told["input"]), ("r8/help", &json!(input + 1)));
            let html = told["html"].as_str().expect("a page");
            assert!(html.contains("<h1>"), "{html}");
            assert_eq!(next(&mut stream).0, "r8/ready");
        }
        for (input, text) in ["?", "?fitler", "help(read)"].into_iter().enumerate() {
            editor.enter(text);
            assert!(statements(&mut stream, input + 3, text).is_empty());
        }
        let help = Session::new().function_help("read").expect("a help");
        assert!(!Channel::to(None).help(&help));
    }

    #[test]
    fn an_editor_draws_the_chart_that_a_statement_prints() {
        let mut editor = Editor::new("chart");
        let mut stream = editor.connection();
        let file = editor.folder.join("labs.csv");
        std::fs::write(&file, "age,crp\n40,1.5\n52,2.5\n").expect("a file");
        let read = format!("labs = read_table({:?})", file.display().to_string());
        let ran = editor.session.run(&read, &mut Transcript::default());
        ran.expect("a table");
        let call = "labs |> draw_scatter(age, crp)";
        for text in [&format!("a = {call}"), &format!("1\n{call}")] {
            editor.enter(text);
        }
        assert_eq!(statements(&mut stream, 1, &format!("a = {call}")).len(), 1);
        let (methods, told): (Vec<_>, Vec<_>) = (0..5).map(|_| next(&mut stream)).unzip();
        let chart = methods.iter().position(|m| m == "r8/chart");
        let chart = &told[chart.expect("a chart")];
        assert_eq!(chart["input"], 2);
        assert_eq!(
            (&chart["lines"], &chart["script"], &chart["title"]),
            (&json!([1, 1]), &Json::Null, &json!(call))
        );
        assert_eq!(chart["code"], json!(format!("{read}\n{call}\n")));
        let document: Json =
            serde_json::from_str(chart["document"].as_str().expect("a text")).expect("a document");
        assert_eq!(document["type"], "scatter");
        assert_eq!(document["data"]["columns"]["age"], json!([40, 52]));
        // A chart of a file that fails after it, and then one of the prompt.
        let script = editor.folder.join("draw.r8");
        let drawn = "labs |>\n  draw_scatter(age, crp)";
        let read = format!("labs = read_table({:?})", file.display().to_string());
        std::fs::write(&script, format!("\u{feff}{read}\n\n{drawn}\nnowhere\n")).expect("a file");
        editor.enter(&format!(":run \"{}\"", script.display()));
        editor.enter(call);
        let mut charts = std::iter::repeat_with(|| next(&mut stream))
            .filter(|(method, _)| method == "r8/chart")
            .map(|(_, told)| told);
        let of_file = charts.next().expect("the chart of the file");
        let place = json!({"path": script, "lines": [2, 3]});
        assert_eq!(
            (&of_file["lines"], &of_file["script"], &of_file["title"]),
            (&Json::Null, &place, &json!(drawn))
        );
        assert_eq!(of_file["code"], json!(format!("{read}\n{drawn}\n")));
        let of_prompt = charts.next().expect("the chart of the prompt");
        assert_eq!(
            (&of_prompt["lines"], &of_prompt["script"]),
            (&json!([0, 0]), &Json::Null)
        );
        drop(charts);
        close(stream);
    }

    #[test]
    fn an_editor_learns_what_each_statement_gave() {
        let _starts = crate::prompt::STARTS.lock();
        let mut editor = Editor::new("channel");
        let mut stream = editor.connection();
        let file = editor.folder.join("clean.r8");
        std::fs::write(&file, "b = 2\nc = [b, 3]\n").expect("a file");
        let run = format!(":run \"{}\"", file.display());
        let long = "labs = [\n  1, 2\n]\na + 1\nd\na = 5";
        for text in ["a = 1", long, "a = [1,", &run, "a + b", "; true", "a = )"] {
            editor.enter(text);
        }
        let told = |stream: &mut _, input, text: &str| -> Vec<String> {
            let of = statements(stream, input, text);
            of.iter().map(brief).collect()
        };
        assert_eq!(
            told(&mut stream, 1, "a = 1"),
            ["value | integer, 1 | [0,0] | a | 0 | []"]
        );
        let given = told(&mut stream, 2, long);
        assert_eq!(
            given[0],
            "value | list of integer, 2 values | [0,2] | labs | 1 | []"
        );
        assert_eq!(given[1], "value | integer, 2 | [3,3] | null | 2 | [0]");
        assert!(given[2].starts_with("failed | `d` must name"), "{given:?}");
        assert!(
            given[2].ends_with(" | [4,4] | null | null | []"),
            "{given:?}"
        );
        assert_eq!(given.len(), 3);
        assert!(told(&mut stream, 3, "a = [1,")[0].starts_with("failed | "));
        // The statements of a file have no line, and keep the positions right.
        assert_eq!(
            told(&mut stream, 4, &run),
            [
                "value |  | null | b | 3 | []",
                "value |  | null | c | 4 | [3]"
            ]
        );
        assert_eq!(
            told(&mut stream, 5, "a + b"),
            ["value | integer, 3 | [0,0] | null | 5 | [0,3]"]
        );
        // The command of the system's shell is not told.
        let ready = ("r8/ready".to_string(), json!({"input": 6}));
        assert_eq!(next(&mut stream), ready);
        assert_eq!(told(&mut stream, 7, "a = )").len(), 1);
    }

    /// A statement gives the counts of a table and no cell of it, and its error
    /// withholds a sensitive value.
    #[test]
    fn no_message_holds_a_cell_or_a_sensitive_value() {
        let mut editor = Editor::new("channel-sensitive");
        let mut stream = editor.connection();
        let file = editor.folder.join("doses.r8d");
        sensitive().write_file(&file, false).expect("a file");
        let read = format!("doses = read(\"{}\")", file.display());
        for text in [&*read, "doses", "doses |> set({dose: dose - 7000.5})"] {
            editor.enter(text);
        }
        let first = statements(&mut stream, 1, &read);
        let second = statements(&mut stream, 2, "doses");
        let third = statements(&mut stream, 3, "doses |> set({dose: dose - 7000.5})");
        assert_eq!(first[0]["text"], "t::Doses, 1 row × 1 column");
        assert_eq!(second[0]["text"], "t::Doses, 1 row × 1 column");
        assert_eq!(third[0]["state"], "failed");
        let all = json!([first, second, third]).to_string();
        assert!(all.contains("<sensitive>"), "{all}");
        assert!(!all.contains("7007") && !all.contains("6.75"), "{all}");
    }

    /// A table of one sensitive dose, 7007.25, whose type takes doses above 10.
    fn sensitive() -> Table {
        let dose = FieldPath::new(&["dose"]).expect("a name");
        let low = call(Operator::Gt, vec![Logic::Path(dose), Logic::Integer(10)]);
        let mut field = FieldDef::new(
            Name::new("dose").unwrap(),
            FieldType::Double(Default::default()),
        );
        field.sensitive = true;
        field.unit = Some("mg".into());
        let def = TypeDef::Table(Arc::new(TableDef {
            name: Name::new("Doses").unwrap(),
            description: String::new(),
            version: 1,
            columns: vec![ColumnDef::new(field)],
            open: false,
            rules: vec![RuleDef {
                id: None,
                invariant: low,
                when: None,
                description: None,
                inherited_from: None,
            }],
            extensions: Default::default(),
        }));
        let registry = Registry::new();
        registry
            .declare_type(&Name::new("t").unwrap(), def)
            .unwrap();
        let columns = vec![OwnedColumn::Double(vec![7007.25].into())];
        let names = Arc::new(["dose"].into_iter().collect());
        let raven = Table::new(1, names, columns, Arc::new(TableMetadata::empty(1))).unwrap();
        let to = registry.table_type(&QualifiedName::parse("t::Doses").unwrap());
        let options = ConvertOptions::default();
        let made = raven.convert(&to.unwrap(), &options, &Settings::default());
        made.unwrap().0
    }

    /// The values are the lines of `:values`, and the columns of a table come in parts.
    #[test]
    fn an_editor_asks_for_the_values_and_the_columns() {
        let mut editor = Editor::new("channel-values");
        let mut stream = editor.connected(true);
        let empty = ask(&mut stream, "r8/values", json!({}));
        assert_eq!(empty["values"], json!([]));
        assert_eq!(empty["message"], editor.session.values(WIDEST));

        let file = editor.folder.join("wide.csv");
        let names: Vec<String> = (0..1201).map(|i| format!("c{i}")).collect();
        let cells = vec!["1.5"; 1201].join(",");
        std::fs::write(&file, format!("{}\n{cells}\n", names.join(","))).expect("a file");
        editor.enter(&format!("wide = read_table(\"{}\")", file.display()));
        editor.enter(&format!("text = \"{}\"", "x".repeat(200)));
        let given = ask(&mut stream, "r8/values", json!({}));
        assert_eq!(
            (&given["input"], &given["message"]),
            (&json!(2), &Json::Null)
        );
        let shown: Vec<String> = given["values"]
            .as_array()
            .expect("the values")
            .iter()
            .map(|v| {
                format!(
                    "{}  {}",
                    v["name"].as_str().unwrap(),
                    v["line"].as_str().unwrap()
                )
            })
            .collect();
        // `text` and `wide` have one width, so that `:values` pads neither.
        assert_eq!(
            cut_text(&shown[0], 40),
            editor.session.values(40).lines().next().unwrap()
        );
        assert_eq!(
            cut_text(&shown[1], 40),
            editor.session.values(40).lines().nth(1).unwrap()
        );
        assert_eq!(given["values"][0]["columns"], 1201);
        assert_eq!(given["values"][1]["columns"], Json::Null);

        for (from, first, count) in [(0, "c0", 500), (500, "c500", 500), (1000, "c1000", 201)] {
            let part = ask(
                &mut stream,
                "r8/columns",
                json!({"name": "wide", "from": from}),
            );
            assert_eq!((&part["count"], &part["input"]), (&json!(1201), &json!(2)));
            assert_eq!(part["columns"][0]["name"], first);
            assert_eq!(part["columns"][0]["type"], "double");
            assert_eq!(part["columns"].as_array().map(Vec::len), Some(count));
        }
        for (name, from, count) in [("wide", 1201, 1201), ("wide", 9000, 1201), ("text", 0, 0)] {
            let part = ask(
                &mut stream,
                "r8/columns",
                json!({"name": name, "from": from}),
            );
            assert_eq!(
                (&part["count"], &part["columns"]),
                (&json!(count), &json!([]))
            );
        }
        let unknown = ask(&mut stream, "r8/other", json!({}));
        assert_eq!(unknown, Json::Null);
        // An answer waits for no statement: none has ended here since the last one.
        let mut told = editor.connection();
        editor.channel.begin("b = 1");
        assert_eq!(ask(&mut stream, "r8/values", json!({}))["input"], 2);
        assert_eq!(next(&mut told).0, "r8/input");
    }

    #[test]
    fn no_answer_holds_a_cell_or_a_level() {
        let mut editor = Editor::new("channel-answers");
        let mut stream = editor.connected(true);
        let doses = editor.folder.join("doses.r8d");
        sensitive().write_file(&doses, false).expect("a file");
        let levels = Arc::new(["placebo".into()]);
        let arms = FactorColumn::new(vec![1].into(), levels, false);
        let arms = OwnedColumn::Factor(arms.unwrap());
        let names = Arc::new(["arm"].into_iter().collect());
        let mut metadata = TableMetadata::builder(1);
        let mut facts = rtemis_r8::access::ColumnFacts::default();
        facts.description = Some("As given".to_string());
        metadata.push(arms.stored_type(), facts);
        let arms = Table::new(1, names, vec![arms], Arc::new(metadata.finish()));
        let file = editor.folder.join("arms.r8d");
        arms.unwrap().write_file(&file, false).expect("a file");
        editor.enter(&format!("doses = read(\"{}\")", doses.display()));
        editor.enter(&format!("arms = read(\"{}\")", file.display()));
        let values = ask(&mut stream, "r8/values", json!({}));
        let doses = ask(
            &mut stream,
            "r8/columns",
            json!({"name": "doses", "from": 0}),
        );
        let arms = ask(
            &mut stream,
            "r8/columns",
            json!({"name": "arms", "from": 0}),
        );
        assert_eq!(arms["columns"][0]["type"], "factor (1 level)");
        assert_eq!(arms["columns"][0]["description"], "As given");
        assert_eq!(doses["columns"][0]["unit"], "mg");
        let all = json!([values, doses, arms]).to_string();
        assert!(!all.contains("7007") && !all.contains("placebo"), "{all}");
    }

    /// A page holds the cells that the editor asks for, of a table that a tab shows.
    #[test]
    fn a_page_alone_holds_cells_and_none_of_a_sensitive_column() {
        let mut editor = Editor::new("channel-view");
        let mut told = editor.connection();
        let mut stream = editor.connected(true);
        let doses = editor.folder.join("doses.r8d");
        sensitive().write_file(&doses, false).expect("a file");
        let file = editor.folder.join("labs.csv");
        let row = |i: u32| format!("p{i},{}", f64::from(i) + 0.25);
        let rows: Vec<String> = (0..300).map(row).collect();
        std::fs::write(&file, format!("id,crp\n{}\n", rows.join("\n"))).expect("a file");
        editor.enter(&format!("labs = read_table(\"{}\")", file.display()));
        editor.enter(&format!("doses = read(\"{}\")", doses.display()));
        for input in [":view labs |> filter(crp > 200)", ":view lab", ":view 1"] {
            editor.enter(input);
        }
        let mut views = Vec::new();
        while let (method, of) = next(&mut told)
            && of["input"] != 5
        {
            assert!(!of.to_string().contains("p250"), "{of}");
            views.extend((method == "r8/view").then_some(of));
        }
        let text = "labs |> filter(crp > 200)";
        let view = json!({"input": 3, "output": 1, "text": text});
        assert_eq!(views, [view]);

        let asked = json!({"output": 1, "rows": [0, 1000], "columns": [0, 90]});
        let page = ask(&mut stream, "r8/page", asked);
        assert_eq!((&page["rows"], &page["output"]), (&json!(100), &json!(1)));
        let line = page["line"].as_str().expect("a line");
        assert!(line.starts_with("table, 100 rows × "), "{line}");
        assert_eq!(page["page"][0]["cells"][0], "p200");
        assert_eq!(page["page"][1]["decimals"], 1);
        // The name's own table, whose page has 200 rows and keeps the decimals it is given.
        let open = ask(&mut stream, "r8/open", json!({"name": "labs"}));
        assert_eq!(open, json!({"input": 5, "output": 2}));
        // The colors of a tab, by the role that each column of a page states.
        let styles = ask(&mut stream, "r8/role_styles", json!({}));
        let role = page["page"][1]["role"].as_str().expect("a role");
        assert_eq!(styles[role]["light"], "color:#006BB9", "{role}");
        let decimals = json!([null, 3]);
        let asked = json!({
            "output": 2, "rows": [50, 1000], "columns": [0, 2], "decimals": decimals,
            "count_missing": true,
        });
        let page = ask(&mut stream, "r8/page", asked);
        assert_eq!(page["page"][1]["cells"][0], "50.250");
        assert_eq!(page["page"][1]["cells"].as_array().map(Vec::len), Some(200));
        assert_eq!(page["page"][1]["missing"], 0);

        let open = ask(&mut stream, "r8/open", json!({"name": "doses"}));
        let asked = json!({"output": open["output"], "rows": [0, 1], "columns": [0, 1]});
        let page = ask(&mut stream, "r8/page", asked);
        assert_eq!(page["page"][0]["sensitive"], true);
        assert!(!page.to_string().contains("7007"), "{page}");
        assert_eq!(page["page"][0]["plot"], Json::Null);
        let asked = json!({
            "output": open["output"], "rows": [0, 0], "columns": [0, 1], "distributions": true,
        });
        let plots = ask(&mut stream, "r8/page", asked);
        assert_eq!(plots["page"][0]["plot"][1], "<sensitive>");
        // A field completes a sensitive column by its name, and shows no value of it.
        let asked = json!({"output": open["output"], "text": "do", "cursor": 2});
        let field = ask(&mut stream, "r8/condition", asked);
        assert_eq!(field["completions"][0]["text"], "dose", "{field}");
        assert!(!field.to_string().contains("7007"), "{field}");

        // A tab that closes lets its table go, and another name opens none.
        ask(&mut stream, "r8/close", json!({"output": 1}));
        let gone = ask(&mut stream, "r8/page", json!({"output": 1, "rows": [0, 1]}));
        assert_eq!(gone, Json::Null);
        let none = ask(&mut stream, "r8/open", json!({"name": "lab"}));
        assert_eq!(none["output"], Json::Null);
        assert_eq!(held(&editor.channel.held).views.len(), 2);
        // The tabs of a window that is loaded again are gone.
        close(stream);
        editor.connected(true);
        assert!(held(&editor.channel.held).views.is_empty());
    }

    /// The next `r8/arranged`, among the notifications of the inputs.
    fn arranged(stream: &mut BufReader<UnixStream>) -> Json {
        loop {
            if let (method, told) = next(stream)
                && method == "r8/arranged"
            {
                return told;
            }
        }
    }

    /// A tab arranges its rows, whose pages then have their numbers in the table, and the
    /// name's own table stays as it is.
    #[test]
    fn a_tab_arranges_the_rows_of_its_table() {
        let mut editor = Editor::new("channel-arrange");
        let (mut told, mut stream) = (editor.connection(), editor.connected(true));
        let file = editor.folder.join("labs.csv");
        std::fs::write(&file, "id,crp\na,4\nb,\nc,18\nd,27\n").expect("a file");
        editor.enter(&format!("labs = read_table(\"{}\")", file.display()));
        ask(&mut stream, "r8/open", json!({"name": "labs"}));
        let down = json!([{"name": "crp", "descending": true}]);
        let asked = json!({"output": 1, "request": 1, "condition": "crp > 5", "by": down});
        let answer = ask(&mut stream, "r8/arrange", asked);
        assert_eq!(answer, json!({"output": 1, "request": 1}));
        let of = arranged(&mut told);
        assert_eq!((&of["request"], &of["rows"]), (&json!(1), &json!(2)));
        assert_eq!(of["total"], 4);
        let statement = "labs |>\n  filter(crp > 5) |>\n  sort(crp, descending = crp)";
        assert_eq!(of["statement"], statement);
        let message = of["message"].as_str().expect("a message");
        assert!(message.starts_with("1 of 4 rows was left out"), "{message}");
        let page = json!({
            "output": 1, "rows": [0, 200], "columns": [0, 2], "count_missing": true,
        });
        let shown = ask(&mut stream, "r8/page", page.clone());
        assert_eq!(shown["numbers"], json!([4, 3]));
        assert_eq!((&shown["rows"], &shown["request"]), (&json!(2), &json!(1)));
        assert_eq!(shown["page"][0]["cells"], json!(["d", "c"]));
        assert_eq!(shown["page"][1]["missing"], 1);
        let header = json!({
            "output": 1, "rows": [0, 0], "columns": [0, 2], "distributions": true,
        });
        let filtered = ask(&mut stream, "r8/page", header.clone());

        // A refused condition leaves the rows, also once the name has another table.
        editor.enter("labs = labs |> filter(id == \"a\")");
        let asked = json!({"output": 1, "request": 2, "condition": "crpp > 5", "by": []});
        ask(&mut stream, "r8/arrange", asked);
        let of = arranged(&mut told);
        assert_eq!((&of["request"], &of["rows"]), (&json!(2), &Json::Null));
        assert_eq!(of["statement"], Json::Null);
        assert_eq!(ask(&mut stream, "r8/page", page.clone()), shown);
        // A condition that works follows the refused one.
        let asked = json!({"output": 1, "request": 3, "condition": "crp < 5", "by": []});
        ask(&mut stream, "r8/arrange", asked);
        assert_eq!(arranged(&mut told)["rows"], 1);
        let next = ask(&mut stream, "r8/page", page.clone());
        assert_eq!(
            (&next["request"], &next["numbers"]),
            (&json!(3), &json!([1]))
        );
        let asked = json!({"output": 1, "request": 4, "condition": null, "by": []});
        ask(&mut stream, "r8/arrange", asked);
        assert_eq!(arranged(&mut told)["rows"], 4);
        let shown = ask(&mut stream, "r8/page", page.clone());
        assert_eq!(
            (&shown["request"], &shown["numbers"]),
            (&Json::Null, &Json::Null)
        );
        // The plots beside a filter are those of the whole table.
        let whole = ask(&mut stream, "r8/page", header);
        assert_eq!(filtered["page"][1]["plot"], whole["page"][1]["plot"]);
        let lowest = whole["page"][1]["plot"][1].as_str();
        assert!(lowest.is_some_and(|line| !line.is_empty()), "{whole}");
        // Another tab, and one that has closed, have no arrangement.
        ask(&mut stream, "r8/open", json!({"name": "labs"}));
        let own = json!({"output": 2, "rows": [0, 9], "columns": [0, 2]});
        assert_eq!(ask(&mut stream, "r8/page", own)["numbers"], Json::Null);
        ask(&mut stream, "r8/close", json!({"output": 1}));
        let asked = json!({"output": 1, "request": 5, "by": []});
        assert_eq!(ask(&mut stream, "r8/arrange", asked), Json::Null);
    }

    /// The last of several questions alone is answered, and a tab that closes ends its own,
    /// also where the name gets another table meanwhile.
    /// Nothing but an open tab holds a table that `remove()` took out.
    #[test]
    fn a_removed_table_is_freed_and_a_tab_keeps_its_copy() {
        let mut editor = Editor::new("channel-remove");
        let mut stream = editor.connected(true);
        let names = Arc::new(["a"].into_iter().collect());
        let is_held = Arc::downgrade(&names);
        let column = OwnedColumn::Double(ArcSlice::from(vec![1.5; 3]));
        let meta = Arc::new(TableMetadata::empty(1));
        let table = Table::new(3, names, vec![column], meta).expect("a table");
        let given = Value::Table(table);
        editor.session.give("labs", given.clone());
        editor.enter("labs");
        editor.enter("remove(labs)");
        assert_eq!(
            ask(&mut stream, "r8/values", json!({}))["values"],
            json!([])
        );
        editor.session.give("labs", given);
        editor.enter("high = labs |> filter(a > 1)");
        ask(&mut stream, "r8/open", json!({"name": "labs"}));
        editor.enter("remove(high, labs)");
        assert!(is_held.upgrade().is_some());
        let page = ask(&mut stream, "r8/page", json!({"output": 1, "rows": [0, 1]}));
        assert_ne!(page, Json::Null);
        ask(&mut stream, "r8/close", json!({"output": 1}));
        assert!(is_held.upgrade().is_none());
    }

    /// The statements after a reset have the positions of a new log, and the values are freed.
    #[test]
    fn a_reset_is_told_and_frees_the_values() {
        let mut editor = Editor::new("channel-reset");
        let (mut told, mut stream) = (editor.connection(), editor.connected(true));
        let names = Arc::new(["a"].into_iter().collect());
        let is_held = Arc::downgrade(&names);
        let column = OwnedColumn::Double(ArcSlice::from(vec![1.5; 3]));
        let meta = Arc::new(TableMetadata::empty(1));
        let table = Table::new(3, names, vec![column], meta).expect("a table");
        editor.session.give("labs", Value::Table(table));
        editor.enter(":reset");
        assert!(is_held.upgrade().is_some());
        // Another input stands between the two.
        for text in [":values", ":reset", ":reset"] {
            editor.enter(text);
        }
        assert!(is_held.upgrade().is_none());
        assert_eq!(
            ask(&mut stream, "r8/values", json!({}))["values"],
            json!([])
        );
        editor.enter("b = 1");
        let mut seen = Vec::new();
        while seen
            .last()
            .is_none_or(|(method, _)| method != "r8/statement")
        {
            seen.push(next(&mut told));
        }
        let block = "metadata {title: \"Labs\"}";
        for text in [":title The labs", ":title", block, ":reset", ":reset"] {
            editor.enter(text);
        }
        let mut titles = Vec::new();
        while titles.last() != Some(&Json::Null) {
            let (method, message) = next(&mut told);
            titles.extend((method == "r8/title").then(|| message["title"].clone()));
        }
        assert_eq!(titles, [json!("The labs"), json!("Labs"), Json::Null]);
        let resets: Vec<_> = seen.iter().filter(|(m, _)| m == "r8/reset").collect();
        assert_eq!(resets.len(), 1);
        assert_eq!(resets[0].1["input"], 4);
        assert_eq!(seen.last().expect("a statement").1["position"], 0);
    }

    #[test]
    fn a_later_arrangement_ends_the_one_before() {
        let mut editor = Editor::new("channel-late");
        let (mut told, mut stream) = (editor.connection(), editor.connected(true));
        let cells = |k: u64| {
            (0..2_000_000)
                .map(|i| ((i * k) % 1_999_993) as f64)
                .collect::<Vec<_>>()
        };
        let column = |k| OwnedColumn::Double(ArcSlice::from(cells(k)));
        let names = Arc::new(["a", "b"].into_iter().collect());
        let columns = vec![column(7919), column(104_729)];
        let meta = Arc::new(TableMetadata::empty(2));
        let table = Table::new(2_000_000, names, columns, meta).expect("a table");
        editor.channel.view("big", table);
        let by = json!([{"name": "a"}, {"name": "b", "descending": true}]);
        for request in 1..=5 {
            let asked = json!({
                "output": 1, "request": request, "condition": "a + b > 9", "by": by,
            });
            ask(&mut stream, "r8/arrange", asked);
        }
        editor.enter("big = 1");
        assert_eq!(arranged(&mut told)["request"], 5);
        let asked = Arc::clone(&held(&editor.channel.held).views[0].1.asked);
        ask(
            &mut stream,
            "r8/arrange",
            json!({"output": 1, "request": 6, "by": by}),
        );
        ask(&mut stream, "r8/close", json!({"output": 1}));
        assert_eq!(asked.load(Relaxed), GONE);
        // Each thread lets the number of its tab go.
        while Arc::strong_count(&asked) > 1 {
            std::thread::sleep(Duration::from_millis(5));
        }
        editor.enter("b = 1");
        loop {
            let (method, of) = next(&mut told);
            assert_ne!(method, "r8/arranged", "{of}");
            if of["input"] == 2 && method == "r8/ready" {
                break;
            }
        }
    }

    /// A sensitive column filters and orders as at the prompt, and no answer and no message
    /// holds its cells.
    #[test]
    fn an_arrangement_tells_no_sensitive_cell() {
        let mut editor = Editor::new("channel-arrange-sensitive");
        let (mut told, mut stream) = (editor.connection(), editor.connected(true));
        editor.channel.view("doses", sensitive());
        let by = json!([{"name": "dose", "descending": true}]);
        for (i, (condition, rows)) in [
            ("dose > 7007", json!(1)),
            ("dose < 7007", json!(0)),
            ("dose == \"x\"", Json::Null),
            ("dose > 1 / 0 || dos > 1", Json::Null),
        ]
        .into_iter()
        .enumerate()
        {
            let request = i + 1;
            let asked = json!({"output": 1, "request": request, "condition": condition, "by": by});
            let answer = ask(&mut stream, "r8/arrange", asked);
            let of = arranged(&mut told);
            assert_eq!(of["rows"], rows, "{of}");
            let page = json!({"output": 1, "rows": [0, 9], "columns": [0, 1]});
            let page = ask(&mut stream, "r8/page", page);
            assert_eq!(page["page"][0]["sensitive"], true);
            let all = json!([answer, of["rows"], page]).to_string();
            assert!(!all.contains("7007"), "{all}");
            assert!(!of["message"].to_string().contains("7007.25"), "{of}");
        }

        let file = editor.folder.join("arms.csv");
        // Enough rows for a read of the texts as a factor.
        let rows = "1,zq1\n2,zq2\n".repeat(200);
        std::fs::write(&file, format!("id,arm\n{rows}")).expect("a file");
        editor.enter(&format!(
            "arms = read_table(\"{}\", categorical_text_max_levels = 2) |> set({{}}, sensitive = {{arm: true}})",
            file.display()
        ));
        let open = ask(&mut stream, "r8/open", json!({"name": "arms"}));
        let output = &open["output"];
        for (i, condition) in ["arm == \"a\"", "arm == ", "arm > \"a\""]
            .iter()
            .enumerate()
        {
            let asked = json!({"output": output, "text": condition, "cursor": condition.len()});
            let field = ask(&mut stream, "r8/condition", asked);
            let asked = json!({"output": output, "request": i, "condition": condition, "by": []});
            ask(&mut stream, "r8/arrange", asked);
            let of = arranged(&mut told);
            assert_eq!(of["rows"], Json::Null, "{of}");
            assert!(of["message"].is_string(), "{of}");
            let all = json!([field, of]).to_string();
            assert!(!all.contains("zq"), "{all}");
        }
    }

    /// A window that is loaded again closes the connection and listens at the address again.
    #[test]
    fn an_editor_that_comes_back_learns_the_next_statement() {
        let _starts = crate::prompt::STARTS.lock();
        let mut editor = Editor::new("channel-again");
        close(editor.connection());
        editor.enter("a = 1");
        let mut stream = editor.connection();
        assert_eq!(statements(&mut stream, 1, "a = 1").len(), 1);
        editor.enter("a");
        assert_eq!(statements(&mut stream, 2, "a").len(), 1);
        // The questions come again too, without a statement.
        close(editor.connected(true));
        let mut stream = editor.connected(true);
        let values = ask(&mut stream, "r8/values", json!({}));
        assert_eq!(values["values"][0]["name"], "a");
    }

    /// A window that opens while a statement runs learns the input, and none that has ended.
    #[test]
    fn a_new_connection_begins_with_the_input_that_runs() {
        let _starts = crate::prompt::STARTS.lock();
        let mut editor = Editor::new("channel-start");
        let mut stream = editor.connection();
        editor.channel.begin("a = 1");
        let input = next(&mut stream);
        assert_eq!(input.0, "r8/input");
        close(stream);
        editor.channel.reset();
        let mut stream = editor.connection();
        assert_eq!(next(&mut stream), input);
        assert_eq!(next(&mut stream).0, "r8/reset");
        editor.channel.end(&editor.session);
        assert_eq!(next(&mut stream).0, "r8/ready");
        close(stream);
        editor.channel.stands();
        assert_eq!(next(&mut editor.connection()).0, "r8/prompt");
    }

    /// A folder that another user can enter, or a link to one, holds no editor of the user.
    #[test]
    fn a_folder_that_others_enter_has_no_channel() {
        let editor = Editor::new("channel-open");
        let address = |folder: &std::path::Path| folder.join("r8").display().to_string();
        assert!(connect(&address(&editor.folder)).is_ok());
        let link = editor.folder.join("link");
        std::os::unix::fs::symlink(&editor.folder, &link).expect("a link");
        assert!(connect(&address(&link)).is_err());
        for mode in [0o777, 0o711, 0o770] {
            let open = std::fs::Permissions::from_mode(mode);
            std::fs::set_permissions(&editor.folder, open).expect("the folder's mode");
            let refused = connect(&address(&editor.folder)).err().map(|e| e.kind());
            assert_eq!(refused, Some(io::ErrorKind::PermissionDenied), "{mode:o}");
        }
        assert!(connect("/tmp/r8-of-none").is_err());
    }

    /// Statements run on where the editor takes no message, and r8 ends: the end of its
    /// wait is the proof, since the editor never reads.
    #[test]
    fn no_statement_waits_for_the_editor() {
        let mut editor = Editor::new("channel-slow");
        let _stream = editor.connection();
        let text = format!("a = 1 # {}", "x".repeat(200_000));
        for _ in 0..MOST_WAITING {
            editor.enter(&text);
        }
        assert!(editor.channel.queue.is_none());
        let channel = std::mem::replace(&mut editor.channel, Channel::to(None));
        let began = std::time::Instant::now();
        channel.close();
        assert!(began.elapsed() < Duration::from_secs(30));
    }
}
