//! r8 in the browser: a session whose outputs are documents of JSON, for the script of a
//! page. `src/main.rs` exports its functions from a module of WebAssembly.

mod guard;

use std::cell::RefCell;
use std::collections::BTreeMap;
use std::ops::Range;

use rtemis_r8::diagnostic::{Diagnostic, Severity};
use rtemis_r8::problem::R8Syntax;
use rtemis_r8::table::owned::PageOptions;
use rtemis_r8_lang::SourceSpan;
use rtemis_r8_shell::document::{
    End, OutputDocument, completions_json, help_json, message_json, offset, page_json,
};
use rtemis_r8_shell::{Session, Sink, Table, Value, fault_text, stopped_text};

use guard::{Ended, guarded};

/// The rows and the columns of a table that its output shows. The page asks for others.
const FIRST_PAGE: (usize, usize) = (50, 20);
/// The characters of a line of the structure of a value.
const WIDTH: usize = 80;

/// The answer for an output whose table the page let go.
const GONE: &str = "This table was cleared, so that r8 cannot show more of it.\n  \
                    Suggestion: run its statement again";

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
        Ended::Fault(place) => error(&fault_text(&place, false)),
    }
}

/// A session, and the tables of the outputs that the page shows.
#[derive(Default)]
pub struct Host {
    session: Session,
    /// Each table under the number of its output. A table shares its columns with the
    /// session's.
    tables: BTreeMap<usize, Table>,
    /// The number of tables that outputs have shown.
    shown: usize,
}

impl Host {
    /// Runs the statements of `text`, and gives `send` a document for each output as it
    /// comes, and one at the end of each statement. A stop, a fault, and an error end the
    /// text, and the session keeps the values of the statements before.
    pub fn run(&mut self, text: &str, send: &mut dyn FnMut(String)) {
        let mut page = Page {
            tables: &mut self.tables,
            shown: &mut self.shown,
            text,
            statement: 0,
            send,
        };
        let ran = guarded(|| self.session.run(text, &mut page));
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

    /// `(output, rows, columns) -> document`: another page of the table of an output, or a
    /// message for an output that holds none.
    pub fn page(&self, output: usize, rows: Range<usize>, columns: Range<usize>) -> String {
        answered(|| match self.tables.get(&output) {
            Some(t) => page_json(output, &t.page(rows, columns, &options())),
            None => message_json(GONE, Severity::Error),
        })
    }

    /// Lets the table of an output go, whose place on the page is cleared.
    pub fn release(&mut self, output: usize) {
        self.tables.remove(&output);
    }

    /// `topic -> document`: the help of `topic`, or of r8 for an empty one.
    pub fn help(&self, topic: &str) -> String {
        answered(|| match self.session.help(topic) {
            Ok(help) => help_json(&help),
            Err(message) => message_json(&message, Severity::Error),
        })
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
}

fn options() -> PageOptions {
    PageOptions::default().syntax(&R8Syntax).base(1).exact(true)
}

/// The page, which takes the outputs of a text that runs.
struct Page<'a> {
    tables: &'a mut BTreeMap<usize, Table>,
    shown: &'a mut usize,
    text: &'a str,
    /// The statement that runs, from 0.
    statement: usize,
    send: &'a mut dyn FnMut(String),
}

impl Page<'_> {
    fn send(&mut self, document: &OutputDocument) {
        (self.send)(document.json(self.statement));
    }
}

impl Sink for Page<'_> {
    fn value(&mut self, value: &Value, _: SourceSpan) {
        let Value::Table(table) = value else {
            return self.send(&OutputDocument::Value(&value.layout(WIDTH)));
        };
        *self.shown += 1;
        let output = *self.shown;
        let (rows, columns) = FIRST_PAGE;
        let page = &table.page(0..rows, 0..columns, &options());
        self.tables.insert(output, table.clone());
        self.send(&OutputDocument::Table { output, page });
    }

    fn binding(&mut self, line: &Diagnostic, _: SourceSpan) {
        self.send(&OutputDocument::Binding(line));
    }

    fn message(&mut self, message: &Diagnostic, _: SourceSpan) {
        self.send(&OutputDocument::Message(message));
    }

    fn ended(&mut self, session: &Session, at: SourceSpan) {
        let entries = session.log().entries();
        if let Some(entry) = entries.last() {
            let position = entries.len() - 1;
            let text = self.text;
            self.send(&OutputDocument::Ended(End::Whole {
                entry,
                position,
                at,
                text,
            }));
        }
        self.statement += 1;
    }
}

#[cfg(test)]
mod tests;
