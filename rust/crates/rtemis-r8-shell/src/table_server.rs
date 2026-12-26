//! The table of one file for a tab of an editor, `r8 table-server <path>`: the editor starts
//! one for each tab, and the two speak JSON-RPC over the standard input and output, in the
//! frames of the Language Server Protocol.
//!
//! `r8/read` reads the file, also a second time once it has changed, and `r8/page`,
//! `r8/arrange`, and `r8/close` then ask for its table as they do for one of the prompt
//! ([`crate::channel`]). A relative path begins in the folder in which the editor starts
//! r8. The server writes no file and opens no connection, and ends with its input.

use std::io::{self, IsTerminal};
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::sync::mpsc::sync_channel;
use std::thread;

use lsp_server::{Connection, Message, Response};
use rtemis_r8_shell::{Output, Session, Transcript, Value, call_fault_text, message_text, reading};
use serde_json::{Value as Json, json};

use crate::channel::{Held, MOST_WAITING, answer, held};

/// Serves the table of the file `path` at the standard input and output, until the editor
/// closes them.
pub fn serve(path: &str) -> Result<(), String> {
    if io::stdin().is_terminal() {
        return Err(
            "`r8 table-server` must be started by a code editor, not at a terminal.\n  \
             Suggestion: start r8's prompt with `r8`, and write `read_table(\"labs.csv\")` there"
                .into(),
        );
    }
    let (connection, _threads) = Connection::stdio();
    let tables = Held::default();
    let (queue, told) = sync_channel(MOST_WAITING);
    held(&tables).queue = Some(queue);
    let sender = connection.sender.clone();
    thread::spawn(move || {
        for notification in told {
            let _ = sender.send(Message::Notification(notification));
        }
    });
    for message in &connection.receiver {
        let Message::Request(asked) = message else {
            continue;
        };
        if asked.method != "r8/read" {
            let answer = Response::new_ok(asked.id.clone(), answer(&asked, &tables));
            let _ = connection.sender.send(answer.into());
            continue;
        }
        // The pages of the table that the tab shows wait for no read.
        let (sender, tables, path) = (connection.sender.clone(), tables.clone(), path.to_string());
        thread::spawn(move || {
            let answer = Response::new_ok(asked.id, read(&path, &tables));
            let _ = sender.send(answer.into());
        });
    }
    Ok(())
}

/// Reads the file `path` and keeps its table for the tab: the `output` by which the tab
/// asks for it, or `null` where r8 refuses the file; the `message` of the read or of the
/// refusal; and the `statement` that reads the file in a script.
fn read(path: &str, tables: &Held) -> Json {
    let (name, statement) = reading(path);
    let mut session = Session::new();
    let mut said = Transcript::default();
    let run = || session.run(&statement, &mut said);
    let ran = catch_unwind(AssertUnwindSafe(run));
    let message = match ran {
        Ok(Ok(())) => {
            said.outputs
                .retain(|(o, _)| !matches!(o, Output::Binding(_)));
            said.text()
        }
        Ok(Err(failure)) => message_text(&failure.error),
        Err(_) => call_fault_text("table_server.rs:read"),
    };
    let output = match session.get(&name).cloned() {
        Some(Value::Table(table)) => {
            let mut held = held(tables);
            held.session = session;
            Some(held.keep(&name, table))
        }
        _ => None,
    };
    json!({"output": output, "message": message.trim_end(), "statement": statement})
}
