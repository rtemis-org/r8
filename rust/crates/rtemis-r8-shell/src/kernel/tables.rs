//! The tables that front ends show in viewers beside a notebook. A viewer asks for the cells
//! in sight, and is answered on the thread of its connection, also while a cell runs.
//!
//! JupyterLab asks over a comm, the protocol's connection to a page: one comm for each viewer,
//! of the target [`TARGET`], which the page opens with the `name` of a table, or with the
//! `output` that the command `:view` gave. The kernel then tells `opened`, or closes the comm
//! with a `message`. The page asks `{id, method, params}`, whose answer is `{id, result}`, by
//! the methods of [`answer()`], and is told `arranged` once the rows of a sort or a condition
//! are found.
//!
//! VS Code lets an extension run the text of a cell and nothing else, so its extension asks by
//! the text [`QUESTION`] and `{method, params}`, and the output of that text is the answer.

use std::sync::mpsc::{Sender, channel, sync_channel};
use std::sync::{Arc, Mutex};
use std::thread;

use lsp_server::Request as Question;
use rtemis_r8::table::owned::Table;
use rtemis_r8_lang::shown;
use rtemis_r8_shell::Session;
use serde_json::{Value as Json, json};

use super::front::{Asked, Front};
use super::zmtp::locked;
use crate::channel::{Held, MOST_WAITING, answer, held};

/// The name that a page states when it opens a comm for a viewer.
const TARGET: &str = "r8.table";
/// What a question of VS Code's extension starts with, in place of the text of a cell.
const QUESTION: &str = ":viewer ";

/// The viewers of the front ends, each with its table.
pub struct Tables {
    front: Arc<Front>,
    held: Held,
    viewers: Mutex<Vec<Viewer>>,
}

/// A viewer: the number of its table, what gave the table, and who hears of its rows.
struct Viewer {
    output: u64,
    text: String,
    hearer: Hearer,
}

enum Hearer {
    /// The command `:view` gave the table, and no viewer has taken it yet, or the viewer asks
    /// nothing at the moment.
    Nobody,
    /// The page at the other end of a comm.
    Comm(String),
    /// A question that waits for the rows. It ends without an answer where another hearer
    /// takes its place.
    Question(Sender<Json>),
}

impl Tables {
    pub fn new(front: Arc<Front>) -> Arc<Tables> {
        let (queue, told) = sync_channel(MOST_WAITING);
        let tables = Arc::new(Tables {
            front,
            held: Held::default(),
            viewers: Mutex::default(),
        });
        held(&tables.held).queue = Some(queue);
        let own = Arc::clone(&tables);
        thread::spawn(move || told.iter().for_each(|n| own.arranged(n.params)));
        tables
    }

    /// Takes the session after a cell, from which the next viewers open their tables.
    pub fn take_session(&self, session: &Session) {
        held(&self.held).session = session.clone();
    }

    /// Keeps `table`, which `text` gave, until its viewer closes or `text` is viewed again,
    /// and gives its number.
    pub fn keep(&self, text: &str, table: Table) -> u64 {
        let output = held(&self.held).keep(text, table) as u64;
        self.add(output, text, Hearer::Nobody);
        output
    }

    /// Adds a viewer in place of an earlier one of the same text, whose page may be gone.
    fn add(&self, output: u64, text: &str, hearer: Hearer) {
        self.drop_where(|v| v.text == text && v.output != output);
        let mut viewers = locked(&self.viewers);
        viewers.retain(|v| v.output != output);
        viewers.push(Viewer {
            output,
            text: text.to_string(),
            hearer,
        });
    }

    /// Lets the tables of some viewers go, and closes their comms.
    fn drop_where(&self, is_gone: impl Fn(&Viewer) -> bool) {
        let gone: Vec<Viewer> = locked(&self.viewers)
            .extract_if(.., |v| is_gone(v))
            .collect();
        for v in gone {
            self.ask("r8/close", json!({"output": v.output}));
            if let Hearer::Comm(id) = v.hearer {
                self.front.tell("comm_close", &id, &json!({}));
            }
        }
    }

    fn ask(&self, method: &str, params: Json) -> Option<Json> {
        answer(
            &Question::new(0.into(), method.to_string(), params),
            &self.held,
        )
    }

    /// Tells the viewer of a table the rows that it asked for.
    fn arranged(&self, told: Json) {
        let viewers = locked(&self.viewers);
        let viewer = viewers.iter().find(|v| told["output"] == v.output);
        match viewer.map(|v| &v.hearer) {
            Some(Hearer::Comm(id)) => {
                self.front.tell("comm_msg", id, &json!({"arranged": told}));
            }
            Some(Hearer::Question(waits)) => {
                let _ = waits.send(told);
            }
            Some(Hearer::Nobody) | None => (),
        }
    }

    /// Opens the table that `of` names, or takes the one that `:view` gave: its number and
    /// what gave it. The error is the message for a table that is not there.
    fn open(&self, of: &Json, hearer: Hearer) -> Result<Json, String> {
        let kept = |output: u64| {
            let viewers = locked(&self.viewers);
            let viewer = viewers.iter().find(|v| v.output == output);
            viewer.map(|v| (output, v.text.clone()))
        };
        let named = |name: &str| {
            let output = self.ask("r8/open", json!({"name": name}))?["output"].as_u64()?;
            Some((output, name.to_string()))
        };
        let found = match of["output"].as_u64() {
            Some(output) => kept(output),
            None => named(of["name"].as_str().unwrap_or_default()),
        };
        let (output, text) = found.ok_or_else(|| {
            let table = of["name"].as_str();
            let table = table.map_or("this table".to_string(), |n| {
                format!("a table `{}`", shown(n))
            });
            format!(
                "The session does not hold {table}.\n  Suggestion: run the cell that makes the \
                 table, and open the viewer again"
            )
        })?;
        self.add(output, &text, hearer);
        Ok(json!({"output": output, "text": text}))
    }

    /// Takes a message of a comm.
    pub fn comm(&self, asked: &Asked) {
        let of = &asked.request.content;
        let id = of["comm_id"].as_str().unwrap_or_default();
        let is_own = |v: &Viewer| matches!(&v.hearer, Hearer::Comm(own) if own == id);
        match &*asked.request.kind {
            "comm_open" => {
                let opened = match of["target_name"] == TARGET {
                    true => self.open(&of["data"], Hearer::Comm(id.to_string())),
                    // The protocol asks for a close of a comm of an unknown target.
                    false => Err(String::new()),
                };
                match opened {
                    Ok(opened) => self.front.tell("comm_msg", id, &json!({"opened": opened})),
                    Err(message) => {
                        self.front
                            .tell("comm_close", id, &json!({"message": message}));
                    }
                }
            }
            "comm_msg" => {
                let output = locked(&self.viewers)
                    .iter()
                    .find(|v| is_own(v))
                    .map(|v| v.output);
                let Some(output) = output else {
                    return self.front.tell("comm_close", id, &json!({}));
                };
                let asked = &of["data"];
                let mut params = asked["params"].clone();
                params["output"] = json!(output);
                let result = self.ask(asked["method"].as_str().unwrap_or_default(), params);
                let told = json!({"id": asked["id"], "result": result});
                self.front.tell("comm_msg", id, &told);
            }
            _ => {
                // The page has closed the comm, and no close goes back to it.
                let output = locked(&self.viewers)
                    .iter_mut()
                    .find(|v| is_own(v))
                    .map(|v| {
                        v.hearer = Hearer::Nobody;
                        v.output
                    });
                self.drop_where(|v| Some(v.output) == output);
            }
        }
    }

    /// Whether a cell holds a question of VS Code's extension.
    pub fn is_question(&self, asked: &Asked) -> bool {
        let code = asked.request.content["code"].as_str();
        asked.is_cell() && code.is_some_and(|c| c.starts_with(QUESTION))
    }

    /// Answers `:viewer {"method": "r8/page", "params": ...}` by an output of JSON. The answer
    /// to an arrangement comes once its rows are found.
    pub fn question(&self, asked: &Asked) {
        let code = asked.request.content["code"].as_str().unwrap_or_default();
        let of: Json = serde_json::from_str(&code[QUESTION.len()..]).unwrap_or_default();
        let found = self.found(of["method"].as_str().unwrap_or_default(), &of["params"]);
        let output = json!({"data": {"application/json": found}, "metadata": {}});
        self.front.publish("display_data", &output, asked);
        // The question takes no number, since the notebook does not show it.
        let reply = json!({
            "status": "ok", "execution_count": 0, "payload": [], "user_expressions": {},
        });
        self.front.reply(asked, &reply);
    }

    fn found(&self, method: &str, params: &Json) -> Json {
        match method {
            "r8/open" => match self.open(params, Hearer::Nobody) {
                Ok(opened) => opened,
                Err(message) => json!({"message": message}),
            },
            "r8/close" => {
                self.drop_where(|v| params["output"] == v.output);
                Json::Null
            }
            "r8/arrange" => {
                let (sender, found) = channel();
                for v in locked(&self.viewers).iter_mut() {
                    if params["output"] == v.output {
                        v.hearer = Hearer::Question(sender.clone());
                    }
                }
                drop(sender);
                let asked = self.ask(method, params.clone());
                asked.and_then(|_| found.recv().ok()).into()
            }
            _ => self.ask(method, params.clone()).into(),
        }
    }
}
