//! What r8 answers to the page of a table, in every host of the page. The answers to an
//! arrangement are the core's, [`Viewers::arrange()`] and [`Viewers::arrange_here()`].

use std::panic::{AssertUnwindSafe, catch_unwind};

use rtemis_r8::diagnostic::Severity;
use rtemis_r8::diagnostic::styled::message_text;
use rtemis_r8::table::view::Viewers;
use rtemis_r8::table::view::document::lines;
use serde_json::{Value as Json, json};

use super::{condition, offset, role_styles};
use crate::{Command, Session, Table, Value};

/// `(viewers, session, text, table) -> output`: keeps `table`, which `text` gave, for a viewer,
/// and gives its number. The messages call it by its name in `session`, or `table`.
pub fn keep(viewers: &Viewers, session: &Session, text: &str, table: Table) -> usize {
    let is_name = session.get(text).is_some();
    let name = if is_name { text } else { "table" };
    viewers.keep(text, name, table)
}

/// `(viewers, session, method, of) -> answer`: the answer to the question `method`, or `None`
/// to one that this r8 does not know, and to one at which r8 has a fault. `session` gives the
/// session, whose values a condition reads.
///
/// - `r8/open`: the number `output` of the table that `name` holds, or `null`.
/// - `r8/close`: lets the table `output` go.
/// - `r8/page`: the cells in sight, as [`Viewers::page()`] states.
/// - `r8/condition`: what the field of the condition shows with the cursor at `cursor`, in
///   UTF-16 units.
/// - `r8/role_styles`: the colors of r8's print.
pub fn answer(
    viewers: &Viewers,
    session: impl FnOnce() -> Session,
    method: &str,
    of: &Json,
) -> Option<Json> {
    let number = |name: &str| of[name].as_u64().unwrap_or_default() as usize;
    let output = number("output");
    match method {
        "r8/role_styles" => Some(role_styles()),
        "r8/open" => {
            let (name, session) = (of["name"].as_str()?, session());
            let table = match session.get(name) {
                Some(Value::Table(table)) => Some(table.clone()),
                _ => None,
            };
            let output = table.map(|t| keep(viewers, &session, name, t));
            Some(json!({"output": output}))
        }
        "r8/close" => {
            viewers.close(output);
            Some(json!({"output": output}))
        }
        "r8/page" => viewers.page(output, of),
        "r8/condition" => {
            let (table, name) = viewers.table(output)?;
            let text = of["text"].as_str()?;
            let cursor = offset(text, 0, number("cursor"));
            let find = || {
                let (session, call) = session().at_condition(table, &name);
                condition(&session, &call, text, cursor)
            };
            catch_unwind(AssertUnwindSafe(find)).ok()
        }
        _ => None,
    }
}

/// `(viewers, session, table_of, question) -> document`: the answer to `{"method": "r8/page",
/// "params": {...}}` in a host without threads. That to `r8/arrange` holds the rows, which
/// [`Viewers::arrange_here()`] finds. `r8/open` also takes the number `shown` of a table that
/// the page shows, which `table_of` gives, with the `text` of its statement.
pub fn viewer_json(
    viewers: &Viewers,
    session: &Session,
    table_of: impl FnOnce(usize) -> Option<Table>,
    question: &str,
) -> String {
    let question: Json = serde_json::from_str(question).unwrap_or_default();
    let of = &question["params"];
    let found = match question["method"].as_str() {
        Some("r8/arrange") => {
            let output = of["output"].as_u64().unwrap_or_default() as usize;
            viewers.arrange_here(output, of, session)
        }
        Some("r8/open") if of["shown"].is_u64() => {
            let shown = of["shown"].as_u64().unwrap_or_default() as usize;
            let text = of["text"].as_str().unwrap_or_default();
            let output = table_of(shown).map(|table| keep(viewers, session, text, table));
            Some(json!({"output": output}))
        }
        Some(method) => answer(viewers, || session.clone(), method, of),
        None => None,
    };
    viewer_answer(&found.unwrap_or_default())
}

/// `(viewers, question, message) -> document`: the answer to a question that ended before its
/// end. For `r8/arrange`, `message` says why, and the page keeps the rows that it shows.
pub fn unanswered_json(viewers: &Viewers, question: &str, message: &str) -> String {
    let question: Json = serde_json::from_str(question).unwrap_or_default();
    let of = &question["params"];
    let output = of["output"].as_u64().unwrap_or_default() as usize;
    let table = viewers.table(output);
    let answer = match (question["method"].as_str(), table) {
        (Some("r8/arrange"), Some((table, _))) => json!({
            "output": output, "request": of["request"], "rows": null, "total": table.rows(),
            "undecided": 0, "condition": of["condition"], "by": of["by"], "message": message, "statement": null,
        }),
        _ => Json::Null,
    };
    viewer_answer(&answer)
}

fn viewer_answer(answer: &Json) -> String {
    json!({"kind": "viewer_answer", "answer": answer}).to_string()
}

/// `(output, text, place) -> document`: the table `output`, which `text` after `:view` gave, for a
/// viewer that the page opens. A page without viewers shows the `lines`, which say that `:view`
/// has none at `place`.
pub fn view_json(output: usize, text: &str, place: &str) -> String {
    let refusal = Command::View(text).at_terminal_text(place);
    let lines = lines(&message_text(&refusal, Severity::Error).lines);
    json!({"kind": "view", "output": output, "text": text, "lines": lines}).to_string()
}
