//! What r8 tells of a text without a run, for a program that writes r8 with the user, such as
//! the agent of an app: the faults, and what each statement gives. The answer holds names and
//! types, and no value of a table: a factor has the number of its levels, and the session that
//! follows a text decides no fault by them.

use serde_json::{Value as Json, json};

use super::document::Document;
use super::told;
use crate::columns::column_summaries;
use crate::{Followed, Session, Value, restore};

/// The columns of a table that the answer names.
const COLUMNS: usize = 100;

/// `document -> {faults, statements}`: the errors and the warnings that the editor shows, and for
/// each statement its first and last line, from 1, the name that it binds, and its type, `null`
/// where only a run tells it. A table has the names and the types of its first columns, and the
/// number of all.
pub fn check(document: &Document) -> Json {
    let line = |at: u32| document.position(at as usize).line + 1;
    let faults = document.failures().map(|f| {
        let is_error = f.error.severity == rtemis_r8::diagnostic::Severity::Error;
        json!({"line_number": line(f.at.start), "is_error": is_error, "message": told(f)})
    });
    let given = document.followed().iter().map(Some);
    json!({"faults": faults.collect::<Vec<_>>(), "statements": statements(document, given)})
}

/// The lines, the name, and the type of each statement of `document`, which gives `given`. One of
/// `None` has the type `null` and `is_withheld`.
fn statements<'a>(document: &Document, given: impl Iterator<Item = Option<&'a Followed>>) -> Json {
    let line = |at: u32| document.position(at as usize).line + 1;
    let names = document.followed().iter().map(|f| &f.name);
    let statements = document.statements().iter().zip(names).zip(given);
    let statements = statements.map(|((s, name), f)| {
        let of = f.map(Followed::type_line).unwrap_or_default();
        let mut given = json!({
            "first_line_number": line(s.span().start),
            "last_line_number": line(s.span().end),
            "name": name,
            "type": (!of.is_empty()).then_some(of),
        });
        if f.is_none() {
            given["is_withheld"] = true.into();
        }
        if let Some(Value::Table(t)) = f.map(|f| &f.value) {
            let columns = column_summaries(t, 0, COLUMNS).into_iter();
            given["columns"] = columns
                .map(|c| json!({"name": c.name, "type": c.ty}))
                .collect();
            given["n_columns"] = t.columns().len().into();
        }
        given
    });
    statements.collect()
}

/// `(document, session, values) -> {text, values, faults, statements}`: the answer of [`check()`]
/// with the values of the script hidden ([`Session::hide()`]), the text with the marks, and the
/// values of all marks, which stand in no other part of the answer. The types are those of the
/// text with the marks, and `is_withheld` is `true` of a statement whose type it does not tell.
/// `session` is the one before the first statement.
pub fn check_hidden(document: &Document, session: &Session, mut values: Vec<String>) -> Json {
    let hidden = session.hide(document.part(document.whole()), &mut values);
    let faults = hidden.faults.into_iter().map(|f| {
        let line = document.position(f.at.start as usize).line + 1;
        let is_error = f.severity == rtemis_r8::diagnostic::Severity::Error;
        let message = f.told.clone().map_or_else(|| f.withheld(), told);
        json!({"line_number": line, "is_error": is_error, "message": message})
    });
    json!({
        "text": hidden.text,
        "faults": faults.collect::<Vec<_>>(),
        "statements": statements(document, hidden.followed.iter().map(Option::as_ref)),
        "values": values,
    })
}

/// `(text, values) -> {text}`: `text`, which holds marks, with the values that they stand for;
/// `{refused}`, the reason, where a mark stands for none.
pub fn restored(text: &str, values: &[String]) -> Json {
    match restore(text, values) {
        Ok(text) => json!({"text": text}),
        Err(reason) => json!({"refused": reason}),
    }
}

/// The texts of the array `x` of a request.
pub fn texts(x: &Json) -> Vec<String> {
    let items = x.as_array().into_iter().flatten();
    items
        .filter_map(|v| Some(v.as_str()?.to_string()))
        .collect()
}
