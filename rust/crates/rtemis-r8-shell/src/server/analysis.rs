//! What r8 tells of a text without a run, for a program that writes r8 with the user, such as
//! the agent of an app: the diagnostics, and what each statement gives. The answer holds names and
//! types, and no value of a table: a factor has the number of its levels, and the session that
//! follows a text decides no diagnostic by them.

use serde_json::{Value as Json, json};

use rtemis_r8_lang::RATIONALE;

use super::document::Document;
use super::told;
use crate::arguments::FollowedArgument;
use crate::columns::column_summaries;
use crate::document::severity_name;
use crate::{Followed, Session, Value, restore};

/// The columns of a table that the answer names.
const COLUMNS: usize = 100;

/// `document -> {diagnostics, statements}`: the errors and the warnings that the editor shows, and for
/// each statement its first and last line, from 1, the name that it binds, the text of the lines
/// of `///` above it, `null` where there are none, and its type, `null` where only a run tells it. A table has the names and the types of its first columns, and the
/// number of all. The block `args` has its arguments, each with its name, its type, whether a run
/// must give it, its description, its unit, and its lines of `///`.
pub fn analyze(document: &Document) -> Json {
    let line = |at: u32| document.position(at as usize).line + 1;
    let diagnostics = document.failures().map(|f| {
        let severity = severity_name(f.error.severity);
        json!({"line_number": line(f.at.start), "severity": severity, "message": told(f)})
    });
    let given = document.followed().iter().map(Some);
    json!({"diagnostics": diagnostics.collect::<Vec<_>>(), "statements": statements(document, given)})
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
            RATIONALE: f.and_then(|f| f.rationale.as_deref()),
            "type": (!of.is_empty()).then_some(of),
        });
        if f.is_none() {
            given["is_withheld"] = true.into();
        }
        if let Some(f) = f.filter(|f| !f.arguments.is_empty()) {
            given["arguments"] = f.arguments.iter().map(argument).collect();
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

/// An argument of the block `args`.
pub(super) fn argument(a: &FollowedArgument) -> Json {
    json!({
        "name": a.name,
        "type": (!a.ty.is_empty()).then_some(&a.ty),
        "is_required": a.is_required,
        "description": a.description,
        "unit": a.unit,
        RATIONALE: Some(&a.rationale).filter(|r| !r.is_empty()),
    })
}

/// `(document, session, values) -> {text, hidden_values, diagnostics, statements}`: the answer of [`analyze()`]
/// with the values of the script hidden ([`Session::hide()`]), the text with the marks, and the
/// values of all marks, which stand in no other part of the answer. The types are those of the
/// text with the marks, and `is_withheld` is `true` of a statement whose type it does not tell.
/// `session` is the one before the first statement.
pub fn analyze_with_hidden_values(
    document: &Document,
    session: &Session,
    mut values: Vec<String>,
) -> Json {
    let hidden = session.hide(document.part(document.whole()), &mut values);
    let diagnostics = hidden.faults.into_iter().map(|f| {
        let line = document.position(f.at.start as usize).line + 1;
        let severity = severity_name(f.severity);
        let message = f.told.clone().map_or_else(|| f.withheld(), told);
        json!({"line_number": line, "severity": severity, "message": message})
    });
    json!({
        "text": hidden.text,
        "diagnostics": diagnostics.collect::<Vec<_>>(),
        "statements": statements(document, hidden.followed.iter().map(Option::as_ref)),
        "hidden_values": values,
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
