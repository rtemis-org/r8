//! What r8 tells of a text without a run, for a program that writes r8 with the user, such as
//! the agent of an app: the faults, and what each statement gives. The answer holds names and
//! types, and no value of a table: a factor has the number of its levels, and the session that
//! follows a text decides no fault by them.

use serde_json::{Value as Json, json};

use super::document::Document;
use super::told;
use crate::Value;
use crate::columns::column_summaries;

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
        json!({"line": line(f.at.start), "is_error": is_error, "message": told(f)})
    });
    let statements = document.statements().iter().zip(document.followed());
    let statements = statements.map(|(s, f)| {
        let of = f.type_line();
        let mut given = json!({
            "from_line": line(s.span().start),
            "to_line": line(s.span().end),
            "name": f.name,
            "type": (!of.is_empty()).then_some(of),
        });
        if let Value::Table(t) = &f.value {
            let columns = column_summaries(t, 0, COLUMNS).into_iter();
            given["columns"] = columns
                .map(|c| json!({"name": c.name, "type": c.ty}))
                .collect();
            given["n_columns"] = t.columns().len().into();
        }
        given
    });
    json!({"faults": faults.collect::<Vec<_>>(), "statements": statements.collect::<Vec<_>>()})
}
