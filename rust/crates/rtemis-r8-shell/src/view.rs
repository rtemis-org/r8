//! The command `:view`: the table that a host shows in a view of its own, such as a tab
//! of an editor.

use rtemis_r8::ir::Logic;
use rtemis_r8::table::owned::Table;
use rtemis_r8_lang::{Call, Statement, StatementKind, parse};

use crate::output::{Sink, message_text};
use crate::session::{Run, Session};
use crate::value::Value;

const FORM: &str = "Suggestion: write `:view labs`";

impl Session {
    /// `"labs |> filter(age >= 18)" -> table`: the table that `text`, one value after
    /// `:view`, gives. It binds no name and the log keeps no entry of it. `sink` takes the
    /// messages of the text alone. The error is that of the text, or states that it gives
    /// no table.
    pub fn view(&self, text: &str, sink: &mut dyn Sink) -> Result<Table, String> {
        let script = parse(text).map_err(|e| message_text(&self.syntax_failure(&e, text).error))?;
        let [statement] = script.statements() else {
            let given = match script.statements().len() {
                0 => "none".to_string(),
                n => format!("{n} statements"),
            };
            return Err(format!(
                "`:view` must be given one table, not {given}.\n  {FORM}"
            ));
        };
        let value = match statement.kind() {
            StatementKind::Value(v) => {
                let mut run = Run::new(text, statement.span(), sink);
                let value = self.printed(v, &mut run);
                value.map_err(|r| message_text(&r.failure(text).error))?
            }
            StatementKind::Binding { name, .. } => {
                let name = name.name();
                return Err(format!(
                    "`:view` must be given a table, not a statement that gives `{name}` its \
                     value.\n  Suggestion: run the statement first, then write `:view {name}`"
                ));
            }
            _ => return Err(format!("`:view` must be given one table.\n  {FORM}")),
        };
        let given = match &value {
            Value::Table(table) => return Ok(table.clone()),
            Value::Constant(Logic::Array(_)) => "a list".to_string(),
            Value::Rule(_) => "a rule".to_string(),
            other => match other.printed_kind() {
                Some(kind) => kind.to_string(),
                None => format!("`{}`", rtemis_r8::message::cut_text(&other.text(), 40)),
            },
        };
        Err(format!(
            "`:view` must be given a table, not {given}.\n  \
             Suggestion: write the value without `:view` to print it"
        ))
    }
}

/// `(before, call) -> command`: the command for `call`, `view(labs)` in another language,
/// whose table stands in it or `before` it in a pipeline; `None` where neither is a value on
/// one line.
pub(crate) fn command_of(before: &str, call: &Call, text: &str) -> Option<String> {
    let given = match call.arguments().first() {
        Some(a) => {
            let at = a.value().span();
            &text[at.start as usize..at.end as usize]
        }
        None => before.trim_end().strip_suffix("|>")?.trim(),
    };
    let script = parse(given).ok()?;
    let is_value = |s: &Statement| matches!(s.kind(), StatementKind::Value(_));
    let is_one = matches!(script.statements(), [s] if is_value(s));
    (is_one && !given.contains('\n')).then(|| format!(":view {given}"))
}

/// The message of `:view text` at a terminal that the extension of VS Code did not open, which
/// may stand in VS Code too.
pub fn no_editor_text(text: &str) -> String {
    format!(
        "`:view` must be run in a terminal that the r8 extension of VS Code opened, which shows \
         the table in a tab.\n  \
         Suggestion: run the command `r8: Start REPL` in VS Code, or write `{text}` to print the \
         table here"
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::Transcript;

    #[test]
    fn view_takes_one_table_and_leaves_the_session_as_it_was() {
        let mut session = Session::new();
        let folder = std::env::temp_dir().join(format!("r8-view-{}", std::process::id()));
        std::fs::create_dir_all(&folder).expect("a folder");
        let file = folder.join("labs.csv");
        std::fs::write(&file, "id,age\na,17\nb,40\n").expect("a file");
        let read = format!(
            "labs = read_table(\"{}\")\nx = [1, 2]",
            crate::tests::path_text(&file)
        );
        session
            .run(&read, &mut Transcript::default())
            .expect("a table");
        let view = |text: &str| session.view(text, &mut Transcript::default());
        assert_eq!(
            view("labs |> filter(age >= 18)").expect("a table").rows(),
            1
        );
        for (text, expected) in [
            ("", "one table, not none.\n  Suggestion: write `:view labs`"),
            ("labs\nlabs", "one table, not 2 statements."),
            ("x", "a table, not a list."),
            ("1 + 2", "a table, not `3`."),
            ("type_of(labs)", "a table, not a type."),
            ("a = labs", "then write `:view a`"),
            ("lab", "Suggestion: write `labs`"),
            ("labs |>", ""),
        ] {
            let message = view(text).expect_err(text);
            assert!(message.contains(expected), "{text}: {message}");
        }
        assert_eq!(session.log().entries().len(), 2);
        std::fs::remove_dir_all(&folder).expect("the folder");
    }
}
