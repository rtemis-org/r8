//! The command `:view`: the table that a host shows in a view of its own, such as a tab
//! of an editor.

use rtemis_r8::ir::Logic;
use rtemis_r8::name::clean::{Style, clean_name};
use rtemis_r8::name::is_identifier;
use rtemis_r8::table::owned::{ArrayValue, OwnedColumn, Settings, Table};
use rtemis_r8::table::view::{Arrangement, Rows};
use rtemis_r8_lang::{Call, Statement, StatementKind, ValueKind, format, parse};

use crate::call::FUNCTIONS;
use crate::complete::bare;
use crate::output::{Sink, Transcript, call_fault_text, message_text};
use crate::session::{Failure, Run, SYNTAX, Session};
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
                let value = self.any_value(v, &mut run);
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
            Value::Constant(Logic::Array(_)) | Value::Typed(ArrayValue::Array(_)) => {
                "a list".to_string()
            }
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

/// `(text, arrangement) -> statement`, `"labs" -> "labs |>\n  filter(age >= 18)"`: the statement
/// that gives the rows of `arrangement` of the table that `text` gives, as [`format()`] lays it
/// out. `None` where every row stands in its order, and where `text` is no value on one line.
fn statement_of(text: &str, arrangement: &Arrangement) -> Option<String> {
    let calls = [filter_call(arrangement), sort_call(arrangement)];
    let calls: Vec<String> = calls.into_iter().flatten().collect();
    let text = text.trim();
    let script = parse(text).ok()?;
    let [statement] = script.statements() else {
        return None;
    };
    // A comment after the value would take in the calls.
    let is_whole = statement.span().end as usize == text.len() && !text.contains('\n');
    if calls.is_empty() || !is_whole || !matches!(statement.kind(), StatementKind::Value(_)) {
        return None;
    }
    let made = calls
        .iter()
        .fold(text.to_string(), |x, call| piped(&x, call));
    Some(format(&made).ok()?.trim_end().to_string())
}

fn filter_call(arrangement: &Arrangement) -> Option<String> {
    let condition = arrangement.condition.trim();
    (!condition.is_empty()).then(|| format!("filter({condition})"))
}

fn sort_call(arrangement: &Arrangement) -> Option<String> {
    let names = |by: Vec<&(String, bool)>| {
        let names: Vec<&str> = by.iter().map(|(name, _)| &**name).collect();
        (!names.is_empty()).then(|| names_text(&names))
    };
    let of = &arrangement.by;
    let by = names(of.iter().collect())?;
    let down = names(of.iter().filter(|(_, descends)| *descends).collect());
    let down = down.map_or(String::new(), |d| format!(", descending = {d}"));
    Some(format!("sort({by}{down})"))
}

/// A viewer's condition is one of r8, which reads the values of the session.
impl Rows for Session {
    fn find(
        &self,
        table: &Table,
        name: &str,
        arrangement: &mut Arrangement,
        is_new: bool,
    ) -> Result<(Vec<u32>, String), String> {
        let mut said = Transcript::default();
        let (rows, told) = match is_new {
            true => self.arranged_rows_again(table, name, arrangement, &mut said)?,
            false => (
                self.arranged_rows(table, name, arrangement, &mut said)?,
                String::new(),
            ),
        };
        Ok((rows, told + &said.text()))
    }

    fn statement(&self, text: &str, arrangement: &Arrangement) -> Option<String> {
        statement_of(text, arrangement)
    }

    fn fault(&self) -> String {
        call_fault_text("view.rs:find")
    }
}

impl Session {
    /// `(table, name, arrangement) -> positions`: the positions in `table` of the rows of
    /// `arrangement`, from 0 and in its order, as `filter()` and then `sort()` give them. The
    /// condition reads the values of the session, and `sink` takes its messages. The error is
    /// that of a call over `name`, the name of `table`. No cell is copied but those of the
    /// columns that order the rows of a condition.
    pub fn arranged_rows(
        &self,
        table: &Table,
        name: &str,
        arrangement: &Arrangement,
        sink: &mut dyn Sink,
    ) -> Result<Vec<u32>, String> {
        let condition = arrangement.condition.trim();
        let by: Vec<&str> = arrangement.by.iter().map(|(n, _)| &**n).collect();
        let kept = match filter_call(arrangement) {
            None => None,
            Some(call) => {
                is_one_condition(self, table, condition)?;
                Some(self.positions(table.clone(), name, &call, sink)?)
            }
        };
        let Some(call) = sort_call(arrangement) else {
            return Ok(kept.unwrap_or_else(|| (0..table.rows() as u32).collect()));
        };
        let keys = match &kept {
            Some(rows) => table.index(rows, &by, &Settings::default()).map(|(t, _)| t),
            None => Ok(table.clone()),
        };
        let keys = keys.map_err(|e| message_text(&e.diagnostic(SYNTAX)))?;
        let mut order = self.positions(keys, name, &call, sink)?;
        if let Some(kept) = kept {
            order.iter_mut().for_each(|r| *r = kept[*r as usize]);
        }
        Ok(order)
    }

    /// `(table, name, arrangement) -> (positions, message)`: the rows of `arrangement`, that of
    /// an earlier table, in the new table `table`, as [`Session::arranged_rows()`] gives them.
    /// `arrangement` loses the columns of its order that `table` lacks, and a condition that
    /// the table refuses, each of which the message states.
    pub fn arranged_rows_again(
        &self,
        table: &Table,
        name: &str,
        arrangement: &mut Arrangement,
        sink: &mut dyn Sink,
    ) -> Result<(Vec<u32>, String), String> {
        let mut told = Vec::new();
        arrangement.by.retain(|(column, _)| {
            let is_held = table.names().iter().any(|n| n == column);
            if !is_held {
                told.push(format!(
                    "The sort by `{column}` was turned off: the table has no column `{column}`.\n"
                ));
            }
            is_held
        });
        let mut rows = self.arranged_rows(table, name, arrangement, sink);
        if let Err(refused) = &rows
            && !arrangement.condition.trim().is_empty()
        {
            told.push(format!(
                "The filter was turned off: it does not fit the table.\n{}\n",
                refused.trim_end()
            ));
            arrangement.condition.clear();
            rows = self.arranged_rows(table, name, arrangement, sink);
        }
        Ok((rows?, told.concat()))
    }

    /// `(table, name) -> (session, call)`: the session in which a user writes a condition on
    /// `table`, which `name` holds there, and the text before the condition, `labs |> filter(`.
    pub fn at_condition(&self, table: Table, name: &str) -> (Session, String) {
        let mut session = self.clone();
        session.bind(name, Value::Table(table));
        (session, piped(name, "filter("))
    }

    /// The positions of the rows that `call`, a `filter()` or a `sort()` without its table,
    /// gives of `table`, which has the name `name` in the messages.
    fn positions(
        &self,
        table: Table,
        name: &str,
        call: &str,
        sink: &mut dyn Sink,
    ) -> Result<Vec<u32>, String> {
        let mut session = self.clone();
        session.bind(name, Value::Table(table));
        let text = piped(name, call);
        let failed = |f: Failure| message_text(&f.error);
        let script = parse(&text).map_err(|e| failed(self.syntax_failure(&e, &text)))?;
        let mut run = Run::new(&text, script.statements()[0].span(), sink);
        run.positions = Some(Vec::new());
        if let StatementKind::Value(v) = script.statements()[0].kind() {
            session
                .any_value(v, &mut run)
                .map_err(|r| failed(r.failure(&text)))?;
        }
        Ok(run.positions.unwrap_or_default())
    }
}

/// `"data/labs.csv" -> ("labs", "labs = read_table(\"data/labs.csv\")")`: the name that a
/// script gives the table of the file `path`, and the statement that reads it. The name is
/// the file's, cleaned as a column's is; it takes `table_` before it where the file's name
/// begins with a digit, is a function of r8, or is a reserved word of one of its hosts. A
/// file's name without a word that a cleaning keeps gives `table`.
pub fn reading(path: &str) -> (String, String) {
    let file = std::path::Path::new(path);
    let clean = |text: &str| clean_name(text, Style::Snake, true, 1);
    let stem = file.file_stem().unwrap_or_default().to_string_lossy();
    let (name, after_table) = (clean(&stem), clean(&["table", &*stem].join(" ")));
    // A cleaned name takes `x` before a digit, and `_` after a reserved word.
    let begins_with_digit = name
        .strip_prefix('x')
        .is_some_and(|rest| after_table.strip_prefix("table_") == Some(rest));
    let is_taken = name.ends_with('_') || FUNCTIONS.contains(&&*name);
    let name = match begins_with_digit || is_taken || after_table == "table" {
        true => after_table,
        false => name,
    };
    let is_r8d = file
        .extension()
        .is_some_and(|e| e.eq_ignore_ascii_case("r8d"));
    let function = if is_r8d { "read" } else { "read_table" };
    let statement = format!("{name} = {function}({})", SYNTAX.string(path));
    (name, statement)
}

/// `(session, table, condition)`: refuses a text that is not one expression on one line,
/// before a call that holds it is read. No other text could leave the parentheses of the
/// call, or run a statement in them.
fn is_one_condition(session: &Session, table: &Table, condition: &str) -> Result<(), String> {
    let script = parse(condition);
    let script = script.map_err(|e| message_text(&session.syntax_failure(&e, condition).error))?;
    if let [s] = script.statements()
        && let StatementKind::Value(v) = s.kind()
        && let ValueKind::Expression(_) = v.kind()
        // A comment stands outside the expression.
        && v.span().start == 0
        && v.span().end as usize == condition.len()
        && !condition.contains(['\n', '\r'])
    {
        return Ok(());
    }
    // A column of numbers whose name stands without backticks.
    let is_number = |c: &OwnedColumn| matches!(c, OwnedColumn::Double(_) | OwnedColumn::Integer(_));
    let mut columns = table.names().iter().zip(table.columns());
    let named = columns.find(|(name, c)| is_number(c) && is_identifier(name));
    let example = named.map_or(String::new(), |(name, _)| {
        format!(", such as `{name} > 10`")
    });
    Err(format!(
        "The filter must be one condition on the columns{example}."
    ))
}

/// `("labs", "filter(crp > 10)") -> "labs |> filter(crp > 10)"`.
fn piped(x: &str, call: &str) -> String {
    [x, call].join(" |> ")
}

/// `[site, crp]`, or `site` for one name.
pub(crate) fn names_text(names: &[&str]) -> String {
    let texts: Vec<_> = names.iter().map(|n| bare(n)).collect();
    match &texts[..] {
        [one] => one.to_string(),
        texts => format!("[{}]", texts.join(", ")),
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

    /// The statement of an arrangement is laid out as a script is, and is one alone.
    #[test]
    fn an_arrangement_has_the_statement_of_a_script() {
        let arrangement = |condition: &str, by: &[(&str, bool)]| Arrangement {
            condition: condition.to_string(),
            by: by.iter().map(|(n, d)| (n.to_string(), *d)).collect(),
        };
        let both = arrangement(" crp>10 ", &[("site", false), ("c-rp", true)]);
        for (of, text, expected) in [
            (
                arrangement("age>=18", &[]),
                "labs",
                "labs |>\n  filter(age >= 18)",
            ),
            (
                arrangement("", &[("crp", false)]),
                "labs",
                "labs |>\n  sort(crp)",
            ),
            (
                both.clone(),
                "labs|>select([site, crp])",
                "labs |>\n  select([site, crp]) |>\n  filter(crp > 10) |>\n  \
                 sort([site, `c-rp`], descending = `c-rp`)",
            ),
        ] {
            assert_eq!(statement_of(text, &of).as_deref(), Some(expected), "{text}");
        }
        assert_eq!(statement_of("labs", &arrangement(" ", &[])), None);
        for text in ["labs  # all", "a = labs", "labs\nlabs", ""] {
            assert_eq!(statement_of(text, &both), None, "{text}");
        }
    }

    #[test]
    fn a_file_gives_its_table_a_name() {
        for (path, statement) in [
            ("labs.csv", "labs = read_table(\"labs.csv\")"),
            (
                "data/Lab Results.tsv",
                "lab_results = read_table(\"data/Lab Results.tsv\")",
            ),
            ("study.r8d", "study = read(\"study.r8d\")"),
            ("2024.csv", "table_2024 = read_table(\"2024.csv\")"),
            (
                "2024-visits.csv",
                "table_2024_visits = read_table(\"2024-visits.csv\")",
            ),
            ("x2024.csv", "x2024 = read_table(\"x2024.csv\")"),
            ("filter.csv", "table_filter = read_table(\"filter.csv\")"),
            ("if.csv", "table_if = read_table(\"if.csv\")"),
            ("数据.csv", "table = read_table(\"数据.csv\")"),
            (".csv", "csv = read_table(\".csv\")"),
        ] {
            let (name, given) = reading(path);
            assert_eq!(given, statement);
            assert!(is_identifier(&name), "{name}");
            assert_eq!(format(&given).expect("a statement").trim_end(), given);
        }
    }

    /// A new table takes what it can of the arrangement of the last one.
    #[test]
    fn a_new_table_turns_off_what_it_refuses() {
        let session = crate::tables::tests::session();
        let Some(Value::Table(labs)) = session.get("labs") else {
            panic!("a table")
        };
        let by =
            |names: &[&str]| -> Vec<_> { names.iter().map(|n| (n.to_string(), true)).collect() };
        for (condition, columns, kept, message) in [
            ("crp > 5", &["crp"][..], ("crp > 5", &["crp"][..]), ""),
            (
                "crp > 5",
                &["dose", "crp"],
                ("crp > 5", &["crp"]),
                "The sort by `dose` was",
            ),
            (
                "dose > 5",
                &["crp"],
                ("", &["crp"]),
                "The filter was turned off: it does",
            ),
            (
                "dose > 5",
                &["dose"],
                ("", &[]),
                "has no column `dose`.\nThe filter was",
            ),
        ] {
            let mut arrangement = Arrangement {
                condition: condition.to_string(),
                by: by(columns),
            };
            let said = &mut Transcript::default();
            let found = session.arranged_rows_again(labs, "labs", &mut arrangement, said);
            let (rows, told) = found.expect("the rows");
            assert_eq!(arrangement.condition, kept.0);
            assert_eq!(arrangement.by, by(kept.1));
            assert!(told.contains(message), "{told}");
            assert_eq!(told.is_empty(), message.is_empty());
            let own = session.arranged_rows(labs, "labs", &arrangement, &mut Transcript::default());
            assert_eq!(own.as_ref(), Ok(&rows));
        }
    }

    /// An arrangement gives the rows, the messages, and the refusals of the prompt's own call.
    #[test]
    fn an_arrangement_gives_the_rows_of_the_prompts_calls() {
        let mut session = crate::tables::tests::session();
        let run = |s: &mut Session, text: &str| {
            let mut said = Transcript::default();
            let ran = s.run(text, &mut said);
            said.text() + &ran.map_or_else(|f| message_text(&f.error), |()| String::new())
        };
        run(&mut session, "least = 1");
        let Some(Value::Table(labs)) = session.get("labs").cloned() else {
            panic!("a table")
        };
        let rows = |session: &Session, condition: &str, by: &[(&str, bool)]| {
            let arrangement = Arrangement {
                condition: condition.to_string(),
                by: by.iter().map(|(n, d)| (n.to_string(), *d)).collect(),
            };
            let mut said = Transcript::default();
            let rows = session.arranged_rows(&labs, "labs", &arrangement, &mut said);
            rows.map(|rows| (rows, said.text()))
        };
        let settings = Settings::default();
        for (condition, by, call) in [
            ("", &[][..], "labs"),
            (" crp > @least ", &[], "labs |> filter(crp > @least)"),
            (
                "",
                &[("site", false), ("crp", true)],
                "labs |> sort([site, crp], descending = crp)",
            ),
            (
                "age > 1",
                &[("crp", true)],
                "labs |> filter(age > 1) |> sort(crp, descending = crp)",
            ),
        ] {
            let (rows, said) = rows(&session, condition, by).expect(call);
            let (made, _) = labs.take(&rows, &settings).expect("the rows");
            let mut own = Transcript::default();
            let of_prompt = session.view(call, &mut own).expect(call);
            assert_eq!((made, said), (of_prompt, own.text()), "{call}");
        }
        let mut other = session.clone();
        for condition in ["crpp > 1", "crp > least", "crp", "crp > @lest"] {
            let refused = rows(&session, condition, &[]).expect_err(condition);
            let of_prompt = run(&mut other, &format!("labs |> filter({condition})"));
            assert_eq!(refused.trim_end(), of_prompt.trim_end());
        }
        // No text leaves the parentheses of the call.
        run(&mut session, "other = labs");
        let file = std::env::temp_dir().join(format!("r8-left-{}.r8d", std::process::id()));
        let write = format!("write(\"{}\")", crate::tests::path_text(&file));
        for condition in [
            "crp > 1\ncrp > 2",
            "crp > 1 &&\n  crp > 2",
            "crp > 1  # high",
            "# high",
            "x = 1",
            "[1, 2]",
            &format!("labs |> {write}"),
            &format!("write(labs, \"{}\")", crate::tests::path_text(&file)),
        ] {
            let refused = rows(&session, condition, &[]).expect_err(condition);
            let expected = "The filter must be one condition on the columns, such as `crp > 10`.";
            assert_eq!(refused, expected, "{condition}");
        }
        for condition in [
            "crp > ",
            ":run a.r8",
            "crp > @other",
            "crp > 1, verbosity = 0",
            &format!("crp > 1) |> {write} |> filter((crp > 1"),
            &format!("crp > 1) |> {write}"),
        ] {
            assert!(rows(&session, condition, &[]).is_err(), "{condition}");
        }
        assert!(!file.exists());
        assert_eq!(session.log().entries().len(), 2);
    }
}
