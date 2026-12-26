//! A text of statements followed without a run, for an editor: the names that it
//! binds, the errors that the text alone decides, and the call at a place.

use std::sync::Arc;

use rtemis_r8::name::is_identifier;
use rtemis_r8_lang::{SourceSpan, StatementKind, StatementText, parse, statements};

use crate::Transcript;
use crate::help::{purpose, takes};
use crate::known::KnownFiles;
use crate::refusal::{self as refuse, Refusal};
use crate::session::{Failure, Run, Session};
use crate::value::Value;

/// A call that is being written: its function and the arguments that it takes.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct CallHelp {
    /// The name of the function.
    pub function: String,
    /// What the function does, after its name: "keeps the rows where a condition is
    /// true".
    pub about: &'static str,
    /// The arguments without the one that a pipeline gives: the name of each, and
    /// what it takes.
    pub arguments: Vec<(String, String)>,
    /// The place in `arguments` of the one at the cursor.
    pub active: Option<usize>,
}

/// What a statement gives, as far as its text tells ([`Session::follow()`]).
#[derive(Debug, Clone)]
#[non_exhaustive]
pub struct Followed {
    /// The value, a table without its rows; [`Value::Unknown`] where only a run gives it.
    pub value: Value,
    /// Why the statement fails.
    pub failure: Option<Failure>,
    /// The name that the statement binds.
    pub name: Option<Box<str>>,
    /// What the parts of the statement's pipeline give, but for the last one, whose value
    /// is the statement's, each with its place in the text; none in one that fails.
    pub steps: Vec<(Value, SourceSpan)>,
    /// The files, as the statements name them, whose first cells gave the types of the
    /// columns, which the whole file can change.
    pub guessed: Vec<Box<str>>,
}

impl Session {
    /// A session without values that follows a text ([`Session::follow()`]) and reads
    /// no file and no directory.
    pub fn following() -> Session {
        let mut session = Session::of_file();
        session.follows = true;
        session
    }

    /// The session with the files `files`, whose columns the statements then have. A
    /// column that such a table lacks is an error, and a type is none, since a later cell
    /// can change it.
    pub fn with_files(mut self, files: Arc<dyn KnownFiles>) -> Session {
        self.known = Some(files);
        self
    }

    /// `(statement, text) -> followed`: what `s`, a statement of `text`, gives, and its
    /// failure, as far as the text tells, with its places in `text`. The session, one of
    /// [`Session::following()`], then holds the name that the statement binds.
    ///
    /// The statement reads and writes no file. Calculations with constants are computed;
    /// the table of a file that the session does not know and what comes from it are
    /// [`Value::Unknown`], and so is the value of a statement that fails. A statement
    /// that reads one of them has no error that depends on it.
    pub fn follow(&mut self, s: &StatementText, text: &str) -> Followed {
        let start = s.span().start;
        let own = &text[start as usize..s.span().end as usize];
        let read = match s.error() {
            Some(e) => Err(Some(self.syntax_failure(e, own))),
            None => self.followed(own).map_err(|refused| match refused {
                Refusal::NotKnown => None,
                refused => Some(refused.failure(own)),
            }),
        };
        let mut followed = read.unwrap_or_else(|failure| Followed {
            value: Value::Unknown,
            failure,
            name: None,
            steps: Vec::new(),
            guessed: Vec::new(),
        });
        followed.name = bound(own).map(Into::into);
        self.hold(&followed);
        for (_, at) in &mut followed.steps {
            (at.start, at.end) = (start + at.start, start + at.end);
        }
        if let Some(f) = &mut followed.failure {
            let corrects = f.correction.as_mut().map(|c| &mut c.at);
            for at in [Some(&mut f.at), corrects].into_iter().flatten() {
                (at.start, at.end) = (start + at.start, start + at.end);
            }
        }
        followed
    }

    /// Gives the name that the statement of `followed` binds its value, as
    /// [`Session::follow()`] did in the session that followed it.
    pub fn hold(&mut self, followed: &Followed) {
        if let Some(name) = &followed.name {
            self.bind(name, followed.value.clone());
            self.guess(name, &followed.guessed);
        }
    }

    /// `width -> session`: a session that follows the text typed at the prompt: the
    /// values of this one, a table without its rows, and one of more than `width`
    /// columns unknown, since a text is followed at every key.
    pub fn without_rows(&self, width: usize) -> Session {
        let mut session = self.clone();
        session.follows = true;
        for name in self.names() {
            if let Some(Value::Table(t)) = self.get(name) {
                let is_wide = t.columns().len() > width;
                let empty = (!is_wide).then(|| Value::Table(t.slice(0..0)));
                session.bind(name, empty.unwrap_or(Value::Unknown));
            }
        }
        session
    }

    /// `text -> type`: the type of what the last statement of `text` gives, as
    /// [`Value::type_line()`] words it, in a session of [`Session::without_rows()`];
    /// empty where the text does not tell it.
    pub fn type_of_text(&self, text: &str) -> String {
        let mut session = self.clone();
        let followed = statements(text)
            .iter()
            .map(|s| session.follow(s, text))
            .last();
        followed.map_or_else(String::new, |f| f.value.type_line())
    }

    /// What the statement `text` gives.
    fn followed(&self, text: &str) -> Result<Followed, Refusal> {
        let script = parse(text).ok();
        let Some(s) = script.as_ref().and_then(|s| s.statements().first()) else {
            return Err(Refusal::NotKnown);
        };
        let sink = &mut Transcript::default();
        let mut run = Run::new(text, s.span(), sink);
        let value = match s.kind() {
            StatementKind::Value(v) => self.printed(v, &mut run),
            StatementKind::Binding { value, .. } => self.any_value(value, &mut run),
            _ => Err(refuse::namespace(s.span())),
        }?;
        let mut guessed = run.guessed;
        guessed.sort_unstable();
        guessed.dedup();
        Ok(Followed {
            value,
            failure: None,
            name: None,
            steps: run.steps,
            guessed,
        })
    }

    /// `(text, cursor) -> call`: the call of a function of the shell in whose
    /// parentheses the byte `cursor` of `text` stands.
    pub fn call_help(&self, text: &str, cursor: usize) -> Option<CallHelp> {
        let (function, is_piped, active) = self.open_call(text.get(..cursor)?)?;
        let read = self.arguments_read(&function)?;
        let read = read.filter(|p| !(is_piped && p.name() == "x"));
        let arguments: Vec<_> = read
            .map(|p| (p.name().to_string(), takes(&function, p)))
            .collect();
        Some(CallHelp {
            about: purpose(&function),
            active: active.and_then(|a| arguments.iter().position(|(n, _)| *n == a)),
            arguments,
            function,
        })
    }
}

/// The name that the statement `text` binds, a refused one too: `labs = $`, R's
/// `labs <- 1`, and `rule adult { age >= 18 }`.
fn bound(text: &str) -> Option<&str> {
    if let Some(rest) = text.strip_prefix("rule ") {
        let name = rest.split(|c: char| c.is_whitespace() || c == '{').next()?;
        return is_identifier(name).then_some(name);
    }
    let (name, rest) = text.split_at(text.find(['=', '<'])?);
    let binds = rest.starts_with("<-") || rest.starts_with('=') && !rest.starts_with("==");
    (binds && is_identifier(name.trim())).then_some(name.trim())
}

#[cfg(test)]
mod tests {
    use std::path::{Path, PathBuf};

    use super::*;
    use crate::{FileColumns, FileRead, files_beside};

    /// The code and the marked part of each failure of `text`.
    fn failures(text: &str) -> Vec<String> {
        failures_in(Session::following(), text)
    }

    fn failures_in(mut session: Session, text: &str) -> Vec<String> {
        let found = statements(text);
        let failures = found.iter().filter_map(|s| session.follow(s, text).failure);
        let shown = failures.map(|f| {
            let SourceSpan { start, end } = f.at;
            let new = f
                .correction
                .map_or(String::new(), |c| [" -> ", &c.new].concat());
            let part = &text[start as usize..end as usize];
            format!("{}: {part}{new}", f.error.code)
        });
        shown.collect()
    }

    #[test]
    fn an_unknown_name_is_an_error_where_no_line_before_binds_it() {
        for (text, expected) in [
            ("labs = read_table(\"a.csv\")\nlabs |> filter(crp > 1)", ""),
            ("labs |> nrow", "function_unknown: nrow"),
            (
                "labs |> filter(crp > 1)\nlabs = 1",
                "session_value_unknown: labs",
            ),
            (
                "cutoff = 10\ncutof",
                "session_value_unknown: cutof -> cutoff",
            ),
            (
                "cutoff = 10\nx = read(\"a.r8d\")\nx |> filter(crp > @cutof)",
                "session_value_unknown: @cutof -> @cutoff",
            ),
            (
                "x = read(\"a.r8d\")\nx |> fliter(crp > 1)",
                "function_unknown: fliter -> filter",
            ),
            ("a = True", "session_value_unknown: True -> true"),
            // A refused statement binds its name.
            ("labs = $\nlabs |> filter(crp > 1)", "rule_syntax: $"),
            ("labs <- read(\"a.r8d\")\nlabs", "binding_arrow: <- -> ="),
            ("rule adult { age >= 18 }\n@adult", "rule_bound: rule adult"),
            ("a = 1\nb == a", "session_value_unknown: b"),
        ] {
            assert_eq!(failures(text).join("; "), expected, "{text}");
        }
    }

    /// A value that only a run gives decides no error.
    #[test]
    fn what_is_not_known_has_no_error() {
        let read = "labs = read_table(\"no such file.csv\")\nn = $\n";
        for line in [
            "labs |> filter(crp > @n)",
            "labs |> select(@n)",
            "labs |> set({a: crp * @n}, unit = {a: n})",
            "labs |> join(labs, by = \"id\") |> type_of()",
            "m = @n * 2\n[1, @m]",
            "write_table(labs, @n)",
            "labs |> filter(no_column > 1)",
            "n |> filter(crp > 1)",
        ] {
            let text = [read, line].concat();
            assert_eq!(failures(&text), ["rule_syntax: $"], "{line}");
        }
    }

    /// A directory with files, which its drop removes and which a followed text knows.
    #[derive(Debug)]
    struct Folder(PathBuf);

    impl Folder {
        /// The folder of the test `name`, since tests run beside each other.
        fn new(name: &str) -> Folder {
            let name = format!("r8-{name}-{}", std::process::id());
            let at = std::env::temp_dir().join(name);
            let _ = std::fs::remove_dir_all(&at);
            std::fs::create_dir_all(at.join("more")).expect("a directory");
            // The last cell of `n` is a text, beyond the start that is read.
            let numbers = "1,2\n".repeat(20);
            for (name, text) in [
                ("labs.csv", "id,crp,n beds\na,1.5,3\n"),
                ("sites.csv", "id,name\na,A\n"),
                ("late.csv", &format!("id,n\n{numbers}1,x\n")),
                ("bad.csv", "id,id\n1,2\n"),
            ] {
                std::fs::write(at.join(name), text).expect("a file");
            }
            Folder(at)
        }
    }

    impl Drop for Folder {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }

    impl KnownFiles for Folder {
        fn folder(&self) -> &Path {
            &self.0
        }

        fn columns(&self, read: &FileRead) -> Option<FileColumns> {
            read.columns(40)
        }

        fn beside(&self, typed: &str, function: &str) -> Vec<String> {
            files_beside(&self.0, typed, function)
        }
    }

    /// A column that a file lacks is an error before a run, and a type is none.
    #[test]
    fn the_columns_of_files_decide_the_errors_of_names_alone() {
        let folder = Arc::new(Folder::new("errors"));
        let read = "labs = read_table(\"labs.csv\")\nsites = read_table(\"sites.csv\")\n\
                    late = read_table(\"late.csv\")\nbad = read_table(\"bad.csv\")\n";
        for (line, expected) in [
            ("labs |> filter(crp > 1)", ""),
            (
                "labs |> filter(crpp > 1)",
                "expression_problems: crpp -> crp",
            ),
            (
                "labs |> filter(n_beds > 1)",
                "expression_problems: n_beds -> `n beds`",
            ),
            (
                "labs |> sort(\"crpp\")",
                "unknown_column: \"crpp\" -> \"crp\"",
            ),
            (
                "labs |> set({twice: crp * 2}) |> filter(twce > 5)",
                "expression_problems: twce -> twice",
            ),
            (
                "labs |> summarize({m: mean(crp)}, by = \"idd\")",
                "unknown_column: \"idd\" -> \"id\"",
            ),
            (
                "labs |> join(sites, by = \"nam\")",
                "join_key_unknown: \"nam\"",
            ),
            // The types are those of the first lines.
            ("late |> filter(n == \"x\")", ""),
            ("late |> filter(n == \"x\" && m > 1)", ""),
            (
                "late |> set({m: n + 1}) |> filter(mm > 1)",
                "expression_problems: mm",
            ),
            ("late |> set({m: n == \"x\"}) |> filter(mm)", ""),
            (
                "late |> select(each(base_type = \"integer\")) |> sort(\"n\")",
                "",
            ),
            (
                "late |> select(each(base_type = \"character\")) |> sort(\"n\")",
                "",
            ),
            // What is not read, or is refused by a run alone, has no columns.
            ("bad |> filter(no > 1)", ""),
            ("read_table(\"no.csv\") |> filter(no > 1)", ""),
            (
                "read_table(\"more\", format = \"csv\") |> filter(no > 1)",
                "",
            ),
            ("read_table(\"//host/a.csv\") |> filter(no > 1)", ""),
        ] {
            let session = Session::following().with_files(folder.clone());
            let text = [read, line].concat();
            assert_eq!(failures_in(session, &text).join("; "), expected, "{line}");
        }
        let session = Session::following().with_files(folder);
        let at = |text: &str| -> Vec<String> {
            let found = session.completions(text, text.len());
            found.into_iter().map(|c| c.text).collect()
        };
        assert_eq!(at("read_table(\"l"), ["\"labs.csv\"", "\"late.csv\""]);
        assert_eq!(at("read_table(\"mo"), ["\"more/"]);
        assert_eq!(at("read_table(\"//host/"), [""; 0]);
        assert_eq!(at("read_table(\"labs.csv\") |> sort(\"n"), ["\"n beds\""]);
    }

    /// Each step of the statement's own pipeline has its value, and a type of the first
    /// cells stays marked through names and steps.
    #[test]
    fn the_steps_of_a_pipeline_and_the_guessed_types_are_known() {
        let folder = Arc::new(Folder::new("steps"));
        let mut session = Session::following().with_files(folder);
        let text = "labs = read_table(\"labs.csv\")\nsites = read_table(\"sites.csv\")\nlate = read_table(\"late.csv\")\n\
                    labs |> join(sites |> select(\"id\"), by = \"id\") |> set({m: crp * 2})\n\
                    labs |> select(\"id\")\nall = late |> sort(\"n\")\nall |> filter(m > 1)";
        let shown = |f: Followed| {
            let steps = f.steps.iter();
            let steps: Vec<_> = steps
                .map(|(v, at)| format!("{} {}", &text[at.start as usize..][..4], v.type_line()))
                .collect();
            let value = f.value.type_line();
            format!("{} -> {value} {:?}", steps.join("; "), f.guessed)
        };
        let statements = statements(text);
        let found: Vec<_> = (statements.iter())
            .map(|s| shown(session.follow(s, text)))
            .collect();
        assert_eq!(
            found,
            [
                " -> table, 3 columns []",
                " -> table, 2 columns []",
                " -> table, 2 columns [\"late.csv\"]",
                "labs table, 3 columns; join table, 3 columns -> table, 4 columns []",
                "labs table, 3 columns -> table, 1 column []",
                "late table, 2 columns -> table, 2 columns [\"late.csv\"]",
                " ->  []",
            ]
        );
        let labs = session.get("labs").expect("a table");
        let columns = "id: character\ncrp: double\nand 1 more column";
        assert_eq!(labs.columns_text(2).as_deref(), Some(columns));
        let all = "id: character\ncrp: double\n`n beds`: integer";
        assert_eq!(labs.columns_text(3).as_deref(), Some(all));
    }

    /// The type of a typed line comes from the tables without their rows, and a
    /// table above the given width has none.
    #[test]
    fn a_typed_line_has_a_type() {
        let place = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files");
        let mut session = Session::new();
        let read = format!("labs = read_table(\"{place}/labs.csv\")\ncutoff = 10");
        assert!(session.run(&read, &mut Transcript::default()).is_ok());
        let typed = session.without_rows(100);
        for (text, expected) in [
            ("labs |> select([\"id\", \"crp\"])", "table, 2 columns"),
            ("high = labs |> filter(crp > @cutoff)", "table, 5 columns"),
            ("@cutoff / 4", "double"),
            ("a = 1\n[@a, 2]", "list of integer"),
            ("labs |> filter(", ""),
            ("labs |> filter(no > 1)", ""),
            ("read_table(\"labs.csv\")", ""),
            ("", ""),
        ] {
            assert_eq!(typed.type_of_text(text), expected, "{text}");
        }
        assert_eq!(session.without_rows(4).type_of_text("labs"), "");
    }

    #[test]
    fn the_help_of_a_call_marks_the_argument_at_the_cursor() {
        let of = |text: &str| {
            let cursor = text.find('‸').expect("a cursor");
            let call = Session::following().call_help(&text.replace('‸', ""), cursor)?;
            let active = call.active.map(|i| call.arguments[i].0.clone());
            Some((call.function, active.unwrap_or_default()))
        };
        for (text, function, active) in [
            ("filter(‸", "filter", "x"),
            ("filter(labs, ‸)", "filter", "rule"),
            ("labs |> filter(crp > ‸)", "filter", "rule"),
            ("labs |> filter(log(crp‸))", "filter", "rule"),
            ("labs |> sort([\"a\", ‸])", "sort", "by"),
            ("labs |> sort(\"a\", descending = ‸)", "sort", "descending"),
            ("labs |> filter(crp > 1, ‸)", "filter", ""),
            ("join(labs |> filter(a), ‸", "join", "y"),
        ] {
            let expected = Some((function.to_string(), active.to_string()));
            assert_eq!(of(text), expected, "{text}");
        }
        for text in ["‸filter(labs)", "filter(labs)‸", "mean(‸", "a = ‸"] {
            assert_eq!(of(text), None, "{text}");
        }
    }
}
