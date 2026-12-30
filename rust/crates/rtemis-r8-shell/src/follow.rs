//! A text of statements followed without a run, for an editor: the names that it
//! binds, the errors that the text alone decides, and the call at a place.

use std::sync::Arc;

use rtemis_r8::ir::ParamDef;
use rtemis_r8::message::pluralize;
use rtemis_r8::name::is_identifier;
use rtemis_r8_lang::{Correction, StatementKind, StatementText, parse, statements};

use crate::Transcript;
use crate::arguments::FollowedArgument;
use crate::complete::open_word;
use crate::help::{ArgumentHelp, purpose};
use crate::known::KnownFiles;
use crate::refusal::{self as refuse, Refusal};
use crate::remove::Removed;
use crate::session::{Failure, Run, Session};
use crate::value::{TypeLabel, Value, columns_count, type_of};
use crate::workflow::WORKFLOW;

/// A call that is being written: its function and the arguments that it takes.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct CallHelp {
    /// The name of the function.
    pub function: String,
    /// What the function does, after its name: "keeps the rows where a condition is
    /// true".
    pub about: String,
    /// The arguments without the one that a pipeline gives: the name of each, and
    /// its help in one line.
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
    /// The mistakes in a statement that does not fail: code that runs, and that no reader
    /// means as it stands.
    pub warnings: Vec<Failure>,
    /// The name that the statement binds.
    pub name: Option<Box<str>>,
    /// The text of the lines of `///` above the statement, without their marks.
    pub rationale: Option<Box<str>>,
    /// Whether the statement is `const name = value`.
    pub(crate) is_constant: bool,
    /// The arguments of the block `args`, each with its value and the text of its lines of
    /// `///`.
    pub(crate) arguments: Vec<FollowedArgument>,
    /// The names of the session that the statement reads without a mark, `labs`, as far as
    /// its text tells.
    pub(crate) reads: Vec<Box<str>>,
    /// The names that the statement removes, each with its line.
    removed: Vec<Removed>,
    /// The files, as the statements name them, whose first cells gave the types of the
    /// columns, which the whole file can change.
    pub guessed: Vec<Box<str>>,
    /// The rows of the table, where the session knows them.
    pub rows: Option<usize>,
    /// Whether an unknown value is a table, one whose columns depend on types that only
    /// a run tells.
    is_table: bool,
}

impl Followed {
    /// The type of the value as a line shows it before the statement runs: the words of
    /// `type_of()`, and a table's size with `?` for what only a run tells:
    /// `table, ? rows × 5 columns`, `Array<string>`. Empty for a value that only a
    /// run gives, and for the answers of `inspect()` and `distribution()`,
    /// which are prints.
    pub fn type_line(&self) -> String {
        let (of, columns) = match &self.value {
            Value::Table(t) => (type_of(&self.value), columns_count(t)),
            Value::Unknown if self.is_table => ("table".into(), "? columns".into()),
            Value::Structure(..) | Value::Distributions(..) | Value::Chart(_) => {
                return String::new();
            }
            value => return type_of(value),
        };
        let rows = self
            .rows
            .map_or("? rows".into(), |n| pluralize(n as u64, "row", "rows"));
        format!("{of}, {rows} × {columns}")
    }

    /// The type of the value before the statement runs, in the two parts of a label, a
    /// table's size with `?` for what only a run tells: `table` and `? × 5`. `None` where
    /// [`Followed::type_line()`] is empty.
    pub fn type_label(&self) -> Option<TypeLabel> {
        let table = match &self.value {
            Value::Table(t) => Some(t),
            Value::Unknown if self.is_table => None,
            _ => {
                let type_name = self.type_line();
                let detail = String::new();
                return (!type_name.is_empty()).then_some(TypeLabel { type_name, detail });
            }
        };
        let type_name = table.map_or("table".into(), |_| type_of(&self.value));
        Some(TypeLabel::of_table(type_name, self.rows, table))
    }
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
        let mut reads = Vec::new();
        let mut arguments = Vec::new();
        let read = match s.error() {
            Some(e) => Err(Some(self.syntax_failure(e, own))),
            None => {
                self.followed(own, &mut reads, &mut arguments)
                    .map_err(|refused| match refused {
                        Refusal::NotKnown => None,
                        refused => Some(refused.failure(own)),
                    })
            }
        };
        let mut followed = read.unwrap_or_else(|failure| Followed {
            value: Value::Unknown,
            failure,
            warnings: Vec::new(),
            name: None,
            rationale: None,
            is_constant: false,
            arguments: Vec::new(),
            reads: Vec::new(),
            removed: Vec::new(),
            guessed: Vec::new(),
            rows: None,
            is_table: false,
        });
        followed.name = bound(own).map(Into::into);
        followed.rationale = s.rationale().map(|r| r.text().into());
        followed.reads = reads;
        followed.arguments = arguments;
        let line = 1 + text[..start as usize].matches('\n').count();
        for (_, of) in &mut followed.removed {
            *of = self.is_of_file.then_some(line);
        }
        self.hold(&followed);
        for f in followed.failure.iter_mut().chain(&mut followed.warnings) {
            let corrects = f.correction.as_mut().map(|c| &mut c.at);
            for at in [Some(&mut f.at), corrects].into_iter().flatten() {
                (at.start, at.end) = (start + at.start, start + at.end);
            }
        }
        followed
    }

    /// Forgets the lines of the removals before, which stand in another cell of a notebook.
    pub fn end_cell(&mut self) {
        self.removed.iter_mut().for_each(|(_, line)| *line = None);
    }

    /// Gives the name that the statement of `followed` binds its value, and takes out those
    /// that it removes, as
    /// [`Session::follow()`] did in the session that followed it.
    pub fn hold(&mut self, followed: &Followed) {
        // A refused statement leaves a constant its value.
        let is_kept = |name: &str| self.is_constant(name) && followed.failure.is_some();
        if let Some(name) = followed.name.as_ref().filter(|n| !is_kept(n)) {
            self.set_constant(name, followed.is_constant);
            self.bind(name, followed.value.clone());
            self.guess(name, &followed.guessed);
            self.count(name, followed.rows);
            self.set_rationale(name, followed.rationale.as_deref());
        }
        for FollowedArgument {
            name,
            value,
            rationale,
            ..
        } in &followed.arguments
        {
            self.bind(name, value.clone());
            self.guess(name, &[]);
            self.count(name, None);
            self.set_constant(name, true);
            let rationale = Some(&**rationale).filter(|r| !r.is_empty());
            self.set_rationale(name, rationale);
        }
        for (name, line) in &followed.removed {
            self.take_out(std::slice::from_ref(name), *line);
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
                session.count(name, Some(t.rows()));
            }
        }
        session
    }

    /// `text -> type`: the type of what the last statement of `text` gives, as
    /// [`Followed::type_line()`] words it, in a session of [`Session::without_rows()`];
    /// empty where the text does not tell it.
    pub fn type_of_text(&self, text: &str) -> String {
        let mut session = self.clone();
        let followed = statements(text)
            .iter()
            .map(|s| session.follow(s, text))
            .last();
        followed.map_or_else(String::new, |f| f.type_line())
    }

    /// Whether the value of the statement of `text` that the edit `c` changes is then known
    /// before a run, after the statements before it; `None` where the statement has an error.
    pub(crate) fn calculates(&self, text: &str, c: &Correction) -> Option<bool> {
        /// The most columns of a table that the check reads.
        const COLUMNS: usize = 5_000;
        let mut text = text.to_string();
        text.replace_range(c.at.start as usize..c.at.end as usize, &c.new);
        let mut session = match self.follows {
            true => self.clone(),
            false => self.without_rows(COLUMNS),
        };
        for s in statements(&text) {
            let followed = session.follow(&s, &text);
            if c.at.start < s.span().end {
                let is_known = !matches!(followed.value, Value::Unknown);
                return followed.failure.is_none().then_some(is_known);
            }
        }
        None
    }

    /// What the statement `text` gives, in `reads` the names that it reads, and in `arguments`
    /// those of the block `args`, also where it fails.
    fn followed(
        &self,
        text: &str,
        reads: &mut Vec<Box<str>>,
        arguments: &mut Vec<FollowedArgument>,
    ) -> Result<Followed, Refusal> {
        let script = parse(text).ok();
        let Some(s) = script.as_ref().and_then(|s| s.statements().first()) else {
            return Err(Refusal::NotKnown);
        };
        let sink = &mut Transcript::default();
        self.keeps_constant(s, text)?;
        let mut run = Run::new(text, s.span(), sink);
        let mut removed = Vec::new();
        let value = match s.kind() {
            StatementKind::Value(v) => match self.removal(v, &mut run) {
                Ok(Some(removal)) => {
                    removed.extend(removal.names.into_iter().map(|n| (n, None)));
                    Ok(Value::Unknown)
                }
                // The line of a function or a type gives no value.
                Ok(None) if self.help_title(v).is_some() => Ok(Value::Unknown),
                Ok(None) => self.any_value(v, &mut run),
                Err(refused) => Err(refused),
            },
            StatementKind::Binding { name, value, .. } => self.bound(name.name(), value, &mut run),
            StatementKind::Metadata(_) => Ok(Value::Unknown),
            StatementKind::Workflow(w) => crate::workflow::declare(w, text, self)
                .map(|d| Value::Workflow(Box::new(d.workflow))),
            StatementKind::Arguments(of) => {
                let refused;
                (*arguments, refused) = self.followed_arguments(of, &mut run);
                refused.map_or(Ok(Value::Unknown), Err)
            }
            StatementKind::Struct(of) => Err(refuse::type_without_values("struct", of.name())),
            StatementKind::Table(of) => Err(refuse::type_without_values("table", of.name())),
            StatementKind::Enum(of) => Err(refuse::type_without_values("enum", of.name())),
            StatementKind::Type(of) => Err(refuse::type_without_values("type", of.name())),
            StatementKind::Assertion(a) => self.assert(a, &mut run).map(|()| Value::Unknown),
            _ => Err(refuse::declaration("namespace", s.span())),
        };
        reads.append(&mut run.reads);
        let value = value?;
        let (rows, is_table) = (run.rows, run.is_table);
        let mut guessed = run.guessed;
        guessed.sort_unstable();
        guessed.dedup();
        Ok(Followed {
            value,
            failure: None,
            warnings: self.warnings(s, text),
            name: None,
            rationale: None,
            is_constant: crate::session::is_constant(s),
            arguments: Vec::new(),
            reads: Vec::new(),
            removed,
            guessed,
            rows,
            is_table,
        })
    }

    /// `(text, cursor) -> call`: the innermost call of a function of the shell or of a
    /// calculation in whose parentheses the byte `cursor` of `text` stands.
    pub fn call_help(&self, text: &str, cursor: usize) -> Option<CallHelp> {
        let before = text.get(..cursor)?;
        if let Some((help, active)) = open_word(before) {
            let line = |a: &ArgumentHelp| (a.name.clone(), a.line());
            return Some(CallHelp {
                function: help.function.into(),
                arguments: help.arguments.iter().map(line).collect(),
                about: help.about,
                active,
            });
        }
        let (function, is_piped, active) = self.open_call(before)?;
        let read = self.arguments_read(&function)?;
        let workflow = self.workflow(&function);
        // `|>` gives the first argument.
        let is_given =
            |i: usize, p: &ParamDef| is_piped && (p.name() == "x" || i == 0 && workflow.is_some());
        let read = read.enumerate().filter(|(i, p)| !is_given(*i, p));
        let arguments: Vec<_> = read
            .map(|(_, p)| self.argument_help(&function, p))
            .map(|a| (a.name.clone(), a.line()))
            .collect();
        Some(CallHelp {
            about: workflow.map_or(purpose(&function), |_| WORKFLOW).into(),
            active: active.and_then(|a| arguments.iter().position(|(n, _)| *n == a)),
            arguments,
            function,
        })
    }
}

/// The name that the statement `text` binds, a refused one too: `labs = $`, R's
/// `labs <- 1`, `const limit = 10`, `rule adult { age >= 18 }`, and `workflow align(reads: File) -> File { … }`.
fn bound(text: &str) -> Option<&str> {
    if let Some(rest) = text.strip_prefix("rule ") {
        let name = rest.split(|c: char| c.is_whitespace() || c == '{').next()?;
        return is_identifier(name).then_some(name);
    }
    if let Some(rest) = text.strip_prefix("workflow ") {
        let name = rest.split(['(', ' ']).find(|w| !w.is_empty())?;
        if is_identifier(name) {
            return Some(name);
        }
    }
    let text = text.strip_prefix("const ").unwrap_or(text);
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
            let rtemis_r8_lang::SourceSpan { start, end } = f.at;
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
            ("a = 1\nb == a", "session_value_unknown: b"),
        ] {
            assert_eq!(failures(text).join("; "), expected, "{text}");
        }
    }

    /// A constant keeps its value where a statement without `const` is refused, and a cell can
    /// give it a new one.
    #[test]
    fn a_constant_takes_a_value_from_const_alone() {
        let mut session = Session::following();
        let follow = |session: &mut Session, text: &str| {
            let found = statements(text);
            let of = found.iter().map(|s| session.follow(s, text).failure);
            let codes: Vec<_> = of.flatten().map(|f| f.error.code.to_string()).collect();
            codes.join("; ")
        };
        let text = "const a = 1\na = \"x\"\nb = a + 1";
        assert_eq!(follow(&mut session, text), "constant_repeated");
        assert_eq!(session.get("b").map(Value::text).as_deref(), Some("2"));
        session.end_cell();
        assert_eq!(follow(&mut session, "a = 2"), "constant_kept");
        assert_eq!(follow(&mut session, "const a = 5\nc = a"), "");
        assert_eq!(session.get("c").map(Value::text).as_deref(), Some("5"));
        assert_eq!(follow(&mut session, "remove(a)\na = 2"), "");
        assert!(!session.is_constant("a"));
    }

    /// A value that only a run gives decides no error.
    #[test]
    fn what_is_not_known_has_no_error() {
        let read = "labs = read_table(\"no such file.csv\")\nn = $\n";
        for line in [
            "labs |> filter(crp > @n)",
            "labs |> select(n)",
            "labs |> set({a: crp * @n}, unit = {a: n})",
            "labs |> join(labs, by = id) |> type_of()",
            "m = n * 2\n[1, m]",
            "write_table(labs, n)",
            "labs |> filter(no_column > 1)",
            "n |> filter(crp > 1)",
        ] {
            let text = [read, line].concat();
            assert_eq!(failures(&text), ["rule_syntax: $"], "{line}");
        }
    }

    /// The corrections of a text that is refused come from following it: no statement of
    /// the text runs.
    #[test]
    fn a_correction_runs_no_statement() {
        let folder = Folder::new("correction");
        // A Windows path in a string of r8 is written with `/`.
        let at = folder.0.to_str().expect("a path").replace('\\', "/");
        let mut session = Session::new();
        let read = format!("labs = read_table(\"{at}/labs.csv\")\nx = [1, 4]");
        let sink = &mut Transcript::default();
        session.run(&read, sink).expect("a table");
        let (names, printed) = (session.names().count(), format!("{sink:?}"));
        for effect in [
            format!("labs |> write_table(\"{at}/copy.csv\")"),
            format!("labs |> draw_bar(id) |> write(\"{at}/chart.html\")"),
            "remove(labs)".to_string(),
            "y = 1".to_string(),
        ] {
            let text = format!("{effect}\nx + 1 |> map(.x * 10)");
            let failure = session.run(&text, sink).expect_err(&text);
            let corrected = failure.correction.expect("one correction");
            assert_eq!(corrected.new, "(x + 1)", "{text}");
        }
        assert_eq!(session.names().count(), names);
        assert_eq!(format!("{sink:?}"), printed);
        assert_eq!(std::fs::read_dir(&folder.0).expect("a folder").count(), 5);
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
            ("labs |> sort(crpp)", "unknown_column: crpp -> crp"),
            (
                "labs |> set({twice: crp * 2}) |> filter(twce > 5)",
                "expression_problems: twce -> twice",
            ),
            (
                "labs |> summarize({m: mean(crp)}, by = idd)",
                "unknown_column: idd -> id",
            ),
            ("labs |> join(sites, by = nam)", "join_key_unknown: nam"),
            // The types are those of the first lines.
            ("late |> filter(n == \"x\")", ""),
            ("late |> filter(n == \"x\" && m > 1)", ""),
            (
                "late |> set({m: n + 1}) |> filter(mm > 1)",
                "expression_problems: mm",
            ),
            ("late |> set({m: n == \"x\"}) |> filter(mm)", ""),
            (
                "late |> select(each(base_type = \"integer\")) |> sort(n)",
                "",
            ),
            (
                "late |> select(each(base_type = \"string\")) |> sort(n)",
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
        assert_eq!(
            at("read_table(\"labs.csv\") |> sort(n"),
            ["`n beds`", "n_threads = "]
        );
        // The columns and the condition of a read name the columns of its file.
        for argument in ["columns = [`n b", "filter = `n b"] {
            let text = format!("read_table(\"labs.csv\", {argument}");
            assert_eq!(at(&text), ["`n beds`"], "{argument}");
        }
    }

    /// The check of a script refuses a column of the wrong kind in every chart, as a run
    /// does, where the types of the columns are known.
    #[test]
    fn a_chart_of_a_column_of_another_kind_is_an_error_where_its_type_is_known() {
        let folder = Arc::new(Folder::new("charts"));
        let read = "labs = read_table(\"labs.csv\")\nlate = read_table(\"late.csv\")\n";
        for (line, expected) in [
            ("labs |> draw_boxplot(crp, id)", ""),
            ("labs |> draw_boxplot(id, crp)", "id -> crp, id"),
            ("labs |> draw_violin(id, crp)", "id -> crp, id"),
            ("labs |> draw_bar(crp, id)", "id -> id, crp"),
            (
                "labs |> draw_bar(value = id, category = crp)",
                "id -> crp, category = id",
            ),
            (
                "labs |> draw_boxplot([id], group = crp, title = \"a\")",
                "[id] -> crp, group = id",
            ),
            (
                "labs |> draw_histogram(id, group = crp)",
                "id -> crp, group = id",
            ),
            ("labs |> draw_histogram(id)", "id"),
            ("labs |> draw_density(id)", "id"),
            ("labs |> draw_scatter(id, crp)", "id"),
            ("labs |> draw_line(crp, id)", "id -> id, crp"),
            ("labs |> draw_heatmap(id, id, id)", "id"),
            ("labs |> draw_survival(id, crp)", "id"),
            ("labs |> draw_survival(crp, id)", "id"),
            (
                "labs |> set({up: crp > 1}) |> draw_survival(up, crp)",
                "up -> crp, up",
            ),
            // The types are those of the first lines, or are unknown.
            ("late |> set({s: \"a\"}) |> draw_boxplot(s)", ""),
            ("read(\"no.r8d\") |> draw_boxplot(id, crp)", ""),
            // A run alone knows the rows.
            ("labs |> filter(crp > 9) |> draw_boxplot(crp)", ""),
        ] {
            let session = Session::following().with_files(folder.clone());
            let found = failures_in(session, &[read, line].concat()).join("; ");
            let expected = match expected {
                "" => String::new(),
                e => format!("chart_column_type: {e}"),
            };
            assert_eq!(found, expected, "{line}");
        }
    }

    /// A type of the first cells stays marked through names and steps.
    #[test]
    fn the_types_and_the_guessed_ones_are_known() {
        let folder = Arc::new(Folder::new("steps"));
        let mut session = Session::following().with_files(folder);
        let text = "labs = read_table(\"labs.csv\")\nsites = read_table(\"sites.csv\")\nlate = read_table(\"late.csv\")\n\
                    labs |> join(sites |> select(id), by = id) |> set({m: crp * 2})\n\
                    labs |> select(id)\nall = late |> sort(n)\nall |> filter(m > 1)\ntype_of(all)";
        let shown = |f: Followed| {
            let label = f.type_label().map(|l| [l.type_name, l.detail].join("|"));
            let label = label.unwrap_or_default();
            format!("{} {:?} {label}", f.type_line(), f.guessed)
        };
        let statements = statements(text);
        let found: Vec<_> = (statements.iter())
            .map(|s| shown(session.follow(s, text)))
            .collect();
        assert_eq!(
            found,
            [
                "table, ? rows × 3 columns [] table|? × 3",
                "table, ? rows × 2 columns [] table|? × 2",
                "table, ? rows × 2 columns [\"late.csv\"] table|? × 2",
                "table, ? rows × 4 columns [] table|? × 4",
                "table, ? rows × 1 column [] table|? × 1",
                "table, ? rows × 2 columns [\"late.csv\"] table|? × 2",
                " [] ",
                "type [\"late.csv\"] type|",
            ]
        );
        let labs = session.get("labs").expect("a table");
        let columns = "id: string\ncrp: double\nand 1 more column";
        assert_eq!(labs.columns_text(2).as_deref(), Some(columns));
        let all = "id: string\ncrp: double\n`n beds`: integer";
        assert_eq!(labs.columns_text(3).as_deref(), Some(all));
    }

    /// A selection of columns by their types.
    const BY_TYPE: &str =
        "labs |> summarize({N: n(), mean(each(base_type = \"double\"))}, by = site)";

    /// A selection by type of a file that the start holds whole has its columns, and one
    /// of a larger file is a table of unknown columns.
    #[test]
    fn a_selection_by_type_is_known_where_the_types_are() {
        let folder = Arc::new(Folder::new("by-type"));
        let last = |text: &str| {
            let mut session = Session::following().with_files(folder.clone());
            let found = statements(text);
            let lines = found.iter().map(|s| session.follow(s, text).type_line());
            lines.last().unwrap_or_default()
        };
        let labs = "labs = read_table(\"labs.csv\")\n";
        let late = "late = read_table(\"late.csv\")\n";
        let doubles = "select(each(base_type = \"double\"))";
        let numbers = "select(each(base_type = \"integer\"))";
        for (text, expected) in [
            (
                [labs, "labs |> ", doubles].concat(),
                "table, ? rows × 1 column",
            ),
            (
                [late, "late |> ", numbers].concat(),
                "table, ? rows × ? columns",
            ),
            (
                [late, "late |> ", numbers, " |> sort(n)"].concat(),
                "table, ? rows × ? columns",
            ),
            (
                [late, "late |> ", numbers, " |> write_table(\"b.csv\")"].concat(),
                "",
            ),
            (
                [late, "late |> ", numbers, " |> type_of()"].concat(),
                "type",
            ),
            (
                [late, "x = late |> ", numbers, "\nx |> sort(n)"].concat(),
                "",
            ),
        ] {
            assert_eq!(last(&text), expected, "{text}");
        }
    }

    /// The type of a typed line comes from the tables without their rows, and a
    /// table above the given width has none.
    #[test]
    fn a_typed_line_has_a_type() {
        let place =
            crate::tests::path_text(concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files"));
        let mut session = Session::new();
        let read = format!("labs = read_table(\"{place}/labs.csv\")\ncutoff = 10\nby = \"id\"");
        assert!(session.run(&read, &mut Transcript::default()).is_ok());
        let typed = session.without_rows(100);
        for (text, expected) in [
            ("labs |> select([id, crp])", "table, 8 rows × 2 columns"),
            ("labs", "table, 8 rows × 5 columns"),
            ("sort(labs, @by)", "table, 8 rows × 5 columns"),
            (
                "labs |> filter(crp > 1) |> sort(id)",
                "table, ? rows × 5 columns",
            ),
            (
                "labs |> join(labs, by = id, suffix_y = \"_y\")",
                "table, ? rows × 9 columns",
            ),
            (
                "a = labs |> set({m: crp * 2})\na",
                "table, 8 rows × 6 columns",
            ),
            (
                "labs = labs |> filter(crp > 1)\nlabs",
                "table, ? rows × 5 columns",
            ),
            (BY_TYPE, "table, ? rows × 3 columns"),
            ("type_of(labs)", "type"),
            ("inspect(labs)", ""),
            (
                "high = labs |> filter(crp > @cutoff)",
                "table, ? rows × 5 columns",
            ),
            ("cutoff / 4", "double"),
            ("a = 1\n[a, 2]", "Array<integer>"),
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
            ("labs |> filter(log(crp‸))", "log", "x"),
            ("labs |> filter(log(crp) > ‸)", "filter", "rule"),
            ("labs |> filter((crp + ‸))", "filter", "rule"),
            ("labs |> filter(length(‸))", "filter", "rule"),
            ("mean(‸", "mean", "x"),
            ("mean(crp, ‸", "mean", ""),
            ("mean(crp, skip_missing = ‸", "mean", "skip_missing"),
            ("quantile(crp, ‸", "quantile", "p"),
            ("coalesce(crp, 1.0, ‸", "coalesce", "values"),
            ("n(‸", "n", ""),
            ("labs |> select(each(crp, ‸", "each", "names"),
            ("labs |> select(each(starts_with = ‸", "each", "starts_with"),
            ("labs |> sort([\"a\", ‸])", "sort", "by"),
            ("labs |> sort(a, descending = ‸)", "sort", "descending"),
            ("labs |> filter(crp > 1, ‸)", "filter", ""),
            ("join(labs |> filter(a), ‸", "join", "y"),
        ] {
            let expected = Some((function.to_string(), active.to_string()));
            assert_eq!(of(text), expected, "{text}");
        }
        for text in ["‸filter(labs)", "filter(labs)‸", "a = ‸"] {
            assert_eq!(of(text), None, "{text}");
        }
    }
}
