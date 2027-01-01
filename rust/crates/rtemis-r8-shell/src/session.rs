//! The session: the values that names hold, and the run of a text.

use std::cell::RefCell;
use std::ops::Range;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex};

use rtemis_r8::compiled::Snapshot;
use rtemis_r8::diagnostic::{Diagnostic, Suggestion};
use rtemis_r8::ir::Logic;
use rtemis_r8::name::{is_identifier, is_one_edit};
use rtemis_r8::problem::{R8Syntax, Syntax};
use rtemis_r8::registry::Registry;
use rtemis_r8::rules::{ExprPlace, ParseFault, SessionValue, SessionValues, from_parsed};
use rtemis_r8::table::owned::Notes;
use rtemis_r8_io::{KeptHashes, SessionHashes};
use rtemis_r8_lang::{
    Correction, ParsedExpr, SourceSpan, Statement, StatementKind, SyntaxError, SyntaxErrorKind,
    ValueKind, corrected, parse,
};
use rtemis_r8_parser::{
    Form, Operator, ParseErrorKind, ParsedExprKind, is_expression_function, r8_spelling,
};

use crate::arguments::Valued;
use crate::block::Block;
use crate::calculation::{calculate, marked_names, needless_mark};
use crate::call::FUNCTIONS;
use crate::command::RERUN_ALL;
use crate::highlight::{Highlight, highlight_tokens};
use crate::items::Hidden;
use crate::known::KnownFiles;
use crate::log::{FileUse, Log};
use crate::output::{Bound, Outdated, Sink};
use crate::refusal::{self as refuse, Refusal};
use crate::remove::Removed;
use crate::script::Saved;
use crate::value::{Value, is_scalar};
use crate::workflow::{declare, is_in_workflow, is_of_program};

/// Whether `s` is `const name = value`.
pub(crate) fn is_constant(s: &Statement) -> bool {
    matches!(
        s.kind(),
        StatementKind::Binding {
            is_constant: true,
            ..
        }
    )
}

/// The syntax in which the shell words its messages.
pub(crate) const SYNTAX: &dyn Syntax = &R8Syntax;

/// The error that ends the run of a text.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct Failure {
    /// The record of the error.
    pub error: Diagnostic,
    /// The part of the text that failed.
    pub at: SourceSpan,
    /// The edit that corrects the text, where one does. The error of a statement
    /// whose form is right has none.
    pub correction: Option<Correction>,
}

/// The text that a session runs, the place of the statement that runs, and what
/// takes its output.
pub(crate) struct Run<'a> {
    pub text: &'a str,
    pub at: SourceSpan,
    pub sink: &'a mut dyn Sink,
    /// The names that the statement read without a mark, `labs`.
    pub reads: Vec<Box<str>>,
    /// The files that it read and wrote.
    pub files: Vec<FileUse>,
    /// The files whose first cells alone gave a type that it reads, in a session that
    /// follows a text.
    pub guessed: Vec<Box<str>>,
    /// The rows of the table that it has made so far, where a text that is followed
    /// tells them.
    pub rows: Option<usize>,
    /// Whether an unknown value that it has made so far is a table.
    pub is_table: bool,
    /// Where a caller asks for them, the positions of the rows that the last `filter()`
    /// or `sort()` keeps, in place of a table of these rows.
    pub positions: Option<RowsFound>,
    /// The items that a `filter()` over an array has left out, and where a calculation gave
    /// `NaN`, for the messages of the call or the calculation that reads them.
    pub notes: RefCell<Notes>,
}

/// The rows of a `filter()` or a `sort()` for a viewer, which states the rows that a call
/// refuses.
#[derive(Debug, Default)]
pub struct RowsFound {
    /// The positions of the rows kept, from 0 and in their order.
    pub rows: Vec<u32>,
    /// The number of the rows where the condition is missing.
    pub undecided: u64,
}

impl<'a> Run<'a> {
    /// The run of the statement at `at` of `text`, which has read nothing.
    pub fn new(text: &'a str, at: SourceSpan, sink: &'a mut dyn Sink) -> Run<'a> {
        Run {
            text,
            at,
            sink,
            reads: Vec::new(),
            files: Vec::new(),
            guessed: Vec::new(),
            rows: None,
            is_table: false,
            positions: None,
            notes: RefCell::default(),
        }
    }

    /// Gives the messages of the calculations so far.
    pub fn tell_notes(&mut self) {
        for d in self.notes.take().diagnostics(SYNTAX) {
            self.sink.message(&d, self.at);
        }
    }
}

/// The names of a session and the values that they hold, in the order in which
/// the names were first bound.
#[derive(Debug, Clone)]
pub struct Session {
    bindings: Vec<(Box<str>, Value)>,
    pub(crate) log: Log,
    /// The files that the session saved.
    pub(crate) saved: Saved,
    /// The files with comments that the session ran, each with its entries of the log.
    pub(crate) commented: Vec<(Range<usize>, Box<str>)>,
    /// The declarations, of r8's functions among them.
    pub(crate) declarations: Arc<Snapshot>,
    /// Whether the session follows a text without running it ([`Session::follow()`]).
    pub(crate) follows: bool,
    /// The files that a text that the session follows names, where it knows them.
    pub(crate) known: Option<Arc<dyn KnownFiles>>,
    /// The names whose value has a type that the first cells of files gave, with those
    /// files.
    guessed: Vec<(Box<str>, Vec<Box<str>>)>,
    /// The names whose statement stands below lines of `///`, each with their text.
    rationales: Vec<(Box<str>, Box<str>)>,
    /// The names that a statement with `const` gave their values.
    constants: Vec<Box<str>>,
    /// The hashes of the files that `File()` and `Directory()` read. A copy shares them.
    pub(crate) hashes: Arc<Mutex<Box<dyn KeptHashes + Send>>>,
    /// Whether the programs of its workflows may start.
    #[cfg(feature = "program")]
    pub(crate) programs: crate::programs::Programs,
    /// The names that `remove()` took out and no statement has bound since.
    pub(crate) removed: Vec<Removed>,
    /// The rows of the tables that a followed text names, where they are known.
    rows: Vec<(Box<str>, usize)>,
    /// Whether every value comes from the lines of one file, as messages then say.
    pub(crate) is_of_file: bool,
    /// The file whose statements the session runs, by its absolute path.
    pub(crate) script: Option<PathBuf>,
    /// Whether the text that runs asked for each step of its workflows again
    /// ([`Session::rerun_all()`]).
    pub(crate) is_rerun: bool,
    /// The names that the script beside the session binds, each with its first line there,
    /// from 1 ([`Session::set_script_bindings()`]).
    pub(crate) script_bindings: Vec<(Box<str>, usize)>,
    /// Whether the header of a table that the prompt prints holds a plot of each column
    /// ([`Session::plots()`]).
    plots: bool,
    /// The title of the session: that of `:title` or of the block that ran after it.
    title: Option<Box<str>>,
    /// The last block `metadata` that ran, which `:save` writes with the title.
    pub(crate) block: Option<Block>,
    /// Whether the last input was a `:reset` that the session refused.
    pub(crate) is_reset_refused: bool,
    /// The arguments that a command gives the script which runs next
    /// ([`Session::take_arguments()`]).
    pub(crate) given: Option<Vec<Valued>>,
    /// The names and the texts of the values that a page gives for the arguments
    /// ([`Session::give_arguments()`]).
    pub(crate) given_texts: Option<Vec<(String, String)>>,
    /// Whether the last block `args` held a comment that its entries of the log do not.
    pub(crate) has_argument_comments: bool,
}

impl Default for Session {
    fn default() -> Session {
        Session::new()
    }
}

impl Session {
    /// Takes the names that the script beside the session binds, each with its first line,
    /// from 1. The refusal of a name without a value then states the line to run.
    pub fn set_script_bindings(&mut self, names: Vec<(Box<str>, usize)>) {
        self.script_bindings = names;
    }

    /// Keeps the hashes of files in `store`, such as [`rtemis_r8_io::UserHashes`], from which a
    /// later session takes them, in place of the memory of this session.
    pub fn keep_hashes(&mut self, store: Box<dyn KeptHashes + Send>) {
        self.hashes = Arc::new(Mutex::new(store));
    }

    /// Starts over: a session that holds no value, with what this one has of its host.
    pub(crate) fn start_over(&mut self) {
        let earlier = std::mem::take(self);
        self.take_host(&earlier);
    }

    /// Takes the hashes of files and the consent to programs that `other` has of its host.
    pub(crate) fn take_host(&mut self, other: &Session) {
        self.hashes = other.hashes.clone();
        #[cfg(feature = "program")]
        {
            self.programs = other.programs.clone();
        }
    }

    /// Takes the file whose statements the session then runs. The file of a workflow's
    /// default is read from its folder.
    pub fn set_script(&mut self, file: &Path) {
        self.script = std::path::absolute(file).ok();
    }

    /// A session that holds no value.
    pub fn new() -> Session {
        Session {
            bindings: Vec::new(),
            log: Log::default(),
            saved: Saved::default(),
            commented: Vec::new(),
            declarations: Registry::new().snapshot(),
            follows: false,
            known: None,
            guessed: Vec::new(),
            rationales: Vec::new(),
            constants: Vec::new(),
            rows: Vec::new(),
            hashes: Arc::new(Mutex::new(Box::new(SessionHashes::default()))),
            #[cfg(feature = "program")]
            programs: Default::default(),
            removed: Vec::new(),
            is_of_file: false,
            script: None,
            is_rerun: false,
            script_bindings: Vec::new(),
            plots: false,
            title: None,
            block: None,
            is_reset_refused: false,
            given: None,
            given_texts: None,
            has_argument_comments: false,
        }
    }

    /// Whether a table prints with a plot of the distribution of each column in its
    /// header, which the command `:distributions` states.
    pub fn plots(&self) -> bool {
        self.plots
    }

    /// `argument -> message`: the command `:distributions`, which `on` and `off` set and
    /// no argument asks. Any other argument is refused and sets nothing.
    pub fn set_plots(&mut self, argument: &str) -> Result<String, String> {
        match argument {
            "on" => self.plots = true,
            "off" => self.plots = false,
            "" => {}
            other => {
                return Err(format!(
                    "`:distributions` must be followed by `on` or `off`, not `{other}`.\n  \
                     Suggestion: :distributions on"
                ));
            }
        }
        let message = match self.plots {
            true => "Tables print with a plot of each column.",
            false => "Tables print without plots.",
        };
        Ok(message.to_string())
    }

    /// The title that the command `:title` or the last block `metadata` gave the session.
    pub fn title(&self) -> Option<&str> {
        self.title.as_deref()
    }

    /// `title -> message`: the command `:title`, which an empty title asks. A control
    /// character, a line break among them, is a space of the title, since a terminal would
    /// act on it, and the block `metadata` of a script holds none.
    pub fn set_title(&mut self, title: &str) -> String {
        let words = title.split(|c: char| c.is_whitespace() || c.is_control());
        let words: Vec<_> = words.filter(|w| !w.is_empty()).collect();
        let title = words.join(" ");
        if !title.is_empty() {
            self.title = Some(title.into());
        }
        match self.title() {
            Some(title) => format!("The title of the session is `{title}`."),
            None => "The session has no title.\n  Suggestion: give it one, such as \
                     `:title Cleaning of the labs`"
                .to_string(),
        }
    }

    /// A session that holds no value and runs the text of one file. Its messages name
    /// the file where those of [`Session::new()`] name the session.
    pub fn of_file() -> Session {
        Session {
            is_of_file: true,
            ..Session::new()
        }
    }

    /// The value that `name` holds. A name in a statement and `@name` in an
    /// expression both read it here.
    pub fn get(&self, name: &str) -> Option<&Value> {
        let held = self.bindings.iter().find(|(n, _)| **n == *name);
        held.map(|(_, v)| v)
    }

    /// The names, in the order in which each was first bound.
    pub fn names(&self) -> impl Iterator<Item = &str> {
        self.bindings.iter().map(|(n, _)| &**n)
    }

    /// The names and their values, in the same order.
    pub fn bindings(&self) -> impl Iterator<Item = (&str, &Value)> {
        self.bindings.iter().map(|(n, v)| (&**n, v))
    }

    /// `name -> nothing`: removes `name` and its value, which statements then cannot read.
    /// The log keeps the statement that bound it, and holds none that removes it, as a
    /// statement `remove(labs)` is.
    pub fn remove(&mut self, name: &str) {
        self.bindings.retain(|(n, _)| **n != *name);
        self.guess(name, &[]);
        self.count(name, None);
        self.set_rationale(name, None);
        self.set_constant(name, false);
    }

    /// `(name, value) -> line`: gives `name` a value that the host holds, in place of the one
    /// that it has, and the line that states it, as a binding does. The log gets an entry
    /// for it, whose text is a comment, so that a later statement reads the value from there.
    pub fn give(&mut self, name: &str, value: Value) -> Diagnostic {
        let line = self.bound_line(name, value);
        self.guess(name, &[]);
        self.log.add(
            &["# ", name].concat(),
            "",
            Some(name),
            false,
            &[],
            Vec::new(),
        );
        line
    }

    /// Binds `name` to `value`, and gives the line that states it.
    pub(crate) fn bound_line(&mut self, name: &str, value: Value) -> Diagnostic {
        let bound = Bound {
            name,
            value: &value,
            replaces: self.get(name).is_some(),
        };
        let line = Diagnostic::message(&bound, SYNTAX);
        self.set_rationale(name, None);
        self.set_constant(name, false);
        self.bind(name, value);
        line
    }

    /// The statements that ran, each with those whose values it read.
    pub fn log(&self) -> &Log {
        &self.log
    }

    /// Runs the statements of `text` in order, and gives `sink` their values
    /// and messages. The text is read whole before its first statement runs,
    /// so a text with a syntax error runs none. A statement that fails binds no
    /// name and ends the run; the statements before it stay as they ran.
    pub fn run(&mut self, text: &str, sink: &mut dyn Sink) -> Result<(), Box<Failure>> {
        self.is_rerun = false;
        self.statements(text, sink)
    }

    /// Runs the statement of `text`, a command [`crate::Command::RerunAll`], as
    /// [`Session::run()`] does, and each step of its workflows runs again. The places that
    /// `sink` gets are those in `text`.
    pub fn rerun_all(&mut self, text: &str, sink: &mut dyn Sink) -> Result<(), Box<Failure>> {
        let blank = " ".repeat(RERUN_ALL.len());
        self.is_rerun = true;
        self.statements(&text.replacen(RERUN_ALL, &blank, 1), sink)
    }

    fn statements(&mut self, text: &str, sink: &mut dyn Sink) -> Result<(), Box<Failure>> {
        let script = parse(text).map_err(|e| Box::new(self.syntax_failure(&e, text)))?;
        // The end of the statement before, after which its passages of prose begin.
        let mut end = 0;
        for s in script.statements() {
            let at = s.span();
            sink.started(at);
            // The text is read, so the block is right. It takes the place of an earlier one
            // whole, the title included. No value depends on it, and the log holds what
            // makes the values.
            if let StatementKind::Metadata(record) = s.kind() {
                let own = &text[at.start as usize..at.end as usize];
                let is_comment = |(part, _): &(Highlight, &str)| *part == Highlight::Comment;
                let has_comments = highlight_tokens(own).iter().any(is_comment);
                let block = Block::new(record, has_comments);
                self.title = block.title().map(Into::into);
                self.block = Some(block);
                self.log.add_prose(&text[end..at.start as usize]);
                end = at.end as usize;
                sink.ended(self, at);
                continue;
            }
            if let StatementKind::Arguments(arguments) = s.kind() {
                let gap = &text[end..at.start as usize];
                self.run_arguments(arguments, text, at, gap, sink)
                    .map_err(|r| Box::new(r.failure(text)))?;
                end = at.end as usize;
                sink.ended(self, at);
                continue;
            }
            let mut run = Run::new(text, at, sink);
            let ran = self
                .keeps_constant(s, text)
                .and_then(|()| self.statement(s, &mut run));
            ran.map_err(|r| Box::new(r.failure(text)))?;
            let name = crate::changes::bound(s).map(|n| n.name());
            let written = &text[at.start as usize..at.end as usize];
            let mut files = run.files;
            for f in &mut files {
                (f.at.start, f.at.end) = (f.at.start - at.start, f.at.end - at.start);
            }
            let reads = run.reads;
            self.log.add_prose(&text[end..at.start as usize]);
            end = at.end as usize;
            let rationale = s.rationale().map(|r| r.text());
            if let Some(name) = name {
                self.set_rationale(name, rationale);
            }
            let is_constant = is_constant(s);
            let rationale = rationale.unwrap_or_default();
            self.log
                .add(written, rationale, name, is_constant, &reads, files);
            if let Some(name) = name.filter(|_| is_constant) {
                self.set_constant(name, true);
                self.tell_outdated(name, at, sink);
            }
            sink.ended(self, at);
        }
        self.log.add_prose(&text[end..]);
        Ok(())
    }

    fn statement(&mut self, s: &Statement, run: &mut Run<'_>) -> Result<(), Refusal> {
        match s.kind() {
            StatementKind::Value(v) => {
                if let Some(removal) = self.removal(v, run)? {
                    let line = || 1 + run.text[..run.at.start as usize].matches('\n').count();
                    self.take_out(&removal.names, self.is_of_file.then(line));
                    if removal.is_told {
                        run.sink
                            .message(&Diagnostic::message(&removal, SYNTAX), run.at);
                    }
                    return Ok(());
                }
                if let Some(title) = self.help_title(v) {
                    run.sink.title(&title, run.at);
                    return Ok(());
                }
                let value = self.any_value(v, run)?;
                run.sink.value(&value, run.at);
                if value.is_sensitive() {
                    let told = Hidden::of(v, self, run.text);
                    run.sink
                        .message(&Diagnostic::message(&told, SYNTAX), run.at);
                }
            }
            StatementKind::Binding { name, value, .. } => {
                let value = self.bound(name.name(), value, run)?;
                let told = self.bound_line(name.name(), value);
                run.sink.binding(&told, run.at);
            }
            StatementKind::Workflow(w) => {
                let declared = declare(w, run.text, self)?;
                self.declarations = declared.declarations;
                let value = Value::Workflow(Box::new(declared.workflow));
                let told = self.bound_line(w.name().name(), value);
                run.sink.binding(&told, run.at);
            }
            StatementKind::Arguments(_) => unreachable!("the block runs apart"),
            StatementKind::Struct(of) => {
                return Err(refuse::type_without_values("struct", of.name()));
            }
            StatementKind::Table(of) => {
                return Err(refuse::type_without_values("table", of.name()));
            }
            StatementKind::Enum(of) => {
                return Err(refuse::type_without_values("enum", of.name()));
            }
            StatementKind::Type(of) => {
                return Err(refuse::type_without_values("type", of.name()));
            }
            StatementKind::Assertion(a) => self.assert(a, run)?,
            _ => return Err(refuse::declaration("namespace", s.span())),
        }
        Ok(())
    }

    /// The value of `v`, which the name `name` takes. An array in which no item states a
    /// type is refused.
    pub(crate) fn bound(
        &self,
        name: &str,
        v: &rtemis_r8_lang::Value,
        run: &mut Run<'_>,
    ) -> Result<Value, Refusal> {
        match self.any_value(v, run)? {
            Value::Constant(Logic::Array(items)) => Err(refuse::no_type(name, &items, v.span())),
            value => Ok(value),
        }
    }

    /// The constant that `e`, an expression of the text, gives at `place`, with the
    /// values of the session in it, of which it reads no sensitive one.
    pub(crate) fn logic(&self, e: &ParsedExpr, place: ExprPlace) -> Result<Logic, Refusal> {
        self.logic_of(e, place, self)
    }

    /// The condition `e` of a `filter()`, as [`Session::logic()`] reads it, with sensitive
    /// values too: a rule would print one, and a column would hold it without its mark, and
    /// a filter only keeps rows by it.
    pub(crate) fn condition(&self, e: &ParsedExpr) -> Result<Logic, Refusal> {
        self.logic_of(e, ExprPlace::Filter, &Condition(self))
    }

    fn logic_of(
        &self,
        e: &ParsedExpr,
        place: ExprPlace,
        values: &dyn SessionValues,
    ) -> Result<Logic, Refusal> {
        let read = from_parsed(e, place, values);
        let mut names = Vec::new();
        if read.is_err() || self.follows {
            marked_names(e, &mut names);
        }
        match read {
            Err(f) if f.code == "session_value_unknown" => {
                let other = names.into_iter().find(|n| self.get(n).is_none());
                match other {
                    Some(n) => Err(refuse::unknown_value(&["@", n].concat(), f.at, true, self)),
                    None => Err(f.into()),
                }
            }
            Err(f) if f.code == "session_value_not_constant" => {
                let is_sensitive = |n: &&str| self.get(n).is_some_and(Value::is_sensitive);
                Err(match names.into_iter().find(is_sensitive) {
                    Some(n) => self.sensitive(&["@", n].concat(), f.at),
                    None => f.into(),
                })
            }
            _ if (names.iter()).any(|n| matches!(self.get(n), Some(Value::Unknown))) => {
                Err(Refusal::NotKnown)
            }
            read => Ok(read?),
        }
    }

    /// The names with their values and the text of their lines of `///`.
    pub(crate) fn into_bindings(self) -> Vec<(Box<str>, Value, Option<Box<str>>)> {
        let mut rationales = self.rationales;
        let of = |(name, value): (Box<str>, Value)| {
            let i = rationales.iter().position(|(n, _)| *n == name);
            (name, value, i.map(|i| rationales.swap_remove(i).1))
        };
        self.bindings.into_iter().map(of).collect()
    }

    /// The text of the lines of `///` above the statement that gave `name` its value, without
    /// their marks. It belongs to the name: after `b = a`, `b` has none, and a new value of
    /// `name` ends it.
    pub fn rationale(&self, name: &str) -> Option<&str> {
        let of = self.rationales.iter().find(|(n, _)| **n == *name);
        of.map(|(_, text)| &**text)
    }

    /// Gives `name`, after it takes its value, the text of its lines of `///`.
    pub(crate) fn set_rationale(&mut self, name: &str, text: Option<&str>) {
        self.rationales.retain(|(n, _)| **n != *name);
        self.rationales
            .extend(text.map(|t| (name.into(), t.into())));
    }

    /// Whether a statement with `const` gave `name` its value, so that no other statement gives
    /// it a new one. `remove()` frees the name.
    pub fn is_constant(&self, name: &str) -> bool {
        self.constants.iter().any(|n| **n == *name)
    }

    /// Marks `name`, after it takes its value, as a constant or as none.
    pub(crate) fn set_constant(&mut self, name: &str, is_constant: bool) {
        self.constants.retain(|n| **n != *name);
        self.constants.extend(is_constant.then(|| name.into()));
    }

    /// Refuses `s`, a statement of `text`, where it gives a constant of the session a value and
    /// has no `const`.
    pub(crate) fn keeps_constant(&self, s: &Statement, text: &str) -> Result<(), Refusal> {
        match crate::changes::bound(s) {
            Some(name) if !is_constant(s) && self.is_constant(name.name()) => {
                Err(refuse::constant_kept(name, s, text))
            }
            _ => Ok(()),
        }
    }

    /// The names whose values come from an earlier value of the constant `name`, which has a
    /// later one; `None` where there are none.
    pub(crate) fn outdated(&self, name: &str) -> Option<Outdated> {
        let holds = |n: &str| self.get(n).is_some();
        let names = self
            .log
            .outdated_by(name)
            .into_iter()
            .filter(|(n, _)| holds(n));
        let names: Vec<_> = names.collect();
        let is_any = !names.is_empty();
        is_any.then(|| Outdated {
            constant: name.into(),
            names,
        })
    }

    /// Gives `sink` the message on the results of an earlier value of the constant `name`, where
    /// there are any.
    pub(crate) fn tell_outdated(&self, name: &str, at: SourceSpan, sink: &mut dyn Sink) {
        if let Some(outdated) = self.outdated(name) {
            sink.message(&Diagnostic::message(&outdated, SYNTAX), at);
        }
    }

    /// Gives `name` the value `value`, in place of the one that it holds.
    pub(crate) fn bind(&mut self, name: &str, value: Value) {
        self.removed.retain(|(n, _)| **n != *name);
        match self.bindings.iter_mut().find(|(n, _)| **n == *name) {
            Some((_, held)) => *held = value,
            None => self.bindings.push((name.into(), value)),
        }
    }

    /// The files whose first cells gave a type of the value of `name`.
    fn guessed_of(&self, name: &str) -> &[Box<str>] {
        let of = self.guessed.iter().find(|(n, _)| **n == *name);
        of.map_or(&[], |(_, files)| files)
    }

    /// Gives `name` the files whose first cells gave a type of its value.
    pub(crate) fn guess(&mut self, name: &str, files: &[Box<str>]) {
        self.guessed.retain(|(n, _)| **n != *name);
        if !files.is_empty() {
            self.guessed.push((name.into(), files.to_vec()));
        }
    }

    /// Gives `name`, whose table a followed text holds without its rows, their number.
    pub(crate) fn count(&mut self, name: &str, rows: Option<usize>) {
        self.rows.retain(|(n, _)| **n != *name);
        self.rows.extend(rows.map(|r| (name.into(), r)));
    }

    /// The value of `v`, a part of the text that stands in a list or as an argument
    /// that takes a constant: an array as its list of constants.
    pub(crate) fn value(
        &self,
        v: &rtemis_r8_lang::Value,
        run: &mut Run<'_>,
    ) -> Result<Value, Refusal> {
        match self.any_value(v, run)? {
            Value::Unknown => Err(Refusal::NotKnown),
            value if value.is_sensitive() => {
                let at = v.span();
                let written = &run.text[at.start as usize..at.end as usize];
                Err(self.sensitive(written, at))
            }
            value => Ok(value.into_constant()),
        }
    }

    /// The value of `v`, a part of the text that stands alone, after `=`, or as
    /// an argument that takes a table, which can be [`Value::Unknown`].
    pub(crate) fn any_value(
        &self,
        v: &rtemis_r8_lang::Value,
        run: &mut Run<'_>,
    ) -> Result<Value, Refusal> {
        if let Some(made) = self.over_array(v, run) {
            return made;
        }
        match v.kind() {
            ValueKind::Expression(e) => self.expression(e, run),
            ValueKind::List(items) => {
                let item = |v: &rtemis_r8_lang::Value| match self.any_value(v, run)? {
                    Value::Unknown => Err(Refusal::NotKnown),
                    Value::Typed(x) if !x.is_array() => Ok(Value::Typed(x)),
                    Value::Constant(l) if is_scalar(&l) => Ok(Value::Constant(l)),
                    _ => Err(refuse::not_an_item(v.span())),
                };
                let made = items.iter().map(item).collect::<Result<Vec<_>, _>>()?;
                Value::of_items(&made)
                    .map_err(|(at, fault)| refuse::mixed_items(items[at].span(), fault))
            }
            ValueKind::Call(c) => match self.of_a_value(c) {
                Some(e) => self.expression(e, run),
                None => self.call(c, None, run),
            },
            ValueKind::Pipeline { input, calls, .. } => {
                if let Some(made) = self.piped_calculation(v, run) {
                    return made;
                }
                let mut value = (self.any_value(input, run)?, input.span());
                for c in calls {
                    if let Some(refused) = self.table_piped(v.span(), c, &value.0, run) {
                        return Err(refused);
                    }
                    value = (self.call(c, Some(value), run)?, c.span());
                }
                Ok(value.0)
            }
            ValueKind::Record(entries) => {
                let at = v.span();
                let is_bound = run.text[run.at.start as usize..at.start as usize]
                    .trim_end()
                    .ends_with('=');
                let has_calculation = entries
                    .iter()
                    .any(|e| crate::call::is_calculation(e.value()));
                let written = &run.text[at.start as usize..at.end as usize];
                let is_kept = is_bound && has_calculation && !written.contains('\n');
                Err(refuse::record_alone(at, is_kept.then_some(written)))
            }
            ValueKind::Nothing => Err(refuse::nothing_alone(v.span())),
            ValueKind::Variant { of, name } => Err(refuse::variant_alone(of, name, v.span())),
            _ => Err(refuse::declaration("namespace", v.span())),
        }
    }

    /// The value of the expression `e`, where no call reads columns: that of the name
    /// `labs`, or that of a calculation. A name with the mark `@` is refused.
    pub(crate) fn expression(&self, e: &ParsedExpr, run: &mut Run<'_>) -> Result<Value, Refusal> {
        if let Some(refused) = needless_mark(e, self, run.text) {
            return Err(refused);
        }
        if let ParsedExprKind::Path(names) = e.kind()
            && let [(name, _)] = &**names
        {
            let held = self.get(name).cloned();
            run.guessed.extend_from_slice(self.guessed_of(name));
            if let Some(Value::Table(_)) = held {
                run.rows = (self.rows.iter()).find_map(|(n, r)| (*n == *name).then_some(*r));
            }
            run.reads.push(name.clone());
            return held.ok_or_else(|| match self.help_of_function(name) {
                Some(help) => refuse::function_uncalled(&help, e.span()),
                None => refuse::unknown_name(name, e.span(), false, self),
            });
        }
        // No value that a session holds has members.
        if let ParsedExprKind::Path(names) = e.kind() {
            let names: Vec<&str> = names.iter().map(|(n, _)| &**n).collect();
            return Err(refuse::unknown_name(
                &names.join("."),
                e.span(),
                false,
                self,
            ));
        }
        calculate(e, self, run)
    }
}

impl Session {
    /// `error, text -> failure`: the failure of `text`, which the parser refuses for
    /// `e`, as [`Session::run()`] gives it.
    pub fn syntax_failure(&self, e: &SyntaxError, text: &str) -> Failure {
        let at = e.span();
        let line = text[..at.start as usize].rsplit('\n').next();
        if line.is_some_and(|l| l.trim().is_empty()) {
            match text.as_bytes().get(at.start as usize) {
                Some(b';') => return refuse::command_outside_prompt(at).failure(text),
                Some(b'?' | b':') => return refuse::prompt_command_outside(at).failure(text),
                _ => {}
            }
        }
        if let Some(refused) = self.deleted(text, at.start as usize) {
            return refused.failure(text);
        }
        if let Some(refused) = self.dotted(text, at.start as usize) {
            return refused.failure(text);
        }
        let mut error = e.record(text, SYNTAX);
        let mut correction = e.correction(text);
        if let SyntaxErrorKind::Expression(e) = e.kind() {
            match e.kind() {
                ParseErrorKind::FunctionUnknown { name } if is_of_program(name) => {
                    return refuse::program_inside(at).failure(text);
                }
                // `else { missing }`, which other texts take, is no step.
                ParseErrorKind::IfWithoutElse { .. } if is_in_workflow(text, at) => {
                    error.suggestions = vec![Suggestion::words(refuse::ELSE_OF_STEP)];
                    correction = None;
                }
                _ => {}
            }
        }
        // `set({crp: null})`: a column of `missing` alone has no type, so the
        // corrected line would be refused.
        let (before, after) = (&text[..at.start as usize], &text[at.end as usize..]);
        if &text[at.start as usize..at.end as usize] == "null"
            && before.trim_end().ends_with(':')
            && after.trim_start().starts_with([',', '}'])
        {
            error.suggestions.clear();
            correction = None;
        }
        // Most functions of the shell need an argument beside the piped one. With
        // parentheses, a name of no function would be refused.
        if let SyntaxErrorKind::PipedNameWithoutCall { name } = e.kind() {
            match crate::help::example(name) {
                Some(example) => {
                    if !example.ends_with(&[&**name, "()"].concat()) {
                        correction = None;
                    }
                    let example = format!("write it as in `{example}`");
                    error.suggestions = vec![Suggestion::words(example)];
                }
                // `x |> mean` lacks its parentheses alone.
                None if correction
                    .as_ref()
                    .is_some_and(|c| self.calculates(text, c).is_some()) => {}
                None => {
                    let of_table = self.unknown_piped(name, at, ")");
                    let refused = of_table.unwrap_or_else(|| self.unknown_after_pipe(name, at));
                    return refused.failure(text);
                }
            }
        }
        // `1 + x |> mean()` has two meanings, each with parentheses of its own.
        if let SyntaxErrorKind::Expression(e) = e.kind()
            && let ParseErrorKind::OperatorBeforePipe { piped } = e.kind()
        {
            let meant = [Some(at), *piped].into_iter().flatten().filter_map(|at| {
                let range = at.start as usize..at.end as usize;
                let new = ["(", &text[range.clone()], ")"].concat();
                // Of columns without a known type, `(a > 1 && b) |> log()` is less likely
                // meant than `a > 1 && (b |> log())`.
                let is_condition = matches!(
                    rtemis_r8_parser::parse(&text[range.clone()])
                        .as_ref()
                        .map(ParsedExpr::kind),
                    Ok(ParsedExprKind::Call {
                        op: Operator::And | Operator::Or,
                        ..
                    })
                );
                corrected(text, range, &new).filter(|c| match self.calculates(text, c) {
                    Some(is_known) => is_known || !is_condition,
                    None => false,
                })
            });
            let mut meant: Vec<_> = meant.collect();
            let mut lines: Vec<_> = meant.iter().map(|c| c.line.to_string()).collect();
            if meant.is_empty() {
                let refused = ParseFault::of(e, ExprPlace::Arrays);
                lines.extend(refused.fault.hint_text(&R8Syntax));
            }
            error.suggestions = lines.into_iter().map(Suggestion::words).collect();
            correction = meant.pop().filter(|_| meant.is_empty());
        }
        // R's `read.csv()` is one name, for which the parser has r8's own.
        if error.suggestions.is_empty()
            && let Some(refused) = self.after_point(text, at.start as usize)
        {
            return refused.failure(text);
        }
        if let SyntaxErrorKind::CallAsOperand { name } = e.kind()
            && !FUNCTIONS.contains(&&**name)
            && !(Operator::ALL.iter())
                .filter_map(|op| r8_spelling(*op, Form::Function))
                .filter(|f| is_expression_function(f))
                .any(|f| name.chars().count() > 3 && is_one_edit(name, f))
        {
            let call = &text[at.start as usize..at.end as usize];
            let column = call
                .split_once("(\"")
                .and_then(|(_, rest)| rest.strip_suffix("\")"));
            let column = column.filter(|c| is_identifier(c));
            let name_at = SourceSpan {
                start: at.start,
                end: at.start + name.len() as u32,
            };
            let refused = refuse::unknown_operand(name, name_at, column);
            let place = at.start as usize..at.end as usize;
            let bare = column.and_then(|c| corrected(text, place, c));
            return refused.corrected_by(bare).failure(text);
        }
        Failure {
            error,
            at: e.place(text),
            correction,
        }
    }
}

/// The values of a session as the condition of a filter reads them.
struct Condition<'a>(&'a Session);

impl SessionValues for Condition<'_> {
    fn value(&self, path: &[&str]) -> Option<SessionValue> {
        match path {
            [name] => self.0.get(name).map(Value::in_condition),
            _ => None,
        }
    }

    fn names(&self) -> Vec<&str> {
        self.0.names().collect()
    }
}

impl SessionValues for Session {
    fn value(&self, path: &[&str]) -> Option<SessionValue> {
        match path {
            [name] => self.get(name).map(Value::in_expression),
            _ => None,
        }
    }

    fn names(&self) -> Vec<&str> {
        Session::names(self).collect()
    }
}
