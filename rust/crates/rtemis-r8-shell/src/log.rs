//! The log of a session: the statements that ran, each with the statements whose
//! values it read, so that a value is made again from the statements that it needs.
//!
//! The log is in memory alone, and holds texts and no table.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use rtemis_r8_lang::{Rationale, SourceSpan};
use rtemis_r8_parser::{Aside, Mode, Token, Tokens, asides};

/// A statement that ran whole.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Entry {
    text: Box<str>,
    /// The passages of prose that stood before it, each with its marks and a line's end.
    prose: Box<str>,
    /// The text of the lines of `///` directly above it.
    rationale: Box<str>,
    name: Option<Box<str>>,
    /// Whether the statement is `const name = value`.
    is_constant: bool,
    /// What an entry of the block `args` states beside its text.
    argument: Option<ArgumentEntry>,
    reads: Vec<usize>,
    files: Vec<FileUse>,
}

/// An argument of the block `args`, whose entry holds the block of this argument alone.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct ArgumentEntry {
    /// The byte of the entry's text at which the value begins.
    pub value_at: usize,
    /// Whether the value is another one than the default of the script, or the script has none.
    pub is_changed: bool,
}

impl Entry {
    /// The statement as it was written.
    pub fn text(&self) -> &str {
        &self.text
    }

    /// The passages of prose between the statement before it and this one, each with its
    /// marks on lines of their own; empty where there is none.
    pub fn prose(&self) -> &str {
        &self.prose
    }

    /// The text of the lines of `///` directly above the statement, without their marks;
    /// empty where there is none.
    pub fn rationale(&self) -> &str {
        &self.rationale
    }

    /// The statement below its lines of `///`.
    pub(crate) fn with_rationale(&self, text: &str) -> String {
        Rationale::written(&self.rationale) + text
    }

    /// The name that the statement bound; `None` where it bound none.
    pub fn name(&self) -> Option<&str> {
        self.name.as_deref()
    }

    /// Whether the statement is `const name = value`.
    pub fn is_constant(&self) -> bool {
        self.is_constant
    }

    /// Whether the entry is one argument of the block `args`, with the value that the run took
    /// as its default. Its text is a block of this argument alone.
    pub fn is_argument(&self) -> bool {
        self.argument.is_some()
    }

    /// `name = value` for an argument, whose block is `text`, that of the entry with other paths
    /// at most; `None` for another statement.
    pub(crate) fn binding(&self, text: &str) -> Option<String> {
        let value = text[self.argument?.value_at..].strip_suffix('}')?;
        Some([self.name()?, " = ", value].concat())
    }

    /// The value of an argument that is not the default of the script, as the entry writes it.
    pub(crate) fn changed_value(&self) -> Option<&str> {
        let argument = self.argument.filter(|a| a.is_changed)?;
        self.text[argument.value_at..].strip_suffix('}')
    }

    /// The positions in the log, from 0 and in order, of the statements that made what
    /// this one read: the last one before it that bound a name or wrote a file.
    pub fn reads(&self) -> &[usize] {
        &self.reads
    }

    /// Whether the statement wrote the file at `place`.
    pub(crate) fn writes(&self, place: &Path) -> bool {
        self.files.iter().any(|f| f.is_written && f.place == place)
    }

    /// The files that the statement read and wrote.
    pub(crate) fn files(&self) -> &[FileUse] {
        &self.files
    }
}

/// A file that a statement read or wrote.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct FileUse {
    /// The path that the statement gave.
    pub path: Box<str>,
    /// The directory of r8 at the time.
    pub from: PathBuf,
    /// The place of the file, whole, whatever directory r8 goes to later.
    pub place: PathBuf,
    /// The part of the statement's text that gives the path.
    pub at: SourceSpan,
    pub is_written: bool,
    /// Whether the statement can replace the file, by `overwrite = true`.
    pub is_replaced: bool,
}

/// The place of the file `path`, with its links followed where the file exists.
pub(crate) fn place_of(path: impl AsRef<Path>) -> PathBuf {
    let path = path.as_ref();
    let place = path.canonicalize().or_else(|_| std::path::absolute(path));
    place.unwrap_or_else(|_| path.to_path_buf())
}

/// The statements of a session that ran whole, in their order. A statement that failed or
/// was interrupted has changed nothing, and has no entry. A copy shares its entries.
/// Beside them stand the passages of prose after the last statement.
#[derive(Debug, Clone, Default)]
pub struct Log(Arc<Vec<Entry>>, String);

impl Log {
    /// The entries, in the order in which they ran.
    pub fn entries(&self) -> &[Entry] {
        &self.0
    }

    /// The passages of prose after the last statement, as [`Entry::prose()`] gives them.
    pub(crate) fn last_prose(&self) -> &str {
        &self.1
    }

    /// Adds the passages of prose of `gap`, the text between two statements.
    pub(crate) fn add_prose(&mut self, gap: &str) {
        for (aside, place) in asides(gap) {
            if aside == Aside::Passage {
                self.1 += &gap[place];
                self.1.push('\n');
            }
        }
    }

    /// Adds the statement `text`, which stands below the lines `rationale`, bound `name`, read
    /// the bare names `names`, and used `files`.
    pub(crate) fn add(
        &mut self,
        text: &str,
        rationale: &str,
        name: Option<&str>,
        is_constant: bool,
        names: &[Box<str>],
        files: Vec<FileUse>,
    ) {
        let marked = marked_names(text);
        let names = names.iter().map(|n| &**n);
        let names = names.chain(marked.iter().map(String::as_str));
        let mut reads: Vec<usize> = names.filter_map(|n| self.binds(n)).collect();
        for f in files.iter().filter(|f| !f.is_written) {
            reads.extend(self.0.iter().rposition(|e| e.writes(&f.place)));
        }
        reads.sort_unstable();
        reads.dedup();
        Arc::make_mut(&mut self.0).push(Entry {
            text: text.into(),
            prose: std::mem::take(&mut self.1).into(),
            rationale: rationale.into(),
            name: name.map(Into::into),
            is_constant,
            argument: None,
            reads,
            files,
        });
    }

    /// Adds an argument of the block `args`: `text` is the block of this one alone.
    pub(crate) fn add_argument(
        &mut self,
        text: &str,
        argument: ArgumentEntry,
        rationale: &str,
        name: &str,
        files: Vec<FileUse>,
    ) {
        self.add(text, rationale, Some(name), true, &[], files);
        let last = Arc::make_mut(&mut self.0).last_mut();
        last.expect("the entry").argument = Some(argument);
    }

    /// Adds the entries of `other`, the log of a session of its own that ran after this
    /// one. A read of a file that `other` did not write reads the last write of it here.
    pub(crate) fn append(&mut self, other: &Log) {
        let before = self.0.len();
        for (i, e) in other.0.iter().enumerate() {
            let mut e = e.clone();
            if !self.1.is_empty() {
                e.prose = (std::mem::take(&mut self.1) + &e.prose).into();
            }
            e.reads.iter_mut().for_each(|r| *r += before);
            for f in e.files.iter().filter(|f| !f.is_written) {
                if !other.0[..i].iter().any(|o| o.writes(&f.place)) {
                    let here = &self.0[..before];
                    e.reads
                        .extend(here.iter().rposition(|o| o.writes(&f.place)));
                }
            }
            e.reads.sort_unstable();
            Arc::make_mut(&mut self.0).push(e);
        }
        self.1 += &other.1;
    }

    /// The position of the last entry that bound `name`.
    fn binds(&self, name: &str) -> Option<usize> {
        self.0.iter().rposition(|e| e.name() == Some(name))
    }

    /// `name -> positions`: the entries that make the value of `name` again when they run in
    /// this order, the last one that bound it among them; `None` for a name that none bound.
    ///
    /// An entry reads the last binding of a name before it, and that binding is among the
    /// positions. A later one of the same name before the reader would have been the one
    /// read, so none stands between them.
    pub fn needed_by(&self, name: &str) -> Option<Vec<usize>> {
        Some(self.needed_from(self.binds(name)?, |_| true))
    }

    /// The names whose last binding needs an earlier definition of the constant `name` than its
    /// last, each with the text of that binding, in the order in which they ran. A definition
    /// of the same text that reads the same entries counts as the last one.
    pub(crate) fn outdated_by(&self, name: &str) -> Vec<(Box<str>, Box<str>)> {
        let needs = self.needs_earlier(name);
        let of = self.0.iter().enumerate().filter_map(|(i, e)| {
            let bound = e.name().filter(|n| *n != name && needs[i])?;
            (self.binds(bound) == Some(i)).then(|| (bound.into(), e.text.clone()))
        });
        of.collect()
    }

    /// The files, as the statements name them, that hold a result of an earlier definition of the
    /// constant `name`, as [`Log::outdated_by()`] finds the names.
    pub(crate) fn files_outdated_by(&self, name: &str) -> Vec<&str> {
        let needs = self.needs_earlier(name);
        let mut found = Vec::new();
        for (i, e) in self.0.iter().enumerate().filter(|(i, _)| needs[*i]) {
            let is_last = |f: &&FileUse| !self.0[i + 1..].iter().any(|e| e.writes(&f.place));
            let written = e.files.iter().filter(|f| f.is_written);
            found.extend(written.filter(is_last).map(|f| &*f.path));
        }
        found
    }

    /// Whether each entry needs an earlier definition of `name` than the last.
    fn needs_earlier(&self, name: &str) -> Vec<bool> {
        let Some(last) = self.binds(name) else {
            return vec![false; self.0.len()];
        };
        let now = &self.0[last];
        let is_earlier =
            |e: &Entry| e.name() == Some(name) && (e.text != now.text || e.reads != now.reads);
        // An entry reads those before it alone.
        let mut needs: Vec<bool> = Vec::with_capacity(self.0.len());
        for e in self.0.iter() {
            needs.push(is_earlier(e) || e.reads.iter().any(|r| needs[*r]));
        }
        needs
    }

    /// The entry at `at` and those before it whose values it needs, of which `follows` tells
    /// whether to take one, in their order.
    pub(crate) fn needed_from(&self, at: usize, follows: impl Fn(&Entry) -> bool) -> Vec<usize> {
        let mut needed = vec![false; self.0.len()];
        let mut left = vec![at];
        while let Some(at) = left.pop() {
            if !std::mem::replace(&mut needed[at], true) {
                let reads = self.0[at].reads.iter();
                left.extend(reads.filter(|r| follows(&self.0[**r])));
            }
        }
        (0..needed.len()).filter(|i| needed[*i]).collect()
    }
}

/// The names that `text`, a statement that ran, reads with a mark, `@cutoff`. A workflow
/// reads none: each `@cutoff` of its steps is a parameter of its own.
fn marked_names(text: &str) -> Vec<String> {
    let mut names = Vec::new();
    let Ok(mut tokens) = Tokens::new(text, Mode::Statements) else {
        return names;
    };
    let mut is_marked = false;
    let mut token = tokens.next().0;
    // The word begins a declaration alone, since no value can have it as its name.
    if token.is("workflow") {
        return names;
    }
    loop {
        match token {
            Token::End => return names,
            Token::Name(n) if is_marked => {
                names.push(n);
                is_marked = false;
            }
            token => is_marked = token.is("@"),
        }
        token = tokens.next().0;
    }
}

#[cfg(test)]
mod tests {
    use crate::{Session, Transcript};

    /// The session after the statements `texts`.
    fn session(texts: &[&str]) -> Session {
        let mut session = Session::new();
        for text in texts {
            let ran = session.run(text, &mut Transcript::default());
            ran.unwrap_or_else(|f| panic!("{text}: {}", f.error.headline));
        }
        session
    }

    fn reads(session: &Session) -> Vec<&[usize]> {
        session.log().entries().iter().map(|e| e.reads()).collect()
    }

    fn labs() -> String {
        let place =
            crate::tests::path_text(concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files"));
        format!("labs = read_table(\"{place}/labs.csv\")")
    }

    #[test]
    fn a_statement_that_fails_has_no_entry() {
        let mut session = session(&["a = 1"]);
        for text in ["b = c", "a = [1,", "a + 1\nc = 2 # two\nd = x\ne = 3"] {
            let ran = session.run(text, &mut Transcript::default());
            assert!(ran.is_err(), "{text}");
        }
        let texts: Vec<_> = session.log().entries().iter().map(|e| e.text()).collect();
        assert_eq!(texts, ["a = 1", "a + 1", "c = 2"]);
        let names: Vec<_> = session.log().entries().iter().map(|e| e.name()).collect();
        assert_eq!(names, [Some("a"), None, Some("c")]);
    }

    #[test]
    fn a_workflow_is_bound_by_its_statement() {
        let step = "program(\"sort\", [x], stdout = output_file(\"a\"))";
        let workflow = format!("workflow sorted(x: File) -> File {{ {step} }}");
        let session = session(&["a = 1", &workflow]);
        assert_eq!(session.log().needed_by("sorted"), Some(vec![1]));
    }

    /// A parameter that a step reads as `@limit` is no value of the session.
    #[test]
    fn a_parameter_of_a_workflow_is_no_read_of_the_name() {
        let workflow = "workflow high(file: File, limit: double) -> File {
  labs = read_table(file)
  rows = filter(labs, crp > @limit)
  write_table(rows, output_file(\"high.csv\"))
}";
        let session = session(&["limit = 10", workflow, "above = rule(crp > @limit)"]);
        assert_eq!(reads(&session), [&[][..], &[], &[0]]);
    }

    /// A read points to the statement that bound the name at that time.
    #[test]
    fn a_name_that_is_bound_again_keeps_both_statements() {
        let session = session(&[
            "cutoff = 10",
            "high = cutoff * 2",
            "cutoff = 20",
            "low = cutoff + high",
            "high = high + 1",
        ]);
        assert_eq!(reads(&session), [&[][..], &[0], &[], &[1, 2], &[1]]);
        assert_eq!(session.log().needed_by("high"), Some(vec![0, 1, 4]));
        assert_eq!(session.log().needed_by("low"), Some(vec![0, 1, 2, 3]));
        assert_eq!(session.log().needed_by("cutoff"), Some(vec![2]));
        assert_eq!(session.log().needed_by("none"), None);
    }

    /// A bare name is a column in a calculation, also where the session holds it, and a
    /// value where a call takes a table.
    #[test]
    fn a_column_is_no_read_of_the_name() {
        let session = session(&[
            "crp = 1",
            "keys = [\"id\"]",
            &labs(),
            "high = labs |> filter(crp > 10 ?? false) |> select(id)",
            "join(labs, high, by = @keys) |> filter(crp > @crp ?? false)",
            "labs",
        ]);
        let expected = [&[][..], &[], &[], &[2], &[0, 1, 2, 3], &[2]];
        assert_eq!(reads(&session), expected);
    }

    /// The read of a file that a statement before wrote needs that statement.
    #[test]
    fn a_read_of_a_written_file_needs_its_write() {
        let place = std::env::temp_dir().join(format!("r8-log-{}", std::process::id()));
        std::fs::create_dir_all(&place).expect("a directory");
        let file = |name: &str| format!("\"{}/{name}\"", crate::tests::path_text(&place));
        let session = session(&[
            &labs(),
            &format!("labs |> write_table({})", file("a.csv")),
            &format!("labs |> write({})", file("a.r8d")),
            &format!("path = {}", file("a.csv")),
            "again = read_table(path)",
        ]);
        std::fs::remove_dir_all(&place).expect("the directory");
        assert_eq!(reads(&session), [&[][..], &[0], &[0], &[], &[1, 3]]);
        assert_eq!(session.log().needed_by("again"), Some(vec![0, 1, 3, 4]));
    }
}
