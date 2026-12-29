//! `File()` and `Directory()`, which give the value of a file and of a directory from one
//! read of its contents, and the line that shows how far a long read is.

use std::path::Path;
use std::sync::{Arc, LazyLock, PoisonError};
use std::time::Instant;

use rtemis_r8::diagnostic::{Diagnostic, Suggestion};
use rtemis_r8::ir::Logic;
use rtemis_r8::ir::build::{self, BuildError};
use rtemis_r8::ir::{CharacterType, FieldType, Literal, Param, ParamDef};
use rtemis_r8::progress::ReadLine;
use rtemis_r8_io::records::FileState;
use rtemis_r8_io::{
    CopyRefusal, CopyStep, check_file, read_directory, read_file, read_size, write_directory,
    write_file,
};
use rtemis_r8_lang::SourceSpan;
use rtemis_r8_run::tables::TableArguments;

use crate::call::{Arguments, parameter};
use crate::files::{beside, expanded, in_statement, nearest_file};
use crate::output::Sink;
use crate::refusal::{self as refuse, Refusal};
use crate::session::{Run, SYNTAX, Session};
use crate::value::Value;

pub(crate) const FILE: &str = "File";
pub(crate) const DIRECTORY: &str = "Directory";

/// Whether `function` gives the value of a file or of a directory.
pub(crate) fn makes_file(function: &str) -> bool {
    matches!(function, FILE | DIRECTORY)
}

/// The parameters of `File()`, of which `Directory()` takes the first.
static PARAMETERS: LazyLock<[ParamDef; 2]> = LazyLock::new(|| {
    let string = || FieldType::Character(CharacterType::default());
    let path = Param {
        ty: Some(string()),
        ..parameter("path", "The path.")
    };
    let strings = FieldType::Vec {
        element: Box::new(string()),
        min_length: None,
        max_length: None,
        unique: false,
    };
    let secondary_files = Param {
        ty: Some(strings),
        default: Some(Box::new(Literal::Null)),
        ..parameter("secondary_files", "The endings of the files beside it.")
    };
    [ParamDef::Full(path), ParamDef::Full(secondary_files)]
});

/// The parameters of `function`, one that [`makes_file()`] names.
pub(crate) fn parameters(function: &str) -> &'static [ParamDef] {
    match function {
        DIRECTORY => &PARAMETERS[..1],
        _ => &PARAMETERS[..],
    }
}

/// The line of a read in the terminal. A read that ends, by Ctrl-C as well, takes its line
/// away.
pub(crate) struct ShownLine<'r> {
    pub sink: &'r mut dyn Sink,
    pub line: ReadLine<'r>,
}

impl<'r> ShownLine<'r> {
    /// Counts `bytes` more, read by the time `now`, and shows a line where one is due.
    pub fn add(&mut self, bytes: u64, now: Instant) {
        if let Some(line) = self.line.add(bytes, now) {
            self.sink.progress(&line);
        }
    }

    /// Takes the line away, and goes on with `line`.
    fn renew(&mut self, line: ReadLine<'r>) {
        if std::mem::replace(&mut self.line, line).is_shown() {
            self.sink.progress("");
        }
    }
}

impl Drop for ShownLine<'_> {
    fn drop(&mut self) {
        if self.line.is_shown() {
            self.sink.progress("");
        }
    }
}

impl Session {
    /// `(function, arguments) -> (value, messages)`: the file or the directory at the path
    /// of the call, a relative one from the working directory. A file that this session has
    /// read, and whose facts on the drive are as they were, is not read again.
    pub(crate) fn file_value(
        &self,
        function: &str,
        a: &Arguments,
        run: &mut Run<'_>,
    ) -> Result<(Value, Vec<Diagnostic>), Refusal> {
        let written = a.string("path").expect("a path");
        let at = |name: &str| a.place(name).unwrap_or(a.at);
        let refused = |state: FileState| refused(&state, written, &at);
        let endings = a.strings("secondary_files");
        let endings = endings.into_iter().map(str::to_string).collect();
        let endings = match build::file(None, endings) {
            Ok(FieldType::File {
                secondary_files, ..
            }) => secondary_files,
            Ok(_) => unreachable!("the type of a file"),
            Err(why) => return Err(ending_refused(&why, at("secondary_files"))),
        };
        let read = self.read_path(function, written, &endings, Path::new(""), run);
        read.map_err(refused)
    }

    /// `(function, path, endings, folder) -> (value, messages)`: the file, with the files
    /// beside it of the endings `endings`, or the directory at the path `written`, a relative
    /// one from `folder`.
    pub(crate) fn read_path(
        &self,
        function: &str,
        written: &str,
        endings: &[Box<str>],
        folder: &Path,
        run: &mut Run<'_>,
    ) -> Result<(Value, Vec<Diagnostic>), FileState> {
        let path = &*expanded(written);
        // A read that Ctrl-C ends has kept whole files alone.
        let mut hashes = (self.hashes.lock()).unwrap_or_else(PoisonError::into_inner);
        let size = (function == FILE).then(|| read_size(path, folder, endings));
        let mut line = ShownLine {
            sink: &mut *run.sink,
            line: ReadLine::new(written, size.flatten(), Instant::now()),
        };
        let report = &mut |bytes| line.add(bytes, Instant::now());
        if function == DIRECTORY {
            let (x, messages) = read_directory(path, folder, &mut **hashes, report)?;
            return Ok((Value::Directory(Arc::new(x)), messages));
        }
        let (x, messages) = read_file(path, folder, endings, &mut **hashes, report)?;
        Ok((Value::File(Arc::new(x)), messages))
    }

    /// `(function, x, at) -> path`: the path of the file `x`, which stands at `at` as the file
    /// that `function` reads. The drive must hold the contents that `x` states. A directory is
    /// refused, with files in it that the function reads. A text that is followed reads no
    /// contents.
    pub(crate) fn path_to_read(
        &self,
        function: &str,
        x: &Value,
        at: SourceSpan,
        run: &mut Run<'_>,
    ) -> Result<Box<str>, Refusal> {
        let (path, basename) = match x {
            Value::File(x) => (x.path(), &*x.contents().basename),
            Value::Directory(x) => (x.path(), x.basename()),
            _ => unreachable!(),
        };
        let path = path.unwrap_or(basename);
        let state = match x {
            Value::File(_) if self.follows => return Ok(path.into()),
            Value::File(x) => {
                let mut hashes = (self.hashes.lock()).unwrap_or_else(PoisonError::into_inner);
                let mut line = ShownLine {
                    sink: &mut *run.sink,
                    line: ReadLine::new(basename, Some(x.contents().size), Instant::now()),
                };
                let report = &mut |bytes| line.add(bytes, Instant::now());
                match check_file(x, &mut **hashes, report) {
                    Ok(()) => return Ok(path.into()),
                    Err(state) => state,
                }
            }
            _ => FileState::Missing {
                file: path.into(),
                directory: true,
            },
        };
        let path = &*in_statement(path);
        let folder = [path, "/"].concat();
        let within = beside(Path::new(""), &folder, function);
        let files: Vec<String> = within.filter(|f| !f.ends_with('/')).take(3).collect();
        let mut error = Diagnostic::condition(&state, SYNTAX);
        if let Some(instead) =
            state.read_instead(&["R8::", function].concat(), path, &files, SYNTAX)
        {
            error.suggestions = vec![instead];
        }
        Err(Refusal::Record {
            error: Box::new(error),
            at,
        })
    }
}

impl Session {
    /// `(value, arguments) -> (path, messages)`: writes the file or the directory `x` to the
    /// path of the call, and gives that path as the call writes it, as every write does.
    pub(crate) fn write_value(
        &self,
        x: &Value,
        a: &Arguments,
        run: &mut Run<'_>,
    ) -> Result<(Value, Vec<Diagnostic>), Refusal> {
        let written = a.string("file").expect("checked");
        let (place, is_told) = (expanded(written), a.integer("verbosity") != Some(0));
        let target = Path::new(&*place);
        let mut hashes = (self.hashes.lock()).unwrap_or_else(PoisonError::into_inner);
        let (source, size) = match x {
            Value::File(x) => {
                let beside = x.secondary_files().iter().map(|(_, f)| f.size);
                let size = x.contents().size + beside.sum::<u64>();
                (&*x.contents().basename, size)
            }
            Value::Directory(x) => (x.basename(), x.files().1),
            _ => unreachable!("checked"),
        };
        let at = run.at;
        let mut line = ShownLine {
            sink: &mut *run.sink,
            line: ReadLine::new(source, Some(size), Instant::now()),
        };
        let told = &mut |step| match step {
            CopyStep::Checked(n) | CopyStep::Copied(n) => line.add(n, Instant::now()),
            CopyStep::Unshared(size, message) => {
                line.renew(ReadLine::of_copy(written, size, Instant::now()));
                if let Some(message) = message.filter(|_| is_told) {
                    line.sink.message(&message, at);
                }
            }
        };
        let made = match x {
            Value::File(x) => {
                let overwrite = a.flag("overwrite");
                write_file(x, target, written, overwrite, &mut **hashes, told)
            }
            Value::Directory(x) => write_directory(x, target, written, &mut **hashes, told),
            _ => unreachable!("checked"),
        };
        made.map_err(|why| {
            let (error, argument) = match &why {
                CopyRefusal::Source(state) => (Diagnostic::condition(state, SYNTAX), "x"),
                CopyRefusal::Target(state) => (Diagnostic::condition(state, SYNTAX), "file"),
            };
            Refusal::Record {
                error: Box::new(error),
                at: a.place(argument).unwrap_or(a.at),
            }
        })?;
        Ok((Value::Constant(Logic::String(written.into())), Vec::new()))
    }
}

/// The refusal of an item of `secondary_files`, which stands at `at`.
fn ending_refused(why: &BuildError, at: SourceSpan) -> Refusal {
    Refusal::Record {
        error: Box::new(Diagnostic::message(why, SYNTAX)),
        at,
    }
}

/// The refusal of the read of the path `written` in the state `state`, at the argument that
/// it is about. It suggests the other function for a path of its kind, and else the
/// nearest name beside a path that names nothing.
fn refused(state: &FileState, written: &str, at: &dyn Fn(&str) -> SourceSpan) -> Refusal {
    let mut error = Diagnostic::condition(state, SYNTAX);
    let call = |function, path: &str| format!("{function}({})", SYNTAX.string(path));
    let near = |function| {
        let near = nearest_file(written)?;
        let is_directory = Path::new(&*expanded(&near)).is_dir();
        (is_directory == (function == DIRECTORY)).then(|| call(function, &near))
    };
    let written_so = |text: String| Suggestion::words(refuse::write(&text).text(SYNTAX));
    let other = state.other_call(written, SYNTAX);
    error.suggestions.extend(other.or_else(|| match state {
        FileState::Missing { .. } => near(FILE).map(written_so),
        FileState::NoDirectory { .. } => near(DIRECTORY).map(written_so),
        _ => None,
    }));
    let argument = match state {
        FileState::SecondaryMissing { .. } => "secondary_files",
        _ => "path",
    };
    Refusal::Record {
        error: Box::new(error),
        at: at(argument),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::Transcript;
    use crate::script::tests::Directory as Folder;
    use rtemis_r8_lang::statements;
    use std::time::Duration;

    /// The lines that a read shows, in order.
    #[derive(Default)]
    struct Lines(Vec<String>);

    impl Sink for Lines {
        fn value(&mut self, _: &Value, _: SourceSpan) {}

        fn binding(&mut self, _: &Diagnostic, _: SourceSpan) {}

        fn message(&mut self, _: &Diagnostic, _: SourceSpan) {}

        fn progress(&mut self, line: &str) {
            self.0.push(line.to_string());
        }
    }

    const MIB: u64 = 1 << 20;

    /// The lines of a read of 100 MiB, of which 10 MiB are read at each of `times`, in
    /// milliseconds from its start.
    fn lines(times: &[u64]) -> Vec<String> {
        let mut sink = Lines::default();
        let start = Instant::now();
        let mut line = ShownLine {
            sink: &mut sink,
            line: ReadLine::new("s1.bam", Some(100 * MIB), start),
        };
        for t in times {
            line.add(10 * MIB, start + Duration::from_millis(*t));
        }
        drop(line);
        sink.0
    }

    #[test]
    fn a_long_read_shows_its_line_and_takes_it_away() {
        assert!(lines(&[]).is_empty());
        assert!(lines(&[100, 499]).is_empty());
        let shown = lines(&[499, 2_000, 2_099, 2_100]);
        let of = |done, elapsed, left| {
            format!("Reading `s1.bam`: {done}.0 MiB of 100 MiB ({elapsed} elapsed, {left} left)")
        };
        assert_eq!(
            shown,
            [
                of(20, "0:02", "0:08"),
                of(40, "0:02", "0:03"),
                String::new()
            ]
        );
    }

    /// Ctrl-C ends a read by an unwind.
    #[test]
    fn a_read_that_is_stopped_takes_its_line_away() {
        let mut sink = Lines::default();
        let stopped = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let start = Instant::now();
            let mut line = ShownLine {
                sink: &mut sink,
                line: ReadLine::new("s1.bam", None, start),
            };
            line.add(MIB, start + ReadLine::QUIET);
            std::panic::resume_unwind(Box::new(()));
        }));
        assert!(stopped.is_err());
        assert_eq!(sink.0.last().map(String::as_str), Some(""));
        assert_eq!(sink.0.len(), 2);
    }

    /// The bytes that a read of `path` with the hashes of `session` takes from the drive.
    fn bytes_read(session: &Session, path: &str) -> u64 {
        let mut hashes = session.hashes.lock().expect("the hashes");
        let mut bytes = 0;
        let read = read_file(path, Path::new(""), &[], &mut **hashes, &mut |n| bytes += n);
        read.expect("a file");
        bytes
    }

    /// The file of the test is one of the repository, whose last change is not recent.
    #[test]
    fn a_session_and_its_copies_read_a_file_once() {
        let path = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files/labs.csv");
        let path = crate::tests::path_text(path);
        let mut session = Session::new();
        let copy = session.clone();
        assert!(bytes_read(&Session::new(), &path) > 0);
        let text = format!("File({})", SYNTAX.string(&path));
        let ran = session.run(&text, &mut Transcript::default());
        ran.unwrap_or_else(|f| panic!("{}", f.error.headline));
        assert_eq!(bytes_read(&session, &path), 0);
        assert_eq!(bytes_read(&copy, &path), 0);
    }

    /// A store that a session is given keeps the hashes for the next session, and through a
    /// `:reset`.
    #[test]
    fn a_session_with_a_store_leaves_its_hashes_to_the_next() {
        let place = Folder::new("file-store");
        let kept = place.file("hashes/kept");
        let path = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files/labs.csv");
        let path = crate::tests::path_text(path);
        let of = || {
            let mut session = Session::new();
            session.keep_hashes(Box::new(rtemis_r8_io::UserHashes::new(&kept)));
            session
        };
        let mut first = of();
        assert!(bytes_read(&first, &path) > 0);
        first.reset(false).expect("an empty session");
        assert_eq!(bytes_read(&first, &path), 0);
        assert_eq!(bytes_read(&of(), &path), 0);
    }

    /// A value holds the contents of its own read, also where a later write gives the file
    /// as many bytes.
    #[test]
    fn a_changed_file_gives_a_new_value_and_leaves_the_first() {
        let place = Folder::new("file-changed");
        let path = place.file("s1.txt");
        let mut session = Session::new();
        let mut value = |name: &str, contents: &str| {
            std::fs::write(&path, contents).expect("a file");
            let text = format!("{name} = File({})", SYNTAX.string(&path));
            let ran = session.run(&text, &mut Transcript::default());
            ran.unwrap_or_else(|f| panic!("{}", f.error.headline));
            match session.get(name) {
                Some(Value::File(x)) => x.clone(),
                other => panic!("{other:?}"),
            }
        };
        let (first, second, third) = (
            value("first", "ACGT"),
            value("second", "TGCA"),
            value("third", "ACGT"),
        );
        assert_ne!(first, second);
        assert_eq!(first, third);
        match session.get("first") {
            Some(Value::File(x)) => assert_eq!(*x, first),
            other => panic!("{other:?}"),
        }
    }

    /// A reader takes the value of a file, by its name, from a pipeline, and from the call that
    /// gives it, and refuses contents that changed, a file that is gone, and a directory.
    #[test]
    fn a_reader_takes_the_value_of_a_file() {
        let place = Folder::new("file-read");
        let (path, kept) = (place.file("run/s1.csv"), place.file("run/s1.r8d"));
        std::fs::create_dir_all(place.file("run/empty")).expect("a directory");
        let write = |text: &str| std::fs::write(&path, text).expect("a file");
        write("id,crp\na,1\nb,2\n");
        let mut session = Session::new();
        let mut run = |text: &str| session.run(text, &mut Transcript::default());
        let [file, of_r8d, directory, empty] =
            [&path, &kept, &place.file("run"), &place.file("run/empty")].map(|p| SYNTAX.string(p));
        for text in [
            format!("x = File({file})"),
            "labs = read_table(x)".into(),
            "read_table(x, columns = id)".into(),
            "x |> read_table()".into(),
            format!("read_table(File({file}))"),
            format!("write(labs, {of_r8d})"),
            format!("y = File({of_r8d})"),
            "read(y)".into(),
            format!("runs = Directory({directory})"),
            format!("empty = Directory({empty})"),
        ] {
            run(&text).unwrap_or_else(|e| panic!("{text}: {}", e.error.headline));
        }
        let mut refused = |text: &str, code: &str, hint: &str| {
            let error = run(text).expect_err(text).error;
            assert_eq!(error.code, code, "{text}");
            let hints: Vec<_> = error.suggestions.iter().map(|s| s.text(SYNTAX)).collect();
            assert_eq!(hints, [hint], "{text}");
        };
        refused(
            "read_table(runs)",
            "file_missing",
            &format!("give one of its files: write `read_table({file})`"),
        );
        refused(
            "runs |> read()",
            "file_missing",
            &format!("give one of its files: write `read({of_r8d})`"),
        );
        refused(
            "read_table(empty)",
            "file_missing",
            "give one file in place of the directory",
        );
        refused(
            "write_table(labs, x)",
            "argument_form",
            "write it as in `\"labs.csv\"`",
        );
        write("id,crp\na,1\nb,2\nc,3\n");
        refused(
            "read_table(x)",
            "file_changed",
            &format!("write `read_table({file})` to read the contents that it has"),
        );
        std::fs::remove_file(&path).expect("a file");
        refused(
            "read_table(x)",
            "file_missing",
            "put the file back, or make it again by the call that gave it",
        );
    }

    /// A text that is followed, as at each key, reads no file: a path that names nothing
    /// has no refusal, and the value is unknown.
    #[test]
    fn a_followed_text_reads_no_file() {
        let mut session = Session::following();
        for text in [
            "x = File(\"nothing.bam\", secondary_files = \".bai\")",
            "x = Directory(\"nothing/\")",
            "x = read_table(File(\"nothing.csv\"))",
            "x = File(\"nothing.r8d\") |> read()",
        ] {
            let followed = session.follow(&statements(text)[0], text);
            assert!(followed.failure.is_none(), "{text}");
            assert!(matches!(session.get("x"), Some(Value::Unknown)), "{text}");
        }
    }
}
