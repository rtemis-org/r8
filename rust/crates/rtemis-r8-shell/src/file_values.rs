//! `File()` and `Directory()`, which give the value of a file and of a directory from one
//! read of its contents, and the line that shows how far a long read is.

use std::path::Path;
use std::sync::{Arc, LazyLock, PoisonError};
use std::time::{Duration, Instant};

use rtemis_r8::diagnostic::{Diagnostic, Suggestion};
use rtemis_r8::ir::build::{self, BuildError};
use rtemis_r8::ir::{CharacterType, FieldType, Literal, Param, ParamDef};
use rtemis_r8::progress::read_text;
use rtemis_r8::value::secondary_name;
use rtemis_r8_io::records::FileState;
use rtemis_r8_io::{read_directory, read_file};
use rtemis_r8_lang::SourceSpan;

use crate::call::{Arguments, parameter};
use crate::files::{expanded, nearest_file};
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

/// The time from the start of a read before which no line shows it.
const QUIET: Duration = Duration::from_millis(500);

/// The least time between two lines of a read.
const GAP: Duration = Duration::from_millis(100);

/// The line of a read. A read that ends, by Ctrl-C as well, takes its line away.
pub(crate) struct ReadLine<'r> {
    sink: &'r mut dyn Sink,
    /// The line for the bytes read and the seconds since the start.
    text: &'r dyn Fn(u64, f64) -> String,
    read: u64,
    start: Instant,
    /// The time of the last line; `None` before the first.
    shown: Option<Instant>,
}

impl<'r> ReadLine<'r> {
    /// A read that begins at the time `start`.
    pub fn new(
        sink: &'r mut dyn Sink,
        text: &'r dyn Fn(u64, f64) -> String,
        start: Instant,
    ) -> ReadLine<'r> {
        ReadLine {
            sink,
            text,
            read: 0,
            start,
            shown: None,
        }
    }

    /// Counts `bytes` more, read by the time `now`, and shows a line where one is due.
    pub fn add(&mut self, bytes: u64, now: Instant) {
        self.read += bytes;
        let time = now.duration_since(self.start);
        let is_due = match self.shown {
            None => time >= QUIET,
            Some(last) => now.duration_since(last) >= GAP,
        };
        if is_due {
            self.shown = Some(now);
            let line = (self.text)(self.read, time.as_secs_f64());
            self.sink.progress(&line);
        }
    }
}

impl Drop for ReadLine<'_> {
    fn drop(&mut self) {
        if self.shown.is_some() {
            self.sink.progress("");
        }
    }
}

/// The bytes of the file `path` and of the files beside it with the endings `beside`;
/// `None` where one of them has no size, which the read then refuses.
fn size_of(path: &Path, beside: &[Box<str>]) -> Option<u64> {
    let name = path.file_name()?.to_str()?;
    let beside = beside.iter();
    let beside = beside.map(|ending| path.with_file_name(secondary_name(name, ending)));
    let paths = std::iter::once(path.to_path_buf()).chain(beside);
    paths.map(|p| Some(p.metadata().ok()?.len())).sum()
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
        let size = (function == FILE)
            .then(|| size_of(&folder.join(path), endings))
            .flatten();
        let text = |read, seconds| read_text(written, read, size, seconds);
        let mut line = ReadLine::new(&mut *run.sink, &text, Instant::now());
        let report = &mut |bytes| line.add(bytes, Instant::now());
        if function == DIRECTORY {
            let (x, messages) = read_directory(path, folder, &mut **hashes, report)?;
            return Ok((Value::Directory(Arc::new(x)), messages));
        }
        let (x, messages) = read_file(path, folder, endings, &mut **hashes, report)?;
        Ok((Value::File(Arc::new(x)), messages))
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
    let write = match state {
        FileState::Missing {
            directory: true, ..
        } => Some(call(DIRECTORY, written)),
        FileState::NoDirectory { is_file: true, .. } => Some(call(FILE, written)),
        FileState::Missing { .. } => near(FILE),
        FileState::NoDirectory { .. } => near(DIRECTORY),
        _ => None,
    };
    if let Some(write) = write {
        error
            .suggestions
            .push(Suggestion::words(refuse::write(&write).text(SYNTAX)));
    }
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
        let text = |read, seconds| read_text("s1.bam", read, Some(100 * MIB), seconds);
        let mut line = ReadLine::new(&mut sink, &text, start);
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
            let text = |read, seconds| read_text("s1.bam", read, None, seconds);
            let mut line = ReadLine::new(&mut sink, &text, Instant::now());
            line.add(MIB, line.start + QUIET);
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

    /// A text that is followed, as at each key, reads no file: a path that names nothing
    /// has no refusal, and the value is unknown.
    #[test]
    fn a_followed_text_reads_no_file() {
        let mut session = Session::following();
        for text in [
            "x = File(\"nothing.bam\", secondary_files = \".bai\")",
            "x = Directory(\"nothing/\")",
        ] {
            let followed = session.follow(&statements(text)[0], text);
            assert!(followed.failure.is_none(), "{text}");
            assert!(matches!(session.get("x"), Some(Value::Unknown)), "{text}");
        }
    }
}
