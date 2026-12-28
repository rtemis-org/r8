//! A file and a directory as Python's objects: [`File`] and [`Directory`], each of which
//! holds what one read of the contents gave, and [`FileContents`], what they state of a
//! file beside or inside them.

use std::any::Any;
use std::cell::RefCell;
use std::hash::{Hash, Hasher};
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::path::Path;
use std::sync::{Arc, LazyLock, Mutex, MutexGuard, PoisonError};
use std::time::Instant;

use pyo3::exceptions::{PyTypeError, PyValueError};
use pyo3::prelude::*;
use pyo3::sync::PyOnceLock;
use pyo3::types::{PyDict, PyMappingProxy, PyString};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::python_text::{contents_text, directory_text, file_text};
use rtemis_r8::ir::{FieldType, build};
use rtemis_r8::kept_hashes::FileFacts;
use rtemis_r8::problem::PythonSyntax;
use rtemis_r8::progress::{ReadLine, clear, redraw, set_hook};
use rtemis_r8::value::{Cell, DirectoryEntry, FileContents as Contents, OwnedDirectory, OwnedFile};
use rtemis_r8_io::records::FileState;
use rtemis_r8_io::{
    KeptContents, KeptHashes, UserHashes, no_path, read_directory, read_file, read_size,
};

use crate::files::{path_of, refused, report};
use crate::verbs::verbosity_of;
use crate::{argument_problem, exception};

/// The hashes of files that the user's computer keeps between sessions.
static HASHES: LazyLock<Mutex<UserHashes>> = LazyLock::new(|| Mutex::new(UserHashes::of_user()));

/// [`HASHES`], locked for one lookup or one entry at a time: a handler of a signal runs in the
/// thread of a read that has not ended, and can read a file itself.
#[derive(Debug)]
struct SharedHashes;

impl SharedHashes {
    fn store() -> MutexGuard<'static, UserHashes> {
        HASHES.lock().unwrap_or_else(PoisonError::into_inner)
    }
}

impl KeptHashes for SharedHashes {
    fn find(&mut self, path: &str, facts: &FileFacts) -> Option<KeptContents> {
        SharedHashes::store().find(path, facts)
    }

    fn keep(&mut self, path: &str, facts: &FileFacts, contents: &KeptContents) {
        SharedHashes::store().keep(path, facts, contents);
    }
}

thread_local! {
    /// The exception by which a signal ended a read, such as `KeyboardInterrupt`.
    static INTERRUPTED: RefCell<Option<PyErr>> = const { RefCell::new(None) };
}

/// What the unwinding of a read that a signal ends carries.
struct Interrupted;

/// The hook of a read: runs the handlers of the signals that have arrived, and ends the read
/// by unwinding where one of them raises.
fn check_signals() {
    if let Err(e) = Python::attach(|py| py.check_signals()) {
        INTERRUPTED.set(Some(e));
        // No message of a panic is written.
        resume_unwind(Box::new(Interrupted));
    }
}

/// The line of a long read in a terminal, taken away at its end.
struct ShownLine<'p> {
    line: ReadLine<'p>,
    is_terminal: bool,
    /// The characters of the line shown.
    width: usize,
}

impl ShownLine<'_> {
    fn add(&mut self, bytes: u64) {
        if let Some(line) = self.line.add(bytes, Instant::now())
            && self.is_terminal
        {
            let width = line.chars().count();
            write_error(&redraw(&line, width, self.width));
            self.width = width;
        }
    }
}

impl Drop for ShownLine<'_> {
    fn drop(&mut self) {
        if self.is_terminal && self.line.is_shown() {
            write_error(&clear(self.width));
        }
    }
}

/// Writes `text` to `sys.stderr`. A stream that fails loses the line alone.
fn write_error(text: &str) {
    Python::attach(|py| {
        let written = py.import("sys").and_then(|sys| {
            let stream = sys.getattr("stderr")?;
            stream.call_method1("write", (text,))?;
            stream.call_method0("flush")
        });
        drop(written);
    });
}

fn is_terminal(py: Python<'_>) -> bool {
    let stream = py.import("sys").and_then(|sys| sys.getattr("stderr"));
    let answer = stream.and_then(|s| s.call_method0("isatty")?.is_truthy());
    answer.unwrap_or(false)
}

/// What one read gives: the value, and its messages.
type Made<T> = Result<(T, Vec<Diagnostic>), FileState>;

/// `(path, label, size, verbosity, read) -> value`: what `read` gives, with its messages reported. The
/// interpreter runs its other threads meanwhile, and a signal ends the read. `label` is the
/// path as the call gives it. At `verbosity` 0 no message is reported and no line is shown.
fn read_value<T: Send>(
    py: Python<'_>,
    place: &Path,
    label: &str,
    size: Option<u64>,
    verbosity: u32,
    read: impl FnOnce(&mut dyn KeptHashes, &mut dyn FnMut(u64)) -> Made<T> + Send,
) -> PyResult<T> {
    let is_terminal = verbosity > 0 && is_terminal(py);
    let made: Result<Made<T>, Box<dyn Any + Send>> = py.detach(|| {
        let earlier = set_hook(Some(check_signals));
        let made = catch_unwind(AssertUnwindSafe(|| {
            let mut line = ShownLine {
                line: ReadLine::new(label, size, Instant::now()),
                is_terminal,
                width: 0,
            };
            read(&mut SharedHashes, &mut |bytes| line.add(bytes))
        }));
        set_hook(earlier);
        made
    });
    let made = match made {
        Ok(made) => made,
        Err(panic) => match INTERRUPTED.take() {
            Some(e) if panic.is::<Interrupted>() => return Err(e),
            _ => resume_unwind(panic),
        },
    };
    let (value, messages) = made.map_err(|state| {
        let mut d = Diagnostic::condition(&state, &PythonSyntax);
        d.suggestions.extend(state.other_call(label, &PythonSyntax));
        refused(py, &d, place)
    })?;
    if verbosity > 0 {
        for d in &messages {
            report(py, d)?;
        }
    }
    Ok(value)
}

/// `argument -> endings`: one ending or several, as the type of a file holds them.
fn endings_of(x: Option<&Bound<'_, PyAny>>) -> PyResult<Box<[Box<str>]>> {
    const NAME: &str = "secondary_files";
    let Some(x) = x.filter(|x| !x.is_none()) else {
        return Ok(Box::default());
    };
    let py = x.py();
    let endings: Vec<String> = match x.cast::<PyString>() {
        Ok(one) => vec![one.extract()?],
        Err(_) => match argument_problem("strings", NAME, x)? {
            None => x
                .try_iter()?
                .map(|x| x?.extract())
                .collect::<PyResult<_>>()?,
            Some((code, text)) => return Err(exception::<PyTypeError>(py, &code, text)),
        },
    };
    match build::file(None, endings) {
        Ok(FieldType::File {
            secondary_files, ..
        }) => Ok(secondary_files),
        Ok(_) => unreachable!(),
        Err(why) => {
            let d = Diagnostic::message(&why, &PythonSyntax);
            Err(exception::<PyValueError>(
                py,
                &d.code,
                d.render(&PythonSyntax),
            ))
        }
    }
}

/// The text of the path `place`, which the core reads.
fn text_of(place: &Path) -> String {
    place.to_string_lossy().into_owned()
}

/// The path of a value for `os.fspath()`, or the refusal of a value without one.
fn system_path(py: Python<'_>, path: Option<&str>, basename: &str) -> PyResult<String> {
    path.map(str::to_string).ok_or_else(|| {
        let d = Diagnostic::condition(&no_path(basename), &PythonSyntax);
        refused(py, &d, Path::new(basename))
    })
}

/// The members that an object makes once: a read-only dictionary.
type Members = PyOnceLock<Py<PyMappingProxy>>;

/// `members -> dictionary`: the read-only dictionary of `each`, held in `held`.
fn members<'x, 'py>(
    py: Python<'py>,
    held: &Members,
    each: impl Iterator<Item = (&'x str, Option<Contents>)>,
) -> PyResult<Bound<'py, PyMappingProxy>> {
    let made = held.get_or_try_init(py, || {
        let d = PyDict::new(py);
        for (key, x) in each {
            d.set_item(key, x.map(FileContents))?;
        }
        PyResult::Ok(PyMappingProxy::new(py, d.as_mapping()).unbind())
    });
    Ok(made?.bind(py).clone())
}

/// What an `r8.File` states of a secondary file, and an `r8.Directory` of a file in it: its
/// name, the hash of its contents, and its size.
#[pyclass(frozen, eq, hash, module = "rtemis.r8")]
#[derive(PartialEq, Eq, Hash)]
pub struct FileContents(Contents);

#[pymethods]
impl FileContents {
    /// The name without its folder.
    #[getter]
    fn basename(&self) -> &str {
        &self.0.basename
    }

    /// The SHA-256 of the contents, `"sha256:<hex>"`.
    #[getter]
    fn digest(&self) -> String {
        self.0.digest.to_string()
    }

    /// The size in bytes.
    #[getter]
    fn size(&self) -> u64 {
        self.0.size
    }

    fn __repr__(&self) -> String {
        contents_text(&self.0)
    }
}

/// A file, known by its contents, which are read once, when the object is made.
///
/// `r8.File("s1.bam")` reads the file at that path, a relative one from the working
/// directory, and `~` at its start is the home directory. `secondary_files` names the files
/// beside it that belong to it, by the endings of their names::
///
///     reads = r8.File("s1.bam", secondary_files=[".bai"])   # s1.bam and s1.bam.bai
///     genome = r8.File("genome.fa", secondary_files=[".fai", "^.dict"])   # genome.dict
///
/// Two objects are equal where the contents are, and those of the secondary files; no name
/// or path counts. A later change of the file changes no object, and `r8.File()` gives a new
/// one. r8 keeps the hash of each file that it reads, and reads the file again only
/// where it has changed, also in a later session. A name that states another format than the
/// contents gives a message, and a long read shows its progress in a terminal;
/// `verbosity=0` silences both.
///
/// The object is a path to Python: `open(reads)` and `pathlib.Path(reads)` take it. A
/// field of the type `r8.type_file()` holds one.
#[pyclass(frozen, eq, hash, module = "rtemis.r8")]
pub struct File {
    pub value: Arc<OwnedFile>,
    secondary_files: Members,
}

impl PartialEq for File {
    fn eq(&self, other: &File) -> bool {
        self.value == other.value
    }
}

impl Hash for File {
    fn hash<H: Hasher>(&self, h: &mut H) {
        self.value.hash(h);
    }
}

impl File {
    /// The object of the value `value`.
    pub fn of(value: Arc<OwnedFile>) -> File {
        File {
            value,
            secondary_files: PyOnceLock::new(),
        }
    }
}

#[pymethods]
impl File {
    #[new]
    #[pyo3(signature = (path, *, secondary_files = None, verbosity = None))]
    fn new(
        path: &Bound<'_, PyAny>,
        secondary_files: Option<&Bound<'_, PyAny>>,
        verbosity: Option<&Bound<'_, PyAny>>,
    ) -> PyResult<File> {
        let py = path.py();
        let (place, label) = path_of("path", path, false)?;
        let (endings, written) = (endings_of(secondary_files)?, text_of(&place));
        let here = Path::new("");
        let size = read_size(&written, here, &endings);
        let verbosity = verbosity_of(verbosity)?;
        let value = read_value(py, &place, &label, size, verbosity, |hashes, report| {
            read_file(&written, here, &endings, hashes, report)
        })?;
        Ok(File::of(Arc::new(value)))
    }

    /// The name without its folder.
    #[getter]
    fn basename(&self) -> &str {
        &self.value.contents().basename
    }

    /// The absolute path, or `None` for a value that a JSON document gave without one.
    #[getter]
    fn path(&self) -> Option<&str> {
        self.value.path()
    }

    /// The SHA-256 of the contents, `"sha256:<hex>"`.
    #[getter]
    fn digest(&self) -> String {
        self.value.contents().digest.to_string()
    }

    /// The size in bytes.
    #[getter]
    fn size(&self) -> u64 {
        self.value.contents().size
    }

    /// The format that the first bytes state, such as `"bam"`, or `None` where they state
    /// none, as those of a text file.
    #[getter]
    fn format(&self) -> Option<&'static str> {
        self.value.format().map(|f| f.name())
    }

    /// The files beside it, a dictionary from the ending of each to its `r8.FileContents`.
    #[getter]
    fn secondary_files<'py>(&self, py: Python<'py>) -> PyResult<Bound<'py, PyMappingProxy>> {
        let each = self.value.secondary_files().iter();
        let each = each.map(|(ending, x)| (&**ending, Some(x.clone())));
        members(py, &self.secondary_files, each)
    }

    fn __fspath__(&self, py: Python<'_>) -> PyResult<String> {
        system_path(py, self.path(), self.basename())
    }

    fn __repr__(&self) -> String {
        file_text(&self.value)
    }

    /// The object itself, which never changes.
    fn __copy__(slf: Py<Self>) -> Py<Self> {
        slf
    }

    /// The object itself, which never changes.
    fn __deepcopy__(slf: Py<Self>, memo: &Bound<'_, PyAny>) -> Py<Self> {
        let _ = memo;
        slf
    }
}

/// A directory, known by the files in it, at any depth, whose contents are read once, when
/// the object is made.
///
/// `r8.Directory("quant/s1")` reads the directory at that path, a relative one from the
/// working directory, and `~` at its start is the home directory. A link is read as what it
/// points to, and the files that a system adds by itself, such as `.DS_Store`, are left out.
///
/// Two objects are equal where they hold the same relative paths and the same contents; the
/// name and the path of the directory do not count. A later change in the directory changes
/// no object, and `r8.Directory()` gives a new one. A long read shows its progress in a
/// terminal, and `verbosity=0` silences it with the messages.
///
/// The object is a path to Python: `os.listdir(run)` and `pathlib.Path(run)` take it. A
/// field of the type `r8.type_directory()` holds one.
#[pyclass(frozen, eq, hash, module = "rtemis.r8")]
pub struct Directory {
    pub value: Arc<OwnedDirectory>,
    entries: Members,
}

impl PartialEq for Directory {
    fn eq(&self, other: &Directory) -> bool {
        self.value == other.value
    }
}

impl Hash for Directory {
    fn hash<H: Hasher>(&self, h: &mut H) {
        self.value.hash(h);
    }
}

impl Directory {
    /// The object of the value `value`.
    pub fn of(value: Arc<OwnedDirectory>) -> Directory {
        Directory {
            value,
            entries: PyOnceLock::new(),
        }
    }
}

#[pymethods]
impl Directory {
    #[new]
    #[pyo3(signature = (path, *, verbosity = None))]
    fn new(path: &Bound<'_, PyAny>, verbosity: Option<&Bound<'_, PyAny>>) -> PyResult<Directory> {
        let (place, label) = path_of("path", path, true)?;
        let written = text_of(&place);
        let verbosity = verbosity_of(verbosity)?;
        let value = read_value(
            path.py(),
            &place,
            &label,
            None,
            verbosity,
            |hashes, report| read_directory(&written, Path::new(""), hashes, report),
        )?;
        Ok(Directory::of(Arc::new(value)))
    }

    /// The name without its folder.
    #[getter]
    fn basename(&self) -> &str {
        self.value.basename()
    }

    /// The absolute path, or `None` for a value that a JSON document gave without one.
    #[getter]
    fn path(&self) -> Option<&str> {
        self.value.path()
    }

    /// The SHA-256 of the entries, their relative paths and the contents of the files,
    /// `"sha256:<hex>"`.
    #[getter]
    fn digest(&self) -> String {
        self.value.digest().to_string()
    }

    /// The sum of the sizes of the files in bytes.
    #[getter]
    fn size(&self) -> u64 {
        self.value.files().1
    }

    /// Every file and directory in it, at any depth: a dictionary from the path of each,
    /// relative to the directory with `/` between the names, to the `r8.FileContents` of a
    /// file and to `None` for a directory.
    #[getter]
    fn entries<'py>(&self, py: Python<'py>) -> PyResult<Bound<'py, PyMappingProxy>> {
        let each = self.value.entries().iter().map(|(path, entry)| {
            let contents = match *entry {
                DirectoryEntry::File { digest, size } => Some(Contents {
                    basename: path.rsplit('/').next().unwrap_or(path).into(),
                    digest,
                    size,
                }),
                DirectoryEntry::Directory => None,
            };
            (&**path, contents)
        });
        members(py, &self.entries, each)
    }

    fn __fspath__(&self, py: Python<'_>) -> PyResult<String> {
        system_path(py, self.path(), self.basename())
    }

    fn __repr__(&self) -> String {
        directory_text(&self.value)
    }

    /// The object itself, which never changes.
    fn __copy__(slf: Py<Self>) -> Py<Self> {
        slf
    }

    /// The object itself, which never changes.
    fn __deepcopy__(slf: Py<Self>, memo: &Bound<'_, PyAny>) -> Py<Self> {
        let _ = memo;
        slf
    }
}

/// The cell of the object `x`, a file or a directory; `None` for another object.
pub fn file_cell(x: &Bound<'_, PyAny>) -> Option<Cell> {
    if let Ok(x) = x.cast::<File>() {
        return Some(Cell::File(x.get().value.clone()));
    }
    let x = x.cast::<Directory>().ok()?;
    Some(Cell::Directory(x.get().value.clone()))
}
