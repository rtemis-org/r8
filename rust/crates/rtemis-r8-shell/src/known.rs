//! What a text that is followed knows of the files that it names: the columns of a table
//! and the names in a folder, which the host gives.

use std::fmt::Debug;
use std::path::{Path, PathBuf};

use rtemis_r8::r8d::open_file;
use rtemis_r8::registry::Registry;
use rtemis_r8_io::descriptor::path_beside;
use rtemis_r8_io::{ReadTableOptions, read_table_start};

use crate::call::Arguments;
use crate::files::{self, expanded};
use crate::value::Table;
use rtemis_r8_run::tables::{TableArguments, cell_options};

/// The files that a followed text names, as far as the host knows them. A host that reads
/// them beside its answers gives `None` for what it has not read yet.
pub trait KnownFiles: Debug + Send + Sync {
    /// The folder from which a relative path is read.
    fn folder(&self) -> &Path;

    /// `read -> columns`: those of the table that `read` gives ([`FileRead::columns()`]).
    fn columns(&self, read: &FileRead) -> Option<FileColumns>;

    /// `(typed, function) -> paths`: the paths that go on from `typed` in a call of
    /// `function` ([`files_beside()`]).
    fn beside(&self, typed: &str, function: &str) -> Vec<String>;
}

/// The columns of a file.
#[derive(Debug, Clone)]
pub struct FileColumns {
    /// The table of the file, without its rows.
    pub table: Table,
    /// Whether the types are those of the first cells, which the whole file can change.
    pub is_guessed: bool,
}

/// The read of a table that a statement states: `read("labs.r8d")`, or
/// `read_table("labs.csv", delimiter = ";")`.
#[derive(Debug, Clone, PartialEq)]
pub struct FileRead {
    file: PathBuf,
    /// The descriptor that the call names, or the one beside the file.
    descriptor: Option<PathBuf>,
    of: Of,
}

#[derive(Debug, Clone, PartialEq)]
enum Of {
    /// A `.r8d` file, and the columns that the call names.
    R8d(Option<Vec<String>>),
    Cells(Box<ReadTableOptions>),
}

impl FileRead {
    /// The read of the call of `function` with the arguments `a`, whose relative paths
    /// begin in `folder`; `None` for a function that reads no file.
    pub(crate) fn of(function: &str, a: &Arguments, folder: &Path) -> Option<FileRead> {
        let place = |path: &str| folder.join(&*expanded(path));
        let file = place(a.string("file")?);
        let (descriptor, of) = match function {
            "read" => {
                let columns = a.strings_given("columns");
                let columns = columns.map(|c| c.iter().map(ToString::to_string).collect());
                (None, Of::R8d(columns))
            }
            "read_table" => {
                let named = a.string("descriptor").map(place);
                let takes_own = !a.is_written("descriptor") || a.flag("descriptor");
                let options = match &named {
                    Some(path) => ReadTableOptions::default().descriptor_file(path.to_str()?),
                    None => ReadTableOptions::default().descriptor(takes_own),
                };
                let beside = || Some(path_beside(file.to_str()?).into());
                let descriptor = named.or_else(|| takes_own.then(beside).flatten());
                let options = match a.strings_given("columns") {
                    Some(columns) => options.columns(columns),
                    None => options,
                };
                (descriptor, Of::Cells(Box::new(cell_options(options, a))))
            }
            _ => return None,
        };
        Some(FileRead {
            file,
            descriptor,
            of,
        })
    }

    /// The files that the read opens: the file, and the descriptor where there is one,
    /// without a path of another computer, which nothing looks up.
    pub fn files(&self) -> impl Iterator<Item = &Path> {
        [Some(&self.file), self.descriptor.as_ref()]
            .into_iter()
            .flatten()
            .map(PathBuf::as_path)
            .filter(|path| !is_remote(path))
    }

    /// `(read, size) -> columns`: those of the table that the read gives: from the
    /// first `size` bytes of the text of a CSV or TSV file, and from the names and the
    /// types that another file states. A type that the first cells give can differ from
    /// that of the whole file.
    ///
    /// `None` where the file does not read, and for a file that is not here: a path of
    /// another computer, what is no regular file, such as a pipe, and on macOS a file
    /// whose content is online alone, which a read would download.
    pub fn columns(&self, size: usize) -> Option<FileColumns> {
        if !is_here(&self.file) {
            return None;
        }
        // A descriptor that is there and does not read leaves the types unknown.
        let descriptor = self.descriptor.as_deref().filter(|d| !is_remote(d));
        if descriptor.is_some_and(|d| d.exists() && !is_here(d)) {
            return None;
        }
        match &self.of {
            Of::R8d(columns) => {
                let reader = open_file(&self.file).ok()?;
                let columns: Option<Vec<&str>> = columns
                    .as_ref()
                    .map(|c| c.iter().map(String::as_str).collect());
                let docs = Registry::new().snapshot();
                let table = Table::without_rows(reader.contents(), columns.as_deref(), &docs);
                Some(FileColumns {
                    table: table.ok()?,
                    is_guessed: false,
                })
            }
            Of::Cells(options) => {
                let start = read_table_start(&self.file, options, size).ok()?;
                Some(FileColumns {
                    table: start.table,
                    is_guessed: start.is_guessed,
                })
            }
        }
    }
}

/// `(folder, typed, function) -> paths`: the paths of the folders and of the files that
/// `function` reads or writes which go on from `typed`, a path from `folder`. The names
/// of one folder are read, and none of another computer.
pub fn files_beside(folder: &Path, typed: &str, function: &str) -> Vec<String> {
    if is_remote(&folder.join(typed)) {
        return Vec::new();
    }
    files::beside(folder, typed, function).collect()
}

/// Whether `path` names another computer, `\\host\share`, to which Windows sends the
/// user's credentials.
fn is_remote(path: &Path) -> bool {
    let text = path.as_os_str().as_encoded_bytes();
    matches!(text, [b'/' | b'\\', b'/' | b'\\', ..])
}

/// Whether `path` is a regular file whose content is on this machine.
fn is_here(path: &Path) -> bool {
    if is_remote(path) {
        return false;
    }
    let Ok(of) = path.metadata() else {
        return false;
    };
    #[cfg(target_os = "macos")]
    {
        // `SF_DATALESS`: the content is online alone.
        const DATALESS: u32 = 0x4000_0000;
        if std::os::macos::fs::MetadataExt::st_flags(&of) & DATALESS != 0 {
            return false;
        }
    }
    of.is_file()
}
