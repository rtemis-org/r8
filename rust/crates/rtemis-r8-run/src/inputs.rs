//! The inputs of a step as links in a folder beside that in which its programs work.

use std::fs;
use std::io;
use std::path::{Path, PathBuf};

use rtemis_r8::file_value::{DirectoryEntry, OwnedDirectory, OwnedFile};
use rtemis_r8::kept_hashes::FileFacts;
use rtemis_r8_io::file_facts;

/// An input of a step.
#[derive(Debug, Clone, Copy)]
pub enum Input<'a> {
    /// A file, with the secondary files of its value.
    File(&'a OwnedFile),
    /// A directory, with the entries of its value.
    Directory(&'a OwnedDirectory),
}

/// Why the inputs of a step have no links.
#[derive(Debug)]
#[non_exhaustive]
pub enum LinkError {
    /// The value holds no path, since it was read from a document or from a file that
    /// states none.
    NoPath {
        /// The name of the file or of the directory.
        basename: String,
    },
    /// The system makes no link or folder at this path, or does not state the facts of the
    /// file at it.
    System {
        /// The path.
        path: PathBuf,
        /// The error of the system.
        error: io::Error,
    },
}

/// The links of a step's inputs, as [`crate::StepFolder::link_inputs()`] makes them.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LinkedInputs {
    /// The place of each input, as [`input_places()`] gives it.
    pub places: Vec<String>,
    /// Each file that has a link, with its facts when the link was made, and each that
    /// [`LinkedInputs::watch()`] added.
    files: Vec<(PathBuf, FileFacts)>,
}

impl LinkedInputs {
    /// Takes the facts of a file that the step reads without a link, the standard input of its
    /// first program, so that [`LinkedInputs::changed()`] compares it as well.
    pub fn watch(&mut self, file: &OwnedFile) -> Result<(), LinkError> {
        let path = path_of(file.path(), &file.contents().basename)?;
        let facts = file_facts(path).map_err(|e| system(path, e))?;
        self.files.push((path.to_path_buf(), facts));
        Ok(())
    }

    /// The first file whose size, times, or inode differ from those that it had when its link
    /// was made, or that has gone. A program can write through a link into the user's file,
    /// so a step whose inputs have changed fails. The facts do not tell who changed the file.
    pub fn changed(&self) -> Option<&Path> {
        let is_same =
            |(path, facts): &(PathBuf, FileFacts)| file_facts(path).is_ok_and(|now| now == *facts);
        let changed = self.files.iter().find(|f| !is_same(f));
        changed.map(|(path, _)| &**path)
    }
}

/// `(folder of runs, folder of the inputs, inputs) -> links`, both folders by absolute paths:
/// [`crate::StepFolder::link_inputs()`].
pub(crate) fn link(
    runs: &Path,
    folder: &Path,
    inputs: &[Input<'_>],
) -> Result<LinkedInputs, LinkError> {
    make(folder)?;
    let mut links = Links {
        runs,
        files: Vec::new(),
    };
    let mut made = 0;
    for (number, input) in numbers(inputs).into_iter().zip(inputs) {
        if number <= made {
            continue;
        }
        made = number;
        let own = folder.join(number.to_string());
        make(&own)?;
        match input {
            Input::File(x) => links.file(x, &own)?,
            Input::Directory(x) => links.directory(x, &own)?,
        }
    }
    Ok(LinkedInputs {
        places: input_places(inputs),
        files: links.files,
    })
}

/// `inputs -> paths`: for each input of a step, the path by which a program in the folder
/// `work/` reads it, such as `../inputs/1/reads.fq`. An input given twice has one place. No
/// file is read, so the paths are known before the step has a folder.
pub fn input_places(inputs: &[Input<'_>]) -> Vec<String> {
    let numbered = numbers(inputs).into_iter().zip(inputs);
    let place = |(number, input): (usize, &Input<'_>)| {
        let basename = match input {
            Input::File(x) => &*x.contents().basename,
            Input::Directory(x) => x.basename(),
        };
        format!("../inputs/{number}/{basename}")
    };
    numbered.map(place).collect()
}

/// The number of each input's folder, from 1, in the order of the inputs. An input given
/// again has the number of the first.
fn numbers(inputs: &[Input<'_>]) -> Vec<usize> {
    let mut numbers: Vec<usize> = Vec::with_capacity(inputs.len());
    let mut last = 0;
    for (i, input) in inputs.iter().enumerate() {
        let number = match inputs[..i].iter().position(|x| is_same(x, input)) {
            Some(first) => numbers[first],
            None => {
                last += 1;
                last
            }
        };
        numbers.push(number);
    }
    numbers
}

/// Whether `a` and `b` are the same files of the drive: one path and equal contents, which
/// the secondary files of a file are a part of.
fn is_same(a: &Input<'_>, b: &Input<'_>) -> bool {
    match (a, b) {
        (Input::File(a), Input::File(b)) => a.path() == b.path() && a == b,
        (Input::Directory(a), Input::Directory(b)) => a.path() == b.path() && a == b,
        _ => false,
    }
}

struct Links<'a> {
    runs: &'a Path,
    files: Vec<(PathBuf, FileFacts)>,
}

impl Links<'_> {
    /// Links `x` and its secondary files in `folder`.
    fn file(&mut self, x: &OwnedFile, folder: &Path) -> Result<(), LinkError> {
        let basename = &*x.contents().basename;
        let path = path_of(x.path(), basename)?;
        self.link(path, &folder.join(basename))?;
        for (_, beside) in x.secondary_files() {
            let name = &*beside.basename;
            self.link(&path.with_file_name(name), &folder.join(name))?;
        }
        Ok(())
    }

    /// Makes in `folder` a folder of the name of `x`, with a folder for each directory in it
    /// and a link for each file.
    fn directory(&mut self, x: &OwnedDirectory, folder: &Path) -> Result<(), LinkError> {
        let root = path_of(x.path(), x.basename())?;
        let own = folder.join(x.basename());
        make(&own)?;
        // A directory stands before what it holds.
        for (entry, kind) in x.entries() {
            let at = own.join(&**entry);
            match kind {
                DirectoryEntry::Directory => make(&at)?,
                DirectoryEntry::File { .. } => self.link(&root.join(&**entry), &at)?,
            }
        }
        Ok(())
    }

    /// Links `file` at `at`.
    fn link(&mut self, file: &Path, at: &Path) -> Result<(), LinkError> {
        let facts = file_facts(file).map_err(|e| system(file, e))?;
        symlink(&self.target(file, at), at).map_err(|e| system(at, e))?;
        self.files.push((file.to_path_buf(), facts));
        Ok(())
    }

    /// What the link at `at` holds: the path of `file`, relative where the folder of runs
    /// holds the file, so that the links of a folder of runs that is moved still lead to it.
    fn target(&self, file: &Path, at: &Path) -> PathBuf {
        let inside = |path: &Path| path.strip_prefix(self.runs).ok().map(Path::to_path_buf);
        match (inside(file), at.parent().and_then(inside)) {
            (Some(file), Some(folder)) => {
                let up: PathBuf = folder.components().map(|_| "..").collect();
                up.join(file)
            }
            _ => file.to_path_buf(),
        }
    }
}

fn path_of<'x>(path: Option<&'x str>, basename: &str) -> Result<&'x Path, LinkError> {
    let refused = || LinkError::NoPath {
        basename: basename.to_string(),
    };
    path.map(Path::new).ok_or_else(refused)
}

fn make(folder: &Path) -> Result<(), LinkError> {
    fs::create_dir(folder).map_err(|e| system(folder, e))
}

fn system(path: &Path, error: io::Error) -> LinkError {
    LinkError::System {
        path: path.to_path_buf(),
        error,
    }
}

#[cfg(unix)]
pub(crate) fn symlink(target: &Path, at: &Path) -> io::Result<()> {
    std::os::unix::fs::symlink(target, at)
}

#[cfg(not(unix))]
pub(crate) fn symlink(_: &Path, _: &Path) -> io::Result<()> {
    Err(io::ErrorKind::Unsupported.into())
}
