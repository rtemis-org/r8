//! The folders of a run: one for the run, one in it for each attempt at a step, and in
//! that one the folder in which the step's programs work.
//!
//! ```text
//! r8_runs/20261227-142233-call_variants-7f3a/
//!   run.r8d
//!   01-sorted/
//!     step.r8d
//!     exits.r8d
//!     errors-1.txt
//!     work/
//!   02-called/
//! ```
//!
//! R8's own files stand above `work/`, so that no result of a program takes the name of
//! one of them. A folder is made once and never used again: a second run, or a second
//! attempt at a step, takes a folder of its own, and a path in a record stays valid.

use std::fs::{self, File};
use std::hash::{BuildHasher, RandomState};
use std::io::{self, ErrorKind};
use std::path::{Path, PathBuf};

use rtemis_r8::civil;
use rtemis_r8::name::Name;

/// The number of names tried for a folder of a run, whose last four characters are drawn.
const DRAWS: u32 = 100;

/// The folder of a run.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RunFolder {
    path: PathBuf,
    /// The digits of a step's number in the name of its folder.
    digits: usize,
}

impl RunFolder {
    /// `(folder of runs, workflow, start, number of steps) -> folder`: makes the folder of
    /// a new run in `runs`, and `runs` itself where it does not exist.
    ///
    /// Its name is the start of the run, the workflow's name, and four drawn hexadecimal
    /// digits, as `20261227-142233-call_variants-7f3a`, so that the names of a folder of
    /// runs sort by time. `start` is the civil date-time in microseconds
    /// ([`rtemis_r8::civil`]), in the zone that the caller chooses. Two runs that start at
    /// once, also on two machines that share the drive, get two folders.
    ///
    /// Where this call makes `runs`, it writes a `.gitignore` into it that covers all of
    /// it, so that `git add .` in the user's project takes no result. A folder that exists
    /// gets none.
    pub fn create(runs: &Path, workflow: &Name, start: i64, steps: usize) -> io::Result<RunFolder> {
        fs::create_dir_all(runs.parent().unwrap_or(runs))?;
        if create_new(runs)? {
            fs::write(runs.join(".gitignore"), "*\n")?;
        }
        let time: String = civil::display(start)
            .chars()
            .take("YYYY-MM-DD HH:MM:SS".len())
            .filter(|c| !matches!(c, '-' | ':'))
            .map(|c| if c == ' ' { '-' } else { c })
            .collect();
        for _ in 0..DRAWS {
            // The keys of each `RandomState` differ, the first of a process at random.
            let drawn = RandomState::new().hash_one(std::process::id()) & 0xffff;
            let path = runs.join(format!("{time}-{}-{drawn:04x}", workflow.as_str()));
            if create_new(&path)? {
                let digits = steps.to_string().len().max(2);
                return Ok(RunFolder { path, digits });
            }
        }
        Err(io::Error::new(
            ErrorKind::AlreadyExists,
            format!("{DRAWS} names of a run's folder exist"),
        ))
    }

    /// The path of the folder.
    pub fn path(&self) -> &Path {
        &self.path
    }

    /// The run's name, which is the name of its folder.
    pub fn name(&self) -> String {
        name_of(&self.path)
    }

    /// The file of the run's record.
    pub fn record(&self) -> PathBuf {
        self.path.join("run.r8d")
    }

    /// `(position, name) -> folder`: makes the folder of an attempt at the step at
    /// `position`, from 0, with its folder `work/`.
    ///
    /// Its name is the step's number, from 1, and its name, as `01-sorted`. The numbers of
    /// a run have one width, so that the names sort in the order of the steps. A further
    /// attempt takes the first free name of `01-sorted.2`, `01-sorted.3`, and so on. The
    /// record of the step holds the folder's name, so that no reader takes it apart.
    pub fn step(&self, position: usize, step: &Name) -> io::Result<StepFolder> {
        let number = position + 1;
        let first = format!("{number:0width$}-{}", step.as_str(), width = self.digits);
        let mut path = self.path.join(&first);
        let mut attempt = 1;
        while !create_new(&path)? {
            attempt += 1;
            path = self.path.join(format!("{first}.{attempt}"));
        }
        let folder = StepFolder { path };
        fs::create_dir(folder.work())?;
        Ok(folder)
    }
}

/// The folder of one attempt at a step.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct StepFolder {
    path: PathBuf,
}

impl StepFolder {
    /// The path of the folder.
    pub fn path(&self) -> &Path {
        &self.path
    }

    /// The folder's name in the folder of the run.
    pub fn name(&self) -> String {
        name_of(&self.path)
    }

    /// The folder in which the programs of the step run, with the links of its inputs and
    /// what the programs write.
    pub fn work(&self) -> PathBuf {
        self.path.join("work")
    }

    /// The file of the step's record. The step is complete where this file stands.
    pub fn record(&self) -> PathBuf {
        self.path.join("step.r8d")
    }

    /// The file that holds how the step's programs ended.
    pub fn exits(&self) -> PathBuf {
        self.path.join("exits.r8d")
    }

    /// The file that takes what the program at `position`, from 0, prints as its errors:
    /// `errors-1.txt` for the first.
    pub fn errors(&self, position: usize) -> PathBuf {
        self.path.join(format!("errors-{}.txt", position + 1))
    }
}

/// `path -> whether`: makes the folder `path`; false where something of the name exists.
///
/// The file system makes a folder in one step, so of two processes that ask at once, one
/// gets it. The entry of the new folder is forced to the drive, so that a record written
/// in it outlasts a crash of the system.
fn create_new(path: &Path) -> io::Result<bool> {
    match fs::create_dir(path) {
        Ok(()) => {}
        Err(e) if e.kind() == ErrorKind::AlreadyExists => return Ok(false),
        Err(e) => return Err(e),
    }
    // Windows gives no handle of a folder, and some network drives refuse this sync; the
    // entry then reaches the drive on the file system's own schedule.
    if cfg!(unix)
        && let Some(parent) = path.parent()
        && let Ok(parent) = File::open(parent)
    {
        let _ = parent.sync_all();
    }
    Ok(true)
}

/// The last name of `path`, which this module wrote as text.
fn name_of(path: &Path) -> String {
    let name = path.file_name().expect("a folder has a name");
    name.to_string_lossy().into_owned()
}
