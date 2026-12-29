//! The folders of a run: one for the run, one in it for each attempt at a step, and in
//! that one the folder in which the step's programs work.
//!
//! ```text
//! r8_runs/20261227-142233-call_variants-7f3a/
//!   run.r8d
//!   arguments/1.r8d
//!   01-sorted/
//!     step.r8d
//!     exits.r8d
//!     errors-1.txt
//!     output.txt
//!     inputs/1/reads.fq
//!     work/
//!   02-called/
//! r8_runs/steps/<key>/<programs>.r8d
//! ```
//!
//! A run writes its records in this order, each on the drive before the next step:
//! `run.r8d`; for each step `exits.r8d`, `step.r8d`, and the pointer in `steps/`, by which a
//! later run finds the step; and `run.r8d` again, whole. A step without a pointer runs again.
//!
//! R8's own files stand above `work/`, so that no result of a program takes the name of
//! one of them. A folder is made once and never used again: a second run, or a second
//! attempt at a step, takes a folder of its own, and a path in a record stays valid.

use std::cmp::Reverse;
use std::fs;
use std::hash::{BuildHasher, RandomState};
use std::io::{self, ErrorKind};
use std::path::{Path, PathBuf};

use rtemis_r8::civil;
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::file::sync_entry;
use rtemis_r8::name::Name;
use rtemis_r8::r8d;
use rtemis_r8::value::workflow_run::{Recorded, StepPointer, StepRecord, WorkflowRun, not_written};
use rtemis_r8::value::{Cell, Refused};

use crate::inputs::{self, Input, LinkError, LinkedInputs};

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
        let first = self.first_name(position, step);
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

    /// `(position, name, run, folder) -> nothing`: links the folder that the step at
    /// `position` would have to the folder `folder` of the earlier run `run`, whose results the
    /// step takes. The link is relative, so that a moved folder of runs keeps it.
    pub(crate) fn link_kept(
        &self,
        position: usize,
        step: &Name,
        run: &str,
        folder: &str,
    ) -> io::Result<()> {
        let target = Path::new("..").join(run).join(folder);
        inputs::symlink(&target, &self.path.join(self.first_name(position, step)))
    }

    /// The name of the folder of the first attempt at a step.
    fn first_name(&self, position: usize, step: &Name) -> String {
        let number = position + 1;
        format!("{number:0width$}-{}", step.as_str(), width = self.digits)
    }

    /// `(run, declarations) -> nothing`: writes `run.r8d`, at the start of the run and again,
    /// whole, at its end.
    pub fn write(&self, run: &WorkflowRun, docs: &Snapshot) -> Result<(), Refused> {
        run.write_file(&self.record(), docs)
    }

    /// `(folder of the step, key, programs, declarations) -> nothing`: points to the complete
    /// step in `step`, in place of an earlier one of the same key and programs.
    ///
    /// `key` is the hash of what the step gets, and `programs` that of the files of its
    /// programs and of the library paths, each as hexadecimal digits. The step has its record
    /// before the call.
    pub fn point_to(
        &self,
        step: &StepFolder,
        key: &str,
        programs: &str,
        docs: &Snapshot,
    ) -> Result<(), Refused> {
        self.point(Some(step.name()), key, programs, docs)
    }

    /// `(key, programs, declarations) -> nothing`: states that this run computed the table of
    /// `key`, which no file holds ([`computed_in()`]).
    pub(crate) fn point_to_table(
        &self,
        key: &str,
        programs: &str,
        docs: &Snapshot,
    ) -> Result<(), Refused> {
        self.point(None, key, programs, docs)
    }

    fn point(
        &self,
        folder: Option<String>,
        key: &str,
        programs: &str,
        docs: &Snapshot,
    ) -> Result<(), Refused> {
        let path = pointer(self.path.parent().unwrap_or(&self.path), key, programs);
        let of_key = path.parent().expect("the folder of the key");
        for folder in [of_key.parent().expect("the folder of steps"), of_key] {
            create_new(folder).map_err(|e| not_written(folder, &e))?;
        }
        let pointer = StepPointer {
            run: self.name(),
            folder,
        };
        pointer.write_file(&path, docs)
    }
}

/// `(folder of runs, key, programs) -> path`: the file that points to the newest complete
/// step of this key by these programs ([`RunFolder::point_to()`]).
pub fn pointer(runs: &Path, key: &str, programs: &str) -> PathBuf {
    let of_key = runs.join("steps").join(key);
    of_key.join(format!("{programs}.r8d"))
}

/// `(folder of runs, key, programs, declarations) -> record`: the record of the newest complete
/// step of this key by these programs. `None` where there is none, and where its pointer or
/// its record does not read: the step then runs again.
pub(crate) fn kept_step(
    runs: &Path,
    key: &str,
    programs: &str,
    docs: &Snapshot,
) -> Option<StepRecord> {
    step_at(runs, &pointer(runs, key, programs), docs)
}

/// `(folder of runs, key, declarations) -> records`: the record of each step of this key that a
/// pointer names, one for each version of its programs, the newest first.
pub(crate) fn kept_steps(runs: &Path, key: &str, docs: &Snapshot) -> Vec<StepRecord> {
    let pointers = fs::read_dir(runs.join("steps").join(key));
    let paths = pointers.into_iter().flatten().flatten().map(|e| e.path());
    let steps = paths.filter_map(|path| step_at(runs, &path, docs));
    let mut steps: Vec<StepRecord> = steps.collect();
    steps.sort_by_key(|s| Reverse(s.ended.as_ref().map(|t| t.0)));
    steps
}

/// The record of the step that the pointer in the file `pointer` names.
fn step_at(runs: &Path, pointer: &Path, docs: &Snapshot) -> Option<StepRecord> {
    let at: StepPointer = read_record(pointer, docs)?;
    let folder = runs.join(&at.run).join(at.folder?);
    read_record(&StepFolder { path: folder }.record(), docs)
}

/// `(folder of runs, key, programs, declarations) -> run`: the name of the run that computed the
/// table of this key; `None` where there is none, and where its folder has gone.
pub(crate) fn computed_in(
    runs: &Path,
    key: &str,
    programs: &str,
    docs: &Snapshot,
) -> Option<String> {
    let at: StepPointer = read_record(&pointer(runs, key, programs), docs)?;
    (at.folder.is_none() && runs.join(&at.run).is_dir()).then_some(at.run)
}

/// The record in the file `path`.
pub(crate) fn read_record<T: Recorded>(path: &Path, docs: &Snapshot) -> Option<T> {
    let (cell, _) = Cell::from_file(&mut r8d::open_file(path).ok()?, docs).ok()?;
    match cell {
        Cell::Value(x) => T::of(&x).ok(),
        _ => None,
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

    /// The folder in which the programs of the step run, which holds what they
    /// write.
    pub fn work(&self) -> PathBuf {
        self.path.join("work")
    }

    /// `inputs -> links`: links each input in a numbered folder in `inputs/`, beside
    /// [`StepFolder::work()`], by the name that the user gave it and with its secondary
    /// files, and gives the paths by which the programs read them.
    ///
    /// A result is written in `work/`, so none is written through the link of an input of its
    /// name, and two inputs of one name stay apart. An input that is given twice has one
    /// place. A directory is a folder of links to its files, so that a file that a program
    /// adds to it stays out of the user's own. Whether the files hold what their values
    /// state, the caller checks before.
    pub fn link_inputs(&self, inputs: &[Input<'_>]) -> Result<LinkedInputs, LinkError> {
        let system = |error| LinkError::System {
            path: self.path.clone(),
            error,
        };
        let step = std::path::absolute(&self.path).map_err(system)?;
        let runs = step.ancestors().nth(2).unwrap_or(&step);
        inputs::link(runs, &step.join("inputs"), inputs)
    }

    /// The file of the step's record. The step is complete where this file stands.
    pub fn record(&self) -> PathBuf {
        self.path.join("step.r8d")
    }

    /// The file that holds how the step's programs ended.
    pub fn exits(&self) -> PathBuf {
        self.path.join("exits.r8d")
    }

    /// `(step, declarations) -> nothing`: writes `exits.r8d`, the record of the step without
    /// its results, before R8 checks them. It outlasts a step that fails.
    pub fn write_exits(&self, step: &StepRecord, docs: &Snapshot) -> Result<(), Refused> {
        step.write_file(&self.exits(), docs)
    }

    /// `(step, declarations) -> nothing`: writes `step.r8d`, which makes the step complete.
    pub fn complete(&self, step: &StepRecord, docs: &Snapshot) -> Result<(), Refused> {
        step.write_file(&self.record(), docs)
    }

    /// The file that takes what the last program prints, where that is no result of the step.
    pub fn output(&self) -> PathBuf {
        self.path.join("output.txt")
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
    sync_entry(path);
    Ok(true)
}

/// The last name of `path`, which this module wrote as text.
fn name_of(path: &Path) -> String {
    let name = path.file_name().expect("a folder has a name");
    name.to_string_lossy().into_owned()
}
