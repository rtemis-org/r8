//! What a run's record holds of its programs, its process, and its machine.

use std::ffi::OsStr;
use std::io;

use rtemis_r8::identity::Digest;
use rtemis_r8::value::workflow_run::{
    Arguments, ByName, Names, ProgramExit, ProgramRecord, RecordedValue, RunMachine, RunProcess,
};

use crate::run::{Exit, Outcome, Program};
use crate::system::{self, START_TOLERANCE};

/// A program that a step called, with what its record holds beside its end.
#[derive(Debug, Clone, Copy)]
pub struct Called<'a> {
    /// The program.
    pub program: &'a Program,
    /// The digest of the program's file.
    pub digest: Digest,
    /// The places, from 0, of the arguments that hold the value of a sensitive parameter.
    pub sensitive: &'a [usize],
    /// The variables that the step sets for the program.
    pub env: &'a ByName<RecordedValue>,
    /// The names of the caller's variables that the step hands to the program.
    pub pass_env: &'a Names,
}

/// Whether the process that runs a workflow still runs.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ProcessState {
    /// It runs.
    Running,
    /// It has ended.
    Gone,
    /// It started on another host, which alone knows.
    Elsewhere,
}

impl From<Exit> for ProgramExit {
    fn from(exit: Exit) -> ProgramExit {
        match exit {
            Exit::Code(code) => ProgramExit::Code { code },
            Exit::Signal(signal) => ProgramExit::Signal { signal },
            Exit::Stopped => ProgramExit::Stopped,
        }
    }
}

/// `x` as a text; each byte outside UTF-8, which a name on Linux can hold, is U+FFFD.
fn text(x: &OsStr) -> String {
    x.to_string_lossy().into_owned()
}

impl Outcome {
    /// `(outcome, programs called) -> records`: the record of each program, in the order of
    /// the pipe. An argument that holds the value of a sensitive parameter is missing.
    ///
    /// # Panics
    /// Where `called` has another number of programs than the outcome.
    pub fn records(&self, called: &[Called<'_>]) -> Vec<ProgramRecord> {
        assert_eq!(self.programs.len(), called.len(), "one for each program");
        let record = |(i, (ended, c)): (usize, (&crate::Ended, &Called<'_>))| {
            let arguments = c.program.arguments.iter().enumerate();
            let argument =
                |(k, a): (usize, &std::ffi::OsString)| (!c.sensitive.contains(&k)).then(|| text(a));
            ProgramRecord {
                name: text(&c.program.name),
                path: text(c.program.path.as_os_str()),
                hash: c.digest.to_string(),
                arguments: Arguments(arguments.map(argument).collect()),
                env: c.env.clone(),
                pass_env: c.pass_env.clone(),
                exit: ended.exit.into(),
                cpu_time: ended.cpu_time.as_secs_f64(),
                peak_memory: ended.peak_memory as f64,
                waited: ended.waited.as_secs_f64(),
                left_processes: ended.left_processes,
                cut_short: self.is_cut_short(i),
                errors: c.program.errors.file_name().map(text).unwrap_or_default(),
            }
        };
        self.programs
            .iter()
            .zip(called)
            .enumerate()
            .map(record)
            .collect()
    }
}

/// `() -> machine`: the machine on which this process runs.
pub fn this_machine() -> io::Result<RunMachine> {
    let [host, system, release, processor] = system::names()?;
    Ok(RunMachine {
        host,
        system: format!("{system} {release}"),
        processor,
        memory: system::memory()? as f64,
    })
}

/// `() -> process`: this process, for the record of a run that it starts.
pub fn this_process() -> io::Result<RunProcess> {
    let id = std::process::id() as i32;
    let gone = || io::Error::from(io::ErrorKind::NotFound);
    Ok(RunProcess {
        host: this_host()?,
        id,
        started: system::start_of(id)?.ok_or_else(gone)?,
    })
}

fn this_host() -> io::Result<String> {
    system::names().map(|[host, ..]| host)
}

/// `process -> state`: whether the process of a record still runs. The system gives the ID
/// of a process that has ended to another one, whose start differs.
///
/// The error is that of a system that does not state it, such as for a process of another
/// user on macOS.
pub fn process_state(process: &RunProcess) -> io::Result<ProcessState> {
    if process.host != this_host()? {
        return Ok(ProcessState::Elsewhere);
    }
    let started = system::start_of(process.id)?;
    let is_same = |s: i64| (-START_TOLERANCE..=START_TOLERANCE).contains(&(s - process.started.0));
    Ok(match started {
        Some(s) if is_same(s.0) => ProcessState::Running,
        _ => ProcessState::Gone,
    })
}
