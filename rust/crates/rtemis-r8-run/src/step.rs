//! The run of one step: its folder, its programs, its results, and its records.

use std::collections::HashSet;
use std::ffi::OsString;
use std::fs::File;
use std::io::{self, Read, Seek, SeekFrom};
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

use rtemis_r8::canonical::{civil_datetime_text, date_text, datetime_text};
use rtemis_r8::command_line::TerminalLine;
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::workflow_step::{
    ProgramEnd, StepCause, StepError, step_function_failed,
};
use rtemis_r8::hash::SensitiveMode;
use rtemis_r8::ir::{
    FieldPath, FieldType, Output, ProgramResult, ProgramStep, StepCall as FunctionCall, WorkflowDef,
};
use rtemis_r8::message::pluralize;
use rtemis_r8::name::Name;
use rtemis_r8::problem::{Neutral, Syntax};
use rtemis_r8::table::owned::{Error, Notes, OwnedColumn, OwnedView, Settings};
use rtemis_r8::validate::{Options, ValueError, check_argument_access};
use rtemis_r8::value::workflow_run::{
    ByName, Moment, Names, ProgramChange, RecordedArgument, RecordedResult, RecordedValue,
    RerunReason, RunFailure, RunMachine, StepRecord, StepStatus, not_written,
};
use rtemis_r8::value::{Cell, Refused, secondary_name};
use rtemis_r8_io::records::FileState;
use rtemis_r8_io::{
    KeptHashes, SessionHashes, check_directory, check_file, read_directory, read_file,
};

use crate::calls::{WRITE_TABLE, write_to};
use crate::environment::{self, Environment, UnsetVariable};
use crate::folder::{RunFolder, StepFolder};
use crate::inputs::{Input, LinkError, input_places};
use crate::prepare::{FoundProgram, StepIdentity};
use crate::record::Called;
use crate::results::{DriveError, ResultFiles};
use crate::run::{Exit, Pipeline, Program, StartError, Stop, run};
use crate::values::{ArgumentValue, Given, InputValue, StepCall, Values, call_line};
use crate::workflow::until_halt;

/// The time between two looks at the request to stop.
pub(crate) const LOOK: Duration = Duration::from_millis(20);

/// The lines of a program's errors that the message of its failure holds.
const LAST_LINES: usize = 10;

/// The bytes that are read for them.
const LAST_BYTES: u64 = 8192;

/// The characters of a line that the message holds.
const LINE_WIDTH: usize = 200;

/// Why a step that started has no results.
#[derive(Debug)]
#[non_exhaustive]
pub enum StepFailure {
    /// The run was stopped.
    Stopped,
    /// The folder of the step is not made.
    Folder(io::Error),
    /// The inputs have no links.
    Inputs(LinkError),
    /// The file of a program is another than the one that the run was allowed to start.
    ProgramChanged(PathBuf),
    /// A variable that a program is handed is not set.
    Variable {
        /// The program's name.
        program: String,
        /// The variable.
        unset: UnsetVariable,
    },
    /// The programs did not start.
    Start(StartError),
    /// A program failed.
    Program {
        /// The program's name.
        name: String,
        /// Its number in the pipe, from 1, and the number of programs there.
        place: (usize, usize),
        /// How it ended.
        exit: Exit,
        /// Whether R8 stopped a process that it had left.
        left_processes: bool,
        /// The file that holds what it printed as its errors.
        errors: PathBuf,
        /// The names of the caller's variables that it did not get, in order.
        held_back: Box<[OsString]>,
        /// The programs of the step for a terminal.
        by_hand: Option<Box<TerminalLine>>,
    },
    /// A file that the step reads changed.
    InputChanged {
        /// The path of the file, or of the directory that holds it.
        path: PathBuf,
        /// Whether the programs had started. Otherwise its contents differ from those that the
        /// plan of the run read, and none has started.
        is_started: bool,
    },
    /// A file that the step reads has gone or does not read, so that no program started.
    Input(Box<FileState>),
    /// The programs did not write this result, or it does not read.
    Result {
        /// The path of the result.
        path: PathBuf,
        /// What stands there.
        state: Box<FileState>,
        /// The programs of the step for a terminal.
        by_hand: Option<Box<TerminalLine>>,
    },
    /// r8's function of tables that the step calls refused the call.
    Function {
        /// The function's name.
        name: &'static str,
        /// Its error.
        error: Error,
    },
    /// A result is not of its declared type.
    Type(Vec<ValueError>),
    /// The drive does not take a result.
    Drive(DriveError),
    /// A record is not written.
    Record(Refused),
}

impl StepFailure {
    /// `(failure, step, syntax) -> record`: the error as the core words it.
    pub fn diagnostic(&self, step: &Name, s: &dyn Syntax) -> Diagnostic {
        let (last, printed, told);
        let cause = match self {
            StepFailure::Stopped => StepCause::Stopped,
            StepFailure::Folder(error) => StepCause::System { path: None, error },
            StepFailure::Inputs(LinkError::System { path, error })
            | StepFailure::Start(StartError::File { path, error })
            | StepFailure::Drive(DriveError { path, error }) => StepCause::System {
                path: Some(path),
                error,
            },
            StepFailure::Start(
                StartError::Program { error, .. } | StartError::Wait { error, .. },
            ) => StepCause::System { path: None, error },
            // A plan has programs, and inputs whose paths it checked.
            StepFailure::Inputs(LinkError::NoPath { .. })
            | StepFailure::Start(StartError::Empty | StartError::SystemUnsupported) => {
                StepCause::Unsupported
            }
            StepFailure::ProgramChanged(path) => StepCause::ProgramChanged(path),
            StepFailure::Variable { program, unset } => {
                last = unset.name.to_string_lossy().into_owned();
                StepCause::VariableUnset {
                    program,
                    variable: &last,
                }
            }
            StepFailure::Program {
                exit: Exit::Stopped,
                ..
            } => StepCause::Stopped,
            StepFailure::Program {
                name,
                place,
                exit,
                errors,
                held_back,
                by_hand,
                ..
            } => {
                printed = last_text(errors);
                last = last_lines(&printed);
                told = environment::told(held_back, &printed);
                StepCause::ProgramFailed {
                    program: name,
                    place: *place,
                    end: match exit {
                        Exit::Signal(signal) => ProgramEnd::Signal(*signal),
                        Exit::Code(code) if *code != 0 => ProgramEnd::Code(*code),
                        _ => ProgramEnd::LeftProcesses,
                    },
                    last: &last,
                    errors,
                    held_back: &told,
                    by_hand: by_hand.as_deref(),
                }
            }
            StepFailure::InputChanged { path, is_started } => StepCause::InputChanged {
                path,
                is_started: *is_started,
            },
            StepFailure::Input(state) => return Diagnostic::condition(&**state, s),
            StepFailure::Result {
                path,
                state,
                by_hand,
            } => match &**state {
                FileState::Missing { .. } | FileState::NoDirectory { .. } => {
                    StepCause::ResultMissing {
                        path,
                        by_hand: by_hand.as_deref(),
                    }
                }
                state => return Diagnostic::condition(state, s),
            },
            StepFailure::Function { name, error } => {
                return step_function_failed(step.as_str(), name, error.diagnostic(s));
            }
            StepFailure::Type(problems) => StepCause::ResultType(problems),
            StepFailure::Record(Refused::Failed(error)) => return error.diagnostic(s),
            StepFailure::Record(Refused::Invalid(problems)) => StepCause::ResultType(problems),
        };
        let step = step.as_str();
        Diagnostic::condition(&StepError { step, cause }, s)
    }

    /// The failure of a step one of whose inputs reads `state` before its programs start.
    pub(crate) fn of_input(state: FileState) -> StepFailure {
        match state {
            FileState::Changed { path } => StepFailure::InputChanged {
                path: path.into(),
                is_started: false,
            },
            state => StepFailure::Input(Box::new(state)),
        }
    }

    /// Writes this end of the step `step` into its record.
    fn end(&self, record: &mut StepRecord, step: &Name) {
        record.ended = Some(now());
        record.status = match self {
            StepFailure::Stopped => StepStatus::Aborted,
            _ => StepStatus::Failed,
        };
        record.failure = Some(self.recorded(step));
    }

    /// The failure as a record holds it.
    pub(crate) fn recorded(&self, step: &Name) -> RunFailure {
        let x = self.diagnostic(step, &Neutral);
        RunFailure {
            code: x.code,
            message: x.headline,
        }
    }
}

/// The text of the last [`LAST_BYTES`] bytes of the file `path`.
fn last_text(path: &Path) -> String {
    let read = || -> io::Result<Vec<u8>> {
        let mut file = File::open(path)?;
        let size = file.metadata()?.len();
        file.seek(SeekFrom::Start(size.saturating_sub(LAST_BYTES)))?;
        let mut out = Vec::new();
        file.take(LAST_BYTES).read_to_end(&mut out)?;
        Ok(out)
    };
    String::from_utf8_lossy(&read().unwrap_or_default()).into_owned()
}

/// The last [`LAST_LINES`] lines of `text` that are not blank, each cut at [`LINE_WIDTH`]
/// characters. A carriage return ends a line as well: a progress bar writes one for each state
/// it shows.
fn last_lines(text: &str) -> String {
    let lines = text.split(['\n', '\r']).filter(|x| !x.trim().is_empty());
    let lines: Vec<String> = lines
        .map(|line| match line.char_indices().nth(LINE_WIDTH) {
            Some((end, _)) => format!("{}…", &line[..end]),
            None => line.to_string(),
        })
        .collect();
    lines[lines.len().saturating_sub(LAST_LINES)..].join("\n")
}

/// What every step of a run shares.
pub(crate) struct StepRunner<'a> {
    pub folder: &'a RunFolder,
    pub docs: &'a Snapshot,
    /// The caller's variables.
    pub environment: &'a [(OsString, OsString)],
    pub machine: &'a RunMachine,
    pub stop: &'a Stop,
    /// Whether the run is to end, by `stop` or by a signal.
    pub is_stopped: &'a dyn Fn() -> bool,
}

/// A step that is to run.
pub(crate) struct StepJob<'a> {
    pub name: &'a Name,
    /// The step's position in the workflow, from 0.
    pub position: usize,
    pub step: &'a ProgramStep,
    pub call: &'a StepCall<'a>,
    /// The program of each command.
    pub programs: Vec<&'a FoundProgram>,
    pub identity: Option<StepIdentity>,
    /// The programs that have changed since they gave the kept result of the step.
    pub changed: Vec<ProgramChange>,
    /// Why the step runs again.
    pub reason: Option<RerunReason>,
    /// The arguments as the record holds them.
    pub inputs: Vec<RecordedArgument>,
}

/// A step that is to write a table to a file.
pub(crate) struct WriteJob<'a> {
    pub name: &'a Name,
    /// The step's position in the workflow, from 0.
    pub position: usize,
    pub call: &'a FunctionCall,
    pub values: &'a Values,
    /// The file.
    pub output: Output,
    pub identity: Option<StepIdentity>,
    /// Why the step runs again.
    pub reason: Option<RerunReason>,
    /// The arguments as the record holds them.
    pub inputs: Vec<RecordedArgument>,
}

/// The time by the machine's clock.
pub(crate) fn now() -> Moment {
    let since = SystemTime::now().duration_since(UNIX_EPOCH);
    Moment(since.map_or(0, |d| d.as_micros() as i64))
}

/// The record of the step `step` of the run `run` that has the state `status` and has
/// started no program.
pub(crate) fn blank(run: String, step: &Name, status: StepStatus) -> StepRecord {
    StepRecord {
        run,
        step: step.to_string(),
        folder: None,
        status,
        key: None,
        reused_from: None,
        started: None,
        ended: None,
        elapsed: None,
        programs: Vec::new(),
        changed_programs: Vec::new(),
        rerun_reason: None,
        inputs: Vec::new(),
        written: Vec::new(),
        results: Vec::new(),
        machine: None,
        failure: None,
    }
}

/// `(step, call, values, steps) -> arguments`: what the record of a step holds of each value
/// that it reads. `steps` holds the names of the workflow's steps, whose results a record
/// names in place of their files.
pub(crate) fn recorded_arguments(
    step: &ProgramStep,
    call: &StepCall<'_>,
    values: &Values,
    steps: &HashSet<&str>,
) -> Vec<RecordedArgument> {
    let given: Vec<Input<'_>> = call.inputs.iter().map(InputValue::as_input).collect();
    let mut out = Vec::new();
    for ((input, source), place) in
        (call.inputs.iter().zip(&call.sources)).zip(input_places(&given))
    {
        out.push(RecordedArgument {
            name: source.names().join("."),
            value: file_value(input, source.names(), values.read(source).sensitive, steps),
            place: Some(place),
        });
    }
    let sources = step.sources().into_iter().map(|(.., source)| source);
    let others = sources.filter(|s| !call.sources.contains(s));
    out.extend(recorded_sources(others, values, steps));
    out
}

/// `(sources, values, steps) -> arguments`: what the record of a step holds of each value that
/// `sources` read, once, without a place.
pub(crate) fn recorded_sources<'s>(
    sources: impl Iterator<Item = &'s FieldPath>,
    values: &Values,
    steps: &HashSet<&str>,
) -> Vec<RecordedArgument> {
    let mut out: Vec<RecordedArgument> = Vec::new();
    for source in sources {
        let name = source.names().join(".");
        if out.iter().any(|a| a.name == name) {
            continue;
        }
        let held = values.read(source);
        if let Some(origin) = held.origin {
            let value = RecordedValue::Computed {
                step: source.first().to_string(),
                key: origin.hex(),
            };
            add(&mut out, name, value);
            continue;
        }
        // The standard input is a file without a place.
        let value = recorded(&held.given, held.sensitive, source.names(), steps);
        out.extend(value.map(|(value, _)| RecordedArgument {
            name,
            value,
            place: None,
        }));
    }
    out
}

/// `(value, whether sensitive, what it was read by, steps) -> (recorded value, hash)`: a text,
/// a number, a logical, a file, or a directory as a record holds it, with the content hash of
/// the last two, and a table by its extent; `None` for any other value.
pub(crate) fn recorded(
    given: &Given,
    is_sensitive: bool,
    source: &[Box<str>],
    steps: &HashSet<&str>,
) -> Option<(RecordedValue, Option<String>)> {
    let Given::One(cell) = given else {
        return None;
    };
    if is_sensitive {
        return Some((RecordedValue::Withheld, None));
    }
    let value = match cell {
        Cell::Text(x) => RecordedValue::Text {
            value: Some(x.to_string()),
        },
        Cell::Integer(x) => RecordedValue::Number {
            value: Some(f64::from(*x)),
        },
        Cell::Double(x) => RecordedValue::Number { value: Some(*x) },
        Cell::Logical(x) => RecordedValue::Logical { value: Some(*x) },
        Cell::File(_) | Cell::Directory(_) => {
            let input = InputValue::of(cell).pop()?;
            let hash = input.digest().to_string();
            return Some((file_value(&input, source, false, steps), Some(hash)));
        }
        Cell::Table(x) => RecordedValue::Described {
            kind: format!(
                "a table of {} and {}",
                pluralize(x.rows() as u64, "row", "rows"),
                pluralize(x.columns().len() as u64, "column", "columns")
            ),
        },
        _ => return None,
    };
    Some((value, None))
}

/// The most items of a vector or of a map that the record of a run holds.
const RECORDED_ITEMS: usize = 1000;

/// `(workflow, arguments, folder of the run) -> arguments`: the arguments of a run as its
/// record holds them. Each has an entry:
///
/// - One for each item of a vector, by the name of the parameter, for each entry of a map and
///   each field of a struct, by its path as `sample.reads`, and for the variant of an enum.
/// - A date and a date-time are texts of ISO 8601, the latter in UTC where it is an instant,
///   and a categorical value is its label. The declaration, which the record holds, states the
///   type.
/// - A table goes into a `.r8d` file of its own, `arguments/<number of the entry>.r8d`, and is
///   withheld where one of its columns is `sensitive`.
/// - Any other value, such as a matrix, an empty vector, and a vector of more than
///   [`RECORDED_ITEMS`] items, is described by its kind.
pub(crate) fn run_arguments(
    def: &WorkflowDef,
    arguments: &[Cell],
    folder: &Path,
) -> Result<Vec<RecordedArgument>, Refused> {
    let mut out = Vec::new();
    for (param, cell) in def.params.iter().zip(arguments) {
        let name = param.name().to_string();
        run_argument(name, cell, false, folder, &mut out)?;
    }
    Ok(out)
}

fn run_argument(
    name: String,
    cell: &Cell,
    is_sensitive: bool,
    folder: &Path,
    out: &mut Vec<RecordedArgument>,
) -> Result<(), Refused> {
    let number = out.len() + 1;
    let text = |x: String| RecordedValue::Text { value: Some(x) };
    let described = |kind: &str, items: usize| RecordedValue::Described {
        kind: format!("{kind} of {}", pluralize(items as u64, "item", "items")),
    };
    let is_held = |items: usize| (1..=RECORDED_ITEMS).contains(&items);
    match cell {
        // Also where it is absent, which would tell that it is.
        _ if is_sensitive => add(out, name, RecordedValue::Withheld),
        Cell::Omitted | Cell::Absent | Cell::Missing => add(out, name, RecordedValue::Absent),
        Cell::List(x) if is_held(x.items().len()) => {
            for item in x.items() {
                run_argument(name.clone(), item, false, folder, out)?;
            }
        }
        Cell::List(x) => add(out, name, described("a vector", x.items().len())),
        Cell::Column(x) if is_held(x.len()) => {
            for i in 0..x.len() {
                match &**x {
                    OwnedColumn::Factor(x) => {
                        // Codes count from 1, and a missing cell has the code `i32::MIN`.
                        let place = usize::try_from(x.codes()[i]).ok();
                        let place = place.and_then(|code| code.checked_sub(1));
                        let label = place.and_then(|at| x.levels().get(at));
                        let value = label.map_or(RecordedValue::Absent, |x| text(x.to_string()));
                        add(out, name.clone(), value);
                    }
                    x => {
                        let item = Cell::item_of(x, i);
                        run_argument(name.clone(), &item, false, folder, out)?;
                    }
                }
            }
        }
        Cell::Column(x) => add(out, name, described("a vector", x.len())),
        Cell::Map(x) if is_held(x.names().len()) => {
            let one = |i: usize, out: &mut Vec<RecordedArgument>| {
                let name = format!("{name}.{}", x.names()[i]);
                match x.values() {
                    Cell::List(x) => run_argument(name, &x.items()[i], false, folder, out),
                    Cell::Column(x) => {
                        let item = Cell::Column(Arc::new(x.slice(i..i + 1)));
                        run_argument(name, &item, false, folder, out)
                    }
                    x => run_argument(name, x, false, folder, out),
                }
            };
            for i in 0..x.names().len() {
                one(i, out)?;
            }
        }
        Cell::Map(x) => add(out, name, described("a map", x.names().len())),
        Cell::Value(x) => {
            if let Some(variant) = x.variant() {
                add(out, name.clone(), text(variant.to_string()));
            }
            for (field, cell) in x.field_defs().iter().zip(x.cells()) {
                let name = format!("{name}.{}", field.name.as_str());
                run_argument(name, cell, field.sensitive, folder, out)?;
            }
        }
        Cell::Date(x) => add(out, name, text(date_text(i64::from(*x)))),
        Cell::Datetime(x) => add(out, name, text(datetime_text(x.micros))),
        Cell::CivilDatetime(x) => add(out, name, text(civil_datetime_text(*x))),
        Cell::Table(x) => {
            let settings = Settings::default();
            let value = match x.content_hash(SensitiveMode::Refuse, &settings) {
                Err(_) => RecordedValue::Withheld,
                Ok(hash) => {
                    let folder = folder.join("arguments");
                    std::fs::create_dir_all(&folder).map_err(|e| not_written(&folder, &e))?;
                    let path = folder.join(format!("{number}.r8d"));
                    x.write_file(&path, false).map_err(Refused::Failed)?;
                    let text = path.to_string_lossy();
                    let mut hashes = SessionHashes::default();
                    let read = read_file(&text, Path::new(""), &[], &mut hashes, &mut |_| {});
                    let gone = || std::io::Error::from(io::ErrorKind::NotFound);
                    let (file, _) = read.map_err(|_| not_written(&path, &gone()))?;
                    RecordedValue::Stored {
                        value: Arc::new(file),
                        hash,
                    }
                }
            };
            add(out, name, value);
        }
        cell => {
            let given = Given::One(cell.clone());
            let value = recorded(&given, false, &[name.as_str().into()], &HashSet::new());
            let kind = || RecordedValue::Described {
                kind: cell.noun().to_string(),
            };
            add(out, name, value.map_or_else(kind, |(value, _)| value));
        }
    }
    Ok(())
}

/// Adds the entry `name` of a value without a place.
fn add(out: &mut Vec<RecordedArgument>, name: String, value: RecordedValue) {
    out.push(RecordedArgument {
        name,
        value,
        place: None,
    });
}

fn file_value(
    x: &InputValue,
    source: &[Box<str>],
    is_sensitive: bool,
    steps: &HashSet<&str>,
) -> RecordedValue {
    if is_sensitive {
        return RecordedValue::Withheld;
    }
    if steps.contains(&*source[0]) {
        return RecordedValue::FromStep {
            step: source[0].to_string(),
            result: source.last().expect("a name").to_string(),
            hash: x.digest().to_string(),
        };
    }
    match x {
        InputValue::File(x) => RecordedValue::File { value: x.clone() },
        InputValue::Directory(x) => RecordedValue::Directory { value: x.clone() },
    }
}

impl StepRunner<'_> {
    /// `(step, hashes) -> (record, value)`: runs the programs of the step in a new folder. The
    /// record states how far the step came, whatever ended it.
    ///
    /// The order, each write on the drive before the next: the results, `exits.r8d`, the
    /// record of the step, and the pointer by which a later run finds it. A step that ends
    /// before the pointer runs again.
    pub fn run(
        &self,
        job: &StepJob<'_>,
        hashes: &mut dyn KeptHashes,
    ) -> (StepRecord, Result<Given, StepFailure>) {
        let mut record = blank(self.folder.name(), job.name, StepStatus::Running);
        record.key = job.identity.map(|i| i.key.hex());
        record.started = Some(now());
        record.inputs = job.inputs.clone();
        record.changed_programs = job.changed.clone();
        record.rerun_reason = job.reason.clone();
        record.machine = Some(self.machine.clone());
        let end = self.attempt(job, &mut record, hashes);
        if let Err(failure) = &end {
            failure.end(&mut record, job.name);
        }
        (record, end)
    }

    fn attempt(
        &self,
        job: &StepJob<'_>,
        record: &mut StepRecord,
        hashes: &mut dyn KeptHashes,
    ) -> Result<Given, StepFailure> {
        let folder = self.folder.step(job.position, job.name);
        let folder = folder.map_err(StepFailure::Folder)?;
        record.folder = Some(folder.name());
        for program in &job.programs {
            let checked = until_halt(|| self.check_program(program, hashes));
            checked.unwrap_or(Err(StepFailure::Stopped))?;
        }
        let inputs: Vec<Input<'_>> = job.call.inputs.iter().map(InputValue::as_input).collect();
        let mut linked = folder.link_inputs(&inputs).map_err(StepFailure::Inputs)?;
        if let Some(file) = &job.call.stdin {
            linked.watch(file).map_err(StepFailure::Inputs)?;
        }
        // After the facts are taken, so that no change escapes both.
        let checked = until_halt(|| self.check_inputs(job.call, hashes));
        checked.unwrap_or(Err(StepFailure::Stopped))?;
        let (pipeline, mut held_back) = self.pipeline(job, &folder, &linked.places)?;
        let by_hand = || {
            let place = |i: usize| linked.places[i].clone();
            let (line, is_withheld) = call_line(job.step, job.call, place);
            let folder = std::path::absolute(folder.work()).ok()?;
            Some(Box::new(TerminalLine {
                folder,
                line,
                is_withheld,
            }))
        };
        let outcome = run(&pipeline, self.stop).map_err(StepFailure::Start)?;
        record.elapsed = Some(outcome.elapsed.as_secs_f64());
        let hidden = job.call.commands.iter().map(|c| {
            let arguments = c.arguments.iter().enumerate();
            let hidden = arguments.filter(|(_, a)| matches!(a, ArgumentValue::Text(_, true)));
            hidden.map(|(i, _)| i).collect()
        });
        let hidden: Vec<Vec<usize>> = hidden.collect();
        let env = job.call.commands.iter().map(|c| {
            let set = c.env.iter();
            let set = set.map(|(n, x, s)| (n.to_string(), RecordedValue::of_variable(x, *s)));
            ByName(set.collect())
        });
        let env: Vec<ByName<RecordedValue>> = env.collect();
        let passed = job.step.commands.iter().map(|c| {
            let names = c.pass_env.iter();
            Names(names.map(|n| n.to_string()).collect())
        });
        let passed: Vec<Names> = passed.collect();
        let called: Vec<Called<'_>> = (pipeline.programs.iter().enumerate())
            .map(|(i, program)| Called {
                program,
                digest: job.programs[i].digest,
                sensitive: &hidden[i],
                env: &env[i],
                pass_env: &passed[i],
            })
            .collect();
        record.programs = outcome.records(&called);
        let failure = if let Some(i) = outcome.failed() {
            Some(match (self.is_stopped)() {
                true => StepFailure::Stopped,
                false => StepFailure::Program {
                    name: job.programs[i].name.clone(),
                    place: (i + 1, job.programs.len()),
                    exit: outcome.programs[i].exit,
                    left_processes: outcome.programs[i].left_processes,
                    errors: folder.errors(i),
                    held_back: std::mem::take(&mut held_back[i]).into(),
                    by_hand: by_hand(),
                },
            })
        } else {
            linked.changed().map(|path| StepFailure::InputChanged {
                path: path.to_path_buf(),
                is_started: true,
            })
        };
        let mut results = match failure {
            Some(failure) => Err(failure),
            None => {
                let given = (job.name, &job.step.result, job.identity);
                until_halt(|| self.results(given, &folder, record, hashes))
                    .unwrap_or(Err(StepFailure::Stopped))
            }
        };
        if let Err(StepFailure::Result { by_hand: line, .. }) = &mut results {
            *line = by_hand();
        }
        if let Err(failure) = &results {
            failure.end(record, job.name);
            // Also in place of the file that states the end of the programs alone. The failure
            // of the step stands before one of its record.
            let _ = folder.write_exits(record, self.docs);
        }
        results
    }

    /// `(step, hashes) -> (record, value and messages)`: writes the table of the step to its file
    /// in a new folder, and keeps the file as [`StepRunner::run()`] keeps that of a program.
    pub fn write(
        &self,
        job: WriteJob<'_>,
        hashes: &mut dyn KeptHashes,
    ) -> (StepRecord, Result<(Given, Notes), StepFailure>) {
        let mut record = StepRecord {
            key: job.identity.map(|i| i.key.hex()),
            started: Some(now()),
            inputs: job.inputs,
            rerun_reason: job.reason,
            machine: Some(self.machine.clone()),
            ..blank(self.folder.name(), job.name, StepStatus::Running)
        };
        let mut attempt = || {
            let folder = self.folder.step(job.position, job.name);
            let folder = folder.map_err(StepFailure::Folder)?;
            record.folder = Some(folder.name());
            let (path, start) = (folder.work().join(&*job.output.name), Instant::now());
            let written = until_halt(|| write_to(job.call, job.values, self.docs, &path));
            let failed = |error| StepFailure::Function {
                name: WRITE_TABLE,
                error,
            };
            let notes = written.ok_or(StepFailure::Stopped)?.map_err(failed)?;
            record.elapsed = Some(start.elapsed().as_secs_f64());
            let result = ProgramResult::Written(job.output.clone());
            let given = (job.name, &result, job.identity);
            let kept = until_halt(|| self.results(given, &folder, &mut record, hashes));
            Ok((kept.unwrap_or(Err(StepFailure::Stopped))?, notes))
        };
        let end: Result<_, StepFailure> = attempt();
        if let Err(failure) = &end {
            failure.end(&mut record, job.name);
        }
        (record, end)
    }

    /// Refuses an input whose contents are other than those that the key of the step holds.
    fn check_inputs(
        &self,
        call: &StepCall<'_>,
        hashes: &mut dyn KeptHashes,
    ) -> Result<(), StepFailure> {
        let stdin = call.stdin.iter().cloned().map(InputValue::File);
        for input in call.inputs.iter().cloned().chain(stdin) {
            let checked = match &input {
                InputValue::File(x) => check_file(x, hashes, &mut |_| {}),
                InputValue::Directory(x) => check_directory(x, hashes, &mut |_| {}),
            };
            checked.map_err(StepFailure::of_input)?;
        }
        Ok(())
    }

    /// Refuses a program whose file is another than that of the plan.
    fn check_program(
        &self,
        program: &FoundProgram,
        hashes: &mut dyn KeptHashes,
    ) -> Result<(), StepFailure> {
        let path = program.path.to_string_lossy();
        let found = read_file(&path, Path::new(""), &[], hashes, &mut |_| {});
        match found.is_ok_and(|(x, _)| x.contents().digest == program.digest) {
            true => Ok(()),
            false => Err(StepFailure::ProgramChanged(program.path.clone())),
        }
    }

    /// The programs with what each gets, and the names of the caller's variables that it does
    /// not get. `places` holds the path of each input.
    fn pipeline(
        &self,
        job: &StepJob<'_>,
        folder: &StepFolder,
        places: &[String],
    ) -> Result<(Pipeline, Vec<Vec<OsString>>), StepFailure> {
        let mut programs = Vec::with_capacity(job.programs.len());
        let mut held_back = Vec::with_capacity(job.programs.len());
        for (i, command) in job.step.commands.iter().enumerate() {
            let given = &job.call.commands[i];
            let set: Vec<(OsString, OsString)> = (given.env.iter())
                .map(|(n, x, _)| (n.into(), x.into()))
                .collect();
            let passed: Vec<OsString> = command.pass_env.iter().map(|n| (&**n).into()).collect();
            let environment = Environment::new(self.environment.iter().cloned(), &set, &passed);
            let arguments = given.arguments.iter().map(|a| match a {
                ArgumentValue::Text(x, _) => x.into(),
                ArgumentValue::Input(i) => (&places[*i]).into(),
            });
            let environment = environment.map_err(|unset| StepFailure::Variable {
                program: command.program.to_string(),
                unset,
            })?;
            programs.push(Program {
                path: job.programs[i].path.clone(),
                name: (&*command.program).into(),
                arguments: arguments.collect(),
                environment: environment.given,
                errors: folder.errors(i),
            });
            held_back.push(environment.held_back);
        }
        let stdin = job.call.stdin.as_ref();
        let pipeline = Pipeline {
            programs,
            directory: folder.work(),
            input: stdin.and_then(|x| x.path()).map(PathBuf::from),
            output: match &job.step.result {
                ProgramResult::Printed(o) => folder.work().join(&*o.name),
                _ => folder.output(),
            },
        };
        Ok((pipeline, held_back))
    }

    /// The value of the step of this name, result, and identity, from the files in `folder`.
    fn results(
        &self,
        (step, result, identity): (&Name, &ProgramResult, Option<StepIdentity>),
        folder: &StepFolder,
        record: &mut StepRecord,
        hashes: &mut dyn KeptHashes,
    ) -> Result<Given, StepFailure> {
        let outputs: Vec<(&str, &Output)> = match result {
            ProgramResult::Written(o) | ProgramResult::Printed(o) => vec![(step.as_str(), o)],
            ProgramResult::Several(outputs) => {
                outputs.iter().map(|(n, o)| (n.as_str(), o)).collect()
            }
        };
        let work = folder.work();
        let mut paths = Vec::new();
        for (name, output) in &outputs {
            let path = work.join(&*output.name);
            for ending in endings(output) {
                let beside = secondary_name(&output.name, ending);
                paths.push((*name, work.join(beside)));
            }
            paths.push((*name, path));
        }
        // A result that is not there has the words of a read, which name it.
        for (_, output) in &outputs {
            let path = work.join(&*output.name);
            if std::fs::metadata(&path).is_err() {
                self.read(output, &path, hashes)?;
            }
        }
        let present = paths.iter().filter(|(_, p)| p.exists());
        let files = ResultFiles::of(present.map(|(n, p)| (*n, &**p)));
        let files = files.map_err(StepFailure::Drive)?;
        files.flush().map_err(StepFailure::Drive)?;
        record.written = files.written(folder.path()).map_err(StepFailure::Drive)?;
        let written = folder.write_exits(record, self.docs);
        written.map_err(StepFailure::Record)?;
        files.protect().map_err(StepFailure::Drive)?;
        self.settle(files.settles_in().map_err(StepFailure::Drive)?)?;
        let mut cells = Vec::with_capacity(outputs.len());
        for (name, output) in &outputs {
            let cell = self.read(output, &work.join(&*output.name), hashes)?;
            self.check(name, &cell, &output.ty)?;
            let input = InputValue::of(&cell).pop().expect("a file or a directory");
            record.results.push(RecordedResult {
                name: name.to_string(),
                hash: Some(input.digest().to_string()),
                value: match input {
                    InputValue::File(value) => RecordedValue::File { value },
                    InputValue::Directory(value) => RecordedValue::Directory { value },
                },
            });
            cells.push(cell);
        }
        record.status = StepStatus::Completed;
        record.ended = Some(now());
        let complete = folder.complete(record, self.docs);
        complete.map_err(StepFailure::Record)?;
        if let Some(i) = identity {
            let (key, programs) = (i.key.hex(), i.programs.hex());
            let pointed = self.folder.point_to(folder, &key, &programs, self.docs);
            pointed.map_err(StepFailure::Record)?;
        }
        Ok(match result {
            ProgramResult::Several(outputs) => {
                let names = outputs.iter().map(|(n, _)| n.clone());
                Given::Several(names.zip(cells).collect())
            }
            _ => Given::One(cells.remove(0)),
        })
    }

    /// The file or the directory `path` that the step wrote as `output`.
    fn read(
        &self,
        output: &Output,
        path: &Path,
        hashes: &mut dyn KeptHashes,
    ) -> Result<Cell, StepFailure> {
        let text = path.to_string_lossy();
        let none = Path::new("");
        let read = match &output.ty {
            FieldType::Directory { .. } => read_directory(&text, none, hashes, &mut |_| {})
                .map(|(x, _)| Cell::Directory(Arc::new(x))),
            _ => read_file(&text, none, endings(output), hashes, &mut |_| {})
                .map(|(x, _)| Cell::File(Arc::new(x))),
        };
        read.map_err(|state| StepFailure::Result {
            path: path.to_path_buf(),
            state: Box::new(state),
            by_hand: None,
        })
    }

    /// Refuses a result that is not of its type, such as a file of another format.
    fn check(&self, name: &str, cell: &Cell, ty: &FieldType) -> Result<(), StepFailure> {
        let view = OwnedView::of(cell);
        let mut cache = Default::default();
        let options = Options::default();
        let checked = check_argument_access(view, name, ty, self.docs, &mut cache, options);
        match checked.errors.is_empty() {
            true => Ok(()),
            false => Err(StepFailure::Type(checked.errors)),
        }
    }

    /// Waits until a read of the results keeps their hashes, or until the run is stopped.
    fn settle(&self, time: Duration) -> Result<(), StepFailure> {
        let end = Instant::now() + time;
        while !(self.is_stopped)() {
            let left = end.saturating_duration_since(Instant::now());
            if left.is_zero() {
                return Ok(());
            }
            std::thread::sleep(left.min(LOOK));
        }
        Err(StepFailure::Stopped)
    }
}

/// The endings of the secondary files that the type of `output` requires.
fn endings(output: &Output) -> &[Box<str>] {
    match &output.ty {
        FieldType::File {
            secondary_files, ..
        } => secondary_files,
        _ => &[],
    }
}

#[cfg(test)]
mod tests;
