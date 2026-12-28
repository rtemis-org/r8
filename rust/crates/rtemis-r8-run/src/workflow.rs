//! The run of a workflow: its steps one after another, on a thread of its own.
//!
//! [`PreparedRun::start()`] makes the folder of the run and starts the thread, which starts
//! the programs, waits for them, hashes, and writes every record. It calls no code of the
//! host: the host asks for each event by [`Run::next()`], so that its own errors never cross
//! the frames of the loop. [`run_to_end()`] does so for a host without such errors.

use std::cell::{OnceCell, RefCell};
use std::collections::HashSet;
use std::ffi::OsString;
use std::io;
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::mpsc::{Receiver, RecvTimeoutError, Sender, channel};
use std::thread::JoinHandle;
use std::time::Duration;

use rtemis_r8::compiled::Snapshot;
use rtemis_r8::consent::OnCodeChange;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::identity::{workflow_digest, workflow_hash, workflow_preimage};
use rtemis_r8::ir::{Action, WorkflowDef};
use rtemis_r8::name::Name;
use rtemis_r8::problem::{Neutral, Syntax};
use rtemis_r8::progress;
use rtemis_r8::r8d::R8dError;
use rtemis_r8::table::owned::Error;
use rtemis_r8::value::workflow_run::{
    ByName, RecordedResult, RerunReason, RunConsent, RunFailure, RunMachine, RunStatus, StepRecord,
    StepStatus, WorkflowRun,
};
use rtemis_r8::value::{Cell, Refused};
use rtemis_r8_io::KeptHashes;
use rtemis_r8_io::records::FileState;

use crate::environment::Environment;
use crate::folder::RunFolder;
use crate::prepare::{
    ChangedStep, FoundProgram, PrepareError, PreparedRun, PreparedStep, Preparing, StepFault,
    StepPlan, WorkflowCall,
};
use crate::record::{this_machine, this_process};
use crate::rerun::{RerunStep, earlier_run, rerun_reason};
use crate::run::Stop;
use crate::signals::{self, SignalHold};
use crate::step::{
    LOOK, StepFailure, StepJob, StepRunner, blank, now, recorded, recorded_arguments, run_arguments,
};
use crate::values::{Given, Side, Values};

/// What a run states as it goes on.
#[derive(Debug)]
#[non_exhaustive]
pub enum Event {
    /// A step starts its programs.
    StepStarted {
        /// The step.
        step: Name,
        /// Its position in the workflow, from 0.
        position: usize,
        /// Why it runs, where an earlier run of the workflow with the same arguments had
        /// completed it. [`RerunReason::text()`] words it.
        reason: Option<RerunReason>,
    },
    /// A step has ended: it ran, its results are those of an earlier run, or a condition left
    /// it out.
    StepEnded(Box<StepRecord>),
    /// The run has ended. No event follows.
    Ended(Box<RunEnd>),
}

/// The end of a run.
pub struct RunEnd {
    /// The value of the last step, or why the run has none.
    pub result: Result<RunValue, RunError>,
    /// The record of the run, as its folder holds it.
    pub record: WorkflowRun,
    /// The hashes that the run was started with, with those of the files that it read.
    pub hashes: Box<dyn KeptHashes + Send>,
}

impl std::fmt::Debug for RunEnd {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut out = f.debug_struct("RunEnd");
        out.field("result", &self.result);
        out.field("record", &self.record).finish_non_exhaustive()
    }
}

/// The value of a workflow, which is that of its last step.
#[derive(Debug, Clone)]
pub enum RunValue {
    /// One value.
    One(Cell),
    /// The results of the step by their names.
    Several(Vec<(Name, Cell)>),
    /// None: a condition left the step out.
    Absent,
}

/// The refusal of a run, which gives its caller the hashes back.
pub struct StartRefused {
    /// Why the run did not start.
    pub fault: StartFault,
    /// The hashes that the call gave.
    pub hashes: Box<dyn KeptHashes + Send>,
}

impl std::fmt::Debug for StartRefused {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut out = f.debug_struct("StartRefused");
        out.field("fault", &self.fault).finish_non_exhaustive()
    }
}

/// Why a run did not start.
#[derive(Debug)]
pub enum StartFault {
    /// The run can start programs, and the call holds no consent to them.
    NotAllowed,
    /// A program has changed since it gave a result that the run could take, and the call holds
    /// no answer to it.
    ChangeNotAnswered,
    /// The system does not state the machine or the process, which a record holds, or gives no
    /// thread.
    System(io::Error),
    /// The folder of the run or its first record is not written.
    Record(Error),
}

/// Why a run ended without a value.
#[derive(Debug)]
pub enum RunError {
    /// What a step needs has changed since the plan of the run.
    Plan(PrepareError),
    /// A step that started has no value.
    Step {
        /// The step.
        step: Name,
        /// The cause.
        failure: StepFailure,
    },
    /// The last record of the run is not written.
    Record(Error),
}

impl RunError {
    /// `(error, syntax) -> record`: the error as the core words it.
    pub fn diagnostic(&self, s: &dyn Syntax) -> Diagnostic {
        match self {
            RunError::Plan(e) => e.diagnostic(s),
            RunError::Step { step, failure } => failure.diagnostic(step, s),
            RunError::Record(e) => e.diagnostic(s),
        }
    }

    fn recorded(&self) -> RunFailure {
        let x = self.diagnostic(&Neutral);
        RunFailure {
            code: x.code,
            message: x.headline,
        }
    }

    fn is_stop(&self) -> bool {
        let RunError::Step { failure, .. } = self else {
            return false;
        };
        matches!(failure, StepFailure::Stopped)
    }
}

/// A run that goes on in its own thread. A value that is dropped before the end stops the
/// run at once, and waits for its last record.
#[derive(Debug)]
pub struct Run {
    folder: PathBuf,
    stop: Arc<Stop>,
    events: Receiver<Event>,
    thread: Option<JoinHandle<()>>,
}

impl Run {
    /// The path of the run's folder.
    pub fn folder(&self) -> &Path {
        &self.folder
    }

    /// The request by which the host ends the run: [`Stop::ask()`] gives the programs a
    /// grace, and [`Stop::kill()`] none. The run then ends by [`Event::Ended`].
    pub fn stop(&self) -> &Arc<Stop> {
        &self.stop
    }

    /// `(run, time) -> event`: the next event, once there is one; `None` where none came
    /// within `wait`, and after [`Event::Ended`].
    pub fn next(&mut self, wait: Duration) -> Option<Event> {
        match self.events.recv_timeout(wait) {
            Ok(event) => Some(event),
            Err(RecvTimeoutError::Timeout) => None,
            Err(RecvTimeoutError::Disconnected) => {
                // An error in the loop itself goes on in the host's thread.
                if let Some(Err(panic)) = self.thread.take().map(JoinHandle::join) {
                    resume_unwind(panic);
                }
                None
            }
        }
    }
}

impl Drop for Run {
    fn drop(&mut self) {
        if let Some(thread) = self.thread.take() {
            self.stop.kill();
            let _ = thread.join();
        }
    }
}

/// `(run, each, is_interrupted) -> end`: takes the events of the run until its end, and gives
/// each to `each`. Where `is_interrupted` states an interrupt of the user, the first one asks
/// the programs to end, and a second one ends them at once.
pub fn run_to_end(
    mut run: Run,
    each: &mut dyn FnMut(&Event),
    is_interrupted: &mut dyn FnMut() -> bool,
) -> Box<RunEnd> {
    loop {
        if is_interrupted() {
            match run.stop.is_asked() {
                true => run.stop.kill(),
                false => run.stop.ask(),
            }
        }
        match run.next(LOOK) {
            Some(Event::Ended(end)) => return end,
            Some(event) => each(&event),
            None => {}
        }
    }
}

/// What the thread needs of the call, all of it its own.
struct Work {
    def: WorkflowDef,
    docs: Arc<Snapshot>,
    runs: PathBuf,
    rerun_all: bool,
    on_code_change: OnCodeChange,
    directory: PathBuf,
    environment: Vec<(OsString, OsString)>,
    programs: Vec<FoundProgram>,
    values: Values,
    folder: RunFolder,
    machine: RunMachine,
    record: WorkflowRun,
    stop: Arc<Stop>,
    events: Sender<Event>,
}

impl PreparedRun<'_> {
    /// `(plan, consent, answer, hashes) -> run`: makes the folder of the run with its first record,
    /// and starts the steps in a thread of their own.
    ///
    /// `consent` is what allowed the programs of [`PreparedRun::request()`]; a run that can
    /// start one is refused without it. Each program is compared again with the file that the
    /// request states before a step starts it.
    ///
    /// `on_code_change` is the user's answer to the changed programs of the request, without
    /// which a run that has one is refused. It holds for each step of the run, also for one
    /// whose inputs are known only once the steps before it have run. Where nobody was asked,
    /// such a step runs again, and its record states the programs that have changed
    /// ([`StepRecord::changed_programs`]).
    ///
    /// A step whose results an earlier run holds takes them, also where its inputs are known
    /// only once the steps before it have run. The signals SIGTERM and SIGHUP wait from here
    /// to the last record of the run ([`SignalHold`]), and end the step that runs.
    pub fn start(
        self,
        consent: Option<RunConsent>,
        on_code_change: Option<OnCodeChange>,
        hashes: Box<dyn KeptHashes + Send>,
    ) -> Result<Run, StartRefused> {
        let hold = SignalHold::new();
        let (events, received) = channel();
        let work = match self.work(consent, on_code_change, events) {
            Ok(work) => work,
            Err(fault) => return Err(StartRefused { fault, hashes }),
        };
        let (folder, stop) = (work.folder.path().to_path_buf(), work.stop.clone());
        // The thread takes the work once it runs, so that a system without a thread for it
        // leaves the work here.
        let (give, take) = channel::<(Work, Box<dyn KeptHashes + Send>, SignalHold)>();
        let thread = std::thread::Builder::new().name("r8 workflow".into());
        let thread = thread.spawn(move || {
            if let Ok((work, hashes, hold)) = take.recv() {
                work.run(hashes, hold);
            }
        });
        match thread {
            Ok(thread) => {
                let _ = give.send((work, hashes, hold));
                Ok(Run {
                    folder,
                    stop,
                    events: received,
                    thread: Some(thread),
                })
            }
            Err(e) => {
                let mut record = work.record;
                record.status = RunStatus::Failed;
                let _ = work.folder.write(&record, &work.docs);
                let fault = StartFault::System(e);
                Err(StartRefused { fault, hashes })
            }
        }
    }

    /// Makes the folder of the run with its first record, for the thread that runs the steps.
    fn work(
        self,
        consent: Option<RunConsent>,
        on_code_change: Option<OnCodeChange>,
        events: Sender<Event>,
    ) -> Result<Work, StartFault> {
        if consent.is_none() && !self.programs.is_empty() {
            return Err(StartFault::NotAllowed);
        }
        let is_changed = |s: &PreparedStep<'_>| matches!(s.plan, StepPlan::Changed(..));
        if on_code_change.is_none() && self.steps.iter().any(is_changed) {
            return Err(StartFault::ChangeNotAnswered);
        }
        let (call, started) = (self.call, now());
        let machine = this_machine().map_err(StartFault::System)?;
        let process = this_process().map_err(StartFault::System)?;
        let zone = call.zone.as_ref();
        let civil = zone.and_then(|z| z.civil(started.0).ok());
        let steps = &call.def.steps;
        let folder = RunFolder::create(
            call.runs,
            &call.def.name,
            civil.unwrap_or(started.0),
            steps.len(),
        );
        let folder = folder.map_err(|e| {
            let why = R8dError::NotWritten(e.to_string());
            StartFault::Record(Error::not_written(why, call.runs))
        })?;
        let refused = |e| StartFault::Record(unwritten(&folder.record(), e));
        let given = Environment::new(call.environment.iter().cloned(), &[], &[]);
        let given = given.expect("no variable is passed by name").given;
        let text = |x: OsString| x.to_string_lossy().into_owned();
        let arguments = run_arguments(call.def, &call.arguments, folder.path());
        let record = WorkflowRun {
            name: folder.name(),
            status: RunStatus::Running,
            r8_version: env!("CARGO_PKG_VERSION").to_string(),
            started,
            ended: None,
            workflow: call.name.to_string(),
            digest: workflow_digest(call.def).hex(),
            hash: workflow_hash(call.def).hex(),
            declaration: workflow_preimage(call.def).into(),
            script: call.script,
            arguments: arguments.map_err(refused)?,
            consent,
            process,
            environment: ByName(given.into_iter().map(|(n, x)| (text(n), text(x))).collect()),
            steps: Vec::new(),
            failure: None,
        };
        let written = folder.write(&record, &call.docs);
        written.map_err(refused)?;
        Ok(Work {
            def: call.def.clone(),
            docs: call.docs,
            runs: call.runs.to_path_buf(),
            rerun_all: call.rerun_all,
            on_code_change: on_code_change.unwrap_or(OnCodeChange::Rerun),
            directory: call.directory.to_path_buf(),
            environment: call.environment,
            programs: self.programs,
            values: self.values,
            folder,
            machine,
            record,
            stop: Arc::new(Stop::default()),
            events,
        })
    }
}

impl Work {
    /// The body of the thread.
    fn run(mut self, mut hashes: Box<dyn KeptHashes + Send>, hold: SignalHold) {
        HALTED_BY.set(Some(self.stop.clone()));
        let mut result = self.steps(&mut *hashes);
        self.record.ended = Some(now());
        self.record.status = match &result {
            Ok(_) => RunStatus::Completed,
            Err(e) if e.is_stop() => RunStatus::Aborted,
            Err(_) => RunStatus::Failed,
        };
        self.record.failure = result.as_ref().err().map(RunError::recorded);
        let written = self.folder.write(&self.record, &self.docs);
        if let (Ok(_), Err(e)) = (&result, written) {
            result = Err(RunError::Record(unwritten(&self.folder.record(), e)));
        }
        // A signal that has arrived takes its effect here, after the last record.
        drop(hold);
        // A host that has dropped the run reads no event.
        let _ = self.events.send(Event::Ended(Box::new(RunEnd {
            result,
            record: self.record,
            hashes,
        })));
    }

    /// Runs the steps in order, up to the first that fails, and records each of them.
    fn steps(&mut self, hashes: &mut dyn KeptHashes) -> Result<RunValue, RunError> {
        let call = WorkflowCall {
            name: rtemis_r8::name::QualifiedName::parse(&self.record.workflow).expect("a name"),
            def: &self.def,
            arguments: Vec::new(),
            script: None,
            runs: &self.runs,
            directory: &self.directory,
            environment: std::mem::take(&mut self.environment),
            docs: self.docs.clone(),
            rerun_all: self.rerun_all,
            zone: None,
        };
        let names: HashSet<&str> = self.def.steps.iter().map(|s| s.name.as_str()).collect();
        let stop = &self.stop;
        let is_stopped = || stop.is_asked() || signals::has_arrived();
        let runner = StepRunner {
            folder: &self.folder,
            docs: &self.docs,
            environment: &call.environment,
            machine: &self.machine,
            stop,
            is_stopped: &is_stopped,
        };
        let mut no_report = |_| {};
        let mut plan = Preparing {
            call: &call,
            programs: std::mem::take(&mut self.programs),
            values: std::mem::take(&mut self.values),
            hashes,
            report: &mut no_report,
            on_code_change: Some(self.on_code_change),
        };
        // Read once a step runs.
        let earlier = OnceCell::new();
        let started = self.record.clone();
        let why = |step: &RerunStep<'_>| {
            if self.rerun_all {
                return None;
            }
            let read = || earlier_run(&self.runs, &started, &self.docs);
            let earlier = earlier.get_or_init(read).as_ref();
            rerun_reason(step, &started, earlier, &self.runs, &self.docs)
        };
        let mut last = RunValue::Absent;
        let mut error = None;
        for (position, step) in self.def.steps.iter().enumerate() {
            let run = self.folder.name();
            if error.is_some() {
                (self.record.steps).push(blank(run, &step.name, StepStatus::Pending));
                continue;
            }
            let events = &self.events;
            let start = |reason| {
                let step = step.name.clone();
                let _ = events.send(Event::StepStarted {
                    step,
                    position,
                    reason,
                });
            };
            let (record, end) = plan.run_step(&runner, position, step, &names, &why, &start);
            match end {
                Ok(given) => {
                    last = match given {
                        Given::One(x) => RunValue::One(x),
                        Given::Several(x) => RunValue::Several(x),
                        Given::Absent | Given::Later => RunValue::Absent,
                    }
                }
                Err(e) => error = Some(e),
            }
            let _ = events.send(Event::StepEnded(Box::new(record.clone())));
            self.record.steps.push(record);
        }
        error.map_or(Ok(last), Err)
    }
}

impl<'a> Preparing<'_, 'a> {
    /// `(step, start) -> (record, value)`: the value of a step whose inputs are known: that of
    /// an earlier run, that of an earlier step, or that of its programs, before which `start`
    /// is called with the reason that `why` gives.
    fn run_step(
        &mut self,
        runner: &StepRunner<'_>,
        position: usize,
        step: &'a rtemis_r8::ir::Step,
        steps: &HashSet<&str>,
        why: &dyn Fn(&RerunStep<'_>) -> Option<RerunReason>,
        start: &dyn Fn(Option<RerunReason>),
    ) -> (StepRecord, Result<Given, RunError>) {
        let run = runner.folder.name();
        let name = &step.name;
        let failed = |mut record: StepRecord, error: RunError| {
            record.status = match error.is_stop() {
                true => StepStatus::Aborted,
                false => StepStatus::Failed,
            };
            record.failure = Some(error.recorded());
            (record, Err(error))
        };
        let of_step = |failure| RunError::Step {
            step: name.clone(),
            failure,
        };
        let of_plan = |fault: StepFault| {
            RunError::Plan(PrepareError {
                step: name.clone(),
                fault,
            })
        };
        let new = |status| blank(run.clone(), name, status);
        let planned = match (runner.is_stopped)() {
            true => None,
            false => until_halt(|| self.step(&step.value)),
        };
        let (mut held, programs, plan) = match planned {
            Some(Ok(x)) => x,
            Some(Err(StepFault::File(state))) if matches!(*state, FileState::Changed { .. }) => {
                let error = of_step(StepFailure::of_input(*state));
                return failed(new(StepStatus::Failed), error);
            }
            Some(Err(fault)) => return failed(new(StepStatus::Failed), of_plan(fault)),
            None => return failed(new(StepStatus::Aborted), of_step(StepFailure::Stopped)),
        };
        let (plan, changed) = match plan {
            StepPlan::Changed(identity, changed) => {
                let ChangedStep { kept, programs } = *changed;
                let plan = match self.on_code_change {
                    Some(OnCodeChange::Keep) => StepPlan::Reuse(identity, Box::new(kept)),
                    _ => StepPlan::Run(Some(identity)),
                };
                (plan, programs)
            }
            plan => (plan, Vec::new()),
        };
        let mut record = match plan {
            StepPlan::NoProgram => {
                let value = recorded(&held.given, held.sensitive, &[name.as_str().into()], steps);
                let mut record = new(match held.given {
                    Given::Absent => StepStatus::Skipped,
                    _ => StepStatus::Completed,
                });
                record
                    .results
                    .extend(value.map(|(value, hash)| RecordedResult {
                        name: name.to_string(),
                        value,
                        hash,
                    }));
                record
            }
            StepPlan::Reuse(identity, kept) => {
                // The link is for a person who opens the folder; no reader needs it.
                if let Some(folder) = &kept.folder {
                    let _ = runner.folder.link_kept(position, name, &kept.run, folder);
                }
                let status = match changed.is_empty() {
                    true => StepStatus::Reused,
                    false => StepStatus::Kept,
                };
                StepRecord {
                    key: Some(identity.key.hex()),
                    reused_from: Some(kept.run),
                    folder: kept.folder,
                    changed_programs: changed,
                    results: kept.results,
                    ..new(status)
                }
            }
            StepPlan::Undecided | StepPlan::Changed(..) => {
                unreachable!("each step before this one has a value, and a change its answer")
            }
            StepPlan::Run(identity) => {
                let side = self.values.side(&step.value, &*self.call.docs);
                let Ok(Side::Action(Action::Program(step))) = side else {
                    unreachable!("the plan starts the programs of this side");
                };
                let call = match self.values.call(step) {
                    Ok(call) => call.expect("each step before this one has a value"),
                    Err(path) => {
                        let error = of_plan(StepFault::Absent(path));
                        return failed(new(StepStatus::Failed), error);
                    }
                };
                let inputs = recorded_arguments(step, &call, &self.values, steps);
                let mut names: Vec<String> = Vec::new();
                for (_, at) in &programs {
                    let name = &self.programs[*at].name;
                    if !names.contains(name) {
                        names.push(name.clone());
                    }
                }
                let reason = identity.and_then(|i| {
                    why(&RerunStep {
                        name: name.as_str(),
                        key: &i.key.hex(),
                        programs: names,
                        inputs: &inputs,
                        changed: &changed,
                    })
                });
                let job = StepJob {
                    name,
                    position,
                    step,
                    call: &call,
                    programs: programs.iter().map(|(_, i)| &self.programs[*i]).collect(),
                    identity,
                    changed,
                    reason: reason.clone(),
                    inputs,
                };
                start(reason);
                let (record, end) = runner.run(&job, self.hashes);
                match end {
                    Ok(given) => held.given = given,
                    Err(failure) => return (record, Err(of_step(failure))),
                }
                record
            }
        };
        if record.ended.is_none() {
            record.ended = Some(now());
        }
        let given = held.given.clone();
        self.values.set(name, held);
        (record, Ok(given))
    }
}

/// The error of the record at `path`, which the system or the type of a member refuses.
fn unwritten(path: &Path, e: Refused) -> Error {
    match e {
        Refused::Failed(e) => e,
        Refused::Invalid(problems) => {
            let problems: Vec<String> = problems.into_iter().map(|p| p.message).collect();
            Error::not_written(R8dError::NotWritten(problems.join("; ")), path)
        }
    }
}

thread_local! {
    /// The request that ends the hashing of this thread.
    static HALTED_BY: RefCell<Option<Arc<Stop>>> = const { RefCell::new(None) };
}

/// What the hook of a run's thread unwinds with.
struct Halt;

/// The hook of the hashing: ends it by unwinding once the run is to stop.
fn halt() {
    let is_asked = HALTED_BY.with_borrow(|s| s.as_ref().is_some_and(|s| s.is_asked()));
    if is_asked || signals::has_arrived() {
        // No message of a panic is written.
        resume_unwind(Box::new(Halt));
    }
}

/// `work -> value`: what `work` gives, or `None` where a stop of the run ended it. Any other
/// panic goes on.
///
/// The hook stands for `work` alone: [`crate::run()`] calls the hook as well, while its
/// programs run, and ends them by the stop itself, with a record of how each ended.
pub(crate) fn until_halt<T>(work: impl FnOnce() -> T) -> Option<T> {
    let earlier = progress::set_hook(Some(halt));
    // What `work` changed is a record that states how far it came, and kept hashes, each of
    // which is whole.
    let done = catch_unwind(AssertUnwindSafe(work));
    progress::set_hook(earlier);
    match done {
        Ok(x) => Some(x),
        Err(panic) if panic.is::<Halt>() => None,
        Err(panic) => resume_unwind(panic),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicU32, Ordering};

    #[test]
    fn a_stop_ends_a_hash_and_leaves_the_earlier_hook() {
        static CALLS: AtomicU32 = AtomicU32::new(0);
        progress::set_hook(Some(|| {
            CALLS.fetch_add(1, Ordering::Relaxed);
        }));
        let stop = Arc::new(Stop::default());
        HALTED_BY.set(Some(stop.clone()));
        let walk = || {
            for _ in 0..progress::TICKS {
                progress::tick();
            }
            1
        };
        assert_eq!(until_halt(walk), Some(1));
        stop.ask();
        std::thread::sleep(2 * progress::HOOK_GAP);
        assert_eq!(until_halt(walk), None);
        // Another panic goes on.
        let other = catch_unwind(|| until_halt(|| resume_unwind(Box::new(1_i32))));
        assert!(other.expect_err("a panic").is::<i32>());
        assert_eq!(CALLS.load(Ordering::Relaxed), 0);
        std::thread::sleep(2 * progress::HOOK_GAP);
        walk();
        assert_eq!(CALLS.load(Ordering::Relaxed), 1);
    }
}
