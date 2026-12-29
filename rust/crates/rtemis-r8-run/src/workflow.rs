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
use std::time::{Duration, Instant};

use rtemis_r8::compiled::Snapshot;
use rtemis_r8::consent::OnCodeChange;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::hash::SensitiveMode;
use rtemis_r8::identity::step::programs_hash;
use rtemis_r8::identity::{workflow_digest, workflow_hash, workflow_preimage};
use rtemis_r8::ir::{Action, Branch, Step, StepCall, StepValue, WorkflowDef};
use rtemis_r8::name::Name;
use rtemis_r8::problem::{Neutral, Syntax};
use rtemis_r8::progress;
use rtemis_r8::r8d::R8dError;
use rtemis_r8::rules;
use rtemis_r8::table::owned::{Error, Notes, Settings};
use rtemis_r8::value::workflow_run::{
    ByName, RecordedResult, RerunReason, RunConsent, RunFailure, RunMachine, RunStatus, StepRecord,
    StepStatus, WorkflowRun,
};
use rtemis_r8::value::{Cell, Refused};
use rtemis_r8_io::KeptHashes;
use rtemis_r8_io::records::FileState;

use crate::calls::{
    WRITE_TABLE, action_reads, is_write, output_of, sources, table_function, table_of,
};
use crate::environment::Environment;
use crate::folder::{RunFolder, computed_in};
use crate::prepare::{
    ChangedStep, FoundProgram, PrepareError, PreparedRun, PreparedStep, Preparing, StepFault,
    StepPlan, WorkflowCall,
};
use crate::record::{this_machine, this_process};
use crate::rerun::{RerunStep, earlier_run, rerun_reason};
use crate::run::Stop;
use crate::signals::{self, SignalHold};
use crate::step::{
    LOOK, StepFailure, StepJob, StepRunner, WriteJob, blank, now, recorded, recorded_arguments,
    recorded_sources, run_arguments,
};
use crate::values::{Given, Held, Side, Values};

/// What a run states as it goes on.
#[derive(Debug)]
#[non_exhaustive]
pub enum Event {
    /// A step starts its programs or calls its function.
    StepStarted {
        /// The step.
        step: Name,
        /// Its position in the workflow, from 0.
        position: usize,
        /// Why it runs, where an earlier run of the workflow with the same arguments had
        /// completed it. [`RerunReason::text()`] words it.
        reason: Option<RerunReason>,
    },
    /// The function that a step calls states what it did beside its table, which
    /// [`Notes::diagnostics()`] words.
    StepNoted {
        /// The step.
        step: Name,
        /// The facts.
        notes: Box<Notes>,
    },
    /// A step has ended: it ran, its results are those of an earlier run, a condition left it
    /// out, or no step that ran reads the table of the function that it calls. A step that calls
    /// a function ends once a step that runs reads its table, so that steps can end in another
    /// order than they stand in.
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

    /// Writes this end of its step into the step's record.
    fn end(&self, record: &mut StepRecord) {
        record.status = match self.is_stop() {
            true => StepStatus::Aborted,
            false => StepStatus::Failed,
        };
        record.failure = Some(self.recorded());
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
    settings: Vec<(String, String)>,
    build: Option<String>,
    hash_tables: bool,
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
            r8_build: call.build.map(str::to_string),
            settings: ByName(self.settings.clone()),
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
            settings: self.settings,
            build: call.build.map(str::to_string),
            hash_tables: call.hash_tables,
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
            build: self.build.as_deref(),
            hash_tables: self.hash_tables,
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
            settings: std::mem::take(&mut self.settings),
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
        let events = &self.events;
        let tell = |event| {
            let _ = events.send(event);
        };
        let steps = &self.def.steps;
        let pending = |s: &Step| blank(self.folder.name(), &s.name, StepStatus::Pending);
        let mut records: Vec<StepRecord> = steps.iter().map(pending).collect();
        let mut run = || {
            for (position, step) in steps.iter().enumerate() {
                // What the condition reads first, since it decides what else the step reads.
                let reads = condition_reads(&step.value);
                plan.compute_steps(&runner, steps, &names, reads, &mut records, &tell)?;
                let reads = plan.values.reads_now(&step.value, &*call.docs);
                plan.compute_steps(&runner, steps, &names, reads, &mut records, &tell)?;
                let reads = plan.reads_of_write(&step.value);
                plan.compute_steps(&runner, steps, &names, reads, &mut records, &tell)?;
                let start = |reason| {
                    tell(Event::StepStarted {
                        step: step.name.clone(),
                        position,
                        reason,
                    });
                };
                let (record, end) =
                    plan.run_step(&runner, position, step, &names, &why, &start, &tell);
                // A step that a later one may still have computed has not ended.
                if record.status != StepStatus::NotComputed {
                    tell(Event::StepEnded(Box::new(record.clone())));
                }
                records[position] = record;
                end?;
            }
            // The value of the run, and each table that no step reads, whose call may be
            // refused, unless an earlier run computed it.
            let read: HashSet<String> = steps
                .iter()
                .flat_map(|s| declared_reads(&s.value))
                .collect();
            let mut wanted: HashSet<String> = steps
                .last()
                .map(|s| s.name.to_string())
                .into_iter()
                .collect();
            let programs = programs_hash(&[], &[]).hex();
            let mut unread = Vec::new();
            for (step, record) in steps.iter().zip(&mut records) {
                let name = step.name.as_str();
                let is_due = record.status == StepStatus::NotComputed;
                if !is_due || read.contains(name) || wanted.contains(name) {
                    continue;
                }
                let key = record
                    .key
                    .as_ref()
                    .filter(|_| !call.rerun_all && !call.hash_tables);
                record.reused_from =
                    key.and_then(|key| computed_in(call.runs, key, &programs, &call.docs));
                if record.reused_from.is_none() {
                    unread.push(name);
                }
            }
            wanted.extend(unread.iter().map(ToString::to_string));
            plan.compute_steps(&runner, steps, &names, wanted, &mut records, &tell)?;
            for record in records.iter().filter(|r| unread.contains(&&*r.step)) {
                if let Some(key) = &record.key {
                    // Without it, the next run computes the table again.
                    let _ = self.folder.point_to_table(key, &programs, &self.docs);
                }
            }
            Ok(())
        };
        let end = run();
        for record in &mut records {
            if record.status == StepStatus::NotComputed {
                match end.is_ok() {
                    true => tell(Event::StepEnded(Box::new(record.clone()))),
                    false => {
                        record.status = StepStatus::Pending;
                        record.reused_from = None;
                    }
                }
            }
        }
        self.record.steps = records;
        end.map(|()| match plan.values.last() {
            Some(Given::One(x)) => RunValue::One(x.clone()),
            Some(Given::Several(x)) => RunValue::Several(x.clone()),
            Some(Given::Absent | Given::Later) | None => RunValue::Absent,
        })
    }
}

/// The parameters and the steps that the condition of `value` reads, by their names.
fn condition_reads(value: &StepValue) -> HashSet<String> {
    match value {
        StepValue::If { condition, .. } => rules::reads(condition).into_iter().collect(),
        StepValue::Always(_) => HashSet::new(),
    }
}

/// The parameters and the steps that `value` reads, on both sides of an `if`, by their names.
fn declared_reads(value: &StepValue) -> HashSet<String> {
    let mut out = condition_reads(value);
    let branches = match value {
        StepValue::Always(action) => return action_reads(action),
        StepValue::If {
            then, otherwise, ..
        } => std::iter::once(then).chain(otherwise),
    };
    for branch in branches {
        match branch {
            Branch::Action(action) => out.extend(action_reads(action)),
            Branch::Earlier(path) => drop(out.insert(path.first().to_string())),
        }
    }
    out
}

impl<'a> Preparing<'_, 'a> {
    /// The steps whose tables `value` writes to a file, by their names; none where the run takes
    /// the file of an earlier run, which needs no table. A refusal of the plan is that of
    /// [`Preparing::run_step()`].
    fn reads_of_write(&mut self, value: &'a StepValue) -> HashSet<String> {
        let side = self.values.side(value, &*self.call.docs);
        let Ok(Side::Action(action @ Action::Call(call))) = side else {
            return HashSet::new();
        };
        if !is_write(call) {
            return HashSet::new();
        }
        match until_halt(|| self.step(value)) {
            Some(Ok((_, _, StepPlan::Write(_)))) => action_reads(action),
            _ => HashSet::new(),
        }
    }

    /// `(steps, names, records) -> nothing`: computes the steps of `wanted` that call a function
    /// and are not computed yet, each after those that it reads. The record of each goes into
    /// `records`, and its events to `tell`.
    fn compute_steps(
        &mut self,
        runner: &StepRunner<'_>,
        steps: &'a [Step],
        names: &HashSet<&str>,
        mut wanted: HashSet<String>,
        records: &mut [StepRecord],
        tell: &dyn Fn(Event),
    ) -> Result<(), RunError> {
        let mut due = Vec::new();
        for (position, step) in steps.iter().enumerate().rev() {
            if records[position].status == StepStatus::NotComputed
                && wanted.contains(step.name.as_str())
            {
                let call = self.call_of(step);
                wanted.extend(sources(call).map(|(_, path)| path.first().to_string()));
                due.push((position, step, call));
            }
        }
        for (position, step, call) in due.into_iter().rev() {
            tell(Event::StepStarted {
                step: step.name.clone(),
                position,
                reason: None,
            });
            let started = Instant::now();
            let mut record = StepRecord {
                started: Some(now()),
                machine: Some(runner.machine.clone()),
                ..blank(runner.folder.name(), &step.name, StepStatus::Completed)
            };
            let end = self.compute(runner, &step.name, call, names, &mut record, tell);
            record.elapsed = Some(started.elapsed().as_secs_f64());
            record.ended = Some(now());
            let end = end.and_then(|held| {
                let hash = self.hash_of(&held);
                let stopped = || RunError::Step {
                    step: step.name.clone(),
                    failure: StepFailure::Stopped,
                };
                Ok((held, hash.ok_or_else(stopped)?))
            });
            match &end {
                Ok((held, hash)) => {
                    let name = step.name.to_string();
                    let source = [name.as_str().into()];
                    let value = recorded(&held.given, held.sensitive, &source, names);
                    let result = |(value, _)| RecordedResult {
                        name,
                        value,
                        hash: hash.clone(),
                    };
                    record.results.extend(value.map(result));
                }
                Err(e) => e.end(&mut record),
            }
            tell(Event::StepEnded(Box::new(record.clone())));
            records[position] = record;
            self.values.set(&step.name, end?.0);
        }
        Ok(())
    }

    /// The content hash of a table that a step computed, where the call asks for it; the inner
    /// `None` for a sensitive one, and the outer one where a stop ended the hashing.
    fn hash_of(&self, held: &Held) -> Option<Option<String>> {
        let Given::One(Cell::Table(table)) = &held.given else {
            return Some(None);
        };
        if !self.call.hash_tables || held.sensitive {
            return Some(None);
        }
        let settings = Settings::default();
        until_halt(|| table.content_hash(SensitiveMode::Refuse, &settings).ok())
    }

    /// The call of a step that calls a function.
    fn call_of(&self, step: &'a Step) -> &'a StepCall {
        let side = self.values.side(&step.value, &*self.call.docs);
        let Ok(Side::Action(Action::Call(call))) = side else {
            unreachable!("the plan calls the function of this side");
        };
        call
    }

    /// The table that the function of `call` gives, whose arguments go into `record`. It is
    /// sensitive where a value that the call reads is, or a column of its own.
    fn compute(
        &mut self,
        runner: &StepRunner<'_>,
        name: &Name,
        call: &StepCall,
        steps: &HashSet<&str>,
        record: &mut StepRecord,
        tell: &dyn Fn(Event),
    ) -> Result<Held, RunError> {
        let of_step = |failure| RunError::Step {
            step: name.clone(),
            failure,
        };
        let paths = || sources(call).map(|(_, path)| path);
        record.inputs = recorded_sources(paths(), &self.values, steps);
        let stopped = || of_step(StepFailure::Stopped);
        if (runner.is_stopped)() {
            return Err(stopped());
        }
        let checked = until_halt(|| self.check_call(call)).ok_or_else(stopped)?;
        checked.map_err(|fault| refused(name, fault))?;
        let key = until_halt(|| self.function_key(call)).ok_or_else(stopped)?;
        let key = key.map_err(|fault| refused(name, fault))?;
        record.key = key.map(|k| k.hex());
        let made = until_halt(|| table_of(call, &self.values, runner.docs)).ok_or_else(stopped)?;
        let (table, notes) = made.map_err(|error| {
            let name = table_function(&call.callee).expect("a function that the plan takes");
            of_step(StepFailure::Function { name, error })
        })?;
        // A file that changed while it was read gives a table of neither contents.
        let checked = until_halt(|| self.check_call(call)).ok_or_else(stopped)?;
        checked.map_err(|fault| match fault {
            StepFault::File(state) => match *state {
                FileState::Changed { path } => of_step(StepFailure::InputChanged {
                    path: path.into(),
                    is_started: true,
                }),
                state => refused(name, state.into()),
            },
            fault => refused(name, fault),
        })?;
        // So does the file that describes it.
        let again = until_halt(|| self.function_key(call)).ok_or_else(stopped)?;
        if again.map_err(|fault| refused(name, fault))? != key {
            let path = self.descriptor(call).unwrap_or_default();
            return Err(of_step(StepFailure::InputChanged {
                path,
                is_started: true,
            }));
        }
        noted(name, notes, tell);
        let is_sensitive = |path| self.values.read(path).sensitive;
        Ok(Held {
            sensitive: paths().any(is_sensitive) || !table.sensitive_columns().is_empty(),
            given: Given::One(Cell::Table(Arc::new(table))),
            ty: None,
            origin: key,
        })
    }

    /// `(step, start) -> (record, end)`: gives a step whose inputs are known its value: that of
    /// an earlier run, that of an earlier step, that of its programs, or the file of the table
    /// that it writes. `start` is called with the reason that `why` gives before the programs
    /// or the write, whose messages go to `tell`. A step that calls a function waits for
    /// [`Preparing::compute_steps()`].
    #[allow(clippy::too_many_arguments)]
    fn run_step(
        &mut self,
        runner: &StepRunner<'_>,
        position: usize,
        step: &'a Step,
        steps: &HashSet<&str>,
        why: &dyn Fn(&RerunStep<'_>) -> Option<RerunReason>,
        start: &dyn Fn(Option<RerunReason>),
        tell: &dyn Fn(Event),
    ) -> (StepRecord, Result<(), RunError>) {
        let run = runner.folder.name();
        let name = &step.name;
        let failed = |mut record: StepRecord, error: RunError| {
            error.end(&mut record);
            (record, Err(error))
        };
        let of_step = |failure| RunError::Step {
            step: name.clone(),
            failure,
        };
        let new = |status| blank(run.clone(), name, status);
        let planned = match (runner.is_stopped)() {
            true => None,
            false => until_halt(|| self.step(&step.value)),
        };
        let (mut held, programs, plan) = match planned {
            Some(Ok(x)) => x,
            Some(Err(fault)) => return failed(new(StepStatus::Failed), refused(name, fault)),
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
            StepPlan::Compute(key) => {
                self.values.set(name, held);
                let record = StepRecord {
                    key: key.map(|k| k.hex()),
                    ..new(StepStatus::NotComputed)
                };
                return (record, Ok(()));
            }
            StepPlan::Write(identity) => {
                let side = self.values.side(&step.value, &*self.call.docs);
                let Ok(Side::Action(Action::Call(call))) = side else {
                    unreachable!("the plan writes the table of this side");
                };
                let paths = sources(call).map(|(_, path)| path);
                let inputs = recorded_sources(paths, &self.values, steps);
                let reason = identity.and_then(|i| {
                    why(&RerunStep {
                        name: name.as_str(),
                        key: &i.key.hex(),
                        programs: vec![WRITE_TABLE.to_string()],
                        is_function: true,
                        inputs: &inputs,
                        changed: &[],
                    })
                });
                start(reason.clone());
                let output = output_of(call, &self.values).expect("a file that the plan takes");
                let job = WriteJob {
                    name,
                    position,
                    call,
                    values: &self.values,
                    output,
                    identity,
                    reason,
                    inputs,
                };
                let (record, end) = runner.write(job, self.hashes);
                match end {
                    Ok((given, notes)) => {
                        held.given = given;
                        noted(name, notes, tell);
                    }
                    Err(failure) => return (record, Err(of_step(failure))),
                }
                record
            }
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
                        let error = refused(name, StepFault::Absent(path));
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
                        is_function: false,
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
        self.values.set(name, held);
        (record, Ok(()))
    }
}

/// Gives `tell` the messages of the function that the step `name` calls, where it has any.
fn noted(name: &Name, notes: Notes, tell: &dyn Fn(Event)) {
    if notes != Notes::default() {
        tell(Event::StepNoted {
            step: name.clone(),
            notes: Box::new(notes),
        });
    }
}

/// The error of the step `name` that `fault` keeps from its value.
fn refused(name: &Name, fault: StepFault) -> RunError {
    let step = name.clone();
    match fault {
        StepFault::File(state) if matches!(*state, FileState::Changed { .. }) => RunError::Step {
            step,
            failure: StepFailure::of_input(*state),
        },
        fault => RunError::Plan(PrepareError { step, fault }),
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
