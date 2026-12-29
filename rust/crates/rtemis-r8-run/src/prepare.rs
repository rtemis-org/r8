//! The plan of a run: which steps start programs, which programs those are, and which
//! steps take the results of an earlier run.

use std::ffi::{OsStr, OsString};
use std::path::{Path, PathBuf};
use std::sync::Arc;

use rtemis_r8::civil::Zone;
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::consent::{
    ChangedProgram, ConsentRequest, OnCodeChange, RequestedFile, RequestedProgram, RequestedStep,
    RequestedWorkflow,
};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::workflow_step::{StepCause, StepError};
use rtemis_r8::file_value::OwnedFile;
use rtemis_r8::identity::Digest;
use rtemis_r8::identity::step::{
    CommandParts, InputContent, PlacedInput, StepParts, programs_hash, step_key,
};
use rtemis_r8::ir::{
    Action, Branch, Command, FieldPath, Output, ProgramResult, ProgramStep,
    StepCall as FunctionCall, StepValue, WorkflowDef,
};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::problem::Syntax;
use rtemis_r8::value::Cell;
use rtemis_r8::value::workflow_run::{ProgramChange, RecordedValue, StepRecord, StepStatus};
use rtemis_r8_io::records::FileState;
use rtemis_r8_io::{KeptHashes, check_directory, check_file, read_file};

use crate::calls::{
    NoConstant, absent_source, is_write, no_constant, output_of, sources, table_function,
};
use crate::environment::{Environment, UnsetVariable, is_language, is_library_path};
use crate::find::{NotFound, find};
use crate::folder::{kept_step, kept_steps};
use crate::inputs::input_places;
use crate::keys::settings;
use crate::values::{
    ArgumentValue, ConditionFault, Given, Held, InputValue, Side, StepCall, Values,
};

/// A call of a workflow whose arguments the host has checked by the workflow's signature.
#[derive(Debug, Clone)]
pub struct WorkflowCall<'a> {
    /// The workflow's qualified name.
    pub name: QualifiedName,
    /// The declaration.
    pub def: &'a WorkflowDef,
    /// The arguments, one for each parameter, in order; an absent one is [`Cell::Absent`].
    pub arguments: Vec<Cell>,
    /// The script that makes the call, which the record of the run holds; `None` at a prompt.
    pub script: Option<Arc<OwnedFile>>,
    /// The folder of the runs, by its absolute path.
    pub runs: &'a Path,
    /// The caller's working folder, by its absolute path.
    pub directory: &'a Path,
    /// The caller's environment variables.
    pub environment: Vec<(OsString, OsString)>,
    /// The declarations under which the records are read and written.
    pub docs: Arc<Snapshot>,
    /// Whether every step runs, and takes no result of an earlier run.
    pub rerun_all: bool,
    /// The build of r8 that computes its functions, whose steps have a key where it is stated
    /// ([`crate::build_id()`]).
    pub build: Option<&'a str>,
    /// Whether the record of a step holds the content hash of the table that it computes, by
    /// which a later run can state that it gave the same one. A sensitive table has none.
    pub hash_tables: bool,
    /// The time zone in which the name of the run's folder states its start; `None` is UTC.
    pub zone: Option<Zone>,
}

/// A program that a run starts.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FoundProgram {
    /// The name by which the steps call it.
    pub name: String,
    /// Its file, as [`find()`] gives it.
    pub path: PathBuf,
    /// The digest of the file.
    pub digest: Digest,
}

/// The identity by which a later run finds the results of a step.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct StepIdentity {
    /// The key: what the programs get, and what the step takes from them.
    pub key: Digest,
    /// The hash of the programs and of the library paths.
    pub programs: Digest,
}

/// What a run does for a step.
#[derive(Debug)]
pub enum StepPlan {
    /// It starts the programs. The identity is `None` where the step gets the value of a
    /// `sensitive` field or reads a step that runs before it.
    Run(Option<StepIdentity>),
    /// It takes the results of the complete step that this record states.
    Reuse(StepIdentity, Box<StepRecord>),
    /// An earlier run holds a complete step of this key, which other versions of the programs
    /// made. The answer of the user decides whether the run takes its results
    /// ([`OnCodeChange`]).
    Changed(StepIdentity, Box<ChangedStep>),
    /// It calls one of r8's functions of tables, once a step that runs reads the table, or at
    /// the end of the run where no step reads it. The key is `None` where the step reads
    /// a sensitive value, or one that a step gives later.
    Compute(Option<Digest>),
    /// It writes the table of an earlier step to a file, which needs that table computed. The
    /// identity is `None` where the table has no key.
    Write(Option<StepIdentity>),
    /// It starts nothing: an `if` gives the value of an earlier step, or none.
    NoProgram,
    /// The condition of its `if` reads a step that runs before it.
    Undecided,
}

/// A complete step of an earlier run, and what differs in the programs of this one.
#[derive(Debug, Clone)]
pub struct ChangedStep {
    /// The record of the step.
    pub kept: StepRecord,
    /// Each program that has changed, once.
    pub programs: Vec<ProgramChange>,
}

/// A step of a prepared run.
#[derive(Debug)]
pub struct PreparedStep<'a> {
    /// The step's name.
    pub name: Name,
    /// The programs that it can start, each by its call and its position in
    /// [`PreparedRun::programs`].
    pub programs: Vec<(&'a Command, usize)>,
    /// What the run does for it.
    pub plan: StepPlan,
}

/// A run that has started nothing and written nothing.
#[derive(Debug)]
pub struct PreparedRun<'a> {
    /// The call.
    pub call: WorkflowCall<'a>,
    /// Each program that a step can start, once.
    pub programs: Vec<FoundProgram>,
    /// The steps, in order.
    pub steps: Vec<PreparedStep<'a>>,
    /// The parameters, and the results that the run reuses.
    pub(crate) values: Values,
    /// The settings that can change a table, as the plan read them.
    pub(crate) settings: Vec<(String, String)>,
}

/// Why a step of a workflow cannot run.
#[derive(Debug)]
pub struct PrepareError {
    /// The step.
    pub step: Name,
    /// The cause.
    pub fault: StepFault,
}

/// What a step cannot run with.
#[derive(Debug)]
#[non_exhaustive]
pub enum StepFault {
    /// No program has this name.
    Program {
        /// The name.
        name: String,
        /// What was found.
        found: NotFound,
    },
    /// The file of a program does not read, or an input is not as its value states.
    File(Box<FileState>),
    /// A variable that a program is handed is not set.
    Variable {
        /// The program's name.
        program: String,
        /// The variable.
        unset: UnsetVariable,
    },
    /// The condition of an `if` does not decide.
    Condition(ConditionFault),
    /// A program gets a value that is absent.
    Absent(FieldPath),
    /// An expression of the step reads a value that no expression holds.
    NoConstant(NoConstant),
    /// The step calls the function of this qualified name, which is none of r8's functions of
    /// tables ([`crate::tables::TABLE_FUNCTIONS`]).
    Function(String),
    /// The step asks a question, which this runner does not do.
    Question,
}

impl FoundProgram {
    fn requested(&self) -> RequestedFile {
        RequestedFile {
            path: self.path.to_string_lossy().into_owned(),
            hash: self.digest,
        }
    }
}

impl PreparedRun<'_> {
    /// `plan -> request`: what the user is asked before the run: each program that a step can
    /// start, those of a reused step included, since a file of its results that goes makes the
    /// step run. Both sides of an `if` stand in it where a step of the run decides between
    /// them.
    ///
    /// `changed` holds the programs that have changed since a result that the run could take.
    /// A step below such a step is not known yet; the answer to the question covers it.
    pub fn request(&self) -> ConsentRequest {
        let asked = |&(command, at): &(&Command, usize)| RequestedProgram {
            command: command.clone(),
            file: Some(self.programs[at].requested()),
        };
        let steps = self.steps.iter().filter(|s| !s.programs.is_empty());
        let steps = steps.map(|s| RequestedStep {
            step: s.name.clone(),
            programs: s.programs.iter().map(asked).collect(),
        });
        ConsentRequest {
            workflows: vec![RequestedWorkflow {
                name: self.call.name.clone(),
                steps: steps.collect(),
            }],
            changed: self.changed(),
        }
    }

    fn changed(&self) -> Vec<ChangedProgram> {
        let mut out = Vec::new();
        for step in &self.steps {
            let StepPlan::Changed(_, changed) = &step.plan else {
                continue;
            };
            out.extend(changed.programs.iter().map(|p| ChangedProgram {
                workflow: self.call.name.clone(),
                step: step.name.clone(),
                program: p.name.clone(),
                path: p.path.clone(),
                before: p.before.clone(),
                now: p.now.clone(),
                run: changed.kept.run.clone(),
                elapsed: changed.kept.elapsed,
            }));
        }
        out
    }
}

impl PrepareError {
    /// `(error, syntax) -> record`: the error as the core words it.
    pub fn diagnostic(&self, s: &dyn Syntax) -> Diagnostic {
        let variable;
        let cause = match &self.fault {
            StepFault::Program { name, found } => match found {
                NotFound::Absent { nearest } => StepCause::ProgramMissing {
                    program: name,
                    nearest: nearest.as_deref(),
                },
                NotFound::NotExecutable(path) => StepCause::ProgramNotExecutable {
                    program: name,
                    path,
                },
            },
            StepFault::File(state) => return Diagnostic::condition(&**state, s),
            StepFault::Variable { program, unset } => {
                variable = unset.name.to_string_lossy();
                StepCause::VariableUnset {
                    program,
                    variable: &variable,
                }
            }
            StepFault::Condition(ConditionFault::Missing) => StepCause::ConditionMissing,
            StepFault::Condition(ConditionFault::NotLogical(kind)) => {
                StepCause::ConditionNotLogical(kind)
            }
            StepFault::Condition(ConditionFault::Computed(e)) => {
                StepCause::ConditionWithoutValue(e)
            }
            StepFault::Absent(path) => StepCause::ValueAbsent(path),
            StepFault::NoConstant(NoConstant { path, found }) => {
                StepCause::ValueNotConstant { path, found }
            }
            StepFault::Function(function) => StepCause::FunctionUnsupported(function),
            StepFault::Question => StepCause::Question,
        };
        let step = self.step.as_str();
        Diagnostic::condition(&StepError { step, cause }, s)
    }
}

impl From<FileState> for StepFault {
    fn from(state: FileState) -> StepFault {
        StepFault::File(Box::new(state))
    }
}

/// `(call, hashes, report) -> plan`: finds and hashes each program that a step can start,
/// checks the files that the arguments name, and finds the steps whose results an earlier
/// run holds.
///
/// It runs on the caller's thread, starts no program, and writes nothing but to `hashes`.
/// `report` takes the number of bytes read of each part of a file.
///
/// - A step has a key where every value that it reads is known: those of the parameters, and
///   the results of steps that are reused.
/// - The programs of a side of an `if` that the run does not take are not looked for.
/// - An earlier result whose file has gone or changed is not reused, and the step runs.
pub fn prepare<'a>(
    call: WorkflowCall<'a>,
    hashes: &mut dyn KeptHashes,
    report: &mut dyn FnMut(u64),
) -> Result<PreparedRun<'a>, PrepareError> {
    let mut values = Values::default();
    for (param, cell) in call.def.params.iter().zip(&call.arguments) {
        let name = Name::new(param.name()).expect("the name of a parameter");
        let given = match cell {
            Cell::Absent | Cell::Missing | Cell::Omitted => Given::Absent,
            cell => Given::One(cell.clone()),
        };
        let ty = param.ty().cloned();
        // A field or a column can be `sensitive`; a parameter has no such mark.
        let sensitive = matches!(cell, Cell::Table(x) if !x.sensitive_columns().is_empty());
        values.add(
            name,
            Held {
                given,
                ty,
                sensitive,
                origin: None,
            },
        );
    }
    let mut preparing = Preparing {
        call: &call,
        programs: Vec::new(),
        values,
        hashes,
        report,
        on_code_change: None,
        settings: settings(),
    };
    let mut steps = Vec::with_capacity(call.def.steps.len());
    for step in &call.def.steps {
        let (held, programs, plan) =
            (preparing.step(&step.value)).map_err(|fault| PrepareError {
                step: step.name.clone(),
                fault,
            })?;
        preparing.values.add(step.name.clone(), held);
        steps.push(PreparedStep {
            name: step.name.clone(),
            programs,
            plan,
        });
    }
    let (programs, values) = (preparing.programs, preparing.values);
    let settings = preparing.settings;
    Ok(PreparedRun {
        call,
        programs,
        steps,
        values,
        settings,
    })
}

/// `(call, hashes, report) -> workflow`: the programs that a call of the workflow can start,
/// for a question before the script that makes the call. It reads no argument and checks no
/// input, so that `arguments` of the call can be empty.
///
/// Both sides of an `if` stand in it. A program of such a side that is not found has no file,
/// since the run may not take the side, and [`prepare()`] refuses it where the run does. A
/// program of a step without a condition that is not found is the error.
pub fn requested(
    call: &WorkflowCall<'_>,
    hashes: &mut dyn KeptHashes,
    report: &mut dyn FnMut(u64),
) -> Result<RequestedWorkflow, PrepareError> {
    let mut preparing = Preparing {
        call,
        programs: Vec::new(),
        values: Values::default(),
        hashes,
        report,
        on_code_change: None,
        settings: settings(),
    };
    let mut steps = Vec::new();
    for step in &call.def.steps {
        let programs = preparing.requested(&step.value);
        let programs = programs.map_err(|fault| PrepareError {
            step: step.name.clone(),
            fault,
        })?;
        if !programs.is_empty() {
            let step = step.name.clone();
            steps.push(RequestedStep { step, programs });
        }
    }
    Ok(RequestedWorkflow {
        name: call.name.clone(),
        steps,
    })
}

/// Calls of programs, each with the position of its program.
type Commands<'a> = Vec<(&'a Command, usize)>;

/// The plan of a run as it grows by a step.
pub(crate) struct Preparing<'c, 'a> {
    pub call: &'c WorkflowCall<'a>,
    /// The programs found so far, each once.
    pub programs: Vec<FoundProgram>,
    pub values: Values,
    pub hashes: &'c mut dyn KeptHashes,
    pub report: &'c mut dyn FnMut(u64),
    /// The answer of the user to a changed program; `None` before the question.
    pub on_code_change: Option<OnCodeChange>,
    /// The settings that can change a table, read once for the whole run.
    pub settings: Vec<(String, String)>,
}

impl<'a> Preparing<'_, 'a> {
    /// `value of a step -> (its value, its programs, its plan)`.
    pub fn step(
        &mut self,
        value: &'a StepValue,
    ) -> Result<(Held, Commands<'a>, StepPlan), StepFault> {
        let side = self.values.side(value, &*self.call.docs);
        Ok(match side.map_err(StepFault::Condition)? {
            Side::Action(Action::Call(call)) => {
                self.check_call(call)?;
                let key = self.function_key(call)?;
                match self.output(call)? {
                    Some(output) => {
                        let (held, plan) = self.write_plan(&ProgramResult::Written(output), key);
                        (held, Vec::new(), plan)
                    }
                    None => (Held::table(key), Vec::new(), StepPlan::Compute(key)),
                }
            }
            Side::Action(action) => {
                let step = programs_of(action)?;
                let programs = self.find_programs(step)?;
                let (held, plan) = self.plan(step, &programs)?;
                (held, programs, plan)
            }
            Side::Earlier(path) => (self.values.read(path), Vec::new(), StepPlan::NoProgram),
            Side::Absent(ty) => (Held::absent(ty), Vec::new(), StepPlan::NoProgram),
            Side::Undecided(branches) => {
                let mut programs = Vec::new();
                for branch in branches {
                    match branch {
                        Branch::Action(Action::Call(call)) => self.check_call(call)?,
                        Branch::Action(action) => {
                            let step = programs_of(action)?;
                            programs.extend(self.find_programs(step)?);
                            self.check_inputs(step)?;
                        }
                        Branch::Earlier(_) => {}
                    }
                }
                (Held::undecided(), programs, StepPlan::Undecided)
            }
        })
    }

    /// The programs that a step of the value `value` can start.
    fn requested(&mut self, value: &'a StepValue) -> Result<Vec<RequestedProgram>, StepFault> {
        let branches = match value {
            StepValue::Always(Action::Call(call)) => {
                return self.output(call).map(|_| Vec::new());
            }
            StepValue::Always(action) => {
                let found = self.find_programs(programs_of(action)?)?;
                let requested = found.into_iter().map(|(command, at)| RequestedProgram {
                    command: command.clone(),
                    file: Some(self.programs[at].requested()),
                });
                return Ok(requested.collect());
            }
            StepValue::If {
                then, otherwise, ..
            } => [Some(then), otherwise.as_ref()],
        };
        let mut out = Vec::new();
        for branch in branches.into_iter().flatten() {
            let Branch::Action(Action::Program(step)) = branch else {
                continue;
            };
            for command in &step.commands {
                let found = self.find_program(command).ok();
                out.push(RequestedProgram {
                    command: command.clone(),
                    file: found.map(|at| self.programs[at].requested()),
                });
            }
        }
        Ok(out)
    }

    /// The calls of `step` with their programs, each found and hashed at its first use, once
    /// the variables that it is handed are set.
    fn find_programs(&mut self, step: &'a ProgramStep) -> Result<Commands<'a>, StepFault> {
        let own = &self.call.environment;
        let mut out = Vec::with_capacity(step.commands.len());
        for command in &step.commands {
            let passed: Vec<OsString> = command.pass_env.iter().map(|n| (&**n).into()).collect();
            let given = Environment::new(own.iter().cloned(), &[], &passed);
            given.map_err(|unset| StepFault::Variable {
                program: command.program.to_string(),
                unset,
            })?;
            out.push((command, self.find_program(command)?));
        }
        Ok(out)
    }

    /// The position of the program of `command`, which is found and hashed at its first use.
    fn find_program(&mut self, command: &Command) -> Result<usize, StepFault> {
        let mut found = self.programs.iter();
        if let Some(at) = found.position(|p| *p.name == *command.program) {
            return Ok(at);
        }
        let folders = self.call.environment.iter().find(|(n, _)| n == "PATH");
        let folders = folders.map_or(OsStr::new(""), |(_, x)| x);
        let name = command.program.to_string();
        let path = find(&name, folders, self.call.directory).map_err(|found| {
            let name = name.clone();
            StepFault::Program { name, found }
        })?;
        let text = path.to_string_lossy();
        let read = read_file(&text, self.call.directory, &[], self.hashes, self.report);
        let digest = read?.0.contents().digest;
        self.programs.push(FoundProgram { name, path, digest });
        Ok(self.programs.len() - 1)
    }

    /// The value and the plan of a step whose programs are `programs`.
    fn plan(
        &mut self,
        step: &ProgramStep,
        programs: &[(&Command, usize)],
    ) -> Result<(Held, StepPlan), StepFault> {
        self.check_inputs(step)?;
        let call = self.values.call(step).map_err(StepFault::Absent)?;
        let Some(call) = call.filter(|c| !c.sensitive) else {
            return Ok((Held::later(&step.result), StepPlan::Run(None)));
        };
        let digests: Vec<Digest> = programs
            .iter()
            .map(|(_, i)| self.programs[*i].digest)
            .collect();
        let identity = identity(step, &call, &digests, &self.call.environment);
        let ran = |identity| Ok((Held::later(&step.result), StepPlan::Run(Some(identity))));
        if self.call.rerun_all {
            return ran(identity);
        }
        let (key, hash) = (identity.key.hex(), identity.programs.hex());
        let kept = kept_step(self.call.runs, &key, &hash, &self.call.docs);
        let kept = kept.filter(|r| is_whole(r, &key));
        let result = &step.result;
        if let Some((given, record)) = kept.and_then(|r| Some((self.results(result, &r)?, r))) {
            let plan = StepPlan::Reuse(identity, Box::new(record));
            return Ok((Held::result(result, given), plan));
        }
        for kept in kept_steps(self.call.runs, &key, &self.call.docs) {
            let changed = self.changes(&kept, programs);
            if !is_whole(&kept, &key) || changed.is_empty() {
                continue;
            }
            let Some(given) = self.results(result, &kept) else {
                continue;
            };
            let held = match self.on_code_change {
                Some(OnCodeChange::Keep) => Held::result(result, given),
                _ => Held::later(result),
            };
            let programs = changed;
            let changed = Box::new(ChangedStep { kept, programs });
            return Ok((held, StepPlan::Changed(identity, changed)));
        }
        ran(identity)
    }

    /// The value and the plan of a step that writes a table as `result` under the key `key`. The
    /// key holds what the write reads, so that a kept file needs no table.
    fn write_plan(&mut self, result: &ProgramResult, key: Option<Digest>) -> (Held, StepPlan) {
        let programs = programs_hash(&[], &[]);
        let identity = key.map(|key| StepIdentity { key, programs });
        if let Some(identity) = identity.filter(|_| !self.call.rerun_all) {
            let (key, hash) = (identity.key.hex(), identity.programs.hex());
            let kept = kept_step(self.call.runs, &key, &hash, &self.call.docs);
            let kept = kept.filter(|r| is_whole(r, &key));
            if let Some((given, record)) = kept.and_then(|r| Some((self.results(result, &r)?, r))) {
                let plan = StepPlan::Reuse(identity, Box::new(record));
                return (Held::result(result, given), plan);
            }
        }
        (Held::later(result), StepPlan::Write(identity))
    }

    /// The file that `call` writes, or `None` for a call that gives a table. The refusal is of
    /// any other function, and of a write to a path of its own.
    pub fn output(&self, call: &FunctionCall) -> Result<Option<Output>, StepFault> {
        let output = is_write(call).then(|| output_of(call, &self.values));
        match output {
            Some(Some(output)) => Ok(Some(output)),
            None if table_function(&call.callee).is_some() => Ok(None),
            _ => Err(StepFault::Function(
                call.callee.qualified_name().to_string(),
            )),
        }
    }

    /// The programs whose files differ from those that made the step `kept`, each once.
    fn changes(&self, kept: &StepRecord, programs: &[(&Command, usize)]) -> Vec<ProgramChange> {
        let mut out: Vec<ProgramChange> = Vec::new();
        for (before, (_, at)) in kept.programs.iter().zip(programs) {
            let found = &self.programs[*at];
            let now = found.digest.to_string();
            if before.hash != now && !out.iter().any(|p| p.name == found.name) {
                out.push(ProgramChange {
                    name: found.name.clone(),
                    path: found.path.to_string_lossy().into_owned(),
                    before: before.hash.clone(),
                    now,
                });
            }
        }
        out
    }

    /// Checks that the drive holds each file that `step` reads of a value that is known.
    fn check_inputs(&mut self, step: &ProgramStep) -> Result<(), StepFault> {
        for (.., path) in step.sources() {
            if let Given::One(cell) = self.values.read(path).given {
                for input in InputValue::of(&cell) {
                    self.check(&input)?;
                }
            }
        }
        Ok(())
    }

    /// Checks that a run calls the function of `call`, that each argument which must have a
    /// value has one, and that the drive holds each file that it reads.
    pub fn check_call(&mut self, call: &FunctionCall) -> Result<(), StepFault> {
        self.output(call)?;
        if let Some(path) = absent_source(call, &self.values, &self.call.docs) {
            return Err(StepFault::Absent(path.clone()));
        }
        if let Some(fault) = no_constant(call, &self.values) {
            return Err(StepFault::NoConstant(fault));
        }
        for (_, path) in sources(call) {
            if let Given::One(cell) = self.values.read(path).given {
                for input in InputValue::of(&cell) {
                    self.check(&input)?;
                }
            }
        }
        Ok(())
    }

    fn check(&mut self, input: &InputValue) -> Result<(), FileState> {
        match input {
            InputValue::File(x) => check_file(x, self.hashes, self.report),
            InputValue::Directory(x) => check_directory(x, self.hashes, self.report),
        }
    }

    /// The results that `record` holds of a step that gives `result`; `None` where one has gone
    /// or changed.
    fn results(&mut self, result: &ProgramResult, record: &StepRecord) -> Option<Given> {
        let mut cells = Vec::with_capacity(record.results.len());
        for kept in &record.results {
            let (input, cell) = match &kept.value {
                RecordedValue::File { value } => {
                    (InputValue::File(value.clone()), Cell::File(value.clone()))
                }
                RecordedValue::Directory { value } => {
                    let cell = Cell::Directory(value.clone());
                    (InputValue::Directory(value.clone()), cell)
                }
                _ => return None,
            };
            self.check(&input).ok()?;
            cells.push((&*kept.name, cell));
        }
        match result {
            ProgramResult::Several(outputs) => {
                let mut take = |label: &Name| {
                    let at = cells.iter().position(|(n, _)| *n == label.as_str())?;
                    Some((label.clone(), cells.swap_remove(at).1))
                };
                let found = outputs.iter().map(|(label, _)| take(label));
                Some(Given::Several(found.collect::<Option<_>>()?))
            }
            _ => (cells.len() == 1).then(|| Given::One(cells.remove(0).1)),
        }
    }
}

/// The programs of an action that calls no function.
fn programs_of(action: &Action) -> Result<&ProgramStep, StepFault> {
    match action {
        Action::Program(step) => Ok(step),
        Action::Call(_) | Action::Question(_) => Err(StepFault::Question),
    }
}

/// Whether `r` is the record of a complete step of the key `key`.
fn is_whole(r: &StepRecord, key: &str) -> bool {
    matches!(r.status, StepStatus::Completed) && r.key.as_deref() == Some(key)
}

/// `(step, what its programs get, digests of its programs, caller's variables) -> identity`.
pub(crate) fn identity(
    step: &ProgramStep,
    call: &StepCall<'_>,
    programs: &[Digest],
    own: &[(OsString, OsString)],
) -> StepIdentity {
    let given: Vec<_> = call.inputs.iter().map(InputValue::as_input).collect();
    let places = input_places(&given);
    let text = |x: &OsStr| x.to_string_lossy().into_owned();
    let chosen = |is: fn(&OsStr) -> bool| {
        let own = own.iter().filter(move |(n, _)| is(n));
        own.map(|(n, x)| (text(n), text(x))).collect::<Vec<_>>()
    };
    let language = chosen(is_language);
    let argument = |x: &ArgumentValue| match x {
        ArgumentValue::Text(text, _) => text.clone(),
        ArgumentValue::Input(i) => places[*i].clone(),
    };
    let arguments: Vec<Vec<String>> = (call.commands.iter())
        .map(|c| c.arguments.iter().map(argument).collect())
        .collect();
    let variables: Vec<Vec<(String, String)>> = (call.commands.iter())
        .map(|c| {
            let set = c.env.iter().map(|(n, x, _)| (n.to_string(), x.clone()));
            let is_set = |n: &str| c.env.iter().any(|(own, ..)| *own == n);
            let other = language.iter().filter(|(n, _)| !is_set(n)).cloned();
            set.chain(other).collect()
        })
        .collect();
    let commands: Vec<CommandParts<'_>> = (step.commands.iter().enumerate())
        .map(|(i, c)| CommandParts {
            program: &c.program,
            arguments: &arguments[i],
            variables: &variables[i],
            pass_env: &c.pass_env,
        })
        .collect();
    let inputs: Vec<PlacedInput<'_>> = (call.inputs.iter().zip(&places))
        .map(|(x, place)| PlacedInput {
            place,
            content: match x {
                InputValue::File(x) => InputContent::File(x),
                InputValue::Directory(x) => InputContent::Directory(x),
            },
        })
        .collect();
    let key = step_key(&StepParts {
        stdin: call.stdin.as_ref().map(|x| x.contents().digest),
        commands: &commands,
        inputs: &inputs,
        result: &step.result,
    });
    let programs = programs_hash(programs, &chosen(is_library_path));
    StepIdentity { key, programs }
}
