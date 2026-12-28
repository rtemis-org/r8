//! The user's consent to the programs that the workflows of a session start.
//!
//! A script asks once, before its first statement, about every workflow that it calls, and a
//! statement at the prompt asks at its call. The answer is kept for the place: the script, or
//! the working folder of a prompt.

use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex, PoisonError};
use std::time::{SystemTime, UNIX_EPOCH};

use rtemis_r8::consent::{
    ConsentRecord, ConsentRequest, OnCodeChange, ProgramsChanged, ProgramsNotAllowed,
    answer_not_kept, change_not_answered,
};
use rtemis_r8::diagnostic::{Diagnostic, Suggestion};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::value::workflow_run::{ConsentSource, Moment, RunConsent};
use rtemis_r8_lang::{SourceSpan, StatementKind, Value, ValueKind, parse, shown, statements};
use rtemis_r8_run::{ConsentStore, WorkflowCall, requested};

use crate::records::nothing_ran;
use crate::script::quoted;
use crate::session::SYNTAX;
use crate::workflow::DeclaredWorkflow;
use crate::{ChangeAnswer, Session, Sink, message_text};

/// The variable that names the folder of every run.
const RUNS: &str = "R8_RUNS_DIR";

/// How a host lets the workflows of a session start programs.
#[derive(Debug, Clone, Default)]
#[non_exhaustive]
pub struct ProgramOptions {
    /// Whether every program may start without a question, which keeps no answer.
    pub allows_all: bool,
    /// The folder of the runs, in place of the one that `R8_RUNS_DIR` names.
    pub runs: Option<PathBuf>,
    /// Whether each step of a workflow runs again, also where an earlier run has its result.
    pub rerun_all: bool,
    /// The answer about programs that have changed since their kept results; without it, each
    /// run asks.
    pub on_code_change: Option<OnCodeChange>,
    /// The user's answers; without them, each session asks.
    pub store: Option<ConsentStore>,
    /// What runs the statements, which the refusal of a run without a terminal names.
    pub caller: ProgramCaller,
}

/// What runs the statements of a session.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub enum ProgramCaller {
    /// The program `r8` with a script, by its path as the user wrote it.
    Script(String),
    /// The program `r8` with the statements of its standard input.
    Input,
    /// A prompt or a notebook.
    #[default]
    Prompt,
}

/// The options of a session, and the answers that its user gave.
#[derive(Debug, Clone, Default)]
pub(crate) struct Programs {
    pub options: ProgramOptions,
    /// What each place allows since an answer of this session, also one that no file keeps, and
    /// the times of the answers. A copy of a session shares them.
    answers: Arc<Mutex<(Vec<ConsentRecord>, Vec<i64>)>>,
}

/// Why no program starts.
#[derive(Debug, Clone)]
pub enum NotStarted {
    /// The user answered `no`, or ended the question.
    Declined,
    /// The error: no terminal can ask, or a program is not found.
    Refused(Box<Diagnostic>),
}

impl NotStarted {
    /// The message of a run of the script `file`, or of the standard input, whose question
    /// before the first statement ended so.
    pub fn text(&self, file: Option<&str>) -> String {
        match self {
            NotStarted::Declined => nothing_ran(file),
            NotStarted::Refused(error) => message_text(error),
        }
    }
}

impl Session {
    /// Takes the options of the host for the programs that workflows start.
    pub fn set_program_options(&mut self, options: ProgramOptions) {
        self.programs.options = options;
    }

    /// The folder in which the runs of the session's workflows stand, by its absolute path:
    /// that of [`ProgramOptions::runs`], or of the variable `R8_RUNS_DIR` where it is not
    /// empty, or else `r8_runs` beside the script, or in the working folder at the prompt.
    pub fn runs_folder(&self) -> PathBuf {
        let named = std::env::var_os(RUNS).filter(|v| !v.is_empty());
        let named = self.programs.options.runs.clone().or(named.map(Into::into));
        let folder = named.unwrap_or_else(|| {
            let beside = self.script.as_deref().and_then(Path::parent);
            beside.unwrap_or(Path::new("")).join("r8_runs")
        });
        std::path::absolute(&folder).unwrap_or(folder)
    }

    /// Asks once about the programs of every workflow that `text`, the script that the session
    /// is about to run, calls. A text with an error of syntax asks nothing, since none of its
    /// statements runs.
    pub fn ask_before(&self, text: &str, sink: &mut dyn Sink) -> Result<(), NotStarted> {
        let workflows = self.called_workflows(text);
        if workflows.is_empty() {
            return Ok(());
        }
        let directory = std::env::current_dir().unwrap_or_default();
        let runs = self.runs_folder();
        let mut request = ConsentRequest::default();
        for w in &workflows {
            let call = WorkflowCall {
                name: w.held.name().clone(),
                def: w.held.def(),
                arguments: Vec::new(),
                script: None,
                runs: &runs,
                directory: &directory,
                environment: std::env::vars_os().collect(),
                docs: self.declarations.clone(),
                rerun_all: false,
                build: None,
                hash_tables: false,
                zone: None,
            };
            let mut hashes = self.hashes.lock().unwrap_or_else(PoisonError::into_inner);
            let asked = requested(&call, &mut **hashes, &mut |_| {})
                .map_err(|e| NotStarted::Refused(Box::new(e.diagnostic(SYNTAX))))?;
            request.workflows.push(asked);
        }
        let start = SourceSpan { start: 0, end: 0 };
        self.consent(&request, start, sink).map(|_| ())
    }

    /// `(request, place of the call, sink) -> consent`: the user's consent to `request`: the
    /// option, a kept answer, or the answer to the question that `sink` asks; `None` for a
    /// request that starts no program. An answer that no file keeps still holds for the session.
    pub fn consent(
        &self,
        request: &ConsentRequest,
        at: SourceSpan,
        sink: &mut dyn Sink,
    ) -> Result<Option<RunConsent>, NotStarted> {
        if !request.has_programs() {
            return Ok(None);
        }
        let consent = |by, at| Ok(Some(RunConsent { by, at: Moment(at) }));
        let options = &self.programs.options;
        if options.allows_all {
            return consent(ConsentSource::CallOption, now());
        }
        let place = self.place();
        let name = place.to_string_lossy().into_owned();
        let mut answers = (self.programs.answers.lock()).unwrap_or_else(PoisonError::into_inner);
        let own = answers.0.iter().position(|r| r.place == name);
        let kept = || options.store.as_ref()?.read(&place).ok();
        let mut record = match own {
            Some(i) => answers.0[i].clone(),
            None => kept().unwrap_or_else(|| ConsentRecord {
                place: name.clone(),
                programs: Vec::new(),
            }),
        };
        if !request.is_allowed(&record) {
            match sink.ask(&request.text(&record, SYNTAX)) {
                Some(true) => {}
                Some(false) => return Err(NotStarted::Declined),
                None => return Err(self.not_allowed(request, &record, &place)),
            }
            let time = now();
            record.allow(request, time);
            answers.1.push(time);
            let stored = match &options.store {
                Some(store) => store.allow(&place, request).map_err(|e| e.to_string()),
                None => Err("The home folder is not known.".to_string()),
            };
            if let Err(why) = stored {
                sink.message(&answer_not_kept(&why), at);
            }
        }
        let time = request.allowed_at(&record).expect("an allowed request");
        let is_own = answers.1.contains(&time);
        match own {
            Some(i) => answers.0[i] = record,
            None if is_own => answers.0.push(record),
            None => {}
        }
        match is_own {
            true => consent(ConsentSource::Answer, time),
            false => consent(ConsentSource::KeptAnswer, time),
        }
    }

    /// `(request, workflow, sink) -> answer`: what a run does for the steps whose programs have
    /// changed since their kept results: the option, or the answer to the question that `sink`
    /// asks; `None` for a request that names no changed program.
    pub(crate) fn on_code_change(
        &self,
        request: &ConsentRequest,
        workflow: &QualifiedName,
        sink: &mut dyn Sink,
    ) -> Result<Option<OnCodeChange>, Box<Diagnostic>> {
        let options = &self.programs.options;
        if request.changed.is_empty() {
            return Ok(None);
        }
        if options.on_code_change.is_some() {
            return Ok(options.on_code_change);
        }
        match sink.ask_change(&request.changed_text(SYNTAX)) {
            ChangeAnswer::Given(answer) => Ok(Some(answer)),
            ChangeAnswer::Ended => Err(Box::new(change_not_answered(workflow, SYNTAX))),
            ChangeAnswer::NoTerminal => Err(Box::new(self.change_refused(request))),
        }
    }

    /// The refusal of a request whose changed programs no terminal can ask about.
    fn change_refused(&self, request: &ConsentRequest) -> Diagnostic {
        let mut error = Diagnostic::condition(&ProgramsChanged { request }, SYNTAX);
        let [rerun, keep] = OnCodeChange::ALL.map(|a| format!("--on-code-change={}", a.name()));
        let hint = match &self.programs.options.caller {
            ProgramCaller::Script(file) => {
                let file = quoted(file);
                format!(
                    "run the steps again with `r8 {rerun} {file}`, or keep their results for this run with `r8 {keep} {file}`"
                )
            }
            ProgramCaller::Input => format!(
                "run the steps again with the option `{rerun}`, or keep their results for this run with `{keep}`"
            ),
            ProgramCaller::Prompt => {
                "write `:rerun-all` before the statement, which runs each step again".to_string()
            }
        };
        error.suggestions.push(Suggestion::words(hint));
        error
    }

    /// The script, or the working folder where the statements are those of no file. A pipe that
    /// a shell names as a file, `r8 <(program)`, is no place, since the next one has its name.
    fn place(&self) -> PathBuf {
        let script = self.script.as_deref().filter(|s| s.is_file());
        let place = script.unwrap_or(Path::new("."));
        std::fs::canonicalize(place).unwrap_or_else(|_| place.into())
    }

    /// The refusal of a request that no terminal can ask about.
    fn not_allowed(
        &self,
        request: &ConsentRequest,
        record: &ConsentRecord,
        place: &Path,
    ) -> NotStarted {
        let refused = ProgramsNotAllowed { request, record };
        let mut error = Diagnostic::condition(&refused, SYNTAX);
        let once = error.suggestions.pop().map_or(String::new(), |s| s.gloss);
        let or = "or allow them for this run alone with";
        let hint = match &self.programs.options.caller {
            ProgramCaller::Script(file) => {
                format!("{once}; {or} `r8 --allow-programs {}`", quoted(file))
            }
            ProgramCaller::Input => format!("{once}; {or} the option `--allow-programs`"),
            ProgramCaller::Prompt => {
                let folder = shown(&place.to_string_lossy());
                format!(
                    "run it once at the prompt of r8 in {folder}, where r8 asks whether it may start them"
                )
            }
        };
        error.suggestions = vec![Suggestion::words(hint)];
        NotStarted::Refused(Box::new(error))
    }

    /// The workflows that the statements of `text` call, each declaration once, in the order of
    /// the first calls. A call takes the last declaration of its name before it. A workflow
    /// whose declaration has an error is left out, since its statement ends the run.
    fn called_workflows(&self, text: &str) -> Vec<DeclaredWorkflow> {
        let mut out: Vec<DeclaredWorkflow> = Vec::new();
        let Ok(script) = parse(text) else {
            return out;
        };
        let mut session = Session::following();
        session.script = self.script.clone();
        // A statement of the text stands at the same position in both lists.
        for (s, of_text) in script.statements().iter().zip(statements(text)) {
            if let StatementKind::Binding { value, .. } | StatementKind::Value(value) = s.kind() {
                each_call(value, &mut |name| {
                    if let Some(w) = session.workflow(name)
                        && !out.iter().any(|o| o.held.def() == w.held.def())
                    {
                        out.push(w.clone());
                    }
                });
            }
            // `again = align` gives a workflow a second name.
            if let StatementKind::Binding { .. } | StatementKind::Workflow(_) = s.kind() {
                session.follow(&of_text, text);
            }
        }
        out
    }
}

/// Gives `take` the name of each call in `v` that can start a workflow. An expression, a rule,
/// an `if`, and the function of `map()` hold calls of the dialect's own functions alone: the
/// parser refuses every other, and with it the script. A step calls no workflow.
fn each_call(v: &Value, take: &mut dyn FnMut(&str)) {
    let calls = match v.kind() {
        ValueKind::Call(c) => std::slice::from_ref(c),
        ValueKind::Pipeline { input, calls, .. } => {
            each_call(input, take);
            calls
        }
        ValueKind::List(items) => return items.iter().for_each(|v| each_call(v, take)),
        ValueKind::Record(entries) => {
            return entries.iter().for_each(|e| each_call(e.value(), take));
        }
        _ => return,
    };
    for c in calls {
        for a in c.arguments() {
            each_call(a.value(), take);
        }
        if c.namespace().is_none() {
            take(c.name().name());
        }
    }
}

/// The time in microseconds since 1970-01-01T00:00:00Z.
fn now() -> i64 {
    let now = SystemTime::now().duration_since(UNIX_EPOCH);
    now.map_or(0, |d| i64::try_from(d.as_micros()).unwrap_or(i64::MAX))
}

#[cfg(all(test, unix))]
mod tests;
