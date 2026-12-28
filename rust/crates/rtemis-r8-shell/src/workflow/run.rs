//! The run of a workflow that a statement calls: what it needs, the question before it starts
//! a program, what it tells as it goes on, and its value.
//!
//! The steps run on a thread of [`rtemis_r8_run`], and the session waits for the end. The value
//! of the call is that of the last step.

use std::cell::RefCell;
use std::path::{Path, PathBuf};
use std::sync::{Arc, PoisonError};
use std::time::{Duration, Instant};

use rtemis_r8::consent::{ConsentRecord, ProgramsNotAllowed};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::workflow_step::{StepCause, StepError};
use rtemis_r8::diagnostic::workflow_step::{run_folder, step_ended, step_running_text};
use rtemis_r8::ir::Logic;
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::progress::run_files_text;
use rtemis_r8::value::workflow_run::RunConsent;
use rtemis_r8::value::{Cell, OwnedFile};
use rtemis_r8_io::{SessionHashes, read_file};
use rtemis_r8_lang::SourceSpan;
use rtemis_r8_run::{
    Event, RunValue, StartFault, WorkflowCall, now, prepare, run_to_end, user_zone,
};

use super::{DeclaredWorkflow, NAMESPACE};
use crate::file_values::ReadLine;
use crate::refusal::Refusal;
use crate::session::{Run, SYNTAX, Session};
use crate::value::Value;

/// The folder of the runs, beside the script that calls the workflow, or in the working folder
/// for a statement of the prompt.
const RUNS: &str = "r8_runs";

/// The least time between two lines of the step that runs, which state its seconds.
const GAP: Duration = Duration::from_secs(1);

/// The step that runs, for its line.
struct Running {
    step: Name,
    number: usize,
    start: Instant,
    /// The time of the last line.
    shown: Instant,
}

impl Session {
    /// `(workflow, arguments, place of the call) -> value`: runs the steps of `w` to the end.
    /// Each input is checked, and each program found, before the question whether the programs
    /// may start.
    pub(super) fn workflow_run(
        &self,
        w: &DeclaredWorkflow,
        arguments: Vec<Cell>,
        at: SourceSpan,
        run: &mut Run<'_>,
    ) -> Result<Value, Refusal> {
        let refused = |error: Diagnostic| Refusal::Record {
            error: Box::new(error),
            at,
        };
        let def = w.held.def();
        let namespace = Name::new(NAMESPACE).expect("name");
        let directory = super::call::folder_of(None);
        let mut runs = super::call::folder_of(self.script.as_deref()).to_path_buf();
        runs.push(RUNS);

        // Ctrl-C ends the reads by an unwind, which leaves the hashes of whole files here.
        let mut hashes = self.hashes.lock().unwrap_or_else(PoisonError::into_inner);
        let text = |read, seconds| run_files_text(def.name.as_str(), read, seconds);
        let mut line = ReadLine::new(&mut *run.sink, &text, Instant::now());
        let report = &mut |bytes| line.add(bytes, Instant::now());
        let mut script = |path: &PathBuf| -> Result<Arc<OwnedFile>, Refusal> {
            let path = path.to_string_lossy();
            let read = read_file(&path, Path::new(""), &[], &mut **hashes, report);
            let read = read.map_err(|state| refused(Diagnostic::condition(&state, SYNTAX)))?;
            Ok(Arc::new(read.0))
        };
        let script = self.script.as_ref().map(&mut script).transpose()?;
        let call = WorkflowCall {
            name: QualifiedName::new(namespace, def.name.clone()),
            def,
            arguments,
            script,
            runs: &runs,
            directory: &directory,
            environment: std::env::vars_os().collect(),
            docs: Arc::clone(&self.declarations),
            zone: user_zone(),
        };
        let prepared = prepare(call, &mut **hashes, report);
        drop(line);
        let prepared = prepared.map_err(|e| refused(e.diagnostic(SYNTAX)))?;

        let request = prepared.request();
        let not_allowed = || {
            let record = &ConsentRecord::default();
            let request = &request;
            refused(Diagnostic::condition(
                &ProgramsNotAllowed { request, record },
                SYNTAX,
            ))
        };
        let consent = match request.workflows.iter().any(|w| !w.steps.is_empty()) {
            true => {
                let by = run.sink.consent(&request).ok_or_else(not_allowed)?;
                Some(RunConsent { by, at: now() })
            }
            false => None,
        };

        // The run takes the hashes, and gives them back at its end.
        let lent = std::mem::replace(&mut *hashes, Box::new(SessionHashes::default()));
        let started = match prepared.start(consent, lent) {
            Ok(started) => started,
            Err(e) => {
                *hashes = e.hashes;
                return Err(match e.fault {
                    StartFault::NotAllowed => not_allowed(),
                    StartFault::Record(e) => refused(e.diagnostic(SYNTAX)),
                    StartFault::System(error) => {
                        let step = def.steps.first().map_or("", |s| s.name.as_str());
                        let cause = StepCause::System {
                            path: None,
                            error: &error,
                        };
                        refused(Diagnostic::condition(&StepError { step, cause }, SYNTAX))
                    }
                });
            }
        };
        let folder = started.folder().to_path_buf();
        let place = run.at;
        let told = RefCell::new((&mut *run.sink, None::<Running>));
        let steps = def.steps.len();
        let end = run_to_end(
            started,
            &mut |event| {
                let (sink, running) = &mut *told.borrow_mut();
                match event {
                    Event::StepStarted { step, position } => {
                        let start = Instant::now();
                        *running = Some(Running {
                            step: step.clone(),
                            number: position + 1,
                            start,
                            shown: start,
                        });
                    }
                    Event::StepEnded(record) => {
                        *running = None;
                        sink.progress("");
                        let position = def
                            .steps
                            .iter()
                            .position(|s| s.name.as_str() == record.step);
                        let number = position.map_or(1, |i| i + 1);
                        // The failure of the call states that of a step.
                        if let Some(end) = record.end() {
                            let message = step_ended(&record.step, end, number, steps);
                            sink.message(&message, place);
                        }
                    }
                    _ => {}
                }
            },
            &mut || {
                let (sink, running) = &mut *told.borrow_mut();
                if let Some(x) = running
                    && x.shown.elapsed() >= GAP
                {
                    x.shown = Instant::now();
                    let seconds = x.start.elapsed().as_secs_f64();
                    sink.progress(&step_running_text(
                        x.step.as_str(),
                        x.number,
                        steps,
                        seconds,
                    ));
                }
                sink.is_interrupted()
            },
        );
        *hashes = end.hashes;
        run.sink.progress("");
        let beside = folder.strip_prefix(&directory).unwrap_or(&folder);
        run.sink.message(&run_folder(beside), run.at);
        match end.result {
            Ok(value) => Ok(value_of(value)),
            Err(e) => Err(refused(e.diagnostic(SYNTAX))),
        }
    }
}

/// The value of a run. A step calls programs, whose results are files and directories, and the
/// declaration refuses a last step of several results.
fn value_of(value: RunValue) -> Value {
    match value {
        RunValue::One(Cell::File(x)) => Value::File(x),
        RunValue::One(Cell::Directory(x)) => Value::Directory(x),
        RunValue::Absent => Value::Constant(Logic::Null),
        value => unreachable!("{value:?}"),
    }
}

#[cfg(test)]
mod tests {
    use std::fs;

    use rtemis_r8::consent::ConsentRequest;
    use rtemis_r8::value::workflow_run::ConsentSource;

    use super::*;
    use crate::script::tests::Directory as Folder;
    use crate::{Failure, Sink, Transcript};

    /// A host that answers the question about the programs, and stops a run where told to.
    #[derive(Default)]
    struct Answers {
        told: Transcript,
        is_allowed: bool,
        /// Whether the user stops the run once a step runs.
        stops: bool,
        /// The programs that each question named.
        asked: Vec<Vec<String>>,
        lines: Vec<String>,
    }

    impl Sink for Answers {
        fn value(&mut self, value: &Value, at: SourceSpan) {
            self.told.value(value, at);
        }

        fn binding(&mut self, line: &Diagnostic, at: SourceSpan) {
            self.told.binding(line, at);
        }

        fn message(&mut self, message: &Diagnostic, at: SourceSpan) {
            self.told.message(message, at);
        }

        fn progress(&mut self, line: &str) {
            self.lines.push(line.to_string());
        }

        fn consent(&mut self, request: &ConsentRequest) -> Option<ConsentSource> {
            let steps = request.workflows.iter().flat_map(|w| &w.steps);
            let programs = steps.flat_map(|s| &s.programs);
            let names = programs.map(|p| p.command.program.to_string());
            self.asked.push(names.collect());
            self.is_allowed.then_some(ConsentSource::Answer)
        }

        fn is_interrupted(&mut self) -> bool {
            self.stops && self.lines.iter().any(|l| l.contains("running"))
        }
    }

    const SCRIPT: &str =
        "workflow ordered(text: File(format = \"csv\"), is_first: logical = false) \
                          -> File {
  sorted = program(\"sort\", [text], stdout = output_file(\"s.txt\"))
  first = program(\"head\", [\"-n\", 1, sorted], stdout = output_file(\"h.txt\"))
  if is_first { first } else { sorted }
}
";

    /// A session of the script `w.r8` in `place`, which declares `ordered()`, beside `a.csv`.
    fn session(place: &Folder) -> Session {
        fs::write(place.file("a.csv"), "b\na\n").expect("a file");
        let script = place.file("w.r8");
        fs::write(&script, SCRIPT).expect("a file");
        let mut session = Session::new();
        session.set_script(Path::new(&script));
        let ran = session.run(SCRIPT, &mut Transcript::default());
        ran.unwrap_or_else(|f| panic!("{}", f.error.headline));
        session
    }

    fn ran(session: &mut Session, text: &str, sink: &mut Answers) -> Result<(), Box<Failure>> {
        session.run(text, sink)
    }

    /// The names of the runs in the folder of `place`.
    fn runs(place: &Folder) -> Vec<String> {
        let Ok(found) = fs::read_dir(place.file(RUNS)) else {
            return Vec::new();
        };
        let names = found.map(|x| x.expect("an entry").file_name().into_string());
        let names = names.map(|n| n.expect("a name"));
        names.filter(|n| n.contains("-ordered-")).collect()
    }

    #[test]
    fn a_call_gives_the_value_of_the_last_step_and_tells_each_step() {
        let place = Folder::new("workflow-run");
        let mut session = session(&place);
        let mut sink = Answers {
            is_allowed: true,
            ..Answers::default()
        };
        let file = place.file("a.csv");
        let text = format!("x = ordered(File({file:?}), is_first = true)\nx");
        ran(&mut session, &text, &mut sink).unwrap_or_else(|f| panic!("{}", f.error.headline));
        let Some(Value::File(x)) = session.get("x") else {
            panic!("a file")
        };
        assert_eq!(fs::read(x.path().expect("a path")).expect("a file"), b"a\n");
        assert_eq!(sink.asked, [["sort", "head"]]);
        let said = sink.told.text();
        assert!(
            said.contains("Step 1 of 3, `sorted`: completed in "),
            "{said}"
        );
        assert!(said.contains("The files of this run are in `"), "{said}");
        let found = runs(&place);
        let [run] = &found[..] else {
            panic!("{found:?}")
        };

        // The next run takes both results again.
        let mut sink = Answers {
            is_allowed: true,
            ..Answers::default()
        };
        let text = format!("File({file:?}) |> ordered()");
        ran(&mut session, &text, &mut sink).unwrap_or_else(|f| panic!("{}", f.error.headline));
        let said = sink.told.text();
        for line in [
            &*format!("Step 1 of 3, `sorted`: r8 used the result of run `{run}` again.\n"),
            "Step 3 of 3, `result`: completed.\n",
            "s.txt",
        ] {
            assert!(said.contains(line), "{said}");
        }
        assert_eq!(runs(&place).len(), 2);
    }

    /// A wrong file is refused before the question, and a no starts nothing.
    #[test]
    fn nothing_starts_before_the_arguments_and_the_answer_are_right() {
        let place = Folder::new("workflow-asked");
        let mut session = session(&place);
        let mut sink = Answers::default();
        let text = format!("ordered(File({:?}))", place.file("w.r8"));
        let refused = ran(&mut session, &text, &mut sink).expect_err("no CSV file");
        assert_eq!(refused.error.code, "value_problems_argument");
        assert!(sink.asked.is_empty());
        let text = format!("1\nordered(File({:?}))", place.file("a.csv"));
        let refused = ran(&mut session, &text, &mut sink).expect_err("a no");
        assert_eq!(refused.error.code, "programs_not_allowed");
        assert_eq!(refused.at.start, 2);
        assert_eq!((sink.asked.len(), runs(&place).len()), (1, 0));
    }

    /// The failure of a program and a stop end the statement, whose name stays unbound. The
    /// hashes that the run held are the session's again.
    #[test]
    fn a_failure_stands_at_its_call() {
        let place = Folder::new("workflow-failed");
        let mut session = session(&place);
        let text = "workflow slow(seconds: string) -> File {\n\
                    program(\"sleep\", [seconds], stdout = output_file(\"s\"))\n}\n";
        let mut sink = Answers {
            is_allowed: true,
            ..Answers::default()
        };
        let text = format!("{text}x = slow(\"a\")");
        let failed = ran(&mut session, &text, &mut sink).expect_err("a failure");
        assert_eq!(failed.error.code, "program_failed");
        let at = failed.at.start as usize..failed.at.end as usize;
        assert_eq!(&text[at], "slow(\"a\")");
        sink.stops = true;
        let stopped = ran(&mut session, "x = slow(\"60\")", &mut sink).expect_err("a stop");
        assert_eq!(stopped.error.code, "step_stopped");
        let running = "Step 1 of 1, `result`: running (0:01 elapsed)";
        assert!(sink.lines.iter().any(|l| l == running), "{:?}", sink.lines);
        assert_eq!(sink.lines.last().map(String::as_str), Some(""));
        assert!(session.get("x").is_none());
        let held = format!("{:?}", session.hashes);
        assert!(held.contains("/sleep"), "{held}");
    }

    /// A workflow that a file declares runs at the prompt after `:run`.
    #[test]
    fn a_workflow_of_a_file_runs_at_the_prompt() {
        let place = Folder::new("workflow-of-file");
        drop(session(&place));
        let mut sink = Answers {
            is_allowed: true,
            ..Answers::default()
        };
        let mut prompt = Session::new();
        let script = place.file("w.r8");
        let ran_file = prompt.run_file(&script, &mut sink, &mut |_| Ok(()));
        ran_file.unwrap_or_else(|e| panic!("{e}"));
        // The runs of the prompt stand in its working folder, which this test leaves alone.
        prompt.set_script(Path::new(&script));
        let text = format!(
            "x = ordered(File({:?}), is_first = true)",
            place.file("a.csv")
        );
        ran(&mut prompt, &text, &mut sink).unwrap_or_else(|f| panic!("{}", f.error.headline));
        assert!(matches!(prompt.get("x"), Some(Value::File(_))));
    }
}
