//! The run of a workflow that a statement calls: what it needs, the question before it starts
//! a program, what it tells as it goes on, and its value.
//!
//! The steps run on a thread of [`rtemis_r8_run`], and the session waits for the end. The value
//! of the call is that of the last step.

use std::cell::RefCell;
use std::path::{Path, PathBuf};
use std::sync::{Arc, PoisonError};
use std::time::{Duration, Instant};

use rtemis_r8::consent::programs_declined;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::workflow_step::{StepCause, StepError};
use rtemis_r8::diagnostic::workflow_step::{run_folder, step_ended, step_rerun, step_running_text};
use rtemis_r8::ir::Logic;
use rtemis_r8::name::Name;
use rtemis_r8::progress::ReadLine;
use rtemis_r8::value::{Cell, OwnedFile};
use rtemis_r8_io::{SessionHashes, read_file};
use rtemis_r8_lang::SourceSpan;
use rtemis_r8_run::{Event, RunValue, StartFault, WorkflowCall, prepare, run_to_end, user_zone};

use super::DeclaredWorkflow;
use crate::file_values::ShownLine;
use crate::programs::NotStarted;
use crate::refusal::Refusal;
use crate::session::{Run, SYNTAX, Session};
use crate::value::Value;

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
        let name = w.held.name().clone();
        let directory = super::call::folder_of(None);
        let runs = self.runs_folder();

        // Ctrl-C ends the reads by an unwind, which leaves the hashes of whole files here.
        let mut hashes = self.hashes.lock().unwrap_or_else(PoisonError::into_inner);
        let mut line = ShownLine {
            sink: &mut *run.sink,
            line: ReadLine::of_run(def.name.as_str(), Instant::now()),
        };
        let report = &mut |bytes| line.add(bytes, Instant::now());
        let mut script = |path: &PathBuf| -> Result<Arc<OwnedFile>, Refusal> {
            let path = path.to_string_lossy();
            let read = read_file(&path, Path::new(""), &[], &mut **hashes, report);
            let read = read.map_err(|state| refused(Diagnostic::condition(&state, SYNTAX)))?;
            Ok(Arc::new(read.0))
        };
        let script = self.script.as_ref().map(&mut script).transpose()?;
        let call = WorkflowCall {
            name: name.clone(),
            def,
            arguments,
            script,
            runs: &runs,
            directory: &directory,
            environment: std::env::vars_os().collect(),
            docs: Arc::clone(&self.declarations),
            zone: user_zone(),
            rerun_all: self.programs.options.rerun_all || self.is_rerun,
            build: rtemis_r8_run::build_id(),
            hash_tables: false,
        };
        let prepared = prepare(call, &mut **hashes, report);
        drop(line);
        let prepared = prepared.map_err(|e| refused(e.diagnostic(SYNTAX)))?;

        let request = prepared.request();
        let consent = self.consent(&request, at, &mut *run.sink);
        let consent = consent.map_err(|e| match e {
            NotStarted::Declined => refused(programs_declined(&name, SYNTAX)),
            NotStarted::Refused(error) => refused(*error),
        })?;

        let on_code_change = self.on_code_change(&request, &name, &mut *run.sink);
        let on_code_change = on_code_change.map_err(|error| refused(*error))?;

        // The run takes the hashes, and gives them back at its end.
        let lent = std::mem::replace(&mut *hashes, Box::new(SessionHashes::default()));
        let started = match prepared.start(consent, on_code_change, lent) {
            Ok(started) => started,
            Err(e) => {
                *hashes = e.hashes;
                return Err(match e.fault {
                    StartFault::NotAllowed | StartFault::ChangeNotAnswered => {
                        unreachable!("answered")
                    }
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
                    Event::StepStarted {
                        step,
                        position,
                        reason,
                    } => {
                        if let Some(reason) = &reason {
                            let reason = reason.text(SYNTAX);
                            let number = position + 1;
                            let message = step_rerun(step.as_str(), &reason, number, steps);
                            sink.message(&message, place);
                        }
                        let start = Instant::now();
                        *running = Some(Running {
                            step: step.clone(),
                            number: position + 1,
                            start,
                            shown: start,
                        });
                    }
                    Event::StepNoted { notes, .. } => {
                        for message in notes.diagnostics(SYNTAX) {
                            sink.message(&message, place);
                        }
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

/// The value of a run. A step calls programs, whose results are files and directories, or a
/// function of tables, and the declaration refuses a last step of several results.
fn value_of(value: RunValue) -> Value {
    match value {
        RunValue::One(Cell::File(x)) => Value::File(x),
        RunValue::One(Cell::Directory(x)) => Value::Directory(x),
        RunValue::One(Cell::Table(x)) => Value::Table(Arc::unwrap_or_clone(x)),
        RunValue::Absent => Value::Constant(Logic::Null),
        value => unreachable!("{value:?}"),
    }
}

#[cfg(test)]
mod tests {
    use std::fs;

    use rtemis_r8::ir::{
        Action, Argument, Constant, FieldPath, Literal, ParamDef, StepValue, WorkflowDef,
    };
    use rtemis_r8::registry::Registry;
    use rtemis_r8::value::OwnedList;
    use rtemis_r8::value::workflow_run::{
        Names, Recorded, RecordedValue, RerunReason, StepStatus, WorkflowRun,
    };
    use rtemis_r8_run::{PrepareError, RunError};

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
        /// The text of each question.
        asked: Vec<String>,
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

        fn ask(&mut self, text: &str) -> Option<bool> {
            self.asked.push(text.to_string());
            Some(self.is_allowed)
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

    /// The record of the one run of the workflow `name` in `place`.
    fn record(place: &Folder, name: &str) -> WorkflowRun {
        let found = fs::read_dir(place.file("r8_runs")).expect("runs").flatten();
        let mut found = found
            .map(|x| x.path())
            .filter(|p| p.join("run.r8d").is_file());
        let run = found.find(|p| p.to_string_lossy().contains(&format!("-{name}-")));
        let path = run.expect("a run").join("run.r8d");
        let mut file = rtemis_r8::r8d::open_file(&path).expect("a file");
        let read = Cell::from_file(&mut file, &Registry::new().snapshot());
        let Ok((Cell::Value(x), _)) = read else {
            panic!("a record")
        };
        WorkflowRun::of(&x).expect("a record of a run")
    }

    /// The names of the runs in the folder of `place`.
    fn runs(place: &Folder) -> Vec<String> {
        let Ok(found) = fs::read_dir(place.file("r8_runs")) else {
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
        let [question] = &sink.asked[..] else {
            panic!("{:?}", sink.asked)
        };
        assert!(question.contains("2 programs"), "{question}");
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

        // The next run takes both results again, and the answer.
        let mut sink = Answers {
            is_allowed: true,
            ..Answers::default()
        };
        let text = format!("File({file:?}) |> ordered()");
        ran(&mut session, &text, &mut sink).unwrap_or_else(|f| panic!("{}", f.error.headline));
        let said = sink.told.text();
        for line in [
            &*format!(
                "Step 1 of 3, `sorted`: not started again, since r8 has its result from the earlier run `{run}`.\n"
            ),
            "Step 3 of 3, `result`: completed.\n",
            "s.txt",
        ] {
            assert!(said.contains(line), "{said}");
        }
        assert!(sink.asked.is_empty());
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
        assert_eq!(
            refused.error.headline,
            "You answered no, so r8 did not start the programs that `ordered` runs."
        );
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
        let detail = failed.error.detail.as_deref().unwrap_or_default();
        let line = "To try the step in a terminal:\n    cd ";
        assert!(detail.contains(line), "{detail}");
        assert!(detail.ends_with("/work\n    sleep a > s"), "{detail}");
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

    /// A session whose script is in `place`, beside the file `a.csv` of the text `csv`, that ran
    /// `text`, in which `@a` stands for the file.
    fn ran_in(
        place: &Folder,
        csv: &str,
        text: &str,
    ) -> (Session, Answers, Result<(), Box<Failure>>) {
        fs::write(place.file("a.csv"), csv).expect("a file");
        fs::write(place.file("w.r8"), "").expect("a file");
        let mut session = Session::new();
        session.set_script(Path::new(&place.file("w.r8")));
        let mut sink = Answers {
            is_allowed: true,
            ..Answers::default()
        };
        let text = text.replace("@a", &format!("File({:?})", place.file("a.csv")));
        let end = ran(&mut session, &text, &mut sink);
        (session, sink, end)
    }

    /// The edit of a step of several calls writes each call as a step, and the workflow then gives
    /// what the calls give outside of one.
    #[test]
    fn a_step_of_several_calls_becomes_steps() {
        let place = Folder::new("workflow-one-call");
        let csv = "site,crp\na,4\nb,120\na,200\nb,180\n";
        let last = "write_table(high, output_file(\"o.csv\"))";
        let write = |step: &str| format!("{step}\n  {last}");
        let by_site = "summarize(high_filter, {n: n()}, by = site)";
        for (steps, expected, made) in [
            (
                write("high = labs |> filter(crp > 100) |> summarize({n: n()}, by = site)"),
                write(&format!(
                    "high_filter = filter(labs, crp > 100)\n  high = {by_site}"
                )),
                "site,n\na,1\nb,2\n",
            ),
            (
                write("high = summarize(filter(labs, crp > 100), {n: n()}, by = site)"),
                write(&format!(
                    "high_filter = filter(labs, crp > 100)\n  high = {by_site}"
                )),
                "site,n\na,1\nb,2\n",
            ),
            (
                write(
                    "high = labs |>\n    filter(crp > 100) |>\n    filter(crp < 190) |>\n    \
                     sort(crp)",
                ),
                write(
                    "high_filter = filter(labs, crp > 100)\n  \
                     high_filter_2 = filter(high_filter, crp < 190)\n  \
                     high = sort(high_filter_2, crp)",
                ),
                "site,crp\nb,120\nb,180\n",
            ),
            (
                write("high = join(labs, y = summarize(labs, {n: n()}, by = site), by = site)"),
                write(
                    "high_summarize = summarize(labs, {n: n()}, by = site)\n  \
                     high = join(labs, y = high_summarize, by = site)",
                ),
                "site,crp,n\na,4,2\nb,120,2\na,200,2\nb,180,2\n",
            ),
            (
                "labs |> filter(crp > 190) |> write_table(output_file(\"o.csv\"))".into(),
                "result_filter = filter(labs, crp > 190)\n  \
                 write_table(result_filter, output_file(\"o.csv\"))"
                    .into(),
                "site,crp\na,200\n",
            ),
        ] {
            let whole = |steps: &str| {
                format!(
                    "workflow w(a: File) -> File {{\n  labs = read_table(a)\n  {steps}\n}}\n\
                     x = w(@a)"
                )
            };
            // The file that `@a` names stands after the edit.
            let mut text = whole(&steps);
            let (_, _, end) = ran_in(&place, csv, &text);
            let failure = end.expect_err(&steps);
            let correction = failure.correction.unwrap_or_else(|| panic!("{steps}"));
            let at = correction.at.start as usize..correction.at.end as usize;
            text.replace_range(at, &correction.new);
            assert_eq!(text, whole(&expected));
            let hint = failure.error.suggestions[0].text(SYNTAX);
            assert!(hint.ends_with(&correction.line), "{hint}");
            let (mut session, _, end) = ran_in(&place, csv, &text);
            end.unwrap_or_else(|f| panic!("{text}: {:?}", f.error));
            // A reader takes the result of a run by its name.
            let read = session.run("made = read_table(x)", &mut Transcript::default());
            read.unwrap_or_else(|f| panic!("{:?}", f.error));
            let Some(Value::File(x)) = session.get("x") else {
                panic!("a file")
            };
            let path = x.path().expect("a path");
            assert_eq!(fs::read_to_string(path).expect("a file"), made);
        }
    }

    /// The end of a run of `def`, a definition that r8's text does not write, with `arguments`.
    fn ran_as(
        session: &Session,
        place: &Folder,
        def: &WorkflowDef,
        arguments: Vec<Cell>,
        build: Option<&str>,
    ) -> Result<rtemis_r8_run::RunEnd, PrepareError> {
        ran_by(session, place, def, arguments, build, (false, true))
    }

    /// The same, where `rerun_all` and `hash_tables` are the pair `asks`.
    fn ran_by(
        session: &Session,
        place: &Folder,
        def: &WorkflowDef,
        arguments: Vec<Cell>,
        build: Option<&str>,
        asks: (bool, bool),
    ) -> Result<rtemis_r8_run::RunEnd, PrepareError> {
        let runs = PathBuf::from(place.file("own"));
        let name = format!("global::{}", def.name);
        let call = WorkflowCall {
            name: rtemis_r8::name::QualifiedName::parse(&name).expect("a name"),
            def,
            arguments,
            script: None,
            runs: &runs,
            directory: Path::new("/"),
            environment: Vec::new(),
            docs: Arc::clone(&session.declarations),
            zone: None,
            rerun_all: asks.0,
            build,
            hash_tables: asks.1,
        };
        let mut hashes = SessionHashes::default();
        let prepared = prepare(call, &mut hashes, &mut |_| {})?;
        let started = prepared.start(None, None, Box::new(hashes)).expect("a run");
        Ok(*run_to_end(started, &mut |_| {}, &mut || false))
    }

    const LAST: &str = "program(\"cat\", [a], stdout = output_file(\"out.csv\"))";

    /// A step that calls a function of tables gives the table of the call outside a workflow,
    /// also with a value of a parameter. The summary of an array in a condition has its value,
    /// and the messages of each call are told.
    #[test]
    fn a_step_gives_the_table_of_its_function() {
        let place = Folder::new("workflow-tables");
        let csv = "site,crp,note\na,4,x\nb,12,NA\na,20,y\nb,NA,z\n";
        let steps = [
            "labs = read_table(a, delimiter = mark)",
            "high = labs |> filter(crp > mean([2, 8]) ?? false)",
            "all = join(high, labs, suffix_y = \"_y\", by = site, relationship = \"many_to_many\")",
            "sites = all |> summarize({n: n(), top: max(crp_y, skip_missing = true)}, by = site)",
            "marked = sites |> set({half: top / 2}, unit = {half: \"mg/L\"})",
            "kept = marked |> filter(true)",
            "few = kept |> select([site, each(base_type = \"double\")])",
        ]
        .join("\n");
        let text = format!(
            "workflow by_site(a: File, mark: string) -> File {{\n{steps}\n{LAST}\n}}\n\
             x = by_site(@a, \",\")"
        );
        let (mut session, sink, end) = ran_in(&place, csv, &text);
        end.unwrap_or_else(|f| panic!("{:?}", f.error));
        let said = sink.told.text();
        for line in [
            "Step 1 of 8, `labs`: completed in ",
            "Step 7 of 8, `few`: completed in ",
        ] {
            assert!(said.contains(line), "{said}");
        }
        let outside = steps.replace("mark)", "\",\")");
        let outside = outside.replace("(a,", &format!("({:?},", place.file("a.csv")));
        let mut own = Transcript::default();
        (session.run(&outside, &mut own)).unwrap_or_else(|f| panic!("{:?}", f.error));
        let of_filter = "The condition reads no column, so all 2 rows were kept.";
        assert!(own.text().contains(of_filter), "{}", own.text());
        assert!(said.contains(of_filter), "{said}");

        // The workflow without its last step gives the table of the one before.
        let mut def = session
            .workflow("by_site")
            .expect("declared")
            .held
            .def()
            .clone();
        def.steps.pop();
        def.return_type = None;
        let Some(Value::File(a)) = session.get("x") else {
            panic!("a file")
        };
        let arguments = vec![Cell::File(a.clone()), Cell::Text(",".into())];
        let end = ran_as(&session, &place, &def, arguments, Some("1.0.0")).expect("a plan");
        let Value::Table(made) = value_of(end.result.expect("a value")) else {
            panic!("a table")
        };
        assert_eq!((made.rows(), made.columns().len()), (2, 2));
        let Some(Value::Table(same)) = session.get("few") else {
            panic!("a table")
        };
        assert_eq!(&made, same);
    }

    /// The table of a step is computed once a step that runs reads it. Where an `if` leaves its
    /// reader out it is not computed, and one that no step reads is computed at the end.
    #[test]
    fn a_table_that_no_step_needs_is_not_computed() {
        let place = Folder::new("workflow-pull");
        let text = format!(
            "workflow pulled(a: File, is_all: logical) -> File {{\n\
             labs = read_table(a)\n\
             high = filter(labs, crp > 5)\n\
             chosen = if is_all {{ labs }} else {{ high }}\n\
             ordered = sort(chosen, crp)\n\
             {LAST}\n}}\nx = pulled(@a, is_all = true)\n\
             x = pulled(@a, is_all = false)"
        );
        let (_, sink, end) = ran_in(&place, "crp\n4\n12\n", &text);
        end.unwrap_or_else(|f| panic!("{:?}", f.error));
        let said = sink.told.text();
        let line = "Step 2 of 5, `high`: not computed, since no other step that ran uses it.";
        assert_eq!(said.matches(line).count(), 1, "{said}");
        assert_eq!(
            said.matches("`ordered`: completed in ").count(),
            2,
            "{said}"
        );
        // The program reads no table, and the last table is computed after it.
        let at = |line: &str| said.find(line).unwrap_or_else(|| panic!("{said}"));
        assert!(at("`result`: completed in ") < at("`ordered`: completed in "));
    }

    /// The record of a step states what it read and the extent of its table. The table of a
    /// sensitive column stays sensitive once the column is dropped, and the record holds
    /// neither its extent nor that of a table made from it.
    #[test]
    fn a_table_made_from_a_sensitive_one_is_withheld() {
        let place = Folder::new("workflow-sensitive");
        let text = format!(
            "workflow marked(a: File) -> File {{\n\
             labs = read_table(a)\n\
             own = set(labs, sensitive = {{id: true}})\n\
             open = drop(own, id)\n\
             ordered = sort(open, crp)\n\
             {LAST}\n}}\nx = marked(@a)"
        );
        let (_, _, end) = ran_in(&place, "id,crp\n1,4\n2,12\n", &text);
        end.unwrap_or_else(|f| panic!("{:?}", f.error));
        let steps = &record(&place, "marked").steps[..4];
        let values: Vec<_> = steps.iter().map(|s| s.results[0].value.clone()).collect();
        let withheld = RecordedValue::Withheld;
        let extent = RecordedValue::Described {
            kind: "a table of 2 rows and 2 columns".into(),
        };
        let expected = [extent, withheld.clone(), withheld.clone(), withheld.clone()];
        assert_eq!(values, expected);
        assert!(steps.iter().all(|s| s.results[0].hash.is_none()));
        let input = |i: usize| (&*steps[i].inputs[0].name, &steps[i].inputs[0].value);
        assert!(matches!(input(0), ("a", RecordedValue::File { .. })));
        assert_eq!(input(3), ("open", &withheld));
    }

    /// The record of a step holds the key that its table has as its origin, that of a sensitive
    /// table included, and the content hash of a table that is not sensitive where the call
    /// asks for it.
    #[test]
    fn a_record_holds_the_key_and_the_hash_of_a_table() {
        let place = Folder::new("workflow-keys");
        let text = format!(
            "workflow marked(a: File) -> File {{\n\
             labs = read_table(a)\n\
             high = filter(labs, crp > 5)\n\
             own = set(labs, sensitive = {{id: true}})\n\
             open = drop(own, id)\n\
             {LAST}\n}}\nx = marked(@a)"
        );
        let (session, _, end) = ran_in(&place, "id,crp\n1,4\n2,12\n", &text);
        end.unwrap_or_else(|f| panic!("{:?}", f.error));
        let steps = &record(&place, "marked").steps;
        assert!(steps[..4].iter().all(|s| s.key.is_none()));

        let mut def = (session.workflow("marked").expect("declared").held.def()).clone();
        def.steps.pop();
        def.return_type = None;
        let Some(Value::File(a)) = session.get("x") else {
            panic!("a file")
        };
        let run = || {
            let arguments = vec![Cell::File(a.clone())];
            let end = ran_as(&session, &place, &def, arguments, Some("1.0.0")).expect("a plan");
            assert!(end.result.is_ok());
            end.record
        };
        let record = run();
        let names: Vec<_> = record.settings.0.iter().map(|(n, _)| &**n).collect();
        assert_eq!(names, ["math_library", "system"]);
        let of = |record: &WorkflowRun| -> Vec<_> {
            let steps = record.steps.iter();
            steps
                .map(|s| (s.key.clone(), s.results[0].hash.clone()))
                .collect()
        };
        let own = of(&record);
        assert!(own.iter().all(|(key, _)| key.is_some()));
        let is_hashed: Vec<_> = own.iter().map(|(_, hash)| hash.is_some()).collect();
        assert_eq!(is_hashed, [true, true, false, false]);
        assert_ne!(own[0], own[1]);
        assert_eq!(of(&run()), own);
    }

    /// A step writes a table to a file of the run, which the next run takes without computing
    /// the table. Another build, another table, and a file that has gone write it again, each
    /// with its reason. A build without an identity writes in each run.
    #[test]
    fn a_table_is_written_once() {
        let place = Folder::new("workflow-write");
        let text = "workflow kept(a: File) -> File {\n\
                    labs = read_table(a)\n\
                    high = filter(labs, crp > 5)\n\
                    high |> write_table(output_file(\"high.csv\"), descriptor = true)\n}\n\
                    x = kept(@a)\nx = kept(@a)";
        let (session, sink, end) = ran_in(&place, "id,crp\n1,4\n2,12\n", text);
        end.unwrap_or_else(|f| panic!("{:?}", f.error));
        let said = sink.told.text();
        assert_eq!(said.matches("`result`: completed in ").count(), 2, "{said}");
        assert!(
            sink.asked.is_empty() && !said.contains("runs again"),
            "{said}"
        );

        let def = session.workflow("kept").expect("declared").held.def();
        let own = |def: &WorkflowDef, build: &str| {
            let mut hashes = SessionHashes::default();
            let path = place.file("a.csv");
            let read = read_file(&path, Path::new(""), &[], &mut hashes, &mut |_| {});
            let file = Cell::File(Arc::new(read.expect("a file").0));
            let arguments = vec![file];
            let end = ran_as(&session, &place, def, arguments, Some(build)).expect("a plan");
            let Ok(RunValue::One(Cell::File(x))) = &end.result else {
                panic!("{:?}", end.result)
            };
            let steps = end.record.steps.iter();
            let states: Vec<_> = steps.map(|s| s.status.clone()).collect();
            (x.clone(), states, end.record.steps[2].rerun_reason.clone())
        };
        use StepStatus::{Completed, NotComputed, Reused};
        let ran = vec![Completed, Completed, Completed];
        let taken = (vec![NotComputed, NotComputed, Reused], None);
        let (file, states, reason) = own(def, "1");
        assert_eq!((states, reason), (ran.clone(), None));
        let path = PathBuf::from(file.path().expect("a path"));
        assert_eq!(fs::read_to_string(&path).expect("a file"), "id,crp\n2,12\n");
        assert!(
            fs::metadata(&path)
                .expect("a file")
                .permissions()
                .readonly()
        );
        assert_eq!(&*file.secondary_files()[0].0, ".r8h");
        let (again, states, reason) = own(def, "1");
        assert_eq!((states, reason), taken);
        assert_eq!(again.path(), file.path());

        let names = |name: &str| Names(vec![name.into()]);
        let (_, states, reason) = own(def, "2");
        assert_eq!((states, reason), (ran.clone(), Some(RerunReason::Build)));
        // The step before the write reads the file, whose contents changed at its path.
        fs::write(place.file("a.csv"), "id,crp\n1,4\n2,14\n").expect("a file");
        let input = RerunReason::Input {
            names: names("high"),
        };
        let (file, states, reason) = own(def, "2");
        assert_eq!((states, reason), (ran.clone(), Some(input)));
        let mut other = def.clone();
        let StepValue::Always(Action::Call(call)) = &mut other.steps[2].value else {
            panic!("a call")
        };
        call.args.retain(|(n, _)| &**n != "descriptor");
        let call = RerunReason::Call {
            names: names("write_table"),
        };
        let (_, states, reason) = own(&other, "2");
        assert_eq!((states, reason), (ran.clone(), Some(call)));
        let beside = format!("{}.r8h", file.path().expect("a path"));
        assert_eq!((own(def, "2").1), taken.0);
        fs::remove_file(beside).expect("the file goes");
        let (_, states, reason) = own(def, "2");
        assert_eq!((states, reason), (ran, Some(RerunReason::Result)));
    }

    /// A table that no step reads is computed in the first run, which finds a mistake in its
    /// call, and again where a later run cannot rely on that.
    #[test]
    fn a_table_that_no_step_reads_is_computed_once() {
        let place = Folder::new("workflow-unread");
        let text = "workflow kept(a: File) -> File {\n\
                    labs = read_table(a)\n\
                    own = set(labs, sensitive = {id: true})\n\
                    high = filter(labs, crp > 5)\n\
                    write_table(labs, output_file(\"b.csv\"))\n}\nx = kept(@a)";
        let (session, _, end) = ran_in(&place, "id,crp\n1,4\n2,12\n", text);
        end.unwrap_or_else(|f| panic!("{:?}", f.error));
        let def = session.workflow("kept").expect("declared").held.def();
        let of = |build: Option<&str>, asks: (bool, bool)| {
            let mut hashes = SessionHashes::default();
            let path = place.file("a.csv");
            let read = read_file(&path, Path::new(""), &[], &mut hashes, &mut |_| {});
            let file = Cell::File(Arc::new(read.expect("a file").0));
            let end = ran_by(&session, &place, def, vec![file], build, asks).expect("a plan");
            assert!(end.result.is_ok(), "{:?}", end.result);
            let states: Vec<_> = end.record.steps.iter().map(|s| s.status.clone()).collect();
            (states, end.record.steps[2].clone())
        };
        use StepStatus::{Completed, NotComputed, Reused};
        let computed = vec![Completed, Completed, Completed, Reused];
        let plain = (false, false);
        let first = of(Some("1"), plain);
        assert_eq!(first.0, [Completed, Completed, Completed, Completed]);
        // The table with a sensitive column has a key of the call, which reads no cell.
        let taken = [NotComputed, NotComputed, NotComputed, Reused];
        for _ in 0..2 {
            let (states, high) = of(Some("1"), plain);
            assert_eq!(states, taken);
            assert_eq!(high.reused_from.as_ref(), Some(&first.1.run));
        }
        // Every step runs, a call that asks for hashes, and a build without an identity.
        let every = vec![Completed; 4];
        assert_eq!(of(Some("1"), (true, false)).0, every);
        assert_eq!(of(Some("1"), (false, true)).0, computed);
        assert_eq!(of(None, plain).0, every);
        let last = of(Some("1"), plain).1.reused_from.expect("a run");
        fs::remove_dir_all(PathBuf::from(place.file("own")).join(last)).expect("a run");
        assert_eq!(of(Some("1"), plain).0[2], Completed);
        fs::write(place.file("a.csv"), "id,crp\n1,4\n2,14\n").expect("a file");
        assert_eq!(of(Some("1"), plain).0, every);
    }

    /// A step that reads a sensitive value has no key, so that each run computes its table.
    #[test]
    fn a_table_of_a_sensitive_value_is_computed_in_each_run() {
        use rtemis_r8::value::OwnedValue;
        let place = Folder::new("workflow-unread-sensitive");
        let text = "workflow kept(a: File, mark: string) -> File {\n\
                    labs = read_table(a)\n\
                    own = read_table(a, delimiter = mark)\n\
                    write_table(labs, output_file(\"b.csv\"))\n}\nx = kept(@a, mark = \",\")";
        let (mut session, _, end) = ran_in(&place, "id,crp\n1,4\n", text);
        end.unwrap_or_else(|f| panic!("{:?}", f.error));
        let held = r#"{"$ir": 1, "namespace": "pa", "types": [{"kind": "struct", "name": "Held",
            "version": 1, "fields": [
                {"name": "mark", "type": {"kind": "character"}, "sensitive": true}]}]}"#;
        let held = rtemis_r8::ir::IrDocument::from_json(held, &rtemis_r8::rules::NoLookup);
        let held = held.expect("a document").types.remove(0);
        let registry = Registry::new();
        let namespace = rtemis_r8::name::Name::new("pa").expect("a name");
        registry.declare_type(&namespace, held).expect("a type");
        session.declarations = registry.snapshot();
        let docs = &session.declarations;
        let q = rtemis_r8::name::QualifiedName::parse("pa::Held").expect("a name");
        let ty = docs.value_type(&q).expect("the type");
        let made = OwnedValue::construct(
            &ty,
            0,
            vec![Cell::Text(",".into())],
            docs,
            Default::default(),
        );
        let mark = Cell::Value(made.expect("a value").0);

        let mut def = session
            .workflow("kept")
            .expect("declared")
            .held
            .def()
            .clone();
        let ParamDef::Full(param) = &mut def.params[1] else {
            panic!("a typed parameter")
        };
        param.ty =
            serde_json::from_str(r#"{"kind": "named", "name": "pa::Held"}"#).expect("a type");
        let StepValue::Always(Action::Call(call)) = &mut def.steps[1].value else {
            panic!("a call")
        };
        let of_mark = FieldPath::new(&["mark", "mark"]).expect("a path");
        call.args.last_mut().expect("an argument").1 = Argument::Source(of_mark);
        let Some(Value::File(a)) = session.get("x") else {
            panic!("a file")
        };
        use StepStatus::{Completed, NotComputed, Reused};
        for (labs, written) in [
            (Completed, Completed),
            (NotComputed, Reused),
            (NotComputed, Reused),
        ] {
            let arguments = vec![Cell::File(a.clone()), mark.clone()];
            let asks = (false, false);
            let end = ran_by(&session, &place, &def, arguments, Some("1"), asks).expect("a plan");
            assert!(end.result.is_ok(), "{:?}", end.result);
            let states = end.record.steps.iter().map(|s| s.status.clone());
            assert_eq!(states.collect::<Vec<_>>(), [labs, Completed, written]);
            assert_eq!(end.record.steps[1].key, None);
        }
    }

    /// A step refuses to write a sensitive column with the words of the function, and writes a
    /// table without one. A write to a path of its own, which another host states, is refused
    /// before the run.
    #[test]
    fn a_write_of_a_sensitive_column_is_refused() {
        let place = Folder::new("workflow-write-refused");
        let of = |table: &str| {
            format!(
                "workflow marked(a: File) -> File {{\n\
                 labs = read_table(a)\n\
                 own = set(labs, sensitive = {{id: true}})\n\
                 open = drop(own, id)\n\
                 write_table({table}, output_file(\"b.csv\"))\n}}\nx = marked(@a)"
            )
        };
        let csv = "id,crp\n1,4\n";
        let (_, _, end) = ran_in(&place, csv, &of("own"));
        let failed = end.expect_err("a sensitive column").error;
        assert_eq!(failed.code, "columns_sensitive");
        let detail = failed.detail.as_deref().unwrap_or_default();
        assert!(
            detail.contains("The step `result` calls `write_table()`."),
            "{detail}"
        );
        let (session, _, end) = ran_in(&place, csv, &of("open"));
        end.unwrap_or_else(|f| panic!("{:?}", f.error));

        let mut def = session
            .workflow("marked")
            .expect("declared")
            .held
            .def()
            .clone();
        let StepValue::Always(Action::Call(call)) = &mut def.steps[3].value else {
            panic!("a call")
        };
        let Some(Argument::Constant(Constant::Value { value, .. })) = call
            .args
            .iter_mut()
            .find(|(n, _)| &**n == "file")
            .map(|(_, a)| a)
        else {
            panic!("a name")
        };
        *value = Literal::Character("/data/study/b.csv".into());
        let Some(Value::File(a)) = session.get("x") else {
            panic!("a file")
        };
        let error = ran_as(&session, &place, &def, vec![Cell::File(a.clone())], None);
        let error = RunError::Plan(error.expect_err("a path")).diagnostic(SYNTAX);
        assert_eq!(error.code, "step_unsupported", "{error:?}");
    }

    /// The refusal of a function ends the run with the function's own words and the step. A
    /// table that no step reads is refused as well, and a step that reads the refused one has
    /// not started.
    #[test]
    fn a_refused_function_ends_the_run_at_its_step() {
        let place = Folder::new("workflow-refused");
        let text = format!(
            "workflow wrong(a: File) -> File {{\n\
             labs = read_table(a)\n\
             high = filter(labs, crpp > 5)\n\
             ordered = sort(high, crp)\n\
             {LAST}\n}}\nx = wrong(@a)"
        );
        let (_, _, end) = ran_in(&place, "crp\n4\n", &text);
        let failed = end.expect_err("no column");
        assert_eq!(failed.error.headline, "The table has no column `crpp`.");
        let detail = failed.error.detail.as_deref().unwrap_or_default();
        assert!(
            detail.contains("The step `high` calls `filter()`."),
            "{detail}"
        );
        let record = record(&place, "wrong");
        let states: Vec<_> = record.steps.iter().map(|s| s.status.clone()).collect();
        use StepStatus::{Completed, Failed, Pending};
        assert_eq!(states, [Completed, Failed, Pending, Completed]);
        let recorded = record.steps[1].failure.as_ref().map(|f| &*f.message);
        assert_eq!(recorded, Some(&*failed.error.headline));
    }

    /// A logical of a workflow is the `skip_missing` of an aggregate, as if it were written.
    #[test]
    fn skip_missing_takes_a_logical_of_the_workflow() {
        let place = Folder::new("workflow-flag");
        let text = "workflow means(a: File, flag: logical) -> File {\n\
             labs = read_table(a)\n\
             m = labs |> summarize({m: mean(crp, skip_missing = @flag)}, by = site)\n\
             out = write_table(m, output_file(\"out.csv\"))\n}\n\
             x = means(@a, flag = true)\n\
             y = means(@a, flag = false)";
        let (session, _, end) = ran_in(&place, "site,crp\na,4\na,\nb,12\n", text);
        end.unwrap_or_else(|f| panic!("{:?}", f.error));
        let made = |name: &str| {
            let Some(Value::File(x)) = session.get(name) else {
                panic!("a file")
            };
            fs::read_to_string(x.path().expect("a path")).expect("a file")
        };
        assert_eq!(made("x"), "site,m\na,4\nb,12\n");
        assert_eq!(made("y"), "site,m\na,\nb,12\n");
    }

    /// A condition and a calculation take the values of parameters, as if each were written, and
    /// a change of one runs the steps again that read it.
    #[test]
    fn an_expression_of_a_step_takes_the_values_of_parameters() {
        let place = Folder::new("workflow-values");
        let csv = "site,crp\na,4\nb,12\na,20\nc,30\n";
        let steps = |least: &str, sites: &str, by: &str| {
            format!(
                "labs = read_table(a)\n\
                 high = labs |> filter(crp >= {least} && site in {sites})\n\
                 shares = high |> set({{share: crp / {by}}})\n\
                 out = write_table(shares, output_file(\"out.csv\"))"
            )
        };
        let text = format!(
            "workflow named(a: File, least: integer, sites: Array<string>, by: double) -> File {{\n{}\n}}\n\
             workflow written(a: File) -> File {{\n{}\n}}\n\
             x = named(@a, least = 12, sites = [\"a\", \"b\"], by = 0.5)\n\
             y = written(@a)\n\
             z = named(@a, least = 20, sites = [\"a\", \"b\"], by = 0.5)",
            steps("@least", "@sites", "@by"),
            steps("12", "[\"a\", \"b\"]", "0.5"),
        );
        let (session, _, end) = ran_in(&place, csv, &text);
        end.unwrap_or_else(|f| panic!("{:?}", f.error));
        let made = |name: &str| {
            let Some(Value::File(x)) = session.get(name) else {
                panic!("a file")
            };
            fs::read_to_string(x.path().expect("a path")).expect("a file")
        };
        assert_eq!(made("x"), "site,crp,share\nb,12,24\na,20,40\n");
        assert_eq!(made("y"), made("x"));
        assert_eq!(made("z"), "site,crp,share\na,20,40\n");
        let step = &record(&place, "named").steps[1];
        let inputs: Vec<&str> = step.inputs.iter().map(|x| &*x.name).collect();
        // The record of a run holds no list.
        assert_eq!(inputs, ["labs", "least"]);

        // Each value that no expression holds is refused before the run.
        let def = session.workflow("named").expect("declared").held.def();
        let Some(Value::File(a)) = session.get("x") else {
            panic!("a file")
        };
        let sites = || {
            let items = vec![Cell::Text("a".into())];
            Cell::List(Arc::new(OwnedList::new(items).expect("a list")))
        };
        let refused = |least: Cell, by: f64| {
            let arguments = vec![Cell::File(a.clone()), least, sites(), Cell::Double(by)];
            let error = ran_as(&session, &place, def, arguments, None).expect_err("a refusal");
            RunError::Plan(error).diagnostic(SYNTAX)
        };
        for (by, found) in [(f64::NAN, "`NaN`"), (f64::INFINITY, "`Inf`")] {
            let error = refused(Cell::Integer(1), by);
            let expected = format!(
                "`by` must be one value or a list of values in the step `shares`, not {found}."
            );
            assert_eq!(error.headline, expected);
        }
        let error = refused(Cell::Missing, 1.0);
        assert_eq!(error.code, "step_value_absent", "{error:?}");
    }

    /// A step that reads the table of an `if` without an `else`, which another host writes, is
    /// refused before the run where the condition does not hold.
    #[test]
    fn a_function_without_its_table_is_refused() {
        let place = Folder::new("workflow-without");
        let text = format!(
            "workflow part(a: File, is_read: logical) -> File {{\n\
             labs = read_table(a)\n\
             part = if is_read {{ labs }} else {{ labs }}\n\
             ordered = sort(part, crp)\n\
             {LAST}\n}}\nx = part(@a, is_read = true)"
        );
        let (session, _, end) = ran_in(&place, "crp\n4\n", &text);
        end.unwrap_or_else(|f| panic!("{:?}", f.error));
        let mut def = (session.workflow("part").expect("declared").held.def()).clone();
        let StepValue::If { otherwise, .. } = &mut def.steps[1].value else {
            panic!("a condition")
        };
        *otherwise = None;
        let Some(Value::File(a)) = session.get("x") else {
            panic!("a file")
        };
        let arguments = vec![Cell::File(a.clone()), Cell::Logical(false)];
        let error = ran_as(&session, &place, &def, arguments, Some("1.0.0")).expect_err("no table");
        let error = RunError::Plan(error).diagnostic(SYNTAX);
        assert_eq!(error.code, "step_value_absent", "{error:?}");
    }

    /// `:rerun-all` holds for its statement alone, whose text the log keeps.
    #[test]
    fn a_statement_runs_each_step_again_on_request() {
        let place = Folder::new("workflow-rerun");
        let mut session = session(&place);
        let mut say = |text: &str| {
            let mut sink = Answers {
                is_allowed: true,
                ..Answers::default()
            };
            let ran = match text.starts_with(':') {
                true => session.rerun_all(text, &mut sink),
                false => session.run(text, &mut sink),
            };
            ran.unwrap_or_else(|f| panic!("{}", f.error.headline));
            sink.told.text().matches("not started again").count()
        };
        let call = format!(
            "x = ordered(File({:?}), is_first = true)",
            place.file("a.csv")
        );
        assert_eq!(say(&call), 0);
        assert_eq!(say(&call), 2);
        assert_eq!(say(&format!(":rerun-all {call}")), 0);
        assert_eq!(say(&call), 2);
        let entries = session.log().entries();
        assert!(entries.iter().skip(1).all(|e| e.text() == call));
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
