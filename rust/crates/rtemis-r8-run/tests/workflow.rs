#![cfg(unix)]
//! A run of a workflow, by its events, its value, and its records.

use std::fs;
use std::os::unix::fs::PermissionsExt;
use std::os::unix::process::ExitStatusExt;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::Arc;
use std::time::{Duration, Instant};

use rtemis_r8::compiled::Snapshot;
use rtemis_r8::consent::OnCodeChange;
use rtemis_r8::identity::workflow_digest;
use rtemis_r8::ir::{IrDocument, WorkflowDef};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::R8Syntax;
use rtemis_r8::registry::Registry;
use rtemis_r8::rules::NoLookup;
use rtemis_r8::value::Cell;
use rtemis_r8::value::workflow_run::{
    ConsentSource, Moment, Names, Recorded, RecordedValue, RerunReason, RunConsent, RunStatus,
    StepRecord, StepStatus, WorkflowRun,
};
use rtemis_r8_io::{SessionHashes, read_file};
use rtemis_r8_run::{
    Event, PreparedRun, ProcessState, Run, RunEnd, RunError, RunValue, StartFault, StartRefused,
    StepFailure, WorkflowCall, prepare, process_state, run_to_end,
};

/// `sorted` reads the parameter `reads`, and `notes` by its standard input; `counted` reads
/// `sorted`; `kept` is `counted` where `is_kept` holds.
const STEPS: &str = r#"
    {"name": "sorted", "value": {"kind": "program", "stdin": ["notes"],
        "commands": [{"program": "sort_reads", "args": [{"kind": "source", "path": ["reads"]}]}],
        "result": {"kind": "written", "name": "s.txt", "type": {"kind": "file"}}}},
    {"name": "counted", "value": {"kind": "program",
        "commands": [{"program": "count", "args": [{"kind": "source", "path": ["sorted"]}]}],
        "result": {"kind": "printed", "name": "n.txt", "type": {"kind": "file"}}}},
    {"name": "kept", "value": {"kind": "if", "condition": {"val": ["is_kept"]},
        "then": {"kind": "earlier", "path": ["counted"]}}}"#;

const SORT: &str = r#"sort "$1" > s.txt"#;
const COUNT: &str = r#"wc -l < "$1""#;

/// A folder of one test with programs, inputs, and the folder of runs, removed at its end.
struct Folder {
    path: PathBuf,
    /// The folder of runs, which the first run makes.
    runs: PathBuf,
    docs: Arc<Snapshot>,
    def: WorkflowDef,
    rerun_all: bool,
    /// The value of `LANG`.
    language: &'static str,
    /// The value of `LD_LIBRARY_PATH`.
    libraries: &'static str,
}

impl Folder {
    fn new(name: &str) -> Folder {
        let own = format!("r8-workflow-{name}-{}", std::process::id());
        let path = std::env::temp_dir().join(own);
        let _ = fs::remove_dir_all(&path);
        fs::create_dir_all(path.join("bin")).expect("a folder");
        let folder = Folder::at(path);
        folder.write("reads.txt", "b\na\n");
        folder.write("notes.txt", "none\n");
        folder.program("sort_reads", SORT);
        folder.program("count", COUNT);
        folder
    }

    /// The folder `path`, which another process may have filled.
    fn at(path: PathBuf) -> Folder {
        Folder {
            def: definition(STEPS),
            docs: Registry::new().snapshot(),
            runs: path.join("runs"),
            rerun_all: false,
            language: "C",
            libraries: "/opt/one",
            path,
        }
    }

    fn write(&self, name: &str, text: &str) {
        fs::write(self.path.join(name), text).expect("a file");
    }

    fn program(&self, name: &str, script: &str) {
        let at = format!("bin/{name}");
        self.write(&at, &format!("#!/bin/sh\n{script}\n"));
        let mode = fs::Permissions::from_mode(0o755);
        fs::set_permissions(self.path.join(at), mode).expect("a mode");
    }

    fn prepare(&self, is_kept: bool) -> PreparedRun<'_> {
        let mut hashes = SessionHashes::default();
        let mut file = |name: &str| {
            let read = read_file(name, &self.path, &[], &mut hashes, &mut |_| {});
            Cell::File(Arc::new(read.expect("a file").0))
        };
        let path = format!("{}:/bin:/usr/bin", self.path.join("bin").display());
        let call = WorkflowCall {
            name: QualifiedName::parse("pa::w").expect("a name"),
            def: &self.def,
            arguments: vec![file("reads.txt"), file("notes.txt"), Cell::Logical(is_kept)],
            script: None,
            runs: &self.runs,
            directory: &self.path,
            environment: vec![
                ("PATH".into(), path.into()),
                ("LANG".into(), self.language.into()),
                ("LD_LIBRARY_PATH".into(), self.libraries.into()),
            ],
            docs: self.docs.clone(),
            rerun_all: self.rerun_all,
            build: None,
            hash_tables: false,
            zone: None,
        };
        prepare(call, &mut hashes, &mut |_| {}).expect("a plan")
    }

    fn start(&self, is_kept: bool) -> Run {
        start(self.prepare(is_kept), None).expect("a run")
    }

    /// The states of the steps as the events give them, and the end.
    fn run(&self, is_kept: bool) -> (Vec<StepStatus>, Box<RunEnd>) {
        self.end(self.start(is_kept))
    }

    /// The same for a run with the answer `answer` to a changed program.
    fn answer(&self, answer: OnCodeChange) -> (Vec<StepStatus>, Box<RunEnd>) {
        self.end(start(self.prepare(true), Some(answer)).expect("a run"))
    }

    fn end(&self, run: Run) -> (Vec<StepStatus>, Box<RunEnd>) {
        let mut states = Vec::new();
        let mut each = |event: &Event| {
            if let Event::StepEnded(record) = event {
                states.push(record.status.clone());
            }
        };
        let end = run_to_end(run, &mut each, &mut || false);
        assert_eq!(self.record(&end), end.record);
        (states, end)
    }

    /// The record that the folder of the run holds.
    fn record(&self, end: &RunEnd) -> WorkflowRun {
        self.record_in(&self.runs.join(&end.record.name))
    }

    /// The record in the folder of a run.
    fn record_in(&self, run: &Path) -> WorkflowRun {
        let path = run.join("run.r8d");
        let mut file = rtemis_r8::r8d::open_file(&path).expect("a file");
        let Ok((Cell::Value(x), _)) = Cell::from_file(&mut file, &self.docs) else {
            panic!("a record");
        };
        WorkflowRun::of(&x).expect("a record of a run")
    }
}

impl Drop for Folder {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.path);
    }
}

/// The workflow of the steps `steps`.
fn definition(steps: &str) -> WorkflowDef {
    let text = format!(
        r#"{{"$ir": 1, "namespace": "pa", "workflows": [{{"name": "w", "params": [
                {{"name": "reads", "type": {{"kind": "file"}}}},
                {{"name": "notes", "type": {{"kind": "file"}}}},
                {{"name": "is_kept", "type": {{"kind": "logical"}}}}], "steps": [{steps}]}}]}}"#
    );
    let doc = IrDocument::from_json(&text, &NoLookup).expect("a document");
    doc.workflows.into_iter().next().expect("a workflow")
}

/// Starts `run`, whose programs the user has allowed.
fn start(run: PreparedRun<'_>, answer: Option<OnCodeChange>) -> Result<Run, StartRefused> {
    let consent = RunConsent {
        by: ConsentSource::Answer,
        at: Moment(1),
    };
    run.start(Some(consent), answer, Box::new(SessionHashes::default()))
}

fn text(value: &RunValue) -> String {
    let RunValue::One(Cell::File(x)) = value else {
        panic!("{value:?}");
    };
    let text = fs::read_to_string(x.path().expect("a path"));
    text.expect("a file").trim().to_string()
}

fn failure(end: RunEnd) -> StepFailure {
    match end.result {
        Err(RunError::Step { failure, .. }) => failure,
        other => panic!("{other:?}"),
    }
}

use StepStatus::{Aborted, Completed, Failed, Kept, Pending, Reused, Skipped};

#[test]
fn a_run_gives_the_value_of_its_last_step_and_a_whole_record() {
    let folder = Folder::new("whole");
    let (states, end) = folder.run(true);
    assert_eq!(states, [Completed, Completed, Completed]);
    assert_eq!(text(end.result.as_ref().expect("a value")), "2");
    let record = &end.record;
    assert_eq!(record.status, RunStatus::Completed);
    assert_eq!(record.digest, workflow_digest(&folder.def).hex());
    let names = record.arguments.iter().map(|a| &*a.name);
    assert_eq!(names.collect::<Vec<_>>(), ["reads", "notes", "is_kept"]);
    assert!(record.ended.is_some() && record.failure.is_none());
    let names = record.steps.iter().map(|s| &*s.step);
    assert_eq!(names.collect::<Vec<_>>(), ["sorted", "counted", "kept"]);
    // A condition that does not hold leaves the last step out.
    let (states, end) = folder.run(false);
    assert_eq!(states, [Reused, Reused, Skipped]);
    assert!(matches!(end.result, Ok(RunValue::Absent)));
}

#[test]
fn a_step_whose_inputs_are_those_of_an_earlier_run_takes_its_results() {
    let folder = Folder::new("reused");
    let first = folder.run(true).1.record;
    let (_, end) = folder.run(true);
    let kept: &StepRecord = &end.record.steps[0];
    assert_eq!(kept.reused_from.as_ref(), Some(&first.name));
    assert_eq!(kept.results, first.steps[0].results);
    let link = folder.runs.join(&end.record.name).join("01-sorted");
    assert!(link.is_symlink() && link.join("step.r8d").exists());
    // The first step runs, and its result, which is the same, gives the second its key.
    folder.write("reads.txt", "a\nb\n");
    let (states, end) = folder.run(true);
    assert_eq!(states, [Completed, Reused, Completed]);
    assert_eq!(text(&end.result.expect("a value")), "2");
}

/// The names of the programs that the record of `step` states as changed.
fn changed(step: &StepRecord) -> Vec<&str> {
    let programs = step.changed_programs.iter();
    assert!(programs.clone().all(|p| p.before != p.now));
    programs.map(|p| &*p.name).collect()
}

#[test]
fn a_changed_program_is_asked_about_before_the_run() {
    let folder = Folder::new("changed");
    let first = folder.run(true).1.record;
    folder.program("sort_reads", &format!("{SORT}; :"));
    let request = folder.prepare(true).request();
    let [asked] = &*request.changed else {
        panic!("{:?}", request.changed);
    };
    assert_eq!(
        (&*asked.program, asked.step.as_str()),
        ("sort_reads", "sorted")
    );
    assert_eq!(asked.before, first.steps[0].programs[0].hash);
    assert_ne!(asked.before, asked.now);
    assert_eq!(
        (&asked.run, asked.elapsed),
        (&first.name, first.steps[0].elapsed)
    );
    let refused = start(folder.prepare(true), None).expect_err("no answer");
    assert!(matches!(refused.fault, StartFault::ChangeNotAnswered));

    // The record of a run that kept a result states of which program it is not.
    let (states, end) = folder.answer(OnCodeChange::Keep);
    assert_eq!(states, [Kept, Reused, Completed]);
    let kept = &end.record.steps[0];
    assert_eq!(changed(kept), ["sort_reads"]);
    assert_eq!(kept.reused_from.as_ref(), Some(&first.name));
    assert_eq!(kept.results, first.steps[0].results);
    // Nothing was made by the changed program, so that the next run asks again.
    assert_eq!(folder.prepare(true).request().changed.len(), 1);

    let (states, end) = folder.answer(OnCodeChange::Rerun);
    assert_eq!(states, [Completed, Reused, Completed]);
    assert_eq!(changed(&end.record.steps[0]), ["sort_reads"]);
    assert_eq!(folder.run(true).0, [Reused, Reused, Completed]);
    // The results of the program before it are still there.
    folder.program("sort_reads", SORT);
    let (states, end) = folder.run(true);
    assert_eq!(states, [Reused, Reused, Completed]);
    assert_eq!(end.record.steps[0].reused_from.as_ref(), Some(&first.name));
}

#[test]
fn a_changed_program_that_is_found_in_the_run_takes_the_answer_or_runs() {
    let folder = Folder::new("later");
    folder.run(true);
    folder.program("count", &format!("{COUNT}; :"));
    // The first step runs, so that no question knows the key of the second one.
    folder.write("reads.txt", "a\nb\n");
    assert!(folder.prepare(true).request().changed.is_empty());
    let (states, end) = folder.answer(OnCodeChange::Keep);
    assert_eq!(states, [Completed, Kept, Completed]);
    assert_eq!(changed(&end.record.steps[1]), ["count"]);
    folder.write("reads.txt", "a\nb");
    let (states, end) = folder.run(true);
    assert_eq!(states, [Completed, Completed, Completed]);
    assert_eq!(changed(&end.record.steps[1]), ["count"]);
}

#[test]
fn a_program_that_changes_after_the_plan_ends_the_run_with_its_reason() {
    let folder = Folder::new("replaced");
    let run = folder.prepare(true);
    folder.program("count", "echo 5");
    let (states, end) = folder.end(start(run, None).expect("a run"));
    assert_eq!(states, [Completed, Failed]);
    let failure = end.record.steps[1].failure.as_ref().expect("a failure");
    assert_eq!(failure.code, "program_changed");
    assert_eq!(end.record.failure.as_ref(), Some(failure));
}

#[test]
fn a_run_of_every_step_takes_no_earlier_result() {
    let mut folder = Folder::new("rerun-all");
    folder.run(true);
    folder.program("sort_reads", &format!("{SORT}; :"));
    folder.rerun_all = true;
    assert!(folder.prepare(true).request().changed.is_empty());
    let (states, end) = folder.run(true);
    assert_eq!(states, [Completed, Completed, Completed]);
    // Its results serve the next run.
    folder.rerun_all = false;
    let (_, next) = folder.run(true);
    assert_eq!(next.record.steps[0].reused_from, Some(end.record.name));
}

#[test]
fn a_step_that_fails_ends_the_run() {
    let folder = Folder::new("failed");
    folder.program("sort_reads", "echo no >&2; exit 3");
    let (states, end) = folder.run(true);
    assert_eq!(states, [Failed]);
    let steps = end.record.steps.iter().map(|s| s.status.clone());
    assert_eq!(steps.collect::<Vec<_>>(), [Failed, Pending, Pending]);
    assert_eq!(end.record.status, RunStatus::Failed);
    let recorded = end.record.failure.as_ref().expect("a failure");
    assert_eq!(recorded.code, "program_failed");
    let error = end.result.expect_err("a failure");
    let words = error.diagnostic(&R8Syntax);
    assert!(words.headline.contains("exit code 3"));
    assert!(words.detail.is_some_and(|x| x.contains("no")));
}

#[test]
fn a_file_that_changes_after_the_run_has_begun_starts_no_program_that_reads_it() {
    let folder = Folder::new("begun");
    for name in ["reads.txt", "notes.txt"] {
        let run = folder.prepare(true);
        folder.write(name, "c\n");
        let run = start(run, None).expect("a run");
        let end = run_to_end(run, &mut |_| {}, &mut || false);
        assert!(end.record.steps[0].programs.is_empty());
        let failure = failure(*end);
        assert!(
            matches!(&failure, StepFailure::InputChanged { path, is_started: false }
                if path.ends_with(name)),
            "{failure:?}"
        );
    }
    assert!(!folder.runs.join("steps").exists());
}

#[test]
fn a_standard_input_that_changes_while_its_program_runs_fails_the_step() {
    let folder = Folder::new("stdin");
    let notes = folder.path.join("notes.txt");
    let script = format!("{SORT}; echo more >> '{}'", notes.display());
    folder.program("sort_reads", &script);
    let (states, end) = folder.run(true);
    assert_eq!(states, [Failed]);
    let failure = failure(*end);
    assert!(
        matches!(&failure, StepFailure::InputChanged { path, is_started: true } if *path == notes),
        "{failure:?}"
    );
}

#[test]
fn a_run_with_programs_that_nobody_allowed_writes_nothing() {
    let folder = Folder::new("consent");
    let run = folder.prepare(true);
    let refused = run.start(None, None, Box::new(SessionHashes::default()));
    assert!(matches!(
        refused,
        Err(StartRefused {
            fault: StartFault::NotAllowed,
            ..
        })
    ));
    assert!(!folder.runs.exists());
}

/// The folder of the only run in `runs`.
fn only_run(runs: &Path) -> PathBuf {
    let entries = fs::read_dir(runs).expect("a folder");
    let mut found = entries.map(|e| e.expect("an entry").path());
    found.find(|p| p.join("run.r8d").exists()).expect("a run")
}

#[test]
fn an_interrupt_ends_the_run_with_its_record() {
    let folder = Folder::new("interrupt");
    folder.program("sort_reads", "sleep 30");
    let start = Instant::now();
    let mut is_started = false;
    let started = std::cell::Cell::new(false);
    let mut each = |event: &Event| {
        if matches!(event, Event::StepStarted { .. }) {
            started.set(true);
        }
    };
    let mut is_interrupted = || started.get() && !std::mem::replace(&mut is_started, true);
    let end = run_to_end(folder.start(true), &mut each, &mut is_interrupted);
    assert!(start.elapsed() < Duration::from_secs(10));
    assert_eq!(end.record.status, RunStatus::Aborted);
    assert_eq!(end.record.steps[0].status, Aborted);
    assert!(matches!(failure(*end), StepFailure::Stopped));
}

#[test]
fn a_run_that_its_host_drops_ends_its_programs_and_writes_its_record() {
    let folder = Folder::new("dropped");
    folder.program("sort_reads", "sleep 30");
    let start = Instant::now();
    let mut run = folder.start(true);
    let event = run.next(Duration::from_secs(10));
    assert!(matches!(
        event,
        Some(Event::StepStarted { position: 0, .. })
    ));
    let at = only_run(&folder.runs);
    assert_eq!(run.folder(), at);
    let before = fs::read(at.join("run.r8d")).expect("a record");
    drop(run);
    assert!(start.elapsed() < Duration::from_secs(10));
    assert_ne!(fs::read(at.join("run.r8d")).expect("a record"), before);
}

/// The variable by which a test names its folder to the process that it starts.
const RUNS_IN: &str = "R8_TEST_WORKFLOW";

/// This test starts itself in a process of its own, which runs the workflow and is ended by a
/// signal while the second step runs. SIGTERM leaves a whole record, and SIGKILL one that still
/// states a run.
#[test]
fn a_run_that_a_signal_ends_goes_on_in_the_next_one() {
    if let Some(path) = std::env::var_os(RUNS_IN) {
        Folder::at(path.into()).run(true);
        return;
    }
    for (name, signal) in [("term", libc::SIGTERM), ("kill", libc::SIGKILL)] {
        let folder = Folder::new(name);
        let (waits, started) = (folder.path.join("waits"), folder.path.join("started"));
        // It ends by itself once `waits` has gone, since SIGKILL to r8 leaves it running.
        let count = format!(
            "while [ -e '{}' ]; do touch '{}'; sleep 0.05; done; {COUNT}",
            waits.display(),
            started.display()
        );
        folder.program("count", &count);
        folder.write("waits", "");
        let mut r8 = Command::new(std::env::current_exe().expect("this program"))
            .args([
                "--exact",
                "a_run_that_a_signal_ends_goes_on_in_the_next_one",
            ])
            .env(RUNS_IN, &folder.path)
            .stdout(Stdio::null())
            .spawn()
            .expect("a start");
        let start = Instant::now();
        while !started.exists() && start.elapsed() < Duration::from_secs(20) {
            std::thread::sleep(Duration::from_millis(10));
        }
        let id = r8.id().to_string();
        let mut kill = Command::new("/bin/kill");
        let sent = kill.args([format!("-{signal}"), id]).status();
        assert!(sent.expect("a signal").success());
        assert_eq!(r8.wait().expect("an end").signal(), Some(signal));

        let ended = folder.record_in(&only_run(&folder.runs));
        if signal == libc::SIGTERM {
            assert_eq!(ended.status, RunStatus::Aborted);
            let steps = ended.steps.iter().map(|s| s.status.clone());
            assert_eq!(steps.collect::<Vec<_>>(), [Completed, Aborted, Pending]);
            let failure = ended.failure.as_ref().expect("a failure");
            assert_eq!(failure.code, "step_stopped");
        } else {
            assert_eq!(ended.status, RunStatus::Running);
            let state = process_state(&ended.process).expect("a state");
            assert_eq!(state, ProcessState::Gone);
        }
        fs::remove_file(&waits).expect("the file goes");
        let (states, end) = folder.run(true);
        assert_eq!(states, [Reused, Completed, Completed], "{name}");
        assert_eq!(end.record.steps[0].reused_from.as_ref(), Some(&ended.name));
        assert_eq!(text(&end.result.expect("a value")), "2");
    }
}

#[test]
fn a_stop_ends_the_hash_of_a_large_result() {
    let folder = Folder::new("hash");
    // 40 GB without contents, which take many seconds to hash.
    let large = "dd if=/dev/zero of=s.txt bs=1 count=0 seek=40000000000";
    folder.program("sort_reads", large);
    let mut run = folder.start(true);
    let at = run.folder().join("01-sorted/exits.r8d");
    let start = Instant::now();
    while !at.exists() && start.elapsed() < Duration::from_secs(20) {
        std::thread::sleep(Duration::from_millis(10));
    }
    // The result settles for 2 seconds before its hash.
    std::thread::sleep(Duration::from_secs(3));
    assert!(matches!(
        run.next(Duration::ZERO),
        Some(Event::StepStarted { .. })
    ));
    assert!(run.next(Duration::ZERO).is_none());
    let asked = Instant::now();
    run.stop().ask();
    let (states, end) = folder.end(run);
    assert!(asked.elapsed() < Duration::from_secs(2));
    assert_eq!(states, [Aborted]);
    let step = &end.record.steps[0];
    assert!(step.results.is_empty() && step.programs.len() == 1);
    assert!(matches!(failure(*end), StepFailure::Stopped));
}

/// The reason of each step that a run starts, as its events give it.
fn reasons(folder: &Folder, answer: Option<OnCodeChange>) -> Vec<Option<RerunReason>> {
    let mut out = Vec::new();
    let mut each = |event: &Event| {
        if let Event::StepStarted { reason, .. } = event {
            out.push(reason.clone());
        }
    };
    let run = start(folder.prepare(true), answer).expect("a run");
    let end = run_to_end(run, &mut each, &mut || false);
    assert!(end.result.is_ok());
    let steps = end.record.steps.iter().filter(|s| !s.programs.is_empty());
    let recorded: Vec<_> = steps.map(|s| s.rerun_reason.clone()).collect();
    assert_eq!(recorded, out);
    out
}

#[test]
fn a_step_that_runs_again_states_why() {
    let mut folder = Folder::new("reasons");
    let names = |name: &str| Names(vec![name.into()]);
    let input = |name| Some(RerunReason::Input { names: names(name) });
    assert_eq!(reasons(&folder, None), [None, None]);

    // The file at the path of the argument holds other contents.
    folder.write("reads.txt", "c\nd\n");
    let both = [input("reads"), input("sorted")];
    assert_eq!(reasons(&folder, None), both);

    folder.program("count", &format!("{COUNT}; :"));
    let program = RerunReason::Program {
        names: names("count"),
    };
    assert_eq!(reasons(&folder, Some(OnCodeChange::Rerun)), [Some(program)]);

    // The steps of the run before took their results from other runs, whose records state what
    // the steps read.
    assert_eq!(reasons(&folder, None), []);
    folder.write("reads.txt", "e\n");
    assert_eq!(reasons(&folder, None), both);

    folder.language = "de_DE.UTF-8";
    let variable = Some(RerunReason::Variable {
        names: names("LANG"),
    });
    assert_eq!(reasons(&folder, None), [variable.clone(), variable]);

    // The programs are the same files, and nobody is asked.
    folder.libraries = "/opt/two";
    let variable = Some(RerunReason::Variable {
        names: names("LD_LIBRARY_PATH"),
    });
    assert_eq!(reasons(&folder, None), [variable.clone(), variable]);

    let printed = STEPS.replace("n.txt", "count.txt");
    folder.def = definition(&printed);
    let call = RerunReason::Call {
        names: names("count"),
    };
    assert_eq!(reasons(&folder, None), [Some(call)]);

    let end = folder.run(true).1;
    let RecordedValue::File { value } = &end.record.steps[1].results[0].value else {
        panic!("a file");
    };
    fs::remove_file(value.path().expect("a path")).expect("the file goes");
    assert_eq!(reasons(&folder, None), [Some(RerunReason::Result)]);
}

#[test]
fn a_run_with_other_arguments_gives_no_reason() {
    let mut folder = Folder::new("others");
    folder.run(true);
    folder.language = "de_DE.UTF-8";
    let steps = folder.run(false).1.record.steps;
    assert_eq!(steps[0].status, Completed);
    assert!(steps.iter().all(|s| s.rerun_reason.is_none()));
}
