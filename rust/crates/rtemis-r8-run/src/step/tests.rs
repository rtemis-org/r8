use std::fs;
use std::os::unix::fs::PermissionsExt;

use rtemis_r8::access::ColumnFacts;
use rtemis_r8::ir::{Action, IrDocument, StepValue, WorkflowDef};
use rtemis_r8::metadata::TableMetadata;
use rtemis_r8::registry::Registry;
use rtemis_r8::rules::NoLookup;
use rtemis_r8::table::owned::{FactorColumn, OwnedColumn, Table};
use rtemis_r8::value::OwnedMap;
use rtemis_r8::value::workflow_run::{Arguments, ProgramExit, Recorded};
use rtemis_r8_io::SessionHashes;

use super::*;
use crate::folder::{kept_step, read_record};
use crate::prepare::identity;
use crate::record::this_machine;
use crate::values::Held;

/// The folder of one test, removed at its end. It holds the file `a.txt` and the program
/// `tool`, a script that gets `a.txt` as its first argument.
struct Folder {
    path: PathBuf,
    def: WorkflowDef,
    docs: Arc<Snapshot>,
}

const WRITTEN: &str =
    r#"{"kind": "written", "name": "out.txt", "type": {"kind": "file", "format": "txt"}}"#;

impl Folder {
    fn new(name: &str, script: &str, result: &str) -> Folder {
        let own = format!("r8-step-{name}-{}", std::process::id());
        let path = std::env::temp_dir().join(own);
        let _ = fs::remove_dir_all(&path);
        fs::create_dir_all(&path).expect("a folder");
        fs::write(path.join("a.txt"), "b\na\n").expect("a file");
        let text = format!(
            r#"{{"$ir": 1, "namespace": "pa", "workflows": [{{"name": "w",
                "params": [{{"name": "x", "type": {{"kind": "file"}}}},
                    {{"name": "key", "type": {{"kind": "character"}}}}],
                "steps": [{{"name": "sorted", "value": {{"kind": "program",
                    "commands": [{{"program": "tool", "pass_env": ["LICENSE"],
                        "args": [{{"kind": "source", "path": ["x"]}},
                            {{"kind": "source", "path": ["key"]}}]}}],
                    "result": {result}}}}}]}}]}}"#
        );
        let doc = IrDocument::from_json(&text, &NoLookup).expect("a document");
        let folder = Folder {
            path,
            def: doc.workflows.into_iter().next().expect("a workflow"),
            docs: Registry::new().snapshot(),
        };
        folder.program(script);
        folder
    }

    fn program(&self, script: &str) {
        let tool = self.path.join("tool");
        fs::write(&tool, format!("#!/bin/sh\n{script}\n")).expect("a file");
        fs::set_permissions(&tool, fs::Permissions::from_mode(0o755)).expect("a mode");
    }

    /// Runs the step in a new run, after `before`, and gives its record and its end.
    fn run(&self, stop: &Stop, before: impl FnOnce()) -> (StepRecord, Result<Given, StepFailure>) {
        let StepValue::Always(Action::Program(step)) = &self.def.steps[0].value else {
            panic!("a program");
        };
        let mut hashes = SessionHashes::default();
        let mut read = |name: &str| {
            let read = read_file(name, &self.path, &[], &mut hashes, &mut |_| {});
            read.expect("a file").0
        };
        let (x, tool) = (read("a.txt"), read("tool"));
        let mut values = Values::default();
        let mut add = |name: &str, cell: Cell, sensitive: bool| {
            let held = Held {
                given: Given::One(cell),
                ty: None,
                sensitive,
                origin: None,
            };
            values.add(Name::new(name).expect("a name"), held);
        };
        add("x", Cell::File(Arc::new(x)), false);
        add("key", Cell::Text("s3cret".into()), true);
        let call = values.call(step).expect("no absent value").expect("known");
        let program = FoundProgram {
            name: "tool".into(),
            path: self.path.join("tool"),
            digest: tool.contents().digest,
        };
        let environment = [
            ("PATH", "/bin:/usr/bin"),
            ("LICENSE", "one"),
            ("TERM", "dumb"),
            ("MODE", "fast"),
        ];
        let environment = environment.map(|(n, x)| (n.into(), x.into()));
        let job = StepJob {
            name: &self.def.steps[0].name,
            position: 0,
            step,
            call: &call,
            identity: Some(identity(step, &call, &[program.digest], &environment)),
            changed: Vec::new(),
            reason: None,
            programs: vec![&program],
            inputs: recorded_arguments(step, &call, &values, &HashSet::new()),
        };
        let run = RunFolder::create(&self.path.join("runs"), &self.def.name, 0, 1);
        let runner = StepRunner {
            folder: &run.expect("a run"),
            docs: &self.docs,
            environment: &environment,
            machine: &this_machine().expect("a machine"),
            stop,
            is_stopped: &|| stop.is_asked(),
        };
        before();
        runner.run(&job, &mut hashes)
    }

    /// The file `name` of the step's folder.
    fn at(&self, record: &StepRecord, name: &str) -> PathBuf {
        let folder = record.folder.as_ref().expect("a folder");
        self.path
            .join("runs")
            .join(&record.run)
            .join(folder)
            .join(name)
    }

    /// The step fails, with a record of its end and none that makes it complete.
    fn fails(&self) -> (StepRecord, StepFailure) {
        let (record, end) = self.run(&Stop::default(), || {});
        assert!(matches!(record.status, StepStatus::Failed));
        assert!(!self.at(&record, "step.r8d").exists());
        assert!(!self.path.join("runs/steps").exists());
        (record, end.expect_err("a failure"))
    }
}

impl Drop for Folder {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.path);
    }
}

#[test]
fn a_step_that_completes_is_found_by_its_key() {
    let folder = Folder::new("complete", r#"echo "$1"; sort "$1" > out.txt"#, WRITTEN);
    let (record, end) = folder.run(&Stop::default(), || {});
    let Given::One(Cell::File(value)) = end.expect("a result") else {
        panic!("a file");
    };
    let out = folder.at(&record, "work/out.txt");
    assert_eq!(value.path(), out.to_str());
    assert_eq!(fs::read_to_string(&out).expect("a file"), "a\nb\n");
    let mode = fs::metadata(&out).expect("a file").permissions();
    assert!(mode.readonly());
    let printed = fs::read_to_string(folder.at(&record, "output.txt"));
    assert_eq!(printed.expect("a file"), "../inputs/1/a.txt\n");
    // The value of a sensitive field is in no record.
    let arguments = Arguments(vec![Some("../inputs/1/a.txt".into()), None]);
    assert_eq!(record.programs[0].arguments, arguments);
    let names = record.inputs.iter().map(|a| (&*a.name, a.place.as_deref()));
    let expected = [("x", Some("../inputs/1/a.txt")), ("key", None)];
    assert_eq!(names.collect::<Vec<_>>(), expected);
    assert_eq!(record.inputs[1].value, RecordedValue::Withheld);
    // The pointer leads to the same record.
    let steps = folder
        .path
        .join("runs/steps")
        .join(record.key.as_ref().expect("a key"));
    let pointer = fs::read_dir(steps)
        .expect("a folder")
        .next()
        .expect("a pointer");
    let programs = pointer.expect("a file").path();
    let programs = programs
        .file_stem()
        .and_then(|n| n.to_str())
        .expect("a name");
    let key = record.key.as_ref().expect("a key");
    let kept = kept_step(&folder.path.join("runs"), key, programs, &folder.docs);
    assert_eq!(kept, Some(record));
}

#[test]
fn a_step_gives_what_its_program_prints_and_several_results_by_name() {
    let printed = WRITTEN.replace("written", "printed");
    let folder = Folder::new("printed", r#"sort "$1""#, &printed);
    let (record, end) = folder.run(&Stop::default(), || {});
    assert!(matches!(end, Ok(Given::One(Cell::File(_)))));
    let out = fs::read_to_string(folder.at(&record, "work/out.txt"));
    assert_eq!(out.expect("a file"), "a\nb\n");
    let several = r#"{"kind": "several", "outputs": [
        {"label": "table", "name": "t.csv", "type": {"kind": "file"}},
        {"label": "all", "name": "d", "type": {"kind": "directory"}}]}"#;
    let folder = Folder::new("several", "mkdir d; echo 1 > d/a; echo x > t.csv", several);
    let (record, end) = folder.run(&Stop::default(), || {});
    let Ok(Given::Several(results)) = end else {
        panic!("{end:?}");
    };
    let names: Vec<_> = results.iter().map(|(n, _)| n.as_str()).collect();
    assert_eq!(names, ["table", "all"]);
    let written: Vec<_> = record.written.iter().map(|w| &*w.path).collect();
    assert_eq!(written, ["work/t.csv", "work/d/a"]);
}

#[test]
fn a_step_that_fails_keeps_how_its_programs_ended() {
    let folder = Folder::new("failed", "echo no >&2; exit 3", WRITTEN);
    let (record, failure) = folder.fails();
    let StepFailure::Program { exit, errors, .. } = &failure else {
        panic!("{failure:?}");
    };
    assert_eq!(*exit, Exit::Code(3));
    assert_eq!(fs::read_to_string(errors).expect("a file"), "no\n");
    let message = record.failure.as_ref().expect("a failure");
    assert_eq!(
        message.message,
        "The program `tool` of the step `sorted` failed with exit code 3."
    );
    assert_eq!(last_lines(&last_text(errors)), "no");
    let words = StepFailure::diagnostic(&failure, &folder.def.steps[0].name, &Neutral);
    let detail = words.detail.expect("the errors and the line");
    let work = folder.at(&record, "work");
    let expected = format!(
        "  no\n  `tool` ran without these variables of your environment, which can be the cause: MODE\n  To try the step in a \
         terminal, first put the secret value, which r8 does not print, in place of \
         `<withheld>`:\n    \
         cd {}\n    tool ../inputs/1/a.txt <withheld>",
        work.display()
    );
    assert_eq!(detail, expected);
    assert!(!format!("{failure:?}").contains("s3cret"));
    assert!(folder.at(&record, "exits.r8d").exists());
    folder.program("exit 0");
    let (_, failure) = folder.fails();
    assert!(
        matches!(failure, StepFailure::Result { path, by_hand: Some(_), .. } if path.ends_with("out.txt"))
    );
}

#[test]
fn a_program_that_writes_into_an_input_fails_the_step() {
    let folder = Folder::new("input", r#"echo c >> "$1"; echo > out.txt"#, WRITTEN);
    let (record, failure) = folder.fails();
    assert!(
        matches!(failure, StepFailure::InputChanged { path, is_started: true } if path.ends_with("a.txt"))
    );
    let kept: StepRecord =
        read_record(&folder.at(&record, "exits.r8d"), &folder.docs).expect("the record of the end");
    let failure = kept.failure.expect("a failure");
    assert_eq!(failure.code, "input_changed");
    let path = folder.path.join("a.txt");
    assert!(
        failure.message.contains(&*path.to_string_lossy()),
        "{}",
        failure.message
    );
}

#[test]
fn a_program_that_changed_since_the_plan_is_not_started() {
    let folder = Folder::new("changed", "echo > out.txt", WRITTEN);
    let (record, end) = folder.run(&Stop::default(), || folder.program("echo 2 > out.txt"));
    assert!(matches!(end, Err(StepFailure::ProgramChanged(_))));
    assert!(record.programs.is_empty());
}

#[test]
fn a_stop_ends_the_step_while_its_programs_run() {
    let folder = Folder::new("stopped", "sleep 30", WRITTEN);
    let stop = Stop::default();
    let start = Instant::now();
    let (record, end) = std::thread::scope(|s| {
        s.spawn(|| {
            std::thread::sleep(Duration::from_millis(200));
            stop.ask();
        });
        folder.run(&stop, || {})
    });
    assert!(start.elapsed() < Duration::from_secs(10));
    assert!(matches!(end, Err(StepFailure::Stopped)));
    assert!(matches!(record.status, StepStatus::Aborted));
}

#[test]
fn the_last_lines_of_a_progress_bar_are_its_last_states() {
    let folder = Folder::new("last", "true", WRITTEN);
    let path = folder.path.join("errors-1.txt");
    let states: String = (0..100_000).map(|i| format!("{i} reads\r")).collect();
    fs::write(&path, format!("start\n{states}\r\n{}\n", "x".repeat(300))).expect("a file");
    let last = last_lines(&last_text(&path));
    let lines: Vec<&str> = last.lines().collect();
    assert_eq!(lines.len(), LAST_LINES);
    assert_eq!(lines[0], "99991 reads");
    assert_eq!(lines[9], format!("{}…", "x".repeat(200)));
}

#[test]
fn a_result_of_another_format_fails_the_step_and_its_record_says_so() {
    let bam = WRITTEN.replace("\"txt\"", "\"bam\"");
    let folder = Folder::new("format", "echo text > out.txt", &bam);
    let (record, _) = folder.fails();
    let kept: StepRecord =
        read_record(&folder.at(&record, "exits.r8d"), &folder.docs).expect("the record of the end");
    assert_eq!(kept.status, StepStatus::Failed);
    assert_eq!(kept.programs[0].exit, ProgramExit::Code { code: 0 });
    assert!(kept.failure.is_some() && !kept.written.is_empty());
}

#[test]
fn an_input_that_changed_since_its_key_starts_no_program() {
    let folder = Folder::new("begun", "echo > out.txt", WRITTEN);
    let change = || fs::write(folder.path.join("a.txt"), "c\n").expect("a file");
    let (record, end) = folder.run(&Stop::default(), change);
    assert!(record.programs.is_empty());
    let Err(StepFailure::InputChanged { path, is_started }) = end else {
        panic!("{end:?}");
    };
    assert!(path.ends_with("a.txt") && !is_started);
}

#[test]
fn the_arguments_of_a_run_are_recorded_by_their_parts() {
    let folder = Folder::new("arguments", "true", WRITTEN);
    let record = |name: &str, cell: Cell, is_sensitive| {
        let mut out = Vec::new();
        run_argument(name.into(), &cell, is_sensitive, &folder.path, &mut out).expect("a record");
        out.into_iter()
            .map(|a| (a.name, a.value))
            .collect::<Vec<_>>()
    };
    let text = |x: &str| RecordedValue::of_variable(x, false);
    let machine = RunMachine {
        host: "node1".into(),
        system: "Linux".into(),
        processor: "arm64".into(),
        memory: 8.0,
    };
    let machine = Cell::Value(machine.value(&folder.docs).expect("a value"));
    let fields = record("on", machine, false);
    assert_eq!(fields[0], ("on.host".into(), text("node1")));
    assert_eq!(fields[3].1, RecordedValue::Number { value: Some(8.0) });
    let withheld = record("key", Cell::Text("s3cret".into()), true);
    assert_eq!(withheld, [("key".into(), RecordedValue::Withheld)]);
    let absent = |x| vec![("none".to_string(), x)];
    let hidden = absent(RecordedValue::Withheld);
    assert_eq!(record("none", Cell::Absent, true), hidden);
    assert_eq!(
        record("none", Cell::Absent, false),
        absent(RecordedValue::Absent)
    );
    // A vector has an entry for each item, up to a limit.
    let values = |column| {
        let cell = Cell::column(column).expect("a vector");
        let entries = record("x", cell, false).into_iter();
        entries.map(|(_, value)| value).collect::<Vec<_>>()
    };
    let days = values(OwnedColumn::Date(vec![0, i32::MIN].into()));
    assert_eq!(days, [text("1970-01-01"), RecordedValue::Absent]);
    let levels = vec!["placebo".into(), "drug".into()];
    let arm = FactorColumn::new(vec![2, i32::MIN, 1].into(), levels.into(), false);
    let arms = values(OwnedColumn::Factor(arm.expect("a factor")));
    let labels = [text("drug"), RecordedValue::Absent, text("placebo")];
    assert_eq!(arms, labels);
    let described = |kind: &str| RecordedValue::Described { kind: kind.into() };
    let many = values(OwnedColumn::Integer(vec![1; 1001].into()));
    assert_eq!(many, [described("a vector of 1,001 items")]);
    let empty = values(OwnedColumn::Integer(Vec::new().into()));
    assert_eq!(empty, [described("a vector of 0 items")]);
    // A map has an entry for each name, and an enum one for its variant.
    let sizes = Cell::column(OwnedColumn::Integer(vec![1, 2].into())).expect("a vector");
    let map = OwnedMap::new(vec!["a/b".into(), "c".into()], sizes).expect("a map");
    let entries = record("sizes", Cell::Map(Arc::new(map)), false);
    let names = entries.iter().map(|(name, _)| &**name);
    assert_eq!(names.collect::<Vec<_>>(), ["sizes.a/b", "sizes.c"]);
    let exit = ProgramExit::Stopped.value(&folder.docs).expect("a value");
    let exit = record("exit", Cell::Value(exit), false);
    assert_eq!(exit, [("exit".into(), text("Stopped"))]);
    // A table stands in a file of its own, unless one of its columns is sensitive.
    let table = |sensitive| {
        let mut metadata = TableMetadata::builder(1);
        let mut facts = ColumnFacts::default();
        facts.sensitive = sensitive;
        metadata.push(None, facts);
        let names = Arc::new(["id"].into_iter().collect());
        let ids = OwnedColumn::Integer(vec![1, 2].into());
        let table = Table::new(2, names, vec![ids], Arc::new(metadata.finish()));
        Cell::Table(Arc::new(table.expect("a table")))
    };
    assert_eq!(
        record("ids", table(true), false)[0].1,
        RecordedValue::Withheld
    );
    assert!(!folder.path.join("arguments").exists());
    let stored = record("ids", table(false), false);
    let RecordedValue::Stored { value, .. } = &stored[0].1 else {
        panic!("{stored:?}");
    };
    let path = folder.path.join("arguments/1.r8d");
    assert_eq!(value.path(), path.to_str());
    assert!(path.exists());
}
