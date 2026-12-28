//! The plan of a run: its programs, its keys, and the steps that an earlier run completed.
#![cfg(unix)]

use std::fs;
use std::os::unix::fs::PermissionsExt;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use rtemis_r8::compiled::Snapshot;
use rtemis_r8::consent::RequestedStep;
use rtemis_r8::ir::{IrDocument, WorkflowDef};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::problem::R8Syntax;
use rtemis_r8::registry::Registry;
use rtemis_r8::rules::NoLookup;
use rtemis_r8::value::Cell;
use rtemis_r8::value::workflow_run::{RecordedResult, RecordedValue, StepRecord, StepStatus};
use rtemis_r8_io::{SessionHashes, read_file};
use rtemis_r8_run::{
    PrepareError, PreparedRun, RunFolder, StepFault, StepIdentity, StepPlan, WorkflowCall, prepare,
    requested,
};

/// `sorted` reads the parameter `reads`; `called` reads `sorted`, unless `quick`.
const STEPS: &str = r#"
    {"name": "sorted", "value": {"kind": "program",
        "commands": [{"program": "sort_reads", "pass_env": ["LICENSE"],
            "args": [{"kind": "source", "path": ["reads"]}]}],
        "result": {"kind": "written", "name": "s.bam", "type": {"kind": "file"}}}},
    {"name": "called", "value": {"kind": "if", "condition": {"val": ["quick"]},
        "then": {"kind": "earlier", "path": ["sorted"]},
        "otherwise": {"kind": "program",
            "commands": [{"program": "call", "args": [{"kind": "source", "path": ["sorted"]}]}],
            "result": {"kind": "printed", "name": "c.vcf", "type": {"kind": "file"}}}}}"#;

/// A folder of one test with programs, an input, and the folder of runs, removed at its end.
struct Folder {
    path: PathBuf,
    docs: Arc<Snapshot>,
    def: WorkflowDef,
    variables: Vec<(&'static str, String)>,
}

impl Folder {
    fn new(name: &str) -> Folder {
        let own = format!("r8-prepare-{name}-{}", std::process::id());
        let path = std::env::temp_dir().join(own);
        let _ = fs::remove_dir_all(&path);
        fs::create_dir_all(path.join("bin")).expect("a folder");
        fs::write(path.join("a.fq"), "ACGT").expect("a file");
        let text = format!(
            r#"{{"$ir": 1, "namespace": "pa", "workflows": [{{"name": "w", "params": [
                {{"name": "reads", "type": {{"kind": "file"}}}},
                {{"name": "quick", "type": {{"kind": "logical"}}}}], "steps": [{STEPS}]}}]}}"#
        );
        let doc = IrDocument::from_json(&text, &NoLookup).expect("a document");
        let folder = Folder {
            variables: vec![
                ("PATH", path.join("bin").to_string_lossy().into()),
                ("LICENSE", "one".into()),
                ("LANG", "C".into()),
            ],
            def: doc.workflows.into_iter().next().expect("a workflow"),
            docs: Registry::new().snapshot(),
            path,
        };
        folder.program("sort_reads", "1");
        folder.program("call", "1");
        folder
    }

    fn program(&self, name: &str, text: &str) {
        let at = self.path.join("bin").join(name);
        fs::write(&at, text).expect("a file");
        fs::set_permissions(&at, fs::Permissions::from_mode(0o755)).expect("a mode");
    }

    fn set(&mut self, name: &str, value: &str) {
        let own = self.variables.iter_mut().find(|(n, _)| *n == name);
        own.expect("a variable").1 = value.into();
    }

    fn file(&self, path: &Path) -> Cell {
        let mut hashes = SessionHashes::default();
        let text = path.to_string_lossy();
        let read = read_file(&text, &self.path, &[], &mut hashes, &mut |_| {});
        Cell::File(Arc::new(read.expect("a file").0))
    }

    fn call(&self, quick: bool) -> WorkflowCall<'_> {
        let reads = self.file(Path::new("a.fq"));
        let own = self.variables.iter();
        WorkflowCall {
            name: QualifiedName::parse("pa::w").expect("a name"),
            def: &self.def,
            arguments: vec![reads, Cell::Logical(quick)],
            script: None,
            runs: &self.path,
            directory: &self.path,
            environment: own.map(|(n, x)| (n.into(), x.into())).collect(),
            docs: self.docs.clone(),
            rerun_all: false,
            build: None,
            hash_tables: false,
            zone: None,
        }
    }

    fn prepare(&self, quick: bool) -> Result<PreparedRun<'_>, PrepareError> {
        prepare(self.call(quick), &mut SessionHashes::default(), &mut |_| {})
    }

    /// Completes the step `step` of a run with the result `text`, and gives its file.
    fn complete(&self, step: &str, identity: StepIdentity, text: &str) -> PathBuf {
        let run = RunFolder::create(&self.path, &name("w"), 0, 2).expect("a run");
        let folder = run.step(0, &name(step)).expect("a step");
        let at = folder.work().join("result");
        fs::write(&at, text).expect("a file");
        let Cell::File(value) = self.file(&at) else {
            panic!("a file");
        };
        let record = StepRecord {
            run: run.name(),
            step: step.into(),
            folder: Some(folder.name()),
            status: StepStatus::Completed,
            key: Some(identity.key.hex()),
            reused_from: None,
            started: None,
            ended: None,
            elapsed: None,
            programs: Vec::new(),
            changed_programs: Vec::new(),
            rerun_reason: None,
            inputs: Vec::new(),
            written: Vec::new(),
            results: vec![RecordedResult {
                name: step.into(),
                value: RecordedValue::File { value },
                hash: None,
            }],
            machine: None,
            failure: None,
        };
        folder.complete(&record, &self.docs).expect("a record");
        let (key, programs) = (identity.key.hex(), identity.programs.hex());
        run.point_to(&folder, &key, &programs, &self.docs)
            .expect("a pointer");
        at
    }
}

impl Drop for Folder {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.path);
    }
}

fn name(s: &str) -> Name {
    Name::new(s).expect("a name")
}

/// The identity of the step `i`, which runs.
fn runs(run: &PreparedRun<'_>, i: usize) -> StepIdentity {
    match &run.steps[i].plan {
        StepPlan::Run(Some(identity)) => *identity,
        other => panic!("{other:?}"),
    }
}

#[test]
fn a_run_finds_its_programs_once_and_keys_what_it_knows() {
    let folder = Folder::new("programs");
    let run = folder.prepare(false).expect("a plan");
    let names: Vec<_> = run.programs.iter().map(|p| &*p.name).collect();
    assert_eq!(names, ["sort_reads", "call"]);
    assert_eq!(run.programs[1].path, folder.path.join("bin/call"));
    let positions = run.steps.iter().map(|s| s.programs[0].1);
    assert_eq!(positions.collect::<Vec<_>>(), [0, 1]);
    runs(&run, 0);
    assert!(matches!(run.steps[1].plan, StepPlan::Run(None)));
    // The side that the run does not take asks for no program.
    fs::remove_file(folder.path.join("bin/call")).expect("the program goes");
    let run = folder.prepare(true).expect("a plan");
    assert_eq!(run.programs.len(), 1);
    assert!(matches!(run.steps[1].plan, StepPlan::NoProgram));
}

#[test]
fn a_complete_step_is_reused_and_the_step_below_it_has_a_key() {
    let folder = Folder::new("reuse");
    let first = runs(&folder.prepare(false).expect("a plan"), 0);
    let result = folder.complete("sorted", first, "sorted reads");
    let run = folder.prepare(false).expect("a plan");
    let StepPlan::Reuse(identity, record) = &run.steps[0].plan else {
        panic!("{:?}", run.steps[0].plan);
    };
    assert_eq!((*identity, &*record.step), (first, "sorted"));
    folder.complete("called", runs(&run, 1), "variants");
    let run = folder.prepare(false).expect("a plan");
    assert!(
        run.steps
            .iter()
            .all(|s| matches!(s.plan, StepPlan::Reuse(..)))
    );
    // A result that has changed or gone is made again.
    fs::write(&result, "other reads").expect("a file");
    assert_eq!(runs(&folder.prepare(false).expect("a plan"), 0), first);
    fs::remove_file(&result).expect("the file goes");
    assert_eq!(runs(&folder.prepare(false).expect("a plan"), 0), first);
}

#[test]
fn a_change_of_a_program_keeps_the_key_and_one_of_the_language_does_not() {
    let mut folder = Folder::new("changes");
    let of = |folder: &Folder| runs(&folder.prepare(false).expect("a plan"), 0);
    let first = of(&folder);
    // The value of a variable that is handed over is no part of the key.
    folder.set("LICENSE", "two");
    assert_eq!(of(&folder), first);
    folder.program("sort_reads", "2");
    let second = of(&folder);
    assert_eq!(second.key, first.key);
    assert_ne!(second.programs, first.programs);
    folder.set("LANG", "de_DE.UTF-8");
    assert_ne!(of(&folder).key, first.key);
}

#[test]
fn what_a_step_cannot_run_with_names_the_step() {
    let mut folder = Folder::new("faults");
    let call = folder.path.join("bin/call");
    fs::remove_file(&call).expect("the program goes");
    let e = folder.prepare(false).expect_err("no program");
    assert_eq!(e.step.as_str(), "called");
    assert!(matches!(&e.fault, StepFault::Program { name, .. } if name == "call"));
    assert_eq!(e.diagnostic(&R8Syntax).code, "program_missing");
    // The value was read before the file changed.
    let given = folder.call(true);
    fs::write(folder.path.join("a.fq"), "TTTTTT").expect("a file");
    let e = prepare(given, &mut SessionHashes::default(), &mut |_| {}).expect_err("changed");
    assert_eq!(e.step.as_str(), "sorted");
    assert!(matches!(e.fault, StepFault::File(_)));
    assert_eq!(e.diagnostic(&R8Syntax).code, "file_changed");
    folder.variables.remove(1);
    let e = folder.prepare(true).expect_err("a variable");
    assert!(matches!(e.fault, StepFault::Variable { unset, .. } if unset.name == "LICENSE"));
}

#[test]
fn the_request_lists_each_program_that_the_run_can_start() {
    let folder = Folder::new("request");
    let asked = |quick| {
        let request = folder.prepare(quick).expect("a plan").request();
        let steps = request.workflows[0].steps.iter();
        let of = |s: &RequestedStep| {
            (
                s.step.to_string(),
                s.programs[0].file.clone().expect("a file").path,
            )
        };
        steps.map(of).collect::<Vec<_>>()
    };
    let file = |name: &str| {
        folder
            .path
            .join("bin")
            .join(name)
            .to_string_lossy()
            .into_owned()
    };
    let sorted = ("sorted".to_string(), file("sort_reads"));
    let both = [sorted.clone(), ("called".to_string(), file("call"))];
    assert_eq!(asked(false), both);
    assert_eq!(asked(true), [sorted]);
    // A step whose results are reused stays in the request.
    let first = runs(&folder.prepare(false).expect("a plan"), 0);
    folder.complete("sorted", first, "sorted reads");
    assert_eq!(asked(false), both);
}

#[test]
fn a_question_before_the_call_lists_both_sides_of_a_condition() {
    let folder = Folder::new("before");
    let asked = || {
        let call = WorkflowCall {
            arguments: Vec::new(),
            ..folder.call(true)
        };
        requested(&call, &mut SessionHashes::default(), &mut |_| {})
    };
    // The run that is prepared with the arguments asks about the same files.
    let before = asked().expect("the programs");
    assert_eq!(before.steps.len(), 2);
    let run = folder.prepare(false).expect("a plan").request();
    assert_eq!(run.workflows, [before]);

    // `call` starts only where the condition does not hold, and `sort_reads` always does.
    fs::remove_file(folder.path.join("bin/call")).expect("the program");
    let steps = asked().expect("the programs").steps;
    assert!(steps[0].programs[0].file.is_some() && steps[1].programs[0].file.is_none());
    fs::remove_file(folder.path.join("bin/sort_reads")).expect("the program");
    let error = asked().expect_err("a missing program");
    assert_eq!(error.step.as_str(), "sorted");
    assert_eq!(error.diagnostic(&R8Syntax).code, "program_missing");
}
