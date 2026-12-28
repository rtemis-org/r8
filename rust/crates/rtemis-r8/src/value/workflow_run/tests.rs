use std::path::PathBuf;

use super::*;
use crate::identity::Digest;
use crate::layout::LayoutOptions;
use crate::problem::R8Syntax;
use crate::registry::Registry;
use crate::rules::DocumentSet;
use crate::value::{DirectoryEntry, FileContents};

fn docs() -> Arc<Snapshot> {
    Registry::new().snapshot()
}

/// A folder that its test removes.
struct Folder(PathBuf);

impl Folder {
    fn new(name: &str) -> Folder {
        let name = format!("r8-workflow-run-{name}-{}", std::process::id());
        let path = std::env::temp_dir().join(name);
        let _ = std::fs::remove_dir_all(&path);
        std::fs::create_dir_all(&path).unwrap();
        Folder(path)
    }
}

impl Drop for Folder {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn a_file(path: &Path) -> Arc<OwnedFile> {
    let contents = FileContents {
        basename: path.file_name().unwrap().to_str().unwrap().into(),
        digest: Digest::of(b"reads"),
        size: 5,
    };
    let path = path.to_str().unwrap().into();
    Arc::new(OwnedFile::new(contents, Some(path), None, Vec::new()).unwrap())
}

fn a_directory(path: &Path) -> Arc<OwnedDirectory> {
    let entry = DirectoryEntry::File {
        digest: Digest::of(b"counts"),
        size: 6,
    };
    let path = Some(path.to_str().unwrap().into());
    let entries = vec![("quant.sf".into(), entry)];
    Arc::new(OwnedDirectory::new("quant".into(), path, entries).unwrap())
}

fn program(exit: ProgramExit) -> ProgramRecord {
    ProgramRecord {
        name: "samtools".into(),
        path: "/opt/bin/samtools".into(),
        hash: Digest::of(b"samtools").to_string(),
        arguments: Arguments(vec![Some("sort".into()), None, Some(String::new())]),
        env: ByName(vec![
            (
                "OMP_NUM_THREADS".into(),
                RecordedValue::of_variable("4", false),
            ),
            ("LICENSE".into(), RecordedValue::of_variable("s3cret", true)),
        ]),
        pass_env: Names(vec!["HF_TOKEN".into()]),
        exit,
        cpu_time: 1.5,
        peak_memory: 8e9,
        waited: 0.0,
        left_processes: false,
        cut_short: false,
        errors: "errors-1.txt".into(),
    }
}

/// The record of a step whose folder is `folder`, with a value of each variant.
fn a_step(folder: &Path) -> StepRecord {
    let hash = Digest::of(b"hash").to_string();
    let result = |name: &str, value, hash: Option<&String>| RecordedResult {
        name: name.into(),
        value,
        hash: hash.cloned(),
    };
    let input = |name: &str, place: Option<&str>, value| RecordedArgument {
        name: name.into(),
        place: place.map(String::from),
        value,
    };
    let from_step = RecordedValue::FromStep {
        step: "trimmed".into(),
        result: "reads".into(),
        hash: hash.clone(),
    };
    let stored = RecordedValue::Stored {
        value: a_file(&folder.join("counts.r8d")),
        hash: hash.clone(),
    };
    StepRecord {
        run: "20261228-101500-align-7f3a".into(),
        step: "sorted".into(),
        folder: Some("01-sorted".into()),
        status: StepStatus::Completed,
        key: None,
        reused_from: None,
        started: Some(Moment(1_798_452_900_000_001)),
        ended: Some(Moment(1_798_452_960_000_000)),
        elapsed: Some(59.5),
        programs: vec![
            program(ProgramExit::Code { code: 0 }),
            program(ProgramExit::Signal { signal: 13 }),
            program(ProgramExit::Stopped),
        ],
        changed_programs: vec![ProgramChange {
            name: "samtools".into(),
            path: "/opt/bin/samtools".into(),
            before: Digest::of(b"before").to_string(),
            now: Digest::of(b"now").to_string(),
        }],
        rerun_reason: Some(RerunReason::Program {
            names: Names(vec!["samtools".into()]),
        }),
        inputs: vec![
            input("reads", Some("../inputs/1/a.bam"), from_step),
            input(
                "sample",
                None,
                RecordedValue::Text {
                    value: Some("a".into()),
                },
            ),
            input("note", None, RecordedValue::Text { value: None }),
            input("level", None, RecordedValue::Number { value: Some(9.0) }),
            input("fast", None, RecordedValue::Logical { value: Some(true) }),
            input("token", None, RecordedValue::Withheld),
            input(
                "sites",
                None,
                RecordedValue::Computed {
                    step: "sites".into(),
                    key: hash.clone(),
                },
            ),
        ],
        written: vec![WrittenFile {
            result: "bam".into(),
            path: "work/s1.bam".into(),
            size: 5.0,
            modified: "1798452950.123456789".into(),
            changed: Some("1798452950.123456789".into()),
            inode: Some("18446744073709551615".into()),
        }],
        results: vec![
            result(
                "bam",
                RecordedValue::File {
                    value: a_file(&folder.join("work/s1.bam")),
                },
                Some(&hash),
            ),
            result(
                "quant",
                RecordedValue::Directory {
                    value: a_directory(&folder.join("work/quant")),
                },
                Some(&hash),
            ),
            result("counts", stored, Some(&hash)),
            result("secret", RecordedValue::Withheld, None),
        ],
        machine: Some(RunMachine {
            host: "node7".into(),
            system: "Linux 6.8".into(),
            processor: "x86_64".into(),
            memory: 549_755_813_888.0,
        }),
        failure: Some(RunFailure {
            code: "program_failed".into(),
            message: "The program failed.".into(),
        }),
    }
}

fn a_run(status: RunStatus, steps: Vec<StepRecord>) -> WorkflowRun {
    WorkflowRun {
        name: "20261228-101500-align-7f3a".into(),
        status,
        r8_version: "0.1.0".into(),
        r8_build: Some("0.1.0".into()),
        settings: ByName(vec![("math_library".into(), "portable".into())]),
        started: Moment(1_798_452_900_000_000),
        ended: None,
        workflow: "rna::align".into(),
        digest: "R8WD".into(),
        hash: "R8WH".into(),
        declaration: b"{}".as_slice().into(),
        script: None,
        arguments: Vec::new(),
        consent: Some(RunConsent {
            by: ConsentSource::CallOption,
            at: Moment(0),
        }),
        process: RunProcess {
            host: "node7".into(),
            id: 4711,
            started: Moment(1_798_452_899_000_000),
        },
        environment: ByName(vec![("PATH".into(), "/usr/bin".into())]),
        steps,
        failure: None,
    }
}

/// The value of the `.r8d` file `path`, read under `docs`.
fn opened(path: &Path, docs: &Snapshot) -> OwnedValue {
    match Cell::from_file(&mut r8d::open_file(path).unwrap(), docs) {
        Ok((Cell::Value(x), _)) => x,
        other => panic!("{other:?}"),
    }
}

/// The path of the value of each result that has one.
fn paths(step: &StepRecord) -> Vec<PathBuf> {
    let path = |r: &RecordedResult| match &r.value {
        RecordedValue::File { value } | RecordedValue::Stored { value, .. } => {
            value.path().map(PathBuf::from)
        }
        RecordedValue::Directory { value } => value.path().map(PathBuf::from),
        _ => None,
    };
    step.results.iter().filter_map(path).collect()
}

#[test]
fn a_record_reads_back_as_it_was_written_and_moves_with_its_folder() {
    let (docs, folder) = (&docs(), Folder::new("moves"));
    let (before, after) = (folder.0.join("run"), folder.0.join("moved"));
    let in_step = before.join("01-sorted");
    std::fs::create_dir_all(&in_step).unwrap();

    let step = a_step(&in_step);
    let at = in_step.join("step.r8d");
    step.write_file(&at, docs).unwrap();
    let read = StepRecord::of(&opened(&at, docs)).unwrap();
    assert_eq!(read, step);
    assert_eq!(paths(&read), paths(&step));

    // The run's file stands one folder higher, and its paths count from there.
    let run = a_run(RunStatus::Completed, vec![read]);
    let at = before.join("run.r8d");
    run.write_file(&at, docs).unwrap();
    std::fs::rename(&before, &after).unwrap();
    let read = WorkflowRun::of(&opened(&after.join("run.r8d"), docs)).unwrap();
    assert_eq!(read, run);
    let moved = after.join("01-sorted");
    let expected = ["work/s1.bam", "work/quant", "counts.r8d"].map(|p| moved.join(p));
    assert_eq!(paths(&read.steps[0]), expected);
    let step = opened(&moved.join("step.r8d"), docs);
    assert_eq!(paths(&StepRecord::of(&step).unwrap()), expected);
}

#[test]
fn a_record_holds_no_sensitive_value() {
    let docs = &docs();
    let step = a_step(Path::new("/runs/01-sorted"));
    let value = step.value(docs).unwrap();
    let print = value.layout(&LayoutOptions::default()).to_string();
    assert!(!print.contains("s3cret") && !format!("{value:?}").contains("s3cret"));
}

#[test]
fn each_state_reads_back() {
    let docs = &docs();
    let runs = [
        RunStatus::Pending,
        RunStatus::Running,
        RunStatus::AwaitingAnswer,
        RunStatus::Paused,
        RunStatus::Completed,
        RunStatus::Failed,
        RunStatus::Aborted,
    ];
    for x in runs {
        assert_eq!(RunStatus::of(&x.value(docs).unwrap()), Ok(x));
    }
    let steps = [
        StepStatus::Pending,
        StepStatus::Running,
        StepStatus::AwaitingAnswer,
        StepStatus::Completed,
        StepStatus::Reused,
        StepStatus::Kept,
        StepStatus::Failed,
        StepStatus::Aborted,
        StepStatus::Skipped,
    ];
    for x in [
        ConsentSource::Answer,
        ConsentSource::KeptAnswer,
        ConsentSource::CallOption,
    ] {
        assert_eq!(ConsentSource::of(&x.value(docs).unwrap()), Ok(x));
    }
    for x in steps {
        assert_eq!(StepStatus::of(&x.value(docs).unwrap()), Ok(x));
    }
}

/// The declarations of another build, whose type `name` `change` has changed.
fn other_build(name: &str, change: impl Fn(&mut TypeDef)) -> Snapshot {
    let mut documents: Vec<_> = docs().documents().to_vec();
    let types = documents.iter_mut().flat_map(|d| &mut d.types);
    types.filter(|t| t.name().as_str() == name).for_each(change);
    Snapshot::new(Arc::new(DocumentSet::from(documents)))
}

fn fields(def: &mut TypeDef) -> &mut Vec<FieldDef> {
    match def {
        TypeDef::Struct(s) => &mut s.fields,
        other => panic!("{other:?}"),
    }
}

/// Why the `RunFailure` of `cells`, which a build of the declarations `other` wrote into a
/// file, does not read.
fn refusal(other: &Snapshot, cells: &[&str]) -> UnreadRecord {
    let folder = Folder::new("builds");
    let cells = cells.iter().map(|x| Cell::Text((*x).into())).collect();
    let at = folder.0.join("failure.r8d");
    let written = construct("RunFailure", 0, cells, other).unwrap();
    written.write_file(&at, true).unwrap();
    RunFailure::of(&opened(&at, &docs())).unwrap_err()
}

#[test]
fn a_record_whose_type_has_other_members_is_refused_with_the_type_and_the_member() {
    let later = other_build("RunFailure", |t| {
        fields(t).push(member("hint", &["The hint."], text()));
    });
    let unknown = fault("RunFailure", "hint", MemberFault::Unknown);
    assert_eq!(refusal(&later, &["a", "b", "c"]), unknown);

    let earlier = other_build("RunFailure", |t| {
        fields(t).pop();
    });
    let lacking = fault("RunFailure", "message", MemberFault::Lacking);
    assert_eq!(refusal(&earlier, &["a"]), lacking);

    // A member that has an absent value is lacking all the same.
    let earlier = other_build("RecordedResult", |t| {
        fields(t).pop();
    });
    let withheld = RecordedValue::Withheld.cell(&earlier).unwrap();
    let cells = vec![Cell::Text("bam".into()), withheld];
    let x = construct("RecordedResult", 0, cells, &earlier).unwrap();
    let lacking = fault("RecordedResult", "hash", MemberFault::Lacking);
    assert_eq!(RecordedResult::of(&x), Err(lacking));

    let other = other_build("RunFailure", |t| fields(t)[1].ty = FieldType::Logical);
    let cells = vec![Cell::Text("a".into()), Cell::Logical(true)];
    let x = construct("RunFailure", 0, cells, &other).unwrap();
    let of_type = fault("RunFailure", "message", MemberFault::Type);
    assert_eq!(RunFailure::of(&x), Err(of_type));
}

#[test]
fn a_value_of_another_type_and_an_unknown_variant_are_refused() {
    let docs = &docs();
    let x = RunStatus::Running.value(docs).unwrap();
    let of_type = |ty| Err::<(), _>(fault(ty, "", MemberFault::Type));
    assert_eq!(StepStatus::of(&x).map(drop), of_type("StepStatus"));
    assert_eq!(RunFailure::of(&x).map(drop), of_type("RunFailure"));

    let later = other_build("RunStatus", |t| match t {
        TypeDef::Enum(e) => e.variants[1].name = named("Suspended"),
        other => panic!("{other:?}"),
    });
    let x = construct("RunStatus", 1, Vec::new(), &later).unwrap();
    let unknown = fault("RunStatus", "Suspended", MemberFault::Unknown);
    assert_eq!(RunStatus::of(&x), Err(unknown));
}

#[test]
fn a_member_that_its_type_does_not_hold_is_refused() {
    let docs = &docs();
    let refused = |change: fn(&mut ProgramRecord)| {
        let mut x = program(ProgramExit::Stopped);
        change(&mut x);
        x.value(docs).is_err()
    };
    assert!(!refused(|_| {}));
    assert!(refused(|x| x.cpu_time = -1.0));
    assert!(refused(|x| x.peak_memory = -1.0));
    assert!(refused(|x| x.name = "a\0b".into()));
}

#[test]
fn a_step_that_runs_again_says_why() {
    let names = |names: &[&str]| Names(names.iter().map(|n| n.to_string()).collect());
    let one = names(&["sorted"]);
    let two = names(&["reads", "sorted"]);
    let texts = [
        RerunReason::Program { names: one.clone() },
        RerunReason::Input { names: one },
        RerunReason::Input { names: two },
        RerunReason::Variable {
            names: names(&["LANG"]),
        },
        RerunReason::Call {
            names: names(&["samtools"]),
        },
        RerunReason::Build,
        RerunReason::Setting {
            names: names(&["math_library"]),
        },
        RerunReason::Result,
    ]
    .map(|reason| reason.text(&R8Syntax));
    assert_eq!(
        texts,
        [
            "its program `sorted` changed",
            "its input `sorted` changed",
            "its inputs `reads` and `sorted` changed",
            "the environment variable `LANG` changed",
            "its call of `samtools` changed",
            "r8 was updated",
            "r8's setting `math_library` changed",
            "a file of its earlier result is gone or changed",
        ]
    );
}
