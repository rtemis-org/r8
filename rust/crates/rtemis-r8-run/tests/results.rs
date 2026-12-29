//! The files of a step's results, and the records that the folders of a run take.
#![cfg(unix)]

use std::fs;
use std::os::unix::fs::{MetadataExt, PermissionsExt, symlink};
use std::path::{Path, PathBuf};
use std::time::Duration;

use rtemis_r8::name::Name;
use rtemis_r8::r8d::open_file;
use rtemis_r8::registry::Registry;
use rtemis_r8::value::Cell;
use rtemis_r8::value::workflow_run::{
    Arguments, ByName, Names, ProgramExit, ProgramRecord, Recorded, StepPointer, StepRecord,
    StepStatus,
};
use rtemis_r8_run::{ResultFiles, RunFolder, pointer};

/// A folder of one test, removed at its end.
struct Folder(PathBuf);

impl Folder {
    fn new(name: &str) -> Folder {
        let own = format!("r8-results-{name}-{}", std::process::id());
        let path = std::env::temp_dir().join(own);
        let _ = fs::remove_dir_all(&path);
        fs::create_dir_all(&path).unwrap();
        Folder(path)
    }

    fn file(&self, path: &str, text: &str) -> PathBuf {
        let path = self.0.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(&path, text).unwrap();
        path
    }
}

impl Drop for Folder {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn mode(path: &Path) -> u32 {
    fs::metadata(path).unwrap().permissions().mode() & 0o777
}

#[test]
fn the_files_of_results_are_recorded_and_made_read_only() {
    let folder = Folder::new("files");
    let bam = folder.file("work/s1.bam", "reads");
    let quant = folder.file("work/quant/quant.sf", "counts");
    let nested = folder.file("work/quant/aux/log.txt", "log");
    let directory = folder.0.join("work/quant");

    let results = [("bam", &*bam), ("quant", &*directory)];
    let files = ResultFiles::of(results).unwrap();
    files.flush().unwrap();
    let written = files.written(&folder.0).unwrap();
    let paths: Vec<_> = written.iter().map(|w| (&*w.result, &*w.path)).collect();
    let expected = [
        ("bam", "work/s1.bam"),
        ("quant", "work/quant/aux/log.txt"),
        ("quant", "work/quant/quant.sf"),
    ];
    assert_eq!(paths, expected);
    let facts = fs::metadata(&bam).unwrap();
    let modified = format!("{}.{:09}", facts.mtime(), facts.mtime_nsec());
    assert_eq!((written[0].size, &written[0].modified), (5.0, &modified));
    assert_eq!(written[0].inode, Some(facts.ino().to_string()));

    files.protect().unwrap();
    for path in [&bam, &quant, &nested] {
        assert_eq!(mode(path) & 0o222, 0, "{}", path.display());
    }
    // The hash of a file is not kept until a while after its last change.
    let wait = files.settles_in().unwrap();
    assert!(
        wait > Duration::ZERO && wait <= Duration::from_secs(61),
        "{wait:?}"
    );
}

#[test]
fn a_file_of_the_user_that_a_result_links_to_keeps_its_permissions() {
    let folder = Folder::new("links");
    let own = folder.file("mine/a.txt", "mine");
    let before = mode(&own);
    fs::create_dir_all(folder.0.join("work/out")).unwrap();
    symlink(&own, folder.0.join("work/out/symbolic.txt")).unwrap();
    fs::hard_link(&own, folder.0.join("work/out/hard.txt")).unwrap();
    let out = folder.0.join("work/out");
    let files = ResultFiles::of([("out", &*out)]).unwrap();
    files.flush().unwrap();
    files.protect().unwrap();
    assert_eq!(mode(&own), before);
}

#[test]
fn a_result_that_is_not_there_is_named() {
    let folder = Folder::new("missing");
    let path = folder.0.join("work/s1.bam");
    let error = ResultFiles::of([("bam", &*path)]).unwrap_err();
    assert_eq!(error.path, path);
    assert_eq!(error.error.kind(), std::io::ErrorKind::NotFound);
}

fn failed_step(folder: &str) -> StepRecord {
    StepRecord {
        run: "r".into(),
        step: "called".into(),
        folder: Some(folder.into()),
        status: StepStatus::Failed,
        key: None,
        reused_from: None,
        started: None,
        ended: None,
        elapsed: None,
        programs: vec![ProgramRecord {
            name: "samtools".into(),
            path: "/opt/bin/samtools".into(),
            hash: "sha256:00".into(),
            arguments: Arguments::default(),
            env: ByName::default(),
            pass_env: Names::default(),
            exit: ProgramExit::Code { code: 1 },
            cpu_time: 0.0,
            peak_memory: 0.0,
            waited: 0.0,
            left_processes: false,
            cut_short: false,
            errors: "errors-1.txt".into(),
        }],
        changed_programs: Vec::new(),
        rerun_reason: None,
        inputs: Vec::new(),
        written: Vec::new(),
        results: Vec::new(),
        machine: None,
        failure: None,
    }
}

fn read<T: Recorded>(path: &Path) -> T {
    let docs = Registry::new().snapshot();
    match Cell::from_file(&mut open_file(path).unwrap(), &docs) {
        Ok((Cell::Value(x), _)) => T::of(&x).unwrap(),
        other => panic!("{other:?}"),
    }
}

#[test]
fn a_pointer_names_the_newest_step_of_its_key_and_its_programs() {
    let (folder, docs) = (Folder::new("pointer"), Registry::new().snapshot());
    let runs = folder.0.join("r8_runs");
    let name = |s| Name::new(s).unwrap();
    for _ in 0..2 {
        let run = RunFolder::create(&runs, &name("call"), 0, 1).unwrap();
        let step = run.step(0, &name("called")).unwrap();
        let record = failed_step(&step.name());
        step.write_exits(&record, &docs).unwrap();
        assert_eq!(read::<StepRecord>(&step.exits()), record);
        step.complete(&record, &docs).unwrap();
        run.point_to(&step, "ab", "cd", &docs).unwrap();
        let found: StepPointer = read(&pointer(&runs, "ab", "cd"));
        let expected = (run.name(), Some("01-called".to_string()));
        assert_eq!((found.run, found.folder), expected);
    }
}
