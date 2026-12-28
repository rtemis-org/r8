//! The folders of a run: their names, and that each is made once.

use std::collections::BTreeSet;
use std::fs;
use std::path::PathBuf;

use rtemis_r8::civil;
use rtemis_r8::name::Name;
use rtemis_r8_run::RunFolder;

/// A folder of one test, removed at its end.
struct Folder(PathBuf);

impl Folder {
    fn new(name: &str) -> Folder {
        let own = format!("r8-folder-{name}-{}", std::process::id());
        let path = std::env::temp_dir().join(own);
        let _ = fs::remove_dir_all(&path);
        fs::create_dir_all(&path).expect("a folder");
        Folder(path)
    }

    /// A run of `call_variants` with `steps` steps in the folder `r8_runs`.
    fn run(&self, steps: usize) -> RunFolder {
        let start = civil::parse("2026-12-27T14:22:33.5").expect("a civil date-time");
        let runs = self.0.join("r8_runs");
        RunFolder::create(&runs, &name("call_variants"), start, steps).expect("a run")
    }
}

impl Drop for Folder {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn name(s: &str) -> Name {
    Name::new(s).expect("a name")
}

#[test]
fn a_run_takes_a_folder_named_by_its_start_and_its_workflow() {
    let folder = Folder::new("run");
    let run = folder.run(3);
    let own = run.name();
    let drawn = own.strip_prefix("20261227-142233-call_variants-");
    let drawn = drawn.unwrap_or_else(|| panic!("{own}"));
    assert_eq!(drawn.len(), 4, "{own}");
    assert!(drawn.chars().all(|c| c.is_ascii_hexdigit()), "{own}");
    assert_eq!(run.path(), folder.0.join("r8_runs").join(&own));
    assert!(run.path().is_dir());
    assert_eq!(run.record(), run.path().join("run.r8d"));
    assert!(!run.record().exists());
}

#[test]
fn runs_that_start_at_once_take_folders_of_their_own() {
    let folder = Folder::new("at-once");
    let names: Vec<String> = std::thread::scope(|s| {
        let threads: Vec<_> = (0..8)
            .map(|_| s.spawn(|| (0..8).map(|_| folder.run(1).name()).collect::<Vec<_>>()))
            .collect();
        let done = threads.into_iter().map(|t| t.join().expect("a thread"));
        done.flatten().collect()
    });
    assert_eq!(names.len(), 64);
    assert_eq!(names.iter().collect::<BTreeSet<_>>().len(), 64);
}

#[test]
fn a_step_takes_its_number_and_its_name() {
    let folder = Folder::new("step");
    for (steps, position, expected) in [
        (3, 0, "01-sorted"),
        (99, 98, "99-sorted"),
        (100, 0, "001-sorted"),
        (1000, 9, "0010-sorted"),
    ] {
        let step = folder.run(steps).step(position, &name("sorted"));
        let step = step.expect("a step");
        assert_eq!(step.name(), expected, "{steps} steps");
        assert!(step.work().is_dir());
        // R8's own files stand beside `work/`.
        for file in [step.record(), step.exits(), step.errors(0)] {
            assert_eq!(file.parent(), Some(step.path()));
            assert!(!file.exists());
        }
        assert_eq!(step.errors(1), step.path().join("errors-2.txt"));
    }
}

#[test]
fn a_further_attempt_leaves_the_earlier_one_as_it_was() {
    let folder = Folder::new("attempt");
    let run = folder.run(2);
    let attempt = || run.step(1, &name("called")).expect("a step");
    let first = attempt();
    fs::write(first.work().join("called.vcf"), "partial").expect("a file");
    assert_eq!(first.name(), "02-called");
    assert_eq!(attempt().name(), "02-called.2");
    assert_eq!(attempt().name(), "02-called.3");
    let kept = fs::read_to_string(first.work().join("called.vcf"));
    assert_eq!(kept.expect("the file"), "partial");
}

#[test]
fn a_new_folder_of_runs_is_outside_of_git_and_one_that_exists_stays_as_it_is() {
    let folder = Folder::new("ignored");
    let ignored = folder.0.join("r8_runs").join(".gitignore");
    folder.run(1);
    assert_eq!(fs::read_to_string(&ignored).expect("the file"), "*\n");
    fs::remove_file(&ignored).expect("the user removes it");
    folder.run(1);
    assert!(!ignored.exists());
    let deep = folder.0.join("a").join("b");
    RunFolder::create(&deep, &name("w"), 0, 1).expect("a run");
    assert!(deep.join(".gitignore").exists());
    assert!(!folder.0.join("a").join(".gitignore").exists());
}

#[test]
fn a_folder_that_cannot_be_made_gives_the_error_of_the_system() {
    let folder = Folder::new("refused");
    let runs = folder.0.join("r8_runs");
    fs::write(&runs, "a file").expect("a file");
    let made = RunFolder::create(&runs, &name("w"), 0, 1);
    assert!(made.is_err());
    fs::remove_file(&runs).expect("the file goes");
    let run = folder.run(1);
    fs::remove_dir_all(run.path()).expect("the run goes");
    let step = run.step(0, &name("sorted"));
    assert_eq!(step.unwrap_err().kind(), std::io::ErrorKind::NotFound);
}
