//! The links of a step's inputs, beside the folder of its programs.
#![cfg(unix)]

use std::fs;
use std::path::PathBuf;

use rtemis_r8::file_value::{DirectoryEntry, FileContents, OwnedDirectory, OwnedFile};
use rtemis_r8::identity::Digest;
use rtemis_r8::name::Name;
use rtemis_r8_run::{Input, LinkError, LinkedInputs, RunFolder, StepFolder, input_places};

/// A folder of one test with the folder of a step, removed at its end.
struct Folder(PathBuf, StepFolder);

impl Folder {
    fn new(name: &str) -> Folder {
        let own = format!("r8-inputs-{name}-{}", std::process::id());
        let path = std::env::temp_dir().join(own);
        let _ = fs::remove_dir_all(&path);
        let of = |n| Name::new(n).expect("a name");
        let run = RunFolder::create(&path.join("runs"), &of("w"), 0, 1).expect("a run");
        let step = run.step(0, &of("sorted")).expect("a step");
        Folder(path, step)
    }

    /// The file `path` of the text `path`, with the secondary files of these endings.
    fn file(&self, path: &str, endings: &[&str]) -> OwnedFile {
        let at = self.0.join(path);
        fs::create_dir_all(at.parent().expect("a folder")).expect("a folder");
        let written = |ending: &str| {
            let text = [path, ending].concat();
            let at = self.0.join(&text);
            fs::write(&at, &text).expect("a file");
            let basename = at.file_name().expect("a name").to_string_lossy();
            FileContents {
                basename: (*basename).into(),
                digest: Digest::of(text.as_bytes()),
                size: text.len() as u64,
            }
        };
        let contents = written("");
        let beside = endings.iter().map(|e| ((*e).into(), written(e)));
        let path = Some(at.to_string_lossy().into());
        OwnedFile::new(contents, path, None, beside.collect()).expect("a file")
    }

    /// The directory `path` with the file `a/b.txt` and the empty directory `none`.
    fn directory(&self, path: &str) -> OwnedDirectory {
        let file = self.file(&[path, "/a/b.txt"].concat(), &[]);
        let at = self.0.join(path);
        fs::create_dir_all(at.join("none")).expect("a folder");
        let entry = DirectoryEntry::File {
            digest: file.contents().digest,
            size: file.contents().size,
        };
        let entries = vec![
            ("a".into(), DirectoryEntry::Directory),
            ("a/b.txt".into(), entry),
            ("none".into(), DirectoryEntry::Directory),
        ];
        let name = at.file_name().expect("a name").to_string_lossy();
        let path = Some(at.to_string_lossy().into());
        OwnedDirectory::new((*name).into(), path, entries).expect("a directory")
    }

    fn link(&self, inputs: &[Input<'_>]) -> LinkedInputs {
        self.1.link_inputs(inputs).expect("links")
    }

    /// The text of the file that a program reads at `place`.
    fn read(&self, place: &str) -> String {
        fs::read_to_string(self.1.work().join(place)).expect("a text")
    }
}

impl Drop for Folder {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

#[test]
fn an_input_keeps_its_name_and_its_secondary_files() {
    let f = Folder::new("name");
    let bam = f.file("x/s1.bam", &[".bai"]);
    let of = f.link(&[Input::File(&bam)]);
    assert_eq!(of.places, ["../inputs/1/s1.bam"]);
    assert_eq!(f.read("../inputs/1/s1.bam"), "x/s1.bam");
    assert_eq!(f.read("../inputs/1/s1.bam.bai"), "x/s1.bam.bai");
    // A result of the name of an input is a file of its own.
    fs::write(f.1.work().join("s1.bam"), "a result").expect("a result");
    assert_eq!(f.read("../inputs/1/s1.bam"), "x/s1.bam");
}

#[test]
fn each_input_has_a_place_and_an_equal_one_the_same() {
    let f = Folder::new("equal");
    let [a, b] = ["x/r.fq", "y/r.fq"].map(|p| f.file(p, &[]));
    let with_index = f.file("x/r.fq", &[".gzi"]);
    let inputs = [&a, &b, &a, &with_index].map(Input::File);
    let want = [1, 2, 1, 3].map(|n| format!("../inputs/{n}/r.fq"));
    assert_eq!(input_places(&inputs), want);
    let of = f.link(&inputs);
    assert_eq!(of.places, want);
    assert_eq!(f.read("../inputs/2/r.fq"), "y/r.fq");
    assert_eq!(f.read("../inputs/3/r.fq.gzi"), "x/r.fq.gzi");
    assert!(!f.1.path().join("inputs/1/r.fq.gzi").exists());
}

/// The link to a result of a run is relative, so that a folder of runs can be moved.
#[test]
fn a_result_of_a_run_is_linked_by_a_relative_path() {
    let f = Folder::new("moved");
    let own = f.file("x/a.txt", &[]);
    let result = f.file("runs/earlier/01-made/work/b.txt", &[]);
    let index = f.directory("runs/earlier/01-made/work/index");
    let inputs = [
        Input::File(&own),
        Input::File(&result),
        Input::Directory(&index),
    ];
    let of = f.link(&inputs);
    let link = |path: &str| fs::read_link(f.1.path().join(path)).expect("a link");
    assert_eq!(link("inputs/1/a.txt"), f.0.join("x/a.txt"));
    let relative = "../../../../earlier/01-made/work/b.txt";
    assert_eq!(link("inputs/2/b.txt"), PathBuf::from(relative));
    let text = "runs/earlier/01-made/work/b.txt";
    assert_eq!(f.read(&of.places[1]), text);
    let entry = f.read("../inputs/3/index/a/b.txt");
    assert!(entry.ends_with("work/index/a/b.txt"), "{entry}");
    let moved = f.0.join("moved");
    fs::rename(f.0.join("runs"), &moved).expect("a move");
    let step = f.1.path().strip_prefix(f.0.join("runs")).expect("a step");
    let read = fs::read_to_string(moved.join(step).join("inputs/2/b.txt"));
    assert_eq!(read.expect("a text"), text);
}

#[test]
fn a_directory_is_a_folder_of_links() {
    let f = Folder::new("directory");
    let x = f.directory("x/index");
    let of = f.link(&[&x, &x].map(Input::Directory));
    assert_eq!(of.places, ["../inputs/1/index"; 2]);
    let own = f.1.path().join("inputs/1/index");
    assert!(own.join("none").is_dir());
    fs::write(own.join("new"), "").expect("a file");
    assert!(!f.0.join("x/index/new").exists());
    assert_eq!(of.changed(), None);
}

/// A program can write through a link, and a step whose input changed is told apart.
#[test]
fn a_changed_input_is_found() {
    let f = Folder::new("changed");
    let bam = f.file("x/s1.bam", &[".bai"]);
    let of = f.link(&[Input::File(&bam)]);
    // A read changes nothing.
    f.read(&of.places[0]);
    assert_eq!(of.changed(), None);
    let index = f.1.work().join("../inputs/1/s1.bam.bai");
    fs::write(index, "written by a program").expect("a write");
    assert_eq!(of.changed(), Some(&*f.0.join("x/s1.bam.bai")));
    fs::remove_file(f.0.join("x/s1.bam")).expect("a removal");
    assert_eq!(of.changed(), Some(&*f.0.join("x/s1.bam")));
}

#[test]
fn an_input_that_is_not_there_is_refused() {
    let f = Folder::new("refused");
    let own = f.file("x/a.txt", &[]);
    let of = OwnedFile::new(own.contents().clone(), None, None, Vec::new()).expect("a file");
    let refused = f.1.link_inputs(&[Input::File(&of)]);
    assert!(matches!(refused, Err(LinkError::NoPath { basename }) if basename == "a.txt"));
    let g = Folder::new("gone");
    let gone = g.file("x/a.txt", &[]);
    fs::remove_file(g.0.join("x/a.txt")).expect("a removal");
    let refused = g.1.link_inputs(&[Input::File(&gone)]);
    assert!(matches!(refused, Err(LinkError::System { path, .. }) if path.ends_with("x/a.txt")));
}
