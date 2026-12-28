//! The store of consents: what it keeps for each place, and which files it reads as no answer.

use std::fs;
use std::path::{Path, PathBuf};

use rtemis_r8::consent::{
    ConsentRequest, RequestedFile, RequestedProgram, RequestedStep, RequestedWorkflow,
};
use rtemis_r8::identity::Digest;
use rtemis_r8::ir::Command;
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8_run::ConsentStore;

/// A folder of one test, removed at its end.
struct Folder(PathBuf);

impl Folder {
    fn new(name: &str) -> Folder {
        let own = format!("r8-consent-{name}-{}", std::process::id());
        let path = std::env::temp_dir().join(own);
        let _ = fs::remove_dir_all(&path);
        fs::create_dir_all(&path).expect("a folder");
        Folder(path)
    }

    fn script(&self, name: &str) -> PathBuf {
        let path = self.0.join(name);
        fs::write(&path, "").expect("a script");
        path
    }

    fn store(&self) -> ConsentStore {
        ConsentStore::new(self.data())
    }

    fn data(&self) -> PathBuf {
        self.0.join("data").join("programs")
    }

    /// The one file of the store.
    fn kept(&self) -> PathBuf {
        let mut files = fs::read_dir(self.data()).expect("the store");
        let file = files.next().expect("a file").expect("an entry").path();
        assert!(files.next().is_none());
        file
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

/// A request of the workflow `workflow`, whose one step starts `program`.
fn request(workflow: &str, program: &str) -> ConsentRequest {
    let command = Command {
        program: program.into(),
        args: Vec::new(),
        env: Vec::new(),
        pass_env: Vec::new(),
    };
    let programs = vec![RequestedProgram {
        command,
        file: Some(RequestedFile {
            path: format!("/usr/bin/{program}"),
            hash: Digest::of(program.as_bytes()),
        }),
    }];
    let step = name("sorted");
    ConsentRequest {
        workflows: vec![RequestedWorkflow {
            name: QualifiedName::new(name("study"), name(workflow)),
            steps: vec![RequestedStep { step, programs }],
        }],
        changed: Vec::new(),
    }
}

#[test]
fn an_answer_is_kept_for_its_place_alone() {
    let folder = Folder::new("place");
    let (store, asked) = (folder.store(), request("align", "bwa"));
    let (one, other) = (folder.script("one.r8"), folder.script("other.r8"));
    assert!(!asked.is_allowed(&store.read(&one).expect("a record")));
    assert!(!folder.data().exists());

    let record = store.allow(&one, &asked).expect("a kept answer");
    assert!(asked.allowed_at(&record) > Some(0));
    assert_eq!(store.read(&one).expect("a record"), record);
    assert!(asked.is_allowed(&record));
    assert!(!asked.is_allowed(&store.read(&other).expect("a record")));
    assert!(!asked.is_allowed(&store.read(&folder.0).expect("a record")));
}

#[test]
fn an_answer_about_one_workflow_keeps_those_about_the_others() {
    let folder = Folder::new("workflows");
    let (store, script) = (folder.store(), folder.script("study.r8"));
    let (align, count) = (request("align", "bwa"), request("count", "salmon"));
    store.allow(&script, &align).expect("a kept answer");
    let record = store.allow(&script, &count).expect("a kept answer");
    assert!(align.is_allowed(&record) && count.is_allowed(&record));
}

#[test]
fn a_damaged_file_and_the_file_of_another_place_are_no_answer() {
    let folder = Folder::new("damaged");
    let (store, asked) = (folder.store(), request("align", "bwa"));
    let (one, other) = (folder.script("one.r8"), folder.script("other.r8"));
    store.allow(&one, &asked).expect("a kept answer");
    let kept = folder.kept();
    let whole = fs::read(&kept).expect("the file");

    let mut damaged = whole.clone();
    *damaged.last_mut().expect("a byte") ^= 1;
    fs::write(&kept, damaged).expect("a write");
    assert!(!asked.is_allowed(&store.read(&one).expect("a record")));

    // The bytes of one place under the name of another.
    fs::remove_file(&kept).expect("a removal");
    store
        .allow(&other, &request("count", "salmon"))
        .expect("a kept answer");
    fs::write(folder.kept(), whole).expect("a write");
    assert!(!asked.is_allowed(&store.read(&other).expect("a record")));
}

#[test]
fn a_place_that_does_not_exist_is_an_error() {
    let folder = Folder::new("absent");
    assert!(
        folder
            .store()
            .read(Path::new("/data/study/absent.r8"))
            .is_err()
    );
}

#[cfg(unix)]
#[test]
fn a_link_names_the_place_that_it_leads_to_and_the_user_alone_reads_the_store() {
    use std::os::unix::fs::{PermissionsExt, symlink};
    let folder = Folder::new("private");
    let (store, script) = (folder.store(), folder.script("study.r8"));
    let link = folder.0.join("link.r8");
    symlink(&script, &link).expect("a link");
    let asked = request("align", "bwa");
    store.allow(&link, &asked).expect("a kept answer");
    assert!(asked.is_allowed(&store.read(&script).expect("a record")));
    let mode = |path: &Path| fs::metadata(path).expect("a file").permissions().mode() & 0o777;
    assert_eq!((mode(&folder.data()), mode(&folder.kept())), (0o700, 0o600));
}
