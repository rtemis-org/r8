use std::io::Write;
use std::path::PathBuf;
use std::time::Duration;

use rtemis_r8::diagnostic::Condition;
use rtemis_r8::identity::Digest;
use rtemis_r8::problem::R8Syntax;

use super::*;

/// A folder of the test `name`, removed at its end.
struct Dir(PathBuf);

impl Dir {
    fn new(name: &str) -> Dir {
        let at = std::env::temp_dir().join(format!("r8-file-{name}-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&at);
        std::fs::create_dir_all(&at).unwrap();
        Dir(at)
    }

    /// Writes the file `name`, last changed `age` seconds ago.
    fn write(&self, name: &str, bytes: &[u8], age: u64) {
        let mut file = File::create(self.0.join(name)).unwrap();
        file.write_all(bytes).unwrap();
        let at = SystemTime::now() - Duration::from_secs(age);
        file.set_modified(at).unwrap();
    }

    fn read(&self, path: &str, beside: &[&str]) -> Result<(OwnedFile, Vec<Diagnostic>), FileState> {
        let beside: Vec<Box<str>> = beside.iter().map(|e| (*e).into()).collect();
        read_file(path, &self.0, &beside, &mut |_| {})
    }
}

impl Drop for Dir {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

/// `bytes` in one block of BGZF.
#[cfg(feature = "gzip")]
fn bgzf(bytes: &[u8]) -> Vec<u8> {
    let gz = flate2::GzBuilder::new().extra(b"BC\x02\x00\x00\x00".to_vec());
    let mut to = gz.write(Vec::new(), Default::default());
    to.write_all(bytes).unwrap();
    to.finish().unwrap()
}

#[cfg(feature = "gzip")]
#[test]
fn a_file_is_read_with_the_files_beside_it() {
    let dir = Dir::new("beside");
    let bam = bgzf(b"BAM\x01 and more");
    dir.write("s1.bam", &bam, 60);
    dir.write("s1.bam.bai", b"BAI\x01", 0);
    dir.write("s1.txt", b"", 0);

    let (x, messages) = dir.read("s1.bam", &[".bai", "^.txt"]).unwrap();
    assert_eq!(messages, []);
    assert_eq!(x.format(), FileFormat::of_name("bam"));
    assert_eq!(x.path(), dir.0.join("s1.bam").to_str());
    let contents = |name: &str, bytes: &[u8]| FileContents {
        basename: name.into(),
        digest: Digest::of(bytes),
        size: bytes.len() as u64,
    };
    assert_eq!(*x.contents(), contents("s1.bam", &bam));
    assert_eq!(
        x.secondary_files(),
        [
            (".bai".into(), contents("s1.bam.bai", b"BAI\x01")),
            ("^.txt".into(), contents("s1.txt", b"")),
        ]
    );
    // An absolute path counts from no folder.
    let whole = dir.0.join("s1.bam");
    let (y, _) = read_file(whole.to_str().unwrap(), Path::new("none"), &[], &mut |_| {}).unwrap();
    assert_eq!((y.contents(), y.secondary_files().len()), (x.contents(), 0));
}

/// A file of several parts, of which each is counted.
#[test]
fn a_long_file_is_read_in_parts() {
    let dir = Dir::new("long");
    let bytes: Vec<u8> = (0..2 * PART + 5).map(|i| i as u8).collect();
    dir.write("x.bin", &bytes, 0);
    let mut parts = Vec::new();
    let (x, _) = read_file("x.bin", &dir.0, &[], &mut |n| parts.push(n)).unwrap();
    assert_eq!(x.contents().digest, Digest::of(&bytes));
    assert_eq!(parts, [PART as u64, PART as u64, 5]);
}

#[cfg(feature = "gzip")]
#[test]
fn a_message_states_a_name_of_another_format_and_an_older_index() {
    let dir = Dir::new("messages");
    dir.write("s1.vcf", &bgzf(b"BAM\x01"), 0);
    dir.write("s1.vcf.bai", b"BAI\x01", 60);
    let (x, messages) = dir.read("s1.vcf", &[".bai"]).unwrap();
    assert_eq!(x.format(), FileFormat::of_name("bam"));
    let codes: Vec<&str> = messages.iter().map(|d| &*d.code).collect();
    assert_eq!(codes, ["secondary_file_older", "format_differs"]);
    // The bytes before the cut of a damaged block still state the format.
    dir.write("s2.bam", &bgzf(b"BAM\x01")[..24], 0);
    assert_eq!(
        dir.read("s2.bam", &[]).unwrap().0.format(),
        FileFormat::of_name("bam")
    );
}

/// Each refusal states the whole path.
#[test]
fn a_path_that_is_no_file_is_refused() {
    let dir = Dir::new("refused");
    dir.write("s1.bam", b"x", 0);
    std::fs::create_dir(dir.0.join("runs")).unwrap();
    let said = |path: &str, beside: &[&str]| {
        let e = dir.read(path, beside).unwrap_err();
        (e.code(), e.headline(&R8Syntax))
    };
    let at = |name: &str| dir.0.join(name).display().to_string();
    let missing = "file_missing".to_string();
    assert_eq!(
        said("none.bam", &[]),
        (
            missing.clone(),
            format!("There is no file `{}`.", at("none.bam"))
        )
    );
    assert_eq!(
        said("runs", &[]),
        (
            missing.clone(),
            format!("`{}` is a directory, not a file.", at("runs"))
        )
    );
    assert_eq!(said("s1.bam/x", &[]).0, missing);
    assert_eq!(said("runs/..", &[]).0, missing);
    assert_eq!(
        said("s1.bam", &[".bai"]),
        (
            missing,
            format!(
                "There is no file `{}`, the secondary file `.bai` of `s1.bam`.",
                at("s1.bam.bai")
            )
        )
    );
}

/// A file that grows, and another file in its place, while it is read.
#[test]
fn a_file_that_changes_while_it_is_read_is_refused() {
    let dir = Dir::new("changes");
    let at = dir.0.join("x.bin");
    let grows = |_: u64| {
        let mut file = std::fs::OpenOptions::new().append(true).open(&at).unwrap();
        file.write_all(b"more").unwrap();
    };
    let replaced = |_: u64| {
        dir.write("new", b"other", 0);
        std::fs::rename(dir.0.join("new"), &at).unwrap();
    };
    let removed = |_: u64| std::fs::remove_file(&at).unwrap();
    let changes: [&dyn Fn(u64); 3] = [&grows, &replaced, &removed];
    for change in changes {
        dir.write("x.bin", b"these", 60);
        let mut is_first = true;
        let e = read_file("x.bin", &dir.0, &[], &mut |n| {
            if std::mem::take(&mut is_first) {
                change(n);
            }
        });
        let e = e.unwrap_err();
        assert_eq!(e.code(), "file_unreadable");
        assert!(
            e.headline(&R8Syntax)
                .contains("it changed while it was read")
        );
    }
}

/// A link keeps its own name and path, beside which its secondary files stand; and a pipe
/// is refused without a wait for its writer.
#[cfg(unix)]
#[test]
fn a_link_keeps_its_name() {
    let dir = Dir::new("link");
    dir.write("blob", b"contents", 60);
    std::os::unix::fs::symlink("blob", dir.0.join("s1.txt")).unwrap();
    dir.write("s1.txt.md5", b"x", 0);
    let (x, _) = dir.read("s1.txt", &[".md5"]).unwrap();
    assert_eq!(&*x.contents().basename, "s1.txt");
    assert_eq!(x.path(), dir.0.join("s1.txt").to_str());
    assert_eq!(x.contents().digest, Digest::of(b"contents"));
    std::os::unix::fs::symlink("none", dir.0.join("broken")).unwrap();
    assert_eq!(dir.read("broken", &[]).unwrap_err().code(), "file_missing");

    let made = std::process::Command::new("mkfifo")
        .arg(dir.0.join("pipe"))
        .status();
    if made.is_ok_and(|s| s.success()) {
        assert_eq!(dir.read("pipe", &[]).unwrap_err().code(), "file_unreadable");
    }
}

/// A build that decompresses nothing refuses a BGZF file, and reads any other gzip.
#[cfg(not(feature = "gzip"))]
#[test]
fn a_build_without_gzip_refuses_bgzf() {
    let dir = Dir::new("no-gzip");
    dir.write(
        "s1.bam",
        b"\x1F\x8B\x08\x04\0\0\0\0\0\xff\x06\0BC\x02\0\x1b\0",
        0,
    );
    assert_eq!(
        dir.read("s1.bam", &[]).unwrap_err().code(),
        "file_unreadable"
    );
    dir.write("a.csv.gz", b"\x1F\x8B\x08\0\0\0", 0);
    assert_eq!(
        dir.read("a.csv.gz", &[]).unwrap().0.format(),
        FileFormat::of_name("gz")
    );
}
