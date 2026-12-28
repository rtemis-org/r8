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
        read_file(path, &self.0, &beside, &mut hashes(), &mut |_| {})
    }
}

impl Drop for Dir {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

/// A store that holds nothing.
fn hashes() -> SessionHashes {
    SessionHashes::default()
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
    assert_eq!(x.format(), Some(FileFormat::Bam));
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
    let (y, _) = read_file(
        whole.to_str().unwrap(),
        Path::new("none"),
        &[],
        &mut hashes(),
        &mut |_| {},
    )
    .unwrap();
    assert_eq!((y.contents(), y.secondary_files().len()), (x.contents(), 0));
}

/// A file of several parts, of which each is counted.
#[test]
fn a_long_file_is_read_in_parts() {
    let dir = Dir::new("long");
    let bytes: Vec<u8> = (0..2 * PART + 5).map(|i| i as u8).collect();
    dir.write("x.bin", &bytes, 0);
    let mut parts = Vec::new();
    let (x, _) = read_file("x.bin", &dir.0, &[], &mut hashes(), &mut |n| parts.push(n)).unwrap();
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
    assert_eq!(x.format(), Some(FileFormat::Bam));
    let codes: Vec<&str> = messages.iter().map(|d| &*d.code).collect();
    assert_eq!(codes, ["secondary_file_older", "format_differs"]);
    // The bytes before the cut of a damaged block still state the format.
    dir.write("s2.bam", &bgzf(b"BAM\x01")[..24], 0);
    assert_eq!(
        dir.read("s2.bam", &[]).unwrap().0.format(),
        Some(FileFormat::Bam)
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
        let e = read_file("x.bin", &dir.0, &[], &mut hashes(), &mut |n| {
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
        Some(FileFormat::Gz)
    );
}

impl Dir {
    /// Makes the directory `name`, and those that hold it.
    fn make(&self, name: &str) {
        std::fs::create_dir_all(self.0.join(name)).unwrap();
    }

    fn list(&self, path: &str) -> Result<(OwnedDirectory, Vec<Diagnostic>), FileState> {
        read_directory(path, &self.0, &mut hashes(), &mut |_| {})
    }

    /// The code and the headline of the refusal of the directory `path`.
    fn refused(&self, path: &str) -> (String, String) {
        let e = self.list(path).unwrap_err();
        (e.code(), e.headline(&R8Syntax))
    }
}

/// Every entry counts, at each depth: an empty directory and a hidden file too.
#[test]
fn a_directory_is_read_with_every_entry() {
    let dir = Dir::new("directory");
    dir.make("run/logs/empty");
    dir.write("run/quant.sf", b"q", 0);
    dir.write("run/logs/.hidden", b"", 0);
    dir.write("run/.DS_Store", b"x", 0);
    let (x, messages) = dir.list("run").unwrap();
    let file = |text: &[u8]| DirectoryEntry::File {
        digest: Digest::of(text),
        size: text.len() as u64,
    };
    let expected = [
        ("logs", DirectoryEntry::Directory),
        ("logs/.hidden", file(b"")),
        ("logs/empty", DirectoryEntry::Directory),
        ("quant.sf", file(b"q")),
    ];
    let found = x.entries().iter().map(|(p, e)| (&**p, *e));
    assert_eq!(found.collect::<Vec<_>>(), expected);
    assert_eq!(
        (x.basename(), x.path()),
        ("run", dir.0.join("run").to_str())
    );
    let said: Vec<_> = messages.iter().map(|d| (&*d.code, &*d.headline)).collect();
    let text =
        "1 file in `run` that the operating system makes, such as `.DS_Store`, was left out.";
    assert_eq!(said, [("entries_left_out", text)]);

    // The files that a system adds are no part of the value, and nor is the path as given.
    dir.write("run/logs/._quant.sf", b"y", 0);
    dir.write("run/.nfs0001", b"y", 0);
    let (y, messages) = dir.list("run/").unwrap();
    assert_eq!((&y, y.path()), (&x, x.path()));
    assert!(messages[0].headline.starts_with("3 files in `run`"));
    assert_eq!(dir.list("run/logs/..").unwrap().0.basename(), "run");
    // A directory of such a name is an entry, since no system adds one.
    dir.make("run/._d");
    assert_ne!(dir.list("run").unwrap().0, x);
}

#[test]
fn a_path_that_is_no_directory_is_refused() {
    let dir = Dir::new("no-directory");
    dir.write("a.txt", b"a", 0);
    let at = |name: &str| dir.0.join(name).display().to_string();
    let code = "directory_missing".to_string();
    let absent = format!("There is no directory `{}`.", at("none"));
    let file = format!("`{}` is a file, not a directory.", at("a.txt"));
    assert_eq!(dir.refused("none"), (code.clone(), absent));
    assert_eq!(dir.refused("a.txt"), (code, file));
    assert_eq!(dir.refused("/").0, "file_unreadable");
}

/// A link is read as what it points to, and one that leads nowhere or back is refused.
#[cfg(unix)]
#[test]
fn a_link_in_a_directory_is_read_as_its_target() {
    use std::os::unix::fs::symlink;
    let dir = Dir::new("links");
    dir.write("blob", b"q", 0);
    for run in ["linked/logs", "plain/logs", "other"] {
        dir.make(run);
    }
    dir.write("plain/a", b"q", 0);
    dir.write("other/x", b"x", 0);
    dir.write("plain/logs/x", b"x", 0);
    std::fs::remove_dir(dir.0.join("linked/logs")).unwrap();
    symlink("../blob", dir.0.join("linked/a")).unwrap();
    symlink("../other", dir.0.join("linked/logs")).unwrap();
    assert_eq!(dir.list("linked").unwrap().0, dir.list("plain").unwrap().0);
    // One directory by two paths is no circle.
    symlink("../other", dir.0.join("plain/again")).unwrap();
    assert!(dir.list("plain").is_ok());

    for (target, why) in [
        ("none", "it is a link to a file that does not exist"),
        (
            "..",
            "it is a symbolic link back to a directory that contains the link, so the read would never end; remove the link",
        ),
        ("broken", ""),
    ] {
        let link = dir.0.join("other/broken");
        symlink(target, &link).unwrap();
        let (code, text) = dir.refused("other");
        assert_eq!(code, "file_unreadable", "{target}");
        assert!(
            text.contains(why) && text.contains("other/broken"),
            "{text}"
        );
        std::fs::remove_file(&link).unwrap();
    }
    let pipe = dir.0.join("other/pipe");
    let made = std::process::Command::new("mkfifo").arg(&pipe).status();
    if made.is_ok_and(|s| s.success()) {
        assert!(dir.refused("other").1.contains("a pipe or a device"));
    }
}

/// Linux alone keeps names that are no UTF-8, and two that are one text in Unicode.
#[cfg(target_os = "linux")]
#[test]
fn a_name_that_no_host_can_keep_is_refused() {
    use std::os::unix::ffi::OsStrExt;
    let dir = Dir::new("names");
    dir.make("run");
    dir.write("run/caf\u{e9}", b"a", 0);
    dir.write("run/cafe\u{301}", b"b", 0);
    assert!(
        dir.refused("run")
            .1
            .contains("two entries whose names print alike")
    );
    std::fs::remove_file(dir.0.join("run/caf\u{e9}")).unwrap();
    assert!(dir.list("run").is_ok());
    File::create(dir.0.join("run").join(std::ffi::OsStr::from_bytes(b"\xff"))).unwrap();
    assert!(dir.refused("run").1.contains("not UTF-8"));
}

#[test]
fn a_directory_that_changes_while_it_is_read_is_refused() {
    let dir = Dir::new("directory-changes");
    dir.make("run/logs");
    dir.write("run/a", b"a", 0);
    dir.write("run/logs/b", b"b", 0);
    let mut parts = 0;
    let read = read_directory("run", &dir.0, &mut hashes(), &mut |_| {
        parts += 1;
        // The list of `run` has been read, and that of `logs` too at its file.
        if parts == 2 {
            std::thread::sleep(Duration::from_millis(20));
            dir.write("run/logs/c", b"c", 0);
        }
    });
    let e = read.unwrap_err();
    assert_eq!(e.code(), "file_unreadable");
    let text = e.headline(&R8Syntax);
    assert!(text.contains(CHANGED) && text.contains("logs"), "{text}");
}

/// A file is read once while its facts hold, by its own path and within a directory.
#[test]
fn a_kept_hash_stands_for_a_read() {
    let dir = Dir::new("kept");
    dir.make("run");
    dir.write("run/x.bin", b"these", 60);
    let at = dir.0.join("run/x.bin");
    let whole = at.to_str().unwrap();
    let mut store = SessionHashes::default();
    let read = |store: &mut SessionHashes| {
        let mut bytes = 0;
        let (x, _) = read_file(whole, &dir.0, &[], store, &mut |n| bytes += n).unwrap();
        let (y, _) = read_directory("run", &dir.0, store, &mut |n| bytes += n).unwrap();
        let DirectoryEntry::File { digest, size } = y.entries()[0].1 else {
            panic!("a file");
        };
        assert_eq!((x.contents().digest, x.contents().size), (digest, size));
        (digest, x.format(), bytes)
    };
    let these = Digest::of(b"these");
    // The file was made a moment ago, so nothing is kept.
    #[cfg(unix)]
    {
        assert_eq!(read(&mut store), (these, None, 10));
        assert!(store.0.is_empty());
    }
    let facts = stated(&at).unwrap().0;
    let kept = KeptContents {
        digest: Digest::of(b"kept"),
        format: Some(FileFormat::Zip),
    };
    store.keep(whole, &facts, &kept);
    assert_eq!(read(&mut store), (kept.digest, kept.format, 0));
    // Other contents of the same size, and a time set back to the first one.
    dir.write("run/x.bin", b"other", 30);
    assert_eq!(read(&mut store).0, Digest::of(b"other"));
    let mut other = facts;
    other.modified.seconds += 1;
    assert_eq!(store.find(whole, &other), None);
    assert_eq!(store.find("none", &facts), None);
}

#[test]
fn a_file_changed_within_two_seconds_is_not_settled() {
    use rtemis_r8::kept_hashes::Inode;
    let step = std::cell::Cell::new(1);
    let at = |seconds| FileTime {
        seconds,
        nanoseconds: step.get(),
    };
    let of = |modified, changed: Option<i64>| FileFacts {
        size: 1,
        modified: at(modified),
        inode: changed.map(|c| Inode {
            number: 1,
            changed: at(c),
        }),
    };
    for (facts, settled) in [
        (of(97, None), true),
        (of(98, None), false),
        (of(97, Some(97)), true),
        // `cp -p` gives a new file the time of the old one.
        (of(10, Some(99)), false),
        // The clock of the drive runs ahead.
        (of(200, Some(200)), false),
    ] {
        assert_eq!(is_settled(&facts, at(100)), settled, "{facts:?}");
    }
    // Whole seconds, on a drive whose clock can run a minute behind.
    step.set(0);
    assert!(is_settled(&of(39, Some(39)), at(100)));
    assert!(!is_settled(&of(40, Some(40)), at(100)));
    let before = UNIX_EPOCH - Duration::from_millis(1500);
    let time = file_time(before);
    assert_eq!((time.seconds, time.nanoseconds), (-2, 500_000_000));
}

/// A document from another machine can name a path that holds another file here, or none.
/// Its read opens nothing, and the check before a use reads the file at the path.
#[test]
fn a_path_of_a_document_is_checked_at_the_first_use() {
    use rtemis_r8::compiled::Snapshot;
    use rtemis_r8::ir::IrDocument;
    use rtemis_r8::name::QualifiedName;
    use rtemis_r8::rules::{DocumentSet, NoLookup};
    use rtemis_r8::value::{Cell, Within};
    let types = r#"{"$ir": 1, "namespace": "t", "types": [
        {"kind": "struct", "name": "In", "version": 1, "fields": [
            {"name": "f", "type": {"kind": "file"}},
            {"name": "d", "type": {"kind": "directory"}}]}]}"#;
    let types = IrDocument::from_json(types, &NoLookup).unwrap();
    let docs = Snapshot::new(std::sync::Arc::new(DocumentSet::from(vec![types])));
    let name = QualifiedName::parse("t::In").unwrap();

    let dir = Dir::new("document");
    dir.make("run");
    dir.write("run/a", b"a", 0);
    dir.write("x.txt", b"these", 0);
    dir.write("x.txt.md5", b"md5", 0);
    let run = dir.list("run").unwrap().0;
    let file = dir.read("x.txt", &[".md5"]).unwrap().0;
    let hash = |x: &Digest| x.to_string();
    let beside = &file.secondary_files()[0].1;
    let text = serde_json::json!({
        "$type": "t::In", "$types": {"t::In": 1},
        "f": {
            "basename": "x.txt", "size": 5, "digest": hash(&file.contents().digest),
            "path": file.path(), "secondary_files": {".md5": {
                "basename": "x.txt.md5", "size": 3, "digest": hash(&beside.digest)
            }}
        },
        "d": {
            "basename": "run", "digest": hash(&run.digest()), "path": run.path(),
            "entries": {"a": {"kind": "file", "size": 1, "digest": hash(&Digest::of(b"a"))}}
        }
    });
    let read = || {
        let within = Within::session(&docs);
        let x = Cell::from_document(&text.to_string(), &name, true, &within);
        match x.unwrap() {
            Cell::Value(x) => match x.cells() {
                [Cell::File(f), Cell::Directory(d)] => (f.clone(), d.clone()),
                other => panic!("{other:?}"),
            },
            other => panic!("{other:?}"),
        }
    };
    let check = || {
        let (f, d) = read();
        let code = |x: Result<(), FileState>| x.err().map(|e| (e.code(), e.headline(&R8Syntax)));
        let of_file = code(check_file(&f, &mut hashes(), &mut |_| {}));
        (
            of_file,
            code(check_directory(&d, &mut hashes(), &mut |_| {})),
        )
    };
    assert_eq!(check(), (None, None));
    let changed = |at: &str| {
        let at = dir.0.join(at).display().to_string();
        let text = format!("The contents of `{at}` are not those that were read before.");
        Some(("file_changed".to_string(), text))
    };
    dir.write("x.txt.md5", b"md6", 0);
    dir.write("run/b", b"", 0);
    assert_eq!(check(), (changed("x.txt.md5"), changed("run")));
    dir.write("x.txt", b"other", 0);
    assert_eq!(check().0, changed("x.txt"));
    // The document reads where its paths hold nothing at all.
    std::fs::remove_file(dir.0.join("x.txt")).unwrap();
    std::fs::remove_dir_all(dir.0.join("run")).unwrap();
    let (f, d) = check();
    assert_eq!(f.unwrap().0, "file_missing");
    assert_eq!(d.unwrap().0, "directory_missing");

    let own = file.contents().clone();
    let without = OwnedFile::new(own, None, None, Vec::new()).unwrap();
    let e = check_file(&without, &mut hashes(), &mut |_| {}).unwrap_err();
    assert!(e.headline(&R8Syntax).contains("a document without paths"));
}

/// The steps of a write, and the number of bytes that each kind of them states.
#[derive(Default)]
struct Told {
    checked: u64,
    unshared: Option<u64>,
    copied: u64,
}

impl Told {
    fn add(&mut self, step: CopyStep) {
        match step {
            CopyStep::Checked(n) => self.checked += n,
            CopyStep::Unshared(n, message) => {
                assert!(message.is_none() && self.unshared.is_none());
                self.unshared = Some(n);
            }
            CopyStep::Copied(n) => self.copied += n,
        }
    }
}

fn names(at: &Path) -> Vec<String> {
    let entries = std::fs::read_dir(at).unwrap();
    let mut out: Vec<String> = entries
        .map(|e| e.unwrap().file_name().into_string().unwrap())
        .collect();
    out.sort();
    out
}

#[test]
fn a_file_is_written_with_the_files_beside_it() {
    let dir = Dir::new("write");
    dir.write("a.fa", b">a\nGATTACA\n", 60);
    dir.write("a.fa.fai", b"a\t7", 50);
    dir.write("a.dict", b"@SQ", 40);
    let mut kept = hashes();
    let endings = [".fai".into(), "^.dict".into()];
    let (x, _) = read_file("a.fa", &dir.0, &endings, &mut kept, &mut |_| {}).unwrap();
    // A result of a run is read-only, and its copy is not.
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let only_read = std::fs::Permissions::from_mode(0o444);
        std::fs::set_permissions(dir.0.join("a.fa"), only_read).unwrap();
    }
    let target = dir.0.join("b.fa");
    let mut told = Told::default();
    let start = SystemTime::now() - Duration::from_secs(5);
    write_file(&x, &target, "b.fa", false, &mut kept, &mut |s| told.add(s)).unwrap();
    println!("the drive shares the contents: {}", told.unshared.is_none());
    assert_eq!(told.copied, told.unshared.unwrap_or(0));
    let of = std::fs::metadata(&target).unwrap();
    assert!(of.modified().unwrap() > start && !of.permissions().readonly());
    assert_eq!(
        names(&dir.0),
        ["a.dict", "a.fa", "a.fa.fai", "b.dict", "b.fa", "b.fa.fai"]
    );
    // The hash of a new file is kept, unless the drive states whole seconds alone.
    let is_fine = file_facts(&target).unwrap().modified.nanoseconds != 0;
    let mut bytes = 0;
    let (y, _) = read_file("b.fa", &dir.0, &endings, &mut kept, &mut |n| bytes += n).unwrap();
    assert!(
        x == y && (bytes == 0 || (!is_fine && cfg!(unix)) || !cfg!(unix)),
        "{bytes}"
    );

    let mut again = |target: &str, overwrite: bool| {
        let at = dir.0.join(target);
        match write_file(&x, &at, target, overwrite, &mut kept, &mut |_| {}) {
            Ok(()) => String::new(),
            Err(CopyRefusal::Target(why)) => why.headline(&R8Syntax),
            Err(CopyRefusal::Source(why)) => why.headline(&R8Syntax),
        }
    };
    assert!(again("b.fa", false).starts_with("`b.fa`, `b.fa.fai`, and `b.dict` exist"));
    assert_eq!(again("b.fa", true), "");
    // A target that the write reads, by its own name, by a link, and as a secondary file.
    let reads =
        "is not written: it is a file that the call copies; write the copy under another name.";
    assert_eq!(again("a.fa", true), format!("`a.fa` {reads}"));
    assert_eq!(again("a.txt", true), format!("`a.dict` {reads}"));
    #[cfg(unix)]
    {
        std::os::unix::fs::symlink("a.fa", dir.0.join("link.fa")).unwrap();
        assert_eq!(again("link.fa", true), format!("`link.fa` {reads}"));
    }
    let twice = again("c.dict", false);
    assert!(
        twice.contains("the copies of `a.fa` and `a.dict` would both"),
        "{twice}"
    );
    // Contents that are not those of the value leave the target as it was.
    std::fs::remove_file(dir.0.join("a.fa.fai")).unwrap();
    dir.write("a.fa.fai", b"a\t8", 5);
    assert!(again("b.fa", true).contains("are not those that were read before"));
    assert_eq!(std::fs::read(dir.0.join("b.fa.fai")).unwrap(), b"a\t7");
    assert!(names(&dir.0).iter().all(|n| !n.ends_with(".tmp")));
}

#[test]
fn a_name_of_another_format_is_refused() {
    let dir = Dir::new("write-format");
    dir.write("a.parquet", b"PAR1", 60);
    dir.write("a.csv", b"a,b", 60);
    let write = |from: &str, to: &str| {
        let (x, _) = dir.read(from, &[]).unwrap();
        let at = dir.0.join(to);
        match write_file(&x, &at, to, false, &mut hashes(), &mut |_| {}) {
            Err(CopyRefusal::Target(why)) => why.headline(&R8Syntax),
            made => format!("{made:?}"),
        }
    };
    assert_eq!(
        write("a.parquet", "b.csv"),
        "`b.csv` is not written: its name ends in the format `csv`, and its contents are in the format `parquet`."
    );
    for (from, to) in [
        ("a.parquet", "b.old"),
        ("a.csv", "b.txt"),
        ("a.csv", "b.bam"),
    ] {
        assert_eq!(write(from, to), "Ok(())", "{to}");
    }
}

#[test]
fn a_directory_is_written_whole_under_a_new_name() {
    let dir = Dir::new("write-directory");
    std::fs::create_dir_all(dir.0.join("run/logs/empty")).unwrap();
    dir.write("run/a.txt", b"a", 60);
    dir.write("run/logs/b.txt", b"", 60);
    dir.write("run/.DS_Store", b"x", 60);
    // A link is an entry with the contents of the file that it names, also in the copy.
    #[cfg(unix)]
    std::os::unix::fs::symlink("a.txt", dir.0.join("run/link.txt")).unwrap();
    let mut kept = hashes();
    let (x, _) = read_directory("run", &dir.0, &mut kept, &mut |_| {}).unwrap();
    let mut write = |target: &str| {
        let at = dir.0.join(target);
        match write_directory(&x, &at, target, &mut kept, &mut |_| {}) {
            Err(CopyRefusal::Target(why)) => why.headline(&R8Syntax),
            made => format!("{made:?}"),
        }
    };
    assert_eq!(write("out/"), "Ok(())");
    let (y, messages) = read_directory("out", &dir.0, &mut hashes(), &mut |_| {}).unwrap();
    assert_eq!((&x, messages.len()), (&y, 0));
    #[cfg(unix)]
    {
        let link = std::fs::symlink_metadata(dir.0.join("out/link.txt")).unwrap();
        assert!(link.is_file());
        assert_eq!(std::fs::read(dir.0.join("out/link.txt")).unwrap(), b"a");
        // A link that names no file ends the write of a value from before it.
        std::os::unix::fs::symlink("none", dir.0.join("run/lost")).unwrap();
        let at = dir.0.join("late");
        let late = write_directory(&x, &at, "late", &mut hashes(), &mut |_| {}).unwrap_err();
        let CopyRefusal::Source(why) = late else {
            panic!("{late:?}")
        };
        assert!(why.headline(&R8Syntax).contains("run/lost"), "{why:?}");
        std::fs::remove_file(dir.0.join("run/lost")).unwrap();
    }
    for (target, why) in [
        ("out", "`out` exists, and"),
        ("run/a.txt", "`run/a.txt` exists, and"),
        ("run", "it is the directory that the call copies"),
        (
            "run/logs/copy",
            "it is inside the directory that the call copies",
        ),
        ("none/copy", "`none/copy` is not written: "),
    ] {
        let said = write(target);
        assert!(said.contains(why), "{said}");
    }
    assert_eq!(names(&dir.0), ["out", "run"]);
}

/// Ctrl-C ends a write by an unwind, which leaves nothing at the target.
#[test]
fn a_write_that_is_stopped_leaves_no_file() {
    let dir = Dir::new("write-stopped");
    dir.write("a.txt", b"a", 60);
    std::fs::create_dir(dir.0.join("run")).unwrap();
    dir.write("run/b.txt", b"b", 60);
    let (x, _) = dir.read("a.txt", &[]).unwrap();
    let (y, _) = read_directory("run", &dir.0, &mut hashes(), &mut |_| {}).unwrap();
    let stopped = std::panic::catch_unwind(|| {
        let stop = &mut |_| std::panic::resume_unwind(Box::new(()));
        let _ = write_file(
            &x,
            &dir.0.join("c.txt"),
            "c.txt",
            false,
            &mut hashes(),
            stop,
        );
    });
    assert!(stopped.is_err());
    progress::set_hook(Some(|| std::panic::resume_unwind(Box::new(()))));
    let stopped = std::panic::catch_unwind(|| {
        let _ = write_directory(&y, &dir.0.join("out"), "out", &mut hashes(), &mut |_| {});
    });
    progress::set_hook(None);
    assert!(stopped.is_err());
    assert_eq!(names(&dir.0), ["a.txt", "run"]);
}
