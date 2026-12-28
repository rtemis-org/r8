use std::process::Command;

use rtemis_r8::kept_hashes::FileTime;

use super::*;
use crate::{read_file, settles_in};

/// A folder of the test `name`, removed at its end.
struct Dir(PathBuf);

impl Dir {
    fn new(name: &str) -> Dir {
        let at = std::env::temp_dir().join(format!("r8-hashes-{name}-{}", std::process::id()));
        let _ = fs::remove_dir_all(&at);
        fs::create_dir_all(&at).unwrap();
        Dir(at)
    }

    /// The file of the store, in a folder that does not exist yet.
    fn kept(&self) -> PathBuf {
        self.0.join("data").join("hashes").join("kept")
    }

    fn store(&self) -> UserHashes {
        UserHashes::new(self.kept())
    }

    fn entries_in_file(&self) -> usize {
        let bytes = fs::read(self.kept()).unwrap();
        assert_eq!(bytes.len() % ENTRY_BYTES, 0);
        bytes.len() / ENTRY_BYTES
    }
}

impl Drop for Dir {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn facts(size: u64) -> FileFacts {
    FileFacts {
        size,
        modified: FileTime {
            seconds: 1_800_000_000,
            nanoseconds: 1,
        },
        inode: None,
    }
}

fn contents(of: &str) -> KeptContents {
    KeptContents {
        digest: Digest::of(of.as_bytes()),
        format: Some(FileFormat::Bam),
    }
}

fn kept_on(day: u32) -> KeptHash {
    KeptHash {
        contents: [7; 32],
        format: 0,
        formats: FORMATS,
        day,
    }
}

#[test]
fn a_hash_is_kept_for_the_next_process() {
    let dir = Dir::new("next");
    let mut store = dir.store();
    assert_eq!(store.find("/data/a", &facts(1)), None);
    assert!(!dir.kept().exists(), "a search writes nothing");
    let none = KeptContents {
        format: None,
        ..contents("b")
    };
    store.keep("/data/a", &facts(1), &contents("a"));
    store.keep("/data/b", &facts(1), &none);
    for mut store in [store, dir.store()] {
        assert_eq!(store.find("/data/a", &facts(1)), Some(contents("a")));
        assert_eq!(store.find("/data/b", &facts(1)), Some(none));
        assert_eq!(store.find("/data/a", &facts(2)), None);
        assert_eq!(store.find("/data/c", &facts(1)), None);
    }
    assert_eq!(dir.entries_in_file(), 2, "a use on the same day adds none");
    let bytes = fs::read(dir.kept()).unwrap();
    assert!(!bytes.windows(5).any(|w| w == b"/data"), "no path");
}

/// Each format comes back, and an entry of another list of formats is none.
#[test]
fn a_format_comes_back_by_its_code() {
    let dir = Dir::new("formats");
    let mut store = dir.store();
    for format in FileFormat::ALL {
        let format = Some(format);
        let of = KeptContents {
            format,
            ..contents("a")
        };
        store.keep("a", &facts(1), &of);
        assert_eq!(dir.store().find("a", &facts(1)), Some(of));
    }
    let of = kept_on(today());
    let later = KeptHash {
        formats: FORMATS + 1,
        ..of
    };
    let unknown = KeptHash { format: 255, ..of };
    for kept in [later, unknown] {
        append(&dir.kept(), &entry("a", &facts(1), &kept)).unwrap();
        assert_eq!(dir.store().find("a", &facts(1)), None);
    }
}

#[test]
fn a_use_on_a_later_day_keeps_the_entry_longer() {
    let dir = Dir::new("day");
    let mut store = dir.store();
    for (path, day) in [("a", today() - 31), ("b", today() - 30), ("c", today() + 9)] {
        store.add(path, &facts(1), &kept_on(day));
    }
    for _ in 0..2 {
        // A clock that was set back leaves the later day of `c`.
        for path in ["a", "b", "c"] {
            assert!(store.find(path, &facts(1)).is_some());
        }
    }
    assert_eq!(dir.entries_in_file(), 4, "`a` alone is noted again, once");
    let entries = KeptEntries::read(&fs::read(dir.kept()).unwrap());
    assert_eq!(entries.find("a", &facts(1)), Some(&kept_on(today())));
}

/// A damaged entry costs a read of its file, and a part of one at the end no other entry.
#[test]
fn a_damaged_file_loses_the_damaged_entries_alone() {
    let dir = Dir::new("damaged");
    let mut store = dir.store();
    for path in ["a", "b", "c"] {
        store.keep(path, &facts(1), &contents(path));
    }
    let mut bytes = fs::read(dir.kept()).unwrap();
    bytes[ENTRY_BYTES + 80] ^= 1;
    bytes.truncate(2 * ENTRY_BYTES + 5);
    fs::write(dir.kept(), &bytes).unwrap();
    let mut store = dir.store();
    store.keep("d", &facts(1), &contents("d"));
    let mut store = dir.store();
    let found = ["a", "b", "c", "d"].map(|p| store.find(p, &facts(1)).is_some());
    assert_eq!(found, [true, false, false, true]);
}

#[test]
fn a_store_that_cannot_be_written_goes_on_in_memory() {
    let dir = Dir::new("unwritten");
    // A file stands where the folder would.
    fs::write(dir.0.join("data"), "").unwrap();
    let in_memory = UserHashes {
        file: None,
        entries: None,
    };
    for mut store in [dir.store(), in_memory] {
        store.keep("a", &facts(1), &contents("a"));
        assert_eq!(store.find("a", &facts(1)), Some(contents("a")));
        assert_eq!(store.file, None);
    }
    // A folder in the place of the file.
    let other = Dir::new("folder");
    fs::create_dir_all(other.kept()).unwrap();
    let mut store = other.store();
    store.keep("a", &facts(1), &contents("a"));
    assert_eq!(store.find("a", &facts(1)), Some(contents("a")));
}

/// The first use writes a file anew whose entries are mostly replaced ones, and an entry that
/// a store of before adds afterwards stands in the new file.
#[test]
fn a_file_of_replaced_entries_is_written_anew() {
    let dir = Dir::new("renewed");
    let mut before = dir.store();
    before.keep("first", &facts(1), &contents("first"));
    let entry = entry("a", &facts(1), &kept_on(today()));
    let mut bytes = fs::read(dir.kept()).unwrap();
    bytes.extend(entry.repeat(1_100));
    fs::write(dir.kept(), bytes).unwrap();
    let mut store = dir.store();
    assert!(store.find("a", &facts(1)).is_some());
    assert_eq!(dir.entries_in_file(), 2);
    before.keep("b", &facts(1), &contents("b"));
    assert_eq!(dir.entries_in_file(), 3);
    let mut store = dir.store();
    for path in ["first", "a", "b"] {
        assert!(store.find(path, &facts(1)).is_some(), "{path}");
    }
    let folder = fs::read_dir(dir.kept().parent().unwrap()).unwrap();
    assert_eq!(folder.count(), 1, "no file is left beside it");
}

#[cfg(unix)]
#[test]
fn the_user_alone_reads_the_store() {
    use std::os::unix::fs::PermissionsExt;
    let dir = Dir::new("private");
    dir.store().keep("a", &facts(1), &contents("a"));
    let mode = |p: &Path| fs::metadata(p).unwrap().permissions().mode() & 0o777;
    let file = dir.kept();
    assert_eq!((mode(file.parent().unwrap()), mode(&file)), (0o700, 0o600));
    renew(&file, &[]).unwrap();
    assert_eq!(mode(&file), 0o600);
}

/// A file is read once by two processes, which its facts of the drive tell.
#[test]
fn a_file_of_the_drive_is_read_once() {
    let dir = Dir::new("read");
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/Cargo.toml");
    let read = || {
        let mut bytes = 0;
        let mut store = dir.store();
        let read = read_file(path, Path::new(""), &[], &mut store, &mut |n| bytes += n);
        (read.unwrap().0, bytes)
    };
    std::thread::sleep(settles_in(Path::new(path)).unwrap());
    let ((x, first), (y, second)) = (read(), read());
    assert!(first > 0);
    assert_eq!((x, second), (y, 0));
}

/// The names by which [`two_processes_write_at_once`] starts itself again.
const FILE: &str = "R8_TEST_HASHES_FILE";
const WRITER: &str = "R8_TEST_HASHES_WRITER";
const EACH: u64 = 500;

/// Two processes that make the file at once and add entries to it lose none.
#[test]
fn two_processes_write_at_once() {
    if let (Some(file), Ok(writer)) = (std::env::var_os(FILE), std::env::var(WRITER)) {
        let mut store = UserHashes::new(file);
        for i in 0..EACH {
            store.keep(&format!("{writer}{i}"), &facts(i), &contents(&writer));
        }
        assert!(store.file.is_some(), "each write succeeded");
        return;
    }
    let dir = Dir::new("processes");
    let start = |writer: &str| {
        let mut again = Command::new(std::env::current_exe().unwrap());
        again.args(["--exact", "user_hashes::tests::two_processes_write_at_once"]);
        again.env(FILE, dir.kept()).env(WRITER, writer);
        again.stdout(std::process::Stdio::null()).spawn().unwrap()
    };
    for mut process in ["a", "b"].map(start) {
        assert!(process.wait().unwrap().success());
    }
    assert_eq!(dir.entries_in_file(), 2 * EACH as usize);
    let mut store = dir.store();
    for writer in ["a", "b"] {
        for i in 0..EACH {
            let found = store.find(&format!("{writer}{i}"), &facts(i));
            assert_eq!(found, Some(contents(writer)), "{writer}{i}");
        }
    }
}
