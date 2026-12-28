//! The values of a file and of a directory, from one read of their contents.

use std::collections::HashMap;
use std::fs::{File, Metadata};
use std::io::{ErrorKind, Read};
use std::path::{Path, PathBuf};
use std::time::{Duration, SystemTime, UNIX_EPOCH};

use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::progress::Progress;
use rtemis_r8::file_format::{FileFormat, HEAD, format_of, is_bgzf};
use rtemis_r8::identity::{Digest, Digester};
use rtemis_r8::kept_hashes::{FileFacts, FileTime};
use rtemis_r8::message::pluralize;
use rtemis_r8::progress;
use rtemis_r8::value::{
    DirectoryEntry, DirectoryFault, FileContents, OwnedDirectory, OwnedFile, secondary_name,
};

use crate::load::unread_text;
use crate::records::FileState;

mod copy;

pub use copy::{CopyRefusal, CopyStep, write_directory, write_file};

/// The bytes that are read at a time.
const PART: usize = 1 << 20;

/// The seconds after a change of a file in which its hash is not kept: a second change so
/// soon can leave the times of the file as they are, on a drive that states them in steps
/// of up to two seconds.
const FRESH: i64 = 2;

/// The same for a file whose times are whole seconds, as on a drive of such steps. A drive
/// of another computer has a clock of its own, and this allows it to run a minute behind.
const FRESH_IN_STEPS: i64 = 60;

/// What a store keeps of the contents of a file, beside its size, which its facts state.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct KeptContents {
    /// The SHA-256 of the contents.
    pub digest: Digest,
    /// The format that the first bytes state.
    pub format: Option<FileFormat>,
}

/// A store of the hashes of files, by which a file whose facts are as they were is read no
/// second time.
pub trait KeptHashes: std::fmt::Debug {
    /// What is kept for the file at the absolute path `path`, where its facts are `facts`. A
    /// store may note the use of what it finds.
    fn find(&mut self, path: &str, facts: &FileFacts) -> Option<KeptContents>;

    /// Keeps `contents` for the file at `path`, in place of what is held for it.
    /// [`read_file()`] and [`read_directory()`] give no file whose last change is so recent
    /// that a second one could leave its facts as they are.
    fn keep(&mut self, path: &str, facts: &FileFacts, contents: &KeptContents);
}

/// The hashes of the files that a process has read, in memory.
#[derive(Debug, Clone, Default)]
pub struct SessionHashes(HashMap<Box<str>, (FileFacts, KeptContents)>);

impl KeptHashes for SessionHashes {
    fn find(&mut self, path: &str, facts: &FileFacts) -> Option<KeptContents> {
        let (of, kept) = self.0.get(path)?;
        (of == facts).then_some(*kept)
    }

    fn keep(&mut self, path: &str, facts: &FileFacts, contents: &KeptContents) {
        self.0.insert(path.into(), (*facts, *contents));
    }
}

/// What the drive states of a file or a directory: the facts of a kept hash, and the number
/// of the drive, which tells apart two files only while one read lasts.
type Facts = (FileFacts, u64);

fn facts_of(x: &Metadata) -> std::io::Result<Facts> {
    let modified = file_time(x.modified()?);
    #[cfg(unix)]
    let (inode, drive) = {
        use rtemis_r8::kept_hashes::Inode;
        use std::os::unix::fs::MetadataExt;
        let inode = Inode {
            number: x.ino(),
            changed: FileTime {
                seconds: x.ctime(),
                nanoseconds: x.ctime_nsec() as u32,
            },
        };
        (Some(inode), x.dev())
    };
    #[cfg(not(unix))]
    let (inode, drive) = (None, 0);
    let facts = FileFacts {
        size: x.len(),
        modified,
        inode,
    };
    Ok((facts, drive))
}

/// `path -> facts`: what the drive states of the file at `path`, by which its hash is kept. A
/// symbolic link gives the facts of the file that it names.
pub fn file_facts(path: &Path) -> std::io::Result<FileFacts> {
    Ok(facts_of(&std::fs::metadata(path)?)?.0)
}

/// `path -> time`: how long the file at `path` must stay as it is until a read of it keeps its
/// hash; zero where it has been long enough. One that is read sooner is read again at its
/// next use.
pub fn settles_in(path: &Path) -> std::io::Result<Duration> {
    let facts = file_facts(path)?;
    let now = file_time(SystemTime::now());
    if is_settled(&facts, now) {
        return Ok(Duration::ZERO);
    }
    let (last, fresh) = freshness(&facts);
    // The first whole second at which `is_settled()` holds.
    let at = Duration::from_secs((last + fresh + 1 - now.seconds).max(0) as u64);
    Ok(at.saturating_sub(Duration::from_nanos(now.nanoseconds.into())))
}

/// `time` in seconds from 1970, rounded down, and the nanoseconds after them.
fn file_time(time: SystemTime) -> FileTime {
    let of = |d: Duration| (d.as_secs() as i64, d.subsec_nanos());
    let (seconds, nanoseconds) = match time.duration_since(UNIX_EPOCH) {
        Ok(after) => of(after),
        Err(before) => match of(before.duration()) {
            (s, 0) => (-s, 0),
            (s, n) => (-s - 1, 1_000_000_000 - n),
        },
    };
    FileTime {
        seconds,
        nanoseconds,
    }
}

/// Whether a file of the facts `facts` has had no change for long enough before `now`, a
/// time of this machine's clock, that a later change gives it other times. A file that has
/// not is read again at its next use.
///
/// The times are those of the drive's clock. Where it runs ahead of the machine's, a file
/// counts as fresh for longer, and is read again more often. Where it runs behind, a
/// fresh file counts as older. That hides a second change only where
/// both fall within one step of the drive's times and leave the size as it was: a drive of
/// fine steps has none that long, and one of whole seconds takes [`FRESH_IN_STEPS`]. A
/// drive of whole seconds whose clock is further behind is not told apart.
fn is_settled(facts: &FileFacts, now: FileTime) -> bool {
    let (last, fresh) = freshness(facts);
    last.saturating_add(fresh) < now.seconds
}

/// The second of the last change of a file, and the seconds after it in which its hash is
/// not kept.
fn freshness(facts: &FileFacts) -> (i64, i64) {
    let changed = facts.inode.map_or(facts.modified, |i| i.changed);
    let times = [facts.modified, changed];
    let fresh = match times.iter().all(|t| t.nanoseconds == 0) {
        true => FRESH_IN_STEPS,
        false => FRESH,
    };
    (facts.modified.seconds.max(changed.seconds), fresh)
}

/// `(path, folder, endings, hashes, report) -> (file, messages)`: the value of the file
/// `path`, whose contents are read whole, and of the secondary files beside it.
///
/// A relative `path` counts from `folder`. The path of the value is absolute, and a link
/// on it is not followed, since a secondary file stands beside the link; its name is that
/// of `path`. `secondary_files` holds the endings of the files beside it, such as `.bai`,
/// as [`rtemis_r8::ir::build::file()`] gives them, and each of them must exist.
/// `hashes` holds what is kept of files read before: a file whose facts are as they were is
/// not read again. `report` takes the number of bytes read of each part; a host ends the
/// read by the hook of [`rtemis_r8::progress`].
///
/// The messages: a name that ends in a format which the contents are not in
/// (`format_differs`), and a secondary file last changed before its file
/// (`secondary_file_older`).
///
/// The refusals: a path that is no file (`file_missing`), with the whole path; and a file
/// that does not read, a pipe or a device, a path that is not UTF-8, and a file that
/// changes while it is read (`file_unreadable`).
/// A build without the feature `gzip` also refuses a file in BGZF, such as a BAM file.
pub fn read_file(
    path: &str,
    folder: &Path,
    secondary_files: &[Box<str>],
    hashes: &mut dyn KeptHashes,
    report: &mut dyn FnMut(u64),
) -> Result<(OwnedFile, Vec<Diagnostic>), FileState> {
    let absolute = absolute(path, folder)?;
    let whole = text_of(&absolute)?;
    // A path that ends in `..` has no name, and is a directory.
    let Some(basename) = absolute.file_name().and_then(|n| n.to_str()) else {
        let (file, directory) = (whole.to_string(), absolute.is_dir());
        return Err(FileState::Missing { file, directory });
    };
    let (own, facts) = contents(&absolute, whole, hashes, report)?;
    let mut messages = Vec::new();
    let mut beside = Vec::with_capacity(secondary_files.len());
    for ending in secondary_files {
        let name = secondary_name(basename, ending);
        let at = absolute.with_file_name(&name);
        let label = at.to_string_lossy();
        let read = contents(&at, &label, hashes, report).map_err(|e| match e {
            FileState::Missing {
                file,
                directory: false,
            } => FileState::SecondaryMissing {
                file,
                of: basename.to_string(),
                ending: ending.to_string(),
            },
            e => e,
        });
        let (its, of) = read?;
        let time = |x: &FileFacts| (x.modified.seconds, x.modified.nanoseconds);
        if time(&of) < time(&facts) {
            let text = format!(
                "`{name}` was last changed before `{basename}`, so it may not match it; if `{basename}` was changed since, make `{name}` again."
            );
            messages.push(Progress::SecondaryFileOlder.record(text, None));
        }
        beside.push((ending.clone(), named(&name, &its, &of)));
    }
    let contents = named(basename, &own, &facts);
    let file = OwnedFile::new(contents, Some(whole.into()), own.format, beside)
        .expect("the endings that `build::file()` admits");
    messages.extend(file.format_differs());
    Ok((file, messages))
}

/// `(path, folder, endings) -> size`: the number of bytes that [`read_file()`] reads of the
/// file `path` and of the files beside it; `None` where one of them has no size, which the
/// read then refuses.
pub fn read_size(path: &str, folder: &Path, secondary_files: &[Box<str>]) -> Option<u64> {
    let path = folder.join(path);
    let name = path.file_name()?.to_str()?;
    let beside = secondary_files.iter();
    let beside = beside.map(|ending| path.with_file_name(secondary_name(name, ending)));
    let paths = std::iter::once(path.clone()).chain(beside);
    paths.map(|p| Some(p.metadata().ok()?.len())).sum()
}

/// `(file, hashes, report) -> ()`: whether the drive holds the contents that the value
/// states, at its path and beside it. A use of a file, such as the start of a program,
/// calls it first, since the path of a value from a document or from a `.r8d` file can name
/// another file on this machine.
///
/// The refusals: `file_changed`, other contents; `file_unreadable`, a value without a path;
/// and those of [`read_file()`].
pub fn check_file(
    x: &OwnedFile,
    hashes: &mut dyn KeptHashes,
    report: &mut dyn FnMut(u64),
) -> Result<(), FileState> {
    let path = x.path().ok_or_else(|| no_path(&x.contents().basename))?;
    let beside = x.secondary_files();
    let endings: Vec<Box<str>> = beside.iter().map(|(e, _)| e.clone()).collect();
    let (found, _) = read_file(path, Path::new(""), &endings, hashes, report)?;
    if found.contents().digest != x.contents().digest {
        return Err(FileState::Changed { path: path.into() });
    }
    let mut pairs = found.secondary_files().iter().zip(beside);
    match pairs.find(|(a, b)| a.1.digest != b.1.digest) {
        Some(((_, its), _)) => {
            let at = Path::new(path).with_file_name(&*its.basename);
            let path = at.to_string_lossy().into_owned();
            Err(FileState::Changed { path })
        }
        None => Ok(()),
    }
}

/// `(directory, hashes, report) -> ()`: [`check_file()`] for a directory, whose entries and
/// their contents must be those that the value states.
pub fn check_directory(
    x: &OwnedDirectory,
    hashes: &mut dyn KeptHashes,
    report: &mut dyn FnMut(u64),
) -> Result<(), FileState> {
    let path = x.path().ok_or_else(|| no_path(x.basename()))?;
    match read_directory(path, Path::new(""), hashes, report)?.0 == *x {
        true => Ok(()),
        false => Err(FileState::Changed { path: path.into() }),
    }
}

/// `name -> refusal`: that of a use of the file or the directory `basename` on the drive,
/// whose value holds no path (`file_unreadable`).
pub fn no_path(basename: &str) -> FileState {
    unreadable(
        basename,
        "its value came from a document without paths, such as JSON; give the file again by its path",
    )
}

/// The absolute path of `path`, a relative one from `folder`. A link on it stays.
fn absolute(path: &str, folder: &Path) -> Result<PathBuf, FileState> {
    std::path::absolute(folder.join(path)).map_err(|e| unread(path, &e))
}

/// `path` as text, or the refusal of one that is not UTF-8.
fn text_of(path: &Path) -> Result<&str, FileState> {
    let why = "its path is not UTF-8 text";
    (path.to_str()).ok_or_else(|| unreadable(&path.to_string_lossy(), why))
}

fn named(basename: &str, x: &KeptContents, facts: &FileFacts) -> FileContents {
    FileContents {
        basename: basename.into(),
        digest: x.digest,
        size: facts.size,
    }
}

/// `(path, folder, hashes, report) -> (directory, messages)`: the value of the directory
/// `path`, with every file and directory in it at any depth, the contents of each file read
/// whole. The arguments are those of [`read_file()`].
///
/// A link is read as what it points to. The files that a system adds by itself are left
/// out: `.DS_Store`, `Thumbs.db`, `desktop.ini`, and each name that begins with `._` or
/// `.nfs`. The message `entries_left_out` states their number.
///
/// The refusals: a path that is no directory (`directory_missing`); and, each
/// `file_unreadable`, a link that points to no file or to a directory that holds it, a pipe
/// or a device, a name that is not UTF-8, two names that are one text in Unicode, a
/// directory whose entries change during the read, and every refusal of [`read_file()`].
pub fn read_directory(
    path: &str,
    folder: &Path,
    hashes: &mut dyn KeptHashes,
    report: &mut dyn FnMut(u64),
) -> Result<(OwnedDirectory, Vec<Diagnostic>), FileState> {
    // The parts of the path, without a `/` at its end.
    let mut root: PathBuf = absolute(path, folder)?.components().collect();
    let label = text_of(&root)?.to_string();
    match std::fs::metadata(&root) {
        Ok(x) if x.is_dir() => {}
        Err(e) if !matches!(e.kind(), ErrorKind::NotFound | ErrorKind::NotADirectory) => {
            return Err(unread(&label, &e));
        }
        x => {
            return Err(FileState::NoDirectory {
                path: label,
                is_file: x.is_ok(),
            });
        }
    }
    if root.file_name().is_none() {
        // A path that ends in `..` names its directory by another path alone.
        root = std::fs::canonicalize(&root).map_err(|e| unread(&label, &e))?;
    }
    let whole = text_of(&root)?;
    let Some(basename) = root.file_name().and_then(|n| n.to_str()) else {
        return Err(unreadable(
            whole,
            "it is a whole drive, not a directory on it",
        ));
    };
    let mut walk = Walk {
        entries: Vec::new(),
        listed: Vec::new(),
        left_out: 0,
        within: Vec::new(),
        hashes,
        report,
    };
    walk.directory(&root, "")?;
    // A file added or removed since the list was read changes the time of its directory.
    for (at, facts) in &walk.listed {
        if stated(at).ok().as_ref() != Some(facts) {
            return Err(unreadable(&at.to_string_lossy(), CHANGED));
        }
    }
    let mut messages = Vec::new();
    if walk.left_out > 0 {
        let files = pluralize(walk.left_out, "file", "files");
        let were = if walk.left_out == 1 { "was" } else { "were" };
        let text = format!(
            "{files} in `{basename}` that the operating system makes, such as `.DS_Store`, {were} left out."
        );
        messages.push(Progress::EntriesLeftOut.record(text, None));
    }
    let made = OwnedDirectory::new(basename.into(), Some(whole.into()), walk.entries);
    match made {
        Ok(x) => Ok((x, messages)),
        Err(DirectoryFault::Repeated(a, _)) => {
            let why = format!("it holds two entries whose names print alike, `{a}`; rename one");
            Err(unreadable(whole, &why))
        }
        Err(DirectoryFault::Path(p) | DirectoryFault::Parent(p)) => {
            unreachable!("the walk gives `{p}` below its directory")
        }
    }
}

const CHANGED: &str = "it changed while it was read";

/// Whether `name` is that of a file that a system adds to a directory by itself.
fn is_of_system(name: &str) -> bool {
    matches!(name, ".DS_Store" | "Thumbs.db" | "desktop.ini")
        || name.starts_with("._")
        || name.starts_with(".nfs")
}

/// The walk of a directory.
struct Walk<'w> {
    entries: Vec<(Box<str>, DirectoryEntry)>,
    /// Each directory with its facts before its list was read.
    listed: Vec<(PathBuf, Facts)>,
    left_out: u64,
    /// The directories that hold the one that is read, each without a link on its path.
    within: Vec<PathBuf>,
    hashes: &'w mut dyn KeptHashes,
    report: &'w mut dyn FnMut(u64),
}

impl Walk<'_> {
    /// Adds the entries of the directory `at`, whose path from the root is `inner`, empty
    /// or with `/` at its end.
    fn directory(&mut self, at: &Path, inner: &str) -> Result<(), FileState> {
        let failed = |e: std::io::Error| unread(&at.to_string_lossy(), &e);
        let real = std::fs::canonicalize(at).map_err(failed)?;
        if self.within.contains(&real) {
            let why = "it is a symbolic link back to a directory that contains the link, so the read would never end; remove the link";
            return Err(unreadable(&at.to_string_lossy(), why));
        }
        self.listed
            .push((at.to_path_buf(), stated(at).map_err(failed)?));
        let names = std::fs::read_dir(at).map_err(failed)?;
        let names = names.map(|x| x.map(|x| x.file_name()));
        let mut names = names.collect::<Result<Vec<_>, _>>().map_err(failed)?;
        // The order in which a drive lists the entries differs between drives.
        names.sort_unstable();
        self.within.push(real);
        for name in names {
            progress::call();
            let at = at.join(&name);
            let whole = text_of(&at)?;
            let name = name.to_str().expect("a part of a path that is UTF-8");
            let path = format!("{inner}{name}");
            let its = std::fs::metadata(&at).map_err(|e| match e.kind() {
                ErrorKind::NotFound if at.is_symlink() => {
                    unreadable(whole, "it is a link to a file that does not exist")
                }
                ErrorKind::NotFound => unreadable(whole, CHANGED),
                _ => unread(whole, &e),
            })?;
            if its.is_dir() {
                self.entries
                    .push(((&*path).into(), DirectoryEntry::Directory));
                self.directory(&at, &format!("{path}/"))?;
            } else if is_of_system(name) {
                self.left_out += 1;
            } else {
                let (x, facts) = contents(&at, whole, self.hashes, self.report)?;
                let entry = DirectoryEntry::File {
                    digest: x.digest,
                    size: facts.size,
                };
                self.entries.push((path.into(), entry));
            }
        }
        self.within.pop();
        Ok(())
    }
}

fn stated(path: &Path) -> std::io::Result<Facts> {
    facts_of(&std::fs::metadata(path)?)
}

/// `(path, label, hashes, report) -> (contents, facts)`: the digest of the file `path`,
/// which a refusal names `label`, and the format that its first bytes state, from `hashes`
/// where they hold for its facts, and otherwise from its contents.
fn contents(
    path: &Path,
    label: &str,
    hashes: &mut dyn KeptHashes,
    report: &mut dyn FnMut(u64),
) -> Result<(KeptContents, FileFacts), FileState> {
    let facts = match std::fs::metadata(path) {
        Ok(x) if x.is_file() => facts_of(&x).map_err(|e| unread(label, &e))?,
        // The open of a pipe waits for a writer, so it is refused before.
        Ok(x) if !x.is_dir() => {
            return Err(unreadable(label, "it is a pipe or a device, not a file"));
        }
        Err(e) if !matches!(e.kind(), ErrorKind::NotFound | ErrorKind::NotADirectory) => {
            return Err(unread(label, &e));
        }
        x => {
            return Err(FileState::Missing {
                file: label.to_string(),
                directory: x.is_ok(),
            });
        }
    };
    if let Some(kept) = hashes.find(label, &facts.0) {
        return Ok((kept, facts.0));
    }
    let now = file_time(SystemTime::now());
    let mut file = File::open(path).map_err(|e| unread(label, &e))?;
    let mut digest = Digester::default();
    let mut part = vec![0; PART];
    let (mut size, mut format) = (0, None);
    loop {
        // A read can give fewer bytes than the first block has.
        let mut n = 0;
        while n < PART {
            match file.read(&mut part[n..]) {
                Ok(0) => break,
                Ok(k) => n += k,
                Err(e) if e.kind() == ErrorKind::Interrupted => {}
                Err(e) => return Err(unread(label, &e)),
            }
        }
        if size == 0 {
            let head = &part[..n.min(HEAD)];
            format = format_of(head, &first_block(head, label)?);
        }
        if n == 0 {
            break;
        }
        digest.update(&part[..n]);
        size += n as u64;
        report(n as u64);
        progress::call();
    }
    if size != facts.0.size || stated(path).ok().as_ref() != Some(&facts) {
        return Err(unreadable(label, CHANGED));
    }
    let read = KeptContents {
        digest: digest.finish(),
        format,
    };
    if is_settled(&facts.0, now) {
        hashes.keep(label, &facts.0, &read);
    }
    Ok((read, facts.0))
}

/// The decompressed bytes of the first block of a BGZF file that begins with `head`, as
/// far as they read; none for another file. A build without the feature `gzip` refuses a
/// BGZF file, whose format it cannot tell.
fn first_block(head: &[u8], label: &str) -> Result<Vec<u8>, FileState> {
    if !is_bgzf(head) {
        return Ok(Vec::new());
    }
    #[cfg(not(feature = "gzip"))]
    return Err(FileState::Compressed {
        file: label.to_string(),
    });
    #[cfg(feature = "gzip")]
    {
        let _ = label;
        let mut out = Vec::new();
        let text = flate2::read::GzDecoder::new(head);
        // A damaged block gives the bytes before the damage.
        let _ = text.take(HEAD as u64).read_to_end(&mut out);
        Ok(out)
    }
}

fn unreadable(file: &str, why: &str) -> FileState {
    FileState::Unreadable {
        file: file.to_string(),
        why: why.to_string(),
        encoding: false,
    }
}

fn unread(file: &str, e: &std::io::Error) -> FileState {
    unreadable(file, &unread_text(e))
}

#[cfg(test)]
mod tests;
