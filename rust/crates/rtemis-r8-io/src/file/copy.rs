//! The write of the value of a file or of a directory: its contents under another path.

use std::fs::{self, File, OpenOptions};
use std::io::{ErrorKind, Read, Write};
use std::path::{Path, PathBuf};
use std::time::{Duration, SystemTime};

use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::file::{NotWritten, Replacement, WriteError, check, copy_message, share};
use rtemis_r8::file_format::{FileFormat, HEAD, contradicted_format, format_of};
use rtemis_r8::identity::Digest;
use rtemis_r8::progress;
use rtemis_r8::value::{DirectoryEntry, OwnedDirectory, OwnedFile, secondary_name};

use super::{
    CHANGED, Facts, KeptContents, KeptHashes, PART, absolute, check_directory, check_file,
    file_facts, file_time, first_block, is_settled, no_path, stated, unread, unreadable,
};
use crate::records::FileState;

/// The size from which a copy that takes space of its own on the drive has a message: a
/// choice, below which a copy is over before the message is read.
const LARGE: u64 = 100 << 20;

/// The time after a write in which a second change can leave the times of the file as they
/// are, on a drive of fine steps.
const STEP: Duration = Duration::from_millis(20);

/// Why a file or a directory is not written.
#[derive(Debug)]
pub enum CopyRefusal {
    /// The contents that the value states are not at its path.
    Source(FileState),
    /// The target does not take them.
    Target(NotWritten),
}

/// What a write tells as it goes on.
#[derive(Debug)]
pub enum CopyStep {
    /// So many more bytes were read, to compare the contents with those of the value.
    Checked(u64),
    /// The drive does not share the contents, so that a copy takes the space of this many
    /// bytes. The message is that of a large copy.
    Unshared(u64, Option<Box<Diagnostic>>),
    /// So many more bytes were copied.
    Copied(u64),
}

/// A file to write: its source, with the digest that the value states and the facts from before
/// the check, and its target.
struct Part {
    source: PathBuf,
    digest: Digest,
    facts: Facts,
    target: PathBuf,
}

fn failed(file: &str, why: &str) -> CopyRefusal {
    CopyRefusal::Target(NotWritten::Failed {
        file: file.to_string(),
        why: why.to_string(),
    })
}

impl Part {
    fn new(source: PathBuf, digest: Digest, target: PathBuf) -> Result<Part, CopyRefusal> {
        let label = source.to_string_lossy();
        let facts = stated(&source).map_err(|e| {
            CopyRefusal::Source(match e.kind() {
                ErrorKind::NotFound | ErrorKind::NotADirectory => FileState::Missing {
                    file: label.to_string(),
                    directory: false,
                },
                _ => unread(&label, &e),
            })
        })?;
        Ok(Part {
            source,
            digest,
            facts,
            target,
        })
    }
}

/// Whether two paths name one file or one directory on the drive, by a link as well.
fn is_same(a: &Path, b: &Path) -> bool {
    #[cfg(unix)]
    {
        use std::os::unix::fs::MetadataExt;
        let of = |p: &Path| fs::metadata(p).map(|m| (m.dev(), m.ino())).ok();
        of(a).is_some_and(|x| of(b) == Some(x))
    }
    #[cfg(not(unix))]
    {
        let of = |p: &Path| fs::canonicalize(p).ok();
        of(a).is_some_and(|x| of(b) == Some(x))
    }
}

/// `(file, target, label, overwrite, hashes, told) -> ()`: writes the contents of `x` to the
/// path `target`, which the refusals name `label`, and its secondary files beside it, each
/// under the name that the target gives it: `out.bam.bai` for `.bai` beside `out.bam`.
///
/// The drive shares the contents where it can ([`share()`]), and a copy takes them elsewhere.
/// Each target is checked before the contents are read, the contents are compared with those
/// that the value states ([`check_file()`]), and every new file is whole before the first is
/// placed. The secondary files are placed first, one after another, and `target` last: a
/// failure before the first leaves each target as it was, and one between two of them leaves
/// those that are placed, without a new file at `target`.
///
/// A new file has the permissions and the time of any new file, and `hashes` takes its hash,
/// so that a read of it reads no contents. `told` takes what the write does; a host ends it
/// by the hook of [`rtemis_r8::progress`], which leaves each target as it was, since the hook
/// is not called while the files are placed.
///
/// The refusals of the target: a file that exists, without `overwrite` (`file_exists`); a
/// file that the write reads, a name that ends in another format than the contents have, two
/// files of one name, and a path that the drive refuses (`file_not_written`).
pub fn write_file(
    x: &OwnedFile,
    target: &Path,
    label: &str,
    overwrite: bool,
    hashes: &mut dyn KeptHashes,
    told: &mut dyn FnMut(CopyStep),
) -> Result<(), CopyRefusal> {
    let basename = &*x.contents().basename;
    let source = (x.path()).ok_or_else(|| CopyRefusal::Source(no_path(basename)))?;
    let name_of = |p: &Path| {
        let name = p.file_name().map(|n| n.to_string_lossy().into_owned());
        name.unwrap_or_default()
    };
    let named = |p: &Path| match p == target {
        true => label.to_string(),
        false => (Path::new(label)
            .with_file_name(name_of(p))
            .to_string_lossy())
        .into_owned(),
    };
    let refused = |e: WriteError| CopyRefusal::Target(NotWritten::of(&e, named));
    if target.is_dir() {
        // A slash, which every system reads and which no text has to escape.
        let folder = label.trim_end_matches(std::path::is_separator);
        let why = format!(
            "the path names a directory; give the path of the new file, such as `{folder}/{basename}`"
        );
        return Err(failed(label, &why));
    }
    check(&[target], true).map_err(refused)?;
    let name = name_of(target);
    if let (Some(found), Some(named)) = (x.format(), contradicted_format(x.format(), &name)) {
        return Err(CopyRefusal::Target(NotWritten::Named {
            file: label.to_string(),
            named,
            found: FileFormat::name(found).to_string(),
        }));
    }
    let mut parts = vec![Part::new(
        source.into(),
        x.contents().digest,
        target.to_path_buf(),
    )?];
    for (ending, its) in x.secondary_files() {
        let from = Path::new(source).with_file_name(&*its.basename);
        parts.push(Part::new(
            from,
            its.digest,
            target.with_file_name(secondary_name(&name, ending)),
        )?);
    }
    let targets: Vec<&Path> = parts.iter().map(|p| &*p.target).collect();
    for (i, t) in targets.iter().enumerate() {
        if parts.iter().any(|p| is_same(&p.source, t)) {
            let why = "it is a file that the call copies; write the copy under another name";
            return Err(failed(&named(t), why));
        }
        if let Some(k) = targets[..i].iter().position(|other| other == t) {
            let of = |i: usize| name_of(&parts[i].source);
            let why = format!(
                "the copies of `{}` and `{}` would both have this name; write the copy under another name",
                of(k),
                of(i)
            );
            return Err(failed(&named(t), &why));
        }
    }
    check(&targets, overwrite).map_err(refused)?;
    let report = &mut |n| told(CopyStep::Checked(n));
    check_file(x, hashes, report).map_err(CopyRefusal::Source)?;
    let mut opened = Vec::with_capacity(parts.len());
    for p in &parts {
        let (_, new) = Replacement::open(&p.target, overwrite).map_err(refused)?;
        opened.push(new);
    }
    let pairs = parts.iter().zip(opened.iter().map(Replacement::path));
    fill(pairs, label, told)?;
    for new in &opened {
        new.flush().map_err(refused)?;
    }
    // The file stands last, so that it never stands without those beside it.
    for new in opened.into_iter().rev() {
        new.place().map_err(refused)?;
    }
    keep(&parts, hashes);
    Ok(())
}

/// `(directory, target, label, hashes, told) -> ()`: [`write_file()`] for a directory, whose
/// entries at any depth stand in a new directory at `target`. The files that a system adds
/// are none of the value's entries, and stay out.
///
/// The directory is whole before it takes its name. A target that exists is refused
/// (`file_exists`), since a write that replaced it would delete the files that the user added;
/// a target within the directory that is read is refused as well (`file_not_written`).
pub fn write_directory(
    x: &OwnedDirectory,
    target: &Path,
    label: &str,
    hashes: &mut dyn KeptHashes,
    told: &mut dyn FnMut(CopyStep),
) -> Result<(), CopyRefusal> {
    let source = (x.path()).ok_or_else(|| CopyRefusal::Source(no_path(x.basename())))?;
    let source = Path::new(source);
    // The parts of the path, without a `/` at its end.
    let target: PathBuf = target.components().collect();
    let Some(name) = target.file_name() else {
        return Err(failed(label, "the path names no new directory"));
    };
    if is_same(source, &target) {
        return Err(failed(
            label,
            "it is the directory that the call copies; write the copy under another name",
        ));
    }
    if target.symlink_metadata().is_ok() {
        return Err(CopyRefusal::Target(NotWritten::DirectoryExists {
            directory: label.to_string(),
        }));
    }
    let parent = target.parent().filter(|p| !p.as_os_str().is_empty());
    let parent = parent.unwrap_or(Path::new("."));
    let whole = fs::canonicalize(parent).map_err(|e| failed(label, &e.to_string()))?;
    if fs::canonicalize(source).is_ok_and(|s| whole.starts_with(s)) {
        return Err(failed(
            label,
            "it is inside the directory that the call copies; write the copy outside it",
        ));
    }
    let of_drive = |e: std::io::Error| failed(label, &e.to_string());
    let mut parts = Vec::new();
    for (path, entry) in x.entries() {
        if let DirectoryEntry::File { digest, .. } = entry {
            parts.push(Part::new(
                source.join(&**path),
                *digest,
                target.join(&**path),
            )?);
        }
    }
    let report = &mut |n| told(CopyStep::Checked(n));
    check_directory(x, hashes, report).map_err(CopyRefusal::Source)?;
    let new = Unplaced::new(parent, &name.to_string_lossy()).map_err(of_drive)?;
    for (path, entry) in x.entries() {
        // An entry stands after the directory that holds it.
        match entry {
            DirectoryEntry::Directory => fs::create_dir(new.0.join(&**path)),
            DirectoryEntry::File { .. } => File::create_new(new.0.join(&**path)).map(drop),
        }
        .map_err(of_drive)?;
    }
    let inner = |p: &Part| {
        p.target
            .strip_prefix(&target)
            .expect("an entry")
            .to_path_buf()
    };
    let places: Vec<PathBuf> = parts.iter().map(|p| new.0.join(inner(p))).collect();
    fill(parts.iter().zip(places.iter().map(|p| &**p)), label, told)?;
    // A rename replaces an empty directory without an error.
    if target.symlink_metadata().is_ok() {
        return Err(CopyRefusal::Target(NotWritten::DirectoryExists {
            directory: label.to_string(),
        }));
    }
    fs::rename(&new.0, &target).map_err(of_drive)?;
    keep(&parts, hashes);
    Ok(())
}

/// The new directory of a write beside its target, which a drop removes.
struct Unplaced(PathBuf);

impl Unplaced {
    fn new(parent: &Path, name: &str) -> std::io::Result<Unplaced> {
        let process = std::process::id();
        let mut k = 0_u32;
        loop {
            let at = parent.join(format!(".{name}.{process}.{k}.tmp"));
            match fs::create_dir(&at) {
                Ok(()) => return Ok(Unplaced(at)),
                Err(e) if e.kind() == ErrorKind::AlreadyExists && k < 1000 => k += 1,
                Err(e) => return Err(e),
            }
        }
    }
}

impl Drop for Unplaced {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

/// Gives each new file the contents of its part, and compares the facts of the source with
/// those from before the check of its contents, so that the new file holds what was checked.
fn fill<'p>(
    parts: impl Iterator<Item = (&'p Part, &'p Path)> + Clone,
    label: &str,
    told: &mut dyn FnMut(CopyStep),
) -> Result<(), CopyRefusal> {
    let mut left: u64 = parts.clone().map(|(p, _)| p.facts.0.size).sum();
    let mut is_told = false;
    for (p, new) in parts {
        let size = p.facts.0.size;
        // An empty file shares nothing, and a system can refuse it.
        if size > 0 && share(&p.source, new).is_err() {
            if !is_told {
                is_told = true;
                let message = (left >= LARGE).then(|| Box::new(copy_message(label, left)));
                told(CopyStep::Unshared(left, message));
            }
            copy(p, new, label, told)?;
        }
        left -= size;
        progress::call();
        if stated(&p.source).ok().as_ref() != Some(&p.facts) {
            let state = unreadable(&p.source.to_string_lossy(), CHANGED);
            return Err(CopyRefusal::Source(state));
        }
    }
    Ok(())
}

/// Copies the contents of `p` to the file `new`, which exists.
fn copy(
    p: &Part,
    new: &Path,
    label: &str,
    told: &mut dyn FnMut(CopyStep),
) -> Result<(), CopyRefusal> {
    let unread = |e| CopyRefusal::Source(unread(&p.source.to_string_lossy(), &e));
    let mut from = File::open(&p.source).map_err(unread)?;
    let to = OpenOptions::new().write(true).open(new);
    let mut to = to.map_err(|e| failed(label, &e.to_string()))?;
    let mut part = vec![0; PART];
    loop {
        let n = match from.read(&mut part) {
            Ok(0) => return Ok(()),
            Ok(n) => n,
            Err(e) if e.kind() == ErrorKind::Interrupted => continue,
            Err(e) => return Err(unread(e)),
        };
        to.write_all(&part[..n])
            .map_err(|e| failed(label, &e.to_string()))?;
        told(CopyStep::Copied(n as u64));
        progress::call();
    }
}

/// Gives `hashes` the contents of each new file. A file whose times are whole seconds is left
/// out until it has settled, since a change within the second would leave them.
fn keep(parts: &[Part], hashes: &mut dyn KeptHashes) {
    let facts = |p: &Part| {
        let facts = file_facts(&p.target).ok();
        facts.filter(|f| f.size == p.facts.0.size)
    };
    let before: Vec<_> = parts.iter().map(facts).collect();
    // A change after this time gives a file other times than those that are kept.
    std::thread::sleep(STEP);
    for (p, before) in parts.iter().zip(before) {
        let format = format_at(&p.target);
        let Some(facts) = before.filter(|b| facts(p) == Some(*b)) else {
            continue;
        };
        let is_fine = facts.modified.nanoseconds != 0;
        if (is_fine || is_settled(&facts, file_time(SystemTime::now())))
            && let Ok(at) = absolute(&p.target.to_string_lossy(), Path::new(""))
            && let (Some(label), Some(format)) = (at.to_str(), format)
        {
            let digest = p.digest;
            hashes.keep(label, &facts, &KeptContents { digest, format });
        }
    }
}

/// The format that the first bytes of the file `path` state; `None` for a file that does not
/// read.
fn format_at(path: &Path) -> Option<Option<FileFormat>> {
    let mut head = Vec::new();
    let file = File::open(path).ok()?;
    file.take(HEAD as u64).read_to_end(&mut head).ok()?;
    Some(format_of(&head, &first_block(&head, "").ok()?))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A drive that shares its contents never takes this way in the tests of a whole write.
    #[test]
    fn a_copy_takes_the_contents_in_parts() {
        let at = std::env::temp_dir().join(format!("r8-copy-{}", std::process::id()));
        fs::create_dir_all(&at).unwrap();
        let bytes: Vec<u8> = (0..2 * PART + 5).map(|i| i as u8).collect();
        fs::write(at.join("a"), &bytes).unwrap();
        fs::write(at.join("b"), "").unwrap();
        let p = Part::new(at.join("a"), Digest::of(&bytes), at.join("b")).unwrap();
        let mut copied = 0;
        let told = &mut |step| {
            if let CopyStep::Copied(n) = step {
                copied += n;
            }
        };
        copy(&p, &at.join("b"), "b", told).unwrap();
        assert_eq!(copied, bytes.len() as u64);
        assert_eq!(fs::read(at.join("b")).unwrap(), bytes);
        let missing = Part::new(at.join("c"), p.digest, at.join("b"));
        assert!(matches!(
            missing,
            Err(CopyRefusal::Source(FileState::Missing { .. }))
        ));
        fs::remove_dir_all(&at).unwrap();
    }
}
