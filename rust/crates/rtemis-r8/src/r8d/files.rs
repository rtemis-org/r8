//! The nodes of a file and of a directory in the description of a `.r8d` file.
//!
//! A path begins with a byte: 0 for none, 1 before an absolute one, and 2 before one
//! relative to the folder of the `.r8d` file, with `/` between its names.

use std::path::{Component, Path};

use crate::file_format::FileFormat;
use crate::file_value::{
    DirectoryEntry, FileContents, OwnedDirectory, OwnedFile, is_absolute, is_basename,
    is_entry_path,
};
use crate::identity::Digest;
use crate::record::{R, RecordError, W};

const NO_PATH: u8 = 0;
const ABSOLUTE: u8 = 1;
const RELATIVE: u8 = 2;

/// The fewest bytes of the node of a file: the bytes of the path, the format, the size, and
/// the count of the secondary files, a name of one character, and the digest.
pub(super) const LEAST_FILE: usize = 38;
/// The fewest bytes of the node of a directory.
pub(super) const LEAST_DIRECTORY: usize = 4;

/// Why a node does not read.
pub(super) enum Fault {
    Record(RecordError),
    /// The rule that the node breaks, as a clause on the value.
    Rule(&'static str),
}

impl From<RecordError> for Fault {
    fn from(e: RecordError) -> Fault {
        Fault::Record(e)
    }
}

/// The path of `path` inside `folder`, with `/` between its names.
fn inside(path: &str, folder: &Path) -> Option<String> {
    let rest = Path::new(path).strip_prefix(folder).ok()?;
    let names = rest.components().map(|c| match c {
        Component::Normal(n) => n.to_str(),
        _ => None,
    });
    let names = names.collect::<Option<Vec<&str>>>()?.join("/");
    is_entry_path(&names).then_some(names)
}

fn w_path(w: &mut W, path: Option<&str>, folder: Option<&Path>) {
    let Some(path) = path else {
        return w.u8(NO_PATH);
    };
    match folder.and_then(|f| inside(path, f)) {
        Some(inner) => {
            w.u8(RELATIVE);
            w.str(&inner);
        }
        None => {
            w.u8(ABSOLUTE);
            w.str(path);
        }
    }
}

fn r_path(r: &mut R<'_>, folder: Option<&Path>) -> Result<Option<Box<str>>, Fault> {
    match r.u8()? {
        NO_PATH => Ok(None),
        ABSOLUTE => match r.str()? {
            p if is_absolute(p) => Ok(Some(p.into())),
            _ => Err(Fault::Rule("holds a path that is not absolute")),
        },
        RELATIVE => {
            let inner = r.str()?;
            if !is_entry_path(inner) {
                return Err(Fault::Rule(
                    "holds a path that leaves the folder of the `.r8d` file",
                ));
            }
            let whole = folder.map(|f| inner.split('/').fold(f.to_path_buf(), |f, n| f.join(n)));
            Ok(whole.and_then(|p| p.to_str().map(Into::into)))
        }
        _ => Err(Fault::Rule("holds a path of an unknown kind")),
    }
}

fn r_basename(r: &mut R<'_>) -> Result<Box<str>, Fault> {
    match r.str()? {
        n if is_basename(n) => Ok(n.into()),
        _ => Err(Fault::Rule("holds a name of a file that is no name")),
    }
}

fn r_digest(r: &mut R<'_>) -> Result<Digest, Fault> {
    let (bytes, rest) = (r.b.split_first_chunk::<32>()).ok_or(RecordError::Truncated)?;
    r.b = rest;
    Ok(Digest(*bytes))
}

fn w_contents(w: &mut W, x: &FileContents) {
    w.str(&x.basename);
    w.uv(x.size);
    w.0.extend_from_slice(x.digest.bytes());
}

fn r_contents(r: &mut R<'_>) -> Result<FileContents, Fault> {
    Ok(FileContents {
        basename: r_basename(r)?,
        size: r.uv()?,
        digest: r_digest(r)?,
    })
}

/// Writes the node of a file: its path, its name, size, and digest, the position of its
/// format in [`FileFormat::ALL`] from 1, 0 for none, and each secondary file, its ending
/// first. A path inside `folder` is written relative to it.
pub(super) fn w_file(w: &mut W, x: &OwnedFile, folder: Option<&Path>) {
    w_path(w, x.path(), folder);
    w_contents(w, x.contents());
    let at = |f| FileFormat::ALL.iter().position(|x| *x == f);
    w.u8(x.format().and_then(at).map_or(0, |i| i as u8 + 1));
    w.len(x.secondary_files().len());
    for (ending, x) in x.secondary_files() {
        w.str(ending);
        w_contents(w, x);
    }
}

/// Reads the node that [`w_file()`] writes, a relative path from `folder`.
pub(super) fn r_file(r: &mut R<'_>, folder: Option<&Path>) -> Result<OwnedFile, Fault> {
    let path = r_path(r, folder)?;
    let contents = r_contents(r)?;
    let format = match usize::from(r.u8()?) {
        0 => None,
        k => Some(
            *(FileFormat::ALL.get(k - 1)).ok_or(Fault::Rule("holds a format that is unknown"))?,
        ),
    };
    let n = r.len(36)?;
    let mut beside: Vec<(Box<str>, _)> = Vec::with_capacity(n);
    for _ in 0..n {
        beside.push((r.str()?.into(), r_contents(r)?));
    }
    let fault = Fault::Rule("holds secondary files whose endings do not read or are out of order");
    if !beside.is_sorted_by(|a, b| a.0 < b.0) {
        return Err(fault);
    }
    OwnedFile::new(contents, path, format, beside).map_err(|_| fault)
}

/// Writes the node of a directory: its path, its name, and each entry, its relative path,
/// then 0, the size, and the digest for a file, and 1 for a directory. The digest of the
/// directory follows from them.
pub(super) fn w_directory(w: &mut W, x: &OwnedDirectory, folder: Option<&Path>) {
    w_path(w, x.path(), folder);
    w.str(x.basename());
    w.len(x.entries().len());
    for (path, entry) in x.entries() {
        w.str(path);
        match entry {
            DirectoryEntry::File { digest, size } => {
                w.u8(0);
                w.uv(*size);
                w.0.extend_from_slice(digest.bytes());
            }
            DirectoryEntry::Directory => w.u8(1),
        }
    }
}

/// Reads the node that [`w_directory()`] writes, a relative path from `folder`.
pub(super) fn r_directory(r: &mut R<'_>, folder: Option<&Path>) -> Result<OwnedDirectory, Fault> {
    let path = r_path(r, folder)?;
    let basename = r_basename(r)?;
    let n = r.len(3)?;
    let mut entries: Vec<(Box<str>, _)> = Vec::with_capacity(n);
    for _ in 0..n {
        let at = r.str()?.into();
        let entry = match r.u8()? {
            0 => DirectoryEntry::File {
                size: r.uv()?,
                digest: r_digest(r)?,
            },
            1 => DirectoryEntry::Directory,
            _ => return Err(Fault::Rule("holds an entry of an unknown kind")),
        };
        entries.push((at, entry));
    }
    let given: Vec<Box<str>> = entries.iter().map(|(p, _)| p.clone()).collect();
    let made = OwnedDirectory::new(basename, path, entries);
    let made = made.map_err(|_| Fault::Rule("holds entries that are those of no directory"))?;
    match made.entries().iter().map(|(p, _)| p).eq(&given) {
        true => Ok(made),
        false => Err(Fault::Rule("holds entries out of their order")),
    }
}
