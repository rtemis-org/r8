//! The value of a file, from one read of its contents.

use std::fs::{File, Metadata};
use std::io::{ErrorKind, Read};
use std::path::Path;
use std::time::SystemTime;

use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::progress::Progress;
use rtemis_r8::file_format::{HEAD, format_of, is_bgzf};
use rtemis_r8::identity::Digester;
use rtemis_r8::progress;
use rtemis_r8::value::{FileContents, OwnedFile, secondary_name};

use crate::load::unread_text;
use crate::records::FileState;

/// The bytes that are read at a time.
const PART: usize = 1 << 20;

/// What the drive states of a file, which differs after a change of its contents or
/// another file in its place.
#[derive(Debug, Clone, PartialEq, Eq)]
struct Facts {
    size: u64,
    modified: Option<SystemTime>,
    /// The device, the number of the file on it, and the time of the last change of the
    /// contents or of what the drive states, in seconds and nanoseconds.
    #[cfg(unix)]
    entry: (u64, u64, i64, i64),
}

impl Facts {
    fn of(x: &Metadata) -> Facts {
        #[cfg(unix)]
        use std::os::unix::fs::MetadataExt;
        Facts {
            size: x.len(),
            modified: x.modified().ok(),
            #[cfg(unix)]
            entry: (x.dev(), x.ino(), x.ctime(), x.ctime_nsec()),
        }
    }
}

/// `(path, folder, endings, report) -> (file, messages)`: the value of the file `path`,
/// whose contents are read whole, and of the secondary files beside it.
///
/// A relative `path` counts from `folder`. The path of the value is absolute, and a link
/// on it is not followed, since a secondary file stands beside the link; its name is that
/// of `path`. `secondary_files` holds the endings of the files beside it, such as `.bai`,
/// as [`rtemis_r8::ir::build::file()`] gives them, and each of them must exist.
/// `report` takes the number of bytes read of each part; a host ends the read by the hook
/// of [`rtemis_r8::progress`].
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
    report: &mut dyn FnMut(u64),
) -> Result<(OwnedFile, Vec<Diagnostic>), FileState> {
    let absolute = std::path::absolute(folder.join(path)).map_err(|e| unread(path, &e))?;
    let Some(whole) = absolute.to_str() else {
        return Err(unreadable(path, "its path is not UTF-8 text"));
    };
    // A path that ends in `..` has no name, and is a directory.
    let Some(basename) = absolute.file_name().and_then(|n| n.to_str()) else {
        let (file, directory) = (whole.to_string(), absolute.is_dir());
        return Err(FileState::Missing { file, directory });
    };
    let (contents, format, facts) = contents(&absolute, whole, basename, report)?;
    let mut messages = Vec::new();
    let mut beside = Vec::with_capacity(secondary_files.len());
    for ending in secondary_files {
        let name = secondary_name(basename, ending);
        let at = absolute.with_file_name(&name);
        let label = at.to_string_lossy();
        let read = self::contents(&at, &label, &name, report).map_err(|e| match e {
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
        let (contents, _, its) = read?;
        if its.modified < facts.modified {
            let text = format!(
                "`{name}` was last changed before `{basename}`, so it may not match it; if `{basename}` was changed since, make `{name}` again."
            );
            messages.push(Progress::SecondaryFileOlder.record(text, None));
        }
        beside.push((ending.clone(), contents));
    }
    let file = OwnedFile::new(contents, Some(whole.into()), format.map(Into::into), beside)
        .expect("the endings that `build::file()` admits");
    messages.extend(file.format_differs());
    Ok((file, messages))
}

/// `(path, label, name) -> (contents, format, facts)`: the digest and the size of the file
/// `path`, which a refusal names `label`, and the format that its first bytes state.
fn contents(
    path: &Path,
    label: &str,
    basename: &str,
    report: &mut dyn FnMut(u64),
) -> Result<(FileContents, Option<&'static str>, Facts), FileState> {
    let stated = |path: &Path| match std::fs::metadata(path) {
        Ok(x) if x.is_file() => Ok(Facts::of(&x)),
        // The open of a pipe waits for a writer, so it is refused before.
        Ok(x) if !x.is_dir() => Err(unreadable(label, "it is a pipe or a device, not a file")),
        Err(e) if !matches!(e.kind(), ErrorKind::NotFound | ErrorKind::NotADirectory) => {
            Err(unread(label, &e))
        }
        x => Err(FileState::Missing {
            file: label.to_string(),
            directory: x.is_ok(),
        }),
    };
    let facts = stated(path)?;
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
    if size != facts.size || stated(path).ok().as_ref() != Some(&facts) {
        return Err(unreadable(label, "it changed while it was read"));
    }
    let contents = FileContents {
        basename: basename.into(),
        digest: digest.finish(),
        size,
    };
    Ok((contents, format, facts))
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
