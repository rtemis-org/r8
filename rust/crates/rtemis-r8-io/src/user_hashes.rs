//! The hashes of files that the user's computer keeps between processes, in one file for each
//! user, whose form is that of [`rtemis_r8::kept_hashes`].

use std::fs::{self, OpenOptions};
use std::io::{self, ErrorKind, Write};
use std::path::{Path, PathBuf};
use std::time::{SystemTime, UNIX_EPOCH};

use rtemis_r8::file::{Replacement, WriteError, make_private, make_private_folder, user_data};
use rtemis_r8::file_format::{FORMATS, FileFormat};
use rtemis_r8::identity::Digest;
use rtemis_r8::kept_hashes::{ENTRY_BYTES, FileFacts, KeptEntries, KeptHash, appended, entry};

use crate::file::{KeptContents, KeptHashes};

/// The store of the user's kept hashes.
///
/// It reads its file once, at the first use, and adds each entry at the end of the file, so
/// that a process that is killed loses none. Another process may add its own at the same time.
/// The file is opened for each entry: one that another process has written anew in the meantime
/// is then the file that takes it. Of the entries that are added while the file is written
/// anew, some may be lost, and each costs one more read of its file.
///
/// No failure of the store is an error. A file that does not read holds no entry, and after a
/// write that fails, the store goes on in memory.
#[derive(Debug)]
pub struct UserHashes {
    /// The file; `None` where the hashes stay in memory.
    file: Option<PathBuf>,
    /// The entries, once the file has been read.
    entries: Option<KeptEntries>,
}

impl UserHashes {
    /// `file -> store`: the store in `file`, which the first hash that is kept makes, with its
    /// folder.
    pub fn new(file: impl Into<PathBuf>) -> UserHashes {
        UserHashes {
            file: Some(file.into()),
            entries: None,
        }
    }

    /// The store `hashes/kept` in the user's folder of data ([`user_data()`]), or one in memory
    /// where the user has none.
    pub fn of_user() -> UserHashes {
        UserHashes {
            file: user_data().map(|folder| folder.join("hashes").join("kept")),
            entries: None,
        }
    }

    /// The entries, read from the file at the first call, which writes the file anew where most
    /// of it would go.
    fn entries(&mut self) -> &mut KeptEntries {
        let file = &self.file;
        self.entries.get_or_insert_with(|| {
            let Some(file) = file else {
                return KeptEntries::default();
            };
            let entries = KeptEntries::read(&fs::read(file).unwrap_or_default());
            match entries.renewed(today()) {
                Some(bytes) if renew(file, &bytes).is_ok() => KeptEntries::read(&bytes),
                _ => entries,
            }
        })
    }

    fn add(&mut self, path: &str, facts: &FileFacts, kept: &KeptHash) {
        self.entries().add(path, facts, kept);
        if let Some(file) = &self.file
            && append(file, &entry(path, facts, kept)).is_err()
        {
            self.file = None;
        }
    }
}

impl KeptHashes for UserHashes {
    /// An entry whose last use was noted long ago is added again with the day of today, so that
    /// it stays when the file is written anew.
    fn find(&mut self, path: &str, facts: &FileFacts) -> Option<KeptContents> {
        let kept = *self.entries().find(path, facts)?;
        let format = match (kept.formats, kept.format) {
            (FORMATS, 0) => None,
            (FORMATS, code) => Some(*FileFormat::ALL.get(usize::from(code) - 1)?),
            // The first bytes of the file may state a format that the other list lacks.
            _ => return None,
        };
        let day = today();
        if kept.is_due(day) {
            self.add(path, facts, &KeptHash { day, ..kept });
        }
        Some(KeptContents {
            digest: Digest(kept.contents),
            format,
        })
    }

    fn keep(&mut self, path: &str, facts: &FileFacts, contents: &KeptContents) {
        let place = |f| FileFormat::ALL.iter().position(|g| *g == f);
        let kept = KeptHash {
            contents: *contents.digest.bytes(),
            format: contents.format.and_then(place).map_or(0, |i| i as u8 + 1),
            formats: FORMATS,
            day: today(),
        };
        self.add(path, facts, &kept);
    }
}

/// The days from 1970-01-01.
fn today() -> u32 {
    let since = SystemTime::now().duration_since(UNIX_EPOCH);
    since.map_or(0, |d| (d.as_secs() / 86_400) as u32)
}

/// Adds `entry` at the end of `file`, by one write.
fn append(file: &Path, entry: &[u8; ENTRY_BYTES]) -> io::Result<()> {
    let mut options = OpenOptions::new();
    options.append(true).create(true);
    #[cfg(unix)]
    std::os::unix::fs::OpenOptionsExt::mode(&mut options, 0o600);
    let mut open = match options.open(file) {
        Err(e) if e.kind() == ErrorKind::NotFound => {
            make_private_folder(file.parent().unwrap_or(file))?;
            options.open(file)?
        }
        open => open?,
    };
    let size = open.metadata()?.len();
    open.write_all(&appended(size, entry))
}

/// Puts a file of `bytes` in the place of `file`.
fn renew(file: &Path, bytes: &[u8]) -> io::Result<()> {
    let (mut new, replacement) = Replacement::open(file, true).map_err(WriteError::into_io)?;
    make_private(&new)?;
    new.write_all(bytes)?;
    drop(new);
    replacement.place().map_err(WriteError::into_io)?;
    Ok(())
}

#[cfg(test)]
mod tests;
