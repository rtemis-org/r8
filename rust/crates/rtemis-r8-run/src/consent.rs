//! The store of the user's consents: one file for each place, a script or the working folder of
//! a prompt, in the user's own folder of data and never in the project, so that no project
//! brings an answer with it.

use std::fs;
use std::io::{self, ErrorKind, Write};
use std::path::{Path, PathBuf};
use std::time::{SystemTime, UNIX_EPOCH};

use rtemis_r8::consent::{ConsentRecord, ConsentRequest};
use rtemis_r8::file::{Replacement, WriteError, make_private, make_private_folder, user_data};
use rtemis_r8::identity::Digest;
use rtemis_r8::record::{decode_consent, encode_consent};

/// The folder of the consents, whose files the user alone reads and writes on Unix. The name of
/// a file is the SHA-256 of the place's path, so that no path is too long for it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ConsentStore {
    folder: PathBuf,
}

impl ConsentStore {
    /// `folder -> store`: the store in `folder`, which the first answer makes.
    pub fn new(folder: impl Into<PathBuf>) -> ConsentStore {
        ConsentStore {
            folder: folder.into(),
        }
    }

    /// The store `programs` in the user's folder of data ([`user_data()`]); `None` where the
    /// user has none, and every run then asks.
    pub fn of_user() -> Option<ConsentStore> {
        Some(ConsentStore::new(user_data()?.join("programs")))
    }

    /// `place -> record`: what the user has allowed at `place`, a script or a folder that
    /// exists. It is empty where no answer is kept, and where the file is damaged, is from
    /// another version of r8, or names another place: r8 then asks again.
    pub fn read(&self, place: &Path) -> io::Result<ConsentRecord> {
        let (place, file) = self.file_of(place)?;
        let kept = match fs::read(file) {
            Err(e) if e.kind() == ErrorKind::NotFound => None,
            bytes => decode_consent(&bytes?),
        };
        Ok(kept
            .filter(|r| r.place == place)
            .unwrap_or_else(|| ConsentRecord {
                place,
                ..ConsentRecord::default()
            }))
    }

    /// `(place, request) -> record`: keeps the user's yes to `request` at `place`
    /// ([`ConsentRecord::allow`]), and gives the record as it is then. Of two answers that
    /// processes keep at once for one place, the last stays, and r8 asks again about the calls
    /// of the other.
    pub fn allow(&self, place: &Path, request: &ConsentRequest) -> io::Result<ConsentRecord> {
        let mut record = self.read(place)?;
        let now = SystemTime::now().duration_since(UNIX_EPOCH);
        let now = now.map_or(0, |d| i64::try_from(d.as_micros()).unwrap_or(i64::MAX));
        record.allow(request, now);
        let (_, file) = self.file_of(place)?;
        make_private_folder(&self.folder)?;
        let (mut new, replacement) = Replacement::open(&file, true).map_err(WriteError::into_io)?;
        make_private(&new)?;
        new.write_all(&encode_consent(&record))?;
        drop(new);
        replacement.place().map_err(WriteError::into_io)?;
        Ok(record)
    }

    /// The whole path of `place`, its links resolved, and that of its file.
    fn file_of(&self, place: &Path) -> io::Result<(String, PathBuf)> {
        let place = fs::canonicalize(place)?;
        let name = Digest::of(place.as_os_str().as_encoded_bytes()).hex();
        let place = place.to_string_lossy().into_owned();
        Ok((place, self.folder.join(name)))
    }
}
