//! The files that the programs of a step left as its results, from their end to the hash.
//!
//! The order of the calls: [`ResultFiles::of()`] finds the files, [`ResultFiles::flush()`]
//! forces them to the drive, [`ResultFiles::written()`] gives what `exits.r8d` holds of them,
//! and [`ResultFiles::protect()`] makes them read-only. After [`ResultFiles::settles_in()`]
//! has passed, a read keeps their hashes.

use std::fs::{self, File};
use std::io;
use std::path::{Path, PathBuf};
use std::time::Duration;

use rtemis_r8::file::{flush_entry, sync};
use rtemis_r8::kept_hashes::FileTime;
use rtemis_r8::value::workflow_run::WrittenFile;
use rtemis_r8_io::{file_facts, settles_in};

/// What the drive refused, and at which path.
#[derive(Debug)]
pub struct DriveError {
    /// The path.
    pub path: PathBuf,
    /// The error of the system.
    pub error: io::Error,
}

/// The files of the results of a step.
///
/// A symbolic link is none of them: it can name a file of the user, which R8 neither
/// changes nor forces to the drive.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ResultFiles {
    /// Each file, with the name of its result.
    files: Vec<(String, PathBuf)>,
    /// The folders of the results, each after those in it.
    folders: Vec<PathBuf>,
}

/// `call` of `path`, with the path in its error.
fn at<T>(path: &Path, call: impl FnOnce(&Path) -> io::Result<T>) -> Result<T, DriveError> {
    call(path).map_err(|error| DriveError {
        path: path.to_path_buf(),
        error,
    })
}

impl ResultFiles {
    /// `results -> files`: the files of the results, each a file with its secondary files or
    /// a folder, by the name of the result and the path. Those of a folder stand in the
    /// order of their names.
    pub fn of<'a>(
        results: impl IntoIterator<Item = (&'a str, &'a Path)>,
    ) -> Result<ResultFiles, DriveError> {
        let mut found = ResultFiles::default();
        for (name, path) in results {
            found.add(name, path)?;
        }
        Ok(found)
    }

    fn add(&mut self, name: &str, path: &Path) -> Result<(), DriveError> {
        let kind = at(path, |p| fs::symlink_metadata(p))?.file_type();
        if kind.is_file() {
            self.files.push((name.to_string(), path.to_path_buf()));
        }
        if kind.is_dir() {
            let entries = at(path, |p| fs::read_dir(p)?.collect::<io::Result<Vec<_>>>())?;
            let mut entries: Vec<PathBuf> = entries.iter().map(|e| e.path()).collect();
            entries.sort();
            for entry in entries {
                self.add(name, &entry)?;
            }
            self.folders.push(path.to_path_buf());
        }
        Ok(())
    }

    /// Forces the files, then their folders, to the drive, so that a record that states them
    /// never outlasts them. The first failure is the error.
    pub fn flush(&self) -> Result<(), DriveError> {
        for (_, path) in &self.files {
            at(path, |p| sync(&File::open(p)?))?;
        }
        // The entry of each file and of each folder, in the folder that holds it.
        let paths = self.files.iter().map(|(_, p)| p).chain(&self.folders);
        let mut folders: Vec<&Path> = Vec::new();
        for path in paths {
            let folder = path.parent().unwrap_or(path);
            if !folders.contains(&folder) {
                folders.push(folder);
                at(path, flush_entry)?;
            }
        }
        Ok(())
    }

    /// `(files, folder of the step) -> facts`: what the drive states of each file, by its path
    /// in `folder`.
    pub fn written(&self, folder: &Path) -> Result<Vec<WrittenFile>, DriveError> {
        let time = |t: FileTime| format!("{}.{:09}", t.seconds, t.nanoseconds);
        let written = |(result, path): &(String, PathBuf)| {
            let facts = at(path, file_facts)?;
            let inside = path.strip_prefix(folder).unwrap_or(path);
            Ok(WrittenFile {
                result: result.clone(),
                path: inside.to_string_lossy().into_owned(),
                size: facts.size as f64,
                modified: time(facts.modified),
                changed: facts.inode.map(|i| time(i.changed)),
                inode: facts.inode.map(|i| i.number.to_string()),
            })
        };
        self.files.iter().map(written).collect()
    }

    /// Takes the permission to write from each file, so that no later program changes a
    /// result by accident. A symbolic link and a file with a second name, a hard link, stay
    /// writable, since the other name can be that of a file of the user.
    ///
    /// The change of the permissions changes the time of the inode, so that of the facts of
    /// [`ResultFiles::written()`] holds until this call alone. The size, the time of the
    /// contents, and the inode's number stay.
    pub fn protect(&self) -> Result<(), DriveError> {
        for (_, path) in &self.files {
            at(path, |p| {
                let metadata = fs::metadata(p)?;
                #[cfg(unix)]
                if std::os::unix::fs::MetadataExt::nlink(&metadata) > 1 {
                    return Ok(());
                }
                let mut permissions = metadata.permissions();
                permissions.set_readonly(true);
                fs::set_permissions(p, permissions)
            })?;
        }
        Ok(())
    }

    /// How long until a read of every file keeps its hash ([`rtemis_r8_io::settles_in()`]).
    pub fn settles_in(&self) -> Result<Duration, DriveError> {
        let mut waits = self.files.iter().map(|(_, p)| at(p, settles_in));
        waits.try_fold(Duration::ZERO, |most, wait| Ok(most.max(wait?)))
    }
}
