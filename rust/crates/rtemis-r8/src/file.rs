//! The write of a file, which every host's writers share: the check of the
//! targets before any work ([`check()`]), which refuses a target that exists
//! unless the write overwrites it; the new file of a write in the directory of
//! its target, which replaces the target once written, so that a write that
//! fails leaves the target as it was ([`Replacement`]); the records of a file
//! that is not written ([`NotWritten`]: `file_exists` and `file_not_written`,
//! errors of state of the kind `file`), each file named as the call gave it;
//! and the message of a write ([`write_message()`]).
//!
//! A rename within one directory replaces the target in one step of the file
//! system, so a reader of the target sees the whole earlier file or the whole
//! new one. Before that rename, a write with `overwrite` forces the new file's
//! data to the drive ([`sync()`]), and after it the directory's entry
//! ([`sync_entry()`]), so that a crash of the system after the rename leaves the
//! whole new file or the whole earlier one. A write without
//! `overwrite` places the new file by a link, which the file system refuses
//! where the target exists, so that a file that appears during the write stays
//! as it is; it replaces no file, and flushes nothing.
//!
//! A write with `overwrite` of a symbolic link replaces the file that the link
//! names, and the link stays. On Unix, the new file keeps the group of the file
//! that it replaces and the permissions of its owner, its group, and others; it is
//! readable by its owner alone while it is written, and gives a group that it cannot
//! keep no permission. It belongs to the user who writes, and an access control list
//! or an extended attribute of the earlier file is not kept. On Windows, the new
//! file takes the access control list that its directory gives a new file.
//!
//! A new file that describes another, such as the descriptor of a table file, takes
//! the group and the permissions of that file
//! ([`Replacement::open_beside()`]), since the levels of a factor in it are values of
//! the data.

use std::fs::{self, File, OpenOptions};
use std::io;
use std::path::{Path, PathBuf};

use crate::diagnostic::progress::Progress;
use crate::diagnostic::{Condition, Diagnostic, Object, Received, Severity, StateKind, Suggestion};
use crate::message::pluralize;
use crate::problem::{Syntax, and_list};

/// The reason of a write whose path names a directory, or no file.
pub const NOT_A_FILE: &str = "the path names a directory, or no file";

/// `(file, directory) -> text`: the headline of a read whose path names no file, where
/// `file` is the path as the message shows it, and `directory` is whether the path names
/// a directory. Every read of a file states it, whatever its format.
pub fn no_file_text(file: &str, directory: bool) -> String {
    if directory {
        format!("{file} is a directory, not a file.")
    } else {
        format!("There is no file {file}.")
    }
}

/// The characters that a string writes as an escape by one letter: each with its letter and
/// its name.
const ESCAPED: [(char, char, &str); 8] = [
    ('\n', 'n', "a line break"),
    ('\t', 't', "a tab"),
    ('\r', 'r', "a carriage return"),
    ('\0', '0', "a null character"),
    ('\u{7}', 'a', "a bell"),
    ('\u{8}', 'b', "a backspace"),
    ('\u{b}', 'v', "a vertical tab"),
    ('\u{c}', 'f', "a form feed"),
];

/// `"C:<line break>ew<tab>able.csv" -> suggestion`: the string `"C:/new/table.csv"` for a
/// path of Windows, `"C:\new\table.csv"`, whose backslashes the host read as escapes, with
/// what each of them means. `None` for a path without such a character.
pub fn escaped_path_suggestion(path: &str, s: &dyn Syntax) -> Option<Suggestion> {
    let found = ESCAPED.iter().filter(|(c, ..)| path.contains(*c));
    let meanings: Vec<String> = found
        .map(|(_, letter, name)| format!("`\\{letter}` is {name}"))
        .collect();
    if meanings.is_empty() {
        return None;
    }
    let mut meant = path.replace('\\', "/");
    for (c, letter, _) in ESCAPED {
        meant = meant.replace(c, &format!("/{letter}"));
    }
    Some(Suggestion::words(format!(
        "write the path with `/`, {}, since in a string {}",
        s.string(&meant),
        and_list(&meanings)
    )))
}

/// `path -> path`: the name `file` without its end `.html`, in either case, which is that of
/// a page; `None` for another name.
pub fn page_stem(file: &str) -> Option<&str> {
    let at = file.len().checked_sub(".html".len())?;
    let is_page = file.get(at..)?.eq_ignore_ascii_case(".html");
    is_page.then(|| &file[..at])
}

/// `path -> (format, path)`: the format of table files that the name `file` ends in,
/// in either case and before `.gz`, as a sentence names it, and `file` without that
/// end; `None` for another name.
pub(crate) fn table_format(file: &str) -> Option<(&'static str, &str)> {
    let without = |name: &str, end: &str| {
        let at = name.len().checked_sub(end.len())?;
        let found = name.get(at..)?.eq_ignore_ascii_case(end);
        found.then_some(at)
    };
    let name = without(file, ".gz").map_or(file, |at| &file[..at]);
    let formats = [(".csv", "CSV"), (".tsv", "TSV"), (".parquet", "Parquet")];
    (formats.into_iter()).find_map(|(end, format)| Some((format, &name[..without(name, end)?])))
}

/// Why a write does not write its file.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum WriteError {
    /// The targets exist, and the write does not overwrite them: each path.
    Exists(Vec<PathBuf>),
    /// The path names a directory, or no file: the path.
    NotFile(PathBuf),
    /// The file system refused the write: the path, and its reason.
    Io(PathBuf, String),
}

impl WriteError {
    /// The error of the file system `e` at `path`; an error of a target that
    /// exists is [`WriteError::Exists`].
    fn io(path: &Path, e: &io::Error) -> WriteError {
        if e.kind() == io::ErrorKind::AlreadyExists {
            WriteError::Exists(vec![path.to_path_buf()])
        } else {
            WriteError::Io(path.to_path_buf(), e.to_string())
        }
    }

    /// The error of the file system that it holds, whose text is the reason alone.
    pub fn into_io(self) -> io::Error {
        io::Error::other(match self {
            WriteError::Io(_, why) => why,
            _ => NOT_A_FILE.to_string(),
        })
    }
}

/// Checks the targets of a write before it writes: each path names a file in
/// a directory, and, without `overwrite`, no file that exists. A target that
/// exists is refused with every such path ([`WriteError::Exists`]), and a
/// directory with [`WriteError::NotFile`].
pub fn check(targets: &[&Path], overwrite: bool) -> Result<(), WriteError> {
    let mut existing = Vec::new();
    for t in targets {
        if t.is_dir() || t.file_name().is_none() {
            return Err(WriteError::NotFile(t.to_path_buf()));
        }
        if !overwrite && t.symlink_metadata().is_ok() {
            existing.push(t.to_path_buf());
        }
    }
    if existing.is_empty() {
        Ok(())
    } else {
        Err(WriteError::Exists(existing))
    }
}

/// The folder of the data that r8 keeps for the user, outside every project: the one that
/// `R8_DATA_DIR` names, or else `r8` in the user's folder of data, `LOCALAPPDATA` on Windows and
/// `~/.local/share` elsewhere; `None` where the user has none.
pub fn user_data() -> Option<PathBuf> {
    let set = |name| std::env::var_os(name).filter(|v| !v.is_empty());
    if let Some(named) = set("R8_DATA_DIR") {
        return Some(named.into());
    }
    let data = match cfg!(windows) {
        true => PathBuf::from(set("LOCALAPPDATA")?),
        false => std::env::home_dir()
            .filter(|h| !h.as_os_str().is_empty())?
            .join(".local/share"),
    };
    Some(data.join("r8"))
}

/// Makes the folder `path`, and those above it, for the user alone to read on Unix. A folder
/// that exists keeps its permissions.
pub fn make_private_folder(path: &Path) -> io::Result<()> {
    let mut folder = std::fs::DirBuilder::new();
    folder.recursive(true);
    #[cfg(unix)]
    std::os::unix::fs::DirBuilderExt::mode(&mut folder, 0o700);
    folder.create(path)
}

/// Gives the file, on Unix, to the user alone to read and to write.
pub fn make_private(file: &File) -> io::Result<()> {
    #[cfg(unix)]
    file.set_permissions(std::os::unix::fs::PermissionsExt::from_mode(0o600))?;
    #[cfg(not(unix))]
    let _ = file;
    Ok(())
}

/// The new file of a write in the directory of its target,
/// `.<name>.<process>.<k>.tmp`, which [`Replacement::place`] puts in place of
/// the target, and which a drop removes otherwise, so that a write that fails,
/// or that a host ends by unwinding ([`crate::progress`]), leaves the target
/// as it was.
#[derive(Debug)]
pub struct Replacement {
    target: PathBuf,
    new: Option<PathBuf>,
    overwrite: bool,
    /// The file that the new file describes.
    beside: Option<PathBuf>,
}

impl Replacement {
    /// The new file for `target`, open for writing, after the [`check()`] of
    /// the target.
    pub fn open(target: &Path, overwrite: bool) -> Result<(File, Replacement), WriteError> {
        Self::open_new(target, overwrite, None)
    }

    /// The new file for `target`, which describes the file `described`, as
    /// [`Replacement::open()`] gives it. Where it replaces no file, it takes the group
    /// and the permissions that `described` has when it is placed, so that the caller
    /// places `described` first.
    pub fn open_beside(
        target: &Path,
        described: &Path,
        overwrite: bool,
    ) -> Result<(File, Replacement), WriteError> {
        Self::open_new(target, overwrite, Some(described.to_path_buf()))
    }

    fn open_new(
        target: &Path,
        overwrite: bool,
        beside: Option<PathBuf>,
    ) -> Result<(File, Replacement), WriteError> {
        check(&[target], overwrite)?;
        let held = resolved(target).map_err(|e| WriteError::io(target, &e))?;
        let name = held
            .file_name()
            .ok_or_else(|| WriteError::NotFile(target.to_path_buf()))?
            .to_string_lossy();
        let dir = directory(&held);
        let mut options = OpenOptions::new();
        options.write(true).create_new(true);
        #[cfg(unix)]
        if beside.is_some() || held.exists() {
            use std::os::unix::fs::OpenOptionsExt;
            options.mode(0o600);
        }
        let process = std::process::id();
        for k in 0..1000u32 {
            let p = dir.join(format!(".{name}.{process}.{k}.tmp"));
            match options.open(&p) {
                Ok(f) => {
                    return Ok((
                        f,
                        Replacement {
                            target: target.to_path_buf(),
                            new: Some(p),
                            overwrite,
                            beside,
                        },
                    ));
                }
                Err(e) if e.kind() == io::ErrorKind::AlreadyExists => continue,
                Err(e) => return Err(WriteError::Io(target.to_path_buf(), e.to_string())),
            }
        }
        Err(WriteError::Io(
            target.to_path_buf(),
            format!("1,000 files of the form `.{name}.{process}.<k>.tmp` exist in its directory"),
        ))
    }

    /// The path of the new file.
    pub fn path(&self) -> &Path {
        self.new.as_deref().expect("the new file")
    }

    /// The path of the new file, which the drop of `self` leaves: a host that
    /// writes the file through its own writer gives it to [`place()`] once
    /// written, and removes it where the write fails.
    pub fn into_path(mut self) -> PathBuf {
        self.new.take().expect("the new file")
    }

    /// Forces the data of the closed new file to the drive, where it
    /// replaces a target: a write of several files does so for each before it
    /// places the first, so that a full drive leaves every target as it was.
    pub fn flush(&self) -> Result<(), WriteError> {
        match self.overwrite {
            true => flush(self.path()).map_err(|e| WriteError::io(&self.target, &e)),
            false => Ok(()),
        }
    }

    /// Puts the new file in place of the target, as [`place()`] does, and
    /// gives its size in bytes. The caller writes and closes the file first.
    pub fn place(mut self) -> Result<u64, WriteError> {
        let new = self.new.take().expect("the new file");
        put_or_remove(&new, &self.target, self.overwrite, self.beside.as_deref())
    }
}

impl Drop for Replacement {
    fn drop(&mut self) {
        if let Some(p) = self.new.take() {
            let _ = fs::remove_file(p);
        }
    }
}

/// `(from, new) -> ()`: gives the file `new`, which exists, the contents of `from` without a
/// copy: the two share their blocks on the drive until one of them changes. `new` keeps its
/// permissions, and its time of change is that of this call.
///
/// APFS shares on macOS, and Btrfs and XFS on Linux. The error is that of a drive that does
/// not, of two drives, of another system, and of a build without the feature `resources`;
/// `new` is then as it was.
pub fn share(from: &Path, new: &Path) -> io::Result<()> {
    #[cfg(all(feature = "resources", target_os = "macos"))]
    {
        use std::os::unix::ffi::OsStrExt;
        let text = |p: &Path| std::ffi::CString::new(p.as_os_str().as_bytes());
        // The call makes its target, so a file beside `new` takes the contents first.
        let mut beside = new.as_os_str().to_owned();
        beside.push(".shared");
        let beside = PathBuf::from(beside);
        let (source, to) = (text(from)?, text(&beside)?);
        // SAFETY: both are strings that end in a null byte, and live during the call.
        if unsafe { libc::clonefile(source.as_ptr(), to.as_ptr(), 0) } != 0 {
            return Err(io::Error::last_os_error());
        }
        let placed = fs::metadata(new).and_then(|own| {
            fs::set_permissions(&beside, own.permissions())?;
            let file = OpenOptions::new().write(true).open(&beside)?;
            file.set_modified(std::time::SystemTime::now())?;
            fs::rename(&beside, new)
        });
        if placed.is_err() {
            let _ = fs::remove_file(&beside);
        }
        placed
    }
    #[cfg(all(feature = "resources", target_os = "linux"))]
    {
        use std::os::fd::AsRawFd;
        let (source, to) = (File::open(from)?, OpenOptions::new().write(true).open(new)?);
        // SAFETY: both descriptors are open during the call, which reads no memory.
        match unsafe { libc::ioctl(to.as_raw_fd(), libc::FICLONE, source.as_raw_fd()) } {
            0 => Ok(()),
            _ => Err(io::Error::last_os_error()),
        }
    }
    #[cfg(not(all(feature = "resources", any(target_os = "macos", target_os = "linux"))))]
    {
        let _ = (from, new);
        Err(io::ErrorKind::Unsupported.into())
    }
}

/// The message of the copy `path`, as the host names it, that takes `size` bytes of its own.
pub fn copy_message(path: &str, size: u64) -> Diagnostic {
    let size = crate::text::format_size(size);
    let text = format!(
        "`{path}` takes {size} of the drive, since its contents cannot be shared with the original."
    );
    Progress::FileCopied.record(text, None)
}

/// Puts the file `new`, written and closed, in place of `target`, and gives
/// its size in bytes: with `overwrite`, by a rename, which replaces a file at
/// `target`, after `new`'s data is forced to the drive (`flush()`), and
/// then the directory's entry; without it, by a link, which the file system
/// refuses where `target` exists ([`WriteError::Exists`]), then the removal of
/// `new`, with no flush. A file system without links takes the rename, after
/// a check that `target` does not exist. `new` is removed where the write
/// fails, a failed flush included, which leaves `target` as it was.
pub fn place(new: &Path, target: &Path, overwrite: bool) -> Result<u64, WriteError> {
    put_or_remove(new, target, overwrite, None)
}

/// Puts `new` in place of `target` ([`put()`]), or removes it where that fails.
fn put_or_remove(
    new: &Path,
    target: &Path,
    overwrite: bool,
    beside: Option<&Path>,
) -> Result<u64, WriteError> {
    let out = put(new, target, overwrite, beside);
    if out.is_err() {
        let _ = fs::remove_file(new);
    }
    out
}

/// Puts the file `new` in place of `target`, as [`place()`] states, with the
/// permissions of the file that it replaces, or else of the file `beside`.
fn put(
    new: &Path,
    target: &Path,
    overwrite: bool,
    beside: Option<&Path>,
) -> Result<u64, WriteError> {
    let refused = |e: io::Error| WriteError::io(target, &e);
    let open = || OpenOptions::new().write(true).open(new);
    let bytes = fs::metadata(new)
        .map_err(|e| WriteError::io(target, &e))?
        .len();
    if overwrite {
        let held = resolved(target).map_err(refused)?;
        let like = beside.filter(|_| !held.exists()).unwrap_or(&held);
        // One handle: a file that its owner may not write opens for no second one.
        let file = open().map_err(refused)?;
        take_permissions(&file, like).map_err(refused)?;
        sync(&file).map_err(refused)?;
        fs::rename(new, &held).map_err(refused)?;
        sync_entry(&held);
        return Ok(bytes);
    }
    if let Some(like) = beside {
        let taken = open().and_then(|file| take_permissions(&file, like));
        taken.map_err(refused)?;
    }
    match fs::hard_link(new, target) {
        Ok(()) => {
            let _ = fs::remove_file(new);
            Ok(bytes)
        }
        Err(e) if e.kind() == io::ErrorKind::AlreadyExists => Err(WriteError::io(target, &e)),
        Err(_) if target.symlink_metadata().is_ok() => {
            Err(WriteError::Exists(vec![target.to_path_buf()]))
        }
        Err(_) => {
            fs::rename(new, target).map_err(|e| WriteError::io(target, &e))?;
            Ok(bytes)
        }
    }
}

/// The directory of the file `path`.
fn directory(path: &Path) -> &Path {
    match path.parent() {
        Some(d) if !d.as_os_str().is_empty() => d,
        _ => Path::new("."),
    }
}

/// The file that `path` names: through each symbolic link, also to a file that does
/// not exist, or an error where the links do not end.
fn resolved(path: &Path) -> io::Result<PathBuf> {
    let mut at = path.to_path_buf();
    for _ in 0..40 {
        match at.symlink_metadata() {
            Ok(m) if m.file_type().is_symlink() => at = directory(&at).join(fs::read_link(&at)?),
            _ => return Ok(at),
        }
    }
    Err(io::Error::other("its symbolic links do not end at a file"))
}

/// Gives `file` the group and the permissions of the file `like`, where there is
/// one, on Unix; a group that it cannot take has no permission.
fn take_permissions(file: &File, like: &Path) -> io::Result<()> {
    #[cfg(unix)]
    if let Ok(like) = fs::metadata(like) {
        use std::os::unix::fs::{MetadataExt, PermissionsExt, fchown};
        let mut mode = like.mode() & 0o777;
        if file.metadata()?.gid() != like.gid() && fchown(file, None, Some(like.gid())).is_err() {
            mode &= 0o707;
        }
        file.set_permissions(fs::Permissions::from_mode(mode))?;
    }
    #[cfg(not(unix))]
    let _ = (file, like);
    Ok(())
}

/// Forces the data and the metadata of the file at `path` to the drive
/// ([`sync()`]), through a handle opened for writing, which Windows requires.
fn flush(path: &Path) -> io::Result<()> {
    sync(&OpenOptions::new().write(true).open(path)?)
}

/// Forces the data and the metadata of `file` to the drive: `fsync()` on Linux,
/// `F_FULLFSYNC` on macOS, which also flushes the drive's own cache, and
/// `FlushFileBuffers()` on Windows.
///
/// On macOS, a file system that does not support `F_FULLFSYNC`, as that of a
/// network drive can, gets `fsync()`, which leaves the data in the drive's own
/// cache. Any other error stands, since the data may not have been written.
pub fn sync(file: &File) -> io::Result<()> {
    let synced = file.sync_all();
    #[cfg(target_os = "macos")]
    return macos::or_fsync(synced, || macos::fsync(file));
    #[cfg(not(target_os = "macos"))]
    synced
}

#[cfg(target_os = "macos")]
mod macos {
    use std::ffi::c_int;
    use std::fs::File;
    use std::io;
    use std::os::fd::AsRawFd;

    /// The errors of `<sys/errno.h>` by which a file system states that it does
    /// not support `F_FULLFSYNC`: `EINVAL`, `ENOTTY`, and `ENOTSUP`.
    const NOT_SUPPORTED: [i32; 3] = [22, 25, 45];

    /// `full`, the result of `F_FULLFSYNC`, or that of `plain` where the file
    /// system does not support the first.
    pub(super) fn or_fsync(
        full: io::Result<()>,
        plain: impl FnOnce() -> io::Result<()>,
    ) -> io::Result<()> {
        let code = full.as_ref().err().and_then(io::Error::raw_os_error);
        match code.is_some_and(|c| NOT_SUPPORTED.contains(&c)) {
            true => plain(),
            false => full,
        }
    }

    /// `fsync()` of `file`, again where a signal interrupts it.
    pub(super) fn fsync(file: &File) -> io::Result<()> {
        unsafe extern "C" {
            fn fsync(file: c_int) -> c_int;
        }
        loop {
            // SAFETY: `file` holds its descriptor open during the call.
            if unsafe { fsync(file.as_raw_fd()) } == 0 {
                return Ok(());
            }
            let e = io::Error::last_os_error();
            if e.kind() != io::ErrorKind::Interrupted {
                return Err(e);
            }
        }
    }
}

/// Forces the entry of `target`, a file or a directory, in its directory to the
/// drive, after the call that placed it, on Unix. The entry stands by then, so the
/// write is done whatever the sync gives: a file system that refuses `fsync()` of a
/// directory, as some network file systems do, leaves the entry to its own
/// schedule. On Windows, `FlushFileBuffers()` takes no handle of a
/// directory, and NTFS journals the rename.
pub fn sync_entry(target: &Path) {
    let _ = flush_entry(target);
}

/// [`sync_entry()`], whose failure is the error, for a file on which a later step relies. A
/// file system that states that it does not support `fsync()` of a directory, by `EINVAL` or
/// `ENOTSUP`, is no failure; every other error stands, `EIO` among them.
pub fn flush_entry(target: &Path) -> io::Result<()> {
    #[cfg(unix)]
    return match sync(&File::open(directory(target))?) {
        Err(e)
            if matches!(
                e.kind(),
                io::ErrorKind::InvalidInput | io::ErrorKind::Unsupported
            ) =>
        {
            Ok(())
        }
        synced => synced,
    };
    #[cfg(not(unix))]
    {
        let _ = target;
        Ok(())
    }
}

/// A file that a write does not write: an error of state of the kind `file`.
/// Each file is named as the host's call gave it, such as `data/visits.csv`.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum NotWritten {
    /// Files that exist, which a write with `overwrite` set replaces
    /// (`file_exists`).
    Exists {
        /// The files.
        files: Vec<String>,
    },
    /// A directory that takes the place of no file and of no directory (`file_exists`). A
    /// write never replaces it, since that would delete what the user added.
    DirectoryExists {
        /// What stands there.
        directory: String,
    },
    /// A file whose name states a format that its contents are not in
    /// (`file_not_written`).
    Named {
        /// The file.
        file: String,
        /// The format of the name.
        named: String,
        /// The name of the format of the contents.
        found: String,
    },
    /// A file that is not written, and why (`file_not_written`).
    Failed {
        /// The file.
        file: String,
        /// Why it is not written, without a final period.
        why: String,
    },
}

impl NotWritten {
    /// The record of `e`, an error of a write, each path named as `label`
    /// names it.
    pub fn of(e: &WriteError, label: impl Fn(&Path) -> String) -> NotWritten {
        match e {
            WriteError::Exists(paths) => NotWritten::Exists {
                files: paths.iter().map(|p| label(p)).collect(),
            },
            WriteError::NotFile(p) => NotWritten::Failed {
                file: label(p),
                why: NOT_A_FILE.to_string(),
            },
            WriteError::Io(p, why) => NotWritten::Failed {
                file: label(p),
                why: why.clone(),
            },
        }
    }

    /// The record of `self` in the syntax `s`. Where the write placed the
    /// file of a table's cells, `cells`, before it failed to place its
    /// descriptor, the record's detail states that `cells` is written without
    /// its descriptor, so that the error does not hide the new file.
    pub fn record(&self, cells: Option<&str>, s: &dyn Syntax) -> Diagnostic {
        let mut d = Diagnostic::condition(self, s);
        d.detail = cells.map(|c| format!("  `{c}` is written, without its descriptor."));
        d
    }
}

/// The headline of the refusal of files that exist, each as a message names
/// it, such as `` `visits.csv` ``: `` `visits.csv` exists, and a write
/// without `overwrite` leaves it as it is. ``
pub fn exists_headline(named: &[String]) -> String {
    if named.len() == 1 {
        format!(
            "{} exists, and a write without `overwrite` leaves it as it is.",
            named[0]
        )
    } else {
        format!(
            "{} exist, and a write without `overwrite` leaves them as they are.",
            and_list(named)
        )
    }
}

/// The suggestion of the refusal of `n` files that exist: the argument
/// `overwrite` set in the call of the write, written in the syntax `s`, which
/// replaces them: "repeat the call with `overwrite = TRUE` to replace the file"
/// in R. The argument alone keeps the call's other arguments, such as
/// `compression`.
pub fn overwrite_suggestion(n: usize, s: &dyn Syntax) -> Suggestion {
    Suggestion::words(format!(
        "repeat the call with `{}` to replace the {}",
        s.argument(
            "overwrite",
            &crate::diagnostic::call::CallExpr::Logical(true)
        ),
        if n == 1 { "file" } else { "files" }
    ))
}

impl Condition for NotWritten {
    fn code(&self) -> String {
        match self {
            NotWritten::Exists { .. } | NotWritten::DirectoryExists { .. } => "file_exists",
            NotWritten::Named { .. } | NotWritten::Failed { .. } => "file_not_written",
        }
        .to_string()
    }
    fn kind(&self) -> StateKind {
        StateKind::File
    }
    fn severity(&self) -> Severity {
        Severity::Error
    }
    fn headline(&self, _s: &dyn Syntax) -> String {
        match self {
            NotWritten::Exists { files } => {
                exists_headline(&files.iter().map(|f| format!("`{f}`")).collect::<Vec<_>>())
            }
            NotWritten::DirectoryExists { directory } => {
                format!("`{directory}` exists, and a directory was not written in its place.")
            }
            NotWritten::Named { file, named, found } => format!(
                "`{file}` is not written: its name ends in the format `{named}`, and its contents are in the format `{found}`."
            ),
            NotWritten::Failed { file, why } => format!("`{file}` is not written: {why}."),
        }
    }
    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        match self {
            NotWritten::Exists { files } => vec![overwrite_suggestion(files.len(), s)],
            NotWritten::DirectoryExists { .. } => vec![Suggestion::words(format!(
                "write the directory under a new name; `{}` does not replace a directory either, since that would delete every file that you added to it",
                s.argument(
                    "overwrite",
                    &crate::diagnostic::call::CallExpr::Logical(true)
                )
            ))],
            NotWritten::Named { file, found, .. } => {
                let name = Path::new(file).with_extension(found);
                vec![Suggestion::words(format!(
                    "give the file a name that ends in its format, such as {}",
                    s.string(&name.to_string_lossy())
                ))]
            }
            NotWritten::Failed { .. } => Vec::new(),
        }
    }
}

/// The descriptor that a write of a table's cells writes with them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DescriptorWritten<'a> {
    /// The `.r8h` file beside the cells, as the host names it, and its size
    /// in bytes.
    File(&'a str, u64),
    /// The key `r8` of the Parquet file of the cells.
    Key,
}

/// The record `file_written` of the progress line of a write
/// ([`Progress::FileWritten`]), without a function: what the file holds, the
/// file as the host names it, its format, and its size
/// ([`crate::text::format_size`]), then the descriptor that the write writes
/// with a table's cells. A table, a value
/// that the host describes with rows and columns, is stated by them, and any
/// other value as [`Received::words`] states it: `Wrote 150 rows × 5 columns
/// to visits.csv (csv, 7.07 KiB).`, ``Wrote a value of `labkit::Fit` to
/// fit.r8d (r8d, 2.31 KiB).``, `Wrote a list of 3 elements to fit.rds (rds,
/// 120 B).`, `Wrote 150 rows × 5 columns to visits.csv (csv, 7.07 KiB), and
/// its descriptor to visits.csv.r8h (1.02 KiB).`, or `Wrote 150 rows × 5
/// columns to visits.parquet (parquet, 7.07 KiB), with its descriptor stored
/// in the file.`
pub fn write_message(
    label: &str,
    what: &Received,
    format: &str,
    bytes: u64,
    descriptor: Option<DescriptorWritten<'_>>,
    s: &dyn Syntax,
) -> Diagnostic {
    let held = match (what.object, what.rows, what.columns) {
        (Object::Value | Object::Table, Some(rows), Some(columns)) => format!(
            "{} × {}",
            pluralize(rows, "row", "rows"),
            pluralize(columns, "column", "columns")
        ),
        _ => what.words(s),
    };
    let size = crate::text::format_size(bytes);
    let beside = match descriptor {
        None => String::new(),
        Some(DescriptorWritten::File(d, n)) => format!(
            ", and its descriptor to {d} ({})",
            crate::text::format_size(n)
        ),
        Some(DescriptorWritten::Key) => ", with its descriptor stored in the file".to_string(),
    };
    let text = format!("Wrote {held} to {label} ({format}, {size}){beside}.");
    Progress::FileWritten.record(text, None)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::Diagnostic;
    use crate::problem::{Neutral, RSyntax};
    use std::io::Write;

    /// A new empty directory for one test.
    fn directory(name: &str) -> PathBuf {
        let d = std::env::temp_dir().join(format!("r8-file-{name}-{}", std::process::id()));
        let _ = fs::remove_dir_all(&d);
        fs::create_dir_all(&d).unwrap();
        d
    }

    fn entries(d: &Path) -> Vec<String> {
        let mut out: Vec<String> = fs::read_dir(d)
            .unwrap()
            .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
            .collect();
        out.sort();
        out
    }

    /// A file system that does not support `F_FULLFSYNC` gets `fsync()`; an error of the
    /// drive stands.
    #[cfg(target_os = "macos")]
    #[test]
    fn a_sync_falls_back_only_where_the_full_one_is_not_supported() {
        let given = |full: io::Result<()>| {
            let mut plain = false;
            let out = macos::or_fsync(full, || {
                plain = true;
                Ok(())
            });
            (plain, out.map_err(|e| e.raw_os_error()))
        };
        assert_eq!(given(Ok(())), (false, Ok(())));
        for unsupported in [22, 25, 45] {
            let e = io::Error::from_raw_os_error(unsupported);
            assert_eq!(given(Err(e)), (true, Ok(())), "{unsupported}");
        }
        // EIO, ENOSPC, EBADF, and EDQUOT.
        for failed in [5, 28, 9, 69] {
            let e = io::Error::from_raw_os_error(failed);
            assert_eq!(given(Err(e)), (false, Err(Some(failed))));
        }
        // An error of no code of the system.
        assert_eq!(given(Err(io::Error::other("no"))), (false, Err(None)));

        let d = directory("fsync");
        let path = d.join("x");
        fs::write(&path, "x").unwrap();
        assert!(macos::fsync(&File::open(&path).unwrap()).is_ok());
        assert!(sync(&File::open(&path).unwrap()).is_ok());
        fs::remove_dir_all(&d).unwrap();
    }

    /// The entry of a relative path without a directory stands in the working directory.
    #[test]
    fn a_name_alone_stands_in_the_working_directory() {
        assert_eq!(super::directory(Path::new("r8_runs")), Path::new("."));
        assert_eq!(super::directory(Path::new("a/r8_runs")), Path::new("a"));
    }

    /// A path whose backslashes were read as escapes is given with `/`, and another path has
    /// no suggestion.
    #[test]
    fn a_path_read_with_escapes_is_given_with_slashes() {
        let text = |path: &str| {
            let suggestion = escaped_path_suggestion(path, &RSyntax);
            suggestion.map(|x| x.text(&RSyntax))
        };
        assert_eq!(
            text("C:\new\table.csv").as_deref(),
            Some(
                "write the path with `/`, \"C:/new/table.csv\", since in a string `\\n` is a line \
                 break and `\\t` is a tab"
            )
        );
        assert_eq!(
            text("data\\runs\u{8}.csv").as_deref(),
            Some(
                "write the path with `/`, \"data/runs/b.csv\", since in a string `\\b` is a backspace"
            )
        );
        assert_eq!(text("C:\\labs.csv"), None);
        assert_eq!(text("labs.csv"), None);
    }

    #[test]
    fn a_write_places_its_new_file_and_leaves_no_other() {
        let d = directory("place");
        let target = d.join("a.txt");
        let (mut f, r) = Replacement::open(&target, false).unwrap();
        assert!(r.path().starts_with(&d));
        f.write_all(b"new").unwrap();
        drop(f);
        assert_eq!(r.place().unwrap(), 3);
        assert_eq!(fs::read(&target).unwrap(), b"new");
        assert_eq!(entries(&d), vec!["a.txt".to_string()]);
        fs::remove_dir_all(&d).unwrap();
    }

    #[test]
    fn a_target_that_exists_is_refused_without_overwrite_and_replaced_with_it() {
        let d = directory("exists");
        let target = d.join("a.txt");
        fs::write(&target, b"before").unwrap();
        assert_eq!(
            Replacement::open(&target, false).unwrap_err(),
            WriteError::Exists(vec![target.clone()])
        );
        assert_eq!(fs::read(&target).unwrap(), b"before");
        let (mut f, r) = Replacement::open(&target, true).unwrap();
        f.write_all(b"after").unwrap();
        drop(f);
        assert_eq!(r.place().unwrap(), 5);
        assert_eq!(fs::read(&target).unwrap(), b"after");
        assert_eq!(entries(&d), vec!["a.txt".to_string()]);
        fs::remove_dir_all(&d).unwrap();
    }

    /// An overwrite flushes its new file through a handle opened for writing
    /// before the rename: a new file that refuses the flush, here one without
    /// write permission, is removed and leaves the target as it was.
    #[cfg(unix)]
    #[test]
    fn an_overwrite_whose_new_file_is_not_flushed_leaves_the_target() {
        use std::os::unix::fs::PermissionsExt;
        let d = directory("flush");
        let target = d.join("a.txt");
        fs::write(&target, b"before").unwrap();
        let (f, r) = Replacement::open(&target, true).unwrap();
        drop(f);
        let new = r.into_path();
        fs::write(&new, b"after").unwrap();
        fs::set_permissions(&new, fs::Permissions::from_mode(0o444)).unwrap();
        assert!(matches!(
            place(&new, &target, true),
            Err(WriteError::Io(p, _)) if p == target
        ));
        assert_eq!(fs::read(&target).unwrap(), b"before");
        assert_eq!(entries(&d), vec!["a.txt".to_string()]);
        // Without overwrite, the write flushes nothing: a link places the file.
        let other = d.join("b.txt");
        let (f, r) = Replacement::open(&other, false).unwrap();
        drop(f);
        let new = r.into_path();
        fs::write(&new, b"new").unwrap();
        fs::set_permissions(&new, fs::Permissions::from_mode(0o444)).unwrap();
        assert_eq!(place(&new, &other, false).unwrap(), 3);
        assert_eq!(fs::read(&other).unwrap(), b"new");
        fs::set_permissions(&other, fs::Permissions::from_mode(0o644)).unwrap();
        fs::remove_dir_all(&d).unwrap();
    }

    /// The new file is readable by its owner alone while it is written, and has the
    /// permissions of the file that it replaces once placed.
    #[cfg(unix)]
    #[test]
    fn a_file_that_replaces_another_keeps_its_permissions() {
        use std::os::unix::fs::{MetadataExt, PermissionsExt};
        let d = directory("mode");
        let target = d.join("a.txt");
        let mode = |p: &Path| fs::metadata(p).unwrap().mode() & 0o777;
        for held in [0o600, 0o640, 0o664, 0o444] {
            fs::write(&target, b"before").unwrap();
            fs::set_permissions(&target, fs::Permissions::from_mode(held)).unwrap();
            let group = fs::metadata(&target).unwrap().gid();
            let (mut f, r) = Replacement::open(&target, true).unwrap();
            assert_eq!(mode(r.path()), 0o600);
            f.write_all(b"after").unwrap();
            drop(f);
            r.flush().unwrap();
            r.place().unwrap();
            assert_eq!(mode(&target), held, "{held:o}");
            assert_eq!(fs::metadata(&target).unwrap().gid(), group);
            assert_eq!(fs::read(&target).unwrap(), b"after");
            fs::remove_file(&target).unwrap();
        }
        // A file that replaces none has the permissions of any new file.
        let plain = d.join("plain.txt");
        fs::write(&plain, b"").unwrap();
        for overwrite in [false, true] {
            let new = d.join(format!("{overwrite}.txt"));
            Replacement::open(&new, overwrite)
                .unwrap()
                .1
                .place()
                .unwrap();
            assert_eq!(mode(&new), mode(&plain));
        }
        fs::remove_dir_all(&d).unwrap();
    }

    /// A new file beside another takes the other's permissions, and one that replaces a
    /// file keeps that file's.
    #[cfg(unix)]
    #[test]
    fn a_file_that_describes_another_admits_the_same_readers() {
        use std::os::unix::fs::PermissionsExt;
        let d = directory("beside");
        let (table, beside) = (d.join("a.csv"), d.join("a.csv.r8h"));
        let mode = |p: &Path| fs::metadata(p).unwrap().permissions().mode() & 0o777;
        let set = |p: &Path, m| fs::set_permissions(p, fs::Permissions::from_mode(m)).unwrap();
        fs::write(&table, b"").unwrap();
        for (held, overwrite) in [(0o600, false), (0o600, true), (0o640, false), (0o644, true)] {
            set(&table, held);
            let (_, r) = Replacement::open_beside(&beside, &table, overwrite).unwrap();
            assert_eq!(mode(r.path()), 0o600);
            r.place().unwrap();
            assert_eq!(mode(&beside), held, "{held:o} {overwrite}");
            fs::remove_file(&beside).unwrap();
        }
        fs::write(&beside, b"").unwrap();
        set(&beside, 0o600);
        let (_, r) = Replacement::open_beside(&beside, &table, true).unwrap();
        r.place().unwrap();
        assert_eq!((mode(&table), mode(&beside)), (0o644, 0o600));
        fs::remove_dir_all(&d).unwrap();
    }

    #[cfg(unix)]
    #[test]
    fn a_write_to_a_link_replaces_the_file_that_the_link_names() {
        use std::os::unix::fs::symlink;
        let d = directory("link");
        let held = d.join("data");
        fs::create_dir(&held).unwrap();
        fs::write(held.join("a.txt"), b"before").unwrap();
        symlink("data/a.txt", d.join("one")).unwrap();
        symlink("one", d.join("two")).unwrap();
        symlink("data/new.txt", d.join("none")).unwrap();
        symlink("loop", d.join("loop")).unwrap();
        let write = |link: &str| {
            let (mut f, r) = Replacement::open(&d.join(link), true)?;
            assert_eq!(r.path().parent(), Some(&*held));
            f.write_all(link.as_bytes()).unwrap();
            r.place()
        };
        for (link, file) in [("one", "a.txt"), ("two", "a.txt"), ("none", "new.txt")] {
            write(link).unwrap();
            assert!(d.join(link).is_symlink());
            assert_eq!(fs::read(held.join(file)).unwrap(), link.as_bytes());
        }
        assert!(matches!(write("loop"), Err(WriteError::Io(p, _)) if p == d.join("loop")));
        // Without `overwrite`, a link is a file that exists.
        let link = d.join("one");
        let refused = Replacement::open(&link, false).unwrap_err();
        assert_eq!(refused, WriteError::Exists(vec![link]));
        assert_eq!(entries(&held), ["a.txt", "new.txt"]);
        fs::remove_dir_all(&d).unwrap();
    }

    #[test]
    fn a_file_that_appears_during_a_write_without_overwrite_stays() {
        let d = directory("appears");
        let target = d.join("a.txt");
        let (mut f, r) = Replacement::open(&target, false).unwrap();
        f.write_all(b"new").unwrap();
        drop(f);
        fs::write(&target, b"other").unwrap();
        assert_eq!(
            r.place().unwrap_err(),
            WriteError::Exists(vec![target.clone()])
        );
        assert_eq!(fs::read(&target).unwrap(), b"other");
        assert_eq!(entries(&d), vec!["a.txt".to_string()]);
        fs::remove_dir_all(&d).unwrap();
    }

    #[test]
    fn a_write_that_ends_before_its_place_removes_its_new_file() {
        let d = directory("drop");
        let target = d.join("a.txt");
        fs::write(&target, b"before").unwrap();
        let (mut f, r) = Replacement::open(&target, true).unwrap();
        f.write_all(b"half").unwrap();
        drop(f);
        drop(r);
        assert_eq!(fs::read(&target).unwrap(), b"before");
        assert_eq!(entries(&d), vec!["a.txt".to_string()]);
        // A host's own writer: the path stays until it is placed.
        let (f, r) = Replacement::open(&target, true).unwrap();
        drop(f);
        let new = r.into_path();
        assert!(new.exists());
        fs::write(&new, b"host").unwrap();
        assert_eq!(place(&new, &target, true).unwrap(), 4);
        assert!(!new.exists());
        assert_eq!(fs::read(&target).unwrap(), b"host");
        fs::remove_dir_all(&d).unwrap();
    }

    #[test]
    fn the_check_names_every_target_that_exists() {
        let d = directory("check");
        let a = d.join("a.csv");
        let b = d.join("a.csv.r8h");
        fs::write(&a, b"").unwrap();
        fs::write(&b, b"").unwrap();
        assert_eq!(
            check(&[&a, &b], false).unwrap_err(),
            WriteError::Exists(vec![a.clone(), b.clone()])
        );
        assert!(check(&[&a, &b], true).is_ok());
        assert_eq!(
            check(&[&d], true).unwrap_err(),
            WriteError::NotFile(d.clone())
        );
        let missing = d.join("none").join("a.csv");
        assert!(matches!(
            Replacement::open(&missing, false).unwrap_err(),
            WriteError::Io(..)
        ));
        fs::remove_dir_all(&d).unwrap();
    }

    #[test]
    fn the_refusal_of_a_file_that_exists_suggests_overwrite() {
        let e = WriteError::Exists(vec![PathBuf::from("/d/visits.csv")]);
        let label = |p: &Path| p.display().to_string();
        let d = Diagnostic::condition(&NotWritten::of(&e, label), &RSyntax);
        assert_eq!(d.code, "file_exists");
        assert_eq!(d.kind, crate::diagnostic::Kind::File);
        assert!(crate::diagnostic::catalog::record_entry(&d.code).is_some());
        assert_eq!(
            d.render(&RSyntax),
            "`/d/visits.csv` exists, and a write without `overwrite` leaves it as it is. [file_exists]\n  \
             Suggestion: repeat the call with `overwrite = TRUE` to replace the file"
        );
        let two = NotWritten::Exists {
            files: vec!["a.csv".into(), "a.csv.r8h".into()],
        };
        assert_eq!(
            Diagnostic::condition(&two, &Neutral).render(&Neutral),
            "`a.csv` and `a.csv.r8h` exist, and a write without `overwrite` leaves them as they are. [file_exists]\n  \
             Suggestion: repeat the call with `overwrite = true` to replace the files"
        );
    }

    #[test]
    fn a_file_that_is_not_written_is_named_as_the_call_gave_it() {
        let failed = NotWritten::of(
            &WriteError::Io(
                PathBuf::from("out/a.rds"),
                "No such file or directory".into(),
            ),
            |p: &Path| p.display().to_string(),
        );
        let d = Diagnostic::condition(&failed, &RSyntax);
        assert_eq!(d.code, "file_not_written");
        assert!(crate::diagnostic::catalog::record_entry(&d.code).is_some());
        assert_eq!(
            d.headline,
            "`out/a.rds` is not written: No such file or directory."
        );
        assert!(d.suggestions.is_empty());
        let directory = NotWritten::of(&WriteError::NotFile(PathBuf::from("out")), |p: &Path| {
            p.display().to_string()
        });
        assert_eq!(
            Diagnostic::condition(&directory, &RSyntax).headline,
            format!("`out` is not written: {NOT_A_FILE}.")
        );
    }

    #[test]
    fn a_descriptor_not_placed_after_its_cells_states_the_cells_written() {
        let failed = NotWritten::Failed {
            file: "data/visits.csv.r8h".into(),
            why: "Permission denied".into(),
        };
        assert_eq!(
            failed
                .record(Some("data/visits.csv"), &RSyntax)
                .render(&RSyntax),
            "`data/visits.csv.r8h` is not written: Permission denied. [file_not_written]\n  \
             `data/visits.csv` is written, without its descriptor."
        );
        let appeared = NotWritten::Exists {
            files: vec!["v.csv.r8h".into()],
        };
        let d = appeared.record(Some("v.csv"), &RSyntax);
        assert_eq!(d.code, "file_exists");
        assert_eq!(
            d.detail.as_deref(),
            Some("  `v.csv` is written, without its descriptor.")
        );
        assert_eq!(failed.record(None, &RSyntax).detail, None);
    }

    #[test]
    fn the_message_of_a_write_states_what_the_file_holds_its_format_and_its_size() {
        let s = RSyntax;
        let table = Received {
            rows: Some(150),
            columns: Some(5),
            ..Received::of(Object::Table)
        };
        assert_eq!(
            write_message("visits.csv", &table, "csv", 7240, None, &s).headline,
            "Wrote 150 rows × 5 columns to visits.csv (csv, 7.07 KiB)."
        );
        let one = Received {
            class: Some("R8::Raven".into()),
            rows: Some(1),
            columns: Some(1),
            ..Received::of(Object::Value)
        };
        assert_eq!(
            write_message("x.r8d", &one, "r8d", 120, None, &s).headline,
            "Wrote 1 row × 1 column to x.r8d (r8d, 120 B)."
        );
        let fit = Received {
            class: Some("labkit::Fit".into()),
            ..Received::of(Object::Value)
        };
        assert_eq!(
            write_message("fit.r8d", &fit, "r8d", 2365, None, &s).headline,
            "Wrote a value of `labkit::Fit` to fit.r8d (r8d, 2.31 KiB)."
        );
        let list = Received {
            length: Some(3),
            ..Received::of(Object::List)
        };
        assert_eq!(
            write_message("fit.rds", &list, "rds", 120, None, &s).headline,
            "Wrote a list of 3 elements to fit.rds (rds, 120 B)."
        );
        assert_eq!(
            write_message(
                "visits.csv",
                &table,
                "csv",
                7240,
                Some(DescriptorWritten::File("visits.csv.r8h", 1045)),
                &s
            )
            .headline,
            "Wrote 150 rows × 5 columns to visits.csv (csv, 7.07 KiB), and its descriptor to visits.csv.r8h (1.02 KiB)."
        );
        assert_eq!(
            write_message(
                "visits.parquet",
                &table,
                "parquet",
                7240,
                Some(DescriptorWritten::Key),
                &s
            )
            .headline,
            "Wrote 150 rows × 5 columns to visits.parquet (parquet, 7.07 KiB), with its descriptor stored in the file."
        );
    }
}
