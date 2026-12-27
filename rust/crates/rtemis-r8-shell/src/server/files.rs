//! The columns of the files that a script or a typed line names, read beside the answers
//! to the editor and beside the prompt.
//!
//! Each read runs in a thread of its own, and no answer waits for one: a file that is
//! not read yet has no columns, and the errors are sent again when it has. The names
//! and the types of the columns stay in memory, and no cell does.

use std::path::{Path, PathBuf};
use std::sync::mpsc;
use std::sync::{Arc, Mutex, MutexGuard, PoisonError};
use std::time::{Duration, Instant, SystemTime};

use crate::{FileColumns, FileRead, KnownFiles, Table, files_beside};
use gen_lsp_types::Uri;

/// The bytes of a CSV or TSV file that are read.
pub const START: usize = 64 * 1024;

/// The reads that run at once.
const READS: usize = 4;

/// The files whose columns are kept.
const FILES: usize = 256;

/// The time after which a read counts as stuck, as one of a disk that does not answer:
/// another takes its place, and its file has no columns.
const LIMIT: Duration = Duration::from_secs(10);

/// The time for which the columns of a file hold without a look at its time and size.
const FRESH: Duration = Duration::from_secs(2);

/// The time that a completion waits for the names in a folder.
const PATIENCE: Duration = Duration::from_millis(100);

/// `read -> whether it started`: runs `read` in a thread, or at once in a browser, where the
/// module has one thread and the files are in its memory.
fn beside(read: impl FnOnce() + Send + 'static) -> bool {
    if cfg!(target_os = "emscripten") {
        read();
        return true;
    }
    std::thread::Builder::new().spawn(read).is_ok()
}

/// What the server has read, which its threads share.
#[derive(Debug, Clone, Default)]
pub struct Reads(Arc<Mutex<State>>);

#[derive(Debug, Default)]
struct State {
    known: Vec<Known>,
    /// The start of each read that runs, by its number.
    running: Vec<(u64, Instant)>,
    /// The number of the next read.
    next: u64,
    /// Whether a file waits for a read to end.
    is_waiting: bool,
    /// Whether the columns of a file differ from those that the last errors read.
    is_changed: bool,
}

/// What is known of the columns of one read.
#[derive(Debug)]
struct Known {
    read: FileRead,
    columns: Option<FileColumns>,
    /// The time and the size of each of its files, `None` before the first read.
    stamp: Option<Stamp>,
    looked: Instant,
    /// Whether a read of it runs, or is stuck.
    is_read: bool,
}

type Stamp = Vec<Option<(Option<SystemTime>, u64)>>;

fn stamp(read: &FileRead) -> Stamp {
    let of = |path: &Path| {
        let of = path.metadata().ok()?;
        Some((of.modified().ok(), of.len()))
    };
    read.files().map(of).collect()
}

impl Reads {
    fn state(&self) -> MutexGuard<'_, State> {
        // A thread that failed has left the state whole.
        self.0.lock().unwrap_or_else(PoisonError::into_inner)
    }

    /// The files of the scripts whose paths begin in `folder`.
    pub fn in_folder(&self, folder: PathBuf) -> Arc<dyn KnownFiles> {
        let reads = self.clone();
        Arc::new(Files { folder, reads })
    }

    /// Whether the errors can change without a message of the editor.
    pub fn is_busy(&self) -> bool {
        let state = self.state();
        !state.running.is_empty() || state.is_changed
    }

    /// Whether a file is being read.
    pub fn is_reading(&self) -> bool {
        !self.state().running.is_empty()
    }

    /// Whether the columns of a file have changed since the last call.
    pub fn take_change(&self) -> bool {
        let mut state = self.state();
        state.drop_stuck();
        std::mem::take(&mut state.is_changed)
    }

    fn columns(&self, read: &FileRead) -> Option<FileColumns> {
        let mut state = self.state();
        state.drop_stuck();
        let is_full = state.running.len() >= READS;
        let place = state.known.iter().position(|k| k.read == *read);
        let place = match place {
            Some(place) => {
                let k = &state.known[place];
                if k.is_read || k.looked.elapsed() < FRESH || is_full {
                    return k.columns.clone();
                }
                place
            }
            None if is_full => {
                state.is_waiting = true;
                return None;
            }
            None => {
                // A path that is being typed is another file at each letter. A script
                // of more files than are kept reads none of them twice in a row.
                if state.known.len() >= FILES {
                    let is_old = |k: &Known| !k.is_read && k.looked.elapsed() > LIMIT;
                    let old = state.known.iter().position(is_old)?;
                    state.known.remove(old);
                }
                state.known.push(Known {
                    read: read.clone(),
                    columns: None,
                    stamp: None,
                    looked: Instant::now(),
                    is_read: false,
                });
                state.known.len() - 1
            }
        };
        let number = state.next;
        state.next += 1;
        state.running.push((number, Instant::now()));
        let known = &mut state.known[place];
        known.is_read = true;
        let (before, columns) = (known.stamp.clone(), known.columns.clone());
        drop(state);
        let (reads, of) = (self.clone(), read.clone());
        let started = beside(move || {
            // A file that r8 fails on by a fault of its own has no columns.
            let found = std::panic::catch_unwind(|| {
                let now = stamp(&of);
                let is_new = before.as_ref() != Some(&now);
                (is_new.then(|| of.columns(START)), Some(now))
            });
            let (found, now) = found.unwrap_or((Some(None), None));
            reads.state().end(number, &of, found, now);
        });
        if !started {
            self.state().end(number, read, None, None);
        }
        columns
    }
}

impl State {
    /// Takes the place of each read that is stuck.
    fn drop_stuck(&mut self) {
        let before = self.running.len();
        self.running.retain(|(_, start)| start.elapsed() < LIMIT);
        self.freed(before);
    }

    /// Asks for the errors again where a file waited for one of the `before` reads.
    fn freed(&mut self, before: usize) {
        if self.running.len() < before && std::mem::take(&mut self.is_waiting) {
            self.is_changed = true;
        }
    }

    /// Takes the end of the read `number`: the columns where the file was read again, and
    /// the times of its files.
    fn end(
        &mut self,
        number: u64,
        read: &FileRead,
        found: Option<Option<FileColumns>>,
        now: Option<Stamp>,
    ) {
        let before = self.running.len();
        self.running.retain(|(n, _)| *n != number);
        self.freed(before);
        let Some(k) = self.known.iter_mut().find(|k| k.read == *read) else {
            return;
        };
        (k.is_read, k.looked, k.stamp) = (false, Instant::now(), now);
        if let Some(columns) = found {
            let is_same = match (&k.columns, &columns) {
                (Some(a), Some(b)) => {
                    a.is_guessed == b.is_guessed && has_columns_of(&a.table, &b.table)
                }
                (None, None) => true,
                _ => false,
            };
            k.columns = columns;
            self.is_changed |= !is_same;
        }
    }
}

/// Whether two tables have the same columns, of the same types.
fn has_columns_of(a: &Table, b: &Table) -> bool {
    a.names().iter().eq(b.names().iter())
        && a.type_name() == b.type_name()
        && (a.columns().iter().map(|c| (c.kind(), c.stored_type())))
            .eq(b.columns().iter().map(|c| (c.kind(), c.stored_type())))
}

/// The files whose paths begin in one folder.
#[derive(Debug)]
struct Files {
    folder: PathBuf,
    reads: Reads,
}

impl KnownFiles for Files {
    fn folder(&self) -> &Path {
        &self.folder
    }

    fn columns(&self, read: &FileRead) -> Option<FileColumns> {
        self.reads.columns(read)
    }

    fn beside(&self, typed: &str, function: &str) -> Vec<String> {
        let (folder, typed) = (self.folder.clone(), typed.to_string());
        let (function, (sender, receiver)) = (function.to_string(), mpsc::channel());
        let started = beside(move || {
            // The completion may have stopped waiting.
            let _ = sender.send(files_beside(&folder, &typed, &function));
        });
        match started {
            true => receiver.recv_timeout(PATIENCE).unwrap_or_default(),
            false => Vec::new(),
        }
    }
}

/// The path of the file or the folder `uri`, `None` for one that is on no disk of this
/// machine, such as `untitled:1` and `file://host/a.r8`.
pub fn path_of(uri: &Uri) -> Option<PathBuf> {
    let mut rest = uri.0.strip_prefix("file://")?.bytes();
    let mut bytes = Vec::with_capacity(rest.len());
    while let Some(b) = rest.next() {
        if b != b'%' {
            bytes.push(b);
            continue;
        }
        let mut digit = || char::from(rest.next()?).to_digit(16);
        bytes.push((digit()? * 16 + digit()?) as u8);
    }
    let path = String::from_utf8(bytes).ok()?;
    if !path.starts_with('/') {
        return None;
    }
    match path.as_bytes() {
        // `/c:/labs`, a drive of Windows.
        [b'/', _, b':', ..] if cfg!(windows) => Some(path[1..].into()),
        _ => Some(path.into()),
    }
}
