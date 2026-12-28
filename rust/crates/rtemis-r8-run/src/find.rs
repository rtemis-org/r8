//! The file of a program, by the name that a terminal finds it by.

use std::ffi::OsStr;
use std::path::{Path, PathBuf};

use rtemis_r8::name::nearest;

/// Why no program has a name.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum NotFound {
    /// No folder of `PATH` holds the name, and no file stands at a name that is a path.
    Absent {
        /// The program of `PATH` with the nearest name.
        nearest: Option<String>,
    },
    /// The first file of the name, which the user may not execute.
    NotExecutable(PathBuf),
}

/// `(name, folders) -> file`: the program that a terminal finds by `name`, where
/// `folders` is the value of `PATH`.
///
/// - The first folder that holds an executable file of the name decides. A relative
///   folder, and an empty one, which is the working folder, count from `directory`.
/// - A name with a `/` is the path of the program itself, from `directory` where it is
///   relative.
/// - The path of the result is absolute where `directory` is, and a link on it stays as it
///   is: a program can read from its own name what it does.
pub fn find(name: &str, folders: &OsStr, directory: &Path) -> Result<PathBuf, NotFound> {
    let mut refused = None;
    let mut check = |path: PathBuf| {
        if !path.is_file() {
            return None;
        }
        if is_executable(&path) {
            return Some(path);
        }
        refused.get_or_insert(path);
        None
    };
    let found = match name.contains('/') {
        true => check(directory.join(name)),
        false if name.is_empty() => None,
        false => std::env::split_paths(folders).find_map(|f| check(directory.join(f).join(name))),
    };
    found.ok_or_else(|| match refused {
        Some(path) => NotFound::NotExecutable(path),
        None if name.contains('/') => NotFound::Absent { nearest: None },
        None => NotFound::Absent {
            nearest: nearest_program(name, folders, directory),
        },
    })
}

/// The name nearest to `name` among the programs in `folders`.
fn nearest_program(name: &str, folders: &OsStr, directory: &Path) -> Option<String> {
    let mut names = Vec::new();
    for folder in std::env::split_paths(folders) {
        let folder = directory.join(folder);
        let files = std::fs::read_dir(&folder).into_iter().flatten().flatten();
        names.extend(files.filter_map(|f| f.file_name().into_string().ok()));
    }
    // One order, whatever that of the folder.
    names.sort_unstable();
    names.dedup();
    let is_program = |n: &&str| find(n, folders, directory).is_ok();
    // A file that is no program gives its place to the next nearest name.
    let mut names: Vec<&str> = names.iter().map(String::as_str).collect();
    while let Some(near) = nearest(name, names.iter().copied()) {
        if is_program(&near) {
            return Some(near.to_string());
        }
        names.retain(|n| *n != near);
    }
    None
}

#[cfg(unix)]
fn is_executable(path: &Path) -> bool {
    use std::os::unix::fs::PermissionsExt;
    path.metadata()
        .is_ok_and(|m| m.permissions().mode() & 0o111 != 0)
}

#[cfg(not(unix))]
fn is_executable(_: &Path) -> bool {
    true
}
