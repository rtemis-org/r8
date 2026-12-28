//! The value of a directory: its entries, and the digest that they give.

use std::borrow::Cow;
use std::hash::{Hash, Hasher};

use unicode_normalization::{IsNormalized, UnicodeNormalization, is_nfc_quick};

use super::{FileProblem, not_a_file};
use crate::access::Form;
use crate::identity::{Digest, Digester};
use crate::ir::FieldType;
use crate::problem::Problem;
use crate::rules::Shown;

/// The first bytes that the digest of a directory reads, which state the form of the rest.
const FORM: &[u8] = b"R8F1";

/// An entry of a directory.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DirectoryEntry {
    /// A file.
    File {
        /// The SHA-256 of its contents.
        digest: Digest,
        /// The size of its contents, in bytes.
        size: u64,
    },
    /// A directory, whose own entries stand beside it in the list.
    Directory,
}

/// Why a list of entries is that of no directory.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DirectoryFault {
    /// A path that is not one of names with `/` between them.
    Path(Box<str>),
    /// Two paths that are one text in the normalization form C of Unicode.
    Repeated(Box<str>, Box<str>),
    /// An entry whose directory is no entry, or is a file.
    Parent(Box<str>),
}

/// A directory as a value: its name, its path, and every file and directory in it, at any
/// depth, each by its path relative to the directory.
///
/// Two values are equal, and have one hash, where their digests are equal. The digest reads
/// the relative path of each entry and the contents of each file, and no name or path of the
/// directory itself.
#[derive(Debug, Clone)]
pub struct OwnedDirectory {
    basename: Box<str>,
    path: Option<Box<str>>,
    digest: Digest,
    entries: Box<[(Box<str>, DirectoryEntry)]>,
}

impl PartialEq for OwnedDirectory {
    fn eq(&self, other: &OwnedDirectory) -> bool {
        self.digest == other.digest
    }
}

impl Eq for OwnedDirectory {}

impl Hash for OwnedDirectory {
    fn hash<H: Hasher>(&self, h: &mut H) {
        self.digest.hash(h);
    }
}

/// `path` in the normalization form C of Unicode, in which paths compare.
pub(super) fn composed(path: &str) -> Cow<'_, str> {
    match is_nfc_quick(path.chars()) {
        IsNormalized::Yes => Cow::Borrowed(path),
        _ => Cow::Owned(path.nfc().collect()),
    }
}

/// Whether `path` is one of names with `/` between them, none empty, `.`, or `..`: a path
/// that stays inside its directory. A name on Linux can hold every other character.
pub(crate) fn is_entry_path(path: &str) -> bool {
    path.split('/').all(|n| !matches!(n, "" | "." | "..")) && !path.contains('\0')
}

impl OwnedDirectory {
    /// `(name, path, entries) -> directory`: the value of a directory.
    ///
    /// `path` is absolute, and absent for a value of another machine. `entries` holds each
    /// file and each directory below it, an empty one included, by its relative path with
    /// `/` between the names. The value keeps each path as it is given, in the order of the
    /// UTF-8 bytes of its normalization form C.
    pub fn new(
        basename: Box<str>,
        path: Option<Box<str>>,
        entries: Vec<(Box<str>, DirectoryEntry)>,
    ) -> Result<OwnedDirectory, DirectoryFault> {
        if let Some((p, _)) = entries.iter().find(|(p, _)| !is_entry_path(p)) {
            return Err(DirectoryFault::Path(p.clone()));
        }
        let keyed = entries.iter().map(|(p, e)| (composed(p), p, *e));
        let mut keyed: Vec<_> = keyed.collect();
        keyed.sort_unstable_by(|a, b| a.0.cmp(&b.0));
        if let Some(w) = keyed.windows(2).find(|w| w[0].0 == w[1].0) {
            return Err(DirectoryFault::Repeated(w[0].1.clone(), w[1].1.clone()));
        }
        let is_directory = |parent: &str| {
            let at = keyed.binary_search_by(|(k, ..)| (**k).cmp(parent));
            at.is_ok_and(|i| keyed[i].2 == DirectoryEntry::Directory)
        };
        let mut digest = Digester::default();
        digest.update(FORM);
        digest.update(&(keyed.len() as u64).to_le_bytes());
        for (key, path, entry) in &keyed {
            if key.rsplit_once('/').is_some_and(|(p, _)| !is_directory(p)) {
                return Err(DirectoryFault::Parent((*path).clone()));
            }
            digest.update(&(key.len() as u64).to_le_bytes());
            digest.update(key.as_bytes());
            match entry {
                DirectoryEntry::File { digest: of, .. } => {
                    digest.update(&[0]);
                    digest.update(of.bytes());
                }
                DirectoryEntry::Directory => digest.update(&[1]),
            }
        }
        let sorted = keyed.iter().map(|(_, p, e)| ((*p).clone(), *e));
        Ok(OwnedDirectory {
            basename,
            path,
            digest: digest.finish(),
            entries: sorted.collect(),
        })
    }

    /// The name without its folder, as the user gave it: a link keeps its own.
    pub fn basename(&self) -> &str {
        &self.basename
    }

    /// The absolute path; `None` for a value of another machine.
    pub fn path(&self) -> Option<&str> {
        self.path.as_deref()
    }

    /// The SHA-256 of `R8F1`, the number of entries (`u64`), and each entry: its path in
    /// the normalization form C of Unicode (its length as a `u64`, and its UTF-8 bytes),
    /// then 0 and the SHA-256 of its contents for a file, and 1 for a directory.
    pub fn digest(&self) -> Digest {
        self.digest
    }

    /// Each entry with its relative path, in the order of the UTF-8 bytes of the paths in
    /// the normalization form C of Unicode.
    pub fn entries(&self) -> &[(Box<str>, DirectoryEntry)] {
        &self.entries
    }

    /// The number of files at every depth, and the sum of their sizes in bytes.
    pub fn files(&self) -> (u64, u64) {
        let sizes = self.entries.iter().filter_map(|(_, e)| match e {
            DirectoryEntry::File { size, .. } => Some(*size),
            DirectoryEntry::Directory => None,
        });
        sizes.fold((0, 0), |(n, sum), size| (n + 1, size.saturating_add(sum)))
    }

    /// Whether the directory holds an entry of the path `path`, in any normalization form.
    fn holds(&self, path: &str) -> bool {
        let key = composed(path);
        let at = (self.entries).binary_search_by(|(p, _)| composed(p).cmp(&key));
        at.is_ok()
    }

    /// `(directory, type) -> refusal`: why the directory is no value of `ty`, a
    /// `type_directory()`: `directory_entry_missing`, a path of `must_contain` that it does
    /// not hold. The entries were read when the value was made, and no drive is read here.
    pub(crate) fn fault(&self, ty: &FieldType) -> Option<Form> {
        let FieldType::Directory { must_contain } = ty else {
            return Some(not_a_file(ty, None, Shown::Kind("a directory".into())));
        };
        let missing = must_contain.iter().filter(|p| !self.holds(p));
        let missing: Vec<String> = missing.map(|p| p.to_string()).collect();
        let them = match missing.len() {
            0 => return None,
            1 => "it",
            _ => "them",
        };
        Some(Form::problem(
            "directory_entry_missing",
            Problem::File(Box::new(FileProblem::Entries(missing))),
            Some(Shown::Kind(format!("`{}` without {them}", self.basename))),
        ))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::R8Syntax;

    fn file(text: &str) -> DirectoryEntry {
        DirectoryEntry::File {
            digest: Digest::of(text.as_bytes()),
            size: text.len() as u64,
        }
    }

    fn made(entries: &[(&str, DirectoryEntry)]) -> Result<OwnedDirectory, DirectoryFault> {
        let entries = entries.iter().map(|(p, e)| ((*p).into(), *e));
        OwnedDirectory::new("run".into(), None, entries.collect())
    }

    #[test]
    fn the_digest_reads_each_path_and_the_contents() {
        let d = DirectoryEntry::Directory;
        let x = made(&[("logs", d), ("logs/a", file("a")), ("b", file("b"))]).unwrap();
        let mut bytes = b"R8F1".to_vec();
        let mut put = |path: &str, rest: &[u8]| {
            bytes.extend((path.len() as u64).to_le_bytes());
            bytes.extend(path.as_bytes());
            bytes.extend(rest);
        };
        let of = |text: &str| [&[0][..], Digest::of(text.as_bytes()).bytes()].concat();
        put("b", &of("b"));
        put("logs", &[1]);
        put("logs/a", &of("a"));
        bytes.splice(4..4, 3_u64.to_le_bytes());
        assert_eq!(x.digest(), Digest::of(&bytes));
        assert_eq!(x.files(), (2, 2));
        // An empty directory, a file in its place, and another path are other values.
        for other in [
            &[("logs", d), ("b", file("b"))][..],
            &[("logs", file("")), ("b", file("b"))],
            &[("logs", d), ("logs/a", file("a")), ("B", file("b"))],
        ] {
            assert_ne!(made(other).unwrap(), x);
        }
    }

    /// A path keeps its form, and two forms of one text are one path.
    #[test]
    fn paths_compare_in_one_normalization_form() {
        let (composed, decomposed) = ("caf\u{e9}", "cafe\u{301}");
        let one = |p: &str| made(&[(p, file("a")), ("cafz", file("z"))]).unwrap();
        let (x, y) = (one(composed), one(decomposed));
        assert_eq!(x, y);
        assert_eq!(&*y.entries()[1].0, decomposed);
        let ty = crate::ir::build::directory(vec![composed.into()]).unwrap();
        assert!(x.fault(&ty).is_none() && y.fault(&ty).is_none());
        let both = made(&[(composed, file("a")), (decomposed, file("b"))]);
        assert!(matches!(both, Err(DirectoryFault::Repeated(..))));
        // Linux holds two names that differ in case.
        assert!(made(&[("a", file("a")), ("A", file("a"))]).is_ok());
    }

    #[test]
    fn a_list_that_is_no_directory_is_refused() {
        for path in ["", "/a", "a/", "a//b", ".", "../a", "a/../b", "a\0"] {
            let fault = made(&[(path, file("a"))]).unwrap_err();
            assert_eq!(fault, DirectoryFault::Path(path.into()));
        }
        let fault = Err(DirectoryFault::Parent("a/b".into()));
        assert_eq!(made(&[("a/b", file("b"))]), fault);
        assert_eq!(made(&[("a/b", file("b")), ("a", file("a"))]), fault);
        let of_linux = made(&[("a*b\\c\n", file("a"))]);
        assert!(of_linux.is_ok());
    }

    #[test]
    fn a_refusal_names_the_entries_that_are_missing() {
        let ty = |paths: &[&str]| {
            let paths = paths.iter().map(|p| p.to_string()).collect();
            crate::ir::build::directory(paths).unwrap()
        };
        let x = made(&[("a", file("a"))]).unwrap();
        assert!(x.fault(&ty(&["a"])).is_none());
        let one = x.fault(&ty(&["a", "b"])).unwrap();
        assert_eq!(one.code, "directory_entry_missing");
        let text = one.sentence(&R8Syntax);
        let expected = "must be a directory that contains `b`; found `run` without it";
        assert!(text.contains(expected), "{text}");
        let mut two = x.fault(&ty(&["b", "c"])).unwrap();
        let text = two.sentence(&R8Syntax);
        assert!(
            text.contains("contains `b` and `c`; found `run` without them"),
            "{text}"
        );
        two.withhold();
        let text = two.sentence(&R8Syntax);
        assert!(
            text.contains("`b` and `c`") && !text.contains("run"),
            "{text}"
        );
        let of_file = crate::ir::build::file(None, Vec::new()).unwrap();
        let text = x.fault(&of_file).unwrap().sentence(&R8Syntax);
        assert!(text.contains("must be a file; found a directory"), "{text}");
    }
}
