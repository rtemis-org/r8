//! The values of a file and of a directory: what each holds of the contents, which are
//! read once, when the value is made.

use std::hash::{Hash, Hasher};

use crate::access::Form;
use crate::diagnostic::Diagnostic;
use crate::diagnostic::progress::Progress;
use crate::file_format::{FileFormat, can_hold, name_has_format, named_format};
use crate::identity::Digest;
use crate::ir::FieldType;
use crate::ir::files::{FileFault, SECONDARY_FILES, list_faults, secondary_name};
use crate::problem::Problem;
use crate::rules::Shown;

mod directory;
pub(crate) mod document;

pub(crate) use directory::is_entry_path;
pub use directory::{DirectoryEntry, DirectoryFault, OwnedDirectory};

/// The name of a file and what identifies its contents.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct FileContents {
    /// The name without its folder, as the user gave it: a link keeps its own.
    pub basename: Box<str>,
    /// The SHA-256 of the contents.
    pub digest: Digest,
    /// The size of the contents, in bytes.
    pub size: u64,
}

/// A file as a value: its name, its path, the digest and the size of its contents, its
/// format where the first bytes state it, and the files beside it that were read with it.
///
/// Two values are equal, and have one hash, where their contents are equal and their
/// secondary files have the same endings and equal contents. No name, path, size, or
/// format enters either.
#[derive(Debug, Clone)]
pub struct OwnedFile {
    contents: FileContents,
    path: Option<Box<str>>,
    format: Option<FileFormat>,
    secondary_files: Box<[(Box<str>, FileContents)]>,
}

impl PartialEq for OwnedFile {
    fn eq(&self, other: &OwnedFile) -> bool {
        self.identity().eq(other.identity())
    }
}

impl Eq for OwnedFile {}

impl Hash for OwnedFile {
    fn hash<H: Hasher>(&self, h: &mut H) {
        self.identity().for_each(|x| x.hash(h));
    }
}

impl OwnedFile {
    /// `(contents, path, format, secondary files) -> file`: the value of a file.
    ///
    /// `path` is absolute, and absent for a value of another machine. `format` is the one
    /// that the first bytes state ([`crate::file_format::format_of()`]). Each secondary
    /// file stands with its ending, such as `.bai`; the value holds them in the order of
    /// the bytes of the endings. The refusal is of a text that is no such ending, and of
    /// an ending given twice.
    pub fn new(
        contents: FileContents,
        path: Option<Box<str>>,
        format: Option<FileFormat>,
        mut secondary_files: Vec<(Box<str>, FileContents)>,
    ) -> Result<OwnedFile, FileFault> {
        secondary_files.sort_by(|a, b| a.0.cmp(&b.0));
        let endings: Vec<Box<str>> = secondary_files.iter().map(|(e, _)| e.clone()).collect();
        if let Some((_, fault)) = list_faults(SECONDARY_FILES, &endings).into_iter().next() {
            return Err(fault);
        }
        Ok(OwnedFile {
            contents,
            path,
            format,
            secondary_files: secondary_files.into(),
        })
    }

    /// The file's name, digest, and size.
    pub fn contents(&self) -> &FileContents {
        &self.contents
    }

    /// The absolute path; `None` for a value of another machine.
    pub fn path(&self) -> Option<&str> {
        self.path.as_deref()
    }

    /// The format that the first bytes state; `None` where they state none.
    pub fn format(&self) -> Option<FileFormat> {
        self.format
    }

    /// The files beside it, each with its ending, in the order of the endings' bytes.
    pub fn secondary_files(&self) -> &[(Box<str>, FileContents)] {
        &self.secondary_files
    }

    /// What equality and the hash read: the digest of the contents, then each ending with
    /// the digest of its file.
    fn identity(&self) -> impl Iterator<Item = (&str, Digest)> {
        let beside = self.secondary_files.iter().map(|(e, f)| (&**e, f.digest));
        std::iter::once(("", self.contents.digest)).chain(beside)
    }

    /// `(file, type) -> refusal`: why the file is no value of `ty`, a `type_file()`:
    ///
    /// - `secondary_file_missing`: the type requires a secondary file that the value was
    ///   read without;
    /// - `file_format_differs`: the contents or the name are of another format than the
    ///   type's. The first bytes decide for a format that they state
    ///   ([`crate::file_format`]), and the ending of the name for every other.
    pub(crate) fn fault(&self, ty: &FieldType) -> Option<Form> {
        let FieldType::File {
            format,
            secondary_files,
        } = ty
        else {
            return Some(not_a_file(ty, None, Shown::Kind("a file".into())));
        };
        let holds = |e: &str| self.secondary_files.iter().any(|(own, _)| **own == *e);
        let basename = &self.contents.basename;
        let missing: Vec<String> = (secondary_files.iter())
            .filter(|e| !holds(e))
            .map(|e| secondary_name(basename, e))
            .collect();
        if !missing.is_empty() {
            let alone = match missing.len() {
                1 => format!("`{basename}` without it"),
                _ => format!("`{basename}` without them"),
            };
            let own = self.secondary_files.iter().map(|(e, _)| e.clone());
            let mut endings: Vec<Box<str>> = own.chain(secondary_files.iter().cloned()).collect();
            endings.sort_unstable();
            endings.dedup();
            let expected = FileProblem::SecondaryFiles {
                names: missing,
                path: self.path().unwrap_or(basename).to_string(),
                endings,
            };
            return Some(Form::problem(
                "secondary_file_missing",
                Problem::File(Box::new(expected)),
                Some(Shown::Kind(alone)),
            ));
        }
        let format = format.as_deref()?;
        let found = self.other_format(format)?;
        Some(Form::problem(
            "file_format_differs",
            Problem::File(Box::new(FileProblem::Format(format.into()))),
            Some(Shown::Kind(format!("`{basename}`, {found}"))),
        ))
    }

    /// Why the file is not of the format `wanted`, as a clause on its name.
    fn other_format(&self, wanted: &str) -> Option<String> {
        let (found, own) = (self.format(), FileFormat::of_name(wanted));
        if own.is_some() && found == own {
            return None;
        }
        let by_contents = own.is_some();
        match found {
            Some(FileFormat::Gz) if own == Some(FileFormat::VcfGz) => Some(
                "which is not a VCF file compressed with `bgzip`, a program of HTSlib".to_string(),
            ),
            Some(f) if by_contents || !can_hold(f, wanted) => {
                Some(format!("whose contents are in the format `{}`", f.name()))
            }
            None if by_contents => {
                Some(format!("whose contents are not those of a `{wanted}` file"))
            }
            _ if wanted.ends_with(".gz") && found != Some(FileFormat::Gz) => {
                Some("which is not compressed with gzip".to_string())
            }
            _ if name_has_format(&self.contents.basename, wanted) => None,
            _ => Some(format!("whose name does not end in `.{wanted}`")),
        }
    }

    /// The message of a file of a type that states a format which the ending of the name
    /// alone shows (`format_from_name`); `None` where the first bytes state it, and for a
    /// file that the type refuses.
    pub fn format_from_name(&self, ty: &FieldType) -> Option<Diagnostic> {
        let FieldType::File {
            format: Some(wanted),
            ..
        } = ty
        else {
            return None;
        };
        if FileFormat::of_name(wanted).is_some() || self.fault(ty).is_some() {
            return None;
        }
        let text = format!(
            "The format `{wanted}` of `{}` was read from its name; its contents were not checked against the format.",
            self.contents.basename
        );
        Some(Progress::FormatFromName.record(text, None))
    }

    /// The message of a file whose name ends in a format that its first bytes would state,
    /// and do not (`format_differs`).
    pub fn format_differs(&self) -> Option<Diagnostic> {
        let basename = &self.contents.basename;
        let named = named_format(basename)?;
        if self.format() == Some(named) {
            return None;
        }
        let named = named.name();
        let text = match self.format().map(FileFormat::name) {
            Some(f) => format!(
                "The contents of `{basename}` are in the format `{f}`, not `{named}` as its name says; r8 takes the file as `{f}`. Check that it is the right file."
            ),
            None => format!(
                "The contents of `{basename}` are not in the format `{named}`, as its name says they are. Check that it is the right file."
            ),
        };
        Some(Progress::FormatDiffers.record(text, None))
    }
}

/// `(type, path, found) -> refusal`: `type_mismatch`, a value that is no file, or no
/// directory where `ty` is of one. `path` is a string given, which the suggested call
/// reads.
pub fn not_a_file(ty: &FieldType, path: Option<&str>, found: Shown) -> Form {
    let (is_directory, endings) = match ty {
        FieldType::File {
            secondary_files, ..
        } => (false, secondary_files.to_vec()),
        _ => (true, Vec::new()),
    };
    let expected = FileProblem::Value {
        is_directory,
        path: path.map(str::to_string),
        endings,
    };
    Form::type_mismatch(Problem::File(Box::new(expected)), Some(found))
}

/// Whether `text` is the name of a file or a directory without a folder.
pub(crate) fn is_basename(text: &str) -> bool {
    !text.contains('/') && is_entry_path(text)
}

/// Whether `path` is absolute on the system of any host: from `/`, or on Windows from a
/// drive (`C:\`) or a share (`\\`).
pub(crate) fn is_absolute(path: &str) -> bool {
    let is_drive =
        matches!(path.as_bytes(), [d, b':', b'/' | b'\\', ..] if d.is_ascii_alphabetic());
    (is_drive || path.starts_with('/') || path.starts_with(r"\\")) && !path.contains('\0')
}

/// What a value of a type of a file must be.
#[derive(Debug, Clone, PartialEq)]
pub enum FileProblem {
    /// A file, or a directory.
    Value {
        /// Whether the type is of a directory.
        is_directory: bool,
        /// The path in the string given, which the suggested call reads.
        path: Option<String>,
        /// The endings of the secondary files that the type requires.
        endings: Vec<Box<str>>,
    },
    /// A file read with its secondary files.
    SecondaryFiles {
        /// The names of those that the value lacks.
        names: Vec<String>,
        /// The path of the file, or its name where the value holds no path.
        path: String,
        /// The endings to give in the call: those of the value and those of the type.
        endings: Vec<Box<str>>,
    },
    /// A file of the format.
    Format(Box<str>),
    /// A directory that holds each of these paths, which it lacks.
    Entries(Vec<String>),
}

impl FileProblem {
    /// The value required, as a noun phrase. `is_hidden` leaves out the names, which the
    /// value gives.
    pub(crate) fn noun(&self, is_hidden: bool) -> String {
        let listed = |names: &[String]| {
            let names: Vec<String> = names.iter().map(|n| format!("`{n}`")).collect();
            crate::problem::and_list(&names)
        };
        let quoted = |names: Vec<String>| {
            let files = if names.len() == 1 { "file" } else { "files" };
            format!("a file with its secondary {files} {}", listed(&names))
        };
        match self {
            FileProblem::Value {
                is_directory: true, ..
            } => "a directory".to_string(),
            FileProblem::Value { .. } => "a file".to_string(),
            FileProblem::SecondaryFiles { endings, .. } if is_hidden => {
                quoted(endings.iter().map(|e| e.to_string()).collect())
            }
            FileProblem::SecondaryFiles { names, .. } => quoted(names.clone()),
            FileProblem::Format(format) => format!("a file in the format `{format}`"),
            FileProblem::Entries(paths) => format!("a directory that contains {}", listed(paths)),
        }
    }

    /// Leaves out the names and the paths that the value gives.
    pub(crate) fn withhold(&mut self) {
        match self {
            FileProblem::Value { path, .. } => *path = None,
            FileProblem::SecondaryFiles {
                names,
                path,
                endings,
            } => {
                *names = endings.iter().map(|e| e.to_string()).collect();
                path.clear();
            }
            // The type states the format and the paths.
            FileProblem::Format(_) | FileProblem::Entries(_) => {}
        }
    }

    /// The call that gives the value required, in r8's text, in Python, and in R, the hosts
    /// that have it.
    pub(crate) fn fix(&self, s: &dyn crate::problem::Syntax) -> Option<String> {
        use crate::diagnostic::call::{CallExpr, call};
        if !matches!(s.host(), "r8" | "Python" | "R") || crate::problem::hides_content(s) {
            return None;
        }
        let (does, function, path, endings) = match self {
            FileProblem::Value {
                is_directory: true,
                path,
                ..
            } => (
                "give the directory",
                "R8::Directory",
                path.as_deref()?,
                &[][..],
            ),
            FileProblem::Value { path, endings, .. } => {
                ("give the file", "R8::File", path.as_deref()?, &endings[..])
            }
            FileProblem::SecondaryFiles { path, endings, .. } if !path.is_empty() => {
                ("read them together", "R8::File", &**path, &endings[..])
            }
            _ => return None,
        };
        let mut given = vec![("", CallExpr::from(path))];
        if !endings.is_empty() {
            let endings = endings.iter().map(|e| CallExpr::from(&**e)).collect();
            given.push((SECONDARY_FILES, CallExpr::Vector(endings)));
        }
        Some(format!("{does} with `{}`", s.call(&call(function, &given))))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::R8Syntax;

    fn contents(basename: &str, text: &str) -> FileContents {
        FileContents {
            basename: basename.into(),
            digest: Digest::of(text.as_bytes()),
            size: text.len() as u64,
        }
    }

    fn file(name: &str, format: Option<&str>, beside: &[&str]) -> OwnedFile {
        let beside = beside
            .iter()
            .map(|e| ((*e).into(), contents(&secondary_name(name, e), e)));
        let path = Some(format!("/data/{name}").into());
        OwnedFile::new(
            contents(name, "a"),
            path,
            format.map(|f| FileFormat::of_name(f).unwrap()),
            beside.collect(),
        )
        .unwrap()
    }

    fn ty(format: Option<&str>, beside: &[&str]) -> FieldType {
        let beside: Vec<String> = beside.iter().map(|e| e.to_string()).collect();
        crate::ir::build::file(format, beside).unwrap()
    }

    #[test]
    fn a_file_takes_each_ending_once() {
        let two = |a: &str, b: &str| {
            let of = |e: &str| (e.into(), contents("x", e));
            OwnedFile::new(contents("s1.bam", "a"), None, None, vec![of(a), of(b)])
        };
        let held = two(".csi", ".bai").unwrap();
        assert_eq!(&*held.secondary_files()[0].0, ".bai");
        assert_eq!(held, two(".bai", ".csi").unwrap());
        assert_eq!(
            two(".bai", ".bai").unwrap_err().code(),
            "file_list_repeated"
        );
        assert_eq!(
            two(".bai", "csi").unwrap_err().code(),
            "secondary_file_invalid"
        );
    }

    /// Each pair of a file and a type, with the refusal's code, or the code of the message
    /// of a format that the name states.
    #[test]
    fn a_type_reads_the_contents_and_then_the_name() {
        let refused = Some("file_format_differs");
        for (name, format, wanted, code, message) in [
            ("s1.bam", Some("bam"), "bam", None, None),
            ("s1.txt", Some("bam"), "bam", None, None),
            ("s1.bam", Some("vcf"), "bam", refused, None),
            ("s1.bam", None, "bam", refused, None),
            ("s1.vcf.gz", Some("gz"), "vcf.gz", refused, None),
            ("s1.vcf.gz", Some("vcf.gz"), "gz", refused, None),
            ("s1.fastq", None, "fastq", None, Some("format_from_name")),
            ("s1.FQ", None, "fastq", None, Some("format_from_name")),
            ("s1.txt", None, "fastq", refused, None),
            ("s1.fastq", Some("bam"), "fastq", refused, None),
            (
                "s1.fq.gz",
                Some("gz"),
                "fastq.gz",
                None,
                Some("format_from_name"),
            ),
            ("s1.fq.gz", None, "fastq.gz", refused, None),
            // A format within HDF5, gzip, or ZIP, which its name states, and one within
            // another container than its own.
            ("fit.rds", Some("hdf5"), "rds", refused, None),
            ("s1.h5ad", Some("gz"), "h5ad", refused, None),
            ("fit.rds", None, "rds", None, Some("format_from_name")),
            (
                "a.xlsx",
                Some("zip"),
                "xlsx",
                None,
                Some("format_from_name"),
            ),
            (
                "s1.h5ad",
                Some("hdf5"),
                "h5ad",
                None,
                Some("format_from_name"),
            ),
            ("fit.rds", Some("gz"), "rds", None, Some("format_from_name")),
            ("s1.h5ad", Some("hdf5"), "hdf5", None, None),
        ] {
            let (x, ty) = (file(name, format, &[]), ty(Some(wanted), &[]));
            let at = format!("{name} of {format:?} for {wanted}");
            assert_eq!(x.fault(&ty).map(|f| f.code), code, "{at}");
            assert_eq!(
                x.format_from_name(&ty).map(|d| d.code),
                message.map(Into::into),
                "{at}"
            );
        }
    }

    #[test]
    fn a_name_that_ends_in_another_format_gives_a_message() {
        for (name, format, text) in [
            ("s1.vcf", Some("bam"), Some("r8 takes the file as `bam`")),
            ("s1.vcf.gz", Some("gz"), Some("r8 takes the file as `gz`")),
            ("s1.bam", None, Some("are not in the format `bam`")),
            ("s1.g.vcf.gz", Some("vcf.gz"), None),
            ("s1.h5ad", Some("hdf5"), None),
            ("notes.txt", None, None),
        ] {
            let found = file(name, format, &[]).format_differs().map(|d| d.headline);
            assert_eq!(found.is_some(), text.is_some(), "{name}: {found:?}");
            let has_step = |d: &String| d.ends_with(". Check that it is the right file.");
            assert!(found.iter().all(has_step), "{name}: {found:?}");
            assert!(
                found.unwrap_or_default().contains(text.unwrap_or_default()),
                "{name}"
            );
        }
    }

    /// The code and the sentence of the refusal of `x` by `ty`, with the call it suggests,
    /// and the sentence of the withheld one.
    fn said(form: Form) -> (&'static str, String, Option<String>, String) {
        let fix = |f: &Form| match &f.parts.0 {
            Problem::File(p) => p.fix(&R8Syntax),
            other => panic!("{other:?}"),
        };
        let (text, call) = (form.sentence(&R8Syntax), fix(&form));
        let mut hidden = form.clone();
        hidden.withhold();
        assert_eq!(fix(&hidden), None);
        (form.code, text, call, hidden.sentence(&R8Syntax))
    }

    #[test]
    fn a_refusal_states_the_call_that_gives_the_file() {
        let (code, text, call, hidden) = said(
            file("s1.bam", Some("bam"), &[".csi"])
                .fault(&ty(Some("bam"), &[".bai", ".csi"]))
                .unwrap(),
        );
        assert_eq!(code, "secondary_file_missing");
        assert!(
            text.contains("a file with its secondary file `s1.bam.bai`"),
            "{text}"
        );
        assert!(text.contains("`s1.bam` without it"), "{text}");
        assert_eq!(
            call.unwrap(),
            "read them together with `File(\"/data/s1.bam\", secondary_files = [\".bai\", \".csi\"])`"
        );
        assert!(!hidden.contains("s1"), "{hidden}");

        let given = |ty: &FieldType| not_a_file(ty, Some("s1.bam"), Shown::string("s1.bam"));
        let (code, text, call, hidden) = said(given(&ty(None, &[".bai"])));
        assert_eq!(code, "type_mismatch");
        assert!(
            text.contains("must be a file") && text.contains("\"s1.bam\""),
            "{text}"
        );
        assert_eq!(
            call.unwrap(),
            "give the file with `File(\"s1.bam\", secondary_files = \".bai\")`"
        );
        assert!(!hidden.contains("s1"), "{hidden}");

        let directory = crate::ir::build::directory(Vec::new()).unwrap();
        let (_, text, call, _) = said(given(&directory));
        assert!(text.contains("must be a directory"), "{text}");
        assert_eq!(
            call.unwrap(),
            "give the directory with `Directory(\"s1.bam\")`"
        );
        let of_file = file("s1.bam", None, &[]).fault(&directory).unwrap();
        let text = of_file.sentence(&R8Syntax);
        assert!(
            text.contains("must be a directory") && text.contains("a file"),
            "{text}"
        );
    }
}
