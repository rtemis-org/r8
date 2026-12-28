//! The record of the value of a file or of a directory, which a host keeps in an object of
//! its own: a frame ([`super::Frame`]) around a byte, 0 for a file and 1 for a directory,
//! and the node that a `.r8d` file holds of the value, with its absolute path.

use super::{Frame, RecordError, Res, W};
use crate::file_value::{OwnedDirectory, OwnedFile};
use crate::r8d::files::{Fault, r_directory, r_file, w_directory, w_file};

const FRAME: Frame = Frame {
    magic: *b"R8F\0",
    other: RecordError::FileMagic,
    format: RecordError::FileFormat,
    writer: RecordError::FileWriter,
};

/// The value that a record of this form holds.
#[derive(Debug, Clone, PartialEq)]
pub enum FileValue {
    /// A file.
    File(OwnedFile),
    /// A directory.
    Directory(OwnedDirectory),
}

impl FileValue {
    /// The absolute path; `None` for a value of another machine.
    pub fn path(&self) -> Option<&str> {
        match self {
            FileValue::File(x) => x.path(),
            FileValue::Directory(x) => x.path(),
        }
    }
}

impl From<Fault> for RecordError {
    fn from(f: Fault) -> RecordError {
        match f {
            Fault::Record(e) => e,
            Fault::Rule(why) => RecordError::FileForm(why),
        }
    }
}

/// `value -> bytes`: the record of a file or of a directory.
pub fn encode_file_value(x: &FileValue) -> Vec<u8> {
    let mut w = W(Vec::with_capacity(128));
    match x {
        FileValue::File(x) => {
            w.u8(0);
            w_file(&mut w, x, None);
        }
        FileValue::Directory(x) => {
            w.u8(1);
            w_directory(&mut w, x, None);
        }
    }
    FRAME.around(w)
}

/// `(bytes, is_directory, path) -> value`: the value of the record `bytes`. `is_directory`
/// and `path` are what the host's object states beside its record, and a record of another
/// kind or of another path is refused: the digests are those of the path read.
pub fn decode_file_value(bytes: &[u8], is_directory: bool, path: Option<&str>) -> Res<FileValue> {
    let mut r = FRAME.payload(bytes)?;
    let value = match r.u8()? {
        0 => FileValue::File(r_file(&mut r, None)?),
        1 => FileValue::Directory(r_directory(&mut r, None)?),
        k => return Err(RecordError::Tag("file value", k)),
    };
    if !r.b.is_empty() {
        return Err(RecordError::Trailing);
    }
    if is_directory != matches!(value, FileValue::Directory(_)) {
        return Err(RecordError::FileForm(match is_directory {
            true => "it was made of a file, and its class is that of a directory",
            false => "it was made of a directory, and its class is that of a file",
        }));
    }
    if value.path() != path {
        return Err(RecordError::FileForm(
            "its path was changed after the file was read",
        ));
    }
    Ok(value)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::file_value::{DirectoryEntry, FileContents};
    use crate::identity::Digest;

    const PATH: &str = "/data/s1.bam";

    fn contents(basename: &str) -> FileContents {
        FileContents {
            basename: basename.into(),
            digest: Digest::of(basename.as_bytes()),
            size: 300,
        }
    }

    fn file() -> FileValue {
        let beside = vec![(".bai".into(), contents("s1.bam.bai"))];
        let format = crate::file_format::FileFormat::of_name("bam");
        FileValue::File(
            OwnedFile::new(contents("s1.bam"), Some(PATH.into()), format, beside).unwrap(),
        )
    }

    fn directory(path: Option<&str>) -> FileValue {
        let file = DirectoryEntry::File {
            digest: Digest::of(b"a"),
            size: 1,
        };
        let entries = vec![
            ("logs".into(), DirectoryEntry::Directory),
            ("logs/a.txt".into(), file),
        ];
        FileValue::Directory(
            OwnedDirectory::new("run".into(), path.map(Into::into), entries).unwrap(),
        )
    }

    #[test]
    fn the_record_of_a_file_and_of_a_directory_reads_back_with_every_member() {
        let bytes = encode_file_value(&file());
        let FileValue::File(x) = decode_file_value(&bytes, false, Some(PATH)).unwrap() else {
            panic!("a file");
        };
        assert_eq!(x.contents(), &contents("s1.bam"));
        assert_eq!(x.format().map(|f| f.name()), Some("bam"));
        assert_eq!(
            x.secondary_files(),
            [(".bai".into(), contents("s1.bam.bai"))]
        );
        for path in [None, Some("/data/run")] {
            let bytes = encode_file_value(&directory(path));
            let read = decode_file_value(&bytes, true, path).unwrap();
            assert_eq!((read.path(), &read), (path, &directory(path)));
        }
    }

    #[test]
    fn a_changed_byte_and_a_cut_record_are_refused() {
        let bytes = encode_file_value(&file());
        // The patch number of the writer's version, whose records all read.
        const PATCH: usize = 10;
        for i in (0..bytes.len()).filter(|i| *i != PATCH) {
            let mut changed = bytes.clone();
            changed[i] ^= 1;
            assert!(
                decode_file_value(&changed, false, Some(PATH)).is_err(),
                "byte {i}"
            );
            assert!(
                decode_file_value(&bytes[..i], false, Some(PATH)).is_err(),
                "cut at {i}"
            );
        }
    }

    #[test]
    fn a_record_of_another_version_kind_or_path_is_refused() {
        let bytes = encode_file_value(&file());
        // The writer's version stands after the magic, the format, and its length.
        let mut other = bytes.clone();
        other[6] = b'9';
        let of = |bytes: &[u8], is_directory, path| {
            decode_file_value(bytes, is_directory, path).unwrap_err()
        };
        assert_eq!(
            of(&other, false, Some(PATH)).code(),
            "record_writer_version"
        );
        assert_eq!(of(b"R8M\0", false, None), RecordError::FileMagic);
        for refused in [
            of(&bytes, true, Some(PATH)),
            of(&bytes, false, Some("/data/s2.bam")),
            of(&bytes, false, None),
        ] {
            assert!(matches!(refused, RecordError::FileForm(_)), "{refused}");
        }
    }
}
