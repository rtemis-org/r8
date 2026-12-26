//! The messages of files: a path that names no file, a file whose content
//! differs from its checksum or that has none, and a serialized value whose
//! record is of another format or another version of rtemis-r8.

use super::messages;

messages! {
    /// A path names no file.
    PathNotFile = "path_not_file" {
        /// The path, as the call gives it.
        file: String,
        /// Whether the path names a directory.
        directory: bool,
    }
    |m, s| crate::file::no_file_text(&format!("`{}`", m.file), m.directory);

    /// A file's content differs from its checksum.
    ChecksumDiffers = "checksum_differs" {
        /// The path, as the call gives it.
        file: String,
    }
    |m, s| format!(
        "`{}` is damaged: its content is not that of its checksum. Restore it from a copy, or write it again.",
        m.file
    );

    /// A file of `r8write_rds()` has no checksum.
    ChecksumMissing = "checksum_missing" {
        /// The path, as the call gives it.
        file: String,
    }
    |m, s| format!(
        "`{}` has no checksum that can be read. Either the file is damaged, or it was not written by {}.",
        m.file,
        s.function("R8::write_rds")
    ), suggests [
        "restore the file from a copy, or write it again with r8write_rds()".to_string(),
        "readRDS() reads a file that saveRDS() wrote, without a check for damage".to_string(),
    ];

    /// A serialized value holds a record of another format than this build
    /// reads, or one that `rtemis-r8` of another major or minor version wrote
    /// (`record::RecordError::Newer`, `record::RecordError::Writer`).
    RecordVersionDiffers = "record_version_differs" {
        /// The qualified name of the value's type, where the stream gives one.
        type_name: Option<String>,
        /// Whether the record is the table's metadata; otherwise it holds the
        /// declarations of the value's type.
        metadata: bool,
        /// The record's format.
        format: i64,
        /// The version of `rtemis-r8` that wrote the record.
        writer: String,
    }
    |m, s| format!(
        "The serialized value{} holds the record of its {} in format {}, written by rtemis-r8 {}; rtemis-r8 {} reads the records of rtemis-r8 {}, in format {}. Read the value with the R8 that wrote it, or build it again.",
        m.type_name.as_ref().map(|t| format!(" of `{t}`")).unwrap_or_default(),
        if m.metadata { "table's metadata" } else { "declarations" },
        m.format,
        m.writer,
        env!("CARGO_PKG_VERSION"),
        crate::record::release(env!("CARGO_PKG_VERSION")),
        crate::record::FORMAT
    );
}
