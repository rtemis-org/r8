//! The messages of files: a path that names no file, and a file whose content
//! differs from its checksum or that has none.
//!
//! spec: R8/cleanup#typed-messages

use super::messages;

messages! {
    /// A path names no file.
    PathNotFile = "path_not_file" {
        /// The path, as the call gives it.
        file: String,
    }
    |m, s| format!("`{}` is not a file.", m.file);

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
        "`{}` has no checksum: it is damaged at its end, or {} did not write it. Restore it from a copy, or write it again; {} reads a file of {} without a check.",
        m.file,
        s.function("R8::write_rds"),
        s.function("base::readRDS"),
        s.function("base::saveRDS")
    );
}
