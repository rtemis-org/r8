//! The messages of files: a path that names no file, and a file whose content
//! differs from its checksum.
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
}
