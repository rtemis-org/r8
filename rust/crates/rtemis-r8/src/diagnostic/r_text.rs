//! The text of R's objects of R8, as `print()` gives it.

use crate::layout::{directory_note, file_note};
use crate::problem::{RSyntax, Syntax};
use crate::record::FileValue;

/// The text of a file or of a directory: its name, its size, and the endings of the
/// secondary files, or the number of files, in a text that is no code, since the file on the
/// drive can change: `<r8_file: "s1.bam" (11 B, with .bai)>`.
pub fn file_value_text(x: &FileValue) -> String {
    let (class, name, note) = match x {
        FileValue::File(x) => ("r8_file", &*x.contents().basename, file_note(x)),
        FileValue::Directory(x) => ("r8_directory", x.basename(), directory_note(x)),
    };
    format!("<{class}: {} {note}>", RSyntax.string(name))
}
