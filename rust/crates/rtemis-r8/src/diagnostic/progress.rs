//! The lines of the progress of a long call: a read and a write of a file,
//! the types that an inference sets, and the start and the end of a map. Each line is a record of the kind
//! `progress` and the severity `info`, whose headline is the line's text, and
//! whose detail is the further lines of it where it has any, as
//! [`crate::r8d::read_message`], [`crate::file::write_message`], and
//! [`crate::message`] word it. A host
//! signals the record's condition, of the class `r8_progress`, at every call,
//! and prints the line as `<timestamp> <text> [<caller>]`, without the code:
//!
//! ```text
//! 2026-12-19 06:28:05 Read visits.r8d as labkit::Visits: 1,204 rows × 12 columns. [r8read]
//! ```

use super::{Diagnostic, Kind, Severity};

/// A line of the progress of a long call, by what it states.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Progress {
    /// A read of a file, `file_read`.
    FileRead,
    /// A write of a file, `file_written`.
    FileWritten,
    /// The contents of a file whose copy takes space of its own on the drive, `file_copied`.
    FileCopied,
    /// The types that the inference gives the columns of a table,
    /// `types_inferred`.
    TypesInferred,
    /// The texts of a file that were read as missing cells, `texts_missing`.
    TextsMissing,
    /// The rows of a file that the condition of a read kept, `rows_read`.
    RowsRead,
    /// The character between two cells that the first lines of a file show,
    /// `delimiter_found`.
    DelimiterFound,
    /// A file whose one line holds the names of the columns, `header_only`.
    HeaderOnly,
    /// A column of numbers or of dates in a form that a read leaves as text, `read_as_text`.
    ReadAsText,
    /// The order of the levels that a file states, `levels_of_file`.
    LevelsOfFile,
    /// A file whose format its name alone states, `format_from_name`.
    FormatFromName,
    /// A file whose contents are not in the format of its name, `format_differs`.
    FormatDiffers,
    /// A secondary file with an earlier time of change than the file beside it, `secondary_file_older`.
    SecondaryFileOlder,
    /// The files that a system adds to a directory by itself, which its value leaves out,
    /// `entries_left_out`.
    EntriesLeftOut,
    /// The start of a long map, `map_started`.
    MapStarted,
    /// The end of a long map, `map_completed`.
    MapCompleted,
    /// The end lines that a command counted of the outer maps or of the nested
    /// maps, `map_completed_repeated`.
    MapCompletedRepeated,
}

impl Progress {
    /// Every line, in the order of this enum.
    pub const ALL: [Progress; 17] = [
        Progress::FileRead,
        Progress::FileWritten,
        Progress::FileCopied,
        Progress::TypesInferred,
        Progress::TextsMissing,
        Progress::RowsRead,
        Progress::DelimiterFound,
        Progress::HeaderOnly,
        Progress::ReadAsText,
        Progress::LevelsOfFile,
        Progress::FormatFromName,
        Progress::FormatDiffers,
        Progress::SecondaryFileOlder,
        Progress::EntriesLeftOut,
        Progress::MapStarted,
        Progress::MapCompleted,
        Progress::MapCompletedRepeated,
    ];

    /// The line's code in the catalog.
    pub fn code(self) -> &'static str {
        match self {
            Progress::FileRead => "file_read",
            Progress::FileWritten => "file_written",
            Progress::FileCopied => "file_copied",
            Progress::TypesInferred => "types_inferred",
            Progress::TextsMissing => "texts_missing",
            Progress::RowsRead => "rows_read",
            Progress::DelimiterFound => "delimiter_found",
            Progress::HeaderOnly => "header_only",
            Progress::ReadAsText => "read_as_text",
            Progress::LevelsOfFile => "levels_of_file",
            Progress::FormatFromName => "format_from_name",
            Progress::FormatDiffers => "format_differs",
            Progress::SecondaryFileOlder => "secondary_file_older",
            Progress::EntriesLeftOut => "entries_left_out",
            Progress::MapStarted => "map_started",
            Progress::MapCompleted => "map_completed",
            Progress::MapCompletedRepeated => "map_completed_repeated",
        }
    }

    /// The phase of the line's event: `"start"` for `map_started`, and
    /// `"end"` for every other line.
    pub fn phase(self) -> &'static str {
        match self {
            Progress::MapStarted => "start",
            _ => "end",
        }
    }

    /// The record of the line `text`, which the function `function` writes,
    /// by its qualified name, such as `R8::read`; `None` where the host names
    /// the function as it prints the line.
    pub fn record(self, text: String, function: Option<&str>) -> Diagnostic {
        Diagnostic {
            function: function.map(str::to_string),
            ..Diagnostic::new(
                self.code().to_string(),
                Kind::Progress,
                Severity::Info,
                text,
            )
        }
    }

    /// The record of the line `text` with the further `lines` as its detail,
    /// each indented by two spaces and joined by a line break; a line break
    /// within one, such as that of a column's name, is escaped, so that a host
    /// splits the detail into the lines given here.
    pub fn record_with(self, text: String, lines: &[String]) -> Diagnostic {
        let lines: Vec<String> = (lines.iter())
            .map(|l| format!("  {}", crate::text::escape_controls(l)))
            .collect();
        Diagnostic {
            detail: (!lines.is_empty()).then(|| lines.join("\n")),
            ..self.record(text, None)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Each line's code is an entry of the catalog of the kind `progress` and
    /// the severity `info`, and its record carries them.
    #[test]
    fn each_line_is_a_progress_entry_of_the_catalog() {
        for p in Progress::ALL {
            let entry = crate::diagnostic::catalog::entries()
                .find(|e| e.code == p.code())
                .unwrap_or_else(|| panic!("`{}` is not an entry of the catalog", p.code()));
            assert_eq!(
                (entry.kind, entry.severity),
                (Kind::Progress, Severity::Info)
            );
            let d = p.record("Read x.r8d as a raven.".to_string(), Some("R8::read"));
            assert_eq!((d.code.as_str(), d.kind), (p.code(), Kind::Progress));
            assert_eq!(d.function.as_deref(), Some("R8::read"));
        }
        let two = ["text: `a\nb`.".to_string(), "Another.".to_string()];
        let d = Progress::FileRead.record_with("Read x.csv.".to_string(), &two);
        assert_eq!(d.detail.as_deref(), Some("  text: `a\\nb`.\n  Another."));
        let d = Progress::FileRead.record_with("Read x.csv.".to_string(), &[]);
        assert_eq!(d.detail, None);
        assert_eq!(Progress::MapStarted.phase(), "start");
        assert_eq!(Progress::MapCompleted.phase(), "end");
    }
}
