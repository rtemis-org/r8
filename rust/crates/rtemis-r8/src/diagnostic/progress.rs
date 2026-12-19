//! The lines of the progress of a long call: a read and a write of a file,
//! and the start and the end of a map. Each line is a record of the kind
//! `progress` and the severity `info`, whose headline is the line's text, as
//! [`crate::r8d::read_message`], [`crate::file::write_message`], and
//! [`crate::message`] word it. A host
//! signals the record's condition, of the class `r8_progress`, at every call,
//! and prints the line as `<timestamp> <text> [<caller>]`, without the code:
//!
//! ```text
//! 2026-12-19 06:28:05 Read visits.r8d as labkit::Visits: 1,204 rows x 12 columns. [r8read]
//! ```
//!
//! spec: R8/raven#summaries

use super::{Diagnostic, Kind, Severity};

/// A line of the progress of a long call, by what it states.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Progress {
    /// A read of a file, `file_read`.
    FileRead,
    /// A write of a file, `file_written`.
    FileWritten,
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
    pub const ALL: [Progress; 5] = [
        Progress::FileRead,
        Progress::FileWritten,
        Progress::MapStarted,
        Progress::MapCompleted,
        Progress::MapCompletedRepeated,
    ];

    /// The line's code in the catalog.
    pub fn code(self) -> &'static str {
        match self {
            Progress::FileRead => "file_read",
            Progress::FileWritten => "file_written",
            Progress::MapStarted => "map_started",
            Progress::MapCompleted => "map_completed",
            Progress::MapCompletedRepeated => "map_completed_repeated",
        }
    }

    /// The line of a map of the phase `phase` of a message's event
    /// ([`crate::message::Event`]): `map_started` for `"start"`, and
    /// `map_completed` for `"end"`.
    pub fn of_map_phase(phase: &str) -> Progress {
        match phase {
            "start" => Progress::MapStarted,
            _ => Progress::MapCompleted,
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
            code: self.code().to_string(),
            kind: Kind::Progress,
            severity: Severity::Info,
            function: function.map(str::to_string),
            headline: text,
            detail: None,
            expected: None,
            received: None,
            suggestions: Vec::new(),
            problems: Vec::new(),
            cause: None,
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
            let entry = crate::diagnostic::catalog::ENTRIES
                .iter()
                .find(|e| e.code == p.code())
                .unwrap_or_else(|| panic!("`{}` is no entry of the catalog", p.code()));
            assert_eq!(
                (entry.kind, entry.severity),
                (Kind::Progress, Severity::Info)
            );
            let d = p.record("Read x.r8d as a raven.".to_string(), Some("R8::read"));
            assert_eq!((d.code.as_str(), d.kind), (p.code(), Kind::Progress));
            assert_eq!(d.function.as_deref(), Some("R8::read"));
        }
        for phase in ["start", "end"] {
            assert_eq!(Progress::of_map_phase(phase).phase(), phase);
        }
    }
}
