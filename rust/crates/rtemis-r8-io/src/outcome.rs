//! What a read of a table reports where some of it does not read: which
//! failure is an error, and the call that gives a report of it.

use rtemis_r8::diagnostic::call::{CallExpr, call, source};
use rtemis_r8::diagnostic::{Diagnostic, Received, Suggestion};
use rtemis_r8::problem::Syntax;

use crate::message::{UnreadRow, unread_error};
use crate::read::Limits;
use crate::records::{FileState, unread_record};

/// The call that gives a report of what does not read. Each text is the
/// caller's code of an argument of the failed call, or the argument's name.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ReportCall<'a> {
    /// Of the columns of a file that no type declares.
    InferFile {
        /// The file.
        file: &'a str,
    },
    /// Of a file against a type.
    CheckFile {
        /// The file.
        file: &'a str,
        /// The type.
        ty: &'a str,
    },
    /// Of a table in memory.
    InferTable {
        /// The table.
        table: &'a str,
    },
}

impl ReportCall<'_> {
    /// The suggestion of the call: `r8check_file(f, Labs) gives a report`.
    pub fn suggestion(&self) -> Suggestion {
        let infer = |x: CallExpr| call("R8::infer", &[("", x)]);
        let report = match self {
            ReportCall::InferFile { file } => infer(call(
                "R8::read_table",
                &[("", source(file)), ("infer_types", CallExpr::from("none"))],
            )),
            ReportCall::CheckFile { file, ty } => {
                call("R8::check_file", &[("", source(file)), ("", source(ty))])
            }
            ReportCall::InferTable { table } => infer(source(table)),
        };
        Suggestion::call(report, "gives a report")
    }
}

/// What a read read, as its failure states it.
#[derive(Debug, Clone, PartialEq)]
pub struct Outcome<'a> {
    /// The name of the file or the table.
    pub label: &'a str,
    /// The qualified name of the type that the read takes, where there is one.
    pub type_name: Option<&'a str>,
    /// The rows read.
    pub rows: u64,
    /// The columns read.
    pub columns: u64,
    /// The cells of the header.
    pub width: usize,
    /// The first lines of another width, each with its cells.
    pub lines: Vec<(u64, usize)>,
    /// The number of such lines.
    pub other_lines: u64,
    /// The texts that do not read.
    pub unread: Vec<UnreadRow>,
    /// The factors of `limits` in the call, which the suggested `limits()`
    /// keeps.
    pub limits: Limits,
}

impl Outcome<'_> {
    /// The record of the failure, or `None` where every cell reads. Lines of
    /// another width (`lines_unequal`) come first, since the cells of the other
    /// lines are then in doubt; then the texts that do not read
    /// (`cells_unread`), with the suggestion of `report`. `received` describes
    /// a table in memory, `None` the file of [`Outcome::label`].
    pub fn failure(
        &self,
        received: Option<Received>,
        report: Option<ReportCall<'_>>,
        s: &dyn Syntax,
    ) -> Option<Diagnostic> {
        self.refused(received, report.map(|r| r.suggestion()), s)
    }

    /// [`Outcome::failure()`] with the suggestion of the call that gives a report.
    pub(crate) fn refused(
        &self,
        received: Option<Received>,
        report: Option<Suggestion>,
        s: &dyn Syntax,
    ) -> Option<Diagnostic> {
        if self.other_lines > 0 {
            return Some(Diagnostic::condition(
                &FileState::LinesUnequal {
                    file: self.label.to_string(),
                    width: self.width,
                    lines: self.lines.clone(),
                    other: self.other_lines,
                },
                s,
            ));
        }
        if self.unread.is_empty() {
            return None;
        }
        let text = unread_error(
            self.label,
            self.type_name,
            self.rows,
            &self.unread,
            self.limits,
            s,
        );
        let received =
            received.unwrap_or_else(|| crate::records::file(self.label, self.rows, self.columns));
        Some(unread_record(&text, received, report))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rtemis_r8::problem::RSyntax;

    fn outcome() -> Outcome<'static> {
        Outcome {
            label: "f.csv",
            type_name: None,
            rows: 4,
            columns: 2,
            width: 2,
            lines: Vec::new(),
            other_lines: 0,
            unread: Vec::new(),
            limits: Limits::default(),
        }
    }

    #[test]
    fn a_report_is_a_call_of_the_host() {
        let text = |r: ReportCall<'_>| r.suggestion().text(&RSyntax);
        assert_eq!(
            text(ReportCall::InferFile { file: "f" }),
            "r8infer(r8read_table(f, infer_types = \"none\")) gives a report"
        );
        assert_eq!(
            text(ReportCall::CheckFile {
                file: "files[[1]]",
                ty: "Labs"
            }),
            "r8check_file(files[[1]], Labs) gives a report"
        );
        assert_eq!(
            text(ReportCall::InferTable { table: "x" }),
            "r8infer(x) gives a report"
        );
    }

    #[test]
    fn lines_of_another_width_come_before_texts() {
        let mut o = outcome();
        let code = |o: &Outcome<'_>| o.failure(None, None, &RSyntax).map(|d| d.code);
        assert_eq!(code(&o), None);
        o.unread.push(UnreadRow {
            column: "lab".into(),
            text: Some("<1".into()),
            cells: 1,
            first_row: 2,
            form: None,
        });
        assert_eq!(code(&o).as_deref(), Some("cells_unread"));
        o.lines.push((3, 1));
        o.other_lines = 1;
        assert_eq!(code(&o).as_deref(), Some("lines_unequal"));
    }
}
