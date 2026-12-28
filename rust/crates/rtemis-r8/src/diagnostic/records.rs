//! The refusal of a record that does not read, an error of state of the kind
//! `file` ([`RecordRefused`]): the record's holder, its fault
//! ([`crate::record::RecordError`]), and the action that writes the record
//! again. The code is the fault's: `record_format`, `record_writer_version`,
//! or `record_damaged` ([`crate::record::RecordError::code`]).

use super::{Condition, Diagnostic, Severity, StateKind, Suggestion};
use crate::problem::Syntax;
use crate::record::RecordError;

/// The holder of a record that does not read, as its message names it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RecordHolder<'a> {
    /// The declarations of the installed package of this name.
    Package(&'a str),
    /// The declarations that a type object declared outside a package carries.
    TypeObject,
    /// The declarations that a workflow declared outside a package carries.
    Workflow,
    /// The types of a table's columns that another package gives
    /// ([`crate::record::encode_column_types`]).
    ColumnTypes,
    /// The declarations of a package's table of compiled exports.
    Exports,
    /// The signature of an impl entry of a table of compiled exports.
    ImplSignature,
    /// The declaration of the function entry of this name of a table of
    /// compiled exports.
    FunctionEntry(&'a str),
    /// A record of declarations that compiled code pins (`R8Api.pin`).
    Pin,
    /// The object of a host that holds a file, or a directory
    /// ([`crate::record::encode_file_value`]).
    FileValue {
        /// Whether the object is of a directory.
        is_directory: bool,
    },
}

impl RecordHolder<'_> {
    /// The subject of the headline, capitalized, and its verb's form of "does
    /// not read".
    fn subject(&self) -> (String, &'static str) {
        match self {
            RecordHolder::Package(p) => {
                (format!("The declarations of package '{p}'"), "do not read")
            }
            RecordHolder::TypeObject => (
                "The declarations that the type object carries".to_string(),
                "do not read",
            ),
            RecordHolder::Workflow => (
                "The declarations that the workflow carries".to_string(),
                "do not read",
            ),
            RecordHolder::ColumnTypes => {
                ("The record of column types".to_string(), "does not read")
            }
            RecordHolder::Exports => (
                "The record of the exports table".to_string(),
                "does not read",
            ),
            RecordHolder::ImplSignature => (
                "The signature of an impl entry".to_string(),
                "does not read",
            ),
            RecordHolder::FunctionEntry(name) => (
                format!("The declaration of the function entry `{name}`"),
                "does not read",
            ),
            RecordHolder::Pin => ("The record to pin".to_string(), "does not read"),
            RecordHolder::FileValue { .. } => (
                format!("The value of the {}", self.noun()),
                "cannot be used",
            ),
        }
    }

    /// The action that writes the record again, in lowercase without a
    /// period.
    fn action(&self) -> String {
        match self {
            RecordHolder::Package(p) => format!("reinstall '{p}'"),
            RecordHolder::TypeObject => "declare the type again in this session".to_string(),
            RecordHolder::Workflow => "declare the workflow again in this session".to_string(),
            RecordHolder::ColumnTypes => {
                "reinstall the package that gave the column types".to_string()
            }
            RecordHolder::Exports
            | RecordHolder::ImplSignature
            | RecordHolder::FunctionEntry(_) => {
                "reinstall the package against the installed R8".to_string()
            }
            RecordHolder::Pin => "reinstall the caller's package".to_string(),
            RecordHolder::FileValue { .. } => {
                format!("read the {} again by its path", self.noun())
            }
        }
    }

    /// What [`RecordHolder::FileValue`] holds the value of.
    fn noun(&self) -> &'static str {
        match self {
            RecordHolder::FileValue { is_directory: true } => "directory",
            _ => "file",
        }
    }

    /// The fault as the headline states it. A user holds the value of a file as an object
    /// and never sees its record, so its faults are those of the value.
    fn fault_text(&self, error: &RecordError) -> String {
        match (self, error) {
            (RecordHolder::FileValue { .. }, RecordError::FileWriter(version)) => format!(
                "it was made with r8 {version}, and this is r8 {}",
                env!("CARGO_PKG_VERSION")
            ),
            (RecordHolder::FileValue { .. }, RecordError::FileForm(why)) => why.to_string(),
            (RecordHolder::FileValue { .. }, _) => {
                format!(
                    "it was changed or damaged after the {} was read",
                    self.noun()
                )
            }
            _ => error.to_string(),
        }
    }
}

/// The refusal of the record of `source` for the fault `error`: the headline
/// names the holder and states the fault; the detail, for a fault of decoding
/// ([`RecordError::is_decoding_failure`]), states that the record may be of
/// another build of this release; the suggestion is the action that writes
/// the record again.
pub struct RecordRefused<'a> {
    /// The fault.
    pub error: &'a RecordError,
    /// The holder of the record.
    pub source: RecordHolder<'a>,
}

impl RecordHolder<'_> {
    /// The record of the refusal of this holder's record for the fault
    /// `error` ([`RecordRefused`]).
    pub fn record(self, error: &RecordError, s: &dyn Syntax) -> Diagnostic {
        Diagnostic::condition(
            &RecordRefused {
                error,
                source: self,
            },
            s,
        )
    }

    /// The code and the message, the headline and the suggestion in one
    /// sentence, for a C service of R8's interface, which returns them as its
    /// error.
    pub fn fault(self, error: &RecordError, s: &dyn Syntax) -> (&'static str, String) {
        let refused = RecordRefused {
            error,
            source: self,
        };
        let head = refused.headline(s);
        let head = head.trim_end_matches('.');
        let build = refused
            .build()
            .map(|b| format!("; the {b}"))
            .unwrap_or_default();
        (error.code(), format!("{head}{build}; {}", self.action()))
    }

    /// The message of [`RecordHolder::fault`] followed by its code in
    /// brackets, for a path that carries text alone.
    pub fn text(self, error: &RecordError, s: &dyn Syntax) -> String {
        let (code, message) = self.fault(error, s);
        format!("{message} [{code}]")
    }
}

impl RecordRefused<'_> {
    /// The possible cause of a fault of decoding, without its article: the
    /// record may be of another build of this release of rtemis-r8.
    fn build(&self) -> Option<String> {
        let is_shown = !matches!(self.source, RecordHolder::FileValue { .. });
        (is_shown && self.error.is_decoding_failure()).then(|| {
            format!(
                "record may be of another build of rtemis-r8 {}",
                env!("CARGO_PKG_VERSION")
            )
        })
    }
}

impl Condition for RecordRefused<'_> {
    fn code(&self) -> String {
        self.error.code().to_string()
    }
    fn kind(&self) -> StateKind {
        StateKind::File
    }
    fn severity(&self) -> Severity {
        Severity::Error
    }
    fn headline(&self, _s: &dyn Syntax) -> String {
        let (subject, verb) = self.source.subject();
        format!("{subject} {verb}: {}.", self.source.fault_text(self.error))
    }
    fn detail(&self, _s: &dyn Syntax) -> Option<String> {
        self.build().map(|b| format!("The {b}."))
    }
    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        vec![Suggestion::words(self.source.action())]
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::RSyntax;

    /// Each fault takes its code, and the record names the holder and the
    /// action that writes the record again.
    #[test]
    fn a_record_that_does_not_read_names_its_holder_and_its_code() {
        let v = env!("CARGO_PKG_VERSION");
        let d = RecordHolder::Package("somepkg").record(&RecordError::Checksum, &RSyntax);
        assert_eq!(d.code, "record_damaged");
        assert_eq!(d.kind, crate::diagnostic::Kind::File);
        assert_eq!(
            d.render(&RSyntax),
            "The declarations of package 'somepkg' do not read: the record's checksum does not match its content. [record_damaged]\n  Suggestion: reinstall 'somepkg'"
        );
        assert_eq!(
            RecordHolder::ColumnTypes.fault(&RecordError::ColumnTypesFormat(2), &RSyntax),
            (
                "record_format",
                format!(
                    "The record of column types does not read: the column types have record format 2; this rtemis-r8 {v} reads format {}; reinstall the package that gave the column types",
                    crate::record::FORMAT
                )
            )
        );
        let writer = RecordError::Writer("9.0.0".to_string());
        assert_eq!(
            RecordHolder::Pin.fault(&writer, &RSyntax).0,
            "record_writer_version"
        );
        assert_eq!(
            RecordHolder::FunctionEntry("area").text(&RecordError::Trailing, &RSyntax),
            format!(
                "The declaration of the function entry `area` does not read: bytes follow the record's last entry; the record may be of another build of rtemis-r8 {v}; reinstall the package against the installed R8 [record_damaged]"
            )
        );
        // A fault of decoding states its possible cause in the detail, after
        // the headline that states the fault.
        let d = RecordHolder::Package("somepkg").record(&RecordError::Trailing, &RSyntax);
        assert_eq!(
            d.render(&RSyntax),
            format!(
                "The declarations of package 'somepkg' do not read: bytes follow the record's last entry. [record_damaged]\nThe record may be of another build of rtemis-r8 {v}.\n  Suggestion: reinstall 'somepkg'"
            )
        );
        let of = RecordHolder::FileValue { is_directory: true };
        for (error, why) in [
            (
                RecordError::Trailing,
                "it was changed or damaged after the directory was read".to_string(),
            ),
            (
                RecordError::FileWriter("9.0.0".to_string()),
                format!("it was made with r8 9.0.0, and this is r8 {v}"),
            ),
        ] {
            assert_eq!(
                of.fault(&error, &RSyntax).1,
                format!(
                    "The value of the directory cannot be used: {why}; read the directory again by its path"
                )
            );
        }
        let d = RecordHolder::TypeObject.record(&RecordError::Magic, &RSyntax);
        assert_eq!(
            d.suggestions[0].text(&RSyntax),
            "declare the type again in this session"
        );
    }

    /// Every code is an entry of the catalog of the kind `file`.
    #[test]
    fn the_codes_of_a_record_are_in_the_catalog() {
        for e in [
            RecordError::Magic,
            RecordError::Writer(String::new()),
            RecordError::Truncated,
        ] {
            let entry = crate::diagnostic::catalog::record_entry(e.code())
                .unwrap_or_else(|| panic!("`{}` is not in the catalog", e.code()));
            assert_eq!(entry.kind, crate::diagnostic::Kind::File);
        }
    }
}
