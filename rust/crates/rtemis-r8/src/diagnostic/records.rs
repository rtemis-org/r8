//! The refusal of a record that does not read, an error of state of the kind
//! `file` ([`RecordRefused`]): the record's holder, its fault
//! ([`crate::record::RecordError`]), and the action that writes the record
//! again. The code is the fault's: `record_format`, `record_writer_version`,
//! or `record_damaged` ([`crate::record::RecordError::code`]).
//!
//! spec: R8/class-system#declaration-record

use super::{Condition, Diagnostic, Severity, StateKind, Suggestion};
use crate::problem::Syntax;
use crate::record::RecordError;

/// The holder of a record that does not read, as its message names it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RecordSource<'a> {
    /// The declarations of the installed package of this name.
    Package(&'a str),
    /// The declarations that a type object declared outside a package carries.
    TypeObject,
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
}

impl RecordSource<'_> {
    /// The subject of the headline, capitalized, and its verb's form of "does
    /// not read".
    fn subject(&self) -> (String, &'static str) {
        match self {
            RecordSource::Package(p) => {
                (format!("The declarations of package '{p}'"), "do not read")
            }
            RecordSource::TypeObject => (
                "The declarations that the type object carries".to_string(),
                "do not read",
            ),
            RecordSource::ColumnTypes => {
                ("The record of column types".to_string(), "does not read")
            }
            RecordSource::Exports => (
                "The record of the exports table".to_string(),
                "does not read",
            ),
            RecordSource::ImplSignature => (
                "The signature of an impl entry".to_string(),
                "does not read",
            ),
            RecordSource::FunctionEntry(name) => (
                format!("The declaration of the function entry `{name}`"),
                "does not read",
            ),
            RecordSource::Pin => ("The record to pin".to_string(), "does not read"),
        }
    }

    /// The action that writes the record again, in lowercase without a
    /// period.
    fn action(&self) -> String {
        match self {
            RecordSource::Package(p) => format!("reinstall '{p}'"),
            RecordSource::TypeObject => "declare the type again in this session".to_string(),
            RecordSource::ColumnTypes => {
                "reinstall the package that gave the column types".to_string()
            }
            RecordSource::Exports
            | RecordSource::ImplSignature
            | RecordSource::FunctionEntry(_) => {
                "reinstall the package against the installed R8".to_string()
            }
            RecordSource::Pin => "reinstall the caller's package".to_string(),
        }
    }
}

/// The refusal of the record of `source` for the fault `error`: the headline
/// names the holder and states the fault, and, for a fault of decoding
/// ([`RecordError::is_decoding_fault`]), that the record may be of another
/// build of this release; the suggestion is the action that writes the record
/// again.
pub struct RecordRefused<'a> {
    /// The fault.
    pub error: &'a RecordError,
    /// The holder of the record.
    pub source: RecordSource<'a>,
}

impl RecordSource<'_> {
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
        let head = RecordRefused {
            error,
            source: self,
        }
        .headline(s);
        let head = head.trim_end_matches('.');
        (error.code(), format!("{head}; {}", self.action()))
    }

    /// The message of [`RecordSource::fault`] followed by its code in
    /// brackets, for a path that carries text alone.
    pub fn text(self, error: &RecordError, s: &dyn Syntax) -> String {
        let (code, message) = self.fault(error, s);
        format!("{message} [{code}]")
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
        let build = if self.error.is_decoding_fault() {
            format!(
                "; the record may be of another build of rtemis-r8 {}",
                env!("CARGO_PKG_VERSION")
            )
        } else {
            String::new()
        };
        format!("{subject} {verb}: {}{build}.", self.error)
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
        let d = RecordSource::Package("somepkg").record(&RecordError::Checksum, &RSyntax);
        assert_eq!(d.code, "record_damaged");
        assert_eq!(d.kind, crate::diagnostic::Kind::File);
        assert_eq!(
            d.render(&RSyntax),
            "The declarations of package 'somepkg' do not read: the record's checksum does not match its content. [record_damaged]\n  Suggestion: reinstall 'somepkg'"
        );
        assert_eq!(
            RecordSource::ColumnTypes.fault(&RecordError::ColumnTypesFormat(2), &RSyntax),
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
            RecordSource::Pin.fault(&writer, &RSyntax).0,
            "record_writer_version"
        );
        assert_eq!(
            RecordSource::FunctionEntry("area").text(&RecordError::Trailing, &RSyntax),
            format!(
                "The declaration of the function entry `area` does not read: bytes follow the record's last entry; the record may be of another build of rtemis-r8 {v}; reinstall the package against the installed R8 [record_damaged]"
            )
        );
        let d = RecordSource::TypeObject.record(&RecordError::Magic, &RSyntax);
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
