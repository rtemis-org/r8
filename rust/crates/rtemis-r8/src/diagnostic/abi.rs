//! The refusal of a table of R8's interface whose version or size differs
//! between a package's compiled code and the installed R8, an error of state
//! of the kind `stale` ([`AbiRefused`]): `abi_version_differs` for the ABI
//! version, `abi_size_differs` for the size of a table. R8 refuses a
//! package's tables, and the package's compiled code (`rtemis-r8-api`)
//! refuses R8's API table and reader. The value that the reader of a table
//! reads is the constant of [`crate::abi`].
//!
//! spec: R8/class-system#c-interface

use super::{Condition, Severity, StateKind, Suggestion};
use crate::abi;
use crate::problem::Syntax;

/// The table, or the member of the exports table, whose value differs.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AbiTable {
    /// The ABI version that the exports table states (`abi_version`).
    Version,
    /// The size of the exports table (`R8Exports`).
    Exports,
    /// The stride of the codec tables (`R8Codec`).
    Codecs,
    /// The stride of the impl entries (`impl_size`, `R8ImplEntry`).
    ImplEntries,
    /// The stride of the function entries (`function_size`,
    /// `R8FunctionEntry`).
    FunctionEntries,
    /// The codec table of this 1-based position, whose size differs from the
    /// first codec table's, the value R8 reads.
    Codec(usize, usize),
    /// The ABI version of the package's compiled code, of which the installed
    /// R8 provides no API table (`r8_api()` returns `NULL`).
    ApiVersion,
    /// The size of R8's API table (`R8Api`), which the package reads.
    Api,
    /// The size of the reader that R8 lends to a codec (`R8Reader`), which
    /// the package reads.
    Reader,
}

/// A table of a package's compiled code that R8 refuses: `found` is the value
/// the table states.
#[derive(Debug, Clone, Copy)]
pub struct AbiRefused {
    /// The table or member whose value differs.
    pub table: AbiTable,
    /// The value the package's table states.
    pub found: usize,
}

impl AbiRefused {
    /// `self`, `s` -> the headline and the suggestion in one sentence, for a
    /// path that carries the code apart, such as the error of
    /// `rtemis-r8-api`. spec: R8/class-system#c-interface
    pub fn sentence(&self, s: &dyn Syntax) -> String {
        format!("{}; {}", self.headline(s).trim_end_matches('.'), SUGGESTION)
    }

    /// The headline and the suggestion in one sentence, followed by the code
    /// in brackets, for a path that carries text alone.
    pub fn text(&self, s: &dyn Syntax) -> String {
        format!("{} [{}]", self.sentence(s), self.code())
    }
}

/// The action that removes the difference.
const SUGGESTION: &str = "reinstall the package against the installed R8";

impl Condition for AbiRefused {
    fn code(&self) -> String {
        match self.table {
            AbiTable::Version | AbiTable::ApiVersion => "abi_version_differs",
            _ => "abi_size_differs",
        }
        .to_string()
    }
    fn kind(&self) -> StateKind {
        StateKind::Stale
    }
    fn severity(&self) -> Severity {
        Severity::Error
    }
    fn headline(&self, _s: &dyn Syntax) -> String {
        let found = self.found;
        let (subject, verb, reads) = match self.table {
            AbiTable::Version => {
                return format!(
                    "The package's compiled code was built against R8's ABI version {found}; this R8 provides version {}.",
                    abi::ABI_VERSION
                );
            }
            AbiTable::Exports => ("table of exports", "has", abi::EXPORTS_SIZE),
            AbiTable::Codecs => ("codec tables", "have", abi::CODEC_SIZE),
            AbiTable::ImplEntries => ("impl entries", "have", abi::IMPL_ENTRY_SIZE),
            AbiTable::FunctionEntries => ("function entries", "have", abi::FUNCTION_ENTRY_SIZE),
            AbiTable::Codec(i, first) => {
                return format!(
                    "The package's codec table {i} has {found} bytes; its first has {first}."
                );
            }
            AbiTable::ApiVersion => {
                return format!(
                    "The package's compiled code was built against R8's ABI version {found}; this R8 provides no API of that version."
                );
            }
            AbiTable::Api => {
                return format!(
                    "This R8's API table has {found} bytes; the package's compiled code reads {}.",
                    abi::API_SIZE
                );
            }
            AbiTable::Reader => {
                return format!(
                    "The reader that this R8 lends has {found} bytes; the package's compiled code reads {}.",
                    abi::READER_SIZE
                );
            }
        };
        format!("The package's {subject} {verb} {found} bytes; this R8 reads {reads}.")
    }
    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        vec![Suggestion::words(SUGGESTION)]
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::{Diagnostic, Kind};
    use crate::problem::RSyntax;

    /// Each table takes its code, names both values, and asks to reinstall
    /// the package.
    #[test]
    fn a_table_of_another_interface_names_both_values_and_its_code() {
        let text = |table, found| AbiRefused { table, found }.text(&RSyntax);
        assert_eq!(
            text(AbiTable::Version, 0),
            format!(
                "The package's compiled code was built against R8's ABI version 0; this R8 provides version {}; reinstall the package against the installed R8 [abi_version_differs]",
                abi::ABI_VERSION
            )
        );
        assert_eq!(
            text(AbiTable::Exports, 8),
            format!(
                "The package's table of exports has 8 bytes; this R8 reads {}; reinstall the package against the installed R8 [abi_size_differs]",
                abi::EXPORTS_SIZE
            )
        );
        assert_eq!(
            text(AbiTable::ImplEntries, 8),
            format!(
                "The package's impl entries have 8 bytes; this R8 reads {}; reinstall the package against the installed R8 [abi_size_differs]",
                abi::IMPL_ENTRY_SIZE
            )
        );
        assert_eq!(
            text(AbiTable::ApiVersion, 2),
            "The package's compiled code was built against R8's ABI version 2; this R8 provides no API of that version; reinstall the package against the installed R8 [abi_version_differs]"
        );
        assert_eq!(
            AbiRefused {
                table: AbiTable::Api,
                found: 8
            }
            .sentence(&RSyntax),
            format!(
                "This R8's API table has 8 bytes; the package's compiled code reads {}; reinstall the package against the installed R8",
                abi::API_SIZE
            )
        );
        assert_eq!(
            text(AbiTable::Reader, 8),
            format!(
                "The reader that this R8 lends has 8 bytes; the package's compiled code reads {}; reinstall the package against the installed R8 [abi_size_differs]",
                abi::READER_SIZE
            )
        );
        assert_eq!(
            text(AbiTable::Codec(3, 48), 40),
            "The package's codec table 3 has 40 bytes; its first has 48; reinstall the package against the installed R8 [abi_size_differs]"
        );
        let d = Diagnostic::condition(
            &AbiRefused {
                table: AbiTable::Codecs,
                found: 8,
            },
            &RSyntax,
        );
        assert_eq!(d.kind, Kind::Stale);
        assert_eq!(d.code, "abi_size_differs");
    }
}
