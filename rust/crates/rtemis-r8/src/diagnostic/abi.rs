//! The refusal of a table of a package's compiled code that is of another
//! version or size of R8's interface than the installed R8's, an error of
//! state of the kind `stale` ([`AbiRefused`]): `abi_version_differs` for the
//! version of the exports table, `abi_size_differs` for the size of a table.
//! The value that R8 reads is the constant of [`crate::abi`].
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
    /// The headline and the suggestion in one sentence, followed by the code
    /// in brackets, for a path that carries text alone.
    pub fn text(&self, s: &dyn Syntax) -> String {
        let head = self.headline(s);
        format!(
            "{}; {} [{}]",
            head.trim_end_matches('.'),
            SUGGESTION,
            self.code()
        )
    }
}

/// The action that removes the difference.
const SUGGESTION: &str = "reinstall the package against the installed R8";

impl Condition for AbiRefused {
    fn code(&self) -> String {
        match self.table {
            AbiTable::Version => "abi_version_differs",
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
