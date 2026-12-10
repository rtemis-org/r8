//! The summary of the messages of the kind `types` that a host's command
//! counted: the column types that a join changes (`join_types`), that an
//! unpivot's value columns widen (`unpivot_types`), that a pivot makes optional
//! (`pivot_types`), and that a conversion to a table type replaces
//! (`convert_replaced`). A host raises each such
//! message under the throttle of its kind, counts a call of a function whose
//! message its command has printed, and raises one message for the counted
//! calls when the command ends:
//!
//! ```text
//! Column types changed in 999 further calls of `r8join()`. [types_repeated]
//! ```
//!
//! spec: R8/joins#the-result, R8/reshape#the-result

use crate::diagnostic::call::call;
use crate::diagnostic::{Diagnostic, Kind, Severity};
use crate::message::pluralize;
use crate::problem::Syntax;

/// The message of the calls of the kind `types` that a command counted, each
/// function with its number of calls, in the order of their first call:
/// `None` where it counted none.
pub fn repeated(calls: &[(String, u64)], s: &dyn Syntax) -> Option<Diagnostic> {
    let total: u64 = calls.iter().map(|(_, n)| n).sum();
    let further = |n: u64| pluralize(n, "further call", "further calls");
    let function = |f: &str| format!("`{}`", s.call(&call(f, &[])));
    let (function_name, headline, detail) = match calls {
        [] => return None,
        [(f, n)] => (
            Some(f.clone()),
            format!(
                "Column types changed in {} of {}.",
                further(*n),
                function(f)
            ),
            None,
        ),
        _ => (
            None,
            format!("Column types changed in {}.", further(total)),
            Some(
                calls
                    .iter()
                    .map(|(f, n)| format!("  {}: {}", function(f), further(*n)))
                    .collect::<Vec<_>>()
                    .join("\n"),
            ),
        ),
    };
    Some(Diagnostic {
        code: "types_repeated".to_string(),
        kind: Kind::Types,
        severity: Severity::Info,
        function: function_name,
        headline,
        detail,
        expected: None,
        received: None,
        suggestions: Vec::new(),
        problems: Vec::new(),
        cause: None,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::r::RSyntax;

    #[test]
    fn counted_calls_are_one_message() {
        let d = repeated(&[("R8::join".into(), 3)], &RSyntax).unwrap();
        assert_eq!(d.code, "types_repeated");
        assert_eq!(
            d.headline,
            "Column types changed in 3 further calls of `r8join()`."
        );
        let d = repeated(
            &[("R8::join".into(), 2), ("R8::unpivot".into(), 1)],
            &RSyntax,
        )
        .unwrap();
        assert_eq!(d.headline, "Column types changed in 3 further calls.");
        assert_eq!(
            d.detail.as_deref(),
            Some("  `r8join()`: 2 further calls\n  `r8unpivot()`: 1 further call")
        );
        assert!(repeated(&[], &RSyntax).is_none());
    }
}
