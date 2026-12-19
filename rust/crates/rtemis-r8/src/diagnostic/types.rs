//! The summary of the messages of the kind `types` that a host's command
//! counted: the column types that a join changes (`join_types`), that an
//! unpivot's value columns widen (`unpivot_types`), that a pivot makes optional
//! (`pivot_types`), and that a conversion to a table type replaces
//! (`convert_replaced`), and the type that a selection leaves
//! ([`TypeChanged`], `type_changed`). A host raises each such
//! message under the throttle of its kind, counts a call of a function whose
//! message its command has printed, and raises one message for the counted
//! calls when the command ends:
//!
//! ```text
//! Column types changed in 999 further calls of `r8join()`. [types_repeated]
//! ```
//!
//! spec: R8/joins#the-result, R8/reshape#the-result

use crate::diagnostic::{Diagnostic, Kind, Severity};
use crate::ir::TableDef;
use crate::problem::{Syntax, and_list};

/// The type that a selection of the columns of a value of a named table type
/// leaves: its result lacks a required column of the type, so it is a raven,
/// and the message names the type and the columns:
///
/// ```text
/// The result is a raven: it lacks column `id`, which `global::Visit` requires. [type_changed]
/// ```
///
/// spec: R8/raven#operations
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypeChanged {
    /// The qualified name of the function of the call, such as `R8::select`.
    pub function: String,
    /// The qualified name of the type that the result leaves.
    pub type_name: String,
    /// The required columns of the type that the result lacks, in declared
    /// order.
    pub lacking: Vec<String>,
}

impl TypeChanged {
    /// The type change of a selection of a value of the type `def`, named
    /// `type_name`, whose result holds the column of `def` at position `j`
    /// where `kept(j)`; `None` where it holds every required column, and
    /// keeps the type.
    pub fn of_selection(
        function: &str,
        def: &TableDef,
        type_name: &str,
        kept: &dyn Fn(usize) -> bool,
    ) -> Option<TypeChanged> {
        let lacking: Vec<String> = def
            .columns
            .iter()
            .enumerate()
            .filter(|&(j, c)| c.required && !kept(j))
            .map(|(_, c)| c)
            .map(|c| c.name.to_string())
            .collect();
        (!lacking.is_empty()).then(|| TypeChanged {
            function: function.to_string(),
            type_name: type_name.to_string(),
            lacking,
        })
    }

    /// The message.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let names: Vec<String> = self.lacking.iter().map(|c| s.name(c)).collect();
        let headline = format!(
            "The result is a raven: it lacks {} {}, which `{}` requires.",
            if names.len() == 1 {
                "column"
            } else {
                "columns"
            },
            and_list(&names),
            self.type_name
        );
        Diagnostic {
            code: "type_changed".to_string(),
            kind: Kind::Types,
            severity: Severity::Info,
            function: Some(self.function.clone()),
            headline,
            detail: None,
            expected: None,
            received: None,
            suggestions: Vec::new(),
            problems: Vec::new(),
            cause: None,
        }
        .checked()
    }
}

/// The message of the calls of the kind `types` that a command counted, each
/// function with its number of calls, in the order of their first call:
/// `None` where it counted none.
pub fn repeated(calls: &[(String, u64)], s: &dyn Syntax) -> Option<Diagnostic> {
    Diagnostic::summary(
        "types_repeated",
        Kind::Types,
        calls,
        true,
        s,
        |f, further| match f {
            Some(f) => format!("Column types changed in {further} of {f}."),
            None => format!("Column types changed in {further}."),
        },
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::r::RSyntax;

    #[test]
    fn a_selection_without_a_required_column_names_the_type_and_the_columns() {
        let def: TableDef = crate::ir::json::test_support::from_value(
            serde_json::json!({
                "name": "Visit", "version": 1, "open": true,
                "columns": [
                    {"name": "id", "type": {"kind": "integer"}},
                    {"name": "arm", "type": {"kind": "character"}},
                    {"name": "lean", "type": {"kind": "double"}, "required": false},
                ],
            }),
            &crate::rules::NoLookup,
        )
        .unwrap();
        // Each test reads the column of `def` at its position.
        let kept = |j: usize| def.columns[j].name.as_str() == "arm";
        let t = TypeChanged::of_selection("R8::select", &def, "global::Visit", &kept).unwrap();
        assert_eq!(t.lacking, ["id"]);
        let d = t.record(&RSyntax);
        assert_eq!(d.code, "type_changed");
        assert_eq!(
            d.headline,
            "The result is a raven: it lacks column `id`, which `global::Visit` requires."
        );
        let none = |_: usize| false;
        let t = TypeChanged::of_selection("R8::select", &def, "global::Visit", &none).unwrap();
        assert_eq!(
            t.record(&RSyntax).headline,
            "The result is a raven: it lacks columns `id` and `arm`, which `global::Visit` requires."
        );
        // An optional column is no required one.
        let all = |j: usize| def.columns[j].name.as_str() != "lean";
        assert!(TypeChanged::of_selection("R8::select", &def, "global::Visit", &all).is_none());
    }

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
