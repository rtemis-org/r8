//! The message of the column types that an unpivot's value columns widen. A
//! value column stores the union of the types of its stacked columns, which
//! are of one kind ([`crate::table::join::union()`]), so that it admits the
//! cells of each; the message lists each stacked column whose type differs
//! from its value column's. It is of the severity `info` and the kind
//! `types`, whose condition class is `r8_types`:
//!
//! ```text
//! The value column `sbp` widens the type of 1 stacked column. [unpivot_types]
//!   `sbp_v3` in `sbp`: double [50, 250] to double [0, 300]
//! ```
//!
//! With `drop_missing` and one value column, which then admits no missing
//! cell, a stacked column's type is compared in the form that admits none. The
//! types follow from the call and the table's types alone. A host raises the
//! message after each unpivot that widens a type, under the throttle of its
//! kind, and one message for the calls that its command counted
//! ([`crate::diagnostic::types::repeated()`]).
//!
//! spec: R8/reshape#the-result

use crate::diagnostic::{Diagnostic, Kind, Severity};
use crate::ir::FieldType;
use crate::ir::notation::column_notation;
use crate::message::pluralize;
use crate::problem::{Syntax, and_list};

/// A stacked column whose type differs from the type of its value column.
#[derive(Debug, Clone, PartialEq)]
pub struct TypeChange {
    /// The stacked column.
    pub column: String,
    /// The value column.
    pub value: String,
    /// The stacked column's type.
    pub from: FieldType,
    /// The value column's type.
    pub to: FieldType,
    /// Whether the type of a table marks the column `sensitive`.
    pub sensitive: bool,
}

/// The column types that one unpivot's value columns widen.
#[derive(Debug, Clone, PartialEq)]
pub struct UnpivotTypes {
    /// The qualified name of the function, `R8::unpivot`.
    pub function: String,
    /// The stacked columns whose types differ from their value columns', in
    /// the order of the value columns and of `columns`.
    pub changes: Vec<TypeChange>,
}

impl UnpivotTypes {
    /// Whether the value columns widen no type.
    pub fn is_empty(&self) -> bool {
        self.changes.is_empty()
    }

    /// The message, `None` where the value columns widen no type.
    pub fn record(&self, s: &dyn Syntax) -> Option<Diagnostic> {
        if self.is_empty() {
            return None;
        }
        let mut values: Vec<&str> = Vec::new();
        for c in &self.changes {
            if !values.contains(&c.value.as_str()) {
                values.push(&c.value);
            }
        }
        let n = self.changes.len() as u64;
        let stacked = pluralize(n, "stacked column", "stacked columns");
        let headline = match values.as_slice() {
            [one] => format!(
                "The value column {} widens the {} of {stacked}.",
                s.name(one),
                if n == 1 { "type" } else { "types" }
            ),
            _ => {
                let names: Vec<String> = values.iter().map(|v| s.name(v)).collect();
                format!(
                    "The value columns {} widen the types of {stacked}.",
                    and_list(&names)
                )
            }
        };
        let detail: Vec<String> = self
            .changes
            .iter()
            .map(|c| {
                format!(
                    "  {} in {}: {} to {}",
                    s.name(&c.column),
                    s.name(&c.value),
                    column_notation(&c.from, c.sensitive, s),
                    column_notation(&c.to, c.sensitive, s)
                )
            })
            .collect();
        Some(Diagnostic::checked(Diagnostic {
            code: "unpivot_types".to_string(),
            kind: Kind::Types,
            severity: Severity::Info,
            function: Some(self.function.clone()),
            headline,
            detail: Some(detail.join("\n")),
            expected: None,
            received: None,
            suggestions: Vec::new(),
            problems: Vec::new(),
            cause: None,
        }))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::{Bound, DoubleType};
    use crate::problem::r::RSyntax;

    fn double(min: f64, max: f64) -> FieldType {
        FieldType::Double(DoubleType {
            lower: Some(Bound::inclusive(min)),
            upper: Some(Bound::inclusive(max)),
            ..Default::default()
        })
    }

    #[test]
    fn the_message_lists_each_stacked_column_whose_type_its_value_column_widens() {
        let t = UnpivotTypes {
            function: "R8::unpivot".into(),
            changes: vec![TypeChange {
                column: "sbp_v3".into(),
                value: "sbp".into(),
                from: double(50.0, 250.0),
                to: double(0.0, 300.0),
                sensitive: false,
            }],
        };
        let d = t.record(&RSyntax).unwrap();
        assert_eq!(d.code, "unpivot_types");
        assert_eq!(d.kind.classes(d.severity), &["r8_types"]);
        assert_eq!(
            d.headline,
            "The value column `sbp` widens the type of 1 stacked column."
        );
        let detail = d.detail.unwrap();
        assert!(detail.starts_with("  `sbp_v3` in `sbp`: "), "{detail}");
        let none = UnpivotTypes {
            function: "R8::unpivot".into(),
            changes: Vec::new(),
        };
        assert!(none.record(&RSyntax).is_none());
    }
}
