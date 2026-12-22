//! The message of the column types that a join's result changes. A column of
//! a table whose rows the result may lack, `y` in a left join, `x` in a right
//! join, and both in a full join, unless `must_match` requires those rows to
//! match, stores the optional form of its type; the key of a right and a full
//! join, which holds the cells of `y` at the rows that only `y` has, stores
//! the union of the two keys' types (`result`). The message
//! lists each column whose stored type differs from its type in its table,
//! counts the rows that match none, and names the arguments that keep the
//! types. It is of the severity `info` and the kind `types`, whose condition
//! class is `r8_types`:
//!
//! ```text
//! The join changes the types of 2 columns. [join_types]
//!   `age` of `y`: double [0, Inf) to optional double [0, Inf)
//!   `id`, a key: integer [1, Inf) to integer [0, Inf)
//!   1 row of `x` matches no row of `y`, and 2 rows of `y` match no row of `x`.
//!   Suggestion: r8join(x, y, by, how = "full", must_match = "both") requires every row of both tables to match, and keeps the types
//!   Suggestion: r8join(x, y, by, how = "inner") keeps the rows that match, and the types
//! ```
//!
//! The types follow from the call and the two tables' types, so a join whose
//! rows all match changes them too, and the count says so. A host raises the
//! message after each join that changes a type, under the throttle of its
//! kind: a call of a function whose message the host's command has printed is
//! counted, and one message states the counted calls when the command ends
//! ([`crate::diagnostic::types::repeated()`]).
//!
//! spec: R8/joins#the-result

use super::{Given, MustMatch, Side};
use crate::diagnostic::call::CallExpr;
use crate::diagnostic::{Diagnostic, Kind, Severity, Suggestion};
use crate::ir::FieldType;
use crate::ir::notation::column_notation;
use crate::message::pluralize;
use crate::problem::Syntax;

/// A column of a join's result whose stored type differs from its type in
/// its table.
#[derive(Debug, Clone, PartialEq)]
pub struct TypeChange {
    /// The column's name in the result.
    pub name: String,
    /// The table of the column, `None` for a key, whose cells come from both.
    pub table: Option<Side>,
    /// The column's type in its table, that of `x` for a key.
    pub from: FieldType,
    /// The type that the result stores.
    pub to: FieldType,
    /// Whether the type of a table marks the column `sensitive`.
    pub sensitive: bool,
}

/// The column types that one join's result changes, with the counts of the
/// rows that match none.
#[derive(Debug, Clone, PartialEq)]
pub struct JoinTypes {
    /// The qualified name of the function, `R8::join`.
    pub function: String,
    /// The arguments of the call that a suggested call repeats.
    pub given: Given,
    /// The call's `must_match`.
    pub must_match: MustMatch,
    /// The columns whose types change, in the order of the result.
    pub changes: Vec<TypeChange>,
    /// The rows of `x` that match no row of `y`.
    pub x_unmatched: u64,
    /// The rows of `y` that match no row of `x`, counted where the call may
    /// hold rows of `y` alone, a right and a full join; 0 in the others, which
    /// change no column of `x`.
    pub y_unmatched: u64,
}

impl JoinTypes {
    /// Whether the result changes no type.
    pub fn is_empty(&self) -> bool {
        self.changes.is_empty()
    }

    /// The message, `None` where the result changes no type.
    pub fn record(&self, s: &dyn Syntax) -> Option<Diagnostic> {
        if self.is_empty() {
            return None;
        }
        let n = self.changes.len();
        let headline = if n == 1 {
            "The join changes the type of 1 column.".to_string()
        } else {
            format!("The join changes the types of {n} columns.")
        };
        let mut detail: Vec<String> = self
            .changes
            .iter()
            .map(|c| {
                let label = match c.table {
                    Some(t) => format!("{} of {}", s.name(&c.name), s.name(t.name())),
                    None => format!("{}, a key", s.name(&c.name)),
                };
                let text = |t| column_notation(t, c.sensitive, s);
                format!("  {label}: {} to {}", text(&c.from), text(&c.to))
            })
            .collect();
        // The columns of `y` change where rows of `x` may match none, and the
        // columns of `x` and the keys where rows of `y` may.
        let of_y = self.changes.iter().any(|c| c.table == Some(Side::Y));
        let of_x = self.changes.iter().any(|c| c.table != Some(Side::Y));
        let unmatched = |side: Side, n: u64| {
            let (a, b) = (s.name(side.name()), s.name(side.other().name()));
            match n {
                0 => format!("every row of {a} matches a row of {b}"),
                1 => format!("1 row of {a} matches no row of {b}"),
                n => format!("{} of {a} match no row of {b}", pluralize(n, "row", "rows")),
            }
        };
        let parts: Vec<String> = [
            of_y.then(|| unmatched(Side::X, self.x_unmatched)),
            of_x.then(|| unmatched(Side::Y, self.y_unmatched)),
        ]
        .into_iter()
        .flatten()
        .collect();
        let counts = parts.join(", and ");
        let mut chars = counts.chars();
        if let Some(first) = chars.next() {
            detail.push(format!("  {}{}.", first.to_uppercase(), chars.as_str()));
        }
        // The `must_match` that keeps every type: the rows of `x` matched where
        // the columns of `y` change, and those of `y` where those of `x` or the
        // keys do, beside what the call requires.
        let x = of_y || self.must_match.of(Side::X);
        let y = of_x || self.must_match.of(Side::Y);
        let (keep, whose) = match (x, y) {
            (true, true) => (
                MustMatch::Both,
                "every row of both tables to match".to_string(),
            ),
            (true, false) => (
                MustMatch::X,
                format!(
                    "every row of {} to match a row of {}",
                    s.name("x"),
                    s.name("y")
                ),
            ),
            _ => (
                MustMatch::Y,
                format!(
                    "every row of {} to match a row of {}",
                    s.name("y"),
                    s.name("x")
                ),
            ),
        };
        Some(Diagnostic {
            code: "join_types".to_string(),
            kind: Kind::Types,
            severity: Severity::Info,
            function: Some(self.function.clone()),
            headline,
            detail: Some(detail.join("\n")),
            expected: None,
            received: None,
            suggestions: vec![
                Suggestion::call(
                    self.given
                        .call(&[("must_match", CallExpr::from(keep.name()))]),
                    format!("requires {whose}, and keeps the types"),
                ),
                Suggestion::call(
                    self.given.call(&[("how", CallExpr::from("inner"))]),
                    "keeps the rows that match, and the types",
                ),
            ],
            problems: Vec::new(),
            cause: None,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::{Bound, DoubleType, IntegerType};
    use crate::problem::r::RSyntax;
    use crate::table::join::How;

    fn double_min0() -> FieldType {
        FieldType::Double(DoubleType {
            lower: Some(Bound::inclusive(0.0)),
            ..Default::default()
        })
    }

    fn integer_min(min: i32) -> FieldType {
        FieldType::Integer(IntegerType {
            min: Some(min),
            ..Default::default()
        })
    }

    fn optional(t: FieldType) -> FieldType {
        FieldType::Option { inner: Box::new(t) }
    }

    fn types(how: How, changes: Vec<TypeChange>, x: u64, y: u64) -> JoinTypes {
        JoinTypes {
            function: "R8::join".into(),
            given: Given::of_join(how, Box::new(["id".into()]), None, false),
            must_match: MustMatch::None,
            changes,
            x_unmatched: x,
            y_unmatched: y,
        }
    }

    #[test]
    fn a_left_join_lists_the_columns_of_y_and_the_rows_of_x_that_match_none() {
        let t = types(
            How::Left,
            vec![TypeChange {
                name: "age".into(),
                table: Some(Side::Y),
                from: double_min0(),
                to: optional(double_min0()),
                sensitive: false,
            }],
            1,
            0,
        );
        let d = t.record(&RSyntax).unwrap();
        assert_eq!(d.code, "join_types");
        assert_eq!(d.kind.classes(d.severity), &["r8_types"]);
        assert_eq!(d.headline, "The join changes the type of 1 column.");
        let detail = d.detail.unwrap();
        let lines: Vec<&str> = detail.lines().collect();
        assert_eq!(lines.len(), 2);
        assert!(lines[0].starts_with("  `age` of `y`: "), "{detail}");
        assert!(lines[0].contains(" to optional "), "{detail}");
        assert_eq!(lines[1], "  1 row of `x` matches no row of `y`.");
        let said: Vec<String> = d.suggestions.iter().map(|g| g.text(&RSyntax)).collect();
        assert!(
            said[0].contains("must_match = \"x\"") && said[0].contains("every row of `x`"),
            "{said:?}"
        );
        assert!(said[1].contains("how = \"inner\""), "{said:?}");
    }

    #[test]
    fn a_full_join_names_the_key_and_requires_both_tables_to_match() {
        let t = types(
            How::Full,
            vec![
                TypeChange {
                    name: "id".into(),
                    table: None,
                    from: integer_min(1),
                    to: integer_min(0),
                    sensitive: false,
                },
                TypeChange {
                    name: "b".into(),
                    table: Some(Side::Y),
                    from: double_min0(),
                    to: optional(double_min0()),
                    sensitive: false,
                },
            ],
            0,
            2,
        );
        let d = t.record(&RSyntax).unwrap();
        assert_eq!(d.headline, "The join changes the types of 2 columns.");
        let detail = d.detail.unwrap();
        assert!(detail.starts_with("  `id`, a key: "), "{detail}");
        assert!(detail.ends_with(
            "  Every row of `x` matches a row of `y`, and 2 rows of `y` match no row of `x`."
        ));
        let said = d.suggestions[0].text(&RSyntax);
        assert!(
            said.contains("how = \"full\"") && said.contains("must_match = \"both\""),
            "{said}"
        );
    }

    #[test]
    fn a_result_that_changes_no_type_has_no_message() {
        assert!(
            types(How::Left, Vec::new(), 3, 0)
                .record(&RSyntax)
                .is_none()
        );
    }
}
