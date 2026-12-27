//! The message of the unique columns of a table that an unpivot takes apart
//! ([`UniqueNotKept`], `unique_not_kept`): the result marks none of its columns `unique`.

use crate::diagnostic::{Diagnostic, Kind, Severity};
use crate::problem::{Syntax, and_list, listed_names};

/// The unique columns of a table whose mark the result of an unpivot leaves:
///
/// ```text
/// The column `id` is unique in `x`, and its values may repeat in the result, which has a row for every stacked column of each row of `x`. [unique_not_kept]
/// ```
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UniqueNotKept {
    /// The qualified name of the function, `R8::unpivot`.
    pub function: String,
    /// The unique columns of the table, in its order.
    pub columns: Vec<String>,
}

impl UniqueNotKept {
    /// Whether the table has no unique column.
    pub fn is_empty(&self) -> bool {
        self.columns.is_empty()
    }

    /// The message, of the severity `info` and the kind `types`, `None` where the table
    /// has no unique column.
    pub fn record(&self, s: &dyn Syntax) -> Option<Diagnostic> {
        if self.is_empty() {
            return None;
        }
        let names = and_list(&listed_names(&self.columns, s));
        let (what, their) = match self.columns.len() {
            1 => (format!("column {names} is"), "its"),
            _ => (format!("columns {names} are"), "their"),
        };
        let x = s.name("x");
        let headline = format!(
            "The {what} unique in {x}, and {their} values may repeat in the result, which has a row for every stacked column of each row of {x}."
        );
        Some(Diagnostic::checked(Diagnostic {
            function: Some(self.function.clone()),
            ..Diagnostic::new("unique_not_kept", Kind::Types, Severity::Info, headline)
        }))
    }
}
