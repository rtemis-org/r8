//! What `r8nan_to_missing()` states of the cells that it changes: the message
//! `nan_made_missing`.

use crate::diagnostic::{Diagnostic, Kind, Severity};
use crate::message::{group_digits, pluralize};
use crate::problem::{Syntax, and_list};

/// The most columns that the message names.
const SHOWN: usize = 6;

/// The columns in which a call makes `NaN` a missing value, for the message
/// `nan_made_missing`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NanMadeMissing {
    /// Each column that held a `NaN`, with the number of these cells, in the order of the
    /// call.
    pub columns: Vec<(String, u64)>,
    /// The rows of the table.
    pub rows: u64,
}

impl NanMadeMissing {
    /// The message.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let rows = pluralize(self.rows, "row", "rows");
        let few = match self.columns.len() > SHOWN {
            true => SHOWN - 1,
            false => SHOWN,
        };
        let mut parts: Vec<String> = (self.columns.iter().take(few))
            .map(|(name, n)| format!("{} of {rows} of {}", group_digits(*n), s.name(name)))
            .collect();
        if self.columns.len() > few {
            let others = group_digits((self.columns.len() - few) as u64);
            parts.push(format!("in {others} other columns"));
        }
        let headline = format!("NaN became missing in {}.", and_list(&parts));
        Diagnostic {
            function: Some("R8::nan_to_missing".to_string()),
            ..Diagnostic::new("nan_made_missing", Kind::Types, Severity::Info, headline)
        }
        .checked()
    }
}
