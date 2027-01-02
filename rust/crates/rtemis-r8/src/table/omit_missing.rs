//! The rows of a table without a missing value in some of its columns: the cells that
//! `r8omit_missing()` and `r8require_nonmissing()` find missing, column by column
//! ([`Gaps`]), the types of the columns without them ([`never_missing()`]), the message
//! `rows_omitted`, and the refusal `cells_missing`.

use crate::diagnostic::call::{CallExpr, call, reference};
use crate::diagnostic::{
    Diagnostic, MISSING_VALUES, Object, PairKind, Received, Refusal, Severity, Suggestion,
};
use crate::ir::FieldType;
use crate::memory::{MemoryRefusal, try_with_capacity, try_zeros};
use crate::message::{group_digits, pluralize};
use crate::metadata::{ColumnKind, Distinct, Part, TableMetadata};
use crate::problem::{Syntax, and_list};

/// The qualified name of the function that leaves out the rows with a missing value.
pub const OMIT: &str = "R8::omit_missing";

/// The qualified name of the function that refuses a missing value.
pub const REQUIRE: &str = "R8::require_nonmissing";

/// The most columns that a message names.
const SHOWN: usize = 6;

/// A column with missing values in a call.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Gap {
    /// The position of the column in the table, from 0.
    column: usize,
    /// The number of its missing values.
    count: u64,
    /// The first row of one, from 0.
    first: u64,
}

/// The missing values of the columns that a call takes, which a host adds one column
/// after another ([`Gaps::add()`]).
#[derive(Debug)]
pub struct Gaps {
    /// Whether each row has a missing value in a column added.
    rows: Vec<bool>,
    columns: Vec<Gap>,
}

impl Gaps {
    /// The missing values of no column yet, of a table of `rows` rows.
    pub fn new(rows: usize) -> Result<Gaps, MemoryRefusal> {
        Ok(Gaps {
            rows: try_zeros(rows, "the rows with a missing value")?,
            columns: Vec::new(),
        })
    }

    /// Adds the column at `column`, whose missing values `cells` gives: it calls its
    /// argument with the row of each, from 0, in order.
    pub fn add(&mut self, column: usize, cells: impl FnOnce(&mut dyn FnMut(usize))) {
        let (rows, mut count, mut first) = (&mut self.rows, 0, 0);
        cells(&mut |row| {
            if count == 0 {
                first = row as u64;
            }
            count += 1;
            rows[row] = true;
        });
        if count > 0 {
            self.columns.push(Gap {
                column,
                count,
                first,
            });
        }
    }

    /// The positions of the rows without a missing value, in order; `None` where that is
    /// every row.
    pub fn kept(&self) -> Result<Option<Vec<u32>>, MemoryRefusal> {
        if self.columns.is_empty() {
            return Ok(None);
        }
        let n = self.rows.len() - self.omitted() as usize;
        let mut kept = try_with_capacity(n, "the rows without a missing value")?;
        let rows = self.rows.iter().enumerate();
        kept.extend(
            rows.filter(|(_, is_missing)| !**is_missing)
                .map(|(i, _)| i as u32),
        );
        Ok(Some(kept))
    }

    /// The number of the rows with a missing value.
    fn omitted(&self) -> u64 {
        crate::access::count_where(&self.rows, |is_missing| is_missing) as u64
    }

    /// What `r8omit_missing()` states of the rows that it leaves out, where there are
    /// some. `name` gives the name of a column at its position.
    pub fn rows_omitted(&self, name: impl Fn(usize) -> String) -> Option<RowsOmitted> {
        let columns = self.columns.iter();
        (!self.columns.is_empty()).then(|| RowsOmitted {
            columns: columns.map(|c| (name(c.column), c.count)).collect(),
            omitted: self.omitted(),
            rows: self.rows.len() as u64,
        })
    }

    /// The refusal of `r8require_nonmissing()`, where a column has a missing value. `name`
    /// gives the name of a column at its position.
    pub fn refusal(&self, name: impl Fn(usize) -> String) -> Option<CellsMissing> {
        let columns = self.columns.iter();
        (!self.columns.is_empty()).then(|| CellsMissing {
            columns: columns
                .map(|c| ColumnMissing {
                    name: name(c.column),
                    count: c.count,
                    first: c.first,
                })
                .collect(),
            rows: self.rows.len() as u64,
        })
    }
}

/// The metadata of a table of the structure `meta` whose columns at `columns` hold no
/// missing value: the stored type of each without its missing value, with its facts and
/// its marks. A column that the table's type declares, by `is_declared`, keeps the type
/// of its declaration. `kind` gives the kind of a column that stores no type. `None`
/// where no type changes.
pub fn never_missing(
    meta: &TableMetadata,
    columns: &[usize],
    is_declared: impl Fn(usize) -> bool,
    kind: impl Fn(usize) -> Option<ColumnKind>,
) -> Option<TableMetadata> {
    let mut parts = Vec::new();
    for &i in columns {
        if is_declared(i) {
            continue;
        }
        let default = || kind(i).and_then(ColumnKind::default_of);
        let Some((ty, true)) = (meta.stored_type(i))
            .or_else(default)
            .map(FieldType::split_missing)
        else {
            continue;
        };
        if parts.is_empty() {
            parts.extend((0..meta.len()).map(Part::At));
        }
        let facts = meta.facts(i).cloned().unwrap_or_default();
        parts[i] = Part::new(Some(ty.clone()), facts);
    }
    // The rows of the result are rows of the table, each at most once.
    let made = (!parts.is_empty()).then(|| meta.compose(parts))?;
    Some(made.keep_unique(meta, Some, Distinct::RowsOnce))
}

/// The rows that `r8omit_missing()` leaves out, for the message `rows_omitted`:
///
/// ```text
/// `r8omit_missing()` left out 3 of 344 rows: `body_mass` is missing in them. [rows_omitted]
/// ```
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RowsOmitted {
    /// Each column with a missing value, with the number of them, in the order of the call.
    pub columns: Vec<(String, u64)>,
    /// The rows left out.
    pub omitted: u64,
    /// The rows of the table.
    pub rows: u64,
}

impl RowsOmitted {
    /// The code of the message.
    pub const CODE: &'static str = "rows_omitted";

    /// The message.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let headline = format!(
            "`{}` left out {} of {}: {}.",
            s.function(OMIT),
            group_digits(self.omitted),
            pluralize(self.rows, "row", "rows"),
            self.cause(s)
        );
        Diagnostic {
            function: Some(OMIT.to_string()),
            ..Diagnostic::new(Self::CODE, MISSING_VALUES, Severity::Info, headline)
        }
        .checked()
    }

    /// The columns that are missing in the rows, as a clause.
    fn cause(&self, s: &dyn Syntax) -> String {
        if let [(name, _)] = &self.columns[..] {
            let rows = if self.omitted == 1 { "it" } else { "them" };
            return format!("{} is missing in {rows}", s.name(name));
        }
        let (named, others) = shown(&self.columns);
        if self.omitted == 1 {
            let mut names: Vec<String> = named.iter().map(|(name, _)| s.name(name)).collect();
            if others > 0 {
                names.push(pluralize(others, "other column", "other columns"));
            }
            return format!("{} are missing in it", and_list(&names));
        }
        let part = |(i, (name, n)): (usize, &(String, u64))| match i {
            0 => format!(
                "{} is missing in {} of them",
                s.name(name),
                group_digits(*n)
            ),
            _ => format!("{} in {}", s.name(name), group_digits(*n)),
        };
        let mut parts: Vec<String> = named.iter().enumerate().map(part).collect();
        if others > 0 {
            parts.push(format!(
                "{} other columns have missing values too",
                group_digits(others)
            ));
        }
        and_list(&parts)
    }
}

/// The summary of the messages `rows_omitted` that a command counted, by function, each with
/// its number of calls: `None` where it counted none.
///
/// ```text
/// `r8omit_missing()` left out rows with a missing value in 3 further calls. [rows_omitted_repeated]
/// ```
pub fn repeated(calls: &[(String, u64)], s: &dyn Syntax) -> Option<Diagnostic> {
    let code = "rows_omitted_repeated";
    Diagnostic::summary(code, MISSING_VALUES, calls, true, s, |f, further| {
        format!(
            "{} left out rows with a missing value in {further}.",
            f.unwrap_or("Calls")
        )
    })
}

/// The columns that a message names, and the number of the others.
fn shown<T>(columns: &[T]) -> (&[T], u64) {
    match columns.len() > SHOWN {
        true => (&columns[..SHOWN - 1], (columns.len() - SHOWN + 1) as u64),
        false => (columns, 0),
    }
}

/// A column with missing values in the refusal [`CellsMissing`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ColumnMissing {
    /// The name.
    pub name: String,
    /// The number of its missing values.
    pub count: u64,
    /// The first row of one, from 0.
    pub first: u64,
}

impl ColumnMissing {
    /// "a missing one in row 2", "2 missing ones, the first in row 2".
    fn found(&self) -> String {
        let row = group_digits(self.first + 1);
        match self.count {
            1 => format!("a missing one in row {row}"),
            n => format!("{} missing ones, the first in row {row}", group_digits(n)),
        }
    }
}

/// The refusal of `r8require_nonmissing()` of a table whose columns have missing values:
///
/// ```text
/// `crp` must have a value in every row, not 2 missing ones, the first in row 3. [cells_missing]
///     Expected: a value in every row of `crp`
///     Received: 2 missing values in a table of 344 rows, the first in row 3
///   Suggestion: leave these rows out with `r8omit_missing(x, columns = "crp")`
/// ```
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CellsMissing {
    /// Each column with a missing value, in the order of the call.
    pub columns: Vec<ColumnMissing>,
    /// The rows of the table.
    pub rows: u64,
}

impl CellsMissing {
    /// The columns that the message names, and the others, as a list of nouns.
    fn names(&self, s: &dyn Syntax) -> String {
        let (named, others) = shown(&self.columns);
        let mut names: Vec<String> = named.iter().map(|c| s.name(&c.name)).collect();
        if others > 0 {
            names.push(pluralize(others, "other column", "other columns"));
        }
        and_list(&names)
    }
}

impl Refusal for CellsMissing {
    fn code(&self) -> String {
        "cells_missing".to_string()
    }

    fn kind(&self) -> PairKind {
        PairKind::Value
    }

    fn headline(&self, s: &dyn Syntax) -> String {
        let found = match &self.columns[..] {
            [column] => column.found(),
            _ => "missing ones".to_string(),
        };
        format!(
            "{} must have a value in every row, not {found}.",
            self.names(s)
        )
    }

    fn expected(&self, s: &dyn Syntax) -> String {
        format!("a value in every row of {}", self.names(s))
    }

    fn received(&self, s: &dyn Syntax) -> Received {
        let table = format!("a table of {}", pluralize(self.rows, "row", "rows"));
        let (named, others) = shown(&self.columns);
        let values = |c: &ColumnMissing| match c.count {
            1 => (
                "1 missing value".to_string(),
                format!("in row {}", group_digits(c.first + 1)),
            ),
            n => (
                format!("{} missing values", group_digits(n)),
                format!("the first in row {}", group_digits(c.first + 1)),
            ),
        };
        let text = match named {
            [column] => {
                let (values, row) = values(column);
                format!("{values} in {table}, {row}")
            }
            _ => {
                let part = |c: &ColumnMissing| {
                    let (values, row) = values(c);
                    format!("{values} of {}, {row}", s.name(&c.name))
                };
                let mut parts: Vec<String> = named.iter().map(part).collect();
                if others > 0 {
                    parts.push(format!("those of {} other columns", group_digits(others)));
                }
                format!("in {table}: {}", parts.join("; "))
            }
        };
        Received {
            text: Some(text),
            ..Received::of(Object::Other)
        }
    }

    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        let (named, others) = shown(&self.columns);
        let mut arguments = vec![("x", reference("x"))];
        // Without `columns`, the call takes every column.
        if others == 0 {
            let names: Vec<&str> = named.iter().map(|c| &*c.name).collect();
            let columns = match names[..] {
                [name] => CallExpr::from(name),
                _ => CallExpr::from(names),
            };
            arguments.push(("columns", columns));
        }
        let rows = match &self.columns[..] {
            [column] if column.count == 1 => "leave this row out with",
            _ => "leave these rows out with",
        };
        vec![Suggestion::with_call(rows, call(OMIT, &arguments))]
    }

    fn function(&self) -> Option<String> {
        Some(REQUIRE.to_string())
    }
}

#[cfg(test)]
mod tests;
