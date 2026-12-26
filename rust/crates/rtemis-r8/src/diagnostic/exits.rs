//! The refusal of a call that gives the cells of a sensitive column out of R8, in a
//! form that carries no mark: the cells of such a column leave in R8's binary records
//! alone (`.r8d`, RDS), which keep the mark beside them.

use super::call::{CallExpr, call, reference};
use super::{PairKind, Received, Refusal, Suggestion};
use crate::problem::{Syntax, and_list, listed_names};

/// The form in which a call gives cells out of R8.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum Exit {
    /// One column, read by its name.
    Column,
    /// A data frame of the host.
    DataFrame,
    /// A list of the columns.
    List,
    /// A matrix.
    Matrix,
    /// A file that other programs read.
    File,
}

impl Exit {
    /// Every form.
    pub const ALL: [Exit; 5] = [
        Exit::Column,
        Exit::DataFrame,
        Exit::List,
        Exit::Matrix,
        Exit::File,
    ];

    /// The form's name, by which a host's code asks for it.
    pub fn name(self) -> &'static str {
        match self {
            Exit::Column => "column",
            Exit::DataFrame => "data_frame",
            Exit::List => "list",
            Exit::Matrix => "matrix",
            Exit::File => "file",
        }
    }

    /// The form of the name `name` ([`Exit::name()`]).
    pub fn of(name: &str) -> Option<Exit> {
        Exit::ALL.into_iter().find(|e| e.name() == name)
    }

    /// The form as a sentence names what the columns are left out of.
    fn noun(self) -> &'static str {
        match self {
            Exit::Column => "a plain column, which shows every value",
            Exit::DataFrame => "a data frame, which shows every value",
            Exit::List => "a list, which shows every value",
            Exit::Matrix => "a matrix, which shows every value",
            Exit::File => "a file that other programs read",
        }
    }

    /// What a table without the columns can do.
    fn can(self) -> &'static str {
        match self {
            Exit::Column => "be read",
            Exit::DataFrame | Exit::List | Exit::Matrix => "be converted",
            Exit::File => "be written",
        }
    }
}

/// A call that gives the cells of sensitive columns out of R8 (`columns_sensitive`),
/// or that reads one (`column_sensitive`).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SensitiveExit {
    /// The form.
    exit: Exit,
    /// The sensitive columns; for [`Exit::Column`], the one that is read.
    columns: Vec<String>,
    /// Whether the table has another column.
    others: bool,
    /// Whether the table's type declares one of the columns, whose mark a raven of the
    /// table can lose.
    declared: bool,
    /// The table, as the host describes it.
    received: Received,
}

impl SensitiveExit {
    /// `(exit, sensitive, columns, table) -> refusal`: that of a table of `columns`
    /// columns that leaves as `exit`, those of `sensitive` among them, each with whether
    /// the table's type declares it; `None` where none is sensitive.
    pub fn of(
        exit: Exit,
        sensitive: Vec<(String, bool)>,
        columns: usize,
        table: impl FnOnce() -> Received,
    ) -> Option<SensitiveExit> {
        (!sensitive.is_empty()).then(|| SensitiveExit {
            exit,
            others: sensitive.len() < columns,
            declared: sensitive.iter().any(|(_, declared)| *declared),
            columns: sensitive.into_iter().map(|(name, _)| name).collect(),
            received: table(),
        })
    }
}

/// The call that gives the table `x` without the marks of `columns`, of a raven of `x`
/// where its type declares one of them (`declared`); `None` in a host that lacks one of the
/// functions of the call.
pub(crate) fn unmark<'c>(
    columns: impl IntoIterator<Item = &'c str>,
    declared: bool,
    s: &dyn Syntax,
) -> Option<CallExpr> {
    if !s.has("R8::set") || declared && !s.has("R8::to_raven") {
        return None;
    }
    let x = reference("x");
    let table = match declared {
        true => call("R8::to_raven", &[("x", x)]),
        false => x,
    };
    let marks = columns.into_iter().map(|c| (c, CallExpr::from(false)));
    Some(call(
        "R8::set",
        &[("x", table), ("sensitive", CallExpr::record(marks))],
    ))
}

impl Refusal for SensitiveExit {
    fn argument(&self) -> Option<&str> {
        Some("x")
    }
    fn code(&self) -> String {
        match self.exit {
            Exit::Column => "column_sensitive",
            _ => "columns_sensitive",
        }
        .to_string()
    }
    fn kind(&self) -> PairKind {
        PairKind::Argument
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        let names = and_list(&listed_names(&self.columns, s));
        match self.exit {
            Exit::Column => {
                format!("{names} is sensitive, and a plain column would show its values.")
            }
            exit => format!(
                "The sensitive {} {names} must be left out of {}.",
                match self.columns.len() {
                    1 => "column",
                    _ => "columns",
                },
                exit.noun()
            ),
        }
    }
    fn expected(&self, _s: &dyn Syntax) -> String {
        match self.exit {
            Exit::Column => "a column that is not sensitive",
            _ => "a table without sensitive columns",
        }
        .to_string()
    }
    fn received(&self, _s: &dyn Syntax) -> Received {
        self.received.clone()
    }
    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        let names: Vec<&str> = self.columns.iter().map(String::as_str).collect();
        let x = || ("x", reference("x"));
        let shown = unmark(names.iter().copied(), self.declared, s);
        let kept = match self.exit {
            Exit::Column => s.has("R8::select").then(|| {
                (
                    call("R8::select", &[x(), ("columns", CallExpr::from(names))]),
                    "gives a table of the column, which stays sensitive".to_string(),
                )
            }),
            exit => (self.others && s.has("R8::drop")).then(|| {
                (
                    call("R8::drop", &[x(), ("columns", CallExpr::from(names))]),
                    format!("gives a table that can {}", exit.can()),
                )
            }),
        };
        let full = match self.exit {
            Exit::Column => "gives a table whose column can be read".to_string(),
            exit => format!("gives a table that can {} with every column", exit.can()),
        };
        let declared_open = shown.is_none() && self.declared;
        let mut calls: Vec<Suggestion> = kept
            .into_iter()
            .chain(shown.map(|call| (call, full)))
            .map(|(call, gives)| Suggestion::call(call, gives))
            .collect();
        if declared_open {
            calls.push(Suggestion::words(format!(
                "declare the column without `{}` where code and prints may show its cells",
                s.argument("sensitive", &CallExpr::from(true))
            )));
        }
        calls
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::{Diagnostic, Object};
    use crate::problem::{PythonSyntax, RSyntax};

    fn refusal(exit: Exit, sensitive: &[(&str, bool)], columns: usize) -> String {
        let sensitive = sensitive.iter().map(|(c, d)| (c.to_string(), *d)).collect();
        let r = SensitiveExit::of(exit, sensitive, columns, || Received::of(Object::Value));
        Diagnostic::refusal(&r.expect("a refusal"), &RSyntax).render(&RSyntax)
    }

    #[test]
    fn a_table_without_a_sensitive_column_leaves() {
        let table = || unreachable!("no refusal describes the table");
        assert_eq!(SensitiveExit::of(Exit::List, Vec::new(), 2, table), None);
        for e in Exit::ALL {
            assert_eq!(Exit::of(e.name()), Some(e));
        }
        assert_eq!(Exit::of("frame"), None);
    }

    #[test]
    fn a_refusal_gives_the_calls_that_work() {
        let one = refusal(Exit::Column, &[("crp", false)], 1);
        assert!(one.starts_with(
            "`crp` is sensitive, and a plain column would show its values. [column_sensitive]"
        ));
        assert!(one.contains("r8select(x, columns = c(\"crp\"))"));
        assert!(one.contains("r8set(x, sensitive = c(\"crp\" = FALSE))"));
        let frame = refusal(Exit::DataFrame, &[("crp", true), ("half", false)], 3);
        assert!(frame.starts_with(
            "The sensitive columns `crp` and `half` must be left out of a data frame, which shows every value."
        ));
        assert!(frame.contains("r8drop(x, columns = c(\"crp\", \"half\"))"));
        assert!(frame.contains("r8set(r8to_raven(x), sensitive = c("));
        // A host without `to_raven()` has the declaration beside the call that keeps the mark.
        let r = SensitiveExit::of(Exit::Column, vec![("crp".into(), true)], 2, || {
            Received::of(Object::Value)
        });
        let python = Diagnostic::refusal(&r.expect("a refusal"), &PythonSyntax);
        let python = python.render(&PythonSyntax);
        assert!(python.contains("x.select(columns=\"crp\")"));
        assert!(python.contains("declare the column without `sensitive=True`"));
        // A table of no other column has nothing left to convert.
        assert!(!refusal(Exit::List, &[("crp", false)], 1).contains("r8drop"));
    }
}
