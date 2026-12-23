//! The refusals of a host's object given as a table: row names, which a table
//! does not hold; a column of no kind that R8 holds; and more rows than a
//! table has. The host gives the facts, and [`Refused::form()`] words the
//! problem in the host's syntax.
//! spec: R8/raven#values

use super::join::MAX_ROWS;
use crate::access::Form;
use crate::diagnostic::call::{CallExpr, call, reference};
use crate::message::group_digits;
use crate::problem::Syntax;

/// Why a host's object is not read as a table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Refused {
    /// A data frame has row names other than 1 to n.
    RowNames,
    /// A column is of no kind that R8 holds.
    Column {
        /// The column's name.
        name: String,
        /// The first class that the host gives the column.
        class: Option<String>,
        /// Whether the column is a list of the host.
        list: bool,
    },
    /// The columns have more rows than [`MAX_ROWS`].
    Rows(u64),
}

impl Refused {
    /// The code of the problem.
    pub fn code(&self) -> &'static str {
        match self {
            Refused::RowNames => "rownames_refused",
            Refused::Column { .. } => "column_type",
            Refused::Rows(_) => "row_limit",
        }
    }

    /// The text of the problem in the syntax `s`.
    pub fn text(&self, s: &dyn Syntax) -> String {
        match self {
            Refused::RowNames => {
                let to_raven = |argument: &str, value: CallExpr| {
                    s.call_line(&call(
                        "R8::to_raven",
                        &[("", reference("x")), (argument, value)],
                    ))
                };
                format!(
                    "a table holds no row names, and the data frame has row names other than 1 to n; {} drops them, and {} keeps them in a column",
                    to_raven("drop_rownames", CallExpr::Logical(true)),
                    to_raven("rownames_to", CallExpr::from("rowname"))
                )
            }
            Refused::Column { name, class, list } => {
                let is = match class {
                    Some(c) => format!("is a `{c}`"),
                    None if *list => "is a list".to_string(),
                    None => "is of another type".to_string(),
                };
                let as_one = class.as_deref().and_then(column_from).unwrap_or("");
                format!(
                    "column `{name}` {is}; a column is a logical, an integer, a double, a character vector, a factor, a Date, or a POSIXct{as_one}"
                )
            }
            Refused::Rows(rows) => {
                format!(
                    "a table has at most {} rows; the columns have {}",
                    group_digits(MAX_ROWS),
                    group_digits(*rows)
                )
            }
        }
    }

    /// The problem of the value, stated as its text in the syntax `s`.
    pub fn form(&self, s: &dyn Syntax) -> Form {
        Form::new(self.code(), self.text(s))
    }
}

/// The clause that names the function which gives a column of the vector of
/// the class `class`; `None` for another class. The classes are R's, which
/// name no class of another host.
fn column_from(class: &str) -> Option<&'static str> {
    Some(match class {
        "difftime" => {
            "; as.numeric(x, units = \"hours\") gives numbers, whose unit r8set(unit = ) states"
        }
        "integer64" => "; as.character() gives its digits, and as.numeric() its numbers up to 2^53",
        "units" => "; as.numeric() gives its numbers, whose unit r8set(unit = ) states",
        "POSIXlt" => "; as.POSIXct() gives a column",
        "haven_labelled" => "; haven::as_factor() gives a factor",
        _ => return None,
    })
}

#[cfg(test)]
mod tests {
    use super::Refused;
    use crate::problem::RSyntax;

    #[test]
    fn row_names_are_refused_with_the_calls_that_drop_or_keep_them() {
        let form = Refused::RowNames.form(&RSyntax);
        assert_eq!(form.code, "rownames_refused");
        assert_eq!(
            form.message(),
            "a table holds no row names, and the data frame has row names other than 1 to n; r8to_raven(x, drop_rownames = TRUE) drops them, and r8to_raven(x, rownames_to = \"rowname\") keeps them in a column"
        );
    }

    /// A column states its class, or that it is a list, and the function that
    /// gives a column of a class that has one.
    #[test]
    fn a_column_of_no_kind_states_what_it_is() {
        let text = |class: Option<&str>, list: bool| {
            Refused::Column {
                name: "a".into(),
                class: class.map(str::to_string),
                list,
            }
            .text(&RSyntax)
        };
        let kinds = "a column is a logical, an integer, a double, a character vector, a factor, a Date, or a POSIXct";
        assert_eq!(text(None, true), format!("column `a` is a list; {kinds}"));
        assert_eq!(
            text(None, false),
            format!("column `a` is of another type; {kinds}")
        );
        assert_eq!(
            text(Some("mine"), true),
            format!("column `a` is a `mine`; {kinds}")
        );
        for (class, ends) in [
            (
                "difftime",
                "; as.numeric(x, units = \"hours\") gives numbers, whose unit r8set(unit = ) states",
            ),
            (
                "integer64",
                "; as.character() gives its digits, and as.numeric() its numbers up to 2^53",
            ),
            (
                "units",
                "; as.numeric() gives its numbers, whose unit r8set(unit = ) states",
            ),
            ("POSIXlt", "; as.POSIXct() gives a column"),
            ("haven_labelled", "; haven::as_factor() gives a factor"),
        ] {
            assert_eq!(
                text(Some(class), false),
                format!("column `a` is a `{class}`; {kinds}{ends}")
            );
        }
    }

    #[test]
    fn a_table_of_too_many_rows_states_the_limit() {
        let form = Refused::Rows(3_000_000_000).form(&RSyntax);
        assert_eq!(form.code, "row_limit");
        assert_eq!(
            form.message(),
            "a table has at most 2,147,483,647 rows; the columns have 3,000,000,000"
        );
    }
}
