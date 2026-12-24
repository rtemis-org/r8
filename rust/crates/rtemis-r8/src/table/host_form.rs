//! The refusals of a host's object given as a table: row names, which a table
//! does not hold; a column of no kind that R8 holds; and more rows than a
//! table has. The host gives the facts, and [`Refused::form()`] words the
//! problem in the host's syntax.
//! spec: R8/raven#values

use super::join::MAX_ROWS;
use crate::access::Form;
use crate::diagnostic::call::{CallExpr, call, reference};
use crate::message::group_digits;
use crate::problem::{Problem, Syntax};
use crate::rules::Shown;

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
                    "a table must have no row names, and the data frame has row names other than 1 to n; {} drops them, and {} keeps them in a column",
                    to_raven("drop_rownames", CallExpr::Logical(true)),
                    to_raven("rownames_to", CallExpr::from("rowname"))
                )
            }
            Refused::Column { name, class, list } => {
                let not = match class {
                    Some(c) => format!("an object of class `{c}`"),
                    None if *list => "a list".to_string(),
                    None => "a vector of another type".to_string(),
                };
                format!(
                    "column `{name}` must be a logical, integer, double, or character vector, a factor, a Date, a POSIXct, or a date-time without a time zone (r8as_civil()), not {not}"
                )
            }
            Refused::Rows(rows) => {
                format!(
                    "a table must have at most {} rows, not {}",
                    group_digits(MAX_ROWS),
                    group_digits(*rows)
                )
            }
        }
    }

    /// The problem of the value, stated as its text in the syntax `s`, with the
    /// class of a refused column as the value found, from which
    /// [`crate::diagnostic::problems`] takes its call.
    pub fn form(&self, s: &dyn Syntax) -> Form {
        let found = match self {
            Refused::Column { class, .. } => class.clone().map(Shown::Class),
            _ => None,
        };
        Form::problem(self.code(), Problem::Text(self.text(s)), found)
    }
}

#[cfg(test)]
mod tests {
    use super::Refused;
    use crate::diagnostic::problems::column_fix;
    use crate::problem::{RSyntax, Segment};
    use crate::validate::ValueError;

    #[test]
    fn row_names_are_refused_with_the_calls_that_drop_or_keep_them() {
        let form = Refused::RowNames.form(&RSyntax);
        assert_eq!(form.code, "rownames_refused");
        assert_eq!(
            form.message(),
            "a table must have no row names, and the data frame has row names other than 1 to n; r8to_raven(x, drop_rownames = TRUE) drops them, and r8to_raven(x, rownames_to = \"rowname\") keeps them in a column"
        );
    }

    /// A column states its class, or that it is a list, and the problem of a
    /// class that a function makes a column of has the call as its fix.
    #[test]
    fn a_column_of_no_kind_states_what_it_is() {
        let form = |class: Option<&str>, list: bool| {
            Refused::Column {
                name: "a".into(),
                class: class.map(str::to_string),
                list,
            }
            .form(&RSyntax)
        };
        let must = "column `a` must be a logical, integer, double, or character vector, a factor, a Date, a POSIXct, or a date-time without a time zone (r8as_civil()), not";
        for (class, list, given) in [
            (None, true, "a list"),
            (None, false, "a vector of another type"),
            (Some("mine"), true, "an object of class `mine`"),
        ] {
            assert_eq!(form(class, list).message(), format!("{must} {given}"));
        }
        let fix = |class: &str, name: &str| {
            let at = vec![Segment::Column(name.into())];
            column_fix(&ValueError::of_form(form(Some(class), false), at), &RSyntax)
        };
        for (class, call) in [
            (
                "difftime",
                "as.numeric(a, units = \"hours\") gives numbers, and r8set(unit = ) then records their unit",
            ),
            (
                "integer64",
                "as.character(a) gives its digits, and as.numeric(a) its numbers up to 2^53",
            ),
            (
                "units",
                "as.numeric(a) gives its numbers, and r8set(unit = ) then records their unit",
            ),
            ("POSIXlt", "as.POSIXct(a) gives a column"),
            ("haven_labelled", "haven::as_factor(a) gives a factor"),
        ] {
            assert_eq!(fix(class, "a").as_deref(), Some(call));
        }
        assert_eq!(
            fix("POSIXlt", "a b").as_deref(),
            Some("as.POSIXct(`a b`) gives a column")
        );
        assert_eq!(fix("mine", "a"), None);
    }

    #[test]
    fn a_table_of_too_many_rows_states_the_limit() {
        let form = Refused::Rows(3_000_000_000).form(&RSyntax);
        assert_eq!(form.code, "row_limit");
        assert_eq!(
            form.message(),
            "a table must have at most 2,147,483,647 rows, not 3,000,000,000"
        );
    }
}
