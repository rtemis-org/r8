//! An argument that names columns of a table, given as code that reads them:
//! the bare name of a column, the values of one, or a sign or `desc()` before
//! either, in a host whose functions read the code of an argument.
//!
//! The host reads the code after the refusal alone ([`ColumnCode`]), and
//! [`column_name_unquoted()`] decides the columns that the code names, the
//! words, and the call that names them.

use super::call::{CallExpr, call, reference};
use super::messages::{named_argument, string_literal};
use super::{Diagnostic, PairKind, Received, Refusal, Suggestion};
use crate::problem::{LISTED, Syntax, ValueForm, ValueKind, and_list};

/// The code of an argument that names columns, as a host reads it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ColumnCode {
    /// A bare name: `crp`.
    Name(String),
    /// A string: `"crp"`.
    Text(String),
    /// The values of a member of an object: `labs$crp`, whose code is `code`.
    Values {
        /// The code, in the host's syntax on one line.
        code: String,
        /// The member's name.
        name: String,
    },
    /// The negative of a code: `-crp`.
    Negated(Box<ColumnCode>),
    /// A code in descending order: `desc(crp)`.
    Descending(Box<ColumnCode>),
    /// A vector of codes: `c(crp, arm)`.
    Several(Vec<ColumnCode>),
    /// Any other code.
    Other,
}

/// R's own text of the error of a name that no variable binds, in English, with
/// `%s` for the name, which R's catalog of messages translates.
pub const R_UNBOUND: &str = "object '%s' not found";

/// R's own texts of the errors that [`ColumnCode::Descending`] and
/// [`ColumnCode::Negated`] raise before or in place of that of the name: no
/// function `desc()`, and a sign before a function or a text; each with the
/// name that takes the place of its `%s`.
pub const R_MARKS_REFUSED: [(&str, &str); 2] = [
    ("could not find function \"%s\"", "desc"),
    ("invalid argument to unary operator", ""),
];

/// What the code around a column asks for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Mark {
    Plain,
    Negated,
    Descending,
}

/// The columns that a code names, each once with its mark, in their order.
#[derive(Debug, Default)]
struct Columns {
    named: Vec<(String, Mark)>,
    /// The bare names among them.
    bare: Vec<String>,
    /// The code of each column's values.
    values: Vec<String>,
}

impl Columns {
    /// Adds the columns of `code` under `mark`; `false` where a part of `code`
    /// names no column of the table.
    fn add(&mut self, code: &ColumnCode, mark: Mark, is_column: &dyn Fn(&str) -> bool) -> bool {
        let under = |inner| {
            if mark == Mark::Plain {
                inner
            } else {
                Mark::Plain
            }
        };
        let name = match code {
            ColumnCode::Negated(c) => return self.add(c, under(Mark::Negated), is_column),
            ColumnCode::Descending(c) => return self.add(c, under(Mark::Descending), is_column),
            ColumnCode::Several(items) => {
                return items.iter().all(|c| self.add(c, mark, is_column));
            }
            ColumnCode::Other => return false,
            ColumnCode::Text(name) => name,
            ColumnCode::Name(name) | ColumnCode::Values { name, .. } if !is_column(name) => {
                return false;
            }
            ColumnCode::Name(name) => {
                self.bare.push(name.clone());
                name
            }
            ColumnCode::Values { code, name } => {
                self.values.push(code.clone());
                name
            }
        };
        if self.named.iter().all(|(n, _)| n != name) {
            self.named.push((name.clone(), mark));
        }
        true
    }

    /// The names whose mark passes `keeps`.
    fn names(&self, keeps: impl Fn(Mark) -> bool) -> Vec<String> {
        let kept = self.named.iter().filter(|(_, m)| keeps(*m));
        kept.map(|(n, _)| n.clone()).collect()
    }
}

/// The argument of a parameter that names columns, given as code that reads
/// them.
struct Unquoted<'a> {
    /// The qualified name of the function.
    function: &'a str,
    parameter: &'a str,
    /// Whether the parameter takes several names.
    many: bool,
    /// The columns, or the one bare name that no variable binds in a code of
    /// which another part names no column.
    columns: Result<Columns, &'a str>,
    received: Received,
}

/// `(function, parameter, many, code, is_column, unbound, received) -> record`:
/// the refusal of the argument `code` of `parameter`, whose strings name
/// columns of a table (`columns_of`) and which takes several names where
/// `many` holds.
///
/// `unbound` is the name in `code` that no variable binds, where that is what
/// failed. A code of which each part names a column (`is_column`) gives the
/// argument that names them: for `R8::sort`, a column with a sign or in
/// `desc()` is also of `descending`; for `R8::select` and `R8::drop`, columns
/// that are all negated are those of the other function. Any other code gives
/// the string of `unbound`, and `None` without one.
#[allow(clippy::too_many_arguments)]
pub fn column_name_unquoted(
    function: &str,
    parameter: &str,
    many: bool,
    code: &ColumnCode,
    is_column: &dyn Fn(&str) -> bool,
    unbound: Option<&str>,
    received: Received,
    s: &dyn Syntax,
) -> Option<Diagnostic> {
    let mut found = Columns::default();
    let whole = found.add(code, Mark::Plain, is_column)
        && !(found.bare.is_empty() && found.values.is_empty());
    let columns = if whole {
        Ok(found)
    } else {
        Err(unbound.filter(|n| is_column(n))?)
    };
    let refused = Unquoted {
        function,
        parameter,
        many,
        columns,
        received,
    };
    Some(Diagnostic::refusal(&refused, s))
}

/// `names` as the value of a parameter that takes strings: one string, or a
/// vector of them.
fn strings(names: &[String]) -> CallExpr {
    match names {
        [one] => CallExpr::from(one.as_str()),
        many => CallExpr::from(many),
    }
}

impl Refusal for Unquoted<'_> {
    fn code(&self) -> String {
        "column_name_unquoted".to_string()
    }

    fn kind(&self) -> PairKind {
        PairKind::Argument
    }

    fn function(&self) -> Option<String> {
        Some(self.function.to_string())
    }

    fn argument(&self) -> Option<&str> {
        Some(self.parameter)
    }

    fn headline(&self, s: &dyn Syntax) -> String {
        let quoted = |names: &[String]| {
            let names: Vec<String> = names.iter().map(|n| s.name(n)).collect();
            and_list(&names)
        };
        let given = match &self.columns {
            Err(name) => format!("an expression with the bare name {}", s.name(name)),
            Ok(c) if c.named.iter().any(|(_, m)| *m != Mark::Plain) => self.received.words(s),
            Ok(Columns { bare, values, .. }) => match (bare.as_slice(), values.as_slice()) {
                ([_], []) => format!("the bare name {}", quoted(bare)),
                ([], [one]) => format!("the values of the column, `{one}`"),
                (_, []) if bare.len() <= LISTED => format!("the bare names {}", quoted(bare)),
                (_, []) => "bare names".to_string(),
                ([], _) => "the values of columns".to_string(),
                _ => self.received.words(s),
            },
        };
        format!(
            "{} must be {}, not {given}.",
            s.name(self.parameter),
            self.expected(s)
        )
    }

    fn expected(&self, _s: &dyn Syntax) -> String {
        let form = self.many.then_some(ValueForm::R);
        ValueKind::Character.noun(form).into_owned()
    }

    fn received(&self, _s: &dyn Syntax) -> Received {
        self.received.clone()
    }

    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        let columns = match &self.columns {
            Ok(columns) => columns,
            Err(name) => {
                let text = format!(
                    "write {} in place of the bare name",
                    string_literal(s, name)
                );
                return vec![Suggestion::from(text)];
            }
        };
        let write = |names: &[String]| named_argument(s, self.parameter, &strings(names));
        let every = columns.names(|_| true);
        let negated = columns.names(|m| m == Mark::Negated);
        let chooses = matches!(self.function, "R8::select" | "R8::drop");
        if chooses && negated.len() == every.len() {
            let (other, gloss) = if self.function == "R8::select" {
                ("R8::drop", "keeps the other columns")
            } else if every.len() == 1 {
                ("R8::select", "keeps this column alone")
            } else {
                ("R8::select", "keeps these columns alone")
            };
            let other = call(other, &[("", reference("x")), ("", strings(&every))]);
            return vec![Suggestion::call(other, gloss)];
        }
        let marked = columns.names(|m| m != Mark::Plain);
        let mut code = if chooses {
            write(&columns.names(|m| m != Mark::Negated))
        } else {
            write(&every)
        };
        if self.function == "R8::sort" && self.parameter == "by" && !marked.is_empty() {
            let descending = named_argument(s, "descending", &strings(&marked));
            code = format!("{code}, {descending}");
        }
        vec![Suggestion::words(format!("write {code}"))]
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::Object;
    use crate::problem::RSyntax;

    fn name(n: &str) -> ColumnCode {
        ColumnCode::Name(n.into())
    }

    fn values(code: &str, n: &str) -> ColumnCode {
        ColumnCode::Values {
            code: code.into(),
            name: n.into(),
        }
    }

    fn negated(c: ColumnCode) -> ColumnCode {
        ColumnCode::Negated(Box::new(c))
    }

    fn descending(c: ColumnCode) -> ColumnCode {
        ColumnCode::Descending(Box::new(c))
    }

    /// The headline and the suggestion for `code`, given as the text `text`.
    fn refused(
        at: (&str, &str),
        text: &str,
        code: &ColumnCode,
        unbound: Option<&str>,
    ) -> Option<(String, String)> {
        let columns = ["id", "arm", "crp", "time"];
        let received = Received {
            text: Some(text.into()),
            ..Received::of(Object::Expression)
        };
        let is_column = |n: &str| columns.contains(&n);
        let d = column_name_unquoted(
            at.0,
            at.1,
            at.1 != "column",
            code,
            &is_column,
            unbound,
            received,
            &RSyntax,
        )?;
        assert_eq!(d.code, "column_name_unquoted");
        assert_eq!(d.argument.as_deref(), Some(at.1));
        assert_eq!(d.suggestions.len(), 1);
        Some((d.headline, d.suggestions[0].text(&RSyntax)))
    }

    const SORT: (&str, &str) = ("R8::sort", "by");

    #[test]
    fn a_bare_name_and_the_values_of_a_column_give_the_string() {
        let given = |at, text, code| refused(at, text, &code, None).expect("a refusal");
        assert_eq!(
            given(SORT, "crp", name("crp")),
            (
                "`by` must be a character vector, not the bare name `crp`.".into(),
                "write by = \"crp\"".into()
            )
        );
        assert_eq!(
            given(("R8::set_levels", "column"), "arm", name("arm")).0,
            "`column` must be a string, not the bare name `arm`."
        );
        let both = ColumnCode::Several(vec![name("crp"), name("arm"), name("crp")]);
        assert_eq!(
            given(SORT, "c(crp, arm, crp)", both).1,
            "write by = c(\"crp\", \"arm\")"
        );
        assert_eq!(
            given(SORT, "labs$id", values("labs$id", "id")),
            (
                "`by` must be a character vector, not the values of the column, `labs$id`.".into(),
                "write by = \"id\"".into()
            )
        );
        let mixed = ColumnCode::Several(vec![ColumnCode::Text("arm".into()), name("crp")]);
        assert_eq!(
            given(SORT, "c(\"arm\", crp)", mixed),
            (
                "`by` must be a character vector, not the bare name `crp`.".into(),
                "write by = c(\"arm\", \"crp\")".into()
            )
        );
    }

    #[test]
    fn a_sign_gives_the_call_that_does_what_it_asks() {
        let given = |at, text, code| refused(at, text, &code, None).expect("a refusal");
        let sorted = "write by = \"crp\", descending = \"crp\"";
        assert_eq!(
            given(SORT, "-crp", negated(name("crp"))),
            (
                "`by` must be a character vector, not the expression -crp.".into(),
                sorted.into()
            )
        );
        assert_eq!(given(SORT, "desc(crp)", descending(name("crp"))).1, sorted);
        let part = ColumnCode::Several(vec![name("arm"), negated(name("crp"))]);
        assert_eq!(
            given(SORT, "c(arm, -crp)", part.clone()).1,
            "write by = c(\"arm\", \"crp\"), descending = \"crp\""
        );
        let select = ("R8::select", "columns");
        let drop = ("R8::drop", "columns");
        let both = negated(ColumnCode::Several(vec![name("arm"), name("crp")]));
        assert_eq!(
            given(select, "-c(arm, crp)", both.clone()).1,
            "r8drop(x, c(\"arm\", \"crp\")) keeps the other columns"
        );
        assert_eq!(
            given(drop, "-c(arm, crp)", both).1,
            "r8select(x, c(\"arm\", \"crp\")) keeps these columns alone"
        );
        assert_eq!(
            given(drop, "-crp", negated(name("crp"))).1,
            "r8select(x, \"crp\") keeps this column alone"
        );
        // The columns without a sign, less those with one.
        assert_eq!(
            given(select, "c(arm, -crp)", part).1,
            "write columns = \"arm\""
        );
        // A sign that no argument of the function states leaves the name.
        assert_eq!(
            given(("R8::summarize", "by"), "-arm", negated(name("arm"))).1,
            "write by = \"arm\""
        );
        assert_eq!(
            given(("R8::sort", "descending"), "-arm", negated(name("arm"))).1,
            "write descending = \"arm\""
        );
        // A sign before a sign is none.
        let twice = negated(negated(name("crp")));
        assert_eq!(given(select, "--crp", twice).1, "write columns = \"crp\"");
    }

    #[test]
    fn a_code_with_another_part_names_the_unbound_column_alone() {
        let part = ColumnCode::Several(vec![name("k"), name("crp")]);
        assert_eq!(
            refused(SORT, "c(k, crp)", &part, Some("crp")),
            Some((
                "`by` must be a character vector, not an expression with the bare name `crp`."
                    .into(),
                "write \"crp\" in place of the bare name".into()
            ))
        );
        for code in [
            part,
            ColumnCode::Other,
            name("k"),
            values("other$k", "k"),
            ColumnCode::Several(Vec::new()),
            ColumnCode::Text("crp".into()),
        ] {
            assert_eq!(refused(SORT, "k", &code, None), None, "{code:?}");
        }
        assert_eq!(refused(SORT, "k", &name("k"), Some("k")), None);
    }
}
