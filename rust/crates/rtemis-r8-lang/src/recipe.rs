//! An entry of the recipe of a view: one call of `filter()`, `sort()`, or `select()`, stored as
//! its operation and the text of its arguments, `age >= 40`, without the table.

use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::problem::{R8Syntax, Syntax};
use rtemis_r8::rules::Part;
use rtemis_r8::rules::each::ArgumentTakes;
use rtemis_r8::rules::fault::{code, must, phrase_of as phrase};
use rtemis_r8::rules::text;
use rtemis_r8_parser::{Operator, ParsedExpr, ParsedExprKind, SourceSpan};

use crate::error::SyntaxError;
use crate::message::refusal;
use crate::parse::parse;
use crate::tree::{Call, StatementKind, Value, ValueKind};

/// The operations of a recipe. Each row of their results is a row of the table.
const OPERATIONS: [&str; 3] = ["filter", "sort", "select"];

/// An entry of a recipe, parsed.
#[derive(Debug, Clone, PartialEq)]
pub struct RecipeCall {
    /// The call over a table, `table |> filter(age >= 40)`.
    text: String,
    /// The place of the entry's own text in it.
    arguments: SourceSpan,
    call: Call,
}

/// Where an expression of an entry stands.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Within {
    /// The arguments of the operation.
    Operation,
    /// The names of columns that an `each()` takes.
    EachColumns,
    /// Another argument of an `each()`, such as the start of a name.
    EachOther,
}

/// Why an entry is none of a recipe.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum RecipeFault {
    /// An operation that no recipe has.
    Operation(String),
    /// A call that does not parse, with its text.
    Syntax {
        /// The call over a table.
        text: String,
        /// The error, whose places are those of `text`.
        error: SyntaxError,
    },
    /// A text that holds more than the arguments of one call.
    NotAlone {
        /// The operation.
        op: String,
        /// The call over a table.
        text: String,
        /// The part after the arguments.
        at: SourceSpan,
    },
    /// `@cutoff`, a value of the session, which no recipe stores.
    SessionValue {
        /// The call over a table.
        text: String,
        /// The place of the name with its mark.
        at: SourceSpan,
        /// The entry's text with the value in place of the name, where the session holds one.
        corrected: Option<String>,
        /// Whether it stands for names of columns.
        is_columns: bool,
    },
}

impl RecipeFault {
    /// The record of the refusal, in the host's syntax `s`.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        match self {
            RecipeFault::Operation(op) => {
                let expected = phrase([
                    code("filter"),
                    Part::Words(", "),
                    code("sort"),
                    Part::Words(", or "),
                    code("select"),
                ]);
                let fault = must("The operation of a view", "must be", expected);
                let fault = fault.found(code(op));
                let hint = phrase([
                    Part::Words("remove "),
                    code(op),
                    Part::Words(
                        " from the view; if a later version of r8 saved the view, update r8 to open it",
                    ),
                ]);
                let all = SourceSpan {
                    start: 0,
                    end: op.len() as u32,
                };
                refusal(op, all, "function_unknown", &fault.hint(hint), s)
            }
            RecipeFault::Syntax { text, error } => error.record(text, s),
            RecipeFault::NotAlone { op, text, at } => {
                let subject = phrase([
                    Part::Words("The text of "),
                    code(&[op, "()"].concat()),
                    Part::Words(" in a view"),
                ]);
                let fault = must(subject, "must hold", "that one call");
                let fault = fault.found("another call after it");
                let hint = "remove the marked part; a view can hold more filters, sorts, and selections, each added on its own, and no other function";
                refusal(text, *at, "statement_unsupported", &fault.hint(hint), s)
            }
            RecipeFault::SessionValue {
                text,
                at,
                corrected,
                is_columns,
            } => {
                let name = code(&text[at.start as usize..at.end as usize]);
                let fault = must("A view", "must hold", "each value itself");
                let fault = fault.found(phrase([Part::Words("the name "), name.clone()]));
                let fault = fault.hint(match corrected {
                    Some(text) => phrase([Part::Words("write "), code(text)]),
                    None if *is_columns => phrase([
                        Part::Words("write the names of the columns in place of "),
                        name,
                    ]),
                    None => phrase([Part::Words("write a number or a string in place of "), name]),
                });
                refusal(text, *at, "statement_unsupported", &fault, s)
            }
        }
    }
}

impl RecipeCall {
    /// `(operation, arguments) -> entry`: the call of `op`, one of `filter`, `sort`, and
    /// `select`, whose arguments are the text `r8`. A text that holds more than them is
    /// refused.
    pub fn parse(op: &str, r8: &str) -> Result<RecipeCall, RecipeFault> {
        if !OPERATIONS.contains(&op) {
            return Err(RecipeFault::Operation(op.to_string()));
        }
        let before = format!("table |> {op}(");
        let arguments = SourceSpan {
            start: before.len() as u32,
            end: (before.len() + r8.len()) as u32,
        };
        // A comment ends at the end of its line.
        let end = if r8.contains('#') { "\n)" } else { ")" };
        let text = [&before, r8, end].concat();
        let script = match parse(&text) {
            Ok(script) => script,
            Err(error) => return Err(RecipeFault::Syntax { text, error }),
        };
        let call = match script.statements() {
            [one] => match one.kind() {
                StatementKind::Value(v) => match v.kind() {
                    ValueKind::Pipeline { calls, .. } => match &**calls {
                        [call] if call.span().end as usize == text.len() => Ok(call.clone()),
                        calls => Err(calls[0].span().end),
                    },
                    _ => Err(arguments.start),
                },
                _ => Err(arguments.start),
            },
            several => Err(several.first().map_or(0, |s| s.span().end)),
        };
        match call {
            Ok(call) => Ok(RecipeCall {
                text,
                arguments,
                call,
            }),
            Err(start) => {
                let end = text.len() as u32;
                let at = SourceSpan { start, end };
                let op = op.to_string();
                Err(RecipeFault::NotAlone { op, text, at })
            }
        }
    }

    /// The operation.
    pub fn operation(&self) -> &str {
        self.call.name().name()
    }

    /// The call over a table, `table |> filter(age >= 40)`, in which [`RecipeCall::call()`]
    /// has its places.
    pub fn text(&self) -> &str {
        &self.text
    }

    /// The call, without its table.
    pub fn call(&self) -> &Call {
        &self.call
    }

    /// `value -> refusal`: that of the first `@name` of the entry, where it has one. `value`
    /// gives the text of the value of `@name`, where the session holds one.
    pub fn session_value(
        &self,
        value: impl Fn(&ParsedExpr) -> Option<String>,
    ) -> Option<RecipeFault> {
        let mut found = None;
        self.each_expression(&mut |e, within| {
            if let ParsedExprKind::SessionValue(_) = e.kind()
                && found.is_none()
            {
                found = Some((e.span(), within, value(e)));
            }
        });
        let (at, within, value) = found?;
        let before = &self.text[self.arguments.start as usize..at.start as usize];
        // Several names join the list that they stand in.
        let is_item = match within {
            Within::Operation => before.matches('[').count() > before.matches(']').count(),
            _ => !before.trim_end().ends_with('='),
        };
        let is_columns = within == Within::EachColumns || self.operation() != "filter";
        let items = |v: String| match v.strip_prefix('[').and_then(|v| v.strip_suffix(']')) {
            Some(items) if is_item && is_columns => items.to_string(),
            _ => v,
        };
        Some(RecipeFault::SessionValue {
            corrected: value.map(|v| self.with(vec![(at, items(v))])),
            is_columns,
            text: self.text.clone(),
            at,
        })
    }

    /// `names -> arguments`: the entry's text with the new name that `to` gives each column,
    /// all of them at once, and every other character as it is. An `each()` names columns in
    /// `names` and `exclude`; its other arguments and the strings of a condition name none.
    pub fn rename(&self, to: &dyn Fn(&str) -> Option<String>) -> String {
        let selects = self.operation() != "filter";
        let mut edits = Vec::new();
        self.each_expression(&mut |e, within| match e.kind() {
            _ if within == Within::EachOther => {}
            // The parser gives the string of a bare name of an `each()`.
            ParsedExprKind::String(name) if within == Within::EachColumns => {
                let is_quoted = self.text[e.span().start as usize..].starts_with(['"', '\'']);
                edits.extend(to(name).map(|n| match is_quoted {
                    true => (e.span(), R8Syntax.string(&n)),
                    false => (e.span(), text::name(&n, &R8Syntax)),
                }));
            }
            // `select()` reads `Sepal.Length` as the name of one column.
            ParsedExprKind::Path(names) if selects && names.len() > 1 => {
                let name: Vec<&str> = names.iter().map(|(n, _)| &**n).collect();
                let new = to(&name.join("."));
                edits.extend(new.map(|n| (e.span(), text::name(&n, &R8Syntax))));
            }
            ParsedExprKind::Path(names) => {
                let (name, at) = &names[0];
                edits.extend(to(name).map(|n| (*at, text::name(&n, &R8Syntax))));
            }
            ParsedExprKind::String(name) if selects => {
                edits.extend(to(name).map(|n| (e.span(), R8Syntax.string(&n))));
            }
            _ => {}
        });
        self.with(edits)
    }

    /// The entry's text with `edits`, each a place and the text that takes it.
    fn with(&self, mut edits: Vec<(SourceSpan, String)>) -> String {
        edits.sort_by_key(|(at, _)| at.start);
        let mut text = String::new();
        let mut from = self.arguments.start;
        for (at, new) in &edits {
            text += &self.text[from as usize..at.start as usize];
            text += new;
            from = at.end;
        }
        text + &self.text[from as usize..self.arguments.end as usize]
    }

    /// Gives `take` each expression of the arguments, and each one within it, with where it
    /// stands.
    fn each_expression(&self, take: &mut dyn FnMut(&ParsedExpr, Within)) {
        fn of_expression(
            e: &ParsedExpr,
            within: Within,
            take: &mut dyn FnMut(&ParsedExpr, Within),
        ) {
            take(e, within);
            match e.kind() {
                // Pairs of the name of an argument and its values.
                ParsedExprKind::Call {
                    op: Operator::Each,
                    args,
                    ..
                } => {
                    for [name, values] in args.as_chunks::<2>().0 {
                        let within = match name.kind() {
                            ParsedExprKind::String(name)
                                if ArgumentTakes::of(name) == Some(ArgumentTakes::Columns) =>
                            {
                                Within::EachColumns
                            }
                            _ => Within::EachOther,
                        };
                        of_expression(values, within, take);
                    }
                }
                ParsedExprKind::Call { args, .. } | ParsedExprKind::Array(args) => {
                    args.iter().for_each(|x| of_expression(x, within, take));
                }
                ParsedExprKind::Closure { body, .. } => of_expression(body, within, take),
                _ => {}
            }
        }
        fn of_call(c: &Call, take: &mut dyn FnMut(&ParsedExpr, Within)) {
            match c.expression() {
                Some(e) => of_expression(e, Within::Operation, take),
                None => c.arguments().iter().for_each(|a| of_value(a.value(), take)),
            }
        }
        fn of_value(v: &Value, take: &mut dyn FnMut(&ParsedExpr, Within)) {
            if let Some(e) = v.expression() {
                return of_expression(e, Within::Operation, take);
            }
            match v.kind() {
                ValueKind::Expression(e) | ValueKind::Rule(e) => {
                    of_expression(e, Within::Operation, take);
                }
                ValueKind::Call(c) => of_call(c, take),
                ValueKind::List(items) => items.iter().for_each(|v| of_value(v, take)),
                ValueKind::Record(items) => items.iter().for_each(|e| of_value(e.value(), take)),
                ValueKind::Pipeline { input, calls, .. } => {
                    of_value(input, take);
                    calls.iter().for_each(|c| of_call(c, take));
                }
                ValueKind::Nothing => {}
            }
        }
        let arguments = self.call.arguments().iter();
        arguments.for_each(|a| of_value(a.value(), take));
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The names are replaced at once, and nothing else changes.
    #[test]
    fn a_rename_changes_the_names_of_columns_alone() {
        let to = |name: &str| {
            let new = match name {
                "a" => "b",
                "b" => "a",
                "crp" => "C-reactive protein",
                "Sepal.Length" => "length",
                "old name" => "age",
                _ => return None,
            };
            Some(new.to_string())
        };
        for (op, text, renamed) in [
            (
                "filter",
                "a >  b && site in [\"a\"]",
                "b >  a && site in [\"a\"]",
            ),
            (
                "filter",
                "rule = crp > 1  # crp",
                "rule = `C-reactive protein` > 1  # crp",
            ),
            ("filter", "`old name` > 40", "age > 40"),
            ("filter", "abs(a - mean(b)) > 1", "abs(b - mean(a)) > 1"),
            ("filter", "all(doses, |a| a > b)", "all(doses, |a| a > a)"),
            (
                "sort",
                "[a, crp], descending = \"b\"",
                "[b, `C-reactive protein`], descending = \"a\"",
            ),
            ("select", "[id, \"a\", Sepal.Length]", "[id, \"b\", length]"),
            (
                "select",
                "[a, each(starts_with = \"a\")]",
                "[b, each(starts_with = \"a\")]",
            ),
            (
                "select",
                "each(exclude = [a, \"crp\", `old name`])",
                "each(exclude = [b, \"C-reactive protein\", age])",
            ),
            (
                "select",
                "[each(a, crp, ends_with = \"a\", exclude = b)]",
                "[each(b, `C-reactive protein`, ends_with = \"a\", exclude = a)]",
            ),
            (
                "filter",
                "each(base_type = \"a\", exclude = [a]) > b",
                "each(base_type = \"a\", exclude = [b]) > a",
            ),
        ] {
            let call = RecipeCall::parse(op, text).unwrap_or_else(|e| panic!("{text}: {e:?}"));
            assert_eq!(call.rename(&to), renamed);
            assert_eq!(call.rename(&|_| None), text);
        }
    }

    #[test]
    fn an_entry_is_the_arguments_of_one_call() {
        let refused = |op: &str, text: &str| {
            let fault = RecipeCall::parse(op, text).expect_err(text);
            (fault.record(&R8Syntax).headline, fault)
        };
        for text in [
            "a > 1) |> set({a: 2}",
            "a > 1)\nremove(labs",
            "a > 1) |> filter(b > 1",
        ] {
            let (_, fault) = refused("filter", text);
            assert!(
                matches!(fault, RecipeFault::NotAlone { .. }),
                "{text}: {fault:?}"
            );
        }
        for text in ["a >", "a > 1)", "a > 1) # (", "\"a"] {
            let (_, fault) = refused("filter", text);
            assert!(
                matches!(fault, RecipeFault::Syntax { .. }),
                "{text}: {fault:?}"
            );
        }
        let (headline, _) = refused("summarize", "{n: n()}");
        assert_eq!(
            headline,
            "The operation of a view must be `filter`, `sort`, or `select`, not `summarize`."
        );
    }
}
