//! The refusals of a statement whose form is right and that the session does
//! not run.

use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::call::{CallExpr, source};
use rtemis_r8::ir::Logic;
use rtemis_r8::name::nearest;
use rtemis_r8::rules::{Fault, ParseFault, Part, Phrase, Shape};
use rtemis_r8_lang::{SourceSpan, marked, refusal};

use crate::session::{Failure, SYNTAX};

/// The refusal of a part of a statement.
#[derive(Debug)]
pub(crate) enum Refusal {
    /// A fault that the shell or the reader of expressions finds.
    Fault(Box<ParseFault>),
    /// The record of a check of the core, of the part `at`.
    Record {
        error: Box<Diagnostic>,
        at: SourceSpan,
    },
}

impl Refusal {
    /// The refusal as the error of `text`, whose lines after the headline begin
    /// with the marked place.
    pub fn failure(self, text: &str) -> Failure {
        match self {
            Refusal::Fault(f) => Failure {
                error: refusal(text, f.at, f.code, &f.fault, SYNTAX),
                at: f.at,
            },
            Refusal::Record { mut error, at } => {
                let place = marked(text, at);
                error.detail = Some(match error.detail.take() {
                    Some(d) => format!("{place}\n{d}"),
                    None => place,
                });
                Failure { error: *error, at }
            }
        }
    }
}

impl From<Box<ParseFault>> for Refusal {
    fn from(f: Box<ParseFault>) -> Refusal {
        Refusal::Fault(f)
    }
}

fn phrase<const N: usize>(parts: [Part; N]) -> Phrase {
    Phrase(parts.into())
}

fn must(
    code: &'static str,
    at: SourceSpan,
    subject: impl Into<Phrase>,
    verb: &'static str,
    expected: impl Into<Phrase>,
) -> Refusal {
    let fault = Box::new(Fault::wrong(Shape::Form, subject, verb, expected));
    Refusal::Fault(Box::new(ParseFault { code, at, fault }))
}

/// `refusal` with the suggestion `hint`.
fn hinted(mut refusal: Refusal, hint: impl Into<Phrase>) -> Refusal {
    if let Refusal::Fault(f) = &mut refusal {
        let fault = Fault::clone(&f.fault);
        *f.fault = fault.hint(hint);
    }
    refusal
}

/// A name that the session, which holds `names`, lacks.
pub(crate) fn unknown_name<'a>(
    name: &str,
    at: SourceSpan,
    names: impl IntoIterator<Item = &'a str>,
) -> Refusal {
    let near = nearest(name, names).map(|n| Part::Name(n.to_string()));
    let refusal = must(
        "session_value_unknown",
        at,
        Part::Name(name.to_string()),
        "must name",
        "a value that the session holds",
    );
    match near {
        Some(near) => hinted(refusal, phrase([Part::Words("write "), near])),
        None => hinted(refusal, "give the name a value on a line before this one"),
    }
}

/// A call of a function that the shell, whose functions are `names`, lacks.
pub(crate) fn unknown_function(name: &str, at: SourceSpan, names: &[&'static str]) -> Refusal {
    let refusal = must(
        "function_unknown",
        at,
        Part::Name(name.to_string()),
        "must be",
        "a function that the shell has",
    );
    match nearest(name, names.iter().copied()) {
        Some(n) => hinted(refusal, phrase([Part::Words("write "), code(n)])),
        None => {
            let all = names.iter().map(|n| code(n)).collect();
            hinted(
                refusal,
                phrase([Part::Words("write one of "), Part::Series(all, "or")]),
            )
        }
    }
}

/// Code of r8, as it is written.
fn code(text: &str) -> Part {
    Part::Call(Box::new(source(text)))
}

/// An argument that both its position and its name give; `call` is the call
/// without the one given by its name.
pub(crate) fn given_twice(name: &str, at: SourceSpan, call: &str) -> Refusal {
    let refusal = must(
        "argument_repeated",
        at,
        phrase([Part::Words("the argument "), Part::Name(name.to_string())]),
        "must be",
        "given once",
    );
    hinted(refusal, phrase([Part::Words("write "), code(call)]))
}

/// An argument of the function `function` that this version does not read.
pub(crate) fn unread(name: &str, at: SourceSpan) -> Refusal {
    must(
        UNSUPPORTED,
        at,
        Part::Name(name.to_string()),
        "must be",
        "left out, since this version of r8 does not read it",
    )
}

/// A call of a function that this version does not run.
pub(crate) fn not_run(name: &str, at: SourceSpan) -> Refusal {
    must(
        UNSUPPORTED,
        at,
        Part::Name(name.to_string()),
        "must be",
        "left out, since this version of r8 does not run it",
    )
}

const ARGUMENT: &str = "argument_form";

/// An argument for which `expected` stands, such as a condition, with an
/// example of it.
pub(crate) fn argument(
    name: &str,
    at: SourceSpan,
    expected: &'static str,
    example: &'static str,
) -> Refusal {
    let refusal = must(
        ARGUMENT,
        at,
        Part::Name(name.to_string()),
        "must be",
        expected,
    );
    hinted(
        refusal,
        phrase([Part::Words("write it as in "), Part::Token(example)]),
    )
}

/// An argument that takes a table, given `found`; `piped`, by the value before
/// `|>`, where the text does not write the parameter's name.
pub(crate) fn not_a_table(name: &str, piped: bool, at: SourceSpan, found: String) -> Refusal {
    let subject = if piped {
        phrase([Part::Words("the value before "), Part::Token("|>")])
    } else {
        phrase([Part::Name(name.to_string())])
    };
    let refusal = must(ARGUMENT, at, subject, "must be", "a table");
    let refusal = found_as(refusal, code(&found));
    hinted(
        refusal,
        phrase([
            Part::Words("read a table from a file first: "),
            Part::Token("labs = read_table(\"labs.csv\")"),
        ]),
    )
}

/// An argument that takes a list of strings, given the bare name `bare`, which
/// the session holds a value of where `held`: the name stands for a column, or
/// for that value.
pub(crate) fn bare_name(
    name: &str,
    at: SourceSpan,
    columns: bool,
    bare: &str,
    held: bool,
) -> Refusal {
    let column = list(&[bare]);
    if !held {
        return not_a_list(name, at, columns, None, column);
    }
    let written = |value: &CallExpr| argument_text(name, value);
    let refusal = must(
        ARGUMENT,
        at,
        Part::Name(name.to_string()),
        "must be",
        strings(columns),
    );
    hinted(
        refusal,
        phrase([
            Part::Words("write "),
            written(&column),
            Part::Words(if columns {
                " for the column "
            } else {
                " for the string "
            }),
            Part::Name(bare.to_string()),
            Part::Words(", or "),
            written(&source(&format!("@{bare}"))),
            Part::Words(" for the value that you named "),
            Part::Name(bare.to_string()),
        ]),
    )
}

/// The argument `name` with the value `value`, as a call writes it: `by =
/// ["site"]`.
fn argument_text(name: &str, value: &CallExpr) -> Part {
    code(&format!("{name} = {}", SYNTAX.call(value)))
}

/// What an argument that takes a list of strings must be.
fn strings(columns: bool) -> &'static str {
    if columns {
        "a list of names of columns"
    } else {
        "a list of strings"
    }
}

/// An argument that takes a list of strings, of the names of columns where
/// `columns`, given `found`; `write` is the list that the call means.
pub(crate) fn not_a_list(
    name: &str,
    at: SourceSpan,
    columns: bool,
    found: Option<String>,
    write: CallExpr,
) -> Refusal {
    let mut refusal = must(
        ARGUMENT,
        at,
        Part::Name(name.to_string()),
        "must be",
        strings(columns),
    );
    if let Some(found) = found {
        refusal = found_as(refusal, code(&found));
    }
    hinted(
        refusal,
        phrase([Part::Words("write "), argument_text(name, &write)]),
    )
}

/// `refusal` with what the text holds.
fn found_as(mut refusal: Refusal, found: impl Into<Phrase>) -> Refusal {
    if let Refusal::Fault(f) = &mut refusal {
        let fault = Fault::clone(&f.fault);
        *f.fault = fault.found(found);
    }
    refusal
}

/// The list of the strings `names`, as r8's text writes it.
pub(crate) fn list(names: &[&str]) -> CallExpr {
    let items = names.iter().map(|n| Logic::String((*n).into())).collect();
    CallExpr::Expression(Logic::Array(items))
}

const UNSUPPORTED: &str = "statement_unsupported";

/// A calculation where a statement takes a value.
pub(crate) fn calculation(at: SourceSpan) -> Refusal {
    let refusal = must(
        UNSUPPORTED,
        at,
        "a calculation",
        "must stand",
        "inside a function that takes a table",
    );
    hinted(
        refusal,
        phrase([
            Part::Words("write the result as a number, or calculate a column, such as "),
            Part::Token("set(labs, {double: crp * 2})"),
        ]),
    )
}

/// An item of a list that is no constant.
pub(crate) fn not_an_item(at: SourceSpan) -> Refusal {
    must(
        UNSUPPORTED,
        at,
        "each item of a list",
        "must be",
        "one constant, such as a number or a string",
    )
}

/// A record outside a call.
pub(crate) fn record_alone(at: SourceSpan) -> Refusal {
    must(
        UNSUPPORTED,
        at,
        "names and values in braces",
        "must be",
        "given to a function",
    )
}

/// `nothing` outside a call.
pub(crate) fn nothing_alone(at: SourceSpan) -> Refusal {
    let refusal = must(
        UNSUPPORTED,
        at,
        Part::Token("nothing"),
        "must be",
        "the value of a function's argument, which leaves the argument out",
    );
    hinted(
        refusal,
        phrase([
            Part::Words("write "),
            Part::Token("missing"),
            Part::Words(" for a value that is not known"),
        ]),
    )
}

/// A statement of a kind that the shell does not run: a namespace, whose
/// declarations it does not take.
pub(crate) fn namespace(at: SourceSpan) -> Refusal {
    let refusal = must(
        UNSUPPORTED,
        at,
        Part::Token("namespace"),
        "must be",
        "left out, since the shell cannot declare types",
    );
    hinted(refusal, "delete the line")
}
