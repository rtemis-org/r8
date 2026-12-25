//! The refusals of a statement whose form is right and that the session does
//! not run.

use rtemis_r8::name::nearest;
use rtemis_r8::rules::{Fault, ParseFault, Part, Phrase, Shape};
use rtemis_r8_lang::SourceSpan;

/// The refusal of a part of a statement: its code, its place, and its fault.
pub(crate) type Refusal = Box<ParseFault>;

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
    Box::new(ParseFault { code, at, fault })
}

/// `refusal` with the suggestion `hint`.
fn hinted(mut refusal: Refusal, hint: impl Into<Phrase>) -> Refusal {
    refusal.fault = Box::new(refusal.fault.hint(hint));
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

/// A call of a function that the shell lacks.
pub(crate) fn unknown_function(name: &str, at: SourceSpan) -> Refusal {
    must(
        "function_unknown",
        at,
        Part::Name(name.to_string()),
        "must be",
        "a function that the shell has",
    )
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
        "given to a function, for an argument left out",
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
