//! The messages of R8's functions in R, over `rtemis_r8::message`: the text
//! that the core words, and the line that R prints with base `message()`.
//!
//! spec: R8/raven#summaries

use extendr_api::Result;
use extendr_api::prelude::*;
use rtemis_r8::diagnostic::progress::Progress;
use rtemis_r8::message::line_text;

use crate::utf8::Utf8;

/// The language of the host, in the texts of messages.
pub(crate) const HOST: &str = "R";

/// The record of the progress line `text` of the kind `p`, as the R list of
/// `crate::diagnostic::record_r()`, without a function: R names the function
/// as it prints the line (`.message()`).
pub(crate) fn progress(p: Progress, text: String) -> List {
    crate::diagnostic::record_r(&p.record(text, None))
}

/// The record `map_completed_repeated` of the `n` end lines of maps, nested
/// or outer, that a command counted, with their wall and CPU seconds
/// (`rtemis_r8::message::maps_completed_text()`).
pub(crate) fn maps_completed(nested: bool, n: u64, wall: f64, cpu: f64) -> List {
    let text = rtemis_r8::message::maps_completed_text(nested, n, wall, cpu, HOST);
    progress(Progress::MapCompletedRepeated, text)
}

/// Whether a package registered the body of the function `qname` in compiled
/// code, by the lookup that a call uses.
pub(crate) fn in_rust(qname: &str) -> bool {
    std::ffi::CString::new(qname.as_bytes()).is_ok_and(|c| {
        let key = unsafe { extendr_ffi::Rf_install(c.as_ptr()) };
        crate::exports::native_body(key).is_some()
    })
}

/// The text of a message, `<timestamp> <text> [<caller>]`, the caller named as
/// R names it: `[r8map]` for `R8::map`; plain, or in ANSI with `theme` and
/// `depth` (`message_style()`), by the roles of `rtemis_r8::message::line_text()`.
///
/// @param timestamp Character: The time, as `"%Y-%m-%d %H:%M:%S"` writes it.
/// @param text Character: The lines of the message.
/// @param caller Character: The qualified name of the function that writes
///   it, such as `"R8::map"`, or `""`.
/// @param style List or `NULL`: `theme`, a theme table or `NULL` for R8's
///   theme, and `depth`, `"256"` or `"24bit"`; `NULL` for plain text.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_message_line(
    timestamp: &str,
    text: Vec<String>,
    caller: &str,
    style: Robj,
) -> Result<String> {
    encode(&line_text(timestamp, &text, Some(caller), HOST), &style)
}

/// The text of a message of R8, as `Diagnostic::render()` writes it, plain or
/// in ANSI with `style`, by the roles of
/// `rtemis_r8::diagnostic::styled::message_text()`.
///
/// @param message Character: The message.
/// @param severity Character: `"error"`, `"warning"`, or `"info"`.
/// @param style List or `NULL`: as of `r8_message_line()`.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_message_styled(message: &str, severity: &str, style: Robj) -> Result<String> {
    use rtemis_r8::diagnostic::Severity;
    let severity = match severity {
        "warning" => Severity::Warning,
        "info" => Severity::Info,
        _ => Severity::Error,
    };
    encode(
        &rtemis_r8::diagnostic::styled::message_text(message, severity),
        &style,
    )
}

/// `text` as plain text where `style` is `NULL`, and otherwise in ANSI with
/// its theme and color depth.
fn encode(text: &rtemis_r8::text::Text, style: &Robj) -> Result<String> {
    use rtemis_r8::text::{encode_ansi, encode_plain};
    Ok(match style_of(style)? {
        Some((theme, depth)) => encode_ansi(text, &theme, depth),
        None => encode_plain(text),
    })
}

/// The theme and the color depth of `style`, a list of `theme` and `depth`
/// (`message_style()`), or `None` for `NULL`, plain text.
pub(crate) fn style_of(
    style: &Robj,
) -> Result<Option<(rtemis_r8::text::Theme, rtemis_r8::text::ColorDepth)>> {
    use rtemis_r8::text::{ColorDepth, Theme};
    let Some(style) = style.as_list().filter(|_| !style.is_null()) else {
        return Ok(None);
    };
    let mut theme = Theme::rtemis();
    let mut depth = ColorDepth::Colors256;
    for (name, v) in style.iter() {
        match name {
            "theme" => {
                if let Some(l) = v.as_list() {
                    theme = crate::text::checked_theme(Nullable::NotNull(l))?;
                }
            }
            "depth" if v.as_str() == Some("24bit") => depth = ColorDepth::TrueColor,
            _ => {}
        }
    }
    Ok(Some((theme, depth)))
}

/// What the core found under `key`, a key that R's code writes; an internal
/// error for `None`.
fn known<T>(found: Option<T>, key: &str) -> Result<T> {
    found.ok_or_else(|| Error::Other(format!("no kind of argument `{key}`")))
}

/// The record of the refusal of the argument `arg`, given `x`, where the
/// function takes the kind of object that the key `expected` names
/// (`rtemis_r8::diagnostic::facts::Takes`): its code is `not_<expected>`, its
/// Received describes `x`, and its suggestions give what the function takes
/// from what `x` is: for `optional()` of a factor type refused as a column
/// type, the factor type with `na = TRUE`
/// (`rtemis_r8::diagnostic::facts::column_type_suggestion()`). The record's
/// `function` comes from the call (`r8_raise()`).
///
/// @param arg Character: The argument.
/// @param x The argument's value.
/// @param expected Character: The kind of object that the function takes, such
///   as `"struct_type"`.
/// @param column Optional Character: The column whose entry of `arg`, a list by
///   column, `x` is (`rtemis_r8::diagnostic::facts::entry_of()`).
/// @return List: The record, as `r8_message()` returns it.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_argument_refusal(arg: &str, x: Robj, expected: &str, column: Nullable<Utf8>) -> Result<List> {
    use rtemis_r8::diagnostic::facts::{Takes, WrongKind, entry_of};
    let takes = known(Takes::from_key(expected), expected)?;
    let f = WrongKind {
        argument: match &column {
            Nullable::NotNull(c) => entry_of(arg, c, &rtemis_r8::problem::RSyntax),
            Nullable::Null => arg.to_string(),
        },
        takes,
        received: crate::diagnostic::received_of(unsafe { x.get() }),
    };
    let mut d = f.record(&rtemis_r8::problem::RSyntax);
    // A field type refused as a column type: the column type of the same
    // values, where one spelling states it.
    if matches!(takes, Takes::ColumnType)
        && let Ok(t) = crate::fieldtype::field_type(unsafe { x.get() })
        && let Some(s) =
            rtemis_r8::diagnostic::facts::column_type_suggestion(&t, &rtemis_r8::problem::RSyntax)
    {
        d.suggestions.push(s);
    }
    Ok(crate::diagnostic::record_r(&d))
}

/// The refusal of the argument `arg`, the list by column `x`, for an element
/// without a name or for two elements of one column
/// (`rtemis_r8::arguments::by_column_refusal()`).
///
/// @param arg Character: The argument, one of
///   `rtemis_r8::diagnostic::relations::ColumnArgument`.
/// @param x List: The argument's value.
/// @return List: The record, as `r8_message()` returns it, or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_by_column_refusal(arg: &str, x: List) -> Result<Robj> {
    use rtemis_r8::diagnostic::relations::ColumnArgument;
    let argument = known(ColumnArgument::from_name(arg), arg)?;
    let names = crate::utf8::names(&x.clone().into()).unwrap_or_default();
    let element = |i: usize| x.elt(i).unwrap_or_default();
    let texts = |i: usize| -> Option<Vec<String>> {
        let e = element(i);
        let plain = e.is_string() && !e.inherits("factor");
        plain.then(|| crate::utf8::all(&e))??.into_iter().collect()
    };
    let refused = rtemis_r8::arguments::by_column_refusal(
        argument,
        (0..x.len()).map(|i| names.get(i).map(String::as_str)),
        &texts,
        &|i| crate::diagnostic::received_of(unsafe { element(i).get() }),
    );
    Ok(match refused {
        Some(r) => {
            let d = rtemis_r8::diagnostic::Diagnostic::refusal(&r, &rtemis_r8::problem::RSyntax);
            crate::diagnostic::record_r(&d).into()
        }
        None => ().into(),
    })
}

/// The qualified names of the functions `names` of the R8 namespace
/// `namespace` (`rtemis_r8::problem::r::qualified_name()`), such as `R8::to_raven`
/// for `r8to_raven`.
///
/// @param namespace Character: The R8 namespace, such as `"R8"`.
/// @param names Character: The functions, by their names in R.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_qualified_names(namespace: &str, names: Vec<String>) -> Vec<String> {
    names
        .iter()
        .map(|n| rtemis_r8::problem::r::qualified_name(namespace, n))
        .collect()
}

/// R's names of the functions `qualified`, by their qualified names
/// (`rtemis_r8::problem::r::r_function()`), the inverse of
/// `r8_qualified_names()`: `r8to_raven` for `R8::to_raven`.
///
/// @param qualified Character: The qualified names.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_r_function_names(qualified: Vec<String>) -> Vec<String> {
    qualified
        .iter()
        .map(|q| rtemis_r8::problem::r::r_function(q))
        .collect()
}

/// The namespace of R's function of the word `word` of the rule dialect,
/// whose qualified call the dialect reads as the bare word: `stats` for
/// `median`, `base` for `sum` (`rtemis_r8::problem::r::word_namespace()`).
///
/// @param word Character: The word.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_word_namespace(word: &str) -> &'static str {
    rtemis_r8::problem::r::word_namespace(word)
}

/// The problem of a method that returns `Self` and returns a value of another
/// type, as the problems of a result: the value expected, of the type
/// `type_text` of the first dispatched argument, and the object received,
/// `value`, described in R's words, an R8 value by its one-line text
/// (`Received::line()`). spec: R8/class-system#one-line-text
///
/// @param type_text Character: The type of the first dispatched argument, its R8
///   type or its first class.
/// @param value The result.
/// @return The problem, of class `r8_value_errors`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_self_problems(type_text: &str, value: Robj) -> Robj {
    let received = crate::diagnostic::received_of(unsafe { value.get() });
    let e = rtemis_r8::validate::ValueError {
        code: "return_type",
        message: format!("a value of `{type_text}`, the type of the first dispatched argument"),
        found: Some(rtemis_r8::rules::Shown::Kind(
            received.line(&rtemis_r8::problem::RSyntax),
        )),
        ..Default::default()
    };
    crate::value_errors::value_errors(&[e])
}

extendr_module! {
    mod message;
    fn r8_self_problems;
    fn r8_argument_refusal;
    fn r8_by_column_refusal;
    fn r8_qualified_names;
    fn r8_r_function_names;
    fn r8_word_namespace;
    fn r8_message_line;
    fn r8_message_styled;
}
