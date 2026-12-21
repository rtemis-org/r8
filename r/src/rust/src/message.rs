//! The messages of R8's functions in R, over `rtemis_r8::message`: the text
//! that the core words, and the line that R prints with base `message()`.
//!
//! spec: R8/raven#summaries

use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use rtemis_r8::diagnostic::progress::Progress;
use rtemis_r8::message::{Body, Path, Place, Size, line_text, map_end_text, map_start_text};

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

/// Whether a package registered the body of each function in compiled code.
///
/// @param qnames Character: The qualified names, or a vector of length 0.
/// @return Logical: One for each name.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_body_in_rust(qnames: Robj) -> Logicals {
    // R's strings read element by element: the array of an empty vector is no
    // address that a slice takes.
    let registered: Vec<Rbool> = crate::rview::strings(unsafe { qnames.get() })
        .into_iter()
        .map(|q| Rbool::from(q.is_some_and(|q| in_rust(&q))))
        .collect();
    Logicals::from_values(registered)
}

/// The record of a line of a long map, `map_started` or `map_completed`, and
/// the engine of its work.
///
/// @param phase Character \{"start", "end"\}: The message.
/// @param fields List: `label`, the function's name; `path`, `"rust"` for a
///   table's map or `"host"` for a list's; `functions` and `in_rust`, the
///   functions called and whether each body is compiled code; for `"start"`,
///   `columns`, `groups`, `items`, and `calls`, each or `NULL`; for `"end"`,
///   `wall`, `cpu`, and `threads`.
/// @return List: `record`, the line's record, and `engine`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_map_message(phase: &str, fields: List) -> Result<List> {
    let fields: Robj = fields.into();
    let get = |name: &str| crate::rview::element(&fields, name);
    // A number: an integer or a double.
    let number = |name: &str| {
        let v = get(name);
        v.as_real().or_else(|| v.as_integer().map(f64::from))
    };
    let count = |name: &str| number(name).map(|x| x.max(0.0) as u64);
    let functions: Vec<String> = get("functions")
        .as_str_vector()
        .map(|v| v.iter().map(|s| s.to_string()).collect())
        .unwrap_or_default();
    let in_rust: Vec<bool> = get("in_rust")
        .as_logical_vector()
        .map(|v| v.iter().map(|b| b.is_true()).collect())
        .unwrap_or_default();
    let place = Place {
        path: if get("path").as_str() == Some("host") {
            Path::Host
        } else {
            Path::Rust
        },
        bodies: functions
            .into_iter()
            .zip(in_rust.into_iter().chain(std::iter::repeat(false)))
            .map(|(function, in_rust)| Body { function, in_rust })
            .collect(),
    };
    let label = get("label").as_str().unwrap_or("f").to_string();
    let text = match phase {
        "start" => map_start_text(
            &label,
            &Size {
                columns: count("columns"),
                groups: count("groups"),
                items: count("items"),
                calls: count("calls"),
            },
            &place,
            HOST,
        ),
        "end" => map_end_text(
            number("wall").unwrap_or(0.0),
            number("cpu").unwrap_or(0.0),
            count("threads").unwrap_or(1).max(1),
            &place,
            HOST,
        ),
        other => return Err(Error::Other(format!("no message `{other}`"))),
    };
    let record = progress(Progress::of_map_phase(phase), text);
    Ok(list!(record = record, engine = place.engine().name(HOST)))
}

/// The line of a message, `<timestamp> <text> [<caller>]`, the caller named as
/// R names it: `[r8map]` for `R8::map`; plain, or in ANSI with `theme` and
/// `depth` (`message_style()`), by the roles of `rtemis_r8::message::line_text()`.
///
/// @param timestamp Character: The time, as `"%Y-%m-%d %H:%M:%S"` writes it.
/// @param text Character: The message.
/// @param caller Character: The qualified name of the function that writes
///   it, such as `"R8::map"`, or `""`.
/// @param style List or `NULL`: `theme`, a theme table or `NULL` for R8's
///   theme, and `depth`, `"256"` or `"24bit"`; `NULL` for plain text.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_message_line(timestamp: &str, text: &str, caller: &str, style: Robj) -> Result<String> {
    encode(&line_text(timestamp, text, Some(caller), HOST), &style)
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
                    theme = crate::text::theme_from_r(&l)?;
                }
            }
            "depth" if v.as_str() == Some("24bit") => depth = ColorDepth::TrueColor,
            _ => {}
        }
    }
    Ok(Some((theme, depth)))
}

/// The record of the refusal of the argument `arg`, given `x`, where the
/// function takes the kind of object that the key `expected` names
/// (`rtemis_r8::diagnostic::facts::Takes`): its code is `not_<expected>`, its
/// Received describes `x`, and its suggestions give what the function takes
/// from what `x` is: for a factor type of `missing = TRUE` refused as a
/// column type, `type_option()` of the factor type
/// (`rtemis_r8::diagnostic::facts::column_type_suggestion()`). The record's
/// `function` comes from the call (`r8_raise()`).
///
/// @param arg Character: The argument.
/// @param x The argument's value.
/// @param expected Character: The kind of object that the function takes, such
///   as `"struct_type"`.
/// @return List: The record, as `r8_message()` returns it.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_argument_refusal(arg: &str, x: Robj, expected: &str) -> Result<List> {
    use rtemis_r8::diagnostic::facts::{Takes, WrongKind};
    let takes = Takes::from_key(expected)
        .ok_or_else(|| Error::Other(format!("no kind of argument `{expected}`")))?;
    let f = WrongKind {
        argument: arg.to_string(),
        takes,
        received: crate::diagnostic::received_of(unsafe { x.get() }),
    };
    let mut d = f.record(&rtemis_r8::problem::RSyntax);
    // A field type refused as a column type: the column type of the same
    // values, where one spelling states it.
    if matches!(takes, Takes::ColumnType)
        && let Ok(t) = crate::fieldtype::field_type(unsafe { x.get() })
        && let Some(s) = rtemis_r8::diagnostic::facts::column_type_suggestion(&t)
    {
        d.suggestions.push(s);
    }
    Ok(crate::diagnostic::record_r(&d))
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
    fn r8_qualified_names;
    fn r8_r_function_names;
    fn r8_word_namespace;
    fn r8_body_in_rust;
    fn r8_map_message;
    fn r8_message_line;
    fn r8_message_styled;
}
