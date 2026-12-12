//! The messages of R8's functions in R, over `rtemis_r8::message`: the text
//! that the core words, and the line that R prints with base `message()`.
//!
//! spec: R8/raven#summaries

use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use rtemis_r8::message::{Body, Path, Place, Size, line_text, map_end_text, map_start_text};

/// The language of the host, in the texts of messages.
pub(crate) const HOST: &str = "R";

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

/// The text of a message of a long map, and the engine of its work.
///
/// @param phase Character \{"start", "end"\}: The message.
/// @param fields List: `label`, the function's name; `path`, `"rust"` for a
///   table's map or `"host"` for a list's; `functions` and `in_rust`, the
///   functions called and whether each body is compiled code; for `"start"`,
///   `columns`, `groups`, `items`, and `calls`, each or `NULL`; for `"end"`,
///   `wall`, `cpu`, and `threads`.
/// @return List: `text` and `engine`.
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
    Ok(list!(text = text, engine = place.engine().name(HOST)))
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

/// The closing line of the problems of a table whose extra columns of doubles
/// hold infinite values (`not_finite`) or NaN (`nan_value`), with the codes
/// `codes`, the paths `paths`, and the expected values `expected`, which
/// tell a double's NaN from a date's: what admits them, the flag in the type that
/// `r8to_raven(x, types = )` gives each column (`context` `"raven"`), and
/// the flag in the type of `calc(type = )` for a computed column (`"calc"`);
/// `None` where no problem
/// is of these. A raven's column given no type admits both, so a refusal in
/// a raven comes from the type given, whose other parts the line keeps.
/// spec: R8/raven#values
pub(crate) fn flags_closing(
    codes: &[Option<String>],
    paths: &[Option<String>],
    expected: &[Option<String>],
    context: &str,
) -> Option<String> {
    let mut columns: Vec<(String, bool, bool)> = Vec::new();
    for (i, (code, path)) in codes.iter().zip(paths).enumerate() {
        let (infinite, nan) = match code.as_deref() {
            Some("not_finite") => (true, false),
            // The NaN of a date or a date-time, which no flag admits.
            Some("nan_value") if is_time(expected.get(i).and_then(|e| e.as_deref())) => continue,
            Some("nan_value") => (false, true),
            _ => continue,
        };
        let column = path
            .as_deref()
            .unwrap_or_default()
            .trim_start_matches('/')
            .split('/')
            .next()
            .unwrap_or_default()
            .replace("~1", "/")
            .replace("~0", "~");
        match columns.iter_mut().find(|(c, _, _)| *c == column) {
            Some(c) => {
                c.1 |= infinite;
                c.2 |= nan;
            }
            None => columns.push((column, infinite, nan)),
        }
    }
    if columns.is_empty() {
        return None;
    }
    let flag = |infinite: bool, nan: bool| match (infinite, nan) {
        (true, true) => "`infinite = TRUE, nan = TRUE`",
        (true, false) => "`infinite = TRUE`",
        _ => "`nan = TRUE`",
    };
    // A computed column without `type` admits both, so a refusal comes from
    // the type given, whose other parts the line keeps.
    if context == "calc" {
        let (infinite, nan) = columns
            .iter()
            .fold((false, false), |a, c| (a.0 | c.1, a.1 | c.2));
        return Some(format!(
            "the type of calc(expr, type = ) admits these values with {}",
            flag(infinite, nan)
        ));
    }
    let listed: Vec<String> = columns
        .iter()
        .map(|(c, i, n)| format!("{} in the type of `{c}`", flag(*i, *n)))
        .collect();
    Some(format!(
        "{} in `types` admits these values",
        rtemis_r8::problem::and_list(&listed)
    ))
}

/// The functions of conversion that take the permission arguments
/// `reorder_levels` and `round_to_microsecond`.
const CONVERTERS: &str = "`r8convert()`, `r8conform()`, `r8to_raven()`, or `r8set()`";

/// The suggestion of a value that is NaN where its type does not admit it.
pub(crate) const NAN_HINT: &str =
    "admit NaN with `nan = TRUE` in the type, where a calculation may give no number";

/// The suggestion of a missing value, `NA`, at one value or in a cell of a
/// type that admits none.
const NA_HINT: &str = "admit a missing value with `type_option()` in the type";

/// The suggestion of a cell or an element of a date, a date-time, or a civil
/// date-time that is NaN, whose types admit none (`rview::TIME_NOUNS`).
pub(crate) const TIME_NAN_HINT: &str = "give NA for NaN with `x[is.nan(x)] <- NA`, a missing value that `type_option()` in the type admits";

/// Whether a problem's expected value is a date, a date-time, or a civil
/// date-time, whose NaN no flag of the type admits.
pub(crate) fn is_time(expected: Option<&str>) -> bool {
    expected.is_some_and(|e| crate::rview::TIME_NOUNS.contains(&e))
}

/// The suggestion of each of a value's problems that the R object given for
/// its field decides, the lossless conversion of a common R mistake, or that
/// the problem carries, the omission of a `null` argument of a document of a
/// call:
/// `type_option()` in the type for `NA` at one value or in an element,
/// `as.ordered()` or
/// `factor(x, ordered = FALSE)` for a factor of the other ordered flag,
/// `as.character()` for another factor, `unname()` or `attributes(x)[...] <-
/// NULL` for attributes that leave the values, and `remove_attributes = TRUE`
/// within `r8conform()`, `drop_members = TRUE` for a member that is not a
/// field within `r8conform()`, `factor(x, levels = )` for texts given for a
/// factor, `R8.io::r8set_types()` for a column of texts of a table where
/// another type is declared, `3L` for a whole double where an integer is
/// declared,
/// `nan = TRUE` in the type for NaN, `x[is.nan(x)] <- NA` for the NaN of a
/// date or a date-time, `factor(x, levels = c(...))` with the
/// declared levels for a factor of other levels or of the declared levels in
/// another order, and `reorder_levels = TRUE` for the latter, R's `round()`,
/// `round_to_microsecond = TRUE`, and the type's flag for a date-time below
/// the microsecond, `x[order(names(x), method = "radix")]` for a map whose
/// names are not sorted by code point, and `.POSIXct(unlist(x), tz = )` for a
/// list of date-times in several zones given for a map of open date-times.
///
/// @param errors List: The problems, with `code`, `where` (the path in R),
///   `message`, `expected`, and `suggestion`.
/// @param inputs Optional named list: The R objects given for the fields;
///   `NULL` gives the suggestions that a problem's code decides alone.
/// @param table Logical: Whether the fields are the columns of a table.
/// @param conform Logical: Whether `r8conform()` gave the fields, whose
///   permission arguments the suggestions name.
/// @param own_type Logical: Whether the type is that of an argument of R8's
///   own functions, which the user does not declare: the suggestions that
///   change the type (`nan_value`, `na_value`, `missing_value`) are left out.
/// @return Character: One suggestion per problem, `NA` where none applies.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_input_hints(
    errors: List,
    inputs: Robj,
    table: bool,
    conform: bool,
    own_type: bool,
) -> Strings {
    use crate::rview::{inherits, list_member, number_elt, sexptype, strings, xlen};
    use extendr_ffi::SEXPTYPE;
    let e: Robj = errors.into();
    let e = unsafe { e.get() };
    let column = |name: &str| -> Vec<Option<String>> {
        list_member(e, name)
            .map(|v| {
                strings(v)
                    .into_iter()
                    .map(|s| s.map(|s| s.into_owned()))
                    .collect()
            })
            .unwrap_or_default()
    };
    let (codes, wheres, messages) = (column("code"), column("where"), column("message"));
    let (expected, own) = (column("expected"), column("suggestion"));
    let paths = column("path");
    let removals = column("removal");
    let levels = column("levels");
    let n = codes.len();
    let x = unsafe { inputs.get() };
    // The objects given, by field; none for a value checked whole, such as a
    // result.
    let given = !crate::rview::is_null(x) && list_member(e, "where").is_some();
    let names: Vec<Option<String>> = if given {
        let nm = unsafe { extendr_ffi::Rf_getAttrib(x, extendr_ffi::R_NamesSymbol) };
        strings(nm)
            .into_iter()
            .map(|s| s.map(|s| s.into_owned()))
            .collect()
    } else {
        Vec::new()
    };
    let hint = |i: usize| -> Option<String> {
        let code = codes[i].as_deref().unwrap_or_default();
        // The suggestions that the code alone decides, which need no object
        // given: `NA` is the missing value of one value, an element, and a
        // cell alike, which `type_option()` of the scalar type admits.
        match code {
            // A `null` argument of a document of a call: the core's suggestion
            // to omit it (`rtemis_r8::call::read_call()`).
            "missing_value" if own.get(i).is_some_and(Option::is_some) => {
                return own[i].clone();
            }
            "nan_value" | "na_value" | "missing_value" if own_type => return None,
            // The NaN of a date or a date-time, whose missing value is `NA`
            // at one value and in a cell alike.
            "nan_value" if is_time(expected.get(i).and_then(|e| e.as_deref())) => {
                return Some(TIME_NAN_HINT.to_string());
            }
            "nan_value" => return Some(NAN_HINT.to_string()),
            "na_value" | "missing_value" => return Some(NA_HINT.to_string()),
            "levels_order" => {
                let c = levels.get(i).cloned().flatten()?;
                return Some(format!(
                    "reorder the levels to the declared order with `factor(x, levels = {c})`, or with `reorder_levels = TRUE` in {CONVERTERS}"
                ));
            }
            // R's `round()` rounds half to even, as the permission and the
            // type's flag do (`rtemis_r8::access::micros_nearest()`), so the
            // three give the same instants. spec: R8/class-system#validation
            "not_microsecond" => {
                return Some(format!(
                    "round to the nearest microsecond with `.POSIXct(round(unclass(x) * 1e6) / 1e6, tz = attr(x, \"tzone\"))`, with `round_to_microsecond = TRUE` in {CONVERTERS}, or with `round_to_microsecond = TRUE` in the type"
                ));
            }
            "levels_absent" | "levels_undeclared" => {
                let c = levels.get(i).cloned().flatten()?;
                return Some(format!(
                    "give the factor the declared levels with `factor(x, levels = {c})`"
                ));
            }
            // The objects of a JSON value, sorted by UTF-16 code unit, which
            // `order()` does not give, at any depth within the value.
            "names_order"
                if expected.get(i).and_then(|e| e.as_deref())
                    == rtemis_r8::problem::Problem::SortedNames(
                        rtemis_r8::problem::NameOrder::Utf16,
                    )
                    .expected(None, &rtemis_r8::problem::RSyntax)
                    .as_deref() =>
            {
                return Some(
                    "sort the names of each object by UTF-16 code unit with `r8conform()`"
                        .to_string(),
                );
            }
            "names_order" => {
                return Some(
                    "sort the names by code point with `x[order(names(x), method = \"radix\")]`"
                        .to_string(),
                );
            }
            // The two repairs of date-times in a zone outside the IANA
            // database, which the core words (`zone_repairs_text()`).
            "zone_unknown" => {
                return Some(rtemis_r8::diagnostic::relations::zone_repairs_text(
                    own.get(i).cloned().flatten().as_deref(),
                    &rtemis_r8::problem::RSyntax,
                ));
            }
            "zones_differ" => {
                return Some(
                    "give the date-times one zone, as one vector: `.POSIXct(unlist(x), tz = attr(x[[1]], \"tzone\"))`"
                        .to_string(),
                );
            }
            _ if !given => return None,
            _ => {}
        }
        let place = wheres.get(i).cloned().flatten().unwrap_or_default();
        if place.is_empty() {
            return None;
        }
        let field = names
            .iter()
            .position(|m| m.as_deref() == Some(place.as_str()))
            .map(|k| unsafe { extendr_ffi::VECTOR_ELT(x, k as isize) });
        // The attributes of an item within a field, such as an item of a JSON
        // value, are found at the problem's path.
        let obj = match field {
            Some(obj) => obj,
            None if code == "unknown_attributes" => paths
                .get(i)
                .cloned()
                .flatten()
                .and_then(|p| crate::rview::at_pointer(x, &p))
                .unwrap_or_else(crate::rview::nil),
            None => return None,
        };
        let message = messages.get(i).cloned().flatten().unwrap_or_default();
        let of_type = code == "type_mismatch";
        Some(match code {
            // A factor whose ordered flag is the other one.
            _ if of_type
                && inherits(obj, "factor")
                && (message.contains("be an ordered factor")
                    || message.contains("be an unordered factor")) =>
            {
                if inherits(obj, "ordered") {
                    "remove the order with `factor(x, ordered = FALSE)`".to_string()
                } else {
                    "order the levels as they stand with `as.ordered()`".to_string()
                }
            }
            _ if (of_type || code == "unknown_attributes") && inherits(obj, "factor") => {
                "give the factor's labels with `as.character()`".to_string()
            }
            // A data frame of a class of no table that a table field stores
            // (`rview::table_attributes()`): its columns as a plain data frame.
            "unknown_attributes"
                if inherits(obj, "data.frame") && removals.get(i).cloned().flatten().is_none() =>
            {
                "keep the columns as a plain data frame with `as.data.frame(x)`".to_string()
            }
            // The attributes that the value keeps its values without, which the
            // core reports as removable (`removal()` in `values.rs`): the
            // permission in `r8conform()`, and R's own expression elsewhere.
            // A classed object or a matrix given for plain values has none,
            // since no removal makes it a value of the type.
            "unknown_attributes" => {
                let removal = removals.get(i).cloned().flatten()?;
                let (what, text) = removal.split_once('\u{1f}')?;
                if conform {
                    format!("remove the {what} with `remove_attributes = TRUE` in `r8conform()`")
                } else {
                    text.to_string()
                }
            }
            "unknown_field" if conform => {
                "drop the members that are not fields with `drop_members = TRUE` in `r8conform()`"
                    .to_string()
            }
            _ if table
                && of_type
                && sexptype(obj) == SEXPTYPE::STRSXP
                && !message.contains("must be a character") =>
            {
                "read the texts as their types with `R8.io::r8set_types()`".to_string()
            }
            // Texts given for a factor: the levels and their order are the
            // caller's to state.
            _ if of_type && sexptype(obj) == SEXPTYPE::STRSXP && message.contains("factor") => {
                "make a factor of its levels in their order with `factor(x, levels = )`".to_string()
            }
            _ if of_type
                && message.contains("integer")
                && sexptype(obj) == SEXPTYPE::REALSXP
                && xlen(obj) == 1 =>
            {
                let v = number_elt(obj, 0).filter(|v| {
                    v.is_finite() && *v == v.round() && v.abs() <= f64::from(i32::MAX)
                })?;
                format!("write the integer as `{}L`", v as i64)
            }
            _ => return None,
        })
    };
    Strings::from_values((0..n).map(|i| match hint(i) {
        Some(h) => Rstr::from(h),
        None => Rstr::na(),
    }))
}

/// The problem of a method that returns `Self` and returns a value of another
/// type, as the problems of a result: the value expected, of the type
/// `type_text` of the first dispatched argument, and the object received,
/// `value`.
///
/// @param type_text Character: The type of the first dispatched argument, its R8
///   type or its first class.
/// @param value The result.
/// @return List: The problem, as `errors_list()` gives a value's problems.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_self_problems(type_text: &str, value: Robj) -> List {
    let received = crate::diagnostic::received_of(unsafe { value.get() });
    let e = rtemis_r8::validate::ValueError {
        code: "return_type",
        message: format!("a value of `{type_text}`, the type of the first dispatched argument"),
        ..Default::default()
    };
    let mut list = crate::values::errors_list(&[e]);
    let words = received.words(&rtemis_r8::problem::RSyntax);
    let _ = list.set_elt(
        list.names()
            .and_then(|mut n| n.position(|m| m == "received"))
            .unwrap_or(0),
        Robj::from(words),
    );
    list
}

extendr_module! {
    mod message;
    fn r8_input_hints;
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
