//! R's side of the record of a message (`rtemis_r8::diagnostic`): the
//! description of an R object that the line Received words, and the list from
//! which R raises a condition.

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_ffi::SEXPTYPE;
use rtemis_r8::diagnostic::call::CallExpr;
use rtemis_r8::diagnostic::{Diagnostic, Kind, Object, Received, Severity, Suggestion, one_line};

use crate::rview::{
    attr, attrib_raw, inherits, int_elt, is_null, real_elt, sexptype, string_elt, sym_class,
    sym_dim, sym_r8_enum, sym_r8_function, sym_r8_name, sym_r8_variant, xlen,
};
use rtemis_r8::problem::{RSyntax, Syntax};

/// The first string of the attribute `name` of `x`.
fn attr_text(x: SEXP, name: SEXP) -> Option<String> {
    let a = attr(x, name);
    (sexptype(a) == SEXPTYPE::STRSXP)
        .then(|| string_elt(a, 0).map(|s| s.into_owned()))
        .flatten()
}

/// The rows of a data frame or an R8 table: the length of its first column,
/// and its row names for a table of no columns.
fn rows(x: SEXP) -> u64 {
    if sexptype(x) == SEXPTYPE::VECSXP && xlen(x) > 0 {
        return xlen(unsafe { extendr_ffi::VECTOR_ELT(x, 0) }) as u64;
    }
    let rn = attrib_raw(x, unsafe { extendr_ffi::R_RowNamesSymbol });
    if sexptype(rn) == SEXPTYPE::INTSXP && xlen(rn) == 2 && int_elt(rn, 0) == i32::MIN {
        return u64::from(int_elt(rn, 1).unsigned_abs());
    }
    xlen(rn) as u64
}

/// The extents of a matrix, `None` for an object without two dimensions.
fn dims(x: SEXP) -> Option<(u64, u64)> {
    let d = attr(x, sym_dim());
    if xlen(d) != 2 {
        return None;
    }
    match sexptype(d) {
        SEXPTYPE::INTSXP => Some((int_elt(d, 0).max(0) as u64, int_elt(d, 1).max(0) as u64)),
        SEXPTYPE::REALSXP => Some((
            real_elt(d, 0).max(0.0) as u64,
            real_elt(d, 1).max(0.0) as u64,
        )),
        _ => None,
    }
}

/// The description of the R object `x`: its kind, its class or the qualified
/// name of its R8 type, and its sizes. `options(r8.show_values = FALSE)` leaves
/// out the one-line text of an R8 value and the text of a character vector.
pub(crate) fn received_of(x: SEXP) -> Received {
    let shown = !crate::rview::hides_values();
    let class = attr_text(x, sym_class());
    let n = xlen(x) as u64;
    if is_null(x) {
        return Received {
            class: Some("NULL".to_string()),
            ..Received::of(Object::Null)
        };
    }
    if let Some(t) = crate::value::type_name(x) {
        // A table's words name its type and its size, all that its one-line
        // text holds.
        let table = inherits(x, "r8_table");
        return Received {
            text: (!table && shown)
                .then(|| crate::text::received_line(x, &t))
                .flatten(),
            class: Some(t.into_owned()),
            rows: table.then(|| rows(x)),
            columns: table.then_some(n),
            ..Received::of(Object::Value)
        };
    }
    if inherits(x, "r8_function") {
        return Received {
            class: attr_text(x, sym_r8_function()),
            ..Received::of(Object::TypedFunction)
        };
    }
    if inherits(x, "r8_type") {
        return Received {
            class: attr_text(x, sym_r8_name()),
            ..Received::of(Object::Type)
        };
    }
    if inherits(x, "r8_variant_constructor") {
        return Received {
            class: attr_text(x, sym_r8_enum()),
            text: attr_text(x, sym_r8_variant()),
            ..Received::of(Object::Variant)
        };
    }
    if inherits(x, "r8_field_type") {
        return Received::of(Object::FieldType);
    }
    if inherits(x, "data.frame") {
        return Received {
            class,
            rows: Some(rows(x)),
            columns: Some(n),
            ..Received::of(Object::Table)
        };
    }
    if let Some((r, c)) = dims(x).filter(|_| sexptype(x) != SEXPTYPE::VECSXP) {
        return Received {
            class: Some("matrix".to_string()),
            rows: Some(r),
            columns: Some(c),
            ..Received::of(Object::Matrix)
        };
    }
    if let Some(c) = class {
        // The name of a trait and of a generic, by which the core states them.
        let name = match c.as_str() {
            "r8_trait" | "r8_from_trait" => {
                crate::reader::one_string(crate::reader::member(x, "name"))
            }
            "r8_generic" => attr_text(x, unsafe { extendr_ffi::Rf_install(c"r8_method".as_ptr()) }),
            _ => None,
        };
        return Received {
            text: name,
            class: Some(c),
            ..Received::of(Object::Other)
        };
    }
    let vector = |object| Received {
        length: Some(n),
        ..Received::of(object)
    };
    match sexptype(x) {
        SEXPTYPE::CLOSXP | SEXPTYPE::BUILTINSXP | SEXPTYPE::SPECIALSXP => {
            Received::of(Object::Function)
        }
        SEXPTYPE::SYMSXP | SEXPTYPE::LANGSXP => Received {
            text: Some(crate::fieldtype::deparse(x)),
            ..Received::of(Object::Expression)
        },
        SEXPTYPE::VECSXP => vector(Object::List),
        SEXPTYPE::STRSXP => Received {
            text: (n == 1 && shown)
                .then(|| string_elt(x, 0).map(|s| s.chars().take(40).collect()))
                .flatten(),
            ..vector(Object::Text)
        },
        SEXPTYPE::REALSXP | SEXPTYPE::INTSXP => vector(Object::Number),
        SEXPTYPE::LGLSXP => vector(Object::Logical),
        SEXPTYPE::ENVSXP => Received {
            class: Some("environment".to_string()),
            ..Received::of(Object::Other)
        },
        other => Received {
            class: Some(
                match other {
                    SEXPTYPE::EXTPTRSXP => "externalptr",
                    SEXPTYPE::CPLXSXP => "complex",
                    SEXPTYPE::RAWSXP => "raw",
                    SEXPTYPE::EXPRSXP => "expression",
                    _ => "object",
                }
                .to_string(),
            ),
            ..Received::of(Object::Other)
        },
    }
}

/// The description of an argument of a declaration that R8 refuses: that of
/// [`received_of`], with one number, one logical value, and one `NA` as R
/// writes them, so that `Inf` and `1.5` do not read as "a number".
pub(crate) fn given_of(x: SEXP) -> Received {
    let d = received_of(x);
    match xlen(x) {
        1 if d.class.is_none() => scalar_of(d, x),
        _ => d,
    }
}

/// The description `d` with the one element of the vector `x` as its text; a
/// number under `options(r8.show_values = FALSE)` stays without one.
fn scalar_of(d: Received, x: SEXP) -> Received {
    let text = match sexptype(x) {
        SEXPTYPE::REALSXP => crate::errors::as_character(real_elt(x, 0)),
        SEXPTYPE::INTSXP | SEXPTYPE::LGLSXP => match (int_elt(x, 0), sexptype(x)) {
            (i32::MIN, _) => "NA".to_string(),
            (v, SEXPTYPE::INTSXP) => v.to_string(),
            (v, _) => if v == 0 { "FALSE" } else { "TRUE" }.to_string(),
        },
        SEXPTYPE::STRSXP if string_elt(x, 0).is_none() => {
            return Received {
                object: Object::Other,
                text: Some("NA".to_string()),
                ..d
            };
        }
        _ => return d,
    };
    let word = !text.starts_with(|c: char| c.is_ascii_digit() || c == '-') || text == "-Inf";
    Received {
        text: (word || !crate::rview::hides_values()).then_some(text),
        ..d
    }
}

/// The description as an R list: `kind`, and `class`, `length`, `rows`,
/// `columns`, `text`, and `at` where they apply. A count is an integer, and a
/// double past R's integers, as R's `length()` writes the length of a long
/// vector; `at`, the position of one element, is counted from 1, as R indexes
/// the argument, so that `r8diagnostic()` gives `R8::DiagnosticReceived` its
/// stored form.
fn received_list(r: &Received) -> Robj {
    let mut names: Vec<&str> = vec!["kind"];
    let mut values: Vec<Robj> = vec![Robj::from(r.object.name())];
    if let Some(c) = &r.class {
        names.push("class");
        values.push(Robj::from(c.as_str()));
    }
    let number = |v: u64| match i32::try_from(v) {
        Ok(n) => Robj::from(n),
        Err(_) => Robj::from(v as f64),
    };
    for (name, v) in [
        ("length", r.length),
        ("rows", r.rows),
        ("columns", r.columns),
    ] {
        if let Some(v) = v {
            names.push(name);
            values.push(number(v));
        }
    }
    if let Some(t) = &r.text {
        names.push("text");
        values.push(Robj::from(t.as_str()));
    }
    if let Some(at) = r.at {
        names.push("at");
        values.push(number(at + 1));
    }
    List::from_names_and_values(names, values)
        .map(Robj::from)
        .unwrap_or_default()
}

/// The classes of the condition of a message of the code `code`, the kind
/// `kind`, and the severity `severity`, the most specific first:
/// `r8_info_converted`, `r8_conversion`, `r8_info`, `message`, `condition`;
/// between the first and the last three, the classes that the core gives
/// (`rtemis_r8::diagnostic::condition_classes()`), such as `r8_type_error`,
/// `r8_argument_error` for `not_struct_value`.
pub(crate) fn condition_class(code: &str, kind: Kind, severity: Severity) -> Vec<String> {
    let (own, base) = match severity {
        Severity::Error => ("r8_error", ["r8_error", "error", "condition"]),
        Severity::Warning => ("r8_warning", ["r8_warning", "warning", "condition"]),
        Severity::Info => ("r8_info", ["r8_info", "message", "condition"]),
    };
    let mut class = vec![format!("{own}_{code}")];
    class.extend(
        rtemis_r8::diagnostic::condition_classes(code, kind, severity)
            .into_iter()
            .map(str::to_string),
    );
    class.extend(base.iter().map(|c| c.to_string()));
    class
}

/// The record `d` as the R list from which `r8_fail()`, `r8_warn()`, and
/// `r8_inform()` raise a condition: `class`, the condition's classes; `severity` and `kind`;
/// `message`, the text in R's syntax; and the plain fields `code`,
/// `function_name`, the qualified name of the function that refused or `NULL`,
/// `headline`, `detail`, `expected`, `received`, `suggestions`, each element
/// of which holds `text`, `gloss`, and, where it shows code, `call`, the line
/// of the call in R's syntax, and `cause`. A suggestion of an action of a host
/// is its words in R's syntax, as a suggestion in words, and so is a call that closes a
/// sentence. `problems` is the
/// data frame of a value's problems, or `NULL`
/// (`crate::value_errors::record_problems()`). A call of a
/// suggestion writes the caller's expressions of the arguments of the call
/// whose body refuses (`crate::caller::record()`).
pub(crate) fn record_r(d: &Diagnostic) -> List {
    let d = &*crate::caller::record(d);
    let s = RSyntax;
    let class = condition_class(&d.code, d.kind, d.severity);
    let suggestions = List::from_values(d.suggestions.iter().map(|x| {
        let text = Robj::from(x.text(&s));
        let gloss = match x.gloss_leads {
            true => text.clone(),
            false => Robj::from(x.gloss_in(&s)),
        };
        match x.call.as_ref().filter(|_| !x.gloss_leads) {
            Some(c) => List::from_names_and_values(
                ["text", "call", "gloss"],
                [text, Robj::from(s.call(c)), gloss],
            )
            .map(Robj::from)
            .unwrap_or_default(),
            None => List::from_names_and_values(["text", "gloss"], [text, gloss])
                .map(Robj::from)
                .unwrap_or_default(),
        }
    }));
    List::from_names_and_values(
        [
            "class",
            "severity",
            "kind",
            "message",
            "code",
            "function_name",
            "headline",
            "detail",
            "expected",
            "received",
            "suggestions",
            "cause",
            "problems",
        ],
        [
            Robj::from(class),
            Robj::from(d.severity.name()),
            Robj::from(d.kind.name()),
            Robj::from(d.render(&s)),
            Robj::from(d.code.as_str()),
            d.function
                .as_deref()
                .map_or_else(|| Robj::from(()), Robj::from),
            Robj::from(one_line(d.headline.clone())),
            d.detail
                .as_deref()
                .map_or_else(|| Robj::from(()), Robj::from),
            (d.expected.clone().map(one_line)).map_or_else(|| Robj::from(()), Robj::from),
            d.received
                .as_ref()
                .map_or_else(|| Robj::from(()), received_list),
            Robj::from(suggestions),
            d.cause.as_ref().map_or_else(
                || Robj::from(()),
                |c| {
                    List::from_names_and_values(
                        ["code", "headline"],
                        [
                            c.code.as_deref().map_or_else(|| Robj::from(()), Robj::from),
                            Robj::from(c.headline.as_str()),
                        ],
                    )
                    .map(Robj::from)
                    .unwrap_or_default()
                },
            ),
            crate::value_errors::record_problems(d),
        ],
    )
    .unwrap_or_default()
}

/// `R's list -> Suggestion`: a suggestion of a condition, as [`record_r()`]
/// writes it, read back: its `call` as code of R, and its `gloss`; `None` for
/// `NULL` and for a list without a text.
pub(crate) fn suggestion_of(x: &Robj) -> Option<Suggestion> {
    let text = |name: &str| x.dollar(name).ok()?.as_str().map(str::to_string);
    let gloss = text("gloss").unwrap_or_default();
    match text("call") {
        Some(call) => Some(Suggestion::call(CallExpr::Source(call), gloss)),
        None => (!gloss.is_empty()).then(|| Suggestion::words(gloss)),
    }
}

/// The description of an R object, as the line Received of a message words it.
///
/// @param x Object.
/// @return List: `kind`, and `class`, `length`, `rows`, `columns`, and `text`
///   where they apply.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_received(x: Robj) -> Robj {
    received_list(&received_of(unsafe { x.get() }))
}

/// The codes of the messages of the core's catalog
/// (`rtemis_r8::diagnostic::catalog`), the codes of the refusals of an
/// argument of the wrong kind among them, in the order of their bytes: the
/// codes that the check of the conditions of R8's tests admits.
///
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_catalog_codes() -> Vec<String> {
    use rtemis_r8::diagnostic::catalog;
    let mut codes: Vec<String> = catalog::entries().map(|e| e.code()).collect();
    codes.extend(catalog::refusals().into_iter().map(|(code, _)| code));
    codes.sort();
    codes.dedup();
    codes
}

extendr_module! {
    mod diagnostic;
    fn r8_catalog_codes;
    fn r8_received;
}
