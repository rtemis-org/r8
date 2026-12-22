//! The JSON documents of R8's tests: the suites of the conformance corpus
//! (`conformance/README.md`), their IR documents, the canonical text of a
//! fixture, and call documents (`diagnostic::call`), each between JSON text
//! and R objects. The functions are internal, and R8's tests alone call them:
//! a test runs against any build of R8, a build for CRAN included.

use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use rtemis_r8::canonical::canonical_text;
use rtemis_r8::ir::json::forms::DocumentForm;
use rtemis_r8::problem::{RSyntax, Syntax};
use rtemis_r8::rules::DocumentSet;
use serde_json::{Map, Value};

use crate::values::fail;

/// Converts an R object built by the declaration constructors to JSON: a
/// named list is an object, an empty one with names (`named list()`, as
/// jsonlite and `r8_json_parse()` read `{}`) included, an unnamed list an
/// array, a length-one atomic vector a scalar, a longer one an array, and
/// `NULL` is `null`.
fn to_json(x: &Robj, path: &str) -> Result<Value> {
    let scalar_or_array = |items: Vec<Value>| -> Value {
        if items.len() == 1 {
            items.into_iter().next().unwrap()
        } else {
            Value::Array(items)
        }
    };
    // `json_ir()`: JSON text spliced into the IR as written.
    // `int64()`: an integer beyond 2^53, as its decimal digits.
    if x.inherits("r8_int64") {
        let text =
            crate::utf8::one(x).ok_or_else(|| fail(format!("{path}: int64() holds one string")))?;
        return text
            .parse::<i64>()
            .map(Value::from)
            .or_else(|_| text.parse::<u64>().map(Value::from))
            .map_err(|_| fail(format!("{path}: int64() holds the digits of one integer")));
    }
    if x.inherits("r8_json_ir") {
        let text = crate::utf8::one(x)
            .ok_or_else(|| fail(format!("{path}: json_ir() holds one string")))?;
        return serde_json::from_str(&text)
            .map_err(|e| fail(format!("{path}: the text of json_ir() is not JSON: {e}")));
    }
    match x.rtype() {
        Rtype::Null => Ok(Value::Null),
        Rtype::Logicals => {
            let s = x.as_logical_slice().unwrap_or_default();
            if s.iter().any(|b| b.is_na()) {
                return Err(fail(format!("{path}: a declaration holds no NA")));
            }
            Ok(scalar_or_array(
                s.iter().map(|b| Value::Bool(b.is_true())).collect(),
            ))
        }
        Rtype::Integers => {
            let s = x.as_integer_slice().unwrap_or_default();
            if s.contains(&i32::MIN) {
                return Err(fail(format!("{path}: a declaration holds no NA")));
            }
            Ok(scalar_or_array(s.iter().map(|&i| Value::from(i)).collect()))
        }
        Rtype::Doubles => {
            let s = x.as_real_slice().unwrap_or_default();
            let mut out = Vec::with_capacity(s.len());
            for &d in s {
                out.push(
                    serde_json::Number::from_f64(d)
                        .map(Value::Number)
                        .ok_or_else(|| {
                            fail(format!("{path}: a declaration holds finite numbers only"))
                        })?,
                );
            }
            Ok(scalar_or_array(out))
        }
        Rtype::Strings => {
            let mut out = Vec::new();
            for s in crate::utf8::all(x).unwrap_or_default() {
                let Some(s) = s else {
                    return Err(fail(format!("{path}: a declaration holds no NA")));
                };
                out.push(Value::from(s));
            }
            Ok(scalar_or_array(out))
        }
        Rtype::List => {
            let list = x.as_list().unwrap();
            let names =
                crate::utf8::names(x).filter(|n| n.is_empty() || n.iter().any(|s| !s.is_empty()));
            if let Some(names) = names {
                let mut m = Map::new();
                for (k, v) in names.iter().zip(list.values()) {
                    m.insert(k.to_string(), to_json(&v, &format!("{path}/{k}"))?);
                }
                Ok(Value::Object(m))
            } else {
                list.values()
                    .enumerate()
                    .map(|(i, v)| to_json(&v, &format!("{path}/{i}")))
                    .collect::<Result<Vec<_>>>()
                    .map(Value::Array)
            }
        }
        other => Err(fail(format!(
            "{path}: a declaration cannot hold an R object of type {other:?}"
        ))),
    }
}

/// JSON text of an R declaration object.
///
/// @param x List: A declaration built by the R8 constructors.
/// @return Character: The JSON text.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_ir_json(x: Robj) -> Result<String> {
    to_json(&x, "").map(|v| v.to_string())
}

/// JSON text as R objects: `null` as `NULL`, a boolean as a logical, an
/// integer of 32 bits as an integer, another integer as its JSON text of class
/// `r8_json_ir` (which `r8_ir_json()` writes back unchanged), any other number
/// as a double, a string as a character, an array as an unnamed list, and an
/// object as a named list. Each number reads back through `r8_ir_json()` as
/// written.
///
/// @param json Character: JSON text.
/// @return The R object.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_json_parse(json: crate::utf8::Utf8) -> Result<Robj> {
    let json: &str = &json;
    let v: Value = serde_json::from_str(json).map_err(|e| fail(format!("not JSON: {e}")))?;
    Ok(from_json(&v))
}

/// The R object of a JSON value, as [`r8_json_parse`] describes.
fn from_json(v: &Value) -> Robj {
    match v {
        Value::Null => Robj::from(()),
        Value::Bool(b) => Robj::from(*b),
        Value::Number(n) => {
            if n.is_f64() {
                Robj::from(n.as_f64().unwrap_or(f64::NAN))
            } else if let Some(i) = n.as_i64().and_then(|i| i32::try_from(i).ok())
                && i != i32::MIN
            {
                Robj::from(i)
            } else {
                let mut r = Robj::from(n.to_string());
                let _ = r.set_class(["r8_json_ir"]);
                r
            }
        }
        Value::String(s) => Robj::from(s.as_str()),
        Value::Array(items) => List::from_values(items.iter().map(from_json)).into(),
        Value::Object(m) => List::from_names_and_values(m.keys(), m.values().map(from_json))
            .map(Robj::from)
            .unwrap_or_else(|_| Robj::from(())),
    }
}

/// The R lists of the JSON text of an IR document, as the declaration
/// functions build them (`irser`). Each number where no declared type decides
/// its kind reads in R8's JSON form, a plain number as a double and
/// `{"$integer": n}` as an integer, and is written in R's kinds.
/// spec: R8/cleanup#the-json-form-of-a-number-without-a-declared-type
///
/// @param json Character: The JSON text of an IR document.
/// @return List: The document.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_ir_parse(json: crate::utf8::Utf8) -> Result<Robj> {
    let form: DocumentForm = serde_json::from_str(&json).map_err(|e| fail(e.to_string()))?;
    crate::irser::to_r(&form).map_err(|e| fail(e.to_string()))
}

/// Whether the IR documents `written` read to the declarations of `original`,
/// as the core's `DocumentSet::reads_same()` compares them: the test of the
/// corpus's round trips through jsonlite.
/// spec: R8/cleanup#the-json-form-of-a-number-without-a-declared-type
///
/// @param original Character: The texts of a set of IR documents.
/// @param written Character: The texts of the same set, as a tool writes them.
/// @return Logical: `NA` where `original` does not read, `FALSE` where
///   `written` does not read or reads to other declarations.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_ir_same(original: crate::utf8::Utf8s, written: crate::utf8::Utf8s) -> Rbool {
    DocumentSet::reads_same(&original, &written).map_or(Rbool::na(), Rbool::from)
}

/// The RFC 8785 canonical text of JSON text.
///
/// @param json Character: JSON text.
/// @return Character: The canonical text.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_canonical_json(json: crate::utf8::Utf8) -> Result<String> {
    let json: &str = &json;
    let v: Value = serde_json::from_str(json).map_err(|e| fail(format!("not JSON: {e}")))?;
    Ok(canonical_text(&v))
}

/// The text of a call document in R's syntax, or in the neutral syntax of the
/// shell.
///
/// @param json Character: The call document.
/// @param syntax Character \{"r", "neutral"\}.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_call_text(json: &str, syntax: &str) -> Result<String> {
    let doc =
        rtemis_r8::diagnostic::call::CallExpr::from_document_text(json).map_err(Error::Other)?;
    Ok(match syntax {
        "neutral" => rtemis_r8::problem::Neutral.call(&doc),
        _ => RSyntax.call(&doc),
    })
}

extendr_module! {
    mod corpus;
    fn r8_ir_json;
    fn r8_canonical_json;
    fn r8_json_parse;
    fn r8_ir_parse;
    fn r8_ir_same;
    fn r8_call_text;
}
