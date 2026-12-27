//! The cases of the corpus of calculations over arrays and single values
//! (`rtemis_r8::table::owned::ArrayValue`).

use rtemis_r8::access::Json;
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::problem::Neutral;
use rtemis_r8::rules::calc::NotComputed;
use rtemis_r8::rules::shapes::shape_of;
use rtemis_r8::rules::{ExprPlace, NoSession, parse};
use rtemis_r8::table::owned::{ArrayValue, OwnedColumn, Settings, TableError};
use serde_json::{Value, json};

/// The value of `{"type": ..., "items": [...]}`, or of `value` in place of `items`.
fn value(of: &Value) -> Result<ArrayValue, String> {
    let kinds = [
        ColumnKind::Logical,
        ColumnKind::Integer,
        ColumnKind::Double,
        ColumnKind::Character,
        ColumnKind::Date,
    ];
    let kind = kinds.into_iter().find(|k| of["type"] == k.base_type());
    let ty = kind.and_then(ColumnKind::default_type).ok_or("no type")?;
    let (cells, is_array) = match of.get("items") {
        Some(items) => (items.clone(), true),
        None => (json!([of["value"]]), false),
    };
    let n = cells.as_array().map_or(0, Vec::len);
    let cells = OwnedColumn::from_access(Json::new(&cells), &ty, n).map_err(|e| e.to_string())?;
    Ok(match is_array {
        true => ArrayValue::Array(cells),
        false => ArrayValue::Single(cells),
    })
}

/// What differs from the case's `expect` in the value of `options.expression` over the
/// values `input`, or in its refusal, whose message is that of the shapes where they
/// refuse the expression.
pub fn run(case: &Value) -> Option<String> {
    let (expect, text) = (&case["expect"], case["options"]["expression"].as_str()?);
    let e = match parse(text, ExprPlace::Calculation, &NoSession) {
        Ok(e) => e,
        Err(e) => return Some(format!("does not read: {e:?}")),
    };
    let held = case["input"].as_object()?;
    let mut names = Vec::new();
    for (name, of) in held {
        match value(of) {
            Ok(x) => names.push((&**name, x)),
            Err(why) => return Some(format!("`{name}` does not read: {why}")),
        }
    }
    let shapes: Vec<_> = names.iter().map(|(n, x)| (*n, x.shape())).collect();
    let shape = shape_of(&e, &shapes);
    let names: Vec<_> = names.iter().map(|(n, x)| (*n, x)).collect();
    let made = ArrayValue::calculate(&e, &names, &Settings::default());
    let left_out = made.as_ref().map_or(0, |x| x.1);
    if json!(left_out) != *expect.get("left_out").unwrap_or(&json!(0)) {
        return Some(format!("{left_out} items left out"));
    }
    let refused = |code: &str, path: &str, message: String| {
        let found = json!({"refused": code, "path": path, "message": message});
        (*expect != found).then(|| format!("{found}, expected {expect}"))
    };
    match (made, shape) {
        (Ok((x, _)), Ok(shape)) => {
            if x.shape().is_array() != shape.is_array() {
                return Some(format!("{x:?}, of the shape {shape:?}"));
            }
            let want = value(expect);
            (want.as_ref() != Ok(&x)).then(|| format!("{x:?}, expected {want:?}"))
        }
        (Ok(_), Err(why)) => Some(format!("a value of a refused shape: {why:?}")),
        (Err(_), Err(why)) => refused(why.code, &why.path, why.message(&Neutral)),
        (Err(e), Ok(_)) => match e.why() {
            TableError::NotComputed { why, .. } => match &**why {
                NotComputed::Rule { errors, .. } => {
                    let why = &errors[0];
                    refused(why.code, &why.path, why.message(&Neutral))
                }
                NotComputed::Row { error, .. } => {
                    refused(error.cause.name(), "", error.cause.text().to_string())
                }
                why => Some(format!("{why:?}")),
            },
            why => Some(format!("{why:?}")),
        },
    }
}
