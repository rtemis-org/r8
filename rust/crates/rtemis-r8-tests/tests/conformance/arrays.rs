//! The cases of the corpus of calculations over arrays and single values
//! (`rtemis_r8::table::owned::ArrayValue`).

use rtemis_r8::access::Json;
use std::sync::Arc;

use rtemis_r8::ir::Logic;
use rtemis_r8::metadata::{ColumnKind, TableMetadata};
use rtemis_r8::problem::Neutral;
use rtemis_r8::rules::calc::NotComputed;
use rtemis_r8::rules::shapes::shape_of;
use rtemis_r8::rules::{ExprPlace, ItemsMissing, NoSession, parse};
use rtemis_r8::table::owned::{ArrayValue, ColumnNames, OwnedColumn, Settings, Table, TableError};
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
        true => ArrayValue::array(cells),
        false => ArrayValue::single(cells),
    })
}

/// What differs from the case's `expect` in the value of `options.expression` over the
/// values `input`, or in its refusal, whose message is that of the shapes where they
/// refuse the expression.
pub fn run(case: &Value) -> Option<String> {
    let (expect, text) = (&case["expect"], case["options"]["expression"].as_str()?);
    let e = match parse(text, ExprPlace::Arrays, &NoSession) {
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
    let left_out = made.as_ref().map_or(0, |x| counted(&x.1.items_missing));
    if json!(left_out) != *expect.get("left_out").unwrap_or(&json!(0)) {
        return Some(format!("{left_out} items left out"));
    }
    let differs = |x: &(_, rtemis_r8::table::owned::Notes)| super::nan_differs(&x.1, expect);
    if let Some(differs) = made.as_ref().ok().and_then(differs) {
        return Some(differs);
    }
    match (made, shape) {
        (Ok((x, _)), Ok(shape)) => {
            if x.shape().is_array() != shape.is_array() {
                return Some(format!("{x:?}, of the shape {shape:?}"));
            }
            let want = value(expect);
            (want.as_ref() != Ok(&x)).then(|| format!("{x:?}, expected {want:?}"))
        }
        (Ok(_), Err(why)) => Some(format!("a value of a refused shape: {why:?}")),
        (Err(_), Err(why)) => refused(expect, why.code, &why.path, why.message(&Neutral)),
        (Err(e), Ok(_)) => refusal(expect, &e),
    }
}

/// The number of the items that every `filter()` leaves out.
fn counted(left_out: &[ItemsMissing]) -> u64 {
    left_out.iter().map(|x| x.count).sum()
}

/// What differs from `expect` in a refusal.
fn refused(expect: &Value, code: &str, path: &str, message: String) -> Option<String> {
    let found = json!({"refused": code, "path": path, "message": message});
    (*expect != found).then(|| format!("{found}, expected {expect}"))
}

/// What differs from `expect` in the error `e` of a calculation.
fn refusal(expect: &Value, e: &rtemis_r8::Error) -> Option<String> {
    let TableError::NotComputed { why, .. } = e.why() else {
        return Some(format!("{:?}", e.why()));
    };
    match &**why {
        NotComputed::Rule { errors, .. } | NotComputed::Entry { errors, .. } => {
            let why = &errors[0];
            refused(expect, why.code, &why.path, why.message(&Neutral))
        }
        NotComputed::Row { error, .. } => {
            let cause = error.cause;
            refused(expect, cause.name(), "", cause.text().to_string())
        }
        why => Some(format!("{why:?}")),
    }
}

/// What differs from the case's `expect` in the map of `options.function` over the columns
/// `input`, or in its refusal.
pub fn run_map_columns(case: &Value) -> Option<String> {
    let (expect, text) = (&case["expect"], case["options"]["function"].as_str()?);
    let of = match parse(&format!("map(x, {text})"), ExprPlace::Arrays, &NoSession) {
        Ok(Logic::Call { args, .. }) => args,
        e => return Some(format!("does not read: {e:?}")),
    };
    let Logic::Closure(function) = &of[1] else {
        return Some("no function".to_string());
    };
    let (mut names, mut columns) = (Vec::new(), Vec::new());
    for (name, of) in case["input"].as_object()? {
        match value(of) {
            Ok(x) => columns.push(x.cells().clone()),
            Err(why) => return Some(format!("`{name}` does not read: {why}")),
        }
        names.push(&**name);
    }
    let mut metadata = TableMetadata::builder(columns.len());
    for x in &columns {
        metadata.push(x.stored_type(), Default::default());
    }
    let rows = columns.first().map_or(0, OwnedColumn::len);
    let named = Arc::new(ColumnNames::from_iter(&names));
    let table = Table::new(rows, named, columns, Arc::new(metadata.finish())).unwrap();
    let (made, notes) = match table.map_columns(function, &Settings::default()) {
        Ok(made) => made,
        Err(e) => return refusal(expect, &e),
    };
    let left_out = counted(&notes.items_missing);
    if json!(left_out) != *expect.get("left_out").unwrap_or(&json!(0)) {
        return Some(format!("{left_out} cells left out"));
    }
    if let Some(differs) = super::nan_differs(&notes, expect) {
        return Some(differs);
    }
    let Some(want) = expect["columns"].as_object() else {
        return Some(format!("{:?}, expected {expect}", made.columns()));
    };
    if made.names().iter().ne(names) || want.len() != made.columns().len() {
        return Some(format!("other columns than {expect}"));
    }
    made.names().iter().zip(made.columns()).find_map(|(n, x)| {
        let want = value(&want[n]);
        let x = ArrayValue::array(x.clone());
        (want.as_ref() != Ok(&x)).then(|| format!("`{n}` {x:?}, expected {want:?}"))
    })
}
