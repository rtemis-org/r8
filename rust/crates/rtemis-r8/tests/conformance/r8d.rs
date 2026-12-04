//! The cases of the operations `r8d_write` and `r8d_read`
//! (`conformance/README.md`): a table value in a host's form written as a
//! `.r8d` file, and a file read back, its contents compared, and written again
//! to the same bytes.
//!
//! spec: R8/r8d#layout

use std::io::Cursor;

use rtemis_r8::access::{base64_decode, base64_encode, is_na_real};
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::r8d::{Buffer, Contents, R8dError, Reader, Writer, write_table};
use rtemis_r8::rules::DocumentSet;
use serde_json::{Value, json};

use super::host;

/// The cells of one column, as the buffer holds them.
enum Cells {
    Logical(Vec<Option<bool>>),
    Int32(Vec<i32>, Option<String>),
    Float64(Vec<f64>, Option<String>),
    Int64(Vec<Option<i64>>),
    Dictionary(Vec<String>, Vec<i32>),
}

/// Every column's cells of the file that `reader` reads.
fn read_cells(reader: &mut Reader<Cursor<Vec<u8>>>) -> Result<Vec<Cells>, R8dError> {
    let rows = reader.contents().rows as usize;
    let buffers: Vec<Buffer> = reader.contents().columns.iter().map(|c| c.buffer).collect();
    let mut out = Vec::with_capacity(buffers.len());
    for (k, b) in buffers.into_iter().enumerate() {
        out.push(match b {
            Buffer::Logical => {
                let mut v = vec![None; rows];
                reader.logicals(k, &mut v, |x| x)?;
                Cells::Logical(v)
            }
            Buffer::Int32 => {
                let mut v = vec![0; rows];
                let zone = reader.i32s(k, &mut v)?;
                Cells::Int32(v, zone)
            }
            Buffer::Float64 => {
                let mut v = vec![0.0; rows];
                let zone = reader.f64s(k, &mut v)?;
                Cells::Float64(v, zone)
            }
            Buffer::Int64 => {
                let mut v = vec![None; rows];
                reader.i64s(k, &mut v, |x| x)?;
                Cells::Int64(v)
            }
            Buffer::Texts | Buffer::Levels => {
                let mut codes = vec![0; rows];
                let entries = reader.dictionary(k, &mut codes)?;
                Cells::Dictionary(entries, codes)
            }
        });
    }
    Ok(out)
}

/// The bytes of a file of `contents` and `cells`, written again.
fn rewritten(contents: &Contents, cells: &[Cells]) -> Result<Vec<u8>, R8dError> {
    let mut w = Writer::new(Vec::new())?;
    for c in cells {
        w.begin();
        match c {
            Cells::Logical(v) => {
                let b: Vec<u8> = v
                    .iter()
                    .map(|x| match x {
                        Some(false) => 0,
                        Some(true) => 1,
                        None => 2,
                    })
                    .collect();
                w.logicals(&b)?;
            }
            Cells::Int32(v, zone) => {
                if let Some(z) = zone {
                    w.text(z)?;
                }
                w.i32s(v)?;
            }
            Cells::Float64(v, zone) => {
                if let Some(z) = zone {
                    w.text(z)?;
                }
                w.f64s(v)?;
            }
            Cells::Int64(v) => {
                let m: Vec<i64> = v.iter().map(|x| x.unwrap_or(i64::MIN)).collect();
                w.i64s(&m)?;
            }
            Cells::Dictionary(entries, codes) => {
                w.dictionary(entries)?;
                w.i32s(codes)?;
            }
        }
        w.end()?;
    }
    w.finish(contents.footer())
}

/// A double as the expectation writes it: a number, `"NaN"`, `"Infinity"`,
/// `"-Infinity"`, or `null` for R's `NA_real_`.
fn double(x: f64) -> Value {
    if is_na_real(x) {
        Value::Null
    } else if x.is_nan() {
        json!("NaN")
    } else if x.is_infinite() {
        json!(if x > 0.0 { "Infinity" } else { "-Infinity" })
    } else {
        json!(x)
    }
}

fn kind_name(k: ColumnKind) -> &'static str {
    match k {
        ColumnKind::Logical => "logical",
        ColumnKind::Integer => "integer",
        ColumnKind::Double => "double",
        ColumnKind::Character => "character",
        ColumnKind::Date => "date",
        ColumnKind::DateTime => "posixct",
        ColumnKind::CivilDatetime => "civil_datetime",
        ColumnKind::Factor { .. } => "factor",
    }
}

/// The contents of a file as an expectation states them.
fn described(contents: &Contents, cells: &[Cells]) -> Value {
    let columns: Vec<Value> = contents
        .columns
        .iter()
        .zip(cells)
        .enumerate()
        .map(|(i, (c, cells))| {
            let mut e = json!({"name": c.name, "kind": kind_name(c.form.kind)});
            if let ColumnKind::Factor { ordered: true } = c.form.kind {
                e["ordered"] = json!(true);
            }
            if matches!(c.form.kind, ColumnKind::Date | ColumnKind::DateTime) {
                e["storage"] = json!(if c.form.integers {
                    "integers"
                } else {
                    "doubles"
                });
            }
            if c.form.zone_unstated {
                e["zone_unstated"] = json!(true);
            }
            if !c.declared && contents.metadata.stored(i).is_some() {
                e["stored"] = json!(true);
            }
            if let Some(u) = contents.metadata.facts(i).and_then(|f| f.unit.as_deref()) {
                e["unit"] = json!(u);
            }
            let levels = match &c.ty {
                rtemis_r8::ir::FieldType::Factor { levels, .. } => Some(levels.as_ref()),
                rtemis_r8::ir::FieldType::Option { inner } => match inner.as_ref() {
                    rtemis_r8::ir::FieldType::Factor { levels, .. } => Some(levels.as_ref()),
                    _ => None,
                },
                _ => None,
            };
            let label = |entries: &[String], c: i32| {
                usize::try_from(c)
                    .ok()
                    .and_then(|c| c.checked_sub(1))
                    .and_then(|k| entries.get(k))
                    .map_or(Value::Null, |s| json!(s))
            };
            e["cells"] = match cells {
                Cells::Logical(v) => json!(v),
                Cells::Int32(v, zone) => {
                    if let Some(z) = zone {
                        e["zone"] = json!(z);
                    }
                    match levels {
                        Some(levels) => {
                            let entries: Vec<String> =
                                levels.iter().map(|l| l.to_string()).collect();
                            Value::Array(v.iter().map(|&x| label(&entries, x)).collect())
                        }
                        None => Value::Array(
                            v.iter()
                                .map(|&x| if x == i32::MIN { Value::Null } else { json!(x) })
                                .collect(),
                        ),
                    }
                }
                Cells::Float64(v, zone) => {
                    if let Some(z) = zone {
                        e["zone"] = json!(z);
                    }
                    Value::Array(v.iter().map(|&x| double(x)).collect())
                }
                Cells::Int64(v) => json!(v),
                Cells::Dictionary(entries, codes) => {
                    if c.buffer == Buffer::Levels {
                        e["levels"] = json!(entries);
                    }
                    Value::Array(codes.iter().map(|&x| label(entries, x)).collect())
                }
            };
            e
        })
        .collect();
    json!({
        "type": contents.type_name.to_string(),
        "rows": contents.rows,
        "columns": columns,
    })
}

/// Reads `bytes`: the contents and the bytes written again, or the code of
/// the refusal.
fn read(bytes: Vec<u8>) -> Result<(Value, Vec<u8>), &'static str> {
    let code = |e: R8dError| {
        if std::env::var_os("R8_PRINT_R8D").is_some() {
            eprintln!("  refused: {e}");
        }
        e.code()
    };
    let mut reader = Reader::open(Cursor::new(bytes)).map_err(code)?;
    let cells = read_cells(&mut reader).map_err(code)?;
    let contents = reader.contents().clone();
    let again = rewritten(&contents, &cells).map_err(code)?;
    Ok((described(&contents, &cells), again))
}

/// Runs one `r8d_write` case: the value of `input`, in a host's form, written
/// as a file whose bytes are `expect.bytes`, which read back and write again
/// to the same bytes; or `expect.refused`, the code of the refusal.
pub fn run_write(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    let Some(docs) = ir else {
        return Some("an `r8d_write` case needs the suite's `ir`".into());
    };
    let ty = QualifiedName::parse(case["type"].as_str()?).ok()?;
    let host = match host::Host::read(&case["input"]) {
        Ok(h) => h,
        Err(e) => return Some(format!("the input does not read: {e}")),
    };
    let expect = &case["expect"];
    let bytes = match write_table(Vec::new(), host.root(), &ty, docs) {
        Ok(b) => b,
        Err(e) => {
            let want = expect.get("refused").and_then(Value::as_str);
            return (want != Some(e.code())).then(|| format!("refused as {}: {e}", e.code()));
        }
    };
    let got = base64_encode(&bytes);
    if let Some(want) = expect.get("refused") {
        return Some(format!("wrote {got}, expected the refusal {want}"));
    }
    if std::env::var_os("R8_PRINT_R8D").is_some() {
        eprintln!("{} {}: {got}", case["type"], case["id"]);
    }
    if expect["bytes"].as_str() != Some(got.as_str()) {
        return Some(format!("wrote {got}, expected {}", expect["bytes"]));
    }
    match read(bytes.clone()) {
        Ok((_, again)) if again == bytes => None,
        Ok((_, again)) => Some(format!(
            "the file read back writes {}",
            base64_encode(&again)
        )),
        Err(code) => Some(format!("the file written does not read: {code}")),
    }
}

/// Runs one `r8d_read` case: the file of `input.bytes`, read, its contents
/// compared with `expect` and written again to the same bytes; or
/// `expect.refused`, the code of the refusal.
pub fn run_read(case: &Value) -> Option<String> {
    let bytes = base64_decode(case["input"]["bytes"].as_str()?);
    let expect = &case["expect"];
    match read(bytes.clone()) {
        Err(code) => {
            let want = expect.get("refused").and_then(Value::as_str);
            (want != Some(code)).then(|| format!("refused as {code}, expected {expect}"))
        }
        Ok((got, again)) => {
            if std::env::var_os("R8_PRINT_R8D").is_some() {
                eprintln!("{}: {got}", case["id"]);
            }
            if expect.get("refused").is_some() {
                return Some(format!("read {got}, expected {expect}"));
            }
            if got != *expect {
                return Some(format!("read {got}, expected {expect}"));
            }
            (again != bytes).then(|| format!("the file writes again as {}", base64_encode(&again)))
        }
    }
}
