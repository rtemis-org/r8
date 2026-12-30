//! The cases of the operations `r8d_write`, `r8d_read`, `descriptor_write`,
//! and `descriptor_read` (`conformance/README.md`): a value in a host's form
//! written as a `.r8d` file, and a file read back into the host form of the
//! corpus, its `R8V2` hash and, for a table, its columns compared, and written
//! again to the same bytes; a table value's descriptor, and the cells of a
//! table read by a descriptor into the value that it describes.

use std::io::{Cursor, Read, Seek};

use rtemis_r8::access::Access;
use rtemis_r8::access::{base64_decode, base64_encode, is_na_real};
use rtemis_r8::hash::{HashOptions, SensitiveMode, content_hash};
use rtemis_r8::ir::{FieldType, TypeDef, VariantKind};
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::r8d::{
    Buffer, Build, Cells, Descriptor, Differ, FileLookup, R8dError, Reader, TableContents,
    TableNode, describe, write,
};
use rtemis_r8::rules::{DocumentSet, TypeLookup};
use serde_json::{Map, Value, json};

use super::{Needed, type_name};

use super::host;

/// The options of a hash that reads sensitive content as any other.
fn whole() -> HashOptions<'static> {
    HashOptions {
        sensitive: SensitiveMode::Include,
        ..HashOptions::default()
    }
}

/// A double as the corpus writes it: a number, `"NaN"`, `"Infinity"`,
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

fn integer(x: i32) -> Value {
    if x == i32::MIN { Value::Null } else { json!(x) }
}

/// The label of the code `c`, from 1, among `entries`; `null` for a missing
/// cell.
fn label(entries: &[String], c: i32) -> Value {
    usize::try_from(c)
        .ok()
        .and_then(|c| c.checked_sub(1))
        .and_then(|k| entries.get(k))
        .map_or(Value::Null, |s| json!(s))
}

/// The cells of a vector as the corpus states them: the vector, or its one
/// cell for a value of a scalar type.
fn one(cells: Vec<Value>, scalar: bool) -> Value {
    if scalar {
        cells.into_iter().next().unwrap_or(Value::Null)
    } else {
        Value::Array(cells)
    }
}

/// The storage of a date or a date-time of `integers`.
fn storage(integers: bool) -> &'static str {
    if integers { "integers" } else { "doubles" }
}

/// The value of a file in the host form of the corpus (`host.rs`), built by
/// the read walk; `lookup` holds the declarations by which a host names an
/// enum's variant member and a `dyn()` value's type.
struct Tagged<'l> {
    lookup: &'l DocumentSet,
}

impl Tagged<'_> {
    /// The cells of a date, a date-time, or an integer of `cells`, as numbers.
    fn numbers(cells: Cells<'_>, integers: bool) -> Result<(Vec<Value>, Option<String>), R8dError> {
        let n = cells.len();
        if integers {
            let mut v = vec![0; n];
            let zone = cells.i32s(&mut v)?;
            Ok((v.into_iter().map(integer).collect(), zone))
        } else {
            let mut v = vec![0.0; n];
            let zone = cells.f64s(&mut v)?;
            Ok((v.into_iter().map(double).collect(), zone))
        }
    }
}

/// `x`, or `null` where it is the missing value of `Tagged::missing()`.
fn missing_as_null(x: Value) -> Value {
    match x.get("$missing") {
        Some(_) => Value::Null,
        None => x,
    }
}

impl Build for Tagged<'_> {
    type Value = Value;

    fn absent(&mut self) -> Result<Value, R8dError> {
        Ok(Value::Null)
    }

    /// `{"$missing": true}`, which the value that holds it writes as `null` ([`missing_as_null`]).
    fn missing(&mut self, _: &FieldType) -> Result<Value, R8dError> {
        Ok(json!({"$missing": true}))
    }

    fn vector(&mut self, cells: Cells<'_>) -> Result<Value, R8dError> {
        let n = cells.len();
        let scalar = cells.scalar();
        let form = cells.form();
        let ty = cells.ty().clone();
        Ok(match form.kind {
            ColumnKind::Logical => {
                let mut v = vec![Value::Null; n];
                cells.logicals(&mut v, |x| x.map_or(Value::Null, Value::Bool))?;
                one(v, scalar)
            }
            ColumnKind::Integer => {
                let (v, _) = Self::numbers(cells, true)?;
                json!({"$integer": one(v, scalar)})
            }
            ColumnKind::Double => {
                let (v, _) = Self::numbers(cells, false)?;
                one(v, scalar)
            }
            ColumnKind::Character => {
                let mut codes = vec![0; n];
                let entries = cells.dictionary(&mut codes)?;
                one(codes.iter().map(|&c| label(&entries, c)).collect(), scalar)
            }
            ColumnKind::Date => {
                let (v, _) = Self::numbers(cells, form.integers)?;
                json!({"$date": {"days": one(v, scalar), "storage": storage(form.integers)}})
            }
            ColumnKind::DateTime => {
                let (v, zone) = Self::numbers(cells, form.integers)?;
                let zone = match (zone, &ty) {
                    (Some(z), _) if !z.is_empty() => json!(z),
                    (None, FieldType::Posixct { zone: Some(z), .. }) => json!(z),
                    _ => Value::Null,
                };
                json!({"$datetime": {
                    "seconds": one(v, scalar),
                    "zone": zone,
                    "storage": storage(form.integers),
                }})
            }
            ColumnKind::CivilDatetime => {
                let mut v = vec![Value::Null; n];
                cells.i64s(&mut v, |x| x.map_or(Value::Null, |m| json!(m)))?;
                json!({"$civil": {"micros": one(v, scalar)}})
            }
            ColumnKind::Factor { ordered } => {
                let mut codes = vec![0; n];
                let levels = if cells.buffer() == Buffer::Levels {
                    cells.dictionary(&mut codes)?
                } else {
                    cells.i32s(&mut codes)?;
                    match ty.present() {
                        FieldType::Factor { levels, .. } => {
                            levels.iter().map(|l| l.to_string()).collect()
                        }
                        _ => Vec::new(),
                    }
                };
                json!({"$factor": {
                    "levels": levels,
                    "codes": codes.into_iter().map(integer).collect::<Vec<_>>(),
                    "ordered": ordered,
                }})
            }
        })
    }

    fn raw(&mut self, cells: Cells<'_>) -> Result<Value, R8dError> {
        let mut v = vec![0; cells.len()];
        cells.bytes(&mut v)?;
        Ok(json!(base64_encode(&v)))
    }

    fn names(&mut self, cells: Cells<'_>) -> Result<Value, R8dError> {
        Ok(json!(cells.names()?))
    }

    fn list(&mut self, n: usize) -> Result<Value, R8dError> {
        Ok(Value::Array(vec![Value::Null; n]))
    }

    fn put(&mut self, list: &mut Value, i: usize, x: Value) -> Result<(), R8dError> {
        list[i] = missing_as_null(x);
        Ok(())
    }

    fn map(&mut self, ft: &FieldType, keys: Value, values: Value) -> Result<Value, R8dError> {
        let keys = keys.as_array().cloned().unwrap_or_default();
        let (values, storage) = match values {
            // The values of a map of a scalar type, a vector.
            Value::Object(m) => {
                let (tag, body) = m.into_iter().next().expect("a tagged vector");
                let each = |v: &Value, f: &dyn Fn(Value) -> Value| -> Vec<Value> {
                    v.as_array()
                        .cloned()
                        .unwrap_or_default()
                        .into_iter()
                        .map(f)
                        .collect()
                };
                match tag.as_str() {
                    "$integer" => (each(&body, &|x| json!({"$integer": x})), "integers"),
                    "$date" => {
                        let s = body["storage"].clone();
                        let v = each(
                            &body["days"],
                            &|x| json!({"$date": {"days": x, "storage": s}}),
                        );
                        (v, storage(body["storage"] == "integers"))
                    }
                    "$datetime" => {
                        let (s, z) = (body["storage"].clone(), body["zone"].clone());
                        let v = each(
                            &body["seconds"],
                            &|x| json!({"$datetime": {"seconds": x, "zone": z, "storage": s}}),
                        );
                        (v, storage(body["storage"] == "integers"))
                    }
                    "$civil" => (
                        each(&body["micros"], &|x| json!({"$civil": {"micros": x}})),
                        "doubles",
                    ),
                    _ => (Vec::new(), "list"),
                }
            }
            Value::Array(v) => {
                let storage = match ft {
                    FieldType::BtreeMap { value, .. }
                        if matches!(**value, FieldType::Double(_)) =>
                    {
                        "doubles"
                    }
                    FieldType::BtreeMap { value, .. }
                        if matches!(**value, FieldType::Logical | FieldType::Character(_)) =>
                    {
                        "atomic"
                    }
                    _ => "list",
                };
                (v, storage)
            }
            _ => (Vec::new(), "list"),
        };
        let entries: Vec<Value> = keys
            .into_iter()
            .zip(values)
            .map(|(k, v)| json!([k, v]))
            .collect();
        Ok(json!({"$map": {"entries": entries, "storage": storage}}))
    }

    fn dense(
        &mut self,
        data: Value,
        shape: &[u64],
        dimnames: Option<Value>,
    ) -> Result<Value, R8dError> {
        let mut m = Map::new();
        m.insert("shape".into(), json!(shape));
        m.insert("data".into(), data);
        if let Some(d) = dimnames {
            m.insert("dimnames".into(), d);
        }
        Ok(Value::Object(m))
    }

    fn sparse(
        &mut self,
        shape: [u64; 2],
        indices: Value,
        indptr: Value,
        data: Value,
        dimnames: Option<Value>,
    ) -> Result<Value, R8dError> {
        let mut m = json!({
            "shape": shape,
            "indptr": indptr,
            "indices": indices,
            "data": data,
        });
        if let Some(d) = dimnames {
            m["dimnames"] = d;
        }
        Ok(m)
    }

    fn table(&mut self, table: TableNode<'_>, columns: Value) -> Result<Value, R8dError> {
        let mut m = Map::new();
        m.insert("$length".into(), json!(table.rows));
        let mut types = Map::new();
        let mut facts = Map::new();
        let cells = columns.as_array().cloned().unwrap_or_default();
        for (i, (c, x)) in table.columns.iter().zip(cells).enumerate() {
            m.insert(c.name.clone(), x);
            if c.declared {
                continue;
            }
            types.insert(c.name.clone(), serde_json::to_value(&c.ty).expect("a type"));
            if let Some(f) = table.metadata.facts(i) {
                let mut o = Map::new();
                for (k, v) in [
                    ("unit", &f.unit),
                    ("description", &f.description),
                    ("of", &f.of),
                    ("source_name", &f.source_name),
                ] {
                    if let Some(v) = v {
                        o.insert(k.into(), json!(v));
                    }
                }
                if !o.is_empty() {
                    facts.insert(c.name.clone(), Value::Object(o));
                }
            }
        }
        if !types.is_empty() {
            m.insert("$columns".into(), Value::Object(types));
        }
        if !facts.is_empty() {
            m.insert("$facts".into(), Value::Object(facts));
        }
        let rules = table.metadata.rules();
        if !rules.is_empty() {
            m.insert("$rules".into(), serde_json::to_value(rules).expect("rules"));
        }
        Ok(Value::Object(m))
    }

    fn record(
        &mut self,
        name: &QualifiedName,
        variant: Option<&str>,
        fields: Value,
    ) -> Result<Value, R8dError> {
        let values = fields.as_array().cloned().unwrap_or_default();
        let mut m = Map::new();
        let declared = match (self.lookup.find(name), variant) {
            (Some(TypeDef::Struct(s)), None) => s.fields.as_slice(),
            (Some(TypeDef::Enum(e)), Some(v)) => {
                let unit_only = e
                    .variants
                    .iter()
                    .all(|x| matches!(x.kind, VariantKind::Unit));
                if unit_only {
                    return Ok(json!(v));
                }
                m.insert(e.tag.to_string(), json!(v));
                let def = e.variants.iter().find(|x| x.name.as_str() == v);
                match def.map(|x| &x.kind) {
                    Some(VariantKind::Struct { fields, .. }) => fields.as_slice(),
                    Some(VariantKind::Newtype { of }) => match self.lookup.find(of) {
                        Some(TypeDef::Struct(s)) => s.fields.as_slice(),
                        _ => &[],
                    },
                    _ => &[],
                }
            }
            _ => &[],
        };
        // Every field is a member, as an omitted one would take the field's default, save an
        // absent one where `null` is the missing value.
        for (f, x) in declared.iter().zip(values) {
            if !(x.is_null() && f.ty.holds_both()) {
                m.insert(f.name.to_string(), missing_as_null(x));
            }
        }
        Ok(Value::Object(m))
    }

    /// The value's tagged form, an integer as `{"$integer": n}`.
    fn semi_structured(&mut self, value: rtemis_r8::ir::Literal) -> Result<Value, R8dError> {
        Ok(literal_json(&value))
    }

    fn concrete(
        &mut self,
        ft: &FieldType,
        name: &QualifiedName,
        value: Value,
    ) -> Result<Value, R8dError> {
        let member = match ft {
            FieldType::Dyn { r#trait, .. } => self.lookup.type_member(r#trait).to_string(),
            _ => "$type".to_string(),
        };
        let mut m = match value {
            Value::Object(m) => m,
            // A unit-only enum's value names its type beside its variant.
            Value::String(v) => {
                let tag = match self.lookup.find(name) {
                    Some(TypeDef::Enum(e)) => e.tag.to_string(),
                    _ => "$variant".to_string(),
                };
                Map::from_iter([(tag, json!(v))])
            }
            other => return Ok(other),
        };
        m.insert(member, json!(name.to_string()));
        Ok(Value::Object(m))
    }
}

/// A file read into the host form of the corpus.
struct ReadBack {
    /// The type of the value.
    ty: QualifiedName,
    /// The value.
    value: Value,
    reader: Reader<Cursor<Vec<u8>>>,
}

/// The JSON form of a literal of the seven kinds of `type_semi_structured()`: an
/// integer as `{"$integer": n}`, a double as a number.
fn literal_json(l: &rtemis_r8::ir::Literal) -> Value {
    use rtemis_r8::ir::Literal;
    match l {
        Literal::Null => Value::Null,
        Literal::Logical(b) => Value::Bool(*b),
        Literal::Integer(x) => json!({ "$integer": x }),
        Literal::Double(d) => json!(d.get()),
        Literal::Character(s) => Value::from(&**s),
        Literal::List(xs) => Value::Array(xs.iter().map(literal_json).collect()),
        Literal::Map(m) => Value::Object(
            m.iter()
                .map(|(k, x)| (k.to_string(), literal_json(x)))
                .collect(),
        ),
        other => panic!("{other:?} is no value of type_semi_structured()"),
    }
}

/// Reads the file `bytes` by `docs`, or by the declarations that the file
/// holds.
fn read_value(bytes: &[u8], docs: Option<&DocumentSet>) -> Result<ReadBack, R8dError> {
    let mut reader = Reader::open(Cursor::new(bytes.to_vec()))?;
    let ty = reader.contents().type_name.clone();
    let value = value_of(&mut reader, docs)?;
    Ok(ReadBack { ty, value, reader })
}

/// The value of the file that `reader` opened, by `docs` or by the
/// declarations that the file holds.
fn value_of<S: Read + Seek>(
    reader: &mut Reader<S>,
    docs: Option<&DocumentSet>,
) -> Result<Value, R8dError> {
    let lookup = docs.unwrap_or(&reader.contents().lookup).clone();
    reader.build(&mut Tagged { lookup: &lookup })
}

/// The bytes of the file of `value`, of the type `ty`, in the host form of
/// the corpus, and its `R8V2` hash.
fn write_value(
    value: &Value,
    ty: &QualifiedName,
    docs: &dyn TypeLookup,
) -> Result<(Vec<u8>, String), String> {
    let host = host::Host::read(value).map_err(|e| format!("the value read does not read: {e}"))?;
    let bytes =
        write(Vec::new(), host.root(), ty, docs).map_err(|e| format!("{}: {e}", e.code()))?;
    let hash = content_hash(host.root(), ty, docs, &whole()).unwrap();
    Ok((bytes, hash))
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

/// The columns of a file of a table as an expectation states them: each
/// column's name, kind, form, metadata, and cells as its buffer holds them.
fn columns(reader: &mut Reader<Cursor<Vec<u8>>>) -> Result<Value, R8dError> {
    let table = reader.contents().table.clone().expect("a table");
    let mut out = Vec::with_capacity(table.columns.len());
    for i in 0..table.columns.len() {
        out.push(column(&table, i, reader.column(i))?);
    }
    Ok(json!({"rows": table.rows, "columns": out}))
}

/// Column `i` of `table` as an expectation states it, its cells read
/// through `cells`.
fn column(table: &TableContents, i: usize, cells: Cells<'_>) -> Result<Value, R8dError> {
    let rows = table.rows as usize;
    let c = &table.columns[i];
    {
        let mut e = json!({"name": c.name, "kind": kind_name(c.form.kind)});
        if let ColumnKind::Factor { ordered: true } = c.form.kind {
            e["ordered"] = json!(true);
        }
        if matches!(c.form.kind, ColumnKind::Date | ColumnKind::DateTime) {
            e["storage"] = json!(storage(c.form.integers));
        }
        if c.form.zone_unstated {
            e["zone_unstated"] = json!(true);
        }
        if !c.declared && table.metadata.stored_type(i).is_some() {
            e["stored"] = json!(true);
        }
        if let Some(u) = table.metadata.facts(i).and_then(|f| f.unit.as_deref()) {
            e["unit"] = json!(u);
        }
        e["cells"] = match c.buffer {
            Buffer::Logical => {
                let mut v = vec![Value::Null; rows];
                cells.logicals(&mut v, |x| x.map_or(Value::Null, Value::Bool))?;
                Value::Array(v)
            }
            Buffer::Int32 => {
                let mut v = vec![0; rows];
                let zone = cells.i32s(&mut v)?;
                if let Some(z) = zone {
                    e["zone"] = json!(z);
                }
                match c.ty.present() {
                    FieldType::Factor { levels, .. } => {
                        let entries: Vec<String> = levels.iter().map(|l| l.to_string()).collect();
                        Value::Array(v.iter().map(|&x| label(&entries, x)).collect())
                    }
                    _ => Value::Array(v.into_iter().map(integer).collect()),
                }
            }
            Buffer::Float64 => {
                let mut v = vec![0.0; rows];
                if let Some(z) = cells.f64s(&mut v)? {
                    e["zone"] = json!(z);
                }
                Value::Array(v.into_iter().map(double).collect())
            }
            Buffer::Int64 => {
                let mut v = vec![None; rows];
                cells.i64s(&mut v, |x| x)?;
                json!(v)
            }
            Buffer::Texts | Buffer::Levels => {
                let mut codes = vec![0; rows];
                let entries = cells.dictionary(&mut codes)?;
                if c.buffer == Buffer::Levels {
                    e["levels"] = json!(entries);
                }
                Value::Array(codes.iter().map(|&x| label(&entries, x)).collect())
            }
            Buffer::Bytes | Buffer::Names => unreachable!("a buffer of no column"),
        };
        Ok(e)
    }
}

/// A table read by a descriptor: its type, its `R8V2` hash, and its rows and
/// columns as an expectation states them.
struct Described {
    ty: QualifiedName,
    hash: String,
    table: Value,
}

/// The refusal of a read by a descriptor: its code, its text, and for cells
/// that differ, the columns that the refusal names.
type Refused = (String, String, Option<Vec<String>>);

fn refused(e: R8dError) -> Refused {
    let columns = match &e {
        R8dError::Differs(_, Differ::Cells(c)) => Some(c.clone()),
        _ => None,
    };
    (e.code().to_string(), e.to_string(), columns)
}

/// The cells of the table of `cells`, a host's vectors by name, read by the
/// descriptor `bytes`: the shape checked, each column's buffer made from its
/// vector and built into the host form of the corpus, as a `.r8d` read builds
/// a column, and the digests of the value built checked against the
/// descriptor's.
fn read_by(bytes: &[u8], cells: &Value) -> Result<Described, Refused> {
    let d = Descriptor::decode(bytes).map_err(refused)?;
    let ty = d.contents().type_name.clone();
    let lookup = &d.contents().lookup;
    let Some(TypeDef::Table(def)) = lookup.find(&ty) else {
        unreachable!("a descriptor describes a table type");
    };
    let host = host::Host::read(cells).map_err(|e| {
        (
            "input".to_string(),
            format!("the cells do not read: {e}"),
            None,
        )
    })?;
    let t = host
        .root()
        .table(&def.columns, true)
        .map_err(|e| (e.code.to_string(), e.into_message(), None))?;
    let names: Vec<&str> = t.columns.iter().map(|(n, _)| n.as_ref()).collect();
    d.check_shape(&names, t.rows).map_err(refused)?;
    let table = d.table();
    // A read of the cells takes each column with the levels and the zone that
    // the descriptor's note holds, and states the mark of its declaration.
    let declared = d.declared_columns();
    assert_eq!(declared.len(), table.columns.len());
    for ((c, stored), note) in declared.iter().zip(&table.columns).zip(d.notes()) {
        assert_eq!((c.name, c.ty), (stored.name.as_str(), &stored.ty));
        assert!(!c.open && c.optional && !c.required);
        if let Some(levels) = &note.levels {
            assert_eq!(&c.levels, levels);
        }
        if let Some(zone) = &note.zone {
            assert_eq!(c.zone.unwrap_or_default(), zone);
        }
        let of = def.columns.iter().find(|x| x.name.as_str() == c.name);
        assert_eq!(c.sensitive, of.is_some_and(|x| x.sensitive));
    }
    let mut b = Tagged { lookup };
    let mut list = b.list(t.columns.len()).map_err(refused)?;
    let mut columns = Vec::with_capacity(t.columns.len());
    for (k, (_, x)) in t.columns.iter().enumerate() {
        let mut buffer = d.buffer(k, *x, d.table().rows as usize).map_err(refused)?;
        columns.push(column(table, k, buffer.cells(&d)).map_err(refused)?);
        let v = b.vector(buffer.cells(&d)).map_err(refused)?;
        b.put(&mut list, k, v).map_err(refused)?;
    }
    let node = TableNode {
        name: Some(&ty),
        rows: table.rows,
        columns: &table.columns,
        metadata: &table.metadata,
    };
    let value = b.table(node, list).map_err(refused)?;
    let built = host::Host::read(&value).expect("a value built reads");
    d.check_cells(built.root(), &d.contents().type_name, lookup, 1)
        .map_err(refused)?;
    let hash = content_hash(built.root(), &ty, lookup, &whole()).unwrap();
    Ok(Described {
        ty,
        hash,
        table: json!({"rows": table.rows, "columns": columns}),
    })
}

fn printing() -> bool {
    std::env::var_os("R8_PRINT_R8D").is_some()
}

/// Runs one `r8d_write` case: the value of `input`, in a host's form, written
/// as a file whose bytes are `expect.bytes` and whose `R8V2` hash is
/// `expect.hash`, which reads back to a value of that hash and writes again
/// to the same bytes; or `expect.refused`, the code of the refusal.
pub fn run_write(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    let Some(docs) = ir else {
        return Some("an `r8d_write` case needs the suite's `ir`".into());
    };
    let ty = need!(type_name(&case["type"]), "`type`");
    let host = match host::Host::read(&case["input"]) {
        Ok(h) => h,
        Err(e) => return Some(format!("the input does not read: {e}")),
    };
    let expect = &case["expect"];
    let bytes = match write(Vec::new(), host.root(), &ty, docs) {
        Ok(b) => b,
        Err(e) => {
            if printing() {
                eprintln!("{}: refused as {}: {e}", case["id"], e.code());
            }
            let want = expect.get("refused").and_then(Value::as_str);
            return (want != Some(e.code())).then(|| format!("refused as {}: {e}", e.code()));
        }
    };
    let got = base64_encode(&bytes);
    if let Some(want) = expect.get("refused") {
        return Some(format!("wrote {got}, expected the refusal {want}"));
    }
    let hash = content_hash(host.root(), &ty, docs, &whole()).unwrap();
    if printing() {
        eprintln!("{} {}: {got} {hash}", case["type"], case["id"]);
    }
    if expect["bytes"].as_str() != Some(got.as_str()) {
        return Some(format!("wrote {got}, expected {}", expect["bytes"]));
    }
    if expect["hash"].as_str() != Some(hash.as_str()) {
        return Some(format!("hashes as {hash}, expected {}", expect["hash"]));
    }
    let ReadBack {
        ty: read_ty, value, ..
    } = match read_value(&bytes, Some(docs)) {
        Ok(x) => x,
        Err(e) => return Some(format!("the file written does not read: {}: {e}", e.code())),
    };
    if read_ty != ty {
        return Some(format!("the file written reads as `{read_ty}`"));
    }
    match write_value(&value, &ty, docs) {
        Err(e) => Some(format!("the value read, {value}, does not write: {e}")),
        Ok((_, h)) if h != hash => Some(format!("the value read, {value}, hashes as {h}")),
        Ok((again, _)) if again != bytes => Some(format!(
            "the value read, {value}, writes {}",
            base64_encode(&again)
        )),
        Ok(_) => None,
    }
}

/// Runs one `r8d_read` case: the file of `input.bytes`, read by the
/// declarations that it holds, its type, its `R8V2` hash, and for a table
/// its rows and columns compared with `expect`, and written again to the same
/// bytes; or `expect.refused`, the code of the refusal.
pub fn run_read(case: &Value) -> Option<String> {
    let bytes = base64_decode(need!(case["input"]["bytes"].as_str(), "`input.bytes`"));
    let expect = &case["expect"];
    let read = read_value(&bytes, None).and_then(|mut r| {
        let table = match r.reader.contents().table {
            Some(_) => Some(columns(&mut r.reader)?),
            None => None,
        };
        Ok((r.ty, r.value, r.reader.contents().clone(), table))
    });
    let (ty, value, contents, table) = match read {
        Ok(x) => x,
        Err(e) => {
            if printing() {
                eprintln!("{}: refused as {}: {e}", case["id"], e.code());
            }
            let want = expect.get("refused").and_then(Value::as_str);
            return (want != Some(e.code()))
                .then(|| format!("refused as {}: {e}, expected {expect}", e.code()));
        }
    };
    let (again, hash) = match write_value(&value, &ty, &FileLookup(&contents)) {
        Ok(x) => x,
        Err(e) => return Some(format!("the value read, {value}, does not write: {e}")),
    };
    let mut got = json!({"type": ty.to_string(), "hash": hash});
    if let Some(Value::Object(t)) = table {
        got.as_object_mut().expect("an object").extend(t);
    }
    if printing() {
        eprintln!("{}: {got}", case["id"]);
    }
    if got != *expect {
        return Some(format!("read {got}, expected {expect}"));
    }
    (again != bytes).then(|| format!("the file writes again as {}", base64_encode(&again)))
}

/// Runs one `descriptor_write` case: the descriptor of the table value of
/// `input`, in a host's form, whose bytes are `expect.bytes`; the value's own
/// cells, read by it, give the value's `R8V2` hash and the columns of its
/// `.r8d` file. Or `expect.refused`, the code of the refusal.
pub fn run_descriptor_write(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    let Some(docs) = ir else {
        return Some("a `descriptor_write` case needs the suite's `ir`".into());
    };
    let ty = need!(type_name(&case["type"]), "`type`");
    let host = match host::Host::read(&case["input"]) {
        Ok(h) => h,
        Err(e) => return Some(format!("the input does not read: {e}")),
    };
    let expect = &case["expect"];
    let bytes = match describe(host.root(), &ty, docs, 1) {
        Ok(d) => d.bytes,
        Err(e) => {
            if printing() {
                eprintln!("{}: refused as {}: {e}", case["id"], e.code());
            }
            let want = expect.get("refused").and_then(Value::as_str);
            return (want != Some(e.code())).then(|| format!("refused as {}: {e}", e.code()));
        }
    };
    let got = base64_encode(&bytes);
    if printing() {
        eprintln!("{}: descriptor {got}", case["id"]);
    }
    if let Some(want) = expect.get("refused") {
        return Some(format!("wrote {got}, expected the refusal {want}"));
    }
    if expect["bytes"].as_str() != Some(got.as_str()) {
        return Some(format!("wrote {got}, expected {}", expect["bytes"]));
    }
    // The value's `.r8d` file, and the value's own cells read by the
    // descriptor.
    let file = match write(Vec::new(), host.root(), &ty, docs) {
        Ok(b) => b,
        Err(e) => return Some(format!("the value's file: {}: {e}", e.code())),
    };
    let mut reader = match Reader::open(Cursor::new(file)) {
        Ok(r) => r,
        Err(e) => return Some(format!("the value's file does not open: {e}")),
    };
    let file = match columns(&mut reader) {
        Ok(c) => c,
        Err(e) => return Some(format!("the file's columns do not read: {e}")),
    };
    let hash = content_hash(host.root(), &ty, docs, &whole()).unwrap();
    match read_by(&bytes, &case["input"]) {
        Err((code, why, _)) => Some(format!("the value's own cells: {code}: {why}")),
        Ok(d) if d.ty != ty => Some(format!("the descriptor reads a value of `{}`", d.ty)),
        Ok(d) if d.hash != hash => Some(format!("the value read hashes as {}", d.hash)),
        Ok(d) if d.table != file => Some(format!(
            "the descriptor reads {}, and the file {file}",
            d.table
        )),
        Ok(_) => None,
    }
}

/// Runs one `descriptor_read` case: the cells of `input.cells` read by the
/// descriptor of `input.bytes`, the value's type, its `R8V2` hash, and its
/// rows and columns compared with `expect`; or `expect.refused`, the code of
/// the refusal, and for cells that differ, `expect.columns`, the columns that
/// it names.
pub fn run_descriptor_read(case: &Value) -> Option<String> {
    let bytes = base64_decode(need!(case["input"]["bytes"].as_str(), "`input.bytes`"));
    let expect = &case["expect"];
    let got = match read_by(&bytes, &case["input"]["cells"]) {
        Ok(d) => {
            let mut got = json!({"type": d.ty.to_string(), "hash": d.hash});
            if let Value::Object(t) = d.table {
                got.as_object_mut().expect("an object").extend(t);
            }
            got
        }
        Err((code, why, columns)) => {
            if printing() {
                eprintln!("{}: refused as {code}: {why}", case["id"]);
            }
            let mut got = json!({"refused": code});
            if let Some(c) = columns {
                got["columns"] = json!(c);
            }
            got
        }
    };
    if printing() && got.get("refused").is_none() {
        eprintln!("{}: {got}", case["id"]);
    }
    (got != *expect).then(|| format!("read {got}, expected {expect}"))
}

/// The declarations of the tests below, `held::Held`: a fixed factor of the
/// levels `low` and `high`, a semi-structured value, and a map of open date-times.
fn held() -> (DocumentSet, QualifiedName) {
    let ir = json!({"$ir": 1, "namespace": "held", "types": [{
        "kind": "struct", "name": "Held", "description": "", "version": 1, "fields": [
            {"name": "grade", "type": {"kind": "factor", "levels": ["low", "high"]}, "description": ""},
            {"name": "extra", "type": {"kind": "semi_structured"}, "description": ""},
            {"name": "stamps", "type": {"kind": "btree_map", "value": {"kind": "posixct_open"}}, "description": ""}
        ]
    }]});
    (
        DocumentSet::from(vec![
            rtemis_r8::ir::IrDocument::from_json(&ir.to_string(), &rtemis_r8::rules::NoLookup)
                .unwrap(),
        ]),
        QualifiedName::parse("held::Held").unwrap(),
    )
}

/// A file on disk, whose short vectors are read ahead, gives the value or the
/// refusal that its bytes in memory give, with its code and its place: whole,
/// cut at a byte, and with a byte changed, for a file longer than what is read
/// ahead and for one that ends within it.
#[test]
fn a_file_on_disk_reads_as_its_bytes_in_memory() {
    fn outcome<S: Read + Seek>(r: Result<Reader<S>, R8dError>) -> Result<Value, String> {
        r.and_then(|mut r| value_of(&mut r, None))
            .map_err(|e| format!("{}: {e}", e.code()))
    }
    let ir = json!({"$ir": 1, "namespace": "disk", "types": [
        {"kind": "struct", "name": "Run", "description": "", "version": 1, "fields": [
            {"name": "dose", "type": {"kind": "vec", "element": {"kind": "double"}}, "description": ""},
            {"name": "note", "type": {"kind": "vec", "element": {"kind": "character"}}, "description": ""}
        ]},
        {"kind": "struct", "name": "Runs", "description": "", "version": 1, "fields": [
            {"name": "runs", "type": {"kind": "vec", "element": {"kind": "named", "name": "disk::Run"}}, "description": ""}
        ]}
    ]});
    let docs = DocumentSet::from(vec![
        rtemis_r8::ir::IrDocument::from_json(&ir.to_string(), &rtemis_r8::rules::NoLookup).unwrap(),
    ]);
    let q = QualifiedName::parse("disk::Runs").unwrap();
    let path = std::env::temp_dir().join(format!("r8_disk_{}.r8d", std::process::id()));
    let mut refusals = std::collections::BTreeSet::new();
    for n in [3, 1500] {
        let runs: Vec<Value> = (0..n)
            .map(|i| json!({"dose": [i, 0.5], "note": [format!("n{i}"), "b"]}))
            .collect();
        let value = json!({ "runs": runs });
        let whole = write(Vec::new(), rtemis_r8::access::Json::new(&value), &q, &docs).unwrap();
        let mut files = vec![whole.clone()];
        for at in (0..whole.len()).step_by(whole.len().div_ceil(60)) {
            files.push(whole[..at].to_vec());
            files.push([&whole[..at], &whole[(at + 9).min(whole.len())..]].concat());
            let mut changed = whole.clone();
            changed[at] ^= 0x40;
            files.push(changed);
        }
        for (k, bytes) in files.iter().enumerate() {
            std::fs::write(&path, bytes).unwrap();
            let on_disk = outcome(rtemis_r8::r8d::open_file(&path));
            assert_eq!(
                on_disk,
                outcome(Reader::open(Cursor::new(bytes))),
                "file {k} of {n}"
            );
            assert_eq!(on_disk.is_ok(), k == 0, "file {k} of {n}");
            refusals.extend(on_disk.err());
        }
    }
    std::fs::remove_file(&path).unwrap();
    // The refusals name the vector that a changed byte damages.
    assert!(
        refusals.iter().any(|e| e.contains("/runs/")),
        "{refusals:?}"
    );
}

/// A form that gives a factor's labels, as a JSON document does, writes the
/// factor of its type's levels whatever the order of first use of its
/// labels, and a label that the type does not declare is refused with the
/// validator's code, `levels_undeclared`.
#[test]
fn labels_of_a_fixed_factor_write_the_codes_of_its_levels() {
    use rtemis_r8::access::Json;
    let (docs, q) = held();
    let stated = host::Host::read(&json!({
        "grade": {"$factor": {"levels": ["low", "high"], "codes": [2, 1, 2]}},
        "extra": {"a": 1},
        "stamps": {"$map": {"entries": [], "storage": "map"}}
    }))
    .unwrap();
    let by_levels = write(Vec::new(), stated.root(), &q, &docs).unwrap();
    let labels = json!({"grade": ["high", "low", "high"], "extra": {"a": 1}, "stamps": {"zone": null, "instants": {}}});
    assert_eq!(
        write(Vec::new(), Json::new(&labels), &q, &docs).unwrap(),
        by_levels
    );
    let high =
        json!({"grade": ["high"], "extra": {"a": 1}, "stamps": {"zone": null, "instants": {}}});
    let one = read_value(
        &write(Vec::new(), Json::new(&high), &q, &docs).unwrap(),
        Some(&docs),
    );
    assert_eq!(
        one.unwrap().value["grade"],
        json!({"$factor": {"levels": ["low", "high"], "codes": [2], "ordered": false}})
    );
    let other = json!({"grade": ["high", "mid"], "extra": {"a": 1}, "stamps": {"zone": null, "instants": {}}});
    let e = write(Vec::new(), Json::new(&other), &q, &docs).unwrap_err();
    assert_eq!(e.code(), "levels_undeclared", "{e}");
    // The label is content of the value, which the refusal leaves out.
    assert!(
        e.to_string()
            .contains("holds a label that is not a level of its type"),
        "{e}"
    );
    assert!(!e.to_string().contains("mid"), "{e}");
}

/// A `type_semi_structured()` value writes in one encoding, the names of a map in
/// code-point order, so that two forms of one value write one file, which
/// reads back in that order; `-0.0` keeps its sign, and an integer writes as
/// an integer, and reads back as `{"$integer": n}`.
#[test]
fn a_semi_structured_value_writes_one_file_for_one_value() {
    use rtemis_r8::access::Json;
    let (docs, q) = held();
    let grade = json!({"$factor": {"levels": ["low", "high"], "codes": [1]}});
    let a = host::Host::read(&json!({
        "grade": grade,
        "extra": {"b": 1.0, "a": [-0.0, 2.5]},
        "stamps": {"$map": {"entries": [], "storage": "map"}}
    }))
    .unwrap();
    let b = json!({"grade": ["low"], "extra": {"a": [-0.0, 2.5], "b": 1}, "stamps": {"zone": null, "instants": {}}});
    let bytes = write(Vec::new(), a.root(), &q, &docs).unwrap();
    assert_eq!(write(Vec::new(), Json::new(&b), &q, &docs).unwrap(), bytes);
    let read = read_value(&bytes, Some(&docs)).unwrap();
    let keys: Vec<&String> = read.value["extra"].as_object().unwrap().keys().collect();
    assert_eq!(keys, ["a", "b"]);
    let zero = read.value["extra"]["a"][0].as_f64().unwrap();
    assert!(zero == 0.0 && zero.is_sign_negative());
    assert_eq!(write_value(&read.value, &q, &docs).unwrap().0, bytes);
    let integer = json!({"grade": ["low"], "extra": {"n": {"$integer": 1}}, "stamps": {"zone": null, "instants": {}}});
    let bytes = write(Vec::new(), Json::new(&integer), &q, &docs).unwrap();
    let double =
        json!({"grade": ["low"], "extra": {"n": 1}, "stamps": {"zone": null, "instants": {}}});
    assert_ne!(
        write(Vec::new(), Json::new(&double), &q, &docs).unwrap(),
        bytes
    );
    let read = read_value(&bytes, Some(&docs)).unwrap();
    assert_eq!(read.value["extra"], json!({"n": {"$integer": 1}}));
    assert_eq!(write_value(&read.value, &q, &docs).unwrap().0, bytes);
}

/// The entries of a map of open date-times, held as one vector of one zone,
/// agree in zone in every host form; a writer refuses entries in two zones,
/// an unset zone being one, with the validator's code, `zones_differ`.
#[test]
fn a_map_of_date_times_in_two_zones_is_refused_in_any_form() {
    let (docs, q) = held();
    let at = |seconds: i64, zone: Value| json!({"$datetime": {"seconds": seconds, "zone": zone}});
    let grade = json!({"$factor": {"levels": ["low", "high"], "codes": [1]}});
    let value = |b: Value| {
        host::Host::read(&json!({
            "grade": grade,
            "extra": {},
            "stamps": {"$map": {"entries": [["a", at(0, json!("Asia/Tokyo"))], ["b", b]], "storage": "map"}}
        }))
        .unwrap()
    };
    let one = value(at(1, json!("Asia/Tokyo")));
    assert!(write(Vec::new(), one.root(), &q, &docs).is_ok());
    for b in [at(1, json!("UTC")), at(1, Value::Null)] {
        let two = value(b);
        let e = write(Vec::new(), two.root(), &q, &docs).unwrap_err();
        assert_eq!(e.code(), "zones_differ", "{e}");
        assert!(
            e.to_string()
                .contains("date-times in the zone \"Asia/Tokyo\" and in "),
            "{e}"
        );
    }
}
