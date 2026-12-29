//! The encoder of the differential oracle: an R value to its JSON form, by
//! field type, read from R's objects apart from `rview`, so that a
//! construction or a refusal in place compares with a second reading of the
//! same objects. The documents that R8 writes are the core's
//! (`rtemis_r8::emit`).

use extendr_api::prelude::*;
use rtemis_r8::access::Form;
use rtemis_r8::canonical::{civil_datetime_text, date_text, datetime_text};
use rtemis_r8::ir::{FieldDef, FieldType, TypeDef, VariantKind};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::name_index::NameIndex;
use rtemis_r8::problem::r::r_string;
use rtemis_r8::problem::{Problem, ValueKind, pointer_token};
use rtemis_r8::rules::{Shown, TypeLookup};
use rtemis_r8::validate::ValueError;
use serde_json::{Map, Value};

use crate::rview::not_semi_structured;

/// The attributes of an R object, as R's `attributes()` returns them.
fn attribute_names(x: &Robj) -> Vec<String> {
    let Ok(f) = R!("base::attributes") else {
        return Vec::new();
    };
    let Some(f) = f.as_function() else {
        return Vec::new();
    };
    match f.call(pairlist!(x.clone())) {
        Ok(a) => crate::utf8::names(&a).unwrap_or_default(),
        Err(_) => Vec::new(),
    }
}

fn number(x: f64) -> Value {
    serde_json::Number::from_f64(if x == 0.0 { 0.0 } else { x }).map_or(Value::Null, Value::Number)
}

/// The numbers of a double or integer vector, `None` for a missing one and,
/// in a double vector, for `NaN`.
fn present_numbers(x: &Robj) -> Option<Vec<Option<f64>>> {
    match (x.as_real_slice(), x.as_integer_slice()) {
        (Some(s), _) => Some(
            s.iter()
                .map(|d| if d.is_nan() { None } else { Some(*d) })
                .collect(),
        ),
        (None, Some(s)) => Some(
            s.iter()
                .map(|&i| {
                    if i == i32::MIN {
                        None
                    } else {
                        Some(f64::from(i))
                    }
                })
                .collect(),
        ),
        _ => None,
    }
}

/// The names of the dimensions that R holds in the list `dn`, per dimension an
/// array or null; `None` where no dimension has names.
fn dimnames(dn: Option<Robj>) -> Option<Value> {
    let names: Vec<Value> = dn?
        .as_list()?
        .values()
        .map(|n| match crate::utf8::all(&n) {
            Some(it) => it
                .into_iter()
                .map(|s| Value::from(s.unwrap_or_else(|| "NA".to_string())))
                .collect(),
            None => Value::Null,
        })
        .collect();
    names
        .iter()
        .any(|n| !n.is_null())
        .then_some(Value::Array(names))
}

/// The column type of an extra column of an open table.
fn infer_column(col: &Robj) -> Option<FieldType> {
    crate::rview::infer_column(unsafe { col.get() })
}

/// The reference encoder: an R value to its JSON form by its type, with the
/// problems of its R form.
pub(crate) struct Encoder<'a> {
    pub(crate) lookup: &'a dyn TypeLookup,
    pub(crate) errors: Vec<ValueError>,
    /// The paths of host-only fields that hold a value.
    pub(crate) host_only: Vec<String>,
}

impl Encoder<'_> {
    fn err(&mut self, code: &'static str, path: &str, message: String) -> Value {
        self.refuse(ValueError {
            code,
            path: path.to_string(),
            message,
            ..Default::default()
        })
    }

    /// Records the problem `e`; the value read is `null`.
    fn refuse(&mut self, e: ValueError) -> Value {
        self.errors.push(e);
        Value::Null
    }

    /// The problem `f` of the host form at `path`, as the validator's read
    /// of the same form reports it (`rview`): a problem stated by its parts
    /// keeps them, what the value fails and the value found, which the
    /// condition's `expected` and `received` give; a problem stated as text
    /// is its message.
    fn form(&mut self, f: Form, path: &str) -> Value {
        let message = f.message().into_owned();
        let (problem, found) = *f.parts;
        self.refuse(ValueError {
            code: f.code,
            path: path.to_string(),
            message,
            problem: (!matches!(problem, Problem::Text(_))).then_some(problem),
            found,
            ..Default::default()
        })
    }

    /// `type_mismatch`: the object at `path` is not of the kind `want` that
    /// the field holds (`rview::mismatch()`).
    fn mismatch(&mut self, path: &str, want: ValueKind) -> Value {
        self.form(crate::rview::mismatch(want), path)
    }

    /// Rejects attributes other than `allowed` on a base-type input.
    fn plain(&mut self, x: &Robj, allowed: &[&str], path: &str) -> bool {
        let extra: Vec<String> = attribute_names(x)
            .into_iter()
            .filter(|a| !allowed.contains(&a.as_str()))
            .collect();
        if extra.is_empty() {
            return true;
        }
        self.err(
            "unknown_attributes",
            path,
            format!(
                "the value carries the attributes {extra:?}, which this field's type does not hold"
            ),
        );
        false
    }

    /// The elements of an atomic vector of a scalar type, each as JSON, with
    /// `NA` as `null`; a problem of the vector is at `path`, and one of its
    /// `k`th element at `item(k)`, the element's place in the document.
    fn atomic(
        &mut self,
        x: &Robj,
        element: &FieldType,
        path: &str,
        item: &dyn Fn(usize) -> String,
    ) -> Option<Vec<Value>> {
        // R's logical `NA` is the missing value of every atomic type: a
        // logical vector of `NA` alone is missing elements, which a type of no
        // option refuses item by item.
        if crate::rview::logical_na_alone(unsafe { x.get() }) {
            return Some(vec![Value::Null; x.len()]);
        }
        let inner = element.present();
        match inner {
            // Positions from 1, written from 0.
            FieldType::Position => {
                let integer = FieldType::Integer(Default::default());
                let base = crate::rview::R_POSITION_BASE;
                self.atomic(x, &integer, path, item).map(|v| {
                    v.into_iter()
                        .map(|j| j.as_i64().map_or(j, |p| Value::from(p - base)))
                        .collect()
                })
            }
            FieldType::Logical => match x.as_logical_slice() {
                Some(s) => Some(
                    s.iter()
                        .map(|b| {
                            if b.is_na() {
                                Value::Null
                            } else {
                                Value::Bool(b.is_true())
                            }
                        })
                        .collect(),
                ),
                None => {
                    self.mismatch(path, ValueKind::Logical);
                    None
                }
            },
            FieldType::Integer(_) => match (x.as_integer_slice(), x.as_real_slice()) {
                (Some(s), _) => Some(
                    s.iter()
                        .map(|&i| {
                            if i == i32::MIN {
                                Value::Null
                            } else {
                                Value::from(i)
                            }
                        })
                        .collect(),
                ),
                (None, Some(s)) => {
                    let mut out = Vec::with_capacity(s.len());
                    // The codes of the validator: `not_integer` for a number
                    // that is not whole, `out_of_range` beyond the range.
                    for (k, &d) in s.iter().enumerate() {
                        if crate::rview::is_na_real(d) {
                            out.push(Value::Null);
                        } else if d.is_finite() && d.fract() == 0.0 && d.abs() <= 2_147_483_647.0 {
                            out.push(Value::from(d as i64));
                        } else {
                            let code = if d.is_finite() && d.fract() == 0.0 {
                                "out_of_range"
                            } else {
                                "not_integer"
                            };
                            self.err(
                                code,
                                &item(k),
                                format!("{d} is not a whole number in the integer range"),
                            );
                            out.push(Value::Null);
                        }
                    }
                    Some(out)
                }
                _ => {
                    self.mismatch(path, ValueKind::Integer);
                    None
                }
            },
            FieldType::Double(_) => {
                let s: Vec<f64> = match (x.as_real_slice(), x.as_integer_slice()) {
                    (Some(s), _) => s.to_vec(),
                    (None, Some(s)) => s
                        .iter()
                        .map(|&i| {
                            if i == i32::MIN {
                                f64::NAN
                            } else {
                                f64::from(i)
                            }
                        })
                        .collect(),
                    _ => {
                        self.mismatch(path, ValueKind::Double);
                        return None;
                    }
                };
                let na: Vec<bool> = match x.as_real_slice() {
                    Some(r) => r.iter().map(|d| d.is_na()).collect(),
                    None => x
                        .as_integer_slice()
                        .unwrap()
                        .iter()
                        .map(|&i| i == i32::MIN)
                        .collect(),
                };
                Some(
                    s.iter()
                        .zip(na)
                        .map(|(&d, is_na)| {
                            if is_na {
                                Value::Null
                            } else if d.is_nan() {
                                Value::from("NaN")
                            } else if d.is_infinite() {
                                Value::from(if d > 0.0 { "Infinity" } else { "-Infinity" })
                            } else {
                                number(d)
                            }
                        })
                        .collect(),
                )
            }
            FieldType::Character(_) => match crate::utf8::all(x) {
                Some(it) => Some(
                    it.into_iter()
                        .map(|s| s.map_or(Value::Null, Value::from))
                        .collect(),
                ),
                None => {
                    self.mismatch(path, ValueKind::Character);
                    None
                }
            },
            FieldType::Date => {
                if !x.inherits("Date") {
                    self.mismatch(path, ValueKind::Date);
                    return None;
                }
                let days = present_numbers(x)?;
                let mut out = Vec::with_capacity(days.len());
                for (k, d) in days.into_iter().enumerate() {
                    match d {
                        None => out.push(Value::Null),
                        Some(d) if d.fract() != 0.0 => {
                            out.push(self.err(
                                "date_fraction",
                                &item(k),
                                format!("a Date of {d} days has a fraction of a day"),
                            ));
                        }
                        Some(d) => out.push(Value::from(date_text(d as i64))),
                    }
                }
                Some(out)
            }
            // A civil date-time is a double of whole microseconds, which
            // arithmetic on the double can make otherwise.
            FieldType::CivilDatetime => {
                if !x.inherits("r8_civil_datetime") {
                    self.mismatch(path, ValueKind::CIVIL_DATETIME);
                    return None;
                }
                let micros = present_numbers(x)?;
                let mut out = Vec::with_capacity(micros.len());
                for (k, m) in micros.into_iter().enumerate() {
                    match m {
                        None => out.push(Value::Null),
                        Some(m) if !(m.is_finite() && m.fract() == 0.0) => {
                            out.push(self.err(
                                "invalid_civil_datetime",
                                &item(k),
                                format!(
                                    "an r8_civil_datetime of {m} microseconds is not a whole number of microseconds"
                                ),
                            ));
                        }
                        Some(m) => out.push(Value::from(civil_datetime_text(m as i64))),
                    }
                }
                Some(out)
            }
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
                if !x.inherits("POSIXct") {
                    self.mismatch(path, ValueKind::DATETIME);
                    return None;
                }
                // A stated or unset zone is the vector's own; JSON writes the
                // instants in UTC, and the type states the zone.
                if let FieldType::Posixct { zone, .. } = inner {
                    let found = crate::rview::host_zone(unsafe { x.get() });
                    if found.name() != zone.as_deref() {
                        let said = |z: Option<&str>| {
                            z.map_or("whose zone is unset".to_string(), |z| {
                                format!("in the zone {}", r_string(z))
                            })
                        };
                        self.err(
                            "zone_mismatch",
                            path,
                            format!(
                                "expected a date-time {}, found one {}",
                                said(zone.as_deref()),
                                said(found.name())
                            ),
                        );
                        return None;
                    }
                }
                let secs: Vec<f64> = match (x.as_real_slice(), x.as_integer_slice()) {
                    (Some(s), _) => s.to_vec(),
                    (None, Some(s)) => s
                        .iter()
                        .map(|&i| {
                            if i == i32::MIN {
                                f64::NAN
                            } else {
                                f64::from(i)
                            }
                        })
                        .collect(),
                    _ => return None,
                };
                Some(
                    secs.iter()
                        .map(|&s| {
                            if s.is_nan() {
                                Value::Null
                            } else {
                                Value::from(datetime_text(rtemis_r8::access::micros_nearest(s)))
                            }
                        })
                        .collect(),
                )
            }
            _ => None,
        }
    }

    /// The document of `content`, the text of one date-time or the texts of several, of a
    /// type `ft` without a zone: an object that states the zone of `x`, their vector, beside
    /// it as `member`. The content of another type is its own document.
    fn beside_zone(x: &Robj, ft: &FieldType, member: &str, content: Value) -> Value {
        if !matches!(ft.present(), FieldType::PosixctOpen { .. }) {
            return content;
        }
        let zone = crate::rview::host_zone(unsafe { x.get() });
        serde_json::json!({ "zone": zone.name(), member: content })
    }

    fn scalar(&mut self, x: &Robj, ft: &FieldType, path: &str) -> Value {
        let allowed: &[&str] = match ft {
            FieldType::Date | FieldType::CivilDatetime => &["class"],
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => &["class", "tzone"],
            _ => &[],
        };
        if !self.plain(x, allowed, path) {
            return Value::Null;
        }
        if x.len() != 1 {
            return self.form(crate::rview::scalar_length(x.len()), path);
        }
        // An element that `atomic()` refused is `null` with its problem, and
        // not also `na_value`.
        let before = self.errors.len();
        match self.atomic(x, ft, path, &|_| path.to_string()) {
            Some(mut v) => {
                let v = v.remove(0);
                if v.is_null() && self.errors.len() == before {
                    return self.form(Form::na_value(ft), path);
                }
                match v.is_null() {
                    true => v,
                    false => Self::beside_zone(x, ft, "instant", v),
                }
            }
            None => Value::Null,
        }
    }

    pub(crate) fn value(&mut self, x: &Robj, ft: &FieldType, path: &str) -> Value {
        // The codes of a factor hold its missing values.
        let (ft, missing_codes) = match ft {
            FieldType::AllowMissing { inner } if inner.is_factor() => (&**inner, true),
            ft => (ft, false),
        };
        match ft {
            FieldType::Option { inner, .. } | FieldType::AllowMissing { inner, .. } => {
                // R's form of `null`: `NULL`, and `NA` at one value of a
                // scalar type.
                if x.is_null()
                    || (inner.is_scalar() && crate::rview::missing_one(unsafe { x.get() }, inner))
                {
                    Value::Null
                } else {
                    self.value(x, inner, path)
                }
            }
            _ if x.is_null() => Value::Null,
            FieldType::Logical
            | FieldType::Integer(_)
            | FieldType::Position
            | FieldType::Double(_)
            | FieldType::Character(_)
            | FieldType::Date
            | FieldType::Posixct { .. }
            | FieldType::PosixctOpen { .. }
            | FieldType::CivilDatetime => self.scalar(x, ft, path),
            FieldType::Raw => match x.as_raw_slice() {
                Some(b) if self.plain(x, &[], path) => {
                    Value::from(rtemis_r8::access::base64_encode(b))
                }
                Some(_) => Value::Null,
                None => self.mismatch(path, ValueKind::Raw),
            },
            FieldType::Factor { .. } | FieldType::FactorOpen { .. } => {
                let (levels, ordered) = ft.factor_parts().unwrap_or((None, false));
                // R's logical `NA`: the missing cells of a factor of declared
                // levels, read as the factor that stores them; `logical(0)`
                // holds no missing cell.
                let xs = unsafe { x.get() };
                if crate::rview::factor_na_alone(xs, levels) {
                    if crate::rview::xlen(xs) > 0 && !missing_codes {
                        return self.form(Form::na_value(ft), path);
                    }
                    let made = unsafe { crate::construct::factor(x.get(), levels, ordered, false) };
                    if let Some(made) = made.map(|v| unsafe { Robj::from_sexp(v) }) {
                        return self.factor(&made, levels, ordered, path);
                    }
                }
                self.factor(x, levels, ordered, path)
            }
            FieldType::Vec { element, .. } => {
                let inner = element.present();
                if inner.is_scalar() {
                    let allowed: &[&str] = match inner {
                        FieldType::Date | FieldType::CivilDatetime => &["class"],
                        FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
                            &["class", "tzone"]
                        }
                        _ => &[],
                    };
                    if !self.plain(x, allowed, path) {
                        return Value::Null;
                    }
                    match self.atomic(x, element, path, &|k| format!("{path}/{k}")) {
                        Some(items) => {
                            Self::beside_zone(x, element, "instants", Value::Array(items))
                        }
                        None => Value::Null,
                    }
                } else {
                    match x.as_list() {
                        Some(list) => {
                            if x.names().is_some() && !self.plain(x, &[], path) {
                                return Value::Null;
                            }
                            Value::Array(
                                list.values()
                                    .enumerate()
                                    .map(|(i, e)| self.value(&e, element, &format!("{path}/{i}")))
                                    .collect(),
                            )
                        }
                        None => self.mismatch(path, ValueKind::UnnamedList),
                    }
                }
            }
            FieldType::BtreeMap { value, .. } | FieldType::IndexMap { value, .. } => {
                let ordered = matches!(ft, FieldType::IndexMap { .. });
                // `list()`, a zero-length list without names, is the empty
                // map; another value without names is not a map.
                let empty_list = x.is_list() && x.is_empty();
                let names = crate::utf8::names(x);
                let names = match names {
                    Some(n) if n.len() == x.len() => n,
                    None if empty_list => Vec::new(),
                    _ => {
                        let want = crate::rview::map_kind(value.present(), ordered);
                        return self.mismatch(path, want);
                    }
                };
                // The place of an item in the document: a `type_btree_map()`
                // is an object of the keys, and a `type_index_map()` an array
                // of `{"name", "value"}` objects.
                let at = |k: usize| {
                    if ordered {
                        format!("{path}/{k}/value")
                    } else {
                        format!("{path}/{}", pointer_token(&names[k]))
                    }
                };
                let mut zone = None;
                let is_open = matches!(value.present(), FieldType::PosixctOpen { .. });
                let mut items: Vec<Value> = match x.as_list() {
                    Some(list) => list
                        .values()
                        .enumerate()
                        .map(|(k, e)| self.value(&e, value, &at(k)))
                        .collect(),
                    None => {
                        let inner = value.present();
                        if !inner.is_scalar() {
                            return self.mismatch(path, ValueKind::NamedList);
                        }
                        zone = Some(Self::beside_zone(x, value, "instant", Value::Null));
                        let items = self.atomic(x, value, path, &at).unwrap_or_default();
                        let of = |v: Value| match v.is_null() || !ordered {
                            true => v,
                            false => Self::beside_zone(x, value, "instant", v),
                        };
                        items.into_iter().map(of).collect()
                    }
                };
                if is_open && !ordered {
                    // The items of a list state their one zone each.
                    if let Some(first) = items.iter().find(|v| v.is_object()) {
                        zone = Some(first.clone());
                    }
                    for v in items.iter_mut().filter(|v| v.is_object()) {
                        *v = v["instant"].take();
                    }
                    let instants: Map<String, Value> = names.into_iter().zip(items).collect();
                    let zone = zone.map_or(Value::Null, |mut z| z["zone"].take());
                    return serde_json::json!({"zone": zone, "instants": instants});
                }
                if ordered {
                    Value::Array(
                        names
                            .iter()
                            .zip(items)
                            .map(|(k, v)| serde_json::json!({"name": k, "value": v}))
                            .collect(),
                    )
                } else {
                    Value::Object(names.into_iter().zip(items).collect())
                }
            }
            FieldType::SemiStructured => self.json(x, path),
            FieldType::File { .. } | FieldType::Directory { .. } => {
                match crate::file_value::of(unsafe { x.get() }, ft) {
                    Ok(value) => value.document(),
                    Err(f) => self.form(f, path),
                }
            }
            FieldType::HostClass { .. } => {
                self.host_only.push(path.to_string());
                Value::Null
            }
            FieldType::Matrix { element, .. } | FieldType::Array { element, .. } => {
                self.dense(x, element, path)
            }
            FieldType::SparseMatrix { .. } => self.sparse(x, path),
            FieldType::Table { columns, open, .. } => self.table(x, columns, *open, path),
            FieldType::MatrixOf { of } => {
                let element = self
                    .struct_fields(of)
                    .first()
                    .map(|f| f.ty.clone())
                    .unwrap_or(FieldType::Logical);
                self.dense(x, &element, path)
            }
            FieldType::TableOf { of } => {
                let fields = self.struct_fields(of);
                self.table(x, &fields, false, path)
            }
            FieldType::Named { name } => self.named_type(x, name, path),
            FieldType::Dyn { .. } | FieldType::Subtype { .. } => self.dynamic(x, ft, path),
        }
    }

    fn struct_fields(&self, of: &QualifiedName) -> Vec<FieldDef> {
        match self.lookup.find(of) {
            Some(TypeDef::Struct(s)) => s.fields.clone(),
            _ => Vec::new(),
        }
    }

    fn factor(
        &mut self,
        x: &Robj,
        levels: Option<&[Box<str>]>,
        ordered: bool,
        path: &str,
    ) -> Value {
        if !x.inherits("factor") {
            return self.mismatch(path, ValueKind::Factor { ordered: None });
        }
        if !self.plain(x, &["levels", "class"], path) {
            return Value::Null;
        }
        if x.inherits("ordered") != ordered {
            return self.mismatch(
                path,
                ValueKind::Factor {
                    ordered: Some(ordered),
                },
            );
        }
        let lv: Vec<Option<String>> = x
            .get_attrib("levels")
            .and_then(|l| crate::utf8::all(&l))
            .unwrap_or_default();
        if lv.iter().any(Option::is_none) {
            return self.form(crate::rview::missing_level(), path);
        }
        let lv: Vec<String> = lv.into_iter().map(Option::unwrap).collect();
        let codes = x.as_integer_slice().unwrap_or_default();
        let k = lv.len();
        // A code outside 1..=k has no JSON form; the encoder reports it at
        // the path where the validator of the R form reports it.
        let cell_base = match levels {
            Some(_) => path.to_string(),
            None => format!("{path}/codes"),
        };
        let mut cells = Vec::with_capacity(codes.len());
        for (i, &c) in codes.iter().enumerate() {
            cells.push(if c == i32::MIN {
                Value::Null
            } else if (c as u32).wrapping_sub(1) < k as u32 {
                match levels {
                    Some(_) => Value::from(lv[(c - 1) as usize].as_str()),
                    None => Value::from(c),
                }
            } else {
                self.err(
                    "invalid_code",
                    &format!("{cell_base}/{i}"),
                    format!("a code is an integer from 1 to {k}"),
                )
            });
        }
        match levels {
            Some(_) => Value::Array(cells),
            None => serde_json::json!({ "levels": lv, "codes": cells }),
        }
    }

    fn dense(&mut self, x: &Robj, element: &FieldType, path: &str) -> Value {
        let Some(dim) = x.get_attrib("dim") else {
            return self.mismatch(path, ValueKind::Dense);
        };
        if !self.plain(x, &["dim", "dimnames"], path) {
            return Value::Null;
        }
        let shape: Vec<i64> = dim
            .as_integer_slice()
            .unwrap_or_default()
            .iter()
            .map(|&d| i64::from(d))
            .collect();
        let data = self
            .atomic(x, element, path, &|k| format!("{path}/data/{k}"))
            .unwrap_or_default();
        let mut m = Map::new();
        m.insert("shape".into(), Value::from(shape));
        let data = Self::beside_zone(x, element, "instants", Value::Array(data));
        m.insert("data".into(), data);
        if let Some(names) = dimnames(x.get_attrib("dimnames")) {
            m.insert("dimnames".into(), names);
        }
        Value::Object(m)
    }

    fn sparse(&mut self, x: &Robj, path: &str) -> Value {
        if !x.inherits("dgCMatrix") {
            return self.mismatch(path, ValueKind::Sparse);
        }
        let ints = |k: &str| -> Vec<i64> {
            x.get_attrib(k)
                .and_then(|a| {
                    a.as_integer_slice()
                        .map(|s| s.iter().map(|&i| i64::from(i)).collect())
                })
                .unwrap_or_default()
        };
        let data: Vec<Value> = x
            .get_attrib("x")
            .and_then(|a| {
                a.as_real_slice()
                    .map(|s| s.iter().map(|&d| number(d)).collect())
            })
            .unwrap_or_default();
        let mut m = serde_json::json!({"shape": ints("Dim"), "indptr": ints("p"), "indices": ints("i"), "data": data});
        if let Some(names) = dimnames(x.get_attrib("Dimnames")) {
            m["dimnames"] = names;
        }
        m
    }

    fn table<C: rtemis_r8::ir::Column>(
        &mut self,
        x: &Robj,
        columns: &[C],
        open: bool,
        path: &str,
    ) -> Value {
        if !x.inherits("data.frame") {
            return self.mismatch(path, ValueKind::Table);
        }
        self.table_of(x, columns, open, path)
    }

    /// The JSON form of a data frame, of a table's value, or of the list of the
    /// columns of one.
    fn table_of<C: rtemis_r8::ir::Column>(
        &mut self,
        x: &Robj,
        columns: &[C],
        open: bool,
        path: &str,
    ) -> Value {
        // Automatic row names are the compact form c(NA, -n) or c(NA, n).
        let n = match x
            .get_attrib("row.names")
            .filter(|_| x.inherits("data.frame"))
        {
            None if !x.inherits("data.frame") => crate::rview::list_rows(unsafe { x.get() }) as i64,
            Some(rn) => match rn.as_integer_slice() {
                Some([na, k]) if *na == i32::MIN => i64::from(k.abs()),
                Some(s) if s.iter().enumerate().all(|(i, &v)| v == i as i32 + 1) => s.len() as i64,
                _ => {
                    return self.form(crate::rview::rownames_refused(), path);
                }
            },
            None => 0,
        };
        let list = x.as_list().unwrap();
        let names = crate::utf8::names(x).unwrap_or_default();
        // A table value's extra column has the type its metadata stores, and
        // otherwise that of its vector.
        let meta =
            crate::value::table_metadata(unsafe { x.get() }).filter(|m| m.len() == names.len());
        // Each name is found through an index of the value's names and of the
        // declared names; a declared column at its own position by one
        // comparison.
        let in_names = NameIndex::new(names.len());
        let in_columns = NameIndex::new(columns.len());
        let stored = |name: &str| {
            let m = meta?;
            let i = in_names.find(name, |j| names[j].as_str()).first()?;
            m.stored_type(i).cloned()
        };
        let mut m = Map::new();
        m.insert("$length".into(), Value::from(n));
        let mut extra_types = Map::new();
        for (i, (name, col)) in names
            .iter()
            .map(String::as_str)
            .zip(list.values())
            .enumerate()
        {
            let p = format!("{path}/{}", pointer_token(name));
            let declared_at = |j: usize| columns[j].field().name.as_str();
            let declared = if i < columns.len() && declared_at(i) == name {
                Some(&columns[i])
            } else {
                (in_columns.find(name, declared_at).first()).map(|j| &columns[j])
            };
            let ft = match declared {
                Some(c) => c.field().ty.clone(),
                None if open => match stored(name).or_else(|| infer_column(&col)) {
                    Some(t) => {
                        extra_types.insert(name.to_string(), serde_json::to_value(&t).unwrap());
                        t
                    }
                    None => {
                        self.err("column_type", &p, format!("column `{name}` holds no column type: logical, integer, double, character, factor, Date, or POSIXct"));
                        continue;
                    }
                },
                None => {
                    self.err(
                        "unknown_column",
                        &p,
                        format!("`{name}` is not a column of this table"),
                    );
                    continue;
                }
            };
            let inner = ft.present();
            let v = if let Some((levels, ordered)) = inner.factor_parts() {
                self.factor(&col, levels, ordered, &p)
            } else {
                let cells = self.atomic(&col, &ft, &p, &|k| format!("{p}/{k}"));
                let cells = Value::Array(cells.unwrap_or_default());
                Self::beside_zone(&col, &ft, "instants", cells)
            };
            m.insert(name.to_string(), v);
        }
        if !extra_types.is_empty() {
            m.insert("$columns".into(), Value::Object(extra_types));
        }
        Value::Object(m)
    }

    fn json(&mut self, x: &Robj, path: &str) -> Value {
        match x.rtype() {
            Rtype::Null => Value::Null,
            Rtype::List => {
                let list = x.as_list().unwrap();
                let names = crate::utf8::names(x);
                match names {
                    Some(n) => Value::Object(
                        list.values()
                            .zip(n)
                            .map(|(e, k)| {
                                let v = self.json(&e, &format!("{path}/{}", pointer_token(&k)));
                                (k, v)
                            })
                            .collect(),
                    ),
                    None => Value::Array(
                        list.values()
                            .enumerate()
                            .map(|(i, e)| self.json(&e, &format!("{path}/{i}")))
                            .collect(),
                    ),
                }
            }
            Rtype::Logicals | Rtype::Integers | Rtype::Doubles | Rtype::Strings => {
                if x.len() != 1 {
                    return self.form(not_semi_structured(unsafe { x.get() }), path);
                }
                let v = match x.rtype() {
                    Rtype::Logicals => x
                        .as_logical_slice()
                        .filter(|s| !s[0].is_na())
                        .map(|s| Value::Bool(s[0].is_true())),
                    Rtype::Integers => x.as_integer_slice().filter(|s| s[0] != i32::MIN).map(|s| {
                        Value::from_iter([(rtemis_r8::semi_structured::INTEGER_TAG, s[0])])
                    }),
                    Rtype::Doubles => x
                        .as_real_slice()
                        .filter(|s| s[0].is_finite())
                        .map(|s| number(s[0])),
                    _ => crate::utf8::one(x).map(Value::from),
                };
                v.unwrap_or_else(|| self.form(not_semi_structured(unsafe { x.get() }), path))
            }
            _ => self.form(not_semi_structured(unsafe { x.get() }), path),
        }
    }

    fn named_type(&mut self, x: &Robj, name: &QualifiedName, path: &str) -> Value {
        let xs = unsafe { x.get() };
        // A field of a named type admits exactly that type: a descendant's
        // class vector also names its ancestors.
        if let Err(e) = crate::rview::check_type(xs, name) {
            return self.form(e, path);
        }
        let variant = crate::value::variant(xs).unwrap_or_default();
        self.members(x, name, &variant, path)
    }

    /// The JSON form of the fields of `x`, a named list, as those of a value of
    /// the type `name`, of the variant `variant` for an enum.
    pub(crate) fn members(
        &mut self,
        x: &Robj,
        name: &QualifiedName,
        variant: &str,
        path: &str,
    ) -> Value {
        let Some(def) = self.lookup.find(name).cloned() else {
            return self.refuse(ValueError::unknown_type(path.to_string(), name));
        };
        let list = x.as_list();
        let get = |n: &str| -> Robj {
            list.as_ref()
                .and_then(|l| l.iter().find(|(k, _)| *k == n).map(|(_, v)| v))
                .unwrap_or(().into())
        };
        let mut m = Map::new();
        match def {
            TypeDef::Table(t) => {
                let Value::Object(mut m) = self.table_of(x, &t.columns, t.open, path) else {
                    return Value::Null;
                };
                let v = crate::rview::RView::Whole(unsafe { x.get() });
                let extras = rtemis_r8::access::extra_columns(&t.columns, t.open, v);
                if extras.len() > 1 {
                    let order: Vec<&str> = extras.iter().map(|c| c.name.as_ref()).collect();
                    m.insert("$order".into(), Value::from(order));
                }
                let facts: Map<String, Value> = extras
                    .iter()
                    .filter_map(|c| {
                        rtemis_r8::canonical::facts_object(&c.facts, c.unique)
                            .map(|o| (c.name.to_string(), Value::Object(o)))
                    })
                    .collect();
                if !facts.is_empty() {
                    m.insert("$facts".into(), Value::Object(facts));
                }
                // The table's own rules, in their IR's form.
                let own = crate::value::table_metadata(unsafe { x.get() })
                    .map(|meta| meta.rules())
                    .unwrap_or_default();
                if !own.is_empty() {
                    let rules = own
                        .iter()
                        .map(|r| {
                            let mut r = r.clone();
                            r.inherited_from = None;
                            serde_json::to_value(&r).expect("a rule serializes")
                        })
                        .collect();
                    m.insert("$rules".into(), Value::Array(rules));
                }
                Value::Object(m)
            }
            // R's `NULL` member is a field not given, which the JSON form
            // omits, so that it takes its field's default; JSON's `null` is
            // a value (`access::takes_default()`).
            TypeDef::Struct(s) => {
                for f in &s.fields {
                    let x = get(f.name.as_str());
                    if x.is_null() {
                        continue;
                    }
                    m.insert(
                        f.name.to_string(),
                        self.value(
                            &x,
                            &f.ty,
                            &format!("{path}/{}", pointer_token(f.name.as_str())),
                        ),
                    );
                }
                Value::Object(m)
            }
            TypeDef::Enum(e) => {
                let unit_only = e
                    .variants
                    .iter()
                    .all(|v| matches!(v.kind, VariantKind::Unit));
                if unit_only {
                    return Value::from(variant);
                }
                let fields: Vec<FieldDef> = match e
                    .variants
                    .iter()
                    .find(|v| v.name.as_str() == variant)
                    .map(|v| &v.kind)
                {
                    Some(VariantKind::Struct { fields, .. }) => fields.clone(),
                    Some(VariantKind::Newtype { of }) => self.struct_fields(of),
                    _ => Vec::new(),
                };
                for f in &fields {
                    let x = get(f.name.as_str());
                    if x.is_null() {
                        continue;
                    }
                    m.insert(
                        f.name.to_string(),
                        self.value(
                            &x,
                            &f.ty,
                            &format!("{path}/{}", pointer_token(f.name.as_str())),
                        ),
                    );
                }
                m.insert(e.tag.to_string(), Value::from(variant));
                Value::Object(m)
            }
        }
    }

    /// The JSON form of a value of a `type_dyn()` field, as the emitter writes
    /// it: the type member, the trait's tag member with the type's tag value
    /// or `"$type"` with the qualified name, beside the value's members; a
    /// unit-only enum is an object of the type member and its own tag.
    fn dynamic(&mut self, x: &Robj, ft: &FieldType, path: &str) -> Value {
        let ty = crate::value::type_name(unsafe { x.get() });
        let Some(q) = ty.and_then(|t| QualifiedName::parse(&t).ok()) else {
            // An object that is no value of an R8 type, refused as the
            // validator refuses it (`not_implementor`, `not_subtype`).
            let found = Some(Shown::Kind(
                crate::rview::RView::Whole(unsafe { x.get() }).description(),
            ));
            let f = match ft {
                FieldType::Dyn { r#trait } => Form::problem(
                    "not_implementor",
                    Problem::Implementor(r#trait.clone()),
                    found,
                ),
                FieldType::Subtype { of } => {
                    Form::problem("not_subtype", Problem::SubtypeOf(of.clone()), found)
                }
                _ => crate::rview::mismatch(ValueKind::Value),
            };
            return self.form(f, path);
        };
        let (member, written) = match ft {
            FieldType::Dyn { r#trait } => match self.lookup.tag_value(r#trait, &q) {
                Some(t) => (self.lookup.type_member(r#trait).to_string(), t),
                None => ("$type".to_string(), q.to_string()),
            },
            _ => ("$type".to_string(), q.to_string()),
        };
        let v = self.named_type(x, &q, path);
        match v {
            Value::Object(mut o) => {
                o.insert(member, Value::from(written));
                Value::Object(o)
            }
            Value::String(variant) => {
                let tag = match self.lookup.find(&q) {
                    Some(TypeDef::Enum(e)) => e.tag.to_string(),
                    _ => "type".to_string(),
                };
                let mut o = serde_json::Map::new();
                o.insert(member, Value::from(written));
                o.insert(tag, Value::from(variant));
                Value::Object(o)
            }
            other => other,
        }
    }
}
