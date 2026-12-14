//! R-stored values: the conversion between an R value and its JSON form, by
//! field type, and the construction, encoding, and decoding of values.
//!
//! A value is constructed by encoding the R input to its JSON form, validating
//! it with `rtemis-r8`, and decoding the JSON form back to R, so the stored R
//! value is the normalized one and reading its document returns it exactly.
//! A host-only field has no JSON form; construction carries its R value
//! over from the input.
//!
//! R forms: a scalar is a length-one atomic vector without attributes (an
//! integer converts to a double, a whole double to an integer); `type_vec()` of a
//! scalar is an atomic vector, otherwise an unnamed list; an absent
//! `type_option()` is `NULL`, and a missing element of `type_vec(type_option(T))` is `NA`; a
//! date is a `Date`, a date-time a `POSIXct`; a factor a `factor`; a matrix or
//! array an atomic vector with `dim`; a sparse matrix a `dgCMatrix`; a table
//! a `data.frame` with automatic row names (a tibble or a data.table is
//! accepted); a `type_btree_map()` a named atomic vector or a named list; an
//! `type_index_map()` a named list; `type_semi_structured()` nested lists; and a struct or
//! enum value an R8 value of its type.

use extendr_api::prelude::*;
use extendr_api::{Error, Result, SEXP};
use rtemis_r8::access::Node;
use rtemis_r8::canonical::{
    civil_datetime_micros, civil_datetime_text, date_days, date_text, datetime_micros,
    datetime_text,
};
use rtemis_r8::diagnostic::messages::Message;
use rtemis_r8::ir::{FieldDef, FieldType, TypeDef, VariantKind};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::r::{r_path, r_string, shown_value};
use rtemis_r8::problem::{Problem, RSyntax, ValueKind};
use rtemis_r8::rules::{Shown, TypeLookup};
use rtemis_r8::validate::ValueError;
use serde_json::{Map, Value};

use crate::{declare::registry, rview::not_semi_structured};

pub(crate) fn fail(message: impl Into<String>) -> Error {
    Error::Other(message.into())
}

fn esc(s: &str) -> String {
    s.replace('~', "~0").replace('/', "~1")
}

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

// ------------------------------------------------------------------ encode

pub(crate) struct Encoder<'a> {
    pub(crate) lookup: &'a dyn TypeLookup,
    pub(crate) errors: Vec<ValueError>,
    /// `true` writes an integer of a `type_semi_structured()` value as R8's JSON form
    /// does, `{"$integer": n}`, for a document; `false` writes it as a
    /// number, for the rule evaluator, which reads numbers alone.
    /// spec: R8/class-system#free-form-values
    pub(crate) integer_tags: bool,
    /// The paths of host-only fields that hold a value.
    #[cfg_attr(not(feature = "oracle"), allow(dead_code))]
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
    /// is its message. spec: R8/cleanup#typed-messages
    fn form(&mut self, f: rtemis_r8::access::Form, path: &str) -> Value {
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
        // option refuses item by item. spec: R8/class-system#values-in-r
        if crate::rview::logical_na_alone(unsafe { x.get() }) {
            return Some(vec![Value::Null; x.len()]);
        }
        let (inner, _) = unwrap_option(element);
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
            // spec: R8/class-system#values-in-r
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
                                    "an r8_civil_datetime of {m} microseconds is no whole number of microseconds"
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
                // spec: R8/class-system#validation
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
                    return self.err(
                        "na_value",
                        path,
                        "NA is not a value of this field; type_option() admits a missing value"
                            .to_string(),
                    );
                }
                v
            }
            None => Value::Null,
        }
    }

    pub(crate) fn value(&mut self, x: &Robj, ft: &FieldType, path: &str) -> Value {
        match ft {
            FieldType::Option { inner, .. } => {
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
                    rtemis_r8::derive::Encode::encode(&rtemis_r8::derive::Bytes(b.to_vec()))
                        .unwrap_or(Value::Null)
                }
                Some(_) => Value::Null,
                None => self.mismatch(path, ValueKind::Raw),
            },
            FieldType::Factor { .. } | FieldType::FactorOpen { .. } => {
                let (levels, ordered) = ft.factor_parts().unwrap_or((None, false));
                self.factor(x, levels, ordered, path)
            }
            FieldType::Vec { element, .. } => {
                let (inner, _) = unwrap_option(element);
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
                        Some(items) => Value::Array(items),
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
                        let want = crate::rview::map_kind(unwrap_option(value).0, ordered);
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
                        format!("{path}/{}", esc(&names[k]))
                    }
                };
                let items: Vec<Value> = match x.as_list() {
                    Some(list) => list
                        .values()
                        .enumerate()
                        .map(|(k, e)| self.value(&e, value, &at(k)))
                        .collect(),
                    None => {
                        let (inner, _) = unwrap_option(value);
                        if !inner.is_scalar() {
                            return self.mismatch(path, ValueKind::NamedList);
                        }
                        self.atomic(x, value, path, &at).unwrap_or_default()
                    }
                };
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
        m.insert("data".into(), Value::Array(data));
        if let Some(dn) = x.get_attrib("dimnames").and_then(|d| d.as_list()) {
            let names: Vec<Value> = dn
                .values()
                .map(|n| match crate::utf8::all(&n) {
                    Some(it) => Value::Array(
                        it.into_iter()
                            .map(|s| Value::from(s.unwrap_or_else(|| "NA".to_string())))
                            .collect(),
                    ),
                    None => Value::Null,
                })
                .collect();
            m.insert("dimnames".into(), Value::Array(names));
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
        serde_json::json!({"shape": ints("Dim"), "indptr": ints("p"), "indices": ints("i"), "data": data})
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
        // otherwise that of its vector. spec: R8/class-system#table-metadata
        let meta =
            crate::value::table_metadata(unsafe { x.get() }).filter(|m| m.len() == names.len());
        let stored = |name: &str| {
            let m = meta?;
            let i = names.iter().position(|n| n == name)?;
            m.stored_type(i).cloned()
        };
        let mut m = Map::new();
        m.insert("$length".into(), Value::from(n));
        let mut extra_types = Map::new();
        for (name, col) in names.iter().map(String::as_str).zip(list.values()) {
            let p = format!("{path}/{}", esc(name));
            let declared = columns.iter().find(|c| c.field().name.as_str() == name);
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
            let (inner, _) = unwrap_option(&ft);
            let v = if let Some((levels, ordered)) = inner.factor_parts() {
                self.factor(&col, levels, ordered, &p)
            } else {
                Value::Array(
                    self.atomic(&col, &ft, &p, &|k| format!("{p}/{k}"))
                        .unwrap_or_default(),
                )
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
                                let v = self.json(&e, &format!("{path}/{}", esc(&k)));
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
                        if self.integer_tags {
                            Value::from_iter([(rtemis_r8::semi_structured::INTEGER_TAG, s[0])])
                        } else {
                            Value::from(f64::from(s[0]))
                        }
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
        if !crate::rview::is_type(xs, name) {
            return self.form(crate::rview::not_named_type_error(Some(xs), name), path);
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
            return self.err("unknown_type", path, format!("`{name}` is not registered"));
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
                    let order: Vec<&str> = extras.iter().map(|(k, _, _)| k.as_ref()).collect();
                    m.insert("$order".into(), Value::from(order));
                }
                let facts: Map<String, Value> = extras
                    .iter()
                    .filter_map(|(k, _, f)| f.members().map(|o| (k.to_string(), Value::Object(o))))
                    .collect();
                if !facts.is_empty() {
                    m.insert("$facts".into(), Value::Object(facts));
                }
                // The table's own rules, in their IR's form.
                // spec: R8/class-system#table-metadata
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
                        self.value(&x, &f.ty, &format!("{path}/{}", esc(f.name.as_str()))),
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
                        self.value(&x, &f.ty, &format!("{path}/{}", esc(f.name.as_str()))),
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
                FieldType::Dyn { r#trait } => rtemis_r8::access::Form::problem(
                    "not_implementor",
                    Problem::Implementor(r#trait.clone()),
                    found,
                ),
                FieldType::Subtype { of } => rtemis_r8::access::Form::problem(
                    "not_subtype",
                    Problem::SubtypeOf(of.clone()),
                    found,
                ),
                _ => crate::rview::mismatch(ValueKind::Value),
            };
            return self.form(f, path);
        };
        let (member, written) = match ft {
            FieldType::Dyn { r#trait } => match self.lookup.tag_value(r#trait, &q) {
                Some(t) => (self.lookup.type_member(r#trait), t),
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

pub(crate) fn unwrap_option(ft: &FieldType) -> (&FieldType, bool) {
    match ft {
        FieldType::Option { inner, .. } => (inner.as_ref(), true),
        other => (other, false),
    }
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

/// The column type of an extra column of an open table.
fn infer_column(col: &Robj) -> Option<FieldType> {
    crate::rview::infer_column(unsafe { col.get() })
}

// ------------------------------------------------------------------ decode

pub(crate) struct Decoder<'a> {
    pub(crate) lookup: &'a dyn TypeLookup,
}

fn na_logical() -> Rbool {
    Rbool::na()
}

/// The items of an array node.
fn items<'a, N: Node<'a>>(seq: N) -> impl ExactSizeIterator<Item = N> {
    let n = seq.array_len().unwrap_or(0);
    (0..n).map(move |i| seq.item(i).expect("an item below the array's length"))
}

/// A number of a node: a JSON number, or a non-finite double in its string
/// form.
fn node_number<'a, N: Node<'a>>(v: N) -> Option<f64> {
    v.number().or_else(|| match v.as_str() {
        Some("Infinity") => Some(f64::INFINITY),
        Some("-Infinity") => Some(f64::NEG_INFINITY),
        Some("NaN") => Some(f64::NAN),
        _ => None,
    })
}

impl Decoder<'_> {
    /// An atomic vector of a scalar type from JSON nodes, `null` as `NA`.
    fn atomic<'a, N: Node<'a>>(
        &self,
        items: impl ExactSizeIterator<Item = N>,
        element: &FieldType,
    ) -> Result<Robj> {
        let (inner, _) = unwrap_option(element);
        Ok(match inner {
            FieldType::Logical => Logicals::from_values(
                items.map(|v| v.as_bool().map(Rbool::from).unwrap_or_else(na_logical)),
            )
            .into(),
            FieldType::Integer(_) => Integers::from_values(items.map(|v| {
                v.number()
                    .map(|d| Rint::from(d as i32))
                    .unwrap_or_else(Rint::na)
            }))
            .into(),
            // Positions from 0, handed to R from 1.
            FieldType::Position => Integers::from_values(items.map(|v| {
                v.number()
                    .map(|d| Rint::from((d as i64 + crate::rview::R_POSITION_BASE) as i32))
                    .unwrap_or_else(Rint::na)
            }))
            .into(),
            FieldType::Double(_) => Doubles::from_values(items.map(|v| {
                if v.is_null() {
                    Rfloat::na()
                } else {
                    Rfloat::from(node_number(v).unwrap_or(f64::NAN))
                }
            }))
            .into(),
            FieldType::Character(_) => Strings::from_values(items.map(|v| match v.as_str() {
                Some(s) => Rstr::from(s),
                None => Rstr::na(),
            }))
            .into(),
            FieldType::Date => {
                let mut r: Robj = Doubles::from_values(items.map(|v| match v.as_str() {
                    Some(s) => Rfloat::from(date_days(s) as f64),
                    None => Rfloat::na(),
                }))
                .into();
                r.set_class(["Date"])?;
                r
            }
            // The instants of a document, in the zone of the type: a stated
            // zone as `tzone`, and an unset zone, or the unset zone that an open
            // declaration holds, as `""`. spec: R8/class-system#values-in-r
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
                let mut r: Robj = Doubles::from_values(items.map(|v| match v.as_str() {
                    Some(s) => Rfloat::from(datetime_micros(s) as f64 / 1e6),
                    None => Rfloat::na(),
                }))
                .into();
                r.set_class(["POSIXct", "POSIXt"])?;
                let zone = match inner {
                    FieldType::Posixct { zone: Some(z), .. } => &**z,
                    _ => "",
                };
                r.set_attrib("tzone", zone)?;
                r
            }
            FieldType::CivilDatetime => {
                let mut r: Robj = Doubles::from_values(items.map(|v| match v.as_str() {
                    Some(s) => Rfloat::from(civil_datetime_micros(s) as f64),
                    None => Rfloat::na(),
                }))
                .into();
                r.set_class(["r8_civil_datetime"])?;
                r
            }
            _ => return Err(fail("not a scalar type")),
        })
    }

    /// An atomic vector from an array node: a run of doubles copies in one
    /// call, and any other array is read item by item.
    fn sequence<'a, N: Node<'a>>(&self, seq: N, element: &FieldType) -> Result<Robj> {
        if let Some(run) = seq.f64_slice() {
            match unwrap_option(element).0 {
                // R's `NA_real_` is the run's `NA_real_`.
                FieldType::Double(_) => return Ok(Robj::from(run)),
                FieldType::Integer(_) => {
                    return Ok(Integers::from_values(run.iter().map(|&x| {
                        if x.to_bits() == rtemis_r8::abi::NA_DOUBLE_BITS {
                            Rint::na()
                        } else {
                            Rint::from(x as i32)
                        }
                    }))
                    .into());
                }
                FieldType::Position => {
                    let base = crate::rview::R_POSITION_BASE;
                    return Ok(Integers::from_values(run.iter().map(|&x| {
                        if x.to_bits() == rtemis_r8::abi::NA_DOUBLE_BITS {
                            Rint::na()
                        } else {
                            Rint::from((x as i64 + base) as i32)
                        }
                    }))
                    .into());
                }
                _ => {}
            }
        }
        self.atomic(items(seq), element)
    }

    fn value<'a, N: Node<'a>>(&self, v: N, ft: &FieldType) -> Result<Robj> {
        match ft {
            FieldType::Option { inner, .. } => {
                if v.is_null() {
                    Ok(crate::construct::null_of(ft))
                } else {
                    self.value(v, inner)
                }
            }
            _ if v.is_null() => Ok(().into()),
            FieldType::Logical
            | FieldType::Integer(_)
            | FieldType::Position
            | FieldType::Double(_)
            | FieldType::Character(_)
            | FieldType::Date
            | FieldType::Posixct { .. }
            | FieldType::PosixctOpen { .. }
            | FieldType::CivilDatetime => self.atomic(std::iter::once(v), ft),
            FieldType::Raw => {
                let b = rtemis_r8::access::base64_decode(v.as_str().unwrap_or_default());
                Ok(Raw::from_bytes(&b).into())
            }
            FieldType::Factor { .. } | FieldType::FactorOpen { .. } => {
                let (levels, ordered) = ft.factor_parts().unwrap_or((None, false));
                self.factor(v, levels, ordered)
            }
            FieldType::Vec { element, .. } => {
                let (inner, _) = unwrap_option(element);
                if inner.is_scalar() {
                    self.sequence(v, element)
                } else {
                    let values = items(v)
                        .map(|e| self.value(e, element))
                        .collect::<Result<Vec<_>>>()?;
                    Ok(List::from_values(values).into())
                }
            }
            FieldType::BtreeMap { value, .. } | FieldType::IndexMap { value, .. } => {
                let (keys, values): (Vec<String>, Vec<N>) = match v.entries() {
                    Some(mut pairs) => {
                        pairs.sort_by(|a, b| a.0.cmp(b.0));
                        pairs.into_iter().map(|(k, x)| (k.to_string(), x)).unzip()
                    }
                    None => items(v)
                        .filter_map(|p| {
                            Some((p.get("name")?.as_str()?.to_string(), p.get("value")?))
                        })
                        .unzip(),
                };
                let (inner, _) = unwrap_option(value);
                let mut r = if inner.is_scalar() && matches!(ft, FieldType::BtreeMap { .. }) {
                    self.atomic(values.iter().copied(), value)?
                } else {
                    let out = values
                        .iter()
                        .map(|&e| self.value(e, value))
                        .collect::<Result<Vec<_>>>()?;
                    List::from_values(out).into()
                };
                r.set_names(keys)?;
                Ok(r)
            }
            FieldType::SemiStructured => self.json(v),
            FieldType::HostClass { .. } => Ok(().into()),
            FieldType::Matrix { element, .. } | FieldType::Array { element, .. } => {
                self.dense(v, element)
            }
            FieldType::MatrixOf { of } => {
                let element = match self.lookup.find(of) {
                    Some(TypeDef::Struct(s)) => s
                        .fields
                        .first()
                        .map(|f| f.ty.clone())
                        .unwrap_or(FieldType::Logical),
                    _ => FieldType::Logical,
                };
                self.dense(v, &element)
            }
            FieldType::SparseMatrix { .. } => self.sparse(v),
            FieldType::Table { columns, .. } => self.table(v, columns),
            FieldType::TableOf { of } => {
                let fields = match self.lookup.find(of) {
                    Some(TypeDef::Struct(s)) => s.fields.clone(),
                    _ => Vec::new(),
                };
                self.table(v, &fields)
            }
            FieldType::Named { name } => self.named_type(v, name, None),
            FieldType::Dyn { r#trait } => {
                // The type member is read by name like any member the
                // implementor's fields do not name, so the value is read in
                // place.
                let (ty, _) = v
                    .with_value(|x| self.lookup.implementor(r#trait, x))
                    .map_err(fail)?;
                self.named_type(v, &ty, None)
            }
            FieldType::Subtype { .. } => {
                let ty = v
                    .get("$type")
                    .and_then(|t| t.as_str())
                    .and_then(|t| QualifiedName::parse(t).ok())
                    .ok_or_else(|| fail("a `type_dyn()` value names its type in `$type`"))?;
                self.named_type(v, &ty, None)
            }
        }
    }

    fn factor<'a, N: Node<'a>>(
        &self,
        v: N,
        levels: Option<&[Box<str>]>,
        ordered: bool,
    ) -> Result<Robj> {
        let (lv, codes): (Vec<String>, Vec<Rint>) = match (v.object_len(), levels) {
            (Some(_), _) => {
                let lv = v.get("levels").ok_or_else(|| fail("a factor's levels"))?;
                let codes = v.get("codes").ok_or_else(|| fail("a factor's codes"))?;
                (
                    items(lv)
                        .map(|l| l.as_str().unwrap_or_default().to_string())
                        .collect(),
                    items(codes)
                        .map(|c| match c.number() {
                            Some(k) => Rint::from(k as i32),
                            None => Rint::na(),
                        })
                        .collect(),
                )
            }
            (None, Some(levels)) if v.array_len().is_some() => (
                levels.iter().map(|l| l.to_string()).collect(),
                items(v)
                    .map(|x| {
                        match x
                            .as_str()
                            .and_then(|s| levels.iter().position(|l| &**l == s))
                        {
                            Some(i) => Rint::from(i as i32 + 1),
                            None => Rint::na(),
                        }
                    })
                    .collect(),
            ),
            _ => return Err(fail("a factor's JSON form")),
        };
        let mut r: Robj = Integers::from_values(codes).into();
        r.set_attrib("levels", lv)?;
        if ordered {
            r.set_class(["ordered", "factor"])?;
        } else {
            r.set_class(["factor"])?;
        }
        Ok(r)
    }

    fn dense<'a, N: Node<'a>>(&self, v: N, element: &FieldType) -> Result<Robj> {
        let mut r = match v.get("data") {
            Some(data) => self.sequence(data, element)?,
            None => self.atomic(std::iter::empty::<N>(), element)?,
        };
        let shape: Vec<i32> = v
            .get("shape")
            .map(|s| items(s).map(|d| d.number().unwrap_or(0.0) as i32).collect())
            .unwrap_or_default();
        r.set_attrib("dim", shape)?;
        if let Some(dn) = v.get("dimnames").filter(|d| d.array_len().is_some()) {
            let names: Vec<Robj> = items(dn)
                .map(|d| match d.array_len() {
                    Some(_) => Strings::from_values(
                        items(d).map(|s| Rstr::from(s.as_str().unwrap_or_default())),
                    )
                    .into(),
                    None => Robj::from(()),
                })
                .collect();
            r.set_attrib("dimnames", List::from_values(names))?;
        }
        Ok(r)
    }

    fn sparse<'a, N: Node<'a>>(&self, v: N) -> Result<Robj> {
        let ints = |k: &str| -> Robj {
            Integers::from_values(
                v.get(k)
                    .map(|a| {
                        items(a)
                            .map(|x| Rint::from(x.number().unwrap_or(0.0) as i32))
                            .collect::<Vec<_>>()
                    })
                    .unwrap_or_default(),
            )
            .into()
        };
        let x: Robj = match v.get("data") {
            Some(d) => match d.f64_slice() {
                Some(run) => Robj::from(run),
                None => Doubles::from_values(
                    items(d).map(|x| Rfloat::from(x.number().unwrap_or(f64::NAN))),
                )
                .into(),
            },
            None => Doubles::from_values(std::iter::empty::<Rfloat>()).into(),
        };
        let f = R!("R8:::new_dgc")?;
        let f = f.as_function().ok_or_else(|| fail("R8:::new_dgc"))?;
        crate::rust_stored::unscoped(|| {
            f.call(pairlist!(ints("indices"), ints("indptr"), x, ints("shape")))
        })
    }

    fn table<'a, N: Node<'a>, C: rtemis_r8::ir::Column>(
        &self,
        v: N,
        columns: &[C],
    ) -> Result<Robj> {
        let n = v.get("$length").and_then(Node::number).unwrap_or(0.0) as i32;
        let extra = v.get("$columns");
        let mut names = Vec::new();
        let mut cols = Vec::new();
        for (k, cells) in v
            .entries()
            .unwrap_or_default()
            .into_iter()
            .filter(|(k, _)| !k.starts_with('$'))
        {
            let ft: FieldType = match columns.iter().find(|c| c.field().name.as_str() == k) {
                Some(c) => c.field().ty.clone(),
                None => extra
                    .and_then(|t| t.get(k))
                    .map(|t| t.with_value(|x| <FieldType as serde::Deserialize>::deserialize(x)))
                    .transpose()
                    .map_err(|e| fail(e.to_string()))?
                    .ok_or_else(|| fail(format!("column `{k}` has no type")))?,
            };
            let (inner, _) = unwrap_option(&ft);
            let col = match inner.factor_parts() {
                Some((levels, ordered)) => self.factor(cells, levels, ordered)?,
                None => self.sequence(cells, &ft)?,
            };
            names.push(k.to_string());
            cols.push(col);
        }
        let mut r: Robj = List::from_values(cols).into();
        r.set_names(names)?;
        r.set_attrib("row.names", vec![Rint::na(), Rint::from(-n)])?;
        r.set_class(["data.frame"])?;
        Ok(r)
    }

    /// A value of the table `name`.
    fn named_table<'a, N: Node<'a>>(
        &self,
        v: N,
        name: &QualifiedName,
        def: &rtemis_r8::ir::TableDef,
    ) -> Result<Robj> {
        let mut df = self.table(v, &def.columns)?;
        let listed: Vec<String> = df
            .names()
            .map(|n| n.map(str::to_string).collect())
            .unwrap_or_default();
        // The declared columns in declaration order, then the others in theirs.
        let order: Vec<&str> = v
            .get("$order")
            .map(|o| items(o).filter_map(Node::as_str).collect())
            .unwrap_or_default();
        let place = |k: &str| -> usize {
            let d = def.columns.len();
            match def.columns.iter().position(|c| c.name.as_str() == k) {
                Some(i) => i,
                None => d + order.iter().position(|o| *o == k).unwrap_or(0),
            }
        };
        let mut at: Vec<usize> = (0..listed.len()).collect();
        at.sort_by_key(|&i| place(&listed[i]));
        let cols: Vec<Robj> = df
            .as_list()
            .map(|l| l.values().collect())
            .unwrap_or_default();
        let facts = match v.get("$facts").and_then(Node::entries) {
            None => ().into(),
            Some(listed) => {
                let mut names = Vec::new();
                let mut of = Vec::new();
                for (k, f) in listed {
                    names.push(k.to_string());
                    of.push(self.json(f)?);
                }
                let mut r: Robj = List::from_values(of).into();
                r.set_names(names)?;
                r
            }
        };
        let rows = crate::rview::list_rows(unsafe { df.get() });
        df = List::from_values(at.iter().map(|&i| cols[i].clone())).into();
        let names: Vec<&str> = at.iter().map(|&i| listed[i].as_str()).collect();
        // The metadata of the value: each extra column's type as `$columns`
        // lists it, which the builder stores where it differs from the
        // default of its kind, and the facts of `$facts`.
        // spec: R8/class-system#table-metadata
        let mut facts = crate::rview::facts_by_name(unsafe { facts.get() });
        let extra = v.get("$columns");
        let mut b = rtemis_r8::metadata::TableMetadata::builder(names.len());
        for k in &names {
            if def.columns.iter().any(|c| c.name.as_str() == *k) {
                b.push(None, Default::default());
                continue;
            }
            let ty = extra
                .and_then(|t| t.get(k))
                .map(|t| t.with_value(|x| <FieldType as serde::Deserialize>::deserialize(x)))
                .transpose()
                .map_err(|e| fail(e.to_string()))?;
            b.push(ty, facts.remove(*k).unwrap_or_default());
        }
        // The table's own rules, as `$rules` lists them.
        let rules: Vec<rtemis_r8::ir::RuleDef> = v
            .get("$rules")
            .map(|r| {
                items(r)
                    .map(|r| {
                        r.with_value(|x| {
                            <rtemis_r8::ir::RuleDef as serde::Deserialize>::deserialize(x)
                        })
                    })
                    .collect::<std::result::Result<Vec<_>, _>>()
            })
            .transpose()
            .map_err(|e| fail(e.to_string()))?
            .unwrap_or_default();
        let meta = b.finish().with_rules(rules);
        unsafe { crate::table::value(name, df.get(), &names, meta, self.lookup, rows) }
    }

    /// A value of `type_semi_structured()` from its document: `{"$integer": n}` an
    /// integer, another number a double, an array an unnamed list, and an
    /// object a named list, its names in code-point order
    /// ([`crate::literal::semi_structured`]).
    /// spec: R8/class-system#free-form-values
    pub(crate) fn json<'a, N: Node<'a>>(&self, v: N) -> Result<Robj> {
        let l = rtemis_r8::semi_structured::literal(
            rtemis_r8::access::JsonOf::V(v),
            rtemis_r8::validate::MAX_NESTING,
        )
        .map_err(|e| fail(e.to_string()))?;
        crate::literal::semi_structured(&l)
    }

    /// An R8 value of a named type; `original` supplies host-only fields.
    /// A member the value does not hold reads as `null`.
    pub(crate) fn named_type<'a, N: Node<'a>>(
        &self,
        v: N,
        name: &QualifiedName,
        original: Option<&Robj>,
    ) -> Result<Robj> {
        let def = self
            .lookup
            .find(name)
            .cloned()
            .ok_or_else(|| fail(format!("`{name}` is not registered")))?;
        let carry = |f: &FieldDef| -> Option<Robj> {
            if !matches!(unwrap_option(&f.ty).0, FieldType::HostClass { .. }) {
                return None;
            }
            original.and_then(|o| o.as_list()).and_then(|l| {
                l.iter()
                    .find(|(k, _)| *k == f.name.as_str())
                    .map(|(_, x)| x)
            })
        };
        let fields_of = |fields: &[FieldDef]| -> Result<Vec<Robj>> {
            fields
                .iter()
                .map(|f| match (carry(f), v.get(f.name.as_str())) {
                    (Some(x), _) => Ok(x),
                    (None, Some(x)) => self.value(x, &f.ty),
                    // An omitted member without a default is absent, R's
                    // form of the `null` of its type.
                    (None, None) if f.default.is_none() => Ok(crate::construct::null_of(&f.ty)),
                    (None, None) => Ok(().into()),
                })
                .collect()
        };
        let (values, variant) = match &def {
            TypeDef::Table(t) => return self.named_table(v, name, t),
            TypeDef::Struct(s) => (fields_of(&s.fields)?, None),
            TypeDef::Enum(e) => {
                let unit_only = e
                    .variants
                    .iter()
                    .all(|x| matches!(x.kind, VariantKind::Unit));
                // Inside `type_dyn()`, a unit-only enum is an object of the type
                // member and its tag.
                let variant = if unit_only && v.object_len().is_none() {
                    v.as_str().unwrap_or_default().to_string()
                } else {
                    v.get(e.tag.as_str())
                        .and_then(Node::as_str)
                        .unwrap_or_default()
                        .to_string()
                };
                let fields: Vec<FieldDef> = match e
                    .variants
                    .iter()
                    .find(|x| x.name.as_str() == variant)
                    .map(|x| &x.kind)
                {
                    Some(VariantKind::Struct { fields, .. }) => fields.clone(),
                    Some(VariantKind::Newtype { of }) => match self.lookup.find(of) {
                        Some(TypeDef::Struct(s)) => s.fields.clone(),
                        _ => Vec::new(),
                    },
                    _ => Vec::new(),
                };
                (fields_of(&fields)?, Some(variant))
            }
        };
        self.of_fields(name, values, variant.as_deref())
    }

    /// The R8 value of the named type `name`, of `variant` of an enum, from
    /// the R values of its fields in declared order: a value of class of the
    /// type, or the state that the codec of a Rust-stored type builds from
    /// the fields.
    pub(crate) fn of_fields(
        &self,
        name: &QualifiedName,
        values: Vec<Robj>,
        variant: Option<&str>,
    ) -> Result<Robj> {
        let r: Robj = List::from_values(values).into();
        let fields = unsafe { r.get() };
        let id = crate::value::identity(name, variant, self.lookup).map_err(|(_, m)| fail(m))?;
        // The codec of a Rust-stored type builds the state from the fields.
        let Some(vt) =
            crate::exports::codec(&name.to_string()).map_err(|e| fail(e.render(&RSyntax)))?
        else {
            return Ok(unsafe { Robj::from_sexp(crate::value::new(fields, id)) });
        };
        let state = match variant {
            None => crate::rust_stored::from_fields(vt, fields),
            Some(v) => crate::rust_stored::from_variant(vt, v, fields),
        }
        .map_err(fail)?;
        Ok(unsafe { Robj::from_sexp(crate::rust_stored::wrap(vt, state, id)) })
    }
}

/// The R values of the nodes that a codec's reader reads as values.
struct Values<'a> {
    lookup: &'a dyn TypeLookup,
}

impl rtemis_r8::reader::HostValues for Values<'_> {
    fn value(
        &self,
        node: &rtemis_r8::tree::Tree,
        ty: &FieldType,
    ) -> std::result::Result<rtemis_r8::abi::Sexp, rtemis_r8::reader::HostFailure> {
        use rtemis_r8::reader::HostFailure;
        let decoder = Decoder {
            lookup: self.lookup,
        };
        let read = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            crate::rust_stored::catch_jump(|| {
                decoder.value(rtemis_r8::tree::TreeRef::new(node), ty)
            })
        }));
        let error = |code, message: String| HostFailure {
            status: rtemis_r8::abi::ERROR,
            code,
            message,
        };
        match read {
            Ok(Some(Ok(x))) => Ok(unsafe { x.get() }.cast()),
            Ok(Some(Err(e))) => Err(error("value", e.to_string())),
            Ok(None) => {
                let (code, message) =
                    crate::rust_stored::jumped("R raised an error while reading the value");
                Err(HostFailure {
                    status: if crate::rust_stored::is_jump_held() {
                        rtemis_r8::abi::UNWIND
                    } else {
                        rtemis_r8::abi::ERROR
                    },
                    code,
                    message,
                })
            }
            Err(_) => Err(error("panic", "R8 panicked while reading the value".into())),
        }
    }
}

// ------------------------------------------------------------- entry points

/// The JSON form of an R object of the field type `ft`, for the rule
/// evaluator, in which an integer of a `type_semi_structured()` value is a number;
/// `null` where the object has no JSON form.
pub(crate) fn encode_field(x: SEXP, ft: &FieldType, lookup: &dyn TypeLookup) -> Value {
    let robj = unsafe { Robj::from_sexp(x) };
    let mut enc = Encoder {
        lookup,
        errors: Vec::new(),
        integer_tags: false,
        host_only: Vec::new(),
    };
    enc.value(&robj, ft, "")
}

/// The stored R form of a field's value given in its JSON form, such as an
/// argument of a call document.
pub(crate) fn decode_field<'a, N: Node<'a>>(
    v: N,
    ft: &FieldType,
    lookup: &dyn TypeLookup,
) -> Result<Robj> {
    Decoder { lookup }.value(v, ft)
}

pub(crate) fn errors_list(errors: &[ValueError]) -> List {
    let code: Vec<String> = errors.iter().map(|e| e.code.to_string()).collect();
    let path: Vec<String> = errors.iter().map(|e| e.path.clone()).collect();
    let rule: Vec<Option<String>> = errors
        .iter()
        .map(|e| e.rule.as_ref().map(|r| r.to_string()))
        .collect();
    // The rule's position among its scope's rules, from 1, as `r8rules()`
    // indexes it. spec: R8/class-system#positions
    let rule_index: Vec<Option<i32>> = errors
        .iter()
        .map(|e| e.rule_index.and_then(|i| i32::try_from(i + 1).ok()))
        .collect();
    let message: Vec<String> = errors
        .iter()
        .map(|e| match &e.problem {
            Some(p) => p.sentence(
                &e.segments,
                e.found.as_ref(),
                e.suggestion.as_deref(),
                &RSyntax,
            ),
            None => e.message.clone(),
        })
        .collect();
    // The sentence under the neutral syntax, which the JSON form of a record
    // holds.
    let neutral: Vec<String> = errors
        .iter()
        .map(|e| match &e.problem {
            Some(p) => p.sentence(
                &e.segments,
                e.found.as_ref(),
                e.suggestion.as_deref(),
                &rtemis_r8::problem::Neutral,
            ),
            None => e.message.clone(),
        })
        .collect();
    let where_: Vec<String> = errors.iter().map(|e| r_path(&e.segments)).collect();
    let suggestion: Vec<Option<String>> = errors.iter().map(|e| e.suggestion.clone()).collect();
    // The levels of a factor type, all of them, as R writes a character vector,
    // for the suggestion of `factor(x, levels = )`.
    let levels: Vec<Option<String>> = errors
        .iter()
        .map(|e| match &e.problem {
            Some(rtemis_r8::problem::Problem::Levels { levels, total, .. })
                if levels.len() == *total =>
            {
                let items: Vec<String> = levels
                    .iter()
                    .map(|l| rtemis_r8::problem::Syntax::lit(&RSyntax, l))
                    .collect();
                Some(format!("c({})", items.join(", ")))
            }
            _ => None,
        })
        .collect();
    // What a removal of attributes removes, and the suggestion of R's own
    // expression for it, separated by U+001F; none where removing them
    // changes the values.
    let removal: Vec<Option<String>> = errors
        .iter()
        .map(|e| match &e.problem {
            Some(rtemis_r8::problem::Problem::Attributes(found)) if found.removable => {
                let (what, text) = removal(&found.attributes);
                Some(format!("{what}\u{1f}{text}"))
            }
            _ => None,
        })
        .collect();
    let diagnosis = List::from_values(
        errors
            .iter()
            .map(|e| e.diagnosis.as_deref().map_or(Robj::from(()), diagnosis_r)),
    );
    // Each problem as a message groups it (`rtemis_r8::diagnostic::problems`).
    let items: Vec<rtemis_r8::diagnostic::problems::Item> = errors
        .iter()
        .map(|e| rtemis_r8::diagnostic::problems::Item::of(e, &RSyntax))
        .collect();
    let item_text = |f: &dyn Fn(&rtemis_r8::diagnostic::problems::Item) -> Option<String>| {
        Robj::from(items.iter().map(f).collect::<Vec<Option<String>>>())
    };
    // The counts of an `error_limit` item, doubles, which hold a count past
    // R's integers.
    let item_count = |f: &dyn Fn(&rtemis_r8::diagnostic::problems::Item) -> Option<u64>| {
        let counts: Vec<Option<f64>> = items.iter().map(|i| f(i).map(|n| n as f64)).collect();
        Robj::from(counts)
    };
    List::from_names_and_values(
        [
            "code",
            "path",
            "rule",
            "rule_index",
            "message",
            "neutral_message",
            "where",
            "suggestion",
            "diagnosis",
            "subject",
            "place",
            "row",
            "element",
            "column",
            "expected",
            "received",
            "nearest",
            "rename",
            "note",
            "reads",
            "levels",
            "removal",
            "fix",
            "problems_total",
            "problems_listed",
        ],
        [
            Robj::from(code),
            Robj::from(path),
            Robj::from(rule),
            Robj::from(rule_index),
            Robj::from(message),
            Robj::from(neutral),
            Robj::from(where_),
            Robj::from(suggestion),
            Robj::from(diagnosis),
            item_text(&|i| Some(i.subject.clone())),
            item_text(&|i| i.place.clone()),
            Robj::from(items.iter().map(|i| i.row).collect::<Vec<bool>>()),
            Robj::from(items.iter().map(|i| i.element).collect::<Vec<bool>>()),
            Robj::from(items.iter().map(|i| i.column).collect::<Vec<bool>>()),
            item_text(&|i| Some(i.expected.clone())),
            item_text(&|i| i.received.clone()),
            item_text(&|i| i.nearest.clone()),
            Robj::from(items.iter().map(|i| i.rename).collect::<Vec<bool>>()),
            item_text(&|i| i.note.clone()),
            // The names that a rule reads, separated by U+001F.
            item_text(&|i| (!i.reads.is_empty()).then(|| i.reads.join("\u{1f}"))),
            Robj::from(levels),
            Robj::from(removal),
            item_text(&|i| i.fix.clone()),
            item_count(&|i| i.problems_total),
            item_count(&|i| i.problems_listed),
        ],
    )
    .unwrap_or_default()
}

/// What a removal of the attributes `found` removes, and the suggestion of
/// R's expression for it: `unname(x)` for names, `rownames(x) <- NULL` for a
/// data frame's row names, `dimnames(x) <- NULL` for a `dgCMatrix`'s
/// `Dimnames`, `names(dimnames(x)) <- NULL` for the names of a matrix's
/// `dimnames`, and `attr()` or `attributes()` for the others.
/// spec: R8/class-system#validation
fn removal(found: &[rtemis_r8::access::HostAttribute]) -> (&'static str, String) {
    let named: Vec<&str> = found
        .iter()
        .filter(|a| a.of.is_none())
        .map(|a| a.name.as_str())
        .collect();
    let of_dimnames = found.iter().any(|a| a.of.is_some());
    let with = |what: &'static str, e: String| (what, format!("remove the {what} with `{e}`"));
    match (named.as_slice(), of_dimnames) {
        ([], _) => with("names of the dimnames", "names(dimnames(x)) <- NULL".into()),
        (["names"], false) => with("names", "unname(x)".into()),
        (["row.names"], false) => with("row names", "rownames(x) <- NULL".into()),
        (["Dimnames"], false) => with("dimnames", "dimnames(x) <- NULL".into()),
        ([n], false) => with("attribute", format!("attr(x, {}) <- NULL", r_string(n))),
        (names, nested) => {
            let quoted: Vec<String> = names.iter().map(|n| r_string(n)).collect();
            let all = format!("attributes(x)[c({})] <- NULL", quoted.join(", "));
            if nested {
                (
                    "attributes",
                    format!("remove the attributes with `{all}` and `names(dimnames(x)) <- NULL`"),
                )
            } else {
                with("attributes", all)
            }
        }
    }
}

/// The line of a value of a diagnosis at `path`, as R writes it: `lo = 2`,
/// `length(values) = 14`, `dim(m) = 3 x 4`; `None` for a value not shown.
pub(crate) fn shown_text(s: &rtemis_r8::rules::Shown, path: &str) -> Option<String> {
    use rtemis_r8::rules::Shown;
    match s {
        Shown::Length(n) => Some(format!("length({path}) = {n}")),
        Shown::Dim(d) => Some(format!(
            "dim({path}) = {}",
            d.iter().map(u64::to_string).collect::<Vec<_>>().join(" x ")
        )),
        _ => shown_value(s).map(|v| format!("{path} = {v}")),
    }
}

/// A diagnosis as an R list: `invariant` and `when`, the rule's expressions
/// as the lists `rule()` builds; `fields`, one line per field read
/// (`lo = 2`, `length(values) = 14`); `operands`, the computed operands'
/// values, named by their JSON Pointers into the invariant; and `element`,
/// the line of `.x`, or `NULL`.
fn diagnosis_r(d: &rtemis_r8::rules::Diagnosis) -> Robj {
    let logic = |l: &Option<rtemis_r8::ir::Logic>| {
        l.as_ref()
            .and_then(|l| crate::irser::to_r(l).ok())
            .unwrap_or_else(|| Robj::from(()))
    };
    let fields: Vec<String> = d
        .fields
        .iter()
        .filter_map(|(p, s)| shown_text(s, &r_path(p)))
        .collect();
    // An operand that a value does not show, such as the levels of a factor,
    // which `shown_value()` writes as a length, is left out.
    let shown: Vec<(&str, String)> = d
        .operands
        .iter()
        .filter_map(|(p, s)| shown_value(s).map(|v| (p.as_str(), v)))
        .collect();
    let mut operands = Robj::from(shown.iter().map(|(_, v)| v.as_str()).collect::<Vec<_>>());
    let _ = operands.set_names(shown.iter().map(|(p, _)| *p).collect::<Vec<_>>());
    let element = d
        .element
        .as_ref()
        .and_then(|s| shown_text(s, ".x"))
        .map_or(Robj::from(()), Robj::from);
    list!(
        invariant = logic(&d.invariant),
        when = logic(&d.when),
        fields = fields,
        operands = operands,
        element = element
    )
    .into()
}

/// The identity of an R8 value: the canonical text of its normalized form,
/// its content hash, and the paths of its host-only fields that hold a
/// value, written from the R objects in place.
///
/// @param x An R8 value.
/// @return List: `canonical`, `hash`, and `host_only`, or `errors`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_identity(x: Robj) -> Result<List> {
    crate::interrupt::interruptible(unsafe { x.get() }, || {
        let xs = unsafe { x.get() };
        let (q, docs) = value_type(xs)?;
        let lookup: &dyn TypeLookup = &*docs;
        let v = crate::rview::RView::Whole(xs);
        let errors = crate::construct::with_cache(|cache| {
            crate::checks::validate_access(v, &q, lookup, cache)
        });
        if !errors.is_empty() {
            return Ok(list!(errors = errors_list(&errors)));
        }
        let canonical = rtemis_r8::canonical::canonical_access(v, &q, lookup);
        let hash = value_hash(v, &q, lookup, 1);
        let host_only = rtemis_r8::canonical::host_only_paths(&q, v, lookup);
        Ok(list!(
            canonical = canonical,
            hash = hash,
            host_only = host_only
        ))
    })
}

/// The content hash of the valid value `v` of the registered type `q`, its
/// runs digested on `threads` threads, with the declaration hashes that the
/// registry keeps. spec: R8/class-system#content-hash
fn value_hash(
    v: crate::rview::RView<'_>,
    q: &QualifiedName,
    lookup: &dyn TypeLookup,
    threads: i32,
) -> String {
    let declaration = |t: &QualifiedName| crate::construct::registry_declaration_hash(t, lookup);
    let options = rtemis_r8::hash::HashOptions {
        threads: usize::try_from(threads).unwrap_or(1).max(1),
        declaration_hash: Some(&declaration),
        host_only: &[],
    };
    rtemis_r8::hash::content_hash(v, q, lookup, &options)
}

/// The content hash of an R8 value, streamed from the R objects in place.
///
/// @param x An R8 value.
/// @param n_threads Integer [1, Inf): The threads that digest the blocks of
///   its runs.
/// @return Character: The hash, or `list(errors = <problems>)`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_hash(x: Robj, n_threads: i32) -> Result<Robj> {
    crate::interrupt::interruptible(unsafe { x.get() }, || {
        let xs = unsafe { x.get() };
        let (q, docs) = value_type(xs)?;
        let lookup: &dyn TypeLookup = &*docs;
        let v = crate::rview::RView::Whole(xs);
        let errors = crate::construct::with_cache(|cache| {
            crate::checks::validate_access(v, &q, lookup, cache)
        });
        if !errors.is_empty() {
            return Ok(list!(errors = errors_list(&errors)).into());
        }
        Ok(value_hash(v, &q, lookup, n_threads).into())
    })
}

/// Whether two R8 values of one type are equal: the same normalized form,
/// and identical host-only fields, compared in place.
///
/// @param x,y R8 values.
/// @return Logical: One value; `list(message = )` when a value, or one that it
///   holds, is of another declaration than the registered one, and
///   `list(stale = )`, the parent, for a stale type.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_values_equal(x: Robj, y: Robj) -> Result<Robj> {
    crate::interrupt::interruptible(unsafe { x.get() }, || {
        let (xs, ys) = unsafe { (x.get(), y.get()) };
        let (q, docs) = value_type(xs)?;
        if crate::value::type_name(ys).as_deref() != Some(&q.to_string()) {
            return Ok(false.into());
        }
        if let Some(o) = crate::value::other(xs).or_else(|| crate::value::other(ys)) {
            return Ok(list!(message = o.message(&RSyntax)).into());
        }
        let lookup: &dyn TypeLookup = &*docs;
        if lookup.is_stale(&q) {
            let parent = lookup.ancestors(&q).first().map(|p| p.to_string());
            return Ok(list!(stale = parent.unwrap_or_default()).into());
        }
        let (eq, met) = crate::value::meeting(|| {
            rtemis_r8::equal::equal_access(
                &q,
                crate::rview::RView::Whole(xs),
                crate::rview::RView::Whole(ys),
                lookup,
            )
        });
        if let Some(o) = met.and_then(crate::value::other) {
            return Ok(list!(message = o.message(&RSyntax)).into());
        }
        Ok(eq.into())
    })
}

/// The qualified type of an R8 value, with the registry's documents and their
/// compiled types.
fn value_type(x: SEXP) -> Result<(QualifiedName, std::sync::Arc<rtemis_r8::compiled::Snapshot>)> {
    let type_name = crate::value::type_name(x).ok_or_else(|| fail("not an R8 value"))?;
    let q = QualifiedName::parse(&type_name).map_err(|e| fail(e.to_string()))?;
    let docs = registry().snapshot();
    Ok((q, docs))
}

/// Writes an R8 value as a document, from the R objects in place.
///
/// @param x An R8 value.
/// @param declarations Logical: The document holds the declarations.
/// @return List: `list(json = <text>)` or `list(errors = <problems>)`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_to_document(x: Robj, declarations: bool) -> Result<List> {
    crate::interrupt::interruptible(unsafe { x.get() }, || {
        let xs = unsafe { x.get() };
        let (q, docs) = value_type(xs)?;
        let lookup: &dyn TypeLookup = &*docs;
        let v = crate::rview::RView::Whole(xs);
        let errors = crate::construct::with_cache(|cache| {
            crate::checks::validate_access(v, &q, lookup, cache)
        });
        if !errors.is_empty() {
            return Ok(list!(errors = errors_list(&errors)));
        }
        let hash = |q: &QualifiedName| crate::construct::registry_value_hash(q, lookup);
        let json = rtemis_r8::canonical::document_with(v, &q, lookup, declarations, &hash);
        if json.len() > i32::MAX as usize {
            return Err(fail(format!(
                "the document takes {}, and R holds at most 2 GiB in one string; write the value with r8write_rds()",
                rtemis_r8::text::format_size(json.len() as u64)
            )));
        }
        Ok(list!(json = json))
    })
}

/// Reads a document of a type into an R8 value.
///
/// @param text Character: The document.
/// @param type_name Character: The qualified type name.
/// @param any Logical: A document of other declarations than the registered ones
///   is read as one of these.
/// @return List: `list(value = <R8 value>)` or `list(errors = <problems>)`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_from_document(
    text: crate::utf8::Utf8,
    type_name: crate::utf8::Utf8,
    any: bool,
) -> Result<List> {
    crate::interrupt::interruptible_if(text.len() > 1 << 20, || {
        let text: &str = &text;
        let type_name: &str = &type_name;
        let q = QualifiedName::parse(type_name).map_err(|e| fail(e.to_string()))?;
        let docs = crate::declare::snapshot()?;
        // The value as a compact tree, which holds a run of numbers in 8 B an
        // item; the conversion to R and a codec's reader read it in place.
        let hash = |q: &QualifiedName| crate::construct::registry_value_hash(q, &*docs);
        let options = rtemis_r8::canonical::ReadOptions {
            any_declaration: any,
            hash: &hash,
        };
        let tree = match crate::construct::with_cache(|cache| {
            rtemis_r8::canonical::read_tree_with(text, &q, &*docs, cache, options)
        }) {
            Ok(t) => t,
            Err(errors) => return Ok(list!(errors = errors_list(&errors))),
        };
        let v = rtemis_r8::tree::TreeRef::new(&tree);
        let lookup: &dyn TypeLookup = &*docs;
        // A Rust-stored struct or enum: the codec builds the state from the
        // read value through `from_reader`; the state's variant is checked against
        // the document's, and the codec receives no JSON text.
        let codec = crate::exports::codec(type_name).map_err(|e| fail(e.render(&RSyntax)))?;
        if let (Some(def), Some(vt)) = (lookup.find(&q), codec) {
            let values = Values { lookup };
            let lent = rtemis_r8::reader::TreeReader::new(&values);
            let reader = lent.table();
            let state =
                crate::rust_stored::from_reader(vt, &reader, rtemis_r8::reader::node(&tree))
                    .map_err(fail)?;
            let variant = crate::rust_stored::state_variant(vt, state);
            let drop_state = || {
                if let Some(d) = unsafe { (*vt).drop } {
                    unsafe { d(state) };
                }
            };
            if let TypeDef::Enum(e) = def {
                let read = match &tree {
                    rtemis_r8::tree::Tree::Str(s) => Some(&**s),
                    other => match other.get(e.tag.as_str()) {
                        Some(rtemis_r8::tree::Tree::Str(s)) => Some(&**s),
                        _ => None,
                    },
                };
                if read != variant.as_deref() {
                    drop_state();
                    return Err(fail(format!(
                        "the codec of `{q}` read the variant `{}` from a document of the variant `{}` [codec_variant]",
                        variant.unwrap_or_default(),
                        read.unwrap_or_default()
                    )));
                }
            }
            let Ok(id) = crate::value::identity(&q, variant.as_deref(), lookup) else {
                drop_state();
                return Err(fail(format!(
                    "the codec of `{q}` built a state of the undeclared variant `{}` [codec_variant]",
                    variant.unwrap_or_default()
                )));
            };
            let value = unsafe { Robj::from_sexp(crate::rust_stored::wrap(vt, state, id)) };
            return Ok(list!(value = value));
        }
        Ok(list!(
            value = Decoder { lookup: &*docs }.named_type(v, &q, None)?
        ))
    })
}

/// Resolves a struct value: given its fields, with context fields filled by
/// the caller, evaluates each absent computed field in dependency order over
/// the R objects in place, then constructs the value in place. The changes
/// that the fields' stored forms make are the call's message, which the caller
/// raises (`crate::conversion`).
///
/// @param fields List: The fields, by name.
/// @param type_name Character: The qualified struct name.
/// @return List: `list(value = <R8 value>)` or `list(errors = <problems>)`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_resolve_value(fields: Robj, type_name: crate::utf8::Utf8) -> Result<List> {
    crate::interrupt::interruptible(unsafe { fields.get() }, || {
        let type_name: &str = &type_name;
        use extendr_ffi::{
            R_xlen_t, Rf_allocVector, Rf_protect, Rf_unprotect, SET_VECTOR_ELT, SEXPTYPE,
            VECTOR_ELT,
        };
        use rtemis_r8::ir::Resolve;
        let q = QualifiedName::parse(type_name).map_err(|e| fail(e.to_string()))?;
        let docs = registry().snapshot();
        let lookup: &dyn TypeLookup = &*docs;
        let Some(TypeDef::Struct(def)) = lookup.find(&q) else {
            return Err(fail(format!("`{type_name}` is not a registered struct")));
        };
        // A working copy of the fields list, which the computed values fill.
        let fs = unsafe { fields.get() };
        let n = crate::rview::xlen(fs);
        let work = unsafe {
            let w = Rf_protect(Rf_allocVector(SEXPTYPE::VECSXP, n as R_xlen_t));
            for i in 0..n {
                SET_VECTOR_ELT(w, i as R_xlen_t, VECTOR_ELT(fs, i as R_xlen_t));
            }
            let r = Robj::from_sexp(w);
            Rf_unprotect(1);
            r
        };
        let ws = unsafe { work.get() };
        unsafe {
            extendr_ffi::Rf_setAttrib(
                ws,
                crate::rview::sym_names(),
                crate::rview::attr(fs, crate::rview::sym_names()),
            );
        }
        let names: Vec<String> =
            crate::rview::strings(crate::rview::attr(fs, crate::rview::sym_names()))
                .into_iter()
                .map(|k| k.map(|s| s.into_owned()).unwrap_or_default())
                .collect();
        let computed = |f: &FieldDef| match &f.resolve {
            Some(Resolve::Computed { expr }) => Some(expr.clone()),
            _ => None,
        };
        let mut pending: Vec<&FieldDef> = def
            .fields
            .iter()
            .filter(|f| computed(f).is_some())
            .filter(|f| {
                crate::rview::list_member(ws, f.name.as_str()).is_none_or(|x| {
                    rtemis_r8::access::absent_at(crate::rview::RView::Whole(x), &f.ty)
                })
            })
            .collect();
        let mut errors = Vec::new();
        let mut kept: Vec<Robj> = Vec::new();
        while !pending.is_empty() {
            let pending_names: Vec<String> = pending.iter().map(|f| f.name.to_string()).collect();
            // A field is ready when no field it reads is still pending.
            let ready = pending.iter().position(|f| {
                computed(f).is_some_and(|expr| {
                    rtemis_r8::rules::reads(&expr)
                        .iter()
                        .all(|r| !pending_names.contains(r) || r == f.name.as_str())
                })
            });
            let Some(k) = ready else { break };
            let f = pending.remove(k);
            let Some(expr) = computed(f) else { continue };
            let at = format!("/{}", esc(f.name.as_str()));
            match rtemis_r8::rules::evaluate_computed_access(
            &expr,
            &def.fields,
            lookup,
            f,
            crate::rview::RView::Draft(ws, "", None),
        ) {
            Ok(Some(x)) => {
                let r = match x {
                    rtemis_r8::rules::Computed::Scalar(x) => {
                        crate::construct::scalar_to_r(&x, &f.ty)?
                    }
                    rtemis_r8::rules::Computed::Value(v) => v.robj()?,
                };
                match names.iter().position(|k| k == f.name.as_str()) {
                    Some(i) => unsafe {
                        SET_VECTOR_ELT(ws, i as R_xlen_t, r.get());
                    },
                    None => {
                        errors.push(ValueError {
                            code: "computed_error",
                            path: at,
                            rule: None,
                            rule_index: None,
                            message: format!("the fields list has no member `{}`", f.name),
                            diagnosis: None,
                            ..Default::default()
                        });
                        continue;
                    }
                }
                kept.push(r);
            }
            Ok(None) => errors.push(ValueError {
                code: "computed_absent",
                path: at,
                rule: None,
                rule_index: None,
                message: format!(
                    "computed field `{}` reads a field that is absent; resolve that field first",
                    f.name
                ),
                diagnosis: None,
                ..Default::default()
            }),
            Err(e) => errors.push(ValueError {
                code: "computed_error",
                path: at,
                rule: None,
                rule_index: None,
                message: e,
                diagnosis: None,
                ..Default::default()
            }),
        }
        }
        if !errors.is_empty() {
            return Ok(list!(errors = errors_list(&errors)));
        }
        let checked = crate::construct::with_cache(|cache| {
            crate::checks::check_access(
                crate::rview::RView::Draft(ws, "", None),
                &q,
                lookup,
                cache,
                Default::default(),
            )
        });
        if !checked.errors.is_empty() {
            return Ok(list!(errors = errors_list(&checked.errors)));
        }
        let value = crate::construct::assemble(ws, &q, "", lookup)?;
        drop(kept);
        crate::conversion::note(
            crate::conversion::given_values_of_type(type_name, ""),
            checked.changes,
        );
        Ok(list!(value = value))
    })
}

/// Validates an R object against a field type, in place.
///
/// @param x Object.
/// @param columns List: The columns of a table by name, held against a type of
///   tables, or `NULL`.
/// @param type An R8 field type or type object.
/// @param name Character: The object, as a problem names it.
/// @return `NULL`, or `list(errors = <problems>)`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_check_object(x: Robj, columns: Robj, r#type: Robj, name: crate::utf8::Utf8) -> Result<Robj> {
    let xs = unsafe { x.get() };
    let columns = unsafe { columns.get() };
    let ty =
        crate::fieldtype::field_type(unsafe { r#type.get() }).map_err(|e| fail(e.to_string()))?;
    crate::interrupt::interruptible(xs, || {
        let docs = registry().snapshot();
        let lookup: &dyn TypeLookup = &*docs;
        let mut errors = crate::construct::with_cache(|cache| {
            use crate::checks::{validate_access, validate_field_access};
            if crate::rview::is_null(columns) {
                // spec: R8/class-system#values-in-r
                if let FieldType::Named { name } = &ty {
                    let found = crate::rview::value_attributes(xs);
                    if !found.attributes.is_empty() {
                        return vec![rtemis_r8::validate::value_attributes_error(
                            found,
                            name.clone(),
                        )];
                    }
                }
                let v = crate::rview::RView::Whole(xs);
                return validate_field_access(v, &ty, lookup, cache);
            }
            let v = crate::rview::RView::Draft(columns, "", None);
            match &ty {
                FieldType::Named { name } => validate_access(v, name, lookup, cache),
                ty => validate_field_access(v, ty, lookup, cache),
            }
        });
        errors.extend(crate::table::unit_problems(xs, &ty, lookup));
        for e in &mut errors {
            e.path = format!("/{}{}", esc(&name), e.path);
            e.segments
                .insert(0, rtemis_r8::problem::Segment::Field(name.to_string()));
            if let Some(p) = &e.problem {
                e.message = p.sentence(
                    &e.segments,
                    e.found.as_ref(),
                    e.suggestion.as_deref(),
                    &rtemis_r8::problem::Neutral,
                );
            }
        }
        if errors.is_empty() {
            Ok(().into())
        } else {
            Ok(list!(errors = errors_list(&errors)).into())
        }
    })
}

/// Validates an R8 value in place.
///
/// @param x An R8 value.
/// @return `NULL`, or `list(errors = <problems>)`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_check(x: Robj) -> Result<Robj> {
    crate::interrupt::interruptible(unsafe { x.get() }, || {
        let xs = unsafe { x.get() };
        let (q, docs) = value_type(xs)?;
        let lookup: &dyn TypeLookup = &*docs;
        // A value that carries attributes or the S4 bit beyond those of R8's
        // values is refused, as every function that builds a new value from
        // it refuses it. spec: R8/class-system#values-in-r
        let found = crate::rview::value_attributes(xs);
        if !found.attributes.is_empty() {
            let e = rtemis_r8::validate::value_attributes_error(found, q);
            return Ok(list!(errors = errors_list(&[e])).into());
        }
        let errors = crate::construct::with_cache(|cache| {
            crate::checks::validate_access(crate::rview::RView::Whole(xs), &q, lookup, cache)
        });
        if errors.is_empty() {
            Ok(().into())
        } else {
            Ok(list!(errors = errors_list(&errors)).into())
        }
    })
}

extendr_module! {
    mod values;
    fn r8_resolve_value;
    fn r8_value_identity;
    fn r8_values_equal;
    fn r8_value_hash;
    fn r8_value_check;
    fn r8_check_object;
    fn r8_value_to_document;
    fn r8_value_from_document;
}
