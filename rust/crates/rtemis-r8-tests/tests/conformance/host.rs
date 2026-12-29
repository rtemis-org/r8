//! A value in a host's form, for the cases of the operation `conform`
//! (`conformance/README.md`, "Host forms"): the input's tags read as the facts
//! that a host's form reports through the value-access trait, over the
//! document that remains when the tags are removed.
//!
//! [`Host::read`] removes the tags, keeps the facts of each tagged node by the
//! node's place in the remaining document, and [`HostJson`] reads that
//! document as [`Json`] does, reporting the facts of each node it reaches. A
//! value of an integer, date, date-time, factor, or map type that carries no
//! tag is refused as `untagged`, so that every case states the form of each
//! value whose storage a host decides; texts of `$character`, the host's
//! vector of texts, read as the labels of a factor of declared levels.

use std::borrow::Cow;
use std::collections::{BTreeSet, HashMap};

use rtemis_r8::access::{
    Access, Codes, Dense, Factor, Form, HostAttribute, HostAttributes, HostTable, HostZone, Json,
    JsonOf, MISSING_CODE, Names, Read, SemiNode, Sparse, Storage, Table, TableMeta, Unnamed,
    micros_nearest, micros_of_seconds, zone_in_value,
};
use rtemis_r8::ir::{Column, EnumDef, FieldType};
use rtemis_r8::metadata::{ColumnKind, TableMetadata};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::{Problem, ValueKind};
use rtemis_r8::rules::{Shown, TypeLookup};
use serde_json::{Map, Value};

/// The facts of one node of the document, from the tags that held it.
#[derive(Debug, Default)]
struct Facts {
    /// How the node holds its numbers, dates, date-times, or map values.
    storage: Option<Storage>,
    /// A number of `$integer` or `$double`.
    number: bool,
    /// A `"NaN"` of `$double`.
    nan: bool,
    /// A date of `$date`, in days.
    day: Option<i64>,
    /// A date-time of `$datetime`, in seconds.
    instant: Option<f64>,
    /// A civil date-time of `$civil`, in microseconds.
    civil: Option<f64>,
    /// The zone that a `$datetime` states: `Some(None)` for an unset zone.
    zone: Option<Option<String>>,
    /// The levels, the codes, and the ordered flag of a `$factor`.
    factor: Option<(Vec<String>, Vec<i32>, bool)>,
    /// Texts of `$character`, held as the host's vector of texts.
    texts: bool,
    /// A map of `$map`, whose names have the form's order.
    map: bool,
    /// The attributes of `$attributes`.
    attributes: Option<HostAttributes>,
    /// The table form of `$table`.
    table: Option<HostTable>,
    /// R's logical `NA` of `$na`: one missing value, or a vector of them, of
    /// no type of its own.
    untyped_missing: bool,
}

impl Facts {
    fn merge(&mut self, o: Facts) {
        self.storage = self.storage.or(o.storage);
        self.number |= o.number;
        self.nan |= o.nan;
        self.day = self.day.or(o.day);
        self.instant = self.instant.or(o.instant);
        self.civil = self.civil.or(o.civil);
        if o.zone.is_some() {
            self.zone = o.zone;
        }
        if o.factor.is_some() {
            self.factor = o.factor;
        }
        self.texts |= o.texts;
        self.map |= o.map;
        if o.attributes.is_some() {
            self.attributes = o.attributes;
        }
        if o.table.is_some() {
            self.table = o.table;
        }
        self.untyped_missing |= o.untyped_missing;
    }
}

/// A case's input: the document without its tags, and the facts of its
/// nodes by address.
pub struct Host {
    plain: Box<Value>,
    facts: HashMap<usize, Facts>,
}

impl Host {
    /// Reads `input`, a value in a host's form; an error names a tag that
    /// does not read.
    pub fn read(input: &Value) -> Result<Host, String> {
        let mut found = Vec::new();
        let plain = Box::new(strip(input, "", &mut found)?);
        let mut facts: HashMap<usize, Facts> = HashMap::new();
        for (at, f) in found {
            let node = plain
                .pointer(&at)
                .ok_or_else(|| format!("no node at {at}"))?;
            facts.entry(address(node)).or_default().merge(f);
        }
        Ok(Host { plain, facts })
    }

    /// A handle to the value.
    pub fn root(&self) -> HostJson<'_> {
        HostJson {
            j: Json::new(&self.plain),
            host: self,
        }
    }
}

/// The members of a document that hold whole numbers or declarations, and no
/// tag.
const PLAIN: [&str; 7] = [
    "shape", "indptr", "indices", "$length", "$columns", "$facts", "$rules",
];

/// The facts of a host's form that the tags of `input` state, which a case
/// lists in `requires` (`conformance/README.md`, "Host forms"); and apart,
/// the facts that a case may list beside them: `storage` of a `$map`, which
/// a case lists where the map's storage differs from that of its stored form,
/// which depends on the type.
pub fn stated_facts(input: &Value) -> (BTreeSet<&'static str>, BTreeSet<&'static str>) {
    let (mut stated, mut possible) = (BTreeSet::new(), BTreeSet::new());
    facts_of(input, &mut stated, &mut possible);
    (stated, possible)
}

fn facts_of(v: &Value, stated: &mut BTreeSet<&'static str>, possible: &mut BTreeSet<&'static str>) {
    let numbers = |x: &Value| -> Vec<f64> {
        match x {
            Value::Array(a) => a.iter().filter_map(Value::as_f64).collect(),
            x => x.as_f64().into_iter().collect(),
        }
    };
    let integers = |body: &Value| body.get("storage").and_then(Value::as_str) == Some("integers");
    match v {
        Value::Array(a) => a.iter().for_each(|x| facts_of(x, stated, possible)),
        Value::Object(m) if m.len() == 1 => {
            let (tag, body) = m.iter().next().unwrap();
            match tag.as_str() {
                "$integer" | "$double" | "$character" => {
                    stated.insert("storage");
                }
                "$date" => {
                    if integers(body) {
                        stated.insert("storage");
                    }
                }
                "$datetime" => {
                    stated.insert("zone");
                    if integers(body) {
                        stated.insert("storage");
                    }
                    if numbers(&body["seconds"])
                        .into_iter()
                        .any(|s| micros_of_seconds(s).is_none())
                    {
                        stated.insert("sub_microsecond");
                    }
                }
                "$civil" => {
                    if numbers(&body["micros"])
                        .into_iter()
                        .any(|m| m.fract() != 0.0)
                    {
                        stated.insert("sub_microsecond");
                    }
                }
                "$na" => {
                    stated.insert("untyped_missing");
                }
                "$factor" => {
                    stated.insert("factor_levels");
                }
                "$map" => {
                    stated.insert("name_order");
                    possible.insert("storage");
                    for e in body["entries"].as_array().into_iter().flatten() {
                        facts_of(&e[1], stated, possible);
                    }
                }
                "$attributes" => {
                    stated.insert("attributes");
                    facts_of(&body["value"], stated, possible);
                }
                "$table" => {
                    stated.insert("table_form");
                    facts_of(&body["value"], stated, possible);
                }
                k if !PLAIN.contains(&k) => facts_of(body, stated, possible),
                _ => {}
            }
        }
        Value::Object(m) => {
            for (k, x) in m {
                if !PLAIN.contains(&k.as_str()) {
                    facts_of(x, stated, possible);
                }
            }
        }
        _ => {}
    }
}

fn address(v: &Value) -> usize {
    v as *const Value as usize
}

fn esc(k: &str) -> String {
    k.replace('~', "~0").replace('/', "~1")
}

fn storage_of(body: &Value, default: Storage) -> Result<Storage, String> {
    match body.get("storage").and_then(Value::as_str) {
        None => Ok(default),
        Some("integers") => Ok(Storage::Integers),
        Some("doubles") => Ok(Storage::Doubles),
        Some("atomic") => Ok(Storage::Atomic),
        Some("list") => Ok(Storage::List),
        Some(s) => Err(format!("`{s}` is no storage")),
    }
}

/// The facts of a number, or of each number of an array, at `at`, from `f`.
fn each_number(
    x: &Value,
    at: &str,
    out: &mut Vec<(String, Facts)>,
    f: impl Fn(f64) -> Facts,
) -> Result<(), String> {
    let one = |v: &Value, at: String, out: &mut Vec<(String, Facts)>| -> Result<(), String> {
        match v {
            Value::Null => Ok(()),
            Value::Number(n) => {
                out.push((at, f(n.as_f64().unwrap_or(f64::NAN))));
                Ok(())
            }
            Value::String(s) if s == "NaN" => {
                out.push((at, f(f64::NAN)));
                Ok(())
            }
            _ => Err(format!("{at}: a number or null")),
        }
    };
    match x {
        Value::Array(a) => {
            for (i, v) in a.iter().enumerate() {
                one(v, format!("{at}/{i}"), out)?;
            }
            Ok(())
        }
        v => one(v, at.to_string(), out),
    }
}

/// The document of `v` at `at` without its tags; the facts of each tagged
/// node go to `out` by the node's JSON Pointer.
fn strip(v: &Value, at: &str, out: &mut Vec<(String, Facts)>) -> Result<Value, String> {
    let tagged = v
        .as_object()
        .filter(|m| m.len() == 1)
        .and_then(|m| m.iter().next())
        .filter(|(k, _)| {
            matches!(
                k.as_str(),
                "$integer"
                    | "$double"
                    | "$date"
                    | "$datetime"
                    | "$civil"
                    | "$na"
                    | "$factor"
                    | "$character"
                    | "$map"
                    | "$attributes"
                    | "$table"
            )
        });
    let Some((tag, body)) = tagged else {
        return match v {
            Value::Array(a) => a
                .iter()
                .enumerate()
                .map(|(i, x)| strip(x, &format!("{at}/{i}"), out))
                .collect::<Result<Vec<_>, _>>()
                .map(Value::Array),
            Value::Object(m) => {
                let mut o = Map::new();
                for (k, x) in m {
                    o.insert(k.clone(), strip(x, &format!("{at}/{}", esc(k)), out)?);
                }
                Ok(Value::Object(o))
            }
            other => Ok(other.clone()),
        };
    };
    match tag.as_str() {
        "$integer" | "$double" => {
            let storage = if tag == "$integer" {
                Storage::Integers
            } else {
                Storage::Doubles
            };
            each_number(body, at, out, |x| Facts {
                number: true,
                nan: x.is_nan(),
                ..Facts::default()
            })?;
            out.push((
                at.to_string(),
                Facts {
                    storage: Some(storage),
                    ..Facts::default()
                },
            ));
            Ok(body.clone())
        }
        "$date" => {
            let days = &body["days"];
            each_number(days, at, out, |d| Facts {
                day: Some(d as i64),
                ..Facts::default()
            })?;
            out.push((
                at.to_string(),
                Facts {
                    storage: Some(storage_of(body, Storage::Doubles)?),
                    ..Facts::default()
                },
            ));
            Ok(days.clone())
        }
        "$civil" => {
            let micros = &body["micros"];
            each_number(micros, at, out, |m| Facts {
                civil: Some(m),
                ..Facts::default()
            })?;
            Ok(micros.clone())
        }
        "$na" => {
            let missing = match body {
                Value::Null => true,
                Value::Array(a) => a.iter().all(Value::is_null),
                _ => false,
            };
            if !missing {
                return Err(format!("{at}: `$na` is null or an array of null"));
            }
            out.push((
                at.to_string(),
                Facts {
                    untyped_missing: true,
                    ..Facts::default()
                },
            ));
            Ok(body.clone())
        }
        "$datetime" => {
            let seconds = &body["seconds"];
            each_number(seconds, at, out, |s| Facts {
                instant: Some(s),
                ..Facts::default()
            })?;
            let zone = match &body["zone"] {
                Value::Null => None,
                Value::String(z) => Some(z.clone()),
                _ => return Err(format!("{at}: a zone is a name or null")),
            };
            out.push((
                at.to_string(),
                Facts {
                    storage: Some(storage_of(body, Storage::Doubles)?),
                    zone: Some(zone),
                    ..Facts::default()
                },
            ));
            Ok(seconds.clone())
        }
        "$factor" => {
            let levels: Vec<String> = body["levels"]
                .as_array()
                .ok_or_else(|| format!("{at}: `levels` is an array"))?
                .iter()
                .map(|l| l.as_str().map(str::to_string))
                .collect::<Option<_>>()
                .ok_or_else(|| format!("{at}: each level is a string"))?;
            let codes: Vec<i32> = body["codes"]
                .as_array()
                .ok_or_else(|| format!("{at}: `codes` is an array"))?
                .iter()
                .map(|c| match c {
                    Value::Null => Some(MISSING_CODE),
                    c => c.as_i64().map(|c| c as i32),
                })
                .collect::<Option<_>>()
                .ok_or_else(|| format!("{at}: each code is an integer or null"))?;
            let ordered = body
                .get("ordered")
                .and_then(Value::as_bool)
                .unwrap_or(false);
            out.push((
                at.to_string(),
                Facts {
                    factor: Some((levels, codes, ordered)),
                    ..Facts::default()
                },
            ));
            Ok(serde_json::json!({"levels": body["levels"], "codes": body["codes"]}))
        }
        "$character" => {
            let texts = match body {
                Value::String(_) | Value::Null => true,
                Value::Array(a) => a.iter().all(|t| t.is_string() || t.is_null()),
                _ => false,
            };
            if !texts {
                return Err(format!(
                    "{at}: `$character` is a text, null, or an array of them"
                ));
            }
            out.push((
                at.to_string(),
                Facts {
                    storage: Some(Storage::Atomic),
                    texts: true,
                    ..Facts::default()
                },
            ));
            Ok(body.clone())
        }
        "$map" => {
            let mut o = Map::new();
            for e in body["entries"]
                .as_array()
                .ok_or_else(|| format!("{at}: `entries` is an array"))?
            {
                let (Some(k), Some(x)) = (e.get(0).and_then(Value::as_str), e.get(1)) else {
                    return Err(format!("{at}: an entry is [name, value]"));
                };
                o.insert(k.to_string(), strip(x, &format!("{at}/{}", esc(k)), out)?);
            }
            // A map of the host's own, as a dictionary of Python, states no
            // storage.
            let storage = match body.get("storage").and_then(Value::as_str) {
                Some("map") => None,
                _ => Some(storage_of(body, Storage::List)?),
            };
            // The values of a map held as a vector of numbers are its numbers.
            if matches!(storage, Some(Storage::Integers | Storage::Doubles)) {
                for (k, x) in &o {
                    each_number(x, &format!("{at}/{}", esc(k)), out, |_| Facts {
                        number: true,
                        ..Facts::default()
                    })?;
                }
            }
            out.push((
                at.to_string(),
                Facts {
                    storage,
                    map: true,
                    ..Facts::default()
                },
            ));
            Ok(Value::Object(o))
        }
        "$attributes" => {
            let attributes = body["attributes"]
                .as_array()
                .ok_or_else(|| format!("{at}: `attributes` is an array"))?
                .iter()
                .map(|a| {
                    let name = a["name"].as_str()?;
                    Some(match a.get("of").and_then(Value::as_str) {
                        Some(of) => HostAttribute::of(name, of),
                        None => HostAttribute::new(name),
                    })
                })
                .collect::<Option<Vec<_>>>()
                .ok_or_else(|| format!("{at}: an attribute has a name"))?;
            let removable = body["removable"].as_bool().unwrap_or(true);
            let value = strip(&body["value"], at, out)?;
            out.push((
                at.to_string(),
                Facts {
                    attributes: Some(HostAttributes {
                        attributes,
                        removable,
                    }),
                    ..Facts::default()
                },
            ));
            Ok(value)
        }
        "$table" => {
            let form = body["form"]
                .as_str()
                .ok_or_else(|| format!("{at}: `form` is a string"))?
                .to_string();
            let names = |v: &Value| -> Option<Vec<String>> {
                v.as_array()?
                    .iter()
                    .map(|n| n.as_str().map(str::to_string))
                    .collect()
            };
            let mut dropped = Vec::new();
            for d in body
                .get("dropped")
                .and_then(Value::as_array)
                .into_iter()
                .flatten()
            {
                dropped.push(if let Some(g) = d.get("groups").and_then(names) {
                    TableMeta::Groups(g)
                } else if let Some(k) = d.get("key").and_then(names) {
                    TableMeta::Key(k)
                } else {
                    return Err(format!("{at}: a dropped item is `groups` or `key`"));
                });
            }
            let value = strip(&body["value"], at, out)?;
            out.push((
                at.to_string(),
                Facts {
                    table: Some(HostTable { form, dropped }),
                    ..Facts::default()
                },
            ));
            Ok(value)
        }
        _ => unreachable!("a tag listed above"),
    }
}

fn untagged(what: &str, tag: &str) -> Form {
    Form::new(
        "untagged",
        format!("{what} in the input of `conform` states its form with `{tag}`"),
    )
}

/// A handle into a [`Host`].
#[derive(Clone, Copy)]
pub struct HostJson<'a> {
    j: Json<'a>,
    host: &'a Host,
}

impl<'a> HostJson<'a> {
    fn wrap(self, j: Json<'a>) -> Self {
        HostJson { j, host: self.host }
    }

    /// The node that the handle names, if it names one.
    fn node(self) -> Option<&'a Value> {
        match self.j {
            JsonOf::V(v) | JsonOf::Column(v, _) => Some(v),
            JsonOf::Cell(c, i) => c.as_array().and_then(|a| a.get(i)),
            _ => None,
        }
    }

    fn facts(self) -> Option<&'a Facts> {
        self.node().and_then(|v| self.host.facts.get(&address(v)))
    }

    fn is_nan(self) -> bool {
        self.facts().is_some_and(|f| f.nan)
    }

    /// R's logical `NA` of `$na` at one value: a value present and missing.
    fn untyped_na(self) -> bool {
        self.node().is_some_and(Value::is_null) && self.facts().is_some_and(|f| f.untyped_missing)
    }

    /// The refusal of R's logical `NA` at one value of the type `ty`, of no
    /// option, as R's view refuses it.
    fn present_missing(self, ty: impl FnOnce() -> FieldType) -> Read<()> {
        if self.untyped_na() {
            return Err(Form::problem(
                "na_value",
                Problem::Present(Box::new(ty())),
                Some(Shown::Missing),
            ));
        }
        Ok(())
    }

    fn untagged_number(self) -> bool {
        self.node().is_some_and(Value::is_number) && !self.facts().is_some_and(|f| f.number)
    }

    fn names(self, n: Names<Json<'a>>) -> Names<Self> {
        Names {
            seq: self.wrap(n.seq),
            len: n.len,
        }
    }
}

fn kind(ordered: bool) -> &'static str {
    if ordered {
        "an ordered factor"
    } else {
        "an unordered factor"
    }
}

impl<'a> Access<'a> for HostJson<'a> {
    const POSITION_BASE: i64 = 0;

    fn is_omitted(self) -> bool {
        !self.untyped_na() && self.j.is_omitted()
    }

    fn is_absent(self) -> bool {
        !self.untyped_na() && self.j.is_absent()
    }

    fn is_absent_of(self, inner: &FieldType) -> bool {
        !self.untyped_na() && self.j.is_absent_of(inner)
    }

    fn is_null_of(self, inner: &FieldType) -> bool {
        if self.untyped_na() {
            return inner.is_scalar();
        }
        (self.is_nan() && matches!(inner, FieldType::Integer(_))) || self.j.is_null_of(inner)
    }

    fn all_missing(self) -> bool {
        self.facts().is_some_and(|f| f.untyped_missing) && self.node().is_some_and(Value::is_array)
    }

    fn logical(self) -> Read<bool> {
        self.present_missing(|| FieldType::Logical)?;
        self.j.logical()
    }

    fn integer(self) -> Read<i64> {
        self.present_missing(|| FieldType::Integer(Default::default()))?;
        if self.untagged_number() {
            return Err(untagged("a number for an integer type", "$integer"));
        }
        self.j.integer()
    }

    fn double(self) -> Read<f64> {
        self.present_missing(|| FieldType::Double(Default::default()))?;
        self.j.double()
    }

    fn character(self) -> Read<Cow<'a, str>> {
        self.present_missing(|| FieldType::Character(Default::default()))?;
        self.j.character()
    }

    fn date(self) -> Read<i64> {
        self.present_missing(|| FieldType::Date)?;
        match self.facts().and_then(|f| f.day) {
            Some(d) => Ok(d),
            None => Err(untagged("a date", "$date")),
        }
    }

    fn datetime(self) -> Read<i64> {
        self.present_missing(|| FieldType::PosixctOpen {
            round_to_microsecond: false,
        })?;
        match self.facts().and_then(|f| f.instant) {
            Some(s) => Ok(micros_nearest(s)),
            None => Err(untagged("a date-time", "$datetime")),
        }
    }

    fn civil_datetime(self) -> Read<i64> {
        self.present_missing(|| FieldType::CivilDatetime)?;
        match self.facts().and_then(|f| f.civil) {
            Some(m) if m.fract() == 0.0 && m.abs() < 9.0e15 => Ok(m as i64),
            Some(m) => Err(Form::new(
                "invalid_civil_datetime",
                format!("{m} is no whole number of microseconds"),
            )),
            None => Err(untagged("a civil date-time", "$civil")),
        }
    }

    fn datetime_zone(self) -> Option<HostZone<'a>> {
        let zone = self.facts()?.zone.as_ref()?;
        Some(match zone {
            None => HostZone::Unset,
            Some(z) => HostZone::Named(Cow::Borrowed(z.as_str())),
        })
    }

    fn raw(self) -> Read<()> {
        self.j.raw()
    }

    fn bytes(self) -> Read<Cow<'a, [u8]>> {
        self.j.bytes()
    }

    /// A node of the document, as the host holds it: a number of `$integer`
    /// an integer, and an object of `$map` a map, whatever its names. A
    /// vector of numbers of another length than one, and a map held as a
    /// vector, are refused (`not_semi_structured`), as R refuses an atomic vector of
    /// another length than one.
    fn semi_structured(self) -> Read<SemiNode<'a, Self>> {
        let facts = self.facts();
        let storage = facts.and_then(|f| f.storage);
        let atomic = matches!(
            storage,
            Some(Storage::Integers | Storage::Doubles | Storage::Atomic)
        );
        match self.node() {
            Some(Value::Array(_)) if atomic => {
                return Err(Form::new(
                    "not_semi_structured",
                    "an atomic vector of another length than one is not a value of type_semi_structured()",
                ));
            }
            Some(Value::Object(_)) if atomic && facts.is_some_and(|f| f.map) => {
                return Err(Form::new(
                    "not_semi_structured",
                    "a named atomic vector is not a value of type_semi_structured()",
                ));
            }
            Some(Value::Object(m)) if facts.is_some_and(|f| f.map) => {
                return Ok(SemiNode::Map(
                    m.iter()
                        .map(|(k, x)| (Cow::Borrowed(k.as_str()), self.wrap(JsonOf::V(x))))
                        .collect(),
                ));
            }
            _ => {}
        }
        let integer = storage == Some(Storage::Integers);
        Ok(match self.j.semi_structured()? {
            SemiNode::Double(x) if integer => SemiNode::Integer(x as i32),
            SemiNode::Null => SemiNode::Null,
            SemiNode::Logical(b) => SemiNode::Logical(b),
            SemiNode::Integer(x) => SemiNode::Integer(x),
            SemiNode::Double(x) => SemiNode::Double(x),
            SemiNode::Character(c) => SemiNode::Character(c),
            SemiNode::List(n) => SemiNode::List(n),
            SemiNode::Map(m) => {
                SemiNode::Map(m.into_iter().map(|(k, x)| (k, self.wrap(x))).collect())
            }
        })
    }

    fn host_class(self, host: &str, class: &str, package: Option<&str>) -> Read<()> {
        self.j.host_class(host, class, package)
    }

    fn vec(self, element: &FieldType) -> Read<usize> {
        self.j.vec(&zone_in_value(element))
    }

    fn item(self, i: usize) -> Self {
        // A map held as a vector, as R holds a named vector, reads its values
        // by position.
        if let Some(Value::Object(m)) = self.node()
            && self.facts().is_some_and(|f| {
                f.map
                    && matches!(
                        f.storage,
                        Some(Storage::Integers | Storage::Doubles | Storage::Atomic)
                    )
            })
        {
            return self.wrap(m.values().nth(i).map_or(JsonOf::Missing, JsonOf::V));
        }
        self.wrap(self.j.item(i))
    }

    /// A `NaN` among integers is missing, as in a host's vector of doubles.
    fn each_integer_in(
        self,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize, Read<Option<i64>>),
    ) {
        for i in start..end {
            let x = self.item(i);
            let is_missing = x.is_absent() || x.is_nan();
            f(i, (!is_missing).then(|| x.integer()).transpose());
        }
    }

    fn count_nan_as_missing(self, ty: &FieldType, n: usize) -> usize {
        let items = || (0..n).filter(|&i| self.item(i).is_nan()).count();
        match (ty, self.node()) {
            (FieldType::Integer(_), Some(Value::Array(_))) => items(),
            (FieldType::Integer(_), _) => usize::from(self.is_nan()),
            _ => 0,
        }
    }

    fn storage(self) -> Option<Storage> {
        self.facts()?.storage
    }

    fn attributes(self, _ft: &FieldType) -> HostAttributes {
        self.facts()
            .and_then(|f| f.attributes.clone())
            .unwrap_or_default()
    }

    fn host_table(self) -> Option<HostTable> {
        self.facts()?.table.clone()
    }

    fn sub_microsecond(self, n: usize) -> Option<(usize, usize, f64)> {
        self.facts()?.zone.as_ref()?;
        let mut count = 0;
        let mut first = None;
        let mut one = |i: usize, v: &Value| {
            if let Some(s) = self.host.facts.get(&address(v)).and_then(|f| f.instant)
                && s.is_finite()
                && micros_of_seconds(s).is_none()
            {
                count += 1;
                first.get_or_insert((i, s));
            }
        };
        match self.node()? {
            Value::Array(a) => a.iter().take(n).enumerate().for_each(|(i, v)| one(i, v)),
            v => one(0, v),
        }
        first.map(|(i, s)| (count, i, s))
    }

    /// A map's names have the order of its entries, but for a map of the
    /// host's own (`"storage": "map"`), as a dictionary of Python, whose names
    /// have no order.
    fn has_ordered_names(self) -> bool {
        self.facts().is_some_and(|f| f.map && f.storage.is_some())
    }

    fn map(self, value: &FieldType, ordered: bool) -> Read<usize> {
        if !self.facts().is_some_and(|f| f.map) {
            return Err(untagged("a map", "$map"));
        }
        match self.node().and_then(Value::as_object) {
            Some(m) => Ok(m.len()),
            None => self.j.map(&zone_in_value(value), ordered),
        }
    }

    fn each_entry(
        self,
        value: &FieldType,
        ordered: bool,
        mut f: impl FnMut(usize, Read<(Cow<'a, str>, Self)>),
    ) {
        self.j.each_entry(&zone_in_value(value), ordered, |i, e| {
            f(i, e.map(|(k, x)| (k, self.wrap(x))))
        });
    }

    fn factor(self, declared: Option<&[Box<str>]>, ordered: bool) -> Read<Factor<'a, Self>> {
        // Texts of the host's vector of texts are the labels of a factor of
        // declared levels, an ordered one included, as R's view reads a
        // character vector; they are no factor of an open type.
        if self.facts().is_some_and(|f| f.texts) {
            if declared.is_none() {
                return Err(Form::problem(
                    "type_mismatch",
                    Problem::Kind {
                        kind: ValueKind::Factor {
                            ordered: Some(ordered),
                        },
                        form: None,
                    },
                    Some(Shown::Kind("texts".to_string())),
                ));
            }
            let f = self.j.factor(declared, ordered)?;
            let Codes::Owned(codes) = f.codes else {
                return Err(untagged("a factor", "$factor"));
            };
            return Ok(Factor {
                levels: f.levels,
                codes: Codes::Owned(codes),
                problems: f.problems,
                stated: f.stated,
            });
        }
        // R's logical `NA` for a factor of declared levels: missing cells.
        if declared.is_some() && self.all_missing() {
            let n = self.node().and_then(Value::as_array).map_or(0, Vec::len);
            return Ok(Factor {
                levels: Vec::new(),
                codes: Codes::Owned(vec![MISSING_CODE; n]),
                problems: Vec::new(),
                stated: false,
            });
        }
        let Some((levels, codes, own)) = self.facts().and_then(|f| f.factor.as_ref()) else {
            return Err(untagged("a factor", "$factor"));
        };
        if *own != ordered {
            return Err(Form::problem(
                "type_mismatch",
                Problem::Kind {
                    kind: ValueKind::Factor {
                        ordered: Some(ordered),
                    },
                    form: None,
                },
                Some(Shown::Kind(kind(*own).to_string())),
            ));
        }
        Ok(Factor {
            levels: levels.iter().map(|l| Cow::Borrowed(l.as_str())).collect(),
            codes: Codes::Owned(codes.clone()),
            problems: Vec::new(),
            stated: true,
        })
    }

    fn dense(self, element: &FieldType) -> Read<Dense<Self>> {
        let d = self.j.dense(&zone_in_value(element))?;
        Ok(Dense {
            shape: d.shape,
            data: self.wrap(d.data),
            dimnames: d
                .dimnames
                .map(|v| v.into_iter().map(|n| n.map(|n| self.names(n))).collect()),
            len: d.len,
            problems: d.problems,
        })
    }

    fn sparse(self, element: &FieldType) -> Read<Sparse<Self>> {
        let s = self.j.sparse(element)?;
        Ok(Sparse {
            shape: s.shape,
            data: self.wrap(s.data),
            len: s.len,
            indptr: rtemis_r8::access::Indices {
                seq: self.wrap(s.indptr.seq),
                len: s.indptr.len,
            },
            indices: rtemis_r8::access::Indices {
                seq: self.wrap(s.indices.seq),
                len: s.indices.len,
            },
            dimnames: s
                .dimnames
                .map(|v| v.into_iter().map(|n| n.map(|n| self.names(n))).collect()),
            problems: s.problems,
        })
    }

    fn table<C: Column>(self, columns: &[C], open: bool) -> Read<Table<'a, Self>> {
        let t = self.j.table(columns, open)?;
        Ok(Table::new(
            t.rows,
            t.columns
                .into_iter()
                .map(|(k, c)| (k, self.wrap(c)))
                .collect(),
            t.problems,
        ))
    }

    fn column_kind(self, name: &str, cells: Self) -> Read<ColumnKind> {
        self.j.column_kind(name, cells.j)
    }

    fn table_metadata<C: Column>(
        self,
        columns: &[C],
        table: &Table<'a, Self>,
    ) -> Read<Cow<'a, TableMetadata>> {
        let t = Table::new(
            table.rows,
            table
                .columns
                .iter()
                .map(|(k, c)| (k.clone(), c.j))
                .collect(),
            table.problems.clone(),
        );
        self.j.table_metadata(columns, &t)
    }

    fn column_order(self, extra: &[Cow<'a, str>]) -> Vec<Form> {
        self.j.column_order(extra)
    }

    fn row(self, i: usize) -> Self {
        self.wrap(self.j.row(i))
    }

    fn record(self, name: &QualifiedName) -> Read<()> {
        self.j.record(name)
    }

    fn member(self, name: &str) -> Self {
        self.wrap(self.j.member(name))
    }

    fn members(self) -> Vec<Cow<'a, str>> {
        self.j.members()
    }

    fn variant(self, name: &QualifiedName, def: &EnumDef) -> Read<Cow<'a, str>> {
        self.j.variant(name, def)
    }

    fn implementor(
        self,
        r#trait: &QualifiedName,
        lookup: &dyn TypeLookup,
    ) -> Result<(QualifiedName, Option<String>), Unnamed> {
        self.j.implementor(r#trait, lookup)
    }

    fn value_type_name(self) -> Result<(QualifiedName, Option<String>), Unnamed> {
        self.j.value_type_name()
    }

    fn same(self, other: Self) -> bool {
        self.j.same(other.j)
    }
}
