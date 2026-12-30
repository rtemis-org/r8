//! The normalized JSON form of a value in any host form, written as a
//! stream.
//!
//! [`Emitter`] walks a valid value through [`Access`] by its declared type and
//! writes its normalized form: the envelope removed, struct fields in
//! declaration order, an absent field with a default given its default, and
//! every other absent field written as `null`. A [`Writer`] writes the
//! stream as RFC 8785 text (strings escaped as `JSON.stringify` escapes them,
//! numbers in ECMAScript's `Number.prototype.toString` form) into any
//! [`Out`]: a `String` or a buffer of bytes. In sorted mode, object members
//! are written in the order of the UTF-16 code units of their names, the RFC
//! 8785 canonical form; otherwise in declaration order, the form of
//! documents.

use std::borrow::Cow;
use std::collections::{BTreeMap, HashMap};

use serde_json::Value;

use crate::access::{
    Access, Dimnames, HostZone, INSTANT, INSTANTS, Indices, MISSING_CODE, SemiNode, State, Table,
    ZONE, base64_encode, is_open_instant, state_at,
};
use crate::canonical::{civil_datetime_text, date_text, datetime_text};
use crate::file_value::document;
use crate::ir::{Column, FieldDef, FieldType, TableDef, TypeDef, VariantKind};
use crate::metadata::TableMetadata;
use crate::name::QualifiedName;
use crate::name_index::{NameIndex, declared_at};
use crate::rules::TypeLookup;
use crate::tree::member_order;

// ------------------------------------------------------------------ output

/// A destination of text or bytes.
pub trait Out {
    fn put(&mut self, bytes: &[u8]);
}

impl Out for String {
    fn put(&mut self, bytes: &[u8]) {
        // The writer emits UTF-8 only.
        self.push_str(std::str::from_utf8(bytes).expect("UTF-8"));
    }
}

impl Out for Vec<u8> {
    fn put(&mut self, bytes: &[u8]) {
        self.extend_from_slice(bytes);
    }
}

/// A number in ECMAScript's `Number.prototype.toString` form.
pub fn number_text(x: f64) -> String {
    let mut out = String::new();
    write_number(x, &mut out);
    out
}

/// A string as `JSON.stringify` writes it ([`write_string`]).
pub fn string_text(s: &str) -> String {
    let mut out = String::new();
    write_string(s, &mut out);
    out
}

/// Writes a finite number in ECMAScript's `Number.prototype.toString` form,
/// without allocating. A whole number below 10^15 in magnitude is its digits,
/// which is that form for every integer below 10^21; any other number is
/// `ryu_js`'s.
pub fn write_number<O: Out>(x: f64, out: &mut O) {
    if x == 0.0 {
        out.put(b"0");
        return;
    }
    if x.fract() == 0.0 && x.abs() < 1e15 {
        let mut buf = [0u8; 17];
        let mut i = buf.len();
        let mut n = x.abs() as u64;
        while n > 0 {
            i -= 1;
            buf[i] = b'0' + (n % 10) as u8;
            n /= 10;
        }
        if x < 0.0 {
            i -= 1;
            buf[i] = b'-';
        }
        out.put(&buf[i..]);
        return;
    }
    let mut buf = ryu_js::Buffer::new();
    out.put(buf.format(x).as_bytes());
}

/// A JSON string as `JSON.stringify` writes it.
pub fn write_string<O: Out>(s: &str, out: &mut O) {
    out.put(b"\"");
    let bytes = s.as_bytes();
    let mut start = 0;
    for (i, &b) in bytes.iter().enumerate() {
        let esc: Option<&[u8]> = match b {
            b'"' => Some(b"\\\""),
            b'\\' => Some(b"\\\\"),
            0x08 => Some(b"\\b"),
            0x0c => Some(b"\\f"),
            b'\n' => Some(b"\\n"),
            b'\r' => Some(b"\\r"),
            b'\t' => Some(b"\\t"),
            _ => None,
        };
        if let Some(e) = esc {
            out.put(&bytes[start..i]);
            out.put(e);
            start = i + 1;
        } else if b < 0x20 {
            out.put(&bytes[start..i]);
            out.put(format!("\\u{:04x}", b).as_bytes());
            start = i + 1;
        }
    }
    out.put(&bytes[start..]);
    out.put(b"\"");
}

/// Writes RFC 8785 text into an [`Out`], placing separators; a member of the
/// IR ([`Writer::ir`]) takes the numbers of the IR's writer.
pub struct Writer<O: Out> {
    pub out: O,
    /// Object members in the order of their names' UTF-16 code units.
    pub sorted: bool,
    /// Per open array or object, whether the next item is its first.
    first: Vec<bool>,
    after_key: bool,
}

impl<O: Out> Writer<O> {
    pub fn new(out: O, sorted: bool) -> Self {
        Writer {
            out,
            sorted,
            first: Vec::new(),
            after_key: false,
        }
    }

    fn sep(&mut self) {
        if self.after_key {
            self.after_key = false;
            return;
        }
        if let Some(f) = self.first.last_mut() {
            if *f {
                *f = false;
            } else {
                self.out.put(b",");
            }
        }
    }

    pub fn null(&mut self) {
        self.sep();
        self.out.put(b"null");
    }

    pub fn bool(&mut self, b: bool) {
        self.sep();
        self.out.put(if b { b"true" } else { b"false" });
    }

    /// A number; a non-finite double is its string form.
    pub fn number(&mut self, x: f64) {
        if x.is_nan() {
            return self.string("NaN");
        }
        if x.is_infinite() {
            return self.string(if x > 0.0 { "Infinity" } else { "-Infinity" });
        }
        self.sep();
        write_number(x, &mut self.out);
    }

    pub fn string(&mut self, s: &str) {
        self.sep();
        write_string(s, &mut self.out);
    }

    pub fn begin_array(&mut self) {
        self.sep();
        self.out.put(b"[");
        self.first.push(true);
    }

    pub fn end_array(&mut self) {
        self.first.pop();
        self.out.put(b"]");
    }

    pub fn begin_object(&mut self) {
        self.sep();
        self.out.put(b"{");
        self.first.push(true);
    }

    pub fn key(&mut self, k: &str) {
        self.sep();
        write_string(k, &mut self.out);
        self.out.put(b":");
        self.after_key = true;
    }

    pub fn end_object(&mut self) {
        self.first.pop();
        self.out.put(b"}");
    }

    /// Writes a JSON value.
    pub fn value(&mut self, v: &Value) {
        json_value(self, v)
    }
}

/// Writes `v` into a sink.
fn json_value<S: Sink + ?Sized>(s: &mut S, v: &Value) {
    match v {
        Value::Null => s.null(),
        Value::Bool(b) => s.bool(*b),
        Value::Number(n) => s.number(n.as_f64().unwrap_or(f64::NAN)),
        Value::String(x) => s.string(x),
        Value::Array(items) => {
            s.begin_array();
            for x in items {
                json_value(s, x);
            }
            s.end_array();
        }
        Value::Object(m) => {
            let mut keys: Vec<&String> = m.keys().collect();
            if s.writes_sorted_members() {
                keys.sort_by(|a, b| member_order(a, b));
            }
            s.begin_object();
            for k in keys {
                s.key(k);
                json_value(s, &m[k]);
            }
            s.end_object();
        }
    }
}

/// The structural writes of the emitter: JSON text through [`Writer`], or a
/// comparison with a value through [`SameSink`].
pub trait Sink {
    /// Object members are written in the order of their names' UTF-16 code
    /// units.
    fn writes_sorted_members(&self) -> bool;
    fn null(&mut self);
    fn bool(&mut self, b: bool);
    /// A number; a non-finite double is its string form.
    fn number(&mut self, x: f64);
    fn string(&mut self, s: &str);
    fn begin_array(&mut self);
    fn end_array(&mut self);
    fn begin_object(&mut self);
    fn key(&mut self, k: &str);
    fn end_object(&mut self);

    /// Writes a JSON value.
    fn value(&mut self, v: &Value) {
        json_value(self, v)
    }
}

impl<O: Out> Sink for Writer<O> {
    fn writes_sorted_members(&self) -> bool {
        self.sorted
    }
    fn null(&mut self) {
        Writer::null(self)
    }
    fn bool(&mut self, b: bool) {
        Writer::bool(self, b)
    }
    fn number(&mut self, x: f64) {
        Writer::number(self, x)
    }
    fn string(&mut self, s: &str) {
        Writer::string(self, s)
    }
    fn begin_array(&mut self) {
        Writer::begin_array(self)
    }
    fn end_array(&mut self) {
        Writer::end_array(self)
    }
    fn begin_object(&mut self) {
        Writer::begin_object(self)
    }
    fn key(&mut self, k: &str) {
        Writer::key(self, k)
    }
    fn end_object(&mut self) {
        Writer::end_object(self)
    }
}

/// The value that serde_json reads from `x`'s ECMAScript text.
fn number_value(x: f64) -> Value {
    if x.fract() == 0.0 && x.abs() < 1e21 {
        if x >= 0.0 && x <= u64::MAX as f64 {
            return Value::from(x as u64);
        }
        if x < 0.0 && x >= i64::MIN as f64 {
            return Value::from(x as i64);
        }
    }
    serde_json::Number::from_f64(x).map_or(Value::Null, Value::Number)
}

/// Compares the stream the emitter writes with a value, building nothing:
/// [`SameSink::same`] holds while every write equals the value's matching
/// member, as parsing the [`Writer`]'s text would give it, so that a value
/// already in normalized form is used as read.
pub struct SameSink<'v> {
    stack: Vec<Cursor<'v>>,
    root: Option<&'v Value>,
    next: Option<&'v Value>,
    same: bool,
}

enum Cursor<'v> {
    Array(&'v [Value], usize),
    Object(&'v serde_json::Map<String, Value>, usize),
}

impl<'v> SameSink<'v> {
    /// A comparison with `value`.
    pub fn new(value: &'v Value) -> Self {
        SameSink {
            stack: Vec::new(),
            root: Some(value),
            next: None,
            same: true,
        }
    }

    /// Every write equalled the value, and the value holds nothing more.
    pub fn same(&self) -> bool {
        self.same && self.stack.is_empty() && self.root.is_none()
    }

    /// The member the next write is compared with.
    fn next_expected(&mut self) -> Option<&'v Value> {
        match self.stack.last_mut() {
            None => self.root.take(),
            Some(Cursor::Array(items, i)) => {
                let v = items.get(*i);
                *i += 1;
                v
            }
            Some(Cursor::Object(..)) => self.next.take(),
        }
    }

    fn scalar(&mut self, v: Value) {
        if self.same && self.next_expected() != Some(&v) {
            self.same = false;
        }
    }
}

impl Sink for SameSink<'_> {
    fn writes_sorted_members(&self) -> bool {
        false
    }
    fn null(&mut self) {
        self.scalar(Value::Null)
    }
    fn bool(&mut self, b: bool) {
        self.scalar(Value::Bool(b))
    }
    fn number(&mut self, x: f64) {
        if !self.same {
            return;
        }
        let v = if x.is_nan() {
            Value::from("NaN")
        } else if x.is_infinite() {
            Value::from(if x > 0.0 { "Infinity" } else { "-Infinity" })
        } else {
            number_value(x)
        };
        self.scalar(v)
    }
    fn string(&mut self, s: &str) {
        if self.same && self.next_expected().and_then(Value::as_str) != Some(s) {
            self.same = false;
        }
    }
    fn begin_array(&mut self) {
        if !self.same {
            return;
        }
        match self.next_expected() {
            Some(Value::Array(items)) => self.stack.push(Cursor::Array(items, 0)),
            _ => self.same = false,
        }
    }
    fn end_array(&mut self) {
        if !self.same {
            return;
        }
        match self.stack.pop() {
            Some(Cursor::Array(items, i)) if i == items.len() => {}
            _ => self.same = false,
        }
    }
    fn begin_object(&mut self) {
        if !self.same {
            return;
        }
        match self.next_expected() {
            Some(Value::Object(m)) => self.stack.push(Cursor::Object(m, 0)),
            _ => self.same = false,
        }
    }
    fn key(&mut self, k: &str) {
        if !self.same {
            return;
        }
        if let Some(Cursor::Object(m, seen)) = self.stack.last_mut() {
            self.next = m.get(k);
            *seen += 1;
            if self.next.is_none() {
                self.same = false;
            }
        }
    }
    fn end_object(&mut self) {
        if !self.same {
            return;
        }
        match self.stack.pop() {
            Some(Cursor::Object(m, seen)) if seen == m.len() => {}
            _ => self.same = false,
        }
    }
}

// ----------------------------------------------------------------- emitter

/// The sensitive content that a value holds, which a JSON document
/// ([`crate::canonical::document_unless_sensitive()`]) and a content hash
/// ([`crate::hash::SensitiveMode`]) withhold.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Sensitive {
    /// The first sensitive field: the type of its value, by its qualified name, and its
    /// variant after `@`; and the field's name. A field without content counts.
    pub field: Option<(String, String)>,
    /// The sensitive columns of the first table that has one.
    pub columns: Vec<String>,
}

impl Sensitive {
    /// Whether no sensitive content was found.
    pub fn is_empty(&self) -> bool {
        self.field.is_none() && self.columns.is_empty()
    }

    /// Adds the first sensitive one of `fields`, those of the type and the variant `of`,
    /// where no field was found before.
    pub(crate) fn add_field(&mut self, of: (&QualifiedName, Option<&str>), fields: &[FieldDef]) {
        if self.field.is_none()
            && let Some(f) = fields.iter().find(|f| f.sensitive)
        {
            let variant = of.1.map(|v| format!("@{v}")).unwrap_or_default();
            self.field = Some((format!("{}{variant}", of.0), f.name.to_string()));
        }
    }

    /// Adds the sensitive columns of the table `t` of the declared columns `columns` and
    /// the metadata `meta`, where no table with one was found before.
    pub(crate) fn add_columns<'a, A: Access<'a>, C: Column>(
        &mut self,
        columns: &[C],
        t: &Table<'a, A>,
        meta: &TableMetadata,
    ) {
        if !self.columns.is_empty() {
            return;
        }
        let index = NameIndex::new(columns.len());
        let hidden = t.columns.iter().enumerate().filter(|(i, (name, _))| {
            let declared = declared_at(&index, columns, *i, name).map(|c| c.field());
            crate::access::is_sensitive(declared, meta, *i)
        });
        self.columns = hidden.map(|(_, (name, _))| name.to_string()).collect();
    }

    /// Whether a JSON document withholds the content: the cells of a sensitive column
    /// always, and a sensitive field unless `fields` allows it.
    pub(crate) fn is_withheld(&self, fields: bool) -> bool {
        !self.columns.is_empty() || (!fields && self.field.is_some())
    }
}

/// Writes a valid value's normalized form.
pub struct Emitter<'l, S: Sink> {
    pub lookup: &'l dyn TypeLookup,
    pub w: S,
    /// The named types the value contains, with their versions.
    pub contained: BTreeMap<String, u32>,
    /// Leaves out a field whose member the value omits
    /// ([`Access::is_omitted`]), in place of its default or `null`: the form
    /// of the arguments of a call document, whose reader gives the default.
    pub skip_omitted: bool,
    /// Writes the path of each file and each directory, which can hold the name of a user.
    pub paths: bool,
    /// The sensitive content of what is written.
    pub sensitive: Sensitive,
}

fn esc(s: &str) -> String {
    s.replace('~', "~0").replace('/', "~1")
}

impl<'l, O: Out> Emitter<'l, Writer<O>> {
    pub fn new(lookup: &'l dyn TypeLookup, out: O, sorted: bool) -> Self {
        Emitter::with_sink(lookup, Writer::new(out, sorted))
    }
}

impl<'l, S: Sink> Emitter<'l, S> {
    /// An emitter that writes into `sink`.
    pub fn with_sink(lookup: &'l dyn TypeLookup, sink: S) -> Self {
        Emitter {
            lookup,
            w: sink,
            contained: BTreeMap::new(),
            skip_omitted: false,
            paths: false,
            sensitive: Sensitive::default(),
        }
    }

    /// Writes a value of the field type `ft`.
    pub fn value<'a, A: Access<'a>>(&mut self, ft: &FieldType, v: A) {
        crate::progress::tick();
        if crate::access::absent_at(v, ft) {
            return self.w.null();
        }
        let lookup = self.lookup;
        match ft {
            FieldType::Option { inner, .. } | FieldType::AllowMissing { inner, .. } => {
                self.value(inner, v)
            }
            FieldType::Logical => self.w.bool(v.logical().unwrap_or(false)),
            FieldType::Integer(_) => self.w.number(v.integer().unwrap_or(0) as f64),
            FieldType::Position => self.w.number(v.position().unwrap_or(0) as f64),
            FieldType::Double(_) => self.w.number(v.double().unwrap_or(f64::NAN)),
            FieldType::Character(_) => {
                let s = v.character().unwrap_or(Cow::Borrowed(""));
                self.w.string(&s);
            }
            FieldType::Raw => {
                let b = v.bytes().unwrap_or(Cow::Borrowed(&[]));
                self.w.string(&base64_encode(&b));
            }
            FieldType::Date => self.w.string(&date_text(v.date().unwrap_or(0))),
            FieldType::Posixct { .. } => {
                self.w.string(&datetime_text(v.datetime().unwrap_or(0)));
            }
            FieldType::PosixctOpen { .. } => {
                self.beside_zone(INSTANT, v.datetime_zone(), |e| {
                    e.w.string(&datetime_text(v.datetime().unwrap_or(0)));
                });
            }
            FieldType::CivilDatetime => self
                .w
                .string(&civil_datetime_text(v.civil_datetime().unwrap_or(0))),
            FieldType::Factor { .. } | FieldType::FactorOpen { .. } => {
                let (levels, ordered) = ft.factor_parts().unwrap_or((None, false));
                self.factor(levels, ordered, v)
            }
            FieldType::Vec { element, .. } => {
                let n = v.vec(element).unwrap_or(0);
                self.sequence(element, v, n);
            }
            FieldType::BtreeMap { value, .. } => {
                let mut entries: Vec<(Cow<'a, str>, A)> = Vec::new();
                v.each_entry(value, false, |_, e| {
                    if let Ok(e) = e {
                        entries.push(e);
                    }
                });
                if self.w.writes_sorted_members() {
                    entries.sort_by(|a, b| member_order(&a.0, &b.0));
                }
                if is_open_instant(value) {
                    // A host's map of its own holds the zone in its values.
                    let zone = v.datetime_zone();
                    let zone = zone.or_else(|| entries.iter().find_map(|(_, x)| x.datetime_zone()));
                    self.beside_zone(INSTANTS, zone, |e| {
                        e.w.begin_object();
                        for (k, x) in entries {
                            e.w.key(&k);
                            match crate::access::absent_at(x, value) {
                                true => e.w.null(),
                                false => e.w.string(&datetime_text(x.datetime().unwrap_or(0))),
                            }
                        }
                        e.w.end_object();
                    });
                    return;
                }
                self.w.begin_object();
                for (k, x) in entries {
                    self.w.key(&k);
                    self.value(value, x);
                }
                self.w.end_object();
            }
            FieldType::IndexMap { value, .. } => {
                let mut entries: Vec<(Cow<'a, str>, A)> = Vec::new();
                v.each_entry(value, true, |_, e| {
                    if let Ok(e) = e {
                        entries.push(e);
                    }
                });
                self.w.begin_array();
                for (k, x) in entries {
                    self.w.begin_object();
                    self.w.key("name");
                    self.w.string(&k);
                    self.w.key("value");
                    self.value(value, x);
                    self.w.end_object();
                }
                self.w.end_array();
            }
            FieldType::SemiStructured => self.semi_structured(v),
            FieldType::File { .. } | FieldType::Directory { .. } => self.files(ft, v),
            // No value is held.
            FieldType::HostClass { .. } => self.w.null(),
            FieldType::Matrix { element, .. } | FieldType::Array { element, .. } => {
                self.dense(element, v)
            }
            FieldType::MatrixOf { of } => {
                let fields = match lookup.find(of) {
                    Some(TypeDef::Struct(s)) => &s.fields[..],
                    _ => &[],
                };
                self.sensitive.add_field((of, None), fields);
                let element = fields.first().map(|f| &f.ty);
                self.dense(element.unwrap_or(&FieldType::Logical), v);
            }
            FieldType::SparseMatrix { element, .. } => self.sparse(element, v),
            FieldType::Table { columns, open, .. } => self.table(columns, *open, v),
            FieldType::TableOf { of } => match lookup.find(of) {
                Some(TypeDef::Struct(s)) => self.table(&s.fields, false, v),
                _ => self.w.null(),
            },
            FieldType::Named { name } => self.named_type(name, v, None),
            FieldType::Dyn { .. } | FieldType::Subtype { .. } => {
                match crate::access::concrete(v, ft, lookup).expect("a dynamic field type") {
                    Ok((ty, member)) => {
                        let tag = match &member {
                            Some(m) => {
                                let t = v.member(m).character().map(|c| c.into_owned());
                                (m.clone(), t.unwrap_or_else(|_| ty.to_string()))
                            }
                            // A host form without the member: the trait's tag
                            // member and the type's tag value, or `"$type"`.
                            None => match ft {
                                FieldType::Dyn { r#trait } => {
                                    match lookup.tag_value(r#trait, &ty) {
                                        Some(t) => (lookup.type_member(r#trait).to_string(), t),
                                        None => ("$type".to_string(), ty.to_string()),
                                    }
                                }
                                _ => ("$type".to_string(), ty.to_string()),
                            },
                        };
                        self.named_type(&ty, v, Some(tag));
                    }
                    Err(_) => self.w.null(),
                }
            }
        }
    }

    /// A file or a directory. A function of its own, so that the frame of each level of a
    /// nested value holds none of it.
    #[inline(never)]
    fn files<'a, A: Access<'a>>(&mut self, ft: &FieldType, v: A) {
        let (w, paths) = (&mut self.w, self.paths);
        let is_read = match ft {
            FieldType::File { .. } => v.file(ft).map(|x| document::write_file(w, &x, paths)),
            _ => (v.directory(ft)).map(|x| document::write_directory(w, &x, paths)),
        };
        if is_read.is_err() {
            self.w.null();
        }
    }

    /// A value of `type_semi_structured()` in its JSON form: a double as a number,
    /// `-0` as `0`; an integer as `{"$integer": n}`; a list as an array; and
    /// a map as an object, its names in code-point order, or in the order of
    /// a sink that sorts members. A node that does not read is `null`: the
    /// value is valid where it is written.
    fn semi_structured<'a, A: Access<'a>>(&mut self, v: A) {
        match v.semi_structured() {
            Ok(SemiNode::Null) | Err(_) => self.w.null(),
            Ok(SemiNode::Logical(b)) => self.w.bool(b),
            Ok(SemiNode::Integer(x)) => {
                self.w.begin_object();
                self.w.key(crate::semi_structured::INTEGER_TAG);
                self.w.number(f64::from(x));
                self.w.end_object();
            }
            Ok(SemiNode::Double(x)) => self.w.number(if x == 0.0 { 0.0 } else { x }),
            Ok(SemiNode::Character(s)) => self.w.string(&s),
            Ok(SemiNode::List(n)) => {
                self.w.begin_array();
                for i in 0..n {
                    self.semi_structured(v.item(i));
                }
                self.w.end_array();
            }
            Ok(SemiNode::Map(mut entries)) => {
                if self.w.writes_sorted_members() {
                    entries.sort_by(|a, b| member_order(&a.0, &b.0));
                } else {
                    entries.sort_by(|a, b| a.0.cmp(&b.0));
                }
                self.w.begin_object();
                for (k, x) in entries {
                    self.w.key(&k);
                    self.semi_structured(x);
                }
                self.w.end_object();
            }
        }
    }

    /// The object of date-times whose type leaves the zone open: the member `zone`, `null`
    /// where the zone is unset, and the member `member`, which `write` writes.
    fn beside_zone(
        &mut self,
        member: &str,
        zone: Option<HostZone<'_>>,
        write: impl FnOnce(&mut Self),
    ) {
        let name = zone.as_ref().and_then(HostZone::name);
        let write_zone = |w: &mut S| {
            w.key(ZONE);
            match name {
                Some(name) => w.string(name),
                None => w.null(),
            }
        };
        self.w.begin_object();
        // Sorted: instant or instants, zone; declared: zone first.
        let is_sorted = self.w.writes_sorted_members();
        if !is_sorted {
            write_zone(&mut self.w);
        }
        self.w.key(member);
        write(self);
        if is_sorted {
            write_zone(&mut self.w);
        }
        self.w.end_object();
    }

    /// Items `0..n` of a sequence of `element`.
    fn sequence<'a, A: Access<'a>>(&mut self, element: &FieldType, v: A, n: usize) {
        let inner = element.present();
        if !matches!(
            inner,
            FieldType::Logical
                | FieldType::Integer(_)
                | FieldType::Position
                | FieldType::Double(_)
                | FieldType::Character(_)
                | FieldType::Date
                | FieldType::Posixct { .. }
                | FieldType::PosixctOpen { .. }
                | FieldType::CivilDatetime
        ) {
            self.w.begin_array();
            for i in 0..n {
                self.value(element, v.item(i));
            }
            self.w.end_array();
            return;
        }
        if is_open_instant(inner) {
            return self.beside_zone(INSTANTS, v.datetime_zone(), |e| {
                e.scalars(inner, v, n);
            });
        }
        self.scalars(inner, v, n);
    }

    /// The array of items `0..n` of a sequence of the scalar type `inner`.
    fn scalars<'a, A: Access<'a>>(&mut self, inner: &FieldType, v: A, n: usize) {
        let w = &mut self.w;
        w.begin_array();
        match inner {
            FieldType::Logical => v.each_logical(n, |_, r| match r {
                Ok(Some(b)) => w.bool(b),
                _ => w.null(),
            }),
            FieldType::Integer(_) => v.each_integer(n, |_, r| match r {
                Ok(Some(x)) => w.number(x as f64),
                _ => w.null(),
            }),
            FieldType::Position => v.each_position(n, |_, r| match r {
                Ok(Some(p)) => w.number(p as f64),
                _ => w.null(),
            }),
            FieldType::Double(_) => v.each_double(n, |_, r| match r {
                Ok(Some(x)) => w.number(x),
                _ => w.null(),
            }),
            FieldType::Character(_) => v.each_character(n, |_, r| match r {
                Ok(Some(s)) => w.string(&s),
                _ => w.null(),
            }),
            FieldType::Date => v.each_date(n, |_, r| match r {
                Ok(Some(d)) => w.string(&date_text(d)),
                _ => w.null(),
            }),
            FieldType::CivilDatetime => v.each_civil_datetime(n, |_, r| match r {
                Ok(Some(m)) => w.string(&civil_datetime_text(m)),
                _ => w.null(),
            }),
            _ => v.each_datetime(n, |_, r| match r {
                Ok(Some(m)) => w.string(&datetime_text(m)),
                _ => w.null(),
            }),
        }
        w.end_array();
    }

    fn factor<'a, A: Access<'a>>(&mut self, declared: Option<&[Box<str>]>, ordered: bool, v: A) {
        let Ok(f) = v.factor(declared, ordered) else {
            return self.w.null();
        };
        let n = f.codes.len();
        if declared.is_some() {
            self.w.begin_array();
            f.codes.each_in(0, n, |_, c| match f.level(c) {
                Some(l) => self.w.string(l),
                None => self.w.null(),
            });
            self.w.end_array();
            return;
        }
        let write_levels = |w: &mut S| {
            w.key("levels");
            w.begin_array();
            for l in &f.levels {
                w.string(l);
            }
            w.end_array();
        };
        let write_codes = |w: &mut S| {
            w.key("codes");
            w.begin_array();
            f.codes.each_in(0, n, |_, c| match c {
                MISSING_CODE => w.null(),
                c => w.number(f64::from(c)),
            });
            w.end_array();
        };
        self.w.begin_object();
        if self.w.writes_sorted_members() {
            write_codes(&mut self.w);
            write_levels(&mut self.w);
        } else {
            write_levels(&mut self.w);
            write_codes(&mut self.w);
        }
        self.w.end_object();
    }

    fn dense<'a, A: Access<'a>>(&mut self, element: &FieldType, v: A) {
        let Ok(d) = v.dense(element) else {
            return self.w.null();
        };
        let write_shape = |w: &mut S| {
            w.key("shape");
            w.begin_array();
            for x in &d.shape {
                w.number(*x as f64);
            }
            w.end_array();
        };
        self.w.begin_object();
        // Sorted: data, dimnames, shape; declared: shape, data, dimnames.
        if !self.w.writes_sorted_members() {
            write_shape(&mut self.w);
        }
        self.w.key("data");
        self.sequence(element, d.data, d.len);
        self.dimnames(&d.dimnames);
        if self.w.writes_sorted_members() {
            write_shape(&mut self.w);
        }
        self.w.end_object();
    }

    /// The member `dimnames` of a matrix or an array, where it has names.
    fn dimnames<'a, A: Access<'a>>(&mut self, dimnames: &Option<Dimnames<A>>) {
        let Some(dn) = dimnames else {
            return;
        };
        let w = &mut self.w;
        w.key("dimnames");
        w.begin_array();
        for names in dn {
            match names {
                Some(n) => {
                    w.begin_array();
                    n.each_block(|block| {
                        for s in block {
                            w.string(s);
                        }
                    });
                    w.end_array();
                }
                None => w.null(),
            }
        }
        w.end_array();
    }

    fn sparse<'a, A: Access<'a>>(&mut self, element: &FieldType, v: A) {
        let Ok(s) = v.sparse(element) else {
            return self.w.null();
        };
        let ints = |w: &mut S, k: &str, xs: &[u64]| {
            w.key(k);
            w.begin_array();
            for x in xs {
                w.number(*x as f64);
            }
            w.end_array();
        };
        let indices = |w: &mut S, k: &str, xs: &Indices<A>| {
            w.key(k);
            w.begin_array();
            xs.each_block(|block| {
                for x in block {
                    w.number(*x as f64);
                }
            });
            w.end_array();
        };
        self.w.begin_object();
        // Sorted: data, dimnames, indices, indptr, shape; declared: shape,
        // indptr, indices, data, dimnames.
        if self.w.writes_sorted_members() {
            self.w.key("data");
            self.sequence(element, s.data, s.len);
            self.dimnames(&s.dimnames);
            indices(&mut self.w, "indices", &s.indices);
            indices(&mut self.w, "indptr", &s.indptr);
            ints(&mut self.w, "shape", &s.shape);
        } else {
            ints(&mut self.w, "shape", &s.shape);
            indices(&mut self.w, "indptr", &s.indptr);
            indices(&mut self.w, "indices", &s.indices);
            self.w.key("data");
            self.sequence(element, s.data, s.len);
            self.dimnames(&s.dimnames);
        }
        self.w.end_object();
    }

    fn table<'a, A: Access<'a>, C: crate::ir::Column>(&mut self, columns: &[C], open: bool, v: A) {
        self.table_members(columns, open, v, None, false);
    }

    /// A value of a named table; `extra` is a member added, such as the type
    /// member of a `dyn()` value.
    fn named_table<'a, A: Access<'a>>(
        &mut self,
        def: &TableDef,
        v: A,
        extra: Option<(String, String)>,
    ) {
        self.table_members(&def.columns, def.open, v, extra, true);
    }

    /// The members of a table: `"$length"`, the columns, and, with extra
    /// columns, their types under `"$columns"`; in a named table, also their
    /// order and their facts; and the table's own rules under `"$rules"`.
    fn table_members<'a, A: Access<'a>, C: crate::ir::Column>(
        &mut self,
        columns: &[C],
        open: bool,
        v: A,
        extra: Option<(String, String)>,
        named: bool,
    ) {
        let Ok(t) = v.table(columns, open) else {
            return self.w.null();
        };
        let n = t.rows as usize;
        let extras = crate::access::extra_columns(columns, open, v);
        // The columns in the order of the value, each with its type.
        let mut cols: Vec<(Cow<'a, str>, A, FieldType)> = Vec::new();
        let index = crate::name_index::NameIndex::new(columns.len());
        for (name, c) in &t.columns {
            if let Some(i) = index
                .find(name, |i| columns[i].field().name.as_str())
                .first()
            {
                cols.push((name.clone(), *c, columns[i].field().ty.clone()));
            }
        }
        cols.extend((extras.iter()).map(|c| (c.name.clone(), c.cells, c.ty.clone())));
        if !named {
            // A table field keeps the order of its data frame.
            let place: HashMap<&str, usize> = t
                .columns
                .iter()
                .enumerate()
                .map(|(i, (k, _))| (k.as_ref(), i))
                .collect();
            cols.sort_by_key(|(k, _, _)| place.get(k.as_ref()).copied());
        }
        let types: serde_json::Map<String, Value> = extras
            .iter()
            .map(|c| {
                let ft = serde_json::to_value(&c.ty).unwrap_or(Value::Null);
                (c.name.to_string(), ft)
            })
            .collect();
        let facts: serde_json::Map<String, Value> = extras
            .iter()
            .filter_map(|c| {
                Some((
                    c.name.to_string(),
                    Value::Object(facts_object(&c.facts, c.unique)?),
                ))
            })
            .collect();
        enum Member {
            Column(usize),
            Length,
            Text(String),
            Json(Value),
        }
        let mut members: Vec<(String, Member)> = Vec::new();
        if let Some((k, t)) = extra {
            members.push((k, Member::Text(t)));
        }
        members.push(("$length".into(), Member::Length));
        for (i, c) in cols.iter().enumerate() {
            members.push((c.0.to_string(), Member::Column(i)));
        }
        if !types.is_empty() {
            members.push(("$columns".into(), Member::Json(Value::Object(types))));
        }
        if named && extras.len() > 1 {
            let order: Vec<&str> = extras.iter().map(|c| c.name.as_ref()).collect();
            members.push(("$order".into(), Member::Json(Value::from(order))));
        }
        if named && !facts.is_empty() {
            members.push(("$facts".into(), Member::Json(Value::Object(facts))));
        }
        // The table's own rules, in their IR's form.
        let meta = v.table_metadata(columns, &t);
        if let Ok(meta) = &meta {
            self.sensitive.add_columns(columns, &t, meta);
        }
        let rules: Vec<Value> = meta
            .map(|m| {
                m.rules()
                    .iter()
                    .map(|r| {
                        let mut r = r.clone();
                        r.inherited_from = None;
                        serde_json::to_value(&r).expect("a rule serializes")
                    })
                    .collect()
            })
            .unwrap_or_default();
        if !rules.is_empty() {
            members.push(("$rules".into(), Member::Json(Value::Array(rules))));
        }
        if self.w.writes_sorted_members() {
            members.sort_by(|a, b| member_order(&a.0, &b.0));
        }
        self.w.begin_object();
        for (k, member) in members {
            self.w.key(&k);
            match member {
                Member::Column(i) => {
                    let (_, cells, ft) = &cols[i];
                    match ft.present().factor_parts() {
                        Some((levels, ordered)) => self.factor(levels, ordered, *cells),
                        None => self.sequence(ft, *cells, n),
                    }
                }
                Member::Length => self.w.number(n as f64),
                Member::Text(t) => self.w.string(&t),
                Member::Json(x) => self.w.value(&x),
            }
        }
        self.w.end_object();
    }

    /// Writes a value of a named type; `extra` is a member added to an
    /// object, such as the type member of a `dyn()` value.
    pub fn named_type<'a, A: Access<'a>>(
        &mut self,
        name: &QualifiedName,
        v: A,
        extra: Option<(String, String)>,
    ) {
        let lookup = self.lookup;
        let Some(def) = lookup.find(name) else {
            return self.w.null();
        };
        self.contained.insert(name.to_string(), def.version());
        match def {
            TypeDef::Table(t) => self.named_table(t, v, extra),
            TypeDef::Struct(s) => {
                self.object((name, None), &s.fields, v, extra.into_iter().collect())
            }
            TypeDef::Enum(e) => {
                let variant = v
                    .variant(name, e)
                    .map(|c| c.into_owned())
                    .unwrap_or_default();
                if e.variants
                    .iter()
                    .all(|x| matches!(x.kind, VariantKind::Unit))
                {
                    // Inside `dyn()`, the type member and the tag.
                    return match extra {
                        Some((k, t)) => {
                            self.w.begin_object();
                            let mut members = [(k, t), (e.tag.to_string(), variant)];
                            if self.w.writes_sorted_members() {
                                members.sort_by(|a, b| member_order(&a.0, &b.0));
                            }
                            for (k, t) in &members {
                                self.w.key(k);
                                self.w.string(t);
                            }
                            self.w.end_object();
                        }
                        None => self.w.string(&variant),
                    };
                }
                let held = e.variant(&variant).and_then(|x| x.content(lookup).ok());
                if let Some((of, s)) = held.and_then(|h| h.of) {
                    self.contained.insert(of.to_string(), s.version);
                }
                let fields = held.map_or(&[][..], |h| h.fields);
                let of = (name, Some(variant.clone()));
                let mut extras: Vec<(String, String)> = vec![(e.tag.to_string(), variant)];
                extras.extend(extra);
                self.object(of, fields, v, extras);
            }
        }
    }

    /// The fields of a record of the type and the variant `of`, then string members
    /// `extras`.
    fn object<'a, A: Access<'a>>(
        &mut self,
        of: (&QualifiedName, Option<String>),
        fields: &[FieldDef],
        v: A,
        extras: Vec<(String, String)>,
    ) {
        self.sensitive.add_field((of.0, of.1.as_deref()), fields);
        let mut members: Vec<(&str, Option<usize>)> = fields
            .iter()
            .enumerate()
            .map(|(i, f)| (f.name.as_str(), Some(i)))
            .collect();
        for e in &extras {
            members.push((e.0.as_str(), None));
        }
        if self.w.writes_sorted_members() {
            members.sort_by(|a, b| member_order(a.0, b.0));
        }
        self.w.begin_object();
        for (k, field) in members {
            match field {
                Some(i) => {
                    let f = &fields[i];
                    let x = v.member_at(i, k);
                    if self.skip_omitted && x.is_omitted() {
                        continue;
                    }
                    // A `null` there is the missing value, so an absent field has no member.
                    if f.ty.holds_both() && state_at(x, &f.ty) == State::Absent {
                        continue;
                    }
                    self.w.key(k);
                    match &f.default {
                        Some(d) if crate::access::takes_default(x, f) => {
                            self.value(&f.ty, crate::ir::LiteralRef::new(d))
                        }
                        _ => self.value(&f.ty, x),
                    }
                }
                None => {
                    self.w.key(k);
                    let s = extras.iter().find(|e| e.0 == k).map(|e| e.1.clone());
                    self.w.string(&s.unwrap_or_default());
                }
            }
        }
        self.w.end_object();
    }
}

/// The JSON Pointers of the host-only fields of a value that hold a
/// value, found by a walk of its records and collections that reads no
/// scalar data.
pub fn host_only_paths<'a, A: Access<'a>>(
    ty: &QualifiedName,
    value: A,
    lookup: &dyn TypeLookup,
) -> Vec<String> {
    let mut out = Vec::new();
    walk_named_type(ty, value, lookup, "", &mut out);
    out
}

fn walk_named_type<'a, A: Access<'a>>(
    name: &QualifiedName,
    v: A,
    lookup: &dyn TypeLookup,
    path: &str,
    out: &mut Vec<String>,
) {
    let Some(def) = lookup.find(name) else { return };
    let variant = match def {
        TypeDef::Enum(e) => v.variant(name, e).ok(),
        _ => None,
    };
    let Some(fields) = def.fields(variant.as_deref(), lookup) else {
        return;
    };
    for (i, f) in fields.iter().enumerate() {
        let x = v.member_at(i, f.name.as_str());
        if !x.is_absent() {
            walk(
                &f.ty,
                x,
                lookup,
                &format!("{path}/{}", esc(f.name.as_str())),
                out,
            );
        }
    }
}

fn walk<'a, A: Access<'a>>(
    ft: &FieldType,
    v: A,
    lookup: &dyn TypeLookup,
    path: &str,
    out: &mut Vec<String>,
) {
    match ft.present() {
        FieldType::HostClass { .. } => out.push(path.to_string()),
        FieldType::Named { name } => walk_named_type(name, v, lookup, path, out),
        t @ (FieldType::Dyn { .. } | FieldType::Subtype { .. }) => {
            if let Some(Ok((ty, _))) = crate::access::concrete(v, t, lookup) {
                walk_named_type(&ty, v, lookup, path, out);
            }
        }
        FieldType::Vec { element, .. }
            if matches!(
                element.present(),
                FieldType::Named { .. }
                    | FieldType::Dyn { .. }
                    | FieldType::Subtype { .. }
                    | FieldType::Vec { .. }
            ) =>
        {
            let n = v.vec(element).unwrap_or(0);
            for i in 0..n {
                let x = v.item(i);
                if !x.is_absent() {
                    walk(element, x, lookup, &format!("{path}/{i}"), out);
                }
            }
        }
        FieldType::BtreeMap { value, .. } | FieldType::IndexMap { value, .. }
            if matches!(
                value.present(),
                FieldType::Named { .. }
                    | FieldType::Dyn { .. }
                    | FieldType::Subtype { .. }
                    | FieldType::Vec { .. }
            ) =>
        {
            let ordered = matches!(ft.present(), FieldType::IndexMap { .. });
            let mut entries = Vec::new();
            v.each_entry(value, ordered, |i, e| {
                if let Ok((k, x)) = e {
                    entries.push((i, k.into_owned(), x));
                }
            });
            for (i, k, x) in entries {
                let p = if ordered {
                    format!("{path}/{i}/value")
                } else {
                    format!("{path}/{}", esc(&k))
                };
                if !x.is_absent() {
                    walk(value, x, lookup, &p, out);
                }
            }
        }
        _ => {}
    }
}

/// `(facts, unique) -> members`: the facts of a column, and its mark `unique`, as the
/// members of their object in `"$facts"`, by name; `None` where the column has none.
pub fn facts_object(
    facts: &crate::access::ColumnFacts,
    unique: bool,
) -> Option<serde_json::Map<String, Value>> {
    let texts = facts.iter().map(|(k, v)| (k.to_string(), Value::from(v)));
    let mark = unique.then(|| ("unique".to_string(), Value::from(true)));
    let mut members: Vec<_> = texts.chain(mark).collect();
    members.sort_by(|a, b| a.0.cmp(&b.0));
    (!members.is_empty()).then(|| members.into_iter().collect())
}

#[cfg(test)]
mod number_tests {
    use super::*;

    fn ryu(x: f64) -> String {
        if x == 0.0 {
            return "0".to_string();
        }
        ryu_js::Buffer::new().format(x).to_string()
    }

    /// The digits of a whole number are `ryu_js`'s form of it.
    #[test]
    fn whole_numbers_match_ryu_js() {
        let mut xs: Vec<f64> = (-100_000..=100_000).map(f64::from).collect();
        for e in 0..=21 {
            let p = 10f64.powi(e);
            xs.extend([p, -p, p - 1.0, p + 1.0, -(p - 1.0)]);
        }
        xs.extend([
            9007199254740991.0,
            9007199254740992.0,
            -9007199254740993.0,
            999999999999999.0,
            1e15,
            -0.0,
            0.5,
            -1.25,
            1e-7,
            123456.789,
        ]);
        for x in xs {
            assert_eq!(number_text(x), ryu(x), "{x}");
        }
    }
}
