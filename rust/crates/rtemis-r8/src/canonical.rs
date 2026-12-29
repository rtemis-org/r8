//! The canonical JSON form of a value, declaration hashes, and documents.
//!
//! [`canonical_text`] writes any JSON value in the RFC 8785 canonical form:
//! no whitespace, object members sorted by the UTF-16 code units of their
//! names, numbers in ECMAScript's `Number.prototype.toString` form, and
//! strings escaped as `JSON.stringify` escapes them.
//!
//! [`canonical`] first validates a value against its type and normalizes it:
//! the envelope is removed, an absent field with a default takes the default,
//! and every other absent field is written as `null`.
//!
//! [`content_hash`] is the SHA-256 of a value's canonical binary form,
//! `R8V2`, which [`crate::hash`] specifies with the digests of runs of cells,
//! tables, matrices, and sparse matrices; the hashes of declarations read the
//! form of [`crate::identity`].

use crate::problem::pointer_token;
use serde_json::{Map, Value};
use sha2::{Digest, Sha256};

use crate::access::{Access, JsonOf, Node};
use crate::diagnostic::facts::type_words;
use crate::emit::{Emitter, SameSink, Sensitive, Writer};

pub use crate::emit::{facts_object, host_only_paths};

use crate::ir::{FieldType, TypeDef};
use crate::name::QualifiedName;
use crate::rules::TypeLookup;
use crate::rules::fault::{Part, phrase};
use crate::tree::{Tree, TreeRef};
use crate::validate::{RuleCache, ValueError, validate_enveloped};

// ------------------------------------------------------------- JSON values

/// The kind of a JSON value, for messages.
pub fn json_kind(v: &Value) -> &'static str {
    match v {
        Value::Null => "null",
        Value::Bool(_) => "a logical",
        Value::Number(_) => "a number",
        Value::String(_) => "a string",
        Value::Array(_) => "an array",
        Value::Object(_) => "an object",
    }
}

impl<'a> Node<'a> for &'a Value {
    fn is_null(self) -> bool {
        Value::is_null(self)
    }
    fn as_bool(self) -> Option<bool> {
        Value::as_bool(self)
    }
    fn number(self) -> Option<f64> {
        match self {
            Value::Number(n) => n.as_f64(),
            _ => None,
        }
    }
    fn as_u64(self) -> Option<u64> {
        Value::as_u64(self)
    }
    fn as_i64(self) -> Option<i64> {
        Value::as_i64(self)
    }
    fn as_str(self) -> Option<&'a str> {
        Value::as_str(self)
    }
    fn array_len(self) -> Option<usize> {
        Value::as_array(self).map(Vec::len)
    }
    fn item(self, i: usize) -> Option<Self> {
        Value::as_array(self).and_then(|a| a.get(i))
    }
    fn get(self, key: &str) -> Option<Self> {
        Value::as_object(self).and_then(|m| m.get(key))
    }
    fn entries(self) -> Option<Vec<(&'a str, Self)>> {
        Value::as_object(self).map(|m| m.iter().map(|(k, v)| (k.as_str(), v)).collect())
    }
    fn object_len(self) -> Option<usize> {
        Value::as_object(self).map(Map::len)
    }
    fn kind(self) -> &'static str {
        json_kind(self)
    }
    fn same(self, other: Self) -> bool {
        std::ptr::eq(self, other)
    }
}

/// A handle into a `serde_json::Value`.
pub type Json<'a> = JsonOf<&'a Value>;

impl<'a> Json<'a> {
    /// A handle to a JSON value.
    pub fn new(v: &'a Value) -> Self {
        JsonOf::V(v)
    }
}

/// Validates a value's JSON form against the named type and returns every
/// error; an empty vector means the value is valid. The document envelope is
/// accepted on the outermost object.
pub fn validate(value: &Value, ty: &QualifiedName, lookup: &dyn TypeLookup) -> Vec<ValueError> {
    validate_with_cache(value, ty, lookup, &mut RuleCache::new())
}

/// [`validate`] with compiled rules kept in `cache`, which is valid for
/// `lookup` while it is unchanged.
pub fn validate_with_cache(
    value: &Value,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
) -> Vec<ValueError> {
    validate_enveloped(Json::new(value), ty, lookup, cache)
}

// ---------------------------------------------------------------- RFC 8785

/// Writes a JSON value in the RFC 8785 canonical form.
pub fn canonical_text(v: &Value) -> String {
    let mut w = Writer::new(String::new(), true);
    w.value(v);
    w.out
}

/// The SHA-256 of `bytes`.
pub fn sha256(bytes: &[u8]) -> [u8; 32] {
    Sha256::digest(bytes).into()
}

/// The day count since 1970-01-01 of a proleptic Gregorian date (Hinnant's
/// `days_from_civil`).
pub fn days_from_civil(y: i64, m: i64, d: i64) -> i64 {
    let y = if m <= 2 { y - 1 } else { y };
    let era = y.div_euclid(400);
    let yoe = y - era * 400;
    let mp = (m + 9) % 12;
    let doy = (153 * mp + 2) / 5 + d - 1;
    let doe = yoe * 365 + yoe / 4 - yoe / 100 + doy;
    era * 146_097 + doe - 719_468
}

/// The proleptic Gregorian date of a day count from 1970-01-01, as
/// `(year, month, day)` (Hinnant's `civil_from_days`).
pub fn civil_from_days(z: i64) -> (i64, u32, u32) {
    let z = z + 719_468;
    let era = z.div_euclid(146_097);
    let doe = z - era * 146_097;
    let yoe = (doe - doe / 1460 + doe / 36_524 - doe / 146_096) / 365;
    let y = yoe + era * 400;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    let d = (doy - (153 * mp + 2) / 5 + 1) as u32;
    let m = if mp < 10 { mp + 3 } else { mp - 9 } as u32;
    (if m <= 2 { y + 1 } else { y }, m, d)
}

/// The canonical text of a date, `YYYY-MM-DD`, from its day count since
/// 1970-01-01.
pub fn date_text(days: i64) -> String {
    let (y, m, d) = civil_from_days(days);
    format!("{y:04}-{m:02}-{d:02}")
}

/// The canonical text of a date-time, `YYYY-MM-DDTHH:MM:SS.ffffffZ`, from its
/// microsecond count since 1970-01-01T00:00:00Z.
pub fn datetime_text(micros: i64) -> String {
    let secs = micros.div_euclid(1_000_000);
    let frac = micros.rem_euclid(1_000_000);
    let days = secs.div_euclid(86_400);
    let tod = secs.rem_euclid(86_400);
    format!(
        "{}T{:02}:{:02}:{:02}.{frac:06}Z",
        date_text(days),
        tod / 3600,
        (tod / 60) % 60,
        tod % 60
    )
}

/// The canonical text of a civil date-time, `YYYY-MM-DDTHH:MM:SS.ffffff`,
/// the form of a date-time without `Z`, from its microsecond count since the
/// civil reading 1970-01-01T00:00:00.
pub fn civil_datetime_text(micros: i64) -> String {
    let mut t = datetime_text(micros);
    t.pop();
    t
}

/// The day count since 1970-01-01 of a canonical date text.
pub fn date_days(s: &str) -> i64 {
    let n = |r: std::ops::Range<usize>| s.get(r).and_then(|x| x.parse::<i64>().ok()).unwrap_or(0);
    days_from_civil(n(0..4), n(5..7), n(8..10))
}

/// The microsecond count since 1970-01-01T00:00:00Z of a canonical date-time
/// text.
pub fn datetime_micros(s: &str) -> i64 {
    let n = |r: std::ops::Range<usize>| s.get(r).and_then(|x| x.parse::<i64>().ok()).unwrap_or(0);
    let secs = date_days(s) * 86_400 + n(11..13) * 3600 + n(14..16) * 60 + n(17..19);
    secs * 1_000_000 + n(20..26)
}

/// The microsecond count since the civil reading 1970-01-01T00:00:00 of a
/// canonical civil date-time text, which reads as a date-time text without
/// `Z`.
pub fn civil_datetime_micros(s: &str) -> i64 {
    datetime_micros(s)
}

// -------------------------------------------------------------- public API

/// The normalized JSON form of a valid value: the envelope removed, absent
/// fields given their defaults or `null`, and the path of a file or a directory kept,
/// which the canonical text leaves out.
pub fn normalize(
    value: &Value,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
) -> Result<Value, Vec<ValueError>> {
    let errors = validate(value, ty, lookup);
    if !errors.is_empty() {
        return Err(errors);
    }
    let mut e = Emitter::new(lookup, String::new(), false);
    e.paths = true;
    e.named_type(ty, Json::new(value), None);
    Ok(serde_json::from_str(&e.w.out).expect("the emitter writes JSON"))
}

/// The RFC 8785 canonical text of a valid value's normalized form.
pub fn canonical(
    value: &Value,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
) -> Result<String, Vec<ValueError>> {
    let errors = validate(value, ty, lookup);
    if !errors.is_empty() {
        return Err(errors);
    }
    Ok(canonical_access(Json::new(value), ty, lookup))
}

/// The RFC 8785 canonical text of the normalized form of a valid value in
/// any host form.
pub fn canonical_access<'a, A: Access<'a>>(
    value: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
) -> String {
    let mut e = Emitter::new(lookup, String::new(), true);
    e.named_type(ty, value, None);
    e.w.out
}

/// The declarations that a value of `ty` is made under: `ty` and every named
/// type that it reaches, stripped as the declaration hash strips them
/// ([`crate::identity::Strip::Declaration`]), each with its qualified name, in
/// the order of the qualified names' text. A reached type outside the lookup
/// has no entry. [`declaration_record`] encodes them.
pub fn declaration_types(
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
) -> Vec<(QualifiedName, TypeDef)> {
    declaration_types_of(std::slice::from_ref(ty), lookup)
}

/// The declarations of the types `roots` and of every named type that they
/// reach, as [`declaration_types`] gives them for one type, each once. The
/// footer of a `.r8d` file holds those of its value's type and of the
/// concrete type of each `dyn()` and `type_subtype()` value it holds
/// ([`crate::r8d`]).
pub fn declaration_types_of(
    roots: &[QualifiedName],
    lookup: &dyn TypeLookup,
) -> Vec<(QualifiedName, TypeDef)> {
    let mut seen: std::collections::BTreeMap<String, Option<(QualifiedName, TypeDef)>> =
        std::collections::BTreeMap::new();
    for ty in roots {
        crate::identity::walk(ty, lookup, &mut |q, def| {
            let key = q.to_string();
            if seen.contains_key(&key) {
                return false;
            }
            let def = def.map(|def| (q.clone(), crate::identity::stripped(def)));
            seen.insert(key, def);
            true
        });
    }
    seen.into_values().flatten().collect()
}

/// The declarations that a value of `ty` is made under
/// ([`declaration_types`]), as a declaration record of the current format
/// ([`crate::record`]). [`crate::update::read_declaration_record`] reads it
/// back.
pub fn declaration_record(ty: &QualifiedName, lookup: &dyn TypeLookup) -> Vec<u8> {
    let types = declaration_types(ty, lookup);
    crate::record::encode(
        types
            .iter()
            .map(|(q, def)| (&q.namespace, crate::record::DeclarationRef::Type(def))),
    )
}

/// The number of declarations of the types `roots` and of the named types
/// that they reach that `lookup` holds, each counted once.
pub(crate) fn reachable_count(roots: &[QualifiedName], lookup: &dyn TypeLookup) -> usize {
    let mut seen = std::collections::BTreeSet::new();
    let mut found = 0;
    for ty in roots {
        crate::identity::walk(ty, lookup, &mut |q, def| {
            if !seen.insert(q.to_string()) {
                return false;
            }
            found += usize::from(def.is_some());
            true
        });
    }
    found
}

/// The content hash of a valid value, `sha256:<hex>` ([`crate::hash`]), or
/// the value's problems. `value` holds the content of its sensitive fields and columns as
/// plain JSON, and the hash includes it.
pub fn content_hash(
    value: &Value,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
) -> Result<String, Vec<ValueError>> {
    let errors = validate(value, ty, lookup);
    if !errors.is_empty() {
        return Err(errors);
    }
    let options = crate::hash::HashOptions {
        sensitive: crate::hash::SensitiveMode::Include,
        ..Default::default()
    };
    let hash = crate::hash::content_hash(Json::new(value), ty, lookup, &options);
    Ok(hash.expect("a hash that includes sensitive content"))
}

// --------------------------------------------------------------- documents

/// Writes a valid value as a document: the envelope first, `"$type"`,
/// `"$types"` (the version of every named type the value contains), and
/// `"$declarations"` (the [`crate::identity::value_declaration_hash`] of each),
/// then the fields in
/// declaration order, every absent field as `null`.
pub fn to_document(
    value: &Value,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
) -> Result<String, Vec<ValueError>> {
    let errors = validate(value, ty, lookup);
    if !errors.is_empty() {
        return Err(errors);
    }
    Ok(document_access(Json::new(value), ty, lookup))
}

/// Writes a valid value in any host form as a document, streamed.
pub fn document_access<'a, A: Access<'a>>(
    value: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
) -> String {
    let hash = |q: &QualifiedName| crate::identity::value_declaration_hash(q, lookup);
    document_with(value, ty, lookup, false, &hash)
}

/// The [`crate::identity::value_declaration_hash`] of a registered type,
/// which a host keeps between documents.
pub type HashOf<'a> = &'a dyn Fn(&QualifiedName) -> crate::identity::Digest;

/// [`document_access`]; with `declarations`, the document also holds, as
/// `"$ir"`, the IR documents of the types that the value contains and of those
/// that they reach.
pub fn document_with<'a, A: Access<'a>>(
    value: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    declarations: bool,
    hash: HashOf<'_>,
) -> String {
    let holds = JsonContent {
        declarations,
        ..JsonContent::default()
    };
    written_document(value, ty, lookup, holds, hash).0
}

/// What a document holds beside the plain content of a value.
#[derive(Debug, Clone, Copy, Default)]
pub struct JsonContent {
    /// The declarations of the value's types, as IR documents.
    pub declarations: bool,
    /// The content of the sensitive fields, which are otherwise refused.
    pub sensitive: bool,
    /// The path of each file and each directory. It can hold the name of a user, and a
    /// document without it gives a value without one.
    pub paths: bool,
}

/// [`document_with`], or the sensitive content that a document withholds: that of a
/// `sensitive` field at any depth, unless `holds` allows it, and the cells of a
/// sensitive column always, which leave R8 in its binary records alone.
pub fn document_unless_sensitive<'a, A: Access<'a>>(
    value: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    holds: JsonContent,
    hash: HashOf<'_>,
) -> Result<String, Sensitive> {
    let (text, found) = written_document(value, ty, lookup, holds, hash);
    match found.is_withheld(holds.sensitive) {
        true => Err(found),
        false => Ok(text),
    }
}

/// The document of a value, and the sensitive content that it holds.
fn written_document<'a, A: Access<'a>>(
    value: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    holds: JsonContent,
    hash: HashOf<'_>,
) -> (String, Sensitive) {
    // The body first, which collects the contained types.
    let mut e = Emitter::new(lookup, String::new(), false);
    e.paths = holds.paths;
    e.named_type(ty, value, None);
    let (body, sensitive) = (e.w.out, e.sensitive);
    let mut w = Writer::new(String::new(), false);
    w.begin_object();
    w.key("$type");
    w.string(&ty.to_string());
    w.key("$types");
    w.begin_object();
    for (k, v) in &e.contained {
        w.key(k);
        w.number(f64::from(*v));
    }
    w.end_object();
    let names = || {
        e.contained
            .keys()
            .filter_map(|k| QualifiedName::parse(k).ok())
    };
    w.key("$declarations");
    w.begin_object();
    for q in names() {
        w.key(&q.to_string());
        w.string(&hash(&q).to_string());
    }
    w.end_object();
    if holds.declarations {
        w.key("$ir");
        let writer = crate::ir::json::lenient_writer(lookup);
        let ir: Vec<Value> = (ir_documents(names(), lookup).iter())
            .map(|d| {
                let form = writer.document(d);
                let form = form.expect("the lenient writer writes every default");
                serde_json::to_value(form).expect("a form serializes")
            })
            .collect();
        w.value(&Value::Array(ir));
    }
    let mut out = w.out;
    if let Some(fields) = body.strip_prefix('{').and_then(|b| b.strip_suffix('}')) {
        if !fields.is_empty() {
            out.push(',');
            out.push_str(fields);
        }
    } else {
        // An enum value of unit variants is a string; the document holds it
        // under `"$value"`.
        out.push_str(",\"$value\":");
        out.push_str(&body);
    }
    out.push('}');
    (out, sensitive)
}

/// `(type, declarations) -> document`: the IR document of the type `ty` alone, its
/// namespace and its declaration, as JSON text; `None` for a type that `lookup` does not
/// declare.
pub fn type_document(ty: &QualifiedName, lookup: &dyn TypeLookup) -> Option<String> {
    let document = crate::ir::IrDocument {
        ir_version: crate::ir::IR_VERSION,
        namespace: ty.namespace.clone(),
        types: vec![lookup.find(ty)?.clone()],
        traits: Vec::new(),
        impls: Vec::new(),
        functions: Vec::new(),
        workflows: Vec::new(),
    };
    let form = crate::ir::json::lenient_writer(lookup).document(&document);
    let form = form.expect("the lenient writer writes every default");
    Some(serde_json::to_string(&form).expect("a form serializes"))
}

/// The IR documents of `names` and of the types that they reach, one per
/// namespace.
fn ir_documents(
    names: impl Iterator<Item = QualifiedName>,
    lookup: &dyn TypeLookup,
) -> Vec<crate::ir::IrDocument> {
    let mut seen = std::collections::BTreeMap::new();
    for q in names {
        crate::identity::walk(&q, lookup, &mut |q, def| {
            let fresh = !seen.contains_key(&q.to_string());
            if fresh {
                seen.insert(q.to_string(), def.map(|_| q.clone()));
            }
            fresh
        });
    }
    let mut out: Vec<crate::ir::IrDocument> = Vec::new();
    for q in seen.into_values().flatten() {
        let Some(def) = lookup.find(&q) else { continue };
        match out.iter_mut().find(|d| d.namespace == q.namespace) {
            Some(d) => d.types.push(def.clone()),
            None => out.push(crate::ir::IrDocument {
                ir_version: crate::ir::IR_VERSION,
                namespace: q.namespace.clone(),
                types: vec![def.clone()],
                traits: Vec::new(),
                impls: Vec::new(),
                functions: Vec::new(),
                workflows: Vec::new(),
            }),
        }
    }
    out
}

/// How a document is read.
#[derive(Clone, Copy)]
pub struct ReadOptions<'a> {
    /// Reads a document written under other declarations than the registered
    /// ones as one written under these.
    pub any_declaration: bool,
    /// The hashes of the registered declarations.
    pub hash: HashOf<'a>,
}

/// The members of a document's envelope beside `$type`.
pub(crate) struct Envelope<'a> {
    /// The versions of `$types`, by type; `None` for one that is not a whole
    /// number.
    pub(crate) versions: Vec<(&'a str, Option<u64>)>,
    /// The hashes of `$declarations`, by type, when the document holds it.
    pub(crate) declarations: Option<Vec<(&'a str, Option<&'a str>)>>,
    /// The IR documents of `$ir`.
    pub(crate) ir: Option<Value>,
}

impl Envelope<'_> {
    /// The error of the version of `name`, whose registered version is
    /// `current`.
    fn version(&self, name: &str, current: u32) -> Option<ValueError> {
        let path = format!("/$types/{}", pointer_token(name));
        let listed = self.versions.iter().find(|(n, _)| *n == name);
        let current_u64 = u64::from(current);
        match listed.and_then(|(_, v)| *v) {
            None => Some(document_error(
                "version_missing",
                &path,
                format!("`$types` does not record the version of `{name}`"),
            )),
            Some(v) if v == current_u64 => None,
            Some(v) if v < current_u64 => Some(document_error(
                "version_older",
                &path,
                format!(
                    "`{name}` is version {v} in the document, older than its declaration, {current}; read the document with the version of the package that declares version {v}, or write the document again from its source"
                ),
            )),
            Some(v) => Some(document_error(
                "version_newer",
                &path,
                format!(
                    "`{name}` is version {v} in the document, newer than its declaration, {current}; update the package that declares it"
                ),
            )),
        }
    }

    /// The errors of the declarations that the document was written under: a
    /// hash of `$declarations` that is no digest, at its place; of a type whose
    /// hash is another than the registered one's, its version, or what differs
    /// in `$ir`, or, without `$ir`, that the declaration differs. A document
    /// without `$declarations`, as one written by hand, claims none.
    fn check(&self, lookup: &dyn TypeLookup, options: ReadOptions<'_>) -> Vec<ValueError> {
        let mut errors = Vec::new();
        let Some(listed) = &self.declarations else {
            return errors;
        };
        let version = TypeDef::version;
        let mut other: Vec<(QualifiedName, crate::identity::Digest)> = Vec::new();
        let not_digest = |name: &str| {
            document_error(
                "document_form",
                &format!("/$declarations/{}", pointer_token(name)),
                "`$declarations` must hold a hash per type, `sha256:` and 64 lowercase hexadecimal digits".to_string(),
            )
        };
        for &(name, hash) in listed {
            let Some(hash) = hash.and_then(crate::identity::Digest::parse) else {
                errors.push(not_digest(name));
                continue;
            };
            let Ok(q) = QualifiedName::parse(name) else {
                continue;
            };
            let Some(def) = lookup.find(&q) else {
                continue;
            };
            if hash == (options.hash)(&q) {
                continue;
            }
            match self.version(name, version(def)) {
                Some(e) if e.code != "version_missing" => errors.push(e),
                _ => other.push((q, hash)),
            }
        }
        if other.is_empty() || options.any_declaration {
            return errors;
        }
        let path = "/$declarations";
        let Some(ir) = &self.ir else {
            // A type that holds another differs when it does, so a version that
            // differs is the reason for the rest.
            if errors.is_empty() {
                let names: Vec<String> = other.iter().map(|(q, _)| format!("`{q}`")).collect();
                let was = if names.len() == 1 { "was" } else { "were" };
                errors.push(document_error(
                    "declaration_changed",
                    path,
                    format!(
                        "{} {was} declared differently when the document was written. The document does not record how, so the difference is not known",
                        crate::problem::and_list(&names)
                    ),
                ));
            }
            return errors;
        };
        // The documents of `$ir` read as one set, a default of a type that
        // they do not declare by the registered types; a document that does
        // not read is refused at its place below `/$ir`.
        let made = match ir.as_array().map(|a| {
            let texts: Vec<String> = a.iter().map(Value::to_string).collect();
            crate::rules::DocumentSet::from_json(&texts, lookup)
        }) {
            Some(Ok(made)) => Some(made),
            Some(Err(e)) => {
                errors.extend(ir_errors(e));
                return errors;
            }
            None => None,
        };
        let Some(made) = made.filter(|m| {
            other
                .iter()
                .all(|(q, hash)| crate::identity::value_declaration_hash(q, m) == *hash)
        }) else {
            errors.push(document_error(
                "document_form",
                "/$ir",
                "`$ir` must hold the declarations that `$declarations` names".to_string(),
            ));
            return errors;
        };
        let mut seen = std::collections::BTreeSet::new();
        for (q, _) in &other {
            for c in crate::update::changes(q, &made, lookup, &crate::problem::Neutral) {
                let at = format!("{path}/{}", pointer_token(&c.type_name));
                if c.effect == crate::update::Effect::Meaning
                    && c.code != "version_changed"
                    && seen.insert((at.clone(), c.message.clone()))
                {
                    let message = format!(
                        "`{}` was declared differently when the document was written: {}",
                        c.type_name, c.message
                    );
                    let typed = c.typed.map(|p| {
                        phrase![
                            Part::TypeName(c.type_name),
                            " was declared differently when the document was written: ",
                            Part::Group(p.0),
                        ]
                    });
                    errors.push(ValueError {
                        problem: typed.map(crate::problem::Problem::Typed),
                        ..document_error("declaration_changed", &at, message)
                    });
                }
            }
        }
        errors
    }

    /// The errors of the named types that the value contains and the envelope
    /// does not list, or lists at another version, but those of `errors`.
    pub(crate) fn check_contained(&self, name: &str, current: u32, errors: &mut Vec<ValueError>) {
        if let Some(e) = self.version(name, current)
            && !errors.iter().any(|x| x.code == e.code && x.path == e.path)
        {
            errors.push(e);
        }
        if let Some(listed) = &self.declarations
            && !listed.iter().any(|(n, _)| *n == name)
        {
            errors.push(document_error(
                "declaration_missing",
                &format!("/$declarations/{}", pointer_token(name)),
                format!("`$declarations` does not record the declaration of `{name}`"),
            ));
        }
    }
}

/// The errors of the documents of `$ir` that do not read, at their places
/// below `/$ir`: each problem of a declaration with its code, such as
/// `rule_number` for a refused `{"$integer": n}` of a rule, and the fault of a
/// rule, which the host words; and a document that does not read as an IR
/// document, `document_form` at its position.
fn ir_errors(e: crate::ir::ReadError) -> Vec<ValueError> {
    use crate::ir::ReadError;
    let declaration = |d: crate::ir::DeclError, at: String| {
        let message = d.message_in(&crate::problem::Neutral);
        ValueError {
            problem: d.fault.map(crate::problem::Problem::Rule),
            ..document_error(d.code, &format!("{at}{}", d.path), message)
        }
    };
    match e {
        ReadError::Declaration(problems) => (problems.into_iter())
            .map(|d| declaration(d, "/$ir".to_string()))
            .collect(),
        ReadError::Document { index, error } => match *error {
            ReadError::Declaration(problems) => (problems.into_iter())
                .map(|d| declaration(d, format!("/$ir/{index}")))
                .collect(),
            other => vec![document_error(
                "document_form",
                &format!("/$ir/{index}"),
                other.to_string(),
            )],
        },
        other => vec![document_error("document_form", "/$ir", other.to_string())],
    }
}

pub(crate) fn document_error(code: &'static str, path: &str, message: String) -> ValueError {
    ValueError {
        code,
        path: path.to_string(),
        rule: None,
        rule_index: None,
        message,
        diagnosis: None,
        ..Default::default()
    }
}

/// `error -> sentence`: the fault of a text that is no JSON document: the end
/// of the text, with its line and column, where the document is incomplete
/// there, and otherwise the parser's own words.
pub(crate) fn json_fault(e: &serde_json::Error) -> String {
    if e.is_eof() {
        format!(
            "the text must be a JSON document, and it ends before the document is complete (line {}, column {})",
            e.line(),
            e.column()
        )
    } else {
        format!("the text must be a JSON document: {e}")
    }
}

/// The error of a document at `path` that lacks what `must` states, which the
/// host's function that writes documents gives it.
fn member_missing(path: &str, must: crate::rules::fault::Phrase) -> ValueError {
    let mut parts = must.0;
    parts.extend([
        Part::Words(", as "),
        Part::Function("R8::to_json"),
        Part::Words(" writes it"),
    ]);
    let phrase = crate::rules::fault::Phrase(parts);
    let message = phrase.text(&crate::problem::Neutral);
    ValueError {
        problem: Some(crate::problem::Problem::Typed(phrase)),
        ..document_error("document_form", path, message)
    }
}

/// The error of a document that names no type.
fn type_missing() -> ValueError {
    member_missing(
        "/$type",
        phrase!["a document must name its type in ", Part::Token("$type")],
    )
}

/// The error of a document without the versions of its types.
fn versions_missing() -> ValueError {
    member_missing(
        "/$types",
        phrase![
            "a document must hold the version of each type in ",
            Part::Token("$types")
        ],
    )
}

/// Reads a document of type `ty`: checks the envelope, validates the value,
/// and returns its normalized form. `"$type"` names `ty`, and `"$types"`
/// holds the current version of every named type the value contains; a
/// document of a lower version does not read (`version_older`).
pub fn read_document(
    text: &str,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
) -> Result<Value, Vec<ValueError>> {
    let hash = |q: &QualifiedName| crate::identity::value_declaration_hash(q, lookup);
    let options = ReadOptions {
        any_declaration: false,
        hash: &hash,
    };
    read_document_with(
        text,
        ty,
        lookup,
        &mut crate::validate::RuleCache::new(),
        options,
    )
}

/// [`read_document`] with compiled rules kept in `cache`, which is valid for
/// `lookup` while it is unchanged, and with options, such as the hashes of the
/// declarations that a host keeps.
pub fn read_document_with(
    text: &str,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    cache: &mut crate::validate::RuleCache,
    options: ReadOptions<'_>,
) -> Result<Value, Vec<ValueError>> {
    // The tree refuses a member that repeats, of which a `Value` keeps the last.
    let read: crate::tree::Exact = serde_json::from_str(text)
        .map_err(|e| vec![document_error("document_json", "", json_fault(&e))])?;
    let mut doc = serde_json::to_value(&read.0).expect("a tree serializes");
    let Some(m) = doc.as_object_mut() else {
        return Err(vec![document_error(
            "document_form",
            "",
            "a document must be a JSON object".to_string(),
        )]);
    };
    let mut errors = Vec::new();
    match m.get("$type").and_then(Value::as_str) {
        Some(t) if t == ty.to_string() => {}
        Some(t) => errors.push(document_error(
            "document_type",
            "/$type",
            format!(
                "the document must hold {}, not {}",
                type_words(&ty.to_string()),
                type_words(t)
            ),
        )),
        None => errors.push(type_missing()),
    }
    let Some(Value::Object(versions)) = m.shift_remove("$types") else {
        errors.push(versions_missing());
        return Err(errors);
    };
    let declarations = m.shift_remove("$declarations");
    let envelope = Envelope {
        versions: versions
            .iter()
            .map(|(k, v)| (k.as_str(), v.as_u64()))
            .collect(),
        declarations: match &declarations {
            Some(Value::Object(d)) => {
                Some(d.iter().map(|(k, v)| (k.as_str(), v.as_str())).collect())
            }
            Some(_) => {
                errors.push(document_error(
                    "document_form",
                    "/$declarations",
                    "`$declarations` must hold a hash per type".to_string(),
                ));
                None
            }
            None => None,
        },
        ir: m.shift_remove("$ir"),
    };
    errors.extend(envelope.check(lookup, options));
    // The value moves out of the document: `$value`, or the document itself.
    let value = match m.remove("$value") {
        Some(v) => v,
        None => doc,
    };
    let validation = crate::validate::validate_with_cache(&value, ty, lookup, cache);
    if !validation.is_empty() {
        errors.extend(validation);
        return Err(errors);
    }
    // The envelope's members leave a document that is its own value.
    let mut value = value;
    if let Value::Object(m) = &mut value {
        m.shift_remove("$type");
    }
    // A value already in normalized form, such as a document R8 wrote, is
    // used as read: the emitter's stream is compared with it, building
    // nothing. Any other value is normalized through the emitter's text, one
    // tree at a time: the source is freed before the normalized text is read.
    let mut same = Emitter::with_sink(lookup, SameSink::new(&value));
    same.paths = true;
    same.named_type(ty, Json::new(&value), None);
    let (is_same, contained) = (same.w.same(), std::mem::take(&mut same.contained));
    let (normalized, contained) = if is_same {
        (value, contained)
    } else {
        let mut e = Emitter::new(lookup, String::new(), false);
        e.paths = true;
        e.named_type(ty, Json::new(&value), None);
        drop(value);
        let normalized: Value = serde_json::from_str(&e.w.out).expect("the emitter writes JSON");
        (normalized, e.contained)
    };
    for (name, current) in contained {
        envelope.check_contained(&name, current, &mut errors);
    }
    if errors.is_empty() {
        Ok(normalized)
    } else {
        Err(errors)
    }
}

// ------------------------------------------------------------- tree reads

/// A field type through which a value can hold a named type.
pub(crate) fn holds_named_type(ft: &FieldType) -> bool {
    match ft {
        FieldType::Named { .. } | FieldType::Dyn { .. } | FieldType::Subtype { .. } => true,
        FieldType::Option { inner, .. } | FieldType::AllowMissing { inner, .. } => {
            holds_named_type(inner)
        }
        FieldType::Vec { element, .. } => holds_named_type(element),
        FieldType::BtreeMap { value, .. } | FieldType::IndexMap { value, .. } => {
            holds_named_type(value)
        }
        _ => false,
    }
}

/// The named types a valid value of `ft` contains, with their versions, as
/// the emitter records them: a named type, a `dyn()` value's implementor, and
/// a newtype variant's struct. The walk enters only the fields through which
/// a named type can be held.
pub(crate) fn collect_contained_types<'a, A: Access<'a>>(
    v: A,
    ft: &FieldType,
    lookup: &dyn TypeLookup,
    out: &mut std::collections::BTreeMap<String, u32>,
) {
    if v.is_absent() || !holds_named_type(ft) {
        return;
    }
    match ft {
        FieldType::Option { inner, .. } | FieldType::AllowMissing { inner, .. } => {
            collect_contained_types(v, inner, lookup, out)
        }
        FieldType::Vec { element, .. } => {
            for i in 0..v.vec(element).unwrap_or(0) {
                collect_contained_types(v.item(i), element, lookup, out);
            }
        }
        FieldType::BtreeMap { value, .. } | FieldType::IndexMap { value, .. } => {
            let ordered = matches!(ft, FieldType::IndexMap { .. });
            v.each_entry(value, ordered, |_, e| {
                if let Ok((_, x)) = e {
                    collect_contained_types(x, value, lookup, out);
                }
            });
        }
        FieldType::Named { name } => collect_contained_types_in_named(v, name, lookup, out),
        FieldType::Dyn { .. } | FieldType::Subtype { .. } => {
            if let Some(Ok((ty, _))) = crate::access::concrete(v, ft, lookup) {
                collect_contained_types_in_named(v, &ty, lookup, out);
            }
        }
        _ => {}
    }
}

fn collect_contained_types_in_named<'a, A: Access<'a>>(
    v: A,
    name: &QualifiedName,
    lookup: &dyn TypeLookup,
    out: &mut std::collections::BTreeMap<String, u32>,
) {
    let Some(def) = lookup.find(name) else { return };
    match def {
        TypeDef::Struct(s) => {
            out.insert(name.to_string(), s.version);
            // By position first: a form that holds members in declared order
            // reads each without a search by name.
            for (i, f) in s.fields.iter().enumerate() {
                collect_contained_types(v.member_at(i, f.name.as_str()), &f.ty, lookup, out);
            }
        }
        TypeDef::Enum(e) => {
            out.insert(name.to_string(), e.version);
            let Ok(variant) = v.variant(name, e) else {
                return;
            };
            let Some(Ok(held)) = e.variant(&variant).map(|x| x.content(lookup)) else {
                return;
            };
            if let Some((of, s)) = held.of {
                out.insert(of.to_string(), s.version);
            }
            for (i, f) in held.fields.iter().enumerate() {
                collect_contained_types(v.member_at(i, f.name.as_str()), &f.ty, lookup, out);
            }
        }
        TypeDef::Table(t) => {
            out.insert(name.to_string(), t.version);
        }
    }
}

/// A field type through which a value can hold a field with a default.
fn holds_defaults(ft: &FieldType) -> bool {
    holds_named_type(ft)
}

/// Gives each field of `t`, a valid value of `ft`, that has a default its
/// default where its member is omitted, at every depth, a default given
/// included: the normalization of
/// a document's value on read, which the emitter applies when it writes
/// (`access::takes_default()`). A `null` member, valid at an option alone,
/// stays the option's missing value.
pub fn fill_defaults(t: &mut Tree, ft: &FieldType, lookup: &dyn TypeLookup) {
    if matches!(t, Tree::Null) || !holds_defaults(ft) {
        return;
    }
    match ft {
        FieldType::Option { inner, .. } | FieldType::AllowMissing { inner, .. } => {
            fill_defaults(t, inner, lookup)
        }
        FieldType::Vec { element, .. } => {
            if let Tree::Array(items) = t {
                for x in items.iter_mut() {
                    fill_defaults(x, element, lookup);
                }
            }
        }
        FieldType::BtreeMap { value, .. } => {
            if let Tree::Object(m) = t {
                for (_, x) in m.iter_mut() {
                    fill_defaults(x, value, lookup);
                }
            }
        }
        FieldType::IndexMap { value, .. } => {
            if let Tree::Array(pairs) = t {
                for p in pairs.iter_mut() {
                    if let Some(m) = p.members_mut()
                        && let Some((_, x)) = m.iter_mut().find(|(k, _)| &**k == "value")
                    {
                        fill_defaults(x, value, lookup);
                    }
                }
            }
        }
        FieldType::Named { name } => fill_named_type(t, name, lookup),
        FieldType::Dyn { .. } | FieldType::Subtype { .. } => {
            let found =
                crate::access::concrete(crate::access::JsonOf::of(TreeRef::new(t)), ft, lookup);
            if let Some(Ok((ty, _))) = found {
                fill_named_type(t, &ty, lookup);
            }
        }
        _ => {}
    }
}

fn fill_named_type(t: &mut Tree, name: &QualifiedName, lookup: &dyn TypeLookup) {
    let Some(def) = lookup.find(name) else { return };
    let variant = match (def, &*t) {
        (TypeDef::Enum(e), Tree::Object(_)) => match t.get(e.tag.as_str()) {
            Some(Tree::Str(s)) => Some(String::from(&**s)),
            _ => None,
        },
        _ => None,
    };
    // A column has no default.
    let Some(fields) = def.fields(variant.as_deref(), lookup) else {
        return;
    };
    let Some(members) = t.members_mut() else {
        return;
    };
    // The member of each field: at the field's position where the members
    // keep declared order, and otherwise through an index of their names,
    // which a document holds once each.
    let index = crate::name_index::NameIndex::new(members.len());
    let positions: Vec<Option<usize>> = fields
        .iter()
        .enumerate()
        .map(|(i, f)| match members.get(i) {
            Some((k, _)) if **k == *f.name.as_str() => Some(i),
            _ => index.find(f.name.as_str(), |j| &*members[j].0).first(),
        })
        .collect();
    let mut added: Vec<(Box<str>, Tree)> = Vec::new();
    for (f, at) in fields.iter().zip(positions) {
        match at {
            Some(i) => fill_defaults(&mut members[i].1, &f.ty, lookup),
            None => {
                if let Some(Ok(mut d)) = f.default.as_deref().map(|d| d.to_tree(&f.ty, lookup)) {
                    fill_defaults(&mut d, &f.ty, lookup);
                    added.push((f.name.as_str().into(), d));
                }
            }
        }
    }
    if !added.is_empty() {
        let mut all = std::mem::take(members).into_vec();
        all.extend(added);
        *members = all.into_boxed_slice();
    }
}

/// Reads a document of the type `ty` into a compact [`Tree`] under
/// `options`: the value of `$value`, or the document without its envelope,
/// validated, with each absent field that has a default given its default
/// ([`fill_defaults`]), and its `$types` checked against the contained types'
/// declarations. The read holds the document's text and one tree; a run of
/// numbers takes 8 B an item.
pub fn read_tree_with(
    text: &str,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    cache: &mut crate::validate::RuleCache,
    options: ReadOptions<'_>,
) -> Result<Tree, Vec<ValueError>> {
    let doc: Tree = serde_json::from_str(text)
        .map_err(|e| vec![document_error("document_json", "", json_fault(&e))])?;
    let Tree::Object(members) = doc else {
        return Err(vec![document_error(
            "document_form",
            "",
            "a document must be a JSON object".to_string(),
        )]);
    };
    let mut errors = Vec::new();
    let mut members = members.into_vec();
    let take = |members: &mut Vec<(Box<str>, Tree)>, key: &str| {
        members
            .iter()
            .rposition(|(k, _)| &**k == key)
            .map(|i| members.remove(i).1)
    };
    match take(&mut members, "$type") {
        Some(Tree::Str(t)) if *t == *ty.to_string() => {}
        Some(Tree::Str(t)) => errors.push(document_error(
            "document_type",
            "/$type",
            format!(
                "the document must hold {}, not {}",
                type_words(&ty.to_string()),
                type_words(&t)
            ),
        )),
        _ => errors.push(type_missing()),
    }
    let Some(versions @ Tree::Object(_)) = take(&mut members, "$types") else {
        errors.push(versions_missing());
        return Err(errors);
    };
    let declarations = take(&mut members, "$declarations");
    let ir = take(&mut members, "$ir");
    let envelope = Envelope {
        versions: match &versions {
            Tree::Object(m) => m
                .iter()
                .map(|(k, v)| {
                    let v = match v {
                        Tree::Num(n) => n.as_u64(),
                        _ => None,
                    };
                    (&**k, v)
                })
                .collect(),
            _ => Vec::new(),
        },
        declarations: match &declarations {
            Some(Tree::Object(m)) => Some(
                m.iter()
                    .map(|(k, v)| {
                        let v = match v {
                            Tree::Str(s) => Some(&**s),
                            _ => None,
                        };
                        (&**k, v)
                    })
                    .collect(),
            ),
            Some(_) => {
                errors.push(document_error(
                    "document_form",
                    "/$declarations",
                    "`$declarations` must hold a hash per type".to_string(),
                ));
                None
            }
            None => None,
        },
        ir: ir.map(|t| serde_json::to_value(t).expect("a tree serializes")),
    };
    errors.extend(envelope.check(lookup, options));
    let mut value = match take(&mut members, "$value") {
        Some(v) => v,
        None => Tree::Object(members.into_boxed_slice()),
    };
    let validation = crate::validate::validate_access(
        crate::access::JsonOf::of(TreeRef::new(&value)),
        ty,
        lookup,
        cache,
    );
    if !validation.is_empty() {
        errors.extend(validation);
        return Err(errors);
    }
    let named = FieldType::Named { name: ty.clone() };
    fill_defaults(&mut value, &named, lookup);
    let mut found = std::collections::BTreeMap::new();
    collect_contained_types(
        crate::access::JsonOf::of(TreeRef::new(&value)),
        &named,
        lookup,
        &mut found,
    );
    for (name, current) in found {
        envelope.check_contained(&name, current, &mut errors);
    }
    if errors.is_empty() {
        Ok(value)
    } else {
        Err(errors)
    }
}
