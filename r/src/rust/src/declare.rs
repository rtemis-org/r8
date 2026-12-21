//! The registry of declarations, and the conversion of declarations built in
//! R to the IR of `rtemis-r8`.
//!
//! The registry lives in this shared object only: one `DocumentSet`, one IR
//! document per namespace. Declaring a type checks it against the registry
//! and, when it passes, adds it or replaces the type of the same name, so
//! re-evaluating a declaration, as `devtools::load_all()` does, replaces it.

use std::sync::{Arc, OnceLock};

use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use rtemis_r8::canonical::canonical_text;
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::diagnostic::records::RecordHolder;
use rtemis_r8::ir::json::forms::DocumentForm;
use rtemis_r8::ir::{IR_VERSION, IrDocument, Logic, TypeDef};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::registry::{Registry, SaveToken};
use rtemis_r8::rules::DocumentSet;
use serde_json::{Map, Value};

/// The session's registry (`rtemis_r8::registry`). Readers take a
/// [`snapshot`]; no lock is held outside the registry's own calls.
pub(crate) fn registry() -> &'static Registry {
    static REGISTRY: OnceLock<Registry> = OnceLock::new();
    REGISTRY.get_or_init(Registry::new)
}

/// The registry's documents as they stand.
pub(crate) fn snapshot() -> Result<Arc<Snapshot>> {
    Ok(registry().snapshot())
}

fn fail(message: impl Into<String>) -> Error {
    Error::Other(message.into())
}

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

/// The JSON text of an expression of the rule dialect in R8's JSON form: an
/// integer as `{"$integer": n}` and a double as a plain number.
/// spec: R8/cleanup#the-json-form-of-a-number-without-a-declared-type
///
/// @param x The expression, as `rule()` builds it.
/// @return Character: The JSON text.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_logic_json(x: Robj) -> Result<String> {
    let e: Logic = crate::irde::from_r(unsafe { x.get() }).map_err(|e| fail(e.to_string()))?;
    serde_json::to_string(&e).map_err(|e| fail(e.to_string()))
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

/// Checks a type declaration in its namespace and registers it.
///
/// Returns a list with the code, path, and message of each problem; an empty
/// list means the declaration passed and is registered.
///
/// @param ir List: The type's declaration, as the declaration functions build
///   it, read by the IR types' derives (`irde`).
/// @param namespace Character: The namespace.
/// @return List: The problems, as character vectors `code`, `path`, `message`;
///   or the `r8_refused` list of the registry's refusal.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_declare_type(ir: Robj, namespace: crate::utf8::Utf8) -> Result<List> {
    with_declaration(&ir, |def: TypeDef| {
        Ok(declare_type(def, &namespace)?.map_or_else(|r| r, |(p, _)| p))
    })
}

/// Declares by `declare` the declaration that the R object `ir` holds, read
/// against the registry's snapshot; a declaration that does not read, its
/// structure (`declaration_not_read`), its defaults, or its rules, gives the list of
/// its problems, as a declaration's check reports its own.
/// spec: R8/class-system#rules
fn with_declaration<T: rtemis_r8::ir::Mirrored>(
    ir: &Robj,
    declare: impl FnOnce(T) -> Result<List>,
) -> Result<List> {
    crate::irde::declaration_or_problems(unsafe { ir.get() }, &*registry().snapshot())
        .map_or_else(|problems| Ok(problems_list(&problems)), declare)
}

/// A declaration's outcome, or the `r8_refused` list of the registry's
/// refusal, which the R caller raises through `unwrap()`; the binding's error
/// outside.
pub(crate) type Registered<T> = Result<std::result::Result<T, List>>;

/// The `r8_refused` list of the registry's error `e` (`RegistryError::record()`);
/// `table::refusal()` builds a list, so the conversion holds.
fn refused<T: From<List>>(e: rtemis_r8::registry::RegistryError) -> T {
    T::from(List::try_from(crate::table::refusal(&e.record(&RSyntax))).unwrap())
}

/// The value of `$r`, a `Result`; for its error `e`, the function returns
/// `Ok($wrap(e))`, such as the registry's refusal to its R caller.
#[rustfmt::skip]
macro_rules! ok_or_return {
    ($r:expr, $wrap:expr) => { match $r { Ok(out) => out, Err(e) => return Ok($wrap(e)) } };
}
pub(crate) use ok_or_return;

/// Checks the type declaration `def` in its namespace and registers it, as
/// `r8_declare_type()` does; the problems, and the qualified names of the
/// structs the declaration leaves stale.
pub(crate) fn declare_type(def: TypeDef, namespace: &str) -> Registered<(List, Vec<String>)> {
    let ns = Name::new(namespace).map_err(|e| fail(e.to_string()))?;
    let out = ok_or_return!(registry().declare_type(&ns, def), |e| Err(refused(e)));
    if out.changed {
        crate::construct::record_registry_change();
    }
    let stale = out.stale.iter().map(|q| q.to_string()).collect();
    Ok(Ok((problems_list(&out.problems), stale)))
}

/// The JSON Schema (draft 2020-12) of the values of the registered type
/// `name` (`value_schema::json_schema_with()`).
///
/// @param name Character: The qualified type name.
/// @param closed Logical: Write each `type_dyn()` field as the closed list of the
///   registered implementors, and each `type_subtype()` field as the struct and
///   its registered descendants.
/// @return Character: The schema as indented JSON text.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_type_schema(name: crate::utf8::Utf8, closed: bool) -> Result<String> {
    let name: &str = &name;
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let docs = registry().snapshot();
    if rtemis_r8::rules::TypeLookup::find(&*docs, &q).is_none() {
        return Err(fail(format!("`{name}` is not registered")));
    }
    let schema = rtemis_r8::value_schema::json_schema_with(&q, &*docs, closed);
    serde_json::to_string_pretty(&schema).map_err(|e| fail(e.to_string()))
}

/// The qualified names of the stale structs: those whose inherited fields or
/// rules disagree with their parent's, or whose parent is stale.
///
/// @param namespaces Character: When not empty, only the stale structs
///   outside these namespaces that descend from a type in them.
/// @return Character: The names, sorted.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_stale_types(namespaces: crate::utf8::Utf8s) -> Vec<String> {
    let namespaces: Vec<String> = namespaces.to_vec();
    use rtemis_r8::rules::TypeLookup;
    let docs = registry().snapshot();
    let within = |q: &QualifiedName| namespaces.iter().any(|n| n == q.namespace.as_str());
    docs.stale_types()
        .into_iter()
        .filter(|q| namespaces.is_empty() || (!within(q) && docs.ancestors(q).iter().any(within)))
        .map(|q| q.to_string())
        .collect()
}

/// The IR document of one registered type: its namespace and its
/// declaration.
///
/// @param name Character: The qualified name, `namespace::Type`.
/// @return Character: The IR document as JSON text; or for a type that the
///   registry does not hold, the refusal `unknown_type` of class `r8_refused`
///   (`unknown_type()`), which `r8to_json()` raises.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_type_document(name: crate::utf8::Utf8) -> Result<Robj> {
    let name: &str = &name;
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let reg = registry().snapshot();
    let Some(def) = rtemis_r8::rules::TypeLookup::find(&*reg, &q).cloned() else {
        return Ok(unknown_type(name));
    };
    let doc = IrDocument {
        ir_version: IR_VERSION,
        namespace: q.namespace,
        types: vec![def],
        traits: Vec::new(),
        impls: Vec::new(),
        functions: Vec::new(),
    };
    Ok(doc.to_json(&*reg).map_err(|e| fail(e.to_string()))?.into())
}

/// A declaration's problems as character vectors, with paths relative to the
/// declaration: each one's code, path, and message in R's syntax, and the
/// name that a rule reads and that is no field in scope, no typed parameter,
/// or no column of the table, `""` for another problem, which
/// `declaration_failed()` suggests as `val(name)`.
pub(crate) fn problems_list(problems: &[rtemis_r8::ir::DeclError]) -> List {
    let code: Vec<String> = problems.iter().map(|e| e.code.to_string()).collect();
    let path: Vec<String> = problems.iter().map(|e| e.path.clone()).collect();
    let message: Vec<String> = problems.iter().map(|e| e.message_in(&RSyntax)).collect();
    let variable: Vec<&str> = problems
        .iter()
        .map(|e| e.fault.as_ref().and_then(|f| f.variable()).unwrap_or(""))
        .collect();
    list!(
        code = code,
        path = path,
        message = message,
        variable = variable
    )
}

/// Checks a trait declaration in its namespace and registers it.
///
/// @param ir List: The trait's declaration, as `new_trait()` builds it.
/// @param namespace Character: The namespace.
/// @return List: The problems, as character vectors `code`, `path`, `message`;
///   or the `r8_refused` list of the registry's refusal.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_declare_trait(ir: Robj, namespace: crate::utf8::Utf8) -> Result<List> {
    with_declaration(&ir, |def: rtemis_r8::ir::TraitDef| {
        declare_trait(def, &namespace)
    })
}

/// Checks the trait declaration `def` in its namespace and registers it, as
/// `r8_declare_trait()` does.
pub(crate) fn declare_trait(def: rtemis_r8::ir::TraitDef, namespace: &str) -> Result<List> {
    let ns = Name::new(namespace).map_err(|e| fail(e.to_string()))?;
    let out = ok_or_return!(registry().declare_trait(&ns, def), refused);
    if out.changed {
        crate::construct::record_registry_change();
    }
    Ok(problems_list(&out.problems))
}

/// Checks a function declaration in its namespace and registers it.
///
/// @param ir List: The function's declaration, as `new_function()` builds it.
/// @param namespace Character: The namespace of the declaring code.
/// @return List: `code`, `path`, and `message` of each problem; or the
///   `r8_refused` list of the registry's refusal.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_declare_function(ir: Robj, namespace: crate::utf8::Utf8) -> Result<List> {
    let namespace: &str = &namespace;
    with_declaration(&ir, |def: rtemis_r8::ir::FunctionDef| {
        let ns = Name::new(namespace).map_err(|e| fail(e.to_string()))?;
        let out = ok_or_return!(registry().declare_function(&ns, def), refused);
        if out.changed {
            crate::construct::record_registry_change();
        }
        Ok(problems_list(&out.problems))
    })
}

/// The IR document of a registered function, as JSON text: its namespace and
/// its declaration.
///
/// @param name Character: The qualified name, `namespace::f`.
/// @return Character: The IR document.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_function_document(name: crate::utf8::Utf8) -> Result<String> {
    let name: &str = &name;
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let reg = registry().snapshot();
    let def = rtemis_r8::rules::TypeLookup::function_of(&*reg, &q)
        .cloned()
        .ok_or_else(|| fail(format!("`{name}` is not a registered function")))?;
    let doc = IrDocument {
        ir_version: IR_VERSION,
        namespace: q.namespace,
        types: Vec::new(),
        traits: Vec::new(),
        impls: Vec::new(),
        functions: vec![def],
    };
    doc.to_json(&*reg).map_err(|e| fail(e.to_string()))
}

/// The IR of a field type, as JSON text.
///
/// @param type An `r8_field_type`.
/// @return Character: The IR of the field type.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_field_type_json(r#type: Robj) -> Result<String> {
    let ty: rtemis_r8::ir::FieldType = crate::irde::from_r(unsafe { r#type.get() })
        .map_err(|e| fail(format!("the field type does not read: {e}")))?;
    serde_json::to_string_pretty(&ty).map_err(|e| fail(e.to_string()))
}

/// The default of a constructor's formal of a field of the type `type`
/// without a default: R's form of the missing value of an option of a scalar
/// type, such as `NA_real_` or `as.Date(NA)`, and `NULL` for another type.
///
/// @param type List: The IR of a field type.
/// @return The formal's default.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_missing_formal(r#type: Robj) -> Result<Robj> {
    let ty: rtemis_r8::ir::FieldType = crate::irde::from_r(unsafe { r#type.get() })
        .map_err(|e| fail(format!("the field type does not read: {e}")))?;
    Ok(match &ty {
        rtemis_r8::ir::FieldType::Option { inner, .. } if inner.is_scalar() => {
            crate::construct::missing_formal(inner)
        }
        _ => ().into(),
    })
}

/// The declaration record of a registered function, with the types that it
/// names.
///
/// @param name Character: The qualified name, `namespace::f`.
/// @return Raw: The record.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_function_record(name: crate::utf8::Utf8) -> Result<Robj> {
    let name: &str = &name;
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let bytes = registry()
        .function_record(&q)
        .ok_or_else(|| fail(format!("`{name}` is not a registered function")))?;
    Ok(Robj::from(bytes.as_slice()))
}

/// The declaration of a registered function as R lists (`irser`), or `NULL`.
///
/// @param name Character: The qualified name, `namespace::f`.
/// @return List: The declaration.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_function_ir(name: crate::utf8::Utf8) -> Result<Robj> {
    let name: &str = &name;
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let reg = registry().snapshot();
    match rtemis_r8::rules::TypeLookup::function_of(&*reg, &q) {
        Some(f) => crate::irser::declaration_to_r(f, &*reg).map_err(|e| fail(e.to_string())),
        None => Ok(().into()),
    }
}

/// The rules `rules` as `r8rules()` gives them: a list of `rule()` values
/// named by their IDs, `""` for a rule without one; unnamed where no rule has an
/// ID.
pub(crate) fn rules_r(rules: &[rtemis_r8::ir::RuleDef]) -> Result<Robj> {
    let values = rules
        .iter()
        .map(|r| {
            let mut out = crate::irser::to_r(r).map_err(|e| fail(e.to_string()))?;
            out.set_class(["r8_rule"])?;
            Ok(out)
        })
        .collect::<Result<Vec<Robj>>>()?;
    let mut out: Robj = List::from_values(values).into();
    if rules.iter().any(|r| r.id.is_some()) {
        let names: Vec<&str> = rules
            .iter()
            .map(|r| r.id.as_ref().map_or("", |n| n.as_str()))
            .collect();
        out.set_names(names)?;
    }
    Ok(out)
}

/// `r8rules()` of a declaration: its rules, in the order of the core's
/// `rules::rules_of()`, as `rules_r()` converts them.
/// spec: R8/class-system#the-rules-of-a-declaration
///
/// @param kind Character \{"type", "function", "method"\}: The kind of the
///   declaration.
/// @param name Character: The qualified name of the type, of the function, or
///   of the trait of the method.
/// @param member Character or `NULL`: The variant of an enum, or the method.
/// @return List; `NULL` where the registry does not hold the declaration.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_rules_of(
    kind: crate::utf8::Utf8,
    name: crate::utf8::Utf8,
    member: Nullable<crate::utf8::Utf8>,
) -> Result<Robj> {
    use rtemis_r8::rules::{Declared, rules_of};
    let q = QualifiedName::parse(&name).map_err(|e| fail(e.to_string()))?;
    let member = match &member {
        Nullable::NotNull(m) => Some(&**m),
        Nullable::Null => None,
    };
    let of = match &*kind {
        "type" => Declared::Type {
            name: &q,
            variant: member,
        },
        "function" => Declared::Function(&q),
        "method" => Declared::Method {
            of: &q,
            method: member.unwrap_or_default(),
        },
        other => return Err(fail(format!("`{other}` is not a kind of declaration"))),
    };
    match rules_of(of, &*registry().snapshot()) {
        Some(rules) => rules_r(&rules),
        None => Ok(().into()),
    }
}

/// `r8rules()` of a table type without a name, `type_table()`.
///
/// @param type An `r8_field_type`.
/// @return List; `NULL` for a field type other than `type_table()`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_field_type_rules(r#type: Robj) -> Result<Robj> {
    // `type_matrix()` without arguments is no field type of the core's.
    match crate::irde::from_r(unsafe { r#type.get() }) {
        Ok(rtemis_r8::ir::FieldType::Table { rules, .. }) => rules_r(&rules),
        _ => Ok(().into()),
    }
}

/// Registers an impl in its namespace; an impl of the same trait for the same
/// type replaces it.
///
/// @param ir List: The impl's declaration, as `impl()` builds it.
/// @param namespace Character: The namespace of the declaring code.
/// @return NULL; or the `r8_refused` list of the registry's refusal.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_declare_impl(ir: Robj, namespace: crate::utf8::Utf8) -> Result<Robj> {
    let namespace: &str = &namespace;
    let def: rtemis_r8::ir::ImplDef =
        crate::irde::declaration_from_r(unsafe { ir.get() }, &*registry().snapshot())
            .map_err(|e| fail(format!("the impl does not read: {e}")))?;
    Ok(declare_impl(def, namespace)?.map_or_else(Robj::from, |()| ().into()))
}

/// Registers the impl `def` in its namespace, as `r8_declare_impl()` does;
/// an impl whose trait's tag values it makes ambiguous is an error.
pub(crate) fn declare_impl(def: rtemis_r8::ir::ImplDef, namespace: &str) -> Registered<()> {
    let ns = Name::new(namespace).map_err(|e| fail(e.to_string()))?;
    let out = ok_or_return!(registry().declare_impl(&ns, def), |e| Err(refused(e)));
    if out.changed {
        crate::construct::record_registry_change();
    }
    if !out.problems.is_empty() {
        let lines: Vec<String> = out.problems.iter().map(|p| p.to_string()).collect();
        return Err(fail(lines.join("\n")));
    }
    Ok(Ok(()))
}

/// Claims a namespace for the package that declares into it.
///
/// The first package to declare into a namespace owns it; a declaration by
/// another package is refused. Code outside a package (`package = ""`) owns
/// no namespace, and a package may claim a namespace such code declared
/// into.
///
/// @param namespace Character: The namespace.
/// @param package Character: The declaring package, or `""` outside a package.
/// @return Character: `""` when the claim holds, otherwise the owning package.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_claim_namespace(namespace: crate::utf8::Utf8, package: crate::utf8::Utf8) -> Result<String> {
    let namespace: &str = &namespace;
    let package: &str = &package;
    claim_namespace(namespace, package)
}

/// Claims `namespace` for `package`, as `r8_claim_namespace()` does: the
/// owner that holds it already, or `""`.
pub(crate) fn claim_namespace(namespace: &str, package: &str) -> Result<String> {
    Ok(registry().claim(namespace, package).unwrap_or_default())
}

/// The namespaces a package owns.
///
/// @param package Character: The package.
/// @return Character: The namespaces, sorted.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_package_namespaces(package: crate::utf8::Utf8) -> Result<Vec<String>> {
    let package: &str = &package;
    Ok(registry().namespaces_of(package))
}

/// The problems of whole namespaces, each document checked once: what a
/// declaration's own check cannot see, such as a rule that reads a field of
/// a type declared again without that field.
///
/// The impls of these namespaces are also checked against the registry,
/// and two impls of one trait that make a call ambiguous are reported when
/// one belongs to these namespaces and the other to them or to `imports`.
///
/// @param namespaces Character: The namespaces.
/// @param imports Character: The namespaces of the packages the package
///   imports.
/// @return List: The problems, as character vectors `namespace`, `code`,
///   `path`, and `message`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_check_namespaces(
    namespaces: Robj,
    #[extendr(default = "character()")] imports: Robj,
) -> Result<List> {
    let namespaces =
        crate::text::str_vec(&namespaces).ok_or_else(|| fail("`namespaces` is character"))?;
    let imports = crate::text::str_vec(&imports).unwrap_or_default();
    let (mut ns, mut code, mut path, mut message) = (vec![], vec![], vec![], vec![]);
    for (n, e) in registry().check_namespaces_with(&namespaces, &imports) {
        ns.push(n);
        code.push(e.code.to_string());
        message.push(e.message_in(&RSyntax));
        path.push(e.path);
    }
    Ok(list!(
        namespace = ns,
        code = code,
        path = path,
        message = message
    ))
}

/// The impls of a trait and the dispatched-position count of the trait, from
/// the registry's snapshot.
fn trait_impls(
    docs: &DocumentSet,
    tr: &QualifiedName,
) -> Result<(usize, Vec<(Name, rtemis_r8::ir::ImplDef)>)> {
    use rtemis_r8::rules::TypeLookup;
    let arity = docs
        .trait_of(tr)
        .map(|t| t.dispatch_arity())
        .ok_or_else(|| fail(format!("`{tr}` is not a registered trait")))?;
    let impls = rtemis_r8::ir::dispatch::impls_by_namespace(docs, tr)
        .into_iter()
        .map(|(n, i)| (n.clone(), i.clone()))
        .collect();
    Ok((arity, impls))
}

/// A position as R8's R code keys it: a qualified type name, `any`, or a
/// host class's name in double quotes, `"data.frame"`, which no type name
/// and no `any` can equal.
fn position_string(p: &rtemis_r8::ir::TypeRef) -> String {
    match p {
        rtemis_r8::ir::TypeRef::HostClass { class, .. } => format!("\"{class}\""),
        other => other.to_string(),
    }
}

/// The positions of an impl as text (`position_string()`).
fn tuple_strings(imp: &rtemis_r8::ir::ImplDef, arity: usize) -> Vec<String> {
    rtemis_r8::ir::dispatch::positions(imp, arity)
        .into_iter()
        .map(position_string)
        .collect()
}

/// The storage of an object of the host's type `type_of`, as `typeof()`
/// names it, as an implicit class names it: `function` for a closure or a
/// primitive, `name` for a symbol, and the type otherwise.
fn storage_of(type_of: &str) -> &str {
    match type_of {
        "closure" | "builtin" | "special" => "function",
        "symbol" => "name",
        "language" => "call",
        t => t,
    }
}

/// The argument of dispatch of an object without a class, from its facts
/// `list(typeof, dims)`.
fn base_arg(facts: &Robj) -> rtemis_r8::ir::dispatch::Arg {
    use rtemis_r8::ir::dispatch::Arg;
    let l = unsafe { facts.get() };
    let type_of = crate::rview::list_member(l, "typeof")
        .and_then(|t| crate::rview::string_elt(t, 0).map(|s| s.into_owned()));
    let dims = crate::rview::list_member(l, "dims")
        .map(|d| crate::rview::int_elt(d, 0).max(0) as usize)
        .unwrap_or(0);
    match type_of {
        Some(t) => Arg::Base {
            storage: storage_of(&t).to_string(),
            dims,
        },
        None => Arg::Other,
    }
}

/// The dispatched position that a field type names, for a base kind or a
/// class of R's that a field type states (`base_position()`): `type_vec()` of
/// a base element without constraints, a matrix or an array of one, a matrix
/// or an array of any element (`type_matrix()` and `type_array()` without an
/// element type), and `type_vec()` of `type_factor_open()`, `type_date()`,
/// `type_civil_datetime()`, or `type_posixct_open()`, the S3 classes
/// `factor`, `Date`, `r8_civil_datetime`, and `POSIXct`, which match by
/// class. A scalar type of these kinds names no position, since R holds one
/// value as a vector of one: the result names its `type_vec()` form, which R
/// states in the refusal `dispatched_position_scalar`. A factor of stated
/// levels and a date-time of a stated or unset zone constrain their class, as
/// `type_double(min = 0)` constrains a double, and name no position;
/// `type_factor_open()` is the one spelling of the class `factor`, whose
/// objects hold missing codes or none, so `type_factor_open(missing = TRUE)`
/// names none.
/// spec: R8/class-system#host-classes
///
/// @param x An `r8_field_type`.
/// @return List: `key`, the position's key, and `ir`, its IR; for a scalar
///   type, `scalar`, the R call of its `type_vec()` form; `NULL` for another
///   field type.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_position_of_field_type(x: Robj) -> Result<Robj> {
    use rtemis_r8::ir::dispatch::NoPosition;
    use rtemis_r8::ir::{BaseShape, TypeRef};
    let xs = unsafe { x.get() };
    let kind = crate::rview::list_member(xs, "kind")
        .and_then(|k| crate::rview::string_elt(k, 0).map(|s| s.into_owned()))
        .unwrap_or_default();
    let has = |m: &str| crate::rview::list_member(xs, m).is_some_and(|v| !crate::rview::is_null(v));
    let any_element = match kind.as_str() {
        "matrix" if !has("element") && !has("nrow") && !has("ncol") => Some(BaseShape::Matrix),
        "array" if !has("element") && !has("dim") => Some(BaseShape::Array),
        _ => None,
    };
    let position = match any_element {
        Some(shape) => Ok(TypeRef::Base {
            shape,
            element: None,
        }),
        None => {
            let ft = crate::fieldtype::field_type(xs).map_err(|e| fail(e.to_string()))?;
            rtemis_r8::ir::dispatch::base_position(&ft)
        }
    };
    let p = match position {
        Ok(p) => p,
        Err(NoPosition::Scalar(vec)) => {
            use rtemis_r8::problem::Syntax;
            let call = rtemis_r8::diagnostic::call::field_type(&vec)
                .map(|c| RSyntax.call(&c))
                .unwrap_or_default();
            return Ok(list!(scalar = call).into());
        }
        Err(NoPosition::Other) => return Ok(Robj::from(())),
    };
    let key = match &p {
        TypeRef::HostClass { class, .. } => format!("\"{class}\""),
        other => other.to_string(),
    };
    let ir = crate::irser::to_r(&p).map_err(|e| fail(e.to_string()))?;
    Ok(list!(key = key, ir = ir).into())
}

/// The classes of R, without a package, whose objects a field type states
/// (`rtemis_r8::ir::dispatch::FIELD_TYPE_CLASSES`), which a dispatched
/// position names by the field type.
/// spec: R8/class-system#host-classes
///
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_field_type_classes() -> Vec<&'static str> {
    rtemis_r8::ir::dispatch::FIELD_TYPE_CLASSES
        .iter()
        .filter(|c| c.host == "r")
        .map(|c| c.class)
        .collect()
}

/// The keys of the positions that an object without a class matches, most
/// specific first (`rtemis_r8::ir::dispatch::base_keys()`).
///
/// @param type_of Character: The object's `typeof()`.
/// @param dims Integer: The number of elements of its `dim`.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_base_keys(type_of: &str, dims: i32) -> Vec<String> {
    rtemis_r8::ir::dispatch::base_keys(storage_of(type_of), dims.max(0) as usize)
}

/// The arguments of dispatch from the R8 type of each argument, `NA` for an
/// object of no R8 type, and the chain or the facts of each such object.
fn dispatch_args(types: &Robj, chains: &List) -> Result<Vec<rtemis_r8::ir::dispatch::Arg>> {
    use rtemis_r8::ir::dispatch::Arg;
    let strings = crate::utf8::all(types).ok_or_else(|| fail("`types` is character"))?;
    Ok(strings
        .into_iter()
        .zip(chains.values())
        .map(|(s, chain)| match s {
            None if chain.is_list() => base_arg(&chain),
            None => crate::utf8::all(&chain).map_or(Arg::Other, |c| {
                Arg::Classes(c.into_iter().flatten().collect())
            }),
            Some(s) => QualifiedName::parse(&s).map_or(Arg::Other, Arg::Type),
        })
        .collect())
}

/// The methods of R8's standard traits that R8 exports under its prefix, such as
/// `partial_cmp`, exported as `r8partial_cmp()`.
const R8_EXPORTED: [&str; 2] = ["partial_cmp", "to_raven"];

/// The record of a call of a trait's method that no impl serves
/// (`rtemis_r8::diagnostic::dispatch::method_missing_refusal()`), with the conversion of a
/// named list of columns for `R8::Tabular`
/// (`rtemis_r8::diagnostic::dispatch::conversions()`) and the constructor of
/// R8's class of R that a suggestion names: `new_function()` for
/// `r8_function`, `calc()` for `r8_calc`, and `each()` for `r8_each`.
///
/// A dispatched parameter whose strings name the columns of another
/// dispatched parameter (`columns_of`), and which received positions, takes
/// the suggestion of the names at those positions, as a typed parameter's
/// check gives it. A method that a value reaches through an impl of `From`
/// to the type `via` names the sources of those impls in Expected
/// (`rtemis_r8::diagnostic::dispatch::with_from_sources()`).
///
/// @param trait_name Character: The trait's qualified name.
/// @param method Character: The method, as R calls it.
/// @param types,chains As `r8_dispatch_select()` takes them.
/// @param values List: The values of the dispatched arguments, in order.
/// @param via Character or `NULL`: The qualified name of the type whose method
///   a value reaches through `From`, as `.r8_via_from` names it.
/// @return List: The record, as `r8_message()` returns it.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_method_missing_refusal(
    trait_name: crate::utf8::Utf8,
    method: crate::utf8::Utf8,
    types: Robj,
    chains: List,
    values: List,
    via: Robj,
) -> Result<List> {
    use rtemis_r8::diagnostic::Suggestion;
    use rtemis_r8::diagnostic::call::call;
    use rtemis_r8::rules::TypeLookup;
    let tr = QualifiedName::parse(&trait_name).map_err(|e| fail(e.to_string()))?;
    let docs = snapshot()?;
    let t = docs
        .trait_of(&tr)
        .ok_or_else(|| fail(format!("`{tr}` is not a registered trait")))?;
    let impls: Vec<&rtemis_r8::ir::ImplDef> =
        rtemis_r8::ir::dispatch::impls_by_namespace(&docs, &tr)
            .into_iter()
            .map(|(_, i)| i)
            .collect();
    let args = dispatch_args(&types, &chains)?;
    let s = RSyntax;
    // The method as R calls it: a generic of R8, `R8::map`, is `r8map`, and a
    // method of a standard trait that R8 exports, `R8::to_raven`, is
    // `r8to_raven`.
    let called = if t.generic || (tr.namespace.as_str() == "R8" && R8_EXPORTED.contains(&&*method))
    {
        rtemis_r8::problem::r::r_function(&format!("{}::{}", tr.namespace, &*method))
    } else {
        method.to_string()
    };
    let mut d = rtemis_r8::diagnostic::dispatch::method_missing_refusal(
        &*docs, t, &called, &impls, &args, &s,
    );
    if let Some(target) = via.as_str().and_then(|v| QualifiedName::parse(v).ok()) {
        rtemis_r8::diagnostic::dispatch::with_from_sources(&mut d, &docs, &target);
    }
    let first = t
        .methods
        .iter()
        .find(|m| m.name.as_str() == &*method)
        .and_then(|m| {
            m.dispatch_positions()
                .first()
                .map(|&i| m.params[i].name().to_string())
        })
        .unwrap_or_else(|| "x".to_string());
    d.suggestions
        .extend(rtemis_r8::diagnostic::dispatch::conversions(
            &tr.to_string(),
            &args,
            &first,
        ));
    if let Some(m) = t.methods.iter().find(|m| m.name.as_str() == &*method) {
        let dispatched: Vec<&rtemis_r8::ir::ParamDef> =
            m.params.iter().filter(|p| p.is_dispatch()).collect();
        let mut positions = Vec::new();
        for (i, p) in dispatched.iter().enumerate() {
            let rtemis_r8::ir::ParamDef::Full(q) = p else {
                continue;
            };
            let Some(target) = q.columns_of.as_deref() else {
                continue;
            };
            let Some(j) = dispatched.iter().position(|o| o.name() == target) else {
                continue;
            };
            if i >= values.len() || j >= values.len() {
                continue;
            }
            let (x, table) = unsafe {
                (
                    extendr_ffi::VECTOR_ELT(values.get(), i as isize),
                    extendr_ffi::VECTOR_ELT(values.get(), j as isize),
                )
            };
            if let Some(site) = crate::signature::positions_suggestion(p.name(), x, table) {
                positions.push(site.suggestion(&rtemis_r8::problem::RSyntax));
            }
        }
        d.suggestions.splice(0..0, positions);
    }
    for (class, function, gloss) in [
        (
            "r8_function",
            "R8::new_function",
            "declares a typed function",
        ),
        (
            "r8_calc",
            "R8::calc",
            "writes an expression over a table's columns",
        ),
        (
            "r8_each",
            "R8::each",
            "selects columns by name, base type, or pattern",
        ),
    ] {
        if d.suggestions.iter().any(|x| x.gloss.contains(class)) {
            d.suggestions
                .push(Suggestion::call(call(function, &[]), gloss));
        }
    }
    Ok(crate::diagnostic::record_r(&d))
}

/// Selects the impl for a call of a trait among its registered impls, with the core's
/// rule of multiple dispatch.
///
/// @param trait_name Character: The trait's qualified name.
/// @param types Character: The R8 type of each dispatched argument, `NA`
///   for a value of no R8 type.
/// @param chains List: For each argument of no R8 type, its class vector
///   as `.class2()` gives it; `NULL` for a value of an R8 type.
/// @param above Optional Character: The positions of the running impl, for
///   the next impl.
/// @return Character: the providing impl's positions; `NULL` when no impl
///   applies: after a running impl, the trait's default implementation is
///   next, and otherwise the call has no method; otherwise
///   a list: `kind` (`"ambiguous"` or `"stale"`), `tuple` and `other` (the two
///   impls of an ambiguous pair), `meet` (their positionwise more specific
///   tuple), and `stale` (a stale type).
/// @keywords internal
/// @noRd
#[extendr]
fn r8_dispatch_select(
    trait_name: crate::utf8::Utf8,
    types: Robj,
    chains: List,
    above: Robj,
) -> Result<Robj> {
    let trait_name: &str = &trait_name;
    use rtemis_r8::ir::dispatch::{Selection, select};
    use rtemis_r8::rules::TypeLookup;
    let tr = QualifiedName::parse(trait_name).map_err(|e| fail(e.to_string()))?;
    let docs = snapshot()?;
    let arity = docs
        .trait_of(&tr)
        .map(|t| t.dispatch_arity())
        .ok_or_else(|| fail(format!("`{tr}` is not a registered trait")))?;
    let impls: Vec<&rtemis_r8::ir::ImplDef> =
        rtemis_r8::ir::dispatch::impls_by_namespace(&docs, &tr)
            .into_iter()
            .map(|(_, i)| i)
            .collect();
    let args = dispatch_args(&types, &chains)?;
    let above = match crate::utf8::all(&above) {
        Some(v) => Some(
            impls
                .iter()
                .position(|i| {
                    tuple_strings(i, arity)
                        .iter()
                        .map(Some)
                        .eq(v.iter().map(Option::as_ref))
                })
                .ok_or_else(|| fail("the running impl is not registered"))?,
        ),
        None => None,
    };
    let none: Vec<String> = Vec::new();
    let (kind, tuple, other, meet, stale) = match select(&*docs, &impls, arity, &args, above) {
        Selection::Impl(k) => return Ok(Robj::from(tuple_strings(impls[k], arity))),
        Selection::None => return Ok(Robj::from(())),
        Selection::Ambiguous(a, b) => {
            let (ta, tb) = (
                tuple_strings(impls[a], arity),
                tuple_strings(impls[b], arity),
            );
            let meet = ta
                .iter()
                .zip(&tb)
                .zip(rtemis_r8::ir::dispatch::positions(impls[a], arity))
                .zip(rtemis_r8::ir::dispatch::positions(impls[b], arity))
                .map(|(((x, y), px), py)| {
                    let below =
                        |p: &rtemis_r8::ir::TypeRef, q: &rtemis_r8::ir::TypeRef| match (p, q) {
                            (rtemis_r8::ir::TypeRef::Any, _) => false,
                            (_, rtemis_r8::ir::TypeRef::Any) => true,
                            (
                                rtemis_r8::ir::TypeRef::Named { name: n },
                                rtemis_r8::ir::TypeRef::Named { name: m },
                            ) => rtemis_r8::rules::TypeLookup::is_subtype(&*docs, n, m),
                            _ => false,
                        };
                    if below(py, px) { y.clone() } else { x.clone() }
                })
                .collect();
            ("ambiguous", ta, tb, meet, None)
        }
        Selection::Stale(q) => (
            "stale",
            none.clone(),
            none.clone(),
            none,
            Some(q.to_string()),
        ),
    };
    Ok(list!(
        kind = kind,
        tuple = tuple,
        other = other,
        meet = meet,
        stale = stale
    )
    .into())
}

/// The ambiguous pairs among a trait's registered impls.
///
/// @param trait_name Character: The trait's qualified name.
/// @return data.frame: `first`, `second`, and `meet`, each a tuple as
///   `"(ns::A, ns::B)"`, and `namespaces`, the namespaces that declare the
///   pair.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_dispatch_ambiguities(trait_name: crate::utf8::Utf8) -> Result<Robj> {
    let trait_name: &str = &trait_name;
    let tr = QualifiedName::parse(trait_name).map_err(|e| fail(e.to_string()))?;
    let docs = snapshot()?;
    let (arity, found) = trait_impls(&docs, &tr)?;
    let impls: Vec<&rtemis_r8::ir::ImplDef> = found.iter().map(|(_, i)| i).collect();
    let text = |ps: Vec<String>| format!("({})", ps.join(", "));
    let (mut first, mut second, mut meet, mut namespaces) = (vec![], vec![], vec![], vec![]);
    for a in rtemis_r8::ir::dispatch::ambiguities(&*docs, &impls, arity, &|_, _| true) {
        first.push(text(tuple_strings(impls[a.first], arity)));
        second.push(text(tuple_strings(impls[a.second], arity)));
        meet.push(text(a.meet.iter().map(position_string).collect()));
        let (na, nb) = (&found[a.first].0, &found[a.second].0);
        namespaces.push(if na == nb {
            na.to_string()
        } else {
            format!("{na}, {nb}")
        });
    }
    let n = first.len() as i32;
    let df = list!(
        first = first,
        second = second,
        meet = meet,
        namespaces = namespaces
    );
    let mut df: Robj = df.into();
    df.set_attrib("class", "data.frame")?;
    df.set_attrib("row.names", (1..=n).collect::<Vec<i32>>())?;
    Ok(df)
}

/// The package that owns a namespace, without claiming it.
///
/// @param namespace Character: The namespace.
/// @return Character: The owning package, or `""` when no package owns it.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_namespace_owner(namespace: crate::utf8::Utf8) -> Result<String> {
    let namespace: &str = &namespace;
    Ok(registry().owner(namespace).unwrap_or_default())
}

/// The declaration of a registered type as R lists, in the form the
/// declaration functions build (`irser`).
///
/// @param name Character: The qualified name, `namespace::Type`.
/// @return List: The declaration.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_type_ir(name: crate::utf8::Utf8) -> Result<Robj> {
    let name: &str = &name;
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let reg = registry().snapshot();
    let def = rtemis_r8::rules::TypeLookup::find(&*reg, &q)
        .ok_or_else(|| fail(format!("`{name}` is not registered")))?;
    crate::irser::declaration_to_r(def, &*reg).map_err(|e| fail(e.to_string()))
}

/// The absent fields of a struct value that resolution fills, each named by
/// its field and holding its policy, `"context"` or `"computed"`.
///
/// @param x An R8 value.
/// @return Character: The policies, named by field.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_pending_fields(x: Robj) -> Result<Robj> {
    use rtemis_r8::ir::Resolve;
    let xs = unsafe { x.get() };
    let type_name = crate::value::type_name(xs).ok_or_else(|| fail("not an R8 value"))?;
    let q = QualifiedName::parse(&type_name).map_err(|e| fail(e.to_string()))?;
    let reg = registry().snapshot();
    let (mut names, mut policies) = (Vec::new(), Vec::new());
    if let Some(TypeDef::Struct(s)) = rtemis_r8::rules::TypeLookup::find(&*reg, &q) {
        for (i, f) in s.fields.iter().enumerate() {
            let policy = match &f.resolve {
                Some(Resolve::Computed { .. }) => "computed",
                Some(Resolve::Context) => "context",
                None => continue,
            };
            // An absent field of an option of a scalar type is its missing
            // value. spec: R8/class-system#values-in-r
            let absent = i >= crate::rview::xlen(xs)
                || rtemis_r8::access::absent_at(
                    crate::rview::RView::Whole(unsafe { extendr_ffi::VECTOR_ELT(xs, i as isize) }),
                    &f.ty,
                );
            if absent {
                names.push(f.name.as_str().to_string());
                policies.push(policy);
            }
        }
    }
    let mut out = Robj::from(policies);
    if !names.is_empty() {
        out.set_names(names)?;
    }
    Ok(out)
}

/// The declaration record of the registered type `q` and of every named
/// type it reaches, the reached types first (`rtemis_r8::record`).
pub(crate) fn type_record(q: &QualifiedName) -> Result<Vec<u8>> {
    registry()
        .type_record(q)
        .ok_or_else(|| fail(format!("`{q}` is not registered")))
}

/// Whether a type is registered.
///
/// @param name Character: The qualified name.
/// @return Logical.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_is_registered(name: crate::utf8::Utf8) -> bool {
    let name: &str = &name;
    QualifiedName::parse(name)
        .is_ok_and(|q| rtemis_r8::rules::TypeLookup::find(&*registry().snapshot(), &q).is_some())
}

/// Declares the entries of declaration records, in order, through the
/// declaration checks: one call for a package's records at load, or for the
/// record a type object carries. The records of a package declare into the
/// namespaces it owns and into namespaces no package owns; an entry of a
/// namespace another package owns is skipped.
///
/// @param records List: Raw vectors, each a record.
/// @param source Character: The package the records come from, or `""`.
/// @param check Logical: Check each declaration; `FALSE` at package load,
///   where `check_namespaces()` checks the package's namespaces whole after
///   every declaration is registered.
/// @return List: `name`, `code`, `path`, and `message` of each problem; for a
///   record that does not read, the refusal of the core's record
///   (`r8_refused`), whose code is `record_format`, `record_writer_version`, or
///   `record_damaged` (`RecordHolder::record()`); for the registry's refusal,
///   its `r8_refused` list. spec: R8/class-system#declaration-record
/// @keywords internal
/// @noRd
#[extendr]
fn r8_declare_records(records: List, source: crate::utf8::Utf8, check: bool) -> Result<Robj> {
    let source: &str = &source;
    use rtemis_r8::record;
    let from = if source.is_empty() {
        "a type object".to_string()
    } else {
        format!("package '{source}'")
    };
    let holder = if source.is_empty() {
        RecordHolder::TypeObject
    } else {
        RecordHolder::Package(source)
    };
    let mut all = Vec::new();
    for r in records.values() {
        let bytes = r.as_raw_slice().ok_or_else(|| {
            fail(format!(
                "a declaration record of {from} is not a raw vector"
            ))
        })?;
        let entries = match record::decode(bytes) {
            Ok(entries) => entries,
            Err(e) => return Ok(crate::table::refusal(&holder.record(&e, &RSyntax))),
        };
        all.extend(entries);
    }
    // A package's records carry the declarations their types reach, among
    // them types of other packages' namespaces: the owner's own records
    // declare those, so an earlier copy never replaces the owner's.
    if !source.is_empty() {
        let reg = registry();
        all.retain(|e| match reg.owner(e.namespace.as_str()) {
            Some(owner) => owner == source,
            None => true,
        });
    }
    let (c, problems) = ok_or_return!(registry().declare_records(all, check), refused);
    if c {
        crate::construct::record_registry_change();
    }
    let (mut name, mut code, mut path, mut message) = (vec![], vec![], vec![], vec![]);
    for p in problems {
        name.push(p.name);
        code.push(p.problem.code.to_string());
        message.push(p.problem.message_in(&RSyntax));
        path.push(p.problem.path);
    }
    Ok(list!(name = name, code = code, path = path, message = message).into())
}

/// The registered declaration of the trait `name`, `namespace::Trait`.
fn find_trait<'a>(reg: &'a DocumentSet, name: &str) -> Result<&'a rtemis_r8::ir::TraitDef> {
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    reg.namespace(&q.namespace)
        .and_then(|d| d.traits.iter().find(|t| t.name == q.name))
        .ok_or_else(|| fail(format!("`{name}` is not registered")))
}

/// The declaration record of a registered trait (`rtemis_r8::record`).
///
/// @param name Character: The qualified name, `namespace::Trait`.
/// @return Raw: The record.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_trait_record(name: crate::utf8::Utf8) -> Result<Robj> {
    let name: &str = &name;
    use rtemis_r8::record::{self, DeclarationRef};
    let reg = registry().snapshot();
    let t = find_trait(&reg, name)?;
    let ns = QualifiedName::parse(name)
        .map_err(|e| fail(e.to_string()))?
        .namespace;
    Ok(Robj::from(
        record::encode([(&ns, DeclarationRef::Trait(t))]).as_slice(),
    ))
}

/// The declaration record of an impl, read from the R lists `impl()` builds.
///
/// @param ir List: The impl's declaration.
/// @param namespace Character: The namespace of the declaring code.
/// @return Raw: The record.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_impl_record(ir: Robj, namespace: crate::utf8::Utf8) -> Result<Robj> {
    let namespace: &str = &namespace;
    use rtemis_r8::record::{self, DeclarationRef};
    let def: rtemis_r8::ir::ImplDef =
        crate::irde::declaration_from_r(unsafe { ir.get() }, &*registry().snapshot())
            .map_err(|e| fail(format!("the impl does not read: {e}")))?;
    let ns = Name::new(namespace).map_err(|e| fail(e.to_string()))?;
    Ok(Robj::from(
        record::encode([(&ns, DeclarationRef::Impl(&def))]).as_slice(),
    ))
}

/// The declaration of a registered trait as R lists (`irser`).
///
/// @param name Character: The qualified name, `namespace::Trait`.
/// @return List: The declaration.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_trait_ir(name: crate::utf8::Utf8) -> Result<Robj> {
    let name: &str = &name;
    let reg = registry().snapshot();
    let t = find_trait(&reg, name)?;
    crate::irser::declaration_to_r(t, &*reg).map_err(|e| fail(e.to_string()))
}

/// Saves the registry's documents and namespace owners, which
/// `r8_registry_restore()` brings back and `r8_registry_release()`
/// discards; saves nest.
///
/// @return Double: The saved state's token.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_registry_save() -> f64 {
    registry().save().0 as f64
}

/// Restores the registry to the saved state `token`, the most recent.
///
/// @param token Double: The token of `r8_registry_save()`.
/// @return `NULL`, or for a token other than the most recent save's, the
///   record of R8's failure `internal` (`Check::RegistryOrder`), of class
///   `r8_refused`, which `r8register()` raises.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_registry_restore(token: f64) -> Robj {
    let before = registry().generation();
    if let Err(e) = registry().restore(SaveToken(token as u64)) {
        return crate::table::refusal(&e.record(&RSyntax));
    }
    if registry().generation() != before {
        crate::construct::record_registry_change();
    }
    ().into()
}

/// Discards the saved state `token`, the most recent.
///
/// @param token Double: The token of `r8_registry_save()`.
/// @return `NULL`, or the refusal of `r8_registry_restore()`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_registry_release(token: f64) -> Robj {
    match registry().release(SaveToken(token as u64)) {
        Ok(()) => ().into(),
        Err(e) => crate::table::refusal(&e.record(&RSyntax)),
    }
}

/// The refusal `unknown_type` of the type object of `name`, a qualified name
/// or `ns::Enum@Variant`, whose type the registry does not hold, as R raises
/// it. spec: R8/class-system#registry
pub(crate) fn unknown_type(name: &str) -> Robj {
    let r = rtemis_r8::diagnostic::relations::Relation::unknown_type(name);
    crate::table::refusal(&rtemis_r8::diagnostic::Diagnostic::refusal(&r, &RSyntax))
}

/// The refusal of a variant's parts, or `NULL`: a newtype variant takes
/// neither fields nor rules, and rules need fields to read
/// (`rtemis_r8::ir::build::variant_parts()`).
///
/// @param has_of,has_fields,has_rules Logical: What the variant holds.
/// @return The record of the refusal, worded by the core, of class
///   `r8_refused` (`build_refusal()`), or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_variant_problem(has_of: bool, has_fields: bool, has_rules: bool) -> Robj {
    match rtemis_r8::ir::build::variant_parts(has_of, has_fields, has_rules) {
        Ok(()) => Robj::from(()),
        Err(e) => crate::fieldtype::build_refusal(&e),
    }
}

/// The refusal of the text of `int64()`, or `NULL`: the decimal digits of one
/// integer of 64 bits, with an optional leading `-`
/// (`rtemis_r8::ir::build::int64_number()`), as a rule reads it.
///
/// @param text The text given.
/// @return The record of the refusal, worded by the core, of class
///   `r8_refused` (`build_refusal()`), or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_int64_problem(text: Robj) -> Robj {
    let x = unsafe { text.get() };
    let text = (crate::rview::sexptype(x) == extendr_ffi::SEXPTYPE::STRSXP
        && crate::rview::xlen(x) == 1)
        .then(|| crate::rview::string_elt(x, 0))
        .flatten();
    let parsed = match text {
        Some(t) => rtemis_r8::ir::build::int64_number(&t).map(|_| ()),
        None => Err(rtemis_r8::ir::build::BuildError::Int64),
    };
    match parsed {
        Ok(()) => Robj::from(()),
        Err(e) => crate::fieldtype::build_refusal(&e),
    }
}

/// The refusal of the text of `json_ir()`, or `NULL`: one string of JSON
/// (`rtemis_r8::ir::build::json_tree()`). A rule reads the JSON as an
/// expression (`rtemis_r8::ir::build::json_logic()`), and a default as a
/// value of its type.
///
/// @param text The text given.
/// @return The record of the refusal, worded by the core, of class
///   `r8_refused` (`build_refusal()`), or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_json_ir_problem(text: Robj) -> Robj {
    let x = unsafe { text.get() };
    let text = (crate::rview::sexptype(x) == extendr_ffi::SEXPTYPE::STRSXP
        && crate::rview::xlen(x) == 1)
        .then(|| crate::rview::string_elt(x, 0))
        .flatten();
    let parsed = match text {
        Some(t) => rtemis_r8::ir::build::json_tree(&t).map(|_| ()),
        None => Err(rtemis_r8::ir::build::BuildError::JsonIr { detail: None }),
    };
    match parsed {
        Ok(()) => Robj::from(()),
        Err(e) => crate::fieldtype::build_refusal(&e),
    }
}

/// The refusal of a type object given to a declaration, or `NULL`. `like`
/// of `new_table_type()` is a table type, whose columns the new type takes
/// first, and no rule and no openness of it, so a rule that it holds, or its
/// openness to other columns, is stated in the call, and a name of the call's
/// `columns` that it declares is refused. `columns` of `new_table_type()` and
/// `fields` of `new_struct()` are named lists, and a type object given as
/// either is refused with the argument that takes it: `like` for a table type,
/// and `extends` for a struct. The core words each refusal
/// (`rtemis_r8::diagnostic::messages::declaration`).
/// spec: R8/class-system#declaring-types
///
/// @param x A registered type object or a field type.
/// @param arg Character \{"like", "columns", "fields"\}: The argument that holds
///   `x`.
/// @param no_rules Logical: The call does not state `rules`.
/// @param no_open Logical: The call does not state `open`.
/// @param name Character: The declared type's name.
/// @param columns Character: The names of the call's `columns`, for `like`.
/// @return The refusal, of class `r8_refused`: `copy_source_kind` for a type
///   object given as `columns` or `fields`, or given as `like` and of another
///   kind than a table; `copy_omits_rules` for rules that the call does not
///   state; `copy_omits_open` for an openness that the call does not state;
///   and `column_declared_twice` for the names of `columns` that `like`
///   declares; or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_copied_parts_problem(
    x: Robj,
    arg: &str,
    no_rules: bool,
    no_open: bool,
    name: crate::utf8::Utf8,
    columns: Robj,
) -> Result<Robj> {
    use rtemis_r8::diagnostic::Diagnostic;
    use rtemis_r8::diagnostic::messages::Message;
    use rtemis_r8::diagnostic::messages::declaration::{
        ColumnDeclaredTwice, CopyOmitsOpen, CopyOmitsRules, CopySourceKind,
    };
    use rtemis_r8::ir::FieldType;
    let name: &str = &name;
    let name = name.to_string();
    let xs = unsafe { x.get() };
    // The qualified name of a registered type, the kind of the object, its
    // number of rules, whether it is open, and the names of its columns.
    let reg = registry().snapshot();
    let (source, kind, rules, open, held): (Option<String>, &str, usize, bool, Vec<String>) =
        if crate::rview::inherits(xs, "r8_type") {
            let qname = crate::rview::attr_string(xs, crate::rview::sym_r8_name())
                .map(|s| s.into_owned())
                .unwrap_or_default();
            let q = QualifiedName::parse(&qname).map_err(|e| fail(e.to_string()))?;
            let Some(def) = rtemis_r8::rules::TypeLookup::find(&*reg, &q) else {
                return Ok(unknown_type(&qname));
            };
            let (kind, rules, open, held) = match def {
                TypeDef::Struct(s) => ("struct", s.rules.len(), false, Vec::new()),
                TypeDef::Table(t) => (
                    "table",
                    t.rules.len(),
                    t.open,
                    t.columns.iter().map(|c| c.name.to_string()).collect(),
                ),
                TypeDef::Enum(_) => ("enum", 0, false, Vec::new()),
            };
            (Some(qname), kind, rules, open, held)
        } else {
            let ty: FieldType = crate::irde::from_r(xs)
                .map_err(|e| fail(format!("the type does not read: {e}")))?;
            let (rules, open, held) = match &ty {
                FieldType::Table {
                    rules,
                    open,
                    columns,
                } => (
                    rules.len(),
                    *open,
                    columns.iter().map(|c| c.name.to_string()).collect(),
                ),
                _ => (0, false, Vec::new()),
            };
            (None, ty.kind(), rules, open, held)
        };
    drop(reg);
    let refused = |m: &dyn Message| -> Result<Robj> {
        Ok(crate::table::refusal(&Diagnostic::message(m, &RSyntax)))
    };
    if arg != "like" || kind != "table" {
        return refused(&CopySourceKind {
            arg: arg.to_string(),
            name,
            source,
            kind: kind.to_string(),
        });
    }
    // The names of `columns` that `like` declares, in the order of `columns`.
    let given = crate::rview::strings(unsafe { columns.get() });
    let index = rtemis_r8::name_index::NameIndex::new(held.len());
    let twice: Vec<String> = given
        .iter()
        .flatten()
        .filter(|n| index.find(n, |j| held[j].as_str()).first().is_some())
        .map(|n| n.to_string())
        .collect();
    if rules > 0 && no_rules {
        refused(&CopyOmitsRules {
            name,
            source,
            rules: rules as i64,
        })
    } else if open && no_open {
        refused(&CopyOmitsOpen { name, source })
    } else if !twice.is_empty() {
        refused(&ColumnDeclaredTwice {
            name,
            source,
            columns: twice,
        })
    } else {
        Ok(Robj::from(()))
    }
}

/// The refusal of a type object given as `columns` of `type_table()`, which
/// takes a named list of column types. A declared table type and a table type
/// of `type_table()` are `table_of_table_type`, whose suggestions are the
/// table type itself and `new_table_type(like = )`
/// (`rtemis_r8::diagnostic::facts::TableOfTableType`). Another type object is
/// `not_column_types`. The core words both.
/// spec: R8/class-system#declaring-types
///
/// @param x An R8 type object other than a struct type, or a field type.
/// @param given Optional character: The argument's expression as the call
///   gave it, where it is a name.
/// @return List: The record, which `r8_raise()` raises.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_columns_refusal(x: Robj, given: Nullable<String>) -> Result<List> {
    use rtemis_r8::diagnostic::facts::{TableOfTableType, Takes, WrongKind};
    use rtemis_r8::ir::FieldType;
    let xs = unsafe { x.get() };
    let received = crate::diagnostic::received_of(xs);
    let s = RSyntax;
    // The qualified name of a declared table type, `Some(None)` for a table
    // type of `type_table()`, and `None` for another type object.
    let table: Option<Option<String>> = if crate::rview::inherits(xs, "r8_type") {
        let q = crate::rview::attr_string(xs, crate::rview::sym_r8_name())
            .and_then(|n| QualifiedName::parse(&n).ok());
        let reg = registry().snapshot();
        q.filter(|q| {
            matches!(
                rtemis_r8::rules::TypeLookup::find(&*reg, q),
                Some(TypeDef::Table(_))
            )
        })
        .map(|q| Some(q.to_string()))
    } else {
        match crate::irde::from_r::<FieldType>(xs) {
            Ok(FieldType::Table { .. }) => Some(None),
            _ => None,
        }
    };
    let d = match table {
        Some(type_name) => TableOfTableType {
            type_name,
            given: given.into_option(),
            received,
        }
        .record(&s),
        None => WrongKind {
            argument: "columns".to_string(),
            takes: Takes::ColumnTypes,
            received,
        }
        .record(&s),
    };
    Ok(crate::diagnostic::record_r(&d))
}

/// Why `x` is not an R8 name, or `""` for a name: one string that
/// `rtemis_r8::name::Name::new()` accepts, the grammar every host shares.
///
/// @param x Object.
/// @return Character: The reason, or `""`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_name_problem(x: Robj) -> String {
    match crate::utf8::one(&x) {
        Some(s) => match Name::new(s) {
            Ok(_) => String::new(),
            Err(e) => e.to_string(),
        },
        _ => "a name is one string".to_string(),
    }
}

/// Each double as the fewest digits that identify it, in the form of R8's
/// canonical JSON (ECMAScript's `Number.prototype.toString`).
///
/// @param x Double: Finite numbers.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_number_texts(x: &[f64]) -> Vec<String> {
    x.iter()
        .map(|&v| {
            serde_json::Number::from_f64(v)
                .map(|n| canonical_text(&Value::Number(n)))
                .unwrap_or_else(|| "NA".to_string())
        })
        .collect()
}

extendr_module! {
    mod declare;
    fn r8_missing_formal;
    fn r8_registry_save;
    fn r8_registry_restore;
    fn r8_registry_release;
    fn r8_trait_record;
    fn r8_impl_record;
    fn r8_trait_ir;
    fn r8_is_registered;
    fn r8_declare_records;
    fn r8_type_ir;
    fn r8_pending_fields;
    fn r8_claim_namespace;
    fn r8_name_problem;
    fn r8_variant_problem;
    fn r8_int64_problem;
    fn r8_json_ir_problem;
    fn r8_copied_parts_problem;
    fn r8_columns_refusal;
    fn r8_namespace_owner;
    fn r8_package_namespaces;
    fn r8_check_namespaces;
    fn r8_dispatch_select;
    fn r8_method_missing_refusal;
    fn r8_position_of_field_type;
    fn r8_base_keys;
    fn r8_field_type_classes;
    fn r8_dispatch_ambiguities;
    fn r8_declare_trait;
    fn r8_declare_function;
    fn r8_function_record;
    fn r8_function_ir;
    fn r8_rules_of;
    fn r8_field_type_rules;
    fn r8_declare_impl;
    fn r8_ir_json;
    fn r8_number_texts;
    fn r8_canonical_json;
    fn r8_json_parse;
    fn r8_ir_parse;
    fn r8_ir_same;
    fn r8_logic_json;
    fn r8_declare_type;
    fn r8_stale_types;
    fn r8_type_schema;
    fn r8_type_document;
    fn r8_function_document;
    fn r8_field_type_json;
}
