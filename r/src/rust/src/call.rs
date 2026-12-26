//! Documents of a call of a typed function, and the JSON Schema of its
//! arguments, over `rtemis_r8::call`.

use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::messages::sensitive::json_refusal;
use rtemis_r8::diagnostic::relations::Relation;
use rtemis_r8::ir::{IR_VERSION, IrDocument};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::tree::TreeRef;

use crate::rview::RView;
use crate::value_errors::value_errors;
use crate::values::Decoder;

fn fail(message: impl Into<String>) -> Error {
    Error::Other(message.into())
}

/// The error of the name of a function that the registry does not hold.
fn unregistered_function(name: &str) -> Error {
    fail(format!("`{name}` is not a registered function"))
}

/// The JSON Schema (draft 2020-12) of the arguments object of a registered
/// function (`rtemis_r8::call::arguments_schema()`).
///
/// @param name Character: The function's qualified name.
/// @param closed Logical: Write `type_dyn()` and `type_subtype()` types as the closed
///   lists of the registered types.
/// @return List: `schema`, the schema as indented JSON text, or
///   `undocumented`, the names of the parameters that a document cannot hold.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_function_schema(name: crate::utf8::Utf8, closed: bool) -> Result<List> {
    let name: &str = &name;
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let docs = crate::declare::snapshot()?;
    if rtemis_r8::rules::TypeLookup::function_of(&*docs, &q).is_none() {
        return Err(unregistered_function(name));
    }
    Ok(
        match rtemis_r8::call::arguments_schema(&q, &*docs, closed) {
            Ok(s) => {
                list!(schema = serde_json::to_string_pretty(&s).map_err(|e| fail(e.to_string()))?)
            }
            Err(names) => list!(undocumented = names),
        },
    )
}

/// The first of typed functions that a document of a call cannot name, refused
/// with its parameters that a document cannot hold
/// (`rtemis_r8::call::undocumented_params()`).
///
/// @param functions Named list: The functions, by qualified name.
/// @return `NULL` where a document can name each; the refusal of class
///   `r8_refused` of the first that it cannot; or, before any check, the
///   qualified names of those that are not registered, which the caller
///   registers.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_functions_undocumented(functions: List) -> Result<Robj> {
    let docs = crate::declare::snapshot()?;
    let mut given = Vec::new();
    let mut absent = Vec::new();
    for (name, f) in crate::reader::entries(unsafe { functions.get() }) {
        let q = QualifiedName::parse(&name).map_err(|e| fail(e.to_string()))?;
        match rtemis_r8::rules::TypeLookup::function_of(&*docs, &q) {
            Some(def) => given.push((name, f, def)),
            None => absent.push(name),
        }
    }
    if !absent.is_empty() {
        return Ok(absent.into());
    }
    let refused = given.into_iter().find_map(|(function, f, def)| {
        let parameters = rtemis_r8::call::undocumented_params(def);
        (!parameters.is_empty()).then(|| Relation::FunctionNotDocumented {
            function,
            parameters,
            received: crate::diagnostic::received_of(f),
        })
    });
    Ok(match refused {
        Some(r) => crate::table::refusal(&Diagnostic::refusal(&r, &RSyntax)),
        None => ().into(),
    })
}

/// The call `head(a = a, b = b)` of the symbols `names`, which a frame that
/// binds them evaluates, so that the function's `sys.call()` shows the names.
fn call_of(head: &str, names: &[&str]) -> Result<Robj> {
    use extendr_ffi::{
        R_NilValue, Rf_cons, Rf_install, Rf_lcons, Rf_protect, Rf_unprotect, SET_TAG,
    };
    let symbol = |n: &str| -> Result<extendr_ffi::SEXP> {
        let c = std::ffi::CString::new(n).map_err(|e| fail(e.to_string()))?;
        Ok(unsafe { Rf_install(c.as_ptr()) })
    };
    let head = symbol(head)?;
    let symbols: Vec<extendr_ffi::SEXP> = names.iter().map(|n| symbol(n)).collect::<Result<_>>()?;
    unsafe {
        let mut args = R_NilValue;
        for s in symbols.iter().rev() {
            args = Rf_protect(Rf_cons(*s, args));
            SET_TAG(args, *s);
        }
        let call = Rf_protect(Rf_lcons(head, args));
        let out = Robj::from_sexp(call);
        Rf_unprotect(symbols.len() as std::os::raw::c_int + 1);
        Ok(out)
    }
}

/// Reads a document of a call of one of the functions `admitted`
/// (`rtemis_r8::call::read_call()`).
///
/// @param text Character: The document.
/// @param admitted Character: The qualified names of the functions the call
///   may name.
/// @return List: `errors`, the problems, and `unchecked`, the rules that the
///   check did not decide (`rule_unchecked`), for a call that does not hold;
///   `refused`, the refusal of a Rust-stored argument's codec, of the class
///   `r8_refused`, which the caller raises (`unwrap()`);
///   or `function`, the qualified name, `arguments`, the arguments given in
///   their stored R form, by name, `unchecked`, `name`, the symbol under which
///   a frame binds the function, and `call`, the call of that symbol with the
///   arguments' symbols. The problems are of class `r8_value_errors`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_read_call(text: crate::utf8::Utf8, admitted: crate::utf8::Utf8s) -> Result<List> {
    let text: &str = &text;
    let admitted: Vec<QualifiedName> = admitted
        .to_vec()
        .iter()
        .filter_map(|n| QualifiedName::parse(n).ok())
        .collect();
    crate::interrupt::interruptible_if(text.len() > 1 << 20, || {
        let docs = crate::declare::registry().snapshot();
        let read = crate::construct::with_cache(|cache| {
            rtemis_r8::call::read_call(text, &admitted, &*docs, cache)
        });
        let call = match read {
            Ok(c) => c,
            Err(errors) => {
                let (unchecked, errors): (Vec<_>, Vec<_>) =
                    errors.into_iter().partition(|e| e.code == "rule_unchecked");
                return Ok(list!(
                    errors = value_errors(&errors),
                    unchecked = value_errors(&unchecked)
                ));
            }
        };
        let def = rtemis_r8::rules::TypeLookup::function_of(&*docs, &call.function)
            .ok_or_else(|| unregistered_function(&call.function.to_string()))?;
        let mut names = Vec::with_capacity(call.arguments.len());
        let mut values = Vec::with_capacity(call.arguments.len());
        let decoder = Decoder::new(&*docs);
        for (k, v) in &call.arguments {
            let ty = def
                .params
                .iter()
                .find(|p| p.name() == k)
                .and_then(|p| p.ty())
                .ok_or_else(|| fail(format!("`{k}` is not a typed parameter")))?;
            // A Rust-stored argument whose codec refuses: the codec's refusal,
            // which R raises.
            match decoder.value(TreeRef::new(v), ty) {
                Ok(x) => values.push(x),
                Err(e) => match decoder.take_refusal() {
                    Some(d) => return Ok(list!(refused = crate::table::refusal(&d))),
                    None => return Err(e),
                },
            }
            names.push(k.as_str());
        }
        // The function's name, unless a parameter or R's syntax takes it.
        let bare = call.function.name.as_str();
        let head = if names.contains(&bare) || rtemis_r8::name::R_RESERVED.contains(&bare) {
            ".r8_f"
        } else {
            bare
        };
        let lang = call_of(head, &names)?;
        Ok(list!(
            function = call.function.to_string(),
            arguments = List::from_names_and_values(&names, values)?,
            unchecked = value_errors(&call.unchecked),
            name = head,
            call = lang
        ))
    })
}

/// The document of a call of a registered function with the arguments
/// `values`, written from the R objects in place
/// (`rtemis_r8::call::write_call()`) and checked as `r8_read_call()` checks a
/// document. The changes that the arguments' stored forms make are noted as
/// the call of the function notes them (`ArgumentChanges`), and the R caller
/// raises their message.
///
/// @param name Character: The function's qualified name.
/// @param values List: The arguments, by parameter name.
/// @param sensitive Logical: The document holds the content of sensitive fields.
/// @return List: `json`, the document's text, or `errors`, the problems; or an object of
///   class `r8_refused` for sensitive content that the document withholds.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_write_call(name: crate::utf8::Utf8, values: List, sensitive: bool) -> Result<Robj> {
    let name: &str = &name;
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let docs = crate::declare::snapshot()?;
    let def = rtemis_r8::rules::TypeLookup::function_of(&*docs, &q)
        .ok_or_else(|| unregistered_function(name))?;
    let mut args = Vec::with_capacity(values.len());
    let mut errors = Vec::new();
    let mut changes = crate::signature::ArgumentChanges::new(name);
    for (k, x) in values.iter() {
        match def
            .params
            .iter()
            .find(|p| p.name() == k)
            .and_then(|p| p.ty())
        {
            Some(ty) => {
                // The R value is validated first, so that a problem names its
                // parameter as a call's would; the core writes valid values.
                let found = changes.check(unsafe { x.get() }, ty, &docs, k);
                if !found.is_empty() {
                    errors.extend(found.into_iter().map(|mut e| {
                        e.path = format!("/arguments{}", e.path);
                        e
                    }));
                    continue;
                }
                args.push((k, RView::Whole(unsafe { x.get() })));
            }
            None => args.push((k, RView::Missing)),
        }
    }
    if !errors.is_empty() {
        return Ok(list!(errors = value_errors(&errors)).into());
    }
    let text = match rtemis_r8::call::write_call(&q, &args, &*docs, sensitive) {
        Ok(text) => text,
        Err((argument, found)) => {
            let d = json_refusal(&found, Some((name, &argument)), &RSyntax);
            return Ok(crate::table::refusal(&d));
        }
    };
    let read = crate::construct::with_cache(|cache| {
        rtemis_r8::call::read_call(&text, std::slice::from_ref(&q), &*docs, cache)
    });
    Ok(match read {
        Ok(_) => {
            changes.note();
            list!(json = text).into()
        }
        Err(errors) => list!(errors = value_errors(&errors)).into(),
    })
}

/// The text of a rule's expression in the syntax that rules are written in
/// (`rtemis_r8::rules::text::text_in()` with R's syntax).
///
/// @param x List: The expression, as `rule()` builds it.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_rule_text(x: Robj) -> Result<String> {
    let e: rtemis_r8::ir::Logic =
        crate::irde::from_r(unsafe { x.get() }).map_err(|e| fail(e.to_string()))?;
    Ok(rtemis_r8::rules::text::text_in(
        &e,
        &rtemis_r8::problem::r::RSyntax,
    ))
}

/// `expression -> source`: the source of a rule's expression in a generated
/// file of R's declarations (`rtemis_r8::rules::text::source_in()` with R's
/// syntax), each branch of an `if` in braces; the `r8_refused` list of
/// `rule_not_writable` for an expression that R's rule text reads back to no
/// rule, which the R caller raises through `unwrap()`.
///
/// @param x List: The expression, as `rule()` builds it.
/// @return Character, or an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_rule_source(x: Robj) -> Result<Robj> {
    let e: rtemis_r8::ir::Logic =
        crate::irde::from_r(unsafe { x.get() }).map_err(|e| fail(e.to_string()))?;
    let s = rtemis_r8::problem::r::RSyntax;
    Ok(match rtemis_r8::rules::text::source_in(&e, &s) {
        Ok(t) => Robj::from(t),
        Err(r) => {
            let m = rtemis_r8::diagnostic::messages::r_package::RuleNotWritable {
                q: None,
                at: r.at,
                part: r.cause.noun(&s),
            };
            crate::table::refusal(&rtemis_r8::diagnostic::Diagnostic::message(&m, &s))
        }
    })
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
    let docs = crate::declare::registry().snapshot();
    if rtemis_r8::rules::TypeLookup::find(&*docs, &q).is_none() {
        return Err(fail(format!("`{name}` is not registered")));
    }
    let schema = rtemis_r8::value_schema::json_schema_with(&q, &*docs, closed);
    serde_json::to_string_pretty(&schema).map_err(|e| fail(e.to_string()))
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
    let reg = crate::declare::registry().snapshot();
    let Some(def) = rtemis_r8::rules::TypeLookup::find(&*reg, &q).cloned() else {
        return Ok(crate::declare::unknown_type(name));
    };
    let doc = IrDocument {
        ir_version: IR_VERSION,
        namespace: q.namespace,
        types: vec![def],
        traits: Vec::new(),
        impls: Vec::new(),
        functions: Vec::new(),
        workflows: Vec::new(),
    };
    Ok(doc.to_json(&*reg).map_err(|e| fail(e.to_string()))?.into())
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
    let reg = crate::declare::registry().snapshot();
    let def = rtemis_r8::rules::TypeLookup::function_of(&*reg, &q)
        .cloned()
        .ok_or_else(|| unregistered_function(name))?;
    let doc = IrDocument {
        ir_version: IR_VERSION,
        namespace: q.namespace,
        types: Vec::new(),
        traits: Vec::new(),
        impls: Vec::new(),
        functions: vec![def],
        workflows: Vec::new(),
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

extendr_module! {
    mod call;
    fn r8_type_schema;
    fn r8_type_document;
    fn r8_function_document;
    fn r8_field_type_json;
    fn r8_rule_source;
    fn r8_rule_text;
    fn r8_function_schema;
    fn r8_functions_undocumented;
    fn r8_read_call;
    fn r8_write_call;
}
