//! The differential oracle: construction and identity through the JSON form,
//! which `tests/testthat/test-construct.R` compares with in-place
//! construction and identity. Built with the Cargo feature `oracle` only, which
//! `tools/config.R` enables when the environment variable `R8_ORACLE` is
//! set. `R/extendr-wrappers.R` holds no wrapper for these functions: the
//! `document` binary builds without the feature, and the tests call the
//! registered routines by name.

use extendr_api::Result;
use extendr_api::SEXP;
use extendr_api::prelude::*;
use rtemis_r8::canonical::read_document;
use rtemis_r8::ir::TypeDef;
use rtemis_r8::metadata::TableMetadata;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::{DocumentSet, TypeLookup};
use rtemis_r8::validate::{ValueError, validate};
use serde_json::Value;

use crate::construct::registry_declaration_hash;
use crate::declare::registry;
use crate::value_errors::value_errors;
use crate::values::{Decoder, fail};

mod encoder;

use encoder::Encoder;

/// Encodes the fields `x` of a value of a named type to their JSON form and
/// validates it.
fn encode_and_validate(
    x: &Robj,
    name: &QualifiedName,
    variant: &str,
    docs: &DocumentSet,
) -> std::result::Result<Value, Vec<ValueError>> {
    encode_with_runtime(x, name, variant, docs).map(|(v, _)| v)
}

/// Encodes and validates, also returning the paths of host-only fields
/// that hold a value.
fn encode_with_runtime(
    x: &Robj,
    name: &QualifiedName,
    variant: &str,
    docs: &DocumentSet,
) -> std::result::Result<(Value, Vec<String>), Vec<ValueError>> {
    let mut enc = Encoder {
        lookup: docs,
        errors: Vec::new(),
        host_only: Vec::new(),
    };
    let v = enc.members(x, name, variant, "");
    if !enc.errors.is_empty() {
        return Err(enc.errors);
    }
    let errors = validate(&v, name, docs);
    if errors.is_empty() {
        Ok((v, enc.host_only))
    } else {
        Err(errors)
    }
}

/// The reference construction, through the JSON form: the fields are
/// encoded to JSON, validated, normalized (an absent field takes its
/// default), and decoded. The differential test compares `r8_new_value()`
/// with it.
///
/// Returns `list(value = <R8 value>)` or `list(errors = <problems>)`.
///
/// @param fields List: The fields, by name.
/// @param type_name Character: The qualified type name.
/// @param variant Character: The enum variant, or `""` for a struct.
/// @return List: The value or the problems.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_new_value_json(
    fields: Robj,
    type_name: crate::utf8::Utf8,
    variant: crate::utf8::Utf8,
) -> Result<List> {
    let type_name: &str = &type_name;
    let variant: &str = &variant;
    let q = QualifiedName::parse(type_name).map_err(|e| fail(e.to_string()))?;
    let docs = crate::declare::snapshot()?;
    let docs: &DocumentSet = &docs;
    match encode_and_validate(&fields, &q, variant, docs)
        .and_then(|v| rtemis_r8::canonical::normalize(&v, &q, docs))
    {
        Ok(v) => {
            let value = Decoder::new(docs).named_type(&v, &q, Some(&fields))?;
            Ok(list!(value = value))
        }
        Err(errors) => Ok(list!(errors = value_errors(&errors))),
    }
}

/// The canonical text and content hash of a document, computed on its JSON
/// form; the differential test compares them with `r8_value_identity()`.
///
/// @param text Character: The document.
/// @param type_name Character: The qualified type name.
/// @return List: `canonical` and `hash`, or `errors`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_document_identity(text: crate::utf8::Utf8, type_name: crate::utf8::Utf8) -> Result<List> {
    let text: &str = &text;
    let type_name: &str = &type_name;
    let q = QualifiedName::parse(type_name).map_err(|e| fail(e.to_string()))?;
    let docs = registry().snapshot();
    let docs: &DocumentSet = &docs;
    let result = read_document(text, &q, docs).and_then(|v| {
        let canonical = rtemis_r8::canonical::canonical(&v, &q, docs)?;
        let hash = rtemis_r8::canonical::content_hash(&v, &q, docs)?;
        Ok((canonical, hash))
    });
    match result {
        Ok((canonical, hash)) => Ok(list!(canonical = canonical, hash = hash)),
        Err(errors) => Ok(list!(errors = value_errors(&errors))),
    }
}

/// The declaration hash of a registered type, for the tests of the binary
/// interface, whose `value_of_fields` takes it.
///
/// @param type_name Character: The qualified type name.
/// @return Raw: The 32 bytes of the hash.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_declaration_hash(type_name: crate::utf8::Utf8) -> Result<Raw> {
    let type_name: &str = &type_name;
    let q = QualifiedName::parse(type_name).map_err(|e| fail(e.to_string()))?;
    let docs = registry().snapshot();
    Ok(Raw::from_bytes(
        rtemis_r8::identity::declaration_hash(&q, &*docs).bytes(),
    ))
}

/// An R-stored value of any type over any fields, unchecked, as one that another
/// declaration of the type made, or one of a type whose values Rust holds; or a
/// table of the registered declaration, of columns that the type declares.
///
/// @param fields List: The fields or the columns, by name.
/// @param type_name Character: The qualified type name.
/// @param variant Character: The enum variant, or `""` for a struct.
/// @param declaration Character: A text whose SHA-256 digest is the declaration
///   hash, or `""` for the registered declaration.
/// @return The value.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_any_value(
    fields: List,
    type_name: crate::utf8::Utf8,
    variant: crate::utf8::Utf8,
    declaration: crate::utf8::Utf8,
) -> Result<Robj> {
    let type_name: &str = &type_name;
    let variant: &str = &variant;
    let declaration: &str = &declaration;
    let q = QualifiedName::parse(type_name).map_err(|e| fail(e.to_string()))?;
    let variant = (!variant.is_empty()).then_some(variant);
    let docs = registry().snapshot();
    if let Some(TypeDef::Table(_)) = docs.find(&q) {
        let names: Strings = fields.names().into_iter().flatten().collect();
        let meta = TableMetadata::empty(fields.len());
        let columns = List::from_values(fields.values());
        return unsafe {
            crate::table::value_of_list(&q, columns.get(), names.get(), meta, &*docs, 0)
        };
    }
    let (hash, ancestors) = match declaration {
        "" => (registry_declaration_hash(&q, &*docs), docs.ancestors(&q)),
        text => (rtemis_r8::identity::Digest::of(text.as_bytes()), Vec::new()),
    };
    let names: Vec<&str> = fields.names().map(Iterator::collect).unwrap_or_default();
    let class = [type_name, "r8_value"];
    // A value of the registered declaration is one that its codecs admit; one
    // that they have not checked comes from a stream.
    let checked = crate::exports::codec_number(&q, &*docs);
    let id = crate::value::other_identity(&q, variant, &names, &class, hash, &ancestors, checked);
    let plain = List::from_values(fields.values());
    Ok(unsafe { Robj::from_sexp(crate::value::new(plain.get(), id)) })
}

#[allow(improper_ctypes)]
unsafe extern "C" {
    /// Whether `x` is base R's wrapper of a vector (`attrib.c`).
    fn r8_is_base_wrapper(x: SEXP) -> std::ffi::c_int;
}

/// How R represents a vector: as base R's wrapper of another one, through
/// another ALTREP class, such as that of a view of a field, or as a plain
/// vector.
///
/// @param x The vector.
/// @return Character: "wrapper", "altrep", or "plain".
/// @keywords internal
/// @noRd
#[extendr]
fn r8_representation(x: Robj) -> &'static str {
    // SAFETY: `x` protects the object, which the function only reads.
    if unsafe { r8_is_base_wrapper(x.get()) } != 0 {
        "wrapper"
    } else if x.is_altrep() {
        "altrep"
    } else {
        "plain"
    }
}

/// The elements of vectors of doubles that R8 has read for a `NaN` that a type stores
/// as `NA`, since the last call, which clears the count.
///
/// @return Integer: The number of elements.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_nan_cells_read() -> i32 {
    crate::rview::NAN_CELLS_READ.with(|c| c.replace(0)) as i32
}

extendr_module! {
    mod oracle;
    fn r8_nan_cells_read;
    fn r8_representation;
    fn r8_any_value;
    fn r8_new_value_json;
    fn r8_document_identity;
    fn r8_declaration_hash;
}
