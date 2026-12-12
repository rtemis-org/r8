//! The text of declaration objects, which `format()` returns as lines and
//! `print()` writes: a header that names the kind of object in angle brackets,
//! then one line per member. Types are in the notation of the runtime
//! (`rtemis_r8::ir::notation`), without the backticks of their names. Rules and
//! computed expressions are in the core's syntax of rules, written in R's
//! syntax (`rtemis_r8::rules::text::text_in()`), and defaults are R source, which
//! [`declared_default`] writes from the IR and [`r8_default_text`] from an R
//! value; R writes with `deparse()` the default of a kind that neither writes.
//!
//! spec: R8/class-system#notation-of-a-type

use std::borrow::Cow;

use extendr_api::prelude::*;
use extendr_api::{Error, Result, SEXP};
use extendr_ffi::SEXPTYPE;
use rtemis_r8::ir::{ColumnDef, FieldDef, FieldType, Logic, Number, RuleDef, TypeDef, VariantKind};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::tree::Tree;

use crate::rview::{
    attr_string, inherits, is_null, sexptype, string_elt, strings, sym_r8_name, xlen,
};

fn fail(message: impl Into<String>) -> Error {
    Error::Other(message.into())
}

/// The lines of `lines`, each split at its newlines as R's `strsplit(x, "\n",
/// fixed = TRUE)` splits it: the empty text after a final newline is dropped,
/// and so is an empty line.
fn split(lines: Vec<String>) -> Vec<String> {
    let mut out = Vec::with_capacity(lines.len());
    for l in lines {
        let mut parts: Vec<&str> = l.split('\n').collect();
        if parts.last() == Some(&"") {
            parts.pop();
        }
        out.extend(parts.into_iter().map(str::to_string));
    }
    out
}

/// A description as lines, each indented by two spaces; none for an absent or
/// empty description.
fn description_lines(text: Option<&str>) -> Vec<String> {
    match text {
        Some(t) if !t.is_empty() => split(vec![t.to_string()])
            .into_iter()
            .map(|l| format!("  {l}"))
            .collect(),
        _ => Vec::new(),
    }
}

/// The notation of `t`, without the backticks of its names.
fn plain(t: &FieldType) -> String {
    rtemis_r8::ir::notation::notation(t).replace('`', "")
}

/// The words of R's syntax that a name is not, after R's `isValidName()`.
const RESERVED: [&str; 19] = [
    "if",
    "else",
    "repeat",
    "while",
    "function",
    "for",
    "in",
    "next",
    "break",
    "TRUE",
    "FALSE",
    "NULL",
    "Inf",
    "NaN",
    "NA",
    "NA_integer_",
    "NA_real_",
    "NA_character_",
    "NA_complex_",
];

/// Whether R parses `name` as a symbol, as `make.names(name) == name` tests
/// it: a letter or a dot first, no digit after a first dot, then letters,
/// digits, dots, and underscores, and no reserved word.
fn syntactic(name: &str) -> bool {
    let mut chars = name.chars();
    let Some(first) = chars.next() else {
        return false;
    };
    if !(first.is_alphabetic() || first == '.') {
        return false;
    }
    if first == '.' && chars.next().is_some_and(|c| c.is_ascii_digit()) {
        return false;
    }
    name.chars()
        .all(|c| c.is_alphabetic() || c.is_ascii_digit() || c == '.' || c == '_')
        && !RESERVED.contains(&name)
}

/// A name as R code writes it: as it is where R parses it as a symbol, and in
/// backticks otherwise.
pub(crate) fn r_symbol(name: &str) -> Cow<'_, str> {
    if syntactic(name) {
        Cow::Borrowed(name)
    } else {
        Cow::Owned(format!("`{name}`"))
    }
}

/// A string as R source, in double quotes, as R's `encodeString(x, quote =
/// "\"")` writes it in a UTF-8 session.
fn r_string(s: &str) -> String {
    let mut out = String::with_capacity(s.len() + 2);
    out.push('"');
    for c in s.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\t' => out.push_str("\\t"),
            '\r' => out.push_str("\\r"),
            '\u{7}' => out.push_str("\\a"),
            '\u{8}' => out.push_str("\\b"),
            '\u{c}' => out.push_str("\\f"),
            '\u{b}' => out.push_str("\\v"),
            c if (c as u32) < 0x20 || c as u32 == 0x7f => {
                out.push_str(&format!("\\{:03o}", c as u32));
            }
            c => out.push(c),
        }
    }
    out.push('"');
    out
}

/// R source of the items of a vector: the item alone for one item without a
/// name, and `c(...)` otherwise, each named item `name = item`.
fn vector_text(items: Vec<String>, names: Option<Vec<Option<String>>>) -> String {
    let items: Vec<String> = match &names {
        Some(names) => items
            .into_iter()
            .zip(names.iter())
            .map(|(item, n)| {
                let n = n.as_deref().unwrap_or("NA");
                format!(
                    "{} = {item}",
                    if syntactic(n) {
                        n.to_string()
                    } else {
                        format!("`{n}`")
                    }
                )
            })
            .collect(),
        None => items,
    };
    if items.len() == 1 && names.is_none() {
        items.into_iter().next().unwrap_or_default()
    } else {
        format!("c({})", items.join(", "))
    }
}

/// A double as R source: the fewest digits that identify it, as R8's JSON
/// writer writes it (ECMAScript's shortest form), and `NA`, `NaN`, `Inf`, or
/// `-Inf`.
fn double_text(x: f64) -> String {
    if crate::rview::is_na_real(x) {
        "NA".to_string()
    } else if x.is_nan() {
        "NaN".to_string()
    } else if x.is_infinite() {
        if x > 0.0 { "Inf" } else { "-Inf" }.to_string()
    } else {
        serde_json::Number::from_f64(x)
            .map(|n| rtemis_r8::canonical::canonical_text(&serde_json::Value::Number(n)))
            .unwrap_or_default()
    }
}

/// A number of the IR as R source of a double: an integer by its digits as
/// written, and a fraction or an exponent by its shortest form.
fn number_text(n: &Number) -> String {
    match n {
        Number::I64(i) => i.to_string(),
        Number::U64(u) => u.to_string(),
        Number::F64(x) => double_text(*x),
    }
}

/// The R source of a `POSIXct` vector of the instants `items`, each the source
/// of a UTC text (`datetime_source()`), whose `tzone` is `zone`: the instants
/// read in UTC, and `tzone` set to the zone, to `""`, or removed (`None`), so
/// that the source gives the vector's zone as well as its instants.
/// spec: R8/class-system#values-in-r
fn posixct_source(items: String, zone: Option<&str>) -> String {
    let read = format!("as.POSIXct({items}, tz = \"UTC\")");
    match zone {
        Some("UTC") => read,
        Some(z) => format!("structure({read}, tzone = {})", r_string(z)),
        None => format!("structure({read}, tzone = NULL)"),
    }
}

/// A date-time of R8's canonical form, `YYYY-MM-DDTHH:MM:SS.ffffffZ`, as
/// `as.POSIXct()` reads it: `YYYY-MM-DD HH:MM:SS`, with the fraction of a second
/// where it is not zero.
fn datetime_source(x: &str) -> String {
    let x = x.strip_suffix('Z').unwrap_or(x).replacen('T', " ", 1);
    match x.split_once('.') {
        Some((whole, frac)) => {
            let frac = frac.trim_end_matches('0');
            if frac.is_empty() {
                whole.to_string()
            } else {
                format!("{whole}.{frac}")
            }
        }
        None => x,
    }
}

/// The JSON text of a default.
fn json_text(t: &Tree) -> String {
    t.to_value().to_string()
}

/// The text of the default of the field `f` of a declaration, on one line and
/// cut at 60 characters: R source of a logical, integer, double, or character
/// value or vector, a date, a date-time, and the type and variant of an R8
/// value, and the JSON text of any other default; `None` for a field without
/// a default.
fn declared_default(f: &FieldDef, lookup: &dyn TypeLookup) -> Option<String> {
    // R reads a default of `null` as `NULL`, a field without a default.
    let d = f.default.as_deref().filter(|d| !matches!(d, Tree::Null))?;
    let base = match &f.ty {
        FieldType::Option { inner } => &**inner,
        t => t,
    };
    // One element of a scalar kind as R source, `None` where R's reading of the
    // source would not give the value.
    let scalar = |t: &Tree, kind: &FieldType| -> Option<String> {
        match (kind, t) {
            (FieldType::Logical, Tree::Bool(b)) => {
                Some(if *b { "TRUE" } else { "FALSE" }.to_string())
            }
            (FieldType::Integer(_), Tree::Num(n)) => {
                let v = match n {
                    Number::I64(i) => i32::try_from(*i).ok(),
                    Number::U64(u) => i32::try_from(*u).ok(),
                    Number::F64(x) if x.fract() == 0.0 && x.abs() <= f64::from(i32::MAX) => {
                        Some(*x as i32)
                    }
                    Number::F64(_) => None,
                };
                v.filter(|&v| v != i32::MIN).map(|v| format!("{v}L"))
            }
            (FieldType::Double(_), Tree::Num(n)) => Some(number_text(n)),
            // A position from 0, written from 1.
            (FieldType::Position, Tree::Num(Number::I64(p))) => {
                Some(format!("{}L", p + crate::rview::R_POSITION_BASE))
            }
            (FieldType::Position, Tree::Num(Number::U64(p))) => {
                Some(format!("{}L", *p as i64 + crate::rview::R_POSITION_BASE))
            }
            (FieldType::Character(_), Tree::Str(s)) => Some(r_string(s)),
            _ => None,
        }
    };
    let text = match (base, d) {
        (FieldType::Named { name }, _) => {
            // A value of an enum is its variant's name, or an object with a tag.
            let tag = match lookup.find(name) {
                Some(TypeDef::Enum(e)) => Some(e.tag.as_str().to_string()),
                _ => None,
            };
            let variant = match d {
                Tree::Str(v) => Some(v.to_string()),
                Tree::Object(_) => tag.as_deref().and_then(|t| d.get(t)).and_then(|v| match v {
                    Tree::Str(v) => Some(v.to_string()),
                    _ => None,
                }),
                _ => None,
            };
            let members = match d {
                Tree::Object(m) => m.len(),
                Tree::Array(a) => a.len(),
                _ => 0,
            };
            let more = matches!(d, Tree::Object(_) | Tree::Array(_))
                && members > usize::from(variant.is_some());
            format!(
                "{name}{}{}",
                variant.map(|v| format!("@{v}")).unwrap_or_default(),
                if more { "(...)" } else { "" }
            )
        }
        // A non-finite number, which JSON writes as a string.
        (FieldType::Double(_), Tree::Str(s)) => match &**s {
            "Infinity" => "Inf".to_string(),
            "-Infinity" => "-Inf".to_string(),
            s => s.to_string(),
        },
        (FieldType::Date, Tree::Str(s)) => format!("as.Date({})", r_string(s)),
        (FieldType::CivilDatetime, Tree::Str(s)) => {
            format!("r8as_civil({})", r_string(&datetime_source(s)))
        }
        (FieldType::Posixct { zone, .. }, Tree::Str(s)) => posixct_source(
            format!("\"{}\"", datetime_source(s)),
            Some(zone.as_deref().unwrap_or("")),
        ),
        (FieldType::PosixctOpen { .. }, Tree::Str(s)) => {
            posixct_source(format!("\"{}\"", datetime_source(s)), Some(""))
        }
        (FieldType::Vec { element, .. }, Tree::Array(items)) if !items.is_empty() => {
            let texts: Option<Vec<String>> = items.iter().map(|t| scalar(t, element)).collect();
            texts.map_or_else(|| json_text(d), |t| vector_text(t, None))
        }
        (kind, t) => scalar(t, kind).unwrap_or_else(|| json_text(t)),
    };
    Some(rtemis_r8::message::cut_text(&text, 60))
}

/// The text of a rule, its invariant and `when` with its condition, in the
/// core's syntax of rules.
pub(crate) fn rule_text(invariant: &Logic, when: Option<&Logic>) -> String {
    let invariant = rtemis_r8::rules::text::text_in(invariant, &rtemis_r8::problem::r::RSyntax);
    match when {
        Some(w) => format!(
            "{invariant}, when {}",
            rtemis_r8::rules::text::text_in(w, &rtemis_r8::problem::r::RSyntax)
        ),
        None => invariant,
    }
}

/// The text of the rule `x`, an R list of `rule()` or of a declaration: its
/// invariant and `when` with its condition.
///
/// @param x List: The rule.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_rule_line_text(x: Robj) -> Result<String> {
    let r: RuleDef = crate::irde::from_r(unsafe { x.get() })
        .map_err(|e| fail(format!("the rule does not read: {e}")))?;
    Ok(rule_text(&r.invariant, r.when.as_ref()))
}

/// Whether `x` has no attribute but its names.
fn plain_vector(x: SEXP) -> bool {
    match crate::rview::attrib_count(x) {
        0 => true,
        1 => !is_null(crate::rview::attr(x, crate::rview::sym_names())),
        _ => false,
    }
}

/// The names of `x`, `None` where it has none.
fn names_of(x: SEXP) -> Option<Vec<Option<String>>> {
    let n = crate::rview::attr(x, crate::rview::sym_names());
    if is_null(n) {
        return None;
    }
    Some(
        strings(n)
            .into_iter()
            .map(|s| s.map(|s| s.into_owned()))
            .collect(),
    )
}

/// The R source of an R value, on one line and cut at 60 characters: the type
/// and the variant of an R8 value; a date as `as.Date()`, a date-time as
/// `as.POSIXct(tz = "UTC")`, a civil date-time as `r8as_civil()`, a double in the fewest digits that identify it, an
/// integer with `L`, each vector with its names. Another value is the text
/// `deparsed`, which R's `deparse()` writes, cut; `NULL` where `deparsed` is
/// `NULL`.
///
/// @param x The value.
/// @param deparsed Optional Character: `deparse1(x)`.
/// @return Character, or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_default_text(x: Robj, deparsed: Robj) -> Robj {
    let xs = unsafe { x.get() };
    let n = xlen(xs);
    let text = if let Some(t) = crate::value::type_name(xs) {
        let variant = crate::value::variant(xs);
        let named = xlen(crate::rview::attr(xs, crate::rview::sym_names())) > 0;
        Some(format!(
            "{t}{}{}",
            variant.map(|v| format!("@{v}")).unwrap_or_default(),
            if named { "(...)" } else { "" }
        ))
    } else if inherits(xs, "Date")
        && n > 0
        && matches!(sexptype(xs), SEXPTYPE::REALSXP | SEXPTYPE::INTSXP)
    {
        let items: Vec<String> = (0..n)
            .map(|i| match crate::rview::number_elt(xs, i) {
                Some(d) if d.is_finite() => {
                    format!("\"{}\"", rtemis_r8::canonical::date_text(d.floor() as i64))
                }
                _ => "NA".to_string(),
            })
            .collect();
        Some(format!("as.Date({})", vector_text(items, None)))
    } else if inherits(xs, "POSIXct")
        && n > 0
        && matches!(sexptype(xs), SEXPTYPE::REALSXP | SEXPTYPE::INTSXP)
    {
        let items: Vec<String> = (0..n)
            .map(|i| match crate::rview::number_elt(xs, i) {
                Some(s) if s.is_finite() => format!(
                    "\"{}\"",
                    datetime_source(&rtemis_r8::canonical::datetime_text(
                        rtemis_r8::access::micros_nearest(s)
                    ))
                ),
                _ => "NA".to_string(),
            })
            .collect();
        let tz = crate::rview::attr(xs, crate::rview::sym_tzone());
        let zone = (!is_null(tz)).then(|| crate::rview::host_zone(xs));
        Some(posixct_source(
            vector_text(items, None),
            zone.as_ref().map(|z| z.name().unwrap_or("")),
        ))
    } else if inherits(xs, "r8_civil_datetime")
        && n > 0
        && matches!(sexptype(xs), SEXPTYPE::REALSXP | SEXPTYPE::INTSXP)
    {
        let items: Vec<String> = (0..n)
            .map(|i| match crate::rview::number_elt(xs, i) {
                Some(m) if m.is_finite() => {
                    format!("\"{}\"", rtemis_r8::civil::display(m as i64))
                }
                _ => "NA".to_string(),
            })
            .collect();
        Some(format!("r8as_civil({})", vector_text(items, None)))
    } else if sexptype(xs) == SEXPTYPE::REALSXP && plain_vector(xs) && n > 0 {
        let items = (0..n)
            .map(|i| double_text(crate::rview::real_elt(xs, i)))
            .collect();
        Some(vector_text(items, names_of(xs)))
    } else if sexptype(xs) == SEXPTYPE::INTSXP && plain_vector(xs) && n > 0 {
        let items = (0..n)
            .map(|i| match crate::rview::int_elt(xs, i) {
                i32::MIN => "NA_integer_".to_string(),
                v => format!("{v}L"),
            })
            .collect();
        Some(vector_text(items, names_of(xs)))
    } else {
        None
    };
    match text {
        Some(t) => Robj::from(rtemis_r8::message::cut_text(&t, 60)),
        None if sexptype(unsafe { deparsed.get() }) == SEXPTYPE::STRSXP => Robj::from(
            rtemis_r8::message::cut_text(deparsed.as_str().unwrap_or_default(), 60),
        ),
        None => Robj::from(()),
    }
}

/// The line of a field, `name: type [unit] = default`, and its description on
/// the next line, indented by two more spaces.
fn field_line(indent: &str, f: &FieldDef, default: Option<String>) -> String {
    let mut s = format!("{indent}{}: {}", r_symbol(f.name.as_str()), plain(&f.ty));
    if let Some(u) = f.unit.as_deref().filter(|u| !u.is_empty()) {
        s.push_str(&format!(" [{u}]"));
    }
    if let Some(d) = default {
        s.push_str(&format!(" = {d}"));
    }
    if !f.description.is_empty() {
        s.push_str(&format!("\n{indent}  {}", f.description));
    }
    s
}

/// The lines of fields.
fn field_lines<'f>(
    lines: &mut Vec<String>,
    fields: impl Iterator<Item = &'f FieldDef>,
    indent: &str,
    lookup: &dyn TypeLookup,
) {
    for f in fields {
        lines.push(field_line(indent, f, declared_default(f, lookup)));
    }
}

/// The line of a rule, `rule ID: invariant`.
fn rule_line(indent: &str, id: Option<&str>, text: &str) -> String {
    format!(
        "{indent}rule{}: {text}",
        id.map(|id| format!(" {id}")).unwrap_or_default(),
    )
}

/// The lines of a declaration's rules.
fn rule_lines(lines: &mut Vec<String>, rules: &[RuleDef], indent: &str) {
    for r in rules {
        lines.push(rule_line(
            indent,
            r.id.as_ref().map(|id| id.as_str()),
            &rule_text(&r.invariant, r.when.as_ref()),
        ));
    }
}

/// The lines of a table's columns, and the line of a table open to other
/// columns.
fn column_lines(
    lines: &mut Vec<String>,
    columns: &[ColumnDef],
    open: bool,
    lookup: &dyn TypeLookup,
) {
    field_lines(lines, columns.iter().map(|c| &c.field), "  ", lookup);
    if open {
        lines.push("  and other columns".to_string());
    }
}

/// The text of a registered type object: the header `<r8 kind name vN>`, with
/// the type it extends, its description, its fields, columns, or variants, and
/// its rules.
///
/// @param name Character: The qualified name.
/// @return Character: The lines.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_type_lines(name: crate::utf8::Utf8) -> Result<Vec<String>> {
    let name: &str = &name;
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let reg = crate::declare::registry().snapshot();
    let lookup: &dyn TypeLookup = &*reg;
    let def = lookup
        .find(&q)
        .ok_or_else(|| fail(format!("`{name}` is not registered")))?;
    // "table" alone names a value of the type; its values print as
    // `<ns::Name table>`.
    let (kind, extends, description) = match def {
        TypeDef::Struct(s) => ("struct", s.extends.as_ref(), s.description.as_str()),
        TypeDef::Table(t) => ("table type", None, t.description.as_str()),
        TypeDef::Enum(e) => ("enum", None, e.description.as_str()),
    };
    let mut lines = vec![format!(
        "<r8 {kind} {name} v{}{}>",
        def.version(),
        extends.map(|e| format!(" extends {e}")).unwrap_or_default()
    )];
    lines.extend(description_lines(Some(description)));
    match def {
        TypeDef::Struct(s) => {
            field_lines(&mut lines, s.fields.iter(), "  ", lookup);
            rule_lines(&mut lines, &s.rules, "  ");
        }
        TypeDef::Table(t) => {
            column_lines(&mut lines, &t.columns, t.open, lookup);
            rule_lines(&mut lines, &t.rules, "  ");
        }
        TypeDef::Enum(e) => {
            for v in &e.variants {
                let n = v.name.as_str();
                match &v.kind {
                    VariantKind::Unit => lines.push(format!("  {n}")),
                    VariantKind::Newtype { of } => lines.push(format!("  {n}: {of}")),
                    VariantKind::Struct { fields, rules } => {
                        lines.push(format!("  {n}"));
                        field_lines(&mut lines, fields.iter(), "    ", lookup);
                        rule_lines(&mut lines, rules, "    ");
                    }
                }
            }
        }
    }
    Ok(split(lines))
}

/// The text of a variant that a call constructs: the header `<r8 variant
/// enum@Variant>`, with the type that a newtype variant holds, its description,
/// the fields that its constructor takes, and its rules.
///
/// @param name Character: The qualified name of the enum.
/// @param variant Character: The variant.
/// @return Character: The lines.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_variant_lines(name: crate::utf8::Utf8, variant: crate::utf8::Utf8) -> Result<Vec<String>> {
    let (name, variant): (&str, &str) = (&name, &variant);
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let reg = crate::declare::registry().snapshot();
    let lookup: &dyn TypeLookup = &*reg;
    let found = match lookup.find(&q) {
        Some(TypeDef::Enum(e)) => e.variants.iter().find(|v| v.name.as_str() == variant),
        _ => None,
    };
    let v = found.ok_or_else(|| fail(format!("`{name}@{variant}` is not registered")))?;
    let (of, fields, rules) = match &v.kind {
        VariantKind::Unit => (None, &[][..], &[][..]),
        VariantKind::Struct { fields, rules } => (None, fields.as_slice(), rules.as_slice()),
        VariantKind::Newtype { of } => match lookup.find(of) {
            Some(TypeDef::Struct(s)) => (Some(of), s.fields.as_slice(), s.rules.as_slice()),
            _ => return Err(fail(format!("`{of}` is not registered"))),
        },
    };
    let mut lines = vec![format!(
        "<r8 variant {name}@{variant}{}>",
        of.map(|of| format!(" of {of}")).unwrap_or_default()
    )];
    lines.extend(description_lines(Some(v.description.as_str())));
    field_lines(&mut lines, fields.iter(), "  ", lookup);
    rule_lines(&mut lines, rules, "  ");
    Ok(split(lines))
}

/// The text of a field type: its notation, and for a table one line per column,
/// as a table type prints.
///
/// @param type An `r8_field_type`.
/// @return Character: The lines.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_field_type_lines(r#type: Robj) -> Result<Vec<String>> {
    // `type_matrix()` and `type_array()` without arguments, a matrix or an
    // array of any element, which a dispatched position takes and no field
    // does: the core writes them as a base kind without an element.
    if let Some(shape) = any_element_shape(unsafe { r#type.get() }) {
        let kind = rtemis_r8::ir::TypeRef::Base {
            shape,
            element: None,
        };
        return Ok(vec![format!("<r8 field type> {kind}")]);
    }
    let ty: FieldType = crate::irde::from_r(unsafe { r#type.get() })
        .map_err(|e| fail(format!("the type does not read: {e}")))?;
    let FieldType::Table {
        columns,
        open,
        rules,
    } = &ty
    else {
        return Ok(vec![format!("<r8 field type> {}", plain(&ty))]);
    };
    let reg = crate::declare::registry().snapshot();
    let mut lines = vec!["<r8 field type> table".to_string()];
    column_lines(&mut lines, columns, *open, &*reg);
    rule_lines(&mut lines, rules, "  ");
    Ok(split(lines))
}

/// The shape of `x` where it is `list(kind = "matrix")` or `list(kind =
/// "array")` alone, the field type of R8's `type_matrix()` and `type_array()`
/// without arguments.
fn any_element_shape(x: SEXP) -> Option<rtemis_r8::ir::BaseShape> {
    if crate::rview::sexptype(x) != SEXPTYPE::VECSXP || crate::rview::xlen(x) != 1 {
        return None;
    }
    let kind = crate::rview::list_member(x, "kind").and_then(crate::rview::first_string)?;
    match &*kind {
        "matrix" => Some(rtemis_r8::ir::BaseShape::Matrix),
        "array" => Some(rtemis_r8::ir::BaseShape::Array),
        _ => None,
    }
}

/// The members of an object that R passes to [`r8_format_lines`], by name.
struct Facts(Robj);

impl Facts {
    fn get(&self, name: &str) -> SEXP {
        unsafe { crate::rview::element(&self.0, name).get() }
    }

    /// A string member, `None` where it is `NULL`, `NA`, or no string.
    fn text(&self, name: &str) -> Option<String> {
        let v = self.get(name);
        (sexptype(v) == SEXPTYPE::STRSXP && xlen(v) >= 1)
            .then(|| string_elt(v, 0).map(|s| s.into_owned()))
            .flatten()
    }

    /// A string member as R's `nzchar()` tests it: a string that is not empty.
    fn nonempty(&self, name: &str) -> Option<String> {
        self.text(name).filter(|s| !s.is_empty())
    }

    /// The strings of a member, `NA` as `None`.
    fn texts(&self, name: &str) -> Vec<Option<String>> {
        strings(self.get(name))
            .into_iter()
            .map(|s| s.map(|s| s.into_owned()))
            .collect()
    }

    /// A logical member as R's `isTRUE()` tests it.
    fn flag(&self, name: &str) -> bool {
        let v = self.get(name);
        sexptype(v) == SEXPTYPE::LGLSXP && xlen(v) == 1 && unsafe { *extendr_ffi::LOGICAL(v) } == 1
    }

    fn present(&self, name: &str) -> bool {
        !is_null(self.get(name))
    }
}

/// The notation of a field type or the name of a type object.
fn type_text(x: SEXP) -> Result<String> {
    if inherits(x, "r8_type") {
        return Ok(attr_string(x, sym_r8_name())
            .map(|s| s.into_owned())
            .unwrap_or_default());
    }
    let ty: FieldType =
        crate::irde::from_r(x).map_err(|e| fail(format!("the type does not read: {e}")))?;
    Ok(plain(&ty))
}

/// The notation of a return type as a declaration holds it: a field type, a
/// type object, the IR of one, or `"Self"`.
fn return_type_text(x: SEXP) -> Result<String> {
    if sexptype(x) == SEXPTYPE::STRSXP {
        return Ok(string_elt(x, 0).map(|s| s.into_owned()).unwrap_or_default());
    }
    type_text(x)
}

/// The lines of an `r8_params`: one per parameter, `name: type = default`, each
/// followed by its description when it has one.
fn param_lines(p: &Facts) -> Result<Vec<String>> {
    let names = p.texts("names");
    let types = p.get("types");
    let defaults = p.texts("texts");
    let descriptions = p.texts("descriptions");
    // The `...` of the boundary alone, which `params()` writes as "*".
    let closed = p.present("closed") && p.flag("closed");
    let mut lines = Vec::new();
    for (i, name) in names.iter().enumerate() {
        let shown = match name.as_deref() {
            Some("...") if closed => "*",
            Some(n) => n,
            None => "NA",
        };
        let mut line = format!("  {shown}");
        let ty = if sexptype(types) == SEXPTYPE::VECSXP && i < xlen(types) {
            unsafe { extendr_ffi::VECTOR_ELT(types, i as isize) }
        } else {
            crate::rview::nil()
        };
        if !is_null(ty) {
            line.push_str(&format!(": {}", type_text(ty)?));
        }
        if let Some(d) = defaults.get(i).cloned().flatten().filter(|d| !d.is_empty()) {
            line.push_str(&format!(" = {d}"));
        }
        lines.push(line);
        if let Some(d) = descriptions
            .get(i)
            .cloned()
            .flatten()
            .filter(|d| !d.is_empty())
        {
            lines.push(format!("    {d}"));
        }
    }
    Ok(lines)
}

/// A rule of an object, read from its R list: an `r8_rule`.
fn read_rule(x: SEXP) -> Result<RuleDef> {
    crate::irde::from_r(x).map_err(|e| fail(format!("the rule does not read: {e}")))
}

/// The lines of the rules of an object, a list of `r8_rule`.
fn object_rule_lines(rules: SEXP, indent: &str) -> Result<Vec<String>> {
    if sexptype(rules) != SEXPTYPE::VECSXP {
        return Ok(Vec::new());
    }
    (0..xlen(rules))
        .map(|i| {
            let r = read_rule(unsafe { extendr_ffi::VECTOR_ELT(rules, i as isize) })?;
            Ok(rule_line(
                indent,
                r.id.as_ref().map(|id| id.as_str()),
                &rule_text(&r.invariant, r.when.as_ref()),
            ))
        })
        .collect()
}

/// The text of an expression of the rule dialect, from its R list.
pub(crate) fn expr_text(x: SEXP) -> Result<String> {
    let e: Logic =
        crate::irde::from_r(x).map_err(|e| fail(format!("the expression does not read: {e}")))?;
    Ok(rtemis_r8::rules::text::text_in(
        &e,
        &rtemis_r8::problem::r::RSyntax,
    ))
}

/// The text of an object that a declaration is written with: a field, a rule,
/// a variant, parameters, a method, or a host class, from its members.
///
/// @param kind Character \{"field", "rule", "calc", "each", "variant",
///   "params", "trait_method", "impl_method", "host_class"\}: The object.
/// @param facts List: The object's members, and the R texts of its defaults;
///   `format()` of each class names them.
/// @return Character: The lines.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_format_lines(kind: &str, facts: List) -> Result<Vec<String>> {
    let f = Facts(facts.into());
    let mut lines = Vec::new();
    match kind {
        "field" => {
            let column = f.flag("column");
            let mut head = format!(
                "{}{}",
                if column {
                    "<r8 column> "
                } else {
                    "<r8 field> "
                },
                type_text(f.get("type"))?
            );
            if let Some(d) = f.text("default") {
                head.push_str(&format!(" = {d}"));
            }
            lines.push(head);
            lines.extend(description_lines(f.text("description").as_deref()));
            if f.present("unit") {
                lines.push(format!("  unit: {}", f.text("unit").unwrap_or_default()));
            }
            if f.flag("unique") {
                lines.push("  unique".to_string());
            }
            if column && f.flag("absent") {
                lines.push("  may be absent".to_string());
            }
            if f.flag("sensitive") {
                lines.push("  sensitive".to_string());
            }
            match f.text("policy").as_deref() {
                Some("computed") => {
                    lines.push(format!("  computed: {}", expr_text(f.get("computed"))?));
                }
                Some(_) => lines.push("  filled from the context".to_string()),
                None => {}
            }
        }
        "rule" => {
            let r = read_rule(unsafe { f.0.get() })?;
            lines.push(format!(
                "<r8 rule{}> {}",
                r.id.as_ref().map(|id| format!(" {id}")).unwrap_or_default(),
                rule_text(&r.invariant, r.when.as_ref())
            ));
            lines.extend(description_lines(r.description.as_deref()));
        }
        "calc" => lines.push(format!("<r8 calc> {}", expr_text(f.get("expr"))?)),
        "each" => lines.push(format!("<r8 each> {}", expr_text(f.get("expr"))?)),
        "variant" => {
            let fields = f.get("fields");
            let names = strings(crate::rview::attr(fields, crate::rview::sym_names()));
            let n = if sexptype(fields) == SEXPTYPE::VECSXP {
                xlen(fields)
            } else {
                0
            };
            let defaults = f.texts("defaults");
            let mut head = "<r8 variant>".to_string();
            let of = f.get("of");
            if !is_null(of) {
                head.push_str(&format!(" of {}", type_text(of)?));
            } else if names.is_empty() {
                head.push_str(" unit");
            }
            lines.push(head);
            lines.extend(description_lines(f.text("description").as_deref()));
            for (i, name) in names.iter().enumerate().take(n) {
                let member = unsafe { extendr_ffi::VECTOR_ELT(fields, i as isize) };
                let text = if inherits(member, "r8_field") {
                    // The first line of the field's text, without `<r8 field> `.
                    let field = Facts(unsafe { Robj::from_sexp(member) });
                    format!(
                        "{}{}{}",
                        if inherits(member, "r8_column") {
                            "<r8 column> "
                        } else {
                            ""
                        },
                        type_text(field.get("type"))?,
                        defaults
                            .get(i)
                            .cloned()
                            .flatten()
                            .map(|d| format!(" = {d}"))
                            .unwrap_or_default()
                    )
                } else {
                    type_text(member)?
                };
                lines.push(format!("  {}: {text}", name.as_deref().unwrap_or("NA")));
            }
            lines.extend(object_rule_lines(f.get("rules"), "  ")?);
        }
        "params" => {
            lines.push("<r8 params>".to_string());
            lines.extend(param_lines(&f)?);
        }
        "trait_method" => {
            lines.push("<r8 trait method>".to_string());
            lines.extend(description_lines(f.text("description").as_deref()));
            lines.extend(param_lines(&Facts(crate::rview::element(&f.0, "params")))?);
            let returns = f.get("return_type");
            if !is_null(returns) {
                lines.push(format!("  returns {}", return_type_text(returns)?));
            }
            let dispatch = f.texts("dispatch");
            if dispatch.len() > 1 {
                let on: Vec<&str> = dispatch
                    .iter()
                    .map(|d| d.as_deref().unwrap_or("NA"))
                    .collect();
                lines.push(format!("  dispatches on {}", on.join(", ")));
            }
            if f.present("default_impl") {
                lines.push("  with a default implementation".to_string());
            }
            if f.flag("stochastic") {
                lines.push("  stochastic".to_string());
            }
        }
        "impl_method" => {
            let formals: Vec<String> = f
                .texts("formals")
                .into_iter()
                .map(|n| n.unwrap_or_else(|| "NA".to_string()))
                .collect();
            lines.push(format!("<r8 impl method> function({})", formals.join(", ")));
            let returns = f.get("return_type");
            if !is_null(returns) {
                lines.push(format!("  returns {}", return_type_text(returns)?));
            }
        }
        "host_class" => lines.push(format!(
            "<r8 host class \"{}\"{}, {}>",
            f.text("class").unwrap_or_default(),
            f.nonempty("package")
                .map(|p| format!(" of {p}"))
                .unwrap_or_default(),
            f.text("system").unwrap_or_default().to_uppercase()
        )),
        other => return Err(fail(format!("no text of `{other}`"))),
    }
    Ok(lines)
}

extendr_module! {
    mod format;
    fn r8_default_text;
    fn r8_rule_line_text;
    fn r8_type_lines;
    fn r8_variant_lines;
    fn r8_field_type_lines;
    fn r8_format_lines;
}

#[cfg(test)]
mod tests {
    use super::{split, syntactic};

    #[test]
    fn splits_lines_as_r_does() {
        let s = |x: &str| split(vec![x.to_string()]);
        assert!(s("").is_empty());
        assert_eq!(s("a\n"), ["a"]);
        assert_eq!(s("a\n\nb"), ["a", "", "b"]);
        assert_eq!(s("\n"), [""]);
        assert_eq!(s("\na"), ["", "a"]);
        assert_eq!(s("a\n\n"), ["a", ""]);
    }

    #[test]
    fn names_r_parses_as_symbols() {
        for n in ["a", "x.y_z", "...", "..1", "Sepal.Length", "caf\u{e9}"] {
            assert!(syntactic(n), "{n}");
        }
        for n in [
            "",
            "if",
            "in",
            "TRUE",
            "NA_real_",
            ".1a",
            "_a",
            "a b",
            "Age (years)",
        ] {
            assert!(!syntactic(n), "{n}");
        }
    }
}
