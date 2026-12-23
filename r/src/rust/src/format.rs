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

use extendr_api::prelude::*;
use extendr_api::{Error, Result, SEXP};
use extendr_ffi::SEXPTYPE;
use rtemis_r8::ir::{FieldType, Literal, Logic, RuleDef};
use rtemis_r8::layout::declaration::{
    self, DeclarationObject, FieldFill, ParamText, ParamsText, TypeText, VariantMember,
};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::r::RSyntax;
use rtemis_r8::rules::TypeLookup;

use crate::rview::{
    attr_string, inherits, is_null, sexptype, string_elt, strings, sym_r8_name, xlen,
};

fn fail(message: impl Into<String>) -> Error {
    Error::Other(message.into())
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

/// The first line of a print of an object that has the class of an R8 value
/// and is not one
/// (`rtemis_r8::diagnostic::messages::dispatch::not_a_value_print()`).
///
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_not_value_text() -> String {
    rtemis_r8::diagnostic::messages::dispatch::not_a_value_print(&rtemis_r8::problem::r::RSyntax)
}

/// `(x, i) -> literal`: element `i` of the logical, integer, double, or
/// character vector `x`, `Literal::Null` for R's `NA`.
fn item(xs: SEXP, i: usize) -> Literal {
    match sexptype(xs) {
        SEXPTYPE::LGLSXP => match crate::rview::int_elt(xs, i) {
            i32::MIN => Literal::Null,
            v => Literal::Logical(v != 0),
        },
        SEXPTYPE::INTSXP => match crate::rview::int_elt(xs, i) {
            i32::MIN => Literal::Null,
            v => Literal::Integer(v),
        },
        SEXPTYPE::REALSXP => match crate::rview::real_elt(xs, i) {
            x if crate::rview::is_na_real(x) => Literal::Null,
            x => Literal::Double(rtemis_r8::ir::Double::value(x)),
        },
        SEXPTYPE::STRSXP => {
            string_elt(xs, i).map_or(Literal::Null, |s| Literal::Character(s.into()))
        }
        _ => Literal::Null,
    }
}

/// `(x, of) -> literals`: the items of the vector `x`, each a number read
/// by `of`, `Literal::Null` for one that is not finite.
fn numbers(xs: SEXP, of: impl Fn(f64) -> Literal) -> Vec<Literal> {
    (0..xlen(xs))
        .map(|i| match crate::rview::number_elt(xs, i) {
            Some(x) if x.is_finite() => of(x),
            _ => Literal::Null,
        })
        .collect()
}

/// `x -> source`: the R source of a plain logical, integer, double, or
/// character vector `x` with its names (`problem::r::vector_source()`);
/// `None` for another value and for an empty vector with names.
fn plain_text(xs: SEXP) -> Option<String> {
    let ty = match sexptype(xs) {
        SEXPTYPE::LGLSXP => FieldType::Logical,
        SEXPTYPE::INTSXP => FieldType::Integer(Default::default()),
        SEXPTYPE::REALSXP => FieldType::Double(Default::default()),
        SEXPTYPE::STRSXP => FieldType::Character(Default::default()),
        _ => return None,
    };
    let names = names_of(xs);
    if !plain_vector(xs) || (xlen(xs) == 0 && names.is_some()) {
        return None;
    }
    let items: Vec<Literal> = (0..xlen(xs)).map(|i| item(xs, i)).collect();
    let names: Option<Vec<Option<&str>>> = names
        .as_ref()
        .map(|n| n.iter().map(|n| n.as_deref()).collect());
    rtemis_r8::problem::r::vector_source(&items, &ty, names.as_deref())
}

/// `x -> source`: the R source of a factor `x` whose attributes are its
/// levels and its class (`problem::r::factor_source()`); `None` for another
/// value.
fn factor_text(xs: SEXP) -> Option<String> {
    let levels = crate::rview::attr(xs, crate::rview::sym_levels());
    if sexptype(xs) != SEXPTYPE::INTSXP
        || sexptype(levels) != SEXPTYPE::STRSXP
        || crate::rview::attrib_count(xs) != 2
    {
        return None;
    }
    let levels: Vec<Box<str>> = (strings(levels).into_iter())
        .map(|l| l.map(|l| l.into()))
        .collect::<Option<_>>()?;
    let cells: Vec<Literal> = (0..xlen(xs))
        .map(|i| match crate::rview::int_elt(xs, i) {
            i32::MIN => Some(Literal::Null),
            c => (usize::try_from(c).ok())
                .and_then(|c| levels.get(c.checked_sub(1)?))
                .map(|l| Literal::Character(l.clone())),
        })
        .collect::<Option<_>>()?;
    rtemis_r8::problem::r::factor_source(&cells, &levels, inherits(xs, "ordered"))
}

/// `(default, type) -> text`: the text of the R value `x`, the default of a
/// field of the field type `ty`, as the print of a registered type writes it
/// (`layout::declaration::default_line()`); `None` where `ty` is no field type
/// or `x` no value of it. spec: R8/class-system#notation-of-a-type
fn typed_default_text(x: SEXP, ty: SEXP) -> Option<String> {
    if is_null(ty) {
        return None;
    }
    let ty: FieldType = crate::irde::from_r(ty).ok()?;
    let reg = crate::declare::registry().snapshot();
    let l = crate::reader::default_value(x, &ty, &*reg, "", "").ok()?;
    Some(declaration::default_line(&l, &ty, &*reg, &RSyntax))
}

/// `(x, type, deparsed) -> text`: the R source of an R value, on one line and
/// cut at 60 characters: of a default of the field type `type`, the text that
/// the print of a registered type writes (`typed_default_text()`); otherwise
/// written by the core's R literals: the type and the
/// variant of an R8 value; a factor; a date, a date-time with its `tzone`,
/// and a civil date-time; and a logical, integer, double, or character
/// vector with its names (`problem::r::vector_source()`). Another value is
/// the text `deparsed`, which R's `deparse()` writes, cut; `NULL` where
/// `deparsed` is `NULL`. spec: R8/class-system#notation-of-a-type
///
/// @param x The value.
/// @param type Optional: the field type of the default `x`.
/// @param deparsed Optional Character: `deparse1(x)`.
/// @return Character, or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_default_text(x: Robj, r#type: Robj, deparsed: Robj) -> Robj {
    if let Some(t) = typed_default_text(unsafe { x.get() }, unsafe { r#type.get() }) {
        return Robj::from(t);
    }
    use rtemis_r8::problem::r::{datetimes_source, vector_source};
    let xs = unsafe { x.get() };
    let numeric = matches!(sexptype(xs), SEXPTYPE::REALSXP | SEXPTYPE::INTSXP);
    let text = if let Some(t) = crate::value::type_name(xs) {
        let variant = crate::value::variant(xs);
        let named = xlen(crate::rview::attr(xs, crate::rview::sym_names())) > 0;
        Some(format!(
            "{t}{}{}",
            variant.map(|v| format!("@{v}")).unwrap_or_default(),
            if named { "(...)" } else { "" }
        ))
    } else if inherits(xs, "factor") {
        factor_text(xs)
    } else if inherits(xs, "Date") && numeric {
        let items = numbers(xs, |d| Literal::Date(d.floor() as i32));
        vector_source(&items, &FieldType::Date, None)
    } else if inherits(xs, "POSIXct") && numeric {
        let items = numbers(xs, |s| Literal::Datetime {
            micros: rtemis_r8::access::micros_nearest(s),
            zone: None,
        });
        let tz = crate::rview::attr(xs, crate::rview::sym_tzone());
        let zone = (!is_null(tz)).then(|| crate::rview::host_zone(xs));
        datetimes_source(&items, zone.as_ref().map(|z| z.name().unwrap_or("")), None)
    } else if inherits(xs, "r8_civil_datetime") && numeric {
        let items = numbers(xs, |m| Literal::CivilDatetime(m as i64));
        vector_source(&items, &FieldType::CivilDatetime, None)
    } else {
        plain_text(xs)
    };
    match text {
        Some(t) => Robj::from(rtemis_r8::message::cut_text(&t, 60)),
        None if sexptype(unsafe { deparsed.get() }) == SEXPTYPE::STRSXP => Robj::from(
            rtemis_r8::message::cut_text(deparsed.as_str().unwrap_or_default(), 60),
        ),
        None => Robj::from(()),
    }
}

/// The text of a registered type object: the header `<r8 kind name vN>`, with
/// the type it extends, its description, its fields, columns, or variants, and
/// its rules.
///
/// @param name Character: The qualified name.
/// @return Character: The lines; or for a type that the registry does not
///   hold, the refusal `unknown_type` of class `r8_refused`, which
///   `format.r8_type()` raises.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_type_lines(name: crate::utf8::Utf8) -> Result<Robj> {
    let name: &str = &name;
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let reg = crate::declare::registry().snapshot();
    let lookup: &dyn TypeLookup = &*reg;
    let Some(def) = lookup.find(&q) else {
        return Ok(crate::declare::unknown_type(name));
    };
    Ok(declaration::type_lines(name, def, lookup, &RSyntax).into())
}

/// The text of a variant that a call constructs: the header `<r8 variant
/// enum@Variant>`, with the type that a newtype variant holds, its description,
/// the fields that its constructor takes, and its rules.
///
/// @param name Character: The qualified name of the enum.
/// @param variant Character: The variant.
/// @return Character: The lines; or for an enum, a variant, or the struct of a
///   newtype variant that the registry does not hold, the refusal
///   `unknown_type` of class `r8_refused`, which
///   `format.r8_variant_constructor()` raises.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_variant_lines(name: crate::utf8::Utf8, variant: crate::utf8::Utf8) -> Result<Robj> {
    let (name, variant): (&str, &str) = (&name, &variant);
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let reg = crate::declare::registry().snapshot();
    Ok(
        match declaration::variant_lines(&q, variant, &*reg, &RSyntax) {
            Ok(lines) => lines.into(),
            Err(missing) => crate::declare::unknown_type(&missing),
        },
    )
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
        return Ok(declaration::any_element_lines(shape));
    }
    let ty: FieldType = crate::irde::from_r(unsafe { r#type.get() })
        .map_err(|e| fail(format!("the type does not read: {e}")))?;
    let reg = crate::declare::registry().snapshot();
    Ok(declaration::field_type_lines(&ty, &*reg, &RSyntax))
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

/// The type of an object: the name of a type object, or a field type.
fn type_text(x: SEXP) -> Result<TypeText> {
    if inherits(x, "r8_type") {
        return Ok(TypeText::Name(
            attr_string(x, sym_r8_name())
                .map(|s| s.into_owned())
                .unwrap_or_default(),
        ));
    }
    let ty: FieldType =
        crate::irde::from_r(x).map_err(|e| fail(format!("the type does not read: {e}")))?;
    Ok(TypeText::Field(ty))
}

/// A return type as a declaration holds it: a field type, a type object, the
/// IR of one, or `"Self"`; `None` for `NULL`.
fn return_type(x: SEXP) -> Result<Option<TypeText>> {
    if is_null(x) {
        return Ok(None);
    }
    if sexptype(x) == SEXPTYPE::STRSXP {
        return Ok(Some(TypeText::Name(
            crate::rview::first_string(x)
                .map(|s| s.into_owned())
                .unwrap_or_default(),
        )));
    }
    type_text(x).map(Some)
}

/// The parameters of an `r8_params`, from its members `names`, `types`,
/// `texts`, `descriptions`, and `closed`.
fn params_of(p: &Facts) -> Result<ParamsText> {
    let types = p.get("types");
    let defaults = p.texts("texts");
    let descriptions = p.texts("descriptions");
    let params = (p.texts("names").into_iter().enumerate())
        .map(|(i, name)| {
            let ty = if sexptype(types) == SEXPTYPE::VECSXP && i < xlen(types) {
                unsafe { extendr_ffi::VECTOR_ELT(types, i as isize) }
            } else {
                crate::rview::nil()
            };
            Ok(ParamText {
                name,
                ty: (!is_null(ty)).then(|| type_text(ty)).transpose()?,
                default: defaults.get(i).cloned().flatten(),
                description: descriptions.get(i).cloned().flatten(),
            })
        })
        .collect::<Result<_>>()?;
    Ok(ParamsText {
        params,
        closed: p.present("closed") && p.flag("closed"),
    })
}

/// A rule of an object, read from its R list: an `r8_rule`.
fn read_rule(x: SEXP) -> Result<RuleDef> {
    crate::irde::from_r(x).map_err(|e| fail(format!("the rule does not read: {e}")))
}

/// The rules of an object, a list of `r8_rule`.
fn object_rules(rules: SEXP) -> Result<Vec<RuleDef>> {
    if sexptype(rules) != SEXPTYPE::VECSXP {
        return Ok(Vec::new());
    }
    (0..xlen(rules))
        .map(|i| read_rule(unsafe { extendr_ffi::VECTOR_ELT(rules, i as isize) }))
        .collect()
}

/// An expression of the rule dialect, from its R list.
pub(crate) fn read_expr(x: SEXP) -> Result<Logic> {
    crate::irde::from_r(x).map_err(|e| fail(format!("the expression does not read: {e}")))
}

/// The text of an expression of the rule dialect, from its R list.
pub(crate) fn expr_text(x: SEXP) -> Result<String> {
    Ok(rtemis_r8::rules::text::text_in(&read_expr(x)?, &RSyntax))
}

/// The object of the kind `kind` that a declaration is written with, read
/// from its members `f`.
fn object_of(kind: &str, f: &Facts) -> Result<DeclarationObject> {
    Ok(match kind {
        "field" => DeclarationObject::Field {
            column: f.flag("column"),
            ty: type_text(f.get("type"))?,
            default: f.text("default"),
            description: f.text("description"),
            unit: f
                .present("unit")
                .then(|| f.text("unit").unwrap_or_default()),
            unique: f.flag("unique"),
            absent: f.flag("absent"),
            sensitive: f.flag("sensitive"),
            fill: match f.text("policy").as_deref() {
                Some("computed") => Some(FieldFill::Computed(read_expr(f.get("computed"))?)),
                Some(_) => Some(FieldFill::Context),
                None => None,
            },
        },
        "rule" => DeclarationObject::Rule(read_rule(unsafe { f.0.get() })?),
        "calc" => DeclarationObject::Calc(read_expr(f.get("expr"))?),
        "each" => DeclarationObject::Each(read_expr(f.get("expr"))?),
        "variant" => {
            let fields = f.get("fields");
            let names = strings(crate::rview::attr(fields, crate::rview::sym_names()));
            let n = if sexptype(fields) == SEXPTYPE::VECSXP {
                xlen(fields)
            } else {
                0
            };
            let defaults = f.texts("defaults");
            let members = (names.iter().enumerate().take(n))
                .map(|(i, name)| {
                    let member = unsafe { extendr_ffi::VECTOR_ELT(fields, i as isize) };
                    let (ty, field) = if inherits(member, "r8_field") {
                        let field = Facts(unsafe { Robj::from_sexp(member) });
                        (
                            type_text(field.get("type"))?,
                            Some((
                                inherits(member, "r8_column"),
                                defaults.get(i).cloned().flatten(),
                            )),
                        )
                    } else {
                        (type_text(member)?, None)
                    };
                    Ok(VariantMember {
                        name: name.as_deref().map(str::to_string),
                        ty,
                        field,
                    })
                })
                .collect::<Result<_>>()?;
            let of = f.get("of");
            DeclarationObject::Variant {
                of: (!is_null(of)).then(|| type_text(of)).transpose()?,
                description: f.text("description"),
                members,
                rules: object_rules(f.get("rules"))?,
            }
        }
        "params" => DeclarationObject::Params(params_of(f)?),
        "trait_method" => DeclarationObject::TraitMethod {
            description: f.text("description"),
            params: params_of(&Facts(crate::rview::element(&f.0, "params")))?,
            returns: return_type(f.get("return_type"))?,
            dispatch: (f.texts("dispatch").into_iter())
                .map(|d| d.unwrap_or_else(|| "NA".to_string()))
                .collect(),
            default_impl: f.present("default_impl"),
            stochastic: f.flag("stochastic"),
        },
        "impl_method" => DeclarationObject::ImplMethod {
            formals: (f.texts("formals").into_iter())
                .map(|n| n.unwrap_or_else(|| "NA".to_string()))
                .collect(),
            returns: return_type(f.get("return_type"))?,
        },
        "host_class" => DeclarationObject::HostClass {
            class: f.text("class").unwrap_or_default(),
            package: f.nonempty("package"),
            system: f.text("system").unwrap_or_default(),
        },
        other => return Err(fail(format!("no text of `{other}`"))),
    })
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
    let object = object_of(kind, &Facts(facts.into()))?;
    Ok(declaration::object_lines(&object, &RSyntax))
}

/// The one-line text of a declaration in `width` columns: that of a
/// registered type, of a variant that a call constructs, of a typed function, a
/// generic, a trait, a field type of a table, and a plan of `r8explain()`
/// (`rtemis_r8::layout::declaration_line`); and the first line of the print of
/// another field type, a host class, a rule, and an expression of `calc()` or
/// `each()`, whose members alone make its text, at any width. `None` for
/// another object, and for one that does not read or that the registry lacks.
/// spec: R8/class-system#one-line-text
pub(crate) fn declaration_line(x: SEXP, width: usize) -> Option<String> {
    use rtemis_r8::layout::declaration_line::{field_type_line, type_line, variant_line};
    let text = |name: &str| attr_string(x, crate::rview::symbol_of(name));
    if inherits(x, "r8_type") {
        let name = attr_string(x, sym_r8_name())?;
        let docs = crate::declare::registry().snapshot();
        let def = docs.find(&QualifiedName::parse(&name).ok()?)?;
        return Some(type_line(&name, def, &RSyntax, width));
    }
    if inherits(x, "r8_variant_constructor") {
        let name = QualifiedName::parse(&text("r8_enum")?).ok()?;
        let docs = crate::declare::registry().snapshot();
        return variant_line(&name, &text("r8_variant")?, &*docs, &RSyntax, width);
    }
    if inherits(x, "r8_generic") {
        return crate::signature::generic_line(&text("r8_trait")?, &text("r8_method")?, width);
    }
    if inherits(x, "r8_function") {
        return crate::signature::function_line(&text("r8_function")?, width);
    }
    if inherits(x, "r8_trait") {
        let name = crate::rview::list_member(x, "name").and_then(crate::rview::first_string)?;
        return crate::signature::trait_line(&name, width);
    }
    if inherits(x, "r8_plan") {
        let headline = crate::rview::list_member(x, "headline")?;
        return Some(rtemis_r8::plan::line(&crate::rview::first_string(
            headline,
        )?));
    }
    // A host class is a field type too, so its class is read first.
    let kind = [
        ("r8_host_class", "host_class"),
        ("r8_field_type", "field_type"),
        ("r8_rule", "rule"),
        ("r8_calc", "calc"),
        ("r8_each", "each"),
    ]
    .into_iter()
    .find_map(|(class, kind)| inherits(x, class).then_some(kind))?;
    if kind == "field_type" && any_element_shape(x).is_none() {
        let ty: FieldType = crate::irde::from_r(x).ok()?;
        return Some(field_type_line(&ty, &RSyntax, width));
    }
    let object = unsafe { Robj::from_sexp(x) };
    let lines = if kind == "field_type" {
        r8_field_type_lines(object)
    } else {
        object_of(kind, &Facts(object)).map(|o| declaration::object_lines(&o, &RSyntax))
    };
    let line = lines.ok()?.into_iter().next()?;
    (!line.contains(['\n', '\r'])).then_some(line)
}

extendr_module! {
    mod format;
    fn r8_default_text;
    fn r8_not_value_text;
    fn r8_type_lines;
    fn r8_variant_lines;
    fn r8_field_type_lines;
    fn r8_format_lines;
}
