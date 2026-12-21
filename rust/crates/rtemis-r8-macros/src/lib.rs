//! The procedural macros of the R8 type system: `#[derive(R8)]`, which
//! `rtemis-r8` re-exports with its `macros` feature, and `#[r8::function]`,
//! `#[r8::methods]`, and `r8::exports!`, which `rtemis-r8-api` re-exports.
//!
//! `#[derive(R8)]` declares a Rust struct or enum as an R8 type. The
//! generated code names the runtime crate `::rtemis_r8`, so a crate that
//! uses the macro depends on `rtemis-r8` under that name.
//!
//! The derive implements `rtemis_r8::derive::Encode` and `rtemis_r8::derive::R8`:
//! the type's declaration, in the same IR a declaration in R produces, and
//! its encoding to and from the JSON form that `rtemis-r8` validates. A field's
//! R8 type comes from its Rust type's `Encode` implementation; attributes add
//! what the Rust type does not state.
//!
//! On the type: `#[r8(namespace = "rtemis", version = 1)]` (both required),
//! `tag = "type"` on an enum, `extensible` on a struct that others extend,
//! and `rule(id = "...", invariant = "<JSONLogic>",
//! when = "<JSONLogic>", description = "...")`, repeated per rule. On a field:
//! `min`, `max`, `exclusive_min` and `exclusive_max` (of a floating-point
//! field; an integer field's bounds are inclusive), `pattern`, `infinite`,
//! `nan`, `whole_doubles`, `integers`, `min_length`, `max_length`, `unique`,
//! `default = "<JSON>"`, `unit`, `sensitive`, and `context`, for a field of
//! type `Option<T>` that `r8resolve(x, context = )` fills. Doc comments are
//! descriptions. A rule's JSONLogic reads as a document's rule reads, in
//! R8's JSON form: a plain number is a double and `{"$integer": n}` an
//! integer. Each form outside the dialect is a compile error that names the
//! reader's code and the form's JSON Pointer.
//!
//! A struct extends another by embedding it: its first field, marked
//! `#[r8(extends)]`, holds the parent, a struct of `#[r8(extensible)]`, and
//! the R8 type has the parent's fields and rules, then its own.
//! `inherited(name(default = "<JSON>", sensitive, description = "..."))`
//! beside the mark changes an inherited field; the default `null` removes
//! the inherited one. The derive implements `rtemis_r8::derive::Subtype` for
//! the struct, and for an extensible struct `P` the trait `PLike`: an
//! accessor per field, `to_p()`, and `with_p(value)`, implemented for `P`
//! and every struct that extends it. The types of a child's own fields are
//! `Clone`.
//!
//! The derive builds the declaration as `rtemis_r8::ir` values. A rule's
//! JSONLogic and a field's default are parsed when the crate compiles, so a
//! text that does not read is a compile error at its attribute.
//!
//! `#[r8(storage = "rust")]` on a struct also implements `rtemis_r8_api::RustStoredStruct`, and
//! on an enum `rtemis_r8_api::RustStoredEnum`; on both, `rtemis_r8_api::RustStored`, so
//! R8 holds the type's values in Rust: each field's type implements
//! `rtemis_r8_api::Field`, a `vec()` field of numbers, logicals, or bytes is
//! a `rtemis_r8_api::Buffer`, and a newtype variant's struct implements
//! `rtemis_r8_api::RustStoredStruct`. `#[r8::methods]`, `#[r8::function]`, and
//! `r8::exports!` register the struct, its impls, and the package's functions
//! with R8.

mod exports;
mod extends;
mod function;
mod methods;

use proc_macro::TokenStream;
use proc_macro2::{Span, TokenStream as Tokens};
use quote::{format_ident, quote};
use syn::{
    Attribute, Data, DeriveInput, Error, Expr, Fields, Lit, Result, UnOp, parse_macro_input,
};

/// Derives `Encode` and `R8` for a struct with named fields or an enum.
#[proc_macro_derive(R8, attributes(r8))]
pub fn derive_r8(input: TokenStream) -> TokenStream {
    let input = parse_macro_input!(input as DeriveInput);
    expand(&input)
        .unwrap_or_else(Error::into_compile_error)
        .into()
}

/// The doc comments of an item, joined into one description.
fn description(attrs: &[Attribute]) -> String {
    let mut lines = Vec::new();
    for a in attrs.iter().filter(|a| a.path().is_ident("doc")) {
        if let syn::Meta::NameValue(nv) = &a.meta
            && let Expr::Lit(l) = &nv.value
            && let Lit::Str(s) = &l.lit
        {
            lines.push(s.value().trim().to_string());
        }
    }
    lines.join(" ").trim().to_string()
}

fn valid_name(s: &str) -> bool {
    let mut c = s.chars();
    c.next().is_some_and(|f| f.is_ascii_alphabetic())
        && c.all(|x| x.is_ascii_alphanumeric() || x == '_')
}

/// The R8 name of a field's identifier.
fn field_name(ident: &syn::Ident) -> String {
    ident.to_string().trim_start_matches("r#").to_string()
}

/// The identifier that generated code binds a field to, which no parameter
/// and no other variable of the generated code has.
fn binding_ident(ident: &syn::Ident) -> syn::Ident {
    format_ident!("__r8_field_{}", field_name(ident))
}

/// The construction of the tree of a default, JSON text; `None` for `null`.
fn default_tree(s: &syn::LitStr) -> Result<Option<Tokens>> {
    let v: serde_json::Value = serde_json::from_str(&s.value())
        .map_err(|e| Error::new_spanned(s, format!("a default is JSON text: {e}")))?;
    Ok((!v.is_null()).then(|| tree_tokens(&v)))
}

/// A literal attribute value as JSON text: numbers (a leading `-` allowed),
/// strings, and booleans.
fn json_literal(e: &Expr) -> Result<String> {
    match e {
        Expr::Lit(l) => match &l.lit {
            Lit::Int(i) => Ok(i.base10_digits().to_string()),
            Lit::Float(f) => Ok(f.base10_digits().to_string()),
            Lit::Str(s) => Ok(format!("{:?}", s.value())),
            Lit::Bool(b) => Ok(b.value.to_string()),
            other => Err(Error::new_spanned(
                other,
                "expected a number, a string, or a logical",
            )),
        },
        Expr::Unary(u) if matches!(u.op, UnOp::Neg(_)) => {
            Ok(format!("-{}", json_literal(&u.expr)?))
        }
        other => Err(Error::new_spanned(other, "expected a literal")),
    }
}

/// The operators of the rule dialect, by key, and the variants of
/// `rtemis_r8::ir::Operator` they are: every operator of the core, in the
/// order of its declaration, which a test of `rtemis-r8` checks against
/// `Operator::ALL` (`ir/logic.rs`). `val`, a path, reads as `Logic::Path`; a
/// key outside the list reads as `Logic::Other`, as the core's reader of
/// documents reads it, and the compilation of the rule refuses it.
const OPERATORS: &[(&str, &str)] = &[
    ("===", "StrictEq"),
    ("!==", "StrictNe"),
    ("==", "LooseEq"),
    ("!=", "LooseNe"),
    ("<", "Lt"),
    ("<=", "Le"),
    (">", "Gt"),
    (">=", "Ge"),
    ("!", "Not"),
    ("+", "Add"),
    ("-", "Sub"),
    ("*", "Mul"),
    ("/", "Div"),
    ("floor_mod", "FloorMod"),
    ("floor_div", "FloorDiv"),
    ("min", "Min"),
    ("max", "Max"),
    ("in", "In"),
    ("cat", "Cat"),
    ("length", "Length"),
    ("subset", "Subset"),
    ("non_increasing", "NonIncreasing"),
    ("non_decreasing", "NonDecreasing"),
    ("floor", "Floor"),
    ("ceiling", "Ceiling"),
    ("round", "Round"),
    ("nrow", "Nrow"),
    ("ncol", "Ncol"),
    ("dim", "Dim"),
    ("is_null", "IsNull"),
    ("is_variant", "IsVariant"),
    ("levels", "Levels"),
    ("all", "All"),
    ("any", "Any"),
    ("if", "If"),
    ("and", "And"),
    ("or", "Or"),
    ("abs", "Abs"),
    ("sum", "Sum"),
    ("nchar", "Nchar"),
    ("mean", "Mean"),
    ("pmin", "Pmin"),
    ("pmax", "Pmax"),
    ("sqrt", "Sqrt"),
    ("log", "Log"),
    ("exp", "Exp"),
    ("is_na", "IsNa"),
    ("^", "Pow"),
    ("n", "N"),
    ("count", "Count"),
    ("median", "Median"),
    ("na_rm", "NaRm"),
    ("each", "Each"),
    ("call", "Call"),
    ("sd", "Sd"),
    ("variance", "Variance"),
    ("quantile", "Quantile"),
    ("n_unique", "NUnique"),
    ("na_count", "NaCount"),
    ("first", "First"),
    ("last", "Last"),
    ("log10", "Log10"),
    ("log2", "Log2"),
    ("log1p", "Log1p"),
    ("sign", "Sign"),
    ("trunc", "Trunc"),
    ("is_finite", "IsFinite"),
    ("coalesce", "Coalesce"),
    ("in_bounds", "InBounds"),
    ("disjoint", "Disjoint"),
    ("as_integer", "AsInteger"),
    ("as_double", "AsDouble"),
];

/// The name of the one member of an integer's JSON form, `{"$integer": n}`,
/// as `rtemis_r8::semi_structured::INTEGER_TAG` names it.
const INTEGER_TAG: &str = "$integer";

/// The construction of a `serde_json::Number`.
fn number_tokens(n: &serde_json::Number) -> Tokens {
    let ir = quote! { ::rtemis_r8::ir };
    if let Some(u) = n.as_u64() {
        quote! { #ir::Number::U64(#u) }
    } else if let Some(i) = n.as_i64() {
        quote! { #ir::Number::I64(#i) }
    } else {
        let f = n.as_f64().expect("a JSON number is finite");
        quote! { #ir::Number::F64(#f) }
    }
}

/// The construction of an `rtemis_r8::tree::Tree` of a JSON value, its
/// numbers kept as written.
fn tree_tokens(v: &serde_json::Value) -> Tokens {
    use serde_json::Value as V;
    let t = quote! { ::rtemis_r8::tree::Tree };
    match v {
        V::Null => quote! { #t::Null },
        V::Bool(b) => quote! { #t::Bool(#b) },
        V::Number(n) => {
            let n = number_tokens(n);
            quote! { #t::Num(#n) }
        }
        V::String(s) => quote! { #t::Str(#s.into()) },
        V::Array(a) => {
            let items = a.iter().map(tree_tokens);
            quote! { #t::Array(::std::boxed::Box::new([#(#items),*])) }
        }
        V::Object(m) => {
            let (k, x): (Vec<_>, Vec<_>) = m.iter().map(|(k, x)| (k, tree_tokens(x))).unzip();
            quote! { #t::Object(::std::boxed::Box::new([#((#k.into(), #x)),*])) }
        }
    }
}

/// The construction of an `rtemis_r8::ir::Logic` tree from a parsed
/// expression in R8's JSON form, as `rtemis_r8::ir::Logic::from_value` reads
/// it: an operation of an operator of the dialect with its operands in an
/// array, a path as `val` of an array of column names, a plain number as a
/// double, and `{"$integer": n}` as an integer of R8. Each form outside the
/// dialect is a refusal in `errors` with its code at its JSON Pointer `path`,
/// as the reader refuses it, and its node reads as `null`.
/// spec: R8/class-system#rules
/// spec: R8/cleanup#the-json-form-of-a-number-without-a-declared-type
fn logic_tokens(v: &serde_json::Value, path: &str, errors: &mut Vec<String>) -> Tokens {
    use serde_json::Value as V;
    let ir = quote! { ::rtemis_r8::ir };
    let mut refuse = |code: &str, at: &str, text: String| {
        errors.push(format!("{text} [{code} at {at}]"));
        quote! { #ir::Logic::Null }
    };
    match v {
        V::Null => quote! { #ir::Logic::Null },
        V::Bool(b) => quote! { #ir::Logic::Bool(#b) },
        V::Number(n) => {
            let x = n.as_f64().expect("a JSON number is finite");
            // `-0.0` reads as `0.0`, as `Double::constant` reads it.
            let x = if x == 0.0 { 0.0 } else { x };
            quote! { #ir::Logic::Double(#ir::Double::value(#x)) }
        }
        V::Object(m) if m.len() == 1 && m.contains_key(INTEGER_TAG) => {
            let n = &m[INTEGER_TAG];
            let at = format!("{path}/{INTEGER_TAG}");
            match n
                .as_f64()
                .filter(|x| x.fract() == 0.0 && x.abs() <= f64::from(i32::MAX))
            {
                // The bound makes the conversion exact.
                Some(x) => {
                    let i = x as i32;
                    quote! { #ir::Logic::Integer(#i) }
                }
                None => refuse(
                    "rule_number",
                    &at,
                    format!(
                        "the member of `{{\"$integer\": n}}` is a whole number from -2147483647 \
                         to 2147483647, found {n}; a plain number is a double"
                    ),
                ),
            }
        }
        V::String(s) => quote! { #ir::Logic::String(#s.into()) },
        V::Array(a) => {
            let items: Vec<Tokens> = (a.iter().enumerate())
                .map(|(i, x)| logic_tokens(x, &format!("{path}/{i}"), errors))
                .collect();
            quote! { #ir::Logic::Array(::std::boxed::Box::new([#(#items),*])) }
        }
        V::Object(m) => {
            let mut members = m.iter();
            let (Some((op, arg)), None) = (members.next(), members.next()) else {
                return refuse(
                    "rule_operation",
                    path,
                    format!(
                        "an operation is an object of one member, found an object of {} members",
                        m.len()
                    ),
                );
            };
            let at = format!("{path}/{}", op.replace('~', "~0").replace('/', "~1"));
            if op == "%" {
                return refuse(
                    "rule_truncated_remainder",
                    &at,
                    "the remainder in R8 rules is floored, `floor_mod`, found `%`, JSONLogic's \
                     truncated remainder"
                        .into(),
                );
            }
            if op == "var" {
                return refuse(
                    "rule_operator",
                    &at,
                    "a path in R8 rules is `val` of an array of names, found `var`, JSONLogic's \
                     operator of a path"
                        .into(),
                );
            }
            let variant = OPERATORS
                .iter()
                .find(|(name, _)| name == op)
                .map(|(_, v)| *v);
            if op != "val" && variant.is_none() {
                return refuse(
                    "rule_operator",
                    &at,
                    format!("`{op}` is not an operator of R8 rules"),
                );
            }
            let V::Array(args) = arg else {
                let found = match arg {
                    V::Null => "`null`",
                    V::Bool(_) => "a boolean",
                    V::Number(_) => "a number",
                    V::String(_) => "a string",
                    V::Array(_) => "an array",
                    V::Object(_) => "an object",
                };
                return refuse(
                    "rule_operands_form",
                    &at,
                    format!(
                        "the operands of `{op}` are an array, found {found}; write \
                         `{{\"{op}\": [x]}}`, the operand in an array"
                    ),
                );
            };
            let Some(variant) = variant else {
                // A path, `{"val": ["visit", "sbp"]}`: one or more names,
                // each a column name, which `FieldPath::new` reads.
                let names: Option<Vec<&str>> = args.iter().map(V::as_str).collect();
                return match names {
                    Some(names) if !names.is_empty() && names.iter().all(|n| is_column_name(n)) => {
                        quote! {
                            match #ir::FieldPath::new(&[#(#names),*]) {
                                ::std::result::Result::Ok(p) => #ir::Logic::Path(p),
                                ::std::result::Result::Err(_) => #ir::Logic::Null,
                            }
                        }
                    }
                    _ => refuse(
                        "rule_path",
                        &at,
                        "the operand of `val` is an array of one or more names, each a column name"
                            .into(),
                    ),
                };
            };
            let variant = format_ident!("{}", variant);
            let args: Vec<Tokens> = (args.iter().enumerate())
                .map(|(i, x)| logic_tokens(x, &format!("{at}/{i}"), errors))
                .collect();
            quote! { #ir::Logic::Call {
                op: #ir::Operator::#variant,
                args: ::std::boxed::Box::new([#(#args),*]),
            } }
        }
    }
}

/// Whether `s` is a column name, as `rtemis_r8::name::is_column_name` reads
/// it: not empty, not beginning with `$`, and without a control character.
fn is_column_name(s: &str) -> bool {
    !s.is_empty() && !s.starts_with('$') && !s.chars().any(char::is_control)
}

/// A JSONLogic attribute, parsed when the crate compiles; each form outside
/// the dialect is a compile error that names its code and JSON Pointer.
fn logic_attr(s: &syn::LitStr) -> Result<Tokens> {
    let v: serde_json::Value = serde_json::from_str(&s.value())
        .map_err(|e| Error::new_spanned(s, format!("the JSONLogic text does not read: {e}")))?;
    let mut errors = Vec::new();
    let tokens = logic_tokens(&v, "", &mut errors);
    if errors.is_empty() {
        Ok(tokens)
    } else {
        Err(Error::new_spanned(
            s,
            format!("the rule does not read: {}", errors.join("; ")),
        ))
    }
}

#[derive(Default)]
struct TypeAttrs {
    namespace: Option<String>,
    version: Option<u32>,
    tag: Option<String>,
    rules: Vec<Tokens>,
    rust_stored: bool,
    extensible: bool,
}

/// One `rule(invariant = ..., when = ..., description = ..., id = ...)`, as the
/// construction of an `rtemis_r8::ir::RuleDef`; the expressions are
/// JSONLogic text, parsed when the crate compiles, and `invariant` alone is
/// required.
fn parse_rule(meta: &syn::meta::ParseNestedMeta) -> Result<Tokens> {
    let (mut id, mut invariant, mut when, mut description) = (None, None, None, None);
    meta.parse_nested_meta(|m| {
        let s: syn::LitStr = m.value()?.parse()?;
        match m.path.get_ident().map(|i| i.to_string()).as_deref() {
            Some("id") => id = Some(s),
            Some("invariant") => invariant = Some(s),
            Some("when") => when = Some(s),
            Some("description") => description = Some(s),
            _ => return Err(m.error("a rule takes invariant, when, description, and id")),
        }
        Ok(())
    })?;
    let invariant = logic_attr(&invariant.ok_or_else(|| meta.error("a rule needs `invariant`"))?)?;
    let id = match id {
        Some(id) => {
            if !valid_name(&id.value()) {
                return Err(Error::new_spanned(
                    &id,
                    "a rule ID matches [A-Za-z][A-Za-z0-9_]*",
                ));
            }
            quote! { ::std::option::Option::Some(::rtemis_r8::derive::name(#id)) }
        }
        None => quote! { ::std::option::Option::None },
    };
    let description = match description {
        Some(m) => {
            if m.value().trim().is_empty() {
                return Err(Error::new_spanned(&m, "a rule's description is not blank"));
            }
            quote! { ::std::option::Option::Some(#m.to_string()) }
        }
        None => quote! { ::std::option::Option::None },
    };
    let when = match when {
        Some(w) => {
            let w = logic_attr(&w)?;
            quote! { ::std::option::Option::Some(#w) }
        }
        None => quote! { ::std::option::Option::None },
    };
    Ok(quote! {
        ::rtemis_r8::ir::RuleDef {
            invariant: #invariant,
            when: #when,
            description: #description,
            id: #id,
            inherited_from: ::std::option::Option::None,
        }
    })
}

fn type_attrs(attrs: &[Attribute]) -> Result<TypeAttrs> {
    let mut out = TypeAttrs::default();
    for a in attrs.iter().filter(|a| a.path().is_ident("r8")) {
        a.parse_nested_meta(|meta| {
            match meta.path.get_ident().map(|i| i.to_string()).as_deref() {
                Some("namespace") => {
                    let s: syn::LitStr = meta.value()?.parse()?;
                    if !valid_name(&s.value()) {
                        return Err(Error::new_spanned(
                            &s,
                            "a namespace matches [A-Za-z][A-Za-z0-9_]*",
                        ));
                    }
                    out.namespace = Some(s.value());
                }
                Some("version") => {
                    let i: syn::LitInt = meta.value()?.parse()?;
                    out.version = Some(i.base10_parse()?);
                }
                Some("tag") => {
                    let s: syn::LitStr = meta.value()?.parse()?;
                    out.tag = Some(s.value());
                }
                Some("rule") => out.rules.push(parse_rule(&meta)?),
                Some("extensible") => out.extensible = true,
                Some("storage") => {
                    let s: syn::LitStr = meta.value()?.parse()?;
                    match s.value().as_str() {
                        "rust" => out.rust_stored = true,
                        "r" => {}
                        _ => {
                            return Err(Error::new_spanned(&s, "storage is \"r\" or \"rust\""));
                        }
                    }
                }
                _ => {
                    return Err(meta
                        .error("expected namespace, version, tag, extensible, rule, or storage"));
                }
            }
            Ok(())
        })?;
    }
    Ok(out)
}

/// A numeric attribute value, a literal number with an optional `-`.
fn number_attr(e: &Expr) -> Result<f64> {
    json_literal(e)?
        .parse::<f64>()
        .map_err(|_| Error::new_spanned(e, "expected a number"))
}

/// Reads the attribute `key` of a field or a parameter as a constraint of
/// `rtemis_r8::derive::Constraints`; `false` when it is not one.
fn constraint(
    meta: &syn::meta::ParseNestedMeta,
    key: &str,
    constraints: &mut Vec<Tokens>,
) -> Result<bool> {
    let k = match key {
        "min" | "max" | "exclusive_min" | "exclusive_max" | "min_length" | "max_length"
        | "pattern" | "infinite" | "nan" | "unique" | "whole_doubles" | "integers" => {
            format_ident!("{}", key)
        }
        _ => return Ok(false),
    };
    let value = match key {
        "min" | "max" | "exclusive_min" | "exclusive_max" => {
            let e: Expr = meta.value()?.parse()?;
            let x = number_attr(&e)?;
            quote! { ::std::option::Option::Some(#x) }
        }
        "min_length" | "max_length" => {
            let n: syn::LitInt = meta.value()?.parse()?;
            let x: u64 = n.base10_parse()?;
            quote! { ::std::option::Option::Some(#x) }
        }
        "pattern" => {
            let s: syn::LitStr = meta.value()?.parse()?;
            quote! { ::std::option::Option::Some(#s) }
        }
        _ => quote! { true },
    };
    constraints.push(quote! { #k: #value });
    Ok(true)
}

/// The construction of one field's `rtemis_r8::ir::FieldDef`.
/// The `FieldDef` of a named field, and whether the field is sensitive.
fn field_def(field: &syn::Field) -> Result<(Tokens, bool)> {
    let ident = field.ident.as_ref().expect("named fields");
    let name = field_name(ident);
    if !valid_name(&name) {
        return Err(Error::new_spanned(
            ident,
            "a field name matches [A-Za-z][A-Za-z0-9_]*",
        ));
    }
    let ty = &field.ty;
    let mut constraints: Vec<Tokens> = Vec::new();
    let mut sensitive = false;
    let mut unit = quote! { ::std::option::Option::None };
    let mut default = quote! { ::std::option::Option::None };
    let mut resolve = quote! { ::std::option::Option::<::rtemis_r8::ir::Resolve>::None };
    for a in field.attrs.iter().filter(|a| a.path().is_ident("r8")) {
        a.parse_nested_meta(|meta| {
            let key = meta
                .path
                .get_ident()
                .map(|i| i.to_string())
                .unwrap_or_default();
            if constraint(&meta, &key, &mut constraints)? {
                return Ok(());
            }
            match key.as_str() {
                "sensitive" => sensitive = true,
                "unit" => {
                    let s: syn::LitStr = meta.value()?.parse()?;
                    unit = quote! { ::std::option::Option::Some(#s.into()) };
                }
                "default" => {
                    let s: syn::LitStr = meta.value()?.parse()?;
                    let v =
                        default_tree(&s)?.unwrap_or_else(|| tree_tokens(&serde_json::Value::Null));
                    default = quote! {
                        ::rtemis_r8::derive::field_default(
                            #name,
                            &__r8_ty,
                            #v,
                            <#ty as ::rtemis_r8::derive::Encode>::register,
                        )
                    };
                }
                "context" => {
                    resolve =
                        quote! { ::std::option::Option::Some(::rtemis_r8::ir::Resolve::Context) };
                }
                _ => return Err(meta.error("unknown R8 field attribute")),
            }
            Ok(())
        })?;
    }
    let desc = description(&field.attrs);
    let def = quote! {{
        let __r8_ty = ::rtemis_r8::derive::constrain(
            <#ty as ::rtemis_r8::derive::Encode>::field_type(),
            ::rtemis_r8::derive::Constraints {
                #(#constraints,)*
                ..::std::default::Default::default()
            },
            #resolve.is_some(),
        )
        .unwrap_or_else(|e| panic!("field `{}`: {}", #name, e));
        ::rtemis_r8::ir::FieldDef {
            name: ::rtemis_r8::derive::name(#name),
            default: #default,
            ty: __r8_ty,
            description: #desc.into(),
            sensitive: #sensitive,
            unit: #unit,
            resolve: #resolve,
            inherited_from: ::std::option::Option::None,
            extensions: ::std::option::Option::None,
        }
    }};
    Ok((def, sensitive))
}

fn fields_of(fields: &Fields) -> Result<Vec<&syn::Field>> {
    match fields {
        Fields::Named(n) => Ok(n.named.iter().collect()),
        Fields::Unit => Ok(Vec::new()),
        Fields::Unnamed(u) => Err(Error::new_spanned(u, "an R8 struct has named fields")),
    }
}

/// Encoding, decoding, and registration of named fields: each field bound
/// to its `binding_ident()` identifier is written into `__r8_m`, the object of the
/// JSON form, and read from `v`.
fn field_json(fields: &[&syn::Field]) -> (Vec<Tokens>, Vec<Tokens>, Vec<Tokens>) {
    let mut encode = Vec::new();
    let mut decode = Vec::new();
    let mut register = Vec::new();
    for f in fields {
        let ident = f.ident.as_ref().unwrap();
        let ty = &f.ty;
        let name = field_name(ident);
        let var = binding_ident(ident);
        encode.push(quote! {
            __r8_m.insert(#name.to_string(), ::rtemis_r8::derive::Encode::encode(#var).map_err(|e| format!("{}: {}", #name, e))?);
        });
        decode.push(quote! {
            #ident: ::rtemis_r8::derive::Encode::decode(v.get(#name).unwrap_or(&::rtemis_r8::derive::serde_json::Value::Null))
                .map_err(|e| format!("{}: {}", #name, e))?
        });
        register.push(quote! { <#ty as ::rtemis_r8::derive::Encode>::register(set); });
    }
    (encode, decode, register)
}

/// The typed form of named fields: each field bound to its
/// `binding_ident()` identifier is pushed onto `__r8_m`, the members of the
/// literal, and read from `__r8_m` with the cursor `__r8_c` in declared
/// order. A field's refusal names the field, and withholds the value of a
/// sensitive one: a field marked so, or one that `marked`, the expression of
/// a `&[&str]`, names.
fn field_literals(
    fields: &[&syn::Field],
    sensitive: &[bool],
    marked: &Tokens,
) -> (Vec<Tokens>, Vec<Tokens>) {
    let mut encode = Vec::new();
    let mut decode = Vec::new();
    for (f, sensitive) in fields.iter().zip(sensitive) {
        let ident = f.ident.as_ref().unwrap();
        let name = field_name(ident);
        let var = binding_ident(ident);
        let sensitive = quote! { (#sensitive || #marked.contains(&#name)) };
        encode.push(quote! {
            __r8_m.push((
                ::std::boxed::Box::from(#name),
                ::rtemis_r8::derive::Encode::to_literal(#var)
                    .map_err(|e| ::rtemis_r8::derive::refusal::field_failed(#name, #sensitive, &e))?,
            ));
        });
        decode.push(quote! {
            #ident: ::rtemis_r8::derive::Encode::from_literal(
                ::rtemis_r8::derive::member(__r8_m, &mut __r8_c, #name),
            )
            .map_err(|e| ::rtemis_r8::derive::refusal::field_failed(#name, #sensitive, &e))?
        });
    }
    (encode, decode)
}

fn expand(input: &DeriveInput) -> Result<Tokens> {
    let attrs = type_attrs(&input.attrs)?;
    let ident = &input.ident;
    let type_name = ident.to_string();
    let namespace = attrs
        .namespace
        .ok_or_else(|| Error::new(Span::call_site(), "#[r8(namespace = \"...\")] is required"))?;
    let version = attrs
        .version
        .ok_or_else(|| Error::new(Span::call_site(), "#[r8(version = N)] is required"))?;
    let qualified = format!("{namespace}::{type_name}");
    let desc = description(&input.attrs);
    let rules = &attrs.rules;
    if !input.generics.params.is_empty() {
        return Err(Error::new_spanned(
            &input.generics,
            "an R8 type has no generic parameters",
        ));
    }
    let (def, encode, decode, register, typed, members) = match &input.data {
        Data::Struct(s) => {
            let (parent, fields) = extends::split(&fields_of(&s.fields)?)?;
            let (defs, sensitive): (Vec<_>, Vec<_>) = fields
                .iter()
                .map(|f| field_def(f))
                .collect::<Result<Vec<_>>>()?
                .into_iter()
                .unzip();
            let (enc, dec, reg) = field_json(&fields);
            let (lit_enc, lit_dec) = field_literals(&fields, &sensitive, &quote! { __r8_s });
            let idents: Vec<_> = fields.iter().map(|f| f.ident.as_ref().unwrap()).collect();
            let vars: Vec<_> = idents.iter().map(|i| binding_ident(i)).collect();
            let def = quote! {
                ::rtemis_r8::ir::StructDef {
                    name: ::rtemis_r8::derive::name(#type_name),
                    description: #desc.to_string(),
                    version: #version,
                    fields: ::std::vec![#(#defs),*],
                    extends: ::std::option::Option::None,
                    rules: ::std::vec![#(#rules),*],
                    extensions: ::std::collections::BTreeMap::new(),
                }
            };
            let typed = quote! {
                fn to_literal(&self) -> ::std::result::Result<::rtemis_r8::ir::Literal, ::std::string::String> {
                    ::rtemis_r8::derive::StructMembers::members_to_literal(self, &[])
                        .map(|m| ::rtemis_r8::ir::Literal::Record(m.into_boxed_slice()))
                }
                fn from_literal(l: &::rtemis_r8::ir::Literal) -> ::std::result::Result<Self, ::std::string::String> {
                    match l {
                        ::rtemis_r8::ir::Literal::Record(m) => ::rtemis_r8::derive::StructMembers::from_members(m, &[]),
                        other => ::std::result::Result::Err(::rtemis_r8::derive::refusal::not_value_of(#qualified, other)),
                    }
                }
            };
            let n = fields.len();
            // The names of the fields that this struct, or one that extends
            // it, marks sensitive among those of its base, without an
            // allocation where one of the two marks none.
            let marks = match &parent {
                None => quote! {},
                Some(p) => {
                    let own = &p.sensitive;
                    quote! {
                        let __r8_own: &[&str] = &[#(#own),*];
                        let __r8_both: ::std::vec::Vec<&str>;
                        let __r8_marked: &[&str] = if __r8_s.is_empty() {
                            __r8_own
                        } else if __r8_own.is_empty() {
                            __r8_s
                        } else {
                            __r8_both = __r8_own.iter().chain(__r8_s).copied().collect();
                            &__r8_both
                        };
                    }
                }
            };
            let (start, base_from, binding) = match &parent {
                None => (
                    quote! { ::std::vec::Vec::with_capacity(#n) },
                    quote! {},
                    quote! { let Self { #(#idents: #vars),* } = self; },
                ),
                Some(p) => {
                    let (base, ty) = (p.ident, p.ty);
                    (
                        quote! { <#ty as ::rtemis_r8::derive::StructMembers>::members_to_literal(__r8_base, __r8_marked)? },
                        quote! { #base: <#ty as ::rtemis_r8::derive::StructMembers>::from_members(__r8_m, __r8_marked)?, },
                        quote! { let Self { #base: __r8_base, #(#idents: #vars),* } = self; },
                    )
                }
            };
            let members = quote! {
                impl ::rtemis_r8::derive::StructMembers for #ident {
                    #[allow(unused_mut, unused_variables)]
                    fn members_to_literal(
                        &self,
                        __r8_s: &[&str],
                    ) -> ::std::result::Result<
                        ::std::vec::Vec<(::std::boxed::Box<str>, ::rtemis_r8::ir::Literal)>,
                        ::std::string::String,
                    > {
                        #binding
                        #marks
                        let mut __r8_m = #start;
                        #(#lit_enc)*
                        ::std::result::Result::Ok(__r8_m)
                    }
                    #[allow(unused_mut, unused_variables)]
                    fn from_members(
                        __r8_m: &[(::std::boxed::Box<str>, ::rtemis_r8::ir::Literal)],
                        __r8_s: &[&str],
                    ) -> ::std::result::Result<Self, ::std::string::String> {
                        #marks
                        let mut __r8_c = 0usize;
                        ::std::result::Result::Ok(Self { #base_from #(#lit_dec),* })
                    }
                }
            };
            match &parent {
                None => (
                    quote! { ::rtemis_r8::ir::TypeDef::Struct(#def) },
                    quote! {
                        let Self { #(#idents: #vars),* } = self;
                        let mut __r8_m = ::rtemis_r8::derive::serde_json::Map::new();
                        #(#enc)*
                        Ok(::rtemis_r8::derive::serde_json::Value::Object(__r8_m))
                    },
                    quote! { Ok(Self { #(#dec),* }) },
                    quote! { #(#reg)* },
                    typed,
                    members,
                ),
                Some(p) => {
                    let (base, ty, changes) = (p.ident, p.ty, &p.changes);
                    (
                        quote! {
                            ::rtemis_r8::derive::extend::<#ty>(#def, &[#(#changes),*])
                        },
                        quote! {
                            let Self { #base: __r8_base, #(#idents: #vars),* } = self;
                            let mut __r8_m = ::rtemis_r8::derive::inherited_members(__r8_base)?;
                            #(#enc)*
                            Ok(::rtemis_r8::derive::serde_json::Value::Object(__r8_m))
                        },
                        quote! {
                            Ok(Self {
                                #base: <#ty as ::rtemis_r8::derive::Encode>::decode(v)?,
                                #(#dec),*
                            })
                        },
                        quote! {
                            <#ty as ::rtemis_r8::derive::Encode>::register(set);
                            #(#reg)*
                        },
                        typed,
                        members,
                    )
                }
            }
        }
        Data::Enum(e) => {
            let tag = attrs.tag.clone().unwrap_or_else(|| "type".to_string());
            let unit_only = e.variants.iter().all(|v| matches!(v.fields, Fields::Unit));
            let mut variant_defs = Vec::new();
            let mut enc_arms = Vec::new();
            let mut dec_arms = Vec::new();
            let mut to_arms = Vec::new();
            let mut from_arms = Vec::new();
            let mut reg = Vec::new();
            for v in &e.variants {
                let vid = &v.ident;
                let vname = vid.to_string();
                let vdesc = description(&v.attrs);
                let vattrs = type_attrs(&v.attrs)?;
                let vrules = &vattrs.rules;
                match &v.fields {
                    Fields::Unit => {
                        variant_defs.push(quote! {
                            ::rtemis_r8::ir::VariantDef {
                                name: ::rtemis_r8::derive::name(#vname),
                                description: #vdesc.to_string(),
                                kind: ::rtemis_r8::ir::VariantKind::Unit,
                            }
                        });
                        if unit_only {
                            enc_arms.push(quote! { Self::#vid => Ok(#vname.into()) });
                        } else {
                            enc_arms.push(quote! { Self::#vid => Ok(::rtemis_r8::derive::serde_json::json!({#tag: #vname})) });
                        }
                        dec_arms.push(quote! { Some(#vname) => Ok(Self::#vid) });
                        to_arms.push(quote! {
                            Self::#vid => ::rtemis_r8::ir::Literal::Variant {
                                name: ::std::boxed::Box::from(#vname),
                                value: ::rtemis_r8::ir::VariantValue::Unit,
                            }
                        });
                        from_arms.push(quote! {
                            ::rtemis_r8::ir::Literal::Variant {
                                name,
                                value: ::rtemis_r8::ir::VariantValue::Unit,
                            } if &**name == #vname => ::std::result::Result::Ok(Self::#vid)
                        });
                    }
                    Fields::Named(_) => {
                        let fields = fields_of(&v.fields)?;
                        extends::none(&fields)?;
                        let (defs, sensitive): (Vec<_>, Vec<_>) = fields
                            .iter()
                            .map(|f| field_def(f))
                            .collect::<Result<Vec<_>>>()?
                            .into_iter()
                            .unzip();
                        let (enc, dec, r) = field_json(&fields);
                        let (lit_enc, lit_dec) =
                            field_literals(&fields, &sensitive, &quote! { (&[] as &[&str]) });
                        let idents: Vec<_> =
                            fields.iter().map(|f| f.ident.as_ref().unwrap()).collect();
                        let vars: Vec<_> = idents.iter().map(|i| binding_ident(i)).collect();
                        variant_defs.push(quote! {
                            ::rtemis_r8::ir::VariantDef {
                                name: ::rtemis_r8::derive::name(#vname),
                                description: #vdesc.to_string(),
                                kind: ::rtemis_r8::ir::VariantKind::Struct {
                                    fields: ::std::vec![#(#defs),*],
                                    rules: ::std::vec![#(#vrules),*],
                                },
                            }
                        });
                        enc_arms.push(quote! {
                            Self::#vid { #(#idents: #vars),* } => {
                                let mut __r8_m = ::rtemis_r8::derive::serde_json::Map::new();
                                #(#enc)*
                                __r8_m.insert(#tag.to_string(), #vname.into());
                                Ok(::rtemis_r8::derive::serde_json::Value::Object(__r8_m))
                            }
                        });
                        dec_arms.push(quote! { Some(#vname) => Ok(Self::#vid { #(#dec),* }) });
                        let n = fields.len();
                        to_arms.push(quote! {
                            Self::#vid { #(#idents: #vars),* } => {
                                let mut __r8_m = ::std::vec::Vec::with_capacity(#n);
                                #(#lit_enc)*
                                ::rtemis_r8::ir::Literal::Variant {
                                    name: ::std::boxed::Box::from(#vname),
                                    value: ::rtemis_r8::ir::VariantValue::Struct(__r8_m.into_boxed_slice()),
                                }
                            }
                        });
                        from_arms.push(quote! {
                            ::rtemis_r8::ir::Literal::Variant {
                                name,
                                value: ::rtemis_r8::ir::VariantValue::Struct(__r8_m),
                            } if &**name == #vname => {
                                let mut __r8_c = 0usize;
                                ::std::result::Result::Ok(Self::#vid { #(#lit_dec),* })
                            }
                        });
                        reg.extend(r);
                    }
                    Fields::Unnamed(u) if u.unnamed.len() == 1 => {
                        let inner = &u.unnamed[0].ty;
                        variant_defs.push(quote! {
                            ::rtemis_r8::ir::VariantDef {
                                name: ::rtemis_r8::derive::name(#vname),
                                description: #vdesc.to_string(),
                                kind: ::rtemis_r8::ir::VariantKind::Newtype {
                                    of: ::rtemis_r8::name::QualifiedName::parse(
                                        <#inner as ::rtemis_r8::derive::R8>::NAME,
                                    )
                                    .expect("the derive checks the name"),
                                },
                            }
                        });
                        let x = format_ident!("inner");
                        enc_arms.push(quote! {
                            Self::#vid(#x) => {
                                let mut out = ::rtemis_r8::derive::Encode::encode(#x)?;
                                match &mut out {
                                    ::rtemis_r8::derive::serde_json::Value::Object(m) => {
                                        m.insert(#tag.to_string(), #vname.into());
                                    }
                                    _ => return Err(format!("variant `{}` wraps a struct", #vname)),
                                }
                                Ok(out)
                            }
                        });
                        dec_arms.push(quote! { Some(#vname) => Ok(Self::#vid(::rtemis_r8::derive::Encode::decode(v)?)) });
                        to_arms.push(quote! {
                            Self::#vid(#x) => ::rtemis_r8::ir::Literal::Variant {
                                name: ::std::boxed::Box::from(#vname),
                                value: ::rtemis_r8::ir::VariantValue::Newtype(
                                    <#inner as ::rtemis_r8::derive::StructMembers>::members_to_literal(#x, &[])?
                                        .into_boxed_slice(),
                                ),
                            }
                        });
                        from_arms.push(quote! {
                            ::rtemis_r8::ir::Literal::Variant {
                                name,
                                value: ::rtemis_r8::ir::VariantValue::Newtype(m),
                            } if &**name == #vname => ::std::result::Result::Ok(Self::#vid(
                                <#inner as ::rtemis_r8::derive::StructMembers>::from_members(m, &[])?,
                            ))
                        });
                        reg.push(
                            quote! { <#inner as ::rtemis_r8::derive::Encode>::register(set); },
                        );
                    }
                    Fields::Unnamed(u) => {
                        return Err(Error::new_spanned(u, "a newtype variant wraps one struct"));
                    }
                }
            }
            let decode = if unit_only {
                quote! {
                    match v.as_str() {
                        #(#dec_arms,)*
                        other => Err(format!("{:?} is not a variant of {}", other, #qualified)),
                    }
                }
            } else {
                quote! {
                    match v.get(#tag).and_then(|t| t.as_str()) {
                        #(#dec_arms,)*
                        other => Err(format!("{:?} is not a variant of {}", other, #qualified)),
                    }
                }
            };
            (
                quote! {
                    ::rtemis_r8::ir::TypeDef::Enum(::rtemis_r8::ir::EnumDef {
                        name: ::rtemis_r8::derive::name(#type_name),
                        description: #desc.to_string(),
                        tag: ::rtemis_r8::derive::name(#tag),
                        version: #version,
                        variants: ::std::vec![#(#variant_defs),*],
                        extensions: ::std::collections::BTreeMap::new(),
                    })
                },
                quote! { match self { #(#enc_arms),* } },
                decode,
                quote! { #(#reg)* },
                quote! {
                    fn to_literal(&self) -> ::std::result::Result<::rtemis_r8::ir::Literal, ::std::string::String> {
                        ::std::result::Result::Ok(match self { #(#to_arms),* })
                    }
                    fn from_literal(l: &::rtemis_r8::ir::Literal) -> ::std::result::Result<Self, ::std::string::String> {
                        match l {
                            #(#from_arms,)*
                            other => ::std::result::Result::Err(::rtemis_r8::derive::refusal::not_value_of(#qualified, other)),
                        }
                    }
                },
                quote! {},
            )
        }
        Data::Union(u) => {
            return Err(Error::new_spanned(
                u.union_token,
                "R8 types are structs and enums",
            ));
        }
    };
    let rust_stored = if attrs.rust_stored {
        match &input.data {
            Data::Struct(st) => {
                let (parent, fields) = extends::split(&fields_of(&st.fields)?)?;
                rust_stored_impl(ident, &qualified, parent.as_ref(), &fields)?
            }
            Data::Enum(e) => {
                rust_stored_enum_impl(ident, &qualified, e, attrs.tag.as_deref().unwrap_or("type"))?
            }
            Data::Union(_) => {
                return Err(Error::new(
                    Span::call_site(),
                    "#[r8(storage = \"rust\")] applies to a struct or an enum",
                ));
            }
        }
    } else {
        quote! {}
    };
    let inheritance = match &input.data {
        Data::Struct(st) => {
            let (parent, own) = extends::split(&fields_of(&st.fields)?)?;
            let of_parent = parent.as_ref().map(|p| {
                let required = extends::parent_is_extensible(p);
                let subtype = extends::subtype_of_parent(ident, p, &own);
                quote! { #required #subtype }
            });
            let interface = if attrs.extensible {
                extends::interface(ident, &input.vis, parent.as_ref(), &own)?
            } else {
                quote! {}
            };
            quote! { #of_parent #interface }
        }
        _ if attrs.extensible => return Err(extends::closed_enum_error()),
        _ => quote! {},
    };
    Ok(quote! {
        #rust_stored
        #inheritance
        #members
        impl ::rtemis_r8::derive::Encode for #ident {
            fn field_type() -> ::rtemis_r8::ir::FieldType {
                ::rtemis_r8::derive::named_type(#qualified)
            }
            fn encode(&self) -> ::std::result::Result<::rtemis_r8::derive::serde_json::Value, ::std::string::String> {
                #encode
            }
            fn decode(v: &::rtemis_r8::derive::serde_json::Value) -> ::std::result::Result<Self, ::std::string::String> {
                #decode
            }
            #typed
            fn register(set: &mut ::rtemis_r8::rules::DocumentSet) {
                if ::rtemis_r8::derive::register_def(set, #qualified, <Self as ::rtemis_r8::derive::R8>::type_def) {
                    #register
                }
            }
        }
        impl ::rtemis_r8::derive::R8 for #ident {
            const NAME: &'static str = #qualified;
            fn type_def() -> ::rtemis_r8::ir::TypeDef {
                #def
            }
        }
    })
}

/// `impl rtemis_r8_api::RustStoredEnum` and `impl rtemis_r8_api::RustStored` for an
/// enum of `#[r8(storage = "rust")]`: unit variants, struct variants whose fields are
/// each a `Field`, and newtype variants whose struct implements `RustStoredStruct`.
/// The state's bytes are the variant's declaration index, a `u32`, then its
/// fields.
fn rust_stored_enum_impl(
    ident: &syn::Ident,
    qualified: &str,
    e: &syn::DataEnum,
    tag: &str,
) -> Result<Tokens> {
    let type_c = c_str(qualified);
    let unit_only = e.variants.iter().all(|v| matches!(v.fields, Fields::Unit));
    let tag_c = c_str(tag);
    let mut from_node = Vec::new();
    let api = quote! { ::rtemis_r8_api };
    let of_kind = of_kind(&quote! { #api::RustStoredEnum });
    let unknown_field = quote! {
        Err(#api::Error::new("unknown_field", format!("`{}` has no field `{}`", #qualified, name)))
    };
    let mut from = Vec::new();
    let mut variant = Vec::new();
    let mut get = Vec::new();
    let mut with = Vec::new();
    let mut bytes = Vec::new();
    let mut settle = Vec::new();
    let mut count = Vec::new();
    let mut names_of = Vec::new();
    let mut each = Vec::new();
    for v in &e.variants {
        let vid = &v.ident;
        let vname = vid.to_string();
        let vname_c = c_str(&vname);
        match &v.fields {
            Fields::Unit => {
                from.push(quote! {
                    #vname => {
                        if !fields.is_empty() {
                            return Err(#api::Error::new("arity", format!("`{}@{}` has no fields, and R8 passed {}", #qualified, #vname, fields.len())));
                        }
                        Ok(Self::#vid)
                    }
                });
                from_node.push(quote! { #vname => Ok(Self::#vid) });
                variant.push(quote! { Self::#vid => #vname_c });
                get.push(quote! { Self::#vid => #unknown_field });
                with.push(quote! { Self::#vid => #unknown_field });
                bytes.push(quote! { Self::#vid => 0 });
                settle.push(quote! { Self::#vid => Ok(()) });
                count.push(quote! { Self::#vid => 0 });
                each.push(quote! { Self::#vid => Ok(()) });
            }
            Fields::Named(_) => {
                let fields = fields_of(&v.fields)?;
                let n = fields.len();
                let idents: Vec<_> = fields.iter().map(|f| f.ident.as_ref().unwrap()).collect();
                let vars: Vec<_> = idents.iter().map(|i| binding_ident(i)).collect();
                let names: Vec<String> = idents.iter().map(|i| field_name(i)).collect();
                let tys: Vec<_> = fields.iter().map(|f| &f.ty).collect();
                let conv: Vec<Tokens> = idents
                    .iter()
                    .zip(&tys)
                    .zip(&names)
                    .enumerate()
                    .map(|(j, ((i, t), name))| {
                        quote! {
                            #i: unsafe { <#t as #api::Field>::from_r(fields[#j]) }
                                .map_err(|e| #api::Error::new(e.code, format!("field `{}`: {}", #name, e.message)))?
                        }
                    })
                    .collect();
                from.push(quote! {
                    #vname => {
                        if fields.len() != #n {
                            return Err(#api::Error::new("arity", format!("`{}@{}` has {} fields, and R8 passed {}", #qualified, #vname, #n, fields.len())));
                        }
                        Ok(Self::#vid { #(#conv),* })
                    }
                });
                let node_conv: Vec<Tokens> = idents
                    .iter()
                    .zip(&tys)
                    .zip(&names)
                    .map(|((i, t), name)| {
                        let name_c = c_str(name);
                        quote! {
                            #i: <#t as #api::Field>::from_node(r, r.member(root, #name_c))
                                .map_err(|e| #api::Error::new(e.code, format!("field `{}`: {}", #name, e.message)))?
                        }
                    })
                    .collect();
                from_node.push(quote! { #vname => Ok(Self::#vid { #(#node_conv),* }) });
                variant.push(quote! { Self::#vid { .. } => #vname_c });
                get.push(quote! {
                    Self::#vid { #(#idents: #vars),* } => match name {
                        #(#names => #api::Field::to_r(#vars, owner),)*
                        _ => #unknown_field,
                    }
                });
                let with_arms: Vec<Tokens> = idents
                    .iter()
                    .zip(&tys)
                    .zip(&names)
                    .map(|((i, t), name)| {
                        let others: Vec<Tokens> = idents
                            .iter()
                            .zip(&vars)
                            .filter(|(o, _)| *o != i)
                            .map(|(o, var)| quote! { #o: ::std::clone::Clone::clone(#var) })
                            .collect();
                        quote! {
                            #name => Ok(Self::#vid {
                                #i: unsafe { <#t as #api::Field>::from_r(value) }?,
                                #(#others),*
                            })
                        }
                    })
                    .collect();
                with.push(quote! {
                    Self::#vid { #(#idents: #vars),* } => match name {
                        #(#with_arms,)*
                        _ => #unknown_field,
                    }
                });
                bytes.push(quote! {
                    Self::#vid { #(#idents: #vars),* } => 0 #(+ #api::Field::owned_bytes(#vars))*
                });
                settle.push(quote! {
                    Self::#vid { #(#idents: #vars),* } => {
                        #(#api::Field::settle(#vars)?;)*
                        Ok(())
                    }
                });
                count.push(quote! { Self::#vid { .. } => #n });
                let names_c: Vec<Tokens> = names.iter().map(|n| c_str(n)).collect();
                names_of.push(quote! { #vname => { #(f(#names_c);)* } });
                each.push(quote! {
                    Self::#vid { #(#idents: #vars),* } => {
                        #(f(#names_c, #api::Field::to_r(#vars, owner)?)?;)*
                        Ok(())
                    }
                });
            }
            Fields::Unnamed(u) if u.unnamed.len() == 1 => {
                let inner = &u.unnamed[0].ty;
                from.push(quote! {
                    #vname => Ok(Self::#vid(unsafe { <#inner as #api::RustStoredStruct>::from_fields(fields) }?))
                });
                from_node.push(quote! {
                    #vname => Ok(Self::#vid(<#inner as #api::RustStoredStruct>::from_reader(r, root)?))
                });
                variant.push(quote! { Self::#vid(_) => #vname_c });
                get.push(quote! { Self::#vid(inner) => <#inner as #api::RustStoredStruct>::get_field(inner, owner, name) });
                with.push(quote! {
                    Self::#vid(inner) => Ok(Self::#vid(unsafe { <#inner as #api::RustStoredStruct>::with_field(inner, name, value) }?))
                });
                bytes.push(
                    quote! { Self::#vid(inner) => <#inner as #api::RustStoredStruct>::owned_bytes(inner) },
                );
                settle.push(
                    quote! { Self::#vid(inner) => <#inner as #api::RustStoredStruct>::settle(inner) },
                );
                count
                    .push(quote! { Self::#vid(_) => <#inner as #api::RustStoredStruct>::N_FIELDS });
                names_of.push(quote! { #vname => <#inner as #api::RustStoredStruct>::names(f) });
                each.push(quote! {
                    Self::#vid(inner) => <#inner as #api::RustStoredStruct>::fields(inner, owner, f)
                });
            }
            Fields::Unnamed(u) => {
                return Err(Error::new_spanned(
                    u,
                    "a variant holds named fields or one struct",
                ));
            }
        }
    }
    Ok(quote! {
        impl #api::RustStored for #ident {
            const TYPE_NAME: &'static ::core::ffi::CStr = #type_c;
            const TABLE: #api::Shared<#api::rtemis_r8::abi::Codec> = #api::enum_codec::<Self>();
            unsafe fn from_value(x: #api::sys::SEXP) -> #api::Result<Self> {
                let variant = unsafe { #api::call::r_variant(x) }?;
                let fields = unsafe {
                    #api::call::fields_by_name(x, |f| <Self as #api::RustStoredEnum>::names(&variant, f))
                }?;
                unsafe { <Self as #api::RustStoredEnum>::from_variant(&variant, &fields) }
            }
            #of_kind
            fn variant_name(&self) -> ::std::option::Option<&'static ::core::ffi::CStr> {
                ::std::option::Option::Some(<Self as #api::RustStoredEnum>::variant(self))
            }
            fn field_count(&self) -> usize {
                <Self as #api::RustStoredEnum>::n_fields(self)
            }
        }
        #[allow(unused_variables)]
        impl #api::RustStoredEnum for #ident {
            const TYPE_NAME: &'static ::core::ffi::CStr = #type_c;
            unsafe fn from_variant(variant: &str, fields: &[#api::sys::SEXP]) -> #api::Result<Self> {
                match variant {
                    #(#from,)*
                    _ => Err(#api::Error::new("unknown_variant", format!("`{}` has no variant `{}`", #qualified, variant))),
                }
            }
            fn names(variant: &str, f: &mut dyn FnMut(&'static ::core::ffi::CStr)) {
                match variant {
                    #(#names_of,)*
                    _ => {}
                }
            }
            fn from_reader<'a>(r: &#api::Reader<'a>, root: #api::Node<'a>) -> #api::Result<Self> {
                let variant = if #unit_only { r.string(root)? } else { r.string(r.member(root, #tag_c))? };
                match variant {
                    #(#from_node,)*
                    _ => Err(#api::Error::new("unknown_variant", format!("`{}` has no variant `{}`", #qualified, variant))),
                }
            }
            fn variant(&self) -> &'static ::core::ffi::CStr {
                match self { #(#variant,)* }
            }
            fn get_field(&self, owner: #api::sys::SEXP, name: &str) -> #api::Result<#api::sys::SEXP> {
                match self { #(#get,)* }
            }
            unsafe fn with_field(&self, name: &str, value: #api::sys::SEXP) -> #api::Result<Self> {
                match self { #(#with,)* }
            }
            fn owned_bytes(&self) -> usize {
                match self { #(#bytes,)* }
            }
            fn settle(&self) -> #api::Result<()> {
                match self { #(#settle,)* }
            }
            fn n_fields(&self) -> usize {
                match self { #(#count,)* }
            }
            fn fields(
                &self,
                owner: #api::sys::SEXP,
                f: &mut dyn FnMut(&'static ::core::ffi::CStr, #api::sys::SEXP) -> #api::Result<()>,
            ) -> #api::Result<()> {
                match self { #(#each,)* }
            }
        }
    })
}

/// The methods of `RustStored` that the trait of the type's kind, `kind`, has.
fn of_kind(kind: &Tokens) -> Tokens {
    let api = quote! { ::rtemis_r8_api };
    quote! {
        fn from_node<'a>(r: &#api::Reader<'a>, n: #api::Node<'a>) -> #api::Result<Self> {
            <Self as #kind>::from_reader(r, n)
        }
        fn heap_bytes(&self) -> usize {
            <Self as #kind>::owned_bytes(self)
        }
        fn settle_fields(&self) -> #api::Result<()> {
            <Self as #kind>::settle(self)
        }
        fn each_field(
            &self,
            owner: #api::sys::SEXP,
            f: &mut dyn FnMut(&'static ::core::ffi::CStr, #api::sys::SEXP) -> #api::Result<()>,
        ) -> #api::Result<()> {
            <Self as #kind>::fields(self, owner, f)
        }
    }
}

/// A C string literal, `c"..."`, of an R8 name, which holds ASCII letters,
/// digits, underscores, and `::`.
fn c_str(s: &str) -> Tokens {
    format!("c{s:?}").parse().expect("a C string literal")
}

/// `impl rtemis_r8_api::RustStoredStruct` for a struct of
/// `#[r8(storage = "rust")]`. A struct with an embedded parent delegates the
/// inherited fields, which precede its own in the fields R8 passes and in
/// the state's bytes, to the parent's implementation.
fn rust_stored_impl(
    ident: &syn::Ident,
    qualified: &str,
    parent: Option<&extends::Parent>,
    fields: &[&syn::Field],
) -> Result<Tokens> {
    let type_c = c_str(qualified);
    let n = fields.len();
    let idents: Vec<_> = fields.iter().map(|f| f.ident.as_ref().unwrap()).collect();
    let names: Vec<String> = idents.iter().map(|i| field_name(i)).collect();
    let names_c: Vec<Tokens> = names.iter().map(|n| c_str(n)).collect();
    let tys: Vec<_> = fields.iter().map(|f| &f.ty).collect();
    let api = quote! { ::rtemis_r8_api };
    let of_kind = of_kind(&quote! { #api::RustStoredStruct });
    let base_ident = parent.map(|p| p.ident);
    let base: Vec<_> = parent.map(|p| p.ident).into_iter().collect();
    let base_ty: Vec<_> = parent.map(|p| p.ty).into_iter().collect();
    let from: Vec<Tokens> = idents
        .iter()
        .zip(&tys)
        .zip(&names)
        .enumerate()
        .map(|(k, ((i, t), name))| {
            quote! {
                #i: unsafe { <#t as #api::Field>::from_r(__r8_own[#k]) }
                    .map_err(|e| #api::Error::new(e.code, format!("field `{}`: {}", #name, e.message)))?
            }
        })
        .collect();
    let from_node: Vec<Tokens> = idents
        .iter()
        .zip(&tys)
        .zip(&names)
        .map(|((i, t), name)| {
            let name_c = c_str(name);
            quote! {
                #i: <#t as #api::Field>::from_node(r, r.member(root, #name_c))
                    .map_err(|e| #api::Error::new(e.code, format!("field `{}`: {}", #name, e.message)))?
            }
        })
        .collect();
    let with_arms: Vec<Tokens> = idents
        .iter()
        .zip(&tys)
        .zip(&names)
        .map(|((i, t), name)| {
            let others: Vec<Tokens> = base_ident
                .iter()
                .copied()
                .chain(idents.iter().copied().filter(|o| o != i))
                .map(|o| quote! { #o: ::std::clone::Clone::clone(&self.#o) })
                .collect();
            quote! {
                #name => Ok(Self {
                    #i: unsafe { <#t as #api::Field>::from_r(value) }?,
                    #(#others),*
                })
            }
        })
        .collect();
    let unknown = quote! {
        Err(#api::Error::new("unknown_field", format!("`{}` has no field `{}`", #qualified, name)))
    };
    let (get_rest, with_rest) = match parent {
        None => (unknown.clone(), unknown),
        Some(p) => {
            let (b, t) = (p.ident, p.ty);
            (
                quote! { <#t as #api::RustStoredStruct>::get_field(&self.#b, owner, name) },
                quote! {
                    Ok(Self {
                        #b: unsafe { <#t as #api::RustStoredStruct>::with_field(&self.#b, name, value) }?,
                        #(#idents: ::std::clone::Clone::clone(&self.#idents)),*
                    })
                },
            )
        }
    };
    let inherited = match parent {
        None => quote! { 0 },
        Some(p) => {
            let t = p.ty;
            quote! { <#t as #api::RustStoredStruct>::N_FIELDS }
        }
    };
    Ok(quote! {
        impl #api::RustStored for #ident {
            const TYPE_NAME: &'static ::core::ffi::CStr = #type_c;
            const TABLE: #api::Shared<#api::rtemis_r8::abi::Codec> = #api::codec::<Self>();
            unsafe fn from_value(x: #api::sys::SEXP) -> #api::Result<Self> {
                let fields = unsafe {
                    #api::call::fields_by_name(x, <Self as #api::RustStoredStruct>::names)
                }?;
                unsafe { <Self as #api::RustStoredStruct>::from_fields(&fields) }
            }
            #of_kind
            fn variant_name(&self) -> ::std::option::Option<&'static ::core::ffi::CStr> {
                ::std::option::Option::None
            }
            fn field_count(&self) -> usize {
                <Self as #api::RustStoredStruct>::N_FIELDS
            }
        }
        impl #api::RustStoredStruct for #ident {
            const TYPE_NAME: &'static ::core::ffi::CStr = #type_c;
            const N_FIELDS: usize = #inherited + #n;
            unsafe fn from_fields(fields: &[#api::sys::SEXP]) -> #api::Result<Self> {
                let expected = <Self as #api::RustStoredStruct>::N_FIELDS;
                if fields.len() != expected {
                    return Err(#api::Error::new(
                        "arity",
                        format!("`{}` has {} fields, and R8 passed {}", #qualified, expected, fields.len()),
                    ));
                }
                let (__r8_inherited, __r8_own) = fields.split_at(expected - #n);
                Ok(Self {
                    #(#base: unsafe { <#base_ty as #api::RustStoredStruct>::from_fields(__r8_inherited) }?,)*
                    #(#from),*
                })
            }
            fn names(f: &mut dyn FnMut(&'static ::core::ffi::CStr)) {
                #(<#base_ty as #api::RustStoredStruct>::names(f);)*
                #(f(#names_c);)*
            }
            fn from_reader<'a>(r: &#api::Reader<'a>, root: #api::Node<'a>) -> #api::Result<Self> {
                Ok(Self {
                    #(#base: <#base_ty as #api::RustStoredStruct>::from_reader(r, root)?,)*
                    #(#from_node),*
                })
            }
            fn get_field(&self, owner: #api::sys::SEXP, name: &str) -> #api::Result<#api::sys::SEXP> {
                match name {
                    #(#names => #api::Field::to_r(&self.#idents, owner),)*
                    _ => #get_rest,
                }
            }
            unsafe fn with_field(&self, name: &str, value: #api::sys::SEXP) -> #api::Result<Self> {
                match name {
                    #(#with_arms,)*
                    _ => #with_rest,
                }
            }
            fn owned_bytes(&self) -> usize {
                0
                #(+ <#base_ty as #api::RustStoredStruct>::owned_bytes(&self.#base))*
                #(+ #api::Field::owned_bytes(&self.#idents))*
            }
            fn settle(&self) -> #api::Result<()> {
                #(<#base_ty as #api::RustStoredStruct>::settle(&self.#base)?;)*
                #(#api::Field::settle(&self.#idents)?;)*
                Ok(())
            }
            fn fields(
                &self,
                owner: #api::sys::SEXP,
                f: &mut dyn FnMut(&'static ::core::ffi::CStr, #api::sys::SEXP) -> #api::Result<()>,
            ) -> #api::Result<()> {
                #(<#base_ty as #api::RustStoredStruct>::fields(&self.#base, owner, f)?;)*
                #(f(#names_c, #api::Field::to_r(&self.#idents, owner)?)?;)*
                Ok(())
            }
            #(
                fn upcast(&self, type_name: &::core::ffi::CStr) -> *const ::core::ffi::c_void {
                    if type_name == <#base_ty as #api::RustStoredStruct>::TYPE_NAME {
                        ::core::ptr::from_ref(&self.#base).cast()
                    } else {
                        <#base_ty as #api::RustStoredStruct>::upcast(&self.#base, type_name)
                    }
                }
            )*
        }
    })
}

/// `#[r8::methods(trait = "ns::Trait")]` on a Rust trait, the Rust side of an
/// R8 trait: keeps the trait, and adds the hidden function that gives
/// `r8::exports!` the functions R8 calls for an impl. An impl is an ordinary
/// Rust impl, a blanket impl included, and `r8::exports!` lists the types it
/// is registered for. A method takes `&self` and arguments that implement
/// `rtemis_r8_api::FromR` or are `&T` of a Rust-stored type `T`
/// (`rtemis_r8_api::Receiver`), and returns a type that implements
/// `rtemis_r8_api::IntoR`, a Rust-stored type among them; the trait is
/// declared in R, whose method has the same parameters.
///
/// A type parameter of the trait is a dispatched position after the first,
/// which `dispatch(x, y)` beside `trait` names, the first argument first:
///
/// ```text
/// #[r8::methods(trait = "ns::overlaps", dispatch(x, y))]
/// pub trait Overlaps<Y> {
///     fn overlaps(&self, y: &Y) -> bool;
/// }
/// ```
///
/// Its argument is `&Y`, and a row names the type, `IRanges:
/// Overlaps<GRanges>`, or any value, `IRanges: Overlaps<r8::Any>`. A
/// replacement method `f<-` is `with_f(&self, value)`.
///
/// Registration checks the method's signature against the R declaration: the
/// names of the parameters, their types, and the type of the result.
///
/// `traits` of `r8::exports!` lists the traits that Rust declares. The
/// attributes of a parameter are those of a derived field's constraints and
/// `default`, its doc comment is its description, `#[r8(name = "label<-")]`
/// gives a method another name in R, whose identifier is the method's, and
/// `tag = "type"` beside `trait` gives the trait a tag member. An accessor of
/// a field that each implementing struct has is marked `#[r8(field)]`:
///
/// ```text
/// #[r8::methods(trait = "ns::shifted")]
/// pub trait Shifted {
///     fn shifted(
///         &self,
///         /// The distance.
///         #[r8(min = 0, default = "1")]
///         by: f64,
///     ) -> Self;
/// }
/// ```
///
/// `dyn` beside `trait` makes `dyn Trait` the name of the R8 trait in the type
/// of an open field, `rtemis_r8_api::ImplementorValue<dyn Trait>`; the Rust
/// trait is dyn compatible, and dispatches on one argument.
#[proc_macro_attribute]
pub fn methods(attr: TokenStream, item: TokenStream) -> TokenStream {
    let item = parse_macro_input!(item as syn::Item);
    methods::args(attr.into())
        .and_then(|args| methods::expand(&args, item))
        .unwrap_or_else(Error::into_compile_error)
        .into()
}

/// `#[r8::function]` on a free function: the body of the typed function that
/// R declares with `new_function(name, function(...) rust())` in the package's
/// namespace, bound to it by its name, the function's identifier or
/// `name = "..."`. `r8::exports!` lists it in `functions`.
///
/// Each parameter has the name of the declaration's parameter in its place, the
/// identifier or `#[r8(name = "...")]`, and a Rust type of the declared type, as
/// for a method of `#[r8::methods]`; a slice, `&[f64]`, `&[i32]`, `&[u8]`, or
/// `&[bool]`, and `&str` are borrowed from the R value for the call. R8 checks
/// the arguments and the rules of the declaration before the body runs, and the
/// result after it. When the package loads, R8 compares the signature with the
/// declaration.
///
/// ```text
/// #[r8::function]
/// fn level(x: &[f64], lo: f64, hi: f64) -> Vec<f64> {
///     let mut s = 0.0;
///     x.iter().map(|v| { s = (s + v).clamp(lo, hi); s }).collect()
/// }
/// ```
#[proc_macro_attribute]
pub fn function(attr: TokenStream, item: TokenStream) -> TokenStream {
    let item = parse_macro_input!(item as syn::ItemFn);
    function::args(attr.into())
        .and_then(|args| function::expand(&args, item))
        .unwrap_or_else(Error::into_compile_error)
        .into()
}

fn is_valid_qualified_name(s: &str) -> bool {
    matches!(s.split_once("::"), Some((a, b)) if valid_name(a) && valid_name(b))
}

/// `r8::exports! { package = "pkg", namespace = "ns", types = [T, ...],
/// traits = [Trait, ...], impls = [T: Trait, T: Trait<Y>, ...], functions =
/// [f, ...] }`, where `traits` lists the traits declared in Rust and
/// `functions` the functions of `#[r8::function]`, by path: the package's
/// exports table, built on first
/// use, and `r8_init_<package>(dll)`, with an underscore for a period of the
/// package's name, which the package's initialization routine calls to
/// register it with `R_RegisterCCallable(pkg, "r8_exports", ...)`. It is
/// invoked once per package. A crate that invokes it is a dependency of
/// another one, whose rows may name its traits.
#[proc_macro]
pub fn exports(input: TokenStream) -> TokenStream {
    let args = parse_macro_input!(input as exports::Args);
    exports::expand(&args)
        .unwrap_or_else(Error::into_compile_error)
        .into()
}
