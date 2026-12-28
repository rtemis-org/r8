//! The procedural macros of the R8 type system: `#[derive(R8)]`, which
//! `rtemis-r8` re-exports with its `macros` feature, and `#[r8::function]`,
//! `#[r8::methods]`, and `r8::exports!`, which `rtemis-r8-api` re-exports.
//!
//! `#[derive(R8)]` declares a Rust struct or enum as an R8 type. The
//! generated code names the runtime crate `::rtemis_r8`, so a crate that
//! uses the macro depends on `rtemis-r8` under that name.
//!
//! The derive implements `rtemis_r8::derive::FieldValue` and `rtemis_r8::derive::R8`:
//! the type's declaration, in the same IR a declaration in R produces, and
//! the conversion of its values to and from the typed literals that
//! `rtemis-r8` validates and writes as documents. A field's
//! R8 type comes from its Rust type's `FieldValue` implementation; attributes add
//! what the Rust type does not state.
//!
//! On the type: `#[r8(namespace = "rtemis", version = 1)]` (both required),
//! `tag = "type"` on an enum, `extensible` on a struct that others extend,
//! and `rule(id = "...", invariant = "<r8 text>",
//! when = "<r8 text>", description = "...")`, repeated per rule. On a field:
//! `min`, `max`, `exclusive_min` and `exclusive_max` (of a floating-point
//! field; an integer field's bounds are inclusive), `pattern`, `infinite`,
//! `nan`, `whole_doubles`, `integers`, `min_length`, `max_length`, `unique`,
//! `default = <expr>`, `unit`, `sensitive`, and `context`, for a field of
//! type `Option<T>` that `r8resolve(x, context = )` fills. Doc comments are
//! descriptions. A rule is r8's rule text (`lo <= hi`, `!is_missing(seed)`),
//! which `rtemis-r8-parser` checks when the crate compiles: a text that the
//! parser refuses is a compile error at the attribute that gives the parser's
//! code and byte range, the line of the text with a caret under the place,
//! and, for an unexpected token, what the grammar takes. The core reads the
//! text into the IR when the declaration builds, and the derive checks at
//! compile time that the macros and the core use one version of the parser.
//!
//! A struct extends another by embedding it: its first field, marked
//! `#[r8(extends)]`, holds the parent, a struct of `#[r8(extensible)]`, and
//! the R8 type has the parent's fields and rules, then its own.
//! `inherited(name(default = <expr>, sensitive, description = "..."))`
//! beside the mark changes an inherited field; `default = None` of an
//! `Option` field is its null, as on a field of the struct. The derive implements `rtemis_r8::derive::Subtype` for
//! the struct, and for an extensible struct `P` the trait `PLike`: an
//! accessor per field, `to_p()`, and `with_p(value)`, implemented for `P`
//! and every struct that extends it. The types of a child's own fields are
//! `Clone`.
//!
//! The derive builds the declaration as `rtemis_r8::ir` values. A default is
//! a Rust expression of the field's type, `default = 0.1`, `default =
//! String::from("cm")`, `default = vec![1.0]`, or `default =
//! Kernel::Linear`, which rustc checks: a value of another type is a
//! compile error at the expression, and an inherited field's default has the
//! type of the parent's accessor of the field
//! (`rtemis_r8::derive::Extensible::Interface`), so that a name the parent
//! lacks is a compile error too. The expression runs each time the
//! declaration builds, and its literal (`FieldValue::to_literal()`) is the
//! default. A field of an `Option` of a type other than a scalar takes no
//! default but `None`, which the check of the declaration refuses.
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

/// Derives `FieldValue` and `R8` for a struct with named fields or an enum.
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

/// The refusal of `name` as `what` ("a field name"), by the rule of
/// `rtemis_r8_parser::check_name` that it breaks, the check that
/// `rtemis_r8::name::Name` reads when the declaration builds; `None` for a
/// name that R8 takes.
fn name_refusal(what: &str, name: &str) -> Option<String> {
    use rtemis_r8_parser::NameErrorKind;
    match rtemis_r8_parser::check_name(name) {
        Ok(()) => None,
        Err(NameErrorKind::Pattern) => Some(format!(
            "{what} matches [A-Za-z][A-Za-z0-9_]*, which `{name}` does not"
        )),
        Err(NameErrorKind::Reserved) => Some(format!(
            "{what} is not a word that R reserves or that Rust cannot escape, such as `{name}`"
        )),
    }
}

/// Refuses the key `key` of `meta` where the attributes have given it
/// before; `seen` holds the keys given.
fn once(meta: &syn::meta::ParseNestedMeta, seen: &mut Vec<String>, key: &str) -> Result<()> {
    if seen.iter().any(|k| k == key) {
        return Err(meta.error(format!("`{key}` is given twice")));
    }
    seen.push(key.to_string());
    Ok(())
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

/// Checks the rule text `s`, an `invariant` or a `when`, with r8's parser
/// when the crate compiles; a refusal is a compile error at the attribute
/// ([`refusal_text`]). The core parses the text again when it builds the
/// declaration (`rtemis_r8::derive::rule_logic`).
fn check_rule_text(s: &syn::LitStr) -> Result<()> {
    let text = s.value();
    let expr = rtemis_r8_parser::parse(&text)
        .map_err(|e| Error::new_spanned(s, refusal_text(&text, &e)))?;
    match expr.session_value() {
        None => Ok(()),
        Some(at) => Err(Error::new_spanned(
            s,
            format!(
                "a rule of a type must hold its constants, not a session's value; write the value in place of the name\n{}",
                marked(&text, at.span())
            ),
        )),
    }
}

/// The line of `text` that holds the place `span`, with a caret under each of
/// its characters.
fn marked(text: &str, span: rtemis_r8_parser::SourceSpan) -> String {
    let start = (span.start as usize).min(text.len());
    let end = (span.end as usize).clamp(start, text.len());
    let line_start = text[..start].rfind('\n').map_or(0, |i| i + 1);
    let line_end = text[start..].find('\n').map_or(text.len(), |i| start + i);
    let pad = text[line_start..start].chars().count();
    let width = text[start..end.min(line_end)].chars().count().max(1);
    format!(
        "  {}\n  {}{}",
        &text[line_start..line_end],
        " ".repeat(pad),
        "^".repeat(width)
    )
}

/// The text of the compile error of the refusal `e` of the rule text `text`:
/// the parser's code and byte range, the line of the text that holds the
/// place with a caret under each of its characters, and, for an unexpected
/// token, what the grammar takes and the token found. The byte range counts
/// in the text's value, after its escapes.
fn refusal_text(text: &str, e: &rtemis_r8_parser::ParseError) -> String {
    let mut out = format!(
        "the rule text does not parse: {e}\n{}",
        marked(text, e.span())
    );
    if let rtemis_r8_parser::ParseErrorKind::Unexpected { expected, found } = e.kind() {
        out.push_str(&format!("\n  expected: {expected:?}, found: {found:?}"));
    }
    out
}

#[derive(Default)]
struct TypeAttrs {
    namespace: Option<String>,
    version: Option<u32>,
    tag: Option<String>,
    rules: Vec<RuleAttr>,
    rust_stored: bool,
    extensible: bool,
}

/// One `rule(invariant = ..., when = ..., description = ..., id = ...)`:
/// `invariant` and `when` are r8's rule text, checked when the crate compiles
/// ([`check_rule_text`]), and `invariant` alone is required.
struct RuleAttr {
    id: Option<syn::LitStr>,
    invariant: syn::LitStr,
    when: Option<syn::LitStr>,
    description: Option<syn::LitStr>,
}

/// Reads one `rule(...)` of the attributes.
fn parse_rule(meta: &syn::meta::ParseNestedMeta) -> Result<RuleAttr> {
    let (mut id, mut invariant, mut when, mut description) = (None, None, None, None);
    let mut seen = Vec::new();
    meta.parse_nested_meta(|m| {
        let key = m
            .path
            .get_ident()
            .map(|i| i.to_string())
            .unwrap_or_default();
        once(&m, &mut seen, &key)?;
        let s: syn::LitStr = m.value()?.parse()?;
        match key.as_str() {
            "id" => id = Some(s),
            "invariant" => invariant = Some(s),
            "when" => when = Some(s),
            "description" => description = Some(s),
            _ => return Err(m.error("a rule takes invariant, when, description, and id")),
        }
        Ok(())
    })?;
    let invariant = invariant.ok_or_else(|| meta.error("a rule needs `invariant`"))?;
    check_rule_text(&invariant)?;
    if let Some(w) = &when {
        check_rule_text(w)?;
    }
    if let Some(id) = &id
        && let Some(m) = name_refusal("a rule ID", &id.value())
    {
        return Err(Error::new_spanned(id, m));
    }
    if let Some(m) = &description
        && m.value().trim().is_empty()
    {
        return Err(Error::new_spanned(m, "a rule's description is not blank"));
    }
    Ok(RuleAttr {
        id,
        invariant,
        when,
        description,
    })
}

/// The construction of the `rtemis_r8::ir::RuleDef` of the rule `r` of the
/// type or variant `owner`. Each text is parsed into the IR by
/// `rtemis_r8::derive::rule_logic` once a process, into a static of its own,
/// and each build of the declaration clones the tree: a declaration builds
/// on every call of `R8::to_document()` and `R8::from_document()`.
fn rule_def(owner: &str, r: &RuleAttr) -> Tokens {
    let id_text = match &r.id {
        Some(id) => quote! { ::std::option::Option::Some(#id) },
        None => quote! { ::std::option::Option::None },
    };
    let logic = |text: &syn::LitStr| {
        quote! {{
            static __R8_RULE: ::std::sync::OnceLock<::rtemis_r8::ir::Logic> =
                ::std::sync::OnceLock::new();
            ::std::clone::Clone::clone(__R8_RULE.get_or_init(|| {
                ::rtemis_r8::derive::rule_logic(#owner, #id_text, #text)
            }))
        }}
    };
    let invariant = logic(&r.invariant);
    let when = match &r.when {
        Some(w) => {
            let w = logic(w);
            quote! { ::std::option::Option::Some(#w) }
        }
        None => quote! { ::std::option::Option::None },
    };
    let id = match &r.id {
        Some(id) => quote! { ::std::option::Option::Some(::rtemis_r8::derive::name(#id)) },
        None => quote! { ::std::option::Option::None },
    };
    let description = match &r.description {
        Some(m) => quote! { ::std::option::Option::Some(#m.to_string()) },
        None => quote! { ::std::option::Option::None },
    };
    quote! {
        ::rtemis_r8::ir::RuleDef {
            invariant: #invariant,
            when: #when,
            description: #description,
            id: #id,
            inherited_from: ::std::option::Option::None,
        }
    }
}

/// The rules of an enum's variant, `#[r8(rule(...))]`, its one attribute.
fn variant_rules(attrs: &[Attribute]) -> Result<Vec<RuleAttr>> {
    let mut rules = Vec::new();
    for a in attrs.iter().filter(|a| a.path().is_ident("r8")) {
        a.parse_nested_meta(|meta| {
            if !meta.path.is_ident("rule") {
                return Err(meta.error("a variant takes `rule` alone"));
            }
            rules.push(parse_rule(&meta)?);
            Ok(())
        })?;
    }
    Ok(rules)
}

/// The attributes of a struct or an enum: each key once, except `rule`.
fn type_attrs(attrs: &[Attribute]) -> Result<TypeAttrs> {
    let mut out = TypeAttrs::default();
    let mut seen = Vec::new();
    for a in attrs.iter().filter(|a| a.path().is_ident("r8")) {
        a.parse_nested_meta(|meta| {
            let key = meta.path.get_ident().map(|i| i.to_string());
            if let Some(k) = key.as_deref().filter(|k| *k != "rule") {
                once(&meta, &mut seen, k)?;
            }
            match key.as_deref() {
                Some("namespace") => {
                    let s: syn::LitStr = meta.value()?.parse()?;
                    if let Some(m) = name_refusal("a namespace", &s.value()) {
                        return Err(Error::new_spanned(&s, m));
                    }
                    out.namespace = Some(s.value());
                }
                Some("version") => {
                    let i: syn::LitInt = meta.value()?.parse()?;
                    out.version = Some(i.base10_parse()?);
                }
                Some("tag") => {
                    let s: syn::LitStr = meta.value()?.parse()?;
                    if let Some(m) = name_refusal("a tag member", &s.value()) {
                        return Err(Error::new_spanned(&s, m));
                    }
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

/// A numeric attribute value, a literal number or `f64::INFINITY`, with an
/// optional `-`, or `f64::NEG_INFINITY`.
fn number_attr(e: &Expr) -> Result<f64> {
    let (negative, number) = match e {
        Expr::Unary(u) if matches!(u.op, UnOp::Neg(_)) => (true, &*u.expr),
        e => (false, e),
    };
    let x = match number {
        Expr::Lit(l) => match &l.lit {
            Lit::Int(i) => i.base10_digits().parse::<f64>().ok(),
            Lit::Float(f) => f.base10_digits().parse::<f64>().ok(),
            _ => None,
        },
        Expr::Path(p) => p.path.segments.last().and_then(|s| {
            if s.ident == "INFINITY" {
                Some(f64::INFINITY)
            } else if s.ident == "NEG_INFINITY" {
                Some(f64::NEG_INFINITY)
            } else {
                None
            }
        }),
        _ => None,
    };
    x.map(|x| if negative { -x } else { x })
        .ok_or_else(|| Error::new_spanned(e, "expected a number"))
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
        | "pattern" | "unique" | "whole_doubles" | "integers" => {
            format_ident!("{}", key)
        }
        _ => return Ok(false),
    };
    let value = match key {
        "min" | "max" | "exclusive_min" | "exclusive_max" => {
            let e: Expr = meta.value()?.parse()?;
            // A token of a number is finite.
            let x = match number_attr(&e)? {
                f64::INFINITY => quote! { ::std::primitive::f64::INFINITY },
                f64::NEG_INFINITY => quote! { ::std::primitive::f64::NEG_INFINITY },
                x => quote! { #x },
            };
            quote! { ::std::option::Option::Some(#x) }
        }
        "min_length" | "max_length" => {
            let n: syn::LitInt = meta.value()?.parse()?;
            let x: u32 = n.base10_parse()?;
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
    if let Some(m) = name_refusal("a field name", &name) {
        return Err(Error::new_spanned(ident, m));
    }
    let ty = &field.ty;
    let mut constraints: Vec<Tokens> = Vec::new();
    let mut sensitive = false;
    let mut unit = quote! { ::std::option::Option::None };
    let mut default: Option<Expr> = None;
    let mut resolve = quote! { ::std::option::Option::<::rtemis_r8::ir::Resolve>::None };
    let mut seen = Vec::new();
    for a in field.attrs.iter().filter(|a| a.path().is_ident("r8")) {
        a.parse_nested_meta(|meta| {
            let key = meta
                .path
                .get_ident()
                .map(|i| i.to_string())
                .unwrap_or_default();
            once(&meta, &mut seen, &key)?;
            if constraint(&meta, &key, &mut constraints)? {
                return Ok(());
            }
            match key.as_str() {
                "sensitive" => sensitive = true,
                "unit" => {
                    let s: syn::LitStr = meta.value()?.parse()?;
                    unit = quote! { ::std::option::Option::Some(#s.into()) };
                }
                "default" => default = Some(meta.value()?.parse::<Expr>()?),
                "context" => {
                    resolve =
                        quote! { ::std::option::Option::Some(::rtemis_r8::ir::Resolve::Context) };
                }
                _ => return Err(meta.error("unknown R8 field attribute")),
            }
            Ok(())
        })?;
    }
    // The default, an expression of the field's Rust type: rustc refuses
    // another type at the expression's span.
    let default = match default {
        Some(e) => quote! {
            ::rtemis_r8::derive::default_literal(#name, #sensitive, &__r8_ty, {
                let __r8_default: #ty = #e;
                __r8_default
            })
        },
        None => quote! { ::std::option::Option::None },
    };
    let desc = description(&field.attrs);
    let def = quote! {{
        let __r8_ty = ::rtemis_r8::derive::constrain(
            <#ty as ::rtemis_r8::derive::FieldValue>::field_type(),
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

/// The registration of the named types that each of `fields` reaches.
fn field_register(fields: &[&syn::Field]) -> Vec<Tokens> {
    fields
        .iter()
        .map(|f| {
            let ty = &f.ty;
            quote! { <#ty as ::rtemis_r8::derive::FieldValue>::register(set); }
        })
        .collect()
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
    let mut to = Vec::new();
    let mut from = Vec::new();
    for (f, sensitive) in fields.iter().zip(sensitive) {
        let ident = f.ident.as_ref().unwrap();
        let name = field_name(ident);
        let var = binding_ident(ident);
        let sensitive = quote! { (#sensitive || #marked.contains(&#name)) };
        to.push(quote! {
            __r8_m.push((
                ::std::boxed::Box::from(#name),
                ::rtemis_r8::derive::FieldValue::to_literal(#var)
                    .map_err(|e| ::rtemis_r8::derive::refusal::field_refusal(#name, #sensitive, &e))?,
            ));
        });
        from.push(quote! {
            #ident: ::rtemis_r8::derive::FieldValue::from_literal(
                ::rtemis_r8::derive::member(&mut *__r8_m, &mut __r8_c, #name),
            )
            .map_err(|e| ::rtemis_r8::derive::refusal::field_refusal(#name, #sensitive, &e))?
        });
    }
    (to, from)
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
    if let Some(m) = name_refusal("a type name", &type_name) {
        return Err(Error::new_spanned(ident, m));
    }
    let qualified = format!("{namespace}::{type_name}");
    let desc = description(&input.attrs);
    let rules: Vec<Tokens> = attrs
        .rules
        .iter()
        .map(|r| rule_def(&qualified, r))
        .collect();
    if !input.generics.params.is_empty() {
        return Err(Error::new_spanned(
            &input.generics,
            "an R8 type has no generic parameters",
        ));
    }
    let (def, register, typed, members) = match &input.data {
        Data::Struct(s) => {
            let (parent, fields) = extends::split(&fields_of(&s.fields)?)?;
            let (defs, sensitive): (Vec<_>, Vec<_>) = fields
                .iter()
                .map(|f| field_def(f))
                .collect::<Result<Vec<_>>>()?
                .into_iter()
                .unzip();
            let reg = field_register(&fields);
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
                fn from_literal(l: ::rtemis_r8::ir::Literal) -> ::std::result::Result<Self, ::std::string::String> {
                    match l {
                        ::rtemis_r8::ir::Literal::Record(mut m) => ::rtemis_r8::derive::StructMembers::from_members(&mut m, &[]),
                        other => ::std::result::Result::Err(::rtemis_r8::derive::refusal::not_value_of_refusal(#qualified, &other)),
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
                        quote! { #base: <#ty as ::rtemis_r8::derive::StructMembers>::from_members(&mut *__r8_m, __r8_marked)?, },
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
                        __r8_m: &mut [(::std::boxed::Box<str>, ::rtemis_r8::ir::Literal)],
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
                    quote! { #(#reg)* },
                    typed,
                    members,
                ),
                Some(p) => {
                    let (ty, changes) = (p.ty, &p.changes);
                    (
                        quote! {
                            ::rtemis_r8::derive::extend::<#ty>(#def, &[#(#changes),*])
                        },
                        quote! {
                            <#ty as ::rtemis_r8::derive::FieldValue>::register(set);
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
            let mut variant_defs = Vec::new();
            let mut to_arms = Vec::new();
            let mut from_arms = Vec::new();
            let mut reg = Vec::new();
            for v in &e.variants {
                let vid = &v.ident;
                let vname = vid.to_string();
                let vdesc = description(&v.attrs);
                if let Some(m) = name_refusal("a variant name", &vname) {
                    return Err(Error::new_spanned(vid, m));
                }
                let vowner = format!("{qualified}::{vname}");
                let vrules = variant_rules(&v.attrs)?;
                if !vrules.is_empty() && !matches!(v.fields, Fields::Named(_)) {
                    return Err(Error::new_spanned(
                        vid,
                        "a rule of a variant reads its named fields; a unit or tuple variant takes none",
                    ));
                }
                let vrules: Vec<Tokens> = vrules.iter().map(|r| rule_def(&vowner, r)).collect();
                match &v.fields {
                    Fields::Unit => {
                        variant_defs.push(quote! {
                            ::rtemis_r8::ir::VariantDef {
                                name: ::rtemis_r8::derive::name(#vname),
                                description: #vdesc.to_string(),
                                kind: ::rtemis_r8::ir::VariantKind::Unit,
                            }
                        });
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
                            } if &*name == #vname => ::std::result::Result::Ok(Self::#vid)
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
                        let r = field_register(&fields);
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
                                value: ::rtemis_r8::ir::VariantValue::Struct(mut __r8_m),
                            } if &*name == #vname => {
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
                                value: ::rtemis_r8::ir::VariantValue::Newtype(mut m),
                            } if &*name == #vname => ::std::result::Result::Ok(Self::#vid(
                                <#inner as ::rtemis_r8::derive::StructMembers>::from_members(&mut m, &[])?,
                            ))
                        });
                        reg.push(
                            quote! { <#inner as ::rtemis_r8::derive::FieldValue>::register(set); },
                        );
                    }
                    Fields::Unnamed(u) => {
                        return Err(Error::new_spanned(u, "a newtype variant wraps one struct"));
                    }
                }
            }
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
                quote! { #(#reg)* },
                quote! {
                    fn to_literal(&self) -> ::std::result::Result<::rtemis_r8::ir::Literal, ::std::string::String> {
                        ::std::result::Result::Ok(match self { #(#to_arms),* })
                    }
                    fn from_literal(l: ::rtemis_r8::ir::Literal) -> ::std::result::Result<Self, ::std::string::String> {
                        match l {
                            #(#from_arms,)*
                            other => ::std::result::Result::Err(::rtemis_r8::derive::refusal::not_value_of_refusal(#qualified, &other)),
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
    let parser_version = rtemis_r8_parser::VERSION;
    Ok(quote! {
        const _: () = ::rtemis_r8::derive::assert_parser_version(#parser_version);
        #rust_stored
        #inheritance
        #members
        impl ::rtemis_r8::derive::FieldValue for #ident {
            fn field_type() -> ::rtemis_r8::ir::FieldType {
                ::rtemis_r8::derive::named_type(#qualified)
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
        Err(#api::api::unknown_field(#qualified, name))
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
        let vqualified = format!("{qualified}@{vname}");
        match &v.fields {
            Fields::Unit => {
                from.push(quote! {
                    #vname => {
                        if !fields.is_empty() {
                            return Err(#api::api::fields_passed(#vqualified, 0, fields.len()));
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
                                .map_err(|e| #api::api::field_error(#name, e))?
                        }
                    })
                    .collect();
                from.push(quote! {
                    #vname => {
                        if fields.len() != #n {
                            return Err(#api::api::fields_passed(#vqualified, #n, fields.len()));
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
                                .map_err(|e| #api::api::field_error(#name, e))?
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
                    _ => Err(#api::api::unknown_variant(#qualified, variant)),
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
                    _ => Err(#api::api::unknown_variant(#qualified, variant)),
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
                    .map_err(|e| #api::api::field_error(#name, e))?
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
                    .map_err(|e| #api::api::field_error(#name, e))?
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
        Err(#api::api::unknown_field(#qualified, name))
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
                    return Err(#api::api::fields_passed(#qualified, expected, fields.len()));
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
/// `tag = "type"` beside `trait` gives the trait a tag member. A parameter's
/// `default` is a Rust expression of its owned type, which rustc checks: the
/// parameter's type for a value (`FromR::Default`), `T` for `&T` and
/// `Option<T>` for `Option<&T>`, `String` for `&str`, `Vec<f64>`, `Vec<i32>`,
/// `Vec<bool>`, and `Bytes` for the slices (`Borrowed::Default`); `None` is
/// the default of an `Option`, and `Dots` and `Sexp` take no default. An
/// accessor of a field that each implementing struct has is marked
/// `#[r8(field)]`:
///
/// ```text
/// #[r8::methods(trait = "ns::shifted")]
/// pub trait Shifted {
///     fn shifted(
///         &self,
///         /// The distance.
///         #[r8(min = 0, default = 1.0)]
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
    matches!(s.split_once("::"), Some((a, b))
        if rtemis_r8_parser::check_name(a).is_ok() && rtemis_r8_parser::check_name(b).is_ok())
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

#[cfg(test)]
mod tests {
    use super::expand;
    use syn::{DeriveInput, parse_quote};

    /// The text of the compile error of `input`.
    fn refusal(input: DeriveInput) -> String {
        expand(&input).expect_err("a refusal").to_string()
    }

    /// A name of a type, a field, a variant, a tag member, or a rule is one
    /// that `rtemis_r8_parser::check_name` takes, which the declaration's
    /// `Name` reads when it builds.
    #[test]
    fn each_name_is_checked_by_the_parsers_rules() {
        assert_eq!(
            refusal(parse_quote! {
                #[r8(namespace = "demo", version = 1)]
                struct Link { next: f64 }
            }),
            "a field name is not a word that R reserves or that Rust cannot escape, such as `next`"
        );
        assert_eq!(
            refusal(parse_quote! {
                #[r8(namespace = "demo", version = 1)]
                enum Missing { NA, Known }
            }),
            "a variant name is not a word that R reserves or that Rust cannot escape, such as `NA`"
        );
        assert_eq!(
            refusal(parse_quote! {
                #[r8(namespace = "demo", version = 1, tag = "1x")]
                enum Shape { Dot, Line }
            }),
            "a tag member matches [A-Za-z][A-Za-z0-9_]*, which `1x` does not"
        );
        assert_eq!(
            refusal(parse_quote! {
                #[r8(namespace = "demo", version = 1)]
                struct _Range { lo: f64 }
            }),
            "a type name matches [A-Za-z][A-Za-z0-9_]*, which `_Range` does not"
        );
        assert_eq!(
            refusal(parse_quote! {
                #[r8(namespace = "demo", version = 1, rule(invariant = "lo > 0.0", id = "NULL"))]
                struct Range { lo: f64 }
            }),
            "a rule ID is not a word that R reserves or that Rust cannot escape, such as `NULL`"
        );
    }

    /// A length limit is a `u32`: a larger literal is refused at the attribute.
    #[test]
    fn a_length_limit_holds_32_bits() {
        let of = |n: syn::LitInt| -> DeriveInput {
            parse_quote! {
                #[r8(namespace = "demo", version = 1)]
                struct Series { #[r8(max_length = #n)] values: Vec<f64> }
            }
        };
        assert!(expand(&of(parse_quote!(4_294_967_295))).is_ok());
        assert_eq!(
            refusal(of(parse_quote!(4_294_967_296))),
            "number too large to fit in target type"
        );
    }

    /// A key given twice is refused: in a rule, on a type, on a field.
    #[test]
    fn a_repeated_key_is_refused() {
        assert_eq!(
            refusal(parse_quote! {
                #[r8(namespace = "demo", version = 1, rule(invariant = "lo > 0.0", invariant = "lo > 1.0"))]
                struct Range { lo: f64 }
            }),
            "`invariant` is given twice"
        );
        assert_eq!(
            refusal(parse_quote! {
                #[r8(namespace = "demo", version = 1)]
                #[r8(version = 2)]
                struct Range { lo: f64 }
            }),
            "`version` is given twice"
        );
        assert_eq!(
            refusal(parse_quote! {
                #[r8(namespace = "demo", version = 1)]
                struct Range { #[r8(min = 0, min = 1)] lo: f64 }
            }),
            "`min` is given twice"
        );
    }

    /// A variant takes `rule` alone, and a rule only on a variant of named
    /// fields, which the rule reads.
    #[test]
    fn a_variant_takes_rules_of_its_named_fields_alone() {
        assert_eq!(
            refusal(parse_quote! {
                #[r8(namespace = "demo", version = 1)]
                enum Shape { #[r8(rule(invariant = "r > 0.0"))] Dot, Circle { r: f64 } }
            }),
            "a rule of a variant reads its named fields; a unit or tuple variant takes none"
        );
        assert_eq!(
            refusal(parse_quote! {
                #[r8(namespace = "demo", version = 1)]
                enum Shape { #[r8(rule(invariant = "r > 0.0"))] Scaled(f64), Circle { r: f64 } }
            }),
            "a rule of a variant reads its named fields; a unit or tuple variant takes none"
        );
        assert_eq!(
            refusal(parse_quote! {
                #[r8(namespace = "demo", version = 1)]
                enum Shape { #[r8(version = 2)] Dot, Circle { r: f64 } }
            }),
            "a variant takes `rule` alone"
        );
    }

    #[test]
    fn an_unexpected_token_is_refused_with_a_caret_and_its_facts() {
        let input = parse_quote! {
            #[r8(namespace = "demo", version = 1, rule(invariant = "lo <= )"))]
            struct Range { lo: f64 }
        };
        assert_eq!(
            refusal(input),
            "the rule text does not parse: rule_syntax at bytes 6..7\n  lo <= )\n        ^\n  \
             expected: Operand, found: Punctuation(\")\")"
        );
    }

    #[test]
    fn the_caret_counts_characters_and_stands_under_the_line_of_the_place() {
        let input = parse_quote! {
            #[r8(namespace = "demo", version = 1, rule(invariant = "label == \"é\"\n  && label label"))]
            struct Labeled { label: String }
        };
        assert_eq!(
            refusal(input),
            [
                "the rule text does not parse: rule_syntax at bytes 25..30",
                "    && label label",
                "             ^^^^^",
                "  expected: OperatorOrEnd, found: Name(\"label\")",
            ]
            .join("\n")
        );
    }

    #[test]
    fn a_refusal_of_when_and_a_refusal_without_facts() {
        let input = parse_quote! {
            #[r8(namespace = "demo", version = 1, rule(invariant = "lo < 1.0", when = "val(lo) > 0.0"))]
            struct Range { lo: f64 }
        };
        assert_eq!(
            refusal(input),
            "the rule text does not parse: val_in_text at bytes 0..3\n  val(lo) > 0.0\n  ^^^"
        );
    }

    #[test]
    fn a_session_s_value_in_a_rule_of_a_type_is_refused_at_its_name() {
        let input = parse_quote! {
            #[r8(namespace = "demo", version = 1, rule(invariant = "lo < @cutoff"))]
            struct Range { lo: f64 }
        };
        assert_eq!(
            refusal(input),
            "a rule of a type must hold its constants, not a session's value; write the value in place of the name\n  lo < @cutoff\n       ^^^^^^^"
        );
    }

    #[test]
    fn a_rule_text_reads_through_the_core_with_a_check_of_the_parsers_version() {
        let input: DeriveInput = parse_quote! {
            #[r8(namespace = "demo", version = 1, rule(id = "ordered", invariant = "lo <= hi"))]
            struct Range { lo: f64, hi: f64 }
        };
        let out = expand(&input).expect("a rule that parses").to_string();
        let version = format!(
            "const _ : () = :: rtemis_r8 :: derive :: assert_parser_version (\"{}\")",
            rtemis_r8_parser::VERSION
        );
        assert!(out.contains(&version), "{out}");
        assert!(
            out.contains(
                "static __R8_RULE : :: std :: sync :: OnceLock < :: rtemis_r8 :: ir :: Logic >"
            ),
            "{out}"
        );
        assert!(
            out.contains(
                ":: rtemis_r8 :: derive :: rule_logic (\"demo::Range\" , :: std :: option :: \
                 Option :: Some (\"ordered\") , \"lo <= hi\")"
            ),
            "{out}"
        );
    }
}
