//! The one-line text of a declaration: the header of its print, then its
//! contents, as the one-line text of a value is its header and its fields.
//!
//! - A type: its fields, columns, or variants, `<r8 struct ns::Patient v1>
//!   mrn: character, weight: double [0, Inf)`. A variant of an enum is its name,
//!   with its fields, or the struct that it holds, in parentheses:
//!   `Rbf(gamma: double)`. A table type open to other columns ends in `and other
//!   columns`.
//! - A function and a generic: its parameters in parentheses, each with its
//!   type where it has one, and its return type, `<r8 function ns::bmi v1>
//!   (weight: double) -> double`; a function states its version.
//! - A trait: its methods, each as a function after its name, `<r8 trait
//!   ns::Area> area(x) -> double`.
//!
//! The members past the first five are counted, and a member that passes the
//! width is removed whole into that count.
//!
//! spec: R8/class-system#one-line-text

use super::declaration::{plain, type_header, variant_header};
use super::{Noun, display_width, escaped_line, members_shown};
use crate::callable::Signature;
use crate::diagnostic::call::variable;
use crate::ir::{FieldDef, FieldType, TypeDef, VariantKind};
use crate::name::QualifiedName;
use crate::problem::Syntax;
use crate::rules::TypeLookup;

const FIELDS: Noun = ("field", "fields");
const COLUMNS: Noun = ("column", "columns");
const VARIANTS: Noun = ("variant", "variants");
const PARAMETERS: Noun = ("parameter", "parameters");
const METHODS: Noun = ("method", "methods");

/// What the members of a line follow and precede.
struct Around<'a> {
    before: &'a str,
    after: &'a str,
    /// Whether the members are the columns of a table type open to others.
    open: bool,
}

/// `(around, members, noun, width) -> line`: the members, separated by commas,
/// between the texts around them, shortened to `width` columns.
fn line(around: Around<'_>, members: &[String], noun: Noun, width: usize) -> String {
    let Around {
        before,
        after,
        open,
    } = around;
    let widths: Vec<usize> = members.iter().map(|m| display_width(m)).collect();
    let others = if open { ", and other columns" } else { "" };
    let fixed = display_width(before) + display_width(after) + others.len();
    let (n, mut tail) = members_shown(&widths, members.len(), fixed, width, noun);
    if open {
        // The count of the columns left out is a member of the list that
        // `and other columns` closes.
        tail = match (members.is_empty(), tail.strip_prefix(", and ")) {
            (true, _) => "any columns".to_string(),
            (false, Some(count)) => format!(", {count}{others}"),
            (false, None) if n == 0 => format!("{tail} and other columns"),
            (false, None) if n == 1 => " and other columns".to_string(),
            (false, None) => others.to_string(),
        };
    }
    escaped_line(&format!("{before}{}{tail}{after}", members[..n].join(", ")))
}

/// `header, members -> line`: a header, then its members where it has any; a
/// closed table without columns states `no columns`.
fn headed(header: &str, members: &[String], noun: Noun, open: bool, width: usize) -> String {
    if members.is_empty() && !open {
        if noun == COLUMNS {
            return format!("{header} no columns");
        }
        return header.to_string();
    }
    let around = Around {
        before: &format!("{header} "),
        after: "",
        open,
    };
    line(around, members, noun, width)
}

/// `field -> text`: `name: type`.
fn field(f: &FieldDef, s: &dyn Syntax) -> String {
    format!(
        "{}: {}",
        s.call(&variable(f.name.as_str())),
        plain(&f.ty, s)
    )
}

/// `(name, def, syntax, width) -> line`: the one-line text of the type `def`
/// of the qualified name `name`: the header of its print
/// ([`super::declaration::type_lines()`]) and its members.
/// spec: R8/class-system#one-line-text
pub fn type_line(name: &str, def: &TypeDef, s: &dyn Syntax, width: usize) -> String {
    let header = type_header(name, def);
    let fields = |f: &[FieldDef]| f.iter().map(|f| field(f, s)).collect::<Vec<_>>();
    match def {
        TypeDef::Struct(d) => headed(&header, &fields(&d.fields), FIELDS, false, width),
        TypeDef::Table(t) => {
            let columns: Vec<String> = t.columns.iter().map(|c| field(&c.field, s)).collect();
            headed(&header, &columns, COLUMNS, t.open, width)
        }
        TypeDef::Enum(e) => {
            let variants: Vec<String> = e
                .variants
                .iter()
                .map(|v| match &v.kind {
                    VariantKind::Unit => v.name.to_string(),
                    VariantKind::Newtype { of } => format!("{}({of})", v.name),
                    VariantKind::Struct { fields: f, .. } => {
                        format!("{}({})", v.name, fields(f).join(", "))
                    }
                })
                .collect();
            headed(&header, &variants, VARIANTS, false, width)
        }
    }
}

/// `(name, variant, lookup, syntax, width) -> line`: the one-line text of the
/// variant `variant` of the enum `name`, which a call constructs: the header
/// of its print ([`super::declaration::variant_lines()`]) and the fields that
/// its constructor takes; `None` for a name that `lookup` lacks.
/// spec: R8/class-system#one-line-text
pub fn variant_line(
    name: &QualifiedName,
    variant: &str,
    lookup: &dyn TypeLookup,
    s: &dyn Syntax,
    width: usize,
) -> Option<String> {
    let TypeDef::Enum(e) = lookup.find(name)? else {
        return None;
    };
    let held = e.variant(variant)?.content(lookup).ok()?;
    let fields: Vec<String> = held.fields.iter().map(|f| field(f, s)).collect();
    let header = variant_header(name, variant, held.of.map(|(of, _)| of));
    Some(headed(&header, &fields, FIELDS, false, width))
}

/// `(type, syntax, width) -> line`: the one-line text of a field type: its
/// notation, and the columns of a table.
/// spec: R8/class-system#one-line-text
pub fn field_type_line(ty: &FieldType, s: &dyn Syntax, width: usize) -> String {
    let FieldType::Table { columns, open, .. } = ty else {
        return format!("<r8 field type> {}", plain(ty, s));
    };
    let columns: Vec<String> = columns.iter().map(|c| field(&c.field, s)).collect();
    headed("<r8 field type> table", &columns, COLUMNS, *open, width)
}

/// The parameters of `sig`, `name: type`, and its return type after `->`.
fn signature(sig: &Signature) -> (Vec<String>, String) {
    let params = (sig.params.iter())
        .map(|p| match &p.ty {
            Some(t) => format!("{}: {t}", p.name),
            None => p.name.clone(),
        })
        .collect();
    let returns = (sig.returns.as_deref())
        .map(|r| format!(" -> {r}"))
        .unwrap_or_default();
    (params, returns)
}

/// `(kind, name, version, signature, width) -> line`: the one-line text of a
/// typed function, of the version `version`, or of a generic, which has none;
/// its print is
/// [`crate::callable::function_text()`] or
/// [`crate::callable::generic_text()`].
/// spec: R8/class-system#one-line-text
pub fn callable_line(
    kind: &str,
    name: &str,
    version: Option<u32>,
    sig: &Signature,
    width: usize,
) -> String {
    let (params, returns) = signature(sig);
    let version = version.map(|v| format!(" v{v}")).unwrap_or_default();
    let around = Around {
        before: &format!("<r8 {kind} {name}{version}> ("),
        after: &format!("){returns}"),
        open: false,
    };
    line(around, &params, PARAMETERS, width)
}

/// `(name, methods, width) -> line`: the one-line text of the trait `name`,
/// whose print is [`crate::callable::trait_text()`].
/// spec: R8/class-system#one-line-text
pub fn trait_line(name: &str, methods: &[Signature], width: usize) -> String {
    let methods: Vec<String> = methods
        .iter()
        .map(|m| {
            let (params, returns) = signature(m);
            format!("{}({}){returns}", m.name, params.join(", "))
        })
        .collect();
    headed(
        &format!("<r8 trait {name}>"),
        &methods,
        METHODS,
        false,
        width,
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::callable::Param;
    use crate::problem::RSyntax;

    fn columns(n: usize) -> Vec<String> {
        (0..n).map(|i| format!("c{i}: double")).collect()
    }

    /// A line keeps whole members, at most five, and counts the others; an
    /// open table states that it takes other columns.
    #[test]
    fn a_line_shortens_to_whole_members_and_their_count() {
        let h = "<r8 table type ns::T v1>";
        let of = |n, open, width| headed(h, &columns(n), COLUMNS, open, width);
        assert_eq!(of(0, false, 80), format!("{h} no columns"));
        assert_eq!(headed(h, &[], FIELDS, false, 80), h);
        assert_eq!(of(2, false, 80), format!("{h} c0: double, c1: double"));
        assert_eq!(
            of(7, false, 200),
            format!("{h} {}, and 2 more", columns(5).join(", "))
        );
        assert_eq!(of(3, false, 48), format!("{h} c0: double, and 2 more"));
        assert_eq!(of(3, false, 20), format!("{h} 3 columns"));
        assert_eq!(of(1, false, 20), format!("{h} 1 column"));
        assert_eq!(of(0, true, 80), format!("{h} any columns"));
        assert_eq!(of(1, true, 80), format!("{h} c0: double and other columns"));
        assert_eq!(
            of(2, true, 80),
            format!("{h} c0: double, c1: double, and other columns")
        );
        assert_eq!(
            of(7, true, 200),
            format!("{h} {}, 2 more, and other columns", columns(5).join(", "))
        );
        assert_eq!(of(3, true, 20), format!("{h} 3 columns and other columns"));
        for width in 20..120 {
            let text = of(7, true, width);
            assert!(
                display_width(&text) <= width || text.contains(" 7 columns and"),
                "{width}: {text}"
            );
        }
    }

    #[test]
    fn a_callable_states_its_parameters_and_its_return_type() {
        let p = |name: &str, ty: Option<&str>| Param {
            name: name.into(),
            ty: ty.map(str::to_string),
            ..Param::default()
        };
        let sig = Signature {
            name: "bmi".into(),
            params: vec![p("weight", Some("double")), p("by", None)],
            returns: Some("double".into()),
        };
        assert_eq!(
            callable_line("function", "ns::bmi", Some(2), &sig, 80),
            "<r8 function ns::bmi v2> (weight: double, by) -> double"
        );
        assert_eq!(
            callable_line("function", "ns::bmi", Some(2), &sig, 40),
            "<r8 function ns::bmi v2> (2 parameters) -> double"
        );
        let none = Signature::default();
        assert_eq!(
            callable_line("generic", "ns::g", None, &none, 80),
            "<r8 generic ns::g> ()"
        );
        assert_eq!(
            trait_line("ns::Area", &[sig.clone(), sig], 200),
            "<r8 trait ns::Area> bmi(weight: double, by) -> double, \
             bmi(weight: double, by) -> double"
        );
    }

    #[test]
    fn a_field_type_of_a_table_states_its_columns() {
        let ty: FieldType = serde_json::from_value(serde_json::json!({
            "kind": "table",
            "columns": [{"name": "x", "type": {"kind": "double"}, "description": ""}]
        }))
        .expect("a type");
        assert_eq!(
            field_type_line(&ty, &RSyntax, 80),
            "<r8 field type> table x: double"
        );
    }
}
