//! The print of a declaration: a header that names the kind of object in
//! angle brackets, then one line per member, as lines that a host writes.
//! Types are in the notation of the runtime ([`crate::ir::notation`]),
//! without the backticks of their names; rules and computed expressions are
//! in the rule dialect, written in the host's syntax; names are written as
//! the host's code writes a name; and defaults are the host's literals
//! ([`Syntax::literal()`]).

use crate::diagnostic::call::variable;
use crate::ir::{
    BaseShape, ColumnDef, FieldDef, FieldType, Literal, Logic, Resolve, RuleDef, TypeDef, TypeRef,
    VariantKind,
};
use crate::layout::unit_beside;
use crate::name::QualifiedName;
use crate::problem::Syntax;
use crate::report::rule_text;
use crate::rules::text::text_in;
use crate::rules::{Shown, TypeLookup};
use crate::text::{Role, Text, span_text};

/// The most characters of a default that a print shows.
pub(crate) const DEFAULT_WIDTH: usize = 60;

/// `lines -> lines`: each line split at its newlines: the empty text after a
/// final newline is dropped, and so is an empty line.
pub fn split(lines: Vec<String>) -> Vec<String> {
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

/// `text -> lines`: a description as lines, each indented by two spaces; none
/// for an absent or empty description.
pub fn description_lines(text: Option<&str>) -> Vec<String> {
    match text {
        Some(t) if !t.is_empty() => split(vec![t.to_string()])
            .into_iter()
            .map(|l| format!("  {l}"))
            .collect(),
        _ => Vec::new(),
    }
}

/// `type -> text`: the notation of `t`, without the backticks of its names.
pub fn plain(t: &FieldType, s: &dyn Syntax) -> String {
    crate::ir::notation::notation(t, s).replace('`', "")
}

/// `(field, lookup, syntax) -> text`: the default of the field `f` on one
/// line, cut at 60 characters: the host's literal ([`Syntax::literal()`]),
/// the type and the variant of a value of a named type, and in a syntax
/// without literals the kind and the size of a value other than a scalar; the
/// missing value of an atomic type as `NA` in R, and the absent value of
/// another type as `NULL`; `None` for a field without a default.
pub fn default_text(f: &FieldDef, lookup: &dyn TypeLookup, s: &dyn Syntax) -> Option<String> {
    Some(default_line(f.default.as_deref()?, &f.ty, lookup, s))
}

/// `(literal, type, lookup, syntax) -> text`: the text of a default that
/// [`default_text`] gives a field of the type `ty`.
pub fn default_line(
    d: &Literal,
    ty: &FieldType,
    lookup: &dyn TypeLookup,
    s: &dyn Syntax,
) -> String {
    let text = match d {
        Literal::Null if under_option(ty).is_scalar() => s.missing_value().to_string(),
        Literal::Null => s.shown(&Shown::Absent),
        d => literal_text(d, ty, lookup, s),
    };
    crate::message::cut_text(&text, DEFAULT_WIDTH)
}

/// `(literal, type, lookup, syntax) -> text`: the literal `d` of the type `ty`
/// on one line: the host's code of it ([`Syntax::literal()`]), in which a
/// value of a named type is its type and its variant, `demo::P(...)`; and in
/// a syntax without code of it, a scalar as its value and any other value as
/// its kind and its size ([`kind_and_size`]).
pub(crate) fn literal_text(
    d: &Literal,
    ty: &FieldType,
    lookup: &dyn TypeLookup,
    s: &dyn Syntax,
) -> String {
    let ty = under_option(ty);
    if let Some(call) = crate::ir::FileCall::of(ty, d) {
        return call.code(matches!(ty, FieldType::Directory { .. }), s);
    }
    // The matrix of a struct has the element type of the struct's fields.
    let element = match ty {
        FieldType::MatrixOf { of } => match lookup.find(of) {
            Some(TypeDef::Struct(s)) => s.fields.first().map(|f| FieldType::Matrix {
                element: Box::new(f.ty.clone()),
                nrow: None,
                ncol: None,
            }),
            _ => None,
        },
        _ => None,
    };
    let ty = element.as_ref().unwrap_or(ty);
    named_text(d, ty)
        .or_else(|| s.literal(d, ty, &named_text, false))
        .unwrap_or_else(|| kind_and_size(d, s))
}

/// `type -> type`: the type that an option holds, and any other type itself.
fn under_option(ty: &FieldType) -> &FieldType {
    match ty {
        FieldType::Option { inner } => inner,
        t => t,
    }
}

/// `(literal, type) -> text`: a value of a named type as its type, its
/// variant, and `(...)` where it holds members; `None` for another value.
fn named_text(d: &Literal, ty: &FieldType) -> Option<String> {
    let (name, d) = match (ty, d) {
        (FieldType::Named { name }, d) => (name, d),
        (_, Literal::Concrete { ty, value }) => (ty, &**value),
        _ => return None,
    };
    let (variant, members) = match d {
        // A value of an enum is its variant's name.
        Literal::Variant { name, value } => (Some(&**name), value.members().len()),
        Literal::Record(m) => (None, m.len()),
        _ => (None, 0),
    };
    Some(format!(
        "{name}{}{}",
        variant.map(|v| format!("@{v}")).unwrap_or_default(),
        if members > 0 { "(...)" } else { "" }
    ))
}

/// `(literal, syntax) -> text`: a literal in a syntax without code of it: a
/// scalar as its value, and any other value as its kind and its size, "raw of
/// 2 bytes", "map of 2 entries", "matrix of 2 x 3".
fn kind_and_size(d: &Literal, s: &dyn Syntax) -> String {
    let of = |kind: &str, n: usize, one: &str, many: &str| {
        format!(
            "{kind} of {}",
            crate::message::pluralize(n as u64, one, many)
        )
    };
    match d {
        Literal::Null => s.missing_value().to_string(),
        Literal::Logical(b) => s.shown(&Shown::Bool(*b)),
        Literal::Integer(i) => s.integer(*i),
        Literal::Double(x) => s.double(x.get()),
        Literal::Character(t) => s.string(t),
        Literal::Date(days) => crate::canonical::date_text(i64::from(*days)),
        Literal::Datetime { micros, .. } => crate::canonical::datetime_text(*micros),
        Literal::CivilDatetime(micros) => crate::canonical::civil_datetime_text(*micros),
        Literal::Raw(b) => of("raw", b.len(), "byte", "bytes"),
        Literal::Factor { codes, .. } => of("factor", codes.len(), "value", "values"),
        Literal::List(xs) => of("vector", xs.len(), "item", "items"),
        Literal::Map(m) => of("map", m.len(), "entry", "entries"),
        Literal::Dense { shape, .. } => format!(
            "{} of {}",
            if shape.len() == 2 { "matrix" } else { "array" },
            s.shown(&Shown::Dim(shape.to_vec()))
        ),
        Literal::Record(_) | Literal::Variant { .. } | Literal::Concrete { .. } => {
            d.kind().to_string()
        }
    }
}

/// `(indent, field, default, syntax) -> line`: the line of a field, `name:
/// type (unit) = default`, then `sensitive` where it is; its description and how it is
/// filled, `computed: expression` or `filled from the context`, are on the next lines,
/// indented by two more spaces.
pub fn field_line(indent: &str, f: &FieldDef, default: Option<String>, s: &dyn Syntax) -> String {
    member_line(indent, f, default, &[], s)
}

/// The line of a field, or of a column whose own facts are `facts`, such as `unique`,
/// before its mark `sensitive` ([`field_line()`]).
fn member_line(
    indent: &str,
    f: &FieldDef,
    default: Option<String>,
    facts: &[&str],
    s: &dyn Syntax,
) -> String {
    let mut line = format!(
        "{indent}{}: {}",
        s.call(&variable(f.name.as_str())),
        plain(&f.ty, s)
    );
    if let Some(u) = f.unit.as_deref().filter(|u| !u.is_empty()) {
        line.push_str(&format!(" {}", unit_beside(u)));
    }
    if let Some(d) = default {
        line.push_str(&format!(" = {d}"));
    }
    for fact in facts.iter().chain(f.sensitive.then_some(&"sensitive")) {
        line.push_str(&format!(", {fact}"));
    }
    if !f.description.is_empty() {
        line.push_str(&format!("\n{indent}  {}", f.description));
    }
    let fill = match &f.resolve {
        Some(Resolve::Computed { expr }) => fill_text(Some(expr), s),
        Some(Resolve::Context) => fill_text(None, s),
        None => return line,
    };
    line.push_str(&format!("\n{indent}  {fill}"));
    line
}

/// How a field is filled where the caller gives no value: by the expression `computed`,
/// or, for `None`, from the context of the call.
fn fill_text(computed: Option<&Logic>, s: &dyn Syntax) -> String {
    match computed {
        Some(e) => format!("computed: {}", text_in(e, s)),
        None => "filled from the context".to_string(),
    }
}

/// The lines of fields.
fn field_lines<'f>(
    lines: &mut Vec<String>,
    fields: impl Iterator<Item = &'f FieldDef>,
    indent: &str,
    lookup: &dyn TypeLookup,
    s: &dyn Syntax,
) {
    for f in fields {
        lines.push(field_line(indent, f, default_text(f, lookup, s), s));
    }
}

/// `(indent, rule, syntax) -> line`: the line of a rule, `rule ID:
/// invariant`, in the host's syntax, and its description on the next line, indented
/// by two more spaces.
pub fn rule_line(indent: &str, r: &RuleDef, s: &dyn Syntax) -> String {
    let mut line = format!(
        "{indent}rule{}: {}",
        r.id.as_ref().map(|id| format!(" {id}")).unwrap_or_default(),
        rule_text(r, s)
    );
    if let Some(d) = r.description.as_deref().filter(|d| !d.is_empty()) {
        line.push_str(&format!("\n{indent}  {d}"));
    }
    line
}

/// The lines of a declaration's rules.
fn rule_lines(lines: &mut Vec<String>, rules: &[RuleDef], indent: &str, s: &dyn Syntax) {
    lines.extend(rules.iter().map(|r| rule_line(indent, r, s)));
}

/// The lines of a table's columns, each with `unique` where its values are and
/// `may be absent` where a table may lack it, and `and other columns` where it is open; a
/// table that declares no column has the line `any columns` where it is open,
/// and `no columns` where it is closed.
fn column_lines(
    lines: &mut Vec<String>,
    columns: &[ColumnDef],
    open: bool,
    lookup: &dyn TypeLookup,
    s: &dyn Syntax,
) {
    for c in columns {
        let unique = c.unique.then_some("unique");
        let absent = (!c.required).then_some("may be absent");
        let facts: Vec<&str> = unique.into_iter().chain(absent).collect();
        let default = default_text(&c.field, lookup, s);
        lines.push(member_line("  ", &c.field, default, &facts, s));
    }
    let rest = match (columns.is_empty(), open) {
        (true, true) => "  any columns",
        (true, false) => "  no columns",
        (false, true) => "  and other columns",
        (false, false) => return,
    };
    lines.push(rest.to_string());
}

/// `(name, def) -> header`: `<r8 kind name vN>`, with the type that a struct
/// extends.
pub(super) fn type_header(name: &str, def: &TypeDef) -> String {
    let (kind, extends) = match def {
        TypeDef::Struct(d) => ("struct", d.extends.as_ref()),
        TypeDef::Table(_) => ("table type", None),
        TypeDef::Enum(_) => ("enum", None),
    };
    format!(
        "<r8 {kind} {name} v{}{}>",
        def.version(),
        extends.map(|e| format!(" extends {e}")).unwrap_or_default()
    )
}

/// `(name, def, lookup, syntax) -> lines`: the print of the type `def` of the
/// qualified name `name`: the header `<r8 kind name vN>`, with the type it
/// extends, its description, its fields, columns, or variants, and its
/// rules. A table type is "table type", since "table" alone names a value of
/// the type.
pub fn type_lines(
    name: &str,
    def: &TypeDef,
    lookup: &dyn TypeLookup,
    s: &dyn Syntax,
) -> Vec<String> {
    let description = match def {
        TypeDef::Struct(d) => d.description.as_str(),
        TypeDef::Table(t) => t.description.as_str(),
        TypeDef::Enum(e) => e.description.as_str(),
    };
    let mut lines = vec![type_header(name, def)];
    lines.extend(description_lines(Some(description)));
    match def {
        TypeDef::Struct(d) => {
            field_lines(&mut lines, d.fields.iter(), "  ", lookup, s);
            rule_lines(&mut lines, &d.rules, "  ", s);
        }
        TypeDef::Table(t) => {
            column_lines(&mut lines, &t.columns, t.open, lookup, s);
            rule_lines(&mut lines, &t.rules, "  ", s);
        }
        TypeDef::Enum(e) => {
            for v in &e.variants {
                let n = v.name.as_str();
                match &v.kind {
                    VariantKind::Unit => lines.push(format!("  {n}")),
                    VariantKind::Newtype { of } => lines.push(format!("  {n}: {of}")),
                    VariantKind::Struct { fields, rules } => {
                        lines.push(format!("  {n}"));
                        field_lines(&mut lines, fields.iter(), "    ", lookup, s);
                        rule_lines(&mut lines, rules, "    ", s);
                    }
                }
            }
        }
    }
    split(lines)
}

/// `(name, def, lookup, syntax) -> text`: the lines of [`type_lines()`] as text, which a
/// host encodes.
pub fn type_text(name: &str, def: &TypeDef, lookup: &dyn TypeLookup, s: &dyn Syntax) -> Text {
    span_text(&type_lines(name, def, lookup, s).join("\n"), Role::Plain)
}

/// `(name, variant) -> label`: a declared type in a message, `demo::GBM`, or
/// `demo::Kernel@Rbf` for a variant of an enum.
pub fn type_label(name: &QualifiedName, variant: Option<&str>) -> String {
    match variant {
        Some(v) => format!("{name}@{v}"),
        None => name.to_string(),
    }
}

/// `(name, variant, lookup, syntax) -> text`: the lines of [`variant_lines()`] as text;
/// the error is the name that `lookup` lacks.
pub fn variant_text(
    name: &QualifiedName,
    variant: &str,
    lookup: &dyn TypeLookup,
    s: &dyn Syntax,
) -> Result<Text, String> {
    let lines = variant_lines(name, variant, lookup, s)?;
    Ok(span_text(&lines.join("\n"), Role::Plain))
}

/// `(name, variant, of) -> header`: `<r8 variant enum@Variant>`, with the
/// struct `of` that a newtype variant holds.
pub(super) fn variant_header(
    name: &QualifiedName,
    variant: &str,
    of: Option<&QualifiedName>,
) -> String {
    format!(
        "<r8 variant {name}@{variant}{}>",
        of.map(|of| format!(" of {of}")).unwrap_or_default()
    )
}

/// `(name, variant, lookup, syntax) -> lines`: the print of the variant
/// `variant` of the enum of the qualified name `name`, which a call
/// constructs: the header `<r8 variant enum@Variant>`, with the struct that a
/// newtype variant holds, its description, the fields that its constructor
/// takes, and its rules. The error is the name that `lookup` lacks.
pub fn variant_lines(
    name: &QualifiedName,
    variant: &str,
    lookup: &dyn TypeLookup,
    s: &dyn Syntax,
) -> Result<Vec<String>, String> {
    let v = match lookup.find(name) {
        Some(TypeDef::Enum(e)) => e.variant(variant),
        _ => None,
    };
    let v = v.ok_or_else(|| format!("{name}@{variant}"))?;
    let held = v.content(lookup).map_err(|of| of.to_string())?;
    let mut lines = vec![variant_header(name, variant, held.of.map(|(of, _)| of))];
    lines.extend(description_lines(Some(&v.description)));
    field_lines(&mut lines, held.fields.iter(), "  ", lookup, s);
    rule_lines(&mut lines, held.rules, "  ", s);
    Ok(split(lines))
}

/// `(type, lookup, syntax) -> lines`: the print of a field type: its
/// notation, and for a table one line per column and per rule, as a table
/// type prints.
pub fn field_type_lines(ty: &FieldType, lookup: &dyn TypeLookup, s: &dyn Syntax) -> Vec<String> {
    let FieldType::Table {
        columns,
        open,
        rules,
    } = ty
    else {
        return vec![format!("<r8 field type> {}", plain(ty, s))];
    };
    let mut lines = vec!["<r8 field type> table".to_string()];
    column_lines(&mut lines, columns, *open, lookup, s);
    rule_lines(&mut lines, rules, "  ", s);
    split(lines)
}

/// `shape -> lines`: the print of a matrix or an array of any element, the
/// type of a dispatched position that no field takes, as its base kind
/// without an element.
pub fn any_element_lines(shape: BaseShape) -> Vec<String> {
    let kind = TypeRef::Base {
        shape,
        element: None,
    };
    vec![format!("<r8 field type> {kind}")]
}

/// The type of an object that a declaration is written with: the name of a
/// type object, or a field type.
#[derive(Debug, Clone, PartialEq)]
pub enum TypeText {
    /// The name of a type object, such as `ns::Point`, or a return type
    /// that a declaration names, such as `Self`.
    Name(String),
    /// A field type, written in its notation ([`plain()`]).
    Field(FieldType),
}

impl TypeText {
    /// `TypeText -> text`: the name, or the field type's notation without the
    /// backticks of its names.
    pub fn text(&self, s: &dyn Syntax) -> String {
        match self {
            TypeText::Name(n) => n.clone(),
            TypeText::Field(t) => plain(t, s),
        }
    }
}

/// How a field that a declaration is written with gets its value, where the
/// caller does not give it.
#[derive(Debug, Clone, PartialEq)]
pub enum FieldFill {
    /// Computed from the other fields by the expression.
    Computed(Logic),
    /// Filled from the context of the call.
    Context,
}

/// A parameter of an `r8_params` or of a trait's method.
#[derive(Debug, Clone, PartialEq)]
pub struct ParamText {
    /// The name, `None` for a missing one.
    pub name: Option<String>,
    /// The type, `None` for a parameter without one.
    pub ty: Option<TypeText>,
    /// The default as the host's code writes it, `None` for none.
    pub default: Option<String>,
    /// The description, `None` for none.
    pub description: Option<String>,
}

/// The parameters of an `r8_params` or of a trait's method.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct ParamsText {
    /// The parameters, in their order.
    pub params: Vec<ParamText>,
    /// Whether the parameters close with the `...` of the boundary alone,
    /// which prints as `*`.
    pub closed: bool,
}

/// A member of a variant that a declaration is written with: a field object
/// or a type.
#[derive(Debug, Clone, PartialEq)]
pub struct VariantMember {
    /// The member's name, `None` for a missing one.
    pub name: Option<String>,
    /// Its type.
    pub ty: TypeText,
    /// For a field object, whether it is a column and its default as the
    /// host's code writes it; `None` for a type.
    pub field: Option<(bool, Option<String>)>,
}

/// An object that a declaration is written with, before the declaration
/// holds it, whose print ([`object_lines()`]) names its kind in angle
/// brackets and lists its members. A host reads each from its own object.
#[derive(Debug, Clone, PartialEq)]
pub enum DeclarationObject {
    /// A field or a column.
    Field {
        /// Whether it is a column of a table type.
        column: bool,
        /// Its type.
        ty: TypeText,
        /// Its default as the host's code writes it.
        default: Option<String>,
        /// Its description.
        description: Option<String>,
        /// Its unit, `Some("")` for a unit given empty.
        unit: Option<String>,
        /// Whether its values are unique.
        unique: bool,
        /// Whether a column may be absent.
        absent: bool,
        /// Whether its values are sensitive.
        sensitive: bool,
        /// How it is filled where the caller gives no value.
        fill: Option<FieldFill>,
    },
    /// A rule.
    Rule(RuleDef),
    /// A `calc()` expression.
    Calc(Logic),
    /// An `each()` selection.
    Each(Logic),
    /// A variant.
    Variant {
        /// The type that a newtype variant holds.
        of: Option<TypeText>,
        /// Its description.
        description: Option<String>,
        /// Its members, in their order.
        members: Vec<VariantMember>,
        /// Its rules.
        rules: Vec<RuleDef>,
    },
    /// An `r8_params`.
    Params(ParamsText),
    /// A method of a trait.
    TraitMethod {
        /// Its description.
        description: Option<String>,
        /// Its parameters.
        params: ParamsText,
        /// Its return type.
        returns: Option<TypeText>,
        /// The parameters it dispatches on.
        dispatch: Vec<String>,
        /// Whether it has a default implementation.
        default_impl: bool,
        /// Whether it is stochastic.
        stochastic: bool,
    },
    /// A method of an impl.
    ImplMethod {
        /// The names of its function's formals.
        formals: Vec<String>,
        /// Its return type.
        returns: Option<TypeText>,
    },
    /// A host class that a type names.
    HostClass {
        /// The class.
        class: String,
        /// The package that defines it, `None` for none.
        package: Option<String>,
        /// Its class system, such as `s3`.
        system: String,
    },
}

/// The lines of parameters: one per parameter, `name: type = default`, each
/// followed by its description when it has one.
fn param_lines(p: &ParamsText, s: &dyn Syntax) -> Vec<String> {
    let mut lines = Vec::new();
    for q in &p.params {
        let shown = match q.name.as_deref() {
            Some("...") if p.closed => "*",
            Some(n) => n,
            None => "NA",
        };
        let mut line = format!("  {shown}");
        if let Some(t) = &q.ty {
            line.push_str(&format!(": {}", t.text(s)));
        }
        if let Some(d) = q.default.as_deref().filter(|d| !d.is_empty()) {
            line.push_str(&format!(" = {d}"));
        }
        lines.push(line);
        if let Some(d) = q.description.as_deref().filter(|d| !d.is_empty()) {
            lines.push(format!("    {d}"));
        }
    }
    lines
}

/// `(object, syntax) -> lines`: the print of an object that a declaration is
/// written with: a header that names its kind in angle brackets, then its
/// members, rules, and expressions written in the host's syntax.
pub fn object_lines(o: &DeclarationObject, s: &dyn Syntax) -> Vec<String> {
    let mut lines = Vec::new();
    match o {
        DeclarationObject::Field {
            column,
            ty,
            default,
            description,
            unit,
            unique,
            absent,
            sensitive,
            fill,
        } => {
            let mut head = format!(
                "{}{}",
                if *column {
                    "<r8 column> "
                } else {
                    "<r8 field> "
                },
                ty.text(s)
            );
            if let Some(d) = default {
                head.push_str(&format!(" = {d}"));
            }
            lines.push(head);
            lines.extend(description_lines(description.as_deref()));
            if let Some(u) = unit {
                lines.push(format!("  unit: {u}"));
            }
            if *unique {
                lines.push("  unique".to_string());
            }
            if *column && *absent {
                lines.push("  may be absent".to_string());
            }
            if *sensitive {
                lines.push("  sensitive".to_string());
            }
            let fill = fill.as_ref().map(|fill| match fill {
                FieldFill::Computed(e) => fill_text(Some(e), s),
                FieldFill::Context => fill_text(None, s),
            });
            lines.extend(fill.map(|fill| format!("  {fill}")));
        }
        DeclarationObject::Rule(r) => {
            lines.push(format!(
                "<r8 rule{}> {}",
                r.id.as_ref().map(|id| format!(" {id}")).unwrap_or_default(),
                rule_text(r, s)
            ));
            lines.extend(description_lines(r.description.as_deref()));
        }
        DeclarationObject::Calc(e) => lines.push(format!("<r8 calc> {}", text_in(e, s))),
        DeclarationObject::Each(e) => lines.push(format!("<r8 each> {}", text_in(e, s))),
        DeclarationObject::Variant {
            of,
            description,
            members,
            rules,
        } => {
            let mut head = "<r8 variant>".to_string();
            if let Some(of) = of {
                head.push_str(&format!(" of {}", of.text(s)));
            } else if members.is_empty() {
                head.push_str(" unit");
            }
            lines.push(head);
            lines.extend(description_lines(description.as_deref()));
            for m in members {
                let text = match &m.field {
                    Some((column, default)) => format!(
                        "{}{}{}",
                        if *column { "<r8 column> " } else { "" },
                        m.ty.text(s),
                        default
                            .as_deref()
                            .map(|d| format!(" = {d}"))
                            .unwrap_or_default()
                    ),
                    None => m.ty.text(s),
                };
                lines.push(format!("  {}: {text}", m.name.as_deref().unwrap_or("NA")));
            }
            rule_lines(&mut lines, rules, "  ", s);
        }
        DeclarationObject::Params(p) => {
            lines.push("<r8 params>".to_string());
            lines.extend(param_lines(p, s));
        }
        DeclarationObject::TraitMethod {
            description,
            params,
            returns,
            dispatch,
            default_impl,
            stochastic,
        } => {
            lines.push("<r8 trait method>".to_string());
            lines.extend(description_lines(description.as_deref()));
            lines.extend(param_lines(params, s));
            if let Some(r) = returns {
                lines.push(format!("  -> {}", r.text(s)));
            }
            if dispatch.len() > 1 {
                lines.push(format!("  dispatches on {}", dispatch.join(", ")));
            }
            if *default_impl {
                lines.push("  with a default implementation".to_string());
            }
            if *stochastic {
                lines.push("  stochastic".to_string());
            }
        }
        DeclarationObject::ImplMethod { formals, returns } => {
            lines.push(format!("<r8 impl method> function({})", formals.join(", ")));
            if let Some(r) = returns {
                lines.push(format!("  -> {}", r.text(s)));
            }
        }
        DeclarationObject::HostClass {
            class,
            package,
            system,
        } => lines.push(format!(
            "<r8 host class {}{}, {}>",
            s.string(class),
            package
                .as_deref()
                .filter(|p| !p.is_empty())
                .map(|p| format!(" of {p}"))
                .unwrap_or_default(),
            system.to_uppercase()
        )),
    }
    split(lines)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::Neutral;
    use crate::problem::r::RSyntax;

    #[test]
    fn splits_lines_at_newlines() {
        let s = |x: &str| split(vec![x.to_string()]);
        assert!(s("").is_empty());
        assert_eq!(s("a\n"), ["a"]);
        assert_eq!(s("a\n\nb"), ["a", "", "b"]);
        assert_eq!(s("\n"), [""]);
        assert_eq!(s("\na"), ["", "a"]);
        assert_eq!(s("a\n\n"), ["a", ""]);
    }

    /// A field's line names the field as the host's code does, with its unit,
    /// its default as the host's literal, and its description below it; the
    /// host-neutral syntax, without literals, writes the value of a scalar.
    #[test]
    fn a_field_line_writes_its_name_default_and_description() {
        let mut f = FieldDef::new(
            crate::name::Name::new("mass").unwrap(),
            FieldType::Integer(crate::ir::IntegerType::default()),
        );
        f.unit = Some("kg".into());
        f.default = Some(Box::new(Literal::Integer(2)));
        f.description = "Mass.".into();
        let none = &crate::rules::NoLookup;
        assert_eq!(
            field_line("  ", &f, default_text(&f, none, &RSyntax), &RSyntax),
            "  mass: integer (kg) = 2L\n    Mass."
        );
        assert_eq!(default_text(&f, none, &Neutral).as_deref(), Some("2"));
        // A value other than a scalar is its kind and its size without a host,
        // and a value of a named type is its type wherever it stands.
        let map = |x: Literal| Literal::Map([("a".into(), x)].into());
        let of = |t: FieldType| FieldType::BtreeMap {
            value: Box::new(t),
            keys: Default::default(),
        };
        let named = FieldType::Named {
            name: QualifiedName::parse("demo::P").unwrap(),
        };
        let p = Literal::Record([("x".into(), Literal::Integer(1))].into());
        for (d, ty, r, neutral) in [
            (
                Literal::Raw([1, 2].into()),
                FieldType::Raw,
                "as.raw(c(0x01, 0x02))",
                "raw of 2 bytes",
            ),
            (
                map(Literal::Logical(true)),
                of(FieldType::Logical),
                "c(a = TRUE)",
                "map of 1 entry",
            ),
            (
                map(p.clone()),
                of(named.clone()),
                "list(a = demo::P(...))",
                "map of 1 entry",
            ),
            (p, named, "demo::P(...)", "demo::P(...)"),
        ] {
            assert_eq!(literal_text(&d, &ty, none, &RSyntax), r);
            assert_eq!(literal_text(&d, &ty, none, &Neutral), neutral);
        }
        assert_eq!(
            any_element_lines(BaseShape::Matrix),
            ["<r8 field type> matrix"]
        );
    }

    /// The print of a type states what its declaration states of each column, of each
    /// field, and of each rule.
    #[test]
    fn a_type_prints_the_facts_of_its_columns_and_its_rules() {
        let of = |v| crate::ir::json::test_support::from_value(v, &crate::rules::NoLookup);
        let text = serde_json::json!({"kind": "character"});
        let table: TypeDef = of(serde_json::json!({
            "kind": "table", "name": "Labs", "version": 1, "open": false,
            "columns": [
                {"name": "id", "type": text, "unique": true, "description": "The patient."},
                {"name": "mrn", "type": text, "unique": true, "required": false,
                 "sensitive": true},
                {"name": "crp", "type": {"kind": "double", "nan": false}, "unit": "mg/L",
                 "sensitive": true}
            ],
            "rules": [
                {"id": "LOW", "invariant": {"<": [{"val": ["crp"]}, 5.0]},
                 "description": "CRP is low."},
                {"invariant": {">": [{"val": ["crp"]}, 0.0]}}
            ]
        }))
        .unwrap();
        let lines = type_lines("ns::Labs", &table, &crate::rules::NoLookup, &RSyntax);
        assert_eq!(
            lines[1..],
            [
                "  id: character, unique",
                "    The patient.",
                "  mrn: character, unique, may be absent, sensitive",
                "  crp: double (mg/L), sensitive",
                "  rule LOW: crp < 5",
                "    CRP is low.",
                "  rule: crp > 0",
            ]
        );
        let mut f = FieldDef::new(crate::name::Name::new("token").unwrap(), FieldType::Logical);
        f.sensitive = true;
        let line = field_line("  ", &f, Some("TRUE".into()), &RSyntax);
        assert_eq!(line, "  token: logical = TRUE, sensitive");
        f.description = "A token.".into();
        let expr = Logic::Bool(true);
        f.resolve = Some(Resolve::Computed { expr });
        assert_eq!(
            field_line("  ", &f, None, &RSyntax),
            "  token: logical, sensitive\n    A token.\n    computed: TRUE"
        );
        f.resolve = Some(Resolve::Context);
        let line = field_line("  ", &f, None, &RSyntax);
        assert!(line.ends_with("\n    filled from the context"));
    }

    /// Each object that a declaration is written with prints its kind and
    /// its members, rules, and expressions in the host's syntax.
    #[test]
    fn each_object_prints_its_kind_and_members() {
        let int = || TypeText::Field(FieldType::Integer(crate::ir::IntegerType::default()));
        let yes = Logic::Bool(true);
        let rule = RuleDef {
            id: Some(crate::name::Name::new("ok").unwrap()),
            invariant: yes.clone(),
            when: None,
            description: Some("Holds.".into()),
            inherited_from: None,
        };
        let params = ParamsText {
            params: vec![
                ParamText {
                    name: Some("x".into()),
                    ty: Some(int()),
                    default: Some("1L".into()),
                    description: Some("The x.".into()),
                },
                ParamText {
                    name: Some("...".into()),
                    ty: None,
                    default: Some(String::new()),
                    description: None,
                },
                ParamText {
                    name: None,
                    ty: None,
                    default: None,
                    description: None,
                },
            ],
            closed: true,
        };
        let field = |column, fill| DeclarationObject::Field {
            column,
            ty: TypeText::Name("ns::P".into()),
            default: Some("2L".into()),
            description: Some("A.".into()),
            unit: Some(String::new()),
            unique: true,
            absent: true,
            sensitive: true,
            fill,
        };
        let cases = [
            (
                field(true, Some(FieldFill::Computed(yes.clone()))),
                vec![
                    "<r8 column> ns::P = 2L",
                    "  A.",
                    "  unit: ",
                    "  unique",
                    "  may be absent",
                    "  sensitive",
                    "  computed: TRUE",
                ],
            ),
            (
                field(false, Some(FieldFill::Context)),
                vec![
                    "<r8 field> ns::P = 2L",
                    "  A.",
                    "  unit: ",
                    "  unique",
                    "  sensitive",
                    "  filled from the context",
                ],
            ),
            (
                DeclarationObject::Rule(rule.clone()),
                vec!["<r8 rule ok> TRUE", "  Holds."],
            ),
            (DeclarationObject::Calc(yes.clone()), vec!["<r8 calc> TRUE"]),
            (DeclarationObject::Each(yes.clone()), vec!["<r8 each> TRUE"]),
            (
                DeclarationObject::Variant {
                    of: None,
                    description: None,
                    members: vec![
                        VariantMember {
                            name: Some("a".into()),
                            ty: int(),
                            field: Some((true, Some("1L".into()))),
                        },
                        VariantMember {
                            name: None,
                            ty: int(),
                            field: None,
                        },
                    ],
                    rules: vec![rule.clone()],
                },
                vec![
                    "<r8 variant>",
                    "  a: <r8 column> integer = 1L",
                    "  NA: integer",
                    "  rule ok: TRUE",
                    "    Holds.",
                ],
            ),
            (
                DeclarationObject::Variant {
                    of: Some(TypeText::Name("ns::P".into())),
                    description: Some("V.".into()),
                    members: vec![],
                    rules: vec![],
                },
                vec!["<r8 variant> of ns::P", "  V."],
            ),
            (
                DeclarationObject::Variant {
                    of: None,
                    description: None,
                    members: vec![],
                    rules: vec![],
                },
                vec!["<r8 variant> unit"],
            ),
            (
                DeclarationObject::Params(params.clone()),
                vec![
                    "<r8 params>",
                    "  x: integer = 1L",
                    "    The x.",
                    "  *",
                    "  NA",
                ],
            ),
            (
                DeclarationObject::TraitMethod {
                    description: Some("M.".into()),
                    params: ParamsText::default(),
                    returns: Some(TypeText::Name("Self".into())),
                    dispatch: vec!["x".into(), "y".into()],
                    default_impl: true,
                    stochastic: true,
                },
                vec![
                    "<r8 trait method>",
                    "  M.",
                    "  -> Self",
                    "  dispatches on x, y",
                    "  with a default implementation",
                    "  stochastic",
                ],
            ),
            (
                DeclarationObject::ImplMethod {
                    formals: vec!["x".into(), "...".into()],
                    returns: Some(int()),
                },
                vec!["<r8 impl method> function(x, ...)", "  -> integer"],
            ),
            (
                DeclarationObject::HostClass {
                    class: "tbl_df".into(),
                    package: Some("tibble".into()),
                    system: "s3".into(),
                },
                vec!["<r8 host class \"tbl_df\" of tibble, S3>"],
            ),
            (
                DeclarationObject::HostClass {
                    class: "x".into(),
                    package: Some(String::new()),
                    system: "s4".into(),
                },
                vec!["<r8 host class \"x\", S4>"],
            ),
        ];
        for (o, lines) in cases {
            assert_eq!(object_lines(&o, &RSyntax), lines, "{o:?}");
        }
    }
}
