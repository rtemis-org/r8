//! The text of declaration objects, which `format()` returns as lines and
//! `print()` writes: a header that names the kind of object in angle brackets,
//! then one line per member. Types are in the notation of the runtime
//! (`rtemis_r8::ir::notation`), without the backticks of their names. Rules and
//! defaults are R source, which R writes and passes as text.
//!
//! spec: R8/class-system#notation-of-a-type

use std::borrow::Cow;

use extendr_api::prelude::*;
use extendr_api::{Error, Result, SEXP};
use extendr_ffi::SEXPTYPE;
use rtemis_r8::ir::{ColumnDef, FieldDef, FieldType, RuleDef, TypeDef, VariantKind};
use rtemis_r8::name::QualifiedName;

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
fn described(text: Option<&str>) -> Vec<String> {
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

/// The R texts of a declaration's defaults and rules, from R, read in the
/// order of the declaration's members: the fields of each variant, then the
/// fields or the columns of the type; the rules of each variant, then the
/// rules of the type. A default is `None` for a field without one, and a
/// condition `None` for a rule without `when`.
struct Texts<'a> {
    defaults: Vec<Option<Cow<'a, str>>>,
    invariants: Vec<Option<Cow<'a, str>>>,
    whens: Vec<Option<Cow<'a, str>>>,
    next_default: usize,
    next_rule: usize,
}

impl<'a> Texts<'a> {
    /// The texts of the list `x`: `defaults`, `invariants`, and `whens`.
    fn read(x: &Robj) -> Self {
        let get = |name: &str| strings(unsafe { crate::rview::element(x, name).get() });
        Texts {
            defaults: get("defaults"),
            invariants: get("invariants"),
            whens: get("whens"),
            next_default: 0,
            next_rule: 0,
        }
    }

    /// The text of the next field's default.
    fn default(&mut self) -> Result<Option<String>> {
        let d = self.defaults.get(self.next_default).ok_or_else(|| {
            fail("the texts of the declaration's defaults are fewer than its fields")
        })?;
        self.next_default += 1;
        Ok(d.as_deref().map(str::to_string))
    }

    /// The texts of the next rule's invariant and condition.
    fn rule(&mut self) -> Result<(String, Option<String>)> {
        let i = self.next_rule;
        let invariant = self
            .invariants
            .get(i)
            .ok_or_else(|| fail("the texts of the declaration's rules are fewer than its rules"))?;
        self.next_rule += 1;
        Ok((
            invariant.as_deref().unwrap_or_default().to_string(),
            self.whens
                .get(i)
                .and_then(|w| w.as_deref().map(str::to_string)),
        ))
    }

    /// An error where R gave more texts than the declaration has members.
    fn done(&self) -> Result<()> {
        if self.next_default != self.defaults.len() || self.next_rule != self.invariants.len() {
            return Err(fail(
                "the texts of the declaration's defaults and rules are more than its members",
            ));
        }
        Ok(())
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
    texts: &mut Texts,
) -> Result<()> {
    for f in fields {
        let default = texts.default()?;
        lines.push(field_line(indent, f, default));
    }
    Ok(())
}

/// The text of a rule, its invariant and `when` with its condition.
fn rule_text(invariant: &str, when: Option<&str>) -> String {
    match when {
        Some(w) => format!("{invariant}, when {w}"),
        None => invariant.to_string(),
    }
}

/// The line of a rule, `rule ID: invariant`.
fn rule_line(indent: &str, id: Option<&str>, invariant: &str, when: Option<&str>) -> String {
    format!(
        "{indent}rule{}: {}",
        id.map(|id| format!(" {id}")).unwrap_or_default(),
        rule_text(invariant, when)
    )
}

/// The lines of a declaration's rules.
fn rule_lines(
    lines: &mut Vec<String>,
    rules: &[RuleDef],
    indent: &str,
    texts: &mut Texts,
) -> Result<()> {
    for r in rules {
        let (invariant, when) = texts.rule()?;
        lines.push(rule_line(
            indent,
            r.id.as_ref().map(|id| id.as_str()),
            &invariant,
            when.as_deref(),
        ));
    }
    Ok(())
}

/// The lines of a table's columns, and the line of a table open to other
/// columns.
fn column_lines(
    lines: &mut Vec<String>,
    columns: &[ColumnDef],
    open: bool,
    texts: &mut Texts,
) -> Result<()> {
    field_lines(lines, columns.iter().map(|c| &c.field), "  ", texts)?;
    if open {
        lines.push("  and other columns".to_string());
    }
    Ok(())
}

/// The text of a registered type object: the header `<r8 kind name vN>`, with
/// the type it extends, its description, its fields, columns, or variants, and
/// its rules.
///
/// @param name Character: The qualified name.
/// @param texts List: `defaults`, `invariants`, and `whens`, the R texts of the
///   declaration's defaults and rules (`declaration_texts()`).
/// @return Character: The lines.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_type_lines(name: crate::utf8::Utf8, texts: List) -> Result<Vec<String>> {
    let name: &str = &name;
    let q = QualifiedName::parse(name).map_err(|e| fail(e.to_string()))?;
    let reg = crate::declare::registry().snapshot();
    let def = rtemis_r8::rules::TypeLookup::find(&*reg, &q)
        .ok_or_else(|| fail(format!("`{name}` is not registered")))?;
    let texts: Robj = texts.into();
    let mut texts = Texts::read(&texts);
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
    lines.extend(described(Some(description)));
    match def {
        TypeDef::Struct(s) => {
            field_lines(&mut lines, s.fields.iter(), "  ", &mut texts)?;
            rule_lines(&mut lines, &s.rules, "  ", &mut texts)?;
        }
        TypeDef::Table(t) => {
            column_lines(&mut lines, &t.columns, t.open, &mut texts)?;
            rule_lines(&mut lines, &t.rules, "  ", &mut texts)?;
        }
        TypeDef::Enum(e) => {
            for v in &e.variants {
                let n = v.name.as_str();
                match &v.kind {
                    VariantKind::Unit => lines.push(format!("  {n}")),
                    VariantKind::Newtype { of } => lines.push(format!("  {n}: {of}")),
                    VariantKind::Struct { fields, rules } => {
                        lines.push(format!("  {n}"));
                        field_lines(&mut lines, fields.iter(), "    ", &mut texts)?;
                        rule_lines(&mut lines, rules, "    ", &mut texts)?;
                    }
                }
            }
        }
    }
    texts.done()?;
    Ok(split(lines))
}

/// The text of a field type: its notation, and for a table one line per column,
/// as a table type prints.
///
/// @param type An `r8_field_type`.
/// @param texts List: `defaults`, `invariants`, and `whens`, the R texts of a
///   table's defaults and rules (`declaration_texts()`).
/// @return Character: The lines.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_field_type_lines(r#type: Robj, texts: List) -> Result<Vec<String>> {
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
    let texts: Robj = texts.into();
    let mut texts = Texts::read(&texts);
    let mut lines = vec!["<r8 field type> table".to_string()];
    column_lines(&mut lines, columns, *open, &mut texts)?;
    rule_lines(&mut lines, rules, "  ", &mut texts)?;
    texts.done()?;
    Ok(split(lines))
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
fn returned_text(x: SEXP) -> Result<String> {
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
    let mut lines = Vec::new();
    for (i, name) in names.iter().enumerate() {
        let mut line = format!("  {}", name.as_deref().unwrap_or("NA"));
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

/// The rules of an object, `rule_texts()` of R: `id`, `invariant`, and `when`,
/// one of each per rule.
fn object_rule_lines(rules: &Facts, indent: &str) -> Vec<String> {
    let ids = rules.texts("id");
    let whens = rules.texts("when");
    rules
        .texts("invariant")
        .iter()
        .enumerate()
        .map(|(i, inv)| {
            rule_line(
                indent,
                ids.get(i).cloned().flatten().as_deref(),
                inv.as_deref().unwrap_or_default(),
                whens.get(i).cloned().flatten().as_deref(),
            )
        })
        .collect()
}

/// The text of an object that a declaration is written with: a field, a rule,
/// a variant, parameters, a method, or a host class, from its members.
///
/// @param kind Character \{"field", "rule", "calc", "variant", "params",
///   "trait_method", "impl_method", "host_class"\}: The object.
/// @param facts List: The object's members, and the R texts of its rules and
///   defaults; `format()` of each class names them.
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
            lines.extend(described(f.text("description").as_deref()));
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
                Some("computed") => lines.push(format!(
                    "  computed: {}",
                    f.text("computed").unwrap_or_default()
                )),
                Some(_) => lines.push("  filled from the context".to_string()),
                None => {}
            }
        }
        "rule" => {
            lines.push(format!(
                "<r8 rule{}> {}",
                f.text("id").map(|id| format!(" {id}")).unwrap_or_default(),
                rule_text(
                    &f.text("invariant").unwrap_or_default(),
                    f.text("when").as_deref()
                )
            ));
            lines.extend(described(f.text("message").as_deref()));
        }
        "calc" => lines.push(format!("<r8 calc> {}", f.text("expr").unwrap_or_default())),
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
            lines.extend(described(f.text("description").as_deref()));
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
            lines.extend(object_rule_lines(
                &Facts(crate::rview::element(&f.0, "rules")),
                "  ",
            ));
        }
        "params" => {
            lines.push("<r8 params>".to_string());
            lines.extend(param_lines(&f)?);
        }
        "trait_method" => {
            lines.push("<r8 trait method>".to_string());
            lines.extend(described(f.text("description").as_deref()));
            lines.extend(param_lines(&Facts(crate::rview::element(&f.0, "params")))?);
            let returns = f.get("return_type");
            if !is_null(returns) {
                lines.push(format!("  returns {}", returned_text(returns)?));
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
                lines.push(format!("  returns {}", returned_text(returns)?));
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
    fn r8_type_lines;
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
