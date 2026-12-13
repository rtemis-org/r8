//! The texts of the errors that R8's R functions raise: R names a message by
//! its key and passes the facts it names (names, counts, the texts of R
//! expressions), and [`r8_message_text`] returns the message. A key that
//! begins with `warn_` names a warning, which R raises with `r8_warn()`, and
//! every other key an error, which R raises with `r8_fail()`.
//!
//! A message is a template, whose placeholders `{fact}` take the text of the
//! fact as R's `paste0()` writes it; `{list:fact}` the elements of the fact
//! separated by `", "`; `{codes:fact}` the elements separated by ``"`, `"``,
//! within the backticks of the template; `{and:fact}` separated by `" and "`;
//! `{codes_and:fact}` by ``"` and `"``; `{chain:fact}` by ``"` -> `"``;
//! `{quoted:fact}` each in double quotes, separated by `", "`; `{ticked:fact}`
//! each in backticks, separated by `", "`; `{lines:fact}` one element per
//! line; `{items:fact}` one element per line after `"- "`; `{short:fact}`
//! the name after the last `::`; `{symbol:fact}` the fact as R code
//! names it, in backticks where R does not parse it as a symbol; and
//! `{why_not_name:fact}` the reason that the fact is not an R8 name,
//! `" (<reason>)"`, or nothing for a name. A message whose words depend on its
//! facts, such as a count and its plural, is a function of the facts
//! ([`wording`]).
//!
//! spec: R8/class-system#declaring-types-in-r

use extendr_api::prelude::*;
use extendr_api::{Error, Result, SEXP};
use extendr_ffi::SEXPTYPE;

use crate::rview::{is_na_real, sexptype, string_elt, xlen};

fn fail(message: impl Into<String>) -> Error {
    Error::Other(message.into())
}

/// A double as R's `as.character()` writes it: 15 significant digits, in fixed
/// notation where it is no wider than the scientific one.
fn r_double(x: f64) -> String {
    r_number(x, 15)
}

/// A double with `digits` significant digits, in fixed notation where it is no
/// wider than the scientific one: 15 as R's `as.character()` writes it, 7 as
/// its `format()` does.
fn r_number(x: f64, digits: usize) -> String {
    if is_na_real(x) {
        return "NA".to_string();
    }
    if x.is_nan() {
        return "NaN".to_string();
    }
    if x.is_infinite() {
        return if x > 0.0 { "Inf" } else { "-Inf" }.to_string();
    }
    if x == 0.0 {
        return "0".to_string();
    }
    let sci = format!("{x:.prec$e}", prec = digits.saturating_sub(1));
    let (mantissa, exponent) = sci.split_once('e').unwrap_or((&sci, "0"));
    let exponent: i32 = exponent.parse().unwrap_or(0);
    let negative = mantissa.starts_with('-');
    let digits: String = mantissa.chars().filter(char::is_ascii_digit).collect();
    let digits = digits.trim_end_matches('0');
    let significant = digits.len().max(1) as i32;
    let sign = i32::from(negative);
    let exponent_width = if exponent.abs() >= 100 { 3 } else { 2 };
    let sci_width = sign + if significant > 1 { significant + 1 } else { 1 } + 2 + exponent_width;
    let decimals = (significant - exponent - 1).max(0);
    let fixed_width = if exponent >= 0 {
        sign + exponent + 1 + if decimals > 0 { decimals + 1 } else { 0 }
    } else {
        sign + 1 + 1 + decimals
    };
    if fixed_width <= sci_width {
        return format!("{x:.*}", decimals as usize);
    }
    let mut m = String::new();
    if negative {
        m.push('-');
    }
    m.push_str(&digits[..1]);
    if digits.len() > 1 {
        m.push('.');
        m.push_str(&digits[1..]);
    }
    format!(
        "{m}e{}{:0width$}",
        if exponent < 0 { '-' } else { '+' },
        exponent.abs(),
        width = exponent_width as usize
    )
}

/// The text of a fact as R's `paste0()` writes it: a string, a number, or a
/// logical value; nothing for `NULL` or a vector of length 0.
fn fact_text(key: &str, name: &str, x: SEXP) -> Result<String> {
    let n = xlen(x);
    if n == 0 {
        return Ok(String::new());
    }
    if n > 1 {
        return Err(fail(format!(
            "the fact `{name}` of the message `{key}` holds {n} values"
        )));
    }
    Ok(match sexptype(x) {
        SEXPTYPE::STRSXP => string_elt(x, 0).map_or_else(|| "NA".to_string(), |s| s.into_owned()),
        SEXPTYPE::INTSXP if crate::rview::inherits(x, "factor") => {
            return Err(fail(format!(
                "the fact `{name}` of the message `{key}` is a factor"
            )));
        }
        SEXPTYPE::INTSXP => match crate::rview::int_elt(x, 0) {
            i32::MIN => "NA".to_string(),
            i => i.to_string(),
        },
        SEXPTYPE::REALSXP => r_double(crate::rview::real_elt(x, 0)),
        SEXPTYPE::LGLSXP => match unsafe { *extendr_ffi::LOGICAL(x) } {
            0 => "FALSE".to_string(),
            i32::MIN => "NA".to_string(),
            _ => "TRUE".to_string(),
        },
        _ => {
            return Err(fail(format!(
                "the fact `{name}` of the message `{key}` is not a string, a number, or a logical value"
            )));
        }
    })
}

/// The facts of a message, by name.
struct Facts<'a> {
    key: &'a str,
    list: Robj,
}

impl Facts<'_> {
    fn get(&self, name: &str) -> Result<SEXP> {
        let found = self
            .list
            .as_list()
            .and_then(|l| l.iter().find(|(n, _)| *n == name).map(|(_, v)| v));
        match found {
            Some(v) => Ok(unsafe { v.get() }),
            None => Err(fail(format!(
                "the message `{}` names the fact `{name}`, which R does not give",
                self.key
            ))),
        }
    }

    /// The text of the fact `name`.
    fn text(&self, name: &str) -> Result<String> {
        fact_text(self.key, name, self.get(name)?)
    }

    /// The text of the fact `name`; `None` where R does not give it, or gives
    /// `NULL`, `NA`, or `""`.
    fn optional_text(&self, name: &str) -> Result<Option<String>> {
        let given = self
            .list
            .as_list()
            .is_some_and(|l| l.iter().any(|(n, _)| n == name));
        if !given {
            return Ok(None);
        }
        let x = self.get(name)?;
        if xlen(x) == 0 || (sexptype(x) == SEXPTYPE::STRSXP && string_elt(x, 0).is_none()) {
            return Ok(None);
        }
        Ok(Some(self.text(name)?).filter(|t| !t.is_empty()))
    }

    /// The numbers of the fact `name`, each with its text as R's `paste()`
    /// writes it; empty where the fact is not numeric.
    fn numbers(&self, name: &str) -> Result<Vec<(Option<f64>, String)>> {
        let x = self.get(name)?;
        let n = xlen(x);
        Ok(match sexptype(x) {
            SEXPTYPE::INTSXP if !crate::rview::inherits(x, "factor") => (0..n)
                .map(|i| match crate::rview::int_elt(x, i) {
                    i32::MIN => (None, "NA".to_string()),
                    v => (Some(f64::from(v)), v.to_string()),
                })
                .collect(),
            SEXPTYPE::REALSXP => (0..n)
                .map(|i| {
                    let v = crate::rview::real_elt(x, i);
                    ((!is_na_real(v) && !v.is_nan()).then_some(v), r_double(v))
                })
                .collect(),
            _ => Vec::new(),
        })
    }

    /// Whether the fact `name` is `TRUE`, as R's `isTRUE()` tests it.
    fn flag(&self, name: &str) -> Result<bool> {
        let x = self.get(name)?;
        Ok(sexptype(x) == SEXPTYPE::LGLSXP
            && xlen(x) == 1
            && unsafe { *extendr_ffi::LOGICAL(x) } == 1)
    }

    /// The strings of the fact `name`.
    fn strings(&self, name: &str) -> Result<Vec<String>> {
        Ok(crate::rview::strings(self.get(name)?)
            .into_iter()
            .map(|s| s.map_or_else(|| "NA".to_string(), |s| s.into_owned()))
            .collect())
    }

    /// The strings of the fact `name`, `NA` as `None`.
    fn strings_na(&self, name: &str) -> Result<Vec<Option<String>>> {
        Ok(crate::rview::strings(self.get(name)?)
            .into_iter()
            .map(|s| s.map(|s| s.into_owned()))
            .collect())
    }

    /// The fact `name` as a whole number.
    fn count(&self, name: &str) -> Result<i64> {
        let x = self.get(name)?;
        crate::rview::number_elt(x, 0)
            .filter(|v| v.is_finite())
            .map(|v| v as i64)
            .ok_or_else(|| {
                fail(format!(
                    "the fact `{name}` of the message `{}` is no number",
                    self.key
                ))
            })
    }

    /// Why the fact `name` is not an R8 name, `" (<reason>)"`, or `""`.
    fn why_not_name(&self, name: &str) -> Result<String> {
        let x = unsafe { Robj::from_sexp(self.get(name)?) };
        let reason = match crate::utf8::one(&x) {
            Some(s) => match rtemis_r8::name::Name::new(s) {
                Ok(_) => String::new(),
                Err(e) => e.to_string(),
            },
            _ => "a name is one string".to_string(),
        };
        Ok(if reason.is_empty() {
            reason
        } else {
            format!(" ({reason})")
        })
    }
}

/// The template `t` with each placeholder replaced by its fact.
fn fill(t: &str, facts: &Facts) -> Result<String> {
    let mut out = String::with_capacity(t.len());
    let mut rest = t;
    while let Some(open) = rest.find('{') {
        out.push_str(&rest[..open]);
        let after = &rest[open + 1..];
        let close = after.find('}').filter(|&c| {
            !after[..c].is_empty()
                && after[..c].chars().all(|ch| {
                    ch.is_ascii_lowercase() || ch.is_ascii_digit() || ch == '_' || ch == ':'
                })
        });
        match close {
            Some(c) => {
                let p = &after[..c];
                match p.split_once(':') {
                    Some(("why_not_name", name)) => out.push_str(&facts.why_not_name(name)?),
                    Some(("list", name)) => out.push_str(&facts.strings(name)?.join(", ")),
                    Some(("codes", name)) => out.push_str(&facts.strings(name)?.join("`, `")),
                    Some(("and", name)) => out.push_str(&facts.strings(name)?.join(" and ")),
                    Some(("codes_and", name)) => {
                        out.push_str(&facts.strings(name)?.join("` and `"));
                    }
                    Some(("chain", name)) => out.push_str(&facts.strings(name)?.join("` -> `")),
                    Some(("quoted", name)) => {
                        let quoted: Vec<String> = facts
                            .strings(name)?
                            .iter()
                            .map(|s| format!("\"{s}\""))
                            .collect();
                        out.push_str(&quoted.join(", "));
                    }
                    Some(("ticked", name)) => out.push_str(&in_backticks(&facts.strings(name)?)),
                    Some(("lines", name)) => out.push_str(&facts.strings(name)?.join("\n")),
                    Some(("items", name)) => out.push_str(&items(&facts.strings(name)?)),
                    Some(("short", name)) => {
                        let t = facts.text(name)?;
                        out.push_str(t.rsplit("::").next().unwrap_or_default());
                    }
                    Some(("symbol", name)) => {
                        out.push_str(&crate::format::r_symbol(&facts.text(name)?));
                    }
                    Some((filter, _)) => {
                        return Err(fail(format!(
                            "no placeholder `{filter}` in `{}`",
                            facts.key
                        )));
                    }
                    None => out.push_str(&facts.text(p)?),
                }
                rest = &after[c + 1..];
            }
            None => {
                out.push('{');
                rest = after;
            }
        }
    }
    out.push_str(rest);
    Ok(out)
}

/// Strings each in backticks, separated by `", "`, as R's `paste0("`", x, "`",
/// collapse = ", ")` writes them: a pair of backticks for none.
fn in_backticks(x: &[String]) -> String {
    if x.is_empty() {
        return "``".to_string();
    }
    x.iter()
        .map(|s| format!("`{s}`"))
        .collect::<Vec<_>>()
        .join(", ")
}

/// Strings one per line after `"- "`, as R's `paste0("- ", x, collapse = "\n")`
/// writes them.
fn items(x: &[String]) -> String {
    if x.is_empty() {
        return "- ".to_string();
    }
    x.iter()
        .map(|s| format!("- {s}"))
        .collect::<Vec<_>>()
        .join("\n")
}

/// The message of a declaration's problems, one line per problem: its
/// message, its code and path, and the R expression at the path where it is in
/// a rule. A name that is not a field may be an R variable, whose value
/// `val()` reads, and its line says so. Facts: `qname`; `messages`, `codes`,
/// and `paths` of the problems; `wheres`, the R expression of each, or `""`.
fn declaration_failed(f: &Facts) -> Result<String> {
    let messages = f.strings("messages")?;
    let codes = f.strings("codes")?;
    let paths = f.strings("paths")?;
    let wheres = f.strings("wheres")?;
    let lines: Vec<String> = messages
        .iter()
        .enumerate()
        .map(|(i, m)| {
            let code = codes.get(i).map_or("", String::as_str);
            let path = paths.get(i).map_or("", String::as_str);
            let mut line = format!("- {m}");
            if code == "rule_field"
                && let Some(name) = variable_name(m)
            {
                line.push_str(&format!(
                    "; if `{name}` is an R variable, write `val({name})`"
                ));
            }
            line.push_str(&format!(" [{code}"));
            if !path.is_empty() {
                line.push_str(&format!(" at {path}"));
            }
            line.push(']');
            if let Some(w) = wheres.get(i).filter(|w| !w.is_empty()) {
                line.push_str(&format!("\n  in `{w}`"));
            }
            line
        })
        .collect();
    Ok(format!(
        "Declaration of `{}` failed:\n{}",
        f.text("qname")?,
        lines.join("\n")
    ))
}

/// The name of a problem that a name is not a field in scope or not a column
/// of the table: the message starts with the name in backticks, a letter and
/// then letters, digits, underscores, and dots.
fn variable_name(message: &str) -> Option<&str> {
    let rest = message.strip_prefix('`')?;
    let end = rest.find('`')?;
    let name = &rest[..end];
    let mut chars = name.chars();
    let valid = chars.next().is_some_and(|c| c.is_ascii_alphabetic())
        && chars.all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '.');
    let after = &rest[end + 1..];
    (valid
        && (after.starts_with(" is not a field in scope")
            || after.starts_with(" is not a column of the table")))
    .then_some(name)
}

/// The messages whose words depend on their facts beyond a template.
fn wording(key: &str, f: &Facts) -> Result<Option<String>> {
    Ok(Some(match key {
        // Warnings, which R raises with `r8_warn()`.
        "warn_package_leaves_stale" => {
            let pkg = f.text("pkg")?;
            let stale = f.strings("stale")?;
            let owners = f.strings("owners")?;
            let listed: Vec<String> = stale
                .iter()
                .enumerate()
                .map(|(i, s)| match owners.get(i).filter(|o| !o.is_empty()) {
                    Some(o) => format!("`{s}` (package '{o}')"),
                    None => format!("`{s}` (the console)"),
                })
                .collect();
            let one = stale.len() == 1;
            format!(
                "Package '{pkg}' leaves {} stale: {} an earlier declaration of a type of '{pkg}'. Load or reinstall the package that declares {} again.",
                listed.join(", "),
                if one { "it extends" } else { "each extends" },
                if one { "it" } else { "each" }
            )
        }
        "warn_compiled_against" => {
            let pkg = f.text("pkg")?;
            let types = f.strings("types")?;
            let owners = f.strings("owners")?;
            let versions = f.strings("owner_versions")?;
            let change_types = f.strings("change_types")?;
            let changes = f.strings("changes")?;
            let lines: Vec<String> = types
                .iter()
                .enumerate()
                .map(|(i, t)| {
                    let of: Vec<String> = change_types
                        .iter()
                        .zip(&changes)
                        .filter(|(c, _)| *c == t)
                        .map(|(_, m)| m.clone())
                        .collect();
                    let owner = match owners.get(i).filter(|o| !o.is_empty()) {
                        Some(o) => {
                            format!("'{o}' {}", versions.get(i).cloned().unwrap_or_default())
                        }
                        None => "another package".to_string(),
                    };
                    format!("`{t}` of {owner}\n{}", items(&of))
                })
                .collect();
            let mut named: Vec<&String> = Vec::new();
            for o in owners.iter().filter(|o| !o.is_empty()) {
                if !named.contains(&o) {
                    named.push(o);
                }
            }
            let named: Vec<String> = named.iter().map(|o| format!("'{o}'")).collect();
            format!(
                "Package '{pkg}' {} was compiled against another declaration of {}\nIts compiled methods that read {} raise an error. Install versions of '{pkg}' and of {} that were built for each other.",
                f.text("version")?,
                lines.join("\n"),
                if types.len() == 1 {
                    "a value of it"
                } else {
                    "a value of these types"
                },
                if named.is_empty() {
                    "''".to_string()
                } else {
                    named.join(" and ")
                }
            )
        }
        // A refusal of the binding as a sentence.
        "impl_target_for_several" => impl_targets_text(
            "`target` is the type of a trait of one dispatched argument",
            f,
        )?,
        "impl_targets_invalid" => impl_targets_text("`targets` is a named list of types", f)?,
        "impl_targets_for_one" => {
            let lead = format!(
                "`targets` names the types of several dispatched arguments; `{}` dispatches on `{}` alone",
                f.text("name")?,
                f.text("dispatch")?
            );
            impl_target_text(&lead, f)?
        }
        "impl_target_invalid" => impl_target_text("`target` is one R8 type object or a class", f)?,
        "update_refused" => format!("Cannot update the value: {}.", f.text("message")?),
        // The field types of a class are the core's table
        // (`FIELD_TYPE_CLASSES`); spec: R8/class-system#host-classes.
        "dispatched_position_field_type" => {
            let class = f.text("class")?;
            let write = rtemis_r8::ir::dispatch::field_type_class("r", &class)
                .map_or("its field type", |c| c.position);
            format!(
                "A dispatched position names the objects of `{class}` by their field type: {write}."
            )
        }
        // A kind of a vector at a dispatched position is `type_vec()` of its
        // element; spec: R8/class-system#host-classes.
        "dispatched_position_scalar" => format!(
            "A dispatched position names the kind of an R object, which holds one value as a vector of one, so a scalar type names no position: write {}.",
            f.text("write")?
        ),
        "codec_missing" => format!(
            "`{}` is a Rust-stored type, whose values the codec in a package's compiled exports builds; no codec of it is registered.{}",
            f.text("qname")?,
            f.optional_text("package")?
                .map(|p| format!(" Loading '{p}' registers it (its .onLoad() calls r8register())."))
                .unwrap_or_default()
        ),
        "method_formals" => format!(
            "The method of `{}{}{}).",
            f.text("label")?,
            if f.flag("dots")? {
                "` takes the generic's parameters first, `...` included, and may add named ones: function("
            } else {
                "` takes exactly the generic's parameters: function("
            },
            f.strings("formals")?.join(", ")
        ),
        "method_return_type" => format!(
            "A method's return type fits the one its R8 generic declares; {}",
            if f.flag("converter")? {
                "a conversion returns a value of the converter's target."
            } else {
                "this generic declares none."
            }
        ),
        "method_other_system" => {
            let package = f.optional_text("package")?;
            format!(
                "A method on a class of another class system is declared for an R8 generic or trait; a method of `{}{}{}` for a class R8 did not declare belongs to the package of the generic or of the class.",
                package.clone().unwrap_or_default(),
                if package.is_some() { "::" } else { "" },
                f.optional_text("name")?
                    .unwrap_or_else(|| "this generic".to_string())
            )
        }
        "method_default" => {
            let (p, default) = (f.text("param")?, f.text("default")?);
            format!(
                "The method of `{}` gives `{p}` a default, which belongs to the generic: {} in its params() [method_default].",
                f.text("label")?,
                if f.flag("typed")? {
                    format!("`default = {default}` in the type of `{p}`")
                } else {
                    format!("`{p} = {default}`")
                }
            )
        }
        "method_verbosity" => format!(
            "The method of `{}` adds a parameter `verbosity`, which governs R8's messages of a call and which its generic does not declare: `verbosity = arg(type_integer(min = 0L, whole_doubles = TRUE), 1L)` in the generic's params() [method_verbosity].",
            f.text("label")?
        ),
        "method_name_reserved" => format!(
            "The method name `{}` is reserved for R8{}.",
            f.text("reserved")?,
            f.optional_text("how")?
                .map(|h| format!("; a type defines it with {h}"))
                .unwrap_or_default()
        ),
        "s3_method_typed" => {
            let method = f.text("method")?;
            format!(
                "Method `{method}` is an S3 method of `{}::{method}`, whose own arguments and whose methods' own defaults apply; {} [s3_method_typed].",
                f.text("package")?,
                match f.optional_text("param")? {
                    None => "it declares no return type".to_string(),
                    Some(p) => format!(
                        "its parameter `{p}` takes no {}",
                        if f.flag("typed")? { "type" } else { "default" }
                    ),
                }
            )
        }
        "from_reserved" => {
            let source = f.text("source")?;
            let ty = f.text("type_name")?;
            format!(
                "`{source}` extends `{ty}`, so r8convert() upcasts it; an impl of From({}) for `{ty}` is reserved.",
                source.rsplit("::").next().unwrap_or_default()
            )
        }
        "host_method_exists" => {
            let (class, m) = (f.text("class_name")?, f.text("method")?);
            format!(
                "`{class}` has a method of `{m}`{}; the impl of `{}` for `{class}` omits `{m}` and takes that method, since registering another would replace it for every caller [host_method_exists].",
                f.optional_text("package")?
                    .map(|p| format!(" in '{p}'"))
                    .unwrap_or_default(),
                f.text("trait_name")?
            )
        }
        "impl_argument_twice" => format!(
            "`{}` dispatches on {}; each is named at most once.",
            f.text("label")?,
            in_backticks(&f.strings("dispatch")?)
        ),
        "impl_argument_not_dispatched" => format!(
            "`{}` dispatches on {}; `{}` is not one of them.",
            f.text("label")?,
            in_backticks(&f.strings("dispatch")?),
            f.strings("bad")?.join("`, `")
        ),
        "dispatch_ambiguous" => {
            let types: Vec<String> = f
                .strings_na("types")?
                .into_iter()
                .map(|t| t.unwrap_or_else(|| "a value of no R8 type".to_string()))
                .collect();
            let above = f.flag("above")?;
            format!(
                "The call of `{}` (method `{}`) on ({}) is ambiguous{}: the impls for ({}) and for ({}) are each more specific in one position; {} [dispatch_ambiguous].",
                f.text("trait_name")?,
                f.text("method")?,
                types.join(", "),
                if above { " after the running impl" } else { "" },
                f.strings("tuple")?.join(", "),
                f.strings("other")?.join(", "),
                if above {
                    "name the impl to continue to, as r8next_impl(Type, ...)".to_string()
                } else {
                    format!("implement it for ({})", f.strings("meet")?.join(", "))
                }
            )
        }
        "calcs_calc" => {
            let inner = f.text("inner")?;
            format!(
                "Argument {} of calcs(), `{}`, is a call of calc(); calcs() makes each entry a calc() itself: {}.",
                f.text("i")?,
                f.text("text")?,
                if inner.is_empty() {
                    "write the expression alone".to_string()
                } else {
                    format!("write `{inner}`")
                }
            )
        }
        "calc_after_aggregates" => {
            let name = f.text("name")?;
            if name.is_empty() {
                "A calc() follows the list `aggregates`: move it inside the list, as list(calc(n()), calc(mean(sbp))) or calcs(n(), mean(sbp)).".to_string()
            } else {
                format!(
                    "`{name} = calc(...)` follows the list `aggregates`: move `{name}` inside the list, as calcs(..., {name} = ...)."
                )
            }
        }
        "storage_differs" => format!(
            "`{}` and its parent `{}` are both Rust-stored or both R-stored; set `storage = \"{}\"`.",
            f.text("name")?,
            f.text("parent")?,
            if f.flag("parent_rust")? { "rust" } else { "r" }
        ),
        "declaration_failed" => declaration_failed(f)?,
        "impl_signatures_differ" => format!(
            "The compiled impls of package '{}' do not have the signatures that their traits declare:\n{}\nThe Rust method or the declaration of its trait changes.",
            f.text("pkg")?,
            signature_lines(f)?.join("\n")
        ),
        "params_argument_unnamed" => {
            let expr = f.text("expr")?;
            format!(
                "Argument {} of params(), `{expr}`, has no name; a parameter with a type or a default is named, such as {}.",
                f.text("i")?,
                if f.flag("typed")? {
                    format!("n = {expr}")
                } else {
                    "n = length(x)".to_string()
                }
            )
        }
        "return_type_invalid" => format!(
            "A return type is a field type, such as type_double(), type_subtype(), type_dyn(), or host_class(), an R8 type{}.",
            if f.flag("self")? {
                ", or \"Self\", the type of the first dispatched argument"
            } else {
                ""
            }
        ),
        "params_invalid" => {
            let names = f.strings("names")?;
            format!(
                "{}() takes its parameters as params(){}.",
                f.text("fn")?,
                if names.is_empty() {
                    ", such as params(x, n = arg(type_integer()))".to_string()
                } else {
                    let shown: Vec<String> = names
                        .iter()
                        .map(|n| {
                            if n == "..." {
                                "\"...\"".to_string()
                            } else {
                                n.clone()
                            }
                        })
                        .collect();
                    format!(": params({})", shown.join(", "))
                }
            )
        }
        "package_declarations_disagree" => {
            let (m, c, n, p) = (
                f.strings("messages")?,
                f.strings("codes")?,
                f.strings("namespaces")?,
                f.strings("paths")?,
            );
            let at = |v: &Vec<String>, i: usize| v.get(i).cloned().unwrap_or_default();
            let lines: Vec<String> = (0..m.len())
                .map(|i| format!("- {} [{} at {}:{}]", m[i], at(&c, i), at(&n, i), at(&p, i)))
                .collect();
            format!(
                "The declarations of package '{}' do not agree:\n{}",
                f.text("pkg")?,
                lines.join("\n")
            )
        }
        "impl_trait_unregistered" => {
            let namespace = f.text("namespace")?;
            let why = match (f.optional_text("owner")?, f.optional_text("provider")?) {
                (Some(owner), _) => format!(
                    "package '{owner}' {} is loaded and declares no such trait.",
                    f.text("version")?
                ),
                (None, Some(provider)) => format!(
                    "package '{provider}' declares the namespace `{namespace}` and is not loaded. Import from it in NAMESPACE, so that it loads first: {}.",
                    if f.flag("by_name")? {
                        let name = f.text("name")?;
                        let bare = name.rsplit("::").next().unwrap_or_default().to_string();
                        format!("importFrom({provider}, {bare})")
                    } else {
                        format!("import({provider})")
                    }
                ),
                (None, None) => {
                    format!("no installed package declares the namespace `{namespace}`.")
                }
            };
            format!(
                "{}{}`, which is not registered: {why}",
                f.optional_text("pkg")?
                    .map(|p| format!("Package '{p}' implements `"))
                    .unwrap_or_else(|| "An impl of `".to_string()),
                f.text("name")?
            )
        }
        "declarations_differ_exports" => format!(
            "The R8 declarations of package '{}' do not match its compiled exports:\n{}{}",
            f.text("pkg")?,
            items(&f.strings("problems")?),
            if f.flag("regenerate")? {
                "\nR8::r8document_rust() regenerates R/r8-types.R from the declarations in Rust."
            } else {
                ""
            }
        ),
        "next_impl_missing" => format!(
            "The impl of `{}` (method `{}`) for ({}) has no next impl: no impl after `{}` applies.",
            f.text("trait_name")?,
            f.text("method")?,
            f.strings("types")?.join(", "),
            f.optional_text("after")?
                .map(|a| a.replace(',', ", "))
                .unwrap_or_else(|| "the trait's default implementation".to_string())
        ),
        "converter_source_invalid" => format!(
            "A converter's method is declared for the class of `x`: an R8 type object, a class name, host_class(), or an S4 class object, such as implement(as_{}, \"character\") <- function(x) ...",
            f.text("name")?
                .rsplit("::")
                .next()
                .unwrap_or_default()
                .to_lowercase()
        ),
        "function_unregistered" => format!(
            "`{}()` is not registered{}.",
            f.text("key_text")?,
            if f.flag("loaded")? {
                format!(
                    ", and `{}` is loaded: its `.onLoad()` registers its declarations with R8::r8register()",
                    f.text("pkg")?
                )
            } else {
                "; load the package that declares it".to_string()
            }
        ),
        "trait_unregistered" => {
            let key = f.text("key_text")?;
            format!(
                "`{}`); load the package that declares it.",
                key.replacen('|', "` is not a registered trait (method `", 1)
            )
        }
        "compiled_error" => format!(
            "{}{} [{}]",
            if f.flag("panic")? {
                "the compiled code panicked, which is a defect of its package: "
            } else {
                ""
            },
            f.text("message")?,
            f.text("code")?
        ),
        "rust_body_unregistered" => format!(
            "The body of `{}()` is in Rust, and {}.",
            f.text("key_text")?,
            match f.optional_text("pkg")? {
                Some(p) => format!("package '{p}' has not registered it; load the package again"),
                None => {
                    "no loaded package registers it; load the package that declares it".to_string()
                }
            }
        ),
        "namespace_owned" => format!(
            "The R8 namespace `{}` belongs to the package '{}'{}. Declare into another namespace (`Config/R8/namespace` or the option `r8.namespace`).",
            f.text("namespace")?,
            f.text("owner")?,
            f.optional_text("package")?
                .map(|p| format!("; package '{p}' declares into it"))
                .unwrap_or_default()
        ),
        _ => return Ok(None),
    }))
}

/// The codes of the binding's refusals that the binding words, which R raises
/// with `problem_abort()` (`crate::declare::r8_copied_parts_problem()`).
const BINDING_WORDED: [&str; 4] = [
    "copy_source_kind",
    "copy_omits_rules",
    "copy_omits_open",
    "column_declared_twice",
];

/// Whether the core or the binding words the message `key`, which R raises
/// with `problem_abort()` and passes as the fact `message`: a code of
/// `rtemis_r8::ir::build::BuildError` worded as text, or a code of
/// [`BINDING_WORDED`].
fn worded_in_rust(key: &str) -> bool {
    BINDING_WORDED.contains(&key)
        || (rtemis_r8::ir::build::BuildError::CODES.contains(&key)
            && rtemis_r8::diagnostic::catalog::by_key(key).is_some())
}

/// The template of the message `key`.
fn template(key: &str) -> Option<&'static str> {
    if worded_in_rust(key) {
        return Some("{message}");
    }
    Some(match key {
        "table_type_name_missing" => {
            "The first argument of new_table_type() is the type name, such as \"Vitals\". A table type without a name is type_table(columns = list(...))."
        }
        "type_name_invalid" => {
            "A type name is an R8 name, such as \"{example}\"{why_not_name:name}."
        }
        "declaration_changed" => "{what} was {message} [declaration_changed].",
        "method_not_function" => "The method of `{label}` is a function.",
        "method_param_typed" => {
            "The method of `{label}` declares `{a}` with arg(); a parameter's type belongs to the generic or trait method, in params()."
        }
        "generic_name_invalid" => {
            "A generic's name follows the rule of trait names in new_trait(): a letter, then letters, digits, or underscores, such as \"describe\", or such a name followed by `<-` for a replacement generic{why_not_name:base}."
        }
        "replacement_generic_params" => {
            "A replacement generic takes the value it replaces in and the replacement, the last parameter `value`: generic(\"{name}\", params(x, value))."
        }
        "generic_name_reserved" => "`{name}` is reserved for R8 and its standard traits.",
        "info_print_implemented" => {
            "implement(print, {type_label}) implements R8's `Print` trait: print() calls this function and returns its argument invisibly. format() and the `Display` trait keep their own text; implement(format, {type_label}) sets it."
        }
        "warn_text_roles_dropped" => {
            "The text of an `r8_text` object differs from its plain copy; its roles are dropped."
        }
        "generic_name_taken" => {
            "`{name}` is a function of '{package}'; name the generic otherwise."
        }
        "generic_trait_taken" => {
            "The generics `{method}` and `{other}` share the trait `{qname}`: the trait of a replacement generic `f<-` is `with_f`; name the generic otherwise."
        }
        "implement_generic_invalid" => {
            "implement() takes a generic, written as its name: implement(describe, {type_label}) <- function(x) ..."
        }
        "implement_generic_refused" => "implement() does not declare this method: {reason}.",
        "implement_generic_s4" => {
            "`{fact}` is an S4 generic; implement() declares methods of S3 generics and of R8 generics."
        }
        "implement_generic_convert" => {
            "A conversion is a method of the target's converter: as_target <- r8converter(Target), then implement(as_target, {type_label}) <- function(x) ... declares the conversion from {type_label} to Target, as impl(From(source), Target, ...) does."
        }
        "implement_follows_dim" => {
            "nrow() and ncol() follow dim(); implement(dim, {type_label}) <- function(x) ... defines them."
        }
        "implement_not_generic" => {
            "This function is not a generic; declare one with generic(), such as describe <- generic(\"describe\", params(x))."
        }
        "converter_source_count" => {
            "A converter's method is declared for one source: implement(as_target, Source) <- function(x) ..."
        }
        "implement_type_invalid" => {
            "`type` is an R8 type object or a class: a string such as \"data.frame\", host_class(), or an S4 class object."
        }
        "s3_method_types" => {
            "A method of this generic is declared for one R8 type; several types, or a type by name, are given to an R8 generic that dispatches on several arguments."
        }
        "s3_method_orphan" => {
            "A method of `{package}::{name}` for `{type_name}` is declared in the namespace of the type (Rust's orphan rule); this code is in `{namespace}`."
        }
        "r8method_generic_invalid" => {
            "r8method() takes a generic, without an argument name, then the types of one of its methods: r8method(describe, GBM)."
        }
        "base_masked" => {
            "`{n}` is masked where the generic `{method}` is declared; a generic calls base R's `{n}`, so the function that masks it takes another name [base_masked]."
        }
        "type_stale_declaration" => {
            "`{type}` was declared against an earlier declaration of `{parent}`; declare `{type}` again, or reload or reinstall the package that declares it [type_stale]."
        }
        "trait_name_invalid" => "A trait name is an R8 name, such as \"Fit\"{why_not_name:name}.",
        "trait_name_taken" => {
            "`{namespace}::{name}` is the trait of the replacement generic `{held_method}`; name the trait otherwise."
        }
        "trait_methods_unnamed" => "A trait has named methods: name = trait_method(...).",
        "method_not_trait_method" => "Method `{m}` is a trait_method() call.",
        "method_name_taken" => {
            "`{m}` is a function of '{package}' that is not a generic; name the method otherwise, such as `{m}_of`."
        }
        "s3_method_dispatch" => {
            "Method `{m}` is an S3 method of `{package}::{m}`, which dispatches on its first argument only."
        }
        "unknown_trait_method" => "`{name}` is not a method of `{fact}`.",
        "impl_method_without_return" => {
            "impl_method() gives a method its own return type; a method without one is the function itself."
        }
        "impl_method_missing" => {
            "The impl of `{name}` for `{type_name}` defines `{m}`, which has no default."
        }
        "host_class_s4_unknown" => {
            "'{package}' defines no S4 class `{x_class}`; an S3 class is named as a string, \"{x_class}\"."
        }
        "host_method_s4" => {
            "`{m}` of `{name}` is an S4 generic; impls of S4 generics on host classes are not declared by R8."
        }
        "dispatch_name_reserved" => {
            "`{label}` dispatches on `{reserved}`, which names an argument of implement(); name the parameter otherwise."
        }
        "dispatch_invalid" => {
            "`dispatch` names the arguments of `{label}` it dispatches on, distinct names such as c(\"x\", \"y\")."
        }
        "dispatch_count" => "`{label}` dispatches on at most {max_dispatch} arguments.",
        "replacement_generic_dispatch" => {
            "The replacement generic `{label}` dispatches on its first argument only."
        }
        "host_class_class_invalid" => "`class` is a class name, a string such as \"data.frame\".",
        "host_class_package_invalid" => {
            "`package` is a package name, or \"\" for an S3 class of no package."
        }
        "host_class_qualified" => {
            "`{x_class}` is written as an R8 type's qualified name; a position or source names an R8 type by its type object, and a class name has no `::`. An S7 class is host_class(\"{parts}\", package = \"{parts_2}\", system = \"s7\"), or its class object."
        }
        "host_class_any" => {
            "A position that matches any value is left out of the impl, as implement(f, y = B) for a method that specializes `y` only."
        }
        "host_class_r8_value" => {
            "A host class names a class of another class system; an R8 value matches the positions of its type and its ancestors."
        }
        "host_class_s4_package_missing" => {
            "An S4 class names its package: host_class(\"{x_class}\", package = \"pkg\", system = \"s4\")."
        }
        "host_class_implicit_system" => {
            "`{x_class}` is an implicit class: host_class(\"{x_class}\", system = \"implicit\"), or the string \"{x_class}\"."
        }
        "host_class_implicit_package" => {
            "An implicit class belongs to no package; host_class(\"{x_class}\") names it."
        }
        "host_class_s7_invalid" => {
            "An S7 type is a class of S7::new_class(); a union, a base class such as class_double, and a class of new_S3_class() are no S7 classes."
        }
        "host_class_s4_old_class" => {
            "`{fact}` is an S3 class registered with S4; name it as a string, \"{fact}\"."
        }
        "dispatched_position_null" => {
            "A dispatched position names an R8 type object or a class; the class of NULL is written as the string \"NULL\"."
        }
        "dispatched_position_constrained" => {
            "A dispatched position names a field type of a base kind, without constraints: type_vec() of a scalar type, type_matrix(), type_array(), type_vec(type_factor_open()), type_vec(type_date()), type_vec(type_civil_datetime()), or type_vec(type_posixct_open())."
        }
        "dispatched_position_invalid" => {
            "A dispatched position names an R8 type object or a class: a string such as \"data.frame\", host_class(), or an S4 class object."
        }
        "object_altered_dispatch" => {
            "An argument of the call of `{trait_name}` (method `{method}`) has the class of an R8 value and is not one: it is a list, as `dput()`, copied attributes, and a write of its elements in C code give. Construct the value with its type."
        }
        "rule_invariant_string" => {
            "A rule's first argument is its invariant, an R expression; the ID and the description are named: rule(lo < hi, description = \"lo is below hi.\", id = \"LO_HI\")."
        }
        "rule_calls_typed_function" => {
            "`{text}`: `{qname}()` is a typed function, which a rule does not call; an expression of calc() in r8set(), r8summarize(), or r8map() calls it."
        }
        "calc_calls_dots_function" => {
            "`{text}`: `{qname}()` takes `...`; an expression of calc() calls a function of named parameters."
        }
        "unknown_each_argument" => {
            "`{name} = ` names no argument of each(): each() takes the names of columns unnamed, as each(\"alpha\", \"beta\"), and the arguments `base_type`, `starts_with`, `ends_with`, `matches`, and `exclude`."
        }
        "calcs_none" => "calcs() takes one or more expressions, such as calcs(n = n(), mean(sbp)).",
        "calcs_empty" => "Argument {i} of calcs() is empty; remove the comma that leaves it.",
        "calcs_splice" => {
            "`{text}`: calcs() takes expressions and splices no list; join lists of calc() values with c(), as c(calcs(n = n()), entries)."
        }
        "calcs_stored" => {
            "`{text}`: `{name}` is a calc() value, and calcs() takes expressions; join it with c(), as c(calcs(n = n()), list({name}))."
        }
        "calcs_option" => {
            "calcs() takes no option `{name}`: `{name} = {text}` is an entry named `{name}`, and its expression does not compile. An entry with `{name}` is a calc() joined with c(), as c(calcs(n = n()), list(calc(mean(each(xs)), {name} = {text})))."
        }
        "aggregates_not_list" => {
            "`aggregates` is a list of calc() values, and it received one calc(): write list(calc({text})) or calcs({text})."
        }
        "by_in_aggregates" => {
            "`by` is inside the list `aggregates`: close the list before it, and give `by = {text}` to {fn}() as an argument of its own."
        }
        "types_without_vector" => {
            "`types` names `{name}`, which is not a vector of `values`: `types` states the type of a vector that replaces a column, and calc(type = ) the type of a calc() entry."
        }
        "values_unnamed" => {
            "Entry {i} of `values` is a vector without a name: a vector is named by its column, as list(flag = flags), and a calc() entry by its expression."
        }
        "val_arguments" => "`{text}`: val() takes one unnamed argument.",
        "val_nested" => "`{text}`: val() does not nest.",
        "val_not_constant" => {
            "`{text}` is not a constant of a rule: one non-NA logical, integer, finite double, string, date, or date-time, or a vector of them on the right side of %in%."
        }
        "elementwise_condition_missing" => {
            "`{fn}()` in a rule takes a vector and a condition on each of its elements, `.x`: write `{form}`."
        }
        "members_not_list" => "`{what}` of {owner} is a named list.",
        "members_unnamed" => "Every member of `{what}` of {owner} is named: list(name = ...).",
        "extends_invalid" => {
            "`extends` of `{name}` is an R8 struct type, such as `extends = Range`."
        }
        "defaults_without_extends" => {
            "`defaults` of `{name}` changes inherited fields; set `extends =`, or give the defaults in `fields`."
        }
        "variants_unnamed" => "An enum has named variants: Name = variant(...).",
        "arg_outside_params" => {
            "arg() declares a parameter in params(), such as params(x, n = arg(type_integer(min = 0L)))."
        }
        "params_empty" => {
            "params() declares at least one parameter, the value dispatched on: params(x)."
        }
        "params_first_not_name" => {
            "The first parameter is the value dispatched on, a name; \"*\" and \"...\" follow it."
        }
        "params_boundary_twice" => {
            "params() takes \"*\" once: the parameters after it take their arguments by name alone."
        }
        "params_boundary_both" => {
            "params() takes \"*\" or \"...\" before the parameters that take their arguments by name alone: \"...\" where each method adds arguments of its own, and \"*\" otherwise."
        }
        "params_boundary_last" => {
            "\"*\" precedes the parameters that take their arguments by name alone, and none follows it: params(x, \"*\", verbosity = arg(type_integer(min = 0L, whole_doubles = TRUE), 1L))."
        }
        "param_declared_twice" => "Parameter `{nms}` is declared twice.",
        "params_dots_typed" => {
            "`...` takes no type and no default; params() takes it as the string \"...\"."
        }
        "param_name_reserved_prefix" => {
            "`{given}` is reserved: the names that begin with `.r8_` are those of R8 in a generic's frame."
        }
        "param_name_invalid" => "`{given}` is not a parameter's name, a syntactic R name.",
        "param_name_reserved" => {
            "`{given}` is reserved: the body of a typed generic or function calls `{given}()` before its own code, and a parameter of that name would take its place."
        }
        "params_argument_empty" => "Argument {i} of params() is empty.",
        "params_dots_bare" => "params() takes `...` as the string \"...\".",
        "param_name_quoted" => {
            "params() takes a parameter's name bare, params({e}), and \"...\" as a string."
        }
        "dyn_of_invalid" => {
            "type_dyn() takes a trait object, such as type_dyn(Planar), or a generic of one dispatched argument."
        }
        "subtype_of_trait" => {
            "type_subtype() takes a struct type object; any implementor of a trait is type_dyn() of the trait."
        }
        "subtype_of_invalid" => {
            "type_subtype() takes a struct type object, such as type_subtype(Interval)."
        }
        "of_with_arguments" => {
            "{fn}(of = ) takes its columns from the struct and no other argument."
        }
        "type_table_named" => {
            "type_table() declares a table type without a name; one with a name is new_table_type(\"{first}\", columns = list(...))."
        }
        "table_fields_unnamed" => {
            "Every field of a table is named: name = type_double() or name = field(...)."
        }
        "package_loaded" => {
            "r8document_rust() runs in an R session without '{pkg}' loaded: Rscript -e \"R8::r8document_rust()\"."
        }
        "shared_object_missing" => {
            "The shared object {so} of '{pkg}' is compiled first: pkgbuild::compile_dll()."
        }
        "exports_unregistered" => {
            "Package '{pkg}' registers no R8 exports (R_RegisterCCallable(\"{pkg}\", \"r8_exports\", ...))."
        }
        "generated_file_stale" => {
            "{file} differs from the declarations in the compiled exports of '{pkg}'; R8::r8document_rust() regenerates it."
        }
        "namespace_not_imported" => {
            "`{q}` belongs to the namespace `{ns}`, which no package of the Imports of the package's DESCRIPTION owns; the package that declares it is listed in Imports."
        }
        "import_object_missing" => {
            "Package '{owner}' owns the namespace `{ns}` and exports no type or trait object of `{q}`."
        }
        "variant_struct_foreign" => {
            "The variant `{name}` of `{qname}` holds `{of}`, a struct of another namespace; a newtype variant holds a struct of its enum's namespace."
        }
        "field_type_not_renderable" => "The field type `{kind}` has no R declaration call.",
        "function_name_invalid" => {
            "A function's name is an R8 name, such as \"clip\"{why_not_name:name}."
        }
        "typed_invalid" => "`typed` is \"mixed\" or \"strict\".",
        "description_invalid" => "`description` is one string.",
        "rust_body_outside_package" => {
            "A function whose body is rust() is declared in a package, whose Rust code holds the body; `{qname}()` is declared outside a package."
        }
        "rust_outside_function" => {
            "rust() is the body of a function given to new_function() in a package, whose Rust code holds the function's body; called by itself, it computes nothing."
        }
        "rust_body_partial" => {
            "rust() is the whole body of a function whose body is in Rust, such as function(x = arg(type_double())) rust(); R code around a Rust body is a function of its own that calls the function whose body is rust()."
        }
        "function_package_load_failed" => {
            "`{key_text}()` is not registered, and its package `{pkg}` does not load: {condition}"
        }
        "register_outside_onload" => "r8register() is called from a package's .onLoad().",
        "compiled_impl_trait_unregistered" => {
            "The trait `{trait_name}` of a compiled impl is not registered."
        }
        "next_impl_outside_impl" => {
            "r8next_impl() is called from the body of an impl that R8 registers: a method declared with implement() or impl()."
        }
        "next_impl_of_from" => {
            "A From impl has no next impl; convert the value of an ancestor explicitly, as r8convert(r8upcast(x, Parent), Target)."
        }
        "next_impl_not_descendant" => {
            "r8next_impl() continues the impl for `{after}` on a value of `{type}`, which is neither `{after}` nor one of its descendants."
        }
        "path_not_file" => "`{file}` is not a file.",
        "checksum_missing" => {
            "`{file}` has no checksum: it is damaged at its end, or r8write_rds() did not write it. Restore it from a copy, or write it again; readRDS() reads a file of saveRDS() without a check."
        }
        "checksum_differs" => {
            "`{file}` is damaged: its content is not that of its checksum. Restore it from a copy, or write it again."
        }
        "comparison_types_differ" => "`{op}` compares two values of one type.",
        "operator_of_value" => {
            "`{op}` is not defined for R8 values; `==` and `!=` compare them, and a type that implements PartialOrd orders them."
        }
        "namespace_invalid" => {
            "Package '{pkg}' declares R8 types; its namespace `{ns}` is not an R8 name{why_not_name:ns}. Set `Config/R8/namespace` in its DESCRIPTION."
        }
        "namespace_option_invalid" => {
            "The option `r8.namespace` is not an R8 name: `{ns}`{why_not_name:ns}."
        }
        "param_described_twice" => {
            "{fact}:{fact_2}: parameter `{n}` has its description in its declaration, \"{descriptions}\", and in @param, \"{fact_3}\"; a described parameter takes no @param."
        }
        "generic_exists" => {
            "`{name}` is a generic of '{package}'; declare its method for a type with implement({symbol:name}, Type) <- function({list:formals}) ..."
        }
        "generic_trait_unregistered" => {
            "The trait `{trait_name}` of this generic is not registered; load its package."
        }
        "generic_method_missing" => "`{method}` has no method for ({list:positions}).",
        "s3_method_boundary" => {
            "Method `{method}` is an S3 method of `{package}::{method}`, whose `...` passes each entry to its methods: params() declares \"...\" in place of \"*\"."
        }
        "s3_method_formals" => {
            "Method `{method}` is an S3 method of `{package}::{method}`, so its arguments begin with ({list:formals})."
        }
        "impl_type_invalid" => {
            "`type` is an R8 type object or a class, or a list of them, one per dispatched argument of `{name}` ({list:dispatch})."
        }
        "unknown_impl_method" => "`{codes:unknown}` is not a method of `{name}`.",
        "unknown_dispatch_argument" => {
            "`{label}` dispatches on its named arguments ({list:args}); `{codes:unknown}` is not one."
        }
        "impl_without_type" => {
            "An impl of `{label}` names a type for at least one of its dispatched arguments ({list:dispatch})."
        }
        "impl_types_count" => {
            "`{label}` dispatches on {n_dispatch} arguments ({list:dispatch}); this impl names {n_types} types."
        }
        "host_class_not_implicit" => {
            "The implicit classes are {list:implicit}; `{class_name}` is not one."
        }
        "rule_expression_failed" => "`{text}`: {condition}",
        "argument_not_calc" => "`{arg}` takes an expression of calc(): {arg} = calc({expr}).",
        "members_named_twice" => "`{what}` of {owner} names `{codes:dup}` twice.",
        "param_default_is_type" => {
            "Parameter `{name}`: its default `{expr}` is a type; a type is given as {name} = arg({expr}), and a default that is a type as {name} = arg(default = {expr})."
        }
        "param_value_empty" => {
            "Parameter `{name}`: a parameter without a type or a default is its bare name, params({name})."
        }
        "param_arg_nested" => {
            "Parameter `{name}`: arg() stands alone as a parameter's declaration, not inside `{expr}`."
        }
        "param_arg_unmatched" => "Parameter `{name}`: {condition}",
        "param_arg_extra" => "Parameter `{name}`: `{expr}` follows the parameters of arg().",
        "unknown_arg_parameter" => "Parameter `{name}`: `{given}` is not a parameter of arg().",
        "param_evaluation_failed" => "Parameter `{name}`: {condition}",
        "param_arg_positional" => {
            "Parameter `{name}`: `{arg}` follows the type and the default, by name: {arg} = {expr}."
        }
        "param_default_calls_arg" => {
            "Parameter `{name}`: its default calls arg(), which declares a parameter."
        }
        "param_arg_empty" => {
            "Parameter `{name}`: arg() gives a type, a default, a description, or `columns_of`; a parameter without them is its bare name, params({name})."
        }
        "param_type_is_declaration" => {
            "Parameter `{name}`: `{expr}` declares a parameter; a type is type_double(), type_vec(), and so on."
        }
        "param_description_invalid" => {
            "Parameter `{name}`: its description is one string, such as description = \"The number of folds.\"."
        }
        "param_columns_of_invalid" => {
            "Parameter `{name}`: `columns_of` names another parameter by one string, such as columns_of = \"x\"."
        }
        "param_type_trait" => {
            "Parameter `{name}`: a value of any implementor of a trait is type_dyn() of the trait: arg(type_dyn({short:trait_name}))."
        }
        "param_type_invalid" => {
            "Parameter `{name}`: its type is a field type, such as type_double(), type_subtype(), type_dyn(), or host_class(), or an R8 type."
        }
        "default_mixes_kinds" => {
            "The default `{expr}` mixes {and:kinds} elements, which c() coerces; write every element of one kind."
        }
        "dyn_generic_dispatch" => {
            "type_dyn() of a generic holds a value with a method of it; `{method}` dispatches on {n} arguments, so no single value has one."
        }
        "dyn_of_struct" => {
            "type_dyn() takes a trait, as Rust's `dyn` does; a struct and the structs that extend it are type_subtype({short:name})."
        }
        "dyn_of_enum" => {
            "type_dyn() takes a trait object; `{name}` is an enum, a closed set of variants: use it as the field type."
        }
        "matrix_of_struct" => {
            "A matrix whose columns are a struct's fields is type_matrix(of = {short:name})."
        }
        "table_of_struct" => {
            "A table whose columns are a struct's fields is type_table(of = {short:name})."
        }
        "rendered_declarations_differ" => {
            "The rendered R declarations of `{codes:bad}` differ from the declarations in the compiled exports; R8 has no R rendering for some part of them."
        }
        "declarations_cycle" => "The declarations `{chain:path}` name each other in a cycle.",
        "members_not_renderable" => {
            "{what} declares `{codes:present}`, which the R declaration calls do not take."
        }
        "inherited_field_changed" => {
            "`{ns}::{name}` changes `{codes_and:changed}` of the inherited field `{field}`; an R declaration changes an inherited field's default only."
        }
        "function_signatures_differ" => {
            "The functions of package '{pkg}' whose bodies are in Rust do not match its compiled exports:\n{items:problems}\nThe Rust function or the declaration in R changes."
        }
        "impl_missing" => "`{trait_name}` has no impl for ({list:positions}).",
        "impl_does_not_apply" => {
            "The impl of `{trait_name}` for ({list:positions}) does not apply to `{arg}`, a value of `{type}`."
        }
        "from_impl_missing" => "`{target}` has no From impl for {quoted:sources}.",
        "unknown_item" => "`{name}` is not an item of `{type}`.",
        _ => return None,
    })
}

/// The message of an impl of a trait method that dispatches on several
/// arguments, given `target` or `targets` that is not a named list of types:
/// `lead`, then the call that names a type for each dispatched argument.
fn impl_targets_text(lead: &str, f: &Facts) -> Result<String> {
    let dispatch = f.strings("dispatch")?;
    let example: Vec<String> = dispatch
        .iter()
        .zip(["A", "B", "C"])
        .map(|(d, l)| format!("{d} = {l}"))
        .collect();
    let name = f.text("name")?;
    Ok(format!(
        "{lead}; `{name}` dispatches on `{}`: impl({}, targets = list({}), methods = ...) names a type for each dispatched argument that the impl specializes.",
        dispatch.join("` and `"),
        name.rsplit("::").next().unwrap_or_default(),
        example.join(", ")
    ))
}

/// The message of an impl of a trait method that dispatches on one argument,
/// given `targets` or a `target` that is not a type: `lead`, then the call that
/// implements it for one type.
fn impl_target_text(lead: &str, f: &Facts) -> Result<String> {
    Ok(format!(
        "{lead}: impl({}, target = Type, methods = ...) implements it for `Type`.",
        f.text("name")?.rsplit("::").next().unwrap_or_default()
    ))
}

/// The key whose wording a key of another kind of the same message reads: a
/// message whose call sites raise it as errors of several kinds has one key
/// for each kind (`rtemis_r8::diagnostic::catalog`).
fn wording_key(key: &str) -> &str {
    SPLITS
        .iter()
        .find(|(k, _)| *k == key)
        .map_or(key, |(_, w)| w)
}

/// The keys of a message of several kinds, each with the key whose wording it
/// reads.
const SPLITS: [(&str, &str); 3] = [
    ("type_stale_dispatch", "type_stale_declaration"),
    ("declaration_changed_dispatch", "declaration_changed"),
    ("compiled_panic", "compiled_error"),
];

/// The keys of a call of a generic that dispatch refuses, whose facts
/// `trait_name` and `method` name the generic.
const DISPATCH_FACTS: [&str; 2] = ["dispatch_ambiguous", "object_altered_dispatch"];

/// The qualified name of the function of a call's key: a typed function's
/// qualified name, or `ns::Trait|method` of a generic or a trait method, whose
/// function is `ns::method`.
fn key_function(key: &str) -> String {
    match key.split_once('|') {
        Some((trait_name, method)) => {
            let ns = trait_name.rsplit_once("::").map_or("", |(ns, _)| ns);
            format!("{ns}::{method}")
        }
        None => key.to_string(),
    }
}

/// The qualified name of the function that refused, where the facts of the
/// message `key` name it: the fact `function`, a qualified name or the key of
/// a call ([`key_function()`]), or the generic of R8 whose method it is
/// (`crate::exports::own_generic()`); or the trait and the method of a key of
/// [`DISPATCH_FACTS`]. Elsewhere `r8_raise()` names the function of the
/// user's call.
fn function_of(key: &str, f: &Facts) -> Result<Option<String>> {
    if let Some(q) = f.optional_text("function")? {
        // A method of one of R8's generics names the generic, which the user
        // calls.
        let name = key_function(&q);
        return Ok(Some(
            crate::exports::own_generic(&name).map_or(name, str::to_string),
        ));
    }
    let key = wording_key(key);
    if DISPATCH_FACTS.contains(&key)
        && let (Some(t), Some(m)) = (f.optional_text("trait_name")?, f.optional_text("method")?)
    {
        return Ok(Some(key_function(&format!("{t}|{m}"))));
    }
    Ok(None)
}

/// The text of the message `key` with the facts it names, as the dispatcher
/// words it.
fn message_text(key: &str, facts: &Facts) -> Result<String> {
    let key = wording_key(key);
    if let Some(text) = wording(key, facts)? {
        return Ok(text);
    }
    match template(key) {
        Some(t) => fill(t, facts),
        None => Err(fail(format!("no message `{key}`"))),
    }
}

/// The record of the message `key`: from its typed facts for a key of
/// `rtemis_r8::diagnostic::catalog::RECORD_KEYS`, and otherwise its text; with
/// the function that refused where the facts name it ([`function_of()`]).
fn record(key: &str, f: &Facts) -> Result<rtemis_r8::diagnostic::Diagnostic> {
    let d = record_without_function(key, f)?;
    Ok(d.with_function(function_of(key, f)?))
}

/// The lines of the compiled impls whose signatures differ from their traits'
/// declarations, one per impl: the member, its trait, and its target, from
/// the facts `members`, `ofs`, and `targets`; the differences, from the list
/// `messages`; and the parameters as R declares them, from `declared` (`NA`
/// where no signature is known).
fn signature_lines(f: &Facts) -> Result<Vec<String>> {
    let (members, ofs, targets) = (
        f.strings("members")?,
        f.strings("ofs")?,
        f.strings("targets")?,
    );
    let declared = f.strings_na("declared")?;
    let messages = f.get("messages")?;
    Ok(members
        .iter()
        .enumerate()
        .map(|(i, m)| {
            let said: Vec<String> =
                crate::rview::strings(unsafe { extendr_ffi::VECTOR_ELT(messages, i as isize) })
                    .into_iter()
                    .map(|s| s.map_or_else(|| "NA".to_string(), |s| s.into_owned()))
                    .collect();
            let mut line = format!("- `{m}` of `{}`", ofs.get(i).map_or("", String::as_str));
            if let Some(t) = targets.get(i).filter(|t| !t.is_empty()) {
                line.push_str(&format!(" for {t}"));
            }
            line.push_str(&format!(": {}.", said.join("; ")));
            if let Some(d) = declared.get(i).cloned().flatten() {
                line.push_str(&format!(" Its parameters are declared in R as {d}."));
            }
            line
        })
        .collect())
}

/// The record of a value's problems (`rtemis_r8::diagnostic::problems`): the
/// headline that counts them, a group for each subject and code with its lines
/// `Expected:` and `Received:`, the line of the rules not evaluated, and the
/// suggestions, each once: those of the groups, the hints of the inputs, the
/// closings that the problems decide ([`column_closing()`],
/// `message::flags_closing()`, and [`declaration_hint()`]), and the
/// suggestions of the site.
fn value_problems(key: &str, f: &Facts) -> Result<rtemis_r8::diagnostic::Diagnostic> {
    use rtemis_r8::diagnostic::problems::{
        Item, arguments_headline, detail, group, headline, of_result, options_headline,
        result_headline, suggestions,
    };
    use rtemis_r8::diagnostic::{Diagnostic, Suggestion, catalog};
    let entry = catalog::record_entry(key)
        .ok_or_else(|| fail(format!("the record `{key}` is not in the catalog")))?;
    let x = f.get("items")?;
    let column = |name: &str| -> Vec<Option<String>> {
        crate::rview::list_member(x, name)
            .map(|v| {
                crate::rview::strings(v)
                    .into_iter()
                    .map(|s| s.map(|s| s.into_owned()))
                    .collect()
            })
            .unwrap_or_default()
    };
    let flags = |name: &str| -> Vec<bool> {
        crate::rview::list_member(x, name)
            .map(|v| {
                (0..xlen(v))
                    .map(|i| crate::rview::int_elt(v, i) == 1)
                    .collect()
            })
            .unwrap_or_default()
    };
    let (subject, place, code) = (column("subject"), column("place"), column("code"));
    let (expected, mut received, nearest) =
        (column("expected"), column("received"), column("nearest"));
    let (row, rename, note) = (flags("row"), flags("rename"), column("note"));
    let element = flags("element");
    let (reads, paths, wheres) = (column("reads"), column("path"), column("where"));
    let fix = column("fix");
    // A problem of one of the value's rules carries the rule's position.
    let rule_index: Vec<Option<u64>> = crate::rview::list_member(x, "rule_index")
        .map(|v| {
            (0..xlen(v))
                .map(|i| {
                    crate::rview::number_elt(v, i)
                        .filter(|n| *n >= 0.0)
                        .map(|n| n as u64)
                })
                .collect()
        })
        .unwrap_or_default();
    // `options(r8.show_values = FALSE)` withholds the values that rules read.
    if f.flag("hide_values")? {
        for (r, c) in received.iter_mut().zip(&code) {
            if matches!(c.as_deref(), Some("rule_violation" | "rule_error")) {
                *r = None;
            }
        }
    }
    let at = |v: &[Option<String>], i: usize| v.get(i).cloned().flatten();
    let mut items: Vec<Item> = (0..code.len())
        .map(|i| Item {
            subject: at(&subject, i).unwrap_or_default(),
            place: at(&place, i),
            row: row.get(i).copied().unwrap_or(false),
            element: element.get(i).copied().unwrap_or(false),
            code: at(&code, i).unwrap_or_default(),
            expected: at(&expected, i).unwrap_or_default(),
            received: at(&received, i),
            nearest: at(&nearest, i),
            rename: rename.get(i).copied().unwrap_or(false),
            note: at(&note, i),
            reads: at(&reads, i)
                .map(|r| r.split('\u{1f}').map(String::from).collect())
                .unwrap_or_default(),
            rule: rule_index.get(i).copied().flatten().is_some(),
            fix: at(&fix, i),
        })
        .collect();
    // A typed argument that is no R8 table, or no tabular value, refused at its
    // root: the facts of a wrong kind of object word its record.
    let wrong = wrong_kind(key, &items, f);
    if key == "value_problems_result" {
        of_result(&mut items);
    }
    let groups = group(&items);
    let what = f.text("what")?;
    let from = match (f.optional_text("assign_op")?, f.optional_text("source")?) {
        (Some(op), _) => Some(format!(
            "`{}`",
            assignment_text(&op, &f.strings("assign_names")?)
        )),
        (None, Some(s)) => Some(s),
        (None, None) => None,
    };
    let head = if key == "value_problems_argument" {
        arguments_headline(&items, &rtemis_r8::problem::RSyntax)
    } else if key == "value_problems_option" {
        options_headline(&items)
    } else if key == "value_problems_result" {
        result_headline(&format!("`{}`", f.text("label")?), from.as_deref())
    } else {
        headline(
            (what != "Invalid").then_some(what.as_str()),
            &format!("`{}`", f.text("label")?),
            from.as_deref(),
            &items,
        )
    };
    let mut lines = detail(&groups);
    let skipped = fields_blocking_rules(
        f.optional_text("type_name")?.as_deref(),
        f.optional_text("variant")?.as_deref().unwrap_or_default(),
        &code,
        &wheres,
    );
    if skipped > 0 {
        lines.push_str(&format!(
            "\n  The rules were not evaluated: {skipped} {} invalid",
            if skipped == 1 {
                "field is"
            } else {
                "fields are"
            }
        ));
    }
    let admits = match f.optional_text("flags")? {
        Some(context) => crate::message::flags_closing(&code, &paths, &expected, &context),
        None => None,
    };
    let column_lines = match (f.optional_text("column")?, f.optional_text("column_of")?) {
        (Some(name), Some(of)) => {
            column_closing(&of, &name, &code, f.optional_text("assign_op")?.as_deref())
        }
        _ => Vec::new(),
    };
    let mut texts = suggestions(&groups);
    let hints = f.strings_na("hints")?.into_iter().flatten();
    // The call that admits non-finite values covers the hint of NaN.
    let admitted = admits.is_some();
    let hints = hints.filter(|h| !admitted || h != crate::message::NAN_HINT);
    for t in hints
        .chain(column_lines)
        .chain(admits)
        .chain(declaration_hint(&code, &paths))
        .chain(f.strings_na("closing")?.into_iter().flatten())
    {
        if !t.is_empty() && !texts.contains(&t) {
            texts.push(t);
        }
    }
    let neutral = column("neutral_message");
    let rule = column("rule");
    let suggestion = column("suggestion");
    let problems = (0..code.len())
        .map(|i| rtemis_r8::diagnostic::ProblemRow {
            code: at(&code, i).unwrap_or_default(),
            path: at(&paths, i).unwrap_or_default(),
            rule: at(&rule, i),
            rule_index: rule_index.get(i).copied().flatten(),
            message: at(&neutral, i).unwrap_or_default(),
            suggestion: at(&suggestion, i),
        })
        .collect();
    // A typed argument that is no R8 table, or no tabular value, is the
    // record of the plain export's refusal, `not_r8_table` or `not_tabular`,
    // which keeps the problem `not_implementor` among its problems, of the
    // kind that `Takes::kind()` decides (`WrongKind::record()`).
    // spec: R8/class-system#r8s-own-typed-functions
    if let Some(w) = &wrong {
        let mut d = w.record(&rtemis_r8::problem::RSyntax);
        d.problems = problems;
        return Ok(d);
    }
    Ok(Diagnostic {
        code: entry.code(),
        kind: entry.kind,
        severity: entry.severity,
        function: None,
        headline: head,
        detail: (!lines.is_empty()).then_some(lines),
        expected: None,
        received: None,
        suggestions: texts
            .into_iter()
            .map(Suggestion::words)
            // A write or a change of columns after which a rule fails its check.
            .chain(
                from.is_some()
                    .then(|| rtemis_r8::diagnostic::problems::replace_rules_suggestion(&items))
                    .flatten(),
            )
            .collect(),
        problems,
        cause: None,
    })
}

/// The facts of a wrong kind of object of the one problem of a call's
/// arguments, where it is `not_implementor` or `missing_value` of
/// `R8::Table` or `R8::Tabular` at an argument's root and R gives
/// `wrong_kind`, the argument's name and value; `None` otherwise.
fn wrong_kind(
    key: &str,
    items: &[rtemis_r8::diagnostic::problems::Item],
    f: &Facts,
) -> Option<rtemis_r8::diagnostic::facts::WrongKind> {
    use rtemis_r8::diagnostic::facts::{Takes, WrongKind, implementor_expected};
    let [item] = items else { return None };
    if key != "value_problems_argument"
        || !matches!(item.code.as_str(), "not_implementor" | "missing_value")
        || item.place.is_some()
    {
        return None;
    }
    let takes = [(Takes::Table, "R8::Table"), (Takes::Tabular, "R8::Tabular")]
        .into_iter()
        .find(|(_, t)| item.expected == implementor_expected(t))?
        .0;
    let given = f
        .get("wrong_kind")
        .ok()
        .filter(|g| !crate::rview::is_null(*g))?;
    let argument = crate::rview::list_member(given, "argument")
        .and_then(crate::rview::first_string)?
        .into_owned();
    let value = crate::rview::list_member(given, "value").unwrap_or_else(crate::rview::nil);
    Some(WrongKind {
        argument,
        takes,
        received: crate::diagnostic::received_of(value),
    })
}

/// The text of the assignment that caused a value's problems: `x$n <- value`
/// for the operator `$`, `x[["n"]] <- value` for `[[`, `x[c("a", "b")] <- value`
/// for `[`, `x[i, c("a", "b")] <- value` for `[,`, the write of cells, with the
/// first three names of more than four, and `op()` for the function `op`.
fn assignment_text(op: &str, names: &[String]) -> String {
    let quoted = |n: &String| format!("\"{n}\"");
    let first = names.first().map_or("", String::as_str);
    if op == "$" {
        return format!("x${first} <- value");
    }
    if op == "[[" {
        return format!("x[[\"{first}\"]] <- value");
    }
    if op != "[" && op != "[," {
        return format!("{op}()");
    }
    let rows = if op == "[," { "i, " } else { "" };
    let shown: Vec<String> = if names.len() > 4 {
        names[..3]
            .iter()
            .map(quoted)
            .chain(std::iter::once("...".to_string()))
            .collect()
    } else {
        names.iter().map(quoted).collect()
    };
    let index = shown.join(", ");
    if names.len() == 1 {
        format!("x[{rows}{index}] <- value")
    } else {
        format!("x[{rows}c({index})] <- value")
    }
}

/// The number of invalid top-level fields that kept the rules of the type
/// `type_name`, or of its variant `variant`, from running: 0 where the type has
/// no rules or a rule ran, a code of `codes` beginning with `rule_`.
fn fields_blocking_rules(
    type_name: Option<&str>,
    variant: &str,
    codes: &[Option<String>],
    wheres: &[Option<String>],
) -> usize {
    use rtemis_r8::ir::{TypeDef, VariantKind};
    use rtemis_r8::rules::TypeLookup;
    let Some(q) = type_name.and_then(|t| rtemis_r8::name::QualifiedName::parse(t).ok()) else {
        return 0;
    };
    if codes
        .iter()
        .any(|c| c.as_deref().is_some_and(|c| c.starts_with("rule_")))
    {
        return 0;
    }
    let docs = crate::declare::registry().snapshot();
    let has_rules = match docs.find(&q) {
        Some(TypeDef::Struct(t)) => !t.rules.is_empty(),
        Some(TypeDef::Table(t)) => !t.rules.is_empty(),
        Some(TypeDef::Enum(e)) => e.variants.iter().any(|v| {
            v.name.as_str() == variant
                && matches!(&v.kind, VariantKind::Struct { rules, .. } if !rules.is_empty())
        }),
        None => false,
    };
    if !has_rules {
        return 0;
    }
    let mut fields: Vec<&str> = Vec::new();
    for w in wheres.iter().flatten().filter(|w| !w.is_empty()) {
        let top = w.split(['$', '[']).next().unwrap_or_default();
        if !fields.contains(&top) {
            fields.push(top);
        }
    }
    fields.len()
}

/// What an assignment to the column `name` of a table of the type `of` by the
/// operator or function `op` may be instead, where the problems, with the codes
/// `codes`, are of its values: for a column that the type declares, a
/// transformed column is another quantity, under another name, or a column of a
/// raven, and a write of its cells (`[,`) has no closing; for another column,
/// whose write keeps its type, `r8set()` with `types` replaces the column and
/// its type, where the problems are of the type and not of values that no type
/// admits, and not all violations of the table's rules, which `r8set()` checks
/// as well.
/// spec: R8/class-system#writes
fn column_closing(of: &str, name: &str, codes: &[Option<String>], op: Option<&str>) -> Vec<String> {
    use rtemis_r8::ir::TypeDef;
    use rtemis_r8::rules::TypeLookup;
    const OTHER: [&str; 5] = [
        "column_length",
        "column_name",
        "column_type",
        "declaration_changed",
        "unknown_column",
    ];
    if codes
        .iter()
        .any(|c| c.as_deref().is_some_and(|c| OTHER.contains(&c)))
    {
        return Vec::new();
    }
    let docs = crate::declare::registry().snapshot();
    let declared = rtemis_r8::name::QualifiedName::parse(of)
        .ok()
        .and_then(|q| match docs.find(&q) {
            Some(TypeDef::Table(t)) => Some(t.columns.iter().any(|c| c.name.as_str() == name)),
            _ => None,
        })
        .unwrap_or(false);
    if !declared {
        const ANY_TYPE: [&str; 3] = ["column_length", "not_microsecond", "unknown_attributes"];
        let write = matches!(op, Some("$" | "[[" | "[" | "[," | "r8set"));
        let of_rules = codes
            .iter()
            .all(|c| matches!(c.as_deref(), Some("rule_violation" | "rule_error")));
        if !write
            || of_rules
            || codes.iter().any(|c| {
                c.as_deref()
                    .is_some_and(|c| ANY_TYPE.contains(&c) || c == "column_type_changed")
            })
        {
            return Vec::new();
        }
        let k = rtemis_r8::problem::r::r_name(name);
        return vec![format!(
            "r8set(x, list({k} = value), types = list({k} = T)) replaces the column with one of the type T"
        )];
    }
    if op == Some("[,") {
        return Vec::new();
    }
    let k = rtemis_r8::problem::r::r_name(name);
    vec![
        format!("give a transformed column a name other than `{name}`, which `{of}` declares"),
        format!(
            "r8set(r8to_raven(x), list({k} = value), types = list({k} = T)) replaces the column, in a raven, with one of the type T"
        ),
    ]
}

/// The calls that write and read a document of another declaration, where a
/// problem, with the codes `codes` and the paths `paths`, is a document that does
/// not hold its declarations (`declaration_changed` at `/$declarations`).
fn declaration_hint(codes: &[Option<String>], paths: &[Option<String>]) -> Vec<String> {
    let held = codes.iter().zip(paths).any(|(c, p)| {
        c.as_deref() == Some("declaration_changed") && p.as_deref() == Some("/$declarations")
    });
    if !held {
        return Vec::new();
    }
    vec![
        "r8to_json(x, declarations = TRUE) writes a document that holds its declarations"
            .to_string(),
        "r8from_json(type, json, declaration = \"any\") reads it as one of the registered"
            .to_string(),
    ]
}

/// The keys of the group of a table function's call that failed, as the core
/// writes a key (`` `k` = "a", `n` = 2 ``), each cell shown as
/// `rtemis_r8::rules::Shown` shows it ([`cell_shown()`]), from the facts
/// `table`, `by`, and the group's first row from 1, `row`; `None` without keys
/// or row.
/// spec: R8/raven#summaries
fn group_text(f: &Facts) -> Result<Option<String>> {
    use rtemis_r8::problem::Syntax;
    let by = f.strings("by")?;
    let row = crate::rview::number_elt(f.get("row")?, 0).filter(|r| r.is_finite() && *r >= 1.0);
    let (false, Some(row)) = (by.is_empty(), row) else {
        return Ok(None);
    };
    let table = f.get("table")?;
    let i = row as usize - 1;
    let s = rtemis_r8::problem::RSyntax;
    let shown: Vec<String> = by
        .iter()
        .map(|b| {
            let v = crate::rview::list_member(table, b)
                .map_or(rtemis_r8::rules::Shown::Missing, |v| cell_shown(v, i));
            format!("{} = {}", s.name(b), s.shown(&v))
        })
        .collect();
    Ok(Some(shown.join(", ")))
}

/// The element `i` of the column `v`, a key of a group, as the core shows a
/// key cell: a string or a factor's label, a logical, a number in its
/// shortest form that reads back exactly, a date, a date-time in UTC and a
/// civil date-time as their canonical texts, and a missing cell.
fn cell_shown(v: SEXP, i: usize) -> rtemis_r8::rules::Shown {
    use rtemis_r8::rules::Shown;
    let inherits = |class: &str| crate::rview::inherits(v, class);
    if inherits("factor") {
        let levels = unsafe { extendr_ffi::Rf_getAttrib(v, extendr_ffi::R_LevelsSymbol) };
        // A missing code is `NA_integer_`, the least i32.
        return crate::rview::int_elt(v, i)
            .checked_sub(1)
            .and_then(|k| usize::try_from(k).ok())
            .and_then(|k| string_elt(levels, k))
            .map_or(Shown::Missing, |s| Shown::string(&s));
    }
    match sexptype(v) {
        SEXPTYPE::STRSXP => string_elt(v, i).map_or(Shown::Missing, |s| Shown::string(&s)),
        SEXPTYPE::LGLSXP => match unsafe { *extendr_ffi::LOGICAL(v).add(i) } {
            i32::MIN => Shown::Missing,
            b => Shown::Bool(b != 0),
        },
        SEXPTYPE::INTSXP | SEXPTYPE::REALSXP => {
            let Some(x) = crate::rview::number_elt(v, i) else {
                return Shown::Missing;
            };
            if inherits("Date") {
                Shown::Date(rtemis_r8::canonical::date_text(x.floor() as i64))
            } else if inherits("POSIXct") {
                Shown::DateTime(rtemis_r8::canonical::datetime_text(
                    rtemis_r8::access::micros_nearest(x),
                ))
            } else if inherits("r8_civil_datetime") {
                Shown::DateTime(rtemis_r8::canonical::civil_datetime_text(x as i64))
            } else {
                Shown::number(x)
            }
        }
        _ => Shown::Other,
    }
}

/// The record of a relation, an operation, or a called function
/// (`rtemis_r8::diagnostic::relations`), where `key` names one.
fn relation_record(key: &str, f: &Facts) -> Result<Option<rtemis_r8::diagnostic::Diagnostic>> {
    use rtemis_r8::diagnostic::relations::{
        Called, CalledAt, ColumnOf, MapNeed, Operation, OperationRefused, Relation,
    };
    use rtemis_r8::diagnostic::{Cause, Diagnostic, Object, Received};
    let s = rtemis_r8::problem::RSyntax;
    let received =
        || -> Result<Received> { Ok(crate::diagnostic::received_of(f.get("received")?)) };
    let relation = match key {
        "column_exists" => Relation::ColumnExists {
            argument: f.text("argument")?,
            name: f.text("name")?,
            of: if f.text("of")? == "keys" {
                ColumnOf::Keys
            } else {
                ColumnOf::Table
            },
            received: received()?,
        },
        "name_repeated" => Relation::NameRepeated {
            argument: f.text("argument")?,
            name: f.text("name")?,
            received: received()?,
        },
        "column_null" => Relation::ColumnNull {
            name: f.text("name")?,
            received: received()?,
        },
        "by_without_aggregate" => Relation::ByWithoutAggregate {
            received: received()?,
        },
        "by_of_items" => Relation::ByOfItems {
            received: received()?,
        },
        "args_of_table" => Relation::ArgsOfTable {
            received: received()?,
        },
        "unknown_parameter" => Relation::UnknownParameter {
            function: f.text("typed")?,
            name: f.text("name")?,
            parameters: f.strings("parameters")?,
            received: received()?,
        },
        "not_mappable_function" => Relation::NotMappable {
            function: f.text("typed")?,
            need: match f.text("need")?.as_str() {
                "item_type" => MapNeed::ItemType,
                "return_type" => MapNeed::ReturnType,
                "scalar_return" => MapNeed::ScalarReturn,
                _ => MapNeed::ItemNotInArgs,
            },
            item: f.optional_text("item")?,
            returns: f.optional_text("returns")?,
            received: received()?,
        },
        "type_and_rules_null" => Relation::TypeAndRulesNull {
            function: rtemis_r8::problem::r::qualified_name("R8", &f.text("fun")?),
            received: received()?,
        },
        "rule_id_repeated" => Relation::RuleIdRepeated {
            id: f.text("id")?,
            received: received()?,
        },
        "rule_name_invalid" => Relation::RuleNameInvalid {
            argument: f.text("argument")?,
            name: f.text("name")?,
            why: f.why_not_name("name")?,
            received: received()?,
        },
        "rule_named_with_id" => Relation::RuleNamedWithId {
            argument: f.text("argument")?,
            name: f.text("name")?,
            id: f.text("id")?,
            received: received()?,
        },
        "rule_with_when" => Relation::RuleWithWhen {
            operator: f.text("operator")?,
            received: received()?,
        },
        "package_not_installed" => Relation::PackageNotInstalled {
            package: f.text("package")?,
            received: received()?,
        },
        "json_not_utf8" => Relation::JsonNotUtf8 {
            received: received()?,
        },
        "not_ancestor" => Relation::NotAncestor {
            target: f.text("target")?,
            source: f.text("source")?,
            ancestors: f.strings("ancestors")?,
            received: received()?,
        },
        "type_stale" => {
            let type_name = f.text("type_name")?;
            Relation::TypeStale {
                received: Received {
                    class: Some(type_name.clone()),
                    ..Received::of(Object::Type)
                },
                type_name,
                parent: f.text("parent")?,
            }
        }
        "type_object_not_loaded" => {
            let type_name = f.text("type_name")?;
            Relation::TypeObjectNotLoaded {
                received: Received {
                    class: Some(type_name.clone()),
                    ..Received::of(Object::Value)
                },
                type_name,
            }
        }
        "value_without_identity" => Relation::ValueWithoutIdentity {
            received: received()?,
        },
        "explain_call" => Relation::ExplainCall {
            received: received()?,
        },
        "function_not_documented" => Relation::FunctionNotDocumented {
            function: f.text("typed")?,
            parameters: f.strings("parameters")?,
            received: received()?,
        },
        "call_arguments_unmatched" => {
            // The arguments, each by its name (`""` without one) and the text of
            // its value; none for a call document, whose `received` describes
            // them.
            let arguments: Vec<rtemis_r8::diagnostic::relations::Unmatched> = f
                .strings("names")?
                .into_iter()
                .zip(f.strings("texts")?)
                .map(|(n, text)| rtemis_r8::diagnostic::relations::Unmatched {
                    name: Some(n).filter(|n| !n.is_empty()),
                    text,
                })
                .collect();
            Relation::CallArgumentsUnmatched {
                function: f.text("typed")?,
                parameters: f.strings("parameters")?,
                keyword: f.strings("keyword")?,
                given: f.strings("given")?,
                received: if arguments.is_empty() {
                    received()?
                } else {
                    rtemis_r8::diagnostic::relations::unmatched_received(&arguments)
                },
                arguments,
            }
        }
        "rule_after_comma" => Relation::RuleAfterComma {
            received: received()?,
        },
        "condition_missing" => Relation::ConditionMissing {
            rows: f.count("rows")?.max(0) as u64,
            condition: f.text("condition")?,
            received: received()?,
        },
        "context_unknown" => Relation::ContextUnknown {
            type_name: f.text("type_name")?,
            name: f.text("name")?,
            pending: f.strings("pending")?,
            received: received()?,
        },
        "unknown_field" => Relation::UnknownField {
            type_name: f.text("type_name")?,
            name: f.text("name")?,
            fields: f.strings("fields")?,
            received: received()?,
        },
        "values_count" => Relation::ValuesCount {
            fields: f.count("fields")?.max(0) as u64,
            values: f.count("values")?.max(0) as u64,
            received: received()?,
        },
        "values_names" => Relation::ValuesNames {
            fields: f.strings("fields")?,
            received: received()?,
        },
        "from_impl_result" => Relation::FromImplResult {
            source: f.text("source")?,
            target: f.text("target")?,
            received: received()?,
        },
        "index_reads_column" => Relation::IndexReadsColumn {
            name: f.text("name")?,
            rule: f.optional_text("rule")?,
            by_name: f.optional_text("by_name")?,
            received: received()?,
        },
        "unknown_variant" => Relation::UnknownVariant {
            type_name: f.text("type_name")?,
            name: f.text("name")?,
            variants: f.strings("variants")?,
            received: received()?,
        },
        "rules_of_enum" => Relation::RulesOfEnum {
            type_name: f.text("type_name")?,
            variants: f.strings("variants")?,
            received: received()?,
        },
        "pending_fields" => Relation::PendingFields {
            type_name: f.text("type_name")?,
            fields: f
                .strings("fields")?
                .into_iter()
                .zip(f.strings("policies")?)
                .collect(),
            received: received()?,
        },
        "partial_cmp_result" => Relation::PartialCmpResult {
            type_name: f.text("type_name")?,
            received: received()?,
        },
        "replacement_type" => Relation::ReplacementType {
            what: f.text("what")?,
            type_name: f.text("type_name")?,
            received: received()?,
        },
        "report_invalid" => {
            let r = Relation::ReportInvalid {
                name: f.text("name")?,
                received: received()?,
            };
            let mut d = Diagnostic::refusal(&r, &s);
            let lines = crate::report::report_lines(f.get("report")?, 20);
            d.detail = (!lines.is_empty()).then(|| lines.join("\n"));
            return Ok(Some(d));
        }
        "rownames_refused" => Relation::RownamesRefused {
            received: received()?,
        },
        "column_without_name" => Relation::ColumnWithoutName {
            constructor: f.text("constructor")?,
            received: received()?,
        },
        "tabular_columns_result" => Relation::TabularColumnsResult {
            classes: f.strings("classes")?,
            received: received()?,
        },
        _ => {
            let operation = match key {
                "cbind_of_table" => Some(Operation::CbindOfTable),
                "rbind_of_table" => Some(Operation::RbindOfTable),
                "transform_of_table" => Some(Operation::TransformOfTable),
                "aggregate_of_table" => Some(Operation::AggregateOfTable),
                "sort_of_table" => Some(Operation::SortOfTable),
                "subset_of_table" => Some(Operation::SubsetOfTable),
                "merge_of_table" => Some(Operation::MergeOfTable),
                "stack_of_table" => Some(Operation::StackOfTable),
                "unstack_of_table" => Some(Operation::UnstackOfTable),
                "cells_set_of_table" => Some(Operation::CellsSetOfTable),
                "drop_of_table" => Some(Operation::DropOfTable),
                "at_of_value" => Some(Operation::AtOfValue),
                "attr_set_of_value" => Some(Operation::AttrSetOfValue),
                "combine_of_value" => Some(Operation::CombineOfValue),
                "flatten_of_value" => Some(Operation::FlattenOfValue),
                "operator_of_rule" => Some(Operation::OperatorOfRule),
                "operator_of_civil" => Some(Operation::OperatorOfCivil),
                "bench_nested" => Some(Operation::BenchNested),
                _ => None,
            };
            if let Some(operation) = operation {
                return Ok(Some(Diagnostic::condition(
                    &OperationRefused {
                        operation,
                        what: f.optional_text("what")?,
                        name: f.optional_text("name")?,
                    },
                    &s,
                )));
            }
            let at = match key {
                "calc_call_failed" => CalledAt::Column {
                    column: f.text("column")?,
                    function: f.text("called")?,
                    group: group_text(f)?,
                    no_rows: f.flag("no_rows")?,
                },
                "map_item_failed" => CalledAt::Item {
                    function: f.text("called")?,
                    item: f.count("item")?.max(0) as u64,
                    name: f
                        .optional_text("item_name")?
                        .filter(|n| !n.is_empty() && n != "NA"),
                },
                "progress_hook_failed" => CalledAt::ProgressHook,
                _ => return Ok(None),
            };
            let mut d = Diagnostic::condition(&Called { at }, &s);
            d.cause = f.optional_text("cause")?.map(|text| Cause {
                code: f.optional_text("cause_code").ok().flatten(),
                headline: text.lines().next().unwrap_or_default().to_string(),
            });
            // The cause's first suggestion, such as the member of a
            // parameter's type that admits a missing code, which its
            // headline leaves out.
            if let Some(hint) = f.optional_text("cause_hint").ok().flatten() {
                d.suggestions
                    .push(rtemis_r8::diagnostic::Suggestion::words(hint));
            }
            return Ok(Some(d));
        }
    };
    Ok(Some(Diagnostic::refusal(&relation, &s)))
}

/// The record of the message `key`, without the function of [`record()`].
fn record_without_function(key: &str, f: &Facts) -> Result<rtemis_r8::diagnostic::Diagnostic> {
    use rtemis_r8::diagnostic::facts::{
        DryRunCall, EmptyPath, LeavesStale, NotByName, OneArgument, RavenInput, UnknownColumn,
    };
    use rtemis_r8::diagnostic::tables::{ExpressionNoValue, Internal};
    use rtemis_r8::diagnostic::{Diagnostic, catalog};
    let s = rtemis_r8::problem::RSyntax;
    match key {
        "raven_input" => {
            let argument = if f.flag("tabular")? {
                OneArgument::Table
            } else if f.flag("list")? {
                OneArgument::List
            } else if f.flag("matrix")? {
                OneArgument::Matrix
            } else {
                OneArgument::Column
            };
            return Ok(Diagnostic::refusal(
                &RavenInput {
                    constructor: f.text("qname")?,
                    argument,
                    received: crate::diagnostic::received_of(f.get("x")?),
                },
                &s,
            ));
        }
        "unknown_column" => {
            return Ok(Diagnostic::refusal(
                &UnknownColumn {
                    name: f.text("name")?,
                    columns: f.strings("fields")?,
                    received: crate::diagnostic::received_of(f.get("name")?),
                },
                &s,
            ));
        }
        "not_by_name" => {
            // The index as the caller gave it; a vector of numbers without a
            // class gives the positions.
            let i = f.get("i")?;
            let plain = crate::rview::is_null(crate::rview::attr(i, crate::rview::sym_class()));
            return Ok(Diagnostic::refusal(
                &NotByName {
                    of: f.text("of")?,
                    op: f.text("op")?,
                    then: f.text("then")?,
                    fields: f.strings("fields")?,
                    positions: if plain { f.numbers("i")? } else { Vec::new() },
                    table: f.flag("table")?,
                    received: crate::diagnostic::received_of(i),
                },
                &s,
            ));
        }
        "expression_no_value" => {
            let cause = f.text("cause")?;
            return Ok(Diagnostic::refusal(
                &ExpressionNoValue {
                    name: Some(f.text("column")?),
                    groups: f.flag("groups")?,
                    first: if f.flag("groups")? {
                        group_text(f)?.unwrap_or_default()
                    } else {
                        f.text("row")?
                    },
                    count: f.count("count")?.max(0) as u64,
                    cause: rtemis_r8::rules::Undefined::from_name(&cause)
                        .ok_or_else(|| fail(format!("`{cause}` is no cause of a missing value")))?,
                    no_rows: f.flag("no_rows")?,
                },
                &s,
            ));
        }
        "internal_result" => {
            return Ok(Internal {
                check: format!("the result of `{}()`", f.text("qname")?),
            }
            .record(&f.text("cause")?, &s));
        }
        "path_empty" => {
            return Ok(Diagnostic::refusal(
                &EmptyPath {
                    argument: "file".to_string(),
                    received: crate::diagnostic::received_of(f.get("file")?),
                },
                &s,
            ));
        }
        "value_problems" => return value_problems(key, f),
        "value_problems_option" => return value_problems(key, f),
        "value_problems_argument" => return value_problems(key, f),
        "value_problems_result" => return value_problems(key, f),
        "value_problems_file" => return value_problems(key, f),
        "calc_host_function" => {
            use rtemis_r8::diagnostic::typed_function::{
                CalcHostFunction, Constant, Parameter, Takes,
            };
            let names = f.strings("params")?;
            let takes = f.strings("takes")?;
            let named = f.strings("names")?;
            let defaults = f.strings_na("defaults")?;
            let each = unsafe { Robj::from_sexp(f.get("each")?) };
            let each = each.as_list().unwrap_or_default();
            let mut parameters = Vec::with_capacity(names.len());
            for (i, name) in names.into_iter().enumerate() {
                let t = match takes.get(i).map(String::as_str) {
                    Some("name") => Takes::Name(named.get(i).cloned().unwrap_or_default()),
                    Some("each") => {
                        let ir = each.elt(i)?;
                        Takes::Each(
                            crate::irde::from_r::<rtemis_r8::ir::Logic>(unsafe { ir.get() })
                                .map_err(|m| Error::Other(m.0))?,
                        )
                    }
                    Some("logical") => Takes::Constant(Constant::Logical),
                    Some("integer") => Takes::Constant(Constant::Integer),
                    Some("double") => Takes::Constant(Constant::Double),
                    Some("character") => Takes::Constant(Constant::Character),
                    _ => Takes::Other,
                };
                parameters.push(Parameter {
                    name,
                    takes: t,
                    default: defaults.get(i).cloned().flatten(),
                });
            }
            let table = f.get("table")?;
            return Ok(Diagnostic::condition(
                &CalcHostFunction {
                    expr: f.text("expr")?,
                    callee: f.text("callee")?,
                    name: f.text("name")?,
                    parameters,
                    body: f.text("body")?,
                    columns: if crate::rview::is_null(table) {
                        None
                    } else {
                        crate::table::column_types(table)
                    },
                },
                &s,
            ));
        }
        "r8dry_run_call" => {
            return Ok(Diagnostic::refusal(
                &DryRunCall {
                    received: crate::diagnostic::received_of(f.get("call")?),
                },
                &s,
            ));
        }
        "warn_declaration_leaves_stale" => {
            return Ok(Diagnostic::condition(
                &LeavesStale {
                    qname: f.text("qname")?,
                    stale: f.strings("stale")?,
                },
                &s,
            ));
        }
        _ => {}
    }
    if let Some(d) = relation_record(key, f)? {
        return Ok(d);
    }
    let entry = catalog::by_key(key)
        .ok_or_else(|| fail(format!("the message `{key}` is not in the catalog")))?;
    let text = message_text(key, f)?;
    if catalog::COMPILED.contains(&key) {
        // The code that the compiled code returned, which its text ends with.
        return Ok(Diagnostic::from_text(
            f.text("code")?,
            entry.kind,
            entry.severity,
            &text,
        ));
    }
    Ok(Diagnostic::text(entry, &text))
}

/// The record of the message `key`, an error or a warning, with the facts it
/// names, as the list from which R raises its condition.
///
/// @param key Character: The message.
/// @param facts List: The facts, by name.
/// @param severity Character \{"error", "warning", "info"\}: The severity that R
///   raises, which the catalog's must be.
/// @return List: `class`, `severity`, `message`, `code`, `headline`,
///   `expected`, `received`, and `suggestions`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_message(key: &str, facts: List, severity: &str) -> Result<List> {
    let facts = Facts {
        key,
        list: facts.into(),
    };
    let d = record(key, &facts)?;
    if d.severity.name() != severity {
        return Err(fail(format!(
            "the message `{key}` is a {}, which `r8_{}()` does not raise",
            d.severity.name(),
            match severity {
                "warning" => "warn",
                "info" => "note",
                _ => "fail",
            }
        )));
    }
    Ok(crate::diagnostic::record_r(&d))
}

/// The refusal of the message `key`, an error, with the facts `facts` by
/// name, as a body of R8 in Rust leaves it (`crate::exports::refuse()`): an
/// object of class `r8_refused`, whose record R raises as `r8_fail()` raises
/// the message.
pub(crate) fn refusal_of(key: &str, facts: List) -> Result<Robj> {
    let facts = Facts {
        key,
        list: facts.into(),
    };
    Ok(crate::table::refusal(&record(key, &facts)?))
}

extendr_module! {
    mod errors;
    fn r8_message;
}

#[cfg(test)]
mod tests {
    use super::r_double;

    use rtemis_r8::diagnostic::catalog::{self, Form};

    /// The keys of the templates and of the worded messages, each an arm at the
    /// first depth of its `match`.
    fn arms() -> Vec<&'static str> {
        include_str!("errors.rs")
            .lines()
            .filter_map(|l| l.strip_prefix("        \""))
            .filter_map(|r| r.split_once("\" =>").map(|(k, _)| k))
            .collect()
    }

    #[test]
    fn each_key_names_one_message() {
        let mut seen = std::collections::HashSet::new();
        for key in arms() {
            assert!(seen.insert(key), "the key `{key}` names two messages");
        }
        assert!(seen.len() > 100);
    }

    /// Every message of the catalog worded as text has a wording in the
    /// dispatcher, and every wording is a message of the catalog.
    #[test]
    fn each_message_of_the_catalog_is_worded() {
        let arms: std::collections::HashSet<&str> = arms().into_iter().collect();
        for e in catalog::ENTRIES
            .iter()
            .filter(|e| super::worded_in_rust(e.code))
        {
            assert!(
                !arms.contains(e.code),
                "`{}` is worded in Rust and by an arm",
                e.code
            );
        }
        let arms: std::collections::HashSet<&str> = arms
            .into_iter()
            .chain(
                catalog::ENTRIES
                    .iter()
                    .map(|e| e.code)
                    .filter(|c| super::worded_in_rust(c)),
            )
            .collect();
        let mut worded = std::collections::HashSet::new();
        for e in catalog::ENTRIES.iter().filter(|e| e.form == Form::Text) {
            let key = e.key();
            let w = super::wording_key(&key).to_string();
            assert!(
                arms.contains(w.as_str()),
                "the message `{key}` has no wording"
            );
            worded.insert(w);
        }
        for a in &arms {
            assert!(
                worded.contains(*a) || catalog::RECORD_KEYS.iter().any(|(r, _)| r == a),
                "the wording `{a}` is no message of the catalog"
            );
        }
    }

    /// The literal keys of the calls `call(` in `text`, after `skip` arguments.
    fn keys_of<'a>(text: &'a str, call: &str, skip: usize) -> Vec<&'a str> {
        let mut out = Vec::new();
        for (at, _) in text.match_indices(call) {
            let mut rest = &text[at + call.len()..];
            for _ in 0..skip {
                match rest.find(',') {
                    Some(i) => rest = &rest[i + 1..],
                    None => rest = "",
                }
            }
            let rest = rest.trim_start();
            if let Some(quoted) = rest.strip_prefix('"')
                && let Some(end) = quoted.find('"')
            {
                out.push(&quoted[..end]);
            }
        }
        out
    }

    /// Each key that R names is a message of the catalog, of the severity of
    /// the function that raises it: `r8_warn()` a warning, whose key begins
    /// with `warn_`, `r8_note()` information, whose key begins with `info_`,
    /// and `r8_fail()` an error.
    #[test]
    fn each_key_has_one_severity() {
        let dir = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../R");
        let mut warnings = std::collections::HashSet::new();
        let mut errors = std::collections::HashSet::new();
        let mut notes = std::collections::HashSet::new();
        for entry in std::fs::read_dir(&dir).expect("the R code of the package") {
            let path = entry.expect("an entry").path();
            if path.extension().and_then(|e| e.to_str()) != Some("R") {
                continue;
            }
            let text = std::fs::read_to_string(&path).expect("an R file");
            let text: String = text
                .lines()
                .filter(|l| !l.trim_start().starts_with('#'))
                .collect::<Vec<_>>()
                .join("\n");
            notes.extend(
                keys_of(&text, "r8_note(", 0)
                    .into_iter()
                    .map(str::to_string),
            );
            warnings.extend(
                keys_of(&text, "r8_warn(", 0)
                    .into_iter()
                    .map(str::to_string),
            );
            errors.extend(
                keys_of(&text, "r8_fail(", 0)
                    .into_iter()
                    .map(str::to_string),
            );
            errors.extend(
                keys_of(&text, "param_abort(", 1)
                    .into_iter()
                    .map(str::to_string),
            );
        }
        assert!(warnings.len() >= 3, "{warnings:?}");
        assert!(errors.len() > 100);
        let record = |k: &str| catalog::RECORD_KEYS.iter().any(|(r, _)| *r == k);
        for k in &warnings {
            assert!(
                k.starts_with("warn_"),
                "r8_warn() raises `{k}`, a key of an error"
            );
            assert!(!errors.contains(k), "`{k}` is a warning and an error");
            assert!(
                record(k) || catalog::by_key(k).is_some(),
                "R names `{k}`, which is no message of the catalog"
            );
        }
        assert!(!notes.is_empty());
        for k in &notes {
            assert!(
                k.starts_with("info_"),
                "r8_note() raises `{k}`, a key of no information"
            );
            assert!(
                catalog::by_key(k).is_some(),
                "R names `{k}`, which is no message of the catalog"
            );
        }
        for k in &errors {
            assert!(
                !k.starts_with("warn_") && !k.starts_with("info_"),
                "r8_fail() raises `{k}`, a key of a warning"
            );
            assert!(
                record(k) || catalog::by_key(k).is_some(),
                "R names `{k}`, which is no message of the catalog"
            );
        }
    }

    #[test]
    fn writes_doubles_as_r_does() {
        let cases = [
            (100000.0, "1e+05"),
            (123456.0, "123456"),
            (0.1 + 0.2, "0.3"),
            (1e-20, "1e-20"),
            (1e15, "1e+15"),
            (1234567.5, "1234567.5"),
            (-2.5, "-2.5"),
            (0.001, "0.001"),
            (1e-5, "1e-05"),
            (1.5e300, "1.5e+300"),
            (3.0, "3"),
            (1000.0, "1000"),
        ];
        for (x, want) in cases {
            assert_eq!(r_double(x), want, "{x}");
        }
    }
}
