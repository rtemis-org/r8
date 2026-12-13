//! The records of the messages that R8's R functions raise: R names a message
//! by its key and passes the facts it names (names, counts, the texts of R
//! expressions), and [`r8_message`] returns its record. A key that
//! begins with `warn_` names a warning, which R raises with `r8_warn()`, and
//! every other key an error, which R raises with `r8_fail()`.
//!
//! A message that the core declares with its facts
//! (`rtemis_r8::diagnostic::messages`) is worded by the core, which reads its
//! facts from R's list through [`Facts`], the binding's `FactSource`. Any
//! other message is a code worded in Rust, whose fact `message` holds its text
//! ([`worded_in_rust`]).
//!
//! spec: R8/class-system#declaring-types-in-r

use extendr_api::prelude::*;
use extendr_api::{Error, Result, SEXP};
use extendr_ffi::SEXPTYPE;

use rtemis_r8::diagnostic::messages::{Fact, FactError, FactProblem, FactSource, GivenName};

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
fn fact_text(key: &str, name: &str, x: SEXP) -> std::result::Result<String, FactError> {
    let n = xlen(x);
    if n == 0 {
        return Ok(String::new());
    }
    let refused = |problem| Err(FactError::new(key, name, problem));
    if n > 1 {
        return refused(FactProblem::Values(n as u64));
    }
    Ok(match sexptype(x) {
        SEXPTYPE::STRSXP => string_elt(x, 0).map_or_else(|| "NA".to_string(), |s| s.into_owned()),
        SEXPTYPE::INTSXP if crate::rview::inherits(x, "factor") => {
            return refused(FactProblem::Factor);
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
        _ => return refused(FactProblem::NotScalar),
    })
}

/// The error of a fact, as the core words it ([`FactError`]).
fn fact_error(e: FactError) -> Error {
    fail(e.to_string())
}

/// The facts of a message, by name: R's list, which the core's messages read
/// through [`FactSource`].
struct Facts<'a> {
    key: &'a str,
    list: Robj,
}

impl Facts<'_> {
    /// The fact `name`; the core's error where R does not give it.
    fn lookup(&self, name: &str) -> std::result::Result<SEXP, FactError> {
        self.list
            .as_list()
            .and_then(|l| l.iter().find(|(n, _)| *n == name).map(|(_, v)| v))
            .map(|v| unsafe { v.get() })
            .ok_or_else(|| FactError::new(self.key, name, FactProblem::Missing))
    }

    fn get(&self, name: &str) -> Result<SEXP> {
        self.lookup(name).map_err(fact_error)
    }

    /// The text of the fact `name`.
    fn text(&self, name: &str) -> Result<String> {
        self.string(name).map_err(fact_error)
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
        FactSource::flag(self, name).map_err(fact_error)
    }

    /// The strings of the fact `name`.
    fn strings(&self, name: &str) -> Result<Vec<String>> {
        FactSource::strings(self, name).map_err(fact_error)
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
        FactSource::count(self, name).map_err(fact_error)
    }
}

/// R's list of facts as the core reads it: a string as R's `paste0()` writes
/// one value, the strings of a vector with `"NA"` for a missing string,
/// `isTRUE()` for a flag, and the first number for a count.
impl FactSource for Facts<'_> {
    fn key(&self) -> &str {
        self.key
    }
    fn string(&self, name: &str) -> std::result::Result<String, FactError> {
        fact_text(self.key, name, self.lookup(name)?)
    }
    fn strings(&self, name: &str) -> std::result::Result<Vec<String>, FactError> {
        Ok(crate::rview::strings(self.lookup(name)?)
            .into_iter()
            .map(|s| s.map_or_else(|| "NA".to_string(), |s| s.into_owned()))
            .collect())
    }
    fn count(&self, name: &str) -> std::result::Result<i64, FactError> {
        crate::rview::number_elt(self.lookup(name)?, 0)
            .filter(|v| v.is_finite())
            .map(|v| v as i64)
            .ok_or_else(|| FactError::new(self.key, name, FactProblem::NotNumber))
    }
    fn flag(&self, name: &str) -> std::result::Result<bool, FactError> {
        let x = self.lookup(name)?;
        Ok(sexptype(x) == SEXPTYPE::LGLSXP
            && xlen(x) == 1
            && unsafe { *extendr_ffi::LOGICAL(x) } == 1)
    }
    fn one_string(&self, name: &str) -> std::result::Result<Option<String>, FactError> {
        let x = self.lookup(name)?;
        Ok(crate::utf8::one(&unsafe { Robj::from_sexp(x) }))
    }
    fn optional_strings(&self, name: &str) -> std::result::Result<Vec<Option<String>>, FactError> {
        Ok(crate::rview::strings(self.lookup(name)?)
            .into_iter()
            .map(|s| s.map(|s| s.into_owned()))
            .collect())
    }
    fn counts(&self, name: &str) -> std::result::Result<Vec<i64>, FactError> {
        let x = self.lookup(name)?;
        (0..xlen(x))
            .map(|i| {
                crate::rview::number_elt(x, i)
                    .filter(|v| v.is_finite())
                    .map(|v| v as i64)
                    .ok_or_else(|| FactError::new(self.key, name, FactProblem::NotNumber))
            })
            .collect()
    }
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
    if DISPATCH_FACTS.contains(&key)
        && let (Some(t), Some(m)) = (f.optional_text("trait_name")?, f.optional_text("method")?)
    {
        return Ok(Some(key_function(&format!("{t}|{m}"))));
    }
    Ok(None)
}

/// The text of the message `key`, a code worded in Rust ([`worded_in_rust`]),
/// from its fact `message`.
fn message_text(key: &str, facts: &Facts) -> Result<String> {
    if worded_in_rust(key) {
        return facts.text("message");
    }
    Err(fail(format!("no message `{key}`")))
}

/// The record of the message `key`: from its typed facts for a key of
/// `rtemis_r8::diagnostic::catalog::RECORD_KEYS`, and otherwise its text; with
/// the function that refused where the facts name it ([`function_of()`]).
fn record(key: &str, f: &Facts) -> Result<rtemis_r8::diagnostic::Diagnostic> {
    let d = record_without_function(key, f)?;
    Ok(d.with_function(function_of(key, f)?))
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
            why: GivenName::read(f, "name").map_err(fact_error)?.why_not(),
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
    if let Some(d) = rtemis_r8::diagnostic::messages::from_facts(key, f, &s) {
        return d.map_err(fact_error);
    }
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

    /// Every message of the catalog worded as text is a code worded in Rust,
    /// whose fact `message` holds its text.
    #[test]
    fn each_message_of_the_catalog_is_worded() {
        for e in catalog::ENTRIES.iter().filter(|e| e.form == Form::Text) {
            assert!(
                super::worded_in_rust(e.code),
                "the message `{}` has no wording",
                e.key()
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
        let record = |k: &str| {
            catalog::RECORD_KEYS.iter().any(|(r, _)| *r == k)
                || rtemis_r8::diagnostic::messages::is_key(k)
        };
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
                record(k) || catalog::by_key(k).is_some(),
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
