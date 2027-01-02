//! The records of the messages that R8's R functions raise: R names a message
//! by its key and passes the facts it names (names, counts, the texts of R
//! expressions), and [`r8_message`] returns its record. A key that
//! begins with `warn_` names a warning, which R raises with `r8_warn()`, and
//! every other key an error, which R raises with `r8_fail()`.
//!
//! The core words each message from its facts: a typed message
//! (`rtemis_r8::diagnostic::messages`) reads them from R's list through
//! [`Facts`], the binding's `FactSource`, and the other keys build their
//! records here from the facts they name.

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_ffi::SEXPTYPE;

use rtemis_r8::diagnostic::Severity;
use rtemis_r8::diagnostic::messages::{
    FactError, FactProblem, FactSource, MessageRefusal, same_lengths, whole_number,
};

use crate::rview::{is_na_real, number_elt, sexptype, string_elt, xlen};

/// The result of a reader of facts: a refusal of the message is a failure of
/// R8's own code, whose record the core words ([`MessageRefusal::record`]).
type Result<T> = std::result::Result<T, MessageRefusal>;

/// `double -> text`: `x` as R's `as.character()` writes it, 15 significant
/// digits in fixed notation where it is no wider than the scientific one.
pub(crate) fn as_character(x: f64) -> String {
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
    scalar_text(x).map_err(|problem| FactError::new(key, name, problem))
}

/// `R object -> text`: the text of [`fact_text`], or why `x` has none.
pub(crate) fn scalar_text(x: SEXP) -> std::result::Result<String, FactProblem> {
    let n = xlen(x);
    if n == 0 {
        return Ok(String::new());
    }
    if n > 1 {
        return Err(FactProblem::Values(n as u64));
    }
    Ok(match sexptype(x) {
        SEXPTYPE::STRSXP => string_elt(x, 0).map_or_else(|| "NA".to_string(), |s| s.into_owned()),
        SEXPTYPE::INTSXP if crate::rview::inherits(x, "factor") => {
            return Err(FactProblem::Factor);
        }
        SEXPTYPE::INTSXP => match crate::rview::int_elt(x, 0) {
            i32::MIN => "NA".to_string(),
            i => i.to_string(),
        },
        SEXPTYPE::REALSXP => as_character(crate::rview::real_elt(x, 0)),
        SEXPTYPE::LGLSXP => match unsafe { *extendr_ffi::LOGICAL(x) } {
            0 => "FALSE".to_string(),
            i32::MIN => "NA".to_string(),
            _ => "TRUE".to_string(),
        },
        _ => return Err(FactProblem::NotScalar),
    })
}

/// The facts of a message, by name: R's list, which the core's messages read
/// through [`FactSource`].
pub(crate) struct Facts<'a> {
    key: &'a str,
    list: Robj,
}

impl<'a> Facts<'a> {
    /// The facts `list` that the message or the function `key` reads; `key`
    /// names the reader in a [`FactError`].
    pub(crate) fn of(key: &'a str, list: Robj) -> Self {
        Self { key, list }
    }

    /// The fact `name`; the core's error where R does not give it.
    fn lookup(&self, name: &str) -> std::result::Result<SEXP, FactError> {
        self.list
            .as_list()
            .and_then(|l| l.iter().find(|(n, _)| *n == name).map(|(_, v)| v))
            .map(|v| unsafe { v.get() })
            .ok_or_else(|| FactError::new(self.key, name, FactProblem::Missing))
    }

    pub(crate) fn get(&self, name: &str) -> Result<SEXP> {
        self.lookup(name).map_err(MessageRefusal::from)
    }

    /// The text of the fact `name`.
    fn text(&self, name: &str) -> Result<String> {
        self.string(name).map_err(MessageRefusal::from)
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
                    let text = as_character(v);
                    ((!is_na_real(v) && !v.is_nan()).then_some(v), text)
                })
                .collect(),
            _ => Vec::new(),
        })
    }

    /// Whether the fact `name` is `TRUE` ([`FactSource::flag`]).
    pub(crate) fn flag(&self, name: &str) -> Result<bool> {
        FactSource::flag(self, name).map_err(MessageRefusal::from)
    }

    /// The strings of the fact `name`.
    fn strings(&self, name: &str) -> Result<Vec<String>> {
        FactSource::strings(self, name).map_err(MessageRefusal::from)
    }

    /// The strings of the fact `name`, `NA` as `None`.
    fn strings_na(&self, name: &str) -> Result<Vec<Option<String>>> {
        FactSource::optional_strings(self, name).map_err(MessageRefusal::from)
    }

    /// The fact `name` as a whole number.
    fn count(&self, name: &str) -> Result<i64> {
        FactSource::count(self, name).map_err(MessageRefusal::from)
    }
}

/// R's list of facts as the core reads it: a string as R's `paste0()` writes
/// one value, the strings of a vector with `"NA"` for a missing string,
/// one `TRUE` or `FALSE` for a flag, and the first number for a count.
impl FactSource for Facts<'_> {
    fn received(&self) -> Option<rtemis_r8::diagnostic::Received> {
        self.lookup("received")
            .ok()
            .map(crate::diagnostic::given_of)
    }
    fn key(&self) -> &str {
        self.key
    }
    fn string(&self, name: &str) -> std::result::Result<String, FactError> {
        fact_text(self.key, name, self.lookup(name)?)
    }
    fn strings(&self, name: &str) -> std::result::Result<Vec<String>, FactError> {
        Ok(self
            .optional_strings(name)?
            .into_iter()
            .map(|s| s.unwrap_or_else(|| "NA".to_string()))
            .collect())
    }
    fn count(&self, name: &str) -> std::result::Result<i64, FactError> {
        whole_number(self.key, name, number_elt(self.lookup(name)?, 0))
    }
    fn flag(&self, name: &str) -> std::result::Result<bool, FactError> {
        let x = self.lookup(name)?;
        let given =
            (sexptype(x) != SEXPTYPE::NILSXP).then(|| unsafe { Robj::from_sexp(x) }.as_bool());
        rtemis_r8::diagnostic::messages::flag_of(self.key, name, given)
    }
    fn one_string(&self, name: &str) -> std::result::Result<Option<String>, FactError> {
        let x = self.lookup(name)?;
        Ok(crate::utf8::one(&unsafe { Robj::from_sexp(x) }))
    }
    fn optional_string(&self, name: &str) -> std::result::Result<Option<String>, FactError> {
        // `fact_text()` writes R's `NA` of every type, and the string "NA",
        // as "NA".
        let x = self.lookup(name)?;
        let text = fact_text(self.key, name, x)?;
        let na = text == "NA" && (sexptype(x) != SEXPTYPE::STRSXP || string_elt(x, 0).is_none());
        Ok((!na && !text.is_empty()).then_some(text))
    }
    fn optional_strings(&self, name: &str) -> std::result::Result<Vec<Option<String>>, FactError> {
        let x = self.lookup(name)?;
        let problem = match sexptype(x) {
            SEXPTYPE::STRSXP | SEXPTYPE::NILSXP => None,
            _ if crate::rview::inherits(x, "factor") => Some(FactProblem::Factor),
            _ => Some(FactProblem::NotStrings),
        };
        if let Some(p) = problem {
            return Err(FactError::new(self.key, name, p));
        }
        Ok(crate::rview::strings(x)
            .into_iter()
            .map(|s| s.map(|s| s.into_owned()))
            .collect())
    }
    fn counts(&self, name: &str) -> std::result::Result<Vec<i64>, FactError> {
        let x = self.lookup(name)?;
        (0..xlen(x))
            .map(|i| whole_number(self.key, name, number_elt(x, i)))
            .collect()
    }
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

/// The record of the message `key`, from its typed facts, with the function
/// that refused where the facts name it ([`function_of()`]).
fn record(key: &str, f: &Facts) -> Result<rtemis_r8::diagnostic::Diagnostic> {
    let d = record_without_function(key, f)?;
    Ok(d.with_function(function_of(key, f)?))
}

/// The record of a value's problems at the site of `key`
/// (`rtemis_r8::diagnostic::problems::record()`), from the context that the
/// core reads from the facts `f` and the objects given (`inputs`), which the
/// binding describes ([`crate::value_errors::Given`]).
fn value_problems(key: &str, f: &Facts) -> Result<rtemis_r8::diagnostic::Diagnostic> {
    use rtemis_r8::diagnostic::problems::{Context, Site, record};
    use rtemis_r8::rules::TypeLookup;
    let site = Site::of_code(key).ok_or_else(|| MessageRefusal::Key(key.to_string()))?;
    // The problems as the binding found them, which the pointer of the fact
    // `errors` holds while this record is worded (`value_errors()`), or the
    // core's record of the failure where the fact holds another object.
    let held = unsafe { Robj::from_sexp(f.get("errors")?) };
    let errors = match crate::value_errors::value_errors_of(&held) {
        Ok(errors) => errors,
        Err(d) => return Ok(*d),
    };
    let mut context = Context::of_facts(site, f)?;
    // The suggestions of the site that the binding found with the problems
    // come before the texts that R passes.
    let held_closing = crate::value_errors::site_suggestions_of(&held);
    context.closing.splice(0..0, held_closing);
    let docs = crate::declare::registry().snapshot();
    let lookup: &dyn TypeLookup = &*docs;
    Ok(record(
        errors,
        &context,
        &crate::value_errors::Given::of(f),
        lookup,
        &rtemis_r8::problem::RSyntax,
    ))
}

/// The keys of the group of a table function's call that failed, as the core
/// names a group (`` `k` = "a", `n` = 2 ``, [`crate::table::group_shown()`]),
/// from the facts `table`, `by`, and the group's first row from 1, `row`;
/// `None` without keys or row.
fn group_text(f: &Facts) -> Result<Option<String>> {
    let by = f.strings("by")?;
    let row = crate::rview::number_elt(f.get("row")?, 0).filter(|r| r.is_finite() && *r >= 1.0);
    let (false, Some(row)) = (by.is_empty(), row) else {
        return Ok(None);
    };
    let by: Vec<&str> = by.iter().map(String::as_str).collect();
    Ok(crate::table::group_shown(
        f.get("table")?,
        &by,
        row as usize - 1,
    ))
}

/// The record of a relation, an operation, or a called function
/// (`rtemis_r8::diagnostic::relations`), where `key` names one.
fn relation_record(key: &str, f: &Facts) -> Result<Option<rtemis_r8::diagnostic::Diagnostic>> {
    use rtemis_r8::diagnostic::relations::{
        Called, CalledAt, ColumnOf, IndexForm, MapNeed, Operation, OperationRefused, Relation,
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
        "rule_with_when" => Relation::RuleWithWhen {
            operator: f.text("operator")?,
            is_after: f.flag("is_after")?,
            received: received()?,
        },
        "coalesce_outside_rule" => Relation::CoalesceOutsideRule {
            is_replacement: f.flag("is_replacement")?,
            received: received()?,
        },
        "package_not_installed" => Relation::PackageNotInstalled {
            package: f.text("package")?,
            received: received()?,
        },
        "json_not_utf8" => Relation::JsonNotUtf8 {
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
                through: f.strings("through").unwrap_or_default(),
            }
        }
        "type_object_not_loaded" => {
            let type_name = f.text("type_name")?;
            Relation::TypeObjectNotLoaded {
                received: Received {
                    class: Some(type_name.clone()),
                    ..Received::of(Object::Value)
                },
                package: crate::declare::unregistered_package(&type_name),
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
                    rtemis_r8::diagnostic::relations::unmatched_received(
                        &arguments,
                        &rtemis_r8::problem::RSyntax,
                    )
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
        "from_impl_result" => {
            let impl_key = rtemis_r8::ir::ImplKey::parse(&f.text("key")?)
                .map_err(|_| FactError::new(key, "key", FactProblem::Unknown))?;
            Relation::from_impl_result(&impl_key, received()?)
        }
        "column_name_unquoted" => Relation::IndexReadsColumn {
            names: f.strings("names")?,
            form: IndexForm::of_facts(f)?,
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
            let at = rtemis_r8::report::ProblemsAt::Error;
            let lines = crate::report::report_lines(f.get("report")?, 20, at);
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
            if let Some(operation) = Operation::from_code(key) {
                // The guard of another attribute gives its function alone.
                if operation == Operation::AttrSetOfValue && f.get("to").is_ok() {
                    return Ok(Some(Diagnostic::condition(&names_set(f)?, &s)));
                }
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
            if let Ok(x) = f.get("cause_suggestion") {
                let given = unsafe { Robj::from_sexp(x) };
                (d.suggestions).extend(crate::diagnostic::suggestion_of(&given));
            }
            return Ok(Some(d));
        }
    };
    Ok(Some(Diagnostic::refusal(&relation, &s)))
}

/// The refusal of an assignment of the names of a value, whose facts hold its
/// names and those given.
fn names_set(f: &Facts) -> Result<rtemis_r8::diagnostic::relations::NamesSet> {
    use rtemis_r8::ir::TypeDef;
    use rtemis_r8::name::QualifiedName;
    use rtemis_r8::rules::TypeLookup;
    let table = f.optional_text("table")?.map(|name| {
        let docs = crate::declare::registry().snapshot();
        let found = QualifiedName::parse(&name).ok();
        let columns = match found.as_ref().and_then(|q| docs.find(q)) {
            Some(TypeDef::Table(d)) => d.columns.iter().map(|c| c.name.to_string()).collect(),
            _ => Vec::new(),
        };
        (name, columns)
    });
    let given = f.strings_na("to")?;
    let renamed = (f.strings("from")?.into_iter().zip(given))
        .filter_map(|(a, b)| b.filter(|b| *b != a).map(|b| (a, b)))
        .collect();
    let what = f.text("what")?;
    Ok(rtemis_r8::diagnostic::relations::NamesSet {
        what,
        table,
        renamed,
    })
}

/// The record of the message `key`, without the function of [`record()`].
fn record_without_function(key: &str, f: &Facts) -> Result<rtemis_r8::diagnostic::Diagnostic> {
    use rtemis_r8::diagnostic::Diagnostic;
    use rtemis_r8::diagnostic::facts::{
        DryRunCall, EmptyPath, LeavesStale, NotByName, OneArgument, RavenInput, UnknownColumn,
    };
    use rtemis_r8::diagnostic::tables::ExpressionNoValue;
    let s = rtemis_r8::problem::RSyntax;
    if let Some(d) = rtemis_r8::diagnostic::messages::from_facts(key, f, &s)
        .or_else(|| rtemis_r8::diagnostic::tables::internal_from_facts(key, f, &s))
        .or_else(|| rtemis_r8::diagnostic::tables::serialized_from_facts(key, f, &s))
    {
        return d.map_err(MessageRefusal::from);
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
                        .ok_or_else(|| FactError::new(key, "cause", FactProblem::Unknown))?,
                    no_rows: f.flag("no_rows")?,
                    guarded: f.optional_text("guarded")?,
                },
                &s,
            ));
        }
        "path_empty" => {
            return Ok(Diagnostic::refusal(
                &EmptyPath {
                    argument: f.optional_text("argument")?.unwrap_or("file".to_string()),
                    is_directory: f.optional_text("kind")?.as_deref() == Some("directory"),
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
            let each: Vec<Robj> = each
                .as_list()
                .map(|l| l.values().collect())
                .unwrap_or_default();
            same_lengths(
                key,
                &[
                    ("params", names.len()),
                    ("takes", takes.len()),
                    ("names", named.len()),
                    ("defaults", defaults.len()),
                    ("each", each.len()),
                ],
            )?;
            let mut parameters = Vec::with_capacity(names.len());
            for (i, name) in names.into_iter().enumerate() {
                let t = match takes[i].as_str() {
                    "name" => Takes::Name(named[i].clone()),
                    "each" => Takes::Each(
                        crate::irde::from_r::<rtemis_r8::ir::Logic>(unsafe { each[i].get() })
                            .map_err(|_| FactError::new(key, "each", FactProblem::NotExpression))?,
                    ),
                    "logical" => Takes::Constant(Constant::Logical),
                    "integer" => Takes::Constant(Constant::Integer),
                    "double" => Takes::Constant(Constant::Double),
                    "character" => Takes::Constant(Constant::Character),
                    _ => Takes::Other,
                };
                parameters.push(Parameter {
                    name,
                    takes: t,
                    default: defaults[i].clone(),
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
    Err(MessageRefusal::Key(key.to_string()))
}

/// The record of the message `key`, an error, a warning, or information, with
/// the facts it names, as the list from which R raises its condition. A
/// request that the core refuses, a key outside the catalog, a fact that
/// differs from the message's declaration, or a severity other than the
/// entry's, gives the record of the code `internal`, whose cause states the
/// refusal, as the core words it (`MessageRefusal::record()`).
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
fn r8_message(key: &str, facts: List, severity: &str) -> List {
    let facts = Facts::of(key, facts.into());
    let raised = Severity::from_name(severity).unwrap_or(Severity::Error);
    let d = record(key, &facts).and_then(|d| MessageRefusal::check_severity(key, d, raised));
    crate::diagnostic::record_r(&d.unwrap_or_else(|r| r.record(&rtemis_r8::problem::RSyntax)))
}

/// The refusal of the message `key`, an error, with the facts `facts` by
/// name, as a body of R8 in Rust leaves it (`crate::exports::refuse()`): an
/// object of class `r8_refused`, whose record R raises as `r8_fail()` raises
/// the message; the record of the code `internal` where the core refuses the
/// request, as in [`r8_message()`].
pub(crate) fn refusal_of(key: &str, facts: List) -> Robj {
    let facts = Facts::of(key, facts.into());
    let d = record(key, &facts).unwrap_or_else(|r| r.record(&rtemis_r8::problem::RSyntax));
    crate::table::refusal(&d)
}

extendr_module! {
    mod errors;
    fn r8_message;
}

#[cfg(test)]
mod tests {
    use super::as_character;

    use rtemis_r8::diagnostic::catalog;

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
    /// with `warn_`, and `r8_fail()` an error.
    #[test]
    fn each_key_has_one_severity() {
        let dir = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../R");
        let mut warnings = std::collections::HashSet::new();
        let mut errors = std::collections::HashSet::new();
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
                record(k),
                "R names `{k}`, which is not a message of the catalog"
            );
        }
        for k in &errors {
            assert!(
                !k.starts_with("warn_") && !k.starts_with("info_"),
                "r8_fail() raises `{k}`, a key of a warning"
            );
            assert!(
                record(k),
                "R names `{k}`, which is not a message of the catalog"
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
            assert_eq!(as_character(x), want, "{x}");
        }
    }
}
