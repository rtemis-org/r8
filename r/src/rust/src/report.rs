//! The report of a check: a table held against a type, rules, or both, as R
//! vectors.
//!
//! spec: R8/raven#checks

use extendr_api::prelude::*;
use extendr_api::{Error, Result, SEXP};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::facts::{Takes, WrongKind};
use rtemis_r8::diagnostic::tables::{Altered, Internal, ObjectAltered};
use rtemis_r8::ir::{FieldType, TypeDef};
use rtemis_r8::problem::{Problem as Requirement, Syntax};
use rtemis_r8::report::{Kind, Line, Of, check_rules, check_table};
use rtemis_r8::rules::{Diagnosis, Shown, TypeLookup};
use rtemis_r8::validate::ValueError;

use crate::declare::registry;
use crate::fieldtype::in_r;
use crate::rview::{RView, is_null};
use crate::values::shown_text;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::problem::r::{r_path, shown_value};

fn fail(m: impl Into<String>) -> Error {
    Error::Other(m.into())
}

/// A report as R vectors: `rows`, the number of rows; of each line, `column`, `rule`,
/// `checked`, `failed`, `missing`, and `errors`; of each problem, `line`, `row`,
/// `columns`, `found`, `code`, and `message`; and of each computed operand of a rule,
/// `operand_of`, its problem, `operand_at`, its place in the rule's invariant, and
/// `operand`, its value.
fn report_to_list(rows: u64, lines: &[Line]) -> Result<Robj> {
    let (mut column, mut rule) = (Vec::new(), Vec::new());
    let mut counts: [Vec<f64>; 4] = Default::default();
    let (mut line, mut row) = (Vec::new(), Vec::new());
    let (mut columns, mut found, mut code, mut message) =
        (Vec::new(), Vec::new(), Vec::new(), Vec::new());
    let (mut operand_of, mut operand_at, mut operand) = (Vec::new(), Vec::new(), Vec::new());
    for (k, l) in lines.iter().enumerate() {
        let (c, r) = match &l.of {
            Of::Column(c) => (Rstr::from(c.as_str()), Rint::na()),
            Of::Rule(i) => (Rstr::na(), Rint::from(*i as i32 + 1)),
        };
        column.push(c);
        rule.push(r);
        for (to, n) in counts
            .iter_mut()
            .zip([l.checked, l.failed, l.missing, l.errors])
        {
            to.push(n as f64);
        }
        for p in &l.problems {
            line.push(k as i32 + 1);
            row.push(p.row.map_or(Rfloat::na(), |r| Rfloat::from(r as f64 + 1.0)));
            columns.push(p.columns.join(", "));
            let (f, c, m) = match &p.kind {
                Kind::Value(e) => (found_value(e, &p.columns), e.code, value_message(e)),
                Kind::Violation(d) => (read(d), "rule_violation", String::new()),
                Kind::Error(m, d) => (read(d), "rule_error", m.to_string()),
                Kind::Unread(errors) => {
                    let texts: Vec<String> = errors.iter().map(|e| in_r(&e.message)).collect();
                    let code = errors.first().map_or("rule_error", |e| e.code);
                    (String::new(), code, texts.join("; "))
                }
            };
            found.push(f);
            code.push(c);
            message.push(m);
            if let Kind::Violation(d) = &p.kind {
                for (at, s) in &d.operands {
                    if let Some(v) = shown_value(s) {
                        operand_of.push(found.len() as i32);
                        operand_at.push(at.clone());
                        operand.push(v);
                    }
                }
            }
        }
    }
    let [checked, failed, missing, errors] = counts;
    let lines: Robj = list!(
        column = column.into_iter().collect::<Strings>(),
        rule = rule.into_iter().collect::<Integers>(),
        checked = checked,
        failed = failed,
        missing = missing,
        errors = errors
    )
    .into();
    let problems: Robj = list!(
        line = line,
        row = row.into_iter().collect::<Doubles>(),
        columns = columns,
        found = found,
        code = code,
        message = message,
        operand_of = operand_of,
        operand_at = operand_at,
        operand = operand
    )
    .into();
    Ok(list!(rows = rows as f64, lines = lines, problems = problems).into())
}

/// The values that a rule reads: `dbp = 130, sbp = 118`.
fn read(d: &Diagnosis) -> String {
    let parts: Vec<String> = d
        .fields
        .iter()
        .filter_map(|(p, s)| shown_text(s, &r_path(p)))
        .collect();
    parts.join(", ")
}

/// The value found in a column: `age = 152`.
fn found_value(e: &ValueError, columns: &[String]) -> String {
    match (e.found.as_ref().and_then(shown_value), columns) {
        (Some(v), [c]) => format!("{c} = {v}"),
        _ => String::new(),
    }
}

/// What a value fails: `must be at most 130`.
fn value_message(e: &ValueError) -> String {
    let requirement = e
        .problem
        .as_ref()
        .and_then(|p: &Requirement| p.requirement(&RSyntax));
    match (requirement, &e.found) {
        // What is found of a column as a whole.
        (Some(r), Some(Shown::Kind(k))) => format!("must {r}; found {k}"),
        (Some(r), Some(f @ (Shown::Length(_) | Shown::Dim(_)))) => {
            format!("must {r}; found {}", RSyntax.shown(f))
        }
        (Some(r), _) => format!("must {r}"),
        (None, _) => match &e.problem {
            Some(Requirement::Text(t)) => t.clone(),
            _ => e.message.clone(),
        },
    }
}

/// The refusal of `type` of a check, which is no type of a table.
fn not_table_type(ty: SEXP) -> Robj {
    crate::table::refusal(
        &WrongKind {
            argument: "type".to_string(),
            takes: Takes::TableType,
            received: crate::diagnostic::received_of(ty),
        }
        .record(&RSyntax),
    )
}

/// The rows of a table held against rules, against a table type, or against both:
/// the type's columns and rules, then the rules given.
///
/// @param columns List: The columns by name.
/// @param value A value of a table, or `NULL`.
/// @param rules List of `rule()`, or `NULL`.
/// @param type An R8 table type, `type_table()`, or `NULL`.
/// @param limit Integer: The problems kept of each line.
/// @return List, as `report_to_list()` gives it, or an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_report(columns: Robj, value: Robj, rules: Robj, r#type: Robj, limit: i32) -> Result<Robj> {
    let xs: SEXP = unsafe { columns.get() };
    let limit = usize::try_from(limit).unwrap_or(0);
    crate::interrupt::interruptible(xs, || {
        let docs = registry().snapshot();
        let lookup: &dyn TypeLookup = &*docs;
        // A value's units are those of its columns.
        let view = if is_null(unsafe { value.get() }) {
            RView::Draft(xs, "", None)
        } else {
            RView::Whole(unsafe { value.get() })
        };
        let given = match crate::reader::rules(unsafe { rules.get() }, "/rules") {
            Ok(r) => r,
            Err(p) => {
                return Ok(crate::table::refusal(&Diagnostic::refusal(
                    &ObjectAltered {
                        object: Altered::Rule,
                        why: p.message,
                        received: crate::diagnostic::received_of(unsafe { rules.get() }),
                    },
                    &RSyntax,
                )));
            }
        };
        let done = if is_null(unsafe { r#type.get() }) {
            check_rules(view, &given, lookup, limit)
        } else {
            let ty = crate::fieldtype::field_type(unsafe { r#type.get() })
                .map_err(|e| fail(e.to_string()))?;
            let (columns, open, own) = match &ty {
                FieldType::Table {
                    columns,
                    open,
                    rules,
                } => (columns.to_vec(), *open, rules.to_vec()),
                FieldType::Named { name } => match lookup.find(name) {
                    Some(TypeDef::Table(t)) => (t.columns.to_vec(), t.open, t.rules.to_vec()),
                    _ => return Ok(not_table_type(unsafe { r#type.get() })),
                },
                _ => return Ok(not_table_type(unsafe { r#type.get() })),
            };
            let all: Vec<_> = own.into_iter().chain(given).collect();
            let units = crate::table::units_of(unsafe { value.get() });
            let unit_of = |name: &str| units.get(name).cloned();
            check_table(view, &unit_of, &columns, open, &all, lookup, limit)
        };
        match done {
            Ok((rows, lines)) => report_to_list(rows, &lines),
            Err(f) => Ok(crate::table::refusal(
                &Internal {
                    check: "the columns of the table".to_string(),
                }
                .record(&f.message, &RSyntax),
            )),
        }
    })
}

/// The lines of a value of `R8::Report`, `x` (`rtemis_r8::report::summary_lines()`),
/// from its fields `rows` and `type` and its tables `rules` and `problems`, with
/// at most `most` rules.
pub(crate) fn report_lines(x: SEXP, most: usize) -> Vec<String> {
    use crate::rview::{int_elt, list_member, number_elt, strings};
    use rtemis_r8::report::{Count, Listed, summary_lines};
    let text = |t: SEXP, name: &str| -> Vec<String> {
        list_member(t, name)
            .map(|v| {
                strings(v)
                    .into_iter()
                    .map(|s| s.map(|s| s.into_owned()).unwrap_or_default())
                    .collect()
            })
            .unwrap_or_default()
    };
    let counts = |t: SEXP, name: &str, n: usize| -> Vec<u64> {
        let v = list_member(t, name);
        (0..n)
            .map(|i| {
                v.and_then(|v| number_elt(v, i))
                    .filter(|x| x.is_finite() && *x >= 0.0)
                    .map_or(0, |x| x as u64)
            })
            .collect()
    };
    let rules_t = list_member(x, "rules").unwrap_or(x);
    let names = text(rules_t, "rule");
    let n = names.len();
    let (checked, failed) = (counts(rules_t, "checked", n), counts(rules_t, "failed", n));
    let (errors, missing) = (counts(rules_t, "errors", n), counts(rules_t, "missing", n));
    let rules: Vec<Count> = (0..n)
        .map(|k| Count {
            rule: names[k].clone(),
            checked: checked[k],
            failed: failed[k],
            errors: errors[k],
            missing: missing[k],
        })
        .collect();
    let problems_t = list_member(x, "problems").unwrap_or(x);
    let (rule, message) = (text(problems_t, "rule"), text(problems_t, "message"));
    let row = list_member(problems_t, "row");
    let problems: Vec<Listed> = (0..rule.len())
        .map(|i| Listed {
            rule: rule[i].clone(),
            message: message.get(i).cloned().unwrap_or_default(),
            row: row
                .map(|v| int_elt(v, i))
                .filter(|r| *r != i32::MIN && *r > 0)
                .map(|r| r as u64),
        })
        .collect();
    let rows = list_member(x, "rows")
        .and_then(|v| number_elt(v, 0))
        .filter(|v| v.is_finite() && *v >= 0.0)
        .map_or(0, |v| v as u64);
    let of = list_member(x, "type")
        .filter(|v| !is_null(*v))
        .and_then(|v| crate::rview::string_elt(v, 0))
        .map(|s| s.into_owned());
    summary_lines(rows, of.as_deref(), &rules, &problems, most)
}

/// The text of a value of `R8::Report` (`rtemis_r8::report::summary_text()`).
///
/// @param x A value of `R8::Report`.
/// @return List: The parts of an `r8_text`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_report_text(x: Robj) -> List {
    let lines = report_lines(unsafe { x.get() }, 20);
    crate::text::text_to_r(&rtemis_r8::report::summary_text(&lines))
}

extendr_module! {
    mod report;
    fn r8_report;
    fn r8_report_text;
}
