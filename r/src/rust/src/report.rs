//! The report of a check: a table held against a type, rules, or both, as R
//! vectors.

use extendr_api::prelude::*;
use extendr_api::{Error, Result, SEXP};
use extendr_ffi::SEXPTYPE;
use rtemis_r8::diagnostic::facts::{Takes, WrongKind};
use rtemis_r8::diagnostic::tables::{Altered, Internal, ObjectAltered};
use rtemis_r8::ir::{ColumnDef, FieldType, RuleDef, TypeDef};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::{RSyntax, ValuesHidden};
use rtemis_r8::report::{Line, ProblemText, ProblemsAt, Texts, check_rules, check_table};
use rtemis_r8::rules::TypeLookup;

use crate::declare::registry;
use crate::rview::{RView, hides_values, is_null, sexptype, xlen};

fn fail(m: impl Into<String>) -> Error {
    Error::Other(m.into())
}

/// A report as R vectors: `rows`, the number of rows; of each line, `rule`,
/// `kind`, `requirement`, `description`, `checked`, `failed`, `missing`, and `errors`;
/// and of each problem, `rule`, `kind`, `row`, `columns`, `found`, `code`, and `message`, as
/// [`Texts`] words them. `rules` are the rules that the report's lines name,
/// and `columns` the declared columns. `options(r8.show_values = FALSE)` hides the
/// content of every value found.
fn report_to_list(rows: u64, lines: &[Line], rules: &[RuleDef], columns: &[ColumnDef]) -> Robj {
    let s = ValuesHidden {
        syntax: &RSyntax,
        hidden: hides_values(),
    };
    let texts = Texts::of(lines, rules, columns, &s);
    let mut counts: [Vec<f64>; 4] = Default::default();
    for l in lines {
        for (to, n) in counts
            .iter_mut()
            .zip([l.checked, l.failed, l.missing, l.errors])
        {
            to.push(n as f64);
        }
    }
    let row: Doubles = lines
        .iter()
        .flat_map(|l| &l.problems)
        .map(|p| p.row.map_or(Rfloat::na(), |r| Rfloat::from(r as f64 + 1.0)))
        .collect();
    let [checked, failed, missing, errors] = counts;
    let lines: Robj = list!(
        rule = texts
            .lines
            .iter()
            .map(|l| l.rule.as_str())
            .collect::<Vec<_>>(),
        kind = texts
            .lines
            .iter()
            .map(|l| l.kind.as_str())
            .collect::<Vec<_>>(),
        requirement = texts
            .lines
            .iter()
            .map(|l| l.requirement.as_str())
            .collect::<Vec<_>>(),
        description = texts
            .lines
            .iter()
            .map(|l| l.description.as_deref())
            .collect::<Vec<_>>(),
        checked = checked,
        failed = failed,
        missing = missing,
        errors = errors
    )
    .into();
    let of = |f: fn(&ProblemText) -> &str| texts.problems.iter().map(f).collect::<Vec<_>>();
    let problems: Robj = list!(
        rule = of(|p| &p.rule),
        kind = of(|p| p.kind.as_str()),
        row = row,
        columns = of(|p| &p.columns),
        found = of(|p| &p.found),
        code = of(|p| p.code),
        message = of(|p| &p.message)
    )
    .into();
    list!(rows = rows as f64, lines = lines, problems = problems).into()
}

/// `(value, lookup) -> columns`: the declared columns of the type of an R8 table,
/// whose `sensitive` ones a report withholds; `None` where the value is of
/// another declaration than the registered one.
fn own_columns(x: SEXP, lookup: &dyn TypeLookup) -> Option<&[ColumnDef]> {
    let id = crate::value::id(x)?;
    if !crate::value::current(id) && !crate::value::is_unchecked(x) {
        return None;
    }
    let q = QualifiedName::parse(&crate::value::type_name_of(id)?).ok()?;
    match lookup.find(&q)? {
        TypeDef::Table(t) => Some(&t.columns[..]),
        _ => None,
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
/// @param value An R8 table, or `NULL`.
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
        let (view, own) = if is_null(unsafe { value.get() }) {
            (RView::Draft(xs, "", None), Some(&[][..]))
        } else {
            let x = unsafe { value.get() };
            (RView::Whole(x), own_columns(x, lookup))
        };
        let given = match crate::reader::rules(unsafe { rules.get() }, "/rules") {
            Ok(r) => r,
            Err(p) => {
                return Ok(crate::table::refusal(
                    &ObjectAltered {
                        object: Altered::Rule,
                        why: p.message_in(&RSyntax),
                        received: crate::diagnostic::received_of(unsafe { rules.get() }),
                    }
                    .record(&RSyntax),
                ));
            }
        };
        let done = if is_null(unsafe { r#type.get() }) {
            check_rules(view, own, &given, lookup, limit)
                .map(|(rows, lines)| report_to_list(rows, &lines, &given, &[]))
        } else {
            let ty = crate::fieldtype::field_type(unsafe { r#type.get() })
                .map_err(|e| fail(e.to_string()))?;
            let (columns, open, declared) = match &ty {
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
            let all: Vec<_> = declared.into_iter().chain(given).collect();
            let units = crate::table::units_of(unsafe { value.get() });
            let unit_of = |name: &str| units.get(name).cloned();
            check_table(view, own, &unit_of, &columns, open, &all, lookup, limit)
                .map(|(rows, lines)| report_to_list(rows, &lines, &all, &columns))
        };
        match done {
            Ok(report) => Ok(report),
            Err(f) => Ok(crate::table::refusal(
                &Internal {
                    check: "the columns of the table".to_string(),
                }
                .record(&f.message(), &RSyntax),
            )),
        }
    })
}

/// The lines of a value of `R8::Report`, `x` (`rtemis_r8::report::summary_lines()`),
/// from its fields `rows` and `type` and its tables `rules` and `problems`, with
/// at most `most` rules and the problems found `at` a place.
pub(crate) fn report_lines(x: SEXP, most: usize, at: ProblemsAt) -> Vec<String> {
    use crate::rview::{int_elt, list_member, number_elt, strings};
    use rtemis_r8::report::{Count, LineKind, Listed, summary_lines};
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
    let kinds = |t: SEXP| -> Vec<LineKind> {
        text(t, LineKind::COLUMN)
            .iter()
            .map(|k| LineKind::of(k))
            .collect()
    };
    let (names, requirement) = (text(rules_t, "rule"), text(rules_t, "requirement"));
    let (kind, description) = (kinds(rules_t), text(rules_t, "description"));
    let n = names.len();
    let (checked, failed) = (counts(rules_t, "checked", n), counts(rules_t, "failed", n));
    let (errors, missing) = (counts(rules_t, "errors", n), counts(rules_t, "missing", n));
    let rules: Vec<Count> = (0..n)
        .map(|k| Count {
            rule: names[k].clone(),
            kind: kind.get(k).copied().unwrap_or_default(),
            requirement: requirement.get(k).cloned().unwrap_or_default(),
            description: description.get(k).cloned(),
            checked: checked[k],
            failed: failed[k],
            errors: errors[k],
            missing: missing[k],
        })
        .collect();
    let problems_t = list_member(x, "problems").unwrap_or(x);
    let (rule, message) = (text(problems_t, "rule"), text(problems_t, "message"));
    let kind = kinds(problems_t);
    let row = list_member(problems_t, "row")
        .filter(|&v| sexptype(v) == SEXPTYPE::INTSXP && xlen(v) == rule.len());
    let problems: Vec<Listed> = (0..rule.len())
        .map(|i| Listed {
            rule: rule[i].clone(),
            kind: kind.get(i).copied().unwrap_or_default(),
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
        .and_then(crate::rview::first_string)
        .map(|s| s.into_owned());
    summary_lines(rows, of.as_deref(), &rules, &problems, most, at, &RSyntax)
}

/// The text of a value of `R8::Report` (`rtemis_r8::report::summary_text()`).
///
/// @param x A value of `R8::Report`.
/// @return List: The parts of an `r8_text`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_report_text(x: Robj) -> List {
    let lines = report_lines(unsafe { x.get() }, 20, ProblemsAt::Report);
    crate::text::text_to_r(&rtemis_r8::report::summary_text(&lines))
}

extendr_module! {
    mod report;
    fn r8_report;
    fn r8_report_text;
}
