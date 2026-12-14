//! A check of a table that reports what it finds: how many rows satisfy each
//! column's type and each rule, and the rows that do not.
//!
//! A report reads every row and refuses nothing. [`check_rules`] holds a table
//! against rules, and [`check_table`] against the columns and the rules of a
//! type; a rule is read where the columns it names read, whatever their cells.

use std::collections::HashMap;

use crate::access::{Access, Form};
use crate::ir::{Column, ColumnDef, RuleDef};
use crate::rules::fault::{Part, name, phrase};
use crate::rules::{Among, Diagnosis, Fault, Held, RowRule, RuleError, Shape, TypeLookup};
use crate::validate::{RuleCache, ValueError, check_column};

/// What a line of a report is of.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Of {
    /// A column of the type, or one that the type does not admit.
    Column(String),
    /// The rule at a position.
    Rule(usize),
}

/// What a check found of a column or a rule.
#[derive(Debug, Clone)]
pub struct Line {
    /// The column or the rule.
    pub of: Of,
    /// The rows read: 0 where the column or the rule was not read.
    pub checked: u64,
    /// The rows that do not satisfy it.
    pub failed: u64,
    /// The rows where a rule has no answer.
    pub missing: u64,
    /// The rows where a rule is an error, such as a division by zero.
    pub errors: u64,
    /// The first problems.
    pub problems: Vec<Problem>,
}

impl Line {
    fn new(of: Of) -> Line {
        Line {
            of,
            checked: 0,
            failed: 0,
            missing: 0,
            errors: 0,
            problems: Vec::new(),
        }
    }
}

/// A problem of a row, or of a column or a rule as a whole.
#[derive(Debug, Clone)]
pub struct Problem {
    /// The row, from 0.
    pub row: Option<u64>,
    /// The columns read.
    pub columns: Vec<String>,
    /// What was found.
    pub kind: Kind,
}

/// What a problem is.
#[derive(Debug, Clone)]
pub enum Kind {
    /// A value that a column's type does not admit.
    Value(Box<ValueError>),
    /// A rule that is false, with the values that it reads.
    Violation(Diagnosis),
    /// A rule that is an error, with the values that it reads.
    Error(&'static str, Diagnosis),
    /// A rule that does not fit the columns.
    Unread(Vec<RuleError>),
}

/// The rows of `table` held against `rules`, with at most `limit` problems for
/// each: the number of rows, and a line for each rule.
pub fn check_rules<'a, A: Access<'a>>(
    table: A,
    rules: &[RuleDef],
    lookup: &dyn TypeLookup,
    limit: usize,
) -> Result<(u64, Vec<Line>), Form> {
    let t = table.table::<ColumnDef>(&[], true)?;
    let meta = table.table_metadata::<ColumnDef>(&[], &t)?;
    let held = Held::<A, ColumnDef>::new(&[], table, &t, &meta);
    let lines = rules
        .iter()
        .enumerate()
        .map(|(i, r)| {
            let rule = RowRule::report(r, &held, lookup);
            rule_line(i, rule, table, t.rows, limit)
        })
        .collect();
    Ok((t.rows, lines))
}

/// The columns of `table` held against the declared `columns`, and its rows
/// against `rules`, with at most `limit` problems for each: the number of rows, and
/// a line for each declared column, for each column that the type does not admit,
/// and for each rule. `unit_of` gives the unit of a column of `table` by its
/// name, which is held against the declared one
/// ([`crate::metadata::unit_problem`]).
pub fn check_table<'a, A: Access<'a>, C: Column>(
    table: A,
    unit_of: &dyn Fn(&str) -> Option<String>,
    columns: &[C],
    open: bool,
    rules: &[RuleDef],
    lookup: &dyn TypeLookup,
    limit: usize,
) -> Result<(u64, Vec<Line>), Form> {
    let t = table.table(columns, open)?;
    let mut cache = RuleCache::new();
    let mut lines = Vec::new();
    // Whether each column reads.
    let mut reads: HashMap<&str, bool> = HashMap::new();
    let fact = |of: &str, code: &'static str, message: String| {
        let error = ValueError {
            code,
            message,
            ..Default::default()
        };
        Problem {
            row: None,
            columns: vec![of.to_string()],
            kind: Kind::Value(Box::new(error)),
        }
    };
    for c in columns {
        let f = c.field();
        let name = f.name.as_str();
        let mut line = Line::new(Of::Column(name.to_string()));
        let mut of = t.columns.iter().filter(|(k, _)| k == name);
        match (of.next(), of.next()) {
            (None, _) if !c.is_required() => {}
            (None, _) => {
                reads.insert(name, false);
                let p = fact(name, "missing_column", "is required".to_string());
                line.problems.push(p);
            }
            (Some(_), Some(_)) => {
                reads.insert(name, false);
                line.problems.push(fact(
                    name,
                    "duplicate_column",
                    "names two columns".to_string(),
                ));
            }
            (Some((_, cells)), None) => {
                let found = check_column(
                    name,
                    &f.ty,
                    c.unique(),
                    *cells,
                    t.rows,
                    lookup,
                    &mut cache,
                    limit,
                );
                reads.insert(name, found.read);
                if found.read {
                    line.checked = t.rows;
                    line.failed = found.rows;
                }
                let unit = f.unit.as_ref().and_then(|_| unit_of(name));
                line.problems = crate::metadata::unit_problem(unit.as_deref(), c)
                    .into_iter()
                    .chain(found.errors)
                    .map(|e| Problem {
                        row: match e.segments.last() {
                            Some(crate::problem::Segment::Element(i, _)) => Some(*i),
                            _ => None,
                        },
                        columns: vec![name.to_string()],
                        kind: Kind::Value(Box::new(e)),
                    })
                    .collect();
            }
        }
        lines.push(line);
    }
    let meta = table.table_metadata(columns, &t)?;
    for (i, (k, cells)) in t.columns.iter().enumerate() {
        if columns.iter().any(|c| c.field().name.as_str() == &**k) {
            continue;
        }
        let problem = if !open {
            Some(fact(
                k,
                "unknown_column",
                "is not a column of the type".into(),
            ))
        } else {
            crate::access::column_type(&meta, i, k, None, table, *cells)
                .err()
                .map(|f| fact(k, f.code, f.into_message()))
        };
        if let Some(p) = problem {
            let mut line = Line::new(Of::Column(k.to_string()));
            line.problems.push(p);
            lines.push(line);
        }
    }
    for (i, r) in rules.iter().enumerate() {
        // A rule reads the columns that read; one that is absent is missing.
        let rule = RowRule::report(r, &columns, lookup).and_then(|rule| {
            let lost = rule
                .columns()
                .find(|c| reads.get(c) == Some(&false))
                .map(str::to_string);
            match lost {
                Some(c) => {
                    let (code, fault) = if t.columns.iter().any(|(k, _)| **k == *c) {
                        (
                            "column_type",
                            Fault::wrong(
                                Shape::Form,
                                "a rule",
                                "reads",
                                "columns whose cells read",
                            )
                            .found(phrase![
                                "column ",
                                name(c.as_str()),
                                ", whose cells do not read"
                            ]),
                        )
                    } else {
                        (
                            "rule_field",
                            Fault::unknown(&c, Among::Columns, t.columns.iter().map(|(k, _)| &**k)),
                        )
                    };
                    Err(vec![RuleError::new(code, "", fault)])
                }
                None => Ok(rule),
            }
        });
        lines.push(rule_line(i, rule, table, t.rows, limit));
    }
    Ok((t.rows, lines))
}

fn rule_line<'a, A: Access<'a>>(
    index: usize,
    rule: Result<RowRule, Vec<RuleError>>,
    table: A,
    rows: u64,
    limit: usize,
) -> Line {
    let mut line = Line::new(Of::Rule(index));
    let unread = |errors: Vec<RuleError>| Problem {
        row: None,
        columns: Vec::new(),
        kind: Kind::Unread(errors),
    };
    let rule = match rule {
        Ok(rule) => rule,
        Err(errors) => {
            line.problems.push(unread(errors));
            return line;
        }
    };
    match rule.tally(table, rows as usize, limit) {
        Ok(t) => {
            line.checked = t.checked;
            line.failed = t.failed;
            line.missing = t.missing;
            line.errors = t.errors;
            line.problems = t
                .found
                .into_iter()
                .map(|(row, error, d)| Problem {
                    row: row.map(|r| r as u64),
                    columns: rule.columns().map(str::to_string).collect(),
                    kind: match error {
                        Some(e) => Kind::Error(e.text(), d),
                        None => Kind::Violation(d),
                    },
                })
                .collect();
        }
        Err(message) => line.problems.push(unread(vec![RuleError::new(
            "rule_error",
            "",
            Fault::wrong(
                Shape::Form,
                "the table",
                "is",
                "a table whose cells the rule reads",
            )
            .found(Part::Cause(message)),
        )])),
    }
    line
}

/// The counts of a rule or a column of a report, as its table `rules` holds
/// them.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Count {
    /// The rule's ID, or the column.
    pub rule: String,
    /// The rows read: 0 where it was not read.
    pub checked: u64,
    /// The rows that do not satisfy it.
    pub failed: u64,
    /// The rows where a rule is an error.
    pub errors: u64,
    /// The rows where a rule has no answer.
    pub missing: u64,
}

/// A problem that a report lists, as its table `problems` holds it.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Listed {
    /// The rule's ID, or the column.
    pub rule: String,
    /// What was found.
    pub message: String,
    /// The row, from 1.
    pub row: Option<u64>,
}

/// A whole number with a comma between each group of three digits:
/// `1,234,567`.
fn big(n: u64) -> String {
    let digits = n.to_string();
    let mut out = String::with_capacity(digits.len() + digits.len() / 3);
    for (i, c) in digits.chars().enumerate() {
        if i > 0 && (digits.len() - i).is_multiple_of(3) {
            out.push(',');
        }
        out.push(c);
    }
    out
}

/// `1 row` or `n rows`.
fn rows_text(n: u64) -> String {
    format!("{}{}", big(n), if n == 1 { " row" } else { " rows" })
}

/// The lines of a report of `rows` rows, the counts `rules`, and the problems
/// `problems` that it lists: a headline of the rows checked and of the rules or
/// checks that hold, of the type `of` where a type was checked, `8 rows
/// checked: 1 of 3 rules holds`; a line for each rule, those that do not hold
/// first where there are more than `most`, with the rows where it fails or
/// errs and their first rows, then the rows where it has no answer; the number
/// of the others; and the number of the problems listed.
pub fn summary_lines(
    rows: u64,
    of: Option<&str>,
    rules: &[Count],
    problems: &[Listed],
    most: usize,
) -> Vec<String> {
    let n = rules.len();
    let unread: Vec<bool> = rules
        .iter()
        .map(|r| r.checked == 0 && problems.iter().any(|p| p.rule == r.rule))
        .collect();
    // A problem of the column as a whole, such as its unit, beside cells that
    // each hold.
    let whole: Vec<bool> = rules
        .iter()
        .map(|r| {
            (r.checked > 0 && r.failed == 0 && r.errors == 0)
                && problems.iter().any(|p| p.rule == r.rule)
        })
        .collect();
    let holds: Vec<bool> = rules
        .iter()
        .zip(unread.iter().zip(&whole))
        .map(|(r, (u, w))| r.failed == 0 && r.errors == 0 && !u && !w)
        .collect();
    let (one, many) = if of.is_none() {
        ("rule", "rules")
    } else {
        ("check", "checks")
    };
    let held = holds.iter().filter(|h| **h).count();
    let of_type = match of {
        Some(t) if n > 1 => format!(" of {t}"),
        _ => String::new(),
    };
    let status_of_all = if n == 1 {
        format!(
            "the {one} {}",
            if held == 1 { "holds" } else { "does not hold" }
        )
    } else if held == n {
        format!(
            "{}{many}{of_type} hold",
            if n == 2 {
                "both ".to_string()
            } else {
                format!("all {} ", big(n as u64))
            }
        )
    } else {
        format!(
            "{} of {} {many}{of_type}{}",
            big(held as u64),
            big(n as u64),
            if held == 1 { " holds" } else { " hold" }
        )
    };
    let head = format!("{} checked: {status_of_all}", rows_text(rows));
    let shown: Vec<usize> = if n > most {
        (0..n).filter(|&k| !holds[k]).take(most).collect()
    } else {
        (0..n).collect()
    };
    let status = |k: usize| -> String {
        let r = &rules[k];
        let at: Vec<&Listed> = problems.iter().filter(|p| p.rule == r.rule).collect();
        let first = at.first().map_or("", |p| p.message.as_str());
        if unread[k] {
            return format!("is not checked: {first}");
        }
        if whole[k] {
            return format!("does not hold: {first}");
        }
        let mut parts = Vec::new();
        if r.failed > 0 {
            parts.push(format!(
                "{}{}",
                rows_text(r.failed),
                if r.failed == 1 { " fails" } else { " fail" }
            ));
        }
        if r.errors > 0 {
            parts.push(format!("{} with an error", rows_text(r.errors)));
        }
        if parts.is_empty() {
            parts.push("holds".to_string());
        }
        // The rows listed are those of the failures and the errors, and follow
        // them.
        let mut out = parts.join(", ");
        let found: Vec<u64> = at.iter().filter_map(|p| p.row).collect();
        if !found.is_empty() {
            let failed = r.failed + r.errors;
            out.push_str(&format!(
                "{}{}{})",
                if failed == 1 { " (row " } else { " (rows " },
                found
                    .iter()
                    .take(3)
                    .map(|v| big(*v))
                    .collect::<Vec<_>>()
                    .join(", "),
                if failed > 3 { ", ..." } else { "" }
            ));
        }
        if r.missing > 0 {
            out.push_str(&format!(", {} without an answer", rows_text(r.missing)));
        }
        out
    };
    let width = shown
        .iter()
        .map(|&k| crate::layout::display_width(&rules[k].rule))
        .max()
        .unwrap_or(0);
    let mut lines = vec![head];
    for &k in &shown {
        let name = &rules[k].rule;
        let pad = width - crate::layout::display_width(name);
        lines.push(format!("  {name}{}  {}", " ".repeat(pad), status(k)));
    }
    let not_held = holds.iter().filter(|h| !**h).count();
    if not_held > shown.len() {
        lines.push(format!(
            "  and {} more that do not hold",
            big((not_held - shown.len()) as u64)
        ));
    }
    let listed = problems.len() as u64;
    let total: u64 = rules.iter().map(|r| r.failed + r.errors).sum();
    if listed > 0 {
        lines.push(format!(
            "  $problems lists {}{}",
            if listed < total {
                format!("{} of {}", big(listed), big(total))
            } else {
                big(listed)
            },
            if listed == 1 && total <= 1 {
                " problem"
            } else {
                " problems"
            }
        ));
    }
    lines
}

/// The text of a report's lines ([`summary_lines`]): the headline in the role of
/// a type's name, and the others as the user's text.
pub fn summary_text(lines: &[String]) -> crate::text::Text {
    use crate::text::{Line as TextLine, Role, Span, Text};
    Text {
        lines: lines
            .iter()
            .enumerate()
            .map(|(i, l)| {
                let role = if i == 0 {
                    Role::TypeName
                } else {
                    Role::UserText
                };
                TextLine::new(
                    0,
                    if l.is_empty() {
                        Vec::new()
                    } else {
                        vec![Span::new(l.clone(), role)]
                    },
                )
            })
            .collect(),
    }
}

#[cfg(test)]
mod summary_tests {
    use super::*;

    fn count(rule: &str, failed: u64) -> Count {
        Count {
            rule: rule.into(),
            checked: 10,
            failed,
            ..Count::default()
        }
    }

    /// A report names the rules that hold and those that do not, with their
    /// first rows, and counts the problems that it lists.
    #[test]
    fn a_report_counts_what_holds() {
        let rules = [count("pos", 0), count("bounded", 2)];
        let problems = [
            Listed {
                rule: "bounded".into(),
                message: String::new(),
                row: Some(3),
            },
            Listed {
                rule: "bounded".into(),
                message: String::new(),
                row: Some(1500),
            },
        ];
        assert_eq!(
            summary_lines(10, None, &rules, &problems, 20),
            vec![
                "10 rows checked: 1 of 2 rules holds",
                "  pos      holds",
                "  bounded  2 rows fail (rows 3, 1,500)",
                "  $problems lists 2 problems",
            ]
        );
        assert_eq!(
            summary_lines(1_234_567, Some("demo::T"), &rules[..1], &[], 20),
            vec!["1,234,567 rows checked: the check holds", "  pos  holds"]
        );
        assert_eq!(
            summary_lines(10, None, &[count("a", 0), count("b", 0)], &[], 20)[0],
            "10 rows checked: both rules hold"
        );
    }

    /// The rows that a line lists are those where the rule fails or errs, and
    /// follow them; the rows without an answer come after.
    #[test]
    fn the_rows_listed_follow_the_failures() {
        let rules = [Count {
            missing: 2,
            ..count("bp", 2)
        }];
        let at = |row| Listed {
            rule: "bp".into(),
            message: String::new(),
            row: Some(row),
        };
        assert_eq!(
            summary_lines(8, None, &rules, &[at(5), at(7)], 20),
            vec![
                "8 rows checked: the rule does not hold",
                "  bp  2 rows fail (rows 5, 7), 2 rows without an answer",
                "  $problems lists 2 problems",
            ]
        );
        let erring = [Count {
            errors: 1,
            missing: 1,
            ..count("bp", 1)
        }];
        assert_eq!(
            summary_lines(8, None, &erring, &[at(5), at(7)], 20)[1],
            "  bp  1 row fails, 1 row with an error (rows 5, 7), 1 row without an answer"
        );
        let unanswered = [Count {
            missing: 3,
            ..count("bp", 0)
        }];
        assert_eq!(
            summary_lines(8, None, &unanswered, &[], 20),
            vec![
                "8 rows checked: the rule holds",
                "  bp  holds, 3 rows without an answer",
            ]
        );
    }
}
