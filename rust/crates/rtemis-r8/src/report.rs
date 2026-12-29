//! A check of a table that reports what it finds: how many rows satisfy each
//! column's type and each rule, and the rows that do not.
//!
//! A report reads every row and refuses nothing. [`check_rules`] holds a table
//! against rules, and [`check_table`] against the columns and the rules of a
//! type; a rule is read where the columns it names read, whatever their cells.

use std::collections::{HashMap, HashSet};

use crate::access::{Access, Form, Table};
use crate::ir::notation::notation;
use crate::ir::{Column, ColumnDef, RuleDef};
use crate::message::{group_digits, pluralize};
use crate::metadata::TableMetadata;
use crate::problem::{Segment, Syntax};
use crate::rules::Shown;
use crate::rules::fault::{Part, name, phrase};
use crate::rules::text::text_in;
use crate::rules::{Among, Diagnosis, Fault, Held, RowRule, RuleError, Shape, TypeLookup};
use crate::validate::{Options, RuleCache, ValueError, check_column};

/// What a line of a report is of.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Of {
    /// A column of the type, or one that the type does not admit.
    Column(String),
    /// The rule at a position.
    Rule(usize),
}

/// Whether a line or a problem of a report is a column's or a rule's: the column
/// [`LineKind::COLUMN`] of the report's tables, by which a rule that has the name of a column is told from it.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash)]
pub enum LineKind {
    /// A column's.
    #[default]
    Column,
    /// A rule's.
    Rule,
}

impl LineKind {
    /// The name of the column that holds the kind in the tables `rules` and `problems`.
    pub const COLUMN: &str = "kind";

    /// The word of the report's tables in every host: `column` or `rule`.
    pub fn as_str(self) -> &'static str {
        match self {
            LineKind::Column => "column",
            LineKind::Rule => "rule",
        }
    }

    /// The kind that the word `s` of a report's table names; a column's for another word.
    pub fn of(s: &str) -> LineKind {
        if s == LineKind::Rule.as_str() {
            LineKind::Rule
        } else {
            LineKind::Column
        }
    }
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
    /// A rule that is an error, by its cause, with the values that it reads.
    Error(crate::rules::Undefined, Diagnosis),
    /// A rule that does not fit the columns.
    Unread(Vec<RuleError>),
}

/// The texts of a report's lines and problems in a host's syntax: the columns
/// of the tables `rules` and `problems` of `R8::Report` that a host words.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Texts {
    /// The texts of each line, in order.
    pub lines: Vec<LineText>,
    /// The texts of each problem, in the order of the lines.
    pub problems: Vec<ProblemText>,
}

/// The texts of a line of a report.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct LineText {
    /// The rule's ID, `rule k` for the rule at position `k` from 1 without
    /// one, or the column.
    pub rule: String,
    /// Which of the two the line is of.
    pub kind: LineKind,
    /// The rule's text, with `when` and its condition, the notation of the
    /// declared column's type, or `""` for a column that the type does not
    /// declare.
    pub requirement: String,
    /// The whole description of a rule that has one.
    pub description: Option<String>,
}

/// The texts of a problem of a report.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ProblemText {
    /// The rule or the column of the problem's line ([`LineText::rule`]).
    pub rule: String,
    /// Which of the two the problem is of.
    pub kind: LineKind,
    /// The columns read, `dbp, sbp`.
    pub columns: String,
    /// What was found: a column's value, `age = 152`, or the values that a
    /// rule reads with its computed operands, `dbp = 130, sbp = 118,
    /// mean(x) = 4`.
    pub found: String,
    /// The code: the value's, `rule_violation`, or `rule_error`.
    pub code: &'static str,
    /// What the value or the rule fails: the requirement of a value, `must be
    /// at most 130`; a violated rule's description, or its text without one;
    /// and a rule's error after the rule's text where the rule read values.
    pub message: String,
}

impl Texts {
    /// The texts of `lines`, a report of `rules` and of the declared `columns`
    /// (none for a report of rules alone), in the syntax `s`.
    pub fn of<C: Column>(
        lines: &[Line],
        rules: &[RuleDef],
        columns: &[C],
        s: &dyn Syntax,
    ) -> Texts {
        let mut out = Texts::default();
        for line in lines {
            let (label, requirement, rule) = match &line.of {
                Of::Rule(i) => {
                    let r = &rules[*i];
                    let label =
                        r.id.as_ref()
                            .map_or_else(|| format!("rule {}", i + 1), |id| id.to_string());
                    (label, rule_text(r, s), Some(r))
                }
                Of::Column(c) => {
                    let declared = columns.iter().find(|d| d.field().name.as_str() == c);
                    let requirement = declared
                        .map_or_else(String::new, |d| notation(&d.field().ty, s).replace('`', ""));
                    (c.clone(), requirement, None)
                }
            };
            for p in &line.problems {
                out.problems.push(p.text(&label, rule, s));
            }
            out.lines.push(LineText {
                rule: label,
                kind: match rule {
                    Some(_) => LineKind::Rule,
                    None => LineKind::Column,
                },
                requirement,
                description: rule.and_then(description_of).map(str::to_string),
            });
        }
        out
    }
}

impl Problem {
    /// The texts of the problem of the line `label`, of the rule `rule` where
    /// the line is a rule's, in the syntax `s`.
    fn text(&self, label: &str, rule: Option<&RuleDef>, s: &dyn Syntax) -> ProblemText {
        let whole = || rule.map_or_else(String::new, |r| rule_text(r, s));
        let (found, code, message) = match &self.kind {
            Kind::Value(e) => (
                value_found(e, &self.columns, s),
                e.code,
                value_message(e, s),
            ),
            Kind::Violation(d) => {
                let mut found = read(d, s);
                if let Some(invariant) = rule.map(|r| &r.invariant) {
                    let operands: Vec<String> = d
                        .operands
                        .iter()
                        .filter_map(|(at, x)| {
                            Some(format!(
                                "{} = {}",
                                text_in(invariant.at(at)?, s),
                                value_text(x, s)?
                            ))
                        })
                        .collect();
                    if !operands.is_empty() {
                        if !found.is_empty() {
                            found.push_str(", ");
                        }
                        found.push_str(&operands.join(", "));
                    }
                }
                // A violation is explained by the rule's description, or else
                // by the rule.
                let message = rule
                    .and_then(description_of)
                    .map_or_else(whole, str::to_string);
                (found, "rule_violation", message)
            }
            Kind::Error(m, d) => {
                let found = read(d, s);
                let message = if found.is_empty() {
                    m.text().to_string()
                } else {
                    format!("{}: {}", whole(), m.text())
                };
                (found, "rule_error", message)
            }
            Kind::Unread(errors) => {
                let texts: Vec<String> = errors.iter().map(|e| e.message(s)).collect();
                let code = errors.first().map_or("rule_error", |e| e.code);
                (String::new(), code, texts.join("; "))
            }
        };
        ProblemText {
            rule: label.to_string(),
            kind: match rule {
                Some(_) => LineKind::Rule,
                None => LineKind::Column,
            },
            columns: self.columns.join(", "),
            found,
            code,
            message,
        }
    }
}

/// The description of the rule `r`; `None` for a rule without one or with an empty one.
pub(crate) fn description_of(r: &RuleDef) -> Option<&str> {
    r.description.as_deref().filter(|d| !d.is_empty())
}

/// The text of the rule `r` in the syntax `s`: its invariant, and `when` with
/// its condition.
pub fn rule_text(r: &RuleDef, s: &dyn Syntax) -> String {
    match &r.when {
        Some(w) => format!("{}, when {}", text_in(&r.invariant, s), text_in(w, s)),
        None => text_in(&r.invariant, s),
    }
}

/// A value as `s` writes it, for a value that a line of a report shows; `None`
/// for a length, a dimension, and a value of another kind, which a field's
/// line writes in its own form ([`field_text`]), and for one that `s` hides.
fn value_text(x: &Shown, s: &dyn Syntax) -> Option<String> {
    match x {
        Shown::Length(_) | Shown::Dim(_) | Shown::Other => None,
        _ if s.hides(x) => None,
        _ => Some(s.shown(x)),
    }
}

/// The path `segments` in the syntax `s`, as code without its quotes.
pub(crate) fn code_path(segments: &[Segment], s: &dyn Syntax) -> String {
    let quoted = s.path(segments);
    quoted
        .strip_prefix('`')
        .and_then(|p| p.strip_suffix('`'))
        .map_or_else(|| quoted.clone(), str::to_string)
}

/// The line of a field that a rule reads, at `path`, written as code in the
/// syntax `s`: `lo = 2`, `length(values) = 14`, or `dim(m) = 2 x 3`; `None` for
/// a value that the line does not show.
pub fn field_text(path: &str, x: &Shown, s: &dyn Syntax) -> Option<String> {
    match x {
        Shown::Length(n) => Some(format!("length({path}) = {n}")),
        Shown::Dim(_) => Some(format!("dim({path}) = {}", s.shown(x))),
        _ => value_text(x, s).map(|v| format!("{path} = {v}")),
    }
}

/// The values that a rule reads: `dbp = 130, sbp = 118`.
fn read(d: &Diagnosis, s: &dyn Syntax) -> String {
    let parts: Vec<String> = d
        .fields
        .iter()
        .filter_map(|(p, x)| field_text(&code_path(p, s), x, s))
        .collect();
    parts.join(", ")
}

/// The value found in a column, `age = 152`, where the problem reads one
/// column.
fn value_found(e: &ValueError, columns: &[String], s: &dyn Syntax) -> String {
    match (e.found.as_ref().and_then(|f| value_text(f, s)), columns) {
        (Some(v), [c]) => format!("{c} = {v}"),
        _ => String::new(),
    }
}

/// What a value fails: `must be at most 130`, with what is found of a column
/// as a whole, `must <requirement>; found <description>`.
fn value_message(e: &ValueError, s: &dyn Syntax) -> String {
    let requirement = e.problem.as_ref().and_then(|p| p.requirement(s));
    match (requirement, &e.found) {
        (Some(r), Some(f)) if f.is_description() => format!("must {r}; found {}", s.shown(f)),
        (Some(r), _) => format!("must {r}"),
        (None, _) => match &e.problem {
            Some(crate::problem::Problem::Text(t)) => t.clone(),
            Some(crate::problem::Problem::Quoted { text, withheld }) => {
                crate::problem::quoted(text, withheld, s).to_string()
            }
            Some(crate::problem::Problem::RepeatedValue) => {
                crate::problem::repeated_value_text(e.found.as_ref(), s)
            }
            Some(crate::problem::Problem::Typed(p)) => p.text(s),
            _ => e.message.clone(),
        },
    }
}

/// The columns whose cells a report withholds.
pub(crate) struct Withheld<'a> {
    /// The declared columns of the type that the table is a value of, none for a table of
    /// no type; `None` where that type's declaration is not found, so that every column is
    /// withheld.
    own: Option<&'a [ColumnDef]>,
    /// The columns that the table's metadata marks sensitive.
    marked: HashSet<&'a str>,
}

impl<'a> Withheld<'a> {
    pub(crate) fn of<A>(
        own: Option<&'a [ColumnDef]>,
        table: &'a Table<'_, A>,
        meta: &TableMetadata,
    ) -> Withheld<'a> {
        let names = table.columns.iter().enumerate();
        let marked = names.filter(|(i, _)| meta.is_sensitive(*i));
        Withheld {
            own,
            marked: marked.map(|(_, (name, _))| name.as_ref()).collect(),
        }
    }

    pub(crate) fn has(&self, column: &str) -> bool {
        self.marked.contains(column)
            || self.own.is_none_or(|own| {
                own.iter()
                    .any(|c| c.field.sensitive && c.field.name.as_str() == column)
            })
    }
}

/// The rows of `table` held against `rules`, with at most `limit` problems for
/// each: the number of rows, and a line for each rule. The cells of the columns
/// that the table's own type, `own`, or its metadata marks sensitive are
/// withheld.
pub fn check_rules<'a, A: Access<'a>>(
    table: A,
    own: Option<&[ColumnDef]>,
    rules: &[RuleDef],
    lookup: &dyn TypeLookup,
    limit: usize,
) -> Result<(u64, Vec<Line>), Form> {
    let t = table.table::<ColumnDef>(&[], true)?;
    let meta = table.table_metadata::<ColumnDef>(&[], &t)?;
    let held = Held::<A, ColumnDef>::new(&[], table, &t, &meta);
    let withheld = Withheld::of(own, &t, &meta);
    let lines = rules
        .iter()
        .enumerate()
        .map(|(i, r)| {
            let rule = RowRule::report(r, &held, lookup);
            rule_line(i, rule, table, &withheld, t.rows, limit)
        })
        .collect();
    Ok((t.rows, lines))
}

/// The columns of `table` held against the declared `columns`, and its rows
/// against `rules`, with at most `limit` problems for each: the number of rows, and
/// a line for each declared column, for each column that the type does not admit,
/// and for each rule. `unit_of` gives the unit of a column of `table` by its
/// name, which is held against the declared one
/// ([`crate::metadata::unit_problem`]). The cells of the columns that `columns` or
/// the table's own type, `own`, or its metadata marks sensitive are withheld.
#[allow(
    clippy::too_many_arguments,
    reason = "the parts of a table type and of its value, which a host holds apart"
)]
pub fn check_table<'a, A: Access<'a>, C: Column>(
    table: A,
    own: Option<&[ColumnDef]>,
    unit_of: &dyn Fn(&str) -> Option<String>,
    columns: &[C],
    open: bool,
    rules: &[RuleDef],
    lookup: &dyn TypeLookup,
    limit: usize,
) -> Result<(u64, Vec<Line>), Form> {
    let t = table.table(columns, open)?;
    let meta = table.table_metadata(columns, &t)?;
    let withheld = Withheld::of(own, &t, &meta);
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
                    Options {
                        sensitive: f.sensitive || withheld.has(name),
                        ..Options::default()
                    },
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
                                "must read",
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
        lines.push(rule_line(i, rule, table, &withheld, t.rows, limit));
    }
    Ok((t.rows, lines))
}

fn rule_line<'a, A: Access<'a>>(
    index: usize,
    rule: Result<RowRule, Vec<RuleError>>,
    table: A,
    withheld: &Withheld<'_>,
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
        Ok(mut rule) => {
            rule.withhold(|column| withheld.has(column));
            rule
        }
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
                .take(limit)
                .map(|(row, error, d)| Problem {
                    row: row.map(|r| r as u64),
                    columns: rule.columns().map(str::to_string).collect(),
                    kind: match error {
                        Some(e) => Kind::Error(e, d),
                        None => Kind::Violation(d),
                    },
                })
                .collect();
        }
        Err(e) => line.problems.push(unread(vec![RuleError::new(
            "rule_error",
            "",
            Fault::wrong(
                Shape::Form,
                "the table",
                "must be",
                "a table whose cells the rule reads",
            )
            .found(Part::Cause(e.to_string())),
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
    /// Which of the two the line is of.
    pub kind: LineKind,
    /// What it requires ([`LineText::requirement`]).
    pub requirement: String,
    /// The description of a rule that has one ([`LineText::description`]).
    pub description: Option<String>,
    /// The rows read: 0 where it was not read.
    pub checked: u64,
    /// The rows that do not satisfy it.
    pub failed: u64,
    /// The rows where a rule is an error.
    pub errors: u64,
    /// The rows where a rule has no answer.
    pub missing: u64,
}

impl Count {
    /// What a rule's line states after its status: the first paragraph of its description on
    /// one line, or its requirement without a description; `None` for a column.
    fn stated(&self) -> Option<String> {
        if self.kind == LineKind::Column {
            return None;
        }
        let words = self.description.as_deref().map(|d| {
            let lines = d.lines().map(str::trim).skip_while(|l| l.is_empty());
            let paragraph: Vec<&str> = lines.take_while(|l| !l.is_empty()).collect();
            paragraph.join(" ")
        });
        let stated = words.filter(|w| !w.is_empty());
        Some(stated.unwrap_or_else(|| self.requirement.clone())).filter(|t| !t.is_empty())
    }
}

/// A problem that a report lists, as its table `problems` holds it.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Listed {
    /// The rule's ID, or the column.
    pub rule: String,
    /// Which of the two the problem is of.
    pub kind: LineKind,
    /// What was found.
    pub message: String,
    /// The row, from 1.
    pub row: Option<u64>,
}

/// The problems of each line of `rules`, in the order of `problems`: those of its name and
/// its kind.
fn problems_of<'p>(rules: &[Count], problems: &'p [Listed]) -> Vec<Vec<&'p Listed>> {
    let mut named: HashMap<(&str, LineKind), Vec<&'p Listed>> = HashMap::new();
    for p in problems {
        named.entry((&p.rule, p.kind)).or_default().push(p);
    }
    let of = |r: &Count| named.get(&(r.rule.as_str(), r.kind)).cloned();
    rules.iter().map(|r| of(r).unwrap_or_default()).collect()
}

/// Where a reader finds the problems of a report that [`summary_lines`] words.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ProblemsAt {
    /// In the report, which the lines print: `$problems` in R.
    Report,
    /// In the field `report` of an error, whose message the lines are:
    /// ``the error's `report$problems` `` in R.
    Error,
}

/// The field `field` of the report that a text describes, as the syntax `s`
/// reads it of a value: `$unread` in R, `.unread` in r8.
pub fn field_of_report(field: &str, s: &dyn Syntax) -> String {
    let path = path_in_report(field, s);
    path.strip_prefix("report").unwrap_or(&path).to_string()
}

/// The path of the field `name` of the field `report`, `report$unread` in R.
fn path_in_report(name: &str, s: &dyn Syntax) -> String {
    let field = |n: &str| Segment::Field(n.to_string());
    code_path(&[field("report"), field(name)], s)
}

/// The lines of a report of `rows` rows, the counts `rules`, and the problems
/// `problems` that it lists: a headline of the rows checked and of the rules or
/// checks that hold, of the type `of` where a type was checked, `8 rows
/// checked: 1 of 3 rules holds`; a line for each rule, those that do not hold
/// first where there are more than `most`, with the rows where it fails or
/// errs and their first rows, then the rows where it has no answer, and the first
/// paragraph of its description, or its condition without one; the number of the others; and the number of the problems listed, which the reader finds
/// `at` a place that the syntax `s` writes. A rule over whole columns is checked
/// once, for the table, so its line states no row, and its first problem in place of its
/// description. A rule that is not checked states the cause alone, and a column its status.
pub fn summary_lines(
    rows: u64,
    of: Option<&str>,
    rules: &[Count],
    problems: &[Listed],
    most: usize,
    at: ProblemsAt,
    s: &dyn Syntax,
) -> Vec<String> {
    let n = rules.len();
    let own = problems_of(rules, problems);
    let unread: Vec<bool> = rules
        .iter()
        .zip(&own)
        .map(|(r, own)| r.checked == 0 && !own.is_empty())
        .collect();
    // A problem of the column as a whole, such as its unit, beside cells that
    // each hold.
    let whole: Vec<bool> = rules
        .iter()
        .zip(&own)
        .map(|(r, own)| r.checked > 0 && r.failed == 0 && r.errors == 0 && !own.is_empty())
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
                format!("all {} ", group_digits(n as u64))
            }
        )
    } else {
        format!(
            "{} of {} {many}{of_type}{}",
            group_digits(held as u64),
            group_digits(n as u64),
            if held == 1 { " holds" } else { " hold" }
        )
    };
    let head = format!(
        "{} checked: {status_of_all}",
        pluralize(rows, "row", "rows")
    );
    let shown: Vec<usize> = if n > most {
        (0..n).filter(|&k| !holds[k]).take(most).collect()
    } else {
        (0..n).collect()
    };
    // The status of a line, and whether it ends with a problem.
    let status = |k: usize| -> (String, bool) {
        let r = &rules[k];
        let at = &own[k];
        let first = at.first().map_or("", |p| p.message.as_str());
        if unread[k] {
            return (format!("is not checked: {first}"), true);
        }
        if whole[k] {
            return (format!("does not hold: {first}"), true);
        }
        // A rule over whole columns, which a table of one row shows by its
        // problem alone.
        if r.checked == 1 && (rows != 1 || (!at.is_empty() && at.iter().all(|p| p.row.is_none()))) {
            let status = match r {
                Count { failed: 1.., .. } => "does not hold",
                Count { errors: 1.., .. } => "has an error",
                Count { missing: 1.., .. } => "holds, without an answer",
                _ => "holds",
            };
            return if first.is_empty() {
                (status.to_string(), false)
            } else {
                (format!("{status}: {first}"), true)
            };
        }
        let mut parts = Vec::new();
        if r.failed > 0 {
            parts.push(format!(
                "{}{}",
                pluralize(r.failed, "row", "rows"),
                if r.failed == 1 { " fails" } else { " fail" }
            ));
        }
        if r.errors > 0 {
            parts.push(format!(
                "{} with an error",
                pluralize(r.errors, "row", "rows")
            ));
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
                    .map(|v| group_digits(*v))
                    .collect::<Vec<_>>()
                    .join(", "),
                if failed > 3 { ", ..." } else { "" }
            ));
        }
        if r.missing > 0 {
            out.push_str(&format!(
                ", {} without an answer",
                pluralize(r.missing, "row", "rows")
            ));
        }
        (out, false)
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
        let (mut line, ends_with_problem) = status(k);
        if let Some(stated) = rules[k].stated().filter(|_| !ends_with_problem) {
            line = format!("{line}: {stated}");
        }
        lines.push(format!("  {name}{}  {line}", " ".repeat(pad)));
    }
    let not_held = holds.iter().filter(|h| !**h).count();
    if not_held > shown.len() {
        lines.push(format!(
            "  and {} more that do not hold",
            group_digits((not_held - shown.len()) as u64)
        ));
    }
    let listed = problems.len() as u64;
    let total: u64 = rules.iter().map(|r| r.failed + r.errors).sum();
    if listed > 0 {
        let place = match at {
            ProblemsAt::Report => field_of_report("problems", s),
            ProblemsAt::Error => format!("the error's `{}`", path_in_report("problems", s)),
        };
        lines.push(format!(
            "  {place} lists {}{}",
            if listed < total {
                format!("{} of {}", group_digits(listed), group_digits(total))
            } else {
                group_digits(listed)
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
    use crate::problem::{R8Syntax, RSyntax};

    fn count(rule: &str, failed: u64) -> Count {
        Count {
            rule: rule.into(),
            checked: 10,
            failed,
            ..Count::default()
        }
    }

    fn listed(rule: &str, message: &str, row: Option<u64>) -> Listed {
        Listed {
            rule: rule.into(),
            message: message.into(),
            row,
            ..Listed::default()
        }
    }

    fn printed(rows: u64, of: Option<&str>, rules: &[Count], problems: &[Listed]) -> Vec<String> {
        summary_lines(rows, of, rules, problems, 20, ProblemsAt::Report, &RSyntax)
    }

    /// The problems are named by their path in the report, or in the error, as
    /// the host writes it.
    #[test]
    fn a_report_names_its_problems_as_the_host_does() {
        let rules = [count("a", 1)];
        let problems = [listed("a", "", Some(2))];
        let last = |at, s: &dyn Syntax| {
            summary_lines(8, None, &rules, &problems, 20, at, s)
                .pop()
                .unwrap()
        };
        for (at, s, place) in [
            (ProblemsAt::Report, &RSyntax as &dyn Syntax, "$problems"),
            (ProblemsAt::Report, &R8Syntax, ".problems"),
            (ProblemsAt::Error, &RSyntax, "the error's `report$problems`"),
            (
                ProblemsAt::Error,
                &R8Syntax,
                "the error's `report.problems`",
            ),
        ] {
            assert_eq!(last(at, s), format!("  {place} lists 1 problem"));
        }
    }

    /// A rule that has the name of a column has its own problems and status.
    #[test]
    fn a_rule_named_as_a_column_has_its_own_problems() {
        let column = |checked, failed| Count {
            checked,
            ..count("z", failed)
        };
        let rule = |checked, failed| Count {
            kind: LineKind::Rule,
            requirement: "z > 1".into(),
            checked,
            ..count("z", failed)
        };
        let of = |kind, message: &str, row| Listed {
            kind,
            ..listed("z", message, row)
        };
        let lines = |rules: &[Count], problems: &[Listed]| {
            printed(10, Some("T"), rules, problems)[1..=rules.len()].join("\n")
        };
        let high = || of(LineKind::Column, "", Some(1));
        assert_eq!(
            lines(&[column(10, 1), rule(10, 0)], &[high()]),
            "  z  1 row fails (row 1)\n  z  holds: z > 1"
        );
        // The order of the lines and of the problems tells nothing.
        assert_eq!(
            lines(
                &[rule(10, 1), column(10, 1)],
                &[of(LineKind::Rule, "", Some(4)), high()]
            ),
            "  z  1 row fails (row 4): z > 1\n  z  1 row fails (row 1)"
        );
        let unread = |kind, cause| of(kind, cause, None);
        assert_eq!(
            lines(
                &[column(0, 0), column(0, 0), rule(0, 0)],
                &[
                    unread(LineKind::Column, "no column of the type"),
                    unread(LineKind::Rule, "its cells do not read")
                ]
            ),
            "  z  is not checked: no column of the type\n  \
             z  is not checked: no column of the type\n  \
             z  is not checked: its cells do not read"
        );
    }

    /// A rule's line ends with the first paragraph of its description on one line, or with
    /// its condition; one that is not checked, or that ends with its problem, states neither.
    #[test]
    fn a_rule_s_line_ends_with_what_the_rule_states() {
        let rule = |description: Option<&str>, checked, failed| Count {
            kind: LineKind::Rule,
            requirement: "age >= 18".into(),
            description: description.map(str::to_string),
            checked,
            ..count("rule 1", failed)
        };
        let line = |rule, problem: Option<Listed>| {
            let problem = problem.map(|p| Listed {
                kind: LineKind::Rule,
                ..p
            });
            printed(10, None, &[rule], problem.as_slice()).swap_remove(1)
        };
        let words = Some("Patients are at least\n18 years old.\n\nThe protocol states it.");
        let shown = "Patients are at least 18 years old.";
        assert_eq!(
            line(rule(words, 10, 1), Some(listed("rule 1", "", Some(2)))),
            format!("  rule 1  1 row fails (row 2): {shown}")
        );
        assert_eq!(
            line(rule(words, 10, 0), None),
            format!("  rule 1  holds: {shown}")
        );
        for none in [None, Some(""), Some(" \n")] {
            assert_eq!(line(rule(none, 10, 0), None), "  rule 1  holds: age >= 18");
        }
        let cause = Some(listed("rule 1", "the table has no column `age`", None));
        assert_eq!(
            line(rule(words, 0, 0), cause),
            "  rule 1  is not checked: the table has no column `age`"
        );
        // A rule over whole columns states its description once, with its problem or without.
        let broken = Some(listed("rule 1", shown, None));
        for problem in [broken, None] {
            assert_eq!(
                line(rule(words, 1, 1), problem),
                format!("  rule 1  does not hold: {shown}")
            );
        }
        let erring = Count {
            errors: 2,
            missing: 1,
            ..rule(words, 10, 0)
        };
        assert_eq!(
            line(erring, Some(listed("rule 1", "", Some(4)))),
            format!("  rule 1  2 rows with an error (rows 4), 1 row without an answer: {shown}")
        );
    }

    /// A rule over whole columns is checked once, so its line states no row.
    #[test]
    fn a_rule_over_whole_columns_states_no_row() {
        let line = |rows, [failed, errors, missing]: [u64; 3], problem: Option<Listed>| {
            let rule = Count {
                rule: "m".into(),
                checked: 1,
                failed,
                errors,
                missing,
                ..Count::default()
            };
            printed(rows, None, &[rule], problem.as_slice()).swap_remove(1)
        };
        let broken = || Some(listed("m", "mean(x) < 80", None));
        for rows in [5, 1] {
            assert_eq!(
                line(rows, [1, 0, 0], broken()),
                "  m  does not hold: mean(x) < 80"
            );
        }
        assert_eq!(line(5, [1, 0, 0], None), "  m  does not hold");
        assert_eq!(line(5, [0, 1, 0], None), "  m  has an error");
        assert_eq!(line(5, [0, 0, 1], None), "  m  holds, without an answer");
        assert_eq!(line(5, [0, 0, 0], None), "  m  holds");
        // The one row of a table, where a rule of rows fails.
        let row = Some(listed("m", "x < 80", Some(1)));
        assert_eq!(line(1, [1, 0, 0], row), "  m  1 row fails (row 1)");
    }

    /// A report names the rules that hold and those that do not, with their
    /// first rows, and counts the problems that it lists.
    #[test]
    fn a_report_counts_what_holds() {
        let rules = [count("pos", 0), count("bounded", 2)];
        let problems = [
            listed("bounded", "", Some(3)),
            listed("bounded", "", Some(1500)),
        ];
        assert_eq!(
            printed(10, None, &rules, &problems),
            vec![
                "10 rows checked: 1 of 2 rules holds",
                "  pos      holds",
                "  bounded  2 rows fail (rows 3, 1,500)",
                "  $problems lists 2 problems",
            ]
        );
        assert_eq!(
            printed(1_234_567, Some("demo::T"), &rules[..1], &[]),
            vec!["1,234,567 rows checked: the check holds", "  pos  holds"]
        );
        assert_eq!(
            printed(10, None, &[count("a", 0), count("b", 0)], &[])[0],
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
        let at = |row| listed("bp", "", Some(row));
        assert_eq!(
            printed(8, None, &rules, &[at(5), at(7)]),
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
            printed(8, None, &erring, &[at(5), at(7)])[1],
            "  bp  1 row fails, 1 row with an error (rows 5, 7), 1 row without an answer"
        );
        let unanswered = [Count {
            missing: 3,
            ..count("bp", 0)
        }];
        assert_eq!(
            printed(8, None, &unanswered, &[]),
            vec![
                "8 rows checked: the rule holds",
                "  bp  holds, 3 rows without an answer",
            ]
        );
    }
}

#[cfg(test)]
mod text_tests {
    use super::*;
    use crate::access::Json;
    use crate::problem::{Neutral, RSyntax};
    use crate::rules::NoLookup;
    use serde_json::json;

    /// A table type of three columns and two rules: `PRESSURES`, `dbp < sbp`,
    /// and a rule without an ID, with a description and a condition, whose
    /// left operand is computed.
    fn visits() -> crate::ir::TableDef {
        let doc = json!({"$ir": 1, "namespace": "ns", "types": [{
            "kind": "table", "name": "Visits", "description": "", "version": 1,
            "columns": [
                {"name": "age", "type": {"kind": "double", "min": 0.0, "max": 130.0}, "description": ""},
                {"name": "dbp", "type": {"kind": "double"}, "description": ""},
                {"name": "sbp", "type": {"kind": "double"}, "description": ""}
            ],
            "open": true,
            "rules": [
                {"id": "PRESSURES", "invariant": {"<": [{"val": ["dbp"]}, {"val": ["sbp"]}]}},
                {
                    "invariant": {">": [{"/": [{"val": ["sbp"]}, {"val": ["dbp"]}]}, 1]},
                    "when": {">": [{"val": ["dbp"]}, 60]},
                    "description": "sbp exceeds dbp."
                }
            ]
        }]});
        let doc = crate::ir::IrDocument::from_json(&doc.to_string(), &NoLookup).unwrap();
        match doc.types.into_iter().next() {
            Some(crate::ir::TypeDef::Table(t)) => std::sync::Arc::unwrap_or_clone(t),
            _ => unreachable!("the document holds one table"),
        }
    }

    /// The rows of the test: the age of the second is above its maximum,
    /// and both rules fail on it.
    fn table() -> serde_json::Value {
        json!({"$length": 2, "age": [40.0, 152.0], "dbp": [80.0, 130.0], "sbp": [120.0, 118.0]})
    }

    fn lines(t: &Texts) -> Vec<[&str; 2]> {
        t.lines
            .iter()
            .map(|l| [l.rule.as_str(), l.requirement.as_str()])
            .collect()
    }

    fn problems(t: &Texts) -> Vec<[&str; 5]> {
        t.problems
            .iter()
            .map(|p| [&*p.rule, &*p.columns, &*p.found, p.code, &*p.message])
            .collect()
    }

    /// A line names its rule by its ID, or by its position, and states the
    /// rule with its condition, or its column's type; a problem states the
    /// values read, the computed operands, and the rule's description, or
    /// else the rule.
    #[test]
    fn a_reports_texts_name_each_line_and_problem() {
        let t = visits();
        let table = table();
        let (_, found) = check_table(
            Json::new(&table),
            Some(&[]),
            &|_| None,
            &t.columns,
            true,
            &t.rules,
            &NoLookup,
            10,
        )
        .unwrap();
        let r = Texts::of(&found, &t.rules, &t.columns, &RSyntax);
        assert_eq!(
            lines(&r),
            [
                ["age", "double [0, 130]"],
                ["dbp", "double"],
                ["sbp", "double"],
                ["PRESSURES", "dbp < sbp"],
                ["rule 2", "sbp / dbp > 1, when dbp > 60"],
            ]
        );
        let ratio = "sbp = 118, dbp = 130, sbp / dbp = 0.9076923076923077";
        assert_eq!(
            problems(&r),
            [
                [
                    "age",
                    "age",
                    "age = 152",
                    "above_max",
                    "must be at most 130"
                ],
                [
                    "PRESSURES",
                    "dbp, sbp",
                    "dbp = 130, sbp = 118",
                    "rule_violation",
                    "dbp < sbp"
                ],
                [
                    "rule 2",
                    "sbp, dbp",
                    ratio,
                    "rule_violation",
                    "sbp exceeds dbp."
                ],
            ]
        );
        // The neutral syntax writes a field's path as a JSON Pointer, and a
        // double with a fraction.
        let n = Texts::of(&found, &t.rules, &t.columns, &Neutral);
        let mut want = lines(&r);
        want[4][1] = "sbp / dbp > 1.0, when dbp > 60.0";
        assert_eq!(lines(&n), want);
        assert_eq!(n.problems[1].found, "/dbp = 130, /sbp = 118");
        assert_eq!(
            n.problems[2].found,
            "/sbp = 118, /dbp = 130, sbp / dbp = 0.9076923076923077"
        );
    }

    /// A report of rules alone has a line for each rule.
    #[test]
    fn a_report_of_rules_has_a_line_for_each_rule() {
        let t = visits();
        let table = table();
        let (_, found) =
            check_rules(Json::new(&table), Some(&[]), &t.rules, &NoLookup, 10).unwrap();
        let r = Texts::of::<ColumnDef>(&found, &t.rules, &[], &RSyntax);
        assert_eq!(
            lines(&r),
            [
                ["PRESSURES", "dbp < sbp"],
                ["rule 2", "sbp / dbp > 1, when dbp > 60"],
            ]
        );
        assert_eq!(r.problems.len(), 2);
        let described: Vec<_> = r.lines.iter().map(|l| l.description.as_deref()).collect();
        assert_eq!(described, [None, Some("sbp exceeds dbp.")]);
    }

    /// A rule of the row's number or rank is read in each row, though it reads no cell of
    /// its own row by itself, and in no row of a table without rows.
    #[test]
    fn a_rule_of_the_row_s_number_or_rank_is_read_in_each_row() {
        let of_doubles = json!({"a": {"kind": "double"}});
        let full = json!({"$length": 5, "$columns": of_doubles, "a": [1.0, 5.0, 3.0, 2.0, 4.0]});
        let none = json!({"$length": 0, "$columns": of_doubles, "a": []});
        let number = json!({"<=": [{"row_number": []}, 3]});
        let rank = json!({"<=": [{"rank": [{"val": ["a"]}]}, 3]});
        let positive = json!({">": [{"val": ["a"]}, 3]});
        let of = |table: &serde_json::Value, rule: serde_json::Value| {
            let rule: RuleDef = serde_json::from_value(rule).unwrap();
            let table = Json::new(table);
            let (_, mut found) =
                check_rules(table, Some(&[]), std::slice::from_ref(&rule), &NoLookup, 10).unwrap();
            let line = found.remove(0);
            let rows: Vec<_> = line.problems.iter().map(|p| p.row).collect();
            (line.checked, line.failed, rows)
        };
        for (rule, failed) in [
            (json!({"invariant": number}), [3, 4]),
            (json!({"invariant": rank}), [1, 4]),
            // The row's number in `when` alone, with a constant invariant.
            (
                json!({"invariant": {"<": [2, 1]}, "when": {">": [{"row_number": []}, 3]}}),
                [3, 4],
            ),
        ] {
            assert_eq!(of(&none, rule.clone()), (0, 0, vec![]), "{rule}");
            assert_eq!(
                of(&full, rule.clone()),
                (5, 2, failed.map(Some).to_vec()),
                "{rule}"
            );
        }
        let both = json!({"invariant": positive, "when": {">": [{"row_number": []}, 3]}});
        assert_eq!(of(&full, both), (5, 1, vec![Some(3)]));
        // A column without cells has the type that the table states, as one with cells has.
        for rule in [
            positive,
            json!({"<=": [{"val": ["a"]}, {"max": [{"val": ["a"]}]}]}),
            json!({">=": [{"val": ["a"]}, {"min": [{"val": ["a"]}]}]}),
            json!({"<": [{"val": ["a"]}, {"sum": [{"val": ["a"]}]}]}),
        ] {
            let rule = json!({"invariant": rule});
            assert_eq!(of(&none, rule.clone()), (0, 0, vec![]), "{rule}");
        }
        // A column whose type the table does not state has none, with cells or without.
        for cells in [json!([]), json!([1.0])] {
            let table = json!({"$length": cells.as_array().unwrap().len(), "a": cells});
            let rule = json!({"invariant": rank});
            assert_eq!(of(&table, rule), (0, 0, vec![None]), "{table}");
        }
    }
}
