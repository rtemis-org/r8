//! A value's problems, grouped for a message: one group for each subject and
//! code, with its number of problems, its first rows or paths, and the lines
//! `Expected:` and `Received:`; the suggestions follow every group.
//!
//! ```text
//! `global::P` has 5 invalid values in 2 columns. [value_problems]
//!   `age`: 2 values at rows 1, 4 [below_min]
//!     Expected: a number at least 0
//!     Received: -1, -3
//!   Suggestion: replace "x" with "f", the nearest allowed value of `sex`
//! ```

mod record;
mod site;

pub use record::{
    Attempt, ColumnWritten, Context, FactsLeft, NoObjects, Objects, Site, Source, TypesArgument,
    assignment_text, given_context, given_suggestions, optional_flag, problem_rows, record,
    value_refusal,
};
pub use site::{
    GivenArgument, SiteSuggestion, argument_suggestions, call_suggestions, columns_at,
    rule_suggestions,
};

use super::call::{call, reference};
use crate::message::{group_digits, pluralize};
use crate::problem::action::HostAction;
use crate::problem::{Ordinal, Position, Problem, Segment, Syntax, and_list};
use crate::rules::{EvalError, Shown, admitting_empty};
use crate::validate::ValueError;

/// The rows, the paths, and the values that a group lists before it elides the
/// rest.
const LISTED: usize = 5;

/// The suggestions of nearest values that one group gives at most.
const NEAREST: usize = 3;

/// One problem of a value, as a message groups it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Item {
    /// What the problem is of: a column, a field, or a rule, as the host writes
    /// it.
    pub subject: String,
    /// Where in the subject: a row from 1, or a path as the host writes it;
    /// `None` for the subject itself.
    pub place: Option<String>,
    /// Whether `place` is a row of a table.
    pub row: bool,
    /// Whether `place` is an element of a vector, the value itself.
    pub element: bool,
    /// Whether the subject is a whole column of the table checked, such as a
    /// column of another kind than its type's.
    pub column: bool,
    /// The problem's code.
    pub code: String,
    /// What the value is expected to be.
    pub expected: String,
    /// The value received, as the host writes it; `None` where none is shown.
    pub received: Option<String>,
    /// The nearest allowed value or name, as the host writes it.
    pub nearest: Option<String>,
    /// Whether `nearest` is a name, which a rename gives, rather than a value.
    pub rename: bool,
    /// The word of the host that counts missing values, for a missing value
    /// that its type refuses (`missing_value`).
    pub missing: Option<&'static str>,
    /// The message that a rule declares, which its group shows under its line.
    pub note: Option<String>,
    /// The fields, columns, or arguments that a rule reads, in order; empty
    /// for another problem.
    pub reads: Vec<String>,
    /// Whether the problem is of one of the value's rules: its violation, an
    /// error of its evaluation, or a check of the rule against the value that
    /// it fails, such as a column that the value lacks.
    pub rule: bool,
    /// The action that the problem decides, as the host writes it: for a
    /// vector given for one value (`scalar_length`), the type that declares
    /// several values; for a computed column of another type than the column
    /// it replaces (`column_type_changed`), the expression's type or the new
    /// type stated.
    pub fix: Option<String>,
    /// The number of problems found by the list that an `error_limit` item
    /// closes; `None` for an item of one problem.
    pub problems_total: Option<u64>,
    /// The number of those problems that the list holds, for an
    /// `error_limit` item; `None` for an item of one problem.
    pub problems_listed: Option<u64>,
}

/// The action that the problem `p` of `subject` decides, as the host `s`
/// writes it: for one value of a scalar field given several, the type of a
/// vector of the field's type; for a computed column of another type than
/// the column it replaces, an expression of the column's type, or the
/// computed type stated with `calc(type = )`; for an R8 value that carries
/// attributes or bits beyond those of R8's values, their removal by
/// `r8conform(remove_attributes = TRUE)` and by the host's own statements;
/// for a map of a `type_semi_structured()` value whose only name is `$integer`,
/// another name ([`crate::problem::reserved_name_remedy`]); for an atomic
/// vector of a length other than one given for a value of
/// `type_semi_structured()` at `segments`, the host's list of its items
/// ([`HostAction::VectorAsList`]); and for an integer beyond R8's
/// integers in such a value, a double of its value
/// ([`HostAction::IntegerAsDouble`]).
fn fix_of(
    p: Option<&Problem>,
    subject: &str,
    segments: &[Segment],
    s: &dyn Syntax,
) -> Option<String> {
    // A type's call, written in full where it holds at most `SUGGESTED`
    // values (`call::suggested()`), and the type's notation where it holds
    // more; no fix for a type that no call writes.
    let call = |t: &crate::ir::FieldType| {
        crate::diagnostic::call::field_type(t).map(|d| {
            crate::diagnostic::call::suggested(d)
                .map_or_else(|| crate::ir::notation::notation(t, s), |d| s.call(&d))
        })
    };
    match p? {
        Problem::ReservedName { name } => Some(crate::problem::reserved_name_remedy(name)),
        // The whole path, since the integer may lie deep within a field.
        Problem::IntegerRange {
            semi_structured: true,
        } => Some(
            HostAction::IntegerAsDouble {
                path: segments.to_vec(),
            }
            .text(s),
        ),
        // The whole path, since the vector may lie deep within a field.
        Problem::SemiStructured { vector: true, .. } => Some(
            HostAction::VectorAsList {
                path: segments.to_vec(),
            }
            .text(s),
        ),
        Problem::File(p) => p.fix(s),
        Problem::OneValue(Some(ft)) => {
            let vec = crate::ir::FieldType::Vec {
                element: ft.clone(),
                min_length: None,
                max_length: None,
                unique: false,
            };
            Some(format!(
                "declare {subject} as {} for several values",
                call(&vec)?
            ))
        }
        // Without `calc()` no call states the type of a computed column; the
        // record of the table's refusal suggests a column of another name.
        Problem::ColumnType { .. } if !s.has("R8::calc") => None,
        Problem::ColumnType {
            held,
            computed,
            integer,
            sensitive,
        } => {
            use crate::diagnostic::call::{call, expression};
            let held = crate::ir::notation::column_notation(held, *sensitive, s);
            // The same constant as a double.
            let held = match integer {
                Some(i) => {
                    let double = expression(&crate::ir::Logic::Double(crate::ir::Double::value(
                        f64::from(*i),
                    )));
                    format!(
                        "{held}, such as `{}`",
                        s.call(&call("calc", &[("", double)]))
                    )
                }
                None => held,
            };
            let written = crate::diagnostic::call::field_type(computed)?;
            // The call of a factor type of stated levels writes the levels.
            let withheld = (*sensitive || crate::problem::hides_content(s))
                && matches!(**computed, crate::ir::FieldType::Factor { .. });
            let suggested = crate::diagnostic::call::suggested(written).filter(|_| !withheld);
            Some(match suggested {
                Some(c) => format!(
                    "give {subject} an expression of {held}, or state its new type with `calc(expr, type = {})`",
                    s.call(&c)
                ),
                None => format!(
                    "give {subject} an expression of {held}, or state its new type, {}, in `calc(expr, type = )`",
                    crate::ir::notation::column_notation(computed, *sensitive, s)
                ),
            })
        }
        Problem::ValueAttributes { found, ty } => {
            use crate::diagnostic::call::{assign, call as doc, logical, reference, type_object};
            let conform = doc(
                "R8::conform",
                &[
                    ("x", reference("x")),
                    ("type", type_object(&ty.to_string())),
                    ("remove_attributes", logical(true)),
                ],
            );
            let mut out = format!(
                "remove {} with {}",
                crate::problem::attributes_phrase(&found.attributes, s),
                s.call(&assign("x", conform))
            );
            if let Some(own) = s.action(&HostAction::RemoveAttributes {
                found: found.attributes.clone(),
            }) {
                out.push_str(&format!(", or with {own}"));
            }
            Some(out)
        }
        _ => None,
    }
}

/// The logic `x` as code in the syntax `s`.
fn code_text(x: &crate::ir::Logic, s: &dyn Syntax) -> String {
    crate::message::in_backticks(&crate::rules::text::text_in(x, s))
}

/// Each part of a guarantee that reads arguments alone with the value that the
/// call kept at its entry, `length(ids) = 3`, less a value that `s` hides; the
/// length of a vector as `length(ids)`.
pub fn kept_texts(d: &crate::rules::Diagnosis, s: &dyn Syntax) -> Vec<String> {
    let kept = d.kept.iter().filter(|(_, v)| !s.hides(v));
    kept.map(|(x, v)| {
        let of = crate::rules::text::text_in(x, s);
        match v {
            Shown::Length(n) => format!("length({of}) = {n}"),
            Shown::Dim(d) => {
                let d: Vec<String> = d.iter().map(u64::to_string).collect();
                format!("dim({of}) = {}", d.join(" x "))
            }
            _ => format!("{of} = {}", s.shown(v)),
        }
    })
    .collect()
}

/// What a problem is, which a headline names: a value that fails its declared
/// type, a rule that fails its check against the value, the violation of a
/// rule that reads one field, column, or argument, and the violation of a rule
/// that reads several.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ProblemKind {
    /// A value that fails its declared type.
    Type,
    /// A rule of the value that fails its check against the value: it reads a
    /// column that the value lacks, reads a column by an operation of another
    /// type, reads whole columns, or repeats another rule.
    InvalidRule,
    /// The violation of a rule that reads one field, column, or argument, or
    /// none.
    Rule,
    /// The violation of a rule that reads several.
    CrossRule,
    /// A guarantee of a function that its value violates, or that cannot be
    /// evaluated.
    Guarantee,
}

/// Whether `code` is of a guarantee of a function.
fn is_of_guarantee(code: &str) -> bool {
    matches!(code, "guarantee_violation" | "guarantee_error")
}

/// Whether `code` is of a rule, or a guarantee, that was evaluated: one that a
/// value violates, or whose evaluation fails.
fn is_evaluated(code: &str) -> bool {
    matches!(code, "rule_violation" | "rule_error") || is_of_guarantee(code)
}

/// The codes of a value whose requirement and whose value given are each one
/// phrase, which a headline states ([`Item::type_headline`]).
const STATED: [&str; 14] = [
    "above_max",
    "below_min",
    "missing_value",
    "na_value",
    "nan_value",
    "not_a_level",
    "not_implementor",
    "not_in_values",
    "not_integer",
    "not_subtype",
    "out_of_range",
    "scalar_length",
    "type_mismatch",
    "unknown_variant",
];

impl Item {
    /// What the problem is.
    pub fn kind(&self) -> ProblemKind {
        if is_of_guarantee(&self.code) {
            ProblemKind::Guarantee
        } else if !is_evaluated(&self.code) {
            if self.rule {
                ProblemKind::InvalidRule
            } else {
                ProblemKind::Type
            }
        } else if self.reads.len() > 1 {
            ProblemKind::CrossRule
        } else {
            ProblemKind::Rule
        }
    }

    /// The item of the problem `e`, written in the syntax `s`.
    pub fn of(e: &ValueError, s: &dyn Syntax) -> Item {
        let seg = &e.segments;
        let (subject, place, row, element) = place_of(seg, s);
        let mut item = Item {
            subject,
            place,
            row,
            element,
            column: matches!(seg.as_slice(), [Segment::Column(_)]),
            code: e.code.to_string(),
            expected: e.message.clone(),
            received: e.found.iter().find(|f| !s.hides(f)).map(|f| s.shown(f)),
            nearest: None,
            rename: false,
            missing: (e.code == "missing_value" && matches!(e.found, Some(Shown::Missing)))
                .then(|| s.missing_word()),
            note: None,
            reads: Vec::new(),
            rule: e.rule.is_some() || e.rule_index.is_some(),
            fix: None,
            problems_total: match &e.problem {
                Some(Problem::ErrorLimit { total, .. }) => Some(*total),
                _ => None,
            },
            problems_listed: match &e.problem {
                Some(Problem::ErrorLimit { listed, .. }) => Some(*listed),
                _ => None,
            },
        };
        item.fix =
            fix_of(e.problem.as_ref(), &item.subject, &e.segments, s).or_else(|| cells_fix(e, s));
        // The note of a rule's fault and of its error of evaluation is their
        // sentence in the syntax `s`; of another problem of a rule, the
        // message.
        let note = || match &e.problem {
            Some(p @ (Problem::Rule(_) | Problem::Evaluation(_))) => {
                p.sentence(&[], None, None, None, s)
            }
            _ => e.message.clone(),
        };
        if item.rule {
            let what = if is_of_guarantee(e.code) {
                "guarantee"
            } else {
                "rule"
            };
            item.subject = match (&e.rule, e.rule_index) {
                (Some(id), _) => format!("{what} {}", s.name(id.as_str())),
                (None, Some(i)) => format!("{what} {}", Ordinal(i as u64 + 1)),
                (None, None) => "a rule".to_string(),
            };
            // A check that the rule fails states the fault in its message.
            if !is_evaluated(e.code) {
                // A requirement is a sentence, and its hint a suggestion.
                let must = match &e.problem {
                    Some(Problem::Rule(f)) => {
                        let text = f.requirement(s).map(|t| f.capitalized(&t));
                        text.map(|t| (ended(&t), f.hint_text(s)))
                    }
                    _ => None,
                };
                item.note = match must {
                    Some((text, hint)) => {
                        item.fix = item.fix.or(hint);
                        Some(text)
                    }
                    None => Some(note()).filter(|m| !m.is_empty()),
                };
                item.expected = String::new();
                return item;
            }
        }
        if is_evaluated(e.code) {
            item.note = Some(note()).filter(|m| !m.is_empty());
            if !item.rule {
                item.subject = "a rule".to_string();
            }
            // The note states an error of evaluation in the syntax `s`.
            if matches!(e.code, "rule_error" | "guarantee_error") {
                item.expected = String::new();
            }
            if let Some(d) = e.diagnosis.as_deref() {
                // A guarantee that another element breaks has an answer.
                if e.code == "guarantee_error"
                    && let Some((x, found)) = d.missing.as_deref()
                {
                    let is = match found {
                        Shown::Absent => s.shown(found),
                        _ => "missing".to_string(),
                    };
                    let why = format!(
                        "The guarantee has no answer, since {} is {is}.",
                        code_text(x, s)
                    );
                    item.note = Some(match item.note.take() {
                        Some(note) => format!("{note} {why}"),
                        None => why,
                    });
                }
                for logic in d.invariant.iter().chain(d.when.iter()) {
                    for name in crate::rules::reads(logic) {
                        if !item.reads.contains(&name) {
                            item.reads.push(name);
                        }
                    }
                }
                if let (Some(Problem::Evaluation(why)), None) = (&e.problem, &d.when)
                    && let EvalError::NoValue { one, .. } = **why
                    && let Some(rule) = d.invariant.as_ref().and_then(admitting_empty)
                {
                    let short = if one { "one number" } else { "an empty array" };
                    let rule = code_text(&rule, s);
                    item.fix = Some(format!("write {rule} to accept {short}"));
                }
                if let Some(inv) = &d.invariant {
                    let mut t = crate::rules::text::text_in(inv, s);
                    if let Some(w) = &d.when {
                        t.push_str(&format!(", when {}", crate::rules::text::text_in(w, s)));
                    }
                    item.expected = t;
                }
                // The element of `all()` that fails, or each field that the rule read.
                if let Some(x) = &d.inner {
                    // The element's own place in the value, where the test reads
                    // the failing element; a hidden element keeps no place.
                    let own = item.place.is_some().then(|| x.path_in(seg)).flatten();
                    let text = own
                        .as_ref()
                        .and_then(|_| x.described("", d.invariant.as_ref(), s));
                    if let (Some(own), true) = (own, text.is_some()) {
                        item.place = Some(s.path(&own));
                        (item.row, item.element) = (false, false);
                        item.received = text;
                    } else {
                        item.received = x.text(d.invariant.as_ref(), s);
                    }
                } else if let Some(x) = &d.element {
                    item.received = (!s.hides(x)).then(|| s.shown(x));
                } else {
                    let mut read: Vec<String> = d
                        .fields
                        .iter()
                        .filter(|(_, v)| !s.hides(v))
                        .map(|(path, v)| {
                            let p = plain(&s.path(path)).to_string();
                            match v {
                                Shown::Length(n) => format!("length({p}) = {n}"),
                                Shown::Dim(dims) => format!(
                                    "dim({p}) = {}",
                                    dims.iter()
                                        .map(u64::to_string)
                                        .collect::<Vec<_>>()
                                        .join(" x ")
                                ),
                                _ => format!("{p} = {}", s.shown(v)),
                            }
                        })
                        .collect();
                    read.extend(kept_texts(d, s));
                    let compared = (d.difference.iter()).map(|x| x.text(d.invariant.as_ref(), s));
                    let parts: Vec<String> = (Some(read.join(", ")).into_iter())
                        .filter(|x| !x.is_empty())
                        .chain(compared)
                        .collect();
                    if !parts.is_empty() {
                        item.received = Some(parts.join("; "));
                    }
                }
            }
            return item;
        }
        let Some(problem) = &e.problem else {
            item.state(&e.message, e, s);
            return item;
        };
        // A missing cell states its form: in every row of a column, in every
        // element of a vector.
        let every = if item.row {
            Some("row")
        } else {
            matches!(seg.last(), Some(Segment::Element(..))).then_some("element")
        };
        let expected = match problem {
            Problem::Present(ty) => Some(crate::problem::present_text(ty, e.noun, every, s)),
            _ => problem.expected(e.noun, s),
        };
        // One sentence states the form declared and the form held.
        if let (Problem::Stored(_), Some(x), Some(held)) = (problem, &expected, &item.received) {
            item.note = Some(sentence(&format!(
                "{} must be {x}, not {held}",
                item.subject
            )));
            item.expected = String::new();
            item.received = None;
            return item;
        }
        if let Some(x) = expected {
            item.expected = x;
            item.nearest = e
                .nearest_shown(s)
                .map(|n| s.lit(&crate::problem::Lit::Str(n.to_string())));
            return item;
        }
        let whole = host_path(seg, s).unwrap_or_else(|| "the value".to_string());
        match problem {
            Problem::Required { .. } => {
                let what = match e.code {
                    "missing_argument" => "the argument",
                    "missing_column" => "the column",
                    _ => "the field",
                };
                item.expected = format!("{what} {whole}");
                item.received = Some(format!("no {whole}"));
            }
            Problem::UnknownField { of, names } => {
                item.expected = if names.is_empty() {
                    format!("a field of `{of}`")
                } else {
                    let n: Vec<String> = names.iter().map(|x| s.name(x)).collect();
                    format!("a field of `{of}`: {}", n.join(", "))
                };
                item.received = Some(whole);
                item.nearest = e.nearest.as_ref().map(|n| s.name(n));
                item.rename = true;
            }
            Problem::MemberOutOfOrder { of, after } => {
                item.expected = format!("the members of `{of}` in declared order");
                item.received = Some(format!("{whole} after {}", s.name(after)));
            }
            Problem::RepeatedMember { of } => {
                item.expected = format!("each member of `{of}` once");
                item.received = Some(format!("{whole} twice"));
            }
            Problem::HolderMemberTypeUnsupported { of, member, ty } => {
                item.expected = format!("a value of `{of}` without a table or a sparse matrix");
                item.received = Some(format!(
                    "{whole}, of `{ty}`, within the member {}",
                    s.name(member)
                ));
            }
            Problem::UnknownColumn { names } => {
                item.expected = "a column that the table's type declares".to_string();
                if !names.is_empty() {
                    let n: Vec<String> = names.iter().map(|x| s.name(x)).collect();
                    item.expected.push_str(&format!(": {}", n.join(", ")));
                }
                item.received = Some(whole);
                item.nearest = e.nearest.as_ref().map(|n| s.name(n));
                item.rename = true;
            }
            Problem::Repeats { first } => {
                // The words of `not_unique` of a cell or an element below,
                // with the place of the element that it repeats.
                item.expected = "a value that no other element holds".to_string();
                item.received = Some(format!(
                    "{}, as {}",
                    item.received
                        .clone()
                        .unwrap_or_else(|| "a value".to_string()),
                    s.path(first)
                ));
            }
            Problem::Attributes(found) | Problem::ValueAttributes { found, .. } => {
                item.expected = "a value without attributes beyond those of its type".to_string();
                item.received = Some(crate::problem::attributes_phrase(&found.attributes, s));
            }
            Problem::UnknownType(t) => {
                item.expected = "a value of a registered type".to_string();
                item.received = Some(super::facts::value_words(&t.to_string()));
            }
            Problem::RepeatedValue => {
                // A cell of a table's column, whose path names the column, or an
                // element of a vector.
                let column = e
                    .segments
                    .iter()
                    .any(|g| matches!(g, crate::problem::Segment::Column(_)));
                item.expected = if column {
                    "a value that no other row holds"
                } else {
                    "a value that no other element holds"
                }
                .to_string();
                item.fix = e.suggestion.as_ref().map(|a| a.text(s));
            }
            Problem::Text(t) => item.state(t, e, s),
            Problem::Quoted { text, withheld } => {
                item.state(crate::problem::quoted(text, withheld, s), e, s);
            }
            Problem::Typed(p) => item.state(&p.text(s), e, s),
            Problem::UnnamedType(x) => {
                let text = match host_path(seg, s) {
                    Some(member) => x.sentence_of(&member),
                    None => x.to_string(),
                };
                item.state(&text, e, s);
            }
            // A computed field's fault or error of evaluation.
            Problem::Rule(f) => {
                let text = problem.sentence(&[], None, None, None, s);
                item.state(&text, e, s);
                // The fault tells code at its start from words.
                if item.note.is_some() {
                    item.note = Some(ended(&f.capitalized(&text)));
                }
            }
            Problem::Evaluation(_) => {
                item.state(&problem.sentence(&[], None, None, None, s), e, s);
            }
            _ => {}
        }
        item
    }

    /// Writes the problem `e`, whose text `text` is a whole sentence, as the
    /// item's note, which a message prints without a label, and its action as
    /// the item's fix. The text states what was given, so that the item has no
    /// line `Expected:` or `Received:`. Beside a value found, the text is what
    /// the value must be, the line `Expected:`; the class of a refused column
    /// is a part of the text.
    fn state(&mut self, text: &str, e: &ValueError, s: &dyn Syntax) {
        if e.found.is_some() && e.code != "column_type" {
            self.expected = text.to_string();
            return;
        }
        self.note = Some(sentence(text)).filter(|t| !t.is_empty());
        self.expected = String::new();
        self.received = None;
        if self.fix.is_none() {
            self.fix = (e.suggestion.as_ref().map(|a| a.text(s)))
                .or_else(|| column_fix(e, s))
                .or_else(|| document_fix(e, s));
        }
    }

    /// The headline of the item alone, a value that fails its declared type:
    /// what it must be and what was given, `` `min` must be an integer, not
    /// 1.5. ``, for a code of [`STATED`] of the whole value; otherwise
    /// `` `min` has an invalid value. ``, whose lines state the rest.
    fn type_headline(&self) -> String {
        let stated = STATED.contains(&self.code.as_str());
        if !stated || self.place.is_some() || self.expected.is_empty() {
            return format!("{} has an invalid value.", self.subject);
        }
        let not = (self.received.iter())
            .map(|r| format!(", not {r}"))
            .collect::<String>();
        format!("{} must be {}{not}.", self.subject, self.expected)
    }

    /// What the value must be, or the whole sentence of a problem that has no
    /// such part: the column `expected` of the problems of a condition.
    pub(crate) fn requirement(self) -> String {
        match self.note {
            Some(note) if self.expected.is_empty() && !self.rule => note,
            _ => self.expected,
        }
    }
}

/// `text -> sentence`: `text` with a capital first letter and a final period.
/// A text that begins with a backtick or a digit keeps its first character. The
/// text of a fault goes through [`Fault::capitalized()`].
pub(super) fn sentence(text: &str) -> String {
    match text.is_empty() {
        true => String::new(),
        false => ended(&crate::message::capitalized(text)),
    }
}

/// `text` with a final period.
pub(super) fn ended(text: &str) -> String {
    let end = if text.ends_with('.') { "" } else { "." };
    format!("{text}{end}")
}

/// `(error, syntax) -> suggestion`: the call that writes a document with the
/// type and the versions that `e`, of a document without one of them, misses;
/// `None` for another problem.
fn document_fix(e: &ValueError, s: &dyn Syntax) -> Option<String> {
    (e.code == "document_form" && matches!(e.path.as_str(), "/$type" | "/$types")).then(|| {
        format!(
            "{} writes a document that {} reads",
            s.call(&call("R8::to_json", &[("x", reference("x"))])),
            s.function("R8::from_json")
        )
    })
}

/// `(error, syntax) -> suggestion`: the call that gives a column of the vector
/// that `e`, a column of no kind that R8 holds, was given; `None` for a class
/// without one and for another problem.
pub(crate) fn column_fix(e: &ValueError, s: &dyn Syntax) -> Option<String> {
    let (Some(Shown::Class(class)), "column_type") = (&e.found, e.code) else {
        return None;
    };
    let last = e.segments.len().saturating_sub(1);
    let column = s.path(&e.segments[last..]);
    let plain = column.strip_prefix('`').and_then(|c| c.strip_suffix('`'));
    let argument = plain.unwrap_or(&column);
    Some(column_from(class)?.replace("(x", &format!("({argument}")))
}

/// `(error, syntax) -> suggestion`: the call that gives a list of the dates or the
/// date-times that `e`, of an array of numpy's `datetime64`, was given, and the one that
/// gives numbers or texts of a list of another class of Python's library; `None` for
/// another array, another class, and another problem. A list of units below the
/// microsecond holds counts, so that its call takes the microseconds, and its words state
/// what that leaves out.
fn cells_fix(e: &ValueError, s: &dyn Syntax) -> Option<String> {
    let Some(Shown::Cells(found)) = &e.found else {
        return None;
    };
    let [class, cells] = &**found;
    let last = e.segments.len().saturating_sub(1);
    let path = s.path(&e.segments[last..]);
    let x = plain(&path);
    if class == "list" {
        let (call, gives) = match cells.as_str() {
            "time" => ("t.isoformat()", "texts"),
            "timedelta" => ("t.total_seconds()", "numbers of seconds"),
            "Decimal" | "Fraction" => ("float(t)", "doubles"),
            "UUID" => ("str(t)", "texts"),
            _ => return None,
        };
        return Some(format!("`[{call} for t in {x}]` gives a list of {gives}"));
    }
    let unit = cells.strip_prefix("datetime64")?;
    if class != "ndarray" {
        return None;
    }
    let unit = unit.trim_start_matches('[').trim_end_matches(']');
    Some(
        match unit.trim_start_matches(|c: char| c.is_ascii_digit()) {
            "ns" | "ps" | "fs" | "as" => format!(
                "`{x}.astype(\"datetime64[us]\").tolist()` gives a list of its date-times, without the digits below a microsecond"
            ),
            "Y" | "M" | "W" | "D" => format!("`{x}.tolist()` gives a list of its dates"),
            _ => format!("`{x}.tolist()` gives a list of its date-times"),
        },
    )
}

/// The words that name the function which gives a column of the vector of
/// the class `class`; `None` for another class. The classes are R's, which
/// name no class of another host.
fn column_from(class: &str) -> Option<&'static str> {
    Some(match class {
        "difftime" => {
            "as.numeric(x, units = \"hours\") gives numbers, and r8set(unit = ) then records their unit"
        }
        "integer64" => "as.character(x) gives its digits, and as.numeric(x) its numbers up to 2^53",
        "units" => "as.numeric(x) gives its numbers, and r8set(unit = ) then records their unit",
        "POSIXlt" => "as.POSIXct(x) gives a column",
        "haven_labelled" => "haven::as_factor(x) gives a factor",
        _ => return None,
    })
}

/// A path written as code, without its quotes.
pub(crate) fn plain(path: &str) -> &str {
    path.trim_matches('`')
}

/// The path `seg` as the host writes it, `None` where the host writes it as
/// the value itself, such as a part of the value's JSON form that the host's
/// path does not spell.
pub(crate) fn host_path(seg: &[Segment], s: &dyn Syntax) -> Option<String> {
    let p = s.path(seg);
    (!seg.is_empty() && p != s.path(&[])).then_some(p)
}

/// The subject of the problem at `seg`, its place, whether the place is a
/// row, and whether it is an element of the value: a table's cell, and the
/// code of a cell of open levels, is its column, at any depth, and its row; an
/// element of a vector of scalars, the value itself, is the value and the
/// element; a row of a table, the place of a rule that reads no column, is the
/// table and the row; a field or a column alone is itself; a deeper path is
/// its first part and the whole path; a path the host writes as the value
/// itself is the value.
fn place_of(seg: &[Segment], s: &dyn Syntax) -> (String, Option<String>, bool, bool) {
    if host_path(seg, s).is_none() {
        return ("the value".to_string(), None, false, false);
    }
    match seg {
        [Segment::Element(i, crate::problem::Held::Unboxed)] => (
            "the value".to_string(),
            Some(Position(*i).text(s)),
            false,
            true,
        ),
        [Segment::Element(i, _)] => (
            "the table".to_string(),
            Some(Position(*i).text(s)),
            true,
            false,
        ),
        [.., Segment::Column(_), Segment::Element(i, _)] => (
            s.path(&seg[..seg.len() - 1]),
            Some(Position(*i).text(s)),
            true,
            false,
        ),
        // The code of a cell of a column of open levels, whose JSON form is
        // `{"levels": [...], "codes": [...]}`.
        [
            ..,
            Segment::Column(_),
            Segment::Form(f),
            Segment::Element(i, _),
        ] if f == "/codes" => (
            s.path(&seg[..seg.len() - 2]),
            Some(Position(*i).text(s)),
            true,
            false,
        ),
        [_] => (s.path(seg), None, false, false),
        _ => {
            let (subject, whole) = (s.path(&seg[..1]), s.path(seg));
            // A part of the host's form that its path does not write, such as
            // an enum's tag, is the field itself.
            let place = (whole != subject).then_some(whole);
            (subject, place, false, false)
        }
    }
}

/// The problems of one subject and one code.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Group {
    /// The subject.
    pub subject: String,
    /// The code.
    pub code: String,
    /// What a value is expected to be.
    pub expected: String,
    /// Whether the places are rows.
    pub row: bool,
    /// Whether the places are elements of the value.
    pub element: bool,
    /// The places, in order, each once.
    pub places: Vec<String>,
    /// The number of problems.
    pub count: usize,
    /// The distinct values received, in the order they come, with their counts.
    pub values: Vec<(String, usize)>,
    /// The values received with their nearest allowed value or name, each once.
    pub nearest: Vec<(String, String)>,
    /// Whether the nearest are names.
    pub rename: bool,
    /// The word that counts missing values ([`Item::missing`]).
    pub missing: Option<&'static str>,
    /// The message that a rule declares.
    pub note: Option<String>,
    /// The action that the problems decide ([`Item::fix`]).
    pub fix: Option<String>,
}

/// The groups of `items`: one for each subject, code, and expectation, in the
/// order of their first item.
pub fn group(items: &[Item]) -> Vec<Group> {
    let mut out: Vec<Group> = Vec::new();
    // The headline states the problems that an `error_limit` item counts.
    for it in items.iter().filter(|i| i.problems_total.is_none()) {
        let at = out.iter().position(|g| {
            g.subject == it.subject
                && g.code == it.code
                && g.expected == it.expected
                // Two sentences of one code differ; the notes of one rule do not.
                && (it.rule || g.note == it.note)
        });
        let g = match at {
            Some(i) => &mut out[i],
            None => {
                out.push(Group {
                    subject: it.subject.clone(),
                    code: it.code.clone(),
                    expected: it.expected.clone(),
                    row: it.row,
                    element: it.element,
                    places: Vec::new(),
                    count: 0,
                    values: Vec::new(),
                    nearest: Vec::new(),
                    rename: it.rename,
                    missing: it.missing,
                    note: it.note.clone(),
                    fix: it.fix.clone(),
                });
                out.last_mut().expect("a group")
            }
        };
        g.count += 1;
        if let Some(p) = &it.place
            && !g.places.contains(p)
        {
            g.places.push(p.clone());
        }
        if let Some(v) = &it.received {
            match g.values.iter_mut().find(|(x, _)| x == v) {
                Some((_, n)) => *n += 1,
                None => g.values.push((v.clone(), 1)),
            }
            if let Some(n) = &it.nearest
                && !g.nearest.iter().any(|(x, _)| x == v)
            {
                g.nearest.push((v.clone(), n.clone()));
            }
        }
    }
    out
}

/// The first items of `items`, then `…` and the total where there are more,
/// separated by `sep`.
fn elide(items: &[String], total_word: &str, sep: &str) -> String {
    let shown = items
        .iter()
        .take(LISTED)
        .cloned()
        .collect::<Vec<_>>()
        .join(sep);
    if items.len() > LISTED {
        format!("{shown}{sep}… ({} {total_word})", items.len())
    } else {
        shown
    }
}

impl Group {
    /// The group's line: its subject, its count and places, and its code. The
    /// count of missing values names them, "2 `NA` values at rows 4, 272".
    fn line(&self) -> String {
        if self.places.is_empty() {
            return format!("{} [{}]", self.subject, self.code);
        }
        let missing = self.missing.map(|m| format!("{m} ")).unwrap_or_default();
        let values = if self.count == 1 { "value" } else { "values" };
        let at = if self.row || self.element {
            let word = match (self.row, self.places.len() == 1) {
                (true, true) => "row",
                (true, false) => "rows",
                (false, true) => "element",
                (false, false) => "elements",
            };
            format!("{word} {}", elide(&self.places, "in total", ", "))
        } else {
            // "position 2" where each place is "`by` at position 2" of the subject `by`.
            let within = |p: &String| {
                let rest = p.strip_prefix(&self.subject)?.strip_prefix(" at ")?;
                Some(rest.to_string())
            };
            let within: Option<Vec<String>> = self.places.iter().map(within).collect();
            elide(within.as_ref().unwrap_or(&self.places), "in total", ", ")
        };
        format!(
            "{}: {} {missing}{values} at {at} [{}]",
            self.subject,
            group_digits(self.count as u64),
            self.code
        )
    }

    /// The values received, each with its count where one repeats. A
    /// missing value (`missing_value`, `na_value`) is written once, without a
    /// count, which the group's line states; every other value keeps its
    /// count.
    fn received(&self) -> Option<String> {
        if self.values.is_empty() {
            return None;
        }
        let missing = matches!(self.code.as_str(), "missing_value" | "na_value");
        let counted = !missing && self.values.iter().any(|(_, n)| *n > 1);
        let items: Vec<String> = self
            .values
            .iter()
            .map(|(v, n)| {
                if counted {
                    format!("{v} ({n})")
                } else {
                    v.clone()
                }
            })
            .collect();
        // A received text that is itself a list, such as `the attributes
        // "levels" and "class"`, is separated from the next by a semicolon.
        let sep = if items
            .iter()
            .any(|v| v.contains(", ") || v.contains(" and "))
        {
            "; "
        } else {
            ", "
        };
        Some(elide(&items, "distinct", sep))
    }
}

/// The lines of `groups`: each group's line, indented two spaces, and its
/// lines `Expected:` and `Received:`, their labels ending at the 13th column,
/// as a message's own labels do, so that each text begins at the 15th.
pub fn detail(groups: &[Group]) -> String {
    let mut out = Vec::new();
    for g in groups {
        out.push(format!("  {}", g.line()));
        if let Some(n) = &g.note {
            out.push(format!("    {n}"));
        }
        if !g.expected.is_empty() {
            out.push(format!("  {:>11} {}", "Expected:", g.expected));
        }
        if let Some(r) = g.received() {
            out.push(format!("  {:>11} {}", "Received:", r));
        }
    }
    out = out.into_iter().map(super::one_line).collect();
    out.join("\n")
}

/// Whether `i` is the problem of a rule.
fn is_rule(i: &Item) -> bool {
    i.kind() != ProblemKind::Type
}

/// The problems of rules in `items` by their kind, `1 invalid rule`, `1 rule
/// violation`, and `2 cross-column rule violations`, where `across` names what
/// a rule of several reads, such as `column`.
fn rule_parts(items: &[Item], across: &str) -> Vec<String> {
    let invalid = items
        .iter()
        .filter(|i| i.kind() == ProblemKind::InvalidRule)
        .count();
    let rule = items
        .iter()
        .filter(|i| i.kind() == ProblemKind::Rule)
        .count();
    let cross = items
        .iter()
        .filter(|i| i.kind() == ProblemKind::CrossRule)
        .count();
    let mut out = Vec::new();
    if invalid > 0 {
        out.push(pluralize(invalid as u64, "invalid rule", "invalid rules"));
    }
    if rule > 0 {
        out.push(pluralize(rule as u64, "rule violation", "rule violations"));
    }
    if cross > 0 {
        out.push(pluralize(
            cross as u64,
            &format!("cross-{across} rule violation"),
            &format!("cross-{across} rule violations"),
        ));
    }
    out
}

/// The codes of problems of a whole column of a table, which a headline counts
/// as invalid columns: a computed column of another kind than the column it
/// replaces, and a `calc(type = )` other than a declared column's type.
const COLUMN_CODES: [&str; 2] = ["column_type_changed", "calc_type_declared"];

/// The headline of the problems `items` of the value `label`, written as code,
/// which names their kinds: the values that fail their types, as invalid
/// values in columns for a table, invalid columns for a table's whole
/// columns, and invalid fields for a struct; the violations of rules that read
/// one field or column; and those of rules that read several, cross-field or
/// cross-column. `what` is the action that failed for another operation than a
/// check (`"Cannot write"`), and `from` what the value comes from. A value of
/// R8's own type of tables is "The table", since its user gave a data frame or
/// a file; a table of a declared type is named by it.
pub fn headline(what: Option<&str>, label: &str, from: Option<&str>, items: &[Item]) -> String {
    let (listed, found) = listed(items);
    let items = &listed[..];
    let n = items.len();
    let label = match (label.trim_matches('`') == crate::ir::dispatch::RAVEN, what) {
        (true, None) => "The table",
        (true, Some(_)) => "the table",
        (false, _) => label,
    };
    let subject = match from {
        Some(f) => format!("{label} from {f}"),
        None => label.to_string(),
    };
    let types: Vec<&Item> = items.iter().filter(|i| !is_rule(i)).collect();
    let table = items.iter().any(|i| i.row || i.column);
    let mut parts = Vec::new();
    if !types.is_empty() {
        let t = types.len();
        parts.push(if types.iter().all(|i| i.row) {
            let mut columns: Vec<&str> = types.iter().map(|i| i.subject.as_str()).collect();
            columns.sort_unstable();
            columns.dedup();
            format!(
                "{} in {}",
                pluralize(t as u64, "invalid value", "invalid values"),
                pluralize(columns.len() as u64, "column", "columns")
            )
        } else if types
            .iter()
            .all(|i| i.column || COLUMN_CODES.contains(&i.code.as_str()))
        {
            pluralize(t as u64, "invalid column", "invalid columns")
        } else if types
            .iter()
            .all(|i| i.place.is_none() && i.subject != "the value")
        {
            pluralize(t as u64, "invalid field", "invalid fields")
        } else {
            pluralize(t as u64, "invalid value", "invalid values")
        });
    }
    parts.extend(rule_parts(items, if table { "column" } else { "field" }));
    if parts.is_empty() {
        parts.push(pluralize(n as u64, "problem", "problems"));
    }
    match (what, found) {
        (Some(w), Some(t)) => format!(
            "{w} {subject}: {} problems; the first {n} are listed: {}.",
            group_digits(t),
            and_list(&parts)
        ),
        (None, Some(t)) => format!(
            "{subject} has {} problems; the first {n} are listed: {}.",
            group_digits(t),
            and_list(&parts)
        ),
        (Some(w), None) => format!("{w} {subject}: {}.", and_list(&parts)),
        (None, None) if parts.len() > 1 => format!(
            "{subject} has {}: {}.",
            pluralize(n as u64, "problem", "problems"),
            and_list(&parts)
        ),
        (None, None) => format!("{subject} has {}.", parts[0]),
    }
}

/// The items of `items` that list problems, and the number of problems that
/// they stand for where a list closed by an `error_limit` item found more
/// than it holds: the items listed, and the problems that each such list
/// counted and does not hold.
fn listed(items: &[Item]) -> (Vec<Item>, Option<u64>) {
    let listed: Vec<Item> = items
        .iter()
        .filter(|i| i.problems_total.is_none())
        .cloned()
        .collect();
    let unlisted = items
        .iter()
        .filter_map(|i| Some(i.problems_total?.saturating_sub(i.problems_listed?)))
        .reduce(|a, b| a + b);
    let total = unlisted.map(|u| listed.len() as u64 + u);
    (listed, total)
}

/// The headline of the problems of a typed function's result, the function
/// `label` written as code, of the impl `from` where a method gives it: one
/// sentence, `` `g2()` returned a result that fails its return type.``, whatever the
/// number or kind of the problems, which the lines of [`detail`] give; and for
/// the guarantees, checked once the type holds, ``The result of `g2()` breaks
/// its guarantee `size`.``, or ``breaks 2 of its guarantees.`` Where none is
/// broken, and one has no answer or its evaluation fails, ``A guarantee of `g2()`
/// cannot be evaluated over its result.``
pub fn result_headline(label: &str, from: Option<&str>, items: &[Item]) -> String {
    let of = from.map_or_else(|| label.to_string(), |f| format!("{label} from {f}"));
    let by = from.map_or_else(String::new, |f| format!(" from {f}"));
    let code = from.unwrap_or(label);
    if !items.iter().any(|i| i.kind() == ProblemKind::Guarantee) {
        return format!(
            "{label} returned a result{by} that fails its return type. The arguments passed their checks; the code of {code} must return a value of that type."
        );
    }
    match guarantees(items, "guarantee_violation")[..] {
        [] => {}
        [one] => {
            return format!(
                "{label} returned a result{by} that breaks its {one}. The arguments passed their checks; the code of {code} must return a result that meets the guarantee."
            );
        }
        ref several => {
            let n = group_digits(several.len() as u64);
            return format!(
                "{label} returned a result{by} that breaks {n} of its guarantees. The arguments passed their checks; the code of {code} must return a result that meets each guarantee."
            );
        }
    }
    let what = guarantees_text(guarantees(items, "guarantee_error").len() as u64);
    format!("{what} of {of} cannot be evaluated over its result.")
}

/// `A guarantee` for one, and `2 guarantees`.
fn guarantees_text(n: u64) -> String {
    match n {
        1 => "A guarantee".to_string(),
        n => pluralize(n, "guarantee", "guarantees"),
    }
}

/// The guarantees among `items` with the code `code`, each once by its subject,
/// ``guarantee `size` `` or `guarantee 2`: a guarantee has one item for each
/// element of the value that fails it.
fn guarantees<'a>(items: &'a [Item], code: &str) -> Vec<&'a str> {
    let mut found: Vec<&str> = Vec::new();
    for i in items.iter().filter(|i| i.code == code) {
        if !found.contains(&i.subject.as_str()) {
            found.push(&i.subject);
        }
    }
    found
}

/// The items `items` of a typed function's result: the value, and an element
/// of a vector result, are the result.
pub fn of_result(items: &mut [Item]) {
    for i in items {
        if i.subject == "the value" {
            i.subject = "the result".to_string();
        }
    }
}

/// The headline of the problems `items` of the arguments of a call of the
/// function `label`, written as code, which names the arguments and the kind of
/// the problem, and the function for its guarantees alone: `` `n_threads` must
/// be an integer, not 1.5. ``, `` `n` is required. `` for a missing argument,
/// `` `n` violates a rule. ``, `` `rownames_to` and `drop_rownames` violate a
/// cross-argument rule. ``, `The call has 2 invalid values.`, and `The call has
/// 3 problems: 1 invalid value, 1 missing argument, and 1 rule violation.`
pub fn arguments_headline(label: &str, items: &[Item], s: &dyn Syntax) -> String {
    let (listed, found) = listed(items);
    let items = &listed[..];
    let n = items.len();
    let missing = |i: &Item| i.code == "missing_argument";
    // The entry of a call evaluates what its guarantees read of the arguments,
    // after their types and rules.
    let unread = items.iter().filter(|i| is_of_guarantee(&i.code)).count();
    if unread > 0 {
        let what = guarantees_text(unread as u64);
        return format!("{what} of {label} cannot be evaluated over its arguments.");
    }
    if let [i] = items {
        return match i.kind() {
            ProblemKind::Type if missing(i) => format!("{} is required.", i.subject),
            ProblemKind::Type => i.type_headline(),
            ProblemKind::InvalidRule => format!("{} fails its check.", i.subject),
            ProblemKind::Rule => match i.reads.first() {
                Some(a) => format!("{} violates a rule.", s.name(a)),
                None => "The call violates a rule.".to_string(),
            },
            ProblemKind::CrossRule => {
                let names: Vec<String> = i.reads.iter().map(|a| s.name(a)).collect();
                format!("{} violate a cross-argument rule.", and_list(&names))
            }
            ProblemKind::Guarantee => "The call breaks a guarantee.".to_string(),
        };
    }
    let types = items.iter().filter(|i| !is_rule(i) && !missing(i)).count();
    let absent = items.iter().filter(|i| missing(i)).count();
    let mut parts = Vec::new();
    if types > 0 {
        parts.push(pluralize(types as u64, "invalid value", "invalid values"));
    }
    if absent > 0 {
        parts.push(pluralize(
            absent as u64,
            "missing argument",
            "missing arguments",
        ));
    }
    parts.extend(rule_parts(items, "argument"));
    if let Some(t) = found {
        format!(
            "The call has {} problems; the first {n} are listed: {}.",
            group_digits(t),
            and_list(&parts)
        )
    } else if parts.len() > 1 {
        format!(
            "The call has {}: {}.",
            pluralize(n as u64, "problem", "problems"),
            and_list(&parts)
        )
    } else {
        format!(
            "The call has {}.",
            parts
                .pop()
                .unwrap_or_else(|| pluralize(n as u64, "problem", "problems"))
        )
    }
}

/// The headline of the problems `items` of options: `` `r8.math` must be a
/// string, not a logical vector. `` for one, and `2 options have invalid
/// values.`
pub fn options_headline(items: &[Item]) -> String {
    match items {
        [i] => i.type_headline(),
        _ => format!(
            "{} have invalid values.",
            pluralize(items.len() as u64, "option", "options")
        ),
    }
}

/// The suggestion of a write or a change of columns after which a rule of the
/// raven fails its check, such as a rule that compares the numbers of a column
/// that the change makes a column of strings: the raven's rules replaced, or
/// removed, before the change. `None` where no item is an invalid rule.
pub fn replace_rules_suggestion(items: &[Item]) -> Option<super::Suggestion> {
    use super::call::{call, hole, reference};
    items
        .iter()
        .any(|i| i.kind() == ProblemKind::InvalidRule)
        .then(|| {
            super::Suggestion::call(
                call(
                    "R8::to_raven",
                    &[("x", reference("x")), ("rules", hole("the rules"))],
                ),
                "replaces the raven's rules before the change; `list()` removes them",
            )
        })
}

/// The suggestions of the groups: for each value with a nearest allowed value,
/// at most `NEAREST` for each group, its replacement; for each name with a
/// nearest name, its rename; and the action that a problem decides
/// ([`Item::fix`]).
pub fn suggestions(groups: &[Group]) -> Vec<String> {
    let mut out = Vec::new();
    for g in groups {
        if let Some(s) = &g.fix
            && !out.contains(s)
        {
            out.push(s.clone());
        }
        for (v, n) in g.nearest.iter().take(NEAREST) {
            let s = if g.rename {
                format!("rename {v} to {n}")
            } else {
                format!(
                    "replace {v} with {n}, the nearest allowed value of {}",
                    g.subject
                )
            };
            if !out.contains(&s) {
                out.push(s);
            }
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A problem that is a whole sentence prints without a label, with its action
    /// as a suggestion; two sentences of one code at one subject are two groups.
    #[test]
    fn a_whole_sentence_is_a_note_without_a_label() {
        use crate::problem::r::RSyntax;
        let e = |text: &str, action: Option<&str>| ValueError {
            code: "matrix_form",
            segments: vec![Segment::Field("x".into())],
            problem: Some(Problem::Text(text.into())),
            suggestion: action.map(|a| a.to_string().into()),
            ..Default::default()
        };
        let errors = [
            e("a matrix must have two dimensions, not 3", None),
            e("`data` must be an array", Some("give an array")),
        ];
        let items = errors.each_ref().map(|e| Item::of(e, &RSyntax));
        let groups = group(&items);
        assert_eq!(
            detail(&groups),
            "  `x` [matrix_form]\n    A matrix must have two dimensions, not 3.\n  \
             `x` [matrix_form]\n    `data` must be an array."
        );
        assert_eq!(suggestions(&groups), ["give an array"]);
        let [first, _] = items;
        assert_eq!(
            first.requirement(),
            "A matrix must have two dimensions, not 3."
        );
        assert_eq!(
            errors[1].sentence(&RSyntax).as_deref(),
            Some("`x`: `data` must be an array; give an array.")
        );
    }

    /// An integer beyond R8's integers in a semi-structured value suggests
    /// a double of its value at its whole path; one of `type_integer()`
    /// suggests nothing.
    #[test]
    fn an_integer_out_of_range_in_a_semi_structured_value_suggests_a_double() {
        use crate::problem::r::RSyntax;
        let e = |semi_structured: bool| ValueError {
            code: "out_of_range",
            path: "/x/0".into(),
            segments: vec![
                Segment::Field("x".into()),
                Segment::Element(0, crate::problem::Held::Boxed),
            ],
            problem: Some(Problem::IntegerRange { semi_structured }),
            ..Default::default()
        };
        assert_eq!(
            e(true).fix(&crate::problem::Neutral).as_deref(),
            Some("give `/x/0` as a double")
        );
        assert_eq!(
            e(true).fix(&RSyntax).as_deref(),
            Some("give `x[[1]]` as a double, with `as.double()`")
        );
        assert_eq!(e(false).fix(&RSyntax), None);
    }

    /// The note of a rule's error of evaluation and of a rule's fault is
    /// their sentence in the host's syntax; the message holds the
    /// host-neutral one.
    #[test]
    fn a_rules_note_is_worded_in_the_hosts_syntax() {
        use crate::problem::r::RSyntax;
        use crate::rules::{Fault, Shape};
        let e = ValueError::rule_error(
            None,
            0,
            String::new(),
            Box::new(EvalError::Incomparable {
                left: Shown::Absent,
                right: Shown::Bool(true),
            }),
            Some(Box::default()),
        );
        assert_eq!(e.message, "cannot compare null and true");
        assert_eq!(
            Item::of(&e, &RSyntax).note.as_deref(),
            Some("cannot compare NULL and TRUE")
        );
        let fault = Fault::wrong(
            Shape::Form,
            crate::rules::fault::Part::Function("R8::set"),
            "must be",
            "a call",
        );
        let e = ValueError {
            code: "rule_type",
            rule_index: Some(0),
            message: fault.sentence(&crate::problem::Neutral),
            problem: Some(Problem::Rule(Box::new(fault.clone()))),
            ..Default::default()
        };
        assert_eq!(Item::of(&e, &RSyntax).note, Some(fault.sentence(&RSyntax)));
        assert_ne!(Some(e.message.clone()), Item::of(&e, &RSyntax).note);
        // A requirement is a sentence, and its hint a suggestion.
        let fault = Fault::required(Shape::Place, "a rule of a table", "must read", "one row")
            .hint("use the rule in a filter");
        let e = ValueError {
            code: "rule_aggregate",
            problem: Some(Problem::Rule(Box::new(fault))),
            ..e
        };
        let item = Item::of(&e, &RSyntax);
        assert_eq!(
            item.note.as_deref(),
            Some("A rule of a table must read one row.")
        );
        assert_eq!(item.fix.as_deref(), Some("use the rule in a filter"));
    }

    /// A value with more problems than its validation lists: the headline
    /// states the problems found and counts the listed ones by kind, and no
    /// group holds the `error_limit` item.
    #[test]
    fn a_headline_states_the_problems_past_the_limit() {
        use crate::ir::{Bound, DoubleType, FieldType};
        use crate::validate::ERROR_LIMIT;
        let ty = FieldType::Vec {
            element: Box::new(FieldType::Double(DoubleType {
                lower: Some(Bound::inclusive(0.0)),
                ..Default::default()
            })),
            min_length: None,
            max_length: None,
            unique: false,
        };
        let n = ERROR_LIMIT * 3;
        let value = serde_json::Value::from(vec![-1.0; n]);
        let errors =
            crate::ir::json::test_support::validate_field(&value, &ty, &crate::rules::NoLookup);
        let items: Vec<Item> = errors
            .iter()
            .map(|e| Item::of(e, &crate::problem::Neutral))
            .collect();
        assert_eq!(items.last().and_then(|i| i.problems_total), Some(n as u64));
        assert_eq!(
            items.last().and_then(|i| i.problems_listed),
            Some(ERROR_LIMIT as u64)
        );
        assert_eq!(
            headline(None, "`x`", None, &items),
            format!(
                "`x` has {n} problems; the first {ERROR_LIMIT} are listed: {ERROR_LIMIT} invalid values."
            )
        );
        assert_eq!(
            headline(Some("Cannot write"), "`x`", None, &items),
            format!(
                "Cannot write `x`: {n} problems; the first {ERROR_LIMIT} are listed: {ERROR_LIMIT} invalid values."
            )
        );
        assert_eq!(
            arguments_headline("`f()`", &items, &crate::problem::Neutral),
            format!(
                "The call has {n} problems; the first {ERROR_LIMIT} are listed: {ERROR_LIMIT} invalid values."
            )
        );
        let groups = group(&items);
        assert_eq!(groups.len(), 1);
        assert_eq!(groups[0].code, "below_min");
        // A problem of one item beside the validation's: counted once.
        let mut more = items.clone();
        more.push(cell("y", 1, "type_mismatch", "a number", "\"a\""));
        assert!(
            headline(None, "`x`", None, &more).starts_with(&format!("`x` has {} problems", n + 1)),
            "{}",
            headline(None, "`x`", None, &more)
        );
    }

    fn cell(column: &str, row: usize, code: &str, expected: &str, received: &str) -> Item {
        Item {
            problems_total: None,
            problems_listed: None,
            subject: format!("`{column}`"),
            place: Some(row.to_string()),
            row: true,
            element: false,
            column: false,
            code: code.into(),
            expected: expected.into(),
            received: Some(received.into()),
            nearest: None,
            fix: None,
            rename: false,
            missing: None,
            note: None,
            reads: Vec::new(),
            rule: false,
        }
    }

    #[test]
    fn groups_a_table_by_column_and_code() {
        let mut x = cell("sex", 2, "not_in_values", "one of \"f\" or \"m\"", "\"x\"");
        x.nearest = Some("\"f\"".into());
        let items = vec![
            cell("age", 1, "below_min", "a number at least 0", "-1"),
            cell("age", 2, "above_max", "a number at most 120", "130"),
            x,
            cell("age", 4, "below_min", "a number at least 0", "-3"),
            cell("sex", 4, "not_in_values", "one of \"f\" or \"m\"", "\"y\""),
        ];
        let g = group(&items);
        assert_eq!(
            headline(None, "`global::P`", None, &items),
            "`global::P` has 5 invalid values in 2 columns."
        );
        assert_eq!(
            detail(&g),
            "  `age`: 2 values at rows 1, 4 [below_min]\n    \
             Expected: a number at least 0\n    \
             Received: -1, -3\n  \
             `age`: 1 value at row 2 [above_max]\n    \
             Expected: a number at most 120\n    \
             Received: 130\n  \
             `sex`: 2 values at rows 2, 4 [not_in_values]\n    \
             Expected: one of \"f\" or \"m\"\n    \
             Received: \"x\", \"y\""
        );
        assert_eq!(
            suggestions(&g),
            ["replace \"x\" with \"f\", the nearest allowed value of `sex`"]
        );
    }

    #[test]
    fn a_missing_value_states_its_kind_its_form_and_its_type() {
        let double = || {
            Some(Problem::Present(Box::new(crate::ir::FieldType::Double(
                crate::ir::DoubleType::default(),
            ))))
        };
        let missing = |code: &'static str, segments: Vec<Segment>| ValueError {
            code,
            segments,
            problem: double(),
            found: Some(Shown::Missing),
            ..Default::default()
        };
        let cell = |i| {
            missing(
                "missing_value",
                vec![
                    Segment::Column("flipper_len".into()),
                    Segment::Element(i, crate::problem::Held::Boxed),
                ],
            )
        };
        let element = missing(
            "missing_value",
            vec![
                Segment::Field("v".into()),
                Segment::Element(1, crate::problem::Held::Unboxed),
            ],
        );
        let one = missing("na_value", vec![Segment::Field("x".into())]);
        let s = &crate::problem::RSyntax;
        let items: Vec<Item> = [cell(3), cell(271), element, one]
            .iter()
            .map(|e| Item::of(e, s))
            .collect();
        assert_eq!(
            detail(&group(&items)),
            "  `flipper_len`: 2 `NA` values at rows 4, 272 [missing_value]\n    \
             Expected: a number in every row, as type_double() requires\n    \
             Received: NA\n  \
             `v`: 1 `NA` value at `v[2]` [missing_value]\n    \
             Expected: a number in every element, as type_double() requires\n    \
             Received: NA\n  \
             `x` [na_value]\n    \
             Expected: a number, as type_double() requires\n    \
             Received: NA"
        );
        // The neutral syntax writes the missing value in its own words.
        let neutral = Item::of(&cell(3), &crate::problem::Neutral);
        assert_eq!(neutral.received.as_deref(), Some("a missing value"));
        let cells = [cell(3), cell(271)].map(|e| Item::of(&e, &crate::problem::Neutral));
        assert_eq!(
            detail(&group(&cells)).lines().next(),
            Some("  `/flipper_len`: 2 missing values at rows 3, 271 [missing_value]")
        );
    }

    #[test]
    fn a_vector_given_for_one_value_suggests_the_type_of_a_vector() {
        let e = ValueError {
            code: "scalar_length",
            path: "/dose".into(),
            segments: vec![Segment::Field("dose".into())],
            problem: Some(Problem::OneValue(Some(Box::new(
                crate::ir::FieldType::Double(crate::ir::DoubleType::default()),
            )))),
            found: Some(Shown::Length(3)),
            ..Default::default()
        };
        let item = Item::of(&e, &crate::problem::RSyntax);
        assert_eq!(
            item.fix.as_deref(),
            Some("declare `dose` as type_vec(type_double()) for several values")
        );
        assert_eq!(
            suggestions(&group(&[item])),
            ["declare `dose` as type_vec(type_double()) for several values"]
        );
    }

    /// A type of more than `SUGGESTED` values is written by its notation in
    /// a fix, where the fix was none.
    #[test]
    fn a_fix_past_the_bound_writes_the_types_notation() {
        use crate::ir::FieldType;
        let factor = FieldType::Factor {
            levels: (1..=60).map(|i| format!("L{i}").into()).collect(),
            ordered: false,
            missing: false,
        };
        let vec = FieldType::Vec {
            element: Box::new(factor.clone()),
            min_length: None,
            max_length: None,
            unique: false,
        };
        let one = ValueError {
            code: "scalar_length",
            path: "/site".into(),
            segments: vec![Segment::Field("site".into())],
            problem: Some(Problem::OneValue(Some(Box::new(factor.clone())))),
            found: Some(Shown::Length(3)),
            ..Default::default()
        };
        assert_eq!(
            Item::of(&one, &crate::problem::RSyntax).fix,
            Some(format!(
                "declare `site` as {} for several values",
                crate::ir::notation::notation(&vec, &crate::problem::RSyntax)
            ))
        );
        let held = FieldType::Integer(Default::default());
        let changed = ValueError {
            code: "column_type_changed",
            path: "/site".into(),
            segments: vec![Segment::Column("site".into())],
            problem: Some(Problem::ColumnType {
                held: Box::new(held.clone()),
                computed: Box::new(factor.clone()),
                integer: None,
                sensitive: false,
            }),
            ..Default::default()
        };
        assert_eq!(
            Item::of(&changed, &crate::problem::RSyntax).fix,
            Some(format!(
                "give `site` an expression of {}, or state its new type, {}, in `calc(expr, type = )`",
                crate::ir::notation::notation(&held, &crate::problem::RSyntax),
                crate::ir::notation::notation(&factor, &crate::problem::RSyntax)
            ))
        );
    }

    /// The refusal of a computed column of another kind writes the types in the
    /// host's words, and the number of a factor's levels where values are
    /// hidden or the column is `sensitive`, in the fix too.
    #[test]
    fn a_computed_column_of_another_kind_withholds_levels() {
        use crate::ir::FieldType;
        use crate::problem::{Neutral, RSyntax, ValuesHidden};
        let factor = FieldType::Factor {
            levels: ["SECRET1".into(), "SECRET2".into()].into(),
            ordered: false,
            missing: true,
        };
        let texts = |held: &FieldType,
                     computed: &FieldType,
                     sensitive: bool,
                     s: &dyn crate::problem::Syntax| {
            let e = ValueError {
                code: "column_type_changed",
                path: "/arm".into(),
                segments: vec![Segment::Column("arm".into())],
                problem: Some(Problem::ColumnType {
                    held: Box::new(held.clone()),
                    computed: Box::new(computed.clone()),
                    integer: None,
                    sensitive,
                }),
                ..Default::default()
            };
            let item = Item::of(&e, s);
            format!(
                "{} | {} | {}",
                e.sentence(s).unwrap(),
                item.expected,
                item.fix.unwrap()
            )
        };
        let double = FieldType::Double(Default::default());
        for (held, computed) in [(&factor, &double), (&double, &factor)] {
            assert!(texts(held, computed, false, &RSyntax).contains("SECRET1"));
            for syntax in [&RSyntax as &dyn crate::problem::Syntax, &Neutral] {
                let hidden = ValuesHidden {
                    syntax,
                    hidden: true,
                };
                // By the option, and by the mark of the column.
                for text in [
                    texts(held, computed, false, &hidden),
                    texts(held, computed, true, syntax),
                ] {
                    let expected = format!("factor of 2 levels or {}", syntax.missing_value());
                    assert!(text.contains(&expected), "{text}");
                    assert!(!text.contains("SECRET"), "{text}");
                }
            }
        }
    }

    #[test]
    fn a_vector_given_for_a_free_form_value_suggests_its_list_of_items() {
        let error = |vector: bool| ValueError {
            code: "not_semi_structured",
            path: "/j/a".into(),
            segments: vec![Segment::Field("j".into()), Segment::Key("a".into(), None)],
            problem: Some(Problem::semi_structured("a semi-structured value", vector)),
            found: Some(Shown::Kind("a numeric vector of length 2".into())),
            ..Default::default()
        };
        let item = Item::of(&error(true), &crate::problem::RSyntax);
        assert_eq!(
            suggestions(&group(&[item])),
            ["give `j[[\"a\"]]` as a list of its items, with `as.list()`"]
        );
        // A form of another kind suggests none; the host-neutral syntax words
        // the action without code.
        let other = Item::of(&error(false), &crate::problem::RSyntax);
        assert_eq!(other.fix, None);
        let neutral = Item::of(&error(true), &crate::problem::Neutral);
        assert_eq!(
            neutral.fix.as_deref(),
            Some("give `/j/a` as a list of its items")
        );
    }

    #[test]
    fn counts_repeated_values_and_elides_long_lists() {
        let items: Vec<Item> = (1..=8)
            .map(|r| {
                let v = if r % 3 == 0 { "-Inf" } else { "Inf" };
                cell("a", r, "above_max", "a number below Inf", v)
            })
            .collect();
        let g = group(&items);
        assert_eq!(
            detail(&g),
            "  `a`: 8 values at rows 1, 2, 3, 4, 5, … (8 in total) [above_max]\n    \
             Expected: a number below Inf\n    \
             Received: Inf (6), -Inf (2)"
        );
    }

    #[test]
    fn received_texts_that_are_lists_are_separated_by_semicolons() {
        let at = |place: &str, received: &str| Item {
            problems_total: None,
            problems_listed: None,
            subject: "`j`".into(),
            place: Some(place.into()),
            row: false,
            element: false,
            column: false,
            code: "unknown_attributes".into(),
            expected: "a value without attributes beyond those of its type".into(),
            received: Some(received.into()),
            nearest: None,
            fix: None,
            rename: false,
            missing: None,
            note: None,
            reads: Vec::new(),
            rule: false,
        };
        let items = vec![
            at("`j[[\"a\"]]`", "the attribute \"names\""),
            at("`j[[\"b\"]]`", "the attributes \"levels\" and \"class\""),
        ];
        assert_eq!(
            detail(&group(&items)),
            "  `j`: 2 values at `j[[\"a\"]]`, `j[[\"b\"]]` [unknown_attributes]\n    \
             Expected: a value without attributes beyond those of its type\n    \
             Received: the attribute \"names\"; the attributes \"levels\" and \"class\""
        );
    }

    #[test]
    fn a_struct_has_invalid_fields() {
        let field = |name: &str, code: &str, e: &str, r: &str| Item {
            problems_total: None,
            problems_listed: None,
            subject: format!("`{name}`"),
            place: None,
            row: false,
            element: false,
            column: false,
            code: code.into(),
            expected: e.into(),
            received: Some(r.into()),
            nearest: None,
            fix: None,
            rename: false,
            missing: None,
            note: None,
            reads: Vec::new(),
            rule: false,
        };
        let items = vec![
            field("n", "below_min", "an integer at least 1", "0"),
            field(
                "k",
                "type_mismatch",
                "a character vector",
                "a numeric vector",
            ),
        ];
        assert_eq!(
            headline(None, "`global::S`", None, &items),
            "`global::S` has 2 invalid fields."
        );
        assert_eq!(
            detail(&group(&items)),
            "  `n` [below_min]\n    \
             Expected: an integer at least 1\n    \
             Received: 0\n  \
             `k` [type_mismatch]\n    \
             Expected: a character vector\n    \
             Received: a numeric vector"
        );
        assert_eq!(
            headline(Some("Cannot write"), "`global::S`", None, &items),
            "Cannot write `global::S`: 2 invalid fields."
        );
    }

    /// A rule's problem, reading `reads`.
    fn rule(reads: &[&str], row: Option<usize>) -> Item {
        Item {
            problems_total: None,
            problems_listed: None,
            subject: "rule `r`".into(),
            place: row.map(|r| r.to_string()),
            row: row.is_some(),
            element: false,
            column: false,
            code: "rule_violation".into(),
            expected: "lo <= hi".into(),
            received: None,
            nearest: None,
            fix: None,
            rename: false,
            missing: None,
            note: None,
            reads: reads.iter().map(|r| r.to_string()).collect(),
            rule: true,
        }
    }

    /// A field's or an argument's problem of its type.
    fn typed(subject: &str) -> Item {
        Item {
            problems_total: None,
            problems_listed: None,
            subject: format!("`{subject}`"),
            place: None,
            row: false,
            element: false,
            column: false,
            code: "below_min".into(),
            expected: "an integer at least 1".into(),
            received: Some("0".into()),
            nearest: None,
            fix: None,
            rename: false,
            missing: None,
            note: None,
            reads: Vec::new(),
            rule: false,
        }
    }

    #[test]
    fn a_headline_names_the_kinds_of_the_problems() {
        use crate::problem::Neutral;
        assert_eq!(
            arguments_headline("`f()`", &[typed("n_threads")], &Neutral),
            "`n_threads` must be an integer at least 1, not 0."
        );
        assert_eq!(
            arguments_headline("`f()`", &[rule(&["n"], None)], &Neutral),
            "`n` violates a rule."
        );
        assert_eq!(
            arguments_headline(
                "`f()`",
                &[rule(&["rownames_to", "drop_rownames"], None)],
                &Neutral
            ),
            "`rownames_to` and `drop_rownames` violate a cross-argument rule."
        );
        assert_eq!(
            arguments_headline("`f()`", &[typed("a"), typed("b")], &Neutral),
            "The call has 2 invalid values."
        );
        assert_eq!(
            arguments_headline(
                "`f()`",
                &[typed("a"), rule(&["n"], None), rule(&["lo", "hi"], None)],
                &Neutral
            ),
            "The call has 3 problems: 1 invalid value, 1 rule violation, and 1 cross-argument rule violation."
        );
        assert_eq!(
            headline(None, "`global::S`", None, &[rule(&["lo", "hi"], None)]),
            "`global::S` has 1 cross-field rule violation."
        );
        assert_eq!(
            headline(
                None,
                "`global::P`",
                None,
                &[
                    cell("age", 1, "below_min", "a number at least 0", "-1"),
                    rule(&["lo", "hi"], Some(2)),
                ]
            ),
            "`global::P` has 2 problems: 1 invalid value in 1 column and 1 cross-column rule violation."
        );
        let invalid = Item {
            code: "rule_aggregate".into(),
            expected: "a rule of a table reads one row".into(),
            reads: Vec::new(),
            ..rule(&[], None)
        };
        assert_eq!(invalid.kind(), ProblemKind::InvalidRule);
        assert_eq!(
            headline(None, "`R8::Raven`", None, std::slice::from_ref(&invalid)),
            "The table has 1 invalid rule."
        );
        assert_eq!(
            headline(
                None,
                "`R8::Raven`",
                None,
                &[invalid, rule(&["lo", "hi"], Some(2))]
            ),
            "The table has 2 problems: 1 invalid rule and 1 cross-column rule violation."
        );
        assert_eq!(
            options_headline(&[typed("r8.math")]),
            "`r8.math` must be an integer at least 1, not 0."
        );
        assert_eq!(
            options_headline(&[typed("r8.math"), typed("r8.table_style")]),
            "2 options have invalid values."
        );
    }

    #[test]
    fn a_path_the_host_writes_as_nothing_is_the_value() {
        use crate::problem::{Neutral, r::RSyntax};
        let form = |f: &str| vec![Segment::Form(f.into())];
        let r = &RSyntax;
        assert_eq!(place_of(&[], r).0, "the value");
        assert_eq!(place_of(&form("/$columns"), r).0, "the value");
        assert_eq!(place_of(&form("/$columns/t/inner/zone"), r).0, "`t`");
        assert_eq!(place_of(&form("/$columns"), &Neutral).0, "`/$columns`");
    }

    #[test]
    fn a_result_fails_its_return_type_and_names_the_elements_of_a_vector() {
        let r = &crate::problem::RSyntax;
        // An element of a vector of scalars, the value itself, is the value
        // and the element; a row alone is the table's row.
        let unboxed = [Segment::Element(2, crate::problem::Held::Unboxed)];
        assert_eq!(
            place_of(&unboxed, r),
            ("the value".to_string(), Some("3".to_string()), false, true)
        );
        let boxed = [Segment::Element(2, crate::problem::Held::Boxed)];
        assert_eq!(place_of(&boxed, r).0, "the table");
        let element = |at: &str, received: &str| Item {
            place: Some(at.into()),
            row: false,
            element: true,
            column: false,
            subject: "the value".into(),
            ..cell("x", 1, "below_min", "a number at least 0", received)
        };
        let mut items = vec![element("1", "-1"), element("3", "-2")];
        of_result(&mut items);
        assert_eq!(
            detail(&group(&items)),
            "  the result: 2 values at elements 1, 3 [below_min]\n    \
             Expected: a number at least 0\n    \
             Received: -1, -2"
        );
        assert_eq!(
            result_headline("`g2()`", None, &[]),
            "`g2()` returned a result that fails its return type. The arguments passed their checks; the code of `g2()` must return a value of that type."
        );
        assert_eq!(
            result_headline("`f()`", Some("its method for `ty11::A`"), &[]),
            "`f()` returned a result from its method for `ty11::A` that fails its return type. The arguments passed their checks; the code of its method for `ty11::A` must return a value of that type."
        );
    }
}
