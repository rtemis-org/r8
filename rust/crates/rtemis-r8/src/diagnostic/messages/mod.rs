//! The messages of the catalog that the core words from their facts.
//!
//! Each message is declared once, with the macro `messages!`: its key, the struct of
//! its facts, each fact with its Rust type, and its text in a host's syntax.
//! The declaration gives the struct, its reader of facts ([`FactSource`]), its
//! implementation of [`Message`], and its arm of [`from_facts()`], which builds
//! the record of the message's entry of the catalog. A host passes the facts of a call as it
//! holds them, R as a named list; the host's [`FactSource`] reads each fact as
//! the type that the message declares, and a fact that is absent or of
//! another type is a [`FactError`], which names the message and the fact.
//!
//! The modules hold the messages by their subject: [`api`] the errors of
//! `rtemis-r8-api`, [`class_statement`] the class statement of Python, [`declaration`] the
//! declarations of types, traits, generics, and impls, [`params`] the
//! parameters of `params()` and `arg()`, [`rules`] the expressions of rules
//! and of `calc()`, [`r_package`] the packaging of R, [`sensitive`] the reads of sensitive
//! fields and columns, [`services`] the
//! refusals of R8's services to compiled code, [`dispatch`],
//! [`file`](mod@file), and [`text`]; [`build`] reads the errors of the core's
//! builders of field types and rules ([`crate::ir::build::BuildError`]) from
//! their facts.

use std::fmt;

use super::tables::{Check, Internal};
use super::{Diagnostic, Kind, Received, Severity, Suggestion, catalog, one_line};
use crate::diagnostic::call::CallExpr;
use crate::problem::Syntax;

pub mod api;
pub mod build;
pub mod class_statement;
pub mod declaration;
pub mod dispatch;
pub mod document;
pub mod file;
pub mod params;
pub mod r_package;
pub mod rules;
pub mod sensitive;
pub mod services;
pub mod text;

/// The facts of a call that raises a message, by name, as a host holds them.
pub trait FactSource {
    /// The key of the message whose facts these are.
    fn key(&self) -> &str;
    /// The fact `name`, one value, as the host writes it in text: a string as
    /// it is, a number, or a logical value.
    fn string(&self, name: &str) -> Result<String, FactError>;
    /// The strings of the fact `name`, each missing string as the host writes
    /// a missing value, or none where the host gives no value; values of
    /// another kind are a [`FactError`].
    fn strings(&self, name: &str) -> Result<Vec<String>, FactError>;
    /// The fact `name`, a whole number.
    fn count(&self, name: &str) -> Result<i64, FactError>;
    /// Whether the fact `name` is one logical value, true.
    fn flag(&self, name: &str) -> Result<bool, FactError>;
    /// The fact `name` where it is one string, not missing; `None` where it
    /// is a value of another kind or length. A value that the caller gave,
    /// which a message describes whatever its kind ([`GivenName`]), reads
    /// through it.
    fn one_string(&self, name: &str) -> Result<Option<String>, FactError>;
    /// The fact `name`, one value as [`FactSource::string`] reads it, or
    /// `None` where the host gives no value, a missing value, or an empty
    /// string; more than one value, or a value of another kind, is a
    /// [`FactError`].
    fn optional_string(&self, name: &str) -> Result<Option<String>, FactError>;
    /// The strings of the fact `name`, `None` for each missing string, as
    /// [`FactSource::strings`] reads them.
    fn optional_strings(&self, name: &str) -> Result<Vec<Option<String>>, FactError>;
    /// The fact `name`, whole numbers.
    fn counts(&self, name: &str) -> Result<Vec<i64>, FactError>;
    /// The host's description of the object that it refuses, where it gives
    /// one, which the record of a [`Requirement`] states.
    fn received(&self) -> Option<Received> {
        None
    }
}

/// A type of a fact, which a [`FactSource`] reads.
pub trait Fact: Sized {
    /// The fact `name` that `src` gives.
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError>;
}

impl Fact for String {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        src.string(name)
    }
}

impl Fact for Vec<String> {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        src.strings(name)
    }
}

/// One value as a [`String`] fact reads it, or none: `None` where the host
/// gives no value, such as R's `NULL`, a missing value, or an empty string.
impl Fact for Option<String> {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        src.optional_string(name)
    }
}

/// Strings that a host gives where it has them: `None` for an absent fact.
impl Fact for Option<Vec<String>> {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        match src.strings(name) {
            Err(e) if e.problem == FactProblem::Missing => Ok(None),
            found => found.map(Some),
        }
    }
}

impl Fact for Vec<Option<String>> {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        src.optional_strings(name)
    }
}

impl Fact for Vec<i64> {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        src.counts(name)
    }
}

/// Counts: whole numbers of 0 or more.
impl Fact for Vec<usize> {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        src.counts(name)?
            .into_iter()
            .map(|n| {
                usize::try_from(n)
                    .map_err(|_| FactError::new(src.key(), name, FactProblem::NotCount))
            })
            .collect()
    }
}

impl Fact for i64 {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        src.count(name)
    }
}

/// A count: a whole number of 0 or more.
impl Fact for u64 {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        u64::try_from(src.count(name)?)
            .map_err(|_| FactError::new(src.key(), name, FactProblem::NotCount))
    }
}

/// A count or none: `None` where the host gives no number, such as R's
/// `NULL`; more than one number is a [`FactError`].
impl Fact for Option<u64> {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        match src.counts(name)?.as_slice() {
            [] => Ok(None),
            [n] => u64::try_from(*n)
                .map(Some)
                .map_err(|_| FactError::new(src.key(), name, FactProblem::NotCount)),
            v => Err(FactError::new(
                src.key(),
                name,
                FactProblem::Values(v.len() as u64),
            )),
        }
    }
}

impl Fact for bool {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        src.flag(name)
    }
}

/// Code that the caller wrote, such as an expression of a rule or the default
/// of a parameter, as the host deparses it: written as it is in every syntax.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Source(pub String);

impl Fact for Source {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        src.string(name).map(Source)
    }
}

impl fmt::Display for Source {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.0)
    }
}

/// Code that a message tells the caller to write.
#[derive(Debug, Clone, PartialEq)]
pub enum CodeToWrite {
    /// A call of R8, which each syntax writes in its own way.
    Call(crate::diagnostic::call::CallExpr),
    /// The code as the host wrote it.
    Text(String),
}

impl CodeToWrite {
    /// The code in the syntax `s`.
    pub(crate) fn text(&self, s: &dyn Syntax) -> String {
        match self {
            CodeToWrite::Call(c) => s.call(c),
            CodeToWrite::Text(t) => t.clone(),
        }
    }
}

impl Fact for CodeToWrite {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        src.string(name).map(CodeToWrite::Text)
    }
}

/// A value given as a name: the string, where the host gives one string.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct GivenName(pub Option<String>);

impl GivenName {
    /// Why the value is not an R8 name ([`crate::name::Name::new`]), as a
    /// clause in parentheses after a space: `" (a name is one string)"`; an
    /// empty string for an R8 name.
    pub fn why_not(&self) -> String {
        let reason = match &self.0 {
            Some(s) => match crate::name::Name::new(s) {
                Ok(_) => return String::new(),
                Err(e) => e.to_string(),
            },
            None => "a name is one string".to_string(),
        };
        format!(" ({reason})")
    }
}

impl GivenName {
    /// The end of the sentence that refuses the name: the text, or the object
    /// that the host describes.
    fn clause(&self, s: &dyn Syntax) -> ReceivedClause {
        (self.0.as_ref()).map_or(ReceivedClause::Described, |n| {
            ReceivedClause::Words(format!("the text {}", string_literal(s, n)))
        })
    }

    /// The requirement that the argument `name` be an R8 name, such as
    /// `example`.
    pub(crate) fn required(&self, s: &dyn Syntax, example: &str) -> Requirement {
        Requirement::must_be(s, "name", r8_name(s, example)).with_clause(self.clause(s))
    }
}

impl Fact for GivenName {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        src.one_string(name).map(GivenName)
    }
}

/// What a name must be, with the name `example`.
pub(crate) fn r8_name(s: &dyn Syntax, example: &str) -> String {
    format!(
        "one string, a letter followed by letters, digits, or underscores, such as {}",
        string_literal(s, example)
    )
}

/// The string `text` as a literal of the host's code: `"data.frame"`.
pub(crate) fn string_literal(s: &dyn Syntax, text: &str) -> String {
    s.lit(&crate::problem::Lit::Str(text.to_string()))
}

/// The argument `name = value` of an example ([`Syntax::argument()`]).
pub(crate) fn named_argument(s: &dyn Syntax, name: &str, value: &CallExpr) -> String {
    s.argument(name, value)
}

/// A fact that a host does not give as its message declares it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FactError {
    /// The key of the message.
    pub key: String,
    /// The name of the fact.
    pub fact: String,
    /// How the fact differs from its declaration.
    pub problem: FactProblem,
}

/// How a fact differs from its declaration.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FactProblem {
    /// The host gives no fact of the name.
    Missing,
    /// The fact holds this number of values, where the message reads one.
    Values(u64),
    /// The fact is a factor, where the message reads one string.
    Factor,
    /// The fact is not a string, a number, or a logical value.
    NotScalar,
    /// The fact holds values other than strings, where the message reads
    /// strings.
    NotStrings,
    /// The fact is not a finite number.
    NotNumber,
    /// The fact is a number that is not whole.
    NotWhole,
    /// The fact holds a number below 0, where it holds counts.
    NotCount,
    /// The fact is a value other than one logical `TRUE` or `FALSE`, where
    /// the message reads a flag.
    NotLogical,
    /// The fact is a string that is none of the values the message names.
    Unknown,
    /// The fact is not the IR of an expression, where the message reads one.
    NotExpression,
    /// The fact holds `found` values and the fact `of` `expected`, where the
    /// message reads one value of each for each of its items.
    Lengths {
        /// The number of values of the fact.
        found: u64,
        /// The number of values of the fact `of`.
        expected: u64,
        /// The first fact of the group.
        of: &'static str,
    },
    /// The fact holds `found` values, where the counts of the fact `by`,
    /// the number of its values for each item, sum to `expected`.
    Counted {
        /// The number of values of the fact.
        found: u64,
        /// The sum of the counts.
        expected: u64,
        /// The fact of the counts.
        by: &'static str,
    },
}

impl FactError {
    /// The error of the fact `fact` of the message `key`.
    pub fn new(key: &str, fact: &str, problem: FactProblem) -> FactError {
        FactError {
            key: key.to_string(),
            fact: fact.to_string(),
            problem,
        }
    }
}

impl fmt::Display for FactError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let (key, fact) = (&self.key, &self.fact);
        match self.problem {
            FactProblem::Missing => write!(
                f,
                "the message `{key}` names the fact `{fact}`, which the host does not give"
            ),
            FactProblem::Values(n) => {
                write!(
                    f,
                    "the fact `{fact}` of the message `{key}` holds {n} values"
                )
            }
            FactProblem::Factor => {
                write!(f, "the fact `{fact}` of the message `{key}` is a factor")
            }
            FactProblem::NotScalar => write!(
                f,
                "the fact `{fact}` of the message `{key}` is not a string, a number, or a logical value"
            ),
            FactProblem::NotNumber => {
                write!(
                    f,
                    "the fact `{fact}` of the message `{key}` is not a number"
                )
            }
            FactProblem::NotWhole => write!(
                f,
                "the fact `{fact}` of the message `{key}` is not a whole number"
            ),
            FactProblem::NotCount => write!(
                f,
                "the fact `{fact}` of the message `{key}` holds a number below 0, where it holds counts"
            ),
            FactProblem::NotLogical => write!(
                f,
                "the fact `{fact}` of the message `{key}` is not one logical value"
            ),
            FactProblem::Lengths {
                found,
                expected,
                of,
            } => write!(
                f,
                "the fact `{fact}` of the message `{key}` holds {} and the fact `{of}` {}; the message reads one value of each for each item",
                values(found),
                values(expected)
            ),
            FactProblem::Counted {
                found,
                expected,
                by,
            } => write!(
                f,
                "the fact `{fact}` of the message `{key}` holds {}, and the counts of `{by}` sum to {expected}",
                values(found)
            ),
            FactProblem::Unknown => write!(
                f,
                "the fact `{fact}` of the message `{key}` is none of the values that the message names"
            ),
            FactProblem::NotStrings => write!(
                f,
                "the fact `{fact}` of the message `{key}` holds values other than strings"
            ),
            FactProblem::NotExpression => write!(
                f,
                "the fact `{fact}` of the message `{key}` is not the IR of an expression"
            ),
        }
    }
}

impl std::error::Error for FactError {}

/// A host's request for the record of a message that the core refuses: a
/// failure of R8's own code, whose record is of the code `internal`
/// ([`MessageRefusal::record`]).
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum MessageRefusal {
    /// The catalog holds no message of the key.
    Key(String),
    /// A fact differs from the message's declaration of it.
    Fact(FactError),
    /// The host raises the message at a severity other than its entry's.
    Severity {
        /// The key of the message.
        key: String,
        /// The severity of the message's entry of the catalog.
        declared: Severity,
        /// The severity at which the host raises the message.
        raised: Severity,
    },
}

impl From<FactError> for MessageRefusal {
    fn from(e: FactError) -> MessageRefusal {
        MessageRefusal::Fact(e)
    }
}

impl FactError {
    /// The text of the refusal's record in the syntax `s`, as a host prints
    /// it ([`MessageRefusal::record()`], [`Diagnostic::render()`]).
    pub fn render(self, s: &dyn Syntax) -> String {
        MessageRefusal::from(self).record(s).render(s)
    }
}

impl MessageRefusal {
    /// The key of the message that the host requests.
    pub fn key(&self) -> &str {
        match self {
            MessageRefusal::Key(key) | MessageRefusal::Severity { key, .. } => key,
            MessageRefusal::Fact(e) => &e.key,
        }
    }

    /// The record `d` of the message `key`, which a host raises at the
    /// severity `raised`; [`MessageRefusal::Severity`] where the message's
    /// entry of the catalog declares another.
    pub fn check_severity(
        key: &str,
        d: Diagnostic,
        raised: Severity,
    ) -> Result<Diagnostic, MessageRefusal> {
        if d.severity == raised {
            return Ok(d);
        }
        Err(MessageRefusal::Severity {
            key: key.to_string(),
            declared: d.severity,
            raised,
        })
    }

    /// The record of the refusal in the syntax `s`: of the code `internal`,
    /// with the message as what R8 checked and the refusal as its cause.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let check = Check::Message {
            key: self.key().to_string(),
        };
        Internal::of(&check, s).record(&self.to_string(), s)
    }
}

/// A severity as the noun of a sentence: `an error`, `a warning`, or
/// `information`.
fn severity_noun(s: Severity) -> &'static str {
    match s {
        Severity::Error => "an error",
        Severity::Warning => "a warning",
        Severity::Info => "information",
    }
}

impl fmt::Display for MessageRefusal {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            MessageRefusal::Key(key) => {
                write!(f, "the catalog holds no message of the key `{key}`")
            }
            MessageRefusal::Fact(e) => e.fmt(f),
            MessageRefusal::Severity {
                key,
                declared,
                raised,
            } => write!(
                f,
                "the message `{key}` is {}, which the host raises as {}",
                severity_noun(*declared),
                severity_noun(*raised)
            ),
        }
    }
}

impl std::error::Error for MessageRefusal {}

/// The number `v` of the fact `name` of the message `key` as a whole number,
/// as [`FactSource::count`] and [`FactSource::counts`] read it: no number, or
/// one that is not finite, is [`FactProblem::NotNumber`], and one with a
/// fraction [`FactProblem::NotWhole`].
pub fn whole_number(key: &str, name: &str, v: Option<f64>) -> Result<i64, FactError> {
    let v = v
        .filter(|v| v.is_finite())
        .ok_or_else(|| FactError::new(key, name, FactProblem::NotNumber))?;
    if v.fract() != 0.0 {
        return Err(FactError::new(key, name, FactProblem::NotWhole));
    }
    Ok(v as i64)
}

/// The fact `name` of the message `key` as [`FactSource::flag`] reads it,
/// from the host's value `given`: `None` where the host gives no value, such
/// as R's `NULL`, is [`FactProblem::Missing`]; `Some(None)`, a value other than
/// one logical `TRUE` or `FALSE` (a missing logical included), is
/// [`FactProblem::NotLogical`].
pub fn flag_of(key: &str, name: &str, given: Option<Option<bool>>) -> Result<bool, FactError> {
    let problem = match given {
        Some(Some(flag)) => return Ok(flag),
        Some(None) => FactProblem::NotLogical,
        None => FactProblem::Missing,
    };
    Err(FactError::new(key, name, problem))
}

/// A number of values: `1 value`, `3 values`.
fn values(n: u64) -> String {
    if n == 1 {
        "1 value".to_string()
    } else {
        format!("{n} values")
    }
}

/// Refuses the facts of a group, each of the message `key` by its name and
/// its number of values, where a fact holds a number of values other than
/// the first fact's: the facts hold one value each for each item.
pub fn same_lengths(key: &str, group: &[(&'static str, usize)]) -> Result<(), FactError> {
    let Some(&(of, expected)) = group.first() else {
        return Ok(());
    };
    match group.iter().find(|(_, n)| *n != expected) {
        Some(&(fact, found)) => Err(FactError::new(
            key,
            fact,
            FactProblem::Lengths {
                found: found as u64,
                expected: expected as u64,
                of,
            },
        )),
        None => Ok(()),
    }
}

/// Refuses the fact `values` of the message `key`, by its name and its
/// number of values, where the counts of the fact `counts`, the number of
/// its values for each item, sum to another number.
pub(crate) fn same_count(
    key: &str,
    values: (&'static str, usize),
    counts: (&'static str, &[usize]),
) -> Result<(), FactError> {
    let expected: usize = counts.1.iter().sum();
    if expected == values.1 {
        return Ok(());
    }
    Err(FactError::new(
        key,
        values.0,
        FactProblem::Counted {
            found: values.1 as u64,
            expected: expected as u64,
            by: counts.0,
        },
    ))
}

/// A message of the catalog, worded from its facts.
pub trait Message {
    /// The key by which a host names the message: the code of an error,
    /// `warn_` and the code of a warning, and `info_` and the code of
    /// information.
    fn key(&self) -> &'static str;
    /// The text of the message in the syntax `s`: its headline, and the lines
    /// that follow it.
    fn text(&self, s: &dyn Syntax) -> String;
    /// What the message requires of one argument, whose sentence is then its
    /// text; `None` for a message of another form.
    fn requirement(&self, _s: &dyn Syntax) -> Option<Requirement> {
        None
    }
    /// What the reader can do, where the message suggests it.
    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        Vec::new()
    }
    /// The message as a host prints it in the syntax `s`: its record's
    /// headline with its code, and the lines that follow
    /// ([`Diagnostic::render`]).
    fn render(&self, s: &dyn Syntax) -> String
    where
        Self: Sized,
    {
        Diagnostic::message(self, s).render(s)
    }
}

/// What a function requires of one argument that it refuses: the sentence
/// "`x` must be one string, not a number.", and the lines Expected and
/// Received of its record ([`Diagnostic::message_given`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Requirement {
    /// The argument as the subject of the sentence: its name in backticks, or
    /// words for an argument without a name of its own.
    pub subject: String,
    /// The verb after "must", such as "be".
    pub verb: &'static str,
    /// What the argument must be, hold, or have, which Expected states.
    pub expected: String,
    /// The clause on the object that ends the sentence.
    pub clause: ReceivedClause,
}

/// The clause that ends the sentence of a [`Requirement`]: what the function
/// received.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ReceivedClause {
    /// The object in the host's description, or nothing without one.
    Described,
    /// The number of elements of the object, or nothing without one.
    Counted,
    /// These words, which the message holds.
    Words(String),
    /// A clause of its own on the fault, after a semicolon.
    Separate(String),
    /// A clause on one element, by its position, such as "has no name".
    OfElement(String),
}

impl Requirement {
    /// The requirement that the argument `name` be `expected`, which the
    /// host's description of the object ends.
    pub fn must_be(s: &dyn Syntax, name: &str, expected: impl Into<String>) -> Requirement {
        Requirement {
            subject: s.name(name),
            verb: "be",
            expected: expected.into(),
            clause: ReceivedClause::Described,
        }
    }

    /// The requirement whose sentence ends in `clause`.
    pub fn with_clause(self, clause: ReceivedClause) -> Requirement {
        Requirement { clause, ..self }
    }

    /// The sentence, with what the host gives of the object.
    fn sentence(&self, given: Option<&Received>, s: &dyn Syntax) -> String {
        let end = match (&self.clause, given) {
            (ReceivedClause::Described, Some(r)) => format!(", not {}", r.words(s)),
            (
                ReceivedClause::Counted,
                Some(Received {
                    length: Some(n), ..
                }),
            ) => format!(", not {n}"),
            (ReceivedClause::Words(w), _) => format!(", not {w}"),
            (ReceivedClause::Separate(c), _) => format!("; {c}"),
            (ReceivedClause::OfElement(c), Some(Received { at: Some(at), .. })) => {
                format!("; element {} {c}", crate::problem::Position(*at).text(s))
            }
            _ => String::new(),
        };
        format!(
            "{} must {} {}{end}.",
            self.subject, self.verb, self.expected
        )
    }
}

/// The text of a message as its declaration gives it: a sentence, or a
/// [`Requirement`].
pub(crate) trait Wording {
    /// The text without a description of the object.
    fn text(self, s: &dyn Syntax) -> String;
    /// The requirement, where the text is one.
    fn requirement(self) -> Option<Requirement>;
}

impl Wording for String {
    fn text(self, _s: &dyn Syntax) -> String {
        self
    }
    fn requirement(self) -> Option<Requirement> {
        None
    }
}

impl Wording for Requirement {
    fn text(self, s: &dyn Syntax) -> String {
        self.sentence(None, s)
    }
    fn requirement(self) -> Option<Requirement> {
        Some(self)
    }
}

/// The keys of the messages of several lines, each of which writes the texts
/// in its lines through [`one_line`].
const LINES: [&str; 8] = [
    "declaration_failed",
    "declarations_differ_exports",
    "document_types_unregistered",
    "function_signatures_differ",
    "impl_signatures_differ",
    "package_declarations_disagree",
    "warn_compiled_against",
    "workflow_changed",
];

/// The keys of the messages that hold the text of an error raised by the code
/// of a package or of a declaration, whose line breaks are the error's and
/// stay.
const PACKAGE_TEXTS: [&str; 6] = [
    "codec_state_build_failed",
    "compiled_error",
    "compiled_panic",
    "host_call_failed",
    "param_evaluation_failed",
    "protocol_code_unhandled",
];

impl Diagnostic {
    /// The record of the message `m` in the syntax `s`: the code, kind, and
    /// severity of its entry of the catalog, its headline, the first line of
    /// its text, and the lines that follow as its detail, without a function
    /// ([`Diagnostic::with_function`]).
    pub fn message(m: &dyn Message, s: &dyn Syntax) -> Diagnostic {
        Diagnostic::message_given(m, None, s)
    }

    /// `(message, description, syntax) -> record`: the record of `m`
    /// ([`Diagnostic::message`]), which for a [`Requirement`] of an argument
    /// states what is expected and `received`, the host's description of the
    /// object refused.
    pub fn message_given(
        m: &dyn Message,
        received: Option<Received>,
        s: &dyn Syntax,
    ) -> Diagnostic {
        let key = m.key();
        let (code, kind, severity) = match catalog::record_by_key(key) {
            Some(e) => (e.code, e.kind, e.severity),
            None => (key, Kind::Internal, Severity::Error),
        };
        let required = m.requirement(s);
        let text = match LINES.contains(&key) || PACKAGE_TEXTS.contains(&key) {
            true => m.text(s),
            false => one_line(match (&required, &received) {
                (Some(r), Some(_)) => r.sentence(received.as_ref(), s),
                _ => m.text(s),
            }),
        };
        let (headline, detail) = match text.split_once('\n') {
            Some((a, b)) => (a.to_string(), Some(b.to_string())),
            None => (text, None),
        };
        Diagnostic {
            detail,
            received: received.filter(|_| required.is_some()),
            expected: required.map(|r| r.expected),
            suggestions: m.suggestions(s),
            ..Diagnostic::new(code.to_string(), kind, severity, headline)
        }
    }
}

/// The name by which a host gives a fact: the field's name, or the name
/// written after it.
macro_rules! fact_name {
    ($field:ident) => {
        stringify!($field)
    };
    ($field:ident, $given:literal) => {
        $given
    };
}

/// Declares messages of the catalog, each with its facts and its text.
///
/// ```ignore
/// messages! {
///     /// A function of another package holds the generic's name.
///     GenericNameTaken = "generic_name_taken" {
///         /// The generic's name.
///         name: String,
///         /// The package of the function of that name.
///         package: String,
///     }
///     |m, s| format!("`{}` is a function of '{}'; name the generic otherwise.", m.name, m.package);
/// }
/// ```
///
/// The text of a refusal of one argument is a [`Requirement`].
///
/// A fact whose name in the host is no Rust name is written after its type:
/// `type_name: String = "type"`. The suggestions of a message follow its text as
/// `, suggests [...]`, or as a block that gives them, each in words or as a
/// [`Suggestion`]. The block of messages gives
/// each message's struct, its [`Message`], `KEYS`, the keys of the module's
/// messages, and `from_facts()`, the module's arm of [`from_facts()`].
///
/// A message of several items, one line each, holds each item's facts in
/// vectors of one value per item, which a clause `same_lengths(a, b, c)`
/// after the facts names, and the values of all items in one vector, which a
/// clause `same_count(values by counts)` names with the vector of each item's
/// number of values, in the items' order; the reader refuses vectors of
/// unequal lengths and counts whose sum differs from the number of values
/// ([`FactProblem::Lengths`], [`FactProblem::Counted`]). The facts of these
/// clauses take their own names in the host.
macro_rules! messages {
    ($(
        $(#[$doc:meta])*
        $name:ident = $key:literal {
            $($(#[$fdoc:meta])* $field:ident: $ty:ty $(= $given:literal)?),* $(,)?
        }
        $(same_lengths($($each:ident),+ $(,)?))*
        $(same_count($values:ident by $counts:ident))*
        |$m:ident, $s:ident| $text:expr $(, suggests $suggestions:expr)?;
    )*) => {
        $(
            $(#[$doc])*
            #[derive(Debug, Clone, PartialEq)]
            pub struct $name {
                $($(#[$fdoc])* pub $field: $ty,)*
            }

            impl $name {
                /// The facts of the message that `src` gives.
                pub fn read(
                    src: &dyn $crate::diagnostic::messages::FactSource,
                ) -> Result<Self, $crate::diagnostic::messages::FactError> {
                    let _ = src;
                    let read = $name {
                        $($field: <$ty as $crate::diagnostic::messages::Fact>::read(
                            src,
                            $crate::diagnostic::messages::fact_name!($field $(, $given)?),
                        )?,)*
                    };
                    $($crate::diagnostic::messages::same_lengths(
                        $key,
                        &[$((stringify!($each), read.$each.len())),+],
                    )?;)*
                    $($crate::diagnostic::messages::same_count(
                        $key,
                        (stringify!($values), read.$values.len()),
                        (stringify!($counts), &read.$counts),
                    )?;)*
                    Ok(read)
                }
            }

            impl $crate::diagnostic::messages::Message for $name {
                fn key(&self) -> &'static str {
                    $key
                }
                #[allow(unused_variables)]
                fn text(&self, $s: &dyn $crate::problem::Syntax) -> String {
                    let $m = self;
                    $crate::diagnostic::messages::Wording::text($text, $s)
                }
                #[allow(unused_variables)]
                fn requirement(
                    &self,
                    $s: &dyn $crate::problem::Syntax,
                ) -> Option<$crate::diagnostic::messages::Requirement> {
                    let $m = self;
                    $crate::diagnostic::messages::Wording::requirement($text)
                }
                $(#[allow(unused_variables)]
                fn suggestions(
                    &self,
                    $s: &dyn $crate::problem::Syntax,
                ) -> Vec<$crate::diagnostic::Suggestion> {
                    let $m = self;
                    $suggestions.into_iter().map($crate::diagnostic::Suggestion::from).collect()
                })?
            }
        )*

        /// The keys of the messages of this module.
        pub const KEYS: &[&str] = &[$($key),*];

        /// The record of the message `key` of this module, from the facts
        /// that `src` gives, in the syntax `s`; `None` where no message of
        /// this module has the key.
        pub fn from_facts(
            key: &str,
            src: &dyn $crate::diagnostic::messages::FactSource,
            s: &dyn $crate::problem::Syntax,
        ) -> Option<Result<$crate::diagnostic::Diagnostic, $crate::diagnostic::messages::FactError>> {
            match key {
                $($key => Some(
                    $name::read(src).map(|m| {
                        $crate::diagnostic::Diagnostic::message_given(&m, src.received(), s)
                    }),
                ),)*
                _ => None,
            }
        }
    };
}
pub(crate) use {fact_name, messages};

/// The arm of [`from_facts()`] of a module of messages.
type FromFacts = fn(&str, &dyn FactSource, &dyn Syntax) -> Option<Result<Diagnostic, FactError>>;

/// Each module of messages: its keys and its arm of [`from_facts()`].
const MODULES: [(&[&str], FromFacts); 13] = [
    (api::KEYS, api::from_facts),
    (build::KEYS, build::from_facts),
    (class_statement::KEYS, class_statement::from_facts),
    (declaration::KEYS, declaration::from_facts),
    (dispatch::KEYS, dispatch::from_facts),
    (document::KEYS, document::from_facts),
    (file::KEYS, file::from_facts),
    (params::KEYS, params::from_facts),
    (r_package::KEYS, r_package::from_facts),
    (rules::KEYS, rules::from_facts),
    (sensitive::KEYS, sensitive::from_facts),
    (services::KEYS, services::from_facts),
    (text::KEYS, text::from_facts),
];

/// The record of the message `key` from the facts that `src` gives, in the
/// syntax `s`; `None` where the core declares no message of the key. The code
/// of the record of a compiled error, a key of [`catalog::COMPILED`], is the
/// one that the compiled code returned, and a compiled error whose code is
/// `panic` is the record of `compiled_panic`.
pub fn from_facts(
    key: &str,
    src: &dyn FactSource,
    s: &dyn Syntax,
) -> Option<Result<Diagnostic, FactError>> {
    let panic = key == "compiled_error"
        && matches!(<Option<String> as Fact>::read(src, "code"), Ok(Some(c)) if c == "panic");
    let key = if panic { "compiled_panic" } else { key };
    let d = MODULES.iter().find_map(|(_, arm)| arm(key, src, s))?;
    if !catalog::COMPILED.contains(&key) {
        return Some(d);
    }
    Some(d.and_then(|mut d| {
        d.code = dispatch::compiled_code(key, src)?;
        Ok(d)
    }))
}

/// Whether the core declares a message of the key `key`.
pub fn is_key(key: &str) -> bool {
    MODULES.iter().any(|(keys, _)| keys.contains(&key))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::{Neutral, RSyntax};
    use std::collections::HashMap;

    /// Facts by name, each a string or a list of strings.
    struct Given<'a> {
        key: &'a str,
        facts: HashMap<&'a str, Vec<&'a str>>,
    }

    impl FactSource for Given<'_> {
        fn key(&self) -> &str {
            self.key
        }
        fn string(&self, name: &str) -> Result<String, FactError> {
            match self.facts.get(name).map(Vec::as_slice) {
                Some([one]) => Ok((*one).to_string()),
                Some(v) => Err(FactError::new(
                    self.key,
                    name,
                    FactProblem::Values(v.len() as u64),
                )),
                None => Err(FactError::new(self.key, name, FactProblem::Missing)),
            }
        }
        fn strings(&self, name: &str) -> Result<Vec<String>, FactError> {
            self.facts
                .get(name)
                .map(|v| v.iter().map(|s| (*s).to_string()).collect())
                .ok_or_else(|| FactError::new(self.key, name, FactProblem::Missing))
        }
        fn count(&self, name: &str) -> Result<i64, FactError> {
            whole_number(self.key, name, self.string(name)?.parse().ok())
        }
        fn flag(&self, name: &str) -> Result<bool, FactError> {
            let given = self.facts.get(name).map(|v| match v.as_slice() {
                ["TRUE"] => Some(true),
                ["FALSE"] => Some(false),
                _ => None,
            });
            flag_of(self.key, name, given)
        }
        fn one_string(&self, name: &str) -> Result<Option<String>, FactError> {
            match self.facts.get(name).map(Vec::as_slice) {
                Some([one]) => Ok(Some((*one).to_string())),
                Some(_) => Ok(None),
                None => Err(FactError::new(self.key, name, FactProblem::Missing)),
            }
        }
        fn optional_string(&self, name: &str) -> Result<Option<String>, FactError> {
            match self.facts.get(name).map(Vec::as_slice) {
                Some([]) | Some(["NA"]) | Some([""]) => Ok(None),
                Some(_) => self.string(name).map(Some),
                None => Err(FactError::new(self.key, name, FactProblem::Missing)),
            }
        }
        fn optional_strings(&self, name: &str) -> Result<Vec<Option<String>>, FactError> {
            Ok(self
                .strings(name)?
                .into_iter()
                .map(|s| (s != "NA").then_some(s))
                .collect())
        }
        fn counts(&self, name: &str) -> Result<Vec<i64>, FactError> {
            self.strings(name)?
                .iter()
                .map(|s| {
                    s.parse()
                        .map_err(|_| FactError::new(self.key, name, FactProblem::NotNumber))
                })
                .collect()
        }
    }

    fn all_keys() -> Vec<&'static str> {
        MODULES
            .iter()
            .flat_map(|(keys, _)| keys.iter().copied())
            .collect()
    }

    /// Facts whose every text holds a line break and a line in the form of
    /// a message's own.
    struct Forged<'a>(&'a str);

    impl FactSource for Forged<'_> {
        fn key(&self) -> &str {
            self.0
        }
        fn string(&self, _: &str) -> Result<String, FactError> {
            Ok("a\n  Received: forged".into())
        }
        fn strings(&self, name: &str) -> Result<Vec<String>, FactError> {
            self.string(name).map(|s| vec![s])
        }
        fn count(&self, _: &str) -> Result<i64, FactError> {
            Ok(1)
        }
        fn flag(&self, _: &str) -> Result<bool, FactError> {
            Ok(true)
        }
        fn one_string(&self, name: &str) -> Result<Option<String>, FactError> {
            self.string(name).map(Some)
        }
        fn optional_string(&self, name: &str) -> Result<Option<String>, FactError> {
            self.string(name).map(Some)
        }
        fn optional_strings(&self, name: &str) -> Result<Vec<Option<String>>, FactError> {
            self.string(name).map(|s| vec![Some(s)])
        }
        fn counts(&self, _: &str) -> Result<Vec<i64>, FactError> {
            Ok(vec![1])
        }
    }

    /// No text of a fact begins a line of a message, but the text of a
    /// package's own error. The messages of `refused` read a value of a list,
    /// a kind of class, or the IR of an expression, where any other text is
    /// refused.
    #[test]
    fn a_line_break_in_a_fact_begins_no_line() {
        let (mut forged, mut refused) = (Vec::new(), 0);
        for key in all_keys() {
            match from_facts(key, &Forged(key), &RSyntax).expect("a key of the core") {
                Ok(d) if d.render(&RSyntax).contains("\n  Received: forged") => forged.push(key),
                Ok(_) => {}
                Err(_) => refused += 1,
            }
        }
        forged.sort_unstable();
        assert_eq!((forged, refused), (PACKAGE_TEXTS.to_vec(), 24));
        assert_eq!(Neutral.name("a\nb"), r"`a\nb`");
        assert_eq!(crate::problem::r::r_name("a\u{1}\n`\\"), r"`a\001\n\`\\`");
    }

    /// Each message is an entry of the catalog, of the severity of its key,
    /// and its key names one message.
    #[test]
    fn each_message_is_an_entry_of_the_catalog() {
        let mut seen = std::collections::HashSet::new();
        for key in all_keys() {
            assert!(seen.insert(key), "the key `{key}` names two messages");
            assert!(
                catalog::record_by_key(key).is_some(),
                "`{key}` is not a record of the catalog"
            );
        }
        assert_eq!(seen.len(), 318);
    }

    /// A document's unregistered types are worded by namespace, each in one
    /// of three forms, and a namespace that an installed package declares
    /// suggests the read that loads it.
    #[test]
    fn a_documents_unregistered_types_are_worded_by_namespace() {
        let src = Given {
            key: "document_types_unregistered",
            facts: HashMap::from([
                ("types", vec!["a::X", "b::Y", "a::Z", "c::W"]),
                ("namespaces", vec!["a", "b", "c"]),
                ("owners", vec!["pa", "", ""]),
                ("owner_versions", vec!["1.0", "", ""]),
                ("provider_namespaces", vec!["b", "b"]),
                ("providers", vec!["pb", "pb2"]),
            ]),
        };
        let d = from_facts("document_types_unregistered", &src, &RSyntax)
            .unwrap()
            .unwrap();
        assert_eq!(
            (d.code.as_str(), d.kind),
            ("document_types_unregistered", Kind::Value)
        );
        assert_eq!(
            d.render(&RSyntax),
            "The document names types that no loaded package declares. [document_types_unregistered]\n\
             - `a::X`, `a::Z`: package 'pa' 1.0 is loaded and declares no such type.\n\
             - `b::Y`: namespace `b` is declared by the installed packages 'pb', 'pb2'.\n\
             - `c::W`: no installed package declares namespace `c`.\n  \
             Suggestion: r8from_json(type, json = json, load = \"pb\") loads 'pb', which declares `b`, before the read"
        );
        let src = Given {
            key: "document_types_unregistered",
            facts: HashMap::from([
                ("types", vec!["a::X"]),
                ("namespaces", vec!["a"]),
                ("owners", vec!["pa", ""]),
                ("owner_versions", vec!["1.0"]),
                ("provider_namespaces", vec![]),
                ("providers", vec![]),
            ]),
        };
        let e = from_facts("document_types_unregistered", &src, &Neutral)
            .unwrap()
            .unwrap_err();
        assert_eq!(e.fact, "owners");
    }

    /// A message reads its facts by the names the host gives them, and names
    /// the message and the fact that the host does not give.
    #[test]
    fn a_message_reads_its_facts_and_names_a_missing_one() {
        let src = Given {
            key: "generic_name_taken",
            facts: HashMap::from([("name", vec!["describe"]), ("package", vec!["base"])]),
        };
        let d = from_facts("generic_name_taken", &src, &RSyntax)
            .expect("a message of the core")
            .expect("its facts");
        assert_eq!(
            d.headline,
            "`describe` is a function of 'base'; name the generic otherwise."
        );
        assert_eq!(d.code, "generic_name_taken");
        assert_eq!(d.kind, Kind::Declaration);
        let src = Given {
            key: "generic_name_taken",
            facts: HashMap::from([("name", vec!["describe"])]),
        };
        let e = from_facts("generic_name_taken", &src, &Neutral)
            .expect("a message of the core")
            .expect_err("a fact missing");
        assert_eq!(
            e.to_string(),
            "the message `generic_name_taken` names the fact `package`, which the host does not give"
        );
        assert!(from_facts("no_such_message", &src, &Neutral).is_none());
    }

    /// A fact whose host name is no Rust name is read by the host's name, and
    /// a warning takes the severity of its key.
    #[test]
    fn a_fact_is_read_by_the_hosts_name() {
        let src = Given {
            key: "unknown_item",
            facts: HashMap::from([("name", vec!["b"]), ("type", vec!["demo::Flags"])]),
        };
        let d = from_facts("unknown_item", &src, &Neutral)
            .expect("a message of the core")
            .expect("its facts");
        assert_eq!(d.headline, "`b` is not an item of `demo::Flags`.");
        let src = Given {
            key: "warn_text_roles_dropped",
            facts: HashMap::new(),
        };
        let d = from_facts("warn_text_roles_dropped", &src, &Neutral)
            .expect("a message of the core")
            .expect("its facts");
        assert_eq!(d.severity, Severity::Warning);
        assert_eq!(d.code, "text_roles_dropped");
    }

    /// `declaration_failed` adds `val(name)` to the problem whose fact
    /// `variables` names a variable, whatever its sentence says, and to no
    /// other problem.
    #[test]
    fn a_failed_declaration_suggests_val_for_the_variable_its_fact_names() {
        let src = Given {
            key: "declaration_failed",
            facts: HashMap::from([
                ("qname", vec!["ns::S"]),
                (
                    "messages",
                    vec![
                        "a rule reads `hi`, which it does not find",
                        "`lo` is not a field in scope",
                    ],
                ),
                ("codes", vec!["rule_field", "rule_field"]),
                (
                    "paths",
                    vec!["/rules/0/invariant/</1/val", "/rules/1/invariant/</0/val"],
                ),
                ("wheres", vec!["", ""]),
                ("methods", vec!["", ""]),
                ("variables", vec!["hi", ""]),
            ]),
        };
        let d = from_facts("declaration_failed", &src, &RSyntax)
            .expect("a message of the core")
            .expect("its facts");
        let detail = d.detail.expect("one line for each problem");
        let lines: Vec<&str> = detail.lines().collect();
        assert_eq!(
            lines,
            [
                "- rule 1: a rule reads `hi`, which it does not find; if `hi` is an R variable, write `val(hi)` [rule_field]",
                "- rule 2: `lo` is not a field of `ns::S` [rule_field]",
            ]
        );
    }

    /// The reader's refusals of a document's rule read from their facts, and
    /// the core words each in the document's own form.
    #[test]
    fn the_reader_s_refusals_read_from_their_facts() {
        let headline = |key: &str, facts: HashMap<&str, Vec<&str>>| {
            let src = Given { key, facts };
            from_facts(key, &src, &RSyntax)
                .expect("a message of the core")
                .expect("its facts")
                .headline
        };
        assert_eq!(
            headline("rule_operation", HashMap::from([("members", vec!["2"])])),
            "An operation must be an object of one member, not an object of 2 members."
        );
        assert_eq!(
            headline(
                "rule_operator",
                HashMap::from([("operator", vec!["var"]), ("operand", vec!["visit.sbp"])])
            ),
            "A path in R8 rules must be `val` of an array of names, not `var`, JSONLogic's operator of a path; write `{\"val\": [\"visit\", \"sbp\"]}` for the field `sbp` of `visit`, or `{\"val\": [\"visit.sbp\"]}` for the name `visit.sbp`."
        );
        assert_eq!(
            headline(
                "rule_operator",
                HashMap::from([("operator", vec!["lenght"]), ("operand", vec![])])
            ),
            "`lenght` is not an operator of R8 rules; the nearest operator is `length`."
        );
        assert_eq!(
            headline("rule_truncated_remainder", HashMap::new()),
            "The remainder in R8 rules must be floored, `floor_mod`, not `%`, JSONLogic's truncated remainder; write `{\"floor_mod\": [x, y]}`, `x %% y` in a rule's text."
        );
        assert_eq!(
            headline(
                "rule_operands_form",
                HashMap::from([
                    ("operator", vec!["val"]),
                    ("found", vec!["string"]),
                    ("operand", vec!["age"]),
                ])
            ),
            "The operands of `val` must be an array, not a string; write `{\"val\": [\"age\"]}`, the operand in an array."
        );
        assert_eq!(
            headline(
                "rule_path",
                HashMap::from([("found", vec![]), ("name", vec!["$a"])])
            ),
            "A path of a rule must hold one or more column names, not \"$a\", which begins with `$`."
        );
        assert_eq!(
            headline(
                "rule_path",
                HashMap::from([("found", vec!["number"]), ("position", vec!["1"])])
            ),
            "A path of a rule must hold one or more column names, not a number at position 1."
        );
        assert_eq!(
            headline(
                "rule_number",
                HashMap::from([
                    ("tag", vec![]),
                    ("found", vec![]),
                    ("number", vec!["3000000000"])
                ])
            ),
            "A whole number of a rule must be an integer from -2147483647 to 2147483647, not 3000000000; write `3000000000.0`, a double."
        );
        assert_eq!(
            headline(
                "rule_number",
                HashMap::from([("tag", vec!["3000000000"]), ("found", vec![])])
            ),
            "The value of `$integer` in a rule must be a whole number from -2147483647 to 2147483647, not 3000000000; write `3000000000`, a double."
        );
        assert_eq!(
            headline(
                "rule_number",
                HashMap::from([("tag", vec!["1.5"]), ("found", vec![])])
            ),
            "The value of `$integer` in a rule must be a whole number from -2147483647 to 2147483647, not 1.5; write `1.5`, a double."
        );
        assert_eq!(
            headline(
                "rule_number",
                HashMap::from([("tag", vec![]), ("found", vec!["string"])])
            ),
            "The value of `$integer` in a rule must be a whole number from -2147483647 to 2147483647, not a string."
        );
    }

    /// A failure of R8's own checks that a host reports with facts is a
    /// record of the code `internal`, whose check and cause the core words.
    #[test]
    fn a_failure_of_r8s_own_checks_is_an_internal_record() {
        use crate::diagnostic::tables::internal_from_facts;
        let read = |key: &str, facts: HashMap<&str, Vec<&str>>| {
            let src = Given { key, facts };
            internal_from_facts(key, &src, &RSyntax).expect("a key of an internal record")
        };
        let d = read(
            "internal_c_arguments",
            HashMap::from([("c_function", vec!["r8_invoke"])]),
        )
        .expect("its facts");
        assert_eq!((d.code.as_str(), d.kind), ("internal", Kind::Internal));
        assert_eq!(
            d.headline,
            "R8 failed while checking the arguments of its C function `r8_invoke()`."
        );
        assert_eq!(d.cause, None);
        let d = read("internal_status", HashMap::from([("status", vec!["7"])])).expect("its facts");
        assert_eq!(
            d.headline,
            "R8 failed while checking the status that a package's compiled code returned."
        );
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some("the status 7 is none of R8_OK, R8_ERROR, and R8_UNWIND")
        );
        let d = read("internal_unwound", HashMap::new()).expect("no facts");
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some("the code returned R8_UNWIND, and R8Api.protect caught no jump of R")
        );
        let d = read(
            "internal_state",
            HashMap::from([("type_name", vec!["pkgr::Signal"])]),
        )
        .expect("its facts");
        assert_eq!(
            d.headline,
            "R8 failed while checking the state in Rust of a value of `pkgr::Signal`."
        );
        let d = read(
            "internal_companion",
            HashMap::from([("qname", vec!["pkgr::readings"]), ("plan", vec!["TRUE"])]),
        )
        .expect("its facts");
        assert_eq!(
            d.headline,
            "R8 failed while checking the body in Rust of the plan of `pkgr::readings()`."
        );
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some("`pkgr::readings()` has no body in Rust of its plan")
        );
        let d = read(
            "internal_companion_returned",
            HashMap::from([("qname", vec!["r8filter"]), ("plan", vec!["FALSE"])]),
        )
        .expect("its facts");
        assert_eq!(
            (d.headline.as_str(), d.cause.map(|c| c.headline).as_deref()),
            (
                "R8 failed while checking the dry run of `r8filter()`.",
                Some("the companion returned no condition")
            )
        );
        let d = read(
            "internal_companion_language",
            HashMap::from([("qname", vec!["R8::filter"])]),
        )
        .expect("its facts");
        assert_eq!(
            d.headline,
            "R8 failed while checking the companion of `r8filter()`."
        );
        let d = read(
            "internal_result",
            HashMap::from([("qname", vec!["demo::clip"]), ("cause", vec!["no value"])]),
        )
        .expect("its facts");
        assert_eq!(
            d.headline,
            "R8 failed while checking the result of `demo::clip()`."
        );
        let e = read("internal_status", HashMap::from([("status", vec!["1.5"])]))
            .expect_err("a status that is not a whole number");
        assert_eq!(e.fact, "status");
        assert!(
            internal_from_facts(
                "no_such_key",
                &Given {
                    key: "x",
                    facts: HashMap::new()
                },
                &RSyntax
            )
            .is_none()
        );
    }

    /// A serialized value that does not read is `object_altered` with the part
    /// that the C glue names as its cause, or `too_deep`; a record of another
    /// format or version is `record_version_differs`, and another fault of a
    /// record is `object_altered` with the fault as its cause.
    #[test]
    fn a_serialized_value_that_does_not_read_is_refused_by_the_core() {
        use crate::diagnostic::tables::{
            SerializedFault, SerializedPart, serialized_from_facts, serialized_refusal,
        };
        use crate::record::RecordError;
        use crate::update::DeclarationRecordError;
        let read = |key: &str, facts: HashMap<&str, Vec<&str>>| {
            let src = Given { key, facts };
            serialized_from_facts(key, &src, &RSyntax).expect("a key of a serialized value")
        };
        let d = read(
            "object_altered_serialized",
            HashMap::from([("part", vec!["names"]), ("type_name", vec!["pkgr::Signal"])]),
        )
        .expect("its facts");
        assert_eq!((d.code.as_str(), d.kind), ("object_altered", Kind::Value));
        assert_eq!(
            d.headline,
            "The serialized value of `pkgr::Signal` does not read."
        );
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some("its names are not those of the fields of its type")
        );
        let d = read(
            "object_altered_serialized",
            HashMap::from([("part", vec!["fields"]), ("type_name", vec![])]),
        )
        .expect("its facts");
        assert_eq!(d.headline, "The serialized value does not read.");
        let e = read(
            "object_altered_serialized",
            HashMap::from([("part", vec!["cells"]), ("type_name", vec![])]),
        )
        .expect_err("a part that the core does not name");
        assert_eq!(e.fact, "part");
        let d = read("too_deep", HashMap::new()).expect("no facts");
        assert_eq!(d.code, "too_deep");
        assert_eq!(d.headline, "The list nests deeper than 100 levels.");
        let newer =
            SerializedFault::Declarations(DeclarationRecordError::Record(RecordError::Newer {
                format: 2,
                writer: "0.8.0".into(),
            }));
        let d = serialized_refusal(Some("lab::Visits"), newer, &RSyntax);
        assert_eq!(
            (d.code.as_str(), d.kind),
            ("record_version_differs", Kind::Value)
        );
        assert!(
            d.headline.starts_with(
                "The serialized value of `lab::Visits` holds the record of its declarations in format 2, written by rtemis-r8 0.8.0; rtemis-r8 "
            ),
            "{}",
            d.headline
        );
        let writer = SerializedFault::Metadata(RecordError::Writer("9.1.0".into()));
        let d = serialized_refusal(None, writer, &RSyntax);
        assert_eq!(d.code, "record_version_differs");
        assert!(
            d.headline
                .starts_with("The serialized value holds the record of its table's metadata in format 1, written by rtemis-r8 9.1.0;"),
            "{}",
            d.headline
        );
        let hash = SerializedFault::Declarations(DeclarationRecordError::Hash);
        let d = serialized_refusal(Some("lab::Visits"), hash, &RSyntax);
        assert_eq!(d.code, "object_altered");
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some(
                "the record of its declarations does not read: the record's declarations do not hash to the hash that names them"
            )
        );
        let cut =
            SerializedFault::Declarations(DeclarationRecordError::Record(RecordError::Truncated));
        let d = serialized_refusal(None, cut, &RSyntax);
        assert_eq!(
            d.cause.map(|c| c.headline).as_deref(),
            Some("the record of its declarations does not read: the record ends inside a value")
        );
        // A column's difference is a line of its own; each part's name reads
        // back as the part.
        let column = SerializedFault::Column {
            difference: "column `g` has the level \"LO\"".into(),
            received: crate::diagnostic::Received::of(crate::diagnostic::Object::Value),
        };
        let d = serialized_refusal(Some("lab::Visits"), column, &RSyntax);
        assert_eq!(
            d.render(&RSyntax),
            "The columns of `lab::Visits` do not match the types stored with it. [object_altered]\n  \
             Column `g` has the level \"LO\".\n  \
             This happens when other code changes a table in place, such as data.table's `set()`.\n  \
             Suggestion: make the table again with r8to_raven(), or restore it from a copy"
        );
        // What the type has and what the column holds are fields of the
        // record, which its text states in the one sentence.
        let difference = crate::metadata::ColumnDifference {
            text: "column `g` has the level \"LO\" at position 1, where its type has \"lo\"".into(),
            expected: Some("the level \"lo\"".into()),
            received: crate::diagnostic::Received::element(
                crate::diagnostic::Object::Text,
                "LO",
                0,
            ),
        };
        let d = crate::diagnostic::tables::columns_changed(None, difference, &RSyntax);
        assert_eq!(d.expected.as_deref(), Some("the level \"lo\""));
        assert_eq!(
            d.received.as_ref().and_then(|r| r.text.as_deref()),
            Some("LO")
        );
        assert!(!d.render(&RSyntax).contains("Expected:"));
        assert!(!d.render(&RSyntax).contains("Received:"));
        for part in [
            "attributes",
            "state",
            "row_names",
            "table",
            "names",
            "fields",
            "declarations",
            "metadata",
        ] {
            assert_eq!(
                SerializedPart::from_name(part).map(SerializedPart::name),
                Some(part)
            );
        }
        assert!(
            serialized_from_facts(
                "no_such_key",
                &Given {
                    key: "x",
                    facts: HashMap::new()
                },
                &RSyntax
            )
            .is_none()
        );
    }

    /// The example of a body that dispatches passes the first parameter and
    /// `...` by position and the others by name, and is left out where the code
    /// reaches no generic.
    #[test]
    fn a_body_that_dispatches_is_refused_with_the_function_to_write() {
        let read = |s4: &str, package: Vec<&str>, generic: Vec<&str>, params: Vec<&str>| {
            let src = Given {
                key: "function_body_dispatches",
                facts: HashMap::from([
                    ("qname", vec!["demo::f"]),
                    ("s4", vec![s4]),
                    ("return_type", vec!["TRUE"]),
                    ("ensures", vec!["FALSE"]),
                    ("package", package),
                    ("generic", generic),
                    ("params", params),
                ]),
            };
            from_facts("function_body_dispatches", &src, &RSyntax)
                .expect("a key of a message")
                .expect("its facts")
                .headline
        };
        assert_eq!(
            read("FALSE", vec!["stats"], vec!["t.test"], vec!["x", "..."]),
            "The body of `demo::f()` calls UseMethod(), which returns to the function's caller, past the check of `return_type`; give a function that calls the generic, such as function(x, ...) stats::t.test(x, ...)."
        );
        assert_eq!(
            read("TRUE", vec![], vec!["area"], vec!["x", "y"]),
            "The body of `demo::f()` calls standardGeneric(), which runs in the body of its S4 generic alone; give a function that calls the generic, such as function(x, y) area(x, y = y)."
        );
        assert!(
            read("FALSE", vec![], vec![], vec!["x"])
                .ends_with("give a function that calls the generic.")
        );
    }

    /// The suggestion for a method that a class lacks follows whether the
    /// class's package is loaded.
    #[test]
    fn a_missing_method_of_a_class_suggests_by_its_package() {
        let suggested = |package: Option<&str>, loaded: bool| {
            let m = declaration::HostMethodMissing {
                class_name: "paframe".to_string(),
                method: "rev".to_string(),
                trait_name: "pb::Turned".to_string(),
                package: package.map(str::to_string),
                loaded,
            };
            let texts = m.suggestions(&RSyntax).into_iter().map(|x| x.gloss);
            texts.collect::<Vec<String>>()
        };
        let define = "define `rev` in the impl, and install its package again";
        assert_eq!(suggested(Some("pa"), false), ["load `pa` before this one"]);
        assert_eq!(suggested(Some("pa"), true), [define]);
        assert_eq!(
            suggested(None, false),
            [
                "load the package that defines the method before this one",
                define
            ]
        );
    }

    /// The body in Rust of an impl whose package unloaded is
    /// `rust_body_unregistered`, naming the impl; a codec of an earlier
    /// declaration is `codec_stale`.
    #[test]
    fn an_unloaded_impl_and_a_stale_codec_are_messages_of_the_catalog() {
        let read = |key: &str, facts: HashMap<&str, Vec<&str>>| {
            let src = Given { key, facts };
            from_facts(key, &src, &RSyntax).expect("a key of a message")
        };
        let d = read(
            "rust_body_unregistered",
            HashMap::from([
                ("key_text", vec!["R8::Display"]),
                ("tuple", vec!["pkgr::Signal"]),
                ("method", vec!["fmt"]),
                ("pkg", vec!["pkgr"]),
            ]),
        )
        .expect("its facts");
        assert_eq!(
            d.headline,
            "The body of the impl of `R8::Display` (method `fmt`) for (pkgr::Signal) is in Rust, and package 'pkgr' has not registered it; load the package again."
        );
        let d = read(
            "rust_body_unregistered",
            HashMap::from([
                ("key_text", vec!["pkgr::clip"]),
                ("pkg", vec!["pkgr"]),
                ("method", vec![]),
                ("tuple", vec![]),
            ]),
        )
        .expect("its facts");
        assert!(
            d.headline
                .starts_with("The body of `pkgr::clip()` is in Rust")
        );
        let d = read(
            "codec_stale",
            HashMap::from([
                ("type_name", vec!["pkgr::Resampler"]),
                ("pkg", vec!["pkgr"]),
            ]),
        )
        .expect("its facts");
        assert_eq!(
            (d.code.as_str(), d.kind),
            ("codec_stale", Kind::CodecMissing)
        );
        assert_eq!(
            d.headline,
            "The codec of package 'pkgr' for `pkgr::Resampler` is of an earlier declaration of `pkgr::Resampler`; load the package again."
        );
    }

    /// The facts `found` and `tag` of a reader's refusal are empty for no
    /// value, a missing value, or an empty string, and an empty string is the
    /// name of a path; more than one value of either is refused.
    #[test]
    fn the_facts_of_a_reader_s_refusal_are_read_strictly() {
        let read = |key: &str, facts: HashMap<&str, Vec<&str>>| {
            let src = Given { key, facts };
            from_facts(key, &src, &RSyntax)
                .expect("a message of the core")
                .map(|d| d.headline)
        };
        assert_eq!(
            read(
                "rule_path",
                HashMap::from([("found", vec![""]), ("name", vec![""])])
            )
            .expect("its facts"),
            "A path of a rule must hold one or more column names, not an empty name."
        );
        assert_eq!(
            read(
                "rule_path",
                HashMap::from([("found", vec!["NA"]), ("name", vec![])])
            )
            .expect("its facts"),
            "A path of a rule must hold one or more column names, not no name."
        );
        let e = read(
            "rule_path",
            HashMap::from([("found", vec![]), ("name", vec!["a", "b"])]),
        )
        .expect_err("two names");
        assert_eq!(e.problem, FactProblem::Values(2));
        let e = read(
            "rule_number",
            HashMap::from([("tag", vec!["1", "2"]), ("found", vec![])]),
        )
        .expect_err("two tags");
        assert_eq!(e.problem, FactProblem::Values(2));
    }

    /// A fact of a closed set of values reads each value the host gives and
    /// names a value outside the set; the core words each value.
    #[test]
    fn a_fact_of_a_closed_set_reads_its_values() {
        let headline = |key: &str, facts: HashMap<&str, Vec<&str>>| {
            let src = Given { key, facts };
            from_facts(key, &src, &RSyntax)
                .expect("a message of the core")
                .map(|d| d.headline)
        };
        assert_eq!(
            headline(
                "implement_generic_refused",
                HashMap::from([("refused", vec!["order"]), ("type_name", vec!["ml::GBM"])])
            )
            .expect("its facts"),
            "implement() does not declare this method: comparisons use the PartialOrd trait; implement(r8partial_cmp, GBM) <- function(x, y) ... defines the order."
        );
        let e = headline(
            "implement_generic_refused",
            HashMap::from([("refused", vec!["sort"]), ("type_name", vec![])]),
        )
        .expect_err("a value outside the set");
        assert_eq!(
            e.to_string(),
            "the fact `refused` of the message `implement_generic_refused` is none of the values that the message names"
        );
        assert_eq!(
            headline(
                "members_not_list",
                HashMap::from([
                    ("what", vec!["fields"]),
                    ("owner", vec![]),
                    ("owner_kind", vec!["variant"]),
                ])
            )
            .expect("its facts"),
            "`fields` must be a named list."
        );
        assert_eq!(
            headline(
                "members_named_twice",
                HashMap::from([
                    ("what", vec!["fields"]),
                    ("owner", vec!["Dup"]),
                    ("owner_kind", vec!["named"]),
                    ("dup", vec!["a", "b"]),
                ])
            )
            .expect("its facts"),
            "`fields` of `Dup` must name each element once; `a`, `b` are given twice."
        );
    }

    /// A changed declaration of a dispatch names the trait and the method.
    #[test]
    fn a_changed_dispatch_names_its_method() {
        let src = Given {
            key: "declaration_changed_dispatch",
            facts: HashMap::from([
                ("trait_name", vec!["up3::one"]),
                ("method", vec!["one"]),
                ("message", vec!["made with another declaration of `up3::B`"]),
            ]),
        };
        let d = from_facts("declaration_changed_dispatch", &src, &Neutral)
            .expect("a message of the core")
            .expect("its facts");
        assert_eq!(
            d.headline,
            "An argument of the call of `up3::one` (method `one`) was made with another declaration of `up3::B`."
        );
        // The refusal of an argument keeps its lines, before that of the call.
        let line = "  in an argument of the call of `up3::one` (method `one`)";
        for (detail, lines) in [
            (None, line.to_string()),
            (
                Some("  `n`: 3 is odd".to_string()),
                format!("  `n`: 3 is odd\n{line}"),
            ),
        ] {
            let refused = Diagnostic {
                detail,
                ..d.clone()
            };
            let at = declaration::refused_at_dispatch(refused, "up3::one", "one");
            assert_eq!((at.headline, at.detail), (d.headline.clone(), Some(lines)));
        }
    }

    /// The reader refuses the facts of a message of several items whose
    /// vectors differ in length, and counts whose sum differs from the
    /// number of values they count.
    #[test]
    fn the_facts_of_several_items_agree_in_length_and_count() {
        let refusal = |facts: HashMap<&'static str, Vec<&'static str>>| {
            let src = Given {
                key: "warn_compiled_against",
                facts,
            };
            from_facts("warn_compiled_against", &src, &RSyntax)
                .expect("a message of the core")
                .expect_err("a refusal of its facts")
        };
        let facts = |owners: Vec<&'static str>, counts: Vec<&'static str>| {
            HashMap::from([
                ("pkg", vec!["pk"]),
                ("version", vec!["1.0"]),
                ("types", vec!["pk::Square", "pk::Circle"]),
                ("owners", owners),
                ("owner_versions", vec!["", ""]),
                ("changes", vec!["`x` is a double", "the result differs"]),
                ("change_counts", counts),
            ])
        };
        let e = refusal(facts(vec![""], vec!["1", "1"]));
        assert_eq!(
            e.problem,
            FactProblem::Lengths {
                found: 1,
                expected: 2,
                of: "types"
            }
        );
        assert_eq!(
            e.to_string(),
            "the fact `owners` of the message `warn_compiled_against` holds 1 value and the fact `types` 2 values; the message reads one value of each for each item"
        );
        let e = refusal(facts(vec!["", ""], vec!["1", "2"]));
        assert_eq!(
            e.problem,
            FactProblem::Counted {
                found: 2,
                expected: 3,
                by: "change_counts"
            }
        );
        assert_eq!(
            e.to_string(),
            "the fact `changes` of the message `warn_compiled_against` holds 2 values, and the counts of `change_counts` sum to 3"
        );
        assert_eq!(
            refusal(facts(vec!["", ""], vec!["-1", "3"])).problem,
            FactProblem::NotCount
        );
        let src = Given {
            key: "warn_compiled_against",
            facts: facts(vec!["", ""], vec!["1", "1"]),
        };
        assert!(
            from_facts("warn_compiled_against", &src, &RSyntax)
                .expect("a message of the core")
                .is_ok()
        );
    }

    /// An optional text is none where the host gives no value, a missing
    /// value, or an empty string, and the reader refuses more than one value.
    #[test]
    fn an_optional_text_is_none_or_one_value() {
        let code = |given: Vec<&'static str>| {
            let src = Given {
                key: "compiled_error",
                facts: HashMap::from([("message", vec!["boom"]), ("code", given)]),
            };
            from_facts("compiled_error", &src, &RSyntax)
                .expect("a message of the core")
                .map(|d| d.code)
        };
        assert_eq!(code(vec![]).unwrap(), "compiled_error");
        assert_eq!(code(vec!["NA"]).unwrap(), "compiled_error");
        assert_eq!(code(vec![""]).unwrap(), "compiled_error");
        assert_eq!(code(vec!["parse_failed"]).unwrap(), "parse_failed");
        assert_eq!(
            code(vec!["a", "b"]).unwrap_err().problem,
            FactProblem::Values(2)
        );
        // A compiled error whose code is `panic` is a panic.
        let src = Given {
            key: "compiled_error",
            facts: HashMap::from([("message", vec!["boom"]), ("code", vec!["panic"])]),
        };
        let d = from_facts("compiled_error", &src, &RSyntax)
            .expect("a message of the core")
            .expect("its facts");
        assert_eq!((d.code.as_str(), d.kind), ("panic", Kind::Panic));
        assert!(
            d.headline.starts_with("the compiled code panicked"),
            "{}",
            d.headline
        );
    }

    /// The typed record of a compiled error equals the record that R's
    /// `compiled_abort()` raises from the same code and message.
    #[test]
    fn a_compiled_refusal_is_the_record_of_its_facts() {
        for (code, message) in [("pkgr_odd", "n is odd"), ("panic", "boom"), ("", "")] {
            let src = Given {
                key: "compiled_error",
                facts: HashMap::from([("message", vec![message]), ("code", vec![code])]),
            };
            let of_facts = from_facts("compiled_error", &src, &RSyntax)
                .expect("a message of the core")
                .expect("its facts");
            let typed = dispatch::compiled_refusal(code, message, &RSyntax);
            assert_eq!(
                (typed.code, typed.kind, typed.headline),
                (of_facts.code, of_facts.kind, of_facts.headline)
            );
        }
    }

    /// Each clause on the object ends the sentence of a requirement, which the
    /// record states as Expected; without a description the sentence states the
    /// requirement alone, or with the words that the message holds.
    #[test]
    fn a_requirement_ends_in_what_the_function_received() {
        use crate::diagnostic::Object;
        struct M(ReceivedClause);
        impl Message for M {
            fn key(&self) -> &'static str {
                "members_not_list"
            }
            fn text(&self, s: &dyn Syntax) -> String {
                self.requirement(s).unwrap().text(s)
            }
            fn requirement(&self, s: &dyn Syntax) -> Option<Requirement> {
                Some(Requirement::must_be(s, "x", "a list").with_clause(self.0.clone()))
            }
        }
        let given = Received {
            length: Some(2),
            at: Some(1),
            ..Received::of(Object::Function)
        };
        let words = || "words".to_string();
        for (clause, alone, described) in [
            (
                ReceivedClause::Described,
                "",
                ", not a function, at element 2",
            ),
            (ReceivedClause::Counted, "", ", not 2"),
            (ReceivedClause::Words(words()), ", not words", ", not words"),
            (ReceivedClause::Separate(words()), "; words", "; words"),
            (ReceivedClause::OfElement(words()), "", "; element 2 words"),
        ] {
            let m = M(clause);
            let sentence = |end: &str| format!("`x` must be a list{end}.");
            let d = Diagnostic::message(&m, &RSyntax);
            assert_eq!((d.headline, d.received), (sentence(alone), None));
            let d = Diagnostic::message_given(&m, Some(given.clone()), &RSyntax);
            assert_eq!(d.headline, sentence(described));
            assert_eq!(d.expected.as_deref(), Some("a list"));
            assert_eq!(d.received, Some(given.clone()));
        }
    }

    /// A count is a whole number.
    #[test]
    fn a_count_is_a_whole_number() {
        let src = Given {
            key: "dispatch_count",
            facts: HashMap::from([("label", vec!["f"]), ("max_dispatch", vec!["1.5"])]),
        };
        let e = from_facts("dispatch_count", &src, &RSyntax)
            .expect("a message of the core")
            .expect_err("a refusal of its facts");
        assert_eq!(e.problem, FactProblem::NotWhole);
        assert_eq!(
            e.to_string(),
            "the fact `max_dispatch` of the message `dispatch_count` is not a whole number"
        );
    }

    /// Each refusal of a request for a message is a record of the code
    /// `internal`, which names the message and gives the refusal as its
    /// cause.
    #[test]
    fn a_refused_message_is_an_internal_record() {
        /// A message of the catalog's warning `warn_declaration_leaves_stale`.
        struct Stale;
        impl Message for Stale {
            fn key(&self) -> &'static str {
                "warn_declaration_leaves_stale"
            }
            fn text(&self, _s: &dyn Syntax) -> String {
                "stale".to_string()
            }
        }
        let fact = FactError::new("dispatch_count", "label", FactProblem::Missing);
        let refusals = [
            (
                MessageRefusal::Key("no_such".into()),
                "the catalog holds no message of the key `no_such`",
            ),
            (
                MessageRefusal::from(fact.clone()),
                "the message `dispatch_count` names the fact `label`, which the host does not give",
            ),
            (
                MessageRefusal::check_severity(
                    "warn_declaration_leaves_stale",
                    Diagnostic::message(&Stale, &RSyntax),
                    Severity::Error,
                )
                .expect_err("a warning raised as an error"),
                "the message `warn_declaration_leaves_stale` is a warning, which the host raises as an error",
            ),
        ];
        assert!(
            MessageRefusal::check_severity(
                "warn_declaration_leaves_stale",
                Diagnostic::message(&Stale, &RSyntax),
                Severity::Warning,
            )
            .is_ok()
        );
        for (refusal, cause) in refusals {
            let d = refusal.record(&RSyntax);
            assert_eq!(d.code, "internal");
            assert_eq!(d.kind, Kind::Internal);
            assert_eq!(d.severity, Severity::Error);
            assert_eq!(
                d.headline,
                format!("R8 failed while checking the message `{}`.", refusal.key())
            );
            assert_eq!(d.cause.expect("a cause").headline, cause);
        }
    }

    /// A fact read as a flag is one `TRUE` or `FALSE`: another value, a
    /// missing logical included, is refused, and a fact left out is false
    /// where the message admits it.
    #[test]
    fn a_flag_fact_of_another_value_is_refused() {
        use crate::diagnostic::problems::{Context, Site, TypesArgument, given_context};
        let given = |facts: &[(&'static str, &[&'static str])]| Given {
            key: "value_problems",
            facts: facts.iter().map(|(n, v)| (*n, v.to_vec())).collect(),
        };
        assert_eq!(given_context(&given(&[])), Ok(None));
        let hints = given(&[("input_hints", &["TRUE"]), ("table", &["FALSE"])]);
        assert_eq!(
            given_context(&hints).map(|g| g.map(|g| (g.table, g.conform, g.own_type))),
            Ok(Some((false, false, false)))
        );
        for fact in ["input_hints", "table", "conform", "own_type"] {
            for value in [&["yes"][..], &["NA"], &["TRUE", "TRUE"]] {
                let src = given(&[("input_hints", &["TRUE"]), (fact, value)]);
                let e = given_context(&src).expect_err(fact);
                assert_eq!(
                    (e.fact.as_str(), e.problem),
                    (fact, FactProblem::NotLogical)
                );
            }
        }
        let flags = |v: &'static str| Context::of_facts(Site::Argument, &given(&[("flags", &[v])]));
        assert_eq!(
            flags("calc").map(|c| c.flags),
            Ok(Some(TypesArgument::Calc))
        );
        assert_eq!(
            flags("raven").map(|c| c.flags),
            Ok(Some(TypesArgument::Raven))
        );
        let e = flags("other").expect_err("a value that no closing names");
        assert_eq!(
            (e.fact.as_str(), e.problem),
            ("flags", FactProblem::Unknown)
        );
        assert_eq!(
            e.to_string(),
            "the fact `flags` of the message `value_problems` is none of the values that the message names"
        );
        // The attempt, the provider, and the label of a value read from the
        // facts; a value without a label takes its type and variant.
        use crate::diagnostic::problems::{Attempt, Source};
        let value = |facts: &[(&'static str, &[&'static str])]| {
            Context::of_facts(Site::Value, &given(facts))
        };
        let c = value(&[("type_name", &["demo::T"]), ("variant", &["v"])]).unwrap();
        assert_eq!(
            (c.attempt, c.label.as_str(), c.source),
            (Attempt::Check, "demo::T@v", None)
        );
        let c = value(&[("label", &["f"]), ("attempt", &["read"])]).unwrap();
        assert_eq!((c.attempt, c.label.as_str()), (Attempt::Read, "f"));
        let e = value(&[("label", &["f"]), ("attempt", &["open"])]).unwrap_err();
        assert_eq!(
            (e.fact.as_str(), e.problem),
            ("attempt", FactProblem::Unknown)
        );
        let e = value(&[]).unwrap_err();
        assert_eq!(
            (e.fact.as_str(), e.problem),
            ("label", FactProblem::Missing)
        );
        let result = |tuple: &'static [&'static str]| {
            Context::of_facts(
                Site::Result,
                &given(&[("label", &["g()"]), ("tuple", tuple)]),
            )
            .map(|c| c.source)
        };
        assert_eq!(
            result(&["demo::A", "demo::B"]),
            Ok(Some(Source::Impl {
                tuple: vec!["demo::A".into(), "demo::B".into()]
            }))
        );
        let e = result(&[]).unwrap_err();
        assert_eq!(
            (e.fact.as_str(), e.problem),
            ("tuple", FactProblem::Values(0))
        );
        let default = Context::of_facts(
            Site::Result,
            &given(&[("label", &["g()"]), ("trait_default", &["TRUE"])]),
        );
        assert_eq!(default.map(|c| c.source), Ok(Some(Source::TraitDefault)));
        assert_eq!(
            flag_of("value_problems", "table", Some(None))
                .unwrap_err()
                .to_string(),
            "the fact `table` of the message `value_problems` is not one logical value"
        );
    }
}
