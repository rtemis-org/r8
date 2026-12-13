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
//! The modules hold the messages by their subject: [`declaration`] the
//! declarations of types, traits, generics, and impls, [`params`] the
//! parameters of `params()` and `arg()`, [`rules`] the expressions of rules
//! and of `calc()`, [`r_package`] the packaging of R, [`dispatch`],
//! [`file`](mod@file), and [`text`]; [`build`] reads the errors of the core's
//! builders of field types and rules ([`crate::ir::build::BuildError`]) from
//! their facts.
//!
//! spec: R8/cleanup#typed-messages

use std::fmt;

use super::{Diagnostic, Kind, Severity, catalog};
use crate::diagnostic::call::{CallExpr, variable};
use crate::problem::Syntax;

pub mod build;
pub mod declaration;
pub mod dispatch;
pub mod file;
pub mod params;
pub mod r_package;
pub mod rules;
pub mod text;

/// The facts of a call that raises a message, by name, as a host holds them.
pub trait FactSource {
    /// The key of the message whose facts these are.
    fn key(&self) -> &str;
    /// The fact `name`, one value, as the host writes it in text: a string as
    /// it is, a number, or a logical value.
    fn string(&self, name: &str) -> Result<String, FactError>;
    /// The strings of the fact `name`, each missing string as the host writes
    /// a missing value.
    fn strings(&self, name: &str) -> Result<Vec<String>, FactError>;
    /// The fact `name`, a finite number, as a whole number.
    fn count(&self, name: &str) -> Result<i64, FactError>;
    /// Whether the fact `name` is one logical value, true.
    fn flag(&self, name: &str) -> Result<bool, FactError>;
    /// The fact `name` where it is one string, not missing; `None` where it
    /// is a value of another kind or length.
    fn one_string(&self, name: &str) -> Result<Option<String>, FactError>;
    /// The strings of the fact `name`, `None` for each missing string.
    fn optional_strings(&self, name: &str) -> Result<Vec<Option<String>>, FactError>;
    /// The fact `name`, finite numbers, each as a whole number.
    fn counts(&self, name: &str) -> Result<Vec<i64>, FactError>;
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

/// One string that is not empty, or none: `None` where the host gives a
/// value of another kind or length, such as R's `NULL`, or an empty string.
impl Fact for Option<String> {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        Ok(src.one_string(name)?.filter(|s| !s.is_empty()))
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

impl Fact for i64 {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        src.count(name)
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

impl Fact for GivenName {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        src.one_string(name).map(GivenName)
    }
}

/// The string `text` as a literal of the host's code: `"data.frame"`.
pub(crate) fn string_literal(s: &dyn Syntax, text: &str) -> String {
    s.lit(&crate::problem::Lit::Str(text.to_string()))
}

/// The argument `name = value` of an example, outside its call: `name` as the
/// host writes a name of its code, and `value` as it writes a call.
pub(crate) fn named_argument(s: &dyn Syntax, name: &str, value: &CallExpr) -> String {
    format!("{} = {}", s.call(&variable(name)), s.call(value))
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
    /// The fact is not a finite number.
    NotNumber,
    /// The fact is a string that is none of the values the message names.
    Unknown,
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
                write!(f, "the fact `{fact}` of the message `{key}` is no number")
            }
            FactProblem::Unknown => write!(
                f,
                "the fact `{fact}` of the message `{key}` is none of the values that the message names"
            ),
        }
    }
}

impl std::error::Error for FactError {}

/// A message of the catalog, worded from its facts.
pub trait Message {
    /// The key by which a host names the message: the code of an error,
    /// `warn_` and the code of a warning, and `info_` and the code of
    /// information.
    fn key(&self) -> &'static str;
    /// The text of the message in the syntax `s`: its headline, and the lines
    /// that follow it.
    fn text(&self, s: &dyn Syntax) -> String;
}

impl Diagnostic {
    /// The record of the message `m` in the syntax `s`: the code, kind, and
    /// severity of its entry of the catalog, its headline, the first line of
    /// its text, and the lines that follow as its detail, without a function
    /// ([`Diagnostic::with_function`]).
    pub fn message(m: &dyn Message, s: &dyn Syntax) -> Diagnostic {
        let key = m.key();
        let (code, kind, severity) = match catalog::record_by_key(key) {
            Some(e) => (e.code, e.kind, e.severity),
            None => (key, Kind::Internal, Severity::Error),
        };
        let text = m.text(s);
        let (headline, detail) = match text.split_once('\n') {
            Some((a, b)) => (a.to_string(), Some(b.to_string())),
            None => (text, None),
        };
        Diagnostic {
            code: code.to_string(),
            kind,
            severity,
            function: None,
            headline,
            detail,
            expected: None,
            received: None,
            suggestions: Vec::new(),
            problems: Vec::new(),
            cause: None,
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
/// A fact whose name in the host is no Rust name is written after its type:
/// `type_name: String = "type"`. The block gives each message's struct, its
/// [`Message`], `KEYS`, the keys of the module's messages, and `from_facts()`,
/// the module's arm of [`from_facts()`].
macro_rules! messages {
    ($(
        $(#[$doc:meta])*
        $name:ident = $key:literal {
            $($(#[$fdoc:meta])* $field:ident: $ty:ty $(= $given:literal)?),* $(,)?
        }
        |$m:ident, $s:ident| $text:expr;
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
                    Ok($name {
                        $($field: <$ty as $crate::diagnostic::messages::Fact>::read(
                            src,
                            $crate::diagnostic::messages::fact_name!($field $(, $given)?),
                        )?,)*
                    })
                }
            }

            impl $crate::diagnostic::messages::Message for $name {
                fn key(&self) -> &'static str {
                    $key
                }
                #[allow(unused_variables)]
                fn text(&self, $s: &dyn $crate::problem::Syntax) -> String {
                    let $m = self;
                    $text
                }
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
                    $name::read(src).map(|m| $crate::diagnostic::Diagnostic::message(&m, s)),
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
const MODULES: [(&[&str], FromFacts); 8] = [
    (build::KEYS, build::from_facts),
    (declaration::KEYS, declaration::from_facts),
    (dispatch::KEYS, dispatch::from_facts),
    (file::KEYS, file::from_facts),
    (params::KEYS, params::from_facts),
    (r_package::KEYS, r_package::from_facts),
    (rules::KEYS, rules::from_facts),
    (text::KEYS, text::from_facts),
];

/// The record of the message `key` from the facts that `src` gives, in the
/// syntax `s`; `None` where the core declares no message of the key. The code
/// of the record of a compiled error, a key of [`catalog::COMPILED`], is the
/// one that the compiled code returned.
pub fn from_facts(
    key: &str,
    src: &dyn FactSource,
    s: &dyn Syntax,
) -> Option<Result<Diagnostic, FactError>> {
    let d = MODULES.iter().find_map(|(_, arm)| arm(key, src, s))?;
    if !catalog::COMPILED.contains(&key) {
        return Some(d);
    }
    Some(d.and_then(|mut d| {
        d.code = dispatch::compiled_code(src)?;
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
            self.string(name)?
                .parse()
                .map_err(|_| FactError::new(self.key, name, FactProblem::NotNumber))
        }
        fn flag(&self, name: &str) -> Result<bool, FactError> {
            Ok(self.string(name)? == "TRUE")
        }
        fn one_string(&self, name: &str) -> Result<Option<String>, FactError> {
            match self.facts.get(name).map(Vec::as_slice) {
                Some([one]) => Ok(Some((*one).to_string())),
                Some(_) => Ok(None),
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

    /// Each message is an entry of the catalog, of the severity of its key,
    /// and its key names one message.
    #[test]
    fn each_message_is_an_entry_of_the_catalog() {
        let mut seen = std::collections::HashSet::new();
        for key in all_keys() {
            assert!(seen.insert(key), "the key `{key}` names two messages");
            assert!(
                catalog::record_by_key(key).is_some(),
                "`{key}` is no record of the catalog"
            );
        }
        assert_eq!(seen.len(), 258);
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
                "- a rule reads `hi`, which it does not find; if `hi` is an R variable, write `val(hi)` [rule_field at /rules/0/invariant/</1/val]",
                "- `lo` is not a field in scope [rule_field at /rules/1/invariant/</0/val]",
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
            "An operation is an object of one member, found an object of 2 members."
        );
        assert_eq!(
            headline(
                "rule_operator",
                HashMap::from([("operator", vec!["var"]), ("operand", vec!["visit.sbp"])])
            ),
            "A path in R8 rules is `val` of an array of names, found `var`, JSONLogic's operator of a path; write `{\"val\": [\"visit\", \"sbp\"]}` for the field `sbp` of `visit`, or `{\"val\": [\"visit.sbp\"]}` for the name `visit.sbp`."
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
            "The remainder in R8 rules is floored, `floor_mod`, found `%`, JSONLogic's truncated remainder; write `{\"floor_mod\": [x, y]}`, `x %% y` in a rule's text."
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
            "The operands of `val` are an array, found a string; write `{\"val\": [\"age\"]}`, the operand in an array."
        );
        assert_eq!(
            headline(
                "rule_path",
                HashMap::from([("found", vec![]), ("name", vec!["$a"])])
            ),
            "A path of a rule holds one or more column names, found \"$a\", which begins with `$`."
        );
        assert_eq!(
            headline(
                "rule_path",
                HashMap::from([("found", vec!["number"]), ("position", vec!["1"])])
            ),
            "A path of a rule holds one or more column names, found a number at position 1."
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
            "A whole number of a rule is an integer from -2147483647 to 2147483647, found 3000000000; write `3000000000.0`, a double."
        );
        assert_eq!(
            headline(
                "rule_number",
                HashMap::from([("tag", vec!["3000000000"]), ("found", vec![])])
            ),
            "The value of `$integer` in a rule is a whole number from -2147483647 to 2147483647, found 3000000000; write `3000000000`, a double."
        );
        assert_eq!(
            headline(
                "rule_number",
                HashMap::from([("tag", vec!["1.5"]), ("found", vec![])])
            ),
            "The value of `$integer` in a rule is a whole number from -2147483647 to 2147483647, found 1.5; write `1.5`, a double."
        );
        assert_eq!(
            headline(
                "rule_number",
                HashMap::from([("tag", vec![]), ("found", vec!["string"])])
            ),
            "The value of `$integer` in a rule is a whole number from -2147483647 to 2147483647, found a string."
        );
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
            "`fields` of a variant is a named list."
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
            "`fields` of `Dup` names `a`, `b` twice."
        );
        assert_eq!(
            headline(
                "elementwise_condition_missing",
                HashMap::from([
                    ("fn", vec!["any"]),
                    ("path", vec!["kernel$gammas"]),
                    ("condition", vec![".x >= 1"]),
                ])
            )
            .expect("its facts"),
            "`any()` in a rule takes a vector and a condition on each of its elements, `.x`: write `any(kernel$gammas, .x >= 1)`."
        );
        assert_eq!(
            headline(
                "elementwise_condition_missing",
                HashMap::from([("fn", vec!["all"]), ("path", vec![]), ("condition", vec![])])
            )
            .expect("its facts"),
            "`all()` in a rule takes a vector and a condition on each of its elements, `.x`: write `all(x, <condition on .x>)`."
        );
    }

    /// The differences of a package's functions whose bodies are in Rust are
    /// one line each, a function's differences of signature together, with
    /// its Rust signature indented below.
    #[test]
    fn each_difference_of_a_function_is_a_line() {
        let src = Given {
            key: "function_signatures_differ",
            facts: HashMap::from([
                ("pkg", vec!["pk"]),
                ("functions", vec!["pk::a", "pk::b", "pk::c"]),
                ("kinds", vec!["export_missing", "differs", "undeclared"]),
                ("signatures", vec!["", "fn b(x: f64)\n  -> f64", ""]),
                (
                    "differences",
                    vec!["`x` is a double", "the result is a double"],
                ),
                ("difference_functions", vec!["pk::b", "pk::b"]),
            ]),
        };
        let d = from_facts("function_signatures_differ", &src, &RSyntax)
            .expect("a message of the core")
            .expect("its facts");
        assert_eq!(
            d.detail.as_deref(),
            Some(
                "- `pk::a()` has the body rust(), and the package's Rust code exports no function `a`; `#[r8::function]` marks it, and `functions` of `r8::exports!` lists it.\n- `pk::b()` in Rust: `x` is a double; the result is a double. Its Rust signature, from r8rust_signature():\n    fn b(x: f64)\n      -> f64\n- The package's Rust code exports the function `c`, which no new_function() of the package declares.\nThe Rust function or the declaration in R changes."
            )
        );
        let src = Given {
            key: "declaration_changed_dispatch",
            facts: HashMap::from([
                ("trait_name", vec!["up3::one"]),
                ("method", vec!["one"]),
                ("message", vec!["made under another declaration"]),
            ]),
        };
        let d = from_facts("declaration_changed_dispatch", &src, &Neutral)
            .expect("a message of the core")
            .expect("its facts");
        assert_eq!(
            d.headline,
            "An argument of the call of `up3::one` (method `one`) was made under another declaration [declaration_changed]."
        );
    }
}
