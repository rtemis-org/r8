//! The messages of the catalog that the core words from their facts.
//!
//! Each message is declared once, with the macro `messages!`: its key, the struct of
//! its facts, each fact with its Rust type, and its text in a host's syntax.
//! The declaration gives the struct, its reader of facts ([`FactSource`]), its
//! implementation of [`Message`], and its arm of [`from_facts()`], which builds
//! the record of the message's entry of the catalog, an entry of the form
//! [`super::catalog::Form::Record`]. A host passes the facts of a call as it
//! holds them, R as a named list; the host's [`FactSource`] reads each fact as
//! the type that the message declares, and a fact that is absent or of
//! another type is a [`FactError`], which names the message and the fact.
//!
//! The modules hold the messages by their kind: [`declaration`], [`dispatch`],
//! [`file`](mod@file), and [`text`].
//!
//! spec: R8/cleanup#typed-messages

use std::fmt;

use super::{Diagnostic, Kind, Severity, catalog};
use crate::problem::Syntax;

pub mod declaration;
pub mod dispatch;
pub mod file;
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

/// The record of the message `key` from the facts that `src` gives, in the
/// syntax `s`; `None` where the core declares no message of the key.
pub fn from_facts(
    key: &str,
    src: &dyn FactSource,
    s: &dyn Syntax,
) -> Option<Result<Diagnostic, FactError>> {
    declaration::from_facts(key, src, s)
        .or_else(|| dispatch::from_facts(key, src, s))
        .or_else(|| file::from_facts(key, src, s))
        .or_else(|| text::from_facts(key, src, s))
}

/// Whether the core declares a message of the key `key`.
pub fn is_key(key: &str) -> bool {
    [declaration::KEYS, dispatch::KEYS, file::KEYS, text::KEYS]
        .iter()
        .any(|keys| keys.contains(&key))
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
    }

    fn all_keys() -> Vec<&'static str> {
        [declaration::KEYS, dispatch::KEYS, file::KEYS, text::KEYS].concat()
    }

    /// Each message is an entry of the catalog of the form `Record`, of the
    /// severity of its key, and its key names one message.
    #[test]
    fn each_message_is_an_entry_of_the_catalog() {
        let mut seen = std::collections::HashSet::new();
        for key in all_keys() {
            assert!(seen.insert(key), "the key `{key}` names two messages");
            assert!(
                catalog::record_by_key(key).is_some(),
                "`{key}` is no record of the catalog"
            );
            assert!(catalog::by_key(key).is_none(), "`{key}` is worded as text");
        }
        assert_eq!(seen.len(), 30);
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
}
