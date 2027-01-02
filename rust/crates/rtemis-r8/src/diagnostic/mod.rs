//! The record of an error or a warning of R8, worded once for every host.
//!
//! A [`Diagnostic`] holds a stable `code`, the [`Kind`] and [`Severity`] that
//! the [`catalog`] gives that code, a headline that names the failure and its
//! subject, and the labeled lines that follow it: `Expected:`, what the call
//! takes; `Received:`, what it got, from the host's description of the object
//! ([`Received`]); and `Suggestion:`, one line per action that the runtime
//! computes. [`Diagnostic::render`] writes the headline, its code in brackets,
//! and the lines indented, the labels aligned on their colons, a line that
//! does not apply omitted, and each suggestion but the last ended by `;`:
//!
//! ```text
//! One argument is a table, not a column. [raven_one_table]
//!     Expected: columns by name, such as Raven(a = 1:2)
//!     Received: a data frame of 150 rows and 5 columns
//!   Suggestion: r8to_raven(x) converts a data frame or a table;
//!               name each column
//! ```
//!
//! The facts of each message are a Rust type ([`facts`]). The facts of an
//! argument error or a value error implement [`Refusal`], whose kind is a
//! [`PairKind`] and which gives Expected and Received; the facts of an error of
//! state or of a warning implement [`Condition`], whose kind is a
//! [`StateKind`]. A record of an argument or value error therefore holds both
//! lines by construction. A message that a host names by its key with its
//! facts is a typed message ([`messages`]), whose first line of text is the
//! headline.
//!
//! A suggestion that shows code holds a call document ([`call`]), which each
//! host writes in its own syntax with [`crate::problem::Syntax::call`].
//!
//! # Adding a message
//!
//! A new message of R8 takes six steps, each with the check that holds it.
//!
//! 1. **Its code.** An entry of the catalog, [`catalog::ENTRIES`] (that of a
//!    table file in [`catalog::IO_ENTRIES`], and that of r8's statements in
//!    [`catalog::LANG_ENTRIES`]): the code, `[a-z][a-z0-9_]*`, which names the
//!    condition and is the class `r8_error_<code>` in R, its [`Kind`], and its
//!    [`Severity`]. The catalog's tests check that each code names one
//!    message, and [`Diagnostic::checked`] checks each record against its
//!    entry in a build with debug assertions.
//! 2. **Its facts.** Typed facts: a struct of [`facts`] that implements
//!    [`Refusal`], which gives Expected and Received, for an error of an
//!    argument or a value, or [`Condition`] for an error of state, a warning,
//!    or information; or, for a message that a host names by its key with its
//!    facts, an entry of the macro `messages!` in the module of its subject in
//!    [`messages`], each fact with its Rust type, which
//!    [`messages::FactSource`] reads from the host.
//! 3. **Its wording,** in the core, through the host's [`Syntax`]: a function
//!    by [`Syntax::function`], a value by [`Syntax::lit`], a suggestion's code
//!    as a [`call::CallExpr`], a host's own code as a
//!    [`crate::problem::action::HostAction`], a value found as a
//!    [`crate::rules::Shown`], and a count with its digits grouped by
//!    [`crate::message::group_digits`]. A host words nothing.
//! 4. **Its raise,** by each host that signals it, by its key and its facts:
//!    R by `r8_fail()` or `r8_warn()` (`r/R/utils.R`), or the binding's
//!    `r8_message(key, facts, severity)`; Python by the core's record
//!    (`refusal()` and `recorded()` in `python/src/lib.rs`), a value's
//!    problems through [`problems::value_refusal`].
//! 5. **Its sample,** required: a sample of its key, its facts, and its
//!    severity, or the recipe of a call that R8 refuses, in R8's golden file,
//!    `r/tests/testthat/fixtures/messages.rds`, and its rendering in
//!    `fixtures/messages.txt`, which `R8_UPDATE_MESSAGES=true just test` in
//!    `r/` writes and `test-105-messages-golden.R` compares.
//! 6. **The guards:** `just check-host-wording`, whose allowances only fall;
//!    the check of conditions in R's and Python's tests, under which
//!    every condition carries a code of the catalog; and `just check-json`.

pub mod abi;
pub mod assertion;
pub mod bind;
pub mod calculation_nan;
pub mod call;
pub mod catalog;
pub mod comparison_nan;
pub mod conversions;
pub mod dispatch;
pub mod exits;
pub mod facts;
pub mod given;
pub mod host_calls;
pub mod join_rules;
pub mod messages;
pub mod problems;
pub mod progress;
pub mod python_text;
pub mod r_text;
pub mod records;
pub mod relations;
pub mod rules_dropped;
pub mod styled;
pub mod tables;
pub mod typed_function;
pub mod types;
pub mod unquoted;
pub mod workflow_step;

use crate::problem::{Lit, Syntax, action::HostAction};

/// Whether a message is an error, which stops the call, a warning, or
/// information, which states what a call did, such as a conversion.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Severity {
    /// An error.
    Error,
    /// A warning.
    Warning,
    /// Information: a change that a call made, which R raises with
    /// `message()`.
    Info,
}

impl Severity {
    /// The severity's name, `"error"`, `"warning"`, or `"info"`.
    pub fn name(self) -> &'static str {
        match self {
            Severity::Error => "error",
            Severity::Warning => "warning",
            Severity::Info => "info",
        }
    }

    /// The severity of the name `name`, as [`Severity::name`] writes it.
    pub fn from_name(name: &str) -> Option<Severity> {
        [Severity::Error, Severity::Warning, Severity::Info]
            .into_iter()
            .find(|s| s.name() == name)
    }
}

/// What a message is about, which decides its condition classes.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Kind {
    /// A declaration of a type, trait, impl, or generic that does not pass its
    /// checks; a warning of this kind is a package whose compiled code was
    /// compiled against another declaration.
    Declaration,
    /// An argument that does not satisfy what the function takes.
    Argument,
    /// A value that does not satisfy its type.
    Value,
    /// An argument of the wrong kind, such as a type object where a value is
    /// expected.
    Type,
    /// A result that does not satisfy its declared return type.
    Result,
    /// A call that no impl serves.
    Dispatch,
    /// Text output given invalid arguments.
    Text,
    /// A damaged file.
    File,
    /// A mistake in the form of a text of r8, a syntax error, such as a
    /// bracket without its end. The trait [`crate::problem::Syntax`] is
    /// another meaning of the word: how a host writes the parts of a message.
    Syntax,
    /// An error that a package's compiled code returned.
    Compiled,
    /// A panic of a package's compiled code.
    Panic,
    /// A Rust-stored type whose codec is not registered.
    CodecMissing,
    /// A value made under another declaration of its type, where a value is
    /// read.
    OtherDeclaration,
    /// A value made under another declaration of its type, as an argument of a
    /// dispatched call.
    OtherDeclarationDispatch,
    /// A warning that a declaration leaves structs stale.
    Stale,
    /// An operation of another interface on a value of R8, which R8 provides
    /// through its own function.
    Operation,
    /// An error of a function that R8 called for the user.
    Called,
    /// A failure inside one of R8's own checks, which no argument of the user
    /// causes.
    Internal,
    /// A change that R8 made to a value given for a type, to its stored form
    /// or by a function of conversion.
    Conversion,
    /// The rules that an operation's result keeps or leaves.
    Rules,
    /// A cost or a risk that a call meets and survives, such as the calls of
    /// a body in the host's language, a share of the memory available, the
    /// rows of an interval of a missing endpoint, which match none
    /// (`join_endpoints_missing`), an aggregate of a rule that chooses rows
    /// whose value is missing (`rule_aggregate_na`), or the search or the sort
    /// in place that an ordered join takes for a sort that memory refuses
    /// (`join_sort_memory`).
    Cost,
    /// The column types of an operation's result that differ from the types
    /// of the same columns in its tables.
    Types,
    /// A value that a function chose for an argument that the call leaves
    /// out, such as the keys of a join without `by`.
    Default,
    /// The value of one of R8's settings and its source
    /// ([`crate::settings`]).
    Setting,
    /// A line of the progress of a long call: a read or a write of a file,
    /// or the start or the end of a map ([`progress::Progress`]).
    Progress,
}

/// The kind of a message on rows that a call leaves out because a value is
/// missing: `rule_aggregate_na` and
/// `join_endpoints_missing`, with their summaries.
pub(crate) const MISSING_VALUES: Kind = Kind::Cost;

impl Kind {
    /// The kind's name, as a catalog lists it.
    pub fn name(self) -> &'static str {
        match self {
            Kind::Declaration => "declaration",
            Kind::Argument => "argument",
            Kind::Value => "value",
            Kind::Type => "type",
            Kind::Result => "result",
            Kind::Dispatch => "dispatch",
            Kind::Text => "text",
            Kind::File => "file",
            Kind::Syntax => "syntax",
            Kind::Compiled => "compiled",
            Kind::Panic => "panic",
            Kind::CodecMissing => "codec_missing",
            Kind::OtherDeclaration => "other_declaration",
            Kind::OtherDeclarationDispatch => "other_declaration_dispatch",
            Kind::Stale => "stale",
            Kind::Operation => "operation",
            Kind::Called => "called",
            Kind::Internal => "internal",
            Kind::Conversion => "conversion",
            Kind::Rules => "rules",
            Kind::Cost => "cost",
            Kind::Types => "types",
            Kind::Default => "default",
            Kind::Setting => "setting",
            Kind::Progress => "progress",
        }
    }

    /// Every kind, in the order of this enum.
    pub const ALL: [Kind; 25] = [
        Kind::Declaration,
        Kind::Argument,
        Kind::Value,
        Kind::Type,
        Kind::Result,
        Kind::Dispatch,
        Kind::Text,
        Kind::File,
        Kind::Syntax,
        Kind::Compiled,
        Kind::Panic,
        Kind::CodecMissing,
        Kind::OtherDeclaration,
        Kind::OtherDeclarationDispatch,
        Kind::Stale,
        Kind::Operation,
        Kind::Called,
        Kind::Internal,
        Kind::Conversion,
        Kind::Rules,
        Kind::Cost,
        Kind::Types,
        Kind::Default,
        Kind::Setting,
        Kind::Progress,
    ];

    /// The condition classes of the kind at `severity`, the most specific
    /// first, before `r8_error`, `r8_warning`, or `r8_info`: a kind's own
    /// class, then the class of the kind it refines, such as `r8_result_error`
    /// before `r8_type_error`. A conversion's class, `r8_conversion`, is shared
    /// by every message of a change that R8 makes, and `r8_rules` by every
    /// message of the rules that an operation's result keeps or leaves,
    /// `r8_cost` by every message of a cost or a risk that a call meets,
    /// `r8_types` by every message of the column types that a result changes,
    /// `r8_default` by every message of a value chosen for an argument left
    /// out, `r8_setting` by the message of a setting's value, and
    /// `r8_progress` by every line of the progress of a long call, so that a
    /// handler selects each alone.
    pub fn classes(self, severity: Severity) -> &'static [&'static str] {
        match (self, severity) {
            (Kind::Declaration, Severity::Warning) => &["r8_declaration_warning"],
            (Kind::Stale, _) => &["r8_stale_warning"],
            (Kind::Conversion, _) => &["r8_conversion"],
            (Kind::Rules, _) => &["r8_rules"],
            (Kind::Cost, _) => &["r8_cost"],
            (Kind::Types, _) => &["r8_types"],
            (Kind::Default, _) => &["r8_default"],
            (Kind::Setting, _) => &["r8_setting"],
            (Kind::Progress, _) => &["r8_progress"],
            (_, Severity::Warning | Severity::Info) => &[],
            (Kind::Declaration, Severity::Error) => &["r8_declaration_error"],
            (Kind::Argument, _) => &["r8_argument_error", "r8_value_error"],
            (Kind::Value, _) => &["r8_value_error"],
            (Kind::Type, _) => &["r8_type_error"],
            (Kind::Result, _) => &["r8_result_error", "r8_type_error"],
            (Kind::Dispatch, _) => &["r8_dispatch_error"],
            (Kind::Text, _) => &["r8_text_error"],
            (Kind::File, _) => &["r8_file_error"],
            (Kind::Syntax, _) => &["r8_syntax_error"],
            (Kind::Compiled, _) => &["r8_compiled_error"],
            (Kind::Panic, _) => &["r8_panic", "r8_compiled_error"],
            (Kind::CodecMissing, _) => &["r8_codec_missing_error", "r8_value_error"],
            (Kind::OtherDeclaration, _) => &["r8_other_declaration_error", "r8_value_error"],
            (Kind::OtherDeclarationDispatch, _) => {
                &["r8_other_declaration_error", "r8_dispatch_error"]
            }
            (Kind::Operation, _) => &["r8_operation_error"],
            (Kind::Called, _) => &["r8_called_error"],
            (Kind::Internal, _) => &["r8_internal_error"],
        }
    }

    /// Whether an error of the kind is about what a call takes and what it
    /// got, so that its record holds Expected and Received: an argument, a
    /// value, an argument of the wrong kind, or a result.
    pub fn requires_pair(self) -> bool {
        matches!(
            self,
            Kind::Argument | Kind::Value | Kind::Type | Kind::Result
        )
    }
}

/// The condition classes of a message of the code `code`, of the kind
/// `kind` and the severity `severity`, the most specific first, between its
/// own class and `r8_error`, `r8_warning`, or `r8_info`: the classes of its
/// kind ([`Kind::classes`]), and, for the refusal of an argument of the wrong
/// kind of object (`not_<takes>`, [`facts::Takes::from_code`]),
/// `r8_argument_error` after them where they lack it, so that a handler of
/// `r8_argument_error` catches every argument of the wrong kind:
/// `r8_type_error`, `r8_argument_error` for `not_struct_value`;
/// `r8_declaration_error`, `r8_argument_error` for `not_trait`; and
/// `r8_argument_error`, `r8_value_error` for `not_tabular`.
pub fn condition_classes(code: &str, kind: Kind, severity: Severity) -> Vec<&'static str> {
    let mut out = kind.classes(severity).to_vec();
    if severity == Severity::Error
        && facts::Takes::from_code(code).is_some()
        && !out.contains(&"r8_argument_error")
    {
        out.push("r8_argument_error");
    }
    out
}

/// The kinds of an argument error or a value error, whose record holds
/// Expected and Received.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum PairKind {
    /// [`Kind::Argument`].
    Argument,
    /// [`Kind::Value`].
    Value,
    /// [`Kind::Type`].
    Type,
    /// [`Kind::Result`].
    Result,
}

impl From<PairKind> for Kind {
    fn from(k: PairKind) -> Kind {
        match k {
            PairKind::Argument => Kind::Argument,
            PairKind::Value => Kind::Value,
            PairKind::Type => Kind::Type,
            PairKind::Result => Kind::Result,
        }
    }
}

/// The kinds of an error of state or of a warning, whose record holds no
/// Expected and Received.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum StateKind {
    /// [`Kind::Declaration`].
    Declaration,
    /// [`Kind::Dispatch`].
    Dispatch,
    /// [`Kind::Stale`].
    Stale,
    /// [`Kind::Operation`].
    Operation,
    /// [`Kind::Called`].
    Called,
    /// [`Kind::File`].
    File,
    /// [`Kind::Syntax`].
    Syntax,
    /// [`Kind::Internal`].
    Internal,
}

impl From<StateKind> for Kind {
    fn from(k: StateKind) -> Kind {
        match k {
            StateKind::Declaration => Kind::Declaration,
            StateKind::Dispatch => Kind::Dispatch,
            StateKind::Stale => Kind::Stale,
            StateKind::Operation => Kind::Operation,
            StateKind::Called => Kind::Called,
            StateKind::File => Kind::File,
            StateKind::Syntax => Kind::Syntax,
            StateKind::Internal => Kind::Internal,
        }
    }
}

/// The error that caused an error of a function that R8 called: its code
/// where it is R8's, and its headline, or its text where it is not R8's.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Cause {
    /// The code of an error of R8.
    pub code: Option<String>,
    /// The headline, or the first line of another error's text.
    pub headline: String,
}

impl Cause {
    /// The line of the cause: its headline, and its code in brackets.
    pub fn text(&self) -> String {
        match &self.code {
            Some(c) => format!("{} [{c}]", self.headline),
            None => self.headline.clone(),
        }
    }
}

/// A problem of a value, as a record of a refusal holds it, from which a host
/// makes its own table of the problems, and which holds no content of a value
/// that the record withholds.
#[derive(Debug, Clone, PartialEq)]
pub struct ProblemRow {
    /// The problem's code, such as `below_min`.
    pub code: String,
    /// The place, a JSON Pointer such as `/w/1`.
    pub path: String,
    /// The ID of the rule that the value breaks.
    pub rule: Option<String>,
    /// The position of that rule among its scope's rules, from 1.
    pub rule_index: Option<u64>,
    /// The sentence of the problem in the syntax of the record.
    pub message: String,
    /// The sentence under the neutral syntax.
    pub neutral_message: String,
    /// What the value is expected to be.
    pub expected: String,
    /// The place, which each host writes as its own code.
    pub place: Vec<crate::problem::Segment>,
    /// The nearest allowed value or name.
    pub suggestion: Option<String>,
    /// The suggestion that the problem's code or the object given decides
    /// ([`problems::given_suggestions`]).
    pub hint: Option<String>,
    /// The values that a violated rule read; `None` where `hidden`.
    pub diagnosis: Option<Box<crate::rules::Diagnosis>>,
    /// The record withholds the content of every value found.
    pub hidden: bool,
}

/// What a host object is, from the closed set of kinds that a host's
/// describer gives.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Object {
    /// A value of an R8 type; the class is the type's qualified name.
    Value,
    /// An R8 type object; the class is the type's qualified name.
    Type,
    /// A variant of an R8 enum that a call constructs; the class is the enum's
    /// qualified name, and the text the variant's name.
    Variant,
    /// A field type, such as `type_double()`.
    FieldType,
    /// A typed function; the class is its qualified name.
    TypedFunction,
    /// A function of the host.
    Function,
    /// A table of the host, such as a `data.frame`, with its rows and columns.
    Table,
    /// A matrix of the host, with its rows and columns.
    Matrix,
    /// A list of the host.
    List,
    /// A vector of texts.
    Text,
    /// A vector of numbers.
    Number,
    /// A vector of logical values.
    Logical,
    /// The host's null; the class is its literal, such as `NULL`.
    Null,
    /// An unevaluated expression of the host's language, a call or a name; the
    /// text is its code.
    Expression,
    /// Another object, by its class.
    Other,
}

impl Object {
    /// Every kind of object, in the order of this enum.
    pub const ALL: [Object; 15] = [
        Object::Value,
        Object::Type,
        Object::Variant,
        Object::FieldType,
        Object::TypedFunction,
        Object::Function,
        Object::Table,
        Object::Matrix,
        Object::List,
        Object::Text,
        Object::Number,
        Object::Logical,
        Object::Null,
        Object::Expression,
        Object::Other,
    ];

    /// The kind's name, as a code and a record name it.
    pub fn name(self) -> &'static str {
        match self {
            Object::Value => "value",
            Object::Type => "type",
            Object::Variant => "variant",
            Object::FieldType => "field_type",
            Object::TypedFunction => "typed_function",
            Object::Function => "function",
            Object::Table => "table",
            Object::Matrix => "matrix",
            Object::List => "list",
            Object::Text => "text",
            Object::Number => "number",
            Object::Logical => "logical",
            Object::Null => "null",
            Object::Expression => "expression",
            Object::Other => "other",
        }
    }

    /// The object as the subject of a headline, with its article: `a value`,
    /// `a table`.
    pub fn noun(self) -> &'static str {
        match self {
            Object::Value => "a value",
            Object::Type => "a type",
            Object::Variant => "a variant of an enum",
            Object::FieldType => "a field type",
            Object::TypedFunction => "a typed function",
            Object::Function => "a function",
            Object::Table => "a table",
            Object::Matrix => "a matrix",
            Object::List => "a list",
            Object::Text => "a string",
            Object::Number => "a number",
            Object::Logical => "a logical value",
            Object::Null => "null",
            Object::Expression => "an expression",
            Object::Other => "another object",
        }
    }
}

/// The width of an R8 value's one-line text in a Received line, whose text
/// begins at the 15th of 80 columns ([`Diagnostic::render`]).
#[doc(hidden)]
pub const RECEIVED_WIDTH: usize = 66;

/// The description of a host object that a host's describer gives: its kind,
/// its class, and its sizes, which the core words.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Received {
    /// The kind of the object.
    pub object: Object,
    /// The host's class of the object, or the qualified name of its R8 type or
    /// typed function; for a variant, that of its enum.
    pub class: Option<String>,
    /// The number of elements of a vector or a list.
    pub length: Option<u64>,
    /// The rows of a table or a matrix.
    pub rows: Option<u64>,
    /// The columns of a table or a matrix.
    pub columns: Option<u64>,
    /// The text of a vector of one text, at most 40 characters; for one
    /// element of an argument, its literal as the host writes it; for an
    /// expression, its code; for a variant, its name; for an R8 value, its
    /// one-line text ([`crate::layout::layout_line`]) in [`RECEIVED_WIDTH`]
    /// columns, which the Received line shows ([`Received::line`]); for a field
    /// type, its code, where the host shows it; for a class of Python, its name; for
    /// another object without a class, its description in words.
    pub text: Option<String>,
    /// For one element of an argument, its position in the argument, from 0,
    /// which the host writes in its convention.
    pub at: Option<u64>,
}

impl Received {
    /// The description of an object of the kind `object`, without a class or
    /// sizes.
    pub fn of(object: Object) -> Received {
        Received {
            object,
            class: None,
            length: None,
            rows: None,
            columns: None,
            text: None,
            at: None,
        }
    }

    /// The description of `length` elements of the kind `object`.
    pub fn elements(object: Object, length: u64) -> Received {
        Received {
            length: Some(length),
            ..Received::of(object)
        }
    }

    /// The element `literal` of an argument, of the kind `object`, at the
    /// position `at` from 0.
    pub fn element(object: Object, literal: impl Into<String>, at: u64) -> Received {
        Received {
            text: Some(literal.into()),
            at: Some(at),
            ..Received::of(object)
        }
    }

    /// description -> the text of a refusal's Received line: an R8 value's
    /// one-line text where the host gives it, `<demo::Point> x = 1, y = 2`,
    /// and the object in words ([`Received::words`]) otherwise.
    pub fn line(&self, s: &dyn Syntax) -> String {
        match (&self.object, &self.text) {
            (Object::Value, Some(t)) => t.clone(),
            _ => self.words(s),
        }
    }

    /// The object in words: `a value of `demo::Point``, `a `data.frame` of 150
    /// rows and 5 columns`, `the text "agee"`, `the expression age > 45`.
    pub fn words(&self, s: &dyn Syntax) -> String {
        use crate::message::pluralize;
        let class = self.class.as_deref().unwrap_or_default();
        let sizes = match (self.rows, self.columns) {
            (Some(r), Some(c)) => format!(
                " of {} and {}",
                pluralize(r, "row", "rows"),
                pluralize(c, "column", "columns")
            ),
            _ => String::new(),
        };
        let vector = |one: &str, many: &str| match self.length {
            Some(1) | None => one.to_string(),
            Some(n) => format!("{many} of length {n}"),
        };
        let base = match self.object {
            Object::Number | Object::Logical if self.text.is_some() => {
                self.text.clone().unwrap_or_default()
            }
            // A description in words, such as the cause of a missing value.
            Object::Other if self.class.is_none() && self.text.is_some() => {
                self.text.clone().unwrap_or_default()
            }
            Object::Value if class == facts::RAVEN => format!("a raven{sizes}"),
            Object::Value => format!("a value of `{class}`{sizes}"),
            Object::Type => format!("the R8 type `{class}`"),
            Object::Variant => format!(
                "the variant `{class}@{}`",
                self.text.as_deref().unwrap_or_default()
            ),
            Object::FieldType => match &self.text {
                Some(t) => format!("the type `{t}`"),
                None => "a field type".to_string(),
            },
            Object::TypedFunction => format!("the typed function `{class}`"),
            Object::Function => "a function".to_string(),
            Object::Table if class == "data.frame" => format!("a data frame{sizes}"),
            Object::Table | Object::Matrix => format!("a `{class}`{sizes}"),
            Object::List => match self.length {
                Some(n) => format!("a list of {}", pluralize(n, "element", "elements")),
                None => "a list".to_string(),
            },
            Object::Text => match (&self.text, self.length) {
                (Some(t), Some(1) | None) => {
                    format!("the text {}", s.lit(&Lit::Str(t.clone())))
                }
                _ => vector("a string", "a character vector"),
            },
            Object::Number => vector("a number", "a numeric vector"),
            Object::Logical => vector("a logical value", "a logical vector"),
            Object::Null => {
                (self.class.clone()).unwrap_or_else(|| s.shown(&crate::rules::Shown::Absent))
            }
            // The code, cut at 80 display columns.
            Object::Expression => match &self.text {
                Some(t) => format!("the expression {}", crate::message::cut_text(t, 80)),
                None => "an expression".to_string(),
            },
            Object::Other if class == "raw" => vector("a raw vector", "a raw vector"),
            Object::Other => own_object(class, self.text.as_deref(), s)
                .unwrap_or_else(|| format!("an object of class `{class}`")),
        };
        match self.at {
            Some(at) => format!(
                "{base}, at element {}",
                crate::problem::Position(at).text(s)
            ),
            None => base,
        }
    }
}

/// `(class, name, syntax) -> words`: what an object of R8 is, by the class that
/// the R package gives it and, for a trait and a generic, by its name `name`;
/// `None` for a class of another origin. A type, a field type, and a typed
/// function have kinds of their own ([`Object`]).
fn own_object(class: &str, name: Option<&str>, s: &dyn Syntax) -> Option<String> {
    let of = |what: &str, f: &str| Some(format!("{what} of {}", s.function(f)));
    match (class, name) {
        ("r8_trait" | "r8_from_trait", Some(n)) => Some(format!("the trait `{n}`")),
        // Python's class of a class, whose name is that of the class given.
        ("type", Some(n)) => Some(format!("the class `{n}`")),
        ("r8_generic", Some(n)) => Some(format!("the generic `{n}`")),
        ("r8_rule", _) => Some("a rule".to_string()),
        ("r8_calc", _) => Some(format!("a {} value", s.function("R8::calc"))),
        ("r8_field", _) => of("a field", "R8::field"),
        ("r8_column", _) => of("a column", "R8::column"),
        ("r8_params", _) => of("the parameters", "R8::params"),
        ("r8_variant", _) => of("a variant", "R8::variant"),
        ("r8_trait_method", _) => of("a method", "R8::trait_method"),
        ("r8_converter", _) => of("a converter", "R8::converter"),
        ("r8_theme", _) => of("a theme", "R8::theme"),
        (c, _) if c.starts_with("r8_error_") => Some("an R8 condition".to_string()),
        _ => None,
    }
}

/// An action that a message suggests: a call, written in the host's syntax,
/// then a short gloss that begins with a verb; an action whose code a host
/// alone has ([`HostAction`]), which each host words in its own syntax; or the
/// action in words, which begins with an imperative verb. Each begins in
/// lowercase and ends without a period, since [`Diagnostic::render`] ends each
/// suggestion but the last with `;`; the crate's tests check every record
/// they build.
#[derive(Debug, Clone, PartialEq)]
pub struct Suggestion {
    /// The call of the action ([`call::CallExpr`]), or `None` for an action
    /// of a host or in words.
    pub call: Option<call::CallExpr>,
    /// The action whose code a host alone has, or `None` for a call or an
    /// action in words.
    pub action: Option<HostAction>,
    /// The gloss after the call, or the whole action in words; empty for an
    /// action of a host.
    pub gloss: String,
    /// Whether the gloss stands before the call, which closes the sentence in backticks.
    pub gloss_leads: bool,
}

impl Suggestion {
    /// A suggestion of the call `call`, followed by `gloss`, which begins in
    /// lowercase with a verb and ends without a period.
    pub fn call(call: call::CallExpr, gloss: impl Into<String>) -> Suggestion {
        Suggestion {
            call: Some(call),
            action: None,
            gloss: gloss.into(),
            gloss_leads: false,
        }
    }

    /// A suggestion of the call `call` after `lead`, which begins in lowercase with a verb:
    /// "leave these rows out with", "`omit_missing(x)`".
    pub fn with_call(lead: impl Into<String>, call: call::CallExpr) -> Suggestion {
        Suggestion {
            gloss_leads: true,
            ..Suggestion::call(call, lead)
        }
    }

    /// A suggestion of the action `action`, whose code a host alone has.
    pub fn action(action: HostAction) -> Suggestion {
        Suggestion {
            call: None,
            action: Some(action),
            gloss: String::new(),
            gloss_leads: false,
        }
    }

    /// A suggestion in words, which begins in lowercase with an imperative
    /// verb and ends without a period.
    pub fn words(text: impl Into<String>) -> Suggestion {
        Suggestion {
            call: None,
            action: None,
            gloss: text.into(),
            gloss_leads: false,
        }
    }

    /// The line of the suggestion in the syntax `s`: the call, then the gloss, or the
    /// gloss, then the call in backticks, where the gloss leads;
    /// or the action of a host, worded in `s` ([`HostAction::text`]).
    pub fn text(&self, s: &dyn Syntax) -> String {
        if let Some(a) = &self.action {
            return a.text(s);
        }
        match &self.call {
            Some(c) if self.gloss.is_empty() => s.call(c),
            Some(c) if self.gloss_leads => {
                format!(
                    "{} {}",
                    self.gloss,
                    crate::message::in_backticks(&s.call(c))
                )
            }
            Some(c) => format!("{} {}", s.call(c), self.gloss),
            None => self.gloss.clone(),
        }
    }

    /// The suggestion's words in `s`: the gloss, or the action of a host
    /// worded in `s`.
    pub fn gloss_in(&self, s: &dyn Syntax) -> String {
        self.action
            .as_ref()
            .map_or_else(|| self.gloss.clone(), |a| a.text(s))
    }
}

/// The suggestion in words ([`Suggestion::words`]).
impl From<String> for Suggestion {
    fn from(text: String) -> Suggestion {
        Suggestion::words(text)
    }
}

/// An error or a warning of R8, as every host reads it.
#[derive(Debug, Clone, PartialEq)]
pub struct Diagnostic {
    /// The stable code, which the headline ends with in brackets.
    pub code: String,
    /// What the message is about, from the catalog.
    pub kind: Kind,
    /// Error or warning, from the catalog.
    pub severity: Severity,
    /// The qualified name of the function that refused, such as `R8::upcast`,
    /// which each host writes in its own syntax ([`call::Writer::function`]);
    /// `None` where no function applies.
    pub function: Option<String>,
    /// The argument that the message is about, by the name of its parameter, such
    /// as `by`, for a host to point at it; `None` where the message is about no
    /// one argument. No message writes the field: the headline names the argument.
    pub argument: Option<String>,
    /// The sentence that names the failure and its subject.
    pub headline: String,
    /// The lines of a message worded as text that follow its headline, such as
    /// a list of problems.
    pub detail: Option<String>,
    /// What the call takes.
    pub expected: Option<String>,
    /// What the call got.
    pub received: Option<Received>,
    /// The actions that the runtime computes, each a line.
    pub suggestions: Vec<Suggestion>,
    /// The problems of a value, for a host's own table of them.
    pub problems: Vec<ProblemRow>,
    /// The error that caused an error of a called function.
    pub cause: Option<Cause>,
}

/// The facts of an argument error or a value error: the headline, what the call
/// takes, and what it got.
pub trait Refusal {
    /// The code of the message, one of the catalog's of [`Refusal::kind`].
    fn code(&self) -> String;
    /// The kind of the message.
    fn kind(&self) -> PairKind;
    /// The sentence that names the failure and its subject.
    fn headline(&self, s: &dyn Syntax) -> String;
    /// What the call takes.
    fn expected(&self, s: &dyn Syntax) -> String;
    /// What the call got, its positions in the convention of `s`.
    fn received(&self, s: &dyn Syntax) -> Received;
    /// The lines after the headline of a refusal whose record has no
    /// [`Refusal::expected`] and no [`Refusal::received`], such as an
    /// allocation that failed, which no argument caused; empty where it has
    /// none of these either. `None` for every other refusal.
    fn detail(&self, _s: &dyn Syntax) -> Option<String> {
        None
    }
    /// The actions that the runtime computes.
    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        Vec::new()
    }
    /// The qualified name of the function that refused, where the facts name
    /// it.
    fn function(&self) -> Option<String> {
        None
    }
    /// The parameter of the argument that is refused, where the facts name one
    /// ([`Diagnostic::argument`]).
    fn argument(&self) -> Option<&str> {
        None
    }
}

/// The facts of an error of state or of a warning: the headline and the
/// actions.
pub trait Condition {
    /// The code of the message, one of the catalog's of [`Condition::kind`].
    fn code(&self) -> String;
    /// The kind of the message.
    fn kind(&self) -> StateKind;
    /// Error or warning.
    fn severity(&self) -> Severity;
    /// The sentence that names the failure and its subject.
    fn headline(&self, s: &dyn Syntax) -> String;
    /// The lines after the headline, where the facts give them.
    fn detail(&self, _s: &dyn Syntax) -> Option<String> {
        None
    }
    /// The actions that the runtime computes.
    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        Vec::new()
    }
    /// The qualified name of the function that raised the message, where the
    /// facts name it.
    fn function(&self) -> Option<String> {
        None
    }
}

impl Diagnostic {
    /// `(code, kind, severity, headline) -> record`: a record that holds its
    /// headline alone, which the record of a message completes.
    pub fn new(
        code: impl Into<String>,
        kind: Kind,
        severity: Severity,
        headline: impl Into<String>,
    ) -> Diagnostic {
        Diagnostic {
            code: code.into(),
            kind,
            severity,
            function: None,
            argument: None,
            headline: headline.into(),
            detail: None,
            expected: None,
            received: None,
            suggestions: Vec::new(),
            problems: Vec::new(),
            cause: None,
        }
    }

    /// The record of an argument error or a value error.
    pub fn refusal(f: &dyn Refusal, s: &dyn Syntax) -> Diagnostic {
        Diagnostic::refusal_of(f, f.kind().into(), s)
    }

    /// The record of an argument error or a value error of the kind `kind`,
    /// for a refusal whose record takes a kind outside [`PairKind`], such as
    /// an argument of a declaration ([`facts::WrongKind::record`]).
    pub(crate) fn refusal_of(f: &dyn Refusal, kind: Kind, s: &dyn Syntax) -> Diagnostic {
        let detail = f.detail(s);
        let compared = detail.is_none();
        Diagnostic {
            function: f.function(),
            argument: f.argument().map(str::to_string),
            expected: compared.then(|| f.expected(s)),
            received: compared.then(|| f.received(s)),
            detail: detail.filter(|d| !d.is_empty()),
            suggestions: f.suggestions(s),
            ..Diagnostic::new(f.code(), kind, Severity::Error, f.headline(s))
        }
        .checked()
    }

    /// The record of an error of state or of a warning.
    pub fn condition(f: &dyn Condition, s: &dyn Syntax) -> Diagnostic {
        Diagnostic::condition_of(f, f.kind().into(), s)
    }

    /// The record of an error of state or of a warning of the kind `kind`,
    /// for a condition whose code is another message's, such as a refused
    /// file that carries the code of the value's problem
    /// ([`crate::r8d::FileRefused::record`]).
    pub(crate) fn condition_of(f: &dyn Condition, kind: Kind, s: &dyn Syntax) -> Diagnostic {
        Diagnostic {
            function: f.function(),
            detail: f.detail(s),
            suggestions: f.suggestions(s),
            ..Diagnostic::new(f.code(), kind, f.severity(), f.headline(s))
        }
        .checked()
    }

    /// The record, checked in a build with debug assertions: its code is an
    /// entry of the catalog of its severity and its kind
    /// (`catalog::kind_of()`), or, of the kind `syntax`, a code of a refused
    /// expression (`catalog::RULE_CODES`), whose kind is that of the text that holds the expression,
    /// or of a refused constant of the block `metadata` (`catalog::METADATA_CODES`);
    /// and the crate's tests check its suggestions,
    /// each of which begins in lowercase, with its imperative verb or its
    /// gloss's verb, and ends without a period. A release build compiles
    /// neither check, so the record passes through unchanged. Every record
    /// built as a literal, in this crate or another, passes through it.
    pub fn checked(self) -> Diagnostic {
        #[cfg(debug_assertions)]
        {
            let kind = catalog::kind_of(&self.code, self.severity);
            assert!(
                kind == Some(self.kind)
                    || (self.kind == Kind::Syntax
                        && [catalog::RULE_CODES, catalog::METADATA_CODES]
                            .iter()
                            .any(|codes| codes.contains(&&*self.code))),
                "the record `{}` ({}) of kind `{}`, where the catalog gives {}",
                self.code,
                self.severity.name(),
                self.kind.name(),
                kind.map_or("no entry".to_string(), |k| format!(
                    "the kind `{}`",
                    k.name()
                ))
            );
        }
        #[cfg(test)]
        for x in &self.suggestions {
            for t in [
                x.gloss_in(&crate::problem::Neutral),
                x.gloss_in(&crate::problem::r::RSyntax),
            ] {
                assert!(
                    (x.call.is_some() && t.is_empty())
                        || (t.starts_with(|c: char| c.is_ascii_lowercase())
                            && !t.ends_with(['.', ';'])),
                    "a suggestion of `{}` that does not begin in lowercase with its verb or that ends with a period: {t:?}",
                    self.code
                );
            }
        }
        self
    }

    /// The summary `code`, of the kind `kind` and the severity `info`, of the
    /// calls that a command counted after it printed the first call's message:
    /// `calls` holds each function by its qualified name with its number of
    /// counted calls, in the order of their first call; `None` where it is
    /// empty. `headline` words the headline from the function, `Some` where
    /// the calls are of one function, and the further calls, such as "3
    /// further calls". A function is written as in the message of one call. With
    /// `listed`, a summary of several functions gives each a line of its
    /// further calls.
    ///
    /// ```text
    /// `r8pivot()` allocated more than half of its memory limit in 3 further calls. [memory_share_repeated]
    /// ```
    pub fn summary(
        code: &str,
        kind: Kind,
        calls: &[(String, u64)],
        listed: bool,
        s: &dyn Syntax,
        headline: impl Fn(Option<&str>, &str) -> String,
    ) -> Option<Diagnostic> {
        let further = |n: u64| crate::message::pluralize(n, "further call", "further calls");
        let function = |f: &str| call::named(f, s);
        let (function_name, headline, detail) = match calls {
            [] => return None,
            [(f, n)] => (
                Some(f.clone()),
                headline(Some(&function(f)), &further(*n)),
                None,
            ),
            _ => (
                None,
                headline(None, &further(calls.iter().map(|(_, n)| n).sum())),
                listed.then(|| {
                    calls
                        .iter()
                        .map(|(f, n)| format!("  {}: {}", function(f), further(*n)))
                        .collect::<Vec<_>>()
                        .join("\n")
                }),
            ),
        };
        Some(Diagnostic {
            function: function_name,
            detail,
            ..Diagnostic::new(code.to_string(), kind, Severity::Info, headline)
        })
    }

    /// The record with the function that refused, by its qualified name, where
    /// the facts name it and the record has none.
    pub fn with_function(mut self, function: Option<String>) -> Diagnostic {
        if self.function.is_none() {
            self.function = function;
        }
        self
    }

    /// The message's text in the syntax `s`: the headline and its code in
    /// brackets, the detail, then the labeled lines `Expected:`, `Received:`,
    /// `Cause:`, and `Suggestion:`, each indented two spaces, the labels aligned,
    /// and none ending with a period. The label `Suggestion:` begins the first
    /// suggestion, and each other suggestion has a line of its own, aligned with
    /// the text of the first; a further line of one suggestion is indented two
    /// spaces more. The headline and each text after a label take one line,
    /// their control characters escaped ([`one_line`]).
    pub fn render(&self, s: &dyn Syntax) -> String {
        let headline = one_line(self.headline.clone());
        format!("{headline} [{}]{}", self.code, self.render_rest(s))
    }

    /// The lines of the message's text in the syntax `s` after the headline
    /// and its code ([`Diagnostic::render`]), each after a line break.
    fn render_rest(&self, s: &dyn Syntax) -> String {
        let mut out = String::new();
        if let Some(d) = &self.detail {
            out.push('\n');
            out.push_str(d);
        }
        // The labels end at one column, so that each text begins at the
        // 15th.
        let mut line = |label: &str, text: &str| {
            out.push_str(&format!("\n  {label:>11} {text}"));
        };
        // The detail of a changed column states what its type has and what it
        // holds in one sentence (`tables::columns_changed()`); the fields
        // beside it are for a handler.
        let stated = self.code == "object_altered" && self.detail.is_some();
        if let (Some(e), false) = (&self.expected, stated) {
            line("Expected:", &one_line(e.clone()));
        }
        if let (Some(r), false) = (&self.received, stated) {
            line("Received:", &one_line(r.line(s)));
        }
        if let Some(c) = &self.cause {
            line("Cause:", &one_line(c.text()));
        }
        // One label for every suggestion. Each suggestion but the last ends
        // in `;`, and a line of a suggestion after its first is indented two
        // spaces more than the text of a suggestion, so that a reader tells
        // a further line of one suggestion from the next suggestion.
        let runs = |x: &&Suggestion| x.call.as_ref().is_none_or(|c| s.runs(c));
        let shown: Vec<&Suggestion> = self.suggestions.iter().filter(runs).collect();
        let n = shown.len();
        #[cfg(debug_assertions)]
        if shown.is_empty() {
            left_out::record(self);
        }
        for (i, x) in shown.into_iter().enumerate() {
            let text = x.text(s);
            #[cfg(debug_assertions)]
            suggested::record(&text);
            let mut text = text.replace('\n', &format!("\n{:16}", ""));
            if i + 1 < n {
                text.push(';');
            }
            line(if i == 0 { "Suggestion:" } else { "" }, &text);
        }
        out
    }

    /// `(Diagnostic, Syntax) -> String`: the record's text on one line, for a
    /// report that holds one (`abi::Error::fill_record()`): its headline
    /// without its final period, then each further line of its rendering in
    /// `s`, trimmed and without the `;` that ends a suggestion, joined by
    /// `"; "`. A package that rewrites the report's message keeps every
    /// problem of the record.
    pub(crate) fn record_line(&self, s: &dyn Syntax) -> String {
        let rest = self.render_rest(s);
        std::iter::once(self.headline.trim_end_matches('.'))
            .chain(
                rest.lines()
                    .map(|l| l.trim().trim_end_matches(';'))
                    .filter(|l| !l.is_empty()),
            )
            .collect::<Vec<_>>()
            .join("; ")
    }
}

/// The messages of a debug build that end without a suggestion although their record has
/// one, since the host runs none of its calls ([`Syntax::runs`]), for the tests of a host.
#[cfg(debug_assertions)]
#[doc(hidden)]
pub mod left_out {
    use std::collections::BTreeSet;
    use std::sync::{Mutex, PoisonError};

    use super::Diagnostic;
    use super::call::CallExpr;

    static FOUND: Mutex<BTreeSet<String>> = Mutex::new(BTreeSet::new());

    pub(super) fn record(d: &Diagnostic) {
        let function = |c: &CallExpr| match c {
            CallExpr::Call { function, .. } => Some(function.clone()),
            _ => None,
        };
        let calls = d.suggestions.iter().filter_map(|x| x.call.as_ref());
        let calls: Vec<String> = calls.filter_map(function).collect();
        if !calls.is_empty() {
            let line = format!("{}\t{}", d.code, calls.join(", "));
            let mut found = FOUND.lock().unwrap_or_else(PoisonError::into_inner);
            found.insert(line);
        }
    }

    /// Each message so far, one line: its code, a tab, and the functions of its calls.
    pub fn messages() -> Vec<String> {
        let found = FOUND.lock().unwrap_or_else(PoisonError::into_inner);
        found.iter().cloned().collect()
    }
}

/// The suggestions that a debug build rendered, for the tests of a host, which look up
/// each function that one names.
#[cfg(debug_assertions)]
#[doc(hidden)]
pub mod suggested {
    use std::collections::BTreeSet;
    use std::sync::{Mutex, PoisonError};

    static FOUND: Mutex<BTreeSet<String>> = Mutex::new(BTreeSet::new());

    pub(super) fn record(text: &str) {
        let mut found = FOUND.lock().unwrap_or_else(PoisonError::into_inner);
        if !found.contains(text) {
            found.insert(text.to_string());
        }
    }

    /// The text of each suggestion so far, once.
    pub fn texts() -> Vec<String> {
        let found = FOUND.lock().unwrap_or_else(PoisonError::into_inner);
        found.iter().cloned().collect()
    }
}

/// `String -> String`: `text` on one line, its control characters escaped
/// ([`crate::text::escape_controls`]), as a message writes a text of a user's.
pub fn one_line(text: String) -> String {
    match crate::text::escape_controls(&text) {
        std::borrow::Cow::Borrowed(_) => text,
        std::borrow::Cow::Owned(escaped) => escaped,
    }
}

/// The key by which a command's throttle counts a message of the kind `kind`
/// and the code `code`: its kind, and for a message of the kind `cost`, whose
/// messages state different costs (`calls_in_host`, `memory_share`), its code.
pub fn summary_key<'a>(kind: &'a str, code: &'a str) -> &'a str {
    if kind == Kind::Cost.name() {
        code
    } else {
        kind
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::Neutral;

    /// A record of the code `code` with no part but its kind and severity.
    fn bare(code: &str, kind: Kind, severity: Severity) -> Diagnostic {
        Diagnostic::new(code, kind, severity, "A record.")
    }

    /// A record passes the check where the catalog gives its code the same
    /// kind at its severity, an entry's or the family of a wrong kind of
    /// object's.
    #[test]
    fn a_record_of_the_catalogs_kind_passes_the_check() {
        bare("column_exists", Kind::Argument, Severity::Error).checked();
        bare("not_struct_value", Kind::Type, Severity::Error).checked();
        assert_eq!(
            catalog::kind_of("column_exists", Severity::Error),
            Some(Kind::Argument)
        );
        assert_eq!(catalog::kind_of("column_exists", Severity::Warning), None);
        assert_eq!(
            catalog::kind_of("not_struct_value", Severity::Warning),
            None
        );
    }

    /// A record's line holds its headline without its period and each line
    /// of its detail and labels, trimmed, after `; `.
    #[test]
    fn a_records_line_holds_each_line_of_its_text() {
        let mut d = bare("value_problems", Kind::Value, Severity::Error);
        d.headline = "`pkgr::Interval` has 1 cross-field rule violation.".into();
        d.detail = Some(
            "  rule `ordered` [rule_violation]\n    Expected: lo <= hi\n    Received: lo = 2, hi = 1"
                .into(),
        );
        assert_eq!(
            d.record_line(&Neutral),
            "`pkgr::Interval` has 1 cross-field rule violation; rule `ordered` [rule_violation]; \
             Expected: lo <= hi; Received: lo = 2, hi = 1"
        );
        assert_eq!(
            bare("internal", Kind::Internal, Severity::Error).record_line(&Neutral),
            "A record"
        );
        // A suggestion of two lines gives two parts, and `;` ends none.
        d.detail = None;
        d.suggestions = vec![
            Suggestion::words("swap `lo` and `hi`"),
            Suggestion::words("give `lo`\nbelow `hi`"),
        ];
        assert_eq!(
            d.record_line(&Neutral),
            "`pkgr::Interval` has 1 cross-field rule violation; Suggestion: swap `lo` and `hi`; \
             give `lo`; below `hi`"
        );
    }

    /// A record of another kind than its code's entry fails the check.
    #[test]
    #[cfg(debug_assertions)]
    #[should_panic(expected = "where the catalog gives the kind `argument`")]
    fn a_record_of_another_kind_fails_the_check() {
        bare("column_exists", Kind::Type, Severity::Error).checked();
    }

    /// A record of a code that the catalog does not hold at its severity
    /// fails the check.
    #[test]
    #[cfg(debug_assertions)]
    #[should_panic(expected = "where the catalog gives no entry")]
    fn a_record_of_a_severity_without_an_entry_fails_the_check() {
        bare("column_exists", Kind::Argument, Severity::Warning).checked();
    }

    #[test]
    fn renders_a_headline_and_aligned_lines() {
        let d = Diagnostic {
            function: Some("R8::Raven".into()),
            expected: Some("columns by name".into()),
            received: Some(Received {
                class: Some("data.frame".into()),
                rows: Some(150),
                columns: Some(5),
                ..Received::of(Object::Table)
            }),
            suggestions: vec![Suggestion::words("convert the table")],
            ..Diagnostic::new(
                "raven_one_table",
                Kind::Value,
                Severity::Error,
                "One argument is a table, not a column.",
            )
        };
        assert_eq!(
            d.render(&Neutral),
            "One argument is a table, not a column. [raven_one_table]\n    \
             Expected: columns by name\n    \
             Received: a data frame of 150 rows and 5 columns\n  \
             Suggestion: convert the table"
        );
    }

    #[test]
    fn a_record_keeps_the_first_function_it_names() {
        let d = Diagnostic {
            detail: Some("- more".into()),
            ..Diagnostic::new(
                "method_default",
                Kind::Declaration,
                Severity::Error,
                "The method gives `n` a default.",
            )
        };
        let d = d.with_function(Some("demo::f".into()));
        assert_eq!(d.function.as_deref(), Some("demo::f"));
        assert_eq!(
            d.clone()
                .with_function(Some("demo::g".into()))
                .function
                .as_deref(),
            Some("demo::f")
        );
        assert_eq!(
            d.render(&Neutral),
            "The method gives `n` a default. [method_default]\n- more"
        );
    }

    #[test]
    fn words_what_a_call_received() {
        let words = |r: Received| r.words(&Neutral);
        assert_eq!(
            words(Received {
                class: Some("demo::Point".into()),
                ..Received::of(Object::Value)
            }),
            "a value of `demo::Point`"
        );
        assert_eq!(
            words(Received {
                length: Some(1),
                text: Some("agee".into()),
                ..Received::of(Object::Text)
            }),
            "the text \"agee\""
        );
        assert_eq!(
            words(Received {
                length: Some(3),
                ..Received::of(Object::Number)
            }),
            "a numeric vector of length 3"
        );
        assert_eq!(
            words(Received {
                length: Some(1),
                ..Received::of(Object::List)
            }),
            "a list of 1 element"
        );
    }

    /// An object of R8 is named by what it is, and another object by its class.
    #[test]
    fn an_object_of_r8_is_named_by_what_it_is() {
        let words = |class: &str, name: Option<&str>| {
            Received {
                class: Some(class.into()),
                text: name.map(str::to_string),
                ..Received::of(Object::Other)
            }
            .words(&crate::problem::RSyntax)
        };
        assert_eq!(
            words("r8_trait", Some("demo::Fit")),
            "the trait `demo::Fit`"
        );
        assert_eq!(words("r8_generic", Some("pair")), "the generic `pair`");
        for (class, found) in [
            ("r8_rule", "a rule"),
            ("r8_calc", "a calc() value"),
            ("r8_field", "a field of field()"),
            ("r8_column", "a column of column()"),
            ("r8_params", "the parameters of params()"),
            ("r8_variant", "a variant of variant()"),
            ("r8_trait_method", "a method of trait_method()"),
            ("r8_converter", "a converter of r8converter()"),
            ("r8_theme", "a theme of r8theme()"),
            ("r8_error_not_type", "an R8 condition"),
            ("factor", "an object of class `factor`"),
        ] {
            assert_eq!(words(class, None), found);
        }
    }

    /// A Received line shows an R8 value's one-line text where the host gives
    /// it, and its words otherwise; the words keep the type.
    #[test]
    fn a_received_line_shows_a_values_one_line_text() {
        let point = Received {
            class: Some("demo::Point".into()),
            text: Some("<demo::Point> x = 1, y = 2".into()),
            ..Received::of(Object::Value)
        };
        assert_eq!(point.line(&Neutral), "<demo::Point> x = 1, y = 2");
        assert_eq!(point.words(&Neutral), "a value of `demo::Point`");
        let bare = Received {
            class: Some("demo::Point".into()),
            ..Received::of(Object::Value)
        };
        assert_eq!(bare.line(&Neutral), "a value of `demo::Point`");
        let text = Received {
            length: Some(1),
            text: Some("agee".into()),
            ..Received::of(Object::Text)
        };
        assert_eq!(text.line(&Neutral), "the text \"agee\"");
    }

    /// Every kind of an argument or a value error requires the pair, and no
    /// other kind does.
    #[test]
    fn the_pair_kinds_are_those_that_require_the_pair() {
        for k in [
            PairKind::Argument,
            PairKind::Value,
            PairKind::Type,
            PairKind::Result,
        ] {
            assert!(Kind::from(k).requires_pair());
        }
        for k in [
            StateKind::Declaration,
            StateKind::Dispatch,
            StateKind::Stale,
            StateKind::Operation,
            StateKind::Called,
            StateKind::File,
            StateKind::Syntax,
            StateKind::Internal,
        ] {
            assert!(!Kind::from(k).requires_pair());
        }
    }
}
