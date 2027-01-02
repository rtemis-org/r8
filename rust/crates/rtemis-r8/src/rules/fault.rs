//! What a rule's expression gets wrong ([`Fault`]), from which the sentence of
//! a [`super::RuleError`] and the lines Expected and Received of its record
//! are worded in a host's syntax.
//!
//! A fault holds typed parts ([`Part`]), each written by its own writer when a
//! message is worded: an operator by the writer of rule text, an example as an
//! expression of the dialect through [`super::text::text_in`], a name through
//! [`Syntax::name`], a function of R8 or a typed function through
//! [`Syntax::function`], and the document's own form ([`Doc`]) where a
//! document of a rule is the subject ([`super::read()`]). No part holds free
//! text: the core's words are static, and every other part is a typed fact.

use super::read::ReadFault;
use super::ty::Ty;
use crate::diagnostic::call::{CallExpr, call, source};
use crate::diagnostic::messages::{named_argument, string_literal};
use crate::ir::{Double, FieldPath, FieldType, Logic, Operator};
use crate::message::pluralize;
use crate::problem::{Lit, Notation, Syntax};

/// The most names that a fault keeps and that Expected lists.
const LISTED: usize = 8;

/// Where a name is looked up.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Among {
    /// The fields in scope of a rule of a value.
    Fields,
    /// The typed parameters of a function or a trait method, which its rules
    /// read.
    TypedParameters,
    /// The columns of the table whose rows the expression reads.
    Columns,
    /// The columns of the table, which `each()` names by strings.
    NamedColumns,
    /// The columns of a table that a field holds.
    FieldColumns,
    /// The fields of a struct, by its qualified name.
    StructFields(String),
    /// The fields of the variants of an enum, by its qualified name.
    VariantFields(String),
    /// The variants of an enum, by its qualified name.
    Variants(String),
    /// The registered typed functions.
    Functions,
    /// The parameters of a typed function, by its qualified name.
    Parameters(String),
    /// The operators of rules.
    Operators,
    /// The levels of a factor column, by the column's name.
    Levels(String),
    /// The names that a function gives, such as `weekday_name()`.
    Names(Operator),
}

/// The shape of a fault that is not an unknown name.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Shape {
    /// An operand of a type that its operator does not take.
    Operand,
    /// A number of operands that the operator does not take.
    Arity,
    /// A part of the expression in a form that rules do not read.
    Form,
    /// An operation that its place in the expression does not take.
    Place,
}

/// An example of the dialect that a fault writes, built as an expression when
/// it is worded and written by [`super::text::text_in`] in the host's syntax.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Example {
    /// `mean(x)`.
    Mean,
    /// `mean(x, na.rm = TRUE)`.
    MeanNaRm,
    /// The entry `q90 = quantile(x, 0.9)`.
    Quantile90,
    /// `abs(a - b) <= 1e-9`.
    Tolerance,
    /// `calc(median(each()))`.
    MedianEach,
    /// The entry `ratio = calc(a / b)`.
    Ratio,
    /// `r8set(labs, list(nth = calc(row_number())))`.
    RowNumber,
    /// `x %% y`.
    FloorMod,
    /// `a && b`.
    And,
    /// `in_bounds(p, n)`.
    InBounds,
    /// `is_variant(x, "Variant")`.
    IsVariant,
    /// A value that the session holds: `val()`, and in r8's text `@name`.
    SessionValue,
}

/// The path of the one name `n`.
pub(crate) fn var(n: &str) -> Logic {
    FieldPath::new(&[n]).map_or(Logic::Null, Logic::Path)
}

/// The constant `x`.
fn double(x: f64) -> Logic {
    Double::constant(x).map_or(Logic::Null, Logic::Double)
}

/// The operation `op` of `args`.
fn op(op: Operator, args: Vec<Logic>) -> Logic {
    crate::ir::build::call(op, args)
}

/// The entry `name` of a call that computes columns, of the expression
/// `value`: `ratio = calc(a / b)` in R, and in r8's text the member of a record,
/// `ratio: a / b`, which Python writes as `"ratio": "a / b"`.
fn entry(s: &dyn Syntax, name: &str, value: &CallExpr) -> String {
    match s.has("R8::calc") {
        true => named_argument(s, name, value),
        false => {
            let record = s.call(&CallExpr::record([(name, value.clone())]));
            record[1..record.len() - 1].to_string()
        }
    }
}

impl Example {
    /// The example's text in the syntax `s`.
    fn text(self, s: &dyn Syntax) -> String {
        let rule = |e: &Logic| super::text::as_code(&super::text::text_in(e, s), s);
        match self {
            Example::Mean => rule(&op(Operator::Mean, vec![var("x")])),
            Example::MeanNaRm => rule(&op(
                Operator::Mean,
                vec![op(Operator::NaRm, vec![var("x")])],
            )),
            Example::Quantile90 => entry(
                s,
                "q90",
                &CallExpr::Expression(op(Operator::Quantile, vec![var("x"), double(0.9)])),
            ),
            Example::Tolerance => rule(&op(
                Operator::Le,
                vec![
                    op(
                        Operator::Abs,
                        vec![op(Operator::Sub, vec![var("a"), var("b")])],
                    ),
                    double(1e-9),
                ],
            )),
            Example::MedianEach => s.call(&call(
                "R8::calc",
                &[(
                    "",
                    CallExpr::Expression(op(Operator::Median, vec![op(Operator::Each, vec![])])),
                )],
            )),
            Example::Ratio => entry(
                s,
                "ratio",
                &call(
                    "R8::calc",
                    &[(
                        "",
                        CallExpr::Expression(op(Operator::Div, vec![var("a"), var("b")])),
                    )],
                ),
            ),
            Example::RowNumber => {
                let nth = CallExpr::Expression(op(Operator::RowNumber, vec![]));
                let nth = CallExpr::record([("nth", call("R8::calc", &[("", nth)]))]);
                let labs = CallExpr::Expression(var("labs"));
                s.call(&call("R8::set", &[("", labs), ("", nth)]))
            }
            Example::FloorMod => rule(&op(Operator::FloorMod, vec![var("x"), var("y")])),
            Example::And => rule(&op(Operator::And, vec![var("a"), var("b")])),
            Example::SessionValue => match s.notation() {
                Notation::R8 => "@name",
                Notation::R => "val()",
            }
            .to_string(),
            Example::InBounds => rule(&op(Operator::InBounds, vec![var("p"), var("n")])),
            Example::IsVariant => rule(&op(
                Operator::IsVariant,
                vec![var("x"), Logic::String("Variant".into())],
            )),
        }
    }
}

/// Where an expression stands, which the suggestions of a fault word: a
/// rule's invariant or `when` ([`super::CompiledRule::compile`],
/// [`super::RowRule::compile`]), a filter's condition
/// ([`super::RowRule::filter`]), or a calculation (a calc, a computed field).
/// Each entry of the compiler and r8's parser takes it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ExprPlace {
    /// The invariant or the `when` condition of a rule.
    Rule,
    /// The condition of a filter, which keeps the rows where it is true.
    Filter,
    /// A calculation: a calc of a table or a computed field.
    Calculation,
    /// A calculation over arrays and single values, outside a table, where `map()` and
    /// `filter()` take a function too.
    Arrays,
}

/// The fault of an `if` of an even count of operands, which has no final
/// value, with the suggestions of its place: in a rule, `rule(b, when = a)`
/// for one condition and the `if` with `true` as its final value; in a filter,
/// `a && b` for one condition and the `if` with `false`; in a calculation, the
/// `if` with the missing value, `missing` in r8's text.
pub(crate) fn if_without_else(args: &[&Logic], place: ExprPlace) -> Fault {
    let with_final = |last: Logic| {
        Part::Expr(Box::new(op(
            Operator::If,
            args.iter().map(|x| (*x).clone()).chain([last]).collect(),
        )))
    };
    let one = match (place, args) {
        (ExprPlace::Rule, [condition, value]) => Some(Part::Call(Box::new(call(
            "R8::rule",
            &[
                ("", CallExpr::Expression((*value).clone())),
                ("when", CallExpr::Expression((*condition).clone())),
            ],
        )))),
        (ExprPlace::Filter, [condition, value]) => Some(Part::Expr(Box::new(op(
            Operator::And,
            vec![(*condition).clone(), (*value).clone()],
        )))),
        _ => None,
    };
    let last = match place {
        ExprPlace::Rule => Logic::Bool(true),
        ExprPlace::Filter => Logic::Bool(false),
        ExprPlace::Calculation | ExprPlace::Arrays => Logic::Null,
    };
    let mut hint = vec![Part::Words("write ")];
    if let Some(one) = one {
        hint.extend([one, Part::Words(" or ")]);
    }
    hint.push(with_final(last));
    Fault::wrong(
        Shape::Arity,
        Operator::If,
        "must take",
        "a final value after its conditions and values",
    )
    .found(Part::Count(args.len(), "operand", "operands"))
    .hint(Phrase(hint))
}

/// An operand of an operation in a document's own form.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DocOperand {
    /// A placeholder of an operand, such as `x`.
    Placeholder(&'static str),
    /// A string, written as JSON writes it.
    Str(String),
}

/// A form of a document of a rule, written as the document writes it, the
/// same in every syntax.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Doc {
    /// An operator's key, as a document spells it: `%`, `var`.
    Key(String),
    /// An operation of its operands in an array: `{"floor_mod": [x, y]}`,
    /// `{"val": ["visit", "sbp"]}`.
    Operation {
        /// The operator's key.
        op: String,
        /// The operands.
        operands: Vec<DocOperand>,
    },
}

impl Doc {
    fn text(&self) -> String {
        use crate::layout::quote;
        match self {
            Doc::Key(k) => k.clone(),
            Doc::Operation { op, operands } => {
                let operands: Vec<String> = operands
                    .iter()
                    .map(|o| match o {
                        DocOperand::Placeholder(p) => (*p).to_string(),
                        DocOperand::Str(t) => quote(t),
                    })
                    .collect();
                format!("{{{}: [{}]}}", quote(op), operands.join(", "))
            }
        }
    }
}

/// A typed part of a fault's subject, expected, found, or hint.
#[derive(Debug, Clone, PartialEq)]
pub enum Part {
    /// Words of the core, the same in every syntax, without code.
    Words(&'static str),
    /// An operator of the dialect, as rule text writes it: an infix operator
    /// bare (`==`) and a function with `()` (`n_chars()`).
    Op(Operator),
    /// An expression of the dialect, as rule text writes it.
    Expr(Box<Logic>),
    /// An example of the dialect.
    Example(Example),
    /// A call of R8, as the host writes it: `rule(b, when = a)`.
    Call(Box<CallExpr>),
    /// A call that chooses columns by `each()`, and the call with their names that a host
    /// without `each()` writes.
    Choice(Box<[CallExpr; 2]>),
    /// The first phrase where the host has the function, by its qualified name
    /// ([`Syntax::has`]), and the second where it lacks it.
    Where(&'static str, Box<[Phrase; 2]>),
    /// A token of the dialect with one spelling: `.x`, `na.rm = TRUE`, `NA`.
    Token(&'static str),
    /// A name of a field, a column, a parameter, or an entry.
    Name(String),
    /// A type's qualified name, written as it is.
    TypeName(String),
    /// A function of R8 named in prose, by its qualified name (`R8::set`).
    Function(&'static str),
    /// A typed function, by its qualified name.
    TypedFunction(String),
    /// A static type of the dialect.
    Type(Ty),
    /// A count and its noun in the singular and in the plural.
    Count(usize, &'static str, &'static str),
    /// A whole number.
    Integer(i128),
    /// A number.
    Double(f64),
    /// A string constant.
    Str(String),
    /// A base type of a column, as a string of the host's word for it: `"string"` in r8 and
    /// `"character"` elsewhere.
    BaseType(String),
    /// Words about a type: those of a host with factors, and those of r8's text, whose types are
    /// `categorical` and `ordinal`.
    TypeWords([&'static str; 2]),
    /// A unit's name.
    Unit(String),
    /// Parts in a series, the last after the conjunction.
    Series(Vec<Part>, &'static str),
    /// The host's language.
    Host,
    /// A form of a document of a rule.
    Doc(Doc),
    /// A field type, written as the host's call of R8's type constructors
    /// where the type is a column's type or a vector or an option of one, and
    /// in R8's notation otherwise.
    FieldType(Box<FieldType>),
    /// A field type in R8's notation, with the number of a factor's levels
    /// where the member of the part, whether its column is `sensitive`, or the
    /// syntax withholds them ([`crate::ir::notation::column_notation`]).
    Notation(Box<FieldType>, bool),
    /// The field type of a declaration in R8's notation, whose levels every
    /// syntax writes ([`crate::ir::notation::notation`]).
    Declared(Box<FieldType>),
    /// A refusal that another part of the core words, such as the reason that
    /// the cells of a column do not read.
    Cause(String),
    /// The value that a user gave, in the host's words.
    Received(Box<crate::diagnostic::Received>),
    /// An action whose code a host alone has, worded with the host's code
    /// where it has some ([`crate::problem::action::HostAction::text`]).
    Action(crate::problem::action::HostAction),
    /// A named argument of a call, as the host writes it:
    /// `type = type_posixct(zone = "UTC")`.
    Argument(&'static str, Box<CallExpr>),
    /// The number of the items that a series leaves out: `3 others`.
    Others(usize),
    /// Parts written one after another, one item of a series.
    Group(Vec<Part>),
}

/// The part that names `n`.
pub fn name(n: impl Into<String>) -> Part {
    Part::Name(n.into())
}

/// The part of the typed function `q`.
pub fn typed(q: impl ToString) -> Part {
    Part::TypedFunction(q.to_string())
}

/// The part of `n` and its noun.
pub fn count(n: usize, one: &'static str, many: &'static str) -> Part {
    Part::Count(n, one, many)
}

/// The part of the expression `e`.
pub fn expr(e: &Logic) -> Part {
    Part::Expr(Box::new(e.clone()))
}

/// The part that writes the base type `t` of a column.
pub fn base_type(t: &str) -> Part {
    Part::BaseType(t.to_string())
}

/// The series of `items`, each written by `part`, joined by `conj`: the first
/// eight, then the number of the others.
pub fn series<'a>(
    items: impl IntoIterator<Item = &'a str>,
    conj: &'static str,
    part: fn(&str) -> Part,
) -> Part {
    let mut kept = Vec::new();
    let mut total = 0;
    for item in items {
        if kept.len() < LISTED {
            kept.push(part(item));
        }
        total += 1;
    }
    if total > kept.len() {
        kept.push(Part::Others(total - kept.len()));
    }
    Part::Series(kept, conj)
}

/// The series of the names `items`, joined by `conj` ([`series`]).
pub fn names<'a>(items: impl IntoIterator<Item = &'a str>, conj: &'static str) -> Part {
    series(items, conj, |n| name(n))
}

/// The series of the strings `items`, joined by `conj` ([`series`]).
pub fn strings<'a>(items: impl IntoIterator<Item = &'a str>, conj: &'static str) -> Part {
    series(items, conj, |n| Part::Str(n.to_string()))
}

impl Part {
    /// The part in a hint: an expression as code that the host's user writes
    /// ([`super::text::as_code`]). A name and a constant alone stand as in a sentence.
    fn write_hint(&self, s: &dyn Syntax, out: &mut String) {
        match self {
            Part::Expr(e) if matches!(&**e, Logic::Call { .. }) => {
                let code = super::text::as_code(&super::text::shown_in(e, s), s);
                out.push_str(&crate::message::in_backticks(&code));
            }
            Part::Group(parts) => parts.iter().for_each(|p| p.write_hint(s, out)),
            Part::Where(q, p) => out.push_str(&p[usize::from(!s.has(q))].hint(s)),
            p => p.write(s, out),
        }
    }

    fn write(&self, s: &dyn Syntax, out: &mut String) {
        let ticked = |out: &mut String, t: &str| {
            out.push_str(&crate::message::in_backticks(t));
        };
        match self {
            Part::Words(w) => {
                debug_assert!(!w.contains('`'), "code in the words of a fault: {w}");
                out.push_str(w);
            }
            Part::Op(op) => ticked(out, &super::text::operator_in(*op, s)),
            Part::Expr(e) => ticked(out, &super::text::shown_in(e, s)),
            Part::Example(x) => ticked(out, &x.text(s)),
            Part::Call(c) => ticked(out, &s.call(c)),
            Part::Choice(c) => ticked(out, &s.call(&c[usize::from(!s.has("R8::each"))])),
            Part::Where(q, p) => out.push_str(&p[usize::from(!s.has(q))].text(s)),
            Part::Token(t) => ticked(out, t),
            Part::Name(n) => out.push_str(&s.name(n)),
            Part::TypeName(q) => ticked(out, q),
            Part::Function(q) => ticked(out, &s.function(q)),
            Part::TypedFunction(q) => ticked(out, &s.function(q)),
            Part::Type(t) => out.push_str(&t.describe_in(s)),
            Part::Count(n, one, many) => {
                out.push_str(&n.to_string());
                out.push(' ');
                out.push_str(if *n == 1 { one } else { many });
            }
            Part::Integer(i) => out.push_str(&i.to_string()),
            Part::Double(x) => out.push_str(&s.lit(&Lit::Num(*x))),
            Part::Str(t) => out.push_str(&string_literal(s, t)),
            Part::BaseType(t) => {
                let word = match s.has_type_text() {
                    true => crate::ir::type_text::base_type_word(t),
                    false => t.as_str(),
                };
                out.push_str(&string_literal(s, word));
            }
            Part::TypeWords(of) => out.push_str(of[usize::from(s.has_type_text())]),
            Part::Unit(u) => ticked(out, u),
            Part::Series(parts, conj) => {
                let items: Vec<String> = parts
                    .iter()
                    .map(|p| {
                        let mut t = String::new();
                        p.write(s, &mut t);
                        t
                    })
                    .collect();
                out.push_str(&crate::problem::series(&items, conj));
            }
            Part::Host => out.push_str(s.host()),
            Part::Doc(d) => ticked(out, &d.text()),
            Part::FieldType(t) => ticked(
                out,
                &crate::diagnostic::call::field_type(t)
                    .map_or_else(|| crate::ir::notation::notation(t, s), |c| s.call_line(&c)),
            ),
            Part::Notation(t, sensitive) => {
                out.push_str(&crate::ir::notation::column_notation(t, *sensitive, s));
            }
            Part::Declared(t) => out.push_str(&crate::ir::notation::notation(t, s)),
            Part::Cause(c) => out.push_str(c),
            Part::Received(r) => out.push_str(&r.words(s)),
            Part::Action(a) => out.push_str(&a.text(s)),
            Part::Argument(n, value) => ticked(out, &named_argument(s, n, value)),
            Part::Others(n) => out.push_str(&crate::problem::others(*n)),
            Part::Group(parts) => {
                for p in parts {
                    p.write(s, out);
                }
            }
        }
    }
}

impl Part {
    /// Whether the part's text begins with code or a name, whose letters are the
    /// user's.
    fn opens_with_code(&self) -> bool {
        match self {
            Part::Op(_)
            | Part::Expr(_)
            | Part::Example(_)
            | Part::Call(_)
            | Part::Choice(_)
            | Part::Token(_)
            | Part::Name(_)
            | Part::TypeName(_)
            | Part::Function(_)
            | Part::TypedFunction(_)
            | Part::FieldType(_)
            | Part::Str(_)
            | Part::BaseType(_)
            | Part::Unit(_)
            | Part::Doc(_)
            | Part::Argument(..) => true,
            Part::Series(parts, _) | Part::Group(parts) => {
                parts.first().is_some_and(Part::opens_with_code)
            }
            Part::Where(_, parts) => parts.iter().any(Phrase::opens_with_code),
            _ => false,
        }
    }
}

impl From<&'static str> for Part {
    fn from(w: &'static str) -> Part {
        Part::Words(w)
    }
}

impl From<Operator> for Part {
    fn from(op: Operator) -> Part {
        Part::Op(op)
    }
}

impl From<&Ty> for Part {
    fn from(t: &Ty) -> Part {
        Part::Type(t.clone())
    }
}

impl From<&FieldType> for Part {
    fn from(t: &FieldType) -> Part {
        Part::FieldType(Box::new(t.clone()))
    }
}

impl From<Example> for Part {
    fn from(x: Example) -> Part {
        Part::Example(x)
    }
}

/// A subject, an expectation, a finding, or a hint: typed parts in order.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct Phrase(pub Vec<Part>);

/// The phrase of the parts given, each converted by `Part::from`.
macro_rules! phrase {
    ($($p:expr),* $(,)?) => {
        $crate::rules::fault::Phrase(vec![$($crate::rules::fault::Part::from($p)),*])
    };
}
pub(crate) use phrase;

/// The phrase of `parts`, in their order.
pub fn phrase_of<const N: usize>(parts: [Part; N]) -> Phrase {
    Phrase(parts.into())
}

/// `(subject, verb, expected) -> fault`: a wrong form of the text, by
/// [`Fault::required()`]: "`subject` must be `expected`".
pub fn must(subject: impl Into<Phrase>, verb: &'static str, expected: impl Into<Phrase>) -> Fault {
    Fault::required(Shape::Form, subject, verb, expected)
}

/// The part that shows `text`, code of r8, as it is written.
pub fn code(text: &str) -> Part {
    Part::Call(Box::new(source(text)))
}

impl Phrase {
    /// The phrase's text in the syntax `s`.
    pub fn text(&self, s: &dyn Syntax) -> String {
        let mut out = String::new();
        for p in &self.0 {
            p.write(s, &mut out);
        }
        out
    }
}

impl Phrase {
    /// [`Phrase::text`] of a hint, whose expressions are code that the user writes.
    fn hint(&self, s: &dyn Syntax) -> String {
        let mut out = String::new();
        for p in &self.0 {
            p.write_hint(s, &mut out);
        }
        out
    }

    /// Whether the phrase begins with code or a name ([`Part::opens_with_code`]).
    fn opens_with_code(&self) -> bool {
        self.0.first().is_some_and(Part::opens_with_code)
    }
}

impl<T: Into<Part>> From<T> for Phrase {
    fn from(p: T) -> Phrase {
        Phrase(vec![p.into()])
    }
}

/// What a rule's expression gets wrong.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum Fault {
    /// A name that is none of the names where it is looked up.
    Unknown {
        /// The name, as the expression writes it.
        name: String,
        /// Where the name is looked up.
        among: Among,
        /// The first names there, at most eight, which Expected lists; empty
        /// where none are listed, as the levels of a sensitive column.
        known: Vec<String>,
        /// The number of the names there.
        total: usize,
        /// The name there nearest to `name`.
        nearest: Option<String>,
    },
    /// A part of the expression other than what its place takes. The sentence
    /// is `subject must verb expected, not found; hint`.
    Wrong {
        /// The fault's shape.
        shape: Shape,
        /// The operator, operand, or part that the sentence is about.
        subject: Phrase,
        /// The verb of the sentence with its "must", such as `must take`.
        verb: &'static str,
        /// What the place takes, such as `a string`.
        expected: Phrase,
        /// What the expression holds, such as `a number`.
        found: Option<Phrase>,
        /// How to write the expression instead.
        hint: Option<Phrase>,
        /// Whether every message leaves out the lines Expected and Received, which
        /// would repeat the sentence: set by [`Fault::required()`].
        is_whole: bool,
    },
    /// A function that its place in the expression does not take. The sentence is
    /// `what is not available place; hint`.
    Unavailable {
        /// The function, such as `map()`.
        what: Phrase,
        /// The place, such as `in a rule`.
        place: &'static str,
        /// How to write the expression instead.
        hint: Phrase,
    },
    /// A comparison with the missing constant, which is missing whatever the other
    /// operand is, or with the constant `NaN`, which is false for every number, and true
    /// by `!=`. The hint is the test of such a value, `is_missing(crp)` or `is_nan(crp)`.
    ComparesMissing {
        /// Whether the constant is `NaN`.
        is_nan: bool,
        /// The comparison.
        op: Operator,
        /// The other operand, or `x` where that is a constant too.
        other: Box<Logic>,
        /// Where the comparison stands.
        place: ExprPlace,
        /// Whether the expression reads the columns of a table.
        is_of_rows: bool,
    },
    /// A field read of a value whose type has none, such as `crp.unit` of a
    /// number.
    NoFields {
        /// The value, as the expression reads it.
        of: Phrase,
        /// Its type.
        held: Phrase,
        /// The name of the field.
        name: String,
    },
    /// A form of a document of a rule that the reader refuses.
    Read(ReadFault),
    /// An expression over arrays that gives no value, with the error of its evaluation.
    NoValue(Box<super::EvalError>),
}

impl Fault {
    /// An unknown name among `known`, with the nearest of them; the fault
    /// keeps the first eight names and their number.
    pub fn unknown<'a>(
        name: &str,
        among: Among,
        known: impl IntoIterator<Item = &'a str>,
    ) -> Fault {
        Fault::unknown_near(name, among, known, true)
    }

    /// The fault of [`Fault::unknown()`], which names the nearest where
    /// `seeks_nearest`: the search reads every name.
    pub(crate) fn unknown_near<'a>(
        name: &str,
        among: Among,
        known: impl IntoIterator<Item = &'a str>,
        seeks_nearest: bool,
    ) -> Fault {
        let near = seeks_nearest
            && !matches!(
                among,
                Among::Levels(_) | Among::Names(_) | Among::Operators | Among::Functions
            );
        let mut kept = Vec::new();
        let mut total = 0;
        let names = known.into_iter().inspect(|k| {
            if kept.len() < LISTED {
                kept.push(k.to_string());
            }
            total += 1;
        });
        let nearest = if near {
            let near = match among {
                Among::Columns => crate::name::nearest_column(name, names),
                _ => crate::name::nearest(name, names),
            };
            near.map(str::to_string)
        } else {
            names.for_each(drop);
            None
        };
        Fault::Unknown {
            name: name.to_string(),
            among,
            known: kept,
            total,
            nearest,
        }
    }

    /// A text that is none of the `levels` of the factor column `column`. The fault
    /// of a `sensitive` column holds their number alone.
    pub(crate) fn unknown_level(
        name: &str,
        column: &str,
        levels: &[Box<str>],
        sensitive: bool,
    ) -> Fault {
        let among = Among::Levels(column.to_string());
        let mut fault = Fault::unknown(name, among, levels.iter().map(|l| &**l));
        if let Fault::Unknown { known, .. } = &mut fault
            && sensitive
        {
            known.clear();
        }
        fault
    }

    /// A text that is none of `names`, those that `op` gives, such as `weekday_name()`.
    pub(crate) fn unknown_name(name: &str, op: Operator, names: &[&str]) -> Fault {
        Fault::unknown(name, Among::Names(op), names.iter().copied())
    }

    /// A fault of the shape `shape`: `subject verb expected`, whose `verb` begins
    /// with "must". For a wrong type, count, or place, whose lines Expected and
    /// Received help the reader where a message lists several faults.
    pub fn wrong(
        shape: Shape,
        subject: impl Into<Phrase>,
        verb: &'static str,
        expected: impl Into<Phrase>,
    ) -> Fault {
        debug_assert!(verb.starts_with("must "), "a requirement: {verb}");
        Fault::Wrong {
            shape,
            subject: subject.into(),
            verb,
            expected: expected.into(),
            found: None,
            hint: None,
            is_whole: false,
        }
    }

    /// The fault of [`Fault::wrong()`] without the lines Expected and Received in
    /// any message. For a wrong form of the text, where the lines would repeat the
    /// sentence.
    pub fn required(
        shape: Shape,
        subject: impl Into<Phrase>,
        verb: &'static str,
        expected: impl Into<Phrase>,
    ) -> Fault {
        let mut fault = Fault::wrong(shape, subject, verb, expected);
        if let Fault::Wrong { is_whole, .. } = &mut fault {
            *is_whole = true;
        }
        fault
    }

    /// The fault with what the expression holds.
    pub fn found(mut self, what: impl Into<Phrase>) -> Fault {
        if let Fault::Wrong { found, .. } = &mut self {
            *found = Some(what.into());
        }
        self
    }

    /// The fault with how to write the expression instead.
    pub fn hint(self, text: impl Into<Phrase>) -> Fault {
        self.hint_of(Some(text.into()))
    }

    /// The fault with the hint `text`, where there is one.
    pub fn hint_of(mut self, text: Option<Phrase>) -> Fault {
        if let Fault::Wrong { hint, .. } = &mut self
            && let Some(t) = text.filter(|t| !t.0.is_empty())
        {
            *hint = Some(t);
        }
        self
    }

    /// The sentence of the fault in the syntax `s`.
    pub fn sentence(&self, s: &dyn Syntax) -> String {
        match self {
            Fault::Unknown {
                name,
                among,
                known,
                total,
                nearest,
            } => {
                let near = |of: &str| {
                    nearest
                        .as_ref()
                        .map(|n| format!("; the nearest {of} is {}", s.name(n)))
                        .unwrap_or_default()
                };
                let n = s.name(name);
                match among {
                    Among::Fields => format!("{n} is not a field in scope{}", near("field")),
                    Among::TypedParameters => {
                        format!("{n} is not a typed parameter{}", near("typed parameter"))
                    }
                    Among::Columns | Among::NamedColumns => {
                        format!("{n} is not a column of the table{}", near("column"))
                    }
                    Among::FieldColumns => {
                        format!("{n} is not a column of this table{}", near("column"))
                    }
                    Among::StructFields(q) => {
                        format!("{n} is not a field of `{q}`{}", near("field"))
                    }
                    Among::VariantFields(q) => format!("no variant of `{q}` has a field {n}"),
                    Among::Variants(q) => {
                        format!("{n} is not a variant of `{q}`{}", near("variant"))
                    }
                    Among::Functions => {
                        format!("`{}` is not a registered typed function", s.function(name))
                    }
                    Among::Parameters(q) => format!(
                        "`{}` has no parameter {n}{}",
                        s.function(q),
                        near("parameter")
                    ),
                    Among::Operators => match s.notation() {
                        Notation::R => format!(
                            "`{name}` is not an operator of R8 rules{}",
                            near("operator")
                        ),
                        Notation::R8 => {
                            format!("`{name}` is not a function of r8{}", near("function"))
                        }
                    },
                    Among::Names(op) => format!(
                        "{} is not a name that `{}` gives, which are {}",
                        string_literal(s, name),
                        super::text::operator_in(*op, s),
                        listed(among, known, *total, s)
                    ),
                    Among::Levels(c) if withholds_levels(known, s) => format!(
                        "{} is not one of the {} of {}",
                        string_literal(s, name),
                        pluralize(*total as u64, "level", "levels"),
                        s.name(c)
                    ),
                    Among::Levels(c) => format!(
                        "{} is not a level of {}, whose levels are {}",
                        string_literal(s, name),
                        s.name(c),
                        listed(among, known, *total, s)
                    ),
                }
            }
            Fault::Wrong {
                subject,
                verb,
                expected,
                found,
                hint,
                ..
            } => {
                let mut out = subject.text(s);
                out.push(' ');
                out.push_str(verb);
                out.push(' ');
                out.push_str(&expected.text(s));
                if let Some(f) = found {
                    // "`id` must be a number, not a string", and, of a clause,
                    // "... two numbers: `id` is a string, and `2` is a number".
                    let clause = f.0.iter().any(|p| matches!(p, Part::Words(" is ")));
                    out.push_str(if clause { ": " } else { ", not " });
                    out.push_str(&f.text(s));
                }
                if let Some(h) = hint {
                    out.push_str("; ");
                    out.push_str(&h.text(s));
                }
                out
            }
            Fault::Unavailable { hint, .. } => {
                format!("{}; {}", self.first_sentence(s), hint.text(s))
            }
            Fault::ComparesMissing { .. } => {
                let hint = self.hint_text(s).unwrap_or_default();
                format!("{}; {hint}", self.first_sentence(s))
            }
            Fault::NoFields { of, held, name } => format!(
                "{} is {} and has no field {}",
                of.text(s),
                held.text(s),
                s.name(name)
            ),
            Fault::Read(r) => r.fault().sentence(s),
            Fault::NoValue(e) => e.sentence(s),
        }
    }

    /// The sentence of a fault that states a requirement of the expression, as
    /// `subject must be expected`, without its hint: a message prints it in
    /// place of the lines Expected and Received. `None` for another fault.
    pub fn requirement(&self, s: &dyn Syntax) -> Option<String> {
        let Fault::Wrong { is_whole: true, .. } = self else {
            let is_whole = matches!(
                self,
                Fault::Unavailable { .. } | Fault::ComparesMissing { .. }
            );
            return is_whole.then(|| self.first_sentence(s));
        };
        let mut bare = self.clone();
        if let Fault::Wrong { hint, .. } = &mut bare {
            *hint = None;
        }
        Some(bare.sentence(s))
    }

    /// `fault -> sentence`: the fault as the first sentence of a message, without
    /// its final period: the column that the table lacks, or what a part of the
    /// expression must be, with what the expression holds. The hint of the
    /// fault is a suggestion of that message ([`Fault::hint_text`]).
    pub fn first_sentence(&self, s: &dyn Syntax) -> String {
        match self {
            Fault::Unknown {
                name,
                among: Among::Columns | Among::NamedColumns | Among::FieldColumns,
                ..
            } => format!("the table has no column {}", s.name(name)),
            Fault::Unknown { .. } => {
                let mut bare = self.clone();
                if let Fault::Unknown { nearest, .. } = &mut bare {
                    *nearest = None;
                }
                bare.sentence(s)
            }
            Fault::Wrong { .. } => {
                let mut bare = self.clone();
                if let Fault::Wrong { hint, .. } = &mut bare {
                    *hint = None;
                }
                bare.sentence(s)
            }
            Fault::Unavailable { what, place, .. } => {
                format!("{} is not available {place}", what.text(s))
            }
            Fault::ComparesMissing {
                is_nan: true, op, ..
            } => {
                let nan = Part::Double(f64::NAN);
                match op {
                    Operator::StrictNe => phrase![
                        "a comparison with ",
                        nan,
                        " by ",
                        *op,
                        " is true for every number"
                    ],
                    _ => phrase!["a comparison with ", nan, " is false for every number"],
                }
                .text(s)
            }
            Fault::ComparesMissing {
                place, is_of_rows, ..
            } => {
                let missing = Part::Expr(Box::new(Logic::Null));
                let always = match (place, is_of_rows) {
                    (ExprPlace::Filter, true) => " is missing in every row, so no row is kept",
                    (_, true) => " is missing in every row",
                    _ => " is always missing",
                };
                phrase!["a comparison with ", missing, always].text(s)
            }
            Fault::NoFields { .. } => self.sentence(s),
            Fault::Read(r) => r.fault().first_sentence(s),
            Fault::NoValue(e) => e.sentence(s),
        }
    }

    /// `text -> text`: `text`, which begins as the fault's sentence does, as the
    /// start of a sentence: with a capital first letter, except where it begins with
    /// code. Code that holds a backtick has no backticks around it, as
    /// ``min(`Date Egg`)``, so that a capital would change the user's code.
    pub fn capitalized(&self, text: &str) -> String {
        let opens_with_code = match self {
            Fault::Wrong { subject, .. } => subject.opens_with_code(),
            Fault::Unavailable { what, .. } => what.opens_with_code(),
            Fault::NoFields { of, .. } => of.opens_with_code(),
            Fault::Read(r) => return r.fault().capitalized(text),
            Fault::Unknown { .. } | Fault::NoValue(_) | Fault::ComparesMissing { .. } => false,
        };
        match opens_with_code {
            true => text.to_string(),
            false => crate::message::capitalized(text),
        }
    }

    /// What the place takes, the line Expected of the fault's item.
    pub fn expected(&self, s: &dyn Syntax) -> String {
        match self {
            Fault::Unknown {
                among,
                known,
                total,
                ..
            } => {
                let what = match among {
                    Among::Fields => "a field in scope".to_string(),
                    Among::TypedParameters => "a typed parameter".to_string(),
                    Among::Columns | Among::NamedColumns | Among::FieldColumns => {
                        "a column of the table".to_string()
                    }
                    Among::StructFields(q) => format!("a field of `{q}`"),
                    Among::VariantFields(q) => format!("a field of a variant of `{q}`"),
                    Among::Variants(q) => format!("a variant of `{q}`"),
                    Among::Functions => "a registered typed function".to_string(),
                    Among::Parameters(q) => format!("a parameter of `{}`", s.function(q)),
                    Among::Operators => "an operator of R8 rules".to_string(),
                    Among::Levels(c) if withholds_levels(known, s) => {
                        let levels = pluralize(*total as u64, "level", "levels");
                        return format!("one of the {levels} of {}", s.name(c));
                    }
                    Among::Levels(c) => format!("a level of {}", s.name(c)),
                    Among::Names(op) => {
                        format!("a name that `{}` gives", super::text::operator_in(*op, s))
                    }
                };
                if known.is_empty() {
                    return what;
                }
                format!("{what}: {}", listed(among, known, *total, s))
            }
            Fault::Wrong { expected, .. } => expected.text(s),
            Fault::Unavailable { hint, .. } => hint.text(s),
            Fault::ComparesMissing { .. } => "a comparison of two values".to_string(),
            Fault::NoFields { .. } => "a struct, a table, or a map".to_string(),
            Fault::Read(r) => r.fault().expected(s),
            Fault::NoValue(_) => "an expression with a value".to_string(),
        }
    }

    /// What the expression holds, the line Received of the fault's item.
    pub fn received(&self, s: &dyn Syntax) -> String {
        match self {
            Fault::Unknown {
                name,
                among: Among::Levels(_) | Among::Names(_),
                ..
            } => string_literal(s, name),
            Fault::Unknown {
                name,
                among: Among::Operators,
                ..
            } => format!("`{name}`"),
            Fault::Unknown { name, .. } => s.name(name),
            Fault::Wrong { subject, found, .. } => found.as_ref().unwrap_or(subject).text(s),
            Fault::Unavailable { what, .. } => what.text(s),
            Fault::ComparesMissing { is_nan: true, .. } => phrase![Part::Double(f64::NAN)].text(s),
            Fault::ComparesMissing { .. } => phrase![expr(&Logic::Null)].text(s),
            Fault::NoFields { held, .. } => held.text(s),
            Fault::Read(r) => r.fault().received(s),
            Fault::NoValue(e) => e.sentence(s),
        }
    }

    /// The hint after the sentence, in the syntax `s`.
    pub fn hint_text(&self, s: &dyn Syntax) -> Option<String> {
        match self {
            Fault::Wrong { hint, .. } => hint.as_ref().map(|h| h.hint(s)),
            Fault::Unavailable { hint, .. } => Some(hint.hint(s)),
            Fault::ComparesMissing {
                is_nan: true,
                op: comparison,
                other,
                ..
            } => {
                let is_nan = op(Operator::IsNan, vec![(**other).clone()]);
                let hint = match comparison {
                    Operator::StrictNe => phrase![
                        "to find the values that are not NaN, write ",
                        expr(&op(Operator::Not, vec![is_nan]))
                    ],
                    _ => phrase!["to find the values that are NaN, write ", expr(&is_nan)],
                };
                Some(hint.hint(s))
            }
            Fault::ComparesMissing {
                is_nan: false,
                op: comparison,
                other,
                place,
                is_of_rows,
            } => {
                let is_missing = op(Operator::IsNa, vec![(**other).clone()]);
                let hint = match comparison {
                    // A field of a value can be absent or missing.
                    _ if *place == ExprPlace::Rule && !is_of_rows => phrase![
                        Operator::IsNull,
                        " tests an absent field, and ",
                        Operator::IsNa,
                        " a missing value",
                    ],
                    Operator::StrictNe => {
                        let present = op(Operator::Not, vec![is_missing]);
                        phrase![
                            "to find the values that are not missing, write ",
                            expr(&present)
                        ]
                    }
                    _ => phrase!["to find the missing values, write ", expr(&is_missing)],
                };
                Some(hint.hint(s))
            }
            Fault::Unknown { .. } | Fault::NoFields { .. } | Fault::NoValue(_) => None,
            Fault::Read(r) => r.fault().hint_text(s),
        }
    }

    /// The name the expression writes and the nearest name, which a rename of
    /// the expression's name gives.
    pub fn nearest(&self) -> Option<(&str, &str)> {
        match self {
            Fault::Unknown { name, nearest, .. }
            | Fault::Read(ReadFault::Operator {
                operator: name,
                nearest,
            }) => nearest.as_deref().map(|n| (name.as_str(), n)),
            Fault::Wrong { .. }
            | Fault::Unavailable { .. }
            | Fault::ComparesMissing { .. }
            | Fault::NoFields { .. }
            | Fault::Read(_)
            | Fault::NoValue(_) => None,
        }
    }

    /// Whether the fault is a name that is no column of the table, which the
    /// host may hold as a variable of its own.
    pub fn is_unknown_column(&self) -> Option<&str> {
        match self {
            Fault::Unknown {
                name,
                among: Among::Columns,
                ..
            } => Some(name),
            _ => None,
        }
    }

    /// The name that is no field in scope, no typed parameter, and no column
    /// of the table, which may be a variable of the caller: a name that
    /// begins with a letter and holds letters, digits, underscores, and dots.
    pub fn variable(&self) -> Option<&str> {
        match self {
            Fault::Unknown {
                name,
                among: Among::Fields | Among::TypedParameters | Among::Columns,
                ..
            } => {
                let mut chars = name.chars();
                let valid = chars.next().is_some_and(|c| c.is_ascii_alphabetic())
                    && chars.all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '.');
                valid.then_some(name.as_str())
            }
            _ => None,
        }
    }
}

/// Whether a message gives the levels of a factor by their number: those of a sensitive
/// column, of which the fault holds none, and all where `s` hides values, since the levels
/// of a column may come from its data.
fn withholds_levels(known: &[String], s: &dyn Syntax) -> bool {
    known.is_empty() || crate::problem::hides_content(s)
}

/// The names `known` of `total` as Expected lists them: a level as a string,
/// another name as the host writes it, and the number of the others.
fn listed(among: &Among, known: &[String], total: usize, s: &dyn Syntax) -> String {
    let mut items: Vec<String> = known
        .iter()
        .take(LISTED)
        .map(|n| match among {
            Among::Levels(_) | Among::Names(_) => string_literal(s, n),
            _ => s.name(n),
        })
        .collect();
    if total > items.len() {
        items.push(format!(
            "and {}",
            crate::problem::others(total - items.len())
        ));
    }
    items.join(", ")
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::Neutral;

    #[test]
    fn code_at_the_start_of_a_sentence_keeps_its_letters() {
        let start = |f: Fault| f.capitalized(&f.sentence(&Neutral));
        // Code that holds a backtick has none around it, and parentheses where
        // neither a name nor a call shows its end.
        let least = "min(`Date Egg`)";
        assert_eq!(
            start(must(code(least), "must be", "a number")),
            "min(`Date Egg`) must be a number"
        );
        assert_eq!(
            start(must(code("age - min(`Date Egg`)"), "must be", "a number")),
            "(age - min(`Date Egg`)) must be a number"
        );
        let inside = must(
            phrase!["the first argument of ", code(least)],
            "must be",
            "a number",
        );
        assert_eq!(
            start(inside),
            "The first argument of min(`Date Egg`) must be a number"
        );
        assert_eq!(
            start(must(code("min(age)"), "must be", "a number").found(code(least))),
            "`min(age)` must be a number, not min(`Date Egg`)"
        );
        assert_eq!(
            start(Fault::Unavailable {
                what: code(least).into(),
                place: "in a rule",
                hint: phrase!["write a number"],
            }),
            "min(`Date Egg`) is not available in a rule; write a number"
        );
    }

    #[test]
    fn an_unknown_column_names_the_nearest_and_lists_the_columns() {
        let f = Fault::unknown("wieght", Among::Columns, ["weight", "height", "sex"]);
        assert_eq!(
            f.sentence(&Neutral),
            "`wieght` is not a column of the table; the nearest column is `weight`"
        );
        assert_eq!(
            f.expected(&Neutral),
            "a column of the table: `weight`, `height`, `sex`"
        );
        assert_eq!(f.received(&Neutral), "`wieght`");
    }

    #[test]
    fn a_wrong_operand_states_what_it_takes_and_found() {
        let f = Fault::wrong(Shape::Operand, Operator::Nchar, "must take", "a string").found(
            &Ty::Number {
                unit: None,
                exact: false,
                int: false,
            },
        );
        assert_eq!(
            f.sentence(&Neutral),
            "`n_chars()` must take a string, not a number"
        );
        assert_eq!(f.expected(&Neutral), "a string");
        assert_eq!(f.received(&Neutral), "a number");
    }

    /// The first ten unknown names of a call name the nearest, whose search reads
    /// every name.
    #[test]
    fn ten_unknown_names_of_a_call_seek_the_nearest() {
        let scope = crate::rules::compile::Nearest::default();
        let near = |_| {
            let seeks = scope.seeks_next();
            let f = Fault::unknown_near("agee", Among::Columns, ["age"], seeks);
            f.nearest().is_some()
        };
        assert_eq!((0..15).filter(|i| near(*i)).count(), 10);
    }

    /// Every fault states a requirement in its first sentence; the constructor
    /// alone decides whether a message leaves Expected and Received out.
    #[test]
    fn a_fault_that_stands_alone_leaves_the_lists_out() {
        type New = fn(Shape, Operator, &'static str, &'static str) -> Fault;
        let sentence = "`n_chars()` must take a string, not a number";
        for (new, alone) in [
            (Fault::wrong as New, None),
            (Fault::required as New, Some(sentence.to_string())),
        ] {
            let f = new(Shape::Operand, Operator::Nchar, "must take", "a string");
            let f = f.found("a number").hint("write a string");
            assert_eq!(f.first_sentence(&Neutral), sentence);
            assert_eq!(f.requirement(&Neutral), alone);
        }
    }

    #[test]
    #[cfg(debug_assertions)]
    #[should_panic(expected = "a requirement: takes")]
    fn a_verb_without_must_is_no_requirement() {
        Fault::wrong(Shape::Operand, Operator::Nchar, "takes", "a string");
    }

    /// An infix operator is written bare, and a function of the dialect with
    /// `()`, in its spelling of rule text.
    #[test]
    fn an_operator_is_written_as_rule_text_writes_it() {
        let f = Fault::wrong(
            Shape::Operand,
            Operator::StrictEq,
            "must compare",
            "two numbers",
        )
        .hint(phrase![Operator::IsNa, " tests a missing cell"]);
        assert_eq!(
            f.sentence(&Neutral),
            "`==` must compare two numbers; `is_missing()` tests a missing cell"
        );
    }

    /// A fault of a name among many columns keeps eight of them and their
    /// number, and the nearest among all of them.
    #[test]
    fn expected_lists_eight_names_and_counts_the_others() {
        let names: Vec<String> = (1..=100_000).map(|i| format!("c{i}")).collect();
        let f = Fault::unknown("c99999x", Among::Columns, names.iter().map(String::as_str));
        let Fault::Unknown {
            known,
            total,
            nearest,
            ..
        } = &f
        else {
            unreachable!()
        };
        assert_eq!((known.len(), *total), (8, 100_000));
        assert_eq!(nearest.as_deref(), Some("c99999"));
        assert!(
            f.expected(&Neutral).ends_with("`c8`, and 99992 others"),
            "{}",
            f.expected(&Neutral)
        );
    }

    /// The examples of the dialect are written by the writer of rule text,
    /// and a function of R8 through the host's syntax.
    #[test]
    fn the_examples_are_rule_text() {
        let r = crate::problem::r::RSyntax;
        assert_eq!(Example::MeanNaRm.text(&r), "mean(x, na.rm = TRUE)");
        assert_eq!(Example::Quantile90.text(&r), "q90 = quantile(x, 0.9)");
        assert_eq!(Example::Tolerance.text(&r), "abs(a - b) <= 1e-9");
        assert_eq!(Example::MedianEach.text(&r), "calc(median(each()))");
        assert_eq!(Example::Ratio.text(&r), "ratio = calc(a / b)");
        assert_eq!(Example::FloorMod.text(&r), "x %% y");
        assert_eq!(Example::InBounds.text(&r), "in_bounds(p, n)");
        assert_eq!(Example::IsVariant.text(&r), "is_variant(x, \"Variant\")");
        assert_eq!(Example::MedianEach.text(&Neutral), "calc(median(each()))");
    }

    /// A name of another host's form is the variable of a suggestion; a name
    /// of no such form is none.
    #[test]
    fn a_variable_is_an_unknown_field_or_column_of_a_name_s_form() {
        let f = Fault::unknown("hi", Among::Fields, ["lo"]);
        assert_eq!(f.variable(), Some("hi"));
        let g = Fault::unknown("a b", Among::Columns, ["lo"]);
        assert_eq!(g.variable(), None);
        let h = Fault::unknown("lo2", Among::StructFields("ns::S".into()), ["lo"]);
        assert_eq!(h.variable(), None);
    }
}
