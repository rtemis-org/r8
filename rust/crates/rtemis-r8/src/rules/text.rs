//! The text of an expression of the rule dialect, in the syntax that rules
//! are written in: `lo <= hi`, `length(x) == length(y)`, `kernel.gamma <= 10.0`
//! in r8's text, and `kernel$gamma <= 10` in R's.
//!
//! [`text_in`] writes binary operators infix between spaces, functions by
//! the host's names ([`Syntax::spelling`]), and constants as the host's
//! literals ([`Syntax::integer`], [`Syntax::double`], [`Syntax::string`]):
//! `1` and `1.0` in the host-neutral syntax, and `1L` and `1` in R, which
//! each reads back as an integer and a double. The notation of the host
//! ([`Syntax::notation`]) gives the other forms, matched exhaustively:
//!
//! - r8's text ([`Notation::R8`]), the host-neutral syntax, which r8's parser
//!   reads back to the same tree: `true`, `false`, and `missing`; `[a, b]`;
//!   `a.b`; `if a { b } else if c { d } else { e }`, with the nested form
//!   `else { if c { d } else { e } }`; `sum(x, skip_missing = true)`; and the
//!   parentheses that r8's precedence needs
//!   ([`rtemis_r8_parser::is_r8_parentheses_required`]), `(a in b) + c`.
//! - R's code ([`Notation::R`]): `TRUE`, `FALSE`, and `NA`; `c(a, b)`; `a$b`;
//!   `if (a) b else if (c) d else e`, with the nested form
//!   `else (if (c) d else e)`; `sum(x, na.rm = TRUE)`; and the parentheses of
//!   R's precedence (`?Syntax`), `a %in% b + c`.
//!
//! `na_rm` in every place other than the sole operand of an aggregate that
//! takes it ([`spelling::is_na_rm_allowed`]) is the function `na_rm(x)`,
//! which every reader refuses; an expression without such a form, such as
//! `<` of three operands, is the function of its operator's key in the
//! document form, `` `<`(a, b, c) ``, which every reader refuses; an `and`, an
//! `or`, a `+`, or a `*` of another count of operands than two is a function
//! of the host's name, `and(a, b, c)` in the host-neutral syntax and
//! `` `&&`(a, b, c) `` in R. A name of a field or a column that is not an
//! identifier of the host's rule text ([`Syntax::is_identifier`]) is written
//! in backticks, with a backslash before each backtick and backslash inside
//! it: in the host-neutral syntax `` `Sepal.Length` ``, `` `Age (years)` ``,
//! and `` `true` `` ([`crate::name::is_identifier`]), and in R a name that R
//! reads bare, such as `Sepal.Length`, bare.
//!
//! Every host writes the text of a rule and of a computed expression with this
//! writer and its own syntax ([`text_in`]), so that one rule has one text in
//! every print and message of a host; a document holds the host-neutral text
//! ([`text`]). The source of a rule in a generated file ([`source_in`]) is
//! the same text, with each branch of an `if` in braces, and refuses an
//! expression that the host's reader reads back to no rule.

use crate::ir::closure::{ELEMENT, text_name};
use crate::ir::logic::RESULT;
use crate::ir::{Closure, Element, FieldPath, Logic, Operator, Spelling};
use crate::problem::{Neutral, Notation, SUGGESTED, Syntax};
use crate::rules::r_meaning::as_r_writes;
use crate::rules::spelling::{self, Form};
use rtemis_r8_parser::named_arguments;

/// The text of `e` in the host-neutral syntax.
pub fn text(e: &Logic) -> String {
    text_in(e, &Neutral)
}

/// The text of `e` in the syntax `s`.
pub fn text_in(e: &Logic, s: &dyn Syntax) -> String {
    Writer::new(s, false).write(e)
}

/// [`text_in`] of an expression of a call, as the host's user writes it: in R, without the
/// `nan_to_missing()` that states R's meaning of a `NaN` ([`super::r_meaning`]).
pub(crate) fn call_text_in(e: &Logic, s: &dyn Syntax) -> String {
    match s.notation() {
        Notation::R => text_in(&as_r_writes(e), s),
        _ => text_in(e, s),
    }
}

/// `text`, an expression of r8's text, as code that the user of the syntax `s` writes:
/// `t"is_missing(crp)"` in Python, whose expression is a template string, and the text
/// itself elsewhere.
pub(crate) fn as_code(text: &str, s: &dyn Syntax) -> String {
    let template = s.template(&[text.to_string()], &[]);
    template.unwrap_or_else(|| text.to_string())
}

/// The most display columns of a text within an expression that a message writes.
const SHOWN_TEXT: usize = 100;

/// The values that a message writes of a list of more than [`SUGGESTED`].
const SHOWN_VALUES: usize = 5;

/// [`text_in`] as a message shows it: a list of more than [`SUGGESTED`] values as its
/// first five and `...`, and a text of more than 100 display columns cut to them, so
/// that a value of a program, `@sites` or `{sites}`, keeps the message short.
pub(crate) fn shown_in(e: &Logic, s: &dyn Syntax) -> String {
    Writer {
        short: true,
        ..Writer::new(s, false)
    }
    .write(e)
}

/// [`shown_in`] with `written`, the text of `condition` as its user wrote it,
/// in the place of each part of `e` that equals `condition`, in parentheses
/// where the operator around it takes them.
pub(crate) fn text_with(e: &Logic, condition: &Logic, written: &str, s: &dyn Syntax) -> String {
    Writer {
        written: Some((condition, written)),
        short: true,
        ..Writer::new(s, false)
    }
    .write(e)
}

/// `(expression, syntax) -> source`: the source of `e` in a file that the
/// host's reader runs, such as R's generated declarations: the text of
/// [`text_in`] with each branch of each `if` in braces, `if (a) { 1 } else
/// if (b) { 2 } else { 3 }` in R, the IR's nested form as a braced `if`,
/// `else { if (b) { 2 } else { 3 } }`, which the host's formatter keeps as it
/// is. An expression that [`text_in`] writes as a form that every reader
/// refuses is refused at its first place in the order of the operands: the
/// function of an operator's key (`` `<`(a, b, c) ``) and `na_rm(x)`.
pub fn source_in(e: &Logic, s: &dyn Syntax) -> Result<String, SourceRefusal> {
    let w = Writer::new(s, true);
    let t = w.write(e);
    match w.refused.get() {
        None => Ok(t),
        Some((at, cause)) => Err(SourceRefusal {
            at: pointer_to(e, at),
            cause,
        }),
    }
}

/// An expression that has no source in a host's syntax ([`source_in`]): its
/// first place below the expression, as a JSON Pointer, and its cause.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SourceRefusal {
    /// The JSON Pointer of the refused part below the expression, `""` for
    /// the expression itself.
    pub at: String,
    /// What the part is.
    pub cause: Unwritable,
}

/// A part of an expression that a host's reader reads back to no rule, so
/// that its source is refused ([`source_in`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Unwritable {
    /// An operator of a count of operands that the syntax writes in no form,
    /// such as `<` of three operands.
    NoForm {
        /// The operator.
        op: Operator,
        /// Its count of operands.
        operands: usize,
    },
    /// A typed function whose name, or the name of one of its arguments, is
    /// no string.
    CallName,
    /// A selection of columns with an argument that is no name and list.
    EachArgument,
    /// `na_rm` other than the sole operand of an aggregate that takes it.
    NaRm,
}

impl Unwritable {
    /// `(cause, syntax) -> noun`: the part in prose, in the syntax `s`:
    /// `` `<` of 3 operands ``.
    pub fn noun(self, s: &dyn Syntax) -> String {
        match self {
            Unwritable::NoForm { op, operands } => format!(
                "`{}` of {}",
                operator_in(op, s),
                crate::message::pluralize(
                    u64::try_from(operands).unwrap_or(u64::MAX),
                    "operand",
                    "operands"
                )
            ),
            Unwritable::CallName => {
                "a typed function whose name or an argument's name is not a string".to_string()
            }
            Unwritable::EachArgument => {
                "a selection of columns with an argument that is not a name and list".to_string()
            }
            Unwritable::NaRm => "`na_rm` other than the sole operand of an aggregate".to_string(),
        }
    }
}

/// `(expression, part) -> pointer`: the JSON Pointer of the part `at` of `e`,
/// found by its address: a call's operand below the call's key and its
/// position, `/</2`, and an array's item at its position.
fn pointer_to(e: &Logic, at: *const Logic) -> String {
    fn find(e: &Logic, at: *const Logic) -> Option<String> {
        if std::ptr::eq(e, at) {
            return Some(String::new());
        }
        match e {
            Logic::Array(items) => items
                .iter()
                .enumerate()
                .find_map(|(i, x)| find(x, at).map(|below| format!("/{i}{below}"))),
            Logic::Closure(c) => {
                find(c.body(), at).map(|below| format!("{}{below}", crate::ir::CLOSURE_BODY))
            }
            Logic::Call { op, args } => args.iter().enumerate().find_map(|(i, x)| {
                find(x, at).map(|below| {
                    format!("/{}/{i}{below}", crate::problem::pointer_token(op.as_str()))
                })
            }),
            _ => None,
        }
    }
    find(e, at).unwrap_or_default()
}

/// The writer of the text of an expression in a host's syntax and its
/// notation ([`Syntax::notation`]), and of its source where `source`
/// ([`source_in`]), which records the first part that it refuses.
struct Writer<'s> {
    s: &'s dyn Syntax,
    notation: Notation,
    source: bool,
    refused: std::cell::Cell<Option<(*const Logic, Unwritable)>>,
    /// An expression and its text as its user wrote it ([`text_with`]).
    written: Option<(&'s Logic, &'s str)>,
    /// Whether a long list and a long text are cut ([`shown_in`]).
    short: bool,
    /// The names of the elements of the closures around the part, the nearest last.
    elements: std::cell::RefCell<Vec<String>>,
}

/// `(expression, syntax) -> names`: the names that the text gives the elements of the
/// closure in the condition of the quantifier `e`, of the one in the condition of its
/// body, and so on.
pub(crate) fn element_names(e: &Logic, s: &dyn Syntax) -> Vec<String> {
    let mut names = Vec::new();
    let mut e = e;
    while let Logic::Call { args, .. } = e
        && let Some(Logic::Closure(c)) = args.get(1)
    {
        names.push(text_name(c, &names, s.notation() == Notation::R));
        e = c.body();
    }
    names
}

/// The precedence of R's comparisons, which take no comparison as an operand
/// without parentheses on either side: R's parser refuses `a < b < c`.
const COMPARISON: u8 = 5;

/// The precedence that the operand of `!` takes without parentheses in R,
/// that of R's prefix `-`: R reads `!a == b` as `!(a == b)` and r8 as
/// `(!a) == b`, so `!` before an operation looser than `^` writes it in
/// parentheses, `!(a == b)`, a text that both read alike; `!!a` takes none.
const NOT_OPERAND: u8 = 9;

/// The binding strength of an infix or prefix operator in R, after R's
/// `?Syntax`: a larger value binds more tightly.
fn precedence(op: Operator, unary: bool) -> Option<u8> {
    Some(match op {
        Operator::Pow => 10,
        Operator::Sub if unary => 9,
        Operator::In | Operator::Coalesce => 8,
        Operator::FloorMod | Operator::FloorDiv => 8,
        Operator::Mul | Operator::Div => 7,
        Operator::Add | Operator::Sub => 6,
        Operator::StrictEq
        | Operator::StrictNe
        | Operator::Lt
        | Operator::Le
        | Operator::Gt
        | Operator::Ge => COMPARISON,
        Operator::Not => 4,
        Operator::And => 3,
        Operator::Or => 2,
        _ => return None,
    })
}

/// Whether R's text writes `inner`, an operator of one operand where
/// `unary`, in parentheses as an operand of `outer`, of the form `form`, on
/// the right where `right`. The base of `^` takes a precedence above `^`'s
/// own and its exponent `^`'s own, since `^` groups from the right; the
/// operand of a prefix operator stands on no side. R's operators between `%`
/// bind alike and more tightly than arithmetic, which no name of them shows, so an
/// operation of two operands beside `%??%` takes parentheses. R's reader takes the
/// values of `a %??% b %??% c` in one chain, which groups from the right.
fn is_r_parentheses_required(
    outer: Operator,
    form: Form,
    inner: Operator,
    unary: bool,
    right: bool,
) -> bool {
    match (outer, inner) {
        (Operator::Coalesce, Operator::Coalesce) => return !right,
        (Operator::Coalesce, _) if !unary => return precedence(inner, false).is_some(),
        (Operator::In | Operator::FloorMod | Operator::FloorDiv, Operator::Coalesce) => {
            return true;
        }
        _ => {}
    }
    let (outer, right) = match (outer, form, right) {
        (Operator::Pow, _, false) => (11, false),
        (Operator::Pow, _, true) => (10, false),
        (Operator::Not, _, _) => (NOT_OPERAND, false),
        (op, Form::Prefix, _) => (precedence(op, true).unwrap_or(0), false),
        (op, _, right) => (precedence(op, false).unwrap_or(0), right),
    };
    precedence(inner, unary)
        .is_some_and(|p| p < outer || (p == outer && (right || outer == COMPARISON)))
}

/// The form in which r8's text writes `op` of `n` operands as an operand of
/// another operator: prefix or infix, or `None` for a call, which takes no
/// parentheses.
fn r8_form(op: Operator, n: usize) -> Option<Form> {
    match n {
        1 => rtemis_r8_parser::r8_spelling(op, Form::Prefix).map(|_| Form::Prefix),
        2 => rtemis_r8_parser::r8_spelling(op, Form::Infix).map(|_| Form::Infix),
        _ => None,
    }
}

/// The name of the operator `op` in prose, in the syntax `s`, as rule text
/// writes it: an infix or prefix operator bare (`==`, `!`), a function with
/// `()` (`nchar()`, `each()`), and `if` as itself; an operator that rule text
/// does not write by name, such as `val`, by its key in the document form.
pub fn operator_in(op: Operator, s: &dyn Syntax) -> String {
    match (
        s.spelling(op, Form::Infix),
        s.spelling(op, Form::Function),
        op,
    ) {
        (Some(i), _, _) => i.to_string(),
        (_, Some(f), _) => format!("{f}()"),
        (_, _, Operator::Not) => "!".to_string(),
        (_, _, Operator::If) => "if".to_string(),
        (_, _, Operator::Each) => "each()".to_string(),
        _ => op.as_str().to_string(),
    }
}

/// Whether `e` is `na_rm` of one or more operands.
fn is_na_rm(e: &Logic) -> bool {
    matches!(e, Logic::Call { op: Operator::NaRm | Operator::NaRmIf, args } if !args.is_empty())
}

/// The host-neutral literal of the double `x`, which r8's text reads back as
/// the double: its shortest exact digits, always with a fraction or an
/// exponent, so that no double reads as an integer. A whole number within
/// the range of an integer takes `.0` (`100.0`, `-3.0`); a whole number
/// beyond it is written by its digits and an exponent (`3e9`, `1.5e10`,
/// `1e21`), since its digits alone are an integer outside that range; any
/// other number is its text in ECMAScript's form (`0.05`, `1.5e-7`), an
/// exponent written without `+`. An infinity is `Inf` or `-Inf`, and `NaN` is itself.
pub(crate) fn double(x: f64) -> String {
    if !x.is_finite() {
        return crate::problem::number_text(x);
    }
    let t = crate::emit::number_text(x);
    if t.contains(['.', 'e']) {
        return t.replacen("e+", "e", 1);
    }
    if x.abs() <= f64::from(i32::MAX) {
        return format!("{t}.0");
    }
    let (sign, digits) = t.strip_prefix('-').map_or(("", t.as_str()), |d| ("-", d));
    let significant = digits.trim_end_matches('0');
    let (first, rest) = significant.split_at(1);
    let point = if rest.is_empty() { "" } else { "." };
    format!("{sign}{first}{point}{rest}e{}", digits.len() - 1)
}

/// The name `n` of a field or a column in the rule text of `s`: as it is where it
/// is an identifier ([`Syntax::is_identifier`]), and in backticks otherwise,
/// each backtick and backslash inside them after a backslash.
pub fn name(n: &str, s: &dyn Syntax) -> String {
    if s.is_identifier(n) {
        return n.to_string();
    }
    let mut out = String::with_capacity(n.len() + 2);
    out.push('`');
    for c in n.chars() {
        if c == '`' || c == '\\' {
            out.push('\\');
        }
        out.push(c);
    }
    out.push('`');
    out
}

/// The host-neutral literal of the string `s`, which r8's text reads back as
/// `s`: in double quotes, with `"`, `\`, a newline, a carriage return, a tab,
/// and U+0000 as `\"`, `\\`, `\n`, `\r`, `\t`, and `\0`, every other character
/// that a shown text escapes ([`crate::text::is_escaped`]) as `\u{...}` in
/// lowercase hexadecimal digits (`\u{7f}`), and every other character as it
/// is: the escapes that r8's text reads.
pub(crate) fn string(s: &str) -> String {
    use std::fmt::Write as _;
    let mut out = String::with_capacity(s.len() + 2);
    out.push('"');
    for c in s.chars() {
        let _ = match c {
            '"' => out.write_str("\\\""),
            '\\' => out.write_str("\\\\"),
            '\n' => out.write_str("\\n"),
            '\r' => out.write_str("\\r"),
            '\t' => out.write_str("\\t"),
            '\0' => out.write_str("\\0"),
            c if crate::text::is_escaped(c) => write!(out, "\\u{{{:x}}}", u32::from(c)),
            c => out.write_char(c),
        };
    }
    out.push('"');
    out
}

impl Writer<'_> {
    fn new<'a>(s: &'a dyn Syntax, source: bool) -> Writer<'a> {
        Writer {
            s,
            notation: s.notation(),
            source,
            refused: std::cell::Cell::new(None),
            written: None,
            short: false,
            elements: std::cell::RefCell::default(),
        }
    }

    /// The text of `e`, a call that has no form in the syntax of rules, for
    /// the cause `cause`: the function of its operator's key in the document
    /// form, `` `<`(a, b, c) ``, which every reader refuses; in the source,
    /// the record of the first such part, whose text is discarded.
    fn unwritable(&self, e: &Logic, cause: Unwritable) -> String {
        if self.source {
            if self.refused.get().is_none() {
                self.refused.set(Some((std::ptr::from_ref(e), cause)));
            }
            return String::new();
        }
        let Logic::Call { op, args } = e else {
            return String::new();
        };
        let parts: Vec<String> = args.iter().map(|x| self.write(x)).collect();
        format!("{}({})", self.name(op.as_str()), parts.join(", "))
    }

    /// The value of a branch of an `if`: in braces in the source, `{ 1 }`,
    /// and in the text the value in parentheses where it is an `if`
    /// ([`Writer::grouped_if`]).
    fn branch(&self, e: &Logic) -> String {
        if self.source {
            format!("{{ {} }}", self.write(e))
        } else {
            self.grouped_if(e)
        }
    }

    /// A name of a field or a column: as it is where it is an identifier of
    /// the host's rule text ([`Syntax::is_identifier`]), and in backticks
    /// otherwise, each backtick and backslash inside them after a backslash.
    fn name(&self, s: &str) -> String {
        name(s, self.s)
    }

    /// A path as its names joined by the notation's separator, `a.b` in r8
    /// and `a$b` in R: a first name `.result` as itself, and each other name by
    /// [`Writer::name`]. A session's value in a message is `@a.b`.
    fn path(&self, p: &FieldPath) -> String {
        if let Some(names) = p.session_names() {
            let names: Vec<String> = names.iter().map(|n| self.name(n)).collect();
            return format!("@{}", names.join("."));
        }
        if let Some(written) = p.item_text() {
            return written.to_string();
        }
        let parts: Vec<String> = p
            .names()
            .iter()
            .enumerate()
            .map(|(i, n)| {
                if i == 0 && &**n == RESULT {
                    n.to_string()
                } else {
                    self.name(n)
                }
            })
            .collect();
        parts.join(self.separator())
    }

    /// The mark between a value and its member.
    fn separator(&self) -> &'static str {
        match self.notation {
            Notation::R8 => ".",
            Notation::R => "$",
        }
    }

    /// The name of an element: `.x` as itself.
    fn element_name(&self, name: &str) -> String {
        match name {
            ELEMENT => name.to_string(),
            name => self.name(name),
        }
    }

    /// The element of a closure, by the name that the text gives it, and its members.
    fn element(&self, x: &Element) -> String {
        let around = self.elements.borrow();
        let given = around.iter().rev().nth(usize::from(x.depth()));
        let first = self.element_name(given.map_or(x.name(), String::as_str));
        let members = x.members().iter().map(|m| self.name(m));
        let parts: Vec<String> = std::iter::once(first).chain(members).collect();
        parts.join(self.separator())
    }

    /// A closure: `|v| v > 0` in r8 and `\(v) v > 0` in R, its body alone where the
    /// element is `.x`, and the name of its function where that alone was written.
    fn closure(&self, c: &Closure) -> String {
        if let (Spelling::Bare, Logic::Call { op, args }) = (c.written(), c.body())
            && let [Logic::Element(x)] = &**args
            && (x.depth(), x.members().len()) == (0, 0)
            && let Some(function) = self.s.spelling(*op, Form::Function)
        {
            return function.to_string();
        }
        let name = text_name(c, &self.elements.borrow(), self.notation == Notation::R);
        let named = match self.notation {
            _ if name == ELEMENT => String::new(),
            Notation::R8 => format!("|{}| ", self.name(&name)),
            Notation::R => format!("\\({}) ", self.name(&name)),
        };
        self.elements.borrow_mut().push(name);
        let body = self.write(c.body());
        self.elements.borrow_mut().pop();
        named + &body
    }

    /// The text of `e` as an operand of `outer`, an operator of the form
    /// `form`, on the right where `right`: in parentheses where the
    /// notation's reader reads the operand back only so
    /// ([`rtemis_r8_parser::is_r8_parentheses_required`],
    /// [`is_r_parentheses_required`]). An `if` as an operand takes them in
    /// both, since a bare `if` takes every operator after it into its last
    /// value.
    fn operand(&self, e: &Logic, outer: Operator, form: Form, right: bool) -> String {
        let grouped = match e {
            Logic::Call {
                op: Operator::If, ..
            } => true,
            Logic::Call { op, args, .. } if !spelling::is_variadic_call(*op, args.len()) => {
                match self.notation {
                    Notation::R8 => r8_form(*op, args.len()).is_some_and(|inner| {
                        rtemis_r8_parser::is_r8_parentheses_required(outer, form, *op, inner, right)
                    }),
                    Notation::R => {
                        is_r_parentheses_required(outer, form, *op, args.len() == 1, right)
                    }
                }
            }
            _ => false,
        };
        let t = self.write(e);
        if grouped { format!("({t})") } else { t }
    }

    /// The text of a numeric constant: an integer literal in the host's
    /// syntax, a double as the host's source writes it in the source and as
    /// its messages do in the text; `None` for another expression.
    fn number(&self, e: &Logic) -> Option<String> {
        match e {
            Logic::Integer(i) => Some(self.s.integer(*i)),
            Logic::Double(d) => Some(if self.source {
                self.s.source_double(d.get())
            } else {
                self.s.double(d.get())
            }),
            _ => None,
        }
    }

    /// The text of `e` in parentheses where it is an `if`: in r8 a condition
    /// of an `if`, which r8's parser reads only so, and in R a value of an
    /// `if`, which R would read as the next `else if`.
    fn grouped_if(&self, e: &Logic) -> String {
        let t = self.write(e);
        match e {
            Logic::Call {
                op: Operator::If, ..
            } => format!("({t})"),
            _ => t,
        }
    }

    /// Each condition and value of an `if`, `else if` between them, then the
    /// final value after `else`: the IR's flat form. In r8 each value is in
    /// braces, `if a { 1 } else if b { 2 } else { 3 }`, and a final value that
    /// is an `if` is the nested form, `else { if b { 2 } else { 3 } }`; in R,
    /// `if (a) 1 else if (b) 2 else 3`, and the nested form takes parentheses,
    /// `else (if (b) 2 else 3)`; R's source puts each value in braces,
    /// `if (a) { 1 } else if (b) { 2 } else { if (c) { 3 } else { 4 } }`.
    fn if_else(&self, args: &[Logic]) -> String {
        let mut t = String::new();
        for (i, pair) in args.chunks(2).enumerate() {
            if i > 0 {
                t.push_str(" else ");
            }
            let part = match (self.notation, pair) {
                (Notation::R8, [condition, value]) => format!(
                    "if {} {{ {} }}",
                    self.grouped_if(condition),
                    self.write(value)
                ),
                (Notation::R8, [last]) => format!("{{ {} }}", self.write(last)),
                (Notation::R, [condition, value]) => {
                    format!("if ({}) {}", self.write(condition), self.branch(value))
                }
                (Notation::R, [last]) => self.branch(last),
                (_, _) => String::new(),
            };
            t.push_str(&part);
        }
        t
    }

    /// The arguments `args` of a call of `op`, those that every call names after their names.
    fn arguments(&self, op: Operator, args: &[Logic]) -> Vec<String> {
        let mut parts: Vec<String> = args.iter().map(|x| self.write(x)).collect();
        if let Some((names, before)) = named_arguments(op) {
            for (name, own) in names.iter().zip(parts.iter_mut().skip(before)) {
                *own = format!("{name} = {own}");
            }
        }
        parts
    }

    fn write(&self, e: &Logic) -> String {
        if let Some((condition, text)) = self.written
            && e == condition
        {
            return text.to_string();
        }
        match e {
            Logic::Null => match self.notation {
                Notation::R8 => "missing",
                Notation::R => "NA",
            }
            .to_string(),
            Logic::Bool(b) => match (self.notation, b) {
                (Notation::R8, true) => "true",
                (Notation::R8, false) => "false",
                (Notation::R, true) => "TRUE",
                (Notation::R, false) => "FALSE",
            }
            .to_string(),
            Logic::Integer(_) | Logic::Double(_) => self.number(e).unwrap_or_default(),
            Logic::String(s) if self.short => {
                self.s.string(&crate::message::cut_text(s, SHOWN_TEXT))
            }
            Logic::String(s) => self.s.string(s),
            Logic::Array(items) => {
                let cut = self.short && items.len() > SUGGESTED;
                let shown = if cut { SHOWN_VALUES } else { items.len() };
                let parts = items.iter().take(shown).map(|x| self.write(x));
                let mut parts: Vec<String> = parts.collect();
                if cut {
                    parts.push("...".to_string());
                }
                match self.notation {
                    Notation::R8 => format!("[{}]", parts.join(", ")),
                    Notation::R => format!("c({})", parts.join(", ")),
                }
            }
            Logic::Path(p) => self.path(p),
            // Outside the table: `@min_age` in r8, and `val(min_age)` in R.
            Logic::Source(p) => match self.notation {
                Notation::R8 => format!("@{}", self.path(p)),
                Notation::R => format!("val({})", self.path(p)),
            },
            Logic::Closure(c) => self.closure(c),
            Logic::Element(x) => self.element(x),
            Logic::Call { op, args, .. } => {
                let args = &**args;
                match (op, args.len()) {
                    (Operator::Not, 1) => match &args[0] {
                        x @ Logic::Call {
                            op: Operator::Not, ..
                        } => format!("!{}", self.write(x)),
                        x => format!("!{}", self.operand(x, *op, Form::Prefix, false)),
                    },
                    // `^` groups from the right: `a^b^c` is `a^(b^c)`.
                    (Operator::Pow, 2) => {
                        // R and r8 read `-2^2` as `-(2^2)`.
                        let base = match self.number(&args[0]) {
                            Some(n) if n.starts_with('-') => format!("({n})"),
                            _ => self.operand(&args[0], *op, Form::Infix, false),
                        };
                        let exponent = self.operand(&args[1], *op, Form::Infix, true);
                        format!("{base}^{exponent}")
                    }
                    // An aggregate of the cells that are not missing: `na_rm`
                    // as the sole operand of an aggregate that takes it.
                    (op, 1) if spelling::is_na_rm_allowed(*op) && is_na_rm(&args[0]) => {
                        let (value, inner) = match &args[0] {
                            Logic::Call { op, args } if *op == Operator::NaRmIf => {
                                (self.write(&args[0]), &args[1..])
                            }
                            e => (self.write(&Logic::Bool(true)), e.operands()),
                        };
                        let operands = self.arguments(*op, inner);
                        let na_rm = match self.notation {
                            Notation::R8 => format!("skip_missing = {value}"),
                            Notation::R => format!("na.rm = {value}"),
                        };
                        format!(
                            "{}({}, {na_rm})",
                            self.s.spelling(*op, Form::Function).unwrap_or_default(),
                            operands.join(", ")
                        )
                    }
                    // `na_rm` in another place, as a function, which every
                    // reader refuses under `rule_na_rm`, and which the source
                    // refuses.
                    (Operator::NaRm | Operator::NaRmIf, _) if self.source => {
                        self.unwritable(e, Unwritable::NaRm)
                    }
                    (Operator::NaRm | Operator::NaRmIf, _) => {
                        let parts: Vec<String> = args.iter().map(|x| self.write(x)).collect();
                        format!("na_rm({})", parts.join(", "))
                    }
                    // A minus of a number keeps its parentheses: `-1` is the
                    // negative literal, and `-(1)` the minus of `1`.
                    (Operator::Sub, 1) => match self.number(&args[0]) {
                        Some(n) => format!("-({n})"),
                        None => format!("-{}", self.operand(&args[0], *op, Form::Prefix, false)),
                    },
                    // `group`, `date_format`, and the like have their names in every
                    // notation.
                    (op, _) if named_arguments(*op).is_some() => {
                        let name = self.s.spelling(*op, Form::Function).unwrap_or_default();
                        format!("{name}({})", self.arguments(*op, args).join(", "))
                    }
                    // A typed function: its qualified name, then its arguments by
                    // name.
                    (Operator::Call, n) if n % 2 == 1 => {
                        let Some(name) = args[0].as_str() else {
                            return self.unwritable(e, Unwritable::CallName);
                        };
                        let mut parts = Vec::with_capacity(n / 2);
                        for pair in args[1..].chunks(2) {
                            let Some(p) = pair[0].as_str() else {
                                return self.unwritable(e, Unwritable::CallName);
                            };
                            parts.push(format!("{p} = {}", self.write(&pair[1])));
                        }
                        format!("{name}({})", parts.join(", "))
                    }
                    // A selection of columns: the names given, then each other
                    // argument by its name: one string as itself, and
                    // several as a list; an empty list of names by its name,
                    // which `each()` alone omits.
                    (Operator::Each, n) if n % 2 == 0 => {
                        let mut parts = Vec::with_capacity(n / 2);
                        for pair in args.chunks(2) {
                            // A session's value in a message, for a list.
                            if let (Some(key), Logic::Path(p)) = (pair[0].as_str(), &pair[1])
                                && p.session_names().is_some()
                            {
                                parts.push(format!("{key} = {}", self.path(p)));
                                continue;
                            }
                            let (Some(key), Logic::Array(values)) = (pair[0].as_str(), &pair[1])
                            else {
                                return self.unwritable(e, Unwritable::EachArgument);
                            };
                            let is_bare =
                                self.notation == Notation::R8 && matches!(key, "names" | "exclude");
                            let write = |x: &Logic| match x {
                                // `.result` and the empty name are no names of the text.
                                Logic::String(n)
                                    if is_bare
                                        && !n.is_empty()
                                        && !rtemis_r8_parser::is_dotted_name(n) =>
                                {
                                    self.name(n)
                                }
                                Logic::String(t)
                                    if self.notation == Notation::R8 && key == "base_type" =>
                                {
                                    let word = crate::ir::type_text::base_type_word(t);
                                    self.write(&Logic::String(word.into()))
                                }
                                x => self.write(x),
                            };
                            let written: Vec<String> = values.iter().map(write).collect();
                            match &written[..] {
                                [_, ..] if key == "names" => parts.extend(written),
                                [one] => parts.push(format!("{key} = {one}")),
                                _ if is_bare => {
                                    parts.push(format!("{key} = [{}]", written.join(", ")));
                                }
                                _ => parts.push(format!("{key} = {}", self.write(&pair[1]))),
                            }
                        }
                        format!("each({})", parts.join(", "))
                    }
                    (Operator::If, n) if n >= 2 => self.if_else(args),
                    // `and`, `or`, `+`, or `*` of another count of operands
                    // than two: a function of the host's name, `and(a, b, c)`
                    // and R's `` `&&`(a, b, c) ``, which takes no parentheses
                    // as an operand.
                    (op, n) if spelling::is_variadic_call(*op, n) => {
                        let parts: Vec<String> = args.iter().map(|x| self.write(x)).collect();
                        format!(
                            "{}({})",
                            self.s.spelling(*op, Form::Function).unwrap_or_default(),
                            parts.join(", ")
                        )
                    }
                    (op, 2) if self.s.spelling(*op, Form::Infix).is_some() => format!(
                        "{} {} {}",
                        self.operand(&args[0], *op, Form::Infix, false),
                        self.s.spelling(*op, Form::Infix).unwrap_or_default(),
                        self.operand(&args[1], *op, Form::Infix, true)
                    ),
                    (op, _) => match self.s.spelling(*op, Form::Function) {
                        Some(name) => {
                            let parts: Vec<String> = args.iter().map(|x| self.write(x)).collect();
                            format!("{name}({})", parts.join(", "))
                        }
                        None => self.unwritable(
                            e,
                            Unwritable::NoForm {
                                op: *op,
                                operands: args.len(),
                            },
                        ),
                    },
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::text;
    use crate::ir::Logic;
    use crate::problem::{Neutral, Syntax};

    fn t(j: serde_json::Value) -> String {
        let e: Logic = serde_json::from_value(j).unwrap();
        text(&e)
    }

    /// `na_rm` as the sole operand of an aggregate that takes it is the
    /// named argument, `skip_missing = true` in r8 and `na.rm = TRUE` in R, and in
    /// every other place the function `na_rm()`, in both syntaxes.
    #[test]
    fn writes_na_rm_as_an_argument_of_an_aggregate_alone() {
        use crate::problem::r::RSyntax;
        use serde_json::json;
        let both = |j: serde_json::Value| {
            let e: Logic = serde_json::from_value(j).unwrap();
            (super::text(&e), super::text_in(&e, &RSyntax))
        };
        let same = |j: serde_json::Value, want: &str| {
            assert_eq!(both(j), (want.to_string(), want.to_string()));
        };
        assert_eq!(
            both(json!({"quantile": [{"na_rm": [{"val": ["x"]}, 0.9]}]})),
            (
                "quantile(x, 0.9, skip_missing = true)".to_string(),
                "quantile(x, 0.9, na.rm = TRUE)".to_string()
            )
        );
        assert_eq!(
            both(json!({"min": [{"na_rm": [{"val": ["a"]}, {"val": ["b"]}]}]})),
            (
                "min(a, b, skip_missing = true)".to_string(),
                "min(a, b, na.rm = TRUE)".to_string()
            )
        );
        same(
            json!({"abs": [{"na_rm": [{"val": ["x"]}]}]}),
            "abs(na_rm(x))",
        );
        same(json!({"n": [{"na_rm": [{"val": ["x"]}]}]}), "n(na_rm(x))");
        assert_eq!(
            both(json!({"na_count": [{"na_rm": [{"val": ["x"]}]}]})),
            (
                "n_missing(na_rm(x))".to_string(),
                "na_count(na_rm(x))".to_string()
            )
        );
        same(json!({"sum": [{"na_rm": []}]}), "sum(na_rm())");
        same(
            json!({"quantile": [{"na_rm": [{"val": ["x"]}]}, 0.9]}),
            "quantile(na_rm(x), 0.9)",
        );
        same(json!({"na_rm": [{"val": ["x"]}]}), "na_rm(x)");
        assert_eq!(
            both(json!({"+": [{"na_rm": [{"val": ["x"]}, {"$integer": 1}]}, {"$integer": 1}]})),
            (
                "na_rm(x, 1) + 1".to_string(),
                "na_rm(x, 1L) + 1L".to_string()
            )
        );
    }

    #[test]
    fn writes_the_syntax_of_rules() {
        use serde_json::json;
        assert_eq!(
            t(json!({"<=": [{"val": ["lo"]}, {"val": ["hi"]}]})),
            "lo <= hi"
        );
        assert_eq!(
            t(json!({"===": [{"length": [{"val": ["a"]}]}, {"length": [{"val": ["b"]}]}]})),
            "length(a) == length(b)"
        );
        assert_eq!(
            t(json!({"*": [{"+": [{"val": ["a"]}, 1]}, 2]})),
            "(a + 1.0) * 2.0"
        );
        assert_eq!(
            t(json!({"-": [{"val": ["a"]}, {"-": [{"val": ["b"]}, 1]}]})),
            "a - (b - 1.0)"
        );
        assert_eq!(
            t(json!({"!": [{"is_null": [{"val": ["x"]}]}]})),
            "!is_nothing(x)"
        );
        // `!` before an operation looser than `^` groups it, and `!` as the
        // left operand of one is grouped, so that R and r8 read the text alike.
        assert_eq!(
            t(json!({"!": [{"===": [{"val": ["a"]}, {"val": ["b"]}]}]})),
            "!(a == b)"
        );
        assert_eq!(
            t(json!({"===": [{"!": [{"val": ["a"]}]}, {"val": ["b"]}]})),
            "(!a) == b"
        );
        assert_eq!(t(json!({"!": [{"+": [{"val": ["a"]}, 1]}]})), "!(a + 1.0)");
        assert_eq!(t(json!({"!": [{"!": [{"val": ["a"]}]}]})), "!!a");
        assert_eq!(t(json!({"!": [{"^": [{"val": ["a"]}, 2]}]})), "!a^2.0");
        assert_eq!(
            t(json!({"and": [{"!": [{"val": ["a"]}]}, {"val": ["b"]}]})),
            "!a && b"
        );
        assert_eq!(
            t(json!({"in": [{"val": ["k"]}, ["a", "b"]]})),
            "k in [\"a\", \"b\"]"
        );
        assert_eq!(
            t(json!({"<=": [{"val": ["kernel", "gamma"]}, 10]})),
            "kernel.gamma <= 10.0"
        );
        assert_eq!(
            t(
                json!({"all": [{"val": ["v"]}, {"closure": [".x", {">": [{"element": [".x"]}, 0.5]}]}]})
            ),
            "all(v, .x > 0.5)"
        );
        assert_eq!(
            t(json!({"or": [{"and": [{"val": ["a"]}, {"val": ["b"]}]}, {"val": ["c"]}]})),
            "a && b || c"
        );
        assert_eq!(
            t(json!({"and": [{"or": [{"val": ["a"]}, {"val": ["b"]}]}, {"val": ["c"]}]})),
            "(a || b) && c"
        );
        assert_eq!(
            t(json!({"if": [{"val": ["a"]}, 1, 2]})),
            "if a { 1.0 } else { 2.0 }"
        );
        assert_eq!(
            t(json!({"if": [{"val": ["a"]}, 1, {"val": ["c"]}, 2, 3]})),
            "if a { 1.0 } else if c { 2.0 } else { 3.0 }"
        );
        assert_eq!(
            t(json!({"if": [{"val": ["a"]}, 1, {"if": [{"val": ["c"]}, 2, 3]}]})),
            "if a { 1.0 } else { if c { 2.0 } else { 3.0 } }"
        );
        assert_eq!(
            t(json!({"+": [{"if": [{"val": ["a"]}, 1, 2]}, 1]})),
            "(if a { 1.0 } else { 2.0 }) + 1.0"
        );
        assert_eq!(
            t(json!({"+": [1, {"if": [{"val": ["a"]}, 1, 2]}]})),
            "1.0 + (if a { 1.0 } else { 2.0 })"
        );
        assert_eq!(t(json!({"if": [{"val": ["a"]}, 1]})), "if a { 1.0 }");
        assert_eq!(
            t(json!({"/": [{"val": ["w"]}, {"^": [{"val": ["h"]}, 2]}]})),
            "w / h^2.0"
        );
        assert_eq!(
            t(json!({"^": [{"^": [{"val": ["a"]}, 2]}, 3]})),
            "(a^2.0)^3.0"
        );
        assert_eq!(t(json!({"^": [{"-": [{"val": ["a"]}]}, 2]})), "(-a)^2.0");
        assert_eq!(t(json!({"^": [-2, 2]})), "(-2.0)^2.0");
        assert_eq!(t(json!({"-": [1.5]})), "-(1.5)");
        assert_eq!(t(json!({"-": [{"$integer": -1}]})), "-(-1)");
        assert_eq!(t(json!({"-": [{"-": [{"val": ["a"]}]}]})), "--a");
        assert_eq!(
            t(json!({"-": [{"val": ["a"]}, {"$integer": -1}]})),
            "a - -1"
        );
        assert_eq!(
            t(json!({"<": [{"<": [{"val": ["a"]}, {"val": ["b"]}]}, {"val": ["c"]}]})),
            "(a < b) < c"
        );
        assert_eq!(
            t(json!({"===": [{"<": [{"val": ["a"]}, {"val": ["b"]}]}, {"val": ["c"]}]})),
            "(a < b) == c"
        );
        assert_eq!(
            t(json!({"===": [{"val": ["c"]}, {"<": [{"val": ["a"]}, {"val": ["b"]}]}]})),
            "c == (a < b)"
        );
        assert_eq!(
            t(json!({"<": [{"+": [{"val": ["a"]}, 1]}, {"val": ["c"]}]})),
            "a + 1.0 < c"
        );
        assert_eq!(
            t(json!({"each": ["names", [], "base_type", ["double"]]})),
            "each(names = [], base_type = \"double\")"
        );
        assert_eq!(t(json!({"each": ["names", []]})), "each(names = [])");
        assert_eq!(
            t(json!({"mean": [{"na_rm": [{"val": ["sbp"]}]}]})),
            "mean(sbp, skip_missing = true)"
        );
        assert_eq!(t(json!({"n": []})), "n()");
        assert_eq!(
            t(json!({"count": [{">": [{"val": ["x"]}, 0]}]})),
            "count(x > 0.0)"
        );
        assert_eq!(
            t(json!({"if": [{"===": [{"val": ["d"]}, 0]}, null, {"val": ["d"]}]})),
            "if d == 0.0 { missing } else { d }"
        );
        assert_eq!(
            t(json!({"call": ["pkg::trimmed_mean", "x", {"each": []}, "trim", 0.2]})),
            "pkg::trimmed_mean(x = each(), trim = 0.2)"
        );
    }

    #[test]
    fn quotes_a_name_that_is_not_an_identifier() {
        use serde_json::json;
        assert_eq!(
            t(json!({">": [{"val": ["Sepal.Length"]}, 5]})),
            "`Sepal.Length` > 5.0"
        );
        assert_eq!(
            t(json!({">=": [{"val": ["Age (years)"]}, 18]})),
            "`Age (years)` >= 18.0"
        );
        assert_eq!(t(json!({"val": ["a`b"]})), "`a\\`b`");
        assert_eq!(t(json!({"val": ["a\\b"]})), "`a\\\\b`");
        assert_eq!(t(json!({"val": ["if"]})), "`if`");
        for word in ["true", "false", "missing", "null", "in"] {
            assert_eq!(t(json!({"val": [word]})), format!("`{word}`"));
            assert_eq!(t(json!({"val": ["a", word]})), format!("a.`{word}`"));
        }
        assert_eq!(t(json!({"val": ["value"]})), "value");
        assert_eq!(t(json!({"val": ["kernel", "gamma"]})), "kernel.gamma");
        assert_eq!(
            t(
                json!({"all": [{"val": ["v"]}, {"closure": [".x", {">": [{"element": [".x", "a b"]}, 0]}]}]})
            ),
            "all(v, .x.`a b` > 0.0)"
        );
        assert_eq!(t(json!({"val": [".x", "Sepal_Width"]})), "`.x`.Sepal_Width");
        assert_eq!(t(json!({"val": ["a", ".x"]})), "a.`.x`");
        assert_eq!(t(json!({"val": [".result", "a b"]})), ".result.`a b`");
        assert_eq!(t(json!({"val": ["a", ".result"]})), "a.`.result`");
        assert_eq!(t(json!({"val": ["."]})), "`.`");
        assert_eq!(t(json!({"val": ["a", "."]})), "a.`.`");
    }

    #[test]
    fn writes_numbers_in_their_shortest_exact_form() {
        use serde_json::json;
        assert_eq!(
            t(json!({">": [{"/": [{"val": ["a"]}, 2]}, 100000.0]})),
            "a / 2.0 > 100000.0"
        );
        assert_eq!(t(json!({">=": [{"val": ["n"]}, 100]})), "n >= 100.0");
        assert_eq!(t(json!({"<": [{"val": ["p"]}, 0.05]})), "p < 0.05");
        assert_eq!(t(json!({"<": [{"val": ["p"]}, 1e-7]})), "p < 1e-7");
        assert_eq!(t(json!({"<": [{"val": ["p"]}, 1e21]})), "p < 1e21");
    }

    /// A double of the host-neutral text has a fraction or an exponent, so
    /// that r8's text reads it back as a double: `.0` within the range of an
    /// integer, and an exponent beyond it, where the digits alone are an
    /// integer out of range. R writes the text of
    /// [`crate::problem::r::r_double`], which R reads back as the same double.
    #[test]
    fn a_neutral_double_has_a_fraction_or_an_exponent() {
        use crate::problem::r::RSyntax;
        for (x, neutral, r) in [
            (100.0, "100.0", "100"),
            (-3.0, "-3.0", "-3"),
            (0.0, "0.0", "0"),
            (2147483647.0, "2147483647.0", "2147483647"),
            (2147483648.0, "2.147483648e9", "2147483648"),
            (3e9, "3e9", "3000000000"),
            (-1.5e10, "-1.5e10", "-15000000000"),
            (1e21, "1e21", "1e+21"),
            (1e300, "1e300", "1e+300"),
            (0.1 + 0.2, "0.30000000000000004", "0.3"),
            (0.05, "0.05", "0.05"),
            (1.5e-7, "1.5e-7", "1.5e-7"),
        ] {
            assert_eq!(Neutral.double(x), neutral, "{x}");
            assert_eq!(RSyntax.double(x), r, "{x}");
            let e = Logic::Double(crate::ir::Double::constant(x).unwrap());
            assert_eq!(text(&e), neutral);
            let back = crate::rules::parse(
                neutral,
                crate::rules::ExprPlace::Rule,
                &crate::rules::NoSession,
            )
            .unwrap();
            assert_eq!(back, e, "{neutral}");
        }
    }

    /// A condition whose closure reads `.x` nowhere is written with a name, since the reader refuses
    /// one without a name that reads no element.
    #[test]
    fn a_condition_that_reads_no_element_is_written_with_a_name() {
        use serde_json::json;
        let input = json!({"all": [{"val": ["v"]}, {"closure": [".x", {"val": ["a"]}]}]});
        assert_eq!(t(input), "all(v, |v| a)");
    }

    /// A string of the host-neutral text takes r8's escapes alone, and reads
    /// back to itself; R's takes the escapes of R's `print()`.
    #[test]
    fn a_neutral_string_takes_the_escapes_of_r8s_text() {
        use crate::problem::r::RSyntax;
        for (s, neutral, r) in [
            ("a\"b", r#""a\"b""#, r#""a\"b""#),
            ("a\\b", r#""a\\b""#, r#""a\\b""#),
            ("a\nb\rc\td", r#""a\nb\rc\td""#, r#""a\nb\rc\td""#),
            ("\0", r#""\0""#, r#""\000""#),
            (
                "\u{1}\u{7f}\u{85}",
                r#""\u{1}\u{7f}\u{85}""#,
                r#""\u0001\u007f\u0085""#,
            ),
            ("\u{8}", r#""\u{8}""#, r#""\b""#),
            ("\u{e9}t\u{e9}", "\"\u{e9}t\u{e9}\"", "\"\u{e9}t\u{e9}\""),
        ] {
            assert_eq!(Neutral.string(s), neutral, "{s:?}");
            assert_eq!(RSyntax.string(s), r, "{s:?}");
            let e = Logic::String(s.into());
            let back = crate::rules::parse(
                neutral,
                crate::rules::ExprPlace::Rule,
                &crate::rules::NoSession,
            )
            .unwrap();
            assert_eq!(back, e, "{neutral}");
        }
    }

    /// R writes bare every name that R reads bare, r8's reserved words and
    /// `Sepal.Length` among them, and in backticks R's reserved words and the
    /// names of the arguments of `...`.
    #[test]
    fn r_writes_bare_a_syntactic_r_name() {
        use crate::problem::r::RSyntax;
        let r = |j: serde_json::Value| {
            let e: Logic = serde_json::from_value(j).unwrap();
            super::text_in(&e, &RSyntax)
        };
        for name in ["Sepal.Length", "true", "val", "null", ".a", "value"] {
            assert!(RSyntax.is_identifier(name), "{name}");
            assert_eq!(
                r(serde_json::json!({"val": ["a", name]})),
                format!("a${name}")
            );
        }
        for name in [
            "if",
            "in",
            "TRUE",
            "NA",
            "...",
            "..1",
            "..12",
            "Age (years)",
            "1x",
            "_x",
            ".1",
        ] {
            assert!(!RSyntax.is_identifier(name), "{name}");
        }
        assert_eq!(r(serde_json::json!({"val": ["a", "..."]})), "a$`...`");
        assert_eq!(r(serde_json::json!({"val": ["a b"]})), "`a b`");
    }

    /// `and`, `or`, `+`, and `*` of another count of operands than two are a
    /// function of the host's name, which takes no parentheses as an
    /// operand; two operands stay infix.
    #[test]
    fn writes_an_operator_of_another_count_than_two_as_a_function() {
        use crate::problem::r::RSyntax;
        use serde_json::json;
        let both = |j: serde_json::Value| {
            let e: Logic = serde_json::from_value(j).unwrap();
            (text(&e), super::text_in(&e, &RSyntax))
        };
        let (a, b, c) = (
            json!({"val": ["a"]}),
            json!({"val": ["b"]}),
            json!({"val": ["c"]}),
        );
        for (j, neutral, r) in [
            (json!({"and": [a, b, c]}), "and(a, b, c)", "`&&`(a, b, c)"),
            (json!({"or": [a]}), "or(a)", "`||`(a)"),
            (json!({"+": [a, b, c]}), "add(a, b, c)", "`+`(a, b, c)"),
            (json!({"*": [a, b, c]}), "mul(a, b, c)", "`*`(a, b, c)"),
            (json!({"and": [a, b]}), "a && b", "a && b"),
            (
                json!({"!": [{"and": [a, b, c]}]}),
                "!and(a, b, c)",
                "!`&&`(a, b, c)",
            ),
            (
                json!({"*": [{"+": [a, b, c]}, a]}),
                "add(a, b, c) * a",
                "`+`(a, b, c) * a",
            ),
        ] {
            assert_eq!(both(j), (neutral.to_string(), r.to_string()));
        }
    }

    /// An integer literal is the host's, so that R reads its text back to the
    /// same literal: `a + 1L` is an integer and `a + 1` a double.
    #[test]
    fn writes_an_integer_literal_in_the_host_syntax() {
        use crate::problem::r::RSyntax;
        use serde_json::json;
        let r = |j: serde_json::Value| {
            let e: Logic = serde_json::from_value(j).unwrap();
            super::text_in(&e, &RSyntax)
        };
        let int = |n: i64| json!({"$integer": n});
        assert_eq!(r(json!({"+": [{"val": ["a"]}, int(1)]})), "a + 1L");
        assert_eq!(r(json!({"+": [{"val": ["a"]}, 1]})), "a + 1");
        assert_eq!(r(json!({"-": [{"val": ["a"]}, int(-2)]})), "a - -2L");
        assert_eq!(r(json!({"^": [int(-2), int(2)]})), "(-2L)^2L");
        assert_eq!(r(json!({"-": [int(1)]})), "-(1L)");
        assert_eq!(
            r(json!({">": [{"val": ["a"]}, 3000000000u64]})),
            "a > 3000000000"
        );
        assert_eq!(t(json!({"+": [{"val": ["a"]}, int(1)]})), "a + 1");
    }

    /// Each form that r8's notation and R's write apart: the host-neutral
    /// text reads back through r8's parser to the tree that it writes, and R
    /// writes the tree in R's notation.
    #[test]
    fn r8_and_r_write_each_form_in_their_notation() {
        use crate::problem::r::RSyntax;
        for (neutral, r) in [
            ("x in [1, 2]", "x %in% c(1L, 2L)"),
            ("a % b", "a %% b"),
            ("floor_div(a, b)", "a %/% b"),
            ("is_nothing(a) || is_missing(b)", "is.null(a) || is.na(b)"),
            (
                "extract_match(a, \"(b)\", group = 1) == \"b\"",
                "extract_match(a, \"(b)\", group = 1L) == \"b\"",
            ),
            (
                "replace_matches(a, \"b+\", \"$$\") == b",
                "replace_matches(a, \"b+\", \"$$\") == b",
            ),
            ("concat(a, b) == \"ab\"", "paste0(a, b) == \"ab\""),
            ("variance(a) > 0.0", "var(a) > 0"),
            ("is_finite(a)", "is.finite(a)"),
            ("is_nan(a) && !is_missing(b)", "is.nan(a) && !is.na(b)"),
            ("a == true && b != false", "a == TRUE && b != FALSE"),
            (
                "sum(x, skip_missing = true) > 0",
                "sum(x, na.rm = TRUE) > 0L",
            ),
            ("if a { b } else { c }", "if (a) b else c"),
            (
                "if a { missing } else if b { 1 } else { if c { 2 } else { 3 } }",
                "if (a) NA else if (b) 1L else (if (c) 2L else 3L)",
            ),
            ("(if a { 1 } else { 2 }) + 1", "(if (a) 1L else 2L) + 1L"),
            (
                "if (if a { b } else { c }) { 1 } else { 2 }",
                "if (if (a) b else c) 1L else 2L",
            ),
            ("a.b.`c d` > 1", "a$b$`c d` > 1L"),
            ("each(names = [])", "each(names = c())"),
            ("(a in b) + c", "a %in% b + c"),
            ("c == !a", "c == (!a)"),
            ("(!a) + b", "(!a) + b"),
            ("-a^2", "-a^2L"),
            ("(-a)^2", "(-a)^2L"),
        ] {
            let tree = crate::rules::parse(
                neutral,
                crate::rules::ExprPlace::Rule,
                &crate::rules::NoSession,
            )
            .unwrap_or_else(|f| panic!("{neutral}: {f:?}"));
            assert_eq!(text(&tree), neutral);
            assert_eq!(super::text_in(&tree, &RSyntax), r, "{neutral}");
        }
    }

    /// Every operator of r8's text over every other on each side, and an
    /// `if`, a call, a variadic `and()`, and a negative literal in each
    /// place, of an operator, of a call, and of an `if`, reads back from its
    /// host-neutral text through r8's parser to the same tree.
    #[test]
    fn every_pair_written_in_r8s_notation_reads_back() {
        use crate::ir::Operator as O;
        use crate::ir::build::{call, path};
        use crate::rules::spelling::Form;
        let leaf = |n: &str| path(&[n]).unwrap();
        let mut ops: Vec<(O, usize)> = O::ALL
            .iter()
            .filter(|op| rtemis_r8_parser::r8_spelling(**op, Form::Infix).is_some())
            .map(|op| (*op, 2))
            .collect();
        ops.extend([(O::Sub, 1), (O::Not, 1)]);
        let mut inners: Vec<Logic> = ops
            .iter()
            .map(|(op, n)| call(*op, [leaf("a"), leaf("b")][..*n].to_vec()))
            .collect();
        inners.extend([
            call(O::If, vec![leaf("a"), leaf("b"), leaf("c")]),
            call(
                O::If,
                vec![leaf("a"), leaf("b"), leaf("c"), leaf("d"), leaf("e")],
            ),
            call(O::Abs, vec![leaf("a")]),
            call(O::FloorDiv, vec![leaf("a"), leaf("b")]),
            call(O::And, vec![leaf("a"), leaf("b"), leaf("c")]),
            Logic::Integer(-1),
            Logic::Double(crate::ir::Double::constant(-1.5).unwrap()),
        ]);
        let mut outers = ops.clone();
        outers.extend([(O::Abs, 1), (O::If, 3)]);
        let mut checked = 0;
        for (outer, n) in &outers {
            for inner in &inners {
                for side in 0..*n {
                    let mut args = vec![leaf("c"); *n];
                    args[side] = inner.clone();
                    let e = call(*outer, args);
                    let t = text(&e);
                    let back = crate::rules::parse(
                        &t,
                        crate::rules::ExprPlace::Rule,
                        &crate::rules::NoSession,
                    )
                    .unwrap_or_else(|f| panic!("{t}: {f:?}"));
                    assert_eq!(back, e, "{t}");
                    checked += 1;
                }
            }
        }
        assert_eq!(checked, (inners.len()) * (16 * 2 + 2 + 1 + 3));
    }

    /// R's source puts each branch of each `if` in braces, as R's formatter
    /// keeps them: the flat chain stays one chain, the nested form is a
    /// braced `if`, and an `if` as an operand keeps its parentheses; the
    /// host-neutral source is the host-neutral text. The cases are the
    /// texts of R's earlier braces over R's parse data.
    #[test]
    fn r_source_puts_each_branch_in_braces() {
        use super::source_in;
        use crate::problem::r::RSyntax;
        use serde_json::json;
        let a = json!({"val": ["a"]});
        let b = json!({"val": ["b"]});
        for (j, want) in [
            (
                json!({"if": [a, 1, b, 2, 3]}),
                "if (a) { 1 } else if (b) { 2 } else { 3 }",
            ),
            (
                json!({"if": [a, 1, {"if": [b, 2, 3]}]}),
                "if (a) { 1 } else { if (b) { 2 } else { 3 } }",
            ),
            (
                json!({"if": [a, {"if": [b, 1, 2]}, 3]}),
                "if (a) { if (b) { 1 } else { 2 } } else { 3 }",
            ),
            (
                json!({"+": [{"val": ["x"]}, {"if": [a, 1, 2]}]}),
                "x + (if (a) { 1 } else { 2 })",
            ),
            (json!({"if": [a, 1]}), "if (a) { 1 }"),
        ] {
            let e: Logic = serde_json::from_value(j).unwrap();
            assert_eq!(source_in(&e, &RSyntax).as_deref(), Ok(want));
            assert_eq!(source_in(&e, &Neutral), Ok(text(&e)));
        }
    }

    /// The source refuses each part that the text writes in a form that
    /// every reader refuses, at its first place below the expression, and
    /// the text writes the function of the operator's key and `na_rm()`.
    #[test]
    fn source_refuses_what_no_reader_reads_back() {
        use super::{SourceRefusal, Unwritable, source_in, text_in};
        use crate::ir::Operator;
        use crate::problem::r::RSyntax;
        use serde_json::json;
        let refused = |j: serde_json::Value| {
            let e: Logic = serde_json::from_value(j).unwrap();
            (text_in(&e, &RSyntax), source_in(&e, &RSyntax).unwrap_err())
        };
        let at = |at: &str, cause: Unwritable| SourceRefusal {
            at: at.to_string(),
            cause,
        };
        let lt3 = Unwritable::NoForm {
            op: Operator::Lt,
            operands: 3,
        };
        assert_eq!(
            refused(json!({"<": [1, 2, 3]})),
            ("`<`(1, 2, 3)".to_string(), at("", lt3))
        );
        assert_eq!(
            refused(json!({"!": [{"<": [1, 2, 3]}]})),
            ("!(`<`(1, 2, 3))".to_string(), at("/!/0", lt3))
        );
        assert_eq!(
            refused(json!({"and": [true, {"in": [1, {"<": [{"val": ["a"]}]}]}]})).1,
            at(
                "/and/1/in/1",
                Unwritable::NoForm {
                    op: Operator::Lt,
                    operands: 1
                }
            )
        );
        assert_eq!(
            refused(json!({"abs": [{"na_rm": [{"val": ["x"]}]}]})),
            ("abs(na_rm(x))".to_string(), at("/abs/0", Unwritable::NaRm))
        );
        let e = Logic::Call {
            op: Operator::Call,
            args: vec![
                Logic::Integer(1),
                Logic::String("x".into()),
                Logic::Integer(2),
            ]
            .into(),
        };
        assert_eq!(
            (text_in(&e, &RSyntax), source_in(&e, &RSyntax)),
            (
                "call(1L, \"x\", 2L)".to_string(),
                Err(at("", Unwritable::CallName))
            )
        );
        let e = Logic::Call {
            op: Operator::Call,
            args: vec![
                Logic::String("f".into()),
                Logic::Integer(1),
                Logic::Integer(2),
            ]
            .into(),
        };
        assert_eq!(source_in(&e, &RSyntax), Err(at("", Unwritable::CallName)));
        let e = Logic::Call {
            op: Operator::Each,
            args: vec![Logic::String("names".into()), Logic::Integer(2)].into(),
        };
        assert_eq!(
            (text_in(&e, &RSyntax), source_in(&e, &RSyntax)),
            (
                "each(\"names\", 2L)".to_string(),
                Err(at("", Unwritable::EachArgument))
            )
        );
        assert_eq!(lt3.noun(&RSyntax), "`<` of 3 operands");
        assert_eq!(
            Unwritable::NoForm {
                op: Operator::Not,
                operands: 1
            }
            .noun(&Neutral),
            "`!` of 1 operand"
        );
        for (cause, noun) in [
            (
                Unwritable::CallName,
                "a typed function whose name or an argument's name is not a string",
            ),
            (
                Unwritable::EachArgument,
                "a selection of columns with an argument that is not a name and list",
            ),
            (
                Unwritable::NaRm,
                "`na_rm` other than the sole operand of an aggregate",
            ),
        ] {
            assert_eq!(cause.noun(&RSyntax), noun);
        }
    }
}
