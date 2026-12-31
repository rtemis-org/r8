//! The texts of a host whose template strings hold values: [`TextGiven`] is a
//! text of r8, such as Python's `t"sbp > {limit}"`, whose parts are apart, or a
//! plain one, `"sbp > 120"`.
//!
//! Each value stands in the text as one session's value of a name of its own
//! ([`SessionValues`]), so that it enters the expression as one constant or
//! one rule and never as text, and a message writes `{limit}` in its place.

use std::cell::{Cell, RefCell};

use crate::diagnostic::Diagnostic;
use crate::diagnostic::messages::class_statement::rule_text;
use crate::ir::closure::ELEMENT;
use crate::ir::{Closure, FieldPath, Logic, Operator};
use crate::problem::Syntax;
use crate::rules::fault::{ExprPlace, Fault, Part, Phrase, Shape, expr, phrase};
use crate::rules::parse::tree;
use crate::rules::parse_fault::ParseFault;
use crate::rules::session::{SessionValue, SessionValues};
use crate::rules::shapes::{ArrayShape, Reading, reading};
use crate::rules::{ClosureFault, ReadFault, bare_function, call_with_function};
use rtemis_r8_parser::{ParsedExpr, ParsedExprKind, SourceSpan};

/// The code of a value that stands where the text takes none, or that the text
/// asks for by a form that the host lacks.
pub(crate) const CODE: &str = "template_value";

/// The place of a refusal of a value, which the text does not hold.
const NOWHERE: SourceSpan = SourceSpan { start: 0, end: 0 };

/// A value between the braces of a template string.
#[derive(Debug, Clone)]
pub struct Interpolation {
    /// The code between the braces, `limit`.
    pub source: String,
    /// The conversion after the code, `r` of `{limit!r}`, which a value of an
    /// expression does not take.
    pub conversion: Option<String>,
    /// The format after the code, `.2f` of `{limit:.2f}`, which a value of an
    /// expression does not take; empty without one.
    pub format: String,
    /// The value.
    pub value: SessionValue,
}

impl Interpolation {
    /// The value as the text writes it, with its braces.
    fn written(&self) -> String {
        let mut out = format!("{{{}", self.source);
        if let Some(c) = &self.conversion {
            out.push_str(&format!("!{c}"));
        }
        if !self.format.is_empty() {
            out.push_str(&format!(":{}", self.format));
        }
        out + "}"
    }

    fn is_plain(&self) -> bool {
        self.conversion.is_none() && self.format.is_empty()
    }
}

/// A text of r8 and the values that it holds.
#[derive(Debug)]
pub struct TextGiven<'a> {
    /// The parts of the text, one more than the values.
    literals: Vec<&'a str>,
    values: Vec<Interpolation>,
    /// The start of the name of each value, which no part of the text holds.
    prefix: String,
}

/// The values of a text during its parse.
struct Reader<'a> {
    text: &'a TextGiven<'a>,
    /// Whether the expression reads each value.
    read: RefCell<Vec<bool>>,
    /// Whether the text asks for a value by `@name`.
    asks: Cell<bool>,
    /// The first value that the text reads a member of, as in `{limits}.upper`, and
    /// the member.
    member: RefCell<Option<(usize, String)>>,
}

impl SessionValues for Reader<'_> {
    fn value(&self, path: &[&str]) -> Option<SessionValue> {
        let Some(i) = self.text.index(path[0]) else {
            self.asks.set(true);
            return None;
        };
        self.read.borrow_mut()[i] = true;
        if path.len() > 1 {
            let member = || (i, path[1..].join("."));
            self.member.borrow_mut().get_or_insert_with(member);
            return None;
        }
        Some(self.text.values[i].value.clone())
    }

    fn names(&self) -> Vec<&str> {
        Vec::new()
    }
}

fn refusal(at: SourceSpan, fault: Fault) -> Box<ParseFault> {
    Box::new(ParseFault {
        code: CODE,
        at,
        fault: Box::new(fault),
    })
}

/// `code`, as a message quotes it.
fn quoted(code: &str) -> Part {
    Part::Cause(format!("`{code}`"))
}

impl<'a> TextGiven<'a> {
    /// A text without values.
    pub fn plain(text: &'a str) -> TextGiven<'a> {
        TextGiven::template(vec![text], Vec::new())
    }

    /// A template string of the parts `literals`, with one of `values` after each
    /// but the last.
    pub fn template(literals: Vec<&'a str>, values: Vec<Interpolation>) -> TextGiven<'a> {
        assert_eq!(literals.len(), values.len() + 1, "a part around each value");
        let mut prefix = "value_".to_string();
        while literals.iter().any(|t| t.contains(&prefix)) {
            prefix.push('_');
        }
        TextGiven {
            literals,
            values,
            prefix,
        }
    }

    /// The place of the value of the name `name`.
    fn index(&self, name: &str) -> Option<usize> {
        let i: usize = name.strip_prefix(&self.prefix)?.parse().ok()?;
        (i < self.values.len()).then_some(i)
    }

    /// The text with `value(i)` in the place of each value.
    fn joined(&self, value: impl Fn(usize) -> String) -> String {
        let mut out = String::new();
        for (i, text) in self.literals.iter().enumerate() {
            out.push_str(text);
            if i < self.values.len() {
                out.push_str(&value(i));
            }
        }
        out
    }

    /// The text as the user wrote it, for a message.
    fn shown(&self) -> String {
        self.joined(|i| self.values[i].written())
    }

    /// The expression of the text, standing at `place`, or its first refusal, whose
    /// correction is a template string of the syntax `s`.
    pub fn parse(&self, place: ExprPlace, s: &dyn Syntax) -> Result<Logic, Box<ParseFault>> {
        self.read(s, |text, values| crate::rules::parse(text, place, values))
    }

    /// The function of the text, as `map()` takes it: `.x * 2`, `|v| v * 2`, or the name
    /// of a function, `sqrt`. At [`ExprPlace::Arrays`], where no name has a value, a name
    /// that the text reads is refused with a template string.
    pub fn parse_function(
        &self,
        place: ExprPlace,
        s: &dyn Syntax,
    ) -> Result<Closure, Box<ParseFault>> {
        let function = self.read(s, |text, values| {
            let f = tree(text, place)?;
            if let Some(op) = bare_function(&f).filter(|op| {
                let of_items = reading(*op, &[ArrayShape::Array(None)]);
                place == ExprPlace::Arrays && matches!(of_items, Reading::Summary(_))
            }) {
                return Err(summary(op, f.span()));
            }
            let of = FieldPath::new(&["x"]).map_or(Logic::Null, Logic::Path);
            let read = call_with_function(Operator::Map, of, &f, place, values);
            match read.map_err(|e| unread(e, &f, place))? {
                Logic::Call { args, .. } => match args.into_vec().pop() {
                    Some(Logic::Closure(f)) => Ok(*f),
                    _ => unreachable!("the function of a call"),
                },
                _ => unreachable!("a call"),
            }
        })?;
        let names = crate::rules::reads(function.body());
        if place == ExprPlace::Arrays && !names.is_empty() {
            return Err(self.asked(&self.text(), None, &names, s));
        }
        Ok(function)
    }

    /// The text that the parser reads. The spaces keep a value apart from what stands
    /// beside it: `{x}1` is no name.
    fn text(&self) -> String {
        self.joined(|i| format!(" @{}{i} ", self.prefix))
    }

    /// What `parsed` makes of the text and its values, or the first refusal.
    fn read<T>(
        &self,
        s: &dyn Syntax,
        parsed: impl FnOnce(&str, &dyn SessionValues) -> Result<T, Box<ParseFault>>,
    ) -> Result<T, Box<ParseFault>> {
        if let Some(x) = self.values.iter().find(|x| !x.is_plain()) {
            let given = quoted(&x.written());
            let without = "without a conversion and without a format";
            let fault = Fault::required(Shape::Form, given, "must stand", without);
            let value = quoted(&format!("{{{}}}", x.source));
            let hint = phrase!["write ", value, ", which enters as one value"];
            return Err(refusal(NOWHERE, fault.hint(hint)));
        }
        let reader = Reader {
            text: self,
            read: RefCell::new(vec![false; self.values.len()]),
            asks: Cell::new(false),
            member: RefCell::default(),
        };
        let text = self.text();
        let made = match parsed(&text, &reader) {
            Ok(made) => made,
            // A name without a value as the `skip_missing` of a call, which the parse also
            // looks up among the values.
            Err(e) if flag_name(&text, &e).is_some() => {
                let names: Vec<String> = flag_name(&text, &e).into_iter().collect();
                return Err(self.asked(&text, None, &names, s));
            }
            Err(e) if reader.asks.get() => return Err(self.asked(&text, Some(e.at), &[], s)),
            Err(e) if is_shell_form(&text, &e) => return Err(outside(e.at, s)),
            Err(e) if self.is_brace(&text, e.at) => return Err(self.braced(e.at, s)),
            Err(e) if reader.member.borrow().is_some() => {
                let (i, member) = reader.member.take().expect("a member");
                let source = &self.values[i].source;
                let given = quoted(&format!("{{{source}}}.{member}"));
                let within = "written within the braces";
                let fault = Fault::required(Shape::Form, given, "must be", within);
                let whole = format!("{{{source}.{member}}}");
                return Err(refusal(e.at, fault.hint(written(whole))));
            }
            // The code of a shell's session is no word of a template string.
            Err(mut e) if e.code.starts_with("session_") => {
                e.code = CODE;
                return Err(e);
            }
            Err(e) => return Err(e),
        };
        if let Some(i) = reader.read.borrow().iter().position(|read| !read) {
            let value = quoted(&format!("{{{}}}", self.values[i].source));
            let outside = "outside a string, a name in backticks, and a comment";
            let fault = Fault::required(Shape::Form, value.clone(), "must stand", outside);
            let hint = phrase!["write ", value, " without the marks around it"];
            return Err(refusal(NOWHERE, fault.hint(hint)));
        }
        Ok(made)
    }

    /// Whether the parser stopped at the `{` of a value in a plain text.
    fn is_brace(&self, text: &str, at: SourceSpan) -> bool {
        let rest = text.get(at.start as usize..).unwrap_or_default();
        self.values.is_empty() && rest.starts_with('{') && rest.contains('}')
    }

    /// The refusal of a plain text that writes a value as a template string does.
    fn braced(&self, at: SourceSpan, s: &dyn Syntax) -> Box<ParseFault> {
        let text = self.literals[0];
        // The braces of an `if` are those of r8.
        let is_plain = !text.contains("if ");
        let pieces = is_plain.then(|| values_in_braces(text)).flatten();
        let fault = Fault::required(
            Shape::Form,
            "a value in braces",
            "must stand",
            "in a template string",
        );
        let hint = pieces.and_then(|(literals, values)| s.template(&literals, &values));
        refusal(at, fault.hint_of(hint.map(written).or_else(|| example(s))))
    }

    /// The refusal of `@limit` at `at` in `text`, whose parse the values alone refuse, or,
    /// without a place, of the first name among `free`, names that have no value.
    fn asked(
        &self,
        text: &str,
        at: Option<SourceSpan>,
        free: &[String],
        s: &dyn Syntax,
    ) -> Box<ParseFault> {
        let tree = rtemis_r8_parser::parse(text).expect("the text is read");
        let mut asked = Vec::new();
        session_values(&tree, free, &mut asked);
        asked.sort_by_key(|(at, _)| at.start);
        let is_free = |(_, names): &&(SourceSpan, Vec<String>)| free.contains(&names[0]);
        let first = asked.iter().find(is_free).map(|(at, _)| *at);
        let (sign, at) = match at {
            Some(at) => ("@", at),
            None => ("", first.unwrap_or(NOWHERE)),
        };
        let (mut literals, mut values, mut end) = (Vec::new(), Vec::new(), 0);
        for (at, names) in &asked {
            let before = &text[end..at.start as usize];
            end = at.end as usize;
            let own = self.index(&names[0]);
            // A value stands between two spaces of its own.
            let before = own.map_or(before, |_| &before[..before.len() - 1]);
            literals.push(before.to_string());
            end += usize::from(own.is_some());
            let mut path = names.clone();
            if let Some(i) = own {
                path[0] = self.values[i].source.clone();
            }
            values.push(path.join("."));
        }
        literals.push(text[end..].to_string());
        let first = asked.iter().find(|(place, _)| *place == at);
        let names = first.map_or_else(String::new, |(_, names)| names.join("."));
        let fault = Fault::required(
            Shape::Form,
            quoted(&format!("{sign}{names}")),
            "must be",
            phrase![
                "written ",
                quoted(&format!("{{{names}}}")),
                " in a template string"
            ],
        );
        refusal(
            at,
            fault.hint_of(s.template(&literals, &values).map(written)),
        )
    }

    /// The record of the refusal `fault` of the text, given for the argument
    /// `argument`.
    pub fn refused(&self, argument: &str, fault: &ParseFault, s: &dyn Syntax) -> Diagnostic {
        let mut d = rule_text(argument, &self.shown(), fault, s);
        // The last value first, since `value_1` begins `value_10`.
        for (i, x) in self.values.iter().enumerate().rev() {
            let name = format!("@{}{i}", self.prefix);
            d.headline = d.headline.replace(&name, &format!("{{{}}}", x.source));
        }
        d
    }
}

/// The refusal of the function `op` at `at`, which gives one value for a whole array, as the
/// function of each item.
fn summary(op: Operator, at: SourceSpan) -> Box<ParseFault> {
    let expected = "a function of one item, not of a whole column";
    let fault = Fault::required(Shape::Form, Part::Op(op), "must be", expected);
    let table = quoted(&format!("x.select(\"age\").map(\"{}\")", op.as_str()));
    let hint = phrase!["for one value of a column, map its table, as in ", table];
    Box::new(ParseFault {
        code: "rule_type",
        at,
        fault: Box::new(fault.hint(hint)),
    })
}

/// The refusal `why` of the function `f` of a text, whose correction is a text, not a call
/// of `map()`, where the function does not read its element.
fn unread(why: Box<ParseFault>, f: &ParsedExpr, place: ExprPlace) -> Box<ParseFault> {
    let Fault::Read(ReadFault::Closure(ClosureFault::Unread { named, reads, .. })) = &*why.fault
    else {
        return why;
    };
    let fault = match f.kind() {
        ParsedExprKind::Path(names) if names.len() == 1 => {
            let name = &*names[0].0;
            let is_function = |n: &&str| {
                let read = rtemis_r8_parser::parse(n);
                read.is_ok_and(|e| bare_function(&e).is_some())
            };
            let known = Operator::ALL
                .iter()
                .map(|op| op.as_str())
                .filter(is_function);
            let near = crate::name::nearest(name, known);
            let expected = phrase![
                "the name of a function of r8, or an expression of ",
                Part::Token(ELEMENT)
            ];
            Fault::required(Shape::Form, quoted(name), "must be", expected)
                .hint_of(near.map(|n| phrase!["the nearest function is ", quoted(n)]))
        }
        _ => {
            let each = match place {
                ExprPlace::Arrays => ", which stands for each item",
                _ => ", which stands for each column",
            };
            let element = phrase![Part::Token(ELEMENT), each];
            let function = named.as_deref().and_then(|call| match call {
                Logic::Call { args, .. } => args.last(),
                _ => None,
            });
            let hint = function.map(|f| match reads {
                true => phrase!["write ", expr(f)],
                false => phrase!["to give the same for each, write ", expr(f)],
            });
            Fault::required(Shape::Form, "the function", "must read", element).hint_of(hint)
        }
    };
    Box::new(ParseFault {
        code: why.code,
        at: why.at,
        fault: Box::new(fault),
    })
}

/// The bare name of `text` that `e` refuses as the `skip_missing` of a call.
fn flag_name(text: &str, e: &ParseFault) -> Option<String> {
    let at = text.get(e.at.start as usize..e.at.end as usize)?;
    let read = rtemis_r8_parser::parse(at).ok()?;
    match read.kind() {
        ParsedExprKind::Path(names) if e.code == "rule_na_rm" => Some(names[0].0.to_string()),
        _ => None,
    }
}

/// Whether `e` refuses `val(x)`, or an `@` that no name follows, in `text`.
fn is_shell_form(text: &str, e: &ParseFault) -> bool {
    let before = text.get(..e.at.start as usize).unwrap_or_default();
    e.code == "val_in_text" || before.trim_end().ends_with('@')
}

/// An example of a template string of the syntax `s`.
fn example(s: &dyn Syntax) -> Option<Phrase> {
    let code = s.template(
        &["sbp > ".to_string(), String::new()],
        &["limit".to_string()],
    )?;
    Some(phrase!["write it as in ", quoted(&code)])
}

/// The refusal of a form of another host for a value from outside the text.
fn outside(at: SourceSpan, s: &dyn Syntax) -> Box<ParseFault> {
    let fault = Fault::required(
        Shape::Form,
        "a value from outside the expression",
        "must stand",
        "in braces in a template string",
    );
    let hint = example(s);
    refusal(at, fault.hint_of(hint))
}

/// `write CODE`.
fn written(code: String) -> Phrase {
    phrase!["write ", quoted(&code)]
}

/// The place and the names of each `@name` of `e`, and of each path whose first name is
/// one of `free`.
fn session_values(e: &ParsedExpr, free: &[String], out: &mut Vec<(SourceSpan, Vec<String>)>) {
    let written =
        |names: &[(Box<str>, SourceSpan)]| names.iter().map(|(n, _)| n.to_string()).collect();
    match e.kind() {
        ParsedExprKind::SessionValue(names) => out.push((e.span(), written(names))),
        ParsedExprKind::Path(names) if free.iter().any(|n| **n == *names[0].0) => {
            out.push((e.span(), written(names)));
        }
        _ => (e.operands().iter()).for_each(|x| session_values(x, free, out)),
    }
}

/// The parts of `text` around its values in braces, and the code of each; `None` where
/// the braces do not pair.
fn values_in_braces(text: &str) -> Option<(Vec<String>, Vec<String>)> {
    let (mut literals, mut values, mut rest) = (Vec::new(), Vec::new(), text);
    while let Some((before, after)) = rest.split_once('{') {
        let (value, after) = after.split_once('}')?;
        literals.push(before.to_string());
        values.push(value.to_string());
        rest = after;
    }
    literals.push(rest.to_string());
    Some((literals, values))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::{Double, RuleDef};
    use crate::problem::PythonSyntax;
    use crate::rules::NoSession;

    fn plain(text: &str) -> Logic {
        crate::rules::parse(text, ExprPlace::Filter, &NoSession).expect(text)
    }

    /// `limit`, 120; `sites`, two texts; and `saved`, a rule.
    fn value(source: &str) -> Interpolation {
        let value = match source {
            "limit" => SessionValue::Constant(Logic::Integer(120)),
            "sites" => SessionValue::Constant(plain(r#"["north", "a\"b"]"#)),
            "saved" => SessionValue::Rule(Box::new(RuleDef {
                id: None,
                invariant: plain("dbp > 80 || age > 65"),
                when: None,
                description: None,
                inherited_from: None,
            })),
            "nan" => SessionValue::Constant(Logic::Double(Double::value(f64::NAN))),
            _ => SessionValue::IntegerOutOfRange,
        };
        let source = source.to_string();
        let (conversion, format) = (None, String::new());
        Interpolation {
            source,
            conversion,
            format,
            value,
        }
    }

    fn read(literals: &[&str], values: &[&str]) -> Result<Logic, String> {
        let values = values.iter().map(|v| value(v)).collect();
        let text = TextGiven::template(literals.to_vec(), values);
        (text.parse(ExprPlace::Filter, &PythonSyntax)).map_err(|e| {
            text.refused("rule", &e, &PythonSyntax)
                .render(&PythonSyntax)
        })
    }

    #[test]
    fn a_value_enters_as_one_constant() {
        for (literals, values, same) in [
            (&["sbp > ", ""][..], &["limit"][..], "sbp > 120"),
            (&["sbp > ", " + 1"], &["limit"], "sbp > 120 + 1"),
            (&["", "^2 < sbp"], &["limit"], "120^2 < sbp"),
            (
                &["site in ", ""],
                &["sites"],
                r#"site in ["north", "a\"b"]"#,
            ),
            (
                &["value_0 > 1 && ", ""],
                &["saved"],
                "value_0 > 1 && (dbp > 80 || age > 65)",
            ),
            (
                &["if a > ", " { true } else { b == ", " }"],
                &["limit", "limit"],
                "if a > 120 { true } else { b == 120 }",
            ),
        ] {
            assert_eq!(read(literals, values), Ok(plain(same)), "{same}");
        }
    }

    #[test]
    fn a_function_is_a_name_an_expression_of_its_element_or_a_closure() {
        let function = |literals: &[&str], values: &[&str], place| {
            let values = values.iter().map(|v| value(v)).collect();
            let text = TextGiven::template(literals.to_vec(), values);
            let read = text.parse_function(place, &PythonSyntax);
            read.map_err(|e| text.refused("f", &e, &PythonSyntax).render(&PythonSyntax))
        };
        let (rows, items) = (ExprPlace::Calculation, ExprPlace::Arrays);
        for (literals, values, same) in [
            (&["sqrt"][..], &[][..], "map(x, sqrt)"),
            (&[".x * ", ""], &["limit"], "map(x, .x * 120)"),
            (&["|v| v - ", ""], &["limit"], "map(x, |v| v - 120)"),
        ] {
            let Logic::Call { args, .. } = plain(same) else {
                unreachable!()
            };
            let Logic::Closure(f) = &args[1] else {
                unreachable!()
            };
            assert_eq!(function(literals, values, items).as_ref(), Ok(&**f));
        }
        assert!(function(&["|v| v * age"], &[], rows).is_ok());
        for (text, place, words) in [
            ("|v| v * age", items, "write `t\"|v| v * {age}\"`"),
            ("maen", rows, "the nearest function is `mean`"),
            ("age * 2", rows, "stands for each column"),
            ("5", items, "stands for each item"),
        ] {
            let e = function(&[text], &[], place).expect_err(text);
            assert!(e.contains(words) && !e.contains("map("), "{e}");
        }
    }

    #[test]
    fn a_refusal_writes_the_template_string() {
        for (literals, values, texts) in [
            (
                &["sbp > ", "1"][..],
                &["limit"][..],
                &["not a number", "in `sbp > {limit}1`"][..],
            ),
            (
                &["site == \"", "\""],
                &["limit"],
                &[
                    "`{limit}` must stand outside a string",
                    "write `{limit}` without the marks",
                ],
            ),
            (
                &["`", "` > 1"],
                &["limit"],
                &["`{limit}` must stand outside a string"],
            ),
            (
                &["sbp > ", ".x"],
                &["limit"],
                &["`{limit}.x` must be written within the braces; write `{limit.x}`"],
            ),
            (
                &["sbp > ", ""],
                &["nan"],
                &[
                    "`{nan}` must hold one value, a list of values, or a rule, not NaN",
                    "give a number; `is_nan()` finds the rows where a column is NaN",
                ],
            ),
            (&["sbp > ", ""], &["big"], &["from -2,147,483,647"]),
            (
                &["sbp > @low && site != \"a\" && sbp < ", " && a > @x.y"],
                &["limit"],
                &[
                    "`@low` must be written `{low}` in a template string",
                    r#"write `t"sbp > {low} && site != \"a\" && sbp < {limit} && a > {x.y}"`"#,
                ],
            ),
            (
                &["sbp > @low"],
                &[],
                &[r#"write `t"sbp > {low}"`"#, "in `sbp > @low`"],
            ),
            (
                &["if a > @b { 1 } else { 2 }"],
                &[],
                &[r#"write `t"if a > {b} {{ 1 }} else {{ 2 }}"`"#],
            ),
            (
                &["sbp > {limit} && site == {s[\"a\"]}"],
                &[],
                &[
                    "a value in braces must stand in a template string",
                    r#"write `t"sbp > {limit} && site == {s["a"]}"`"#,
                ],
            ),
            (
                &["sbp > val(limit)"],
                &[],
                &[r#"write it as in `t"sbp > {limit}"`"#],
            ),
            (
                &["mean(age, skip_missing = flag) > 1"],
                &[],
                &[
                    "`flag` must be written `{flag}` in a template string",
                    r#"write `t"mean(age, skip_missing = {flag}) > 1"`"#,
                ],
            ),
            (
                &["mean(age, skip_missing = @flag) > 1"],
                &[],
                &[
                    "`@flag` must be written `{flag}` in a template string",
                    r#"write `t"mean(age, skip_missing = {flag}) > 1"`"#,
                ],
            ),
            (&["sbp > @"], &[], &["in braces in a template string"]),
            (
                &["if a > {b} { 1 } else { 2 }"],
                &[],
                &["in a template string; write it as in `t\"sbp > {limit}\"`"],
            ),
        ] {
            let said = read(literals, values).expect_err("a refusal");
            for text in texts {
                assert!(said.contains(text), "{text}: {said}");
            }
            assert!(
                !said.contains("value_") && !said.contains("session"),
                "{said}"
            );
        }
    }

    #[test]
    fn the_braces_of_r8_are_its_own() {
        assert!(read(&["if a > 1 { b > 1 } else { c > 2 }"], &[]).is_ok());
    }
}
