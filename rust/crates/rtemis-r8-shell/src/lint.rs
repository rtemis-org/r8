//! The warnings of a statement: code that runs and is a mistake in every reading. Each is
//! decided by the text of the statement, whatever the cells of a table hold.

use rtemis_r8::diagnostic::messages::Message;
use rtemis_r8::diagnostic::{Diagnostic, Suggestion};
use rtemis_r8::ir::Operator;
use rtemis_r8::problem::Syntax;
use rtemis_r8_lang::{
    Call, ParsedExpr, SourceSpan, Statement, StatementKind, Value, ValueKind, corrected, marked,
};
use rtemis_r8_parser::ParsedExprKind;

use crate::calculation::operands;
use crate::session::{Failure, SYNTAX, Session};

impl Session {
    /// `(statement, text) -> warnings`: the mistakes in `s`, a statement of `text` that
    /// the session takes, in the order of the text.
    pub(crate) fn warnings(&self, s: &Statement, text: &str) -> Vec<Failure> {
        let mut found = Vec::new();
        if let StatementKind::Binding { value, .. } | StatementKind::Value(value) = s.kind() {
            expressions(value, &mut |e| self.warnings_of(e, text, &mut found));
        }
        found.sort_by_key(|w| w.at.start);
        found
    }

    /// Adds the warnings of `e` and of the expressions in it to `found`.
    fn warnings_of(&self, e: &ParsedExpr, text: &str, found: &mut Vec<Failure>) {
        let part = |e: &ParsedExpr| &text[range(e.span())];
        if let ParsedExprKind::Call { op, args } = e.kind() {
            match &**args {
                [a, b] if is_comparison(*op) && is_same_name(a, b) => {
                    let name = part(b);
                    // The value of the script may be meant on the right.
                    let marks = self.get(name).is_some();
                    let correction = marks
                        .then(|| corrected(text, range(b.span()), &format!("@{name}")))
                        .flatten();
                    let warning = Warning::OperandsEqual {
                        comparison: part(e),
                        name,
                        corrected: correction.as_ref().map(|c| &*c.line),
                    };
                    let warning = warning.record(e.span(), text);
                    found.push(Failure {
                        correction,
                        ..warning
                    });
                }
                [_, list] if *op == Operator::In => {
                    let items = operands(list);
                    let is_repeated =
                        |i: &usize| items[..*i].iter().any(|x| is_equal(x, &items[*i]));
                    for i in (0..items.len()).filter(is_repeated) {
                        let item = part(&items[i]);
                        found.push(Warning::ItemRepeated { item }.record(items[i].span(), text));
                    }
                }
                _ => {}
            }
        }
        operands(e)
            .iter()
            .for_each(|x| self.warnings_of(x, text, found));
    }
}

/// Gives `take` each expression in `v` that reads the columns of a table: those in the
/// arguments of a call, and a rule.
fn expressions(v: &Value, take: &mut impl FnMut(&ParsedExpr)) {
    fn of_call(c: &Call, take: &mut impl FnMut(&ParsedExpr)) {
        c.arguments()
            .iter()
            .for_each(|a| of_argument(a.value(), take));
    }
    fn of_argument(v: &Value, take: &mut impl FnMut(&ParsedExpr)) {
        match v.kind() {
            ValueKind::Expression(e) => take(e),
            ValueKind::Record(entries) => {
                entries.iter().for_each(|e| of_argument(e.value(), take));
            }
            _ => expressions(v, take),
        }
    }
    match v.kind() {
        ValueKind::Rule(e) => take(e),
        ValueKind::Call(c) => of_call(c, take),
        ValueKind::List(items) => items.iter().for_each(|v| expressions(v, take)),
        ValueKind::Pipeline { input, calls } => {
            expressions(input, take);
            calls.iter().for_each(|c| of_call(c, take));
        }
        _ => {}
    }
}

fn range(at: SourceSpan) -> std::ops::Range<usize> {
    at.start as usize..at.end as usize
}

fn is_comparison(op: Operator) -> bool {
    use Operator as O;
    matches!(
        op,
        O::StrictEq | O::StrictNe | O::Lt | O::Le | O::Gt | O::Ge
    )
}

/// Whether `a` and `b` are one column, or one value of the session.
fn is_same_name(a: &ParsedExpr, b: &ParsedExpr) -> bool {
    use ParsedExprKind::{Path, SessionValue};
    match (a.kind(), b.kind()) {
        (Path(a), Path(b)) | (SessionValue(a), SessionValue(b)) => {
            a.iter().map(|(n, _)| n).eq(b.iter().map(|(n, _)| n))
        }
        _ => false,
    }
}

/// The number that `e` writes, an integer or a double.
fn number(e: &ParsedExpr) -> Option<f64> {
    match e.kind() {
        ParsedExprKind::Integer(i) => Some(f64::from(*i)),
        ParsedExprKind::Double(x) => Some(*x),
        _ => None,
    }
}

/// Whether `a` and `b` are constants that equal the same cells.
fn is_equal(a: &ParsedExpr, b: &ParsedExpr) -> bool {
    match (a.kind(), b.kind()) {
        (ParsedExprKind::String(a), ParsedExprKind::String(b)) => a == b,
        _ => number(a).is_some_and(|a| number(b) == Some(a)),
    }
}

/// A warning, with the parts of the text that it names.
enum Warning<'a> {
    /// `crp > crp`, and the line with `@crp` where the session holds a value `crp`.
    OperandsEqual {
        comparison: &'a str,
        name: &'a str,
        corrected: Option<&'a str>,
    },
    /// `site in ["A", "A"]`.
    ItemRepeated { item: &'a str },
}

impl Warning<'_> {
    /// The record of the warning of the part `at` of `text`.
    fn record(&self, at: SourceSpan, text: &str) -> Failure {
        let mut error = Diagnostic::message(self, SYNTAX);
        error.detail = Some(marked(text, at));
        Failure {
            error,
            at,
            correction: None,
        }
    }
}

impl Message for Warning<'_> {
    fn key(&self) -> &'static str {
        match self {
            Warning::OperandsEqual { .. } => "warn_operands_equal",
            Warning::ItemRepeated { .. } => "warn_item_repeated",
        }
    }

    fn text(&self, _: &dyn Syntax) -> String {
        match self {
            Warning::OperandsEqual {
                comparison, name, ..
            } => format!("`{comparison}` compares `{name}` with itself."),
            Warning::ItemRepeated { item } => format!("The list holds `{item}` more than once."),
        }
    }

    fn suggestions(&self) -> Vec<Suggestion> {
        let words = match self {
            Warning::OperandsEqual {
                corrected: Some(line),
                ..
            } => line.to_string(),
            Warning::OperandsEqual { name, .. } => format!(
                "compare `{name}` with another column or with a value; `is_missing({name})` is \
                 true where a cell is missing"
            ),
            Warning::ItemRepeated { .. } => {
                "remove it, or write the value that is meant in its place".to_string()
            }
        };
        vec![Suggestion::words(words)]
    }
}

#[cfg(test)]
mod tests {
    use rtemis_r8_lang::statements;

    use crate::Session;

    /// The warnings of `text` after a line that reads a table: the code, the marked part,
    /// and the text that a correction writes there.
    fn warnings(text: &str) -> String {
        let text = format!("labs = read(\"labs.r8d\")\ncrp = 5\n{text}");
        let mut session = Session::following();
        let mut found = Vec::new();
        for s in statements(&text) {
            for w in session.follow(&s, &text).warnings {
                let new = w.correction.map(|c| [" -> ", &c.new].concat());
                let part = &text[super::range(w.at)];
                found.push(format!(
                    "{}: {part}{}",
                    w.error.code,
                    new.unwrap_or_default()
                ));
            }
        }
        found.join("; ")
    }

    #[test]
    fn a_mistake_that_runs_has_a_warning() {
        for (text, expected) in [
            ("labs |> filter(age > age)", "operands_equal: age > age"),
            (
                "labs |> filter(crp >= crp)",
                "operands_equal: crp >= crp -> @crp",
            ),
            (
                "filter(labs, age > 1 && !(`a b` == `a b`))",
                "operands_equal: `a b` == `a b`",
            ),
            ("rule { a.b != a.b }", "operands_equal: a.b != a.b"),
            (
                "labs |> set({x: if @crp < @crp { 1 } else { 2 }})",
                "operands_equal: @crp < @crp",
            ),
            (
                "labs |> join(labs |> filter(age < age), by = \"id\")",
                "operands_equal: age < age",
            ),
            (
                "labs |> filter(site in [\"A\", \"B\", \"A\", \"A\"])",
                "item_repeated: \"A\"; item_repeated: \"A\"",
            ),
            ("labs |> filter(age in [1, 2.5, 1.0])", "item_repeated: 1.0"),
        ] {
            assert_eq!(warnings(text), expected, "{text}");
        }
    }

    #[test]
    fn what_can_be_meant_has_no_warning() {
        for text in [
            "labs |> filter(crp > @crp)",
            "labs |> filter(a.b > a.c && log(age) > age)",
            "labs |> set({x: age - age, y: age / age})",
            "labs |> filter(site in [\"A\", \"a\", \"1\"] || age in [1, -1])",
            "labs |> filter(site in [@crp, @crp])",
            "labs |> filter(all(doses, .x > 1))",
            // An error is said alone.
            "labs |> filter(age > age, no = 1)",
        ] {
            assert_eq!(warnings(text), "", "{text}");
        }
    }
}
