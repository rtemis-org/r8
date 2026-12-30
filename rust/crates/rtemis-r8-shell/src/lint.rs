//! The warnings of a statement: code that runs and is a mistake in every reading. Each is
//! decided by the text of the statement, whatever the cells of a table hold.

use rtemis_r8::diagnostic::messages::Message;
use rtemis_r8::diagnostic::{Diagnostic, Suggestion};
use rtemis_r8::ir::Operator;
use rtemis_r8::problem::Syntax;
use rtemis_r8_lang::{
    AssertedCondition, Call, ParsedExpr, Rationale, ScriptArgument, SourceSpan, Statement,
    StatementKind, StatementText, Value, ValueKind, corrected, marked, parse, passages,
};
use rtemis_r8_parser::ParsedExprKind;

use crate::possible::is_possible;
use crate::session::{Failure, SYNTAX, Session};

/// `(text, statements) -> warnings`: each line of a passage of prose of `text` that is a whole
/// statement, a binding or a pipeline. A lost mark `"""` turns the statements after it into
/// prose. The lines of an example, between two lines of three backticks, have none.
pub fn statements_in_prose(text: &str, statements: &[StatementText]) -> Vec<Failure> {
    let is_statement = |line: &str| {
        parse(line).is_ok_and(|script| match script.statements() {
            [s] => match s.kind() {
                StatementKind::Binding { .. } => true,
                StatementKind::Value(v) => matches!(v.kind(), ValueKind::Pipeline { .. }),
                _ => false,
            },
            _ => false,
        })
    };
    let mut found = Vec::new();
    for passage in passages(text, statements) {
        let mut start = passage.start;
        let mut is_example = false;
        for whole in text[range(passage)].split_inclusive('\n') {
            let line = whole.trim();
            is_example ^= line.starts_with("```");
            if !is_example && is_statement(line) {
                let start = start + whole.find(line).unwrap_or_default() as u32;
                let end = start + line.len() as u32;
                found.push(Warning::InProse { line }.record(SourceSpan { start, end }, text));
            }
            start += whole.len() as u32;
        }
    }
    found
}

/// `(argument, text) -> warning`: the argument `a` of a script that has lines of `///` and no
/// description, with the correction that makes the one of the other.
fn undescribed(a: &ScriptArgument, text: &str) -> Option<Failure> {
    let rationale = a.rationale().filter(|_| a.description().is_none())?;
    let words = Rationale::paragraphs(rationale.text()).join(" ");
    let attribute = format!("#[description({})]", SYNTAX.string(&words));
    let correction = corrected(text, range(rationale.span()), &attribute);
    let warning = Warning::Undescribed {
        name: a.parameter().name().name(),
        attribute: &attribute,
    };
    Some(Failure {
        correction,
        ..warning.record(rationale.span(), text)
    })
}

impl Session {
    /// `(statement, text) -> warnings`: the mistakes in `s`, a statement of `text` that
    /// the session takes, in the order of the text.
    pub(crate) fn warnings(&self, s: &Statement, text: &str) -> Vec<Failure> {
        let mut found = Vec::new();
        if let StatementKind::Binding { value, .. } | StatementKind::Value(value) = s.kind() {
            expressions(value, &mut |e| self.warnings_of(e, text, &mut found));
            // `mean(filter(x, .x > 3 && .x < 1))`, a calculation over an array.
            if let ValueKind::Expression(e) = value.kind()
                && holds_function(e)
            {
                self.warnings_of(e, text, &mut found);
            }
            self.read_values(value, s.span(), text, &mut found);
        }
        if let StatementKind::Assertion(a) = s.kind() {
            for v in a.conditions().iter().map(AssertedCondition::value) {
                // A bare name is a column where the assertion names a table.
                match v.expression() {
                    Some(e) if a.table().is_some() || holds_function(e) => {
                        self.warnings_of(e, text, &mut found);
                    }
                    _ => expressions(v, &mut |e| self.warnings_of(e, text, &mut found)),
                }
            }
        }
        if let StatementKind::Arguments(arguments) = s.kind() {
            found.extend(arguments.iter().filter_map(|a| undescribed(a, text)));
        }
        found.sort_by_key(|w| w.at.start);
        found
    }

    /// Adds the warning of `v`, the value of the statement at `at`, where it is a calculation
    /// outside a table that reads a saved value whose name a column has as well.
    fn read_values(&self, v: &Value, at: SourceSpan, text: &str, found: &mut Vec<Failure>) {
        if let ValueKind::Expression(e) = v.kind()
            && matches!(e.kind(), ParsedExprKind::Call { .. })
            && let Some(meant) = self.over_columns(e, at, text)
            && self.get(&meant.column).is_some()
        {
            let warning = Warning::ValueOverColumn {
                name: &meant.column,
                table: meant.table,
                reader: "this line",
                instead: &meant.call,
            };
            found.push(warning.record(e.span(), text));
        }
    }

    /// Adds the warnings of `e` and of the expressions in it to `found`.
    fn warnings_of(&self, e: &ParsedExpr, text: &str, found: &mut Vec<Failure>) {
        let part = |e: &ParsedExpr| &text[range(e.span())];
        if let ParsedExprKind::Call { op, args } = e.kind() {
            match &**args {
                [a, b] if is_comparison(*op) && is_same_name(a, b) => {
                    let name = part(b);
                    // The value of the script may be meant on the right.
                    let marks = !reads_item(b) && self.get(name).is_some();
                    let correction = marks
                        .then(|| corrected(text, range(b.span()), &format!("@{name}")))
                        .flatten();
                    let warning = Warning::OperandsEqual {
                        comparison: part(e),
                        name,
                        is_item: reads_item(b),
                        corrected: correction.as_ref().map(|c| &*c.line),
                    };
                    let warning = warning.record(e.span(), text);
                    found.push(Failure {
                        correction,
                        ..warning
                    });
                }
                [_, list] if *op == Operator::In => {
                    let items = list.operands();
                    let is_repeated =
                        |i: &usize| items[..*i].iter().any(|x| is_equal(x, &items[*i]));
                    for i in (0..items.len()).filter(is_repeated) {
                        let item = part(&items[i]);
                        found.push(Warning::ItemRepeated { item }.record(items[i].span(), text));
                    }
                }
                _ if *op == Operator::And && !is_possible(&[(e, true)]) => {
                    let (condition, is_item) = (part(e), reads_item(e));
                    let warning = Warning::Impossible { condition, is_item };
                    found.push(warning.record(e.span(), text));
                    // A pair among several that is impossible is the same mistake.
                    return parts_of(e, &mut |x| self.warnings_of(x, text, found));
                }
                branches if *op == Operator::If => {
                    // Each condition stands before its value, and the last value alone.
                    let mut earlier: Vec<(&ParsedExpr, bool)> = Vec::new();
                    for [e, _] in branches.as_chunks().0 {
                        let reached = [&earlier[..], &[(e, true)]].concat();
                        if is_possible(&[(e, true)]) && !is_possible(&reached) {
                            let (condition, is_item) = (part(e), reads_item(e));
                            let warning = Warning::Unreached { condition, is_item };
                            found.push(warning.record(e.span(), text));
                        }
                        earlier.push((e, false));
                    }
                }
                _ => {}
            }
        }
        e.operands()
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
        ValueKind::Call(c) => of_call(c, take),
        ValueKind::List(items) => items.iter().for_each(|v| expressions(v, take)),
        ValueKind::Pipeline {
            expression: Some(e),
            ..
        } => take(e),
        ValueKind::Pipeline { input, calls, .. } => {
            expressions(input, take);
            calls.iter().for_each(|c| of_call(c, take));
        }
        _ => {}
    }
}

/// The operands of `e`, and whether its second one is a function of an item: the condition
/// of `any()`, `all()`, and `filter()`, and the function of `map()`.
fn operands_of(e: &ParsedExpr) -> (&[ParsedExpr], bool) {
    use Operator as O;
    let takes_function = matches!(e.kind(), ParsedExprKind::Call { op, args }
        if matches!(op, O::Any | O::All | O::Map | O::Filter) && args.len() > 1);
    (e.operands(), takes_function)
}

/// Whether `e` holds a function of an item.
fn holds_function(e: &ParsedExpr) -> bool {
    let (operands, takes_function) = operands_of(e);
    takes_function || operands.iter().any(holds_function)
}

/// Whether `e` reads the item of the function around it, those of the functions in it left
/// out.
fn reads_item(e: &ParsedExpr) -> bool {
    let (operands, takes_function) = operands_of(e);
    let read = if takes_function {
        &operands[..1]
    } else {
        operands
    };
    matches!(e.kind(), ParsedExprKind::Element(_)) || read.iter().any(reads_item)
}

/// What a condition takes or leaves: the items of an array, or the rows of a table.
fn taken(is_item: bool) -> &'static str {
    match is_item {
        true => "item",
        false => "row",
    }
}

fn range(at: SourceSpan) -> std::ops::Range<usize> {
    at.start as usize..at.end as usize
}

/// Gives `take` each of the conditions that `&&` joins in `e`.
fn parts_of(e: &ParsedExpr, take: &mut impl FnMut(&ParsedExpr)) {
    match e.kind() {
        ParsedExprKind::Call { op, args } if *op == Operator::And => {
            args.iter().for_each(|x| parts_of(x, take));
        }
        _ => take(e),
    }
}

pub(crate) fn is_comparison(op: Operator) -> bool {
    use Operator as O;
    matches!(
        op,
        O::StrictEq | O::StrictNe | O::Lt | O::Le | O::Gt | O::Ge
    )
}

/// Whether `a` and `b` are one column, or one value of the session.
pub(crate) fn is_same_name(a: &ParsedExpr, b: &ParsedExpr) -> bool {
    use ParsedExprKind::{Element, Path, SessionValue};
    match (a.kind(), b.kind()) {
        (Path(a), Path(b)) | (Element(a), Element(b)) | (SessionValue(a), SessionValue(b)) => {
            a.iter().map(|(n, _)| n).eq(b.iter().map(|(n, _)| n))
        }
        _ => false,
    }
}

/// The number that `e` writes, an integer or a double.
pub(crate) fn number(e: &ParsedExpr) -> Option<f64> {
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
        /// Whether the name is that of an item, in a function.
        is_item: bool,
        corrected: Option<&'a str>,
    },
    /// `age > 65 && age < 18`.
    Impossible { condition: &'a str, is_item: bool },
    /// `crp > 20` after the branch of `crp > 10`.
    Unreached { condition: &'a str, is_item: bool },
    /// `site in ["A", "A"]`.
    ItemRepeated { item: &'a str },
    /// `high = crp > 10`, where `crp` is a value and a column of `table`, and what to write
    /// `instead` for the column.
    ValueOverColumn {
        name: &'a str,
        table: &'a str,
        /// What reads the value.
        reader: &'a str,
        instead: &'a str,
    },
    /// `labs = read_table("labs.csv")` in a passage of prose.
    InProse { line: &'a str },
    /// An argument of a script with lines of `///` alone, and the attribute that holds their
    /// words.
    Undescribed { name: &'a str, attribute: &'a str },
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
            Warning::Impossible { .. } => "warn_condition_impossible",
            Warning::Unreached { .. } => "warn_branch_unreached",
            Warning::ItemRepeated { .. } => "warn_item_repeated",
            Warning::ValueOverColumn { .. } => "warn_value_over_column",
            Warning::InProse { .. } => "warn_statement_in_prose",
            Warning::Undescribed { .. } => "warn_argument_undescribed",
        }
    }

    fn text(&self, _: &dyn Syntax) -> String {
        match self {
            Warning::OperandsEqual {
                comparison, name, ..
            } => format!("`{comparison}` compares `{name}` with itself."),
            Warning::Impossible { condition, is_item } => {
                format!("No {} can match `{condition}`.", taken(*is_item))
            }
            Warning::Unreached { condition, is_item } => {
                let taken = taken(*is_item);
                format!(
                    "No {taken} reaches the branch of `{condition}`: an earlier branch takes each \
                     {taken} that matches it."
                )
            }
            Warning::ItemRepeated { item } => format!("The list holds `{item}` more than once."),
            Warning::ValueOverColumn {
                name,
                table,
                reader,
                ..
            } => {
                format!(
                    "`{name}` is both a saved value and a column of `{table}`, and {reader} reads \
                     the saved value."
                )
            }
            Warning::InProse { line } => {
                format!("`{line}` stands between two lines of `\"\"\"`, so r8 does not run it.")
            }
            Warning::Undescribed { name, .. } => format!(
                "The argument `{name}` has no description. Its lines of `///` say why the script \
                 takes it, not what it is."
            ),
        }
    }

    fn suggestions(&self, _: &dyn Syntax) -> Vec<Suggestion> {
        let words = match self {
            Warning::OperandsEqual {
                corrected: Some(line),
                ..
            } => line.to_string(),
            Warning::OperandsEqual {
                name,
                is_item: true,
                ..
            } => format!(
                "compare `{name}` with another value; `is_missing({name})` is true for a missing \
                 item"
            ),
            Warning::OperandsEqual { name, .. } => format!(
                "compare `{name}` with another column or with a value; `is_missing({name})` is \
                 true where a cell is missing"
            ),
            Warning::Impossible { .. } => {
                "correct a value, or write `||` where one of the conditions is enough".to_string()
            }
            Warning::Unreached { .. } => {
                "put the narrower condition first, or correct a value".to_string()
            }
            Warning::ItemRepeated { .. } => {
                "remove it, or write the value that is meant in its place".to_string()
            }
            Warning::ValueOverColumn { instead, .. } => {
                format!("for the column, write `{instead}`")
            }
            Warning::InProse { .. } => "to run it, move it below the passage".to_string(),
            Warning::Undescribed { attribute, .. } => format!(
                "if those lines say what it is, write `{attribute}` in their place; if not, add \
                 a line of that form below them"
            ),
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

    /// An argument with `///` alone has a warning, and the correction writes a description.
    #[test]
    fn an_argument_states_what_it_is() {
        let of = |argument: &str| {
            let text = format!("args {{\n{argument}\n}}");
            let mut session = Session::following();
            let s = &statements(&text)[0];
            let found = session.follow(s, &text).warnings.pop()?;
            let new = found.correction.expect("a correction");
            let place = super::range(new.at);
            let now = [&text[..place.start], &new.new, &text[place.end..]].concat();
            assert!(
                session
                    .follow(&statements(&now)[0], &now)
                    .warnings
                    .is_empty()
            );
            Some(new.new)
        };
        let two = "  /// The \"lowest\" CRP.\n  /// In mg/L.\n  a: double = 5";
        let expected = "#[description(\"The \\\"lowest\\\" CRP. In mg/L.\")]";
        assert_eq!(of(two).as_deref(), Some(expected));
        assert_eq!(
            of("  /// Why.\n  #[description(\"What.\")]\n  a: double = 5"),
            None
        );
        assert_eq!(of("  a: double = 5"), None);
    }

    #[test]
    fn a_mistake_that_runs_has_a_warning() {
        for (text, expected) in [
            ("labs |> filter(age > age)", "operands_equal: age > age"),
            (
                "labs |> filter(age > 65 && age < 18)",
                "condition_impossible: age > 65 && age < 18",
            ),
            (
                "labs |> filter(id == 1 && 5 < age && !(age > 5))",
                "condition_impossible: id == 1 && 5 < age && !(age > 5)",
            ),
            (
                "labs |> filter(age > 5 && age <= 5.0 || id == 1)",
                "condition_impossible: age > 5 && age <= 5.0",
            ),
            (
                "labs |> filter(site == \"A\" && site == \"B\")",
                "condition_impossible: site == \"A\" && site == \"B\"",
            ),
            (
                "labs |> filter(site in [\"A\", \"B\"] && site == \"C\")",
                "condition_impossible: site in [\"A\", \"B\"] && site == \"C\"",
            ),
            (
                "labs |> set({x: if age > 10 { 1 } else if age > 20 { 2 } else { 3 }})",
                "branch_unreached: age > 20",
            ),
            (
                "labs |> set({x: if age > 1 { 1 } else if age <= 0 { 2 } else if age < 0 && id == 1 { 3 } else { 4 }})",
                "branch_unreached: age < 0 && id == 1",
            ),
            (
                "labs |> filter(crp >= crp)",
                "operands_equal: crp >= crp -> @crp",
            ),
            (
                "filter(labs, age > 1 && !(`a b` == `a b`))",
                "operands_equal: `a b` == `a b`",
            ),
            ("rule(a.b != a.b)", "operands_equal: a.b != a.b"),
            (
                "assert labs {\n  crp >= crp\n  age > 65 && age < 18\n}",
                "operands_equal: crp >= crp -> @crp; condition_impossible: age > 65 && age < 18",
            ),
            (
                "assert { any([1, 2], .x > 3 && .x < 1) }",
                "condition_impossible: .x > 3 && .x < 1",
            ),
            (
                "labs |> set({x: if @crp < @crp { 1 } else { 2 }})",
                "operands_equal: @crp < @crp",
            ),
            (
                "labs |> join(labs |> filter(age < age), by = id)",
                "operands_equal: age < age",
            ),
            (
                "labs |> filter(site in [\"A\", \"B\", \"A\", \"A\"])",
                "item_repeated: \"A\"; item_repeated: \"A\"",
            ),
            ("labs |> filter(age in [1, 2.5, 1.0])", "item_repeated: 1.0"),
            (
                "filter([1, 4], |crp| crp > crp)",
                "operands_equal: crp > crp",
            ),
            (
                "y = mean(filter([1, 4], .x > 3 && .x < 1))",
                "condition_impossible: .x > 3 && .x < 1",
            ),
            (
                "map([1, 4], if .x > 1 { 1 } else if .x > 2 { 2 } else { 3 })",
                "branch_unreached: .x > 2",
            ),
            ("[1, 4] |> filter(|a| a > 1 && any([1, 2], |b| b < 0))", ""),
            ("[1, 4] |> filter(|a| any([1, 2], |b| a > b))", ""),
        ] {
            assert_eq!(warnings(text), expected, "{text}");
        }
    }

    /// A saved value and a column can have one name, and the place decides which one is read.
    #[test]
    fn a_saved_value_with_the_name_of_a_column_has_a_warning() {
        let place = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files/labs.csv");
        let place = crate::tests::path_text(place);
        let mut session = Session::new();
        let before = format!("labs = read_table(\"{place}\")\ncrp = 5\nlow = 1\nsite = \"id\"");
        let ran = session.run(&before, &mut crate::Transcript::default());
        ran.expect("a session");
        let warned = |text: &str| -> Vec<String> {
            let script = rtemis_r8_lang::parse(text).expect(text);
            let found = session.warnings(&script.statements()[0], text);
            let told = found.iter().map(|w| crate::message_text(&w.error));
            told.map(|t| t.lines().last().unwrap_or_default().trim().to_string())
                .collect()
        };
        for (text, instead) in [
            ("high = crp > 10", "labs |> set({high: crp > 10})"),
            ("high = crp > low", "labs |> set({high: crp > @low})"),
        ] {
            let expected = format!("Suggestion: for the column, write `{instead}`");
            assert_eq!(warned(text), [expected], "{text}");
        }
        for text in [
            "high = low + 1",
            "crp > 10",
            "high = crp",
            "labs |> filter(crp > @crp)",
            "labs |> summarize({n: n()}, by = site)",
            "labs |> summarize({n: n()}, by = \"site\")",
            "labs |> draw_scatter(age, crp, group = site)",
        ] {
            assert!(warned(text).is_empty(), "{text}");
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
            "labs |> filter(age > 18 && age < 65 && age != 40)",
            "labs |> filter(65 < age && (id == 1 || 18 >= age && 5 < age))",
            // A column of doubles holds a number between them.
            "labs |> filter(age > 17 && age < 18)",
            "labs |> filter(age > 65 && years < 18 && a.age < 1 && log(age) < 1)",
            "labs |> filter(age > @crp && age < 1)",
            // Two texts can write one time.
            "labs |> filter(at == \"2026-01-01\" && at == \"2026-01-01T00:00:00\")",
            // The order of texts depends on the type of the column.
            "labs |> filter(site != \"A\" && site > \"C\" && site < \"B\")",
            "labs |> set({x: if age > 20 { 1 } else if age > 10 { 2 } else { 3 }})",
            "labs |> set({x: if age > 10 && id == 1 { 1 } else if age > 20 { 2 } else { 3 }})",
            "labs |> set({x: if age > 10 { 1 } else if is_missing(age) || age > 20 { 2 } else { 3 }})",
            // An error is said alone.
            "labs |> filter(age > age, no = 1)",
        ] {
            assert_eq!(warnings(text), "", "{text}");
        }
    }

    /// A binding or a pipeline that is a whole line of prose has a warning, and words, names,
    /// and the lines of an example have none.
    #[test]
    fn a_statement_in_prose_has_a_warning() {
        let text = "\"\"\"\nWe keep adults\nage\n  labs = f(\"a\")\nlabs |> head(5)\n\
                    ```r8\nx = 1\n```\nfilter(labs)\n\"\"\"\ny = 1";
        let found = super::statements_in_prose(text, &statements(text));
        let of = |f: &crate::Failure| [&*f.error.code, ": ", &text[super::range(f.at)]].concat();
        let found: Vec<_> = found.iter().map(of).collect();
        assert_eq!(
            found.join("; "),
            "statement_in_prose: labs = f(\"a\"); statement_in_prose: labs |> head(5)"
        );
    }
}
