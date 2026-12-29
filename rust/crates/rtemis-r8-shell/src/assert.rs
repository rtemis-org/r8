//! The statement `assert`, which tests conditions in each row of a table, or over values of the
//! session, and ends the run where one is not true.
//!
//! The core tests the rows and words what failed ([`rtemis_r8::assertion`]). A condition of a
//! table is read as the condition of a call of `filter()` over that table, so that both take the
//! same conditions and refuse the others in the same words.

use rtemis_r8::assertion::{AssertedCondition, NotTested, Written, check_conditions};
use rtemis_r8::diagnostic::Suggestion;
use rtemis_r8::diagnostic::assertion::{AssertionFailed, met, untested};
use rtemis_r8::ir::{Logic, Operator, RuleDef};
use rtemis_r8::problem::Segment;
use rtemis_r8::rules::fault::{code, phrase_of};
use rtemis_r8::rules::{AggregateNa, Diagnosis, ExprPlace, ParseFault, Shown, Tally};
use rtemis_r8::table::owned::{ArrayValue, OwnedColumn, OwnedView};
use rtemis_r8_lang::{
    Argument, AssertedCondition as Condition, Assertion, Call, Correction, Identifier, ParsedExpr,
    SourceSpan, StatementKind, ValueKind, corrected, marked, parse,
};
use rtemis_r8_parser::ParsedExprKind;
use rtemis_r8_run::tables::{constant_of_cell, is_summary};

use crate::calculation::{bare_names, marked_names, over_rows, typed, with_names};
use crate::call::Given;
use crate::complete::bare;
use crate::highlight::{Highlight, highlight_tokens};
use crate::lint::is_comparison;
use crate::refusal::{self as refuse, Refusal};
use crate::session::{Run, SYNTAX, Session};
use crate::value::{Table, Value};

/// The word that begins the statement.
pub(crate) const ASSERT: &str = "assert";

impl Session {
    /// `(assertion, run) -> nothing`: tests the conditions of `a`, a statement of the text of
    /// `run`, and refuses the statement where one is not true. A session that follows a text
    /// refuses the conditions that cannot be tested alone.
    pub(crate) fn assert(&self, a: &Assertion, run: &mut Run<'_>) -> Result<(), Refusal> {
        match a.table() {
            Some(table) => self.assert_rows(table, a.conditions(), run),
            None => self.assert_values(a.conditions(), run),
        }
    }

    fn assert_rows(
        &self,
        table: &Identifier,
        conditions: &[Condition],
        run: &mut Run<'_>,
    ) -> Result<(), Refusal> {
        let (name, at) = (table.name(), table.span());
        let held = match self.get(name) {
            Some(Value::Table(x)) => Some(x),
            Some(Value::Unknown) => None,
            Some(other) => {
                let mut held = self.bindings();
                let table = held.find(|(_, v)| matches!(v, Value::Table(_)));
                let found = other.printed_kind().ok_or_else(|| other.text());
                let table = table.map(|(n, _)| n);
                return Err(refuse::not_a_table(name, false, at, found, table));
            }
            None => return Err(refuse::unknown_name(name, at, false, self)),
        };
        run.reads.push(name.into());
        let mut asserted = Vec::with_capacity(conditions.len());
        for c in conditions {
            match self.condition_of_rows(table, c, run) {
                // A later condition can have a mistake that the text decides.
                Err(Refusal::NotKnown) => {}
                read => asserted.push(read?),
            }
        }
        let Some(x) = held.filter(|_| asserted.len() == conditions.len()) else {
            return Ok(());
        };
        // The type of the table states levels, units, and sensitive columns.
        let own = Some(&*x.table_type().def().columns);
        let tested = check_conditions(OwnedView::new(x), own, &asserted, &*self.declarations);
        let mut tested = tested.map_err(|why| self.untestable(table, conditions, why, run))?;
        for (c, tally) in conditions.iter().zip(&mut tested.tallies) {
            if self.reads_sensitive(c) {
                withhold(tally);
            }
        }
        if self.follows {
            return Ok(());
        }
        let (rows, tallies) = (tested.rows, &tested.tallies);
        self.judge(Some(name), rows, conditions, (&asserted, tallies), run)
    }

    /// The condition `c` over the rows of `table`, as `filter()` reads it. The name of a rule
    /// alone, `@adult`, gives the rule with its `when`, and its description where no `///` stands
    /// above the condition.
    fn condition_of_rows(
        &self,
        table: &Identifier,
        c: &Condition,
        run: &mut Run<'_>,
    ) -> Result<AssertedCondition, Refusal> {
        let rationale = c.rationale().map(|r| r.text().to_string());
        if let Some(ParsedExprKind::SessionValue(names)) =
            c.value().expression().map(ParsedExpr::kind)
            && let [(name, _)] = &**names
            && let Some(Value::Rule(rule)) = self.get(name)
        {
            let mut rule = RuleDef::clone(rule);
            rule.description = rationale.or(rule.description);
            return Ok(AssertedCondition {
                rule,
                written: None,
            });
        }
        if let Some((op, at, of)) = c.value().expression().and_then(over_rows)
            && let of = one_line(part(run.text, of))
            && self.get(table.name()).is_some_and(|x| !is_column(x, &of))
        {
            let refused = refuse::every_row(op, &of, true, "rule", at);
            let (write, why) = match op {
                Operator::Any => (
                    format!("count({of}) > 0"),
                    ", which is true where a row has it",
                ),
                _ => (of, ", which is tested in every row"),
            };
            let hint = ["write ".into(), code(&write), why.into()];
            return Err(refuse::hinted(refused, phrase_of(hint)));
        }
        let invariant = self.as_filter(table, c, run, |call, run| {
            let read = self.arguments(call, None, run)?;
            let mut given = read.given.into_iter();
            Ok(given.find_map(|(_, given, _)| match given {
                Given::Condition(l, _) => Some(l),
                _ => None,
            }))
        })?;
        let text = part(run.text, c.value().span());
        Ok(AssertedCondition {
            rule: rule(invariant.unwrap_or(Logic::Null), rationale),
            written: text.contains('@').then(|| written(c, run.text)),
        })
    }

    /// What `read` gives of the call `filter(cohort, age >= 18)` for the condition `c` over
    /// `table`. The call stands in a text in which the condition has its place, so that a refusal
    /// marks it in the text of `run`.
    fn as_filter<T>(
        &self,
        table: &Identifier,
        c: &Condition,
        run: &mut Run<'_>,
        read: impl FnOnce(&Call, &mut Run<'_>) -> Result<T, Refusal>,
    ) -> Result<T, Refusal> {
        let at = c.value().span();
        let before = format!("filter({},", part(run.text, table.span()));
        // `assert cohort {` is as long as `filter(cohort,`, or longer.
        let blank = " ".repeat(at.start as usize - before.len());
        let text = [&blank, &before, part(run.text, at), ")"].concat();
        let script = parse(&text).ok();
        let statement = script.as_ref().and_then(|s| s.statements().first());
        let Some(StatementKind::Value(v)) = statement.map(rtemis_r8_lang::Statement::kind) else {
            unreachable!("a condition is an argument");
        };
        let ValueKind::Call(call) = v.kind() else {
            unreachable!("a call");
        };
        let mut of = Run::new(&text, run.at, run.sink);
        let made = read(call, &mut of);
        let (reads, guessed, missing) = (of.reads, of.guessed, of.items_missing.take());
        run.reads.extend(reads);
        run.guessed.extend(guessed);
        run.items_missing.borrow_mut().extend(missing);
        run.tell_items_missing(false);
        made.map_err(|refused| within(refused, &before, at, run.text))
    }

    /// The refusal of the condition that the core does not test for the reason `why`: that of
    /// `filter()` with the same condition.
    fn untestable(
        &self,
        table: &Identifier,
        conditions: &[Condition],
        why: NotTested,
        run: &mut Run<'_>,
    ) -> Refusal {
        let (i, errors) = match why {
            NotTested::Condition(i, errors) => (i, errors),
            NotTested::Rows(i, _) => (i, Vec::new()),
            NotTested::Table(_) => (0, Vec::new()),
        };
        let c = &conditions[i];
        let filtered = self.as_filter(table, c, run, |call, run| self.call(call, None, run));
        match (filtered, errors.into_iter().next()) {
            (Err(Refusal::Fault(f)), Some(e)) if f.code == "session_rule_conditional" => {
                Refusal::Fault(Box::new(ParseFault {
                    code: e.code,
                    at: c.value().span(),
                    fault: e.fault,
                }))
            }
            (Err(mut refused), _) => {
                // `assert cohort { age }`, a column in place of a condition.
                let of = c.value().expression().map(ParsedExpr::kind);
                if let (Some(ParsedExprKind::Path(_)), Some(error)) = (of, refused.record())
                    && error.suggestions.is_empty()
                {
                    let hint = "compare it with a value, as in `crp > 10`";
                    error.suggestions = vec![Suggestion::words(hint)];
                }
                refused
            }
            (Ok(_), _) => unreachable!("a filter tests what an assertion does"),
        }
    }

    /// Whether the condition `c` reads a sensitive value of the session, `crp < @limit`.
    fn reads_sensitive(&self, c: &Condition) -> bool {
        let mut names = Vec::new();
        if let Some(e) = c.value().expression() {
            marked_names(e, &mut names);
        }
        let mut held = names.into_iter().filter_map(|n| self.get(n));
        held.any(Value::is_sensitive)
    }

    fn assert_values(&self, conditions: &[Condition], run: &mut Run<'_>) -> Result<(), Refusal> {
        let mut asserted = Vec::with_capacity(conditions.len());
        let mut tallies = Vec::with_capacity(conditions.len());
        for c in conditions {
            let value = match self.any_value(c.value(), run) {
                Err(Refusal::NotKnown) => continue,
                made => made.map_err(|refused| self.of_a_table(refused, c, run.text))?,
            };
            let is_true = match &value {
                Value::Unknown => continue,
                Value::Constant(Logic::Bool(b)) => Some(*b),
                Value::Constant(Logic::Null) => None,
                Value::Typed(x)
                    if !x.is_array()
                        && let OwnedColumn::Logical(x) = x.cells() =>
                {
                    Some(x.cells()[0])
                        .filter(|b| *b != i32::MIN)
                        .map(|b| b != 0)
                }
                _ => return Err(self.not_a_condition(c, &value, run.text)),
            };
            let expression = c.value().expression();
            let read = expression.and_then(|e| self.logic(e, ExprPlace::Arrays).ok());
            let mut tally = Tally {
                checked: 1,
                failed: u64::from(is_true == Some(false)),
                missing: u64::from(is_true.is_none()),
                ..Tally::default()
            };
            if let Some(e) = expression.filter(|_| is_true != Some(true)) {
                tally.found = vec![(None, None, self.read_values_of(e, run))];
                self.missing_summaries(e, run, &mut tally.na_aggregates);
            }
            tallies.push(tally);
            asserted.push(AssertedCondition {
                rule: rule(
                    read.unwrap_or(Logic::Null),
                    c.rationale().map(|r| r.text().to_string()),
                ),
                written: Some(written(c, run.text)),
            });
        }
        if self.follows {
            return Ok(());
        }
        self.judge(None, 0, conditions, (&asserted, &tallies), run)
    }

    /// The values that decide the condition `e`: that of each name with one value, and that of
    /// each side of a comparison that computes.
    fn read_values_of(&self, e: &ParsedExpr, run: &mut Run<'_>) -> Diagnosis {
        let mut names = Vec::new();
        bare_names(e, &mut names);
        let mut fields: Vec<(Vec<Segment>, Shown)> = Vec::new();
        for (name, _) in names {
            let path = vec![Segment::Field(name.clone())];
            if let Some(x) = self.get(&name).and_then(typed)
                && let Some(x) = shown(&x)
                && !fields.iter().any(|(p, _)| *p == path)
            {
                fields.push((path, x));
            }
        }
        let mut operands = Vec::new();
        for (i, side) in sides(e).iter().enumerate() {
            if !matches!(side.kind(), ParsedExprKind::Path(_))
                && let Ok(value) = self.expression(side, run)
                && let Some(x) = typed(&value).and_then(|x| shown(&x))
            {
                operands.push((vec![i], x));
            }
        }
        Diagnosis {
            fields,
            operands,
            ..Diagnosis::default()
        }
    }

    /// Adds to `out` each summary in `e` of an array with missing values that is missing by them,
    /// `mean(cohort[crp])`.
    fn missing_summaries(&self, e: &ParsedExpr, run: &mut Run<'_>, out: &mut Vec<AggregateNa>) {
        use ParsedExprKind as K;
        if let K::Call { op, args } = e.kind()
            && is_summary(*op)
            && let [of] = &**args
            && matches!(of.kind(), K::Path(_) | K::Item { .. })
        {
            let value = self.expression(e, run).ok();
            let value = value.as_ref().and_then(typed);
            if value.and_then(|x| shown(&x)) == Some(Shown::Missing)
                && let Ok(expr) = self.logic(e, ExprPlace::Arrays)
            {
                let columns = vec![one_line(part(run.text, of.span()))];
                out.push(AggregateNa { expr, columns });
            }
            return;
        }
        let operands = e.operands().iter();
        operands.for_each(|x| self.missing_summaries(x, run, out));
    }

    /// `refused`, the refusal of a condition over values, with the assertion over a table whose
    /// columns the names of the condition are, where the session holds one.
    fn of_a_table(&self, refused: Refusal, c: &Condition, text: &str) -> Refusal {
        let is_unknown = matches!(&refused, Refusal::Fault(f) if f.code == "session_value_unknown");
        let Some(e) = c.value().expression().filter(|_| is_unknown) else {
            return refused;
        };
        let mut names = Vec::new();
        bare_names(e, &mut names);
        names.retain(|(n, _)| self.get(n).is_none());
        let has_all = |x: &Table| {
            let mut names = names.iter();
            names.all(|(n, _)| x.names().iter().any(|c| c == n))
        };
        let table = self.bindings().find_map(|(name, v)| match v {
            Value::Table(x) if has_all(x) => Some(bare(name)),
            _ => None,
        });
        match table {
            Some(table) => refuse::hinted(
                refused,
                refuse::write(&block(Some(&table), &one_line(part(text, e.span())))),
            ),
            None => refused,
        }
    }

    /// The refusal of the condition `c` over values, whose value `found` is no logical.
    fn not_a_condition(&self, c: &Condition, found: &Value, text: &str) -> Refusal {
        let written = one_line(part(text, c.value().span()));
        let mut tables = self.bindings();
        let table = tables.find(|(_, v)| matches!(v, Value::Table(_)));
        let table = table.map_or_else(|| "labs".into(), |(name, _)| bare(name));
        let (lead, example) = match found {
            Value::Table(_) => {
                let of_rows = block(Some(&written), "n() > 0");
                ("test its rows, as in ", of_rows)
            }
            Value::Rule(_) => {
                let of_rows = block(Some(&table), &["@", &written].concat());
                ("test it in the rows of a table, as in ", of_rows)
            }
            Value::Typed(x) if x.is_array() => {
                let items = c
                    .value()
                    .expression()
                    .and_then(|e| of_each_item(e, x, text));
                let items = items.unwrap_or_else(|| "all(xs, .x > 1)".into());
                ("test every item, as in ", items)
            }
            Value::Constant(Logic::String(_)) => (
                "compare it with a value, as in ",
                format!("{written} != \"\""),
            ),
            _ => ("compare it with a value, as in ", format!("{written} > 10")),
        };
        refuse::not_one_logical(&written, found, (lead, &example), c.value().span())
    }

    /// What to write in place of `c`, a call of `assert()`: the statement, with the first
    /// argument as its table where that is the name of one.
    pub(crate) fn assertion_of(&self, c: &Call, piped: bool, run: &Run<'_>) -> String {
        let written = |a: &Argument| one_line(part(run.text, a.value().span()));
        let is_table = |a: &&Argument| {
            let name = written(a);
            let held = self.get(name.trim_matches('`'));
            matches!(held, Some(Value::Table(_) | Value::Unknown))
        };
        let table = c.arguments().first().filter(|_| !piped).filter(is_table);
        let conditions = &c.arguments()[usize::from(table.is_some())..];
        match (piped, conditions) {
            (false, [one]) => {
                let table = table.map(written);
                refuse::write(&block(table.as_deref(), &written(one))).text(SYNTAX)
            }
            _ => {
                let example = block(Some("labs"), "crp > 0");
                format!(
                    "write the conditions in braces after the name of the table, each on its \
                     own line, as in `{example}`"
                )
            }
        }
    }

    /// The outcome of `asserted` with their tallies: the refusal of those that are not true, at
    /// the first of them, or the message on those that hold. A file says only that no row was
    /// tested.
    fn judge(
        &self,
        table: Option<&str>,
        rows: u64,
        conditions: &[Condition],
        (asserted, tallies): (&[AssertedCondition], &[Tally]),
        run: &mut Run<'_>,
    ) -> Result<(), Refusal> {
        let first = tallies.iter().position(|t| !t.is_true());
        if let Some(first) = first {
            // The refusal shows the place of the first one itself.
            let place = |(i, c): (usize, &Condition)| match i == first {
                true => String::new(),
                false => marked(run.text, c.value().span()),
            };
            let places: Vec<String> = conditions.iter().enumerate().map(place).collect();
            let failed = AssertionFailed {
                table,
                rows,
                conditions: asserted,
                tallies,
                places: &places,
            };
            return Err(Refusal::Record {
                error: Box::new(failed.record(SYNTAX)),
                at: conditions[first].value().span(),
            });
        }
        let none = table.and_then(|t| untested(t, rows, asserted, tallies, SYNTAX));
        let holds = || (!self.is_of_file).then(|| met(table, rows, tallies, SYNTAX));
        if let Some(told) = none.or_else(holds) {
            run.sink.message(&told, run.at);
        }
        Ok(())
    }
}

/// Whether `x` is a table with the column `name`.
fn is_column(x: &Value, name: &str) -> bool {
    matches!(x, Value::Table(x) if x.names().iter().any(|c| c == name.trim_matches('`')))
}

/// The rule that the condition `invariant` is, with the text of its lines of `///`.
fn rule(invariant: Logic, rationale: Option<String>) -> RuleDef {
    RuleDef {
        id: None,
        invariant,
        when: None,
        description: rationale,
        inherited_from: None,
    }
}

/// The part of `text` at `at`.
fn part(text: &str, at: SourceSpan) -> &str {
    &text[at.start as usize..at.end as usize]
}

/// `text`, an expression, on one line without its comments.
fn one_line(text: &str) -> String {
    let tokens = highlight_tokens(text).into_iter();
    let code = tokens.filter(|(of, _)| *of != Highlight::Comment);
    let code: String = code.map(|(_, t)| t).collect();
    let lines: Vec<&str> = code.lines().map(str::trim).collect();
    lines.join(" ").trim().to_string()
}

/// The sides of the comparison that `e` is; none for another expression.
fn sides(e: &ParsedExpr) -> &[ParsedExpr] {
    match e.kind() {
        ParsedExprKind::Call { op, args } if is_comparison(*op) => args,
        _ => &[],
    }
}

/// The condition `c` of `text` as its user wrote it.
fn written(c: &Condition, text: &str) -> Written {
    let of = |at| one_line(part(text, at));
    let sides = c.value().expression().map_or(&[][..], sides);
    Written {
        condition: of(c.value().span()),
        operands: sides.iter().map(|e| of(e.span())).collect(),
    }
}

/// The statement `assert` of `condition`, on one line.
pub(crate) fn block(table: Option<&str>, condition: &str) -> String {
    match table {
        Some(table) => format!("{ASSERT} {table} {{ {condition} }}"),
        None => format!("{ASSERT} {{ {condition} }}"),
    }
}

/// `(expression, value, text) -> condition`: `all(xs, .x > 1)` for `xs > 1`, whose value `x` is an
/// array, and a comparison of each item for one that is no condition; `None` where the expression
/// reads other than one name.
fn of_each_item(e: &ParsedExpr, x: &ArrayValue, text: &str) -> Option<String> {
    let mut names = Vec::new();
    bare_names(e, &mut names);
    let [(name, at)] = &names[..] else {
        return None;
    };
    let item = one_line(&with_names(e.span(), &[(".x".into(), *at)], text));
    let condition = match x.cells() {
        OwnedColumn::Logical(_) => item,
        OwnedColumn::Character(_) => format!("{item} != \"\""),
        _ => format!("{item} > 1"),
    };
    Some(format!("all({}, {condition})", bare(name)))
}

/// The one value of `x` as a message shows it; `None` for an array.
fn shown(x: &ArrayValue) -> Option<Shown> {
    if x.is_array() {
        return None;
    }
    if x.is_sensitive() {
        return Some(Shown::Sensitive);
    }
    Some(match constant_of_cell(x.cells(), 0)? {
        Logic::Null => Shown::Missing,
        Logic::Bool(b) => Shown::Bool(b),
        Logic::Integer(i) => Shown::Number(i.to_string()),
        Logic::Double(d) => Shown::number(d.get()),
        Logic::String(s) => Shown::string(&s),
        _ => return None,
    })
}

/// Leaves out of `t` what the condition computes, which can show a sensitive value of the
/// session that it reads. The cells of columns that are not sensitive stay.
fn withhold(t: &mut Tally) {
    let operands = t.found.iter_mut().flat_map(|(_, _, d)| &mut d.operands);
    operands.for_each(|(_, x)| *x = Shown::Sensitive);
    let summaries = t.na_aggregates.iter_mut();
    summaries.for_each(|a| a.expr = Logic::Null);
}

/// `refused`, the refusal of the call that begins with `before` and has the condition at `at`,
/// as that of the condition in `text`: a suggestion writes the condition alone, and a correction
/// is an edit of `text`.
fn within(refused: Refusal, before: &str, at: SourceSpan, text: &str) -> Refusal {
    match refused {
        Refusal::Corrected {
            refusal,
            correction: Correction { at: of, new, .. },
        } => {
            let is_within = at.start <= of.start && of.end <= at.end;
            let edit = is_within.then_some(of.start as usize..of.end as usize);
            let correction = edit.and_then(|of| corrected(text, of, &new));
            within(*refusal, before, at, text).corrected_by(correction)
        }
        Refusal::Renamed { refusal, new } => within(*refusal, before, at, text).renamed(Some(new)),
        Refusal::Record { mut error, at } => {
            for s in &mut error.suggestions {
                *s = Suggestion::words(alone(&s.text(SYNTAX), before));
            }
            if let Some(rest) = error.headline.strip_prefix("The rule ") {
                error.headline = format!("The condition {rest}");
            }
            // The words of a filter, which keeps rows.
            let kept = ", so no row is kept";
            error.headline = (error.headline).replace(kept, ", so the condition is true in none");
            Refusal::Record { error, at }
        }
        other => other,
    }
}

/// `text` with the condition alone in place of each call in backticks that begins with `before`.
fn alone(text: &str, before: &str) -> String {
    let parts = text.split('`').map(|part| {
        let condition = part.strip_prefix(before).and_then(|c| c.strip_suffix(')'));
        condition.map_or(part, str::trim)
    });
    parts.collect::<Vec<_>>().join("`")
}
