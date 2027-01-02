//! `map()` and `filter()` over an array, whose value decides the call: `filter(labs, crp > 10)`
//! keeps rows of a table, and `filter(x, .x > 10)` items of an array. In the function, the
//! name `limit` is a value of the session, since an array has no columns.

use rtemis_r8::ir::{Logic, Operator};
use rtemis_r8::rules::shapes::{ArrayShape, shape_of};
use rtemis_r8::rules::{
    ExprPlace, ParseFault, bare_function, call_with_function, from_parsed, operand_counts,
};
use rtemis_r8::table::owned::{Aggregate, Assignment, Settings, Table, Values};
use rtemis_r8_lang::{Call, ParsedExpr, SourceSpan, Value as Written, ValueKind};
use rtemis_r8_parser::{ParsedExprKind, is_expression_function};

use crate::calculation::{are_values, bare_names, calculated, needless_mark};
use crate::call::{Arguments, FUNCTIONS, MAP};
use crate::complete::bare;
use crate::habits::habit;
use crate::refusal::{self as refuse, Refusal};
use crate::session::{Run, Session};
use crate::tables;
use crate::value::Value;
use rtemis_r8_run::tables::{TableArguments, is_summary};

/// A call of `map()` or `filter()` over an array.
struct Step<'a> {
    op: Operator,
    call: &'a Call,
    /// The array that `|>` gives.
    input: Option<SourceSpan>,
}

/// The function `map()` or `filter()` that `c` calls.
fn operator(c: &Call) -> Option<Operator> {
    match (c.namespace(), c.name().name()) {
        (None, MAP) => Some(Operator::Map),
        (None, "filter") => Some(Operator::Filter),
        _ => None,
    }
}

/// The first operand of `v`, the value of a call of `map()` or `filter()` or of a pipeline
/// of them, and the calls in the order in which they run: `x` and the two calls of
/// `map(filter(x, .x > 1), sqrt)`. `None` where a pipeline has another call.
fn steps(v: &Written) -> Option<(&Written, Vec<Step<'_>>)> {
    match v.kind() {
        ValueKind::Call(call) if operator(call).is_some() => {
            let op = operator(call)?;
            let is_x = |n: &str| n == "x";
            let named = call
                .arguments()
                .iter()
                .find(|a| a.name().is_some_and(|n| is_x(n.name())));
            let first = named.or_else(|| call.arguments().iter().find(|a| a.name().is_none()))?;
            let (of, mut all) = steps(first.value())?;
            let input = None;
            all.push(Step { op, call, input });
            Some((of, all))
        }
        ValueKind::Pipeline { input, calls, .. } => {
            let (of, mut all) = steps(input)?;
            let mut at = input.span();
            for call in calls {
                let (op, input) = (operator(call)?, Some(at));
                all.push(Step { op, call, input });
                at = call.span();
            }
            Some((of, all))
        }
        _ => Some((v, Vec::new())),
    }
}

/// Whether `v` is written as a function of an item: `.x > 1`, `|v| v > 1`, or `is_missing`.
fn is_function(v: &Written) -> bool {
    fn reads_item(e: &ParsedExpr) -> bool {
        matches!(e.kind(), ParsedExprKind::Element(_)) || e.operands().iter().any(reads_item)
    }
    matches!(v.kind(), ValueKind::Expression(e)
        if matches!(e.kind(), ParsedExprKind::Closure { .. })
            || bare_function(e).is_some()
            || reads_item(e))
}

/// The function that `v`, an argument of `text`, writes; `None` where `v` is a form that
/// is no expression.
pub(crate) fn function_written(v: &Written, text: &str) -> Result<Option<ParsedExpr>, Refusal> {
    Ok(match v.kind() {
        ValueKind::Expression(e) => Some(e.clone()),
        // `any(x, ...)` and `filter(.x, ...)` are calls of the text and operands here.
        ValueKind::Call(_) | ValueKind::List(_) | ValueKind::Pipeline { .. } => {
            Some(expression_of(v, text, ExprPlace::Arrays)?)
        }
        _ => None,
    })
}

/// `(value, text, place) -> expression`: what `v`, a value of `text`, reads as an expression
/// at `place`, with its places in `text`, or the refusal of the reader of expressions.
pub(crate) fn expression_of(
    v: &Written,
    text: &str,
    place: ExprPlace,
) -> Result<ParsedExpr, Refusal> {
    let (start, end) = (v.span().start as usize, v.span().end as usize);
    let alone = " ".repeat(start) + &text[start..end];
    let read = rtemis_r8_parser::parse(&alone);
    read.map_err(|e| ParseFault::of(&e, place).into())
}

impl Session {
    /// `(value of the text, run) -> value`: the value of `v` where it is a call of `map()` or
    /// `filter()` over an array, or a pipeline of them; `None` for every other one, such as
    /// a call over a table.
    pub(crate) fn over_array(
        &self,
        v: &Written,
        run: &mut Run<'_>,
    ) -> Option<Result<Value, Refusal>> {
        let (of, steps) = steps(v)?;
        if steps.is_empty() {
            return None;
        }
        let is_array = match of.kind() {
            ValueKind::Expression(e) => match e.kind() {
                ParsedExprKind::Path(names) => match self.get(&names[0].0) {
                    Some(Value::Typed(x)) if x.is_array() => true,
                    Some(Value::Constant(Logic::Array(_))) => true,
                    // A single value stands where `filter()` takes a table.
                    Some(Value::Typed(_) | Value::Constant(_)) => steps[0].op == Operator::Map,
                    _ => false,
                },
                // `filter(crp > 1, age > 50)` is a call over rows that lacks its table.
                _ => {
                    let first = &steps[0];
                    let mut names = Vec::new();
                    bare_names(e, &mut names);
                    let is_held = |(n, _): &(String, SourceSpan)| self.get(n).is_some();
                    first.op == Operator::Map
                        || first.input.is_some()
                        || matches!(first.call.arguments(), [_, f, ..]
                            if names.iter().all(is_held) || is_function(f.value()))
                }
            },
            ValueKind::List(_) => true,
            ValueKind::Call(c) => self.of_a_value(c).is_some(),
            _ => false,
        };
        is_array.then(|| {
            let before = run.notes.take();
            let made = self.stepped(v, of, &steps, run);
            run.notes.replace(before);
            made
        })
    }

    /// The value of `v`, the calls `steps` over the array `of`.
    fn stepped(
        &self,
        v: &Written,
        of: &Written,
        steps: &[Step<'_>],
        run: &mut Run<'_>,
    ) -> Result<Value, Refusal> {
        let text = run.text;
        let mut names = Vec::new();
        let mut read = |e: &ParsedExpr| match needless_mark(e, self, text) {
            Some(refused) => Err(refused),
            None => {
                bare_names(e, &mut names);
                Ok(())
            }
        };
        let mut logic = None;
        if let ValueKind::Expression(e) = of.kind() {
            read(e)?;
        } else if let Value::Constant(items) = self.value(of, run)? {
            logic = Some(items);
        }
        let mut functions = Vec::with_capacity(steps.len());
        let mut calls = Vec::with_capacity(steps.len());
        for step in steps {
            // The array is checked by the calculation, which reads it.
            let input = step.input.unwrap_or(step.call.span());
            let (arguments, f) = self.of_array(step.call, step.input.map(|_| input), run)?;
            if bare_function(&f).is_none() {
                read(&f)?;
            }
            functions.push(f);
            calls.push(arguments);
        }
        are_values(&names, None, self, run)?;
        let mut of_text: Vec<&ParsedExpr> = functions.iter().collect();
        if let ValueKind::Expression(e) = of.kind() {
            of_text.push(e);
        }
        let items = self.items(&of_text, run)?;
        let mut logic = match (logic, of.kind()) {
            (Some(items), _) => items,
            (None, ValueKind::Expression(e)) => self.logic(e, ExprPlace::Arrays)?,
            _ => Logic::Null,
        };
        for (step, f) in steps.iter().zip(&functions) {
            logic = call_with_function(step.op, logic, f, ExprPlace::Arrays, self)?;
        }
        let (start, end) = (v.span().start as usize, v.span().end as usize);
        let made = calculated(
            logic,
            (names, items),
            &text[start..end],
            v.span(),
            self,
            run,
        )?;
        let is_heard = |path: &str| !is_quiet(steps, &calls, path);
        let notes = run.notes.get_mut();
        notes.nan_results.retain(|x| is_heard(&x.path));
        run.tell_notes();
        Ok(made)
    }

    /// The table of the function `f` of `a` for each column of its table `x`.
    pub(crate) fn map_columns(&self, a: &Arguments, run: &mut Run<'_>) -> tables::Made {
        let Logic::Call { args, .. } = a.condition("f").expect("declared").0 else {
            unreachable!()
        };
        let Some(Logic::Closure(f)) = args.last() else {
            unreachable!()
        };
        let (made, notes) = a.table("x").map_columns(f, &tables::settings(a))?;
        run.notes.borrow_mut().add_calculation(notes);
        Ok((Value::Table(made), Default::default()))
    }
}

impl Session {
    /// `(value of the text, run) -> value`: the value of `v` where it is a pipeline that calls
    /// a function of a calculation over an array or a single value, `x |> mean()`; `None`
    /// for one whose value before that call is a table.
    pub(crate) fn piped_calculation(
        &self,
        v: &Written,
        run: &mut Run<'_>,
    ) -> Option<Result<Value, Refusal>> {
        let ValueKind::Pipeline { input, calls, .. } = v.kind() else {
            return None;
        };
        let is_named = |c: &Call| c.namespace().is_none();
        let first = calls
            .iter()
            .position(|c| is_named(c) && is_expression_function(c.name().name()))?;
        let is_of_array = |c: &Call| operator(c).is_some();
        if self.is_table(input) || !calls[..first].iter().all(is_of_array) {
            return None;
        }
        let read = match v.expression() {
            Some(e) => Ok(e.clone()),
            None => expression_of(v, run.text, ExprPlace::Arrays),
        };
        Some(read.and_then(|e| self.expression(&e, run)))
    }

    /// The expression of `c`, a call of a function such as `omit_missing()` over an array or
    /// a single value; `None` for every other call, such as one over a table. A call with
    /// more arguments is one over an array only where the first is known to be one, and the
    /// calculation refuses their number: `omit_missing(lab, crp)`, whose first name has no
    /// value, is a call over a table.
    pub(crate) fn of_a_value<'c>(&self, c: &'c Call) -> Option<&'c ParsedExpr> {
        let [x, others @ ..] = c.arguments() else {
            return None;
        };
        let is_named = c.namespace().is_some() || c.arguments().iter().any(|a| a.name().is_some());
        let e = c.expression().filter(|_| !is_named)?;
        let is_known = |v: &Written| match v.kind() {
            ValueKind::Expression(e) => match e.kind() {
                ParsedExprKind::Path(names) => self.get(&names[0].0).is_some(),
                _ => true,
            },
            _ => true,
        };
        let is_of_value = !self.is_table(x.value()) && (others.is_empty() || is_known(x.value()));
        (is_expression_function(c.name().name()) && is_of_value).then_some(e)
    }

    /// Whether `v` gives a table, or a value that only a run tells.
    pub(crate) fn is_table(&self, v: &Written) -> bool {
        let Some((of, _)) = steps(v) else {
            return true;
        };
        match of.kind() {
            ValueKind::Expression(e) => matches!(e.kind(), ParsedExprKind::Path(names)
                if matches!(self.get(&names[0].0), Some(Value::Table(_) | Value::Unknown))),
            ValueKind::List(_) => false,
            ValueKind::Call(c) => self.of_a_value(c).is_none(),
            _ => true,
        }
    }
}

impl Session {
    /// The refusal of `labs |> head() |> mean()`, the call `c` of a function of a calculation
    /// after the table `value` in the pipeline at `at`, which takes a column in
    /// `summarize()` or in `set()`. `None` for another value, and where neither runs with
    /// one of the first columns.
    pub(crate) fn table_piped(
        &self,
        at: SourceSpan,
        c: &Call,
        value: &Value,
        run: &Run<'_>,
    ) -> Option<Refusal> {
        let Value::Table(x) = value else { return None };
        if c.namespace().is_some() || !is_of_calculation(c.name().name()) {
            return None;
        }
        let name = c.name();
        let arguments = arguments_of(c, run.text);
        let call = self.with_column(x, |column| given_first(name.name(), column, arguments))?;
        let before = &run.text[at.start as usize..c.span().start as usize];
        let example = [before, &call].concat();
        Some(refuse::piped_table(name.name(), name.span(), &example))
    }

    /// The call `summarize({mean(crp)})` or `set({log(crp)})` of the calculation that
    /// `written` gives for a column, written as an expression, of the table `x`: the first
    /// of its first columns with which the call runs.
    pub(crate) fn with_column(
        &self,
        x: &Table,
        written: impl Fn(&str) -> String,
    ) -> Option<String> {
        /// The most columns that the suggestion tries.
        const TRIED: usize = 20;
        let of_no_row = x.slice(0..0);
        let settings = Settings::default().with_verbosity(0);
        let runs = |l: &Logic| match is_summary_call(l) {
            true => {
                let (name, expr, ty) = ("x", l, None);
                let one = [Aggregate { name, expr, ty }];
                of_no_row.summarize(&one, &[], &settings).is_ok()
            }
            false => {
                let (column, values, ty) = ("x", Values::Expr(l), None);
                let one = [Assignment { column, values, ty }];
                of_no_row.assign(&one, &[], &settings).is_ok()
            }
        };
        x.names().iter().take(TRIED).find_map(|column| {
            let call = written(&bare(column));
            let l = self.read(&call, ExprPlace::Calculation)?;
            runs(&l).then(|| over_column(&call, &l))
        })
    }

    /// The refusal of the call after `|>` of `name`, a function of a calculation, with
    /// `arguments` ([`arguments_of()`]), of a table of which nothing is known, such as that
    /// of a file that the linter does not read. `None` for a function of no column.
    pub(crate) fn unknown_piped(
        &self,
        name: &str,
        at: SourceSpan,
        arguments: &str,
    ) -> Option<Refusal> {
        if !is_of_calculation(name) {
            return None;
        }
        let of_array = given_first(name, "x", arguments);
        let l = self.read(&of_array, ExprPlace::Calculation)?;
        shape_of(&l, &[("x", ArrayShape::Array(Some(2)))]).ok()?;
        let of_column = over_column(&given_first(name, "crp", arguments), &l);
        Some(refuse::piped_table(
            name,
            at,
            &format!("labs |> {of_column}"),
        ))
    }

    /// The expression `text` in `place`; `None` where it does not read.
    fn read(&self, text: &str, place: ExprPlace) -> Option<Logic> {
        fn has_counts(l: &Logic) -> bool {
            match l {
                Logic::Call { op, args, .. } => {
                    operand_counts(*op).is_none_or(|n| n.contains(&args.len()))
                        && args.iter().all(has_counts)
                }
                Logic::Closure(f) => has_counts(f.body()),
                _ => true,
            }
        }
        let e = rtemis_r8_parser::parse(text).ok()?;
        from_parsed(&e, place, self).ok().filter(has_counts)
    }
}

/// The text of the arguments of `c`, a call of `text`, with the parenthesis that closes it.
pub(crate) fn arguments_of<'t>(c: &Call, text: &'t str) -> &'t str {
    let written = &text[c.span().start as usize..c.span().end as usize];
    written
        .split_once('(')
        .map_or(")", |(_, rest)| rest.trim_start())
}

/// The call of `name` with `value` before `arguments`: `quantile(x, 0.5)` for `0.5)`.
fn given_first(name: &str, value: &str, arguments: &str) -> String {
    let comma = if arguments == ")" { "" } else { ", " };
    [name, "(", value, comma, arguments].concat()
}

/// The function of a table that computes `calculation`, which reads as `l`, of a column.
fn over_column(calculation: &str, l: &Logic) -> String {
    let function = if is_summary_call(l) {
        "summarize"
    } else {
        "set"
    };
    format!("{function}({{{calculation}}})")
}

/// Whether `l` is a call of a function that gives one value for a column.
fn is_summary_call(l: &Logic) -> bool {
    matches!(l, Logic::Call { op, .. } if is_summary(*op))
}

/// Whether `name` is a function that a calculation has and the shell has not, and that is
/// no other language's name of one of the shell, such as `subset()`.
fn is_of_calculation(name: &str) -> bool {
    is_expression_function(name) && habit(name).is_none() && !FUNCTIONS.contains(&name)
}

/// Whether the call of `steps` that holds the `filter()` at `path` of the whole calculation
/// has `verbosity = 0`. The last step is the outermost call, whose first operand is the
/// step before it.
fn is_quiet(steps: &[Step<'_>], calls: &[Arguments], path: &str) -> bool {
    let mut place = String::new();
    let mut quiet = false;
    for (step, a) in steps.iter().zip(calls).rev() {
        if !path.starts_with(&place) {
            break;
        }
        quiet = a.integer("verbosity") == Some(0);
        place = place + "/" + step.op.as_str() + "/0";
    }
    quiet
}
