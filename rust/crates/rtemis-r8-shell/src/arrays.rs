//! `map()` and `filter()` over an array, whose value decides the call: `filter(labs, crp > 10)`
//! keeps rows of a table, and `filter(x, .x > 10)` items of an array. In the function, the
//! name `limit` is a value of the session, since an array has no columns.

use rtemis_r8::ir::{Logic, Operator};
use rtemis_r8::rules::{ExprPlace, ItemsMissing, ParseFault, bare_function, call_with_function};
use rtemis_r8::table::owned::ArrayValue;
use rtemis_r8_lang::{Call, ParsedExpr, SourceSpan, Value as Written, ValueKind};
use rtemis_r8_parser::ParsedExprKind;

use crate::calculation::{are_values, bare_names, calculated, needless_mark};
use crate::call::{Arguments, MAP};
use crate::refusal::Refusal;
use crate::session::{Run, Session};
use crate::tables;
use crate::value::Value;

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
        ValueKind::Pipeline { input, calls } => {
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
        ValueKind::Call(_) | ValueKind::List(_) => {
            let (start, end) = (v.span().start as usize, v.span().end as usize);
            let alone = " ".repeat(start) + &text[start..end];
            let read = rtemis_r8_parser::parse(&alone);
            Some(read.map_err(|e| ParseFault::of(&e, ExprPlace::Arrays))?)
        }
        _ => None,
    })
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
                    Some(Value::Typed(ArrayValue::Array(_)) | Value::Constant(Logic::Array(_))) => {
                        true
                    }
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
            _ => false,
        };
        is_array.then(|| {
            let before = run.items_missing.take();
            let made = self.stepped(v, of, &steps, run);
            run.items_missing.replace(before);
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
        let mut logic = match (logic, of.kind()) {
            (Some(items), _) => items,
            (None, ValueKind::Expression(e)) => self.logic(e, ExprPlace::Arrays)?,
            _ => Logic::Null,
        };
        for (step, f) in steps.iter().zip(&functions) {
            logic = call_with_function(step.op, logic, f, ExprPlace::Arrays, self)?;
        }
        let (start, end) = (v.span().start as usize, v.span().end as usize);
        let made = calculated(logic, names, &text[start..end], v.span(), self, run)?;
        let is_heard = |x: &ItemsMissing| !is_quiet(steps, &calls, &x.path);
        run.items_missing.borrow_mut().retain(is_heard);
        run.tell_items_missing(false);
        Ok(made)
    }

    /// The table of the function `f` of `a` for each column of its table `x`.
    pub(crate) fn map_columns(&self, a: &Arguments, run: &mut Run<'_>) -> tables::Made {
        let Logic::Call { args, .. } = a.condition("f").0 else {
            unreachable!()
        };
        let Some(Logic::Closure(f)) = args.last() else {
            unreachable!()
        };
        let (made, left_out) = a.table("x").map_columns(f, &tables::settings(a))?;
        run.items_missing.borrow_mut().extend(left_out);
        Ok((Value::Table(made), Default::default()))
    }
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
