//! A calculation outside a table, such as `cutoff * 2`, whose names are values of the
//! session.
//!
//! The core computes it by the kernels of a table's columns ([`ArrayValue::calculate()`]),
//! so that a calculation has one type and one value in both places: arithmetic goes item
//! by item, and a summary gives one value.

use std::borrow::Cow;

use rtemis_r8::Error;
use rtemis_r8::access::is_na_real;
use rtemis_r8::ir::{Logic, Operator};
use rtemis_r8::rules::calc::NotComputed;
use rtemis_r8::rules::{ExprPlace, ItemsMissing, ParseFault, bare_function};
use rtemis_r8::table::owned::{ArrayValue, OwnedColumn, Settings, TableError};
use rtemis_r8_lang::{ParsedExpr, SourceSpan, corrected};
use rtemis_r8_parser::ParsedExprKind;

use crate::complete::bare;
use crate::refusal::{self as refuse, Refusal};
use crate::session::{Run, Session};
use crate::tables::refused;
use crate::value::{Value, cell, is_scalar};

/// `(expression, session, run) -> value`: the value of `e`, an expression of the
/// text of `run`, which takes the names that `e` reads. The refusals: a name that the
/// session does not hold, or holds a table or a type under; a function that reads the
/// rows of a table; and an expression without a value, or with one that no name holds, such
/// as an infinite double. A missing result keeps its type, and `missing` itself
/// states none.
pub(crate) fn calculate(
    e: &ParsedExpr,
    session: &Session,
    run: &mut Run<'_>,
) -> Result<Value, Refusal> {
    let text = run.text;
    // R's `subset(labs, crp > 10)`, a function of lists in r8.
    if let ParsedExprKind::Call {
        op: Operator::Subset,
        args,
    } = e.kind()
        && let [of, condition, ..] = &**args
        && let ParsedExprKind::Path(names) = of.kind()
        && let [(name, _)] = &**names
        && let Some(held @ (Value::Table(_) | Value::Unknown)) = session.get(name)
    {
        if let Value::Unknown = held {
            return Err(Refusal::NotKnown);
        }
        let text_of = |x: &ParsedExpr| &text[x.span().start as usize..x.span().end as usize];
        let call = format!("filter({name}, {})", text_of(condition));
        return Err(refuse::subset_of_table(e.span(), &call));
    }
    let mut names = Vec::new();
    bare_names(e, &mut names);
    are_values(&names, Some(e), session, run)?;
    let logic = session.logic(e, ExprPlace::Arrays)?;
    let written = &text[e.span().start as usize..e.span().end as usize];
    // An argument `verbosity = 0` leaves the items of the arguments before it to their call.
    let before = run.items_missing.take();
    let made = calculated(logic, names, written, e.span(), session, run);
    run.tell_items_missing(false);
    run.items_missing.replace(before);
    made
}

/// Refuses the first of `names`, those that a calculation reads, that no value of a
/// calculation has: the calculation is `e` where one expression writes it.
pub(crate) fn are_values(
    names: &[(String, SourceSpan)],
    e: Option<&ParsedExpr>,
    session: &Session,
    run: &Run<'_>,
) -> Result<(), Refusal> {
    if let Some((name, at)) =
        (names.iter()).find(|(n, _)| matches!(session.get(n), Some(Value::Table(_))))
    {
        // `mean(labs)` and `labs |> mean()` mean a column of the table.
        let call = match (e, session.get(name)) {
            (Some(e), Some(Value::Table(x))) if names.len() == 1 => session.with_column(x, |c| {
                with_names(e.span(), &[(c.to_string(), *at)], run.text)
            }),
            _ => None,
        };
        return Err(refuse::table_in_calculation(name, *at, call.as_deref()));
    }
    if let Some((name, at)) = names.iter().find(|(n, _)| session.get(n).is_none()) {
        return Err(
            match e.and_then(|e| session.over_columns(e, run.at, run.text)) {
                Some(meant) => refuse::column_without_table(name, *at, meant.table, &meant.call),
                None => refuse::unknown_name(name, *at, false, session),
            },
        );
    }
    let is_unknown = |(n, _): &(String, SourceSpan)| matches!(session.get(n), Some(Value::Unknown));
    if names.iter().any(is_unknown) {
        return Err(Refusal::NotKnown);
    }
    let printed = |n: &str| session.get(n).and_then(Value::printed_kind);
    if let Some((name, at, found)) = (names.iter()).find_map(|(n, at)| Some((n, *at, printed(n)?)))
    {
        return Err(refuse::printed_in_calculation(name, found, at));
    }
    Ok(())
}

/// The value of `logic`, which `written` writes at `at`, over the values of `names`. The
/// items that a `filter()` leaves out are those of `run`.
pub(crate) fn calculated(
    logic: Logic,
    names: Vec<(String, SourceSpan)>,
    written: &str,
    at: SourceSpan,
    session: &Session,
    run: &mut Run<'_>,
) -> Result<Value, Refusal> {
    let logic = with_values(&logic, session);
    let mut arrays: Vec<(&str, Cow<'_, ArrayValue>)> = Vec::new();
    for (name, _) in &names {
        if let Some(x) = session.get(name).and_then(typed)
            && !arrays.iter().any(|(n, _)| n == name)
        {
            arrays.push((name, x));
        }
    }
    let arrays: Vec<_> = arrays.iter().map(|(n, x)| (*n, &**x)).collect();
    let made = match &logic {
        l if is_scalar(l) => Ok(Value::Constant(logic)),
        _ => {
            let left_out = &mut run.items_missing.borrow_mut();
            computed(&logic, &arrays, written, at, left_out)
        }
    };
    run.reads.extend(names.into_iter().map(|(n, _)| n.into()));
    made
}

/// `(expression, names, text, place) -> value`: the value of `logic`, written `written` at
/// `at`, whose names are those of `names`. The items that a `filter()` leaves out join
/// `left_out`.
fn computed(
    logic: &Logic,
    names: &[(&str, &ArrayValue)],
    written: &str,
    at: SourceSpan,
    left_out: &mut Vec<ItemsMissing>,
) -> Result<Value, Refusal> {
    let (made, missing) = ArrayValue::calculate(logic, names, &Settings::default())
        .map_err(|why| not_computed(why, written, at))?;
    left_out.extend(missing);
    let cells = made.cells();
    if let OwnedColumn::Double(x) = cells
        && let Some(x) = x.iter().find(|x| !x.is_finite() && !is_na_real(**x))
    {
        return Err(refuse::not_finite(written, x.is_nan(), at));
    }
    let single = match &made {
        ArrayValue::Single(x) => cell(x, 0),
        ArrayValue::Array(_) => None,
    };
    match single {
        Some(x) if x != Logic::Null => Ok(Value::Constant(x)),
        _ if is_held(cells) => Ok(Value::Typed(made)),
        _ => Err(refuse::not_saved(written, cells, at)),
    }
}

/// A calculation outside a table as the call that computes a column with it.
pub(crate) struct OverColumns<'a> {
    pub table: &'a str,
    /// The first name that is a column of the table.
    pub column: String,
    pub call: String,
}

impl Session {
    /// `(calculation, place, text) -> call`: the call that computes `e`, whose statement at
    /// `at` binds a name to it, over the last table that has a column of its names; `None`
    /// where the statement binds no name, and where a name is neither a column nor a value.
    pub(crate) fn over_columns(
        &self,
        e: &ParsedExpr,
        at: SourceSpan,
        text: &str,
    ) -> Option<OverColumns<'_>> {
        let bound = text.get(at.start as usize..e.span().start as usize)?;
        let bound = bound.trim_end().strip_suffix('=')?.trim();
        let mut names = Vec::new();
        bare_names(e, &mut names);
        let held: Vec<_> = self.bindings().collect();
        held.into_iter().rev().find_map(|(table, value)| {
            let Value::Table(x) = value else { return None };
            let is_column = |n: &str| x.names().iter().any(|c| c == n);
            let column = names.iter().find(|(n, _)| is_column(n))?.0.clone();
            let mark = |(n, at): &(String, SourceSpan)| match is_column(n) {
                true => Some((bare(n), *at)),
                false => self.get(n).map(|_| (format!("@{}", bare(n)), *at)),
            };
            let names = names.iter().map(mark).collect::<Option<Vec<_>>>()?;
            let function = if reads_column(e) { "summarize" } else { "set" };
            let written = with_names(e.span(), &names, text);
            Some(OverColumns {
                table,
                column,
                call: format!("{} |> {function}({{{bound}: {written}}})", bare(table)),
            })
        })
    }
}

/// Whether an array of the session has the type of `x`.
fn is_held(x: &OwnedColumn) -> bool {
    use OwnedColumn as C;
    matches!(
        x,
        C::Logical(_) | C::Integer(_) | C::Double(_) | C::Character(_)
    )
}

/// `(expression of a table, text, place) -> expression`: `l`, which `written` writes at
/// `at`, with the value of each summary of an array in its place: `mean([1, 3])` in
/// `age - mean(@reference)`. A summary of a column stays.
pub(crate) fn with_summaries(
    l: Logic,
    written: &str,
    at: SourceSpan,
    left_out: &mut Vec<ItemsMissing>,
) -> Result<Logic, Refusal> {
    let Logic::Call { op, args } = l else {
        return Ok(l);
    };
    let made = args.into_vec().into_iter();
    let made = made.map(|x| with_summaries(x, written, at, left_out));
    let l = Logic::Call {
        op,
        args: made.collect::<Result<_, _>>()?,
    };
    if !is_summary(op) || !has(&l, &|x| matches!(x, Logic::Array(_))) {
        return Ok(l);
    }
    // `each()` holds the names of columns in an array.
    let of_columns = |x: &Logic| {
        matches!(
            x,
            Logic::Path(_)
                | Logic::Call {
                    op: Operator::Each,
                    ..
                }
        )
    };
    if has(&l, &of_columns) {
        return Ok(l);
    }
    let made = computed(&l, &[], written, at, left_out)?;
    Ok(made.constant().map_or(l, |x| x.into_owned()))
}

/// Whether `op` summarizes the cells of a column.
pub(crate) fn is_summary(op: Operator) -> bool {
    use Operator as O;
    matches!(
        op,
        O::Sum
            | O::Mean
            | O::Median
            | O::Sd
            | O::Variance
            | O::Quantile
            | O::NDistinct
            | O::NaCount
            | O::First
            | O::Last
            | O::Min
            | O::Max
            | O::Cor
    )
}

/// Whether a part of `l` passes `test`.
fn has(l: &Logic, test: &dyn Fn(&Logic) -> bool) -> bool {
    test(l)
        || match l {
            Logic::Call { args, .. } => args.iter().any(|x| has(x, test)),
            Logic::Closure(c) => has(c.body(), test),
            _ => false,
        }
}

/// `value -> value of a calculation`: a value that has a type, which a calculation reads by
/// its name, so that a message names it.
fn typed(x: &Value) -> Option<Cow<'_, ArrayValue>> {
    match x {
        Value::Typed(x) => Some(Cow::Borrowed(x)),
        Value::Constant(l) if !matches!(l, Logic::Array(_)) => {
            ArrayValue::of_literal(l).map(Cow::Owned)
        }
        _ => None,
    }
}

/// `l` with the value without a type or the expression of a rule that a name holds in its
/// place. The name of any other value stays.
fn with_values(l: &Logic, session: &Session) -> Logic {
    match l {
        Logic::Path(path) => match session.get(&path.names().join(".")) {
            Some(Value::Rule(rule)) => rule.invariant.clone(),
            Some(x @ Value::Constant(value)) if typed(x).is_none() => value.clone(),
            _ => l.clone(),
        },
        l => l.map_operands(&mut |x| with_values(x, session)),
    }
}

/// The refusal of the first name of `e` with the mark `@`, which has a meaning in a call
/// that reads columns alone, with the expression of `text` that is meant.
pub(crate) fn needless_mark(e: &ParsedExpr, session: &Session, text: &str) -> Option<Refusal> {
    fn marked(e: &ParsedExpr, out: &mut Vec<(String, SourceSpan)>, text: &str) {
        if let ParsedExprKind::SessionValue(_) = e.kind() {
            let written = &text[e.span().start as usize..e.span().end as usize];
            out.push((written.trim_start_matches('@').trim().into(), e.span()));
        }
        e.operands().iter().for_each(|x| marked(x, out, text));
    }
    let mut names = Vec::new();
    marked(e, &mut names, text);
    let (name, at) = names.first()?;
    if session.get(name.trim_matches('`')).is_none() {
        return Some(refuse::unknown_name(name, *at, false, session));
    }
    let meant = with_names(e.span(), &names, text);
    let range = e.span().start as usize..e.span().end as usize;
    let corrected = corrected(text, range, &meant);
    Some(refuse::needless_mark(name, *at, &meant, corrected))
}

/// The refusal `why` of the calculation `written` at `at`, in the words of the
/// core, without the row and the column in which it is computed.
fn not_computed(error: Error, written: &str, at: SourceSpan) -> Refusal {
    if let TableError::NotComputed { why, .. } = error.why() {
        match &**why {
            // The core words `missing` over the rows of a table, which has none here.
            NotComputed::Rule { errors, .. }
                if errors
                    .first()
                    .is_some_and(|e| e.code == "rule_missing_constant") =>
            {
                return refuse::compares_missing(at);
            }
            NotComputed::Rule { errors, .. } if !errors.is_empty() => {
                let (code, fault) = (errors[0].code, errors[0].fault.clone());
                return Refusal::Fault(Box::new(ParseFault { code, at, fault }));
            }
            NotComputed::Row { error, .. } => return refuse::no_value(written, error.cause, at),
            _ => {}
        }
    }
    refused(&error, at)
}

/// The first `all()` or `any()` of `e` whose condition reads a column, with the
/// place of the call and that of the condition.
pub(crate) fn over_rows(e: &ParsedExpr) -> Option<(Operator, SourceSpan, SourceSpan)> {
    if let ParsedExprKind::Call {
        op: op @ (Operator::All | Operator::Any),
        args,
    } = e.kind()
        && let [of, ..] = &**args
    {
        let mut names = Vec::new();
        bare_names(of, &mut names);
        if !names.is_empty() {
            return Some((*op, e.span(), of.span()));
        }
    }
    e.operands().iter().find_map(over_rows)
}

/// The names of `e` without the mark `@`, each with its place, in the order of
/// the text. The element of a function inside a call is no name.
pub(crate) fn bare_names(e: &ParsedExpr, out: &mut Vec<(String, SourceSpan)>) {
    if let ParsedExprKind::Path(names) = e.kind() {
        let names: Vec<&str> = names.iter().map(|(n, _)| &**n).collect();
        out.push((names.join("."), e.span()));
    }
    use Operator as O;
    let takes_function = matches!(e.kind(), ParsedExprKind::Call { op, .. }
        if matches!(op, O::All | O::Any | O::Map | O::Filter));
    for (i, x) in e.operands().iter().enumerate() {
        // The bare name of a function is the function.
        if !(takes_function && i == 1 && bare_function(x).is_some()) {
            bare_names(x, out);
        }
    }
}

/// The names of the session's values that `e` reads, `@name`.
pub(crate) fn marked_names<'a>(e: &'a ParsedExpr, out: &mut Vec<&'a str>) {
    if let ParsedExprKind::SessionValue(names) = e.kind() {
        out.extend(names.first().map(|(n, _)| &**n));
    }
    e.operands().iter().for_each(|x| marked_names(x, out));
}

/// The part `of` of the text with each of `names` at its place.
pub(crate) fn with_names(of: SourceSpan, names: &[(String, SourceSpan)], text: &str) -> String {
    let (mut out, mut from) = (String::new(), of.start as usize);
    for (name, at) in names {
        out += &text[from..at.start as usize];
        out += name;
        from = at.end as usize;
    }
    out + &text[from..of.end as usize]
}

/// Whether `e` has a function that reads a column of a table whole, and gives one value.
fn reads_column(e: &ParsedExpr) -> bool {
    matches!(e.kind(), ParsedExprKind::Call { op, .. }
        if is_summary(*op) || matches!(op, Operator::N | Operator::Count))
        || e.operands().iter().any(reads_column)
}
