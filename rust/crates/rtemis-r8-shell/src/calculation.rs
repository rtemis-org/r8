//! A calculation outside a table, such as `cutoff * 2`, whose names are values of the
//! session.
//!
//! The core computes it as `set()` computes a column, over one row of a table
//! without columns, so that a calculation gives one kind and one value in both
//! places.

use std::sync::{Arc, LazyLock};

use rtemis_r8::Error;
use rtemis_r8::ir::{Double, Logic, Operator};
use rtemis_r8::metadata::TableMetadata;
use rtemis_r8::rules::calc::NotComputed;
use rtemis_r8::rules::{ExprPlace, Fault, ParseFault, bare_function};
use rtemis_r8::table::owned::{Assignment, OwnedColumn, Settings, TableError, Values};
use rtemis_r8_lang::{ParsedExpr, SourceSpan, corrected};
use rtemis_r8_parser::ParsedExprKind;

use crate::complete::bare;
use crate::refusal::{self as refuse, Refusal};
use crate::session::{Run, Session};
use crate::tables::refused;
use crate::value::{Table, Value, is_scalar};

/// The table of one row and no column.
static ROW: LazyLock<Table> = LazyLock::new(|| {
    let names = Arc::new(std::iter::empty::<&str>().collect());
    let metadata = Arc::new(TableMetadata::empty(0));
    Table::new(1, names, Vec::new(), metadata).expect("a table without columns")
});

/// `(expression, session, run) -> constant`: the value of `e`, an expression of the
/// text of `run`, which takes the names that `e` reads. The refusals: a name that the
/// session does not hold, or holds a table or a type under; a function that reads a
/// column or a list; an expression without a value, or whose value no constant
/// holds, an infinite double; and, where the value is `kept` under a name, in a
/// list, or as an argument, a missing number or string, since a constant holds a
/// missing value without its kind. `missing` itself states no kind.
pub(crate) fn calculate(
    e: &ParsedExpr,
    session: &Session,
    run: &mut Run<'_>,
    kept: bool,
) -> Result<Logic, Refusal> {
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
    if let Some((name, at)) = names.iter().find(|(n, _)| session.get(n).is_none()) {
        return Err(match session.over_columns(e, run.at, text) {
            Some(meant) => refuse::column_without_table(name, *at, meant.table, &meant.call),
            None => refuse::unknown_name(name, *at, false, session),
        });
    }
    let is_unknown = |(n, _): &(String, SourceSpan)| matches!(session.get(n), Some(Value::Unknown));
    if names.iter().any(is_unknown) {
        return Err(Refusal::NotKnown);
    }
    if let Some((name, at)) =
        (names.iter()).find(|(n, _)| matches!(session.get(n), Some(Value::Table(_))))
    {
        return Err(refuse::table_in_calculation(name, *at));
    }
    let printed = |n: &str| session.get(n).and_then(Value::printed_kind);
    if let Some((name, at, found)) = (names.iter()).find_map(|(n, at)| Some((n, *at, printed(n)?)))
    {
        return Err(refuse::printed_in_calculation(name, found, at));
    }
    run.reads.extend(names.into_iter().map(|(n, _)| n.into()));
    let logic = session.logic(e, ExprPlace::Calculation)?;
    let logic = with_values(&logic, session);
    if is_scalar(&logic) {
        return Ok(logic);
    }
    if let Some((op, at)) = reads_many(e) {
        return Err(refuse::reads_many(op, at));
    }
    let written = &text[e.span().start as usize..e.span().end as usize];
    let column = Assignment {
        column: "x",
        values: Values::Expr(&logic),
        ty: None,
    };
    let (made, _) = (ROW.assign(&[column], &[], &Settings::default()))
        .map_err(|why| not_computed(why, written, e.span(), &logic))?;
    let column = &made.columns()[0];
    let kind = match column {
        OwnedColumn::Logical(_) => None,
        OwnedColumn::Character(_) => Some("a string"),
        _ => Some("a number"),
    };
    match (constant(column), kind) {
        (Some(Logic::Null), Some(kind)) if kept => {
            Err(refuse::missing_result(written, kind, e.span()))
        }
        (Some(value), _) => Ok(value),
        (None, _) if !matches!(column, OwnedColumn::Double(_)) => {
            Err(refuse::not_saved(written, column, e.span()))
        }
        (None, _) => {
            let nan = matches!(column, OwnedColumn::Double(x) if x[0].is_nan());
            Err(refuse::not_finite(written, nan, e.span()))
        }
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
            // `rank()` and `row_number()` give a value for each row, as a function of one value does.
            let function = match reads_many(e) {
                Some((op, _)) if !matches!(op, Operator::Rank | Operator::RowNumber) => "summarize",
                _ => "set",
            };
            let written = with_names(e.span(), &names, text);
            Some(OverColumns {
                table,
                column,
                call: format!("{} |> {function}({{{bound}: {written}}})", bare(table)),
            })
        })
    }
}

/// `l` with the value of each name in its place: a constant, or the expression of a rule.
/// The session holds one under every name.
fn with_values(l: &Logic, session: &Session) -> Logic {
    match l {
        Logic::Path(path) => match session.get(&path.names().join(".")) {
            Some(Value::Constant(value)) => value.clone(),
            Some(Value::Rule(rule)) => rule.invariant.clone(),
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
/// core, without the row and the column in which it is computed. Where `logic` holds a list,
/// the fault has no hint: the core's is a test of each element, which only a rule takes.
fn not_computed(error: Error, written: &str, at: SourceSpan, logic: &Logic) -> Refusal {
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
                let (code, mut fault) = (errors[0].code, errors[0].fault.clone());
                if has_list(logic)
                    && let Fault::Wrong { hint, .. } = &mut *fault
                {
                    *hint = None;
                }
                return Refusal::Fault(Box::new(ParseFault { code, at, fault }));
            }
            NotComputed::Row { error, .. } => return refuse::no_value(written, error.cause, at),
            _ => {}
        }
    }
    refused(&error, at)
}

fn has_list(l: &Logic) -> bool {
    match l {
        Logic::Array(_) => true,
        Logic::Call { args, .. } => args.iter().any(has_list),
        Logic::Closure(c) => has_list(c.body()),
        _ => false,
    }
}

/// The first cell of a column; `None` for one that no constant holds.
pub(crate) fn constant(column: &OwnedColumn) -> Option<Logic> {
    let integer = |x: i32| (x != i32::MIN).then_some(x);
    Some(match column {
        OwnedColumn::Logical(x) => {
            integer(x.cells()[0]).map_or(Logic::Null, |b| Logic::Bool(b != 0))
        }
        OwnedColumn::Integer(x) => integer(x[0]).map_or(Logic::Null, Logic::Integer),
        OwnedColumn::Double(x) if rtemis_r8::access::is_na_real(x[0]) => Logic::Null,
        OwnedColumn::Double(x) => Logic::Double(Double::constant(x[0]).ok()?),
        OwnedColumn::Character(x) => x.get(0).map_or(Logic::Null, |s| Logic::String(s.into())),
        // No expression of constants gives a date, a date-time, or a factor.
        _ => return None,
    })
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

/// The first function of `e` that reads a column of a table or a list whole,
/// with the place of its call.
fn reads_many(e: &ParsedExpr) -> Option<(Operator, SourceSpan)> {
    use Operator as O;
    match e.kind() {
        ParsedExprKind::Call { op, .. }
            if matches!(
                op,
                O::N | O::Count
                    | O::Sum
                    | O::Mean
                    | O::Median
                    | O::Sd
                    | O::Variance
                    | O::Quantile
                    | O::NDistinct
                    | O::NaCount
                    | O::First
                    | O::Last
                    | O::Rank
                    | O::RowNumber
                    | O::Min
                    | O::Max
                    | O::Length
                    | O::All
                    | O::Any
                    | O::Cor
            ) =>
        {
            Some((*op, e.span()))
        }
        _ => e.operands().iter().find_map(reads_many),
    }
}
