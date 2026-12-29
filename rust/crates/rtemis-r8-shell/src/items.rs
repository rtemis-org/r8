//! One element of a value, `x[i]`: the item of an array at a place, `weights[2]`, or a column
//! of a table as an array, `labs[crp]` and `labs[@name]`.
//!
//! Each is computed before the calculation around it, which reads it by its text
//! ([`item_name()`]).

use rtemis_r8::access::is_na_real;
use rtemis_r8::ir::Logic;
use rtemis_r8::rules::{item_name, text::text};
use rtemis_r8::table::facts::unknown_column_refusal;
use rtemis_r8::table::owned::{ArrayValue, OwnedColumn, Table};
use rtemis_r8_lang::{ParsedExpr, SourceSpan};
use rtemis_r8_parser::ParsedExprKind;

use crate::calculation::{bare_names, is_held, needless_mark, typed, with_names};
use crate::complete::bare;
use crate::refusal::{self as refuse, Refusal};
use crate::session::{Run, SYNTAX, Session};
use crate::value::Value;

impl Session {
    /// `(expressions, run) -> elements`: the value of each element that `of` read, by the
    /// name under which a calculation reads it.
    pub(crate) fn items(
        &self,
        of: &[&ParsedExpr],
        run: &mut Run<'_>,
    ) -> Result<Vec<(String, ArrayValue)>, Refusal> {
        fn find<'e>(e: &'e ParsedExpr, out: &mut Vec<&'e ParsedExpr>) {
            match e.kind() {
                ParsedExprKind::Item { .. } => out.push(e),
                _ => e.operands().iter().for_each(|x| find(x, out)),
            }
        }
        let mut found = Vec::new();
        of.iter().for_each(|e| find(e, &mut found));
        let mut made: Vec<(String, ArrayValue)> = Vec::with_capacity(found.len());
        for e in found {
            let name = item_name(e)?;
            if !made.iter().any(|(n, _)| *n == name) {
                made.push((name, self.item(e, run)?));
            }
        }
        Ok(made)
    }

    /// The value of the element `e`.
    fn item(&self, e: &ParsedExpr, run: &mut Run<'_>) -> Result<ArrayValue, Refusal> {
        let ParsedExprKind::Item { of, index } = e.kind() else {
            unreachable!("an element");
        };
        let written = |e: &ParsedExpr| &run.text[e.span().start as usize..e.span().end as usize];
        let name = written(of);
        let array = match of.kind() {
            ParsedExprKind::Item { .. } => self.item(of, run)?,
            ParsedExprKind::Path(names) if names.len() == 1 => {
                let held = &*names[0].0;
                run.reads.push(held.into());
                match self.get(held) {
                    Some(Value::Unknown) => return Err(Refusal::NotKnown),
                    Some(Value::Table(x)) => return self.column(x, e, run),
                    Some(value) => match (value.printed_kind(), typed(value)) {
                        (Some(kind), _) => {
                            return Err(refuse::no_elements(name, kind, of.span()));
                        }
                        (None, Some(x)) => x.into_owned(),
                        (None, None) => {
                            return Err(refuse::no_elements(name, "a rule", of.span()));
                        }
                    },
                    None => return Err(refuse::unknown_name(held, of.span(), false, self)),
                }
            }
            _ => return Err(refuse::unknown_name(name, of.span(), false, self)),
        };
        if !array.is_array() {
            return Err(refuse::one_value(name, of.span()));
        }
        if let Some(refused) = needless_mark(index, self, run.text) {
            return Err(refused);
        }
        let place = self.expression(index, run)?;
        let place = match place {
            Value::Unknown => return Err(Refusal::NotKnown),
            Value::Constant(Logic::Integer(i)) => i,
            other => {
                // `x[x > 1]`, the items for which a condition holds.
                let mut names = Vec::new();
                bare_names(index, &mut names);
                names.retain(|(n, _)| n == name);
                names.iter_mut().for_each(|(n, _)| *n = ".x".into());
                let is_condition = matches!(&other, Value::Typed(x)
                    if x.is_array() && matches!(x.cells(), OwnedColumn::Logical(_)));
                let filter = (is_condition && !names.is_empty()).then(|| {
                    let condition = with_names(index.span(), &names, run.text);
                    format!("filter({name}, {condition})")
                });
                return Err(refuse::no_place(name, &other, filter, index.span()));
            }
        };
        let count = array.cells().len();
        let at = usize::try_from(place).ok().and_then(|i| i.checked_sub(1));
        at.and_then(|i| array.item(i))
            .ok_or_else(|| refuse::past_the_end(name, place, count, index.span()))
    }

    /// The column of the table `x` that the brackets of `e` name, as an array.
    fn column(&self, x: &Table, e: &ParsedExpr, run: &Run<'_>) -> Result<ArrayValue, Refusal> {
        let ParsedExprKind::Item { of, index } = e.kind() else {
            unreachable!("an element");
        };
        let written = |at: SourceSpan| &run.text[at.start as usize..at.end as usize];
        let (table, at) = (written(of.span()), index.span());
        let has = |n: &str| x.names().iter().any(|c| c == n);
        let element = |column: &str| format!("{table}[{}]", bare(column));
        let refused =
            |found: &'static str, hint: Option<String>| refuse::no_column(table, found, hint, at);
        let name = match index.kind() {
            ParsedExprKind::Path(names) => {
                let names: Vec<&str> = names.iter().map(|(n, _)| &**n).collect();
                names.join(".")
            }
            ParsedExprKind::SessionValue(names) => match self.get(&names[0].0) {
                None => {
                    let written = written(at);
                    return Err(refuse::unknown_value(written, at, true, self));
                }
                Some(Value::Unknown) => return Err(Refusal::NotKnown),
                Some(Value::Constant(Logic::String(name))) => name.to_string(),
                Some(_) => return Err(refused("another value", None)),
            },
            ParsedExprKind::String(name) => {
                return Err(refused("a string", has(name).then(|| element(name))));
            }
            ParsedExprKind::Integer(i) => {
                let column = usize::try_from(*i).ok().and_then(|i| i.checked_sub(1));
                let column = column.and_then(|i| x.names().iter().nth(i));
                return Err(refused("its place", column.map(element)));
            }
            ParsedExprKind::Array(items) => {
                let name = |e: &ParsedExpr| match e.kind() {
                    ParsedExprKind::Path(_) => Some(written(e.span()).to_string()),
                    ParsedExprKind::String(name) => Some(bare(name)),
                    _ => None,
                };
                let names: Option<Vec<_>> = items.iter().map(name).collect();
                let hint = names.filter(|n| !n.is_empty()).map(|n| match &n[..] {
                    [one] => format!("{table}[{one}]"),
                    _ => format!("select({table}, [{}])", n.join(", ")),
                });
                return Err(refused("an array", hint));
            }
            ParsedExprKind::Call { .. } => {
                let hint = format!("filter({table}, {})", written(at));
                return Err(refused("a condition", Some(hint)));
            }
            _ => return Err(refused("another expression", None)),
        };
        let Some(place) = x.names().iter().position(|n| n == name) else {
            let is_named =
                matches!(self.get(&name), Some(Value::Constant(Logic::String(n))) if has(n));
            if is_named && matches!(index.kind(), ParsedExprKind::Path(_)) {
                let hint = format!("{table}[@{}]", bare(&name));
                return Err(refuse::unmarked_column(&name, table, &hint, at));
            }
            let names: Vec<_> = x.names().iter().collect();
            let error = unknown_column_refusal([&*name], &names, SYNTAX);
            let error = Box::new(error.expect("a name that the table has not"));
            return Err(Refusal::Record { error, at });
        };
        let cells = &x.columns()[place];
        if !is_held(cells) {
            return Err(refuse::column_of_type(
                &element(&name),
                table,
                &bare(&name),
                cells,
                at,
            ));
        }
        if let OwnedColumn::Double(x) = cells
            && let Some(x) = x.iter().find(|x| !x.is_finite() && !is_na_real(**x))
        {
            let found = text(&Logic::Double(rtemis_r8::ir::Double::value(*x)));
            return Err(refuse::column_not_finite(
                &element(&name),
                table,
                &bare(&name),
                found,
                at,
            ));
        }
        let sensitive = x.sensitive_columns().iter().any(|(n, _)| *n == name);
        Ok(ArrayValue::array(cells.clone()).with_sensitive(sensitive))
    }
}
