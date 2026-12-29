//! One element of a value, `x[i]`: the item of an array at a place, `weights[2]`, or a column
//! of a table as an array, `labs[crp]` and `labs[@name]`.
//!
//! Each is computed before the calculation around it, which reads it by its text
//! ([`item_name()`]).

use rtemis_r8::access::is_na_real;
use rtemis_r8::diagnostic::messages::Message;
use rtemis_r8::diagnostic::{Diagnostic, Suggestion};
use rtemis_r8::ir::Logic;
use rtemis_r8::problem::Syntax;
use rtemis_r8::rules::text::text as text_of;
use rtemis_r8::rules::{Phrase, SessionValue, item_name};
use rtemis_r8::table::facts::unknown_column_refusal;
use rtemis_r8::table::owned::{ArrayValue, OwnedColumn, Table};
use rtemis_r8_lang::{ParsedExpr, SourceSpan, Value as Written, marked};
use rtemis_r8_parser::ParsedExprKind;

use crate::calculation::{bare_names, is_held, needless_mark, typed, with_names};
use crate::complete::bare;
use crate::lint::is_comparison;
use crate::output::message_text;
use crate::refusal::{self as refuse, Refusal};
use crate::session::{Run, SYNTAX, Session};
use crate::value::Value;

/// The value of each element, `x[i]`, by the name under which a calculation reads it.
pub(crate) type Elements = Vec<(String, ArrayValue)>;

impl Session {
    /// `(expressions, run) -> elements`: the value of each element that `of` read, by the
    /// name under which a calculation reads it.
    pub(crate) fn items(&self, of: &[&ParsedExpr], run: &mut Run<'_>) -> Result<Elements, Refusal> {
        fn find<'e>(e: &'e ParsedExpr, out: &mut Vec<&'e ParsedExpr>) {
            match e.kind() {
                ParsedExprKind::Item { .. } => out.push(e),
                _ => e.operands().iter().for_each(|x| find(x, out)),
            }
        }
        let mut found = Vec::new();
        of.iter().for_each(|e| find(e, &mut found));
        let mut made: Elements = Vec::with_capacity(found.len());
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
        // `x[x > 1]`, the items for which a condition holds.
        if let ParsedExprKind::Call { op, .. } = index.kind()
            && is_comparison(*op)
        {
            let mut names = Vec::new();
            bare_names(index, &mut names);
            names.retain(|(n, _)| n == name);
            names.iter_mut().for_each(|(n, _)| *n = ".x".into());
            if !names.is_empty() {
                let condition = with_names(index.span(), &names, run.text);
                let filter = format!("filter({name}, {condition})");
                return Err(refuse::no_place(name, None, Some(&filter), index.span()));
            }
        }
        let place = match self.expression(index, run)? {
            Value::Unknown => return Err(Refusal::NotKnown),
            place if place.is_sensitive() => {
                let at = index.span();
                let written = &run.text[at.start as usize..at.end as usize];
                return Err(self.sensitive(written, at));
            }
            Value::Constant(Logic::Integer(i)) => i,
            other => return Err(refuse::no_place(name, Some(&other), None, index.span())),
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
        // A table that is followed has the names of its columns, no rows, and types that can
        // be a guess.
        if self.follows {
            return Err(Refusal::NotKnown);
        }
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
        let sensitive = x.sensitive_columns().iter().any(|(n, _)| *n == name);
        if let OwnedColumn::Double(x) = cells
            && let Some(x) = x.iter().find(|x| !x.is_finite() && !is_na_real(**x))
        {
            let found = text_of(&Logic::Double(rtemis_r8::ir::Double::value(*x)));
            return Err(refuse::column_not_finite(
                &element(&name),
                table,
                &bare(&name),
                (!sensitive).then_some(found),
                at,
            ));
        }
        Ok(ArrayValue::array(cells.clone()).with_sensitive(sensitive))
    }
}

/// The message on a sensitive value that a statement gives and the print hides.
pub(crate) struct Hidden {
    /// The value as the statement writes it.
    written: String,
    /// The table and the sensitive column that the statement reads from it, where it names
    /// one.
    column: Option<(String, String)>,
    /// How to show it, where the session tells the column.
    way: Option<Phrase>,
}

impl Hidden {
    /// The message on the value that `v`, a part of `text`, gives.
    pub(crate) fn of(v: &Written, session: &Session, text: &str) -> Hidden {
        let written = text[v.span().start as usize..v.span().end as usize].to_string();
        let held = session.bindings().find_map(|(name, x)| {
            let Value::Table(x) = x else { return None };
            let columns = x.sensitive_columns();
            let read =
                |(c, _): &&(String, _)| written.contains(&format!("{}[{}]", bare(name), bare(c)));
            let (column, _) = columns.iter().find(read)?;
            Some((bare(name), bare(column)))
        });
        let way = match &held {
            Some((table, column)) => Some(refuse::without_mark(table, column)),
            None => session.without_mark(),
        };
        Hidden {
            written,
            column: held,
            way,
        }
    }
}

impl Message for Hidden {
    fn key(&self) -> &'static str {
        "info_value_hidden"
    }

    fn text(&self, _: &dyn Syntax) -> String {
        let written = &self.written;
        match &self.column {
            Some((table, column)) => format!(
                "`{written}` is hidden, because the column `{column}` of `{table}` is marked \
                 sensitive."
            ),
            None => format!(
                "`{written}` is hidden, because it was calculated from a column marked sensitive."
            ),
        }
    }

    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        let way = self.way.iter();
        way.map(|p| Suggestion::words(p.text(s))).collect()
    }
}

impl Session {
    /// The refusal of the sensitive value `written` at `at`, in a call that would show it.
    pub(crate) fn sensitive(&self, written: &str, at: SourceSpan) -> Refusal {
        refuse::sensitive(written, at, self.without_mark())
    }

    /// How to remove the mark of the sensitive column of the session, where it holds one
    /// alone.
    fn without_mark(&self) -> Option<Phrase> {
        let of = |(name, x): (&str, &Value)| match x {
            Value::Table(x) => x
                .sensitive_columns()
                .into_iter()
                .map(|(c, _)| (bare(name), c))
                .collect(),
            _ => Vec::new(),
        };
        let mut found = self.bindings().flat_map(of);
        let (table, column) = found.next()?;
        found
            .next()
            .is_none()
            .then(|| refuse::without_mark(&table, &bare(&column)))
    }

    /// `refused`, the refusal of the call at `at` of `text`, without the sensitive values that
    /// the call reads: `@m` stands in place of the value of `m`. Where the refusal can still
    /// show one, a refusal that states no reason.
    ///
    /// A message shows a value by a number, a logical, `missing`, or a string that the call
    /// does not write itself.
    pub(crate) fn without_sensitive(
        &self,
        refused: Refusal,
        at: SourceSpan,
        text: &str,
    ) -> Refusal {
        let call = &text[at.start as usize..at.end as usize];
        let held = self.bindings().filter(|(_, v)| v.is_sensitive());
        let held = held.map(|(n, v)| (["@", &*bare(n)].concat(), v));
        let held: Vec<_> = held.filter(|(n, _)| call.contains(n)).collect();
        let is_stated = match &refused {
            Refusal::Fault(f) => f.code == "value_sensitive",
            Refusal::Record { error, .. } => error.code == "value_sensitive",
            Refusal::NotKnown => true,
            _ => false,
        };
        let Some((name, _)) = held.first().filter(|_| !is_stated) else {
            return refused;
        };
        let failure = refused.clone().failure(text);
        let (mut error, place) = (failure.error, marked(text, failure.at));
        error.detail = error.detail.and_then(|d| {
            let rest = d
                .strip_prefix(&*place)
                .unwrap_or(&d)
                .trim_start_matches('\n');
            (!rest.is_empty()).then(|| rest.to_string())
        });
        if !shows(&error, call, &held) {
            return refused;
        }
        for (name, value) in &held {
            if let SessionValue::Constant(l) = value.in_condition()
                && !matches!(l, Logic::Array(_) | Logic::Bool(_) | Logic::Null)
            {
                with_name(&mut error, &text_of(&l), name);
            }
        }
        // A suggestion that computes with the value has no form without it.
        let alone = |s: &Suggestion| {
            let mut of = Diagnostic::new("", error.kind, error.severity, "");
            of.suggestions = vec![s.clone()];
            !shows(&of, call, &held)
        };
        let suggestions = error.suggestions.iter().filter(|s| alone(s));
        error.suggestions = suggestions.cloned().collect();
        match shows(&error, call, &held) {
            true => refuse::reason_hidden(name, at),
            false => Refusal::Record {
                error: Box::new(error),
                at: failure.at,
            },
        }
    }
}

/// Whether the message `error` on `call` can show one of the values of `held`.
fn shows(error: &Diagnostic, call: &str, held: &[(String, &Value)]) -> bool {
    fn words(x: &str) -> impl Iterator<Item = &str> {
        x.split(|c: char| !c.is_alphanumeric() && c != '_')
    }
    let shown = message_text(error);
    let is_value = |w: &&str| {
        w.starts_with(|c: char| c.is_ascii_digit()) || matches!(*w, "true" | "false" | "missing")
    };
    let is_new = |w: &str| words(call).all(|c| c != w);
    words(&shown).filter(is_value).any(is_new)
        || held.iter().any(|(_, v)| match v.in_condition() {
            SessionValue::Constant(Logic::String(x)) => shown.contains(&*x),
            SessionValue::Constant(Logic::Array(items)) => items
                .iter()
                .any(|x| matches!(x, Logic::String(x) if shown.contains(&**x))),
            _ => false,
        })
}

/// Writes `name` in place of `value`, the text of a value, in each part of `error`.
fn with_name(error: &mut Diagnostic, value: &str, name: &str) {
    // `61.5` is no part of `161.5` or of `61.55`.
    let joins = |c: char| c.is_alphanumeric() || c == '_';
    let replaced = |text: &mut String| {
        let mut out = String::with_capacity(text.len());
        let mut rest = &**text;
        while let Some(i) = rest.find(value) {
            let after = &rest[i + value.len()..];
            let before = rest[..i].chars().next_back();
            let is_part = before.is_some_and(|c| joins(c) || c == '.')
                || after.starts_with(joins)
                || after
                    .strip_prefix('.')
                    .is_some_and(|x| x.starts_with(joins));
            out += &rest[..i];
            out += if is_part { value } else { name };
            rest = after;
        }
        out += rest;
        *text = out;
    };
    replaced(&mut error.headline);
    error.detail.iter_mut().for_each(replaced);
    error.expected.iter_mut().for_each(replaced);
    let received = error.received.iter_mut();
    received.for_each(|r| r.text.iter_mut().for_each(replaced));
    let glosses = error.suggestions.iter_mut().map(|s| &mut s.gloss);
    glosses.for_each(replaced);
}
