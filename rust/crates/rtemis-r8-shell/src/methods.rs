//! A function called after a point, as pandas and polars write it,
//! `labs.filter(crp > 10)`, and a name of R with a dot, `na.omit`: the refusal
//! alone, with the line that r8 runs.

use rtemis_r8::diagnostic::relations::argument_elsewhere;
use rtemis_r8::name::is_identifier;
use rtemis_r8_lang::{Call, SourceSpan, StatementKind, ValueKind, corrected, parse, statements};

use crate::call::FUNCTIONS;
use crate::complete::{bare, enclosing};
use crate::refusal::{self as refuse, Refusal};
use crate::session::{SYNTAX, Session};
use crate::value::Value;

/// A chain of calls after a value: `labs.filter(crp > 10).sort(crp)`.
struct Chain<'a> {
    /// The name before the first point.
    value: &'a str,
    /// Each call without its point: `filter(crp > 10)`.
    calls: Vec<&'a str>,
    /// The bytes of the chain in the text.
    start: usize,
    end: usize,
}

/// The chain of `text` whose first parenthesis is at `open`.
fn chain(text: &str, open: usize) -> Option<Chain<'_>> {
    let is_name = |c: char| c.is_alphanumeric() || c == '_' || c == '.';
    let start = text[..open].trim_end_matches(is_name).len();
    let (value, mut from) = (text[start..open].split_once('.')?.0, open);
    let mut name = start + value.len() + 1;
    if value.is_empty() || !text[open..].starts_with('(') {
        return None;
    }
    let mut calls = Vec::new();
    loop {
        let end = from + closed(&text[from..])?;
        calls.push(&text[name..end]);
        // The next call, also on a line of its own.
        let rest = text[end..].trim_start();
        let next = rest.strip_prefix('.').and_then(|r| {
            let length = r.len() - r.trim_start_matches(is_name).len();
            (length > 0 && r[length..].starts_with('(')).then(|| (text.len() - r.len(), length))
        });
        let Some((at, length)) = next else {
            return Some(Chain {
                value,
                calls,
                start,
                end,
            });
        };
        (name, from) = (at, at + length);
    }
}

/// The length of `text` up to the parenthesis that closes its first.
fn closed(text: &str) -> Option<usize> {
    let (mut depth, mut quote, mut escaped) = (0, None, false);
    for (i, c) in text.char_indices() {
        match (quote, c) {
            _ if escaped => escaped = false,
            (Some(_), '\\') => escaped = true,
            (Some(q), c) if c == q => quote = None,
            (Some(_), _) => {}
            (None, '"' | '`' | '\'') => quote = Some(c),
            (None, '(' | '[' | '{') => depth += 1,
            (None, ')' | ']' | '}') => {
                depth -= 1;
                if depth == 0 {
                    return Some(i + 1);
                }
            }
            _ => {}
        }
    }
    None
}

/// What `read` gives for `text`, one call alone; `None` for another text.
fn with_call<T>(text: &str, read: impl FnOnce(&Call) -> T) -> Option<T> {
    let script = parse(text).ok()?;
    let [s] = script.statements() else {
        return None;
    };
    let StatementKind::Value(v) = s.kind() else {
        return None;
    };
    match v.kind() {
        ValueKind::Call(c) => Some(read(c)),
        _ => None,
    }
}

impl Session {
    /// The refusal of a function that `text` calls after a point, whose
    /// parenthesis at `open` the parser does not read; `None` for another text.
    /// A name that neither the session nor a line before holds is refused first.
    pub(crate) fn after_point(&self, text: &str, open: usize) -> Option<Refusal> {
        let chain = chain(text, open)?;
        // No line of the text has run: a name that a line before binds stands
        // for its value.
        let mut session = self.clone();
        for line in text[..chain.start].lines() {
            if let Some((name, _)) = line.split_once('=')
                && is_identifier(name.trim())
                && self.get(name.trim()).is_none()
            {
                session.bind(name.trim(), Value::Unknown);
            }
        }
        session.chained(&chain, text)
    }

    /// The refusal of a name of R with a dot in it, at the byte `at` or before it,
    /// that names an argument or a column of a record, takes a value, or is called:
    /// `na.strings = "NA"`, `{Sepal.Length: "cm"}`, `my.table = 5`, and `na.omit(labs)`. `None` for another text, and for a
    /// name that the parser has r8's own for, such as `read.csv`.
    pub(crate) fn dotted(&self, text: &str, at: usize) -> Option<Refusal> {
        let is_name = |c: char| c.is_alphanumeric() || c == '_' || c == '.';
        let to = match text[at..].starts_with(is_name) {
            true => at,
            false => text[..at].trim_end_matches(' ').len(),
        };
        let start = text[..to].trim_end_matches(is_name).len();
        let end = text.len() - text[to..].trim_start_matches(is_name).len();
        let (name, after) = (&text[start..end], text[end..].trim_start_matches(' '));
        let mut parts = name.split('.');
        let first = parts.next().unwrap_or_default();
        if name == first
            || first.starts_with(|c: char| c.is_ascii_digit())
            || !parts.all(is_identifier)
            || matches!(name, "is.na" | "read.csv" | "write.csv")
        {
            return None;
        }
        let place = |to: usize| SourceSpan {
            start: start as u32,
            end: to as u32,
        };
        if after.starts_with('(') {
            let is_r =
                matches!(first, "as" | "is" | "na") || text[..start].trim_end().ends_with("|>");
            return is_r.then(|| refuse::no_function(name, place(end), None));
        }
        // `{Sepal.Length: "cm"}`, the name of a column in a record.
        if after.starts_with(':') && text[..start].trim_end().ends_with(['{', ',']) {
            let correction = corrected(text, start..end, &bare(name));
            return Some(
                refuse::name_without_backticks(name, place(end), correction.as_ref())
                    .corrected_by(correction),
            );
        }
        let value = after.strip_prefix('=').filter(|v| !v.starts_with('='))?;
        let written = |of: &str| corrected(text, start..end, of);
        let own = name.trim_start_matches('.').replace('.', "_");
        let correction = match enclosing(&text[..start]) {
            None => is_identifier(&own).then(|| written(&own)).flatten(),
            Some(_) if name == "na.rm" => {
                let value = value.trim_start();
                let given = value.split([',', ')']).next()?.trim_end();
                if !matches!(given, "FALSE" | "F" | "false") {
                    return None;
                }
                let end = text.len() - value.len() + given.len();
                let before = text[..start].trim_end().strip_suffix(',')?.len();
                return Some(refuse::keeps_missing(
                    place(end),
                    corrected(text, before..end, ""),
                ));
            }
            Some(function) => {
                let function = function.unwrap_or_default();
                let declared = self.declaration(&function);
                let has = declared.is_some_and(|(p, ..)| p.iter().any(|p| p.name() == own));
                match argument_elsewhere(&["R8::", &*function].concat(), name) {
                    Some(elsewhere) => written(elsewhere),
                    None => has.then(|| written(&own)).flatten(),
                }
            }
        };
        Some(refuse::dotted_name(name, place(end), correction))
    }

    /// The refusal of `name`, which is no function of the shell, at `at` after `|>`
    /// without parentheses.
    pub(crate) fn unknown_after_pipe(&self, name: &str, at: SourceSpan) -> Refusal {
        let call = [name, "()"].concat();
        let script = parse(&call).ok();
        let near = script.and_then(|s| match s.statements().first()?.kind() {
            StatementKind::Value(v) => match v.kind() {
                ValueKind::Call(c) => Some(self.near(c, true, &call)),
                _ => None,
            },
            _ => None,
        });
        let near: Vec<_> = near.into_iter().flatten().map(|(f, _)| f).collect();
        let names = if near.is_empty() {
            &FUNCTIONS[..]
        } else {
            &near
        };
        refuse::unknown_function(name, at, refuse::write_any(names).text(SYNTAX))
    }

    /// The refusal of the bracket at the byte `at` of `text` after a name that holds a
    /// constant or a list, `sites[1]`; `None` for another name, such as that of a table.
    pub(crate) fn indexed(&self, text: &str, at: usize) -> Option<Refusal> {
        let is_name = |c: char| c.is_alphanumeric() || c == '_';
        let before = text[..at].trim_end();
        let name = &before[before.trim_end_matches(is_name).len()..];
        if !text[at..].starts_with('[') || !is_identifier(name) {
            return None;
        }
        // No line of the text has run.
        let mut session = self.clone();
        session.follows = true;
        for s in statements(text) {
            if s.span().end as usize <= at {
                session.follow(&s, text);
            }
        }
        let place = SourceSpan {
            start: at as u32,
            end: at as u32 + 1,
        };
        match session.get(name)? {
            value if value.is_constant() => {
                let held = &*value.constant()?;
                let start = before.len() - name.len();
                let end = text[at..]
                    .find([']', '\n'])
                    .map_or(text.len(), |i| at + i + 1);
                let written = text[start..end].trim_end();
                Some(refuse::no_position(name, written, held, place))
            }
            _ => None,
        }
    }

    fn chained(&self, chain: &Chain, text: &str) -> Option<Refusal> {
        let at = |from: usize, length: usize| SourceSpan {
            start: from as u32,
            end: (from + length) as u32,
        };
        if self.get(chain.value).is_none() {
            let place = at(chain.start, chain.value.len());
            return Some(refuse::unknown_name(chain.value, place, false, self));
        }
        let calls: Option<Vec<_>> = chain.calls.iter().map(|c| self.piped(c)).collect();
        let correction = calls.and_then(|calls| {
            let new = format!("{} |> {}", chain.value, calls.join(" |> "));
            let written = corrected(text, chain.start..chain.end, &new);
            written.filter(|c| self.runs(&c.line))
        });
        let point = at(chain.start + chain.value.len(), 1);
        Some(refuse::after_point(point, correction))
    }

    /// The call `text` of a function after a point as r8 writes it after `|>`.
    fn piped(&self, text: &str) -> Option<String> {
        with_call(text, |c| match self.runs_after(text) {
            true => Some(text.to_string()),
            false => self.counterpart(c, text),
        })?
    }

    /// The call `c` of `text` after `|>`, as a call of what r8 has in place of its
    /// function.
    fn counterpart(&self, c: &Call, text: &str) -> Option<String> {
        self.near(c, true, text)
            .into_iter()
            .find_map(|f| self.rewritten(c, f, true, text))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{Transcript, message_text};

    /// A text is read whole before its first line runs.
    #[test]
    fn a_line_before_gives_the_name_its_value() {
        let text = "labs = read_table(\"labs.csv\")\nlabs.query(crp > 10)";
        let ran = Session::new().run(text, &mut Transcript::default());
        let shown = message_text(&ran.expect_err(text).error);
        assert!(
            shown.ends_with("Suggestion: labs |> filter(crp > 10)"),
            "{shown}"
        );
    }

    /// With parentheses, `fliter` would be refused again.
    #[test]
    fn a_name_of_no_function_after_a_pipe_is_refused_as_one() {
        for (name, ours) in [("fliter", "`filter`"), ("mutate", "`set`")] {
            let text = format!("labs = 1\nlabs |> {name}");
            let ran = Session::new().run(&text, &mut Transcript::default());
            let shown = message_text(&ran.expect_err(&text).error);
            let first = format!("The shell has no function `{name}`. [function_unknown]");
            assert!(shown.starts_with(&first), "{shown}");
            let last = format!("Suggestion: write {ours}");
            assert!(shown.ends_with(&last), "{shown}");
        }
    }

    /// The advice for a table is wrong for a list.
    #[test]
    fn a_position_in_a_list_is_refused_as_one() {
        let shown = |session: &mut Session, text: &str| {
            let ran = session.run(text, &mut Transcript::default());
            message_text(&ran.expect_err(text).error)
        };
        let text = "x = [10, 20]\nx[1]";
        let list = "`x[1]` was not read, since r8 does not take one value out of a list by its \
                    position yet. [token_unexpected]";
        let found = shown(&mut Session::new(), text);
        assert!(found.starts_with(list), "{found}");
        assert!(
            found.ends_with("write `10`, the first value of `x`"),
            "{found}"
        );
        let mut session = Session::new();
        let ran = session.run("x = [10, 20]\ny = 5", &mut Transcript::default());
        assert!(ran.is_ok());
        assert!(shown(&mut session, "x[1]").starts_with(list));
        let one = "`y` must be written without brackets, since it holds one value.";
        assert!(shown(&mut session, "y[1]").starts_with(one));
        assert!(shown(&mut session, "labs[1]").starts_with("A part of a table must"));
    }

    #[test]
    fn a_chain_ends_at_its_last_parenthesis() {
        let text = "x = labs.filter(site == \"a)\").sort(crp) |> drop(id)";
        let found = chain(text, text.find('(').expect("a call")).expect("a chain");
        assert_eq!(found.value, "labs");
        assert_eq!(found.calls, ["filter(site == \"a)\")", "sort(crp)"]);
        assert_eq!(&text[found.end..], " |> drop(id)");
        for text in ["filter(1)", "labs.filter(crp", ".filter(1)"] {
            let open = text.find('(').expect("a parenthesis");
            assert!(chain(text, open).is_none(), "{text}");
        }
    }
}
