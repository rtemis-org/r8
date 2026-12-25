//! A function called after a point, as pandas and polars write it,
//! `labs.filter(crp > 10)`, and a name of R with a dot, `na.omit`: the refusal
//! alone, with the line that r8 runs.

use rtemis_r8::ir::Logic;
use rtemis_r8::name::{QualifiedName, is_identifier};
use rtemis_r8_lang::{Call, SourceSpan, StatementKind, ValueKind, corrected, parse};

use crate::complete::enclosing;
use crate::refusal::{self as refuse, Refusal};
use crate::session::Session;
use crate::value::Value;

/// A chain of calls after a value: `labs.filter(crp > 10).sort(["crp"])`.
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
                session.bind(name.trim(), Value::Constant(Logic::Null));
            }
        }
        session.chained(&chain, text)
    }

    /// The refusal of a name of R with a dot in it, at the byte `at` or before it,
    /// that names an argument, takes a value, or is called: `na.strings = "NA"`,
    /// `my.table = 5`, and `na.omit(labs)`. `None` for another text, and for a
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
        let value = after.strip_prefix('=').filter(|v| !v.starts_with('='))?;
        let written = |of: &str| corrected(text, start..end, of);
        let own = name.trim_start_matches('.').replace('.', "_");
        let line = match enclosing(&text[..start]) {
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
                let q = QualifiedName::parse(&format!("R8::{}", function.unwrap_or_default()));
                let params = q.ok().and_then(|q| Some(self.declared(&q)?.0));
                let has = params.is_some_and(|p| p.iter().any(|p| p.name() == own));
                has.then(|| written(&own)).flatten()
            }
        };
        Some(refuse::dotted_name(name, place(end), line))
    }

    fn chained(&self, chain: &Chain, text: &str) -> Option<Refusal> {
        let at = |from: usize, length: usize| SourceSpan {
            start: from as u32,
            end: (from + length) as u32,
        };
        if self.get(chain.value).is_none() {
            let place = at(chain.start, chain.value.len());
            return Some(refuse::unknown_name(
                chain.value,
                place,
                false,
                self.names(),
            ));
        }
        let calls: Option<Vec<_>> = chain.calls.iter().map(|c| self.piped(c)).collect();
        let line = calls.and_then(|calls| {
            let line = text[..chain.start].rfind('\n').map_or(0, |i| i + 1);
            let end = text[chain.end..].find('\n');
            let end = end.map_or(text.len(), |i| chain.end + i);
            let (before, after) = (&text[line..chain.start], &text[chain.end..end]);
            let written = format!("{before}{} |> {}{after}", chain.value, calls.join(" |> "));
            self.runs(&written).then(|| written.trim().to_string())
        });
        let point = at(chain.start + chain.value.len(), 1);
        Some(refuse::after_point(point, line))
    }

    /// The call `text` of a function after a point as r8 writes it after `|>`.
    fn piped(&self, text: &str) -> Option<String> {
        let script = parse(text).ok()?;
        let [s] = script.statements() else {
            return None;
        };
        let StatementKind::Value(v) = s.kind() else {
            return None;
        };
        let ValueKind::Call(c) = v.kind() else {
            return None;
        };
        match self.runs_after(text) {
            true => Some(text.to_string()),
            false => self.counterpart(c, text),
        }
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

    #[test]
    fn a_chain_ends_at_its_last_parenthesis() {
        let text = "x = labs.filter(site == \"a)\").sort([\"crp\"]) |> drop([\"id\"])";
        let found = chain(text, text.find('(').expect("a call")).expect("a chain");
        assert_eq!(found.value, "labs");
        assert_eq!(found.calls, ["filter(site == \"a)\")", "sort([\"crp\"])"]);
        assert_eq!(&text[found.end..], " |> drop([\"id\"])");
        for text in ["filter(1)", "labs.filter(crp", ".filter(1)"] {
            let open = text.find('(').expect("a parenthesis");
            assert!(chain(text, open).is_none(), "{text}");
        }
    }
}
