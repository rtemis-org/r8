//! What R and Python write and r8 writes otherwise: the parts of a refused text
//! that the parser stops in, each with the words of its refusal and, where one
//! edit gives r8's text, that edit.

use std::ops::Range;

use rtemis_r8::diagnostic::call::source;
use rtemis_r8::rules::{Fault, Part};

use crate::message::{must, phrase};

/// A part of a text as another language writes it.
pub(crate) struct Habit {
    /// The bytes of the part.
    pub at: Range<usize>,
    pub fault: Fault,
    /// The text of r8 in its place.
    pub new: Option<String>,
}

/// Texts that r8 writes with other characters, each with r8's own. The parser
/// stops at the start of one or inside it.
const WRITTEN: [(&str, &str); 14] = [
    ("%>%", "|>"),
    ("%in%", "in"),
    ("%%", "%"),
    ("is.na", "is_missing"),
    ("na.rm = TRUE", "skip_missing = true"),
    ("na.rm=TRUE", "skip_missing = true"),
    ("na.rm = T", "skip_missing = true"),
    ("na.rm=T", "skip_missing = true"),
    ("read.csv", "read_table"),
    ("write.csv", "write_table"),
    ("TRUE", "true"),
    ("FALSE", "false"),
    ("and", "&&"),
    ("or", "||"),
];

/// The date without quotes, `2026-01-15`, whose month or day begins at the byte
/// `at` of `text`, where the parser stops at its zero.
fn date_at(text: &str, at: usize) -> Option<Range<usize>> {
    let is_date = |s: &str| {
        let shape = |(i, c): (usize, char)| match i {
            4 | 7 => c == '-',
            _ => c.is_ascii_digit(),
        };
        s.len() == 10 && s.char_indices().all(shape)
    };
    let starts = [5, 8].into_iter().filter_map(|n| at.checked_sub(n));
    let mut dates = starts.map(|i| i..i + 10);
    dates.find(|d| text.get(d.clone()).is_some_and(is_date) && is_word(text, d.clone()))
}

/// The habit that `text` holds at the byte `at`, where the parser stops.
pub(crate) fn habit(text: &str, at: usize) -> Option<Habit> {
    let of = |at: Range<usize>, fault, new: Option<String>| Some(Habit { at, fault, new });
    let rest = &text[at..];
    for (theirs, ours) in WRITTEN {
        let first = at.saturating_sub(theirs.len());
        let starts = (first..=at).filter(|&i| text.is_char_boundary(i));
        let mut starts = starts.filter(|&i| text[i..].starts_with(theirs));
        // The parser stops after a name with a point, at its parenthesis.
        let holds = |i: usize| at < i + theirs.len() || theirs.contains('.');
        if let Some(start) = starts.find(|&i| holds(i) && is_word(text, i..i + theirs.len())) {
            let end = start + theirs.len();
            let fault = must(code(theirs), "must be written", code(ours));
            return of(start..end, fault, Some(ours.to_string()));
        }
    }
    if let Some(inner) = rest.strip_prefix('\'') {
        let line = inner.lines().next()?;
        let inner = &line[..line.find('\'')?];
        let new = (!inner.contains(['"', '\\'])).then(|| format!("\"{inner}\""));
        let fault = must(
            "a string",
            "must stand",
            "in double quotes, not in single ones",
        );
        return of(at..at + inner.len() + 2, fault, new);
    }
    let digits = rest.len() - rest.trim_start_matches(|c: char| c.is_ascii_digit()).len();
    if digits > 0 && rest[digits..].starts_with('L') && is_word(text, at..at + digits + 1) {
        let fault = must(
            code(&rest[..=digits]),
            "must be written",
            phrase([
                code(&rest[..digits]),
                Part::Words(", which is a whole number already"),
            ]),
        );
        return of(at..at + digits + 1, fault, Some(rest[..digits].to_string()));
    }
    if let Some(date) = date_at(text, at) {
        let written = &text[date.clone()];
        let fault = must(code(written), "must be written", "in double quotes");
        let new = format!("\"{written}\"");
        return of(date, fault, Some(new));
    }
    let grouped = rest.trim_start_matches(|c: char| c.is_ascii_digit() || c == '_');
    let number = &rest[..rest.len() - grouped.len()];
    if digits > 0 && number.contains('_') && is_word(text, at..at + number.len()) {
        let ours = number.replace('_', "");
        let fault = must(code(number), "must be written", code(&ours));
        return of(at..at + number.len(), fault, Some(ours));
    }
    let line = text[..at].rfind(['\n', ';']).map_or(0, |i| i + 1);
    let word = text[line..].trim_start();
    if ["function(", "function ("]
        .iter()
        .any(|f| rest.starts_with(f))
    {
        let fault = must(
            "a function",
            "must be written",
            "in R, Python, or Rust, since r8 defines none of its own",
        );
        let hint = [
            Part::Words("write the calculation in the call that uses it, such as "),
            code("labs |> set({double: crp * 2})"),
        ];
        return of(at..at + "function".len(), fault.hint(phrase(hint)), None);
    }
    let loads = |w: &str| {
        let rest = word.strip_prefix(w);
        rest.is_some_and(|r| !r.trim_start().starts_with('='))
    };
    if loads("import ") || loads("from ") {
        let start = text.len() - word.len();
        let end = start + word.lines().next().unwrap_or_default().trim_end().len();
        let fault = must(
            "this line",
            "must be",
            "left out, since r8's functions need no loading",
        );
        return of(start..end, fault, None);
    }
    let before = text[..at].trim_end();
    let follows = |f: fn(char) -> bool| before.ends_with(f);
    if rest.starts_with('[') && follows(|c| c.is_alphanumeric() || c == '_') {
        let fault = must(
            "a part of a table",
            "must be taken",
            "by a function, not in brackets",
        );
        let hint = [
            Part::Words("write "),
            code("filter(labs, crp > 10)"),
            Part::Words(" for some of its rows, or "),
            code("select(labs, [\"crp\"])"),
            Part::Words(" for some of its columns"),
        ];
        return of(at..at + 1, fault.hint(phrase(hint)), None);
    }
    if rest.starts_with(':') && follows(|c| c.is_ascii_digit()) {
        let fault = must(
            "a list",
            "must hold",
            phrase([
                Part::Words("each of its values, not a range with "),
                Part::Token(":"),
            ]),
        );
        let hint = [
            Part::Words("write "),
            code("[1, 2, 3]"),
            Part::Words(" for the values from 1 to 3"),
        ];
        return of(at..at + 1, fault.hint(phrase(hint)), None);
    }
    None
}

/// Whether no letter, digit, or underscore continues the part `at` of `text` on a
/// side where it ends in one.
fn is_word(text: &str, at: Range<usize>) -> bool {
    let goes_on = |c: Option<char>| c.is_some_and(|c| c.is_alphanumeric() || c == '_');
    let part = &text[at.clone()];
    let starts = goes_on(part.chars().next()) && goes_on(text[..at.start].chars().next_back());
    let ends = goes_on(part.chars().next_back()) && goes_on(text[at.end..].chars().next());
    !starts && !ends
}

/// Code, as it is written.
fn code(text: &str) -> Part {
    Part::Call(Box::new(source(text)))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parse;

    /// Each text of another language is refused, and its corrected line reads.
    #[test]
    fn each_text_of_another_language_is_corrected() {
        for (theirs, ours) in WRITTEN {
            let text = match theirs {
                "is.na" | "read.csv" | "write.csv" => format!("x = {theirs}(crp)"),
                "%>%" => format!("labs {theirs} nrow()"),
                "TRUE" | "FALSE" => format!("x = {theirs}"),
                _ if theirs.starts_with("na.rm") => format!("x = mean(crp, {theirs})"),
                _ => format!("labs |> filter(a {theirs} b)"),
            };
            let error = parse(&text)
                .expect_err(&text)
                .record(&text, &rtemis_r8::problem::Neutral);
            let lines: Vec<&str> = error.suggestions.iter().map(|s| &*s.gloss).collect();
            assert_eq!(lines, [text.replace(theirs, ours)], "{text}");
            assert!(parse(lines[0]).is_ok(), "{}", lines[0]);
        }
    }
}
