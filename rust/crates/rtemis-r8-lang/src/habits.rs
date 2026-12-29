//! What R and Python write and r8 writes otherwise: the parts of a refused text
//! that the parser stops in, each with the words of its refusal and, where one
//! edit gives r8's text, that edit.

use std::ops::Range;

use rtemis_r8::rules::fault::{code, must, phrase_of as phrase};
use rtemis_r8::rules::{Fault, Part};

use crate::parse::parse;

/// A part of a text as another language writes it.
pub(crate) struct Habit {
    /// The bytes of the part.
    pub at: Range<usize>,
    pub fault: Fault,
    /// The text of r8 in its place.
    pub new: Option<String>,
    /// The bytes that a message marks, where they are others than those of the part.
    pub mark: Option<Range<usize>>,
}

/// The words that begin a loop in other languages.
const LOOPS: [&str; 2] = ["for", "while"];

/// A loop, a function, or a binding by `let`, as another language begins it at the byte
/// `at` of `text`, the start of a statement.
fn begun(text: &str, at: usize) -> Option<Habit> {
    let rest = &text[at..];
    let word = &rest[..rest.len() - rest.trim_start_matches(char::is_alphabetic).len()];
    let after = rest[word.len()..].trim_start_matches(' ');
    let is_spaced = after.len() < rest.len() - word.len();
    let is_name = is_spaced && after.starts_with(|c: char| c.is_alphabetic() || c == '_');
    let (end, mark) = (at + word.len(), None);
    if LOOPS.contains(&word) && (is_name || after.starts_with('(')) {
        let since = phrase([Part::Words("since r8 has no "), code(word)]);
        let fault = must("a loop", "must be left out,", since);
        let fault = fault.hint("write the statement once for each value");
        let at = at..end;
        return Some(Habit {
            at,
            fault,
            new: None,
            mark,
        });
    }
    if word == "let" && is_name {
        let fault = must(
            code("let"),
            "must be left out,",
            phrase([
                Part::Words("since a name takes its value by "),
                code("="),
                Part::Words(" alone"),
            ]),
        );
        let mark = Some(at..end);
        let (at, new) = (at..text.len() - after.len(), Some(String::new()));
        return Some(Habit {
            at,
            fault,
            new,
            mark,
        });
    }
    (["fn", "function"].contains(&word) && is_name).then(|| defined(at..end))
}

/// A function that another language defines with the word at `at`.
fn defined(at: Range<usize>) -> Habit {
    let fault = must(
        "a function",
        "must be written",
        "in R, Python, or Rust, since r8 defines none of its own",
    );
    let hint = [
        Part::Words("write the calculation in the call that uses it, such as "),
        code("labs |> set({double: crp * 2})"),
    ];
    let fault = fault.hint(phrase(hint));
    Habit {
        at,
        fault,
        new: None,
        mark: None,
    }
}

/// The word after an `if` whose branches end at the byte `end` of `text` and lack the last
/// one: `elif`, or an `else` on a line of its own.
pub(crate) fn after_if(text: &str, end: usize) -> Option<Habit> {
    let rest = text[end..].trim_start();
    let start = text.len() - rest.len();
    let word = &rest[..rest.len() - rest.trim_start_matches(char::is_alphabetic).len()];
    let mark = Some(start..start + word.len());
    let (fault, new) = match word {
        "elif" | "elseif" | "elsif" => (
            must(code(word), "must be written", code("else if")),
            " else if",
        ),
        "else" => {
            let place = [
                Part::Words("on the line of the "),
                code("}"),
                Part::Words(" before it"),
            ];
            (must(code(word), "must stand", phrase(place)), " else")
        }
        _ => return None,
    };
    let at = end..start + word.len();
    Some(Habit {
        at,
        fault,
        new: Some(new.into()),
        mark,
    })
}

/// A path as Windows writes it, `"C:\Users\ana\labs.csv"`, in the string that holds the byte
/// `at` of `text`, a backslash that begins no escape.
pub(crate) fn windows_path(text: &str, at: usize) -> Option<Habit> {
    let start = text[..at].rfind('"')?;
    let rest = &text[start + 1..];
    let path = &rest[..rest.find(['"', '\n'])?];
    let is_absolute = path.starts_with("\\\\")
        || matches!(path.as_bytes(), [drive, b':', b'\\', ..] if drive.is_ascii_alphabetic());
    // A pattern, such as `\d+\.csv`, has backslashes too.
    let is_file = path.rsplit_once('.').is_some_and(|(before, end)| {
        !before.ends_with('\\') && !end.is_empty() && end.chars().all(char::is_alphanumeric)
    }) && !path.contains(['+', '[', ']', '(', ')', '{', '}', '^', '$']);
    if path.contains(['*', '?', '<', '>', '|']) || !(is_absolute || is_file) {
        return None;
    }
    let (root, folders) = match path.strip_prefix("\\\\") {
        Some(folders) => ("//", folders),
        None => ("", path),
    };
    let folders = folders.replace("\\\\", "/").replace('\\', "/");
    let places = [
        Part::Words("with "),
        code("/"),
        Part::Words(" or "),
        code("\\\\"),
        Part::Words(" in place of each "),
        code("\\"),
    ];
    Some(Habit {
        at: start..start + path.len() + 2,
        fault: must(
            "a Windows path in a string",
            "must be written",
            phrase(places),
        ),
        new: Some(format!("\"{root}{folders}\"")),
        mark: None,
    })
}

/// `if a then b else c`, where the parser stops at `then`, the byte `at` of `text`.
fn with_then(text: &str, at: usize) -> Option<Habit> {
    let mark = at..at + "then".len();
    if !text[at..].starts_with("then") || !is_word(text, mark.clone()) {
        return None;
    }
    let mut starts = text[..at].rmatch_indices("if").map(|(i, _)| i);
    let start = starts.find(|&i| is_word(text, i..i + 2))?;
    let condition = text[start + 2..at].trim();
    let line = text[mark.end..].lines().next().unwrap_or_default();
    let corrected = line.split_once(" else ").and_then(|(yes, no)| {
        let mut end = mark.end + line.trim_end().len();
        let from = mark.end + line.len() - no.len();
        // The last value ends before the brackets that close what holds the `if`.
        loop {
            let (yes, no) = (yes.trim(), text.get(from..end)?.trim());
            let new = format!("if {condition} {{ {yes} }} else {{ {no} }}");
            let count = |c: char| no.matches(c).count();
            let is_whole = [('(', ')'), ('[', ']'), ('{', '}')]
                .iter()
                .all(|(open, close)| count(*open) == count(*close));
            if is_whole && parse(&[&text[..start], &new, &text[end..]].concat()).is_ok() {
                return Some((end, new));
            }
            end = text[..end].strip_suffix([')', ']', '}'])?.trim_end().len();
        }
    });
    let values = phrase([Part::Words("the values of "), code("if")]);
    let place = phrase([Part::Words("in braces, without "), code("then")]);
    let hint = phrase([
        Part::Words("write it as in "),
        code("if crp > 10 { 1 } else { 0 }"),
    ]);
    let fault = must(values, "must stand", place).hint(hint);
    let (at, new) = match corrected {
        Some((end, new)) => (start..end, Some(new)),
        None => (mark.clone(), None),
    };
    Some(Habit {
        at,
        fault,
        new,
        mark: Some(mark),
    })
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
    let of = |at: Range<usize>, fault, new: Option<String>| {
        let mark = None;
        Some(Habit {
            at,
            fault,
            new,
            mark,
        })
    };
    let rest = &text[at..];
    let line = text[..at].rfind(['\n', ';']).map_or(0, |i| i + 1);
    let word = text[line..].trim_start();
    if let Some(found) = begun(text, text.len() - word.len()).or_else(|| with_then(text, at)) {
        return Some(found);
    }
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
    if ["function(", "function ("]
        .iter()
        .any(|f| rest.starts_with(f))
    {
        return Some(defined(at..at + "function".len()));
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
    if rest.starts_with(':') && follows(|c| c.is_ascii_digit()) {
        let open = before.rfind('[').filter(|i| !before[*i..].contains(']'));
        let of_name = |c: char| c.is_alphanumeric() || "_`]".contains(c);
        if open.is_some_and(|i| before[..i].ends_with(of_name)) {
            return of(at..at + 1, places(before, &rest[1..]), None);
        }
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

/// The fault of a range in the brackets after a name, `labs[2:3]`, with the numbers that end
/// `before` and begin `after` as the rows of its example.
fn places(before: &str, after: &str) -> Fault {
    let first = &before[before.trim_end_matches(|c: char| c.is_ascii_digit()).len()..];
    let after = after.trim_start();
    let last = &after[..after.len() - after.trim_start_matches(|c: char| c.is_ascii_digit()).len()];
    let rows = match (first, last) {
        (_, "") => format!("row_number() >= {first}"),
        ("1", last) => format!("row_number() <= {last}"),
        _ => format!("row_number() >= {first} && row_number() <= {last}"),
    };
    let one = [
        Part::Words("one place, not a range with "),
        Part::Token(":"),
    ];
    let fault = must("the brackets after a name", "must hold", phrase(one));
    fault.hint(phrase([
        Part::Words("write "),
        code(&format!("labs |> filter({rows})")),
        Part::Words(" for these rows of a table, or "),
        code("[labs[crp][1], labs[crp][2]]"),
        Part::Words(" for some of the items of an array"),
    ]))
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parse;

    /// The words of other languages that no one edit of a word corrects.
    #[test]
    fn a_statement_of_another_language_is_named() {
        let loops = "A loop must be left out, since r8 has no";
        let function =
            "A function must be written in R, Python, or Rust, since r8 defines none of its own.";
        let values = "The values of `if` must stand in braces, without `then`.";
        let elif = "`elif` must be written `else if`.";
        let place = "`else` must stand on the line of the `}` before it.";
        for (text, headline, marked, ours) in [
            (
                "for f in [\"a\"] { f }",
                &*format!("{loops} `for`."),
                "for",
                None,
            ),
            (
                "a = 1\nfor (x in [1, 2]) { x }",
                &format!("{loops} `for`."),
                "for",
                None,
            ),
            (
                "while true { 1 }",
                &format!("{loops} `while`."),
                "while",
                None,
            ),
            (
                "while (a > 1) { 1 }",
                &format!("{loops} `while`."),
                "while",
                None,
            ),
            ("fn f(x) { x }", function, "fn", None),
            ("function f(x) { x }", function, "function", None),
            ("f = function(x) { x }", function, "function", None),
            (
                "let x = 1",
                "`let` must be left out, since a name takes its value by `=` alone.",
                "let",
                Some("x = 1"),
            ),
            (
                "y = if true then 1 else 2",
                values,
                "then",
                Some("y = if true { 1 } else { 2 }"),
            ),
            (
                "labs |> set({high: if (crp > 10) then \"a\" else log(crp)})",
                values,
                "then",
                Some("labs |> set({high: if (crp > 10) { \"a\" } else { log(crp) }})"),
            ),
            ("y = if a then 1", values, "then", None),
            (
                "y = if a { 1 } elif b { 2 } else { 3 }",
                elif,
                "elif",
                Some("y = if a { 1 } else if b { 2 } else { 3 }"),
            ),
            (
                "if a { 1 } elif b { 2 } elif c { 3 } else { 4 }",
                elif,
                "elif",
                None,
            ),
            (
                "y = if a { 1 }\nelse { 2 }",
                place,
                "else",
                Some("y = if a { 1 } else { 2 }"),
            ),
            (
                "if a {\n  1\n}\n\nelse if b { 2 } else { 3 }",
                place,
                "else",
                Some("} else if b { 2 } else { 3 }"),
            ),
        ] {
            let error = parse(text).expect_err(text);
            assert_eq!(
                error.record(text, &rtemis_r8::problem::Neutral).headline,
                headline
            );
            let at = error.place(text);
            assert_eq!(&text[at.start as usize..at.end as usize], marked, "{text}");
            let line = error.correction(text).map(|c| c.line);
            assert_eq!(line.as_deref(), ours, "{text}");
        }
        // This word is a name as well.
        assert!(parse("let = 1").is_ok());
    }

    /// A path of Windows is refused with its own text corrected, and a pattern is not taken
    /// for one.
    #[test]
    fn a_path_of_windows_is_corrected() {
        let refusal = |text: &str| {
            let error = parse(text).expect_err(text);
            error.record(text, &rtemis_r8::problem::Neutral)
        };
        for (theirs, ours) in [
            (r"C:\Study\ana\labs.csv", "C:/Study/ana/labs.csv"),
            (r"C:\users\new\labs.csv", "C:/users/new/labs.csv"),
            (r"C:\Program Files (x86)\é", "C:/Program Files (x86)/é"),
            (r"C:\\Study\ana", "C:/Study/ana"),
            (r"\\server\labs", "//server/labs"),
            (r"data\labs.csv", "data/labs.csv"),
        ] {
            let text = format!("x = \"a\"\nread_table(\"{theirs}\")");
            let error = refusal(&text);
            let headline = r"A Windows path in a string must be written with `/` or `\\` in place of each `\`.";
            assert_eq!(error.headline, headline, "{theirs}");
            let lines: Vec<&str> = error.suggestions.iter().map(|s| &*s.gloss).collect();
            assert_eq!(lines, [format!("read_table(\"{ours}\")")], "{theirs}");
        }
        for text in [
            r#"x = "\d+\.csv""#,
            r#"x = "a\qb""#,
            r#"x = "\.csv""#,
            r#"x = "C:\d*""#,
        ] {
            assert!(refusal(text).headline.starts_with("A backslash"), "{text}");
        }
    }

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
