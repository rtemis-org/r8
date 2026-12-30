//! The parts of a script that an editor can show beside its text, the blocks `metadata` and
//! `args`, and the edits of the text that change the fields of `metadata`. An edit lays the
//! block out in r8's one style, and keeps its comments and the text around it.

use rtemis_r8::script::{fields, metadata_type};
use rtemis_r8_lang::{
    Entry, SourceSpan, StatementKind, StatementText, Value, ValueKind, format, parse, statements,
};

use crate::arguments::ARGS;
use crate::changes::changes;
use crate::complete::bare;
use crate::session::SYNTAX;
use crate::{Failure, Session};

/// The word that begins the block `metadata`.
pub(crate) const METADATA: &str = "metadata";

/// The field that a save of changed statements writes.
const DATE_UPDATED: &str = "date_updated";

/// The new text of the part `at` of a script.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Edit {
    pub at: SourceSpan,
    pub text: String,
}

/// Why r8 does not write a field.
#[derive(Debug)]
pub enum Refused {
    /// The block of the text has the error, which stands before any edit.
    Block(Box<Failure>),
    /// The block with the new fields would have the error.
    Field(Box<Failure>),
}

/// Whether `statement` is the text of a block that `word` begins, also one that r8 refuses.
pub(crate) fn begins(statement: &str, word: &str) -> bool {
    let rest = statement.strip_prefix(word);
    rest.is_some_and(|rest| rest.trim_start().starts_with('{'))
}

/// The block that `word` begins in `text`, whose statements are `all`.
fn block<'a>(text: &str, all: &'a [StatementText], word: &str) -> Option<&'a StatementText> {
    let of = |s: &StatementText| &text[s.span().start as usize..s.span().end as usize];
    all.iter().find(|s| begins(of(s), word))
}

/// `(text, statements) -> metadata, args`: the two blocks of a script, each where it has one.
pub fn blocks<'a>(text: &str, all: &'a [StatementText]) -> [Option<&'a StatementText>; 2] {
    [METADATA, ARGS].map(|word| block(text, all, word))
}

/// The entries of the block `metadata` whose text is `block`; `None` for one with an error.
pub fn entries(block: &str) -> Option<Vec<Entry>> {
    let script = parse(block).ok()?;
    match script.statements().first()?.kind() {
        StatementKind::Metadata(record) => Some(of_record(record).to_vec()),
        _ => None,
    }
}

/// The entries of a record; none of another value.
pub fn of_record(record: &Value) -> &[Entry] {
    match record.kind() {
        ValueKind::Record(entries) => entries,
        _ => &[],
    }
}

fn name(e: &Entry) -> &str {
    e.name().map_or("", |n| n.name())
}

/// `(text, fields) -> edit`: the edit of the script `text` that gives each of `fields`, a name
/// with its value as r8 writes it, that value in the block `metadata`, and removes one of
/// `None`. A script without the block gets one before its first line. `None` where the text has
/// the values already.
pub fn edit_metadata(
    text: &str,
    fields: &[(String, Option<String>)],
) -> Result<Option<Edit>, Refused> {
    let all = statements(text);
    let block = block(text, &all, METADATA);
    let (at, own) = match block {
        Some(s) => (
            s.span(),
            &text[s.span().start as usize..s.span().end as usize],
        ),
        None => {
            let start = first_line(text) as u32;
            (SourceSpan { start, end: start }, "metadata {}")
        }
    };
    if let Some(e) = block.and_then(StatementText::error) {
        return Err(Refused::Block(failure(e, own)));
    }
    let mut new = own.to_string();
    for (name, value) in fields {
        new = with_field(&new, name, value.as_deref());
    }
    // The checks of the fields read the whole block, such as that of its two dates.
    let mut new = match statements(&new).first().and_then(StatementText::error) {
        Some(e) => return Err(Refused::Field(failure(e, &new))),
        None => format(&new).map_err(|e| Refused::Field(failure(&e, &new)))?,
    };
    match block {
        Some(_) => new.truncate(new.trim_end().len()),
        None => new.push('\n'),
    }
    let is_same = block.is_some() && fields_are_same(own, &new);
    Ok((!is_same).then(|| least(text, at, &new)))
}

fn failure(e: &rtemis_r8_lang::SyntaxError, text: &str) -> Box<Failure> {
    Box::new(Session::following().syntax_failure(e, text))
}

/// Whether two texts of a block state the same fields in one order.
fn fields_are_same(a: &str, b: &str) -> bool {
    let (Some(a), Some(b)) = (entries(a), entries(b)) else {
        return false;
    };
    let is_same = |(a, b): (&Entry, &Entry)| name(a) == name(b) && a.value().is_same(b.value());
    a.len() == b.len() && a.iter().zip(&b).all(is_same)
}

/// Where the first statement of `text` can stand: after a byte-order mark, and after the line
/// `#!` that names the program of the file.
fn first_line(text: &str) -> usize {
    let mark = text.len() - text.trim_start_matches('\u{feff}').len();
    match text[mark..].starts_with("#!") {
        true => text.find('\n').map_or(text.len(), |n| n + 1),
        false => mark,
    }
}

/// `(block, name, value) -> block`: the text with the entry `of`, or without it for `None`. The
/// layout is left to the formatter. A block that an entry before broke stays as it is.
fn with_field(block: &str, of: &str, value: Option<&str>) -> String {
    let Some(all) = entries(block) else {
        return block.to_string();
    };
    let own = all.iter().position(|e| name(e) == of);
    let put = |from: usize, to: usize, text: &str| [&block[..from], text, &block[to..]].concat();
    let (i, value) = match (own, value) {
        (None, None) => return block.to_string(),
        (Some(i), Some(value)) => {
            let at = all[i].value().span();
            return put(at.start as usize, at.end as usize, value);
        }
        (Some(i), None) => (i, None),
        (None, Some(value)) => {
            // After the last field that the type declares before this one.
            let declared = fields(&metadata_type());
            let place = |n: &str| declared.iter().position(|f| f.name.as_str() == n);
            let is_before = |e: &Entry| place(name(e)) < place(of);
            let before = all.iter().rposition(is_before);
            let text = [&bare(of), ": ", value].concat();
            let Some(i) = before else {
                let brace = block.find('{').map_or(0, |n| n + 1);
                return put(brace, brace, &["\n", &text, ","].concat());
            };
            (i, Some(text))
        }
    };
    let end = all[i].value().span().end as usize;
    let line_end = block[end..].find('\n').map_or(block.len(), |n| end + n);
    // The comma after the entry, with nothing but a comment after it on its line.
    let comma = block[end..].starts_with(',').then_some(end + 1);
    let is_last = |from: usize| {
        let rest = block[from..line_end].trim();
        rest.is_empty() || rest.starts_with('#')
    };
    match (value, comma) {
        (Some(text), Some(from)) if is_last(from) => {
            put(line_end, line_end, &["\n", &text, ","].concat())
        }
        (Some(text), _) => put(end, end, &[",\n", &text].concat()),
        (None, _) => {
            let start = all[i].name().map_or(end, |n| n.span().start as usize);
            let before = block[..start].trim_end_matches([' ', '\t']);
            let end = comma.unwrap_or_else(|| comma_after(block, end));
            let is_line = before.ends_with('\n') && block[end..line_end.max(end)].trim().is_empty();
            put(if is_line { before.len() - 1 } else { start }, end, "")
        }
    }
}

/// The end of the comma that follows `end`, past spaces and comments, or `end` without one.
fn comma_after(block: &str, end: usize) -> usize {
    let mut at = end;
    for line in block[end..].split_inclusive('\n') {
        let code = line.split('#').next().unwrap_or_default();
        match code.find(|c: char| !c.is_whitespace()) {
            Some(n) if code[n..].starts_with(',') => return at + n + 1,
            Some(_) => return end,
            None => at += line.len(),
        }
    }
    end
}

/// The edit of the part `at` of `text` to `new`, without what both begin and end with.
fn least(text: &str, at: SourceSpan, new: &str) -> Edit {
    let own = &text[at.start as usize..at.end as usize];
    let same = |(a, b): &(char, char)| a == b;
    let length = |(c, _): (char, char)| c.len_utf8();
    let pairs = own.chars().zip(new.chars());
    let before: usize = pairs.take_while(same).map(length).sum();
    let rest = own[before..].chars().rev().zip(new[before..].chars().rev());
    let after: usize = rest.take_while(same).map(length).sum();
    Edit {
        at: SourceSpan {
            start: at.start + before as u32,
            end: at.end - after as u32,
        },
        text: new[before..new.len() - after].to_string(),
    }
}

/// `(saved, now, today) -> edit`: the edit that gives `date_updated` the date `today`, such as
/// `2026-12-29`, for a save of the text `now` in place of `saved`. There is none where the block
/// states no `date_updated`, and where no statement differs: comments, layout, the lines of
/// `///`, and `metadata` itself are no change of the script's work. The error is that of a text
/// that r8 cannot read, whose statements it cannot compare.
pub fn date_updated(saved: &str, now: &str, today: &str) -> Result<Option<Edit>, Box<Failure>> {
    let script = parse(now).map_err(|e| failure(&e, now))?;
    let states = script.statements().iter().any(|s| match s.kind() {
        StatementKind::Metadata(record) => {
            of_record(record).iter().any(|e| name(e) == DATE_UPDATED)
        }
        _ => false,
    });
    // An earlier text that does not read differs in the statement that is corrected.
    let is_changed = changes(saved, now).map_or(true, |c| !c.statements.is_empty());
    if !states || !is_changed {
        return Ok(None);
    }
    let field = (DATE_UPDATED.to_string(), Some(SYNTAX.string(today)));
    // A script that begins after today keeps its date.
    Ok(edit_metadata(now, &[field]).unwrap_or_default())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn applied(text: &str, edit: Option<Edit>) -> String {
        edit.map_or(text.to_string(), |e| {
            let (from, to) = (e.at.start as usize, e.at.end as usize);
            [&text[..from], &e.text, &text[to..]].concat()
        })
    }

    fn edited(text: &str, fields: &[(&str, Option<&str>)]) -> String {
        let fields = fields
            .iter()
            .map(|(n, v)| (n.to_string(), v.map(Into::into)));
        let edit = edit_metadata(text, &fields.collect::<Vec<_>>());
        applied(text, edit.expect("an edit"))
    }

    #[test]
    fn a_field_takes_its_place_in_the_block() {
        let block = "# Labs.\nmetadata {\n  title: \"é\",  # A name.\n  # Above.\n  \
                     date_started: \"2026-12-01\",\n}\n\nx  =  1\n";
        for (field, expected) in [
            (("title", Some("\"b\"")), block.replace("\"é\"", "\"b\"")),
            (("title", Some("\"é\"")), block.to_string()),
            (
                ("goal", Some("\"b\"")),
                block.replace("name.\n", "name.\n  goal: \"b\",\n"),
            ),
            (
                ("date_updated", Some("\"2026-12-02\"")),
                block.replace("01\",\n", "01\",\n  date_updated: \"2026-12-02\",\n"),
            ),
            (("custom", None), block.to_string()),
            (
                ("date_started", None),
                block.replace("  date_started: \"2026-12-01\",\n", ""),
            ),
        ] {
            assert_eq!(edited(block, &[field]), expected, "{field:?}");
        }
    }

    #[test]
    fn a_block_in_any_layout_takes_and_loses_a_field() {
        let goal = ("goal", Some("\"b\""));
        let both = "metadata {\n  title: \"a\",\n  goal: \"b\",\n}";
        for text in [
            "metadata {title: \"a\"}",
            "metadata {title: \"a\",}",
            "metadata {title: \"a\" }",
            "metadata {\n  title: \"a\"\n}",
            "metadata {\n  title: \"a\"\n  ,\n}",
        ] {
            assert_eq!(edited(text, &[goal]), both, "{text}");
            assert_eq!(edited(text, &[("title", None)]), "metadata {}", "{text}");
        }
        assert_eq!(
            edited(both, &[("goal", None), ("title", None)]),
            "metadata {}"
        );
        assert_eq!(
            edited("metadata {goal: \"b\"}", &[("title", Some("\"a\""))]),
            both
        );
    }

    #[test]
    fn a_script_without_the_block_gets_one_first() {
        let block = "metadata {\n  title: \"a\",\n}\n\n";
        for start in ["", "\u{feff}", "#! /usr/bin/env r8\n"] {
            for rest in ["", "x = 1\n", "# Labs.\nx = 1\n"] {
                let text = [start, rest].concat();
                let new = edited(&text, &[("title", Some("\"a\""))]);
                assert_eq!(new, [start, block, rest].concat());
                assert!(parse(new.trim_start_matches('\u{feff}')).is_ok(), "{new}");
            }
        }
    }

    #[test]
    fn a_wrong_field_is_refused_and_a_broken_block_stays() {
        let told = |text: &str, name: &str, value: &str| match edit_metadata(
            text,
            &[(name.into(), Some(value.into()))],
        ) {
            Err(Refused::Field(f)) => ("field", f.error.headline),
            Err(Refused::Block(f)) => ("block", f.error.headline),
            Ok(_) => panic!("{text} takes {name}"),
        };
        let block = "metadata {date_started: \"2026-12-02\", goal: \"a\"}";
        for (name, value, code) in [
            (
                "date_updated",
                "\"2026-12-01\"",
                "`date_updated` must be on or after",
            ),
            ("question", "\"b\"", "question"),
            ("title", "\"\"", "`title`"),
            ("tilte", "\"a\"", "`tilte` must be one of"),
        ] {
            let (place, headline) = told(block, name, value);
            assert_eq!(place, "field", "{name}");
            assert!(headline.contains(code), "{headline}");
        }
        assert_eq!(told("metadata {title: 1}", "goal", "\"a\"").0, "block");
        assert_eq!(told("metadata {title: \"a\"", "goal", "\"a\"").0, "block");
    }

    #[test]
    fn a_save_of_changed_statements_writes_the_date() {
        let of = |date: &str, rest: &str| {
            format!("metadata {{\n  date_updated: \"{date}\",\n}}\n{rest}")
        };
        let saved = of("2026-12-01", "x = 1\n");
        let updated = |saved: &str, now: &str| {
            let edit = date_updated(saved, now, "2026-12-29").map_err(|f| f.error.code)?;
            Ok::<_, String>(applied(now, edit))
        };
        for same in [
            "x = 1\n",
            "x  =  1",
            "# A comment.\nx = 1\n",
            "/// Why.\nx = 1\n",
        ] {
            let now = of("2026-12-01", same);
            assert_eq!(updated(&saved, &now), Ok(now.clone()), "{same}");
        }
        for changed in [
            "x = 2\n",
            "x = 1\ny = 2\n",
            "",
            "args {\n  n: integer = 1,\n}\nx = 1\n",
        ] {
            let now = of("2026-12-01", changed);
            assert_eq!(updated(&saved, &now), Ok(of("2026-12-29", changed)));
            assert_eq!(updated(&saved, changed), Ok(changed.into()));
        }
        // A text that does not read has no statements to compare.
        assert!(updated(&saved, &of("2026-12-01", "x = \n")).is_err());
        let corrected = of("2026-12-29", "x = 1\n");
        assert_eq!(updated(&of("2026-12-01", "x = \n"), &saved), Ok(corrected));
        // A script that begins later keeps its text.
        let later = "metadata {\n  date_started: \"2027-01-01\",\n  date_updated: \"2027-01-01\",\n}\nx = 1";
        assert_eq!(updated("", later), Ok(later.into()));
    }
}
