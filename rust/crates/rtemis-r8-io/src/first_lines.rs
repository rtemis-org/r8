//! What the first lines of a delimited text show of its form: the character between two
//! cells.

use std::borrow::Cow;

use rtemis_r8::message::pluralize;

use crate::csv::{Cell, Rows};
use crate::message::quote;
use crate::records::FileState;

/// The lines that are read, those without a character left out.
const LINES: usize = 100;

/// The characters of a line that a message shows.
const SHOWN: usize = 60;

/// The characters that a search takes for the one between two cells, and what a message
/// calls several of them. The first is that of a text of one column.
const DELIMITERS: [(u8, &str); 4] = [
    (b',', "commas"),
    (b';', "semicolons"),
    (b'\t', "tabs"),
    (b'|', "vertical bars"),
];

/// How a character splits the first lines of a text.
struct Split {
    delimiter: u8,
    /// The cells of the first line.
    first: Vec<String>,
    /// Whether every line has as many cells as the first.
    is_even: bool,
}

/// `(text, file, is_whole) -> delimiter`: the character between two cells of the CSV file
/// `file`, from the first 100 lines of its text. `is_whole` is `false` for the start of a
/// longer text, whose last line can be cut.
///
/// Of a comma, a semicolon, a tab, and a vertical bar, it is the one that gives every line
/// the same number of cells, two or more, where a line end or a delimiter in quotes is
/// part of its cell. Where none does, it is the one that splits the first line, so that the read
/// names the lines of another number of cells; and where none splits it, a comma, as of a
/// text of one column. The refusal, `delimiter_unclear`: more than one is left.
pub fn delimiter_of(text: &str, file: &str, is_whole: bool) -> Result<u8, FileState> {
    let splits = DELIMITERS
        .iter()
        .filter_map(|&(d, _)| split(text, d, is_whole));
    let mut splits: Vec<Split> = splits.filter(|s| s.first.len() > 1).collect();
    if splits.iter().any(|s| s.is_even) {
        splits.retain(|s| s.is_even);
    }
    match &splits[..] {
        [] => Ok(b','),
        [one] => Ok(one.delimiter),
        _ => Err(FileState::DelimiterUnclear {
            file: file.to_string(),
            splits: (splits.into_iter())
                .map(|s| (char::from(s.delimiter), s.first))
                .collect(),
        }),
    }
}

/// How `delimiter` splits the first lines of `text`; `None` where it does not split the first.
fn split(text: &str, delimiter: u8, is_whole: bool) -> Option<Split> {
    let mut rows = Rows::new(text, delimiter);
    let mut cells = Vec::new();
    let mut first: Option<Vec<String>> = None;
    let mut is_even = true;
    let mut lines = 0;
    while lines < LINES && is_even {
        match rows.next(&mut cells) {
            Ok(true) => {}
            Ok(false) => break,
            // A quote that the cut leaves open.
            Err(_) if !is_whole && lines > 0 => break,
            Err(_) => is_even = false,
        }
        let is_cut = !is_whole && rows.at() == text.len() && !text.ends_with(['\n', '\r']);
        if is_even && (is_cut || is_blank(&cells)) {
            continue;
        }
        match &first {
            Some(first) => is_even &= cells.len() == first.len(),
            None if is_even => first = Some(cells.iter().map(|c| c.text().into()).collect()),
            None => return None,
        }
        lines += 1;
    }
    first.map(|first| Split {
        delimiter,
        first,
        is_even,
    })
}

/// Whether the line of `cells` holds no character.
fn is_blank(cells: &[Cell<'_>]) -> bool {
    matches!(cells, [one] if one.is_empty())
}

/// What a message calls several of the character `delimiter`.
pub(crate) fn delimiters(delimiter: u8) -> Cow<'static, str> {
    let named = DELIMITERS.iter().find(|(d, _)| *d == delimiter);
    named.map_or_else(
        || quote(&char::from(delimiter).to_string()).into(),
        |(_, name)| (*name).into(),
    )
}

/// The line that shows how `delimiter` splits the first line into `cells`, cut to 60
/// characters.
pub(crate) fn split_line(delimiter: char, cells: &[String]) -> String {
    let texts: Vec<String> = cells.iter().map(|c| quote(c)).collect();
    format!(
        "line 1 has {} between {}: {}",
        pluralize(cells.len() as u64, "cell", "cells"),
        delimiters(delimiter as u8),
        cut(&texts.join(", "))
    )
}

/// The first [`SHOWN`] characters of `line`, with `...` where it has more.
fn cut(line: &str) -> String {
    match line.char_indices().nth(SHOWN) {
        Some((end, _)) => format!("{}...", &line[..end]),
        None => line.to_string(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn found(text: &str) -> Result<char, Vec<char>> {
        match delimiter_of(text, "f.csv", true) {
            Ok(d) => Ok(d.into()),
            Err(FileState::DelimiterUnclear { splits, .. }) => {
                Err(splits.into_iter().map(|(d, _)| d).collect())
            }
            Err(e) => panic!("{e:?}"),
        }
    }

    #[test]
    fn the_delimiter_gives_every_line_the_same_number_of_cells() {
        for (d, _) in DELIMITERS {
            let d = char::from(d);
            let of = |text: &str| found(&text.replace('^', &d.to_string()));
            assert_eq!(of("id^age^crp\na^63^0.3\nb^41^\n"), Ok(d));
            // A decimal comma, a list, and a quoted cell hold other characters.
            assert_eq!(of("id^crp\na^\"0,3; 1|2\t\"\nb^\"1\n2^3\"\n"), Ok(d));
            assert_eq!(of("\n\nid^age\r\n\r\na^63"), Ok(d));
        }
        assert_eq!(found("id;crp\na;0,3\nb;1,5\n"), Ok(';'));
        assert_eq!(found("\"id\";\"crp\"\n\"a\";\"0,3\"\n"), Ok(';'));
    }

    #[test]
    fn a_text_of_one_column_has_a_comma() {
        for text in [
            "",
            "\n",
            "id\n1\n2\n",
            "note\nchest pain, mild\nnone\n",
            "id",
        ] {
            assert_eq!(found(text), Ok(','), "{text:?}");
        }
    }

    /// The read then names the lines that differ.
    #[test]
    fn lines_of_another_width_leave_the_delimiter_of_the_first() {
        assert_eq!(found("id,age\na,63\nb,41,7\n"), Ok(','));
        assert_eq!(found("id;age\na;63\nb;41;7\n"), Ok(';'));
        assert_eq!(found("id,age\na,\"63\nb,41\n"), Ok(','));
    }

    #[test]
    fn two_delimiters_that_fit_are_refused() {
        assert_eq!(found("1,5;2,5\n3,5;4,5\n"), Err(vec![',', ';']));
        // Neither fits, and both split the first line.
        assert_eq!(found("id,name;alias\na\nb,c;d,e\n"), Err(vec![',', ';']));
    }

    #[test]
    fn a_line_that_the_start_of_a_text_cuts_is_left_out() {
        let of = |text| delimiter_of(text, "f.csv", false).unwrap();
        assert_eq!(of("id;crp;note\na;0,3;\"x\"\nb;1"), b';');
        assert_eq!(of("id;crp;note\na;0,3;\"x;y"), b';');
        // Only the lines read decide.
        let far = "id;crp\n".to_string() + &"a;0,3\n".repeat(LINES) + "b\n";
        assert_eq!(found(&far), Ok(';'));
    }

    #[test]
    fn a_shown_line_is_cut() {
        let cells = [";".to_string(), "x".repeat(80)];
        let line = split_line(',', &cells);
        assert!(
            line.starts_with("line 1 has 2 cells between commas: \";\", \"xxx"),
            "{line}"
        );
        assert!(line.ends_with("x..."), "{line}");
    }
}
