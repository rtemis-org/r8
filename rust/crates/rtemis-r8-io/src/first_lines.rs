//! What the first lines of a delimited text show of its form: the character between two
//! cells, and whether the first line holds the names of the columns.

use std::borrow::Cow;

use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::progress::Progress;
use rtemis_r8::message::pluralize;
use rtemis_r8::problem::Syntax;
use rtemis_r8::text::escape_controls;

use crate::csv::{Cell, Options, Rows};
use crate::message::{delimiter_line, header_only_line, of_file, quote};
use crate::records::FileState;
use crate::text;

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

/// What a call states of the form of a delimited text.
#[derive(Debug, Clone, Default)]
pub struct StatedForm<'a> {
    /// The byte between two cells; `None` where the first lines show it.
    pub delimiter: Option<u8>,
    /// Whether the first line holds the names of the columns; `None` where the first lines
    /// show it.
    pub header: Option<bool>,
    /// The columns that the call names, by its type or by an argument.
    pub names: Vec<&'a str>,
    /// The texts of a missing cell, beside the empty one and `NA`.
    pub missing: Vec<&'a str>,
}

/// The form of a delimited text.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub struct TextForm {
    /// The byte between two cells.
    pub delimiter: u8,
    /// Whether the first line holds the names of the columns.
    pub header: bool,
    /// Whether the first lines show the delimiter, which the call does not state.
    is_found: bool,
    /// Whether the text is one line, read as the names of the columns without a statement of the
    /// call.
    is_one_line: bool,
}

impl TextForm {
    /// How [`crate::Csv`] splits the text.
    pub fn options(&self) -> Options {
        Options::default()
            .delimiter(self.delimiter)
            .header(self.header)
    }

    /// The messages of a read of the file `label` that state what the call does not: a
    /// delimiter other than a comma, and a first line that is the whole text.
    pub fn records(&self, label: &str, s: &dyn Syntax) -> Vec<Diagnostic> {
        self.lines(s)
            .into_iter()
            .map(|(progress, line)| progress.record(of_file(label, &line), None))
            .collect()
    }

    /// The lines of [`TextForm::records()`], for a host that states them in one message.
    pub fn sentences(&self, s: &dyn Syntax) -> Vec<String> {
        self.lines(s).into_iter().map(|(_, line)| line).collect()
    }

    fn lines(&self, s: &dyn Syntax) -> Vec<(Progress, String)> {
        let mut out = Vec::new();
        if self.is_found && self.delimiter != b',' {
            out.push((Progress::DelimiterFound, delimiter_line(self.delimiter, s)));
        }
        if self.is_one_line {
            out.push((Progress::HeaderOnly, header_only_line(s)));
        }
        out
    }
}

/// `(text, file, stated, is_whole) -> form`: the form of the text of the CSV or TSV file
/// `file`: what `stated` states, and otherwise what the first 100 lines show. `is_whole`
/// is `false` for the start of a longer text, whose last line can be cut.
///
/// The refusals: `delimiter_unclear`, where more than one character can stand between the
/// cells, and `header_unclear`, where the first line looks like a row of the table.
pub fn text_form(
    text: &str,
    file: &str,
    stated: &StatedForm<'_>,
    is_whole: bool,
) -> Result<TextForm, FileState> {
    let delimiter = match stated.delimiter {
        Some(d) => d,
        None => delimiter_of(text, file, is_whole)?,
    };
    let mut is_one_line = false;
    let header = match stated.header {
        Some(header) => header,
        None => {
            let lines = first_rows(text, delimiter, is_whole);
            if is_row(&lines, stated) {
                return Err(FileState::HeaderUnclear {
                    file: file.to_string(),
                    columns: lines[0].cells.len() as u64,
                    lines: (lines.iter().take(2))
                        .map(|l| (l.number, cut(&escape_controls(l.text))))
                        .collect(),
                });
            }
            is_one_line = is_whole && lines.len() == 1;
            true
        }
    };
    Ok(TextForm {
        delimiter,
        header,
        is_found: stated.delimiter.is_none(),
        is_one_line,
    })
}

/// A line of a text.
struct Line<'a> {
    /// Its number, from 1.
    number: u64,
    /// The line as the text holds it.
    text: &'a str,
    cells: Vec<Cow<'a, str>>,
}

/// The first line of `text` and up to 100 below it, those without a character left out, up to
/// one that does not split into cells.
fn first_rows(text: &str, delimiter: u8, is_whole: bool) -> Vec<Line<'_>> {
    let mut rows = Rows::new(text, delimiter);
    let mut cells = Vec::new();
    let mut lines = Vec::new();
    while lines.len() <= LINES {
        let (number, start) = (rows.line, rows.at());
        let Ok(true) = rows.next(&mut cells) else {
            break;
        };
        let line = &text[start..rows.at()];
        if !is_whole && rows.at() == text.len() && !line.ends_with(['\n', '\r']) {
            break;
        }
        if !is_blank(&cells) {
            lines.push(Line {
                number,
                text: line.trim_end_matches(['\n', '\r']),
                cells: cells.iter().map(Cell::text).collect(),
            });
        }
    }
    lines
}

/// What a cell holds, by its text alone.
#[derive(Debug, Clone, Copy, PartialEq)]
enum Holds {
    Nothing,
    Number(f64),
    /// A date or a date-time.
    Date,
    Text,
}

fn holds(cell: &str, stated: &StatedForm<'_>) -> Holds {
    let t = text::trim(cell);
    if t.is_empty() || t == "NA" || stated.missing.contains(&t) {
        return Holds::Nothing;
    }
    match text::double(t, true) {
        Some(x) if x.is_finite() => Holds::Number(x),
        _ if text::date(t).is_some() || text::datetime(t).is_some() || text::clock(t).is_some() => {
            Holds::Date
        }
        _ => Holds::Text,
    }
}

/// `(lines, stated) -> bool`: whether the first of `lines` looks like a row of the table that
/// the others hold, and not like the names of its columns.
///
/// A line equal to the first is left out of the others, as is one of another number of cells,
/// and a missing cell decides nothing. The first of these that applies decides:
///
/// 1. The line has the name of a column that the call names: names.
/// 2. A cell is of another kind than the cells below it, which are all numbers or all dates:
///    names, such as `age` over 63 and 41.
/// 3. The line has three numbers or more, all whole and in equal steps: names, such as the
///    years 2019, 2020, and 2021.
/// 4. Of the cells that can tell, at least one fits its column, and at least half do: a row. A
///    date fits a column of dates; a number, the range of the numbers below it, widened on each
///    side by its width, and with fewer than 10 of them by the largest magnitude where that is
///    more; and a text fits where it occurs again below. A text that does not occur again
///    counts for no side.
/// 5. Any other line: names.
///
/// Lines of names that this takes for a row: two years over values of thousands; numbers as
/// names, in no equal steps, over counts of their magnitude; and a name that is a cell of its
/// column too. Rows that it takes for names: texts alone, none of which occurs again; three
/// numbers or more in equal steps; and the only line of a file.
fn is_row(lines: &[Line<'_>], stated: &StatedForm<'_>) -> bool {
    let Some((first, below)) = lines.split_first() else {
        return false;
    };
    if first.cells.iter().any(|c| stated.names.contains(&&**c)) {
        return false;
    }
    let is_counted = |l: &&Line<'_>| l.cells.len() == first.cells.len() && l.cells != first.cells;
    let below: Vec<&Line<'_>> = below.iter().filter(is_counted).collect();
    let (mut told, mut fit) = (0, 0);
    let mut numbers = Vec::new();
    for (k, cell) in first.cells.iter().enumerate() {
        let of_first = holds(cell, stated);
        if let Holds::Number(x) = of_first {
            numbers.push(x);
        }
        let column = below.iter().map(|l| holds(&l.cells[k], stated));
        let column: Vec<Holds> = column.filter(|h| *h != Holds::Nothing).collect();
        let values: Vec<f64> = (column.iter())
            .filter_map(|h| match h {
                Holds::Number(x) => Some(*x),
                _ => None,
            })
            .collect();
        let is_numbers = !column.is_empty() && values.len() == column.len();
        let is_dates = !column.is_empty() && column.iter().all(|h| *h == Holds::Date);
        let fits = match of_first {
            Holds::Nothing => continue,
            Holds::Number(x) if is_numbers => is_near(x, &values),
            Holds::Date if is_dates => true,
            _ if is_numbers || is_dates => return false,
            // A text that differs from the cells below it can be a name or a cell.
            Holds::Text if below.iter().any(|l| l.cells[k] == *cell) => true,
            _ => continue,
        };
        told += 1;
        fit += usize::from(fits);
    }
    !is_steps(&numbers) && fit > 0 && 2 * fit >= told
}

/// Whether `x` is in the range of `values`, widened as [`is_row()`] states.
fn is_near(x: f64, values: &[f64]) -> bool {
    let low = values.iter().copied().fold(f64::INFINITY, f64::min);
    let high = values.iter().copied().fold(f64::NEG_INFINITY, f64::max);
    let width = match values.len() {
        ..10 => (high - low).max(low.abs()).max(high.abs()),
        _ => high - low,
    };
    (low - width..=high + width).contains(&x)
}

/// Whether `numbers` are three or more whole numbers in equal steps other than 0.
fn is_steps(numbers: &[f64]) -> bool {
    let [a, b, _, ..] = numbers else {
        return false;
    };
    let step = b - a;
    step != 0.0
        && numbers.iter().all(|x| x.fract() == 0.0)
        && numbers.windows(2).all(|w| w[1] - w[0] == step)
}

/// `(text, file, is_whole) -> delimiter`: the character between two cells of the CSV file
/// `file`, from the first 100 lines of its text. `is_whole` is `false` for the start of a
/// longer text, whose last line can be cut.
///
/// Of a comma, a semicolon, a tab, and a vertical bar, it is the one that gives every line
/// the same number of cells, at least two. A line end or a delimiter in quotes is part of
/// its cell. Where none does, it is the one that splits the first line, so that the read
/// names the lines of another number of cells; and where none splits it, a comma, as of a
/// text of one column. The refusal, `delimiter_unclear`: more than one is left.
fn delimiter_of(text: &str, file: &str, is_whole: bool) -> Result<u8, FileState> {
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

    /// Whether the first line of `text` is read as names; `None` where the call has to state it.
    fn names(text: &str) -> Option<bool> {
        names_as(text, &StatedForm::default())
    }

    fn names_as(text: &str, stated: &StatedForm<'_>) -> Option<bool> {
        match text_form(text, "f.csv", stated, true) {
            Ok(form) => Some(form.header),
            Err(FileState::HeaderUnclear { .. }) => None,
            Err(e) => panic!("{e:?}"),
        }
    }

    #[test]
    fn a_line_over_cells_of_another_kind_holds_names() {
        for text in [
            "",
            "id,age\n",
            "id,age\na,63\nb,41\n",
            "id,visit\na,2026-01-12\nb,NA\n",
            "2019,visit\n5,2026-01-12 08:30\n",
            "site,note\nnorth,none\nsouth,mild\n",
            // Columns without a value below.
            "1,2\n,\n",
            // A line of names that stands twice.
            "site,note\nsite,note\nnorth,none\n",
        ] {
            assert_eq!(names(text), Some(true), "{text:?}");
        }
    }

    #[test]
    fn a_line_that_fits_its_columns_is_refused() {
        for text in [
            "p01,63,0.3\np02,41,1.5\np03,58,NA\n",
            "2026-01-12\n2026-01-13\n",
            "north,mild\nsouth,none\nnorth,severe\n",
            "5\n3\n4\n",
            "NA,63\na,41\n",
        ] {
            assert_eq!(names(text), None, "{text:?}");
        }
        let stated = |header| StatedForm {
            header: Some(header),
            ..StatedForm::default()
        };
        for header in [true, false] {
            assert_eq!(names_as("5\n3\n4\n", &stated(header)), Some(header));
        }
    }

    #[test]
    fn numbers_as_names_are_told_by_their_steps_and_their_distance() {
        assert_eq!(names("2019,2020,2021\n1950,2100,2200\n"), Some(true));
        assert_eq!(names("site,2019,2020\nnorth,5,7\nsouth,3,4\n"), Some(true));
        // Two years over values of their magnitude.
        assert_eq!(names("2019,2020\n1950,2100\n"), None);
        // Ten cells and more give the range, and fewer the magnitude too.
        let below = |n: usize| "40\n".repeat(n / 2) + &"50\n".repeat(n - n / 2);
        assert_eq!(names(&format!("70\n{}", below(10))), Some(true));
        assert_eq!(names(&format!("60\n{}", below(10))), None);
        assert_eq!(names(&format!("70\n{}", below(9))), None);
    }

    #[test]
    fn a_name_that_the_call_names_decides() {
        let text = "a,63\nb,41\na,58\n";
        assert_eq!(names(text), None);
        let of = |names| StatedForm {
            names,
            ..StatedForm::default()
        };
        assert_eq!(names_as(text, &of(vec!["a"])), Some(true));
        assert_eq!(names_as(text, &of(vec!["id"])), None);
        // A text of a missing cell tells nothing.
        let missing = StatedForm {
            missing: vec!["-"],
            ..StatedForm::default()
        };
        assert_eq!(names("-\n5\n"), Some(true));
        assert_eq!(names_as("-,5\n5,4\n", &missing), None);
    }

    #[test]
    fn the_refusal_holds_the_first_line_and_the_one_below_it() {
        let text = format!("\n{0},5\r\n\n{0},4\n{0},3\n", "x".repeat(80));
        let refused = text_form(&text, "f.csv", &StatedForm::default(), true);
        let Err(FileState::HeaderUnclear { columns, lines, .. }) = refused else {
            panic!("{refused:?}");
        };
        let shown = format!("{}...", "x".repeat(SHOWN));
        assert_eq!((columns, lines), (2, vec![(2, shown.clone()), (4, shown)]));
    }

    #[test]
    fn only_a_whole_text_of_one_line_states_that_it_has_no_row() {
        let of = |text, stated: &StatedForm<'_>, is_whole| {
            let form = text_form(text, "f.csv", stated, is_whole).unwrap();
            form.sentences(&rtemis_r8::problem::RSyntax)
        };
        let nothing = StatedForm::default();
        let said = of("id;age\n", &nothing, true);
        assert_eq!(said.len(), 2, "{said:?}");
        assert!(said[1].starts_with("The file has one line"), "{said:?}");
        assert_eq!(of("id,age\na", &nothing, false), [""; 0]);
        assert_eq!(of("id,age\na,5\n", &nothing, true), [""; 0]);
        let stated = StatedForm {
            delimiter: Some(b';'),
            header: Some(true),
            ..StatedForm::default()
        };
        assert_eq!(of("id;age\n", &stated, true), [""; 0]);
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
        let line = split_line(',', &vec!["ab;c".to_string(); 9]);
        let (words, shown) = line.split_once(": ").expect("the cells");
        assert_eq!(words, "line 1 has 9 cells between commas");
        assert!(shown.starts_with("\"ab;c\", \"ab;c\""), "{line}");
        assert_eq!(shown.chars().count(), SHOWN + 3, "{line}");
        assert!(shown.ends_with("..."), "{line}");
    }
}
