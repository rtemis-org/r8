//! Delimited text, split as RFC 4180 states it.
//!
//! A line ends with a line feed, a carriage return, or both. A cell that begins with
//! a quote ends with one, and two quotes within it are one; a quote within a cell
//! that does not begin with one is a character of it. A line without a character is
//! no row of a table of two or more columns.

use std::borrow::Cow;
use std::fmt;

use rtemis_r8::diagnostic::tables::IndexRefusal;
use rtemis_r8::ir::Logic;

use crate::Header;

/// The form of a delimited text. A host builds it from `default()` and its setters.
#[derive(Debug, Clone, Copy)]
#[non_exhaustive]
pub struct Options {
    /// The character between two cells, an ASCII character other than a quote and
    /// the ends of a line.
    pub delimiter: u8,
    /// Whether the first line holds the names of the columns, as it does by default; without
    /// it every line is a row, and the columns are `x_1`, `x_2`, and so on.
    pub header: bool,
}

impl Options {
    /// With `header`.
    pub fn header(mut self, header: bool) -> Self {
        self.header = header;
        self
    }

    /// With `delimiter`.
    pub fn delimiter(mut self, delimiter: u8) -> Self {
        self.delimiter = delimiter;
        self
    }
}

impl Default for Options {
    fn default() -> Self {
        Options {
            delimiter: b',',
            header: true,
        }
    }
}

/// A cell.
#[derive(Debug, Clone, Copy)]
pub struct Cell<'a> {
    /// The characters, without the quotes around them.
    raw: &'a str,
    /// Whether the cell begins and ends with a quote.
    pub quoted: bool,
    /// Whether it holds two quotes for one.
    doubled: bool,
}

impl<'a> Cell<'a> {
    /// Whether the cell holds no character and no quote.
    pub fn is_empty(&self) -> bool {
        !self.quoted && self.raw.is_empty()
    }

    /// The text of the cell.
    pub fn text(&self) -> Cow<'a, str> {
        if self.doubled {
            Cow::Owned(self.raw.replace("\"\"", "\""))
        } else {
            Cow::Borrowed(self.raw)
        }
    }
}

/// A text that does not split into cells.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Malformed {
    /// The line, from 1.
    pub line: u64,
    /// What it is.
    pub kind: MalformedKind,
}

/// What a text that does not split is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MalformedKind {
    /// A cell that begins with a quote and does not end with one.
    Unclosed,
    /// Characters after the quote that ends a cell.
    AfterQuote,
    /// No line.
    Empty,
    /// A delimiter that does not separate cells.
    Delimiter,
}

impl fmt::Display for Malformed {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.kind {
            MalformedKind::Unclosed => {
                write!(
                    f,
                    "the quote that begins a cell in line {} is not closed",
                    self.line
                )
            }
            MalformedKind::AfterQuote => write!(
                f,
                "a cell in line {} has characters after its closing quote",
                self.line
            ),
            MalformedKind::Empty => f.write_str("the file has no header"),
            MalformedKind::Delimiter => f.write_str(
                "a delimiter is an ASCII character other than a quote and the end of a line",
            ),
        }
    }
}

impl std::error::Error for Malformed {}

/// A delimited text with the names of its columns.
#[derive(Debug, Clone)]
pub struct Csv<'a> {
    header: Header,
    body: Rows<'a>,
    /// The bound of the rows after the header, counted once
    /// ([`Csv::rows_bound()`]).
    bound: std::cell::OnceCell<u64>,
}

/// Whether the byte `d` sets cells apart: an ASCII character other than a
/// quote, the end of a line, and NUL.
pub(crate) fn separates(d: u8) -> bool {
    d.is_ascii() && !matches!(d, b'"' | b'\n' | b'\r' | 0)
}

impl<'a> Csv<'a> {
    /// The text, whose first line that is not empty is the header, or the first row where
    /// `options` states no header.
    pub fn new(text: &'a str, options: Options) -> Result<Csv<'a>, Malformed> {
        let d = options.delimiter;
        if !separates(d) {
            return Err(Malformed {
                line: 1,
                kind: MalformedKind::Delimiter,
            });
        }
        let mut body = Rows::new(text, d);
        let mut cells = Vec::new();
        let mut first = body.clone();
        loop {
            if !body.next(&mut cells)? {
                return Err(Malformed {
                    line: 1,
                    kind: MalformedKind::Empty,
                });
            }
            if cells.len() != 1 || !cells[0].is_empty() {
                break;
            }
            first = body.clone();
        }
        let names = match options.header {
            true => cells.iter().map(|c| c.text().into_owned()).collect(),
            false => (1..=cells.len()).map(|k| format!("x_{k}")).collect(),
        };
        Ok(Csv {
            header: Header::new(names),
            body: if options.header { body } else { first },
            bound: std::cell::OnceCell::new(),
        })
    }

    /// An upper bound of the rows after the header: the line ends after it,
    /// each a line feed or a carriage return without a line feed after it, and
    /// one more for a last line without one. A line end within a quoted cell,
    /// an empty line, and a line of another width count as rows, so the bound
    /// is at least the rows that a read gives. One pass of `memchr` over the
    /// text, and a second over its carriage returns where it holds one; the
    /// read reserves each column from it.
    pub fn rows_bound(&self) -> u64 {
        *self.bound.get_or_init(|| {
            let b = &self.body.text.as_bytes()[self.body.at.min(self.body.text.len())..];
            if b.is_empty() {
                return 0;
            }
            let feeds = memchr::memchr_iter(b'\n', b).count() as u64;
            let returns = match memchr::memchr(b'\r', b) {
                None => 0,
                Some(_) => memchr::memchr_iter(b'\r', b)
                    .filter(|&i| b.get(i + 1) != Some(&b'\n'))
                    .count() as u64,
            };
            let last = u64::from(!matches!(b.last(), Some(b'\n' | b'\r')));
            feeds + returns + last
        })
    }

    /// The bytes of the text, the header included.
    pub fn text_len(&self) -> u64 {
        self.body.text.len() as u64
    }

    /// The names of the columns that a read takes.
    pub fn header(&self) -> &[String] {
        self.header.names()
    }

    /// The columns of the text, and those that a read takes.
    pub fn columns(&self) -> &Header {
        &self.header
    }

    /// `(text, columns) -> text`: with the columns that `columns` names, in the order
    /// given, which a read takes alone. A cell of another column is split and not read.
    /// The refusal is that of a name that is no one column of the text, or that `columns`
    /// repeats.
    pub fn choose(mut self, columns: &[String]) -> Result<Csv<'a>, Box<IndexRefusal>> {
        self.header.choose(columns)?;
        Ok(self)
    }

    /// [`Csv::choose()`], with the columns of the file that `condition` reads after those of
    /// `columns`, for a read of the rows that it keeps.
    pub fn choose_for(
        self,
        columns: &[String],
        condition: Option<&Logic>,
    ) -> Result<Csv<'a>, Box<IndexRefusal>> {
        let mut csv = self.choose(columns)?;
        csv.header.for_condition(condition)?;
        Ok(csv)
    }

    /// The text, of which a read takes the columns at `columns` of those of this one.
    pub fn only(&self, columns: &[usize]) -> Csv<'a> {
        Csv {
            header: self.header.only(columns),
            body: self.body.clone(),
            bound: self.bound.clone(),
        }
    }

    /// The number of cells of a row.
    pub(crate) fn width(&self) -> usize {
        self.header.of_file().len()
    }

    /// The cells of a row in the columns that a read takes.
    pub(crate) fn taken<'c>(&self, row: &'c [Cell<'a>]) -> impl Iterator<Item = &'c Cell<'a>> {
        (0..self.header().len()).map(|k| &row[self.header.place(k)])
    }

    /// The rows after the header.
    pub(crate) fn rows(&self) -> Rows<'a> {
        self.body.clone()
    }

    /// The text, and the place of its first row after the header.
    pub(crate) fn body(&self) -> (&'a str, usize) {
        (self.body.text, self.body.at)
    }

    /// The rows from the place `at` of the text, which starts a line; their lines
    /// are counted from 0.
    pub(crate) fn rows_at(&self, at: usize) -> Rows<'a> {
        Rows {
            at,
            line: 0,
            ..self.body.clone()
        }
    }
}

/// The rows of a delimited text.
#[derive(Debug, Clone)]
pub(crate) struct Rows<'a> {
    text: &'a str,
    at: usize,
    /// The line of the next row, from 1.
    pub line: u64,
    delimiter: u8,
}

impl<'a> Rows<'a> {
    /// The rows of `text` from its start.
    pub fn new(text: &'a str, delimiter: u8) -> Rows<'a> {
        Rows {
            text,
            at: 0,
            line: 1,
            delimiter,
        }
    }

    /// The place in the text of the next row.
    pub fn at(&self) -> usize {
        self.at
    }

    /// Reads the cells of the next line; `false` at the end.
    #[inline]
    pub fn next(&mut self, cells: &mut Vec<Cell<'a>>) -> Result<bool, Malformed> {
        cells.clear();
        self.append(cells)
    }

    /// Adds the cells of the next line to `cells`; `false` at the end.
    pub fn append(&mut self, cells: &mut Vec<Cell<'a>>) -> Result<bool, Malformed> {
        let b = self.text.as_bytes();
        if self.at >= b.len() {
            return Ok(false);
        }
        let first = self.line;
        let malformed = |kind, line| Err(Malformed { line, kind });
        loop {
            let mut i = self.at;
            if i < b.len() && b[i] == b'"' {
                let line = self.line;
                let start = i + 1;
                let mut doubled = false;
                let mut k = start;
                loop {
                    let Some(q) = memchr::memchr(b'"', &b[k..]) else {
                        return malformed(MalformedKind::Unclosed, line);
                    };
                    k += q;
                    if b.get(k + 1) == Some(&b'"') {
                        doubled = true;
                        k += 2;
                        continue;
                    }
                    break;
                }
                let raw = &self.text[start..k];
                self.line += lines(raw.as_bytes());
                cells.push(Cell {
                    raw,
                    quoted: true,
                    doubled,
                });
                i = k + 1;
                match b.get(i) {
                    None | Some(b'\n' | b'\r') => {}
                    Some(c) if *c == self.delimiter => {}
                    Some(_) => return malformed(MalformedKind::AfterQuote, self.line),
                }
            } else {
                let start = i;
                while i < b.len() && b[i] != self.delimiter && b[i] != b'\n' && b[i] != b'\r' {
                    i += 1;
                }
                cells.push(Cell {
                    raw: &self.text[start..i],
                    quoted: false,
                    doubled: false,
                });
            }
            match b.get(i) {
                Some(c) if *c == self.delimiter => self.at = i + 1,
                Some(b'\r') => {
                    self.at = i + 1 + usize::from(b.get(i + 1) == Some(&b'\n'));
                    break;
                }
                Some(_) => {
                    self.at = i + 1;
                    break;
                }
                None => {
                    self.at = i;
                    break;
                }
            }
        }
        debug_assert!(self.line >= first);
        self.line += 1;
        Ok(true)
    }
}

/// The lines of `text` up to the last one that ends in it, where `text` is the start
/// of a longer one, with the delimiter `delimiter`. A line end in quotes ends no line.
pub(crate) fn whole_lines(text: &str, delimiter: u8) -> &str {
    let mut rows = Rows::new(text, delimiter);
    let (mut cells, mut end) = (Vec::new(), 0);
    while let Ok(true) = rows.next(&mut cells) {
        if !text[..rows.at].ends_with(['\n', '\r']) {
            break;
        }
        end = rows.at;
    }
    &text[..end]
}

/// The line ends within a cell.
fn lines(b: &[u8]) -> u64 {
    let mut n = 0;
    for (k, &c) in b.iter().enumerate() {
        n += u64::from(c == b'\n' || (c == b'\r' && b.get(k + 1) != Some(&b'\n')));
    }
    n
}
