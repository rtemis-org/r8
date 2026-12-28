//! The memory of a read: the bytes that a read holds at its peak, by part,
//! checked against the setting `memory_limit` by the rule of
//! [`rtemis_r8::memory`] before each allocation that grows with the file.
//!
//! A read is checked at three points, each for what it holds and what it is
//! about to allocate:
//!
//! 1. Before the file is loaded: a delimited file's text, from the file's size,
//!    or the size that a gzip stream decompresses to ([`crate::load_bytes()`]).
//! 2. Before the columns are built, from an upper bound of the rows: a delimited
//!    file's line ends ([`crate::Csv::rows_bound()`]), a Parquet file's rows.
//!    The text, or the most stored cells of a Parquet file that the read holds at
//!    once (`crate::parquet::Parquet::stored_need()`, of the feature `parquet`);
//!    the columns, each at the width of its kind and an inferred one at the widest
//!    ([`INFERRED`]); and the texts of the cells: at most the file's text
//!    ([`crate::Csv::need()`]), and where that is above the limit, the bound of one
//!    pass over the cells ([`crate::Csv::admit()`]); or the exact bytes of a
//!    Parquet file's stored texts, which are added as each column is read.
//! 3. Before the host's vectors are built, with the text freed: the columns
//!    that are read, each freed once its vector is built, and the vectors and
//!    strings of the result in the host's layout ([`Layout`],
//!    [`crate::ColumnsRead::result_need()`]).
//!
//! Each column is reserved once from the bound of the rows by
//! `try_reserve_exact()` ([`rtemis_r8::memory::try_with_capacity()`]), so that
//! its memory is the need that point 2 counts; an allocation that the allocator
//! refuses is the same refusal, naming the part. A need above the limit is the
//! refusal `read_memory` ([`MemoryRefused`]); a need above half of it runs,
//! with R8's message `memory_share` of the largest need of the three
//! ([`ReadMemory::share()`]).

use rtemis_r8::diagnostic::{Object, PairKind, Received, Refusal, Suggestion};
use rtemis_r8::memory::{self as core, MemoryLimit, MemoryRefusal, MemoryShare, Need, Reading};
use rtemis_r8::message::{group_digits, pluralize};
use rtemis_r8::problem::Syntax;

use crate::decode::Encoding;
use crate::read::{ColumnSpec, Kind};

/// The part of the text of a delimited file: its bytes, and the text decoded
/// to UTF-8 where the file is in another encoding.
pub const TEXT: &str = "the text of the file";
/// The part of the stored cells of a Parquet file.
pub const STORED: &str = "the stored cells";
/// The part of the columns that a read builds.
pub const COLUMNS: &str = "the columns";
/// The part of the texts of the cells of the columns of text, and of the
/// original texts that a read keeps.
pub const TEXTS: &str = "the texts of the cells";
/// The part of the host's vectors of the result.
pub const VECTORS: &str = "the vectors of the result";
/// The part of the host's strings of the result.
pub const STRINGS: &str = "the strings of the result";

/// The bytes of a row of a column whose kind the read infers: the 8 of the
/// widest cell, the end of a text or a double, and 4 for the codes of a
/// categorical column, or its integers, that a read builds while it holds them.
pub const INFERRED: u64 = 12;

/// The most bytes of the canonical text of a typed value of a Parquet file
/// ([`crate::Stored::text`]): the 40 characters of a whole decimal of 38
/// digits with its sign.
pub const TYPED_TEXT: u64 = 40;

/// The bytes of the header of R's string, a `CHARSXP`, on a 64-bit build: its
/// `sxpinfo`, its attributes, the two pointers of the garbage collector, its
/// length, and its true length, 8 bytes each (`SEXPREC_ALIGN`, R's
/// `src/include/Defn.h`).
pub const R_STRING_HEADER: u64 = 48;

/// The bytes of R's string of a text of `len` bytes: the header
/// ([`R_STRING_HEADER`]) and the text with its terminating NUL, in the smallest
/// of R's classes of small vectors that holds it, 8, 16, 32, 64, or 128 bytes
/// (`NodeClassSize`, R's `src/main/memory.c`), or in a large vector rounded up
/// to 8 bytes.
pub fn r_string_bytes(len: u64) -> u64 {
    let data = len.saturating_add(1);
    let class = match data {
        0..=8 => 8,
        9..=16 => 16,
        17..=32 => 32,
        33..=64 => 64,
        65..=128 => 128,
        n => n.div_ceil(8).saturating_mul(8),
    };
    R_STRING_HEADER.saturating_add(class)
}

/// The layout of the vectors that a host builds of the columns that a read
/// gives, whose bytes the third check counts ([`crate::ColumnsRead::result_need()`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Layout {
    /// R's vectors: 4 bytes a cell of a logical, an integer, and a factor; 8 of
    /// a double, a date, a date-time, and a civil date-time, each a double; and
    /// a pointer of 8 bytes for each cell of text, to one string of R for each
    /// cell that is not missing ([`r_string_bytes()`]). R holds one copy of
    /// equal strings, so the bound counts a string for each cell where texts
    /// repeat.
    #[default]
    R,
    /// Arrow's arrays, as a host such as Python builds them: 1 byte a cell of a
    /// logical, 4 of an integer, a date, and a factor's code, 8 of a double, a
    /// date-time, and a civil date-time, and an offset of 8 bytes for each cell
    /// of text, with its bytes.
    Arrow,
}

impl Layout {
    /// The bytes of a cell of a vector of the kind `kind`.
    pub fn cell(self, kind: &Kind) -> u64 {
        match (self, kind) {
            (Layout::Arrow, Kind::Logical) => 1,
            (_, Kind::Logical | Kind::Integer | Kind::Factor { .. }) => 4,
            (Layout::Arrow, Kind::Date) => 4,
            _ => 8,
        }
    }

    /// The bytes of the string of a text of `len` bytes, beyond its cell.
    pub fn string(self, len: u64) -> u64 {
        match self {
            Layout::R => r_string_bytes(len),
            Layout::Arrow => len,
        }
    }
}

/// The bytes of a row of the column that a read builds for `spec`: 4 for a
/// logical, an integer, a date, and a factor's code; 8 for a double, a
/// date-time, a civil date-time, and the end of a text; 12 for an open factor,
/// whose codes the read builds while it holds its texts, and for a column whose
/// kind the read infers ([`INFERRED`]).
pub fn row_bytes(spec: &ColumnSpec) -> u64 {
    match &spec.kind {
        Kind::Logical | Kind::Integer | Kind::Date | Kind::Factor { .. } => 4,
        Kind::Double | Kind::DateTime | Kind::Civil | Kind::Text => 8,
        Kind::FactorOpen { .. } | Kind::Infer | Kind::Smart => INFERRED,
    }
}

/// The bytes of the columns that a read of `rows` rows builds for `specs`,
/// with the ends of the original texts of each column that keeps them, 8 bytes
/// a row.
pub fn columns_bytes(specs: &[ColumnSpec], rows: u64) -> u64 {
    specs.iter().fold(0u64, |t, s| {
        let kept = if s.keep_text { 8 } else { 0 };
        t.saturating_add(core::bytes(rows, row_bytes(s) + kept))
    })
}

/// The need of the text of a delimited file of `size` bytes that begins with
/// `head`, before it is loaded: its bytes, and the text decoded to UTF-8,
/// which UTF-8 without a byte-order mark of UTF-16 shares with them. A text of
/// UTF-16 takes its units, `size` bytes, and at most 3 bytes of UTF-8 for each
/// unit of 2; Latin-1 at most 2 bytes for each byte, and Windows 1252 at most 3.
pub fn text_need(size: u64, head: &[u8], encoding: Encoding) -> Need {
    let decoded = match encoding {
        Encoding::Utf8 if head.starts_with(&[0xFF, 0xFE]) || head.starts_with(&[0xFE, 0xFF]) => {
            size.saturating_add(size / 2 * 3)
        }
        Encoding::Utf8 => 0,
        Encoding::Latin1 => size.saturating_mul(2),
        Encoding::Windows1252 => size.saturating_mul(3),
    };
    Need::default().part(TEXT, size.saturating_add(decoded))
}

/// What a read reads: a file, or the texts of a table of the host.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Source {
    /// A file, named as the call gave it.
    File,
    /// A table of the host, such as the data frame of `r8infer()`.
    Table,
}

/// The memory of one read: the setting `memory_limit`, the function and the
/// file or table that its messages name, and the facts of the message
/// `memory_share` of the largest need above half the limit.
#[derive(Debug, Clone)]
pub struct ReadMemory {
    limit: MemoryLimit,
    function: String,
    label: String,
    source: Source,
    share: Option<MemoryShare>,
}

impl ReadMemory {
    /// The memory of a read of `source`, labeled `label` (a file as the call
    /// gave it), by the function `function`, such as `R8::read_table`, under
    /// `limit`.
    pub fn new(limit: MemoryLimit, function: &str, label: &str, source: Source) -> ReadMemory {
        ReadMemory {
            limit,
            function: function.to_string(),
            label: label.to_string(),
            source,
            share: None,
        }
    }

    /// [`ReadMemory::admit()`] of a need stated before the read counts the
    /// rows and the columns, such as the text of a file from its size.
    pub fn admit_unshaped(&mut self, need: &Need) -> Result<(), Box<MemoryRefused>> {
        self.admit_shaped(need, None, core::read)
    }

    /// Admits `need`, the need of a read of at most `rows` rows of `columns`
    /// columns, by the rule of [`rtemis_r8::memory::check()`]; the refusal
    /// `read_memory` above the limit, boxed, as it holds the need by part.
    pub fn admit(
        &mut self,
        need: &Need,
        rows: u64,
        columns: u64,
    ) -> Result<(), Box<MemoryRefused>> {
        self.admit_with(need, rows, columns, core::read)
    }

    /// [`ReadMemory::admit()`], with the machine read by `read` where the
    /// built-in limit reads it.
    pub fn admit_with(
        &mut self,
        need: &Need,
        rows: u64,
        columns: u64,
        read: impl FnOnce() -> Reading,
    ) -> Result<(), Box<MemoryRefused>> {
        self.admit_shaped(need, Some((rows, columns)), read)
    }

    fn admit_shaped(
        &mut self,
        need: &Need,
        shape: Option<(u64, u64)>,
        read: impl FnOnce() -> Reading,
    ) -> Result<(), Box<MemoryRefused>> {
        match core::check_with(&self.function, need, self.limit, read) {
            Ok(Some(share)) => {
                if self
                    .share
                    .as_ref()
                    .is_none_or(|s| s.need.total() < share.need.total())
                {
                    self.share = Some(share);
                }
                Ok(())
            }
            Ok(None) => Ok(()),
            Err(memory) => Err(Box::new(self.refused_of(memory, shape))),
        }
    }

    /// The refusal `read_memory` of `memory`, of a read of at most `rows` rows
    /// of `columns` columns, such as an allocation that the allocator refused.
    pub fn refused(&self, memory: MemoryRefusal, rows: u64, columns: u64) -> MemoryRefused {
        self.refused_of(memory, Some((rows, columns)))
    }

    /// [`ReadMemory::refused()`] before the read counts the rows and the columns.
    pub fn refused_unshaped(&self, memory: MemoryRefusal) -> MemoryRefused {
        self.refused_of(memory, None)
    }

    fn refused_of(&self, memory: MemoryRefusal, shape: Option<(u64, u64)>) -> MemoryRefused {
        MemoryRefused {
            function: self.function.clone(),
            label: self.label.clone(),
            source: self.source,
            memory,
            shape,
        }
    }

    /// The facts of the message `memory_share` of the largest need above half
    /// the limit, of the severity `info` and the kind `cost`
    /// ([`MemoryShare::record()`]); `None` where no need was above it.
    pub fn share(&self) -> Option<&MemoryShare> {
        self.share.as_ref()
    }
}

/// A read whose need of memory the limit refuses, or an allocation of it that
/// the allocator refused: the refusal `read_memory`, of the kind `value`.
///
/// ```text
/// The read of `labs.csv` needs about 2.10 GiB of memory, more than the 1.00 GiB that the setting "memory_limit" admits. [read_memory]
///     Expected: at most 1.00 GiB, the setting "memory_limit"
///     Received: about 2.10 GiB: 1.20 GiB for the columns, ...; the file `labs.csv` of at most 50,000,001 rows and 5 columns
/// ```
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemoryRefused {
    /// The qualified name of the function that reads.
    pub function: String,
    /// The file, as the call gave it, or the table.
    pub label: String,
    /// What the read reads.
    pub source: Source,
    /// The refusal of the memory, with the need by part.
    pub memory: MemoryRefusal,
    /// The bound of the rows and the columns; `None` before the read counts
    /// them.
    pub shape: Option<(u64, u64)>,
}

impl MemoryRefused {
    /// The file or the table, with its rows and columns where the read counts
    /// them: a bound of the rows of a file, the rows of a table.
    fn subject(&self) -> String {
        let (noun, bound) = match self.source {
            Source::File => ("file", "at most "),
            Source::Table => ("table", ""),
        };
        match self.shape {
            None => format!("the {noun} `{}`", self.label),
            Some((rows, columns)) => format!(
                "the {noun} `{}` of {bound}{} {} and {}",
                self.label,
                group_digits(rows),
                if rows == 1 { "row" } else { "rows" },
                pluralize(columns, "column", "columns")
            ),
        }
    }
}

impl Refusal for MemoryRefused {
    fn code(&self) -> String {
        "read_memory".to_string()
    }

    fn kind(&self) -> PairKind {
        PairKind::Value
    }

    fn headline(&self, s: &dyn Syntax) -> String {
        self.memory.headline(
            &format!("The read of `{}`", self.label),
            Some(&self.function),
            s,
        )
    }

    /// The file or the table read, without the bound of a file's rows, which
    /// is no count of them.
    fn detail(&self, _s: &dyn Syntax) -> Option<String> {
        self.memory.detail(|| match self.source {
            Source::File => format!("  It was reading the file `{}`.", self.label),
            Source::Table => format!("  It was reading {}.", self.subject()),
        })
    }

    fn expected(&self, s: &dyn Syntax) -> String {
        self.memory.expected(s)
    }

    fn received(&self, _s: &dyn Syntax) -> Received {
        Received {
            text: Some(format!("{}; {}", self.memory.need_text(), self.subject())),
            ..Received::of(Object::Other)
        }
    }

    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        self.memory.suggestion(s).into_iter().collect()
    }

    fn function(&self) -> Option<String> {
        Some(self.function.clone())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rtemis_r8::diagnostic::Diagnostic;
    use rtemis_r8::problem::RSyntax;

    /// R's string holds its header and its text with the NUL in the smallest
    /// class of small vectors, or rounded up to 8 bytes above 128.
    #[test]
    fn an_r_string_takes_its_header_and_its_class() {
        assert_eq!(r_string_bytes(0), 48 + 8);
        assert_eq!(r_string_bytes(7), 48 + 8);
        assert_eq!(r_string_bytes(8), 48 + 16);
        assert_eq!(r_string_bytes(31), 48 + 32);
        assert_eq!(r_string_bytes(127), 48 + 128);
        assert_eq!(r_string_bytes(128), 48 + 136);
        assert_eq!(Layout::Arrow.string(10), 10);
    }

    /// The cells of each layout: R's dates are doubles, Arrow's 4 bytes.
    #[test]
    fn a_layout_states_the_bytes_of_a_cell() {
        assert_eq!(Layout::R.cell(&Kind::Date), 8);
        assert_eq!(Layout::Arrow.cell(&Kind::Date), 4);
        assert_eq!(Layout::R.cell(&Kind::Logical), 4);
        assert_eq!(Layout::Arrow.cell(&Kind::Logical), 1);
        assert_eq!(Layout::R.cell(&Kind::Text), 8);
        assert_eq!(Layout::R.cell(&Kind::factor(["a"])), 4);
    }

    /// The text of UTF-8 is its bytes; another encoding adds its text decoded.
    #[test]
    fn the_text_of_a_file_counts_its_decoded_text() {
        assert_eq!(text_need(100, b"a,b", Encoding::Utf8).total(), 100);
        assert_eq!(text_need(100, b"\xFF\xFEa", Encoding::Utf8).total(), 350);
        assert_eq!(text_need(100, b"a", Encoding::Latin1).total(), 300);
        assert_eq!(text_need(100, b"a", Encoding::Windows1252).total(), 400);
    }

    /// A need above the limit is `read_memory`, naming the file, the need by
    /// part, and the setting that admits the read.
    #[test]
    fn a_need_above_the_limit_is_refused() {
        let mut m = ReadMemory::new(
            MemoryLimit::Bytes(1000),
            "R8::read_table",
            "a/x.csv",
            Source::File,
        );
        let need = Need::default().part(TEXT, 1500).part(COLUMNS, 600);
        let r = m.admit(&need, 41, 2).unwrap_err();
        let d = Diagnostic::refusal(&*r, &RSyntax);
        assert_eq!(d.code, "read_memory");
        assert_eq!(d.kind, rtemis_r8::diagnostic::Kind::Value);
        assert_eq!(
            d.headline,
            "The read of `a/x.csv` needs about 2.05 KiB of memory, more than the 1000 B that the setting \"memory_limit\" admits."
        );
        assert_eq!(
            d.received.unwrap().text.unwrap(),
            "about 2.05 KiB: 1.46 KiB for the text of the file and 600 B for the columns; the file `a/x.csv` of at most 41 rows and 2 columns"
        );
        assert!(
            d.suggestions[0]
                .text(&RSyntax)
                .starts_with("raise the setting")
        );
        assert_eq!(d.function.as_deref(), Some("R8::read_table"));
    }

    /// A need above half the limit runs, and the read keeps the facts of the
    /// largest such need for its one message; the built-in limit reads the
    /// machine only above the floor.
    #[test]
    fn a_need_above_half_the_limit_keeps_the_largest() {
        let mut m = ReadMemory::new(
            MemoryLimit::Bytes(1000),
            "R8::read_table",
            "x.csv",
            Source::File,
        );
        m.admit(&Need::default().part(TEXT, 100), 1, 1).unwrap();
        assert!(m.share().is_none());
        m.admit(&Need::default().part(TEXT, 700), 1, 1).unwrap();
        m.admit(&Need::default().part(COLUMNS, 600), 1, 1).unwrap();
        let share = m.share().unwrap();
        assert_eq!(share.need.total(), 700);
        let d = share.record(&RSyntax);
        assert_eq!(d.code, "memory_share");
        assert_eq!(
            d.headline,
            "`r8read_table()` allocates about 700 B, 70% of the 1000 B that the setting \"memory_limit\" states."
        );
        let mut m = ReadMemory::new(
            MemoryLimit::Available,
            "R8::read_table",
            "x.csv",
            Source::File,
        );
        let small = Need::default().part(TEXT, 1 << 20);
        m.admit_with(&small, 1, 1, || unreachable!("no reading below the floor"))
            .unwrap();
        let large = Need::default().part(TEXT, 1 << 30);
        let r = m
            .admit_with(&large, 1, 1, || Reading {
                available: Some((1 << 29, core::Origin::Meminfo)),
                total: None,
            })
            .unwrap_err();
        assert!(
            Diagnostic::refusal(&*r, &RSyntax)
                .headline
                .contains("a reading of the machine's current use")
        );
    }

    /// The refusal names a file before the read counts its rows and after it,
    /// or a table of the host, by its rows.
    #[test]
    fn the_refusal_names_the_file_or_the_table() {
        let need = Need::default().part(TEXT, 10);
        let received = |r: &MemoryRefused| {
            Diagnostic::refusal(r, &RSyntax)
                .received
                .and_then(|x| x.text)
                .unwrap_or_default()
        };
        let mut m = ReadMemory::new(
            MemoryLimit::Bytes(1),
            "R8::read_table",
            "~/a.csv",
            Source::File,
        );
        let r = m.admit_unshaped(&need).unwrap_err();
        assert_eq!(
            received(&r),
            "about 10 B: 10 B for the text of the file; the file `~/a.csv`"
        );
        let r = m.admit(&need, 1, 2).unwrap_err();
        assert!(received(&r).ends_with("; the file `~/a.csv` of at most 1 row and 2 columns"));
        let mut m = ReadMemory::new(MemoryLimit::Bytes(1), "R8::infer", "x", Source::Table);
        let r = m.admit(&need, 3, 1).unwrap_err();
        assert!(received(&r).ends_with("; the table `x` of 3 rows and 1 column"));
    }
}
