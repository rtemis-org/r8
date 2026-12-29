//! A column from buffers in Arrow's layout, which another program or a page holds.

use std::collections::HashSet;
use std::ops::Range;
use std::sync::Arc;

use crate::abi::NA_DOUBLE_BITS;
use crate::access::is_na_real;
use crate::diagnostic::{Object, PairKind, Received, Refusal, Suggestion};
use crate::memory::MemoryRefusal;
use crate::message::group_digits;
use crate::metadata::ColumnKind;
use crate::problem::Syntax;
use crate::table::join::MAX_ROWS;
use crate::table::owned::{ColumnBuilder, Error, OwnedColumn, TableError, TextBuilder, Worded};
use crate::zone::{database_text, is_known};

/// The part of a call's memory that the cells take, which a refusal names.
const PART: &str = "the columns";

/// The buffers of a column in Arrow's layout, or of a chunk of its rows, of which
/// [`OwnedColumn::from_arrow_buffers()`] makes a column. The buffers of a chunk without a
/// row are not read, and can be empty.
#[derive(Debug, Clone)]
pub struct GivenBuffers<'a> {
    /// The number of cells.
    pub rows: usize,
    /// The cells.
    pub values: GivenValues<'a>,
    /// Arrow's validity bitmap: the bit `i % 8` of the byte `i / 8`, from the lowest, is 1
    /// where the cell `i` holds a value; `None` where every cell does.
    pub validity: Option<&'a [u8]>,
    /// The number of cells before the column's first in each buffer, the offsets of texts and
    /// the bits of the bitmap among them, as Arrow states it for a slice of an array.
    pub offset: usize,
}

/// The values of [`GivenBuffers`], one variant for each kind of column and each layout of
/// it. What stands in the place of a missing cell is not read.
#[derive(Debug, Clone)]
pub enum GivenValues<'a> {
    /// `bool`: a bit for each cell, in the order of the validity bitmap.
    Logical(&'a [u8]),
    /// A byte of 0 or 1 for each cell, as an array of a browser or of NumPy holds them.
    LogicalBytes(&'a [u8]),
    /// `int32`.
    Integer(&'a [i32]),
    /// `float64`. A `NaN` of a cell that is not missing stays a `NaN`.
    Double(&'a [f64]),
    /// `utf8`: the text of the cell `i` is `bytes[offsets[i]..offsets[i + 1]]`, in UTF-8.
    Character {
        /// One offset more than the cells.
        offsets: &'a [i32],
        /// The bytes that the offsets index.
        bytes: &'a [u8],
    },
    /// `large_utf8`: `utf8` with offsets of 64 bits.
    LargeCharacter {
        /// One offset more than the cells.
        offsets: &'a [i64],
        /// The bytes that the offsets index.
        bytes: &'a [u8],
    },
    /// `date32`: the days since 1970-01-01.
    Date(&'a [i32]),
    /// `timestamp[us, tz]`: the microseconds since 1970-01-01T00:00:00Z.
    DateTime {
        /// The microseconds.
        cells: &'a [i64],
        /// The zone in which a host shows them, `None` for an unset one.
        zone: Option<&'a str>,
    },
    /// `timestamp[us]`: the microseconds since the civil reading 1970-01-01 00:00:00.
    CivilDatetime(&'a [i64]),
    /// `dictionary<int32, utf8>`.
    Factor {
        /// The place of each cell's level in `levels`, from 0.
        codes: &'a [i32],
        /// The levels, in order.
        levels: &'a [&'a str],
        /// Whether the factor is ordered.
        ordered: bool,
    },
}

/// Why buffers make no column: the fault of the column `column`.
#[derive(Debug, Clone, PartialEq, Eq)]
struct BuffersRefusal {
    column: String,
    fault: Fault,
}

/// A fault of buffers. A `row` counts from 0.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Fault {
    /// More rows than a table has.
    Rows(usize),
    /// A fault of the code that gives the buffers: `part` must do what `expected` states,
    /// not `given`.
    Layout {
        part: &'static str,
        expected: String,
        given: String,
    },
    /// The byte of a logical is neither 0 nor 1.
    Logical { row: usize, byte: u8 },
    /// The code of a cell is the place of no level.
    Code {
        row: usize,
        code: i32,
        levels: usize,
    },
    /// The level at a place from 0 repeats an earlier one.
    Level(usize),
    /// The level at a place from 0 holds U+0000.
    LevelNul(usize),
    /// The bytes of a cell's text are not UTF-8.
    Utf8(usize),
    /// A cell with a value holds the number that r8 keeps for a missing one.
    Mark { row: usize, mark: i64 },
    /// The zone is no name of the database.
    Zone(String),
}

impl BuffersRefusal {
    /// The refused part, what it must be, and what was given.
    fn parts(&self, s: &dyn Syntax) -> (String, String, String) {
        let column = s.name(&self.column);
        let number = |i: usize| group_digits(i as u64 + s.base());
        let count = |n: usize| group_digits(n as u64);
        let row = |i: usize| format!("Row {} of the column {column}", number(i));
        match &self.fault {
            Fault::Rows(n) => (
                format!("The column {column}"),
                format!("have at most {} rows", group_digits(MAX_ROWS)),
                count(*n),
            ),
            Fault::Layout {
                part,
                expected,
                given,
            } => (
                format!("The {part} of the column {column}"),
                expected.clone(),
                given.clone(),
            ),
            Fault::Logical { row: i, byte } => (
                format!("Row {} of the logical column {column}", number(*i)),
                "hold 0 or 1".to_string(),
                byte.to_string(),
            ),
            Fault::Code {
                row: i,
                code,
                levels: 0,
            } => (
                row(*i),
                "be missing, since the column has no level".to_string(),
                format!("the code {code}"),
            ),
            Fault::Code {
                row: i,
                code,
                levels,
            } => (
                row(*i),
                format!("hold the code of a level, from 0 to {}", count(levels - 1)),
                code.to_string(),
            ),
            Fault::Level(i) => (
                format!("Each level of the column {column}"),
                "be stated once".to_string(),
                format!("again as level {}", number(*i)),
            ),
            Fault::LevelNul(i) => (
                format!("Level {} of the column {column}", number(*i)),
                "be a string that r8 can store".to_string(),
                "one with the invisible character U+0000".to_string(),
            ),
            Fault::Utf8(i) => (
                row(*i),
                "hold a string in UTF-8".to_string(),
                "bytes of another encoding".to_string(),
            ),
            Fault::Mark { row: i, mark } => (
                row(*i),
                format!("hold a number above {}", grouped(*mark)),
                "that number, which r8 keeps for a missing value".to_string(),
            ),
            Fault::Zone(zone) => (
                format!("The time zone of the column {column}"),
                format!(
                    "be a name of {}, such as {}",
                    database_text(),
                    s.string("Europe/Athens")
                ),
                s.string(zone),
            ),
        }
    }
}

/// A negative number, its digits in groups of three.
fn grouped(x: i64) -> String {
    format!("-{}", group_digits(x.unsigned_abs()))
}

impl Refusal for BuffersRefusal {
    fn code(&self) -> String {
        "column_buffers".to_string()
    }

    fn kind(&self) -> PairKind {
        PairKind::Argument
    }

    fn headline(&self, s: &dyn Syntax) -> String {
        let (subject, expected, given) = self.parts(s);
        format!("{subject} must {expected}, not {given}.")
    }

    fn expected(&self, s: &dyn Syntax) -> String {
        let expected = self.parts(s).1;
        // "hold 3 cells" -> "3 cells"
        match expected.split_once(' ') {
            Some(("hold" | "be" | "have", what)) => what.to_string(),
            _ => expected,
        }
    }

    fn received(&self, s: &dyn Syntax) -> Received {
        Received {
            text: Some(self.parts(s).2),
            ..Received::of(Object::Other)
        }
    }

    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        Vec::from_iter(match &self.fault {
            Fault::Mark { .. } => Some(Suggestion::words(
                "mark the row as missing where it has no value",
            )),
            _ => None,
        })
    }
}

/// A fault of the buffers, or the refusal of the memory of the column, before its cells or
/// once they are whole.
enum Stopped {
    Fault(Fault),
    Column(Error),
    Memory(MemoryRefusal),
}

impl From<Fault> for Stopped {
    fn from(fault: Fault) -> Stopped {
        Stopped::Fault(fault)
    }
}

impl From<MemoryRefusal> for Stopped {
    fn from(refused: MemoryRefusal) -> Stopped {
        Stopped::Memory(refused)
    }
}

/// The cells of a chunk in its buffers, and the rows of the chunks before it.
struct Cells<'a> {
    at: Range<usize>,
    validity: Option<&'a [u8]>,
    before: usize,
}

fn is_set(bits: &[u8], i: usize) -> bool {
    bits[i / 8] >> (i % 8) & 1 == 1
}

/// The fault of the buffer `part`, which holds `held` items where the rows need `needed`.
fn too_short(part: &'static str, items: &str, needed: usize, held: usize) -> Fault {
    let count = |n: usize| group_digits(n as u64);
    Fault::Layout {
        part,
        expected: format!("hold {} {items}", count(needed)),
        given: count(held),
    }
}

/// The fault of the chunks of a column, which must do what `expected` states.
fn chunks_fault(expected: &str, given: &str) -> Stopped {
    Stopped::Fault(Fault::Layout {
        part: "chunks",
        expected: expected.to_string(),
        given: given.to_string(),
    })
}

/// The refusal of the bits `of`, the buffer `part`, which have no room for `cells` cells.
fn has_bits(of: &[u8], part: &'static str, cells: usize) -> Result<(), Fault> {
    let needed = cells.div_ceil(8);
    match of.len() < needed {
        true => Err(too_short(part, "bytes", needed, of.len())),
        false => Ok(()),
    }
}

impl Cells<'_> {
    /// Whether the cell `i` of the chunk holds a value.
    fn holds(&self, i: usize) -> bool {
        self.validity
            .is_none_or(|bits| is_set(bits, self.at.start + i))
    }

    /// The items of the buffer `of` that the cells take, `more` beside one for each.
    fn part<'a, T>(
        &self,
        of: &'a [T],
        more: usize,
        part: &'static str,
        items: &'static str,
    ) -> Result<&'a [T], Fault> {
        of.get(self.at.start..self.at.end + more)
            .ok_or_else(|| too_short(part, items, self.at.end + more, of.len()))
    }

    /// Adds the cells of `of` to `to`, `missing` in the place of a missing one, which no
    /// other cell holds.
    fn numbers<T: Copy + PartialEq + Into<i64>>(
        &self,
        of: &[T],
        missing: T,
        to: &mut Vec<T>,
    ) -> Result<(), Fault> {
        let of = self.part(of, 0, "values", "numbers")?;
        if of.iter().fold(false, |any, x| any | (*x == missing)) {
            let marked = |(i, x): (usize, &T)| *x == missing && self.holds(i);
            if let Some(i) = of.iter().enumerate().position(marked) {
                return Err(Fault::Mark {
                    row: self.before + i,
                    mark: missing.into(),
                });
            }
        }
        match self.validity {
            None => to.extend_from_slice(of),
            Some(_) => {
                let cell = |(i, &x)| if self.holds(i) { x } else { missing };
                to.extend(of.iter().enumerate().map(cell));
            }
        }
        Ok(())
    }

    /// Adds the cells of doubles to `to`.
    fn doubles(&self, of: &[f64], to: &mut Vec<f64>) -> Result<(), Fault> {
        let cell = |(i, &x)| match self.holds(i) {
            false => f64::from_bits(NA_DOUBLE_BITS),
            true if is_na_real(x) => f64::NAN,
            true => x,
        };
        to.extend(
            self.part(of, 0, "values", "numbers")?
                .iter()
                .enumerate()
                .map(cell),
        );
        Ok(())
    }

    /// Adds the cells of logicals to `to`, `byte` the byte at a place of the buffer.
    fn logicals(&self, byte: impl Fn(usize) -> u8, to: &mut Vec<i32>) -> Result<(), Fault> {
        for i in 0..self.at.len() {
            to.push(match (self.holds(i), byte(self.at.start + i)) {
                (false, _) => i32::MIN,
                (true, byte @ (0 | 1)) => i32::from(byte),
                (true, byte) => {
                    let row = self.before + i;
                    return Err(Fault::Logical { row, byte });
                }
            });
        }
        Ok(())
    }

    /// Adds the texts of `bytes` between `offsets` to `to`.
    fn texts<O: Copy + Into<i64>>(
        &self,
        offsets: &[O],
        bytes: &[u8],
        to: &mut TextBuilder,
    ) -> Result<(), Fault> {
        let offsets = self.part(offsets, 1, "offsets", "numbers")?;
        for (i, w) in offsets.windows(2).enumerate() {
            if !self.holds(i) {
                to.push_missing();
                continue;
            }
            let row = self.before + i;
            let (from, end) = (w[0].into(), w[1].into());
            let range = usize::try_from(from).ok().zip(usize::try_from(end).ok());
            let text = range.and_then(|(from, end)| bytes.get(from..end));
            let text = text.ok_or_else(|| {
                let bytes = group_digits(bytes.len() as u64);
                Fault::Layout {
                    part: "offsets",
                    expected: format!("rise from 0 to at most {bytes}, the bytes of its texts"),
                    given: format!("hold {from} and then {end}"),
                }
            })?;
            to.push(std::str::from_utf8(text).map_err(|_| Fault::Utf8(row))?);
        }
        Ok(())
    }

    /// Adds the codes of a factor of `levels` levels, from 0, to `to`, from 1.
    fn codes(&self, of: &[i32], levels: usize, to: &mut Vec<i32>) -> Result<(), Fault> {
        let of = self.part(of, 0, "codes", "numbers")?;
        for (i, &code) in of.iter().enumerate() {
            to.push(match self.holds(i) {
                false => i32::MIN,
                true if usize::try_from(code).is_ok_and(|c| c < levels) => code + 1,
                true => {
                    let row = self.before + i;
                    return Err(Fault::Code { row, code, levels });
                }
            });
        }
        Ok(())
    }
}

/// The levels of a factor, each once and without U+0000.
fn checked_levels(levels: &[&str]) -> Result<Arc<[Box<str>]>, Fault> {
    let mut seen = HashSet::with_capacity(levels.len());
    if let Some(i) = levels.iter().position(|l| !seen.insert(l)) {
        return Err(Fault::Level(i));
    }
    if let Some(i) = levels.iter().position(|l| l.contains('\0')) {
        return Err(Fault::LevelNul(i));
    }
    Ok(levels.iter().map(|&l| l.into()).collect())
}

impl GivenValues<'_> {
    fn kind(&self) -> ColumnKind {
        match self {
            GivenValues::Logical(_) | GivenValues::LogicalBytes(_) => ColumnKind::Logical,
            GivenValues::Integer(_) => ColumnKind::Integer,
            GivenValues::Double(_) => ColumnKind::Double,
            GivenValues::Character { .. } | GivenValues::LargeCharacter { .. } => {
                ColumnKind::Character
            }
            GivenValues::Date(_) => ColumnKind::Date,
            GivenValues::DateTime { .. } => ColumnKind::DateTime,
            GivenValues::CivilDatetime(_) => ColumnKind::CivilDatetime,
            GivenValues::Factor { ordered, .. } => ColumnKind::Factor { ordered: *ordered },
        }
    }
}

/// The column of the rows of `chunks`, in order.
fn column(chunks: &[GivenBuffers]) -> Result<OwnedColumn, Stopped> {
    let first = chunks
        .first()
        .ok_or_else(|| chunks_fault("be at least one", "none"))?;
    let kind = first.values.kind();
    let mut kinds = chunks.iter().map(|c| c.values.kind());
    if let Some(other) = kinds.find(|k| *k != kind) {
        let given = format!("{} and {}", kind.noun(), other.noun());
        return Err(chunks_fault("be of one kind", &given));
    }
    let rows = chunks
        .iter()
        .fold(0, |n: usize, c| n.saturating_add(c.rows));
    if rows as u64 > MAX_ROWS {
        return Err(Fault::Rows(rows).into());
    }
    // A chunk without a row, as a stream can begin with, may state no zone and no level.
    let model = chunks.iter().find(|c| c.rows > 0).unwrap_or(first);
    let mut made = ColumnBuilder::with_capacity(kind, rows, PART)?;
    match (&mut made, &model.values) {
        (ColumnBuilder::DateTime { zone, .. }, GivenValues::DateTime { zone: held, .. }) => {
            if let Some(held) = held.filter(|z| !is_known(z)) {
                return Err(Fault::Zone(held.to_string()).into());
            }
            *zone = held.map(Arc::from);
        }
        (ColumnBuilder::Factor { levels, .. }, GivenValues::Factor { levels: held, .. }) => {
            *levels = checked_levels(held)?;
        }
        _ => {}
    }
    let mut before = 0;
    for given in chunks.iter().filter(|c| c.rows > 0) {
        let at = given.offset..given.offset.saturating_add(given.rows);
        given
            .validity
            .map_or(Ok(()), |v| has_bits(v, "validity bits", at.end))?;
        let cells = Cells {
            at,
            validity: given.validity,
            before,
        };
        match (&mut made, &given.values) {
            (ColumnBuilder::Logical(to), GivenValues::Logical(x)) => {
                has_bits(x, "values", cells.at.end)?;
                cells.logicals(|i| u8::from(is_set(x, i)), to)?;
            }
            (ColumnBuilder::Logical(to), GivenValues::LogicalBytes(x)) => {
                cells.part(x, 0, "values", "bytes")?;
                cells.logicals(|i| x[i], to)?;
            }
            (ColumnBuilder::Integer(to), GivenValues::Integer(x))
            | (ColumnBuilder::Date(to), GivenValues::Date(x)) => cells.numbers(x, i32::MIN, to)?,
            (ColumnBuilder::Double(to), GivenValues::Double(x)) => cells.doubles(x, to)?,
            (ColumnBuilder::CivilDatetime(to), GivenValues::CivilDatetime(x)) => {
                cells.numbers(x, i64::MIN, to)?;
            }
            (
                ColumnBuilder::DateTime { cells: to, zone },
                GivenValues::DateTime {
                    cells: x,
                    zone: held,
                },
            ) => {
                if zone.as_deref() != *held {
                    return Err(chunks_fault("have one time zone", "several"));
                }
                cells.numbers(x, i64::MIN, to)?;
            }
            (ColumnBuilder::Character(to), GivenValues::Character { offsets, bytes }) => {
                cells.texts(offsets, bytes, to)?;
            }
            (ColumnBuilder::Character(to), GivenValues::LargeCharacter { offsets, bytes }) => {
                cells.texts(offsets, bytes, to)?;
            }
            (
                ColumnBuilder::Factor {
                    codes: to, levels, ..
                },
                GivenValues::Factor {
                    codes,
                    levels: held,
                    ..
                },
            ) => {
                if !levels.iter().map(|l| &**l).eq(held.iter().copied()) {
                    return Err(chunks_fault("have one list of levels", "several"));
                }
                cells.codes(codes, levels.len(), to)?;
            }
            _ => unreachable!("a chunk of the kind of the first"),
        }
        before += given.rows;
    }
    made.finish().map_err(Stopped::Column)
}

impl OwnedColumn {
    /// `(name, chunks) -> column`: the column of the cells that buffers in the layout of
    /// Apache Arrow hold, one chunk of rows after another, the inverse of
    /// [`OwnedColumn::arrow_buffers()`]. The buffers are read during the call and copied
    /// once.
    ///
    /// The refusals (`column_buffers`), which name the column `name`, and the first row at
    /// fault, counted over all chunks, where a cell is refused: no chunk, or chunks of
    /// several kinds, zones, or lists of levels; more rows than a table has; a buffer
    /// without room for the rows; a logical that is neither 0 nor 1; a code without a
    /// level, and a level that repeats or holds U+0000; the offsets of a text that fall or
    /// leave the bytes, and a text that is not UTF-8; a cell with a value that holds the
    /// number that the core keeps for a missing one, `i32::MIN` or `i64::MIN`; and a zone
    /// that the bundled IANA database does not name. The refusal of the memory of the
    /// column comes beside them. The limits of a date and the character U+0000 in a text
    /// are checked where a table takes the column.
    ///
    /// ```
    /// use rtemis_r8::table::owned::{GivenBuffers, GivenValues, OwnedColumn};
    ///
    /// let crp = GivenBuffers {
    ///     values: GivenValues::Double(&[1.5, 0.0, 3.25]),
    ///     validity: Some(&[0b101]),
    ///     rows: 3,
    ///     offset: 0,
    /// };
    /// let crp = OwnedColumn::from_arrow_buffers("crp", &[crp])?;
    /// assert_eq!(crp.arrow_buffers()?.missing, 1);
    /// # Ok::<(), rtemis_r8::Error>(())
    /// ```
    pub fn from_arrow_buffers(name: &str, chunks: &[GivenBuffers]) -> Result<OwnedColumn, Error> {
        column(chunks).map_err(|why| match why {
            Stopped::Column(refused) => refused,
            Stopped::Memory(refused) => refused.into(),
            Stopped::Fault(fault) => TableError::Worded(Worded::refusal(BuffersRefusal {
                column: name.to_string(),
                fault,
            }))
            .into(),
        })
    }
}
