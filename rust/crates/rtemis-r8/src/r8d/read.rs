//! The read of a `.r8d` file: [`Reader::open`] reads and checks the head,
//! the trailer, and the footer, and [`Reader::build`] walks the description
//! and gives the host each vector's cells ([`Cells`]), which it reads into
//! its own memory once.

use std::fs::File;
use std::io::{self, Read, Seek, SeekFrom};
use std::path::{Path, PathBuf};

use super::write::{Plain, check_levels, try_seen};
use super::{
    Buffer, Contents, Form, HEAD, MAGIC, R8dError, STAGE, Slot, Step, TRAILER, column_place,
    decode_footer, footer_error, place_of, read_up_to, unwrap_option,
};
use crate::access::MISSING_CODE;
use crate::ir::FieldType;
use crate::memory::{MemoryRefusal, try_reserve_text, try_with_capacity, try_zeros};
use crate::metadata::ColumnKind;
use crate::record::{Crc32c, FORMAT, R};

/// A source of a file's bytes.
pub(crate) trait ReadSeek: Read + Seek {}

impl<T: Read + Seek> ReadSeek for T {}

/// The bytes that a short read of a file takes at once ([`Ahead`]).
const AHEAD: usize = 1 << 15;

/// A file read ahead: a read of fewer than 32,768 bytes takes that many from
/// the file, and the reads after it that lie within them take none, so that
/// the short vectors of many small values, which lie one after the other, are
/// not two system calls each. A longer read goes to the file.
struct Ahead {
    file: File,
    /// The position of the next read.
    at: u64,
    /// The bytes read ahead, and where in the file they begin.
    bytes: Vec<u8>,
    from: u64,
}

impl Ahead {
    fn new(file: File) -> Ahead {
        Ahead {
            file,
            at: 0,
            bytes: Vec::new(),
            from: 0,
        }
    }

    /// The bytes read ahead from the position of the next read; none where it
    /// lies outside them.
    fn held(&self) -> &[u8] {
        (self.at.checked_sub(self.from))
            .and_then(|k| self.bytes.get(usize::try_from(k).ok()?..))
            .unwrap_or_default()
    }
}

impl Read for Ahead {
    fn read(&mut self, out: &mut [u8]) -> io::Result<usize> {
        if self.held().is_empty() {
            self.file.seek(SeekFrom::Start(self.at))?;
            if out.len() >= AHEAD {
                let n = self.file.read(out)?;
                self.at += n as u64;
                return Ok(n);
            }
            self.bytes.clear();
            self.from = self.at;
            (&mut self.file)
                .take(AHEAD as u64)
                .read_to_end(&mut self.bytes)?;
        }
        let held = self.held();
        let n = held.len().min(out.len());
        out[..n].copy_from_slice(&held[..n]);
        self.at += n as u64;
        Ok(n)
    }
}

impl Seek for Ahead {
    fn seek(&mut self, to: SeekFrom) -> io::Result<u64> {
        self.at = match to {
            SeekFrom::Start(at) => at,
            SeekFrom::End(_) => self.file.seek(to)?,
            SeekFrom::Current(by) => {
                (self.at.checked_add_signed(by)).ok_or(io::ErrorKind::InvalidInput)?
            }
        };
        Ok(self.at)
    }
}

/// A reader of a `.r8d` file: [`Reader::open`] reads and checks its footer,
/// [`Reader::build`] builds the value, and [`Reader::column`] gives the cells
/// of a column of a value of a table type.
pub struct Reader<S: Read + Seek> {
    source: S,
    contents: Contents,
    stage: Vec<u8>,
    folder: Option<PathBuf>,
}

impl<S: Read + Seek> Reader<S> {
    /// Opens the file that `source` holds: checks the head and the trailer,
    /// decodes the footer, and walks the description by its type, checking
    /// each node and each buffer's length against the declarations
    /// (`decode_footer()`). The cells are read as the host asks for
    /// them, each buffer checked against its CRC-32C.
    pub fn open(mut source: S) -> Result<Reader<S>, R8dError> {
        let size = source.seek(SeekFrom::End(0))?;
        source.seek(SeekFrom::Start(0))?;
        let mut head = [0u8; HEAD as usize];
        let got = read_up_to(&mut source, &mut head)?;
        let head = &head[..got];
        let others: [(&[u8], &'static str); 4] = [
            (&crate::record::MAGIC, "a declaration record"),
            (
                &crate::record::TABLE_MAGIC,
                "the record of a table's metadata",
            ),
            (
                &crate::record::COLUMN_TYPES_MAGIC,
                "the record of a table's column types",
            ),
            (&super::DESCRIPTOR_MAGIC, "an R8 descriptor"),
        ];
        for (magic, what) in others {
            if head.starts_with(magic) {
                return Err(R8dError::Record(what));
            }
        }
        if !head.starts_with(&MAGIC) {
            return Err(if MAGIC.starts_with(head) && !head.is_empty() {
                R8dError::Truncated
            } else {
                R8dError::Magic
            });
        }
        if head.len() < HEAD as usize {
            return Err(R8dError::Truncated);
        }
        let layout = u32::from_le_bytes(head[8..12].try_into().expect("4 bytes"));
        let format = u32::from_le_bytes(head[12..16].try_into().expect("4 bytes"));
        if layout != super::LAYOUT || format != FORMAT {
            return Err(R8dError::Version(layout, format));
        }
        if size < HEAD + TRAILER {
            return Err(R8dError::Truncated);
        }
        source.seek(SeekFrom::Start(size - TRAILER))?;
        let mut trailer = [0u8; TRAILER as usize];
        source.read_exact(&mut trailer)?;
        if trailer[12..] != MAGIC {
            return Err(R8dError::Truncated);
        }
        let footer_len = u64::from_le_bytes(trailer[..8].try_into().expect("8 bytes"));
        let footer_crc = u32::from_le_bytes(trailer[8..12].try_into().expect("4 bytes"));
        let Some(footer_at) = (size - TRAILER)
            .checked_sub(footer_len)
            .filter(|&at| at >= HEAD)
        else {
            return Err(R8dError::Truncated);
        };
        source.seek(SeekFrom::Start(footer_at))?;
        let mut bytes = try_zeros(footer_len as usize, "the footer of the file")?;
        source.read_exact(&mut bytes)?;
        if crate::record::crc32c(&bytes) != footer_crc {
            return Err(R8dError::Checksum(None));
        }
        let contents = decode_footer(&bytes, footer_at)?;
        Ok(Reader {
            source,
            contents,
            stage: Vec::new(),
            folder: None,
        })
    }

    /// The decoded and checked footer.
    pub fn contents(&self) -> &Contents {
        &self.contents
    }

    /// The cells of column `k` of the value's table, which the host reads
    /// once. Panics where the value is not of a table type or has no column
    /// `k`.
    pub fn column(&mut self, k: usize) -> Cells<'_> {
        let table = self
            .contents
            .table
            .as_ref()
            .expect("the value of a table type");
        let c = &table.columns[k];
        Cells {
            ty: &c.ty,
            form: c.form,
            buffer: c.buffer,
            len: table.rows as usize,
            zone_prefix: c.zone,
            scalar: false,
            place: Place::Column(&c.name),
            source: Source::Buffer {
                src: &mut self.source,
                stage: &mut self.stage,
                slot: self.contents.slots[c.slot],
            },
        }
    }

    /// Builds the value that the file holds with `b`, walking the
    /// description by its type ([`super::Build`]).
    pub fn build<B: super::Build>(&mut self, b: &mut B) -> Result<B::Value, R8dError> {
        let folder = self.folder.as_deref();
        super::walk::build(&self.contents, &mut self.source, &mut self.stage, folder, b)
    }

    /// Sets the absolute path of the folder of the `.r8d` file, from which a relative path
    /// of a file or a directory counts ([`super::write_beside()`]). Without it, such a value
    /// has no path. [`open_file()`] sets it.
    pub fn set_folder(&mut self, folder: &Path) {
        self.folder = Some(folder.to_path_buf());
    }
}

/// Opens the `.r8d` file at `path` ([`Reader::open`]).
pub fn open_file(path: &Path) -> Result<Reader<impl Read + Seek + use<>>, R8dError> {
    if !path.is_file() {
        return Err(R8dError::NotFile(path.is_dir()));
    }
    let mut reader = Reader::open(Ahead::new(File::open(path)?))?;
    if let Some(folder) = std::path::absolute(path)?.parent() {
        reader.set_folder(folder);
    }
    Ok(reader)
}

/// Where a vector of a file lies, as a refusal names it.
#[derive(Clone, Copy)]
pub(crate) enum Place<'c> {
    /// A column of the value's table.
    Column(&'c str),
    /// A column of the table at a path.
    TableColumn(&'c str, &'c [Step<'c>]),
    /// The value at a path.
    At(&'c [Step<'c>]),
}

/// The refusal of the cell at position `at`, from 0, of the cells at `place`.
fn cell_error(place: Place<'_>, at: usize, why: String) -> R8dError {
    R8dError::Cell(super::Cell {
        code: "r8d_cells",
        part: match place {
            Place::Column(_) | Place::TableColumn(..) => "row",
            Place::At(_) => "element",
        },
        at: at as u64,
        place: place.text(),
        why,
    })
}

impl Place<'_> {
    pub(crate) fn text(self) -> String {
        match self {
            Place::Column(name) => column_place(&[], name),
            Place::TableColumn(name, path) => column_place(path, name),
            Place::At(path) => place_of(path),
        }
    }
}

/// Where the cells of a vector are.
pub(crate) enum Source<'c> {
    /// A buffer of the file.
    Buffer {
        src: &'c mut dyn ReadSeek,
        stage: &'c mut Vec<u8>,
        slot: Slot,
    },
    /// The cell of a scalar in the description, and the zone of an open
    /// date-time.
    Cell {
        bytes: &'c [u8],
        zone: Option<&'c str>,
    },
    /// A scalar text in the description.
    Text(&'c str),
    /// Nothing: the walk that checks the description at [`Reader::open`].
    None,
}

/// The cells of one vector of a file, a buffer or a scalar's cell in the
/// description, which the host reads into its own memory once, through the
/// method of its buffer ([`Cells::buffer`]).
pub struct Cells<'c> {
    pub(crate) ty: &'c FieldType,
    pub(crate) form: Form,
    pub(crate) buffer: Buffer,
    pub(crate) len: usize,
    pub(crate) zone_prefix: bool,
    pub(crate) scalar: bool,
    pub(crate) place: Place<'c>,
    pub(crate) source: Source<'c>,
}

/// A buffer being read: what remains of it and its running CRC-32C.
struct Pass<'r> {
    source: &'r mut dyn ReadSeek,
    stage: &'r mut Vec<u8>,
    left: u64,
    crc: Crc32c,
}

impl Pass<'_> {
    /// The next `n` bytes, in memory of their own: the prefix of a buffer, whose
    /// length follows from the texts that it holds.
    fn prefix(&mut self, n: usize) -> Result<Vec<u8>, R8dError> {
        if n as u64 > self.left {
            return Err(R8dError::Truncated);
        }
        let mut bytes = try_zeros(n, TEXTS)?;
        self.source.read_exact(&mut bytes)?;
        self.crc.update(&bytes);
        self.left -= n as u64;
        Ok(bytes)
    }

    /// The next `n` bytes, at most [`STAGE`], in the stage.
    fn take(&mut self, n: usize) -> Result<&[u8], R8dError> {
        if n as u64 > self.left {
            return Err(R8dError::Truncated);
        }
        self.stage.resize(n, 0);
        self.source.read_exact(&mut self.stage[..n])?;
        self.crc.update(&self.stage[..n]);
        self.left -= n as u64;
        Ok(&self.stage[..n])
    }

    /// Reads plain cells into `out`, a stage at a time, each stage a step of
    /// [`crate::progress`].
    fn plain<T: Plain>(&mut self, out: &mut [T]) -> Result<(), R8dError> {
        self.plain_with(out, |_, _| ())
    }

    /// [`Pass::plain`], which calls `each` with the position of the first cell of each
    /// stage and its cells, while the processor's cache holds them.
    fn plain_with<T: Plain>(
        &mut self,
        out: &mut [T],
        mut each: impl FnMut(usize, &[T]),
    ) -> Result<(), R8dError> {
        let step = STAGE / T::WIDTH;
        for (k, chunk) in out.chunks_mut(step).enumerate() {
            crate::progress::tick_block();
            let bytes = self.take(chunk.len() * T::WIDTH)?;
            T::get_le(bytes, chunk);
            each(k * step, chunk);
        }
        Ok(())
    }

    /// Reads the cells into `out`, each of `N` bytes converted by `f`, which
    /// may refuse a cell by its position; a stage at a time, each stage a
    /// step of [`crate::progress`].
    fn cells<T, const N: usize>(
        &mut self,
        out: &mut [T],
        mut f: impl FnMut(usize, [u8; N]) -> Result<T, String>,
        place: Place<'_>,
    ) -> Result<(), R8dError> {
        let step = (STAGE / N).max(1);
        let mut start = 0;
        while start < out.len() {
            crate::progress::tick_block();
            let end = (start + step).min(out.len());
            let bytes = self.take((end - start) * N)?;
            for (k, b) in bytes.as_chunks::<N>().0.iter().enumerate() {
                out[start + k] =
                    f(start + k, *b).map_err(|why| cell_error(place, start + k, why))?;
            }
            start = end;
        }
        Ok(())
    }

    /// Checks that the buffer is read whole and matches its CRC-32C.
    fn finish(self, crc: u32, place: Place<'_>) -> Result<(), R8dError> {
        if self.left != 0 {
            return Err(R8dError::Cells(
                place.text(),
                format!("holds {} bytes after its cells", self.left),
            ));
        }
        if self.crc.finish() != crc {
            return Err(R8dError::Checksum(Some(place.text())));
        }
        Ok(())
    }
}

/// The part of a read that a refusal of memory names: the texts of a buffer.
const TEXTS: &str = "the texts of the file";

/// A copy of `s`, whose memory the allocator may refuse.
fn try_text(s: &str) -> Result<String, MemoryRefusal> {
    let mut text = String::new();
    try_reserve_text(&mut text, s.len(), TEXTS)?;
    text.push_str(s);
    Ok(text)
}

/// The texts of a dictionary, which stay in `bytes`, the prefix of a buffer;
/// `bad` gives the error of a form that is broken.
fn read_dictionary(bytes: &[u8], bad: impl Fn(String) -> R8dError) -> Result<Vec<&str>, R8dError> {
    let mut r = R { b: bytes, depth: 0 };
    let undecoded = |e| bad(format!("holds a dictionary that does not decode: {e}"));
    let n = r.len(1).map_err(undecoded)?;
    let mut entries = try_with_capacity(n, TEXTS)?;
    for _ in 0..n {
        entries.push(r.str().map_err(undecoded)?);
    }
    if !r.b.is_empty() {
        return Err(bad(
            "holds bytes between its dictionary and its codes".to_string()
        ));
    }
    Ok(entries)
}

/// The text of `s` as a cell of `place` holds it: a text without NUL.
fn no_nul(s: &str, what: &str) -> Result<(), String> {
    if s.contains('\0') {
        Err(format!("holds {what} with the character NUL"))
    } else {
        Ok(())
    }
}

impl<'c> Cells<'c> {
    /// The number of cells.
    pub fn len(&self) -> usize {
        self.len
    }

    /// Whether the vector has no cells.
    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    /// The vector's form: its kind, and the form of a date or a date-time.
    pub fn form(&self) -> Form {
        self.form
    }

    /// The type of the cells, without its option: a factor's levels and
    /// a date-time's zone are in it.
    pub fn ty(&self) -> &'c FieldType {
        unwrap_option(self.ty)
    }

    /// How the file holds the cells, which decides the method that reads
    /// them.
    pub fn buffer(&self) -> Buffer {
        self.buffer
    }

    /// Whether the cells are the one cell of a value of a scalar type, which
    /// the description holds.
    pub fn scalar(&self) -> bool {
        self.scalar
    }

    /// The place of the vector, as a refusal names it: `` column `id` ``,
    /// or `` the value at `/fits/0` ``.
    pub fn place(&self) -> String {
        self.place.text()
    }

    fn assert(&self, expect: &[Buffer], out: usize) {
        assert!(
            expect.contains(&self.buffer),
            "{} has a buffer of {:?}",
            self.place.text(),
            self.buffer
        );
        assert_eq!(out, self.len, "one cell for each element");
    }

    /// A pass over the buffer, after its prefix, the prefix's bytes, and its
    /// CRC-32C.
    fn pass(
        src: &'c mut dyn ReadSeek,
        stage: &'c mut Vec<u8>,
        slot: Slot,
        cells: u64,
    ) -> Result<(Pass<'c>, Vec<u8>, u32), R8dError> {
        src.seek(SeekFrom::Start(slot.offset))?;
        let mut pass = Pass {
            source: src,
            stage,
            left: slot.len,
            crc: Crc32c::new(),
        };
        let prefix = pass.prefix((slot.len - cells) as usize)?;
        Ok((pass, prefix, slot.crc))
    }

    /// Reads the cells of [`Buffer::Logical`] into `out`, each `None` for a
    /// missing cell, mapped by `f`.
    pub fn logicals<T: Clone>(
        self,
        out: &mut [T],
        f: impl Fn(Option<bool>) -> T,
    ) -> Result<(), R8dError> {
        self.assert(&[Buffer::Logical], out.len());
        // A look-up, whose time does not depend on the order of the cells: a
        // `match` may compile to a branch for each value, which a processor
        // predicts wrongly in a column of mixed values.
        let values = [f(Some(false)), f(Some(true)), f(None)];
        let each = |[b]: [u8; 1]| {
            let value = values.get(usize::from(b)).cloned();
            value.ok_or_else(|| format!("holds the byte {b} as a logical"))
        };
        self.converted(out, each).map(|_| ())
    }

    /// Reads the cells of [`Buffer::Int32`] into `out`: integers, positions
    /// from 0, each checked from 0 to [`crate::access::MAX_POSITION`], dates,
    /// or date-times held as `i32`, the codes of a fixed factor, each checked
    /// within its levels, or the row indices or offsets of a sparse matrix.
    /// Returns the zone of an open date-time, `""` for an unset one.
    pub fn i32s(self, out: &mut [i32]) -> Result<Option<String>, R8dError> {
        self.assert(&[Buffer::Int32], out.len());
        let levels = match self.ty() {
            FieldType::Factor { levels, .. } => Some(levels.len()),
            _ => None,
        };
        let positions = matches!(self.ty(), FieldType::Position);
        let (place, form, zone_prefix) = (self.place, self.form, self.zone_prefix);
        let zone = match self.source {
            Source::Buffer { src, stage, slot } => {
                let (mut pass, prefix, crc) = Self::pass(src, stage, slot, 4 * out.len() as u64)?;
                pass.plain(out)?;
                pass.finish(crc, place)?;
                prefix_zone(zone_prefix, form, place, &prefix)?
            }
            Source::Cell { bytes, zone } => {
                out[0] = i32::from_le_bytes(bytes[..4].try_into().expect("4 bytes"));
                zone.map(str::to_string)
            }
            Source::Text(_) | Source::None => return Err(not_read_error(place)),
        };
        if let Some(n) = levels
            && let Some(row) = out
                .iter()
                .position(|&c| c != MISSING_CODE && !(1..=n as i64).contains(&i64::from(c)))
        {
            return Err(cell_error(
                place,
                row,
                format!("holds the code {}, outside its {n} levels", out[row]),
            ));
        }
        if positions
            && let Some(row) = out.iter().position(|&p| {
                p != MISSING_CODE && !(0..=crate::access::MAX_POSITION).contains(&i64::from(p))
            })
        {
            return Err(cell_error(
                place,
                row,
                format!(
                    "holds the position {}, outside 0 to {}",
                    out[row],
                    crate::access::MAX_POSITION
                ),
            ));
        }
        Ok(zone)
    }

    /// Reads the cells of a vector of positions into `out` in the convention
    /// of a host that counts from `base`: [`Cells::i32s`], then `base` added
    /// to each present cell.
    pub fn positions(self, out: &mut [i32], base: i32) -> Result<(), R8dError> {
        self.i32s(out)?;
        if base != 0 {
            for p in out.iter_mut().filter(|p| **p != MISSING_CODE) {
                *p += base;
            }
        }
        Ok(())
    }

    /// Reads the cells of [`Buffer::Float64`] into `out`, bit for bit:
    /// doubles, or dates or date-times held as doubles, whose `NaN` other than the
    /// missing cell is refused at its position. Returns the zone of an open
    /// date-time, `""` for an unset one.
    pub fn f64s(self, out: &mut [f64]) -> Result<Option<String>, R8dError> {
        self.assert(&[Buffer::Float64], out.len());
        let (place, form, zone_prefix) = (self.place, self.form, self.zone_prefix);
        let is_time = matches!(form.kind, ColumnKind::Date | ColumnKind::DateTime);
        // The first cell that is `NaN` and not `NA`, refused after the checksum.
        let mut refused = None;
        let mut find_nan = |start: usize, cells: &[f64]| {
            // One pass without a branch, which the cells without `NaN` and `NA` end at.
            if is_time && refused.is_none() && cells.iter().fold(false, |any, x| any | x.is_nan()) {
                let nan = |x: &f64| x.is_nan() && !crate::access::is_na_real(*x);
                refused = cells.iter().position(nan).map(|i| start + i);
            }
        };
        let zone = match self.source {
            Source::Buffer { src, stage, slot } => {
                let (mut pass, prefix, crc) = Self::pass(src, stage, slot, 8 * out.len() as u64)?;
                pass.plain_with(out, &mut find_nan)?;
                pass.finish(crc, place)?;
                prefix_zone(zone_prefix, form, place, &prefix)
            }
            Source::Cell { bytes, zone } => {
                out[0] =
                    f64::from_bits(u64::from_le_bytes(bytes[..8].try_into().expect("8 bytes")));
                find_nan(0, &out[..1]);
                Ok(zone.map(str::to_string))
            }
            Source::Text(_) | Source::None => Err(not_read_error(place)),
        }?;
        if let Some(at) = refused {
            let why = "holds NaN, which is no date and no missing cell of a file";
            return Err(cell_error(place, at, why.to_string()));
        }
        Ok(zone)
    }

    /// Reads the cells of a vector of dates into `out`, each its days since
    /// 1970-01-01, or `i32::MIN` for a missing one, from either buffer of a
    /// date. A double that is no whole number of days, or is beyond an `i32`, is
    /// refused at its position.
    pub fn days(self, out: &mut [i32]) -> Result<(), R8dError> {
        if self.buffer == Buffer::Int32 {
            return self.i32s(out).map(|_| ());
        }
        self.assert(&[Buffer::Float64], out.len());
        let each = |b: [u8; 8]| {
            let x = f64::from_le_bytes(b);
            // The cast saturates, and gives 0 for a NaN.
            let day = x as i32;
            match f64::from(day) == x && day != MISSING_CODE {
                true => Ok(day),
                false if crate::access::is_na_real(x) => Ok(MISSING_CODE),
                false => Err(format!("holds {x}, which is not a whole number of days")),
            }
        };
        self.converted(out, each).map(|_| ())
    }

    /// Reads the cells of a vector of date-times into `out`, each its
    /// microseconds since 1970-01-01 UTC, or `i64::MIN` for a missing one, from
    /// either buffer of a date-time, whose cells are seconds. Returns the zone of
    /// an open date-time, `""` for an unset one. A double that is no whole number
    /// of microseconds, or is beyond the range of a date-time, is refused at its
    /// position.
    pub fn micros(self, out: &mut [i64]) -> Result<Option<String>, R8dError> {
        self.assert(&[Buffer::Int32, Buffer::Float64], out.len());
        if self.buffer == Buffer::Int32 {
            return self.converted(out, |b: [u8; 4]| {
                Ok(match i32::from_le_bytes(b) {
                    MISSING_CODE => i64::MIN,
                    s => i64::from(s) * 1_000_000,
                })
            });
        }
        self.converted(out, |b: [u8; 8]| {
            let s = f64::from_le_bytes(b);
            match crate::access::micros_of_seconds(s) {
                Some(m) if m.abs() <= crate::access::POSIXCT_MICROS => Ok(m),
                _ if crate::access::is_na_real(s) => Ok(i64::MIN),
                _ => Err(format!(
                    "holds {s} seconds, which is not a whole number of microseconds within the range of a date-time"
                )),
            }
        })
    }

    /// Reads the cells into `out`, each of `N` bytes converted by `each`, which
    /// may refuse a cell. Returns the zone of an open date-time.
    fn converted<T, const N: usize>(
        self,
        out: &mut [T],
        each: impl Fn([u8; N]) -> Result<T, String>,
    ) -> Result<Option<String>, R8dError> {
        let (place, form, zone_prefix) = (self.place, self.form, self.zone_prefix);
        match self.source {
            Source::Buffer { src, stage, slot } => {
                let bytes = (N * out.len()) as u64;
                let (mut pass, prefix, crc) = Self::pass(src, stage, slot, bytes)?;
                pass.cells(out, |_, b| each(b), place)?;
                pass.finish(crc, place)?;
                prefix_zone(zone_prefix, form, place, &prefix)
            }
            Source::Cell { bytes, zone } => {
                let cell = bytes[..N].try_into().expect("the bytes of a cell");
                out[0] = each(cell).map_err(|why| R8dError::Cells(place.text(), why))?;
                Ok(zone.map(str::to_string))
            }
            Source::Text(_) | Source::None => Err(not_read_error(place)),
        }
    }

    /// Reads the cells of [`Buffer::Int64`] into `out`: civil date-times,
    /// each `None` for a missing cell or its microseconds, within the range
    /// of a date-time, mapped by `f`.
    pub fn i64s<T>(self, out: &mut [T], f: impl Fn(Option<i64>) -> T) -> Result<(), R8dError> {
        self.assert(&[Buffer::Int64], out.len());
        let each = |b: [u8; 8]| match i64::from_le_bytes(b) {
            i64::MIN => Ok(f(None)),
            m if m.abs() <= crate::access::POSIXCT_MICROS => Ok(f(Some(m))),
            m => Err(format!(
                "holds {m} microseconds, beyond the range of a civil date-time"
            )),
        };
        self.converted(out, each).map(|_| ())
    }

    /// Reads the cells of [`Buffer::Texts`] or [`Buffer::Levels`]: returns
    /// the dictionary and writes the code of each cell into `codes`, from 1,
    /// `i32::MIN` for a missing one. The dictionary of texts is checked to be
    /// in the order of first use with each entry used once; that of an open
    /// factor to hold at least one level, each once. No entry holds NUL. A
    /// scalar text is a dictionary of itself and the code 1.
    pub fn dictionary(self, codes: &mut [i32]) -> Result<Vec<String>, R8dError> {
        self.dictionary_into(codes, |_, texts| {
            let mut out = try_with_capacity(texts.len(), TEXTS)?;
            for t in texts {
                out.push(try_text(t)?);
            }
            Ok(out)
        })
    }

    /// What `make` gives of the codes and the texts that [`Cells::dictionary()`]
    /// reads, once both are checked. The texts stay in the bytes of the file, and
    /// `make` alone copies them.
    pub(crate) fn dictionary_into<C: AsMut<[i32]>, T, E: From<R8dError>>(
        self,
        mut into: C,
        make: impl FnOnce(C, &[&str]) -> Result<T, E>,
    ) -> Result<T, E> {
        let codes = into.as_mut();
        self.assert(&[Buffer::Texts, Buffer::Levels], codes.len());
        let texts = self.buffer == Buffer::Texts;
        let place = self.place;
        let (src, stage, slot) = match self.source {
            Source::Buffer { src, stage, slot } => (src, stage, slot),
            Source::Text(s) => {
                codes[0] = 1;
                return make(into, &[s]);
            }
            Source::Cell { .. } | Source::None => return Err(not_read_error(place).into()),
        };
        let (mut pass, prefix, crc) = Self::pass(src, stage, slot, 4 * codes.len() as u64)?;
        let bad = |why: String| R8dError::Cells(place.text(), why);
        let entries = read_dictionary(&prefix, bad)?;
        let n = entries.len() as i64;
        if texts {
            let mut seen = try_seen(entries.len()).map_err(R8dError::from)?;
            for e in &entries {
                no_nul(e, "a string").map_err(bad)?;
                if !seen.insert(*e) {
                    return Err(bad(format!("holds the text `{e}` twice in its dictionary")).into());
                }
            }
        } else {
            check_levels(&entries, bad)?;
        }
        let mut next = 1i64;
        pass.cells(
            codes,
            |_, b: [u8; 4]| {
                let c = i32::from_le_bytes(b);
                if c == MISSING_CODE {
                    return Ok(c);
                }
                if !(1..=n).contains(&i64::from(c)) {
                    return Err(format!("holds the code {c}, outside its dictionary of {n}"));
                }
                if texts && i64::from(c) > next {
                    return Err(format!(
                        "holds the code {c}, before the code {next}: its dictionary is not in the order of first use"
                    ));
                }
                if i64::from(c) == next {
                    next += 1;
                }
                Ok(c)
            },
            place,
        )?;
        if texts && next != n + 1 {
            return Err(bad(format!(
                "holds {n} texts in its dictionary, of which its cells use {}",
                next - 1
            ))
            .into());
        }
        pass.finish(crc, place)?;
        make(into, &entries)
    }

    /// Reads the bytes of a raw vector, of [`Buffer::Bytes`], into `out`.
    pub fn bytes(self, out: &mut [u8]) -> Result<(), R8dError> {
        self.assert(&[Buffer::Bytes], out.len());
        let place = self.place;
        match self.source {
            Source::Buffer { src, stage, slot } => {
                let (mut pass, _, crc) = Self::pass(src, stage, slot, out.len() as u64)?;
                pass.plain(out)?;
                pass.finish(crc, place)
            }
            _ => Err(not_read_error(place)),
        }
    }

    /// The names of [`Buffer::Names`], in order: the keys of a map or the
    /// names of a dimension, each without NUL.
    pub fn names(self) -> Result<Vec<String>, R8dError> {
        assert_eq!(self.buffer, Buffer::Names, "a buffer of names");
        let place = self.place;
        let n = self.len;
        let (src, stage, slot) = match self.source {
            Source::Buffer { src, stage, slot } => (src, stage, slot),
            _ => return Err(not_read_error(place)),
        };
        let (pass, bytes, crc) = Self::pass(src, stage, slot, 0)?;
        pass.finish(crc, place)?;
        let bad = |why: String| R8dError::Cells(place.text(), why);
        let mut r = R {
            b: &bytes,
            depth: 0,
        };
        let mut out = try_with_capacity(n, TEXTS)?;
        for _ in 0..n {
            let s = r
                .str()
                .map_err(|e| bad(format!("holds names that do not decode: {e}")))?;
            no_nul(s, "a name").map_err(bad)?;
            out.push(try_text(s)?);
        }
        if !r.b.is_empty() {
            return Err(bad(format!("holds bytes after its {n} names")));
        }
        Ok(out)
    }
}

/// The zone of an open date-time in `prefix`, `""` for an unset one, where
/// the buffer's prefix holds one (`zone_prefix`); `None` otherwise.
fn prefix_zone(
    zone_prefix: bool,
    form: Form,
    place: Place<'_>,
    prefix: &[u8],
) -> Result<Option<String>, R8dError> {
    if !zone_prefix {
        return Ok(None);
    }
    let mut r = R {
        b: prefix,
        depth: 0,
    };
    let bad = |why: String| R8dError::Cells(place.text(), why);
    let zone = r
        .str()
        .map_err(|e| bad(format!("holds a zone that does not decode: {e}")))?;
    if !r.b.is_empty() {
        return Err(bad("holds bytes between its zone and its cells".to_string()));
    }
    if zone.is_empty() {
        return Ok(Some(String::new()));
    }
    if form.zone_unstated {
        return Err(bad(format!(
            "states that its vector states no zone, and holds the zone {}",
            crate::problem::neutral_string(zone)
        )));
    }
    // An open date-time holds a zone that the bundled IANA database names.
    if !crate::zone::is_known(zone) {
        return Err(R8dError::Zone(place.text(), zone.to_string()));
    }
    Ok(Some(zone.to_string()))
}

/// The error of cells that the walk at [`Reader::open`] gives, which no host
/// reads.
fn not_read_error(place: Place<'_>) -> R8dError {
    footer_error(format!(
        "{} is read through another method of its buffer",
        place.text()
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Reads of every length at every place give the file's bytes: short ones
    /// one after the other, across the end of the bytes read ahead, back,
    /// beyond the file's end, and long ones between them.
    #[test]
    fn a_file_read_ahead_gives_its_bytes() {
        let path = std::env::temp_dir().join(format!("r8_ahead_{}", std::process::id()));
        let bytes: Vec<u8> = (0..AHEAD * 3 + 5).map(|i| (i % 251) as u8).collect();
        std::fs::write(&path, &bytes).unwrap();
        let mut f = Ahead::new(File::open(&path).unwrap());
        let places = [
            0,
            16,
            32,
            AHEAD - 3,
            AHEAD + 20,
            7,
            2 * AHEAD,
            bytes.len() - 4,
        ];
        for (at, n) in places
            .into_iter()
            .flat_map(|at| [(at, 4), (at, AHEAD), (at + 1, 9)])
        {
            f.seek(SeekFrom::Start(at as u64)).unwrap();
            let mut out = Vec::new();
            (&mut f).take(n as u64).read_to_end(&mut out).unwrap();
            assert_eq!(out, bytes[at..bytes.len().min(at + n)], "{n} bytes at {at}");
        }
        assert_eq!(f.seek(SeekFrom::End(-2)).unwrap(), bytes.len() as u64 - 2);
        assert_eq!(
            f.seek(SeekFrom::Current(1)).unwrap(),
            bytes.len() as u64 - 1
        );
        assert_eq!(f.read(&mut [0; 8]).unwrap(), 1);
        assert_eq!(f.read(&mut [0; 8]).unwrap(), 0);
        std::fs::remove_file(&path).unwrap();
    }

    /// The cells `x` of a column `at` of the kind `kind`, held in `buffer`, as
    /// `read` reads them.
    fn read_column<const N: usize, T>(
        kind: ColumnKind,
        buffer: Buffer,
        x: &[[u8; N]],
        read: impl FnOnce(Cells<'_>) -> Result<T, R8dError>,
    ) -> Result<T, R8dError> {
        let mut crc = Crc32c::new();
        crc.update(x.as_flattened());
        read_column_of(kind, buffer, x, crc.finish(), read)
    }

    /// [`read_column`] of a file whose checksum of the column is `crc`.
    fn read_column_of<const N: usize, T>(
        kind: ColumnKind,
        buffer: Buffer,
        x: &[[u8; N]],
        crc: u32,
        read: impl FnOnce(Cells<'_>) -> Result<T, R8dError>,
    ) -> Result<T, R8dError> {
        let bytes = x.as_flattened();
        read(Cells {
            ty: &kind.default_type().unwrap(),
            form: Form {
                integers: buffer == Buffer::Int32,
                ..Form::of(kind)
            },
            buffer,
            len: x.len(),
            zone_prefix: false,
            scalar: false,
            place: Place::Column("at"),
            source: Source::Buffer {
                src: &mut io::Cursor::new(bytes),
                stage: &mut Vec::new(),
                slot: Slot {
                    offset: 0,
                    len: bytes.len() as u64,
                    crc,
                },
            },
        })
    }

    /// A `NaN` of a date or a date-time that another writer put in a file is refused at
    /// its first row, also past the first stage, and a file that does not match its
    /// checksum is refused as damaged before any cell of it.
    #[test]
    fn a_nan_of_a_date_is_refused_after_the_checksum() {
        let at = STAGE / 8 + 5;
        let mut x = vec![1.0f64; 3 * STAGE / 8];
        x[2] = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
        x[at] = f64::NAN;
        x[at + STAGE / 8] = f64::NAN;
        let cells: Vec<_> = x.iter().map(|x| x.to_le_bytes()).collect();
        let mut out = vec![0.0; x.len()];
        for kind in [ColumnKind::Date, ColumnKind::DateTime] {
            match read_column(kind, Buffer::Float64, &cells, |c| c.f64s(&mut out)) {
                Err(R8dError::Cell(c)) => assert_eq!((c.code, c.at), ("r8d_cells", at as u64)),
                other => panic!("{other:?}"),
            }
            let damaged = read_column_of(kind, Buffer::Float64, &cells, 0, |c| c.f64s(&mut out));
            assert!(
                matches!(damaged, Err(R8dError::Checksum(Some(_)))),
                "{damaged:?}"
            );
        }
        // A double holds a `NaN`.
        let read = read_column(ColumnKind::Double, Buffer::Float64, &cells, |c| {
            c.f64s(&mut out)
        });
        assert_eq!(read, Ok(None));
        assert!(out[at].is_nan());
    }

    /// Dates and date-times read as days and microseconds from either buffer, and
    /// a double that has no whole form is refused at its row, never rounded.
    #[test]
    fn dates_read_as_whole_days_and_microseconds() {
        use ColumnKind::{Date, DateTime};
        let na = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
        let days = |x: &[f64]| {
            let mut out = vec![0; x.len()];
            let cells: Vec<_> = x.iter().map(|x| x.to_le_bytes()).collect();
            read_column(Date, Buffer::Float64, &cells, |c| c.days(&mut out)).map(|()| out)
        };
        let micros = |x: &[f64]| {
            let mut out = vec![0; x.len()];
            let cells: Vec<_> = x.iter().map(|x| x.to_le_bytes()).collect();
            read_column(DateTime, Buffer::Float64, &cells, |c| c.micros(&mut out)).map(|_| out)
        };
        assert_eq!(days(&[-1.0, na, 18_000.0]), Ok(vec![-1, i32::MIN, 18_000]));
        let got = micros(&[-0.000_001, na, 1.5, 1_700_000_000.123_456]);
        assert_eq!(
            got,
            Ok(vec![-1, i64::MIN, 1_500_000, 1_700_000_000_123_456])
        );
        let row = |refused: R8dError| match refused {
            R8dError::Cell(c) => (c.code, c.at, c.place),
            other => panic!("{other:?}"),
        };
        let refused = ("r8d_cells", 1, "column `at`".to_string());
        for x in [0.5, f64::NAN, f64::INFINITY, -2_147_483_648.0, 1e10] {
            assert_eq!(row(days(&[0.0, x]).unwrap_err()), refused, "{x}");
        }
        for x in [0.000_000_5, f64::NAN, f64::INFINITY, 4.6e9] {
            assert_eq!(row(micros(&[0.0, x]).unwrap_err()), refused, "{x}");
        }
        // Read as they are held, a `NaN` other than the missing cell is refused too.
        for kind in [Date, DateTime] {
            let mut out = [0.0; 3];
            let mut read = |x: f64| {
                let cells = [0.5, na, x].map(f64::to_le_bytes);
                read_column(kind, Buffer::Float64, &cells, |c| c.f64s(&mut out)).map(|_| ())
            };
            assert_eq!(read(1.0), Ok(()));
            assert_eq!(row(read(f64::NAN).unwrap_err()).1, 2);
        }
        let held = [7i32, i32::MIN].map(i32::to_le_bytes);
        let mut out = [0; 2];
        read_column(Date, Buffer::Int32, &held, |c| c.days(&mut out)).unwrap();
        assert_eq!(out, [7, i32::MIN]);
        let mut out = [0; 2];
        read_column(DateTime, Buffer::Int32, &held, |c| c.micros(&mut out)).unwrap();
        assert_eq!(out, [7_000_000, i64::MIN]);
    }
}
