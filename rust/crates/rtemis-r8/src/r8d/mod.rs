//! The R8 data file, `.r8d`: a value of a table type, its declarations, its
//! metadata, and its cells, which any host writes and reads back exactly.
//!
//! A file is a head, the cell buffers, a footer, and a trailer:
//!
//! - The head, 16 bytes: the magic bytes [`MAGIC`], `\x89R8D\r\n\x1a\n`; the
//!   version of the layout, [`LAYOUT`], a `u32`; and the record codec's
//!   [`crate::record::FORMAT`], a `u32`, which versions the encoding of the
//!   declarations and the metadata in the footer. Every fixed-width integer
//!   of the file is little-endian.
//! - One buffer for each column, in the order of the columns, adjacent. A
//!   buffer is a prefix, then a cell for each row ([`Buffer`]). A cell's
//!   missingness is in the cell: a logical is a byte, 0, 1, or 2 for a missing
//!   one; a whole number is an `i32`, `i32::MIN` for a missing one; a double is
//!   the bits of the host's double, R's `NA_real_` (`0x7FF00000000007A2`) for a
//!   missing one; a civil date-time is an `i64` of microseconds, `i64::MIN` for
//!   a missing one. A date or a date-time is stored as the host's vector
//!   stores it, a double or an `i32` of days or seconds, recorded in the
//!   column's form. A column of text and a factor of `type_factor_open()` hold
//!   a dictionary in the prefix, the number of entries and each entry's length
//!   and UTF-8 bytes, and a code for each row, from 1, `i32::MIN` for a missing
//!   one; the dictionary of text is in the order of first use with every entry
//!   used, and that of an open factor holds its levels in order, unused ones
//!   included. A factor of `type_factor()` holds its codes alone, its levels in
//!   its type. A date-time of `type_posixct_open()` holds its zone in the
//!   prefix, empty where it is unset.
//! - The footer, in the record codec's primitives: the value's qualified type
//!   name; the declarations that the value was made under, a sequence of
//!   types, each with its namespace, in the order of their qualified names
//!   ([`crate::canonical::declaration_types`]); the number of rows; each
//!   column's name and form ([`Form`]); the table's metadata
//!   ([`TableMetadata`], as [`crate::record::encode_table_metadata`] writes its
//!   payload); and each buffer's length and CRC-32C, a `u32`.
//! - The trailer, 20 bytes: the footer's length, a `u64`; its CRC-32C, a `u32`;
//!   and the magic bytes again.
//!
//! One value has one encoding: the read refuses every form that another value
//! or another encoding of the same value would take, so a file read and
//! written again is byte-equal ([`Reader::open`]). The file holds no version
//! of its writer.
//!
//! spec: R8/r8d#layout

use std::borrow::Cow;
use std::collections::{HashMap, HashSet};
use std::fmt;
use std::fs::{self, File};
use std::io::{self, Read, Seek, SeekFrom, Write};
use std::path::{Path, PathBuf};

use crate::access::{Access, Form as HostForm, HostZone, MISSING_CODE, Storage, column_type};
use crate::ir::{FieldType, TableDef, TypeDef};
use crate::metadata::{ColumnKind, TableMetadata};
use crate::name::QualifiedName;
use crate::record::{Crc32c, FORMAT, R, W};
use crate::rules::{DocumentSet, TypeLookup};

/// The magic bytes that open and close a `.r8d` file.
pub const MAGIC: [u8; 8] = *b"\x89R8D\r\n\x1a\n";

/// The version of the layout that this crate writes and reads.
pub const LAYOUT: u32 = 1;

/// The bytes of the head.
const HEAD: u64 = 16;

/// The bytes of the trailer.
const TRAILER: u64 = 20;

/// The bytes of cells that a read or a write converts at a step.
const STAGE: usize = 1 << 18;

/// R's `NA_real_`, the bits of a missing double.
const NA_REAL: u64 = crate::abi::NA_DOUBLE_BITS;

/// Why a `.r8d` file could not be written or read.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum R8dError {
    /// The file system refused a read or a write.
    Io(String),
    /// The path names no file: nothing, or a directory.
    NotFile,
    /// The bytes do not begin with [`MAGIC`].
    Magic,
    /// The bytes are a record of the record codec, which this names: a
    /// declaration record, the record of a table's metadata, or the record of
    /// a table's column types.
    Record(&'static str),
    /// The file has another version of the layout or of the record codec's
    /// format: (layout, format).
    Version(u32, u32),
    /// The file ends before its trailer, or its trailer states a footer that
    /// the file does not hold.
    Truncated,
    /// A CRC-32C does not match: the footer's, or the buffer of the column
    /// named.
    Checksum(Option<String>),
    /// The footer breaks a rule of its form, stated.
    Footer(String),
    /// The buffer of a column breaks a rule of its form: the column and the
    /// rule.
    Cells(String, String),
    /// The value cannot be written: the code and the reason.
    Value(&'static str, String),
}

impl R8dError {
    /// The stable code of the refusal.
    pub fn code(&self) -> &'static str {
        match self {
            R8dError::Io(_) => "r8d_io",
            R8dError::NotFile => "r8d_not_file",
            R8dError::Magic => "r8d_magic",
            R8dError::Record(_) => "r8d_record",
            R8dError::Version(..) => "r8d_version",
            R8dError::Truncated => "r8d_truncated",
            R8dError::Checksum(_) => "r8d_checksum",
            R8dError::Footer(_) => "r8d_footer",
            R8dError::Cells(..) => "r8d_cells",
            R8dError::Value(code, _) => code,
        }
    }

    /// The sentence of the refusal, whose subject is `file`, the file as the
    /// host names it, such as `` `visits.r8d` ``.
    pub fn text(&self, file: &str) -> String {
        match self {
            R8dError::Io(e) => format!("{file} cannot be read or written: {e}."),
            R8dError::NotFile => format!("{file} is not a file."),
            R8dError::Magic => format!(
                "{file} is not an R8 data file: it does not begin with the magic bytes of `.r8d`."
            ),
            R8dError::Record(what) => format!("{file} is {what}, not an R8 data file."),
            R8dError::Version(layout, format) => format!(
                "{file} has layout {layout} and record format {format}; rtemis-r8 {} reads layout {LAYOUT} and record format {FORMAT}.",
                env!("CARGO_PKG_VERSION")
            ),
            R8dError::Truncated => format!(
                "{file} is truncated: it ends before its trailer, or before the footer that its trailer states."
            ),
            R8dError::Checksum(None) => {
                format!("{file} is damaged: its footer does not match its checksum.")
            }
            R8dError::Checksum(Some(c)) => {
                format!("{file} is damaged: the cells of column `{c}` do not match their checksum.")
            }
            R8dError::Footer(why) => format!("{file} is damaged: {why}."),
            R8dError::Cells(c, why) => format!("{file} is damaged: column `{c}` {why}."),
            R8dError::Value(_, why) => format!("The value is not written to {file}: {why}."),
        }
    }
}

impl fmt::Display for R8dError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.text("the file"))
    }
}

impl std::error::Error for R8dError {}

impl From<io::Error> for R8dError {
    fn from(e: io::Error) -> Self {
        if e.kind() == io::ErrorKind::UnexpectedEof {
            R8dError::Truncated
        } else {
            R8dError::Io(e.to_string())
        }
    }
}

impl From<crate::record::RecordError> for R8dError {
    fn from(e: crate::record::RecordError) -> Self {
        R8dError::Footer(format!("the footer does not decode: {e}"))
    }
}

/// A column's form in the footer: its kind, and what the host's vector holds
/// that the column's type does not state. One byte: bits 0 to 2 the kind
/// (logical 0, integer 1, double 2, text 3, date 4, date-time 5, civil
/// date-time 6, factor 7), bit 3 an ordered factor, bit 4 a date or a
/// date-time of `i32` cells, and bit 5 a date-time of an unset zone whose
/// vector states no zone, as an R `POSIXct` without `tzone`, where another
/// states an empty one (`tzone = ""`). A bit outside its kind is refused.
/// spec: R8/r8d#layout
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Form {
    /// The kind of the column's cells.
    pub kind: ColumnKind,
    /// A date or a date-time held as `i32`.
    pub integers: bool,
    /// A date-time of an unset zone whose vector states no zone.
    pub zone_unstated: bool,
}

impl Form {
    /// The form of a column of `kind` held as doubles, or as `i32` for whole
    /// numbers, which states an empty zone where its zone is unset.
    pub fn of(kind: ColumnKind) -> Form {
        Form {
            kind,
            integers: false,
            zone_unstated: false,
        }
    }

    fn byte(self) -> u8 {
        let (k, ordered) = match self.kind {
            ColumnKind::Logical => (0, false),
            ColumnKind::Integer => (1, false),
            ColumnKind::Double => (2, false),
            ColumnKind::Character => (3, false),
            ColumnKind::Date => (4, false),
            ColumnKind::DateTime => (5, false),
            ColumnKind::CivilDatetime => (6, false),
            ColumnKind::Factor { ordered } => (7, ordered),
        };
        k | u8::from(ordered) << 3
            | u8::from(self.integers) << 4
            | u8::from(self.zone_unstated) << 5
    }

    fn of_byte(b: u8) -> Option<Form> {
        let ordered = b & 0x08 != 0;
        let integers = b & 0x10 != 0;
        let zone_unstated = b & 0x20 != 0;
        let kind = match b & 0x07 {
            0 => ColumnKind::Logical,
            1 => ColumnKind::Integer,
            2 => ColumnKind::Double,
            3 => ColumnKind::Character,
            4 => ColumnKind::Date,
            5 => ColumnKind::DateTime,
            6 => ColumnKind::CivilDatetime,
            _ => ColumnKind::Factor { ordered },
        };
        let admitted = b & 0xc0 == 0
            && (!ordered || matches!(kind, ColumnKind::Factor { .. }))
            && (!integers || matches!(kind, ColumnKind::Date | ColumnKind::DateTime))
            && (!zone_unstated || kind == ColumnKind::DateTime);
        admitted.then_some(Form {
            kind,
            integers,
            zone_unstated,
        })
    }
}

/// How a column's buffer holds its cells.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Buffer {
    /// A byte for each logical: 0, 1, or 2 for a missing one.
    Logical,
    /// An `i32` for each cell: an integer, a date or a date-time held as
    /// `i32`, or a code of a fixed factor.
    Int32,
    /// A double for each cell: a double, or a date or a date-time held as
    /// doubles.
    Float64,
    /// An `i64` of microseconds for each civil date-time.
    Int64,
    /// A dictionary of texts in the order of first use, then a code for each
    /// cell.
    Texts,
    /// A dictionary of an open factor's levels, then a code for each cell.
    Levels,
}

impl Buffer {
    /// The buffer of a column of the form `form` and the type `ty`, and
    /// whether its prefix holds a zone.
    fn of(form: Form, ty: &FieldType) -> (Buffer, bool) {
        let inner = match ty {
            FieldType::Option { inner } => inner,
            other => other,
        };
        match form.kind {
            ColumnKind::Logical => (Buffer::Logical, false),
            ColumnKind::Integer => (Buffer::Int32, false),
            ColumnKind::Double => (Buffer::Float64, false),
            ColumnKind::Character => (Buffer::Texts, false),
            ColumnKind::Date | ColumnKind::DateTime => {
                let zone = matches!(inner, FieldType::PosixctOpen { .. });
                (
                    if form.integers {
                        Buffer::Int32
                    } else {
                        Buffer::Float64
                    },
                    zone,
                )
            }
            ColumnKind::CivilDatetime => (Buffer::Int64, false),
            ColumnKind::Factor { .. } => match inner {
                FieldType::FactorOpen { .. } => (Buffer::Levels, false),
                _ => (Buffer::Int32, false),
            },
        }
    }

    /// The bytes of one cell.
    fn width(self) -> u64 {
        match self {
            Buffer::Logical => 1,
            Buffer::Int32 | Buffer::Texts | Buffer::Levels => 4,
            Buffer::Float64 | Buffer::Int64 => 8,
        }
    }

    /// Whether the buffer begins with a dictionary.
    fn dictionary(self) -> bool {
        matches!(self, Buffer::Texts | Buffer::Levels)
    }
}

/// The footer of a `.r8d` file of a table: what [`Writer::finish`] writes
/// after the buffers.
#[derive(Debug, Clone)]
pub struct Footer {
    /// The value's type.
    pub type_name: QualifiedName,
    /// The declarations that the value was made under, in the order of their
    /// qualified names ([`crate::canonical::declaration_types`]).
    pub declarations: Vec<(QualifiedName, TypeDef)>,
    /// The number of rows.
    pub rows: u64,
    /// Each column's name and form.
    pub columns: Vec<(String, Form)>,
    /// The table's metadata.
    pub metadata: TableMetadata,
}

/// A column of a file, as the footer states it.
#[derive(Debug, Clone)]
pub struct Column {
    /// The name.
    pub name: String,
    /// The form.
    pub form: Form,
    /// The effective type: the type that the metadata stores, or else the
    /// declared type, or else the default of the form's kind
    /// ([`crate::access::column_type`]).
    pub ty: FieldType,
    /// Whether the value's type declares the column.
    pub declared: bool,
    /// How the buffer holds the cells.
    pub buffer: Buffer,
    /// Whether the buffer's prefix holds the zone of an open date-time.
    pub zone: bool,
    offset: u64,
    len: u64,
    crc: u32,
}

/// The decoded and checked footer of a file: the value's type, its
/// declarations, its rows, its columns, and its metadata.
#[derive(Debug, Clone)]
pub struct Contents {
    /// The value's type.
    pub type_name: QualifiedName,
    /// The declarations that the value was made under, in the order of their
    /// qualified names.
    pub declarations: Vec<(QualifiedName, TypeDef)>,
    /// The same declarations, as a lookup.
    pub lookup: DocumentSet,
    /// The declaration hash of the value's type under them.
    pub declaration_hash: String,
    /// The number of rows.
    pub rows: u64,
    /// The columns, in order.
    pub columns: Vec<Column>,
    /// The table's metadata.
    pub metadata: TableMetadata,
}

impl Contents {
    /// The value's table type.
    pub fn table(&self) -> &TableDef {
        match self.lookup.find(&self.type_name) {
            Some(TypeDef::Table(t)) => t,
            _ => unreachable!("the footer's type is a table, checked at the read"),
        }
    }

    /// The footer that writes these contents again.
    pub fn footer(&self) -> Footer {
        Footer {
            type_name: self.type_name.clone(),
            declarations: self.declarations.clone(),
            rows: self.rows,
            columns: self
                .columns
                .iter()
                .map(|c| (c.name.clone(), c.form))
                .collect(),
            metadata: self.metadata.clone(),
        }
    }
}

fn footer_error(why: impl Into<String>) -> R8dError {
    R8dError::Footer(why.into())
}

/// The columns of `footer` with their effective types and buffers, checked
/// against the footer's declarations; `buffers` gives each buffer's length
/// and CRC-32C, the first at the offset `HEAD`.
fn check(footer: Footer, buffers: &[(u64, u32)]) -> Result<Contents, R8dError> {
    let Footer {
        type_name,
        declarations,
        rows,
        columns,
        metadata,
    } = footer;
    // The declarations: each once, in the order of their qualified names, the
    // value's type among them, and each reached from it.
    let mut lookup = DocumentSet::default();
    let mut last: Option<String> = None;
    for (q, def) in &declarations {
        let key = q.to_string();
        if *def.name() != q.name {
            return Err(footer_error(format!(
                "the declaration of `{q}` names the type `{}`",
                def.name()
            )));
        }
        if last.as_ref().is_some_and(|l| *l >= key) {
            return Err(footer_error(
                "its declarations are not distinct and in the order of their qualified names",
            ));
        }
        lookup.put_type(&q.namespace, def.clone());
        last = Some(key);
    }
    if crate::canonical::reached(&type_name, &lookup) != declarations.len() {
        return Err(footer_error(format!(
            "its declarations do not hold `{type_name}`, or hold a type that `{type_name}` does not reach"
        )));
    }
    let def = match lookup.find(&type_name) {
        Some(TypeDef::Table(t)) => t.clone(),
        _ => {
            return Err(footer_error(format!(
                "its value is of `{type_name}`, which is not a table type"
            )));
        }
    };
    let declaration_hash = crate::canonical::declaration_hash(&type_name, &lookup);
    if rows > usize::MAX as u64 {
        return Err(footer_error(format!("it states {rows} rows")));
    }
    // The columns: names distinct, the declared ones first in their order,
    // the required ones present, and others only in an open table.
    let mut seen = HashSet::with_capacity(columns.len());
    for (name, _) in &columns {
        if !crate::name::is_column_name(name) {
            return Err(footer_error(crate::name::column_name_text(name)));
        }
        if !seen.insert(name.as_str()) {
            return Err(footer_error(format!("it names column `{name}` twice")));
        }
    }
    let names: Vec<&str> = columns.iter().map(|(n, _)| n.as_str()).collect();
    if crate::metadata::placed(&def, &names)
        .iter()
        .enumerate()
        .any(|(k, &i)| k != i)
    {
        return Err(footer_error(format!(
            "its columns are not in the order of a value of `{type_name}`: the declared ones first, in their order"
        )));
    }
    if let Some(c) = def
        .columns
        .iter()
        .find(|c| c.required && !seen.contains(c.name.as_str()))
    {
        return Err(footer_error(format!(
            "it lacks column `{}`, which `{type_name}` requires",
            c.name
        )));
    }
    if metadata.len() != columns.len() {
        return Err(footer_error(format!(
            "its metadata states {} columns, and it names {}",
            metadata.len(),
            columns.len()
        )));
    }
    if buffers.len() != columns.len() {
        return Err(footer_error(format!(
            "it states {} buffers for {} columns",
            buffers.len(),
            columns.len()
        )));
    }
    let mut out = Vec::with_capacity(columns.len());
    let mut offset = HEAD;
    for (i, ((name, form), &(len, crc))) in columns.into_iter().zip(buffers).enumerate() {
        let declared = def.columns.iter().find(|c| c.name.as_str() == name);
        if declared.is_some() && metadata.stored(i).is_some() {
            return Err(footer_error(format!(
                "its metadata stores a type for column `{name}`, which `{type_name}` declares"
            )));
        }
        let ty = match (metadata.stored(i), declared) {
            (Some(t), _) => t.clone(),
            (None, Some(c)) => c.ty.clone(),
            (None, None) => form.kind.default_type().ok_or_else(|| {
                footer_error(format!(
                    "column `{name}` is a factor, and its metadata stores no type for it"
                ))
            })?,
        };
        if ColumnKind::of(&ty) != Some(form.kind) {
            return Err(footer_error(format!(
                "column `{name}` is {}, and its type is {}",
                form.kind.noun(),
                ColumnKind::of(&ty).map_or("no column type", ColumnKind::noun)
            )));
        }
        let (buffer, zone) = Buffer::of(form, &ty);
        if form.zone_unstated {
            let inner = match &ty {
                FieldType::Option { inner } => inner.as_ref(),
                other => other,
            };
            if !matches!(
                inner,
                FieldType::Posixct { zone: None, .. } | FieldType::PosixctOpen { .. }
            ) {
                return Err(footer_error(format!(
                    "column `{name}` states that its vector states no zone, and its type states one"
                )));
            }
        }
        let cells = rows
            .checked_mul(buffer.width())
            .ok_or_else(|| footer_error(format!("it states {rows} rows")))?;
        let fits = if buffer.dictionary() || zone {
            len > cells
        } else {
            len == cells
        };
        if !fits {
            return Err(footer_error(format!(
                "the buffer of column `{name}` holds {len} bytes, which {rows} rows of its form do not fill"
            )));
        }
        out.push(Column {
            name,
            form,
            ty,
            declared: declared.is_some(),
            buffer,
            zone,
            offset,
            len,
            crc,
        });
        offset = offset
            .checked_add(len)
            .ok_or_else(|| footer_error("its buffers exceed the file"))?;
    }
    Ok(Contents {
        type_name,
        declarations,
        lookup,
        declaration_hash,
        rows,
        columns: out,
        metadata,
    })
}

/// The bytes of a footer.
fn encode_footer(footer: &Footer, buffers: &[(u64, u32)]) -> Vec<u8> {
    let mut w = W(Vec::with_capacity(64 + 24 * footer.columns.len()));
    w.qn(&footer.type_name);
    w.seq(&footer.declarations, |w, (q, def)| {
        w.name(&q.namespace);
        crate::record::w_type_def(w, def);
    });
    w.u64(footer.rows);
    w.seq(&footer.columns, |w, (name, form)| {
        w.str(name);
        w.u8(form.byte());
    });
    crate::record::w_table_metadata(&mut w, &footer.metadata);
    for &(len, crc) in buffers {
        w.u64(len);
        w.0.extend_from_slice(&crc.to_le_bytes());
    }
    w.0
}

/// The footer of `bytes` and each buffer's length and CRC-32C.
fn decode_footer(bytes: &[u8]) -> Result<(Footer, Vec<(u64, u32)>), R8dError> {
    let mut r = R { b: bytes, depth: 0 };
    let type_name = r.qn()?;
    let declarations = r.seq(2, |r| {
        let ns = r.name()?;
        let def = crate::record::r_type_def(r)?;
        let q = QualifiedName::new(ns, def.name().clone());
        Ok((q, def))
    })?;
    let rows = r.uv()?;
    let columns = r.seq(2, |r| {
        let name = r.str()?.to_string();
        let b = r.u8()?;
        let form = Form::of_byte(b).ok_or(crate::record::RecordError::Tag("column form", b))?;
        Ok((name, form))
    })?;
    let metadata = crate::record::r_table_metadata(&mut r, columns.len())?;
    let mut buffers = Vec::with_capacity(columns.len());
    for _ in 0..columns.len() {
        let len = r.uv()?;
        let (crc, rest) =
            r.b.split_first_chunk::<4>()
                .ok_or(crate::record::RecordError::Truncated)?;
        r.b = rest;
        buffers.push((len, u32::from_le_bytes(*crc)));
    }
    if !r.b.is_empty() {
        return Err(footer_error("bytes follow the footer's last buffer"));
    }
    Ok((
        Footer {
            type_name,
            declarations,
            rows,
            columns,
            metadata,
        },
        buffers,
    ))
}

// ---------------------------------------------------------------- writer

/// A writer of a `.r8d` file: the head at [`Writer::new`], each column's
/// buffer from [`Writer::begin`] to [`Writer::end`], then the footer and the
/// trailer at [`Writer::finish`].
pub struct Writer<S: Write> {
    sink: S,
    stage: Vec<u8>,
    buffers: Vec<(u64, u32)>,
    open: Option<(u64, Crc32c)>,
}

impl<S: Write> Writer<S> {
    /// A writer that writes the head to `sink`.
    pub fn new(mut sink: S) -> Result<Writer<S>, R8dError> {
        let mut head = Vec::with_capacity(HEAD as usize);
        head.extend_from_slice(&MAGIC);
        head.extend_from_slice(&LAYOUT.to_le_bytes());
        head.extend_from_slice(&FORMAT.to_le_bytes());
        sink.write_all(&head)?;
        Ok(Writer {
            sink,
            stage: Vec::with_capacity(STAGE),
            buffers: Vec::new(),
            open: None,
        })
    }

    /// Begins the buffer of the next column.
    pub fn begin(&mut self) {
        debug_assert!(self.open.is_none(), "a buffer is open");
        self.open = Some((0, Crc32c::new()));
    }

    /// Ends the buffer of the column begun.
    pub fn end(&mut self) -> Result<(), R8dError> {
        self.flush()?;
        let (len, crc) = self.open.take().expect("a buffer is open");
        self.buffers.push((len, crc.finish()));
        Ok(())
    }

    /// Writes the staged bytes.
    fn flush(&mut self) -> Result<(), R8dError> {
        if self.stage.is_empty() {
            return Ok(());
        }
        let (len, crc) = self.open.as_mut().expect("a buffer is open");
        crc.update(&self.stage);
        *len += self.stage.len() as u64;
        self.sink.write_all(&self.stage)?;
        self.stage.clear();
        Ok(())
    }

    /// Stages `bytes`, writing the stage once it is full.
    fn put(&mut self, bytes: &[u8]) -> Result<(), R8dError> {
        if self.stage.len() + bytes.len() > STAGE {
            self.flush()?;
        }
        self.stage.extend_from_slice(bytes);
        Ok(())
    }

    /// Appends cells, a stage at a time, each stage a step of
    /// [`crate::progress`].
    fn cells<T: Plain>(&mut self, xs: &[T]) -> Result<(), R8dError> {
        for chunk in xs.chunks(STAGE / T::WIDTH) {
            crate::progress::tick_block();
            if self.stage.len() + chunk.len() * T::WIDTH > STAGE {
                self.flush()?;
            }
            T::put_le(chunk, &mut self.stage);
        }
        Ok(())
    }

    /// Appends logicals, each 0, 1, or 2 for a missing one.
    pub fn logicals(&mut self, xs: &[u8]) -> Result<(), R8dError> {
        self.cells(xs)
    }

    /// Appends `i32` cells.
    pub fn i32s(&mut self, xs: &[i32]) -> Result<(), R8dError> {
        self.cells(xs)
    }

    /// Appends doubles, bit for bit.
    pub fn f64s(&mut self, xs: &[f64]) -> Result<(), R8dError> {
        self.cells(xs)
    }

    /// Appends `i64` cells.
    pub fn i64s(&mut self, xs: &[i64]) -> Result<(), R8dError> {
        self.cells(xs)
    }

    /// Appends a text of the prefix: its length and its bytes.
    pub fn text(&mut self, s: &str) -> Result<(), R8dError> {
        let mut w = W(Vec::with_capacity(10));
        w.u64(s.len() as u64);
        self.put(&w.0)?;
        self.put(s.as_bytes())
    }

    /// Appends a dictionary: the number of entries, then each entry as
    /// [`Writer::text`] writes it.
    pub fn dictionary<T: AsRef<str>>(&mut self, entries: &[T]) -> Result<(), R8dError> {
        let mut w = W(Vec::with_capacity(10));
        w.u64(entries.len() as u64);
        self.put(&w.0)?;
        for e in entries {
            self.text(e.as_ref())?;
        }
        Ok(())
    }

    /// Writes the footer and the trailer, after checking the footer against
    /// the buffers written as a read checks it, and returns the sink.
    pub fn finish(mut self, footer: Footer) -> Result<S, R8dError> {
        debug_assert!(self.open.is_none(), "a buffer is open");
        let bytes = encode_footer(&footer, &self.buffers);
        check(footer, &self.buffers)?;
        self.sink.write_all(&bytes)?;
        let mut trailer = Vec::with_capacity(TRAILER as usize);
        trailer.extend_from_slice(&(bytes.len() as u64).to_le_bytes());
        trailer.extend_from_slice(&crate::record::crc32c(&bytes).to_le_bytes());
        trailer.extend_from_slice(&MAGIC);
        self.sink.write_all(&trailer)?;
        self.sink.flush()?;
        Ok(self.sink)
    }
}

/// A cell of a fixed width whose every bit pattern is a value of its type, so
/// that the file's little-endian bytes are its memory on a little-endian
/// target.
trait Plain: Copy {
    /// The bytes of one cell.
    const WIDTH: usize;

    /// Appends the little-endian bytes of `xs` to `out`.
    fn put_le(xs: &[Self], out: &mut Vec<u8>);

    /// Reads `out` from `bytes`, little-endian, `WIDTH` bytes each.
    fn get_le(bytes: &[u8], out: &mut [Self]);
}

macro_rules! plain {
    ($($t:ty),*) => {$(
        impl Plain for $t {
            const WIDTH: usize = std::mem::size_of::<$t>();

            fn put_le(xs: &[Self], out: &mut Vec<u8>) {
                if cfg!(target_endian = "little") {
                    // SAFETY: the type has no padding, and its memory is its
                    // little-endian bytes.
                    let bytes = unsafe {
                        std::slice::from_raw_parts(xs.as_ptr().cast::<u8>(), std::mem::size_of_val(xs))
                    };
                    out.extend_from_slice(bytes);
                } else {
                    for x in xs {
                        out.extend_from_slice(&x.to_le_bytes());
                    }
                }
            }

            fn get_le(bytes: &[u8], out: &mut [Self]) {
                debug_assert_eq!(bytes.len(), std::mem::size_of_val(out));
                if cfg!(target_endian = "little") {
                    // SAFETY: the type has no padding, every bit pattern is a
                    // value, and its memory is its little-endian bytes.
                    let to = unsafe {
                        std::slice::from_raw_parts_mut(out.as_mut_ptr().cast::<u8>(), std::mem::size_of_val(out))
                    };
                    to.copy_from_slice(bytes);
                } else {
                    for (x, b) in out.iter_mut().zip(bytes.chunks_exact(Self::WIDTH)) {
                        *x = <$t>::from_le_bytes(b.try_into().expect("a cell's bytes"));
                    }
                }
            }
        }
    )*};
}

plain!(u8, i32, i64, f64);

fn value_error(code: &'static str, why: impl Into<String>) -> R8dError {
    R8dError::Value(code, why.into())
}

/// A problem of the host form of column `column`, under the host's code.
fn host_error(column: &str, e: HostForm) -> R8dError {
    value_error(
        e.code,
        format!("column `{column}` cannot be written: {}", e.message),
    )
}

/// Writes the value `v` of the table type `q`, whose declaration `lookup`
/// gives, as a `.r8d` file to `sink`, and returns the sink. Each column is
/// written in the form of its kind; a column whose vector is not of its type's
/// kind, a civil date-time that is `NaN` (`nan_value`) or not a whole number
/// of microseconds within the range of a date-time (`invalid_civil_datetime`),
/// and a text that holds NUL are refused.
/// spec: R8/r8d#layout
pub fn write_table<'a, A: Access<'a>, S: Write>(
    sink: S,
    v: A,
    q: &QualifiedName,
    lookup: &dyn TypeLookup,
) -> Result<S, R8dError> {
    let Some(TypeDef::Table(def)) = lookup.find(q) else {
        return Err(value_error(
            "r8d_value",
            format!("`{q}` is not a table type"),
        ));
    };
    let t = v
        .table(&def.columns, def.open)
        .map_err(|e| value_error("r8d_value", e.message))?;
    if let Some(e) = t.problems.first() {
        return Err(value_error("r8d_value", e.message.clone()));
    }
    let meta = v
        .table_metadata(&def.columns, &t)
        .map_err(|e| value_error("r8d_value", e.message))?;
    let declarations = crate::canonical::declaration_types(q, lookup);
    let rows = usize::try_from(t.rows)
        .map_err(|_| value_error("r8d_value", format!("the value has {} rows", t.rows)))?;
    let mut w = Writer::new(sink)?;
    let mut columns = Vec::with_capacity(t.columns.len());
    for (i, (name, cells)) in t.columns.iter().enumerate() {
        let declared = def
            .columns
            .iter()
            .find(|c| c.name.as_str() == name.as_ref())
            .map(|c| &c.ty);
        let ty =
            column_type(&meta, i, name, declared, v, *cells).map_err(|e| host_error(name, e))?;
        let kind = ColumnKind::of(&ty).ok_or_else(|| {
            value_error(
                "r8d_value",
                format!("the type of column `{name}` is no column type"),
            )
        })?;
        // The kind of the host's vector, where the host states one: a JSON
        // document states the kinds of extra columns alone.
        if let Ok(held) = v.column_kind(name, *cells)
            && kind != held
        {
            return Err(value_error(
                "r8d_value",
                format!(
                    "column `{name}` holds {} vector, and its type is {}",
                    held.noun(),
                    kind.noun()
                ),
            ));
        }
        let zone = cells.datetime_zone();
        let form = Form {
            kind,
            integers: matches!(kind, ColumnKind::Date | ColumnKind::DateTime)
                && cells.storage() == Some(Storage::Integers),
            zone_unstated: kind == ColumnKind::DateTime
                && zone.as_ref().is_none_or(|z| z.name().is_none())
                && cells.datetime_zone_unstated(),
        };
        w.begin();
        write_cells(&mut w, name, &ty, form, *cells, rows, zone)?;
        w.end()?;
        columns.push((name.to_string(), form));
    }
    w.finish(Footer {
        type_name: q.clone(),
        declarations,
        rows: t.rows,
        columns,
        metadata: meta.into_owned(),
    })
}

/// Writes the value `v` of the table type `q` as a `.r8d` file at `path`, as
/// [`write_table`] writes it: to a new file in the directory of `path`, which
/// then replaces any file at `path`. A write that fails, or that a host ends
/// by unwinding ([`crate::progress`]), removes the new file and leaves `path`
/// as it was.
/// spec: R8/r8d#files
pub fn write_table_file<'a, A: Access<'a>>(
    path: &Path,
    v: A,
    q: &QualifiedName,
    lookup: &dyn TypeLookup,
) -> Result<(), R8dError> {
    if path.is_dir() {
        return Err(R8dError::NotFile);
    }
    let name = path.file_name().ok_or(R8dError::NotFile)?;
    let dir = match path.parent() {
        Some(d) if !d.as_os_str().is_empty() => d,
        _ => Path::new("."),
    };
    let (file, new) = new_file(dir, &name.to_string_lossy())?;
    let new = Removed(Some(new));
    drop(write_table(file, v, q, lookup)?);
    let at = new.0.as_deref().expect("the new file");
    fs::rename(at, path)?;
    new.keep();
    Ok(())
}

/// A file that is removed when dropped, unless kept.
struct Removed(Option<PathBuf>);

impl Removed {
    fn keep(mut self) {
        self.0 = None;
    }
}

impl Drop for Removed {
    fn drop(&mut self) {
        if let Some(p) = self.0.take() {
            let _ = fs::remove_file(p);
        }
    }
}

/// A new file in `dir` for the file `name`, `.<name>.<process>.<k>.tmp` for
/// the first `k` from 0 whose file does not exist, and its path.
fn new_file(dir: &Path, name: &str) -> Result<(File, PathBuf), R8dError> {
    let process = std::process::id();
    for k in 0..1000u32 {
        let p = dir.join(format!(".{name}.{process}.{k}.tmp"));
        match fs::OpenOptions::new().write(true).create_new(true).open(&p) {
            Ok(f) => return Ok((f, p)),
            Err(e) if e.kind() == io::ErrorKind::AlreadyExists => continue,
            Err(e) => return Err(e.into()),
        }
    }
    Err(R8dError::Io(format!(
        "1,000 files of the form `.{name}.{process}.<k>.tmp` exist in its directory"
    )))
}

/// Writes the `n` cells of a column of the type `ty` and the form `form`,
/// read through `cells`, whose zone is `zone`.
fn write_cells<'a, A: Access<'a>, S: Write>(
    w: &mut Writer<S>,
    name: &str,
    ty: &FieldType,
    form: Form,
    cells: A,
    n: usize,
    zone: Option<HostZone<'a>>,
) -> Result<(), R8dError> {
    let (buffer, prefix_zone) = Buffer::of(form, ty);
    let inner = match ty {
        FieldType::Option { inner } => inner.as_ref(),
        other => other,
    };
    if prefix_zone {
        w.text(zone.as_ref().and_then(HostZone::name).unwrap_or(""))?;
    } else if form.kind == ColumnKind::DateTime {
        let stated = match inner {
            FieldType::Posixct { zone, .. } => zone.as_deref(),
            _ => None,
        };
        let held = zone.as_ref().and_then(HostZone::name);
        if zone.is_some() && held != stated {
            return Err(value_error(
                "r8d_value",
                format!(
                    "column `{name}` holds date-times {}, and its type is a date-time {}",
                    held.map_or("whose zone is unset".to_string(), |z| format!(
                        "in the zone `{z}`"
                    )),
                    stated.map_or("whose zone is unset".to_string(), |z| format!(
                        "in the zone `{z}`"
                    ))
                ),
            ));
        }
    }
    let mut failed: Option<R8dError> = None;
    match (buffer, form.kind) {
        (Buffer::Logical, _) => {
            let mut stage = vec![0u8; n.min(STAGE)];
            for start in (0..n).step_by(STAGE.max(1)) {
                let end = (start + STAGE).min(n);
                cells.each_logical_in(start, end, |i, r| {
                    stage[i - start] = match r {
                        Ok(Some(false)) => 0,
                        Ok(Some(true)) => 1,
                        Ok(None) => 2,
                        Err(e) => {
                            failed.get_or_insert(host_error(name, e));
                            2
                        }
                    }
                });
                w.logicals(&stage[..end - start])?;
            }
        }
        (Buffer::Int32, ColumnKind::Factor { ordered }) => {
            let levels = match inner {
                FieldType::Factor { levels, .. } => levels,
                _ => unreachable!("a fixed factor's buffer"),
            };
            let f = cells
                .factor(Some(levels), ordered)
                .map_err(|e| host_error(name, e))?;
            if let Some(e) = f.problems.into_iter().next() {
                return Err(host_error(name, e));
            }
            if f.levels.len() != levels.len()
                || f.levels.iter().zip(levels.iter()).any(|(a, b)| **a != **b)
            {
                return Err(value_error(
                    "r8d_value",
                    format!("column `{name}` holds a factor of other levels than its type's"),
                ));
            }
            write_codes(w, name, &f.codes, n, levels.len())?;
        }
        (Buffer::Levels, ColumnKind::Factor { ordered }) => {
            let f = cells
                .factor(None, ordered)
                .map_err(|e| host_error(name, e))?;
            if let Some(e) = f.problems.into_iter().next() {
                return Err(host_error(name, e));
            }
            check_levels(&f.levels)
                .map_err(|why| value_error("r8d_value", format!("column `{name}` {why}")))?;
            w.dictionary(&f.levels)?;
            write_codes(w, name, &f.codes, n, f.levels.len())?;
        }
        (Buffer::Int32, _) => {
            if let Some(s) = cells.i32_slice().filter(|s| s.len() >= n) {
                w.i32s(&s[..n])?;
            } else {
                let mut stage = vec![0i32; n.min(STAGE / 4)];
                let mut start = 0;
                while start < n {
                    let end = (start + stage.len()).min(n);
                    let got = cells.i32_region(start, &mut stage[..end - start]);
                    if got != Some(end - start) {
                        let mut each = |r: Result<Option<i64>, HostForm>| match r {
                            Ok(Some(x)) => i32::try_from(x).unwrap_or_else(|_| {
                                failed.get_or_insert(value_error(
                                    "r8d_value",
                                    format!(
                                        "column `{name}` holds {x}, beyond the range of an `i32`"
                                    ),
                                ));
                                MISSING_CODE
                            }),
                            Ok(None) => MISSING_CODE,
                            Err(e) => {
                                failed.get_or_insert(host_error(name, e));
                                MISSING_CODE
                            }
                        };
                        let out = &mut stage[..end - start];
                        match form.kind {
                            ColumnKind::Date => {
                                cells.each_date_in(start, end, |i, r| out[i - start] = each(r))
                            }
                            ColumnKind::DateTime => cells.each_datetime_in(start, end, |i, r| {
                                out[i - start] = each(r.map(|m| m.map(|m| m.div_euclid(1_000_000))))
                            }),
                            _ => cells.each_integer_in(start, end, |i, r| out[i - start] = each(r)),
                        }
                    }
                    w.i32s(&stage[..end - start])?;
                    start = end;
                }
            }
        }
        (Buffer::Float64, _) => {
            if let Some(s) = cells.f64_slice().filter(|s| s.len() >= n) {
                w.f64s(&s[..n])?;
            } else {
                let mut stage = vec![0f64; n.min(STAGE / 8)];
                let mut start = 0;
                let na = f64::from_bits(NA_REAL);
                while start < n {
                    let end = (start + stage.len()).min(n);
                    let got = cells.f64_region(start, &mut stage[..end - start]);
                    if got != Some(end - start) {
                        let out = &mut stage[..end - start];
                        let mut each = |i: usize, r: Result<Option<f64>, HostForm>| {
                            out[i - start] = match r {
                                Ok(Some(x)) => x,
                                Ok(None) => na,
                                Err(e) => {
                                    failed.get_or_insert(host_error(name, e));
                                    na
                                }
                            }
                        };
                        match form.kind {
                            ColumnKind::Date => cells.each_date_in(start, end, |i, r| {
                                each(i, r.map(|d| d.map(|d| d as f64)))
                            }),
                            ColumnKind::DateTime => cells.each_datetime_in(start, end, |i, r| {
                                each(i, r.map(|m| m.map(|m| m as f64 / 1e6)))
                            }),
                            _ => cells.each_double_in(start, end, each),
                        }
                    }
                    w.f64s(&stage[..end - start])?;
                    start = end;
                }
            }
        }
        (Buffer::Int64, _) => {
            let mut stage = vec![0i64; n.min(STAGE / 8)];
            let slice = cells.f64_slice().filter(|s| s.len() >= n);
            let mut doubles = vec![0f64; if slice.is_some() { 0 } else { stage.len() }];
            let mut start = 0;
            while start < n {
                let end = (start + stage.len()).min(n);
                let out = &mut stage[..end - start];
                let region = match slice {
                    Some(s) => Some(&s[start..end]),
                    None => {
                        let got = cells.f64_region(start, &mut doubles[..end - start]);
                        (got == Some(end - start)).then_some(&doubles[..end - start])
                    }
                };
                match region {
                    Some(xs) => {
                        for (k, &x) in xs.iter().enumerate() {
                            out[k] =
                                civil_micros(x).ok_or_else(|| civil_error(name, start + k, x))?;
                        }
                    }
                    None => cells.each_civil_datetime_in(start, end, |i, r| {
                        out[i - start] = match r {
                            Ok(Some(m)) if m.abs() <= crate::access::POSIXCT_MICROS => m,
                            Ok(Some(m)) => {
                                failed.get_or_insert(civil_error(name, i, m as f64));
                                i64::MIN
                            }
                            Ok(None) => i64::MIN,
                            Err(e) => {
                                failed.get_or_insert(host_error(name, e));
                                i64::MIN
                            }
                        }
                    }),
                }
                w.i64s(out)?;
                start = end;
            }
        }
        (Buffer::Texts, _) => write_texts(w, name, cells, n)?,
        (Buffer::Levels, _) => unreachable!("an open factor's buffer"),
    }
    match failed {
        Some(e) => Err(e),
        None => Ok(()),
    }
}

/// The microseconds of a civil date-time held as the double `x`, `i64::MIN`
/// for R's `NA_real_`; `None` for another `NaN`, a fraction, or a value
/// beyond the range of a date-time. `-0` is 0.
fn civil_micros(x: f64) -> Option<i64> {
    if x.to_bits() == NA_REAL || crate::access::is_na_real(x) {
        return Some(i64::MIN);
    }
    if x.is_nan() || x.fract() != 0.0 || x.abs() > crate::access::POSIXCT_MICROS as f64 {
        return None;
    }
    Some(x as i64)
}

fn civil_error(name: &str, i: usize, x: f64) -> R8dError {
    value_error(
        if x.is_nan() {
            "nan_value"
        } else {
            "invalid_civil_datetime"
        },
        format!(
            "column `{name}` holds {} at row {}, which is no civil date-time: a civil date-time is a whole number of microseconds within the range of a date-time, and `NA_real_` where missing",
            if x.is_nan() {
                "NaN".to_string()
            } else {
                format!("{x}")
            },
            i + 1
        ),
    )
}

/// Writes the codes of a factor of `levels` levels: each from 1 to `levels`,
/// or `i32::MIN` for a missing cell.
fn write_codes<'a, A: Access<'a>, S: Write>(
    w: &mut Writer<S>,
    name: &str,
    codes: &crate::access::Codes<A>,
    n: usize,
    levels: usize,
) -> Result<(), R8dError> {
    let mut stage = vec![0i32; n.min(STAGE / 4)];
    let mut start = 0;
    while start < n {
        let end = (start + stage.len()).min(n);
        let got = codes.read(start, &mut stage[..end - start]);
        if got != end - start {
            return Err(value_error(
                "r8d_value",
                format!("column `{name}` holds {} codes for {n} rows", start + got),
            ));
        }
        if let Some(k) = stage[..end - start]
            .iter()
            .position(|&c| c != MISSING_CODE && !(1..=levels as i64).contains(&i64::from(c)))
        {
            return Err(value_error(
                "r8d_value",
                format!(
                    "column `{name}` holds the code {} at row {}, outside its {levels} levels",
                    stage[k],
                    start + k + 1
                ),
            ));
        }
        w.i32s(&stage[..end - start])?;
        start = end;
    }
    Ok(())
}

/// Writes a column of text: the dictionary of its texts in the order of
/// first use, then a code for each cell.
fn write_texts<'a, A: Access<'a>, S: Write>(
    w: &mut Writer<S>,
    name: &str,
    cells: A,
    n: usize,
) -> Result<(), R8dError> {
    let mut codes = vec![MISSING_CODE; n];
    let mut entries: Vec<Cow<'a, str>> = Vec::new();
    let mut by_text: HashMap<Cow<'a, str>, i32> = HashMap::new();
    let mut failed: Option<R8dError> = None;
    let mut enter = |text: Cow<'a, str>,
                     entries: &mut Vec<Cow<'a, str>>,
                     failed: &mut Option<R8dError>|
     -> i32 {
        if let Some(&c) = by_text.get(text.as_ref()) {
            return c;
        }
        if text.contains('\0') {
            failed.get_or_insert(value_error(
                "r8d_value",
                format!("column `{name}` holds a text with the character NUL"),
            ));
        }
        entries.push(text.clone());
        let c = entries.len() as i32;
        by_text.insert(text, c);
        c
    };
    let mut keys = vec![0usize; n.min(STAGE / 8)];
    if n > 0 && cells.text_keys(0, &mut keys[..0]) {
        // Each text that the host holds once is read once.
        let mut by_key: HashMap<usize, i32> = HashMap::new();
        let mut start = 0;
        while start < n {
            let end = (start + keys.len()).min(n);
            cells.text_keys(start, &mut keys[..end - start]);
            for (k, &key) in keys[..end - start].iter().enumerate() {
                if key == 0 {
                    continue;
                }
                let i = start + k;
                codes[i] = match by_key.get(&key) {
                    Some(&c) => c,
                    None => {
                        let text = match cells.item(i).character() {
                            Ok(t) => t,
                            Err(e) => return Err(host_error(name, e)),
                        };
                        let c = enter(text, &mut entries, &mut failed);
                        by_key.insert(key, c);
                        c
                    }
                };
            }
            start = end;
        }
    } else {
        cells.each_character_in(0, n, |i, r| match r {
            Ok(Some(t)) => codes[i] = enter(t, &mut entries, &mut failed),
            Ok(None) => {}
            Err(e) => {
                failed.get_or_insert(host_error(name, e));
            }
        });
    }
    if let Some(e) = failed {
        return Err(e);
    }
    w.dictionary(&entries)?;
    w.i32s(&codes)
}

/// Why the levels of an open factor cannot be written or read: none, a
/// level twice, or a level that holds NUL.
fn check_levels<T: AsRef<str>>(levels: &[T]) -> Result<(), String> {
    if levels.is_empty() {
        return Err("is a factor of no levels".to_string());
    }
    let mut seen = HashSet::with_capacity(levels.len());
    for l in levels {
        let l = l.as_ref();
        if l.contains('\0') {
            return Err("holds a level with the character NUL".to_string());
        }
        if !seen.insert(l) {
            return Err(format!("holds the level `{l}` twice"));
        }
    }
    Ok(())
}

// ---------------------------------------------------------------- reader

/// A reader of a `.r8d` file: [`Reader::open`] reads and checks its footer,
/// and the reader reads each column's cells by its position.
pub struct Reader<S: Read + Seek> {
    source: S,
    contents: Contents,
    stage: Vec<u8>,
}

/// A buffer being read: what remains of it and its running CRC-32C.
struct Pass<'r, S> {
    source: &'r mut S,
    stage: &'r mut Vec<u8>,
    left: u64,
    crc: Crc32c,
}

impl<S: Read> Pass<'_, S> {
    /// The next `n` bytes, in the stage.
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
        for chunk in out.chunks_mut(STAGE / T::WIDTH) {
            crate::progress::tick_block();
            let bytes = self.take(chunk.len() * T::WIDTH)?;
            T::get_le(bytes, chunk);
        }
        Ok(())
    }

    /// Reads the cells into `out`, each of `N` bytes converted by `f`, which
    /// may refuse a cell by its row; a stage at a time, each stage a step of
    /// [`crate::progress`].
    fn cells<T, const N: usize>(
        &mut self,
        out: &mut [T],
        mut f: impl FnMut(usize, [u8; N]) -> Result<T, String>,
        column: &str,
    ) -> Result<(), R8dError> {
        let step = (STAGE / N).max(1);
        let mut start = 0;
        while start < out.len() {
            crate::progress::tick_block();
            let end = (start + step).min(out.len());
            let bytes = self.take((end - start) * N)?;
            for (k, b) in bytes.as_chunks::<N>().0.iter().enumerate() {
                out[start + k] =
                    f(start + k, *b).map_err(|why| R8dError::Cells(column.to_string(), why))?;
            }
            start = end;
        }
        Ok(())
    }

    /// Checks that the buffer is read whole and matches its CRC-32C.
    fn finish(self, crc: u32, column: &str) -> Result<(), R8dError> {
        if self.left != 0 {
            return Err(R8dError::Cells(
                column.to_string(),
                format!("holds {} bytes after its cells", self.left),
            ));
        }
        if self.crc.finish() != crc {
            return Err(R8dError::Checksum(Some(column.to_string())));
        }
        Ok(())
    }
}

/// A dictionary and the number of its entries, read from a buffer's prefix.
fn read_dictionary(bytes: &[u8]) -> Result<Vec<String>, String> {
    let mut r = R { b: bytes, depth: 0 };
    let entries = r
        .seq(1, |r| Ok(r.str()?.to_string()))
        .map_err(|e| format!("holds a dictionary that does not decode: {e}"))?;
    if !r.b.is_empty() {
        return Err("holds bytes between its dictionary and its codes".to_string());
    }
    Ok(entries)
}

impl<S: Read + Seek> Reader<S> {
    /// Opens the file that `source` holds: checks the head, the trailer, and
    /// the footer, and decodes the footer, whose columns, types, and buffers
    /// are checked against the footer's declarations. The cells are read by
    /// the column, each buffer checked against its CRC-32C.
    pub fn open(mut source: S) -> Result<Reader<S>, R8dError> {
        let size = source.seek(SeekFrom::End(0))?;
        source.seek(SeekFrom::Start(0))?;
        let mut head = [0u8; HEAD as usize];
        let got = read_up_to(&mut source, &mut head)?;
        let head = &head[..got];
        for (magic, what) in [
            (crate::record::MAGIC, "a declaration record"),
            (
                crate::record::TABLE_MAGIC,
                "the record of a table's metadata",
            ),
            (
                crate::record::COLUMN_TYPES_MAGIC,
                "the record of a table's column types",
            ),
        ] {
            if head.starts_with(&magic) {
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
        if layout != LAYOUT || format != FORMAT {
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
        let mut bytes = vec![0u8; footer_len as usize];
        source.read_exact(&mut bytes)?;
        if crate::record::crc32c(&bytes) != footer_crc {
            return Err(R8dError::Checksum(None));
        }
        let (footer, buffers) = decode_footer(&bytes)?;
        let total = buffers
            .iter()
            .try_fold(0u64, |a, &(len, _)| a.checked_add(len));
        if total != Some(footer_at - HEAD) {
            return Err(footer_error(
                "its buffers do not fill the bytes between the head and the footer",
            ));
        }
        let contents = check(footer, &buffers)?;
        Ok(Reader {
            source,
            contents,
            stage: Vec::new(),
        })
    }

    /// The decoded and checked footer.
    pub fn contents(&self) -> &Contents {
        &self.contents
    }

    /// The source, past the reads.
    pub fn into_source(self) -> S {
        self.source
    }

    /// A pass over the buffer of column `k`, after its prefix, and the
    /// prefix's bytes.
    fn pass(&mut self, k: usize) -> Result<(Pass<'_, S>, Vec<u8>), R8dError> {
        let c = &self.contents.columns[k];
        self.source.seek(SeekFrom::Start(c.offset))?;
        let cells = self.contents.rows * c.buffer.width();
        let mut pass = Pass {
            source: &mut self.source,
            stage: &mut self.stage,
            left: c.len,
            crc: Crc32c::new(),
        };
        let prefix = pass.take((c.len - cells) as usize)?.to_vec();
        Ok((pass, prefix))
    }

    fn column_and_rows(&self, k: usize, expect: &[Buffer], out: usize) -> (String, u32) {
        let c = &self.contents.columns[k];
        assert!(
            expect.contains(&c.buffer),
            "column `{}` has a buffer of {:?}",
            c.name,
            c.buffer
        );
        assert_eq!(out, self.contents.rows as usize, "one cell for each row");
        (c.name.clone(), c.crc)
    }

    /// The zone of an open date-time in `prefix`, `""` for an unset one.
    fn zone(&self, k: usize, prefix: &[u8]) -> Result<Option<String>, R8dError> {
        let c = &self.contents.columns[k];
        if !c.zone {
            return Ok(None);
        }
        let mut r = R {
            b: prefix,
            depth: 0,
        };
        let bad = |why: String| R8dError::Cells(c.name.clone(), why);
        let zone = r
            .str()
            .map_err(|e| bad(format!("holds a zone that does not decode: {e}")))?;
        if !r.b.is_empty() {
            return Err(bad("holds bytes between its zone and its cells".to_string()));
        }
        if zone.is_empty() {
            return Ok(Some(String::new()));
        }
        if c.form.zone_unstated {
            return Err(bad(format!(
                "states that its vector states no zone, and holds the zone `{zone}`"
            )));
        }
        // An open date-time holds the zone that its vector names, any text, as
        // a value of `type_posixct_open()` holds it.
        Ok(Some(zone.to_string()))
    }

    /// Reads the cells of column `k`, of the buffer [`Buffer::Logical`], into
    /// `out`, each `None` for a missing cell, mapped by `f`.
    pub fn logicals<T>(
        &mut self,
        k: usize,
        out: &mut [T],
        f: impl Fn(Option<bool>) -> T,
    ) -> Result<(), R8dError> {
        let (name, crc) = self.column_and_rows(k, &[Buffer::Logical], out.len());
        let (mut pass, _) = self.pass(k)?;
        pass.cells(
            out,
            |_, [b]: [u8; 1]| match b {
                0 => Ok(f(Some(false))),
                1 => Ok(f(Some(true))),
                2 => Ok(f(None)),
                b => Err(format!("holds the byte {b} as a logical")),
            },
            &name,
        )?;
        pass.finish(crc, &name)
    }

    /// Reads the cells of column `k`, of the buffer [`Buffer::Int32`], into
    /// `out`: integers, dates, or date-times held as `i32`, or the codes of a
    /// fixed factor, each checked within its levels. Returns the zone of an
    /// open date-time, `""` for an unset one.
    pub fn i32s(&mut self, k: usize, out: &mut [i32]) -> Result<Option<String>, R8dError> {
        let (name, crc) = self.column_and_rows(k, &[Buffer::Int32], out.len());
        let levels = match &self.contents.columns[k].ty {
            FieldType::Factor { levels, .. } => Some(levels.len()),
            FieldType::Option { inner } => match inner.as_ref() {
                FieldType::Factor { levels, .. } => Some(levels.len()),
                _ => None,
            },
            _ => None,
        };
        let (mut pass, prefix) = self.pass(k)?;
        pass.plain(out)?;
        pass.finish(crc, &name)?;
        if let Some(n) = levels
            && let Some(row) = out
                .iter()
                .position(|&c| c != MISSING_CODE && !(1..=n as i64).contains(&i64::from(c)))
        {
            return Err(R8dError::Cells(
                name,
                format!(
                    "holds the code {} at row {}, outside its {n} levels",
                    out[row],
                    row + 1
                ),
            ));
        }
        self.zone(k, &prefix)
    }

    /// Reads the cells of column `k`, of the buffer [`Buffer::Float64`], into
    /// `out`, bit for bit: doubles, or dates or date-times held as doubles.
    /// Returns the zone of an open date-time, `""` for an unset one.
    pub fn f64s(&mut self, k: usize, out: &mut [f64]) -> Result<Option<String>, R8dError> {
        let (name, crc) = self.column_and_rows(k, &[Buffer::Float64], out.len());
        let (mut pass, prefix) = self.pass(k)?;
        pass.plain(out)?;
        pass.finish(crc, &name)?;
        self.zone(k, &prefix)
    }

    /// Reads the cells of column `k`, of the buffer [`Buffer::Int64`], into
    /// `out`: civil date-times, each `None` for a missing cell or its
    /// microseconds, within the range of a date-time, mapped by `f`.
    pub fn i64s<T>(
        &mut self,
        k: usize,
        out: &mut [T],
        f: impl Fn(Option<i64>) -> T,
    ) -> Result<(), R8dError> {
        let (name, crc) = self.column_and_rows(k, &[Buffer::Int64], out.len());
        let (mut pass, _) = self.pass(k)?;
        pass.cells(
            out,
            |row, b: [u8; 8]| match i64::from_le_bytes(b) {
                i64::MIN => Ok(f(None)),
                m if m.abs() <= crate::access::POSIXCT_MICROS => Ok(f(Some(m))),
                m => Err(format!(
                    "holds {m} microseconds at row {}, beyond the range of a civil date-time",
                    row + 1
                )),
            },
            &name,
        )?;
        pass.finish(crc, &name)
    }

    /// Reads the cells of column `k`, of the buffer [`Buffer::Texts`] or
    /// [`Buffer::Levels`]: returns the dictionary and writes the code of each
    /// cell into `codes`, from 1, `i32::MIN` for a missing one. The dictionary
    /// of texts is checked to be in the order of first use with each entry
    /// used once; that of an open factor to hold at least one level, each
    /// once. No entry holds NUL.
    pub fn dictionary(&mut self, k: usize, codes: &mut [i32]) -> Result<Vec<String>, R8dError> {
        let (name, crc) = self.column_and_rows(k, &[Buffer::Texts, Buffer::Levels], codes.len());
        let texts = self.contents.columns[k].buffer == Buffer::Texts;
        let (mut pass, prefix) = self.pass(k)?;
        let bad = |why: String| R8dError::Cells(name.clone(), why);
        let entries = read_dictionary(&prefix).map_err(bad)?;
        let n = entries.len() as i64;
        if texts {
            let mut seen = HashSet::with_capacity(entries.len());
            for e in &entries {
                if e.contains('\0') {
                    return Err(bad("holds a text with the character NUL".to_string()));
                }
                if !seen.insert(e.as_str()) {
                    return Err(bad(format!("holds the text `{e}` twice in its dictionary")));
                }
            }
        } else {
            check_levels(&entries).map_err(bad)?;
        }
        let mut next = 1i64;
        pass.cells(
            codes,
            |row, b: [u8; 4]| {
                let c = i32::from_le_bytes(b);
                if c == MISSING_CODE {
                    return Ok(c);
                }
                if !(1..=n).contains(&i64::from(c)) {
                    return Err(format!(
                        "holds the code {c} at row {}, outside its dictionary of {n}",
                        row + 1
                    ));
                }
                if texts && i64::from(c) > next {
                    return Err(format!(
                        "holds the code {c} at row {}, before the code {next}: its dictionary is not in the order of first use",
                        row + 1
                    ));
                }
                if i64::from(c) == next {
                    next += 1;
                }
                Ok(c)
            },
            &name,
        )?;
        if texts && next != n + 1 {
            return Err(bad(format!(
                "holds {n} texts in its dictionary, of which its cells use {}",
                next - 1
            )));
        }
        pass.finish(crc, &name)?;
        Ok(entries)
    }
}

/// Opens the `.r8d` file at `path` ([`Reader::open`]).
/// spec: R8/r8d#files
pub fn open_file(path: &Path) -> Result<Reader<File>, R8dError> {
    if !path.is_file() {
        return Err(R8dError::NotFile);
    }
    Reader::open(File::open(path)?)
}

/// The seconds from which the message of a read states its time.
pub const TIMED: f64 = 0.2;

/// The message of a read of a `.r8d` file: the file as the host names it, the
/// value's type, `None` for a raven, its rows, and its columns, with the
/// columns of the file, `of`, where the read selects some; the time of the
/// read where it is [`TIMED`] or more; then `declaration`, a line on the
/// declaration of the value's type, where the host gives one:
/// `Read visits.r8d as labkit::Visits: 1,204 rows x 12 columns.`, or
/// `Read wide.r8d as a raven: 10,000 rows x 2 of 3,000 columns, in 0.31 s.`
/// spec: R8/r8d#files
pub fn read_message(
    label: &str,
    value: Option<&str>,
    rows: u64,
    columns: u64,
    of: Option<u64>,
    seconds: f64,
    declaration: Option<&str>,
) -> String {
    use crate::message::{counted, duration, grouped};
    let time = if seconds >= TIMED {
        format!(", in {}", duration(seconds))
    } else {
        String::new()
    };
    let columns = match of {
        Some(of) if of != columns => format!(
            "{} of {}",
            grouped(columns),
            counted(of, "column", "columns")
        ),
        _ => counted(columns, "column", "columns"),
    };
    let mut text = format!(
        "Read {label} as {}: {} x {columns}{time}.",
        value.unwrap_or("a raven"),
        counted(rows, "row", "rows"),
    );
    if let Some(line) = declaration {
        text.push_str("\n  ");
        text.push_str(line);
    }
    text
}

/// Reads up to `buf.len()` bytes, fewer at the end of `source`, and returns
/// their number.
fn read_up_to<S: Read>(source: &mut S, buf: &mut [u8]) -> Result<usize, R8dError> {
    let mut got = 0;
    while got < buf.len() {
        match source.read(&mut buf[got..]) {
            Ok(0) => break,
            Ok(k) => got += k,
            Err(e) if e.kind() == io::ErrorKind::Interrupted => {}
            Err(e) => return Err(e.into()),
        }
    }
    Ok(got)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_message_of_a_read_states_the_columns_read_of_the_files() {
        assert_eq!(
            read_message("v.r8d", Some("labkit::Visits"), 1204, 12, None, 0.01, None),
            "Read v.r8d as labkit::Visits: 1,204 rows x 12 columns."
        );
        assert_eq!(
            read_message("w.r8d", None, 10_000, 2, Some(3000), 0.31, None),
            "Read w.r8d as a raven: 10,000 rows x 2 of 3,000 columns, in 310 ms."
        );
        assert_eq!(
            read_message("w.r8d", None, 1, 1, Some(1), 0.0, Some("A line.")),
            "Read w.r8d as a raven: 1 row x 1 column.\n  A line."
        );
    }

    #[test]
    fn a_file_replaces_another_and_a_failed_write_leaves_it() {
        let dir = std::env::temp_dir().join(format!("r8d-test-{}", std::process::id()));
        fs::create_dir_all(&dir).unwrap();
        let path = dir.join("x.r8d");
        fs::write(&path, b"before").unwrap();
        let (file, new) = new_file(&dir, "x.r8d").unwrap();
        assert!(
            new.file_name()
                .unwrap()
                .to_string_lossy()
                .starts_with(".x.r8d.")
        );
        drop(file);
        // A file of the same process and `k` exists: the next `k` is taken.
        let (_, next) = new_file(&dir, "x.r8d").unwrap();
        assert_ne!(new, next);
        drop(Removed(Some(new.clone())));
        drop(Removed(Some(next.clone())));
        assert!(!new.exists() && !next.exists());
        assert_eq!(fs::read(&path).unwrap(), b"before");
        assert_eq!(open_file(&dir).err(), Some(R8dError::NotFile));
        assert_eq!(open_file(&path).err(), Some(R8dError::Magic));
        fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn the_form_byte_reads_back_and_refuses_bits_outside_its_kind() {
        let kinds = [
            ColumnKind::Logical,
            ColumnKind::Integer,
            ColumnKind::Double,
            ColumnKind::Character,
            ColumnKind::Date,
            ColumnKind::DateTime,
            ColumnKind::CivilDatetime,
            ColumnKind::Factor { ordered: false },
            ColumnKind::Factor { ordered: true },
        ];
        for kind in kinds {
            let f = Form::of(kind);
            assert_eq!(Form::of_byte(f.byte()), Some(f));
        }
        let f = Form {
            kind: ColumnKind::DateTime,
            integers: true,
            zone_unstated: true,
        };
        assert_eq!(Form::of_byte(f.byte()), Some(f));
        // An ordered bit on a double, the integer bit on a text, the zone bit
        // on a date, and a high bit.
        for b in [0x0a, 0x13, 0x24, 0x40, 0x80] {
            assert_eq!(Form::of_byte(b), None, "byte {b:#x}");
        }
    }
}
