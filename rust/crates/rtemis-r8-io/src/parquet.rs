//! Parquet files: the stored cells of their columns, and a table written as one.
//!
//! A column of a file is read as [`Stored`] cells: BOOLEAN as logicals; INT32,
//! INT64, and the integer logical types as whole numbers; FLOAT and DOUBLE as doubles;
//! STRING, ENUM, JSON, and UUID as quoted texts; DATE as dates; TIMESTAMP as
//! date-times, those not adjusted to UTC as clock readings; DECIMAL of scale 0 as
//! whole numbers and of another scale as doubles. A column of another type, or a
//! nested or repeated column, does not read: a file is refused as it opens where a
//! read would take such a column, with every one named ([`ParquetError::Columns`]),
//! and a read can name the others ([`Parquet::open_columns()`]).

use std::collections::{HashMap, HashSet};
use std::fmt;
use std::fs::File;
use std::io::Write;
use std::ops::Range;
use std::sync::Arc;

use parquet::basic::{
    ColumnOrder, Compression, ConvertedType, Encoding, EncodingMask, LogicalType, Repetition,
    SortOrder, TimeUnit, TimestampType, Type as PhysicalType,
};
use parquet::column::page::Page;
use parquet::column::reader::{ColumnReader, ColumnReaderImpl};
use parquet::column::writer::ColumnWriter;
use parquet::data_type::{ByteArray, DataType, FixedLenByteArray};
use parquet::file::metadata::{ColumnChunkMetaData, KeyValue};
use parquet::file::properties::WriterProperties;
use parquet::file::reader::{FileReader, SerializedFileReader};
use parquet::file::statistics::Statistics;
use parquet::file::writer::SerializedFileWriter;
use parquet::schema::types::{ColumnDescriptor, Type};
use rtemis_r8::diagnostic::tables::IndexRefusal;
use rtemis_r8::ir::Logic;
use rtemis_r8::memory::{MemoryLimit, MemoryRefusal, Need, bytes, try_reserve};
use rtemis_r8::message::group_digits;
use rtemis_r8::problem::ArrowType;
use rtemis_r8::progress;
use rtemis_r8::rules::{CellBounds, Scalar};

use crate::arrow_schema::{self, marked_factors};
use crate::factors::{FactorNote, StatedLevels, levels_in_order};
use crate::kept::RowsKept;
use crate::load::unread_text;
use crate::memory::{self as need, MemoryRefused, ReadMemory, Source};
use crate::read::{MISSING_DATETIME, MISSING_INTEGER, StoredColumn, read_stored_columns};
use crate::records::IoRefusal;
use crate::{
    Categoricals, ColumnSpec, ColumnsRead, Header, Kind, ReadError, ReadOptions, Stored,
    is_missing_double,
};

/// A file that does not read, or a column of it.
#[derive(Debug, Clone)]
#[non_exhaustive]
pub enum ParquetError {
    /// The file is not Parquet, or is damaged: the message of the reader.
    File(String),
    /// A read of columns whose type has no r8 kind: the refusal
    /// `file_unreadable` that [`crate::records::columns_unread_record()`] words.
    Columns(ColumnsUnread),
    /// A choice of columns that names one that the file lacks, one that two columns
    /// of the file have, or one twice.
    Choice(Box<IndexRefusal>),
    /// A read whose need of memory the limit refuses, or an allocation of it
    /// that the allocator refused: the refusal `read_memory`.
    Memory(Box<MemoryRefused>),
}

pub use crate::records::{ColumnsUnread, UnreadColumn};

impl fmt::Display for ParquetError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ParquetError::File(m) => f.write_str(m),
            ParquetError::Columns(c) => {
                let d = crate::records::columns_unread_record(c, &rtemis_r8::problem::Neutral);
                f.write_str(&d.headline)
            }
            ParquetError::Choice(r) => {
                f.write_str(&r.record(&rtemis_r8::problem::Neutral).headline)
            }
            ParquetError::Memory(m) => {
                use rtemis_r8::diagnostic::Refusal;
                f.write_str(&m.headline(&rtemis_r8::problem::Neutral))
            }
        }
    }
}

impl std::error::Error for ParquetError {}

impl From<parquet::errors::ParquetError> for ParquetError {
    fn from(e: parquet::errors::ParquetError) -> Self {
        use parquet::errors::ParquetError::External;
        let of_file = match &e {
            External(of) => of.downcast_ref::<std::io::Error>(),
            _ => None,
        };
        ParquetError::File(of_file.map_or_else(|| e.to_string(), unread_text))
    }
}

/// A column that does not read: the file's error, or an allocation that the
/// allocator refused.
enum StockError {
    Parquet(ParquetError),
    Memory(MemoryRefusal),
}

impl From<ParquetError> for StockError {
    fn from(e: ParquetError) -> Self {
        StockError::Parquet(e)
    }
}

impl From<parquet::errors::ParquetError> for StockError {
    fn from(e: parquet::errors::ParquetError) -> Self {
        StockError::Parquet(e.into())
    }
}

impl From<MemoryRefusal> for StockError {
    fn from(e: MemoryRefusal) -> Self {
        StockError::Memory(e)
    }
}

/// The bytes of a value of the physical type `p` in memory.
fn value_bytes(p: PhysicalType) -> u64 {
    (match p {
        PhysicalType::BOOLEAN => std::mem::size_of::<bool>(),
        PhysicalType::INT32 => std::mem::size_of::<i32>(),
        PhysicalType::INT64 => std::mem::size_of::<i64>(),
        PhysicalType::INT96 => 12,
        PhysicalType::FLOAT => std::mem::size_of::<f32>(),
        PhysicalType::DOUBLE => std::mem::size_of::<f64>(),
        PhysicalType::BYTE_ARRAY => std::mem::size_of::<ByteArray>(),
        PhysicalType::FIXED_LEN_BYTE_ARRAY => std::mem::size_of::<FixedLenByteArray>(),
    }) as u64
}

/// How the values of a column are read.
#[derive(Debug, Clone, Copy, PartialEq)]
enum Of {
    Logical,
    /// An INT32; `signed` is false for an unsigned one.
    Int32 {
        signed: bool,
    },
    /// An INT64; `signed` is false for an unsigned one.
    Int64 {
        signed: bool,
    },
    /// The two bytes of a FLOAT16, whose every value is a double.
    Half,
    Float,
    Double,
    /// A column of nulls alone, of the logical type UNKNOWN, whose physical type says
    /// nothing.
    Null,
    /// A text of UTF-8.
    Text,
    Uuid,
    Date,
    /// A timestamp, in units of `per_second`, adjusted to UTC or a clock reading.
    Timestamp {
        per_second: i64,
        utc: bool,
    },
    /// A decimal of the stored physical type, with its scale.
    Decimal {
        scale: i32,
    },
}

/// The values of a column, without its nulls, and whether each cell has one.
enum Values {
    Bool(Vec<bool>),
    Int32(Vec<i32>),
    Int64(Vec<i64>),
    Float(Vec<f32>),
    Double(Vec<f64>),
    Bytes(Vec<ByteArray>),
    Fixed(Vec<FixedLenByteArray>),
}

/// The cells of a column as they are stored.
struct Stock {
    of: Of,
    values: Values,
    /// The place in `values` of each cell, or `None` for a null.
    at: Vec<Option<u32>>,
    /// Whether the timestamps hold a fraction of a microsecond.
    sub_micros: bool,
    /// The levels of a column that the file marks as a factor, where the read takes them.
    levels: Option<StatedLevels>,
    /// The rows of the file whose cells these are, by row group, where the column is read
    /// for some of its rows; `None` for every row.
    part: Option<Vec<Range<u64>>>,
}

/// A Parquet file, and the columns that a read of it takes.
pub struct Parquet {
    reader: Arc<SerializedFileReader<File>>,
    header: Header,
    /// The column of the file's values of each column taken, which a nested column
    /// before it moves away from its place in the header.
    leaves: Vec<usize>,
    /// How the values of each column taken are read.
    of: Vec<Of>,
    /// Whether the levels are ordered of each column taken that the file marks as a factor
    /// ([`crate::arrow_schema`]).
    marks: Vec<Option<bool>>,
}

impl Parquet {
    /// Opens a file for a read of every column ([`Parquet::open_columns()`]).
    pub fn open(path: &str) -> Result<Parquet, ParquetError> {
        Parquet::open_columns(path, None)
    }

    /// `(path, columns) -> file`: opens a file and reads its schema, for a read of the
    /// columns that `columns` names, in the order given, or of every column. A column of
    /// these that r8 does not read, a nested group, a repeated field, or a column of a
    /// type without an r8 kind (`of()`), refuses the file, with every such column and
    /// the names of those that read ([`ParquetError::Columns`]). A choice is refused as
    /// [`ParquetError::Choice`] states.
    pub fn open_columns(path: &str, columns: Option<&[String]>) -> Result<Parquet, ParquetError> {
        Parquet::open_for(path, columns, None)
    }

    /// [`Parquet::open_columns()`], with the columns of the file that `condition` reads after
    /// those of `columns`, for [`Parquet::rows_where()`].
    pub fn open_for(
        path: &str,
        columns: Option<&[String]>,
        condition: Option<&Logic>,
    ) -> Result<Parquet, ParquetError> {
        let file = File::open(path).map_err(|e| ParquetError::File(unread_text(&e)))?;
        let reader = SerializedFileReader::new(file)?;
        let schema = reader.metadata().file_metadata().schema_descr_ptr();
        let fields = schema.root_schema().get_fields();
        // The leaf column of each field that is no group, which holds its values.
        let mut leaf = vec![None; fields.len()];
        for k in 0..schema.num_columns() {
            let root = schema.get_column_root_idx(k);
            if !fields[root].is_group() {
                leaf[root] = Some(k);
            }
        }
        let names = fields.iter().map(|f| f.name().to_string()).collect();
        let mut header = Header::new(names);
        if let Some(columns) = columns {
            header.choose(columns).map_err(ParquetError::Choice)?;
            header
                .for_condition(condition)
                .map_err(ParquetError::Choice)?;
        }
        let taken = header.names().len();
        let mut leaves = Vec::with_capacity(taken);
        let mut kinds = Vec::with_capacity(taken);
        let mut unread = Vec::new();
        for (k, name) in header.names().iter().enumerate() {
            let (field, leaf) = (&fields[header.place(k)], leaf[header.place(k)]);
            let repeated = field.get_basic_info().has_repetition()
                && field.get_basic_info().repetition() == Repetition::REPEATED;
            let nested = |form: &str| Err((form.to_string(), ArrowType::Nested));
            let found = match leaf {
                _ if repeated => nested("lists"),
                Some(leaf) => of(schema.column(leaf).as_ref()).map(|of| (leaf, of)),
                None => nested("lists or records"),
            };
            match found {
                Ok((leaf, of)) => {
                    leaves.push(leaf);
                    kinds.push(of);
                }
                Err((form, arrow)) => unread.push(UnreadColumn {
                    name: name.clone(),
                    form,
                    arrow,
                }),
            }
        }
        if !unread.is_empty() {
            let is_unread: HashSet<&str> = unread.iter().map(|u| &*u.name).collect();
            let read = header.names().iter().filter(|n| !is_unread.contains(&***n));
            return Err(ParquetError::Columns(ColumnsUnread {
                file: path.to_string(),
                read: read.cloned().collect(),
                is_chosen: header.is_chosen(),
                unread,
            }));
        }
        let mut file = Parquet {
            reader: Arc::new(reader),
            header,
            leaves,
            of: kinds,
            marks: Vec::new(),
        };
        let marked = file.key(arrow_schema::KEY).map(marked_factors);
        let marked = marked.flatten().unwrap_or_default();
        let mark = |(name, of): (&String, &Of)| {
            let mark = marked.get(name).copied();
            mark.filter(|_| *of == Of::Text)
        };
        file.marks = file.header().iter().zip(&file.of).map(mark).collect();
        Ok(file)
    }

    /// The file, of which a read takes the columns at `columns` of those of this one.
    pub fn only(&self, columns: &[usize]) -> Parquet {
        Parquet {
            reader: self.reader.clone(),
            header: self.header.only(columns),
            leaves: columns.iter().map(|&k| self.leaves[k]).collect(),
            of: columns.iter().map(|&k| self.of[k]).collect(),
            marks: columns.iter().map(|&k| self.marks[k]).collect(),
        }
    }

    /// The text of the key `key` of the file's key-value metadata, such as the
    /// key `r8` of a table's descriptor; `None` where the file holds no such key,
    /// or holds it without a value.
    pub fn key(&self, key: &str) -> Option<&str> {
        self.reader
            .metadata()
            .file_metadata()
            .key_value_metadata()?
            .iter()
            .find(|kv| kv.key == key)?
            .value
            .as_deref()
    }

    /// The names of the columns that a read takes.
    pub fn header(&self) -> &[String] {
        self.header.names()
    }

    /// The columns of the file, and those that a read takes.
    pub fn columns(&self) -> &Header {
        &self.header
    }

    /// The number of rows.
    pub fn rows(&self) -> u64 {
        self.reader.metadata().file_metadata().num_rows().max(0) as u64
    }

    /// The cells, as the columns of `specs`, one for each name of the header,
    /// without a limit of memory but the address space
    /// ([`Parquet::read_within()`]). A cell that does not read is an error,
    /// [`ReadError::Incomplete`].
    ///
    /// # Panics
    ///
    /// Where `specs` has another length than the header.
    pub fn read(
        &self,
        specs: &[ColumnSpec],
        options: &ReadOptions,
    ) -> Result<ColumnsRead, ReadError> {
        let mut memory =
            ReadMemory::new(MemoryLimit::Unlimited, "R8::read_table", "", Source::File);
        self.read_within(specs, options, &mut memory)
    }

    /// The need of the stored cells that a read holds at once, from the file's metadata,
    /// checked before they are read: those of the column that needs the most, since a
    /// column is freed before the next one is read. A column needs its values in memory,
    /// the number of values of its column chunks at the width of its physical type; for
    /// byte arrays, the uncompressed bytes of the chunks, whose pages its values hold; the
    /// place of each cell, 8 bytes a row; and the definition level of each, 2 bytes a row.
    pub fn stored_need(&self) -> Need {
        let columns = 0..self.leaves.len();
        let most = columns.map(|k| self.stored_bytes(k, |_| true)).max();
        Need::default().part(need::STORED, most.unwrap_or(0))
    }

    /// The rows of the file that each row group holds, in order.
    pub(crate) fn groups(&self) -> Vec<Range<u64>> {
        let mut start = 0u64;
        let groups = self.reader.metadata().row_groups().iter();
        groups
            .map(|g| {
                let rows = start..start.saturating_add(g.num_rows().max(0) as u64);
                start = rows.end;
                rows
            })
            .collect()
    }

    /// Whether the kind of the column `taken` that a read of a whole file as `spec` states
    /// follows from its cells, so that a read of some rows reads the others too: a factor
    /// of the texts that occur; texts that are read by their grammar, sampled, or read as
    /// categorical where few are distinct; timestamps of nanoseconds, which are texts
    /// where one holds a fraction of a microsecond; clock readings that a zone reads; and
    /// whole numbers and timestamps whose range the statistics of the row groups leave
    /// open ([`Parquet::is_within()`]); and a column marked as a factor whose lists of levels
    /// may not hold every cell ([`Parquet::is_listed()`]), or make no factor. The kind of
    /// every other column is that of its type.
    pub(crate) fn reads_every_cell(
        &self,
        taken: usize,
        spec: &ColumnSpec,
        options: &ReadOptions,
    ) -> bool {
        let of = self.of[taken];
        if let Of::Timestamp { per_second, .. } = of
            && per_second > 1_000_000
        {
            return true;
        }
        if let Some(is_ordered) = self.marks[taken].filter(|_| spec.takes_levels()) {
            if !self.is_listed(taken) {
                return true;
            }
            // Lists that differ make no ordered factor.
            if !is_ordered || self.reader.num_row_groups() == 1 {
                return false;
            }
        }
        let is_smart = match spec.kind {
            Kind::FactorOpen { .. } => return true,
            Kind::Infer => false,
            Kind::Smart => true,
            _ => return false,
        };
        let is_text = matches!(of, Of::Text | Of::Uuid);
        if options.categoricals != Categoricals::default() && (is_text || spec.declared) {
            return true;
        }
        match of {
            Of::Text | Of::Uuid => is_smart || spec.infer_texts,
            Of::Logical | Of::Null | Of::Half | Of::Float | Of::Double | Of::Date => false,
            Of::Decimal { scale } => scale == 0,
            Of::Int32 { signed: false } | Of::Int64 { signed: false } => true,
            Of::Int32 { signed: true } | Of::Int64 { signed: true } => {
                !self.is_within(taken, i64::from(i32::MAX))
            }
            Of::Timestamp { utc: false, .. } if options.zone.is_some() => true,
            Of::Timestamp { per_second, .. } => {
                let most = rtemis_r8::access::POSIXCT_MICROS;
                !self.is_within(taken, most / (1_000_000 / per_second))
            }
        }
    }

    /// The statistics of `chunk`, a chunk of the file's column `k`; `None` where the file
    /// states none, or an order of the column that the reader does not know.
    fn statistics<'m>(&self, chunk: &'m ColumnChunkMetaData, k: usize) -> Option<&'m Statistics> {
        let order = self.reader.metadata().file_metadata().column_order(k);
        let known = !matches!(order, ColumnOrder::UNKNOWN);
        chunk.statistics().filter(|_| known)
    }

    /// The bounds of the cells of the column `taken`, read as `spec` states, in the row
    /// group `group`, from the statistics of the file, which a writer computes over the
    /// values that it stores.
    ///
    /// The count of nulls is taken as stated. A least and a greatest value are taken
    /// - of whole numbers, dates, and timestamps, whose deprecated bounds are in the order of
    ///   signed numbers too;
    /// - of logicals, of FLOAT, and of DOUBLE, from the bounds with an order alone, and none
    ///   where one is `NaN`: the bounds leave the `NaN` values out;
    /// - of texts, from bounds in the order of their bytes that the file marks as exact, and
    ///   none of a text that can be cut short.
    ///
    /// Nothing is known of unsigned numbers, FLOAT16, decimals, UUIDs, and timestamps of nanoseconds,
    /// nor of a column whose texts `recode` reads as other values.
    pub(crate) fn bounds(&self, group: usize, taken: usize, spec: &ColumnSpec) -> CellBounds {
        let (k, of) = (self.leaves[taken], self.of[taken]);
        let chunk = self.reader.metadata().row_group(group).column(k);
        let Some(statistics) = self.statistics(chunk, k) else {
            return CellBounds::default();
        };
        if !spec.recode.is_empty() {
            return CellBounds::default();
        }
        let nulls = statistics.null_count_opt();
        if nulls.is_some() && nulls == u64::try_from(chunk.num_values()).ok() {
            return CellBounds::all_missing();
        }
        // The codes of a missing cell that every read takes are nulls in a Parquet file.
        let mut codes = spec.missing.iter().chain(&spec.missing_here);
        let no_codes = codes.all(|c| c.is_empty() || c == "NA");
        let has_missing = match nulls {
            Some(n) if n > 0 => Some(true),
            Some(_) if no_codes => Some(false),
            _ => None,
        };
        let whole = || match statistics {
            Statistics::Int32(s) => Some((i64::from(*s.min_opt()?), i64::from(*s.max_opt()?))),
            Statistics::Int64(s) => Some((*s.min_opt()?, *s.max_opt()?)),
            _ => None,
        };
        let is_ordered = !statistics.is_min_max_deprecated();
        let ends = |x: Option<(i64, i64)>, of: &dyn Fn(i64) -> Option<Scalar>| {
            let (least, greatest) = x?;
            Some((of(least)?, of(greatest)?))
        };
        let number = |x: f64| (!x.is_nan()).then_some(Scalar::Num(x));
        let text = |t: &ByteArray| Some(Scalar::Str(std::str::from_utf8(t.data()).ok()?.into()));
        let order = self.reader.metadata().file_metadata().column_order(k);
        let range = match (of, statistics) {
            (Of::Int32 { signed: true } | Of::Int64 { signed: true }, _) => {
                ends(whole(), &|v| Some(Scalar::Num(v as f64)))
            }
            (Of::Date, _) => ends(whole(), &|v| Some(Scalar::Date(v))),
            (Of::Timestamp { per_second, utc }, _) if per_second <= 1_000_000 => {
                let micros = |v: i64| v.checked_mul(1_000_000 / per_second);
                let of = if utc { Scalar::DateTime } else { Scalar::Civil };
                ends(whole(), &|v| micros(v).map(of))
            }
            (Of::Logical, Statistics::Boolean(s)) if is_ordered => {
                let ends = s.min_opt().zip(s.max_opt());
                ends.map(|(a, b)| (Scalar::Bool(*a), Scalar::Bool(*b)))
            }
            (Of::Float, Statistics::Float(s)) if is_ordered => {
                let ends = s.min_opt().zip(s.max_opt());
                ends.and_then(|(a, b)| Some((number(f64::from(*a))?, number(f64::from(*b))?)))
            }
            (Of::Double, Statistics::Double(s)) if is_ordered => {
                let ends = s.min_opt().zip(s.max_opt());
                ends.and_then(|(a, b)| Some((number(*a)?, number(*b)?)))
            }
            (Of::Text, Statistics::ByteArray(s))
                if s.min_is_exact()
                    && s.max_is_exact()
                    && matches!(order, ColumnOrder::TYPE_DEFINED_ORDER(SortOrder::UNSIGNED)) =>
            {
                let ends = s.min_opt().zip(s.max_opt());
                ends.and_then(|(a, b)| Some((text(a)?, text(b)?)))
            }
            _ => None,
        };
        match range {
            Some((least, greatest)) => CellBounds::between(least, greatest).missing(has_missing),
            None => CellBounds::default().missing(has_missing),
        }
    }

    /// Whether the statistics of every row group put each value of the column `taken`, of
    /// INT32 or INT64 in the order of signed numbers, from `-most` to `most`. A group
    /// without a value is within it. A bound marked inexact still bounds the values, and
    /// the deprecated bounds are in the order of signed numbers; a group that lacks a
    /// bound leaves the range open.
    fn is_within(&self, taken: usize, most: i64) -> bool {
        let k = self.leaves[taken];
        self.reader.metadata().row_groups().iter().all(|g| {
            let chunk = g.column(k);
            let Some(statistics) = self.statistics(chunk, k) else {
                return false;
            };
            let bounds = match statistics {
                Statistics::Int32(s) => {
                    let of = |v: Option<&i32>| v.map(|v| i64::from(*v));
                    (of(s.min_opt()), of(s.max_opt()))
                }
                Statistics::Int64(s) => (s.min_opt().copied(), s.max_opt().copied()),
                _ => (None, None),
            };
            match bounds {
                (Some(least), Some(greatest)) => -most <= least && greatest <= most,
                _ => {
                    let cells = u64::try_from(chunk.num_values()).ok();
                    cells.is_some() && statistics.null_count_opt() == cells
                }
            }
        })
    }

    /// The bytes of the stored cells of the column `taken` of those that a read takes, as
    /// [`Parquet::stored_need()`] counts them, in the row groups that `is_read` names by
    /// their places.
    fn stored_bytes(&self, taken: usize, is_read: impl Fn(usize) -> bool) -> u64 {
        let k = self.leaves[taken];
        let meta = self.reader.metadata();
        let column = meta.file_metadata().schema_descr().column(k);
        let p = column.physical_type();
        let holds_bytes = matches!(
            p,
            PhysicalType::BYTE_ARRAY | PhysicalType::FIXED_LEN_BYTE_ARRAY
        );
        let cell = if column.max_def_level() > 0 { 10 } else { 8 };
        let groups = meta.row_groups().iter().enumerate();
        let groups = groups.filter(|(g, _)| is_read(*g)).map(|(_, group)| group);
        groups.fold(0u64, |total, g| {
            let c = g.column(k);
            let total = total.saturating_add(bytes(g.num_rows().max(0) as u64, cell));
            let values = bytes(c.num_values().max(0) as u64, value_bytes(p));
            let pages = if holds_bytes {
                c.uncompressed_size().max(0) as u64
            } else {
                0
            };
            total.saturating_add(values).saturating_add(pages)
        })
    }

    /// The cells, as the columns of `specs`, one for each name of the header,
    /// under the memory of the read `memory`. A column is read from the file,
    /// built, and its stored cells freed before the next one is read. The need of the
    /// columns, with the most stored cells held at once ([`Parquet::stored_need()`]), is
    /// admitted before the first one is read, and again with the exact bytes of the texts
    /// so far before each column that holds texts is built ([`crate::memory`]). A column
    /// whose kind
    /// is inferred and that has no value has the kind of its type. A string
    /// `""` or `"NA"` is a text in a column of text or of a factor: the file's nulls are its
    /// missing cells, and `missing_if_quoted` is an option of delimited texts. Another string of
    /// [`ColumnSpec::missing`] is a missing cell.
    ///
    /// # Panics
    ///
    /// Where `specs` has another length than the header.
    pub fn read_within(
        &self,
        specs: &[ColumnSpec],
        options: &ReadOptions,
        memory: &mut ReadMemory,
    ) -> Result<ColumnsRead, ReadError> {
        self.read_rows_within(specs, options, memory, None)
    }

    /// [`Parquet::read_within()`] of the rows `kept` alone, where it is given: the result
    /// is the whole read cut to those rows, with the kind, the levels, and the zone of
    /// each column those of the whole column. Of a column whose kind follows from its type
    /// or its statistics, the row groups that hold a row kept are read, and of another one
    /// every row group ([`Parquet::reads_every_cell()`]). A cell of another row that does
    /// not read refuses nothing. The rows of a message are those of the file.
    pub(crate) fn read_rows_within(
        &self,
        specs: &[ColumnSpec],
        options: &ReadOptions,
        memory: &mut ReadMemory,
        kept: Option<&RowsKept>,
    ) -> Result<ColumnsRead, ReadError> {
        assert_eq!(specs.len(), self.of.len(), "one column for each name");
        let options = &ReadOptions {
            has_nulls: true,
            ..options.clone().missing_if_quoted(false)
        };
        let of_file = self.rows();
        if let Some(kept) = kept {
            assert_eq!(kept.of_file(), of_file, "the rows of the file");
        }
        let rows = kept.map_or(of_file, RowsKept::count);
        // The rows kept, for each column that is read for them alone.
        let parts: Vec<Option<&RowsKept>> = specs
            .iter()
            .enumerate()
            .map(|(k, spec)| kept.filter(|_| !self.reads_every_cell(k, spec, options)))
            .collect();
        let groups = self.groups();
        let stored_bytes = |k: usize| {
            self.stored_bytes(k, |g| {
                parts[k].is_none_or(|kept| kept.holds_any(groups[g].clone()))
            })
        };
        // A column that reads every row of the file for some of them is built whole
        // before it is cut.
        let uncut = match kept {
            None => 0,
            Some(_) => {
                let every = specs.iter().zip(&parts).filter(|(_, part)| part.is_none());
                let bytes =
                    every.map(|(s, _)| need::columns_bytes(std::slice::from_ref(s), of_file));
                bytes.max().unwrap_or(0)
            }
        };
        let columns = self.of.len() as u64;
        let refused = |r| ReadError::Parquet(ParquetError::Memory(r));
        let columns_need = |stored: u64, texts: u64| {
            Need::default()
                .part(need::STORED, stored)
                .part(
                    need::COLUMNS,
                    need::columns_bytes(specs, rows).saturating_add(uncut),
                )
                .part(need::TEXTS, texts)
        };
        let most = (0..specs.len()).map(stored_bytes).max().unwrap_or(0);
        memory
            .admit(&columns_need(most, 0), rows, columns)
            .map_err(refused)?;
        let mut texts = 0u64;
        let mut factors = Vec::new();
        let column = |k: usize| {
            let mut stock = self
                .stock(k, kept, parts[k].is_none())
                .map_err(|e| match e {
                    StockError::Parquet(e) => ReadError::Parquet(e),
                    StockError::Memory(e) => refused(Box::new(memory.refused(e, rows, columns))),
                })?;
            let admit = &mut |lists: u64| {
                let need = columns_need(stored_bytes(k), texts.saturating_add(lists));
                memory
                    .admit(&need, rows, columns)
                    .map_err(ParquetError::Memory)
            };
            self.take_levels(k, &mut stock, &specs[k], &mut factors, admit)
                .map_err(ReadError::Parquet)?;
            let of_column = stock.text_bytes(&specs[k]);
            if of_column > 0 {
                texts = texts.saturating_add(of_column);
                let need = columns_need(stored_bytes(k), texts);
                memory.admit(&need, rows, columns).map_err(refused)?;
            }
            Ok(stock)
        };
        let read = read_stored_columns(specs, of_file, kept, column, options);
        let mut read = read.map_err(|e| match e {
            ReadError::Memory(m) => refused(Box::new(memory.refused(m, rows, columns))),
            e => e,
        })?;
        read.factors = factors;
        Ok(read)
    }

    /// Gives `stock`, the cells of the column `taken`, the levels that the file states, where
    /// the file marks the column as a factor and `spec` takes them, and adds to `notes` what
    /// the read states of it. `admit` is that of [`Parquet::levels()`].
    fn take_levels(
        &self,
        taken: usize,
        stock: &mut Stock,
        spec: &ColumnSpec,
        notes: &mut Vec<(usize, FactorNote)>,
        admit: &mut dyn FnMut(u64) -> Result<(), ParquetError>,
    ) -> Result<(), ParquetError> {
        let Some(is_ordered) = self.marks[taken].filter(|_| spec.takes_levels()) else {
            return Ok(());
        };
        let found = self.levels(taken, is_ordered, admit)?;
        let is_listed = self.is_listed(taken);
        let found =
            found.and_then(
                |levels| match !is_listed && stock.holds_other(&levels.levels) {
                    true => Err(FactorNote::NoLevels { is_empty: false }),
                    false => Ok(levels),
                },
            );
        match found {
            Ok(levels) => {
                notes.extend(levels.note(spec).map(|note| (taken, note)));
                stock.levels = Some(levels);
            }
            // An open factor that a type declares has the levels of its cells.
            Err(_) if spec.declared => {}
            Err(note) => notes.push((taken, note)),
        }
        Ok(())
    }

    /// Whether the lists of levels of the column `taken` hold every cell of it: each column
    /// chunk with a value stores all its values by their places in its list, as its
    /// statistics of pages state.
    fn is_listed(&self, taken: usize) -> bool {
        let k = self.leaves[taken];
        self.reader.metadata().row_groups().iter().all(|g| {
            let chunk = g.column(k);
            let nulls = chunk.statistics().and_then(Statistics::null_count_opt);
            let by_place = |mask: &EncodingMask| {
                mask.is_only(Encoding::RLE_DICTIONARY) || mask.is_only(Encoding::PLAIN_DICTIONARY)
            };
            (nulls.is_some() && nulls == u64::try_from(chunk.num_values()).ok())
                || chunk.page_encoding_stats_mask().is_some_and(by_place)
        })
    }

    /// The levels of the column `taken`, which the file marks as a factor: the list that each
    /// row group of the file states, unused levels included. Lists that differ give the
    /// levels of an unordered factor in the order in which the file first holds them, and
    /// none of an ordered one. The list is the same for a read of some rows, which reads the
    /// lists of the other row groups too. `admit` takes the most bytes that the lists read
    /// so far and the next one need, before that one is read and before it is split into its
    /// texts, and refuses those above the limit of the memory.
    pub(crate) fn levels(
        &self,
        taken: usize,
        is_ordered: bool,
        admit: &mut dyn FnMut(u64) -> Result<(), ParquetError>,
    ) -> Result<Result<StatedLevels, FactorNote>, ParquetError> {
        let mut levels: Vec<String> = Vec::new();
        let mut held: HashSet<String> = HashSet::new();
        let mut differ = false;
        // A level is held twice, each with its header.
        const LEVEL: u64 = 2 * std::mem::size_of::<String>() as u64;
        let mut bytes_held = 0u64;
        for g in 0..self.reader.num_row_groups() {
            let group = self.reader.get_row_group(g)?;
            let chunk = group.metadata().column(self.leaves[taken]);
            let of_chunk = chunk.uncompressed_size().max(0) as u64;
            admit(bytes_held.saturating_add(of_chunk))?;
            let mut pages = group.get_column_page_reader(self.leaves[taken])?;
            let Some(Page::DictionaryPage {
                buf, num_values, ..
            }) = pages.get_next_page()?
            else {
                continue;
            };
            // Each text takes 4 bytes of the page or more.
            let (page, count) = (buf.len() as u64, u64::from(num_values));
            let texts = bytes(
                count.min(page / 4),
                LEVEL + std::mem::size_of::<&str>() as u64,
            );
            admit(bytes_held.saturating_add(page * 3).saturating_add(texts))?;
            let Some(list) = texts_of_page(&buf, num_values) else {
                return Ok(Err(FactorNote::NoLevels { is_empty: false }));
            };
            // The list of a row group without a value can be empty.
            if list.is_empty() || list == levels {
                continue;
            }
            if is_ordered && !levels.is_empty() {
                let lists = [levels_in_order(&levels), levels_in_order(&list)];
                return Ok(Err(FactorNote::OrdersDiffer { lists }));
            }
            differ |= !levels.is_empty();
            for level in list {
                progress::tick();
                if held.insert(level.to_string()) {
                    bytes_held += LEVEL + 2 * level.len() as u64;
                    levels.push(level.to_string());
                }
            }
        }
        Ok(match levels.is_empty() {
            true => Err(FactorNote::NoLevels {
                is_empty: self.rows() == 0,
            }),
            false => Ok(StatedLevels {
                levels,
                is_ordered,
                differ,
            }),
        })
    }

    /// `(file, specs) -> refusal`: that of a type whose ordered factor has levels in another
    /// order than the ordered factor of the file, by which every comparison would turn. A read
    /// by a descriptor, whose levels are those of the table, asks for none. The lists of the
    /// file are read under the memory of the read `memory`.
    pub fn order_refusal(
        &self,
        specs: &[ColumnSpec],
        memory: &mut ReadMemory,
    ) -> Result<Option<Box<IoRefusal>>, ParquetError> {
        for (k, spec) in specs.iter().enumerate() {
            let Kind::Factor {
                levels,
                ordered: true,
            } = &spec.kind
            else {
                continue;
            };
            if self.marks[k] != Some(true) || !spec.declared {
                continue;
            }
            let Ok(stated) = self.levels(k, true, &mut |lists| self.admit_lists(lists, memory))?
            else {
                continue;
            };
            let place: HashMap<&str, usize> =
                (levels.iter().map(String::as_str)).zip(0..).collect();
            let places = stated.levels.iter().filter_map(|l| place.get(&**l));
            if !places.is_sorted() {
                return Ok(Some(Box::new(IoRefusal::OrderOfFile {
                    column: self.header()[k].clone(),
                    orders: (!spec.sensitive)
                        .then(|| [levels_in_order(&stated.levels), levels_in_order(levels)]),
                    levels: levels.len(),
                })));
            }
        }
        Ok(None)
    }

    /// Admits `lists` bytes of lists of levels, which a read holds beside no cell.
    fn admit_lists(&self, lists: u64, memory: &mut ReadMemory) -> Result<(), ParquetError> {
        let need = Need::default().part(need::TEXTS, lists);
        memory
            .admit(&need, self.rows(), self.of.len() as u64)
            .map_err(ParquetError::Memory)
    }

    /// The columns of `specs`, one for each name of the header, without a cell, as the
    /// schema types them, and a factor with the levels that the file states. The cells of a
    /// factor are read where its lists of levels may not hold them all, and no other one, so
    /// a column of timestamps whose cells hold a fraction of a microsecond, which a read
    /// gives as text, has the kind of its type. What is read is admitted by `memory`.
    ///
    /// # Panics
    ///
    /// Where `specs` has another length than the header.
    pub fn read_no_rows(
        &self,
        specs: &[ColumnSpec],
        options: &ReadOptions,
        memory: &mut ReadMemory,
    ) -> Result<ColumnsRead, ReadError> {
        assert_eq!(specs.len(), self.of.len(), "one column for each name");
        let mut factors = Vec::new();
        let column = |k: usize| {
            let is_read = self.marks[k].is_some() && specs[k].takes_levels() && !self.is_listed(k);
            let stored = match is_read {
                true => self.stored_bytes(k, |_| true),
                false => 0,
            };
            let admit = &mut |lists: u64| self.admit_lists(stored.saturating_add(lists), memory);
            admit(0).map_err(ReadError::Parquet)?;
            let mut stock = match is_read {
                true => self.stock(k, None, true).map_err(|e| match e {
                    StockError::Parquet(e) => ReadError::Parquet(e),
                    StockError::Memory(e) => ReadError::Memory(e),
                })?,
                false => Stock::empty(self.of[k]),
            };
            self.take_levels(k, &mut stock, &specs[k], &mut factors, admit)
                .map_err(ReadError::Parquet)?;
            Ok(Stock {
                levels: stock.levels,
                ..Stock::empty(self.of[k])
            })
        };
        let mut read = read_stored_columns(specs, 0, None, column, options)?;
        read.factors = factors;
        Ok(read)
    }

    /// The cells of the column `taken` of a read, in every row group where `is_every`, and
    /// otherwise in those that hold a row of `kept`, its values and its definition levels
    /// reserved by `try_reserve_exact()` from the counts of its column chunks.
    fn stock(
        &self,
        taken: usize,
        kept: Option<&RowsKept>,
        is_every: bool,
    ) -> Result<Stock, StockError> {
        let (k, of) = (self.leaves[taken], self.of[taken]);
        let mut groups: Vec<(usize, Range<u64>)> = self.groups().into_iter().enumerate().collect();
        let part = kept.filter(|_| !is_every);
        if let Some(kept) = part {
            groups.retain(|(_, rows)| kept.holds_any(rows.clone()));
        }
        let mut defs: Vec<i16> = Vec::new();
        let mut values = match self
            .reader
            .metadata()
            .file_metadata()
            .schema_descr()
            .column(k)
            .physical_type()
        {
            PhysicalType::BOOLEAN => Values::Bool(Vec::new()),
            PhysicalType::INT32 => Values::Int32(Vec::new()),
            PhysicalType::INT64 => Values::Int64(Vec::new()),
            PhysicalType::FLOAT => Values::Float(Vec::new()),
            PhysicalType::DOUBLE => Values::Double(Vec::new()),
            PhysicalType::BYTE_ARRAY => Values::Bytes(Vec::new()),
            PhysicalType::FIXED_LEN_BYTE_ARRAY => Values::Fixed(Vec::new()),
            PhysicalType::INT96 => unreachable!("INT96 is refused"),
        };
        let meta = self.reader.metadata();
        let count: u64 = groups
            .iter()
            .map(|(g, _)| meta.row_group(*g).column(k).num_values().max(0) as u64)
            .sum();
        let count = usize::try_from(count).unwrap_or(usize::MAX);
        values.reserve(count)?;
        if meta
            .file_metadata()
            .schema_descr()
            .column(k)
            .max_def_level()
            > 0
        {
            let rows = groups
                .iter()
                .map(|(_, rows)| rows.end - rows.start)
                .sum::<u64>();
            let rows = usize::try_from(rows).unwrap_or(usize::MAX);
            try_reserve(&mut defs, rows, need::STORED)?;
        }
        for (g, _) in &groups {
            let group = self.reader.get_row_group(*g)?;
            let n = group.metadata().num_rows().max(0) as usize;
            let column = group.get_column_reader(k)?;
            match (column, &mut values) {
                (ColumnReader::BoolColumnReader(r), Values::Bool(v)) => all(r, n, &mut defs, v)?,
                (ColumnReader::Int32ColumnReader(r), Values::Int32(v)) => all(r, n, &mut defs, v)?,
                (ColumnReader::Int64ColumnReader(r), Values::Int64(v)) => all(r, n, &mut defs, v)?,
                (ColumnReader::FloatColumnReader(r), Values::Float(v)) => all(r, n, &mut defs, v)?,
                (ColumnReader::DoubleColumnReader(r), Values::Double(v)) => {
                    all(r, n, &mut defs, v)?
                }
                (ColumnReader::ByteArrayColumnReader(r), Values::Bytes(v)) => {
                    all(r, n, &mut defs, v)?
                }
                (ColumnReader::FixedLenByteArrayColumnReader(r), Values::Fixed(v)) => {
                    all(r, n, &mut defs, v)?;
                }
                _ => unreachable!("the reader of a column is of its physical type"),
            }
        }
        // A value of a type that r8 does not know would read as a missing cell.
        if of == Of::Null && values.len() > 0 {
            return Err(ParquetError::File(format!(
                "the column `{}` is of the type Null, and holds a value",
                self.header()[taken]
            ))
            .into());
        }
        let max = self
            .reader
            .metadata()
            .file_metadata()
            .schema_descr()
            .column(k)
            .max_def_level();
        let mut next = 0u32;
        let at: Vec<Option<u32>> = if max == 0 {
            let n = values.len() as u32;
            (0..n).map(Some).collect()
        } else {
            defs.iter()
                .map(|&d| {
                    (d == max).then(|| {
                        next += 1;
                        next - 1
                    })
                })
                .collect()
        };
        if let Values::Bytes(v) = &values
            && matches!(of, Of::Text)
        {
            let of_file = groups.iter().flat_map(|(_, rows)| rows.clone());
            // The first row of the read whose text is not UTF-8. That of another row is
            // read as an empty text.
            let is_text = |at: &u32| std::str::from_utf8(v[*at as usize].data()).is_ok();
            let bad = of_file.zip(&at).find(|(row, at)| {
                at.is_some_and(|at| !is_text(&at)) && kept.is_none_or(|kept| kept.holds(*row))
            });
            if let Some((row, _)) = bad {
                return Err(ParquetError::File(format!(
                    "the column `{}` holds a text that is not UTF-8, in row {}",
                    self.header()[taken],
                    group_digits(row + 1)
                ))
                .into());
            }
        }
        let sub_micros = match (of, &values) {
            (Of::Timestamp { per_second, .. }, Values::Int64(v)) if per_second > 1_000_000 => {
                v.iter().any(|x| x % (per_second / 1_000_000) != 0)
            }
            _ => false,
        };
        Ok(Stock {
            of,
            values,
            at,
            sub_micros,
            levels: None,
            part: part.map(|_| groups.into_iter().map(|(_, rows)| rows).collect()),
        })
    }
}

/// Reads every value and definition level of a column chunk of `n` rows.
fn all<T: DataType>(
    mut r: ColumnReaderImpl<T>,
    n: usize,
    defs: &mut Vec<i16>,
    values: &mut Vec<T::T>,
) -> Result<(), ParquetError> {
    let mut left = n;
    while left > 0 {
        let (records, _, _) = r.read_records(left, Some(defs), None, values)?;
        if records == 0 {
            break;
        }
        left -= records;
    }
    if left > 0 {
        return Err(ParquetError::File(format!(
            "a column chunk holds {} of its {n} rows",
            n - left
        )));
    }
    Ok(())
}

impl Values {
    /// Room for `n` more values, reserved by `try_reserve_exact()`.
    fn reserve(&mut self, n: usize) -> Result<(), MemoryRefusal> {
        match self {
            Values::Bool(v) => try_reserve(v, n, need::STORED),
            Values::Int32(v) => try_reserve(v, n, need::STORED),
            Values::Int64(v) => try_reserve(v, n, need::STORED),
            Values::Float(v) => try_reserve(v, n, need::STORED),
            Values::Double(v) => try_reserve(v, n, need::STORED),
            Values::Bytes(v) => try_reserve(v, n, need::STORED),
            Values::Fixed(v) => try_reserve(v, n, need::STORED),
        }
    }

    fn len(&self) -> usize {
        match self {
            Values::Bool(v) => v.len(),
            Values::Int32(v) => v.len(),
            Values::Int64(v) => v.len(),
            Values::Float(v) => v.len(),
            Values::Double(v) => v.len(),
            Values::Bytes(v) => v.len(),
            Values::Fixed(v) => v.len(),
        }
    }
}

impl Of {
    /// The kind of the cells, whose timestamps hold a fraction of a microsecond where
    /// `sub_micros`.
    fn kind(self, sub_micros: bool) -> Kind {
        match self {
            // A column without a value is logical, as an inferred column of text is.
            Of::Logical | Of::Null => Kind::Logical,
            Of::Int32 { .. } | Of::Int64 { .. } => Kind::Integer,
            Of::Decimal { scale: 0 } => Kind::Integer,
            Of::Half | Of::Float | Of::Double | Of::Decimal { .. } => Kind::Double,
            Of::Text | Of::Uuid => Kind::Text,
            Of::Date => Kind::Date,
            Of::Timestamp { .. } if sub_micros => Kind::Text,
            Of::Timestamp { utc: true, .. } => Kind::DateTime,
            Of::Timestamp { utc: false, .. } => Kind::Civil,
        }
    }
}

/// How a column of a file is read, or its form where R8 does not read it, what its cells
/// hold: `times of day`, `binary data`, or for a type without words of its own, Parquet's
/// name of it in parentheses.
fn of(c: &ColumnDescriptor) -> Result<Of, (String, ArrowType)> {
    let p = c.physical_type();
    // The form of a column that R8 does not read, as the refusal names it, and
    // the Arrow type that arrow's reader gives it: INT96 a timestamp, and another type
    // of bytes binary.
    let refused = || {
        let bytes = matches!(
            p,
            PhysicalType::BYTE_ARRAY | PhysicalType::FIXED_LEN_BYTE_ARRAY
        );
        let arrow = match p {
            PhysicalType::INT96 => ArrowType::Timestamp,
            _ if bytes => ArrowType::Binary,
            _ => ArrowType::Other,
        };
        let form = match (c.logical_type_ref(), c.converted_type()) {
            (Some(LogicalType::Time { .. }), _)
            | (None, ConvertedType::TIME_MILLIS | ConvertedType::TIME_MICROS) => {
                return Err(("times of day".to_string(), ArrowType::Time));
            }
            _ if p == PhysicalType::INT96 => "date-times in the old INT96 form".to_string(),
            (None, ConvertedType::INTERVAL) => "lengths of time".to_string(),
            (None, ConvertedType::NONE) if bytes => "binary data".to_string(),
            (l, t) => {
                let of = l.map_or_else(|| t.to_string(), |l| format!("{l:?}"));
                let holds = if bytes {
                    "binary data"
                } else {
                    "values of another kind"
                };
                format!("{holds} ({p}, {of})")
            }
        };
        Err((form, arrow))
    };
    let decimal = || Of::Decimal {
        scale: c.type_scale(),
    };
    if let Some(l) = c.logical_type_ref() {
        return match (l, p) {
            (
                LogicalType::String | LogicalType::Enum | LogicalType::Json,
                PhysicalType::BYTE_ARRAY,
            ) => Ok(Of::Text),
            (LogicalType::Uuid, PhysicalType::FIXED_LEN_BYTE_ARRAY) => Ok(Of::Uuid),
            (LogicalType::Float16, PhysicalType::FIXED_LEN_BYTE_ARRAY) => Ok(Of::Half),
            (LogicalType::Unknown, p) if p != PhysicalType::INT96 => Ok(Of::Null),
            (LogicalType::Date, PhysicalType::INT32) => Ok(Of::Date),
            (LogicalType::Integer(i), PhysicalType::INT32) => Ok(Of::Int32 {
                signed: i.is_signed,
            }),
            (LogicalType::Integer(i), PhysicalType::INT64) => Ok(Of::Int64 {
                signed: i.is_signed,
            }),
            (
                LogicalType::Timestamp(TimestampType {
                    is_adjusted_to_u_t_c,
                    unit,
                }),
                PhysicalType::INT64,
            ) => Ok(Of::Timestamp {
                per_second: match unit {
                    TimeUnit::MILLIS => 1_000,
                    TimeUnit::MICROS => 1_000_000,
                    TimeUnit::NANOS => 1_000_000_000,
                },
                utc: *is_adjusted_to_u_t_c,
            }),
            (
                LogicalType::Decimal(_),
                PhysicalType::INT32
                | PhysicalType::INT64
                | PhysicalType::BYTE_ARRAY
                | PhysicalType::FIXED_LEN_BYTE_ARRAY,
            ) => Ok(decimal()),
            _ => refused(),
        };
    }
    match (c.converted_type(), p) {
        (ConvertedType::NONE, PhysicalType::BOOLEAN) => Ok(Of::Logical),
        (
            ConvertedType::NONE
            | ConvertedType::INT_8
            | ConvertedType::INT_16
            | ConvertedType::INT_32,
            PhysicalType::INT32,
        ) => Ok(Of::Int32 { signed: true }),
        (
            ConvertedType::UINT_8 | ConvertedType::UINT_16 | ConvertedType::UINT_32,
            PhysicalType::INT32,
        ) => Ok(Of::Int32 { signed: false }),
        (ConvertedType::NONE | ConvertedType::INT_64, PhysicalType::INT64) => {
            Ok(Of::Int64 { signed: true })
        }
        (ConvertedType::UINT_64, PhysicalType::INT64) => Ok(Of::Int64 { signed: false }),
        (ConvertedType::NONE, PhysicalType::FLOAT) => Ok(Of::Float),
        (ConvertedType::NONE, PhysicalType::DOUBLE) => Ok(Of::Double),
        (
            ConvertedType::UTF8 | ConvertedType::ENUM | ConvertedType::JSON,
            PhysicalType::BYTE_ARRAY,
        ) => Ok(Of::Text),
        (ConvertedType::DATE, PhysicalType::INT32) => Ok(Of::Date),
        (ConvertedType::TIMESTAMP_MILLIS, PhysicalType::INT64) => Ok(Of::Timestamp {
            per_second: 1_000,
            utc: true,
        }),
        (ConvertedType::TIMESTAMP_MICROS, PhysicalType::INT64) => Ok(Of::Timestamp {
            per_second: 1_000_000,
            utc: true,
        }),
        (
            ConvertedType::DECIMAL,
            PhysicalType::INT32
            | PhysicalType::INT64
            | PhysicalType::BYTE_ARRAY
            | PhysicalType::FIXED_LEN_BYTE_ARRAY,
        ) => Ok(decimal()),
        _ => refused(),
    }
}

/// The double of the bits of an IEEE 754 binary16: a sign, 5 bits of the exponent, and 10 of
/// the significand.
fn half(bits: u16) -> f64 {
    let (exponent, significand) = (i32::from(bits >> 10 & 0x1f), f64::from(bits & 0x3ff));
    let size = match exponent {
        0x1f if significand == 0.0 => f64::INFINITY,
        0x1f => f64::NAN,
        0 => significand * 2f64.powi(-24),
        _ => (1024.0 + significand) * 2f64.powi(exponent - 25),
    };
    if bits >> 15 == 1 { -size } else { size }
}

/// A whole number of a decimal's big-endian two's complement bytes.
fn unscaled_value(b: &[u8]) -> Option<i128> {
    if b.is_empty() || b.len() > 16 {
        return None;
    }
    let fill = if b[0] & 0x80 != 0 { 0xff } else { 0 };
    let mut x = [fill; 16];
    x[16 - b.len()..].copy_from_slice(b);
    Some(i128::from_be_bytes(x))
}

fn bytes_decimal(b: &[u8], scale: i32) -> Stored<'static> {
    match unscaled_value(b) {
        Some(u) => decimal(u, scale),
        None => Stored::Double(f64::NAN),
    }
}

/// The stored cell of a decimal of `scale` digits after the point.
fn decimal(v: i128, scale: i32) -> Stored<'static> {
    if scale == 0 {
        return match i64::try_from(v) {
            Ok(v) => Stored::Integer(v),
            Err(_) => Stored::Text {
                text: v.to_string().into(),
                quoted: true,
            },
        };
    }
    // The nearest double to the decimal, as its text reads.
    let t = format!("{v}e{}", -scale);
    Stored::Double(t.parse().unwrap_or(f64::NAN))
}

impl StoredColumn for Stock {
    fn kind(&self) -> Kind {
        Stock::kind(self)
    }

    fn cells(&self) -> impl Iterator<Item = Stored<'_>> {
        self.at.iter().map(|at| self.cell(*at))
    }

    fn rows(&self) -> (impl Iterator<Item = u64>, bool) {
        let of_groups = self.part.as_deref().unwrap_or_default();
        let every = self.part.is_none().then_some(0..u64::MAX);
        let rows = of_groups.iter().cloned().chain(every);
        (rows.flatten(), self.part.is_none())
    }

    fn levels(&self) -> Option<&StatedLevels> {
        self.levels.as_ref()
    }
}

/// The texts of the page of a dictionary, `count` of them, each its length in 4 bytes and
/// its bytes of UTF-8; `None` for a page that holds others.
fn texts_of_page(mut page: &[u8], count: u32) -> Option<Vec<&str>> {
    let mut texts = Vec::new();
    for _ in 0..count {
        let (length, rest) = page.split_first_chunk::<4>()?;
        let (text, rest) = rest.split_at_checked(u32::from_le_bytes(*length) as usize)?;
        texts.push(std::str::from_utf8(text).ok()?);
        page = rest;
    }
    Some(texts)
}

impl Stock {
    /// A column without a cell.
    fn empty(of: Of) -> Stock {
        Stock {
            of,
            values: Values::Bool(Vec::new()),
            at: Vec::new(),
            sub_micros: false,
            levels: None,
            part: None,
        }
    }

    /// Whether a value of the column is a text that is none of `levels`.
    fn holds_other(&self, levels: &[String]) -> bool {
        let levels: HashSet<&[u8]> = levels.iter().map(|l| l.as_bytes()).collect();
        matches!(&self.values, Values::Bytes(v) if v.iter().any(|t| !levels.contains(t.data())))
    }

    /// The bytes of the texts that a read of the column as `spec` builds, 0 for a column
    /// that holds none: those of its values, or the most of each cell's text for values of
    /// another type.
    fn text_bytes(&self, spec: &ColumnSpec) -> u64 {
        if let Some(stated) = self.levels.as_ref().filter(|_| !spec.keep_text) {
            let bytes = |l: &String| (l.len() + std::mem::size_of::<String>()) as u64;
            return stated.levels.iter().map(bytes).sum();
        }
        let reads_text = spec.keep_text
            || matches!(
                spec.kind,
                Kind::Text | Kind::FactorOpen { .. } | Kind::Smart
            )
            || (spec.kind == Kind::Infer && self.kind() == Kind::Text);
        match &self.values {
            _ if !reads_text => 0,
            Values::Bytes(v) if matches!(self.of, Of::Text) => {
                v.iter().map(|b| b.len() as u64).sum()
            }
            _ => bytes(self.at.len() as u64, need::TYPED_TEXT),
        }
    }

    /// The kind of a column whose kind is inferred and that has no value: a
    /// timestamp adjusted to UTC a date-time, and one that is not a civil
    /// date-time, which a read with a zone ([`ReadOptions::zone`]) reads as a
    /// date-time.
    fn kind(&self) -> Kind {
        self.of.kind(self.sub_micros)
    }

    fn cell(&self, at: Option<u32>) -> Stored<'_> {
        let Some(i) = at else {
            return Stored::Missing;
        };
        let i = i as usize;
        match (&self.values, self.of) {
            (Values::Bool(v), _) => Stored::Logical(v[i]),
            (Values::Int32(v), Of::Int32 { signed: true }) => Stored::Integer(i64::from(v[i])),
            (Values::Int32(v), Of::Int32 { signed: false }) => {
                Stored::Integer(i64::from(v[i] as u32))
            }
            (Values::Int32(v), Of::Date) => Stored::Date(v[i]),
            (Values::Int32(v), Of::Decimal { scale }) => decimal(i128::from(v[i]), scale),
            (Values::Int64(v), Of::Int64 { signed: false }) if v[i] < 0 => Stored::Text {
                text: (v[i] as u64).to_string().into(),
                quoted: true,
            },
            (Values::Int64(v), Of::Int64 { .. }) => Stored::Integer(v[i]),
            (Values::Int64(v), Of::Decimal { scale }) => decimal(i128::from(v[i]), scale),
            (Values::Int64(v), Of::Timestamp { per_second, utc }) => {
                timestamp(v[i], per_second, utc, self.sub_micros)
            }
            (Values::Float(v), _) => Stored::Double(f64::from(v[i])),
            // A cell that the file states is present: a `NaN` with the bits of the
            // missing double would read as missing.
            (Values::Double(v), _) if is_missing_double(v[i]) => Stored::Double(f64::NAN),
            (Values::Double(v), _) => Stored::Double(v[i]),
            (Values::Bytes(v), Of::Text) => Stored::Text {
                // Checked as UTF-8 when the column was read.
                text: std::str::from_utf8(v[i].data()).unwrap_or_default().into(),
                quoted: true,
            },
            (Values::Bytes(v), Of::Decimal { scale }) => bytes_decimal(v[i].data(), scale),
            (Values::Fixed(v), Of::Decimal { scale }) => bytes_decimal(v[i].data(), scale),
            (Values::Fixed(v), Of::Half) => match v[i].data() {
                [low, high] => Stored::Double(half(u16::from_le_bytes([*low, *high]))),
                _ => unreachable!("the schema of a FLOAT16 states two bytes"),
            },
            (Values::Fixed(v), Of::Uuid) => Stored::Text {
                text: uuid(v[i].data()).into(),
                quoted: true,
            },
            _ => Stored::Missing,
        }
    }
}

/// A timestamp of `per_second` units: a date-time, a clock reading, or, where the
/// column holds a fraction of a microsecond, the text of its nanoseconds.
fn timestamp(v: i64, per_second: i64, utc: bool, sub_micros: bool) -> Stored<'static> {
    if sub_micros {
        let secs = v.div_euclid(1_000_000_000);
        let nanos = v.rem_euclid(1_000_000_000);
        let mut t = rtemis_r8::canonical::datetime_text(secs * 1_000_000);
        // `.000000Z` becomes the nine digits of the nanoseconds.
        t.truncate(t.len() - 8);
        t.push_str(&format!("{nanos:09}"));
        if utc {
            t.push('Z');
        }
        return Stored::Text {
            text: t.into(),
            quoted: true,
        };
    }
    let micros = match per_second {
        1_000 => v.checked_mul(1_000),
        1_000_000 => Some(v),
        _ => Some(v / 1_000),
    };
    match micros {
        Some(m) if utc => Stored::DateTime(m),
        Some(m) => Stored::Clock(m),
        None => Stored::Text {
            text: v.to_string().into(),
            quoted: true,
        },
    }
}

fn uuid(b: &[u8]) -> String {
    let mut t = String::with_capacity(36);
    for (k, x) in b.iter().enumerate() {
        if matches!(k, 4 | 6 | 8 | 10) {
            t.push('-');
        }
        t.push_str(&format!("{x:02x}"));
    }
    t
}

/// The texts of a column of text that is written.
pub trait TextCells {
    /// The text at `i`, `None` for a missing one.
    fn text(&self, i: usize) -> Option<&str>;
}

/// The cells of a column that is written, with R's missing values.
pub enum Column<'a> {
    /// 0, 1, or [`MISSING_INTEGER`].
    Logical(&'a [i32]),
    /// Integers, or [`MISSING_INTEGER`].
    Integer(&'a [i32]),
    /// Doubles; R's missing value is a null, and another NaN a value.
    Double(&'a [f64]),
    /// Texts.
    Text(&'a dyn TextCells),
    /// The places of the levels, from 1, or [`MISSING_INTEGER`]; written as their labels.
    Factor {
        /// The places.
        codes: &'a [i32],
        /// The labels.
        levels: &'a [String],
    },
    /// The days since 1970-01-01, or [`MISSING_INTEGER`].
    Date(&'a [i32]),
    /// The microseconds since 1970-01-01T00:00:00Z, or [`MISSING_DATETIME`].
    DateTime(&'a [i64]),
    /// The microseconds since the civil reading 1970-01-01 00:00:00, or
    /// [`MISSING_DATETIME`].
    Civil(&'a [i64]),
}

/// The rows of a row group.
const GROUP: usize = 1 << 20;

/// Writes the columns, each of `rows` cells, as a Parquet file: logical as BOOLEAN,
/// integer as INT32, double as DOUBLE, text as STRING, a factor as the STRING of its
/// labels, date as DATE, date-time as TIMESTAMP of microseconds adjusted to UTC,
/// and civil date-time as TIMESTAMP of microseconds not adjusted to UTC. Every
/// column is OPTIONAL, a missing cell is a null, and the pages are compressed
/// with snappy. The file's key-value metadata holds `keys`, each a key and its
/// text, such as the key `r8` of a table's descriptor.
pub fn write_parquet<W: Write + Send>(
    to: W,
    names: &[&str],
    columns: &[Column<'_>],
    rows: usize,
    keys: &[(&str, &str)],
) -> Result<(), ParquetError> {
    write_groups(to, names, columns, rows, keys, GROUP)
}

/// [`write_parquet()`] in row groups of `of_group` rows.
pub(crate) fn write_groups<W: Write + Send>(
    to: W,
    names: &[&str],
    columns: &[Column<'_>],
    rows: usize,
    keys: &[(&str, &str)],
    of_group: usize,
) -> Result<(), ParquetError> {
    let fields = names
        .iter()
        .zip(columns)
        .map(|(name, c)| field(name, c).map(Arc::new))
        .collect::<Result<Vec<_>, _>>()?;
    let schema = Type::group_type_builder("schema")
        .with_fields(fields)
        .build()?;
    let props = WriterProperties::builder()
        .set_compression(Compression::SNAPPY)
        .set_max_row_group_row_count(Some(of_group))
        // Without the version, so that equal tables give equal bytes in every version.
        .set_created_by("rtemis-r8-io".to_string())
        .set_key_value_metadata((!keys.is_empty()).then(|| {
            keys.iter()
                .map(|(k, v)| KeyValue::new(k.to_string(), v.to_string()))
                .collect()
        }))
        .build();
    let mut writer = SerializedFileWriter::new(to, Arc::new(schema), Arc::new(props))?;
    let mut start = 0;
    loop {
        let end = (start + of_group).min(rows);
        let mut group = writer.next_row_group()?;
        let mut k = 0;
        while let Some(mut w) = group.next_column()? {
            put(w.untyped(), &columns[k], start, end)?;
            w.close()?;
            k += 1;
        }
        group.close()?;
        start = end;
        if start >= rows {
            break;
        }
    }
    writer.close()?;
    Ok(())
}

fn field(name: &str, c: &Column<'_>) -> Result<Type, ParquetError> {
    let (p, l) = match c {
        Column::Logical(_) => (PhysicalType::BOOLEAN, None),
        Column::Integer(_) => (PhysicalType::INT32, None),
        Column::Double(_) => (PhysicalType::DOUBLE, None),
        Column::Text(_) | Column::Factor { .. } => {
            (PhysicalType::BYTE_ARRAY, Some(LogicalType::String))
        }
        Column::Date(_) => (PhysicalType::INT32, Some(LogicalType::Date)),
        Column::DateTime(_) | Column::Civil(_) => (
            PhysicalType::INT64,
            Some(LogicalType::Timestamp(TimestampType {
                is_adjusted_to_u_t_c: matches!(c, Column::DateTime(_)),
                unit: TimeUnit::MICROS,
            })),
        ),
    };
    Ok(Type::primitive_type_builder(name, p)
        .with_repetition(Repetition::OPTIONAL)
        .with_logical_type(l)
        .build()?)
}

/// Writes the cells `start..end` of a column.
fn put(
    w: &mut ColumnWriter<'_>,
    c: &Column<'_>,
    start: usize,
    end: usize,
) -> Result<(), ParquetError> {
    let mut defs = Vec::with_capacity(end - start);
    fn keep_present<T: Copy, U>(
        x: &[T],
        defs: &mut Vec<i16>,
        missing: impl Fn(T) -> bool,
        value: impl Fn(T) -> U,
    ) -> Vec<U> {
        let mut out = Vec::with_capacity(x.len());
        for &v in x {
            progress::tick();
            if missing(v) {
                defs.push(0);
            } else {
                defs.push(1);
                out.push(value(v));
            }
        }
        out
    }
    match (w, c) {
        (ColumnWriter::BoolColumnWriter(w), Column::Logical(x)) => {
            let v = keep_present(
                &x[start..end],
                &mut defs,
                |v| v == MISSING_INTEGER,
                |v| v != 0,
            );
            w.write_batch(&v, Some(&defs), None)?;
        }
        (ColumnWriter::Int32ColumnWriter(w), Column::Integer(x) | Column::Date(x)) => {
            let v = keep_present(&x[start..end], &mut defs, |v| v == MISSING_INTEGER, |v| v);
            w.write_batch(&v, Some(&defs), None)?;
        }
        (ColumnWriter::DoubleColumnWriter(w), Column::Double(x)) => {
            let v = keep_present(&x[start..end], &mut defs, is_missing_double, |v| v);
            w.write_batch(&v, Some(&defs), None)?;
        }
        (ColumnWriter::Int64ColumnWriter(w), Column::DateTime(x) | Column::Civil(x)) => {
            let v = keep_present(&x[start..end], &mut defs, |v| v == MISSING_DATETIME, |v| v);
            w.write_batch(&v, Some(&defs), None)?;
        }
        (ColumnWriter::ByteArrayColumnWriter(w), Column::Text(x)) => {
            let mut v = Vec::new();
            for i in start..end {
                progress::tick();
                match x.text(i) {
                    Some(t) => {
                        defs.push(1);
                        v.push(ByteArray::from(t.as_bytes().to_vec()));
                    }
                    None => defs.push(0),
                }
            }
            w.write_batch(&v, Some(&defs), None)?;
        }
        (ColumnWriter::ByteArrayColumnWriter(w), Column::Factor { codes, levels }) => {
            let labels: Vec<ByteArray> = levels
                .iter()
                .map(|l| ByteArray::from(l.as_bytes().to_vec()))
                .collect();
            let v = keep_present(
                &codes[start..end],
                &mut defs,
                |k| k == MISSING_INTEGER || k < 1 || k as usize > labels.len(),
                |k| labels[k as usize - 1].clone(),
            );
            w.write_batch(&v, Some(&defs), None)?;
        }
        _ => unreachable!("the writer of a column is of its schema"),
    }
    Ok(())
}

#[cfg(test)]
mod tests;
