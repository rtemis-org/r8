//! Readers and writers of table files for the R8 type system.
//!
//! [`format::file_form()`] decides the format of a file from its name and the
//! arguments of the call, [`load_bytes()`] gives the bytes of a file, decompressed under
//! the feature `gzip`, [`decode`] their text, [`Csv`] splits it into cells, and
//! [`Csv::read`] reads the cells as the kinds of their columns: declared kinds, or
//! the kind that all cells of a column have. A typed format, Parquet under the
//! feature `parquet`, gives [`Stored`] cells, which the same column reader reads: a
//! typed value that is not of its column's kind is read by its canonical text,
//! [`Stored::text`]. A text that does not read is collected once, with its count and
//! its first rows, and changes no other cell. [`write()`] writes a table as delimited
//! text, which reads back as it was. [`read_table()`] gives the table of a file,
//! checked against a table type or with the types inferred, and [`write_table()`]
//! writes one. [`read_file()`] gives the value of a file of any format. A read of a table checks the memory it needs before it
//! allocates by the file ([`memory`]).

pub mod arguments;
#[cfg(feature = "parquet")]
mod arrow_schema;
mod csv;
mod decode;
pub mod descriptor;
mod factors;
mod file;
mod first_lines;
pub mod format;
mod header;
#[cfg_attr(not(any(feature = "parquet", test)), expect(dead_code))]
mod kept;
mod load;
pub mod memory;
pub mod message;
pub mod outcome;
#[cfg(feature = "parquet")]
pub mod parquet;
mod read;
pub mod records;
pub mod report;
mod smart;
mod stored;
mod table;
pub mod text;
mod unread_forms;
mod user_hashes;
mod write;

pub use csv::{Cell, Csv, Malformed, MalformedKind, Options};
pub use decode::{Encoding, NotText, decode};
pub use factors::{FactorNote, StatedLevels, factor_records, factor_sentences};
pub use file::{
    CopyRefusal, CopyStep, KeptContents, KeptHashes, SessionHashes, check_directory, check_file,
    file_facts, no_path, read_directory, read_file, read_size, settles_in, write_directory,
    write_file,
};
pub use first_lines::{StatedForm, TextForm, text_form};
pub use header::Header;
pub use load::{NotLoaded, load_bytes};
pub use read::{
    Categoricals, ColumnSpec, ColumnsRead, Decided, Decision, Incomplete, Kind, Limits,
    MISSING_DATETIME, MISSING_INTEGER, Placed, Profile, ReadError, ReadOptions, Recoded, Refusal,
    Refused, Replaced, Replacement, Scalar, TypeBasis, Unread, UnreadCell, Width, first_refusal,
    missing_double, read_stored, text_column_name,
};
pub use rtemis_r8::civil::Zone;
pub use smart::Places;
pub use stored::{Stored, number_text};
pub use table::{
    Condition, KeptRows, NotKept, NotRead, ReadCall, ReadCells, ReadMessage, ReadTableOptions,
    TableStart, WriteTableOptions, read_table, read_table_start, unread_columns, write_table,
};
pub use unread_forms::{UnreadForm, read_as_text, unread_forms};
pub use user_hashes::UserHashes;
pub use write::{Cells, write};

/// Whether a double is R's missing value, a NaN whose low word is 1954, which is apart
/// from the other NaNs.
pub fn is_missing_double(v: f64) -> bool {
    v.is_nan() && (v.to_bits() as u32) == 1954
}
