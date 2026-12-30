//! The R8 data file, `.r8d`: one R8 value, the declarations of its types, and
//! its data, which any host writes and reads back exactly.
//!
//! A file is a head, the buffers, a footer, and a trailer:
//!
//! - The head, 16 bytes: the magic bytes [`MAGIC`], `\x89R8D\r\n\x1a\n`; the
//!   version of the layout, [`LAYOUT`], a `u32`; and the record codec's
//!   [`crate::record::FORMAT`], a `u32`, which versions the encoding of the
//!   declarations, the metadata, and the description in the footer. Every
//!   fixed-width integer of the file is little-endian.
//! - The buffers, adjacent, in the order in which the description meets them
//!   ([`Buffer`]). A buffer holds the cells of one vector: a `type_vec()` of a
//!   scalar type, a factor, the cells of a matrix or an array, each of the
//!   three slots of a sparse matrix, a raw vector, a column of a table, or the
//!   values of a `type_btree_map()` of a scalar type; or the names of a map's
//!   keys or of a dimension of a matrix. A buffer is a prefix, then a cell for
//!   each element. A cell's missingness is in the cell: a logical is a byte,
//!   0, 1, or 2 for a missing one; a whole number is an `i32`, `i32::MIN` for a
//!   missing one; a double is the bits of the host's double, R's `NA_real_`
//!   (`0x7FF00000000007A2`) for a missing one; a civil date-time is an `i64` of
//!   microseconds, `i64::MIN` for a missing one. A date or a date-time is
//!   stored as the host's vector stores it, a double or an `i32` of days or
//!   seconds, recorded in its form ([`Form`]). A vector of text and a factor of
//!   `type_factor_open()` hold a dictionary in the prefix, the number of
//!   entries and each entry's length and UTF-8 bytes, and a code for each
//!   element, from 1, `i32::MIN` for a missing one; the dictionary of text is
//!   in the order of first use with every entry used, and that of an open
//!   factor holds its levels in order, unused ones included. A factor of
//!   `type_factor()` holds its codes alone, its levels in its type. A
//!   date-time of `type_posixct_open()` holds its zone in the prefix, empty
//!   where it is unset. A buffer of names holds each name's length and UTF-8
//!   bytes, in order.
//! - The footer, in the record codec's primitives: the value's qualified type
//!   name; the declarations of the types that the value holds, a sequence of
//!   types, each with its namespace, in the order of their qualified names
//!   ([`crate::canonical::declaration_types_of`]); each buffer's length and
//!   CRC-32C, a `u32`; the description of the value, its node by its
//!   type, which holds every part of the value outside the buffers; and, for
//!   each struct of which the file holds a value, in the order of the
//!   declarations, the qualified names of its ancestors through `extends`, a
//!   sequence, the nearest first. A declaration holds no `extends`.
//! - The trailer, 20 bytes: the footer's length, a `u64`; its CRC-32C, a `u32`;
//!   and the magic bytes again.
//!
//! A node holds no tag of its kind: the declarations decide the form of each
//! node from its type. A value of an option, and one of an atomic type that
//! admits a missing value, is a byte, 0 for an absent value, 1 before a value,
//! and 2 for a missing one. A value of a scalar type is its cell, a
//! text its length and UTF-8 bytes, a date or a date-time its form's byte
//! first, and a date-time of `type_posixct_open()` its zone after it. A value
//! of a vector type holds its length, a date or a date-time element type its
//! form's byte, and its cells in the next buffer. A struct holds its fields
//! in declared order, an absent field of a default as its default; an enum
//! value its variant's position among the declared variants, then its
//! fields. A value of `dyn()` or `type_subtype()` holds its concrete type's
//! position among the footer's declarations, then its node. A sequence of
//! values of another type holds its length, then each value's node; a map its
//! length, the buffer of its keys, and its values; a matrix or an array its
//! extents, its cells, and the names of its dimensions; a sparse matrix its
//! extents, the number of its values, its three slots, and the names of its
//! dimensions; a table its rows,
//! each column's name and form, its metadata ([`TableMetadata`]), and a
//! buffer for each column; a `type_semi_structured()` value the record codec's tagged
//! value, in its held order of members; and a file or a directory its path, its
//! name, and the sizes and the digests of its contents (`files.rs`). A host-only
//! value is not in a `.r8d` file.
//!
//! One value has one encoding: the read refuses every form that another
//! value or another encoding of the same value would take, so a file read
//! and written again is byte-equal ([`Reader::open`]), a path relative to the
//! folder of the file ([`write_beside()`]) apart, which the read makes absolute. The file holds no
//! version of its writer.

use std::fmt;
use std::io::{self, Read};

use crate::ir::{Column as ColumnDecl, FieldType, TypeDef};
use crate::memory::MemoryRefusal;
use crate::metadata::{ColumnKind, TableMetadata};
use crate::name::QualifiedName;
use crate::name_index::{NameIndex, declared_at, find_at};
use crate::record::{FORMAT, R, W};
use crate::rules::{DocumentSet, TypeLookup};

mod descriptor;
pub(crate) mod files;
mod read;
mod walk;
mod write;

/// The code `r8d_value` and the message of a type `q` that the declarations
/// of a value do not hold, for the binding that builds the identity of a
/// value read from a file.
pub fn undeclared_fault(q: &QualifiedName) -> (&'static str, String) {
    let why = format!("`{q}` is not among the declarations of the value");
    ("r8d_value", why)
}

/// The refusal of a type `q` that the declarations of the value do not hold.
pub(crate) fn undeclared(q: &QualifiedName) -> R8dError {
    let (code, why) = undeclared_fault(q);
    R8dError::Value(code, why)
}

/// A walk of a value whose nesting [`crate::validate::MAX_NESTING`] bounds: the
/// reader of cells (`walk.rs`) and the writer of a value (`write.rs`), each
/// with its own refusal of a value that nests deeper.
trait Nest: Sized {
    /// The levels of nesting above the current value.
    fn depth(&mut self) -> &mut u32;

    /// The refusal of a value that nests deeper than the bound.
    fn too_deep(&self) -> R8dError;

    /// Runs `f` one level of nesting deeper.
    fn nest<T>(&mut self, f: impl FnOnce(&mut Self) -> Result<T, R8dError>) -> Result<T, R8dError> {
        if *self.depth() == crate::validate::MAX_NESTING {
            return Err(self.too_deep());
        }
        *self.depth() += 1;
        let out = f(self);
        *self.depth() -= 1;
        out
    }
}

pub use descriptor::{
    ColumnBuffer, DESCRIPTOR_MAGIC, Described, Descriptor, Differ, Found, KEY_LIMIT, LARGE_KEY,
    Note, TypeRefused, describe, descriptor_kept_repeated, descriptor_large_repeated,
    descriptor_words, key_message, read_without_descriptor,
};
pub use read::{Cells, Reader, open_file};
pub use walk::{Build, TableNode};
pub use write::{Writer, write, write_beside, write_file, write_file_beside};

/// The magic bytes that open and close a `.r8d` file.
pub const MAGIC: [u8; 8] = *b"\x89R8D\r\n\x1a\n";

/// The version of the layout that this crate writes and reads. It is 1 until
/// the first release of R8 on CRAN; the file holds no version of its writer,
/// so a file of another build of one version is refused by the checks of its
/// form or its checksums, or read as another value.
pub const LAYOUT: u32 = 1;

/// The bytes of the head.
const HEAD: u64 = 16;

/// The bytes of the trailer.
const TRAILER: u64 = 20;

/// The bytes of cells that a read or a write converts at a step.
const STAGE: usize = 1 << 18;

/// R's `NA_real_`, the bits of a missing double.
const NA_REAL: u64 = crate::abi::NA_DOUBLE_BITS;

/// The byte of an absent value of an option, in place of one.
const ABSENT: u8 = 0;

/// The byte before a value, where its type admits an absent or a missing one.
const PRESENT: u8 = 1;

/// The byte of the missing value of an atomic type, in place of a value.
const MISSING: u8 = 2;

/// Why a `.r8d` file could not be written or read.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum R8dError {
    /// The file system refused a read.
    Io(String),
    /// The path of a read names no file: whether it names a directory.
    NotFile(bool),
    /// A write without `overwrite` meets a file at its path (`file_exists`),
    /// which it leaves as it is ([`crate::file::NotWritten::Exists`]).
    Exists,
    /// A write does not write its file (`file_not_written`), for the reason
    /// stated, without a final period: the file system's, or
    /// [`crate::file::NOT_A_FILE`] ([`crate::file::NotWritten::Failed`]).
    NotWritten(String),
    /// The path of a write ends in the extension of a table file, such as
    /// `.csv`: whether the value is a table.
    TableFile(bool),
    /// The path of a write ends in `.html`, the extension of a page, which takes a chart.
    Page,
    /// The file holds a value of this type, where the read takes a table.
    NotTable(QualifiedName),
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
    /// A CRC-32C does not match: the footer's, or that of the buffer of the
    /// place named, such as `` column `id` ``.
    Checksum(Option<String>),
    /// The footer breaks a rule of its form, stated.
    Footer(String),
    /// A buffer, or a cell of the description, breaks a rule of its form: the
    /// place, such as `` column `id` `` or `` the value at `/fits/0` ``, and
    /// the rule.
    Cells(String, String),
    /// The value cannot be written: the code and the reason.
    Value(&'static str, String),
    /// One cell breaks a rule: a cell of the file, for `r8d_cells`, or a cell
    /// of the value that the file cannot hold, for any other code.
    Cell(Cell),
    /// The value holds a value in each host-only field at these places, JSON
    /// Pointers from the value, which a file does not hold.
    HostOnly(Vec<String>),
    /// The host could not build the value read: the code and the reason.
    Build(&'static str, String),
    /// A package's codec refused the value read: the code of the codec's
    /// refusal and its sentence, the headline of its record, raised as
    /// `compiled_error` of that code ([`FileRefused::record`]).
    Compiled(String, String),
    /// A date-time of the place named, such as `` column `at` ``, holds a
    /// zone that the bundled IANA database does not name (`zone_unknown`), as
    /// a file that a newer database wrote can.
    Zone(String, String),
    /// The bytes are not a table's descriptor: R8's bytes of another kind,
    /// which this names, or bytes that do not begin with
    /// [`DESCRIPTOR_MAGIC`].
    NotDescriptor(Option<&'static str>),
    /// The cells read differ from those that a descriptor describes: the
    /// descriptor as the host names it, such as `` `visits.csv.r8h` ``, empty
    /// where the host names it in no other way, and what differs.
    Differs(String, Differ),
    /// The allocator refused memory that a read or a write needs (`table_memory`).
    Memory(MemoryRefusal),
}

impl From<MemoryRefusal> for R8dError {
    fn from(refused: MemoryRefusal) -> Self {
        R8dError::Memory(refused)
    }
}

impl From<crate::access::Form> for R8dError {
    /// A problem of a host form that keeps the host from building the value
    /// read: [`R8dError::Build`] of its code and its message.
    fn from(f: crate::access::Form) -> Self {
        R8dError::Build(f.code, f.into_message())
    }
}

/// The line of a read's message for a value of the type `q`, which the
/// registry does not hold.
pub fn unregistered_line(q: &QualifiedName) -> String {
    format!("`{q}` is not registered: the value has the declaration that the file holds.")
}

impl R8dError {
    /// [`R8dError::Value`] of the code `r8d_value`: the value cannot be written,
    /// for the reason `why`.
    pub fn value(why: impl Into<String>) -> R8dError {
        R8dError::Value("r8d_value", why.into())
    }

    /// The refusal of a value made under a declaration that this version of R8
    /// does not read: a value of the type `q`, or, for `None`, a value within
    /// the one written.
    pub fn unread_declaration(q: Option<&QualifiedName>) -> R8dError {
        let what = match q {
            Some(q) => format!(
                "it is {}",
                crate::diagnostic::facts::value_words(&q.to_string())
            ),
            None => "it holds a value".to_string(),
        };
        R8dError::value(what + " made under a declaration that this version of R8 does not read")
    }

    /// The refusal of a value that holds values of the type `q` made under two
    /// declarations.
    pub fn two_declarations(q: &QualifiedName) -> R8dError {
        R8dError::value(format!(
            "it holds values of `{q}` made under two declarations, and a file holds one declaration of each type"
        ))
    }

    /// The refusal of a value that holds values of the type `q` made when it
    /// had the ancestors `a` and when it had `b`.
    pub fn two_ancestries(q: &QualifiedName, a: &[QualifiedName], b: &[QualifiedName]) -> R8dError {
        let text = |of: &[QualifiedName]| match of {
            [] => "no ancestors".to_string(),
            _ => {
                let names: Vec<String> = of.iter().map(|a| format!("`{a}`")).collect();
                format!("the ancestors {}", names.join(", "))
            }
        };
        R8dError::value(format!(
            "it holds values of `{q}` made under two declarations, one with {} and one with {}, and a file holds one declaration of each type",
            text(a),
            text(b)
        ))
    }

    /// [`R8dError::Build`] of the code `r8d_value`: the host cannot build the
    /// value read, for the reason `why`.
    pub fn build(why: impl Into<String>) -> R8dError {
        R8dError::Build("r8d_value", why.into())
    }

    /// The suggestions of the refusal, written in the syntax `s`: for a file
    /// that exists, `overwrite` set in the call; for a value in a host-only
    /// field, the RDS file that holds it, and the value without the field; for
    /// cells that differ from those that a descriptor describes, the read of
    /// the cells alone.
    pub fn suggestions(
        &self,
        s: &dyn crate::problem::Syntax,
    ) -> Vec<crate::diagnostic::Suggestion> {
        use crate::diagnostic::Suggestion;
        use crate::diagnostic::call::{call, reference};
        match self {
            R8dError::Exists => vec![crate::file::overwrite_suggestion(1, s)],
            R8dError::HostOnly(_) => vec![
                Suggestion::call(
                    call(
                        "R8::write_rds",
                        &[("x", reference("x")), ("file", reference("file"))],
                    ),
                    "writes the value with its host-only fields, as an RDS file",
                ),
                Suggestion::words("write the value with each such field absent"),
            ],
            R8dError::Differs(..) => vec![descriptor::read_without_descriptor()],
            R8dError::Memory(m) => m.suggestion(s).into_iter().collect(),
            _ => Vec::new(),
        }
    }

    /// The stable code of the refusal.
    pub fn code(&self) -> &'static str {
        match self {
            R8dError::Io(_) => "r8d_io",
            R8dError::NotFile(_) => "r8d_not_file",
            R8dError::Exists => "file_exists",
            R8dError::NotWritten(_) => "file_not_written",
            R8dError::Magic => "r8d_magic",
            R8dError::Record(_) => "r8d_record",
            R8dError::Version(..) => "r8d_version",
            R8dError::Truncated => "r8d_truncated",
            R8dError::Checksum(_) => "r8d_checksum",
            R8dError::Footer(_) => "r8d_footer",
            R8dError::Cells(..) => "r8d_cells",
            R8dError::Value(code, _) => code,
            R8dError::Cell(c) => c.code,
            R8dError::HostOnly(_) => "r8d_host_only",
            R8dError::TableFile(_) => "r8d_table_file",
            R8dError::Page => "r8d_page",
            R8dError::NotTable(_) => "r8d_not_table",
            R8dError::Build(code, _) => code,
            R8dError::Compiled(..) => "compiled_error",
            R8dError::Zone(..) => "zone_unknown",
            R8dError::NotDescriptor(_) => "descriptor_magic",
            R8dError::Differs(_, Differ::Rows { .. }) => "descriptor_rows",
            R8dError::Differs(_, Differ::Columns { .. }) => "descriptor_columns",
            R8dError::Differs(_, Differ::Cells(_)) => "descriptor_cells",
            R8dError::Memory(_) => "table_memory",
        }
    }

    /// The sentence of the refusal, whose subject is `file`, the file as the
    /// host names it, such as `` `visits.r8d` ``; a cell's position is
    /// written in the convention of `s`.
    pub fn text(&self, file: &str, s: &dyn crate::problem::Syntax) -> String {
        match self {
            R8dError::Io(e) => format!("{file} cannot be read or written: {e}."),
            R8dError::NotFile(directory) => crate::file::no_file_text(file, *directory),
            R8dError::Exists => crate::file::exists_headline(&[file.to_string()]),
            R8dError::NotWritten(why) => format!("{file} is not written: {why}."),
            R8dError::TableFile(_) => {
                let (format, stem) = named_table(file).unwrap_or(("table", "x"));
                format!(
                    "`file` must name an R8 data file, such as `{stem}.r8d`, not the {format} file {file}."
                )
            }
            R8dError::Page => format!(
                "`file` must name an R8 data file, such as `{}`, not the page {file}, which takes a chart.",
                named_page(file)
            ),
            R8dError::NotTable(q) => format!("{file} must hold a table, not a value of `{q}`."),
            R8dError::Magic => format!(
                "{file} is not an R8 data file: its first bytes are not those of a `.r8d` file."
            ),
            R8dError::Record(what) => format!("{file} is {what}, not an R8 data file."),
            R8dError::Version(layout, format) => format!(
                "{file} has layout {layout} and record format {format}; rtemis-r8 {} reads layout {LAYOUT} and record format {FORMAT}.",
                env!("CARGO_PKG_VERSION")
            ),
            R8dError::Truncated => format!(
                "{file} is incomplete: it ends too early, as after a copy or a download that stopped. Copy or download it again, or write it again."
            ),
            R8dError::Checksum(None) => {
                format!("{file} is damaged: its footer does not match its checksum.")
            }
            R8dError::Checksum(Some(place)) => {
                format!("{file} is damaged: the cells of {place} do not match their checksum.")
            }
            R8dError::Footer(why) => format!("{file} is damaged: {why}."),
            R8dError::Cells(place, why) => format!("{file} is damaged: {place} {why}."),
            R8dError::Value(_, why) => format!("The value is not written to {file}: {why}."),
            R8dError::Cell(c) => {
                let cell = format!(
                    "{} {} of {} {}",
                    c.part,
                    crate::problem::Position(c.at).text(s),
                    c.place,
                    c.why
                );
                if c.code == "r8d_cells" {
                    format!("{file} is damaged: {cell}.")
                } else {
                    format!("The value is not written to {file}: {cell}.")
                }
            }
            R8dError::HostOnly(places) => {
                let fields = crate::problem::and_list(
                    &places.iter().map(|p| format!("`{p}`")).collect::<Vec<_>>(),
                );
                format!(
                    "The value is not written to {file}: it holds a value in the host-only {} {fields}, which a `.r8d` file does not hold.",
                    if places.len() == 1 { "field" } else { "fields" }
                )
            }
            R8dError::Build(_, why) | R8dError::Compiled(_, why) => {
                format!("The value of {file} is not read: {why}.")
            }
            R8dError::Zone(place, zone) => format!(
                "The value of {file} is not read: {place} holds the zone {}, which {} does not name.",
                s.lit(&crate::problem::Lit::Str(zone.clone())),
                crate::zone::database_text()
            ),
            R8dError::NotDescriptor(None) => format!(
                "{file} is not an R8 descriptor {}: its first bytes are not those of a `.r8h` file.",
                descriptor::descriptor_words(s)
            ),
            R8dError::NotDescriptor(Some(what)) => {
                format!(
                    "{file} is {what}, not an R8 descriptor {}.",
                    descriptor::descriptor_words(s)
                )
            }
            R8dError::Differs(descriptor, differ) => {
                let d = if descriptor.is_empty() {
                    "its descriptor".to_string()
                } else {
                    format!("its descriptor {descriptor}")
                };
                differ.text(file, &d, s)
            }
            R8dError::Memory(MemoryRefusal::Failed { bytes, .. }) => format!(
                "The call with {file} ran out of memory: it needed at least {} more.",
                crate::text::format_size(*bytes)
            ),
            R8dError::Memory(m) => m.headline(&format!("The call with {file}"), None, s),
        }
    }

    /// The refusal `self` with the descriptor that it names, as the host
    /// names it, where it is [`R8dError::Differs`].
    pub fn with_descriptor(self, descriptor: &str) -> R8dError {
        match self {
            R8dError::Differs(_, differ) => R8dError::Differs(descriptor.to_string(), differ),
            other => other,
        }
    }
}

/// The refusal of a file by the error `error`, an error of state of the kind
/// `file`: `file` is the file as the host names it, such as `` `visits.r8d` ``,
/// or the descriptor ([`Found::subject`]); the code, the headline, and the
/// suggestions are the error's, and where `descriptor` is true the suggestion
/// is the read of the cells without the descriptor
/// ([`descriptor::read_without_descriptor`]).
pub struct FileRefused<'a> {
    /// The error.
    pub error: &'a R8dError,
    /// The file or the descriptor, as the host names it.
    pub file: String,
    /// Whether the refused file is the descriptor of a read of cells.
    pub descriptor: bool,
}

/// The format and the stem of the table file that a host names as `file`, in backticks
/// ([`crate::file::table_format()`]).
fn named_table(file: &str) -> Option<(&'static str, &str)> {
    crate::file::table_format(file.trim_matches('`'))
}

/// The name of the `.r8d` file in place of the page that a host names as `file`, in backticks.
fn named_page(file: &str) -> String {
    let stem = crate::file::page_stem(file.trim_matches('`')).filter(|s| !s.is_empty());
    format!("{}.r8d", stem.unwrap_or("x"))
}

impl<'a> FileRefused<'a> {
    /// `error -> FileRefused`: the refusal by `error` of a file that the call
    /// gives as its bytes, without a name, whose subject is "the file".
    pub fn of_bytes(error: &'a R8dError) -> FileRefused<'a> {
        FileRefused {
            error,
            file: "the file".to_string(),
            descriptor: false,
        }
    }

    /// `(error, path) -> FileRefused`: the refusal by `error` of the file that the call
    /// names `path`.
    pub fn at(error: &'a R8dError, path: &str) -> FileRefused<'a> {
        FileRefused {
            error,
            file: format!("`{path}`"),
            descriptor: false,
        }
    }

    /// The calls that read or write the refused file by its name, that of a table
    /// file such as `labs.csv`, where the error is about the kind of the file.
    fn of_table_file(&self) -> Option<Vec<crate::diagnostic::Suggestion>> {
        use crate::diagnostic::Suggestion;
        use crate::diagnostic::call::{CallExpr, call, reference};
        let own = |name: String| {
            let of = [("x", reference("x")), ("file", CallExpr::from(name))];
            Suggestion::call(call("R8::write", &of), "writes an R8 data file")
        };
        if let R8dError::Page = self.error {
            return Some(vec![own(named_page(&self.file))]);
        }
        let (format, stem) = named_table(&self.file)?;
        let file = ("file", CallExpr::from(self.file.trim_matches('`')));
        let is_table = match self.error {
            R8dError::Magic | R8dError::Truncated => {
                let read = call("R8::read_table", &[file]);
                return Some(vec![Suggestion::call(
                    read,
                    format!("reads a {format} file"),
                )]);
            }
            R8dError::TableFile(is_table) => *is_table,
            _ => return None,
        };
        let x = ("x", reference("x"));
        let own = own(format!("{stem}.r8d"));
        let table = call("R8::write_table", &[x, file]);
        let table = Suggestion::call(table, format!("writes a {format} file"));
        Some(match is_table {
            true => vec![table, own],
            false => vec![own],
        })
    }

    /// The record of the refusal, of the kind of its code's entry of the
    /// catalog: `file` for a code of the file, such as `r8d_magic`, and the
    /// entry's own kind for a code that the error carries from the value's
    /// problem ([`R8dError::Value`], [`R8dError::Cell`], [`R8dError::Build`],
    /// and [`R8dError::Zone`]), such as `zone_unknown`, an argument error. Its
    /// headline names the file in every case. A code that the catalog lacks
    /// gives the record of the code `internal` of
    /// [`MessageRefusal::Key`](crate::diagnostic::messages::MessageRefusal::Key).
    /// A codec's refusal ([`R8dError::Compiled`]) is the record of
    /// `compiled_error` whose code is the codec's, as R8 raises it from
    /// construction (`diagnostic::messages::dispatch::compiled_refusal()`),
    /// with the file in its headline.
    pub fn record(&self, s: &dyn crate::problem::Syntax) -> crate::diagnostic::Diagnostic {
        use crate::diagnostic::{Condition, Diagnostic, catalog, messages::MessageRefusal};
        if let R8dError::Compiled(code, why) = self.error {
            let mut d = crate::diagnostic::messages::dispatch::compiled_refusal(code, why, s);
            d.headline = self.error.text(&self.file, s);
            return d;
        }
        match catalog::record_entry(&self.code()) {
            Some(e) => Diagnostic::condition_of(self, e.kind, s),
            None => MessageRefusal::Key(self.code()).record(s),
        }
    }
}

impl crate::diagnostic::Condition for FileRefused<'_> {
    fn code(&self) -> String {
        self.error.code().to_string()
    }
    fn kind(&self) -> crate::diagnostic::StateKind {
        crate::diagnostic::StateKind::File
    }
    fn severity(&self) -> crate::diagnostic::Severity {
        crate::diagnostic::Severity::Error
    }
    fn headline(&self, s: &dyn crate::problem::Syntax) -> String {
        self.error.text(&self.file, s)
    }
    fn suggestions(&self, s: &dyn crate::problem::Syntax) -> Vec<crate::diagnostic::Suggestion> {
        if self.descriptor {
            return vec![descriptor::read_without_descriptor()];
        }
        if let R8dError::NotFile(_) = self.error {
            let path = self.file.trim_matches('`');
            return Vec::from_iter(crate::file::escaped_path_suggestion(path, s));
        }
        self.of_table_file()
            .unwrap_or_else(|| self.error.suggestions(s))
    }
}

impl fmt::Display for R8dError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.text("the file", &crate::problem::Neutral))
    }
}

/// A cell that breaks a rule, at its position from 0 in its place.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Cell {
    /// The code of the refusal: `r8d_cells` for a cell of the file.
    pub code: &'static str,
    /// The part that a position counts: `row` in a column, `element` in
    /// another vector.
    pub part: &'static str,
    /// The position, from 0.
    pub at: u64,
    /// The place of the cells, such as `` column `id` ``.
    pub place: String,
    /// The rule, as a predicate of the cell: "holds the code 7, outside its
    /// 5 levels".
    pub why: String,
}

/// The part that a position counts at `place`: `row` in a column, as
/// [`column_place`] words one, and `element` elsewhere.
pub(crate) fn part_at(place: &str) -> &'static str {
    if place.starts_with("column ") {
        "row"
    } else {
        "element"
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

/// The form of a vector of a date or a date-time, and of a column of a table:
/// its kind, and what the host's vector holds that its type does not state.
/// One byte: bits 0 to 2 the kind (logical 0, integer 1, double 2, text 3,
/// date 4, date-time 5, civil date-time 6, factor 7), bit 3 an ordered
/// factor, bit 4 a date or a date-time of `i32` cells, and bit 5 a date-time
/// of an unset zone whose vector states no zone, as an R `POSIXct` without
/// `tzone`, where another states an empty one (`tzone = ""`). A bit outside
/// its kind is refused.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Form {
    /// The kind of the cells.
    pub kind: ColumnKind,
    /// A date or a date-time held as `i32`.
    pub integers: bool,
    /// A date-time of an unset zone whose vector states no zone.
    pub zone_unstated: bool,
}

impl Form {
    /// The form of a vector of `kind` held as doubles, or as `i32` for whole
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

    /// Whether a vector of `kind` outside a table states its form: a date or
    /// a date-time, whose cells and zone the host's vector decides.
    fn states_form(kind: ColumnKind) -> bool {
        matches!(kind, ColumnKind::Date | ColumnKind::DateTime)
    }
}

/// How a buffer holds its cells.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Buffer {
    /// A byte for each logical: 0, 1, or 2 for a missing one.
    Logical,
    /// An `i32` for each cell: an integer, a date or a date-time held as
    /// `i32`, a code of a fixed factor, or a row index or an offset of a
    /// sparse matrix.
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
    /// A byte for each byte of a raw vector.
    Bytes,
    /// Each name's length and UTF-8 bytes: the keys of a map, or the names of
    /// a dimension of a matrix.
    Names,
}

impl Buffer {
    /// The buffer of a vector of the form `form` and the element type `ty`,
    /// and whether its prefix holds a zone.
    fn of(form: Form, ty: &FieldType) -> (Buffer, bool) {
        let inner = ty.present();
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

    /// The bytes of one cell; 0 for names, whose length varies.
    fn width(self) -> u64 {
        match self {
            Buffer::Logical | Buffer::Bytes => 1,
            Buffer::Int32 | Buffer::Texts | Buffer::Levels => 4,
            Buffer::Float64 | Buffer::Int64 => 8,
            Buffer::Names => 0,
        }
    }

    /// Whether the buffer begins with a dictionary.
    fn dictionary(self) -> bool {
        matches!(self, Buffer::Texts | Buffer::Levels)
    }

    /// Whether a buffer of `len` bytes holds `n` cells of this kind, after a
    /// prefix where it has one: a dictionary, a zone, or, for names, at least
    /// a byte of length for each name.
    fn fits(self, len: u64, n: u64, zone: bool) -> bool {
        match self {
            Buffer::Names => len >= n,
            _ => match n.checked_mul(self.width()) {
                Some(cells) if self.dictionary() || zone => len > cells,
                Some(cells) => len == cells,
                None => false,
            },
        }
    }
}

/// The kind of the cells of a scalar type or a factor: a column's kind, and
/// [`ColumnKind::Integer`] for a position, which a file holds from 0 in a
/// buffer of `i32` and no table column holds.
pub(crate) fn kind_of(ty: &FieldType) -> Option<ColumnKind> {
    match ty.present() {
        FieldType::Position => Some(ColumnKind::Integer),
        _ => ColumnKind::of(ty),
    }
}

/// Whether a value of `ty` is a scalar: one cell of a column kind other than
/// a factor, or a position.
pub(crate) fn is_scalar(ty: &FieldType) -> bool {
    matches!(
        ty.present(),
        FieldType::Logical
            | FieldType::Integer(_)
            | FieldType::Position
            | FieldType::Double(_)
            | FieldType::Character(_)
            | FieldType::Date
            | FieldType::Posixct { .. }
            | FieldType::PosixctOpen { .. }
            | FieldType::CivilDatetime
    )
}

/// A step from a value to one it holds: a field, an element by its
/// position, or a map's entry by its key.
pub(crate) enum Step<'l> {
    Name(&'l str),
    Index(usize),
    Key(String),
}

/// The JSON Pointer of `path`, from the value.
pub(crate) fn pointer(path: &[Step<'_>]) -> String {
    let mut out = String::new();
    for s in path {
        out.push('/');
        match s {
            Step::Name(n) => out.push_str(&n.replace('~', "~0").replace('/', "~1")),
            Step::Index(i) => out.push_str(&i.to_string()),
            Step::Key(k) => out.push_str(&k.replace('~', "~0").replace('/', "~1")),
        }
    }
    out
}

/// The place of the value at `path` in a message: `the value`, or
/// `` the value at `/fits/0` ``.
pub(crate) fn place_of(path: &[Step<'_>]) -> String {
    if path.is_empty() {
        "the value".to_string()
    } else {
        format!("the value at `{}`", pointer(path))
    }
}

/// The place of column `name` of the table at `path` in a message: `` column
/// `id` `` for the value's own table, and `` column `id` of the table at
/// `/visits` `` for another.
pub(crate) fn column_place(path: &[Step<'_>], name: &str) -> String {
    if path.is_empty() {
        format!("column `{name}`")
    } else {
        format!("column `{name}` of the table at `{}`", pointer(path))
    }
}

/// The place of a buffer in the file: its offset, its length, and its
/// CRC-32C.
#[derive(Debug, Clone, Copy)]
pub(crate) struct Slot {
    offset: u64,
    len: u64,
    crc: u32,
}

/// A column of a table of a file, as its node states it.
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
    /// Whether the table's type declares the column.
    pub declared: bool,
    /// How the buffer holds the cells.
    pub buffer: Buffer,
    /// Whether the buffer's prefix holds the zone of an open date-time.
    pub zone: bool,
    /// The position of the column's buffer among the file's buffers.
    slot: usize,
}

/// A table of a file: its rows, its columns, and its metadata.
#[derive(Debug, Clone)]
pub struct TableContents {
    /// The number of rows.
    pub rows: u64,
    /// The columns, in order.
    pub columns: Vec<Column>,
    /// The table's metadata.
    pub metadata: TableMetadata,
}

/// The decoded and checked footer of a file: the value's type, its
/// declarations, its buffers, and its description.
#[derive(Debug, Clone)]
pub struct Contents {
    /// The value's type.
    pub type_name: QualifiedName,
    /// The declarations of the types that the value holds, in the order of
    /// their qualified names.
    pub declarations: Vec<(QualifiedName, TypeDef)>,
    /// The same declarations, as a lookup.
    pub lookup: DocumentSet,
    /// The declaration hash of the value's type under them.
    pub declaration_hash: crate::identity::Digest,
    /// The concrete types of the values of `dyn()` and `type_subtype()` that
    /// the value holds, in the order of their qualified names.
    pub concrete: Vec<QualifiedName>,
    /// The table of a value of a table type.
    pub table: Option<TableContents>,
    /// The traits that the types of the `dyn()` values implement, each once
    /// ([`FileLookup`]).
    pub stated: Vec<Stated>,
    /// The structs of which the file holds a value, in the order of the
    /// declarations, each with its ancestors, the nearest first.
    pub ancestors: Vec<(QualifiedName, Vec<QualifiedName>)>,
    /// The declarations' types compiled over [`FileLookup`], each on its
    /// first use.
    compiled: crate::compiled::CompiledTypes,
    /// The buffers, in order.
    slots: Vec<Slot>,
    /// The description of the value.
    description: Vec<u8>,
}

impl Contents {
    /// The value's type, a struct, an enum, or a table.
    pub fn def(&self) -> &TypeDef {
        self.lookup
            .find(&self.type_name)
            .expect("the footer's declarations hold the value's type, checked at the read")
    }

    /// The number of buffers.
    pub fn buffers(&self) -> usize {
        self.slots.len()
    }

    /// Whether `registered` declares the value's type, each concrete type, and
    /// the ancestors of each struct of a value as the file does, so that a host
    /// makes the value under its registered declarations; otherwise the value is
    /// of the file's own. `hash` gives the declaration hash of a type that
    /// `registered` holds ([`crate::identity::declaration_hash()`]), which a host
    /// keeps from call to call; the hash leaves the ancestors out.
    pub fn declared_alike(
        &self,
        registered: &dyn TypeLookup,
        hash: impl Fn(&QualifiedName) -> crate::identity::Digest,
    ) -> bool {
        let alike = |q, held| registered.find(q).is_some() && hash(q) == held;
        let within = |q| crate::identity::declaration_hash(q, &self.lookup);
        alike(&self.type_name, self.declaration_hash)
            && self.concrete.iter().all(|q| alike(q, within(q)))
            && self
                .ancestors
                .iter()
                .all(|(q, a)| registered.ancestors(q) == *a)
    }
}

/// A relation that a file states by a value that it holds: the type of a
/// `dyn()` value implements the field's trait.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Stated {
    /// The trait of the field.
    pub r#trait: QualifiedName,
    /// The type of the value.
    pub ty: QualifiedName,
}

/// The declarations of a file as a lookup that takes the implementations that
/// the file states ([`Contents::stated`]) as given, and the ancestors of a
/// struct from the names that the file holds ([`Contents::ancestors`]). The
/// footer holds the types without traits, impls, and `extends`, as a
/// declaration record holds them ([`crate::canonical::declaration_types`]); a
/// host that reads a value by the file's declarations builds and validates it
/// under this lookup.
pub struct FileLookup<'c>(pub &'c Contents);

impl TypeLookup for FileLookup<'_> {
    fn find(&self, name: &QualifiedName) -> Option<&TypeDef> {
        self.0.lookup.find(name)
    }

    fn implementor<'v>(
        &self,
        r#trait: &QualifiedName,
        member: &dyn Fn(&str) -> Option<&'v str>,
    ) -> Result<(QualifiedName, String), crate::rules::ImplementorError> {
        self.0.lookup.implementor(r#trait, member)
    }

    fn type_member(&self, r#trait: &QualifiedName) -> &str {
        self.0.lookup.type_member(r#trait)
    }

    fn descendants_of(&self, ty: &QualifiedName) -> Vec<QualifiedName> {
        self.0.lookup.descendants_of(ty)
    }

    fn implements(&self, r#trait: &QualifiedName, ty: &QualifiedName) -> Option<QualifiedName> {
        let stated = |s: &Stated| s.r#trait == *r#trait && s.ty == *ty;
        if self.0.stated.iter().any(stated) {
            return Some(ty.clone());
        }
        self.0.lookup.implements(r#trait, ty)
    }

    fn is_subtype(&self, ty: &QualifiedName, base: &QualifiedName) -> bool {
        ty == base || self.ancestors(ty).contains(base)
    }

    /// The names that the file holds for a struct of which it holds a value,
    /// and none for another type. A host of any language reads them here, or
    /// all of them at [`Contents::ancestors`], and needs no declaration of an
    /// ancestor: R writes them into the class of the value.
    fn ancestors(&self, ty: &QualifiedName) -> Vec<QualifiedName> {
        let of = self.0.ancestors.iter().find(|(q, _)| q == ty);
        of.map(|(_, a)| a.clone()).unwrap_or_default()
    }

    fn compiled(&self, name: &QualifiedName) -> Option<&crate::compiled::CompiledType> {
        let compiled = self.0.compiled.get(name, &self.0.lookup, self)?;
        Some(compiled)
    }
}

fn footer_error(why: impl Into<String>) -> R8dError {
    R8dError::Footer(why.into())
}

/// The bytes of a footer: the value's type, its declarations, each buffer's
/// length and CRC-32C, and the description with the lists of ancestors after
/// it.
fn encode_footer(
    type_name: &QualifiedName,
    declarations: &[(QualifiedName, TypeDef)],
    buffers: &[(u64, u32)],
    description: &[u8],
) -> Vec<u8> {
    let mut w = W(Vec::with_capacity(
        64 + 12 * buffers.len() + description.len(),
    ));
    w.qn(type_name);
    w.seq(declarations, |w, (q, def)| {
        w.name(&q.namespace);
        crate::record::w_type_def(w, def);
    });
    w.seq(buffers, |w, &(len, crc)| {
        w.u64(len);
        w.0.extend_from_slice(&crc.to_le_bytes());
    });
    w.0.extend_from_slice(description);
    w.0
}

/// Decodes and checks the footer `bytes`, whose buffers begin at the offset
/// `HEAD` and fill the file to the footer, at `footer_at`: the declarations,
/// each once in the order of their qualified names; the buffers; and the
/// description, walked by its type ([`walk::check`]), whose concrete types
/// and value's type the declarations hold, each reached; and the ancestors of
/// each struct of a value ([`ancestors_of`]), which end the footer.
fn decode_footer(bytes: &[u8], footer_at: u64) -> Result<Contents, R8dError> {
    let mut r = R { b: bytes, depth: 0 };
    let type_name = r.qn()?;
    let declarations = r.seq(2, |r| {
        let ns = r.name()?;
        let def = crate::record::r_type_def(r)?;
        let q = QualifiedName::new(ns, def.name().clone());
        Ok((q, def))
    })?;
    let mut offset = HEAD;
    let slots = r.seq(5, |r| {
        let len = r.uv()?;
        let (crc, rest) =
            r.b.split_first_chunk::<4>()
                .ok_or(crate::record::RecordError::Truncated)?;
        r.b = rest;
        let slot = Slot {
            offset,
            len,
            crc: u32::from_le_bytes(*crc),
        };
        offset = offset.saturating_add(len);
        Ok(slot)
    })?;
    if offset != footer_at {
        return Err(footer_error(
            "its buffers do not fill the bytes between the head and the footer",
        ));
    }
    let description = r.b.to_vec();
    let lookup = declarations_lookup(&type_name, &declarations)?;
    let mut contents = Contents {
        declaration_hash: crate::identity::declaration_hash(&type_name, &lookup),
        type_name,
        declarations,
        lookup,
        concrete: Vec::new(),
        table: None,
        stated: Vec::new(),
        ancestors: Vec::new(),
        compiled: crate::compiled::CompiledTypes::default(),
        slots,
        description,
    };
    let walk::Checked {
        concrete,
        table,
        stated,
        subtypes,
        structs,
        rest,
    } = walk::check(&contents)?;
    let mut roots = vec![contents.type_name.clone()];
    roots.extend(concrete.iter().cloned());
    if crate::canonical::reachable_count(&roots, &contents.lookup) != contents.declarations.len() {
        return Err(footer_error(format!(
            "its declarations hold a type that neither `{}` nor a concrete type of its value reaches",
            contents.type_name
        )));
    }
    let names = contents.description.len() - rest;
    let mut r = R {
        b: &contents.description[names..],
        depth: 0,
    };
    let mut ancestors = Vec::with_capacity(structs.len());
    for (q, _) in &contents.declarations {
        if structs.contains(q) {
            ancestors.push((q.clone(), ancestors_of(&mut r, q)?));
        }
    }
    match r.b.len() {
        0 => {}
        1 => return Err(footer_error("a byte follows the description of its value")),
        n => {
            return Err(footer_error(format!(
                "{n} bytes follow the description of its value"
            )));
        }
    }
    contents.description.truncate(names);
    contents.ancestors = ancestors;
    let file = FileLookup(&contents);
    if let Some((base, ty)) = subtypes.iter().find(|(b, t)| !file.is_subtype(t, b)) {
        return Err(footer_error(format!(
            "its value holds a value of `{ty}` in a field of `{base}` and its descendants, and `{base}` is not among the ancestors of `{ty}`"
        )));
    }
    contents.concrete = concrete;
    contents.table = table;
    contents.stated = stated;
    contents.compiled = crate::compiled::CompiledTypes::default();
    Ok(contents)
}

/// The names of the ancestors of the struct `q`, checked: each once, and `q`
/// not among them.
fn ancestors_of(r: &mut R<'_>, q: &QualifiedName) -> Result<Vec<QualifiedName>, R8dError> {
    let names = r.seq(4, |r| r.qn())?;
    let twice = |(i, a): (usize, &QualifiedName)| a == q || names[..i].contains(a);
    if names.iter().enumerate().any(twice) {
        return Err(footer_error(format!(
            "the ancestors of `{q}` name a type twice, or `{q}` itself"
        )));
    }
    Ok(names)
}

/// The declarations of a footer as a lookup, checked: each once, in the
/// order of their qualified names, each named as its key names it, and the
/// value's type, `type_name`, among them.
fn declarations_lookup(
    type_name: &QualifiedName,
    declarations: &[(QualifiedName, TypeDef)],
) -> Result<DocumentSet, R8dError> {
    let mut lookup = DocumentSet::default();
    let mut last: Option<String> = None;
    for (q, def) in declarations {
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
    if lookup.find(type_name).is_none() {
        return Err(footer_error(format!(
            "its declarations do not hold `{type_name}`, the type of its value"
        )));
    }
    Ok(lookup)
}

/// The columns of a table of a file, checked against the table's type: its
/// declared columns, `declared`, and its name as a message states it,
/// `what`. `subject` names the table in a message: `its table` for the
/// value's own, and `` the table at `/visits` `` for another. The columns'
/// buffers are the file's buffers from `first`, which `slots` gives, as
/// `buffers` states them; a descriptor's columns have none.
fn table_columns<C: ColumnDecl>(
    declared: &[C],
    what: &str,
    subject: &str,
    rows: u64,
    columns: Vec<(String, Form)>,
    metadata: &TableMetadata,
    buffers: Option<(&[Slot], usize)>,
) -> Result<Vec<Column>, R8dError> {
    if rows > usize::MAX as u64 {
        return Err(footer_error(format!("{subject} states {rows} rows")));
    }
    // Names distinct, the declared columns first in their order, and the
    // required ones present.
    let mut seen = std::collections::HashSet::with_capacity(columns.len());
    for (name, _) in &columns {
        if !crate::name::is_column_name(name) {
            return Err(footer_error(crate::name::column_name_text(name)));
        }
        if !seen.insert(name.as_str()) {
            return Err(footer_error(format!(
                "{subject} names column `{name}` twice"
            )));
        }
    }
    let mut next = 0;
    let mut extra = false;
    let index = NameIndex::new(declared.len());
    for (i, (name, _)) in columns.iter().enumerate() {
        match find_at(&index, i, name, |j| declared[j].field().name.as_str()) {
            Some(k) if !extra && k >= next => next = k + 1,
            Some(_) => {
                return Err(footer_error(format!(
                    "the columns of {subject} are not in the order of a value of {what}: the declared ones first, in their order"
                )));
            }
            None => extra = true,
        }
    }
    if let Some(c) = declared
        .iter()
        .find(|c| c.is_required() && !seen.contains(c.field().name.as_str()))
    {
        return Err(footer_error(format!(
            "{subject} lacks column `{}`, which {what} requires",
            c.field().name
        )));
    }
    if metadata.len() != columns.len() {
        return Err(footer_error(format!(
            "the metadata of {subject} states {} columns, and {subject} names {}",
            metadata.len(),
            columns.len()
        )));
    }
    if let Some((slots, first)) = buffers
        && slots.len().saturating_sub(first) < columns.len()
    {
        return Err(footer_error(format!(
            "the footer states {} buffers, and {subject} holds more columns",
            slots.len()
        )));
    }
    let mut out = Vec::with_capacity(columns.len());
    for (i, (name, form)) in columns.into_iter().enumerate() {
        let decl = declared_at(&index, declared, i, &name);
        if decl.is_some() && metadata.stored_type(i).is_some() {
            return Err(footer_error(format!(
                "the metadata of {subject} stores a type for column `{name}`, which {what} declares"
            )));
        }
        let ty = match (metadata.stored_type(i), decl) {
            (Some(t), _) => t.clone(),
            (None, Some(c)) => c.field().ty.clone(),
            (None, None) => form.kind.default_type().ok_or_else(|| {
                footer_error(format!(
                    "column `{name}` of {subject} is a factor, and its metadata stores no type for it"
                ))
            })?,
        };
        if ColumnKind::of(&ty) != Some(form.kind) {
            return Err(footer_error(format!(
                "column `{name}` of {subject} is {}, and its type is {}",
                form.kind.noun(),
                ColumnKind::of(&ty).map_or("no column type", ColumnKind::noun)
            )));
        }
        if form.zone_unstated
            && !matches!(
                ty.present(),
                FieldType::Posixct { zone: None, .. } | FieldType::PosixctOpen { .. }
            )
        {
            return Err(footer_error(format!(
                "column `{name}` of {subject} states that its vector states no zone, and its type states one"
            )));
        }
        let (buffer, zone) = Buffer::of(form, &ty);
        let at = match buffers {
            Some((slots, first)) => {
                let slot = slots[first + i];
                if !buffer.fits(slot.len, rows, zone) {
                    return Err(footer_error(format!(
                        "the buffer of column `{name}` of {subject} holds {} bytes, which {rows} rows of its form do not fill",
                        slot.len
                    )));
                }
                first + i
            }
            None => i,
        };
        out.push(Column {
            name,
            form,
            ty,
            declared: decl.is_some(),
            buffer,
            zone,
            slot: at,
        });
    }
    Ok(out)
}

/// The seconds from which the message of a read states its time.
pub const TIMED: f64 = 0.2;

/// The record `file_read` of the progress line of a read of a `.r8d` file, or
/// of a table from a file of cells, by its descriptor or without one
/// ([`crate::diagnostic::progress::Progress::FileRead`]), without a
/// function: the file as the host names it, the value's type, `None` for a
/// raven, the descriptor that the read takes ([`Found::by()`]), `by`, and, for a table, its
/// rows and its columns, with the columns of the file, `of`, where the read
/// selects some; the time of the read where it is [`TIMED`] or more; then
/// `lines`, the record's detail: a line on each declaration that is not the
/// registered one, or the lines of an inference: `Read visits.r8d as labkit::Visits: 1,204 rows × 12
/// columns.`, `Read wide.r8d as a raven: 10,000 rows × 2 of 3,000 columns, in
/// 0.31 s.`, `Read fit.r8d as labkit::Fit.`, or `Read visits.csv
/// with the column types of visits.csv.r8h: 3 rows × 3 columns.`
#[allow(clippy::too_many_arguments)]
pub fn read_message(
    label: &str,
    value: Option<&str>,
    by: Option<&str>,
    shape: Option<(u64, u64)>,
    of: Option<u64>,
    seconds: f64,
    lines: &[String],
) -> crate::diagnostic::Diagnostic {
    use crate::message::{duration, group_digits, pluralize};
    let time = if seconds >= TIMED {
        format!(", in {}", duration(seconds))
    } else {
        String::new()
    };
    let what = match (value, by) {
        (Some(value), Some(by)) => format!("as {value} with {by}"),
        (None, Some(by)) => format!("with {by}"),
        (value, None) => format!("as {}", value.unwrap_or("a raven")),
    };
    let text = match shape {
        Some((rows, columns)) => {
            let columns = match of {
                Some(of) if of != columns => format!(
                    "{} of {}",
                    group_digits(columns),
                    pluralize(of, "column", "columns")
                ),
                _ => pluralize(columns, "column", "columns"),
            };
            format!(
                "Read {label} {what}: {} × {columns}{time}.",
                pluralize(rows, "row", "rows"),
            )
        }
        None if time.is_empty() => format!("Read {label} {what}."),
        None => format!("Read {label} {what}{time}."),
    };
    crate::diagnostic::progress::Progress::FileRead.record_with(text, lines)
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
    fn the_columns_of_a_file_are_read_in_time_linear_in_them() {
        crate::wide::assert_linear(|declared, _| {
            let n = declared.len();
            let form = || Form::of(ColumnKind::Double);
            let columns = (0..n).map(|i| (format!("c{i}"), form())).collect();
            let meta = TableMetadata::empty(n);
            let read = table_columns(declared, "`t::T`", "its table", 2, columns, &meta, None);
            assert_eq!(read.ok().unwrap().len(), n);
        });
    }

    /// Each refusal of a value by the declarations it was made under names
    /// the type, or states that a value within it is meant.
    #[test]
    fn the_declarations_of_a_value_refuse_its_write() {
        let q = QualifiedName::parse("demo::Fit").unwrap();
        let why = |e: R8dError| match e {
            R8dError::Value("r8d_value", why) => why,
            other => panic!("{other:?}"),
        };
        assert_eq!(
            why(R8dError::unread_declaration(Some(&q))),
            "it is a value of `demo::Fit` made under a declaration that this version of R8 does not read"
        );
        assert_eq!(
            why(R8dError::unread_declaration(None)),
            "it holds a value made under a declaration that this version of R8 does not read"
        );
        assert_eq!(
            why(R8dError::two_declarations(&q)),
            "it holds values of `demo::Fit` made under two declarations, and a file holds one declaration of each type"
        );
        let place = QualifiedName::parse("demo::Place").unwrap();
        assert_eq!(
            why(R8dError::two_ancestries(&q, &[], &[place])),
            "it holds values of `demo::Fit` made under two declarations, one with no ancestors and one with the ancestors `demo::Place`, and a file holds one declaration of each type"
        );
        assert_eq!(
            unregistered_line(&q),
            "`demo::Fit` is not registered: the value has the declaration that the file holds."
        );
    }

    #[test]
    fn the_message_of_a_read_states_the_columns_read_of_the_files() {
        assert_eq!(
            read_message(
                "v.r8d",
                Some("labkit::Visits"),
                None,
                Some((1204, 12)),
                None,
                0.01,
                &[]
            )
            .headline,
            "Read v.r8d as labkit::Visits: 1,204 rows × 12 columns."
        );
        assert_eq!(
            read_message(
                "w.r8d",
                None,
                None,
                Some((10_000, 2)),
                Some(3000),
                0.31,
                &[]
            )
            .headline,
            "Read w.r8d as a raven: 10,000 rows × 2 of 3,000 columns, in 310 ms."
        );
        let two = read_message(
            "w.r8d",
            None,
            None,
            Some((1, 1)),
            Some(1),
            0.0,
            &["A line.".to_string(), "Another.".to_string()],
        );
        assert_eq!(two.headline, "Read w.r8d as a raven: 1 row × 1 column.");
        assert_eq!(two.detail.as_deref(), Some("  A line.\n  Another."));
        assert_eq!(
            read_message("f.r8d", Some("labkit::Fit"), None, None, None, 0.0, &[]).headline,
            "Read f.r8d as labkit::Fit."
        );
        assert_eq!(
            read_message("f.r8d", Some("labkit::Fit"), None, None, None, 0.5, &[]).headline,
            "Read f.r8d as labkit::Fit, in 500 ms."
        );
        assert_eq!(
            read_message(
                "v.csv",
                None,
                Some("the column types of v.csv.r8h"),
                Some((3, 3)),
                None,
                0.0,
                &[]
            )
            .headline,
            "Read v.csv with the column types of v.csv.r8h: 3 rows × 3 columns."
        );
        let by = Some("the column types stored in the file");
        assert_eq!(
            read_message(
                "v.parquet",
                Some("t::Labs"),
                by,
                Some((3, 3)),
                None,
                0.0,
                &[]
            )
            .headline,
            "Read v.parquet as t::Labs with the column types stored in the file: 3 rows × 3 columns."
        );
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

    #[test]
    fn a_buffer_fits_its_cells_and_its_prefix() {
        assert!(Buffer::Float64.fits(16, 2, false));
        assert!(!Buffer::Float64.fits(17, 2, false));
        assert!(Buffer::Float64.fits(17, 2, true));
        assert!(!Buffer::Texts.fits(8, 2, false));
        assert!(Buffer::Texts.fits(9, 2, false));
        assert!(Buffer::Names.fits(2, 2, false));
        assert!(!Buffer::Names.fits(1, 2, false));
        assert!(!Buffer::Int32.fits(u64::MAX, u64::MAX, false));
    }

    #[test]
    fn a_refused_file_is_a_record_of_its_error() {
        use crate::diagnostic::{Kind, Severity};
        use crate::problem::Neutral;
        let record = |error: &R8dError, file: &str, descriptor: bool| {
            let f = FileRefused {
                error,
                file: file.to_string(),
                descriptor,
            };
            f.record(&Neutral)
        };
        let d = record(&R8dError::Exists, "`v.r8d`", false);
        assert_eq!(
            (d.code.as_str(), d.kind, d.severity),
            ("file_exists", Kind::File, Severity::Error)
        );
        assert_eq!(d.headline, R8dError::Exists.text("`v.r8d`", &Neutral));
        assert_eq!(d.suggestions, R8dError::Exists.suggestions(&Neutral));
        let d = record(&R8dError::NotDescriptor(None), "`v.csv.r8h`", true);
        assert_eq!(d.code, "descriptor_magic");
        assert!(
            d.headline
                .starts_with("`v.csv.r8h` is not an R8 descriptor"),
            "{}",
            d.headline
        );
        assert_eq!(d.suggestions, vec![descriptor::read_without_descriptor()]);
        let d = record(&R8dError::Magic, "`v.r8d`", false);
        assert_eq!((d.code.as_str(), d.kind), ("r8d_magic", Kind::File));
        // The name of a table file suggests the functions of table files.
        let calls = |error: &R8dError, file: &str| -> Vec<String> {
            let d = record(error, file, false);
            d.suggestions.iter().map(|s| s.text(&Neutral)).collect()
        };
        for file in ["`a/v.csv`", "`v.TSV.gz`", "`v.parquet`"] {
            assert_eq!(calls(&R8dError::Magic, file).len(), 1, "{file}");
            assert_eq!(calls(&R8dError::TableFile(true), file).len(), 2, "{file}");
            assert_eq!(calls(&R8dError::TableFile(false), file).len(), 1, "{file}");
            assert_eq!(calls(&R8dError::NotFile(false), file).len(), 0, "{file}");
        }
        for file in ["`v.r8d`", "`csv`", "`v.csv.r8d`", "the file"] {
            assert_eq!(calls(&R8dError::Magic, file).len(), 0, "{file}");
        }
        let d = record(&R8dError::TableFile(true), "`a/v.csv.gz`", false);
        assert_eq!((d.code.as_str(), d.kind), ("r8d_table_file", Kind::File));
        assert_eq!(
            d.headline,
            "`file` must name an R8 data file, such as `a/v.r8d`, not the CSV file `a/v.csv.gz`."
        );
        let d = record(&R8dError::Page, "`a/v.HTML`", false);
        assert_eq!((d.code.as_str(), d.kind), ("r8d_page", Kind::File));
        assert_eq!(
            d.headline,
            "`file` must name an R8 data file, such as `a/v.r8d`, not the page `a/v.HTML`, which takes a chart."
        );
        assert_eq!(calls(&R8dError::Page, "`a/v.HTML`").len(), 1);
        // A code carried from the value's problem takes its entry's kind, and
        // the headline names the file.
        let zone = R8dError::Zone("`at`".into(), "Mars/Base".into());
        let d = record(&zone, "`v.r8d`", false);
        assert_eq!((d.code.as_str(), d.kind), ("zone_unknown", Kind::Argument));
        assert!(d.headline.contains("`v.r8d`"), "{}", d.headline);
        // A code that the catalog lacks is R8's internal failure.
        let d = record(
            &R8dError::Value("no_such_code", "why".into()),
            "`v.r8d`",
            false,
        );
        assert_eq!((d.code.as_str(), d.kind), ("internal", Kind::Internal));
        assert!(d.headline.contains("`no_such_code`"), "{}", d.headline);
        // A codec's refusal is `compiled_error` of the codec's code, and the
        // headline names the file.
        let compiled = R8dError::Compiled("pkgr_odd".into(), "3 is odd".into());
        let d = record(&compiled, "`v.r8d`", false);
        let mut expected = crate::diagnostic::messages::dispatch::compiled_refusal(
            "pkgr_odd", "3 is odd", &Neutral,
        );
        expected.headline = "The value of `v.r8d` is not read: 3 is odd.".to_string();
        assert_eq!(d, expected);
        // The sentence of a panic is stated once.
        let panic = R8dError::Compiled(
            "panic".into(),
            "the compiled code panicked, which is a defect of its package: boom".into(),
        );
        let d = record(&panic, "`v.r8d`", false);
        assert_eq!(d.code, "panic");
        assert_eq!(d.headline.matches("panicked").count(), 1, "{}", d.headline);
    }
}
