//! A table's descriptor: the `.r8d` of a table value without its cells,
//! which a `.r8h` file holds beside a CSV or a TSV file, and a Parquet file
//! holds under its key `r8`, so that a read of the cells gives the value
//! written, with its type, its column types, its facts, and its rules.
//!
//! The bytes are a head, a footer, and a trailer:
//!
//! - The head, 16 bytes: the magic bytes [`DESCRIPTOR_MAGIC`],
//!   `\x89R8H\r\n\x1a\n`; the version of the layout, [`super::LAYOUT`], a
//!   `u32`; and the record codec's [`crate::record::FORMAT`], a `u32`.
//! - The footer, in the record codec's primitives: the value's qualified
//!   type name, a table type; the declarations of the types that it reaches,
//!   as a `.r8d` footer holds them; the table's node, as a `.r8d` description
//!   holds it (its rows, each column's name and form, and its metadata); then
//!   a note for each column, in order: the levels of a factor of
//!   `type_factor_open()`, a sequence of texts, and the zone of a date-time of
//!   `type_posixct_open()`, a text, empty where it is unset, which a `.r8d`
//!   file holds in the prefix of the column's buffer; and the digest of the
//!   column's cells, `R8C2` ([`crate::hash`]), 32 bytes.
//! - The trailer, 20 bytes: the footer's length, a `u64`; its CRC-32C, a
//!   `u32`; and the magic bytes again.
//!
//! A read of the cells by a descriptor makes each column's `.r8d` buffer from
//! the host's vector ([`Descriptor::buffer`]), which the host reads as a
//! file's buffer, so that the value is the one that a `.r8d` file of the same
//! footer and those buffers holds; the digests of the value built then bind
//! the descriptor to it ([`Descriptor::check_cells`]).

use std::borrow::Cow;
use std::collections::{HashMap, HashSet};
use std::io::{self, Cursor};

use super::read::{Cells, Place, Source};
use super::write::{TableParts, Writer, check_levels, host_form_error, table_parts, write_cells};
use super::{
    Buffer, Column, Contents, Form, HEAD, MAGIC, R8dError, STAGE, Slot, TRAILER, TableContents,
    column_place, declarations_lookup, footer_error, table_columns,
};
use crate::access::{Access, HostZone, MISSING_CODE};
use crate::declared::DeclaredColumn;
use crate::diagnostic::{Diagnostic, Kind, Severity, Suggestion};
use crate::ir::TypeDef;
use crate::metadata::ColumnKind;
use crate::name::QualifiedName;
use crate::problem::Syntax;
use crate::record::{FORMAT, R, W};
use crate::rules::TypeLookup;

/// The magic bytes that open and close a table's descriptor.
pub const DESCRIPTOR_MAGIC: [u8; 8] = *b"\x89R8H\r\n\x1a\n";

/// The size of a Parquet file's key `r8`, in bytes, from which the write of
/// the file states it in a message ([`key_message`]): every reader of the
/// file reads the key when it opens the file, in a time that grows with its
/// size.
pub const LARGE_KEY: u64 = 1_000_000;

/// The size of a Parquet file's key `r8`, in bytes, beyond which arrow, at its
/// default `thrift_string_size_limit`, refuses the file, which the message of
/// the write states ([`key_message`]).
pub const KEY_LIMIT: u64 = 100_000_000;

/// Where a read finds a table's descriptor: a `.r8h` file, by the name that
/// the host gives it, such as `visits.csv.r8h`, or the key `r8` of a Parquet
/// file.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Found<'a> {
    /// A `.r8h` file.
    File(&'a str),
    /// The key `r8` of the Parquet file of the cells.
    Key,
}

impl Found<'_> {
    /// The subject of a refusal of the descriptor's bytes, where `file` is the
    /// file of the cells: `` `visits.csv.r8h` `` or `` the key `r8` of
    /// `visits.parquet` ``.
    pub fn subject(&self, file: &str) -> String {
        match self {
            Found::File(d) => format!("`{d}`"),
            Found::Key => format!("the key `r8` of `{file}`"),
        }
    }

    /// The descriptor as a refusal of cells that differ names it
    /// ([`R8dError::with_descriptor`]): `` `visits.csv.r8h` ``, and empty for the
    /// key, which the refusal names as the file's own descriptor.
    pub fn label(&self) -> String {
        match self {
            Found::File(d) => format!("`{d}`"),
            Found::Key => String::new(),
        }
    }

    /// The descriptor as the message of a read names it
    /// ([`super::read_message`]): `the column types of visits.csv.r8h`, or `the
    /// column types stored in the file`.
    pub fn by(&self) -> String {
        match self {
            Found::File(d) => format!("the column types of {d}"),
            Found::Key => "the column types stored in the file".to_string(),
        }
    }

    /// The descriptor as a refusal of an argument of a read names it, after
    /// the file: `` its descriptor `visits.csv.r8h` ``, or `the descriptor
    /// stored in the file`.
    pub fn citation(&self) -> String {
        match self {
            Found::File(d) => format!("its descriptor `{d}`"),
            Found::Key => "the descriptor stored in the file".to_string(),
        }
    }
}

/// What a descriptor is, in the words of every refusal that names one, after
/// its first mention: `(the column types that r8write_table() writes with the
/// table)`, the function as the host names it.
pub fn descriptor_words(s: &dyn crate::problem::Syntax) -> String {
    format!(
        "(the column types that {} writes with the table)",
        s.function("R8::write_table")
    )
}

/// The suggestion of a refusal of a read by a descriptor: the read of the
/// cells alone.
pub fn read_without_descriptor() -> crate::diagnostic::Suggestion {
    use crate::diagnostic::call::{call, reference};
    crate::diagnostic::Suggestion::call(
        call(
            "R8::read_table",
            &[
                ("file", reference("file")),
                (
                    "descriptor",
                    crate::diagnostic::call::CallExpr::Logical(false),
                ),
            ],
        ),
        "reads the cells alone, without the descriptor",
    )
}

/// The refusal `descriptor_type` of the argument `type` of a read of the cells
/// of `file` by the descriptor that `found` names, of a value of `described`:
/// `given` is the type's qualified name, `None` for a table type of no name.
/// A read by a descriptor takes the type that the descriptor names, under the
/// declaration that it holds; the suggestions are the read by the descriptor,
/// without `type`, and the read of the cells alone, as `type`.
pub struct TypeRefused<'a> {
    /// The qualified name of the type given, `None` for a table type of no
    /// name.
    pub given: Option<&'a str>,
    /// The type that the descriptor describes.
    pub described: &'a QualifiedName,
    /// The file of the cells, as the host names it.
    pub file: &'a str,
    /// Where the descriptor is.
    pub found: &'a Found<'a>,
}

/// A table type without a name, by the function that makes it: "a
/// type_table()".
fn unnamed(s: &dyn crate::problem::Syntax) -> String {
    format!("a {}", s.function("R8::table"))
}

impl TypeRefused<'_> {
    /// The descriptor as the headline names it.
    fn descriptor(&self) -> String {
        match self.found {
            Found::File(d) => format!("the descriptor `{d}`"),
            Found::Key => format!("the descriptor in the key `r8` of `{}`", self.file),
        }
    }
}

impl crate::diagnostic::Refusal for TypeRefused<'_> {
    fn code(&self) -> String {
        "descriptor_type".to_string()
    }
    fn kind(&self) -> crate::diagnostic::PairKind {
        crate::diagnostic::PairKind::Argument
    }
    fn headline(&self, s: &dyn crate::problem::Syntax) -> String {
        let described = self.described.to_string();
        let given = match self.given {
            Some(g) if g == described => format!("`{g}` under another declaration"),
            Some(g) => format!("`{g}`"),
            None => unnamed(s),
        };
        format!(
            "`type` must be left out, or be `{described}` as {} declares it {}, not {given}.",
            self.descriptor(),
            descriptor_words(s)
        )
    }
    fn expected(&self, _s: &dyn crate::problem::Syntax) -> String {
        format!(
            "`{}` under the declaration that {} holds, or no `type`",
            self.described,
            self.descriptor()
        )
    }
    fn received(&self, s: &dyn crate::problem::Syntax) -> crate::diagnostic::Received {
        use crate::diagnostic::{Object, Received};
        match self.given {
            Some(g) => Received {
                class: Some(g.to_string()),
                ..Received::of(Object::Type)
            },
            None => Received {
                text: Some(unnamed(s)),
                ..Received::of(Object::Other)
            },
        }
    }
    fn suggestions(&self, _s: &dyn crate::problem::Syntax) -> Vec<crate::diagnostic::Suggestion> {
        use crate::diagnostic::Suggestion;
        use crate::diagnostic::call::{call, reference};
        vec![
            Suggestion::call(
                call("R8::read_table", &[("file", reference("file"))]),
                format!(
                    "reads the file by its descriptor, as {}",
                    crate::diagnostic::facts::value_words(&self.described.to_string())
                ),
            ),
            Suggestion::call(
                call(
                    "R8::read_table",
                    &[
                        ("file", reference("file")),
                        ("type", reference("type")),
                        (
                            "descriptor",
                            crate::diagnostic::call::CallExpr::Logical(false),
                        ),
                    ],
                ),
                "reads the cells alone, as `type`",
            ),
        ]
    }
}

/// What a descriptor holds of a column beyond the table's node.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Note {
    /// The levels of a factor of `type_factor_open()`, in order, unused ones
    /// included.
    pub levels: Option<Vec<String>>,
    /// The zone of a date-time of `type_posixct_open()`, empty where it is
    /// unset.
    pub zone: Option<String>,
    /// The digest of the column's cells, `R8C2`.
    pub digest: [u8; 32],
}

/// What differs between the cells read and those that a descriptor
/// describes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Differ {
    /// The number of rows.
    Rows {
        /// The rows that the descriptor describes.
        described: u64,
        /// The rows read.
        read: u64,
    },
    /// The names of the columns, or their order.
    Columns {
        /// The columns that the descriptor describes, in order.
        described: Vec<String>,
        /// The columns read, in order.
        read: Vec<String>,
    },
    /// The cells of these columns.
    Cells(Vec<String>),
}

impl Differ {
    /// The sentence of the refusal, whose subject is `file`, the cells' file,
    /// and whose descriptor is `descriptor`, such as `` its descriptor
    /// `visits.csv.r8h` ``, which the first mention explains
    /// ([`descriptor_words`]).
    pub(super) fn text(
        &self,
        file: &str,
        descriptor: &str,
        s: &dyn crate::problem::Syntax,
    ) -> String {
        let first = format!("{descriptor} {}", descriptor_words(s));
        use crate::message::pluralize;
        let quoted = |xs: &[&String]| {
            crate::problem::and_list(&xs.iter().map(|x| format!("`{x}`")).collect::<Vec<_>>())
        };
        match self {
            Differ::Rows { described, read } => format!(
                "{file} holds {}, and {first} describes {}.",
                pluralize(*read, "row", "rows"),
                pluralize(*described, "row", "rows")
            ),
            Differ::Columns { described, read } => {
                let extra: Vec<&String> = read.iter().filter(|c| !described.contains(c)).collect();
                let lacks: Vec<&String> = described.iter().filter(|c| !read.contains(c)).collect();
                if extra.is_empty() && lacks.is_empty() {
                    let k = read
                        .iter()
                        .zip(described)
                        .position(|(a, b)| a != b)
                        .unwrap_or(0);
                    return format!(
                        "{file} holds the columns that {first} describes in another order: column {} is `{}`, and {descriptor} describes `{}` there.",
                        k + 1,
                        read[k],
                        described[k]
                    );
                }
                let mut parts = Vec::new();
                let second = if extra.is_empty() { &first } else { descriptor };
                if !extra.is_empty() {
                    parts.push(format!(
                        "holds the {} {}, which {first} does not describe",
                        if extra.len() == 1 {
                            "column"
                        } else {
                            "columns"
                        },
                        quoted(&extra)
                    ));
                }
                if !lacks.is_empty() {
                    parts.push(format!(
                        "lacks the {} {}, which {second} describes",
                        if lacks.len() == 1 {
                            "column"
                        } else {
                            "columns"
                        },
                        quoted(&lacks)
                    ));
                }
                format!("{file} {}.", parts.join(", and "))
            }
            Differ::Cells(columns) => {
                let names: Vec<&String> = columns.iter().collect();
                format!(
                    "{file} holds other cells than {first} describes, in the {} {}.",
                    if columns.len() == 1 {
                        "column"
                    } else {
                        "columns"
                    },
                    quoted(&names)
                )
            }
        }
    }
}

/// A table's descriptor that [`Descriptor::decode`] decodes and checks.
#[derive(Debug, Clone)]
pub struct Descriptor {
    contents: Contents,
    notes: Vec<Note>,
}

/// A table's descriptor that [`describe`] writes: its bytes, and the
/// descriptor that they decode to, by which the write checks them as a read
/// does.
#[derive(Debug, Clone)]
pub struct Described {
    /// The bytes.
    pub bytes: Vec<u8>,
    /// The bytes decoded.
    pub descriptor: Descriptor,
}

/// Writes the descriptor of the table value `v` of the named table type `q`,
/// whose declaration `lookup` gives, and returns its bytes, with their decode.
/// Each column's cells are checked as a `.r8d` write checks them, so that a
/// value that a `.r8d` file refuses has no descriptor, and digested with
/// `threads` threads.
pub fn describe<'a, A: Access<'a>>(
    v: A,
    q: &QualifiedName,
    lookup: &dyn TypeLookup,
    threads: usize,
) -> Result<Described, R8dError> {
    let def = match lookup.find(q) {
        Some(TypeDef::Table(t)) => t,
        Some(_) => {
            return Err(R8dError::Value(
                "r8d_value",
                format!("`{q}` is not a table type, and a descriptor describes a table"),
            ));
        }
        None => return Err(super::undeclared(q)),
    };
    let parts: TableParts<'a, A> = table_parts(&def.columns, def.open, v, &[])?;
    // Each column's cells, checked as a `.r8d` write checks them, and its
    // note.
    let mut check = Writer::bare(io::sink());
    let mut notes = Vec::with_capacity(parts.columns.len());
    for ((_, cells), c) in parts.table.columns.iter().zip(&parts.columns) {
        check.begin();
        write_cells(
            &mut check,
            &c.place,
            &c.ty,
            c.form,
            *cells,
            parts.rows,
            c.zone.clone(),
        )?;
        check.end()?;
        let (buffer, zone) = Buffer::of(c.form, &c.ty);
        let levels = if buffer == Buffer::Levels {
            let ordered = matches!(c.form.kind, ColumnKind::Factor { ordered: true });
            let f = cells
                .factor(None, ordered)
                .map_err(|e| host_form_error(&c.place, e))?;
            Some(
                f.levels
                    .iter()
                    .map(|l| l.to_string())
                    .collect::<Vec<String>>(),
            )
        } else {
            None
        };
        let zone = zone.then(|| {
            c.zone
                .as_ref()
                .and_then(HostZone::name)
                .unwrap_or("")
                .to_string()
        });
        notes.push((levels, zone));
    }
    let digests =
        crate::hash::column_digests(&def.columns, &parts.table, Some(&parts.meta), v, threads);
    let declarations = crate::canonical::declaration_types_of(std::slice::from_ref(q), lookup);
    let mut f = W(Vec::new());
    f.qn(q);
    f.seq(&declarations, |w, (q, def)| {
        w.name(&q.namespace);
        crate::record::w_type_def(w, def);
    });
    parts.node(&mut f);
    for ((levels, zone), digest) in notes.iter().zip(&digests) {
        if let Some(levels) = levels {
            f.seq(levels, |w, l| w.str(l));
        }
        if let Some(zone) = zone {
            f.str(zone);
        }
        f.0.extend_from_slice(digest);
    }
    let footer = f.0;
    let mut out = Vec::with_capacity(HEAD as usize + footer.len() + TRAILER as usize);
    out.extend_from_slice(&DESCRIPTOR_MAGIC);
    out.extend_from_slice(&super::LAYOUT.to_le_bytes());
    out.extend_from_slice(&FORMAT.to_le_bytes());
    out.extend_from_slice(&footer);
    out.extend_from_slice(&(footer.len() as u64).to_le_bytes());
    out.extend_from_slice(&crate::record::crc32c(&footer).to_le_bytes());
    out.extend_from_slice(&DESCRIPTOR_MAGIC);
    // The bytes are checked as a read checks them.
    let descriptor = Descriptor::decode(&out)?;
    Ok(Described {
        bytes: out,
        descriptor,
    })
}

impl Descriptor {
    /// Decodes and checks a descriptor: the head, the trailer, and the
    /// footer's checksum; the declarations, each once in the order of their
    /// qualified names, the value's type a table type among them, and each
    /// reached from it; the table's node, as a `.r8d` read checks it; and
    /// each column's note: an open factor's levels, at least one, distinct,
    /// none with NUL; an open date-time's zone, empty where the column's
    /// form states that its vector states no zone; and 32 bytes of digest.
    /// One table has one encoding: bytes that another table, or another
    /// encoding of the same table, would hold are refused.
    pub fn decode(bytes: &[u8]) -> Result<Descriptor, R8dError> {
        let others: [(&[u8], &'static str); 4] = [
            (&MAGIC, "an R8 data file"),
            (&crate::record::MAGIC, "a declaration record"),
            (
                &crate::record::TABLE_MAGIC,
                "the record of a table's metadata",
            ),
            (
                &crate::record::COLUMN_TYPES_MAGIC,
                "the record of a table's column types",
            ),
        ];
        for (magic, what) in others {
            if bytes.starts_with(magic) {
                return Err(R8dError::NotDescriptor(Some(what)));
            }
        }
        if !bytes.starts_with(&DESCRIPTOR_MAGIC) {
            return Err(
                if !bytes.is_empty() && DESCRIPTOR_MAGIC.starts_with(bytes) {
                    R8dError::Truncated
                } else {
                    R8dError::NotDescriptor(None)
                },
            );
        }
        let head = HEAD as usize;
        let trailer = TRAILER as usize;
        if bytes.len() < head {
            return Err(R8dError::Truncated);
        }
        let layout = u32::from_le_bytes(bytes[8..12].try_into().expect("4 bytes"));
        let format = u32::from_le_bytes(bytes[12..16].try_into().expect("4 bytes"));
        if layout != super::LAYOUT || format != FORMAT {
            return Err(R8dError::Version(layout, format));
        }
        if bytes.len() < head + trailer || bytes[bytes.len() - 8..] != DESCRIPTOR_MAGIC {
            return Err(R8dError::Truncated);
        }
        let t = &bytes[bytes.len() - trailer..];
        let footer_len = u64::from_le_bytes(t[..8].try_into().expect("8 bytes"));
        let footer_crc = u32::from_le_bytes(t[8..12].try_into().expect("4 bytes"));
        let held = (bytes.len() - head - trailer) as u64;
        if footer_len > held {
            return Err(R8dError::Truncated);
        }
        if footer_len < held {
            return Err(footer_error(
                "bytes lie between the head and the footer of the descriptor",
            ));
        }
        let footer = &bytes[head..bytes.len() - trailer];
        if crate::record::crc32c(footer) != footer_crc {
            return Err(R8dError::Checksum(None));
        }
        let mut r = R {
            b: footer,
            depth: 0,
        };
        let type_name = r.qn()?;
        let declarations = r.seq(2, |r| {
            let ns = r.name()?;
            let def = crate::record::r_type_def(r)?;
            let q = QualifiedName::new(ns, def.name().clone());
            Ok((q, def))
        })?;
        let lookup = declarations_lookup(&type_name, &declarations)?;
        let def = match lookup.find(&type_name) {
            Some(TypeDef::Table(t)) => t.clone(),
            _ => {
                return Err(footer_error(format!(
                    "the type of its value, `{type_name}`, is not a table type"
                )));
            }
        };
        let rows = r.uv()?;
        let columns = r.seq(2, |r| {
            let name = r.str()?.to_string();
            let b = r.u8()?;
            let form = Form::of_byte(b).ok_or(crate::record::RecordError::Tag("column form", b))?;
            Ok((name, form))
        })?;
        let metadata = crate::record::r_table_metadata(&mut r, columns.len())?;
        let columns = table_columns(
            &def.columns,
            &format!("`{type_name}`"),
            "its table",
            rows,
            columns,
            &metadata,
            None,
        )?;
        let mut notes = Vec::with_capacity(columns.len());
        for c in &columns {
            let levels = if c.buffer == Buffer::Levels {
                let levels = r.seq(1, |r| Ok(r.str()?.to_string()))?;
                check_levels(&levels, |why| {
                    footer_error(format!("column `{}` {why}", c.name))
                })?;
                Some(levels)
            } else {
                None
            };
            let zone = if c.zone {
                let zone = r.str()?.to_string();
                if c.form.zone_unstated && !zone.is_empty() {
                    return Err(footer_error(format!(
                        "column `{}` states that its vector states no zone, and its note holds the zone {}",
                        c.name,
                        crate::problem::neutral_string(&zone)
                    )));
                }
                Some(zone)
            } else {
                None
            };
            let (digest, rest) =
                r.b.split_first_chunk::<32>()
                    .ok_or(crate::record::RecordError::Truncated)?;
            r.b = rest;
            notes.push(Note {
                levels,
                zone,
                digest: *digest,
            });
        }
        if !r.b.is_empty() {
            return Err(footer_error(
                "bytes follow the notes of the columns of its table",
            ));
        }
        if crate::canonical::reachable_count(std::slice::from_ref(&type_name), &lookup)
            != declarations.len()
        {
            return Err(footer_error(format!(
                "its declarations hold a type that `{type_name}` does not reach"
            )));
        }
        let contents = Contents {
            declaration_hash: crate::identity::declaration_hash(&type_name, &lookup),
            type_name,
            declarations,
            lookup,
            concrete: Vec::new(),
            table: Some(TableContents {
                rows,
                columns,
                metadata,
            }),
            stated: Vec::new(),
            ancestors: Vec::new(),
            compiled: Default::default(),
            slots: Vec::new(),
            description: Vec::new(),
        };
        Ok(Descriptor { contents, notes })
    }

    /// The value's type, its declarations, and its table, as a `.r8d` file's
    /// footer gives them.
    pub fn contents(&self) -> &Contents {
        &self.contents
    }

    /// The table: its rows, its columns, and its metadata.
    pub fn table(&self) -> &TableContents {
        self.contents
            .table
            .as_ref()
            .expect("a descriptor describes a table")
    }

    /// The note of each column, in order.
    pub fn notes(&self) -> &[Note] {
        &self.notes
    }

    /// The columns that a read of the cells takes, in order: each of its type,
    /// an open factor with the levels of its note and an open date-time with
    /// the zone of its note. A CSV file and a Parquet file state no missing
    /// cell of a column that admits none, so every column is optional, and
    /// [`Descriptor::check_shape()`] checks the names, so none is required.
    pub fn declared_columns(&self) -> Vec<DeclaredColumn<'_>> {
        let c = &self.contents;
        let def = match c.lookup.find(&c.type_name) {
            Some(TypeDef::Table(t)) => t.columns.as_slice(),
            _ => &[],
        };
        let sensitive: HashSet<&str> = def
            .iter()
            .filter(|c| c.sensitive)
            .map(|c| c.name.as_str())
            .collect();
        let columns = self.table().columns.iter().zip(&self.notes);
        columns
            .map(|(c, note)| {
                let mut column =
                    DeclaredColumn::new(&c.name, &c.ty).expect("a column of a table has a kind");
                column.optional = true;
                column.required = false;
                column.sensitive = sensitive.contains(c.name.as_str());
                if let Some(levels) = &note.levels {
                    column.levels = levels.iter().map(String::as_str).collect();
                    column.open = false;
                }
                if let Some(zone) = &note.zone {
                    column.zone = Some(zone.as_str()).filter(|z| !z.is_empty());
                    column.open = false;
                }
                column
            })
            .collect()
    }

    /// Checks the columns read, `names` in order, and their number of rows,
    /// `rows`, against the table that the descriptor describes.
    pub fn check_shape(&self, names: &[&str], rows: u64) -> Result<(), R8dError> {
        let t = self.table();
        if names.len() != t.columns.len() || names.iter().zip(&t.columns).any(|(a, c)| *a != c.name)
        {
            return Err(R8dError::Differs(
                String::new(),
                Differ::Columns {
                    described: t.columns.iter().map(|c| c.name.clone()).collect(),
                    read: names.iter().map(|n| n.to_string()).collect(),
                },
            ));
        }
        self.check_rows(rows)
    }

    /// Checks the number of rows read, `rows`, against that of the table that the
    /// descriptor describes.
    pub fn check_rows(&self, rows: u64) -> Result<(), R8dError> {
        let t = self.table();
        if rows != t.rows {
            return Err(R8dError::Differs(
                String::new(),
                Differ::Rows {
                    described: t.rows,
                    read: rows,
                },
            ));
        }
        Ok(())
    }

    /// The `.r8d` buffer of column `k` from the host's vector `cells`, of `rows` rows, those
    /// of the descriptor or some of them, by the column's type and form, which the host reads
    /// as a file's buffer ([`ColumnBuffer::cells`]). An open factor's buffer
    /// holds the levels of the column's note and the code of each cell's
    /// label among them, and an open date-time's the zone of its note; a
    /// cell's label that the note does not hold is refused as cells that
    /// differ, and a level of the vector that no cell uses is dropped.
    /// The cells are checked as a `.r8d` write checks them.
    pub fn buffer<'a, A: Access<'a>>(
        &self,
        k: usize,
        cells: A,
        rows: usize,
    ) -> Result<ColumnBuffer, R8dError> {
        let t = self.table();
        let c = &t.columns[k];
        let note = &self.notes[k];
        let n = rows;
        let place = column_place(&[], &c.name);
        let mut w = Writer::bare(Vec::new());
        w.begin();
        match &note.levels {
            Some(levels) => open_codes(&mut w, c, &place, levels, cells, n)?,
            None => {
                let zone = note.zone.as_ref().map(|z| {
                    if z.is_empty() {
                        HostZone::Unset
                    } else {
                        HostZone::Named(Cow::Owned(z.clone()))
                    }
                });
                write_cells(&mut w, &place, &c.ty, c.form, cells, n, zone)?;
            }
        }
        w.end()?;
        let (bytes, buffers) = w.into_parts()?;
        let (len, crc) = buffers[0];
        Ok(ColumnBuffer {
            k,
            rows,
            src: Cursor::new(bytes),
            stage: Vec::new(),
            slot: Slot {
                offset: 0,
                len,
                crc,
            },
        })
    }

    /// Checks the digest of each column of the table value `v` of the type `q`,
    /// whose declaration `lookup` gives, against the descriptor's of the column
    /// of its name, with `threads` threads, and refuses the columns whose cells
    /// differ ([`Differ::Cells`]). `v` holds every column described, or some of
    /// them, of which it is a raven where the descriptor's type requires another.
    pub fn check_cells<'a, A: Access<'a>>(
        &self,
        v: A,
        q: &QualifiedName,
        lookup: &dyn TypeLookup,
        threads: usize,
    ) -> Result<(), R8dError> {
        let Some(TypeDef::Table(def)) = lookup.find(q) else {
            return Err(super::undeclared(q));
        };
        let place = super::place_of(&[]);
        let t = v
            .table(&def.columns, def.open)
            .map_err(|e| host_form_error(&place, e))?;
        let meta = v
            .table_metadata(&def.columns, &t)
            .map_err(|e| host_form_error(&place, e))?;
        let digests = crate::hash::column_digests(&def.columns, &t, Some(&meta), v, threads);
        let described = self.table().columns.iter().map(|c| c.name.as_str());
        let notes: HashMap<&str, &Note> = described.zip(&self.notes).collect();
        let is_same =
            |name: &str, d: &[u8; 32]| notes.get(name).is_some_and(|note| note.digest == *d);
        let differ: Vec<String> = t
            .columns
            .iter()
            .zip(&digests)
            .filter(|((name, _), d)| !is_same(name, d))
            .map(|((name, _), _)| name.to_string())
            .collect();
        if differ.is_empty() {
            Ok(())
        } else {
            Err(R8dError::Differs(String::new(), Differ::Cells(differ)))
        }
    }
}

/// Writes the buffer of the open factor `c` from the host's vector `cells`:
/// the levels of its note, then the code of each cell's label among them.
fn open_codes<'a, A: Access<'a>>(
    w: &mut Writer<Vec<u8>>,
    c: &Column,
    place: &str,
    levels: &[String],
    cells: A,
    n: usize,
) -> Result<(), R8dError> {
    let ordered = matches!(c.form.kind, ColumnKind::Factor { ordered: true });
    let f = cells
        .factor(None, ordered)
        .map_err(|e| host_form_error(place, e))?;
    if let Some(e) = f.problems.into_iter().next() {
        return Err(host_form_error(place, e));
    }
    let differs = || R8dError::Differs(String::new(), Differ::Cells(vec![c.name.clone()]));
    let at: HashMap<&str, i32> = levels
        .iter()
        .enumerate()
        .map(|(i, l)| (l.as_str(), i as i32 + 1))
        .collect();
    // The code among the note's levels of each of the vector's levels; a
    // level that no cell uses need not be among them.
    let map: Vec<Option<i32>> = f
        .levels
        .iter()
        .map(|l| at.get(l.as_ref()).copied())
        .collect();
    w.dictionary(levels)?;
    let mut stage = vec![0i32; n.min(STAGE / 4)];
    let mut start = 0;
    while start < n {
        let end = (start + stage.len()).min(n);
        if f.codes.read(start, &mut stage[..end - start]) != end - start {
            return Err(differs());
        }
        for code in &mut stage[..end - start] {
            if *code == MISSING_CODE {
                continue;
            }
            *code = usize::try_from(*code)
                .ok()
                .and_then(|k| k.checked_sub(1))
                .and_then(|k| map.get(k).copied().flatten())
                .ok_or_else(differs)?;
        }
        w.i32s(&stage[..end - start])?;
        start = end;
    }
    Ok(())
}

/// The `.r8d` buffer of a column that a descriptor's read makes from a
/// host's vector ([`Descriptor::buffer`]).
pub struct ColumnBuffer {
    k: usize,
    rows: usize,
    src: Cursor<Vec<u8>>,
    stage: Vec<u8>,
    slot: Slot,
}

impl ColumnBuffer {
    /// The cells of the buffer, which the host reads into its own vector as
    /// it reads a column of a `.r8d` file ([`super::Reader::column`]).
    pub fn cells<'c>(&'c mut self, d: &'c Descriptor) -> Cells<'c> {
        let c = &d.table().columns[self.k];
        Cells {
            ty: &c.ty,
            form: c.form,
            buffer: c.buffer,
            len: self.rows,
            zone_prefix: c.zone,
            scalar: false,
            place: Place::Column(&c.name),
            source: Source::Buffer {
                src: &mut self.src,
                stage: &mut self.stage,
                slot: self.slot,
            },
        }
    }
}

/// The message `descriptor_large` of a write of the Parquet file `label` by
/// the function `caller`, by its qualified name, whose key `r8` holds the
/// descriptor `described` in base64, from [`LARGE_KEY`] bytes of the key on:
/// its size, the open factors whose levels make it large, and what to do;
/// `None` below it. A host raises it once the file is written.
///
/// ```text
/// The descriptor in the key `r8` of `v.parquet` is 11.8 MiB, of which the levels of `seqnames` hold 11.7 MiB: every reader of a Parquet file reads its key-value metadata when it opens the file. [descriptor_large]
///   Suggestion: type_character() holds `seqnames` as text, without levels in the key, where its values are identifiers or free text
/// ```
pub fn key_message(label: &str, caller: &str, described: &Described) -> Option<Diagnostic> {
    // Base64 writes 4 bytes for each 3, the last ones padded.
    let size = (described.bytes.len() as u64).div_ceil(3) * 4;
    if size < LARGE_KEY {
        return None;
    }
    let d = &described.descriptor;
    let levels: Vec<(String, u64)> = d
        .table()
        .columns
        .iter()
        .zip(&d.notes)
        .filter_map(|(c, n)| {
            let held: u64 = n
                .levels
                .as_ref()?
                .iter()
                .map(|l| l.len() as u64 + uv_len(l.len() as u64))
                .sum();
            Some((c.name.clone(), held * 4 / 3))
        })
        .collect();
    key_diagnostic(label, caller, size, &levels)
}

/// The bytes of the variable-length integer `x` of the record codec.
fn uv_len(mut x: u64) -> u64 {
    let mut n = 1;
    while x >= 0x80 {
        x >>= 7;
        n += 1;
    }
    n
}

/// The record of [`key_message`]: the key of `size` bytes, and `levels`, each
/// open factor's name and the bytes of the key that its levels hold. The
/// headline names the three open factors whose levels hold the most where
/// they hold at least half of the key, and the suggestion holds the first as
/// text; otherwise it suggests the write without the descriptor. A key above
/// [`KEY_LIMIT`] adds the reader's limit to both.
fn key_diagnostic(
    label: &str,
    caller: &str,
    size: u64,
    levels: &[(String, u64)],
) -> Option<Diagnostic> {
    use crate::diagnostic::call::{CallExpr, call, field_type, logical, reference};
    use crate::ir::FieldType;
    use crate::text::{format_size, format_size_with_bytes};
    if size < LARGE_KEY {
        return None;
    }
    let mut large: Vec<&(String, u64)> = levels.iter().filter(|(_, b)| *b > 0).collect();
    large.sort_by(|a, b| b.1.cmp(&a.1).then_with(|| a.0.cmp(&b.0)));
    large.truncate(3);
    let held: u64 = large.iter().map(|(_, b)| *b).sum();
    let named = held * 2 >= size;
    let of = if named {
        let parts: Vec<String> = large
            .iter()
            .enumerate()
            .map(|(i, (name, b))| {
                if i == 0 {
                    format!("the levels of `{name}` hold {}", format_size(*b))
                } else {
                    format!("those of `{name}` {}", format_size(*b))
                }
            })
            .collect();
        format!(", of which {}", crate::problem::and_list(&parts))
    } else {
        String::new()
    };
    let over = size > KEY_LIMIT;
    let refused = if over {
        format!(
            ", and a reader that limits it to {}, as arrow does by default, refuses the file",
            format_size_with_bytes(KEY_LIMIT)
        )
    } else {
        String::new()
    };
    let mut suggestions = vec![match large.first().filter(|_| named) {
        // `field_type()` writes every character type.
        Some((name, _)) => Suggestion::call(
            field_type(&FieldType::Character(Default::default()))?,
            format!(
                "holds `{name}` as text, without levels in the key, where its values are identifiers or free text"
            ),
        ),
        None => Suggestion::call(
            call(
                caller,
                &[
                    ("x", reference("x")),
                    ("", CallExpr::Text(label.to_string())),
                    ("descriptor", logical(false)),
                    ("overwrite", logical(true)),
                ],
            ),
            "writes the file again without its descriptor",
        ),
    }];
    if over {
        suggestions.push(Suggestion::words(
            "raise the reader's limit of the size of metadata to read the file as written",
        ));
    }
    Some(Diagnostic::checked(Diagnostic {
        function: Some(caller.to_string()),
        suggestions,
        ..Diagnostic::new(
            "descriptor_large",
            Kind::Cost,
            Severity::Info,
            format!(
                "The descriptor in the key `r8` of `{label}` is {}{of}: every reader of a Parquet file reads its key-value metadata when it opens the file{refused}.",
                format_size(size)
            ),
        )
    }))
}

/// The summary of the writes that a command counted, each function with its
/// number of calls, whose message `descriptor_large` the command printed
/// once: `None` where it counted none.
///
/// ```text
/// `r8write_table()` wrote a descriptor of 1 MB or more into the key `r8` of a Parquet file in 3 further calls. [descriptor_large_repeated]
/// ```
pub fn descriptor_large_repeated(calls: &[(String, u64)], s: &dyn Syntax) -> Option<Diagnostic> {
    let code = "descriptor_large_repeated";
    Diagnostic::summary(code, Kind::Cost, calls, true, s, |f, further| match f {
        Some(f) => format!(
            "{f} wrote a descriptor of 1 MB or more into the key `r8` of a Parquet file in {further}."
        ),
        None => format!(
            "Calls wrote a descriptor of 1 MB or more into the key `r8` of a Parquet file in {further}."
        ),
    })
}

/// The summary of the writes that a command counted, each function with its
/// number of calls, whose message `descriptor_kept`, of a descriptor that an
/// earlier write left beside the file, the command printed once: `None` where
/// it counted none.
///
/// ```text
/// `r8write_table()` kept an earlier descriptor beside the file that it wrote in 3 further calls. [descriptor_kept_repeated]
/// ```
pub fn descriptor_kept_repeated(calls: &[(String, u64)], s: &dyn Syntax) -> Option<Diagnostic> {
    let code = "descriptor_kept_repeated";
    Diagnostic::summary(code, Kind::Cost, calls, true, s, |f, further| match f {
        Some(f) => {
            format!("{f} kept an earlier descriptor beside the file that it wrote in {further}.")
        }
        None => {
            format!(
                "Calls kept an earlier descriptor beside the file that each wrote in {further}."
            )
        }
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_refusal_of_cells_that_differ_names_the_columns_and_the_descriptor() {
        let e = R8dError::Differs(String::new(), Differ::Cells(vec!["sbp".into()]))
            .with_descriptor("`v.csv.r8h`");
        assert_eq!(e.code(), "descriptor_cells");
        assert_eq!(
            e.text("`v.csv`", &crate::problem::Neutral),
            "`v.csv` holds other cells than its descriptor `v.csv.r8h` (the column types that R8::write_table() writes with the table) describes, in the column `sbp`."
        );
        let e = R8dError::Differs(
            String::new(),
            Differ::Rows {
                described: 3,
                read: 2,
            },
        );
        assert_eq!(e.code(), "descriptor_rows");
        assert_eq!(
            e.text("`v.csv`", &crate::problem::Neutral),
            "`v.csv` holds 2 rows, and its descriptor (the column types that R8::write_table() writes with the table) describes 3 rows."
        );
        let e = R8dError::Differs(
            String::new(),
            Differ::Columns {
                described: vec!["a".into(), "b".into()],
                read: vec!["b".into(), "a".into()],
            },
        );
        assert_eq!(e.code(), "descriptor_columns");
        assert_eq!(
            e.text("`v.csv`", &crate::problem::Neutral),
            "`v.csv` holds the columns that its descriptor (the column types that R8::write_table() writes with the table) describes in another order: column 1 is `b`, and its descriptor describes `a` there."
        );
        let e = R8dError::Differs(
            String::new(),
            Differ::Columns {
                described: vec!["a".into(), "b".into()],
                read: vec!["a".into(), "c".into()],
            },
        );
        assert_eq!(
            e.text("`v.csv`", &crate::problem::Neutral),
            "`v.csv` holds the column `c`, which its descriptor (the column types that R8::write_table() writes with the table) does not describe, and lacks the column `b`, which its descriptor describes."
        );
    }

    #[test]
    fn the_bytes_of_another_kind_are_no_descriptor() {
        let mut file = MAGIC.to_vec();
        file.extend_from_slice(&[0; 30]);
        assert_eq!(
            Descriptor::decode(&file).unwrap_err(),
            R8dError::NotDescriptor(Some("an R8 data file"))
        );
        assert_eq!(
            Descriptor::decode(b"id,sbp\n1,120\n").unwrap_err(),
            R8dError::NotDescriptor(None)
        );
        assert_eq!(
            Descriptor::decode(&DESCRIPTOR_MAGIC[..4]).unwrap_err(),
            R8dError::Truncated
        );
        let mut other = DESCRIPTOR_MAGIC.to_vec();
        other.extend_from_slice(&(super::super::LAYOUT + 1).to_le_bytes());
        other.extend_from_slice(&FORMAT.to_le_bytes());
        other.extend_from_slice(&[0; 20]);
        assert_eq!(
            Descriptor::decode(&other).unwrap_err(),
            R8dError::Version(super::super::LAYOUT + 1, FORMAT)
        );
    }

    /// The descriptor of the footer `footer`: the head, the footer, and the
    /// trailer.
    fn wrap(footer: &[u8]) -> Vec<u8> {
        let mut out = DESCRIPTOR_MAGIC.to_vec();
        out.extend_from_slice(&super::super::LAYOUT.to_le_bytes());
        out.extend_from_slice(&FORMAT.to_le_bytes());
        out.extend_from_slice(footer);
        out.extend_from_slice(&(footer.len() as u64).to_le_bytes());
        out.extend_from_slice(&crate::record::crc32c(footer).to_le_bytes());
        out.extend_from_slice(&DESCRIPTOR_MAGIC);
        out
    }

    #[test]
    fn a_descriptor_describes_a_table_by_the_declarations_it_reaches() {
        let docs = crate::rules::DocumentSet::from(vec![
            crate::ir::IrDocument::from_json(
                r#"{"$ir": 1, "namespace": "t", "types": [
                {"kind": "struct", "name": "S", "description": "", "version": 1,
                 "fields": [{"name": "x", "type": {"kind": "double"}, "description": ""}]},
                {"kind": "table", "name": "T", "description": "", "version": 1,
                 "columns": [], "open": true}]}"#,
                &crate::rules::NoLookup,
            )
            .unwrap(),
        ]);
        // The type name and the declarations of `types`.
        let head = |q: &str, types: &[&str]| {
            let mut f = W(Vec::new());
            f.qn(&QualifiedName::parse(q).unwrap());
            let declarations: Vec<(QualifiedName, TypeDef)> = types
                .iter()
                .map(|t| {
                    let q = QualifiedName::parse(t).unwrap();
                    let def = docs.find(&q).unwrap().clone();
                    (q, def)
                })
                .collect();
            f.seq(&declarations, |w, (q, def)| {
                w.name(&q.namespace);
                crate::record::w_type_def(w, def);
            });
            f
        };
        // The node of a table of no rows and no columns.
        let empty = |f: &mut W| {
            f.uv(0);
            f.seq(&[] as &[u8], |_, _| {});
            crate::record::w_table_metadata(f, &crate::metadata::TableMetadata::empty(0));
        };
        let mut f = head("t::T", &["t::T"]);
        empty(&mut f);
        let d = Descriptor::decode(&wrap(&f.0)).unwrap();
        assert_eq!(d.table().rows, 0);
        assert!(d.notes().is_empty());
        let e = Descriptor::decode(&wrap(&head("t::S", &["t::S"]).0)).unwrap_err();
        assert_eq!(e.code(), "r8d_footer");
        assert!(e.to_string().contains("`t::S`, is not a table type"), "{e}");
        let mut f = head("t::T", &["t::S", "t::T"]);
        empty(&mut f);
        let e = Descriptor::decode(&wrap(&f.0)).unwrap_err();
        assert_eq!(e.code(), "r8d_footer");
        assert!(e.to_string().contains("does not reach"), "{e}");
    }

    #[test]
    fn a_read_names_the_descriptor_where_it_finds_it() {
        let file = Found::File("v.csv.r8h");
        assert_eq!(file.subject("v.csv"), "`v.csv.r8h`");
        assert_eq!(file.label(), "`v.csv.r8h`");
        assert_eq!(file.by(), "the column types of v.csv.r8h");
        assert_eq!(file.citation(), "its descriptor `v.csv.r8h`");
        assert_eq!(Found::Key.citation(), "the descriptor stored in the file");
        assert_eq!(
            Found::Key.subject("v.parquet"),
            "the key `r8` of `v.parquet`"
        );
        assert_eq!(Found::Key.label(), "");
        assert_eq!(Found::Key.by(), "the column types stored in the file");
        let q = QualifiedName::parse("lab::Visits").unwrap();
        let refused = |given, file, found| {
            let r = TypeRefused {
                given,
                described: &q,
                file,
                found,
            };
            crate::diagnostic::Diagnostic::refusal(&r, &crate::problem::Neutral)
                .render(&crate::problem::Neutral)
        };
        assert_eq!(
            refused(Some("lab::Visits"), "v.csv", &file),
            "`type` must be left out, or be `lab::Visits` as the descriptor `v.csv.r8h` declares it (the column types that R8::write_table() writes with the table), not `lab::Visits` under another declaration. [descriptor_type]\n    \
             Expected: `lab::Visits` under the declaration that the descriptor `v.csv.r8h` holds, or no `type`\n    \
             Received: the R8 type `lab::Visits`\n  \
             Suggestion: read_table(file) reads the file by its descriptor, as a value of `lab::Visits`;\n              \
             read_table(file, type = type, descriptor = false) reads the cells alone, as `type`"
        );
        assert!(
            refused(Some("lab::Labs"), "v.parquet", &Found::Key).starts_with(
                "`type` must be left out, or be `lab::Visits` as the descriptor in the key `r8` of `v.parquet` declares it (the column types that R8::write_table() writes with the table), not `lab::Labs`. [descriptor_type]"
            )
        );
        let none = refused(None, "v.csv", &file);
        assert!(none.starts_with(
            "`type` must be left out, or be `lab::Visits` as the descriptor `v.csv.r8h` declares it (the column types that R8::write_table() writes with the table), not a R8::table()."
        ));
        assert!(none.contains("Received: a R8::table()"), "{none}");
    }

    #[test]
    fn a_large_key_is_stated_with_the_levels_that_make_it_large() {
        use crate::problem::r::RSyntax;
        let w = "R8::write_table";
        let text = |size, levels: &[(String, u64)]| {
            key_diagnostic("v.parquet", w, size, levels).map(|d| d.render(&RSyntax))
        };
        assert_eq!(text(LARGE_KEY - 1, &[]), None);
        let d = key_diagnostic("v.parquet", w, 2_000_000, &[]).unwrap();
        assert_eq!(
            (d.code.as_str(), d.kind, d.severity, d.function.as_deref()),
            ("descriptor_large", Kind::Cost, Severity::Info, Some(w))
        );
        assert_eq!(
            text(
                12_400_000,
                &[("seqnames".into(), 12_300_000), ("id".into(), 0)]
            )
            .unwrap(),
            "The descriptor in the key `r8` of `v.parquet` is 11.8 MiB, of which the levels of `seqnames` hold 11.7 MiB: every reader of a Parquet file reads its key-value metadata when it opens the file. [descriptor_large]\n  Suggestion: type_character() holds `seqnames` as text, without levels in the key, where its values are identifiers or free text"
        );
        // Levels that hold less than half of the key: the write again
        // without the descriptor.
        assert_eq!(
            text(2_000_000, &[("site".into(), 900_000)]).unwrap(),
            "The descriptor in the key `r8` of `v.parquet` is 1.91 MiB: every reader of a Parquet file reads its key-value metadata when it opens the file. [descriptor_large]\n  Suggestion: r8write_table(x, \"v.parquet\", descriptor = FALSE, overwrite = TRUE) writes the file again without its descriptor"
        );
        assert!(
            text(KEY_LIMIT, &[])
                .unwrap()
                .starts_with("The descriptor in the key `r8` of `v.parquet` is 95.4 MiB: every reader of a Parquet file reads its key-value metadata when it opens the file. [")
        );
        assert_eq!(
            text(139_200_000, &[("site".into(), 139_100_000)]).unwrap(),
            "The descriptor in the key `r8` of `v.parquet` is 133 MiB, of which the levels of `site` hold 133 MiB: every reader of a Parquet file reads its key-value metadata when it opens the file, and a reader that limits it to 95.4 MiB (100,000,000 B), as arrow does by default, refuses the file. [descriptor_large]\n  Suggestion: type_character() holds `site` as text, without levels in the key, where its values are identifiers or free text;\n              raise the reader's limit of the size of metadata to read the file as written"
        );
    }

    #[test]
    fn the_counted_writes_of_a_large_key_are_one_summary() {
        use crate::problem::r::RSyntax;
        assert_eq!(descriptor_large_repeated(&[], &RSyntax), None);
        let d = descriptor_large_repeated(&[("R8::write_table".into(), 3)], &RSyntax).unwrap();
        assert_eq!(
            d.render(&RSyntax),
            "`r8write_table()` wrote a descriptor of 1 MB or more into the key `r8` of a Parquet file in 3 further calls. [descriptor_large_repeated]"
        );
        assert_eq!(d.function.as_deref(), Some("R8::write_table"));
        let d = descriptor_large_repeated(
            &[("R8::write_table".into(), 2), ("R8::write".into(), 1)],
            &RSyntax,
        )
        .unwrap();
        assert_eq!(
            d.render(&RSyntax),
            "Calls wrote a descriptor of 1 MB or more into the key `r8` of a Parquet file in 3 further calls. [descriptor_large_repeated]\n  `r8write_table()`: 2 further calls\n  `r8write()`: 1 further call"
        );
    }

    #[test]
    fn the_counted_writes_beside_a_descriptor_are_one_summary() {
        use crate::problem::r::RSyntax;
        assert_eq!(descriptor_kept_repeated(&[], &RSyntax), None);
        let d = descriptor_kept_repeated(&[("R8::write_table".into(), 3)], &RSyntax).unwrap();
        assert_eq!(
            d.render(&RSyntax),
            "`r8write_table()` kept an earlier descriptor beside the file that it wrote in 3 further calls. [descriptor_kept_repeated]"
        );
    }
}
