//! The declaration record: a compact binary encoding of declarations, which
//! a host persists with its type objects and reads back to register them.
//!
//! A record is a header and a payload. The header holds the magic bytes
//! `R8D\0`, the format version, the version of `rtemis-r8` that wrote it,
//! and the CRC-32C of the payload, four bytes little-endian. The payload is a
//! sequence of entries, each a declaration (a type, a trait, an impl, a
//! function, or a workflow) with the namespace it belongs to.
//!
//! The writer and the reader are written by hand over the IR types, so the code
//! is the format. Every struct is destructured without `..`, every enum tag is
//! an explicit literal, and the writer's methods are typed, so a change to an
//! IR type fails to compile here until the format accounts for it. The encoder
//! writes [`FORMAT`], the one format the decoder reads, into the current IR
//! types, and the decoder reads a record whose writer has the major and minor
//! version of this crate ([`reads_writer`]). Optional members and booleans
//! pack into one flag byte per node, whose unused bits are rejected; varints
//! are canonical; every length is checked against the bytes that remain; trees
//! have a depth limit; trailing bytes are rejected. One declaration has one
//! encoding.
//!
//! The same primitives encode the metadata of a table value
//! ([`crate::metadata::TableMetadata`]) in a record of its own: the magic
//! bytes `R8M\0`, the format version, and the CRC-32C of the payload, with no
//! version of the writer, so that a value's metadata has one encoding in every
//! build of one format ([`encode_table_metadata`]).

use std::collections::BTreeMap;
use std::fmt;

use crate::ir::{
    BaseElement, BaseShape, Bound, CharacterType, ClassSystem, ColumnDef, DoubleType, EnumDef,
    FieldDef, FieldType, FunctionDef, HostDefault, ImplDef, ImplMethod, IntegerType, Literal,
    Logic, MethodDef, Operator, Param, ParamDef, RequiredField, Resolve, ReturnType, RuleDef,
    SelfMarker, StructDef, TableDef, TraitDef, TypeDef, TypeRef, Typed, TypedImplMethod,
    VariantDef, VariantKind, WorkflowDef,
};
use crate::ir::{Closure, Element, Spelling};
use crate::name::{MethodName, Name, QualifiedName};
use crate::rules::read::{PathFound, ReadFault};

mod consent;
mod file_value;
mod workflow;

pub use consent::{decode_consent, encode_consent};
pub use file_value::{FileValue, decode_file_value, encode_file_value};

/// The magic bytes that open a record.
pub const MAGIC: [u8; 4] = *b"R8D\0";

/// The format version this crate writes. It is 1 until the first release of
/// R8 on CRAN, and a change of the layout changes the crate's minor version,
/// which the header of a declaration record and of a record of column types
/// carries ([`reads_writer`]). The metadata of a table and a `.r8d` file carry
/// no version of their writer, so that their bytes are equal in every build.
pub const FORMAT: u32 = 1;

/// The magic bytes that open a record of a table's metadata.
pub const TABLE_MAGIC: [u8; 4] = *b"R8M\0";

/// The magic bytes that open a record of the types of a table's columns.
pub const COLUMN_TYPES_MAGIC: [u8; 4] = *b"R8K\0";

/// The deepest nesting of field types, expressions, and semi-structured values a record
/// holds.
const MAX_DEPTH: u32 = 128;

/// A declaration of a record entry.
#[derive(Debug, Clone, PartialEq)]
pub enum Declaration {
    /// A struct or an enum.
    Type(TypeDef),
    /// A trait.
    Trait(TraitDef),
    /// An impl.
    Impl(ImplDef),
    /// A function.
    Function(FunctionDef),
    /// A workflow.
    Workflow(WorkflowDef),
}

impl Declaration {
    /// What the declaration declares: "type", "trait", "impl", "function", or
    /// "workflow".
    pub fn kind(&self) -> &'static str {
        match self {
            Declaration::Type(_) => "type",
            Declaration::Trait(_) => "trait",
            Declaration::Impl(_) => "impl",
            Declaration::Function(_) => "function",
            Declaration::Workflow(_) => "workflow",
        }
    }

    /// The name that the declaration declares; an impl declares none.
    pub fn name(&self) -> Option<&Name> {
        match self {
            Declaration::Type(t) => Some(t.name()),
            Declaration::Trait(t) => Some(&t.name),
            Declaration::Function(f) => Some(&f.name),
            Declaration::Workflow(w) => Some(&w.name),
            Declaration::Impl(_) => None,
        }
    }
}

/// One entry of a record: a declaration and its namespace.
#[derive(Debug, Clone, PartialEq)]
pub struct Entry {
    /// The namespace the declaration belongs to.
    pub namespace: Name,
    /// The declaration.
    pub declaration: Declaration,
}

/// The namespace and the type of each of `entries`, where each declares a
/// struct or an enum; `None` where one declares another, so that a reader
/// takes all of a record or none of it.
pub fn types(entries: Vec<Entry>) -> Option<Vec<(Name, TypeDef)>> {
    entries
        .into_iter()
        .map(|e| match e.declaration {
            Declaration::Type(t) => Some((e.namespace, t)),
            _ => None,
        })
        .collect()
}

/// A borrowed declaration, for encoding without a copy.
#[derive(Debug, Clone, Copy)]
pub enum DeclarationRef<'a> {
    /// A struct or an enum.
    Type(&'a TypeDef),
    /// A trait.
    Trait(&'a TraitDef),
    /// An impl.
    Impl(&'a ImplDef),
    /// A function.
    Function(&'a FunctionDef),
    /// A workflow.
    Workflow(&'a WorkflowDef),
}

/// Why a record could not be read.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum RecordError {
    /// The bytes do not start with [`MAGIC`].
    Magic,
    /// The record's format version is another than [`FORMAT`]; `writer` is
    /// the version of `rtemis-r8` that wrote it.
    Newer {
        /// The record's format version.
        format: u32,
        /// The writing version of `rtemis-r8`.
        writer: String,
    },
    /// The record was written by `rtemis-r8` of another major or minor
    /// version, the version named ([`reads_writer`]).
    Writer(String),
    /// The payload does not match the header's CRC-32C.
    Checksum,
    /// The bytes end inside a value.
    Truncated,
    /// A varint is overlong or overflows its type.
    Varint,
    /// A tag or flag byte holds a value the format does not define.
    Tag(&'static str, u8),
    /// A string is not UTF-8.
    Utf8,
    /// A name does not satisfy the naming rules.
    Name(String),
    /// A tree nests deeper than the limit.
    Depth,
    /// An expression nests deeper than [`crate::rules::MAX_EXPRESSION_DEPTH`], which
    /// the declaration's check refuses.
    ExpressionDepth,
    /// An object or a map repeats a key, or a map's keys are out of order.
    Key(String),
    /// A number of a `type_semi_structured()` value in a `.r8d` file in another form
    /// than its one encoding, as its ECMAScript text: a whole number of
    /// magnitude at most 2^53 at the tag of a double, or another number at
    /// the tags of an integer.
    Number(String),
    /// Bytes follow the last entry.
    Trailing,
    /// The bytes do not start with [`TABLE_MAGIC`].
    TableMagic,
    /// A record of a table's metadata has another format than [`FORMAT`].
    TableFormat(u32),
    /// A record of a table's metadata breaks a rule of its form, stated.
    TableForm(String),
    /// The bytes do not start with [`COLUMN_TYPES_MAGIC`].
    ColumnTypesMagic,
    /// A record of column types has another format than [`FORMAT`].
    ColumnTypesFormat(u32),
    /// A record of column types was written by `rtemis-r8` of another major or
    /// minor version, the version named ([`reads_writer`]).
    ColumnTypesWriter(String),
    /// A record of column types breaks a rule of its form, stated.
    ColumnTypesForm(String),
    /// The bytes do not start with the magic of the record of a file or of a directory
    /// ([`encode_file_value`]).
    FileMagic,
    /// The record of a file or of a directory has another format than [`FORMAT`].
    FileFormat(u32),
    /// The record of a file or of a directory was written by `rtemis-r8` of another major
    /// or minor version, the version named ([`reads_writer`]).
    FileWriter(String),
    /// The record of a file or of a directory breaks a rule of its form, stated.
    FileForm(&'static str),
}

impl fmt::Display for RecordError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            RecordError::Magic => f.write_str("the bytes are not an R8 declaration record"),
            RecordError::Newer { format, writer } => write!(
                f,
                "the record has format {format}, written by rtemis-r8 {writer}; this rtemis-r8 {} reads format {FORMAT}",
                env!("CARGO_PKG_VERSION")
            ),
            RecordError::Writer(writer) => write!(
                f,
                "the record was written by rtemis-r8 {writer}; this rtemis-r8 {} reads the records of rtemis-r8 {}",
                env!("CARGO_PKG_VERSION"),
                release(env!("CARGO_PKG_VERSION"))
            ),
            RecordError::Checksum => {
                f.write_str("the record's checksum does not match its content")
            }
            RecordError::Truncated => f.write_str("the record ends inside a value"),
            RecordError::Varint => {
                f.write_str("the record holds an overlong or overflowing integer")
            }
            RecordError::Tag(what, t) => write!(f, "the record holds {t} as a {what} tag"),
            RecordError::Utf8 => f.write_str("the record holds a string that is not UTF-8"),
            RecordError::Name(s) => write!(f, "the record holds an invalid name `{s}`"),
            RecordError::Depth => write!(f, "the record nests deeper than {MAX_DEPTH} levels"),
            RecordError::ExpressionDepth => write!(
                f,
                "the record holds an expression that nests deeper than {} levels",
                crate::rules::MAX_EXPRESSION_DEPTH
            ),
            RecordError::Key(k) => write!(f, "the record repeats or misorders the key `{k}`"),
            RecordError::Number(x) => {
                write!(f, "the record holds the number {x} in a second encoding")
            }
            RecordError::Trailing => f.write_str("bytes follow the record's last entry"),
            RecordError::TableMagic => {
                f.write_str("the bytes are not the record of an R8 table's metadata")
            }
            RecordError::TableFormat(format) => write!(
                f,
                "the table's metadata has record format {format}; this rtemis-r8 {} reads format {FORMAT}",
                env!("CARGO_PKG_VERSION")
            ),
            RecordError::TableForm(why) => {
                write!(f, "the record of a table's metadata is invalid: {why}")
            }
            RecordError::ColumnTypesMagic => {
                f.write_str("the bytes are not the record of an R8 table's column types")
            }
            RecordError::ColumnTypesFormat(format) => write!(
                f,
                "the column types have record format {format}; this rtemis-r8 {} reads format {FORMAT}",
                env!("CARGO_PKG_VERSION")
            ),
            RecordError::ColumnTypesWriter(writer) => write!(
                f,
                "the column types were written by rtemis-r8 {writer}; this rtemis-r8 {} reads the column types of rtemis-r8 {}",
                env!("CARGO_PKG_VERSION"),
                release(env!("CARGO_PKG_VERSION"))
            ),
            RecordError::ColumnTypesForm(why) => {
                write!(f, "the record of column types is invalid: {why}")
            }
            RecordError::FileMagic => {
                f.write_str("the bytes are not the record of a file or of a directory")
            }
            RecordError::FileFormat(format) => write!(
                f,
                "the record has format {format}; this rtemis-r8 {} reads format {FORMAT}",
                env!("CARGO_PKG_VERSION")
            ),
            // The words of a declaration's record of another writer.
            RecordError::FileWriter(writer) => RecordError::Writer(writer.clone()).fmt(f),
            RecordError::FileForm(why) => write!(f, "the record is invalid: {why}"),
        }
    }
}

impl std::error::Error for RecordError {}

impl RecordError {
    /// The code of the refusal of a record with this fault
    /// ([`crate::diagnostic::records::RecordRefused`]): `record_format` for
    /// bytes of another format than this crate reads, `record_writer_version`
    /// for a record that `rtemis-r8` of another major or minor version wrote,
    /// and `record_damaged` for a record of this format and writer that does
    /// not decode.
    pub fn code(&self) -> &'static str {
        match self {
            RecordError::Magic
            | RecordError::Newer { .. }
            | RecordError::TableMagic
            | RecordError::TableFormat(_)
            | RecordError::ColumnTypesMagic
            | RecordError::ColumnTypesFormat(_)
            | RecordError::FileMagic
            | RecordError::FileFormat(_) => "record_format",
            RecordError::Writer(_)
            | RecordError::ColumnTypesWriter(_)
            | RecordError::FileWriter(_) => "record_writer_version",
            _ => "record_damaged",
        }
    }

    /// Whether the fault is one of the decoding of entries after a header
    /// that this crate reads: a record that another build of this release
    /// wrote, of another layout, gives one.
    pub fn is_decoding_failure(&self) -> bool {
        matches!(
            self,
            RecordError::Truncated
                | RecordError::Varint
                | RecordError::Tag(..)
                | RecordError::Utf8
                | RecordError::Name(_)
                | RecordError::Depth
                | RecordError::ExpressionDepth
                | RecordError::Key(_)
                | RecordError::Number(_)
                | RecordError::Trailing
        )
    }
}

/// The major and minor version of the crate version `version`: `0.7` of
/// `0.7.2`.
pub fn release(version: &str) -> String {
    version.split('.').take(2).collect::<Vec<_>>().join(".")
}

/// Whether this crate reads a record written by `rtemis-r8` of the version
/// `writer`: the two have one major and minor version. A layout of a record
/// changes with the minor version, so a record of another patch version reads.
/// Two builds of one version with different layouts are not told apart: a
/// package built with one is reinstalled with the other.
pub fn reads_writer(writer: &str) -> bool {
    release(writer) == release(env!("CARGO_PKG_VERSION"))
}

pub(crate) type Res<T> = Result<T, RecordError>;

/// The frame of a record that states its writer: the magic bytes, [`FORMAT`], the version of
/// `rtemis-r8` that writes it, the CRC-32C of the payload, four bytes little-endian, and the
/// payload.
struct Frame {
    magic: [u8; 4],
    /// The fault of bytes with another magic.
    other: RecordError,
    /// The fault of another format.
    format: fn(u32) -> RecordError,
    /// The fault of a writer of another major or minor version ([`reads_writer`]).
    writer: fn(String) -> RecordError,
}

impl Frame {
    /// `payload -> bytes`: the record of `payload`.
    fn around(&self, payload: W) -> Vec<u8> {
        let mut out = W(Vec::with_capacity(payload.0.len() + 20));
        out.0.extend_from_slice(&self.magic);
        out.u32(FORMAT);
        out.str(env!("CARGO_PKG_VERSION"));
        out.0.extend_from_slice(&crc32c(&payload.0).to_le_bytes());
        out.0.extend_from_slice(&payload.0);
        out.0
    }

    /// `bytes -> payload`: a reader of the payload, once the frame is checked.
    fn payload<'a>(&self, bytes: &'a [u8]) -> Res<R<'a>> {
        let rest = bytes.strip_prefix(&self.magic);
        let b = rest.ok_or_else(|| self.other.clone())?;
        let mut r = R { b, depth: 0 };
        let format = r.u32()?;
        if format != FORMAT {
            return Err((self.format)(format));
        }
        let writer = r.str()?;
        if !reads_writer(writer) {
            return Err((self.writer)(writer.to_string()));
        }
        let (crc, b) = r.b.split_first_chunk::<4>().ok_or(RecordError::Truncated)?;
        if u32::from_le_bytes(*crc) != crc32c(b) {
            return Err(RecordError::Checksum);
        }
        Ok(R { b, depth: 0 })
    }
}

/// The frame of a record of column types.
const COLUMN_TYPES: Frame = Frame {
    magic: COLUMN_TYPES_MAGIC,
    other: RecordError::ColumnTypesMagic,
    format: RecordError::ColumnTypesFormat,
    writer: RecordError::ColumnTypesWriter,
};

// ---------------------------------------------------------------- CRC-32C

/// The table of the reflected Castagnoli polynomial, 0x82F63B78, and the
/// seven tables that slicing by 8 bytes derives from it: entry `k` of table
/// `j` is the CRC of byte `k` followed by `j` zero bytes.
const CRC_TABLES: [[u32; 256]; 8] = {
    let mut t = [[0u32; 256]; 8];
    let mut i = 0;
    while i < 256 {
        let mut c = i as u32;
        let mut k = 0;
        while k < 8 {
            c = if c & 1 != 0 {
                0x82F6_3B78 ^ (c >> 1)
            } else {
                c >> 1
            };
            k += 1;
        }
        t[0][i] = c;
        i += 1;
    }
    let mut i = 0;
    while i < 256 {
        let mut j = 1;
        while j < 8 {
            let prev = t[j - 1][i];
            t[j][i] = (prev >> 8) ^ t[0][(prev & 0xff) as usize];
            j += 1;
        }
        i += 1;
    }
    t
};

/// The running CRC-32C (Castagnoli) of bytes given in parts, as iSCSI and
/// ext4 compute it: [`Crc32c::update`] with each part in order, then
/// [`Crc32c::finish`]. It uses the processor's CRC-32C instruction where the
/// processor has one (SSE 4.2 on x86-64, the CRC extension on AArch64), and
/// tables read 8 bytes at a step otherwise; every path gives the same value.
#[derive(Debug, Clone, Copy)]
pub struct Crc32c(u32);

impl Default for Crc32c {
    fn default() -> Self {
        Crc32c::new()
    }
}

impl Crc32c {
    /// The CRC of no bytes.
    pub fn new() -> Crc32c {
        Crc32c(!0)
    }

    /// Continues the CRC with `bytes`.
    pub fn update(&mut self, bytes: &[u8]) {
        self.0 = crc_update(self.0, bytes);
    }

    /// The CRC of the bytes given.
    pub fn finish(self) -> u32 {
        !self.0
    }
}

/// The CRC-32C (Castagnoli) of `bytes`, as iSCSI and ext4 compute it.
pub fn crc32c(bytes: &[u8]) -> u32 {
    let mut c = Crc32c::new();
    c.update(bytes);
    c.finish()
}

/// The register `c` continued with `bytes`: by the CRC-32C instructions of
/// the processor where it has them (the CRC extension of AArch64, SSE 4.2 of
/// x86-64), and by the tables otherwise.
fn crc_update(c: u32, bytes: &[u8]) -> u32 {
    #[cfg(target_arch = "aarch64")]
    if std::arch::is_aarch64_feature_detected!("crc") {
        // SAFETY: the processor has the CRC extension, checked above.
        return unsafe { crc_update_aarch64(c, bytes) };
    }
    #[cfg(target_arch = "x86_64")]
    if std::arch::is_x86_feature_detected!("sse4.2") {
        // SAFETY: the processor has SSE 4.2, checked above.
        return unsafe { crc_update_x86_64(c, bytes) };
    }
    crc_update_tables(c, bytes)
}

/// [`crc_update`] by the tables, 8 bytes at a step.
fn crc_update_tables(mut c: u32, bytes: &[u8]) -> u32 {
    let t = &CRC_TABLES;
    let (chunks, rest) = bytes.as_chunks::<8>();
    for ch in chunks {
        let lo = c ^ u32::from_le_bytes([ch[0], ch[1], ch[2], ch[3]]);
        let hi = u32::from_le_bytes([ch[4], ch[5], ch[6], ch[7]]);
        c = t[7][(lo & 0xff) as usize]
            ^ t[6][((lo >> 8) & 0xff) as usize]
            ^ t[5][((lo >> 16) & 0xff) as usize]
            ^ t[4][(lo >> 24) as usize]
            ^ t[3][(hi & 0xff) as usize]
            ^ t[2][((hi >> 8) & 0xff) as usize]
            ^ t[1][((hi >> 16) & 0xff) as usize]
            ^ t[0][(hi >> 24) as usize];
    }
    for &b in rest {
        c = t[0][((c ^ u32::from(b)) & 0xff) as usize] ^ (c >> 8);
    }
    c
}

/// [`crc_update`] by the CRC-32C instructions of AArch64's CRC extension.
#[cfg(target_arch = "aarch64")]
#[target_feature(enable = "crc")]
unsafe fn crc_update_aarch64(mut c: u32, bytes: &[u8]) -> u32 {
    use std::arch::aarch64::{__crc32cb, __crc32cd};
    let (chunks, rest) = bytes.as_chunks::<8>();
    for ch in chunks {
        let x = u64::from_le_bytes(*ch);
        #[allow(unused_unsafe)]
        {
            c = unsafe { __crc32cd(c, x) };
        }
    }
    for &b in rest {
        #[allow(unused_unsafe)]
        {
            c = unsafe { __crc32cb(c, b) };
        }
    }
    c
}

/// [`crc_update`] by the CRC-32C instruction of SSE 4.2.
#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "sse4.2")]
unsafe fn crc_update_x86_64(c: u32, bytes: &[u8]) -> u32 {
    use std::arch::x86_64::{_mm_crc32_u8, _mm_crc32_u64};
    let mut r = u64::from(c);
    let (chunks, rest) = bytes.as_chunks::<8>();
    for ch in chunks {
        let x = u64::from_le_bytes(*ch);
        #[allow(unused_unsafe)]
        {
            r = unsafe { _mm_crc32_u64(r, x) };
        }
    }
    let mut c = r as u32;
    for &b in rest {
        #[allow(unused_unsafe)]
        {
            c = unsafe { _mm_crc32_u8(c, b) };
        }
    }
    c
}

// ---------------------------------------------------------------- writer

pub(crate) struct W(pub(crate) Vec<u8>);

impl W {
    pub(crate) fn u8(&mut self, b: u8) {
        self.0.push(b);
    }
    pub(crate) fn uv(&mut self, mut x: u64) {
        while x >= 0x80 {
            self.0.push(x as u8 | 0x80);
            x >>= 7;
        }
        self.0.push(x as u8);
    }
    pub(crate) fn u32(&mut self, x: u32) {
        self.uv(u64::from(x));
    }
    pub(crate) fn u64(&mut self, x: u64) {
        self.uv(x);
    }
    pub(crate) fn len(&mut self, n: usize) {
        self.uv(n as u64);
    }
    pub(crate) fn i64(&mut self, x: i64) {
        self.uv(((x << 1) ^ (x >> 63)) as u64);
    }
    pub(crate) fn i32(&mut self, x: i32) {
        self.i64(i64::from(x));
    }
    pub(crate) fn f64(&mut self, x: f64) {
        self.0.extend_from_slice(&x.to_bits().to_le_bytes());
    }
    pub(crate) fn str(&mut self, s: &str) {
        self.len(s.len());
        self.0.extend_from_slice(s.as_bytes());
    }
    pub(crate) fn name(&mut self, n: &Name) {
        self.str(n.as_str());
    }
    pub(crate) fn qn(&mut self, q: &QualifiedName) {
        let QualifiedName { namespace, name } = q;
        self.name(namespace);
        self.name(name);
    }
    pub(crate) fn seq<T>(&mut self, xs: &[T], mut f: impl FnMut(&mut Self, &T)) {
        self.len(xs.len());
        for x in xs {
            f(self, x);
        }
    }
}

macro_rules! operator_tags {
    ($($tag:literal $v:ident),* $(,)?) => {
        fn operator_tag(o: Operator) -> u8 {
            match o {
                $(Operator::$v => $tag),*
            }
        }
        fn operator_of(t: u8) -> Res<Operator> {
            match t {
                $($tag => Ok(Operator::$v),)*
                _ => Err(RecordError::Tag("operator", t)),
            }
        }
    };
}

// Each operator of the dialect of rules at its own tag, from 0 without a gap.
operator_tags! {
    0 StrictEq, 1 StrictNe, 2 LooseEq, 3 LooseNe, 4 Lt, 5 Le, 6 Gt, 7 Ge, 8 Not, 9 Add, 10 Sub,
    11 Mul, 12 Div, 13 FloorMod, 14 Min, 15 Max, 16 In, 17 Cat, 18 Length, 19 Subset,
    20 NonIncreasing, 21 NonDecreasing, 22 Floor, 23 Ceiling, 24 Round, 25 Nrow, 26 Ncol,
    27 Dim, 28 IsNull, 29 IsVariant, 30 Levels, 31 All, 32 Any, 33 If, 34 And, 35 Or, 36 Abs,
    37 Sum, 38 Nchar, 39 Mean, 40 Pmin, 41 Pmax, 42 Sqrt, 43 Log, 44 Exp, 45 IsNa, 46 Pow, 47 N,
    48 Count, 49 Median, 50 NaRm, 51 Each, 52 Call, 53 Sd, 54 Variance, 55 Quantile, 56 NDistinct,
    57 NaCount, 58 First, 59 Last, 60 Log10, 61 Log2, 62 Log1p, 63 Sign, 64 Trunc, 65 IsFinite,
    66 Coalesce, 67 InBounds, 68 Disjoint, 69 AsInteger, 70 AsDouble, 71 FloorDiv,
    72 Colnames, 73 Rownames, 74 IsSubsequence,
    75 ColumnTypes, 76 IsNan, 77 Contains, 78 StartsWith, 79 EndsWith, 80 Matches,
    81 Trim, 82 ToLowercase, 83 ToUppercase, 84 Replace, 85 ReplaceMatches,
    86 ExtractMatch, 87 ExtractPart, 88 ParseDouble, 89 ParseDate,
    90 Cor, 91 Rank, 92 Map, 93 Filter, 94 RowNumber, 95 Range,
    96 ParseLogical, 97 ParseInstant, 98 ParseCivilDatetime,
    99 WithTimeZone, 100 Date, 101 Hour, 102 Year, 103 Month, 104 Day, 105 Weekday,
    106 MinutesBetween, 107 HoursBetween, 108 DaysBetween, 109 YearsBetween, 110 WeekdayName,
    111 MonthName, 112 NaRmIf, 113 NanToMissing, 114 OmitMissing,
    115 RequireNonmissing, 116 NNonmissing,
}

/// A literal of the IR ([`crate::ir::Literal`]), each arm at its own tag: 0
/// null; 1 and 2 the logicals `false` and `true`; 3 an integer, a zigzag
/// varint; 4 a double, its bits, eight bytes little-endian; 5 a string; 6
/// bytes, their count and the bytes; 7 a date, a zigzag varint of days; 8 a
/// date-time, a zigzag varint of microseconds, and 9 one with its zone, the
/// microseconds and the zone's name; 10 a civil date-time, a zigzag varint of
/// microseconds; 11 an open factor, its levels and the zigzag varint of each
/// code; 12 a list, its items; 13 a dense matrix, its shape, its items, and a
/// flag byte, bit 0 where the names of its dimensions follow, each a literal;
/// 14 a record; 15 a unit variant, its name; 16 a struct variant and 17 a
/// newtype variant, its name and its members; 18 a map; and 19 a value of a
/// concrete type, the type's qualified name and the value. Members are a
/// count and each name with its literal.
pub(crate) fn w_literal(w: &mut W, l: &crate::ir::Literal) {
    use crate::ir::{Literal as L, VariantValue as V};
    fn members(w: &mut W, m: &[(Box<str>, crate::ir::Literal)]) {
        w.len(m.len());
        for (k, x) in m {
            w.str(k);
            w_literal(w, x);
        }
    }
    match l {
        L::Null => w.u8(0),
        L::Missing => w.u8(20),
        L::Logical(false) => w.u8(1),
        L::Logical(true) => w.u8(2),
        L::Integer(x) => {
            w.u8(3);
            w.i32(*x);
        }
        L::Double(d) => {
            w.u8(4);
            w.0.extend_from_slice(&d.to_bits().to_le_bytes());
        }
        L::Character(s) => {
            w.u8(5);
            w.str(s);
        }
        L::Raw(b) => {
            w.u8(6);
            w.len(b.len());
            w.0.extend_from_slice(b);
        }
        L::Date(d) => {
            w.u8(7);
            w.i32(*d);
        }
        L::Datetime { micros, zone: None } => {
            w.u8(8);
            w.i64(*micros);
        }
        L::Datetime {
            micros,
            zone: Some(z),
        } => {
            w.u8(9);
            w.i64(*micros);
            w.str(z);
        }
        L::CivilDatetime(m) => {
            w.u8(10);
            w.i64(*m);
        }
        L::Factor { levels, codes } => {
            w.u8(11);
            w_strs(w, levels);
            w.seq(codes, |w, c| w.i32(*c));
        }
        L::List(xs) => {
            w.u8(12);
            w.seq(xs, w_literal);
        }
        L::Dense {
            shape,
            data,
            dimnames,
        } => {
            w.u8(13);
            w.seq(shape, |w, x| w.u64(*x));
            w.seq(data, w_literal);
            match dimnames {
                Some(dn) => {
                    w.u8(1);
                    w.seq(dn, w_literal);
                }
                None => w.u8(0),
            }
        }
        L::Record(m) => {
            w.u8(14);
            members(w, m);
        }
        L::Variant {
            name,
            value: V::Unit,
        } => {
            w.u8(15);
            w.str(name);
        }
        L::Variant {
            name,
            value: V::Struct(m),
        } => {
            w.u8(16);
            w.str(name);
            members(w, m);
        }
        L::Variant {
            name,
            value: V::Newtype(m),
        } => {
            w.u8(17);
            w.str(name);
            members(w, m);
        }
        L::Map(m) => {
            w.u8(18);
            members(w, m);
        }
        L::Concrete { ty, value } => {
            w.u8(19);
            w.qn(ty);
            w_literal(w, value);
        }
    }
}

/// An expression of the dialect of rules, each arm at its own tag: 0 null; 1
/// and 2 the logicals `false` and `true`; 3 an integer of R8's domain, a
/// zigzag varint; 4 a double, its bits, eight bytes little-endian; 5 a
/// string; 6 an array, its count and its items; 7 a path, its count of names
/// and each name; 8 an operation, its operator's tag ([`operator_tag`]), its
/// count of arguments, and each argument; 9 a closure, 0 for `.x`, 1 and the
/// name of its element, or 2 for the name of a function, then its body; 10
/// the element of a closure, the count of the closures between the two and its
/// members, its name being the closure's; and 11 a value of a workflow, its count
/// of names and each name.
fn w_logic(w: &mut W, l: &Logic) {
    match l {
        Logic::Null => w.u8(0),
        Logic::Bool(false) => w.u8(1),
        Logic::Bool(true) => w.u8(2),
        Logic::Integer(i) => {
            w.u8(3);
            w.i32(*i);
        }
        Logic::Double(d) => {
            w.u8(4);
            w.f64(d.get());
        }
        Logic::String(s) => {
            w.u8(5);
            w.str(s);
        }
        Logic::Array(a) => {
            w.u8(6);
            w.seq(a, w_logic);
        }
        Logic::Path(p) => {
            w.u8(7);
            w.seq(p.names(), |w, n| w.str(n));
        }
        Logic::Call { op, args } => {
            w.u8(8);
            w.u8(operator_tag(*op));
            w.seq(args, w_logic);
        }
        Logic::Closure(c) => {
            w.u8(9);
            match c.written() {
                Spelling::Dot => w.u8(0),
                Spelling::Named(name) => {
                    w.u8(1);
                    w.str(name);
                }
                Spelling::Bare => w.u8(2),
            }
            w_logic(w, c.body());
        }
        Logic::Element(x) => {
            w.u8(10);
            w.u8(x.depth());
            w_strs(w, x.members());
        }
        Logic::Source(p) => {
            w.u8(11);
            w.seq(p.names(), |w, n| w.str(n));
        }
    }
}

/// Namespaced extensions: their count, and each name, in increasing order,
/// with its value, a literal in the kinds without a declared type.
fn w_extensions(w: &mut W, m: &BTreeMap<String, Literal>) {
    w.len(m.len());
    for (k, v) in m {
        w.str(k);
        w_literal(w, v);
    }
}

fn w_strs<S: AsRef<str>>(w: &mut W, xs: &[S]) {
    w.seq(xs, |w, s| w.str(s.as_ref()));
}

fn w_character(w: &mut W, c: &CharacterType) {
    let CharacterType { pattern, values } = c;
    w.u8(u8::from(pattern.is_some()) | u8::from(values.is_some()) << 1);
    if let Some(p) = pattern {
        w.str(p.as_str());
    }
    if let Some(v) = values {
        w_strs(w, v);
    }
}

/// Two bits per side: 0 absent, 1 inclusive, 3 exclusive.
fn bound_bits<T>(lower: &Option<Bound<T>>, upper: &Option<Bound<T>>) -> u8 {
    let b = |x: &Option<Bound<T>>| match x {
        None => 0,
        Some(Bound {
            exclusive: false, ..
        }) => 1,
        Some(Bound {
            exclusive: true, ..
        }) => 3,
    };
    b(lower) | b(upper) << 2
}

fn w_dims(w: &mut W, a: Option<u32>, b: Option<u32>) {
    w.u8(u8::from(a.is_some()) | u8::from(b.is_some()) << 1);
    if let Some(a) = a {
        w.u32(a);
    }
    if let Some(b) = b {
        w.u32(b);
    }
}

/// What a type of the tag 30 admits beside its values: a missing value without a reason. The
/// other values of the byte are free, and no reader takes one.
const ADMITS_MISSING: u8 = 1;

/// Writes the type `t`. The tag 17 is unused, and refused as unknown.
pub(crate) fn w_type(w: &mut W, t: &FieldType) {
    match t {
        FieldType::Logical => w.u8(0),
        FieldType::Integer(IntegerType {
            min,
            max,
            values,
            whole_doubles,
        }) => {
            // One bit each: `min`, `max`, `values`, `whole_doubles`.
            w.u8(1);
            w.u8(u8::from(min.is_some())
                | u8::from(max.is_some()) << 1
                | u8::from(values.is_some()) << 2
                | u8::from(*whole_doubles) << 3);
            if let Some(v) = min {
                w.i32(*v);
            }
            if let Some(v) = max {
                w.i32(*v);
            }
            if let Some(v) = values {
                w.seq(v, |w, x| w.i32(*x));
            }
        }
        FieldType::Double(DoubleType {
            lower,
            upper,
            values,
            integers,
        }) => {
            w.u8(2);
            w.u8(bound_bits(lower, upper)
                | u8::from(values.is_some()) << 4
                | u8::from(*integers) << 7);
            if let Some(b) = lower {
                w.f64(b.value);
            }
            if let Some(b) = upper {
                w.f64(b.value);
            }
            if let Some(v) = values {
                w.seq(v, |w, x| w.f64(*x));
            }
        }
        FieldType::Character(c) => {
            w.u8(3);
            w_character(w, c);
        }
        FieldType::Raw => w.u8(4),
        FieldType::Date => w.u8(5),
        FieldType::Posixct {
            zone,
            round_to_microsecond,
        } => {
            w.u8(6);
            w.u8(u8::from(zone.is_some()) | u8::from(*round_to_microsecond) << 1);
            if let Some(z) = zone {
                w.str(z);
            }
        }
        FieldType::Factor { levels, ordered } => {
            w.u8(7);
            w.u8(u8::from(*ordered));
            w_strs(w, levels);
        }
        FieldType::FactorOpen { ordered } => {
            w.u8(23);
            w.u8(u8::from(*ordered));
        }
        FieldType::PosixctOpen {
            round_to_microsecond,
        } => {
            w.u8(24);
            w.u8(u8::from(*round_to_microsecond));
        }
        FieldType::CivilDatetime => w.u8(25),
        FieldType::Position => w.u8(26),
        FieldType::Matrix {
            element,
            nrow,
            ncol,
        } => {
            w.u8(8);
            w_type(w, element);
            w_dims(w, *nrow, *ncol);
        }
        FieldType::Array { element, dim } => {
            w.u8(9);
            w_type(w, element);
            w.u8(u8::from(dim.is_some()));
            if let Some(d) = dim {
                w.seq(d, |w, x| w.u32(*x));
            }
        }
        FieldType::SparseMatrix {
            element,
            nrow,
            ncol,
        } => {
            w.u8(10);
            w_type(w, element);
            w_dims(w, *nrow, *ncol);
        }
        FieldType::MatrixOf { of } => {
            w.u8(11);
            w.qn(of);
        }
        FieldType::Table {
            columns,
            open,
            rules,
        } => {
            w.u8(12);
            w.u8(u8::from(*open));
            w.seq(columns, w_column);
            w.seq(rules, w_rule);
        }
        FieldType::TableOf { of } => {
            w.u8(13);
            w.qn(of);
        }
        FieldType::SemiStructured => w.u8(14),
        FieldType::File {
            format,
            secondary_files,
        } => {
            w.u8(27);
            w.u8(u8::from(format.is_some()));
            if let Some(f) = format {
                w.str(f);
            }
            w.seq(secondary_files, |w, x| w.str(x));
        }
        FieldType::Directory { must_contain } => {
            w.u8(28);
            w.u8(0);
            w.seq(must_contain, |w, x| w.str(x));
        }
        FieldType::HostClass {
            host,
            package,
            class,
            system,
        } => {
            w.u8(15);
            w.str(host);
            w.str(package);
            w.str(class);
            w_class_system(w, *system);
        }
        FieldType::Vec {
            element,
            min_length,
            max_length,
            unique,
        } => {
            w.u8(16);
            w_type(w, element);
            w.u8(u8::from(min_length.is_some())
                | u8::from(max_length.is_some()) << 1
                | u8::from(*unique) << 2);
            if let Some(n) = min_length {
                w.u32(*n);
            }
            if let Some(n) = max_length {
                w.u32(*n);
            }
        }
        FieldType::Option { inner } => {
            w.u8(29);
            w_type(w, inner);
        }
        FieldType::AllowMissing { inner } => {
            w.u8(30);
            w.u8(ADMITS_MISSING);
            w_type(w, inner);
        }
        FieldType::BtreeMap { value, keys } => {
            w.u8(18);
            w_type(w, value);
            w_character(w, keys);
        }
        FieldType::IndexMap { value, keys } => {
            w.u8(19);
            w_type(w, value);
            w_character(w, keys);
        }
        FieldType::Named { name } => {
            w.u8(20);
            w.qn(name);
        }
        FieldType::Dyn { r#trait } => {
            w.u8(21);
            w.qn(r#trait);
        }
        FieldType::Subtype { of } => {
            w.u8(22);
            w.qn(of);
        }
    }
}

fn w_field(w: &mut W, f: &FieldDef) {
    let FieldDef {
        name,
        ty,
        default,
        description,
        sensitive,
        unit,
        resolve,
        inherited_from,
        extensions,
    } = f;
    w.name(name);
    w.u8(u8::from(*sensitive)
        | u8::from(resolve.is_some()) << 1
        | u8::from(default.is_some()) << 4
        | u8::from(unit.is_some()) << 5
        | u8::from(inherited_from.is_some()) << 6
        | u8::from(extensions.is_some()) << 7);
    w_type(w, ty);
    w.str(description);
    if let Some(d) = default {
        w_literal(w, d);
    }
    if let Some(u) = unit {
        w.str(u);
    }
    match resolve {
        None => {}
        Some(Resolve::Computed { expr }) => {
            w.u8(0);
            w_logic(w, expr);
        }
        Some(Resolve::Context) => w.u8(1),
    }
    if let Some(q) = inherited_from {
        w.qn(q);
    }
    if let Some(e) = extensions {
        w_extensions(w, e);
    }
}

fn w_column(w: &mut W, c: &ColumnDef) {
    w_field(w, &c.field);
    w.u8(u8::from(c.unique) | u8::from(!c.required) << 1);
}

fn w_rule(w: &mut W, r: &RuleDef) {
    let RuleDef {
        invariant,
        when,
        description,
        id,
        inherited_from,
    } = r;
    w.u8(u8::from(when.is_some())
        | u8::from(description.is_some()) << 1
        | u8::from(id.is_some()) << 2
        | u8::from(inherited_from.is_some()) << 3);
    w_logic(w, invariant);
    if let Some(x) = when {
        w_logic(w, x);
    }
    if let Some(d) = description {
        w.str(d);
    }
    if let Some(i) = id {
        w.name(i);
    }
    if let Some(q) = inherited_from {
        w.qn(q);
    }
}

fn w_struct(w: &mut W, s: &StructDef) {
    let StructDef {
        name,
        description,
        version,
        fields,
        extends,
        rules,
        extensions,
    } = s;
    w.name(name);
    w.str(description);
    w.u32(*version);
    w.u8(u8::from(extends.is_some()));
    if let Some(q) = extends {
        w.qn(q);
    }
    w.seq(fields, w_field);
    w.seq(rules, w_rule);
    w_extensions(w, extensions);
}

fn w_enum(w: &mut W, e: &EnumDef) {
    let EnumDef {
        name,
        description,
        tag,
        version,
        variants,
        extensions,
    } = e;
    w.name(name);
    w.str(description);
    w.name(tag);
    w.u32(*version);
    w.seq(variants, |w, v| {
        let VariantDef {
            name,
            description,
            kind,
        } = v;
        w.name(name);
        w.str(description);
        match kind {
            VariantKind::Unit => w.u8(0),
            VariantKind::Struct { fields, rules } => {
                w.u8(1);
                w.seq(fields, w_field);
                w.seq(rules, w_rule);
            }
            VariantKind::Newtype { of } => {
                w.u8(2);
                w.qn(of);
            }
        }
    });
    w_extensions(w, extensions);
}

pub(crate) fn w_type_def(w: &mut W, t: &TypeDef) {
    match t {
        TypeDef::Struct(s) => {
            w.u8(0);
            w_struct(w, s);
        }
        TypeDef::Enum(e) => {
            w.u8(1);
            w_enum(w, e);
        }
        TypeDef::Table(t) => {
            w.u8(2);
            w_table(w, t);
        }
    }
}

fn w_table(w: &mut W, t: &TableDef) {
    let TableDef {
        name,
        description,
        version,
        columns,
        open,
        rules,
        extensions,
    } = t;
    w.name(name);
    w.str(description);
    w.u32(*version);
    w.u8(u8::from(*open));
    w.seq(columns, w_column);
    w.seq(rules, w_rule);
    w_extensions(w, extensions);
}

fn w_target(w: &mut W, t: &TypeRef) {
    match t {
        TypeRef::Named { name } => {
            w.u8(0);
            w.qn(name);
        }
        TypeRef::HostClass {
            host,
            package,
            class,
            system,
        } => {
            w.u8(1);
            w.str(host);
            w.str(package);
            w.str(class);
            w_class_system(w, *system);
        }
        TypeRef::Any => w.u8(2),
        TypeRef::Base { shape, element } => {
            w.u8(3);
            w.u8(match shape {
                BaseShape::Vector => 0,
                BaseShape::Matrix => 1,
                BaseShape::Array => 2,
            });
            w.u8(element.map_or(0, |e| {
                1 + BaseElement::ALL.iter().position(|x| *x == e).unwrap_or(0) as u8
            }));
        }
    }
}

fn w_param(w: &mut W, p: &ParamDef) {
    match p {
        ParamDef::Name(n) => {
            w.u8(0);
            w.str(n);
        }
        ParamDef::Full(Param {
            name,
            dispatch,
            ty,
            default,
            host_default,
            compute,
            description,
            columns_of,
        }) => {
            w.u8(1);
            w.str(name);
            w.u8(u8::from(*dispatch)
                | u8::from(ty.is_some()) << 1
                | u8::from(default.is_some()) << 2
                | u8::from(host_default.is_some()) << 3
                | u8::from(compute.is_some()) << 4
                | u8::from(columns_of.is_some()) << 5);
            if let Some(t) = ty {
                w_type(w, t);
            }
            if let Some(d) = default {
                w_literal(w, d);
            }
            if let Some(HostDefault { host, text }) = host_default {
                w.str(host);
                w.str(text);
            }
            if let Some(l) = compute {
                w_logic(w, l);
            }
            w.str(description);
            if let Some(c) = columns_of {
                w.str(c);
            }
        }
    }
}

fn w_trait(w: &mut W, t: &TraitDef) {
    let TraitDef {
        name,
        description,
        methods,
        required_fields,
        supertraits,
        tag,
        generic,
        extra_type_params,
    } = t;
    w.name(name);
    w.str(description);
    w.u8(u8::from(tag.is_some()) | u8::from(*generic) << 1);
    if let Some(t) = tag {
        w.name(t);
    }
    w.u8(*extra_type_params);
    w.seq(methods, |w, m| {
        let MethodDef {
            name,
            description,
            params,
            positional,
            return_type,
            stochastic,
            has_default_impl,
            rules,
            ensures,
        } = m;
        w.str(name.as_str());
        w.str(description);
        w.seq(params, w_param);
        w.seq(rules, w_rule);
        w.seq(ensures, w_rule);
        w.u8(u8::from(*stochastic)
            | u8::from(*has_default_impl) << 1
            | u8::from(return_type.is_some()) << 2
            | u8::from(positional.is_some()) << 3);
        match return_type {
            Some(ReturnType::SelfType(_)) => w.u8(0),
            Some(ReturnType::Type(t)) => {
                w.u8(1);
                w_type(w, t);
            }
            None => {}
        }
        if let Some(k) = positional {
            w.len(*k);
        }
    });
    w.seq(required_fields, |w, f| {
        w.name(&f.name);
        w_type(w, &f.ty);
        w.str(&f.description);
    });
    w.seq(supertraits, |w, q| w.qn(q));
}

fn w_return(w: &mut W, return_type: &Option<ReturnType>) {
    match return_type {
        Some(ReturnType::SelfType(_)) => w.u8(0),
        Some(ReturnType::Type(t)) => {
            w.u8(1);
            w_type(w, t);
        }
        None => {}
    }
}

fn w_function(w: &mut W, f: &FunctionDef) {
    let FunctionDef {
        name,
        description,
        version,
        params,
        positional,
        return_type,
        rules,
        ensures,
        typed,
        stochastic,
        on,
    } = f;
    w.name(name);
    w.str(description);
    w.u32(*version);
    w.seq(params, w_param);
    w.u8(u8::from(*stochastic)
        | u8::from(return_type.is_some()) << 1
        | u8::from(*typed == Typed::Strict) << 2
        | u8::from(on.is_some()) << 3
        | u8::from(positional.is_some()) << 4);
    w_return(w, return_type);
    if let Some(q) = on {
        w.qn(q);
    }
    if let Some(k) = positional {
        w.len(*k);
    }
    w.seq(rules, w_rule);
    w.seq(ensures, w_rule);
}

fn w_impl(w: &mut W, i: &ImplDef) {
    let ImplDef {
        r#trait,
        type_args,
        target,
        tag_value,
        methods,
    } = i;
    w.qn(r#trait);
    w.seq(type_args, w_target);
    w_target(w, target);
    w.u8(u8::from(tag_value.is_some()));
    if let Some(t) = tag_value {
        w.str(t);
    }
    w.seq(methods, |w, m| match m {
        ImplMethod::Name(n) => {
            w.u8(0);
            w.str(n.as_str());
        }
        ImplMethod::Typed(TypedImplMethod { name, return_type }) => {
            w.u8(1);
            w.str(name.as_str());
            w_type(w, return_type);
        }
    });
}

/// Encodes declarations as a record of the current format.
pub fn encode<'a>(entries: impl IntoIterator<Item = (&'a Name, DeclarationRef<'a>)>) -> Vec<u8> {
    let mut payload = W(Vec::with_capacity(512));
    let entries: Vec<_> = entries.into_iter().collect();
    payload.len(entries.len());
    for (namespace, d) in entries {
        payload.name(namespace);
        match d {
            DeclarationRef::Type(t) => {
                payload.u8(0);
                w_type_def(&mut payload, t);
            }
            DeclarationRef::Trait(t) => {
                payload.u8(1);
                w_trait(&mut payload, t);
            }
            DeclarationRef::Impl(i) => {
                payload.u8(2);
                w_impl(&mut payload, i);
            }
            DeclarationRef::Function(f) => {
                payload.u8(3);
                w_function(&mut payload, f);
            }
            DeclarationRef::Workflow(f) => {
                payload.u8(4);
                workflow::w_workflow(&mut payload, f);
            }
        }
    }
    let mut out = W(Vec::with_capacity(payload.0.len() + 24));
    out.0.extend_from_slice(&MAGIC);
    out.u32(FORMAT);
    out.str(env!("CARGO_PKG_VERSION"));
    out.0.extend_from_slice(&crc32c(&payload.0).to_le_bytes());
    out.0.extend_from_slice(&payload.0);
    out.0
}

/// The bytes of the field type `t` in the record, which order the distinct
/// column types of a table's metadata.
pub fn type_bytes(t: &FieldType) -> Vec<u8> {
    let mut w = W(Vec::with_capacity(8));
    w_type(&mut w, t);
    w.0
}

/// The bytes of the literal `l` in the record, the encoding that a record
/// writes for a literal.
pub fn literal_bytes(l: &crate::ir::Literal) -> Vec<u8> {
    let mut w = W(Vec::with_capacity(16));
    w_literal(&mut w, l);
    w.0
}

/// The literal that `bytes` hold, as [`literal_bytes`] writes it; trailing
/// bytes are refused.
pub fn literal_of_bytes(bytes: &[u8]) -> Result<crate::ir::Literal, RecordError> {
    let mut r = R { b: bytes, depth: 0 };
    let l = r_literal(&mut r)?;
    if r.b.is_empty() {
        Ok(l)
    } else {
        Err(RecordError::Trailing)
    }
}

/// The payload of a table's metadata: the number of columns; the distinct
/// stored types, in the order of their bytes; where there is a type, the
/// index, one entry for each column, little-endian, in the width that
/// [`crate::metadata::width`] gives for the number of types; the facts, as a
/// count and, for each column that has any, its position, a flag byte (bit 0
/// `unit`, 1 `description`, 2 `of`, 3 `source_name`, 4 whether the column is
/// sensitive), and the texts present, in that order; and the table's own rules, as a count and each rule as a
/// declaration's rule is written.
pub(crate) fn w_table_metadata(w: &mut W, m: &crate::metadata::TableMetadata) {
    w.len(m.len());
    w.seq(m.types(), w_type);
    match crate::metadata::width(m.types().len()) {
        0 => {}
        1 => (0..m.len()).for_each(|i| w.u8(m.entry(i) as u8)),
        2 => (0..m.len()).for_each(|i| w.0.extend_from_slice(&(m.entry(i) as u16).to_le_bytes())),
        _ => (0..m.len()).for_each(|i| w.0.extend_from_slice(&m.entry(i).to_le_bytes())),
    }
    let with: Vec<usize> = (0..m.len())
        .filter(|&i| m.facts(i).is_some() || m.is_unique(i))
        .collect();
    let none = crate::access::ColumnFacts::default();
    w.len(with.len());
    for i in with {
        let f = m.facts(i).unwrap_or(&none);
        w.len(i);
        let texts = [&f.unit, &f.description, &f.of, &f.source_name];
        let mut flags = 0u8;
        for (bit, t) in texts.iter().enumerate() {
            flags |= u8::from(t.is_some()) << bit;
        }
        w.u8(flags | u8::from(f.sensitive) << 4 | u8::from(m.is_unique(i)) << 5);
        for t in texts.into_iter().flatten() {
            w.str(t);
        }
    }
    w.seq(m.rules(), w_rule);
}

/// Encodes the metadata of a table value as a record of the current format:
/// [`TABLE_MAGIC`], [`FORMAT`], the CRC-32C of the payload, four bytes
/// little-endian, and the payload.
pub fn encode_table_metadata(m: &crate::metadata::TableMetadata) -> Vec<u8> {
    let mut payload = W(Vec::with_capacity(16 + m.len()));
    w_table_metadata(&mut payload, m);
    let mut out = W(Vec::with_capacity(payload.0.len() + 12));
    out.0.extend_from_slice(&TABLE_MAGIC);
    out.u32(FORMAT);
    out.0.extend_from_slice(&crc32c(&payload.0).to_le_bytes());
    out.0.extend_from_slice(&payload.0);
    out.0
}

/// Encodes the types of a table's columns, each with its column's name, in
/// order, as a record of the current format: [`COLUMN_TYPES_MAGIC`],
/// [`FORMAT`], the version of `rtemis-r8` that writes it, the CRC-32C of the
/// payload, four bytes little-endian, and the payload, the number of columns
/// and then each column's name and type. A
/// package gives another the column types that it decides in this form,
/// such as a reader of files to R8, when each is built with its own
/// copy of `rtemis-r8`; the format version refuses a record of another
/// build's format.
pub fn encode_column_types<'a>(
    columns: impl IntoIterator<Item = (&'a str, &'a FieldType)>,
) -> Vec<u8> {
    let columns: Vec<(&str, &FieldType)> = columns.into_iter().collect();
    let mut payload = W(Vec::with_capacity(8 + 8 * columns.len()));
    payload.seq(&columns, |w, (name, ty)| {
        w.str(name);
        w_type(w, ty);
    });
    COLUMN_TYPES.around(payload)
}

// ---------------------------------------------------------------- reader

pub(crate) struct R<'a> {
    pub(crate) b: &'a [u8],
    pub(crate) depth: u32,
}

impl<'a> R<'a> {
    pub(crate) fn u8(&mut self) -> Res<u8> {
        let (&x, rest) = self.b.split_first().ok_or(RecordError::Truncated)?;
        self.b = rest;
        Ok(x)
    }
    pub(crate) fn uv(&mut self) -> Res<u64> {
        let mut x = 0u64;
        let mut shift = 0u32;
        loop {
            let b = self.u8()?;
            if shift == 63 && b > 1 {
                return Err(RecordError::Varint);
            }
            x |= u64::from(b & 0x7f) << shift;
            if b < 0x80 {
                // A last byte of zero after the first is an overlong form.
                if b == 0 && shift > 0 {
                    return Err(RecordError::Varint);
                }
                return Ok(x);
            }
            shift += 7;
            if shift > 63 {
                return Err(RecordError::Varint);
            }
        }
    }
    pub(crate) fn u32(&mut self) -> Res<u32> {
        u32::try_from(self.uv()?).map_err(|_| RecordError::Varint)
    }
    pub(crate) fn i64(&mut self) -> Res<i64> {
        let u = self.uv()?;
        Ok((u >> 1) as i64 ^ -((u & 1) as i64))
    }
    pub(crate) fn i32(&mut self) -> Res<i32> {
        i32::try_from(self.i64()?).map_err(|_| RecordError::Varint)
    }
    pub(crate) fn f64(&mut self) -> Res<f64> {
        let (h, rest) = self
            .b
            .split_first_chunk::<8>()
            .ok_or(RecordError::Truncated)?;
        self.b = rest;
        Ok(f64::from_bits(u64::from_le_bytes(*h)))
    }
    /// A count of elements that each take at least `min` bytes, checked
    /// against the bytes that remain before anything is allocated.
    pub(crate) fn len(&mut self, min: usize) -> Res<usize> {
        let n = self.uv()?;
        if n > (self.b.len() / min.max(1)) as u64 {
            return Err(RecordError::Truncated);
        }
        usize::try_from(n).map_err(|_| RecordError::Truncated)
    }
    pub(crate) fn str(&mut self) -> Res<&'a str> {
        let n = self.len(1)?;
        let (h, rest) = self.b.split_at(n);
        self.b = rest;
        std::str::from_utf8(h).map_err(|_| RecordError::Utf8)
    }
    pub(crate) fn name(&mut self) -> Res<Name> {
        let s = self.str()?;
        Name::new(s).map_err(|_| RecordError::Name(s.to_string()))
    }
    /// The name of a declared column ([`Name::column`]).
    pub(crate) fn column_name(&mut self) -> Res<Name> {
        let s = self.str()?;
        Name::column(s).map_err(|_| RecordError::Name(s.to_string()))
    }
    pub(crate) fn qn(&mut self) -> Res<QualifiedName> {
        Ok(QualifiedName::new(self.name()?, self.name()?))
    }
    pub(crate) fn seq<T>(
        &mut self,
        min: usize,
        mut f: impl FnMut(&mut Self) -> Res<T>,
    ) -> Res<Vec<T>> {
        let n = self.len(min)?;
        let mut v = Vec::with_capacity(n);
        for _ in 0..n {
            v.push(f(self)?);
        }
        Ok(v)
    }
    pub(crate) fn deeper<T>(&mut self, f: impl FnOnce(&mut Self) -> Res<T>) -> Res<T> {
        self.depth += 1;
        if self.depth > MAX_DEPTH {
            return Err(RecordError::Depth);
        }
        let x = f(self);
        self.depth -= 1;
        x
    }
    /// A flag byte whose bits outside `mask` are zero.
    pub(crate) fn flags(&mut self, mask: u8, what: &'static str) -> Res<u8> {
        let b = self.u8()?;
        if b & !mask != 0 {
            Err(RecordError::Tag(what, b))
        } else {
            Ok(b)
        }
    }
}

/// A literal at the tags of [`w_literal`], in its one encoding: an integer
/// within R8's domain, a double in the form of [`crate::ir::Double::value`],
/// the code of a factor within its levels or missing, and the names of a
/// record, a variant, or a map distinct.
pub(crate) fn r_literal(r: &mut R) -> Res<crate::ir::Literal> {
    use crate::ir::{Literal as L, VariantValue as V};
    fn members(r: &mut R) -> Res<crate::ir::literal::Members> {
        let n = r.len(2)?;
        let mut m: Vec<(Box<str>, L)> = Vec::with_capacity(n);
        for _ in 0..n {
            let k: Box<str> = r.str()?.into();
            let v = r_literal(r)?;
            m.push((k, v));
        }
        // One pass over the names, through a set where they are many.
        if let Some(k) = crate::tree::first_repeated(m.iter().map(|(k, _)| &**k)) {
            return Err(RecordError::Key(k.to_owned()));
        }
        Ok(m.into_boxed_slice())
    }
    r.deeper(|r| {
        Ok(match r.u8()? {
            0 => L::Null,
            1 => L::Logical(false),
            2 => L::Logical(true),
            3 => match r.i32()? {
                i32::MIN => return Err(RecordError::Varint),
                x => L::Integer(x),
            },
            4 => {
                let bits = r.f64()?.to_bits();
                L::Double(
                    crate::ir::Double::from_bits(bits)
                        .ok_or_else(|| RecordError::Number("NaN".to_string()))?,
                )
            }
            5 => L::Character(r.str()?.into()),
            6 => {
                let n = r.len(1)?;
                let (h, rest) = r.b.split_at(n);
                r.b = rest;
                L::Raw(h.into())
            }
            7 => L::Date(r.i32()?),
            8 => L::Datetime {
                micros: r.i64()?,
                zone: None,
            },
            9 => L::Datetime {
                micros: r.i64()?,
                zone: Some(r.str()?.into()),
            },
            10 => L::CivilDatetime(r.i64()?),
            11 => {
                let levels = r_boxed_strs(r)?;
                let k = levels.len() as i64;
                let codes = r.seq(1, |r| match r.i32()? {
                    c if c == crate::access::MISSING_CODE || (1..=k).contains(&i64::from(c)) => {
                        Ok(c)
                    }
                    _ => Err(RecordError::Tag("factor code", 11)),
                })?;
                L::Factor {
                    levels,
                    codes: codes.into_boxed_slice(),
                }
            }
            12 => L::List(r.seq(1, r_literal)?.into_boxed_slice()),
            13 => {
                let shape = r.seq(1, |r| r.uv())?.into_boxed_slice();
                let data = r.seq(1, r_literal)?.into_boxed_slice();
                let dimnames = match r.flags(1, "dimnames")? {
                    1 => Some(r.seq(1, r_literal)?.into_boxed_slice()),
                    _ => None,
                };
                L::Dense {
                    shape,
                    data,
                    dimnames,
                }
            }
            14 => L::Record(members(r)?),
            15 => L::Variant {
                name: r.str()?.into(),
                value: V::Unit,
            },
            16 => L::Variant {
                name: r.str()?.into(),
                value: V::Struct(members(r)?),
            },
            17 => L::Variant {
                name: r.str()?.into(),
                value: V::Newtype(members(r)?),
            },
            18 => L::Map(members(r)?),
            19 => L::Concrete {
                ty: r.qn()?,
                value: Box::new(r_literal(r)?),
            },
            20 => L::Missing,
            t => return Err(RecordError::Tag("literal", t)),
        })
    })
}

/// An expression of at most [`crate::rules::MAX_EXPRESSION_DEPTH`] levels, the bound
/// of the declaration's check, each of whose elements has its closure.
fn r_logic(r: &mut R) -> Res<Logic> {
    let l = r_logic_tree(r)?;
    if l.is_open() {
        return Err(RecordError::Tag("closure of an element", 10));
    }
    if crate::rules::is_within_max_depth(&l) {
        Ok(l)
    } else {
        Err(RecordError::ExpressionDepth)
    }
}

/// An expression, its nesting bounded by the record's `MAX_DEPTH`.
fn r_logic_tree(r: &mut R) -> Res<Logic> {
    r.deeper(|r| {
        Ok(match r.u8()? {
            0 => Logic::Null,
            1 => Logic::Bool(false),
            2 => Logic::Bool(true),
            3 => match r.i32()? {
                i32::MIN => return Err(RecordError::Varint),
                i => Logic::Integer(i),
            },
            // The one form of each double: `0.0` for `-0.0`, and one NaN.
            4 => {
                let x = r.f64()?;
                let held = crate::ir::Double::of_expression(x);
                if held.to_bits() != x.to_bits() {
                    return Err(RecordError::Tag("double", 4));
                }
                Logic::Double(held)
            }
            5 => Logic::String(r.str()?.into()),
            6 => Logic::Array(r.seq(1, r_logic_tree)?.into_boxed_slice()),
            7 => Logic::Path(r_path(r)?),
            8 => Logic::Call {
                op: operator_of(r.u8()?)?,
                args: r.seq(1, r_logic_tree)?.into_boxed_slice(),
            },
            9 => {
                let written = match r.u8()? {
                    0 => Spelling::Dot,
                    1 => {
                        let name = r.str()?;
                        if !crate::name::is_column_name(name) {
                            return Err(RecordError::Name(name.to_string()));
                        }
                        Spelling::Named(name.into())
                    }
                    2 => Spelling::Bare,
                    t => return Err(RecordError::Tag("closure", t)),
                };
                Logic::Closure(Box::new(Closure::new(written, r_logic_tree(r)?)))
            }
            10 => {
                let depth = r.u8()?;
                let members = r.seq(1, |r| r.str())?;
                let element = Element::new(depth, &members, Spelling::Dot);
                Logic::Element(Box::new(element.map_err(path_error)?))
            }
            11 => Logic::Source(r_path(r)?),
            t => return Err(RecordError::Tag("expression", t)),
        })
    })
}

/// A path: its count of names, then each name.
fn r_path(r: &mut R) -> Res<crate::ir::FieldPath> {
    let names = r.seq(1, |r| r.str())?;
    crate::ir::FieldPath::new(&names).map_err(path_error)
}

fn path_error(e: ReadFault) -> RecordError {
    match e {
        ReadFault::Path(PathFound::Name(n)) => RecordError::Name(n),
        _ => RecordError::Tag("path", 0),
    }
}

/// Namespaced extensions, their names in strictly increasing order, as
/// [`w_extensions`] writes them. A value of one is a constant of its
/// declaration, whose doubles [`crate::ir::Double::constant`] holds, so `-0.0`
/// is refused.
fn r_extensions(r: &mut R) -> Res<BTreeMap<String, Literal>> {
    let n = r.len(2)?;
    let mut m = BTreeMap::new();
    for _ in 0..n {
        let k = r.str()?.to_owned();
        if m.last_key_value().is_some_and(|(last, _)| *last >= k) {
            return Err(RecordError::Key(k));
        }
        let v = r_self_describing(r)?;
        let mut constant = v.clone();
        constant.clear_zero_signs();
        if constant != v {
            return Err(RecordError::Number("-0".into()));
        }
        m.insert(k, v);
    }
    Ok(m)
}

/// A literal in the kinds without a declared type, at the tags of
/// [`w_literal`] that those kinds take, in its one encoding: an integer
/// within R8's domain, a finite double with its sign, `-0.0` included, and the
/// names of a map distinct and in code-point order. The reader of an extension value and of a value of
/// `type_semi_structured()` in a `.r8d` file.
pub(crate) fn r_self_describing(r: &mut R) -> Res<Literal> {
    r.deeper(|r| {
        Ok(match r.u8()? {
            0 => Literal::Null,
            1 => Literal::Logical(false),
            2 => Literal::Logical(true),
            3 => match r.i32()? {
                i32::MIN => return Err(RecordError::Varint),
                x => Literal::Integer(x),
            },
            4 => {
                let x = r.f64()?;
                if !x.is_finite() {
                    return Err(RecordError::Number(x.to_string()));
                }
                Literal::double(x)
            }
            5 => Literal::Character(r.str()?.into()),
            12 => Literal::List(r.seq(1, r_self_describing)?.into_boxed_slice()),
            18 => {
                let n = r.len(2)?;
                let mut m: Vec<(Box<str>, Literal)> = Vec::with_capacity(n);
                for _ in 0..n {
                    let k: Box<str> = r.str()?.into();
                    if m.last().is_some_and(|(last, _)| *last >= k) {
                        return Err(RecordError::Key(k.into()));
                    }
                    let v = r_self_describing(r)?;
                    m.push((k, v));
                }
                Literal::Map(m.into_boxed_slice())
            }
            t => return Err(RecordError::Tag("value without a declared type", t)),
        })
    })
}

fn r_boxed_strs(r: &mut R) -> Res<Box<[Box<str>]>> {
    Ok(r.seq(1, |r| Ok(r.str()?.into()))?.into_boxed_slice())
}

/// Strings in the order of their UTF-8 bytes; another order is refused. The
/// check of the declaration refuses a repeat.
fn r_set(r: &mut R) -> Res<Box<[Box<str>]>> {
    let items = r_boxed_strs(r)?;
    match items.windows(2).find(|w| w[0] > w[1]) {
        Some(w) => Err(RecordError::Key(w[1].to_string())),
        None => Ok(items),
    }
}

fn r_character(r: &mut R) -> Res<CharacterType> {
    let f = r.flags(0b11, "character type")?;
    Ok(CharacterType {
        pattern: if f & 1 != 0 {
            Some(r.str()?.into())
        } else {
            None
        },
        values: if f & 2 != 0 {
            Some(r_boxed_strs(r)?)
        } else {
            None
        },
    })
}

fn r_bound<'a, T>(
    bits: u8,
    r: &mut R<'a>,
    read: impl Fn(&mut R<'a>) -> Res<T>,
) -> Res<Option<Bound<T>>> {
    Ok(match bits & 0b11 {
        0 => None,
        1 => Some(Bound {
            value: read(r)?,
            exclusive: false,
        }),
        3 => Some(Bound {
            value: read(r)?,
            exclusive: true,
        }),
        _ => return Err(RecordError::Tag("bound", bits)),
    })
}

fn r_dims(r: &mut R) -> Res<(Option<u32>, Option<u32>)> {
    let f = r.flags(0b11, "dimensions")?;
    Ok((
        if f & 1 != 0 { Some(r.u32()?) } else { None },
        if f & 2 != 0 { Some(r.u32()?) } else { None },
    ))
}

pub(crate) fn r_type(r: &mut R) -> Res<FieldType> {
    r.deeper(|r| {
        Ok(match r.u8()? {
            0 => FieldType::Logical,
            1 => {
                let f = r.flags(0x0f, "integer type")?;
                FieldType::Integer(IntegerType {
                    min: if f & 1 != 0 { Some(r.i32()?) } else { None },
                    max: if f & 2 != 0 { Some(r.i32()?) } else { None },
                    values: if f & 4 != 0 {
                        Some(r.seq(1, R::i32)?.into_boxed_slice())
                    } else {
                        None
                    },
                    whole_doubles: f & 8 != 0,
                })
            }
            2 => {
                let f = r.flags(0x9f, "double type")?;
                FieldType::Double(DoubleType {
                    lower: r_bound(f, r, R::f64)?,
                    upper: r_bound(f >> 2, r, R::f64)?,
                    values: if f & 16 != 0 {
                        Some(r.seq(8, R::f64)?.into_boxed_slice())
                    } else {
                        None
                    },
                    integers: f & 128 != 0,
                })
            }
            3 => FieldType::Character(r_character(r)?),
            4 => FieldType::Raw,
            5 => FieldType::Date,
            6 => {
                let f = r.flags(3, "date-time type")?;
                FieldType::Posixct {
                    zone: if f & 1 != 0 {
                        Some(r.str()?.into())
                    } else {
                        None
                    },
                    round_to_microsecond: f & 2 != 0,
                }
            }
            7 => {
                let ordered = r.flags(1, "factor type")? != 0;
                FieldType::Factor {
                    ordered,
                    levels: r_boxed_strs(r)?,
                }
            }
            23 => FieldType::FactorOpen {
                ordered: r.flags(1, "open factor type")? != 0,
            },
            24 => FieldType::PosixctOpen {
                round_to_microsecond: r.flags(1, "open date-time type")? != 0,
            },
            25 => FieldType::CivilDatetime,
            26 => FieldType::Position,
            27 => FieldType::File {
                format: match r.flags(1, "file type")? {
                    0 => None,
                    _ => Some(r.str()?.into()),
                },
                secondary_files: r_set(r)?,
            },
            28 => {
                r.flags(0, "directory type")?;
                FieldType::Directory {
                    must_contain: r_set(r)?,
                }
            }
            8 => {
                let element = Box::new(r_type(r)?);
                let (nrow, ncol) = r_dims(r)?;
                FieldType::Matrix {
                    element,
                    nrow,
                    ncol,
                }
            }
            9 => {
                let element = Box::new(r_type(r)?);
                let f = r.flags(1, "array type")?;
                FieldType::Array {
                    element,
                    dim: if f != 0 {
                        Some(r.seq(1, R::u32)?.into_boxed_slice())
                    } else {
                        None
                    },
                }
            }
            10 => {
                let element = Box::new(r_type(r)?);
                let (nrow, ncol) = r_dims(r)?;
                FieldType::SparseMatrix {
                    element,
                    nrow,
                    ncol,
                }
            }
            11 => FieldType::MatrixOf { of: r.qn()? },
            12 => {
                let open = r.flags(1, "table type")? != 0;
                FieldType::Table {
                    columns: r.seq(5, r_column)?.into_boxed_slice(),
                    open,
                    rules: r.seq(5, r_rule)?.into_boxed_slice(),
                }
            }
            13 => FieldType::TableOf { of: r.qn()? },
            14 => FieldType::SemiStructured,
            15 => FieldType::HostClass {
                host: r.str()?.into(),
                package: r.str()?.into(),
                class: r.str()?.into(),
                system: r_class_system(r)?,
            },
            16 => {
                let element = Box::new(r_type(r)?);
                let f = r.flags(0b111, "vec type")?;
                FieldType::Vec {
                    element,
                    min_length: if f & 1 != 0 { Some(r.u32()?) } else { None },
                    max_length: if f & 2 != 0 { Some(r.u32()?) } else { None },
                    unique: f & 4 != 0,
                }
            }
            18 => FieldType::BtreeMap {
                value: Box::new(r_type(r)?),
                keys: r_character(r)?,
            },
            19 => FieldType::IndexMap {
                value: Box::new(r_type(r)?),
                keys: r_character(r)?,
            },
            20 => FieldType::Named { name: r.qn()? },
            21 => FieldType::Dyn { r#trait: r.qn()? },
            22 => FieldType::Subtype { of: r.qn()? },
            29 => FieldType::Option {
                inner: Box::new(r_type(r)?),
            },
            30 => match r.u8()? {
                ADMITS_MISSING => match r_type(r)? {
                    ty @ (FieldType::Factor { .. } | FieldType::FactorOpen { .. }) => admitting(ty),
                    ty if ty.is_scalar() => admitting(ty),
                    _ => return Err(RecordError::Tag("type that admits a missing value", 30)),
                },
                b => return Err(RecordError::Tag("what a type admits", b)),
            },
            t => return Err(RecordError::Tag("field type", t)),
        })
    })
}

/// The type `ty`, which admits a missing value.
fn admitting(ty: FieldType) -> FieldType {
    FieldType::AllowMissing {
        inner: Box::new(ty),
    }
}

fn r_field(r: &mut R) -> Res<FieldDef> {
    let name = r.name()?;
    r_field_after_name(r, name)
}

/// A field whose name `name` was read.
fn r_field_after_name(r: &mut R, name: Name) -> Res<FieldDef> {
    let f = r.flags(0xf3, "field")?;
    let ty = r_type(r)?;
    let description = r.str()?.into();
    Ok(FieldDef {
        name,
        ty,
        default: if f & 16 != 0 {
            Some(Box::new(r_literal(r)?))
        } else {
            None
        },
        description,
        sensitive: f & 1 != 0,
        unit: if f & 32 != 0 {
            Some(r.str()?.into())
        } else {
            None
        },
        resolve: if f & 2 != 0 {
            Some(match r.u8()? {
                0 => Resolve::Computed { expr: r_logic(r)? },
                1 => Resolve::Context,
                t => return Err(RecordError::Tag("resolve", t)),
            })
        } else {
            None
        },
        inherited_from: if f & 64 != 0 {
            Some(Box::new(r.qn()?))
        } else {
            None
        },
        extensions: if f & 128 != 0 {
            Some(Box::new(r_extensions(r)?))
        } else {
            None
        },
    })
}

fn r_column(r: &mut R) -> Res<ColumnDef> {
    let name = r.column_name()?;
    let field = r_field_after_name(r, name)?;
    let f = r.flags(3, "column")?;
    Ok(ColumnDef {
        field,
        unique: f & 1 != 0,
        required: f & 2 == 0,
    })
}

fn r_rule(r: &mut R) -> Res<RuleDef> {
    let f = r.flags(15, "rule")?;
    let invariant = r_logic(r)?;
    let when = if f & 1 != 0 { Some(r_logic(r)?) } else { None };
    let description = if f & 2 != 0 {
        Some(r.str()?.to_owned())
    } else {
        None
    };
    let id = if f & 4 != 0 { Some(r.name()?) } else { None };
    let inherited_from = if f & 8 != 0 {
        Some(Box::new(r.qn()?))
    } else {
        None
    };
    Ok(RuleDef {
        invariant,
        when,
        description,
        id,
        inherited_from,
    })
}

fn r_struct(r: &mut R) -> Res<StructDef> {
    let name = r.name()?;
    let description = r.str()?.to_owned();
    let version = r.u32()?;
    let f = r.flags(1, "struct")?;
    let extends = if f & 1 != 0 { Some(r.qn()?) } else { None };
    Ok(StructDef {
        name,
        description,
        version,
        fields: r.seq(4, r_field)?,
        extends,
        rules: r.seq(5, r_rule)?,
        extensions: r_extensions(r)?,
    })
}

fn r_table(r: &mut R) -> Res<TableDef> {
    let name = r.name()?;
    let description = r.str()?.to_owned();
    let version = r.u32()?;
    let f = r.flags(1, "table")?;
    Ok(TableDef {
        name,
        description,
        version,
        open: f & 1 != 0,
        columns: r.seq(4, r_column)?,
        rules: r.seq(5, r_rule)?,
        extensions: r_extensions(r)?,
    })
}

fn r_enum(r: &mut R) -> Res<EnumDef> {
    let name = r.name()?;
    let description = r.str()?.to_owned();
    let tag = r.name()?;
    let version = r.u32()?;
    let variants = r.seq(3, |r| {
        let name = r.name()?;
        let description = r.str()?.to_owned();
        let kind = match r.u8()? {
            0 => VariantKind::Unit,
            1 => VariantKind::Struct {
                fields: r.seq(4, r_field)?,
                rules: r.seq(5, r_rule)?,
            },
            2 => VariantKind::Newtype { of: r.qn()? },
            t => return Err(RecordError::Tag("variant kind", t)),
        };
        Ok(VariantDef {
            name,
            description,
            kind,
        })
    })?;
    Ok(EnumDef {
        name,
        description,
        tag,
        version,
        variants,
        extensions: r_extensions(r)?,
    })
}

pub(crate) fn r_type_def(r: &mut R) -> Res<TypeDef> {
    Ok(match r.u8()? {
        0 => TypeDef::Struct(r_struct(r)?),
        1 => TypeDef::Enum(r_enum(r)?),
        2 => r_table(r)?.into(),
        t => return Err(RecordError::Tag("type", t)),
    })
}

fn r_method_name(r: &mut R) -> Res<MethodName> {
    let s = r.str()?;
    MethodName::new(s).map_err(|_| RecordError::Name(s.to_string()))
}

fn w_class_system(w: &mut W, system: ClassSystem) {
    w.u8(match system {
        ClassSystem::S3 => 0,
        ClassSystem::S4 => 1,
        ClassSystem::Implicit => 2,
        ClassSystem::S7 => 3,
    });
}

fn r_class_system(r: &mut R) -> Res<ClassSystem> {
    Ok(match r.u8()? {
        0 => ClassSystem::S3,
        1 => ClassSystem::S4,
        2 => ClassSystem::Implicit,
        3 => ClassSystem::S7,
        t => return Err(RecordError::Tag("class system", t)),
    })
}

fn r_target(r: &mut R) -> Res<TypeRef> {
    Ok(match r.u8()? {
        0 => TypeRef::Named { name: r.qn()? },
        1 => TypeRef::HostClass {
            host: r.str()?.to_owned(),
            package: r.str()?.to_owned(),
            class: r.str()?.to_owned(),
            system: r_class_system(r)?,
        },
        2 => TypeRef::Any,
        3 => TypeRef::Base {
            shape: match r.u8()? {
                0 => BaseShape::Vector,
                1 => BaseShape::Matrix,
                2 => BaseShape::Array,
                t => return Err(RecordError::Tag("base shape", t)),
            },
            element: match r.u8()? {
                0 => None,
                t => Some(
                    *BaseElement::ALL
                        .get(usize::from(t) - 1)
                        .ok_or(RecordError::Tag("base element", t))?,
                ),
            },
        },
        t => return Err(RecordError::Tag("impl target", t)),
    })
}

fn r_param(r: &mut R) -> Res<ParamDef> {
    Ok(match r.u8()? {
        0 => ParamDef::Name(r.str()?.to_owned()),
        1 => {
            let name = r.str()?.to_owned();
            let f = r.flags(0b11_1111, "parameter")?;
            let ty = if f & 2 != 0 { Some(r_type(r)?) } else { None };
            let default = if f & 4 != 0 {
                Some(Box::new(r_literal(r)?))
            } else {
                None
            };
            let host_default = if f & 8 != 0 {
                Some(HostDefault {
                    host: r.str()?.into(),
                    text: r.str()?.into(),
                })
            } else {
                None
            };
            let compute = if f & 16 != 0 { Some(r_logic(r)?) } else { None };
            let description = r.str()?.into();
            let columns_of = if f & 32 != 0 {
                Some(r.str()?.into())
            } else {
                None
            };
            ParamDef::Full(Param {
                name,
                dispatch: f & 1 != 0,
                ty,
                default,
                host_default,
                compute,
                description,
                columns_of,
            })
        }
        t => return Err(RecordError::Tag("parameter", t)),
    })
}

fn r_trait(r: &mut R) -> Res<TraitDef> {
    let name = r.name()?;
    let description = r.str()?.to_owned();
    let f = r.flags(0b11, "trait")?;
    let tag = if f & 1 != 0 { Some(r.name()?) } else { None };
    let extra_type_params = r.u8()?;
    Ok(TraitDef {
        name,
        description,
        methods: r.seq(4, |r| {
            let name = r_method_name(r)?;
            let description = r.str()?.to_owned();
            let params = r.seq(2, r_param)?;
            let rules = r.seq(5, r_rule)?;
            let ensures = r.seq(5, r_rule)?;
            let f = r.flags(0b1111, "method")?;
            let return_type = if f & 4 != 0 {
                Some(match r.u8()? {
                    0 => ReturnType::SelfType(SelfMarker::SelfType),
                    1 => ReturnType::Type(Box::new(r_type(r)?)),
                    t => return Err(RecordError::Tag("return type", t)),
                })
            } else {
                None
            };
            let positional = if f & 8 != 0 {
                Some(r_positional(r)?)
            } else {
                None
            };
            Ok(MethodDef {
                name,
                description,
                params,
                positional,
                return_type,
                stochastic: f & 1 != 0,
                has_default_impl: f & 2 != 0,
                rules,
                ensures,
            })
        })?,
        required_fields: r.seq(3, |r| {
            Ok(RequiredField {
                name: r.name()?,
                ty: r_type(r)?,
                description: r.str()?.into(),
            })
        })?,
        supertraits: r.seq(2, R::qn)?,
        tag,
        generic: f & 2 != 0,
        extra_type_params,
    })
}

/// The count of a signature's positional parameters, which the check of the
/// declarations read bounds by its parameters.
fn r_positional(r: &mut R) -> Res<usize> {
    usize::try_from(r.uv()?).map_err(|_| RecordError::Varint)
}

fn r_return(r: &mut R) -> Res<ReturnType> {
    Ok(match r.u8()? {
        0 => ReturnType::SelfType(SelfMarker::SelfType),
        1 => ReturnType::Type(Box::new(r_type(r)?)),
        t => return Err(RecordError::Tag("return type", t)),
    })
}

fn r_function(r: &mut R) -> Res<FunctionDef> {
    let name = r.name()?;
    let description = r.str()?.to_owned();
    let version = r.u32()?;
    let params = r.seq(2, r_param)?;
    let f = r.flags(0b1_1111, "function")?;
    let return_type = if f & 2 != 0 { Some(r_return(r)?) } else { None };
    let on = if f & 8 != 0 { Some(r.qn()?) } else { None };
    let positional = if f & 16 != 0 {
        Some(r_positional(r)?)
    } else {
        None
    };
    Ok(FunctionDef {
        name,
        description,
        version,
        params,
        positional,
        return_type,
        rules: r.seq(5, r_rule)?,
        ensures: r.seq(5, r_rule)?,
        typed: if f & 4 != 0 {
            Typed::Strict
        } else {
            Typed::Mixed
        },
        stochastic: f & 1 != 0,
        on,
    })
}

fn r_impl(r: &mut R) -> Res<ImplDef> {
    let r#trait = r.qn()?;
    let type_args = r.seq(1, r_target)?;
    let target = r_target(r)?;
    let f = r.flags(1, "impl")?;
    let tag_value = if f & 1 != 0 {
        Some(r.str()?.to_owned())
    } else {
        None
    };
    Ok(ImplDef {
        r#trait,
        type_args,
        target,
        tag_value,
        methods: r.seq(2, |r| {
            Ok(match r.u8()? {
                0 => ImplMethod::Name(r_method_name(r)?),
                1 => ImplMethod::Typed(TypedImplMethod {
                    name: r_method_name(r)?,
                    return_type: r_type(r)?,
                }),
                t => return Err(RecordError::Tag("impl method", t)),
            })
        })?,
    })
}

/// Reads the payload of the current format.
fn r_payload(r: &mut R) -> Res<Vec<Entry>> {
    r.seq(2, |r| {
        let namespace = r.name()?;
        let declaration = match r.u8()? {
            0 => Declaration::Type(r_type_def(r)?),
            1 => Declaration::Trait(r_trait(r)?),
            2 => Declaration::Impl(r_impl(r)?),
            3 => Declaration::Function(r_function(r)?),
            4 => Declaration::Workflow(workflow::r_workflow(r)?),
            t => return Err(RecordError::Tag("declaration", t)),
        };
        Ok(Entry {
            namespace,
            declaration,
        })
    })
}

/// The format version of a record and the version of `rtemis-r8` that wrote
/// it, read from the header without checking the payload.
pub fn header(bytes: &[u8]) -> Result<(u32, String), RecordError> {
    let rest = bytes.strip_prefix(&MAGIC).ok_or(RecordError::Magic)?;
    let mut r = R { b: rest, depth: 0 };
    let format = r.u32()?;
    let writer = r.str()?.to_owned();
    Ok((format, writer))
}

/// Checks the header of a record as [`decode`] does: the magic bytes, the
/// format version, and the version of its writer ([`reads_writer`]), without
/// the checksum and the payload.
pub fn check_header(bytes: &[u8]) -> Result<(), RecordError> {
    let (format, writer) = header(bytes)?;
    reads_header(format, &writer)
}

/// Refuses a record of the format `format` or of the writer `writer` that
/// this crate does not read.
fn reads_header(format: u32, writer: &str) -> Result<(), RecordError> {
    if format != FORMAT {
        return Err(RecordError::Newer {
            format,
            writer: writer.to_string(),
        });
    }
    if !reads_writer(writer) {
        return Err(RecordError::Writer(writer.to_string()));
    }
    Ok(())
}

/// Reads a record: checks the magic bytes, the format version, the version of
/// its writer ([`reads_writer`]), and the checksum, then decodes the entries
/// into the current IR types.
pub fn decode(bytes: &[u8]) -> Result<Vec<Entry>, RecordError> {
    let rest = bytes.strip_prefix(&MAGIC).ok_or(RecordError::Magic)?;
    let mut r = R { b: rest, depth: 0 };
    let format = r.u32()?;
    let writer = r.str()?;
    reads_header(format, writer)?;
    let (crc, payload) = r.b.split_first_chunk::<4>().ok_or(RecordError::Truncated)?;
    if u32::from_le_bytes(*crc) != crc32c(payload) {
        return Err(RecordError::Checksum);
    }
    let mut r = R {
        b: payload,
        depth: 0,
    };
    let entries = match format {
        FORMAT => r_payload(&mut r)?,
        _ => unreachable!("format checked above"),
    };
    if !r.b.is_empty() {
        return Err(RecordError::Trailing);
    }
    Ok(entries)
}

/// Reads the payload of a table's metadata ([`w_table_metadata`]).
pub(crate) fn r_table_metadata(r: &mut R, columns: usize) -> Res<crate::metadata::TableMetadata> {
    let len = r.uv()?;
    if len != columns as u64 {
        return Err(RecordError::TableForm(format!(
            "it states {len} columns, and the table has {columns}"
        )));
    }
    let len = columns;
    let mut keys: Vec<&[u8]> = Vec::new();
    let mut types = Vec::new();
    let n = r.len(1)?;
    for _ in 0..n {
        let start = r.b;
        types.push(r_type(r)?);
        keys.push(&start[..start.len() - r.b.len()]);
    }
    let width = crate::metadata::width(types.len());
    if width > 0 && len > r.b.len() / width {
        return Err(RecordError::Truncated);
    }
    let mut entries = Vec::with_capacity(if width > 0 { len } else { 0 });
    if width > 0 {
        let (bytes, rest) = r.b.split_at(len * width);
        r.b = rest;
        entries.extend(bytes.chunks_exact(width).map(|c| match width {
            1 => u32::from(c[0]),
            2 => u32::from(u16::from_le_bytes([c[0], c[1]])),
            _ => u32::from_le_bytes([c[0], c[1], c[2], c[3]]),
        }));
    }
    let facts = r.seq(2, |r| {
        let at = usize::try_from(r.uv()?).map_err(|_| RecordError::Truncated)?;
        let flags = r.flags(0x3f, "column facts")?;
        let mut text = |bit: u8| -> Res<Option<String>> {
            Ok(if flags & (1 << bit) != 0 {
                Some(r.str()?.to_owned())
            } else {
                None
            })
        };
        let facts = crate::access::ColumnFacts {
            unit: text(0)?,
            description: text(1)?,
            of: text(2)?,
            source_name: text(3)?,
            sensitive: flags & 1 << 4 != 0,
        };
        Ok((at, facts, flags & 1 << 5 != 0))
    })?;
    let rules = r.seq(2, r_rule)?;
    crate::metadata::TableMetadata::from_parts(len, types, &keys, &entries, facts, rules)
        .map_err(RecordError::TableForm)
}

/// Reads a record of a table's metadata: checks the magic bytes, the format
/// version, and the checksum, then decodes the payload, which holds one
/// encoding of one structure: types distinct and in order, each a column
/// type that its checks admit and each used, an entry for each column,
/// facts in order of position, and rules that their check admits.
///
/// `columns` is the number of columns of the value that the record belongs to,
/// which the record states and which bounds what a read allocates; a record of
/// another number of columns is refused.
pub fn decode_table_metadata(
    bytes: &[u8],
    columns: usize,
) -> Result<crate::metadata::TableMetadata, RecordError> {
    let rest = bytes
        .strip_prefix(&TABLE_MAGIC)
        .ok_or(RecordError::TableMagic)?;
    let mut r = R { b: rest, depth: 0 };
    let format = r.u32()?;
    if format != FORMAT {
        return Err(RecordError::TableFormat(format));
    }
    let (crc, payload) = r.b.split_first_chunk::<4>().ok_or(RecordError::Truncated)?;
    if u32::from_le_bytes(*crc) != crc32c(payload) {
        return Err(RecordError::Checksum);
    }
    let mut r = R {
        b: payload,
        depth: 0,
    };
    let m = r_table_metadata(&mut r, columns)?;
    if !r.b.is_empty() {
        return Err(RecordError::Trailing);
    }
    Ok(m)
}

/// Reads a record of column types ([`encode_column_types`]): checks the magic
/// bytes, the format version, and the checksum, then decodes each column's
/// name and type, the names not empty and distinct, and each type a column
/// type that its checks admit ([`crate::ir::check_column_type`]).
pub fn decode_column_types(bytes: &[u8]) -> Result<Vec<(String, FieldType)>, RecordError> {
    let mut r = COLUMN_TYPES.payload(bytes)?;
    let columns = r.seq(2, |r| Ok((r.str()?.to_owned(), r_type(r)?)))?;
    if !r.b.is_empty() {
        return Err(RecordError::Trailing);
    }
    let mut seen = std::collections::HashSet::with_capacity(columns.len());
    for (k, (name, ty)) in columns.iter().enumerate() {
        if name.is_empty() || !seen.insert(name.as_str()) {
            return Err(RecordError::ColumnTypesForm(format!(
                "the name of column {} is empty or repeated",
                k + 1
            )));
        }
        if let Some(e) = crate::ir::check_column_type(ty).first() {
            return Err(RecordError::ColumnTypesForm(format!(
                "the type of column {} fails its check: {}",
                k + 1,
                e.message_in(&crate::problem::Neutral)
            )));
        }
    }
    Ok(columns)
}

#[cfg(test)]
mod tests {
    use super::crc32c;

    #[test]
    fn an_extension_value_reads_in_its_one_encoding_of_the_kinds_without_a_declared_type() {
        use super::{R, RecordError, W, r_self_describing, w_literal};
        use crate::ir::{Double, Literal as L};
        let read = |l: &L| {
            let mut w = W(Vec::new());
            w_literal(&mut w, l);
            r_self_describing(&mut R { b: &w.0, depth: 0 })
        };
        let kinds = L::Map(Box::new([
            ("a".into(), L::List(Box::new([L::Null, L::Logical(true)]))),
            ("b".into(), L::Integer(-2_147_483_647)),
            ("c".into(), L::Double(Double::constant(2.5).unwrap())),
            ("\u{e9}".into(), L::Character("s".into())),
        ]));
        assert_eq!(read(&kinds), Ok(kinds));
        // A double keeps its sign.
        assert_eq!(read(&L::double(-0.0)), Ok(L::double(-0.0)));
        // A kind with a declared type, a double that is not finite, and the
        // names of a map out of order are refused.
        assert_eq!(
            read(&L::Date(1)),
            Err(RecordError::Tag("value without a declared type", 7))
        );
        assert_eq!(
            read(&L::double(f64::INFINITY)),
            Err(RecordError::Number("inf".into()))
        );
        let unordered = L::Map(Box::new([("b".into(), L::Null), ("a".into(), L::Null)]));
        assert_eq!(read(&unordered), Err(RecordError::Key("a".into())));
    }

    #[test]
    fn the_type_of_a_file_or_a_directory_has_one_encoding() {
        use super::{R, RecordError, W, r_type, w_type};
        use crate::ir::build::{directory, file};
        let read = |b: &[u8]| r_type(&mut R { b, depth: 0 });
        let owned = |xs: &[&str]| xs.iter().map(|x| x.to_string()).collect::<Vec<_>>();
        for (ty, bytes) in [
            (file(None, vec![]), &b"\x1b\x00\x00"[..]),
            (
                file(Some("bam"), owned(&["^.idx", ".bai"])),
                b"\x1b\x01\x03bam\x02\x04.bai\x05^.idx",
            ),
            (directory(owned(&["b", "a"])), b"\x1c\x00\x02\x01a\x01b"),
        ] {
            let ty = ty.unwrap();
            let mut w = W(Vec::new());
            w_type(&mut w, &ty);
            assert_eq!(w.0, bytes);
            assert_eq!(read(bytes), Ok(ty));
        }
        // Another flag and a list out of order are refused.
        assert_eq!(read(b"\x1b\x02\x00"), Err(RecordError::Tag("file type", 2)));
        assert_eq!(
            read(b"\x1c\x01\x00"),
            Err(RecordError::Tag("directory type", 1))
        );
        assert_eq!(
            read(b"\x1c\x00\x02\x01b\x01a"),
            Err(RecordError::Key("a".into()))
        );
    }

    #[test]
    fn a_literal_of_each_tag_reads_back_in_its_one_encoding() {
        use super::{RecordError, literal_bytes, literal_of_bytes};
        use crate::ir::{Literal as L, VariantValue as V};
        use crate::name::{Name, QualifiedName};
        let one = |k: &str, x: L| -> crate::ir::literal::Members { Box::new([(k.into(), x)]) };
        let tags = [
            L::Null,
            L::Logical(false),
            L::Logical(true),
            L::Integer(-2_147_483_647),
            L::double(-0.0),
            L::Character("é".into()),
            L::Raw(Box::new([0, 255])),
            L::Date(-719_528),
            L::Datetime {
                micros: -3,
                zone: None,
            },
            L::Datetime {
                micros: 4,
                zone: Some("Asia/Tokyo".into()),
            },
            L::CivilDatetime(5),
            L::Factor {
                levels: Box::new(["x".into()]),
                codes: Box::new([1, crate::access::MISSING_CODE]),
            },
            L::List(Box::new([L::double(f64::NAN), L::Null])),
            L::Dense {
                shape: Box::new([1, 0]),
                data: Box::new([]),
                dimnames: Some(Box::new([L::Null, L::List(Box::new([]))])),
            },
            L::Record(one("a", L::Integer(1))),
            L::Variant {
                name: "U".into(),
                value: V::Unit,
            },
            L::Variant {
                name: "S".into(),
                value: V::Struct(one("a", L::Null)),
            },
            L::Variant {
                name: "N".into(),
                value: V::Newtype(one("a", L::Logical(true))),
            },
            L::Map(Box::new([("z".into(), L::Null), ("a".into(), L::Null)])),
            L::Concrete {
                ty: QualifiedName::new(Name::new("t").unwrap(), Name::new("T").unwrap()),
                value: Box::new(L::Record(Box::new([]))),
            },
            L::Missing,
        ];
        for (t, lit) in tags.iter().enumerate() {
            let bytes = literal_bytes(lit);
            assert_eq!(usize::from(bytes[0]), t, "{lit:?}");
            assert_eq!(literal_of_bytes(&bytes), Ok(lit.clone()), "{lit:?}");
        }
        let all = L::List(tags.into());
        assert_eq!(literal_of_bytes(&literal_bytes(&all)), Ok(all));
        // Each literal has one encoding: an integer outside R8's domain, a
        // NaN other than the quiet one, a code outside its factor's levels,
        // and a repeated member are refused, as are trailing bytes, a tag of
        // no literal, a count beyond the bytes, and a nesting beyond the
        // limit.
        // The zigzag varint of -2^31.
        let int_min = [3, 0xFF, 0xFF, 0xFF, 0xFF, 0x0F];
        assert_eq!(literal_of_bytes(&int_min), Err(RecordError::Varint));
        let mut na = vec![4];
        na.extend(crate::abi::NA_DOUBLE_BITS.to_le_bytes());
        assert_eq!(
            literal_of_bytes(&na),
            Err(RecordError::Number("NaN".into()))
        );
        // An open factor of one level whose code is 2.
        let code = [11, 1, 1, b'x', 1, 4];
        assert_eq!(
            literal_of_bytes(&code),
            Err(RecordError::Tag("factor code", 11))
        );
        let repeated = [14, 2, 1, b'a', 0, 1, b'a', 0];
        assert_eq!(
            literal_of_bytes(&repeated),
            Err(RecordError::Key("a".into()))
        );
        assert_eq!(literal_of_bytes(&[0, 0]), Err(RecordError::Trailing));
        assert_eq!(
            literal_of_bytes(&[21]),
            Err(RecordError::Tag("literal", 21))
        );
        assert_eq!(literal_of_bytes(&[12, 2, 0]), Err(RecordError::Truncated));
        assert_eq!(
            literal_of_bytes(&[13, 0, 0, 2]),
            Err(RecordError::Tag("dimnames", 2))
        );
        let mut deep = [12, 1].repeat(200);
        deep.push(0);
        assert_eq!(literal_of_bytes(&deep), Err(RecordError::Depth));
    }

    /// The mark of a column is a flag of its facts, beside texts and alone, and an entry
    /// without a fact or with a flag that names none is refused.
    #[test]
    fn a_record_of_table_metadata_keeps_the_marks() {
        use super::{decode_table_metadata, encode_table_metadata};
        use crate::access::ColumnFacts;
        use crate::metadata::TableMetadata;
        let mut b = TableMetadata::builder(3);
        b.push(None, ColumnFacts::SENSITIVE);
        b.push(None, ColumnFacts::default());
        b.push(
            None,
            ColumnFacts {
                unit: Some("mg".into()),
                sensitive: true,
                ..Default::default()
            },
        );
        let m = b.finish().with_unique(|i| i > 0);
        let bytes = encode_table_metadata(&m);
        let read = decode_table_metadata(&bytes, 3).unwrap();
        assert_eq!(read, m);
        assert!(read.is_sensitive(0) && !read.is_sensitive(1) && read.is_sensitive(2));
        assert!(!read.is_unique(0) && read.is_unique(1) && read.is_unique(2));
        let mut b = TableMetadata::builder(1);
        b.push(None, ColumnFacts::SENSITIVE);
        let one = encode_table_metadata(&b.finish());
        let at = one.iter().rposition(|&b| b == 1 << 4).unwrap();
        for flags in [0, 1 << 6] {
            let mut damaged = one.clone();
            damaged[at] = flags;
            assert!(decode_table_metadata(&damaged, 1).is_err(), "{flags}");
        }
    }

    #[test]
    fn a_record_of_column_types_reads_back() {
        use super::{COLUMN_TYPES_MAGIC, RecordError, decode_column_types, encode_column_types};
        use crate::ir::{DoubleType, FieldType};
        let x = FieldType::of_option(FieldType::Double(DoubleType::default()));
        let z = FieldType::Posixct {
            zone: Some("Europe/Paris".into()),
            round_to_microsecond: false,
        };
        let c = FieldType::CivilDatetime;
        let bytes = encode_column_types([("x", &x), ("z", &z), ("c", &c)]);
        assert_eq!(bytes[..4], COLUMN_TYPES_MAGIC);
        assert_eq!(
            decode_column_types(&bytes).unwrap(),
            vec![
                ("x".to_string(), x.clone()),
                ("z".to_string(), z),
                ("c".to_string(), c)
            ]
        );
        // A repeated name, a type that is no column type, and changed bytes
        // are refused.
        assert!(matches!(
            decode_column_types(&encode_column_types([("x", &x), ("x", &x)])),
            Err(RecordError::ColumnTypesForm(_))
        ));
        let semi = FieldType::SemiStructured;
        assert!(matches!(
            decode_column_types(&encode_column_types([("j", &semi)])),
            Err(RecordError::ColumnTypesForm(_))
        ));
        let mut changed = bytes.clone();
        *changed.last_mut().unwrap() ^= 1;
        assert_eq!(decode_column_types(&changed), Err(RecordError::Checksum));
        assert_eq!(
            decode_column_types(b"R8M\0"),
            Err(RecordError::ColumnTypesMagic)
        );
    }

    #[test]
    fn the_paths_of_the_crc_agree() {
        use super::{CRC_TABLES, Crc32c, crc_update_tables};
        let bytes: Vec<u8> = (0..100_003u32)
            .map(|i| (i.wrapping_mul(2_654_435_761) >> 13) as u8)
            .collect();
        // The CRC of one byte at a step, by the first table alone.
        let mut by_byte = !0u32;
        for &b in &bytes {
            by_byte = CRC_TABLES[0][((by_byte ^ u32::from(b)) & 0xff) as usize] ^ (by_byte >> 8);
        }
        let by_byte = !by_byte;
        assert_eq!(!crc_update_tables(!0, &bytes), by_byte);
        assert_eq!(crc32c(&bytes), by_byte);
        for cut in [0, 1, 7, 8, 9, 4096, 100_002] {
            let mut parts = Crc32c::new();
            parts.update(&bytes[..cut]);
            parts.update(&bytes[cut..]);
            assert_eq!(parts.finish(), by_byte, "cut at {cut}");
        }
    }

    #[test]
    fn crc32c_matches_the_check_value() {
        // The check value of CRC-32C (RFC 3720, appendix B.4).
        assert_eq!(crc32c(b"123456789"), 0xE306_9283);
        assert_eq!(crc32c(b""), 0);
    }
}
