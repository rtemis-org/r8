//! The content hash of a value: the SHA-256 of `R8V2`, a canonical binary
//! form of the value, and the digests of runs of cells that it holds.
//! Equality and the check of `unique` read the same walk (`Digests`).
//!
//! # `R8V2`
//!
//! Integers are little-endian. A string is its UTF-8 byte length as `u64`
//! followed by its bytes. A digest is the 32 bytes of a SHA-256.
//!
//! The preimage is `"R8V2"`, the value's qualified type name (a string), the
//! declaration hash of its type (a digest), and the value. A value is read in
//! the order its type declares, and each value starts with a tag (`u8`):
//!
//! | Tag | Value | Then |
//! |---|---|---|
//! | 0 | absent: an absent option, or a host-only field that holds nothing | |
//! | 1 | logical | `u8`, 0 or 1 |
//! | 2 | integer | `i32` |
//! | 3 | double | `f64` bits; `-0` as `+0`, every `NaN` as `0x7FF8000000000000` |
//! | 4 | character | string |
//! | 5 | date | `i32` days since 1970-01-01 |
//! | 6 | date-time | `i64` microseconds since 1970-01-01T00:00:00Z |
//! | 7 | raw | `u64` length, then the bytes |
//! | 8 | a run of cells: a `vec()` of logicals, integers, doubles, texts, dates, date-times, civil date-times, or positions, or a factor | its digest (`R8C2`) |
//! | 9 | a `vec()` of any other type | `u64` count, then each item |
//! | 10 | a `type_btree_map()` | `u64` count, then each key (string) and value, keys in the order of their UTF-8 bytes |
//! | 11 | a `type_index_map()` | `u64` count, then each key and value, in order |
//! | 12 | a value of `type_semi_structured()` | its node: tag 0 for null, then 1 logical, 2 integer, 3 double, and 4 character as above, 9 a list (`u64` count, then each item's node), and 10 a map (`u64` count, then each name and its node, names in the order of their UTF-8 bytes) |
//! | 13 | a host-only field that holds a value | |
//! | 14 | a dense matrix or array | its digest (`R8M2`) |
//! | 15 | a sparse matrix | its digest (`R8S2`) |
//! | 16 | a table | its digest (`R8T2`), then four lists, each a `u32` count and its entries: the stored types of the columns that the type does not declare (name and the type's digest, [`crate::identity::type_digest`], by the UTF-8 bytes of the names); for a value of a named table type, the order of those columns (names) and their units (name and unit, by name); and the table's own rules (the digest of each, [`crate::identity::rule_digest`], in order) |
//! | 17 | a struct | `u32` count of fields, then each field's value in declared order; an absent field with a default takes the default |
//! | 18 | an enum | `u32` position of the variant in the declared list, `u32` count of its fields, then each field's value |
//! | 19 | a value of a `dyn()` or `type_subtype()` field | its concrete type's qualified name (string) and declaration hash (digest), then the value |
//! | 20 | civil date-time | `i64` microseconds since the civil reading 1970-01-01T00:00:00 |
//! | 21 | position | `i32`, from 0, in every host |
//! | 22 | a file | flags (`u8`), the SHA-256 of the contents, then a `u32` count and, for each secondary file in the order of the UTF-8 bytes of its ending, the ending (string) and the SHA-256 of its contents; bit 0 of the flags states that the name of each file (string) stands before its SHA-256 ([`HashOptions::file_names`]) |
//! | 23 | a directory | flags (`u8`), then its digest, `R8F1` ([`crate::value::OwnedDirectory::digest()`]); bit 0 of the flags states that the directory's name (string) stands before it |
//!
//! # Runs of cells
//!
//! A run (a table column, a vector, the cells of a dense array, the values of
//! a sparse matrix) has the element tag of its scalar type: 1 logical, 2
//! integer, 3 double, 4 character, 5 date, 6 date-time, 7 factor (its codes,
//! 1-based), 8 civil date-time (`i64` microseconds), 9 position (`i32`, from 0). Its digest, `R8C2`, is the SHA-256 of `"R8C2"`, the element tag
//! (`u8`), the number of cells (`u64`), for a factor its ordered flag (`u8`)
//! and its levels (a `u64` count, then each string), then the digest of each
//! block of [`BLOCK_CELLS`] cells, in order. A block's digest is the SHA-256
//! of its validity bitmap, `ceil(cells / 8)` bytes, least significant bit
//! first, 1 marking a present cell, followed by its values, a missing cell
//! written as the zeros of its width (a string of length 0, a code of 0).
//!
//! - Table, `R8T2`: the SHA-256 of `"R8T2"`, the rows (`u64`), the number of
//!   columns (`u32`), then each column's name (a string) and digest, in the
//!   order of the UTF-8 bytes of the names.
//! - Dense matrix or array, `R8M2`: the SHA-256 of `"R8M2"`, the element tag,
//!   the number of dimensions (`u32`), each extent (`u64`), the digest of the
//!   cells in column-major order as one run, then per dimension a `u8`, 0
//!   without names and 1 with, followed by its names.
//! - Sparse matrix, `R8S2`: the SHA-256 of `"R8S2"`, the element tag, the rows
//!   and columns (`u64` each), the number of stored values (`u64`), the
//!   SHA-256 of the column offsets and that of the row indices (`u64` each),
//!   the digest of the stored values as one run, then the names of its two
//!   dimensions, as a dense matrix's.
//!
//! The blocks of runs whose cells the host holds as one array (doubles,
//! integers, date-times held as seconds, a factor's codes) are digested on the
//! call's threads; every other run is read on the calling thread.

use std::borrow::Cow;
use std::collections::HashMap;
use std::sync::atomic::{AtomicUsize, Ordering};

use sha2::{Digest, Sha256};

use crate::access::{
    Access, Codes, Dimnames, Positions, SemiNode, State, Table, is_na_real, micros_nearest,
    state_at,
};
use crate::emit::Sensitive;
use crate::ir::{Column, FieldDef, FieldType, TypeDef};
use crate::metadata::TableMetadata;
use crate::name::QualifiedName;
use crate::name_index::{NameIndex, declared_at};
use crate::rules::TypeLookup;

/// The cells of a block of a run.
pub const BLOCK_CELLS: usize = 65_536;

/// The fewest cells, over the runs of one call, that the call's threads
/// share; fewer are read on the calling thread alone.
const CELLS_FOR_THREADS: usize = 1 << 20;

// The tags of `R8V2`.
const ABSENT: u8 = 0;
const LOGICAL: u8 = 1;
const INTEGER: u8 = 2;
const DOUBLE: u8 = 3;
const CHARACTER: u8 = 4;
const DATE: u8 = 5;
const DATETIME: u8 = 6;
const RAW: u8 = 7;
const RUN: u8 = 8;
const SEQUENCE: u8 = 9;
const BTREE_MAP: u8 = 10;
const INDEX_MAP: u8 = 11;
const SEMI_STRUCTURED: u8 = 12;
const HOST: u8 = 13;
const ARRAY: u8 = 14;
const SPARSE: u8 = 15;
const TABLE: u8 = 16;
const STRUCT: u8 = 17;
const ENUM: u8 = 18;
const CONCRETE: u8 = 19;
const CIVIL_DATETIME: u8 = 20;
const POSITION: u8 = 21;
const FILE: u8 = 22;
const DIRECTORY: u8 = 23;
const MISSING: u8 = 24;

/// The bit of the flags of a file that states that its names follow.
const FILE_NAMES: u8 = 1;

/// What a content hash does with the content of a sensitive field or column.
///
/// The hash gives away content of few possible values: who holds it computes the hash of
/// each and compares.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum SensitiveMode {
    /// A value that reaches a sensitive field or column has no hash, and the call gives
    /// their names. The declarations of the types that the value holds state the marks:
    /// for a `dyn()` or `type_subtype()` field, that of the concrete type. A marked field
    /// or column counts whether or not it holds anything, so that the refusal does not
    /// tell that it is absent or has no cells. An absent value of a struct, which holds
    /// no field, and an empty vector or map of structs reach none of their marks.
    #[default]
    Refuse,
    /// The hash reads the content as it reads any other.
    Include,
}

/// What a content hash takes beside the value.
pub struct HashOptions<'h> {
    /// The threads that digest the blocks of runs.
    pub threads: usize,
    /// The declaration hash of a type, where the host holds it computed;
    /// `None` computes it ([`crate::identity::declaration_hash`]).
    pub declaration_hash: Option<&'h dyn Fn(&QualifiedName) -> crate::identity::Digest>,
    /// The JSON Pointers of the host-only fields that hold a value in the host,
    /// for a host form that cannot hold them, such as JSON.
    pub host_only: &'h [String],
    /// What the hash does with sensitive content.
    pub sensitive: SensitiveMode,
    /// Whether the name of each file enters, which a program that takes the file sees.
    /// The hash of a value leaves it out, as equality does.
    pub file_names: bool,
}

impl Default for HashOptions<'_> {
    fn default() -> Self {
        HashOptions {
            threads: 1,
            declaration_hash: None,
            host_only: &[],
            sensitive: SensitiveMode::Refuse,
            file_names: false,
        }
    }
}

/// The content hash of a valid value of the named type `ty`, `sha256:<hex>`, or the
/// sensitive content for which it is refused ([`SensitiveMode`]): the first field, or the
/// columns of the first table that has one.
pub fn content_hash<'a, A: Access<'a>>(
    value: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    options: &HashOptions<'_>,
) -> Result<String, Sensitive> {
    let mut w = V2::new(lookup, options);
    w.s.put(b"R8V2");
    w.s.str(&ty.to_string());
    let d = w.declaration(ty);
    w.s.put(&d);
    w.named_type(ty, value);
    match w.sensitive.is_empty() {
        true => Ok(crate::identity::Digest(w.s.finish()).to_string()),
        false => Err(w.sensitive),
    }
}

// ------------------------------------------------------------------ stream

/// A SHA-256 state written through a buffer, so that small writes update the
/// state in blocks.
struct Stream {
    h: Sha256,
    buf: Vec<u8>,
}

impl Stream {
    fn new() -> Self {
        Stream {
            h: Sha256::new(),
            buf: Vec::with_capacity(1 << 14),
        }
    }

    fn put(&mut self, bytes: &[u8]) {
        self.buf.extend_from_slice(bytes);
        if self.buf.len() >= 1 << 14 {
            self.h.update(&self.buf);
            self.buf.clear();
        }
    }

    fn u8(&mut self, x: u8) {
        self.put(&[x]);
    }

    fn u32(&mut self, x: usize) {
        self.put(&(x as u32).to_le_bytes());
    }

    fn u64(&mut self, x: usize) {
        self.put(&(x as u64).to_le_bytes());
    }

    fn str(&mut self, s: &str) {
        self.u64(s.len());
        self.put(s.as_bytes());
    }

    fn finish(mut self) -> [u8; 32] {
        self.h.update(&self.buf);
        self.h.finalize().into()
    }
}

fn put_str(out: &mut Vec<u8>, s: &str) {
    out.extend_from_slice(&(s.len() as u64).to_le_bytes());
    out.extend_from_slice(s.as_bytes());
}

/// A double's bits in the canonical forms: `-0` as `+0`, every `NaN` as one.
pub(crate) fn double_bits(x: f64) -> u64 {
    if x.is_nan() {
        0x7FF8_0000_0000_0000
    } else if x == 0.0 {
        0
    } else {
        x.to_bits()
    }
}

/// The element tag of a run of `ft`, 0 for a type that is no scalar.
pub(crate) fn element_tag(ft: &FieldType) -> u8 {
    match ft.present() {
        FieldType::Logical => 1,
        FieldType::Integer(_) => 2,
        FieldType::Double(_) => 3,
        FieldType::Character(_) => 4,
        FieldType::Date => 5,
        FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => 6,
        FieldType::Factor { .. } | FieldType::FactorOpen { .. } => 7,
        FieldType::CivilDatetime => 8,
        FieldType::Position => 9,
        _ => 0,
    }
}

// -------------------------------------------------------------------- runs

/// The written code of each of a factor's codes: the position of its level
/// among the written levels, 1-based, and 0 for a missing cell or a level
/// outside them.
#[derive(Clone)]
struct Remap {
    /// The written levels are the factor's own.
    same: bool,
    /// The number of the factor's levels.
    levels: usize,
    /// The written code of each of the factor's codes, where they differ.
    table: Vec<i32>,
}

impl Remap {
    fn code(&self, c: i32) -> i32 {
        let k = (c as u32).wrapping_sub(1) as usize;
        if k >= self.levels {
            0
        } else if self.same {
            c
        } else {
            self.table[k]
        }
    }
}

/// Cells that a worker thread reads: an array that the host holds.
#[derive(Clone, Copy)]
enum Slice<'s> {
    /// Doubles; a missing cell is R's `NA_real_`.
    Doubles(&'s [f64]),
    /// Whole numbers; a missing cell is `i32::MIN`.
    Integers(&'s [i32]),
    /// Date-times as seconds; a missing cell is a `NaN`.
    Seconds(&'s [f64]),
    /// Civil date-times as whole microseconds; a missing cell is a `NaN`.
    Micros(&'s [f64]),
    /// Date-times or civil date-times as `i64` microseconds; a missing cell
    /// is `i64::MIN`.
    Counts(&'s [i64]),
    /// A factor's codes, written through the remap.
    Codes(&'s [i32], &'s Remap),
    /// Positions, written from 0.
    Positions(Positions<'s>),
}

/// The cells of a run.
enum Cells<'s, A> {
    /// An array that the host holds.
    Slice(Slice<'s>),
    /// A sequence handle, read on the calling thread.
    Host(A),
    /// A factor's codes that the host holds in no array.
    HostCodes(&'s Codes<A>, &'s Remap),
}

/// A run of cells, with what its digest states before the blocks.
struct Run<'s, A> {
    tag: u8,
    n: usize,
    /// A factor's ordered flag and levels.
    head: Vec<u8>,
    cells: Cells<'s, A>,
}

impl<'s, 'a: 's, A: Access<'a>> Run<'s, A> {
    /// A run of `n` cells of the scalar type `ft` read through `v`.
    fn of(ft: &FieldType, v: A, n: usize) -> Self {
        let tag = element_tag(ft);
        let slice = match tag {
            2 => v.i32_slice().map(Slice::Integers),
            3 => v.f64_slice().map(Slice::Doubles),
            6 => (v.i64_slice().map(Slice::Counts)).or_else(|| v.f64_slice().map(Slice::Seconds)),
            8 => (v.i64_slice().map(Slice::Counts)).or_else(|| v.f64_slice().map(Slice::Micros)),
            9 => v.position_slice().map(Slice::Positions),
            _ => None,
        };
        let cells = match slice {
            Some(s) if s.len() >= n => Cells::Slice(s),
            _ => Cells::Host(v),
        };
        Run {
            tag,
            n,
            head: Vec::new(),
            cells,
        }
    }

    /// A run of a factor's codes, with its written levels and ordered flag.
    fn factor(f: &'s FactorRun<'a, A>) -> Self {
        let n = f.factor.codes.len();
        let mut head = vec![u8::from(f.ordered)];
        head.extend_from_slice(&(f.levels.len() as u64).to_le_bytes());
        for l in &f.levels {
            put_str(&mut head, l);
        }
        let cells = match f.factor.codes.slice() {
            Some(s) if s.len() >= n => Cells::Slice(Slice::Codes(s, &f.remap)),
            _ => Cells::HostCodes(&f.factor.codes, &f.remap),
        };
        Run {
            tag: 7,
            n,
            head,
            cells,
        }
    }

    fn blocks(&self) -> usize {
        self.n.div_ceil(BLOCK_CELLS)
    }
}

impl Slice<'_> {
    fn len(&self) -> usize {
        match self {
            Slice::Doubles(s) | Slice::Seconds(s) | Slice::Micros(s) => s.len(),
            Slice::Integers(s) | Slice::Codes(s, _) => s.len(),
            Slice::Counts(s) => s.len(),
            Slice::Positions(s) => s.len(),
        }
    }

    /// The digest of the block of cells `start..end`.
    fn block(&self, start: usize, end: usize) -> [u8; 32] {
        let mut h = Sha256::new();
        match *self {
            Slice::Doubles(s) => stream_cells(
                &mut h,
                &s[start..end],
                |x| !is_na_real(x),
                |x| {
                    let b = if is_na_real(x) { 0 } else { double_bits(x) };
                    b.to_le_bytes()
                },
            ),
            Slice::Integers(s) => stream_cells(
                &mut h,
                &s[start..end],
                |x| x != i32::MIN,
                |x| (if x == i32::MIN { 0 } else { x }).to_le_bytes(),
            ),
            Slice::Seconds(s) => stream_cells(
                &mut h,
                &s[start..end],
                |x| !x.is_nan(),
                |x| (if x.is_nan() { 0 } else { micros_nearest(x) }).to_le_bytes(),
            ),
            Slice::Micros(s) => stream_cells(
                &mut h,
                &s[start..end],
                |x| !x.is_nan(),
                |x| (if x.is_nan() { 0 } else { x as i64 }).to_le_bytes(),
            ),
            Slice::Counts(s) => stream_cells(
                &mut h,
                &s[start..end],
                |x| x != i64::MIN,
                |x| (if x == i64::MIN { 0 } else { x }).to_le_bytes(),
            ),
            Slice::Codes(s, remap) => stream_cells(
                &mut h,
                &s[start..end],
                |c| remap.code(c) != 0,
                |c| remap.code(c).to_le_bytes(),
            ),
            Slice::Positions(s) => {
                let (raw, base) = s.range(start, end).raw_parts();
                stream_cells(
                    &mut h,
                    raw,
                    |x| x != i32::MIN,
                    |x| (if x == i32::MIN { 0 } else { x - base }).to_le_bytes(),
                )
            }
        }
        h.finalize().into()
    }
}

/// The cells that [`stream_cells`] converts for each update of the hasher, so
/// that the bytes of a block stay in the processor's first-level cache.
const CHUNK_CELLS: usize = 512;

/// Writes into `h` the validity bitmap of `cells`, 8 cells a byte, least
/// significant bit first, then the `W` bytes of each cell's value, in chunks
/// of [`CHUNK_CELLS`] cells. The bytes are those of a block of `R8C2`.
fn stream_cells<T: Copy, const W: usize>(
    h: &mut Sha256,
    cells: &[T],
    present: impl Fn(T) -> bool,
    bytes: impl Fn(T) -> [u8; W],
) {
    let mut out = [0u8; CHUNK_CELLS * 8];
    for chunk in cells.chunks(CHUNK_CELLS * 8) {
        let mut k = 0;
        for eight in chunk.chunks(8) {
            let mut byte = 0u8;
            for (j, &x) in eight.iter().enumerate() {
                byte |= u8::from(present(x)) << j;
            }
            out[k] = byte;
            k += 1;
        }
        h.update(&out[..k]);
    }
    for chunk in cells.chunks(CHUNK_CELLS) {
        for (k, &x) in chunk.iter().enumerate() {
            out[k * W..(k + 1) * W].copy_from_slice(&bytes(x));
        }
        h.update(&out[..chunk.len() * W]);
    }
}

/// The buffers of the blocks that the calling thread reads through the host,
/// reused from block to block: the validity bitmap and the values.
#[derive(Default)]
struct Buffers {
    bits: Vec<u8>,
    values: Vec<u8>,
}

/// The digest of the block of cells `start..end` of a run read on the calling
/// thread.
fn host_block<'a, A: Access<'a>>(
    tag: u8,
    cells: &Cells<'_, A>,
    start: usize,
    end: usize,
    buf: &mut Buffers,
) -> [u8; 32] {
    let len = end - start;
    let Buffers { bits, values } = buf;
    bits.clear();
    bits.resize(len.div_ceil(8), 0);
    values.clear();
    {
        let mut mark = |i: usize, present: bool| {
            if present {
                bits[(i - start) / 8] |= 1 << ((i - start) % 8);
            }
        };
        match cells {
            Cells::Slice(s) => return s.block(start, end),
            Cells::HostCodes(codes, remap) => codes.each_in(start, end, |i, c| {
                let c = remap.code(c);
                mark(i, c != 0);
                values.extend_from_slice(&c.to_le_bytes());
            }),
            Cells::Host(v) => match tag {
                1 => v.each_logical_in(start, end, |i, r| {
                    let r = r.ok().flatten();
                    mark(i, r.is_some());
                    values.push(u8::from(r == Some(true)));
                }),
                2 => v.each_integer_in(start, end, |i, r| {
                    let r = r.ok().flatten();
                    mark(i, r.is_some());
                    values.extend_from_slice(&(r.unwrap_or(0) as i32).to_le_bytes());
                }),
                9 => v.each_position_in(start, end, |i, r| {
                    let r = r.ok().flatten();
                    mark(i, r.is_some());
                    values.extend_from_slice(&(r.unwrap_or(0) as i32).to_le_bytes());
                }),
                3 => v.each_double_in(start, end, |i, r| {
                    let r = r.ok().flatten();
                    mark(i, r.is_some());
                    values.extend_from_slice(&double_bits(r.unwrap_or(0.0)).to_le_bytes());
                }),
                4 => v.each_character_in(start, end, |i, r| {
                    let r = r.ok().flatten();
                    mark(i, r.is_some());
                    put_str(values, r.as_deref().unwrap_or(""));
                }),
                5 => v.each_date_in(start, end, |i, r| {
                    let r = r.ok().flatten();
                    mark(i, r.is_some());
                    values.extend_from_slice(&(r.unwrap_or(0) as i32).to_le_bytes());
                }),
                6 => v.each_datetime_in(start, end, |i, r| {
                    let r = r.ok().flatten();
                    mark(i, r.is_some());
                    values.extend_from_slice(&r.unwrap_or(0).to_le_bytes());
                }),
                8 => v.each_civil_datetime_in(start, end, |i, r| {
                    let r = r.ok().flatten();
                    mark(i, r.is_some());
                    values.extend_from_slice(&r.unwrap_or(0).to_le_bytes());
                }),
                _ => {}
            },
        }
    }
    let mut h = Sha256::new();
    h.update(&bits[..]);
    h.update(&values[..]);
    h.finalize().into()
}

/// The digest of the block `b` of `run`, read on the calling thread.
fn block_of<'a, A: Access<'a>>(run: &Run<'_, A>, b: usize, buf: &mut Buffers) -> [u8; 32] {
    let start = b * BLOCK_CELLS;
    let end = (start + BLOCK_CELLS).min(run.n);
    host_block(run.tag, &run.cells, start, end, buf)
}

/// The hasher of a run's digest after what it states before the blocks: the
/// element tag, the number of cells, and a factor's flag and levels.
fn run_head<A>(run: &Run<'_, A>) -> Sha256 {
    let mut h = Sha256::new();
    h.update(b"R8C2");
    h.update([run.tag]);
    h.update((run.n as u64).to_le_bytes());
    h.update(&run.head);
    h
}

/// The digest of one run on the calling thread, each block's digest written
/// into the run's as it is taken.
fn run_alone<'a, A: Access<'a>>(run: &Run<'_, A>) -> [u8; 32] {
    let mut h = run_head(run);
    let mut buf = Buffers::default();
    for b in 0..run.blocks() {
        crate::progress::tick_block();
        h.update(block_of(run, b, &mut buf));
    }
    h.finalize().into()
}

/// The digests (`R8C2`) of `runs`, in order. The blocks of runs whose cells
/// the host holds as arrays are digested on `threads` threads where they hold
/// at least [`CELLS_FOR_THREADS`] cells; the calling thread reads the other
/// runs, then takes blocks with the workers. A worker that does not start, as
/// on webR, leaves its blocks to the others.
fn digest_runs<'a, A: Access<'a>>(runs: &[Run<'_, A>], threads: usize) -> Vec<[u8; 32]> {
    // The cells and the blocks that workers may share.
    let (shared, shareable) = runs
        .iter()
        .filter(|r| matches!(r.cells, Cells::Slice(_)))
        .fold((0, 0), |(n, b), r| (n + r.n, b + r.blocks()));
    if threads <= 1 || shareable < 2 || shared < CELLS_FOR_THREADS {
        return runs.iter().map(run_alone).collect();
    }
    let mut blocks: Vec<Vec<[u8; 32]>> = runs.iter().map(|r| vec![[0; 32]; r.blocks()]).collect();
    // The blocks that a worker may digest: run, block, cells, and the end of
    // the block's cells.
    let mut tasks: Vec<(usize, usize, Slice<'_>, usize)> = Vec::with_capacity(shareable);
    for (r, run) in runs.iter().enumerate() {
        if let Cells::Slice(s) = run.cells {
            for b in 0..run.blocks() {
                tasks.push((r, b, s, ((b + 1) * BLOCK_CELLS).min(run.n)));
            }
        }
    }
    let digest = |(_, b, s, end): &(usize, usize, Slice<'_>, usize)| s.block(b * BLOCK_CELLS, *end);
    // The runs that only the calling thread reads.
    let host = |blocks: &mut Vec<Vec<[u8; 32]>>| {
        let mut buf = Buffers::default();
        for (r, run) in runs.iter().enumerate() {
            if matches!(run.cells, Cells::Slice(_)) {
                continue;
            }
            for (b, out) in blocks[r].iter_mut().enumerate() {
                crate::progress::tick_block();
                *out = block_of(run, b, &mut buf);
            }
        }
    };
    {
        let next = AtomicUsize::new(0);
        let work = || {
            let mut out = Vec::new();
            loop {
                let k = next.fetch_add(1, Ordering::Relaxed);
                let Some(t) = tasks.get(k) else { break };
                out.push((k, digest(t)));
            }
            out
        };
        let done = std::thread::scope(|s| {
            let workers: Vec<_> = (1..threads.min(tasks.len()))
                .filter_map(|_| std::thread::Builder::new().spawn_scoped(s, work).ok())
                .collect();
            host(&mut blocks);
            let mut done = work();
            for w in workers {
                match w.join() {
                    Ok(part) => done.extend(part),
                    Err(e) => std::panic::resume_unwind(e),
                }
            }
            done
        });
        for (k, d) in done {
            let (r, b, _, _) = tasks[k];
            blocks[r][b] = d;
        }
    }
    runs.iter()
        .zip(blocks)
        .map(|(run, digests)| {
            let mut h = run_head(run);
            for d in &digests {
                h.update(d);
            }
            h.finalize().into()
        })
        .collect()
}

/// A factor read for its run: the factor, its written levels, its ordered
/// flag, and the remap of its codes.
struct FactorRun<'a, A> {
    factor: crate::access::Factor<'a, A>,
    levels: Vec<String>,
    ordered: bool,
    remap: Remap,
}

impl<'a, A: Access<'a>> FactorRun<'a, A> {
    /// The factor of the type `ft` read through `v`: the declared levels of a
    /// fixed type, or the value's own levels of an open type.
    fn read(ft: &FieldType, v: A) -> Option<Self> {
        let (declared, ordered) = ft.present().factor_parts()?;
        let factor = v.factor(declared, ordered).ok()?;
        let levels: Vec<String> = match declared {
            Some(d) => d.iter().map(|l| l.to_string()).collect(),
            None => factor.levels.iter().map(|l| l.to_string()).collect(),
        };
        let same = levels.len() == factor.levels.len()
            && levels
                .iter()
                .zip(&factor.levels)
                .all(|(a, b)| a == b.as_ref());
        let table = if same {
            Vec::new()
        } else {
            let index: HashMap<&str, i32> = levels
                .iter()
                .enumerate()
                .map(|(k, l)| (l.as_str(), k as i32 + 1))
                .collect();
            factor
                .levels
                .iter()
                .map(|l| index.get(l.as_ref()).copied().unwrap_or(0))
                .collect()
        };
        let remap = Remap {
            same,
            levels: factor.levels.len(),
            table,
        };
        Some(FactorRun {
            factor,
            levels,
            ordered,
            remap,
        })
    }
}

/// The digest of a run of `n` cells of the scalar type `ft` read through `v`,
/// a factor's included.
fn run_digest<'a, A: Access<'a>>(ft: &FieldType, v: A, n: usize, threads: usize) -> [u8; 32] {
    if element_tag(ft) == 7 {
        let f = FactorRun::read(ft, v);
        return match &f {
            Some(f) => digest_run(&Run::factor(f), threads),
            None => run_alone::<A>(&Run {
                tag: 7,
                n: 0,
                head: Vec::new(),
                cells: Cells::Host(v),
            }),
        };
    }
    digest_run(&Run::of(ft, v, n), threads)
}

/// The digest of one run, on `threads` threads where [`digest_runs`] shares
/// its blocks, and in place otherwise.
fn digest_run<'a, A: Access<'a>>(run: &Run<'_, A>, threads: usize) -> [u8; 32] {
    if threads <= 1 || run.n < CELLS_FOR_THREADS || !matches!(run.cells, Cells::Slice(_)) {
        return run_alone(run);
    }
    digest_runs(std::slice::from_ref(run), threads)[0]
}

/// The digest of a vector of scalars, `R8C2`, which a table column of the same
/// cells takes.
pub(crate) fn vec_digest<'a, A: Access<'a>>(element: &FieldType, v: A, threads: usize) -> [u8; 32] {
    let n = v.vec(element).unwrap_or(0);
    run_digest(element, v, n, threads)
}

/// The digest of each column of a table, `R8C2`, in the order of its
/// columns, whose metadata is `meta`, of the declared columns `columns`: the
/// digests that [`table_digest`] combines, and that a table's descriptor
/// holds (`crate::r8d::descriptor`).
pub(crate) fn column_digests<'a, A: Access<'a>, C: Column>(
    columns: &[C],
    t: &Table<'a, A>,
    meta: Option<&TableMetadata>,
    v: A,
    threads: usize,
) -> Vec<[u8; 32]> {
    let n = t.rows as usize;
    let index = NameIndex::new(columns.len());
    // Each column with its effective type.
    let cols: Vec<(A, Option<FieldType>)> = t
        .columns
        .iter()
        .enumerate()
        .map(|(i, (name, cells))| {
            let declared = declared_at(&index, columns, i, name).map(|c| &c.field().ty);
            let ft = meta
                .and_then(|m| crate::access::column_type(m, i, name, declared, v, *cells).ok())
                .map(Cow::into_owned);
            (*cells, ft)
        })
        .collect();
    let factors: Vec<Option<FactorRun<'a, A>>> = cols
        .iter()
        .map(|(cells, ft)| match ft {
            Some(ft) if element_tag(ft) == 7 => FactorRun::read(ft, *cells),
            _ => None,
        })
        .collect();
    let runs: Vec<Run<'_, A>> = cols
        .iter()
        .zip(&factors)
        .map(|((cells, ft), f)| match (ft, f) {
            (_, Some(f)) => Run::factor(f),
            (Some(ft), None) if element_tag(ft) != 7 => Run::of(ft, *cells, n),
            (ft, None) => Run {
                tag: ft.as_ref().map_or(0, element_tag),
                n: 0,
                head: Vec::new(),
                cells: Cells::Host(*cells),
            },
        })
        .collect();
    digest_runs(&runs, threads)
}

/// The digest of a table, `R8T2`, whose metadata is `meta`, of the declared
/// columns `columns`.
pub(crate) fn table_digest<'a, A: Access<'a>, C: Column>(
    columns: &[C],
    t: &Table<'a, A>,
    meta: Option<&TableMetadata>,
    v: A,
    threads: usize,
) -> [u8; 32] {
    let digests = column_digests(columns, t, meta, v, threads);
    // The columns in the order of the bytes of their names.
    let mut order: Vec<usize> = (0..t.columns.len()).collect();
    order.sort_by(|&a, &b| t.columns[a].0.as_bytes().cmp(t.columns[b].0.as_bytes()));
    let mut h = Sha256::new();
    h.update(b"R8T2");
    h.update(t.rows.to_le_bytes());
    h.update((t.columns.len() as u32).to_le_bytes());
    for k in order {
        let name = t.columns[k].0.as_ref();
        h.update((name.len() as u64).to_le_bytes());
        h.update(name.as_bytes());
        h.update(digests[k]);
    }
    h.finalize().into()
}

/// The digest of a dense matrix or array of `element`, `R8M2`.
pub(crate) fn dense_digest<'a, A: Access<'a>>(
    element: &FieldType,
    v: A,
    threads: usize,
) -> [u8; 32] {
    let mut h = Sha256::new();
    let Ok(d) = v.dense(element) else {
        return h.finalize().into();
    };
    h.update(b"R8M2");
    h.update([element_tag(element)]);
    h.update((d.shape.len() as u32).to_le_bytes());
    for x in &d.shape {
        h.update(x.to_le_bytes());
    }
    h.update(run_digest(element, d.data, d.len, threads));
    put_dimnames(&mut h, d.shape.len(), &d.dimnames);
    h.finalize().into()
}

/// Writes the names of the `rank` dimensions of a matrix or an array to `h`: per
/// dimension a `u8`, 0 without names and 1 with, followed by its names.
fn put_dimnames<'a, A: Access<'a>>(h: &mut Sha256, rank: usize, dimnames: &Option<Dimnames<A>>) {
    let mut names = Vec::new();
    for i in 0..rank {
        match dimnames.as_ref().and_then(|dn| dn.get(i)?.as_ref()) {
            Some(dim) => {
                h.update([1]);
                dim.each_block(|block| {
                    names.clear();
                    for n in block {
                        put_str(&mut names, n);
                    }
                    h.update(&names);
                });
            }
            None => h.update([0]),
        }
    }
}

/// The digest of a sparse matrix of `element`, `R8S2`.
pub(crate) fn sparse_digest<'a, A: Access<'a>>(
    element: &FieldType,
    v: A,
    threads: usize,
) -> [u8; 32] {
    let mut h = Sha256::new();
    let Ok(s) = v.sparse(element) else {
        return h.finalize().into();
    };
    h.update(b"R8S2");
    h.update([element_tag(element)]);
    h.update(s.shape[0].to_le_bytes());
    h.update(s.shape[1].to_le_bytes());
    h.update((s.len as u64).to_le_bytes());
    let mut bytes = Vec::new();
    for ix in [&s.indptr, &s.indices] {
        let mut d = Sha256::new();
        ix.each_block(|block| {
            bytes.clear();
            for x in block {
                bytes.extend_from_slice(&x.to_le_bytes());
            }
            d.update(&bytes);
        });
        h.update(d.finalize());
    }
    h.update(run_digest(element, s.data, s.len, threads));
    put_dimnames(&mut h, s.shape.len(), &s.dimnames);
    h.finalize().into()
}

// ------------------------------------------------------------------ walker

/// The digests of values by the walk of `R8V2` without its prefix: the
/// SHA-256 of a value's tag and what follows it, read by its field type on
/// one thread. Two valid values of one type have one digest exactly where
/// they have one content hash. [`crate::equal`] compares by them where it
/// pairs no members, and the check of `unique` keys a sequence's items by
/// them. The declaration hashes that the walks of `dyn()` values read are
/// kept across the calls of one `Digests`.
pub(crate) struct Digests<'l> {
    lookup: &'l dyn TypeLookup,
    hashes: HashMap<String, [u8; 32]>,
    numbers: bool,
}

impl<'l> Digests<'l> {
    /// The digests of values whose named types `lookup` holds.
    pub(crate) fn new(lookup: &'l dyn TypeLookup) -> Self {
        Digests {
            lookup,
            hashes: HashMap::new(),
            numbers: false,
        }
    }

    /// The digests of a rule's comparison of two values that no declared
    /// type pairs: every integer enters as the double of its value, in an
    /// integer field and in `type_semi_structured()` alike, so that an integer and a
    /// double that are equal as numbers compare equal.
    pub(crate) fn numeric(lookup: &'l dyn TypeLookup) -> Self {
        Digests {
            numbers: true,
            ..Digests::new(lookup)
        }
    }

    /// The digest of the valid value `v` of the field type `ft`.
    pub(crate) fn of<'a, A: Access<'a>>(&mut self, ft: &FieldType, v: A) -> [u8; 32] {
        let mut w = V2 {
            lookup: self.lookup,
            s: Stream::new(),
            threads: 1,
            declared: None,
            hashes: std::mem::take(&mut self.hashes),
            host_only: &[],
            path: String::new(),
            numbers: self.numbers,
            refuses: false,
            file_names: false,
            sensitive: Sensitive::default(),
        };
        w.value(ft, v);
        self.hashes = std::mem::take(&mut w.hashes);
        w.s.finish()
    }
}

/// The walk of a value into `R8V2`.
struct V2<'l, 'h> {
    lookup: &'l dyn TypeLookup,
    s: Stream,
    threads: usize,
    declared: Option<&'h dyn Fn(&QualifiedName) -> crate::identity::Digest>,
    /// The declaration hashes computed in the walk, by type.
    hashes: HashMap<String, [u8; 32]>,
    host_only: &'h [String],
    /// The JSON Pointer of the value written, kept where `host_only` is not
    /// empty.
    path: String,
    /// Whether an integer enters as the double of its value ([`Digests::numeric`]).
    numbers: bool,
    /// Whether sensitive content ends the walk ([`SensitiveMode::Refuse`]).
    refuses: bool,
    file_names: bool,
    /// The sensitive content that ended the walk.
    sensitive: Sensitive,
}

impl<'l, 'h> V2<'l, 'h> {
    fn new(lookup: &'l dyn TypeLookup, options: &HashOptions<'h>) -> Self {
        V2 {
            lookup,
            s: Stream::new(),
            threads: options.threads.max(1),
            declared: options.declaration_hash,
            hashes: HashMap::new(),
            host_only: options.host_only,
            path: String::new(),
            numbers: false,
            refuses: options.sensitive == SensitiveMode::Refuse,
            file_names: options.file_names,
            sensitive: Sensitive::default(),
        }
    }
}

impl V2<'_, '_> {
    /// An integer: its tag and its `i32`, or, where `numbers` holds, the
    /// double of its value.
    fn integer(&mut self, x: i32) {
        if self.numbers {
            self.s.u8(DOUBLE);
            self.s.put(&double_bits(f64::from(x)).to_le_bytes());
        } else {
            self.s.u8(INTEGER);
            self.s.put(&x.to_le_bytes());
        }
    }

    fn declaration(&mut self, ty: &QualifiedName) -> [u8; 32] {
        let key = ty.to_string();
        if let Some(d) = self.hashes.get(&key) {
            return *d;
        }
        let d = match self.declared {
            Some(f) => f(ty),
            None => crate::identity::declaration_hash(ty, self.lookup),
        };
        self.hashes.insert(key, d.0);
        d.0
    }

    /// Runs `f` with `step` appended to the path, where the path is kept.
    fn at<R>(&mut self, step: &dyn std::fmt::Display, f: impl FnOnce(&mut Self) -> R) -> R {
        if self.host_only.is_empty() {
            return f(self);
        }
        let len = self.path.len();
        let step = step.to_string().replace('~', "~0").replace('/', "~1");
        self.path.push('/');
        self.path.push_str(&step);
        let out = f(self);
        self.path.truncate(len);
        out
    }

    /// A node of a value of `type_semi_structured()`, after the tag that a typed value
    /// of its kind takes: an integer and a double are two kinds, and the
    /// names of a map are written in code-point order whatever the host's.
    fn semi_structured<'a, A: Access<'a>>(&mut self, v: A) {
        match v.semi_structured() {
            Ok(SemiNode::Null) | Err(_) => self.s.u8(ABSENT),
            Ok(SemiNode::Logical(b)) => {
                self.s.u8(LOGICAL);
                self.s.u8(u8::from(b));
            }
            Ok(SemiNode::Integer(x)) => self.integer(x),
            Ok(SemiNode::Double(x)) => {
                self.s.u8(DOUBLE);
                self.s.put(&double_bits(x).to_le_bytes());
            }
            Ok(SemiNode::Character(c)) => {
                self.s.u8(CHARACTER);
                self.s.str(&c);
            }
            Ok(SemiNode::List(n)) => {
                self.s.u8(SEQUENCE);
                self.s.u64(n);
                for i in 0..n {
                    self.semi_structured(v.item(i));
                }
            }
            Ok(SemiNode::Map(mut entries)) => {
                entries.sort_by(|a, b| a.0.cmp(&b.0));
                self.s.u8(BTREE_MAP);
                self.s.u64(entries.len());
                for (k, x) in entries {
                    self.s.str(&k);
                    self.semi_structured(x);
                }
            }
        }
    }

    fn file(&mut self, x: &crate::file_value::OwnedFile) {
        let names = self.file_names;
        let contents = |s: &mut Stream, x: &crate::file_value::FileContents| {
            if names {
                s.str(&x.basename);
            }
            s.put(x.digest.bytes());
        };
        self.s.u8(FILE);
        self.s.u8(if names { FILE_NAMES } else { 0 });
        contents(&mut self.s, x.contents());
        self.s.u32(x.secondary_files().len());
        for (ending, x) in x.secondary_files() {
            self.s.str(ending);
            contents(&mut self.s, x);
        }
    }

    fn directory(&mut self, x: &crate::file_value::OwnedDirectory) {
        self.s.u8(DIRECTORY);
        self.s.u8(if self.file_names { FILE_NAMES } else { 0 });
        if self.file_names {
            self.s.str(x.basename());
        }
        self.s.put(x.digest().bytes());
    }

    /// A file or a directory. A function of its own, so that the frame of each level of a
    /// nested value holds none of it.
    #[inline(never)]
    fn files<'a, A: Access<'a>>(&mut self, ft: &FieldType, v: A) {
        let is_read = match ft {
            FieldType::File { .. } => v.file(ft).map(|x| self.file(&x)),
            _ => v.directory(ft).map(|x| self.directory(&x)),
        };
        if is_read.is_err() {
            self.s.u8(ABSENT);
        }
    }

    fn value<'a, A: Access<'a>>(&mut self, ft: &FieldType, v: A) {
        crate::progress::tick();
        if !self.sensitive.is_empty() {
            return;
        }
        if let FieldType::HostClass { .. } = ft.present() {
            let held = !v.is_absent() || self.host_only.contains(&self.path);
            return self.s.u8(if held { HOST } else { ABSENT });
        }
        match state_at(v, ft) {
            State::Absent => return self.s.u8(ABSENT),
            State::Missing => return self.s.u8(MISSING),
            State::Value => {}
        }
        let lookup = self.lookup;
        match ft {
            FieldType::Option { inner, .. } | FieldType::AllowMissing { inner, .. } => {
                self.value(inner, v)
            }
            FieldType::Logical => {
                self.s.u8(LOGICAL);
                self.s.u8(u8::from(v.logical().unwrap_or(false)));
            }
            FieldType::Integer(_) => self.integer(v.integer().unwrap_or(0) as i32),
            FieldType::Double(_) => {
                self.s.u8(DOUBLE);
                self.s
                    .put(&double_bits(v.double().unwrap_or(f64::NAN)).to_le_bytes());
            }
            FieldType::Character(_) => {
                self.s.u8(CHARACTER);
                let c = v.character().unwrap_or(Cow::Borrowed(""));
                self.s.str(&c);
            }
            FieldType::Raw => {
                self.s.u8(RAW);
                let b = v.bytes().unwrap_or(Cow::Borrowed(&[]));
                self.s.u64(b.len());
                self.s.put(&b);
            }
            FieldType::Date => {
                self.s.u8(DATE);
                self.s.put(&(v.date().unwrap_or(0) as i32).to_le_bytes());
            }
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
                self.s.u8(DATETIME);
                self.s.put(&v.datetime().unwrap_or(0).to_le_bytes());
            }
            FieldType::CivilDatetime => {
                self.s.u8(CIVIL_DATETIME);
                self.s.put(&v.civil_datetime().unwrap_or(0).to_le_bytes());
            }
            FieldType::Position => {
                self.s.u8(POSITION);
                self.s
                    .put(&(v.position().unwrap_or(0) as i32).to_le_bytes());
            }
            FieldType::Factor { .. } | FieldType::FactorOpen { .. } => {
                self.s.u8(RUN);
                let d = run_digest(ft, v, 0, self.threads);
                self.s.put(&d);
            }
            FieldType::Vec { element, .. } => {
                if matches!(element_tag(element), 1..=6 | 8 | 9) {
                    self.s.u8(RUN);
                    let d = vec_digest(element, v, self.threads);
                    return self.s.put(&d);
                }
                let n = v.vec(element).unwrap_or(0);
                self.s.u8(SEQUENCE);
                self.s.u64(n);
                for i in 0..n {
                    self.at(&i, |w| w.value(element, v.item(i)));
                }
            }
            FieldType::BtreeMap { value, .. } => {
                let mut entries: Vec<(Cow<'a, str>, A)> = Vec::new();
                v.each_entry(value, false, |_, e| {
                    if let Ok(e) = e {
                        entries.push(e);
                    }
                });
                entries.sort_by(|a, b| a.0.as_bytes().cmp(b.0.as_bytes()));
                self.s.u8(BTREE_MAP);
                self.s.u64(entries.len());
                for (k, x) in entries {
                    self.s.str(&k);
                    self.at(&k, |w| w.value(value, x));
                }
            }
            FieldType::IndexMap { value, .. } => {
                let mut entries: Vec<(Cow<'a, str>, A)> = Vec::new();
                v.each_entry(value, true, |_, e| {
                    if let Ok(e) = e {
                        entries.push(e);
                    }
                });
                self.s.u8(INDEX_MAP);
                self.s.u64(entries.len());
                for (i, (k, x)) in entries.into_iter().enumerate() {
                    self.s.str(&k);
                    self.at(&i, |w| w.at(&"value", |w| w.value(value, x)));
                }
            }
            FieldType::SemiStructured => {
                self.s.u8(SEMI_STRUCTURED);
                self.semi_structured(v);
            }
            FieldType::File { .. } | FieldType::Directory { .. } => self.files(ft, v),
            FieldType::HostClass { .. } => unreachable!("written above"),
            FieldType::Matrix { element, .. } | FieldType::Array { element, .. } => {
                self.s.u8(ARRAY);
                let d = dense_digest(element, v, self.threads);
                self.s.put(&d);
            }
            FieldType::MatrixOf { of } => {
                let fields = match lookup.find(of) {
                    Some(TypeDef::Struct(s)) => &s.fields[..],
                    _ => &[],
                };
                if self.refuses {
                    self.sensitive.add_field((of, None), fields);
                    if !self.sensitive.is_empty() {
                        return;
                    }
                }
                let element = fields.first().map(|f| f.ty.clone());
                self.s.u8(ARRAY);
                let d = dense_digest(&element.unwrap_or(FieldType::Logical), v, self.threads);
                self.s.put(&d);
            }
            FieldType::SparseMatrix { element, .. } => {
                self.s.u8(SPARSE);
                let d = sparse_digest(element, v, self.threads);
                self.s.put(&d);
            }
            FieldType::Table { columns, open, .. } => self.table(columns, *open, v, false),
            FieldType::TableOf { of } => match lookup.find(of) {
                Some(TypeDef::Struct(s)) => self.table(&s.fields, false, v, false),
                _ => self.s.u8(ABSENT),
            },
            FieldType::Named { name } => self.named_type(name, v),
            FieldType::Dyn { .. } | FieldType::Subtype { .. } => {
                match crate::access::concrete(v, ft, lookup) {
                    Some(Ok((ty, _))) => {
                        self.s.u8(CONCRETE);
                        self.s.str(&ty.to_string());
                        let d = self.declaration(&ty);
                        self.s.put(&d);
                        self.named_type(&ty, v);
                    }
                    _ => self.s.u8(ABSENT),
                }
            }
        }
    }

    /// A value of a named type.
    fn named_type<'a, A: Access<'a>>(&mut self, name: &QualifiedName, v: A) {
        let lookup = self.lookup;
        let Some(def) = lookup.find(name) else {
            return self.s.u8(ABSENT);
        };
        match def {
            TypeDef::Table(t) => self.table(&t.columns, t.open, v, true),
            TypeDef::Struct(s) => {
                self.s.u8(STRUCT);
                self.fields((name, None), &s.fields, v);
            }
            TypeDef::Enum(e) => {
                let variant = v.variant(name, e).unwrap_or_default();
                let position = e
                    .variants
                    .iter()
                    .position(|x| x.name.as_str() == variant)
                    .unwrap_or(0);
                self.s.u8(ENUM);
                self.s.u32(position);
                let held = e.variants.get(position);
                let held = held.and_then(|x| x.content(lookup).ok());
                let fields = held.map_or(&[][..], |h| h.fields);
                self.fields((name, Some(&variant)), fields, v);
            }
        }
    }

    /// The count of `fields`, those of the type and the variant `of`, then each field's
    /// value in declared order.
    fn fields<'a, A: Access<'a>>(
        &mut self,
        of: (&QualifiedName, Option<&str>),
        fields: &[FieldDef],
        v: A,
    ) {
        if self.refuses {
            self.sensitive.add_field(of, fields);
            if !self.sensitive.is_empty() {
                return;
            }
        }
        self.s.u32(fields.len());
        for (i, f) in fields.iter().enumerate() {
            let x = v.member_at(i, f.name.as_str());
            self.at(&f.name.as_str(), |w| match &f.default {
                Some(d) if crate::access::takes_default(x, f) => {
                    w.value(&f.ty, crate::ir::LiteralRef::new(d))
                }
                _ => w.value(&f.ty, x),
            });
        }
    }

    /// A table: its digest, then the stored types of its extra columns, for a
    /// value of a named table type their order and units, and its own rules.
    fn table<'a, A: Access<'a>, C: Column>(
        &mut self,
        columns: &[C],
        open: bool,
        v: A,
        named: bool,
    ) {
        self.s.u8(TABLE);
        let Ok(t) = v.table(columns, open) else {
            self.s.put(&[0; 32]);
            (0..4).for_each(|_| self.s.u32(0));
            return;
        };
        let meta = v.table_metadata(columns, &t).ok();
        if self.refuses
            && let Some(meta) = &meta
        {
            self.sensitive.add_columns(columns, &t, meta);
            if !self.sensitive.is_empty() {
                return;
            }
        }
        let d = table_digest(columns, &t, meta.as_deref(), v, self.threads);
        self.s.put(&d);
        let mut order: Vec<&str> = Vec::new();
        let mut units: Vec<(&str, &str)> = Vec::new();
        let mut types: Vec<(&str, crate::identity::Digest)> = Vec::new();
        let index = NameIndex::new(columns.len());
        for (i, (k, _)) in t.columns.iter().enumerate() {
            if declared_at(&index, columns, i, k).is_some() {
                continue;
            }
            order.push(k.as_ref());
            let Some(meta) = meta.as_deref() else {
                continue;
            };
            if let Some(u) = meta.facts(i).and_then(|f| f.unit.as_deref()) {
                units.push((k.as_ref(), u));
            }
            if let Some(ty) = meta.stored_type(i) {
                types.push((k.as_ref(), crate::identity::type_digest(ty)));
            }
        }
        types.sort_by(|a, b| a.0.as_bytes().cmp(b.0.as_bytes()));
        units.sort_by(|a, b| a.0.as_bytes().cmp(b.0.as_bytes()));
        if !named {
            order.clear();
            units.clear();
        }
        self.s.u32(types.len());
        for (k, ty) in &types {
            self.s.str(k);
            self.s.put(ty.bytes());
        }
        self.s.u32(order.len());
        for k in &order {
            self.s.str(k);
        }
        self.s.u32(units.len());
        for (k, u) in &units {
            self.s.str(k);
            self.s.str(u);
        }
        let rules = meta.as_deref().map_or(&[][..], |m| m.rules());
        self.s.u32(rules.len());
        for r in rules {
            self.s.put(crate::identity::rule_digest(r).bytes());
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::access::JsonOf;
    use crate::tree::{Tree, TreeRef};

    #[test]
    fn a_table_is_hashed_in_time_linear_in_its_columns() {
        crate::wide::assert_linear(|columns, x| {
            let t = x.table(columns, false).unwrap();
            let meta = x.table_metadata(columns, &t).unwrap();
            table_digest(columns, &t, Some(&meta), x, 1);
        });
        // The walk of a value, which looks for sensitive columns and for the columns that
        // no declaration holds.
        crate::wide::assert_linear(|columns, x| {
            let mut w = V2::new(&crate::rules::NoLookup, &HashOptions::default());
            w.table(columns, false, x, true);
            assert!(w.sensitive.is_empty());
        });
    }

    fn tree(text: &str) -> Tree {
        serde_json::from_str(text).unwrap()
    }

    fn double() -> FieldType {
        serde_json::from_str(r#"{"kind": "double", "allow_missing": true}"#).unwrap()
    }

    /// The digest of a run of doubles from the definition of `R8C2`.
    fn by_definition(cells: &[Option<f64>]) -> [u8; 32] {
        let mut h = Sha256::new();
        h.update(b"R8C2");
        h.update([3]);
        h.update((cells.len() as u64).to_le_bytes());
        for block in cells.chunks(BLOCK_CELLS) {
            let mut b = vec![0u8; block.len().div_ceil(8)];
            for (k, x) in block.iter().enumerate() {
                if x.is_some() {
                    b[k / 8] |= 1 << (k % 8);
                }
            }
            for x in block {
                b.extend_from_slice(&x.map_or(0, double_bits).to_le_bytes());
            }
            h.update(Sha256::digest(&b));
        }
        h.finalize().into()
    }

    #[test]
    fn a_run_is_digested_in_blocks_of_65536_cells() {
        let n = BLOCK_CELLS + 3;
        let cells: Vec<Option<f64>> = (0..n)
            .map(|i| (i % 1000 != 7).then_some(i as f64 * 0.5 - 1.0))
            .collect();
        let t = tree(&serde_json::to_string(&cells).unwrap());
        let v = JsonOf::of(TreeRef::new(&t));
        assert!(v.f64_slice().is_some(), "a run read by a worker");
        assert_eq!(run_digest(&double(), v, n, 1), by_definition(&cells));
        // The same run read on the calling thread.
        let texts: Vec<Option<String>> = cells
            .iter()
            .map(|x| x.map(crate::emit::number_text))
            .collect();
        let text = serde_json::to_string(&texts).unwrap().replace('"', "");
        let t = tree(&text);
        assert_eq!(
            run_digest(&double(), JsonOf::of(TreeRef::new(&t)), n, 1),
            by_definition(&cells)
        );
        // An empty run has no block.
        let t = tree("[]");
        assert_eq!(
            run_digest(&double(), JsonOf::of(TreeRef::new(&t)), 0, 1),
            by_definition(&[])
        );
    }

    #[test]
    fn the_threads_of_a_call_give_the_digests_of_one_thread() {
        let n = 3 * BLOCK_CELLS + 11;
        let columns: Vec<Tree> = (0..6)
            .map(|c| {
                let cells: Vec<Option<f64>> = (0..n)
                    .map(|i| ((i + c) % 97 != 0).then_some((i * (c + 1)) as f64 / 7.0))
                    .collect();
                tree(&serde_json::to_string(&cells).unwrap())
            })
            .collect();
        let texts = tree(r#"["a", null, "b"]"#);
        let character: FieldType =
            serde_json::from_str(r#"{"kind": "character", "allow_missing": true}"#).unwrap();
        let mut runs: Vec<_> = columns
            .iter()
            .map(|t| Run::of(&double(), JsonOf::of(TreeRef::new(t)), n))
            .collect();
        runs.push(Run::of(&character, JsonOf::of(TreeRef::new(&texts)), 3));
        assert!(
            runs.iter()
                .filter(|r| matches!(r.cells, Cells::Slice(_)))
                .count()
                == 6
        );
        let one = digest_runs(&runs, 1);
        assert_eq!(digest_runs(&runs, 4), one);
        assert_eq!(digest_runs(&runs, 64), one);
    }
}
