//! The write of a `.r8d` file: the buffers, written as the walk of the value
//! by its type meets them, and the footer, whose description the walk writes
//! in memory ([`write`]).

use std::borrow::Cow;
use std::collections::{BTreeMap, HashMap, HashSet};
use std::io::Write;
use std::path::Path;

use super::{
    ABSENT, Buffer, Form, HEAD, MISSING, NA_REAL, Nest, PRESENT, R8dError, STAGE, Step, TRAILER,
    column_place, decode_footer, encode_footer, is_scalar, place_of, pointer,
};
use crate::access::{
    Access, Dimnames, Form as HostForm, HostZone, MISSING_CODE, State, Storage, Unnamed,
    column_type, state_at,
};
use crate::file::{Replacement, WriteError, page_stem, table_format};
use crate::ir::{Column as ColumnDecl, FieldDef, FieldType, TypeDef};
use crate::memory::{MemoryRefusal, hash_bytes, try_push, try_room, try_vec, try_with_capacity};
use crate::metadata::{ColumnKind, TableMetadata};
use crate::name::QualifiedName;
use crate::name_index::{NameIndex, declared_at};
use crate::record::{Crc32c, FORMAT, W};
use crate::rules::TypeLookup;
use crate::validate::MAX_NESTING;

/// A writer of the buffers of a `.r8d` file: the head at [`Writer::new`],
/// each buffer from [`Writer::begin`] to [`Writer::end`], then the footer and
/// the trailer at [`Writer::finish`]. The stage holds the bytes of short
/// buffers together, so that the vectors of many small values reach the sink
/// in writes of a full stage and not in one system call each.
pub struct Writer<S: Write> {
    sink: S,
    stage: Vec<u8>,
    /// The bytes of the stage that the lengths and the checksums count.
    counted: usize,
    buffers: Vec<(u64, u32)>,
    open: Option<(u64, Crc32c)>,
}

impl<S: Write> Writer<S> {
    /// A writer that writes the head to `sink`.
    pub fn new(mut sink: S) -> Result<Writer<S>, R8dError> {
        let mut head = Vec::with_capacity(HEAD as usize);
        head.extend_from_slice(&super::MAGIC);
        head.extend_from_slice(&super::LAYOUT.to_le_bytes());
        head.extend_from_slice(&FORMAT.to_le_bytes());
        sink.write_all(&head)?;
        Ok(Writer {
            sink,
            stage: Vec::with_capacity(STAGE),
            counted: 0,
            buffers: Vec::new(),
            open: None,
        })
    }

    /// A writer of buffers alone, without the head: the buffer of a
    /// column that a descriptor's read makes from a host's vector
    /// ([`super::Descriptor::buffer`]), or the check of a column's cells at a
    /// descriptor's write.
    pub(super) fn bare(sink: S) -> Writer<S> {
        Writer {
            sink,
            stage: Vec::with_capacity(STAGE),
            counted: 0,
            buffers: Vec::new(),
            open: None,
        }
    }

    /// The sink and each buffer's length and CRC-32C, after the buffers
    /// written.
    pub(super) fn into_parts(mut self) -> Result<(S, Vec<(u64, u32)>), R8dError> {
        debug_assert!(self.open.is_none(), "a buffer is open");
        self.flush()?;
        Ok((self.sink, self.buffers))
    }

    /// Begins the next buffer.
    pub fn begin(&mut self) {
        debug_assert!(self.open.is_none(), "a buffer is open");
        self.open = Some((0, Crc32c::new()));
    }

    /// Ends the buffer begun, whose last bytes may stay in the stage.
    pub fn end(&mut self) -> Result<(), R8dError> {
        self.count();
        let (len, crc) = self.open.take().expect("a buffer is open");
        self.buffers.push((len, crc.finish()));
        Ok(())
    }

    /// Adds the staged bytes of the open buffer to its length and checksum.
    fn count(&mut self) {
        let bytes = &self.stage[self.counted..];
        if !bytes.is_empty() {
            let (len, crc) = self.open.as_mut().expect("a buffer is open");
            crc.update(bytes);
            *len += bytes.len() as u64;
            self.counted = self.stage.len();
        }
    }

    /// Writes the staged bytes.
    fn flush(&mut self) -> Result<(), R8dError> {
        self.count();
        if !self.stage.is_empty() {
            self.sink.write_all(&self.stage)?;
            self.stage.clear();
            self.counted = 0;
        }
        Ok(())
    }

    /// Stages `bytes`, writing the stage once it is full.
    fn put(&mut self, bytes: &[u8]) -> Result<(), R8dError> {
        if self.stage.len() + bytes.len() > STAGE {
            self.flush()?;
        }
        if bytes.len() > STAGE {
            let (len, crc) = self.open.as_mut().expect("a buffer is open");
            crc.update(bytes);
            *len += bytes.len() as u64;
            self.sink.write_all(bytes)?;
            return Ok(());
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

    /// Appends the bytes of a raw vector.
    pub fn bytes(&mut self, xs: &[u8]) -> Result<(), R8dError> {
        self.cells(xs)
    }

    /// Appends a text: its length and its bytes, as a prefix's zone and each
    /// entry of a dictionary or of a buffer of names.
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

    /// Writes the footer of the value of `type_name`, its declarations, and
    /// its description, and the trailer, after checking the footer against
    /// the buffers written as a read checks it, and returns the sink.
    pub fn finish(
        mut self,
        type_name: &QualifiedName,
        declarations: &[(QualifiedName, TypeDef)],
        description: &[u8],
    ) -> Result<S, R8dError> {
        debug_assert!(self.open.is_none(), "a buffer is open");
        let bytes = encode_footer(type_name, declarations, &self.buffers, description);
        let at = HEAD + self.buffers.iter().map(|&(len, _)| len).sum::<u64>();
        decode_footer(&bytes, at)?;
        self.flush()?;
        self.sink.write_all(&bytes)?;
        let mut trailer = Vec::with_capacity(TRAILER as usize);
        trailer.extend_from_slice(&(bytes.len() as u64).to_le_bytes());
        trailer.extend_from_slice(&crate::record::crc32c(&bytes).to_le_bytes());
        trailer.extend_from_slice(&super::MAGIC);
        self.sink.write_all(&trailer)?;
        self.sink.flush()?;
        Ok(self.sink)
    }
}

/// A cell of a fixed width whose every bit pattern is a value of its type, so
/// that the file's little-endian bytes are its memory on a little-endian
/// target.
pub(super) trait Plain: Copy {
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

pub(super) fn value_error(code: &'static str, why: impl Into<String>) -> R8dError {
    R8dError::Value(code, why.into())
}

/// A problem of the host form of the value at `place`, under the host's
/// code.
pub(super) fn host_form_error(place: &str, e: HostForm) -> R8dError {
    value_error(
        e.code,
        format!("{place} cannot be written: {}", e.message()),
    )
}

/// Writes the value `v` of the named type `q`, a struct, an enum, or a
/// table, whose declaration `lookup` gives, as a `.r8d` file to `sink`, and
/// returns the sink. The walk of the value by its type writes each vector's
/// cells as a buffer and the rest of the value as the description. A vector
/// whose host form is not of its type's kind, a civil date-time that is `NaN`
/// (`nan_value`) or not a whole number of microseconds within the range of a
/// date-time (`invalid_civil_datetime`), a text that holds NUL, a factor of
/// a label that its type does not declare (`levels_undeclared`), a map of
/// date-times in two zones (`zones_differ`), each under the validator's code,
/// a date-time in a zone that the bundled IANA database does not name
/// (`zone_unknown`), and a value that nests deeper than [`MAX_NESTING`]
/// (`too_deep`) are
/// refused; a value that holds a value in a host-only field is refused with
/// every such field (`r8d_host_only`).
pub fn write<'a, A: Access<'a>, S: Write>(
    sink: S,
    v: A,
    q: &QualifiedName,
    lookup: &dyn TypeLookup,
) -> Result<S, R8dError> {
    write_in(sink, v, q, lookup, None)
}

/// [`write()`], with the path of each file and each directory inside `folder` relative to
/// it. `folder` is the absolute path of the folder of the `.r8d` file, so that a copy of
/// that folder finds the files that it holds ([`super::Reader::set_folder()`]).
pub fn write_beside<'a, A: Access<'a>, S: Write>(
    sink: S,
    v: A,
    q: &QualifiedName,
    lookup: &dyn TypeLookup,
    folder: &Path,
) -> Result<S, R8dError> {
    write_in(sink, v, q, lookup, Some(folder))
}

fn write_in<'a, A: Access<'a>, S: Write>(
    sink: S,
    v: A,
    q: &QualifiedName,
    lookup: &dyn TypeLookup,
    folder: Option<&Path>,
) -> Result<S, R8dError> {
    if lookup.find(q).is_none() {
        return Err(super::undeclared(q));
    }
    let mut d = Describe {
        lookup,
        w: Writer::new(sink)?,
        desc: W(Vec::new()),
        marks: Vec::new(),
        concrete: BTreeMap::new(),
        structs: HashMap::new(),
        numbers: HashSet::new(),
        number: None,
        host_only: Vec::new(),
        path: Vec::new(),
        folder,
        depth: 0,
    };
    d.nest(|d| d.named_type(q, v))?;
    if !d.host_only.is_empty() {
        return Err(R8dError::HostOnly(d.host_only));
    }
    let mut roots = vec![q.clone()];
    roots.extend(d.concrete.into_values());
    let declarations = crate::canonical::declaration_types_of(&roots, lookup);
    // Each concrete type's position among the declarations, in place.
    let mut description = Vec::with_capacity(d.desc.0.len() + 2 * d.marks.len());
    let mut from = 0;
    for (at, ty) in &d.marks {
        description.extend_from_slice(&d.desc.0[from..*at]);
        let k = declarations
            .iter()
            .position(|(q, _)| q == ty)
            .expect("the declarations hold every concrete type");
        let mut w = W(Vec::with_capacity(4));
        w.len(k);
        description.extend_from_slice(&w.0);
        from = *at;
    }
    description.extend_from_slice(&d.desc.0[from..]);
    // The ancestors of each struct of a value, in the declarations' order.
    let mut w = W(description);
    for (q, _) in &declarations {
        match d.structs.get(q) {
            Some(Some(a)) => w.seq(a, W::qn),
            Some(None) => w.seq(&lookup.ancestors(q), W::qn),
            None => {}
        }
    }
    let description = w.0;
    d.w.finish(q, &declarations, &description)
}

/// Writes the value `v` of the named type `q` as a `.r8d` file at `path`, as
/// [`write()`] writes it, and gives the file's size in bytes: to a new file in
/// the directory of `path`, which then takes its place
/// ([`crate::file::Replacement`]). A file at `path` is refused without
/// `overwrite` ([`R8dError::Exists`]), and replaced with it. A path that ends in
/// the extension of a table file, `.csv`, `.tsv`, or `.parquet`, also before `.gz`,
/// is refused ([`R8dError::TableFile`]), and so is one that ends in `.html`
/// ([`R8dError::Page`]); any other is written. A write that the
/// file system refuses, at the path, at the bytes, or at the place, is
/// [`R8dError::NotWritten`], the code `file_not_written` of every writer. A
/// write that fails, or that a host ends by unwinding ([`crate::progress`]),
/// removes the new file and leaves `path` as it was.
pub fn write_file<'a, A: Access<'a>>(
    path: &Path,
    v: A,
    q: &QualifiedName,
    lookup: &dyn TypeLookup,
    overwrite: bool,
) -> Result<u64, R8dError> {
    place(path, v, q, lookup, overwrite, None)
}

/// [`write_file()`], with the path of each file and each directory inside the folder of
/// `path` relative to that folder ([`write_beside()`]).
pub fn write_file_beside<'a, A: Access<'a>>(
    path: &Path,
    v: A,
    q: &QualifiedName,
    lookup: &dyn TypeLookup,
    overwrite: bool,
) -> Result<u64, R8dError> {
    let whole = std::path::absolute(path).map_err(|e| R8dError::NotWritten(e.to_string()))?;
    place(path, v, q, lookup, overwrite, whole.parent())
}

fn place<'a, A: Access<'a>>(
    path: &Path,
    v: A,
    q: &QualifiedName,
    lookup: &dyn TypeLookup,
    overwrite: bool,
    folder: Option<&Path>,
) -> Result<u64, R8dError> {
    if table_format(&path.to_string_lossy()).is_some() {
        let is_table = matches!(lookup.find(q), Some(TypeDef::Table(_)));
        return Err(R8dError::TableFile(is_table));
    }
    if page_stem(&path.to_string_lossy()).is_some() {
        return Err(R8dError::Page);
    }
    let (file, new) = Replacement::open(path, overwrite)?;
    let written = write_in(file, v, q, lookup, folder).map_err(|e| match e {
        R8dError::Io(why) => R8dError::NotWritten(why),
        e => e,
    })?;
    drop(written);
    Ok(new.place()?)
}

impl From<WriteError> for R8dError {
    fn from(e: WriteError) -> Self {
        match e {
            WriteError::Exists(_) => R8dError::Exists,
            WriteError::NotFile(_) => R8dError::NotWritten(crate::file::NOT_A_FILE.to_string()),
            WriteError::Io(_, why) => R8dError::NotWritten(why),
        }
    }
}

/// Whether a node of `ft` counts a level of nesting, as the validator counts
/// it ([`crate::validate`]): a `vec()`, a map, and a value of a named type.
pub(super) fn nests(ft: &FieldType) -> bool {
    matches!(
        ft,
        FieldType::Vec { .. }
            | FieldType::BtreeMap { .. }
            | FieldType::IndexMap { .. }
            | FieldType::Named { .. }
            | FieldType::Dyn { .. }
            | FieldType::Subtype { .. }
    )
}

/// The walk of a value that writes its description and its buffers.
struct Describe<'l, S: Write> {
    lookup: &'l dyn TypeLookup,
    w: Writer<S>,
    /// The description, without the positions of concrete types.
    desc: W,
    /// The offset in the description of each concrete type's position, and
    /// the type.
    marks: Vec<(usize, QualifiedName)>,
    /// The concrete types met, by their qualified names.
    concrete: BTreeMap<String, QualifiedName>,
    /// The structs of which the value holds a value, each with the ancestors
    /// that its values hold; `None` where no value of it holds them, and the
    /// lookup gives them.
    structs: HashMap<QualifiedName, Option<Vec<QualifiedName>>>,
    /// The numbers of the declarations whose ancestors `structs` holds.
    numbers: HashSet<usize>,
    /// The number of the struct value before, which a vector of one type
    /// repeats for each of its values, so that they take no lookup in
    /// `numbers`.
    number: Option<usize>,
    /// The JSON Pointer of each host-only field that holds a value.
    host_only: Vec<String>,
    path: Vec<Step<'l>>,
    /// The folder of the `.r8d` file, from which a path inside it is written.
    folder: Option<&'l Path>,
    depth: u32,
}

impl<S: Write> Nest for Describe<'_, S> {
    fn depth(&mut self) -> &mut u32 {
        &mut self.depth
    }

    fn too_deep(&self) -> R8dError {
        value_error(
            "too_deep",
            format!("{} nests deeper than {MAX_NESTING} levels", self.place()),
        )
    }
}

impl<'l, S: Write> Describe<'l, S> {
    fn place(&self) -> String {
        place_of(&self.path)
    }

    /// A file or a directory. A function of its own, so that the frame of each level of a
    /// nested value holds none of it.
    #[inline(never)]
    fn files<'a, A: Access<'a>>(&mut self, ft: &FieldType, v: A) -> Result<(), R8dError> {
        if let FieldType::File { .. } = ft {
            let x = v.file(ft).map_err(|f| self.refused(&f))?;
            super::files::w_file(&mut self.desc, &x, self.folder);
        } else {
            let x = v.directory(ft).map_err(|f| self.refused(&f))?;
            super::files::w_directory(&mut self.desc, &x, self.folder);
        }
        Ok(())
    }

    /// The refusal of a value of another form than its type's.
    fn refused(&self, f: &HostForm) -> R8dError {
        value_error(f.code, format!("{}: {}", self.place(), f.message()))
    }

    fn host(&self, e: HostForm) -> R8dError {
        host_form_error(&self.place(), e)
    }

    /// Runs `f` at the value one step below.
    fn at<T>(
        &mut self,
        step: Step<'l>,
        f: impl FnOnce(&mut Self) -> Result<T, R8dError>,
    ) -> Result<T, R8dError> {
        self.path.push(step);
        let out = f(self);
        self.path.pop();
        out
    }

    fn node<'a, A: Access<'a>>(&mut self, ft: &'l FieldType, v: A) -> Result<(), R8dError> {
        crate::progress::tick();
        if nests(ft) {
            self.nest(|d| d.node_of(ft, v))
        } else {
            self.node_of(ft, v)
        }
    }

    /// The node of an item of a list or a map: a node of no bytes, such as
    /// that of a struct without fields, is the byte 0, so that a count of
    /// items is at most the number of bytes that follow it.
    fn item<'a, A: Access<'a>>(&mut self, ft: &'l FieldType, v: A) -> Result<(), R8dError> {
        let start = self.desc.0.len();
        self.node(ft, v)?;
        if self.desc.0.len() == start {
            self.desc.u8(0);
        }
        Ok(())
    }

    fn node_of<'a, A: Access<'a>>(&mut self, ft: &'l FieldType, v: A) -> Result<(), R8dError> {
        match ft {
            // The byte states whether a value stands here. A factor's missing values are
            // among its codes.
            FieldType::AllowMissing { inner } if inner.is_scalar() => match state_at(v, ft) {
                State::Value => {
                    self.desc.u8(PRESENT);
                    self.node(inner, v)
                }
                _ => {
                    self.desc.u8(MISSING);
                    Ok(())
                }
            },
            FieldType::Option { inner } => {
                if v.is_absent_of(inner) {
                    self.desc.u8(ABSENT);
                    return Ok(());
                }
                if inner.is_missing_whole() {
                    return self.node_of(inner, v);
                }
                if matches!(**inner, FieldType::HostClass { .. }) {
                    self.host_only.push(pointer(&self.path));
                    self.desc.u8(ABSENT);
                    return Ok(());
                }
                self.desc.u8(PRESENT);
                self.node(inner, v)
            }
            FieldType::HostClass { .. } => {
                if !v.is_absent() {
                    self.host_only.push(pointer(&self.path));
                }
                Ok(())
            }
            _ if v.is_absent() => Err(value_error(
                "r8d_value",
                format!(
                    "{} is absent, and its type admits no absent value",
                    self.place()
                ),
            )),
            FieldType::AllowMissing { inner } => self.node_of(inner, v),
            FieldType::File { .. } | FieldType::Directory { .. } => self.files(ft, v),
            _ if is_scalar(ft) => self.scalar(ft, v),
            FieldType::Raw => {
                let b = v.bytes().map_err(|e| self.host(e))?;
                self.desc.len(b.len());
                self.w.begin();
                self.w.bytes(&b)?;
                self.w.end()
            }
            FieldType::Factor { .. } | FieldType::FactorOpen { .. } => {
                let (levels, ordered) = ft.factor_parts().expect("a factor type");
                let n = v
                    .factor(levels, ordered)
                    .map_err(|e| self.host(e))?
                    .codes
                    .len();
                self.desc.len(n);
                let place = self.place();
                self.w.begin();
                write_cells(
                    &mut self.w,
                    &place,
                    ft,
                    Form::of(ColumnKind::Factor { ordered }),
                    v,
                    n,
                    None,
                )?;
                self.w.end()
            }
            FieldType::Vec { element, .. } => {
                let n = v.vec(element).map_err(|e| self.host(e))?;
                self.desc.len(n);
                if is_scalar(element) {
                    return self.vector(element, v, n);
                }
                for i in 0..n {
                    self.at(Step::Index(i), |d| d.item(element, v.item(i)))?;
                }
                Ok(())
            }
            FieldType::BtreeMap { value, .. } => self.map(value, false, v),
            FieldType::IndexMap { value, .. } => self.map(value, true, v),
            // The literal codec, restricted to the seven kinds.
            FieldType::SemiStructured => {
                let l =
                    crate::semi_structured::literal(v, MAX_NESTING - self.depth).map_err(|e| {
                        let code = match &e.reason {
                            crate::ir::literal::Reason::Form(f) => f.code,
                            crate::ir::literal::Reason::TooDeep => "too_deep",
                            _ => "r8d_value",
                        };
                        let at = format!("{}{}", pointer(&self.path), e.pointer());
                        let place = if at.is_empty() {
                            "the value".to_string()
                        } else {
                            format!("the value at `{at}`")
                        };
                        value_error(code, format!("{place} cannot be written: {e}"))
                    })?;
                crate::record::w_literal(&mut self.desc, &l);
                Ok(())
            }
            FieldType::Matrix { element, .. } => self.dense(element, v, Some(2)),
            FieldType::Array { element, .. } => self.dense(element, v, None),
            FieldType::MatrixOf { of } => {
                let element = match self.lookup.find(of) {
                    Some(TypeDef::Struct(s)) => s.fields.first().map(|f| &f.ty),
                    _ => None,
                };
                match element {
                    Some(e) => self.dense(e, v, Some(2)),
                    None => Err(value_error(
                        "r8d_value",
                        format!(
                            "{} is a matrix of `{of}`, which is not a struct of fields",
                            self.place()
                        ),
                    )),
                }
            }
            FieldType::SparseMatrix { element, .. } => self.sparse(element, v),
            FieldType::Table { columns, open, .. } => self.table(columns, *open, v),
            FieldType::TableOf { of } => match self.lookup.find(of) {
                Some(TypeDef::Struct(s)) => self.table(&s.fields, false, v),
                _ => Err(value_error(
                    "r8d_value",
                    format!(
                        "{} is a table of `{of}`, which is not a struct",
                        self.place()
                    ),
                )),
            },
            FieldType::Named { name } => self.named_type(name, v),
            FieldType::Dyn { .. } | FieldType::Subtype { .. } => {
                let q = match crate::access::concrete(v, ft, self.lookup) {
                    Some(Ok((q, _))) => q,
                    Some(Err(Unnamed::Unknown(m))) => {
                        return Err(value_error(
                            "r8d_value",
                            format!("{} names no type that is declared: {m}", self.place()),
                        ));
                    }
                    Some(Err(Unnamed::NotValue(what))) => {
                        return Err(value_error(
                            "r8d_value",
                            format!("{} is {what}, not a value of an R8 type", self.place()),
                        ));
                    }
                    None => unreachable!("a field type of a concrete type"),
                };
                if self.lookup.find(&q).is_none() {
                    return Err(value_error(
                        "r8d_value",
                        format!(
                            "{} is a value of `{q}`, which is not declared",
                            self.place()
                        ),
                    ));
                }
                self.concrete
                    .entry(q.to_string())
                    .or_insert_with(|| q.clone());
                self.marks.push((self.desc.0.len(), q.clone()));
                self.named_type(&q, v)
            }
            FieldType::Logical
            | FieldType::Integer(_)
            | FieldType::Position
            | FieldType::Double(_)
            | FieldType::Character(_)
            | FieldType::Date
            | FieldType::Posixct { .. }
            | FieldType::PosixctOpen { .. }
            | FieldType::CivilDatetime => unreachable!("a scalar, written above"),
        }
    }

    /// A value of the named type `q`: a table's node, a struct's fields, or
    /// an enum value's variant and fields.
    fn named_type<'a, A: Access<'a>>(&mut self, q: &QualifiedName, v: A) -> Result<(), R8dError> {
        let lookup = self.lookup;
        let Some(def) = lookup.find(q) else {
            return Err(super::undeclared(q));
        };
        match def {
            TypeDef::Table(t) => self.table(&t.columns, t.open, v),
            TypeDef::Struct(s) => {
                self.ancestors(q, v)?;
                self.fields(&s.fields, v)
            }
            TypeDef::Enum(e) => {
                let variant = v.variant(q, e).map_err(|e| self.host(e))?;
                let Some(k) = e.variants.iter().position(|x| x.name.as_str() == variant) else {
                    return Err(value_error(
                        "r8d_value",
                        format!(
                            "{} is of the variant `{variant}`, which `{q}` does not declare",
                            self.place()
                        ),
                    ));
                };
                self.desc.len(k);
                match e.variants[k].content(lookup) {
                    Ok(held) => self.fields(held.fields, v),
                    Err(of) => Err(value_error(
                        "r8d_value",
                        format!(
                            "the variant `{variant}` of `{q}` holds `{of}`, which is not a struct"
                        ),
                    )),
                }
            }
        }
    }

    /// Takes the ancestors of the struct `q` from its value `v`, which holds
    /// them as they were when it was made. Two values of `q` with other
    /// ancestors are refused, since a file holds one declaration of each type.
    fn ancestors<'a, A: Access<'a>>(&mut self, q: &QualifiedName, v: A) -> Result<(), R8dError> {
        let Some(number) = v.declaration_number() else {
            if !self.structs.contains_key(q) {
                self.structs.insert(q.clone(), None);
            }
            return Ok(());
        };
        if self.number.replace(number) == Some(number) || !self.numbers.insert(number) {
            return Ok(());
        }
        let names = v.ancestors().unwrap_or_default();
        let names = names.iter().map(|a| QualifiedName::parse(a));
        let names = names
            .collect::<Result<Vec<_>, _>>()
            .map_err(|_| R8dError::unread_declaration(Some(q)))?;
        match self.structs.insert(q.clone(), Some(names.clone())) {
            Some(Some(other)) if other != names => Err(R8dError::two_ancestries(q, &other, &names)),
            _ => Ok(()),
        }
    }

    /// Each field's node in declared order; an absent field of a default
    /// takes its default.
    fn fields<'a, A: Access<'a>>(&mut self, fields: &'l [FieldDef], v: A) -> Result<(), R8dError> {
        for (i, f) in fields.iter().enumerate() {
            let x = v.member_at(i, f.name.as_str());
            self.at(Step::Name(f.name.as_str()), |d| match &f.default {
                Some(def) if crate::access::takes_default(x, f) => {
                    d.node(&f.ty, crate::ir::LiteralRef::new(def))
                }
                _ => d.node(&f.ty, x),
            })?;
        }
        Ok(())
    }

    /// A value of a scalar type: a date's or a date-time's form, an open
    /// date-time's zone, and the cell.
    fn scalar<'a, A: Access<'a>>(&mut self, ft: &FieldType, v: A) -> Result<(), R8dError> {
        let one = |s: Option<&'a [f64]>| s.filter(|s| s.len() == 1).map(|s| s[0]);
        match ft {
            FieldType::Logical => {
                let b = v.logical().map_err(|e| self.host(e))?;
                self.desc.u8(u8::from(b));
            }
            FieldType::Integer(_) => {
                let x = v.integer().map_err(|e| self.host(e))?;
                let x = i32::try_from(x)
                    .ok()
                    .filter(|&x| x != MISSING_CODE)
                    .ok_or_else(|| {
                        value_error(
                            "r8d_value",
                            format!("{} holds {x}, beyond the range of an `i32`", self.place()),
                        )
                    })?;
                self.desc.0.extend_from_slice(&x.to_le_bytes());
            }
            FieldType::Position => {
                let p = v.position().map_err(|e| self.host(e))?;
                let p = i32::try_from(p).map_err(|_| {
                    value_error(
                        "r8d_value",
                        format!(
                            "{} holds a position beyond the range of an `i32`",
                            self.place()
                        ),
                    )
                })?;
                self.desc.0.extend_from_slice(&p.to_le_bytes());
            }
            FieldType::Double(_) => {
                let x = match one(v.f64_slice()) {
                    Some(x) => x,
                    None => v.double().map_err(|e| self.host(e))?,
                };
                self.desc.0.extend_from_slice(&x.to_bits().to_le_bytes());
            }
            FieldType::Character(_) => {
                let s = v.character().map_err(|e| self.host(e))?;
                if s.contains('\0') {
                    return Err(value_error(
                        "r8d_value",
                        format!("{} holds a string with the character NUL", self.place()),
                    ));
                }
                self.desc.str(&s);
            }
            FieldType::Date => {
                let integers = v.storage() == Some(Storage::Integers);
                let form = Form {
                    kind: ColumnKind::Date,
                    integers,
                    zone_unstated: false,
                };
                self.desc.u8(form.byte());
                if integers {
                    let d = v.date().map_err(|e| self.host(e))?;
                    self.int32(d)?;
                } else {
                    let x = match one(v.f64_slice()) {
                        Some(x) => x,
                        None => v.date().map_err(|e| self.host(e))? as f64,
                    };
                    self.desc.0.extend_from_slice(&x.to_bits().to_le_bytes());
                }
            }
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
                let zone = v.datetime_zone();
                let integers = v.storage() == Some(Storage::Integers);
                let form = Form {
                    kind: ColumnKind::DateTime,
                    integers,
                    zone_unstated: zone.as_ref().is_none_or(|z| z.name().is_none())
                        && v.is_datetime_zone_unstated(),
                };
                self.desc.u8(form.byte());
                if matches!(ft, FieldType::PosixctOpen { .. }) {
                    known_zone(&self.place(), zone.as_ref())?;
                    self.desc
                        .str(zone.as_ref().and_then(HostZone::name).unwrap_or(""));
                } else {
                    check_zone(&self.place(), ft, zone.as_ref())?;
                }
                if integers {
                    let m = v.datetime().map_err(|e| self.host(e))?;
                    self.int32(m.div_euclid(1_000_000))?;
                } else {
                    let x = match one(v.f64_slice()) {
                        Some(x) => x,
                        None => v.datetime().map_err(|e| self.host(e))? as f64 / 1e6,
                    };
                    self.desc.0.extend_from_slice(&x.to_bits().to_le_bytes());
                }
            }
            FieldType::CivilDatetime => {
                let m = match one(v.f64_slice()) {
                    Some(x) => {
                        civil_micros(x).ok_or_else(|| civil_error(&self.place(), None, x))?
                    }
                    None => {
                        let m = v.civil_datetime().map_err(|e| self.host(e))?;
                        if m.abs() > crate::access::POSIXCT_MICROS {
                            return Err(civil_error(&self.place(), None, m as f64));
                        }
                        m
                    }
                };
                self.desc.0.extend_from_slice(&m.to_le_bytes());
            }
            _ => unreachable!("a scalar type"),
        }
        Ok(())
    }

    /// Writes `x` as the `i32` cell of a scalar.
    fn int32(&mut self, x: i64) -> Result<(), R8dError> {
        let x = i32::try_from(x)
            .ok()
            .filter(|&x| x != MISSING_CODE)
            .ok_or_else(|| {
                value_error(
                    "r8d_value",
                    format!("{} holds {x}, beyond the range of an `i32`", self.place()),
                )
            })?;
        self.desc.0.extend_from_slice(&x.to_le_bytes());
        Ok(())
    }

    /// The form of the vector `v` of a scalar `element` type outside a table.
    fn form<'a, A: Access<'a>>(element: &FieldType, v: A) -> (Form, Option<HostZone<'a>>) {
        let kind = super::kind_of(element).expect("a scalar type");
        let zone = v.datetime_zone();
        let form = Form {
            kind,
            integers: Form::states_form(kind) && v.storage() == Some(Storage::Integers),
            zone_unstated: kind == ColumnKind::DateTime
                && zone.as_ref().is_none_or(|z| z.name().is_none())
                && v.is_datetime_zone_unstated(),
        };
        (form, zone)
    }

    /// A vector of `n` cells of the scalar type `element`, read through the
    /// sequence `v`: the form of a date or a date-time, and the buffer.
    fn vector<'a, A: Access<'a>>(
        &mut self,
        element: &FieldType,
        v: A,
        n: usize,
    ) -> Result<(), R8dError> {
        let (form, zone) = Self::form(element, v);
        if Form::states_form(form.kind) {
            self.desc.u8(form.byte());
        }
        let place = self.place();
        self.w.begin();
        write_cells(&mut self.w, &place, element, form, v, n, zone)?;
        self.w.end()
    }

    /// A map: its length, the buffer of its keys, and its values, a buffer
    /// for a `type_btree_map()` of a scalar type and a node for each value
    /// otherwise. A `type_btree_map()` writes its entries in the order of
    /// their keys' code points, the order of the canonical text and of the
    /// hash, so that one value writes one file whatever order the host gives,
    /// such as R's names in the order given or a dictionary of Python's in its
    /// order of insertion.
    fn map<'a, A: Access<'a>>(
        &mut self,
        value: &'l FieldType,
        ordered: bool,
        v: A,
    ) -> Result<(), R8dError> {
        let n = v.map(value, ordered).map_err(|e| self.host(e))?;
        let mut entries: Vec<(Cow<'a, str>, A)> = try_with_capacity(n, CELLS)?;
        let mut failed: Option<HostForm> = None;
        v.each_entry(value, ordered, |_, e| match e {
            Ok(e) => entries.push(e),
            Err(e) => {
                failed.get_or_insert(e);
            }
        });
        if let Some(e) = failed {
            return Err(self.host(e));
        }
        // The order of UTF-8 bytes is the order of code points. A value that
        // R8 built or validated holds the names of a `type_btree_map()` in
        // that order, which construction and each write give it with the
        // change `names_sorted`. The write sorts the entries of a host form
        // that R8 did not build, such as a dictionary of Python's, whose names
        // have no order, or a host's form that the corpus gives directly; the
        // file holds the entries in the order of code points, and the value
        // written stays as it is.
        let host_order = ordered
            || entries
                .windows(2)
                .all(|w| w[0].0.as_bytes() <= w[1].0.as_bytes());
        if !host_order {
            // The keys are distinct, and an unstable sort allocates nothing.
            entries.sort_unstable_by(|a, b| a.0.as_bytes().cmp(b.0.as_bytes()));
        }
        self.desc.len(entries.len());
        self.w.begin();
        for (k, _) in &entries {
            if k.contains('\0') {
                return Err(value_error(
                    "r8d_value",
                    format!("{} holds a key with the character NUL", self.place()),
                ));
            }
            self.w.text(k)?;
        }
        self.w.end()?;
        if !ordered && is_scalar(value) {
            return self.map_values(value, v, &entries, host_order);
        }
        for (i, (k, x)) in entries.into_iter().enumerate() {
            let step = if ordered {
                Step::Index(i)
            } else {
                Step::Key(k.into_owned())
            };
            self.at(step, |d| d.item(value, x))?;
        }
        Ok(())
    }

    /// The values of a `type_btree_map()` of the scalar type `value`, as one
    /// vector: through the map's own sequence where the host holds its values
    /// as one and `host_order` holds, and value by value otherwise. A host's
    /// one sequence of values is in the host's order, so a map whose entries
    /// the write sorted (`host_order` false) is written value by value, in
    /// the order of `entries`.
    fn map_values<'a, A: Access<'a>>(
        &mut self,
        value: &FieldType,
        v: A,
        entries: &[(Cow<'a, str>, A)],
        host_order: bool,
    ) -> Result<(), R8dError> {
        let n = entries.len();
        if host_order
            && matches!(
                v.storage(),
                Some(Storage::Integers | Storage::Doubles | Storage::Atomic)
            )
        {
            return self.vector(value, v, n);
        }
        let kind = super::kind_of(value).expect("a scalar type");
        let zone = v
            .datetime_zone()
            .or_else(|| entries.iter().find_map(|(_, x)| x.datetime_zone()));
        let form = Form {
            kind,
            integers: false,
            zone_unstated: kind == ColumnKind::DateTime
                && zone.as_ref().is_none_or(|z| z.name().is_none())
                && entries
                    .first()
                    .is_some_and(|(_, x)| x.is_datetime_zone_unstated()),
        };
        if Form::states_form(kind) {
            self.desc.u8(form.byte());
        }
        let place = self.place();
        // The vector holds one zone: entries that state their own zones,
        // as a list in R or a dictionary in Python, agree with it. The
        // refusal carries the validator's code, `zones_differ`, for a host
        // whose access reaches the write without the validator.
        if kind == ColumnKind::DateTime && v.datetime_zone().is_none() {
            let first = zone.as_ref().and_then(HostZone::name);
            for (_, x) in entries {
                if let Some(z) = x.datetime_zone()
                    && z.name() != first
                {
                    let found = crate::rules::Shown::Zones(Box::new([
                        first.map(str::to_string),
                        z.name().map(str::to_string),
                    ]));
                    return Err(value_error(
                        "zones_differ",
                        format!(
                            "{place} holds {}, and a map's vector holds one zone",
                            crate::problem::found_phrase(&found, &crate::problem::Neutral)
                        ),
                    ));
                }
            }
        }
        let (buffer, prefix_zone) = Buffer::of(form, value);
        let inner = value.present();
        self.w.begin();
        if prefix_zone {
            known_zone(&place, zone.as_ref())?;
            self.w
                .text(zone.as_ref().and_then(HostZone::name).unwrap_or(""))?;
        } else if kind == ColumnKind::DateTime {
            check_zone(&place, inner, zone.as_ref())?;
        }
        let host = |e: HostForm| host_form_error(&place, e);
        match buffer {
            Buffer::Logical => {
                let mut out = try_with_capacity(n, CELLS)?;
                for (_, x) in entries {
                    out.push(if crate::access::absent_at(*x, value) {
                        2
                    } else {
                        u8::from(x.logical().map_err(host)?)
                    });
                }
                self.w.logicals(&out)?;
            }
            Buffer::Int32 => {
                let mut out = try_with_capacity(n, CELLS)?;
                for (_, x) in entries {
                    out.push(if crate::access::absent_at(*x, value) {
                        MISSING_CODE
                    } else {
                        let y = x.integer().map_err(host)?;
                        i32::try_from(y)
                            .ok()
                            .filter(|&y| y != MISSING_CODE)
                            .ok_or_else(|| {
                                value_error(
                                    "r8d_value",
                                    format!("{place} holds {y}, beyond the range of an `i32`"),
                                )
                            })?
                    });
                }
                self.w.i32s(&out)?;
            }
            Buffer::Float64 => {
                let na = f64::from_bits(NA_REAL);
                let mut out = try_with_capacity(n, CELLS)?;
                for (_, x) in entries {
                    out.push(if crate::access::absent_at(*x, value) {
                        na
                    } else {
                        match kind {
                            ColumnKind::Date => x.date().map_err(host)? as f64,
                            ColumnKind::DateTime => x.datetime().map_err(host)? as f64 / 1e6,
                            _ => x.double().map_err(host)?,
                        }
                    });
                }
                self.w.f64s(&out)?;
            }
            Buffer::Int64 => {
                let mut out = try_with_capacity(n, CELLS)?;
                for (i, (_, x)) in entries.iter().enumerate() {
                    out.push(if crate::access::absent_at(*x, value) {
                        i64::MIN
                    } else {
                        let m = x.civil_datetime().map_err(host)?;
                        if m.abs() > crate::access::POSIXCT_MICROS {
                            return Err(civil_error(&place, Some(i), m as f64));
                        }
                        m
                    });
                }
                self.w.i64s(&out)?;
            }
            Buffer::Texts => {
                let mut codes = try_with_capacity(n, CELLS)?;
                let mut dictionary = Dictionary::default();
                for (_, x) in entries {
                    if crate::access::absent_at(*x, value) {
                        codes.push(MISSING_CODE);
                        continue;
                    }
                    let t = x.character().map_err(host)?;
                    if t.contains('\0') {
                        return Err(value_error(
                            "r8d_value",
                            format!("{place} holds a string with the character NUL"),
                        ));
                    }
                    codes.push(match dictionary.by_text.get(t.as_ref()) {
                        Some(&c) => c,
                        None => dictionary.enter(t)?,
                    });
                }
                self.w.dictionary(&dictionary.entries)?;
                self.w.i32s(&codes)?;
            }
            Buffer::Levels | Buffer::Bytes | Buffer::Names => {
                unreachable!("the buffer of a scalar type")
            }
        }
        self.w.end()
    }

    /// A dense matrix or array: its extents, preceded by their number for an
    /// array; its cells; and the names of its dimensions, a byte 0 where no
    /// dimension has names, and otherwise a byte 1, then, for each
    /// dimension, a byte 0, or a byte 1 and the buffer of its names.
    fn dense<'a, A: Access<'a>>(
        &mut self,
        element: &FieldType,
        v: A,
        rank: Option<usize>,
    ) -> Result<(), R8dError> {
        let m = v.dense(element).map_err(|e| self.host(e))?;
        if let Some(e) = m.problems.into_iter().next() {
            return Err(self.host(e));
        }
        match rank {
            Some(r) if m.shape.len() != r => {
                return Err(value_error(
                    "r8d_value",
                    format!(
                        "{} holds an array of {} dimensions, and its type is a matrix",
                        self.place(),
                        m.shape.len()
                    ),
                ));
            }
            Some(_) => {}
            None => self.desc.len(m.shape.len()),
        }
        for &e in &m.shape {
            self.desc.u64(e);
        }
        let cells = m
            .shape
            .iter()
            .try_fold(1u64, |a, &e| a.checked_mul(e))
            .filter(|&c| c == m.len as u64);
        if cells.is_none() {
            return Err(value_error(
                "r8d_value",
                format!(
                    "{} holds {} cells, which its extents do not give",
                    self.place(),
                    m.len
                ),
            ));
        }
        if !is_scalar(element) {
            return Err(value_error(
                "r8d_value",
                format!(
                    "{} is a matrix of {}, which a `.r8d` file does not hold",
                    self.place(),
                    crate::ir::notation::notation(element, &crate::problem::Neutral)
                ),
            ));
        }
        self.vector(element, m.data, m.len)?;
        self.dimnames(&m.shape, &m.dimnames)
    }

    /// The names of the dimensions of the extents `shape`: 0 where none has
    /// names, and else 1, then for each dimension 0, or 1 and a buffer of its
    /// names.
    fn dimnames<'a, A: Access<'a>>(
        &mut self,
        shape: &[u64],
        dimnames: &Option<Dimnames<A>>,
    ) -> Result<(), R8dError> {
        match dimnames {
            Some(dn) if dn.iter().any(Option::is_some) => {
                if dn.len() != shape.len() {
                    return Err(value_error(
                        "r8d_value",
                        format!(
                            "{} names {} dimensions of {}",
                            self.place(),
                            dn.len(),
                            shape.len()
                        ),
                    ));
                }
                self.desc.u8(1);
                for (k, names) in dn.iter().enumerate() {
                    let Some(names) = names else {
                        self.desc.u8(0);
                        continue;
                    };
                    if names.len as u64 != shape[k] {
                        return Err(value_error(
                            "r8d_value",
                            format!(
                                "{} holds {} names of its dimension {}, of extent {}",
                                self.place(),
                                names.len,
                                k + 1,
                                shape[k]
                            ),
                        ));
                    }
                    self.desc.u8(1);
                    let mut failed: Option<R8dError> = None;
                    let mut texts: Vec<Cow<'a, str>> = try_with_capacity(names.len, CELLS)?;
                    names.seq.each_character_in(0, names.len, |_, r| match r {
                        Ok(Some(t)) if !t.contains('\0') => texts.push(t),
                        Ok(_) => {
                            failed.get_or_insert(value_error(
                                "r8d_value",
                                format!(
                                    "{} holds a missing name, or a name with the character NUL, in its dimension {}",
                                    place_of(&self.path),
                                    k + 1
                                ),
                            ));
                        }
                        Err(e) => {
                            failed.get_or_insert(host_form_error(&place_of(&self.path), e));
                        }
                    });
                    if let Some(e) = failed {
                        return Err(e);
                    }
                    self.w.begin();
                    for t in &texts {
                        self.w.text(t)?;
                    }
                    self.w.end()?;
                }
            }
            _ => self.desc.u8(0),
        }
        Ok(())
    }

    /// A sparse matrix: its extents, the number of its values, its row
    /// indices, its column offsets, and its values, each a buffer, and the names
    /// of its dimensions.
    fn sparse<'a, A: Access<'a>>(&mut self, element: &FieldType, v: A) -> Result<(), R8dError> {
        let s = v.sparse(element).map_err(|e| self.host(e))?;
        if s.indices.len() != s.len || s.indptr.len() as u64 != s.shape[1].saturating_add(1) {
            return Err(value_error(
                "sparse_form",
                format!("{} is not in {}", self.place(), crate::access::CSC_FORM),
            ));
        }
        self.desc.u64(s.shape[0]);
        self.desc.u64(s.shape[1]);
        self.desc.len(s.len);
        for ix in [&s.indices, &s.indptr] {
            let mut out = try_with_capacity(ix.len(), CELLS)?;
            let mut bad = false;
            ix.each_in(0, ix.len(), |_, x| match i32::try_from(x) {
                Ok(x) => out.push(x),
                Err(_) => bad = true,
            });
            if bad {
                return Err(value_error(
                    "sparse_form",
                    format!("{} is not in {}", self.place(), crate::access::CSC_FORM),
                ));
            }
            self.w.begin();
            self.w.i32s(&out)?;
            self.w.end()?;
        }
        if !is_scalar(element) {
            return Err(value_error(
                "r8d_value",
                format!(
                    "{} is a sparse matrix of {}, which a `.r8d` file does not hold",
                    self.place(),
                    crate::ir::notation::notation(element, &crate::problem::Neutral)
                ),
            ));
        }
        self.vector(element, s.data, s.len)?;
        self.dimnames(&s.shape, &s.dimnames)
    }

    /// A table: its rows, each column's name and form, its metadata, and a
    /// buffer for each column.
    fn table<'a, A: Access<'a>, C: ColumnDecl>(
        &mut self,
        columns: &[C],
        open: bool,
        v: A,
    ) -> Result<(), R8dError> {
        let parts = table_parts(columns, open, v, &self.path)?;
        parts.node(&mut self.desc);
        for ((_, cells), c) in parts.table.columns.iter().zip(parts.columns) {
            self.w.begin();
            write_cells(
                &mut self.w,
                &c.place,
                &c.ty,
                c.form,
                *cells,
                parts.rows,
                c.zone,
            )?;
            self.w.end()?;
        }
        Ok(())
    }
}

/// A column of a table value as a file writes it: its place in a message,
/// its effective type, its form, and the zone that its vector states.
pub(super) struct PartColumn<'a> {
    pub(super) place: String,
    pub(super) ty: FieldType,
    pub(super) form: Form,
    pub(super) zone: Option<HostZone<'a>>,
}

/// A table value as a file writes it: the host's table, its metadata, its
/// rows, and each column.
pub(super) struct TableParts<'a, A> {
    pub(super) table: crate::access::Table<'a, A>,
    pub(super) meta: Cow<'a, TableMetadata>,
    pub(super) rows: usize,
    pub(super) columns: Vec<PartColumn<'a>>,
}

impl<A> TableParts<'_, A> {
    /// Writes the table's node of a description: its rows, each column's
    /// name and form, and its metadata.
    pub(super) fn node(&self, desc: &mut W) {
        desc.u64(self.table.rows);
        desc.len(self.table.columns.len());
        for ((name, _), c) in self.table.columns.iter().zip(&self.columns) {
            desc.str(name);
            desc.u8(c.form.byte());
        }
        crate::record::w_table_metadata(desc, &self.meta);
    }
}

/// The parts of the table value `v`, of the declared columns `columns`, at
/// `path`: each column's effective type and form, checked against the kind
/// of the host's vector.
pub(super) fn table_parts<'a, A: Access<'a>, C: ColumnDecl>(
    columns: &[C],
    open: bool,
    v: A,
    path: &[Step<'_>],
) -> Result<TableParts<'a, A>, R8dError> {
    let place = place_of(path);
    let mut t = v
        .table(columns, open)
        .map_err(|e| host_form_error(&place, e))?;
    if !t.problems.is_empty() {
        return Err(host_form_error(&place, t.problems.swap_remove(0)));
    }
    let meta = v
        .table_metadata(columns, &t)
        .map_err(|e| host_form_error(&place, e))?;
    let rows = usize::try_from(t.rows)
        .map_err(|_| value_error("r8d_value", format!("{place} has {} rows", t.rows)))?;
    let index = NameIndex::new(columns.len());
    let mut out = Vec::with_capacity(t.columns.len());
    for (i, (name, cells)) in t.columns.iter().enumerate() {
        let place = column_place(path, name);
        let declared = declared_at(&index, columns, i, name).map(|c| &c.field().ty);
        let ty = column_type(&meta, i, name, declared, v, *cells)
            .map_err(|e| host_form_error(&place, e))?
            .into_owned();
        let kind = ColumnKind::of(&ty).ok_or_else(|| {
            value_error(
                "r8d_value",
                format!("the type of {place} is not a column type"),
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
                    "{place} holds {} vector, and its type is {}",
                    held.noun(),
                    kind.noun()
                ),
            ));
        }
        let zone = cells.datetime_zone();
        let form = Form {
            kind,
            integers: Form::states_form(kind) && cells.storage() == Some(Storage::Integers),
            zone_unstated: kind == ColumnKind::DateTime
                && zone.as_ref().is_none_or(|z| z.name().is_none())
                && cells.is_datetime_zone_unstated(),
        };
        out.push(PartColumn {
            place,
            ty,
            form,
            zone,
        });
    }
    Ok(TableParts {
        table: t,
        meta,
        rows,
        columns: out,
    })
}

/// Refuses a date-time whose vector states another zone than its type
/// `ty`, which is not open, states.
fn check_zone(place: &str, ty: &FieldType, zone: Option<&HostZone<'_>>) -> Result<(), R8dError> {
    known_zone(place, zone)?;
    let stated = match ty.present() {
        FieldType::Posixct { zone, .. } => zone.as_deref(),
        _ => None,
    };
    let held = zone.and_then(HostZone::name);
    if zone.is_some_and(|z| !z.fits(stated)) {
        let zone_text = |z: Option<&str>| {
            z.map_or("whose zone is unset".to_string(), |z| {
                format!("in the zone {}", crate::problem::neutral_string(z))
            })
        };
        return Err(value_error(
            "r8d_value",
            format!(
                "{place} holds date-times {}, and its type is a date-time {}",
                zone_text(held),
                zone_text(stated)
            ),
        ));
    }
    Ok(())
}

/// The zone `zone` of the date-times at `place`, where the bundled IANA
/// database names it or it is unset; another name is refused
/// (`zone_unknown`), as the validator refuses it.
fn known_zone(place: &str, zone: Option<&HostZone<'_>>) -> Result<(), R8dError> {
    let unknown = zone
        .and_then(HostZone::name)
        .and_then(|z| crate::zone::unknown_text(place, z));
    unknown.map_or(Ok(()), |why| Err(value_error("zone_unknown", why)))
}

/// Writes the `n` cells of a vector of the type `ty` and the form `form`,
/// read through `cells`, whose zone is `zone`; `place` names it in a
/// message.
pub(super) fn write_cells<'a, A: Access<'a>, S: Write>(
    w: &mut Writer<S>,
    place: &str,
    ty: &FieldType,
    form: Form,
    cells: A,
    n: usize,
    zone: Option<HostZone<'a>>,
) -> Result<(), R8dError> {
    let (buffer, prefix_zone) = Buffer::of(form, ty);
    let inner = ty.present();
    if prefix_zone {
        known_zone(place, zone.as_ref())?;
        w.text(zone.as_ref().and_then(HostZone::name).unwrap_or(""))?;
    } else if form.kind == ColumnKind::DateTime {
        check_zone(place, inner, zone.as_ref())?;
    }
    let mut failed: Option<R8dError> = None;
    if let FieldType::Position = inner {
        return write_positions(w, place, cells, n);
    }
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
                            failed.get_or_insert(host_form_error(place, e));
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
                .map_err(|e| host_form_error(place, e))?;
            if let Some(e) = f.problems.into_iter().next() {
                return Err(host_form_error(place, e));
            }
            // Levels that the host form states are the type's, in order;
            // levels that encode the cells' labels, as a JSON document's
            // labels do, are decoded against the type's levels.
            let table = if f.levels.len() == levels.len()
                && f.levels.iter().zip(levels.iter()).all(|(a, b)| **a == **b)
            {
                Vec::new()
            } else if f.stated {
                return Err(value_error(
                    "r8d_value",
                    format!("{place} holds a factor of other levels than its type's"),
                ));
            } else {
                let index: HashMap<&str, i32> = levels
                    .iter()
                    .enumerate()
                    .map(|(k, l)| (&**l, k as i32 + 1))
                    .collect();
                f.levels
                    .iter()
                    .map(|l| {
                        // The label is content, which the sentence leaves out.
                        index.get(l.as_ref()).copied().ok_or_else(|| {
                            value_error(
                                "levels_undeclared",
                                format!("{place} holds a label that is not a level of its type"),
                            )
                        })
                    })
                    .collect::<Result<Vec<i32>, R8dError>>()?
            };
            write_codes(w, place, &f.codes, n, f.levels.len(), &table)?;
        }
        (Buffer::Levels, ColumnKind::Factor { ordered }) => {
            let f = cells
                .factor(None, ordered)
                .map_err(|e| host_form_error(place, e))?;
            if let Some(e) = f.problems.into_iter().next() {
                return Err(host_form_error(place, e));
            }
            check_levels(&f.levels, |why| {
                value_error("r8d_value", format!("{place} {why}"))
            })?;
            w.dictionary(&f.levels)?;
            write_codes(w, place, &f.codes, n, f.levels.len(), &[])?;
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
                                    format!("{place} holds {x}, beyond the range of an `i32`"),
                                ));
                                MISSING_CODE
                            }),
                            Ok(None) => MISSING_CODE,
                            Err(e) => {
                                failed.get_or_insert(host_form_error(place, e));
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
                                    failed.get_or_insert(host_form_error(place, e));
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
            if let Some(s) = cells.i64_slice().filter(|s| s.len() >= n) {
                let far = |&m: &i64| m != i64::MIN && m.abs() > crate::access::POSIXCT_MICROS;
                if let Some(i) = s[..n].iter().position(far) {
                    return Err(civil_error(place, Some(i), s[i] as f64));
                }
                return w.i64s(&s[..n]);
            }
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
                            out[k] = civil_micros(x)
                                .ok_or_else(|| civil_error(place, Some(start + k), x))?;
                        }
                    }
                    None => cells.each_civil_datetime_in(start, end, |i, r| {
                        out[i - start] = match r {
                            Ok(Some(m)) if m.abs() <= crate::access::POSIXCT_MICROS => m,
                            Ok(Some(m)) => {
                                failed.get_or_insert(civil_error(place, Some(i), m as f64));
                                i64::MIN
                            }
                            Ok(None) => i64::MIN,
                            Err(e) => {
                                failed.get_or_insert(host_form_error(place, e));
                                i64::MIN
                            }
                        }
                    }),
                }
                w.i64s(out)?;
                start = end;
            }
        }
        (Buffer::Texts, _) => write_texts(w, place, cells, n)?,
        (Buffer::Levels | Buffer::Bytes | Buffer::Names, _) => {
            unreachable!("a buffer of a column kind")
        }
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

/// The refusal of `x`, which is no civil date-time, at the element `i` of
/// the vector at `place`, or of the scalar at `place`.
fn civil_error(place: &str, i: Option<usize>, x: f64) -> R8dError {
    let code = if x.is_nan() {
        "nan_value"
    } else {
        "invalid_civil_datetime"
    };
    let why = format!(
        "holds {}, which is not a civil date-time: a civil date-time is a whole number of microseconds within the range of a date-time, and `NA_real_` where missing",
        if x.is_nan() {
            "NaN".to_string()
        } else {
            format!("{x}")
        },
    );
    match i {
        Some(at) => R8dError::Cell(super::Cell {
            code,
            part: super::part_at(place),
            at: at as u64,
            place: place.to_string(),
            why,
        }),
        None => value_error(code, format!("{place} {why}")),
    }
}

/// Writes the codes of a factor of `levels` levels: each from 1 to `levels`,
/// or `i32::MIN` for a missing cell. Where `table` is not empty, it gives for
/// each of the `levels` codes the code that the file writes, the code of its
/// label among the type's levels.
fn write_codes<'a, A: Access<'a>, S: Write>(
    w: &mut Writer<S>,
    place: &str,
    codes: &crate::access::Codes<A>,
    n: usize,
    levels: usize,
    table: &[i32],
) -> Result<(), R8dError> {
    let mut stage = vec![0i32; n.min(STAGE / 4)];
    let mut start = 0;
    while start < n {
        let end = (start + stage.len()).min(n);
        let got = codes.read(start, &mut stage[..end - start]);
        if got != end - start {
            return Err(value_error(
                "r8d_value",
                format!("{place} holds {} codes for {n} rows", start + got),
            ));
        }
        if let Some(k) = stage[..end - start]
            .iter()
            .position(|&c| c != MISSING_CODE && !(1..=levels as i64).contains(&i64::from(c)))
        {
            return Err(R8dError::Cell(super::Cell {
                code: "r8d_value",
                part: super::part_at(place),
                at: (start + k) as u64,
                place: place.to_string(),
                why: format!("holds the code {}, outside its {levels} levels", stage[k]),
            }));
        }
        if !table.is_empty() {
            for c in &mut stage[..end - start] {
                if *c != MISSING_CODE {
                    *c = table[*c as usize - 1];
                }
            }
        }
        w.i32s(&stage[..end - start])?;
        start = end;
    }
    Ok(())
}

/// The part of a write that a refusal of memory names.
const CELLS: &str = "the cells of the file";

/// The texts of a vector, each once, in the order of first use.
#[derive(Default)]
struct Dictionary<'a> {
    entries: Vec<Cow<'a, str>>,
    /// The code of each text, from 1.
    by_text: HashMap<Cow<'a, str>, i32>,
}

impl<'a> Dictionary<'a> {
    /// The code of `text`, which enters the dictionary: the refusal of the
    /// memory where the allocator refuses it.
    fn enter(&mut self, text: Cow<'a, str>) -> Result<i32, MemoryRefusal> {
        try_push(&mut self.entries, text.clone(), CELLS)?;
        try_room(&mut self.by_text, CELLS)?;
        let c = self.entries.len() as i32;
        self.by_text.insert(text, c);
        Ok(c)
    }
}

/// Writes a vector of text: the dictionary of its texts in the order of
/// first use, then a code for each cell.
fn write_texts<'a, A: Access<'a>, S: Write>(
    w: &mut Writer<S>,
    place: &str,
    cells: A,
    n: usize,
) -> Result<(), R8dError> {
    let mut codes = try_vec(n, MISSING_CODE, CELLS)?;
    let mut dictionary = Dictionary::default();
    // A text that the dictionary lacks. The walk of the cells looks a text up itself, so
    // that a cell of a text found before makes no `Result` of this size.
    let add = |dictionary: &mut Dictionary<'a>, text: Cow<'a, str>| -> Result<i32, R8dError> {
        if text.contains('\0') {
            return Err(value_error(
                "r8d_value",
                format!("{place} holds a string with the character NUL"),
            ));
        }
        Ok(dictionary.enter(text)?)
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
                            Err(e) => return Err(host_form_error(place, e)),
                        };
                        let c = match dictionary.by_text.get(text.as_ref()) {
                            Some(&c) => c,
                            None => add(&mut dictionary, text)?,
                        };
                        try_room(&mut by_key, CELLS)?;
                        by_key.insert(key, c);
                        c
                    }
                };
            }
            start = end;
        }
    } else {
        // The walk has no early end: the cells after the first failure are skipped.
        let mut failed: Option<R8dError> = None;
        cells.each_character_in(0, n, |i, r| {
            if failed.is_some() {
                return;
            }
            match r {
                Ok(Some(t)) => match dictionary.by_text.get(t.as_ref()) {
                    Some(&c) => codes[i] = c,
                    None => match add(&mut dictionary, t) {
                        Ok(c) => codes[i] = c,
                        Err(e) => failed = Some(e),
                    },
                },
                Ok(None) => {}
                Err(e) => failed = Some(host_form_error(place, e)),
            }
        });
        if let Some(e) = failed {
            return Err(e);
        }
    }
    w.dictionary(&dictionary.entries)?;
    w.i32s(&codes)
}

/// Writes `n` positions of `cells` from 0, a buffer of `i32` read by region
/// where the host holds one, and item by item otherwise.
fn write_positions<'a, A: Access<'a>, S: Write>(
    w: &mut Writer<S>,
    place: &str,
    cells: A,
    n: usize,
) -> Result<(), R8dError> {
    let mut failed: Option<R8dError> = None;
    let mut stage = vec![0i32; n.clamp(1, STAGE / 4)];
    let mut start = 0;
    while start < n {
        let end = (start + stage.len()).min(n);
        let out = &mut stage[..end - start];
        if cells.position_region(start, out) != Some(end - start) {
            cells.each_position_in(start, end, |i, r| {
                out[i - start] = match r {
                    Ok(Some(p)) => i32::try_from(p).unwrap_or_else(|_| {
                        failed.get_or_insert(value_error(
                            "r8d_value",
                            format!("{place} holds a position beyond the range of an `i32`"),
                        ));
                        MISSING_CODE
                    }),
                    Ok(None) => MISSING_CODE,
                    Err(e) => {
                        failed.get_or_insert(host_form_error(place, e));
                        MISSING_CODE
                    }
                }
            });
        }
        if let Some(e) = failed {
            return Err(e);
        }
        w.i32s(out)?;
        start = end;
    }
    Ok(())
}

/// An empty set with room for `n` texts: the refusal of the memory where the
/// allocator refuses it.
pub(super) fn try_seen<'t>(n: usize) -> Result<HashSet<&'t str>, MemoryRefusal> {
    let mut seen = HashSet::new();
    seen.try_reserve(n).map_err(|_| MemoryRefusal::Failed {
        part: "the texts of the file",
        bytes: hash_bytes(n, std::mem::size_of::<&str>() as u64),
    })?;
    Ok(seen)
}

/// Whether the levels of an open factor can be written or read: at least one,
/// each once, and none that holds NUL; `bad` gives the error of the sentence
/// that states what is broken. The sentence quotes no level, which is content
/// of the value.
pub(super) fn check_levels<T: AsRef<str>>(
    levels: &[T],
    bad: impl Fn(String) -> R8dError,
) -> Result<(), R8dError> {
    if levels.is_empty() {
        return Err(bad("is a factor of no levels".to_string()));
    }
    let mut seen = try_seen(levels.len())?;
    for l in levels {
        let l = l.as_ref();
        if l.contains('\0') {
            return Err(bad("holds a level with the character NUL".to_string()));
        }
        if !seen.insert(l) {
            return Err(bad("holds a level twice".to_string()));
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_table_is_written_in_time_linear_in_its_columns() {
        crate::wide::assert_linear(|columns, x| {
            let parts = table_parts(columns, false, x, &[]).ok().unwrap();
            assert_eq!(parts.columns.len(), columns.len());
        });
    }

    /// A zone of a date-time that a write refuses is a string literal of the
    /// host-neutral syntax, as the validator's messages write it.
    #[test]
    fn a_refused_zone_is_a_string_literal() {
        let why = |e: R8dError| match e {
            R8dError::Value(_, why) => why,
            other => panic!("{other:?}"),
        };
        let ty: FieldType = serde_json::from_str(r#"{"kind": "posixct"}"#).unwrap();
        let utc = HostZone::Named("UTC".into());
        assert_eq!(
            why(check_zone("column `t`", &ty, Some(&utc)).unwrap_err()),
            "column `t` holds date-times in the zone \"UTC\", and its type is a date-time whose zone is unset"
        );
        let odd = HostZone::Named("a\"b".into());
        assert!(
            why(known_zone("column `t`", Some(&odd)).unwrap_err())
                .starts_with("column `t` holds the zone \"a\\\"b\", which ")
        );
    }

    /// The bytes given to a sink, and the size of each write of them.
    #[derive(Default)]
    struct Counted(Vec<u8>, Vec<usize>);

    impl Write for Counted {
        fn write(&mut self, bytes: &[u8]) -> std::io::Result<usize> {
            self.0.extend_from_slice(bytes);
            self.1.push(bytes.len());
            Ok(bytes.len())
        }
        fn flush(&mut self) -> std::io::Result<()> {
            Ok(())
        }
    }

    /// Short buffers reach the sink together, a stage at a write, and each
    /// buffer keeps its own length and checksum beside one longer than the
    /// stage.
    #[test]
    fn short_buffers_are_written_together() {
        let short = |i: usize| [i as f64, -(i as f64)];
        let long = vec![0.5; STAGE / 8 + 3];
        let mut w = Writer::bare(Counted::default());
        for i in 0..20_000 {
            w.begin();
            w.f64s(&short(i)).unwrap();
            w.end().unwrap();
            if i == 100 {
                w.begin();
                w.f64s(&long).unwrap();
                w.end().unwrap();
                w.begin();
                w.end().unwrap();
            }
        }
        let (Counted(bytes, writes), buffers) = w.into_parts().unwrap();
        // 320,000 bytes of short buffers, and the long one's two chunks.
        assert!(writes.len() <= 5, "{writes:?}");
        assert_eq!(buffers.len(), 20_002);
        assert_eq!(buffers[101].0, long.len() as u64 * 8);
        assert_eq!(buffers[102].0, 0);
        let mut at = 0;
        for (len, crc) in buffers {
            let next = at + len as usize;
            assert_eq!(crc, crate::record::crc32c(&bytes[at..next]));
            at = next;
        }
        assert_eq!(at, bytes.len());
    }

    /// The declarations of the namespace `t` that the IR `types` gives.
    fn docs(types: &str) -> crate::rules::DocumentSet {
        let ir = format!(r#"{{"$ir": 1, "namespace": "t", "types": [{types}]}}"#);
        let doc = crate::ir::IrDocument::from_json(&ir, &crate::rules::NoLookup).unwrap();
        crate::rules::DocumentSet::from(vec![doc])
    }

    /// The file of the value `v` of the type `q`.
    fn file_of(v: serde_json::Value, q: &str, docs: &crate::rules::DocumentSet) -> Vec<u8> {
        let q = QualifiedName::parse(q).unwrap();
        write(Vec::new(), crate::access::Json::new(&v), &q, docs).unwrap()
    }

    /// The file `bytes` with the footer that `f` makes of its own, and the
    /// footer's length and checksum.
    fn with_footer(bytes: &[u8], f: impl FnOnce(&mut Vec<u8>)) -> Vec<u8> {
        let end = bytes.len() - TRAILER as usize;
        let n = u64::from_le_bytes(bytes[end..end + 8].try_into().unwrap()) as usize;
        let mut footer = bytes[end - n..end].to_vec();
        f(&mut footer);
        let mut out = bytes[..end - n].to_vec();
        out.extend_from_slice(&footer);
        out.extend_from_slice(&(footer.len() as u64).to_le_bytes());
        out.extend_from_slice(&crate::record::crc32c(&footer).to_le_bytes());
        out.extend_from_slice(&crate::r8d::MAGIC);
        out
    }

    fn open(bytes: &[u8]) -> Result<crate::r8d::Contents, R8dError> {
        crate::r8d::Reader::open(std::io::Cursor::new(bytes.to_vec())).map(|r| r.contents().clone())
    }

    /// A file names the ancestors of each struct of which it holds a value, a
    /// parent of a parent included, and of no other: of `Site` in a field and
    /// in a field of `Area` and its descendants, of the root, and not of
    /// `Lab`, whose field is absent.
    #[test]
    fn a_file_names_the_ancestors_of_the_structs_of_its_values() {
        let docs = docs(
            r#"{"kind": "struct", "name": "Area", "description": "", "version": 1,
              "fields": [{"name": "x", "type": {"kind": "double"}, "description": ""}]},
             {"kind": "struct", "name": "Lab", "description": "", "version": 1, "extends": "t::Area",
              "fields": [{"name": "x", "type": {"kind": "double"}, "description": "", "inherited_from": "t::Area"}]},
             {"kind": "struct", "name": "Place", "description": "", "version": 1, "extends": "t::Area",
              "fields": [{"name": "x", "type": {"kind": "double"}, "description": "", "inherited_from": "t::Area"}]},
             {"kind": "struct", "name": "Site", "description": "", "version": 1, "extends": "t::Place",
              "fields": [{"name": "x", "type": {"kind": "double"}, "description": "", "inherited_from": "t::Area"}]},
             {"kind": "struct", "name": "Trip", "description": "", "version": 1,
              "fields": [
                {"name": "lab", "type": {"kind": "option", "inner": {"kind": "named", "name": "t::Lab"}}, "description": ""},
                {"name": "site", "type": {"kind": "named", "name": "t::Site"}, "description": ""},
                {"name": "any", "type": {"kind": "subtype", "of": "t::Area"}, "description": ""}]}"#,
        );
        let v = serde_json::json!({"lab": null, "site": {"x": 1.0}, "any": {"$type": "t::Site", "x": 2.0}});
        let bytes = file_of(v, "t::Trip", &docs);
        let contents = open(&bytes).unwrap();
        let q = |s: &str| QualifiedName::parse(s).unwrap();
        assert_eq!(
            contents.ancestors,
            [
                (q("t::Site"), vec![q("t::Place"), q("t::Area")]),
                (q("t::Trip"), vec![])
            ]
        );
        assert!(contents.lookup.find(&q("t::Lab")).is_some());
        let file = crate::r8d::FileLookup(&contents);
        assert_eq!(file.ancestors(&q("t::Site")), [q("t::Place"), q("t::Area")]);
        assert!(file.is_subtype(&q("t::Site"), &q("t::Area")));
        assert!(!file.is_subtype(&q("t::Site"), &q("t::Lab")));
        // The value reads as a value of `Area` only by the name of `Area`.
        let mut names = W(Vec::new());
        names.seq(&[q("t::Place"), q("t::Area")], W::qn);
        let bad = |list: &[QualifiedName]| {
            let mut w = W(Vec::new());
            w.seq(list, W::qn);
            let file = with_footer(&bytes, |f| {
                let at = f.len() - names.0.len() - 1;
                assert_eq!(f[at..f.len() - 1], names.0);
                f.splice(at..f.len() - 1, w.0);
            });
            open(&file).unwrap_err().to_string()
        };
        assert!(
            bad(&[q("t::Place")]).contains("`t::Area` is not among the ancestors of `t::Site`")
        );
        for twice in [[q("t::Area"), q("t::Area")], [q("t::Area"), q("t::Site")]] {
            assert!(bad(&twice).contains("name a type twice, or `t::Site` itself"));
        }
    }

    /// A footer that ends with the description of its value, without the lists
    /// of ancestors, is refused where the file holds a value of a struct, and
    /// is whole where it holds none. The description of `S` would read as
    /// another value if a list stood before it: variant 0 with the text
    /// "abcd" shifted by a byte is variant 4 with an integer.
    #[test]
    fn a_footer_without_the_lists_of_ancestors_is_refused() {
        let docs = docs(
            r#"{"kind": "enum", "name": "E", "description": "", "version": 1, "tag": "type", "variants": [
                {"name": "A", "kind": "struct", "fields": [{"name": "x", "type": {"kind": "character"}, "description": ""}]},
                {"name": "B", "kind": "unit"}, {"name": "C", "kind": "unit"}, {"name": "D", "kind": "unit"},
                {"name": "F", "kind": "struct", "fields": [{"name": "y", "type": {"kind": "integer"}, "description": ""}]}]},
             {"kind": "struct", "name": "S", "description": "", "version": 1,
              "fields": [{"name": "e", "type": {"kind": "named", "name": "t::E"}, "description": ""}]}"#,
        );
        let e = serde_json::json!({"type": "A", "x": "abcd"});
        let bytes = file_of(serde_json::json!({ "e": e }), "t::S", &docs);
        assert!(open(&bytes).is_ok());
        let without = with_footer(&bytes, |f| {
            assert!(f.ends_with(b"\x00\x04abcd\x00"));
            f.pop();
        });
        let refused = open(&without).unwrap_err();
        assert_eq!(refused.code(), "r8d_footer", "{refused}");
        let root = file_of(e, "t::E", &docs);
        with_footer(&root, |f| assert!(f.ends_with(b"\x00\x04abcd")));
        assert_eq!(open(&root).unwrap().ancestors, []);
    }

    /// The write of a map is refused at each block that grows with its entries,
    /// those above the stage, by a record that names the file.
    #[test]
    fn a_map_that_the_allocator_refuses_is_refused() {
        use crate::ir::{Double, Literal, LiteralRef};
        for kind in ["character", "integer", "double"] {
            let docs = docs(&format!(
                r#"{{"kind": "struct", "name": "M", "description": "", "version": 1,
                "fields": [{{"name": "x", "description": "",
                "type": {{"kind": "btree_map", "value": {{"kind": "{kind}"}}}}}}]}}"#
            ));
            // In the reverse order of the keys, which the write sorts.
            let entries = (0..1 << 17).rev().map(|i| {
                let text: Box<str> = format!("{i:06}").into();
                let value = match kind {
                    "character" => Literal::Character(text.clone()),
                    "integer" => Literal::Integer(i),
                    _ => Literal::Double(Double::value(f64::from(i))),
                };
                (text, value)
            });
            let entries = Literal::Map(entries.collect());
            let v = Literal::Record([(Box::from("x"), entries)].into_iter().collect());
            let q = QualifiedName::parse("t::M").unwrap();
            let write = |given| {
                crate::peak::refusing(STAGE + 1, given, || {
                    write(std::io::sink(), LiteralRef::new(&v), &q, &docs)
                })
            };
            let mut given = 0;
            while let Err(e) = write(given) {
                let d = crate::r8d::FileRefused::at(&e, "m.r8d").record(&crate::problem::Neutral);
                assert_eq!(d.code, "table_memory");
                let start = "The call with `m.r8d` ran out of memory: it needed at least ";
                assert!(d.headline.starts_with(start), "{}", d.headline);
                assert_eq!(d.suggestions.len(), 1);
                given += 1;
            }
            // The entries and their cells, at least.
            assert!(given >= 2, "{kind}: {given}");
        }
    }

    /// A `type_btree_map()` writes its entries in the order of their keys'
    /// code points, so that one value from a host without an order of names,
    /// here a JSON object, writes one file in any order of insertion; an
    /// `index_map()` keeps its order, which is part of its value.
    #[test]
    fn a_map_writes_one_file_in_any_order_of_its_entries() {
        let docs = crate::rules::DocumentSet::from(vec![
            crate::ir::IrDocument::from_json(
                r#"{"$ir": 1, "namespace": "t", "types": [
                {"kind": "struct", "name": "M", "description": "", "version": 1,
                 "fields": [
                   {"name": "counts", "type": {"kind": "btree_map", "value": {"kind": "integer"}}, "description": ""},
                   {"name": "names", "type": {"kind": "btree_map", "value": {"kind": "character"}}, "description": ""},
                   {"name": "groups", "type": {"kind": "btree_map", "value": {"kind": "vec", "element": {"kind": "integer"}}}, "description": ""},
                   {"name": "steps", "type": {"kind": "index_map", "value": {"kind": "double"}}, "description": ""}
                 ]}]}"#, &crate::rules::NoLookup
            )
            .unwrap(),
        ]);
        let q = QualifiedName::parse("t::M").unwrap();
        let bytes = |v: &serde_json::Value| {
            write(
                std::io::Cursor::new(Vec::new()),
                crate::access::Json::new(v),
                &q,
                &docs,
            )
            .unwrap()
            .into_inner()
        };
        let steps = serde_json::json!([{"name": "b", "value": 1.5}, {"name": "a", "value": 2.5}]);
        let sorted = serde_json::json!({
            "counts": {"a": 1, "é": 3, "z": 2},
            "names": {"k": "v", "l": "w"},
            "groups": {"g": [1, 2], "h": []},
            "steps": steps
        });
        let inserted = serde_json::json!({
            "counts": {"z": 2, "é": 3, "a": 1},
            "names": {"l": "w", "k": "v"},
            "groups": {"h": [], "g": [1, 2]},
            "steps": steps
        });
        let file = bytes(&sorted);
        assert_eq!(bytes(&inserted), file);
        crate::r8d::Reader::open(std::io::Cursor::new(file.clone())).unwrap();
        let hash = |v: &serde_json::Value| {
            crate::hash::content_hash(
                crate::access::Json::new(v),
                &q,
                &docs,
                &crate::hash::HashOptions::default(),
            )
        };
        assert_eq!(hash(&inserted), hash(&sorted));
        // An index map's order is its value's.
        let mut reordered = sorted.clone();
        reordered["steps"] =
            serde_json::json!([{"name": "a", "value": 2.5}, {"name": "b", "value": 1.5}]);
        assert_ne!(bytes(&reordered), file);
    }

    #[test]
    fn a_file_replaces_another_and_a_failed_write_leaves_it() {
        use std::fs;
        let dir = std::env::temp_dir().join(format!("r8d-test-{}", std::process::id()));
        fs::create_dir_all(&dir).unwrap();
        let path = dir.join("x.r8d");
        fs::write(&path, b"before").unwrap();
        let (file, new) = Replacement::open(&path, true).unwrap();
        assert!(
            new.path()
                .file_name()
                .unwrap()
                .to_string_lossy()
                .starts_with(".x.r8d.")
        );
        drop(file);
        // A file of the same process and `k` exists: the next `k` is taken.
        let (_, next) = Replacement::open(&path, true).unwrap();
        assert_ne!(new.path(), next.path());
        let (a, b) = (new.path().to_path_buf(), next.path().to_path_buf());
        drop(new);
        drop(next);
        assert!(!a.exists() && !b.exists());
        assert_eq!(fs::read(&path).unwrap(), b"before");
        assert_eq!(
            Replacement::open(&path, false)
                .map(|_| ())
                .map_err(R8dError::from),
            Err(R8dError::Exists)
        );
        assert_eq!(
            super::super::open_file(&dir).err(),
            Some(R8dError::NotFile(true))
        );
        // A write's failure is `file_not_written`, with its reason.
        let into_directory = R8dError::from(WriteError::NotFile(dir.clone()));
        assert_eq!(into_directory.code(), "file_not_written");
        assert_eq!(
            into_directory.text("`out`", &crate::problem::RSyntax),
            format!("`out` is not written: {}.", crate::file::NOT_A_FILE)
        );
        let missing = R8dError::from(WriteError::Io(
            path.clone(),
            "No such file or directory".into(),
        ));
        assert_eq!(missing.code(), "file_not_written");
        assert_eq!(super::super::open_file(&path).err(), Some(R8dError::Magic));
        fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn a_path_is_a_json_pointer() {
        let path = [Step::Name("a/b"), Step::Index(3), Step::Key("k~".into())];
        assert_eq!(pointer(&path), "/a~1b/3/k~0");
        assert_eq!(place_of(&[]), "the value");
        assert_eq!(column_place(&[], "id"), "column `id`");
    }
}
