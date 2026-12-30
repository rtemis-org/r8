//! The walk of a file's description by its type: at [`super::Reader::open`],
//! the check of every node and of each buffer's length ([`check`]), and at a
//! read, the build of the value by the host's [`Build`] ([`build`]).

use std::collections::{BTreeMap, BTreeSet};
use std::path::Path;
use std::sync::LazyLock;

use super::files;
use super::read::{Cells, Place, ReadSeek, Source};
use super::write::nests;
use super::{
    ABSENT, Buffer, Column, Contents, Form, MISSING, Nest, PRESENT, R8dError, Stated, Step,
    TableContents, footer_error, is_scalar, pointer, table_columns,
};
use crate::file_value::{OwnedDirectory, OwnedFile};
use crate::ir::{Column as ColumnDecl, FieldDef, FieldType, TypeDef};
use crate::metadata::{ColumnKind, TableMetadata};
use crate::name::QualifiedName;
use crate::record::R;
use crate::rules::TypeLookup;
use crate::validate::MAX_NESTING;

/// A host's builder of the value that a `.r8d` file holds, which the read
/// walks by its type ([`super::Reader::build`]). Each method makes one host
/// value and returns a handle of it; the walk gives each handle back once,
/// to a later method or as the value read, in the reverse order of their
/// making, so that a host that protects its values on a stack, as R does,
/// protects each until it is given back. A container is made first and then
/// filled ([`Build::list`], [`Build::put`]), so a host holds one handle of
/// each level of the value.
pub trait Build {
    /// A handle of a host value.
    type Value;

    /// An absent value: a host-only field, or the absent names of a
    /// dimension.
    fn absent(&mut self) -> Result<Self::Value, R8dError>;

    /// The missing value of `ft`, an atomic type that admits it, such as R's typed `NA`.
    fn missing(&mut self, ft: &FieldType) -> Result<Self::Value, R8dError>;

    /// A vector of a column kind: a value of a scalar type, a `type_vec()`
    /// of one, a factor, the values of a `type_btree_map()` of a scalar type,
    /// the cells of a matrix, an array, or a column, and the row indices,
    /// the offsets, and the values of a sparse matrix; read through `cells`.
    fn vector(&mut self, cells: Cells<'_>) -> Result<Self::Value, R8dError>;

    /// A raw vector, read through `cells`.
    fn raw(&mut self, cells: Cells<'_>) -> Result<Self::Value, R8dError>;

    /// The names of a map's keys or of a dimension of a matrix, read through
    /// `cells`.
    fn names(&mut self, cells: Cells<'_>) -> Result<Self::Value, R8dError>;

    /// A list of `n` elements, which [`Build::put`] fills: a `type_vec()` of
    /// another type than a scalar, a struct's or an enum value's fields, a
    /// map's values, or a table's columns.
    fn list(&mut self, n: usize) -> Result<Self::Value, R8dError>;

    /// Puts `x` at position `i` of `list`.
    fn put(&mut self, list: &mut Self::Value, i: usize, x: Self::Value) -> Result<(), R8dError>;

    /// A map of the type `ft` from its keys and its values: a vector for a
    /// `type_btree_map()` of a scalar type, and a list otherwise.
    fn map(
        &mut self,
        ft: &FieldType,
        keys: Self::Value,
        values: Self::Value,
    ) -> Result<Self::Value, R8dError>;

    /// A matrix or an array from its cells, its extents, and the names of
    /// its dimensions, a list of an absent value or names for each.
    fn dense(
        &mut self,
        data: Self::Value,
        shape: &[u64],
        dimnames: Option<Self::Value>,
    ) -> Result<Self::Value, R8dError>;

    /// A sparse matrix in compressed sparse column form from its extents, its
    /// row indices and column offsets, vectors of integers from 0, its values,
    /// and the names of its dimensions, as [`Build::dense`] takes them.
    fn sparse(
        &mut self,
        shape: [u64; 2],
        indices: Self::Value,
        indptr: Self::Value,
        data: Self::Value,
        dimnames: Option<Self::Value>,
    ) -> Result<Self::Value, R8dError>;

    /// A table from the list of its columns, in order.
    fn table(
        &mut self,
        table: TableNode<'_>,
        columns: Self::Value,
    ) -> Result<Self::Value, R8dError>;

    /// A value of the struct or the enum `name`, of the variant `variant`
    /// for an enum, from the list of its fields in declared order. A host
    /// builds a type stored in Rust from them through the type's codec
    /// ([`crate::abi::Codec`]).
    fn record(
        &mut self,
        name: &QualifiedName,
        variant: Option<&str>,
        fields: Self::Value,
    ) -> Result<Self::Value, R8dError>;

    /// A value of `type_semi_structured()`: a literal of the seven kinds in its stored
    /// form ([`crate::semi_structured::check_literal`]).
    fn semi_structured(&mut self, value: crate::ir::Literal) -> Result<Self::Value, R8dError>;

    /// A file. The default refuses it, for a host that has no class for one.
    fn file(&mut self, ft: &FieldType, value: OwnedFile) -> Result<Self::Value, R8dError> {
        let _ = value;
        Err(no_value(ft))
    }

    /// A directory, as [`Build::file()`] takes a file.
    fn directory(
        &mut self,
        ft: &FieldType,
        value: OwnedDirectory,
    ) -> Result<Self::Value, R8dError> {
        let _ = value;
        Err(no_value(ft))
    }

    /// The value `value` of the concrete type `name` that a field of the type
    /// `ft`, a `type_dyn()` or a `type_subtype()`, holds. A host whose values
    /// carry no name of their type, as a JSON document, adds the name here;
    /// the default returns `value`.
    fn concrete(
        &mut self,
        ft: &FieldType,
        name: &QualifiedName,
        value: Self::Value,
    ) -> Result<Self::Value, R8dError> {
        let _ = (ft, name);
        Ok(value)
    }
}

fn no_value(ft: &FieldType) -> R8dError {
    let f = crate::ir::files::no_value(ft);
    R8dError::Build(f.code, f.message().into_owned())
}

/// A table of a file, as [`Build::table`] receives it.
pub struct TableNode<'t> {
    /// The table's named type; `None` for a field of `type_table()` or
    /// `type_table_of()`.
    pub name: Option<&'t QualifiedName>,
    /// The number of rows.
    pub rows: u64,
    /// The columns, in order.
    pub columns: &'t [Column],
    /// The table's metadata.
    pub metadata: &'t TableMetadata,
}

/// The builder of the walk at [`super::Reader::open`], which makes nothing.
struct Check;

impl Build for Check {
    type Value = ();
    fn absent(&mut self) -> Result<(), R8dError> {
        Ok(())
    }
    fn missing(&mut self, _: &FieldType) -> Result<(), R8dError> {
        Ok(())
    }
    fn vector(&mut self, _: Cells<'_>) -> Result<(), R8dError> {
        Ok(())
    }
    fn raw(&mut self, _: Cells<'_>) -> Result<(), R8dError> {
        Ok(())
    }
    fn names(&mut self, _: Cells<'_>) -> Result<(), R8dError> {
        Ok(())
    }
    fn list(&mut self, _: usize) -> Result<(), R8dError> {
        Ok(())
    }
    fn put(&mut self, _: &mut (), _: usize, _: ()) -> Result<(), R8dError> {
        Ok(())
    }
    fn map(&mut self, _: &FieldType, _: (), _: ()) -> Result<(), R8dError> {
        Ok(())
    }
    fn dense(&mut self, _: (), _: &[u64], _: Option<()>) -> Result<(), R8dError> {
        Ok(())
    }
    fn sparse(&mut self, _: [u64; 2], _: (), _: (), _: (), _: Option<()>) -> Result<(), R8dError> {
        Ok(())
    }
    fn table(&mut self, _: TableNode<'_>, _: ()) -> Result<(), R8dError> {
        Ok(())
    }
    fn record(&mut self, _: &QualifiedName, _: Option<&str>, _: ()) -> Result<(), R8dError> {
        Ok(())
    }
    fn semi_structured(&mut self, _: crate::ir::Literal) -> Result<(), R8dError> {
        Ok(())
    }
    fn file(&mut self, _: &FieldType, _: OwnedFile) -> Result<(), R8dError> {
        Ok(())
    }
    fn directory(&mut self, _: &FieldType, _: OwnedDirectory) -> Result<(), R8dError> {
        Ok(())
    }
}

/// The type of the row indices and the offsets of a sparse matrix.
static INTEGER: LazyLock<FieldType> = LazyLock::new(|| FieldType::Integer(Default::default()));

/// The type of the names of a map's keys and of a dimension.
static CHARACTER: LazyLock<FieldType> = LazyLock::new(|| FieldType::Character(Default::default()));

/// What the walk of [`check`] finds in a description.
pub(super) struct Checked {
    /// The concrete types, in the order of their qualified names.
    pub(super) concrete: Vec<QualifiedName>,
    /// The table of a value of a table type.
    pub(super) table: Option<TableContents>,
    /// The traits that the types of `type_dyn()` values implement.
    pub(super) stated: Vec<Stated>,
    /// The struct of each `type_subtype()` field that holds a value, and the
    /// type of the value.
    pub(super) subtypes: Vec<(QualifiedName, QualifiedName)>,
    /// The structs of which the value holds a value.
    pub(super) structs: BTreeSet<QualifiedName>,
    /// The number of bytes after the value's description, the lists of the
    /// structs' ancestors.
    pub(super) rest: usize,
}

/// Walks the description of `contents` without a source of cells: checks
/// each node, each buffer's length, and that the description meets every
/// buffer. Returns what the walk meets, the concrete types in the order of
/// their qualified names.
pub(super) fn check(contents: &Contents) -> Result<Checked, R8dError> {
    let mut b = Check;
    let mut w = Walk::new(contents, None, &mut b);
    w.root()?;
    if w.next != contents.slots.len() {
        return Err(footer_error(format!(
            "it states {} buffers, and its value holds {}",
            contents.slots.len(),
            w.next
        )));
    }
    Ok(Checked {
        concrete: w.concrete.into_values().collect(),
        table: w.root_table,
        stated: w.stated,
        subtypes: w.subtypes,
        structs: w.structs,
        rest: w.r.b.len(),
    })
}

/// Builds the value of `contents` with `b`, reading the cells from `source`.
pub(super) fn build<B: Build>(
    contents: &Contents,
    source: &mut dyn ReadSeek,
    stage: &mut Vec<u8>,
    folder: Option<&Path>,
    b: &mut B,
) -> Result<B::Value, R8dError> {
    let mut w = Walk::new(contents, Some((source, stage)), b);
    w.folder = folder;
    w.root()
}

/// The least number of bytes of the node of an item of `ft` in a list or a map
/// ([`Walk::item()`]), by which a count of items is checked against the bytes
/// that remain before anything is allocated; at least 1.
fn least_bytes(ft: &FieldType, lookup: &dyn TypeLookup, depth: u32) -> usize {
    let least = match ft {
        FieldType::Logical | FieldType::Character(_) => 1,
        FieldType::Integer(_) | FieldType::Position => 4,
        FieldType::Double(_) | FieldType::CivilDatetime => 8,
        FieldType::Date | FieldType::Posixct { .. } => 5,
        FieldType::PosixctOpen { .. } => 6,
        FieldType::File { .. } => files::LEAST_FILE,
        FieldType::Directory { .. } => files::LEAST_DIRECTORY,
        FieldType::Named { name } if depth < 8 => match lookup.find(name) {
            Some(TypeDef::Struct(s)) => s
                .fields
                .iter()
                .map(|f| least_bytes(&f.ty, lookup, depth + 1))
                .sum(),
            _ => 1,
        },
        _ => 1,
    };
    least.max(1)
}

/// The walk of a description.
struct Walk<'w, 'b, B: Build> {
    r: R<'w>,
    contents: &'w Contents,
    /// The position of the next buffer.
    next: usize,
    depth: u32,
    path: Vec<Step<'w>>,
    source: Option<(&'b mut dyn ReadSeek, &'b mut Vec<u8>)>,
    concrete: BTreeMap<String, QualifiedName>,
    stated: Vec<Stated>,
    subtypes: Vec<(QualifiedName, QualifiedName)>,
    structs: BTreeSet<QualifiedName>,
    root_table: Option<TableContents>,
    /// The folder of the `.r8d` file, from which a relative path counts.
    folder: Option<&'b Path>,
    b: &'b mut B,
}

impl<B: Build> Nest for Walk<'_, '_, B> {
    fn depth(&mut self) -> &mut u32 {
        &mut self.depth
    }

    fn too_deep(&self) -> R8dError {
        self.bad(format!("nests deeper than {MAX_NESTING} levels"))
    }
}

impl<'w, 'b, B: Build> Walk<'w, 'b, B> {
    fn new(
        contents: &'w Contents,
        source: Option<(&'b mut dyn ReadSeek, &'b mut Vec<u8>)>,
        b: &'b mut B,
    ) -> Self {
        Walk {
            r: R {
                b: &contents.description,
                depth: 0,
            },
            contents,
            next: 0,
            depth: 0,
            path: Vec::new(),
            source,
            concrete: BTreeMap::new(),
            stated: Vec::new(),
            subtypes: Vec::new(),
            structs: BTreeSet::new(),
            root_table: None,
            folder: None,
            b,
        }
    }

    fn root(&mut self) -> Result<B::Value, R8dError> {
        let q = &self.contents.type_name;
        self.nest(|w| w.named_type(q))
    }

    /// An error of the description at the value walked.
    fn bad(&self, why: impl Into<String>) -> R8dError {
        R8dError::Cells(super::place_of(&self.path), why.into())
    }

    fn fault(&self, e: files::Fault) -> R8dError {
        match e {
            files::Fault::Record(e) => e.into(),
            files::Fault::Rule(why) => self.bad(why),
        }
    }

    /// Runs `f` at the value one step below.
    fn at<T>(
        &mut self,
        step: Step<'w>,
        f: impl FnOnce(&mut Self) -> Result<T, R8dError>,
    ) -> Result<T, R8dError> {
        self.path.push(step);
        let out = f(self);
        self.path.pop();
        out
    }

    /// A count of cells, checked against the buffer that holds them.
    fn count(&mut self) -> Result<u64, R8dError> {
        Ok(self.r.uv()?)
    }

    /// A count of nodes of `ft`, checked against the bytes that remain.
    fn count_nodes(&mut self, ft: &FieldType) -> Result<usize, R8dError> {
        let least = least_bytes(ft, &self.contents.lookup, 0);
        Ok(self.r.len(least)?)
    }

    fn node(&mut self, ft: &'w FieldType) -> Result<B::Value, R8dError> {
        crate::progress::tick();
        if nests(ft) {
            self.nest(|w| w.node_of(ft))
        } else {
            self.node_of(ft)
        }
    }

    /// The node of an item of a list or a map: a node of no bytes is the
    /// byte 0.
    fn item(&mut self, ft: &'w FieldType) -> Result<B::Value, R8dError> {
        let left = self.r.b.len();
        let x = self.node(ft)?;
        if self.r.b.len() == left {
            match self.r.u8()? {
                0 => {}
                b => {
                    return Err(self.bad(format!("holds the byte {b} for a value without fields")));
                }
            }
        }
        Ok(x)
    }

    /// A file or a directory. A function of its own, so that the frame of each level of a
    /// nested value holds none of it.
    #[inline(never)]
    fn files(&mut self, ft: &FieldType) -> Result<B::Value, R8dError> {
        let (r, folder) = (&mut self.r, self.folder);
        if let FieldType::File { .. } = ft {
            let x = files::r_file(r, folder).map_err(|e| self.fault(e))?;
            return self.b.file(ft, x);
        }
        let x = files::r_directory(r, folder).map_err(|e| self.fault(e))?;
        self.b.directory(ft, x)
    }

    fn node_of(&mut self, ft: &'w FieldType) -> Result<B::Value, R8dError> {
        match ft {
            FieldType::AllowMissing { inner } if inner.is_factor() => self.node_of(inner),
            FieldType::Option { inner } | FieldType::AllowMissing { inner } => {
                let is_option = matches!(ft, FieldType::Option { .. });
                // One byte states both that a value is there and that it is not missing.
                let missing = if is_option { inner } else { ft };
                match self.r.u8()? {
                    ABSENT if is_option => self.b.absent(),
                    PRESENT if matches!(**inner, FieldType::HostClass { .. }) => {
                        Err(self.bad("holds a host-only value, which a file does not hold"))
                    }
                    PRESENT if missing.is_missing_whole() => self.node(missing.split_missing().0),
                    PRESENT => self.node(inner),
                    MISSING if missing.is_missing_whole() => self.b.missing(missing),
                    b => Err(self.bad(format!(
                        "holds the byte {b} for the presence of an optional value"
                    ))),
                }
            }
            FieldType::HostClass { .. } => self.b.absent(),
            FieldType::File { .. } | FieldType::Directory { .. } => self.files(ft),
            _ if is_scalar(ft) => self.scalar(ft),
            FieldType::Raw => {
                let n = self.count()?;
                self.buffer(
                    Buffer::Bytes,
                    false,
                    n,
                    ft,
                    Form::of(ColumnKind::Logical),
                    |b, c| b.raw(c),
                )
            }
            FieldType::Factor { .. } | FieldType::FactorOpen { .. } => {
                let n = self.count()?;
                let kind = ColumnKind::of(ft).expect("a factor");
                let form = Form::of(kind);
                let (buffer, zone) = Buffer::of(form, ft);
                self.buffer(buffer, zone, n, ft, form, |b, c| b.vector(c))
            }
            FieldType::Vec { element, .. } => {
                if is_scalar(element) {
                    let n = self.count()?;
                    return self.vector(element, n);
                }
                let n = self.count_nodes(element)?;
                let mut list = self.b.list(n)?;
                for i in 0..n {
                    let x = self.at(Step::Index(i), |w| w.item(element))?;
                    self.b.put(&mut list, i, x)?;
                }
                Ok(list)
            }
            FieldType::BtreeMap { value, .. } => self.map(ft, value, false),
            FieldType::IndexMap { value, .. } => self.map(ft, value, true),
            // The literal codec, restricted to the seven kinds.
            FieldType::SemiStructured => {
                use crate::record::RecordError as E;
                let l = crate::record::r_self_describing(&mut self.r).map_err(|e| match e {
                    E::Number(x) => self.bad(format!(
                        "holds the double {x}, outside the finite doubles of type_semi_structured()"
                    )),
                    E::Key(k) => self.bad(format!(
                        "holds the name `{k}` of a map repeated or out of code-point order"
                    )),
                    e => e.into(),
                })?;
                crate::semi_structured::check_literal(&l).map_err(|why| self.bad(why))?;
                self.b.semi_structured(l)
            }
            FieldType::Matrix { element, .. } => self.dense(element, Some(2)),
            FieldType::Array { element, .. } => self.dense(element, None),
            FieldType::MatrixOf { of } => {
                let element = match self.contents.lookup.find(of) {
                    Some(TypeDef::Struct(s)) => s.fields.first().map(|f| &f.ty),
                    _ => None,
                };
                match element {
                    Some(e) => self.dense(e, Some(2)),
                    None => Err(self.bad(format!(
                        "is a matrix of `{of}`, which is not a struct of fields"
                    ))),
                }
            }
            FieldType::SparseMatrix { element, .. } => self.sparse(element),
            FieldType::Table { columns, open, .. } => self.table(None, columns, *open),
            FieldType::TableOf { of } => match self.contents.lookup.find(of) {
                Some(TypeDef::Struct(s)) => self.table(None, &s.fields, false),
                _ => Err(self.bad(format!("is a table of `{of}`, which is not a struct"))),
            },
            FieldType::Named { name } => self.named_type(name),
            FieldType::Dyn { .. } | FieldType::Subtype { .. } => {
                let k = self.r.uv()?;
                let contents = self.contents;
                let Some((q, def)) = usize::try_from(k)
                    .ok()
                    .and_then(|k| contents.declarations.get(k))
                else {
                    return Err(self.bad(format!(
                        "names the declaration at position {k}, and the file holds {}",
                        contents.declarations.len()
                    )));
                };
                if matches!(ft, FieldType::Subtype { .. }) && !matches!(def, TypeDef::Struct(_)) {
                    return Err(self.bad(format!("is a value of `{q}`, which is not a struct")));
                }
                self.concrete
                    .entry(q.to_string())
                    .or_insert_with(|| q.clone());
                match ft {
                    FieldType::Dyn { r#trait, .. } => {
                        let stated = Stated {
                            r#trait: r#trait.clone(),
                            ty: q.clone(),
                        };
                        if !self.stated.contains(&stated) {
                            self.stated.push(stated);
                        }
                    }
                    FieldType::Subtype { of } => {
                        if !self.subtypes.iter().any(|(b, t)| b == of && t == q) {
                            self.subtypes.push((of.clone(), q.clone()));
                        }
                    }
                    _ => unreachable!("a field of a concrete type"),
                }
                let v = self.named_type(q)?;
                self.b.concrete(ft, q, v)
            }
            FieldType::Logical
            | FieldType::Integer(_)
            | FieldType::Position
            | FieldType::Double(_)
            | FieldType::Character(_)
            | FieldType::Date
            | FieldType::Posixct { .. }
            | FieldType::PosixctOpen { .. }
            | FieldType::CivilDatetime => unreachable!("a scalar, read above"),
        }
    }

    /// The next buffer, of `n` cells of the buffer `buffer`, whose prefix
    /// holds a zone where `zone`, of the element type `ty` and the form
    /// `form`, given to `f` with the builder.
    #[allow(clippy::too_many_arguments)]
    fn buffer<T>(
        &mut self,
        buffer: Buffer,
        zone: bool,
        n: u64,
        ty: &FieldType,
        form: Form,
        f: impl FnOnce(&mut B, Cells<'_>) -> Result<T, R8dError>,
    ) -> Result<T, R8dError> {
        self.buffer_at(buffer, zone, n, ty, form, None, f)
    }

    /// [`Walk::buffer`] of a column `column` of a table.
    #[allow(clippy::too_many_arguments)]
    fn buffer_at<T>(
        &mut self,
        buffer: Buffer,
        zone: bool,
        n: u64,
        ty: &FieldType,
        form: Form,
        column: Option<&str>,
        f: impl FnOnce(&mut B, Cells<'_>) -> Result<T, R8dError>,
    ) -> Result<T, R8dError> {
        let place = match column {
            Some(c) if self.path.is_empty() => Place::Column(c),
            Some(c) => Place::TableColumn(c, &self.path),
            None => Place::At(&self.path),
        };
        let Some(&slot) = self.contents.slots.get(self.next) else {
            return Err(footer_error(format!(
                "it states {} buffers, and its value holds more",
                self.contents.slots.len()
            )));
        };
        if !buffer.fits(slot.len, n, zone) {
            return Err(footer_error(format!(
                "the buffer of {} holds {} bytes, which {n} cells of its form do not fill",
                place.text(),
                slot.len
            )));
        }
        let len = usize::try_from(n)
            .map_err(|_| footer_error(format!("{} states {n} cells", place.text())))?;
        self.next += 1;
        let source = match &mut self.source {
            Some((src, stage)) => Source::Buffer {
                src: &mut **src,
                stage,
                slot,
            },
            None => Source::None,
        };
        let cells = Cells {
            ty,
            form,
            buffer,
            len,
            zone_prefix: zone,
            scalar: false,
            place,
            source,
        };
        f(self.b, cells)
    }

    /// The form of a vector of a date or a date-time of the element type
    /// `ty`, a byte; the form of its kind otherwise.
    fn form(&mut self, ty: &FieldType) -> Result<Form, R8dError> {
        let kind = super::kind_of(ty).expect("a scalar type");
        if !Form::states_form(kind) {
            return Ok(Form::of(kind));
        }
        let b = self.r.u8()?;
        let form = Form::of_byte(b).filter(|f| f.kind == kind).ok_or_else(|| {
            self.bad(format!("holds the byte {b} as the form of {}", kind.noun()))
        })?;
        if form.zone_unstated
            && !matches!(
                ty.present(),
                FieldType::Posixct { zone: None, .. } | FieldType::PosixctOpen { .. }
            )
        {
            return Err(self.bad("states that its vector states no zone, and its type states one"));
        }
        Ok(form)
    }

    /// A vector of `n` cells of the scalar type `element`: its form, and its
    /// buffer.
    fn vector(&mut self, element: &FieldType, n: u64) -> Result<B::Value, R8dError> {
        let form = self.form(element)?;
        let (buffer, zone) = Buffer::of(form, element);
        self.buffer(buffer, zone, n, element, form, |b, c| b.vector(c))
    }

    /// A value of a scalar type: its form, its zone, and its cell, in the
    /// description.
    fn scalar(&mut self, ft: &FieldType) -> Result<B::Value, R8dError> {
        let form = self.form(ft)?;
        let zone = match ft {
            FieldType::PosixctOpen { .. } => {
                let z = self.r.str()?;
                if form.zone_unstated && !z.is_empty() {
                    return Err(self.bad(format!(
                        "states that its vector states no zone, and holds the zone {}",
                        crate::problem::neutral_string(z)
                    )));
                }
                if !z.is_empty() && !crate::zone::is_known(z) {
                    return Err(R8dError::Zone(super::place_of(&self.path), z.to_string()));
                }
                Some(z)
            }
            _ => None,
        };
        let (buffer, _) = Buffer::of(form, ft);
        let source = if form.kind == ColumnKind::Character {
            let s = self.r.str()?;
            if s.contains('\0') {
                return Err(self.bad("holds a string with the character NUL"));
            }
            Source::Text(s)
        } else {
            let (bytes, rest) = self
                .r
                .b
                .split_at_checked(buffer.width() as usize)
                .ok_or(crate::record::RecordError::Truncated)?;
            self.r.b = rest;
            match buffer {
                Buffer::Logical if bytes[0] > 2 => {
                    return Err(self.bad(format!("holds the byte {} as a logical", bytes[0])));
                }
                Buffer::Int64 => {
                    let m = i64::from_le_bytes(bytes.try_into().expect("8 bytes"));
                    if m != i64::MIN && m.abs() > crate::access::POSIXCT_MICROS {
                        return Err(self.bad(format!(
                            "holds {m} microseconds, beyond the range of a civil date-time"
                        )));
                    }
                }
                _ => {}
            }
            Source::Cell { bytes, zone }
        };
        let cells = Cells {
            ty: ft,
            form,
            buffer,
            len: 1,
            zone_prefix: false,
            scalar: true,
            place: Place::At(&self.path),
            source,
        };
        self.b.vector(cells)
    }

    /// A buffer of `n` names.
    fn names(&mut self, n: u64) -> Result<B::Value, R8dError> {
        self.buffer(
            Buffer::Names,
            false,
            n,
            &CHARACTER,
            Form::of(ColumnKind::Character),
            |b, c| b.names(c),
        )
    }

    /// A map: its length, its keys, and its values.
    fn map(
        &mut self,
        ft: &FieldType,
        value: &'w FieldType,
        ordered: bool,
    ) -> Result<B::Value, R8dError> {
        let n = self.count()?;
        let keys = self.names(n)?;
        let values = if !ordered && is_scalar(value) {
            self.vector(value, n)?
        } else {
            let least = least_bytes(value, &self.contents.lookup, 0) as u64;
            if n > self.r.b.len() as u64 / least {
                return Err(crate::record::RecordError::Truncated.into());
            }
            let n = n as usize;
            let mut list = self.b.list(n)?;
            for i in 0..n {
                let x = self.at(Step::Index(i), |w| w.item(value))?;
                self.b.put(&mut list, i, x)?;
            }
            list
        };
        self.b.map(ft, keys, values)
    }

    /// A matrix or an array: its extents, its cells, and the names of its
    /// dimensions.
    fn dense(&mut self, element: &FieldType, rank: Option<usize>) -> Result<B::Value, R8dError> {
        let rank = match rank {
            Some(r) => r,
            None => self.r.len(1)?,
        };
        let mut shape = Vec::with_capacity(rank);
        for _ in 0..rank {
            shape.push(self.r.uv()?);
        }
        let Some(n) = shape.iter().try_fold(1u64, |a, &e| a.checked_mul(e)) else {
            return Err(self.bad("states extents whose product exceeds a count of cells"));
        };
        if !is_scalar(element) {
            return Err(self.bad("is a matrix of a type that a `.r8d` file does not hold"));
        }
        let data = self.vector(element, n)?;
        let dimnames = self.dimnames(&shape)?;
        self.b.dense(data, &shape, dimnames)
    }

    /// The names of the dimensions of the extents `shape`, a list of an absent
    /// value or names for each; `None` where none has names.
    fn dimnames(&mut self, shape: &[u64]) -> Result<Option<B::Value>, R8dError> {
        Ok(match self.r.u8()? {
            0 => None,
            1 => {
                let mut list = self.b.list(shape.len())?;
                let mut any = false;
                for (k, &extent) in shape.iter().enumerate() {
                    let x = match self.r.u8()? {
                        0 => self.b.absent()?,
                        1 => {
                            any = true;
                            self.names(extent)?
                        }
                        b => {
                            return Err(self.bad(format!(
                                "holds the byte {b} for the names of dimension {}",
                                k + 1
                            )));
                        }
                    };
                    self.b.put(&mut list, k, x)?;
                }
                if !any {
                    return Err(self.bad("states names of its dimensions, and holds none"));
                }
                Some(list)
            }
            b => {
                return Err(self.bad(format!(
                    "holds the byte {b} for the names of its dimensions"
                )));
            }
        })
    }

    /// A sparse matrix: its extents, the number of its values, its three
    /// buffers, and the names of its dimensions.
    fn sparse(&mut self, element: &FieldType) -> Result<B::Value, R8dError> {
        let nrow = self.r.uv()?;
        let ncol = self.r.uv()?;
        let nnz = self.count()?;
        let Some(offsets) = ncol.checked_add(1) else {
            return Err(self.bad(format!("states {ncol} columns")));
        };
        if !is_scalar(element) {
            return Err(self.bad("is a sparse matrix of a type that a `.r8d` file does not hold"));
        }
        let int = Form::of(ColumnKind::Integer);
        let indices = self.buffer(Buffer::Int32, false, nnz, &INTEGER, int, |b, c| b.vector(c))?;
        let indptr = self.buffer(Buffer::Int32, false, offsets, &INTEGER, int, |b, c| {
            b.vector(c)
        })?;
        let data = self.vector(element, nnz)?;
        let dimnames = self.dimnames(&[nrow, ncol])?;
        self.b.sparse([nrow, ncol], indices, indptr, data, dimnames)
    }

    /// A table: its rows, its columns' names and forms, its metadata, and a
    /// buffer for each column.
    fn table<C: ColumnDecl>(
        &mut self,
        name: Option<&'w QualifiedName>,
        declared: &[C],
        _open: bool,
    ) -> Result<B::Value, R8dError> {
        let rows = self.r.uv()?;
        let columns = self.r.seq(2, |r| {
            let name = r.str()?.to_string();
            let b = r.u8()?;
            let form = Form::of_byte(b).ok_or(crate::record::RecordError::Tag("column form", b))?;
            Ok((name, form))
        })?;
        let metadata = crate::record::r_table_metadata(&mut self.r, columns.len())?;
        let what = name.map_or("its table type".to_string(), |q| format!("`{q}`"));
        let subject = if self.path.is_empty() {
            "its table".to_string()
        } else {
            format!("the table at `{}`", pointer(&self.path))
        };
        let columns = table_columns(
            declared,
            &what,
            &subject,
            rows,
            columns,
            &metadata,
            Some((&self.contents.slots, self.next)),
        )?;
        let mut list = self.b.list(columns.len())?;
        for (j, c) in columns.iter().enumerate() {
            let x = self.buffer_at(
                c.buffer,
                c.zone,
                rows,
                &c.ty,
                c.form,
                Some(&c.name),
                |b, cells| b.vector(cells),
            )?;
            self.b.put(&mut list, j, x)?;
        }
        let out = self.b.table(
            TableNode {
                name,
                rows,
                columns: &columns,
                metadata: &metadata,
            },
            list,
        )?;
        if self.path.is_empty() && self.depth == 1 {
            self.root_table = Some(TableContents {
                rows,
                columns,
                metadata,
            });
        }
        Ok(out)
    }

    /// A value of the named type `q`.
    fn named_type(&mut self, q: &'w QualifiedName) -> Result<B::Value, R8dError> {
        let contents = self.contents;
        let Some(def) = contents.lookup.find(q) else {
            return Err(footer_error(format!("its declarations do not hold `{q}`")));
        };
        match def {
            TypeDef::Table(t) => self.table(Some(q), &t.columns, t.open),
            TypeDef::Struct(s) => {
                if !self.structs.contains(q) {
                    self.structs.insert(q.clone());
                }
                self.record(q, None, &s.fields)
            }
            TypeDef::Enum(e) => {
                let k = self.r.uv()?;
                let Some(v) = usize::try_from(k).ok().and_then(|k| e.variants.get(k)) else {
                    return Err(self.bad(format!(
                        "names the variant at position {k} of `{q}`, which declares {}",
                        e.variants.len()
                    )));
                };
                match v.content(&contents.lookup) {
                    Ok(held) => self.record(q, Some(v.name.as_str()), held.fields),
                    Err(of) => Err(self.bad(format!(
                        "is of the variant `{}` of `{q}`, which holds `{of}`, not a struct",
                        v.name
                    ))),
                }
            }
        }
    }

    /// A struct's or an enum value's fields, then the value.
    fn record(
        &mut self,
        q: &'w QualifiedName,
        variant: Option<&'w str>,
        fields: &'w [FieldDef],
    ) -> Result<B::Value, R8dError> {
        let mut list = self.b.list(fields.len())?;
        for (i, f) in fields.iter().enumerate() {
            let x = self.at(Step::Name(f.name.as_str()), |w| w.node(&f.ty))?;
            self.b.put(&mut list, i, x)?;
        }
        self.b.record(q, variant, list)
    }
}
