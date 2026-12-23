//! The R8 data file, `.r8d`: the bodies of `r8write()` and `r8read()`.
//! `rtemis_r8::r8d` writes and reads the bytes, walks the value by its type,
//! checks them, and words the refusals and the message of a read; this module
//! gives it the R value, and builds the R value of a file
//! ([`rtemis_r8::r8d::Build`]): each vector in the stored form of its type,
//! and each value of a named type under the declarations that it is read by.
//! It also gives `r8write_rds()`, which writes through R's connections, the
//! new file of its write and its place (`rtemis_r8::file`), and words the
//! message of each write.
//!
//! spec: R8/r8d#files-in-r

use std::collections::HashMap;
use std::io::{Read, Seek};
use std::path::Path;
use std::sync::Arc;
use std::time::Instant;

use extendr_api::prelude::*;
use extendr_api::{Result, SEXP};
use extendr_ffi::{
    INTEGER, LOGICAL, R_NaString, R_NilValue, R_PreserveObject, R_ReleaseObject, R_xlen_t, RAW,
    REAL, Rf_allocVector, Rf_coerceVector, Rf_protect, Rf_setAttrib, Rf_unprotect, SET_STRING_ELT,
    SET_VECTOR_ELT, SEXPTYPE, STRING_ELT, TYPEOF, VECTOR_ELT,
};
use rtemis_r8::access::{base64_decode, base64_encode};
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::diagnostic::call::{call, reference};
use rtemis_r8::diagnostic::facts::{Takes, WrongKind};
use rtemis_r8::diagnostic::messages::Message;
use rtemis_r8::diagnostic::relations::Relation;
use rtemis_r8::diagnostic::{Diagnostic, Object, Suggestion};
use rtemis_r8::file::{NotWritten, Replacement, WriteError};
use rtemis_r8::identity::Digest;
use rtemis_r8::ir::{FieldType, Literal, TypeDef};
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::r8d::{
    Buffer, Build, Cells, Contents, Descriptor, Differ, FileLookup, FileRefused, Found, R8dError,
    Reader, TableNode, TypeRefused, describe, key_message,
};
use rtemis_r8::rules::{DocumentSet, TypeLookup};
use rtemis_r8::table::extract::{ExtractCall, Rows, extract};

use crate::construct::{character, mkchar};
use crate::diagnostic::received_of;
use crate::rview::{
    RView, is_null, sexptype, sym_class, sym_dim, sym_dimnames, sym_levels, sym_names, sym_tzone,
};
use crate::table::refusal;

/// R's `NA_real_`.
const NA_REAL: f64 = f64::from_bits(rtemis_r8::abi::NA_DOUBLE_BITS);

/// The refusal of the file that R names `label`, of the code, the text, and
/// the suggestions of `e`.
fn file_refusal(e: &R8dError, label: &str) -> Robj {
    let file = format!("`{label}`");
    refusal(
        &FileRefused {
            error: e,
            file,
            descriptor: false,
        }
        .record(&RSyntax),
    )
}

/// The refusal of `x`, an object that is no R8 value, as an argument of
/// `r8write()`: a data frame and a named list are suggested as the raven of
/// their columns.
fn not_a_value(x: SEXP) -> Robj {
    let s = RSyntax;
    let received = received_of(x);
    let object = received.object;
    let mut d = WrongKind {
        argument: "x".to_string(),
        takes: Takes::Value,
        received,
    }
    .record(&s);
    let raven = match object {
        Object::Table => Some(call("R8::to_raven", &[("x", reference("x"))])),
        Object::List => Some(rtemis_r8::diagnostic::call::splice(
            "R8::Raven",
            reference("x"),
        )),
        _ => None,
    };
    if let Some(r) = raven {
        d.suggestions = vec![Suggestion::call(
            call("R8::write", &[("x", r), ("file", reference("file"))]),
            "writes a raven, an R8 table, of its columns",
        )];
    }
    refusal(&d)
}

/// Writes the R8 value `x` as the `.r8d` file `file`, under the declarations
/// that it was made under: the registered ones, or those that its identity
/// holds (`rtemis_r8::r8d::write_file()`). A new file in the directory of
/// `file` takes its place once written; a file at `file` is refused without
/// `overwrite` (`file_exists`), and a write that the file system refuses is
/// `file_not_written`. A value that a codec on which it depends refuses is not
/// written, since `r8read()` refuses it (`crate::value::refusal()`), with the
/// record of its other uses.
/// spec: R8/r8d#files-in-r
///
/// @param x An R8 value.
/// @param file Character: The path.
/// @param label Character: The file as the call gave it, which the message and
///   a refusal name.
/// @param overwrite Logical: Whether the write replaces a file at `file`.
/// @return `list(message = <file_written record>)`, or an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_write_r8d(x: Robj, file: &str, label: &str, overwrite: bool) -> Result<Robj> {
    let xs = unsafe { x.get() };
    let (Some(id), Some(name)) = (crate::value::id(xs), crate::value::type_name(xs)) else {
        return Ok(not_a_value(xs));
    };
    let Ok(q) = QualifiedName::parse(&name) else {
        return Ok(not_a_value(xs));
    };
    let made = match resolve_declarations(xs, id, &q) {
        Ok(m) => m,
        Err(e) => return Ok(file_refusal(&e, label)),
    };
    let lookup: &dyn TypeLookup = &made;
    crate::interrupt::interruptible_if(true, || {
        if let Some(d) = crate::value::refusal(xs) {
            return Ok(refusal(&d));
        }
        let written = crate::value::looking(|| {
            rtemis_r8::r8d::write_file(Path::new(file), RView::Whole(xs), &q, lookup, overwrite)
        });
        match written {
            Some(Ok(bytes)) => Ok(list!(message = write_message(xs, label, "r8d", bytes)).into()),
            Some(Err(e)) => Ok(file_refusal(&e, label)),
            None => Err(crate::interrupt::walk_ended()),
        }
    })
}

/// The record `file_written` of the write of `x` to the file `label` in
/// `format`, of `bytes` bytes (`rtemis_r8::file::write_message()`): a table by
/// its rows and columns, and any other object as the line Received describes
/// it.
fn write_message(x: SEXP, label: &str, format: &str, bytes: u64) -> List {
    let d = rtemis_r8::file::write_message(label, &received_of(x), format, bytes, None, &RSyntax);
    crate::diagnostic::record_r(&d)
}

/// The refusal of a write that does not write the file `label`
/// (`rtemis_r8::file::NotWritten`): `file_exists`, or `file_not_written`.
fn not_written(e: &WriteError, label: &str) -> Robj {
    let n = NotWritten::of(e, |_| label.to_string());
    refusal(&Diagnostic::condition(&n, &RSyntax))
}

/// The new file of a write that R writes through its own connections, for the
/// target `file`, after the check of the target
/// (`rtemis_r8::file::Replacement`): an empty file in the directory of `file`,
/// which R writes, gives to `r8_file_place()`, and removes where the write
/// fails.
///
/// @param file Character: The path of the target.
/// @param label Character: The file as the call gave it, which a refusal
///   names.
/// @param overwrite Logical: Whether the write replaces a file at `file`.
/// @return Character: The path of the new file, or an object of class
///   `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_file_new(file: &str, label: &str, overwrite: bool) -> Robj {
    match Replacement::open(Path::new(file), overwrite) {
        Ok((f, r)) => {
            drop(f);
            r.into_path().to_string_lossy().into_owned().into()
        }
        Err(e) => not_written(&e, label),
    }
}

/// Puts the new file `new` of `r8_file_new()`, which R wrote and closed, in
/// place of `file` (`rtemis_r8::file::place()`), and words the message of the
/// write of `x`. A place that fails removes `new` and leaves `file` as it was.
///
/// @param x The object written.
/// @param new Character: The path of the new file.
/// @param file Character: The path of the target.
/// @param label Character: The file as the call gave it, which the message and
///   a refusal name.
/// @param overwrite Logical: Whether the write replaces a file at `file`.
/// @param format Character: The format of the file, as the message names it,
///   such as `"rds"`.
/// @return `list(message = <file_written record>)`, or an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_file_place(
    x: Robj,
    new: &str,
    file: &str,
    label: &str,
    overwrite: bool,
    format: &str,
) -> Robj {
    match rtemis_r8::file::place(Path::new(new), Path::new(file), overwrite) {
        Ok(bytes) => {
            list!(message = write_message(unsafe { x.get() }, label, format, bytes)).into()
        }
        Err(e) => not_written(&e, label),
    }
}

/// The declarations that the value `xs` of `q`, whose identity is `id`, and
/// the values within it were made under: the registered ones, or those that
/// its identity holds. A value made under a declaration that this R8 does not
/// read is refused, and so is one that holds values of one type made under two
/// declarations, since a file holds one declaration of each type.
fn resolve_declarations(
    xs: SEXP,
    id: SEXP,
    q: &QualifiedName,
) -> std::result::Result<MadeUnder, R8dError> {
    let registry = crate::declare::registry().snapshot();
    // The declaration of a type binds the types that its fields name, and not
    // the concrete types of its `type_dyn()` and `type_subtype()` values, so
    // each value within a value of a type that reaches such a field is
    // compared with the registry too.
    let registered = crate::value::is_of_registered_declaration(id, q, &*registry);
    if registered && !registered_reaches_unnamed(q, &*registry) {
        return Ok(MadeUnder::registered(registry));
    }
    let within = crate::value::declarations_within(xs);
    if registered
        && within
            .as_ref()
            .is_some_and(|w| !w.iter().any(crate::value::Within::is_other))
    {
        return Ok(MadeUnder::registered(registry));
    }
    let Some(own) = crate::value::value_declarations(id) else {
        return Err(R8dError::unread_declaration(Some(q)));
    };
    let held = within.and_then(|w| {
        let docs: Option<Vec<_>> = w.iter().map(|w| w.declarations()).collect();
        Some((w, docs?))
    });
    let Some((within, docs)) = held else {
        return Err(R8dError::unread_declaration(None));
    };
    let mut made = MadeUnder {
        held: vec![own],
        registry,
    };
    made.held.extend(docs);
    if let Some(w) = within
        .iter()
        .find(|w| rtemis_r8::identity::declaration_hash(&w.q, &made) != w.hash)
    {
        return Err(R8dError::two_declarations(&w.q));
    }
    Ok(made)
}

/// Whether a value of the registered type `q` may hold a value of a type that
/// its declaration does not name (`rtemis_r8::identity::reach()`), at any
/// depth: decided once for a type and a generation of the registry, which
/// `registry` is.
fn registered_reaches_unnamed(q: &QualifiedName, registry: &dyn TypeLookup) -> bool {
    static CACHE: crate::construct::PerType<bool> = std::sync::OnceLock::new();
    crate::construct::per_type(&CACHE, q, || {
        rtemis_r8::identity::reach(q, registry).unnamed
    })
}

/// The declarations that a value and the values within it were made under:
/// the value's own first, and a type is found in the first that declares it.
/// The declarations that a value holds are without `extends`, and the value
/// holds the names of its ancestors itself, which the write takes from it
/// (`Access::ancestors()`).
/// spec: R8/r8d#files-in-r
struct MadeUnder {
    held: Vec<Arc<Snapshot>>,
    /// The registry, by whose declarations a codec builds the values within a
    /// Rust-stored value.
    registry: Arc<Snapshot>,
}

impl MadeUnder {
    fn registered(registry: Arc<Snapshot>) -> Self {
        MadeUnder {
            held: vec![registry.clone()],
            registry,
        }
    }
}

impl TypeLookup for MadeUnder {
    fn find(&self, name: &QualifiedName) -> Option<&TypeDef> {
        self.held.iter().find_map(|d| d.find(name))
    }

    fn ancestors(&self, ty: &QualifiedName) -> Vec<QualifiedName> {
        self.registry.ancestors(ty)
    }

    fn type_member(&self, r#trait: &QualifiedName) -> &str {
        self.held[0].type_member(r#trait)
    }

    fn impls_of(&self, r#trait: &QualifiedName) -> Vec<&rtemis_r8::ir::ImplDef> {
        self.held[0].impls_of(r#trait)
    }

    fn trait_of(&self, r#trait: &QualifiedName) -> Option<&rtemis_r8::ir::TraitDef> {
        self.held.iter().find_map(|d| d.trait_of(r#trait))
    }
}

/// Reads the `.r8d` file `file` as the value it holds: of a table, the
/// columns `columns` or every column, each read into an R vector in the
/// stored form of its type; of a struct or an enum, the value built by its
/// type, through `RBuild`. The value is made under the registered declarations
/// where the file's declarations of its types are the same, and under the
/// file's otherwise, and validated under them. A read of some columns gives
/// the value that `r8select()` gives of the whole value, and notes the rules
/// that it leaves.
///
/// @param file Character: The path.
/// @param label Character: The file, as the message and a refusal name it.
/// @param columns Optional Character: The columns of a table, by name, each
///   once.
/// @return `list(value = <value>, message = <file_read record>)`, or an object of class
///   `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_read_r8d(file: &str, label: &str, columns: Robj) -> Result<Robj> {
    let start = Instant::now();
    let columns = unsafe { columns.get() };
    crate::interrupt::interruptible_if(true, || {
        let mut reader = match rtemis_r8::r8d::open_file(Path::new(file)) {
            Ok(r) => r,
            Err(e) => return Ok(file_refusal(&e, label)),
        };
        if reader.contents().table.is_some() {
            return read_table(&mut reader, label, columns, start);
        }
        if !is_null(columns) {
            let r = Relation::ColumnsOfNoTable {
                type_name: reader.contents().type_name.to_string(),
                received: received_of(columns),
            };
            return Ok(refusal(&Diagnostic::refusal(&r, &RSyntax)));
        }
        read_value(&mut reader, label, start)
    })
}

/// Whether the registered declarations of the value's type and of each
/// concrete type of the file are those that the file holds, and the ancestors
/// of each struct of a value those that the file names, which the declaration
/// hash leaves out.
fn matches_registry(contents: &Contents, registry: &DocumentSet) -> bool {
    std::iter::once(&contents.type_name)
        .chain(&contents.concrete)
        .all(|q| {
            registry.find(q).is_some()
                && crate::construct::registry_declaration_hash(q, registry)
                    == rtemis_r8::identity::declaration_hash(q, &contents.lookup)
        })
        && contents
            .ancestors
            .iter()
            .all(|(q, a)| registry.ancestors(q) == *a)
}

/// The lines of a read's message on each declaration that is not the
/// registered one: that of the type of the value `x`, and that of each
/// concrete type of `contents`, whose values the `type_dyn()` and
/// `type_subtype()` fields of `x` hold, and of each struct within `x` whose
/// ancestors are others than the registered ones, which the comparison of the
/// type of `x` leaves out; the values within `x` are walked only where the
/// file holds such a type. spec: R8/r8d#files-in-r
fn declaration_lines(x: SEXP, contents: &Contents, registry: &DocumentSet) -> Vec<String> {
    let q = &contents.type_name;
    let mut lines: Vec<String> = declaration_line(x, q, registry).into_iter().collect();
    let moved = contents
        .ancestors
        .iter()
        .filter(|(q, a)| registry.find(q).is_some() && registry.ancestors(q) != *a);
    let stated: Vec<&QualifiedName> = contents
        .concrete
        .iter()
        .chain(moved.map(|(q, _)| q))
        .collect();
    if stated.is_empty() {
        return lines;
    }
    let within = crate::value::declarations_within(x).unwrap_or_default();
    let within = within
        .iter()
        .filter(|w| w.q != *q && stated.contains(&&w.q));
    lines.extend(within.filter_map(|w| declaration_line(w.value, &w.q, registry)));
    lines
}

/// The line of a read's message on the declaration of the type `q` of the
/// value `x`, where it is not the registered one.
fn declaration_line(x: SEXP, q: &QualifiedName, registry: &DocumentSet) -> Option<String> {
    if registry.find(q).is_none() {
        Some(rtemis_r8::r8d::unregistered_line(q))
    } else {
        crate::value::other(x).map(|o| o.sentence(&RSyntax))
    }
}

/// The value of a struct or an enum that `reader` reads, built by [`RBuild`]
/// and validated, with the message of the read.
fn read_value(reader: &mut Reader<impl Read + Seek>, label: &str, start: Instant) -> Result<Robj> {
    let contents = reader.contents().clone();
    let registry = crate::declare::registry().snapshot();
    let registered = matches_registry(&contents, &registry);
    let q = contents.type_name.clone();
    let stated = FileLookup(&contents);
    let mut b = RBuild {
        under: if registered {
            Under::Registry(&registry)
        } else {
            Under::File(&stated)
        },
        protected: 0,
        identities: HashMap::new(),
        hashes: HashMap::new(),
    };
    let built = reader.build(&mut b);
    let x = match built {
        Ok(v) => unsafe { Robj::from_sexp(v) },
        Err(e) => {
            drop(b);
            return Ok(file_refusal(&e, label));
        }
    };
    drop(b);
    let lookup: &dyn TypeLookup = if registered { &*registry } else { &stated };
    // The value is validated under the declarations it is made under.
    let errors = crate::value::looking(|| {
        crate::construct::with_cache(|cache| {
            crate::checks::validate_access(RView::Whole(unsafe { x.get() }), &q, lookup, cache)
        })
    })
    .ok_or_else(crate::interrupt::walk_ended)?;
    // A file that a host wrote holds a valid value; the problems of any
    // other are the read's error (`value_problems_file`).
    if !errors.is_empty() {
        return crate::construct::problems(&errors);
    }
    let declarations = declaration_lines(unsafe { x.get() }, &contents, &registry);
    let message = rtemis_r8::r8d::read_message(
        label,
        Some(&q.to_string()),
        None,
        None,
        None,
        start.elapsed().as_secs_f64(),
        &declarations,
    );
    Ok(list!(value = x, message = crate::diagnostic::record_r(&message)).into())
}

/// The table that `reader` reads, of the columns `columns` or every column,
/// with the message of the read.
fn read_table(
    reader: &mut Reader<impl Read + Seek>,
    label: &str,
    columns: SEXP,
    start: Instant,
) -> Result<Robj> {
    let contents = reader.contents().clone();
    table_value(
        &contents,
        label,
        columns,
        start,
        None,
        |k| Ok(unsafe { vector_of(reader.column(k)) }),
        |_, _| Ok(()),
        &|e| file_refusal(&e, label),
    )
}

/// The table of `contents`, the footer of a `.r8d` file or a descriptor, of
/// the columns `columns` or every column: each column's R vector made by
/// `column`, the value built under the registered declarations where they are
/// those of `contents` and under those of `contents` otherwise, checked by
/// `check` under them, and validated; with the message of the read, which
/// names the descriptor that the read takes, `by`. A refusal of a column or
/// of the check is worded by `refuse`; the error of a walk that a jump of R
/// ended (`crate::interrupt::walk_ended()`) returns unchanged.
#[allow(clippy::too_many_arguments)]
fn table_value(
    contents: &Contents,
    label: &str,
    columns: SEXP,
    start: Instant,
    by: Option<&str>,
    mut column: impl FnMut(usize) -> Result<std::result::Result<SEXP, R8dError>>,
    check: impl FnOnce(SEXP, &dyn TypeLookup) -> std::result::Result<(), R8dError>,
    refuse: &dyn Fn(R8dError) -> Robj,
) -> Result<Robj> {
    let table = contents.table.as_ref().expect("a file of a table");
    let names: Vec<&str> = table.columns.iter().map(|c| c.name.as_str()).collect();
    let at: Vec<usize> = if is_null(columns) {
        (0..names.len()).collect()
    } else {
        match crate::table::named_columns(columns, &names) {
            Ok(at) => at,
            Err(r) => return Ok(r),
        }
    };
    let registry = crate::declare::registry().snapshot();
    let raven = crate::table::raven();
    let TypeDef::Table(def) = contents.def() else {
        unreachable!("a file of a table holds a table type");
    };
    // The value's type, its columns in their order, and its metadata; a
    // selection without a required column of the file's type is a raven. The
    // messages state the rules that it leaves and its change of type.
    let e = extract(
        def,
        &contents.type_name,
        &*registry,
        &table.metadata,
        &|c| names.iter().position(|n| *n == c),
        &|i| std::borrow::Cow::Borrowed(names[i]),
        &at,
        Rows::Every,
        ExtractCall::Read,
    )
    .map_err(|e| extendr_api::Error::Other(e.to_string()))?;
    if let Some(r) = e.rules_dropped {
        crate::conversion::note_rules(r);
    }
    if let Some(t) = e.type_changed {
        crate::conversion::note_type_changed(t);
    }
    let (every, keeps_type) = (e.keeps_columns, e.keeps_type);
    let (order, meta) = (e.columns, e.meta.into_owned());
    let q = if keeps_type {
        contents.type_name.clone()
    } else {
        raven.clone()
    };
    // The declarations of the value: the registered ones where they declare
    // its type alike, and the file's otherwise.
    let registered = keeps_type && matches_registry(contents, &registry);
    let rows = table.rows;
    unsafe {
        let list = Rf_protect(Rf_allocVector(SEXPTYPE::VECSXP, order.len() as R_xlen_t));
        let strings = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, order.len() as R_xlen_t));
        for (j, &k) in order.iter().enumerate() {
            let c = &table.columns[k];
            SET_STRING_ELT(strings, j as R_xlen_t, mkchar(&c.name));
            match column(k) {
                Ok(Ok(v)) => SET_VECTOR_ELT(list, j as R_xlen_t, v),
                Ok(Err(e)) => {
                    Rf_unprotect(2);
                    return Ok(refuse(e));
                }
                Err(e) => {
                    Rf_unprotect(2);
                    return Err(e);
                }
            };
        }
        let value = if keeps_type && !registered {
            crate::value::table_identity_under(
                &q,
                contents.declaration_hash,
                &contents.lookup,
                strings,
                Arc::new(meta),
            )
            .map(|id| {
                let id = Rf_protect(id);
                let x = Robj::from_sexp(crate::value::new(list, id));
                if order.is_empty() && rows > 0 {
                    crate::rview::set_rows(x.get(), rows);
                }
                Rf_unprotect(1);
                x
            })
            .map_err(|(_, m)| extendr_api::Error::Other(m))
        } else {
            crate::table::value_of_list(&q, list, strings, meta, &*registry, rows)
        };
        Rf_unprotect(2);
        let x = value?;
        let lookup: &dyn TypeLookup = if keeps_type && !registered {
            &contents.lookup
        } else {
            &*registry
        };
        let mut check = Some(check);
        let checked = crate::value::looking(|| (check.take().expect("one check"))(x.get(), lookup))
            .ok_or_else(crate::interrupt::walk_ended)?;
        if let Err(e) = checked {
            return Ok(refuse(e));
        }
        // The value is validated under the declarations it is made under.
        let errors = crate::value::looking(|| {
            crate::construct::with_cache(|cache| {
                crate::checks::validate_access(RView::Whole(x.get()), &q, lookup, cache)
            })
        })
        .ok_or_else(crate::interrupt::walk_ended)?;
        // A file that a host wrote holds a valid value; the problems of any
        // other are the read's error (`value_problems_file`).
        if !errors.is_empty() {
            return crate::construct::problems(&errors);
        }
        let declaration = keeps_type.then(|| declaration_line(x.get(), &q, &registry));
        let message = rtemis_r8::r8d::read_message(
            label,
            (q != raven).then(|| q.to_string()).as_deref(),
            by,
            Some((rows, order.len() as u64)),
            (!every).then_some(names.len() as u64),
            start.elapsed().as_secs_f64(),
            declaration.flatten().as_slice(),
        );
        Ok(list!(value = x, message = crate::diagnostic::record_r(&message)).into())
    }
}

/// The declarations that a value read is made under.
#[derive(Clone, Copy)]
enum Under<'l> {
    /// The registered declarations.
    Registry(&'l Snapshot),
    /// The declarations that the file holds.
    File(&'l FileLookup<'l>),
}

/// R's builder of a value read: each method makes an R object in the stored
/// form of its type and protects it once, and a method that takes objects
/// unprotects them, in the order of the walk ([`Build`]). The objects that
/// it protects are unprotected when it is dropped, so that a read that ends
/// in a refusal leaves R's protection stack as it was; the caller of a build
/// that returns a value takes it before the builder is dropped.
struct RBuild<'l> {
    under: Under<'l>,
    /// The number of objects that the builder protects.
    protected: i32,
    /// The identities of values made under the file's declarations, by type
    /// and variant, each preserved until the builder is dropped.
    identities: HashMap<(String, Option<String>), SEXP>,
    /// The declaration hash of each type under the file's declarations.
    hashes: HashMap<String, Digest>,
}

impl Drop for RBuild<'_> {
    fn drop(&mut self) {
        unsafe {
            Rf_unprotect(self.protected);
            for &id in self.identities.values() {
                R_ReleaseObject(id);
            }
        }
    }
}

impl RBuild<'_> {
    /// Protects `x` and returns it.
    fn keep(&mut self, x: SEXP) -> SEXP {
        unsafe { Rf_protect(x) };
        self.protected += 1;
        x
    }

    /// Unprotects the `n` objects on top of R's protection stack.
    fn release(&mut self, n: i32) {
        unsafe { Rf_unprotect(n) };
        self.protected -= n;
    }

    /// The declaration hash of `q` under the file's declarations `docs`.
    fn hash(&mut self, q: &QualifiedName, docs: &FileLookup<'_>) -> Digest {
        *self
            .hashes
            .entry(q.to_string())
            .or_insert_with(|| rtemis_r8::identity::declaration_hash(q, docs))
    }

    /// The identity of a value of `q`, of the variant `variant`, made under
    /// the file's declarations `docs`.
    fn file_identity(
        &mut self,
        q: &QualifiedName,
        variant: Option<&str>,
        docs: &FileLookup<'_>,
    ) -> std::result::Result<SEXP, R8dError> {
        let key = (q.to_string(), variant.map(str::to_string));
        if let Some(&id) = self.identities.get(&key) {
            return Ok(id);
        }
        let hash = self.hash(q, docs);
        let id = crate::value::identity_under(q, variant, hash, docs)
            .map_err(|(code, why)| R8dError::Build(code, why))?;
        unsafe { R_PreserveObject(id) };
        self.identities.insert(key, id);
        Ok(id)
    }
}

impl Build for RBuild<'_> {
    type Value = SEXP;

    fn absent(&mut self) -> std::result::Result<SEXP, R8dError> {
        Ok(self.keep(unsafe { R_NilValue }))
    }

    /// R's form of the `null` of `ft`: the typed `NA` at an option of a
    /// scalar type, and `NULL` otherwise.
    fn null_of(&mut self, ft: &FieldType) -> std::result::Result<SEXP, R8dError> {
        let r = crate::construct::null_of(ft);
        Ok(self.keep(unsafe { r.get() }))
    }

    fn vector(&mut self, cells: Cells<'_>) -> std::result::Result<SEXP, R8dError> {
        let v = unsafe { vector_of(cells)? };
        Ok(self.keep(v))
    }

    fn raw(&mut self, cells: Cells<'_>) -> std::result::Result<SEXP, R8dError> {
        let n = cells.len();
        let v = self.keep(unsafe { Rf_allocVector(SEXPTYPE::RAWSXP, n as R_xlen_t) });
        if n > 0 {
            cells.bytes(unsafe { std::slice::from_raw_parts_mut(RAW(v), n) })?;
        }
        Ok(v)
    }

    fn names(&mut self, cells: Cells<'_>) -> std::result::Result<SEXP, R8dError> {
        let names = cells.names()?;
        Ok(self.keep(unsafe { strings_of(&names) }))
    }

    fn list(&mut self, n: usize) -> std::result::Result<SEXP, R8dError> {
        Ok(self.keep(unsafe { Rf_allocVector(SEXPTYPE::VECSXP, n as R_xlen_t) }))
    }

    fn put(&mut self, list: &mut SEXP, i: usize, x: SEXP) -> std::result::Result<(), R8dError> {
        unsafe { SET_VECTOR_ELT(*list, i as R_xlen_t, x) };
        self.release(1);
        Ok(())
    }

    fn map(
        &mut self,
        _ft: &FieldType,
        keys: SEXP,
        values: SEXP,
    ) -> std::result::Result<SEXP, R8dError> {
        unsafe { Rf_setAttrib(values, sym_names(), keys) };
        self.release(2);
        Ok(self.keep(values))
    }

    fn dense(
        &mut self,
        data: SEXP,
        shape: &[u64],
        dimnames: Option<SEXP>,
    ) -> std::result::Result<SEXP, R8dError> {
        let dim: Vec<i32> = shape
            .iter()
            .map(|&e| i32::try_from(e))
            .collect::<std::result::Result<_, _>>()
            .map_err(|_| {
                R8dError::build("a matrix or an array has an extent beyond the range of R's")
            })?;
        unsafe {
            let d = Rf_protect(Rf_allocVector(SEXPTYPE::INTSXP, dim.len() as R_xlen_t));
            ints(d, INTEGER, dim.len()).copy_from_slice(&dim);
            Rf_setAttrib(data, sym_dim(), d);
            Rf_unprotect(1);
            if let Some(dn) = dimnames {
                Rf_setAttrib(data, sym_dimnames(), dn);
            }
        }
        self.release(1 + i32::from(dimnames.is_some()));
        Ok(self.keep(data))
    }

    fn sparse(
        &mut self,
        shape: [u64; 2],
        indices: SEXP,
        indptr: SEXP,
        data: SEXP,
        dimnames: Option<SEXP>,
    ) -> std::result::Result<SEXP, R8dError> {
        let fail = |why: String| R8dError::build(why);
        let dim: Vec<i32> = shape
            .iter()
            .map(|&e| i32::try_from(e))
            .collect::<std::result::Result<_, _>>()
            .map_err(|_| fail("a sparse matrix has an extent beyond the range of R's".into()))?;
        let made = unsafe {
            let x = if TYPEOF(data) == SEXPTYPE::REALSXP {
                Robj::from_sexp(data)
            } else {
                Robj::from_sexp(Rf_coerceVector(data, SEXPTYPE::REALSXP))
            };
            R!("R8:::new_dgc").and_then(|f| {
                let f = f
                    .as_function()
                    .ok_or_else(|| extendr_api::Error::Other("R8:::new_dgc".into()))?;
                crate::rust_stored::unscoped(|| {
                    f.call(pairlist!(
                        Robj::from_sexp(indices),
                        Robj::from_sexp(indptr),
                        x,
                        dim,
                        Robj::from_sexp(dimnames.unwrap_or(R_NilValue))
                    ))
                })
            })
        }
        .map_err(|e| fail(e.to_string()))?;
        let v = unsafe { made.get() };
        self.release(3 + i32::from(dimnames.is_some()));
        Ok(self.keep(v))
    }

    fn table(
        &mut self,
        table: TableNode<'_>,
        columns: SEXP,
    ) -> std::result::Result<SEXP, R8dError> {
        let fail = |why: String| R8dError::build(why);
        let names: Vec<&str> = table.columns.iter().map(|c| c.name.as_str()).collect();
        // The value that `value_of_list()` makes, held until it is protected.
        let mut made: Option<Robj> = None;
        let value = unsafe {
            let n = Rf_protect(strings_of(&names));
            let value = match (table.name, self.under) {
                // A field of `type_table()` or `type_table_of()`: a data frame.
                (None, _) => {
                    Rf_setAttrib(columns, sym_names(), n);
                    crate::rview::set_rows(columns, table.rows);
                    Rf_setAttrib(columns, sym_class(), character(&["data.frame"]).get());
                    Ok(columns)
                }
                (Some(q), Under::Registry(r)) => crate::table::value_of_list(
                    q,
                    columns,
                    n,
                    table.metadata.clone(),
                    r,
                    table.rows,
                )
                .map(|x| {
                    let v = x.get();
                    made = Some(x);
                    v
                })
                .map_err(|e| fail(e.to_string())),
                (Some(q), Under::File(docs)) => {
                    let hash = self.hash(q, docs);
                    crate::value::table_identity_under(
                        q,
                        hash,
                        docs,
                        n,
                        Arc::new(table.metadata.clone()),
                    )
                    .map(|id| {
                        let id = Rf_protect(id);
                        let x = crate::value::new(columns, id);
                        if names.is_empty() && table.rows > 0 {
                            crate::rview::set_rows(x, table.rows);
                        }
                        Rf_unprotect(1);
                        x
                    })
                    .map_err(|(code, why)| R8dError::Build(code, why))
                }
            };
            Rf_unprotect(1);
            value?
        };
        self.release(1);
        let value = self.keep(value);
        drop(made);
        Ok(value)
    }

    fn record(
        &mut self,
        name: &QualifiedName,
        variant: Option<&str>,
        fields: SEXP,
    ) -> std::result::Result<SEXP, R8dError> {
        let value = match self.under {
            Under::Registry(r) => {
                let id = crate::value::identity(name, variant, r)
                    .map_err(|(code, why)| R8dError::Build(code, why))?;
                // The codec of a Rust-stored type builds the state from the
                // fields.
                let codec = crate::exports::codec(&name.to_string())
                    .map_err(|e| R8dError::Build(e.key(), e.text(&RSyntax)))?;
                match codec {
                    None => crate::value::new(fields, id),
                    Some(vt) => {
                        let state = match variant {
                            None => crate::rust_stored::from_fields(vt, fields),
                            Some(v) => crate::rust_stored::from_variant(vt, v, fields),
                        }
                        .map_err(|d| R8dError::Compiled(d.code.clone(), d.headline.clone()))?;
                        crate::rust_stored::wrap(vt, state, id)
                    }
                }
            }
            Under::File(docs) => {
                let id = self.file_identity(name, variant, docs)?;
                crate::value::new(fields, id)
            }
        };
        self.release(1);
        Ok(self.keep(value))
    }

    fn semi_structured(&mut self, value: Literal) -> std::result::Result<SEXP, R8dError> {
        let x =
            crate::literal::semi_structured(&value).map_err(|e| R8dError::build(e.to_string()))?;
        Ok(self.keep(unsafe { x.get() }))
    }
}

/// The R vector of the cells `cells`, in the stored form of their type:
/// `NA_integer_`, `NA_real_`, and `NA_character_` for a missing cell; a date
/// or a date-time as doubles, also where the file holds `i32` cells; a
/// date-time with the zone of its type or of its buffer as `tzone`, `""` for
/// an unset zone, and no `tzone` where the form states none; a factor of its
/// type's levels or of those of its buffer. Unprotected.
///
/// # Safety
///
/// On R's main thread.
unsafe fn vector_of(cells: Cells<'_>) -> std::result::Result<SEXP, R8dError> {
    let n = cells.len();
    let form = cells.form();
    let inner = cells.ty();
    unsafe {
        let (v, zone, levels) = match (form.kind, cells.buffer()) {
            (ColumnKind::Logical, _) => {
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::LGLSXP, n as R_xlen_t));
                let read = cells.logicals(ints(v, LOGICAL, n), |x| match x {
                    Some(false) => 0,
                    Some(true) => 1,
                    None => i32::MIN,
                });
                (v, read.map(|_| None), None)
            }
            // Positions from 0 in the file, from 1 in R.
            (ColumnKind::Integer, _) if matches!(inner, FieldType::Position) => {
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::INTSXP, n as R_xlen_t));
                let base = crate::rview::R_POSITION_BASE as i32;
                (
                    v,
                    cells.positions(ints(v, INTEGER, n), base).map(|()| None),
                    None,
                )
            }
            (ColumnKind::Integer, _) | (ColumnKind::Factor { .. }, Buffer::Int32) => {
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::INTSXP, n as R_xlen_t));
                (v, cells.i32s(ints(v, INTEGER, n)), None)
            }
            (ColumnKind::Date | ColumnKind::DateTime, Buffer::Int32) => {
                let mut held = vec![0i32; n];
                let read = cells.i32s(&mut held);
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::REALSXP, n as R_xlen_t));
                for (x, &i) in doubles(v, n).iter_mut().zip(&held) {
                    *x = if i == i32::MIN { NA_REAL } else { f64::from(i) };
                }
                (v, read, None)
            }
            (ColumnKind::Double | ColumnKind::Date | ColumnKind::DateTime, _) => {
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::REALSXP, n as R_xlen_t));
                (v, cells.f64s(doubles(v, n)), None)
            }
            (ColumnKind::CivilDatetime, _) => {
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::REALSXP, n as R_xlen_t));
                let read = cells.i64s(doubles(v, n), |x| x.map_or(NA_REAL, |m| m as f64));
                (v, read.map(|_| None), None)
            }
            (ColumnKind::Character, _) => {
                let mut codes = vec![0i32; n];
                let entries = cells.dictionary(&mut codes)?;
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, n as R_xlen_t));
                let dict = Rf_protect(strings_of(&entries));
                for (i, &code) in codes.iter().enumerate() {
                    let s = if code == i32::MIN {
                        R_NaString
                    } else {
                        STRING_ELT(dict, (code - 1) as R_xlen_t)
                    };
                    SET_STRING_ELT(v, i as R_xlen_t, s);
                }
                Rf_unprotect(1);
                (v, Ok(None), None)
            }
            (ColumnKind::Factor { .. }, _) => {
                let v = Rf_protect(Rf_allocVector(SEXPTYPE::INTSXP, n as R_xlen_t));
                match cells.dictionary(ints(v, INTEGER, n)) {
                    Ok(entries) => (v, Ok(None), Some(entries)),
                    Err(e) => (v, Err(e), None),
                }
            }
        };
        let zone = match zone {
            Ok(z) => z,
            Err(e) => {
                Rf_unprotect(1);
                return Err(e);
            }
        };
        let set = |name: SEXP, items: &[&str]| {
            Rf_setAttrib(v, name, character(items).get());
        };
        match form.kind {
            ColumnKind::Date => set(sym_class(), &["Date"]),
            ColumnKind::CivilDatetime => set(sym_class(), &["r8_civil_datetime"]),
            ColumnKind::DateTime => {
                set(sym_class(), &["POSIXct", "POSIXt"]);
                let stated = match inner {
                    FieldType::Posixct { zone, .. } => zone.as_deref(),
                    _ => None,
                };
                match (stated, zone.as_deref()) {
                    (Some(z), _) => set(sym_tzone(), &[z]),
                    (None, Some(z)) if !z.is_empty() => set(sym_tzone(), &[z]),
                    _ if form.zone_unstated => {}
                    _ => set(sym_tzone(), &[""]),
                }
            }
            ColumnKind::Factor { ordered } => {
                let levels: Vec<&str> = match (&levels, inner) {
                    (Some(l), _) => l.iter().map(String::as_str).collect(),
                    (None, FieldType::Factor { levels, .. }) => {
                        levels.iter().map(|l| l.as_ref()).collect()
                    }
                    _ => Vec::new(),
                };
                Rf_setAttrib(v, sym_levels(), strings_of(&levels));
                if ordered {
                    set(sym_class(), &["ordered", "factor"]);
                } else {
                    set(sym_class(), &["factor"]);
                }
            }
            _ => {}
        }
        Rf_unprotect(1);
        Ok(v)
    }
}

/// The `n` integers of the vector `v`, through `data`, `INTEGER` or `LOGICAL`.
///
/// # Safety
///
/// `v` is a vector of `n` integers or logicals that nothing else reads while
/// the slice lives.
unsafe fn ints<'a>(
    v: SEXP,
    data: unsafe extern "C" fn(SEXP) -> *mut i32,
    n: usize,
) -> &'a mut [i32] {
    if n == 0 {
        return &mut [];
    }
    unsafe { std::slice::from_raw_parts_mut(data(v), n) }
}

/// The `n` doubles of the vector `v`.
///
/// # Safety
///
/// `v` is a vector of `n` doubles that nothing else reads while the slice
/// lives.
unsafe fn doubles<'a>(v: SEXP, n: usize) -> &'a mut [f64] {
    if n == 0 {
        return &mut [];
    }
    unsafe { std::slice::from_raw_parts_mut(REAL(v), n) }
}

/// A character vector of `items`, each marked UTF-8; unprotected.
///
/// # Safety
///
/// On R's main thread.
unsafe fn strings_of<S: AsRef<str>>(items: &[S]) -> SEXP {
    unsafe {
        let v = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, items.len() as R_xlen_t));
        for (i, s) in items.iter().enumerate() {
            SET_STRING_ELT(v, i as R_xlen_t, mkchar(s.as_ref()));
        }
        Rf_unprotect(1);
        v
    }
}

/// The bytes of a descriptor as R holds it: a raw vector, or the text of the
/// key `r8` of a Parquet file, in base64; no bytes for another object, which
/// the descriptor's decode refuses.
fn descriptor_bytes(x: SEXP) -> Vec<u8> {
    match sexptype(x) {
        SEXPTYPE::RAWSXP => unsafe {
            std::slice::from_raw_parts(RAW(x), crate::rview::xlen(x)).to_vec()
        },
        SEXPTYPE::STRSXP if crate::rview::xlen(x) == 1 => {
            crate::rview::string_elt(x, 0).map_or_else(Vec::new, |t| base64_decode(&t))
        }
        _ => Vec::new(),
    }
}

/// Where the descriptor of a read is: the `.r8h` file `found`, or the key `r8`
/// of the Parquet file of the cells where `found` is `NULL`.
fn descriptor_location(found: &Nullable<String>) -> Found<'_> {
    match found {
        Nullable::NotNull(f) => Found::File(f),
        Nullable::Null => Found::Key,
    }
}

/// The refusal of the bytes of a descriptor, whose subject is `subject`
/// ([`Found::subject`]), with the read of the cells alone.
fn descriptor_refusal(e: &R8dError, subject: &str) -> Robj {
    let file = subject.to_string();
    refusal(
        &FileRefused {
            error: e,
            file,
            descriptor: true,
        }
        .record(&RSyntax),
    )
}

/// The descriptor of the table value `x` (`rtemis_r8::r8d::describe()`), under
/// the declarations that it was made under, each column digested with
/// `threads` threads; with `key`, the descriptor as the text of the key `r8` of
/// the Parquet file `label`, in base64, and the record of the message of a
/// large key that the write by `caller` raises (`descriptor_large`,
/// `rtemis_r8::r8d::key_message()`).
///
/// @param x An R8 value of a table type.
/// @param label Character: The file of the cells, as a refusal and the message
///   name it.
/// @param key Logical: Whether the descriptor is the key `r8` of a Parquet file.
/// @param caller Character: The qualified name of the function that writes the
///   file, which the message names and suggests.
/// @param threads Integer [1, Inf): The threads.
/// @return `list(bytes = <raw>)`, or with `key`, `list(key = <character>,
///   message = <record or NULL>)`; or an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_descriptor(x: Robj, label: &str, key: bool, caller: &str, threads: i32) -> Result<Robj> {
    let xs = unsafe { x.get() };
    let (Some(id), Some(name)) = (crate::value::id(xs), crate::value::type_name(xs)) else {
        return Ok(not_a_value(xs));
    };
    let Ok(q) = QualifiedName::parse(&name) else {
        return Ok(not_a_value(xs));
    };
    let made = match resolve_declarations(xs, id, &q) {
        Ok(m) => m,
        Err(e) => return Ok(file_refusal(&e, label)),
    };
    let threads = usize::try_from(threads).unwrap_or(1).max(1);
    let lookup: &dyn TypeLookup = &made;
    let described = crate::interrupt::interruptible_if(true, || {
        crate::value::looking(|| describe(RView::Whole(xs), &q, lookup, threads))
            .ok_or_else(crate::interrupt::walk_ended)
    })?;
    let described = match described {
        Ok(d) => d,
        Err(e) => return Ok(file_refusal(&e, label)),
    };
    if !key {
        return Ok(list!(bytes = Raw::from_bytes(&described.bytes)).into());
    }
    let message: Robj = key_message(label, caller, &described)
        .map_or_else(|| ().into(), |d| crate::diagnostic::record_r(&d).into());
    Ok(list!(key = base64_encode(&described.bytes), message = message).into())
}

/// The columns that the descriptor `descriptor` describes, as a read of the
/// cells of `file` declares them to a reader of files: each column's `name`;
/// its `kind`, `"logical"`, `"integer"`, `"double"`, `"character"`, `"date"`,
/// `"posixct"`, `"civil_datetime"`, or `"factor"`; its `levels`, a fixed
/// factor's or the descriptor's of an open one; whether it is `ordered`; and
/// its `zone`, a date-time's of its type or the descriptor's of an open one,
/// `""` for an unset one. With `type_name`, the type that the read names is
/// checked: the descriptor's type, under the declaration that the descriptor
/// holds. The descriptor decoded goes with them, for `r8_descriptor_value()`.
///
/// @param descriptor Raw, or Character: The descriptor, or the text of a key
///   `r8` in base64.
/// @param file Character: The file of the cells, as a refusal names it.
/// @param found Optional Character: The `.r8h` file, as a refusal names it;
///   `NULL` for the key `r8` of the Parquet file `file`.
/// @param type_name Optional Character: The qualified name of the type that the
///   read names, `""` for a table type of no name.
/// @return `list(type_name, name, kind, levels, ordered, zone, descriptor)`,
///   `descriptor` an external pointer to the descriptor decoded, or an object
///   of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_descriptor_type(
    descriptor: Robj,
    file: &str,
    found: Nullable<String>,
    type_name: Nullable<String>,
) -> Result<Robj> {
    let found = descriptor_location(&found);
    let d = match Descriptor::decode(&descriptor_bytes(unsafe { descriptor.get() })) {
        Ok(d) => d,
        Err(e) => return Ok(descriptor_refusal(&e, &found.subject(file))),
    };
    let q = &d.contents().type_name;
    if let Nullable::NotNull(given) = &type_name {
        let registry = crate::declare::registry().snapshot();
        let same = given == &q.to_string()
            && registry.find(q).is_some()
            && crate::construct::registry_declaration_hash(q, &*registry)
                == d.contents().declaration_hash;
        if !same {
            let given = (!given.is_empty()).then_some(given.as_str());
            let r = TypeRefused {
                given,
                described: q,
                file,
                found: &found,
            };
            return Ok(refusal(&Diagnostic::refusal(&r, &RSyntax)));
        }
    }
    let t = d.table();
    let n = t.columns.len();
    let mut kinds = Vec::with_capacity(n);
    let mut levels: Vec<Robj> = Vec::with_capacity(n);
    let mut ordered = Vec::with_capacity(n);
    let mut zones = Vec::with_capacity(n);
    for (c, note) in t.columns.iter().zip(d.notes()) {
        let inner = match &c.ty {
            FieldType::Option { inner } => inner.as_ref(),
            other => other,
        };
        kinds.push(match c.form.kind {
            ColumnKind::Logical => "logical",
            ColumnKind::Integer => "integer",
            ColumnKind::Double => "double",
            ColumnKind::Character => "character",
            ColumnKind::Date => "date",
            ColumnKind::DateTime => "posixct",
            ColumnKind::CivilDatetime => "civil_datetime",
            ColumnKind::Factor { .. } => "factor",
        });
        let of: Vec<String> = match (&note.levels, inner) {
            (Some(l), _) => l.clone(),
            (None, FieldType::Factor { levels, .. }) => {
                levels.iter().map(|l| l.to_string()).collect()
            }
            _ => Vec::new(),
        };
        levels.push(Strings::from_values(of).into());
        ordered.push(matches!(c.form.kind, ColumnKind::Factor { ordered: true }));
        zones.push(match (&note.zone, inner) {
            (Some(z), _) => z.clone(),
            (None, FieldType::Posixct { zone: Some(z), .. }) => z.to_string(),
            _ => String::new(),
        });
    }
    let names: Vec<String> = t.columns.iter().map(|c| c.name.clone()).collect();
    let type_name = q.to_string();
    Ok(list!(
        type_name = type_name,
        name = names,
        kind = kinds,
        levels = List::from_values(levels),
        ordered = ordered,
        zone = zones,
        descriptor = ExternalPtr::new(d)
    )
    .into())
}

/// The value that the descriptor `descriptor` describes, of the columns read
/// from the file `file` (`rtemis_r8::r8d::Descriptor`): the columns' names, in
/// order, and their rows checked against the descriptor's; each column's R
/// vector made into a `.r8d` buffer by the descriptor's type and form, an open
/// factor by the descriptor's levels and an open date-time in its zone, and
/// read as `r8read()` reads a column; the value built under the registered
/// declarations where they are the descriptor's and under the descriptor's
/// otherwise, its digests checked against the descriptor's with `threads`
/// threads, and validated; with the message of the read, whose time adds
/// `seconds`, the time of the read of the cells.
///
/// @param descriptor Raw, Character, or an external pointer: As
///   `r8_descriptor_type()` takes it, or the descriptor that it decodes.
/// @param columns List: The columns read, by name, in the order of the file.
/// @param rows Numeric: The rows read.
/// @param file Character: The file of the cells, as the message and a refusal
///   name it.
/// @param found Optional Character: As `r8_descriptor_type()` takes it.
/// @param unread Character: The columns with cells that do not read as the
///   descriptor's types, whose cells differ from those that it describes.
/// @param seconds Numeric [0, Inf): The time of the read of the cells.
/// @param threads Integer [1, Inf): The threads.
/// @return `list(value = <value>, message = <file_read record>)`, or an object of class
///   `r8_refused` or `r8_problems`.
/// @keywords internal
/// @noRd
#[extendr]
#[allow(clippy::too_many_arguments)]
fn r8_descriptor_value(
    descriptor: Robj,
    columns: List,
    rows: f64,
    file: &str,
    found: Nullable<String>,
    unread: Strings,
    seconds: f64,
    threads: i32,
) -> Result<Robj> {
    let now = Instant::now();
    let start = std::time::Duration::try_from_secs_f64(seconds)
        .ok()
        .and_then(|d| now.checked_sub(d))
        .unwrap_or(now);
    let found = descriptor_location(&found);
    // The descriptor that `r8_descriptor_type()` decoded, or its bytes.
    let held = ExternalPtr::<Descriptor>::try_from(&descriptor).ok();
    let decoded;
    let d: &Descriptor = match &held {
        Some(p) => p,
        None => match Descriptor::decode(&descriptor_bytes(unsafe { descriptor.get() })) {
            Ok(x) => {
                decoded = x;
                &decoded
            }
            Err(e) => return Ok(descriptor_refusal(&e, &found.subject(file))),
        },
    };
    let named = found.label();
    let differ = |e: R8dError| file_refusal(&e.with_descriptor(&named), file);
    let names: Vec<String> = columns
        .names()
        .map(|n| n.map(str::to_string).collect())
        .unwrap_or_default();
    let names: Vec<&str> = names.iter().map(String::as_str).collect();
    if let Err(e) = d.check_shape(&names, rows.max(0.0) as u64) {
        return Ok(differ(e));
    }
    if !unread.is_empty() {
        let unread: Vec<&str> = unread.iter().map(|s| s.as_ref()).collect();
        let cells = d
            .table()
            .columns
            .iter()
            .filter(|c| unread.contains(&c.name.as_str()))
            .map(|c| c.name.clone())
            .collect();
        return Ok(differ(R8dError::Differs(
            String::new(),
            Differ::Cells(cells),
        )));
    }
    let threads = usize::try_from(threads).unwrap_or(1).max(1);
    let cols = unsafe { columns.get() };
    let by = found.by();
    crate::interrupt::interruptible_if(true, || {
        table_value(
            d.contents(),
            file,
            unsafe { R_NilValue },
            start,
            Some(&by),
            |k| {
                let x = unsafe { VECTOR_ELT(cols, k as R_xlen_t) };
                let b = crate::value::looking(|| d.buffer(k, RView::Whole(x)));
                let b = b.ok_or_else(crate::interrupt::walk_ended)?;
                Ok(b.and_then(|mut b| unsafe { vector_of(b.cells(d)) }))
            },
            |v, lookup| d.check_cells(RView::Whole(v), lookup, threads),
            &differ,
        )
    })
}

extendr_module! {
    mod r8d;
    fn r8_write_r8d;
    fn r8_file_new;
    fn r8_file_place;
    fn r8_read_r8d;
    fn r8_descriptor;
    fn r8_descriptor_type;
    fn r8_descriptor_value;
}
