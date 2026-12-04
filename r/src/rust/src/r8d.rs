//! The R8 data file, `.r8d`: the bodies of `r8write()` and `r8read()`.
//! `rtemis_r8::r8d` writes and reads the bytes, walks the value by its type,
//! checks them, and words the refusals and the message of a read; this module
//! gives it the R value, and builds the R value of a file
//! ([`rtemis_r8::r8d::Build`]): each vector in the stored form of its type,
//! and each value of a named type under the declarations that it is read by.
//!
//! spec: R8/r8d#files

use std::collections::HashMap;
use std::fs::File;
use std::path::Path;
use std::sync::Arc;
use std::time::Instant;

use extendr_api::prelude::*;
use extendr_api::{Result, SEXP};
use extendr_ffi::{
    INTEGER, LOGICAL, R_NaString, R_NilValue, R_PreserveObject, R_ReleaseObject, R_xlen_t, RAW,
    REAL, Rf_allocVector, Rf_coerceVector, Rf_protect, Rf_setAttrib, Rf_unprotect, SET_STRING_ELT,
    SET_VECTOR_ELT, SEXPTYPE, STRING_ELT, TYPEOF,
};
use rtemis_r8::diagnostic::call::{call, reference};
use rtemis_r8::diagnostic::facts::{Takes, WrongKind};
use rtemis_r8::diagnostic::relations::Relation;
use rtemis_r8::diagnostic::rules_dropped::RulesDropped;
use rtemis_r8::diagnostic::{Diagnostic, Kind, Object, Severity, Suggestion};
use rtemis_r8::ir::{FieldType, TypeDef};
use rtemis_r8::metadata::{ColumnKind, TableMetadata};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::r8d::{Buffer, Build, Cells, Contents, FileLookup, R8dError, Reader, TableNode};
use rtemis_r8::rules::{DocumentSet, TypeLookup};

use crate::construct::{character, mkchar};
use crate::diagnostic::received_of;
use crate::rview::{
    RView, is_null, sym_class, sym_dim, sym_dimnames, sym_levels, sym_names, sym_tzone,
};
use crate::table::refusal;

/// R's `NA_real_`.
const NA_REAL: f64 = f64::from_bits(rtemis_r8::abi::NA_DOUBLE_BITS);

/// The function that the messages of `r8read()` name.
const READ: &str = "R8::read";

/// The error of a call that R ended by a jump, which continues once the call
/// returns.
fn stopped() -> extendr_api::Error {
    extendr_api::Error::Other("R8 stopped".to_string())
}

/// The refusal of the file that R names `label`, of the code, the text, and
/// the suggestions of `e`.
fn refused(e: &R8dError, label: &str) -> Robj {
    let text = e.text(&format!("`{label}`"));
    let mut d = Diagnostic::coded(e.code().to_string(), Kind::File, Severity::Error, &text);
    d.suggestions = e.suggestions();
    refusal(&d)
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
/// `file` replaces it once written.
///
/// @param x An R8 value.
/// @param file Character: The path.
/// @param label Character: The file, as a refusal names it.
/// @return `NULL`, or an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_write_r8d(x: Robj, file: &str, label: &str) -> Result<Robj> {
    let xs = unsafe { x.get() };
    let (Some(id), Some(name)) = (crate::value::id(xs), crate::value::type_name(xs)) else {
        return Ok(not_a_value(xs));
    };
    let Ok(q) = QualifiedName::parse(&name) else {
        return Ok(not_a_value(xs));
    };
    let registry = crate::declare::registry().snapshot();
    let unread = |what: String| {
        let e = R8dError::Value(
            "r8d_value",
            format!("{what} made under a declaration that this version of R8 does not read"),
        );
        Ok(refused(&e, label))
    };
    let made: MadeUnder = if crate::value::of_registered(id, &q, &*registry) {
        MadeUnder(vec![registry])
    } else {
        let Some(own) = crate::value::made_under(id) else {
            return unread(format!("it is a value of `{q}`"));
        };
        let Some(within) = crate::value::made_under_within(xs) else {
            return unread("it holds a value".to_string());
        };
        let mut made = MadeUnder(vec![own]);
        made.0.extend(within.iter().map(|w| w.docs.clone()));
        // Each type has one declaration in a file.
        if let Some(w) = within
            .iter()
            .find(|w| rtemis_r8::canonical::declaration_hash(&w.q, &made) != w.hash)
        {
            let e = R8dError::Value(
                "r8d_value",
                format!(
                    "it holds values of `{}` made under two declarations, and a file holds one declaration of each type",
                    w.q
                ),
            );
            return Ok(refused(&e, label));
        }
        made
    };
    let lookup: &dyn TypeLookup = &made;
    crate::interrupt::interruptible_if(true, || {
        let written = crate::value::looking(|| {
            rtemis_r8::r8d::write_file(Path::new(file), RView::Whole(xs), &q, lookup)
        });
        match written {
            Some(Ok(())) => Ok(().into()),
            Some(Err(e)) => Ok(refused(&e, label)),
            None => Err(stopped()),
        }
    })
}

/// The declarations that a value and the values within it were made under:
/// the value's own first, and a type is found in the first that declares it.
/// spec: R8/r8d#files
struct MadeUnder(Vec<Arc<DocumentSet>>);

impl TypeLookup for MadeUnder {
    fn find(&self, name: &QualifiedName) -> Option<&TypeDef> {
        self.0.iter().find_map(|d| d.find(name))
    }

    fn type_member(&self, r#trait: &QualifiedName) -> String {
        self.0[0].type_member(r#trait)
    }

    fn impls_of(&self, r#trait: &QualifiedName) -> Vec<&rtemis_r8::ir::ImplDef> {
        self.0[0].impls_of(r#trait)
    }

    fn trait_of(&self, r#trait: &QualifiedName) -> Option<&rtemis_r8::ir::TraitDef> {
        self.0.iter().find_map(|d| d.trait_of(r#trait))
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
/// @return `list(value = <value>, message = <text>)`, or an object of class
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
            Err(e) => return Ok(refused(&e, label)),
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
/// concrete type of the file are those that the file holds.
fn registered(contents: &Contents, registry: &DocumentSet) -> bool {
    std::iter::once(&contents.type_name)
        .chain(&contents.concrete)
        .all(|q| {
            registry.find(q).is_some()
                && *crate::construct::registry_declaration_hash(q, registry)
                    == *rtemis_r8::canonical::declaration_hash(q, &contents.lookup)
        })
}

/// The line of a read's message on the declaration of the value's type `q`
/// of `x`, where it is not the registered one.
fn declaration_line(x: SEXP, q: &QualifiedName, registry: &DocumentSet) -> Option<String> {
    if registry.find(q).is_none() {
        Some(format!(
            "`{q}` is not registered: the value has the declaration that the file holds."
        ))
    } else {
        crate::value::other(x).map(|o| format!("The value was {}.", o.message()))
    }
}

/// The value of a struct or an enum that `reader` reads, built by [`RBuild`]
/// and validated, with the message of the read.
fn read_value(reader: &mut Reader<File>, label: &str, start: Instant) -> Result<Robj> {
    let contents = reader.contents().clone();
    let registry = crate::declare::registry().snapshot();
    let registered = registered(&contents, &registry);
    let q = contents.type_name.clone();
    let mut b = RBuild {
        under: if registered {
            Under::Registry(&registry)
        } else {
            Under::File(&contents.lookup)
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
            return Ok(refused(&e, label));
        }
    };
    drop(b);
    let stated = FileLookup(&contents);
    let lookup: &dyn TypeLookup = if registered { &*registry } else { &stated };
    // The value is validated under the declarations it is made under.
    let errors = crate::value::looking(|| {
        crate::construct::with_cache(|cache| {
            crate::checks::validate_access(RView::Whole(unsafe { x.get() }), &q, lookup, cache)
        })
    })
    .ok_or_else(stopped)?;
    // A file that a host wrote holds a valid value; the problems of any
    // other are the read's error (`value_problems_file`).
    if !errors.is_empty() {
        return crate::construct::problems(&errors);
    }
    let declaration = declaration_line(unsafe { x.get() }, &q, &registry);
    let message = rtemis_r8::r8d::read_message(
        label,
        Some(&q.to_string()),
        None,
        None,
        start.elapsed().as_secs_f64(),
        declaration.as_deref(),
    );
    Ok(list!(value = x, message = message).into())
}

/// The table that `reader` reads, of the columns `columns` or every column,
/// with the message of the read.
fn read_table(
    reader: &mut Reader<File>,
    label: &str,
    columns: SEXP,
    start: Instant,
) -> Result<Robj> {
    let contents = reader.contents().clone();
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
    let every = at.len() == names.len() && at.iter().enumerate().all(|(i, &k)| i == k);
    let registry = crate::declare::registry().snapshot();
    let raven = crate::table::raven();
    // The value's type, its columns in their order, and its metadata.
    let (keeps_type, order, meta): (bool, Vec<usize>, TableMetadata) = if every {
        (true, at.clone(), table.metadata.clone())
    } else {
        let TypeDef::Table(def) = contents.def() else {
            unreachable!("a file of a table holds a table type");
        };
        let raven_def = match registry.find(&raven) {
            Some(TypeDef::Table(t)) => t,
            _ => {
                return Err(extendr_api::Error::Other(
                    "`R8::Raven` is not registered".into(),
                ));
            }
        };
        let s = rtemis_r8::metadata::select(def, raven_def, &names, &table.metadata, &at);
        if !s.dropped.is_empty() {
            crate::conversion::note_rules(RulesDropped::of(READ, &s.rules, s.dropped));
        }
        let order = s.order.iter().map(|&k| at[k]).collect();
        (s.keeps_type, order, s.meta)
    };
    let q = if keeps_type {
        contents.type_name.clone()
    } else {
        raven.clone()
    };
    // The declarations of the value: the registered ones where they declare
    // its type alike, and the file's otherwise.
    let registered = keeps_type && registered(&contents, &registry);
    let rows = table.rows;
    unsafe {
        let list = Rf_protect(Rf_allocVector(SEXPTYPE::VECSXP, order.len() as R_xlen_t));
        let strings = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, order.len() as R_xlen_t));
        for (j, &k) in order.iter().enumerate() {
            let c = &table.columns[k];
            SET_STRING_ELT(strings, j as R_xlen_t, mkchar(&c.name));
            match vector_of(reader.column(k)) {
                Ok(v) => {
                    SET_VECTOR_ELT(list, j as R_xlen_t, v);
                }
                Err(e) => {
                    Rf_unprotect(2);
                    return Ok(refused(&e, label));
                }
            }
        }
        let value = if keeps_type && !registered {
            crate::value::table_identity_under(
                &q,
                &contents.declaration_hash,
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
        // The value is validated under the declarations it is made under.
        let errors = crate::value::looking(|| {
            crate::construct::with_cache(|cache| {
                crate::checks::validate_access(RView::Whole(x.get()), &q, lookup, cache)
            })
        })
        .ok_or_else(stopped)?;
        // A file that a host wrote holds a valid value; the problems of any
        // other are the read's error (`value_problems_file`).
        if !errors.is_empty() {
            return crate::construct::problems(&errors);
        }
        let declaration = if keeps_type {
            declaration_line(x.get(), &q, &registry)
        } else {
            None
        };
        let message = rtemis_r8::r8d::read_message(
            label,
            (q != raven).then(|| q.to_string()).as_deref(),
            Some((rows, order.len() as u64)),
            (!every).then_some(names.len() as u64),
            start.elapsed().as_secs_f64(),
            declaration.as_deref(),
        );
        Ok(list!(value = x, message = message).into())
    }
}

/// The declarations that a value read is made under.
#[derive(Clone, Copy)]
enum Under<'l> {
    /// The registered declarations.
    Registry(&'l DocumentSet),
    /// The declarations that the file holds.
    File(&'l DocumentSet),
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
    hashes: HashMap<String, String>,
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

/// The error of a value that R does not build: its code and its reason.
fn not_built((code, why): (&'static str, String)) -> R8dError {
    R8dError::Build(code, why)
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

    fn lookup(&self) -> &dyn TypeLookup {
        match self.under {
            Under::Registry(r) => r,
            Under::File(f) => f,
        }
    }

    /// The declaration hash of `q` under the file's declarations `docs`.
    fn hash(&mut self, q: &QualifiedName, docs: &DocumentSet) -> String {
        self.hashes
            .entry(q.to_string())
            .or_insert_with(|| rtemis_r8::canonical::declaration_hash(q, docs))
            .clone()
    }

    /// The identity of a value of `q`, of the variant `variant`, made under
    /// the file's declarations `docs`.
    fn file_identity(
        &mut self,
        q: &QualifiedName,
        variant: Option<&str>,
        docs: &DocumentSet,
    ) -> std::result::Result<SEXP, R8dError> {
        let key = (q.to_string(), variant.map(str::to_string));
        if let Some(&id) = self.identities.get(&key) {
            return Ok(id);
        }
        let hash = self.hash(q, docs);
        let id = crate::value::identity_under(q, variant, &hash, docs).map_err(not_built)?;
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
                R8dError::Build(
                    "r8d_value",
                    "a matrix or an array has an extent beyond the range of R's".to_string(),
                )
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
    ) -> std::result::Result<SEXP, R8dError> {
        let fail = |why: String| R8dError::Build("r8d_value", why);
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
                f.as_function()
                    .ok_or_else(|| extendr_api::Error::Other("R8:::new_dgc".into()))?
                    .call(pairlist!(
                        Robj::from_sexp(indices),
                        Robj::from_sexp(indptr),
                        x,
                        dim
                    ))
            })
        }
        .map_err(|e| fail(e.to_string()))?;
        let v = unsafe { made.get() };
        self.release(3);
        Ok(self.keep(v))
    }

    fn table(
        &mut self,
        table: TableNode<'_>,
        columns: SEXP,
    ) -> std::result::Result<SEXP, R8dError> {
        let fail = |why: String| R8dError::Build("r8d_value", why);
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
                        &hash,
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
                    .map_err(not_built)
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
                let id = crate::value::identity(name, variant, r).map_err(not_built)?;
                // The codec of a Rust-stored type builds the state from the
                // fields.
                let codec = crate::exports::codec(&name.to_string())
                    .map_err(|m| R8dError::Build("declaration_changed", m))?;
                match codec {
                    None => crate::value::new(fields, id),
                    Some(vt) => {
                        let state = match variant {
                            None => crate::rust_stored::from_fields(vt, fields),
                            Some(v) => crate::rust_stored::from_variant(vt, v, fields),
                        }
                        .map_err(|m| R8dError::Build("r8d_value", m))?;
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

    fn json(&mut self, value: &serde_json::Value) -> std::result::Result<SEXP, R8dError> {
        let d = crate::values::Decoder {
            lookup: self.lookup(),
        };
        let x = d
            .json(value)
            .map_err(|e| R8dError::Build("r8d_value", e.to_string()))?;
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

extendr_module! {
    mod r8d;
    fn r8_write_r8d;
    fn r8_read_r8d;
}
