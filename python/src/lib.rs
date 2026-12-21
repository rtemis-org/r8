//! Python binding of `rtemis-r8`.
//!
//! The module `rtemis.r8._core` gives the operations of the core over Python's
//! objects: the checks of declarations, the validation of a value, its
//! canonical form, its content hash, and its `.r8d` file. Declarations are IR
//! documents as JSON text. Every decision is the core's; the binding captures
//! a value ([`capture`]), reads it through the value-access trait ([`view`]),
//! and builds the objects of a value read ([`objects`]).
//!
//! spec: R8/python

use std::io::Cursor;
use std::sync::{Arc, Mutex, PoisonError};

use pyo3::create_exception;
use pyo3::exceptions::PyValueError;
use pyo3::prelude::*;
use pyo3::types::{PyBytes, PyDict, PyList};
use rtemis_r8::arguments;
use rtemis_r8::canonical::{canonical_access, document_access};
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::problems::{Context, NoObjects, Site, value_refusal};
use rtemis_r8::diagnostic::relations::{LookupKind, Relation};
use rtemis_r8::hash::{HashOptions, content_hash};
use rtemis_r8::ir::{DeclError, IrDocument, check_document, problem_lines};
use rtemis_r8::math::{MathLibrary, library, set_library};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::Neutral;
use rtemis_r8::r8d::{Contents, FileLookup, FileRefused, R8dError, Reader, write};
use rtemis_r8::rules::{DocumentSet, NoLookup, TypeLookup};
use rtemis_r8::validate::{Checked, Options, RuleCache, ValueError, check_access};

mod capture;
mod objects;
mod view;

use capture::{Node, Refused, capture};
use view::PyView;

create_exception!(
    rtemis.r8._core,
    R8Error,
    PyValueError,
    "A refusal of R8's core, with its stable code in `code`."
);

/// `(code, message) -> R8Error`: the refusal `code` with the message
/// `message`, which the core words. spec: R8/cleanup#pythons-refusals
fn refusal(py: Python<'_>, code: &str, message: String) -> PyErr {
    let e = R8Error::new_err(message);
    match e.value(py).setattr("code", code) {
        Ok(()) => e,
        Err(failed) => failed,
    }
}

/// `object -> Node`: the tree of `x`, or `R8Error` of the core's record of
/// the refusal of one of its objects at the site `context`; an exception that
/// Python raised while it read `x` is raised as it is.
/// spec: R8/cleanup#pythons-refusals
fn captured(x: &Bound<'_, PyAny>, context: &Context) -> PyResult<Node> {
    capture(x).map_err(|r| match r {
        Refused::Python(e) => e,
        Refused::Form(f, path) => {
            let errors = [ValueError::of_form(f, path)];
            let (code, text) = value_refusal(&errors, context, &NoObjects, &NoLookup, &Neutral);
            refusal(x.py(), &code, text)
        }
    })
}

/// `record -> R8Error`: the refusal of the core's record `d`, its code and its
/// rendering in the neutral syntax. spec: R8/cleanup#pythons-refusals
fn recorded(py: Python<'_>, d: &Diagnostic) -> PyErr {
    refusal(py, &d.code, d.render(&Neutral))
}

/// `R8dError -> R8Error`: the refusal of a `.r8d` file, the core's record of
/// a file that the call names as its bytes ([`FileRefused::of_bytes`]).
fn file_refusal(py: Python<'_>, e: &R8dError) -> PyErr {
    recorded(py, &FileRefused::of_bytes(e).record(&Neutral))
}

/// `problems -> R8Error`: the refusal of a declaration's problems, the code of
/// the first and the core's line of each ([`problem_lines`]).
fn declaration_refusal(py: Python<'_>, problems: &[DeclError]) -> PyErr {
    let code = problems.first().map_or("declaration_not_read", |e| e.code);
    refusal(py, code, problem_lines(problems, &Neutral))
}

/// A problem as a dictionary: its code, its JSON Pointer, the rule by its ID
/// or its position, and its message.
fn problem<'py>(py: Python<'py>, e: &ValueError) -> PyResult<Bound<'py, PyDict>> {
    let d = PyDict::new(py);
    d.set_item("code", e.code)?;
    d.set_item("path", &e.path)?;
    if let Some(r) = &e.rule {
        d.set_item("rule", r.as_str())?;
    } else if let Some(i) = e.rule_index {
        d.set_item("rule_index", i)?;
    }
    d.set_item("message", &e.message)?;
    if let Some(fix) = e.fix(&Neutral) {
        d.set_item("suggestion", fix)?;
    }
    Ok(d)
}

/// The problems of the IR document `json`, each a dictionary of its code, its
/// JSON Pointer, and its message. Raises `R8Error` for a text that does not
/// read as an IR document.
#[pyfunction]
fn check_declarations<'py>(py: Python<'py>, json: &str) -> PyResult<Bound<'py, PyList>> {
    // A default that is no value of its type refuses the read with the
    // problems of a declaration, which this function returns.
    let problems = match IrDocument::from_json(json, &rtemis_r8::rules::NoLookup) {
        Ok(doc) => check_document(&doc),
        Err(rtemis_r8::ir::ReadError::Declaration(problems)) => problems,
        Err(e) => return Err(declaration_refusal(py, &[DeclError::not_read(e)])),
    };
    let out = PyList::empty(py);
    for e in problems {
        let d = PyDict::new(py);
        d.set_item("code", e.code)?;
        d.set_item("path", &e.path)?;
        d.set_item("message", e.message_in(&Neutral))?;
        out.append(d)?;
    }
    Ok(out)
}

/// Whether the IR documents `written` read to the declarations of `original`
/// ([`DocumentSet::reads_same`]): `None` where `original` does not read. The
/// test of the corpus's round trips through Python's `json`.
/// spec: R8/cleanup#the-json-form-of-a-number-without-a-declared-type
#[pyfunction]
fn ir_same(original: Vec<String>, written: Vec<String>) -> Option<bool> {
    DocumentSet::reads_same(&original, &written)
}

/// The library of the powers, exponentials, and logarithms of expressions:
/// `"platform"`, the default, or `"portable"`, whose results are the same bits
/// on every platform and in every host. With `name`, sets it for the process.
#[pyfunction]
#[pyo3(signature = (name = None))]
fn math_library(py: Python<'_>, name: Option<&Bound<'_, PyAny>>) -> PyResult<&'static str> {
    if let Some(name) = name {
        // The core's declared argument `"math"` decides the names it takes.
        let context = Context::of(Site::Argument, "name");
        let n = captured(name, &context)?;
        let errors = arguments::check("math", "name", PyView::new(&n), &NoLookup)
            .map(|c| c.errors)
            .unwrap_or_default();
        if !errors.is_empty() {
            let (code, text) = value_refusal(&errors, &context, &NoObjects, &NoLookup, &Neutral);
            return Err(refusal(py, &code, text));
        }
        if let Some(l) = name.extract::<&str>().ok().and_then(MathLibrary::parse) {
            set_library(l);
        }
    }
    Ok(library().name())
}

/// The source of the declarations.
enum Source {
    /// IR documents, whose types compile once, each on its first use.
    Documents(Snapshot),
    /// A `.r8d` file, whose footer states the relations of types that its
    /// values of `dyn()` and `type_subtype()` hold; its types compile once,
    /// over the file's lookup ([`FileLookup`]).
    File(Box<Contents>),
}

/// The declarations of IR documents, one per namespace, or of a `.r8d` file,
/// and the operations on values of their types.
#[pyclass(frozen, module = "rtemis.r8._core")]
struct Declarations {
    source: Source,
    /// The compiled rules that the tables of the values checked hold of
    /// their own; `source` compiles the rules of its types. It serves
    /// `source` alone, which does not change.
    cache: Mutex<RuleCache>,
}

impl Declarations {
    fn of(source: Source) -> Self {
        Declarations {
            source,
            cache: Mutex::default(),
        }
    }

    /// Runs `f` on the lookup of the declarations.
    fn with<T>(&self, f: impl FnOnce(&dyn TypeLookup) -> T) -> T {
        match &self.source {
            Source::Documents(d) => f(d),
            Source::File(c) => f(&FileLookup(c)),
        }
    }

    /// `ty -> QualifiedName`: the type that `ty` names, a type of the
    /// declarations; a name that does not parse is refused as
    /// `type_name_invalid`, and a type that the declarations lack as
    /// `unknown_type`, which states the kind of the declarations' lookup
    /// ([`Relation::unknown_type_in`]).
    /// spec: R8/cleanup#pythons-refusals
    fn named(&self, py: Python<'_>, ty: &str) -> PyResult<QualifiedName> {
        let q = QualifiedName::parse(ty).map_err(|e| {
            let (code, message) = e.type_fault();
            refusal(py, code, message)
        })?;
        if self.with(|l| l.find(&q).is_some()) {
            return Ok(q);
        }
        let lookup = match self.source {
            Source::Documents(_) => LookupKind::Documents,
            Source::File(_) => LookupKind::File,
        };
        let r = Relation::unknown_type_in(ty, lookup);
        Err(recorded(py, &Diagnostic::refusal(&r, &Neutral)))
    }

    fn validated(&self, q: &QualifiedName, n: &Node, options: Options) -> Checked {
        // A check runs no Python code, so no call waits for its own lock. An
        // entry of the cache is whole or absent, also after a panic.
        let mut cache = self.cache.lock().unwrap_or_else(PoisonError::into_inner);
        self.with(|l| check_access(PyView::new(n), q, l, &mut cache, options))
    }

    /// The tree of `value`, a valid value of the type `ty`.
    fn valid(&self, ty: &str, value: &Bound<'_, PyAny>) -> PyResult<(QualifiedName, Node)> {
        let py = value.py();
        let q = self.named(py, ty)?;
        let context = Context::of(Site::Value, &q.to_string());
        let n = captured(value, &context)?;
        let errors = self.validated(&q, &n, Options::default()).errors;
        if errors.is_empty() {
            return Ok((q, n));
        }
        let (code, text) = self.with(|l| value_refusal(&errors, &context, &NoObjects, l, &Neutral));
        Err(refusal(py, &code, text))
    }
}

#[pymethods]
impl Declarations {
    /// The declarations of `documents`, IR documents as JSON text. Raises
    /// `R8Error` for a document that does not read or fails its checks.
    #[new]
    fn new(py: Python<'_>, documents: Vec<String>) -> PyResult<Self> {
        let docs = DocumentSet::from_json(&documents, &rtemis_r8::rules::NoLookup)
            .map_err(|e| declaration_refusal(py, &[DeclError::not_read(e)]))?;
        // The first document with problems refuses the set, with each of its
        // problems.
        for doc in docs.documents() {
            let problems = check_document(doc);
            if !problems.is_empty() {
                return Err(declaration_refusal(py, &problems));
            }
        }
        let docs = Arc::new(docs);
        Ok(Declarations::of(Source::Documents(Snapshot::new(docs))))
    }

    /// The problems of `value` as a value of the type `type`, and the changes
    /// that its stored form makes, each a dictionary. Raises `R8Error` for an
    /// object that R8 reads in no form, before any check: a key that is not a
    /// `str` (`type_mismatch`) and a value that nests without end
    /// (`too_deep`). spec: R8/cleanup#pythons-refusals
    #[pyo3(signature = (r#type, value, *, reorder_levels = false, round_to_microsecond = false, drop_members = false))]
    fn check<'py>(
        &self,
        py: Python<'py>,
        r#type: &str,
        value: &Bound<'py, PyAny>,
        reorder_levels: bool,
        round_to_microsecond: bool,
        drop_members: bool,
    ) -> PyResult<(Bound<'py, PyList>, Bound<'py, PyList>)> {
        let q = self.named(py, r#type)?;
        let n = captured(value, &Context::of(Site::Value, &q.to_string()))?;
        let options = Options {
            reorder_levels,
            round_to_microsecond,
            drop_members,
            ..Options::default()
        };
        let checked = self.validated(&q, &n, options);
        let (errors, changes) = (PyList::empty(py), PyList::empty(py));
        for e in &checked.errors {
            errors.append(problem(py, e)?)?;
        }
        for c in &checked.changes {
            let d = PyDict::new(py);
            d.set_item("code", c.code)?;
            d.set_item("path", &c.path)?;
            d.set_item("count", c.converted.items())?;
            changes.append(d)?;
        }
        Ok((errors, changes))
    }

    /// The RFC 8785 canonical text of a valid value.
    fn canonical(&self, r#type: &str, value: &Bound<'_, PyAny>) -> PyResult<String> {
        let (q, n) = self.valid(r#type, value)?;
        Ok(self.with(|l| canonical_access(PyView::new(&n), &q, l)))
    }

    /// The document of a valid value: its envelope and its fields.
    fn document(&self, r#type: &str, value: &Bound<'_, PyAny>) -> PyResult<String> {
        let (q, n) = self.valid(r#type, value)?;
        Ok(self.with(|l| document_access(PyView::new(&n), &q, l)))
    }

    /// The content hash of a valid value, `sha256:<hex>`.
    fn hash(&self, r#type: &str, value: &Bound<'_, PyAny>) -> PyResult<String> {
        let (q, n) = self.valid(r#type, value)?;
        Ok(self.with(|l| content_hash(PyView::new(&n), &q, l, &HashOptions::default())))
    }

    /// The bytes of the `.r8d` file of a valid value.
    fn write_r8d<'py>(
        &self,
        py: Python<'py>,
        r#type: &str,
        value: &Bound<'py, PyAny>,
    ) -> PyResult<Bound<'py, PyBytes>> {
        let (q, n) = self.valid(r#type, value)?;
        let bytes = self
            .with(|l| write(Vec::new(), PyView::new(&n), &q, l))
            .map_err(|e| file_refusal(py, &e))?;
        Ok(PyBytes::new(py, &bytes))
    }
}

/// The value of the `.r8d` file `bytes`, read by the declarations that the
/// file holds: its qualified type, its Python object, and its declarations.
#[pyfunction]
fn read_r8d<'py>(
    py: Python<'py>,
    bytes: &[u8],
) -> PyResult<(String, Bound<'py, PyAny>, Declarations)> {
    let mut reader = Reader::open(Cursor::new(bytes)).map_err(|e| file_refusal(py, &e))?;
    let contents = Box::new(reader.contents().clone());
    let value = reader
        .build(&mut objects::Objects {
            py,
            lookup: &contents.lookup,
        })
        .map_err(|e| file_refusal(py, &e))?;
    Ok((
        contents.type_name.to_string(),
        value,
        Declarations::of(Source::File(contents)),
    ))
}

// The module reads the cells of arrays in place, which a thread of a
// free-threaded interpreter could write meanwhile.
#[pymodule(gil_used = true)]
mod _core {
    #[pymodule_export]
    use super::{Declarations, R8Error, check_declarations, ir_same, math_library, read_r8d};
}
