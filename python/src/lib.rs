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
use rtemis_r8::canonical::{canonical_access, document_access};
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::hash::{HashOptions, content_hash};
use rtemis_r8::ir::{IrDocument, check_document};
use rtemis_r8::math::{MathLibrary, library, set_library};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::r8d::{Contents, FileLookup, R8dError, Reader, write};
use rtemis_r8::rules::{DocumentSet, TypeLookup};
use rtemis_r8::validate::{Checked, Options, RuleCache, ValueError, check_access};

mod capture;
mod objects;
mod view;

use capture::{Node, capture};
use view::PyView;

create_exception!(
    rtemis.r8._core,
    R8Error,
    PyValueError,
    "A refusal of R8's core, with its stable code in `code`."
);

/// The refusal `code`, whose message is `message`.
fn refusal(py: Python<'_>, code: &str, message: String) -> PyErr {
    let e = R8Error::new_err(message);
    match e.value(py).setattr("code", code) {
        Ok(()) => e,
        Err(failed) => failed,
    }
}

fn file_refusal(py: Python<'_>, e: &R8dError) -> PyErr {
    refusal(
        py,
        e.code(),
        e.text("the file", &rtemis_r8::problem::Neutral),
    )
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
        Err(e) => {
            return Err(refusal(
                py,
                "ir_not_read",
                format!("the IR document does not read: {e}"),
            ));
        }
    };
    let out = PyList::empty(py);
    for e in problems {
        let d = PyDict::new(py);
        d.set_item("code", e.code)?;
        d.set_item("path", &e.path)?;
        d.set_item("message", &e.message)?;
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
fn math_library(py: Python<'_>, name: Option<&str>) -> PyResult<&'static str> {
    if let Some(name) = name {
        set_library(MathLibrary::parse(name).ok_or_else(|| {
            let message = format!("the math library is \"platform\" or \"portable\", not {name:?}");
            refusal(py, "math_library", message)
        })?);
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

    fn named(&self, py: Python<'_>, ty: &str) -> PyResult<QualifiedName> {
        let q = QualifiedName::parse(ty)
            .map_err(|e| refusal(py, "type_name_invalid", format!("`{ty}`: {e}")))?;
        if self.with(|l| l.find(&q).is_some()) {
            return Ok(q);
        }
        Err(refusal(
            py,
            "type_unknown",
            format!("`{ty}` is not a type of the declarations"),
        ))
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
        let n = capture(value)?;
        let checked = self.validated(&q, &n, Options::default());
        match checked.errors.first() {
            None => Ok((q, n)),
            Some(e) => Err(refusal(
                py,
                e.code,
                format!("invalid `{q}` at `{}`: {}", e.path, e.message),
            )),
        }
    }
}

#[pymethods]
impl Declarations {
    /// The declarations of `documents`, IR documents as JSON text. Raises
    /// `R8Error` for a document that does not read or fails its checks.
    #[new]
    fn new(py: Python<'_>, documents: Vec<String>) -> PyResult<Self> {
        let docs =
            DocumentSet::from_json(&documents, &rtemis_r8::rules::NoLookup).map_err(|e| {
                refusal(
                    py,
                    "ir_not_read",
                    format!("the IR documents do not read: {e}"),
                )
            })?;
        for doc in docs.documents() {
            if let Some(e) = check_document(doc).first() {
                return Err(refusal(py, e.code, format!("`{}`: {}", e.path, e.message)));
            }
        }
        let docs = Arc::new(docs);
        Ok(Declarations::of(Source::Documents(Snapshot::new(docs))))
    }

    /// The problems of `value` as a value of the type `type`, and the changes
    /// that its stored form makes, each a dictionary.
    #[pyo3(signature = (r#type, value, *, reorder_levels = false, round_to_microsecond = false, drop_members = false, sort_names = false))]
    #[allow(clippy::too_many_arguments)]
    fn check<'py>(
        &self,
        py: Python<'py>,
        r#type: &str,
        value: &Bound<'py, PyAny>,
        reorder_levels: bool,
        round_to_microsecond: bool,
        drop_members: bool,
        sort_names: bool,
    ) -> PyResult<(Bound<'py, PyList>, Bound<'py, PyList>)> {
        let q = self.named(py, r#type)?;
        let n = capture(value)?;
        let options = Options {
            reorder_levels,
            round_to_microsecond,
            drop_members,
            sort_names,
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
