//! Python binding of `rtemis-r8`.
//!
//! The module `rtemis.r8._core` gives the operations of the core over Python's
//! objects: the checks of declarations, the validation of a value, its
//! canonical form, its content hash, its `.r8d` file, and the table of the core
//! that it holds ([`table`]). Declarations are IR
//! documents as JSON text. Every decision is the core's; the binding captures
//! a value ([`capture`]), reads it through the value-access trait ([`view`]),
//! and builds the objects of a value read ([`objects`]).

use std::io::Cursor;
use std::sync::{Arc, Mutex, OnceLock, PoisonError};

use pyo3::create_exception;
use pyo3::exceptions::{PyBufferError, PyIndexError, PyNotImplementedError, PyValueError};
use pyo3::prelude::*;
use pyo3::type_object::PyTypeInfo;
use pyo3::types::{PyBytes, PyDict, PyList};
use rtemis_r8::Error;
use rtemis_r8::arguments;
use rtemis_r8::canonical::{canonical_access, document_access};
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::problems::{Context, NoObjects, Site, value_refusal};
use rtemis_r8::diagnostic::relations::{LookupKind, Relation};
use rtemis_r8::hash::{HashOptions, SensitiveMode, content_hash};
use rtemis_r8::ir::{DeclError, IrDocument, check_document, problem_lines};
use rtemis_r8::math::{MathLibrary, library, set_library};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::{PythonSyntax, Segment};
use rtemis_r8::r8d::{Contents, FileLookup, FileRefused, R8dError, Reader, write};
use rtemis_r8::registry::Registry;
use rtemis_r8::rules::{DocumentSet, NoLookup, TypeLookup};
use rtemis_r8::table::owned::{self, OwnedView};
use rtemis_r8::validate::{Change, Checked, Options, RuleCache, ValueError, check_access};

mod capture;
mod categorical;
mod declare;
mod documents;
mod expr;
mod file_value;
mod files;
mod given;
mod missing;
mod objects;
mod operations;
mod table;
mod table_files;
mod tables;
mod template;
mod types;
mod value;
mod verbs;
mod view;
mod viewer;

use capture::{Node, Refused, capture};
use table::{Column, Table};
use view::PyView;

create_exception!(
    rtemis.r8._core,
    R8Error,
    PyValueError,
    "A refusal of R8's core, with its stable code in `code`."
);

/// `(code, message) -> R8Error`: the refusal `code` with the message
/// `message`, which the core words.
fn refusal(py: Python<'_>, code: &str, message: String) -> PyErr {
    coded(py, R8Error::new_err(message), code)
}

/// `(exception, code) -> exception`: `e` with its attribute `code`.
fn coded(py: Python<'_>, e: PyErr, code: &str) -> PyErr {
    match e.value(py).setattr("code", code) {
        Ok(()) => e,
        Err(failed) => failed,
    }
}

/// `(code, message) -> exception`: an exception of the class `E` with the core's code and
/// message.
fn exception<E: PyTypeInfo>(py: Python<'_>, code: &str, message: String) -> PyErr {
    coded(py, PyErr::from_type(py.get_type::<E>(), message), code)
}

/// `Error -> R8Error`: the refusal of an operation of the core, its code and its
/// rendering in Python's syntax.
fn refused(py: Python<'_>, e: &Error) -> PyErr {
    recorded(py, &e.diagnostic(&PythonSyntax))
}

/// `object -> Node`: the tree of `x`, or `R8Error` of the core's record of
/// the refusal of one of its objects at the site `context`; an exception that
/// Python raised while it read `x` is raised as it is.
fn captured(x: &Bound<'_, PyAny>, context: &Context) -> PyResult<Node> {
    capture(x).map_err(|r| capture_refusal(x.py(), r, context))
}

/// [`captured()`] for a value of a declared type, whose dictionary's keys are the
/// names of its fields or columns, so that a refusal names the field `weights` as
/// every other problem of the value does.
fn captured_fields(x: &Bound<'_, PyAny>, context: &Context) -> PyResult<Node> {
    capture(x).map_err(|mut r| {
        if let Refused::Form(_, path) = &mut r
            && let Some(first) = path.first_mut()
            && let Segment::Key(name, _) = first
        {
            *first = Segment::Field(std::mem::take(name));
        }
        capture_refusal(x.py(), r, context)
    })
}

/// `problems -> (code, message)`: the refusal of the problems `errors` at the site
/// `context`, in Python's syntax ([`value_refusal`]).
fn worded(errors: &[ValueError], context: &Context) -> (String, String) {
    value_refusal(errors, context, &NoObjects, &NoLookup, &PythonSyntax)
}

/// The exception of the refusal `r` of a capture at the site `context`.
fn capture_refusal(py: Python<'_>, r: Refused, context: &Context) -> PyErr {
    match r {
        Refused::Python(e) => e,
        Refused::Form(f, path) => {
            let (code, text) = worded(&[ValueError::of_form(f, path)], context);
            refusal(py, &code, text)
        }
    }
}

/// `record -> R8Error`: the refusal of the core's record `d`, its code and its
/// rendering in Python's syntax.
fn recorded(py: Python<'_>, d: &Diagnostic) -> PyErr {
    refusal(py, &d.code, d.render(&PythonSyntax))
}

/// `record -> IndexError`: the refusal of a position that a sequence lacks, the
/// class by which Python ends the iteration of a sequence.
fn index_refusal(d: &Diagnostic) -> PyErr {
    PyIndexError::new_err(d.render(&PythonSyntax))
}

/// `why -> BufferError`: the refusal of the buffer of a column.
fn buffer_refusal(why: String) -> PyErr {
    PyBufferError::new_err(why)
}

/// `(code, message) -> NotImplementedError`: the refusal of a form that the module
/// does not build, in the core's words.
fn unbuilt(py: Python<'_>, code: &str, message: String) -> PyErr {
    coded(py, PyNotImplementedError::new_err(message), code)
}

/// Refuses `value`, the argument `name` of a call, unless it is a value of the
/// argument type that the core declares under `key` ([`arguments::field_type()`]).
fn argument(key: &str, name: &str, value: &Bound<'_, PyAny>) -> PyResult<()> {
    match argument_problem(key, name, value)? {
        None => Ok(()),
        Some((code, text)) => Err(refusal(value.py(), &code, text)),
    }
}

/// `(key, name, value) -> (code, message)`: why [`argument()`] refuses `value`; `None`
/// for a value of its type.
fn argument_problem(
    key: &str,
    name: &str,
    value: &Bound<'_, PyAny>,
) -> PyResult<Option<(String, String)>> {
    let context = Context::of(Site::Argument, name);
    let errors = match capture(value) {
        Err(Refused::Python(e)) => return Err(e),
        Err(Refused::Form(f, path)) => vec![ValueError::of_form(f, path)],
        Ok(n) => arguments::check(key, name, PyView::new(&n), &NoLookup)
            .map(|c| c.errors)
            .unwrap_or_default(),
    };
    Ok((!errors.is_empty()).then(|| worded(&errors, &context)))
}

/// The value of the option `name` that the text `value` names, by `parse`; the
/// core's declared argument of that name decides the texts that it takes.
fn word<T>(name: &str, value: &Bound<'_, PyAny>, parse: impl Fn(&str) -> Option<T>) -> PyResult<T> {
    argument(name, name, value)?;
    let text: String = value.extract()?;
    Ok(parse(&text).expect("declared"))
}

/// `R8dError -> R8Error`: the refusal of a `.r8d` file, the core's record of
/// a file that the call names as its bytes ([`FileRefused::of_bytes`]).
fn file_refusal(py: Python<'_>, e: &R8dError) -> PyErr {
    recorded(py, &FileRefused::of_bytes(e).record(&PythonSyntax))
}

/// `problems -> R8Error`: the refusal of a declaration's problems, the code of
/// the first and the core's line of each ([`problem_lines`]).
fn declaration_refusal(py: Python<'_>, problems: &[DeclError]) -> PyErr {
    let code = problems.first().map_or("declaration_not_read", |e| e.code);
    refusal(py, code, problem_lines(problems, &PythonSyntax))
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
    let message = e.sentence(&PythonSyntax);
    d.set_item("message", message.as_deref().unwrap_or(&e.message))?;
    if let Some(fix) = e.fix(&PythonSyntax) {
        d.set_item("suggestion", fix)?;
    }
    Ok(d)
}

/// The changes of storage `changes`, each a dictionary of its code, its JSON
/// Pointer, and the number of its cells.
fn changes_list<'py>(py: Python<'py>, changes: &[Change]) -> PyResult<Bound<'py, PyList>> {
    let out = PyList::empty(py);
    for c in changes {
        let d = PyDict::new(py);
        d.set_item("code", c.code)?;
        d.set_item("path", &c.path)?;
        d.set_item("count", c.converted.items())?;
        out.append(d)?;
    }
    Ok(out)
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
        d.set_item("message", e.message_in(&PythonSyntax))?;
        out.append(d)?;
    }
    Ok(out)
}

/// Whether the IR documents `written` read to the declarations of `original`
/// ([`DocumentSet::reads_same`]): `None` where `original` does not read. The
/// test of the corpus's round trips through Python's `json`.
#[pyfunction]
fn ir_same(original: Vec<String>, written: Vec<String>) -> Option<bool> {
    DocumentSet::reads_same(&original, &written)
}

/// The library of the powers, exponentials, and logarithms of expressions:
/// `"platform"`, the default, or `"portable"`, whose results are the same bits
/// on every platform and in every host. With `name`, sets it for the process.
#[pyfunction]
#[pyo3(signature = (name = None))]
fn math_library(name: Option<&Bound<'_, PyAny>>) -> PyResult<&'static str> {
    if let Some(name) = name {
        argument("math", "name", name)?;
        if let Some(l) = name.extract::<&str>().ok().and_then(MathLibrary::parse) {
            set_library(l);
        }
    }
    Ok(library().name())
}

/// A value that a call gives: the tree of Python's objects, or a table of the
/// core, which is read in place.
enum Given<'py> {
    Objects(Node),
    Table(Bound<'py, Table>),
}

/// Evaluates `$body` with `$v`, the handle of the value-access trait to the value
/// `$given`.
macro_rules! viewed {
    ($given:expr, |$v:ident| $body:expr) => {
        match $given {
            Given::Objects(n) => {
                let $v = PyView::new(n);
                $body
            }
            Given::Table(t) => {
                let $v = OwnedView::new(&t.get().cells);
                $body
            }
        }
    };
}

/// The value `x` as a call gives it, or the refusal of one of its objects
/// ([`captured_fields()`]).
fn given<'py>(x: &Bound<'py, PyAny>, context: &Context) -> PyResult<Given<'py>> {
    match x.cast::<Table>() {
        Ok(t) => Ok(Given::Table(t.clone())),
        Err(_) => captured_fields(x, context).map(Given::Objects),
    }
}

/// The source of the declarations.
enum Source {
    /// IR documents, whose types compile once, each on its first use.
    Documents(Snapshot),
    /// A `.r8d` file, whose footer states the relations of types that its
    /// values of `dyn()` and `type_subtype()` hold; its types compile once,
    /// over the file's lookup ([`FileLookup`]).
    /// The second member is a snapshot of the same declarations, for the
    /// tables of the core, made on its first use: no column holds a value
    /// whose check reads the relations.
    File(Box<Contents>, OnceLock<Snapshot>),
}

/// The declarations of IR documents, one per namespace, or of a `.r8d` file,
/// and the operations on values of their types.
#[pyclass(frozen, module = "rtemis.r8._core")]
pub struct Declarations {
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
            Source::File(c, _) => f(&FileLookup(c)),
        }
    }

    /// The declarations as the tables of the core read them.
    fn snapshot(&self) -> &Snapshot {
        match &self.source {
            Source::Documents(d) => d,
            Source::File(c, docs) => docs.get_or_init(|| Snapshot::new(Arc::new(c.lookup.clone()))),
        }
    }

    /// `ty -> QualifiedName`: the type that `ty` names, a type of the
    /// declarations; a name that does not parse is refused as
    /// `type_name_invalid`, and a type that the declarations lack as
    /// `unknown_type`, which states the kind of the declarations' lookup
    /// ([`Relation::unknown_type_in`]).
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
            Source::File(..) => LookupKind::File,
        };
        let r = Relation::unknown_type_in(ty, lookup);
        Err(recorded(py, &Diagnostic::refusal(&r, &PythonSyntax)))
    }

    fn validated(&self, q: &QualifiedName, x: &Given<'_>, options: Options) -> Checked {
        // A check runs no Python code, so no call waits for its own lock. An
        // entry of the cache is whole or absent, also after a panic.
        let mut cache = self.cache.lock().unwrap_or_else(PoisonError::into_inner);
        self.with(|l| viewed!(x, |v| check_access(v, q, l, &mut cache, options)))
    }

    /// `value`, a valid value of the type `ty`. A table of that type is one, where
    /// it was made under this declaration of it ([`owned::Table::with_registered_type()`]), so its
    /// cells are not checked again.
    fn valid<'py>(
        &self,
        ty: &str,
        value: &Bound<'py, PyAny>,
    ) -> PyResult<(QualifiedName, Given<'py>)> {
        let py = value.py();
        let q = self.named(py, ty)?;
        let context = Context::of(Site::Value, &q.to_string());
        let n = given(value, &context)?;
        if let Given::Table(t) = &n
            && *t.get().cells.type_name() == q
        {
            let docs = self.snapshot();
            if let Err(e) = t.get().cells.with_registered_type(docs) {
                return Err(refused(py, &e));
            }
            return Ok((q, n));
        }
        let errors = self.validated(&q, &n, Options::default()).errors;
        if errors.is_empty() {
            return Ok((q, n));
        }
        let (code, text) =
            self.with(|l| value_refusal(&errors, &context, &NoObjects, l, &PythonSyntax));
        Err(refusal(py, &code, text))
    }
}

#[pymethods]
impl Declarations {
    /// The declarations of `documents`, IR documents as JSON text, and those of the
    /// namespace `R8`, where no document is of that namespace. Raises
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
        // The namespace of R8's own declarations, `R8::Raven` among them, which every
        // host holds, where the documents declare none.
        let own = Registry::new().snapshot();
        let own = own.document_set().documents();
        let mut documents = docs.into_documents();
        let has = |d: &IrDocument| documents.iter().any(|x| x.namespace == d.namespace);
        let own: Vec<_> = own.iter().filter(|d| !has(d)).cloned().collect();
        documents.extend(own);
        let docs = Arc::new(DocumentSet::from(documents));
        Ok(Declarations::of(Source::Documents(Snapshot::new(docs))))
    }

    /// The problems of `value` as a value of the type `type`, and the changes
    /// that its stored form makes, each a dictionary. Raises `R8Error` for an
    /// object that R8 reads in no form, before any check: a key that is not a
    /// `str` (`type_mismatch`) and a value that nests without end
    /// (`too_deep`).
    #[pyo3(signature = (r#type, value, *, reorder_levels = false, round_to_microsecond = false, convert_zones = false, drop_members = false))]
    #[allow(clippy::too_many_arguments)]
    fn check<'py>(
        &self,
        py: Python<'py>,
        r#type: &str,
        value: &Bound<'py, PyAny>,
        reorder_levels: bool,
        round_to_microsecond: bool,
        convert_zones: bool,
        drop_members: bool,
    ) -> PyResult<(Bound<'py, PyList>, Bound<'py, PyList>)> {
        let q = self.named(py, r#type)?;
        let n = given(value, &Context::of(Site::Value, &q.to_string()))?;
        let options = Options {
            reorder_levels,
            round_to_microsecond,
            convert_zones,
            drop_members,
            ..Options::default()
        };
        let checked = self.validated(&q, &n, options);
        let errors = PyList::empty(py);
        for e in &checked.errors {
            errors.append(problem(py, e)?)?;
        }
        Ok((errors, changes_list(py, &checked.changes)?))
    }

    /// The table of the type `type` that `value` holds, its cells copied into the
    /// memory of the core, and the changes that its stored form makes, each a
    /// dictionary. The value is checked whole first. Raises `R8Error` for a
    /// value that is not valid and for a type that is no table type.
    #[pyo3(signature = (r#type, value, *, reorder_levels = false, round_to_microsecond = false, convert_zones = false))]
    fn table<'py>(
        slf: &Bound<'py, Self>,
        py: Python<'py>,
        r#type: &str,
        value: &Bound<'py, PyAny>,
        reorder_levels: bool,
        round_to_microsecond: bool,
        convert_zones: bool,
    ) -> PyResult<(Table, Bound<'py, PyList>)> {
        let this = slf.get();
        let q = this.named(py, r#type)?;
        let context = Context::of(Site::Value, &q.to_string());
        let x = given(value, &context)?;
        let options = Options {
            reorder_levels,
            round_to_microsecond,
            convert_zones,
            ..Options::default()
        };
        let docs = this.snapshot();
        let (cells, notes) = viewed!(&x, |v| owned::Table::from_access(v, &q, docs, options))
            .map_err(|e| {
                // A value's refusal has the code of its first problem.
                let d = e.diagnostic(&PythonSyntax);
                let code = d.problems.first().map_or(&d.code, |p| &p.code);
                refusal(py, code, d.render(&PythonSyntax))
            })?;
        let declarations = slf.clone().unbind();
        let made = Table {
            cells,
            declarations,
        };
        Ok((made, changes_list(py, &notes.changes)?))
    }

    /// The RFC 8785 canonical text of a valid value.
    fn canonical(&self, r#type: &str, value: &Bound<'_, PyAny>) -> PyResult<String> {
        let (q, n) = self.valid(r#type, value)?;
        Ok(self.with(|l| viewed!(&n, |v| canonical_access(v, &q, l))))
    }

    /// The document of a valid value: its envelope and its fields.
    fn document(&self, r#type: &str, value: &Bound<'_, PyAny>) -> PyResult<String> {
        let (q, n) = self.valid(r#type, value)?;
        Ok(self.with(|l| viewed!(&n, |v| document_access(v, &q, l))))
    }

    /// The content hash of a valid value, `sha256:<hex>`, its sensitive content included.
    fn hash(&self, r#type: &str, value: &Bound<'_, PyAny>) -> PyResult<String> {
        let (q, n) = self.valid(r#type, value)?;
        let options = HashOptions {
            sensitive: SensitiveMode::Include,
            ..HashOptions::default()
        };
        let hash = self.with(|l| viewed!(&n, |v| content_hash(v, &q, l, &options)));
        Ok(hash.unwrap_or_else(|_| unreachable!()))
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
            .with(|l| viewed!(&n, |v| write(Vec::new(), v, &q, l)))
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
        Declarations::of(Source::File(contents, OnceLock::new())),
    ))
}

/// The messages so far that end without a suggestion that the core has, each its code and
/// the functions suggested, for the tests; none in a release build.
#[pyfunction]
fn messages_without_suggestion() -> Vec<String> {
    #[cfg(debug_assertions)]
    return rtemis_r8::diagnostic::left_out::messages();
    #[cfg(not(debug_assertions))]
    Vec::new()
}

/// The text of each suggestion that a message has given so far, for the tests; none in a
/// release build.
#[pyfunction]
fn suggestions_given() -> Vec<String> {
    #[cfg(debug_assertions)]
    return rtemis_r8::diagnostic::suggested::texts();
    #[cfg(not(debug_assertions))]
    Vec::new()
}

// The module reads the cells of arrays in place, which a thread of a
// free-threaded interpreter could write meanwhile.
#[pymodule(gil_used = true)]
mod _core {
    #[pymodule_export]
    use super::{
        Column, Declarations, R8Error, Table, categorical::Categorical, categorical::Labels,
        categorical::Ordinal, categorical::refuse_level, categorical::refuse_levels,
        check_declarations, declare::ColumnCall, declare::Declaration, declare::Field,
        declare::Rule, declare::annotated_class, declare::column, declare::declare_enum,
        declare::declare_struct, declare::declare_table, declare::field, declare::refuse_enum_call,
        declare::refuse_extension, declare::refuse_subclass, declare::refuse_variant,
        declare::rule, documents::read_document, documents::type_schema, documents::write_document,
        expr::Columns, expr::Expr, expr::call_function, expr::columns, expr::functions,
        file_value::Directory, file_value::File, file_value::FileContents, files::content_hash,
        files::declaration_hash, files::read, files::write, ir_same, math_library,
        messages_without_suggestion, missing::refuse_missing, missing::refuse_missing_items,
        read_r8d, suggestions_given, table_files::read_table, table_files::write_table,
        tables::ColumnKey, tables::TableDeclaration, tables::TableValue, types::FieldType,
        types::field_type, value::Member, value::Value, value::expose, value::hold_class,
        value::members, verbs::bind_tables, verbs::refuse_arguments, verbs::table_verb,
        viewer::Viewers, viewer::refuse_view, viewer::table_not_held,
    };
}
