//! The field types of Python: [`FieldType`], a type of the core's IR, and
//! [`field_type`], which reads the arguments of a constructor of the package
//! (`rtemis/r8/_types.py`) and builds the type.
//!
//! The core declares the type of each argument ([`arguments::field_type()`]) and
//! the rules over the arguments ([`arguments::rules()`]), builds the type
//! ([`build`]), and words each refusal, which is a `DeclarationError`.

use pyo3::prelude::*;
use pyo3::sync::PyOnceLock;
use pyo3::types::{
    PyBool, PyCFunction, PyDict, PyFloat, PyFunction, PyInt, PyList, PyTuple, PyType,
};
use rtemis_r8::arguments;
use rtemis_r8::diagnostic::call::type_text;
use rtemis_r8::diagnostic::messages::build::{Described, refusal as build_refusal};
use rtemis_r8::diagnostic::problems::{Context, Site};
use rtemis_r8::diagnostic::{Object, Received};
use rtemis_r8::identity::type_digest;
use rtemis_r8::ir::build::{self, BuildError, DoubleSpec};
use rtemis_r8::ir::{self, Literal, LiteralRef};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::{PythonSyntax, Segment};
use rtemis_r8::rules::NoLookup;
use rtemis_r8::validate::{ErrorList, ValueError};

use crate::capture::{Node, Refused, capture};
use crate::declare::declaration_of;
use crate::missing::is_missing;
use crate::tables::table_declaration_of;
use crate::value::Value;
use crate::view::PyView;
use crate::{coded, unbuilt, worded};

/// The type of a field, a column, or an argument, which a `type_*()` function
/// gives.
///
/// Two types are equal where they declare the same values, whatever the class of
/// the numbers given: `type_double(min=0) == type_double(min=0.0)`. A type is
/// immutable and hashable, and `repr()` gives the call that makes it.
#[pyclass(frozen, module = "rtemis.r8")]
pub struct FieldType(pub(crate) ir::FieldType);

#[pymethods]
impl FieldType {
    fn __repr__(&self) -> String {
        type_text(&self.0, &PythonSyntax)
    }

    /// Another object is not equal to a type, by Python's own `==`.
    fn __eq__(&self, other: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let py = other.py();
        Ok(match other.cast::<FieldType>() {
            Ok(o) => (type_digest(&self.0) == type_digest(&o.get().0))
                .into_pyobject(py)?
                .to_owned()
                .into_any()
                .unbind(),
            Err(_) => py.NotImplemented(),
        })
    }

    fn __hash__(&self) -> u64 {
        let digest = type_digest(&self.0);
        let first = digest.0.first_chunk().expect("digest");
        u64::from_le_bytes(*first)
    }
}

/// `(code, message) -> DeclarationError`: the refusal of a declaration.
pub(crate) fn declined(py: Python<'_>, code: &str, message: String) -> PyErr {
    static CLASS: PyOnceLock<Py<PyType>> = PyOnceLock::new();
    match CLASS.import(py, "rtemis.r8._errors", "DeclarationError") {
        Ok(class) => coded(py, PyErr::from_type(class.clone(), message), code),
        Err(failed) => failed,
    }
}

/// `(function, argument) -> key`: the key by which the core declares the type of an
/// argument ([`arguments::field_type()`]); `None` for a field type.
fn key(function: &str, argument: &str) -> Option<&'static str> {
    Some(match (function, argument) {
        ("R8::type_integer", "min" | "max") => "integer_bound",
        ("R8::type_integer", "values") => "integer_numbers",
        ("R8::type_character", "values") => "strings",
        (_, "secondary_files" | "must_contain") => "strings",
        (_, "values") => "numbers",
        (_, "min" | "max" | "exclusive_min" | "exclusive_max") => "bound",
        (_, "min_length" | "max_length" | "nrow" | "ncol") => "length",
        (_, "dim") => "lengths",
        (_, "levels") => "levels",
        (_, "format" | "name" | "pattern" | "zone" | "invariant" | "when" | "id") => "string",
        (_, "description" | "unit" | "namespace" | "tag") => "string",
        (_, "version") => "count",
        (_, "type" | "keys" | "default" | "rules") => return None,
        _ => "flag",
    })
}

/// The arguments of a call as Python gives them.
pub(crate) struct Given<'a, 'py>(pub(crate) &'a Bound<'py, PyDict>);

impl Described for Given<'_, '_> {
    /// The kind of the argument `name`; a class, such as `float`, by its name.
    fn received(&self, name: &str) -> Received {
        match self.0.get_item(name).ok().flatten() {
            Some(x) => received_of(&x),
            None => Received::of(Object::Null),
        }
    }
}

/// What a message states of the object `x`.
pub(crate) fn received_of(x: &Bound<'_, PyAny>) -> Received {
    let sized = |object| Received {
        length: x.len().ok().map(|n| n as u64),
        ..Received::of(object)
    };
    let typed = |object, name: &QualifiedName| Received {
        class: Some(name.to_string()),
        ..Received::of(object)
    };
    if x.is_none() {
        Received::of(Object::Null)
    } else if is_missing(x).unwrap_or(false) {
        Received {
            class: Some("`r8.missing`".to_string()),
            ..Received::of(Object::Null)
        }
    } else if let Ok(v) = x.cast::<Value>() {
        typed(Object::Value, v.get().0.value_type().name())
    } else if let Some(d) = declaration_of(x) {
        let d = d.get();
        match d.variant() {
            Some(v) => Received {
                text: Some(v.to_string()),
                ..typed(Object::Variant, d.ty.name())
            },
            None => typed(Object::Type, d.ty.name()),
        }
    } else if let Some(d) = table_declaration_of(x) {
        typed(Object::Type, d.get().type_name())
    } else if let Ok(t) = x.cast::<FieldType>() {
        Received {
            text: Some(t.get().__repr__()),
            ..Received::of(Object::FieldType)
        }
    } else if let Ok(t) = x.extract::<String>() {
        Received {
            text: Some(t),
            ..Received::of(Object::Text)
        }
    } else if x.is_instance_of::<PyBool>() {
        Received {
            text: x.repr().ok().map(|t| t.to_string()),
            ..Received::of(Object::Logical)
        }
    } else if x.is_instance_of::<PyInt>() || x.is_instance_of::<PyFloat>() {
        Received {
            text: x.repr().ok().map(|t| t.to_string()),
            ..Received::of(Object::Number)
        }
    } else if x.is_instance_of::<PyList>() || x.is_instance_of::<PyTuple>() {
        sized(Object::List)
    } else if x.is_instance_of::<PyFunction>() || x.is_instance_of::<PyCFunction>() {
        Received::of(Object::Function)
    } else {
        let name = |t: &Bound<'_, PyType>| t.name().ok().map(|n| n.to_string());
        Received {
            class: name(&x.get_type()),
            text: x.cast::<PyType>().ok().and_then(name),
            ..Received::of(Object::Other)
        }
    }
}

/// The arguments of a call that have a declared type, each read as a value of it.
pub(crate) struct Read(Vec<(Box<str>, Literal)>);

impl Read {
    fn get(&self, name: &str) -> Option<&Literal> {
        self.0.iter().find(|(k, _)| **k == *name).map(|(_, v)| v)
    }
    pub(crate) fn number(&self, name: &str) -> Option<f64> {
        number(self.get(name)?)
    }
    pub(crate) fn flag(&self, name: &str) -> bool {
        matches!(self.get(name), Some(Literal::Logical(true)))
    }
    pub(crate) fn text(&self, name: &str) -> Option<&str> {
        text(self.get(name)?)
    }
    /// The items of the list `name`, each by `of`.
    fn items<'a, T>(&'a self, name: &str, of: fn(&'a Literal) -> Option<T>) -> Option<Vec<T>> {
        match self.get(name)? {
            Literal::List(items) => items.iter().map(of).collect(),
            _ => None,
        }
    }
    fn numbers(&self, name: &str) -> Option<Vec<f64>> {
        self.items(name, number)
    }
    fn texts(&self, name: &str) -> Option<Vec<String>> {
        self.items(name, |l| text(l).map(str::to_string))
    }
}

fn number(l: &Literal) -> Option<f64> {
    match l {
        Literal::Integer(i) => Some(f64::from(*i)),
        Literal::Double(x) => Some(x.get()),
        _ => None,
    }
}

fn text(l: &Literal) -> Option<&str> {
    match l {
        Literal::Character(t) => Some(t),
        _ => None,
    }
}

/// Why the arguments of a call are not read.
enum Unread {
    /// An exception that Python raised.
    Python(PyErr),
    /// The problems of the arguments.
    Problems(Vec<ValueError>),
}

impl From<PyErr> for Unread {
    fn from(e: PyErr) -> Self {
        Unread::Python(e)
    }
}

/// `(function, arguments) -> Read`: the arguments with a declared type, or the
/// problems of those that fail it, then of the rules over the arguments. `None`
/// leaves an argument out, but a flag, and an argument that takes a list takes one
/// value as well.
fn read(function: &str, given: &Bound<'_, PyDict>) -> Result<Read, Unread> {
    let mut errors: Vec<ValueError> = Vec::new();
    let mut values = Vec::new();
    for (name, x) in given {
        let name: String = name.extract()?;
        let Some(key) = key(function, &name) else {
            continue;
        };
        if x.is_none() && key != "flag" {
            continue;
        }
        let ty = arguments::field_type(key).expect("declared");
        let mut node = match capture(&x) {
            Ok(n) => n,
            Err(Refused::Form(f, mut path)) => {
                path.insert(0, Segment::Field(name));
                errors.push(ValueError::of_form(f, path));
                continue;
            }
            Err(Refused::Python(e)) => return Err(e.into()),
        };
        let one = matches!(
            node,
            Node::Str(_) | Node::Int(_) | Node::BigInt(_) | Node::Float(_)
        );
        if one && matches!(ty, ir::FieldType::Vec { .. }) {
            node = Node::List(vec![node]);
        }
        let checked = arguments::check(key, &name, PyView::new(&node), &NoLookup);
        errors.extend(checked.into_iter().flat_map(|c| c.errors));
        if errors.is_empty() {
            let value = Literal::of(PyView::new(&node), &ty, &NoLookup).expect("checked");
            values.push((name.into_boxed_str(), value));
        }
    }
    if errors.is_empty()
        && let Ok(rules) = arguments::rules(function)
    {
        // The rules read each number as a double.
        let double = |(k, v): &(Box<str>, Literal)| match v {
            Literal::Integer(i) => (k.clone(), Literal::double(f64::from(*i))),
            v => (k.clone(), v.clone()),
        };
        let record = Literal::Record(values.iter().map(double).collect());
        let mut list = ErrorList::default();
        for (i, r) in rules.rules.iter().enumerate() {
            let rule = rules.compiled.get(i).map(|r| &**r);
            let view = LiteralRef::new(&record);
            list.check_rule((r, i), rule, view, &rules.fields, &NoLookup, "");
        }
        errors = list.into_errors();
    }
    match errors.is_empty() {
        true => Ok(Read(values)),
        false => Err(Unread::Problems(errors)),
    }
}

/// `object -> type`: the field type that `x` gives, itself one or the class of a struct,
/// of an enum, or of a table; `None` for another object, the class of a variant among
/// them.
pub(crate) fn declared_type(x: &Bound<'_, PyAny>) -> Option<ir::FieldType> {
    match x.cast::<FieldType>() {
        Ok(t) => Some(t.get().0.clone()),
        Err(_) => declaration_of(x)
            .filter(|d| d.get().variant().is_none())
            .map(|d| build::named_type(d.get().name.clone()))
            .or_else(|| {
                let d = table_declaration_of(x)?;
                Some(build::named_type(d.get().type_name().clone()))
            }),
    }
}

/// `(function, arguments) -> Read`: [`read`], whose refusal is raised as a
/// `DeclarationError`.
pub(crate) fn arguments_of(
    py: Python<'_>,
    function: &str,
    given: &Bound<'_, PyDict>,
) -> PyResult<Read> {
    read(function, given).map_err(|r| match r {
        Unread::Python(e) => e,
        Unread::Problems(errors) => {
            let (code, text) = worded(&errors, &Context::of(Site::Argument, ""));
            declined(py, &code, text)
        }
    })
}

/// `(function, arguments) -> type`: the type that the constructor `function` of the
/// package builds.
fn built(function: &str, given: &Bound<'_, PyDict>, x: &Read) -> Result<ir::FieldType, BuildError> {
    let argument = |name: &str| given.get_item(name).ok().flatten().filter(|t| !t.is_none());
    let element = || {
        argument("type")
            .and_then(|t| declared_type(&t))
            .ok_or(BuildError::NotFieldType)
    };
    let keys = || match argument("keys") {
        None => Ok(None),
        Some(k) => declared_type(&k).map(Some).ok_or(BuildError::Keys),
    };
    let (nrow, ncol) = (x.number("nrow"), x.number("ncol"));
    let round = x.flag("round_to_microsecond");
    match function {
        "R8::type_logical" => Ok(build::logical()),
        "R8::type_position" => Ok(ir::FieldType::Position),
        "R8::type_raw" => Ok(ir::FieldType::Raw),
        "R8::type_date" => Ok(ir::FieldType::Date),
        "R8::type_civil_datetime" => Ok(ir::FieldType::CivilDatetime),
        "R8::type_semi_structured" => Ok(ir::FieldType::SemiStructured),
        "R8::type_integer" => build::integer(
            x.number("min"),
            x.number("max"),
            x.numbers("values").as_deref(),
            x.flag("whole_doubles"),
        ),
        "R8::type_double" => build::double(DoubleSpec {
            min: x.number("min"),
            max: x.number("max"),
            exclusive_min: x.number("exclusive_min"),
            exclusive_max: x.number("exclusive_max"),
            infinite: x.flag("infinite"),
            nan: x.flag("nan"),
            values: x.numbers("values").as_deref(),
            integers: x.flag("integers"),
        }),
        "R8::type_character" => build::character(x.text("pattern"), x.texts("values")),
        "R8::type_file" => {
            let endings = x.texts("secondary_files").unwrap_or_default();
            build::file(x.text("format"), endings)
        }
        "R8::type_directory" => build::directory(x.texts("must_contain").unwrap_or_default()),
        "R8::type_factor" => {
            let levels = x.texts("levels").ok_or(BuildError::LevelsMissing)?;
            build::factor(levels, x.flag("ordered"), false)
        }
        "R8::type_factor_open" => Ok(build::factor_open(x.flag("ordered"), false)),
        "R8::type_posixct" => build::posixct(x.text("zone"), round),
        "R8::type_posixct_open" => Ok(build::posixct_open(round)),
        "R8::type_vec" => build::vec(
            element()?,
            x.number("min_length"),
            x.number("max_length"),
            x.flag("unique"),
        ),
        "R8::type_btree_map" => build::btree_map(element()?, keys()?),
        "R8::type_index_map" => build::index_map(element()?, keys()?),
        "R8::type_matrix" => build::matrix(element()?, nrow, ncol),
        "R8::type_sparse_matrix" => build::sparse_matrix(element()?, nrow, ncol),
        "R8::type_array" => build::array(element()?, x.numbers("dim").as_deref()),
        "R8::optional" => {
            let inner = element()?;
            build::check_option(&inner)?;
            build::option(inner)
        }
        f => unreachable!("`{f}`"),
    }
}

/// The type that the constructor `function` of the package, such as
/// `R8::type_double`, gives for its arguments, by name. Raises `DeclarationError` for arguments that declare no
/// type.
#[pyfunction]
pub fn field_type(
    py: Python<'_>,
    function: &str,
    arguments: &Bound<'_, PyDict>,
) -> PyResult<FieldType> {
    let x = arguments_of(py, function, arguments)?;
    let ty = built(function, arguments, &x).map_err(|e| {
        let d = build_refusal(&e, function, &Given(arguments), &PythonSyntax);
        let text = d.render(&PythonSyntax);
        match e {
            // The form of a missing value in Python is not built.
            BuildError::OptionAtomic { .. } => unbuilt(py, &d.code, text),
            _ => declined(py, &d.code, text),
        }
    })?;
    // One level more than the type given, which passed the same check.
    match ir::check_nesting(&ty, "/type") {
        Ok(()) => Ok(FieldType(ty)),
        Err(e) => Err(declined(py, e.code, ir::problem_lines(&[e], &PythonSyntax))),
    }
}
