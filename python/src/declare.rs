//! The class statement of a struct: [`Rule`], [`Field`], and [`declare_struct`],
//! by which the metaclass of `r8.Struct` (`rtemis/r8/_struct.py`) declares a class
//! in the registry of the process.
//!
//! The package reads the statement, its annotations among it; the core states the
//! Python type as which each field reads ([`annotation`]), checks the declaration,
//! and words each refusal, which is a `DeclarationError`.

use std::cell::OnceCell;
use std::sync::OnceLock;

use pyo3::IntoPyObjectExt;
use pyo3::PyClass;
use pyo3::prelude::*;
use pyo3::types::{PyDict, PyEllipsis, PyList, PyString, PyTuple};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::call::{CallExpr, call, expression, type_text};
use rtemis_r8::diagnostic::messages::Message;
use rtemis_r8::diagnostic::messages::build::refusal as build_refusal;
use rtemis_r8::diagnostic::messages::class_statement::{
    AnnotationUndefined, ClassNamespaceMissing, ClassOutdated, ClassRules, FieldAnnotation,
    FieldAnnotationMissing, FieldTypeMissing, Unbuilt, rule_text, unbuilt as unbuilt_part,
};
use rtemis_r8::diagnostic::python_text::{MISSING, attribute as attribute_text, unbuilt_text};
use rtemis_r8::identity::{Digest, rule_digest};
use rtemis_r8::ir::build::{self, BuildError, FieldDefault, FieldSpec, StructSpec};
use rtemis_r8::ir::{self, RuleDef, TypeDef};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::problem::{Annotation, PythonSyntax, annotation};
use rtemis_r8::registry::Registry;
use rtemis_r8::rules::{ExprPlace, SessionValue, SessionValues, parse};
use rtemis_r8::validate::ValueError;
use rtemis_r8::value::{Cell, ValueType};

use crate::capture::{Node, Refused, capture_held};
use crate::given::Arg;
use crate::types::{Given, arguments_of, declared_type, declined, received_of};
use crate::unbuilt;
use crate::value::object;

/// The registry of the process, whose first declarations are those of the
/// namespace `R8`.
pub(crate) fn registry() -> &'static Registry {
    static REGISTRY: OnceLock<Registry> = OnceLock::new();
    REGISTRY.get_or_init(|| Registry::with_host(Name::new("python").expect("name")))
}

/// `record -> DeclarationError`.
fn declined_record(py: Python<'_>, d: &Diagnostic) -> PyErr {
    declined(py, &d.code, d.render(&PythonSyntax))
}

/// `message -> DeclarationError`.
fn declined_message(py: Python<'_>, m: &dyn Message) -> PyErr {
    declined_record(py, &Diagnostic::message(m, &PythonSyntax))
}

/// `part -> NotImplementedError`: the refusal of a part that is not built.
pub(crate) fn unbuilt_error(py: Python<'_>, part: Unbuilt<'_>) -> PyErr {
    let d = unbuilt_part(part, &PythonSyntax);
    unbuilt(py, &d.code, d.render(&PythonSyntax))
}

/// A rule of a declared type, which `r8.rule()` gives.
///
/// Two rules are equal where they state one condition with one description and one
/// ID. A rule is immutable and hashable, and `repr()` gives the call that makes it.
#[pyclass(frozen, module = "rtemis.r8")]
pub struct Rule(RuleDef);

#[pymethods]
impl Rule {
    fn __repr__(&self) -> String {
        let mut a = vec![("", expression(&self.0.invariant))];
        a.extend(self.0.when.iter().map(|w| ("when", expression(w))));
        let text = |t: &str| CallExpr::Text(t.to_string());
        a.extend((self.0.description.iter()).map(|d| ("description", text(d))));
        a.extend(self.0.id.iter().map(|i| ("id", text(i.as_str()))));
        rtemis_r8::problem::Syntax::call(&PythonSyntax, &call("R8::rule", &a))
    }

    /// Another object is not equal to a rule, by Python's own `==`.
    fn __eq__(&self, other: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let same = |o: &Bound<'_, Rule>| rule_digest(&self.0) == rule_digest(&o.get().0);
        equality(other, same)
    }

    fn __hash__(&self) -> u64 {
        first_bytes(&rule_digest(&self.0))
    }
}

/// The result of `==` with `other`: `same` of an object of the class `T`, and
/// `NotImplemented` for another object.
pub(crate) fn equality<T: PyClass>(
    other: &Bound<'_, PyAny>,
    same: impl FnOnce(&Bound<'_, T>) -> bool,
) -> PyResult<Py<PyAny>> {
    let py = other.py();
    Ok(match other.cast::<T>() {
        Ok(o) => same(o).into_pyobject(py)?.to_owned().into_any().unbind(),
        Err(_) => py.NotImplemented(),
    })
}

/// The hash of an object by its digest.
fn first_bytes(d: &Digest) -> u64 {
    u64::from_le_bytes(*d.0.first_chunk().expect("digest"))
}

/// The session of a rule's text, which holds no value and keeps the first name that
/// the text asks for.
#[derive(Default)]
struct Asked(OnceCell<String>);

impl SessionValues for Asked {
    fn value(&self, path: &[&str]) -> Option<SessionValue> {
        self.0.get_or_init(|| path[0].to_string());
        None
    }
    fn names(&self) -> Vec<&str> {
        Vec::new()
    }
}

/// The rule of the arguments of `r8.rule()`, by name. Raises `DeclarationError` for
/// a text that is no expression of r8.
#[pyfunction]
pub fn rule(py: Python<'_>, arguments: &Bound<'_, PyDict>) -> PyResult<Rule> {
    let x = arguments_of(py, "R8::rule", arguments)?;
    let read = |name: &str| {
        let text = x.text(name)?;
        let asked = Asked::default();
        Some(parse(text, ExprPlace::Rule, &asked).map_err(|f| {
            if let Some(name) = asked.0.get() {
                return unbuilt_error(py, Unbuilt::Outside { name });
            }
            let d = rule_text(name, text, &f, &PythonSyntax);
            declined_record(py, &d)
        }))
    };
    let refused = |e: BuildError| {
        declined_record(
            py,
            &build_refusal(&e, "R8::rule", &Given(arguments), &PythonSyntax),
        )
    };
    let invariant = read("invariant").ok_or_else(|| {
        refused(BuildError::NotOneString {
            arg: "invariant".to_string(),
        })
    })??;
    let when = read("when").transpose()?;
    build::rule(invariant, when, x.text("description"), x.text("id"))
        .map(Rule)
        .map_err(refused)
}

/// What `r8.field()` states of a field: its type, unless the annotation gives it, its
/// default, its description, its unit, and whether it is sensitive.
#[pyclass(frozen, module = "rtemis.r8._core")]
pub struct Field {
    ty: Option<ir::FieldType>,
    default: Option<Py<PyAny>>,
    description: Box<str>,
    unit: Option<Box<str>>,
    sensitive: bool,
}

/// The field of the arguments of `r8.field()`, by name. A default of `...` is none.
#[pyfunction]
pub fn field(py: Python<'_>, arguments: &Bound<'_, PyDict>) -> PyResult<Field> {
    let x = arguments_of(py, "R8::field", arguments)?;
    let argument = |name: &str| arguments.get_item(name).ok().flatten();
    let ty = match argument("type").filter(|t| !t.is_none()) {
        None => None,
        Some(t) => Some(declared_type(&t).ok_or_else(|| {
            let e = BuildError::NotFieldType;
            let d = build_refusal(&e, "R8::field", &Given(arguments), &PythonSyntax);
            declined_record(py, &d)
        })?),
    };
    Ok(Field {
        ty,
        default: argument("default")
            .filter(|d| !d.is_instance_of::<PyEllipsis>())
            .map(Bound::unbind),
        description: x.text("description").unwrap_or_default().into(),
        unit: x.text("unit").map(Into::into),
        sensitive: x.flag("sensitive"),
    })
}

/// The declaration of a class: its qualified name, the type of its values, and the
/// attribute that reads each field. Two declarations are equal where the names and the
/// hashes of what they declare are, with every type that they reach.
#[pyclass(frozen, module = "rtemis.r8._core")]
pub struct Declaration {
    pub(crate) name: QualifiedName,
    pub(crate) ty: ValueType,
    /// The attribute of each field in order, `lambda_` for the field `lambda`.
    pub(crate) attributes: Box<[Py<PyString>]>,
    /// Whether Python builds the values of the type of each field. A class statement
    /// declares no other field, and a file can.
    pub(crate) builds: Box<[bool]>,
}

impl Declaration {
    fn new(ty: ValueType, attributes: Box<[Py<PyString>]>) -> Declaration {
        let builds = ty.fields(0).iter().map(|f| annotation(&f.ty).is_some());
        Declaration {
            name: ty.name().clone(),
            builds: builds.collect(),
            ty,
            attributes,
        }
    }

    /// The declaration of the struct `ty` that a file holds, whose attributes are named
    /// as a class statement names them.
    pub(crate) fn of_type(py: Python<'_>, ty: ValueType) -> PyResult<Declaration> {
        let is_keyword = py.import("keyword")?.getattr("iskeyword")?;
        let attribute = |f: &ir::FieldDef| {
            let name = f.name.as_str();
            let is_keyword = is_keyword.call1((name,))?.is_truthy()?;
            Ok(PyString::intern(py, &attribute_text(name, is_keyword)).unbind())
        };
        let attributes: PyResult<_> = ty.fields(0).iter().map(attribute).collect();
        Ok(Declaration::new(ty, attributes?))
    }
}

#[pymethods]
impl Declaration {
    /// The qualified name, such as `demo::GBM`.
    #[getter]
    fn name(&self) -> String {
        self.name.to_string()
    }

    /// The attribute of each field with the value that a call without it gives, and
    /// `...` for a required field.
    #[getter]
    fn defaults<'py>(
        &self,
        py: Python<'py>,
    ) -> PyResult<Vec<(Bound<'py, PyString>, Bound<'py, PyAny>)>> {
        let docs = registry().snapshot();
        let fields = self.ty.fields(0).iter().zip(&self.attributes).enumerate();
        let pair = |(i, (f, a)): (usize, (&ir::FieldDef, &Py<PyString>))| {
            let x = match self.ty.default_of(0, i, &docs) {
                Some(_) if !self.builds[i] => unbuilt_text(&f.ty).into_bound_py_any(py)?,
                Some(Cell::Missing) => MISSING.into_bound_py_any(py)?,
                Some(x) => object(py, &x)?,
                None if matches!(f.ty, ir::FieldType::Option { .. }) => object(py, &Cell::Absent)?,
                None => PyEllipsis::get(py).to_owned().into_any(),
            };
            Ok((a.bind(py).clone(), x))
        };
        fields.map(pair).collect()
    }

    fn __eq__(&self, other: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        equality(other, |o: &Bound<'_, Declaration>| {
            self.ty.is_same(&o.get().ty)
        })
    }

    fn __hash__(&self) -> u64 {
        first_bytes(&self.ty.hash())
    }
}

/// `class -> declaration`: that of a class of `r8.Struct`; `None` for another object.
pub(crate) fn declaration_of<'py>(x: &Bound<'py, PyAny>) -> Option<Bound<'py, Declaration>> {
    if !x.is_instance_of::<pyo3::types::PyType>() {
        return None;
    }
    let held = x.getattr_opt("__r8_declaration__").ok()??;
    held.cast_into().ok()
}

/// A field of a class statement as the package reads it.
#[derive(FromPyObject)]
pub struct Stated<'py> {
    /// The field's name, `lambda` for `lambda_`.
    #[pyo3(item)]
    name: String,
    /// The attribute, `lambda_`.
    #[pyo3(item)]
    attribute: Py<PyString>,
    /// The annotation, `None` for a field without one.
    #[pyo3(item)]
    annotation: Option<Tree>,
    /// The type that the annotation alone declares: that of a declared class, or an
    /// option of it.
    #[pyo3(item)]
    named: Option<Bound<'py, PyAny>>,
    /// What stands after `=`.
    #[pyo3(item)]
    value: Option<Bound<'py, PyAny>>,
}

/// An annotation, which the package gives as its kind with a name or with parts.
struct Tree(Annotation);

impl<'py> FromPyObject<'_, 'py> for Tree {
    type Error = PyErr;

    fn extract(x: Borrowed<'_, 'py, PyAny>) -> PyResult<Self> {
        let (kind, held): (String, Bound<'py, PyAny>) = x.extract()?;
        let parts = || -> PyResult<Vec<Annotation>> {
            let parts: Vec<Tree> = held.extract()?;
            Ok(parts.into_iter().map(|t| t.0).collect())
        };
        Ok(Tree(match &*kind {
            "vec" => Annotation::Vec(parts()?),
            "union" => Annotation::Union(parts()?),
            "undefined" => Annotation::Undefined(held.extract()?),
            _ => Annotation::Class(held.extract()?),
        }))
    }
}

/// The type of the field `f`, whose annotation is the one as which it reads.
fn type_of(py: Python<'_>, f: &Stated<'_>, given: Option<&Field>) -> PyResult<ir::FieldType> {
    let name = &f.name;
    let given_annotation = f.annotation.as_ref().map(|t| &t.0);
    if let Some(undefined) = given_annotation.and_then(Annotation::undefined) {
        return Err(declined_message(
            py,
            &AnnotationUndefined {
                name: name.clone(),
                undefined: undefined.to_string(),
            },
        ));
    }
    let stated = match given {
        Some(g) => g.ty.clone(),
        None => f.value.as_ref().and_then(|v| declared_type(v)),
    };
    // A class or a default in place of a type is no type of the field.
    let named = || match (&f.value, given) {
        (Some(_), None) => None,
        _ => f.named.as_ref().and_then(declared_type),
    };
    let Some(ty) = stated.or_else(named) else {
        let value = match given {
            Some(g) => g.default.as_ref().map(|d| d.bind(py)),
            None => f.value.as_ref(),
        };
        let shown = value.and_then(|v| v.repr().ok()).map(|t| t.to_string());
        return Err(declined_message(
            py,
            &FieldTypeMissing {
                name: name.clone(),
                given: given_annotation
                    .map(ToString::to_string)
                    .unwrap_or_default(),
                value: shown.filter(|t| t.len() <= 40 && !t.starts_with('<')),
            },
        ));
    };
    let Some(expected) = annotation(&ty) else {
        return Err(unbuilt_error(py, Unbuilt::Field { name, ty: &ty }));
    };
    match given_annotation {
        Some(a) if a.states(&expected) => Ok(ty),
        Some(a) => Err(declined_message(
            py,
            &FieldAnnotation {
                name: name.clone(),
                expected: expected.to_string(),
                given: a.to_string(),
            },
        )),
        None => Err(declined_message(
            py,
            &FieldAnnotationMissing {
                name: name.clone(),
                expected: expected.to_string(),
                code: type_text(&ty, &PythonSyntax),
                of_field: given.is_some(),
            },
        )),
    }
}

/// The default `x` of a field: its tree, `None` for Python's `None`, or the refusal
/// of an object that is no value.
fn default_of(x: &Bound<'_, PyAny>) -> PyResult<Result<Option<Node>, ValueError>> {
    if x.is_none() {
        return Ok(Ok(None));
    }
    match capture_held(x) {
        Ok(n) => Ok(Ok(Some(n))),
        Err(Refused::Python(e)) => Err(e),
        Err(Refused::Form(f, path)) => Ok(Err(ValueError::of_form(f, path))),
    }
}

/// `rules -> declared rules`: one rule, or a list or a tuple of rules.
fn rules_of(py: Python<'_>, header: &Bound<'_, PyDict>) -> PyResult<Vec<RuleDef>> {
    let Some(x) = header.get_item("rules")?.filter(|x| !x.is_none()) else {
        return Ok(Vec::new());
    };
    let refused = |element: Option<u64>, x: &Bound<'_, PyAny>| {
        let m = ClassRules { element };
        let d = Diagnostic::message_given(&m, Some(received_of(x)), &PythonSyntax);
        declined_record(py, &d)
    };
    if let Ok(rule) = x.cast::<Rule>() {
        return Ok(vec![rule.get().0.clone()]);
    }
    if !(x.is_instance_of::<PyList>() || x.is_instance_of::<PyTuple>()) {
        return Err(refused(None, &x));
    }
    let mut rules = Vec::new();
    for item in x.try_iter()? {
        let item = item?;
        match item.cast::<Rule>() {
            Ok(rule) => rules.push(rule.get().0.clone()),
            Err(_) => return Err(refused(Some(rules.len() as u64), &item)),
        }
    }
    Ok(rules)
}

/// Declares the struct of the class statement `name`: its header (`description`,
/// `rules`, `namespace`, and `version`), and its fields. `namespace` is that of the
/// package where the header states none, and `package` the package that declares,
/// `""` for code outside one. Raises `DeclarationError` for a declaration that the
/// core refuses, which leaves the registry unchanged.
#[pyfunction]
pub fn declare_struct(
    py: Python<'_>,
    name: &str,
    header: &Bound<'_, PyDict>,
    fields: Vec<Stated<'_>>,
    namespace: Option<&str>,
    package: &str,
) -> PyResult<Declaration> {
    let x = arguments_of(py, "R8::new_struct", header)?;
    let rules = rules_of(py, header)?;
    let Some(namespace) = x.text("namespace").or(namespace) else {
        let name = name.to_string();
        return Err(declined_message(py, &ClassNamespaceMissing { name }));
    };
    let mut read = Vec::with_capacity(fields.len());
    for f in &fields {
        let given = f.value.as_ref().and_then(|v| v.cast::<Field>().ok());
        let given = given.map(|g| g.get());
        let ty = type_of(py, f, given)?;
        let default = given.and_then(|g| g.default.as_ref());
        let default = default.map(|d| default_of(d.bind(py))).transpose()?;
        read.push((f.name.clone(), given, ty, default));
    }
    let specs = read.iter().map(|(name, given, ty, default)| FieldSpec {
        name: name.clone(),
        ty: ty.clone(),
        default: default.as_ref().map(|d| match d {
            Ok(Some(node)) => FieldDefault::Value(Arg::new(node)),
            Ok(None) => FieldDefault::Null,
            Err(e) => FieldDefault::Unread(Box::new(e.clone())),
        }),
        description: given.map(|g| g.description.clone()).unwrap_or_default(),
        unit: given.and_then(|g| g.unit.clone()),
        sensitive: given.is_some_and(|g| g.sensitive),
    });
    let spec = StructSpec {
        namespace,
        name,
        description: x.text("description").unwrap_or_default(),
        version: x.number("version").map(|v| v as u32),
        fields: specs.collect(),
        rules,
    };
    let built = build::struct_def(spec, &*registry().snapshot(), &PythonSyntax);
    let (name, def) = built.map_err(|d| declined_record(py, &d))?;
    let out = registry()
        .declare_type_for(&name.namespace, package, TypeDef::Struct(def))
        .map_err(|e| declined_record(py, &e.record(&PythonSyntax)))?;
    if let Some(d) = out.refusal(&PythonSyntax) {
        return Err(declined_record(py, &d));
    }
    let ty = registry().snapshot().value_type(&name).expect("declared");
    let attributes = fields.iter().map(|f| f.attribute.clone_ref(py));
    Ok(Declaration::new(ty, attributes.collect()))
}

/// The qualified name of the declared class `declaration`, which an annotation holds.
/// Raises `DeclarationError` for a class whose name a later statement declares with
/// other fields: a field names its type, so it would hold values of the later class.
#[pyfunction]
pub fn annotated_class(py: Python<'_>, declaration: &Bound<'_, Declaration>) -> PyResult<String> {
    let d = declaration.get();
    let last = registry().snapshot().value_type(&d.name);
    match last.is_some_and(|t| t.is_same(&d.ty)) {
        true => Ok(d.name.to_string()),
        false => Err(declined_message(
            py,
            &ClassOutdated {
                name: d.name.to_string(),
            },
        )),
    }
}

/// Refuses the class `name`, a subclass of the declared struct `parent`.
#[pyfunction]
pub fn refuse_subclass(py: Python<'_>, name: &str, parent: &str) -> PyResult<()> {
    Err(unbuilt_error(py, Unbuilt::Subclass { name, parent }))
}
