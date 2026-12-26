//! The class statement of a struct and of a table: [`Rule`], [`Field`], and
//! [`declare_struct`] and [`declare_table`], by which the metaclasses of `r8.Struct` and
//! `r8.Table` (`rtemis/r8/_struct.py` and `_table.py`) declare a class in the registry
//! of the process.
//!
//! The package reads the statement, its annotations among it; the core states the
//! Python type as which each field reads ([`annotation`]), checks the declaration,
//! and words each refusal, which is a `DeclarationError`.

use std::cell::OnceCell;
use std::sync::{Arc, OnceLock};

use pyo3::IntoPyObjectExt;
use pyo3::PyClass;
use pyo3::prelude::*;
use pyo3::types::{PyDict, PyEllipsis, PyList, PyString, PyTuple};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::call::{CallExpr, call, expression, type_text};
use rtemis_r8::diagnostic::messages::Message;
use rtemis_r8::diagnostic::messages::build::refusal as build_refusal;
use rtemis_r8::diagnostic::messages::class_statement::{
    AnnotationUndefined, ClassNamespaceMissing, ClassOutdated, ClassRules, Declares,
    FieldAnnotation, FieldAnnotationMissing, FieldTypeMissing, Unbuilt, rule_text,
    unbuilt as unbuilt_part,
};
use rtemis_r8::diagnostic::python_text::{MISSING, attribute as attribute_text, unbuilt_text};
use rtemis_r8::identity::{Digest, rule_digest};
use rtemis_r8::ir::build::{
    self, BuildError, ColumnSpec, FieldDefault, FieldSpec, StructSpec, TableSpec,
};
use rtemis_r8::ir::{self, RuleDef, TypeDef};
use rtemis_r8::layout::declaration::type_text as declared_text;
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::problem::{Annotation, PythonSyntax, annotation};
use rtemis_r8::registry::Registry;
use rtemis_r8::rules::{ExprPlace, SessionValue, SessionValues, parse};
use rtemis_r8::text::{Text, notebook_html};
use rtemis_r8::validate::ValueError;
use rtemis_r8::value::{Cell, ValueType};

use crate::capture::{Node, Refused, capture_held};
use crate::given::Arg;
use crate::tables::{TableDeclaration, refuse_table_field};
use crate::types::{Given, Read, arguments_of, declared_type, declined, received_of};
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
pub(crate) fn first_bytes(d: &Digest) -> u64 {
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

/// The type that the argument `type` of the call of `function` gives, `None` where the
/// call leaves it out.
fn type_argument(function: &str, arguments: &Bound<'_, PyDict>) -> PyResult<Option<ir::FieldType>> {
    let Some(t) = arguments.get_item("type")?.filter(|t| !t.is_none()) else {
        return Ok(None);
    };
    refuse_table_field(&t)?;
    let ty = declared_type(&t).ok_or_else(|| {
        let e = BuildError::NotFieldType;
        let d = build_refusal(&e, function, &Given(arguments), &PythonSyntax);
        declined_record(arguments.py(), &d)
    });
    ty.map(Some)
}

/// What `r8.column()` states of a column: the type of its cells, its name where the
/// attribute is another, its description, its unit, and whether it is sensitive, holds
/// each value once, and is in every table.
#[pyclass(frozen, name = "Column", module = "rtemis.r8._core")]
pub struct ColumnCall {
    ty: Option<ir::FieldType>,
    name: Option<Box<str>>,
    description: Box<str>,
    unit: Option<Box<str>>,
    sensitive: bool,
    unique: bool,
    required: bool,
}

/// The column of the arguments of `r8.column()`, by name.
#[pyfunction]
pub fn column(py: Python<'_>, arguments: &Bound<'_, PyDict>) -> PyResult<ColumnCall> {
    let x = arguments_of(py, "R8::column", arguments)?;
    Ok(ColumnCall {
        ty: type_argument("R8::column", arguments)?,
        name: x.text("name").map(Into::into),
        description: x.text("description").unwrap_or_default().into(),
        unit: x.text("unit").map(Into::into),
        sensitive: x.flag("sensitive"),
        unique: x.flag("unique"),
        required: x.flag("required"),
    })
}

/// The field of the arguments of `r8.field()`, by name. A default of `...` is none.
#[pyfunction]
pub fn field(py: Python<'_>, arguments: &Bound<'_, PyDict>) -> PyResult<Field> {
    let x = arguments_of(py, "R8::field", arguments)?;
    let argument = |name: &str| arguments.get_item(name).ok().flatten();
    let ty = type_argument("R8::field", arguments)?;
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
        let names = ty.fields(0).iter().map(|f| f.name.as_str());
        let attributes = attributes_of(py, names)?;
        Ok(Declaration::new(ty, attributes))
    }

    fn print(&self) -> Text {
        declared_text(&self.name(), self.ty.def(), &self.ty, &PythonSyntax)
    }
}

/// `names -> attributes`: the attribute by which a class statement writes each field or
/// column, `lambda_` for `lambda`.
pub(crate) fn attributes_of<'a>(
    py: Python<'_>,
    names: impl Iterator<Item = &'a str>,
) -> PyResult<Box<[Py<PyString>]>> {
    let is_keyword = py.import("keyword")?.getattr("iskeyword")?;
    let attribute = |name: &str| {
        let is_keyword = is_keyword.call1((name,))?.is_truthy()?;
        Ok(PyString::intern(py, &attribute_text(name, is_keyword)).unbind())
    };
    names.map(attribute).collect()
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

    /// The print of the type: its header, its fields, and its rules.
    fn text(&self) -> String {
        self.print().to_string()
    }

    /// The print of the type in HTML.
    fn html(&self) -> String {
        notebook_html(&self.print())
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

/// What the call after `=` states of a field or a column: whether it is `r8.field()` or
/// `r8.column()`, its type, and its default.
struct Call<'a> {
    more: bool,
    ty: Option<ir::FieldType>,
    default: Option<&'a Py<PyAny>>,
}

/// The type of the field or the column `f` of a class that declares `of`, whose
/// annotation is the one as which it reads: for a column, a `Vec` of the reading of its
/// type.
fn type_of(
    py: Python<'_>,
    f: &Stated<'_>,
    given: Call<'_>,
    of: Declares,
) -> PyResult<ir::FieldType> {
    // The name that the class writes, where a column has another.
    let name = match of {
        Declares::Struct => &f.name,
        Declares::Table => &f.attribute.bind(py).to_string(),
    };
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
    for x in [&f.value, &f.named].into_iter().flatten() {
        refuse_table_field(x)?;
    }
    let stated = match given.more {
        true => given.ty.clone(),
        false => f.value.as_ref().and_then(|v| declared_type(v)),
    };
    // A class or a default in place of a type is no type of the field.
    let named = || match (&f.value, given.more, of) {
        (Some(_), false, _) | (_, _, Declares::Table) => None,
        _ => f.named.as_ref().and_then(declared_type),
    };
    let Some(ty) = stated.or_else(named) else {
        let value = match given.more {
            true => given.default.map(|d| d.bind(py)),
            false => f.value.as_ref(),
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
                of,
            },
        ));
    };
    let Some(expected) = annotation(&ty) else {
        return Err(unbuilt_error(py, Unbuilt::Field { name, ty: &ty, of }));
    };
    let expected = match of {
        Declares::Struct => expected,
        Declares::Table => Annotation::Vec(vec![expected]),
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
                more: given.more,
                of,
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

/// The namespace of the class `name`: that of its header, or `namespace`, its package's.
fn namespace_of<'a>(
    py: Python<'_>,
    header: &'a Read,
    namespace: Option<&'a str>,
    name: &str,
    of: Declares,
) -> PyResult<&'a str> {
    header.text("namespace").or(namespace).ok_or_else(|| {
        let name = name.to_string();
        declined_message(py, &ClassNamespaceMissing { name, of })
    })
}

/// Registers the declaration `def` of the type `name` for the package `package`. Raises
/// `DeclarationError` for one that the core refuses, which leaves the registry
/// unchanged.
fn register(py: Python<'_>, name: &QualifiedName, package: &str, def: TypeDef) -> PyResult<()> {
    let out = registry()
        .declare_type_for(&name.namespace, package, def)
        .map_err(|e| declined_record(py, &e.record(&PythonSyntax)))?;
    match out.refusal(&PythonSyntax) {
        Some(d) => Err(declined_record(py, &d)),
        None => Ok(()),
    }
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
    let namespace = namespace_of(py, &x, namespace, name, Declares::Struct)?;
    let mut read = Vec::with_capacity(fields.len());
    for f in &fields {
        let given = f.value.as_ref().and_then(|v| v.cast::<Field>().ok());
        let given = given.map(|g| g.get());
        let default = given.and_then(|g| g.default.as_ref());
        let call = Call {
            more: given.is_some(),
            ty: given.and_then(|g| g.ty.clone()),
            default,
        };
        let ty = type_of(py, f, call, Declares::Struct)?;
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
    register(py, &name, package, TypeDef::Struct(def))?;
    let ty = registry().snapshot().value_type(&name).expect("declared");
    let attributes = fields.iter().map(|f| f.attribute.clone_ref(py));
    Ok(Declaration::new(ty, attributes.collect()))
}

/// Declares the table type of the class statement `name`: its header (`description`,
/// `rules`, `namespace`, `version`, and `open`), and its columns. The other arguments and
/// the refusals are those of [`declare_struct()`].
#[pyfunction]
pub fn declare_table(
    py: Python<'_>,
    name: &str,
    header: &Bound<'_, PyDict>,
    columns: Vec<Stated<'_>>,
    namespace: Option<&str>,
    package: &str,
) -> PyResult<TableDeclaration> {
    let x = arguments_of(py, "R8::new_table_type", header)?;
    let rules = rules_of(py, header)?;
    let namespace = namespace_of(py, &x, namespace, name, Declares::Table)?;
    let mut specs = Vec::with_capacity(columns.len());
    for c in &columns {
        let given = c.value.as_ref().and_then(|v| v.cast::<ColumnCall>().ok());
        let given = given.map(|g| g.get());
        let call = Call {
            more: given.is_some(),
            ty: given.and_then(|g| g.ty.clone()),
            default: None,
        };
        let name = given.and_then(|g| g.name.as_deref());
        specs.push(ColumnSpec {
            name: name.unwrap_or(&c.name).to_string(),
            ty: type_of(py, c, call, Declares::Table)?,
            description: given.map(|g| g.description.clone()).unwrap_or_default(),
            unit: given.and_then(|g| g.unit.clone()),
            sensitive: given.is_some_and(|g| g.sensitive),
            unique: given.is_some_and(|g| g.unique),
            required: given.is_none_or(|g| g.required),
        });
    }
    let spec = TableSpec {
        namespace,
        name,
        description: x.text("description").unwrap_or_default(),
        version: x.number("version").map(|v| v as u32),
        columns: specs,
        open: x.flag("open"),
        rules,
    };
    let built = build::table_def(spec, &PythonSyntax);
    let (name, def) = built.map_err(|d| declined_record(py, &d))?;
    register(py, &name, package, TypeDef::Table(Arc::new(def)))?;
    let of = registry().snapshot().table_type(&name).expect("declared");
    let attributes = columns.iter().map(|c| c.attribute.clone_ref(py));
    Ok(TableDeclaration::new(of, attributes.collect()))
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

/// Refuses the class `name`, a subclass of the declared class `parent`, that of a table
/// where `table`.
#[pyfunction]
pub fn refuse_subclass(py: Python<'_>, name: &str, parent: &str, table: bool) -> PyResult<()> {
    let of = match table {
        true => Declares::Table,
        false => Declares::Struct,
    };
    Err(unbuilt_error(py, Unbuilt::Subclass { name, parent, of }))
}
