//! A value of a struct or of an enum as Python's object: [`Value`], the base of
//! `r8.Struct` and of `r8.Variant`, and
//! [`Member`], the attribute by which a class reads one of its fields.
//!
//! A value holds one pointer to the core's own ([`OwnedValue`]), and never changes. A
//! call captures its arguments once, and no code of Python runs while the core checks
//! them.

use std::collections::HashMap;
use std::sync::{Mutex, PoisonError};

use pyo3::IntoPyObjectExt;
use pyo3::exceptions::{PyAttributeError, PyTypeError, PyValueError};
use pyo3::prelude::*;
use pyo3::sync::PyOnceLock;
use pyo3::type_object::PyTypeInfo;
use pyo3::types::{PyBytes, PyDict, PyList, PyString, PyTuple, PyType, PyTzInfo};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::conversions::{Conversions, Named, Subject, Throttle};
use rtemis_r8::diagnostic::facts::{Takes, WrongKind};
use rtemis_r8::diagnostic::given::{GivenContext, give_missing};
use rtemis_r8::diagnostic::messages::Message;
use rtemis_r8::diagnostic::messages::class_statement::{
    ClassUndeclared, Declares, FieldsUnnamed, Unbuilt, ValueImmutable, class_changed,
};
use rtemis_r8::diagnostic::messages::sensitive::{exposed_field, read_refusal};
use rtemis_r8::diagnostic::problems::{Context, NoObjects, Site, value_refusal};
use rtemis_r8::diagnostic::python_text::{member_text, table_text, unbuilt_text, value_text};
use rtemis_r8::identity::Digest;
use rtemis_r8::ir::{FieldDef, FieldType, TypeDef};
use rtemis_r8::layout::LayoutOptions;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::{PythonSyntax, Segment};
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::text::notebook_html;
use rtemis_r8::validate::{
    Change, Converted, Options, RuleCache, ValueError, check_argument_access, check_change,
    check_construction,
};
use rtemis_r8::value::{Cell, OwnedValue, Refused as Unmade, ValueType, Within};

use crate::capture::{Node, Refused, as_shown, capture_held};
use crate::categorical::column_object;
use crate::declare::{Declaration, declaration_of, declined_record, registry, unbuilt_error};
use crate::file_value::{Directory, File};
use crate::given::{Arg, Call, Slot};
use crate::missing::missing;
use crate::objects::{date, datetime, instant};
use crate::table::{Column, Items};
use crate::tables::{TableValue, table_declaration_of, table_instance};
use crate::types::received_of;
use crate::{argument_problem, changes_list, coded, exception, problem};

/// A value of a struct or of a variant of an enum, the base of `r8.Struct` and of
/// `r8.Variant`.
///
/// Two values are equal where their classes declare the same and their fields are
/// equal. A value has no hash.
#[pyclass(frozen, subclass, module = "rtemis.r8._core")]
pub struct Value(pub OwnedValue);

/// A value that the core has made, as the one argument by which the binding makes its
/// object ([`instance()`]).
#[pyclass(frozen, module = "rtemis.r8._core")]
struct Made(OwnedValue);

/// `message -> exception`: the refusal of `m`, an exception of the class `E`.
pub fn raised<E: PyTypeInfo>(py: Python<'_>, m: &dyn Message) -> PyErr {
    let d = Diagnostic::message(m, &PythonSyntax);
    exception::<E>(py, &d.code, d.render(&PythonSyntax))
}

/// The refusal of a call of `r8.Struct` or of `r8.Table`, which declares nothing.
pub fn undeclared(py: Python<'_>, of: Declares) -> PyErr {
    raised::<PyTypeError>(py, &ClassUndeclared { of })
}

/// `(code, message, problems) -> ValidationError`.
pub fn invalid(py: Python<'_>, code: &str, message: String, errors: &[ValueError]) -> PyErr {
    static CLASS: PyOnceLock<Py<PyType>> = PyOnceLock::new();
    let made = || -> PyResult<PyErr> {
        let class = CLASS.import(py, "rtemis.r8._errors", "ValidationError")?;
        let e = PyErr::from_type(class.clone(), message);
        let list: PyResult<Vec<_>> = errors.iter().map(|e| problem(py, e)).collect();
        e.value(py).setattr("problems", list?)?;
        Ok(coded(py, e, code))
    };
    made().unwrap_or_else(|failed| failed)
}

/// The refusal of a value of the class of `d` for the problems `errors`.
fn refused_value(
    py: Python<'_>,
    d: &Declaration,
    errors: &[ValueError],
    l: &dyn TypeLookup,
) -> PyErr {
    let mut context = Context::of(Site::Value, &d.label());
    context.given = GivenContext::of_missing(errors, false);
    let (code, text) = value_refusal(errors, &context, &NoObjects, l, &PythonSyntax);
    invalid(py, &code, text, errors)
}

/// The refusal of a value that the core does not make.
fn unmade(py: Python<'_>, d: &Declaration, r: &Unmade, l: &dyn TypeLookup) -> PyErr {
    match r {
        Unmade::Invalid(errors) => refused_value(py, d, errors, l),
        Unmade::Failed(e) => {
            let d = e.diagnostic(&PythonSyntax);
            invalid(py, &d.code, d.render(&PythonSyntax), &[])
        }
    }
}

/// The object `x`, given for the field `name`.
fn captured(d: &Declaration, name: &str, x: &Bound<'_, PyAny>) -> PyResult<Node> {
    capture_held(x).map_err(|r| match r {
        Refused::Python(e) => e,
        Refused::Form(f, mut path) => {
            path.insert(0, Segment::Field(name.into()));
            refused_value(x.py(), d, &[ValueError::of_form(f, path)], &d.ty)
        }
    })
}

/// The keywords `members` of a call, each at its field, and those of other names. A
/// field named by a keyword of Python is given as its attribute, `lambda_`, or by its
/// name, `**{"lambda": 1}`.
fn call_of<'c>(d: &'c Declaration, members: Option<&Bound<'_, PyDict>>) -> PyResult<Call<'c>> {
    let defs = d.fields();
    let mut call = Call {
        variant: d.variant(),
        defs,
        slots: Vec::with_capacity(defs.len()),
        unknown: Vec::new(),
    };
    let Some(members) = members else {
        call.slots.resize_with(defs.len(), || Slot::Omitted);
        return Ok(call);
    };
    let py = members.py();
    let mut keys = Vec::with_capacity(defs.len());
    for (i, (f, attribute)) in defs.iter().zip(&d.attributes).enumerate() {
        let mut key = attribute.bind(py).clone();
        let mut x = members.get_item(&key)?;
        if x.is_none() && key.to_cow()? != f.name.as_str() {
            key = PyString::new(py, f.name.as_str());
            x = members.get_item(&key)?;
        }
        call.slots.push(match x {
            Some(x) => {
                keys.push(key);
                if !d.builds[i] && !x.is_none() {
                    let (name, ty, of) = (f.name.as_str(), &f.ty, d.of());
                    return Err(unbuilt_error(py, Unbuilt::Read { name, ty, of }));
                }
                Slot::Given(captured(d, f.name.as_str(), &x)?)
            }
            None => Slot::Omitted,
        });
    }
    if members.len() > keys.len() {
        for (k, x) in members.iter() {
            if !keys.iter().any(|key| key.as_any().eq(&k).unwrap_or(false)) {
                let mut k: String = k.extract()?;
                // A field that the call gives by both names.
                if let Some(i) = defs.iter().position(|f| f.name.as_str() == k) {
                    k = d.attributes[i].bind(py).to_string();
                }
                let x = captured(d, &k, &x)?;
                call.unknown.push((k, x));
            }
        }
    }
    Ok(call)
}

/// Whether a field of the type `ty` can be absent: an option of a whole object. That of a
/// single value can be missing ([`missing_as_such()`]).
pub(crate) fn is_optional(ty: &FieldType) -> bool {
    matches!(ty, FieldType::Option { inner } if !inner.is_scalar())
}

/// The cell `x` of a field of the type `ty` as Python reads it. The core's `null` of a single
/// value that can be missing, as a default and a document hold it, is the missing value.
pub(crate) fn missing_as_such<'a>(x: &'a Cell, ty: &FieldType) -> &'a Cell {
    match (x, ty) {
        (Cell::Absent, FieldType::Option { inner }) if inner.is_scalar() => &Cell::Missing,
        _ => x,
    }
}

/// The cell of the object `n` for a field of the type `ty`, where it has the class that
/// the type stores or is an `int` that a double holds; `None` for another object.
fn same_form(n: &Node, ty: &FieldType) -> Option<Cell> {
    /// The integers to which every double nearer 0 is exact.
    const EXACT: u64 = 1 << 53;
    let (ty, is_option) = match ty {
        FieldType::Option { inner } => (&**inner, true),
        ty => (ty, false),
    };
    let whole = |x: i64| i32::try_from(x).ok().filter(|&x| x != i32::MIN);
    Some(match (n, ty) {
        (Node::None, ty) if is_option && !ty.is_scalar() => Cell::Absent,
        // A `NaN` of another type than a double is a change, which the check states.
        (Node::Missing, ty) if is_option && ty.is_scalar() => Cell::Missing,
        (Node::Bool(x), FieldType::Logical) => Cell::Logical(*x),
        (Node::Int(x), FieldType::Integer(_)) => Cell::integer(whole(*x)?),
        (Node::Int(x), FieldType::Double(_)) if x.unsigned_abs() <= EXACT => {
            Cell::double(*x as f64)
        }
        (Node::Float(x), FieldType::Double(_)) => Cell::double(*x),
        (Node::Str(x), FieldType::Character(_)) => Cell::Text((&**x).into()),
        (Node::Held(x), FieldType::Named { .. } | FieldType::Vec { .. }) => x.clone(),
        (Node::Held(x @ Cell::File(_)), FieldType::File { .. })
        | (Node::Held(x @ Cell::Directory(_)), FieldType::Directory { .. }) => x.clone(),
        (Node::Held(x), ty) if ty.factor_parts().is_some() => x.clone(),
        _ => return None,
    })
}

/// Refuses the class of `d` where the registered declarations of its type and of the types
/// that it names are others than those that it was declared with: a value of it would be
/// converted to the earlier ones.
pub(crate) fn current(py: Python<'_>, d: &Declaration) -> PyResult<()> {
    let docs = &*registry().snapshot();
    let last = docs.value_type(&d.name);
    if last.is_none_or(|last| last.is_same(&d.ty)) {
        return Ok(());
    }
    let types = d.ty.changed_types(docs);
    let types = match types.contains(&d.name) {
        true => Vec::new(),
        false => types.iter().map(|q| q.name.to_string()).collect(),
    };
    Err(declined_record(py, &class_changed(&d.class(), &types)))
}

/// The value of the class of `d` with the members of `call`: a new one, or `base` with
/// the fields that the call gives in place of its own.
///
/// Arguments of the classes that the fields store become the core's cells at once.
/// Every other call, and one that the core refuses, is checked as Python's own objects,
/// so that a refusal and a message state what the call gave.
fn made(
    py: Python<'_>,
    d: &Declaration,
    mut call: Call<'_>,
    base: Option<&OwnedValue>,
) -> PyResult<OwnedValue> {
    let docs = &*registry().snapshot();
    let options = Options::default();
    let (defs, ty) = (call.defs, base.map_or(&d.ty, OwnedValue::value_type));
    let variant = d.at.unwrap_or_default();
    // The value of the cells of the fields given, by place.
    let value = |cells: Vec<(usize, Cell)>| match base {
        Some(x) => x.with_fields(cells, docs, options),
        None => {
            let mut all = vec![Cell::Omitted; defs.len()];
            cells.into_iter().for_each(|(i, x)| all[i] = x);
            OwnedValue::construct(ty, variant, all, docs, options)
        }
    };
    let given = |call: &Call<'_>, of: &dyn Fn(usize, &Slot) -> Option<Cell>| {
        let slots = call.slots.iter().enumerate();
        let slots = slots.filter(|(_, s)| matches!(s, Slot::Given(_)));
        slots
            .map(|(i, s)| Some((i, of(i, s)?)))
            .collect::<Option<Vec<_>>>()
    };
    let direct = |i: usize, s: &Slot| match s {
        Slot::Given(n) => same_form(n, &defs[i].ty),
        _ => None,
    };
    let is_left_out = |(f, s): (&FieldDef, &Slot)| matches!(s, Slot::Omitted) && f.is_required();
    let is_whole = base.is_some() || !defs.iter().zip(&call.slots).any(is_left_out);
    if is_whole
        && call.unknown.is_empty()
        && let Some(cells) = given(&call, &direct)
        && let Ok((x, changes)) = value(cells)
        && changes.is_empty()
    {
        return Ok(x);
    }

    // The rules read each field that the call leaves out as the value holds it.
    let mut mask = Vec::with_capacity(defs.len());
    for (i, s) in call.slots.iter_mut().enumerate() {
        mask.push(matches!(s, Slot::Given(_)));
        if mask[i] {
            continue;
        }
        let held = match base {
            Some(x) => Some(x.cells()[i].clone()),
            None => ty.default_of(variant, i, docs),
        };
        *s = match held {
            Some(x) => Slot::Held(x),
            None if defs[i].default.is_none() && is_optional(&defs[i].ty) => {
                Slot::Held(Cell::Absent)
            }
            None => Slot::Omitted,
        };
    }
    let within = &Within::new(ty, docs);
    // `None` is absent, which a single value that can be missing is not.
    let mut errors = Vec::new();
    for (i, s) in call.slots.iter().enumerate() {
        if let (Slot::Given(n @ Node::None), FieldType::Option { inner }) = (s, &defs[i].ty)
            && inner.is_scalar()
        {
            let name = d.attributes[i].bind(py).to_string();
            let cache = &mut RuleCache::new();
            let found = check_argument_access(Arg::new(n), &name, inner, within, cache, options);
            errors.extend(found.errors.into_iter().map(|e| ValueError {
                suggestion: Some(give_missing(&PythonSyntax)),
                ..e
            }));
        }
    }
    if !errors.is_empty() {
        return Err(refused_value(py, d, &errors, within));
    }
    let (arg, cache) = (Arg::Call(&call), &mut RuleCache::new());
    let found = match base {
        Some(_) => check_change(arg, &d.name, &mask, within, cache, options),
        None => check_construction(arg, &d.name, &mask, within, cache, options),
    };
    if !found.errors.is_empty() {
        return Err(refused_value(py, d, &found.errors, within));
    }
    let slots = call.slots.iter().enumerate().filter(|(i, _)| mask[*i]);
    let cells = slots.map(|(i, s)| Ok((i, Cell::of(Arg::of_slot(s), &defs[i].ty, within)?)));
    let x = cells.collect::<Result<_, Unmade>>().and_then(value);
    let (x, _) = x.map_err(|r| unmade(py, d, &r, within))?;
    report(py, &d.name, found.changes)?;
    Ok(x)
}

/// Those of `changes` that lose a part of what was given: a `NaN` stored as missing
/// without its reason.
pub fn losses(mut changes: Vec<Change>) -> Vec<Change> {
    changes.retain(|c| matches!(c.converted, Converted::Missing { .. }));
    changes
}

/// Reports the changes that a call made to the values given for the type `name`, by one
/// message to the logger `rtemis.r8`. Where the application has set no handler, the
/// message is printed, once for each type and kind of change in a run of a script or of
/// a cell of a notebook.
pub fn report(py: Python<'_>, name: impl ToString, changes: Vec<Change>) -> PyResult<()> {
    static PRINTED: Mutex<(i64, Option<Throttle>)> = Mutex::new((0, None));
    if changes.is_empty() {
        return Ok(());
    }
    let list = changes_list(py, &changes)?;
    let mut all = Conversions::default();
    all.add(
        Subject::given_values(Named::Type(name.to_string())),
        changes,
    );
    let Some(record) = all.record(&PythonSyntax, false) else {
        return Ok(());
    };
    let messages = py.import("rtemis.r8._messages")?;
    let run: Option<i64> = messages.call_method0("run_that_prints")?.extract()?;
    if let Some(run) = run {
        let mut held = PRINTED.lock().unwrap_or_else(PoisonError::into_inner);
        if held.0 != run {
            *held = (run, None);
        }
        if !held.1.get_or_insert_default().print(&all) {
            return Ok(());
        }
    }
    messages.call_method1(
        "report",
        (record.render(&PythonSyntax), list, run.is_some()),
    )?;
    Ok(())
}

/// The name and the hash of the declaration of a class, with the place of a variant, 0
/// for a struct and for a table.
type Key = (QualifiedName, Digest, usize);

/// The classes by the declaration of each.
type Classes = HashMap<Key, Py<PyType>>;

/// The class of each declaration, by which a value read becomes an object. A class
/// lives as long as the process, since a value of it can be held by the core alone.
static CLASSES: Mutex<Option<Classes>> = Mutex::new(None);

/// Makes `class` the class of the values of its declaration.
#[pyfunction]
pub fn hold_class(class: &Bound<'_, PyType>) {
    let table = || {
        let (name, hash) = table_declaration_of(class.as_any())?.get().key();
        Some((name, hash, 0))
    };
    let own = declaration_of(class.as_any());
    let own = own.and_then(|d| Some((d.get().name.clone(), d.get().ty.hash(), d.get().at?)));
    let Some(key) = own.or_else(table) else {
        return;
    };
    let mut classes = CLASSES.lock().unwrap_or_else(PoisonError::into_inner);
    let earlier = classes
        .get_or_insert_default()
        .insert(key, class.clone().unbind());
    // The drop of a class can run code of Python, which the lock does not cover.
    drop(classes);
    drop(earlier);
}

/// The class that [`hold_class()`] holds of the declaration `key`.
pub fn held_class(py: Python<'_>, key: &Key) -> Option<Py<PyType>> {
    let classes = CLASSES.lock().unwrap_or_else(PoisonError::into_inner);
    let class = classes.as_ref().and_then(|c| c.get(key));
    class.map(|c| c.clone_ref(py))
}

/// The object of the value `x`, of the class that declares its type: that of its
/// variant, or of the struct that a newtype variant holds.
pub(crate) fn instance<'py>(py: Python<'py>, x: &OwnedValue) -> PyResult<Bound<'py, PyAny>> {
    if let Some(content) = x.newtype_content() {
        return instance(py, &content);
    }
    let class = class_of(py, x.value_type(), x.variant_index())?;
    class.bind(py).call1((Made(x.clone()),))
}

/// The class of the struct `ty`, or of the variant of the enum `ty` at `at`. The package
/// makes and holds the class of a type that no class statement of the session declares, as
/// a file does.
fn class_of(py: Python<'_>, ty: &ValueType, at: usize) -> PyResult<Py<PyType>> {
    let key = (ty.name().clone(), ty.hash(), at);
    if let Some(class) = held_class(py, &key) {
        return Ok(class);
    }
    if !matches!(ty.def(), TypeDef::Enum(_)) {
        static MAKES: PyOnceLock<Py<PyAny>> = PyOnceLock::new();
        let makes = MAKES.import(py, "rtemis.r8._struct", "class_of")?;
        let made = makes.call1((Declaration::of_type(py, ty.clone(), 0)?,))?;
        return Ok(made.cast_into::<PyType>()?.unbind());
    }
    static MAKES: PyOnceLock<Py<PyAny>> = PyOnceLock::new();
    let makes = MAKES.import(py, "rtemis.r8._enum", "class_of")?;
    let variants = PyList::empty(py);
    for i in 0..ty.variants() {
        variants.append(match ty.newtype(i) {
            Some(of) => class_of(py, &of, 0)?.into_any(),
            None => Py::new(py, Declaration::of_type(py, ty.clone(), i)?)?.into_any(),
        })?;
    }
    let names: Vec<&str> = match ty.def() {
        TypeDef::Enum(e) => e.variants.iter().map(|v| v.name.as_str()).collect(),
        _ => Vec::new(),
    };
    makes.call1((Declaration::of_enum(ty.clone()), names, variants))?;
    Ok(held_class(py, &key).expect("held"))
}

/// The Python object of the cell of a field: `None` for an absent one, a `Vec` for a
/// vector, a `Categorical` or an `Ordinal` for a factor, a `File` or a `Directory`, and an object of its class for a value of a struct or of an enum and for a
/// table. The caller refuses a missing value, and a field of a type that Python does not
/// build.
pub fn object<'py>(py: Python<'py>, x: &Cell) -> PyResult<Bound<'py, PyAny>> {
    match x {
        Cell::Omitted | Cell::Absent => Ok(py.None().into_bound(py)),
        Cell::Missing => missing(py),
        Cell::Double(x) if x.is_nan() => missing(py),
        Cell::Logical(x) => x.into_bound_py_any(py),
        Cell::Integer(x) | Cell::Position(x) => x.into_bound_py_any(py),
        Cell::Double(x) => x.into_bound_py_any(py),
        Cell::Date(x) => date(py, i64::from(*x)),
        Cell::CivilDatetime(x) => Ok(datetime(py, *x, false)?.into_any()),
        Cell::Datetime(x) => {
            let zone = x.zone.as_deref().map(|z| PyTzInfo::timezone(py, z));
            instant(py, x.micros, zone.transpose()?.as_ref())
        }
        Cell::Text(x) => x.into_bound_py_any(py),
        Cell::Raw(x) => Ok(PyBytes::new(py, x).into_any()),
        Cell::Column(x) => column_object(py, (**x).clone()),
        Cell::List(x) => {
            let all = 0..x.items().len();
            Column::of_field(Items::List(x.clone(), all)).into_bound_py_any(py)
        }
        Cell::Value(x) => instance(py, x),
        Cell::Table(x) => table_instance(py, (**x).clone()),
        Cell::File(x) => File::of(x.clone()).into_bound_py_any(py),
        Cell::Directory(x) => Directory::of(x.clone()).into_bound_py_any(py),
        _ => unreachable!(),
    }
}

/// The text of the cell of a field, as `repr()` shows it: that of its object, or for a
/// table its name and its shape, and for a value that Python does not build a text that is
/// no code.
pub fn shown(py: Python<'_>, x: &Cell) -> PyResult<String> {
    match x {
        Cell::Table(x) => Ok(table_text(x.table_type().name(), x.rows(), x.names().len())),
        x => Ok(object(py, x)?.repr()?.to_string()),
    }
}

impl Value {
    /// The declaration of the class of `slf`.
    fn declaration<'py>(slf: &Bound<'py, Self>) -> PyResult<Bound<'py, Declaration>> {
        declaration_of(slf.get_type().as_any())
            .ok_or_else(|| undeclared(slf.py(), Declares::Struct))
    }
}

#[pymethods]
impl Value {
    /// The value of the class `cls` whose fields the keywords give.
    #[new]
    #[classmethod]
    #[pyo3(signature = (*args, **members))]
    fn new(
        cls: &Bound<'_, PyType>,
        args: &Bound<'_, PyTuple>,
        members: Option<&Bound<'_, PyDict>>,
    ) -> PyResult<Self> {
        let py = cls.py();
        let Some(d) = declaration_of(cls.as_any()) else {
            // A class of `r8.Variant` before its enum declares it, or that class itself.
            let of = match cls.hasattr("__r8_variant__")? {
                true => Declares::Variant,
                false => Declares::Struct,
            };
            return Err(undeclared(py, of));
        };
        let d = d.get();
        if let Ok(first) = args.get_item(0) {
            if let Ok(x) = first.cast::<Made>() {
                return Ok(Value(x.get().0.clone()));
            }
            let fields = d.attributes.iter().map(|a| a.bind(py).to_string());
            let m = FieldsUnnamed {
                name: d.class(),
                fields: fields.collect(),
                of: d.of(),
            };
            return Err(raised::<PyTypeError>(py, &m));
        }
        current(py, d)?;
        made(py, d, call_of(d, members)?, None).map(Value)
    }

    /// `GBM(n_trees=500, learning_rate=0.1)`, the call that makes the value. The
    /// content of a sensitive field is withheld.
    fn __repr__(slf: &Bound<'_, Self>) -> PyResult<String> {
        let (py, d) = (slf.py(), Value::declaration(slf)?);
        let x = as_shown(&slf.get().0);
        let cells = x.field_defs().iter().zip(x.cells());
        let builds = d.get().builds.iter();
        let field =
            |(((f, x), attribute), builds): (((&FieldDef, &Cell), &Py<PyString>), &bool)| {
                let x = missing_as_such(x, &f.ty);
                let text = match f.sensitive {
                    true => None,
                    false if !builds && !matches!(x, Cell::Absent | Cell::Missing) => {
                        Some(unbuilt_text(&f.ty))
                    }
                    false => Some(shown(py, x)?),
                };
                Ok((attribute.bind(py).to_string(), text))
            };
        let fields = cells.zip(&d.get().attributes).zip(builds).map(field);
        let fields: Vec<_> = fields.collect::<PyResult<_>>()?;
        Ok(value_text(&d.get().class(), &fields))
    }

    /// The type and a line for each field, which Jupyter shows. The content of a
    /// sensitive field is withheld.
    fn _repr_html_(&self) -> String {
        notebook_html(&as_shown(&self.0).layout(&LayoutOptions::default().syntax(&PythonSyntax)))
    }

    /// Another object is not equal to a value, by Python's own `==`.
    fn __eq__(&self, other: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        crate::declare::equality(other, |o: &Bound<'_, Value>| {
            self.0.equal_but_reasons(&o.get().0)
        })
    }

    /// The value itself, which never changes.
    fn __copy__(slf: Py<Self>) -> Py<Self> {
        slf
    }

    /// The value itself, whose fields never change.
    fn __deepcopy__(slf: Py<Self>, memo: &Bound<'_, PyAny>) -> Py<Self> {
        let _ = memo;
        slf
    }

    /// The value with the fields `changes` in place of its own, by which
    /// `copy.replace()` makes a changed copy.
    #[pyo3(signature = (**changes))]
    fn __replace__<'py>(
        slf: &Bound<'py, Self>,
        changes: Option<&Bound<'py, PyDict>>,
    ) -> PyResult<Bound<'py, PyAny>> {
        let d = Value::declaration(slf)?;
        current(slf.py(), d.get())?;
        let call = call_of(d.get(), changes)?;
        let x = made(slf.py(), d.get(), call, Some(&slf.get().0))?;
        slf.get_type().call1((Made(x),))
    }
}

/// The object of the cell `x` of the field `f`, whose values Python builds where `builds`.
fn field_object<'py>(
    py: Python<'py>,
    f: &FieldDef,
    x: &Cell,
    builds: bool,
) -> PyResult<Bound<'py, PyAny>> {
    let (name, ty, of) = (f.name.as_str(), &f.ty, Declares::Struct);
    let x = missing_as_such(x, ty);
    match x {
        Cell::Absent | Cell::Missing => object(py, x),
        _ if !builds => Err(unbuilt_error(py, Unbuilt::Read { name, ty, of })),
        _ => object(py, x),
    }
}

/// The content of the sensitive field `name` of the value `x`.
#[pyfunction]
pub fn expose<'py>(x: &Bound<'py, PyAny>, name: &Bound<'py, PyAny>) -> PyResult<Bound<'py, PyAny>> {
    let py = x.py();
    // A table refuses a sensitive column, and a name that no column has, as its own read does.
    if let Ok(table) = x.cast::<TableValue>() {
        table.get_item(name)?;
    }
    let Ok(value) = x.cast::<Value>() else {
        let refused = WrongKind {
            argument: "x".to_string(),
            takes: Takes::StructValue,
            received: received_of(x),
        };
        let d = refused.record(&PythonSyntax);
        return Err(exception::<PyTypeError>(
            py,
            &d.code,
            d.render(&PythonSyntax),
        ));
    };
    if let Some((code, text)) = argument_problem("string", "name", name)? {
        return Err(exception::<PyTypeError>(py, &code, text));
    }
    let (d, x) = (Value::declaration(value)?, &as_shown(&value.get().0));
    let (d, name) = (d.get(), name.extract::<String>()?);
    let at = exposed_field(&d.label(), x.field_defs(), &name, &PythonSyntax)
        .map_err(|d| exception::<PyValueError>(py, &d.code, d.render(&PythonSyntax)))?;
    field_object(py, &x.field_defs()[at], &x.cells()[at], d.builds[at])
}

/// The attribute of a class that reads a field of its values.
#[pyclass(frozen, module = "rtemis.r8._core")]
pub struct Member {
    /// The class's name in code, and in a message on its type.
    class: Box<str>,
    label: Box<str>,
    /// The name of the attribute.
    attribute: Py<PyString>,
    /// The place of the field.
    at: usize,
    /// The type of the class's values, and the place of their variant.
    ty: ValueType,
    variant: usize,
    /// Whether Python builds the values of the field's type.
    builds: bool,
}

/// The attribute of each field of the class of `declaration`, by its name.
#[pyfunction]
pub fn members<'py>(
    py: Python<'py>,
    declaration: &Bound<'py, Declaration>,
) -> PyResult<Bound<'py, PyDict>> {
    let d = declaration.get();
    let out = PyDict::new(py);
    for (at, attribute) in d.attributes.iter().enumerate() {
        let member = Member {
            class: d.class().into(),
            label: d.label().into(),
            attribute: attribute.clone_ref(py),
            at,
            ty: d.ty.clone(),
            variant: d.at.unwrap_or_default(),
            builds: d.builds[at],
        };
        out.set_item(attribute, Bound::new(py, member)?)?;
    }
    Ok(out)
}

impl Member {
    fn immutable(&self, py: Python<'_>, deleted: bool) -> PyErr {
        let m = ValueImmutable {
            name: self.class.to_string(),
            field: self.attribute.bind(py).to_string(),
            deleted,
        };
        raised::<PyAttributeError>(py, &m)
    }
}

#[pymethods]
impl Member {
    /// The field of `instance`, and the attribute itself where the class is asked.
    fn __get__<'py>(
        slf: &Bound<'py, Self>,
        instance: &Bound<'py, PyAny>,
        owner: Option<&Bound<'py, PyAny>>,
    ) -> PyResult<Bound<'py, PyAny>> {
        let _ = owner;
        if instance.is_none() {
            return Ok(slf.clone().into_any());
        }
        let (py, this) = (slf.py(), slf.get());
        let x = &instance.cast::<Value>()?.get().0;
        // The attribute reads the values of its own class alone.
        if x.variant_index() != this.variant || !x.value_type().is_same(&this.ty) {
            return Err(instance.cast::<Member>().map(drop).unwrap_err().into());
        }
        let x = as_shown(x);
        let f = &x.field_defs()[this.at];
        if let Some(d) = read_refusal(&this.label, f, &PythonSyntax) {
            return Err(exception::<PyTypeError>(
                py,
                &d.code,
                d.render(&PythonSyntax),
            ));
        }
        field_object(py, f, &x.cells()[this.at], this.builds)
    }

    fn __set__(&self, instance: &Bound<'_, PyAny>, value: &Bound<'_, PyAny>) -> PyResult<()> {
        let _ = value;
        Err(self.immutable(instance.py(), false))
    }

    fn __delete__(&self, instance: &Bound<'_, PyAny>) -> PyResult<()> {
        Err(self.immutable(instance.py(), true))
    }

    fn __repr__(&self, py: Python<'_>) -> PyResult<String> {
        let name = self.attribute.bind(py).to_cow()?;
        Ok(member_text(&self.class, &name))
    }
}
