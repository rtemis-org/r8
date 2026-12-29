//! The values of a factor as Python's objects: [`Categorical`] and [`Ordinal`], whose
//! methods are those of their base [`Labels`], an immutable sequence of labels that shares
//! the codes of its table or field.
//!
//! An item of a `Categorical` is a `str`. One of an `Ordinal` is an `r8.Level`, a `str`
//! that compares by the order of the levels, so that Python's own `max()`, `min()`, and
//! `sorted()` follow it.

use std::hash::{DefaultHasher, Hash, Hasher};
use std::ops::Range;
use std::sync::Arc;

use pyo3::IntoPyObjectExt;
use pyo3::exceptions::{PyTypeError, PyValueError};
use pyo3::ffi;
use pyo3::prelude::*;
use pyo3::pyclass::CompareOp;
use pyo3::sync::PyOnceLock;
use pyo3::types::{PyDict, PyFloat, PyInt, PyList, PyString, PyTuple, PyType};
use rtemis_r8::diagnostic::messages::class_statement::{
    LabelsArray, LabelsEquality, LabelsOperator, LevelUnknown, LevelsDiffer,
};
use rtemis_r8::diagnostic::problems::{Context, NoObjects, Site, value_refusal};
use rtemis_r8::diagnostic::python_text::{MISSING, items_shown, labels_text};
use rtemis_r8::ir::FieldType;
use rtemis_r8::problem::{PythonSyntax, Segment};
use rtemis_r8::table::owned::{FactorColumn, OwnedColumn};
use rtemis_r8::validate::{Options, RuleCache, ValueError, check_argument_access};
use rtemis_r8::value::{Cell, Within, hash_column};

use crate::capture::{Refused, capture_held};
use crate::declare::registry;
use crate::given::Arg;
use crate::missing::missing;
use crate::refused;
use crate::table::{At, Column, Items, position};
use crate::types::field_type;
use crate::value::{invalid, losses, raised, report};

/// The code of a missing label.
const MISSING_CODE: i32 = i32::MIN;

/// The objects of the levels, which every slice of a value shares.
struct Objects {
    /// The levels, a `tuple` of `str`.
    levels: PyOnceLock<Py<PyTuple>>,
    /// The item of each level, one object for all of its labels, so that a loop
    /// over the labels makes no object for each.
    items: PyOnceLock<Vec<Py<PyAny>>>,
}

impl Objects {
    fn new() -> Arc<Objects> {
        Arc::new(Objects {
            levels: PyOnceLock::new(),
            items: PyOnceLock::new(),
        })
    }
}

/// The labels of a factor: an immutable sequence, whose slices share the codes.
#[pyclass(frozen, subclass, module = "rtemis.r8._core")]
pub struct Labels {
    cells: OwnedColumn,
    objects: Arc<Objects>,
    codes: PyOnceLock<Py<Column>>,
}

impl Labels {
    fn new(cells: OwnedColumn, objects: Arc<Objects>) -> Labels {
        debug_assert!(matches!(cells, OwnedColumn::Factor(_)));
        Labels {
            cells,
            objects,
            codes: PyOnceLock::new(),
        }
    }

    fn factor(&self) -> &FactorColumn {
        match &self.cells {
            OwnedColumn::Factor(x) => x,
            // `new()` takes the cells of a factor alone.
            _ => unreachable!(),
        }
    }

    fn is_ordered(&self) -> bool {
        self.factor().is_ordered()
    }

    /// The labels as the cell of a field, which shares them.
    pub fn cell(&self) -> Option<Cell> {
        Cell::column(self.cells.clone()).ok()
    }

    fn level_tuple<'py>(&self, py: Python<'py>) -> PyResult<&Bound<'py, PyTuple>> {
        let levels = &self.objects.levels;
        let made = levels.get_or_try_init(py, || {
            let texts = self.factor().levels().iter().map(|l| &**l);
            PyTuple::new(py, texts.collect::<Vec<_>>()).map(Bound::unbind)
        });
        Ok(made?.bind(py))
    }

    /// The object of each level.
    fn level_items(&self, py: Python<'_>) -> PyResult<&[Py<PyAny>]> {
        static LEVEL: PyOnceLock<Py<PyType>> = PyOnceLock::new();
        let items = self.objects.items.get_or_try_init(py, || {
            let levels = self.level_tuple(py)?;
            if !self.is_ordered() {
                return Ok(levels.iter().map(Bound::unbind).collect());
            }
            let at = LEVEL
                .import(py, "rtemis.r8._level", "Level")?
                .getattr("_at")?;
            let item = |(i, text)| Ok(at.call1((text, levels, i))?.unbind());
            levels.iter().enumerate().map(item).collect::<PyResult<_>>()
        });
        items.map(Vec::as_slice)
    }

    /// The labels `cells` of the same levels, in the class of `self`.
    fn part<'py>(&self, py: Python<'py>, cells: OwnedColumn) -> PyResult<Bound<'py, PyAny>> {
        object(py, Labels::new(cells, self.objects.clone()))
    }

    /// The texts of the first levels, as Python writes them.
    fn first_levels(&self, py: Python<'_>) -> PyResult<Vec<String>> {
        let levels = self.level_tuple(py)?;
        let shown = 0..items_shown(levels.len());
        shown
            .map(|i| Ok(levels.get_item(i)?.repr()?.to_string()))
            .collect()
    }
}

/// The object of the class `Categorical`, or `Ordinal` where the levels have an order.
fn object(py: Python<'_>, x: Labels) -> PyResult<Bound<'_, PyAny>> {
    let is_ordered = x.is_ordered();
    let base = PyClassInitializer::from(x);
    Ok(match is_ordered {
        true => Bound::new(py, base.add_subclass(Ordinal))?.into_any(),
        false => Bound::new(py, base.add_subclass(Categorical))?.into_any(),
    })
}

/// The object of the cells `x` of a column or of a field: labels for those of a factor,
/// and a `Vec` for others.
pub fn column_object(py: Python<'_>, x: OwnedColumn) -> PyResult<Bound<'_, PyAny>> {
    match x {
        OwnedColumn::Factor(_) => object(py, Labels::new(x, Objects::new())),
        x => Column::of_field(Items::Column(x)).into_bound_py_any(py),
    }
}

/// The labels `labels` of the levels `levels`, which the constructor of the class `class`
/// takes. The levels are refused as those of a type are, and each label that names none.
fn constructed(
    labels: &Bound<'_, PyAny>,
    levels: &Bound<'_, PyAny>,
    ordered: bool,
) -> PyResult<Labels> {
    let py = labels.py();
    let class = if ordered { "Ordinal" } else { "Categorical" };
    let arguments = PyDict::new(py);
    arguments.set_item("levels", levels)?;
    arguments.set_item("ordered", ordered)?;
    // A label that is missing is one of the value; the type of a field or a column admits it.
    arguments.set_item("allow_missing", true)?;
    let ty: FieldType = field_type(py, "R8::type_factor", &arguments)?.0;
    let docs = &*registry().snapshot();
    let refused_labels = |errors: &[ValueError]| {
        let context = Context::of(Site::Value, class);
        let (code, text) = value_refusal(errors, &context, &NoObjects, docs, &PythonSyntax);
        invalid(py, &code, text, errors)
    };
    let node = capture_held(labels).map_err(|r| match r {
        Refused::Python(e) => e,
        Refused::Form(f, mut path) => {
            path.insert(0, Segment::Field("labels".into()));
            refused_labels(&[ValueError::of_form(f, path)])
        }
    })?;
    let (x, cache) = (Arg::new(&node), &mut RuleCache::new());
    // The call states the levels, so that no message reports their use; one reports the
    // `NaN` that become missing labels.
    let found = check_argument_access(x, "labels", &ty, docs, cache, Options::default());
    if !found.errors.is_empty() {
        return Err(refused_labels(&found.errors));
    }
    report(py, class, losses(found.changes))?;
    match Cell::of(x, &ty, &Within::session(docs)) {
        Ok(Cell::Column(x)) => Ok(Labels::new(Arc::unwrap_or_clone(x), Objects::new())),
        // The cell of a factor is a column.
        Ok(_) => unreachable!(),
        Err(rtemis_r8::value::Refused::Invalid(errors)) => Err(refused_labels(&errors)),
        Err(rtemis_r8::value::Refused::Failed(e)) => {
            let d = e.diagnostic(&PythonSyntax);
            Err(invalid(py, &d.code, d.render(&PythonSyntax), &[]))
        }
    }
}

#[pymethods]
impl Labels {
    /// The levels, in order.
    #[getter]
    fn levels<'py>(&self, py: Python<'py>) -> PyResult<Bound<'py, PyTuple>> {
        self.level_tuple(py).cloned()
    }

    /// The position of the level of each label, from 0, in a `Vec`.
    #[getter]
    fn codes(&self, py: Python<'_>) -> PyResult<Py<Column>> {
        let made = self.codes.get_or_try_init(py, || {
            let from_0 = |&c: &i32| if c == MISSING_CODE { c } else { c - 1 };
            let codes: Vec<i32> = self.factor().codes().iter().map(from_0).collect();
            let codes = Items::Column(OwnedColumn::Integer(codes.into()));
            Py::new(py, Column::of_field(codes))
        });
        Ok(made?.clone_ref(py))
    }

    fn __len__(&self) -> usize {
        self.cells.len()
    }

    /// `Categorical(['drug'], levels=['placebo', 'drug'])`. Longer lists show their first
    /// items and the count of the others, in a text that is no code.
    fn __repr__(&self, py: Python<'_>) -> PyResult<String> {
        let (n, levels) = (self.cells.len(), self.level_tuple(py)?);
        let text = |&c: &i32| match c {
            MISSING_CODE => Ok(MISSING.to_string()),
            c => Ok(levels.get_item(c as usize - 1)?.repr()?.to_string()),
        };
        let items = self.factor().codes()[..items_shown(n)].iter().map(text);
        let items: Vec<String> = items.collect::<PyResult<_>>()?;
        let first = self.first_levels(py)?;
        Ok(labels_text(
            self.is_ordered(),
            &items,
            n,
            &first,
            levels.len(),
        ))
    }

    /// The labels in order, by Python's iterator over the positions of a sequence.
    fn __iter__<'py>(slf: &Bound<'py, Self>) -> PyResult<Bound<'py, PyAny>> {
        // SAFETY: `slf` is a live sequence, and the function gives a new reference.
        unsafe { Bound::from_owned_ptr_or_err(slf.py(), ffi::PySeqIter_New(slf.as_ptr())) }
    }

    /// The label at a position from 0, a negative one from the end, or the labels of a
    /// slice, of the same levels.
    fn __getitem__<'py>(&self, index: &Bound<'py, PyAny>) -> PyResult<Bound<'py, PyAny>> {
        let py = index.py();
        let cells = match position(index, self.cells.len())? {
            At::Range(at) => self.cells.slice(at),
            At::Steps(at) => self.cells.take(&at).map_err(|e| refused(py, &e))?,
            At::Item(i) => {
                return match self.factor().codes()[i] {
                    MISSING_CODE => missing(py),
                    c => Ok(self.level_items(py)?[c as usize - 1].bind(py).clone()),
                };
            }
        };
        self.part(py, cells)
    }

    /// Whether another value of the class holds the same labels of the same levels, in
    /// the same order. A text, a list, a tuple, an array, and a number are refused, since
    /// each could ask for one answer or for one answer a label; an object of another class
    /// is unequal. The order of two values is not defined.
    fn __richcmp__(&self, other: &Bound<'_, PyAny>, op: CompareOp) -> PyResult<Py<PyAny>> {
        let (py, ordered) = (other.py(), self.is_ordered());
        let operator = match op {
            CompareOp::Eq | CompareOp::Ne => {
                if let Ok(x) = other.cast::<Labels>() {
                    let is_equal = self.cells == x.get().cells;
                    return (is_equal == matches!(op, CompareOp::Eq)).into_py_any(py);
                }
                let is_refused = other.is_instance_of::<PyString>()
                    || other.is_instance_of::<PyList>()
                    || other.is_instance_of::<PyTuple>()
                    || other.is_instance_of::<PyInt>()
                    || other.is_instance_of::<PyFloat>()
                    || other.hasattr("__array_interface__")?;
                if !is_refused {
                    return Ok(py.NotImplemented());
                }
                let class = other.get_type().name()?.to_string();
                let text = other.extract::<String>().ok();
                let text = text.filter(|t| t.chars().count() <= 40);
                return Err(raised::<PyTypeError>(
                    py,
                    &LabelsEquality {
                        ordered,
                        class,
                        text,
                    },
                ));
            }
            CompareOp::Lt => "<",
            CompareOp::Le => "<=",
            CompareOp::Gt => ">",
            CompareOp::Ge => ">=",
        };
        let operator = operator.to_string();
        Err(raised::<PyTypeError>(
            py,
            &LabelsOperator { ordered, operator },
        ))
    }

    /// A hash that equal values share, in one process.
    fn __hash__(&self) -> u64 {
        let mut h = DefaultHasher::new();
        self.is_ordered().hash(&mut h);
        hash_column(&self.cells, &mut h);
        h.finish()
    }

    /// The position of the first label `value` from `start` to `stop`.
    #[pyo3(signature = (value, start = 0, stop = isize::MAX))]
    fn index<'py>(
        slf: &Bound<'py, Self>,
        value: &Bound<'py, PyAny>,
        start: isize,
        stop: isize,
    ) -> PyResult<Bound<'py, PyAny>> {
        crate::table::in_tuple(slf.as_any(), "index", (value, start, stop))
    }

    /// The number of labels `value`.
    fn count<'py>(
        slf: &Bound<'py, Self>,
        value: &Bound<'py, PyAny>,
    ) -> PyResult<Bound<'py, PyAny>> {
        crate::table::in_tuple(slf.as_any(), "count", (value,))
    }

    /// The labels from the last to the first.
    fn __reversed__<'py>(&self, py: Python<'py>) -> PyResult<Bound<'py, PyAny>> {
        let at: Vec<u32> = (0..self.cells.len() as u32).rev().collect();
        let cells = self.cells.take(&at).map_err(|e| refused(py, &e))?;
        self.part(py, cells)?.call_method0("__iter__")
    }

    /// The value itself, which never changes.
    fn __copy__(slf: Py<Self>) -> Py<Self> {
        slf
    }

    /// The value itself, whose labels never change.
    fn __deepcopy__(slf: Py<Self>, memo: &Bound<'_, PyAny>) -> Py<Self> {
        let _ = memo;
        slf
    }

    /// Refuses an array of the object, which would lose the levels.
    #[pyo3(signature = (dtype = None, copy = None))]
    fn __array__(
        &self,
        py: Python<'_>,
        dtype: Option<&Bound<'_, PyAny>>,
        copy: Option<bool>,
    ) -> PyResult<()> {
        let _ = (dtype, copy);
        let ordered = self.is_ordered();
        Err(raised::<PyTypeError>(py, &LabelsArray { ordered }))
    }
}

/// Categorical labels: an immutable sequence of texts, each one of `levels`.
///
/// `r8.Categorical(["drug", "placebo"], levels=["placebo", "drug"])` makes one, and a
/// field or a column of the type `r8.type_factor()` reads as one. A field whose type
/// states the levels takes a list of labels too, and one of `r8.type_factor_open()` the
/// object alone, since a list states no levels.
///
/// `x.levels` holds the levels, and `x.codes` the position of the level of each label,
/// from 0. An item is a `str`. The levels have no order: `max()` and `sorted()` of the
/// labels are those of texts, by the alphabet, and labels whose levels are ranked are an
/// `r8.Ordinal`. `==` compares two objects, with their levels.
#[pyclass(frozen, extends = Labels, module = "rtemis.r8")]
pub struct Categorical;

#[pymethods]
impl Categorical {
    #[new]
    fn new(
        labels: &Bound<'_, PyAny>,
        levels: &Bound<'_, PyAny>,
    ) -> PyResult<PyClassInitializer<Self>> {
        let base = constructed(labels, levels, false)?;
        Ok(PyClassInitializer::from(base).add_subclass(Categorical))
    }
}

/// Ordinal labels: an immutable sequence of texts, each one of `levels`, which are in
/// order from the lowest.
///
/// `r8.Ordinal(["severe", "mild"], levels=["mild", "severe"])` makes one, and a field or a
/// column of the type `r8.type_factor(levels, ordered=True)` reads as one. A field whose
/// type states the levels takes a list of labels too.
///
/// `x.levels` holds the levels, and `x.codes` the position of the level of each label,
/// from 0. An item is an `r8.Level`, a `str` that compares by the order of the levels, so
/// that `max(x)`, `min(x)`, `sorted(x)`, and `x[0] < "severe"` follow it. `==` compares two
/// objects, with their levels.
///
/// pandas and polars copy a list of the items to plain texts, whose order is the
/// alphabet: `pandas.Series(list(x)).max()` is no highest level. Their ordered categorical
/// column keeps the order, such as
/// `pandas.Categorical.from_codes(x.codes, x.levels, ordered=True)`.
#[pyclass(frozen, extends = Labels, module = "rtemis.r8")]
pub struct Ordinal;

#[pymethods]
impl Ordinal {
    #[new]
    fn new(
        labels: &Bound<'_, PyAny>,
        levels: &Bound<'_, PyAny>,
    ) -> PyResult<PyClassInitializer<Self>> {
        let base = constructed(labels, levels, true)?;
        Ok(PyClassInitializer::from(base).add_subclass(Ordinal))
    }
}

/// Refuses the text `label`, which names none of `levels`: of an item that is made where
/// `made`, and otherwise of a comparison with one.
#[pyfunction]
pub fn refuse_level(label: &str, levels: &Bound<'_, PyTuple>, made: bool) -> PyResult<()> {
    let shown: Range<usize> = 0..items_shown(levels.len());
    let first = shown.map(|i| levels.get_item(i)?.extract());
    let m = LevelUnknown {
        label: label.to_string(),
        levels: first.collect::<PyResult<_>>()?,
        count: levels.len() as u64,
        made,
    };
    Err(raised::<PyValueError>(levels.py(), &m))
}

/// Refuses the comparison of two items of other levels.
#[pyfunction]
pub fn refuse_levels(py: Python<'_>) -> PyResult<()> {
    Err(raised::<PyTypeError>(py, &LevelsDiffer {}))
}
