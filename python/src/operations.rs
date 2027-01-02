//! The operations of a table of the core, as methods of Python's [`Table`]. Each
//! gives the table that the core makes and the messages of the call, and raises
//! `R8Error` with the core's code and words for a refusal.
//!
//! An expression and a column type are given in the form of the IR, as Python's
//! objects of its JSON. The names and the methods are those of the probe, without a
//! public interface.

use pyo3::exceptions::PyValueError;
use pyo3::prelude::*;
use pyo3::types::{PyBool, PyDelta, PyDeltaAccess, PyDict, PyList};
use pythonize::Depythonizer;
use rtemis_r8::Error;
use rtemis_r8::diagnostic::problems::{Context, NoObjects, Site, value_refusal};
use rtemis_r8::diagnostic::tables::{IndexRefusal, Part, expression_problems};
use rtemis_r8::diagnostic::{Diagnostic, Object, Received};
use rtemis_r8::duration::DurationUnit;
use rtemis_r8::index::IndexFault;
use rtemis_r8::ir::build::with_missing;
use rtemis_r8::ir::{FieldType, Logic};
use rtemis_r8::memory::MemoryLimit;
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::problem::PythonSyntax;
use rtemis_r8::rules::{ExprPlace, NoLookup, read};
use rtemis_r8::semi_structured::untyped;
use rtemis_r8::table::correlation::Coefficient;
use rtemis_r8::table::join::{
    AsOf, Bounds, How, Join, MaxDistance, MustMatch, Ordered, Overlap, Relationship,
    SearchDirection,
};
use rtemis_r8::table::owned::{
    self, Assignment, ColumnNames, ConvertOptions, Notes, OwnedColumn, Settings, Values,
};
use rtemis_r8::table::reshape::pivot::MAX_COLUMNS;
use rtemis_r8::table::reshape::{Aggregate, Columns, Group, Pivot, RowOrder, Unpivot};
use rtemis_r8::validate::{Options, RuleCache, check_argument_access};

use crate::capture::{Cells, Node, Zone};
use crate::table::{Column, Items, Table};
use crate::template::GivenText;
use crate::types::received_of;
use crate::view::PyView;
use crate::{argument, captured, recorded, refusal, refused, word};

/// The table of an operation, and its messages, each a dictionary of its code and
/// its text.
type Made<'py> = (Table, Bound<'py, PyList>);

/// The table or the refusal of an operation of the core.
type Done = Result<(owned::Table, Notes), Error>;

/// A column of a call by its name, its value or its expression, and the type that
/// the call states for it.
type Named<'py> = (String, Bound<'py, PyAny>, Option<Bound<'py, PyAny>>);

/// The arguments that every join takes beside its ordered match.
struct JoinOptions<'a, 'py> {
    by: &'a Option<Vec<String>>,
    by_y: &'a Option<Vec<String>>,
    how: &'a Option<Bound<'py, PyAny>>,
    relationship: &'a Option<Bound<'py, PyAny>>,
    must_match: &'a Option<Bound<'py, PyAny>>,
    suffix_y: &'a Option<String>,
    memory_limit: &'a Option<Bound<'py, PyAny>>,
}

/// The texts of `names`, as the core takes them.
pub(crate) fn texts(names: &[String]) -> Vec<&str> {
    names.iter().map(String::as_str).collect()
}

/// The setting `memory_limit` of a call, its default for `None`.
fn limit(bytes: &Option<Bound<'_, PyAny>>) -> PyResult<MemoryLimit> {
    let Some(bytes) = bytes else {
        return Ok(MemoryLimit::default());
    };
    argument("bytes", "memory_limit", bytes)?;
    Ok(MemoryLimit::of_number(bytes.extract()?).unwrap_or_default())
}

/// The value of the option `name` that `x` names, `default` for `None`.
fn option<T>(
    name: &str,
    x: &Option<Bound<'_, PyAny>>,
    parse: impl Fn(&str) -> Option<T>,
    default: T,
) -> PyResult<T> {
    x.as_ref().map_or(Ok(default), |x| word(name, x, parse))
}

/// The expression `x`, which computes the column `name`, or chooses rows where the
/// call names no column.
fn expression(x: &Bound<'_, PyAny>, name: Option<&str>) -> PyResult<Logic> {
    let tree = untyped(&mut Depythonizer::from_object(x)).map_err(PyErr::from)?;
    read(&tree, "").map_err(|errors| {
        let errors = [(name.map(str::to_string), errors)];
        recorded(x.py(), &expression_problems(&errors, &PythonSyntax))
    })
}

/// The column type `x`, `None` where the call states none.
fn column_type(x: &Option<Bound<'_, PyAny>>) -> PyResult<Option<FieldType>> {
    let x = x.as_ref().map(pythonize::depythonize).transpose();
    x.map_err(PyErr::from)
}

/// The type of a column of the cells `x`, by the class of the first that is not
/// missing: the default of its kind, a date-time in the zone of that cell, and doubles
/// where an `int` and a `float` are among them; `None` where no cell
/// has a class of a column's.
pub(crate) fn own_type(x: &Node) -> Option<FieldType> {
    let first = match x {
        // A list of missing items is one of doubles where one is a `NaN`.
        Node::List(items) => {
            let present = items.iter().find(|n| !n.is_missing_or_nan());
            present.or_else(|| items.iter().find(|n| n.is_nan()))
        }
        _ => None,
    };
    if let Some(Node::Instant(_, Zone::Named(zone))) = first {
        let inner = FieldType::Posixct {
            zone: Some(zone.as_str().into()),
            round_to_microsecond: false,
        };
        return Some(with_missing(inner, true));
    }
    let of = |n: &Node| match n {
        Node::Bool(_) => Some(ColumnKind::Logical),
        Node::Int(_) => Some(ColumnKind::Integer),
        Node::Float(_) | Node::BigInt(_) => Some(ColumnKind::Double),
        Node::Str(_) | Node::Surrogate => Some(ColumnKind::Character),
        Node::Date(_) => Some(ColumnKind::Date),
        Node::Instant(..) => Some(ColumnKind::DateTime),
        Node::Civil(_) => Some(ColumnKind::CivilDatetime),
        _ => None,
    };
    let kind = match x {
        // An array without cells has the type that its dtype states.
        Node::Array(a) => match a.cell(0) {
            Some(n) => of(&n),
            None => Some(match a.cells {
                Cells::Float64(_) | Cells::Doubles(_) => ColumnKind::Double,
                Cells::Int32(_) | Cells::Integers(_) | Cells::Unsigned(_) => ColumnKind::Integer,
                Cells::Bools(_) => ColumnKind::Logical,
            }),
        },
        Node::List(items) => {
            let doubles = || items.iter().any(|n| matches!(n, Node::Float(_)));
            match of(first?) {
                Some(ColumnKind::Integer) if doubles() => Some(ColumnKind::Double),
                first => first,
            }
        }
        _ => None,
    };
    kind?.default_type()
}

/// The cells of `value`, a sequence or an array, that a call gives the argument or
/// the column `name`: of their own kind, or, where no cell has one, as in an empty
/// list, of the type `ty`, else logicals. Cells of several kinds are refused by the
/// exception that `refuse` makes.
pub(crate) fn cells(
    value: &Bound<'_, PyAny>,
    name: &str,
    ty: Option<&FieldType>,
    refuse: fn(Python<'_>, &str, String) -> PyErr,
) -> PyResult<OwnedColumn> {
    let context = Context::of(Site::Argument, name);
    let n = captured(value, &context)?;
    let element = own_type(&n)
        .or_else(|| ty.cloned())
        .unwrap_or(FieldType::Logical);
    let whole = FieldType::Vec {
        element: Box::new(element),
        min_length: None,
        max_length: None,
        unique: false,
    };
    let (cache, options) = (&mut RuleCache::default(), Options::default());
    let v = PyView::new(&n);
    let errors = check_argument_access(v, name, &whole, &NoLookup, cache, options).errors;
    if !errors.is_empty() {
        let (code, text) = value_refusal(&errors, &context, &NoObjects, &NoLookup, &PythonSyntax);
        return Err(refuse(value.py(), &code, text));
    }
    let FieldType::Vec { element, .. } = &whole else {
        unreachable!()
    };
    OwnedColumn::from_access(v, element, value.len()?).map_err(|e| refused(value.py(), &e))
}

/// The refusal of `name`, which none of the columns `names` has.
pub(crate) fn unknown_column(names: &ColumnNames, name: &str) -> IndexRefusal {
    IndexRefusal {
        argument: "name".to_string(),
        part: Part::Column,
        count: names.len() as u64,
        fault: IndexFault::Unknown {
            name: name.to_string(),
            at: 0,
        },
        index: Received::element(Object::Text, name, 0),
        names: names.iter().map(str::to_string).collect(),
        one: true,
    }
}

/// The messages `records`, each a dictionary of its code and its text.
fn messages<'py>(py: Python<'py>, records: &[Diagnostic]) -> PyResult<Bound<'py, PyList>> {
    let out = PyList::empty(py);
    for d in records {
        let m = PyDict::new(py);
        m.set_item("code", &*d.code)?;
        m.set_item("message", d.render(&PythonSyntax))?;
        out.append(m)?;
    }
    Ok(out)
}

impl Table {
    /// The rows `rows` as the core takes them, a negative one from the end. Refuses one
    /// that the table lacks, as the core refuses it (`index_out_of_range`).
    fn positions(&self, py: Python<'_>, rows: &[i64]) -> PyResult<Vec<u32>> {
        let count = self.cells.rows() as u64;
        let position = |(at, &row): (usize, &i64)| {
            let from_start = if row < 0 {
                row.saturating_add_unsigned(count)
            } else {
                row
            };
            let found = u32::try_from(from_start).ok();
            found.filter(|&r| u64::from(r) < count).ok_or_else(|| {
                let refused = IndexRefusal {
                    argument: "rows".to_string(),
                    part: Part::Row,
                    count,
                    fault: IndexFault::OutOfRange {
                        value: row as f64,
                        at: at as u64,
                    },
                    index: Received::elements(Object::Number, rows.len() as u64),
                    names: Vec::new(),
                    one: false,
                };
                recorded(py, &refused.record(&PythonSyntax))
            })
        };
        rows.iter().enumerate().map(position).collect()
    }

    /// The table that the operation `f` makes of this one, with its messages.
    fn made<'py>(
        &self,
        py: Python<'py>,
        f: impl FnOnce(&owned::Table) -> Done,
    ) -> PyResult<Made<'py>> {
        let x = &self.cells;
        let (cells, notes) = f(x).map_err(|e| refused(py, &e))?;
        let messages = messages(py, &notes.diagnostics(&PythonSyntax))?;
        let declarations = self.declarations.clone_ref(py);
        Ok((
            Table {
                cells,
                declarations,
            },
            messages,
        ))
    }

    /// The join of this table and `y` that the call states, by equal keys and the
    /// match `ordered`.
    fn joined<'py>(
        &self,
        y: &Bound<'py, Table>,
        options: &JoinOptions<'_, '_>,
        ordered: Option<Ordered<'_>>,
    ) -> PyResult<Made<'py>> {
        let o = options;
        let settings = Settings::default().with_memory_limit(limit(o.memory_limit)?);
        let (by, by_y) = (o.by.as_deref().map(texts), o.by_y.as_deref().map(texts));
        let mut call = Join::default();
        call.by = by.as_deref();
        call.by_y = by_y.as_deref();
        call.how = option("how", o.how, How::parse, call.how)?;
        call.relationship = option(
            "relationship",
            o.relationship,
            Relationship::parse,
            call.relationship,
        )?;
        call.must_match = option(
            "must_match",
            o.must_match,
            MustMatch::parse,
            call.must_match,
        )?;
        call.suffix_y = o.suffix_y.as_deref();
        call.ordered = ordered;
        let py = y.py();
        let y = &y.get().cells;
        self.made(py, |x| owned::Table::join(x, y, &call, &settings))
    }
}

#[pymethods]
impl Table {
    /// The qualified name of its type.
    #[getter]
    fn r#type(&self) -> String {
        self.cells.type_name().to_string()
    }

    /// The number of rows.
    #[getter]
    fn rows(&self) -> usize {
        self.cells.rows()
    }

    /// The names of the columns, the declared ones first.
    #[getter]
    fn names(&self) -> Vec<&str> {
        self.cells.names().iter().collect()
    }

    /// The column `name`, which shares the cells of the table. Raises `R8Error`
    /// (`unknown_column`) for a name of no column, and (`column_sensitive`) for a
    /// sensitive column.
    fn column(&self, py: Python<'_>, name: &str) -> PyResult<Column> {
        let names = self.cells.names();
        if let Some(i) = names.find(name).first() {
            if let Some(refused) = self.cells.read_refusal(i) {
                return Err(recorded(py, &Diagnostic::refusal(&refused, &PythonSyntax)));
            }
            let items = Items::Column(self.cells.columns()[i].clone());
            return Ok(Column { items, none: true });
        }
        Err(recorded(
            py,
            &unknown_column(names, name).record(&PythonSyntax),
        ))
    }

    /// The rows at the positions `rows` from 0, a negative one from the end, in that
    /// order.
    fn take<'py>(&self, py: Python<'py>, rows: Vec<i64>) -> PyResult<Made<'py>> {
        let rows = self.positions(py, &rows)?;
        self.made(py, |x| x.take(&rows, &Settings::default()))
    }

    /// The rows at the positions `rows` of the columns named.
    fn index<'py>(
        &self,
        py: Python<'py>,
        rows: Vec<i64>,
        columns: Vec<String>,
    ) -> PyResult<Made<'py>> {
        let rows = self.positions(py, &rows)?;
        self.made(py, |x| {
            x.index(&rows, &texts(&columns), &Settings::default())
        })
    }

    /// The columns named, the declared ones first.
    fn select<'py>(&self, py: Python<'py>, columns: Vec<String>) -> PyResult<Made<'py>> {
        self.made(py, |x| x.select(&texts(&columns), &Settings::default()))
    }

    /// The table without the columns named.
    fn drop<'py>(&self, py: Python<'py>, columns: Vec<String>) -> PyResult<Made<'py>> {
        self.made(py, |x| x.drop(&texts(&columns), &Settings::default()))
    }

    /// The rows where the expression `rule` is true.
    fn filter<'py>(&self, rule: &Bound<'py, PyAny>) -> PyResult<Made<'py>> {
        let py = rule.py();
        let rule = expression(rule, None)?;
        self.made(py, |x| x.filter(&rule, &Settings::default()))
    }

    /// The rows in the order of the columns `by`, descending in those of
    /// `descending`.
    #[pyo3(signature = (by, *, descending = Vec::new()))]
    fn sort<'py>(
        &self,
        py: Python<'py>,
        by: Vec<String>,
        descending: Vec<String>,
    ) -> PyResult<Made<'py>> {
        self.made(py, |x| {
            x.sort(&texts(&by), &texts(&descending), &Settings::default())
        })
    }

    /// The first row of each combination of the cells of `by`, or of every column.
    #[pyo3(signature = (by = None))]
    fn deduplicate<'py>(&self, py: Python<'py>, by: Option<Vec<String>>) -> PyResult<Made<'py>> {
        self.made(py, |x| {
            x.deduplicate(by.as_deref().map(texts).as_deref(), &Settings::default())
        })
    }

    /// The correlation of each pair of `columns`.
    #[pyo3(signature = (columns, *, coefficient = "pearson", skip_missing = false))]
    fn pairwise_cor<'py>(
        &self,
        py: Python<'py>,
        columns: Vec<String>,
        coefficient: &str,
        skip_missing: bool,
    ) -> PyResult<Made<'py>> {
        let coefficient = Coefficient::parse(coefficient).map_err(PyValueError::new_err)?;
        self.made(py, |x| {
            x.pairwise_cor(
                &texts(&columns),
                coefficient,
                skip_missing,
                &Settings::default(),
            )
        })
    }

    /// The table whose columns `old` are named `new`, pairwise.
    fn rename<'py>(
        &self,
        py: Python<'py>,
        old: Vec<String>,
        new: Vec<String>,
    ) -> PyResult<Made<'py>> {
        self.made(py, |x| {
            x.rename(&texts(&old), &texts(&new), &Settings::default())
        })
    }

    /// The table whose categorical or text column `column` has the levels `levels`, in
    /// order.
    #[pyo3(signature = (column, levels = None))]
    fn set_levels<'py>(
        &self,
        py: Python<'py>,
        column: &str,
        levels: Option<Vec<String>>,
    ) -> PyResult<Made<'py>> {
        self.made(py, |x| {
            let levels = levels.as_deref().map(texts);
            x.set_levels(column, levels.as_deref(), &Settings::default())
        })
    }

    /// The table whose columns `columns` of doubles, by default every one, hold a missing
    /// value for each `NaN`.
    #[pyo3(signature = (columns = None))]
    fn nan_to_missing<'py>(
        &self,
        py: Python<'py>,
        columns: Option<Vec<String>>,
    ) -> PyResult<Made<'py>> {
        self.made(py, |x| {
            let columns = columns.as_deref().map(texts);
            x.nan_to_missing(columns.as_deref(), &Settings::default())
        })
    }

    /// The rows without a missing value in the columns `columns`, by default in every one.
    #[pyo3(signature = (columns = None))]
    fn omit_missing<'py>(
        &self,
        py: Python<'py>,
        columns: Option<Vec<String>>,
    ) -> PyResult<Made<'py>> {
        self.made(py, |x| {
            let columns = columns.as_deref().map(texts);
            x.omit_missing(columns.as_deref(), &Settings::default())
        })
    }

    /// The table, whose columns `columns`, by default every one, must have a value in every
    /// row.
    #[pyo3(signature = (columns = None))]
    fn require_nonmissing<'py>(
        &self,
        py: Python<'py>,
        columns: Option<Vec<String>>,
    ) -> PyResult<Made<'py>> {
        self.made(py, |x| {
            let columns = columns.as_deref().map(texts);
            x.require_nonmissing(columns.as_deref(), &Settings::default())
        })
    }

    /// The table whose levels `old` of the column `column` are named `new`, pairwise.
    fn rename_levels<'py>(
        &self,
        py: Python<'py>,
        column: &str,
        old: Vec<String>,
        new: Vec<String>,
    ) -> PyResult<Made<'py>> {
        self.made(py, |x| {
            x.rename_levels(column, &texts(&old), &texts(&new), &Settings::default())
        })
    }

    /// The table of the values that `function`, a text of r8, gives for each column.
    fn map_columns<'py>(&self, function: &Bound<'py, PyAny>) -> PyResult<Made<'py>> {
        let py = function.py();
        let f = GivenText::of(function)?.function(py, "f", ExprPlace::Calculation, recorded)?;
        self.made(py, |x| x.map_columns(&f, &Settings::default()))
    }

    /// The table as one of the type `type`; `reorder_levels` puts the levels of a
    /// factor in the declared order, and `convert_zones` gives date-times the
    /// declared zone at the same instants, each refused otherwise.
    #[pyo3(signature = (r#type, *, reorder_levels = false, convert_zones = false))]
    fn convert<'py>(
        &self,
        py: Python<'py>,
        r#type: &str,
        reorder_levels: bool,
        convert_zones: bool,
    ) -> PyResult<Made<'py>> {
        let options = ConvertOptions::default()
            .with_reorder_levels(reorder_levels)
            .with_convert_zones(convert_zones);
        let declarations = self.declarations.get();
        let to = declarations.named(py, r#type)?;
        let found = declarations.snapshot().table_type(&to);
        self.made(py, |x| x.convert(&found?, &options, &Settings::default()))
    }

    /// The rows of `tables`, one table after another, as a table of the type of the
    /// first.
    #[staticmethod]
    fn bind<'py>(py: Python<'py>, tables: Vec<Bound<'py, Table>>) -> PyResult<Made<'py>> {
        let cells: Vec<_> = tables.iter().map(|t| &t.get().cells).collect();
        let bind = || owned::Table::bind(&cells, &Settings::default());
        match tables.first() {
            Some(first) => first.get().made(py, |_| bind()),
            None => Err(bind().map_or_else(|e| refused(py, &e), |_| unreachable!())),
        }
    }

    /// The table with each column of `columns` replaced or added: its cells, a
    /// sequence or an array, or a dictionary, the expression that computes it over
    /// the rows, or over the groups by the columns `by`.
    #[pyo3(signature = (columns, *, by = Vec::new(), memory_limit = None))]
    fn assign<'py>(
        &self,
        py: Python<'py>,
        columns: Vec<Named<'py>>,
        by: Vec<String>,
        memory_limit: Option<Bound<'py, PyAny>>,
    ) -> PyResult<Made<'py>> {
        enum Given {
            Cells(OwnedColumn),
            Expr(Logic),
        }
        let settings = Settings::default().with_memory_limit(limit(&memory_limit)?);
        let mut given = Vec::with_capacity(columns.len());
        for (name, value, ty) in &columns {
            let ty = column_type(ty)?;
            let declared = self
                .cells
                .table_type()
                .def()
                .columns
                .iter()
                .find(|c| c.name.as_str() == name);
            let shared = value.cast::<Column>().ok().map(|c| &c.get().items);
            let value = if let Some(Items::Column(x)) = shared {
                Given::Cells(x.clone())
            } else if value.is_instance_of::<PyDict>() {
                Given::Expr(expression(value, Some(name))?)
            } else {
                let stated = ty.as_ref().or(declared.map(|c| &c.ty));
                Given::Cells(cells(value, name, stated, refusal)?)
            };
            given.push((name, value, ty));
        }
        let given: Vec<_> = (given.iter())
            .map(|(name, value, ty)| Assignment {
                column: name,
                values: match value {
                    Given::Cells(c) => Values::Cells(c),
                    Given::Expr(e) => Values::Expr(e),
                },
                ty: ty.as_ref(),
            })
            .collect();
        self.made(py, |x| x.assign(&given, &texts(&by), &settings))
    }

    /// The values of the expressions `aggregates` over each group by the columns
    /// `by`, one row for each group.
    #[pyo3(signature = (aggregates, *, by = Vec::new(), memory_limit = None))]
    fn summarize<'py>(
        &self,
        py: Python<'py>,
        aggregates: Vec<Named<'py>>,
        by: Vec<String>,
        memory_limit: Option<Bound<'py, PyAny>>,
    ) -> PyResult<Made<'py>> {
        let settings = Settings::default().with_memory_limit(limit(&memory_limit)?);
        let read = entries(&aggregates)?;
        let entries = aggregates_of(&read);
        self.made(py, |x| x.summarize(&entries, &texts(&by), &settings))
    }

    /// The wide form of the table: a column for each value of the column
    /// `names_from`, of the cells of `values_from` or of the expressions
    /// `aggregates`, with a row for each group by the columns `by`.
    #[pyo3(signature = (names_from, *, values_from = None, aggregates = None, by = None, separator = "_", fill = None, max_columns = MAX_COLUMNS, memory_limit = None))]
    #[allow(clippy::too_many_arguments)]
    fn pivot<'py>(
        &self,
        py: Python<'py>,
        names_from: &str,
        values_from: Option<Vec<String>>,
        aggregates: Option<Vec<Named<'py>>>,
        by: Option<Vec<String>>,
        separator: &str,
        fill: Option<Bound<'py, PyAny>>,
        max_columns: u64,
        memory_limit: Option<Bound<'py, PyAny>>,
    ) -> PyResult<Made<'py>> {
        let read = aggregates.as_deref().map(entries).transpose()?;
        let entries = read.as_deref().map(aggregates_of);
        let (values_from, by) = (values_from.as_deref().map(texts), by.as_deref().map(texts));
        // A sequence keeps its number of values, which the core refuses beyond one.
        let fill = fill.map(|f| match f.cast::<PyList>() {
            Ok(list) => cells(list.as_any(), "fill", None, refusal),
            Err(_) => cells(PyList::new(py, [f])?.as_any(), "fill", None, refusal),
        });
        let fill = fill.transpose()?;
        let settings = Settings::default().with_memory_limit(limit(&memory_limit)?);
        let call = Pivot {
            names_from,
            values_from: values_from.as_deref(),
            aggregates: entries.as_deref(),
            by: by.as_deref(),
            separator,
            max_columns,
            memory_limit: settings.memory_limit,
            threads: settings.threads,
        };
        self.made(py, |x| x.pivot(&call, fill.as_ref(), &settings))
    }

    /// The long form of the table: a row for each cell of the columns `columns`,
    /// a sequence of names, or a dictionary of the value columns, each with the
    /// names of the columns that it stacks.
    #[pyo3(signature = (columns, *, names_to = "name", values_to = None, labels = None, drop_missing = false, row_order = None, memory_limit = None))]
    #[allow(clippy::too_many_arguments)]
    fn unpivot<'py>(
        &self,
        py: Python<'py>,
        columns: Bound<'py, PyAny>,
        names_to: &str,
        values_to: Option<&str>,
        labels: Option<Vec<String>>,
        drop_missing: bool,
        row_order: Option<Bound<'py, PyAny>>,
        memory_limit: Option<Bound<'py, PyAny>>,
    ) -> PyResult<Made<'py>> {
        let groups: Option<Vec<(String, Vec<String>)>> = match columns.cast::<PyDict>() {
            Ok(groups) => Some(groups.items().extract()?),
            Err(_) => None,
        };
        let one: Vec<String> = match &groups {
            Some(_) => Vec::new(),
            None => columns.extract()?,
        };
        let stacked: Vec<_> = (groups.iter().flatten())
            .map(|(name, columns)| (name, texts(columns)))
            .collect();
        let stacked: Vec<_> = (stacked.iter())
            .map(|(name, columns)| Group { name, columns })
            .collect();
        let (one, labels) = (texts(&one), labels.as_deref().map(texts));
        let settings = Settings::default().with_memory_limit(limit(&memory_limit)?);
        let call = Unpivot {
            columns: match &groups {
                Some(_) => Columns::Groups(&stacked),
                None => Columns::One(&one),
            },
            names_to,
            values_to,
            labels: labels.as_deref(),
            drop_missing,
            row_order: option(
                "row_order",
                &row_order,
                RowOrder::from_name,
                RowOrder::default(),
            )?,
            memory_limit: settings.memory_limit,
            threads: settings.threads,
        };
        self.made(py, |x| x.unpivot(&call, &settings))
    }

    /// The rows of the table with those of `y` whose keys are equal.
    #[pyo3(signature = (y, *, by = None, by_y = None, how = None, relationship = None, must_match = None, suffix_y = None, memory_limit = None))]
    #[allow(clippy::too_many_arguments)]
    fn join<'py>(
        &self,
        y: &Bound<'py, Table>,
        by: Option<Vec<String>>,
        by_y: Option<Vec<String>>,
        how: Option<Bound<'py, PyAny>>,
        relationship: Option<Bound<'py, PyAny>>,
        must_match: Option<Bound<'py, PyAny>>,
        suffix_y: Option<String>,
        memory_limit: Option<Bound<'py, PyAny>>,
    ) -> PyResult<Made<'py>> {
        let options = JoinOptions {
            by: &by,
            by_y: &by_y,
            how: &how,
            relationship: &relationship,
            must_match: &must_match,
            suffix_y: &suffix_y,
            memory_limit: &memory_limit,
        };
        self.joined(y, &options, None)
    }

    /// The rows of the table, each with the row of `y` of equal keys whose value of
    /// the ordered column is the nearest in the direction `search_direction`.
    #[pyo3(signature = (y, asof, *, asof_y = None, search_direction = None, allow_exact_matches = true, max_distance = None, by = None, by_y = None, how = None, relationship = None, must_match = None, suffix_y = None, memory_limit = None))]
    #[allow(clippy::too_many_arguments)]
    fn join_asof<'py>(
        &self,
        y: &Bound<'py, Table>,
        asof: &str,
        asof_y: Option<&str>,
        search_direction: Option<Bound<'py, PyAny>>,
        allow_exact_matches: bool,
        max_distance: Option<Bound<'py, PyAny>>,
        by: Option<Vec<String>>,
        by_y: Option<Vec<String>>,
        how: Option<Bound<'py, PyAny>>,
        relationship: Option<Bound<'py, PyAny>>,
        must_match: Option<Bound<'py, PyAny>>,
        suffix_y: Option<String>,
        memory_limit: Option<Bound<'py, PyAny>>,
    ) -> PyResult<Made<'py>> {
        let max_distance = max_distance.as_ref().map(distance);
        let ordered = Ordered::AsOf(AsOf {
            asof,
            asof_y,
            search_direction: option(
                "search_direction",
                &search_direction,
                SearchDirection::parse,
                SearchDirection::Backward,
            )?,
            allow_exact_matches,
            max_distance: max_distance.as_ref(),
        });
        let options = JoinOptions {
            by: &by,
            by_y: &by_y,
            how: &how,
            relationship: &relationship,
            must_match: &must_match,
            suffix_y: &suffix_y,
            memory_limit: &memory_limit,
        };
        self.joined(y, &options, Some(ordered))
    }

    /// The rows of the table with those of `y` of equal keys where the point of one
    /// is in the interval of the other, whose ends `bounds` states.
    #[pyo3(signature = (y, *, bounds = None, point = None, point_y = None, endpoints = None, endpoints_y = None, by = None, by_y = None, how = None, relationship = None, must_match = None, suffix_y = None, memory_limit = None))]
    #[allow(clippy::too_many_arguments)]
    fn join_overlap<'py>(
        &self,
        y: &Bound<'py, Table>,
        bounds: Option<Bound<'py, PyAny>>,
        point: Option<&str>,
        point_y: Option<&str>,
        endpoints: Option<Vec<String>>,
        endpoints_y: Option<Vec<String>>,
        by: Option<Vec<String>>,
        by_y: Option<Vec<String>>,
        how: Option<Bound<'py, PyAny>>,
        relationship: Option<Bound<'py, PyAny>>,
        must_match: Option<Bound<'py, PyAny>>,
        suffix_y: Option<String>,
        memory_limit: Option<Bound<'py, PyAny>>,
    ) -> PyResult<Made<'py>> {
        let (ends, ends_y) = (
            endpoints.as_deref().map(texts),
            endpoints_y.as_deref().map(texts),
        );
        let ordered = Ordered::Overlap(Overlap {
            point,
            point_y,
            endpoints: ends.as_deref(),
            endpoints_y: ends_y.as_deref(),
            bounds: (bounds.as_ref())
                .map(|b| word("bounds", b, Bounds::parse))
                .transpose()?,
        });
        let options = JoinOptions {
            by: &by,
            by_y: &by_y,
            how: &how,
            relationship: &relationship,
            must_match: &must_match,
            suffix_y: &suffix_y,
            memory_limit: &memory_limit,
        };
        self.joined(y, &options, Some(ordered))
    }
}

/// The expressions of the columns `named`, each by its name, with the type that the
/// call states for it.
fn entries<'a>(named: &'a [Named<'_>]) -> PyResult<Vec<(&'a str, Logic, Option<FieldType>)>> {
    let entry = |(name, expr, ty): &'a Named<'_>| {
        let expr = expression(expr, Some(name))?;
        Ok((name.as_str(), expr, column_type(ty)?))
    };
    named.iter().map(entry).collect()
}

/// The entries `read`, as the core takes them.
fn aggregates_of<'a>(read: &'a [(&'a str, Logic, Option<FieldType>)]) -> Vec<Aggregate<'a>> {
    let entry = |(name, expr, ty): &'a (&'a str, Logic, Option<FieldType>)| Aggregate {
        name,
        expr,
        ty: ty.as_ref(),
    };
    read.iter().map(entry).collect()
}

/// The greatest distance `x` of an as-of match: a number, or a `timedelta` in
/// the largest unit that holds it whole, such as 30 days, which a message then
/// writes. The core refuses another object.
pub(crate) fn distance(x: &Bound<'_, PyAny>) -> MaxDistance {
    let Ok(d) = x.cast::<PyDelta>() else {
        let number = x.extract().ok().filter(|_| !x.is_instance_of::<PyBool>());
        return number.map_or_else(|| MaxDistance::Other(received_of(x)), MaxDistance::Number);
    };
    let seconds = i64::from(d.get_days()) * 86_400 + i64::from(d.get_seconds());
    let whole = seconds * 1_000_000 + i64::from(d.get_microseconds());
    let (unit, size) = [
        (DurationUnit::Days, 86_400_000_000),
        (DurationUnit::Hours, 3_600_000_000),
        (DurationUnit::Minutes, 60_000_000),
        (DurationUnit::Seconds, 1_000_000),
    ]
    .into_iter()
    .find(|(_, size)| whole % size == 0)
    .unwrap_or((DurationUnit::Microseconds, 1));
    MaxDistance::Duration {
        value: (whole / size) as f64,
        unit,
    }
}
