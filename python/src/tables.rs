//! A table as Python's object: [`TableValue`], the base of `r8.Table`, and
//! [`TableDeclaration`], what its class declares.
//!
//! A table holds the core's own ([`Table`]), and never changes. A call captures its
//! columns once, and no code of Python runs while the core checks them.

use std::hash::{DefaultHasher, Hash, Hasher};
use std::sync::Arc;

use pyo3::exceptions::{PyAttributeError, PyTypeError};
use pyo3::prelude::*;
use pyo3::pyclass::CompareOp;
use pyo3::sync::PyOnceLock;
use pyo3::types::{PyDict, PyString, PyTuple, PyType};
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::given::GivenContext;
use rtemis_r8::diagnostic::messages::class_statement::{
    ColumnAttribute, Declares, FieldsUnnamed, class_changed,
};
use rtemis_r8::diagnostic::messages::expression::ColumnKeyCompared;
use rtemis_r8::diagnostic::problems::{Context, NoObjects, Site, value_refusal};
use rtemis_r8::identity::Digest;
use rtemis_r8::ir::build::with_missing;
use rtemis_r8::ir::{ColumnDef, FieldType};
use rtemis_r8::layout::LayoutOptions;
use rtemis_r8::layout::declaration::type_text;
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::{PythonSyntax, Segment, pointer, untyped_column};
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::table::owned::{ConvertOptions, OwnedColumn, Table, TableError, TableType};
use rtemis_r8::table::part::cells_type_problem;
use rtemis_r8::text::{Text, notebook_html};
use rtemis_r8::validate::{Change, Options, RuleCache, ValueError, check_argument_access};
use rtemis_r8::value::Cell;

use crate::capture::{Node, Refused, capture_held, table_as_shown};
use crate::categorical::column_object;
use crate::declare::{attributes_of, declined_record, equality, first_bytes, registry};
use crate::given::{Arg, Columns};
use crate::operations::{own_type, unknown_column};
use crate::value::{held_class, invalid, losses, raised, report, undeclared};
use crate::view::without_kind;
use crate::{argument_problem, coded, exception};

/// The declaration of a class of `r8.Table`: the table type, and the keyword by which a
/// call gives each column. Two declarations are equal where the names and the hashes of
/// what they declare are.
#[pyclass(frozen, module = "rtemis.r8._core")]
pub struct TableDeclaration {
    of: TableType,
    /// The type alone, under which each call of the class checks its table, also after a
    /// later statement declares the name otherwise.
    docs: Snapshot,
    /// The attribute of each column in order, `mean_sbp` for the column `mean sbp`.
    attributes: Box<[Py<PyString>]>,
}

impl TableDeclaration {
    pub fn new(of: TableType, attributes: Box<[Py<PyString>]>) -> TableDeclaration {
        TableDeclaration {
            docs: of.snapshot(),
            of,
            attributes,
        }
    }

    /// The name and the hash of the type, by which its class is held.
    pub fn key(&self) -> (QualifiedName, Digest) {
        (self.of.name().clone(), self.of.hash())
    }

    /// The name of the type.
    pub fn type_name(&self) -> &QualifiedName {
        self.of.name()
    }

    /// The type alone, as the class declares it.
    pub fn docs(&self) -> &Snapshot {
        &self.docs
    }

    /// Refuses the class where a later class statement declares its type otherwise.
    pub fn current(&self, py: Python<'_>) -> PyResult<()> {
        let last = registry().snapshot().table_type(self.type_name());
        if last.is_ok_and(|t| t.hash() != self.hash()) {
            let class = self.type_name().name.as_str();
            return Err(declined_record(py, &class_changed(class, &[])));
        }
        Ok(())
    }

    /// The hash of the type.
    pub fn hash(&self) -> Digest {
        self.of.hash()
    }

    fn print(&self) -> Text {
        let def = self.docs.find(self.of.name()).expect("declared");
        type_text(&self.name(), def, &self.docs, &PythonSyntax)
    }

    fn columns(&self) -> &[ColumnDef] {
        &self.of.def().columns
    }
}

#[pymethods]
impl TableDeclaration {
    /// The qualified name, such as `demo::Visits`.
    #[getter]
    fn name(&self) -> String {
        self.of.name().to_string()
    }

    /// The keyword of each column, and whether every table has it.
    #[getter]
    fn required<'py>(&self, py: Python<'py>) -> Vec<(Bound<'py, PyString>, bool)> {
        let columns = self.attributes.iter().zip(self.columns());
        let pair = |(a, c): (&Py<PyString>, &ColumnDef)| (a.bind(py).clone(), c.required);
        columns.map(pair).collect()
    }

    /// The key of each column, by its attribute.
    #[getter]
    fn keys<'py>(&self, py: Python<'py>) -> PyResult<Bound<'py, PyDict>> {
        let keys = PyDict::new(py);
        for (attribute, c) in self.attributes.iter().zip(self.columns()) {
            let label = format!("{}.{}", self.of.name().name, attribute.bind(py));
            let name = PyString::new(py, c.name.as_str()).unbind();
            keys.set_item(attribute, Py::new(py, ColumnKey { label, name })?)?;
        }
        Ok(keys)
    }

    /// The print of the type: its header, its columns, and its rules.
    fn text(&self) -> String {
        self.print().to_string()
    }

    /// The print of the type in HTML.
    fn html(&self) -> String {
        notebook_html(&self.print())
    }

    fn __eq__(&self, other: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        equality(other, |o: &Bound<'_, TableDeclaration>| {
            self.key() == o.get().key()
        })
    }

    fn __hash__(&self) -> u64 {
        first_bytes(&self.of.hash())
    }
}

/// A column as an attribute of its class, `Visits.age`, by which brackets read it from a
/// table: `visits[Visits.age]`.
#[pyclass(frozen, module = "rtemis.r8._core")]
pub struct ColumnKey {
    /// The class and the attribute, `Visits.age`.
    label: String,
    /// The column's name.
    name: Py<PyString>,
}

impl ColumnKey {
    /// The refusal of the key as an operand of an expression.
    pub(crate) fn compared(&self, py: Python<'_>) -> PyErr {
        let (given, column) = (self.label.clone(), self.name.to_string());
        raised::<PyTypeError>(py, &ColumnKeyCompared { given, column })
    }
}

#[pymethods]
impl ColumnKey {
    /// The key itself, as an attribute of the class. A table has no such attribute, and
    /// Python then asks [`TableValue::__getattr__`], which words the refusal.
    fn __get__(
        slf: Py<Self>,
        table: &Bound<'_, PyAny>,
        class: Option<&Bound<'_, PyAny>>,
    ) -> PyResult<Py<Self>> {
        let _ = class;
        match table.is_none() {
            true => Ok(slf),
            false => Err(PyAttributeError::new_err(())),
        }
    }

    fn __repr__(&self) -> &str {
        &self.label
    }

    /// Refuses a comparison, which `col` makes: Python's own `==` would give `False`.
    fn __richcmp__(&self, other: &Bound<'_, PyAny>, _op: CompareOp) -> PyResult<bool> {
        Err(self.compared(other.py()))
    }

    fn __hash__(&self) -> u64 {
        let mut state = DefaultHasher::new();
        self.label.hash(&mut state);
        state.finish()
    }
}

/// `class -> declaration`: that of a class of `r8.Table`; `None` for another object.
pub fn table_declaration_of<'py>(x: &Bound<'py, PyAny>) -> Option<Bound<'py, TableDeclaration>> {
    if !x.is_instance_of::<PyType>() {
        return None;
    }
    let held = x.getattr_opt("__r8_declaration__").ok()??;
    held.cast_into().ok()
}

/// A table of a declared type, the base of `r8.Table`.
///
/// Two tables are equal where their classes declare the same and their columns are
/// equal. A table has no hash.
#[pyclass(frozen, subclass, module = "rtemis.r8._core")]
pub struct TableValue(pub Table);

/// A table that the core has made, as the one argument by which the binding makes its
/// object ([`table_instance()`]).
#[pyclass(frozen, module = "rtemis.r8._core")]
struct MadeTable(Table);

/// The refusal of a table of the type `d` for the problems `errors`.
fn refused_table(py: Python<'_>, d: &TableType, errors: &[ValueError]) -> PyErr {
    let mut context = Context::of(Site::Value, &d.name().to_string());
    context.given = GivenContext::of_missing(errors, true);
    let (code, text) = value_refusal(errors, &context, &NoObjects, &d.snapshot(), &PythonSyntax);
    invalid(py, &code, text, errors)
}

/// The refusal `why` of the cells given for the column `name`.
fn refused_column(py: Python<'_>, code: &'static str, name: &str, why: &Diagnostic) -> PyErr {
    let segments = vec![Segment::Field(name.into())];
    let problem = ValueError {
        code,
        path: pointer(&segments),
        segments,
        message: why.headline.clone(),
        ..ValueError::default()
    };
    invalid(py, code, why.render(&PythonSyntax), &[problem])
}

/// The cells `x`, given for the column `name`.
pub(crate) fn captured(d: &TableType, name: &str, x: &Bound<'_, PyAny>) -> PyResult<Node> {
    capture_held(x).map_err(|r| match r {
        Refused::Python(e) => e,
        Refused::Form(f, mut path) => {
            path.insert(0, Segment::Field(name.into()));
            refused_table(x.py(), d, &[ValueError::of_form(f, path)])
        }
    })
}

/// The number of cells of `n`; `None` for an object that holds none.
fn length(n: &Node) -> Option<usize> {
    match n {
        Node::List(x) => Some(x.len()),
        Node::Array(x) => Some(x.len),
        Node::Held(Cell::Column(x)) => Some(x.len()),
        Node::Held(Cell::List(x)) => Some(x.items().len()),
        _ => None,
    }
}

/// The type of the cells `n` of the column `name` by their own class ([`own_type()`]):
/// logicals where each is `None`. Cells of a class that no column holds are refused, and so
/// is a list without items, which states no type.
fn type_of_cells(py: Python<'_>, d: &TableType, name: &str, n: &Node) -> PyResult<FieldType> {
    if let Some(ty) = own_type(n) {
        return Ok(ty);
    }
    if matches!(n, Node::List(items) if items.is_empty()) {
        return Err(refused_column(
            py,
            "column_type",
            name,
            &untyped_column(name),
        ));
    }
    let Some(f) = without_kind(n) else {
        return Ok(with_missing(FieldType::Logical, true));
    };
    let path = vec![Segment::Field(name.into())];
    Err(refused_table(py, d, &[ValueError::of_form(f, path)]))
}

/// The cells `n` of the column `name`, which the open type `d` does not declare, stored
/// as their own class: logicals where no cell states one; with the changes that lose a
/// part of the cells ([`losses()`]).
fn undeclared_column(
    py: Python<'_>,
    d: &TableType,
    name: &str,
    n: Node,
) -> PyResult<(Node, Vec<Change>)> {
    if matches!(n, Node::Held(Cell::Column(_) | Cell::List(_))) {
        return Ok((n, Vec::new()));
    }
    let rows = length(&n).unwrap_or(0);
    let own = type_of_cells(py, d, name, &n)?;
    let (made, changes) = column_of(py, d, name, &n, own, rows, Options::default())?;
    let made = Cell::column(made).map_or(n, Node::Held);
    Ok((made, losses(changes)))
}

/// The `rows` cells `n` of the column `name` of a table of the type `d`, stored as the
/// type `ty`, or of its elements where `ty` is a `type_vec()`, whose limits the cells then
/// keep, with the changes of storage.
fn column_of(
    py: Python<'_>,
    d: &TableType,
    name: &str,
    n: &Node,
    ty: FieldType,
    rows: usize,
    options: Options,
) -> PyResult<(OwnedColumn, Vec<Change>)> {
    // The cells of a factor are one value of its type.
    let whole = match ty.factor_parts() {
        Some(_) => ty,
        None if matches!(ty, FieldType::Vec { .. }) => ty,
        None => FieldType::Vec {
            element: Box::new(ty),
            min_length: None,
            max_length: None,
            unique: false,
        },
    };
    let (v, cache) = (Arg::new(n), &mut RuleCache::default());
    let found = check_argument_access(v, name, &whole, &d.snapshot(), cache, options);
    if !found.errors.is_empty() {
        return Err(refused_table(py, d, &found.errors));
    }
    let element = match &whole {
        FieldType::Vec { element, .. } => element,
        ty => ty,
    };
    let made = OwnedColumn::from_access(v, element, rows);
    let made = made.map_err(|e| unmade(py, d, e.why(), &e.diagnostic(&PythonSyntax)))?;
    Ok((made, found.changes))
}

/// The cells `x` that a call sets as the column `name` of the table `of`, with the
/// changes of storage: of the type that the column has in the table's type, of the type
/// `stated` by the call, of the type that it has in the table, or of their own class. The
/// changes in the cells are those that `options` admits. A `Vec` gives its cells as they
/// are, which the caller checks, except where `stated` is a `type_vec()`.
pub(crate) fn cells_of(
    of: &Table,
    name: &str,
    x: &Bound<'_, PyAny>,
    stated: Option<&FieldType>,
    options: &ConvertOptions,
) -> PyResult<(OwnedColumn, Vec<Change>)> {
    let (py, d) = (x.py(), of.table_type());
    let n = captured(d, name, x)?;
    let def = d.def().columns.iter().find(|c| c.name.as_str() == name);
    let n = match n {
        Node::Held(Cell::Column(x)) if !matches!(stated, Some(FieldType::Vec { .. })) => {
            return Ok((Arc::unwrap_or_clone(x), Vec::new()));
        }
        n => n,
    };
    let held = || {
        let i = of.names().find(name).first()?;
        let stored = of.metadata().stored_type(i).cloned();
        stored.or_else(|| of.columns()[i].kind().default_type())
    };
    let rows = length(&n).unwrap_or(0);
    let make = |ty| column_of(py, d, name, &n, ty, rows, options.of_check());
    if let Some(ty) = def.map(|c| &c.ty).or(stated) {
        return make(ty.clone());
    }
    let Some(held) = held() else {
        return make(type_of_cells(py, d, name, &n)?);
    };
    make(held.clone()).map_err(|e| {
        // A column of `None` alone, or an array of another kind, takes a new type, which the
        // call states. The problems of a list name its items otherwise.
        let is_logical_without_values = || {
            let i = of.names().find(name).first();
            matches!(i.map(|i| &of.columns()[i]), Some(OwnedColumn::Logical(x))
                if x.cells().iter().all(|&x| x == i32::MIN))
        };
        if !matches!(n, Node::Array(_)) && !is_logical_without_values() {
            return e;
        }
        let other = |own: &FieldType| ColumnKind::of(own) != ColumnKind::of(&held);
        let Some(own) = own_type(&n).filter(other) else {
            return e;
        };
        // The type allows missing values where a cell is missing.
        let plain = own.split_missing().0.clone();
        let own = make(plain.clone()).map_or(own, |_| plain);
        let why = cells_type_problem(name, &held, &own, &PythonSyntax);
        refused_column(py, "column_type_changed", name, &why)
    })
}

/// The refusal of a table or a column that the core does not make.
fn unmade(py: Python<'_>, d: &TableType, why: &TableError, record: &Diagnostic) -> PyErr {
    match why {
        TableError::Invalid(errors) => refused_table(py, d, errors),
        _ => invalid(py, &record.code, record.render(&PythonSyntax), &[]),
    }
}

/// The table of the class of `d` with the columns that the keywords of a call give. A
/// column is given as its attribute, `mean_sbp`, or by its name,
/// `**{"mean sbp": [120.0]}`.
fn made(
    py: Python<'_>,
    d: &TableDeclaration,
    given: Option<&Bound<'_, PyDict>>,
) -> PyResult<Table> {
    let defs = d.columns();
    let mut columns = Vec::new();
    let mut changes = Vec::new();
    for (key, x) in given.into_iter().flatten() {
        let key: String = key.extract()?;
        let attribute = |a: &Py<PyString>| a.bind(py).to_cow().is_ok_and(|a| a == key);
        let at = d.attributes.iter().position(attribute);
        let own = at.or_else(|| defs.iter().position(|c| c.name.as_str() == key));
        let def = own.map(|i| &defs[i]);
        let name = def.map_or(key, |c| c.name.to_string());
        let mut n = captured(&d.of, &name, &x)?;
        if def.is_none() && d.of.def().open {
            let (made, lost) = undeclared_column(py, &d.of, &name, n)?;
            n = made;
            changes.extend(lost);
        }
        columns.push((name, n));
    }
    let rows = columns.iter().find_map(|(_, n)| length(n));
    let call = Columns {
        rows: rows.unwrap_or(0) as u64,
        columns,
    };
    let name = d.of.name();
    let x = Table::from_access(Arg::Table(&call), name, &d.docs, Options::default());
    let (x, notes) = x.map_err(|e| unmade(py, &d.of, e.why(), &e.diagnostic(&PythonSyntax)))?;
    changes.extend(notes.changes);
    report(py, name, changes)?;
    Ok(x)
}

/// The object of the table `x`, of the class that declares its type. A type that no
/// class statement of the session declares, as a file does, takes a class made from its
/// declaration.
pub fn table_instance<'py>(py: Python<'py>, x: Table) -> PyResult<Bound<'py, PyAny>> {
    static MAKES: PyOnceLock<Py<PyAny>> = PyOnceLock::new();
    let of = x.table_type();
    let class = match held_class(py, &(of.name().clone(), of.hash(), 0)) {
        Some(class) => class.into_bound(py).into_any(),
        None => {
            let names = of.def().columns.iter().map(|c| c.name.as_str());
            let declaration = TableDeclaration::new(of.clone(), attributes_of(py, names)?);
            let makes = MAKES.import(py, "rtemis.r8._table", "class_of")?;
            makes.call1((declaration,))?
        }
    };
    class.call1((MadeTable(x),))
}

/// `record -> ColumnNotFoundError`: the refusal of a name that no column has.
pub fn not_found(py: Python<'_>, d: &Diagnostic) -> PyErr {
    static CLASS: PyOnceLock<Py<PyType>> = PyOnceLock::new();
    match CLASS.import(py, "rtemis.r8._errors", "ColumnNotFoundError") {
        Ok(class) => {
            let e = PyErr::from_type(class.clone(), d.render(&PythonSyntax));
            coded(py, e, &d.code)
        }
        Err(failed) => failed,
    }
}

#[pymethods]
impl TableValue {
    /// The table of the class `cls` whose columns the keywords give.
    #[new]
    #[classmethod]
    #[pyo3(signature = (*args, **columns))]
    fn new(
        cls: &Bound<'_, PyType>,
        args: &Bound<'_, PyTuple>,
        columns: Option<&Bound<'_, PyDict>>,
    ) -> PyResult<Self> {
        let py = cls.py();
        let Some(d) = table_declaration_of(cls.as_any()) else {
            return Err(undeclared(py, Declares::Table));
        };
        let d = d.get();
        if let Ok(first) = args.get_item(0) {
            if let Ok(x) = first.cast::<MadeTable>() {
                return Ok(TableValue(x.get().0.clone()));
            }
            let fields = d.attributes.iter().map(|a| a.bind(py).to_string());
            let m = FieldsUnnamed {
                name: d.of.name().name.to_string(),
                fields: fields.collect(),
                of: Declares::Table,
            };
            return Err(raised::<PyTypeError>(py, &m));
        }
        d.current(py)?;
        made(py, d, columns).map(TableValue)
    }

    /// The number of rows.
    #[getter]
    fn rows(&self) -> usize {
        self.0.rows()
    }

    /// The names of the columns, the declared ones first.
    #[getter]
    fn names(&self) -> Vec<&str> {
        self.0.names().iter().collect()
    }

    /// The column `name`, a name or the key of a column ([`ColumnKey`]), as a `Vec`, or as
    /// a `Categorical` or an `Ordinal` for a factor, that shares the cells of the table. Raises
    /// `ColumnNotFoundError` for a name that no column has.
    fn __getitem__<'py>(&self, name: &Bound<'py, PyAny>) -> PyResult<Bound<'py, PyAny>> {
        let (py, x) = (name.py(), &*table_as_shown(&self.0));
        let key = name.cast::<ColumnKey>().ok();
        let name = key.map_or(name, |k| k.get().name.bind(py).as_any());
        if let Some((code, text)) = argument_problem("string", "name", name)? {
            return Err(exception::<PyTypeError>(py, &code, text));
        }
        let name: &str = name.extract()?;
        let Some(i) = x.names().find(name).first() else {
            return Err(not_found(
                py,
                &unknown_column(x.names(), name).record(&PythonSyntax),
            ));
        };
        if let Some(refused) = x.read_refusal(i) {
            let d = Diagnostic::refusal(&refused, &PythonSyntax);
            return Err(exception::<PyTypeError>(
                py,
                &d.code,
                d.render(&PythonSyntax),
            ));
        }
        column_object(py, x.columns()[i].clone())
    }

    /// Refuses `x.age` of a column, which `x["age"]` reads, and any other name as Python
    /// refuses it.
    fn __getattr__(slf: &Bound<'_, Self>, name: &Bound<'_, PyString>) -> PyResult<Py<PyAny>> {
        let (py, text) = (slf.py(), name.to_cow()?);
        let class = slf.get_type();
        let column = table_declaration_of(class.as_any()).and_then(|d| {
            let d = d.get();
            let attribute = |a: &Py<PyString>| a.bind(py).to_cow().is_ok_and(|a| a == text);
            let at = d.attributes.iter().position(attribute)?;
            Some(d.columns()[at].name.to_string())
        });
        let held = || slf.get().0.names().find(&text).first().is_some();
        match column.or_else(|| held().then(|| text.to_string())) {
            Some(name) => Err(raised::<PyAttributeError>(py, &ColumnAttribute { name })),
            // Python's own words, by its own read of the attribute.
            None => {
                let object = py.import("builtins")?.getattr("object")?;
                let read = object.call_method1("__getattribute__", (slf, name))?;
                Ok(read.unbind())
            }
        }
    }

    /// The grid that every host prints, in the width of the terminal, its rows counted
    /// from 0. The cells of a sensitive column are withheld.
    fn __repr__(&self, py: Python<'_>) -> PyResult<String> {
        let size = py.import("shutil")?.call_method0("get_terminal_size")?;
        let options = LayoutOptions::default()
            .width(size.getattr("columns")?.extract()?)
            .syntax(&PythonSyntax);
        Ok(table_as_shown(&self.0).layout(&options).to_string())
    }

    /// The box of `repr()` in 80 characters, which Jupyter shows. The cells of a sensitive
    /// column are withheld.
    fn _repr_html_(&self) -> String {
        let options = LayoutOptions::default().syntax(&PythonSyntax);
        notebook_html(&table_as_shown(&self.0).layout(&options))
    }

    /// Another object is not equal to a table, by Python's own `==`.
    fn __eq__(&self, other: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        equality(other, |o: &Bound<'_, TableValue>| self.0 == o.get().0)
    }

    /// The table itself, which never changes.
    fn __copy__(slf: Py<Self>) -> Py<Self> {
        slf
    }

    /// The table itself, whose cells never change.
    fn __deepcopy__(slf: Py<Self>, memo: &Bound<'_, PyAny>) -> Py<Self> {
        let _ = memo;
        slf
    }
}
