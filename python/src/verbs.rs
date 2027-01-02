//! The methods of `r8.Table` that make a table of another, such as `visits.filter()`:
//! the arguments of a call, the operation of the core, its messages, and its refusals.
//!
//! An argument of another kind than the core declares raises `TypeError`, and one of that
//! kind outside its values `ValueError`. A name that no column has raises
//! `ColumnNotFoundError`, a call whose result passes the limit of memory `MemoryError`,
//! and every other refusal `ValidationError`.

use std::collections::HashSet;
use std::sync::{Arc, Mutex, PoisonError};

use pyo3::exceptions::{PyMemoryError, PyTypeError, PyValueError};
use pyo3::prelude::*;
use pyo3::types::{PyBool, PyDict, PyFloat, PyInt, PyList, PyString, PyTuple, PyType};
use rtemis_r8::Error;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::call::CallExpr;
use rtemis_r8::diagnostic::facts::{Takes, WrongKind};
use rtemis_r8::diagnostic::messages::class_statement::{
    ColumnsNotDict, FunctionNotText, RenamePairs, ReturnTypeMissing, ReturnTypeOfText,
    TablesNotList, VecMapItems, called_for, named,
};
use rtemis_r8::diagnostic::messages::expression::ExpressionMapped;
use rtemis_r8::diagnostic::problems::{Context, NoObjects, Site, value_refusal};
use rtemis_r8::diagnostic::relations::{NamedArgument, arguments_unmatched};
use rtemis_r8::ir::{Closure, FieldPath, FieldType, Logic, Operator, build};
use rtemis_r8::memory::MemoryLimit;
use rtemis_r8::metadata::{ColumnKind, TableMetadata};
use rtemis_r8::problem::{PythonSyntax, Segment, Syntax};
use rtemis_r8::rules::ExprPlace;
use rtemis_r8::rules::each::mapped_rows;
use rtemis_r8::table::correlation::Coefficient;
use rtemis_r8::table::facts::{Fact, MARKED, Statement};
use rtemis_r8::table::join::{
    AsOf, Bounds, How, Join, MustMatch, Ordered, Overlap, Relationship, SearchDirection,
};
use rtemis_r8::table::owned::{
    ArrayValue, Assignment, ColumnNames, ConvertOptions, Notes, OwnedColumn, Settings, Table,
    TableError, Values,
};
use rtemis_r8::table::reshape::pivot::MAX_COLUMNS;
use rtemis_r8::table::reshape::{Aggregate, Columns, Group, Pivot, RowOrder, Unpivot};
use rtemis_r8::validate::ValueError;
use rtemis_r8::value::Cell;

use crate::capture::{Refused, as_registered};
use crate::declare::registry;
use crate::expr::Expr;
use crate::files;
use crate::missing::is_missing;
use crate::operations::{cells, distance, texts};
use crate::table::{Column, Items};
use crate::tables::{TableValue, cells_of, not_found, table_declaration_of, table_instance};
use crate::template::{GivenText, is_expression, no_expression, no_function};
use crate::types::{declared_type, received_of};
use crate::value::{self, invalid, raised};
use crate::{argument_problem, exception};

/// The table and the messages, or the refusal, of an operation of the core.
type Done = Result<(Table, Notes), Error>;

/// `argument -> key`: the key by which the core declares the type of the argument `name`
/// of a verb ([`rtemis_r8::arguments::field_type()`]).
fn key(name: &str) -> &'static str {
    match name {
        "n_threads" => "threads",
        "how" => "how",
        "relationship" => "relationship",
        "must_match" => "must_match",
        "search_direction" => "search_direction",
        "bounds" => "bounds",
        "row_order" => "row_order",
        "coefficient" => "coefficient",
        "drop_missing"
        | "skip_missing"
        | "allow_exact_matches"
        | "reorder_levels"
        | "convert_zones"
        | "descriptor"
        | "header"
        | "missing_if_quoted"
        | "overwrite" => "flag",
        "infer_types" => "infer_types",
        "format" => "table_format",
        "encoding" => "encoding",
        "delimiter" | "time_zone" => "string",
        "column" | "names_from" | "names_to" | "values_to" | "separator" | "suffix_y" => "string",
        "asof" | "asof_y" | "point" | "point_y" => "string",
        "verbosity" | "max_columns" => "count",
        "memory_limit" => "bytes",
        "rule" => "string",
        _ => "strings",
    }
}

/// `x`, given for the argument or the entry `name`, which the type of `key` admits.
fn checked<'a, 'py>(
    name: &str,
    key: &str,
    x: &'a Bound<'py, PyAny>,
) -> PyResult<&'a Bound<'py, PyAny>> {
    let Some((code, text)) = argument_problem(key, name, x)? else {
        return Ok(x);
    };
    let is_kind = match key {
        "flag" => x.is_instance_of::<PyBool>(),
        "threads" | "count" => x.is_instance_of::<PyInt>() && !x.is_instance_of::<PyBool>(),
        "bytes" => {
            (x.is_instance_of::<PyInt>() || x.is_instance_of::<PyFloat>())
                && !x.is_instance_of::<PyBool>()
        }
        "strings" => x.is_instance_of::<PyList>() || x.is_instance_of::<PyTuple>(),
        _ => x.is_instance_of::<PyString>(),
    };
    Err(match is_kind {
        true => exception::<PyValueError>(x.py(), &code, text),
        false => exception::<PyTypeError>(x.py(), &code, text),
    })
}

/// The entry of the column `column` of the argument `argument`, a dictionary, as code:
/// `types["dose"]`.
pub(crate) fn entry_of(argument: &str, column: &str) -> String {
    let path = [
        Segment::Field(argument.to_string()),
        Segment::Key(column.to_string(), None),
    ];
    PythonSyntax.path(&path).trim_matches('`').to_string()
}

/// The names `x`, given for the argument or the entry `name`: one string, or a list of
/// strings.
pub(crate) fn names_of(name: &str, x: &Bound<'_, PyAny>) -> PyResult<Vec<String>> {
    if let Ok(one) = x.cast::<PyString>() {
        return Ok(vec![one.extract()?]);
    }
    let names = checked(name, "strings", x)?.try_iter()?;
    names.map(|x| x?.extract()).collect()
}

/// The calculations `read`, as the core takes them.
fn entries_of(read: &[(String, Logic)]) -> Vec<Aggregate<'_>> {
    let ty = None;
    (read.iter())
        .map(|(name, expr)| Aggregate { name, expr, ty })
        .collect()
}

/// The arguments of a call by name; `None` is an argument left out.
pub(crate) struct Arguments<'a, 'py>(pub &'a Bound<'py, PyDict>);

impl<'py> Arguments<'_, 'py> {
    /// The argument `name` as the call gives it.
    pub(crate) fn given(&self, name: &str) -> PyResult<Bound<'py, PyAny>> {
        let none = || self.0.py().None().into_bound(self.0.py());
        Ok(self.0.get_item(name)?.unwrap_or_else(none))
    }

    /// The argument `name`, which its declared type admits.
    pub(crate) fn checked(&self, name: &str) -> PyResult<Bound<'py, PyAny>> {
        let x = self.given(name)?;
        checked(name, key(name), &x)?;
        Ok(x)
    }

    /// The text of the argument `name`; `None` where the call leaves it out.
    pub(crate) fn text(&self, name: &str) -> PyResult<Option<String>> {
        match self.given(name)?.is_none() {
            true => Ok(None),
            false => self.checked(name)?.extract().map(Some),
        }
    }

    /// The option that the word of the argument `name` names, by `parse`.
    fn word<T>(&self, name: &str, parse: fn(&str) -> Option<T>) -> PyResult<T> {
        let word: String = self.checked(name)?.extract()?;
        Ok(parse(&word).expect("declared"))
    }

    /// The names of the argument `name`: one string, or a list of strings.
    fn names(&self, name: &str) -> PyResult<Vec<String>> {
        names_of(name, &self.given(name)?)
    }

    /// The names of the argument `name`; `None` where the call leaves it out.
    pub(crate) fn names_given(&self, name: &str) -> PyResult<Option<Vec<String>>> {
        match self.given(name)?.is_none() {
            true => Ok(None),
            false => self.names(name).map(Some),
        }
    }

    /// The names of the argument `name`; none where the call leaves it out.
    fn names_or_none(&self, name: &str) -> PyResult<Vec<String>> {
        Ok(self.names_given(name)?.unwrap_or_default())
    }

    /// The calculations of the argument `aggregates`, each by the name of its column.
    fn aggregates(&self, example: &str) -> PyResult<Vec<(String, Logic)>> {
        let entry = |(name, x): (String, Bound<'_, PyAny>)| {
            let text = text_given(&name, &x)?;
            let expr = expression(x.py(), &name, text, ExprPlace::Calculation)?;
            Ok((name, expr))
        };
        let entries = self.entries("aggregates", example)?;
        entries.into_iter().map(entry).collect()
    }

    /// The entries of the argument `name`, a dictionary by the names of columns; none
    /// where the call leaves it out. `example` is a call that works.
    fn entries(&self, name: &str, example: &str) -> PyResult<Vec<(String, Bound<'py, PyAny>)>> {
        let refused = |x: &Bound<'py, PyAny>, key: bool| {
            let given = x.get_type().name().map(|n| n.to_string());
            let m = ColumnsNotDict {
                argument: name.to_string(),
                given: given.unwrap_or_default(),
                key,
                example: example.to_string(),
            };
            raised::<PyTypeError>(x.py(), &m)
        };
        let x = self.given(name)?;
        let entries = x.cast::<PyDict>().map_err(|_| refused(&x, false))?;
        let entry = |(k, v): (Bound<'py, PyAny>, _)| match k.cast::<PyString>() {
            Ok(name) => Ok((name.extract()?, v)),
            Err(_) => Err(refused(&k, true)),
        };
        entries.iter().map(entry).collect()
    }

    /// `(argument, read) -> entries`: the entries of the argument `name`, a dictionary by
    /// column, each as `read` gives it; none where the call leaves it out.
    pub(crate) fn by_column<T>(
        &self,
        name: &str,
        example: &str,
        read: impl Fn(&str, &Bound<'py, PyAny>) -> PyResult<T>,
    ) -> PyResult<Vec<(String, T)>> {
        if self.given(name)?.is_none() {
            return Ok(Vec::new());
        }
        let entries = self.entries(name, example)?.into_iter();
        let entries = entries.map(|(column, x)| read(&column, &x).map(|x| (column, x)));
        entries.collect()
    }

    /// The facts that `unit`, `description`, `of`, `sensitive`, and `unique` state of
    /// columns, in that order: a text, which `None` removes, and a mark, which `False`
    /// removes.
    fn facts(&self) -> PyResult<Vec<Statement>> {
        let texts = [
            (Fact::Unit, r#"x.set(unit={"dose": "mg"})"#),
            (
                Fact::Description,
                r#"x.set(description={"dose": "Daily dose"})"#,
            ),
            (Fact::Of, r#"x.set(of={"dose_text": "dose"})"#),
        ];
        let mut out = Vec::new();
        for (fact, example) in texts {
            let text = |column: &str, x: &Bound<'py, PyAny>| match x.is_none() {
                true => Ok(None),
                false => checked(&entry_of(fact.name(), column), "string", x)?
                    .extract()
                    .map(Some),
            };
            let stated = self.by_column(fact.name(), example, text)?;
            out.extend((stated.into_iter()).map(|(column, text)| Statement { column, fact, text }));
        }
        for (fact, example) in [
            (Fact::Sensitive, r#"x.set(sensitive={"dose": True})"#),
            (Fact::Unique, r#"x.set(unique={"id": True})"#),
        ] {
            let mark = |column: &str, x: &Bound<'py, PyAny>| {
                checked(&entry_of(fact.name(), column), "flag", x)?.extract()
            };
            let marks: Vec<(String, bool)> = self.by_column(fact.name(), example, mark)?;
            out.extend((marks.into_iter()).map(|(column, on)| Statement {
                column,
                fact,
                text: on.then(|| MARKED.to_string()),
            }));
        }
        Ok(out)
    }

    /// What the call may change in the cells beside their storage.
    fn options(&self) -> PyResult<ConvertOptions> {
        Ok(ConvertOptions::default()
            .with_reorder_levels(self.checked("reorder_levels")?.extract()?)
            .with_convert_zones(self.checked("convert_zones")?.extract()?))
    }

    /// The settings of the call.
    pub(crate) fn settings(&self) -> PyResult<Settings> {
        let mut settings = Settings::default();
        if !self.given("n_threads")?.is_none() {
            settings = settings.with_threads(self.checked("n_threads")?.extract()?);
        }
        if !self.given("memory_limit")?.is_none() {
            let bytes = self.checked("memory_limit")?.extract()?;
            settings =
                settings.with_memory_limit(MemoryLimit::of_number(bytes).unwrap_or_default());
        }
        // A call that prints nothing, such as `require_nonmissing()`, has no `verbosity`.
        if self.0.contains("verbosity")? {
            settings = settings.with_verbosity(self.checked("verbosity")?.extract()?);
        }
        Ok(settings)
    }
}

/// The text `x`, given for `name`: a template string or an `Expr`.
pub(crate) fn text_given(name: &str, x: &Bound<'_, PyAny>) -> PyResult<GivenText> {
    match no_expression(name, x)? {
        Some(m) => Err(raised::<PyTypeError>(x.py(), &*m)),
        None => GivenText::of(x),
    }
}

/// The expression of the text `text`, given for `name`, the argument or the column that it
/// computes.
pub(crate) fn expression(
    py: Python<'_>,
    name: &str,
    text: GivenText,
    place: ExprPlace,
) -> PyResult<Logic> {
    text.expression(py, name, place, |py, d| refusal(py, d, &[]))
}

/// The name of the function `f` of Python, `""` for an object without one.
fn name_of(f: &Bound<'_, PyAny>) -> String {
    let name = f.getattr("__name__").and_then(|n| n.extract());
    name.unwrap_or_default()
}

/// The refusal of the function `f` of Python where `map()` takes a text, with the text or
/// the expression to write.
fn not_text(f: &Bound<'_, PyAny>) -> FunctionNotText {
    let module = |of: &Bound<'_, PyAny>| {
        let module = of.getattr("__module__");
        module.and_then(|m| m.extract::<String>())
    };
    let module = module(f).or_else(|_| module(f.get_type().as_any()));
    let module = module.unwrap_or_default();
    // A class is none: `range` gives positions, and r8's the smallest and the largest.
    let is_library = !f.is_instance_of::<PyType>()
        && ["builtins", "math", "statistics", "numpy"].contains(&&*module);
    FunctionNotText::of(name_of(f), is_library)
}

/// The function that the text `f` gives `map()`, read as `place` reads it.
fn function(f: &Bound<'_, PyAny>, place: ExprPlace) -> PyResult<Closure> {
    let py = f.py();
    let is_vec = place == ExprPlace::Arrays;
    if let Ok(e) = f.cast::<Expr>() {
        let given = e.get().text();
        return Err(raised::<PyTypeError>(
            py,
            &ExpressionMapped { given, is_vec },
        ));
    }
    if let Some(m) = no_function("f", f, is_vec)? {
        return Err(raised::<PyTypeError>(py, &m));
    }
    GivenText::of(f)?.function(py, "f", place, |py, d| refusal(py, d, &[]))
}

/// The map of the function `f` of Python over the columns of the table `x`, whose value
/// is `held`: `f` is called once for each column, in their order, with its `Vec`, and
/// returns a value of the type `returns`, or for a `type_vec()` the values of one, as many
/// for each column. The result is a raven, as that of a text is.
///
/// No column is given to `f` where one is sensitive, since what `f` returns has no mark.
/// An exception of `f`, and the refusal of a value that it returns, take a note of the
/// column.
fn map_function(
    held: &Bound<'_, PyAny>,
    x: &Table,
    f: &Bound<'_, PyAny>,
    returns: &Bound<'_, PyAny>,
    settings: &Settings,
) -> PyResult<Done> {
    let py = f.py();
    let ty = declared_type(returns);
    // The cells of a factor are one value of its type.
    let is_vector =
        |t: &FieldType| matches!(t, FieldType::Vec { .. }) || t.factor_parts().is_some();
    let is_several = ty.as_ref().is_some_and(is_vector);
    let ty = ty.map(|ty| match is_several {
        true => ty,
        false => FieldType::Vec {
            element: Box::new(ty),
            min_length: None,
            max_length: None,
            unique: false,
        },
    });
    let ty = ty.filter(|t| match t {
        FieldType::Vec { element, .. } => ColumnKind::of(element).is_some(),
        _ => true,
    });
    let ty = ty.ok_or_else(|| wrong("return_type", Takes::ColumnType, returns))?;
    if let Some((hidden, _)) = x.sensitive_columns().first() {
        // The refusal of reading the column.
        held.get_item(hidden)?;
    }
    let raven = |rows| {
        let none = ColumnNames::from_iter([""; 0]);
        let facts = Arc::new(TableMetadata::empty(0));
        Table::new(rows, Arc::new(none), Vec::new(), facts)
    };
    let (name, none) = (name_of(f), raven(0).map_err(|e| failed(py, &e))?);
    let (mut columns, mut changed) = (Vec::new(), Vec::new());
    for column in x.names().iter() {
        let given = held.get_item(column)?;
        let cells = || {
            let made = f.call1((given,))?;
            let made = match is_several {
                true => made,
                false => PyList::new(py, [made])?.into_any(),
            };
            cells_of(&none, column, &made, Some(&ty), &ConvertOptions::default())
        };
        let (cells, changes) = cells().inspect_err(|e| {
            let note = called_for(&name, column, &PythonSyntax);
            // An exception that takes no note is raised without it.
            let _ = e.value(py).call_method1("add_note", (note,));
        })?;
        changed.extend(changes);
        columns.push((column, cells));
    }
    let lengths = columns.iter().map(|(name, c)| (*name, c.len() as u64));
    let rows = mapped_rows(named(&name), lengths)
        .map_err(|r| refusal(py, &Diagnostic::refusal(&*r, &PythonSyntax), &[]))?;
    let made = raven(rows as usize).map_err(|e| failed(py, &e))?;
    let columns: Vec<_> = (columns.iter())
        .map(|(column, cells)| Assignment {
            column,
            values: Values::Cells(cells),
            ty: None,
        })
        .collect();
    let options = &ConvertOptions::default();
    let done = py.detach(|| made.assign_with_options(&columns, &[], &[], options, settings));
    Ok(done.map(|(made, mut notes)| {
        notes.changes.splice(..0, changed);
        (made, notes)
    }))
}

/// `argument -> verbosity`: the argument `verbosity` of a call, 1 where it is left out.
pub fn verbosity_of(x: Option<&Bound<'_, PyAny>>) -> PyResult<u32> {
    x.map_or(Ok(1), |n| checked("verbosity", "count", n)?.extract())
}

/// The value of the function `f`, a text, for each item of `x`.
pub fn map_items(
    x: &Column,
    f: &Bound<'_, PyAny>,
    verbosity: Option<&Bound<'_, PyAny>>,
) -> PyResult<Column> {
    let py = f.py();
    let verbosity = verbosity_of(verbosity)?;
    if f.is_callable() && !f.is_instance_of::<Expr>() {
        return Err(raised::<PyTypeError>(py, &not_text(f)));
    }
    let f = function(f, ExprPlace::Arrays)?;
    let Items::Column(items) = &x.items else {
        return Err(raised::<PyTypeError>(py, &VecMapItems {}));
    };
    let of = FieldPath::new(&["x"]).map_or(Logic::Null, Logic::Path);
    let e = build::call(Operator::Map, vec![of, Logic::Closure(Box::new(f))]);
    let items = ArrayValue::array(items.clone());
    let made = py.detach(|| ArrayValue::calculate(&e, &[("x", &items)], &Settings::default()));
    let (made, notes) = made.map_err(|e| failed(py, &e))?;
    if verbosity > 0 {
        tell(py, &notes.diagnostics(&PythonSyntax))?;
    }
    Ok(Column {
        items: Items::Column(made.cells().clone()),
        none: x.none,
    })
}

/// `(record, problems) -> ValidationError`.
fn refusal(py: Python<'_>, d: &Diagnostic, errors: &[ValueError]) -> PyErr {
    invalid(py, &d.code, d.render(&PythonSyntax), errors)
}

/// The exception of the refusal `e` of the core.
pub(crate) fn failed(py: Python<'_>, e: &Error) -> PyErr {
    let d = e.diagnostic(&PythonSyntax);
    match e.why() {
        _ if e.is_unknown_column() => not_found(py, &d),
        _ if e.is_out_of_memory() => {
            exception::<PyMemoryError>(py, &d.code, d.render(&PythonSyntax))
        }
        TableError::Invalid(errors) => refusal(py, &d, errors),
        _ => refusal(py, &d, &[]),
    }
}

/// The refusal of `x`, given for the argument `argument`, which takes `takes`.
pub(crate) fn wrong(argument: &str, takes: Takes, x: &Bound<'_, PyAny>) -> PyErr {
    let refused = WrongKind {
        argument: argument.to_string(),
        takes,
        received: received_of(x),
    };
    let d = refused.record(&PythonSyntax);
    exception::<PyTypeError>(x.py(), &d.code, d.render(&PythonSyntax))
}

/// The table `x`, given for the argument `argument`, as [`registered()`] gives it.
pub(crate) fn table_of(argument: &str, x: &Bound<'_, PyAny>) -> PyResult<Table> {
    let held = x.cast::<TableValue>();
    let held = held.map_err(|_| wrong(argument, Takes::Table, x))?;
    registered(x.py(), &held.get().0)
}

/// The table `x` under the registered declaration of its type, whose marks of sensitive
/// columns the result then has. A table made under a declaration that differs in what a
/// table holds is refused.
fn registered(py: Python<'_>, x: &Table) -> PyResult<Table> {
    let name = x.type_name().to_string();
    match as_registered(Cell::Table(Arc::new(x.clone()))) {
        Ok(Cell::Table(x)) => Ok(Arc::unwrap_or_clone(x)),
        Ok(_) => unreachable!(),
        Err(Refused::Python(e)) => Err(e),
        Err(Refused::Form(f, path)) => {
            let errors = [ValueError::of_form(f, path)];
            let (context, docs) = (Context::of(Site::Value, &name), registry().snapshot());
            let (code, text) = value_refusal(&errors, &context, &NoObjects, &*docs, &PythonSyntax);
            Err(invalid(py, &code, text, &errors))
        }
    }
}

/// Gives the messages of a call over `x` to the logger, or prints them.
fn say(py: Python<'_>, x: &Table, mut notes: Notes) -> PyResult<()> {
    value::report(py, x.type_name(), std::mem::take(&mut notes.changes))?;
    tell(py, &notes.diagnostics(&PythonSyntax))
}

/// Gives `records` to the logger, or prints each text once in a run.
pub(crate) fn tell(py: Python<'_>, records: &[Diagnostic]) -> PyResult<()> {
    static PRINTED: Mutex<Option<(i64, HashSet<String>)>> = Mutex::new(None);
    if records.is_empty() {
        return Ok(());
    }
    let messages = py.import("rtemis.r8._messages")?;
    let run: Option<i64> = messages.call_method0("run_that_prints")?.extract()?;
    for d in records {
        if let Some(run) = run {
            let mut held = PRINTED.lock().unwrap_or_else(PoisonError::into_inner);
            let held = match &mut *held {
                Some(held) if held.0 == run => held,
                held => held.insert((run, HashSet::new())),
            };
            if !held.1.insert(d.render(&PythonSyntax)) {
                continue;
            }
        }
        files::report(py, d)?;
    }
    Ok(())
}

/// The call of `join()`, `join_asof()`, or `join_overlap()`, as `verb` names it.
fn join(verb: &str, x: &Table, a: &Arguments<'_, '_>, settings: &Settings) -> PyResult<Done> {
    let (py, y) = (a.0.py(), a.given("y")?);
    let y = &table_of("y", &y)?;
    let (by, by_y) = (a.names_given("by")?, a.names_given("by_y")?);
    let suffix_y = a.text("suffix_y")?;
    let how = a.word("how", How::parse)?;
    let relationship = a.word("relationship", Relationship::parse)?;
    let must_match = a.word("must_match", MustMatch::parse)?;
    let (asof, asof_y) = match verb {
        "join_asof" => (a.checked("asof")?.extract()?, a.text("asof_y")?),
        _ => (String::new(), None),
    };
    let most = Some(a.given("max_distance")?).filter(|d| !d.is_none());
    let most = most.as_ref().map(distance);
    let (point, point_y) = (a.text("point")?, a.text("point_y")?);
    let (ends, ends_y) = (a.names_given("endpoints")?, a.names_given("endpoints_y")?);
    let (ends, ends_y) = (ends.as_deref().map(texts), ends_y.as_deref().map(texts));
    let ordered = match verb {
        "join_asof" => Some(Ordered::AsOf(AsOf {
            asof: &asof,
            asof_y: asof_y.as_deref(),
            search_direction: a.word("search_direction", SearchDirection::parse)?,
            allow_exact_matches: a.checked("allow_exact_matches")?.extract()?,
            max_distance: most.as_ref(),
        })),
        "join_overlap" => Some(Ordered::Overlap(Overlap {
            point: point.as_deref(),
            point_y: point_y.as_deref(),
            endpoints: ends.as_deref(),
            endpoints_y: ends_y.as_deref(),
            bounds: Some(a.word("bounds", Bounds::parse)?),
        })),
        _ => None,
    };
    let (by, by_y) = (by.as_deref().map(texts), by_y.as_deref().map(texts));
    Ok(py.detach(|| {
        let mut call = Join::default();
        call.by = by.as_deref();
        call.by_y = by_y.as_deref();
        call.how = how;
        call.relationship = relationship;
        call.must_match = must_match;
        call.suffix_y = suffix_y.as_deref();
        call.ordered = ordered;
        x.join(y, &call, settings)
    }))
}

/// The call of `pivot()`.
fn pivot(x: &Table, a: &Arguments<'_, '_>, settings: &Settings) -> PyResult<Done> {
    let py = a.0.py();
    let names_from: String = a.checked("names_from")?.extract()?;
    let read = match a.given("aggregates")?.is_none() {
        true => None,
        false => Some(a.aggregates(r#"x.pivot("test", aggregates={"n": r8.n()})"#)?),
    };
    let (values_from, by) = (a.names_given("values_from")?, a.names_given("by")?);
    let separator: String = a.checked("separator")?.extract()?;
    let max_columns = match a.given("max_columns")?.is_none() {
        true => MAX_COLUMNS,
        false => a.checked("max_columns")?.extract()?,
    };
    let fill = a.given("fill")?;
    // The missing value alone states no kind of a column, and fits each.
    let missing = is_missing(&fill)?.then(|| build::with_missing(FieldType::Logical, true));
    let fill = match fill.is_none() {
        true => None,
        // A list keeps its number of values, which the core refuses beyond one.
        false if fill.is_instance_of::<PyList>() => Some(fill),
        false => Some(PyList::new(py, [fill])?.into_any()),
    };
    let fill = fill.map(|f| {
        cells(&f, "fill", missing.as_ref(), |py, c, t| {
            exception::<PyTypeError>(py, c, t)
        })
    });
    let fill = fill.transpose()?;
    Ok(py.detach(|| {
        let entries = read.as_deref().map(entries_of);
        let (values_from, by) = (values_from.as_deref().map(texts), by.as_deref().map(texts));
        let call = Pivot {
            names_from: &names_from,
            values_from: values_from.as_deref(),
            aggregates: entries.as_deref(),
            by: by.as_deref(),
            separator: &separator,
            max_columns,
            memory_limit: settings.memory_limit,
            threads: settings.threads,
        };
        x.pivot(&call, fill.as_ref(), settings)
    }))
}

/// The call of `unpivot()`, whose `columns` are names, or a dictionary of the value
/// columns, each with the names of the columns that it stacks.
fn unpivot(x: &Table, a: &Arguments<'_, '_>, settings: &Settings) -> PyResult<Done> {
    let (names_to, values_to) = (
        a.checked("names_to")?.extract::<String>()?,
        a.text("values_to")?,
    );
    let labels = a.names_given("labels")?;
    let drop_missing = a.checked("drop_missing")?.extract()?;
    let row_order = a.word("row_order", RowOrder::from_name)?;
    let (mut one, mut groups) = (Vec::new(), None);
    if a.given("columns")?.is_instance_of::<PyDict>() {
        let entry = |(name, x): (String, Bound<'_, PyAny>)| Ok((names_of(&name, &x)?, name));
        let entries = a.entries("columns", r#"x.unpivot({"sbp": ["sbp_1", "sbp_2"]})"#)?;
        groups = Some(
            entries
                .into_iter()
                .map(entry)
                .collect::<PyResult<Vec<_>>>()?,
        );
    } else {
        one = a.names("columns")?;
    }
    Ok(a.0.py().detach(|| {
        let (one, labels) = (texts(&one), labels.as_deref().map(texts));
        let stacked: Option<Vec<_>> = (groups.as_ref()).map(|g| {
            g.iter()
                .map(|(columns, name)| (name, texts(columns)))
                .collect()
        });
        let stacked: Option<Vec<_>> = (stacked.as_ref()).map(|g| {
            g.iter()
                .map(|(name, columns)| Group { name, columns })
                .collect()
        });
        let call = Unpivot {
            columns: match &stacked {
                Some(groups) => Columns::Groups(groups),
                None => Columns::One(&one),
            },
            names_to: &names_to,
            values_to: values_to.as_deref(),
            labels: labels.as_deref(),
            drop_missing,
            row_order,
            memory_limit: settings.memory_limit,
            threads: settings.threads,
        };
        x.unpivot(&call, settings)
    }))
}

/// The value `x` of an argument as a call writes it: a text, a number, a logical value,
/// `None`, or a list of texts. A column has the values of a table and is none of them.
fn literal(x: &Bound<'_, PyAny>) -> Option<CallExpr> {
    if x.is_none() {
        Some(CallExpr::Nothing)
    } else if x.is_instance_of::<PyBool>() {
        x.extract().ok().map(CallExpr::Logical)
    } else if x.is_instance_of::<PyInt>() {
        x.extract().ok().map(CallExpr::Integer)
    } else if x.is_instance_of::<PyFloat>() {
        x.extract().ok().map(CallExpr::Double)
    } else if x.is_instance_of::<PyString>() {
        x.extract().ok().map(CallExpr::Text)
    } else {
        let texts: Vec<String> = x.cast::<PyList>().ok()?.extract().ok()?;
        Some(CallExpr::Vector(
            texts.into_iter().map(CallExpr::Text).collect(),
        ))
    }
}

/// `(function, parameters, keyword, named) -> TypeError`: the refusal of a call of
/// `function` whose arguments `named` have names that it does not take. `parameters` are
/// its parameters by position or by name, and `keyword` those by name alone.
#[pyfunction]
pub fn refuse_arguments(
    py: Python<'_>,
    function: &str,
    parameters: Vec<String>,
    keyword: Vec<String>,
    named: Vec<(String, Bound<'_, PyAny>)>,
) -> PyResult<()> {
    let named = named.into_iter().map(|(name, x)| {
        Ok(NamedArgument {
            name,
            value: literal(&x),
            class: x.get_type().name()?.to_string(),
        })
    });
    let named = named.collect::<PyResult<Vec<_>>>()?;
    let relation = arguments_unmatched(function, parameters, keyword, named, &PythonSyntax);
    let d = Diagnostic::refusal(&relation, &PythonSyntax);
    Err(exception::<PyTypeError>(
        py,
        &d.code,
        d.render(&PythonSyntax),
    ))
}

/// The table that the method `verb` of the table `x` makes with the arguments
/// `arguments`, of the class that declares its type. The core works without the lock of
/// the interpreter.
#[pyfunction]
#[pyo3(signature = (x, verb, /, **arguments))]
pub fn table_verb<'py>(
    x: &Bound<'py, PyAny>,
    verb: &str,
    arguments: Option<&Bound<'py, PyDict>>,
) -> PyResult<Bound<'py, PyAny>> {
    let (py, a) = (x.py(), Arguments(arguments.expect("the arguments")));
    let (held, x) = (x, &table_of("x", x)?);
    let settings = &a.settings()?;
    let run = |f: &(dyn Fn() -> Done + Sync)| py.detach(f);
    let done = match verb {
        "filter" => {
            let text = text_given("rule", &a.given("rule")?)?;
            // The refusal of a row where the condition is missing quotes a `str`, and writes
            // the expression of a template string, which holds its values.
            let written = text.plain();
            let rule = expression(py, "rule", text, ExprPlace::Filter)?;
            run(&|| x.filter(&rule, settings)).map_err(|e| e.map_undecided(|e| e.written = written))
        }
        "select" => {
            let columns = a.names("columns")?;
            run(&|| x.select(&texts(&columns), settings))
        }
        "drop" => {
            let columns = a.names("columns")?;
            run(&|| x.drop(&texts(&columns), settings))
        }
        "set" => {
            enum Given {
                Cells(OwnedColumn),
                Held,
                Expr(Logic),
            }
            let column_type = |column: &str, x: &Bound<'py, PyAny>| {
                let ty = declared_type(x).filter(|t| ColumnKind::of(t).is_some());
                ty.ok_or_else(|| wrong(&entry_of("types", column), Takes::ColumnType, x))
            };
            let (options, facts) = (a.options()?, a.facts()?);
            let mut types = a.by_column(
                "types",
                r#"x.set(types={"dose": r8.type_double()})"#,
                column_type,
            )?;
            let (mut columns, mut changed) = (Vec::new(), Vec::new());
            let given = |_: &str, x: &Bound<'py, PyAny>| Ok(x.clone());
            for (name, value) in
                a.by_column("values", r#"x.set({"ratio": col.a / col.b})"#, given)?
            {
                let at = types.iter().position(|(column, _)| *column == name);
                let ty = at.map(|i| types.remove(i).1);
                // A list or an array holds the cells of the column.
                let is_one = value.is_instance_of::<PyString>() || value.is_instance_of::<PyBool>();
                let given = if is_one || is_expression(&value)? {
                    let text = text_given(&name, &value)?;
                    Given::Expr(expression(py, &name, text, ExprPlace::Calculation)?)
                } else {
                    let (cells, changes) = cells_of(x, &name, &value, ty.as_ref(), &options)?;
                    changed.extend(changes);
                    Given::Cells(cells)
                };
                columns.push((name, given, ty));
            }
            // A type of a column that `values` does not give converts the table's.
            let held = types.into_iter();
            columns.extend(held.map(|(name, ty)| (name, Given::Held, Some(ty))));
            let by = a.names_or_none("by")?;
            let columns: Vec<_> = (columns.iter())
                .map(|(column, given, ty)| Assignment {
                    column,
                    values: match given {
                        Given::Held => Values::Held,
                        Given::Cells(c) => Values::Cells(c),
                        Given::Expr(e) => Values::Expr(e),
                    },
                    ty: ty.as_ref(),
                })
                .collect();
            run(&|| x.assign_with_options(&columns, &facts, &texts(&by), &options, settings)).map(
                |(made, mut notes)| {
                    notes.changes.splice(..0, changed);
                    (made, notes)
                },
            )
        }
        "summarize" => {
            let read = a.aggregates(r#"x.summarize({"n": r8.n()})"#)?;
            let by = a.names_or_none("by")?;
            run(&|| x.summarize(&entries_of(&read), &texts(&by), settings))
        }
        "map" => {
            let (f, returns) = (a.given("f")?, a.given("return_type")?);
            if f.is_callable() && !f.is_instance_of::<Expr>() {
                if !returns.is_none() {
                    let done = map_function(held, x, &f, &returns, settings)?;
                    return finished(py, x, done, settings);
                }
                let refused = not_text(&f);
                return Err(match refused.known {
                    true => raised::<PyTypeError>(py, &refused),
                    false => raised::<PyTypeError>(py, &ReturnTypeMissing { name: refused.name }),
                });
            }
            if !returns.is_none() {
                return Err(raised::<PyTypeError>(py, &ReturnTypeOfText {}));
            }
            let f = function(&f, ExprPlace::Calculation)?;
            run(&|| x.map_columns(&f, settings))
        }
        "join" | "join_asof" | "join_overlap" => join(verb, x, &a, settings)?,
        "convert" => {
            let ty = a.given("type")?;
            let d =
                table_declaration_of(&ty).ok_or_else(|| wrong("type", Takes::TableType, &ty))?;
            d.get().current(py)?;
            let options = a.options()?;
            let to = registry().snapshot().table_type(d.get().type_name());
            let to = to.map_err(|e| failed(py, &e))?;
            run(&|| x.convert(&to, &options, settings))
        }
        "pivot" => pivot(x, &a, settings)?,
        "unpivot" => unpivot(x, &a, settings)?,
        "sort" => {
            let (by, descending) = (a.names("by")?, a.names_or_none("descending")?);
            run(&|| x.sort(&texts(&by), &texts(&descending), settings))
        }
        "deduplicate" => {
            let by = a.names_given("by")?;
            run(&|| x.deduplicate(by.as_deref().map(texts).as_deref(), settings))
        }
        "pairwise_cor" => {
            let columns = a.names("columns")?;
            let coefficient = a.word("coefficient", |w| Coefficient::parse(w).ok())?;
            let skip_missing = a.checked("skip_missing")?.extract()?;
            run(&|| x.pairwise_cor(&texts(&columns), coefficient, skip_missing, settings))
        }
        "rename" => {
            if let Ok(pairs) = a.given("from")?.cast::<PyDict>() {
                let pair = pairs.items().get_item(0).and_then(|p| p.extract());
                let (from, to) = pair.unwrap_or_else(|_| ("a".into(), "b".into()));
                return Err(raised::<PyTypeError>(py, &RenamePairs { from, to }));
            }
            let (from, to) = (a.names("from")?, a.names("to")?);
            run(&|| x.rename(&texts(&from), &texts(&to), settings))
        }
        "set_levels" => {
            let (column, levels) = (
                a.checked("column")?.extract::<String>()?,
                a.names_given("levels")?,
            );
            run(&|| x.set_levels(&column, levels.as_deref().map(texts).as_deref(), settings))
        }
        "nan_to_missing" => {
            let columns = a.names_given("columns")?;
            run(&|| x.nan_to_missing(columns.as_deref().map(texts).as_deref(), settings))
        }
        "omit_missing" => {
            let columns = a.names_given("columns")?;
            run(&|| x.omit_missing(columns.as_deref().map(texts).as_deref(), settings))
        }
        "require_nonmissing" => {
            let columns = a.names_given("columns")?;
            run(&|| x.require_nonmissing(columns.as_deref().map(texts).as_deref(), settings))
        }
        "rename_levels" => {
            let (column, from, to) = (
                a.checked("column")?.extract::<String>()?,
                a.names("from")?,
                a.names("to")?,
            );
            run(&|| x.rename_levels(&column, &texts(&from), &texts(&to), settings))
        }
        _ => unreachable!("the method `{verb}`"),
    };
    finished(py, x, done, settings)
}

/// The table that the core made of `x`, after its messages, or the exception of its
/// refusal.
fn finished<'py>(
    py: Python<'py>,
    x: &Table,
    done: Done,
    settings: &Settings,
) -> PyResult<Bound<'py, PyAny>> {
    let (made, notes) = done.map_err(|e| failed(py, &e))?;
    if settings.verbosity > 0 {
        say(py, x, notes)?;
    }
    table_instance(py, made)
}

/// The rows of `tables`, a list, one table after another.
#[pyfunction]
#[pyo3(signature = (tables, /, **arguments))]
pub fn bind_tables<'py>(
    tables: &Bound<'py, PyAny>,
    arguments: Option<&Bound<'py, PyDict>>,
) -> PyResult<Bound<'py, PyAny>> {
    let py = tables.py();
    let refused = |x: &Bound<'py, PyAny>, item: bool| {
        let given = x.get_type().name().map(|n| n.to_string());
        let given = given.unwrap_or_default();
        raised::<PyTypeError>(py, &TablesNotList { given, item })
    };
    if !tables.is_instance_of::<PyList>() && !tables.is_instance_of::<PyTuple>() {
        return Err(refused(tables, false));
    }
    let item = |x: PyResult<Bound<'py, PyAny>>| {
        let x = x?;
        let held = x.cast::<TableValue>().map_err(|_| refused(&x, true))?;
        registered(py, &held.get().0)
    };
    let held: Vec<Table> = tables.try_iter()?.map(item).collect::<PyResult<_>>()?;
    let settings = &Arguments(arguments.expect("the arguments")).settings()?;
    let all: Vec<&Table> = held.iter().collect();
    let done = py.detach(|| Table::bind(&all, settings));
    match held.first() {
        Some(first) => finished(py, first, done, settings),
        None => Err(done.map_or_else(|e| failed(py, &e), |_| unreachable!())),
    }
}
