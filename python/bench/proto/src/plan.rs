//! A struct type compiled once: its declaration, the interned names of its
//! fields, its defaults as cells, and its compiled rules and patterns, which
//! every call on a value of the type reads.

use std::cell::RefCell;

use pyo3::IntoPyObjectExt;
use pyo3::create_exception;
use pyo3::exceptions::{PyAttributeError, PyTypeError, PyValueError};
use pyo3::prelude::*;
use pyo3::types::{PyList, PyString};
use rtemis_r8::canonical::declaration_hash;
use rtemis_r8::hash::{HashOptions, content_hash};
use rtemis_r8::ir::{FieldDef, IrDocument, TypeDef, check_document};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::{CompiledRule, DocumentSet, Outcome, TypeLookup};
use rtemis_r8::validate::{Options, RuleCache, check_access, check_field_access};
use serde_json::Value;

use crate::cells::{Cell, utf8};
use crate::view::{Arg, Fields, View, is_read, take};

create_exception!(
    r8_proto,
    R8Error,
    PyValueError,
    "A refusal of R8's core, with the code of its first problem in `code`."
);

/// A compiled struct type.
pub struct Plan {
    docs: DocumentSet,
    name: QualifiedName,
    /// The fields, in declaration order.
    pub fields: Vec<FieldDef>,
    keys: Vec<Py<PyString>>,
    /// The default of each field that has one.
    defaults: Vec<Option<Cell>>,
    /// Each rule, with the positions of the fields that it reads.
    rules: Vec<(CompiledRule, Vec<usize>)>,
    /// Whether a rule reads a field that has a default.
    rules_read_defaults: bool,
    cache: RefCell<RuleCache>,
    /// The hash of the declaration, which each content hash takes.
    declaration_hash: String,
}

impl Plan {
    /// The type `name` of the IR document `json`.
    pub fn new(py: Python<'_>, json: &str, name: &str) -> PyResult<Plan> {
        let bad = |m: String| PyValueError::new_err(m);
        let doc = IrDocument::from_json(json, &rtemis_r8::rules::NoLookup)
            .map_err(|e| bad(e.to_string()))?;
        if let Some(e) = check_document(&doc).first() {
            return Err(bad(format!("`{}`: {}", e.path, e.message)));
        }
        let name = QualifiedName::parse(name).map_err(|e| bad(e.to_string()))?;
        let docs = DocumentSet::from(vec![doc]);
        let Some(TypeDef::Struct(s)) = docs.find(&name) else {
            return Err(bad(format!("`{name}` is not a struct of the document")));
        };
        let fields = s.fields.clone();
        if let Some(f) = fields.iter().find(|f| !is_read(&f.ty)) {
            let m = format!("the prototype does not read the type of `{}`", f.name);
            return Err(bad(m));
        }
        let rules = s
            .rules
            .iter()
            .map(|r| {
                let rule = CompiledRule::compile(r, &fields, &docs)
                    .map_err(|_| bad("a rule does not compile".into()))?;
                let reads = (0..fields.len())
                    .filter(|&i| rule.reads_field(fields[i].name.as_str()))
                    .collect();
                Ok((rule, reads))
            })
            .collect::<PyResult<Vec<(CompiledRule, Vec<usize>)>>>()?;
        let defaults = fields
            .iter()
            .map(|f| default_cell(py, f))
            .collect::<PyResult<Vec<_>>>()?;
        let mut reads = rules.iter().flat_map(|(_, reads)| reads);
        let rules_read_defaults = reads.any(|&i| defaults[i].is_some());
        Ok(Plan {
            keys: fields
                .iter()
                .map(|f| PyString::intern(py, f.name.as_str()).unbind())
                .collect(),
            declaration_hash: declaration_hash(&name, &docs),
            docs,
            name,
            fields,
            defaults,
            rules,
            rules_read_defaults,
            cache: RefCell::new(RuleCache::new()),
        })
    }

    /// The position of the field `key`, looked for first at `hint`. An
    /// attribute's name and a keyword are interned, so one is found by its
    /// address.
    pub fn find(&self, key: &Bound<'_, PyAny>, hint: usize) -> PyResult<usize> {
        let p = key.as_ptr();
        if self.keys.get(hint).is_some_and(|k| k.as_ptr() == p) {
            return Ok(hint);
        }
        let mut keys = self.keys.iter();
        if let Some(i) = keys.position(|k| k.as_ptr() == p) {
            return Ok(i);
        }
        let text = key.cast::<PyString>().ok().and_then(|k| utf8(k.as_ptr()));
        let mut fields = self.fields.iter();
        fields
            .position(|f| Some(f.name.as_str()) == text)
            .ok_or_else(|| {
                let m = format!("`{key}` is not a field of `{}`", self.name);
                error(key.py(), "unknown_field", m)
            })
    }

    /// The cells `cells` as a value whose fields `given` replace them, each
    /// field not given set to its default, where the core admits it.
    pub fn complete(
        &self,
        py: Python<'_>,
        cells: &mut [Cell],
        given: Vec<(usize, Arg)>,
    ) -> PyResult<()> {
        // The declaration has checked each default as its field; a rule that
        // reads one checks it with the fields given.
        if self.rules_read_defaults {
            self.fill(cells);
        }
        self.check(
            py,
            &Fields {
                plan: self,
                cells,
                given: &given,
            },
        )?;
        if !self.rules_read_defaults {
            self.fill(cells);
        }
        for (i, a) in given {
            cells[i] = a.into_cell(py, &self.fields[i].ty)?;
        }
        Ok(())
    }

    /// Sets each absent cell whose field has a default to it.
    fn fill(&self, cells: &mut [Cell]) {
        for (cell, default) in cells.iter_mut().zip(&self.defaults) {
            if let (Cell::Absent, Some(default)) = (&*cell, default) {
                *cell = default.clone();
            }
        }
    }

    /// The argument `x` of a change of the field at `i`. A field not given, which
    /// `None` is for a type other than an option, takes its default, as in a
    /// construction.
    pub fn argument(&self, i: usize, x: &Bound<'_, PyAny>) -> PyResult<Arg> {
        Ok(match (take(&self.fields[i].ty, x)?, &self.defaults[i]) {
            (Ok(Cell::Absent), Some(default)) => Arg::Cell(default.clone()),
            (Ok(cell), _) => Arg::Cell(cell),
            (Err(a), _) => a,
        })
    }

    /// Writes to `to` the cells of the valid value of `from` with the fields
    /// `given` changed. The core checks each of those fields and the rules that
    /// read one of them, on the value as it is after the change.
    pub fn change(
        &self,
        py: Python<'_>,
        from: &[Cell],
        to: &mut [Cell],
        given: Vec<(usize, Arg)>,
    ) -> PyResult<()> {
        let fields = Fields {
            plan: self,
            cells: from,
            given: &given,
        };
        let v = View::Struct(&fields);
        let cache = &mut self.cache.borrow_mut();
        let valid = given.iter().all(|(i, a)| {
            let ty = &self.fields[*i].ty;
            let options = Options::default();
            let checked = check_field_access(View::of(a), ty, &self.docs, cache, options);
            checked.errors.is_empty()
        });
        let holds = valid
            && self.rules.iter().all(|(rule, reads)| {
                let reads = given.iter().any(|(i, _)| reads.contains(i));
                let outcome = || rule.check_access(v, &self.fields, &self.docs);
                !reads || matches!(outcome(), Ok(Outcome::Holds))
            });
        if !holds {
            // The check of the whole value states the path, the rule, and what a
            // sensitive field withholds.
            self.check_with(py, &fields, cache)?;
        }
        to.clone_from_slice(from);
        for (i, a) in given {
            to[i] = a.into_cell(py, &self.fields[i].ty)?;
        }
        Ok(())
    }

    /// Checks the whole value of `fields`.
    pub fn check(&self, py: Python<'_>, fields: &Fields<'_>) -> PyResult<()> {
        self.check_with(py, fields, &mut self.cache.borrow_mut())
    }

    fn check_with(
        &self,
        py: Python<'_>,
        fields: &Fields<'_>,
        cache: &mut RuleCache,
    ) -> PyResult<()> {
        let checked = check_access(
            View::Struct(fields),
            &self.name,
            &self.docs,
            cache,
            Options::default(),
        );
        let errors = &checked.errors;
        let Some(first) = errors.first() else {
            return Ok(());
        };
        let lines: Vec<String> = errors
            .iter()
            .map(|e| format!("{}: {} [{}]", e.path, e.message, e.code))
            .collect();
        Err(error(py, first.code, lines.join("\n")))
    }

    /// The content hash of the valid value of `fields`.
    pub fn hash(&self, fields: &Fields<'_>) -> String {
        let options = HashOptions {
            declaration_hash: Some(&|_| self.declaration_hash.clone()),
            ..HashOptions::default()
        };
        content_hash(View::Struct(fields), &self.name, &self.docs, &options)
    }
}

/// The cell of the literal default of the field `f`, which the check of the
/// declaration has admitted.
fn default_cell(py: Python<'_>, f: &FieldDef) -> PyResult<Option<Cell>> {
    let Some(default) = &f.default else {
        return Ok(None);
    };
    let unread = |m: String| PyValueError::new_err(format!("the default of `{}`: {m}", f.name));
    let v = serde_json::to_value(default).map_err(|e| unread(e.to_string()))?;
    let cell = match &v {
        Value::Null => Cell::Null,
        Value::Bool(b) => Cell::Logical(*b),
        v => {
            let x = match v {
                Value::String(s) => PyString::new(py, s).into_any(),
                // JSON writes a whole number of either type.
                Value::Number(n) => match n.as_i64() {
                    Some(i) => i.into_bound_py_any(py)?,
                    None => n.as_f64().into_bound_py_any(py)?,
                },
                v => {
                    let items = v.as_array().into_iter().flatten();
                    let items = items.map(|x| x.as_f64()).collect::<Vec<_>>();
                    PyList::new(py, items)?.into_any()
                }
            };
            match take(&f.ty, &x)? {
                Ok(cell) => cell,
                Err(a) => a.into_cell(py, &f.ty)?,
            }
        }
    };
    Ok(Some(cell))
}

/// The refusal `code`, whose message is `message`.
fn error(py: Python<'_>, code: &str, message: String) -> PyErr {
    let e = R8Error::new_err(message);
    match e.value(py).setattr("code", code) {
        Ok(()) => e,
        Err(failed) => failed,
    }
}

/// The refusal of `x.key = value` and of `del x.key`.
pub fn unchanging(key: &Bound<'_, PyAny>) -> PyErr {
    PyAttributeError::new_err(format!(
        "a value of R8 does not change; `x = copy.replace(x, {key}=...)` gives a changed copy"
    ))
}

/// The refusal of positional arguments.
pub fn positional() -> PyErr {
    PyTypeError::new_err("the fields are given by name")
}
