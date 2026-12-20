//! The Python objects of a value that a `.r8d` file holds, built by the read
//! walk (`rtemis_r8::r8d::Build`) in the forms that [`crate::capture`] reads.
//!
//! spec: R8/python#forms

use pyo3::IntoPyObjectExt;
use pyo3::prelude::*;
use pyo3::types::{IntoPyDict, PyBytes, PyDate, PyDateTime, PyDict, PyList, PyString, PyTzInfo};
use rtemis_r8::access::{is_na_real, micros_of_seconds};
use rtemis_r8::canonical::civil_from_days;
use rtemis_r8::ir::{FieldType, Literal, TypeDef, VariantKind};
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::r8d::{Buffer, Build, Cells, R8dError, TableNode};
use rtemis_r8::rules::{DocumentSet, TypeLookup};
use rtemis_r8::semi_structured::kind_refusal;
use serde_json::Value;

/// The builder: the interpreter, and the declarations by which an enum value
/// names its variant and a `dyn()` value its type.
pub struct Objects<'py, 'l> {
    /// The interpreter.
    pub py: Python<'py>,
    /// The declarations.
    pub lookup: &'l DocumentSet,
}

type Object<'py> = Bound<'py, PyAny>;

/// The refusal of a value that Python's objects do not hold, or that Python
/// refuses to build.
fn refused(e: PyErr) -> R8dError {
    R8dError::build(e.to_string())
}

/// The Python object of a JSON value.
pub fn json_object<'py>(py: Python<'py>, v: &Value) -> PyResult<Object<'py>> {
    match v {
        Value::Null => Ok(py.None().into_bound(py)),
        Value::Bool(b) => b.into_bound_py_any(py),
        Value::Number(n) => match n.as_i64() {
            Some(i) => i.into_bound_py_any(py),
            None => n.as_f64().into_bound_py_any(py),
        },
        Value::String(s) => s.into_bound_py_any(py),
        Value::Array(a) => {
            let l = PyList::empty(py);
            for x in a {
                l.append(json_object(py, x)?)?;
            }
            Ok(l.into_any())
        }
        Value::Object(m) => {
            let d = PyDict::new(py);
            for (k, x) in m {
                d.set_item(k, json_object(py, x)?)?;
            }
            Ok(d.into_any())
        }
    }
}

/// The Python object of `l`, a literal of the seven kinds of `type_semi_structured()`:
/// `None`, a `bool`, an `int`, a `float`, a `str`, a `list`, and a `dict`,
/// its keys in the literal's code-point order.
/// spec: R8/class-system#free-form-values
fn semi_structured<'py>(py: Python<'py>, l: &Literal) -> Result<Object<'py>, R8dError> {
    let item = |x: &Literal| semi_structured(py, x);
    let object = match l {
        Literal::Null => Ok(py.None().into_bound(py)),
        Literal::Logical(b) => b.into_bound_py_any(py),
        Literal::Integer(i) => i.into_bound_py_any(py),
        Literal::Double(d) => d.get().into_bound_py_any(py),
        Literal::Character(s) => (&**s).into_bound_py_any(py),
        Literal::List(xs) => PyList::new(py, xs.iter().map(item).collect::<Result<Vec<_>, _>>()?)
            .map(|l| l.into_any()),
        Literal::Map(m) => (m.iter().map(|(k, x)| Ok((&**k, item(x)?))))
            .collect::<Result<Vec<_>, R8dError>>()?
            .into_py_dict(py)
            .map(|d| d.into_any()),
        other => return Err(kind_refusal(other).into()),
    };
    object.map_err(refused)
}

/// A date of `days` since 1970-01-01.
fn date<'py>(py: Python<'py>, days: i64) -> PyResult<Object<'py>> {
    let (y, m, d) = civil_from_days(days);
    Ok(PyDate::new(py, y as i32, m as u8, d as u8)?.into_any())
}

/// The `datetime` of `micros` since 1970-01-01T00:00:00 of its own clock, in
/// UTC with `utc`, and naive without.
fn datetime<'py>(py: Python<'py>, micros: i64, utc: bool) -> PyResult<Bound<'py, PyDateTime>> {
    let (days, rest) = (
        micros.div_euclid(86_400_000_000),
        micros.rem_euclid(86_400_000_000),
    );
    let (y, m, d) = civil_from_days(days);
    let s = rest / 1_000_000;
    let zone = PyTzInfo::utc(py)?;
    PyDateTime::new(
        py,
        y as i32,
        m as u8,
        d as u8,
        (s / 3600) as u8,
        (s / 60 % 60) as u8,
        (s % 60) as u8,
        (rest % 1_000_000) as u32,
        utc.then_some(&*zone),
    )
}

impl<'py> Objects<'py, '_> {
    /// A list of `cells`, or the one cell of a scalar.
    fn sequence(
        &self,
        cells: Vec<PyResult<Object<'py>>>,
        scalar: bool,
    ) -> Result<Object<'py>, R8dError> {
        let cells: Vec<Object<'py>> = cells
            .into_iter()
            .collect::<PyResult<_>>()
            .map_err(refused)?;
        if scalar {
            return Ok(cells
                .into_iter()
                .next()
                .unwrap_or_else(|| self.py.None().into_bound(self.py)));
        }
        Ok(PyList::new(self.py, cells).map_err(refused)?.into_any())
    }

    /// The numbers of a date or a date-time, as doubles whatever their
    /// storage, with `None` for a missing one; and the zone of the prefix.
    fn days_or_seconds(
        cells: Cells<'_>,
        integers: bool,
    ) -> Result<(Vec<Option<f64>>, Option<String>), R8dError> {
        let n = cells.len();
        if integers {
            let mut v = vec![0; n];
            let zone = cells.i32s(&mut v)?;
            let number = |x| (x != i32::MIN).then_some(f64::from(x));
            Ok((v.into_iter().map(number).collect(), zone))
        } else {
            let mut v = vec![0.0; n];
            let zone = cells.f64s(&mut v)?;
            let number = |x: f64| (!x.is_nan()).then_some(x);
            Ok((v.into_iter().map(number).collect(), zone))
        }
    }

    fn none(&self) -> Object<'py> {
        self.py.None().into_bound(self.py)
    }

    fn or_none<T>(
        &self,
        x: Option<T>,
        f: impl FnOnce(T) -> PyResult<Object<'py>>,
    ) -> PyResult<Object<'py>> {
        x.map_or_else(|| Ok(self.none()), f)
    }
}

impl<'py> Build for Objects<'py, '_> {
    type Value = Object<'py>;

    fn absent(&mut self) -> Result<Object<'py>, R8dError> {
        Ok(self.none())
    }

    fn vector(&mut self, cells: Cells<'_>) -> Result<Object<'py>, R8dError> {
        let py = self.py;
        let (n, scalar, form) = (cells.len(), cells.scalar(), cells.form());
        let ty = cells.ty().clone();
        let out: Vec<PyResult<Object<'py>>> = match form.kind {
            ColumnKind::Logical => {
                let mut v = vec![None; n];
                cells.logicals(&mut v, |x| x)?;
                v.into_iter().map(|x| x.into_bound_py_any(py)).collect()
            }
            ColumnKind::Integer => {
                let mut v = vec![0; n];
                cells.i32s(&mut v)?;
                v.into_iter()
                    .map(|x| (x != i32::MIN).then_some(x).into_bound_py_any(py))
                    .collect()
            }
            ColumnKind::Double => {
                let mut v = vec![0.0; n];
                cells.f64s(&mut v)?;
                v.into_iter()
                    .map(|x| (!is_na_real(x)).then_some(x).into_bound_py_any(py))
                    .collect()
            }
            ColumnKind::Character => {
                let mut codes = vec![0; n];
                let entries = cells.dictionary(&mut codes)?;
                let texts: Vec<_> = entries.iter().map(|s| PyString::new(py, s)).collect();
                codes
                    .into_iter()
                    .map(|c| {
                        let text = usize::try_from(c)
                            .ok()
                            .and_then(|c| c.checked_sub(1).and_then(|k| texts.get(k)));
                        self.or_none(text, |s| Ok(s.clone().into_any()))
                    })
                    .collect()
            }
            ColumnKind::Date => {
                let (v, _) = Self::days_or_seconds(cells, form.integers)?;
                v.into_iter()
                    .map(|x| self.or_none(x, |d| date(py, d as i64)))
                    .collect()
            }
            ColumnKind::DateTime => {
                let (v, zone) = Self::days_or_seconds(cells, form.integers)?;
                let named = match (zone, &ty) {
                    (Some(z), _) if !z.is_empty() => Some(z),
                    (None, FieldType::Posixct { zone: Some(z), .. }) => Some(z.to_string()),
                    _ => None,
                };
                let zone = named
                    .map(|z| PyTzInfo::timezone(py, z))
                    .transpose()
                    .map_err(refused)?;
                v.into_iter()
                    .map(|x| {
                        self.or_none(x, |s| {
                            let micros = micros_of_seconds(s)
                                .unwrap_or_else(|| rtemis_r8::access::micros_nearest(s));
                            let t = datetime(py, micros, true)?;
                            match &zone {
                                Some(z) => t.call_method1("astimezone", (z,)),
                                None => Ok(t.into_any()),
                            }
                        })
                    })
                    .collect()
            }
            ColumnKind::CivilDatetime => {
                let mut v = vec![None; n];
                cells.i64s(&mut v, |x| x)?;
                v.into_iter()
                    .map(|x| self.or_none(x, |m| Ok(datetime(py, m, false)?.into_any())))
                    .collect()
            }
            ColumnKind::Factor { .. } => {
                let mut codes = vec![0; n];
                if cells.buffer() == Buffer::Levels {
                    let levels = cells.dictionary(&mut codes)?;
                    let codes: Vec<Option<i32>> = codes
                        .into_iter()
                        .map(|c| (c != i32::MIN).then_some(c))
                        .collect();
                    let d = PyDict::new(py);
                    d.set_item("levels", levels).map_err(refused)?;
                    d.set_item("codes", codes).map_err(refused)?;
                    return Ok(d.into_any());
                }
                cells.i32s(&mut codes)?;
                // The read pairs a column of factor codes with `type_factor()`
                // alone (`r8d::table_columns()`) and checks each code within
                // its levels (`Cells::i32s()`).
                let FieldType::Factor { levels, .. } = &ty else {
                    unreachable!("a factor of codes has the levels of its type_factor()")
                };
                codes
                    .into_iter()
                    .map(|c| {
                        let level = usize::try_from(c)
                            .ok()
                            .and_then(|c| c.checked_sub(1).and_then(|k| levels.get(k)));
                        self.or_none(level, |l| (&**l).into_bound_py_any(py))
                    })
                    .collect()
            }
        };
        self.sequence(out, scalar)
    }

    fn raw(&mut self, cells: Cells<'_>) -> Result<Object<'py>, R8dError> {
        let mut v = vec![0; cells.len()];
        cells.bytes(&mut v)?;
        Ok(PyBytes::new(self.py, &v).into_any())
    }

    fn names(&mut self, cells: Cells<'_>) -> Result<Object<'py>, R8dError> {
        cells.names()?.into_bound_py_any(self.py).map_err(refused)
    }

    fn list(&mut self, n: usize) -> Result<Object<'py>, R8dError> {
        let l = PyList::new(self.py, (0..n).map(|_| self.none())).map_err(refused)?;
        Ok(l.into_any())
    }

    fn put(&mut self, list: &mut Object<'py>, i: usize, x: Object<'py>) -> Result<(), R8dError> {
        list.set_item(i, x).map_err(refused)
    }

    fn map(
        &mut self,
        _ft: &FieldType,
        keys: Object<'py>,
        values: Object<'py>,
    ) -> Result<Object<'py>, R8dError> {
        let d = PyDict::new(self.py);
        let fill = || -> PyResult<()> {
            for (k, v) in keys.try_iter()?.zip(values.try_iter()?) {
                d.set_item(k?, v?)?;
            }
            Ok(())
        };
        fill().map_err(refused)?;
        Ok(d.into_any())
    }

    fn dense(
        &mut self,
        data: Object<'py>,
        shape: &[u64],
        dimnames: Option<Object<'py>>,
    ) -> Result<Object<'py>, R8dError> {
        let d = PyDict::new(self.py);
        let fill = || -> PyResult<()> {
            d.set_item("shape", shape)?;
            d.set_item("data", data)?;
            dimnames.map_or(Ok(()), |n| d.set_item("dimnames", n))
        };
        fill().map_err(refused)?;
        Ok(d.into_any())
    }

    fn sparse(
        &mut self,
        shape: [u64; 2],
        indices: Object<'py>,
        indptr: Object<'py>,
        data: Object<'py>,
    ) -> Result<Object<'py>, R8dError> {
        let d = PyDict::new(self.py);
        let fill = || -> PyResult<()> {
            d.set_item("shape", shape)?;
            d.set_item("indptr", indptr)?;
            d.set_item("indices", indices)?;
            d.set_item("data", data)
        };
        fill().map_err(refused)?;
        Ok(d.into_any())
    }

    fn table(
        &mut self,
        table: TableNode<'_>,
        columns: Object<'py>,
    ) -> Result<Object<'py>, R8dError> {
        let py = self.py;
        let d = PyDict::new(py);
        let (types, facts) = (PyDict::new(py), PyDict::new(py));
        let json = |v: serde_json::Result<Value>| -> PyResult<Object<'py>> {
            let v = v.map_err(|e| pyo3::exceptions::PyValueError::new_err(e.to_string()))?;
            json_object(py, &v)
        };
        let fill = || -> PyResult<()> {
            d.set_item("$length", table.rows)?;
            for (i, c) in table.columns.iter().enumerate() {
                d.set_item(&c.name, columns.get_item(i)?)?;
                if !c.declared {
                    types.set_item(&c.name, json(serde_json::to_value(&c.ty))?)?;
                }
                if let Some(m) = table.metadata.facts(i).and_then(|f| f.members()) {
                    facts.set_item(&c.name, json_object(py, &Value::Object(m))?)?;
                }
            }
            if !types.is_empty() {
                d.set_item("$columns", types)?;
                // A dictionary keeps its order, and a document of a named
                // table states that of its extra columns.
                let extra = table.columns.iter().filter(|c| !c.declared);
                d.set_item("$order", extra.map(|c| &c.name).collect::<Vec<_>>())?;
            }
            if !facts.is_empty() {
                d.set_item("$facts", facts)?;
            }
            if !table.metadata.rules().is_empty() {
                d.set_item(
                    "$rules",
                    json(serde_json::to_value(table.metadata.rules()))?,
                )?;
            }
            Ok(())
        };
        fill().map_err(refused)?;
        Ok(d.into_any())
    }

    fn record(
        &mut self,
        name: &QualifiedName,
        variant: Option<&str>,
        fields: Object<'py>,
    ) -> Result<Object<'py>, R8dError> {
        let d = PyDict::new(self.py);
        let declared = match (self.lookup.find(name), variant) {
            (Some(TypeDef::Struct(s)), None) => s.fields.as_slice(),
            (Some(TypeDef::Enum(e)), Some(v)) => {
                let unit = |x: &rtemis_r8::ir::VariantDef| matches!(x.kind, VariantKind::Unit);
                if e.variants.iter().all(unit) {
                    return Ok(PyString::new(self.py, v).into_any());
                }
                d.set_item(e.tag.as_str(), v).map_err(refused)?;
                let def = e.variants.iter().find(|x| x.name.as_str() == v);
                match def.map(|x| &x.kind) {
                    Some(VariantKind::Struct { fields, .. }) => fields.as_slice(),
                    Some(VariantKind::Newtype { of }) => match self.lookup.find(of) {
                        Some(TypeDef::Struct(s)) => s.fields.as_slice(),
                        _ => &[],
                    },
                    _ => &[],
                }
            }
            _ => &[],
        };
        let fill = || -> PyResult<()> {
            for (f, x) in declared.iter().zip(fields.try_iter()?) {
                let x = x?;
                // `None` at an option is its missing value, which a member
                // left out states only where the field has no default. The
                // other `None` is a host-only field, which a file leaves out.
                if !x.is_none() || matches!(f.ty, FieldType::Option { .. }) {
                    d.set_item(f.name.as_str(), x)?;
                }
            }
            Ok(())
        };
        fill().map_err(refused)?;
        Ok(d.into_any())
    }

    fn semi_structured(&mut self, value: Literal) -> Result<Object<'py>, R8dError> {
        semi_structured(self.py, &value)
    }

    fn concrete(
        &mut self,
        ft: &FieldType,
        name: &QualifiedName,
        value: Object<'py>,
    ) -> Result<Object<'py>, R8dError> {
        let member = match ft {
            FieldType::Dyn { r#trait, .. } => self.lookup.type_member(r#trait).to_string(),
            _ => "$type".to_string(),
        };
        let named = || -> PyResult<Object<'py>> {
            let d = match value.cast::<PyDict>() {
                Ok(d) => d.clone(),
                // A unit-only enum's value names its type beside its variant.
                Err(_) => {
                    let tag = match self.lookup.find(name) {
                        Some(TypeDef::Enum(e)) => e.tag.to_string(),
                        _ => "$variant".to_string(),
                    };
                    let d = PyDict::new(self.py);
                    d.set_item(tag, &value)?;
                    d
                }
            };
            d.set_item(member, name.to_string())?;
            Ok(d.into_any())
        };
        named().map_err(refused)
    }
}
