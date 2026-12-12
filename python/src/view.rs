//! The value-access trait over a captured Python value ([`crate::capture`]).
//!
//! [`Ref`] is a node of the tree, or a cell of an array, read as the JSON node
//! of the same shape, so `rtemis_r8::access::JsonOf` reads the containers;
//! [`PyView`] reads the leaves from Python's own objects: dates, date-times,
//! bytes, and arrays.
//!
//! spec: R8/python#forms

use std::borrow::Cow;

use rtemis_r8::access::{
    Access, Dense, Factor, Form, HostZone, Json, JsonForm, JsonOf, JsonStep, Names,
    Node as JsonNode, Read, Sparse, Storage, Table, Unnamed, base64_encode, integer_of_double,
    out_of_range,
};
use rtemis_r8::canonical::{civil_datetime_text, date_text, datetime_text};
use rtemis_r8::ir::{Column, EnumDef, FieldDef, FieldType};
use rtemis_r8::metadata::{ColumnKind, TableMetadata};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::Problem;
use rtemis_r8::rules::{Shown, TypeLookup};
use serde_json::{Map, Value};

use crate::capture::{Array, BigInt, Cells, Node, Zone};

/// The largest magnitude up to which a double holds every whole number.
const EXACT: i64 = 1 << 53;

/// A node of the tree, or a cell of an array.
#[derive(Debug, Clone, Copy)]
pub enum Ref<'a> {
    /// A node.
    Node(&'a Node),
    /// Cell `i` of an array, in column-major order.
    Cell(&'a Array, usize),
}

impl<'a> Ref<'a> {
    /// Runs `f` on the node, or on the cell as a node.
    fn read<T>(self, f: impl FnOnce(&Node) -> T) -> T {
        match self {
            Ref::Node(n) => f(n),
            Ref::Cell(a, i) => f(&a.cell(i).unwrap_or(Node::None)),
        }
    }

    fn array(self) -> Option<&'a Array> {
        match self {
            Ref::Node(Node::Array(a)) => Some(a),
            _ => None,
        }
    }
}

/// A double as the JSON form writes it.
fn number(x: f64) -> Value {
    if x.is_nan() {
        "NaN".into()
    } else if x.is_infinite() {
        if x > 0.0 { "Infinity" } else { "-Infinity" }.into()
    } else {
        x.into()
    }
}

/// The JSON form of a node.
fn value(n: &Node) -> Value {
    match n {
        Node::None => Value::Null,
        Node::Bool(b) => (*b).into(),
        Node::Int(i) => (*i).into(),
        Node::BigInt(i) => i.nearest().map_or(Value::Null, number),
        Node::Float(x) => number(*x),
        Node::Str(s) => Value::String(s.to_string()),
        Node::Date(d) => date_text(*d).into(),
        Node::Instant(m, _) => datetime_text(*m).into(),
        Node::Civil(m) => civil_datetime_text(*m).into(),
        Node::Bytes(b) => base64_encode(b).into(),
        Node::List(v) => v.iter().map(value).collect(),
        Node::Dict(m) => Value::Object(
            m.iter()
                .map(|(k, v)| (k.to_string(), value(v)))
                .collect::<Map<_, _>>(),
        ),
        Node::Array(a) => (0..a.len)
            .map(|i| a.cell(i).as_ref().map_or(Value::Null, value))
            .collect(),
        Node::Surrogate | Node::Other(_) => Value::Null,
    }
}

/// What a node is, in Python's terms, for a message.
fn kind(n: &Node) -> String {
    match n {
        Node::None => "`None`".into(),
        Node::Bool(_) => "a `bool`".into(),
        Node::Int(_) | Node::BigInt(..) => "an `int`".into(),
        Node::Float(_) => "a `float`".into(),
        Node::Str(_) => "a `str`".into(),
        Node::Date(_) => "a `date`".into(),
        Node::Instant(..) => "an aware `datetime`".into(),
        Node::Civil(_) => "a naive `datetime`".into(),
        Node::Bytes(_) => "`bytes`".into(),
        Node::List(_) => "a `list`".into(),
        Node::Dict(_) => "a `dict`".into(),
        Node::Array(a) => {
            let of = match a.cells {
                Cells::Float64(_) | Cells::Doubles(_) => "floating-point numbers",
                Cells::Int32(_) | Cells::Integers(_) => "integers",
                Cells::Bools(_) => "booleans",
            };
            match a.shape.len() {
                1 => format!("an array of {of}"),
                n => format!("an array of {of} of {n} dimensions"),
            }
        }
        Node::Surrogate => "a `str` that holds a lone surrogate".into(),
        Node::Other(class) => class.clone(),
    }
}

impl<'a> JsonNode<'a> for Ref<'a> {
    fn is_null(self) -> bool {
        matches!(self, Ref::Node(Node::None))
    }
    fn as_bool(self) -> Option<bool> {
        self.read(|n| match n {
            Node::Bool(b) => Some(*b),
            _ => None,
        })
    }
    fn number(self) -> Option<f64> {
        self.read(|n| match n {
            Node::Int(i) => Some(*i as f64),
            Node::BigInt(i) => i.nearest(),
            Node::Float(x) => Some(*x),
            _ => None,
        })
    }
    fn as_u64(self) -> Option<u64> {
        self.read(|n| match n {
            Node::Int(i) => u64::try_from(*i).ok(),
            _ => None,
        })
    }
    fn as_str(self) -> Option<&'a str> {
        match self {
            Ref::Node(Node::Str(s)) => Some(s),
            _ => None,
        }
    }
    fn array_len(self) -> Option<usize> {
        match self {
            Ref::Node(Node::List(v)) => Some(v.len()),
            Ref::Node(Node::Array(a)) if a.shape.len() == 1 => Some(a.len),
            _ => None,
        }
    }
    fn item(self, i: usize) -> Option<Self> {
        match self {
            Ref::Node(Node::List(v)) => v.get(i).map(Ref::Node),
            Ref::Node(Node::Array(a)) if i < a.len => Some(Ref::Cell(a, i)),
            _ => None,
        }
    }
    fn get(self, key: &str) -> Option<Self> {
        match self {
            Ref::Node(Node::Dict(m)) => m
                .iter()
                .find(|(k, _)| &**k == key)
                .map(|(_, v)| Ref::Node(v)),
            _ => None,
        }
    }
    fn entries(self) -> Option<Vec<(&'a str, Self)>> {
        match self {
            Ref::Node(Node::Dict(m)) => Some(m.iter().map(|(k, v)| (&**k, Ref::Node(v))).collect()),
            _ => None,
        }
    }
    fn object_len(self) -> Option<usize> {
        match self {
            Ref::Node(Node::Dict(m)) => Some(m.len()),
            _ => None,
        }
    }
    /// The kind of the node in JSON's terms; [`PyView`] words its own
    /// mismatches in Python's.
    fn kind(self) -> &'static str {
        self.read(|n| match n {
            Node::None => "null",
            Node::Bool(_) => "a logical",
            Node::Int(_) | Node::BigInt(..) | Node::Float(_) => "a number",
            Node::Str(_) => "a string",
            Node::Date(_) => "a date",
            Node::Instant(..) => "a date-time",
            Node::Civil(_) => "a civil date-time",
            Node::Bytes(_) => "bytes",
            Node::List(_) | Node::Array(_) => "an array",
            Node::Dict(_) => "an object",
            Node::Surrogate | Node::Other(_) => "an object of another class",
        })
    }
    fn f64_slice(self) -> Option<&'a [f64]> {
        self.array().and_then(Array::f64s)
    }
    fn same(self, other: Self) -> bool {
        match (self, other) {
            (Ref::Node(a), Ref::Node(b)) => std::ptr::eq(a, b),
            (Ref::Cell(a, i), Ref::Cell(b, j)) => std::ptr::eq(a, b) && i == j,
            _ => false,
        }
    }
    fn with_value<R>(self, f: impl FnOnce(&Value) -> R) -> R {
        f(&self.to_value())
    }
    fn to_value(self) -> Value {
        self.read(value)
    }
}

/// A handle into a captured value.
#[derive(Debug, Clone, Copy)]
pub struct PyView<'a>(JsonOf<Ref<'a>>);

impl<'a> PyView<'a> {
    /// A handle to the value of the tree `n`.
    pub fn new(n: &'a Node) -> Self {
        PyView(JsonOf::of(Ref::Node(n)))
    }

    /// The node that the handle names; `None` for an omitted member and for a
    /// row.
    fn at(self) -> Option<Ref<'a>> {
        match self.0 {
            JsonOf::V(n) => Some(n),
            JsonOf::Cell(c, i) => c.item(i),
            JsonOf::Missing | JsonOf::Row(..) => None,
        }
    }

    fn read<T>(self, f: impl FnOnce(&Node) -> T) -> T {
        match self.at() {
            Some(n) => n.read(f),
            None => f(&Node::None),
        }
    }

    /// The members of a dictionary that are texts, among them the one that
    /// names the type of a `dyn()` or a `subtype()` value: the lookup of a type
    /// takes a JSON value, and the other members stay unread.
    fn texts(self) -> Value {
        match self.at() {
            Some(Ref::Node(Node::Dict(m))) => Value::Object(
                m.iter()
                    .filter_map(|(k, v)| match v {
                        Node::Str(s) => Some((k.to_string(), Value::String(s.to_string()))),
                        _ => None,
                    })
                    .collect(),
            ),
            _ => Value::Null,
        }
    }

    fn mismatch(self, want: &str) -> Form {
        Form::mismatch(want, &self.read(kind))
    }

    /// Refuses an array whose cells are of another kind than `element`, or
    /// whose dimensions are not `dims`: a reader of a sequence takes its
    /// array of numbers whatever the type of its items.
    fn fits(self, element: &FieldType, dims: Option<usize>) -> Read<()> {
        let Some(a) = self.at().and_then(Ref::array) else {
            return Ok(());
        };
        let inner = match element {
            FieldType::Option { inner, .. } => inner,
            other => other,
        };
        let numbers = matches!(inner, FieldType::Integer(_) | FieldType::Double(_));
        let fits = match a.cells {
            Cells::Bools(_) => matches!(inner, FieldType::Logical),
            _ => numbers,
        };
        match (fits, dims) {
            (false, _) => Err(self.mismatch("an array of the type's items")),
            (_, Some(n)) if n != a.shape.len() => Err(self.mismatch(&match n {
                1 => "an array of one dimension".to_string(),
                n => format!("an array of {n} dimensions"),
            })),
            _ => Ok(()),
        }
    }
}

/// Whether a double holds the whole number `i` exactly.
fn exact(i: i64) -> bool {
    (-EXACT..=EXACT).contains(&i) || (i as f64) as i128 == i128::from(i)
}

/// The problem of an `int` that a double does not hold.
fn not_exact(found: &Shown) -> Form {
    let number = match found {
        Shown::Number(digits) => digits,
        Shown::Kind(kind) => kind,
        _ => "an `int`",
    };
    Form::new(
        "not_exact",
        format!("{number} is a whole number that a double does not hold exactly"),
    )
}

/// `not_utf8`: a `str` without UTF-8 text.
fn not_utf8() -> Form {
    Form::new(
        "not_utf8",
        "the `str` holds a lone surrogate, a code point that UTF-8 text does not hold",
    )
}

/// Checks the node `n` of a JSON value and counts its numbers held as `int`.
/// `steps` is the place of `n` within the value; after a refusal it is the place
/// of the item refused.
fn json_node(n: &Node, steps: &mut Vec<JsonStep>, integers: &mut u64) -> Read<()> {
    match n {
        Node::None | Node::Bool(_) | Node::Str(_) => Ok(()),
        Node::Int(i) if exact(*i) => {
            *integers += 1;
            Ok(())
        }
        Node::BigInt(BigInt {
            double: Some(_), ..
        }) => {
            *integers += 1;
            Ok(())
        }
        Node::Int(i) => Err(not_exact(&Shown::Number(i.to_string()))),
        Node::BigInt(i) => Err(not_exact(&i.shown())),
        Node::Float(x) if x.is_finite() => Ok(()),
        Node::Surrogate => Err(not_utf8()),
        Node::List(v) => v.iter().enumerate().try_for_each(|(i, x)| {
            steps.push(JsonStep::Index(i));
            json_node(x, steps, integers)?;
            steps.pop();
            Ok(())
        }),
        Node::Dict(m) => m.iter().try_for_each(|(k, x)| {
            steps.push(JsonStep::Name(k.to_string()));
            json_node(x, steps, integers)?;
            steps.pop();
            Ok(())
        }),
        Node::Float(_)
        | Node::Date(_)
        | Node::Instant(..)
        | Node::Civil(_)
        | Node::Bytes(_)
        | Node::Array(_)
        | Node::Other(_) => Err(Form::problem(
            "not_json",
            Problem::Kind(
                "a JSON value: `None`, a `bool`, a finite number, a `str`, or a `list` or a `dict` of JSON values"
                    .to_string(),
            ),
            Some(Shown::Kind(kind(n))),
        )),
    }
}

impl<'a> Access<'a> for PyView<'a> {
    /// Python counts positions from 0. spec: R8/class-system#positions-held-as-data
    const POSITION_BASE: i64 = 0;

    fn is_absent(self) -> bool {
        self.0.is_absent()
    }

    fn is_omitted(self) -> bool {
        self.0.is_omitted()
    }

    fn logical(self) -> Read<bool> {
        self.read(|n| match n {
            Node::Bool(b) => Ok(*b),
            _ => Err(self.mismatch("a logical")),
        })
    }

    /// An `int`, or a `float` of a whole number, whose storage the validator
    /// reports. A number beyond `i64` is `out_of_range`, shown as Python holds
    /// it.
    fn integer(self) -> Read<i64> {
        self.read(|n| match n {
            Node::Int(i) => Ok(*i),
            Node::BigInt(i) => Err(out_of_range(i.shown())),
            Node::Float(x) => integer_of_double(*x),
            _ => Err(self.mismatch("an integer")),
        })
    }

    fn double(self) -> Read<f64> {
        self.read(|n| match n {
            Node::Float(x) => Ok(*x),
            Node::Int(i) if exact(*i) => Ok(*i as f64),
            Node::Int(i) => Err(not_exact(&Shown::Number(i.to_string()))),
            Node::BigInt(i) => i.double.ok_or_else(|| not_exact(&i.shown())),
            _ => Err(self.mismatch("a number")),
        })
    }

    fn character(self) -> Read<Cow<'a, str>> {
        match self.at() {
            Some(Ref::Node(Node::Surrogate)) => Err(not_utf8()),
            at => at
                .and_then(JsonNode::as_str)
                .map(Cow::Borrowed)
                .ok_or_else(|| self.mismatch("a string")),
        }
    }

    fn date(self) -> Read<i64> {
        self.read(|n| match n {
            Node::Date(d) => Ok(*d),
            _ => Err(self.mismatch("a date")),
        })
    }

    fn datetime(self) -> Read<i64> {
        self.read(|n| match n {
            Node::Instant(m, _) => Ok(*m),
            _ => Err(self.mismatch("a date-time with a zone")),
        })
    }

    fn civil_datetime(self) -> Read<i64> {
        self.read(|n| match n {
            Node::Civil(m) => Ok(*m),
            _ => Err(self.mismatch("a date-time without a zone")),
        })
    }

    /// The zone of an aware `datetime`, and of a list of them the zone of the
    /// first; `datetime.timezone.utc` states none, as a JSON date-time.
    fn datetime_zone(self) -> Option<HostZone<'a>> {
        let of = |n: &'a Node| match n {
            Node::Instant(_, Zone::Named(z) | Zone::Unnamed(z)) => {
                Some(HostZone::Named(Cow::Borrowed(z.as_str())))
            }
            _ => None,
        };
        match self.at()? {
            Ref::Node(Node::List(v)) => of(v.iter().find(|n| !matches!(n, Node::None))?),
            Ref::Node(n) => of(n),
            Ref::Cell(..) => None,
        }
    }

    fn raw(self) -> Read<()> {
        self.bytes().map(|_| ())
    }

    fn bytes(self) -> Read<Cow<'a, [u8]>> {
        match self.at() {
            Some(Ref::Node(Node::Bytes(b))) => Ok(Cow::Borrowed(b)),
            _ => Err(self.mismatch("bytes")),
        }
    }

    /// A JSON value: `None`, a `bool`, a number, a `str`, or a list or a
    /// dictionary of them. Another object has no JSON form (`not_json`), and a
    /// number is one that a double holds exactly.
    fn json(self, levels: u32) -> Read<JsonForm> {
        let mut form = self.0.json(levels)?;
        if let Some(Ref::Node(n)) = self.at() {
            let (mut steps, mut integers) = (Vec::new(), 0);
            let read = json_node(n, &mut steps, &mut integers);
            form.integers = integers;
            form.refused = read.err().map(|f| (steps, f));
        }
        Ok(form)
    }

    /// A host-only value is an object of a class of R.
    fn host_class(self, host: &str, class: &str) -> Read<()> {
        Err(Form::new(
            "host_only",
            format!(
                "a value of the class {class:?} of the host {host:?} has no form in Python; the member is `None` or omitted"
            ),
        ))
    }

    fn vec(self, element: &FieldType) -> Read<usize> {
        self.fits(element, Some(1))?;
        self.at()
            .and_then(JsonNode::array_len)
            .ok_or_else(|| self.mismatch("a sequence"))
    }

    fn item(self, i: usize) -> Self {
        PyView(match self.at().and_then(|n| n.item(i)) {
            Some(x) => JsonOf::V(x),
            None => JsonOf::Missing,
        })
    }

    fn f64_slice(self) -> Option<&'a [f64]> {
        self.at()?.f64_slice()
    }

    fn i32_slice(self) -> Option<&'a [i32]> {
        self.at()?.array()?.i32s()
    }

    fn each_double_in(self, start: usize, end: usize, mut f: impl FnMut(usize, Read<Option<f64>>)) {
        if let Some(s) = self.f64_slice() {
            return (start..end).for_each(|i| f(i, Ok(Some(s[i]))));
        }
        for i in start..end {
            let x = self.item(i);
            f(
                i,
                if x.is_absent() {
                    Ok(None)
                } else {
                    x.double().map(Some)
                },
            );
        }
    }

    fn each_integer_in(
        self,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize, Read<Option<i64>>),
    ) {
        if let Some(Cells::Integers(v)) = self.at().and_then(Ref::array).map(|a| &a.cells) {
            return (start..end).for_each(|i| f(i, Ok(Some(v[i]))));
        }
        for i in start..end {
            let x = self.item(i);
            f(
                i,
                if x.is_absent() {
                    Ok(None)
                } else {
                    x.integer().map(Some)
                },
            );
        }
    }

    /// The storage of a number, an array, or a list whose numbers are all of
    /// one class; `None` for a list of both, whose items differ.
    fn storage(self) -> Option<Storage> {
        let of = |n: &Node| match n {
            Node::Int(_) | Node::BigInt(..) => Some(Storage::Integers),
            Node::Float(_) => Some(Storage::Doubles),
            _ => None,
        };
        match self.at()? {
            Ref::Node(Node::Array(a)) => match a.cells {
                Cells::Float64(_) | Cells::Doubles(_) => Some(Storage::Doubles),
                Cells::Int32(_) | Cells::Integers(_) => Some(Storage::Integers),
                Cells::Bools(_) => None,
            },
            Ref::Node(Node::List(v)) => {
                let mut held = v.iter().filter(|n| !matches!(n, Node::None)).map(of);
                let first = held.next()??;
                held.all(|s| s == Some(first)).then_some(first)
            }
            Ref::Node(n) => of(n),
            Ref::Cell(..) => None,
        }
    }

    /// A map: a dictionary, for a map whose order is part of its value too,
    /// since a dictionary keeps the order of its insertions.
    fn map(self, _value: &FieldType, ordered: bool) -> Read<usize> {
        match self.at() {
            Some(Ref::Node(Node::Dict(m))) => Ok(m.len()),
            Some(Ref::Node(Node::List(v))) if ordered => Ok(v.len()),
            _ => Err(self.mismatch("a dictionary")),
        }
    }

    fn each_entry(self, mut f: impl FnMut(usize, Read<(Cow<'a, str>, Self)>)) {
        self.0
            .each_entry(|i, e| f(i, e.map(|(k, x)| (k, PyView(x)))));
    }

    fn factor(self, declared: Option<&[Box<str>]>, ordered: bool) -> Read<Factor<'a, Self>> {
        let f = self.0.factor(declared, ordered)?;
        Ok(Factor {
            levels: f.levels,
            codes: match f.codes {
                rtemis_r8::access::Codes::Host(a, n) => {
                    rtemis_r8::access::Codes::Host(PyView(a), n)
                }
                rtemis_r8::access::Codes::Owned(v) => rtemis_r8::access::Codes::Owned(v),
            },
            problems: f.problems,
            stated: f.stated,
        })
    }

    /// A matrix or an array: an array of its dimensions, whose cells the tree
    /// holds in column-major order, or the JSON form.
    fn dense(self, element: &FieldType) -> Read<Dense<Self>> {
        if let Some(a) = self.at().and_then(Ref::array) {
            self.fits(element, None)?;
            return Ok(Dense {
                shape: a.shape.iter().map(|&n| n as u64).collect(),
                data: self,
                dimnames: None,
                len: a.len,
                problems: Vec::new(),
            });
        }
        let d = self.0.dense(element)?;
        PyView(d.data).fits(element, Some(1))?;
        Ok(Dense {
            shape: d.shape,
            data: PyView(d.data),
            dimnames: d.dimnames.map(|v| {
                v.into_iter()
                    .map(|n| {
                        n.map(|n| Names {
                            seq: PyView(n.seq),
                            len: n.len,
                        })
                    })
                    .collect()
            }),
            len: d.len,
            problems: d.problems,
        })
    }

    fn sparse(self, element: &FieldType) -> Read<Sparse<Self>> {
        let s = self.0.sparse(element)?;
        PyView(s.data).fits(element, Some(1))?;
        let indices = |x: rtemis_r8::access::Indices<JsonOf<Ref<'a>>>| rtemis_r8::access::Indices {
            seq: PyView(x.seq),
            len: x.len,
        };
        Ok(Sparse {
            shape: s.shape,
            data: PyView(s.data),
            len: s.len,
            indptr: indices(s.indptr),
            indices: indices(s.indices),
        })
    }

    fn table<C: Column>(self, columns: &[C], open: bool) -> Read<Table<'a, Self>> {
        let t = self.0.table(columns, open)?;
        Ok(Table::new(
            t.rows,
            t.columns.into_iter().map(|(k, c)| (k, PyView(c))).collect(),
            t.problems,
        ))
    }

    fn column_kind(self, name: &str, cells: Self) -> Read<ColumnKind> {
        self.0.column_kind(name, cells.0)
    }

    fn table_metadata<C: Column>(
        self,
        columns: &[C],
        table: &Table<'a, Self>,
    ) -> Read<Cow<'a, TableMetadata>> {
        let t = Table::new(
            table.rows,
            table
                .columns
                .iter()
                .map(|(k, c)| (k.clone(), c.0))
                .collect(),
            table.problems.clone(),
        );
        self.0.table_metadata(columns, &t)
    }

    /// A dictionary keeps the order of its insertions, which is the order of
    /// the extra columns where no `$order` states it.
    fn column_order(self, extra: &[Cow<'a, str>]) -> Vec<Form> {
        let stated = self.at().and_then(|n| n.get("$order")).is_some();
        let mut problems = self.0.column_order(extra);
        problems.retain(|f| stated || f.code != "column_order");
        problems
    }

    fn row(self, i: usize) -> Self {
        PyView(self.0.row(i))
    }

    fn record(self, name: &QualifiedName) -> Read<()> {
        self.0.record(name)
    }

    fn member(self, name: &str) -> Self {
        PyView(self.0.member(name))
    }

    fn member_at(self, index: usize, name: &str) -> Self {
        match self.at() {
            Some(Ref::Node(Node::Dict(m))) => match m.get(index) {
                Some((k, x)) if **k == *name => PyView(JsonOf::V(Ref::Node(x))),
                _ => self.member(name),
            },
            _ => self.member(name),
        }
    }

    fn members(self) -> Vec<Cow<'a, str>> {
        self.0.members()
    }

    /// The keys of a dictionary are compared where Python holds them.
    fn members_in_order(self, fields: &[FieldDef]) -> bool {
        match self.at() {
            Some(Ref::Node(Node::Dict(m))) => {
                m.len() <= fields.len()
                    && m.iter()
                        .zip(fields)
                        .all(|((k, _), f)| **k == *f.name.as_str())
            }
            _ => true,
        }
    }

    fn variant(self, name: &QualifiedName, def: &EnumDef) -> Read<Cow<'a, str>> {
        self.0.variant(name, def)
    }

    fn implementor(
        self,
        r#trait: &QualifiedName,
        lookup: &dyn TypeLookup,
    ) -> Result<(QualifiedName, Option<String>), Unnamed> {
        Json::new(&self.texts()).implementor(r#trait, lookup)
    }

    fn value_type_name(self) -> Result<(QualifiedName, Option<String>), Unnamed> {
        Json::new(&self.texts()).value_type_name()
    }

    fn same(self, other: Self) -> bool {
        self.0.same(other.0)
    }

    fn to_value(self, ft: &FieldType, lookup: &dyn TypeLookup) -> Value {
        self.0.to_value(ft, lookup)
    }
}
