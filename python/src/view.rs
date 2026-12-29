//! The value-access trait over a captured Python value ([`crate::capture`]).
//!
//! [`Ref`] is a node of the tree, or a cell of an array, read as the JSON node
//! of the same shape, so `rtemis_r8::access::JsonOf` reads the containers;
//! [`PyView`] reads the leaves from Python's own objects: dates, date-times,
//! bytes, and arrays.

use std::borrow::Cow;
use std::sync::Arc;

use rtemis_r8::access::{
    Access, Dense, Dimnames, Factor, Form, HostZone, JsonOf, Names, Node as JsonNode, Read,
    SemiNode, Sparse, Storage, Table, Unnamed, integer_of_double, out_of_range, zone_in_value,
};
use rtemis_r8::ir::{Column, EnumDef, FieldDef, FieldType};
use rtemis_r8::metadata::{ColumnKind, TableMetadata};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::{Problem, ValueForm, ValueKind};
use rtemis_r8::rules::{Shown, TypeLookup};
use rtemis_r8::value::{Cell, OwnedDirectory, OwnedFile, not_a_file};

use crate::capture::{Array, Cells, Node, Zone};

/// The largest magnitude up to which a double holds every whole number.
const EXACT: i64 = 1 << 53;

/// A node of the tree, or a cell of an array.
#[derive(Debug, Clone, Copy)]
pub enum Ref<'a> {
    /// A node.
    Node(&'a Node),
    /// Cell `i` of an array, in column-major order.
    Cell(&'a Array, usize),
    /// A list of labels, whose items that are `NaN` read as `r8.missing`.
    Labels(&'a [Node]),
}

/// `r8.missing`, which a `NaN` among labels reads as.
const MISSING: &Node = &Node::Missing;

impl<'a> Ref<'a> {
    /// Runs `f` on the node, or on the cell as a node.
    fn read<T>(self, f: impl FnOnce(&Node) -> T) -> T {
        match self {
            Ref::Node(n) => f(n),
            Ref::Cell(a, i) => f(&a.cell(i).unwrap_or(Node::None)),
            // The reader of a factor asks a list for its items alone.
            Ref::Labels(_) => f(&Node::List(Vec::new())),
        }
    }

    fn array(self) -> Option<&'a Array> {
        match self {
            Ref::Node(Node::Array(a)) => Some(a),
            _ => None,
        }
    }
}

/// What a node is, in Python's terms, for a message.
fn kind(n: &Node) -> Shown {
    Shown::Kind(match n {
        Node::None => "`None`".into(),
        Node::Missing => return Shown::Missing,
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
                Cells::Int32(_) | Cells::Integers(_) | Cells::Unsigned(_) => "integers",
                Cells::Bools(_) => "booleans",
            };
            match a.shape.len() {
                1 => format!("an array of {of}"),
                n => format!("an array of {of} of {n} dimensions"),
            }
        }
        Node::Surrogate => "a `str` that holds a lone surrogate".into(),
        Node::Held(Cell::Value(x)) => {
            return Shown::Class(x.value_type().name().name.to_string());
        }
        Node::Held(Cell::File(_)) => return Shown::Class("File".into()),
        Node::Held(Cell::Directory(_)) => return Shown::Class("Directory".into()),
        Node::Held(_) => return Shown::Class("Vec".into()),
        Node::Other(class, None) => return Shown::Class(class.clone()),
        Node::Other(class, Some(cells)) => {
            return Shown::Cells(Box::new([class.clone(), cells.clone()]));
        }
    })
}

/// `cells -> (the kinds of a column's cells, what was given)`: the refusal of a list whose
/// first cell that is not absent has no kind of a column; `None` for a list of `None` alone
/// and for another object.
pub(crate) fn without_kind(n: &Node) -> Option<Form> {
    let Node::List(items) = n else {
        return None;
    };
    let class = match items.iter().find(|n| !n.is_missing_item())? {
        Node::Bytes(_) => "bytes".to_string(),
        Node::List(_) => "list".to_string(),
        Node::Dict(_) => "dict".to_string(),
        Node::Other(class, _) => class.clone(),
        x => match kind(x) {
            Shown::Class(class) => class,
            _ => "ndarray".to_string(),
        },
    };
    let found = Shown::Cells(Box::new(["list".to_string(), class]));
    let python = Some(ValueForm::Python);
    Some(Form::mismatch_shown(ValueKind::Cells, python, found))
}

impl<'a> JsonNode<'a> for Ref<'a> {
    fn is_null(self) -> bool {
        self.read(|n| matches!(n, Node::None | Node::Missing))
    }
    fn as_bool(self) -> Option<bool> {
        self.read(|n| match n {
            Node::Bool(b) => Some(*b),
            _ => None,
        })
    }
    /// The number as a double where a double holds it exactly: an `int` of
    /// a larger magnitude than [`EXACT`] reads as no number.
    fn number(self) -> Option<f64> {
        self.read(|n| match n {
            Node::Int(i) => exact(*i).then_some(*i as f64),
            Node::BigInt(i) => i.double,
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
    fn as_i64(self) -> Option<i64> {
        self.read(|n| match n {
            Node::Int(i) => Some(*i),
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
            Ref::Labels(v) => Some(v.len()),
            Ref::Node(Node::Array(a)) if a.shape.len() == 1 => Some(a.len),
            _ => None,
        }
    }
    fn item(self, i: usize) -> Option<Self> {
        match self {
            Ref::Node(Node::List(v)) => v.get(i).map(Ref::Node),
            Ref::Labels(v) => v
                .get(i)
                .map(|n| Ref::Node(if n.is_nan() { MISSING } else { n })),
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
            Node::None | Node::Missing => "null",
            Node::Bool(_) => "a logical",
            Node::Int(_) | Node::BigInt(..) | Node::Float(_) => "a number",
            Node::Str(_) => "a string",
            Node::Date(_) => "a date",
            Node::Instant(..) => "a date-time",
            Node::Civil(_) => "a civil date-time",
            Node::Bytes(_) => "bytes",
            Node::List(_) | Node::Array(_) => "an array",
            Node::Dict(_) => "an object",
            Node::Surrogate | Node::Held(_) | Node::Other(..) => "an object of another class",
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
}

/// A handle into a captured value.
#[derive(Debug, Clone, Copy)]
pub struct PyView<'a>(JsonOf<Ref<'a>>);

/// How a message states a missing value that a field is given: a `NaN` as itself.
fn shown_missing(n: &Node) -> Shown {
    match n {
        Node::Float(x) => Shown::number(*x),
        _ => Shown::Missing,
    }
}

/// The zone of an aware `datetime`; `None` for another object.
fn zone_of(n: &Node) -> Option<HostZone<'_>> {
    match n {
        Node::Instant(_, Zone::Utc) => Some(HostZone::Utc),
        Node::Instant(_, Zone::Named(z) | Zone::Unnamed(z)) => {
            Some(HostZone::Named(Cow::Borrowed(z.as_str())))
        }
        _ => None,
    }
}

impl<'a> PyView<'a> {
    /// A handle to the value of the tree `n`.
    pub fn new(n: &'a Node) -> Self {
        PyView(JsonOf::of(Ref::Node(n)))
    }

    /// The value of the core that the node holds.
    pub fn held(self) -> Option<&'a Cell> {
        match self.at() {
            Some(Ref::Node(Node::Held(x))) => Some(x),
            _ => None,
        }
    }

    /// The storage of an array, and of an `int` or a `float`, or a list of them, by
    /// the rule of a call that makes a value: doubles where one is a `float`, and
    /// otherwise none. The labels of a list, stored as levels where a factor takes them, are
    /// texts.
    pub fn storage_of_objects(self) -> Option<Storage> {
        let is_float = |n: &Node| matches!(n, Node::Float(_)) && !n.is_nan();
        let any = match self.at()? {
            Ref::Node(Node::Array(_)) => return self.storage(),
            Ref::Node(Node::List(v)) => {
                if let Some(Node::Str(_)) = v.iter().find(|n| !n.is_missing_item()) {
                    return Some(Storage::Atomic);
                }
                v.iter().any(is_float)
            }
            Ref::Node(n) => is_float(n),
            Ref::Cell(..) | Ref::Labels(_) => return None,
        };
        any.then_some(Storage::Doubles)
    }

    /// The node that the handle names; `None` for an omitted member and for a
    /// row.
    fn at(self) -> Option<Ref<'a>> {
        match self.0 {
            JsonOf::V(n) | JsonOf::Column(n, _) | JsonOf::Instants(n, _) => Some(n),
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

    /// `type_mismatch`: the object is not of the kind `want`, named in
    /// Python's words.
    pub fn mismatch(self, want: ValueKind) -> Form {
        if self.is_missing_member()
            && let Some(ty) = scalar_of(want)
        {
            return Form::missing_value(&ty, self.read(shown_missing));
        }
        Form::mismatch_shown(want, Some(ValueForm::Python), self.read(kind))
    }

    /// `type_mismatch`: the object is no value of `ty`, the type of a file or of a
    /// directory. The refusal of a `str` suggests the call that reads it as a path.
    fn no_file(self, ty: &FieldType) -> Form {
        let text = self.character().ok();
        let found = match &text {
            Some(t) => Shown::string(t),
            None => self.read(kind),
        };
        not_a_file(ty, text.as_deref(), found)
    }

    /// Whether the handle names `r8.missing` or a `NaN`, and no item of a sequence.
    fn is_missing_member(self) -> bool {
        matches!(self.0, JsonOf::V(Ref::Node(n)) if matches!(n, Node::Missing) || n.is_nan())
    }

    /// Whether the object is a list or a tuple.
    pub fn is_list(self) -> bool {
        self.read(|n| matches!(n, Node::List(_)))
    }

    /// `type_mismatch`: the object is no value of the class `name`.
    pub fn not_value_of(self, name: &QualifiedName) -> Form {
        let value = Problem::ValueOf {
            of: name.clone(),
            form: None,
            relation: None,
        };
        Form::type_mismatch(value, Some(self.read(kind)))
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
            (false, _) => Err(self.mismatch(ValueKind::DenseItems)),
            (_, Some(n)) if n != a.shape.len() => {
                Err(self.mismatch(ValueKind::DenseDims(u32::try_from(n).unwrap_or(u32::MAX))))
            }
            _ => Ok(()),
        }
    }
}

/// The names of the dimensions of a matrix or an array of the JSON form.
fn dimnames<'a>(names: Dimnames<JsonOf<Ref<'a>>>) -> Dimnames<PyView<'a>> {
    names
        .into_iter()
        .map(|n| {
            n.map(|n| Names {
                seq: PyView(n.seq),
                len: n.len,
            })
        })
        .collect()
}

/// The scalar type of the kind `want`; `None` for another kind.
fn scalar_of(want: ValueKind) -> Option<FieldType> {
    Some(match want {
        ValueKind::Logical => FieldType::Logical,
        ValueKind::Integer => FieldType::Integer(Default::default()),
        ValueKind::Double => FieldType::Double(Default::default()),
        ValueKind::Character => FieldType::Character(Default::default()),
        ValueKind::Date => FieldType::Date,
        ValueKind::DATETIME => FieldType::PosixctOpen {
            round_to_microsecond: false,
        },
        ValueKind::CIVIL_DATETIME => FieldType::CivilDatetime,
        _ => return None,
    })
}

/// Whether a double holds the whole number `i` exactly.
fn exact(i: i64) -> bool {
    (-EXACT..=EXACT).contains(&i) || (i as f64) as i128 == i128::from(i)
}

/// The problem of an `int` that a double does not hold.
fn not_exact(found: &Shown) -> Form {
    let number = match found {
        Shown::Number(digits) => digits.clone(),
        _ => found.neutral_phrase().unwrap_or_default(),
    };
    Form::not_exact(&number)
}

/// `not_utf8`: a `str` without UTF-8 text.
fn not_utf8() -> Form {
    Form::new(
        "not_utf8",
        "the `str` holds a lone surrogate, a code point that UTF-8 text does not hold",
    )
}

/// `not_semi_structured`: a node outside the seven kinds of `type_semi_structured()`.
fn not_semi_structured(n: &Node) -> Form {
    Form::problem(
        "not_semi_structured",
        Problem::semi_structured(
            "a semi-structured value: `None`, a `bool`, an `int`, a finite `float`, a `str`, or a `list` or a `dict` of semi-structured values",
            false,
        ),
        Some(kind(n)),
    )
}

impl<'a> Access<'a> for PyView<'a> {
    /// Python counts positions from 0.
    const POSITION_BASE: i64 = 0;

    /// `r8.missing` and a `NaN` are absent as items of a sequence ([`Access::item`]). A
    /// member that is one of them is present: the missing value of a scalar type
    /// ([`Access::is_null_of`]), which another type refuses.
    fn is_absent(self) -> bool {
        let is_item = matches!(self.0, JsonOf::Cell(..));
        !self.is_missing_member() && (self.0.is_absent() || is_item && self.read(Node::is_nan))
    }

    /// `r8.missing` is the missing value of the option of a scalar type alone; that of
    /// another option is `None`. A `NaN` is one where the type is no double, which holds
    /// it with its reason.
    fn is_null_of(self, inner: &FieldType) -> bool {
        self.read(|n| match n {
            Node::Missing | Node::Float(_) => n.is_missing_of(inner),
            _ => self.is_absent(),
        })
    }

    fn is_omitted(self) -> bool {
        self.0.is_omitted()
    }

    fn logical(self) -> Read<bool> {
        self.read(|n| match n {
            Node::Bool(b) => Ok(*b),
            _ => Err(self.mismatch(ValueKind::Logical)),
        })
    }

    /// An `int`, or a `float` of a whole number, whose storage the validator
    /// reports. A number beyond `i64` is `out_of_range`, shown as Python holds
    /// it.
    fn integer(self) -> Read<i64> {
        self.read(|n| match n {
            Node::Int(i) => Ok(*i),
            Node::BigInt(i) => Err(out_of_range(i.shown())),
            Node::Float(x) if !x.is_nan() => integer_of_double(*x),
            _ => Err(self.mismatch(ValueKind::Integer)),
        })
    }

    fn double(self) -> Read<f64> {
        self.read(|n| match n {
            Node::Float(x) => Ok(*x),
            Node::Int(i) if exact(*i) => Ok(*i as f64),
            Node::Int(i) => Err(not_exact(&Shown::Number(i.to_string()))),
            Node::BigInt(i) => i.double.ok_or_else(|| not_exact(&i.shown())),
            _ => Err(self.mismatch(ValueKind::Double)),
        })
    }

    fn character(self) -> Read<Cow<'a, str>> {
        match self.at() {
            Some(Ref::Node(Node::Surrogate)) => Err(not_utf8()),
            at => at
                .and_then(JsonNode::as_str)
                .map(Cow::Borrowed)
                .ok_or_else(|| self.mismatch(ValueKind::Character)),
        }
    }

    fn date(self) -> Read<i64> {
        self.read(|n| match n {
            Node::Date(d) => Ok(*d),
            _ => Err(self.mismatch(ValueKind::Date)),
        })
    }

    fn datetime(self) -> Read<i64> {
        self.read(|n| match n {
            Node::Instant(m, _) => Ok(*m),
            _ => Err(self.mismatch(ValueKind::DATETIME)),
        })
    }

    fn civil_datetime(self) -> Read<i64> {
        self.read(|n| match n {
            Node::Civil(m) => Ok(*m),
            _ => Err(self.mismatch(ValueKind::CIVIL_DATETIME)),
        })
    }

    /// The zone of an aware `datetime`, and of a list the zone of its first.
    fn datetime_zone(self) -> Option<HostZone<'a>> {
        match self.at()? {
            Ref::Node(Node::List(v)) => v.iter().find_map(zone_of),
            Ref::Node(n) => zone_of(n),
            Ref::Cell(..) | Ref::Labels(_) => None,
        }
    }

    fn has_several_zones(self) -> bool {
        let Some(Ref::Node(Node::List(v))) = self.at() else {
            return false;
        };
        let mut zones = v.iter().filter_map(zone_of);
        let first = zones.next();
        zones.any(|z| Some(z) != first)
    }

    fn raw(self) -> Read<()> {
        self.bytes().map(|_| ())
    }

    fn bytes(self) -> Read<Cow<'a, [u8]>> {
        match self.at() {
            Some(Ref::Node(Node::Bytes(b))) => Ok(Cow::Borrowed(b)),
            _ => Err(self.mismatch(ValueKind::Raw)),
        }
    }

    /// A node of a value of `type_semi_structured()`: `None`; a `bool`, read before
    /// `int`; an `int` of R8's integers; a finite `float`; a `str`; a `list`
    /// or a `tuple`; and a `dict`, a map, its keys in any order. An omitted
    /// member reads as `None`. An `int` beyond R8's integers is refused
    /// (`out_of_range`), and another object as `not_semi_structured`.
    fn semi_structured(self) -> Read<SemiNode<'a, Self>> {
        let n = match self.at() {
            None => return Ok(SemiNode::Null),
            Some(Ref::Node(n)) => n,
            Some(r @ (Ref::Cell(..) | Ref::Labels(_))) => return Err(r.read(not_semi_structured)),
        };
        Ok(match n {
            Node::None => SemiNode::Null,
            Node::Bool(b) => SemiNode::Logical(*b),
            Node::Int(i) => match i32::try_from(*i) {
                Ok(x) if x != i32::MIN => SemiNode::Integer(x),
                _ => return Err(out_of_range(Shown::Number(i.to_string()))),
            },
            Node::BigInt(i) => return Err(out_of_range(i.shown())),
            Node::Float(x) if x.is_finite() => SemiNode::Double(*x),
            Node::Str(s) => SemiNode::Character(Cow::Borrowed(&**s)),
            Node::Surrogate => return Err(not_utf8()),
            Node::List(v) => SemiNode::List(v.len()),
            Node::Dict(m) => SemiNode::Map(
                m.iter()
                    .map(|(k, x)| (Cow::Borrowed(&**k), PyView(JsonOf::V(Ref::Node(x)))))
                    .collect(),
            ),
            other => return Err(not_semi_structured(other)),
        })
    }

    fn file(self, ty: &FieldType) -> Read<Arc<OwnedFile>> {
        match self.held() {
            Some(Cell::File(x)) => Ok(x.clone()),
            _ => Err(self.no_file(ty)),
        }
    }

    fn directory(self, ty: &FieldType) -> Read<Arc<OwnedDirectory>> {
        match self.held() {
            Some(Cell::Directory(x)) => Ok(x.clone()),
            _ => Err(self.no_file(ty)),
        }
    }

    /// A host-only value is an object of a class of R.
    fn host_class(self, host: &str, class: &str, _package: Option<&str>) -> Read<()> {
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
            .ok_or_else(|| self.mismatch(ValueKind::Vec))
    }

    fn item(self, i: usize) -> Self {
        let Some(of) = self.at() else {
            return PyView(JsonOf::Missing);
        };
        PyView(match of.item(i) {
            Some(x) if x.read(|n| matches!(n, Node::Missing) || n.is_nan()) => JsonOf::Cell(of, i),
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
                if x.read(Node::is_nan) {
                    Ok(Some(f64::NAN))
                } else if x.is_absent() {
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

    fn count_nan_as_missing(self, ty: &FieldType, _n: usize) -> usize {
        if matches!(ty, FieldType::Double(_)) {
            return 0;
        }
        match self.at() {
            Some(Ref::Node(Node::List(v))) => v.iter().filter(|n| n.is_nan()).count(),
            Some(Ref::Node(Node::Array(a))) => a
                .f64s()
                .map_or(0, |x| x.iter().filter(|x| x.is_nan()).count()),
            Some(x) => usize::from(x.read(Node::is_nan)),
            None => 0,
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
                Cells::Int32(_) | Cells::Integers(_) | Cells::Unsigned(_) => {
                    Some(Storage::Integers)
                }
                Cells::Bools(_) => None,
            },
            Ref::Node(Node::List(v)) => {
                let mut held = v.iter().filter(|n| !n.is_missing_item()).map(of);
                let first = held.next()??;
                held.all(|s| s == Some(first)).then_some(first)
            }
            Ref::Node(n) => of(n),
            Ref::Cell(..) | Ref::Labels(_) => None,
        }
    }

    /// A map: a dictionary, for a map whose order is part of its value too,
    /// since a dictionary keeps the order of its insertions.
    fn map(self, _value: &FieldType, ordered: bool) -> Read<usize> {
        match self.at() {
            Some(Ref::Node(Node::Dict(m))) => Ok(m.len()),
            Some(Ref::Node(Node::List(v))) if ordered => Ok(v.len()),
            _ => Err(self.mismatch(ValueKind::Map { ordered })),
        }
    }

    fn each_entry(
        self,
        value: &FieldType,
        ordered: bool,
        mut f: impl FnMut(usize, Read<(Cow<'a, str>, Self)>),
    ) {
        let value = zone_in_value(value);
        self.0
            .each_entry(&value, ordered, |i, e| f(i, e.map(|(k, x)| (k, PyView(x)))));
    }

    fn factor(self, declared: Option<&[Box<str>]>, ordered: bool) -> Read<Factor<'a, Self>> {
        let of = match self.at() {
            Some(Ref::Node(Node::List(v))) if v.iter().any(Node::is_nan) => {
                JsonOf::V(Ref::Labels(v))
            }
            _ => self.0,
        };
        let f = of.factor(declared, ordered)?;
        // An item that is no label is named in Python's words.
        let own = |e: Form| {
            let at = e.suffix.strip_prefix('/').and_then(|i| i.parse().ok());
            let is_text = |n: &Node| matches!(n, Node::Str(_)) || n.is_missing_item();
            match at.map(|i| self.item(i)) {
                Some(item) if !item.read(is_text) => item.mismatch(ValueKind::Level).at(e.suffix),
                _ => e,
            }
        };
        let problems = f.problems.into_iter().map(own).collect();
        Ok(Factor {
            levels: f.levels,
            codes: match f.codes {
                rtemis_r8::access::Codes::Host(a, n) => {
                    rtemis_r8::access::Codes::Host(PyView(a), n)
                }
                rtemis_r8::access::Codes::Owned(v) => rtemis_r8::access::Codes::Owned(v),
            },
            problems,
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
        let d = self.0.dense(&zone_in_value(element))?;
        PyView(d.data).fits(element, Some(1))?;
        Ok(Dense {
            shape: d.shape,
            data: PyView(d.data),
            dimnames: d.dimnames.map(dimnames),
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
            dimnames: s.dimnames.map(dimnames),
            problems: s.problems,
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
        self.0.implementor(r#trait, lookup)
    }

    fn value_type_name(self) -> Result<(QualifiedName, Option<String>), Unnamed> {
        self.0.value_type_name()
    }

    fn same(self, other: Self) -> bool {
        self.0.same(other.0)
    }
}
