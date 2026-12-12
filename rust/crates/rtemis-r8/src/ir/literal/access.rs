//! The value-access trait over a literal: [`LiteralRef`] reads a [`Literal`]
//! as every reader of the core reads a host's value.

use std::borrow::Cow;

use super::Literal;
use crate::access::{
    Access, Codes, Dense, Factor, Form, HostZone, JsonForm, JsonStep, MISSING_CODE, Names, Read,
    Sparse, Table, Unnamed, too_deep,
};
use crate::ir::{EnumDef, FieldType};
use crate::metadata::ColumnKind;
use crate::name::QualifiedName;
use crate::rules::TypeLookup;

/// A handle into a [`Literal`] for the value-access trait
/// ([`crate::access::Access`]), so that validation, the hash, equality, and
/// the `.r8d` writer read a literal as they read a host's value. A handle
/// that names a member that its record does not hold is valid and reports
/// [`Access::is_omitted`].
#[derive(Debug, Clone, Copy)]
pub enum LiteralRef<'a> {
    /// A literal.
    Of(&'a Literal),
    /// The items of a dense matrix, a sequence handle over them.
    Items(&'a [Literal]),
    /// A member that its record does not hold, an item beyond its sequence,
    /// or a row of a table, which a literal does not hold.
    Omitted,
}

impl<'a> LiteralRef<'a> {
    /// The handle of `l`.
    pub fn new(l: &'a Literal) -> Self {
        LiteralRef::Of(l)
    }

    /// The literal the handle names, through the value of a `dyn()` or a
    /// `subtype()`; `None` for the items of a matrix and an omitted member.
    fn inner(self) -> Option<&'a Literal> {
        match self {
            LiteralRef::Of(Literal::Concrete { value, .. }) => LiteralRef::Of(value).inner(),
            LiteralRef::Of(l) => Some(l),
            _ => None,
        }
    }

    /// The literal the handle names, `None` for the items of a matrix and an
    /// omitted member.
    pub fn literal(self) -> Option<&'a Literal> {
        match self {
            LiteralRef::Of(l) => Some(l),
            _ => None,
        }
    }

    /// The items of a sequence: a list, or the items of a matrix.
    fn items(self) -> Option<&'a [Literal]> {
        match self {
            LiteralRef::Of(Literal::List(xs)) => Some(xs),
            LiteralRef::Items(xs) => Some(xs),
            _ => None,
        }
    }

    /// The members of a record or of a variant's value.
    fn record_members(self) -> Option<&'a [(Box<str>, Literal)]> {
        match self.inner()? {
            Literal::Record(m) => Some(m),
            Literal::Variant { value, .. } => Some(value.members()),
            _ => None,
        }
    }

    fn kind(self) -> &'static str {
        match self {
            LiteralRef::Of(l) => l.kind(),
            LiteralRef::Items(_) => "a list",
            LiteralRef::Omitted => "null",
        }
    }

    fn mismatch(self, want: &str) -> Form {
        Form::mismatch(want, self.kind())
    }
}

/// The first place within a value of `type_json()` that holds a literal of
/// a kind with a declared type, such as a date, with the problem
/// (`not_json`); and the number of integers it holds, which a value of
/// `type_json()` stores as doubles.
fn json_form(l: &Literal, at: &mut Vec<JsonStep>, form: &mut JsonForm) {
    if form.refused.is_some() {
        return;
    }
    match l {
        Literal::Null | Literal::Logical(_) | Literal::Character(_) => {}
        Literal::Integer(_) => form.integers += 1,
        Literal::Double(d) if d.get().is_finite() => {}
        Literal::List(xs) => {
            for (i, x) in xs.iter().enumerate() {
                at.push(JsonStep::Index(i));
                json_form(x, at, form);
                at.pop();
            }
        }
        Literal::Map(m) => {
            for (k, x) in m.iter() {
                at.push(JsonStep::Name(k.to_string()));
                json_form(x, at, form);
                at.pop();
            }
        }
        Literal::Double(_) => {
            form.refused = Some((
                at.clone(),
                Form::new("not_json", "a NaN or an infinity has no JSON form"),
            ));
        }
        other => {
            form.refused = Some((
                at.clone(),
                Form::new(
                    "not_json",
                    format!("{} has no JSON form of its own", other.kind()),
                ),
            ));
        }
    }
}

/// Whether the lists and maps of a value of `type_json()` nest at most
/// `levels` deep.
fn json_fits(l: &Literal, levels: u32) -> bool {
    match l {
        Literal::List(xs) => levels > 0 && xs.iter().all(|x| json_fits(x, levels - 1)),
        Literal::Map(m) => levels > 0 && m.iter().all(|(_, x)| json_fits(x, levels - 1)),
        _ => true,
    }
}

impl<'a> Access<'a> for LiteralRef<'a> {
    const POSITION_BASE: i64 = 0;

    fn is_absent(self) -> bool {
        matches!(self, LiteralRef::Of(Literal::Null) | LiteralRef::Omitted)
    }

    fn is_omitted(self) -> bool {
        matches!(self, LiteralRef::Omitted)
    }

    fn logical(self) -> Read<bool> {
        match self {
            LiteralRef::Of(Literal::Logical(b)) => Ok(*b),
            _ => Err(self.mismatch("a logical")),
        }
    }

    fn integer(self) -> Read<i64> {
        match self {
            LiteralRef::Of(Literal::Integer(x)) => Ok(i64::from(*x)),
            _ => Err(self.mismatch("an integer")),
        }
    }

    fn double(self) -> Read<f64> {
        match self {
            LiteralRef::Of(Literal::Double(d)) => Ok(d.get()),
            _ => Err(self.mismatch("a double")),
        }
    }

    fn character(self) -> Read<Cow<'a, str>> {
        match self {
            LiteralRef::Of(Literal::Character(s)) => Ok(Cow::Borrowed(s)),
            _ => Err(self.mismatch("a string")),
        }
    }

    fn date(self) -> Read<i64> {
        match self {
            LiteralRef::Of(Literal::Date(d)) => Ok(i64::from(*d)),
            _ => Err(self.mismatch("a date")),
        }
    }

    fn datetime(self) -> Read<i64> {
        match self {
            LiteralRef::Of(Literal::Datetime { micros, .. }) => Ok(*micros),
            _ => Err(self.mismatch("a date-time")),
        }
    }

    fn civil_datetime(self) -> Read<i64> {
        match self {
            LiteralRef::Of(Literal::CivilDatetime(m)) => Ok(*m),
            _ => Err(self.mismatch("a civil date-time")),
        }
    }

    /// The zone that a date-time of `type_posixct_open()` states; `None` for
    /// an unset zone and for a date-time of `type_posixct()`, whose zone is
    /// its type's.
    fn datetime_zone(self) -> Option<HostZone<'a>> {
        match self {
            LiteralRef::Of(Literal::Datetime { zone: Some(z), .. }) => {
                Some(HostZone::Named(Cow::Borrowed(z)))
            }
            _ => None,
        }
    }

    fn raw(self) -> Read<()> {
        self.bytes().map(|_| ())
    }

    fn bytes(self) -> Read<Cow<'a, [u8]>> {
        match self {
            LiteralRef::Of(Literal::Raw(b)) => Ok(Cow::Borrowed(b)),
            _ => Err(self.mismatch("bytes")),
        }
    }

    fn json(self, levels: u32) -> Read<JsonForm> {
        let Some(l) = self.literal() else {
            return Ok(JsonForm::default());
        };
        if !json_fits(l, levels) {
            return Err(too_deep());
        }
        let mut form = JsonForm::default();
        json_form(l, &mut Vec::new(), &mut form);
        Ok(form)
    }

    fn host_class(self, _host: &str, _class: &str) -> Read<()> {
        Err(Form::new(
            "host_only",
            "a literal holds no host-only value; the member is null or omitted",
        ))
    }

    fn vec(self, _element: &FieldType) -> Read<usize> {
        self.items()
            .map(<[Literal]>::len)
            .ok_or_else(|| self.mismatch("a vector"))
    }

    fn item(self, i: usize) -> Self {
        match self.items().and_then(|xs| xs.get(i)) {
            Some(x) => LiteralRef::Of(x),
            None => LiteralRef::Omitted,
        }
    }

    /// `true`: a literal holds the entries of a map in the order that its
    /// type gives them, which the validator checks for a `btree_map()`.
    fn has_ordered_names(self) -> bool {
        true
    }

    fn map(self, _value: &FieldType, _ordered: bool) -> Read<usize> {
        match self {
            LiteralRef::Of(Literal::Map(m)) => Ok(m.len()),
            _ => Err(self.mismatch("a map")),
        }
    }

    fn each_entry(self, mut f: impl FnMut(usize, Read<(Cow<'a, str>, Self)>)) {
        if let LiteralRef::Of(Literal::Map(m)) = self {
            for (i, (k, x)) in m.iter().enumerate() {
                f(i, Ok((Cow::Borrowed(k), LiteralRef::Of(x))));
            }
        }
    }

    /// A factor: the cells of a list of levels, where its type declares
    /// them, which the validator decodes against the declared levels; or a
    /// [`Literal::Factor`], whose levels are its own statement.
    fn factor(self, declared: Option<&[Box<str>]>, _ordered: bool) -> Read<Factor<'a, Self>> {
        match (declared, self) {
            (_, LiteralRef::Of(Literal::Factor { levels, codes })) => Ok(Factor {
                levels: levels.iter().map(|l| Cow::Borrowed(&**l)).collect(),
                codes: Codes::Owned(codes.to_vec()),
                problems: Vec::new(),
                stated: true,
            }),
            (Some(_), LiteralRef::Of(Literal::List(xs))) => {
                let mut levels: Vec<Cow<'a, str>> = Vec::new();
                let mut codes = Vec::with_capacity(xs.len());
                let mut problems = Vec::new();
                for (i, x) in xs.iter().enumerate() {
                    match x {
                        Literal::Null => codes.push(MISSING_CODE),
                        Literal::Character(s) => {
                            let k = match levels.iter().position(|l| l == &**s) {
                                Some(k) => k,
                                None => {
                                    levels.push(Cow::Borrowed(s));
                                    levels.len() - 1
                                }
                            };
                            codes.push(k as i32 + 1);
                        }
                        other => {
                            problems
                                .push(Form::mismatch("a level", other.kind()).at(format!("/{i}")));
                            codes.push(0);
                        }
                    }
                }
                Ok(Factor {
                    levels,
                    codes: Codes::Owned(codes),
                    problems,
                    stated: false,
                })
            }
            _ => Err(self.mismatch("a factor")),
        }
    }

    fn dense(self, _element: &FieldType) -> Read<Dense<Self>> {
        let LiteralRef::Of(Literal::Dense {
            shape,
            data,
            dimnames,
        }) = self
        else {
            return Err(self.mismatch("a matrix"));
        };
        let dimnames = dimnames.as_ref().map(|dn| {
            dn.iter()
                .map(|names| match names {
                    Literal::List(xs) => Some(Names {
                        seq: LiteralRef::Of(names),
                        len: xs.len(),
                    }),
                    _ => None,
                })
                .collect()
        });
        Ok(Dense {
            shape: shape.to_vec(),
            data: LiteralRef::Items(data),
            dimnames,
            len: data.len(),
            problems: Vec::new(),
        })
    }

    fn sparse(self, _element: &FieldType) -> Read<Sparse<Self>> {
        Err(self.mismatch("a sparse matrix"))
    }

    fn table<C: crate::ir::Column>(self, _columns: &[C], _open: bool) -> Read<Table<'a, Self>> {
        Err(self.mismatch("a table"))
    }

    fn column_kind(self, name: &str, _cells: Self) -> Read<ColumnKind> {
        Err(Form::new(
            "column_type",
            format!("a literal holds no table, and no column `{name}`"),
        ))
    }

    fn row(self, _i: usize) -> Self {
        LiteralRef::Omitted
    }

    fn record(self, _name: &QualifiedName) -> Read<()> {
        match self.inner() {
            Some(Literal::Record(_)) => Ok(()),
            _ => Err(self.mismatch("a record")),
        }
    }

    fn member(self, name: &str) -> Self {
        self.record_members()
            .and_then(|m| m.iter().find(|(k, _)| &**k == name))
            .map_or(LiteralRef::Omitted, |(_, x)| LiteralRef::Of(x))
    }

    fn member_at(self, index: usize, name: &str) -> Self {
        // A record holds its members present in declared order, so that the
        // member of a field is at the field's position or before it.
        match self.record_members() {
            Some(m) => match m.get(index) {
                Some((k, x)) if &**k == name => LiteralRef::Of(x),
                _ => m[..index.min(m.len())]
                    .iter()
                    .find(|(k, _)| &**k == name)
                    .map_or(LiteralRef::Omitted, |(_, x)| LiteralRef::Of(x)),
            },
            None => LiteralRef::Omitted,
        }
    }

    fn members(self) -> Vec<Cow<'a, str>> {
        self.record_members()
            .map(|m| m.iter().map(|(k, _)| Cow::Borrowed(&**k)).collect())
            .unwrap_or_default()
    }

    fn variant(self, name: &QualifiedName, _def: &EnumDef) -> Read<Cow<'a, str>> {
        match self.inner() {
            Some(Literal::Variant { name: v, .. }) => Ok(Cow::Borrowed(v)),
            _ => Err(self.mismatch(&format!("a value of `{name}`"))),
        }
    }

    /// The concrete type that a [`Literal::Concrete`] names; a literal holds
    /// no member that names it.
    fn implementor(
        self,
        _trait: &QualifiedName,
        _lookup: &dyn TypeLookup,
    ) -> Result<(QualifiedName, Option<String>), Unnamed> {
        self.value_type_name()
    }

    fn value_type_name(self) -> Result<(QualifiedName, Option<String>), Unnamed> {
        match self {
            LiteralRef::Of(Literal::Concrete { ty, .. }) => Ok((ty.clone(), None)),
            _ => Err(Unnamed::NotValue(self.kind().to_string())),
        }
    }

    fn same(self, other: Self) -> bool {
        match (self, other) {
            (LiteralRef::Of(a), LiteralRef::Of(b)) => std::ptr::eq(a, b),
            _ => false,
        }
    }

    /// Whether the two literals are equal ([`Literal`]'s `==`).
    fn identical(self, other: Self) -> bool {
        match (self, other) {
            (LiteralRef::Of(a), LiteralRef::Of(b)) => a == b,
            (LiteralRef::Items(a), LiteralRef::Items(b)) => a == b,
            (LiteralRef::Omitted, LiteralRef::Omitted) => true,
            _ => false,
        }
    }

    fn to_value(self, ft: &FieldType, lookup: &dyn TypeLookup) -> serde_json::Value {
        super::json::value_of(self, ft, lookup)
    }
}
