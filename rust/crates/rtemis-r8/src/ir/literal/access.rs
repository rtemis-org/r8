//! The value-access trait over a literal: [`LiteralRef`] reads a [`Literal`]
//! as every reader of the core reads a host's value.

use std::borrow::Cow;

use super::json::zone_of;
use super::{Literal, VariantValue};
use crate::access::{
    Access, Codes, Dense, Factor, Form, HostZone, MISSING_CODE, Names, Read, SemiNode, Sparse,
    Table, Unnamed,
};
use crate::ir::{EnumDef, FieldType, VariantKind};
use crate::metadata::ColumnKind;
use crate::name::QualifiedName;
use crate::problem::{ValueForm, ValueKind};
use crate::rules::{Shown, TypeLookup};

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

    /// `type_mismatch`: the literal is not of the kind `want`, named in R8's
    /// words.
    fn mismatch(self, want: ValueKind) -> Form {
        Form::mismatch(want, Some(ValueForm::Literal), self.kind())
    }

    /// `type_mismatch`: no literal is a file or a directory, one of which `ty` takes.
    fn no_file(self, ty: &FieldType) -> Form {
        let text = match self {
            LiteralRef::Of(Literal::Character(s)) => Some(&**s),
            _ => None,
        };
        let found = match text {
            Some(t) => Shown::string(t),
            None => Shown::Kind(self.kind().to_string()),
        };
        crate::file_value::not_a_file(ty, text, found)
    }
}

impl<'a> Access<'a> for LiteralRef<'a> {
    const POSITION_BASE: i64 = 0;

    fn is_absent(self) -> bool {
        match self {
            LiteralRef::Of(l) => !l.is_value(),
            LiteralRef::Items(_) => false,
            LiteralRef::Omitted => true,
        }
    }

    fn is_absent_of(self, _: &FieldType) -> bool {
        matches!(self, LiteralRef::Of(Literal::Null) | LiteralRef::Omitted)
    }

    fn is_null_of(self, _: &FieldType) -> bool {
        matches!(self, LiteralRef::Of(Literal::Missing))
    }

    fn is_omitted(self) -> bool {
        matches!(self, LiteralRef::Omitted)
    }

    fn logical(self) -> Read<bool> {
        match self {
            LiteralRef::Of(Literal::Logical(b)) => Ok(*b),
            _ => Err(self.mismatch(ValueKind::Logical)),
        }
    }

    fn integer(self) -> Read<i64> {
        match self {
            LiteralRef::Of(Literal::Integer(x)) => Ok(i64::from(*x)),
            _ => Err(self.mismatch(ValueKind::Integer)),
        }
    }

    fn double(self) -> Read<f64> {
        match self {
            LiteralRef::Of(Literal::Double(d)) => Ok(d.get()),
            _ => Err(self.mismatch(ValueKind::Double)),
        }
    }

    fn character(self) -> Read<Cow<'a, str>> {
        match self {
            LiteralRef::Of(Literal::Character(s)) => Ok(Cow::Borrowed(s)),
            _ => Err(self.mismatch(ValueKind::Character)),
        }
    }

    fn date(self) -> Read<i64> {
        match self {
            LiteralRef::Of(Literal::Date(d)) => Ok(i64::from(*d)),
            _ => Err(self.mismatch(ValueKind::Date)),
        }
    }

    fn datetime(self) -> Read<i64> {
        match self {
            LiteralRef::Of(Literal::Datetime { micros, .. }) => Ok(*micros),
            _ => Err(self.mismatch(ValueKind::DATETIME)),
        }
    }

    fn civil_datetime(self) -> Read<i64> {
        match self {
            LiteralRef::Of(Literal::CivilDatetime(m)) => Ok(*m),
            _ => Err(self.mismatch(ValueKind::CIVIL_DATETIME)),
        }
    }

    /// The zone that a date-time of `type_posixct_open()` states; `None` for
    /// an unset zone and for a date-time of `type_posixct()`, whose zone is
    /// its type's. Several date-times state the zone of the first that has one.
    fn datetime_zone(self) -> Option<HostZone<'a>> {
        let zone = match self {
            LiteralRef::Of(Literal::Map(m)) => zone_of(m.iter().map(|(_, x)| x)),
            LiteralRef::Of(l @ Literal::Datetime { .. }) => zone_of(std::iter::once(l)),
            _ => zone_of(self.items()?.iter()),
        }?;
        Some(HostZone::Named(Cow::Borrowed(zone)))
    }

    fn raw(self) -> Read<()> {
        self.bytes().map(|_| ())
    }

    fn bytes(self) -> Read<Cow<'a, [u8]>> {
        match self {
            LiteralRef::Of(Literal::Raw(b)) => Ok(Cow::Borrowed(b)),
            _ => Err(self.mismatch(ValueKind::Raw)),
        }
    }

    fn file(self, ty: &FieldType) -> Read<std::sync::Arc<crate::file_value::OwnedFile>> {
        Err(self.no_file(ty))
    }

    fn directory(self, ty: &FieldType) -> Read<std::sync::Arc<crate::file_value::OwnedDirectory>> {
        Err(self.no_file(ty))
    }

    /// A literal of the seven kinds; an omitted member reads as null.
    fn semi_structured(self) -> Read<SemiNode<'a, Self>> {
        match self.literal() {
            Some(l) => crate::semi_structured::literal_node(l, LiteralRef::Of),
            None => Ok(SemiNode::Null),
        }
    }

    fn host_class(self, _host: &str, _class: &str, _package: Option<&str>) -> Read<()> {
        Err(Form::new(
            "host_only",
            "a literal holds no host-only value; the member must be null or omitted",
        ))
    }

    fn vec(self, _element: &FieldType) -> Read<usize> {
        self.items()
            .map(<[Literal]>::len)
            .ok_or_else(|| self.mismatch(ValueKind::Vec))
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
            _ => Err(self.mismatch(ValueKind::Map { ordered: false })),
        }
    }

    fn each_entry(
        self,
        _value: &FieldType,
        _ordered: bool,
        mut f: impl FnMut(usize, Read<(Cow<'a, str>, Self)>),
    ) {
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
                        Literal::Null | Literal::Missing => codes.push(MISSING_CODE),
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
                            problems.push(
                                Form::mismatch(
                                    ValueKind::Level,
                                    Some(ValueForm::Literal),
                                    other.kind(),
                                )
                                .at(format!("/{i}")),
                            );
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
            _ => Err(self.mismatch(ValueKind::Factor { ordered: None })),
        }
    }

    fn dense(self, _element: &FieldType) -> Read<Dense<Self>> {
        let LiteralRef::Of(Literal::Dense {
            shape,
            data,
            dimnames,
        }) = self
        else {
            return Err(self.mismatch(ValueKind::Dense));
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
        Err(self.mismatch(ValueKind::Sparse))
    }

    fn table<C: crate::ir::Column>(self, _columns: &[C], _open: bool) -> Read<Table<'a, Self>> {
        Err(self.mismatch(ValueKind::Table))
    }

    /// The kind of the first item of `cells` that is present, which a constant
    /// of a workflow states ([`crate::ir::build::constant_type`]).
    fn column_kind(self, name: &str, cells: Self) -> Read<ColumnKind> {
        let items = cells.items().or(cells.literal().map(std::slice::from_ref));
        let kind = (items.unwrap_or_default().iter()).find_map(|l| match l {
            Literal::Logical(_) => Some(ColumnKind::Logical),
            Literal::Integer(_) => Some(ColumnKind::Integer),
            Literal::Double(_) => Some(ColumnKind::Double),
            Literal::Character(_) => Some(ColumnKind::Character),
            Literal::Date(_) => Some(ColumnKind::Date),
            Literal::Datetime { .. } => Some(ColumnKind::DateTime),
            Literal::CivilDatetime(_) => Some(ColumnKind::CivilDatetime),
            _ => None,
        });
        if let Some(kind) = kind {
            return Ok(kind);
        }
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
            _ => Err(self.mismatch(ValueKind::Record)),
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

    fn is_member_order_required(self) -> bool {
        true
    }

    /// The variant of a [`Literal::Variant`], whose payload is of its
    /// declared kind: a unit variant holds no member, a struct variant its
    /// fields, and a newtype variant its struct's. A variant that `def` does
    /// not declare is the validator's to refuse.
    fn variant(self, name: &QualifiedName, def: &EnumDef) -> Read<Cow<'a, str>> {
        match self.inner() {
            Some(Literal::Variant { name: v, value }) => {
                let declared = def.variants.iter().find(|d| d.name.as_str() == &**v);
                if let Some(d) = declared {
                    let kind = |k: &VariantKind| match k {
                        VariantKind::Unit => "unit",
                        VariantKind::Struct { .. } => "struct",
                        VariantKind::Newtype { .. } => "newtype",
                    };
                    let held = match value {
                        VariantValue::Unit => "unit",
                        VariantValue::Struct(_) => "struct",
                        VariantValue::Newtype(_) => "newtype",
                    };
                    if kind(&d.kind) != held {
                        return Err(Form::new(
                            "type_mismatch",
                            format!(
                                "the variant `{v}` of `{name}` is a {} variant, and the value holds the payload of a {held} variant",
                                kind(&d.kind)
                            ),
                        ));
                    }
                }
                Ok(Cow::Borrowed(v))
            }
            _ => Err(Form::problem(
                "type_mismatch",
                crate::problem::Problem::ValueOf {
                    of: name.clone(),
                    form: Some(ValueForm::Literal),
                    relation: None,
                },
                Some(crate::rules::Shown::Kind(self.kind().to_string())),
            )),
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
}
