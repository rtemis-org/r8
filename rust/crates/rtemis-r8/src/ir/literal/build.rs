//! The builder of a literal by its type: [`Literal::of`] reads a value in any
//! host's form, through the value-access trait, into a [`Literal`].

use super::{Literal, LiteralError, Members, Reason, Step, VariantValue};
use crate::access::{
    Access, HostZone, MISSING_CODE, State, concrete, is_na_real, is_open_instant, state_at,
};
use crate::ir::Double;
use crate::ir::{FieldDef, FieldType, TypeDef, VariantKind};
use crate::name::QualifiedName;
use crate::rules::TypeLookup;
use crate::validate::MAX_NESTING;

/// The greatest magnitude of R8's integers: the domain of `type_integer()`
/// is -2147483647 to 2147483647.
const INTEGER_MAX: i64 = i32::MAX as i64;

impl Literal {
    /// The literal of `node`, a value of the type `ft` in a host's form, read
    /// by the type: a whole number of `type_integer()` or `type_position()`
    /// is a [`Literal::Integer`], a position counted from 0, and a number of
    /// `type_double()` a [`Literal::Double`] ([`Double::value`]); a date, a
    /// date-time, and bytes are read as their type reads them; an absent
    /// value, a missing item, and R's `NA_real_` are [`Literal::Null`]; a
    /// record holds the members present, in declared order; the keys of a
    /// `btree_map()` are sorted in code-point order; and a value of
    /// `type_semi_structured()` holds each number as a double, and the names of each
    /// object in code-point order. `lookup` holds the named types.
    ///
    /// The builder reads what the literal holds and refuses what it would
    /// drop or change: a member that the type does not declare, a key that a
    /// map holds twice, a number outside R8's integers, and the stated zone
    /// of a date-time other than its type's; and a value of a sparse matrix,
    /// a table, or a host-only type, which holds no literal. The constraints
    /// of the type (bounds, patterns, levels, lengths, and rules) are its
    /// validator's checks, which read the literal through
    /// [`super::LiteralRef`].
    pub fn of<'a, A: Access<'a>>(
        node: A,
        ft: &FieldType,
        lookup: &dyn TypeLookup,
    ) -> Result<Literal, LiteralError> {
        Builder {
            lookup,
            depth: 0,
            holders: false,
        }
        .value(ft, node)
    }

    /// [`Literal::of`] of `node`, a value of the named type `ty` given whole,
    /// as a document holds it: the named type at the root is no level of
    /// nesting, as the validator counts levels, so that each value that
    /// validation accepts at the limit converts.
    /// With `holders`, a table or a sparse matrix within a value of
    /// `subtype()` or `dyn()` is [`Reason::HolderMemberTypeUnsupported`], which names
    /// the held value's type and its member.
    pub(crate) fn of_named<'a, A: Access<'a>>(
        node: A,
        ty: &QualifiedName,
        lookup: &dyn TypeLookup,
        holders: bool,
    ) -> Result<Literal, LiteralError> {
        Builder {
            lookup,
            depth: 0,
            holders,
        }
        .named(ty, node, None)
    }
}

/// A walk of a value by its type.
struct Builder<'l> {
    lookup: &'l dyn TypeLookup,
    /// The levels of vectors, maps, and named types around the value read.
    depth: u32,
    /// Whether a table or a sparse matrix within a held value is
    /// [`Reason::HolderMemberTypeUnsupported`].
    holders: bool,
}

/// A whole number of R8's integer domain as an integer literal.
fn integer(x: i64) -> Result<Literal, LiteralError> {
    if (-INTEGER_MAX..=INTEGER_MAX).contains(&x) {
        Ok(Literal::Integer(x as i32))
    } else {
        Err(Reason::IntegerRange(x).into())
    }
}

/// Gives each date-time of `items` that states no zone the one that `v`, their vector or
/// map, states for them all, as R's `POSIXct` does in its `tzone`.
fn in_zone_of<'a, 'l, A: Access<'a>>(items: impl Iterator<Item = &'l mut Literal>, v: A) {
    let mut of = None;
    for x in items {
        if let Literal::Datetime { zone, .. } = x
            && zone.is_none()
        {
            let stated = of.get_or_insert_with(|| v.datetime_zone());
            *zone = stated.as_ref().and_then(HostZone::name).map(Box::from);
        }
    }
}

impl Builder<'_> {
    /// A value of a type whose levels count toward the limit of nesting.
    fn nested(
        &mut self,
        f: impl FnOnce(&mut Self) -> Result<Literal, LiteralError>,
    ) -> Result<Literal, LiteralError> {
        if self.depth >= MAX_NESTING {
            return Err(Reason::TooDeep.into());
        }
        self.depth += 1;
        let out = f(self);
        self.depth -= 1;
        out
    }

    fn value<'a, A: Access<'a>>(&mut self, ft: &FieldType, v: A) -> Result<Literal, LiteralError> {
        match state_at(v, ft) {
            State::Absent => return Ok(Literal::Null),
            State::Missing => return Ok(Literal::Missing),
            State::Value => {}
        }
        let lookup = self.lookup;
        match ft {
            FieldType::Option { inner } | FieldType::AllowMissing { inner } => self.value(inner, v),
            FieldType::Logical => Ok(Literal::Logical(v.logical()?)),
            FieldType::Integer(_) => integer(v.integer()?),
            FieldType::Position => integer(v.position()?),
            FieldType::Double(_) => {
                let x = v.double()?;
                Ok(if is_na_real(x) {
                    Literal::Missing
                } else {
                    Literal::Double(Double::value(x))
                })
            }
            FieldType::Character(_) => Ok(Literal::Character(v.character()?.into())),
            FieldType::Raw => Ok(Literal::Raw(Box::from(v.bytes()?.as_ref()))),
            FieldType::Date => {
                let d = v.date()?;
                i32::try_from(d)
                    .map(Literal::Date)
                    .map_err(|_| Reason::DateRange(d).into())
            }
            FieldType::Posixct { zone, .. } => {
                v.instant_form(ft)?;
                let micros = v.datetime()?;
                if let Some(found) = v.datetime_zone()
                    && !found.fits(zone.as_deref())
                {
                    return Err(Reason::Zone {
                        declared: zone.clone(),
                        stated: found.name().map(Box::from),
                    }
                    .into());
                }
                Ok(Literal::Datetime { micros, zone: None })
            }
            FieldType::PosixctOpen { .. } => {
                v.instant_form(ft)?;
                let micros = v.datetime()?;
                let zone = match v.datetime_zone() {
                    Some(HostZone::Named(z)) => Some(Box::from(z.as_ref())),
                    _ => None,
                };
                Ok(Literal::Datetime { micros, zone })
            }
            FieldType::CivilDatetime => Ok(Literal::CivilDatetime(v.civil_datetime()?)),
            FieldType::Factor {
                levels, ordered, ..
            } => self.factor(Some(levels), *ordered, v),
            FieldType::FactorOpen { ordered, .. } => self.factor(None, *ordered, v),
            FieldType::Matrix { element, .. } | FieldType::Array { element, .. } => {
                self.dense(element, v)
            }
            FieldType::MatrixOf { of } => match lookup.find(of) {
                Some(TypeDef::Struct(s)) => {
                    let element = s.fields.first().map_or(&FieldType::Logical, |f| &f.ty);
                    self.dense(element, v)
                }
                _ => Err(Reason::UnknownType(of.clone()).into()),
            },
            FieldType::SparseMatrix { .. } => Err(Reason::NoLiteral("type_sparse_matrix()").into()),
            FieldType::Table { .. } | FieldType::TableOf { .. } => {
                Err(Reason::NoLiteral("type_table()").into())
            }
            FieldType::HostClass { .. } => Err(Reason::NoLiteral("host_class()").into()),
            FieldType::File { .. } => Err(Reason::NoLiteral("type_file()").into()),
            FieldType::Directory { .. } => Err(Reason::NoLiteral("type_directory()").into()),
            FieldType::SemiStructured => {
                crate::semi_structured::literal(v, MAX_NESTING - self.depth)
            }
            FieldType::Vec { element, .. } => self.nested(|b| {
                let n = v.vec(element)?;
                let mut items = Vec::with_capacity(n);
                for i in 0..n {
                    items.push(
                        b.value(element, v.item(i))
                            .map_err(|e| e.within(Step::Item(i)))?,
                    );
                }
                if is_open_instant(element) {
                    in_zone_of(items.iter_mut(), v);
                }
                Ok(Literal::List(items.into_boxed_slice()))
            }),
            FieldType::BtreeMap { value, .. } => self.nested(|b| {
                let mut m = b.entries(value, false, v)?;
                if is_open_instant(value) {
                    in_zone_of(m.iter_mut().map(|(_, x)| x), v);
                }
                m.sort_by(|a, b| a.0.cmp(&b.0));
                if let Some(w) = m.windows(2).find(|w| w[0].0 == w[1].0) {
                    return Err(Reason::RepeatedKey(w[0].0.clone()).into());
                }
                Ok(Literal::Map(m.into_boxed_slice()))
            }),
            FieldType::IndexMap { value, .. } => self.nested(|b| {
                let m = b.entries(value, true, v)?;
                if let Some(k) = crate::tree::first_repeated(m.iter().map(|(k, _)| &**k)) {
                    return Err(Reason::RepeatedKey(k.into()).into());
                }
                Ok(Literal::Map(m.into_boxed_slice()))
            }),
            FieldType::Named { name } => self.nested(|b| b.named(name, v, None)),
            FieldType::Dyn { .. } | FieldType::Subtype { .. } => {
                self.nested(
                    |b| match concrete(v, ft, lookup).expect("a dynamic field type") {
                        Ok((ty, member)) => {
                            let held = b.holders;
                            let value = b
                                .named(&ty, v, member.as_deref())
                                .map_err(|e| if held { e.held_in(&ty) } else { e })?;
                            Ok(Literal::Concrete {
                                ty,
                                value: Box::new(value),
                            })
                        }
                        Err(crate::access::Unnamed::Unknown(e)) => {
                            Err(Reason::Unnamed(e.to_string()).into())
                        }
                        Err(crate::access::Unnamed::NotValue(why)) => {
                            Err(Reason::Unnamed(why).into())
                        }
                    },
                )
            }
        }
    }

    /// The entries of a map of `value`, in the host's order.
    fn entries<'a, A: Access<'a>>(
        &mut self,
        value: &FieldType,
        ordered: bool,
        v: A,
    ) -> Result<Vec<(Box<str>, Literal)>, LiteralError> {
        let n = v.map(value, ordered)?;
        let mut read: Vec<(Box<str>, A)> = Vec::with_capacity(n);
        let mut failed = None;
        v.each_entry(value, ordered, |i, e| match e {
            Ok((k, x)) => read.push((k.into(), x)),
            Err(f) if failed.is_none() => {
                failed = Some(LiteralError::from(f).within(Step::Item(i)))
            }
            Err(_) => {}
        });
        if let Some(e) = failed {
            return Err(e);
        }
        read.into_iter()
            .map(|(k, x)| {
                let l = self
                    .value(value, x)
                    .map_err(|e| e.within(Step::Member(k.clone())))?;
                Ok((k, l))
            })
            .collect()
    }

    /// A factor: the level of each cell, where the type declares its
    /// levels, and otherwise the levels and the codes.
    fn factor<'a, A: Access<'a>>(
        &mut self,
        declared: Option<&[Box<str>]>,
        ordered: bool,
        v: A,
    ) -> Result<Literal, LiteralError> {
        let mut f = v.factor(declared, ordered)?;
        if let Some(p) = std::mem::take(&mut f.problems).into_iter().next() {
            return Err(p.into());
        }
        let n = f.codes.len();
        let mut codes = Vec::with_capacity(n);
        f.codes.each_in(0, n, |_, c| codes.push(c));
        let k = f.levels.len();
        if let Some((i, &c)) = codes
            .iter()
            .enumerate()
            .find(|&(_, &c)| c != MISSING_CODE && !(1..=k as i64).contains(&i64::from(c)))
        {
            return Err(LiteralError::new(Reason::Code(c)).within(Step::Item(i)));
        }
        if declared.is_some() {
            let cells = codes
                .iter()
                .map(|&c| match f.level(c) {
                    Some(l) => Literal::Character(l.into()),
                    None => Literal::Missing,
                })
                .collect();
            return Ok(Literal::List(cells));
        }
        Ok(Literal::Factor {
            levels: f.levels.iter().map(|l| Box::from(l.as_ref())).collect(),
            codes: codes.into_boxed_slice(),
        })
    }

    /// A dense matrix or array of `element`.
    fn dense<'a, A: Access<'a>>(
        &mut self,
        element: &FieldType,
        v: A,
    ) -> Result<Literal, LiteralError> {
        let d = v.dense(element)?;
        if let Some(p) = d.problems.into_iter().next() {
            return Err(p.into());
        }
        let mut data = Vec::with_capacity(d.len);
        for i in 0..d.len {
            data.push(
                self.value(element, d.data.item(i))
                    .map_err(|e| e.within(Step::Item(i)))?,
            );
        }
        if is_open_instant(element) {
            in_zone_of(data.iter_mut(), d.data);
        }
        let dimnames = match d.dimnames {
            None => None,
            Some(dn) => {
                let mut out = Vec::with_capacity(dn.len());
                for names in dn {
                    let Some(names) = names else {
                        out.push(Literal::Null);
                        continue;
                    };
                    let mut items = Vec::with_capacity(names.len);
                    let mut failed = None;
                    names.seq.each_character_in(0, names.len, |_, r| match r {
                        Ok(Some(s)) => items.push(Literal::Character(s.into())),
                        Ok(None) => items.push(Literal::Missing),
                        Err(f) => {
                            failed.get_or_insert(f);
                        }
                    });
                    if let Some(f) = failed {
                        return Err(f.into());
                    }
                    out.push(Literal::List(items.into_boxed_slice()));
                }
                Some(out.into_boxed_slice())
            }
        };
        Ok(Literal::Dense {
            shape: d.shape.into_boxed_slice(),
            data: data.into_boxed_slice(),
            dimnames,
        })
    }

    /// A value of the named type `name`; `envelope` is the member that names
    /// the type of a `dyn()` or `subtype()` value, which the record holds
    /// beside its fields.
    fn named<'a, A: Access<'a>>(
        &mut self,
        name: &QualifiedName,
        v: A,
        envelope: Option<&str>,
    ) -> Result<Literal, LiteralError> {
        let lookup = self.lookup;
        match lookup.find(name) {
            None => Err(Reason::UnknownType(name.clone()).into()),
            Some(TypeDef::Table(_)) => Err(Reason::NoLiteral("type_table()").into()),
            Some(TypeDef::Struct(s)) => {
                v.record(name)?;
                let allowed: Vec<&str> = envelope.into_iter().collect();
                Ok(Literal::Record(self.fields(&s.fields, v, &allowed)?))
            }
            Some(TypeDef::Enum(e)) => {
                let variant = v.variant(name, e)?;
                let Some(def) = e.variants.iter().find(|x| x.name.as_str() == variant) else {
                    return Err(Reason::UnknownVariant(variant.into()).into());
                };
                let mut allowed: Vec<&str> = envelope.into_iter().collect();
                allowed.push(e.tag.as_str());
                let unit_only = e
                    .variants
                    .iter()
                    .all(|x| matches!(x.kind, VariantKind::Unit));
                let value = match &def.kind {
                    // A unit-only enum's value is its variant's name, and an
                    // object of its type member and its tag inside `dyn()`.
                    VariantKind::Unit if unit_only && envelope.is_none() => VariantValue::Unit,
                    VariantKind::Unit => {
                        self.fields(&[], v, &allowed)?;
                        VariantValue::Unit
                    }
                    VariantKind::Struct { fields, .. } => {
                        VariantValue::Struct(self.fields(fields, v, &allowed)?)
                    }
                    VariantKind::Newtype { of } => match lookup.find(of) {
                        Some(TypeDef::Struct(s)) => {
                            VariantValue::Newtype(self.fields(&s.fields, v, &allowed)?)
                        }
                        _ => return Err(Reason::UnknownType(of.clone()).into()),
                    },
                };
                Ok(Literal::Variant {
                    name: variant.into(),
                    value,
                })
            }
        }
    }

    /// The members present of a record of `fields`, in declared order; a
    /// member that neither `fields` nor `allowed` names is refused.
    fn fields<'a, A: Access<'a>>(
        &mut self,
        fields: &[FieldDef],
        v: A,
        allowed: &[&str],
    ) -> Result<Members, LiteralError> {
        // Out of declared order, the position among the members of each
        // field present, found once through an index of the fields' names.
        let mut entries: Option<Vec<Option<usize>>> = None;
        if !v.members_in_order(fields) {
            let index = crate::name_index::NameIndex::new(fields.len());
            let at = entries.insert(vec![None; fields.len()]);
            for (e, k) in v.members().iter().enumerate() {
                match index.find(k, |i| fields[i].name.as_str()).first() {
                    Some(p) => {
                        at[p].get_or_insert(e);
                    }
                    None if allowed.contains(&k.as_ref()) => {}
                    None => return Err(Reason::UnknownMember(k.as_ref().into()).into()),
                }
            }
        }
        let mut out = Vec::with_capacity(fields.len());
        for (i, f) in fields.iter().enumerate() {
            let name = f.name.as_str();
            let x = match &entries {
                None => v.member_at(i, name),
                Some(at) => match at[i] {
                    Some(e) => v.member_at_entry(e, name),
                    None => v.member(name),
                },
            };
            if x.is_omitted() {
                continue;
            }
            let l = self
                .value(&f.ty, x)
                .map_err(|e| e.within(Step::Member(f.name.as_str().into())))?;
            out.push((f.name.as_str().into(), l));
        }
        Ok(out.into_boxed_slice())
    }
}
