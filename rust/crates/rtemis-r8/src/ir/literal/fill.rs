//! The defaults of a literal filled at every depth: [`Literal::fill_defaults`].

use super::{Literal, Members, VariantValue};
use crate::ir::{FieldDef, FieldType, TypeDef, VariantKind};
use crate::name::QualifiedName;
use crate::rules::TypeLookup;

impl Literal {
    /// Gives each field of this literal, a valid literal of `ft`, that has a
    /// default its default where its member is omitted, at every depth, a
    /// default given included; each record keeps its members in declared
    /// order. A null stays the option's missing value. `lookup` holds the
    /// named types; a type that it does not hold is left as it is.
    ///
    /// The compile of a type evaluates its rules over its defaults filled so
    /// (`validate::defaults_found()`), as the read of a document fills a
    /// value (`canonical::fill_defaults()`).
    pub(crate) fn fill_defaults(&mut self, ft: &FieldType, lookup: &dyn TypeLookup) {
        if matches!(self, Literal::Null) || !crate::canonical::holds_named_type(ft) {
            return;
        }
        match (ft, self) {
            (FieldType::Option { inner } | FieldType::AllowMissing { inner }, l) => {
                l.fill_defaults(inner, lookup)
            }
            (FieldType::Vec { element, .. }, Literal::List(items)) => {
                for x in items.iter_mut() {
                    x.fill_defaults(element, lookup);
                }
            }
            (
                FieldType::BtreeMap { value, .. } | FieldType::IndexMap { value, .. },
                Literal::Map(m),
            ) => {
                for (_, x) in m.iter_mut() {
                    x.fill_defaults(value, lookup);
                }
            }
            (FieldType::Named { name }, l) => l.fill_named(name, lookup),
            (
                FieldType::Dyn { .. } | FieldType::Subtype { .. },
                Literal::Concrete { ty, value },
            ) => {
                value.fill_named(ty, lookup);
            }
            _ => {}
        }
    }

    /// [`Literal::fill_defaults`] for a value of the named type `name`: a
    /// struct's record, and the members of a struct or newtype variant.
    fn fill_named(&mut self, name: &QualifiedName, lookup: &dyn TypeLookup) {
        let Some(def) = lookup.find(name) else { return };
        let (fields, members): (&[FieldDef], &mut Members) = match (def, self) {
            (TypeDef::Struct(s), Literal::Record(m)) => (&s.fields, m),
            (
                TypeDef::Enum(e),
                Literal::Variant {
                    name: variant,
                    value,
                },
            ) => {
                let kind = e.variants.iter().find(|v| v.name.as_str() == &**variant);
                match (kind.map(|v| &v.kind), value) {
                    (Some(VariantKind::Struct { fields, .. }), VariantValue::Struct(m)) => {
                        (fields, m)
                    }
                    (Some(VariantKind::Newtype { of }), VariantValue::Newtype(m)) => {
                        match lookup.find(of) {
                            Some(TypeDef::Struct(s)) => (&s.fields, m),
                            _ => return,
                        }
                    }
                    _ => return,
                }
            }
            _ => return,
        };
        fill_members(members, fields, lookup);
    }

    /// The record of the defaults of `fields`, filled at every depth
    /// ([`Literal::fill_defaults`]): each field with a default holds it, in
    /// declared order, and a field without one is omitted. The check of a
    /// struct's declaration evaluates the rules that read only defaults over
    /// it (`ir::check_defaults()`).
    pub(crate) fn defaults_of(fields: &[FieldDef], lookup: &dyn TypeLookup) -> Literal {
        let mut members = Members::default();
        fill_members(&mut members, fields, lookup);
        Literal::Record(members)
    }
}

/// Gives each field of `fields` with a default its default where `members`,
/// the members present in declared order, omit it, and fills each member.
fn fill_members(members: &mut Members, fields: &[FieldDef], lookup: &dyn TypeLookup) {
    // The members present are in declared order, so one pass over the fields
    // places each default at its field's position.
    let mut present = std::mem::take(members).into_vec().into_iter().peekable();
    let mut out = Vec::with_capacity(fields.len());
    for f in fields {
        if present.peek().is_some_and(|(k, _)| &**k == f.name.as_str()) {
            if let Some((k, mut x)) = present.next() {
                x.fill_defaults(&f.ty, lookup);
                out.push((k, x));
            }
        } else if let Some(d) = f.default.as_deref() {
            let mut d = d.clone();
            d.fill_defaults(&f.ty, lookup);
            out.push((f.name.as_str().into(), d));
        }
    }
    out.extend(present);
    *members = out.into_boxed_slice();
}
