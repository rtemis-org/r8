//! The R objects of literals (`rtemis_r8::ir::Literal`): a declared default
//! of a field or a parameter, decoded into the stored R form of its type, the
//! form that `values::Decoder` gives a value of the same type read from a
//! document. A literal is normalized through its type where the IR is built,
//! so each arm here reads the arm of `Literal` that its type holds, and a
//! missing item, `Literal::Null`, is R's `NA` of the vector's type.
//! spec: R8/class-system#typed-literals

use extendr_api::Result;
use extendr_api::prelude::*;
use rtemis_r8::access::MISSING_CODE;
use rtemis_r8::ir::{FieldDef, FieldType, Literal, TypeDef, VariantKind};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::TypeLookup;

use crate::values::{Decoder, fail, unwrap_option};

/// `(literal, type) -> R value`: the stored R form of the literal `l` of the
/// field type `ft`, its named types read from `lookup`; a Rust-stored value
/// that its codec refuses gives the codec's record
/// ([`DecodeError::Codec`]). spec: R8/class-system#c-interface
pub(crate) fn decode(
    l: &Literal,
    ft: &FieldType,
    lookup: &dyn TypeLookup,
) -> std::result::Result<Robj, DecodeError> {
    let literals = Literals {
        lookup,
        decoder: Decoder::new(lookup),
    };
    literals
        .value(l, ft)
        .map_err(|e| match literals.decoder.take_refusal() {
            Some(d) => DecodeError::Codec(d),
            None => DecodeError::Error(e),
        })
}

/// Why a literal is not decoded: the codec of a Rust-stored value in it
/// refused the value, with the codec's record, which the caller raises; or
/// another error.
pub(crate) enum DecodeError {
    /// The record of the codec's refusal.
    Codec(Box<rtemis_r8::diagnostic::Diagnostic>),
    /// Another error.
    Error(Error),
}

impl From<Error> for DecodeError {
    fn from(e: Error) -> DecodeError {
        DecodeError::Error(e)
    }
}

impl From<DecodeError> for Error {
    /// The error as text, for a caller that raises no record.
    fn from(n: DecodeError) -> Error {
        match n {
            DecodeError::Codec(d) => fail(d.render(&rtemis_r8::problem::RSyntax)),
            DecodeError::Error(e) => e,
        }
    }
}

/// The decoder of literals, over the declarations of `lookup`; `decoder`
/// builds the named values and keeps a codec's refusal.
struct Literals<'a> {
    lookup: &'a dyn TypeLookup,
    decoder: Decoder<'a>,
}

/// The error of a literal of another arm than its type holds.
/// The R value of `l`, a literal of the seven kinds of `type_semi_structured()`:
/// `NULL`; a logical, an integer, a double, or a character vector of length
/// one; an unnamed list; and a named list, its names in the literal's
/// code-point order. spec: R8/class-system#free-form-values
pub(crate) fn semi_structured(l: &Literal) -> Result<Robj> {
    Ok(match l {
        Literal::Null => ().into(),
        Literal::Logical(b) => (*b).into(),
        Literal::Integer(i) => (*i).into(),
        Literal::Double(d) => d.get().into(),
        Literal::Character(s) => (&**s).into(),
        Literal::List(xs) => {
            List::from_values(xs.iter().map(semi_structured).collect::<Result<Vec<_>>>()?).into()
        }
        Literal::Map(m) => {
            let values = (m.iter())
                .map(|(_, x)| semi_structured(x))
                .collect::<Result<Vec<_>>>()?;
            let mut r: Robj = List::from_values(values).into();
            r.set_names(m.iter().map(|(k, _)| &**k).collect::<Vec<_>>())?;
            r
        }
        other => return Err(kind(other, &FieldType::SemiStructured)),
    })
}

fn kind(l: &Literal, ft: &FieldType) -> Error {
    fail(format!(
        "a default of type {} holds {}",
        rtemis_r8::ir::notation::notation(ft, &rtemis_r8::problem::RSyntax),
        l.kind()
    ))
}

impl Literals<'_> {
    fn value(&self, l: &Literal, ft: &FieldType) -> Result<Robj> {
        match ft {
            FieldType::Option { inner } => match l {
                Literal::Null => Ok(crate::construct::null_of(ft)),
                _ => self.value(l, inner),
            },
            _ if matches!(l, Literal::Null) => Ok(().into()),
            FieldType::Logical
            | FieldType::Integer(_)
            | FieldType::Position
            | FieldType::Double(_)
            | FieldType::Character(_)
            | FieldType::Date
            | FieldType::Posixct { .. }
            | FieldType::PosixctOpen { .. }
            | FieldType::CivilDatetime => self.atomic(std::slice::from_ref(l), ft),
            FieldType::Raw => match l {
                Literal::Raw(b) => Ok(Raw::from_bytes(b).into()),
                other => Err(kind(other, ft)),
            },
            FieldType::Factor { .. } | FieldType::FactorOpen { .. } => self.factor(l, ft),
            FieldType::Vec { element, .. } => {
                let Literal::List(xs) = l else {
                    return Err(kind(l, ft));
                };
                if unwrap_option(element).0.is_scalar() {
                    self.atomic(xs, element)
                } else {
                    let values = (xs.iter())
                        .map(|x| self.value(x, element))
                        .collect::<Result<Vec<_>>>()?;
                    Ok(List::from_values(values).into())
                }
            }
            FieldType::BtreeMap { value, .. } | FieldType::IndexMap { value, .. } => {
                let Literal::Map(m) = l else {
                    return Err(kind(l, ft));
                };
                let keys: Vec<&str> = m.iter().map(|(k, _)| &**k).collect();
                let items: Vec<Literal> = m.iter().map(|(_, x)| x.clone()).collect();
                let scalar = unwrap_option(value).0.is_scalar();
                let mut r = if scalar && matches!(ft, FieldType::BtreeMap { .. }) {
                    self.atomic(&items, value)?
                } else {
                    let values = (items.iter())
                        .map(|x| self.value(x, value))
                        .collect::<Result<Vec<_>>>()?;
                    List::from_values(values).into()
                };
                r.set_names(keys)?;
                Ok(r)
            }
            FieldType::SemiStructured => semi_structured(l),
            FieldType::HostClass { .. } => Ok(().into()),
            FieldType::Matrix { element, .. } | FieldType::Array { element, .. } => {
                self.dense(l, element)
            }
            FieldType::MatrixOf { of } => {
                let element = match self.lookup.find(of) {
                    Some(TypeDef::Struct(s)) => s.fields.first().map(|f| f.ty.clone()),
                    _ => None,
                };
                self.dense(l, &element.unwrap_or(FieldType::Logical))
            }
            FieldType::SparseMatrix { .. }
            | FieldType::Table { .. }
            | FieldType::TableOf { .. } => Err(kind(l, ft)),
            FieldType::Named { name } => self.named(l, name),
            FieldType::Dyn { .. } | FieldType::Subtype { .. } => match l {
                Literal::Concrete { ty, value } => self.named(value, ty),
                other => Err(kind(other, ft)),
            },
        }
    }

    /// An atomic vector of the scalar type `element` from the literals
    /// `items`, [`Literal::Null`] as `NA`.
    fn atomic(&self, items: &[Literal], element: &FieldType) -> Result<Robj> {
        let (inner, _) = unwrap_option(element);
        Ok(match inner {
            FieldType::Logical => Logicals::from_values(items.iter().map(|x| match x {
                Literal::Logical(b) => Rbool::from(*b),
                _ => Rbool::na(),
            }))
            .into(),
            FieldType::Integer(_) => Integers::from_values(items.iter().map(|x| match x {
                Literal::Integer(i) => Rint::from(*i),
                _ => Rint::na(),
            }))
            .into(),
            // Positions from 0, handed to R from 1.
            FieldType::Position => Integers::from_values(items.iter().map(|x| match x {
                Literal::Integer(i) => {
                    Rint::from((i64::from(*i) + crate::rview::R_POSITION_BASE) as i32)
                }
                _ => Rint::na(),
            }))
            .into(),
            FieldType::Double(_) => Doubles::from_values(items.iter().map(|x| match x {
                Literal::Double(d) => Rfloat::from(d.get()),
                _ => Rfloat::na(),
            }))
            .into(),
            FieldType::Character(_) => Strings::from_values(items.iter().map(|x| match x {
                Literal::Character(s) => Rstr::from(&**s),
                _ => Rstr::na(),
            }))
            .into(),
            FieldType::Date => {
                let mut r: Robj = Doubles::from_values(items.iter().map(|x| match x {
                    Literal::Date(days) => Rfloat::from(f64::from(*days)),
                    _ => Rfloat::na(),
                }))
                .into();
                r.set_class(["Date"])?;
                r
            }
            // A stated zone as `tzone`; an open declaration's value carries
            // its own zone, and an unset zone is `""`.
            // spec: R8/class-system#values-in-r
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
                let mut r: Robj = Doubles::from_values(items.iter().map(|x| match x {
                    Literal::Datetime { micros, .. } => Rfloat::from(*micros as f64 / 1e6),
                    _ => Rfloat::na(),
                }))
                .into();
                r.set_class(["POSIXct", "POSIXt"])?;
                let zone = match inner {
                    FieldType::Posixct { zone: Some(z), .. } => Some(&**z),
                    FieldType::Posixct { .. } => None,
                    _ => items.iter().find_map(|x| match x {
                        Literal::Datetime { zone, .. } => zone.as_deref(),
                        _ => None,
                    }),
                };
                r.set_attrib("tzone", zone.unwrap_or(""))?;
                r
            }
            FieldType::CivilDatetime => {
                let mut r: Robj = Doubles::from_values(items.iter().map(|x| match x {
                    Literal::CivilDatetime(micros) => Rfloat::from(*micros as f64),
                    _ => Rfloat::na(),
                }))
                .into();
                r.set_class(["r8_civil_datetime"])?;
                r
            }
            other => {
                let t = rtemis_r8::ir::notation::notation(other, &rtemis_r8::problem::RSyntax);
                return Err(fail(format!("{t} is not a scalar type")));
            }
        })
    }

    /// A factor: of `type_factor_open()`, its levels and codes; of
    /// `type_factor()`, the codes of its cells' levels among the type's.
    fn factor(&self, l: &Literal, ft: &FieldType) -> Result<Robj> {
        let (levels, ordered) = ft.factor_parts().unwrap_or((None, false));
        let (lv, codes): (Vec<&str>, Vec<Rint>) = match (l, levels) {
            (Literal::Factor { levels, codes }, _) => (
                levels.iter().map(|s| &**s).collect(),
                (codes.iter())
                    .map(|&c| {
                        if c == MISSING_CODE {
                            Rint::na()
                        } else {
                            Rint::from(c)
                        }
                    })
                    .collect(),
            ),
            (Literal::List(cells), Some(levels)) => (
                levels.iter().map(|s| &**s).collect(),
                (cells.iter())
                    .map(|x| match x {
                        Literal::Character(s) => levels
                            .iter()
                            .position(|l| l == s)
                            .map_or_else(Rint::na, |i| Rint::from(i as i32 + 1)),
                        _ => Rint::na(),
                    })
                    .collect(),
            ),
            (other, _) => return Err(kind(other, ft)),
        };
        let mut r: Robj = Integers::from_values(codes).into();
        r.set_attrib("levels", lv)?;
        if ordered {
            r.set_class(["ordered", "factor"])?;
        } else {
            r.set_class(["factor"])?;
        }
        Ok(r)
    }

    /// A matrix or an array: its items in column-major order, `dim`, and
    /// `dimnames` where the value has names.
    fn dense(&self, l: &Literal, element: &FieldType) -> Result<Robj> {
        let Literal::Dense {
            shape,
            data,
            dimnames,
        } = l
        else {
            return Err(kind(l, element));
        };
        let mut r = self.atomic(data, element)?;
        let dim: Vec<i32> = shape.iter().map(|&d| d as i32).collect();
        r.set_attrib("dim", dim)?;
        if let Some(dn) = dimnames {
            let names: Vec<Robj> = (dn.iter())
                .map(|d| match d {
                    Literal::List(names) => Strings::from_values(names.iter().map(|n| match n {
                        Literal::Character(s) => Rstr::from(&**s),
                        _ => Rstr::na(),
                    }))
                    .into(),
                    _ => Robj::from(()),
                })
                .collect();
            r.set_attrib("dimnames", List::from_values(names))?;
        }
        Ok(r)
    }

    /// An R8 value of the named type `name`: each field the record holds
    /// decoded by its type, and each other field absent, R's form of the
    /// `null` of its type where the field has no default.
    fn named(&self, l: &Literal, name: &QualifiedName) -> Result<Robj> {
        let def =
            (self.lookup.find(name)).ok_or_else(|| crate::values::document_type_missing(name))?;
        let fields_of = |fields: &[FieldDef], members: &[(Box<str>, Literal)]| {
            (fields.iter())
                .map(
                    |f| match members.iter().find(|(k, _)| **k == *f.name.as_str()) {
                        Some((_, x)) => self.value(x, &f.ty),
                        None if f.default.is_none() => Ok(crate::construct::null_of(&f.ty)),
                        None => Ok(().into()),
                    },
                )
                .collect::<Result<Vec<_>>>()
        };
        match (def, l) {
            (TypeDef::Struct(s), Literal::Record(members)) => {
                (self.decoder).of_fields(name, fields_of(&s.fields, members)?, None)
            }
            (TypeDef::Enum(e), Literal::Variant { name: v, value }) => {
                let kind = e.variants.iter().find(|x| *x.name.as_str() == **v);
                let fields: &[FieldDef] = match kind.map(|x| &x.kind) {
                    Some(VariantKind::Struct { fields, .. }) => fields,
                    Some(VariantKind::Newtype { of }) => match self.lookup.find(of) {
                        Some(TypeDef::Struct(s)) => &s.fields,
                        _ => &[],
                    },
                    _ => &[],
                };
                (self.decoder).of_fields(name, fields_of(fields, value.members())?, Some(v))
            }
            (_, other) => Err(kind(other, &FieldType::Named { name: name.clone() })),
        }
    }
}
