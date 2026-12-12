//! The JSON form of a literal, an export: [`Literal::to_tree`] writes a
//! literal by its type in the document form of that type, and
//! [`Literal::from_tree`] reads a document's value by its type into a
//! literal. The JSON value that [`crate::access::Access::to_value`] gives for
//! a literal, and the literal of a host's value of `type_json()`, which a
//! host reads as a JSON value, are written and read here as well.

use serde_json::Value;

use super::{Literal, LiteralError, LiteralRef, Members, Reason, Step, VariantValue};
use crate::access::{Access, JsonOf, JsonStep, base64_encode};
use crate::canonical::{civil_datetime_text, date_text, datetime_text};
use crate::ir::{Double, FieldDef, FieldType, Number, TypeDef, VariantKind};
use crate::name::QualifiedName;
use crate::rules::TypeLookup;
use crate::tree::{Tree, TreeRef};

impl Literal {
    /// The literal as a value of `ft` in the document form of `ft`: a date,
    /// a date-time, and bytes as their text; a double of `type_double()` as
    /// a number with a fraction or an exponent (`2.0`), and a NaN or an
    /// infinity as its string; an integer as its digits; a number of
    /// `type_json()` as reading its ECMAScript text gives it (`2`); the cells
    /// of a factor of declared levels as their levels, and an open factor as
    /// its `levels` and `codes`; a matrix as its `shape`, `data`, and
    /// `dimnames`; an `index_map()` as its `name` and `value` pairs; a record
    /// as an object of the members present; an enum's value as its variant's
    /// name, or as an object with the enum's tag member; and a value of
    /// `dyn()` or `subtype()` with the member that names its type, as the
    /// emitter names it. The zone of a value of `type_posixct_open()` has no
    /// place in its document form, which writes the instant in UTC. An error
    /// is a literal of another kind than its type's, or of a type that holds
    /// no literal.
    pub fn to_tree(&self, ft: &FieldType, lookup: &dyn TypeLookup) -> Result<Tree, LiteralError> {
        Writer { lookup }.write(self, ft)
    }

    /// The literal of `t`, a value of `ft` in the document form of `ft`
    /// ([`Literal::of`] over the document's tree).
    pub fn from_tree(
        t: &Tree,
        ft: &FieldType,
        lookup: &dyn TypeLookup,
    ) -> Result<Literal, LiteralError> {
        Literal::of(JsonOf::of(TreeRef::new(t)), ft, lookup)
    }
}

/// The JSON form of a literal's handle as a value of `ft`, `null` where it
/// has none, for [`crate::access::Access::to_value`].
pub(super) fn value_of(r: LiteralRef<'_>, ft: &FieldType, lookup: &dyn TypeLookup) -> Value {
    let w = Writer { lookup };
    let tree = match r {
        LiteralRef::Of(l) => w.write(l, ft),
        LiteralRef::Items(xs) => xs
            .iter()
            .map(|x| w.write(x, ft))
            .collect::<Result<Box<[Tree]>, _>>()
            .map(Tree::Array),
        LiteralRef::Omitted => Ok(Tree::Null),
    };
    tree.map_or(Value::Null, |t| t.to_value())
}

/// The literal of a value of `type_json()` in a host's form, whose lists and
/// maps nest at most `levels` deep: the host's JSON value, read in the kinds
/// without a declared type, each number a double ([`Double::constant`]), as
/// the stored form of a value of `type_json()` holds it, and the names of an
/// object in code-point order. An item that no JSON value reads, such
/// as R's `NA`, is refused at its place.
pub(super) fn of_host<'a, A: Access<'a>>(
    v: A,
    lookup: &dyn TypeLookup,
    levels: u32,
) -> Result<Literal, LiteralError> {
    let form = v.json(levels)?;
    if let Some((steps, f)) = form.refused {
        return Err(LiteralError {
            path: steps
                .into_iter()
                .map(|s| match s {
                    JsonStep::Name(k) => Step::Member(k.into()),
                    JsonStep::Index(i) => Step::Item(i),
                })
                .collect(),
            reason: Reason::Form(f),
        });
    }
    of_value(&v.to_value(&FieldType::Json, lookup))
}

/// The literal of a JSON value in the kinds without a declared type.
fn of_value(x: &Value) -> Result<Literal, LiteralError> {
    Ok(match x {
        Value::Null => Literal::Null,
        Value::Bool(b) => Literal::Logical(*b),
        Value::Number(n) => {
            let x = n.as_f64().unwrap_or(f64::NAN);
            Literal::Double(Double::constant(x).map_err(Reason::Constant)?)
        }
        Value::String(s) => Literal::Character(s.as_str().into()),
        Value::Array(a) => Literal::List(
            a.iter()
                .enumerate()
                .map(|(i, x)| of_value(x).map_err(|e| e.within(Step::Item(i))))
                .collect::<Result<_, _>>()?,
        ),
        Value::Object(m) => {
            let mut members: Vec<(Box<str>, Literal)> = m
                .iter()
                .map(|(k, x)| {
                    let l = of_value(x).map_err(|e| e.within(Step::Member(k.as_str().into())))?;
                    Ok((k.as_str().into(), l))
                })
                .collect::<Result<_, LiteralError>>()?;
            members.sort_by(|a, b| a.0.cmp(&b.0));
            Literal::Map(members.into_boxed_slice())
        }
    })
}

/// A whole number as a document writes it: its digits.
fn integer(x: i64) -> Tree {
    Tree::Num(if x >= 0 {
        Number::U64(x as u64)
    } else {
        Number::I64(x)
    })
}

/// A double of `type_double()` as a document writes it: a number with a
/// fraction or an exponent, and a NaN or an infinity as its string.
fn double(x: f64) -> Tree {
    if x.is_nan() {
        Tree::Str("NaN".into())
    } else if x.is_infinite() {
        Tree::Str(if x > 0.0 { "Infinity" } else { "-Infinity" }.into())
    } else {
        Tree::Num(Number::F64(x))
    }
}

fn text(s: &str) -> Tree {
    Tree::Str(s.into())
}

/// An object of `members`, whose names are distinct.
fn object(members: Vec<(Box<str>, Tree)>) -> Result<Tree, LiteralError> {
    match crate::tree::first_repeated(members.iter().map(|(k, _)| &**k)) {
        Some(k) => Err(Reason::RepeatedKey(k.into()).into()),
        None => Ok(Tree::Object(members.into_boxed_slice())),
    }
}

/// The writer of a literal's document form.
struct Writer<'l> {
    lookup: &'l dyn TypeLookup,
}

impl Writer<'_> {
    fn write(&self, l: &Literal, ft: &FieldType) -> Result<Tree, LiteralError> {
        let kind = |expected: &'static str| -> Result<Tree, LiteralError> {
            Err(Reason::Kind {
                expected,
                found: l.kind(),
            }
            .into())
        };
        let lookup = self.lookup;
        match (ft, l) {
            (_, Literal::Null) => Ok(Tree::Null),
            (FieldType::Option { inner }, _) => self.write(l, inner),
            (FieldType::Logical, Literal::Logical(b)) => Ok(Tree::Bool(*b)),
            (FieldType::Logical, _) => kind("a logical"),
            (FieldType::Integer(_) | FieldType::Position, Literal::Integer(x)) => {
                Ok(integer(i64::from(*x)))
            }
            (FieldType::Integer(_) | FieldType::Position, _) => kind("an integer"),
            (FieldType::Double(_), Literal::Double(d)) => Ok(double(d.get())),
            (FieldType::Double(_), _) => kind("a double"),
            (FieldType::Character(_), Literal::Character(s)) => Ok(text(s)),
            (FieldType::Character(_), _) => kind("a string"),
            (FieldType::Raw, Literal::Raw(b)) => Ok(text(&base64_encode(b))),
            (FieldType::Raw, _) => kind("bytes"),
            (FieldType::Date, Literal::Date(d)) => Ok(text(&date_text(i64::from(*d)))),
            (FieldType::Date, _) => kind("a date"),
            (FieldType::Posixct { zone, .. }, Literal::Datetime { micros, zone: z }) => match z {
                Some(z) if Some(z) != zone.as_ref() => Err(Reason::Zone {
                    declared: zone.clone(),
                    stated: Some(z.clone()),
                }
                .into()),
                _ => Ok(text(&datetime_text(*micros))),
            },
            (FieldType::PosixctOpen { .. }, Literal::Datetime { micros, .. }) => {
                Ok(text(&datetime_text(*micros)))
            }
            (FieldType::Posixct { .. } | FieldType::PosixctOpen { .. }, _) => kind("a date-time"),
            (FieldType::CivilDatetime, Literal::CivilDatetime(m)) => {
                Ok(text(&civil_datetime_text(*m)))
            }
            (FieldType::CivilDatetime, _) => kind("a civil date-time"),
            (FieldType::Factor { .. }, Literal::List(xs)) => xs
                .iter()
                .enumerate()
                .map(|(i, x)| match x {
                    Literal::Null => Ok(Tree::Null),
                    Literal::Character(s) => Ok(text(s)),
                    other => Err(LiteralError::new(Reason::Kind {
                        expected: "a level",
                        found: other.kind(),
                    })
                    .within(Step::Item(i))),
                })
                .collect::<Result<Box<[Tree]>, _>>()
                .map(Tree::Array),
            (FieldType::Factor { .. }, _) => kind("a list of levels"),
            (FieldType::FactorOpen { .. }, Literal::Factor { levels, codes }) => object(vec![
                (
                    "levels".into(),
                    Tree::Array(levels.iter().map(|l| text(l)).collect()),
                ),
                (
                    "codes".into(),
                    Tree::Array(
                        codes
                            .iter()
                            .map(|&c| match c {
                                crate::access::MISSING_CODE => Tree::Null,
                                c => integer(i64::from(c)),
                            })
                            .collect(),
                    ),
                ),
            ]),
            (FieldType::FactorOpen { .. }, _) => kind("a factor"),
            (FieldType::Matrix { element, .. } | FieldType::Array { element, .. }, _) => {
                self.dense(element, l)
            }
            (FieldType::MatrixOf { of }, _) => match lookup.find(of) {
                Some(TypeDef::Struct(s)) => {
                    self.dense(s.fields.first().map_or(&FieldType::Logical, |f| &f.ty), l)
                }
                _ => Err(Reason::UnknownType(of.clone()).into()),
            },
            (FieldType::SparseMatrix { .. }, _) => {
                Err(Reason::NoLiteral("type_sparse_matrix()").into())
            }
            (FieldType::Table { .. } | FieldType::TableOf { .. }, _) => {
                Err(Reason::NoLiteral("type_table()").into())
            }
            (FieldType::HostClass { .. }, _) => Err(Reason::NoLiteral("host_class()").into()),
            (FieldType::Json, _) => json(l),
            (FieldType::Vec { element, .. }, Literal::List(xs)) => xs
                .iter()
                .enumerate()
                .map(|(i, x)| self.write(x, element).map_err(|e| e.within(Step::Item(i))))
                .collect::<Result<Box<[Tree]>, _>>()
                .map(Tree::Array),
            (FieldType::Vec { .. }, _) => kind("a vector"),
            (FieldType::BtreeMap { value, .. }, Literal::Map(m)) => object(
                m.iter()
                    .map(|(k, x)| Ok((k.clone(), self.member(x, value, k)?)))
                    .collect::<Result<_, LiteralError>>()?,
            ),
            (FieldType::IndexMap { value, .. }, Literal::Map(m)) => {
                if let Some(k) = crate::tree::first_repeated(m.iter().map(|(k, _)| &**k)) {
                    return Err(Reason::RepeatedKey(k.into()).into());
                }
                m.iter()
                    .map(|(k, x)| {
                        object(vec![
                            ("name".into(), text(k)),
                            ("value".into(), self.member(x, value, k)?),
                        ])
                    })
                    .collect::<Result<Box<[Tree]>, _>>()
                    .map(Tree::Array)
            }
            (FieldType::BtreeMap { .. } | FieldType::IndexMap { .. }, _) => kind("a map"),
            (FieldType::Named { name }, _) => self.named(name, l, None),
            (FieldType::Dyn { r#trait }, Literal::Concrete { ty, value }) => {
                let tag = match lookup.tag_value(r#trait, ty) {
                    Some(t) => (lookup.type_member(r#trait), t),
                    None => ("$type".to_string(), ty.to_string()),
                };
                self.named(ty, value, Some(tag))
            }
            (FieldType::Subtype { .. }, Literal::Concrete { ty, value }) => {
                self.named(ty, value, Some(("$type".to_string(), ty.to_string())))
            }
            (FieldType::Dyn { .. } | FieldType::Subtype { .. }, _) => {
                kind("a value of a named type")
            }
        }
    }

    /// The value `x` of the member or the entry `k`, of the type `ft`.
    fn member(&self, x: &Literal, ft: &FieldType, k: &str) -> Result<Tree, LiteralError> {
        self.write(x, ft)
            .map_err(|e| e.within(Step::Member(k.into())))
    }

    /// A dense matrix or array of `element`: its `shape`, its `data`, and
    /// its `dimnames` where it has names.
    fn dense(&self, element: &FieldType, l: &Literal) -> Result<Tree, LiteralError> {
        let Literal::Dense {
            shape,
            data,
            dimnames,
        } = l
        else {
            return Err(Reason::Kind {
                expected: "a matrix",
                found: l.kind(),
            }
            .into());
        };
        let mut members = vec![
            (
                "shape".into(),
                Tree::Array(shape.iter().map(|&x| Tree::Num(Number::U64(x))).collect()),
            ),
            (
                "data".into(),
                Tree::Array(
                    data.iter()
                        .enumerate()
                        .map(|(i, x)| self.write(x, element).map_err(|e| e.within(Step::Item(i))))
                        .collect::<Result<_, _>>()?,
                ),
            ),
        ];
        if let Some(dn) = dimnames {
            let names = dn
                .iter()
                .map(|names| {
                    self.write(
                        names,
                        &FieldType::Vec {
                            element: Box::new(FieldType::Option {
                                inner: Box::new(FieldType::Character(Default::default())),
                            }),
                            min_length: None,
                            max_length: None,
                            unique: false,
                        },
                    )
                })
                .collect::<Result<_, _>>()?;
            members.push(("dimnames".into(), Tree::Array(names)));
        }
        object(members)
    }

    /// A value of the named type `name`; `extra` is the member that names
    /// the type of a `dyn()` or `subtype()` value and its text.
    fn named(
        &self,
        name: &QualifiedName,
        l: &Literal,
        extra: Option<(String, String)>,
    ) -> Result<Tree, LiteralError> {
        let lookup = self.lookup;
        let mismatch = |expected: &'static str| -> Result<Tree, LiteralError> {
            Err(Reason::Kind {
                expected,
                found: l.kind(),
            }
            .into())
        };
        match lookup.find(name) {
            None => Err(Reason::UnknownType(name.clone()).into()),
            Some(TypeDef::Table(_)) => Err(Reason::NoLiteral("type_table()").into()),
            Some(TypeDef::Struct(s)) => {
                let Literal::Record(m) = l else {
                    return mismatch("a record");
                };
                let mut out = self.fields(&s.fields, m)?;
                out.extend(extra.map(|(k, t)| (k.into(), text(&t))));
                object(out)
            }
            Some(TypeDef::Enum(e)) => {
                let Literal::Variant { name: v, value } = l else {
                    return mismatch("a variant");
                };
                let Some(def) = e.variants.iter().find(|x| x.name.as_str() == &**v) else {
                    return Err(Reason::UnknownVariant(v.clone()).into());
                };
                let tag = (Box::<str>::from(e.tag.as_str()), text(v));
                if e.variants
                    .iter()
                    .all(|x| matches!(x.kind, VariantKind::Unit))
                {
                    return match extra {
                        Some((k, t)) => object(vec![(k.into(), text(&t)), tag]),
                        None => Ok(text(v)),
                    };
                }
                let mut out = match (&def.kind, value) {
                    (VariantKind::Unit, VariantValue::Unit) => Vec::new(),
                    (VariantKind::Struct { fields, .. }, VariantValue::Struct(m)) => {
                        self.fields(fields, m)?
                    }
                    (VariantKind::Newtype { of }, VariantValue::Newtype(m)) => {
                        match lookup.find(of) {
                            Some(TypeDef::Struct(s)) => self.fields(&s.fields, m)?,
                            _ => return Err(Reason::UnknownType(of.clone()).into()),
                        }
                    }
                    (VariantKind::Unit, _) => return mismatch("a unit variant"),
                    (VariantKind::Struct { .. }, _) => return mismatch("a struct variant"),
                    (VariantKind::Newtype { .. }, _) => return mismatch("a newtype variant"),
                };
                out.push(tag);
                out.extend(extra.map(|(k, t)| (k.into(), text(&t))));
                object(out)
            }
        }
    }

    /// The members of a record of `fields`, in the literal's order.
    fn fields(
        &self,
        fields: &[FieldDef],
        m: &Members,
    ) -> Result<Vec<(Box<str>, Tree)>, LiteralError> {
        m.iter()
            .map(|(k, x)| {
                let Some(f) = fields.iter().find(|f| f.name.as_str() == &**k) else {
                    return Err(Reason::UnknownMember(k.clone()).into());
                };
                Ok((k.clone(), self.member(x, &f.ty, k)?))
            })
            .collect()
    }
}

/// A literal of the kinds without a declared type as a JSON value: a number
/// as reading its ECMAScript text gives it ([`Number::of_f64`]), as the
/// stored form of a value of `type_json()` writes it.
fn json(l: &Literal) -> Result<Tree, LiteralError> {
    Ok(match l {
        Literal::Null => Tree::Null,
        Literal::Logical(b) => Tree::Bool(*b),
        Literal::Integer(x) => integer(i64::from(*x)),
        Literal::Double(d) => {
            let x = Double::constant(d.get()).map_err(Reason::Constant)?;
            Tree::Num(Number::of_f64(x.get()))
        }
        Literal::Character(s) => text(s),
        Literal::List(xs) => Tree::Array(
            xs.iter()
                .enumerate()
                .map(|(i, x)| json(x).map_err(|e| e.within(Step::Item(i))))
                .collect::<Result<_, _>>()?,
        ),
        Literal::Map(m) => object(
            m.iter()
                .map(|(k, x)| {
                    Ok((
                        k.clone(),
                        json(x).map_err(|e| e.within(Step::Member(k.clone())))?,
                    ))
                })
                .collect::<Result<_, LiteralError>>()?,
        )?,
        other => {
            return Err(Reason::Kind {
                expected: "a value of type_json()",
                found: other.kind(),
            }
            .into());
        }
    })
}
