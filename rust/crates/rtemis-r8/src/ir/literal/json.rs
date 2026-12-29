//! The JSON form of a literal, an export: [`Literal::to_tree`] writes a
//! literal by its type in the document form of that type, and
//! [`Literal::from_tree`] reads a document's value by its type into a
//! literal.

use super::{Literal, LiteralError, Members, Reason, Step, VariantValue};
use crate::access::{INSTANT, INSTANTS, JsonOf, ZONE, base64_encode, is_open_instant};
use crate::canonical::{civil_datetime_text, date_text, datetime_text};
use crate::ir::{Double, FieldDef, FieldType, Number, TypeDef, VariantKind};
use crate::name::QualifiedName;
use crate::rules::TypeLookup;
use crate::tree::{Tree, TreeRef};

impl Literal {
    /// The literal as a value of `ft` in the document form of `ft`: a date,
    /// a date-time, and bytes as their text; a double of `type_double()` as
    /// a number with a fraction or an exponent (`2.0`), and a NaN or an
    /// infinity as its string; an integer as its digits; a double of
    /// `type_semi_structured()` as reading its ECMAScript text gives it (`2`), and an
    /// integer of `type_semi_structured()` as `{"$integer": 2}`; the cells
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

    /// The literal of `t`, a document's value of the named type `ty` declared
    /// in Rust, whose root is no level of nesting ([`Literal::of_named`]); a
    /// table or a sparse matrix within a held value is
    /// [`Reason::HolderMemberTypeUnsupported`].
    pub(crate) fn from_derived_document(
        t: &Tree,
        ty: &QualifiedName,
        lookup: &dyn TypeLookup,
    ) -> Result<Literal, LiteralError> {
        Literal::of_named(JsonOf::of(TreeRef::new(t)), ty, lookup, true)
    }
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

/// The object of date-times whose type leaves the zone open: `zone`, `null` where it is unset,
/// and their texts `cells` as the member `member`.
fn beside_zone(member: &str, zone: Option<&str>, cells: Tree) -> Tree {
    let zone = zone.map_or(Tree::Null, text);
    Tree::Object([(ZONE.into(), zone), (member.into(), cells)].into())
}

/// The zone of the first of `items` that states one.
pub(super) fn zone_of<'l>(mut items: impl Iterator<Item = &'l Literal>) -> Option<&'l str> {
    items.find_map(|x| match x {
        Literal::Datetime { zone, .. } => zone.as_deref(),
        _ => None,
    })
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
            (_, Literal::Null | Literal::Missing) => Ok(Tree::Null),
            (FieldType::Option { inner } | FieldType::AllowMissing { inner }, _) => {
                self.write(l, inner)
            }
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
            (FieldType::PosixctOpen { .. }, Literal::Datetime { micros, zone }) => Ok(beside_zone(
                INSTANT,
                zone.as_deref(),
                text(&datetime_text(*micros)),
            )),
            (FieldType::Posixct { .. } | FieldType::PosixctOpen { .. }, _) => kind("a date-time"),
            (FieldType::CivilDatetime, Literal::CivilDatetime(m)) => {
                Ok(text(&civil_datetime_text(*m)))
            }
            (FieldType::CivilDatetime, _) => kind("a civil date-time"),
            (FieldType::Factor { .. }, Literal::List(xs)) => xs
                .iter()
                .enumerate()
                .map(|(i, x)| match x {
                    Literal::Null | Literal::Missing => Ok(Tree::Null),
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
            // The default of a parameter, the arguments of the call that makes the value.
            (FieldType::File { .. } | FieldType::Directory { .. }, Literal::Record(_)) => {
                let call = crate::ir::FileCall::of(ft, l).ok_or(Reason::Kind {
                    expected: "the arguments of a call",
                    found: l.kind(),
                });
                Ok(call?.to_tree())
            }
            (FieldType::File { .. }, _) => Err(Reason::NoLiteral("type_file()").into()),
            (FieldType::Directory { .. }, _) => Err(Reason::NoLiteral("type_directory()").into()),
            (FieldType::SemiStructured, _) => json(l),
            (FieldType::Vec { element, .. }, Literal::List(xs)) => self.items(xs, element),
            (FieldType::Vec { .. }, _) => kind("a vector"),
            (FieldType::BtreeMap { value, .. }, Literal::Map(m)) => {
                let is_open = is_open_instant(value);
                let entries = object(
                    m.iter()
                        .map(|(k, x)| match x {
                            Literal::Datetime { micros, .. } if is_open => {
                                Ok((k.clone(), text(&datetime_text(*micros))))
                            }
                            _ => Ok((k.clone(), self.member(x, value, k)?)),
                        })
                        .collect::<Result<_, LiteralError>>()?,
                )?;
                Ok(match is_open {
                    true => beside_zone(INSTANTS, zone_of(m.iter().map(|(_, x)| x)), entries),
                    false => entries,
                })
            }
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
                    Some(t) => (lookup.type_member(r#trait).to_string(), t),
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

    /// The items `xs` of the type `element`: an array, and beside it the zone of date-times
    /// whose type leaves it open.
    fn items(&self, xs: &[Literal], element: &FieldType) -> Result<Tree, LiteralError> {
        let is_open = is_open_instant(element);
        let item = |(i, x): (usize, &Literal)| match x {
            Literal::Datetime { micros, .. } if is_open => Ok(text(&datetime_text(*micros))),
            _ => self.write(x, element).map_err(|e| e.within(Step::Item(i))),
        };
        let items = xs.iter().enumerate().map(item);
        let items = Tree::Array(items.collect::<Result<Box<[Tree]>, _>>()?);
        Ok(match is_open {
            true => beside_zone(INSTANTS, zone_of(xs.iter()), items),
            false => items,
        })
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
            ("data".into(), self.items(data, element)?),
        ];
        if let Some(dn) = dimnames {
            let names = dn
                .iter()
                .map(|names| {
                    self.write(
                        names,
                        &FieldType::Vec {
                            element: Box::new(FieldType::of_option(FieldType::Character(
                                Default::default(),
                            ))),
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

    /// The members of a record of `fields`, in the literal's order. An absent member is left
    /// out where a `null` is the missing value of the field's type.
    fn fields(
        &self,
        fields: &[FieldDef],
        m: &Members,
    ) -> Result<Vec<(Box<str>, Tree)>, LiteralError> {
        // One index for the record, so that a record of many fields finds
        // each member's field without a scan of the fields.
        let index = crate::name_index::NameIndex::new(fields.len());
        m.iter()
            .filter_map(|(k, x)| {
                let Some(i) = index.find(k, |i| fields[i].name.as_str()).first() else {
                    return Some(Err(Reason::UnknownMember(k.clone()).into()));
                };
                let ty = &fields[i].ty;
                if matches!(x, Literal::Null) && ty.holds_both() {
                    return None;
                }
                Some(self.member(x, ty, k).map(|x| (k.clone(), x)))
            })
            .collect()
    }
}

/// A literal of the kinds without a declared type as a JSON value: a double
/// as reading its ECMAScript text gives it ([`Number::of_f64`]), and an
/// integer as `{"$integer": n}` ([`crate::semi_structured::INTEGER_TAG`]).
fn json(l: &Literal) -> Result<Tree, LiteralError> {
    Ok(match l {
        Literal::Null => Tree::Null,
        Literal::Logical(b) => Tree::Bool(*b),
        Literal::Integer(x) => Tree::Object(Box::new([(
            crate::semi_structured::INTEGER_TAG.into(),
            integer(i64::from(*x)),
        )])),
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
                expected: "a value of type_semi_structured()",
                found: other.kind(),
            }
            .into());
        }
    })
}
