//! The cell of a host's value.

use std::borrow::Cow;
use std::sync::Arc;

use super::{Cell, OwnedDense, OwnedList, OwnedMap, OwnedSparse, OwnedTree, OwnedValue};
use super::{Refused, Within, check_length};
use crate::access::{Access, Dimnames, Form, HostZone, Indices, Unnamed, absent_at, concrete};
use crate::ir::{Column, ColumnDef, FieldDef, FieldType, IntegerType, LiteralRef, TypeDef};
use crate::metadata::ColumnKind;
use crate::name::QualifiedName;
use crate::r8d::is_scalar;
use crate::rules::TypeLookup;
use crate::semi_structured::SemiStructured;
use crate::table::owned::{OwnedColumn, Table, TextColumn};
use crate::validate::{MAX_NESTING, ValueError};

/// The refusal of the value found where its type reads another.
fn other(what: &str) -> Refused {
    Form::new("type_mismatch", format!("the value must be {what}")).into()
}

/// A number of a host as the cell's own, which the check has found within its range.
fn narrow(x: i64) -> Result<i32, Refused> {
    let within = i32::try_from(x).ok().filter(|&x| x != i32::MIN);
    within.ok_or_else(|| {
        crate::access::out_of_range(crate::rules::Shown::Number(x.to_string())).into()
    })
}

impl Cell {
    /// `(value, type, declarations) -> cell`: a host's value of the type `ty` in the
    /// form in which the core stores it: the storage of the type, a factor with the
    /// levels of its type, a map's names in the order of its type, and the default of
    /// each field that a struct leaves out. A cell of the core that is stored so is
    /// shared.
    ///
    /// The value is one that a check under `within` accepts; the constraints of the
    /// types are not read again. The refusal is of a value that has no such form, or of
    /// the memory of its columns.
    pub fn of<'a, A: Access<'a>>(
        v: A,
        ty: &FieldType,
        within: &Within<'_>,
    ) -> Result<Cell, Refused> {
        if let Some(held) = v.owned_cell()
            && held.is_stored(ty, within)
        {
            return Ok(held);
        }
        if absent_at(v, ty) {
            // R's `NA` at one value is present and missing.
            return Ok(match v.is_absent() {
                true => Cell::Absent,
                false => Cell::Missing,
            });
        }
        Ok(match ty {
            FieldType::Option { inner } | FieldType::AllowMissing { inner } => {
                return Cell::of(v, inner, within);
            }
            FieldType::Logical => Cell::Logical(v.logical()?),
            FieldType::Integer(_) => Cell::Integer(narrow(v.integer()?)?),
            FieldType::Position => Cell::Position(narrow(v.position()?)?),
            FieldType::Double(_) => Cell::double(v.double()?),
            FieldType::Character(_) => Cell::Text(v.character()?.into()),
            FieldType::Raw => Cell::Raw(Arc::from(&*v.bytes()?)),
            FieldType::Date => Cell::Date(narrow(v.date()?)?),
            FieldType::Posixct { zone, .. } => {
                Cell::datetime(v.datetime()?, zone.as_deref().map(Arc::from))
            }
            FieldType::PosixctOpen { .. } => {
                let zone = match v.datetime_zone() {
                    Some(HostZone::Named(z)) => Some(Arc::from(&*z)),
                    _ => None,
                };
                Cell::datetime(v.datetime()?, zone)
            }
            FieldType::CivilDatetime => Cell::civil_datetime(v.civil_datetime()?),
            FieldType::Factor { .. } | FieldType::FactorOpen { .. } => {
                let (levels, ordered) = ty.factor_parts().expect("a factor type");
                let n = v.factor(levels, ordered)?.codes.len();
                Cell::column(column(v, ty, n)?)?
            }
            FieldType::Vec { element, .. } => {
                let n = v.vec(element)?;
                match is_scalar(element) {
                    true => Cell::column(column(v, element, n)?)?,
                    false => {
                        let items = (0..n).map(|i| Cell::of(v.item(i), element, within));
                        let items = items.collect::<Result<_, _>>()?;
                        Cell::List(Arc::new(OwnedList::new(items)?))
                    }
                }
            }
            FieldType::BtreeMap { value, .. } => map(v, value, false, within)?,
            FieldType::IndexMap { value, .. } => map(v, value, true, within)?,
            FieldType::SemiStructured => {
                let tree = crate::semi_structured::literal(v, MAX_NESTING);
                let tree = tree.and_then(SemiStructured::try_from);
                let tree = tree.map_err(|e| Form::new("not_semi_structured", e.to_string()))?;
                Cell::SemiStructured(Arc::new(OwnedTree::new(tree)))
            }
            FieldType::Matrix { element, .. } | FieldType::Array { element, .. } => {
                dense(v, element)?
            }
            FieldType::MatrixOf { of } => match within.find(of) {
                Some(TypeDef::Struct(s)) if !s.fields.is_empty() => dense(v, &s.fields[0].ty)?,
                _ => return Err(unknown(of)),
            },
            FieldType::SparseMatrix { element, .. } => sparse(v, element)?,
            FieldType::Table { columns, open, .. } => table(v, columns, *open)?,
            FieldType::TableOf { of } => match within.find(of) {
                Some(TypeDef::Struct(s)) => {
                    let columns = s.fields.iter().cloned().map(ColumnDef::new);
                    table(v, &columns.collect::<Vec<_>>(), false)?
                }
                _ => return Err(unknown(of)),
            },
            FieldType::File { .. } => Cell::File(v.file(ty)?),
            FieldType::Directory { .. } => Cell::Directory(v.directory(ty)?),
            FieldType::HostClass { .. } => {
                let why = "a value of a class of the host cannot be held outside the host";
                return Err(Form::new("host_only", why).into());
            }
            FieldType::Named { name } => Cell::of_named(v, name, within)?,
            FieldType::Dyn { .. } | FieldType::Subtype { .. } => {
                match concrete(v, ty, within).expect("a field of a concrete type") {
                    Ok((name, _)) => Cell::of_named(v, &name, within)?,
                    Err(Unnamed::Unknown(e)) => {
                        return Err(Form::new("unknown_type", e.to_string()).into());
                    }
                    Err(Unnamed::NotValue(_)) => return Err(other("a value of an R8 type")),
                }
            }
        })
    }

    /// [`Cell::of()`] for a value of the named type `name`, given whole.
    pub fn of_named<'a, A: Access<'a>>(
        v: A,
        name: &QualifiedName,
        within: &Within<'_>,
    ) -> Result<Cell, Refused> {
        if let Some(TypeDef::Table(def)) = within.find(name) {
            let of = within.docs().find_table_type(name);
            let of = of.ok_or_else(|| unknown(name))?;
            let made = Table::copied(v, Some(of), &def.columns, def.open);
            return Ok(Cell::Table(Arc::new(
                made.map_err(|e| Refused::Failed(e.into()))?,
            )));
        }
        let ty = within.value_type(name).ok_or_else(|| unknown(name))?;
        let variant = match ty.def() {
            TypeDef::Enum(e) => {
                let given = v.variant(name, e)?;
                (ty.variant(&given)).ok_or_else(|| other("of a variant of its enum"))?
            }
            _ => {
                v.record(name)?;
                0
            }
        };
        let mut fields = Vec::with_capacity(ty.fields(variant).len());
        // The members are read as the value's own type declares them.
        let within = &Within::new(&ty, within.docs());
        for (i, f) in ty.fields(variant).iter().enumerate() {
            fields.push(member(v.member_at(i, f.name.as_str()), f, within)?);
        }
        let made = OwnedValue::checked(ty.clone(), variant, fields)?;
        Ok(Cell::Value(made))
    }
}

/// The cell of the member `x` of the field `f`, which takes its default where the value
/// leaves it out.
pub(super) fn member<'a, A: Access<'a>>(
    x: A,
    f: &FieldDef,
    within: &Within<'_>,
) -> Result<Cell, Refused> {
    match &f.default {
        Some(d) if crate::access::takes_default(x, f) => {
            Cell::of(LiteralRef::new(d), &f.ty, within)
        }
        _ if x.is_omitted() && f.ty.nullable().is_none() => {
            Err(other(&format!("given for the field `{}`", f.name)))
        }
        _ => Cell::of(x, &f.ty, within),
    }
}

/// The refusal of a name that the declarations do not hold.
fn unknown(name: &QualifiedName) -> Refused {
    ValueError::unknown_type(String::new(), name).into()
}

/// The first `n` items of the sequence `v` as a column of the storage of `ty`, a scalar
/// or a factor type.
pub(super) fn column<'a, A: Access<'a>>(
    v: A,
    ty: &FieldType,
    n: usize,
) -> Result<OwnedColumn, Refused> {
    check_length(n)?;
    if !matches!(ty.split_missing().0, FieldType::Position) {
        return OwnedColumn::from_access(v, ty, n).map_err(Refused::Failed);
    }
    if let Some(Cell::Column(x)) = v.owned_cell()
        && matches!(&*x, OwnedColumn::Integer(x) if x.len() == n)
    {
        return Ok((*x).clone());
    }
    if let Some(x) = v.position_slice().filter(|_| A::POSITION_BASE == 0) {
        return Ok(OwnedColumn::Integer(x.raw_parts().0[..n].to_vec().into()));
    }
    let (mut out, mut failed) = (Vec::with_capacity(n), None);
    v.each_position(n, |_, x| {
        out.push(
            match x
                .map_err(Refused::from)
                .and_then(|x| x.map_or(Ok(i32::MIN), narrow))
            {
                Ok(x) => x,
                Err(e) => {
                    failed.get_or_insert(e);
                    i32::MIN
                }
            },
        )
    });
    match failed {
        Some(e) => Err(e),
        None => Ok(OwnedColumn::Integer(out.into())),
    }
}

/// A map of `value`: the names of a `type_btree_map()` in code-point order, and the
/// values of one of a scalar type as a column.
fn map<'a, A: Access<'a>>(
    v: A,
    value: &FieldType,
    ordered: bool,
    within: &Within<'_>,
) -> Result<Cell, Refused> {
    let mut entries: Vec<(Cow<'a, str>, A)> = Vec::with_capacity(v.map(value, ordered)?);
    let mut failed = None;
    v.each_entry(value, ordered, |_, e| match e {
        Ok(e) => entries.push(e),
        Err(f) => {
            failed.get_or_insert(f);
        }
    });
    if let Some(f) = failed {
        return Err(f.into());
    }
    if !ordered {
        entries.sort_by(|a, b| a.0.cmp(&b.0));
    }
    let cells = entries.iter().map(|(_, x)| Cell::of(*x, value, within));
    let cells = cells.collect::<Result<Vec<_>, _>>()?;
    let values = match !ordered && is_scalar(value) {
        true => Cell::column(column_of(&cells, value, v.datetime_zone())?)?,
        false => Cell::List(Arc::new(OwnedList::new(cells)?)),
    };
    let names = entries.into_iter().map(|(k, _)| k.into()).collect();
    Ok(Cell::Map(Arc::new(OwnedMap::new(names, values)?)))
}

/// The column of `cells`, each stored as the scalar type `ty`. `zone` is the zone that the
/// map states beside its date-times, which keeps that of a map without one present.
fn column_of(
    cells: &[Cell],
    ty: &FieldType,
    zone: Option<HostZone<'_>>,
) -> Result<OwnedColumn, Refused> {
    use crate::table::owned::ColumnBuilder;
    let kind = crate::r8d::kind_of(ty).expect("a scalar type");
    let out = ColumnBuilder::with_capacity(kind, cells.len(), "the values of a map");
    let mut out = out.map_err(|e| Refused::Failed(e.into()))?;
    if let (ColumnBuilder::DateTime { zone: held, .. }, Some(HostZone::Named(z))) = (&mut out, zone)
    {
        *held = Some(Arc::from(&*z));
    }
    for (i, cell) in cells.iter().enumerate() {
        match (&mut out, cell) {
            (_, Cell::Absent | Cell::Missing) => out.push_missing(),
            (ColumnBuilder::Logical(x), Cell::Logical(v)) => x.push(i32::from(*v)),
            (ColumnBuilder::Integer(x), Cell::Integer(v) | Cell::Position(v)) => x.push(*v),
            (ColumnBuilder::Double(x), Cell::Double(v)) => x.push(*v),
            (ColumnBuilder::Character(x), Cell::Text(v)) => x.push(v),
            (ColumnBuilder::Date(x), Cell::Date(v)) => x.push(*v),
            (ColumnBuilder::CivilDatetime(x), Cell::CivilDatetime(v)) => x.push(*v),
            (ColumnBuilder::DateTime { cells: x, zone }, Cell::Datetime(v)) => {
                // The check refuses two zones in one such map (`zones_differ`).
                if x.iter().all(|&m| m == i64::MIN) {
                    zone.clone_from(&v.zone);
                }
                x.push(v.micros);
            }
            _ => return Err(other(&format!("of one type, also at index {i}, from 0"))),
        }
    }
    out.finish().map_err(Refused::Failed)
}

/// The names of the dimensions, each a column of texts.
fn names<'a, A: Access<'a>>(
    names: Option<Dimnames<A>>,
) -> Result<Vec<Option<OwnedColumn>>, Refused> {
    let text = FieldType::Character(Default::default());
    let of = |n: Option<crate::access::Names<A>>| {
        let x = n.map(|n| OwnedColumn::from_access(n.seq, &text, n.len));
        x.transpose().map_err(Refused::Failed)
    };
    names.unwrap_or_default().into_iter().map(of).collect()
}

/// A matrix or an array of `element`.
fn dense<'a, A: Access<'a>>(v: A, element: &FieldType) -> Result<Cell, Refused> {
    let d = v.dense(element)?;
    if let Some(f) = d.problems.into_iter().next() {
        return Err(f.into());
    }
    let data = column(d.data, element, d.len)?;
    let made = OwnedDense::new(d.shape, data, names(d.dimnames)?)?;
    Ok(Cell::Dense(Arc::new(made)))
}

/// A sparse matrix of `element`.
fn sparse<'a, A: Access<'a>>(v: A, element: &FieldType) -> Result<Cell, Refused> {
    let s = v.sparse(element)?;
    if let Some(f) = s.problems.into_iter().next() {
        return Err(f.into());
    }
    let integer = FieldType::Integer(IntegerType::default());
    let indices = |x: Indices<A>| column(x.seq, &integer, x.len);
    let (offsets, rows) = (indices(s.indptr)?, indices(s.indices)?);
    let data = column(s.data, element, s.len)?;
    let made = OwnedSparse::new(s.shape, offsets, rows, data, names(s.dimnames)?)?;
    Ok(Cell::Sparse(Arc::new(made)))
}

/// A table of a field that declares its columns.
fn table<'a, A: Access<'a>>(v: A, columns: &[ColumnDef], open: bool) -> Result<Cell, Refused> {
    let made = Table::copied(v, None, columns, open).map_err(|e| Refused::Failed(e.into()))?;
    Ok(Cell::Table(Arc::new(made)))
}

/// A column of the names `names`.
pub(super) fn text_column<S: AsRef<str>>(names: &[S]) -> OwnedColumn {
    let texts = names.iter().map(|n| Some(n.as_ref()));
    OwnedColumn::Character(texts.collect::<TextColumn>())
}

/// The kind of the column that a vector of `element` is stored as.
pub(super) fn vector_kind(element: &FieldType) -> Option<ColumnKind> {
    match is_scalar(element) {
        true => crate::r8d::kind_of(element),
        false => None,
    }
}

/// The names of the columns of `declared`, for a comparison.
pub(super) fn declared_names<C: Column>(declared: &[C]) -> impl Iterator<Item = &str> {
    declared.iter().map(|c| c.field().name.as_str())
}
