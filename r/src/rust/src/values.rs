//! R-stored values: the decoding of a value's document, checked by the core,
//! to the R value that construction stores, by field type
//! (`crate::construct` constructs a value from R's objects in place, and
//! `rtemis_r8::emit` writes a value's document).
//!
//! R forms: a scalar is a length-one atomic vector without attributes (an
//! integer converts to a double, a whole double to an integer); `type_vec()` of
//! a scalar is an atomic vector, otherwise an unnamed list; an absent
//! `optional()` is `NULL`, and a missing element of a vector of atomic
//! values is `NA`; a date is a `Date`, a date-time a `POSIXct`; a factor a
//! `factor`; a matrix or array an atomic vector with `dim`; a sparse matrix a
//! `dgCMatrix`; a table a `data.frame` with automatic row names (a tibble or a
//! data.table is accepted); a `type_btree_map()` a named atomic vector or a
//! named list; an `type_index_map()` a named list; `type_semi_structured()`
//! nested lists; and a struct or enum value an R8 value of its type.

use extendr_api::prelude::*;
use extendr_api::{Error, Result, SEXP};
use rtemis_r8::access::{Node, document_instants};
use rtemis_r8::canonical::{
    JsonContent, civil_datetime_micros, date_days, datetime_micros, document_unless_sensitive,
};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::messages::Message;
use rtemis_r8::diagnostic::messages::declaration::{ChangedValue, DeclarationChanged};
use rtemis_r8::diagnostic::messages::sensitive::json_refusal;
use rtemis_r8::diagnostic::messages::services::{CodecVariant, VariantMismatch};
use rtemis_r8::diagnostic::problems::SiteSuggestion;
use rtemis_r8::diagnostic::tables::{Check, DecodeFault, Internal};
use rtemis_r8::ir::{FieldDef, FieldType, TypeDef, VariantKind};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::r::{r_path, shown_value};
use rtemis_r8::problem::{RSyntax, Segment, pointer_token};
use rtemis_r8::report::field_text;
use rtemis_r8::resolution::StaleType;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::validate::ValueError;

use crate::declare::registry;
use crate::table::refusal;
use crate::value_errors::{value_errors, value_errors_with};

pub(crate) fn fail(message: impl std::fmt::Display) -> Error {
    Error::Other(message.to_string())
}

/// R8's failure `internal` of a named type `name` that a decoder finds missing
/// from a document the same call checked, as the core words it; it reaches R
/// as an error of its text.
pub(crate) fn document_type_missing(name: &QualifiedName) -> Error {
    fail(Internal::document_type_text(name, &RSyntax))
}

/// `fault -> Error`: R8's failure `internal` of a checked value that its
/// decoder does not read, as the core words it.
fn decode_fault(fault: DecodeFault) -> Error {
    fail(Internal::text_of(&Check::Decoded(fault), &RSyntax))
}

/// The list of the names of the dimensions of the matrix or the array document
/// `v`, as R holds it: a character vector for a dimension with names, and
/// `NULL` for one without.
fn dimnames<'a, N: Node<'a>>(v: N) -> Option<List> {
    let dn = v.get("dimnames").filter(|d| d.array_len().is_some())?;
    Some(List::from_values(items(dn).map(|d| -> Robj {
        match d.array_len() {
            Some(_) => {
                Strings::from_values(items(d).map(|s| Rstr::from(s.as_str().unwrap_or_default())))
                    .into()
            }
            None => Robj::from(()),
        }
    })))
}

pub(crate) fn unwrap_option(ft: &FieldType) -> (&FieldType, bool) {
    match ft {
        FieldType::Option { inner, .. } => (inner.as_ref(), true),
        other => (other, false),
    }
}

// ------------------------------------------------------------------ decode

/// The decoder of a document's values into their stored R forms, by the
/// declarations of `lookup`.
pub(crate) struct Decoder<'a> {
    pub(crate) lookup: &'a dyn TypeLookup,
    /// The record of a Rust-stored value's codec that refused, kept where the
    /// decoder's error unwinds, for the entry point to raise
    /// ([`Decoder::take_refusal`]).
    refused: std::cell::RefCell<Option<Box<rtemis_r8::diagnostic::Diagnostic>>>,
}

impl<'a> Decoder<'a> {
    /// `lookup -> Decoder`: a decoder by the declarations of `lookup`.
    pub(crate) fn new(lookup: &'a dyn TypeLookup) -> Decoder<'a> {
        Decoder {
            lookup,
            refused: Default::default(),
        }
    }

    /// `decoder -> record`: takes the record of the codec that refused a value
    /// that the decoder built, where the decoder's error is that refusal, and
    /// leaves none; the caller raises it.
    pub(crate) fn take_refusal(&self) -> Option<Box<rtemis_r8::diagnostic::Diagnostic>> {
        self.refused.borrow_mut().take()
    }
}

/// A debug build checks that every refusal a decoder kept was taken: a caller
/// that leaves one raises the decoder's error in place of the codec's record.
/// The check is skipped while the thread panics, so that it never aborts.
impl Drop for Decoder<'_> {
    fn drop(&mut self) {
        debug_assert!(std::thread::panicking() || self.refused.get_mut().is_none());
    }
}

fn na_logical() -> Rbool {
    Rbool::na()
}

/// The number of rows that a table document states in `$length`.
fn table_len<'a, N: Node<'a>>(v: N) -> i32 {
    v.get("$length").and_then(Node::number).unwrap_or(0.0) as i32
}

/// A data frame of the columns `cols`, named `names`, of the rows that the
/// table document `v` states in `$length`.
fn data_frame<'a, 'n, N: Node<'a>>(
    v: N,
    cols: Vec<Robj>,
    names: impl ExactSizeIterator<Item = &'n str>,
) -> Result<Robj> {
    let mut r: Robj = List::from_values(cols).into();
    r.set_names(names)?;
    r.set_attrib("row.names", vec![Rint::na(), Rint::from(-table_len(v))])?;
    r.set_class(["data.frame"])?;
    Ok(r)
}

/// The items of an array node.
fn items<'a, N: Node<'a>>(seq: N) -> impl ExactSizeIterator<Item = N> {
    let n = seq.array_len().unwrap_or(0);
    (0..n).map(move |i| seq.item(i).expect("an item below the array's length"))
}

/// A number of a node: a JSON number, or a non-finite double in its string
/// form.
fn node_number<'a, N: Node<'a>>(v: N) -> Option<f64> {
    v.number().or_else(|| match v.as_str() {
        Some("Infinity") => Some(f64::INFINITY),
        Some("-Infinity") => Some(f64::NEG_INFINITY),
        Some("NaN") => Some(f64::NAN),
        _ => None,
    })
}

impl Decoder<'_> {
    /// An atomic vector of a scalar type from JSON nodes, `null` as `NA`, its date-times in
    /// `zone` where the type leaves the zone open, `None` for an unset zone. A node of
    /// another kind than the type's is refused: a vector would hold it as `NA`.
    fn atomic<'a, N: Node<'a>>(
        &self,
        items: impl ExactSizeIterator<Item = N>,
        element: &FieldType,
        zone: Option<&str>,
    ) -> Result<Robj> {
        let (inner, _) = unwrap_option(element);
        let other = std::cell::Cell::new(None);
        let items = items.inspect(|v| {
            let is_held = match inner {
                FieldType::Logical => v.as_bool().is_some(),
                FieldType::Integer(_) | FieldType::Position => v.is_number(),
                FieldType::Double(_) => node_number(*v).is_some(),
                _ => v.is_string(),
            };
            if !is_held && !v.is_null() {
                other.set(Some(v.kind()));
            }
        });
        let r: Robj = match inner {
            FieldType::Logical => Logicals::from_values(
                items.map(|v| v.as_bool().map(Rbool::from).unwrap_or_else(na_logical)),
            )
            .into(),
            FieldType::Integer(_) => Integers::from_values(items.map(|v| {
                v.number()
                    .map(|d| Rint::from(d as i32))
                    .unwrap_or_else(Rint::na)
            }))
            .into(),
            // Positions from 0, handed to R from 1.
            FieldType::Position => Integers::from_values(items.map(|v| {
                v.number()
                    .map(|d| Rint::from((d as i64 + crate::rview::R_POSITION_BASE) as i32))
                    .unwrap_or_else(Rint::na)
            }))
            .into(),
            FieldType::Double(_) => Doubles::from_values(items.map(|v| {
                if v.is_null() {
                    Rfloat::na()
                } else {
                    Rfloat::from(node_number(v).unwrap_or(f64::NAN))
                }
            }))
            .into(),
            FieldType::Character(_) => Strings::from_values(items.map(|v| match v.as_str() {
                Some(s) => Rstr::from(s),
                None => Rstr::na(),
            }))
            .into(),
            FieldType::Date => {
                let mut r: Robj = Doubles::from_values(items.map(|v| match v.as_str() {
                    Some(s) => Rfloat::from(date_days(s) as f64),
                    None => Rfloat::na(),
                }))
                .into();
                r.set_class(["Date"])?;
                r
            }
            // The instants of a document, in the zone of the type, or in the one
            // that the document of an open type states: a stated zone as `tzone`,
            // and an unset zone as `""`.
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
                let mut r: Robj = Doubles::from_values(items.map(|v| match v.as_str() {
                    Some(s) => Rfloat::from(datetime_micros(s) as f64 / 1e6),
                    None => Rfloat::na(),
                }))
                .into();
                r.set_class(["POSIXct", "POSIXt"])?;
                let zone = match inner {
                    FieldType::Posixct { zone, .. } => zone.as_deref(),
                    _ => zone,
                };
                r.set_attrib("tzone", zone.unwrap_or(""))?;
                r
            }
            FieldType::CivilDatetime => {
                let mut r: Robj = Doubles::from_values(items.map(|v| match v.as_str() {
                    Some(s) => Rfloat::from(civil_datetime_micros(s) as f64),
                    None => Rfloat::na(),
                }))
                .into();
                r.set_class(["r8_civil_datetime"])?;
                r
            }
            _ => return Err(decode_fault(DecodeFault::NotAtomic(inner.clone()))),
        };
        match other.get() {
            Some(kind) => Err(decode_fault(DecodeFault::Item {
                element: inner.clone(),
                kind,
            })),
            None => Ok(r),
        }
    }

    /// An atomic vector from an array node: a run of doubles copies in one
    /// call, and any other array is read item by item.
    fn sequence<'a, N: Node<'a>>(&self, seq: N, element: &FieldType) -> Result<Robj> {
        let (seq, zone) = document_instants(seq, element);
        if seq.array_len().is_none() {
            return Err(decode_fault(DecodeFault::Items { kind: seq.kind() }));
        }
        if let Some(run) = seq.f64_slice() {
            match unwrap_option(element).0 {
                // R's `NA_real_` is the run's `NA_real_`.
                FieldType::Double(_) => return Ok(Robj::from(run)),
                FieldType::Integer(_) => {
                    return Ok(Integers::from_values(run.iter().map(|&x| {
                        if x.to_bits() == rtemis_r8::abi::NA_DOUBLE_BITS {
                            Rint::na()
                        } else {
                            Rint::from(x as i32)
                        }
                    }))
                    .into());
                }
                FieldType::Position => {
                    let base = crate::rview::R_POSITION_BASE;
                    return Ok(Integers::from_values(run.iter().map(|&x| {
                        if x.to_bits() == rtemis_r8::abi::NA_DOUBLE_BITS {
                            Rint::na()
                        } else {
                            Rint::from((x as i64 + base) as i32)
                        }
                    }))
                    .into());
                }
                _ => {}
            }
        }
        self.atomic(items(seq), element, zone)
    }

    /// `(node, type) -> R value`: the stored R form of `v`, a value of the
    /// field type `ft` in its JSON form, such as an argument of a call
    /// document.
    pub(crate) fn value<'a, N: Node<'a>>(&self, v: N, ft: &FieldType) -> Result<Robj> {
        match ft {
            FieldType::Option { inner, .. } => {
                if v.is_null() {
                    Ok(crate::construct::null_of(ft))
                } else {
                    self.value(v, inner)
                }
            }
            _ if v.is_null() => Ok(().into()),
            FieldType::Logical
            | FieldType::Integer(_)
            | FieldType::Position
            | FieldType::Double(_)
            | FieldType::Character(_)
            | FieldType::Date
            | FieldType::Posixct { .. }
            | FieldType::PosixctOpen { .. }
            | FieldType::CivilDatetime => {
                let (v, zone) = document_instants(v, ft);
                self.atomic(std::iter::once(v), ft, zone)
            }
            FieldType::Raw => {
                let b = rtemis_r8::access::base64_decode(v.as_str().unwrap_or_default());
                Ok(Raw::from_bytes(&b).into())
            }
            FieldType::Factor { .. } | FieldType::FactorOpen { .. } => {
                let (levels, ordered) = ft.factor_parts().unwrap_or((None, false));
                self.factor(v, levels, ordered)
            }
            FieldType::Vec { element, .. } => {
                let (inner, _) = unwrap_option(element);
                if inner.is_scalar() {
                    self.sequence(v, element)
                } else {
                    let values = items(v)
                        .map(|e| self.value(e, element))
                        .collect::<Result<Vec<_>>>()?;
                    Ok(List::from_values(values).into())
                }
            }
            FieldType::BtreeMap { value, .. } | FieldType::IndexMap { value, .. } => {
                // The values of an ordered map state their own zones.
                let (v, zone) = document_instants(v, value);
                let (keys, values): (Vec<String>, Vec<N>) = match v.entries() {
                    Some(mut pairs) => {
                        pairs.sort_by(|a, b| a.0.cmp(b.0));
                        pairs.into_iter().map(|(k, x)| (k.to_string(), x)).unzip()
                    }
                    None => items(v)
                        .filter_map(|p| {
                            Some((p.get("name")?.as_str()?.to_string(), p.get("value")?))
                        })
                        .unzip(),
                };
                let (inner, _) = unwrap_option(value);
                let mut r = if inner.is_scalar() && matches!(ft, FieldType::BtreeMap { .. }) {
                    self.atomic(values.iter().copied(), value, zone)?
                } else {
                    let out = values
                        .iter()
                        .map(|&e| self.value(e, value))
                        .collect::<Result<Vec<_>>>()?;
                    List::from_values(out).into()
                };
                r.set_names(keys)?;
                Ok(r)
            }
            FieldType::SemiStructured => self.json(v),
            FieldType::HostClass { .. } => Ok(().into()),
            FieldType::File { .. } | FieldType::Directory { .. } => {
                crate::file_value::of_document(v, ft)
            }
            FieldType::Matrix { element, .. } | FieldType::Array { element, .. } => {
                self.dense(v, element)
            }
            FieldType::MatrixOf { of } => {
                let element = match self.lookup.find(of) {
                    Some(TypeDef::Struct(s)) => s
                        .fields
                        .first()
                        .map(|f| f.ty.clone())
                        .unwrap_or(FieldType::Logical),
                    _ => FieldType::Logical,
                };
                self.dense(v, &element)
            }
            FieldType::SparseMatrix { .. } => self.sparse(v),
            FieldType::Table { columns, .. } => self.table(v, columns),
            FieldType::TableOf { of } => {
                let fields = match self.lookup.find(of) {
                    Some(TypeDef::Struct(s)) => s.fields.clone(),
                    _ => Vec::new(),
                };
                self.table(v, &fields)
            }
            FieldType::Named { name } => self.named_type(v, name, None),
            FieldType::Dyn { r#trait } => {
                // The lookup reads the type member alone, and the value is
                // read in place.
                let member = |k: &str| v.get(k).and_then(|t| t.as_str());
                let (ty, _) = self.lookup.implementor(r#trait, &member).map_err(fail)?;
                self.named_type(v, &ty, None)
            }
            FieldType::Subtype { of } => {
                let given = v.get("$type").and_then(|t| t.as_str());
                let named = given.and_then(|t| QualifiedName::parse(t).ok());
                let ty = named.ok_or_else(|| decode_fault(DecodeFault::subtype(of, given)))?;
                self.named_type(v, &ty, None)
            }
        }
    }

    fn factor<'a, N: Node<'a>>(
        &self,
        v: N,
        levels: Option<&[Box<str>]>,
        ordered: bool,
    ) -> Result<Robj> {
        let (lv, codes): (Vec<String>, Vec<Rint>) = match (v.object_len(), levels) {
            (Some(_), _) => {
                let member = |k: &str, fault| v.get(k).ok_or_else(|| decode_fault(fault));
                let lv = member("levels", DecodeFault::FactorLevelsAbsent)?;
                let codes = member("codes", DecodeFault::FactorCodesAbsent)?;
                (
                    items(lv)
                        .map(|l| l.as_str().unwrap_or_default().to_string())
                        .collect(),
                    items(codes)
                        .map(|c| match c.number() {
                            Some(k) => Rint::from(k as i32),
                            None => Rint::na(),
                        })
                        .collect(),
                )
            }
            (None, Some(levels)) if v.array_len().is_some() => (
                levels.iter().map(|l| l.to_string()).collect(),
                items(v)
                    .map(|x| {
                        match x
                            .as_str()
                            .and_then(|s| levels.iter().position(|l| &**l == s))
                        {
                            Some(i) => Rint::from(i as i32 + 1),
                            None => Rint::na(),
                        }
                    })
                    .collect(),
            ),
            _ => return Err(decode_fault(DecodeFault::FactorForm)),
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

    fn dense<'a, N: Node<'a>>(&self, v: N, element: &FieldType) -> Result<Robj> {
        let mut r = match v.get("data") {
            Some(data) => self.sequence(data, element)?,
            None => self.atomic(std::iter::empty::<N>(), element, None)?,
        };
        let shape: Vec<i32> = v
            .get("shape")
            .map(|s| items(s).map(|d| d.number().unwrap_or(0.0) as i32).collect())
            .unwrap_or_default();
        r.set_attrib("dim", shape)?;
        if let Some(dn) = dimnames(v) {
            r.set_attrib("dimnames", dn)?;
        }
        Ok(r)
    }

    fn sparse<'a, N: Node<'a>>(&self, v: N) -> Result<Robj> {
        let ints = |k: &str| -> Robj {
            Integers::from_values(
                v.get(k)
                    .map(|a| {
                        items(a)
                            .map(|x| Rint::from(x.number().unwrap_or(0.0) as i32))
                            .collect::<Vec<_>>()
                    })
                    .unwrap_or_default(),
            )
            .into()
        };
        let x: Robj = match v.get("data") {
            // A `null` is `NA_real_`, as in a vector of doubles.
            Some(d) => self.sequence(d, &FieldType::Double(Default::default()))?,
            None => Doubles::from_values(std::iter::empty::<Rfloat>()).into(),
        };
        let f = R!("R8:::new_dgc")?;
        let f = f.as_function().ok_or_else(|| fail("R8:::new_dgc"))?;
        let dn = dimnames(v).map_or_else(|| Robj::from(()), Robj::from);
        crate::rust_stored::unscoped(|| {
            f.call(pairlist!(
                ints("indices"),
                ints("indptr"),
                x,
                ints("shape"),
                dn
            ))
        })
    }

    fn table<'a, N: Node<'a>, C: rtemis_r8::ir::Column>(
        &self,
        v: N,
        columns: &[C],
    ) -> Result<Robj> {
        let read = rtemis_r8::access::document_columns(v, columns);
        let (cols, _) = self.columns(&read, columns, table_len(v))?;
        let names = read.iter().map(|c| c.name);
        data_frame(v, cols, names)
    }

    /// The cells of each column `read` of a table document whose type
    /// declares `columns`, in their order, and the type that `$columns` lists
    /// for each extra column ([`rtemis_r8::access::DocumentColumn::extra_type`]). A column
    /// of other cells than one for each of the `rows` is refused: a table reads each column
    /// at every row.
    #[allow(clippy::type_complexity)]
    fn columns<'a, N: Node<'a>, C: rtemis_r8::ir::Column>(
        &self,
        read: &[rtemis_r8::access::DocumentColumn<'a, N>],
        columns: &[C],
        rows: i32,
    ) -> Result<(Vec<Robj>, Vec<Option<FieldType>>)> {
        let mut cols = Vec::with_capacity(read.len());
        let mut listed = Vec::with_capacity(read.len());
        for c in read {
            let (col, ty) = match c.declared {
                Some(j) => (self.column(c.cells, &columns[j].field().ty)?, None),
                None => {
                    let ty = c.extra_type().map_err(|f| fail(f.message()))?;
                    (self.column(c.cells, &ty)?, Some(ty))
                }
            };
            let rows = usize::try_from(rows).unwrap_or(0);
            if col.len() != rows {
                return Err(decode_fault(DecodeFault::ColumnCells {
                    column: c.name.to_string(),
                    cells: col.len(),
                    rows,
                }));
            }
            cols.push(col);
            listed.push(ty);
        }
        Ok((cols, listed))
    }

    /// The cells of a column of the type `ft`.
    fn column<'a, N: Node<'a>>(&self, cells: N, ft: &FieldType) -> Result<Robj> {
        match unwrap_option(ft).0.factor_parts() {
            Some((levels, ordered)) => self.factor(cells, levels, ordered),
            None => self.sequence(cells, ft),
        }
    }

    /// A value of the table `name`: its declared columns in the order of
    /// their declarations, then its extra columns in the order of `$order`
    /// ([`rtemis_r8::access::DocumentColumn::place`]), with each extra
    /// column's type and facts as the document lists them in `$columns` and
    /// `$facts`, which the metadata's builder stores where they differ from
    /// the default.
    fn named_table<'a, N: Node<'a>>(
        &self,
        v: N,
        name: &QualifiedName,
        def: &rtemis_r8::ir::TableDef,
    ) -> Result<Robj> {
        let read = rtemis_r8::access::document_columns(v, &def.columns);
        let (cols, mut listed) = self.columns(&read, &def.columns, table_len(v))?;
        let mut at: Vec<usize> = (0..read.len()).collect();
        at.sort_by_key(|&i| read[i].place(def.columns.len()));
        let names: Vec<&str> = at.iter().map(|&i| read[i].name).collect();
        let mut b = rtemis_r8::metadata::TableMetadata::builder(at.len());
        let mut marks = vec![false; at.len()];
        for (&i, mark) in at.iter().zip(&mut marks) {
            let Some(ty) = listed[i].take() else {
                b.push(None, Default::default());
                continue;
            };
            let (facts, unique) = read[i].column_facts().map_err(|f| fail(f.message()))?;
            b.push(Some(ty), facts);
            *mark = unique;
        }
        let df: Robj = List::from_values(at.iter().map(|&i| cols[i].clone())).into();
        let rows = u64::try_from(table_len(v)).unwrap_or(0);
        // The table's own rules, as `$rules` lists them.
        let rules = rtemis_r8::access::document_rules(v).map_err(|f| fail(f.message()))?;
        // The core has checked the cells of the marked columns.
        let meta = b.finish().with_rules(rules).with_unique(|i| marks[i]);
        unsafe { crate::table::value(name, df.get(), &names, meta, self.lookup, rows) }
    }

    /// A value of `type_semi_structured()` from its document: `{"$integer": n}` an
    /// integer, another number a double, an array an unnamed list, and an
    /// object a named list, its names in code-point order
    /// ([`crate::literal::semi_structured`]).
    pub(crate) fn json<'a, N: Node<'a>>(&self, v: N) -> Result<Robj> {
        let l = rtemis_r8::semi_structured::literal(
            rtemis_r8::access::JsonOf::V(v),
            rtemis_r8::validate::MAX_NESTING,
        )
        .map_err(|e| fail(e.to_string()))?;
        crate::literal::semi_structured(&l)
    }

    /// An R8 value of a named type; `original` supplies host-only fields.
    /// A member the value does not hold reads as `null`.
    pub(crate) fn named_type<'a, N: Node<'a>>(
        &self,
        v: N,
        name: &QualifiedName,
        original: Option<&Robj>,
    ) -> Result<Robj> {
        let def = (self.lookup.find(name)).ok_or_else(|| document_type_missing(name))?;
        let carry = |f: &FieldDef| -> Option<Robj> {
            if !matches!(unwrap_option(&f.ty).0, FieldType::HostClass { .. }) {
                return None;
            }
            original.and_then(|o| o.as_list()).and_then(|l| {
                l.iter()
                    .find(|(k, _)| *k == f.name.as_str())
                    .map(|(_, x)| x)
            })
        };
        let fields_of = |fields: &[FieldDef]| -> Result<Vec<Robj>> {
            fields
                .iter()
                .map(|f| match (carry(f), v.get(f.name.as_str())) {
                    (Some(x), _) => Ok(x),
                    (None, Some(x)) => self.value(x, &f.ty),
                    // An omitted member without a default is absent, R's
                    // form of the `null` of its type.
                    (None, None) if f.default.is_none() => Ok(crate::construct::null_of(&f.ty)),
                    (None, None) => Ok(().into()),
                })
                .collect()
        };
        let (values, variant) = match def {
            TypeDef::Table(t) => return self.named_table(v, name, t),
            TypeDef::Struct(s) => (fields_of(&s.fields)?, None),
            TypeDef::Enum(e) => {
                let unit_only = e
                    .variants
                    .iter()
                    .all(|x| matches!(x.kind, VariantKind::Unit));
                // Inside `type_dyn()`, a unit-only enum is an object of the type
                // member and its tag.
                let variant = if unit_only && v.object_len().is_none() {
                    v.as_str().unwrap_or_default().to_string()
                } else {
                    v.get(e.tag.as_str())
                        .and_then(Node::as_str)
                        .unwrap_or_default()
                        .to_string()
                };
                let fields = def.fields(Some(&variant), self.lookup);
                (fields_of(fields.unwrap_or_default())?, Some(variant))
            }
        };
        self.of_fields(name, values, variant.as_deref())
    }

    /// The R8 value of the named type `name`, of `variant` of an enum, from
    /// the R values of its fields in declared order: a value of class of the
    /// type, or the state that the codec of a Rust-stored type builds from
    /// the fields.
    pub(crate) fn of_fields(
        &self,
        name: &QualifiedName,
        values: Vec<Robj>,
        variant: Option<&str>,
    ) -> Result<Robj> {
        let r: Robj = List::from_values(values).into();
        let fields = unsafe { r.get() };
        let id = crate::value::identity(name, variant, self.lookup).map_err(|(_, m)| fail(m))?;
        // The codec of a Rust-stored type builds the state from the fields.
        let Some(vt) =
            crate::exports::codec(&name.to_string()).map_err(|e| fail(e.render(&RSyntax)))?
        else {
            return Ok(unsafe { Robj::from_sexp(crate::value::new(fields, id)) });
        };
        let state = match variant {
            None => crate::rust_stored::from_fields(vt, fields),
            Some(v) => crate::rust_stored::from_variant(vt, v, fields),
        }
        .map_err(|d| {
            let e = fail(d.render(&RSyntax));
            *self.refused.borrow_mut() = Some(d);
            e
        })?;
        Ok(unsafe { Robj::from_sexp(crate::rust_stored::wrap(vt, state, id)) })
    }
}

/// The R values of the nodes that a codec's reader reads as values.
struct Values<'a> {
    lookup: &'a dyn TypeLookup,
}

impl rtemis_r8::reader::HostValues for Values<'_> {
    fn value(
        &self,
        node: &rtemis_r8::tree::Tree,
        ty: &FieldType,
    ) -> std::result::Result<rtemis_r8::abi::Sexp, rtemis_r8::reader::HostFailure> {
        use crate::rust_stored::{Failed, blank, catch_jump, jumped, report};
        let decoder = Decoder::new(self.lookup);
        let mut out: rtemis_r8::abi::Sexp = std::ptr::null_mut();
        let mut failure = Box::new(blank());
        // A panic of R8's decoder is the record of `internal`.
        let status = report(
            &mut *failure,
            "R8 panicked while reading the value",
            std::panic::AssertUnwindSafe(|| {
                let v = catch_jump(|| decoder.value(rtemis_r8::tree::TreeRef::new(node), ty))
                    // A jump that no scope holds is the record of
                    // `host_call_failed`; no test reaches it.
                    .ok_or_else(|| jumped("R raised an error, or a handler of R left the call, while a value was read"))?
                    // The record of a Rust-stored value's codec inside the
                    // node, which refused; otherwise `internal`, since the
                    // decoder reads a node of a tree that R8 validated.
                    .map_err(|e| match decoder.take_refusal() {
                        Some(d) => Failed::Record(d),
                        None => Internal::record_of(
                            &Check::Service {
                                what: e.to_string(),
                            },
                            &RSyntax,
                        )
                        .into(),
                    })?;
                out = unsafe { v.get() }.cast();
                Ok(())
            }),
        );
        if status == rtemis_r8::abi::OK {
            Ok(out)
        } else {
            Err(rtemis_r8::reader::HostFailure {
                status,
                report: failure,
            })
        }
    }
}

// ------------------------------------------------------------- entry points

/// A diagnosis as an R list: `invariant` and `when`, the rule's expressions
/// as the lists `rule()` builds; `fields`, one line per field read
/// (`lo = 2`, `length(values) = 14`); `operands`, the computed operands'
/// values, named by their JSON Pointers into the invariant
/// ([`rtemis_r8::ir::Logic::pointer`]); `difference`, the first difference of
/// two vectors compared by `==`, or `NULL`; and `element`,
/// the line of the failing element, or `NULL`.
pub(crate) fn diagnosis_r(d: &rtemis_r8::rules::Diagnosis) -> Robj {
    let logic = |l: &Option<rtemis_r8::ir::Logic>| {
        l.as_ref()
            .and_then(|l| crate::irser::to_r(l).ok())
            .unwrap_or_else(|| Robj::from(()))
    };
    let fields: Vec<String> = d
        .fields
        .iter()
        .filter_map(|(p, s)| field_text(&r_path(p), s, &RSyntax))
        .chain(rtemis_r8::diagnostic::problems::kept_texts(d, &RSyntax))
        .collect();
    // An operand that a value does not show, such as the levels of a factor,
    // which `shown_value()` writes as a length, is left out.
    let shown: Vec<(String, String)> = d
        .operands
        .iter()
        .filter_map(|(at, s)| {
            let pointer = d.invariant.as_ref()?.pointer(at)?;
            Some((pointer, shown_value(s)?))
        })
        .collect();
    let mut operands = Robj::from(shown.iter().map(|(_, v)| v.as_str()).collect::<Vec<_>>());
    let _ = operands.set_names(shown.iter().map(|(p, _)| p.as_str()).collect::<Vec<_>>());
    let difference = (d.difference.as_ref()).map(|x| x.text(d.invariant.as_ref(), &RSyntax));
    let difference = difference.map_or(Robj::from(()), Robj::from);
    let element = d.element_text(&RSyntax).map_or(Robj::from(()), Robj::from);
    list!(
        invariant = logic(&d.invariant),
        when = logic(&d.when),
        fields = fields,
        operands = operands,
        difference = difference,
        element = element
    )
    .into()
}

/// The identity of an R8 value: the canonical text of its normalized form,
/// its content hash, and the paths of its host-only fields that hold a
/// value, written from the R objects in place.
///
/// @param x An R8 value.
/// @return List: `canonical`, `hash`, and `host_only`, or `errors`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_identity(x: Robj) -> Result<List> {
    crate::interrupt::interruptible(unsafe { x.get() }, || {
        let xs = unsafe { x.get() };
        let (q, docs) = value_type(xs)?;
        let lookup: &dyn TypeLookup = &*docs;
        let v = crate::rview::RView::Whole(xs);
        let errors = crate::construct::with_cache(|cache| {
            crate::checks::validate_access(v, &q, lookup, cache)
        });
        if !errors.is_empty() {
            return Ok(list!(errors = value_errors(&errors)));
        }
        let canonical = rtemis_r8::canonical::canonical_access(v, &q, lookup);
        let hash = value_hash(v, &q, lookup, 1);
        let host_only = rtemis_r8::canonical::host_only_paths(&q, v, lookup);
        Ok(list!(
            canonical = canonical,
            hash = hash,
            host_only = host_only
        ))
    })
}

/// The content hash of the valid value `v` of the registered type `q`, its
/// runs digested on `threads` threads, with the declaration hashes that the
/// registry keeps.
fn value_hash(
    v: crate::rview::RView<'_>,
    q: &QualifiedName,
    lookup: &dyn TypeLookup,
    threads: i32,
) -> String {
    let declaration = |t: &QualifiedName| crate::construct::registry_declaration_hash(t, lookup);
    let options = rtemis_r8::hash::HashOptions {
        threads: usize::try_from(threads).unwrap_or(1).max(1),
        declaration_hash: Some(&declaration),
        host_only: &[],
        sensitive: rtemis_r8::hash::SensitiveMode::Include,
        file_names: false,
    };
    let hash = rtemis_r8::hash::content_hash(v, q, lookup, &options);
    hash.unwrap_or_else(|_| unreachable!())
}

/// The content hash of an R8 value, streamed from the R objects in place.
///
/// @param x An R8 value.
/// @param n_threads Integer [1, Inf): The threads that digest the blocks of
///   its runs.
/// @return Character: The hash, or `list(errors = <problems>)`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_hash(x: Robj, n_threads: i32) -> Result<Robj> {
    crate::interrupt::interruptible(unsafe { x.get() }, || {
        let xs = unsafe { x.get() };
        let (q, docs) = value_type(xs)?;
        let lookup: &dyn TypeLookup = &*docs;
        let v = crate::rview::RView::Whole(xs);
        let errors = crate::construct::with_cache(|cache| {
            crate::checks::validate_access(v, &q, lookup, cache)
        });
        if !errors.is_empty() {
            return Ok(list!(errors = value_errors(&errors)).into());
        }
        Ok(value_hash(v, &q, lookup, n_threads).into())
    })
}

/// Whether two R8 values of one type are equal: the same normalized form,
/// and identical host-only fields, compared in place.
///
/// @param x,y R8 values.
/// @return Logical: One value; or the refusal of class `r8_refused` of a value
///   that is, or that holds, a value of another declaration than the registered
///   one, of a stale type, and of a value that a codec on which it depends
///   refuses.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_values_equal(x: Robj, y: Robj) -> Result<Robj> {
    let changed = |o: rtemis_r8::update::OtherDeclaration| {
        let m = DeclarationChanged {
            subject: ChangedValue::Compared,
            message: o.message(&RSyntax),
        };
        Ok(crate::table::refusal(&Diagnostic::message(&m, &RSyntax)))
    };
    crate::interrupt::interruptible(unsafe { x.get() }, || {
        let (xs, ys) = unsafe { (x.get(), y.get()) };
        let (q, docs) = value_type(xs)?;
        if crate::value::type_name(ys).as_deref() != Some(&q.to_string()) {
            return Ok(false.into());
        }
        if let Some(o) = crate::value::other(xs).or_else(|| crate::value::other(ys)) {
            return changed(o);
        }
        let lookup: &dyn TypeLookup = &*docs;
        if lookup.is_stale(&q) {
            let stale = StaleType::of(&q, lookup).relation();
            return Ok(crate::table::refusal(&Diagnostic::refusal(
                &stale, &RSyntax,
            )));
        }
        let refused = [xs, ys].into_iter().find_map(crate::value::refusal);
        if let Some(d) = refused {
            return Ok(crate::table::refusal(&d));
        }
        let (eq, met) = crate::value::meeting(|| {
            rtemis_r8::equal::equal_access(
                &q,
                crate::rview::RView::Whole(xs),
                crate::rview::RView::Whole(ys),
                lookup,
            )
        });
        if let Some(o) = met.and_then(crate::value::other) {
            return changed(o);
        }
        Ok(eq.into())
    })
}

/// The qualified type of an R8 value, with the registry's documents and their
/// compiled types.
fn value_type(x: SEXP) -> Result<(QualifiedName, std::sync::Arc<rtemis_r8::compiled::Snapshot>)> {
    let type_name = crate::value::type_name(x).ok_or_else(|| fail("not an R8 value"))?;
    let q = QualifiedName::parse(&type_name).map_err(|e| fail(e.to_string()))?;
    let docs = registry().snapshot();
    Ok((q, docs))
}

/// Writes an R8 value as a document, from the R objects in place.
///
/// @param x An R8 value.
/// @param declarations Logical: The document holds the declarations.
/// @param sensitive Logical: The document holds the content of sensitive fields.
/// @return List: `list(json = <text>)` or `list(errors = <problems>)`; or an object of
///   class `r8_refused` for sensitive content that the document withholds
///   (`rtemis_r8::canonical::document_unless_sensitive()`).
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_to_document(x: Robj, declarations: bool, sensitive: bool) -> Result<Robj> {
    crate::interrupt::interruptible(unsafe { x.get() }, || {
        let xs = unsafe { x.get() };
        let (q, docs) = value_type(xs)?;
        let lookup: &dyn TypeLookup = &*docs;
        let v = crate::rview::RView::Whole(xs);
        let errors = crate::construct::with_cache(|cache| {
            crate::checks::validate_access(v, &q, lookup, cache)
        });
        if !errors.is_empty() {
            return Ok(list!(errors = value_errors(&errors)).into());
        }
        let hash = |q: &QualifiedName| crate::construct::registry_value_hash(q, lookup);
        let holds = JsonContent {
            declarations,
            sensitive,
            paths: false,
        };
        let json = match document_unless_sensitive(v, &q, lookup, holds, &hash) {
            Ok(json) => json,
            Err(found) => return Ok(refusal(&json_refusal(&found, None, &RSyntax))),
        };
        if json.len() > i32::MAX as usize {
            return Err(fail(format!(
                "the document takes {}, and R holds at most 2 GiB in one string; write the value with r8write_rds()",
                rtemis_r8::text::format_size(json.len() as u64)
            )));
        }
        Ok(list!(json = json).into())
    })
}

/// Reads a document of a type into an R8 value.
///
/// @param text Character: The document.
/// @param type_name Character: The qualified type name.
/// @param any Logical: A document of other declarations than the registered ones
///   is read as one of these.
/// @return List: `list(value = <R8 value>)`; `list(errors = <problems>,
///   unregistered = <the qualified names of the types that the document names
///   and the registry does not hold, each once, in the problems' order>,
///   namespaces = <their namespaces as `QualifiedName` reads them, each once,
///   in that order>)`; or
///   `list(refused = <r8_refused>)`, the refusal of a Rust-stored type's codec.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_from_document(
    text: crate::utf8::Utf8,
    type_name: crate::utf8::Utf8,
    any: bool,
) -> Result<List> {
    crate::interrupt::interruptible_if(text.len() > 1 << 20, || {
        let text: &str = &text;
        let type_name: &str = &type_name;
        let q = QualifiedName::parse(type_name).map_err(|e| fail(e.to_string()))?;
        let docs = crate::declare::snapshot()?;
        // The value as a compact tree, which holds a run of numbers in 8 B an
        // item; the conversion to R and a codec's reader read it in place.
        let hash = |q: &QualifiedName| crate::construct::registry_value_hash(q, &*docs);
        let options = rtemis_r8::canonical::ReadOptions {
            any_declaration: any,
            hash: &hash,
        };
        let tree = match crate::construct::with_cache(|cache| {
            rtemis_r8::canonical::read_tree_with(text, &q, &*docs, cache, options)
        }) {
            Ok(t) => t,
            Err(e) => {
                let unknown = ValueError::unregistered_types(&e);
                let mut namespaces: Vec<String> = Vec::new();
                for q in &unknown {
                    let ns = QualifiedName::parse(q).map_or(q.clone(), |n| n.namespace.to_string());
                    if !namespaces.contains(&ns) {
                        namespaces.push(ns);
                    }
                }
                return Ok(list!(
                    errors = value_errors(&e),
                    unregistered = unknown,
                    namespaces = namespaces
                ));
            }
        };
        let v = rtemis_r8::tree::TreeRef::new(&tree);
        let lookup: &dyn TypeLookup = &*docs;
        // A Rust-stored struct or enum: the codec builds the state from the
        // read value through `from_reader`; the state's variant is checked against
        // the document's, and the codec receives no JSON text.
        let codec = crate::exports::codec(type_name).map_err(|e| fail(e.render(&RSyntax)))?;
        if let (Some(def), Some(vt)) = (lookup.find(&q), codec) {
            let values = Values { lookup };
            let lent = rtemis_r8::reader::TreeReader::new(&values, &RSyntax);
            let reader = lent.table();
            let state = match crate::rust_stored::from_reader(
                vt,
                &reader,
                rtemis_r8::reader::node(&tree),
            ) {
                Ok(state) => state,
                // The codec's refusal, which R raises.
                Err(d) => return Ok(list!(refused = crate::table::refusal(&d))),
            };
            let variant = crate::rust_stored::state_variant(vt, state);
            // The codec's state of another variant than the enum declares, or
            // than the document names: the record of `codec_variant`, which R
            // raises, after the state is dropped.
            let refused = |form, expected: Option<&str>| {
                if let Some(d) = unsafe { (*vt).drop } {
                    unsafe { d(state) };
                }
                let m = CodecVariant {
                    form,
                    type_name: q.to_string(),
                    state: variant.clone(),
                    expected: expected.map(String::from),
                };
                let d = rtemis_r8::diagnostic::Diagnostic::message(&m, &RSyntax);
                Ok(list!(refused = crate::table::refusal(&d)))
            };
            let Ok(id) = crate::value::identity(&q, variant.as_deref(), lookup) else {
                return refused(VariantMismatch::Undeclared, None);
            };
            if let TypeDef::Enum(e) = def {
                let read = match &tree {
                    rtemis_r8::tree::Tree::Str(s) => Some(&**s),
                    other => match other.get(e.tag.as_str()) {
                        Some(rtemis_r8::tree::Tree::Str(s)) => Some(&**s),
                        _ => None,
                    },
                };
                if read != variant.as_deref() {
                    return refused(VariantMismatch::Read, read);
                }
            }
            let value = unsafe { Robj::from_sexp(crate::rust_stored::wrap(vt, state, id)) };
            return Ok(list!(value = value));
        }
        // A Rust-stored value inside it whose codec refuses: the codec's
        // refusal, which R raises.
        let decoder = Decoder::new(&*docs);
        match decoder.named_type(v, &q, None) {
            Ok(value) => Ok(list!(value = value)),
            Err(e) => match decoder.take_refusal() {
                Some(d) => Ok(list!(refused = crate::table::refusal(&d))),
                None => Err(e),
            },
        }
    })
}

/// Resolves a struct value: given its fields, with context fields filled by
/// the caller, evaluates each absent computed field in dependency order over
/// the R objects in place, then constructs the value in place. The changes
/// that the fields' stored forms make are the call's message, which the caller
/// raises (`crate::conversion`).
///
/// @param fields List: The fields, by name.
/// @param type_name Character: The qualified struct name.
/// @return List: `list(value = <R8 value>)` or `list(errors = <problems>)`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_resolve_value(fields: Robj, type_name: crate::utf8::Utf8) -> Result<List> {
    crate::interrupt::interruptible(unsafe { fields.get() }, || {
        let type_name: &str = &type_name;
        use extendr_ffi::{
            R_xlen_t, Rf_allocVector, Rf_protect, Rf_unprotect, SET_VECTOR_ELT, SEXPTYPE,
            VECTOR_ELT,
        };
        use rtemis_r8::rules::{Computed, resolve_computed};
        let q = QualifiedName::parse(type_name).map_err(|e| fail(e.to_string()))?;
        let docs = registry().snapshot();
        let lookup: &dyn TypeLookup = &*docs;
        let Some(TypeDef::Struct(def)) = lookup.find(&q) else {
            return Err(fail(format!("`{type_name}` is not a registered struct")));
        };
        // A working copy of the fields list, which the computed values fill.
        let fs = unsafe { fields.get() };
        let n = crate::rview::xlen(fs);
        let work = unsafe {
            let w = Rf_protect(Rf_allocVector(SEXPTYPE::VECSXP, n as R_xlen_t));
            for i in 0..n {
                SET_VECTOR_ELT(w, i as R_xlen_t, VECTOR_ELT(fs, i as R_xlen_t));
            }
            let r = Robj::from_sexp(w);
            Rf_unprotect(1);
            r
        };
        let ws = unsafe { work.get() };
        unsafe {
            extendr_ffi::Rf_setAttrib(
                ws,
                crate::rview::sym_names(),
                crate::rview::attr(fs, crate::rview::sym_names()),
            );
        }
        let names = crate::rview::strings(crate::rview::attr(fs, crate::rview::sym_names()));
        let view = crate::rview::RView::Draft(ws, "", None);
        let errors = resolve_computed(def, lookup, view, |f, x| {
            let Some(i) = (names.iter()).position(|k| k.as_deref() == Some(f.name.as_str())) else {
                return Ok(None);
            };
            let r = match x {
                Computed::Scalar(x) => crate::construct::scalar_to_r(&x, &f.ty)?,
                Computed::Value(v) => v.robj()?,
            };
            unsafe { SET_VECTOR_ELT(ws, i as R_xlen_t, r.get()) };
            Ok::<_, Error>(Some(view))
        })?;
        if !errors.is_empty() {
            return Ok(list!(errors = value_errors(&errors)));
        }
        let checked = crate::construct::with_cache(|cache| {
            crate::checks::check_access(
                crate::rview::RView::Draft(ws, "", None),
                &q,
                lookup,
                cache,
                Default::default(),
            )
        });
        if !checked.errors.is_empty() {
            return Ok(list!(errors = value_errors(&checked.errors)));
        }
        let value = crate::construct::assemble(ws, &q, "", false, lookup)?;
        crate::conversion::note(
            crate::conversion::given_values_of_type(type_name, ""),
            checked.changes,
        );
        Ok(list!(value = value))
    })
}

/// Validates an R object against a field type, in place.
///
/// @param x Object.
/// @param columns List: The columns of a table by name, held against a type of
///   tables, or `NULL`.
/// @param type An R8 field type or type object.
/// @param name Character: The object, as a problem names it; `""` for a table
///   that the call builds, whose problems name its columns alone.
/// @return `NULL`, or `list(errors = <problems>)`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_check_object(x: Robj, columns: Robj, r#type: Robj, name: crate::utf8::Utf8) -> Result<Robj> {
    let xs = unsafe { x.get() };
    let columns = unsafe { columns.get() };
    let ty =
        crate::fieldtype::field_type(unsafe { r#type.get() }).map_err(|e| fail(e.to_string()))?;
    crate::interrupt::interruptible(xs, || {
        let docs = registry().snapshot();
        let lookup: &dyn TypeLookup = &*docs;
        let mut errors = crate::construct::with_cache(|cache| {
            use crate::checks::{validate_access, validate_field_access};
            if crate::rview::is_null(columns) {
                if let FieldType::Named { name } = &ty {
                    let found = crate::rview::value_attributes(xs);
                    if !found.attributes.is_empty() {
                        return vec![rtemis_r8::validate::value_attributes_error(
                            found,
                            name.clone(),
                        )];
                    }
                }
                let v = crate::rview::RView::Whole(xs);
                return validate_field_access(v, &ty, lookup, cache);
            }
            let v = crate::rview::RView::Draft(columns, "", None);
            match &ty {
                FieldType::Named { name } => validate_access(v, name, lookup, cache),
                ty => validate_field_access(v, ty, lookup, cache),
            }
        });
        errors.extend(crate::table::unit_problems(xs, &ty, lookup));
        for e in errors.iter_mut().filter(|_| !name.is_empty()) {
            e.path = format!("/{}{}", pointer_token(&name), e.path);
            e.segments
                .insert(0, rtemis_r8::problem::Segment::Field(name.to_string()));
            if let Some(text) = e.sentence(&rtemis_r8::problem::Neutral) {
                e.message = text;
            }
        }
        if errors.is_empty() {
            Ok(().into())
        } else {
            Ok(list!(errors = value_errors(&errors)).into())
        }
    })
}

/// Validates an R8 value in place: the problems of its type, and each column
/// or field that is stored in another form than its type declares.
///
/// @param x An R8 value.
/// @return `NULL`, or `list(errors = <problems>)`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_check(x: Robj) -> Result<Robj> {
    crate::interrupt::interruptible(unsafe { x.get() }, || {
        let xs = unsafe { x.get() };
        let (q, docs) = value_type(xs)?;
        let lookup: &dyn TypeLookup = &*docs;
        // A value that carries attributes or the S4 bit beyond those of R8's
        // values is refused, as every function that builds a new value from
        // it refuses it.
        let found = crate::rview::value_attributes(xs);
        if !found.attributes.is_empty() {
            let e = rtemis_r8::validate::value_attributes_error(found, q);
            return Ok(list!(errors = value_errors(&[e])).into());
        }
        let checked = crate::construct::with_cache(|cache| {
            let options = rtemis_r8::validate::Options::default();
            let x = crate::rview::RView::Whole(xs);
            crate::checks::check_access(x, &q, lookup, cache, options)
        });
        let mut errors = checked.errors;
        let stored: Vec<_> = (checked.changes.iter())
            .filter_map(|c| c.problem())
            .collect();
        let columns: Vec<String> = (stored.iter())
            .filter_map(|e| match e.segments.as_slice() {
                [Segment::Column(name)] => Some(name.clone()),
                _ => None,
            })
            .collect();
        errors.extend(stored);
        if errors.is_empty() {
            return Ok(().into());
        }
        let closing = (!columns.is_empty()).then(|| SiteSuggestion::StoreAsDeclared {
            of: "x".to_string(),
            columns,
        });
        let errors = value_errors_with(&errors, closing.into_iter().collect());
        Ok(list!(errors = errors).into())
    })
}

extendr_module! {
    mod values;
    fn r8_resolve_value;
    fn r8_value_identity;
    fn r8_values_equal;
    fn r8_value_hash;
    fn r8_value_check;
    fn r8_check_object;
    fn r8_value_to_document;
    fn r8_value_from_document;
}
