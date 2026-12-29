//! Equality of two values of one type, in one host form.
//!
//! [`equal_access`] decides whether two valid values of a type are equal,
//! without writing either: it walks both values by the declared type and
//! stops at the first difference. Numbers are equal when their canonical
//! forms are (`-0` equals `0`, a `NaN` equals a `NaN`, and a missing value
//! equals only a missing value); an absent field with a default equals its
//! default; members of maps and tables compare by name; a value of
//! `type_semi_structured()` equals another of the same kinds, an integer and a double
//! being two kinds. Host-only fields compare with [`Access::identical`]. Two
//! handles to the same object are equal without a read ([`Access::same`]).
//! A comparison that pairs no members, a default against a present value,
//! compares the digests of the walk of `R8V2` (`hash::Digests`).
//!
//! A rule's `==` walks the same way (`rule_equal()`), except that an integer
//! and a double of `type_semi_structured()` compare as numbers at every depth.

use std::borrow::Cow;

use crate::access::{Access, Read, SemiNode, same_dimnames};
use crate::hash::Digests;
use crate::ir::{FieldDef, FieldType, TypeDef};
use crate::name::QualifiedName;
use crate::name_index::{NameIndex, declared_at};
use crate::rules::TypeLookup;

fn unwrap_option(ft: &FieldType) -> &FieldType {
    match ft {
        FieldType::Option { inner, .. } => inner,
        other => other,
    }
}

/// Doubles equal in the canonical form.
#[inline]
fn double_eq(a: f64, b: f64) -> bool {
    a == b || (a.is_nan() && b.is_nan())
}

/// Whether two columns of doubles, of the same length, are equal cell by cell:
/// a missing cell equals only a missing cell, a `NaN` a `NaN`, and `-0` `0`.
pub(crate) fn double_cells_equal(a: &[f64], b: &[f64]) -> bool {
    a.iter().zip(b).all(|(&p, &q)| {
        let (na_p, na_q) = (crate::access::is_na_real(p), crate::access::is_na_real(q));
        if na_p || na_q {
            na_p && na_q
        } else {
            double_eq(p, q)
        }
    })
}

/// [`double_cells_equal()`], where a missing cell and a `NaN`, which is a missing value
/// whose reason is "NaN", are equal.
pub(crate) fn double_cells_equal_but_reasons(a: &[f64], b: &[f64]) -> bool {
    a.iter().zip(b).all(|(&p, &q)| double_eq(p, q))
}

/// Whether two valid values of the named type `ty` are equal.
pub fn equal_access<'a, A: Access<'a>>(
    ty: &QualifiedName,
    a: A,
    b: A,
    lookup: &dyn TypeLookup,
) -> bool {
    Eq {
        lookup,
        numbers: false,
        reasons: true,
    }
    .named_type(ty, a, b)
}

/// [`equal_access()`], where two missing values are equal whatever their reasons: a `NaN`
/// equals a missing value, as in the `==` of a host that reads both as one object.
pub fn equal_access_but_reasons<'a, A: Access<'a>>(
    ty: &QualifiedName,
    a: A,
    b: A,
    lookup: &dyn TypeLookup,
) -> bool {
    Eq {
        lookup,
        numbers: false,
        reasons: false,
    }
    .named_type(ty, a, b)
}

/// Whether two valid values of the field type `ft` are equal under a rule's
/// `==`: equal by [`equal_access`]'s walk, except that an integer and a
/// double of `type_semi_structured()` compare as numbers at every depth, as
/// the typed fields of a rule do, so that `12L` and `12` are equal there.
pub(crate) fn rule_equal<'a, A: Access<'a>>(
    ft: &FieldType,
    a: A,
    b: A,
    lookup: &dyn TypeLookup,
) -> bool {
    Eq {
        lookup,
        numbers: true,
        reasons: true,
    }
    .value(ft, a, b)
}

/// Whether a value of `ta` and a value of `tb` have one digest of the walk of
/// `R8V2` in which an integer enters as the double of its value
/// ([`Digests::numeric`]): a rule's `==` of two values that no declared type
/// pairs, in which an integer and a double compare as numbers.
pub(crate) fn canonical_equal<'a, A: Access<'a>>(
    ta: &FieldType,
    a: A,
    tb: &FieldType,
    b: A,
    lookup: &dyn TypeLookup,
) -> bool {
    let mut d = Digests::numeric(lookup);
    d.of(ta, a) == d.of(tb, b)
}

/// Whether `v`, a value of `ft`, is a `NaN` of a double or of an option of one.
fn is_nan_of<'a, A: Access<'a>>(ft: &FieldType, v: A) -> bool {
    matches!(unwrap_option(ft), FieldType::Double(_)) && v.double().is_ok_and(f64::is_nan)
}

struct Eq<'l> {
    lookup: &'l dyn TypeLookup,
    /// Whether an integer and a double of `type_semi_structured()` compare as numbers,
    /// as in a rule's `==` ([`rule_equal`]).
    numbers: bool,
    /// Whether two missing values of different reasons, a `NaN` and another, are unequal.
    reasons: bool,
}

/// Whether two files, or two directories, are equal. A function of its own, so that the
/// frame of each level of a nested value holds none of it.
#[inline(never)]
fn files<'a, A: Access<'a>>(ft: &FieldType, a: A, b: A) -> bool {
    match ft {
        FieldType::File { .. } => matches!((a.file(ft), b.file(ft)), (Ok(x), Ok(y)) if x == y),
        _ => matches!((a.directory(ft), b.directory(ft)), (Ok(x), Ok(y)) if x == y),
    }
}

impl Eq<'_> {
    /// The digest of the walk of `R8V2` of a value of `ft`, for a default
    /// against a present value, which pairs no members; under `numbers`,
    /// each integer enters as the double of its value
    /// ([`Digests::numeric`]).
    fn digest<'a, B: Access<'a>>(&self, ft: &FieldType, v: B) -> [u8; 32] {
        if self.numbers {
            Digests::numeric(self.lookup).of(ft, v)
        } else {
            Digests::new(self.lookup).of(ft, v)
        }
    }

    /// Two values of `type_semi_structured()`: the same kind at every node, an integer
    /// and a double being two kinds, and under `numbers` one kind, compared
    /// as the double of the integer; equal scalars, `-0` equal to `0`; lists
    /// of equal items; and maps of the same names, in code-point order, with
    /// equal values.
    fn semi_structured<'a, A: Access<'a>>(&self, a: A, b: A) -> bool {
        crate::progress::tick();
        match (a.semi_structured(), b.semi_structured()) {
            (Ok(SemiNode::Null), Ok(SemiNode::Null)) => true,
            (Ok(SemiNode::Logical(x)), Ok(SemiNode::Logical(y))) => x == y,
            (Ok(SemiNode::Integer(x)), Ok(SemiNode::Integer(y))) => x == y,
            (Ok(SemiNode::Double(x)), Ok(SemiNode::Double(y))) => double_eq(x, y),
            (Ok(SemiNode::Integer(x)), Ok(SemiNode::Double(y)))
            | (Ok(SemiNode::Double(y)), Ok(SemiNode::Integer(x)))
                if self.numbers =>
            {
                double_eq(f64::from(x), y)
            }
            (Ok(SemiNode::Character(x)), Ok(SemiNode::Character(y))) => x == y,
            (Ok(SemiNode::List(n)), Ok(SemiNode::List(m))) => {
                n == m && (0..n).all(|i| self.semi_structured(a.item(i), b.item(i)))
            }
            (Ok(SemiNode::Map(mut x)), Ok(SemiNode::Map(mut y))) => {
                if x.len() != y.len() {
                    return false;
                }
                x.sort_by(|p, q| p.0.cmp(&q.0));
                y.sort_by(|p, q| p.0.cmp(&q.0));
                x.into_iter()
                    .zip(y)
                    .all(|((k, u), (l, w))| k == l && self.semi_structured(u, w))
            }
            _ => false,
        }
    }

    fn value<'a, A: Access<'a>>(&self, ft: &FieldType, a: A, b: A) -> bool {
        crate::progress::tick();
        if a.same(b) {
            return true;
        }
        match (
            crate::access::absent_at(a, ft),
            crate::access::absent_at(b, ft),
        ) {
            (true, true) => return true,
            (true, false) => return !self.reasons && is_nan_of(ft, b),
            (false, true) => return !self.reasons && is_nan_of(ft, a),
            _ => {}
        }
        let lookup = self.lookup;
        match ft {
            FieldType::Option { inner, .. } => self.value(inner, a, b),
            FieldType::Logical => a.logical().ok() == b.logical().ok(),
            FieldType::Integer(_) => a.integer().ok() == b.integer().ok(),
            FieldType::Position => a.position().ok() == b.position().ok(),
            FieldType::Double(_) => match (a.double(), b.double()) {
                (Ok(x), Ok(y)) => double_eq(x, y),
                _ => false,
            },
            FieldType::Character(_) => a.character().ok() == b.character().ok(),
            FieldType::Date => a.date().ok() == b.date().ok(),
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
                a.datetime().ok() == b.datetime().ok()
            }
            FieldType::CivilDatetime => a.civil_datetime().ok() == b.civil_datetime().ok(),
            FieldType::Raw => a.bytes().ok() == b.bytes().ok(),
            FieldType::HostClass { .. } => a.identical(b),
            FieldType::File { .. } | FieldType::Directory { .. } => files(ft, a, b),
            FieldType::Vec { element, .. } => match (a.vec(element), b.vec(element)) {
                (Ok(n), Ok(m)) if n == m => self.sequence(element, a, b, n),
                _ => false,
            },
            FieldType::Matrix { element, .. } | FieldType::Array { element, .. } => {
                self.dense(element, a, b)
            }
            FieldType::MatrixOf { of } => match lookup.find(of) {
                Some(TypeDef::Struct(s)) => match s.fields.first() {
                    Some(f) => self.dense(&f.ty, a, b),
                    None => true,
                },
                _ => false,
            },
            FieldType::Named { name } => self.named_type(name, a, b),
            FieldType::Dyn { .. } | FieldType::Subtype { .. } => {
                match (
                    crate::access::concrete(a, ft, lookup),
                    crate::access::concrete(b, ft, lookup),
                ) {
                    (Some(Ok((x, _))), Some(Ok((y, _)))) if x == y => self.named_type(&x, a, b),
                    _ => false,
                }
            }
            FieldType::Factor { .. } | FieldType::FactorOpen { .. } => {
                let (levels, ordered) = ft.factor_parts().unwrap_or((None, false));
                self.factor(levels, ordered, a, b)
            }
            FieldType::SparseMatrix { element, .. } => self.sparse(element, a, b),
            FieldType::Table { columns, open, .. } => self.table(columns, *open, a, b),
            FieldType::TableOf { of } => match lookup.find(of) {
                Some(TypeDef::Struct(s)) => self.table(&s.fields, false, a, b),
                _ => false,
            },
            FieldType::BtreeMap { value, .. } => self.map(value, false, a, b),
            FieldType::IndexMap { value, .. } => self.map(value, true, a, b),
            FieldType::SemiStructured => self.semi_structured(a, b),
        }
    }

    /// Items `0..n` of two sequences of `element`: plain arrays compared as
    /// slices, other host forms read block by block, stopping at the first
    /// difference.
    fn sequence<'a, A: Access<'a>>(&self, element: &FieldType, a: A, b: A, n: usize) -> bool {
        let inner = unwrap_option(element);
        match inner {
            FieldType::Double(_) => {
                if let (Some(x), Some(y)) = (a.f64_slice(), b.f64_slice()) {
                    let equal = match self.reasons {
                        true => double_cells_equal,
                        false => double_cells_equal_but_reasons,
                    };
                    return x.len() >= n && y.len() >= n && equal(&x[..n], &y[..n]);
                }
                blocks(
                    n,
                    |s, e, out| a.each_double_in(s, e, |_, r| out.push(r)),
                    |s, e, out| b.each_double_in(s, e, |_, r| out.push(r)),
                    |p, q| match (p, q) {
                        (Some(p), Some(q)) => double_eq(*p, *q),
                        (None, None) => true,
                        (Some(x), None) | (None, Some(x)) => !self.reasons && x.is_nan(),
                    },
                )
            }
            FieldType::Integer(_) => {
                if let (Some(x), Some(y)) = (a.i32_slice(), b.i32_slice()) {
                    return x.len() >= n && y.len() >= n && x[..n] == y[..n];
                }
                blocks(
                    n,
                    |s, e, out| a.each_integer_in(s, e, |_, r| out.push(r)),
                    |s, e, out| b.each_integer_in(s, e, |_, r| out.push(r)),
                    |p, q| p == q,
                )
            }
            FieldType::Position => {
                if let (Some(x), Some(y)) = (a.position_slice(), b.position_slice()) {
                    return x.len() >= n && y.len() >= n && x.take(n).same(&y.take(n));
                }
                blocks(
                    n,
                    |s, e, out| a.each_position_in(s, e, |_, r| out.push(r)),
                    |s, e, out| b.each_position_in(s, e, |_, r| out.push(r)),
                    |p, q| p == q,
                )
            }
            FieldType::Logical => blocks(
                n,
                |s, e, out| a.each_logical_in(s, e, |_, r| out.push(r)),
                |s, e, out| b.each_logical_in(s, e, |_, r| out.push(r)),
                |p, q| p == q,
            ),
            FieldType::Character(_) => blocks(
                n,
                |s, e, out| a.each_character_in(s, e, |_, r| out.push(r)),
                |s, e, out| b.each_character_in(s, e, |_, r| out.push(r)),
                |p: &Option<Cow<'a, str>>, q| p == q,
            ),
            FieldType::Date => blocks(
                n,
                |s, e, out| a.each_date_in(s, e, |_, r| out.push(r)),
                |s, e, out| b.each_date_in(s, e, |_, r| out.push(r)),
                |p, q| p == q,
            ),
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
                if let Some(same) = same_counts(a, b, n) {
                    return same;
                }
                blocks(
                    n,
                    |s, e, out| a.each_datetime_in(s, e, |_, r| out.push(r)),
                    |s, e, out| b.each_datetime_in(s, e, |_, r| out.push(r)),
                    |p, q| p == q,
                )
            }
            FieldType::CivilDatetime => {
                if let Some(same) = same_counts(a, b, n) {
                    return same;
                }
                blocks(
                    n,
                    |s, e, out| a.each_civil_datetime_in(s, e, |_, r| out.push(r)),
                    |s, e, out| b.each_civil_datetime_in(s, e, |_, r| out.push(r)),
                    |p, q| p == q,
                )
            }
            _ => (0..n).all(|i| self.value(element, a.item(i), b.item(i))),
        }
    }

    /// Two factors: by label per cell for declared levels, by levels and
    /// codes otherwise, as their canonical forms are written.
    fn factor<'a, A: Access<'a>>(
        &self,
        declared: Option<&[Box<str>]>,
        ordered: bool,
        a: A,
        b: A,
    ) -> bool {
        let (Ok(x), Ok(y)) = (a.factor(declared, ordered), b.factor(declared, ordered)) else {
            return false;
        };
        let n = x.codes.len();
        if y.codes.len() != n {
            return false;
        }
        // With the same levels, the codes compare as they are. With other
        // levels of a declared set, each of x's codes translates through one
        // table to y's code of the same level, 0 for a level y lacks.
        let map: Option<Vec<i32>> = if x.levels == y.levels {
            None
        } else if declared.is_none() {
            return false;
        } else {
            let index: std::collections::HashMap<&str, i32> = y
                .levels
                .iter()
                .enumerate()
                .map(|(k, l)| (l.as_ref(), k as i32 + 1))
                .collect();
            Some(
                x.levels
                    .iter()
                    .map(|l| index.get(l.as_ref()).copied().unwrap_or(0))
                    .collect(),
            )
        };
        if map.is_none()
            && let (Some(p), Some(q)) = (x.codes.slice(), y.codes.slice())
        {
            return p == q;
        }
        // A code outside its levels reads as missing, as a lookup of its
        // level does.
        let norm = |c: i32, k: usize| -> Option<i32> {
            ((c as u32).wrapping_sub(1) < k as u32).then_some(c)
        };
        let (kx, ky) = (x.levels.len(), y.levels.len());
        let mut bx = vec![0i32; n.min(4096)];
        let mut by = vec![0i32; n.min(4096)];
        let mut start = 0;
        while start < n {
            let got = x.codes.read(start, &mut bx);
            if got == 0 || y.codes.read(start, &mut by) != got {
                return false;
            }
            let same = bx[..got].iter().zip(&by[..got]).all(|(&a, &b)| {
                let a = norm(a, kx);
                let b = norm(b, ky);
                match (&map, a) {
                    (None, _) => a == b,
                    (Some(_), None) => b.is_none(),
                    (Some(m), Some(c)) => m[c as usize - 1] != 0 && Some(m[c as usize - 1]) == b,
                }
            });
            if !same {
                return false;
            }
            start += got;
        }
        true
    }

    /// Two sparse matrices: shape, structure, and stored values.
    fn sparse<'a, A: Access<'a>>(&self, element: &FieldType, a: A, b: A) -> bool {
        match (a.sparse(element), b.sparse(element)) {
            (Ok(x), Ok(y)) => {
                x.shape == y.shape
                    && x.len == y.len
                    && x.indptr.same(&y.indptr)
                    && x.indices.same(&y.indices)
                    && same_dimnames(&x.dimnames, &y.dimnames)
                    && self.sequence(element, x.data, y.data, x.len)
            }
            _ => false,
        }
    }

    /// Two tables: rows, their own rules, one list by `==` over the typed IR
    /// ([`crate::ir::same_rules`]), then each column by name, with equal
    /// types for the extra columns of an open table.
    fn table<'a, A: Access<'a>, C: crate::ir::Column>(
        &self,
        columns: &[C],
        open: bool,
        a: A,
        b: A,
    ) -> bool {
        let (Ok(x), Ok(y)) = (a.table(columns, open), b.table(columns, open)) else {
            return false;
        };
        if x.rows != y.rows || x.columns.len() != y.columns.len() {
            return false;
        }
        let (Ok(mx), Ok(my)) = (a.table_metadata(columns, &x), b.table_metadata(columns, &y))
        else {
            return false;
        };
        if !crate::ir::same_rules(mx.rules(), my.rules()) {
            return false;
        }
        let n = x.rows as usize;
        let index = NameIndex::new(columns.len());
        let of_y: std::collections::HashMap<&str, (usize, A)> = y
            .columns
            .iter()
            .enumerate()
            .map(|(i, (k, c))| (k.as_ref(), (i, *c)))
            .collect();
        // Each column by name, of one effective type on both sides: a factor's
        // levels and ordered flag, and a date-time's zone, are of its type.
        x.columns.iter().enumerate().all(|(i, (name, cx))| {
            let Some(&(j, cy)) = of_y.get(name.as_ref()) else {
                return false;
            };
            let declared = declared_at(&index, columns, i, name).map(|c| &c.field().ty);
            let ty = match (
                crate::access::column_type(&mx, i, name, declared, a, *cx),
                crate::access::column_type(&my, j, name, declared, b, cy),
            ) {
                (Ok(p), Ok(q)) if p == q => p,
                _ => return false,
            };
            match unwrap_option(&ty) {
                FieldType::Factor { .. } | FieldType::FactorOpen { .. } => self.value(&ty, *cx, cy),
                _ => self.sequence(&ty, *cx, cy, n),
            }
        })
    }

    /// Two maps: an index map pairs entries by position, a btree map by
    /// name.
    fn map<'a, A: Access<'a>>(&self, value: &FieldType, ordered: bool, a: A, b: A) -> bool {
        let entries = |v: A| {
            let mut out: Vec<(Cow<'a, str>, A)> = Vec::new();
            let mut ok = true;
            v.each_entry(value, ordered, |_, e| match e {
                Ok(e) => out.push(e),
                Err(_) => ok = false,
            });
            ok.then_some(out)
        };
        let (Some(x), Some(y)) = (entries(a), entries(b)) else {
            return false;
        };
        if x.len() != y.len() {
            return false;
        }
        if ordered {
            return x
                .iter()
                .zip(&y)
                .all(|((k, p), (l, q))| k == l && self.value(value, *p, *q));
        }
        let index: std::collections::HashMap<&str, A> =
            y.iter().map(|(k, q)| (k.as_ref(), *q)).collect();
        index.len() == y.len()
            && x.iter().all(|(k, p)| {
                index
                    .get(k.as_ref())
                    .is_some_and(|q| self.value(value, *p, *q))
            })
    }

    fn dense<'a, A: Access<'a>>(&self, element: &FieldType, a: A, b: A) -> bool {
        match (a.dense(element), b.dense(element)) {
            (Ok(x), Ok(y)) => {
                x.shape == y.shape
                    && same_dimnames(&x.dimnames, &y.dimnames)
                    && x.len == y.len
                    && self.sequence(element, x.data, y.data, x.len)
            }
            _ => false,
        }
    }

    fn named_type<'a, A: Access<'a>>(&self, name: &QualifiedName, a: A, b: A) -> bool {
        let lookup = self.lookup;
        match lookup.find(name) {
            Some(TypeDef::Struct(s)) => self.fields(&s.fields, a, b),
            Some(TypeDef::Table(t)) => {
                // The names in order, and the units, of the extra columns.
                let of = |v: A| -> Vec<_> {
                    crate::access::extra_columns(&t.columns, t.open, v)
                        .into_iter()
                        .map(|c| (c.name, c.facts.unit))
                        .collect()
                };
                of(a) == of(b) && self.table(&t.columns, t.open, a, b)
            }
            Some(TypeDef::Enum(e)) => {
                let (Ok(va), Ok(vb)) = (a.variant(name, e), b.variant(name, e)) else {
                    return false;
                };
                if va != vb {
                    return false;
                }
                match e.variant(&va).map(|x| x.content(lookup)) {
                    Some(Ok(held)) => self.fields(held.fields, a, b),
                    Some(Err(_)) => false,
                    None => true,
                }
            }
            None => false,
        }
    }

    fn fields<'a, A: Access<'a>>(&self, fields: &[FieldDef], a: A, b: A) -> bool {
        fields.iter().enumerate().all(|(i, f)| {
            let (x, y) = (
                a.member_at(i, f.name.as_str()),
                b.member_at(i, f.name.as_str()),
            );
            let (dx, dy) = (
                crate::access::takes_default(x, f),
                crate::access::takes_default(y, f),
            );
            match (&f.default, dx, dy) {
                (Some(d), true, false) => {
                    self.digest(&f.ty, crate::ir::LiteralRef::new(d)) == self.digest(&f.ty, y)
                }
                (Some(d), false, true) => {
                    self.digest(&f.ty, x) == self.digest(&f.ty, crate::ir::LiteralRef::new(d))
                }
                _ => self.value(&f.ty, x, y),
            }
        })
    }
}

/// Whether the first `n` date-times or civil date-times of two sequences are
/// equal, where both hosts hold them as one array of `i64`.
fn same_counts<'a, A: Access<'a>>(a: A, b: A, n: usize) -> Option<bool> {
    let (x, y) = (a.i64_slice()?, b.i64_slice()?);
    Some(x.len() >= n && y.len() >= n && x[..n] == y[..n])
}

/// The number of items `blocks` reads from each side at a time.
const BLOCK: usize = 4096;

/// Items `0..n` of two sequences, read block by block with `read_a` and
/// `read_b` and compared with `same`, stopping at the first difference. An
/// item that does not read, or a block read short, is a difference. Peak
/// memory is two blocks.
fn blocks<T>(
    n: usize,
    mut read_a: impl FnMut(usize, usize, &mut Vec<Read<Option<T>>>),
    mut read_b: impl FnMut(usize, usize, &mut Vec<Read<Option<T>>>),
    same: impl Fn(&Option<T>, &Option<T>) -> bool,
) -> bool {
    let (mut x, mut y) = (Vec::with_capacity(BLOCK), Vec::with_capacity(BLOCK));
    let mut start = 0;
    while start < n {
        let end = (start + BLOCK).min(n);
        x.clear();
        y.clear();
        read_a(start, end, &mut x);
        read_b(start, end, &mut y);
        if x.len() != end - start || y.len() != end - start {
            return false;
        }
        for (p, q) in x.iter().zip(&y) {
            match (p, q) {
                (Ok(p), Ok(q)) if same(p, q) => {}
                _ => return false,
            }
        }
        start = end;
    }
    true
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn two_tables_compare_in_time_linear_in_their_columns() {
        crate::wide::assert_linear(|columns, x| {
            let eq = Eq {
                lookup: &crate::rules::NoLookup,
                numbers: false,
                reasons: true,
            };
            assert!(eq.table(columns, false, x, x));
        });
    }
}
