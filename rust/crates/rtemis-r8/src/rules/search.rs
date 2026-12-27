//! The search of a set of scalars, as `subset()`, `in`, and `disjoint()`
//! make it: by an index of the set's items, in time that grows with the
//! number of searches and of items, or by a scan where either is small.
//! `scalar_eq()` decides each match, so an index and a scan agree.

use std::borrow::Cow;
use std::cell::RefCell;
use std::hash::{BuildHasher, Hash, Hasher};
use std::rc::Rc;

use hashbrown::{DefaultHashBuilder, HashTable};

use super::compile::Expr;
use super::diagnose::nearest_element;
use super::eval::{Scalar, scalar_eq};

/// The items, and the searches of one set, up to which each search scans.
pub(super) const SCAN: usize = 8;

/// A set of scalars that is searched many times.
pub(super) struct Items<'s> {
    items: Cow<'s, [Scalar]>,
    index: Option<Index>,
}

/// The places of the distinct items of a set, each with the hash under which
/// it is found ([`Key`]): its own, and for a string that writes a date or a
/// date-time, also that instant's.
struct Index {
    hasher: DefaultHashBuilder,
    places: HashTable<(u64, usize)>,
    /// An item is a date or a date-time, which a string can write.
    instants: bool,
}

impl<'s> Items<'s> {
    /// The set of `items`, which is searched about `searches` times.
    pub fn new(items: Cow<'s, [Scalar]>, searches: usize) -> Items<'s> {
        let index = (searches > SCAN && items.len() > SCAN).then(|| Index::of(&items));
        Items { items, index }
    }

    /// Whether an item equals `x`.
    pub fn contains(&self, x: &Scalar) -> bool {
        let Some(index) = &self.index else {
            return self.items.iter().any(|y| scalar_eq(x, y));
        };
        let written = || (written(x).iter().flatten()).any(|k| self.finds(index, x, k));
        self.finds(index, x, x) || (index.instants && written())
    }

    /// Whether `index` holds, under the hash of `k`, an item that equals `x`. A rule of
    /// `disjoint()` calls it for every item, so it is inlined where it is called.
    #[inline(always)]
    fn finds(&self, index: &Index, x: &Scalar, k: &Scalar) -> bool {
        let equal = |&(_, i): &(u64, usize)| scalar_eq(x, &self.items[i]);
        let h = index.hasher.hash_one(Key(k));
        index.places.find(h, equal).is_some()
    }
}

impl Index {
    fn of(items: &[Scalar]) -> Index {
        let mut index = Index {
            hasher: DefaultHashBuilder::default(),
            places: HashTable::with_capacity(items.len()),
            instants: false,
        };
        for (at, x) in items.iter().enumerate() {
            match x {
                // It equals no scalar.
                Scalar::Other(_) => continue,
                Scalar::Date(_) | Scalar::DateTime(_) | Scalar::Civil(_) => index.instants = true,
                _ => {}
            }
            index.insert(items, at, x);
            for k in written(x).iter().flatten() {
                index.insert(items, at, k);
            }
        }
        index
    }

    /// Adds the item at `at` under the hash of `k`, once for equal items of
    /// one kind.
    fn insert(&mut self, items: &[Scalar], at: usize, k: &Scalar) {
        let h = self.hasher.hash_one(Key(k));
        let kind = std::mem::discriminant(&items[at]);
        let same = |&(_, i): &(u64, usize)| {
            std::mem::discriminant(&items[i]) == kind && scalar_eq(&items[i], &items[at])
        };
        if self.places.find(h, same).is_none() {
            self.places.insert_unique(h, (h, at), |&(h, _)| h);
        }
    }
}

/// The date, the date-time, and the civil date-time that the string `x`
/// writes, each of which equals `x`; none for another scalar.
fn written(x: &Scalar) -> [Option<Scalar>; 3] {
    match x {
        Scalar::Str(_) => [
            x.days().map(Scalar::Date),
            x.micros().map(Scalar::DateTime),
            x.civil_micros().map(Scalar::Civil),
        ],
        _ => [None, None, None],
    }
}

/// A scalar by which a set is indexed: two equal scalars have one hash, save a
/// string and the instant that it writes, which [`written()`] relates. Within
/// an array, every string and instant has one hash.
struct Key<'s>(&'s Scalar);

impl Hash for Key<'_> {
    fn hash<H: Hasher>(&self, h: &mut H) {
        match self.0 {
            Scalar::Null
            | Scalar::Other(_)
            | Scalar::Types(_)
            | Scalar::Sought(_)
            | Scalar::Rewrite(_)
            | Scalar::DateFormat(_)
            | Scalar::LogicalStrings(_)
            | Scalar::Zone(_) => h.write_u8(0),
            Scalar::Bool(b) => (1u8, b).hash(h),
            // One `NaN`, and one zero.
            Scalar::Num(x) if x.is_nan() => (2u8, f64::NAN.to_bits()).hash(h),
            Scalar::Num(x) => (2u8, (x + 0.0).to_bits()).hash(h),
            Scalar::Str(s) => (3u8, s).hash(h),
            Scalar::Date(t) => (4u8, t).hash(h),
            Scalar::DateTime(t) => (5u8, t).hash(h),
            Scalar::Civil(t) => (6u8, t).hash(h),
            Scalar::Array(xs) => {
                (7u8, xs.len()).hash(h);
                for x in xs {
                    match x {
                        Scalar::Str(_)
                        | Scalar::Date(_)
                        | Scalar::DateTime(_)
                        | Scalar::Civil(_) => h.write_u8(3),
                        x => Key(x).hash(h),
                    }
                }
            }
        }
    }
}

/// The sets that the conditions of a rule's quantifiers search for each
/// element, such as `b` of `all(a, .x %in% b)` and of `disjoint(a, b)`. A set
/// that does not read the element is read once, at the search after the
/// first [`SCAN`], and indexed.
#[derive(Default)]
pub(crate) struct Searches(RefCell<Vec<(*const Expr, State)>>);

enum State {
    /// The searches made by a scan.
    Scanned(usize),
    /// The set read; `None` for one that reads the element or is no array.
    Read(Option<Rc<Items<'static>>>),
}

impl Searches {
    /// The items of the set `e`, which `read` gives, where its searches have
    /// passed [`SCAN`]; `None` where the caller scans. The sets of a rule are
    /// told apart by the addresses of their expressions, which the rule holds
    /// for the whole evaluation.
    pub fn items(
        &self,
        e: &Expr,
        read: impl FnOnce() -> Option<Vec<Scalar>>,
    ) -> Option<Rc<Items<'static>>> {
        let at = self.place(e);
        match &mut self.0.borrow_mut()[at].1 {
            State::Read(items) => return items.clone(),
            State::Scanned(n) if *n < SCAN => {
                *n += 1;
                return None;
            }
            State::Scanned(_) => {}
        }
        self.index(e, at, read)
    }

    /// The items of the set `e`, as [`Searches::items`] gives them, for a caller
    /// that searches it more than [`SCAN`] times: read and indexed at once.
    pub fn all_items(
        &self,
        e: &Expr,
        read: impl FnOnce() -> Option<Vec<Scalar>>,
    ) -> Option<Rc<Items<'static>>> {
        let at = self.place(e);
        if let State::Read(items) = &self.0.borrow()[at].1 {
            return items.clone();
        }
        self.index(e, at, read)
    }

    /// The place of the set `e`, added without a search where it is absent.
    fn place(&self, e: &Expr) -> usize {
        let mut sets = self.0.borrow_mut();
        let at = sets.iter().position(|(p, _)| std::ptr::eq(*p, e));
        at.unwrap_or_else(|| {
            sets.push((e, State::Scanned(0)));
            sets.len() - 1
        })
    }

    /// Reads and indexes the set `e` at the place `at`.
    fn index(
        &self,
        e: &Expr,
        at: usize,
        read: impl FnOnce() -> Option<Vec<Scalar>>,
    ) -> Option<Rc<Items<'static>>> {
        let items = nearest_element(e)
            .is_none()
            .then(read)
            .flatten()
            .map(|xs| Rc::new(Items::new(Cow::Owned(xs), usize::MAX)));
        self.0.borrow_mut()[at].1 = State::Read(items.clone());
        items
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// An index finds in a set exactly the scalars that a scan of it finds:
    /// each scalar of one list, searched in each set of one of them among
    /// items that equal none.
    #[test]
    fn an_index_and_a_scan_agree() {
        use Scalar::{Array, Bool, Civil, Date, DateTime, Null, Num, Other, Str};
        let text = |s: &str| Str(s.to_string());
        let nan = f64::from_bits(f64::NAN.to_bits() | 1954);
        let mut scalars = vec![
            Null,
            Bool(true),
            Num(1.0),
            Num(0.0),
            Num(-0.0),
            Num(f64::NAN),
            Num(nan),
            Num(f64::INFINITY),
            text("1"),
            text(""),
            text("1970-01-02"),
            Date(1),
            text("1970-01-01T00:00:01.000000Z"),
            DateTime(1_000_000),
            text("1970-01-01T00:00:01.000000"),
            Civil(1_000_000),
            Other(crate::rules::Ty::Raw),
        ];
        let nested: Vec<Scalar> = scalars.iter().map(|x| Array(vec![x.clone()])).collect();
        scalars.extend(nested);
        let mut equal = 0;
        for item in &scalars {
            let mut set: Vec<Scalar> = (0..SCAN).map(|i| text(&format!("filler {i}"))).collect();
            set.push(item.clone());
            let scanned = Items::new(Cow::Borrowed(&set), 1);
            let indexed = Items::new(Cow::Borrowed(&set), usize::MAX);
            assert!(scanned.index.is_none() && indexed.index.is_some());
            for x in &scalars {
                let found = scanned.contains(x);
                equal += usize::from(found);
                assert_eq!(indexed.contains(x), found, "{x:?} in a set of {item:?}");
            }
        }
        // In each half of the list, every scalar but `Other` equals itself, and
        // the zeros, the `NaN`s, and each instant and its text one another.
        assert_eq!(equal, 2 * (16 + 5 * 2));
    }
}
