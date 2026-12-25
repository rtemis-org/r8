//! The lookup of a name among a list of names, such as the columns of a
//! table, in time that does not grow with the length of the list.
//!
//! [`NameIndex`] answers where a name is among `len` names and whether the
//! list holds it twice. It holds positions alone: each lookup passes the
//! names, by position, so the index borrows nothing. A list of at most
//! [`SCAN_LEN`] names is scanned on each lookup. A longer list is scanned for
//! its first [`SCANS`] lookups and is then hashed once, on the lookup that
//! follows, so that a call that looks up one or two names in a table of many
//! columns does not pay for the hash, and a call that looks up each of them
//! pays for it once. [`earlier`] gives, for each name of a list, the first
//! earlier position of the same name, the check of a list whose names are
//! each once.

use std::borrow::Cow;
use std::cell::{Cell, OnceCell};
use std::hash::BuildHasher;
use std::sync::OnceLock;
use std::sync::atomic::{AtomicUsize, Ordering};

use hashbrown::{DefaultHashBuilder, HashTable};

use crate::ir::Column;

/// The most names that a lookup scans in every case.
pub const SCAN_LEN: usize = 16;

/// The lookups that scan a list of more than [`SCAN_LEN`] names before it is
/// hashed.
pub const SCANS: usize = 4;

/// Where a name is among the names of a list.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Found {
    /// The list does not hold the name.
    Absent,
    /// The list holds the name once, at this position.
    One(usize),
    /// The list holds the name more than once; the position of the first.
    Repeated(usize),
}

impl Found {
    /// The first position of the name, where the list holds it.
    pub fn first(self) -> Option<usize> {
        match self {
            Found::Absent => None,
            Found::One(i) | Found::Repeated(i) => Some(i),
        }
    }
}

/// The positions of the names of a list of `len` names, for lookups by name.
#[derive(Debug, Default)]
pub struct NameIndex {
    len: usize,
    scans: AtomicUsize,
    hashed: OnceLock<Hashed>,
}

/// The positions of the names of a list, hashed: the first position of each
/// distinct name, and whether the name at a first position occurs again.
#[derive(Debug)]
struct Hashed {
    hasher: DefaultHashBuilder,
    first: HashTable<u32>,
    repeated: Vec<bool>,
}

impl NameIndex {
    /// The index of a list of `len` names; it reads no name until a lookup.
    pub const fn new(len: usize) -> Self {
        NameIndex {
            len,
            scans: AtomicUsize::new(0),
            hashed: OnceLock::new(),
        }
    }

    /// The number of names of the list.
    pub fn len(&self) -> usize {
        self.len
    }

    /// Whether the list holds no name.
    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    /// Where `name` is among the names of the list, whose name at position
    /// `i` is `name_at(i)`; every lookup passes the same names.
    pub fn find<'n>(&self, name: &str, name_at: impl Fn(usize) -> &'n str) -> Found {
        if let Some(h) = self.hashed.get() {
            return h.find(name, &name_at);
        }
        if self.len > SCAN_LEN && self.scans.fetch_add(1, Ordering::Relaxed) >= SCANS {
            return self.find_hashed(name, name_at);
        }
        scan(self.len, name, &name_at)
    }

    /// Where `name` is among the names of the list, as [`NameIndex::find()`]
    /// gives it, for a call that is known to look up many names: a list of more
    /// than [`SCAN_LEN`] names is hashed on the first lookup.
    fn find_hashed<'n>(&self, name: &str, name_at: impl Fn(usize) -> &'n str) -> Found {
        if self.len <= SCAN_LEN {
            return scan(self.len, name, &name_at);
        }
        self.hashed
            .get_or_init(|| Hashed::of(self.len, &name_at))
            .find(name, &name_at)
    }
}

impl Hashed {
    fn of<'n>(len: usize, name_at: &impl Fn(usize) -> &'n str) -> Hashed {
        let hasher = DefaultHashBuilder::default();
        let mut first: HashTable<u32> = HashTable::with_capacity(len);
        let mut repeated = vec![false; len];
        for i in 0..len {
            let name = name_at(i);
            let hash = hasher.hash_one(name);
            match first.entry(
                hash,
                |&j| name_at(j as usize) == name,
                |&j| hasher.hash_one(name_at(j as usize)),
            ) {
                hashbrown::hash_table::Entry::Occupied(e) => repeated[*e.get() as usize] = true,
                hashbrown::hash_table::Entry::Vacant(e) => {
                    e.insert(i as u32);
                }
            }
        }
        Hashed {
            hasher,
            first,
            repeated,
        }
    }

    fn find<'n>(&self, name: &str, name_at: &impl Fn(usize) -> &'n str) -> Found {
        let hash = self.hasher.hash_one(name);
        match self.first.find(hash, |&j| name_at(j as usize) == name) {
            None => Found::Absent,
            Some(&j) if self.repeated[j as usize] => Found::Repeated(j as usize),
            Some(&j) => Found::One(j as usize),
        }
    }
}

/// Where `name` is among `len` names, by a scan of them.
fn scan<'n>(len: usize, name: &str, name_at: &impl Fn(usize) -> &'n str) -> Found {
    let mut of = (0..len).filter(|&i| name_at(i) == name);
    match (of.next(), of.next()) {
        (None, _) => Found::Absent,
        (Some(i), None) => Found::One(i),
        (Some(i), Some(_)) => Found::Repeated(i),
    }
}

/// The first position of `name` among the names of `index`, whose name at
/// position `i` is `name_at(i)`, tried first at `at`: `at` where the name
/// there is `name`, by one comparison, and otherwise by one lookup. A declared
/// column of a value of a table type is at its declared position, so a column
/// of the value and its declaration find each other without an index.
pub(crate) fn find_at<'n>(
    index: &NameIndex,
    at: usize,
    name: &str,
    name_at: impl Fn(usize) -> &'n str,
) -> Option<usize> {
    if at < index.len() && name_at(at) == name {
        return Some(at);
    }
    index.find(name, name_at).first()
}

/// The first position of each of `asked` among `len` names, the one at `i` named
/// `name_at(i)`, in time linear in both.
pub(crate) fn places<'n, 'c>(
    len: usize,
    name_at: impl Fn(usize) -> &'n str,
    asked: impl Iterator<Item = &'c str>,
) -> Vec<Option<usize>> {
    let index = NameIndex::new(len);
    asked
        .map(|name| index.find(name, &name_at).first())
        .collect()
}

/// The column of `columns`, the declared columns that `index` indexes, whose
/// name is `name`, the name of the column at `at` of a value: the one at `at`
/// where it has the name, by one comparison, and otherwise by one lookup. A walk
/// of a value's columns reads each declaration once where the declared columns
/// lead.
pub fn declared_at<'c, C: Column>(
    index: &NameIndex,
    columns: &'c [C],
    at: usize,
    name: &str,
) -> Option<&'c C> {
    find_at(index, at, name, |j| columns[j].field().name.as_str()).map(|j| &columns[j])
}

/// The lookups of a host's names that the host's own lookup answers
/// ([`NamesRead`]); past them, the names are read once into an index, so that
/// a call of many lookups is linear in the names. In R's host, reading and
/// hashing the names costs about as much as 60 lookups by the address of a
/// string, at 100, 1,000, and 5,000 columns (`r8set()` and `x[i, j] <- value`
/// of the last columns; release builds, Apple M5, 2026-12-25).
pub const LOOKUPS: usize = 64;

/// `(len, position, name_at) -> the position of a name, and the name at a
/// position`: the names of a host's table of `len` columns, read through the
/// host's own lookups, so that a call of a few lookups reads no other name.
/// It is the form in which the core takes a host's names in
/// [`crate::table::rename::rename()`] and
/// [`crate::table::extract::extract()`]: `position` gives the position of a
/// column by its name, and `name_at` the name at a position. The first
/// [`LOOKUPS`] lookups ask `position`; past them, or from
/// [`HostNames::texts()`], the names are read once and found through a
/// [`NameIndex`]. R's host reads the 500,000 names of a table once in about
/// 3 ms (`r8select()` of 2 names at 10 rows: 4.07 ms reading every name,
/// 0.70 ms finding both by the addresses of their strings; release builds,
/// 2026-12-19).
pub(crate) struct HostNames<'a, 'n> {
    position: &'a dyn Fn(&str) -> Option<usize>,
    name_at: &'a dyn Fn(usize) -> Cow<'n, str>,
    read: NamesRead<'n>,
}

/// What the lookups of a call have read of a host's list of names: how many
/// lookups the host answered, and, past [`LOOKUPS`] of them, every name, read
/// once and indexed. It holds no way to the names: each call passes the host's
/// own lookup and its reader of a name, always of the same list. A host keeps
/// one for a table that several parts of a call look into, so that the lookups
/// of all parts together are linear in the names.
#[derive(Debug)]
pub struct NamesRead<'n> {
    lookups: Cell<usize>,
    texts: OnceCell<Vec<Cow<'n, str>>>,
    index: NameIndex,
}

impl<'n> NamesRead<'n> {
    /// The state of a list of `len` names, of which none is read.
    pub const fn new(len: usize) -> Self {
        NamesRead {
            lookups: Cell::new(0),
            texts: OnceCell::new(),
            index: NameIndex::new(len),
        }
    }

    /// The names, each read once by `name_at`.
    pub fn texts(&self, name_at: impl Fn(usize) -> Cow<'n, str>) -> &[Cow<'n, str>] {
        self.texts
            .get_or_init(|| (0..self.index.len()).map(name_at).collect())
    }

    /// The name at position `i`, read alone where the names are not read.
    pub fn name(&self, i: usize, name_at: impl Fn(usize) -> Cow<'n, str>) -> Cow<'n, str> {
        match self.texts.get() {
            Some(t) => t[i].clone(),
            None => name_at(i),
        }
    }

    /// The first position of `name`: by the host's lookup `position` for the
    /// first [`LOOKUPS`] lookups while the names are not read, and otherwise
    /// among the names, which `name_at` reads. The lookup that follows the
    /// host's last one hashes the names, without the scans of
    /// [`NameIndex::find()`].
    pub fn find(
        &self,
        name: &str,
        position: impl Fn(&str) -> Option<usize>,
        name_at: impl Fn(usize) -> Cow<'n, str>,
    ) -> Option<usize> {
        if self.texts.get().is_none() && self.lookups.get() < LOOKUPS {
            self.lookups.set(self.lookups.get() + 1);
            return position(name);
        }
        let t = self.texts(name_at);
        let found = match self.lookups.get() < LOOKUPS {
            true => self.index.find(name, |i| &t[i]),
            false => self.index.find_hashed(name, |i| &t[i]),
        };
        found.first()
    }
}

impl<'a, 'n> HostNames<'a, 'n> {
    /// The names of `len` columns, of which none is read.
    pub(crate) fn new(
        len: usize,
        position: &'a dyn Fn(&str) -> Option<usize>,
        name_at: &'a dyn Fn(usize) -> Cow<'n, str>,
    ) -> Self {
        HostNames {
            position,
            name_at,
            read: NamesRead::new(len),
        }
    }

    /// The names, each read once.
    pub(crate) fn texts(&self) -> &[Cow<'n, str>] {
        self.read.texts(self.name_at)
    }

    /// The name at position `i`.
    pub(crate) fn name(&self, i: usize) -> Cow<'n, str> {
        self.read.name(i, self.name_at)
    }

    /// The first position of `name`.
    pub(crate) fn find(&self, name: &str) -> Option<usize> {
        self.read.find(name, self.position, self.name_at)
    }

    /// The first position of `name`, tried first at `at` by one comparison,
    /// as [`find_at()`] tries it.
    pub(crate) fn find_at(&self, at: usize, name: &str) -> Option<usize> {
        if at < self.read.index.len() && self.name(at) == name {
            return Some(at);
        }
        self.find(name)
    }
}

/// Where a list of `len` names holds each of `keys` names, each looked for to
/// the end of the list, so that a name that the list holds twice is
/// [`Found::Repeated`]: `is(i, k)` is whether the list's name at `i` is the
/// key `k`. One pass over the list, for a host that compares a name in
/// constant time, such as by the pointer of an interned string.
pub fn found_each(len: usize, keys: usize, mut is: impl FnMut(usize, usize) -> bool) -> Vec<Found> {
    let mut found = vec![Found::Absent; keys];
    for i in 0..len {
        for (k, f) in found.iter_mut().enumerate() {
            if is(i, k) {
                *f = match *f {
                    Found::Absent => Found::One(i),
                    Found::One(j) | Found::Repeated(j) => Found::Repeated(j),
                };
            }
        }
    }
    found
}

/// Where the names `names`, the addresses of interned strings, hold each of
/// `keys` keys, as [`found_each()`] gives it: `forms` pairs an address with
/// the key whose name it holds, and a key may have several addresses, such as
/// one for each encoding of a text in R's cache. The names are compared in
/// blocks of [`BLOCK`] against every address, a comparison without a branch
/// that the compiler vectorizes, and a block that holds an address is read
/// name by name.
pub fn found_forms(names: &[usize], forms: &[(usize, usize)], keys: usize) -> Vec<Found> {
    let mut found = vec![Found::Absent; keys];
    let mut read = |at: usize, block: &[usize]| {
        for (j, &a) in block.iter().enumerate() {
            for &(f, k) in forms {
                if f == a {
                    found[k] = match found[k] {
                        Found::Absent => Found::One(at + j),
                        Found::One(i) | Found::Repeated(i) => Found::Repeated(i),
                    };
                }
            }
        }
    };
    let (blocks, rest) = names.as_chunks::<BLOCK>();
    for (b, block) in blocks.iter().enumerate() {
        let held = forms
            .iter()
            .any(|&(f, _)| block.iter().fold(false, |h, &a| h | (a == f)));
        if held {
            read(b * BLOCK, block);
        }
    }
    read(blocks.len() * BLOCK, rest);
    found
}

/// The names that [`found_forms()`] compares at once against an address.
pub const BLOCK: usize = 16;

/// Where the names `names`, the addresses of interned strings, hold each key
/// of `keys`, as [`found_each()`] gives it: each key by its addresses, or, for
/// `None`, by `text(i, k)`, whether the name at `i` is the key `k` as text.
/// Keys that all have addresses are found by [`found_forms()`] up to
/// [`SCAN_LEN`] addresses, and by a map of their addresses above it, as
/// [`found_interned()`] finds them.
pub fn found_cached(
    names: &[usize],
    keys: &[Option<Vec<usize>>],
    mut text: impl FnMut(usize, usize) -> bool,
) -> Vec<Found> {
    if keys.iter().all(Option::is_some) {
        let mut forms: Vec<(usize, usize)> = (keys.iter().enumerate())
            .flat_map(|(k, a)| a.iter().flatten().map(move |&a| (a, k)))
            .collect();
        if forms.len() <= SCAN_LEN {
            return found_forms(names, &forms, keys.len());
        }
        // Each address's keys, a run of `forms` sorted by address.
        forms.sort_unstable();
        let mut runs: hashbrown::HashMap<usize, (usize, usize)> = hashbrown::HashMap::new();
        for (j, &(a, _)) in forms.iter().enumerate() {
            runs.entry(a).or_insert((j, j)).1 = j + 1;
        }
        let mut found = vec![Found::Absent; keys.len()];
        for (i, a) in names.iter().enumerate() {
            for &(_, k) in runs.get(a).map_or(&[][..], |&(from, to)| &forms[from..to]) {
                found[k] = match found[k] {
                    Found::Absent => Found::One(i),
                    Found::One(j) | Found::Repeated(j) => Found::Repeated(j),
                };
            }
        }
        return found;
    }
    found_each(names.len(), keys.len(), |i, k| match &keys[k] {
        Some(a) => a.contains(&names[i]),
        None => text(i, k),
    })
}

/// Where the names `names` hold each of `keys`, each looked for to the end of
/// the names; `None` for a missing key. A host holds the names and the keys as
/// interned strings, one object for each distinct text, and passes their
/// addresses, so that a name is a key where their addresses are equal. R's
/// cache of strings holds one `CHARSXP` for each ASCII text, whatever its mark,
/// and R's binding passes the addresses of ASCII names and keys. In CPython,
/// `id()` of a `str` is its address, and `sys.intern()`, which takes an exact
/// `str` and no subclass, gives the one object of its text: a Python host
/// interns each name as it stores it, one lookup in the interpreter's table
/// for each name, and each key of a call. Another implementation of Python
/// gives no address by `id()`, and its host finds names by their text. Up to
/// [`SCAN_LEN`] keys, the names are scanned against each key
/// ([`found_forms()`]); more keys are mapped by their addresses, and a key
/// given twice takes what its first finds.
pub fn found_interned(names: &[usize], keys: &[Option<usize>]) -> Vec<Option<Found>> {
    let found = if keys.len() <= SCAN_LEN {
        let forms: Vec<(usize, usize)> = keys
            .iter()
            .enumerate()
            .filter_map(|(k, a)| a.map(|a| (a, k)))
            .collect();
        found_forms(names, &forms, keys.len())
    } else {
        let mut key_of: hashbrown::HashMap<usize, usize> =
            hashbrown::HashMap::with_capacity(keys.len());
        let mut twins = Vec::new();
        for (k, a) in keys.iter().enumerate() {
            if let Some(a) = a {
                let j = *key_of.entry(*a).or_insert(k);
                if j != k {
                    twins.push((k, j));
                }
            }
        }
        let mut found = vec![Found::Absent; keys.len()];
        for (i, a) in names.iter().enumerate() {
            if let Some(&k) = key_of.get(a) {
                found[k] = match found[k] {
                    Found::Absent => Found::One(i),
                    Found::One(j) | Found::Repeated(j) => Found::Repeated(j),
                };
            }
        }
        for (k, j) in twins {
            found[k] = found[j];
        }
        found
    };
    keys.iter().zip(found).map(|(k, f)| k.map(|_| f)).collect()
}

/// Where the names `names` hold each of `keys` when `keys` is `names` in
/// order, each key the address of the name at its own position, as a rename
/// of every column in order gives, such as `clean_names()` or a rename of
/// `names(x)`: each key is [`Found::One`] at its position, in one pass and
/// without a map. `None` where the lengths differ or a key is missing or
/// differs from the name at its position, for the caller to call
/// [`found_interned()`]. `names` are the names of a table as R8 made them,
/// which are distinct; a name written in place by a host's C code, such as
/// data.table's, lies outside that guarantee, and a name held twice then takes
/// each of its positions as its own, where [`found_interned()`] gives
/// [`Found::Repeated`].
pub fn found_in_order(names: &[usize], keys: &[Option<usize>]) -> Option<Vec<Option<Found>>> {
    let in_order = names.len() == keys.len() && names.iter().zip(keys).all(|(n, k)| *k == Some(*n));
    in_order.then(|| (0..names.len()).map(|i| Some(Found::One(i))).collect())
}

/// For each of `len` names, the first earlier position of the same name;
/// `None` for the first occurrence of a name.
pub fn earlier<'n>(len: usize, name_at: impl Fn(usize) -> &'n str) -> Vec<Option<usize>> {
    if len <= SCAN_LEN {
        return (0..len)
            .map(|i| (0..i).find(|&j| name_at(j) == name_at(i)))
            .collect();
    }
    let hasher = DefaultHashBuilder::default();
    let mut first: HashTable<u32> = HashTable::with_capacity(len);
    (0..len)
        .map(|i| {
            let name = name_at(i);
            let hash = hasher.hash_one(name);
            match first.entry(
                hash,
                |&j| name_at(j as usize) == name,
                |&j| hasher.hash_one(name_at(j as usize)),
            ) {
                hashbrown::hash_table::Entry::Occupied(e) => Some(*e.get() as usize),
                hashbrown::hash_table::Entry::Vacant(e) => {
                    e.insert(i as u32);
                    None
                }
            }
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn found_each_reads_every_name_to_the_end() {
        let list = ["a", "b", "a", "c"];
        let keys = ["c", "a", "z", "b"];
        let found = found_each(list.len(), keys.len(), |i, k| list[i] == keys[k]);
        assert_eq!(
            found,
            [
                Found::One(3),
                Found::Repeated(0),
                Found::Absent,
                Found::One(1)
            ]
        );
        assert!(
            found_each(0, 2, |_, _| true)
                .iter()
                .all(|f| *f == Found::Absent)
        );
    }

    #[test]
    fn found_forms_gives_what_found_each_gives_across_blocks() {
        // Keys 0 and 3 read the address 7, and key 1 has two addresses.
        let forms = [(7, 0), (9, 1), (11, 1), (7, 3)];
        let is = |a: usize, k: usize| forms.contains(&(a, k));
        for len in [0, 1, BLOCK - 1, BLOCK, BLOCK + 1, 3 * BLOCK + 5] {
            for (i, j) in [(0, len / 2), (len.saturating_sub(1), 0), (BLOCK, BLOCK + 1)] {
                let mut names: Vec<usize> = (100..100 + len).collect();
                for (at, a) in [(i, 7), (j, 9), (len / 3, 11), (len.saturating_sub(2), 7)] {
                    if at < len {
                        names[at] = a;
                    }
                }
                let each = found_each(len, 4, |p, k| is(names[p], k));
                assert_eq!(found_forms(&names, &forms, 4), each);
                let keys = [
                    Some(vec![7]),
                    Some(vec![9, 11]),
                    Some(vec![]),
                    Some(vec![7]),
                ];
                assert_eq!(found_cached(&names, &keys, |_, _| true), each);
            }
        }
        let names = [7, 1, 7, 9];
        let repeated = found_forms(&names, &forms, 4);
        assert_eq!(repeated[0], Found::Repeated(0));
        assert_eq!(repeated[1], Found::One(3));
        // A key without addresses is compared as text, here the name 1.
        let keys = [Some(vec![7]), None];
        let found = found_cached(&names, &keys, |i, _| names[i] == 1);
        assert_eq!(found, [Found::Repeated(0), Found::One(1)]);
    }

    #[test]
    fn found_cached_maps_more_addresses_than_scan_len_alike() {
        // Key 0 has two addresses, keys 1 and 2 share one, and the name 5 is
        // held twice.
        let mut keys: Vec<Option<Vec<usize>>> =
            vec![Some(vec![5, 6]), Some(vec![7]), Some(vec![7])];
        keys.extend((0..2 * SCAN_LEN).map(|k| Some(vec![100 + 3 * k])));
        let names: Vec<usize> = (0..120).map(|i| if i == 90 { 5 } else { i }).collect();
        let is = |i: usize, k: usize| keys[k].as_ref().is_some_and(|a| a.contains(&names[i]));
        let found = found_cached(&names, &keys, |_, _| false);
        assert_eq!(found, found_each(names.len(), keys.len(), is));
        assert_eq!(found[0], Found::Repeated(5));
        assert_eq!((found[1], found[2]), (Found::One(7), Found::One(7)));
        assert_eq!(found[3], Found::One(100));
        assert_eq!(found[10], Found::Absent);
    }

    #[test]
    fn found_in_order_takes_keys_that_are_the_names_in_order() {
        let names: Vec<usize> = (0..40).map(|i| 1000 + i).collect();
        let keys: Vec<Option<usize>> = names.iter().copied().map(Some).collect();
        let found = found_in_order(&names, &keys).unwrap();
        assert_eq!(found, found_interned(&names, &keys));
        assert_eq!(found[39], Some(Found::One(39)));
        let mut reversed = keys.clone();
        reversed.reverse();
        assert_eq!(found_in_order(&names, &reversed), None);
        let mut missing = keys.clone();
        missing[20] = None;
        assert_eq!(found_in_order(&names, &missing), None);
        assert_eq!(found_in_order(&names, &keys[..39]), None);
        assert_eq!(found_in_order(&[], &[]), Some(vec![]));
    }

    #[test]
    fn found_interned_scans_few_keys_and_maps_many_alike() {
        // Names as addresses, the name 7 twice; a missing key, an absent key,
        // and a key given twice.
        let names = [3, 7, 5, 7, 9];
        for pad in [0, SCAN_LEN] {
            let mut keys = vec![Some(7), None, Some(4), Some(9), Some(7), Some(5)];
            keys.extend((100..100 + pad).map(Some));
            let found = found_interned(&names, &keys);
            assert_eq!(
                found[..6],
                [
                    Some(Found::Repeated(1)),
                    None,
                    Some(Found::Absent),
                    Some(Found::One(4)),
                    Some(Found::Repeated(1)),
                    Some(Found::One(2)),
                ]
            );
            assert!(found[6..].iter().all(|f| *f == Some(Found::Absent)));
        }
    }

    #[test]
    fn many_names_are_placed_in_time_linear_in_them() {
        crate::wide::assert_names_linear(|names| {
            let asked: Vec<String> = (0..names.len()).map(|i| format!("c{i}")).collect();
            let at = places(names.len(), |i| names.at(i), asked.iter().map(|n| &**n));
            assert!(at.into_iter().eq((0..names.len()).map(Some)));
        });
    }

    #[test]
    fn host_names_ask_the_host_up_to_lookups_and_then_read_each_name_once() {
        let names: Vec<String> = (0..LOOKUPS * 3).map(|i| format!("c{i}")).collect();
        let (asked, read) = (Cell::new(0), Cell::new(0));
        let position = |n: &str| {
            asked.set(asked.get() + 1);
            names.iter().position(|m| m == n)
        };
        let name_at = |i: usize| {
            read.set(read.get() + 1);
            Cow::Borrowed(names[i].as_str())
        };
        let h = HostNames::new(names.len(), &position, &name_at);
        for k in 0..LOOKUPS {
            assert_eq!(h.find(&names[k * 3]), Some(k * 3));
        }
        assert_eq!((asked.get(), read.get()), (LOOKUPS, 0));
        // At its declared place, a name is one comparison.
        assert_eq!(h.find_at(5, "c5"), Some(5));
        assert_eq!((asked.get(), read.get()), (LOOKUPS, 1));
        assert!(h.read.index.hashed.get().is_none());
        for n in ["c39", "x", "c0"] {
            assert_eq!(h.find(n), names.iter().position(|m| m == n));
            // The first lookup past the host's hashes the names.
            assert!(h.read.index.hashed.get().is_some());
        }
        assert_eq!((asked.get(), read.get()), (LOOKUPS, 1 + names.len()));
        assert_eq!(h.find_at(2, "c7"), Some(7));
        assert_eq!(read.get(), 1 + names.len());
    }

    /// Short and long lists of names, with repeated names and without.
    fn lists() -> Vec<Vec<String>> {
        let mut out = Vec::new();
        for len in [0, 1, 2, 5, SCAN_LEN, SCAN_LEN + 1, 40, 300] {
            out.push((0..len).map(|i| format!("c{i}")).collect::<Vec<_>>());
            out.push((0..len).map(|i| format!("c{}", i % 7)).collect::<Vec<_>>());
            out.push(
                (0..len)
                    .map(|i| {
                        if i == len.saturating_sub(1) {
                            "c0".to_string()
                        } else {
                            format!("c{i}")
                        }
                    })
                    .collect::<Vec<_>>(),
            );
        }
        out
    }

    #[test]
    fn find_is_the_scan_before_and_after_the_hash() {
        for names in lists() {
            let index = NameIndex::new(names.len());
            let at = |i: usize| names[i].as_str();
            let asked: Vec<String> = names
                .iter()
                .cloned()
                .chain(["absent".to_string(), String::new()])
                .collect();
            // Enough rounds that a long list is hashed.
            for _ in 0..3 {
                for a in &asked {
                    assert_eq!(
                        index.find(a, at),
                        scan(names.len(), a, &at),
                        "{a} in {names:?}"
                    );
                }
            }
            assert_eq!(index.hashed.get().is_some(), names.len() > SCAN_LEN);
        }
    }

    #[test]
    fn find_at_takes_the_name_at_its_place_without_a_lookup() {
        let names = ["a", "b", "a", "c"];
        let index = NameIndex::new(names.len());
        let at = |i: usize| names[i];
        // The name at the place given, though it occurs earlier.
        assert_eq!(find_at(&index, 2, "a", at), Some(2));
        assert_eq!(index.scans.load(Ordering::Relaxed), 0);
        // Elsewhere, and past the end, the first position by a lookup.
        assert_eq!(find_at(&index, 1, "a", at), Some(0));
        assert_eq!(find_at(&index, 9, "c", at), Some(3));
        assert_eq!(find_at(&index, 0, "d", at), None);
    }

    #[test]
    fn earlier_is_the_first_earlier_position() {
        for names in lists() {
            let want: Vec<Option<usize>> = (0..names.len())
                .map(|i| (0..i).find(|&j| names[j] == names[i]))
                .collect();
            assert_eq!(earlier(names.len(), |i| names[i].as_str()), want);
        }
    }
}
