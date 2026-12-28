//! The first row of each combination of the cells of a table's columns, by the
//! equality of [`super::keys`]: `-0` equals `0`, the missing cells are one
//! value, `NaN` among them, and texts are equal by their characters.
//!
//! Each column is folded into one hash of 64 bits a row, so the memory does not
//! grow with the number of columns. The rows of equal hashes are then compared
//! cell by cell. Where two of them differ, the rows are grouped by their keys,
//! one column after another, so the result is exact for every hash.

use std::hash::BuildHasher;

use hashbrown::{DefaultHashBuilder, HashTable};

use super::correlation::ColumnsRefusal;
use super::keys::{KeyMap, MISSING_KEY, double_key, integer_key, level_key, logical_key};
use super::sort::column_keys;
use crate::access::Access;
use crate::memory::{
    Budget, MemoryRefusal, bytes, hash_bytes, try_push, try_room, try_with_capacity, try_zeros,
};
use crate::rules::key_cells::{KeyCells, KeyColumns};

/// The rows of a block, whose cells are read at once.
const BLOCK: usize = 4096;

/// The part of a call's memory that finds the distinct rows.
const DISTINCT: &str = "the comparison of the rows";

/// The bytes that [`first_rows()`] takes for `rows` rows: the hash of each, the first
/// row like it, the index of the hashes, and the row's place in the result.
pub fn distinct_bytes(rows: u64) -> u64 {
    let index = hash_bytes(usize::try_from(rows).unwrap_or(usize::MAX), 4);
    bytes(rows, 8 + 4 + 4).saturating_add(index)
}

/// `(count, argument, function) -> ()`: the refusal of the argument `argument` of
/// `function`, which names `count` columns to compare, where it names none.
pub fn has_compared(
    count: usize,
    argument: &'static str,
    function: &'static str,
) -> Result<(), ColumnsRefusal> {
    match count {
        0 => Err(ColumnsRefusal::NoneCompared { argument, function }),
        _ => Ok(()),
    }
}

/// `(columns, budget) -> positions`: the first row of each combination of the cells of
/// `columns`, by its position from 0, in order. Without a column, every row is alike,
/// and the first one is given.
pub fn first_rows<'a, A: Access<'a>>(
    columns: &KeyColumns<'a, A>,
    budget: &Budget<'_>,
) -> Result<Vec<u32>, MemoryRefusal> {
    first_rows_by(columns, budget, finish)
}

/// [`first_rows()`], with the last step of the hash of a row, `finish`.
fn first_rows_by<'a, A: Access<'a>>(
    columns: &KeyColumns<'a, A>,
    budget: &Budget<'_>,
    finish: impl Fn(u64) -> u64,
) -> Result<Vec<u32>, MemoryRefusal> {
    budget.admit(DISTINCT, distinct_bytes(columns.rows as u64))?;
    let mut hashes = row_hashes(columns)?;
    hashes.iter_mut().for_each(|h| *h = finish(*h));
    let (mut like, mut firsts) = by_hash(&hashes)?;
    drop(hashes);
    if firsts.len() < columns.rows && !are_alike(columns, &like, budget)? {
        firsts = by_cells(columns, &mut like, budget)?;
    }
    Ok(firsts)
}

/// The hash `h` with every bit depending on each, as an index by its low bits needs.
fn finish(h: u64) -> u64 {
    let h = (h ^ (h >> 33)).wrapping_mul(0xff51_afd7_ed55_8ccd);
    let h = (h ^ (h >> 33)).wrapping_mul(0xc4ce_b9fe_1a85_ec53);
    h ^ (h >> 33)
}

/// The hash of each row, one column folded after another.
fn row_hashes<'a, A: Access<'a>>(columns: &KeyColumns<'a, A>) -> Result<Vec<u64>, MemoryRefusal> {
    let mut hashes: Vec<u64> = try_zeros(columns.rows, DISTINCT)?;
    let of_text = DefaultHashBuilder::default();
    let fold = |h: &mut u64, key: u64| {
        let x = (*h ^ key).wrapping_mul(0x9e37_79b9_7f4a_7c15);
        *h = x ^ (x >> 32);
    };
    for k in 0..columns.keys.len() {
        for (b, out) in hashes.chunks_mut(BLOCK).enumerate() {
            crate::progress::tick_block();
            let lo = b * BLOCK;
            let cells = columns.cells(k, lo, lo + out.len());
            if let KeyCells::Texts(x) = &cells {
                for (h, t) in out.iter_mut().zip(x) {
                    fold(
                        h,
                        t.as_ref().map_or(MISSING_KEY, |t| of_text.hash_one(&**t)),
                    );
                }
            } else {
                let levels = columns.levels(k).map_or(0, <[_]>::len);
                let out = out.iter_mut();
                each_key(&cells, levels, out.len(), out, fold);
            }
        }
    }
    Ok(hashes)
}

/// Gives `f` each of `out` with the key of its cell in `cells`, a block of `n` cells of
/// another kind than text.
#[inline]
fn each_key<T>(
    cells: &KeyCells<'_, '_>,
    levels: usize,
    n: usize,
    out: impl Iterator<Item = T>,
    mut f: impl FnMut(T, u64),
) {
    let instant = |t: i64| {
        if t == i64::MIN {
            MISSING_KEY
        } else {
            integer_key(t)
        }
    };
    match cells {
        KeyCells::Integers(x) => out.zip(*x).for_each(|(o, &v)| {
            f(
                o,
                if v == i32::MIN {
                    MISSING_KEY
                } else {
                    integer_key(v.into())
                },
            );
        }),
        KeyCells::Numbers(x) => out.zip(&**x).for_each(|(o, &v)| f(o, double_key(v))),
        KeyCells::Logicals(x) => {
            out.zip(x)
                .for_each(|(o, &v)| f(o, logical_key((v < 2).then_some(v == 1))));
        }
        KeyCells::Codes(x) => out.zip(&**x).for_each(|(o, &c)| f(o, level_key(c, levels))),
        KeyCells::Instants(x) => out.zip(x).for_each(|(o, &t)| f(o, instant(t))),
        KeyCells::Missing => out.take(n).for_each(|o| f(o, MISSING_KEY)),
        KeyCells::Texts(_) => unreachable!("a text is compared by its characters"),
    }
}

/// The first row of the hash of each row, and those first rows in order.
fn by_hash(hashes: &[u64]) -> Result<(Vec<u32>, Vec<u32>), MemoryRefusal> {
    let mut like: Vec<u32> = try_with_capacity(hashes.len(), DISTINCT)?;
    let mut firsts: Vec<u32> = Vec::new();
    let mut index: HashTable<u32> = HashTable::new();
    let of = |&r: &u32| hashes[r as usize];
    for (r, &h) in hashes.iter().enumerate() {
        if index.len() == index.capacity() {
            let bytes = hash_bytes((index.len() + 1).saturating_mul(2), 4);
            let refused = |_| MemoryRefusal::Failed {
                part: DISTINCT,
                bytes,
            };
            index.try_reserve(1, of).map_err(refused)?;
        }
        let first = *index.entry(h, |f| of(f) == h, of).or_insert(r as u32).get();
        if first == r as u32 {
            try_push(&mut firsts, first, DISTINCT)?;
        }
        like.push(first);
    }
    Ok((like, firsts))
}

/// Whether each row has the cells of the row of `like`, in every column.
fn are_alike<'a, A: Access<'a>>(
    columns: &KeyColumns<'a, A>,
    like: &[u32],
    budget: &Budget<'_>,
) -> Result<bool, MemoryRefusal> {
    let pairs = || (like.iter().enumerate()).filter(|&(r, &f)| r != f as usize);
    let held = budget.holding(DISTINCT, distinct_bytes(columns.rows as u64));
    let mut keys: Vec<u64> = Vec::new();
    for k in 0..columns.keys.len() {
        crate::progress::tick_block();
        let same = if columns.is_text(k) {
            pairs().all(|(r, &f)| columns.text_at(k, r) == columns.text_at(k, f as usize))
        } else {
            if keys.capacity() == 0 {
                held.admit("the cells of a column", bytes(columns.rows as u64, 8))?;
                keys = try_with_capacity(columns.rows, DISTINCT)?;
            }
            keys.clear();
            let levels = columns.levels(k).map_or(0, <[_]>::len);
            for lo in (0..columns.rows).step_by(BLOCK) {
                let n = BLOCK.min(columns.rows - lo);
                let cells = columns.cells(k, lo, lo + n);
                each_key(&cells, levels, n, std::iter::repeat_n((), n), |(), key| {
                    keys.push(key)
                });
            }
            pairs().all(|(r, &f)| keys[r] == keys[f as usize])
        };
        if !same {
            return Ok(false);
        }
    }
    Ok(true)
}

/// The first row of each combination, by the keys of a sort, which are equal where the
/// cells are: each column divides the groups of the columns before it. `group` holds the
/// number of each row's group.
fn by_cells<'a, A: Access<'a>>(
    columns: &KeyColumns<'a, A>,
    group: &mut [u32],
    budget: &Budget<'_>,
) -> Result<Vec<u32>, MemoryRefusal> {
    let rows = columns.rows as u64;
    let held = budget.holding(DISTINCT, distinct_bytes(rows));
    held.admit(
        "the groups of the rows",
        bytes(rows, 8).saturating_add(hash_bytes(group.len(), 24)),
    )?;
    group.fill(0);
    let mut firsts = Vec::new();
    for k in 0..columns.keys.len() {
        let keys = column_keys(columns, k, false)?;
        let mut index: KeyMap<(u32, u64), u32> = KeyMap::default();
        firsts.clear();
        for (r, (g, key)) in group.iter_mut().zip(keys).enumerate() {
            try_room(&mut index, DISTINCT)?;
            let next = index.len() as u32;
            *g = *index.entry((*g, key)).or_insert(next);
            if *g == next {
                try_push(&mut firsts, r as u32, DISTINCT)?;
            }
        }
    }
    Ok(firsts)
}

#[cfg(test)]
mod tests;
