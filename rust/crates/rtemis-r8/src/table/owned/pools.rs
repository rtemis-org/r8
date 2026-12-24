//! One pool for the texts of several columns, whose codes an operation then
//! copies as numbers: the columns of a bind, a column and the cells written into
//! it, a gathered column and its fill, and the columns that an unpivot stacks.

use hashbrown::HashMap;

use super::text::REPEATED;
use super::{TextBuilder, TextColumn};
use crate::abi::NA_INTEGER;
use crate::memory::{MemoryRefusal, try_with_capacity};

/// The part of a call's memory that a pool takes.
const POOL: &str = "the distinct texts";

/// The new texts that are searched one after another in the pool; more of them
/// are searched in an index of it, whose build reads every text.
const FEW: usize = 8;

/// How columns of texts become one.
pub(super) enum Pools {
    /// As they are: columns of codes over one pool.
    One,
    /// As these columns of codes over one pool, each of the cells of its own.
    United(Vec<TextColumn>),
    /// As texts, for their texts are not few beside the rows, or no column holds
    /// codes.
    Apart,
}

/// `(columns, rows) -> pools`: the form in which the columns `x` give a new column
/// of `rows` cells. Their pools become one where all their texts, the cells of a
/// column of offsets among them, are few beside the rows ([`REPEATED`]), or where
/// one pool is all that they hold.
pub(super) fn pools(x: &[&TextColumn], rows: usize) -> Result<Pools, MemoryRefusal> {
    let Some(base) = x.iter().max_by_key(|x| x.pool_len()) else {
        return Ok(Pools::Apart);
    };
    if base.codes().is_none() {
        return Ok(Pools::Apart);
    }
    if x.iter().all(|x| x.shares_pool(base)) {
        return Ok(Pools::One);
    }
    let others = (0..x.len()).filter(|&k| !x[k].shares_pool(base));
    let first = others.filter(|&k| (0..k).all(|j| !x[k].shares_pool(x[j])));
    let more: usize = first.map(|k| x[k].texts().len()).sum();
    if more > 0 && (base.pool_len() + more).saturating_mul(REPEATED) > rows {
        return Ok(Pools::Apart);
    }
    united(base, x, more).map(Pools::United)
}

/// The column `x` of codes, and the code of the text `text` in its pool, which
/// gains the text where it lacks it.
pub(super) fn with_text(x: &TextColumn, text: &str) -> Result<(TextColumn, i32), MemoryRefusal> {
    let one: TextColumn = [Some(text)].into_iter().collect();
    let mut made = united(x, &[x, &one], 1)?;
    let (one, x) = (
        made.pop().expect("the text"),
        made.pop().expect("the column"),
    );
    Ok((x, one.codes().expect("a column of codes")[0]))
}

/// The columns `x` over the pool of `base`, one of them, with the texts of the
/// others that it lacks; the others hold `more` texts. The index grows by the texts
/// of one column at a time, so that it stays near the size of the distinct texts
/// where the columns share most of theirs.
fn united(
    base: &TextColumn,
    x: &[&TextColumn],
    more: usize,
) -> Result<Vec<TextColumn>, MemoryRefusal> {
    let n = base.pool_len();
    let indexed = if more > FEW { n } else { 0 };
    let mut index: HashMap<&str, i32> = HashMap::new();
    fn reserve(index: &mut HashMap<&str, i32>, more: usize) -> Result<(), MemoryRefusal> {
        let bytes = (index.len() + more) as u64 * size_of::<(&str, i32)>() as u64;
        let failed = |_| MemoryRefusal::Failed { part: POOL, bytes };
        index.try_reserve(more).map_err(failed)
    }
    reserve(&mut index, indexed)?;
    index.extend(base.texts().flatten().zip(1..).take(indexed));
    let mut added: Vec<&str> = try_with_capacity(more, POOL)?;
    let mut maps: Vec<Option<Vec<i32>>> = Vec::with_capacity(x.len());
    for (k, x_k) in x.iter().enumerate() {
        let map = if x_k.shares_pool(base) {
            None
        } else if let Some(j) = (0..k).find(|&j| x_k.shares_pool(x[j])) {
            maps[j].clone()
        } else {
            let texts = x_k.texts().len();
            reserve(&mut index, texts)?;
            let mut map = try_with_capacity(texts, POOL)?;
            for text in x_k.texts() {
                map.push(match text {
                    None => NA_INTEGER,
                    Some(t) => *index.entry(t).or_insert_with(|| {
                        let held = (indexed == 0).then(|| base.texts().position(|p| p == Some(t)));
                        held.flatten().map_or_else(
                            || {
                                added.push(t);
                                (n + added.len()) as i32
                            },
                            |i| i as i32 + 1,
                        )
                    }),
                });
            }
            Some(map)
        };
        maps.push(map);
    }
    let pool = match added.is_empty() {
        true => base.clone(),
        false => {
            let mut pool = TextBuilder::with_capacity(n + added.len(), POOL)?;
            base.texts().for_each(|t| pool.push_cell(t));
            added.iter().for_each(|t| pool.push(t));
            pool.finish()?
        }
    };
    let columns = x.iter().zip(maps);
    columns.map(|(x, map)| x.over(&pool, map, POOL)).collect()
}

#[cfg(test)]
mod tests;
