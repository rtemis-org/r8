//! The correlation of each pair of the columns of a table.

use std::borrow::Cow;

use super::{
    Coefficient, ColumnsRefusal, Correlated, Correlation, MOST_COLUMNS, correlation, pair_bytes,
    rank_bytes,
};
use crate::access::{Access, ColumnFacts};
use crate::diagnostic::calculation_nan::{CalculationNan, NanPlaces, NanSubject};
use crate::memory::{Budget, MemoryRefusal, bytes, try_collect, try_with_capacity};
use crate::metadata::ColumnKind;
use crate::progress;
use crate::rules::key_cells::{KeyCells, KeyColumns};
use crate::table::gather::{CELLS_FOR_THREADS, beside_host};

/// The part of a call's memory that holds a column's cells as numbers.
const NUMBERS: &str = "the numbers of the columns";

/// The part of a call's memory that holds the result.
pub(crate) const PAIRS: &str = "the pairs of columns";

/// The cells that the threads read between two calls of the host's hook
/// ([`progress::call()`]).
const CELLS_BETWEEN: usize = 1 << 26;

/// The columns of the table of the pairs: the two names, the correlation, and the rows
/// that it reads.
pub const RESULT: [&str; 4] = ["column_x", "column_y", "correlation", "n_used"];

/// The facts of each column of [`RESULT`] for the pairs of `columns`: where one of them is
/// sensitive, so are the correlation and the rows that it reads.
pub fn result_facts<A>(columns: &KeyColumns<'_, A>) -> [ColumnFacts; 4] {
    let of = match columns.keys.iter().any(|k| k.sensitive) {
        true => ColumnFacts::SENSITIVE,
        false => ColumnFacts::default(),
    };
    [
        ColumnFacts::default(),
        ColumnFacts::default(),
        of.clone(),
        of,
    ]
}

/// The missing double.
pub(crate) const MISSING: f64 = f64::from_bits(crate::abi::NA_DOUBLE_BITS);

/// Two columns of a table, by their places among those named, and their correlation.
#[derive(Debug, Clone, Copy, PartialEq)]
#[non_exhaustive]
pub struct Pair {
    /// The first column.
    pub x: usize,
    /// The second column, after the first.
    pub y: usize,
    /// Their correlation.
    pub of: Correlation,
}

impl Pair {
    /// The correlation as a cell, R's missing double where a cell is missing.
    pub fn value(&self) -> f64 {
        self.of.value.unwrap_or(MISSING)
    }
}

/// `(pairs, columns) -> result`: where the correlation of a pair of `columns` is `NaN` and
/// none of its cells is.
pub fn nan_result(pairs: &[Pair], columns: &[&str]) -> Option<CalculationNan> {
    let mut found = (pairs.iter().enumerate()).filter_map(|(i, p)| Some((i, p, p.of.cause?)));
    let (first, pair, cause) = found.next()?;
    let name = |at: usize| columns[at].to_string();
    Some(CalculationNan {
        subject: NanSubject::Column(RESULT[2].to_string()),
        places: NanPlaces::Pairs(name(pair.x), name(pair.y)),
        count: 1 + found.count() as u64,
        of: pairs.len() as u64,
        first: first as u64,
        cause,
        guarded: None,
        infinite: Vec::new(),
        path: String::new(),
        bound: None,
    })
}

/// Why columns have no correlations.
#[derive(Debug, Clone, PartialEq)]
pub enum NoPairs {
    /// The columns that the call names.
    Columns(ColumnsRefusal),
    /// The memory of the numbers and of the result.
    Memory(MemoryRefusal),
}

impl From<MemoryRefusal> for NoPairs {
    fn from(memory: MemoryRefusal) -> NoPairs {
        NoPairs::Memory(memory)
    }
}

/// A column prepared for its correlations, or the refusal of its memory.
type Made<'a> = Result<Correlated<'a>, MemoryRefusal>;

/// The cells of a column until a thread prepares them, and then what it made.
type Preparing<'a> = (Option<Cow<'a, [f64]>>, Option<Made<'a>>);

/// `(columns, coefficient, skip_missing, budget, threads) -> pairs`: the correlation of
/// each pair of `columns`, those of each column with the ones after it, as
/// [`correlation()`] gives it.
///
/// The refusals: fewer than two columns, more than [`MOST_COLUMNS`], a column that holds no numbers,
/// and the memory of the numbers and of the result.
pub fn pairwise<'a, A: Access<'a>>(
    columns: &KeyColumns<'a, A>,
    coefficient: Coefficient,
    skip_missing: bool,
    budget: &Budget<'_>,
    threads: usize,
) -> Result<Vec<Pair>, NoPairs> {
    let (rows, count) = (columns.rows, columns.keys.len());
    if count < 2 {
        return Err(NoPairs::Columns(ColumnsRefusal::Few {
            column: columns.keys.first().map(|key| key.name.clone()),
            each: None,
        }));
    }
    if count > MOST_COLUMNS {
        let columns = count as u64;
        return Err(NoPairs::Columns(ColumnsRefusal::Count { columns }));
    }
    let mut integers = 0;
    for key in &columns.keys {
        match ColumnKind::of(&key.ty) {
            Some(ColumnKind::Double) => {}
            Some(ColumnKind::Integer) => integers += 1,
            Some(held) => {
                return Err(NoPairs::Columns(ColumnsRefusal::NotNumbers {
                    column: key.name.clone(),
                    held,
                }));
            }
            None => unreachable!("the type of a column"),
        }
    }
    let threads = threads.max(1);
    let numbers = bytes(rows as u64, 8).saturating_mul((count + integers) as u64);
    let of_pairs = super::refusal::pairs(count as u64);
    // The names' codes, the correlation, the rows, and the pair with its answer.
    let width = 3 * 4 + 8 + (size_of::<Pair>() + size_of::<Found>()) as u64;
    let held = budget.holding(PAIRS, bytes(of_pairs, width));
    let ranked = match coefficient {
        Coefficient::Pearson => 0,
        Coefficient::Spearman => rank_bytes(rows as u64),
    };
    let at_once = threads.min(count) as u64;
    held.admit(
        NUMBERS,
        numbers.saturating_add(ranked.saturating_mul(at_once)),
    )?;

    let mut made: Vec<Preparing<'_>> = Vec::with_capacity(count);
    for k in 0..count {
        made.push((Some(numbers_of(columns, k)?), None));
    }
    in_parts(&mut made, rows, threads, |(cells, made)| {
        let cells = cells.take().expect("the cells of the column");
        *made = Some(Correlated::new(cells, coefficient, 1));
    });
    let made = made.into_iter().map(|(_, c)| c.expect("a column read"));
    let made: Vec<Correlated<'_>> = made.collect::<Result<_, _>>()?;
    if skip_missing && !made.iter().all(Correlated::is_whole) {
        let at_once = threads.min(of_pairs as usize) as u64;
        let more = pair_bytes(rows as u64, coefficient).saturating_mul(at_once);
        held.holding(NUMBERS, numbers)
            .admit("the rows that each pair reads", more)?;
    }

    let mut found: Vec<Found> = try_with_capacity(of_pairs as usize, PAIRS)?;
    found.extend((0..count).flat_map(|x| (x + 1..count).map(move |y| (x, y, None))));
    in_parts(&mut found, rows, threads, |(x, y, found)| {
        let (x, y) = (&made[*x], &made[*y]);
        *found = Some(correlation(x, y, coefficient, skip_missing, 1));
    });
    let mut pairs = try_with_capacity(found.len(), PAIRS)?;
    for (x, y, of) in found {
        let of = of.expect("a pair read")?;
        pairs.push(Pair { x, y, of });
    }
    Ok(pairs)
}

/// The two columns of a pair, and their correlation once a thread has computed it.
type Found = (usize, usize, Option<Result<Correlation, MemoryRefusal>>);

/// The cells of the column `k`, integers or doubles, as doubles; doubles without a copy.
fn numbers_of<'b, 'a, A: Access<'a>>(
    columns: &'b KeyColumns<'a, A>,
    k: usize,
) -> Result<Cow<'b, [f64]>, MemoryRefusal> {
    let number = |&v: &i32| match v {
        i32::MIN => MISSING,
        v => v.into(),
    };
    Ok(match columns.cells(k, 0, columns.rows) {
        KeyCells::Numbers(x) => x,
        KeyCells::Integers(x) => Cow::Owned(try_collect(x.iter().map(number), NUMBERS)?),
        _ => unreachable!("a column of numbers"),
    })
}

/// Runs `work` on each of `jobs`, which reads columns of `rows` cells, on `threads`
/// threads. The host's hook runs on the calling thread between parts of the jobs, where
/// no other thread works, so that an interrupt waits for one part alone.
fn in_parts<J: Send>(jobs: &mut [J], rows: usize, threads: usize, work: impl Fn(&mut J) + Sync) {
    let size = (CELLS_BETWEEN / rows.max(1)).max(threads);
    for part in jobs.chunks_mut(size) {
        progress::call();
        let cells = rows.saturating_mul(part.len());
        let work = |jobs: &mut [J]| jobs.iter_mut().for_each(&work);
        beside_host(
            part,
            cells,
            false,
            threads,
            CELLS_FOR_THREADS,
            work,
            None,
            || {},
        );
    }
}
