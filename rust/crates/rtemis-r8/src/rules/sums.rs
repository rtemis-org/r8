//! The sums and means of the columns of a call's expressions, whose kernel
//! adds [`SUM_COLUMNS`] columns in one pass over the rows
//! ([`parallel::sum_states`]).
//!
//! A call such as `r8map(x, calc(mean(each())), by = "k")` holds one
//! expression for each column, each with the mean of its column. The batch
//! lists, before the expressions are evaluated, the columns of the sums and
//! means over one column, in the order of their first use, and puts each
//! column in a pass with the next columns of its kind and `skip`. The first
//! use of a column runs its pass, which gives the parts of every column of
//! the pass; a part stays until its last use.

use std::cell::RefCell;
use std::collections::HashMap;
use std::sync::Arc;

use super::compile::{Cell, Op, Rows};
use super::parallel::{self, Cells, Part, SUM_COLUMNS};
use super::rows::{Groups, column_aggregates};
use crate::memory::MemoryRefusal;

/// A column of a sum or a mean.
struct Summed<'a> {
    cells: Cells<'a>,
    skip: bool,
    /// The pass that adds it, among [`SumBatch::passes`].
    pass: usize,
}

/// The columns of the sums and means of a call's expressions, in passes of
/// at most [`SUM_COLUMNS`] columns.
pub(super) struct SumBatch<'a> {
    columns: Vec<Summed<'a>>,
    /// The column of each name, for a sum without `skip` and with it;
    /// [`NOT_SUMMED`] where the host holds the column as no array.
    index: HashMap<Box<str>, [Option<usize>; 2]>,
    /// The columns of each pass, in the order of their first use.
    passes: Vec<Vec<usize>>,
    /// The part of each column that a pass gave and a later use takes, and
    /// the uses of each column left.
    parts: RefCell<(Vec<Option<Part>>, Vec<usize>)>,
    groups: Option<Arc<Groups>>,
    rows: usize,
    threads: usize,
}

/// The place in [`SumBatch::index`] of a column that the host holds as no
/// array, whose sums take the evaluator's own path.
const NOT_SUMMED: usize = usize::MAX;

impl<'a> SumBatch<'a> {
    /// The batch of the sums and means over one column of `exprs`, whose
    /// cells `array` gives where the host holds them as one array, over
    /// `rows` rows in `groups`, on up to `threads` threads.
    pub(super) fn new<'r>(
        exprs: impl Iterator<Item = &'r Rows>,
        array: impl Fn(&Cell) -> Option<Cells<'a>>,
        groups: Option<Arc<Groups>>,
        rows: usize,
        threads: usize,
    ) -> SumBatch<'a> {
        let mut columns: Vec<Summed<'a>> = Vec::new();
        let mut index: HashMap<Box<str>, [Option<usize>; 2]> = HashMap::new();
        let mut passes: Vec<Vec<usize>> = Vec::new();
        let mut uses: Vec<usize> = Vec::new();
        // The pass that takes the next column of each kind and `skip`.
        let mut open: [Option<usize>; 4] = [None; 4];
        for of in exprs {
            for (_, k, skip) in column_aggregates(of)
                .into_iter()
                .filter(|(op, ..)| matches!(op, Op::Sum | Op::Mean))
            {
                let c = &of.cells[k];
                let slot = &mut index.entry(c.name.clone()).or_default()[usize::from(skip)];
                match *slot {
                    Some(NOT_SUMMED) => {}
                    Some(e) => uses[e] += 1,
                    None => {
                        let Some(cells) = array(c) else {
                            *slot = Some(NOT_SUMMED);
                            continue;
                        };
                        let class = 2 * usize::from(matches!(cells, Cells::Integers(_)))
                            + usize::from(skip);
                        let pass = match open[class] {
                            Some(p) if passes[p].len() < SUM_COLUMNS => p,
                            _ => {
                                passes.push(Vec::with_capacity(SUM_COLUMNS));
                                open[class] = Some(passes.len() - 1);
                                passes.len() - 1
                            }
                        };
                        *slot = Some(columns.len());
                        passes[pass].push(columns.len());
                        columns.push(Summed { cells, skip, pass });
                        uses.push(1);
                    }
                }
            }
        }
        let parts = (0..columns.len()).map(|_| None).collect();
        SumBatch {
            columns,
            index,
            passes,
            parts: RefCell::new((parts, uses)),
            groups,
            rows,
            threads,
        }
    }

    /// The part of the sum or the mean of the column `name` with `skip`, and
    /// its cells; `None` where the batch does not hold it. The first use of a
    /// column of a pass runs the pass, whose states the allocator can refuse.
    pub(super) fn take(
        &self,
        name: &str,
        skip: bool,
    ) -> Result<Option<(Part, Cells<'a>)>, MemoryRefusal> {
        let e = self.index.get(name).and_then(|i| i[usize::from(skip)]);
        let Some((e, column)) = e.and_then(|e| Some((e, self.columns.get(e)?))) else {
            return Ok(None);
        };
        let mut held = self.parts.borrow_mut();
        let (parts, uses) = &mut *held;
        if uses[e] == 0 {
            return Ok(None);
        }
        if parts[e].is_none() {
            let pass = &self.passes[column.pass];
            let cells: Vec<Cells<'a>> = pass.iter().map(|&c| self.columns[c].cells).collect();
            let ids = self.groups.as_ref().map(|g| &g.ids[..]);
            let g = self.groups.as_ref().map_or(1, |g| g.count);
            let largest = self.groups.as_ref().map_or(self.rows, |g| g.largest());
            let computed = parallel::sum_states(
                &cells,
                ids,
                g,
                largest,
                self.rows,
                column.skip,
                self.threads,
            )?;
            for (&c, p) in pass.iter().zip(computed) {
                if uses[c] > 0 {
                    parts[c] = Some(p);
                }
            }
        }
        uses[e] -= 1;
        let part = if uses[e] == 0 {
            parts[e].take()
        } else {
            parts[e].clone()
        };
        Ok(part.map(|p| (p, column.cells)))
    }
}
