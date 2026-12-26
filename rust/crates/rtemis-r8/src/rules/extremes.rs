//! The minimum and the maximum of one column, which one pass over the rows
//! gives together ([`parallel::column_extremes`]).
//!
//! A call such as `r8map(x, calc(max(each()) - min(each())), by = "k")`, or
//! `r8summarize(x, low = min(a), high = max(a), by = "k")`, takes both
//! `min()` and `max()` of a column. The batch lists, before the expressions
//! are evaluated, each column whose `min()` and `max()`, with one `skip`, are
//! both among the call's aggregates over one column. The first use of either
//! runs the pass, and each part stays until its last use. A column of `min()`
//! alone or of `max()` alone takes [`parallel::column_states`].

use std::cell::RefCell;
use std::collections::HashMap;
use std::sync::Arc;

use super::compile::{Cell, Op, Rows};
use super::parallel::{self, Cells, Part};
use super::rows::{Groups, column_aggregates};
use crate::memory::MemoryRefusal;

/// A column of both `min()` and `max()`.
struct Ends<'a> {
    cells: Cells<'a>,
    /// The parts of `min()` and of `max()`, once the pass has run.
    parts: [Option<Part>; 2],
    /// The uses of `min()` and of `max()` left.
    uses: [usize; 2],
}

/// The columns of a call's expressions whose minimum and maximum one pass
/// gives.
pub(super) struct ExtremeBatch<'a> {
    /// The column of each name, without `skip` and with it.
    columns: RefCell<HashMap<Box<str>, [Option<Ends<'a>>; 2]>>,
    groups: Option<Arc<Groups>>,
    rows: usize,
    threads: usize,
}

/// The place of `op`, `min()` or `max()`, in [`Ends::parts`].
fn end(op: Op) -> usize {
    usize::from(op == Op::Max)
}

impl<'a> ExtremeBatch<'a> {
    /// The batch of the columns of `exprs` of both `min()` and `max()`, whose
    /// cells `array` gives where the host holds them as one array, over
    /// `rows` rows in `groups`, on up to `threads` threads.
    pub(super) fn new<'r>(
        exprs: impl Iterator<Item = &'r Rows>,
        array: impl Fn(&Cell) -> Option<Cells<'a>>,
        groups: Option<Arc<Groups>>,
        rows: usize,
        threads: usize,
    ) -> ExtremeBatch<'a> {
        // The uses of `min()` and of `max()` of each column and `skip`.
        let mut uses: HashMap<(&'r str, bool), (&'r Cell, [usize; 2])> = HashMap::new();
        for of in exprs {
            for (op, k, skip) in column_aggregates(of) {
                if matches!(op, Op::Min | Op::Max) {
                    let c = &of.cells[k];
                    uses.entry((&c.name, skip)).or_insert((c, [0, 0])).1[end(op)] += 1;
                }
            }
        }
        let mut columns: HashMap<Box<str>, [Option<Ends<'a>>; 2]> = HashMap::new();
        for ((name, skip), (c, uses)) in uses {
            if uses.contains(&0) {
                continue;
            }
            if let Some(cells) = array(c) {
                columns.entry(name.into()).or_default()[usize::from(skip)] = Some(Ends {
                    cells,
                    parts: [None, None],
                    uses,
                });
            }
        }
        ExtremeBatch {
            columns: RefCell::new(columns),
            groups,
            rows,
            threads,
        }
    }

    /// The part of `op`, `min()` or `max()`, of the column `name` with
    /// `skip`, and its cells; `None` where the batch does not hold it. The
    /// first use of a column runs its pass, whose states the allocator can refuse.
    pub(super) fn take(
        &self,
        name: &str,
        skip: bool,
        op: Op,
    ) -> Result<Option<(Part, Cells<'a>)>, MemoryRefusal> {
        let mut columns = self.columns.borrow_mut();
        let held = columns.get_mut(name);
        let Some(column) = held.and_then(|c| c[usize::from(skip)].as_mut()) else {
            return Ok(None);
        };
        let j = end(op);
        if column.uses[j] == 0 {
            return Ok(None);
        }
        if column.parts[j].is_none() {
            let ids = self.groups.as_ref().map(|g| &g.ids[..]);
            let g = self.groups.as_ref().map_or(1, |g| g.count);
            let parts =
                parallel::column_extremes(column.cells, ids, g, self.rows, skip, self.threads)?;
            column.parts = parts.map(Some);
        }
        column.uses[j] -= 1;
        let part = if column.uses[j] == 0 {
            column.parts[j].take()
        } else {
            column.parts[j].clone()
        };
        Ok(part.map(|p| (p, column.cells)))
    }
}
