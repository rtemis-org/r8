//! The cells of a new column of texts, taken from other columns of texts: those
//! of a gather and of an unpivot ([`TextCells`]). A first walk sums the bytes
//! of the texts, so that the call admits the memory of every new column before
//! it allocates one, and a second walk writes them in order.

use crate::memory::MemoryRefusal;
use crate::progress::tick_block;
use crate::table::NONE;
use crate::table::gather::GatherPositions;
use crate::table::reshape::kernel::Layout;

use super::{TextBuilder, TextColumn};

/// The cells between two ticks of progress.
pub(super) const WALK: usize = 1 << 14;

/// The cells of a new column of texts, in order.
pub(super) enum TextCells<'a> {
    /// The cells of `from` at `positions`, and those of `fill` at a position
    /// [`NONE`].
    Gather {
        from: &'a TextColumn,
        positions: GatherPositions<'a>,
        fill: TextFill<'a>,
    },
    /// The row `i` of the source `j` at each row of `layout` whose place is
    /// `(i, j)`; a repeated column has one source, which gives the row `i` for
    /// each `j`.
    Unpivot {
        sources: Vec<&'a TextColumn>,
        repeated: bool,
        layout: Layout<'a>,
    },
}

/// The cells that a gather takes at a position [`NONE`].
#[derive(Clone, Copy)]
pub(super) enum TextFill<'a> {
    /// None: a position `NONE` panics.
    None,
    /// The one cell of the column, at every such position.
    Value(&'a TextColumn),
    /// The cell of the column at the position of the same row.
    Column(&'a TextColumn, &'a [u32]),
}

impl TextCells<'_> {
    /// The number of cells.
    pub(super) fn len(&self) -> usize {
        match self {
            TextCells::Gather { positions, .. } => positions.len(),
            TextCells::Unpivot { layout, .. } => layout.len(),
        }
    }

    /// The bytes of the texts, with `buf` for the positions of a pivot's name,
    /// or the refusal of its memory.
    ///
    /// # Panics
    ///
    /// Panics where a position lies outside its column, or is [`NONE`] without
    /// a fill.
    pub(super) fn bytes(&self, buf: &mut Vec<u32>) -> Result<u64, MemoryRefusal> {
        // An unpivot that keeps every row holds each cell of its sources once,
        // or `k` times.
        if let TextCells::Unpivot {
            sources,
            repeated,
            layout: Layout::RowMajor { k, .. } | Layout::ColumnMajor { k, .. },
        } = self
        {
            let sum: u64 = sources.iter().map(|x| x.text_bytes()).sum();
            return Ok(if *repeated { sum * *k as u64 } else { sum });
        }
        if let TextCells::Gather {
            from,
            positions,
            fill: TextFill::None,
        } = self
            && let Some(sum) = positions.with(buf, |rows| from.bytes_at(rows))?
        {
            return Ok(sum);
        }
        // Panics at the first position outside the column, where there is one.
        let mut sum = 0;
        self.walk(buf, |x, i| sum += x.byte_len(i))?;
        Ok(sum)
    }

    /// The column of the cells, whose texts take `bytes` bytes
    /// ([`TextCells::bytes()`]), or the refusal of the memory of `part`.
    pub(super) fn write(
        &self,
        buf: &mut Vec<u32>,
        bytes: u64,
        part: &'static str,
    ) -> Result<TextColumn, MemoryRefusal> {
        if let TextCells::Gather {
            from,
            positions,
            fill: TextFill::None,
        } = self
        {
            return positions.with(buf, |rows| from.taken(rows, bytes, part))?;
        }
        let mut texts = TextBuilder::with_capacity(self.len(), part)?;
        texts.reserve_bytes(bytes, part)?;
        self.walk(buf, |x, i| texts.push_cell(x.get(i)))?;
        texts.finish()
    }

    /// Calls `to` with the column and the position of each cell, in order.
    fn walk(
        &self,
        buf: &mut Vec<u32>,
        to: impl FnMut(&TextColumn, usize),
    ) -> Result<(), MemoryRefusal> {
        match self {
            TextCells::Gather {
                from,
                positions,
                fill,
            } => positions.with(buf, |at| gather(from, at, *fill, to)),
            TextCells::Unpivot {
                sources,
                repeated,
                layout,
            } => {
                unpivot(sources, *repeated, *layout, to);
                Ok(())
            }
        }
    }
}

fn gather(
    from: &TextColumn,
    at: &[u32],
    fill: TextFill<'_>,
    mut to: impl FnMut(&TextColumn, usize),
) {
    if let TextFill::Column(_, positions) = fill {
        assert_eq!(
            positions.len(),
            at.len(),
            "a position of the fill for each cell"
        );
    }
    for (b, part) in at.chunks(WALK).enumerate() {
        tick_block();
        for (j, &p) in part.iter().enumerate() {
            match fill {
                _ if p != NONE => to(from, p as usize),
                TextFill::Value(x) => to(x, 0),
                TextFill::Column(x, positions) => {
                    to(x, positions[b * WALK + j] as usize);
                }
                TextFill::None => panic!("a gather of texts takes `NONE` without a fill"),
            }
        }
    }
}

/// The walk of an unpivot: a loop for each order that keeps every row, which
/// divides once for a run of rows and not once for each.
fn unpivot(
    sources: &[&TextColumn],
    repeated: bool,
    layout: Layout<'_>,
    mut to: impl FnMut(&TextColumn, usize),
) {
    let source = |j: usize| if repeated { sources[0] } else { sources[j] };
    match layout {
        Layout::RowMajor { n, k } => {
            for i in 0..n {
                if i % (WALK / k.clamp(1, WALK)) == 0 {
                    tick_block();
                }
                (0..k).for_each(|j| to(source(j), i));
            }
        }
        Layout::ColumnMajor { n, k } => {
            for j in 0..k {
                let x = source(j);
                for i in 0..n {
                    if i % WALK == 0 {
                        tick_block();
                    }
                    to(x, i);
                }
            }
        }
        Layout::RowMajorAt { .. } | Layout::ColumnMajorAt { .. } => {
            for r in 0..layout.len() {
                if r % WALK == 0 {
                    tick_block();
                }
                let (i, j) = layout.place(r);
                to(source(j), i);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::table::gather::tests::panic_of;

    /// `n` cells: every fourth missing, the others of 0 to 3 characters of 1 to
    /// 4 bytes, from the text `start` on; a slice of a longer column.
    fn column(start: usize, n: usize) -> TextColumn {
        const TEXTS: [&str; 7] = ["", "a", "é", "治験", "🙂b", "NA", "xyz"];
        let cell = |i: usize| (i % 4 != 3).then(|| TEXTS[(start + i) % 7]);
        let x: TextColumn = (0..n + 2).map(cell).collect();
        x.slice(1..n + 1)
    }

    /// The cells that `cells` writes, after a check that it counts their bytes.
    fn written(cells: &TextCells<'_>) -> Vec<Option<String>> {
        let mut buf = Vec::new();
        let bytes = cells.bytes(&mut buf).unwrap();
        let x = cells.write(&mut buf, bytes, "the texts").unwrap();
        let sum: u64 = x.byte_lens().flatten().sum();
        assert_eq!((x.len(), bytes), (cells.len(), sum));
        x.iter().map(|t| t.map(String::from)).collect()
    }

    fn gathered(from: &TextColumn, at: &[u32], fill: TextFill<'_>) -> Vec<Option<String>> {
        let positions = GatherPositions::Rows(at);
        written(&TextCells::Gather {
            from,
            positions,
            fill,
        })
    }

    #[test]
    fn a_gather_takes_each_text_and_each_missing_cell_at_its_position() {
        let (x, y) = (column(0, 9), column(3, 5));
        let text = |x: &TextColumn, i: u32| x.get(i as usize).map(String::from);
        let at = [8, 0, 0, 2, 5];
        let want: Vec<_> = at.iter().map(|&i| text(&x, i)).collect();
        assert_eq!(gathered(&x, &at, TextFill::None), want);
        let at = [NONE, 1, NONE, 2];
        for fill in [None, Some(""), Some("治")] {
            let filled = fill.map(String::from);
            let want = [filled.clone(), text(&x, 1), filled, text(&x, 2)];
            let fill = [fill].into_iter().collect();
            assert_eq!(gathered(&x, &at, TextFill::Value(&fill)), want);
        }
        let want = [text(&y, 4), text(&x, 1), text(&y, 2), text(&x, 2)];
        assert_eq!(gathered(&x, &at, TextFill::Column(&y, &[4, 0, 2, 9])), want);
        assert!(gathered(&column(0, 0), &[], TextFill::None).is_empty());
    }

    #[test]
    fn an_unpivot_takes_the_cell_of_each_place() {
        for (n, k) in [(5, 3), (1, 4), (0, 2)] {
            let columns: Vec<TextColumn> = (0..k).map(|j| column(j, n)).collect();
            let at: Vec<u32> = (0..(n * k) as u32).filter(|r| r % 3 != 1).collect();
            for layout in [
                Layout::RowMajor { n, k },
                Layout::ColumnMajor { n, k },
                Layout::RowMajorAt { k, at: &at },
                Layout::ColumnMajorAt { n, at: &at },
            ] {
                for repeated in [false, true] {
                    let sources = columns[..if repeated { 1 } else { k }].iter().collect();
                    let want: Vec<_> = (0..layout.len())
                        .map(|r| layout.place(r))
                        .map(|(i, j)| columns[if repeated { 0 } else { j }].get(i))
                        .map(|t| t.map(String::from))
                        .collect();
                    let cells = TextCells::Unpivot {
                        sources,
                        repeated,
                        layout,
                    };
                    assert_eq!(written(&cells), want, "{n} by {k}, {repeated}");
                }
            }
        }
    }

    #[test]
    fn a_position_outside_and_an_unfilled_none_panic_and_refused_memory_is_a_refusal() {
        let x = column(0, 4);
        let cells = |at| TextCells::Gather {
            from: &x,
            positions: GatherPositions::Rows(at),
            fill: TextFill::None,
        };
        let said = panic_of(|| {
            cells(&[1, 4]).bytes(&mut Vec::new()).unwrap();
        });
        assert_eq!(said, "cell 4 of a column of 4 cells");
        let said = panic_of(|| {
            cells(&[NONE]).bytes(&mut Vec::new()).unwrap();
        });
        assert_eq!(said, "a gather of texts takes `NONE` without a fill");
        let refused = cells(&[1]).write(&mut Vec::new(), 1 << 62, "the texts");
        assert!(matches!(
            refused,
            Err(MemoryRefusal::Failed { part: "the texts", bytes }) if bytes == 1 << 62
        ));
    }
}
