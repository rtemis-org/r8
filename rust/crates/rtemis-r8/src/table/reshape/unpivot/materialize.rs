//! The columns of an unpivot's result, written through a host
//! ([`Unpivoted::materialize()`]): the host allocates each column and
//! completes it, the reshape kernels ([`super::super::kernel`]) write the
//! columns of numbers and each column of texts whose array the host gives,
//! and the host writes every other column of texts on the calling thread, in
//! blocks that the core orders.

use crate::memory::MemoryRefusal;
use crate::progress::tick_block;
use crate::table::gather::{CELLS_FOR_THREADS, CellStorage, HostColumns, UnheldTexts, beside_host};
use crate::table::reshape::kernel::{self, Layout};

use super::{Source, Unpivoted};

/// The texts that the host writes in one call, and the rows of `x` between
/// two ticks of progress where the calling thread writes texts.
const TEXT_BLOCK: usize = 1 << 10;

/// The texts of a block that the kernels write in order before the host
/// writes them in one call ([`HostColumns::write_texts()`]): 128 KB of texts
/// of 8 bytes. The kernels tick progress every 4,096 rows.
const FILL_BLOCK: usize = 1 << 14;

/// The cells of a column of the result that a kernel writes: the arrays of
/// its sources, one for a repeated column and one for each stacked column of
/// a value column, and the new column's array; texts of the host's type `T`.
enum Cells<'a, T> {
    Doubles(Vec<&'a [f64]>, &'a mut [f64]),
    Integers(Vec<&'a [i32]>, &'a mut [i32]),
    Integers64(Vec<&'a [i64]>, &'a mut [i64]),
    Texts(Vec<&'a [T]>, &'a mut [T]),
}

/// A column of the result that a reshape kernel writes.
enum Job<'a, T> {
    /// A repeated column: each row of its source once for each stacked
    /// column ([`kernel::repeat()`]).
    Repeat(Cells<'a, T>),
    /// The names column: the code of each row's stacked column
    /// ([`kernel::names()`]).
    Names(&'a mut [i32]),
    /// A value column: the cells of its stacked columns
    /// ([`kernel::values()`]).
    Values(Cells<'a, T>),
    /// A value column of factors whose levels it combines: the codes of its
    /// stacked columns, each mapped by its column's map to the value column's
    /// levels ([`kernel::values_codes()`]).
    Recode(Vec<&'a [i32]>, Vec<&'a [i32]>, &'a mut [i32]),
}

impl<T: Copy + Send + Sync> Job<'_, T> {
    /// Writes the column, the rows of `layout`, on `threads` threads.
    fn run(&mut self, layout: Layout<'_>, threads: usize) {
        match self {
            Job::Repeat(Cells::Doubles(s, out)) => kernel::repeat(s[0], layout, out, threads),
            Job::Repeat(Cells::Integers(s, out)) => kernel::repeat(s[0], layout, out, threads),
            Job::Repeat(Cells::Integers64(s, out)) => kernel::repeat(s[0], layout, out, threads),
            Job::Repeat(Cells::Texts(s, out)) => kernel::repeat(s[0], layout, out, threads),
            Job::Names(out) => kernel::names(layout, out, threads),
            Job::Values(Cells::Doubles(s, out)) => kernel::values(s, layout, out, threads),
            Job::Values(Cells::Integers(s, out)) => kernel::values(s, layout, out, threads),
            Job::Values(Cells::Integers64(s, out)) => kernel::values(s, layout, out, threads),
            Job::Values(Cells::Texts(s, out)) => kernel::values(s, layout, out, threads),
            Job::Recode(s, maps, out) => kernel::values_codes(s, maps, layout, out, threads),
        }
    }
}

/// A column of texts of the result, which the host writes on the calling
/// thread: its sources, one for a repeated column and one for each stacked
/// column of a value column, whether it is repeated, and the new column.
struct TextColumn<'a, H: HostColumns> {
    sources: Vec<&'a [H::Text]>,
    repeated: bool,
    new: &'a mut H::NewColumn,
}

impl Unpivoted {
    /// The columns of the result, in the order of [`Unpivoted::columns`],
    /// over `x`, the host's columns of the unpivoted table in order, which
    /// [`Source`] numbers. The host allocates each column: the names column
    /// by [`HostColumns::allocate_codes()`], and every other column by
    /// [`HostColumns::allocate()`] like its first source. The reshape kernels
    /// write the columns of numbers and each column of texts whose array the
    /// host gives ([`HostColumns::text_slice_mut()`]), and the host writes
    /// every other column of texts on the calling thread
    /// ([`HostColumns::write_texts()`], [`HostColumns::scatter_texts()`]).
    /// Where the call has more than one
    /// thread, the result has a column of texts, and its columns of numbers
    /// hold at least 2^20 cells, the kernels run on the other threads while
    /// the calling thread writes the texts. The host completes each column
    /// once its cells are written ([`HostColumns::finish_unpivoted()`]).
    ///
    /// A repeated column of texts in row-major order is written in blocks of
    /// 1,024 rows of `x`, one stacked position at a time, so that consecutive
    /// writes take different texts: R raises the reference count of each
    /// string that `SET_STRING_ELT()` stores, and the raises of one string
    /// one after another wait on each other.
    ///
    /// Every source is a column of `x_rows` cells, a source of numbers one that
    /// the host holds as an array, and the sources of a value column share one
    /// storage. A column of texts of which the host holds a source in no array
    /// is written by the host ([`HostColumns::unpivot_unheld()`]); a recoded value column's sources are
    /// integers. A host that holds a column of numbers in no array, such as one
    /// of R's ALTREP vectors, passes a held copy of it, since the kernels read
    /// arrays.
    ///
    /// # Panics
    ///
    /// Where a source of numbers is held in no array, where a source held as an
    /// array has another number of cells than `x_rows`, where the sources of a
    /// value column differ in storage, and where those of a recoded one are not
    /// integers. The message names the column. R8 stores a value in its type's
    /// storage at construction, so each is an error of the host.
    pub fn materialize<H: HostColumns>(
        &self,
        x: &[H::Column],
        host: &mut H,
        threads: usize,
    ) -> Result<Vec<H::NewColumn>, MemoryRefusal> {
        let storages: Vec<Option<CellStorage>> = self
            .columns
            .iter()
            .map(|c| self.storage(x, host, c))
            .collect();
        let mut news: Vec<H::NewColumn> = self
            .columns
            .iter()
            .map(|c| match first_source(&c.source) {
                Some(i) => host.allocate(x[i], self.rows),
                None => host.allocate_codes(self.rows),
            })
            .collect::<Result<_, _>>()?;
        let h: &H = host;
        let mut jobs: Vec<Job<'_, H::Text>> = Vec::new();
        let mut texts: Vec<TextColumn<'_, H>> = Vec::new();
        let mut unheld: Vec<UnheldTexts<'_, H>> = Vec::new();
        for ((c, new), storage) in self.columns.iter().zip(news.iter_mut()).zip(&storages) {
            let sources: Vec<H::Column> = sources(&c.source).iter().map(|&i| x[i]).collect();
            let doubles = || -> Vec<&[f64]> {
                let f = |&s| h.f64_slice(s).expect("a column of doubles");
                sources.iter().map(f).collect()
            };
            let integers = || -> Vec<&[i32]> {
                let f = |&s| h.i32_slice(s).expect("a column of integers");
                sources.iter().map(f).collect()
            };
            match (&c.source, *storage) {
                (Source::Names, _) => {
                    jobs.push(Job::Names(cells_of(h.i32_slice_mut(new), self.rows)))
                }
                (source, Some(CellStorage::Texts)) => {
                    let repeated = matches!(source, Source::Repeated(_));
                    let arrays: Option<Vec<&[H::Text]>> =
                        sources.iter().map(|&s| h.text_slice(s)).collect();
                    let Some(sources) = arrays else {
                        unheld.push(UnheldTexts {
                            new,
                            sources,
                            repeated,
                        });
                        continue;
                    };
                    // Asked twice, since the borrow of `new` in an answer of
                    // `None` would last as long as one of `Some`.
                    if h.text_slice_mut(new).is_some() {
                        let cells =
                            Cells::Texts(sources, cells_of(h.text_slice_mut(new), self.rows));
                        jobs.push(if repeated {
                            Job::Repeat(cells)
                        } else {
                            Job::Values(cells)
                        });
                    } else {
                        texts.push(TextColumn {
                            sources,
                            repeated,
                            new,
                        });
                    }
                }
                (Source::Values(v), storage) if v.recode.is_some() => {
                    let recode = v.recode.as_ref().expect("a recode");
                    assert_eq!(
                        storage,
                        Some(CellStorage::Integers),
                        "the recoded value column `{}` is stored as {storage:?}, not as integers",
                        c.name
                    );
                    assert_eq!(
                        recode.maps.len(),
                        sources.len(),
                        "a map for each stacked column"
                    );
                    let maps = recode.maps.iter().map(Vec::as_slice).collect();
                    let out = cells_of(h.i32_slice_mut(new), self.rows);
                    jobs.push(Job::Recode(integers(), maps, out));
                }
                (source, storage) => {
                    let cells = match storage {
                        Some(CellStorage::Doubles) => {
                            Cells::Doubles(doubles(), cells_of(h.f64_slice_mut(new), self.rows))
                        }
                        Some(CellStorage::Integers64) => {
                            let f = |&s| h.i64_slice(s).expect("a column of 64-bit integers");
                            let integers = sources.iter().map(f).collect();
                            Cells::Integers64(integers, cells_of(h.i64_slice_mut(new), self.rows))
                        }
                        _ => Cells::Integers(integers(), cells_of(h.i32_slice_mut(new), self.rows)),
                    };
                    jobs.push(match source {
                        Source::Repeated(_) => Job::Repeat(cells),
                        _ => Job::Values(cells),
                    });
                }
            }
        }
        let layout = self.layout();
        if self.rows > 0 {
            if !unheld.is_empty() {
                h.unpivot_unheld(&mut unheld, layout, threads)?;
            }
            let cells = jobs.len() * self.rows;
            let split = threads > 1 && !texts.is_empty() && cells >= CELLS_FOR_THREADS;
            let kernel_threads = if split { threads - 1 } else { threads };
            beside_host(
                &mut jobs,
                cells,
                !texts.is_empty(),
                if split { 2 } else { 1 },
                CELLS_FOR_THREADS,
                |part| {
                    for job in part {
                        job.run(layout, kernel_threads);
                    }
                },
                None,
                || {
                    let mut block: Vec<H::Text> = Vec::with_capacity(TEXT_BLOCK);
                    let mut positions: Vec<u32> = Vec::with_capacity(TEXT_BLOCK);
                    for t in &mut texts {
                        write_text_column(h, t, layout, &mut block, &mut positions);
                    }
                },
            );
        }
        drop((jobs, texts, unheld));
        for (i, (c, new)) in self.columns.iter().zip(news.iter_mut()).enumerate() {
            let from = first_source(&c.source).map(|s| x[s]);
            host.finish_unpivoted(new, from, self, i);
        }
        Ok(news)
    }

    /// The storage of the column `c` of the result, read from its sources,
    /// `None` for the names column. A source of numbers that the host holds in
    /// no array panics, and so does a source whose array holds another number
    /// of cells than `x_rows`, or of another storage than the first.
    fn storage<H: HostColumns>(
        &self,
        x: &[H::Column],
        host: &H,
        c: &super::UnpivotedColumn,
    ) -> Option<CellStorage> {
        let mut storage = None;
        for &i in sources(&c.source) {
            let s = host.storage(x[i]);
            let len = match s {
                CellStorage::Doubles => host.f64_slice(x[i]).map(<[_]>::len),
                CellStorage::Integers | CellStorage::TextCodes => {
                    host.i32_slice(x[i]).map(<[_]>::len)
                }
                CellStorage::Integers64 => host.i64_slice(x[i]).map(<[_]>::len),
                CellStorage::Texts => Some(host.text_slice(x[i]).map_or(self.x_rows, <[_]>::len)),
            };
            let Some(len) = len else {
                panic!(
                    "the column `{}` of an unpivot reads the column {i} of `x`, which the host holds in no array",
                    c.name
                )
            };
            assert_eq!(
                len, self.x_rows,
                "the column {i} of `x`, a source of `{}`, holds one cell for each row of `x`",
                c.name
            );
            match storage {
                None => storage = Some(s),
                Some(first) if first != s => panic!(
                    "the stacked columns of the value column `{}` are stored as {first:?} and {s:?}",
                    c.name
                ),
                Some(_) => {}
            }
        }
        storage
    }
}

/// The array of a new column of `rows` cells, which the host gives for a
/// column allocated like a source held as such an array.
fn cells_of<T>(cells: Option<&mut [T]>, rows: usize) -> &mut [T] {
    let cells = cells.expect("a new column of the storage of its sources");
    assert_eq!(cells.len(), rows, "a new column of one cell for each row");
    cells
}

/// The places among the columns of `x` of the sources of a column of the
/// result: one for a repeated column, its stacked columns for a value column,
/// and none for the names column.
fn sources(source: &Source) -> &[usize] {
    match source {
        Source::Repeated(i) => std::slice::from_ref(i),
        Source::Names => &[],
        Source::Values(v) => &v.columns,
    }
}

/// The place among the columns of `x` of the first source of a column of the
/// result, whose storage and attributes the column takes; `None` for the
/// names column.
fn first_source(source: &Source) -> Option<usize> {
    sources(source).first().copied()
}

/// Writes the column of texts `t`, the rows of `layout`, through the host,
/// each cell once, with a tick of progress at least every 4,096 rows: a
/// repeated column in row-major order by [`HostColumns::scatter_texts()`] in
/// blocks of [`TEXT_BLOCK`] rows of `x`, one stacked position at a time; the
/// rest by [`HostColumns::write_texts()`]: in column-major order, the runs of
/// each source that each position holds; a value column in row-major order
/// by blocks of at most [`FILL_BLOCK`] consecutive rows of the result, which
/// the reshape kernels write into `block` on the calling thread; and the kept
/// rows by blocks of [`TEXT_BLOCK`] rows of the result, which the kernels
/// write in the same way.
fn write_text_column<H: HostColumns>(
    h: &H,
    t: &mut TextColumn<'_, H>,
    layout: Layout<'_>,
    block: &mut Vec<H::Text>,
    positions: &mut Vec<u32>,
) {
    let TextColumn {
        sources,
        repeated,
        new,
    } = t;
    let source = |j: usize| if *repeated { sources[0] } else { sources[j] };
    match layout {
        Layout::RowMajor { n, k } if *repeated => {
            let src = sources[0];
            for lo in (0..n).step_by(TEXT_BLOCK) {
                tick_block();
                let hi = (lo + TEXT_BLOCK).min(n);
                // The positions of the stacked position 0, each advanced by
                // one for the next.
                positions.clear();
                positions.extend((lo..hi).map(|i| (i * k) as u32));
                for j in 0..k {
                    if j > 0 {
                        positions.iter_mut().for_each(|p| *p += 1);
                    }
                    h.scatter_texts(new, positions, &src[lo..hi]);
                }
            }
        }
        Layout::RowMajor { n, k } => {
            // Blocks of rows of `x`, each the long form of its rows of the
            // stacked columns.
            let step = (FILL_BLOCK / k).max(1);
            let mut part: Vec<&[H::Text]> = Vec::with_capacity(k);
            for lo in (0..n).step_by(step) {
                let hi = (lo + step).min(n);
                part.clear();
                part.extend(sources.iter().map(|s| &s[lo..hi]));
                filled(block, (hi - lo) * k, h.missing_text());
                kernel::values(&part, Layout::RowMajor { n: hi - lo, k }, block, 1);
                h.write_texts(new, lo * k, block);
            }
        }
        Layout::ColumnMajor { n, k } => {
            for lo in (0..n).step_by(TEXT_BLOCK) {
                tick_block();
                let hi = (lo + TEXT_BLOCK).min(n);
                for j in 0..k {
                    h.write_texts(new, j * n + lo, &source(j)[lo..hi]);
                }
            }
        }
        Layout::RowMajorAt { k, at } => {
            let part = |at| Layout::RowMajorAt { k, at };
            write_kept(h, new, block, sources, *repeated, at, part);
        }
        Layout::ColumnMajorAt { n, at } => {
            let part = |at| Layout::ColumnMajorAt { n, at };
            write_kept(h, new, block, sources, *repeated, at, part);
        }
    }
}

/// Writes the kept rows `at` of a column of texts, of the sources `sources`,
/// by blocks of [`TEXT_BLOCK`] rows, each the layout `part` of its places,
/// which the kernels write into `block` in order: a block that stays in the
/// first level of the cache while the host reads it.
fn write_kept<'a, H: HostColumns>(
    h: &H,
    new: &mut H::NewColumn,
    block: &mut Vec<H::Text>,
    sources: &[&[H::Text]],
    repeated: bool,
    at: &'a [u32],
    part: impl Fn(&'a [u32]) -> Layout<'a>,
) {
    for lo in (0..at.len()).step_by(TEXT_BLOCK) {
        tick_block();
        let hi = (lo + TEXT_BLOCK).min(at.len());
        filled(block, hi - lo, h.missing_text());
        if repeated {
            kernel::repeat(sources[0], part(&at[lo..hi]), block, 1);
        } else {
            kernel::values(sources, part(&at[lo..hi]), block, 1);
        }
        h.write_texts(new, lo, block);
    }
}

/// `block` of `len` texts, each `fill`, which a kernel then writes.
fn filled<T: Copy>(block: &mut Vec<T>, len: usize, fill: T) {
    block.clear();
    block.resize(len, fill);
}

#[cfg(test)]
mod tests {
    //! [`Unpivoted::materialize()`] over the host of plain vectors.

    use super::*;
    use crate::diagnostic::rules_dropped::RulesDropped;
    use crate::metadata::TableMetadata;
    use crate::table::gather::tests::{Col, Plain};
    use crate::table::reshape::unpivot::{
        Recode, RowOrder, UniqueNotKept, UnpivotTypes, UnpivotedColumn, Values,
    };

    const WORDS: [&str; 7] = ["a", "b", "c", "d", "e", "f", "g"];

    /// A table of `n` rows: `id` and `site`, repeated; `a` and `b`, doubles;
    /// `s` and `t`, texts; `f` and `g`, the codes of factors of 3 and 2
    /// levels, `NA` every seventh row of `f`; `p` and `q`, 64-bit integers.
    fn table(n: usize) -> Vec<Col> {
        let na = crate::abi::NA_INTEGER;
        vec![
            Col::Integers((0..n).map(|i| i as i32).collect()),
            Col::Texts((0..n).map(|i| WORDS[i % 7]).collect()),
            Col::Doubles((0..n).map(|i| i as f64 + 0.5).collect()),
            Col::Doubles((0..n).map(|i| -(i as f64)).collect()),
            Col::Texts((0..n).map(|i| WORDS[(i * 3) % 7]).collect()),
            Col::Texts((0..n).map(|i| WORDS[(i * 5) % 7]).collect()),
            Col::Integers(
                (0..n)
                    .map(|i| if i % 7 == 0 { na } else { (i % 3) as i32 + 1 })
                    .collect(),
            ),
            Col::Integers((0..n).map(|i| (i % 2) as i32 + 1).collect()),
            Col::Integers64((0..n).map(|i| (i as i64) << 33).collect()),
            Col::Integers64((0..n).map(|i| -(i as i64)).collect()),
        ]
    }

    fn column(name: &str, source: Source) -> UnpivotedColumn {
        UnpivotedColumn {
            name: name.into(),
            source,
        }
    }

    fn values(columns: &[usize], recode: Option<Recode>) -> Source {
        Source::Values(Values {
            columns: columns.to_vec(),
            recode,
        })
    }

    /// The unpivot of [`table()`] of `n` rows into the value columns `v`
    /// (`a`, `b`), `w` (`s`, `t`), and `c` (`f`, `g`, whose levels combine),
    /// in the order `order`, of the rows `kept`.
    fn unpivoted(n: usize, order: RowOrder, kept: Option<Vec<u32>>) -> Unpivoted {
        let rows = kept.as_ref().map_or(n * 2, Vec::len);
        Unpivoted {
            x_rows: n,
            k: 2,
            rows,
            row_order: order,
            kept,
            columns: vec![
                column("id", Source::Repeated(0)),
                column("site", Source::Repeated(1)),
                column("name", Source::Names),
                column("v", values(&[2, 3], None)),
                column("w", values(&[4, 5], None)),
                column(
                    "c",
                    values(
                        &[6, 7],
                        Some(Recode {
                            levels: ["x", "y", "z", "q"].map(String::from).to_vec(),
                            maps: vec![vec![1, 2, 3], vec![4, 2]],
                        }),
                    ),
                ),
                column("seen", Source::Repeated(8)),
                column("at", values(&[8, 9], None)),
            ],
            levels: vec!["a".into(), "b".into()],
            meta: TableMetadata::empty(8),
            rules: RulesDropped {
                function: "R8::unpivot".into(),
                rules: Vec::new(),
            },
            unique: UniqueNotKept {
                function: "R8::unpivot".into(),
                columns: Vec::new(),
            },
            types: UnpivotTypes {
                function: "R8::unpivot".into(),
                changes: Vec::new(),
            },
            memory: None,
        }
    }

    /// The columns of `u` over `x`, by the definition: the cell of each row
    /// of the result from its place `(i, j)`.
    fn expected(x: &[Col], u: &Unpivoted) -> Vec<Col> {
        let layout = u.layout();
        let places: Vec<(usize, usize)> = (0..layout.len()).map(|r| layout.place(r)).collect();
        u.columns
            .iter()
            .map(|c| {
                let src = |j: usize| match &c.source {
                    Source::Repeated(s) => &x[*s],
                    Source::Values(v) => &x[v.columns[j]],
                    Source::Names => unreachable!(),
                };
                match &c.source {
                    Source::Names => {
                        Col::Integers(places.iter().map(|&(_, j)| j as i32 + 1).collect())
                    }
                    Source::Values(Values {
                        recode: Some(r), ..
                    }) => Col::Integers(
                        places
                            .iter()
                            .map(|&(i, j)| match src(j) {
                                Col::Integers(v) => kernel::recode(&r.maps[j], v[i]),
                                other => panic!("{other:?}"),
                            })
                            .collect(),
                    ),
                    _ => match src(0) {
                        Col::Doubles(_) => Col::Doubles(
                            places
                                .iter()
                                .map(|&(i, j)| match src(j) {
                                    Col::Doubles(v) => v[i],
                                    other => panic!("{other:?}"),
                                })
                                .collect(),
                        ),
                        Col::Integers(_) => Col::Integers(
                            places
                                .iter()
                                .map(|&(i, j)| match src(j) {
                                    Col::Integers(v) => v[i],
                                    other => panic!("{other:?}"),
                                })
                                .collect(),
                        ),
                        Col::Integers64(_) => Col::Integers64(
                            places
                                .iter()
                                .map(|&(i, j)| match src(j) {
                                    Col::Integers64(v) => v[i],
                                    other => panic!("{other:?}"),
                                })
                                .collect(),
                        ),
                        _ => Col::Texts(
                            places
                                .iter()
                                .map(|&(i, j)| match src(j) {
                                    Col::Texts(v) => v[i],
                                    other => panic!("{other:?}"),
                                })
                                .collect(),
                        ),
                    },
                }
            })
            .collect()
    }

    /// Every third row of the long form of `n` rows, and the last.
    fn some_rows(n: usize) -> Vec<u32> {
        (0..n as u32 * 2)
            .filter(|&r| r % 3 == 0 || r == n as u32 * 2 - 1)
            .collect()
    }

    /// The columns of each order and layout, of `n` rows, on `threads`
    /// threads, against the definition, the texts written by the host and
    /// through their arrays; each column finished once, with its first
    /// source, each block of texts at most 16,384 texts, and none where the
    /// host gives the arrays.
    fn check(n: usize, threads: usize) {
        check_texts(n, threads, false);
        check_texts(n, threads, true);
    }

    fn check_texts(n: usize, threads: usize, held: bool) {
        let x = table(n);
        let refs: Vec<&Col> = x.iter().collect();
        for order in [RowOrder::RowMajor, RowOrder::ColumnMajor] {
            for kept in [None, Some(some_rows(n))] {
                let u = unpivoted(n, order, kept.clone());
                let mut host = Plain::default();
                host.texts_held = held;
                let got = u.materialize(&refs, &mut host, threads).unwrap();
                assert_eq!(got, expected(&x, &u), "{order:?}, kept {}", kept.is_some());
                assert_eq!(
                    host.finished_unpivoted,
                    vec![
                        (0, true),
                        (1, true),
                        (2, false),
                        (3, true),
                        (4, true),
                        (5, true),
                        (6, true),
                        (7, true)
                    ]
                );
                assert!(
                    host.blocks
                        .borrow()
                        .iter()
                        .all(|&(_, len)| len <= FILL_BLOCK)
                );
                assert!(!held || host.blocks.borrow().is_empty());
                let scatters = *host.scattered.borrow();
                let expected = match (order, &kept) {
                    (RowOrder::RowMajor, None) if !held => n.div_ceil(TEXT_BLOCK) * 2,
                    _ => 0,
                };
                assert_eq!(scatters, expected);
            }
        }
    }

    #[test]
    fn each_layout_writes_the_long_form() {
        for n in [0, 1, 7, 1024, 2500] {
            check(n, 1);
            check(n, 4);
        }
    }

    #[test]
    fn the_numbers_beside_the_texts_write_the_long_form() {
        // 4 columns of numbers of 280,002 rows: 1,120,008 cells, from which
        // the kernels run on other threads than the texts.
        check(140_001, 4);
    }

    #[test]
    fn a_row_of_more_stacked_columns_than_a_block() {
        let n = 3;
        let k = 1500;
        let x: Vec<Col> = (0..k)
            .map(|j| Col::Texts((0..n).map(|i| WORDS[(i + j) % 7]).collect()))
            .chain([Col::Integers(vec![7, 8, 9])])
            .collect();
        let refs: Vec<&Col> = x.iter().collect();
        for order in [RowOrder::RowMajor, RowOrder::ColumnMajor] {
            let mut u = unpivoted(n, order, None);
            u.k = k;
            u.rows = n * k;
            u.columns = vec![
                column("id", Source::Repeated(k)),
                column("name", Source::Names),
                column("value", values(&(0..k).collect::<Vec<_>>(), None)),
            ];
            let got = u.materialize(&refs, &mut Plain::default(), 2).unwrap();
            assert_eq!(got, expected(&x, &u), "{order:?}");
        }
    }

    #[test]
    #[should_panic(expected = "which the host holds in no array")]
    fn an_unheld_source_panics() {
        let mut x = table(4);
        x[0] = Col::Unheld(vec![0, 1, 2, 3]);
        let refs: Vec<&Col> = x.iter().collect();
        unpivoted(4, RowOrder::RowMajor, None)
            .materialize(&refs, &mut Plain::default(), 1)
            .unwrap();
    }

    #[test]
    #[should_panic(
        expected = "the stacked columns of the value column `v` are stored as Doubles and Integers"
    )]
    fn stacked_columns_of_two_storages_panic() {
        let x = table(4);
        let refs: Vec<&Col> = x.iter().collect();
        let mut u = unpivoted(4, RowOrder::RowMajor, None);
        u.columns[3] = column("v", values(&[2, 0], None));
        u.materialize(&refs, &mut Plain::default(), 1).unwrap();
    }

    #[test]
    #[should_panic(expected = "the recoded value column `c` is stored as Some(Doubles)")]
    fn a_recode_of_doubles_panics() {
        let x = table(4);
        let refs: Vec<&Col> = x.iter().collect();
        let mut u = unpivoted(4, RowOrder::RowMajor, None);
        if let Source::Values(v) = &mut u.columns[5].source {
            v.columns = vec![2, 3];
        }
        u.materialize(&refs, &mut Plain::default(), 1).unwrap();
    }

    #[test]
    #[should_panic(expected = "holds one cell for each row of `x`")]
    fn a_source_of_other_rows_panics() {
        let mut x = table(4);
        x[2] = Col::Doubles(vec![0.0; 3]);
        let refs: Vec<&Col> = x.iter().collect();
        unpivoted(4, RowOrder::RowMajor, None)
            .materialize(&refs, &mut Plain::default(), 1)
            .unwrap();
    }
}
