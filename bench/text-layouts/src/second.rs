//! The second set of cases: numbers of distinct texts between those of the
//! first, a skewed case, plain texts under codes made for one call
//! ([`crate::layouts::Temporary`]), a pool that may repeat texts, a read of
//! every text after a gather in random order, and a chain of operations with
//! its peak of allocated memory.
//!
//! The cases, by position: 7 to 10, 1%, 10%, 30%, and 100% of the rows
//! distinct; 11, a skewed case of 10%; 12, the chain.

use std::alloc::{GlobalAlloc, Layout as Block, System};
use std::collections::HashMap;
use std::hash::DefaultHasher;
use std::sync::atomic::{AtomicBool, AtomicIsize, Ordering::Relaxed};

use rtemis_r8::rules::calc::Data;

use crate::layouts::{APPENDED, Codes, Layout, Offsets, SWITCH, Views};
use crate::table::{Core, Key};
use crate::{Case, Digest, Length, Random, Report, THREADS};

/// The system's allocator, which counts the bytes in use and their peak while
/// [`COUNTING`] is set; no timed run sets it.
struct Counted;

static COUNTING: AtomicBool = AtomicBool::new(false);
static LIVE: AtomicIsize = AtomicIsize::new(0);
static PEAK: AtomicIsize = AtomicIsize::new(0);

#[global_allocator]
static ALLOCATOR: Counted = Counted;

fn count(by: isize) {
    if COUNTING.load(Relaxed) {
        PEAK.fetch_max(LIVE.fetch_add(by, Relaxed) + by, Relaxed);
    }
}

// SAFETY: every call goes to the system's allocator with its own arguments.
unsafe impl GlobalAlloc for Counted {
    unsafe fn alloc(&self, l: Block) -> *mut u8 {
        count(l.size() as isize);
        unsafe { System.alloc(l) }
    }
    unsafe fn alloc_zeroed(&self, l: Block) -> *mut u8 {
        count(l.size() as isize);
        unsafe { System.alloc_zeroed(l) }
    }
    unsafe fn dealloc(&self, p: *mut u8, l: Block) {
        count(-(l.size() as isize));
        unsafe { System.dealloc(p, l) }
    }
    /// Counts the new block beside the old one, both of which a copy holds.
    unsafe fn realloc(&self, p: *mut u8, l: Block, size: usize) -> *mut u8 {
        count(size as isize);
        let new = unsafe { System.realloc(p, l, size) };
        count(-(l.size() as isize));
        new
    }
}

/// The most bytes that `f` holds at once, beside those held before it.
fn peak<T>(f: impl Fn() -> T) -> isize {
    LIVE.store(0, Relaxed);
    PEAK.store(0, Relaxed);
    COUNTING.store(true, Relaxed);
    let out = f();
    COUNTING.store(false, Relaxed);
    drop(out);
    PEAK.load(Relaxed)
}

/// No bytes of a result that is no column of texts.
fn none<T>(_: &T) -> Option<(usize, usize)> {
    None
}

/// The operations of `x` and `y` in the layout `L`: by the core over the
/// texts, by the codes that the layout stores or that a call makes, and by the
/// ranks of every text.
fn layout<L: Layout>(core: &Core, c: &Case, r: &mut Report<'_>, by: &str) {
    let (v, w) = (&c.v[..], &c.w[..]);
    let x = r.column::<L>("encode", "kernel", 1, || L::encode(&c.x));
    let y = r.column::<L>("encode y", "kernel", 1, || L::encode(&c.y));
    let half: Vec<u32> = (0..x.len() as u32)
        .filter(|&i| v[i as usize] < 512.0)
        .collect();
    let mut any: Vec<u32> = (0..x.len() as u32).collect();
    Random(0x2545_f491_4f6c_dd1d).shuffle(&mut any);
    let sorted = core.sort(Key::Texts(&x), v, 4);
    let joined = core.join((Key::Texts(&x), v), (Key::Texts(&y), w), 4).0;

    let at = |op| (op, L::NAME, "core", 1);
    r.time(at("sort"), none, || core.sort(Key::Texts(&x), v, 1));
    r.time(at("summary"), none, || core.summarize(Key::Texts(&x), v, 1));
    crate::join(core, &x, &y, c, r, 1);
    r.time(at("file"), none, || core.file(&x, v));
    for t in THREADS {
        for (op, rows) in [
            ("gather, filter", &half),
            ("gather, sort", &sorted),
            ("gather, join", &joined),
            ("gather, random", &any),
        ] {
            r.column(op, L::GATHER, t, || x.gather(rows, t));
        }
        let at = |op| (op, L::NAME, by, t);
        r.time(at("sort"), none, || {
            core.sort::<L>(Key::Integers(&x.ranks_by_codes()), v, t)
        });
        r.time(at("summary"), none, || {
            core.summarize::<L>(Key::Integers(&x.ranks_by_codes()), v, t)
        });
        r.time(at("join"), none, || {
            let (kx, ky) = x.join_codes(&y);
            core.join::<L>((Key::Integers(&kx), v), (Key::Integers(&ky), w), t)
        });
    }
    let at = |op| (op, L::NAME, "kernel, ranks", 1);
    r.time(at("sort"), none, || {
        core.sort::<L>(Key::Integers(&x.ranks()), v, 1)
    });
    r.time(at("summary"), none, || {
        core.summarize::<L>(Key::Integers(&x.ranks()), v, 1)
    });
    r.column("bind", "kernel", 1, || x.bind(&y));
    let moved = x.gather(&any, 4);
    r.time(("read, random", L::NAME, "kernel", 1), none, || {
        let sum = |t: &str| t.bytes().map(u64::from).sum::<u64>();
        (0..moved.len())
            .filter_map(|i| moved.get(i))
            .map(sum)
            .sum::<u64>()
    });
}

/// A table of plain texts: a nearly unique identifier, a repeated category,
/// and a double.
struct Plain {
    id: Offsets,
    group: Offsets,
    v: Vec<f64>,
}

/// The tables of the chain: `x`, `y` of each identifier once, and a second
/// batch in the columns of the join's result, a quarter of the rows of `x`.
struct Tables {
    x: Plain,
    y: Offsets,
    w: Vec<f64>,
    batch: Plain,
}

impl Tables {
    /// Of the identifiers of a case of all distinct texts, with 2% of the
    /// rows of `x` repeating another row's, and of 100 categories.
    fn new(rows: usize) -> Tables {
        let ids = Case::new(Length::Mixed, rows, rows, true, false);
        let groups = Case::new(Length::Mixed, 100, rows, true, false);
        let mut r = Random(0x9e37_79b9_7f4a_7c15);
        let mut id: Vec<Option<&str>> = (0..rows).map(|i| ids.x.get(i)).collect();
        for _ in 0..rows / 50 {
            let (from, to) = (r.below(rows), r.below(rows));
            id[to] = id[from];
        }
        let n = rows / 4;
        Tables {
            x: Plain {
                id: Offsets::of(id.into_iter()),
                group: Offsets::of((0..rows).map(|i| groups.x.get(i))),
                v: ids.v,
            },
            batch: Plain {
                id: Offsets::of((0..n).map(|i| ids.y.get(i))),
                group: Offsets::of((0..n).map(|i| groups.x.get(rows - 1 - i))),
                v: ids.w[..n].to_vec(),
            },
            y: ids.y,
            w: ids.w,
        }
    }
}

/// The result of the chain: the summary, and the texts, the doubles, and the
/// files of the bound table.
type Chained<I, G> = ((Vec<u32>, Vec<Data>), (I, G), Vec<f64>, [Vec<u8>; 2]);

struct Result<I, G>(Chained<I, G>);

impl<I: Layout, G: Layout> Digest for Result<I, G> {
    fn digest(&self, h: &mut DefaultHasher) {
        let (summary, (id, group), v, files) = &self.0;
        summary.digest(h);
        (0..id.len()).for_each(|i| std::hash::Hash::hash(&(id.get(i), group.get(i)), h));
        v.digest(h);
        files.iter().for_each(|f| f.digest(h));
    }
}

/// The chain over identifiers in the layout `I` and categories in `G`: the
/// texts stored, `x` filtered to the rows of half its doubles, joined with `y`
/// on the identifier, summarized by the category, bound to the second batch,
/// and written, the identifiers and the categories each beside the doubles in
/// a file of their own. A result with less than half as many cells as its pool
/// has texts is compacted once, after the join.
fn chain<I: Layout, G: Layout>(core: &Core, d: &Tables, t: usize) -> Chained<I, G> {
    let pick = |x: &[f64], at: &[u32]| at.iter().map(|&i| x[i as usize]).collect::<Vec<f64>>();
    let (mut id, mut group) = (I::encode(&d.x.id), G::encode(&d.x.group));
    let y = I::encode(&d.y);
    let half: Vec<u32> = (0..id.len() as u32)
        .filter(|&i| d.x.v[i as usize] < 512.0)
        .collect();
    id = id.gather(&half, t);
    group = group.gather(&half, t);
    let mut v = pick(&d.x.v, &half);
    let (x_rows, y_rows) = {
        let (kx, ky) = id.join_codes(&y);
        core.join::<I>((Key::Integers(&kx), &v), (Key::Integers(&ky), &d.w), t)
    };
    drop(y);
    id = id.gather(&x_rows, t).settle();
    group = group.gather(&x_rows, t).settle();
    v = pick(&v, &x_rows);
    v.iter_mut()
        .zip(&y_rows)
        .for_each(|(v, &j)| *v += d.w[j as usize]);
    let summary = core.summarize::<G>(Key::Integers(&group.ranks_by_codes()), &v, t);
    id = id.bind(&I::encode(&d.batch.id));
    group = group.bind(&G::encode(&d.batch.group));
    v.extend_from_slice(&d.batch.v);
    let files = [core.file(&id, &v), core.file(&group, &v)];
    (summary, (id, group), v, files)
}

/// Times the chain in two layouts, and prints the peak of a run of its own.
fn chained<I: Layout, G: Layout>(core: &Core, d: &Tables, r: &mut Report<'_>, name: &str) {
    for t in THREADS {
        r.time(("chain", name, "best routes", t), none, || {
            Result(chain::<I, G>(core, d, t))
        });
    }
    let bytes = peak(|| chain::<I, G>(core, d, 1));
    println!(
        "{}\tchain, peak\t{name}\tbest routes\t1\t\t\t{bytes}\t",
        r.case
    );
}

/// Runs the cases of `only`, or every one where it is empty.
pub fn run(core: &Core, rows: usize, runs: usize, ms: f64, only: &[usize]) {
    let asked = |k| only.is_empty() || only.contains(&k);
    let cases = [
        (100, false),
        (10, false),
        (3, false),
        (1, false),
        (10, true),
    ];
    for (k, (part, skewed)) in (7..).zip(cases) {
        if !asked(k) {
            continue;
        }
        let distinct = if part == 3 {
            rows / 10 * 3
        } else {
            rows / part
        };
        let mut c = Case::new(Length::Mixed, distinct, rows, true, skewed);
        c.name = format!(
            "mixed, {distinct} distinct{}",
            if skewed { ", skewed" } else { "" }
        );
        let mut r = Report {
            case: &c.name,
            runs,
            ms,
            results: HashMap::new(),
        };
        let temporary = "kernel, temporary codes";
        layout::<Offsets>(core, &c, &mut r, temporary);
        layout::<Views>(core, &c, &mut r, temporary);
        layout::<Codes>(core, &c, &mut r, "kernel, stored codes");
        layout::<Codes<APPENDED>>(core, &c, &mut r, temporary);
        type Switch = Codes<SWITCH>;
        r.column::<Switch>("encode", "kernel", 1, || Switch::encode(&c.x));
    }
    if asked(12) {
        let d = Tables::new(rows);
        let mut r = Report {
            case: "chain",
            runs,
            ms,
            results: HashMap::new(),
        };
        chained::<Offsets, Offsets>(core, &d, &mut r, "offsets");
        chained::<Offsets, Codes>(core, &d, &mut r, "offsets and codes");
        chained::<Codes, Codes>(core, &d, &mut r, "codes");
        chained::<Codes<SWITCH>, Codes<SWITCH>>(core, &d, &mut r, "codes, switch");
    }
}
