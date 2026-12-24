//! Times three layouts of a column of texts (`layouts.rs`) under the core's
//! table operations: a filter, a sort, a join, a summary, the content hash,
//! and the write of a `.r8d` file, beside the encoding from plain texts, the
//! gather of the rows, a bind, and a compaction.
//!
//! `r8-bench-text-layouts <rows> <runs> <ms> [case ...]` runs the cases given
//! by position from 0, all by default, and prints one line a measurement:
//! the case, the operation, the layout, who does the work (`core`, a function
//! of `rtemis-r8`, or `kernel`, one of this program), the threads, the least
//! and the median milliseconds of up to `runs` runs that take `ms`
//! milliseconds together, at least three, and, for an operation whose result
//! is a column of texts, the bytes that the result alone holds and the bytes
//! that it keeps alive in buffers or a pool. The time of a run ends before its
//! result is freed. Every layout and every route gives one result for each
//! operation: a difference ends the program with an error. The cases 7 to 12
//! are those of `second.rs`, the case 13 is that of `unpivot.rs`, and the case 14
//! that of `slice.rs`.

mod layouts;
mod second;
mod slice;
mod table;
mod unpivot;

use std::collections::{HashMap, HashSet};
use std::hash::{DefaultHasher, Hash, Hasher};
use std::time::Instant;

use layouts::{Codes, Layout, Offsets, Shared, Views};
use rtemis_r8::rules::calc::Data;
use serde_json::json;
use table::{Core, Key};

const THREADS: [usize; 2] = [1, 4];

/// A fixed sequence of numbers (xorshift).
struct Random(u64);

impl Random {
    fn next(&mut self) -> u64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        self.0
    }
    fn below(&mut self, n: usize) -> usize {
        (((self.next() >> 32) * n as u64) >> 32) as usize
    }
    fn shuffle<T>(&mut self, x: &mut [T]) {
        (1..x.len())
            .rev()
            .for_each(|i| x.swap(i, self.below(i + 1)));
    }
}

/// The lengths of a case's texts.
#[derive(Clone, Copy)]
enum Length {
    /// 8 bytes, inside a view.
    Short,
    /// 32 bytes, outside it.
    Long,
    /// Half of 4 to 12 bytes, half of 13 to 60.
    Mixed,
}

/// The two tables of a case, their texts plain.
struct Case {
    name: String,
    x: Offsets,
    v: Vec<f64>,
    /// Each text once: three quarters of the texts of `x`, and as many as the
    /// last quarter that `x` lacks.
    y: Offsets,
    w: Vec<f64>,
}

impl Case {
    fn new(length: Length, distinct: usize, rows: usize, missing: bool, skewed: bool) -> Case {
        let mut r = Random(0x9e37_79b9_7f4a_7c15);
        let mut seen = HashSet::new();
        let mut texts: Vec<String> = Vec::new();
        while texts.len() < distinct + distinct / 4 {
            let n = match length {
                Length::Short => 8,
                Length::Long => 32,
                Length::Mixed if r.below(2) == 0 => 4 + r.below(9),
                Length::Mixed => 13 + r.below(48),
            };
            let t: String = (0..n)
                .map(|_| char::from(b'a' + r.below(26) as u8))
                .collect();
            if seen.insert(t.clone()) {
                texts.push(t);
            }
        }
        // Each text of `x` once in a random order where all are distinct. In
        // a skewed case, the text k has a share of the cells near 1 / k.
        let ln = (distinct as f64).ln();
        let mut at: Vec<usize> = (0..rows)
            .map(|i| match (distinct == rows, skewed) {
                (true, _) => i,
                (_, false) => r.below(distinct),
                (_, true) => {
                    let u = r.below(1 << 30) as f64 / (1u64 << 30) as f64;
                    ((u * ln).exp() as usize).min(distinct) - 1
                }
            })
            .collect();
        r.shuffle(&mut at);
        let cells: Vec<Option<&str>> = at
            .iter()
            .map(|&k| (!missing || r.below(20) > 0).then_some(texts[k].as_str()))
            .collect();
        let mut of_y: Vec<&str> = texts[distinct / 4..].iter().map(String::as_str).collect();
        r.shuffle(&mut of_y);
        let mut doubles = |n: usize| (0..n).map(|_| r.below(1 << 20) as f64 / 1024.0).collect();
        Case {
            name: format!(
                "{}, {}{}",
                match length {
                    Length::Short => "short",
                    Length::Long => "long",
                    Length::Mixed => "mixed",
                },
                if distinct == rows {
                    "all distinct"
                } else {
                    "few distinct"
                },
                if missing { "" } else { ", none missing" },
            ),
            v: doubles(rows),
            w: doubles(of_y.len()),
            x: Offsets::of(cells.into_iter()),
            y: Offsets::of(of_y.into_iter().map(Some)),
        }
    }
}

/// A result, as one number that equal results share.
trait Digest {
    fn digest(&self, h: &mut DefaultHasher);
}
impl Digest for Vec<u32> {
    fn digest(&self, h: &mut DefaultHasher) {
        self.hash(h);
    }
}
impl Digest for Vec<u8> {
    fn digest(&self, h: &mut DefaultHasher) {
        self.hash(h);
    }
}
impl Digest for Vec<f64> {
    fn digest(&self, h: &mut DefaultHasher) {
        self.iter().for_each(|x| x.to_bits().hash(h));
    }
}
impl Digest for u64 {
    fn digest(&self, h: &mut DefaultHasher) {
        self.hash(h);
    }
}
impl Digest for String {
    fn digest(&self, h: &mut DefaultHasher) {
        self.hash(h);
    }
}
impl Digest for Vec<Data> {
    fn digest(&self, h: &mut DefaultHasher) {
        for d in self {
            match d {
                Data::Double(x) => x.digest(h),
                Data::Integer(x) => x.hash(h),
                _ => panic!("a summary gives numbers"),
            }
        }
    }
}
impl<A: Digest, B: Digest> Digest for (A, B) {
    fn digest(&self, h: &mut DefaultHasher) {
        self.0.digest(h);
        self.1.digest(h);
    }
}
/// The cells of a column in any layout.
struct Texts<L>(L);
impl<L: Layout> Digest for Texts<L> {
    fn digest(&self, h: &mut DefaultHasher) {
        (0..self.0.len()).for_each(|i| self.0.get(i).hash(h));
    }
}

/// The report of one case.
struct Report<'c> {
    case: &'c str,
    runs: usize,
    ms: f64,
    /// The digest of each operation's result.
    results: HashMap<String, u64>,
}

impl Report<'_> {
    /// Times `f`, checks its result against that of the same operation in the
    /// other layouts and routes, and gives it.
    fn time<T: Digest>(
        &mut self,
        (op, layout, by, threads): (&str, &str, &str, usize),
        bytes: impl Fn(&T) -> Option<(usize, usize)>,
        f: impl Fn() -> T,
    ) -> T {
        let (mut ms, mut last) = (Vec::new(), None);
        while ms.len() < 3 || (ms.len() < self.runs && ms.iter().sum::<f64>() < self.ms) {
            drop(last.take());
            let start = Instant::now();
            let out = std::hint::black_box(f());
            ms.push(start.elapsed().as_secs_f64() * 1e3);
            last = Some(out);
        }
        ms.sort_by(f64::total_cmp);
        let out = last.expect("a run");
        let mut h = DefaultHasher::new();
        out.digest(&mut h);
        let digest = h.finish();
        let first = *self.results.entry(op.to_string()).or_insert(digest);
        assert_eq!(
            first, digest,
            "{}: `{op}` differs in {layout} by {by}",
            self.case
        );
        let (own, kept) = match bytes(&out) {
            Some((own, kept)) => (own.to_string(), kept.to_string()),
            None => Default::default(),
        };
        let (least, median) = (ms[0], ms[ms.len() / 2]);
        println!(
            "{}\t{op}\t{layout}\t{by}\t{threads}\t{least:.4}\t{median:.4}\t{own}\t{kept}",
            self.case
        );
        out
    }

    /// [`Report::time`] of an operation that gives a column of texts.
    fn column<L: Layout>(&mut self, op: &str, by: &str, threads: usize, f: impl Fn() -> L) -> L {
        let at = (op, L::NAME, by, threads);
        self.time(at, |c: &Texts<L>| Some(c.0.bytes()), || Texts(f()))
            .0
    }
}

/// The first ten texts of `x`.
fn ten<L: Layout>(x: &L) -> Vec<&str> {
    (0..x.len()).filter_map(|i| x.get(i)).take(10).collect()
}

/// The rows of a case's operations: half the rows in order, by the doubles,
/// the rows of a sort, those of a join, and ten, which every layout gathers.
struct Rows {
    half: Vec<u32>,
    sorted: Vec<u32>,
    joined: Vec<u32>,
    few: Vec<u32>,
}

/// The operations of `x` and `y` in the layout `L` by the core's functions
/// over its texts, and the work of the layout itself.
fn layout<L: Layout>(core: &Core, c: &Case, r: &mut Report<'_>) {
    let (v, w) = (&c.v[..], &c.w[..]);
    let x = r.column::<L>("encode", "kernel", 1, || L::encode(&c.x));
    let y = L::encode(&c.y);
    let ten = ten(&x);
    let (equal, among) = (
        core.condition(json!({"===": [{"val": ["k"]}, ten[0]]})),
        core.condition(json!({"in": [{"val": ["k"]}, ten]})),
    );
    let at = |op, threads| (op, L::NAME, "core", threads);
    let none = |_: &_| None;
    let rows = Rows {
        half: (0..x.len() as u32)
            .filter(|&i| v[i as usize] < 512.0)
            .collect(),
        sorted: core.sort(Key::Texts(&x), v, 4),
        joined: core.join((Key::Texts(&x), v), (Key::Texts(&y), w), 4).0,
        few: (0..10).map(|i| (i * x.len() / 10) as u32).collect(),
    };
    r.time(at("filter, equal", 1), none, || core.choose(&x, v, &equal));
    r.time(at("filter, in ten", 1), none, || core.choose(&x, v, &among));
    for t in THREADS {
        r.time(at("sort", t), none, || core.sort(Key::Texts(&x), v, t));
        join(core, &x, &y, c, r, t);
        r.time(
            at("summary", t),
            |_| None,
            || core.summarize(Key::Texts(&x), v, t),
        );
        for (op, rows) in [
            ("gather, filter", &rows.half),
            ("gather, sort", &rows.sorted),
            ("gather, join", &rows.joined),
        ] {
            r.column(op, L::GATHER, t, || x.gather(rows, t));
        }
    }
    r.time(at("hash", 1), |_| None, || core.hash(&x, v, 1));
    r.time(at("file", 1), |_| None, || core.file(&x, v));
    let few = r.column("gather, 10 rows", L::GATHER, 1, || x.gather(&rows.few, 1));
    r.column("compact, 10 rows", "kernel", 1, || few.compact());
    let kept = x.gather(&rows.half, 4);
    r.column("compact, half", "kernel", 1, || kept.compact());
    r.column("bind", "kernel", 1, || x.bind(&y));
    // The route of the ranks: the texts are ranked once, and the core's
    // operations read integers.
    let ranks = |x: &L| x.ranks();
    for t in THREADS {
        let at = |op| (op, L::NAME, "kernel, ranks", t);
        r.time(at("sort"), none, || {
            core.sort::<L>(Key::Integers(&ranks(&x)), v, t)
        });
        r.time(
            at("summary"),
            |_| None,
            || core.summarize::<L>(Key::Integers(&ranks(&x)), v, t),
        );
    }
}

/// The join by the core over the texts of `x` and `y`.
fn join<L: Layout>(core: &Core, x: &L, y: &L, c: &Case, r: &mut Report<'_>, t: usize) {
    let (v, w) = (&c.v[..], &c.w[..]);
    r.time(
        ("join", L::NAME, "core", t),
        |_| None,
        || core.join((Key::Texts(x), v), (Key::Texts(y), w), t),
    );
}

/// The routes that codes alone have: the condition over the pool's texts, the
/// join by codes after a match of the two pools, and the join and the bind of
/// two columns of one pool.
fn codes(core: &Core, c: &Case, r: &mut Report<'_>) {
    let (v, w) = (&c.v[..], &c.w[..]);
    let (x, y) = (<Codes>::encode(&c.x), <Codes>::encode(&c.y));
    let ten = ten(&x);
    let at = |op, layout, t| (op, layout, "kernel, codes", t);
    r.time(
        at("filter, in ten", <Codes>::NAME, 1),
        |_| None,
        || x.rows_where(|t| ten.contains(&t)),
    );
    r.time(
        at("filter, equal", <Codes>::NAME, 1),
        |_| None,
        || x.rows_where(|t| t == ten[0]),
    );
    let mut together = <Codes>::encode_together(&[&c.x, &c.y]).into_iter();
    let mut next = || together.next().expect("two columns");
    let (sx, sy) = (next(), next());
    let by_codes = |x: &Codes, y: &Codes, t| {
        let of_y = x.match_pools(y);
        let y = (Key::Integers(&of_y[..]), w);
        core.join::<Codes>((Key::Integers(x.codes()), v), y, t)
    };
    for t in THREADS {
        r.time(
            at("join", <Codes>::NAME, t),
            |_| None,
            || by_codes(&x, &y, t),
        );
        r.time(
            at("join", Shared::NAME, t),
            |_| None,
            || by_codes(&sx, &sy, t),
        );
    }
    let (sx, sy) = (Shared(sx), Shared(sy));
    THREADS.iter().for_each(|&t| join(core, &sx, &sy, c, r, t));
    r.column("bind", "kernel", 1, || sx.bind(&sy));
}

fn main() {
    let args: Vec<usize> = std::env::args()
        .skip(1)
        .map(|a| a.parse().expect("a number"))
        .collect();
    let (&[rows, runs, ms], only) = args.split_first_chunk::<3>().expect("three numbers");
    let core = Core::new();
    println!("case\toperation\tlayout\tby\tthreads\tleast_ms\tmedian_ms\town_bytes\tkept_bytes");
    let few = (rows / 100).max(4);
    let cases = [
        (Length::Short, few, true),
        (Length::Short, rows, true),
        (Length::Long, few, true),
        (Length::Long, rows, true),
        (Length::Mixed, few, true),
        (Length::Mixed, rows, true),
        (Length::Mixed, few, false),
    ];
    for (k, (length, distinct, missing)) in cases.into_iter().enumerate() {
        if !only.is_empty() && !only.contains(&k) {
            continue;
        }
        let c = Case::new(length, distinct, rows, missing, false);
        let mut r = Report {
            case: &c.name,
            runs,
            ms: ms as f64,
            results: HashMap::new(),
        };
        layout::<Offsets>(&core, &c, &mut r);
        layout::<Views>(&core, &c, &mut r);
        layout::<Codes>(&core, &c, &mut r);
        codes(&core, &c, &mut r);
    }
    second::run(&core, rows, runs, ms as f64, only);
    if only.is_empty() || only.contains(&13) {
        unpivot::run(rows, runs, ms as f64);
    }
    if only.is_empty() || only.contains(&14) {
        slice::run(rows, runs);
    }
}
