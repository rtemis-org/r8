//! Times the values of a struct that the core owns ([`OwnedValue`]), and counts
//! their memory and the stack that the deepest one needs.
//!
//! `r8-bench-owned-values run <runs> <count> ...` prints one line a measurement:
//! the number of values, the operation, and the least and the median nanoseconds
//! for each value over `runs` runs. The operations are those of one value
//! repeated over all: `construct`, `drop`, `read` of a field and of one within a
//! nested value, `change` of one field, `equal`, and `hash`; and `write` and
//! `read_file` of the `.r8d` file of a value that holds all of them in a list. A
//! run of fewer than 1,000 values repeats them. The line `bytes` gives the bytes
//! of memory of each value, its nested value and its vector included, and
//! `file_bytes` those of the file. `make_and_drop` makes and drops the values on
//! 1 thread, and on 4 that share them out and the type; its time is the elapsed
//! time for each value of all threads together.
//!
//! `r8-bench-owned-values stacks` prints the KB of stack, in steps of 16, within
//! which each operation on a value of 100 levels ends. Each attempt is a process
//! of its own, `r8-bench-owned-values stack <operation> <kb>`, since a stack that
//! overflows ends the process.

use std::alloc::{GlobalAlloc, Layout, System};
use std::fs::File;
use std::hint::black_box;
use std::io::BufReader;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicI64, Ordering::Relaxed};
use std::time::Instant;

use rtemis_r8::compiled::Snapshot;
use rtemis_r8::hash::SensitiveMode;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::r8d::Reader;
use rtemis_r8::rules::{DocumentSet, NoLookup};
use rtemis_r8::table::owned::{OwnedColumn, Settings};
use rtemis_r8::validate::Options;
use rtemis_r8::value::{Cell, OwnedList, OwnedValue, ValueType};
use serde_json::json;

/// The bytes allocated while `COUNTS` is set.
struct Counted;

static COUNTS: AtomicBool = AtomicBool::new(false);
static LIVE: AtomicI64 = AtomicI64::new(0);

fn count(bytes: i64) {
    if COUNTS.load(Relaxed) {
        LIVE.fetch_add(bytes, Relaxed);
    }
}

// SAFETY: every call passes to the system's allocator unchanged.
unsafe impl GlobalAlloc for Counted {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        count(layout.size() as i64);
        // SAFETY: the caller's contract is that of `System`.
        unsafe { System.alloc(layout) }
    }
    unsafe fn dealloc(&self, at: *mut u8, layout: Layout) {
        count(-(layout.size() as i64));
        // SAFETY: the caller's contract is that of `System`.
        unsafe { System.dealloc(at, layout) }
    }
}

#[global_allocator]
static ALLOCATOR: Counted = Counted;

/// The types: a model of six fields with a nested value and a rule, the holder
/// of a list of them, and a node that nests.
struct Types {
    docs: Snapshot,
    grid: ValueType,
    model: ValueType,
    held: ValueType,
    node: ValueType,
}

impl Types {
    fn new() -> Types {
        let named = |n: &str| json!({"kind": "named", "name": n});
        let option = |t: serde_json::Value| json!({"kind": "option", "inner": t});
        let vec = |t: serde_json::Value| json!({"kind": "vec", "element": t});
        let types = json!([
            {"kind": "struct", "name": "Grid", "version": 1, "fields": [
                {"name": "folds", "type": {"kind": "integer", "min": 1}},
                {"name": "seed", "type": {"kind": "integer"}},
            ]},
            {"kind": "struct", "name": "Model", "version": 1, "fields": [
                {"name": "trees", "type": {"kind": "integer", "min": 1}},
                {"name": "rate", "type": {"kind": "double", "min": 0}, "default": 0.1},
                {"name": "name", "type": {"kind": "character"}},
                {"name": "weights", "type": vec(json!({"kind": "double"}))},
                {"name": "note", "type": {"kind": "character", "allow_missing": true}},
                {"name": "grid", "type": named("b::Grid")},
            ], "rules": [
                {"id": "low", "invariant": {"<": [{"val": ["rate"]}, 1]},
                 "description": "`rate` is below 1"},
            ]},
            {"kind": "struct", "name": "Held", "version": 1, "fields": [
                {"name": "models", "type": vec(named("b::Model"))},
            ]},
            {"kind": "struct", "name": "Node", "version": 1, "fields": [
                {"name": "node", "type": option(named("b::Node"))},
            ]},
        ]);
        let text = json!({"$ir": 1, "namespace": "b", "types": types}).to_string();
        let set = DocumentSet::from_json(&[text], &NoLookup).expect("the declarations");
        let docs = Snapshot::new(Arc::new(set));
        let ty = |n: &str| {
            docs.value_type(&QualifiedName::parse(n).unwrap())
                .expect("a declared type")
        };
        let (grid, model) = (ty("b::Grid"), ty("b::Model"));
        let (held, node) = (ty("b::Held"), ty("b::Node"));
        Types {
            docs,
            grid,
            model,
            held,
            node,
        }
    }

    fn make(&self, ty: &ValueType, cells: Vec<Cell>) -> OwnedValue {
        let made = OwnedValue::construct(ty, 0, cells, &self.docs, Options::default());
        made.expect("a valid value").0
    }

    /// The model `i`, every part of it its own.
    fn model(&self, i: usize) -> OwnedValue {
        let grid = vec![Cell::integer(5), Cell::integer(i as i32)];
        let weights = OwnedColumn::Double(vec![0.5, 1.0, i as f64].into());
        let cells = vec![
            Cell::integer(100),
            Cell::Omitted,
            Cell::Text("gbm".into()),
            Cell::column(weights).expect("three weights"),
            Cell::Omitted,
            Cell::Value(self.make(&self.grid, grid)),
        ];
        self.make(&self.model, cells)
    }

    fn models(&self, n: usize) -> Vec<OwnedValue> {
        (0..n).map(|i| self.model(i)).collect()
    }

    fn holder(&self, x: &[OwnedValue]) -> OwnedValue {
        let items = x.iter().cloned().map(Cell::Value).collect();
        let list = OwnedList::new(items).expect("a list of models");
        self.make(&self.held, vec![Cell::List(Arc::new(list))])
    }

    /// A value of `levels` levels.
    fn deep(&self, levels: usize) -> OwnedValue {
        let leaf = self.make(&self.node, vec![Cell::Omitted]);
        (1..levels).fold(leaf, |x, _| self.make(&self.node, vec![Cell::Value(x)]))
    }
}

fn read_file(path: &Path, docs: &Snapshot) -> OwnedValue {
    let file = BufReader::new(File::open(path).expect("the file"));
    let mut reader = Reader::open(file).expect("a `.r8d` file");
    match Cell::from_file(&mut reader, docs).expect("a value").0 {
        Cell::Value(x) => x,
        _ => panic!("the file holds a value"),
    }
}

/// Prints the nanoseconds for each of `n` values that `f` takes, over `runs` runs
/// of `repeats` calls each. `f` gives the time of its call, without its setup.
fn time(what: &str, n: usize, runs: usize, repeats: usize, mut f: impl FnMut() -> u128) {
    let mut times: Vec<f64> = (0..runs)
        .map(|_| (0..repeats).map(|_| f()).sum::<u128>() as f64 / (n * repeats) as f64)
        .collect();
    times.sort_by(f64::total_cmp);
    println!("{n}\t{what}\t{:.1}\t{:.1}", times[0], times[runs / 2]);
}

/// The nanoseconds of `f`, whose result is freed after them.
fn elapsed<T>(f: impl FnOnce() -> T) -> u128 {
    let start = Instant::now();
    let made = black_box(f());
    let taken = start.elapsed().as_nanos();
    drop(made);
    taken
}

fn scratch(what: &str) -> PathBuf {
    std::env::temp_dir().join(format!("r8-owned-values-{}-{what}.r8d", std::process::id()))
}

fn run(types: &Types, n: usize, runs: usize) {
    let repeats = 1_000_usize.div_ceil(n);
    let settings = Settings::default();
    LIVE.store(0, Relaxed);
    COUNTS.store(true, Relaxed);
    let x = types.models(n);
    COUNTS.store(false, Relaxed);
    let bytes = LIVE.load(Relaxed) as f64 / n as f64;
    println!("{n}\tbytes\t{bytes:.1}\t{bytes:.1}");
    let y = types.models(n);

    time("construct", n, runs, repeats, || {
        elapsed(|| types.models(n))
    });
    time("drop", n, runs, repeats, || {
        let made = types.models(n);
        elapsed(|| drop(made))
    });
    for (what, path) in [("read", &["rate"][..]), ("read_nested", &["grid", "seed"])] {
        time(what, n, runs, repeats, || {
            elapsed(|| x.iter().filter(|x| black_box(x.at(path)).is_some()).count())
        });
    }
    time("change", n, runs, repeats, || {
        elapsed(|| {
            let change = |x: &OwnedValue| {
                let change = vec![(0, Cell::integer(200))];
                let made = x.with_fields(change, &types.docs, Options::default());
                made.expect("a valid change").0
            };
            x.iter().map(change).collect::<Vec<_>>()
        })
    });
    time("equal", n, runs, repeats, || {
        elapsed(|| assert!(x.iter().zip(&y).all(|(x, y)| x == y)))
    });
    let mode = SensitiveMode::Refuse;
    time("hash", n, runs, repeats, || {
        elapsed(|| {
            x.iter()
                .map(|x| x.content_hash(mode, &settings).unwrap().len())
                .sum::<usize>()
        })
    });

    let (held, path) = (types.holder(&x), scratch(&n.to_string()));
    // A file has a cost of its own, so few values are written fewer times.
    let repeats = repeats.min(20);
    time("write", n, runs, repeats, || {
        elapsed(|| held.write_file(&path, true).expect("a file"))
    });
    time("read_file", n, runs, repeats, || {
        elapsed(|| read_file(&path, &types.docs))
    });
    assert!(
        read_file(&path, &types.docs) == held,
        "the file's value differs"
    );
    let size = std::fs::metadata(&path).expect("the file").len() as f64 / n as f64;
    println!("{n}\tfile_bytes\t{size:.1}\t{size:.1}");
    std::fs::remove_file(&path).expect("the file");

    for threads in [1, 4].into_iter().filter(|t| n >= 1_000 * t || *t == 1) {
        time(
            &format!("make_and_drop_{threads}"),
            n,
            runs,
            repeats,
            || {
                elapsed(|| {
                    std::thread::scope(|s| {
                        for _ in 0..threads {
                            s.spawn(|| {
                                (0..n / threads).for_each(|i| drop(black_box(types.model(i))))
                            });
                        }
                    })
                })
            },
        );
    }
}

const OPERATIONS: [&str; 6] = ["construct", "equal", "hash", "write", "read_file", "drop"];

/// The operation `what` on a value of 100 levels, on a thread of `kb` KB.
fn stack(what: &str, kb: usize) {
    let types = Types::new();
    let (x, y) = (types.deep(100), types.deep(100));
    let below = types.deep(99);
    let path = scratch(what);
    if what == "read_file" {
        x.write_file(&path, true).expect("a file");
    }
    std::thread::scope(|s| {
        let work = || match what {
            "construct" => drop(types.make(&types.node, vec![Cell::Value(below.clone())])),
            "equal" => assert!(x == y),
            "hash" => drop(x.content_hash(SensitiveMode::Refuse, &Settings::default())),
            "write" => drop(x.write_file(&path, true).expect("a file")),
            "read_file" => drop(read_file(&path, &types.docs)),
            _ => {}
        };
        let thread = std::thread::Builder::new().stack_size(kb * 1024);
        thread.spawn_scoped(s, work).expect("a thread");
    });
    if what == "drop" {
        let thread = std::thread::Builder::new().stack_size(kb * 1024);
        let work = thread.spawn(move || drop(x)).expect("a thread");
        work.join().expect("the drop");
    }
    let _ = std::fs::remove_file(&path);
}

fn stacks() {
    let program = std::env::current_exe().expect("this program");
    for what in OPERATIONS {
        let ends = |kb: usize| {
            let mut attempt = Command::new(&program);
            attempt.args(["stack", what, &kb.to_string()]);
            let done = attempt.stdout(Stdio::null()).stderr(Stdio::null()).status();
            done.expect("an attempt").success()
        };
        // The bounds are in steps of 16 KB: `low` overflows, and `high` ends.
        let (mut low, mut high) = (0, 512);
        assert!(ends(high * 16), "{what} needs more than 8 MB");
        while high - low > 1 {
            let mid = (low + high) / 2;
            match ends(mid * 16) {
                true => high = mid,
                false => low = mid,
            }
        }
        println!("100 levels\t{what}\t{} KB", high * 16);
    }
}

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let number = |i: usize| args[i].parse::<usize>().expect("a number");
    match args.first().map(String::as_str) {
        Some("run") => {
            println!("values\toperation\tleast\tmedian");
            let types = Types::new();
            (2..args.len()).for_each(|i| run(&types, number(i), number(1)));
        }
        Some("stack") => stack(&args[1], number(2)),
        Some("stacks") => stacks(),
        _ => panic!("give `run <runs> <count> ...` or `stacks`"),
    }
}
