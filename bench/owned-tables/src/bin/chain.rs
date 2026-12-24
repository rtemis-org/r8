//! A chain of operations over the table that the core owns, with its peak of
//! allocated memory: `x`, `y`, and a second batch read from their `.r8d` files;
//! the rows of `x` where `v < 0.5`, joined with `y` on the identifier, summarized
//! by the category, bound to the batch, and written to a `.r8d` file.
//!
//! `chain <directory> <rounds> <threads>` reads what `bench/owned-chain.R` writes
//! and prints the threads, the median milliseconds, the peak in bytes, and the
//! hash of the bound table and of the summary, separated by tabs.

use std::alloc::{GlobalAlloc, Layout, System};
use std::hint::black_box;
use std::path::Path;
use std::sync::atomic::{AtomicBool, AtomicIsize, Ordering::Relaxed};
use std::time::Instant;

use rtemis_r8::hash::{HashOptions, content_hash};
use rtemis_r8::ir::Logic;
use rtemis_r8::memory::MemoryLimit;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::table::join::{How, Join, MustMatch, Relationship};
use rtemis_r8::table::owned::{OwnedTable, OwnedView, Settings, TypedTable};
use rtemis_r8::table::reshape::Aggregate;
use serde_json::json;

#[path = "../read.rs"]
mod read;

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
    unsafe fn alloc(&self, l: Layout) -> *mut u8 {
        count(l.size() as isize);
        unsafe { System.alloc(l) }
    }
    unsafe fn alloc_zeroed(&self, l: Layout) -> *mut u8 {
        count(l.size() as isize);
        unsafe { System.alloc_zeroed(l) }
    }
    unsafe fn dealloc(&self, p: *mut u8, l: Layout) {
        count(-(l.size() as isize));
        unsafe { System.dealloc(p, l) }
    }
    /// Counts the new block beside the old one, both of which a copy holds.
    unsafe fn realloc(&self, p: *mut u8, l: Layout, size: usize) -> *mut u8 {
        count(size as isize);
        let new = unsafe { System.realloc(p, l, size) };
        count(-(l.size() as isize));
        new
    }
}

/// The bound table, the summary, and the bytes of the file of the first.
fn chain(dir: &Path, threads: usize) -> (OwnedTable, OwnedTable, Vec<u8>) {
    let settings = Settings {
        threads,
        ..Settings::default()
    };
    let [x, y, batch] = ["x", "y", "batch"].map(|f| read::table(&dir.join(format!("{f}.r8d"))));
    let docs = &x.docs;
    let typed = |t| TypedTable::new(t, docs, &RSyntax).expect("a raven");
    let logic = |v| Logic::from_value(&v).expect("an expression");
    let low = logic(json!({"<": [{"val": ["v"]}, 0.5]}));
    let made = x.typed().filter(&low, &settings).expect("the rows").0;
    let join = Join {
        by: Some(&["id"]),
        by_y: None,
        how: How::Inner,
        relationship: Relationship::ManyToOne,
        must_match: MustMatch::None,
        suffix_y: None,
        memory_limit: MemoryLimit::default(),
        threads,
        ordered: None,
    };
    let made = typed(&made).join(&typed(&y.x), &join).expect("the join").0;
    let mean = logic(json!({"mean": [{"val": ["w"]}]}));
    let entry = Aggregate {
        name: "mean",
        expr: &mean,
        ty: None,
    };
    let summary = typed(&made).summarize(&[entry], &["group"], &settings);
    let summary = summary.expect("the summary").0;
    let tables = [typed(&made), typed(&batch.x)];
    let bound = TypedTable::bind(&tables, &settings, &RSyntax);
    let bound = bound.expect("the bind").0;
    let file = rtemis_r8::r8d::write(Vec::new(), OwnedView::new(&bound), &x.ty, docs);
    (bound, summary, file.expect("a file"))
}

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let [dir, rounds, threads] = &args[..] else {
        panic!("a directory, the rounds, and the threads");
    };
    let (dir, threads) = (Path::new(dir), threads.parse().expect("the threads"));
    let x = read::table(&dir.join("x.r8d"));
    COUNTING.store(true, Relaxed);
    let (bound, summary, _) = chain(dir, threads);
    COUNTING.store(false, Relaxed);
    let hash = [&bound, &summary].map(|t| {
        let (v, options) = (OwnedView::new(t), HashOptions::default());
        content_hash(v, &x.ty, &x.docs, &options)
    });
    let rounds = rounds.parse::<usize>().expect("the rounds");
    let mut ms: Vec<f64> = (0..rounds)
        .map(|_| {
            let start = Instant::now();
            let made = black_box(chain(dir, threads));
            let ms = start.elapsed().as_secs_f64() * 1e3;
            drop(made);
            ms
        })
        .collect();
    ms.sort_by(f64::total_cmp);
    let (median, peak) = (ms[rounds / 2], PEAK.load(Relaxed));
    println!("{threads}\t{median:.1}\t{peak}\t{}", hash.join(" "));
}
