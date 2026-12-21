//! Counts the allocations of the operations that `r8-bench-encode` times,
//! under a counting allocator, apart from the timed runs: for each case and
//! operation, one operation's allocations, the bytes they request, and the
//! peak of live bytes above the operation's start. Prints one line a case and
//! operation: `case operation allocations bytes peak_bytes`.
//! spec: R8/cleanup/log/design-2026-12-20-encode.md, "The oracle", item 7

#[path = "../cases.rs"]
mod cases;

use std::alloc::{GlobalAlloc, Layout, System};
use std::sync::atomic::{AtomicUsize, Ordering::Relaxed};

struct Counting;

static COUNT: AtomicUsize = AtomicUsize::new(0);
static BYTES: AtomicUsize = AtomicUsize::new(0);
static LIVE: AtomicUsize = AtomicUsize::new(0);
static PEAK: AtomicUsize = AtomicUsize::new(0);

fn grow(n: usize) {
    COUNT.fetch_add(1, Relaxed);
    BYTES.fetch_add(n, Relaxed);
    let live = LIVE.fetch_add(n, Relaxed) + n;
    PEAK.fetch_max(live, Relaxed);
}

unsafe impl GlobalAlloc for Counting {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        grow(layout.size());
        unsafe { System.alloc(layout) }
    }
    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        LIVE.fetch_sub(layout.size(), Relaxed);
        unsafe { System.dealloc(ptr, layout) }
    }
    unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new: usize) -> *mut u8 {
        LIVE.fetch_sub(layout.size(), Relaxed);
        grow(new);
        unsafe { System.realloc(ptr, layout, new) }
    }
}

#[global_allocator]
static ALLOC: Counting = Counting;

fn main() {
    for c in cases::all() {
        for (op, f) in [
            ("write_each", &c.write_each),
            ("read_each", &c.read_each),
            ("write_once", &c.write_once),
            ("read_once", &c.read_once),
        ] {
            let (count, bytes, live) =
                (COUNT.load(Relaxed), BYTES.load(Relaxed), LIVE.load(Relaxed));
            PEAK.store(live, Relaxed);
            f();
            println!(
                "{} {op} {} {} {}",
                c.name,
                COUNT.load(Relaxed) - count,
                BYTES.load(Relaxed) - bytes,
                PEAK.load(Relaxed) - live
            );
        }
    }
}
