//! The global allocator of every unit test of the library (`cfg(test)`), for
//! the tests of peak memory: the system allocator, which counts, for each
//! thread, the bytes of the blocks that the thread allocated less those that
//! it freed, and the most of that count since a test's mark, so that a test
//! reads the peak of a call that runs on its own thread ([`peak_of()`]), such
//! as `table::join::search`'s test of the sorted merge. A block freed on
//! another thread than the one that allocated it moves the counts of both
//! threads, so a test of a peak runs its call on one thread. The counts are
//! two additions to thread-local cells at each allocation and release, and
//! the library's tests run in the same time with the system allocator alone
//! (`spec: R8/joins#memory`).

use std::alloc::{GlobalAlloc, Layout, System};
use std::cell::Cell;

thread_local! {
    /// The bytes that the thread holds.
    static HELD: Cell<isize> = const { Cell::new(0) };
    /// The most bytes that the thread held since the last mark.
    static PEAK: Cell<isize> = const { Cell::new(0) };
}

/// Adds `bytes` to the thread's count and raises its peak. A thread whose
/// storage is torn down counts nothing.
fn count(bytes: isize) {
    let _ = HELD.try_with(|h| {
        let held = h.get() + bytes;
        h.set(held);
        let _ = PEAK.try_with(|p| p.set(p.get().max(held)));
    });
}

/// The system allocator with the counts of each thread.
struct Counting;

// SAFETY: each method calls the system allocator with the arguments that it
// receives and returns its result; the counts are side effects that allocate
// nothing.
unsafe impl GlobalAlloc for Counting {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        let p = unsafe { System.alloc(layout) };
        if !p.is_null() {
            count(layout.size() as isize);
        }
        p
    }

    unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
        let p = unsafe { System.alloc_zeroed(layout) };
        if !p.is_null() {
            count(layout.size() as isize);
        }
        p
    }

    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        unsafe { System.dealloc(ptr, layout) };
        count(-(layout.size() as isize));
    }

    unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
        let p = unsafe { System.realloc(ptr, layout, new_size) };
        if !p.is_null() {
            count(new_size as isize - layout.size() as isize);
        }
        p
    }
}

#[global_allocator]
static COUNTING: Counting = Counting;

/// The result of `f` and the most bytes that the calling thread held while
/// `f` ran beyond those that it held at its start.
pub(crate) fn peak_of<T>(f: impl FnOnce() -> T) -> (T, u64) {
    let start = HELD.with(Cell::get);
    PEAK.with(|p| p.set(start));
    let out = f();
    let peak = PEAK.with(Cell::get) - start;
    (out, peak.max(0) as u64)
}
