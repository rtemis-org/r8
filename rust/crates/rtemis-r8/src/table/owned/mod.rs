//! The columns that the core holds in its own memory.
//!
//! - [`ArcSlice`]: a range of the cells of a vector that several columns share,
//!   which no code writes.

mod arc_slice;

pub use arc_slice::ArcSlice;
