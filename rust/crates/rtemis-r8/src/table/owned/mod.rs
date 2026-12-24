//! The columns that the core holds in its own memory.
//!
//! - [`ArcSlice`]: a range of the cells of a vector that several columns share,
//!   which no code writes;
//! - [`TextColumn`]: the texts of a column, which [`TextBuilder`] makes.

mod arc_slice;
mod text;

pub use arc_slice::ArcSlice;
pub use text::{TextBuilder, TextColumn};
