//! The correlations of the columns of a table: of each pair ([`pairwise`]), by the
//! correlation of two columns ([`crate::rules::correlation`]), and the refusals of the
//! columns that a call names.

pub mod pairwise;
pub(crate) mod refusal;

pub(crate) use super::keys::average_ranks;
pub use crate::rules::correlation::{Coefficient, Correlated, Correlation, correlation};
pub(crate) use crate::rules::correlation::{pair_bytes, rank_bytes};
#[doc(hidden)]
pub use refusal::ColumnsRefusal;

/// The most columns whose pairs one call correlates.
pub const MOST_COLUMNS: usize = 1_000;
