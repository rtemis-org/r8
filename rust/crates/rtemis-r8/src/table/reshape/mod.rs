//! Reshapes of a table between its wide and its long form.
//!
//! - [`mod@unpivot`]: the long form, `r8unpivot()` in R: the columns of each
//!   group stacked into one value column, beside a names column that names the
//!   stacked column of each row, and the other columns repeated;
//! - [`mod@pivot`]: the wide form, `r8pivot()` in R: one row for each group of
//!   the id columns, and one new column for each value of the names column and
//!   each value column or entry of aggregates;
//! - [`kernel`]: the cells of the long form, written in the call's order of
//!   rows on the call's threads, which a host calls with the arrays that it
//!   holds.
//!
//! spec: R8/reshape#the-long-form, R8/reshape#the-wide-form

pub mod kernel;
pub mod pivot;
pub mod unpivot;

pub use pivot::{Aggregate, Pivot, PivotError, PivotRefusal, Pivoted, PivotedColumn, pivot};
pub use unpivot::{
    Columns, Group, Recode, RowOrder, Source, Unpivot, UnpivotRefusal, UnpivotTypes, Unpivoted,
    UnpivotedColumn, Values, unpivot,
};
