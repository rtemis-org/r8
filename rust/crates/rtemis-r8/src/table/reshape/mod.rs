//! Reshapes of a table between its wide and its long form.
//!
//! - [`mod@unpivot`]: the long form, `r8unpivot()` in R: the columns of each
//!   group stacked into one value column, beside a names column that names the
//!   stacked column of each row, and the other columns repeated;
//! - [`kernel`]: the cells of the long form, written in the call's order of
//!   rows on the call's threads, which a host calls with the arrays that it
//!   holds.
//!
//! spec: R8/reshape#the-long-form

pub mod kernel;
pub mod unpivot;

pub use unpivot::{
    Columns, Group, Recode, RowOrder, Source, Unpivot, UnpivotRefusal, UnpivotTypes, Unpivoted,
    UnpivotedColumn, Values, unpivot,
};
