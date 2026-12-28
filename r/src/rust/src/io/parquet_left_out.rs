//! The refusal of the write of a Parquet file by a build without the feature `parquet`,
//! whose reads the core refuses.

use extendr_api::Result;
use extendr_api::prelude::*;
use rtemis_r8_io::records::{PARQUET_LEFT_OUT, parquet_not_written};

use crate::diagnostic::record_r;

/// The refusal of the write of the file `label`, which `write_table_file()`
/// gives before it opens a file.
pub(super) fn not_written(label: &str) -> Robj {
    let d = parquet_not_written(label, &rtemis_r8::problem::RSyntax);
    list!(record = record_r(&d)).into()
}

/// The form of `parquet_cells()` of `parquet.rs`, which `not_written()` precedes:
/// it writes no cell, and gives the reason.
pub(super) fn parquet_cells(
    _columns: &List,
    _to: &mut std::io::BufWriter<std::fs::File>,
    _keys: &[(&str, &str)],
) -> Result<std::result::Result<(), String>> {
    Ok(Err(PARQUET_LEFT_OUT.to_string()))
}
