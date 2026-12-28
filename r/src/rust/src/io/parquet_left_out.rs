//! The refusals of Parquet files by a build without the feature `parquet`: the
//! routines of `parquet.rs` that R reaches, each with its name and arguments,
//! so that R's wrappers find them. `parquet_close()` is absent, since R calls it
//! for a file that `parquet_open()` opened.

use extendr_api::Result;
use extendr_api::prelude::*;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8_io::records::{FileState, PARQUET_LEFT_OUT, parquet_not_written};

use super::records::record_refusal;
use crate::diagnostic::record_r;

/// The refusal of the read of the file `label` (`FileState::ParquetLeftOut`).
fn refusal(label: &str) -> Robj {
    let state = FileState::ParquetLeftOut {
        file: label.to_string(),
    };
    record_refusal(
        "file",
        &Diagnostic::condition(&state, &rtemis_r8::problem::RSyntax),
    )
}

/// Refuses the file, with the arguments of `read_parquet()` of `parquet.rs`.
///
/// @keywords internal
/// @noRd
#[extendr]
#[allow(clippy::too_many_arguments)]
fn read_parquet(
    _file: Robj,
    _columns: Robj,
    _filter: Robj,
    _declared: Robj,
    _infer_types: Robj,
    _na_strings: Robj,
    _na_strings_in: Robj,
    _recode_in: Robj,
    _limits: Robj,
    _limits_in: Robj,
    _keep_text_in: Robj,
    _open: Robj,
    _categoricals: Robj,
    _limit: Robj,
    _time_zone: Robj,
    label: &str,
    _profile: Robj,
    _memory_limit: Robj,
    _caller: Robj,
) -> Robj {
    refusal(label)
}

/// Refuses the file, with the arguments of `parquet_open()` of `parquet.rs`.
///
/// @keywords internal
/// @noRd
#[extendr]
fn parquet_open(_path: &str, label: &str, _columns: Robj, _filter: Robj) -> Robj {
    refusal(label)
}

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

extendr_module! {
    mod parquet_left_out;
    fn read_parquet;
    fn parquet_open;
}
