//! The R bindings of `rtemis-r8-io`: R's vectors of the columns that are read, and
//! the cells of R's vectors that are written.
//!
//! The feature `parquet`, on by default, holds Parquet with its codecs; a
//! development build may leave it out (`tools/config.R`).

use extendr_api::prelude::*;

/// The value of a result, or the list of a refusal, which the read returns to R.
macro_rules! or_refused {
    ($e:expr) => {
        match $e {
            Ok(v) => v,
            Err(r) => return Ok(r),
        }
    };
}

pub(crate) mod declared;
#[cfg(feature = "parquet")]
mod parquet;
#[cfg(not(feature = "parquet"))]
mod parquet_left_out;
mod read;
mod read_value;
mod records;
mod vectors;
mod write;

#[cfg(feature = "parquet")]
extendr_module! {
    mod io;
    use declared;
    use parquet;
    use read;
    use read_value;
    use records;
    use write;
}

#[cfg(not(feature = "parquet"))]
extendr_module! {
    mod io;
    use declared;
    use parquet_left_out;
    use read;
    use read_value;
    use records;
    use write;
}
