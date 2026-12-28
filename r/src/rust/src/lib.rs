//! R bindings of the `rtemis-r8` crate for the R package R8.
//!
//! Each module converts R objects to the values `rtemis-r8` takes, checks the R
//! input contract, and reports errors with R argument names and one-based
//! positions.
//!
//! The crate is `r8-r`, internal to the R package. The extendr module is `R8`
//! because R calls the package's initialization routine `R_init_R8` (see
//! `entrypoint.c`), named after the R package.

use extendr_api::prelude::*;

mod alloc;
mod bench;
mod builders;
mod call;
mod caller;
mod checks;
mod civil;
mod construct;
mod conversion;
mod corpus;
mod declare;
mod diagnostic;
mod errors;
mod exports;
mod fieldtype;
mod file_value;
mod format;
mod guarantees;
mod impls;
mod interrupt;
mod io;
mod irde;
mod irser;
mod literal;
mod load;
mod message;
#[cfg(feature = "oracle")]
mod oracle;
mod params;
mod pins;
mod position;
mod progress;
mod r8d;
mod reader;
mod report;
mod rust_stored;
mod rview;
mod settings;
mod signature;
mod strings;
mod table;
mod text;
mod text_keys;
mod traits;
mod typed_calls;
mod utf8;
mod value;
mod value_errors;
mod values;
mod version;
mod words;
mod workflow;

// The feature `oracle` adds the differential oracle's routines (`oracle.rs`).
#[cfg(not(feature = "oracle"))]
extendr_module! {
    mod R8;
    use alloc;
    use bench;
    use builders;
    use call;
    use caller;
    use civil;
    use construct;
    use conversion;
    use corpus;
    use declare;
    use diagnostic;
    use errors;
    use exports;
    use fieldtype;
    use file_value;
    use format;
    use guarantees;
    use impls;
    use io;
    use load;
    use message;
    use params;
    use position;
    use progress;
    use r8d;
    use rust_stored;
    use table;
    use reader;
    use report;
    use settings;
    use signature;
    use strings;
    use text;
    use traits;
    use typed_calls;
    use value;
    use value_errors;
    use values;
    use version;
    use words;
    use workflow;
}

#[cfg(feature = "oracle")]
extendr_module! {
    mod R8;
    use alloc;
    use bench;
    use builders;
    use call;
    use caller;
    use civil;
    use construct;
    use conversion;
    use corpus;
    use declare;
    use diagnostic;
    use errors;
    use exports;
    use fieldtype;
    use file_value;
    use format;
    use guarantees;
    use impls;
    use io;
    use load;
    use message;
    use params;
    use position;
    use progress;
    use r8d;
    use rust_stored;
    use table;
    use reader;
    use report;
    use oracle;
    use settings;
    use signature;
    use strings;
    use text;
    use traits;
    use typed_calls;
    use value;
    use value_errors;
    use values;
    use version;
    use words;
    use workflow;
}
