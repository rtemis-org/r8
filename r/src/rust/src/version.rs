//! Version of the `rtemis-r8` crate compiled into the package.

use extendr_api::prelude::*;

/// Version of the R8 runtime
///
/// Returns the version of the runtime compiled into R8, the Rust crate
/// `rtemis-r8`.
///
/// @return Character: The version, for example `"0.1.0"`.
///
/// @examples
/// r8runtime_version()
///
/// @export
#[extendr]
fn r8runtime_version() -> &'static str {
    rtemis_r8::VERSION
}

/// The text that R prints when R8 is attached: a line of the package's
/// version, that of its Rust core, and the threads of its table functions,
/// which the option `r8.n_threads` sets; a build without checks of values
/// (the feature `unchecked`, for the table benchmark) says so, since it reads
/// only values that are valid for their types. Where the setting
/// `string_writes` is `"direct"`, a second line states it and the risk of
/// direct stores (`crate::strings::startup_line()`), which no call states.
///
/// @param package Character: The package's version.
/// @param threads Integer: The threads of a table function.
/// @return Character: The text.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_startup_text(package: &str, threads: i32) -> extendr_api::Result<String> {
    let mut text = format!(
        "R8 {package} (rtemis-r8 {}); {threads} {} available (option r8.n_threads)",
        rtemis_r8::VERSION,
        if threads == 1 { "thread" } else { "threads" }
    );
    if cfg!(feature = "unchecked") {
        text.push_str(
            "; this build checks no values (feature `unchecked`), for benchmarks: it holds only values that are valid for their types",
        );
    }
    if let Some(line) = crate::strings::startup_line()? {
        text.push('\n');
        text.push_str(&line);
    }
    Ok(text)
}

extendr_module! {
    mod version;
    fn r8runtime_version;
    fn r8_startup_text;
}
