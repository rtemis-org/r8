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

/// The text that R prints when R8 is attached: the core's line
/// (`rtemis_r8::message::startup_text()`) and, where the setting
/// `string_writes` is `"direct"`, a second line that states it and the risk
/// of direct stores (`crate::strings::startup_line()`), which no call states.
///
/// @param r8_version Character: R8's version.
/// @param threads Integer: The threads of a table function.
/// @return Character: The text.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_startup_text(r8_version: &str, threads: i32) -> extendr_api::Result<String> {
    let threads = u64::try_from(threads).unwrap_or(0);
    let mut text =
        rtemis_r8::message::startup_text(r8_version, threads, cfg!(feature = "unchecked"));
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
