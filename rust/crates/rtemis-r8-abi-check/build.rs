//! Compiles `csrc/struct_offsets.c` and `csrc/signatures.c` against
//! `r/inst/include/R8.h`; a function of the header whose type differs from the
//! one that `csrc/signatures.c` asserts fails the build, except under
//! R8_UPDATE_SIGNATURES, whose test run writes that file. The stub headers in
//! `csrc/stub` declare the two R types the header uses, so the check runs
//! without an R installation.

fn main() {
    println!("cargo:rerun-if-changed=csrc");
    println!("cargo:rerun-if-changed=../../../r/inst/include/R8.h");
    println!("cargo:rerun-if-env-changed=R8_UPDATE_SIGNATURES");
    let mut build = cc::Build::new();
    build.file("csrc/struct_offsets.c");
    // A run with R8_UPDATE_SIGNATURES writes `csrc/signatures.c` from the Rust
    // types, so its build leaves out the file it rewrites, and the next build
    // compiles it.
    if std::env::var_os("R8_UPDATE_SIGNATURES").is_none() {
        build.file("csrc/signatures.c");
    }
    build
        .include("../../../r/inst/include")
        .include("csrc/stub")
        .warnings_into_errors(true)
        .compile("r8_abi_struct_offsets");
}
