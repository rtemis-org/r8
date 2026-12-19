//! The type of each function of the C header is the type that the Rust types
//! of `rtemis_r8::abi` spell: `csrc/signatures.c`, which the build script
//! compiles against the header, asserts each type, and this test compares the
//! file with the Rust types.

use std::path::Path;

/// The head of `csrc/signatures.c`.
const HEAD: &str = r#"/* The type of each function of R8.h that `rtemis_r8::abi` mirrors, as the
 * Rust types spell it (`rtemis_r8::abi::signatures()`). The test
 * `signatures_match` of rtemis-r8-abi-check compares this file with the Rust
 * types and writes it with R8_UPDATE_SIGNATURES=1; the build script compiles
 * it against R8.h, where a type of another spelling fails the build, at every
 * build without R8_UPDATE_SIGNATURES. SEXP
 * reads as `void *`, as Rust declares `Sexp`. */

#if defined(__GNUC__)
#define R_INTERNALS_H_
typedef void *SEXP;
#define R8_INTERNAL_ABI
#include <R8.h>

#define MEMBER(s, m, ...)                                                               \
  _Static_assert(__builtin_types_compatible_p(__typeof__(((s *) 0)->m), __VA_ARGS__), \
                 #s "." #m)
#define TYPE(t, ...) _Static_assert(__builtin_types_compatible_p(t, __VA_ARGS__), #t)

"#;

/// The text of `csrc/signatures.c` that the Rust types give.
fn written() -> String {
    let mut out = HEAD.to_string();
    for (name, ty) in rtemis_r8::abi::signatures() {
        out.push_str(&match name.split_once('.') {
            Some((s, m)) => format!("MEMBER({s}, {m}, {ty});\n"),
            None => format!("TYPE({name}, {ty});\n"),
        });
    }
    out.push_str("#endif\n");
    out
}

#[test]
fn signatures_match() {
    let path = Path::new(env!("CARGO_MANIFEST_DIR")).join("csrc/signatures.c");
    let written = written();
    if std::env::var_os("R8_UPDATE_SIGNATURES").is_some() {
        std::fs::write(&path, &written).expect("csrc/signatures.c is writable");
    }
    let mut file = std::fs::read_to_string(&path).expect("csrc/signatures.c reads");
    // Where C's `char` is unsigned, Rust's `c_char` is `u8`, which spells a
    // byte.
    if std::any::TypeId::of::<std::ffi::c_char>() == std::any::TypeId::of::<u8>() {
        file = file.replace("char const", "uint8_t const");
    }
    assert_eq!(
        file, written,
        "csrc/signatures.c differs from the Rust types; R8_UPDATE_SIGNATURES=1 rewrites it, and \
         the next build compiles it against R8.h"
    );
}
