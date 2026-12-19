/* The type of each function of R8.h that `rtemis_r8::abi` mirrors, as the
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

MEMBER(R8Reader, kind, uint32_t (*)(void *, void const *));
MEMBER(R8Reader, member, void const * (*)(void *, void const *, char const *));
MEMBER(R8Reader, item, void const * (*)(void *, void const *, size_t));
MEMBER(R8Reader, length, size_t (*)(void *, void const *));
MEMBER(R8Reader, logical, int32_t (*)(void *, void const *, int32_t *, R8Error *));
MEMBER(R8Reader, number, int32_t (*)(void *, void const *, double *, R8Error *));
MEMBER(R8Reader, string, int32_t (*)(void *, void const *, char const * *, size_t *, R8Error *));
MEMBER(R8Reader, doubles, int32_t (*)(void *, void const *, size_t, size_t, double *, R8Error *));
MEMBER(R8Reader, integers, int32_t (*)(void *, void const *, size_t, size_t, int32_t *, R8Error *));
MEMBER(R8Reader, logicals, int32_t (*)(void *, void const *, size_t, size_t, int32_t *, R8Error *));
MEMBER(R8Reader, value, int32_t (*)(void *, void const *, uint32_t, char const *, void * *, R8Error *));
MEMBER(R8Codec, from_fields, int32_t (*)(void * const *, size_t, void * *, R8Error *));
MEMBER(R8Codec, get_field, int32_t (*)(void const *, void *, char const *, void * *, R8Error *));
MEMBER(R8Codec, with_field, int32_t (*)(void const *, char const *, void *, void * *, R8Error *));
MEMBER(R8Codec, drop, void (*)(void *));
MEMBER(R8Codec, owned_bytes, size_t (*)(void const *));
MEMBER(R8Codec, variant, char const * (*)(void const *));
MEMBER(R8Codec, from_variant, int32_t (*)(char const *, void * const *, size_t, void * *, R8Error *));
MEMBER(R8Codec, from_reader, int32_t (*)(R8Reader const *, void const *, void * *, R8Error *));
MEMBER(R8Codec, upcast, void const * (*)(void const *, char const *));
TYPE(R8MethodFn, int32_t (*)(R8CallInputs const *, void * const *, size_t, void * *, R8Error *));
TYPE(R8ExportsFn, R8Exports const * (*)(void));
MEMBER(R8Api, new_value, int32_t (*)(char const *, void const *, void *, void * *, R8Error *));
MEMBER(R8Api, value_state, int32_t (*)(void *, char const *, void const *, void const * *, R8Error *));
MEMBER(R8Api, upcast_state, int32_t (*)(void *, char const *, void const *, void const * *, R8Error *));
MEMBER(R8Api, view_doubles, int32_t (*)(void *, double const *, size_t, void * *, R8Error *));
MEMBER(R8Api, view_integers, int32_t (*)(void *, int32_t const *, size_t, void * *, R8Error *));
MEMBER(R8Api, view_logicals, int32_t (*)(void *, int32_t const *, size_t, void * *, R8Error *));
MEMBER(R8Api, view_bytes, int32_t (*)(void *, uint8_t const *, size_t, void * *, R8Error *));
MEMBER(R8Api, protect, int32_t (*)(void * (*)(void *), void *, void * *, R8Error *));
MEMBER(R8Api, value_of_fields, int32_t (*)(char const *, char const *, uint8_t const *, void *, void * *, R8Error *));
MEMBER(R8Api, with_fields, int32_t (*)(void *, void *, void * *, R8Error *));
MEMBER(R8Api, pin, int32_t (*)(void const *, uint8_t const *, size_t, R8Error *));
MEMBER(R8Api, value_type, int32_t (*)(void *, char const * *, char const * *));
#endif
