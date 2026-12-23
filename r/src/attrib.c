// Attribute reads and the payload of a vector for the Rust code, which
// receives these functions as pointers from R_init_R8() (entrypoint.c), and
// the test of base R's wrapper, which value.c also reads. From R 4.6.0 they use
// the attribute API (R_getAttribCount(), R_mapAttrib()) and the ALTREP class
// API (R_altrep_class_name(), R_altrep_class_package()); on earlier R they walk
// the attribute list.

#include <string.h>

#include <Rinternals.h>
#include <Rversion.h>

#if R_VERSION >= R_Version(4, 6, 0)

R_xlen_t r8_attrib_count(SEXP x) {
    return R_getAttribCount(x);
}

struct r8_find {
    SEXP name;
    SEXP value;
};

static SEXP r8_find_attrib(SEXP tag, SEXP value, void *data) {
    struct r8_find *f = (struct r8_find *) data;
    if (tag == f->name) {
        f->value = value;
    }
    return NULL;
}

// The attribute `name` of `x` as stored, without the expansion of compact
// row names that Rf_getAttrib() applies; R_NilValue when absent.
SEXP r8_attrib_raw(SEXP x, SEXP name) {
    struct r8_find f = {name, R_NilValue};
    R_mapAttrib(x, r8_find_attrib, &f);
    return f.value;
}

// Whether `x` is the wrapper that base R puts around a vector that it copies
// for other attributes: an ALTREP vector given attributes (`dim<-`,
// `structure()`, the class of a factor), and a vector of 64 or more elements
// that a complex assignment or `attr<-` copies. R_altrep_data1(x) is the vector
// it wraps.
int r8_is_base_wrapper(SEXP x) {
    if (!ALTREP(x)) {
        return 0;
    }
    const char *cls = CHAR(PRINTNAME(R_altrep_class_name(x)));
    const char *pkg = CHAR(PRINTNAME(R_altrep_class_package(x)));
    return strcmp(pkg, "base") == 0 && strncmp(cls, "wrap_", 5) == 0;
}

// The vector whose elements `x` holds, for bulk reads: `x` itself, or, for
// a base wrapper (r8_is_base_wrapper()), the vector it wraps. The wrapper's
// data pointer and region methods allocate and fill a copy of a wrapped
// compact sequence; the wrapped vector reads by region in place.
SEXP r8_payload(SEXP x) {
    while (r8_is_base_wrapper(x)) {
        x = R_altrep_data1(x);
    }
    return x;
}

#else

R_xlen_t r8_attrib_count(SEXP x) {
    R_xlen_t n = 0;
    for (SEXP a = ATTRIB(x); a != R_NilValue; a = CDR(a)) {
        n++;
    }
    return n;
}

SEXP r8_attrib_raw(SEXP x, SEXP name) {
    for (SEXP a = ATTRIB(x); a != R_NilValue; a = CDR(a)) {
        if (TAG(a) == name) {
            return CAR(a);
        }
    }
    return R_NilValue;
}

// Without the ALTREP class API, an ALTREP vector whose second data slot is a
// vector of integers, as the metadata of base R's wrapper is; a caller confirms
// the object that R_altrep_data1(x) holds, as value.c confirms an R8 value.
int r8_is_base_wrapper(SEXP x) {
    return ALTREP(x) && TYPEOF(R_altrep_data2(x)) == INTSXP;
}

// Without the ALTREP class API, no ALTREP vector has a payload that bulk
// reads leave unmaterialized, wrappers included: R_NilValue tells the Rust
// code to read it by element.
SEXP r8_payload(SEXP x) {
    return ALTREP(x) ? R_NilValue : x;
}

#endif
