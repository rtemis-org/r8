// entrypoint.c
// ::r8pkgR::
// 2026- EDG rtemis.org

// R calls R_init_r8pkgR when it loads the package; r8_init_r8pkgR(), which
// r8::exports! emits, registers the package's exports with R8.

#include <stddef.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

void r8_init_r8pkgR(void *dll);

// The package's own `.Call()` entries (`src/rust/src/probe.rs`).
SEXP r8pkgr_variant(SEXP x);
SEXP r8pkgr_double(SEXP x);
SEXP r8pkgr_doubles(SEXP x);
SEXP r8pkgr_read(SEXP x, SEXP form);
SEXP r8pkgr_codec_runs(void);

static const R_CallMethodDef call_methods[] = {
    {"r8pkgr_variant", (DL_FUNC) &r8pkgr_variant, 1},
    {"r8pkgr_double", (DL_FUNC) &r8pkgr_double, 1},
    {"r8pkgr_doubles", (DL_FUNC) &r8pkgr_doubles, 1},
    {"r8pkgr_read", (DL_FUNC) &r8pkgr_read, 2},
    {"r8pkgr_codec_runs", (DL_FUNC) &r8pkgr_codec_runs, 0},
    {NULL, NULL, 0},
};

void R_init_r8pkgR(DllInfo *dll) {
  R_registerRoutines(dll, NULL, call_methods, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
  r8_init_r8pkgR(dll);
}
