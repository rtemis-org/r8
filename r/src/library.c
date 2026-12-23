// library.c
// ::R8::
// 2026- EDG rtemis.org

// Without R's headers, whose TRUE and FALSE are those of windows.h.

// dladdr() and RTLD_NODELETE of glibc.
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include <stddef.h>
#if defined(_WIN32)
#include <windows.h>
#elif !defined(__EMSCRIPTEN__)
#include <dlfcn.h>
#endif

// Keeps the shared library that holds `address` loaded for the session. A value
// of a Rust-stored type, a view, and R's finalizers hold addresses of the code
// and the memory of a package, which dyn.unload() would leave without them.
// Emscripten unloads no library.
void r8_pin_library(const void *address) {
#if defined(_WIN32)
  HMODULE module;
  GetModuleHandleExA(GET_MODULE_HANDLE_EX_FLAG_FROM_ADDRESS | GET_MODULE_HANDLE_EX_FLAG_PIN,
                     (LPCSTR) address, &module);
#elif !defined(__EMSCRIPTEN__)
  Dl_info info;
  if (dladdr(address, &info) != 0 && info.dli_fname != NULL) {
    dlopen(info.dli_fname, RTLD_LAZY | RTLD_NOLOAD | RTLD_NODELETE);
  }
#else
  (void) address;
#endif
}

#ifdef __EMSCRIPTEN__
// R_getVarEx() with the two arguments that extendr-ffi 0.9.0 declares and calls
// it with, where R's takes four. WebAssembly checks the type of an imported
// function when a library loads, and webR's build keeps every function of the
// Rust library, so an import of extendr-ffi's type would stop R8 from loading.
// This definition, hidden from R, takes the place of that import. As extendr's
// Environment::local() asks, it gives the value of `sym` in the frame of `env`,
// or `NULL`. R8's own C code reads a frame through r8_get_var() (view.c). It goes
// once a release of extendr-ffi declares R's arguments.
typedef struct SEXPREC *SEXP;
extern SEXP R_NilValue;
int R_existsVarInFrame(SEXP env, SEXP sym);
SEXP Rf_eval(SEXP expr, SEXP env);

__attribute__((visibility("hidden"))) SEXP R_getVarEx(SEXP sym, SEXP env) {
  return R_existsVarInFrame(env, sym) ? Rf_eval(sym, env) : R_NilValue;
}
#endif
