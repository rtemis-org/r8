// parts.c
// ::r8 bench::
// 2026- EDG rtemis.org

// The C routines of bench/parts.R: routines that do nothing, of 0 to 5
// arguments, through which the script times the parts of a typed call that R
// evaluates before C runs, and one that forces the promises of the parameters
// `n` and `tol` of a frame, as R8's routine `check` forces them.
// spec: R8/class-system#checks-at-a-call

#include <R.h>
#include <Rinternals.h>
#include <Rversion.h>

SEXP parts_noop0(void) {
  return R_NilValue;
}

SEXP parts_noop1(SEXP a) {
  return R_NilValue;
}

SEXP parts_noop2(SEXP a, SEXP b) {
  return R_NilValue;
}

SEXP parts_noop3(SEXP a, SEXP b, SEXP c) {
  return R_NilValue;
}

SEXP parts_noop4(SEXP a, SEXP b, SEXP c, SEXP d) {
  return R_NilValue;
}

// TRUE, as R8's routine `result` returns the visibility of a result.
SEXP parts_true5(SEXP a, SEXP b, SEXP c, SEXP d, SEXP e) {
  return Rf_ScalarLogical(1);
}

// The values of `n` and `tol` in the frame `env`, their promises forced.
SEXP parts_force3(SEXP env, SEXP key, SEXP dispatch) {
  static SEXP n_sym = NULL, tol_sym = NULL;
  if (n_sym == NULL) {
    n_sym = Rf_install("n");
    tol_sym = Rf_install("tol");
  }
#if R_VERSION >= R_Version(4, 5, 0)
  R_getVarEx(n_sym, env, FALSE, R_MissingArg);
  R_getVarEx(tol_sym, env, FALSE, R_MissingArg);
#else
  Rf_eval(n_sym, env);
  Rf_eval(tol_sym, env);
#endif
  return R_NilValue;
}

// The frame of the closure `f`, made in it, as a routine that takes the frame
// from a closure in place of `environment()` would read it.
SEXP parts_closure3(SEXP f, SEXP key, SEXP dispatch) {
  return R_ClosureEnv(f);
}

// The routine of a `.External()` call: its arguments as a pairlist.
SEXP parts_external(SEXP args) {
  return R_NilValue;
}

// The value `x`, as a routine that checks a result and returns its value
// would.
SEXP parts_value2(SEXP key, SEXP x) {
  return x;
}
