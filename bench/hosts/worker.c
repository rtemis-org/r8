/* The messages of worker.R: whole reads and writes of a descriptor, and the most
 * memory that the process has held, in MB. */

#include <R.h>
#include <Rinternals.h>
#include <errno.h>
#include <sys/resource.h>
#include <unistd.h>

/* The next `n` bytes of standard input, or NULL at its end. */
SEXP take_bytes(SEXP n) {
  R_xlen_t len = (R_xlen_t)Rf_asReal(n), at = 0;
  SEXP x = PROTECT(Rf_allocVector(RAWSXP, len));
  while (at < len) {
    ssize_t got = read(0, RAW(x) + at, len - at);
    if (got < 0 && errno == EINTR) continue;
    if (got <= 0) {
      UNPROTECT(1);
      return R_NilValue;
    }
    at += got;
  }
  UNPROTECT(1);
  return x;
}

SEXP give_bytes(SEXP x) {
  R_xlen_t len = XLENGTH(x), at = 0;
  while (at < len) {
    ssize_t gave = write(1, RAW(x) + at, len - at);
    if (gave < 0 && errno == EINTR) continue;
    if (gave < 0) Rf_error("the caller has closed the connection");
    at += gave;
  }
  return R_NilValue;
}

SEXP peak_mb(void) {
  struct rusage used;
  getrusage(RUSAGE_SELF, &used);
#ifdef __APPLE__
  return Rf_ScalarReal(used.ru_maxrss / 1e6);
#else
  return Rf_ScalarReal(used.ru_maxrss / 1e3);
#endif
}
