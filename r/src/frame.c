// The frame of the R function whose code called R8's compiled code, for the C
// code and for the Rust code, which receives r8_current_frame() as a pointer
// from R_init_R8() (entrypoint.c).

#include <Rinternals.h>
#include <Rversion.h>

#if R_VERSION >= R_Version(4, 6, 0)

SEXP r8_current_frame(void) {
    return R_GetCurrentEnv();
}

#else

#include <R_ext/Parse.h>

// Before R 4.6.0, R_GetCurrentEnv() in a routine of .Call() gives base R's
// environment, that of the context in which R runs the routine. A closure
// that the routine calls stands one frame above the function that called the
// routine, whose frame it gives; without a function, the global environment,
// as R 4.6.0 does.
SEXP r8_current_frame(void) {
    static SEXP call = NULL;
    if (call == NULL) {
        SEXP f = PROTECT(R_ParseEvalString("function() sys.frame(sys.nframe() - 1L)", R_BaseEnv));
        call = Rf_lang1(f);
        R_PreserveObject(call);
        UNPROTECT(1);
    }
    return Rf_eval(call, R_BaseEnv);
}

#endif
