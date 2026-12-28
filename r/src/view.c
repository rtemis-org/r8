// view.c
// ::R8::
// 2026- EDG rtemis.org

// The views of R8Api: ALTREP vectors over memory that another package's
// object owns, and the R8Api table that R8 registers with
// R_RegisterCCallable("R8", "r8_api").
//
// A view's data1 is an external pointer whose address is the first element,
// whose tag is the length as a double, and whose protected value is the
// owner, which keeps the memory alive. data2 is R_NilValue until R asks for
// a writable pointer; it then holds a copy, which every later read and write
// uses, so the owner's memory is only read.

#include <setjmp.h>

// A jump buffer that leaves the signal mask alone: sigsetjmp(buf, 0) saves
// no mask, where setjmp() on macOS and the BSDs saves it with a system call
// (216 ns against 2 ns per call on macOS, 2026-11-21). R's own contexts jump
// this way. Windows has no sigsetjmp(), and its setjmp() saves no mask.
#ifdef _WIN32
#define R8_JMP_BUF jmp_buf
#define R8_SETJMP(b) setjmp(b)
#define R8_LONGJMP(b, v) longjmp(b, v)
#else
#define R8_JMP_BUF sigjmp_buf
#define R8_SETJMP(b) sigsetjmp(b, 0)
#define R8_LONGJMP(b, v) siglongjmp(b, v)
#endif
#include <limits.h>
#include <stdio.h>
#include <string.h>

#define R8_INTERNAL_ABI
#include <R8.h>
#include <Rversion.h>
#include <R_ext/Altrep.h>
#include <R_ext/Rdynload.h>

// The frame of the function that called the running routine (frame.c).
SEXP r8_current_frame(void);

static R_altrep_class_t view_double;
static R_altrep_class_t view_integer;
static R_altrep_class_t view_logical;
static R_altrep_class_t view_raw;

static R_xlen_t view_length(SEXP x) {
  return (R_xlen_t) REAL(R_ExternalPtrTag(R_altrep_data1(x)))[0];
}

static const void *view_memory(SEXP x) {
  return R_ExternalPtrAddr(R_altrep_data1(x));
}

static size_t view_width(SEXP x) {
  switch (TYPEOF(x)) {
  case REALSXP:
    return sizeof(double);
  case INTSXP:
  case LGLSXP:
    return sizeof(int);
  default:
    return 1;
  }
}

// The copy that a write goes to, made on the first request for a writable
// pointer.
static SEXP view_copy(SEXP x) {
  SEXP copy = R_altrep_data2(x);
  if (copy != R_NilValue) {
    return copy;
  }
  R_xlen_t n = view_length(x);
  copy = PROTECT(Rf_allocVector(TYPEOF(x), n));
  void *to;
  switch (TYPEOF(x)) {
  case REALSXP:
    to = REAL(copy);
    break;
  case INTSXP:
    to = INTEGER(copy);
    break;
  case LGLSXP:
    to = LOGICAL(copy);
    break;
  default:
    to = RAW(copy);
    break;
  }
  if (n > 0) {
    memcpy(to, view_memory(x), (size_t) n * view_width(x));
  }
  R_set_altrep_data2(x, copy);
  UNPROTECT(1);
  return copy;
}

static void *copy_pointer(SEXP copy) {
  switch (TYPEOF(copy)) {
  case REALSXP:
    return REAL(copy);
  case INTSXP:
    return INTEGER(copy);
  case LGLSXP:
    return LOGICAL(copy);
  default:
    return RAW(copy);
  }
}

// The elements in effect: the copy once there is one, the owner's memory
// before.
static const void *view_elements(SEXP x) {
  SEXP copy = R_altrep_data2(x);
  return copy == R_NilValue ? view_memory(x) : copy_pointer(copy);
}

static R_xlen_t view_Length(SEXP x) {
  return view_length(x);
}

static Rboolean view_Inspect(SEXP x, int pre, int deep, int pvec,
                             void (*inspect_subtree)(SEXP, int, int, int)) {
  Rprintf(" r8 view (len=%lld, %s)\n", (long long) view_length(x),
          R_altrep_data2(x) == R_NilValue ? "in place" : "copied");
  return TRUE;
}

static void *view_Dataptr(SEXP x, Rboolean writeable) {
  if (writeable) {
    return copy_pointer(view_copy(x));
  }
  // R reads through a pointer it does not write; the cast drops const for
  // the ALTREP signature only.
  return (void *) view_elements(x);
}

static const void *view_Dataptr_or_null(SEXP x) {
  return view_elements(x);
}

static R_xlen_t view_Get_region(SEXP x, R_xlen_t i, R_xlen_t n, void *buf) {
  R_xlen_t len = view_length(x);
  R_xlen_t k = i < len ? (len - i < n ? len - i : n) : 0;
  size_t w = view_width(x);
  if (k > 0) {
    memcpy(buf, (const char *) view_elements(x) + (size_t) i * w, (size_t) k * w);
  }
  return k;
}

static R_xlen_t view_real_Get_region(SEXP x, R_xlen_t i, R_xlen_t n, double *buf) {
  return view_Get_region(x, i, n, buf);
}

static R_xlen_t view_int_Get_region(SEXP x, R_xlen_t i, R_xlen_t n, int *buf) {
  return view_Get_region(x, i, n, buf);
}

static R_xlen_t view_raw_Get_region(SEXP x, R_xlen_t i, R_xlen_t n, Rbyte *buf) {
  return view_Get_region(x, i, n, buf);
}

static double view_real_Elt(SEXP x, R_xlen_t i) {
  return ((const double *) view_elements(x))[i];
}

static int view_int_Elt(SEXP x, R_xlen_t i) {
  return ((const int *) view_elements(x))[i];
}

static Rbyte view_raw_Elt(SEXP x, R_xlen_t i) {
  return ((const Rbyte *) view_elements(x))[i];
}

static void init_common(R_altrep_class_t cls) {
  R_set_altrep_Length_method(cls, view_Length);
  R_set_altrep_Inspect_method(cls, view_Inspect);
  R_set_altvec_Dataptr_method(cls, view_Dataptr);
  R_set_altvec_Dataptr_or_null_method(cls, view_Dataptr_or_null);
}

void r8_init_views(DllInfo *dll) {
  view_double = R_make_altreal_class("r8_view_double", "R8", dll);
  init_common(view_double);
  R_set_altreal_Elt_method(view_double, view_real_Elt);
  R_set_altreal_Get_region_method(view_double, view_real_Get_region);

  view_integer = R_make_altinteger_class("r8_view_integer", "R8", dll);
  init_common(view_integer);
  R_set_altinteger_Elt_method(view_integer, view_int_Elt);
  R_set_altinteger_Get_region_method(view_integer, view_int_Get_region);

  view_logical = R_make_altlogical_class("r8_view_logical", "R8", dll);
  init_common(view_logical);
  R_set_altlogical_Elt_method(view_logical, view_int_Elt);
  R_set_altlogical_Get_region_method(view_logical, view_int_Get_region);

  view_raw = R_make_altraw_class("r8_view_raw", "R8", dll);
  init_common(view_raw);
  R_set_altraw_Elt_method(view_raw, view_raw_Elt);
  R_set_altraw_Get_region_method(view_raw, view_raw_Get_region);
}

// Whether `x` is a view made by R8Api.
int r8_is_view(SEXP x) {
  return ALTREP(x) &&
         (R_altrep_inherits(x, view_double) || R_altrep_inherits(x, view_integer) ||
          R_altrep_inherits(x, view_logical) || R_altrep_inherits(x, view_raw));
}

// Another view of the memory that `x` views, without attributes, so that the copy
// a write asks for and the attributes it sets are those of one read. R_NilValue
// unless `x` is a view in place.
SEXP r8_view_again(SEXP x) {
  if (!r8_is_view(x) || R_altrep_data2(x) != R_NilValue) {
    return R_NilValue;
  }
  R_altrep_class_t cls;
  switch (TYPEOF(x)) {
  case REALSXP:
    cls = view_double;
    break;
  case INTSXP:
    cls = view_integer;
    break;
  case LGLSXP:
    cls = view_logical;
    break;
  default:
    cls = view_raw;
    break;
  }
  return R_new_altrep(cls, R_altrep_data1(x), R_NilValue);
}

static void set_error(R8Error *err, const char *code, const char *message) {
  if (err != NULL) {
    snprintf(err->code, sizeof(err->code), "%s", code);
    snprintf(err->message, sizeof(err->message), "%s", message);
  }
}

// The refusals of the services of this file, records that the core words and
// that R8 keeps until the package returns the report (rust_stored.rs).
void r8_refuse_null(const char *service, const char *first, const char *second, R8Error *err);
void r8_refuse_view_length(const char *service, size_t length, size_t limit, R8Error *err);
void r8_refuse_host_call(const char *message, R8Error *err);

// R8Api.protect: runs a callback under R_UnwindProtect, whose cleanup
// jumps back here when R jumps, so the callback's caller sees R8_UNWIND
// instead of the jump. A frame of R8 that continues a jump once the code that
// it calls has returned runs that code in a scope (`r8_in_scope()`), which
// the frame's return and a jump of R that passes the frame close alike, so
// that no scope outlives its frame. Each protection suspends the scope while its
// callback runs, and the protections of R8's own code open it again inside
// their callbacks, which return to the same frame. A jump that a protection
// catches directly under an open scope is held: no evaluation of R lies
// between the catch and the frame that continues it, so the jump's target is
// still on the stack. Its value is kept in `held_value`, since an outer
// protection on the token that returns normally writes the token's value;
// every protection refuses to run until the frame continues the jump
// (`r8_continue_held()`). A jump caught outside a scope is dropped, and the
// caller reports an error.
static SEXP continuation = NULL;
static SEXP held_value = NULL;
static int scope = 0;
static int held = 0;

static SEXP r8_namespace(SEXP dispatch);

// The place of the innermost call of a compiled body that a computed column
// makes, among the binding's calls, or -1 outside one (`typed_calls.rs`).
int r8_calc_site(void);

// The kind of a protection: R8's own code, whose callback opens the scope
// again; and a package's code, or R8's check of the user's interrupt, whose
// callback calls R.
typedef enum ProtectMode { PROTECT_OWN, PROTECT_PACKAGE } ProtectMode;

typedef struct Protected {
  SEXP (*fn)(void *);
  void *data;
  // The scope at the protection's call, which its return restores.
  int outer;
  // Whether a jump that the protection catches is held.
  int may_hold;
  // Whether the callback runs in the scope of the protection's caller.
  int reopen;
  R8_JMP_BUF jump;
} Protected;

static SEXP protected_body(void *p) {
  Protected *q = p;
  if (q->reopen) {
    scope = q->outer;
  }
  return q->fn(q->data);
}

// The calling handler of R's errors of a batch of calls of compiled bodies
// that a computed column makes, whose calls are at the place `p` among the
// calls that run: inside one of them (`r8_calc_site()`), R8's
// `calc_site_failed()` raises the error `calc_call_failed`, which names the
// column, the function, and the group of the call, with the condition as its
// parent; outside them, the handler declines. An error inside a call's
// R8Api.protect jumps to the protection's R_UnwindProtect, whose context
// restores R's stack of handlers, this one included.
static SEXP batch_site_failed(SEXP cond, void *p) {
  int site = (int) (intptr_t) p;
  if (r8_calc_site() < site) {
    return R_NilValue;
  }
  SEXP at = PROTECT(Rf_ScalarInteger(site));
  SEXP call = PROTECT(Rf_lang3(Rf_install("calc_site_failed"), cond, at));
  Rf_eval(call, r8_namespace(R_NilValue));
  UNPROTECT(2);
  return R_NilValue;
}

// Runs `fn(data)`, a batch of calls of compiled bodies whose calls are at the
// place `site` among the calls that run, under one calling handler of R's
// errors (`batch_site_failed()`), which names each call's errors once: a
// handler in each call's R8Api.protect costs the call more than its body, as
// R_withCallingErrorHandler() allocates a closure, an environment, and an
// external pointer for each handler.
SEXP r8_with_sites_named(SEXP (*fn)(void *data), void *data, int site) {
  return R_withCallingErrorHandler(fn, data, batch_site_failed, (void *) (intptr_t) site);
}

static void protected_cleanup(void *p, Rboolean jump) {
  if (jump) {
    R8_LONGJMP(((Protected *) p)->jump, 1);
  }
}

static R8Status protect_on(ProtectMode mode, SEXP (*fn)(void *data), void *data,
                           SEXP *value, R8Error *err) {
  if (fn == NULL || value == NULL) {
    r8_refuse_null("protect", "fn", "value", err);
    return R8_ERROR;
  }
  if (held) {
    set_error(err, R8_CODE_UNWIND, "a jump of R is held; the code returns before it calls R");
    return R8_UNWIND;
  }
  Protected p;
  p.fn = fn;
  p.data = data;
  p.outer = scope;
  p.may_hold = scope != 0;
  p.reopen = mode == PROTECT_OWN;
  if (R8_SETJMP(p.jump)) {
    scope = p.outer;
    if (p.may_hold) {
      held = 1;
      SETCAR(held_value, CAR(continuation));
    }
    SETCAR(continuation, R_NilValue);
    set_error(err, R8_CODE_UNWIND, "R raised a condition inside R8Api.protect");
    return R8_UNWIND;
  }
  scope = 0;
  *value = R_UnwindProtect(protected_body, &p, protected_cleanup, &p, continuation);
  scope = p.outer;
  // R_UnwindProtect() keeps the result in the token, which R8 preserves;
  // clearing it leaves the result to the caller.
  SETCAR(continuation, R_NilValue);
  return R8_OK;
}

// R8Api.protect of R8's own code.
static R8Status api_protect(SEXP (*fn)(void *data), void *data, SEXP *value,
                            R8Error *err) {
  return protect_on(PROTECT_OWN, fn, data, value, err);
}

// R8Api.protect as packages call it: a jump that it catches directly under
// the scope of the frame of R8 that called the package's code is held, and
// that frame continues it once the code has returned. A package's own .Call()
// that calls it handles the status itself.
static R8Status package_protect(SEXP (*fn)(void *data), void *data, SEXP *value,
                                R8Error *err) {
  return protect_on(PROTECT_PACKAGE, fn, data, value, err);
}

// R8Api.protect as packages call it, for R8's Rust code that calls R as a
// package's code does, within the scope of `r8_in_scope()`.
R8Status r8_package_protect(SEXP (*fn)(void *data), void *data, SEXP *value, R8Error *err) {
  return package_protect(fn, data, value, err);
}

// A call of `r8_in_scope()` that opened the scope.
typedef struct Scoped {
  SEXP (*fn)(void *);
  void *data;
  void (*jumped)(void *);
  // Whether `fn` returned.
  int returned;
} Scoped;

static SEXP scoped_body(void *p) {
  Scoped *s = p;
  SEXP out = s->fn(s->data);
  s->returned = 1;
  return out;
}

// Closes the scope at the return of the frame that opened it, and at a jump of
// R that passes the frame: a jump held under the scope has its target inside
// the frame, so a jump that passes the frame drops it, and `jumped()` restores
// the state of the frame's call. It calls no R.
static void scoped_cleanup(void *p) {
  Scoped *s = p;
  scope = 0;
  if (!s->returned) {
    held = 0;
    SETCAR(held_value, R_NilValue);
    if (s->jumped != NULL) {
      s->jumped(s->data);
    }
  }
}

// Runs `fn(data)` in the scope of a frame that continues a held jump once the
// code that it calls has returned, and returns its value. Where the scope is
// closed, the frame is the outermost frame of R8 over an evaluation of R: it
// opens the scope and runs `fn` under R_ExecWithCleanup(), whose cleanup
// closes it when `fn` returns and when a jump of R passes the frame, so that
// an allocation that fails, an interrupt, or an error of R that no protection
// catches leaves no scope open for the session; `jumped(data)`, where not
// NULL, runs at such a jump, before it continues. Where the scope is open, `fn`
// runs in it, and the frame that opened it closes it.
SEXP r8_in_scope(SEXP (*fn)(void *), void *data, void (*jumped)(void *)) {
  if (scope != 0) {
    return fn(data);
  }
  Scoped s = {fn, data, jumped, 0};
  scope = 1;
  return R_ExecWithCleanup(scoped_body, &s, scoped_cleanup, &s);
}

// Restores the scope `before`, which `r8_scope_suspend()` returned.
void r8_scope_close(int before) { scope = before; }

// Suspends the scope for an evaluation of R that no protection runs, so that
// an R8 entry that the evaluation reaches starts outside it; returns the scope
// before, which `r8_scope_close()` restores.
int r8_scope_suspend(void) {
  int before = scope;
  scope = 0;
  return before;
}

// Whether a jump of R is held.
int r8_jump_held(void) { return held; }

// Continues the held jump, with its value; returns when no jump is held.
void r8_continue_held(void) {
  if (held) {
    held = 0;
    SETCAR(continuation, CAR(held_value));
    SETCAR(held_value, R_NilValue);
    R_ContinueUnwind(continuation);
  }
}

void r8_compiled_returned(R8Status status);
void r8_fail_arguments(const char *function);
static void r8_fail_status(R8Status status);
void r8_fail_c(const char *key, const char **names, const SEXP *values);
void r8_raise_record(SEXP record);
void r8_compiled_abort(R8Error *err, SEXP dispatch);
SEXP r8_compiled_record(const R8Error *err);

// A call of a package's compiled function that R8 makes from a C frame, in
// the scope (`r8_call_compiled()`).
typedef struct CompiledCall {
  R8MethodFn fn;
  const R8CallInputs *inputs;
  const SEXP *argv;
  size_t n;
  SEXP *result;
  R8Error *err;
  R8Status status;
} CompiledCall;

static SEXP compiled_body(void *p) {
  CompiledCall *c = p;
  c->status = c->fn(c->inputs, c->argv, c->n, c->result, c->err);
  return R_NilValue;
}

// Calls the compiled function `fn` of a package from a C frame, in the scope
// (`r8_in_scope()`), and returns its status after `r8_compiled_returned()`.
static R8Status r8_call_compiled(R8MethodFn fn, const R8CallInputs *inputs, const SEXP *argv,
                                 size_t n, SEXP *result, R8Error *err) {
  CompiledCall c = {fn, inputs, argv, n, result, err, R8_ERROR};
  r8_in_scope(compiled_body, &c, NULL);
  r8_compiled_returned(c.status);
  return c.status;
}

// After a package's compiled code, which R8 called from a C frame in the scope
// (`r8_in_scope()`), returns `status`: a held jump continues, whatever the
// code returns, so an interrupt stays an interrupt; R8_UNWIND without a jump
// is an error.
void r8_compiled_returned(R8Status status) {
  r8_continue_held();
  if (status == R8_UNWIND) {
    r8_fail_status(status);
  }
}

// Arguments of a view's construction inside api_protect().
typedef struct ViewArgs {
  R_altrep_class_t cls;
  SEXP owner;
  const void *data;
  size_t n;
} ViewArgs;

static SEXP view_body(void *p) {
  ViewArgs *a = p;
  // The caller may hold the owner unprotected.
  PROTECT(a->owner);
  SEXP len = PROTECT(Rf_ScalarReal((double) a->n));
  SEXP ptr = PROTECT(R_MakeExternalPtr((void *) a->data, len, a->owner));
  SEXP ans = R_new_altrep(a->cls, ptr, R_NilValue);
  UNPROTECT(3);
  return ans;
}

// A view of `n` items of `data` for the service `service`, the member of
// R8Api that the package called.
static R8Status make_view(const char *service, R_altrep_class_t cls, SEXP owner,
                          const void *data, size_t n, SEXP *value, R8Error *err) {
  if (value == NULL) {
    r8_refuse_null(service, "value", NULL, err);
    return R8_ERROR;
  }
  if (data == NULL && n > 0) {
    r8_refuse_null(service, "data", NULL, err);
    return R8_ERROR;
  }
  if ((double) n > (double) R_XLEN_T_MAX) {
    r8_refuse_view_length(service, n, (size_t) R_XLEN_T_MAX, err);
    return R8_ERROR;
  }
  // The allocations run under api_protect(), so a failed allocation returns an
  // error and the API keeps its rule that a callee never jumps.
  ViewArgs a = {cls, owner, data, n};
  R8Status status = api_protect(view_body, &a, value, err);
  // A held jump returns R8_UNWIND, and the frame of R8 that called the
  // package's code continues it.
  // No test reaches this branch: R refuses to allocate three small objects
  // only when its memory is exhausted.
  if (status == R8_UNWIND && !held) {
    r8_refuse_host_call("R could not allocate the view", err);
    return R8_ERROR;
  }
  return status;
}

static R8Status view_doubles(SEXP owner, const double *data, size_t n, SEXP *value,
                             R8Error *err) {
  return make_view("view_doubles", view_double, owner, data, n, value, err);
}

static R8Status view_integers(SEXP owner, const int32_t *data, size_t n, SEXP *value,
                              R8Error *err) {
  return make_view("view_integers", view_integer, owner, data, n, value, err);
}

static R8Status view_logicals(SEXP owner, const int32_t *data, size_t n, SEXP *value,
                              R8Error *err) {
  return make_view("view_logicals", view_logical, owner, data, n, value, err);
}

static R8Status view_bytes(SEXP owner, const uint8_t *data, size_t n, SEXP *value,
                           R8Error *err) {
  return make_view("view_bytes", view_raw, owner, data, n, value, err);
}

// The value functions of R8Api, implemented in the Rust code (values of
// Rust-stored types).
R8Status r8_api_new_value(const char *type_name, const void *module, void *state, SEXP *value,
                          R8Error *err);
R8Status r8_api_value_state(SEXP value, const char *type_name, const void *module,
                            const void **state, R8Error *err);
R8Status r8_api_upcast_state(SEXP value, const char *type_name, const void *module,
                             const void **state, R8Error *err);
R8Status r8_api_value_of_fields(const char *type_name, const char *variant,
                                const uint8_t *declaration_hash, SEXP fields, SEXP *value,
                                R8Error *err);
R8Status r8_api_with_fields(SEXP value, SEXP fields, SEXP *new_value, R8Error *err);
R8Status r8_api_pin(const void *module, const uint8_t *record, size_t len, R8Error *err);

// The type of a value, and the variant of an enum's value, each one string, or
// R_NilValue (value.c).
SEXP r8_c_type(SEXP x);
SEXP r8_c_variant(SEXP x);
SEXP r8_c_is_value(SEXP x);
SEXP r8_c_names(SEXP x);

// The fields of a value as a read gives them (field.c).
SEXP r8_c_get(SEXP x, SEXP name);
SEXP r8_c_fields(SEXP x, SEXP at);
SEXP r8_c_expose(SEXP x, SEXP at);
SEXP r8_c_exit(SEXP x, SEXP exit);
SEXP r8_c_sensitive(SEXP x);

// The identity of a value, or R_NilValue (value.c), and whether the values of an
// identity are of the registered declaration and checked under the codecs on
// which they depend (value.rs), a comparison that runs no codec.
SEXP r8_value_id(SEXP x);
int r8_identity_current(SEXP id);

// Whether R's dispatch cache holds what the registry gives (construct.rs): a
// comparison of two counters, without a lock.
int r8_c_caches_current(void);

// The generation of dispatch (construct.rs).
double r8_c_dispatch_generation(void);

static R8Status r8_api_value_type(SEXP value, const char **type_name, const char **variant) {
  SEXP type = r8_c_type(value), v = r8_c_variant(value);
  *type_name = type == R_NilValue ? NULL : CHAR(STRING_ELT(type, 0));
  *variant = v == R_NilValue ? NULL : CHAR(STRING_ELT(v, 0));
  return R8_OK;
}

static const R8Api api = {
    R8_ABI_VERSION,
    sizeof(R8Api),
    r8_api_new_value,
    r8_api_value_state,
    r8_api_upcast_state,
    view_doubles,
    view_integers,
    view_logicals,
    view_bytes,
    package_protect,
    r8_api_value_of_fields,
    r8_api_with_fields,
    r8_api_pin,
    r8_api_value_type,
};

static const R8Api *r8_api(uint32_t abi_version) {
  return abi_version == R8_ABI_VERSION ? &api : NULL;
}

void r8_register_api(void) {
  continuation = R_MakeUnwindCont();
  R_PreserveObject(continuation);
  held_value = Rf_cons(R_NilValue, R_NilValue);
  R_PreserveObject(held_value);
  R_RegisterCCallable("R8", "r8_api", (DL_FUNC) r8_api);
}

// R8Api.protect for R8's own Rust code (rust_stored.rs), whose callers report
// R8_UNWIND as an error, since R8's API functions never jump: `unwind` where
// the jump is held, and the record of `host_call_failed` where it was
// dropped.
R8Status r8_protect(SEXP (*fn)(void *data), void *data, SEXP *value, R8Error *err) {
  return api_protect(fn, data, value, err);
}

static SEXP check_interrupt(void *data) {
  (void) data;
  R_CheckUserInterrupt();
  return R_NilValue;
}

// Whether a jump of R ends the walk (1), or none does (0): R's check of the
// user's interrupt raises the interrupt, or the error of a time limit of R.
// The check runs as a package's code does (PROTECT_PACKAGE), so that under
// the scope of the walk's frame (`interruptible_if()` in `interrupt.rs`) the
// jump is held, and the frame continues it once R8's code has returned: the
// caller receives R's own interrupt or error. A jump held earlier also ends
// the walk.
int r8_check_interrupt(void) {
  if (held) {
    return 1;
  }
  SEXP value = R_NilValue;
  R8Error err = {{0}, {0}};
  return protect_on(PROTECT_PACKAGE, check_interrupt, NULL, &value, &err) == R8_UNWIND;
}


// The number of the fields of `ancestor` when the registered type
// `type_name` is a subtype of it, and -1 otherwise; and the value of a struct
// over the list of its fields (construct.rs).
int r8_inherited_field_count(const char *type_name, const char *ancestor);
SEXP r8_value_of_fields(const char *type_name, SEXP fields, SEXP *refusal);

R_xlen_t r8_attrib_count(SEXP x);

// Whether the value `x` carries an attribute beyond the names of its fields
// and its class, or the S4 bit, which a function that builds a new value from
// `x` refuses (`value_attributes_abort()`): a count of its attributes, a few
// nanoseconds.
static int value_foreign(SEXP x) {
  R_xlen_t own = 1 + (Rf_getAttrib(x, R_NamesSymbol) != R_NilValue);
  return Rf_isS4(x) || r8_attrib_count(x) != own;
}

// `r8upcast()` for the value `x` of a descendant of the struct `type`, a
// qualified name: a value over `x`'s first fields, which precede those that
// its descendants add, read here, in a C frame, since a Rust-stored value's
// field read may raise an R error. The fields are `x`'s own objects and are
// not validated: the rules of a subtype include those of `type`, which read
// its fields only. A value that carries attributes or the S4 bit beyond those
// of R8's values is refused by R8's `value_attributes_abort()`. `r8upcast()`
// refuses a value of a type that `type` is no ancestor of (`not_ancestor`) and
// a stale value before it calls here, so another value is the failure of R8's
// own call (`internal_c_arguments`).
static SEXP r8_upcast(SEXP x, SEXP type) {
  if (TYPEOF(type) != STRSXP || XLENGTH(type) != 1) {
    r8_fail_arguments(__func__);
  }
  if (value_foreign(x)) {
    SEXP quoted = PROTECT(Rf_lang2(R_QuoteSymbol, x));
    SEXP call = PROTECT(Rf_lang2(Rf_install("value_attributes_abort"), quoted));
    Rf_eval(call, r8_namespace(R_NilValue));
    UNPROTECT(2);
  }
  const char *target = CHAR(STRING_ELT(type, 0));
  SEXP own = r8_c_type(x);
  int n = own == R_NilValue || !r8_identity_current(r8_value_id(x))
              ? -1
              : r8_inherited_field_count(CHAR(STRING_ELT(own, 0)), target);
  if (n < 0 || XLENGTH(x) < n) {
    r8_fail_arguments(__func__);
  }
  SEXP fields = PROTECT(Rf_allocVector(VECSXP, n));
  for (int i = 0; i < n; i++) {
    SET_VECTOR_ELT(fields, i, VECTOR_ELT(x, i));
  }
  SEXP refusal = R_NilValue;
  SEXP out = r8_value_of_fields(target, fields, &refusal);
  if (out == NULL) {
    r8_raise_record(refusal);
  }
  UNPROTECT(1);
  return out;
}

static void r8_abort2(const char *name, SEXP a, SEXP b, SEXP ns);

// Calls the impl function at the address of `fn` with the elements of the
// list `args`; R8_ERROR raises an R error of the impl's message and code, and
// R8_UNWIND continues the jump that R8Api.protect
// caught. R calls it through `.Call()` on a native symbol, so the jump
// continues from a C frame.
static SEXP r8_invoke(SEXP fn, SEXP args) {
  if (TYPEOF(fn) != EXTPTRSXP || TYPEOF(args) != VECSXP) {
    r8_fail_arguments(__func__);
  }
  R8MethodFn call = (R8MethodFn) R_ExternalPtrAddrFn(fn);
  if (call == NULL) {
    // The package's library unloaded (`r8_clear_external_ptrs()`); the tag holds
    // the impl's trait, positions, method, and package (`r8_impl_fn()`).
    SEXP tag = R_ExternalPtrTag(fn);
    if (TYPEOF(tag) != STRSXP || XLENGTH(tag) != 4) {
      r8_fail_arguments(__func__);
    }
    const char *names[] = {"key_text", "tuple", "method", "pkg", ""};
    SEXP values[] = {PROTECT(Rf_ScalarString(STRING_ELT(tag, 0))),
                     PROTECT(Rf_ScalarString(STRING_ELT(tag, 1))),
                     PROTECT(Rf_ScalarString(STRING_ELT(tag, 2))),
                     PROTECT(Rf_ScalarString(STRING_ELT(tag, 3)))};
    r8_fail_c("rust_body_unregistered", names, values);
    UNPROTECT(4);
  }
  R_xlen_t n = XLENGTH(args);
  const SEXP *argv = n > 0 ? (const SEXP *) R_alloc((size_t) n, sizeof(SEXP)) : NULL;
  for (R_xlen_t i = 0; i < n; i++) {
    ((SEXP *) argv)[i] = VECTOR_ELT(args, i);
  }
  R8CallInputs inputs = {sizeof(R8CallInputs), 0, 0};
  SEXP result = R_NilValue;
  R8Error err = {{0}, {0}};
  R8Status status = r8_call_compiled(call, &inputs, argv, (size_t) n, &result, &err);
  if (status == R8_OK) {
    return result;
  }
  if (status == R8_ERROR) {
    // The condition's call is the user's call of the generic.
    r8_compiled_abort(&err, R_NilValue);
  }
  r8_fail_status(status);
  return R_NilValue;
}

void r8_pin_library(const void *address);

// The exports table of the package `pkg`, which it registered with
// R_RegisterCCallable(pkg, "r8_exports", fn), as an external pointer tagged
// `r8_exports`. R_GetCCallable() raises an error for a package that
// registered none; register_exports() reads that as no exports.
static SEXP r8_package_exports(SEXP pkg) {
  if (TYPEOF(pkg) != STRSXP || XLENGTH(pkg) != 1) {
    r8_fail_arguments(__func__);
  }
  R8ExportsFn fn = (R8ExportsFn) R_GetCCallable(CHAR(STRING_ELT(pkg, 0)), "r8_exports");
  const R8Exports *e = fn == NULL ? NULL : fn();
  if (e == NULL) {
    return R_NilValue;
  }
  r8_pin_library(e);
  return R_MakeExternalPtr((void *) e, Rf_install("r8_exports"), R_NilValue);
}

// A native symbol in the form of `getNativeSymbolInfo(...)$address`: an
// external pointer tagged `native symbol`, which `.Call()` accepts, of class
// `NativeSymbol`, which `R CMD check` (tools:::checkFF) accepts as a
// registered routine.
static SEXP native_symbol(DL_FUNC f) {
  SEXP p = PROTECT(R_MakeExternalPtrFn(f, Rf_install("native symbol"), R_NilValue));
  Rf_setAttrib(p, R_ClassSymbol, Rf_mkString("NativeSymbol"));
  UNPROTECT(1);
  return p;
}

// The value of `sym` in the frame of `env`, its promise forced, or `absent`
// for a symbol the frame does not bind (R_getVarEx()). In webR builds,
// evaluating the symbol in `env` after a test of the frame forces the promise
// the same way: extendr-ffi 0.9.0 declares R_getVarEx() and R_getVar() with
// two arguments, and wasm-ld rejects a C object that declares either with R's
// signature ("function signature mismatch").
SEXP r8_get_var(SEXP sym, SEXP env, SEXP absent) {
#ifdef __EMSCRIPTEN__
  return R_existsVarInFrame(env, sym) ? Rf_eval(sym, env) : absent;
#else
  return R_getVarEx(sym, env, FALSE, absent);
#endif
}

// The frame of a call that R8's generated code passes: the environment of `f`,
// a closure that the code makes and binds in the frame, `.r8_frame <- function()
// NULL` (R8's `frame_closure()`), or `f` itself, an environment.
static SEXP frame_of(SEXP f) {
  return TYPEOF(f) == CLOSXP ? R_ClosureEnv(f) : f;
}

// The Rust routine behind `.Call(wrap__r8_new_value, ...)`.
SEXP wrap__r8_new_value(SEXP fields, SEXP type_name, SEXP variant);

// The Rust routine that constructs a value from a constructor's call.
SEXP wrap__r8_construct_fields(SEXP fields, SEXP frame, SEXP type_name, SEXP variant);

// The Rust routine that replaces a field of a value.
SEXP wrap__r8_set_field(SEXP x, SEXP name, SEXP value);

// The Rust routine that writes cells of a table (`r8_set_cells()`).
SEXP wrap__r8_set_cells(SEXP x, SEXP i, SEXP j, SEXP value, SEXP written);

// The Rust routines of a table's read (`r8_table_get()`) and of the threads of
// a call (`r8_threads()`).
SEXP wrap__r8_table_get(SEXP x, SEXP i, SEXP j, SEXP threads, SEXP args, SEXP written);
SEXP wrap__r8_threads(SEXP n);

// Whether the running call has messages of its Rust routines, and whether a
// table function that is open collected them (conversion.rs).
int r8_conversion_pending(void);
int r8_conversion_collect(void);

// Whether R's current command has printed each of the call's changes, and the
// count of a call of them in its throttle (conversion.rs).
int r8_conversion_is_repeated(void);
void r8_conversion_count(void);
void r8_conversion_clear(void);

// The mode of the changes that a call of R8 adds, with its permissions, and
// its restoration (conversion.rs).
int r8_conversion_enter(int mode, int reorder_levels, int round_to_microsecond,
                        int convert_zones, int remove_attributes,
                        int drop_members);
void r8_conversion_leave(int state);

// The classes of the condition of a call's changes (conversion.rs).
SEXP wrap__r8_conversion_classes(void);

static SEXP r8_namespace(SEXP dispatch);

// The depth of frames beyond which a call signals its message without
// looking for its handlers: the time of R's `sys.frames()` grows with the
// square of the depth.
#define HEARD_DEPTH 40

// Whether a handler that may take a message of a call, of its changes or of
// its notes, is established above `env`, the frame of a function: a frame of
// base R's `withCallingHandlers()` or `tryCatch()`, recognized by the body of
// its function, whose handlers (`...names()`) name a class of the messages
// (`r8_conversion_classes()`); any
// global handler (`globalCallingHandlers()`); or a frame deeper than
// HEARD_DEPTH. In base R, these three functions alone establish handlers,
// which R8's `r8_hearing_check()` confirms against the running R before a
// call goes unsignaled (`count_unheard()`). A frame that establishes a
// handler counts while it lives, also inside the running handler, where R has
// set its handler aside: such a call is signaled.
static int heard(SEXP env) {
  static SEXP nframe_call = NULL, frames_call, names_call, global_call, classes;
  static SEXP sym_function, sym_wch, sym_try;
  if (nframe_call == NULL) {
    nframe_call = Rf_lang1(Rf_install("sys.nframe"));
    R_PreserveObject(nframe_call);
    frames_call = Rf_lang1(Rf_install("sys.frames"));
    R_PreserveObject(frames_call);
    names_call = Rf_lang1(Rf_install("...names"));
    R_PreserveObject(names_call);
    global_call = Rf_lang1(Rf_install("globalCallingHandlers"));
    R_PreserveObject(global_call);
    classes = wrap__r8_conversion_classes();
    R_PreserveObject(classes);
    sym_function = Rf_install("sys.function");
    sym_wch = Rf_install("withCallingHandlers");
    sym_try = Rf_install("tryCatch");
  }
  if (Rf_asInteger(Rf_eval(nframe_call, env)) > HEARD_DEPTH) {
    return 1;
  }
  SEXP frames = PROTECT(Rf_eval(frames_call, env));
  // The bodies of the functions bound in base R at the call, a traced one
  // included.
  SEXP wch = R_NilValue, tc = R_NilValue;
  int found = 0, i = 0;
  for (SEXP p = frames; p != R_NilValue && !found; p = CDR(p)) {
    i++;
    SEXP frame = CAR(p);
    if (R_ParentEnv(frame) != R_BaseNamespace) {
      continue;
    }
    if (wch == R_NilValue) {
      wch = R_ClosureBody(Rf_eval(sym_wch, R_BaseEnv));
      tc = R_ClosureBody(Rf_eval(sym_try, R_BaseEnv));
    }
    SEXP which = PROTECT(Rf_ScalarInteger(i));
    SEXP call = PROTECT(Rf_lang2(sym_function, which));
    SEXP f = Rf_eval(call, env);
    UNPROTECT(2);
    if (TYPEOF(f) != CLOSXP || (R_ClosureBody(f) != wch && R_ClosureBody(f) != tc)) {
      continue;
    }
    SEXP names = PROTECT(Rf_eval(names_call, frame));
    if (TYPEOF(names) == STRSXP) {
      for (R_xlen_t a = 0; a < XLENGTH(names) && !found; a++) {
        for (R_xlen_t b = 0; b < XLENGTH(classes) && !found; b++) {
          found = strcmp(CHAR(STRING_ELT(names, a)), CHAR(STRING_ELT(classes, b))) == 0;
        }
      }
    }
    UNPROTECT(1);
  }
  UNPROTECT(1);
  if (!found) {
    found = Rf_length(Rf_eval(global_call, R_BaseEnv)) > 0;
  }
  return found;
}

// The outcome of R8's `r8_hearing_check()`, which runs before the first call
// that `count_unheard()` would count: -1 before it, 1 when `heard()` finds the
// handlers of the running R, and 0 when it does not, after which every call
// signals its message.
static int heard_checked = -1;

// Counts the call's messages, of its changes and of its notes, in the
// throttle of R's current command without R code when the command has printed
// each of them and no handler that may take them is established above `env`
// (`heard()`), and returns whether it counted them: no handler would see the
// signals. R8's `r8_inform()` raises the messages of any other call.
static int count_unheard(SEXP env, SEXP ns) {
  if (!r8_conversion_is_repeated()) {
    return 0;
  }
  if (heard_checked < 0) {
    SEXP call = PROTECT(Rf_lang1(Rf_install("r8_hearing_check")));
    heard_checked = Rf_asLogical(Rf_eval(call, ns)) == 1;
    UNPROTECT(1);
  }
  if (!heard_checked || heard(env)) {
    return 0;
  }
  r8_conversion_count();
  return 1;
}

// Raises the messages of the call's Rust routines, of the changes that they
// made and of their notes, by R8's `r8_inform()` in the namespace `ns`, once
// they have returned, so that a handler of a message that exits by a jump
// leaves no Rust frame; a call that no handler hears is counted without R
// code (`count_unheard()`), from the frame of the function that called the
// routines. At `verbosity` 0 the messages are dropped, neither signaled nor
// counted; at any other, a table function that runs the call collects them for
// its own message (`r8_conversion_collect()`). Each caller first asks whether the call has messages
// (`r8_conversion_pending()`), so that a call without them, R8's common case,
// forces no verbosity.
static void r8_inform_pending(SEXP ns, int verbosity) {
  if (verbosity == 0) {
    r8_conversion_clear();
    return;
  }
  if (r8_conversion_collect()) {
    return;
  }
  if (!count_unheard(r8_current_frame(), ns)) {
    SEXP level = PROTECT(Rf_ScalarInteger(verbosity));
    SEXP call = PROTECT(Rf_lang2(Rf_install("r8_inform"), level));
    Rf_eval(call, ns);
    UNPROTECT(2);
  }
}

// Raises the messages of the call's Rust routines where it has any, by
// `r8_inform_pending()`. A macro, so that `ns` and `v`, the verbosity, are
// evaluated only for a call with messages: `r8_namespace()` finds the
// namespace by R code, and `frame_verbosity()` forces the frame's
// `verbosity`, which only a call with messages may force.
#define R8_INFORM(ns, v) do { if (r8_conversion_pending()) r8_inform_pending((ns), (v)); } while (0)

int r8_signature_forces(SEXP key, SEXP sym);

// The verbosity of a call of the typed function or generic `key` whose frame
// is `env`: the stored value of its parameter `verbosity`, which the check has
// converted and the declaration requires to be a count (`param_verbosity`),
// and 1 for a function without one.
static int frame_verbosity(SEXP key, SEXP env) {
  static SEXP sym = NULL;
  if (sym == NULL) {
    sym = Rf_install("verbosity");
  }
  if (TYPEOF(key) != SYMSXP || TYPEOF(env) != ENVSXP || !r8_signature_forces(key, sym)) {
    return 1;
  }
  SEXP v = r8_get_var(sym, env, R_NilValue);
  if (TYPEOF(v) == INTSXP && XLENGTH(v) == 1 && INTEGER(v)[0] != NA_INTEGER) {
    return INTEGER(v)[0];
  }
  if (TYPEOF(v) == REALSXP && XLENGTH(v) == 1 && R_FINITE(REAL(v)[0])) {
    return (int) REAL(v)[0];
  }
  return 1;
}

// Whether a handler that may take the message of a call's changes is
// established above `env` (`heard()`), for R8's `r8_hearing_check()` and its
// tests.
static SEXP r8_c_heard(SEXP env) {
  return Rf_ScalarLogical(heard(env));
}

// A flag of R8's arguments, one logical value that is not `NA`, as R's
// `isTRUE()` and `isFALSE()` take it: 1 or 0, and -1 for any other object.
static int flag_of(SEXP x) {
  if (TYPEOF(x) != LGLSXP || XLENGTH(x) != 1) {
    return -1;
  }
  int v = LOGICAL(x)[0];
  return v == NA_LOGICAL ? -1 : v != 0;
}

// The argument `verbosity`, one whole number from 0 of a vector without a
// class: its value, and -1 for any other object.
static int verbosity_of(SEXP x) {
  if (Rf_isObject(x) || XLENGTH(x) != 1) {
    return -1;
  }
  if (TYPEOF(x) == INTSXP) {
    int v = INTEGER(x)[0];
    return v == NA_INTEGER || v < 0 ? -1 : v;
  }
  if (TYPEOF(x) == REALSXP) {
    double v = REAL(x)[0];
    return R_FINITE(v) && v >= 0 && v <= INT_MAX && v == (int) v ? (int) v : -1;
  }
  return -1;
}

// The flag `x`, the argument `name` of the calling function: `flag_of()`, and
// for any other object the value of R8's `check_flag()`, which refuses it or
// reads it.
static int checked_flag(SEXP x, const char *name) {
  int v = flag_of(x);
  if (v >= 0) {
    return v;
  }
  SEXP arg = PROTECT(Rf_mkString(name));
  SEXP call = PROTECT(Rf_lang3(Rf_install("check_flag"), x, arg));
  v = Rf_asLogical(Rf_eval(call, r8_namespace(R_NilValue))) == 1;
  UNPROTECT(2);
  return v;
}

// The count `x`, the argument `verbosity` of the calling function:
// `verbosity_of()`, and for any other object the value of R8's
// `verbosity_of()`, which refuses it or reads it.
static int checked_verbosity(SEXP x) {
  int v = verbosity_of(x);
  if (v >= 0) {
    return v;
  }
  SEXP call = PROTECT(Rf_lang2(Rf_install("verbosity_of"), x));
  v = Rf_asInteger(Rf_eval(call, r8_namespace(R_NilValue)));
  UNPROTECT(1);
  return v;
}

// Enters the mode of the changes that the calling function of R8 adds while
// it runs, and returns the state before, which `r8_c_leave()` restores on
// exit (`r8_conversion_enter()` in conversion.rs). At `verbosity` 0 its
// routines add no change, so that nothing is signaled, printed, or counted
// (mode 2); a function whose purpose is conversion and that names its target
// type (`explicit`) adds only the changes that a permission argument asked
// for (mode 1); any other adds every change (mode 0). The permissions
// `reorder_levels`, `round_to_microsecond`, `convert_zones`,
// `remove_attributes`, and `drop_members` hold for the validation of its
// routines while the mode holds; where `explicit` is NULL, the function's own
// routines hold none, and a function that it calls enters them. The arguments
// are checked as the call's own,
// before the mode is entered: a count of a vector without a class and flags
// here, and any other object by R8's `verbosity_of()` and `check_flag()`, which
// refuse it or read it.
static SEXP r8_c_enter(SEXP verbosity, SEXP explicit_, SEXP reorder_levels,
                       SEXP round_to_microsecond, SEXP convert_zones,
                       SEXP remove_attributes, SEXP drop_members) {
  int v = checked_verbosity(verbosity);
  int own = explicit_ != R_NilValue;
  int e = own && checked_flag(explicit_, "explicit");
  int f0 = checked_flag(reorder_levels, "reorder_levels");
  int f1 = checked_flag(round_to_microsecond, "round_to_microsecond");
  int f2 = checked_flag(convert_zones, "convert_zones");
  int f3 = checked_flag(remove_attributes, "remove_attributes");
  int f4 = checked_flag(drop_members, "drop_members");
  int mode = v == 0 ? 2 : (e ? 1 : 0);
  return Rf_ScalarInteger(r8_conversion_enter(mode, own && f0, own && f1, own && f2,
                                              own && f3, own && f4));
}

// Restores the state that `r8_c_enter()` returned.
static SEXP r8_c_leave(SEXP state) {
  r8_conversion_leave(Rf_asInteger(state));
  return R_NilValue;
}

// Raises the message of the changes that the calling function of R8 made, at
// its `verbosity`, read as `r8_c_enter()` reads it (`r8_inform_pending()`).
// A call without changes, R8's common case, returns before it reads the
// verbosity.
static SEXP r8_c_inform(SEXP verbosity) {
  R8_INFORM(r8_namespace(R_NilValue), checked_verbosity(verbosity));
  return R_NilValue;
}

// Replaces the field `name` of the R8 value `x` with `value`, as the method of
// `$<-` (`op` "$") and of `[[<-` (`op` "[["): returns the new value, after the
// message of the changes of its stored form. The write runs once: a refusal,
// and an `x` that is not an R8 value, are signaled by R8's `refuse_field()`
// from its result, with `op`.
static SEXP r8_c_set(SEXP x, SEXP name, SEXP value, SEXP op) {
  SEXP res =
      PROTECT(r8_value_id(x) != R_NilValue ? wrap__r8_set_field(x, name, value) : R_NilValue);
  if (r8_value_id(res) != R_NilValue) {
    R8_INFORM(r8_namespace(R_NilValue), 1);
    UNPROTECT(1);
    return res;
  }
  // Each argument quoted, so that a symbol or a call given as a value is
  // passed as it is.
  SEXP call = PROTECT(Rf_lang6(Rf_install("refuse_field"), R_NilValue, R_NilValue, R_NilValue,
                               R_NilValue, R_NilValue));
  SEXP args[5] = {x, name, value, op, res};
  SEXP a = CDR(call);
  for (int i = 0; i < 5; i++, a = CDR(a)) {
    SETCAR(a, Rf_lang2(R_QuoteSymbol, args[i]));
  }
  SEXP out = Rf_eval(call, r8_namespace(R_NilValue));
  UNPROTECT(2);
  return out;
}

// Whether `x` is a value of another declaration than the registered one, or one
// that no codec has checked, or a list without a class that holds one, within
// `levels` lists.
static int holds_other(SEXP x, int levels) {
  SEXP id = r8_value_id(x);
  if (id != R_NilValue) {
    return !r8_identity_current(id);
  }
  if (TYPEOF(x) == VECSXP && !ALTREP(x) && !Rf_isObject(x) && levels > 0) {
    R_xlen_t n = XLENGTH(x);
    for (R_xlen_t i = 0; i < n; i++) {
      if (holds_other(VECTOR_ELT(x, i), levels - 1)) {
        return 1;
      }
    }
  }
  return 0;
}

// Whether the argument `sym` of the frame `env` is missing, as `missing()`
// reads it, where `test` is the call `missing(.)`. From R 4.6, an argument
// bound to a value, or to a promise of a constant or of a call, is read
// without an evaluation; a promise of a symbol, whose argument may be missing
// where the symbol is bound, is read by `missing()`.
static int is_missing(SEXP test, SEXP sym, SEXP env) {
#if R_VERSION >= R_Version(4, 6, 0)
  SEXP e = R_NilValue;
  switch (R_GetBindingType(sym, env)) {
  case R_BindingTypeMissing:
    return 1;
  case R_BindingTypeValue:
    return 0;
  case R_BindingTypeDelayed:
    e = R_DelayedBindingExpression(sym, env);
    break;
  case R_BindingTypeForced:
    e = R_ForcedBindingExpression(sym, env);
    break;
  default:
    e = sym;
  }
  if (TYPEOF(e) != SYMSXP && TYPEOF(e) != PROMSXP) {
    return 0;
  }
#endif
  SETCADR(test, sym);
  return Rf_asLogical(Rf_eval(test, env)) == 1;
}

// Puts the value `v` of the field `sym` at position `i` of `fields`. A default
// that is a value, made when the package of the constructor was installed, is
// built from the registered declarations: the field of an optional argument
// not supplied whose value holds another declaration's value stays NULL.
static void put_field(SEXP test, SEXP sym, SEXP env, SEXP fields, R_xlen_t i, SEXP v,
                      int required) {
  SET_VECTOR_ELT(fields, i, v);
  if (!required && holds_other(v, 100)) {
    SETCADR(test, sym);
    if (Rf_asLogical(Rf_eval(test, env)) == 1) {
      SET_VECTOR_ELT(fields, i, R_NilValue);
    }
  }
}

#if R_VERSION >= R_Version(4, 6, 0)
// The number of fields from which r8_construct_frame() reads its frame in one
// pass (read_frame_once()); below it, each field is read by a lookup, which
// scans the frame from its head. The pass costs about 9 µs more at 10 fields
// and less from 100 fields, on the Apple M1 Pro (bench/construct.R).
static R_xlen_t frame_pass_fields = 100;

// Set by a test (`.r8_native[["frame_pass"]]`): the pass's check of the
// frame's names fails, so that the per-field path reads the fields.
static int frame_pass_mismatch = 0;

static SEXP frame_pass_body(void *call) {
  return Rf_eval((SEXP) call, R_BaseEnv);
}

static SEXP frame_pass_handler(SEXP cond, void *caught) {
  *(int *) caught = 1;
  return cond;
}

// Reads the fields of the constructor's frame `env` in one pass, through
// `as.list.environment(env, TRUE)`, which forces each promise with R's own
// evaluation in the frame's order: the locals, then the formals in their order,
// which is the declaration's. Returns 1 when `fields` holds the fields, and 0
// where r8_construct_frame() reads them field by field: the frame's names past
// its locals are not `names`, or a required argument is a missing argument
// passed through. The per-field path forces no promise again: a forced promise
// keeps its value.
//
// The pass catches R's error of class `missingArgError` alone, so that every
// other error propagates as R raised it, once. That error also comes from a
// call within an argument that reads its own missing argument: the first field
// whose promise is still unforced, the one that failed, is a missing argument
// passed through when `missing()` holds for it, and otherwise the condition is
// signaled again, without a second evaluation. An argument not supplied is the
// empty symbol, which `missing()` confirms, since a promise whose value is the
// empty symbol gives the same element. Each element is cleared once read, so
// that the list adds no reference to a field's value, which R would count as
// shared and copy at a later write.
static int read_frame_once(SEXP test, SEXP env, SEXP names, SEXP required, SEXP fields) {
  static SEXP as_list = NULL;
  static SEXP stop = NULL;
  static SEXP classes = NULL;
  static SEXP all_names_arg = NULL;
  if (as_list == NULL) {
    as_list = Rf_findFun(Rf_install("as.list.environment"), R_BaseEnv);
    R_PreserveObject(as_list);
    stop = Rf_findFun(Rf_install("stop"), R_BaseEnv);
    R_PreserveObject(stop);
    classes = Rf_mkString("missingArgError");
    R_PreserveObject(classes);
    all_names_arg = Rf_ScalarLogical(1);
    R_PreserveObject(all_names_arg);
  }
  R_xlen_t n = XLENGTH(names);
  SEXP call = PROTECT(Rf_lang3(as_list, env, all_names_arg));
  int caught = 0;
  SEXP all = PROTECT(R_tryCatch(frame_pass_body, call, classes, frame_pass_handler, &caught,
                                NULL, NULL));
  if (caught) {
    for (R_xlen_t i = 0; i < n; i++) {
      SEXP sym = Rf_installChar(STRING_ELT(names, i));
      if (R_GetBindingType(sym, env) == R_BindingTypeDelayed) {
        if (LOGICAL(required)[i] == 1 && is_missing(test, sym, env)) {
          UNPROTECT(2);
          return 0;
        }
        break;
      }
    }
    SEXP again = PROTECT(Rf_lang2(stop, all));
    Rf_eval(again, R_BaseEnv);
    UNPROTECT(1);
  }
  SEXP all_names = Rf_getAttrib(all, R_NamesSymbol);
  R_xlen_t k = XLENGTH(all) - n;
  if (k < 0 || frame_pass_mismatch) {
    UNPROTECT(2);
    return 0;
  }
  for (R_xlen_t i = 0; i < n; i++) {
    if (STRING_ELT(all_names, k + i) != STRING_ELT(names, i)) {
      UNPROTECT(2);
      return 0;
    }
  }
  for (R_xlen_t i = 0; i < n; i++) {
    SEXP sym = Rf_installChar(STRING_ELT(names, i));
    SEXP v = VECTOR_ELT(all, k + i);
    SET_VECTOR_ELT(all, k + i, R_NilValue);
    int required_i = LOGICAL(required)[i] == 1;
    if (v == R_MissingArg && required_i && is_missing(test, sym, env)) {
      continue;
    }
    put_field(test, sym, env, fields, i, v, required_i);
  }
  UNPROTECT(2);
  return 1;
}
#endif

// The test hook of read_frame_once(): sets the number of fields from which
// construction reads its frame in one pass, when `fields` is not NA, and
// whether the pass's check of names fails, and returns the number before the
// call; NA where R is older than 4.6, whose construction reads each field.
static SEXP r8_frame_pass(SEXP fields, SEXP mismatch) {
#if R_VERSION >= R_Version(4, 6, 0)
  SEXP out = Rf_ScalarReal((double) frame_pass_fields);
  double f = Rf_asReal(fields);
  if (!ISNAN(f)) {
    frame_pass_fields = (R_xlen_t) f;
  }
  frame_pass_mismatch = Rf_asLogical(mismatch) == 1;
  return out;
#else
  return Rf_ScalarReal(NA_REAL);
#endif
}

// Constructs a value from a constructor's frame. Each field, named in
// `names` in declaration order, is its value in `env`, its promise forced
// with R's own evaluation, so an error raised while forcing propagates as R
// raised it, and a formal's default (a field's declared default) applies to
// an argument not supplied. A field whose formal has no default (`required`)
// is NULL when `missing()` holds for it, an argument not supplied or a
// missing argument passed through, which construction reports as missing.
// From `frame_pass_fields` fields, on R 4.6 and later, the frame is read in one
// pass (read_frame_once()), whose cost is linear in the fields; each lookup of
// the per-field path scans the frame, a cost quadratic in the fields.
// The forcing runs in C frames, before any Rust frame exists, and the fields
// go to the Rust constructor as one list, in the order of the declaration,
// with the frame, through which it reads the constructor's formals; the
// message of the changes that the fields' stored forms make is raised once it
// has returned.
static SEXP r8_construct_frame(SEXP env, SEXP names, SEXP required, SEXP type_name,
                               SEXP variant) {
  // One `missing(.)` call, kept for the session, its argument set per field.
  // It holds base's `missing()` itself, which its evaluation does not look up.
  static SEXP test = NULL;
  if (test == NULL) {
    test = Rf_lang2(Rf_findFun(Rf_install("missing"), R_BaseEnv), R_NilValue);
    R_PreserveObject(test);
  }
  env = frame_of(env);
  if (TYPEOF(env) != ENVSXP || TYPEOF(names) != STRSXP || TYPEOF(required) != LGLSXP ||
      XLENGTH(required) != XLENGTH(names)) {
    r8_fail_arguments(__func__);
  }
  R_xlen_t n = Rf_xlength(names);
  SEXP fields = PROTECT(Rf_allocVector(VECSXP, n));
  int read = 0;
#if R_VERSION >= R_Version(4, 6, 0)
  if (n >= frame_pass_fields) {
    read = read_frame_once(test, env, names, required, fields);
  }
#endif
  int through = 0;
  for (R_xlen_t i = 0; !read && i < n; i++) {
    SEXP sym = Rf_installChar(STRING_ELT(names, i));
    int absent = 0;
    if (LOGICAL(required)[i] == 1) {
      absent = is_missing(test, sym, env);
#if R_VERSION >= R_Version(4, 6, 0)
      through = through || (absent && R_GetBindingType(sym, env) != R_BindingTypeMissing);
#endif
    }
    if (!absent) {
      put_field(test, sym, env, fields, i, r8_get_var(sym, env, R_NilValue),
                LOGICAL(required)[i] == 1);
    }
  }
  Rf_setAttrib(fields, R_NamesSymbol, names);
  SEXP out = PROTECT(wrap__r8_construct_fields(fields, env, type_name, variant));
  // A missing argument passed through, whose promise R8's refusal leaves
  // unforced (`handle_construct_problems()`).
  if (through && Rf_inherits(out, "r8_problems")) {
    Rf_setAttrib(out, Rf_install("r8_passed_through"), Rf_ScalarLogical(1));
  }
  // The refusal of a Rust-stored type's codec, which R's `unwrap()` raises; a
  // value, read first, has an identity.
  if (r8_value_id(out) == R_NilValue && Rf_inherits(out, "r8_refused")) {
    SEXP call = PROTECT(Rf_lang2(Rf_install("unwrap"), out));
    Rf_eval(call, r8_namespace(R_NilValue));
    UNPROTECT(1);
  }
  R8_INFORM(r8_namespace(R_NilValue), 1);
  UNPROTECT(2);
  return out;
}

// Writes the text `c` with its length into the key `buf` of `size` bytes, at
// `at`; gives the end, or 0 where the key does not hold it.
static size_t key_text(char *buf, size_t size, size_t at, const char *c) {
  size_t len = strlen(c);
  // Three digits, the colon, and the final zero.
  if (len > 999 || at + len + 5 > size) {
    return 0;
  }
  if (len >= 100) {
    buf[at++] = (char) ('0' + len / 100);
  }
  if (len >= 10) {
    buf[at++] = (char) ('0' + len / 10 % 10);
  }
  buf[at++] = (char) ('0' + len % 10);
  buf[at++] = ':';
  memcpy(buf + at, c, len);
  return at + len;
}

// The key of a value in a dispatch index, which determines the value's chain
// in a position: the type of a value of R8, of the registered declaration; for
// another object with a class
// attribute, `class:` and each class as its length in bytes, `:`, and its text,
// such as `class:3:fit2:lm`, followed for an S4 object by `@` and the class's
// package in the same form; for an object without one, `type:`, `matrix:`, or
// `array:` by its `dim` attribute, and its `typeof()`, from a table of
// installed symbols. Returns R_NilValue for a language
// object, whose class depends on its head, for a key longer than 255 bytes, and
// for a value of another declaration than the registered one, and for one that no
// codec has checked, which `resolve_method()` checks at the value's first dispatch:
// such values are not cached.
static SEXP dispatch_key(SEXP x) {
  static SEXP package_sym = NULL;
  static SEXP implicit[3][32];
  if (package_sym == NULL) {
    package_sym = Rf_install("package");
    const char *prefix[3] = {"type:", "matrix:", "array:"};
    // The types of objects that reach a generic without a class attribute.
    const SEXPTYPE types[] = {NILSXP,     SYMSXP,  LISTSXP,    CLOSXP,
                              ENVSXP,     SPECIALSXP, BUILTINSXP, LGLSXP,
                              INTSXP,     REALSXP, CPLXSXP,    STRSXP,
                              VECSXP,     EXPRSXP, EXTPTRSXP,  WEAKREFSXP,
                              RAWSXP};
    char buf[64];
    for (int d = 0; d < 3; d++) {
      for (int t = 0; t < 32; t++) {
        implicit[d][t] = R_NilValue;
      }
      for (size_t k = 0; k < sizeof types / sizeof types[0]; k++) {
        snprintf(buf, sizeof buf, "%s%s", prefix[d], Rf_type2char(types[k]));
        implicit[d][types[k]] = Rf_install(buf);
      }
    }
  }
  SEXP type = r8_c_type(x);
  if (type != R_NilValue) {
    return r8_identity_current(r8_value_id(x)) ? Rf_installTrChar(STRING_ELT(type, 0))
                                               : R_NilValue;
  }
  SEXP cls = Rf_getAttrib(x, R_ClassSymbol);
  if (TYPEOF(cls) == STRSXP && XLENGTH(cls) >= 1) {
    char buf[256];
    size_t at = 6;
    memcpy(buf, "class:", 6);
    R_xlen_t n = XLENGTH(cls);
    for (R_xlen_t i = 0; i < n; i++) {
      at = key_text(buf, sizeof buf, at, Rf_translateCharUTF8(STRING_ELT(cls, i)));
      if (at == 0) {
        return R_NilValue;
      }
    }
    if (Rf_isS4(x)) {
      SEXP pkg = Rf_getAttrib(cls, package_sym);
      buf[at++] = '@';
      at = key_text(buf, sizeof buf, at,
                    TYPEOF(pkg) == STRSXP && XLENGTH(pkg) == 1
                      ? Rf_translateCharUTF8(STRING_ELT(pkg, 0))
                      : "");
      if (at == 0) {
        return R_NilValue;
      }
    }
    buf[at] = '\0';
    return Rf_install(buf);
  }
  if (TYPEOF(x) == LANGSXP) {
    return R_NilValue;
  }
  SEXP dim = Rf_getAttrib(x, R_DimSymbol);
  int d = dim == R_NilValue ? 0 : (XLENGTH(dim) == 2 ? 1 : 2);
  return TYPEOF(x) < 32 ? implicit[d][TYPEOF(x)] : R_NilValue;
}

// `dispatch_key()` for R, which fills the index: a string, or NULL.
static SEXP r8_key(SEXP x) {
  SEXP key = dispatch_key(x);
  return key == R_NilValue ? key : Rf_ScalarString(PRINTNAME(key));
}

// `r8_c_caches_current()` and `r8_c_dispatch_generation()` for R, which reads
// them at every call that its dispatch cache does not serve.
static SEXP r8_current(void) {
  return Rf_ScalarLogical(r8_c_caches_current());
}

static SEXP r8_generation(void) {
  return Rf_ScalarReal(r8_c_dispatch_generation());
}

// The symbol of position `i` in the dispatch cache: element `i` of the keys
// themselves, a character vector, or the key of element `i` of a list of values.
static SEXP key_at(SEXP args, R_xlen_t i) {
  return TYPEOF(args) == STRSXP ? Rf_installTrChar(STRING_ELT(args, i))
                                : dispatch_key(VECTOR_ELT(args, i));
}

// Stores `impl`, found at `generation`, in `dispatch` (`.r8_dispatch`) under the
// method's `key` and the keys of `args` (`key_at()`): one environment per
// position, the impl at the last. FALSE where the cache first has to be emptied.
// Stores nothing where a value has no key, or where the registry changed since
// `generation`.
static SEXP r8_store(SEXP dispatch, SEXP key, SEXP args, SEXP impl, SEXP generation) {
  if (TYPEOF(dispatch) != ENVSXP || TYPEOF(key) != STRSXP || XLENGTH(key) != 1 ||
      (TYPEOF(args) != VECSXP && TYPEOF(args) != STRSXP)) {
    r8_fail_arguments(__func__);
  }
  if (!r8_c_caches_current()) {
    return Rf_ScalarLogical(FALSE);
  }
  R_xlen_t n = XLENGTH(args);
  int stores = Rf_asReal(generation) == r8_c_dispatch_generation();
  for (R_xlen_t i = 0; stores && i < n; i++) {
    stores = key_at(args, i) != R_NilValue;
  }
  if (!stores) {
    return Rf_ScalarLogical(TRUE);
  }
  SEXP node = dispatch, sym = Rf_installTrChar(STRING_ELT(key, 0));
  for (R_xlen_t i = 0; i < n; i++) {
    SEXP next = r8_get_var(sym, node, R_NilValue);
    if (TYPEOF(next) != ENVSXP) {
      next = PROTECT(R_NewEnv(R_EmptyEnv, TRUE, 29));
      Rf_defineVar(sym, next, node);
      UNPROTECT(1);
    }
    node = next;
    sym = key_at(args, i);
  }
  Rf_defineVar(sym, impl, node);
  return Rf_ScalarLogical(TRUE);
}

// A value as an argument of a call that C evaluates: evaluation would look a
// symbol up and run a language object, so each is quoted.
static SEXP quoted(SEXP x) {
  return TYPEOF(x) == SYMSXP || TYPEOF(x) == LANGSXP ? Rf_lang2(Rf_install("quote"), x) : x;
}

// R8's namespace, which `.onLoad` stores at each load (`r8_c_namespace()`),
// so that C reads it without evaluating R code; NULL until the first load.
static SEXP r8_ns = NULL;

// R8's namespace: the parent of `.r8_dispatch`, which a reload replaces, and
// otherwise the namespace that `.onLoad` stored, since a typed function passes
// no dispatch cache.
static SEXP r8_namespace(SEXP dispatch) {
  return TYPEOF(dispatch) == ENVSXP ? R_ParentEnv(dispatch) : r8_ns;
}

// The impl of the trait method `key`, a symbol "Trait|method", for the
// values `args[0..n]` of its dispatched arguments: from the method's index in
// `dispatch` (`.r8_dispatch`), one environment per position keyed by
// `dispatch_key()`, the impl at the last, where the index holds what the
// generation of dispatch gives (`r8_c_caches_current()`); on a miss, R8's
// `dispatch_select(key, trait_name, method, ...)`, called in the namespace
// that is `dispatch`'s parent, finds the impl, stores it in the index, and
// returns it, or raises the dispatch error. The routine keeps no SEXP beyond
// installed symbols.
static SEXP find_n(SEXP *args, int n, SEXP key, SEXP dispatch) {
  if (TYPEOF(key) != SYMSXP || TYPEOF(dispatch) != ENVSXP ||
      strchr(CHAR(PRINTNAME(key)), '|') == NULL) {
    r8_fail_arguments(__func__);
  }
  static SEXP select_sym = NULL;
  if (select_sym == NULL) {
    select_sym = Rf_install("dispatch_select");
  }
  SEXP node = r8_c_caches_current() ? r8_get_var(key, dispatch, R_NilValue) : R_NilValue;
  for (int i = 0; i < n && TYPEOF(node) == ENVSXP; i++) {
    SEXP k = dispatch_key(args[i]);
    node = k == R_NilValue ? R_NilValue : r8_get_var(k, node, R_NilValue);
  }
  if (TYPEOF(node) == CLOSXP) {
    return node;
  }
  SEXP ns = r8_namespace(dispatch);
  // "Trait|method": a qualified trait name holds no '|'.
  const char *text = CHAR(PRINTNAME(key));
  const char *bar = strchr(text, '|');
  SEXP call = PROTECT(Rf_allocVector(LANGSXP, n + 4));
  SETCAR(call, select_sym);
  SEXP cell = CDR(call);
  SETCAR(cell, Rf_ScalarString(PRINTNAME(key)));
  cell = CDR(cell);
  SEXP trait_name = PROTECT(Rf_mkCharLenCE(text, (int) (bar - text), CE_UTF8));
  SETCAR(cell, Rf_ScalarString(trait_name));
  cell = CDR(cell);
  SETCAR(cell, Rf_mkString(bar + 1));
  for (int i = 0; i < n; i++) {
    cell = CDR(cell);
    SETCAR(cell, quoted(args[i]));
  }
  SEXP impl = Rf_eval(call, ns);
  UNPROTECT(2);
  return impl;
}

static SEXP r8_find(SEXP x, SEXP key, SEXP dispatch) {
  SEXP args[1] = {x};
  return find_n(args, 1, key, dispatch);
}

static SEXP r8_find2(SEXP x, SEXP y, SEXP key, SEXP dispatch) {
  SEXP args[2] = {x, y};
  return find_n(args, 2, key, dispatch);
}

static SEXP r8_find3(SEXP x, SEXP y, SEXP z, SEXP key, SEXP dispatch) {
  SEXP args[3] = {x, y, z};
  return find_n(args, 3, key, dispatch);
}

// The tests of a typed method's arguments and result (signature.rs), which
// neither allocate R memory nor raise an R error, and the Rust routines
// behind `.Call(wrap__r8_check_args, ...)` and `.Call(wrap__r8_check_result,
// ...)`, which validate what a test does not pass. The outcomes are the
// constants of signature.rs.
enum { R8_PASS = 0, R8_CHECK = 1, R8_TO_INTEGER = 2, R8_TO_DOUBLE = 3, R8_SELF = 4,
       R8_REDECLARED = -2 };
int r8_signature_forced_params(SEXP key, SEXP digest, SEXP *out, int *columns_of,
                               int *required, int capacity, int *ensures);
SEXP wrap__r8_argument_missing(SEXP key, SEXP name);
int r8_signature_test(SEXP key, const SEXP *symbols, const SEXP *values, int n,
                      int *outcomes, int *dispatched, int *n_dispatched);
int r8_signature_result(SEXP key, SEXP tuple, SEXP value, SEXP digest);
void r8_signature_note(SEXP key, int at, SEXP tuple, SEXP value);
void r8_note_variable(SEXP key, SEXP parameter, SEXP name, SEXP x, SEXP table);
SEXP wrap__r8_check_args(SEXP key, SEXP values);
SEXP wrap__r8_check_result(SEXP key, SEXP tuple, SEXP value);

// The value `x` of a test's outcome: `x`, or its conversion.
static SEXP converted(SEXP x, int outcome) {
  switch (outcome) {
  case R8_TO_INTEGER:
    return Rf_ScalarInteger((int) REAL(x)[0]);
  case R8_TO_DOUBLE:
    return Rf_ScalarReal((double) INTEGER(x)[0]);
  default:
    return x;
  }
}

static int is_problems(SEXP x) {
  return TYPEOF(x) == VECSXP && Rf_inherits(x, "r8_problems");
}

// Calls R8's function `name` with two values; it raises an R error.
static void r8_abort2(const char *name, SEXP a, SEXP b, SEXP ns) {
  a = PROTECT(quoted(a));
  b = PROTECT(quoted(b));
  SEXP call = PROTECT(Rf_lang3(Rf_install(name), a, b));
  Rf_eval(call, ns);
  UNPROTECT(3);
}

// Calls R8's function `name` with three values; it raises an R error.
static void r8_abort3(const char *name, SEXP a, SEXP b, SEXP c, SEXP ns) {
  a = PROTECT(quoted(a));
  b = PROTECT(quoted(b));
  c = PROTECT(quoted(c));
  SEXP call = PROTECT(Rf_lang4(Rf_install(name), a, b, c));
  Rf_eval(call, ns);
  UNPROTECT(4);
}

// The Rust routine of R8's messages (`r8_message()`, `errors.rs`).
SEXP wrap__r8_message(SEXP key, SEXP facts, SEXP severity);

// Raises the record of R8's message `key`, which the core words from the facts
// `values`, named by `names`, an array that ends with "" (`r8_message()`), as
// R8's R code raises it (`r8_raise()`); the caller protects each value.
void r8_fail_c(const char *key, const char **names, const SEXP *values) {
  SEXP facts = PROTECT(Rf_mkNamed(VECSXP, names));
  for (R_xlen_t i = 0; i < XLENGTH(facts); i++) {
    SET_VECTOR_ELT(facts, i, values[i]);
  }
  SEXP k = PROTECT(Rf_mkString(key));
  SEXP record = PROTECT(wrap__r8_message(k, facts, PROTECT(Rf_mkString("error"))));
  r8_abort2("r8_raise", record, PROTECT(Rf_allocVector(VECSXP, 0)), r8_namespace(R_NilValue));
  UNPROTECT(5);
}

// Raises `record`, a record of the core that the binding returned, as R8's R
// code raises it (`r8_raise()`).
void r8_raise_record(SEXP record) {
  PROTECT(record);
  r8_abort2("r8_raise", record, PROTECT(Rf_allocVector(VECSXP, 0)), r8_namespace(R_NilValue));
  UNPROTECT(2);
}

// Raises the error `err` that compiled code returned with R8_ERROR: the
// core's record of it (`r8_compiled_record()`), raised by `r8_raise()`; R8's
// namespace is that of the dispatch cache `dispatch`, or the registry's for
// R_NilValue (`r8_namespace()`).
void r8_compiled_abort(R8Error *err, SEXP dispatch) {
  SEXP record = PROTECT(r8_compiled_record(err));
  r8_abort2("r8_raise", record, PROTECT(Rf_allocVector(VECSXP, 0)), r8_namespace(dispatch));
  UNPROTECT(2);
}

// Raises the failure of the check of the arguments that R8's own code gives
// its C function `function`, such as a `.Call()` of a routine of
// `r8_native_symbols()` with arguments of other types (`internal_c_arguments`).
void r8_fail_arguments(const char *function) {
  const char *names[] = {"c_function", ""};
  SEXP values[] = {PROTECT(Rf_mkString(function))};
  r8_fail_c("internal_c_arguments", names, values);
  UNPROTECT(1);
}

// Raises the failure of the check of the status `status` that a package's
// compiled code returned: R8_UNWIND without a jump that R8Api.protect caught
// (`internal_unwound`), or a status that is none of `R8Status`'s
// (`internal_status`).
static void r8_fail_status(R8Status status) {
  const char *names[] = {status == R8_UNWIND ? "" : "status", ""};
  SEXP values[] = {PROTECT(Rf_ScalarInteger((int) status))};
  r8_fail_c(status == R8_UNWIND ? "internal_unwound" : "internal_status", names, values);
  UNPROTECT(1);
}

// Refuses a call of the method or function `key` whose frame `env` binds its
// parameter `sym`, where `required`, to the missing argument: a parameter
// without a default whose argument the call does not give. The core words the
// refusal (`call_argument_missing`). A promise of the missing argument of
// another frame is not one: forcing it raises R's error, which names that
// frame's parameter. A parameter with a default takes no lookup.
static void refuse_missing(int required, SEXP key, SEXP sym, SEXP env, SEXP dispatch) {
#if R_VERSION >= R_Version(4, 6, 0)
  if (!required || R_GetBindingType(sym, env) != R_BindingTypeMissing) {
#else
  if (!required || Rf_findVarInFrame(env, sym) != R_MissingArg) {
#endif
    return;
  }
  SEXP name = PROTECT(Rf_ScalarString(PRINTNAME(sym)));
  SEXP record = PROTECT(wrap__r8_argument_missing(key, name));
  r8_abort2("r8_raise", record, PROTECT(Rf_allocVector(VECSXP, 0)), r8_namespace(dispatch));
  UNPROTECT(3);
}

// The parameters a call forces that fit on the C stack.
#define R8_FORCED 32

// The arguments that a call of a compiled body takes: the symbols of its `n`
// parameters in the order of the formals, the list `args` of their values,
// protected by the caller, and for each whether the check of the call wrote it;
// and whether the function has guarantees, which the check writes.
typedef struct {
  const SEXP *params;
  int n;
  SEXP args;
  int *written;
  int ensures;
} R8Taken;

// Writes the value `v` of the forced parameter `sym` to the arguments `taken`,
// where `from` is the place after the last one written.
static int take(R8Taken *taken, int from, SEXP sym, SEXP v) {
  for (int j = from; j < taken->n; j++) {
    if (taken->params[j] == sym) {
      SET_VECTOR_ELT(taken->args, j, v);
      taken->written[j] = 1;
      return j + 1;
    }
  }
  return from;
}

// The argument `sym` of the frame `env` that names the columns of `table`, a
// parameter declared with `columns_of` or an index of `x[i, j]` and
// `x[i, j] <- value`, as it forces it, and the function of R8 that a calling
// handler evaluates in `ns` for an error raised while it forces it. `expr` is
// the argument's expression, `NULL` for a parameter whose expression the handler
// reads. For a parameter, `key` is the key of its method or function, and the
// function is `argument_hint()`. For an index, `key` is `NULL`, the function is
// `columns_hint()`, and `form` is "rule" for an index of rows or, for an index
// of columns of a read, "list" or "matrix".
typedef struct {
  SEXP sym, env, expr, table, key, ns;
  const char *form;
} R8Naming;

static SEXP naming_forced(void *data) {
  R8Naming *h = (R8Naming *) data;
  return r8_get_var(h->sym, h->env, R_MissingArg);
}

static int names_a_column(SEXP e, SEXP names);

// The handler of an error raised while an argument is forced. The names of the
// table are scanned for the symbols of the argument's expression, on this path
// alone, and `argument_hint()` or `columns_hint()` decides whether the error is
// of a column's name. Where no symbol is a column, or where that function
// returns, R raises its own error; an error of R8's own passes without the scan.
// The function takes the frame `env` as well, from which it finds the user's
// call: the frames above it are those of R's signal, which differ between the
// versions of R and the classes of error.
static SEXP naming_hint(SEXP cond, void *data) {
  R8Naming *h = (R8Naming *) data;
  if (Rf_inherits(cond, "r8_error") || !Rf_inherits(h->table, "r8_table")) {
    return R_NilValue;
  }
  SEXP e = h->expr;
  if (e == NULL) {
    // `substitute()` gives the expression while R forces the argument.
    e = Rf_eval(PROTECT(Rf_lang2(Rf_install("substitute"), h->sym)), h->env);
    UNPROTECT(1);
  }
  PROTECT(e);
  SEXP names = Rf_getAttrib(h->table, R_NamesSymbol);
  if (TYPEOF(names) != STRSXP || !names_a_column(e, names)) {
    UNPROTECT(1);
    return R_NilValue;
  }
  SEXP expr = PROTECT(quoted(e));
  SEXP call;
  if (h->key != NULL) {
    SEXP key = PROTECT(Rf_ScalarString(PRINTNAME(h->key)));
    SEXP arg = PROTECT(Rf_ScalarString(PRINTNAME(h->sym)));
    call = PROTECT(Rf_lcons(Rf_install("argument_hint"),
                            Rf_list6(cond, expr, h->table, key, arg, h->env)));
  } else {
    // The caller's frame of the method, in which `columns_hint()` looks the
    // names up, is that of `parent.frame()` evaluated in the method's frame.
    SEXP frame = PROTECT(Rf_lang1(Rf_install("parent.frame")));
    SEXP where = PROTECT(Rf_eval(frame, h->env));
    SEXP form = PROTECT(Rf_mkString(h->form));
    call = PROTECT(Rf_lcons(Rf_install("columns_hint"),
                            Rf_list6(cond, expr, h->table, where, form, h->env)));
  }
  // The function raises R8's error or returns, and R raises its own.
  Rf_eval(call, h->ns);
  UNPROTECT(h->key != NULL ? 5 : 6);
  return R_NilValue;
}

// Whether the expression `e` holds, outside the heads of its calls and R's
// missing argument aside, a symbol, which with `names` a vector of strings is
// a name among them. R's cache holds one string for each ASCII text,
// since a string of ASCII text carries no mark of its encoding, so an ASCII
// symbol names a column exactly where its print name is that column's string,
// compared by address; another symbol is compared by its bytes. Each symbol
// takes one scan of the names, so the test runs only for an error
// (`naming_hint()`).
static int names_a_column(SEXP e, SEXP names) {
  if (TYPEOF(e) == SYMSXP) {
    if (e == R_MissingArg || names == R_NilValue) {
      return e != R_MissingArg;
    }
    SEXP p = PRINTNAME(e);
    int ascii = Rf_charIsASCII(p);
    // The array of names in memory, read in place; an ALTREP vector, whose
    // array `STRING_PTR_RO()` would materialize, is read string by string.
    const SEXP *strings = ALTREP(names) ? NULL : STRING_PTR_RO(names);
    for (R_xlen_t k = 0, n = XLENGTH(names); k < n; k++) {
      SEXP m = strings ? strings[k] : STRING_ELT(names, k);
      if (m == p || (!ascii && strcmp(CHAR(p), CHAR(m)) == 0)) {
        return 1;
      }
    }
    return 0;
  }
  if (TYPEOF(e) == LANGSXP) {
    for (SEXP a = CDR(e); a != R_NilValue; a = CDR(a)) {
      if (names_a_column(CAR(a), names)) {
        return 1;
      }
    }
  }
  return 0;
}

// The value of the parameter `sym` of the frame `env` of the method or function
// of the key `key`, whose strings name columns of the table `table`: forced as
// `r8_get_var()` forces it, inside a calling handler of R's errors, so that an
// error of a name that is a column of the table is R8's `column_name_unquoted`
// (`naming_hint()`). From R 4.6, whose API reads a promise's expression, an
// argument whose expression holds no symbol is forced without the handler.
static SEXP naming_value(SEXP sym, SEXP env, SEXP key, SEXP table, SEXP dispatch) {
  SEXP e = NULL;
#if R_VERSION >= R_Version(4, 6, 0)
  if (R_GetBindingType(sym, env) != R_BindingTypeDelayed ||
      !names_a_column(e = R_DelayedBindingExpression(sym, env), R_NilValue)) {
    return r8_get_var(sym, env, R_MissingArg);
  }
#endif
  // The frame's promise holds `e`.
  R8Naming h = {sym, env, e, table, key, r8_namespace(dispatch), NULL};
  return R_withCallingErrorHandler(naming_forced, &h, naming_hint, &h);
}

// Whether R8's own code calls the function whose frame is `env`, such as
// `r8map()`, which passes its argument `by` on as the bare name `by`.
static int called_by_r8(SEXP env, SEXP ns) {
  SEXP parent = PROTECT(Rf_lang1(Rf_install("parent.frame")));
  SEXP frame = PROTECT(Rf_eval(parent, env));
  SEXP top = PROTECT(Rf_lang2(Rf_install("topenv"), frame));
  int own = Rf_eval(top, R_BaseEnv) == ns;
  UNPROTECT(3);
  return own;
}

// Notes the message of the argument `sym` of the frame `env`, of a parameter
// declared with `columns_of` whose table is `table`, where the call gives it as
// a bare name that is a column of the table: the value `x` of the variable names
// the columns (`r8_note_variable()`). It runs on each call that succeeds, so
// the tests go from the cheapest on: a character vector, one symbol, and one
// scan of the table's names. From R 4.6 the expression is that of the forced
// promise; before, `substitute()` gives it.
static void note_variable(SEXP key, SEXP env, SEXP dispatch, SEXP sym, SEXP x, SEXP table) {
  if (TYPEOF(x) != STRSXP || !Rf_inherits(table, "r8_table")) {
    return;
  }
#if R_VERSION >= R_Version(4, 6, 0)
  if (R_GetBindingType(sym, env) != R_BindingTypeForced) {
    return;
  }
  SEXP e = R_ForcedBindingExpression(sym, env);
#else
  SEXP code = PROTECT(Rf_lang2(Rf_install("substitute"), sym));
  SEXP e = Rf_eval(code, env);
  UNPROTECT(1);
#endif
  if (TYPEOF(e) != SYMSXP) {
    return;
  }
  // The frame's promise holds `e`.
  SEXP names = Rf_getAttrib(table, R_NamesSymbol);
  if (TYPEOF(names) == STRSXP && names_a_column(e, names) &&
      !called_by_r8(env, r8_namespace(dispatch))) {
    r8_note_variable(key, sym, e, x, table);
  }
}

// Whether `e` is a call of `rule()` or `R8::rule()`, whose names R8 reads as
// columns: the test of R8's `is_rule_fn()`, which reads the call's head by its
// name, a bare `rule` or `R8::rule`, so that a function `rule` of the caller
// leaves it as it is.
static int is_rule_call(SEXP e) {
  if (TYPEOF(e) != LANGSXP) {
    return 0;
  }
  SEXP head = CAR(e), rule = Rf_install("rule");
  return head == rule || (TYPEOF(head) == LANGSXP && Rf_length(head) == 3 &&
                          CAR(head) == Rf_install("::") && CADR(head) == Rf_install("R8") &&
                          CADDR(head) == rule);
}

// The index `sym` of the frame `env` of the method of a write or a read of the
// table `x`, whose expression is `written`, forced. Where the expression holds,
// outside a `rule()` call and the heads of its calls, a symbol, the index is
// forced inside a calling handler of R's errors, so that an error of a name
// that is a column of `x` is R8's `column_name_unquoted` (`naming_hint()`), of
// the form "rule" for an index of rows and of `index` ("list" or "matrix",
// `NULL` for none) for one of columns; the handler runs in the method's frame,
// so that R8's error names the call of the method. Any other error of the
// index is raised while the method's frame runs, so that R names the method's
// call.
static SEXP index_forced(SEXP x, SEXP sym, SEXP written, SEXP env, const char *index) {
  if (is_rule_call(written) || !names_a_column(written, R_NilValue)) {
    return r8_get_var(sym, env, R_MissingArg);
  }
  R8Naming h = {sym, env, written, x, NULL, env, index == NULL ? "rule" : index};
  return R_withCallingErrorHandler(naming_forced, &h, naming_hint, &h);
}

// An index that a call of `[` or `[<-` gives, as the binding takes it: `NULL`,
// R's empty vector, is the empty index `integer(0)`, which asks for no row and
// no column, as base R reads it; another index is itself. The result of an
// allocation is unprotected.
static SEXP given_index(SEXP index) {
  return index == R_NilValue ? Rf_allocVector(INTSXP, 0) : index;
}

static void own_words(SEXP sym, SEXP name, SEXP frame);

// The rows of `x[i, j] <- value` and of `x[i, j]` as the binding takes them:
// the parameter `i` of the method's frame `env`, whose expression is `written`,
// where a bare `rule()` is R8's ([`own_words()`]), forced
// ([`index_forced()`]), `NULL` as no row ([`given_index()`]), and a `rule()`
// as the list of its rule.
static SEXP cells_rows(SEXP x, SEXP written, SEXP env) {
  static SEXP rule = NULL, sym, name;
  if (rule == NULL) {
    sym = Rf_install("i");
    name = Rf_install("[$i");
    rule = Rf_install("rule");
  }
  if (TYPEOF(written) == LANGSXP && CAR(written) == rule) {
    own_words(sym, name, env);
  }
  SEXP i = index_forced(x, sym, written, env, NULL);
  if (!Rf_inherits(i, "r8_rule")) {
    return given_index(i);
  }
  // The frame `env` binds `i`, which keeps it.
  SEXP out = Rf_allocVector(VECSXP, 1);
  SET_VECTOR_ELT(out, 0, i);
  return out;
}

// Writes `value` to the cells of the rows `i` of the columns `j` of the R8
// table `x`, as the method of `x[i, j] <- value` whose frame is `env`, with
// `written` the expression of `i`, R's missing argument without one, and `NULL`
// in `i` or `j` an index of nothing, which writes no cell: returns the new value,
// after the message of the changes of its stored form. It reads `x`, then `i`,
// then `j` and `value`, as the method's body in R read them. A refusal, and an
// `x` that is not an R8 value, are signaled by R8's `refuse_cells()`, evaluated
// in the method's frame.
static SEXP r8_c_set_cells(SEXP written, SEXP env) {
  SEXP x = r8_get_var(Rf_install("x"), env, R_NilValue);
  SEXP res = R_NilValue;
  if (r8_value_id(x) != R_NilValue) {
    int i_given = written != R_MissingArg;
    if (!i_given) {
      written = R_NilValue;
    }
    SEXP rows = PROTECT(i_given ? cells_rows(x, written, env) : R_NilValue);
    SEXP j = PROTECT(given_index(r8_get_var(Rf_install("j"), env, R_NilValue)));
    SEXP value = r8_get_var(Rf_install("value"), env, R_NilValue);
    res = PROTECT(wrap__r8_set_cells(x, rows, j, value, written));
    if (r8_value_id(res) != R_NilValue) {
      R8_INFORM(r8_namespace(R_NilValue), 1);
      UNPROTECT(3);
      return res;
    }
    UNPROTECT(3);
  }
  PROTECT(res);
  SEXP call = PROTECT(Rf_lang5(Rf_install("refuse_cells"), Rf_install("x"), Rf_install("j"),
                               Rf_install("value"), R_NilValue));
  SETCAR(CDR(CDDDR(call)), Rf_lang2(R_QuoteSymbol, res));
  SEXP out = Rf_eval(call, env);
  UNPROTECT(2);
  return out;
}

// Evaluates R8's R function `f` in the frame `env` of a method whose body is a
// C routine, so that a refusal it raises names the method's call: `f(arg)`, or
// `f(arg, res)` with `res` quoted and named `tag`, unnamed for `NULL`.
static SEXP eval_in_method(const char *f, SEXP arg, const char *tag, SEXP res, SEXP env) {
  PROTECT(arg);
  SEXP call = PROTECT(res == NULL ? Rf_lang2(Rf_install(f), arg)
                                  : Rf_lang3(Rf_install(f), arg, PROTECT(quoted(res))));
  if (res != NULL && tag != NULL) {
    SET_TAG(CDDR(call), Rf_install(tag));
  }
  SEXP out = Rf_eval(call, env);
  UNPROTECT(res == NULL ? 2 : 3);
  return out;
}

// Reads the R8 table `x` as the method `[.r8_table` whose frame is `env`:
// `x[i]`, `x[i, ]`, `x[, j]`, or `x[i, j]`, where `n` counts the method's
// arguments without `drop`, `dropped` is TRUE for a `drop` other than FALSE or
// an argument of `...`, and `wi` and `wj` are the expressions of `i` and `j`,
// R's missing argument where one is missing. An index that is `NULL` asks for
// nothing ([`given_index()`]). The checks run in the order of the R body that
// the routine replaces, each refusal raised in the
// method's frame by R's `refuse_read()`: an `x` that is no R8 value, then
// `dropped`, then a `rule()` as the one index of `x[i]`. The indexes are forced in the method's frame
// ([`index_forced()`]), the rows before the columns, then the threads
// (`r8_threads()`, whose refusal R's `threads_of()` raises). The result is the
// binding's (`r8_table_get()`), after the message of the changes of its stored
// form; R's `table_result()` raises a refusal or the problems of the result.
static SEXP r8_c_get_cells(SEXP x, SEXP dropped, SEXP n, SEXP wi, SEXP wj, SEXP env) {
  if (r8_value_id(x) == R_NilValue || Rf_asLogical(dropped)) {
    return eval_in_method("refuse_read", dropped, NULL, x, env);
  }
  int columns_only = Rf_asInteger(n) <= 2;
  int i_given = wi != R_MissingArg, j_given = wj != R_MissingArg;
  if (columns_only && !i_given) {
    return x;
  }
  if (!i_given) {
    wi = R_NilValue;
  }
  SEXP args = PROTECT(Rf_allocVector(STRSXP, 2));
  SEXP rows = R_NilValue, cols, threads;
  if (columns_only) {
    // A selection of columns gathers no rows; the message names the rules that
    // the result leaves.
    cols = PROTECT(given_index(index_forced(x, Rf_install("i"), wi, env, "list")));
    if (Rf_inherits(cols, "r8_rule")) {
      eval_in_method("refuse_read", Rf_ScalarLogical(0), "cols", cols, env);
    }
    PROTECT(rows);
    threads = PROTECT(Rf_ScalarInteger(1));
    SET_STRING_ELT(args, 0, NA_STRING);
    SET_STRING_ELT(args, 1, Rf_mkChar("i"));
    wi = R_NilValue;
  } else {
    rows = PROTECT(i_given ? cells_rows(x, wi, env) : R_NilValue);
    cols = PROTECT(j_given ? given_index(index_forced(x, Rf_install("j"), wj, env, "matrix"))
                           : R_NilValue);
    threads = PROTECT(wrap__r8_threads(R_NilValue));
    if (Rf_isObject(threads)) {
      eval_in_method("threads_of", R_NilValue, NULL, NULL, env);
    }
    SET_STRING_ELT(args, 0, Rf_mkChar("i"));
    SET_STRING_ELT(args, 1, Rf_mkChar("j"));
  }
  SEXP res = PROTECT(wrap__r8_table_get(x, rows, cols, threads, args, wi));
  if (r8_value_id(res) == R_NilValue) {
    res = eval_in_method("table_result", res, NULL, x, env);
  }
  R8_INFORM(r8_namespace(R_NilValue), 1);
  UNPROTECT(5);
  return res;
}

// The collector of `r8bench()`, which the binding holds (`bench.rs`):
// `r8_collecting` is nonzero while a benchmark collects the plans of the calls
// that its expression runs; `r8_bench_open()` opens the record of a call whose
// check passed, and `r8_bench_close()` ends it at its result.
extern int r8_collecting;
double r8_bench_clock(void);
void r8_bench_open(SEXP env, double start);
void r8_bench_close(SEXP env);

// Whether the calls of the typed function `key` record their plans for
// `r8bench()`: those of `R8::join`, `R8::unpivot`, `R8::pivot`, `R8::set`,
// `R8::summarize`, and `R8::map_columns`, the method of `r8map()` for a table.
static SEXP join_key = NULL, unpivot_key = NULL, pivot_key = NULL, set_key = NULL,
            summarize_key = NULL, map_key = NULL;
static int records_plan(SEXP key) {
  if (join_key == NULL) {
    join_key = Rf_install("R8::join");
    unpivot_key = Rf_install("R8::unpivot");
    pivot_key = Rf_install("R8::pivot");
    set_key = Rf_install("R8::set");
    summarize_key = Rf_install("R8::summarize");
    map_key = Rf_install("R8::map_columns");
  }
  return key == join_key || key == unpivot_key || key == pivot_key || key == set_key ||
         key == summarize_key || key == map_key;
}

// Refuses a call of a closure of the typed function or generic `key` whose
// declaration another has replaced: the routines read the types, the rules, and
// the guarantees of the registered declaration, and the closure holds the
// defaults and, for a function, the body of its own.
static void refuse_declared_again(SEXP key, SEXP dispatch) {
  r8_abort3("declared_again_abort", PROTECT(Rf_ScalarString(PRINTNAME(key))), R_NilValue,
            R_NilValue, r8_namespace(dispatch));
  UNPROTECT(1);
}

static void own_words_of(SEXP frame, SEXP key);

// Checks the arguments of a call of the typed generic of the method `key`,
// whose frame is `env` (`frame_of()`), and returns the method's impl for them,
// as `find_n()` does.
//
// The typed and the dispatched parameters are forced in the order of the
// formals with R's own evaluation, so a missing argument without a default
// and an error raised while forcing propagate as R's own. Forcing runs R
// code, which may declare the method again; its signature is read again
// afterwards, and the call starts over when the parameters differ. The
// values stay protected from their forcing to the dispatch, whatever the
// frame's bindings become. A value that its type converts, such as a whole
// double for an integer, is bound in the frame in its stored form, which the
// method receives, and the call's message states each such change.
//
// A function of new_function() (`find` 0) has no dispatched parameter; its key
// is its qualified name, it passes no dispatch cache (`dispatch` NULL), and the
// routine returns NULL once the arguments are checked. A function whose
// declaration is not registered, as in another process, registers the record
// that it carries (R8's `register_function_record()`) and is checked once more.
// While `r8bench()` collects plans, the check of a call of a table function
// that records its plan opens the call's record once it passes, with the
// check's start.
//
// The closure holds a digest of its declaration, `digest`, a function that of
// the whole and a generic that of its formals: one whose digest differs from the
// registered declaration's is refused before its body runs
// (`refuse_declared_again()`).
//
// For a compiled body, `taken` holds the call's arguments: where every value
// passes as it is, the check writes the values that it tested. A call that
// converts a value leaves them to the caller, which reads the stored forms
// from the frame.
static SEXP checked_call(SEXP env, SEXP key, SEXP dispatch, int find, SEXP digest,
                         R8Taken *taken) {
  env = frame_of(env);
  if (TYPEOF(env) != ENVSXP || TYPEOF(key) != SYMSXP ||
      (find && TYPEOF(dispatch) != ENVSXP)) {
    r8_fail_arguments(__func__);
  }
  double started = r8_collecting && records_plan(key) ? r8_bench_clock() : -1.0;
  SEXP few[R8_FORCED], few_values[R8_FORCED];
  int few_outcomes[R8_FORCED], few_columns_of[R8_FORCED], few_required[R8_FORCED];
  int registered = 0;
  for (;;) {
    SEXP *symbols = few, *values = few_values;
    int *outcomes = few_outcomes, *columns_of = few_columns_of, *required = few_required;
    int ensures = 0;
    int n = r8_signature_forced_params(key, digest, symbols, columns_of, required, R8_FORCED,
                                       &ensures);
    if (n > R8_FORCED) {
      symbols = (SEXP *) R_alloc((size_t) n, sizeof(SEXP));
      values = (SEXP *) R_alloc((size_t) n, sizeof(SEXP));
      outcomes = (int *) R_alloc((size_t) n, sizeof(int));
      columns_of = (int *) R_alloc((size_t) n, sizeof(int));
      required = (int *) R_alloc((size_t) n, sizeof(int));
      n = r8_signature_forced_params(key, digest, symbols, columns_of, required, n, &ensures);
    }
    if (n == R8_REDECLARED) {
      refuse_declared_again(key, dispatch);
    }
    if (n < 0 && !find && !registered) {
      r8_abort3("register_function_record", PROTECT(Rf_ScalarString(PRINTNAME(key))), env,
                R_NilValue, r8_namespace(dispatch));
      UNPROTECT(1);
      registered = 1;
      continue;
    }
    if (n < 0) {
      r8_abort3("signature_abort", PROTECT(Rf_ScalarString(PRINTNAME(key))), R_NilValue,
                R_NilValue, r8_namespace(dispatch));
    }
    if (taken != NULL) {
      taken->ensures = ensures;
    }
    for (int i = 0; i < n; i++) {
      refuse_missing(required[i], key, symbols[i], env, dispatch);
      // A target is an earlier parameter, forced before.
      values[i] = PROTECT(columns_of[i] >= 0 && columns_of[i] < i
                            ? naming_value(symbols[i], env, key, values[columns_of[i]], dispatch)
                            : r8_get_var(symbols[i], env, R_MissingArg));
    }
    int at[3], n_at = 0;
    int outcome =
      r8_signature_test(key, symbols, values, n, outcomes, at, &n_at);
    if (outcome < 0) {
      UNPROTECT(n);
      continue;
    }
    if (taken != NULL && outcome == R8_PASS) {
      for (int i = 0, at_param = 0; i < n; i++) {
        at_param = take(taken, at_param, symbols[i], values[i]);
      }
    }
    if (outcome == R8_CHECK) {
      SEXP list = PROTECT(Rf_allocVector(VECSXP, n));
      for (int i = 0; i < n; i++) {
        SET_VECTOR_ELT(list, i, values[i]);
      }
      SEXP checked = PROTECT(wrap__r8_check_args(key, list));
      if (is_problems(checked)) {
        r8_abort3("argument_abort", PROTECT(Rf_ScalarString(PRINTNAME(key))), checked, env,
                  r8_namespace(dispatch));
      } else if (Rf_inherits(checked, "r8_refused")) {
        // A parameter's default that its codec refuses, which `unwrap()` raises.
        Rf_eval(PROTECT(Rf_lang2(Rf_install("unwrap"), checked)), r8_namespace(dispatch));
        UNPROTECT(1);
      }
      if (TYPEOF(checked) == VECSXP && XLENGTH(checked) == n) {
        for (int i = 0; i < n; i++) {
          SEXP stored = VECTOR_ELT(checked, i);
          if (stored != R_NilValue) {
            // The frame keeps the value once `checked` is released.
            Rf_defineVar(symbols[i], stored, env);
          }
        }
      }
      UNPROTECT(2);
    }
    if (outcome != R8_PASS) {
      for (int i = 0; i < n; i++) {
        if (outcomes[i] == R8_TO_INTEGER || outcomes[i] == R8_TO_DOUBLE) {
          r8_signature_note(key, i, R_BlankString, values[i]);
          SEXP v = PROTECT(converted(values[i], outcomes[i]));
          Rf_defineVar(symbols[i], v, env);
          UNPROTECT(1);
        }
      }
    }
    for (int i = 0; i < n; i++) {
      if (columns_of[i] >= 0 && columns_of[i] < i) {
        note_variable(key, env, dispatch, symbols[i], values[i], values[columns_of[i]]);
      }
    }
    // The messages of the arguments, of their changes and of a variable with the
    // name of a column, before the dispatch, at the verbosity of the call.
    R8_INFORM(r8_namespace(dispatch), frame_verbosity(key, env));
    if (!find) {
      UNPROTECT(n);
      if (started >= 0) {
        r8_bench_open(env, started);
      }
      return R_NilValue;
    }
    SEXP args[3];
    for (int k = 0; k < n_at; k++) {
      args[k] = values[at[k]];
    }
    SEXP impl = find_n(args, n_at, key, dispatch);
    UNPROTECT(n);
    return impl;
  }
}

static SEXP r8_call(SEXP env, SEXP key, SEXP digest, SEXP dispatch) {
  own_words_of(frame_of(env), key);
  return checked_call(env, key, dispatch, 1, digest, NULL);
}

// Checks the arguments of a call of a function of new_function(), whose frame is
// `env`, whose key is its qualified name, and whose closure holds the digest of
// its declaration, `digest`; returns NULL.
static SEXP r8_check_call(SEXP env, SEXP key, SEXP digest) {
  return checked_call(env, key, R_NilValue, 0, digest, NULL);
}

int r8_native_function(SEXP key, R8MethodFn *call, const SEXP **params);
R8MethodFn r8_native_companion(SEXP key, int which);
SEXP r8_take_own_refusal(void);

// The result `value` of the typed function `key`, checked against its return
// type, in its stored form; R8's `result_abort()` raises the error, and the
// call's message states a change that the stored form makes. `digest` is that
// of the closure's declaration, as `checked_call()` takes it.
static SEXP function_result(SEXP value, SEXP key, SEXP digest, SEXP env) {
  int outcome = r8_signature_result(key, R_BlankString, value, digest);
  if (outcome == R8_TO_INTEGER || outcome == R8_TO_DOUBLE) {
    r8_signature_note(key, -1, R_BlankString, value);
    SEXP out = PROTECT(converted(value, outcome));
    R8_INFORM(r8_namespace(R_NilValue), frame_verbosity(key, env));
    UNPROTECT(1);
    return out;
  }
  if (outcome == R8_CHECK) {
    PROTECT(value);
    SEXP text = PROTECT(Rf_mkString(""));
    SEXP checked = PROTECT(wrap__r8_check_result(key, text, value));
    if (is_problems(checked)) {
      r8_abort3("result_abort", PROTECT(Rf_ScalarString(PRINTNAME(key))), text, checked,
                r8_namespace(R_NilValue));
    }
    SEXP out = TYPEOF(checked) == VECSXP && XLENGTH(checked) == 1 ? VECTOR_ELT(checked, 0)
                                                                    : value;
    R8_INFORM(r8_namespace(R_NilValue), frame_verbosity(key, env));
    UNPROTECT(3);
    return out;
  }
  if (outcome == R8_REDECLARED) {
    refuse_declared_again(key, R_NilValue);
  }
  if (outcome < 0) {
    r8_abort3("signature_abort", PROTECT(Rf_ScalarString(PRINTNAME(key))), R_NilValue,
              R_NilValue, r8_namespace(R_NilValue));
  }
  return value;
}

// The result `value` of a call of the typed function `key` whose body is R code,
// checked against its return type, in its stored form (`function_result()`).
// While `r8bench()` collects plans, the result of a call of a table function
// that records its plan ends the call's record.
static SEXP body_value(SEXP key, SEXP digest, SEXP value) {
  if (TYPEOF(key) != SYMSXP) {
    r8_fail_arguments("r8_value");
  }
  SEXP env = r8_current_frame();
  SEXP out = function_result(value, key, digest, env);
  if (r8_collecting && records_plan(key)) {
    PROTECT(out);
    r8_bench_close(env);
    UNPROTECT(1);
  }
  return out;
}

// The routine `value`, which the closure of a function whose body is R code
// without guarantees calls on each value that the body gives.
static SEXP r8_value(SEXP key, SEXP digest, SEXP value) {
  return body_value(key, digest, value);
}

SEXP wrap__r8_guarantees_enter(SEXP key, SEXP values);
SEXP wrap__r8_guarantees_check(SEXP key, SEXP kept, SEXP value);

// The entry of a call of the typed function `key` with guarantees, whose frame
// is `env`, after the check of its arguments: what the guarantees read of the
// arguments, as an external pointer, which the closure binds to `.r8_kept` in its
// frame. A function or a formula that the body makes holds the frame, and so the
// copies, for as long as it lives, and `saveRDS()` of it writes them. R8's
// `argument_abort()` raises the error where no value of the function can meet a
// guarantee.
static SEXP r8_keep(SEXP env, SEXP key, SEXP digest) {
  env = frame_of(env);
  if (TYPEOF(env) != ENVSXP || TYPEOF(key) != SYMSXP) {
    r8_fail_arguments(__func__);
  }
  int ensures = 0;
  int n = r8_signature_forced_params(key, digest, NULL, NULL, NULL, 0, &ensures);
  if (n == R8_REDECLARED) {
    refuse_declared_again(key, R_NilValue);
  }
  if (n < 0) {
    r8_abort3("signature_abort", PROTECT(Rf_ScalarString(PRINTNAME(key))), R_NilValue,
              R_NilValue, r8_namespace(R_NilValue));
  }
  SEXP *symbols = (SEXP *) R_alloc((size_t) n + 1, sizeof(SEXP));
  int *facts = (int *) R_alloc(2 * (size_t) n + 1, sizeof(int));
  r8_signature_forced_params(key, digest, symbols, facts, facts + n, n, &ensures);
  // The values by name, and the list of the copies, which the pointer protects.
  SEXP values = PROTECT(Rf_allocVector(VECSXP, n + 1));
  SEXP names = PROTECT(Rf_allocVector(STRSXP, n + 1));
  for (int i = 0; i < n; i++) {
    SET_VECTOR_ELT(values, i, r8_get_var(symbols[i], env, R_NilValue));
    SET_STRING_ELT(names, i, PRINTNAME(symbols[i]));
  }
  Rf_setAttrib(values, R_NamesSymbol, names);
  SEXP kept = PROTECT(wrap__r8_guarantees_enter(key, values));
  // A reference of this list would make the body's first write of an argument
  // copy it: the collector lowers no count.
  for (int i = 0; i < n; i++) {
    SET_VECTOR_ELT(values, i, R_NilValue);
  }
  if (is_problems(kept)) {
    r8_abort3("argument_abort", PROTECT(Rf_ScalarString(PRINTNAME(key))), kept, env,
              r8_namespace(R_NilValue));
  }
  // The message of large copies, before the body, at the verbosity of the call.
  R8_INFORM(r8_namespace(R_NilValue), frame_verbosity(key, env));
  UNPROTECT(3);
  return kept;
}

// Refuses the result `out` of the typed function `key`, in its stored form, where
// it violates a guarantee of the function over what the entry `kept`. A `kept` of
// another call is refused, such as one that the body wrote.
static void refuse_unensured(SEXP key, SEXP kept, SEXP out) {
  SEXP checked = PROTECT(wrap__r8_guarantees_check(key, kept, out));
  if (is_problems(checked)) {
    r8_abort3("result_abort", PROTECT(Rf_ScalarString(PRINTNAME(key))),
              PROTECT(Rf_mkString("")), checked, r8_namespace(R_NilValue));
  }
  if (checked != R_NilValue) {
    r8_fail_arguments("r8_ensured");
  }
  UNPROTECT(1);
}

// The result `value` of the typed function `key`, as the routine `value` gives
// it, once it meets the function's guarantees over what the entry `kept`: the
// routine `ensured`.
static SEXP r8_ensured(SEXP key, SEXP digest, SEXP kept, SEXP value) {
  SEXP out = PROTECT(body_value(key, digest, value));
  refuse_unensured(key, kept, out);
  UNPROTECT(1);
  return out;
}

// The body that the package of the typed function `key` registered, with its
// `*n` parameters, the symbols that the registration holds, in `*held`; R8's
// `native_abort()` raises the error when no package registered one.
static R8MethodFn native_body(SEXP key, const SEXP **held, int *n) {
  R8MethodFn call = NULL;
  *n = r8_native_function(key, &call, held);
  if (*n < 0 || call == NULL) {
    r8_abort3("native_abort", PROTECT(Rf_ScalarString(PRINTNAME(key))), R_NilValue,
              R_NilValue, r8_namespace(R_NilValue));
  }
  return call;
}

// The arguments of a call of the typed function `key` whose body is compiled
// code, from its frame `env`, as a list, unprotected, with `*call` the body
// that the function's package registered. Each parameter of the declaration is
// evaluated in order, `...` as a list, with R's own evaluation, after the core
// refuses the missing argument of a required parameter that the call forces,
// of any number of them (`refuse_missing()`); then the routine checks and
// converts the arguments as `check` does. Where every parameter has a type, the
// check evaluates them in that order, and the routine evaluates none before it.
// `*ensures` states whether the function has guarantees.
// The check gives the values that it tested; the routine reads the others from
// the frame, in which no R code runs after the check, and finds the body that
// the function's package registered (`r8_native_function()`) again, whose
// parameters the arguments follow.
static SEXP native_arguments(SEXP env, SEXP key, SEXP digest, R8MethodFn *call,
                             int *ensures) {
  static SEXP list_fn = NULL;
  if (list_fn == NULL) {
    // base's list(), whatever `list` names in the function's frame.
    list_fn = Rf_findFun(Rf_install("list"), R_BaseEnv);
  }
  own_words_of(env, key);
  const SEXP *held = NULL;
  int n = 0;
  native_body(key, &held, &n);
  // The `n` parameters and whether the check wrote each, then the forced
  // parameters, at most `n` of them, which are parameters of the body: their
  // targets of `columns_of`, for the hint of a name that is a column
  // (`naming_value()`), and which are required, whose missing argument the
  // core refuses (`refuse_missing()`); `n` slots each, on the C stack up to
  // `R8_FORCED` parameters and allocated beyond. The registration holds the
  // symbols, which R code that runs during the call may replace by
  // registering the package again; the call keeps a copy, and symbols live
  // for the session.
  SEXP few_symbols[2 * R8_FORCED];
  int few_ints[3 * R8_FORCED];
  SEXP *params = n <= R8_FORCED ? few_symbols : (SEXP *) R_alloc(2 * (size_t) n, sizeof(SEXP));
  int *written = n <= R8_FORCED ? few_ints : (int *) R_alloc(3 * (size_t) n, sizeof(int));
  SEXP *forced = params + n;
  int *columns_of = written + n, *required = written + 2 * (size_t) n;
  for (int i = 0; i < n; i++) {
    params[i] = held[i];
    written[i] = 0;
  }
  int n_forced =
    r8_signature_forced_params(key, digest, forced, columns_of, required, n, ensures);
  if (n_forced == R8_REDECLARED) {
    refuse_declared_again(key, R_NilValue);
  }
  int every = n_forced == n;
  for (int i = 0; every && i < n; i++) {
    every = forced[i] == params[i];
  }
  SEXP args = PROTECT(Rf_allocVector(VECSXP, n));
  for (int i = 0; !every && i < n; i++) {
    if (params[i] == R_DotsSymbol) {
      SEXP dots = PROTECT(Rf_lang2(list_fn, R_DotsSymbol));
      SET_VECTOR_ELT(args, i, Rf_eval(dots, env));
      UNPROTECT(1);
      continue;
    }
    SEXP table = R_NilValue;
    for (int j = 0; j < n_forced && j < n; j++) {
      refuse_missing(forced[j] == params[i] && required[j], key, params[i], env, R_NilValue);
      if (forced[j] != params[i] || columns_of[j] < 0 || columns_of[j] >= j) {
        continue;
      }
      for (int k = 0; k < i; k++) {
        if (params[k] == forced[columns_of[j]]) {
          table = VECTOR_ELT(args, k);
        }
      }
    }
    SET_VECTOR_ELT(args, i,
                   table == R_NilValue ? Rf_eval(params[i], env)
                                       : naming_value(params[i], env, key, table, R_NilValue));
  }
  R8Taken taken = {params, n, args, written, 0};
  checked_call(env, key, R_NilValue, 0, digest, &taken);
  *ensures = taken.ensures;
  for (int i = 0; i < n; i++) {
    if (!written[i] && params[i] != R_DotsSymbol) {
      // A parameter without a type, or one bound in its stored form by the
      // check.
      SET_VECTOR_ELT(args, i, r8_get_var(params[i], env, R_NilValue));
    }
  }
  int m = 0;
  R8MethodFn now = native_body(key, &held, &m);
  int same = m == n;
  for (int i = 0; same && i < n; i++) {
    same = held[i] == params[i];
  }
  if (!same) {
    r8_abort3("native_abort", PROTECT(Rf_ScalarString(PRINTNAME(key))), R_NilValue,
              R_NilValue, r8_namespace(R_NilValue));
  }
  *call = now;
  UNPROTECT(1);
  return args;
}

// The result of the compiled body `call` of a typed function on the arguments
// `args`, unprotected. R8_ERROR raises the core's record of the error from
// the function's call, or, for a body of R8 whose work refused, the refusal
// that it left, through R8's `table_result()` with the first argument, and a
// jump that R8Api.protect caught continues (`r8_compiled_returned()`).
static SEXP native_run(R8MethodFn call, SEXP args) {
  int n = (int) XLENGTH(args);
  SEXP few[R8_FORCED];
  SEXP *argv = n <= R8_FORCED ? few : (SEXP *) R_alloc((size_t) n, sizeof(SEXP));
  for (int i = 0; i < n; i++) {
    argv[i] = VECTOR_ELT(args, i);
  }
  R8CallInputs inputs = {sizeof(R8CallInputs), 0, 0};
  SEXP result = R_NilValue;
  R8Error err = {{0}, {0}};
  R8Status status = r8_call_compiled(call, &inputs, argv, (size_t) n, &result, &err);
  if (status == R8_ERROR) {
    // A body of R8 whose work refused left the refusal, which R8 raises from
    // the function's frame as the export's own error.
    SEXP refusal = r8_take_own_refusal();
    if (refusal != R_NilValue) {
      PROTECT(refusal);
      r8_abort2("table_result", refusal, n > 0 ? VECTOR_ELT(args, 0) : R_NilValue,
                r8_namespace(R_NilValue));
      UNPROTECT(1);
    }
    r8_compiled_abort(&err, R_NilValue);
  }
  if (status != R8_OK) {
    r8_fail_status(status);
  }
  return result;
}

// Calls the typed function `key` whose body is compiled code, from its frame
// `env`: the routine evaluates and checks the arguments
// (`native_arguments()`), passes them to the body, and checks the result, against
// the return type and the function's guarantees.
// While `r8bench()` collects plans, the result of a call of a table function
// that records its plan ends the call's record.
static SEXP r8_native(SEXP env, SEXP key, SEXP digest) {
  env = frame_of(env);
  R8MethodFn call = NULL;
  int ensures = 0;
  SEXP args = PROTECT(native_arguments(env, key, digest, &call, &ensures));
  // What the guarantees read of the arguments, before the body.
  SEXP kept = PROTECT(ensures ? r8_keep(env, key, digest) : R_NilValue);
  SEXP result = PROTECT(native_run(call, args));
  SEXP out = PROTECT(function_result(result, key, digest, env));
  if (ensures) {
    refuse_unensured(key, kept, out);
  }
  // The messages that a body of R8 noted, at the verbosity of the call.
  R8_INFORM(r8_namespace(R_NilValue), frame_verbosity(key, env));
  if (r8_collecting && records_plan(key)) {
    r8_bench_close(env);
  }
  UNPROTECT(4);
  return out;
}

// Calls a companion of the typed function `key`, a function of R8 whose body
// is compiled code, from its frame `env`: for `which` "dry_run", the body that
// describes what the call would change, for `r8dry_run()`; for "explain", the
// body of the call's plan, for `r8explain()`. The routine evaluates and checks
// the arguments as the routine `native` does (`native_arguments()`), and the
// companion's body (`r8_native_companion()`) gives the description, which R8's
// `dry_run_stop_from()` signals with the first argument, the table, or the
// plan, which R8's `signal_explained()` signals; a refusal raises the
// function's error. A dry run and a plan write no message: the changes and
// the notes of the body go.
static SEXP r8_companion(SEXP env, SEXP key, SEXP digest, SEXP which) {
  env = frame_of(env);
  int plan = TYPEOF(which) == STRSXP && XLENGTH(which) == 1 &&
             strcmp(CHAR(STRING_ELT(which, 0)), "explain") == 0;
  R8MethodFn call = NULL;
  int ensures = 0;
  SEXP args = PROTECT(native_arguments(env, key, digest, &call, &ensures));
  R8MethodFn body = r8_native_companion(key, plan ? 1 : 0);
  if (body == NULL) {
    const char *names[] = {"qname", "plan", ""};
    SEXP values[] = {PROTECT(Rf_ScalarString(PRINTNAME(key))), PROTECT(Rf_ScalarLogical(plan))};
    r8_fail_c("internal_companion", names, values);
  }
  SEXP result = PROTECT(native_run(body, args));
  r8_conversion_clear();
  SEXP first = XLENGTH(args) > 0 ? VECTOR_ELT(args, 0) : R_NilValue;
  SEXP signal = PROTECT(Rf_lang3(Rf_install(plan ? "signal_explained" : "dry_run_stop_from"),
                                 result, PROTECT(quoted(first))));
  Rf_eval(signal, r8_namespace(R_NilValue));
  UNPROTECT(4);
  return R_NilValue;
}

// Whether `out` is a value of the type of `x`: the same type for a value of
// R8, and an identical class vector for any other object, implicit class
// included.
static int same_type(SEXP x, SEXP out) {
  static SEXP class_sym = NULL;
  if (class_sym == NULL) {
    class_sym = Rf_install("class");
  }
  SEXP type = r8_c_type(x), got = r8_c_type(out);
  if (type != R_NilValue || got != R_NilValue) {
    return type != R_NilValue && got != R_NilValue &&
           STRING_ELT(type, 0) == STRING_ELT(got, 0);
  }
  SEXP cx = Rf_getAttrib(x, R_ClassSymbol);
  SEXP co = Rf_getAttrib(out, R_ClassSymbol);
  if (cx != R_NilValue || co != R_NilValue) {
    return R_compute_identical(cx, co, 16);
  }
  SEXP cls = PROTECT(Rf_lang2(class_sym, PROTECT(quoted(x))));
  SEXP ix = PROTECT(Rf_eval(cls, R_BaseEnv));
  SETCADR(cls, quoted(out));
  SEXP io = PROTECT(Rf_eval(cls, R_BaseEnv));
  int same = R_compute_identical(ix, io, 16);
  UNPROTECT(4);
  return same;
}

// Checks the result of a call of the method `key` from the impl `f`:
// `visible` is the list that `withVisible()` made of it, `x` the call's first
// dispatched argument. The result's stored form replaces it in the list,
// which the generic's frame alone holds. Returns whether the result is
// visible.
static SEXP r8_result(SEXP visible, SEXP f, SEXP key, SEXP x, SEXP dispatch) {
  static SEXP provider_sym = NULL;
  if (provider_sym == NULL) {
    provider_sym = Rf_install("r8_provider");
  }
  if (TYPEOF(visible) != VECSXP || XLENGTH(visible) != 2 || TYPEOF(key) != SYMSXP ||
      TYPEOF(dispatch) != ENVSXP) {
    r8_fail_arguments(__func__);
  }
  SEXP value = VECTOR_ELT(visible, 0);
  SEXP provider = Rf_getAttrib(f, provider_sym);
  SEXP tuple = TYPEOF(provider) == STRSXP && XLENGTH(provider) == 3
                 ? STRING_ELT(provider, 2)
                 : R_BlankString;
  int outcome = r8_signature_result(key, tuple, value, R_NilValue);
  if (outcome == R8_TO_INTEGER || outcome == R8_TO_DOUBLE) {
    SET_VECTOR_ELT(visible, 0, converted(value, outcome));
  } else if (outcome == R8_SELF) {
    if (!same_type(x, value)) {
      SEXP out = PROTECT(Rf_allocVector(VECSXP, 2));
      SET_VECTOR_ELT(out, 0, value);
      SET_VECTOR_ELT(out, 1, provider);
      r8_abort3("self_abort", PROTECT(Rf_ScalarString(PRINTNAME(key))), x, out,
                r8_namespace(dispatch));
    }
  } else if (outcome == R8_CHECK) {
    SEXP text = PROTECT(Rf_ScalarString(tuple));
    SEXP checked = PROTECT(wrap__r8_check_result(key, text, value));
    if (is_problems(checked)) {
      r8_abort3("result_abort", PROTECT(Rf_ScalarString(PRINTNAME(key))), text, checked,
                r8_namespace(dispatch));
    }
    if (TYPEOF(checked) == VECSXP && XLENGTH(checked) == 1) {
      SET_VECTOR_ELT(visible, 0, VECTOR_ELT(checked, 0));
    }
    UNPROTECT(2);
  } else if (outcome < 0) {
    r8_abort3("signature_abort", PROTECT(Rf_ScalarString(PRINTNAME(key))), R_NilValue,
              R_NilValue, r8_namespace(dispatch));
  }
  return VECTOR_ELT(visible, 1);
}

// The result `out` of a replacement method called on `x`, through the trait
// method `key`, a symbol "Trait|method": `out` when it is a value of `x`'s
// type (`same_type()`). Otherwise R8's `replacement_abort()` raises the error.
// The routine keeps no SEXP beyond installed symbols.
static SEXP r8_replaced(SEXP x, SEXP out, SEXP key) {
  if (TYPEOF(key) != SYMSXP) {
    r8_fail_arguments(__func__);
  }
  if (same_type(x, out)) {
    return out;
  }
  r8_abort3("replacement_abort", PROTECT(Rf_ScalarString(PRINTNAME(key))), x, out, r8_ns);
  UNPROTECT(1);
  return out;
}

// The name of the variant of the enum value `x`; R8's `variant_abort()`
// raises the error for another object.
static SEXP r8_variant(SEXP x) {
  SEXP v = r8_c_variant(x);
  if (v == R_NilValue) {
    r8_abort3("variant_abort", x, R_NilValue, R_NilValue, r8_ns);
    return R_NilValue;
  }
  return v;
}

// Whether the variants `variants`, R8's `.r8_variants`, hold the enum of the
// value `x` with a variant `name`, a string that is neither NA nor empty.
static int declares_variant(SEXP x, SEXP name, SEXP variants) {
  SEXP type = r8_c_type(x);
  if (type == R_NilValue || TYPEOF(variants) != ENVSXP) {
    return 0;
  }
  SEXP declared = r8_get_var(Rf_installTrChar(STRING_ELT(type, 0)), variants, R_NilValue);
  return TYPEOF(declared) == ENVSXP &&
         R_existsVarInFrame(declared, Rf_installTrChar(name));
}

// Whether the enum value `x` is of the variant `variant`, one string that the
// enum declares. R8's `other_variant()` decides what the variants read so far
// do not: it reads the declaration, or raises the error for `x` or
// `variant`.
static SEXP r8_is_variant(SEXP x, SEXP variant, SEXP variants) {
  SEXP v = r8_c_variant(x);
  if (v != R_NilValue && TYPEOF(variant) == STRSXP && XLENGTH(variant) == 1) {
    SEXP name = STRING_ELT(variant, 0);
    if (name != NA_STRING && LENGTH(name) > 0 && Rf_getCharCE(name) != CE_BYTES) {
      if (name == STRING_ELT(v, 0) ||
          strcmp(Rf_translateCharUTF8(name), Rf_translateCharUTF8(STRING_ELT(v, 0))) == 0) {
        return Rf_ScalarLogical(TRUE);
      }
      if (declares_variant(x, name, variants)) {
        return Rf_ScalarLogical(FALSE);
      }
    }
  }
  SEXP call =
    PROTECT(Rf_lang3(Rf_install("other_variant"), PROTECT(quoted(x)), PROTECT(quoted(variant))));
  SEXP out = Rf_eval(call, r8_ns);
  UNPROTECT(3);
  return out;
}

// NULL for a value of the registered declaration of its type and for any other
// object. For any other value, R8's `other_abort()` raises the error of one of
// another declaration, and checks one that no codec has checked, which it
// returns for or whose refusal it raises.
static SEXP r8_require(SEXP x) {
  SEXP id = r8_value_id(x);
  if (id != R_NilValue && !r8_identity_current(id)) {
    r8_abort3("other_abort", x, R_NilValue, R_NilValue, r8_ns);
  }
  return R_NilValue;
}

// Stores R8's namespace `ns` for C's calls of R8's R functions: `.onLoad`
// calls it at each load, and the namespace stays preserved until the next.
static SEXP r8_c_namespace(SEXP ns) {
  if (TYPEOF(ns) != ENVSXP) {
    r8_fail_arguments(__func__);
  }
  if (r8_ns != NULL) {
    R_ReleaseObject(r8_ns);
  }
  R_PreserveObject(ns);
  r8_ns = ns;
  return R_NilValue;
}

// Whether the first binding of `sym` from `env` on is `own`, R8's function of
// that name: the common case of a word of R8. Any other binding is resolved in
// Rust (`r8_finds_own()` of words.rs), a missing argument included.
static SEXP r8_c_is_own(SEXP sym, SEXP own, SEXP env) {
  while (env != R_EmptyEnv && !R_existsVarInFrame(env, sym)) {
    env = R_ParentEnv(env);
  }
#if R_VERSION >= R_Version(4, 6, 0)
  if (env == R_EmptyEnv || R_GetBindingType(sym, env) == R_BindingTypeMissing) {
#else
  if (env == R_EmptyEnv || Rf_findVarInFrame(env, sym) == R_MissingArg) {
#endif
    return Rf_ScalarLogical(0);
  }
  return Rf_ScalarLogical(r8_get_var(sym, env, R_NilValue) == own);
}

// The Rust routine that finds R8's words in an expression.
SEXP wrap__r8_scan_words(SEXP argument, SEXP e, SEXP env, SEXP ns);

// The expression `*e` of the argument `sym` of the function whose frame is
// `frame`, and the environment `*env` where it is written, both to protect; 0 for
// an argument that is evaluated, missing, or no call. R has the entry points
// that read them from 4.6 on. Under an earlier R, `*env` is the function's
// caller, which holds for an expression that the function's call states
// (`written_in_call()`). R8_WORDS_R45 compiles the earlier path under every R.
#if R_VERSION >= R_Version(4, 6, 0) && !defined(R8_WORDS_R45)
static int argument_call(SEXP sym, SEXP frame, SEXP *e, SEXP *env) {
  if (R_GetBindingType(sym, frame) != R_BindingTypeDelayed) {
    return 0;
  }
  *e = R_DelayedBindingExpression(sym, frame);
  *env = R_DelayedBindingEnvironment(sym, frame);
  return TYPEOF(*e) == LANGSXP;
}

#define written_in_call(e, frame) 1
#else
static SEXP eval_in(const char *f, SEXP arg, SEXP frame) {
  SEXP args = PROTECT(arg == NULL ? R_NilValue : Rf_cons(arg, R_NilValue));
  SEXP call = PROTECT(Rf_lcons(Rf_install(f), args));
  SETCAR(call, PROTECT(Rf_eval(Rf_install(f), R_BaseEnv)));
  SEXP out = Rf_eval(call, frame);
  UNPROTECT(3);
  return out;
}

static int argument_call(SEXP sym, SEXP frame, SEXP *e, SEXP *env) {
  *e = PROTECT(eval_in("substitute", sym, frame));
  *env = eval_in("parent.frame", NULL, frame);
  UNPROTECT(1);
  return TYPEOF(*e) == LANGSXP;
}

static int written_in_call(SEXP e, SEXP frame) {
  SEXP call = PROTECT(eval_in("sys.call", NULL, frame));
  int found = 0;
  for (SEXP a = CDR(call); !found && a != R_NilValue; a = CDR(a)) {
    found = CAR(a) == e || R_compute_identical(CAR(a), e, 16);
  }
  UNPROTECT(1);
  return found;
}
#endif

// Whether `e` calls, at any depth, by a name that R8 binds, a function other than
// R8's in `env`, or none: the calls among which the Rust scan finds the words.
// `met` holds the last two names of R8's functions met.
static int calls_other(SEXP e, SEXP env, SEXP met[2]) {
  SEXP f = CAR(e);
  int other = 0;
  if (TYPEOF(f) == SYMSXP && f != met[0] && f != met[1] && R_existsVarInFrame(r8_ns, f)) {
    other = !Rf_asLogical(r8_c_is_own(f, r8_get_var(f, r8_ns, R_NilValue), env));
    met[1] = met[0];
    met[0] = f;
  }
  for (SEXP a = CDR(e); !other && a != R_NilValue; a = CDR(a)) {
    other = TYPEOF(CAR(a)) == LANGSXP && calls_other(CAR(a), env, met);
  }
  return other;
}

// Makes each bare call of a word of R8 in the argument `sym` of the function whose
// frame is `frame` a call of R8's function: an argument whose words R finds
// elsewhere is bound to the promise of the expression that calls them as
// `R8::<word>()`. `name` is the argument's in the table of words, both symbols. A
// word that names a function that may be meant is refused.
static void own_words(SEXP sym, SEXP name, SEXP frame) {
  SEXP e = R_NilValue, env = R_NilValue, met[2] = {NULL, NULL};
  if (!argument_call(sym, frame, &e, &env)) {
    return;
  }
  PROTECT(e);
  PROTECT(env);
  if (calls_other(e, env, met) && written_in_call(e, frame)) {
    SEXP own = PROTECT(
      wrap__r8_scan_words(PROTECT(Rf_ScalarString(PRINTNAME(name))), e, env, r8_ns));
    if (TYPEOF(own) == LANGSXP) {
      SEXP to = PROTECT(Rf_ScalarString(PRINTNAME(sym)));
      Rf_eval(PROTECT(Rf_lang5(Rf_install("delayedAssign"), to, own, env, frame)), R_BaseEnv);
      UNPROTECT(2);
    } else if (own != R_NilValue) {
      SEXP unwrap = r8_get_var(Rf_install("unwrap"), r8_ns, R_NilValue);
      Rf_eval(PROTECT(Rf_lang2(unwrap, own)), frame);
      UNPROTECT(1);
    }
    UNPROTECT(2);
  }
  UNPROTECT(2);
}

// `own_words()` of each argument of the function `frame` that `arguments` names.
static SEXP r8_own_words(SEXP frame, SEXP arguments) {
  for (R_xlen_t i = 0; i < XLENGTH(arguments); i++) {
    SEXP sym = Rf_installChar(STRING_ELT(arguments, i));
    own_words(sym, sym, frame);
  }
  return R_NilValue;
}

// The arguments that take words of the functions of R8 that C calls (words.rs).
int r8_word_params(SEXP *keys, SEXP *params, SEXP *names, int capacity);

// `own_words()` of each such argument of a call of `key`, before R evaluates it.
static void own_words_of(SEXP frame, SEXP key) {
  static SEXP keys[24], params[24], names[24];
  static int n = -1;
  if (n < 0) {
    int count = r8_word_params(keys, params, names, 24);
    if (count > 24) {
      r8_fail_arguments(__func__);
    }
    n = count;
  }
  for (int i = 0; i < n; i++) {
    if (keys[i] == key) {
      own_words(params[i], names[i], frame);
    }
  }
}

// The C routines that R calls through `.Call()` on a native symbol:
// list(invoke, exports, construct, find, replaced, find2, find3, call,
// result, upcast, variant, is_variant, type, variant_of, is_value, names,
// require, get, fields, check, native, value, heard, enter, leave, inform,
// companion, set, set_cells, get_cells, namespace, frame_pass, key,
// current, generation, store, keep, ensured,
// is_own, own_words, expose, exit, sensitive).
// R8's `.Call` routines are the Rust code's, registered by extendr; these
// continue a jump, call R_GetCCallable(), evaluate R code, or read the fields
// of Rust-stored values from C frames.
SEXP r8_native_symbols(void) {
  SEXP out = PROTECT(Rf_allocVector(VECSXP, 43));
  SET_VECTOR_ELT(out, 0, native_symbol((DL_FUNC) r8_invoke));
  SET_VECTOR_ELT(out, 1, native_symbol((DL_FUNC) r8_package_exports));
  SET_VECTOR_ELT(out, 2, native_symbol((DL_FUNC) r8_construct_frame));
  SET_VECTOR_ELT(out, 3, native_symbol((DL_FUNC) r8_find));
  SET_VECTOR_ELT(out, 4, native_symbol((DL_FUNC) r8_replaced));
  SET_VECTOR_ELT(out, 5, native_symbol((DL_FUNC) r8_find2));
  SET_VECTOR_ELT(out, 6, native_symbol((DL_FUNC) r8_find3));
  SET_VECTOR_ELT(out, 7, native_symbol((DL_FUNC) r8_call));
  SET_VECTOR_ELT(out, 8, native_symbol((DL_FUNC) r8_result));
  SET_VECTOR_ELT(out, 9, native_symbol((DL_FUNC) r8_upcast));
  SET_VECTOR_ELT(out, 10, native_symbol((DL_FUNC) r8_variant));
  SET_VECTOR_ELT(out, 11, native_symbol((DL_FUNC) r8_is_variant));
  SET_VECTOR_ELT(out, 12, native_symbol((DL_FUNC) r8_c_type));
  SET_VECTOR_ELT(out, 13, native_symbol((DL_FUNC) r8_c_variant));
  SET_VECTOR_ELT(out, 14, native_symbol((DL_FUNC) r8_c_is_value));
  SET_VECTOR_ELT(out, 15, native_symbol((DL_FUNC) r8_c_names));
  SET_VECTOR_ELT(out, 16, native_symbol((DL_FUNC) r8_require));
  SET_VECTOR_ELT(out, 17, native_symbol((DL_FUNC) r8_c_get));
  SET_VECTOR_ELT(out, 18, native_symbol((DL_FUNC) r8_c_fields));
  SET_VECTOR_ELT(out, 19, native_symbol((DL_FUNC) r8_check_call));
  SET_VECTOR_ELT(out, 20, native_symbol((DL_FUNC) r8_native));
  SET_VECTOR_ELT(out, 21, native_symbol((DL_FUNC) r8_value));
  SET_VECTOR_ELT(out, 22, native_symbol((DL_FUNC) r8_c_heard));
  SET_VECTOR_ELT(out, 23, native_symbol((DL_FUNC) r8_c_enter));
  SET_VECTOR_ELT(out, 24, native_symbol((DL_FUNC) r8_c_leave));
  SET_VECTOR_ELT(out, 25, native_symbol((DL_FUNC) r8_c_inform));
  SET_VECTOR_ELT(out, 26, native_symbol((DL_FUNC) r8_companion));
  SET_VECTOR_ELT(out, 27, native_symbol((DL_FUNC) r8_c_set));
  SET_VECTOR_ELT(out, 28, native_symbol((DL_FUNC) r8_c_set_cells));
  SET_VECTOR_ELT(out, 29, native_symbol((DL_FUNC) r8_c_get_cells));
  SET_VECTOR_ELT(out, 30, native_symbol((DL_FUNC) r8_c_namespace));
  SET_VECTOR_ELT(out, 31, native_symbol((DL_FUNC) r8_frame_pass));
  SET_VECTOR_ELT(out, 32, native_symbol((DL_FUNC) r8_key));
  SET_VECTOR_ELT(out, 33, native_symbol((DL_FUNC) r8_current));
  SET_VECTOR_ELT(out, 34, native_symbol((DL_FUNC) r8_generation));
  SET_VECTOR_ELT(out, 35, native_symbol((DL_FUNC) r8_store));
  SET_VECTOR_ELT(out, 36, native_symbol((DL_FUNC) r8_keep));
  SET_VECTOR_ELT(out, 37, native_symbol((DL_FUNC) r8_ensured));
  SET_VECTOR_ELT(out, 38, native_symbol((DL_FUNC) r8_c_is_own));
  SET_VECTOR_ELT(out, 39, native_symbol((DL_FUNC) r8_own_words));
  SET_VECTOR_ELT(out, 40, native_symbol((DL_FUNC) r8_c_expose));
  SET_VECTOR_ELT(out, 41, native_symbol((DL_FUNC) r8_c_exit));
  SET_VECTOR_ELT(out, 42, native_symbol((DL_FUNC) r8_c_sensitive));
  SEXP names = PROTECT(Rf_allocVector(STRSXP, 43));
  SET_STRING_ELT(names, 0, Rf_mkChar("invoke"));
  SET_STRING_ELT(names, 1, Rf_mkChar("exports"));
  SET_STRING_ELT(names, 2, Rf_mkChar("construct"));
  SET_STRING_ELT(names, 3, Rf_mkChar("find"));
  SET_STRING_ELT(names, 4, Rf_mkChar("replaced"));
  SET_STRING_ELT(names, 5, Rf_mkChar("find2"));
  SET_STRING_ELT(names, 6, Rf_mkChar("find3"));
  SET_STRING_ELT(names, 7, Rf_mkChar("call"));
  SET_STRING_ELT(names, 8, Rf_mkChar("result"));
  SET_STRING_ELT(names, 9, Rf_mkChar("upcast"));
  SET_STRING_ELT(names, 10, Rf_mkChar("variant"));
  SET_STRING_ELT(names, 11, Rf_mkChar("is_variant"));
  SET_STRING_ELT(names, 12, Rf_mkChar("type"));
  SET_STRING_ELT(names, 13, Rf_mkChar("variant_of"));
  SET_STRING_ELT(names, 14, Rf_mkChar("is_value"));
  SET_STRING_ELT(names, 15, Rf_mkChar("names"));
  SET_STRING_ELT(names, 16, Rf_mkChar("require"));
  SET_STRING_ELT(names, 17, Rf_mkChar("get"));
  SET_STRING_ELT(names, 18, Rf_mkChar("fields"));
  SET_STRING_ELT(names, 19, Rf_mkChar("check"));
  SET_STRING_ELT(names, 20, Rf_mkChar("native"));
  SET_STRING_ELT(names, 21, Rf_mkChar("value"));
  SET_STRING_ELT(names, 22, Rf_mkChar("heard"));
  SET_STRING_ELT(names, 23, Rf_mkChar("enter"));
  SET_STRING_ELT(names, 24, Rf_mkChar("leave"));
  SET_STRING_ELT(names, 25, Rf_mkChar("inform"));
  SET_STRING_ELT(names, 26, Rf_mkChar("companion"));
  SET_STRING_ELT(names, 27, Rf_mkChar("set"));
  SET_STRING_ELT(names, 28, Rf_mkChar("set_cells"));
  SET_STRING_ELT(names, 29, Rf_mkChar("get_cells"));
  SET_STRING_ELT(names, 30, Rf_mkChar("namespace"));
  SET_STRING_ELT(names, 31, Rf_mkChar("frame_pass"));
  SET_STRING_ELT(names, 32, Rf_mkChar("key"));
  SET_STRING_ELT(names, 33, Rf_mkChar("current"));
  SET_STRING_ELT(names, 34, Rf_mkChar("generation"));
  SET_STRING_ELT(names, 35, Rf_mkChar("store"));
  SET_STRING_ELT(names, 36, Rf_mkChar("keep"));
  SET_STRING_ELT(names, 37, Rf_mkChar("ensured"));
  SET_STRING_ELT(names, 38, Rf_mkChar("is_own"));
  SET_STRING_ELT(names, 39, Rf_mkChar("own_words"));
  SET_STRING_ELT(names, 40, Rf_mkChar("expose"));
  SET_STRING_ELT(names, 41, Rf_mkChar("exit"));
  SET_STRING_ELT(names, 42, Rf_mkChar("sensitive"));
  Rf_setAttrib(out, R_NamesSymbol, names);
  UNPROTECT(2);
  return out;
}
