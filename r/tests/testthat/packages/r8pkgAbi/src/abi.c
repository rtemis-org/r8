// abi.c
// ::r8pkgAbi::
// 2026- EDG rtemis.org

// Calls of the functions of R8's binary interface, from code that R8 does not
// know, and exports tables that R8 refuses, made from that of r8pkgR.

#include <stdio.h>
#include <string.h>

#define R8_INTERNAL_ABI
#include <R8.h>

// Identifies this shared object, whose exports R8 does not hold.
static const char abi_module = 0;

// An impl function that raises an R error, which R8Api.protect catches and R8
// continues once the function returns.
static SEXP raise_na(void *data) {
  (void) data;
  Rf_error("`by` is NA");
  return R_NilValue;
}

static R8Status raising_impl(const R8CallInputs *inputs, const SEXP *args, size_t nargs,
                             SEXP *result, R8Error *err) {
  (void) inputs;
  (void) args;
  (void) nargs;
  return R8_api()->protect(raise_na, NULL, result, err);
}

// The statuses and codes of the calls that `holding_impl()` makes after its
// R8Api.protect caught a jump, and the runs of the callback of its second
// protection.
static int held_status[2];
static char held_code[2][32];
static int held_runs = 0;

static SEXP count_run(void *data) {
  (void) data;
  held_runs++;
  return R_NilValue;
}

// An impl function whose R8Api.protect catches a jump of R, which R8 holds;
// it then calls R8Api.protect and R8Api.with_fields, which refuse to run
// while the jump is held, and returns R8_UNWIND.
static R8Status holding_impl(const R8CallInputs *inputs, const SEXP *args, size_t nargs,
                             SEXP *result, R8Error *err) {
  (void) inputs;
  (void) nargs;
  const R8Api *api = R8_api();
  R8Status status = api->protect(raise_na, NULL, result, err);
  R8Error again = {{0}, {0}};
  SEXP value = R_NilValue;
  held_runs = 0;
  held_status[0] = api->protect(count_run, NULL, &value, &again);
  snprintf(held_code[0], sizeof(held_code[0]), "%s", again.code);
  held_status[1] = api->with_fields(args[0], R_NilValue, &value, &again);
  snprintf(held_code[1], sizeof(held_code[1]), "%s", again.code);
  return status;
}

// Codec functions that raise an R error through R8Api.protect; R8 holds the
// jump, since it calls them inside a scope.
static R8Status raising_from_fields(const SEXP *fields, size_t n, void **state, R8Error *err) {
  (void) fields;
  (void) n;
  (void) state;
  SEXP value = R_NilValue;
  return R8_api()->protect(raise_na, NULL, &value, err);
}

// A codec's `from_fields` that replaces the fields of another value through
// R8Api.with_fields, as `abi_serve()` states them, and builds its state by
// r8pkgR's function.
static SEXP served = NULL;
static R8Status (*built_from_fields)(const SEXP *, size_t, void **, R8Error *) = NULL;

static R8Status serving_from_fields(const SEXP *fields, size_t n, void **state, R8Error *err) {
  SEXP value = R_NilValue;
  R8Status status = R8_api()->with_fields(VECTOR_ELT(served, 0), VECTOR_ELT(served, 1), &value, err);
  return status == R8_OK ? built_from_fields(fields, n, state, err) : status;
}

// Sets the value `x` and the named list `fields` of `serving_from_fields()`.
static SEXP abi_serve(SEXP x, SEXP fields) {
  served = PROTECT(Rf_allocVector(VECSXP, 2));
  SET_VECTOR_ELT(served, 0, x);
  SET_VECTOR_ELT(served, 1, fields);
  R_PreserveObject(served);
  UNPROTECT(1);
  return R_NilValue;
}

static R8Status raising_get_field(const void *state, SEXP owner, const char *field, SEXP *value,
                                  R8Error *err) {
  (void) state;
  (void) owner;
  (void) field;
  return R8_api()->protect(raise_na, NULL, value, err);
}

static SEXP signal_reading(void *data) {
  (void) data;
  SEXP call = PROTECT(Rf_lang2(Rf_install("message"), Rf_mkString("a field is read")));
  Rf_eval(call, R_BaseEnv);
  UNPROTECT(1);
  return R_NilValue;
}

// A codec's `get_field` that signals a message, which a handler of R may
// leave by a restart or by `tryCatch()`.
static R8Status messaging_get_field(const void *state, SEXP owner, const char *field, SEXP *value,
                                    R8Error *err) {
  (void) state;
  (void) owner;
  (void) field;
  return R8_api()->protect(signal_reading, NULL, value, err);
}

// A codec's `get_field` that returns R8_ERROR with its own message and code.
static R8Status failing_get_field(const void *state, SEXP owner, const char *field, SEXP *value,
                                  R8Error *err) {
  (void) state;
  (void) owner;
  (void) value;
  snprintf(err->message, sizeof(err->message), "field `%s` is out of reach", field);
  snprintf(err->code, sizeof(err->code), "out_of_reach");
  return R8_ERROR;
}

// A codec's `get_field` that returns R8's protocol signal `state_not_lent`
// with R8_ERROR, a signal that its caller handles.
static R8Status signaling_get_field(const void *state, SEXP owner, const char *field,
                                    SEXP *value, R8Error *err) {
  (void) state;
  (void) owner;
  (void) field;
  (void) value;
  snprintf(err->message, sizeof(err->message), "the state is not this module's to read");
  snprintf(err->code, sizeof(err->code), "%s", R8_CODE_STATE_NOT_LENT);
  return R8_ERROR;
}

// Enum codecs' `variant` functions that name one variant for every state:
// `Hexagon`, which `pkgr::Resampler` does not declare, and `Loocv`, which it
// declares.
static const char *hexagon_variant(const void *state) {
  (void) state;
  return "Hexagon";
}

static const char *loocv_variant(const void *state) {
  (void) state;
  return "Loocv";
}

// A codec's `from_reader` that reads the root node, an object, as a string,
// and returns the reader's report unchanged.
static R8Status string_from_reader(const R8Reader *reader, R8Node root, void **state,
                                   R8Error *err) {
  (void) state;
  const char *utf8 = NULL;
  size_t len = 0;
  return reader->string(reader->context, root, &utf8, &len, err);
}

enum { MAX_IMPLS = 64, MAX_TYPES = 16 };

// The exports table of r8pkgR with one change, by `kind`: 1 repeats an entry, 2
// has a NULL function, 3 omits the methods of an impl but the first, 4 has no
// position, 5 a position of an unknown kind, 6 a class of R, 7 an unknown method, 8
// an entry without a signature, 9 a table of an earlier header, 10 entries of
// one, 11 no declaration record, 12 no module, 13 a codec of another module, 14
// a codec without `from_reader`, 15 a codec that sets an enum's members, 16 a
// codec without a declaration, 17 an impl function that raises an R error, 18
// an impl function that calls R8's API while R8 holds a jump, 19 a codec of
// `pkgr::Signal` whose `from_fields` raises an R error, 20 one whose
// `get_field` does, 21 one whose `get_field` returns R8_ERROR, 22 one whose
// `get_field` returns a protocol signal with R8_ERROR, and 23 and 24 codecs
// of `pkgr::Resampler` whose `variant` names `Hexagon` and `Loocv` for every
// state, 25 a codec of `pkgr::Signal` whose `from_reader` reads its root node
// as a string, 26 one whose `from_fields` calls R8Api.with_fields, and 27 a
// codec of `pkgr::Interval` whose `get_field` signals a message.
static SEXP abi_table(SEXP kind) {
  static R8ImplEntry impls[MAX_IMPLS];
  static R8Codec types[MAX_TYPES];
  static R8Exports table;
  static R8Position position;
  int k = Rf_asInteger(kind);
  R8ExportsFn fn = (R8ExportsFn) (void (*)(void)) R_GetCCallable("r8pkgR", "r8_exports");
  table = *fn();
  if (table.n_impls > MAX_IMPLS || table.n_types > MAX_TYPES) {
    Rf_error("r8pkgR exports more entries than abi.c holds");
  }
  memcpy(impls, table.impls, table.n_impls * sizeof(R8ImplEntry));
  memcpy(types, table.types, table.n_types * sizeof(R8Codec));
  table.impls = impls;
  table.types = types;
  // The entries of pkgr::Norm, whose three methods come first, for Signal.
  position = *impls[0].positions;
  switch (k) {
  case 1:
    impls[1] = impls[0];
    break;
  case 2:
    impls[0].call = NULL;
    break;
  case 3:
    impls[2] = impls[0];
    table.impls = impls + 2;
    table.n_impls -= 2;
    break;
  case 4:
    impls[0].n_positions = 0;
    break;
  case 5:
    position.kind = 9;
    impls[0].positions = &position;
    break;
  case 6:
    position = (R8Position) {R8_POSITION_CLASS, "numeric", NULL, "implicit"};
    impls[0].positions = &position;
    break;
  case 7:
    impls[0].method = "norm";
    break;
  case 8:
    impls[0].signature = NULL;
    break;
  case 9:
    table.size = (uint32_t) offsetof(R8Exports, impl_size);
    break;
  case 10:
    table.impl_size = offsetof(R8ImplEntry, signature);
    break;
  case 11:
    table.ir_record = NULL;
    break;
  case 12:
    table.module = NULL;
    break;
  case 13:
    types[0].module = &abi_module;
    break;
  case 14:
    types[0].from_reader = NULL;
    break;
  case 15:
    types[0].variant = types[1].variant;
    types[0].from_variant = types[1].from_variant;
    break;
  case 16:
    types[0].type_name = "pkgr::None";
    break;
  case 17:
    impls[0].call = raising_impl;
    break;
  case 18:
    impls[0].call = holding_impl;
    break;
  case 19:
    types[0].from_fields = raising_from_fields;
    break;
  case 20:
    types[0].get_field = raising_get_field;
    break;
  case 21:
    types[0].get_field = failing_get_field;
    break;
  case 22:
    types[0].get_field = signaling_get_field;
    break;
  case 23:
    types[1].variant = hexagon_variant;
    break;
  case 24:
    types[1].variant = loocv_variant;
    break;
  case 25:
    types[0].from_reader = string_from_reader;
    break;
  case 26:
    built_from_fields = types[0].from_fields;
    types[0].from_fields = serving_from_fields;
    break;
  case 27:
    // A type with a rule, whose fields R8 reads when compiled code makes a
    // value.
    for (size_t i = 0; i < table.n_types; i++) {
      if (strcmp(types[i].type_name, "pkgr::Interval") == 0) {
        types[i].get_field = messaging_get_field;
      }
    }
    break;
  default:
    break;
  }
  return R_MakeExternalPtr(&table, Rf_install("r8_exports"), R_NilValue);
}

static SEXP abi_protect_status(void) {
  SEXP value = R_NilValue;
  R8Error err = {{0}, {0}};
  return Rf_ScalarInteger(R8_api()->protect(raise_na, NULL, &value, &err));
}

// The status and the code of each call of `holding_impl()` after its jump,
// and the runs of the second protection's callback.
static SEXP abi_held_calls(void) {
  SEXP out = PROTECT(Rf_allocVector(STRSXP, 5));
  char status[16];
  for (int i = 0; i < 2; i++) {
    snprintf(status, sizeof(status), "%d", held_status[i]);
    SET_STRING_ELT(out, 2 * i, Rf_mkChar(status));
    SET_STRING_ELT(out, 2 * i + 1, Rf_mkChar(held_code[i]));
  }
  snprintf(status, sizeof(status), "%d", held_runs);
  SET_STRING_ELT(out, 4, Rf_mkChar(status));
  UNPROTECT(1);
  return out;
}

// The code and the message that R8Api.value_state, or upcast_state with
// `upcast`, reports; two empty strings where it lends the state.
static SEXP abi_lend(SEXP x, SEXP type, SEXP upcast) {
  const R8Api *api = R8_api();
  const void *state = NULL;
  R8Error err = {{0}, {0}};
  const char *name = CHAR(STRING_ELT(type, 0));
  R8Status status = Rf_asLogical(upcast) == 1
                        ? api->upcast_state(x, name, &abi_module, &state, &err)
                        : api->value_state(x, name, &abi_module, &state, &err);
  SEXP out = PROTECT(Rf_allocVector(STRSXP, 2));
  SET_STRING_ELT(out, 0, Rf_mkChar(status == R8_OK ? "" : err.code));
  SET_STRING_ELT(out, 1, Rf_mkChar(status == R8_OK ? "" : err.message));
  UNPROTECT(1);
  return out;
}

static SEXP abi_wrap(SEXP type) {
  // A state that R8 refuses stays the caller's.
  static char state = 0;
  SEXP value = R_NilValue;
  R8Error err = {{0}, {0}};
  R8Status status =
      R8_api()->new_value(CHAR(STRING_ELT(type, 0)), &abi_module, &state, &value, &err);
  return Rf_mkString(status == R8_OK ? "" : err.code);
}

// The code and the message that R8Api.new_value reports for a state wrapped
// as a value of `type` under the module of r8pkgR, whose codecs build the
// states of its types; R8 refuses the state, which stays the caller's.
static SEXP abi_wrap_in_r8pkgR(SEXP type) {
  static char state = 0;
  R8ExportsFn fn = (R8ExportsFn) (void (*)(void)) R_GetCCallable("r8pkgR", "r8_exports");
  SEXP value = R_NilValue;
  R8Error err = {{0}, {0}};
  R8Status status =
      R8_api()->new_value(CHAR(STRING_ELT(type, 0)), fn()->module, &state, &value, &err);
  SEXP out = PROTECT(Rf_allocVector(STRSXP, 2));
  SET_STRING_ELT(out, 0, Rf_mkChar(status == R8_OK ? "" : err.code));
  SET_STRING_ELT(out, 1, Rf_mkChar(status == R8_OK ? "" : err.message));
  UNPROTECT(1);
  return out;
}

static SEXP abi_of_fields(SEXP type, SEXP variant, SEXP hash, SEXP fields) {
  const R8Api *api = R8_api();
  R8Error err = {{0}, {0}};
  SEXP value = R_NilValue;
  // R8 takes the list.
  SEXP list = PROTECT(Rf_shallow_duplicate(fields));
  R8Status status = api->value_of_fields(
      CHAR(STRING_ELT(type, 0)), variant == R_NilValue ? NULL : CHAR(STRING_ELT(variant, 0)),
      RAW(hash), list, &value, &err);
  UNPROTECT(1);
  return status == R8_OK ? value : Rf_mkString(err.code);
}

static SEXP abi_with_fields(SEXP x, SEXP fields) {
  const R8Api *api = R8_api();
  R8Error err = {{0}, {0}};
  SEXP value = R_NilValue;
  if (api->with_fields(x, fields, &value, &err) == R8_OK) {
    return value;
  }
  SEXP out = PROTECT(Rf_allocVector(STRSXP, 2));
  SET_STRING_ELT(out, 0, Rf_mkChar(err.code));
  SET_STRING_ELT(out, 1, Rf_mkChar(err.message));
  UNPROTECT(1);
  return out;
}

static SEXP call_function(void *f) {
  SEXP call = PROTECT(Rf_lang1((SEXP) f));
  SEXP value = Rf_eval(call, R_GlobalEnv);
  UNPROTECT(1);
  return value;
}

// The value of `abi_with_fields()` after a call of the R function `f`, without
// arguments, through R8Api.protect, as a compiled body calls one.
static SEXP abi_call_then_fields(SEXP f, SEXP x, SEXP fields) {
  R8Error err = {{0}, {0}};
  SEXP value = R_NilValue;
  if (R8_api()->protect(call_function, f, &value, &err) != R8_OK) {
    return Rf_mkString(err.code);
  }
  return abi_with_fields(x, fields);
}

static SEXP abi_pin(SEXP record) {
  R8Error err = {{0}, {0}};
  R8Status status =
      R8_api()->pin(&abi_module, RAW(record), (size_t) XLENGTH(record), &err);
  return Rf_mkString(status == R8_OK ? "" : err.code);
}

// The code and the message of each refusal of R8Api.protect and
// R8Api.view_doubles for a null pointer or a length above R's: protect with
// no function; a view with no `value`; a view with no `data` of 3 items; and
// a view of R_XLEN_T_MAX + 1 items.
static SEXP abi_refusals(void) {
  const R8Api *api = R8_api();
  static const double data[1] = {0};
  R8Error err[4] = {{{0}, {0}}, {{0}, {0}}, {{0}, {0}}, {{0}, {0}}};
  SEXP value = R_NilValue;
  api->protect(NULL, NULL, &value, &err[0]);
  api->view_doubles(R_NilValue, data, 1, NULL, &err[1]);
  api->view_doubles(R_NilValue, NULL, 3, &value, &err[2]);
  api->view_doubles(R_NilValue, data, (size_t) R_XLEN_T_MAX + 1, &value, &err[3]);
  SEXP out = PROTECT(Rf_allocVector(STRSXP, 8));
  for (int i = 0; i < 4; i++) {
    SET_STRING_ELT(out, 2 * i, Rf_mkChar(err[i].code));
    SET_STRING_ELT(out, 2 * i + 1, Rf_mkChar(err[i].message));
  }
  UNPROTECT(1);
  return out;
}

// The code and the message of the error of r8pkgR's first impl function,
// `magnitude` of `pkgr::Norm`, which declares one argument, called with none.
static SEXP abi_call_without_arguments(void) {
  R8ExportsFn fn = (R8ExportsFn) (void (*)(void)) R_GetCCallable("r8pkgR", "r8_exports");
  SEXP result = R_NilValue;
  R8Error err = {{0}, {0}};
  R8Status status = fn()->impls[0].call(NULL, NULL, 0, &result, &err);
  SEXP out = PROTECT(Rf_allocVector(STRSXP, 2));
  SET_STRING_ELT(out, 0, Rf_mkChar(status == R8_OK ? "" : err.code));
  SET_STRING_ELT(out, 1, Rf_mkChar(status == R8_OK ? "" : err.message));
  UNPROTECT(1);
  return out;
}

// Writes the first string of `value` into the character vector `x` in place,
// as a package's C code may do to a vector that it is given.
static SEXP abi_set_first(SEXP x, SEXP value) {
  SET_STRING_ELT(x, 0, STRING_ELT(value, 0));
  return x;
}

static const R_CallMethodDef call_methods[] = {
    {"abi_table", (DL_FUNC) &abi_table, 1},
    {"abi_protect_status", (DL_FUNC) &abi_protect_status, 0},
    {"abi_held_calls", (DL_FUNC) &abi_held_calls, 0},
    {"abi_lend", (DL_FUNC) &abi_lend, 3},
    {"abi_wrap", (DL_FUNC) &abi_wrap, 1},
    {"abi_wrap_in_r8pkgR", (DL_FUNC) &abi_wrap_in_r8pkgR, 1},
    {"abi_of_fields", (DL_FUNC) &abi_of_fields, 4},
    {"abi_with_fields", (DL_FUNC) &abi_with_fields, 2},
    {"abi_serve", (DL_FUNC) &abi_serve, 2},
    {"abi_call_then_fields", (DL_FUNC) &abi_call_then_fields, 3},
    {"abi_pin", (DL_FUNC) &abi_pin, 1},
    {"abi_set_first", (DL_FUNC) &abi_set_first, 2},
    {"abi_refusals", (DL_FUNC) &abi_refusals, 0},
    {"abi_call_without_arguments", (DL_FUNC) &abi_call_without_arguments, 0},
    {NULL, NULL, 0},
};

void R_init_r8pkgAbi(DllInfo *dll) {
  R_registerRoutines(dll, NULL, call_methods, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
}
