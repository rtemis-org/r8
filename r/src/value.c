// value.c
// ::R8::
// 2026- EDG rtemis.org

// R8 values. A value is an ALTLIST whose fields and identity are in its data
// slots, which R code does not reach; its attributes are `names` and `class`,
// for R's own functions.
//
// An R-stored value is of the class `r8_value`: data1 is the list of its fields,
// and data2 its identity, or R_NilValue once an element was written, which makes
// the object a list as any other. A Rust-stored value is of the class `r8_rust`
// (rust_stored.c).
//
// An identity is a list that every value of one declaration, of one variant of
// an enum, and of one check by the codecs shares, kept for the session in
// `identities`, which holds the list of a type's identities under the symbol of
// its qualified name:
//
//   type         the qualified name, one string
//   variant      the variant of an enum, one string, or NULL
//   names        the names of the fields
//   like         a list with the attributes of a value
//   record       an external pointer that every identity of the type and the
//                declaration shares: its tag is the declaration, list(hash,
//                ancestors), the 32 bytes of the declaration hash, a raw
//                vector, and the ancestors of the type, the nearest first;
//                its protected value is the declaration record of the
//                declarations that its values were made under, a raw vector
//                (`rtemis_r8::canonical::declaration_record`); and its address
//                holds those declarations decoded, once value.rs reads them
//   stamp        c(generation, standing, checked): what value.rs found at a
//                generation of the registry (`Standing`), and the number of the
//                latest registration of codecs that the values are checked
//                under, 0 for none, as for a value read from a stream
//   base         in a table's value, the identity of its type, or NULL
//   metadata     in a table's value, an external pointer to its metadata, the
//                type that each column stores and the facts of each column
//                (`rtemis_r8::metadata::TableMetadata`), which its finalizer
//                frees; NULL where no column stores a type or a fact
//   sensitive    the fields that `r8expose()` alone reads, or the columns of a table
//                whose cells no read gives, numbers: the generation of the registry
//                at which they were found, then their positions from 0 in increasing
//                order; NULL before the first read
//
// A value of a table has its own columns, so its identity is its own: it holds
// the names of its columns, takes the other parts from the identity of its type,
// its `base`, and is no part of `identities`. The values that operations on the
// rows give share it, and it is freed with them. A value with the columns that
// its type declares, all of them and no other, has the identity of the type.

#define R8_INTERNAL_ABI
#include <R8.h>
#include <string.h>
#include <R_ext/Altrep.h>

enum {
  ID_TYPE,
  ID_VARIANT,
  ID_NAMES,
  ID_LIKE,
  ID_RECORD,
  ID_STAMP,
  ID_BASE,
  ID_METADATA,
  ID_SENSITIVE,
  ID_LENGTH
};

// The number that stands for a check under any registration of codecs in a
// search of the identities that the session holds.
#define ANY_CHECK -1.0

static R_altrep_class_t value_class;

// The identities of the session, an environment that holds a list of the
// identities of each type by the symbol of its qualified name.
static SEXP identities = NULL;

// The identity in a Rust-stored value, or R_NilValue for any other object
// (rust_stored.c).
SEXP r8_rust_stored_id(SEXP x);
SEXP r8_rust_stored_streamed_fields(SEXP x);
int r8_is_rust_stored(SEXP x);
// Whether `x` is base R's wrapper of a vector (attrib.c).
int r8_is_base_wrapper(SEXP x);

// The value of `sym` in `env`, or `absent` (view.c).
SEXP r8_get_var(SEXP sym, SEXP env, SEXP absent);

static int same_strings(SEXP a, SEXP b) {
  if (a == b) {
    return 1;
  }
  if (TYPEOF(a) != STRSXP || TYPEOF(b) != STRSXP || XLENGTH(a) != XLENGTH(b)) {
    return 0;
  }
  R_xlen_t n = XLENGTH(a);
  for (R_xlen_t i = 0; i < n; i++) {
    if (STRING_ELT(a, i) != STRING_ELT(b, i)) {
      return 0;
    }
  }
  return 1;
}

// A list with the attributes `names` and `cls`.
static SEXP like_list(SEXP names, SEXP cls) {
  SEXP like = PROTECT(Rf_allocVector(VECSXP, XLENGTH(names)));
  Rf_setAttrib(like, R_NamesSymbol, names);
  Rf_setAttrib(like, R_ClassSymbol, cls);
  MARK_NOT_MUTABLE(names);
  if (cls != R_NilValue) {
    MARK_NOT_MUTABLE(cls);
  }
  MARK_NOT_MUTABLE(like);
  UNPROTECT(1);
  return like;
}

// Whether the record pointers `a` and `b` name one declaration: the same 32
// bytes of its hash and the same ancestors. A pointer read from a stream is
// checked for the form of its declaration before it is compared
// (`r8_declaration_record_check()`).
static int same_declaration(SEXP a, SEXP b) {
  SEXP x = R_ExternalPtrTag(a), y = R_ExternalPtrTag(b);
  return a == b || (memcmp(RAW(VECTOR_ELT(x, 0)), RAW(VECTOR_ELT(y, 0)), 32) == 0 &&
                    same_strings(VECTOR_ELT(x, 1), VECTOR_ELT(y, 1)));
}

// The identity that the session holds of the values of the type whose qualified
// name is the symbol `sym`, of the variant `variant`, R_NilValue for a struct,
// or of any variant where `variant` is NULL, whose declaration is that of the
// record pointer `record` and whose values are checked under the registration
// `checked` of codecs, or under any for ANY_CHECK; R_NilValue when it holds
// none. A value read from a stream names its type by a symbol, which R interns
// as it reads it.
SEXP r8_held_identity(SEXP sym, SEXP variant, SEXP record, double checked) {
  SEXP held = r8_get_var(sym, identities, R_NilValue);
  R_xlen_t n = held == R_NilValue ? 0 : XLENGTH(held);
  for (R_xlen_t i = 0; i < n; i++) {
    SEXP id = VECTOR_ELT(held, i);
    if ((checked == ANY_CHECK || REAL(VECTOR_ELT(id, ID_STAMP))[2] == checked) &&
        same_declaration(VECTOR_ELT(id, ID_RECORD), record) &&
        (variant == NULL || same_strings(VECTOR_ELT(id, ID_VARIANT), variant))) {
      return id;
    }
  }
  return R_NilValue;
}

// The identity of the values of `type`, a string whose symbol is `sym`, and of
// the variant `variant` or R_NilValue, whose fields are `names`, with the record
// pointer `record`, which names its declaration: the one that the session holds,
// or a new one, which takes the record that the identities of its type and
// declaration hold, or `record` for the first of them, and the vectors of names
// and of the class that those of its variant hold, where they are equal, so that
// a value whose identity another one replaces (`r8_value_set_identity()`) holds
// the vectors of its identity (`has_attributes()`). `cls` is the class vector of
// its values; that of a registered declaration (`registered`) replaces another
// that the identity holds, which an object read from a stream gave it. Its
// values are checked under the registration `checked` of codecs.
SEXP r8_identity(SEXP sym, SEXP type, SEXP variant, SEXP names, SEXP cls, SEXP record,
                 int registered, double checked) {
  SEXP found = r8_held_identity(sym, variant, record, checked);
  if (found != R_NilValue) {
    SEXP like = VECTOR_ELT(found, ID_LIKE);
    if (registered && !same_strings(Rf_getAttrib(like, R_ClassSymbol), cls)) {
      SET_VECTOR_ELT(found, ID_LIKE, like_list(VECTOR_ELT(found, ID_NAMES), cls));
    }
    return found;
  }
  SEXP held = PROTECT(r8_get_var(sym, identities, R_NilValue));
  SEXP same = r8_held_identity(sym, NULL, record, ANY_CHECK);
  SEXP other = r8_held_identity(sym, variant, record, ANY_CHECK);
  if (other != R_NilValue) {
    SEXP own = VECTOR_ELT(other, ID_NAMES);
    SEXP own_cls = Rf_getAttrib(VECTOR_ELT(other, ID_LIKE), R_ClassSymbol);
    names = same_strings(own, names) ? own : names;
    cls = same_strings(own_cls, cls) ? own_cls : cls;
  }
  R_xlen_t n = held == R_NilValue ? 0 : XLENGTH(held);
  SEXP id = PROTECT(Rf_allocVector(VECSXP, ID_LENGTH));
  SET_VECTOR_ELT(id, ID_TYPE, type);
  SET_VECTOR_ELT(id, ID_VARIANT, variant);
  SET_VECTOR_ELT(id, ID_NAMES, names);
  SET_VECTOR_ELT(id, ID_RECORD, same == R_NilValue ? record : VECTOR_ELT(same, ID_RECORD));
  SET_VECTOR_ELT(id, ID_LIKE, like_list(names, cls));
  SEXP stamp = Rf_allocVector(REALSXP, 3);
  SET_VECTOR_ELT(id, ID_STAMP, stamp);
  REAL(stamp)[0] = -1;
  REAL(stamp)[1] = 0;
  REAL(stamp)[2] = checked;
  MARK_NOT_MUTABLE(type);
  if (variant != R_NilValue) {
    MARK_NOT_MUTABLE(variant);
  }
  SEXP grown = PROTECT(Rf_allocVector(VECSXP, n + 1));
  for (R_xlen_t i = 0; i < n; i++) {
    SET_VECTOR_ELT(grown, i, VECTOR_ELT(held, i));
  }
  SET_VECTOR_ELT(grown, n, id);
  Rf_defineVar(sym, grown, identities);
  UNPROTECT(3);
  return id;
}

// The identity of a table's value whose columns are `names` and whose metadata
// is `metadata`, an external pointer or NULL, of the type whose identity is
// `base`.
SEXP r8_table_identity(SEXP base, SEXP names, SEXP metadata) {
  if (metadata == R_NilValue && same_strings(VECTOR_ELT(base, ID_NAMES), names)) {
    return base;
  }
  SEXP id = PROTECT(Rf_allocVector(VECSXP, ID_LENGTH));
  for (int i = 0; i < ID_BASE; i++) {
    SET_VECTOR_ELT(id, i, VECTOR_ELT(base, i));
  }
  SET_VECTOR_ELT(id, ID_NAMES, names);
  SEXP cls = Rf_getAttrib(VECTOR_ELT(base, ID_LIKE), R_ClassSymbol);
  SET_VECTOR_ELT(id, ID_LIKE, like_list(names, cls));
  SET_VECTOR_ELT(id, ID_BASE, base);
  SET_VECTOR_ELT(id, ID_METADATA, metadata);
  MARK_NOT_MUTABLE(names);
  UNPROTECT(1);
  return id;
}

// The identity of the values of the declaration and the variant of `id`, an
// identity of `identities`, that are checked under the registration `checked` of
// codecs.
SEXP r8_checked_identity(SEXP id, double checked) {
  SEXP type = VECTOR_ELT(id, ID_TYPE);
  SEXP cls = Rf_getAttrib(VECTOR_ELT(id, ID_LIKE), R_ClassSymbol);
  return r8_identity(Rf_installTrChar(STRING_ELT(type, 0)), type, VECTOR_ELT(id, ID_VARIANT),
                     VECTOR_ELT(id, ID_NAMES), cls, VECTOR_ELT(id, ID_RECORD), 0, checked);
}

// Whether the attributes of `x`, which R code can set, are those of a value of
// the identity `id`: the names of its fields, and a class vector that holds
// `r8_value`, which unclass() removes.
static int has_attributes(SEXP x, SEXP id) {
  SEXP names = Rf_getAttrib(x, R_NamesSymbol);
  SEXP own = VECTOR_ELT(id, ID_NAMES);
  if (names != own && !(names == R_NilValue ? XLENGTH(own) == 0 : same_strings(names, own))) {
    return 0;
  }
  SEXP cls = Rf_getAttrib(x, R_ClassSymbol);
  return cls == Rf_getAttrib(VECTOR_ELT(id, ID_LIKE), R_ClassSymbol) ||
         Rf_inherits(x, "r8_value");
}

// Whether `x` is an object of R8's classes of values, R-stored or Rust-stored.
static int value_object(SEXP x) {
  return ALTREP(x) && (R_altrep_inherits(x, value_class) || r8_is_rust_stored(x));
}

// The object of R8's classes of values that `x` is or holds: `x`, or the one
// inside base R's wrappers of `x` (r8_is_base_wrapper()), which R puts around a
// value of 64 or more fields or columns that a complex assignment, such as
// `w$x <- 1` in a function, or `attr<-` copies; `x` for any other object. A
// wrapper holds the attributes of the object, so the names and the class of a
// value are read from `x`, and its elements are read through it.
SEXP r8_value_object(SEXP x) {
  if (value_object(x)) {
    return x;
  }
  SEXP v = x;
  while (r8_is_base_wrapper(v)) {
    v = R_altrep_data1(v);
    if (value_object(v)) {
      return v;
    }
  }
  return x;
}

// The identity of `x`, or R_NilValue for an object that is not a value: one
// of another class, one whose elements were written, and one without the names
// or the class of a value.
SEXP r8_value_id(SEXP x) {
  SEXP v = r8_value_object(x);
  if (!ALTREP(v)) {
    return R_NilValue;
  }
  SEXP id = R_altrep_inherits(v, value_class) ? R_altrep_data2(v) : r8_rust_stored_id(v);
  return id != R_NilValue && has_attributes(x, id) ? id : R_NilValue;
}

// Sets the identity of the value `x`, in place, to `id`, one of the same
// declaration and variant (value.rs, `admit()`). A copy of a Rust-stored value
// shares the pointer that holds the identity, and a copy of an R-stored value
// keeps its own.
void r8_value_set_identity(SEXP x, SEXP id) {
  SEXP v = r8_value_object(x);
  if (R_altrep_inherits(v, value_class)) {
    R_set_altrep_data2(v, id);
  } else {
    R_SetExternalPtrTag(R_altrep_data1(v), id);
  }
}

// The list from which the fields of `x` are read: the fields of an R-stored
// value, and `x` itself for any other object.
SEXP r8_value_fields(SEXP x) {
  SEXP v = r8_value_object(x);
  return ALTREP(v) && R_altrep_inherits(v, value_class) ? R_altrep_data1(v) : x;
}

// A value of the identity `id` over `fields`, a list without attributes that
// nothing else writes.
SEXP r8_value_new(SEXP fields, SEXP id) {
  MARK_NOT_MUTABLE(fields);
  SEXP x = PROTECT(R_new_altrep(value_class, fields, id));
  SHALLOW_DUPLICATE_ATTRIB(x, VECTOR_ELT(id, ID_LIKE));
  UNPROTECT(1);
  return x;
}

static R_xlen_t value_Length(SEXP x) { return XLENGTH(R_altrep_data1(x)); }

static SEXP value_Elt(SEXP x, R_xlen_t i) { return VECTOR_ELT(R_altrep_data1(x), i); }

// An element that is written again with itself, as data.table::copy() does,
// leaves the value as it is. Any other element gives the object a list of its
// own and takes its identity.
static void value_Set_elt(SEXP x, R_xlen_t i, SEXP v) {
  if (VECTOR_ELT(R_altrep_data1(x), i) == v) {
    return;
  }
  if (R_altrep_data2(x) != R_NilValue) {
    PROTECT(v);
    R_set_altrep_data1(x, Rf_shallow_duplicate(R_altrep_data1(x)));
    R_set_altrep_data2(x, R_NilValue);
    UNPROTECT(1);
  }
  SET_VECTOR_ELT(R_altrep_data1(x), i, v);
}

// A copy of a value shares its fields; R copies the attributes.
static SEXP value_Duplicate(SEXP x, Rboolean deep) {
  SEXP id = R_altrep_data2(x);
  if (id != R_NilValue) {
    return R_new_altrep(value_class, R_altrep_data1(x), id);
  }
  SEXP fields = PROTECT(Rf_shallow_duplicate(R_altrep_data1(x)));
  SEXP ans = R_new_altrep(value_class, fields, R_NilValue);
  UNPROTECT(1);
  return ans;
}

// The parts of an identity in a stream: symbols and the record's external
// pointer, which R writes once per stream and refers to afterwards, so a
// declaration and its record are written once for any number of values.
static SEXP as_symbol(SEXP string) {
  return string == R_NilValue ? R_NilValue : Rf_installTrChar(STRING_ELT(string, 0));
}

// The record of a table's metadata, a raw vector, of the external pointer
// `metadata`, or NULL for NULL (`rtemis_r8::record::encode_table_metadata`).
SEXP r8_metadata_record(SEXP metadata);

// The external pointer to the metadata that the raw vector `record` encodes for a
// table of `columns` columns of the type `type`, a string; NULL, the C pointer,
// for a record that does not decode, with `refusal` set to the core's record.
SEXP r8_metadata_of_record(SEXP record, R_xlen_t columns, SEXP type, SEXP *refusal);

void r8_fail_c(const char *key, const char **names, const SEXP *values);
void r8_raise_record(SEXP record);

// Raises the core's record of a serialized value whose part `part` is of
// another form than R8 writes (`object_altered`), of the type `type`, a
// string, or R_NilValue where the stream gives none.
static void serialized_refused(const char *part, SEXP type) {
  const char *names[] = {"part", "type_name", ""};
  SEXP values[] = {PROTECT(Rf_mkString(part)), type};
  r8_fail_c("object_altered_serialized", names, values);
  UNPROTECT(1);
}

// list(type, variant, record), of the identity `id`, and, for that of a table's
// value, list(columns, metadata) of the columns that its type declares and of
// the record of its metadata, or NULL.
SEXP r8_identity_state(SEXP id) {
  SEXP base = VECTOR_ELT(id, ID_BASE);
  SEXP out = PROTECT(Rf_allocVector(VECSXP, base == R_NilValue ? 3 : 4));
  SET_VECTOR_ELT(out, 0, as_symbol(VECTOR_ELT(id, ID_TYPE)));
  SET_VECTOR_ELT(out, 1, as_symbol(VECTOR_ELT(id, ID_VARIANT)));
  SET_VECTOR_ELT(out, 2, VECTOR_ELT(id, ID_RECORD));
  if (base != R_NilValue) {
    SEXP table = Rf_allocVector(VECSXP, 2);
    SET_VECTOR_ELT(out, 3, table);
    SET_VECTOR_ELT(table, 0, VECTOR_ELT(base, ID_NAMES));
    SET_VECTOR_ELT(table, 1, r8_metadata_record(VECTOR_ELT(id, ID_METADATA)));
  }
  UNPROTECT(1);
  return out;
}

static SEXP as_string(SEXP sym) {
  return sym == R_NilValue ? R_NilValue : Rf_ScalarString(PRINTNAME(sym));
}

// Refuses attributes of another form than a pairlist of named elements, as those
// of a damaged stream.
static void check_attributes(SEXP attr) {
  SEXP a = attr;
  while (TYPEOF(a) == LISTSXP) {
    if (TYPEOF(TAG(a)) != SYMSXP) {
      break;
    }
    a = CDR(a);
  }
  if (a != R_NilValue) {
    serialized_refused("attributes", R_NilValue);
  }
}

// The attribute `name` of the pairlist `attr`.
static SEXP attribute(SEXP attr, SEXP name) {
  for (SEXP a = attr; a != R_NilValue; a = CDR(a)) {
    if (TAG(a) == name) {
      return CAR(a);
    }
  }
  return R_NilValue;
}

// Checks the record pointer of a value of `type`, a string whose symbol is
// `sym`, read from a stream: the form of its declaration and its record, the
// record's format, and, unless the session holds an identity of the type and
// the declaration, its declarations and their hash; R_NilValue, or the core's
// record of the refusal (value.rs).
SEXP r8_declaration_record_check(SEXP record, SEXP type, SEXP sym);

// The identity that `state` names, of an object with the attributes `attr` and
// of `n` fields, or of any number where `n` is negative; an R error for a state
// of another form.
SEXP r8_identity_of_state(SEXP state, SEXP attr, R_xlen_t n) {
  check_attributes(attr);
  SEXP names = attribute(attr, R_NamesSymbol);
  SEXP cls = attribute(attr, R_ClassSymbol);
  R_xlen_t parts = TYPEOF(state) == VECSXP ? XLENGTH(state) : 0;
  if ((parts != 3 && parts != 4) || TYPEOF(VECTOR_ELT(state, 0)) != SYMSXP ||
      (VECTOR_ELT(state, 1) != R_NilValue && TYPEOF(VECTOR_ELT(state, 1)) != SYMSXP) ||
      TYPEOF(VECTOR_ELT(state, 2)) != EXTPTRSXP ||
      (cls != R_NilValue && TYPEOF(cls) != STRSXP) ||
      (names != R_NilValue && TYPEOF(names) != STRSXP)) {
    // The type is named where the state names one, as a state of another
    // build of R8 does.
    SEXP first = parts > 0 ? VECTOR_ELT(state, 0) : R_NilValue;
    serialized_refused("state", PROTECT(TYPEOF(first) == SYMSXP ? as_string(first) : R_NilValue));
  }
  // A table's value of no columns holds its rows in compact row names,
  // c(NA, -n), and a value of fields holds no row names.
  SEXP rows = attribute(attr, R_RowNamesSymbol);
  if (rows != R_NilValue &&
      (n != 0 || TYPEOF(rows) != INTSXP || XLENGTH(rows) != 2 ||
       INTEGER(rows)[0] != NA_INTEGER || INTEGER(rows)[1] == NA_INTEGER)) {
    serialized_refused("row_names", R_NilValue);
  }
  PROTECT(names = names == R_NilValue ? Rf_allocVector(STRSXP, 0) : names);
  SEXP sym = VECTOR_ELT(state, 0), type = PROTECT(as_string(sym));
  SEXP variant = PROTECT(as_string(VECTOR_ELT(state, 1)));
  SEXP refusal = r8_declaration_record_check(VECTOR_ELT(state, 2), type, sym);
  if (refusal != R_NilValue) {
    r8_raise_record(refusal);
  }
  SEXP declared = names, metadata = R_NilValue;
  if (parts == 4) {
    SEXP table = VECTOR_ELT(state, 3);
    SEXP record = TYPEOF(table) == VECSXP && XLENGTH(table) == 2 ? VECTOR_ELT(table, 1) : NULL;
    if (record == NULL || TYPEOF(VECTOR_ELT(table, 0)) != STRSXP ||
        (record != R_NilValue && TYPEOF(record) != RAWSXP)) {
      serialized_refused("table", type);
    }
    declared = VECTOR_ELT(table, 0);
    if (record != R_NilValue) {
      SEXP refused = R_NilValue;
      metadata = r8_metadata_of_record(record, XLENGTH(names), type, &refused);
      if (metadata == NULL) {
        r8_raise_record(refused);
      }
    }
  }
  PROTECT(metadata);
  // No codec has checked the fields of a stream.
  SEXP id = r8_identity(sym, type, variant, declared, cls, VECTOR_ELT(state, 2), 0, 0);
  if (parts == 4) {
    id = r8_table_identity(id, names, metadata);
  }
  PROTECT(id);
  if ((n >= 0 && XLENGTH(names) != n) || !same_strings(VECTOR_ELT(id, ID_NAMES), names)) {
    serialized_refused("names", type);
  }
  UNPROTECT(5);
  return id;
}

// Sets the attributes `attr` of an object read from a stream on `ans`, whose
// identity is `id`, with the vectors that its values share where they are
// equal.
void r8_set_read_attributes(SEXP ans, SEXP id, SEXP attr) {
  SEXP like = VECTOR_ELT(id, ID_LIKE);
  SHALLOW_DUPLICATE_ATTRIB(ans, like);
  SEXP cls = attribute(attr, R_ClassSymbol);
  if (!same_strings(cls, Rf_getAttrib(like, R_ClassSymbol))) {
    Rf_setAttrib(ans, R_ClassSymbol, cls);
  }
  for (SEXP a = attr; a != R_NilValue; a = CDR(a)) {
    if (TAG(a) != R_NamesSymbol && TAG(a) != R_ClassSymbol) {
      Rf_setAttrib(ans, TAG(a), CAR(a));
    }
  }
}

// list(identity, fields); NULL, which serializes a list, for an object that is
// not a value.
static SEXP value_Serialized_state(SEXP x) {
  SEXP id = r8_value_id(x);
  if (id == R_NilValue) {
    return NULL;
  }
  SEXP out = PROTECT(Rf_allocVector(VECSXP, 2));
  SET_VECTOR_ELT(out, 0, r8_identity_state(id));
  SET_VECTOR_ELT(out, 1, R_altrep_data1(x));
  UNPROTECT(1);
  return out;
}

// The deepest nesting of a value, MAX_NESTING of rtemis_r8::validate, which the
// binding exports (`value.rs`).
extern const int R8_MAX_NESTING;

// Whether the values and the lists in `x` nest at most `levels` deep. The fields
// of a Rust-stored value with a state are in it and are not read.
static int fits(SEXP x, int levels) {
  if (TYPEOF(x) != VECSXP) {
    return 1;
  }
  if (ALTREP(x)) {
    x = r8_value_object(x);
    SEXP streamed = r8_rust_stored_streamed_fields(x);
    if (streamed == NULL && !R_altrep_inherits(x, value_class)) {
      return 1;
    }
    x = streamed != NULL ? streamed : R_altrep_data1(x);
  }
  if (levels == 0) {
    return 0;
  }
  R_xlen_t n = XLENGTH(x);
  for (R_xlen_t i = 0; i < n; i++) {
    if (!fits(VECTOR_ELT(x, i), levels - 1)) {
      return 0;
    }
  }
  return 1;
}

// Whether the fields of a value, a list, nest no deeper than a value may. A value
// that a constructor makes was validated; one read from a stream, or made from
// the fields that compiled code gives, is checked here, so that each walk of a
// value is within the stack.
int r8_fields_fit(SEXP fields) { return fits(fields, R8_MAX_NESTING + 1); }

// The fields of a saved value, list(identity, fields); an R error for a state of
// another form.
SEXP r8_fields_of_state(SEXP state) {
  if (TYPEOF(state) != VECSXP || XLENGTH(state) != 2 || TYPEOF(VECTOR_ELT(state, 1)) != VECSXP ||
      ALTREP(VECTOR_ELT(state, 1))) {
    serialized_refused("fields", R_NilValue);
  }
  SEXP fields = VECTOR_ELT(state, 1);
  if (!r8_fields_fit(fields)) {
    const char *names[] = {""};
    r8_fail_c("too_deep", names, NULL);
  }
  return fields;
}

// The core's record of the first column of the table value `x`, read from a
// stream, whose vector states another kind, other levels, or another zone than
// its type; R_NilValue where every column agrees (value.rs).
SEXP r8_saved_table_check(SEXP x);

// The R-stored value of a state list(identity, fields). A table's columns are
// checked against the types that its metadata and its declaration give them.
static SEXP value_of_state(SEXP state, SEXP attr) {
  SEXP fields = r8_fields_of_state(state);
  SEXP id = PROTECT(r8_identity_of_state(VECTOR_ELT(state, 0), attr, XLENGTH(fields)));
  MARK_NOT_MUTABLE(fields);
  SEXP ans = PROTECT(R_new_altrep(value_class, fields, id));
  r8_set_read_attributes(ans, id, attr);
  // A table that stores no type and no fact has the state of its type.
  if (XLENGTH(VECTOR_ELT(state, 0)) == 4 || Rf_inherits(ans, "r8_table")) {
    SEXP refusal = r8_saved_table_check(ans);
    if (refusal != R_NilValue) {
      r8_raise_record(refusal);
    }
  }
  UNPROTECT(2);
  return ans;
}

static SEXP value_UnserializeEX(SEXP cls, SEXP state, SEXP attr, int objf, int levs) {
  (void) cls;
  (void) objf;
  (void) levs;
  return value_of_state(state, attr);
}

static Rboolean value_Inspect(SEXP x, int pre, int deep, int pvec,
                              void (*inspect_subtree)(SEXP, int, int, int)) {
  SEXP id = R_altrep_data2(x);
  Rprintf(" r8 value %s (fields=%lld)\n",
          id == R_NilValue ? "written, a list" : CHAR(STRING_ELT(VECTOR_ELT(id, ID_TYPE), 0)),
          (long long) XLENGTH(R_altrep_data1(x)));
  return TRUE;
}

void r8_init_values(DllInfo *dll) {
  identities = R_NewEnv(R_EmptyEnv, TRUE, 64);
  R_PreserveObject(identities);
  value_class = R_make_altlist_class("r8_value", "R8", dll);
  R_set_altrep_Length_method(value_class, value_Length);
  R_set_altrep_Inspect_method(value_class, value_Inspect);
  R_set_altrep_Duplicate_method(value_class, value_Duplicate);
  R_set_altrep_Serialized_state_method(value_class, value_Serialized_state);
  R_set_altrep_UnserializeEX_method(value_class, value_UnserializeEX);
  R_set_altlist_Elt_method(value_class, value_Elt);
  R_set_altlist_Set_elt_method(value_class, value_Set_elt);
}

// The qualified type name of a value, one string, the variant of an enum's
// value, and whether `x` is a value, for R.
SEXP r8_c_type(SEXP x) {
  SEXP id = r8_value_id(x);
  return id == R_NilValue ? R_NilValue : VECTOR_ELT(id, ID_TYPE);
}

SEXP r8_c_variant(SEXP x) {
  SEXP id = r8_value_id(x);
  return id == R_NilValue ? R_NilValue : VECTOR_ELT(id, ID_VARIANT);
}

SEXP r8_c_is_value(SEXP x) { return Rf_ScalarLogical(r8_value_id(x) != R_NilValue); }

// The names of the fields of a value, from its identity.
SEXP r8_c_names(SEXP x) {
  SEXP id = r8_value_id(x);
  return id == R_NilValue ? R_NilValue : VECTOR_ELT(id, ID_NAMES);
}

// The generation of the registry; the sensitive fields of the values of the identity
// `id`, and the sensitive columns of a table's, as ID_SENSITIVE holds them; and the
// core's records of two refusals: of a read of the field `at` of `x`, from 0, and of the
// table `x`, of its column `at` alone or, where `at` is negative, of the whole in the
// form `exit`, a string (value.rs).
double r8_registry_generation(void);
SEXP r8_sensitive_positions(SEXP id);
SEXP r8_read_refused(SEXP x, R_xlen_t at);
SEXP r8_exit_refused(SEXP x, R_xlen_t at, SEXP exit);

void r8_raise_record(SEXP record);

// The sensitive fields or columns of the identity `id`, found once for a generation of
// the registry, since the mark is no part of the declaration that an identity is of.
static SEXP sensitive_of(SEXP id) {
  SEXP held = VECTOR_ELT(id, ID_SENSITIVE);
  if (held == R_NilValue || REAL_RO(held)[0] != r8_registry_generation()) {
    held = r8_sensitive_positions(id);
    SET_VECTOR_ELT(id, ID_SENSITIVE, held);
  }
  return held;
}

// Whether `x` has a sensitive field, or is a table with a sensitive column.
int r8_has_sensitive(SEXP x) {
  SEXP id = r8_value_id(x);
  return id != R_NilValue && XLENGTH(sensitive_of(id)) > 1;
}

// Whether `x` is a table with a sensitive column. The class tells a table from another
// value, since a table with the columns of its type alone has the identity of the type.
int r8_has_sensitive_column(SEXP x) { return r8_has_sensitive(x) && Rf_inherits(x, "r8_table"); }

// Refuses a read of the element `at` of `x`, from 0, where it is a sensitive field or a
// sensitive column: a comparison of two numbers for a type without one, and a binary
// search among the others.
void r8_check_read(SEXP x, R_xlen_t at) {
  SEXP id = r8_value_id(x);
  if (id == R_NilValue) {
    return;
  }
  SEXP held = sensitive_of(id);
  const R_xlen_t n = XLENGTH(held);
  if (n == 1) {
    return;
  }
  const double *p = REAL_RO(held);
  R_xlen_t low = 1, high = n;
  while (low < high) {
    R_xlen_t mid = low + (high - low) / 2;
    if (p[mid] < (double) at) {
      low = mid + 1;
    } else {
      high = mid;
    }
  }
  if (low < n && p[low] == (double) at) {
    r8_raise_record(Rf_inherits(x, "r8_table") ? r8_exit_refused(x, at, R_NilValue)
                                               : r8_read_refused(x, at));
  }
}

// The positions, from 1, of the sensitive fields of the value `x`, or of the sensitive
// columns of a table; none for any other object.
SEXP r8_c_sensitive(SEXP x) {
  SEXP id = r8_value_id(x);
  SEXP held = id == R_NilValue ? R_NilValue : sensitive_of(id);
  const R_xlen_t n = held == R_NilValue ? 0 : XLENGTH(held) - 1;
  SEXP out = PROTECT(Rf_allocVector(INTSXP, n));
  for (R_xlen_t i = 0; i < n; i++) {
    INTEGER(out)[i] = (int) REAL_RO(held)[i + 1] + 1;
  }
  UNPROTECT(1);
  return out;
}

// Refuses the table `x` with a sensitive column, whose cells a call gives out of R8
// in the form `exit`, a string (`Exit::name()`); NULL for any other object.
SEXP r8_c_exit(SEXP x, SEXP exit) {
  if (r8_has_sensitive_column(x)) {
    r8_raise_record(r8_exit_refused(x, -1, exit));
  }
  return R_NilValue;
}
