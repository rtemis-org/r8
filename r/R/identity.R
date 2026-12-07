# identity.R
# ::R8::
# 2026- EDG rtemis.org

# %% r8hash ----
#' Content hash of an R8 value
#'
#' The SHA-256 of `R8V1`, a canonical binary form of the value: the type's
#' qualified name, its declaration hash, and the value in the order that its
#' type declares, each part preceded by a tag of its kind. Values that differ
#' only in member order or in defaults written out hash the same. A
#' `type_vec()` of logical, integer, double, character, date, date-time, or
#' civil date-time values, a factor, a matrix, an array, a sparse matrix, and each column of a
#' table enter through the digest of their cells, taken in blocks of 65,536
#' cells on the threads of the setting `n_threads` ([r8setting()]); the hash is the same
#' for any number of threads. A table's column types and own rules enter the
#' hash, and so do the order and the units of the extra columns of a value of
#' a named table type. A host-only field's value stays out of the hash; its
#' presence enters it. The hash is computed from the R objects in place.
#'
#' @param x An R8 value.
#'
#' @return Character: The hash, `sha256:` followed by 64 hexadecimal digits.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Point <- new_struct("Point", fields = list(x = type_double(), y = type_double()))
#' r8hash(Point(x = 1, y = 2))
#' options(op)
#'
#' @export
r8hash <- function(x) {
  if (!is_value(x)) {
    refuse_non_value(x)
  }
  res <- r8_value_hash(x, threads_of(NULL))
  if (is.list(res)) {
    value_abort("Invalid", value_type(x), res[["errors"]])
  }
  res
} # /R8::r8hash


# %% r8equal ----
#' Equality of two R8 values
#'
#' `TRUE` when both values have the same type and equal fields: their
#' normalized forms are the same canonical JSON, and their host-only
#' fields are `identical()`. A table's column types and own rules are part of
#' its value; two rules are equal where their canonical texts are, and the
#' order of the rules counts.
#'
#' @param x,y R8 values.
#'
#' @return Logical: One value.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Point <- new_struct("Point", fields = list(x = type_double(), y = type_double()))
#' r8equal(Point(x = 1, y = 2), Point(x = 1L, y = 2))
#' options(op)
#'
#' @export
r8equal <- function(x, y) {
  if (!is_value(x)) {
    refuse_argument("x", x, "value")
  }
  if (!is_value(y)) {
    refuse_argument("y", y, "value")
  }
  res <- r8_values_equal(x, y)
  if (is.list(res)) {
    if (!is.null(res[["stale"]])) {
      stale_abort(value_type(x), res[["stale"]])
    }
    r8_fail(
      "declaration_changed",
      what = "A value that is compared",
      message = res[["message"]]
    )
  }
  res
} # /R8::r8equal


# %% ordering ----
#' The result of a `PartialOrd` impl, checked
#'
#' @param o The impl's result.
#' @param type Character: The values' type, for messages.
#'
#' @return Integer: `-1L`, `0L`, `1L`, or `NA_integer_`; any other result
#'   raises `r8_result_error`.
#'
#' @keywords internal
#' @noRd
ordering <- function(o, type) {
  if (
    (is.integer(o) || is.double(o) || is.logical(o) && is.na(o)) &&
      length(o) == 1L &&
      is.null(attributes(o)) &&
      (is.na(o) || o %in% c(-1, 0, 1))
  ) {
    return(as.integer(o))
  }
  r8_fail("partial_cmp_result", type_name = type, received = o)
} # /R8::ordering


# %% Ops.r8_value ----
#' Comparison of R8 values
#'
#' `x == y` and `x != y` compare two R8 values with `r8equal()`, the
#' `PartialEq` standard trait. `<`, `<=`, `>`, and `>=` use the type's
#' `PartialOrd` impl, and return `FALSE` for values it does not order. Other
#' operators raise an error.
#'
#' @param e1,e2 R8 values.
#'
#' @return Logical: One value.
#'
#' @export
Ops.r8_value <- function(e1, e2) {
  # R binds .Generic in the frame of a group generic's method.
  op <- .Generic # nolint: object_usage_linter.
  if (op %in% c("==", "!=")) {
    eq <- r8equal(e1, e2)
    return(if (op == "==") eq else !eq)
  }
  if (op %in% c("<", "<=", ">", ">=")) {
    if (!identical(value_type(e1), value_type(e2))) {
      r8_fail(
        "comparison_types_differ",
        op = op
      )
    }
    o <- ordering(r8partial_cmp(e1, e2), value_type(e1))
    if (is.na(o)) {
      return(FALSE)
    }
    return(switch(
      op,
      "<" = o < 0,
      "<=" = o <= 0,
      ">" = o > 0,
      ">=" = o >= 0
    ))
  }
  r8_fail("operator_of_value", op = op)
} # /R8::Ops.r8_value


# %% r8size ----
#' Size of an R8 value
#'
#' The memory an R8 value holds, in bytes. For a value of a Rust-stored type,
#' the bytes its codec reports for the state, plus the size of each field read
#' so far that is not a view of the state; a view's memory is the state's. For
#' an R-stored value, `utils::object.size()`.
#'
#' @param x An R8 value.
#'
#' @return Double: The size in bytes.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Resampler <- new_struct("Resampler", fields = list(n = type_integer()))
#' r8size(Resampler(n = 10L))
#' options(op)
#'
#' @export
r8size <- function(x) {
  if (!is_value(x)) {
    refuse_non_value(x)
  }
  parts <- r8_rust_stored_parts(x)
  if (is.null(parts)) {
    return(as.numeric(utils::object.size(x)))
  }
  fields <- vapply(
    parts[["fields"]],
    function(f) as.numeric(utils::object.size(f)),
    numeric(1)
  )
  parts[["state"]] + sum(fields)
} # /R8::r8size
