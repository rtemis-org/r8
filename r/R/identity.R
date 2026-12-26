# identity.R
# ::R8::
# 2026- EDG rtemis.org

# %% r8hash ----
#' Content hash of an R8 value
#'
#' The SHA-256 of `R8V2`, a canonical binary form of the value: the type's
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
    value_abort(res[["errors"]], value_type(x))
  }
  res
} # /R8::r8hash


# %% r8equal ----
#' Equality of two R8 values
#'
#' `TRUE` when both values have the same type and equal fields, compared in
#' place by a walk over the declared type that stops at the first difference.
#' Doubles are equal when their values are, with `-0` equal to `0`, `NaN`
#' equal to `NaN`, and `NA` equal only to `NA`; an absent field with a default
#' equals its default; members of maps and tables compare by name; host-only
#' fields compare with `identical()`. A table's column types and own rules are
#' part of its value; two lists of rules are equal when their rules are equal
#' over the typed IR, in the same order, so `a < 10L` and `a < 10` are two
#' rules.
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
  unwrap(r8_values_equal(x, y))
} # /R8::r8equal


# %% without_sensitive ----
#' A value whose sensitive content is replaced
#'
#' The value keeps its attributes, so that a comparison of R reads its other fields or
#' columns as it reads those of `x`.
#'
#' @param x An R8 value, or a list.
#' @param at Integer: The positions of the fields or the columns replaced.
#' @param by List: What stands in their place, of the length of `at`.
#'
#' @return `x`, with `by` at `at`.
#'
#' @keywords internal
#' @noRd
without_sensitive <- function(x, at, by) {
  if (length(at) == 0L) {
    return(x)
  }
  held <- attributes(x)
  x <- unclass(x)
  x[at] <- by
  attributes(x) <- held
  x
} # /R8::without_sensitive


# %% all.equal.r8_value ----
#' Differences between two R8 values
#'
#' [base::all.equal()] states the differences between the fields of two values, or between the
#' columns of two tables, as it does for lists. Of a sensitive field or column it states
#' that the values differ, and nothing about how much. The function `expect_equal()` of
#' the package testthat and `compare()` of the package waldo show a sensitive field or
#' column as `<sensitive>` with an identifier, which is the same for identical content in
#' one session. They compare its numbers exactly, without a tolerance.
#'
#' Both read the marks of `x`, and those of an R8 value given as the other argument.
#' `all.equal(y, x)` of a plain list or data frame `y` is a function of R, which reads the
#' content of `x`.
#'
#' @param target An R8 value.
#' @param current Object: What `target` is compared with.
#' @param ... For `all.equal()`: Its other arguments, such as `tolerance`.
#' @param x An R8 value.
#' @param path Character: The expression that waldo shows for `x`.
#'
#' @return `all.equal()`: `TRUE`, or a character vector of the differences.
#'   `compare_proxy()`: A list of the value that waldo compares and `path`.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Patient <- new_struct(
#'   "Patient",
#'   fields = list(
#'     age = type_double(),
#'     mrn = field(type_character(), sensitive = TRUE)
#'   )
#' )
#' all.equal(Patient(age = 61, mrn = "4417"), Patient(age = 62, mrn = "4418"))
#' options(op)
#'
#' @name r8_differences
#' @export
all.equal.r8_value <- function(target, current, ...) {
  names <- attr(target, "names", exact = TRUE)
  others <- attr(current, "names", exact = TRUE)
  at <- .Call(.r8_c_sensitive, target)
  of <- .Call(.r8_c_sensitive, current)
  if (length(at) == 0L && length(of) == 0L) {
    return(all.equal.list(target, current, ...))
  }
  # The content is out of both, by name and by position, since R compares two lists by
  # position where one has no names.
  hidden <- union(names[at], others[of])
  at <- which(names %in% hidden)
  if (is.list(current)) {
    of <- union(of, which(others %in% hidden))
  }
  both <- intersect(names[at], others[of])
  x <- unclass(target)
  y <- unclass(current)
  same <- function(name) isTRUE(all.equal(x[[name]], y[[name]], ...))
  differs <- both[!vapply(both, same, NA)]
  rest <- all.equal.list(
    without_sensitive(target, at, rep(list(NULL), length(at))),
    without_sensitive(current, of, rep(list(NULL), length(of))),
    ...
  )
  if (length(differs) == 0L) {
    return(rest)
  }
  c(if (!isTRUE(rest)) rest, r8_sensitive_differs(dQuote(differs)))
} # /R8::all.equal.r8_value


# %% compare_proxy.r8_value ----
#' @rdname r8_differences
#' @exportS3Method waldo::compare_proxy
compare_proxy.r8_value <- function(x, path = "x") {
  at <- .Call(.r8_c_sensitive, x)
  mark <- function(x) r8_sensitive_mark(serialize(x, NULL))
  shown <- lapply(unclass(x)[at], mark)
  list(
    object = without_sensitive(x, at, shown),
    path = path
  )
} # /R8::compare_proxy.r8_value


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
#' @examples
#' op <- options(r8.namespace = "demo")
#' Money <- new_struct("Money", fields = list(cents = type_integer()))
#' Money(cents = 5L) == Money(cents = 5L)
#' impl(PartialOrd, target = Money, methods = list(
#'   partial_cmp = function(x, y) sign(x$cents - y$cents)
#' ))
#' Money(cents = 5L) < Money(cents = 7L)
#' try(Money(cents = 5L) + Money(cents = 7L))
#' options(op)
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
#' The result is a double of class `r8_size`, which prints in IEC binary units
#' chosen by its size, with the exact bytes from 1 KiB: `7.07 KiB (7,240 B)`.
#' Arithmetic, comparison, and `as.numeric()` give plain numbers of bytes.
#'
#' @param x An R8 value.
#'
#' @return Double of class `r8_size`: The size in bytes.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Resampler <- new_struct("Resampler", fields = list(n = type_integer()))
#' s <- r8size(Resampler(n = 10L))
#' s
#' as.numeric(s)
#' options(op)
#'
#' @export
r8size <- function(x) {
  if (!is_value(x)) {
    refuse_non_value(x)
  }
  parts <- r8_rust_stored_parts(x)
  bytes <- if (is.null(parts)) {
    as.numeric(utils::object.size(x))
  } else {
    fields <- vapply(
      parts[["fields"]],
      function(f) as.numeric(utils::object.size(f)),
      numeric(1)
    )
    parts[["state"]] + sum(fields)
  }
  structure(bytes, class = "r8_size")
} # /R8::r8size


# %% format.r8_size ----
#' Text and arithmetic of a size
#'
#' `format()` and `print()` of an `r8_size` object write the size in IEC binary
#' units chosen by its size, with the exact bytes from 1 KiB:
#' `7.07 KiB (7,240 B)`. Arithmetic and comparison give plain numbers and
#' logicals.
#'
#' @param x An `r8_size` object.
#' @param e1,e2 Operands of an arithmetic or comparison operator.
#' @param ... Unused.
#'
#' @return `format()`: Character. `print()`: `x`, invisibly. An operator: a
#'   double or a logical vector.
#'
#' @keywords internal
#' @export
format.r8_size <- function(x, ...) {
  vapply(unclass(x), r8_format_size_with_bytes, character(1))
} # /R8::format.r8_size


# %% print.r8_size ----
#' @rdname format.r8_size
#' @export
print.r8_size <- function(x, ...) {
  cat(format(x), sep = "\n")
  invisible(x)
} # /R8::print.r8_size


# %% Ops.r8_size ----
#' @rdname format.r8_size
#' @export
Ops.r8_size <- function(e1, e2) {
  if (missing(e2)) {
    return(get(.Generic)(unclass(e1)))
  }
  get(.Generic)(unclass(e1), unclass(e2))
} # /R8::Ops.r8_size
