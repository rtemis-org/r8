# variant.R
# ::R8::
# 2026- EDG rtemis.org

# The native symbols of the C routines `variant` and `is_variant`
# (`r/src/view.c`), which read an enum value's variant, bound when the package
# loads.
.r8_c_variant <- NULL
.r8_c_is_variant <- NULL


# %% r8variant_name ----
#' The name of an enum value's variant
#'
#' The variant of an R8 enum value, to branch on with `switch()` or to show.
#' A struct value has no variant.
#'
#' A `switch()` without a last, unnamed arm returns `NULL` for a name that it
#' does not list; an arm that stops reports it, as in the example.
#'
#' @param x An R8 enum value.
#'
#' @return Character: The variant's name, one value.
#'
#' @seealso [r8is_variant()], which tests for one variant.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Shape <- new_enum(
#'   "Shape",
#'   variants = list(
#'     Circle = variant(fields = list(r = type_double(min = 0))),
#'     Square = variant(fields = list(side = type_double(min = 0)))
#'   )
#' )
#' area <- function(x) {
#'   switch(
#'     r8variant_name(x),
#'     Circle = pi * x$r^2,
#'     Square = x$side^2,
#'     stop("unsupported shape: ", r8variant_name(x))
#'   )
#' }
#' area(Shape@Square(side = 2))
#' r8variant_name(Shape@Circle(r = 1)) %in% c("Circle", "Square")
#' options(op)
#'
#' @export
r8variant_name <- function(x) {
  .Call(.r8_c_variant, x)
} # /R8::r8variant_name


# %% r8is_variant ----
#' Test an enum value's variant
#'
#' `TRUE` when `x` is a value of an R8 enum whose variant is `variant`, a
#' variant that the enum declares. A rule tests a field's variant with the
#' rule dialect's `is_variant(kernel, "Rbf")` ([rule()]).
#'
#' The name is checked against the enum's declaration, so a misspelled name is
#' an error; for a value whose type is not registered in the session, the
#' names are compared only.
#'
#' @param x An R8 enum value.
#' @param variant Character: The variant's name, one value.
#'
#' @return Logical: One value.
#'
#' @seealso [r8variant_name()], the variant's name.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Shape <- new_enum("Shape", variants = list(Circle = variant(), Square = variant()))
#' r8is_variant(Shape@Circle, "Circle")
#' try(r8is_variant(Shape@Circle, "Circel"))
#' options(op)
#'
#' @export
r8is_variant <- function(x, variant) {
  .Call(.r8_c_is_variant, x, variant, .r8_variants)
} # /R8::r8is_variant


# %% other_variant ----
#' `FALSE` for a variant that the value's enum declares
#'
#' The C routine `is_variant` calls it for a variant that `.r8_variants` does
#' not hold.
#'
#' @param x An object.
#' @param variant The variant that `x` is not of.
#'
#' @return `FALSE`; signals `r8_type_error` when `x` is not an enum value or
#'   `variant` is not one string, and `r8_value_error` for a name that the
#'   enum does not declare.
#'
#' @keywords internal
#' @noRd
other_variant <- function(x, variant) {
  r8variant_name(x)
  if (!is.character(variant) || length(variant) != 1L || is.na(variant)) {
    argument_value(variant, "variant", "string")
  }
  qname <- value_type(x)
  declared <- .r8_variants[[qname]]
  if (is.null(declared)) {
    if (!r8_is_registered(qname)) {
      # The variants of the declaration that the value carries, read in a
      # session that has not loaded its package; without one, names alone.
      carried <- r8_value_variants(x)
      if (!is.null(carried) && !variant %in% carried) {
        unknown_variant_abort(variant, qname, carried)
      }
      return(FALSE)
    }
    declared <- enum_variants(qname, r8_type_ir(qname))
  }
  if (!variant %in% names(declared)) {
    unknown_variant_abort(variant, qname)
  }
  FALSE
} # /R8::other_variant


# %% variant_abort ----
#' Signal that an object is not an enum value
#'
#' @param x The object.
#' @param ... Not used.
#'
#' @return Does not return; signals `r8_type_error`.
#'
#' @keywords internal
#' @noRd
variant_abort <- function(x, ...) {
  refuse_argument("x", x, "enum_value")
} # /R8::variant_abort


# %% unknown_variant_abort ----
#' Signal that an enum declares no variant of a name
#'
#' @param name Character: The name.
#' @param qname Character: The qualified name of the enum.
#' @param variants Optional Character: Its variants, for an enum that is not
#'   registered; `NULL` reads those of the registered one.
#'
#' @return Does not return; signals `r8_value_error`, or `r8_argument_error` for
#'   a name that is not valid UTF-8 (`not_utf8`).
#'
#' @keywords internal
#' @noRd
unknown_variant_abort <- function(name, qname, variants = NULL) {
  # Refuses a name that is not valid UTF-8.
  name <- argument_value(name, "variant", "string")
  variants <- variants %||%
    vapply(
      r8_type_ir(qname)[["variants"]],
      function(v) v[["name"]],
      ""
    )
  r8_fail(
    "unknown_variant",
    name = name,
    type_name = qname,
    variants = variants,
    received = name
  )
} # /R8::unknown_variant_abort
