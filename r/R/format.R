# format.R
# ::R8::
# 2026- EDG rtemis.org

# The text of declaration objects: a header that names the kind of object, in
# angle brackets, then one line per member. `format()` returns the lines, which
# the binding composes (`r8_type_lines()`, `r8_field_type_lines()`,
# `r8_format_lines()`), and `print()` writes them. The binding writes rules in
# the core's syntax of rules and defaults as R source; R passes, for a default
# of a kind that the binding does not write, the text of `deparse()`.
# spec: R8/class-system#notation-of-a-type

# %% default_text ----
#' A default as R writes it, on one line
#'
#' @param x The default.
#' @param type Optional: the field type of a field's default, by which the
#'   default prints as the registered type prints it.
#'
#' @return Character: The R source of the default, cut at 60 characters
#'   (`r8_default_text()`); for an R8 value, its type and variant. R writes with
#'   `deparse()` a value of a kind that the binding does not write.
#'
#' @keywords internal
#' @noRd
default_text <- function(x, type = NULL) {
  r8_default_text(x, type, NULL) %||% r8_default_text(x, type, deparse1(x))
} # /R8::default_text


# %% print_lines ----
#' Write the lines of an object's text
#'
#' @param x The object.
#'
#' @return `x`, invisibly.
#'
#' @keywords internal
#' @noRd
print_lines <- function(x) {
  cat(format(x), sep = "\n")
  invisible(x)
} # /R8::print_lines


# %% format.r8_type ----
#' The text of declaration objects
#'
#' `format()` gives the text of a type object, or of an object that a
#' declaration is written with, such as a field type or a rule, as lines, and
#' `print()` writes them. The first line names the kind of object in angle
#' brackets. Types are in one notation (`integer [1, Inf)`, `optional vector
#' of double`), rules in the notation of R8's rules in every host (`a / 2 >
#' 100000`, `` `Sepal.Length` > 5 ``), and defaults as R source.
#'
#' @param x The object.
#' @param ... Not used.
#'
#' @return `format()`: Character, the lines. `print()`: `x`, invisibly.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' type_vec(type_double(min = 0), min_length = 1L)
#' field(type_integer(min = 1L), default = 10L, description = "Number of folds.")
#' rule(lo <= hi, description = "lo is at most hi.", id = "ORDER")
#' Interval <- new_struct(
#'   "Interval",
#'   fields = list(lo = field(type_double(), default = 0), hi = type_double()),
#'   rules = list(rule(lo <= hi, id = "ORDER"))
#' )
#' Interval
#' format(Interval)
#' options(op)
#'
#' @name r8_format
#' @export
format.r8_type <- function(x, ...) {
  unwrap(r8_type_lines(attr(x, "r8_name", exact = TRUE)))
} # /R8::format.r8_type


# %% print.r8_type ----
#' @rdname r8_format
#' @export
print.r8_type <- function(x, ...) print_lines(x)


# %% format.r8_variant_constructor ----
#' @rdname r8_format
#' @export
format.r8_variant_constructor <- function(x, ...) {
  unwrap(r8_variant_lines(attr(x, "r8_enum"), attr(x, "r8_variant")))
} # /R8::format.r8_variant_constructor

#' @rdname r8_format
#' @export
print.r8_variant_constructor <- function(x, ...) print_lines(x)


# %% format.r8_field_type ----
#' @rdname r8_format
#' @export
format.r8_field_type <- function(x, ...) {
  r8_field_type_lines(x)
} # /R8::format.r8_field_type

#' @rdname r8_format
#' @export
print.r8_field_type <- function(x, ...) print_lines(x)


# %% format.r8_host_class ----
#' @rdname r8_format
#' @export
format.r8_host_class <- function(x, ...) {
  r8_format_lines("host_class", unclass(x))
} # /R8::format.r8_host_class

#' @rdname r8_format
#' @export
print.r8_host_class <- function(x, ...) print_lines(x)


# %% format.r8_field ----
#' @rdname r8_format
#' @export
format.r8_field <- function(x, ...) {
  f <- unclass(x)
  resolve <- f[["resolve"]]
  computed <- identical(resolve[["policy"]], "computed")
  r8_format_lines(
    "field",
    list(
      column = inherits(x, "r8_column"),
      type = f[["type"]],
      default = if (isTRUE(f[["has_default"]])) {
        default_text(f[["default"]], f[["type"]])
      },
      description = f[["description"]],
      unit = f[["unit"]],
      unique = isTRUE(f[["unique"]]),
      absent = isFALSE(f[["required"]]),
      sensitive = isTRUE(f[["sensitive"]]),
      policy = resolve[["policy"]],
      computed = if (computed) resolve[["expr"]]
    )
  )
} # /R8::format.r8_field

#' @rdname r8_format
#' @export
print.r8_field <- function(x, ...) print_lines(x)


# %% format.r8_rule ----
#' @rdname r8_format
#' @export
format.r8_rule <- function(x, ...) {
  r8_format_lines("rule", unclass(x))
} # /R8::format.r8_rule

#' @rdname r8_format
#' @export
print.r8_rule <- function(x, ...) print_lines(x)


# %% format.r8_calc ----
#' @rdname r8_format
#' @export
format.r8_calc <- function(x, ...) {
  r8_format_lines("calc", list(expr = unclass(x)[["expr"]]))
} # /R8::format.r8_calc

#' @rdname r8_format
#' @export
print.r8_calc <- function(x, ...) print_lines(x)


# %% format.r8_each ----
#' @rdname r8_format
#' @export
format.r8_each <- function(x, ...) {
  r8_format_lines("each", list(expr = unclass(x)[["expr"]]))
} # /R8::format.r8_each

#' @rdname r8_format
#' @export
print.r8_each <- function(x, ...) print_lines(x)


# %% format.r8_variant ----
#' @rdname r8_format
#' @export
format.r8_variant <- function(x, ...) {
  v <- unclass(x)
  defaults <- vapply(
    v[["fields"]],
    function(f) {
      has <- inherits(f, "r8_field") && isTRUE(unclass(f)[["has_default"]])
      if (!has) {
        return(NA_character_)
      }
      f <- unclass(f)
      default_text(f[["default"]], f[["type"]])
    },
    ""
  )
  r8_format_lines(
    "variant",
    list(
      of = v[["of"]],
      description = v[["description"]],
      fields = v[["fields"]],
      defaults = unname(defaults),
      rules = as_rules(v[["rules"]])
    )
  )
} # /R8::format.r8_variant

#' @rdname r8_format
#' @export
print.r8_variant <- function(x, ...) print_lines(x)


# %% format.r8_params ----
#' @rdname r8_format
#' @export
format.r8_params <- function(x, ...) {
  r8_format_lines("params", unclass(x))
} # /R8::format.r8_params

#' @rdname r8_format
#' @export
print.r8_params <- function(x, ...) print_lines(x)


# %% format.r8_trait_method ----
#' @rdname r8_format
#' @export
format.r8_trait_method <- function(x, ...) {
  m <- unclass(x)
  m[["params"]] <- unclass(m[["params"]])
  # A type stands in a list (`observed_checks()`), and "Self" by itself.
  if (is.list(m[["return_type"]])) {
    m[["return_type"]] <- m[["return_type"]][[1L]]
  }
  r8_format_lines("trait_method", m)
} # /R8::format.r8_trait_method

#' @rdname r8_format
#' @export
print.r8_trait_method <- function(x, ...) print_lines(x)


# %% format.r8_impl_method ----
#' @rdname r8_format
#' @export
format.r8_impl_method <- function(x, ...) {
  m <- unclass(x)
  r8_format_lines(
    "impl_method",
    list(
      formals = names(formals(m[["fn"]])),
      return_type = m[["return_type"]]
    )
  )
} # /R8::format.r8_impl_method

#' @rdname r8_format
#' @export
print.r8_impl_method <- function(x, ...) print_lines(x)
