# resolve.R
# ::R8::
# 2026- EDG rtemis.org

# %% pending_fields ----
#' The absent fields of a struct value that resolution fills
#'
#' @param x An R8 struct value.
#'
#' @return Named character: The policy (`"context"` or `"computed"`) of each
#'   absent field, named by the field.
#'
#' @keywords internal
#' @noRd
pending_fields <- function(x) {
  r8_pending_fields(x)
} # /R8::pending_fields


# %% r8resolve ----
#' Resolve a value's pending fields
#'
#' Fills the absent fields of type `type_option()` that a struct declares with a
#' fill policy: a field of `field(type_option(T), context = TRUE)` from
#' `context`, and a field of `field(type_option(T), compute = calc(expr))` from its
#' expression over the other fields, in dependency order. The result is a new
#' value, validated; `x` is unchanged. A context field missing from
#' `context` stays absent.
#'
#' @param x An R8 struct value.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param context Named list: Values of context fields, by name.
#' @param verbosity Integer [0, Inf): 0 writes no message and signals none, 1
#'   the summary of the changes that the call makes to the values given,
#'   grouped by kind, and 2 and above a line for each change.
#'
#' @return The resolved R8 value.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Dose <- new_struct("Dose", fields = list(
#'   mg = field(type_option(type_double()), context = TRUE, unit = "mg"),
#'   g = field(type_option(type_double()), compute = calc(mg / 1000), unit = "g")
#' ))
#' r8resolve(Dose(), context = list(mg = 250))$g
#' options(op)
#'
#' @export
r8resolve <- function(x, ..., context = list(), verbosity = 1L) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  if (!is_value(x) || !is.null(value_variant(x))) {
    refuse_argument("x", x, "struct_value")
  }
  if (!is.list(context) || (length(context) > 0L && is.null(names(context)))) {
    refuse_argument("context", context, "context")
  }
  require_current(x)
  mode <- .Call(
    .r8_c_enter,
    verbosity,
    FALSE, # explicit
    FALSE, # reorder_levels
    FALSE, # round_to_microsecond
    FALSE, # remove_attributes
    FALSE, # drop_members
    FALSE # sort_names
  )
  on.exit(.Call(.r8_c_leave, mode), add = TRUE)
  pending <- pending_fields(x)
  unknown <- setdiff(names(context), names(pending[pending == "context"]))
  if (length(unknown) > 0L) {
    r8_fail(
      "context_unknown",
      type_name = value_type(x),
      name = unknown[[1L]],
      pending = names(pending[pending == "context"]),
      received = unknown[[1L]]
    )
  }
  fields <- unclass(x)
  attributes(fields) <- list(names = names(fields))
  for (n in names(context)) {
    fields[n] <- list(context[[n]])
  }
  res <- r8_resolve_value(fields, value_type(x))
  if (!is.null(res[["errors"]])) {
    value_abort("Cannot resolve", value_type(x), res[["errors"]])
  }
  .Call(.r8_c_inform, verbosity)
  res[["value"]]
} # /R8::r8resolve
