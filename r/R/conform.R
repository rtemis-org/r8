# conform.R
# ::R8::
# 2026- EDG rtemis.org

# %% has_unique_names ----
#' Whether every member of a list has a name of its own
#'
#' @param x A list.
#'
#' @return Logical: `TRUE` for a list without members, and for one whose
#'   members each have a name, none empty, missing, or repeated.
#'
#' @keywords internal
#' @noRd
has_unique_names <- function(x) {
  nm <- names(x)
  length(x) == 0L ||
    (!is.null(nm) && !anyNA(nm) && all(nzchar(nm)) && !anyDuplicated(nm))
} # /R8::has_unique_names


# %% conform_value ----
#' Conform one value to a field type
#'
#' Makes the changes of an R object that keep every value, which a call that
#' names its type makes without a message: an `Rle` expanded, a `POSIXlt` read
#' as a `POSIXct`, a character vector read as a factor of the declared levels,
#' and a struct constructed from a list whose members each have a name of
#' their own. A text outside the declared levels becomes a level after them,
#' which construction refuses as `not_a_level`, naming the text. Every other
#' form, its attributes included, reaches construction as given, which decides
#' each change and each refusal under the permissions of the call.
#'
#' @param x The value.
#' @param type An IR field type (a list).
#'
#' @return The conformed value.
#'
#' @keywords internal
#' @noRd
conform_value <- function(x, type) {
  if (is.null(x)) {
    return(NULL)
  }
  kind <- type[["kind"]]
  if (kind == "option") {
    return(conform_value(x, type[["inner"]]))
  }
  if (inherits(x, "Rle")) {
    x <- methods::as(x, "vector")
  }
  if (inherits(x, "POSIXlt")) {
    x <- as.POSIXct(x)
  }
  if (kind == "factor" && is.character(x) && !is.object(x)) {
    declared <- unlist(type[["levels"]])
    texts <- unique(x[!is.na(x)])
    return(factor(
      x,
      levels = c(declared, setdiff(texts, declared)),
      ordered = isTRUE(type[["ordered"]])
    ))
  }
  if (kind == "vec" && is.list(x) && !is.object(x)) {
    x[] <- lapply(x, conform_value, type = type[["element"]])
    return(x)
  }
  if (
    kind == "named" &&
      is.list(x) &&
      !is.object(x) &&
      has_unique_names(x)
  ) {
    ir <- tryCatch(r8_type_ir(type[["name"]]), error = function(e) NULL)
    if (identical(ir[["kind"]], "struct")) {
      return(conform_struct(x, type[["name"]]))
    }
  }
  x
} # /R8::conform_value


# %% conform_struct ----
#' Conform the fields of a struct and construct it
#'
#' Each member that is a field is conformed to its type (`conform_value()`);
#' construction decides every other member: under the call's `drop_members` it
#' drops it (`members_dropped`), and it refuses it otherwise
#' (`unknown_field`), naming the nearest field.
#'
#' @param x List: The members, each named once.
#' @param qname Character: The struct's qualified name.
#'
#' @return An R8 value.
#'
#' @keywords internal
#' @noRd
conform_struct <- function(x, qname) {
  ir <- r8_type_ir(qname)
  names <- vapply(ir[["fields"]], function(f) f[["name"]], character(1))
  for (k in seq_along(ir[["fields"]])) {
    name <- names[[k]]
    if (!is.null(x[[name]])) {
      x[name] <- list(conform_value(x[[name]], ir[["fields"]][[k]][["type"]]))
    }
  }
  res <- r8_new_value(x, qname, "")
  if (inherits(res, "r8_problems")) {
    construct_error(res, qname, "", inputs = x, conform = TRUE)
  }
  res
} # /R8::conform_struct


# %% fields_bare ----
#' The fields of a value or a list, without other attributes
#'
#' @param x An R8 value or a list of fields.
#'
#' @return A plain list of the fields, named, without the S4 bit.
#'
#' @keywords internal
#' @noRd
fields_bare <- function(x) {
  if (isS4(x)) {
    x <- asS3(x)
  }
  fields <- attr(x, "names", exact = TRUE)
  attributes(x) <- NULL
  names(x) <- fields
  x
} # /R8::fields_bare


# %% r8conform ----
#' Conform an R object to a type
#'
#' Turns a list of the fields of a struct, each named once, into a value of the
#' struct. The changes that keep every value are made without a message, since
#' the call names its type: an `Rle` expanded, a `POSIXlt` read as a `POSIXct`,
#' a character vector read as a factor of the declared levels, a nested struct
#' constructed from a list, the names of a `type_btree_map()` sorted by code
#' point, and the changes of storage that the type determines, such as a whole
#' double stored as an integer. A tibble or a
#' `data.table` is a table field's value as given.
#'
#' The changes that discard part of the object are refused unless a permission
#' argument asks for them, and the refusal suggests the argument: the names and
#' the other attributes of a scalar, a vector, a list, or a factor
#' (`remove_attributes`), and the members that are not fields
#' (`drop_members`). A classed vector given for a type of plain vectors, such
#' as a factor or a `difftime` given for numbers, and a matrix given for a
#' vector, are refused with or without `remove_attributes`: without their
#' attributes they hold other values. A text outside the declared levels of a
#' factor is refused as `not_a_level`, and a character vector given for
#' `type_factor_open()` is refused, since the type does not state the order of
#' its levels. Construction itself stays strict: a value that `r8conform()`
#' cannot make valid raises the errors of the type's constructor.
#'
#' The changes that the permission arguments ask for are stated in one message
#' of the class `r8_conversion`, as `r8set()` states them.
#'
#' @param x List: The fields of a value, each member named once.
#' @param type An R8 struct type object.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param reorder_levels Logical: If TRUE, a factor whose levels are its
#'   type's levels in another order is re-coded to the declared order, which a
#'   message states (`levels_reordered`); otherwise it is refused
#'   (`levels_order`).
#' @param round_to_microsecond Logical: If TRUE, a date-time below the
#'   microsecond is rounded to the nearest microsecond, a tie to the even
#'   count, which a message states (`datetime_rounded`); otherwise it is
#'   refused (`not_microsecond`).
#' @param remove_attributes Logical: If TRUE, the attributes of a value beyond
#'   those of its stored form, such as the names of a vector given for a
#'   vector of numbers, are removed, which a message states
#'   (`attributes_removed`); otherwise they are refused (`unknown_attributes`).
#' @param drop_members Logical: If TRUE, the members of `x`, and of a list
#'   given for a nested struct, that are not fields are dropped, which a
#'   message states (`members_dropped`); otherwise they are refused
#'   (`unknown_field`), with the nearest field.
#' @param verbosity Integer [0, Inf): 0 writes no message and signals none, 1
#'   the summary of the changes that the permission arguments asked for,
#'   grouped by kind, and 2 and above a line for each change.
#'
#' @return The R8 value.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Weights <- new_struct("Weights", fields = list(w = type_vec(type_double(min = 0))))
#' q <- stats::quantile(c(1, 2, 3))
#' try(r8conform(list(w = q), Weights))
#' x <- r8conform(list(w = q), Weights, remove_attributes = TRUE)
#' options(op)
#'
#' @export
r8conform <- function(
  x,
  type,
  ...,
  reorder_levels = FALSE,
  round_to_microsecond = FALSE,
  remove_attributes = FALSE,
  drop_members = FALSE,
  verbosity = 1L
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  if (!inherits(type, "r8_struct_type")) {
    refuse_argument("type", type, "struct_type")
  }
  if (!is.list(x) || !has_unique_names(x)) {
    refuse_argument("x", x, "named_fields")
  }
  mode <- .Call(
    .r8_c_enter,
    verbosity,
    TRUE, # explicit
    reorder_levels,
    round_to_microsecond,
    remove_attributes,
    drop_members,
    TRUE # sort_names
  )
  on.exit(.Call(.r8_c_leave, mode), add = TRUE)
  # Attributes and the S4 bit beyond those of R8's values: refused, or removed
  # under `remove_attributes`. spec: R8/class-system#values-in-r
  found <- .Call(wrap__r8_value_attributes, x, attr(type, "r8_name"))
  if (inherits(found, "r8_problems")) {
    construct_error(
      found,
      attr(type, "r8_name"),
      "",
      inputs = x,
      conform = TRUE
    )
  }
  if (isTRUE(found)) {
    x <- fields_bare(x)
  }
  value <- conform_struct(x, attr(type, "r8_name"))
  .Call(.r8_c_inform, verbosity)
  value
} # /R8::r8conform
