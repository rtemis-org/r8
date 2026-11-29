# format.R
# ::R8::
# 2026- EDG rtemis.org

# The text of declaration objects: a header that names the kind of object, in
# angle brackets, then one line per member. `format()` returns the lines, which
# the binding composes (`r8_type_lines()`, `r8_field_type_lines()`,
# `r8_format_lines()`), and `print()` writes them. R writes the R source of
# rules and defaults, and passes it as text.
# spec: R8/class-system#notation-of-a-type

# %% default_text ----
#' A default as R writes it, on one line
#'
#' @param x The default.
#'
#' @return Character: The R source of the default, cut at 60 characters; for
#'   an R8 value, its type and variant.
#'
#' @keywords internal
#' @noRd
default_text <- function(x) {
  if (is_value(x)) {
    variant <- value_variant(x)
    return(paste0(
      value_type(x),
      if (!is.null(variant)) paste0("@", variant),
      if (length(attr(x, "names", exact = TRUE)) > 0L) "(...)"
    ))
  }
  if (inherits(x, "r8_json_ir")) {
    x <- unclass(x)
  }
  cut_text(r_source_text(x))
} # /R8::default_text


# %% r_source_text ----
#' An R value as R source, with exact numbers
#'
#' A double is written with the fewest digits that identify it, as R8's JSON
#' writer writes it (ECMAScript's shortest form); a date as `as.Date()`, a
#' date-time as `as.POSIXct(tz = "UTC")`, an integer with `L`, and a named
#' vector with its names. R's own reader takes a few such texts for the
#' neighboring double; the text is for reading, and the code that R8 generates
#' checks its numbers by reading them back (`render_default()`).
#'
#' @param x An R value.
#'
#' @return Character: One line.
#'
#' @keywords internal
#' @noRd
r_source_text <- function(x) {
  plain <- function(v) {
    is.null(attributes(v)) ||
      identical(names(attributes(v)), "names")
  }
  vector_text <- function(items, nms) {
    if (!is.null(nms)) {
      items <- paste0(
        ifelse(make.names(nms) == nms, nms, paste0("`", nms, "`")),
        " = ",
        items
      )
    }
    if (length(items) == 1L && is.null(nms)) {
      items
    } else {
      paste0("c(", paste(items, collapse = ", "), ")")
    }
  }
  if (inherits(x, "Date") && length(x) > 0L) {
    items <- ifelse(is.na(x), "NA", paste0("\"", format(x), "\""))
    return(paste0("as.Date(", vector_text(items, NULL), ")"))
  }
  if (inherits(x, "POSIXct") && length(x) > 0L) {
    items <- ifelse(
      is.na(x),
      "NA",
      paste0(
        "\"",
        datetime_text(format(x, "%Y-%m-%d %H:%M:%OS6", tz = "UTC")),
        "\""
      )
    )
    return(paste0("as.POSIXct(", vector_text(items, NULL), ", tz = \"UTC\")"))
  }
  if (is.double(x) && plain(x) && length(x) > 0L) {
    return(vector_text(number_texts(x), names(x)))
  }
  if (is.integer(x) && plain(x) && length(x) > 0L) {
    return(vector_text(
      ifelse(is.na(x), "NA_integer_", paste0(x, "L")),
      names(x)
    ))
  }
  deparse1(x)
} # /R8::r_source_text


# %% datetime_text ----
#' A date-time in UTC as `as.POSIXct()` reads it
#'
#' @param x Character: `YYYY-MM-DD HH:MM:SS.ffffff`, or R8's canonical form
#'   `YYYY-MM-DDTHH:MM:SS.ffffffZ`.
#'
#' @return Character: `YYYY-MM-DD HH:MM:SS`, with the fraction of a second
#'   when it is not zero.
#'
#' @keywords internal
#' @noRd
datetime_text <- function(x) {
  x <- sub("Z$", "", sub("T", " ", x, fixed = TRUE))
  sub("(\\.[0-9]*[1-9])0+$", "\\1", sub("\\.0+$", "", x))
} # /R8::datetime_text


# %% number_texts ----
#' Doubles as the fewest digits that identify each
#'
#' @param x Double.
#'
#' @return Character: ECMAScript's shortest form of each finite number, as
#'   R8's JSON writer writes it, and `NA`, `NaN`, `Inf`, or `-Inf`.
#'
#' @keywords internal
#' @noRd
number_texts <- function(x) {
  out <- ifelse(
    is.nan(x),
    "NaN",
    ifelse(is.na(x), "NA", ifelse(x > 0, "Inf", "-Inf"))
  )
  finite <- is.finite(x)
  if (any(finite)) {
    out[finite] <- r8_number_texts(as.numeric(unname(x[finite])))
  }
  out
} # /R8::number_texts


# %% cut_text ----
#' A text of at most 60 characters
#'
#' @param text Character: The text.
#'
#' @return Character: The text, or its first 57 characters and `...`.
#'
#' @keywords internal
#' @noRd
cut_text <- function(text) {
  if (nchar(text) > 60L) paste0(substr(text, 1L, 57L), "...") else text
} # /R8::cut_text


# %% declared_default_text ----
#' The default of a declaration's field as R writes it, on one line
#'
#' @param f List: The field, of a declaration.
#'
#' @return Character: The R source of a scalar or a vector, the type and the
#'   variant of an R8 value, and the JSON text of any other default.
#'
#' @keywords internal
#' @noRd
declared_default_text <- function(f) {
  x <- f[["default"]]
  type <- f[["type"]]
  base <- if (identical(type[["kind"]], "option")) type[["inner"]] else type
  if (identical(base[["kind"]], "named")) {
    # A value of an enum is its variant's name, or an object with a tag.
    named <- if (r8_is_registered(base[["name"]])) r8_type_ir(base[["name"]])
    variant <- if (is.character(x)) x else x[[named[["tag"]] %||% ""]]
    return(paste0(
      base[["name"]],
      if (is.character(variant)) paste0("@", variant),
      if (is.list(x) && length(x) > is.character(variant)) "(...)"
    ))
  }
  if (is.character(x) && identical(base[["kind"]], "double")) {
    # A non-finite number, which JSON writes as a string.
    return(switch(x, Infinity = "Inf", `-Infinity` = "-Inf", x))
  }
  element <- if (identical(base[["kind"]], "vec")) base[["element"]][["kind"]]
  doubles <- identical(base[["kind"]], "double") ||
    (identical(element, "double") && is.list(x) && length(x) > 0L)
  text <- if (is.character(x) && identical(base[["kind"]], "date")) {
    paste0("as.Date(", deparse1(x), ")")
  } else if (is.character(x) && identical(base[["kind"]], "posixct")) {
    paste0("as.POSIXct(\"", datetime_text(x), "\", tz = \"UTC\")")
  } else if (doubles && all(vapply(as.list(x), is.numeric, NA))) {
    # Numbers as the JSON writer writes them, in R's syntax.
    r_source_text(as.numeric(unlist(x)))
  } else {
    render_default(x, type, "")
  }
  cut_text(
    if (startsWith(text, "R8::json_ir(")) unclass(r8_ir_json(x)) else text
  )
} # /R8::declared_default_text


# %% rule_text ----
#' A rule on one line, as R writes it
#'
#' @param x A rule, an `r8_rule` or a rule of a declaration.
#'
#' @return Character: The invariant, and `when` with its condition.
#'
#' @keywords internal
#' @noRd
rule_text <- function(x) {
  paste0(
    logic_text(x[["invariant"]]),
    if (!is.null(x[["when"]])) paste0(", when ", logic_text(x[["when"]]))
  )
} # /R8::rule_text


# %% declaration_texts ----
#' The R texts of the defaults and rules of a declaration
#'
#' @param ir List: A type's declaration, or a field type, as R lists.
#'
#' @return List: `defaults`, one per field or column, `NA` for one without a
#'   default; `invariants` and `whens`, one per rule, `NA` for a rule without
#'   `when`. Each is in the order of the declaration: the members of each
#'   variant, then those of the type.
#'
#' @keywords internal
#' @noRd
declaration_texts <- function(ir) {
  parts <- c(ir[["variants"]], list(ir))
  fields <- unlist(
    lapply(parts, function(p) c(p[["fields"]], p[["columns"]])),
    recursive = FALSE
  )
  rules <- unlist(lapply(parts, `[[`, "rules"), recursive = FALSE)
  list(
    defaults = vapply(
      fields,
      function(f) {
        if (is.null(f[["default"]])) NA_character_ else declared_default_text(f)
      },
      ""
    ),
    invariants = vapply(rules, function(r) logic_text(r[["invariant"]]), ""),
    whens = vapply(
      rules,
      function(r) {
        if (is.null(r[["when"]])) NA_character_ else logic_text(r[["when"]])
      },
      ""
    )
  )
} # /R8::declaration_texts


# %% rule_texts ----
#' The R texts of rules
#'
#' @param rules List: Rules, `r8_rule` objects or rules of a declaration.
#'
#' @return List: `id`, `invariant`, and `when`, one per rule, `NA` for a rule
#'   without an ID or without `when`.
#'
#' @keywords internal
#' @noRd
rule_texts <- function(rules) {
  list(
    id = vapply(rules, function(r) r[["id"]] %||% NA_character_, ""),
    invariant = vapply(rules, function(r) logic_text(r[["invariant"]]), ""),
    when = vapply(
      rules,
      function(r) {
        if (is.null(r[["when"]])) NA_character_ else logic_text(r[["when"]])
      },
      ""
    )
  )
} # /R8::rule_texts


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
#' of double`), and rules and defaults as R writes them.
#'
#' @param x The object.
#' @param ... Not used.
#'
#' @return `format()`: Character, the lines. `print()`: `x`, invisibly.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' vec(type_double(min = 0), min_length = 1L)
#' field(type_integer(min = 1L), default = 10L, description = "Number of folds.")
#' rule(lo <= hi, message = "lo is at most hi.", id = "ORDER")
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
  r8_type_lines(attr(x, "r8_name", exact = TRUE), declaration_texts(type_ir(x)))
} # /R8::format.r8_type


# %% print.r8_type ----
#' @rdname r8_format
#' @export
print.r8_type <- function(x, ...) print_lines(x)


# %% format.r8_field_type ----
#' @rdname r8_format
#' @export
format.r8_field_type <- function(x, ...) {
  r8_field_type_lines(x, declaration_texts(unclass(x)))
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
      default = if (isTRUE(f[["has_default"]])) default_text(f[["default"]]),
      description = f[["description"]],
      unit = f[["unit"]],
      unique = isTRUE(f[["unique"]]),
      absent = isFALSE(f[["required"]]),
      sensitive = isTRUE(f[["sensitive"]]),
      policy = resolve[["policy"]],
      computed = if (computed) logic_text(resolve[["expr"]])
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
  r <- unclass(x)
  r8_format_lines(
    "rule",
    c(lapply(rule_texts(list(r)), `[[`, 1L), list(message = r[["message"]]))
  )
} # /R8::format.r8_rule

#' @rdname r8_format
#' @export
print.r8_rule <- function(x, ...) print_lines(x)


# %% format.r8_calc ----
#' @rdname r8_format
#' @export
format.r8_calc <- function(x, ...) {
  r8_format_lines("calc", list(expr = logic_text(unclass(x)[["expr"]])))
} # /R8::format.r8_calc

#' @rdname r8_format
#' @export
print.r8_calc <- function(x, ...) print_lines(x)


# %% format.r8_variant ----
#' @rdname r8_format
#' @export
format.r8_variant <- function(x, ...) {
  v <- unclass(x)
  defaults <- vapply(
    v[["fields"]],
    function(f) {
      has <- inherits(f, "r8_field") && isTRUE(unclass(f)[["has_default"]])
      if (has) default_text(unclass(f)[["default"]]) else NA_character_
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
      rules = rule_texts(as_rules(v[["rules"]]))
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
