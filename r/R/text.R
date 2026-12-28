# text.R
# ::R8::
# 2026- EDG rtemis.org

# Text output: `r8_text` objects, the default layout of a value, the theme,
# the output type, and the format() and print() methods of values and text.
# The Rust core lays out and encodes text (src/rust/src/text.rs).

# The output type, color depth, and theme of the running print(), the first
# sources of the settings `output_type` and `theme` (`r8setting()`), which a
# Print impl that writes with cat() reads.
.r8_print <- new.env(parent = emptyenv())

# %% new_r8_text ----
#' An `r8_text` object from its parts
#'
#' @param parts List: `lines`, `line`, `start`, `end`, `role`, and `depth`.
#'
#' @return An `r8_text` object.
#'
#' @keywords internal
#' @noRd
new_r8_text <- function(parts) {
  lines <- as.character(parts[["lines"]])
  structure(
    lines,
    class = "r8_text",
    r8_spans = list(
      line = as.integer(parts[["line"]]),
      start = as.integer(parts[["start"]]),
      end = as.integer(parts[["end"]]),
      role = as.character(parts[["role"]])
    ),
    r8_depth = as.integer(parts[["depth"]]),
    r8_plain = lines
  )
} # /R8::new_r8_text


# %% text_parts ----
#' The parts of an `r8_text` object
#'
#' The lines, spans, and depths that the core encodes. Text whose lines
#' differ from its stored plain copy, after `sub()` or `toupper()`, keeps its
#' lines and drops its spans and depths, with a warning.
#'
#' @param x An `r8_text` object.
#'
#' @return List: `lines`, `line`, `start`, `end`, `role`, and `depth`.
#'
#' @keywords internal
#' @noRd
text_parts <- function(x) {
  lines <- enc2utf8(as.character(x))
  lines[is.na(lines)] <- "NA"
  spans <- attr(x, "r8_spans")
  depth <- attr(x, "r8_depth")
  intact <- !is.null(spans) &&
    length(depth) == length(lines) &&
    identical(lines, attr(x, "r8_plain"))
  if (!intact) {
    if (!is.null(spans)) {
      r8_warn("warn_text_roles_dropped")
    }
    spans <- list(
      line = integer(),
      start = integer(),
      end = integer(),
      role = character()
    )
    depth <- integer(length(lines))
  }
  list(
    lines = lines,
    line = spans[["line"]],
    start = spans[["start"]],
    end = spans[["end"]],
    role = spans[["role"]],
    depth = depth
  )
} # /R8::text_parts


# %% as_r8_text ----
#' Text as an `r8_text` object
#'
#' An `r8_text` object is kept; an R8 value gives its text (`value_text()`);
#' other objects are coerced to character, each element the lines of user text
#' that the core makes of it (`r8_span_text()`): `\n`, `\r\n`, and `\r` each
#' end a line, and every other control character is escaped; `NA` is the text
#' `NA`, and `NULL` gives no lines.
#'
#' @param x An object.
#'
#' @return An `r8_text` object.
#'
#' @keywords internal
#' @noRd
as_r8_text <- function(x) {
  if (inherits(x, "r8_text")) {
    return(x)
  }
  if (is_value(x)) {
    return(value_text(x))
  }
  text <- enc2utf8(as.character(x))
  invalid <- !is.na(text) & !validUTF8(text)
  text[invalid] <- iconv(text[invalid], "UTF-8", "UTF-8", sub = "\ufffd")
  text[is.na(text)] <- "NA"
  new_r8_text(stack_parts(lapply(text, r8_span_text, role = "user_text")))
} # /R8::as_r8_text


# %% join_parts ----
#' Two texts' parts joined on one line
#'
#' The first line of `b` continues the last line of `a`; the other lines of
#' `b` follow.
#'
#' @param a,b List: The parts of an `r8_text` object.
#'
#' @return List: The parts of the joined text.
#'
#' @keywords internal
#' @noRd
join_parts <- function(a, b) {
  n <- length(a[["lines"]])
  if (n == 0L) {
    return(b)
  }
  if (length(b[["lines"]]) == 0L) {
    return(a)
  }
  offset <- nchar(a[["lines"]][[n]])
  first <- b[["line"]] == 1L
  list(
    lines = c(
      a[["lines"]][-n],
      paste0(a[["lines"]][[n]], b[["lines"]][[1L]]),
      b[["lines"]][-1L]
    ),
    line = c(a[["line"]], b[["line"]] + n - 1L),
    start = c(a[["start"]], b[["start"]] + ifelse(first, offset, 0L)),
    end = c(a[["end"]], b[["end"]] + ifelse(first, offset, 0L)),
    role = c(a[["role"]], b[["role"]]),
    depth = c(a[["depth"]], b[["depth"]][-1L])
  )
} # /R8::join_parts


# %% stack_parts ----
#' Texts' parts stacked, one after another
#'
#' @param parts List: The parts of `r8_text` objects.
#'
#' @return List: The parts of the stacked text.
#'
#' @keywords internal
#' @noRd
stack_parts <- function(parts) {
  offsets <- cumsum(c(0L, vapply(parts, function(p) length(p[["lines"]]), 0L)))
  list(
    lines = unlist(lapply(parts, `[[`, "lines")),
    line = unlist(Map(
      function(p, o) p[["line"]] + o,
      parts,
      offsets[-length(offsets)]
    )),
    start = unlist(lapply(parts, `[[`, "start")),
    end = unlist(lapply(parts, `[[`, "end")),
    role = unlist(lapply(parts, `[[`, "role")),
    depth = unlist(lapply(parts, `[[`, "depth"))
  )
} # /R8::stack_parts


# %% r8span ----
#' Text with a role
#'
#' Marks text with a role, which the theme styles: `r8span()` makes a line of
#' one span for each line of `text`, which `r8text()` joins with other text and
#' `c()` stacks.
#' Text output names roles, never colors, so the theme restyles every
#' encoding: ANSI, HTML, and markdown, which keeps `strong` and `emphasis`.
#'
#' The roles are `bracket`, `type_name`, `variant`, `field_name` (a struct's
#' field and a parameter), `column_name` (a column in a table's print), `scalar`,
#' `summary`, `user_text`, `strong`, `emphasis`, `muted`, `highlight`,
#' `dispatch` (the parameters that a generic dispatches on), `plain`, the
#' roles of R8's messages, `name` (a name in backticks), `suggestion` (the
#' label `Suggestion:`), `error_code`, `warning_code`, and `info_code` (the
#' code of an error, a warning, and information), and the roles of base-type
#' names after rtemislive's column types:
#' `type_number` (double), `type_integer`, `type_categorical` (factor),
#' `type_string` (character), `type_boolean` (logical), `type_datetime` (Date,
#' POSIXct, and r8_civil_datetime), and `type_other`.
#'
#' `\n`, `\r\n`, and `\r` each end a line of `text`, in every role. Every
#' other control character, of C0, DEL, and C1, the tab included, is written
#' escaped as Rust's `escape_default` writes it, `\t` and `\u{1b}`, in every
#' role and every encoding, so that a terminal shows each character of a text
#' from a file or a user as text. The characters that embed, override, or
#' isolate a direction, U+202A to U+202E and U+2066 to U+2069, are escaped too,
#' `\u{202e}`, since a terminal shows the text after one in another order; the
#' marks U+200E, U+200F, and U+061C are written as they are.
#'
#' @param text Character: One string; `\n`, `\r\n`, and `\r` each start a
#'   line.
#' @param role Character: The role.
#'
#' @return An `r8_text` object: a character vector of plain lines, each control
#'   character escaped, so that `nchar()` gives the printed width, with the
#'   spans of its roles and the depth of each line as attributes.
#'
#' @author EDG
#' @export
#'
#' @examples
#' r8text("GBM ", r8span("trained", "highlight"), " in 12 s")
r8span <- function(text, role) {
  if (!is.character(text) || length(text) != 1L || is.na(text)) {
    argument_value(text, "text", "string")
  }
  if (!is.character(role) || length(role) != 1L || !role %in% r8_roles()) {
    argument_value(role, "role", "role")
  }
  new_r8_text(r8_span_text(text, role))
} # /R8::r8span


# %% r8text ----
#' Text for output
#'
#' Joins pieces into text: character as user text, spans from `r8span()`,
#' R8 values as their text, and other `r8_text` objects. Pieces join on one
#' line: the first line of each piece continues the last line of the text
#' before it, and its other lines follow. `c()` stacks `r8_text` objects as
#' lines. A character piece is split and escaped as [r8span()] splits and
#' escapes its text: `\n`, `\r\n`, and `\r` each start a line, and every other
#' control character, and each character that reorders the text after it, is
#' written escaped, `\t`, `\u{1b}`, and `\u{202e}`.
#'
#' An `r8_text` object is a character vector of plain lines, its control
#' characters escaped, so `nchar()` gives the printed width and `cat()` writes
#' plain text. Its attributes hold the spans of its roles, the depth of each
#' line, and a copy of the plain lines; text that `sub()` or `toupper()`
#' changes encodes without roles.
#' `format()` encodes it as plain text unless its caller names another
#' output type, and `print()` writes it in the output type of the setting
#' `output_type` ([r8setting()]).
#'
#' @param ... Pieces: character, `r8_text` objects, and R8 values.
#'
#' @return An `r8_text` object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' t <- r8text("GBM ", r8span("trained", "highlight"))
#' c(t, r8text(r8span("12 s", "summary")))
#' format(t, output_type = "html")
r8text <- function(...) {
  pieces <- list(...)
  parts <- list(
    lines = character(),
    line = integer(),
    start = integer(),
    end = integer(),
    role = character(),
    depth = integer()
  )
  for (p in pieces) {
    if (!is.null(p)) {
      parts <- join_parts(parts, text_parts(as_r8_text(p)))
    }
  }
  new_r8_text(parts)
} # /R8::r8text


# %% c.r8_text ----
#' @rdname r8text
#' @export
c.r8_text <- function(...) {
  pieces <- Filter(Negate(is.null), list(...))
  new_r8_text(stack_parts(lapply(pieces, function(p) {
    text_parts(as_r8_text(p))
  })))
} # /R8::c.r8_text


# %% display_types ----
#' The types that implement `Display`
#'
#' @return Character: Qualified type names.
#'
#' @keywords internal
#' @noRd
display_types <- function() {
  r8_impl_types("R8::Display", "format", TRUE)
} # /R8::display_types


# %% line_types ----
#' The types that implement `format_line` of `Display`
#'
#' @return Character: Qualified type names.
#'
#' @keywords internal
#' @noRd
line_types <- function() {
  r8_impl_types("R8::Display", "format_line", TRUE)
} # /R8::line_types


# %% display_impl ----
#' A method of a type's `Display` impl
#'
#' @param x An R8 value.
#' @param method Character: `"format"` or `"format_line"`.
#'
#' @return Function, or `NULL` when the type has no `Display` impl of
#'   `method`.
#'
#' @keywords internal
#' @noRd
display_impl <- function(x, method = "format") {
  named_impl_fn("R8::Display", method, value_type(x))
} # /R8::display_impl


# %% value_text ----
#' The text of an R8 value
#'
#' The text of its type's `Display` impl, the text that the core composes for a
#' report of `r8check()` and for the changes of `r8dry_run()`, or its default
#' layout.
#'
#' @param x An R8 value.
#' @param summary Character or `NULL`: Text after the default layout's
#'   header.
#' @param table_style Optional character: The style of a table, `NULL` for the
#'   setting `table_style`.
#' @param other List or `NULL`: `r8_value_other(x)`, which runs the codec that
#'   refuses `x`, given by a caller that has it.
#'
#' @return An `r8_text` object.
#'
#' @keywords internal
#' @noRd
value_text <- function(
  x,
  summary = NULL,
  table_style = NULL,
  other = r8_value_other(x)
) {
  if (!is_value(x)) {
    return(as_r8_text(c(
      r8_not_value_text(),
      utils::capture.output(print(unclass(x)))
    )))
  }
  if (!is.null(other)) {
    note <- if (is.null(other[["record"]])) {
      paste0(sub("^made", "Made", other[["message"]]), ".")
    } else {
      other[["record"]][["headline"]]
    }
    # The fields of a saved Rust-stored value read under its own declaration only.
    layout <- tryCatch(
      layout_value(x, summary = summary, table_style = table_style),
      error = function(e) r8text("<", value_type(x), ">")
    )
    return(c(
      layout,
      r8text(r8span(note, "summary"))
    ))
  }
  f <- display_impl(x)
  if (!is.null(f)) {
    return(as_r8_text(f(x)))
  }
  if (inherits(x, "R8::Report")) {
    return(report_text(x))
  }
  if (inherits(x, "R8::Changes")) {
    return(changes_text(x, table_style = table_style))
  }
  if (inherits(x, "R8::Settings")) {
    return(new_r8_text(r8_settings_table_text(x)))
  }
  layout_value(x, summary = summary, table_style = table_style)
} # /R8::value_text


# %% layout_value ----
#' The default layout of an R8 value
#'
#' Reads a duplicate of the value, so that the layout fills no field cache
#' of `x`. The header of a Rust-stored value shows the size of its state.
#'
#' @param x An R8 value.
#' @param summary Character or `NULL`: Text after the header, in place of
#'   the size.
#' @param head Integer: The number of items a vector's head shows.
#' @param table_style Optional character: The style of a table, `NULL` for the
#'   setting `table_style`.
#'
#' @return An `r8_text` object.
#'
#' @keywords internal
#' @noRd
layout_value <- function(
  x,
  summary = NULL,
  head = 8L,
  table_style = NULL,
  inspect = FALSE
) {
  if (is.null(summary)) {
    parts <- r8_rust_stored_parts(x)
    if (!is.null(parts)) {
      summary <- r8_format_size(parts[["state"]])
    }
  }
  # A duplicate that keeps the identity of the value; unclass() wraps a list of
  # 64 elements or more in an object that is no value.
  copy <- r8_value_copy(x)
  new_r8_text(r8_layout_value(
    copy,
    display_types(),
    line_types(),
    display_parts,
    summary,
    as.integer(head),
    getOption("width", 80L),
    shows_unicode(),
    table_style(table_style),
    inspect
  ))
} # /R8::layout_value


# %% table_style ----
#' The style of the print of a table
#'
#' @param table_style Optional character: The style given to the print, `NULL`
#'   for the setting `table_style` (`setting_of()`).
#'
#' @return Character: The style.
#'
#' @keywords internal
#' @noRd
table_style <- function(table_style = NULL) {
  if (is.null(table_style)) {
    return(setting_of("table_style")[["value"]])
  }
  if (identical(table_style, "box") || identical(table_style, "grid")) {
    return(table_style)
  }
  argument_value(table_style, "table_style", "table_style")
} # /R8::table_style


# %% shows_unicode ----
#' Whether the output shows characters outside ASCII
#'
#' A UTF-8 locale shows them, except in a knitr document whose output is LaTeX,
#' whose fonts may lack the lines of a box.
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
shows_unicode <- function() {
  if (!isTRUE(l10n_info()[["UTF-8"]])) {
    return(FALSE)
  }
  if (
    isTRUE(getOption("knitr.in.progress")) &&
      requireNamespace("knitr", quietly = TRUE)
  ) {
    latex <- getExportedValue("knitr", "is_latex_output")
    return(!isTRUE(latex()))
  }
  TRUE
} # /R8::shows_unicode


# %% r8inspect ----
#' The structure of an R8 value, a list, or a data frame
#'
#' A header naming the type of `x`, then one line per part: the part's name, its
#' type, and its first `head` values, aligned, with the parts of a nested value
#' indented under it. The type of a vector, a factor, or a matrix states its
#' length or its shape, `double[3]`. A nested value whose type implements
#' `Display` shows the impl's text after its type, and an absent one `NULL`. The
#' header of a Rust-stored value shows the size of its state in IEC binary
#' units. A line is cut to the width of the console between two values, and ends
#' in `...` where values are left out. `head = 0` shows the types alone.
#' `r8inspect()` reads no vector whole.
#'
#' An R8 table shows a header with its type, rows, and columns, then one line
#' per column: its name, the notation of its type with its unit, and its first
#' `head` cells. A column's description, its
#' name before a cleaning of names, and the column whose texts it holds each
#' follow on a line below it. Every rule of the table follows the columns, the
#' rules of its type first. `print()` of a table shows its grid instead, the
#' columns that fit the width and the first and last rows; `str()` of an R8
#' value shows what `r8inspect()` shows.
#'
#' A list or a data frame shows the same way, with each element's type
#' inferred from the R object: the header names the class and the number of
#' elements, or the rows and columns in the notation of a table's header
#' (`<data.frame> 150 rows × 5 columns`), and each element or column follows
#' on its own line. A nested list shows as `list[3]` with its elements
#' indented, to a depth of three and at most 32 of them; an element without a
#' name shows its position, `[[2]]`. An atomic vector shows as an element
#' without its name, `integer[3]  1 2 3`.
#'
#' A structure shows 128 lines under its header, then the number of the parts
#' left out, `72 more columns`.
#'
#' A `Display` or `Print` impl can build on the structure with `r8text()` and
#' `c()`.
#'
#' @param x An R8 value, a list, a data frame, or an atomic vector.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param head Integer: The number of values that a line shows: the items of a
#'   vector, or the cells of a column. `0` shows the types alone.
#'
#' @return An `r8_text` object, which prints the structure.
#'
#' @author EDG
#' @export
#'
#' @examples
#' GBM <- new_struct("GBM", fields = list(
#'   n_trees = field(type_integer()),
#'   shrinkage = field(type_double())
#' ))
#' r8inspect(GBM(n_trees = 500L, shrinkage = 0.01))
#' r8inspect(list(model = "GBM", n_trees = 500L, auc = c(0.81, 0.84, 0.79)))
#' r8inspect(iris)
#' r8inspect(iris, head = 0)
#' r8inspect(r8to_raven(iris, rules = list(rule(Sepal.Length > 0))))
r8inspect <- function(x, ..., head = 8L) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  if (!is.numeric(head) || length(head) != 1L || is.na(head) || head < 0) {
    head <- argument_value(head, "head", "count")
  }
  if (is_value(x)) {
    return(layout_value(x, head = head, inspect = TRUE))
  }
  if (
    is.data.frame(x) ||
      (is.list(x) && !is.object(x)) ||
      (is.atomic(x) && !is.null(x))
  ) {
    return(new_r8_text(r8_layout_object(
      x,
      display_types(),
      line_types(),
      display_parts,
      as.integer(head),
      getOption("width", 80L),
      shows_unicode()
    )))
  }
  refuse_argument("x", x, "inspect")
} # /R8::r8inspect


# %% display_parts ----
#' The `Display` text of a nested R8 value
#'
#' @param v An R8 value whose type implements `Display`.
#' @param line Logical: If `TRUE`, the text of its impl of `format_line`.
#'
#' @return List: The parts of an `r8_text` object; for `line`, Character: one
#'   string without a line break, or `NULL` for the core's line
#'   (`impl_line()`).
#'
#' @keywords internal
#' @noRd
display_parts <- function(v, line = FALSE) {
  if (line) {
    return(impl_line(v))
  }
  text_parts(as_r8_text(display_impl(v)(v)))
} # /R8::display_parts


# %% format_line ----
#' The text of an object on one line
#'
#' Gives the text of `x` on one line: the text that a nested value shows inside
#' another value's text, in the Received line of a refusal, and in a summary of
#' a list. An R8 value writes its type, then its first fields as
#' `name = value`, at most five, then the number of fields left
#' (`<demo::Fit> model = "GBM", auc = 0.81, and 2 more`), cut at the width of
#' the console; a field whose value is an R8 value writes that value's text on
#' one line in parentheses. A type object, a function of [new_function()], a
#' generic, and a trait write the header of their print, then their contents,
#' cut as a value's fields are: a type its fields, columns, or variants
#' (`<r8 struct demo::Fit v1> model: character, auc: double`), a function and a
#' generic their parameters and return type
#' (`<r8 function demo::bmi v1> (weight: double, height: double) -> double`),
#' and a trait its methods (`<r8 trait demo::Area> area(x) -> double`). A field
#' type, a host class, a rule, an expression of `calc()` or `each()`, and a plan
#' of [r8explain()] write the first line of their print
#' (`<r8 rule ORDER> lo <= hi`), which the width of the console does not cut.
#' Another object writes its class or type, its length, and its first elements
#' (`integer[3] 1 2 3`).
#'
#' `format_line()` is the provided method `format_line` of the standard trait
#' [Display][standard_traits]: a type that implements `Display` may implement
#' it too, with `implement(format_line, Type) <- function(x, ...)`, after its
#' `format` method, and every value of the type then shows the text that it
#' returns, inside another value's text and in a call of `format_line()`. The
#' impl returns one string without a line break; any other result is refused
#' (`format_line_result`). A value made under another declaration of its
#' type shows the text above, and calls no impl.
#'
#' @param x An R object.
#' @param ... Must be empty. An entry here is refused
#'   (`call_arguments_unmatched`).
#'
#' @return Character: One string without a line break.
#'
#' @author EDG
#' @export
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' ModelScore <- new_struct("ModelScore", fields = list(
#'   model = type_character(),
#'   auc = type_double()
#' ))
#' format_line(ModelScore)
#' format_line(ModelScore(model = "GBM", auc = 0.81))
#' implement(format, ModelScore) <- function(x, ...) {
#'   sprintf("%s, AUC %.2f", x$model, x$auc)
#' }
#' implement(format_line, ModelScore) <- function(x, ...) {
#'   sprintf("%s (AUC %.2f)", x$model, x$auc)
#' }
#' format_line(ModelScore(model = "GBM", auc = 0.81))
#' format_line(1:3)
#' options(op)
format_line <- function(x, ...) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  UseMethod("format_line")
} # /R8::format_line


# %% format_line.default ----
#' @rdname format_line
#' @export
format_line.default <- function(x, ...) {
  core_line(x, getOption("width", 80L))
} # /R8::format_line.default


# %% core_line ----
#' The core's one-line text of an object
#'
#' @param x An R object.
#' @param width Integer: The characters of the line.
#' @param header_brackets Logical: Whether an R8 value's header is written in
#'   angle brackets, `<ns::Type>`.
#'
#' @return Character: One string.
#'
#' @keywords internal
#' @noRd
core_line <- function(x, width, header_brackets = TRUE) {
  r8_format_line(
    x,
    line_types(),
    display_parts,
    width,
    shows_unicode(),
    header_brackets
  )
} # /R8::core_line


# %% line_method ----
#' The S3 method of an impl of `format_line`
#'
#' Checks that the impl's text is one string without a line break; a value
#' made under another declaration of its type, and a compiled impl's `NULL`
#' (Rust's `None`), take `format_line.default()`.
#'
#' @param f Function: The impl's `format_line` method.
#'
#' @return Function.
#'
#' @keywords internal
#' @noRd
line_method <- function(f) {
  force(f)
  compiled <- isTRUE(attr(f, "r8_compiled"))
  function(x, ...) {
    value <- is_value(x)
    if (value && !is.null(r8_value_other(x))) {
      return(format_line.default(x))
    }
    text <- f(x, ...)
    if (compiled && is.null(text)) {
      return(format_line.default(x))
    }
    one_line_of(text, if (value) value_type(x) else class(x)[[1L]])
  }
} # /R8::line_method


# %% impl_line ----
#' The line of a value's impl of `format_line`
#'
#' @param v An R8 value.
#'
#' @return Character: The impl's line, checked by `one_line_of()`; `NULL` for
#'   the core's line, where the type has no impl, the value was made under
#'   another declaration of its type, or a compiled impl returns `NULL`
#'   (Rust's `None`).
#'
#' @keywords internal
#' @noRd
impl_line <- function(v) {
  f <- display_impl(v, "format_line")
  if (is.null(f) || !is.null(r8_value_other(v))) {
    return(NULL)
  }
  text <- f(v)
  if (is.null(text) && isTRUE(attr(f, "r8_compiled"))) {
    return(NULL)
  }
  one_line_of(text, value_type(v))
} # /R8::impl_line


# %% one_line_of ----
#' Check the text of an impl of `format_line`
#'
#' @param text The impl's result.
#' @param type_name Character: The type or class whose impl gave it.
#'
#' @return `text`: one string without a line break. Raises the core's refusal
#'   of any other result (`format_line_result`).
#'
#' @keywords internal
#' @noRd
one_line_of <- function(text, type_name) {
  unwrap(r8_line_result(text, type_name))
} # /R8::one_line_of


# %% host_kind ----
#' The kind of host R runs in, for the output type of print()
#'
#' Ark, the R kernel of Positron, attaches the environment `tools:positron` to
#' the search path wherever it runs, also in a notebook and in the interactive
#' window of VS Code. There standard output is no terminal and
#' `.Platform$GUI` is not `"Positron"`, and the front end shows ANSI styles in
#' 24-bit color.
#'
#' @return Character: `positron`, `rstudio`, `rstudio_color`,
#'   `no_ansi_gui`, or `other`.
#'
#' @keywords internal
#' @noRd
host_kind <- function() {
  gui <- .Platform[["GUI"]]
  if (identical(gui, "Positron") || "tools:positron" %in% search()) {
    "positron"
  } else if (identical(gui, "RStudio")) {
    if (nzchar(Sys.getenv("RSTUDIO_CONSOLE_COLOR"))) {
      "rstudio_color"
    } else {
      "rstudio"
    }
  } else if (gui %in% c("AQUA", "Rgui")) {
    "no_ansi_gui"
  } else {
    "other"
  }
} # /R8::host_kind


# %% check_output_type ----
#' Checks an `output_type` argument
#'
#' @param output_type Character or `NULL`.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
check_output_type <- function(output_type) {
  types <- c("plain", "ansi", "html", "markdown")
  if (
    !is.null(output_type) &&
      !(is.character(output_type) &&
        length(output_type) == 1L &&
        output_type %in% types)
  ) {
    argument_value(output_type, "output_type", "output_type")
  }
  invisible(NULL)
} # /R8::check_output_type


# %% determine_output ----
#' The output type and color depth of print()
#'
#' The output type that the caller names, or the setting `output_type`, which
#' the binding reads from R's sources in the order of the core's list
#' (`r8_determine_output()`): the running print, the option `r8.output_type`,
#' the environment variable `R8_OUTPUT_TYPE`, and the session.
#'
#' @param output_type Character or `NULL`: The output type the caller
#'   names.
#'
#' @return List: `type`, the output type; `depth`, the color depth, `256` or
#'   `24bit`; and `source`, the position of its source among R's sources of
#'   `output_type`, from 1, or 0 for the caller's choice.
#'
#' @keywords internal
#' @noRd
determine_output <- function(output_type = NULL) {
  check_output_type(output_type)
  refuse_source(r8_determine_output(output_type, output_facts()))
} # /R8::determine_output


# %% output_facts ----
#' The facts from which R8 determines the output type of print()
#'
#' @return List: `running` and `running_depth`, the output type and color depth
#'   of the running print, or `NULL`; and the facts of the session,
#'   `no_color`, `knitr`, `host` (`host_kind()`), `terminal`, and `truecolor`.
#'
#' @keywords internal
#' @noRd
output_facts <- function() {
  list(
    running = .r8_print[["output_type"]],
    running_depth = .r8_print[["depth"]],
    no_color = nzchar(Sys.getenv("NO_COLOR")),
    knitr = isTRUE(getOption("knitr.in.progress")),
    host = host_kind(),
    terminal = isatty(stdout()),
    truecolor = Sys.getenv("COLORTERM") %in% c("truecolor", "24bit")
  )
} # /R8::output_facts


# %% r8theme ----
#' A theme for text output
#'
#' R8's theme with the styles of the named roles replaced. Each argument is
#' a role, whose value is a list of any of `color` (a hex code such as
#' `"#6CA3A0"`, or `NA` for the host's default color), `bold`, and `italic`;
#' the members it leaves out keep R8's style. ANSI output in 256 colors uses
#' the nearest color of the 256-color palette. `options(r8.theme = )` sets
#' the theme of `format()` and `print()` (the setting `theme`, [r8setting()]),
#' and their `theme` argument overrides it.
#'
#' R8's theme shows brackets, variants, and highlighted text in rtemis teal
#' (`#6CA3A0`). Type names, column names in a table's print, and strong text
#' are bold. Summaries and muted text
#' are gray (`#808080`). Emphasis is italic.
#' The names of base types take rtemislive's colors of column types, at a
#' lightness that reads on light and dark backgrounds: double `#2E81CC`,
#' integer `#008C92`, factor `#128F5A`, character `#CC566E`, logical
#' `#866BD8`, and Date, POSIXct, and r8_civil_datetime `#C056AC`. The parameters that a generic
#' dispatches on are mauve (`#A8737F`).
#'
#' @param ... Styles by role, each a list of the fields of `R8::Style`:
#'   `color`, a hex code such as `"#6CA3A0"`, and `bold` and `italic`, `TRUE` or
#'   `FALSE`. A field left out keeps the default theme's style, and `NA` or
#'   `NULL` clears it.
#'
#' @return An `r8_theme` object: a style per role.
#'
#' @author EDG
#' @export
#'
#' @examples
#' th <- r8theme(type_name = list(color = "#0F6A66"), muted = list(italic = TRUE))
#' th[["type_name"]]
r8theme <- function(...) {
  overrides <- list(...)
  res <- unwrap(r8_theme(overrides))
  if (inherits(res, "r8_problems")) {
    value_abort(
      res[["errors"]],
      key = "value_problems_argument"
    )
  }
  structure(
    res,
    class = "r8_theme",
    r8_named = as.character(names(overrides))
  )
} # /R8::r8theme


# %% format.r8_theme ----
#' @rdname r8theme
#' @param x An `r8_theme` object.
#' @export
format.r8_theme <- function(x, ...) {
  format(theme_text(x), ...)
} # /R8::format.r8_theme


# %% print.r8_theme ----
#' @rdname r8theme
#' @export
print.r8_theme <- function(x, ...) {
  print(theme_text(x), ...)
  invisible(x)
} # /R8::print.r8_theme


# %% theme_text ----
#' The text of a theme
#'
#' @param x An `r8_theme` object; one whose members are not styles of R8's
#'   roles is refused as no theme.
#'
#' @return An `r8_text` object.
#'
#' @keywords internal
#' @noRd
theme_text <- function(x) {
  if (!r8_is_theme(x)) {
    refuse_argument("x", x, "theme")
  }
  new_r8_text(r8_theme_text(unclass(x)))
} # /R8::theme_text


# %% r8css ----
#' The stylesheet of R8's html classes mode
#'
#' HTML that `format(x, output_type = "html", html_style = "classes")`
#' writes marks each span with a class per role, `r8-<role>`, inside a `pre`
#' element of class `r8`; this stylesheet styles those classes. It holds the
#' rule of `pre.r8`: the line height of the font, which box-drawing characters
#' fill, so that the lines of a table's box join, and no break of a line that is
#' wider than the page, which then scrolls; then the rules of the theme; then,
#' under `@media (prefers-color-scheme: light)` and
#' `(prefers-color-scheme: dark)`, the light and dark variants of R8's
#' theme for the roles the theme does not name: rtemis green in place of
#' teal on light pages, and rtemislive's light and dark colors of base types.
#' Each color is a CSS variable, `--r8-<role>`, which a page can set.
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param theme Optional `r8_theme` object: The theme; `NULL` takes the setting
#'   `theme` ([r8setting()]).
#' @param style_element Logical: Wrap the stylesheet in a `<style>` element.
#'
#' @return Character: The stylesheet, one string.
#'
#' @author EDG
#' @export
#'
#' @examples
#' cat(r8css())
#' cat(r8css(
#'   theme = r8theme(type_name = list(color = "#0F6A66")),
#'   style_element = TRUE
#' ))
r8css <- function(..., theme = NULL, style_element = FALSE) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  if (!is.null(theme) && !r8_is_theme(theme)) {
    refuse_argument("theme", theme, "theme")
  }
  theme <- theme %||% setting_of("theme")[["value"]]
  named <- if (is.null(theme)) {
    character()
  } else {
    as.character(attr(theme, "r8_named"))
  }
  out <- r8_css_text(if (is.null(theme)) NULL else unclass(theme), named)
  if (isTRUE(style_element)) paste0("<style>\n", out, "\n</style>") else out
} # /R8::r8css


# %% determine_theme ----
#' The theme table of format() and print()
#'
#' @param theme An `r8_theme` object, or `NULL` for the setting `theme`.
#'
#' @return List or `NULL`: The theme table, `NULL` for R8's theme.
#'
#' @keywords internal
#' @noRd
determine_theme <- function(theme) {
  if (!is.null(theme) && !r8_is_theme(theme)) {
    refuse_argument("theme", theme, "theme")
  }
  theme <- theme %||% setting_of("theme")[["value"]]
  if (is.null(theme)) NULL else unclass(theme)
} # /R8::determine_theme


# %% encode_text ----
#' Text encoded as one output type
#'
#' @param x Text: an `r8_text` object or anything `as_r8_text()` takes.
#' @param output_type Character or `NULL`: The output type; `NULL` takes the
#'   setting `output_type`.
#' @param theme An `r8_theme` object or `NULL`.
#' @param depth Character or `NULL`: The color depth of `ansi`; `NULL`
#'   determines it.
#' @param inline Logical: markdown writes one line.
#' @param html_style Character or `NULL`: `"inline"` or `"classes"`; `NULL`
#'   determines it.
#'
#' @return Character: One string, lines joined by line breaks.
#'
#' @keywords internal
#' @noRd
encode_text <- function(
  x,
  output_type,
  theme = NULL,
  depth = NULL,
  inline = FALSE,
  html_style = NULL
) {
  if (is.null(output_type)) {
    determined <- determine_output()
    output_type <- determined[[1L]]
    depth <- depth %||% determined[[2L]]
  }
  check_output_type(output_type)
  html_style <- determine_html_style(html_style, output_type)
  depth <- depth %||%
    .r8_print[["depth"]] %||%
    determine_output(output_type)[[2L]]
  r8_text_encode(
    text_parts(as_r8_text(x)),
    output_type,
    determine_theme(theme),
    depth,
    identical(html_style, "classes"),
    isTRUE(inline)
  )
} # /R8::encode_text


# %% determine_html_style ----
#' The style of html output
#'
#' @param html_style Character or `NULL`: `"inline"` or `"classes"`; `NULL`
#'   takes the setting `html_style`.
#' @param output_type Character: The output type.
#'
#' @return Character: `"inline"` or `"classes"`.
#'
#' @keywords internal
#' @noRd
determine_html_style <- function(html_style, output_type) {
  if (
    !is.null(html_style) &&
      !(is.character(html_style) &&
        length(html_style) == 1L &&
        html_style %in% c("inline", "classes"))
  ) {
    argument_value(html_style, "html_style", "html_style")
  }
  if (!is.null(html_style) && !identical(output_type, "html")) {
    argument_rules(
      "R8::format",
      list(html_style = html_style, output_type = output_type)
    )
  }
  html_style %||% setting_of("html_style")[["value"]]
} # /R8::determine_html_style


# %% with_print_state ----
#' Runs `expr` with the output type of a running print()
#'
#' @param determined Character: The output type and color depth.
#' @param theme An `r8_theme` object or `NULL`.
#' @param expr The code to run.
#'
#' @return The value of `expr`.
#'
#' @keywords internal
#' @noRd
with_print_state <- function(determined, theme, expr) {
  old <- as.list(.r8_print)
  on.exit({
    rm(list = ls(.r8_print, all.names = TRUE), envir = .r8_print)
    list2env(old, envir = .r8_print)
  })
  .r8_print[["output_type"]] <- determined[[1L]]
  .r8_print[["depth"]] <- determined[[2L]]
  .r8_print[["theme"]] <- theme
  expr
} # /R8::with_print_state


# %% format.r8_text ----
#' Text output of R8 values and text
#'
#' `format()` encodes text as plain text unless its caller names another
#' output type, so that files, snapshots, and `paste()` receive no markup.
#' `print()` writes the output type of the setting `output_type`
#' ([r8setting()]), and each argument that is `NULL` takes its setting. The
#' text of an R8 value is its type's `Display` impl's, or its default layout:
#' a table's grid, and the structure of [r8inspect()] for another value; a
#' `Print` impl replaces the output of `print()`, and a `Debug` impl the
#' output of `str()`. The default `str()` shows the structure of
#' [r8inspect()], and adds to the size of a Rust-stored value the fields read into R that are not views of its
#' state, which together make `r8size(x)`: `<pkgr::Signal> 7.63 MiB + 112 B
#' read`.
#'
#' @param x,object An R8 value or an `r8_text` object.
#' @param output_type Character \{"plain", "ansi", "html", "markdown"\}: The
#'   output type; `NULL` takes the setting `output_type`, which `print()` reads
#'   by default.
#' @param theme Optional `r8_theme` object: The theme; `NULL` takes the setting
#'   `theme`.
#' @param inline Logical: markdown writes one line.
#' @param html_style Character or `NULL`: `"inline"`, which styles each span
#'   through its own `style` attribute and gives the `pre` element the line
#'   height of its font, which box-drawing characters fill, or `"classes"`,
#'   which marks spans by class only, for the stylesheet of `r8css()`, where
#'   the theme then applies. `NULL` takes the setting `html_style`, which
#'   `print()`, knitr, and Jupyter read. Only for the output type `"html"`.
#' @param table_style Optional character \{"box", "grid"\}: The style of a
#'   table, `"box"`, a box of light lines around the grid, or `"grid"`, the grid
#'   without lines; `NULL` takes the setting `table_style`. An output that shows
#'   no UTF-8, such as LaTeX of a knitr document, prints the grid.
#' @param ... Passed to a `Display` impl by `format()`, and to a `Print`
#'   impl by `print()`.
#'
#' @return `format()`: Character, one element per line. `print()`: `x`,
#'   invisibly. `str()`: `NULL`, invisibly. `summary()`: An `r8_text` object,
#'   the default layout of the value with every field, also where the type has a
#'   `Display` impl; a sensitive field shows `<sensitive>`.
#'
#' @name r8_value_text
#' @export
#'
#' @examples
#' GBM <- new_struct("GBM", fields = list(n_trees = type_integer()))
#' x <- GBM(n_trees = 500L)
#' format(x)
#' format(x, output_type = "html")
#' print(x, output_type = "plain")
#' str(x)
#' summary(x)
format.r8_text <- function(
  x,
  output_type = "plain",
  theme = NULL,
  inline = FALSE,
  html_style = NULL,
  ...
) {
  out <- encode_text(
    x,
    output_type,
    theme,
    inline = inline,
    html_style = html_style
  )
  if (length(x) == 0L) character() else strsplit(out, "\n", fixed = TRUE)[[1L]]
} # /R8::format.r8_text


# %% print.r8_text ----
#' @rdname r8_value_text
#' @export
print.r8_text <- function(x, output_type = NULL, theme = NULL, ...) {
  determined <- determine_output(output_type)
  if (length(x) > 0L) {
    cat(
      encode_text(x, determined[[1L]], theme, determined[[2L]]),
      "\n",
      sep = ""
    )
  }
  invisible(x)
} # /R8::print.r8_text


# %% format.r8_value ----
#' @rdname r8_value_text
#' @export
format.r8_value <- function(
  x,
  output_type = "plain",
  theme = NULL,
  inline = FALSE,
  html_style = NULL,
  ...
) {
  format(
    value_text(x),
    output_type = output_type,
    theme = theme,
    inline = inline,
    html_style = html_style
  )
} # /R8::format.r8_value


# %% print.r8_value ----
#' @rdname r8_value_text
#' @export
print.r8_value <- function(
  x,
  output_type = NULL,
  theme = NULL,
  table_style = NULL,
  ...
) {
  print(
    value_text(x, table_style = table_style),
    output_type = output_type,
    theme = theme
  )
  invisible(x)
} # /R8::print.r8_value


# %% summary.r8_value ----
#' @rdname r8_value_text
#' @export
summary.r8_value <- function(object, ...) {
  if (!is_value(object) || !is.null(r8_value_other(object))) {
    return(value_text(object))
  }
  layout_value(object)
} # /R8::summary.r8_value


# %% str.r8_value ----
#' @rdname r8_value_text
#' @export
str.r8_value <- function(object, ...) {
  if (!is_value(object)) {
    print(value_text(object))
    return(invisible(NULL))
  }
  parts <- r8_rust_stored_parts(object)
  summary <- NULL
  if (!is.null(parts)) {
    # The fields read, counted before the layout, which reads a duplicate.
    read <- sum(vapply(
      parts[["fields"]],
      function(f) as.numeric(utils::object.size(f)),
      numeric(1)
    ))
    summary <- r8_format_size(parts[["state"]])
    if (read > 0) {
      summary <- paste0(summary, " + ", r8_format_size(read), " read")
    }
  }
  print(layout_value(object, summary = summary, inspect = TRUE))
  invisible(NULL)
} # /R8::str.r8_value


# %% display_method ----
#' The S3 format method of a `Display` impl
#'
#' Encodes the impl's text as `format.r8_value()` does.
#'
#' @param f Function: The impl's `format` method.
#'
#' @return Function.
#'
#' @keywords internal
#' @noRd
display_method <- function(f) {
  force(f)
  function(
    x,
    output_type = "plain",
    theme = NULL,
    inline = FALSE,
    html_style = NULL,
    ...
  ) {
    other <- r8_value_other(x)
    format(
      if (is.null(other)) {
        as_r8_text(f(x, ...))
      } else {
        value_text(x, other = other)
      },
      output_type = output_type,
      theme = theme,
      inline = inline,
      html_style = html_style
    )
  }
} # /R8::display_method


# %% print_method ----
#' The S3 print method of a `Print` impl
#'
#' Determines the output type, which the setting `output_type` gives while the
#' impl runs (`r8setting()`), calls the impl, writes the `r8_text` object it returns in that
#' type, and returns the value invisibly. An impl that writes with `cat()`
#' and returns anything else writes once.
#'
#' @param f Function: The impl's `print` method.
#'
#' @return Function.
#'
#' @keywords internal
#' @noRd
print_method <- function(f) {
  force(f)
  function(x, output_type = NULL, theme = NULL, ...) {
    other <- r8_value_other(x)
    if (!is.null(other)) {
      print(
        value_text(x, other = other),
        output_type = output_type,
        theme = theme
      )
      return(invisible(x))
    }
    determined <- determine_output(output_type)
    with_print_state(determined, theme, {
      out <- f(x, ...)
      if (inherits(out, "r8_text")) {
        print(out)
      }
    })
    invisible(x)
  }
} # /R8::print_method
