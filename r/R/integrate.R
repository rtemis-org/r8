# integrate.R
# ::R8::
# 2026- EDG rtemis.org

# Text output in documents, notebooks, and tibbles: methods for generics of
# knitr, repr, and pillar, registered when those packages load.
# spec: R8/class-system#text-output

# %% shown_text ----
#' The text a value shows in a document or a notebook
#'
#' An `r8_text` object is its own text. An R8 value shows the text its
#' `Print` impl returns, with the setting `output_type` giving `output_type`
#' while the impl runs, or, from an impl that writes with `cat()`, the lines
#' it writes; a value without a `Print` impl shows its `Display` text or its
#' default layout.
#'
#' @param x An R8 value or an `r8_text` object.
#' @param output_type Character: The output type of the target.
#'
#' @return An `r8_text` object.
#'
#' @keywords internal
#' @noRd
shown_text <- function(x, output_type) {
  if (inherits(x, "r8_text")) {
    return(x)
  }
  f <- .r8_impls[[paste("R8::Print", "print", value_type(x), sep = "|")]]
  if (is.null(f) || !is.null(r8_value_other(x))) {
    return(value_text(x))
  }
  out <- NULL
  written <- utils::capture.output(
    out <- with_print_state(c(output_type, "24bit"), NULL, f(x))
  )
  if (inherits(out, "r8_text")) out else as_r8_text(written)
} # /R8::shown_text


# %% html_target ----
#' Whether knitr writes an HTML document
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
html_target <- function() {
  knitr::is_html_output(
    excludes = c(
      "markdown",
      "markdown_strict",
      "gfm",
      "commonmark",
      "epub",
      "epub3"
    )
  )
} # /R8::html_target


# %% knit_text ----
#' The knitr output of an R8 value or text
#'
#' Inline code receives a value's one-line text, `format_line()`, as one
#' markdown code span, and an `r8_text` object its one-line markdown
#' encoding; an HTML target, the html encoding in a raw HTML block; every
#' other target, plain text through `knitr::normal_print()`.
#'
#' @param x An R8 value or an `r8_text` object.
#' @param inline Logical: The value is the result of inline code.
#'
#' @return The output of `knitr::asis_output()` or `knitr::normal_print()`.
#'
#' @keywords internal
#' @noRd
knit_text <- function(x, inline) {
  if (isTRUE(inline)) {
    return(knitr::asis_output(
      if (inherits(x, "r8_text")) {
        format(x, output_type = "markdown", inline = TRUE)
      } else {
        r8_markdown_code_span(format_line(x))
      }
    ))
  }
  if (html_target()) {
    html <- paste(
      format(shown_text(x, "html"), output_type = "html"),
      collapse = "\n"
    )
    return(knitr::asis_output(paste0("\n```{=html}\n", html, "\n```\n")))
  }
  knitr::normal_print(x)
} # /R8::knit_text


# %% knit_print.r8_value ----
#' Text output in documents, notebooks, and tibbles
#'
#' R8 registers methods for knitr, repr, and pillar when those packages
#' load. In R Markdown and Quarto, an HTML document receives a value's HTML
#' encoding, inline code its one-line text ([format_line()]) as a code span,
#' and every other document plain text. In Jupyter, `repr_html()` gives the
#' HTML encoding and `repr_text()` plain text. A value with a `Print` impl
#' shows the text the impl returns, except in inline code. A tibble column of
#' R8 values shows each value's one-line text inside pillar's angle brackets,
#' `<demo::Fit model = "GBM", auc = 0.81>`, and, where the column is narrow,
#' its type and the number of its fields, `<demo::Fit 2 fields>`.
#'
#' @param x,obj An R8 value or an `r8_text` object.
#' @param options List: knitr's chunk options.
#' @param inline Logical: The value is the result of inline code.
#' @param ... Not used.
#'
#' @return `knit_print()`: knitr output. `repr_html()` and `repr_text()`:
#'   Character, one string. `obj_sum()`: Character, one string, with its
#'   narrow form in the attribute `short`.
#'
#' @name r8_documents
#' @keywords internal
#' @exportS3Method knitr::knit_print
knit_print.r8_value <- function(x, options = list(), inline = FALSE, ...) {
  knit_text(x, inline)
} # /R8::knit_print.r8_value


# %% knit_print.r8_text ----
#' @rdname r8_documents
#' @exportS3Method knitr::knit_print
knit_print.r8_text <- function(x, options = list(), inline = FALSE, ...) {
  knit_text(x, inline)
} # /R8::knit_print.r8_text


# %% repr_html.r8_value ----
#' @rdname r8_documents
#' @exportS3Method repr::repr_html
repr_html.r8_value <- function(obj, ...) {
  paste(format(shown_text(obj, "html"), output_type = "html"), collapse = "\n")
} # /R8::repr_html.r8_value


# %% repr_html.r8_text ----
#' @rdname r8_documents
#' @exportS3Method repr::repr_html
repr_html.r8_text <- function(obj, ...) {
  paste(format(obj, output_type = "html"), collapse = "\n")
} # /R8::repr_html.r8_text


# %% repr_text.r8_value ----
#' @rdname r8_documents
#' @exportS3Method repr::repr_text
repr_text.r8_value <- function(obj, ...) {
  paste(format(shown_text(obj, "plain")), collapse = "\n")
} # /R8::repr_text.r8_value


# %% repr_text.r8_text ----
#' @rdname r8_documents
#' @exportS3Method repr::repr_text
repr_text.r8_text <- function(obj, ...) {
  paste(format(obj), collapse = "\n")
} # /R8::repr_text.r8_text


# %% obj_sum.r8_value ----
#' @rdname r8_documents
#' @exportS3Method pillar::obj_sum
obj_sum.r8_value <- function(x) {
  # pillar writes the summary inside angle brackets, so the core's line
  # writes its header without them; the impl of `format_line` of the
  # value's type, where one exists, gives the line as it returns it.
  key <- paste("R8::Display", "format_line", value_type(x), sep = "|")
  line <- if (is.null(.r8_impls[[key]]) || !is.null(r8_value_other(x))) {
    core_line(x, getOption("width", 80L), header_brackets = FALSE)
  } else {
    format_line(x)
  }
  structure(line, short = core_line(x, 0L, header_brackets = FALSE))
} # /R8::obj_sum.r8_value
