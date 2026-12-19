# dots.R
# ::R8::
# 2026- EDG rtemis.org

# %% .refuse_dots ----
#' Refuse the entries of an empty `...`
#'
#' Each function of R8 and R8.io with optional parameters takes an empty `...`
#' after its required parameters, which marks the end of its positional
#' parameters: every parameter after it takes its argument by its full name
#' alone. The function's first statement, `if (...length() > 0L)
#' .refuse_dots(...)`, calls this before it evaluates any argument, and a
#' generic whose [params()] declare `"*"` calls it in the same place. The
#' refusal names the calling function by its qualified name and passes to the
#' core the parameters before `...` and after it, those after it that the call
#' gives, and the name and the text of each entry, unevaluated; the core words
#' the fix of each entry. Where the function takes `aggregates` by position, an
#' entry that calls [calc()] is refused with the list to move it into
#' (`calc_after_aggregates`).
#'
#' spec: R8/class-system#keyword-only-parameters
#'
#' @param ... The entries of the calling function's `...`, unevaluated.
#'
#' @return Does not return; raises an error of class `r8_argument_error` and
#'   the code `call_arguments_unmatched`, or of class `r8_declaration_error`
#'   and the code `calc_after_aggregates`.
#'
#' @examples
#' f <- function(x, ..., n = 1L) {
#'   if (...length() > 0L) .refuse_dots(...)
#'   x + n
#' }
#' try(f(1, 2))
#'
#' @keywords internal
#' @export
.refuse_dots <- function(...) {
  fn <- sys.function(-1L)
  fmls <- names(formals(fn))
  at <- match("...", fmls)
  keyword <- fmls[-seq_len(at)]
  entries <- as.list(substitute(list(...)))[-1L]
  tags <- names(entries) %||% character(length(entries))
  if ("aggregates" %in% fmls[seq_len(at - 1L)]) {
    for (i in seq_along(entries)) {
      e <- entries[[i]]
      if (is.call(e) && is_rule_fn(e[[1L]], "calc")) {
        r8_fail("calc_after_aggregates", name = tags[[i]])
      }
    }
  }
  r8_fail(
    "call_arguments_unmatched",
    typed = frame_function(fn) %||% deparse_one_line(sys.call(-1L)[[1L]]),
    parameters = fmls[seq_len(at - 1L)],
    keyword = keyword,
    given = intersect(names(sys.call(-1L)), keyword),
    names = tags,
    texts = vapply(entries, deparse_one_line, ""),
    received = NULL
  )
} # /R8::.refuse_dots


# %% r8arguments ----
#' The arguments of R8's functions
#'
#' Each function of R8 and R8.io with optional parameters takes an empty `...`
#' after its required parameters, which marks the end of its positional
#' parameters, as Python's bare `*` does: `r8set(x, values, ..., by = NULL,
#' n_threads = NULL, reorder_levels = FALSE, round_to_microsecond = FALSE,
#' verbosity = 1L)`.
#'
#' - A parameter before `...` takes its argument by position or by name, and R
#'   matches a prefix of its name: `r8set(r, val = v)` gives `values`.
#' - A parameter after `...` takes its argument by its full name alone:
#'   `r8set(r, v, by = "ward", n_threads = 2L)`.
#' - An argument that matches no parameter is refused before the function
#'   evaluates any argument, with the code `call_arguments_unmatched` and the
#'   parameter to use: the full name of the one parameter whose name a prefix
#'   begins (`n = 2L` gives `n_threads = 2L`), the parameters that an ambiguous
#'   prefix begins, the parameter whose name is nearest, or, for an argument
#'   without a name, the parameter after the positional ones that it takes
#'   (`r8set(r, v, "ward")` gives `by = "ward"`).
#'
#' A generic whose [params()] declare `"*"` takes its arguments by the same
#' rule; R8's generics [r8select()], [r8drop()], and [r8map()] are such
#' generics. In [each()], [calcs()], [Raven()], [params()], [r8theme()],
#' [r8text()], [r8method()], [r8call_to_json()], and
#' `implement(generic, Type) <- fn`, `...` holds the entries of the call, and
#' the parameters after it take their arguments by their full names.
#'
#' @examples
#' r <- Raven(ward = c("ICU", "ICU", "Cardiology"), sbp = c(142, 150, 128))
#' r8summarize(r, calcs(n = n()), by = "ward")
#' try(r8summarize(r, calcs(n = n()), "ward"))
#' try(type_double(0, 1))
#' type_double(min = 0, max = 1)
#'
#' @name r8arguments
NULL
