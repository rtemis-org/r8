# dots.R
# ::R8::
# 2026- EDG rtemis.org

# %% .refuse_dots ----
#' Refuse the entries of an empty `...`
#'
#' Each function of R8 with optional parameters takes an empty `...`
#' after its required parameters, which marks the end of its positional
#' parameters: every parameter after it takes its argument by its full name
#' alone. The function's first statement, `if (...length() > 0L)
#' .refuse_dots(...)`, calls this before it evaluates any argument, and a
#' generic whose [params()] declare `"*"` calls it in the same place. The
#' refusal names the calling function by its qualified name and passes to the
#' core the parameters before `...` and after it, those after it that the call
#' gives, and the name and the text of each entry, unevaluated; the core words
#' the fix of each entry. An entry without a name that is the name of a struct
#' type is an argument of `of`, where the function has it. Where the function
#' takes `aggregates` by position, an entry that calls [calc()] is refused with
#' the list to move it into (`calc_after_aggregates`).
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
  # A name alone is read, which runs no call of the user.
  i <- match("", tags)
  if (
    "of" %in%
      keyword &&
      !is.na(i) &&
      is.symbol(entries[[i]]) &&
      tryCatch(inherits(...elt(i), "r8_struct_type"), error = function(e) FALSE)
  ) {
    keyword <- union("of", keyword)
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
