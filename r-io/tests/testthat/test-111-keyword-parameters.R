# test-111-keyword-parameters.R
# ::R8.io::
# 2026- EDG rtemis.org

# Keyword-only parameters: each function of R8.io with optional parameters
# takes an empty `...` after its required ones, and an argument that matches no
# parameter is refused before the function evaluates any argument, with the
# parameter to use.
# spec: R8/class-system#keyword-only-parameters

test_that("every export of R8.io takes its optional parameters after an empty `...`", {
  for (n in getNamespaceExports("R8.io")) {
    f <- getExportedValue("R8.io", n)
    if (!is.function(f)) {
      next
    }
    fm <- formals(f)
    nm <- names(fm)
    optional <- vapply(
      fm,
      function(v) !(is.symbol(v) && !nzchar(as.character(v))),
      NA
    )
    optional[nm == "..."] <- FALSE
    at <- match("...", nm)
    before <- if (is.na(at)) seq_along(nm) else seq_len(at - 1L)
    after <- setdiff(seq_along(nm), c(before, at))
    expect_false(any(optional[before]), info = n)
    expect_true(all(optional[after]), info = n)
  }
})

test_that("each export of R8.io refuses an extra argument, a prefix, and an unknown name before it evaluates any argument", {
  checked <- 0L
  for (n in getNamespaceExports("R8.io")) {
    f <- getExportedValue("R8.io", n)
    if (!is.function(f)) {
      next
    }
    nm <- names(formals(f))
    at <- match("...", nm)
    if (is.na(at)) {
      next
    }
    positional <- nm[seq_len(at - 1L)]
    keyword <- nm[-seq_len(at)]
    # Each positional argument would stop the call if it were evaluated.
    given <- rep(list(quote(stop("evaluated"))), length(positional))
    unmatched <- function(extra) {
      cl <- as.call(c(list(as.name(n)), given, extra))
      e <- tryCatch(eval(cl), error = identity)
      expect_true(
        inherits(e, "r8_error_call_arguments_unmatched"),
        info = paste(n, conditionMessage(e))
      )
      conditionMessage(e)
    }
    m <- unmatched(list(1L))
    expect_match(m, paste0("write ", keyword[[1L]], " = 1L"), fixed = TRUE)
    m <- unmatched(list(not_a_parameter = 1L))
    expect_match(m, "`not_a_parameter` is not a parameter of", fixed = TRUE)
    for (k in keyword[nchar(keyword) > 1L]) {
      p <- substr(k, 1L, nchar(k) - 1L)
      if (!p %in% nm && !any(startsWith(positional, p))) {
        m <- unmatched(stats::setNames(list(1L), p))
        if (sum(startsWith(keyword, p)) == 1L) {
          expect_match(m, paste0("write ", k, " = 1L"), fixed = TRUE, info = n)
        }
        break
      }
    }
    if ("verbosity" %in% keyword) {
      m <- unmatched(list(verb = 0L))
      expect_match(m, "write verbosity = 0L", fixed = TRUE, info = n)
    }
    checked <- checked + 1L
  }
  expect_identical(checked, 6L)
})

test_that("a type given by position to r8read_table() is refused with its name", {
  e <- expect_error(
    r8read_table("labs.csv", R8::Raven),
    class = "r8_error_call_arguments_unmatched"
  )
  expect_match(
    conditionMessage(e),
    "write type = R8::Raven: the parameters after `file` take their arguments by name",
    fixed = TRUE
  )
})
