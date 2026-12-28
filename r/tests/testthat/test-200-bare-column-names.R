# test-200-bare-column-names.R
# ::R8::
# 2026- EDG rtemis.org

# The refusal of an argument that names columns of a table and is given as code
# that reads them: a bare name, the values of a column, a sign, or `desc()`. The
# core decides the columns, the words, and the call that names them
# (`rtemis_r8::diagnostic::unquoted`). These tests hold what R adds: which
# errors of R are of a column's name, how the argument's expression is read on
# every version of R, and which functions refuse so.

labs <- function() {
  Raven(
    id = 1:3,
    arm = c("a", "b", "a"),
    crp = c(1.5, 2, 3),
    time = c(1, 2, 3)
  )
}

# The headline and the first suggestion, its call with its words, of the refusal of `expr`.
refused <- function(expr) {
  e <- expect_error(expr, class = "r8_error_column_name_unquoted")
  expect_s3_class(e, "r8_argument_error")
  d <- r8diagnostic(e)
  s <- d$suggestions[[1L]]
  c(d$headline, paste(c(if (!is.na(s$call)) s$call, s$gloss), collapse = " "))
}

suggested <- function(expr) refused(expr)[[2L]]

test_that("a bare name of a column gives the string", {
  x <- labs()
  expect_identical(
    refused(r8sort(x, crp)),
    c(
      "`by` must be a character vector, not the bare name `crp`.",
      'write by = "crp"'
    )
  )
  expect_identical(
    refused(r8sort(x, c(arm, crp))),
    c(
      "`by` must be a character vector, not the bare names `arm` and `crp`.",
      'write by = c("arm", "crp")'
    )
  )
  # A column whose name is also a function of R.
  expect_identical(suggested(r8sort(x, time)), 'write by = "time"')
  expect_identical(
    suggested(r8sort(x, c(time, crp))),
    'write by = c("time", "crp")'
  )
  expect_identical(
    refused(r8set_levels(x, time, "a")),
    c(
      "`column` must be a string, not the bare name `time`.",
      'write column = "time"'
    )
  )
  e <- expect_error(r8sort(x, crp), class = "r8_error")
  expect_identical(deparse(conditionCall(e)), "r8sort(x, crp)")
})

test_that("each function that names columns refuses a bare name", {
  x <- labs()
  by <- 'write by = "arm"'
  first <- 'write columns = "time"'
  expect_identical(suggested(r8select(x, crp)), 'write columns = "crp"')
  expect_identical(suggested(r8select(x, time)), first)
  expect_identical(suggested(r8drop(x, time)), first)
  expect_identical(suggested(r8unpivot(x, time)), first)
  expect_identical(suggested(r8pairwise_cor(x, time)), first)
  expect_identical(suggested(r8summarize(x, list(n = calc(n())), by = arm)), by)
  expect_identical(suggested(r8deduplicate(x, by = arm)), by)
  expect_identical(suggested(r8map(x, calc(n()), by = arm)), by)
  expect_identical(suggested(r8join(x, x, by = arm)), by)
  expect_identical(suggested(r8rename(x, crp, "z")), 'write from = "crp"')
  expect_identical(
    suggested(r8pivot(x, names_from = arm, values_from = "crp")),
    'write names_from = "arm"'
  )
  expect_identical(
    suggested(r8dry_run(r8select(x, crp))),
    'write columns = "crp"'
  )
})

test_that("the call of a dry run and of an explanation refuses as the call itself", {
  x <- labs()
  # `time` is also a function of R, whose value the parameter refuses.
  expect_identical(
    refused(r8dry_run(r8select(x, time))),
    refused(r8select(x, time))
  )
  expect_identical(
    refused(r8dry_run(r8unpivot(x, time))),
    refused(r8unpivot(x, time))
  )
  expect_identical(
    refused(r8dry_run(r8rename(x, time, "z"))),
    refused(r8rename(x, time, "z"))
  )
  each_median <- calc(median(each()))
  expect_identical(
    refused(r8explain(r8map(x, each_median, by = time))),
    refused(r8map(x, each_median, by = time))
  )
  expect_identical(
    refused(r8explain(r8join(x, x, by = c(time, crp)))),
    refused(r8join(x, x, by = c(time, crp)))
  )
  dry <- function(t) r8dry_run(r8drop(t, time))
  expect_identical(refused(dry(x)), refused(r8drop(x, time)))
})

test_that("the values of a column give its name, and no positions", {
  x <- labs()
  expect_identical(
    refused(r8sort(x, x$id)),
    c(
      "`by` must be a character vector, not the values of the column, `x$id`.",
      'write by = "id"'
    )
  )
  expect_identical(suggested(r8select(x, x[["id"]])), 'write columns = "id"')
  expect_identical(suggested(r8unpivot(x, x$crp)), 'write columns = "crp"')
  # Positions keep the names at them.
  e <- expect_error(r8sort(x, 2), class = "r8_error_value_problems_argument")
  expect_match(conditionMessage(e), 'by = "arm"', fixed = TRUE)
})

test_that("a sign and desc() give the call that does what they ask", {
  x <- labs()
  sorted <- 'write by = "crp", descending = "crp"'
  expect_identical(suggested(r8sort(x, -crp)), sorted)
  expect_identical(suggested(r8sort(x, -x$crp)), sorted)
  # No package here defines `desc()`, which R reports before the column.
  expect_identical(suggested(r8sort(x, desc(crp))), sorted)
  desc <- function(x) -x
  expect_identical(suggested(r8sort(x, desc(crp))), sorted)
  expect_identical(
    suggested(r8sort(x, -time)),
    sub("crp", "time", sub("crp", "time", sorted))
  )
  expect_identical(
    suggested(r8sort(x, c(arm, -crp))),
    'write by = c("arm", "crp"), descending = "crp"'
  )
  expect_identical(
    suggested(r8select(x, -crp)),
    'r8drop(x, "crp") keeps the other columns'
  )
  expect_identical(
    suggested(r8select(x, -c(id, crp))),
    'r8drop(x, c("id", "crp")) keeps the other columns'
  )
  expect_identical(
    suggested(r8drop(x, -crp)),
    'r8select(x, "crp") keeps this column alone'
  )
})

test_that("a name bound to strings, and an error of another source, are R's", {
  x <- labs()
  crp <- "arm"
  expect_identical(r8sort(x, val(crp)), r8sort(x, "arm"))
  not_r8 <- function(expr) {
    e <- tryCatch(expr, error = identity)
    expect_s3_class(e, "error")
    expect_false(inherits(e, "r8_error"))
    conditionMessage(e)
  }
  expect_identical(not_r8(r8sort(x, c(stop("mine"), arm))), "mine")
  expect_match(not_r8(r8sort(x, nothing_here)), "nothing_here")
  # A parameter of a function of the user's, named as a column.
  sorted <- function(x, arm) r8sort(x, arm)
  expect_identical(not_r8(sorted(x, stop("mine"))), "mine")
  expect_identical(suppressMessages(sorted(x, "crp")), r8sort(x, "crp"))
  expect_match(not_r8(sorted(x, nothing_here)), "nothing_here")
  # A name beside another part names its string alone.
  k <- "id"
  expect_identical(
    refused(r8sort(x, c(k, arm))),
    c(
      "`by` must be a character vector, not an expression with the bare name `arm`.",
      'write "arm" in place of the bare name'
    )
  )
  # A list has no columns.
  expect_match(not_r8(r8map(list(arm = 1), identity, by = arm)), "arm")
})

# The call that the refusal of `expr` names, as text. No refusal names a function
# of R8 that a user does not call.
refused_call <- function(expr) {
  e <- expect_error(expr, class = "r8_error_column_name_unquoted")
  head <- conditionCall(e)[[1L]]
  if (is.symbol(head)) {
    head <- as.character(head)
    expect_true(
      head %in%
        getNamespaceExports("R8") ||
        !exists(head, asNamespace("R8"), inherits = FALSE),
      label = paste0("`", head, "()` is a function that a user calls")
    )
  }
  paste(deparse(conditionCall(e)), collapse = " ")
}

test_that("the refusal names the user's call, however R signals its error", {
  x <- labs()
  # R signals the error of a missing object, of an operator, and of a function
  # through frames of its own, which differ between the versions of R.
  expect_identical(refused_call(r8sort(x, crp)), "r8sort(x, crp)")
  expect_identical(refused_call(r8sort(x, time)), "r8sort(x, time)")
  expect_identical(refused_call(r8sort(x, -time)), "r8sort(x, -time)")
  expect_identical(refused_call(r8sort(x, -crp)), "r8sort(x, -crp)")
  expect_identical(refused_call(r8sort(x, desc(crp))), "r8sort(x, desc(crp))")
  desc <- function(x) -x
  expect_identical(
    refused_call(r8sort(x, desc(time))),
    "r8sort(x, desc(time))"
  )
  expect_identical(
    refused_call(r8rename(x, crp, "z")),
    'r8rename(x, crp, "z")'
  )
  expect_identical(
    refused_call(r8set_levels(x, time, "a")),
    'r8set_levels(x, time, "a")'
  )
  # Brackets, whose method R calls.
  expect_identical(refused_call(x[crp > 2, ]), "x[crp > 2, ]")
  expect_identical(refused_call(x[-crp, ]), "x[-crp, ]")
  expect_identical(refused_call(x[, crp]), "x[, crp]")
  expect_identical(refused_call(x[crp]), "x[crp]")
  # The call that R makes of an assignment is not as written, and is left out.
  expect_identical(refused_call(x[crp > 2, "crp"] <- 2), "NULL")
  # A function of the user's, a function of R, and another call of R8.
  sorted <- function(x) r8sort(x, crp)
  expect_identical(refused_call(sorted(x)), "r8sort(x, crp)")
  expect_identical(
    refused_call(lapply(list(x), function(t) r8sort(t, -time))),
    "r8sort(t, -time)"
  )
  expect_identical(
    refused_call(r8select(r8sort(x, crp), "id")),
    "r8sort(x, crp)"
  )
  expect_match(
    refused_call(do.call("r8sort", list(quote(x), quote(crp)))),
    "^r8sort\\(x, crp\\)$"
  )
  # `do.call()` of the function itself puts the function at the call's head.
  e <- expect_error(
    do.call(r8sort, list(quote(x), quote(-time))),
    class = "r8_error_column_name_unquoted"
  )
  expect_identical(as.list(conditionCall(e))[-1L], list(quote(x), quote(-time)))
})

test_that("an error that the argument raises keeps R's call", {
  x <- labs()
  e <- expect_error(r8sort(x, stop("no")))
  expect_false(inherits(e, "r8_error"))
  expect_identical(conditionMessage(e), "no")
  plain <- expect_error(identity(stop("no")))
  expect_identical(class(e), class(plain))
  failing <- function() stop("no")
  e <- expect_error(r8sort(x, c(failing(), arm)))
  expect_identical(conditionCall(e), quote(failing()))
})

# The headline of each message of `expr`, a call that succeeds.
noted <- function(expr) {
  found <- character()
  withCallingHandlers(
    expr,
    r8_info_column_name_from_variable = function(m) {
      found <<- c(found, sub(" \\[.*", "", conditionMessage(m)))
      invokeRestart("muffleMessage")
    }
  )
  found
}

test_that("a variable with the name of a column gives a message", {
  x <- labs()
  crp <- "arm"
  expect_identical(
    noted(r8sort(x, crp)),
    "`by = crp` takes the column `arm`, the value of the variable `crp`, not the column `crp`."
  )
  expect_identical(
    suppressMessages(r8sort(x, crp)),
    r8sort(x, "arm")
  )
  m <- expect_message(
    r8sort(x, crp),
    class = "r8_info_column_name_from_variable"
  )
  expect_match(
    conditionMessage(m),
    'write by = "crp" for the column `crp`',
    fixed = TRUE
  )
  expect_match(conditionMessage(m), "write by = val(crp)", fixed = TRUE)
  expect_identical(m[["function_name"]], "R8::sort")
  # One message for each argument, and one for a function that calls `by` on.
  time <- c("id", "arm")
  expect_identical(
    noted(r8sort(x, time, descending = crp)),
    c(
      "`by = time` takes the columns `id` and `arm`, the values of the variable `time`, not the column `time`.",
      "`descending = crp` takes the column `arm`, the value of the variable `crp`, not the column `crp`."
    )
  )
  for (n in list(
    noted(r8select(x, crp)),
    noted(r8drop(x, crp)),
    noted(r8summarize(x, list(n = calc(n())), by = crp)),
    noted(r8map(x, calc(median(each())), by = crp)),
    noted(r8join(x, x, by = time, suffix_y = "_y")),
    noted(r8rename(x, crp, "z")),
    noted(r8dry_run(r8select(x, crp)))
  )) {
    expect_length(n, 1L)
  }
  # A function of the user's, whose parameter has the name of a column.
  sorted <- function(x, arm) r8sort(x, arm)
  expect_length(noted(sorted(x, "crp")), 1L)
})

test_that("a stated variable, a string, and another value give no message", {
  x <- labs()
  crp <- "arm"
  keys <- "arm"
  id <- c("id", "crp")
  expect_identical(noted(r8sort(x, val(crp))), character())
  expect_identical(noted(r8sort(x, "crp")), character())
  expect_identical(noted(r8sort(x, keys)), character())
  expect_identical(noted(r8sort(x, c("id", crp))), character())
  expect_identical(noted(r8sort(x, crp, verbosity = 0)), character())
  expect_identical(noted(x[, crp]), character())
  # The value holds the name itself, as in a loop over names of columns.
  expect_identical(noted(r8select(x, id)), character())
  # The functions of R8 pass their own argument `by` on, here also a column.
  y <- Raven(by = c("a", "b", "a"), v = c(1, 2, 3))
  expect_identical(
    noted(r8map(y, calc(median(each())), by = "by")),
    character()
  )
  y <- Raven(by = c(1, 2, 3), g = c("a", "b", "a"))
  expect_identical(noted(r8map(y, calc(median(each())), by = "g")), character())
  # A value with a string that is no column is refused.
  arm <- "agee"
  expect_identical(
    noted(expect_error(r8sort(x, arm), class = "r8_error")),
    character()
  )
})

test_that("the refusal is read in the language of the session", {
  skip_if_not(capabilities("NLS"), "R has no translations")
  old <- Sys.getenv("LANGUAGE", NA)
  on.exit(
    if (is.na(old)) Sys.unsetenv("LANGUAGE") else Sys.setenv(LANGUAGE = old)
  )
  Sys.setenv(LANGUAGE = "de")
  expect_identical(suggested(r8sort(labs(), crp)), 'write by = "crp"')
  expect_identical(
    suggested(r8sort(labs(), desc(crp))),
    'write by = "crp", descending = "crp"'
  )
})
