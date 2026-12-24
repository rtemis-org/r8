# test-156-records.R
# ::R8::
# 2026- EDG rtemis.org

# Messages as records: the condition's classes and fields, the text of a
# headline and its labeled lines, and the call of each suggestion, which R's
# parser reads.

test_that("a value where a type object is taken is a record of its kind", {
  P <- declare_in(
    "rec1",
    new_struct("Point", fields = list(x = type_double(), y = type_double()))
  )
  p <- P(x = 1, y = 2)
  e <- expect_error(r8upcast(p, p), class = "r8_error_not_struct_type")
  expect_identical(
    class(e),
    c(
      "r8_error_not_struct_type",
      "r8_type_error",
      "r8_argument_error",
      "r8_error",
      "error",
      "condition"
    )
  )
  expect_identical(
    conditionMessage(e),
    paste0(
      "`type` must be a struct type, not a value of `rec1::Point`. [not_struct_type]\n",
      "    Expected: an R8 struct type object\n",
      "    Received: <rec1::Point> x = 1, y = 2\n",
      "  Suggestion: r8schema(p) gives the type of a value"
    )
  )
  expect_identical(e[["code"]], "not_struct_type")
  expect_identical(
    e[["headline"]],
    "`type` must be a struct type, not a value of `rec1::Point`."
  )
  expect_identical(e[["expected"]], "an R8 struct type object")
  expect_identical(
    e[["received"]],
    list(
      kind = "value",
      class = "rec1::Point",
      text = "<rec1::Point> x = 1, y = 2"
    )
  )
  expect_identical(
    e[["suggestions"]][[1L]][["text"]],
    "r8schema(p) gives the type of a value"
  )
  expect_identical(e[["suggestions"]][[1L]][["call"]], "r8schema(p)")
  expect_null(e[["problems"]])
})

test_that("every argument of the wrong kind of object is an argument error, after the class of its kind", {
  P <- declare_in(
    "rec1b",
    new_struct("Point", fields = list(x = type_double(), y = type_double()))
  )
  r <- Raven(a = c(2, 1))
  # Each refusal, by its code, with the classes between its own and `r8_error`.
  cases <- list(
    list(
      quote(r8upcast(1, P)),
      "not_struct_value",
      c("r8_type_error", "r8_argument_error")
    ),
    list(
      quote(r8clean_names(1)),
      "not_r8_table",
      c("r8_type_error", "r8_argument_error")
    ),
    list(
      quote(r8check(1, rules = list(rule(a > 0)))),
      "not_tabular",
      c("r8_argument_error", "r8_value_error")
    ),
    list(
      quote(r8equal(1, 2)),
      "not_value",
      c("r8_type_error", "r8_argument_error")
    ),
    list(
      quote(r8variant_name(1)),
      "not_enum_value",
      c("r8_type_error", "r8_argument_error")
    ),
    list(
      quote(impl(1, target = P)),
      "not_trait",
      c("r8_declaration_error", "r8_argument_error")
    ),
    list(
      quote(r8set(r, values = 1)),
      "not_values",
      c("r8_argument_error", "r8_value_error")
    )
  )
  for (case in cases) {
    e <- expect_error(eval(case[[1L]]), class = "r8_argument_error")
    code <- paste0("r8_error_", case[[2L]])
    expect_identical(
      class(e),
      c(code, case[[3L]], "r8_error", "error", "condition"),
      info = deparse(case[[1L]])
    )
  }
})

test_that("a table given to a table constructor is a record with a conversion", {
  e <- expect_error(Raven(iris), class = "r8_error_raven_one_table")
  expect_identical(
    conditionMessage(e),
    paste0(
      "One argument is a table, not a column. [raven_one_table]\n",
      "    Expected: columns by name, such as Raven(a = 1:2)\n",
      "    Received: a data frame of 150 rows and 5 columns\n",
      "  Suggestion: r8to_raven(x) converts a data frame or a table"
    )
  )
  expect_identical(
    e[["received"]],
    list(kind = "table", class = "data.frame", rows = 150L, columns = 5L)
  )
  expect_identical(
    class(e)[1:3],
    c("r8_error_raven_one_table", "r8_value_error", "r8_error")
  )
  e <- expect_error(Raven(list(a = 1)), class = "r8_error_raven_one_list")
  expect_match(
    conditionMessage(e),
    "  Suggestion: r8to_raven(x) converts a named list of columns",
    fixed = TRUE
  )
  e <- expect_error(Raven(matrix(1:4, 2)), class = "r8_error_raven_one_matrix")
  expect_match(
    conditionMessage(e),
    "    Received: a `matrix` of 2 rows and 2 columns\n",
    fixed = TRUE
  )
  e <- expect_error(Raven(1:3), class = "r8_error_raven_unnamed_column")
  expect_identical(
    conditionMessage(e),
    paste0(
      "The column has no name. [raven_unnamed_column]\n",
      "    Expected: columns by name, such as Raven(a = 1:2)\n",
      "    Received: a numeric vector of length 3"
    )
  )
  expect_identical(e[["suggestions"]], list())
})

test_that("an unknown column is a record with the nearest name", {
  r <- Raven(age = 1, sex = "f", bmi = 20)
  e <- expect_error(r$agee, class = "r8_error_unknown_column")
  expect_identical(
    conditionMessage(e),
    paste0(
      "`agee` is not a column of the table. [unknown_column]\n",
      "    Expected: one of the columns `age`, `sex`, or `bmi`\n",
      "    Received: the text \"agee\"\n",
      "  Suggestion: use the column `age`, whose name is nearest"
    )
  )
  expect_identical(
    e[["received"]],
    list(kind = "text", length = 1L, text = "agee")
  )
  expect_null(e[["suggestions"]][[1L]][["call"]])
  wide <- do.call(Raven, stats::setNames(as.list(1:10), paste0("c", 1:10)))
  e <- expect_error(wide[["zz"]], class = "r8_error_unknown_column")
  expect_match(
    conditionMessage(e),
    "    Expected: one of the columns `c1`, `c2`, `c3`, `c4`, `c5`, or 5 others\n",
    fixed = TRUE
  )
  expect_length(e[["suggestions"]], 0L)
})

test_that("each suggested call is R's line, which R's parser reads", {
  Vitals <- declare_in(
    "rec2",
    new_table_type("Vitals", columns = list(age = type_double()))
  )
  P <- declare_in(
    "rec2",
    new_struct("Point", fields = list(x = type_double()))
  )
  calls <- list(
    tryCatch(r8upcast(P(x = 1), P(x = 1)), error = identity),
    tryCatch(Raven(iris), error = identity),
    tryCatch(Raven(list(a = 1)), error = identity),
    tryCatch(Raven(matrix(1:4, 2)), error = identity),
    tryCatch(Vitals(data.frame(age = 1)), error = identity)
  )
  lines <- c(
    "r8schema(P(x = 1))",
    "r8to_raven(x)",
    "r8to_raven(x)",
    "r8to_raven(as.data.frame(x))",
    "r8convert(x, type = Vitals)"
  )
  for (i in seq_along(calls)) {
    s <- calls[[i]][["suggestions"]][[1L]]
    text <- s[["call"]]
    expect_identical(text, lines[[i]])
    expect_true(startsWith(s[["text"]], paste0(text, " ")), info = text)
    expect_true(is.call(str2lang(text)), info = text)
  }
})

test_that("R's syntax writes names and strings that R's parser reads back", {
  # The expression of the rule `e` as R8 prints it.
  written <- function(e) {
    sub("^<r8 rule> ", "", format(eval(as.call(list(quote(rule), e)))))
  }
  # A name that R does not read as a symbol, a reserved word among them, is
  # in backticks.
  for (n in c(
    "age",
    "if",
    "TRUE",
    "Sepal Length",
    ".1a",
    "a`b",
    "gr\u00f6\u00dfe"
  )) {
    text <- written(call(">", as.name(n), 0))
    expect_identical(str2lang(text)[[2L]], as.name(n), info = text)
  }
  expect_identical(written(quote(`if` > 0)), "`if` > 0")
  # Control characters, text other than ASCII, a combining mark, zero-width
  # and bidirectional controls, unassigned code points, and characters above
  # U+FFFF.
  for (s in c(
    "a\"b\\c'd",
    "\u0001\t\n\r\u007f",
    "gr\u00f6\u00dfe \U0001F600",
    "e\u0301\u200b\ufeff",
    "\U000E0001",
    "\u0080\u2028\u202e\u2066\u0378\U0002FFFE",
    "\u0001\u007f\u0080"
  )) {
    text <- written(call("==", quote(x), s))
    expect_identical(str2lang(text)[[3L]], s, info = text)
  }
  # The form of R's print, for the code points that every UTF-8 session
  # escapes. R on Windows prints the noncharacter U+2FFFE as it is.
  if (l10n_info()[["UTF-8"]]) {
    for (s in c(
      "a\u0001\u007f\a\v",
      "\u0080\u2028\u0378",
      if (.Platform$OS.type != "windows") "\U0002FFFE"
    )) {
      expect_identical(
        written(call("==", quote(x), s)),
        paste("x ==", deparse(s))
      )
    }
  }
})

test_that("the line Received describes what R holds", {
  # A count is an integer, as R's length() writes it.
  expect_identical(r8_received(NULL), list(kind = "null", class = "NULL"))
  expect_identical(r8_received(mean), list(kind = "function"))
  expect_identical(r8_received(list(1, 2)), list(kind = "list", length = 2L))
  expect_identical(
    r8_received(c(TRUE, NA)),
    list(kind = "logical", length = 2L)
  )
  expect_identical(
    r8_received(factor("a")),
    list(kind = "other", class = "factor")
  )
  expect_identical(r8_received(type_double()), list(kind = "field_type"))
  expect_identical(
    r8_received(Raven(a = 1:3)),
    list(kind = "value", class = "R8::Raven", rows = 3L, columns = 1L)
  )
})
