# test-815-smart.R
# ::R8::
# 2026- EDG rtemis.org

# `"smart"`: types decided from samples, the texts that do not fit, limits, and
# categorical columns; the types of a table in memory and their conversion.

labs_smart <- function(env = parent.frame()) {
  n <- 40L
  file_of(
    "id,age,glucose,crp,sex,smoker",
    paste(
      sprintf("%03d", seq_len(n)),
      20L + seq_len(n),
      c(rep("5.4", n - 3L), "pending", "?", "6.1"),
      c(rep("1.2", n - 5L), rep("<0.3", 5L)),
      rep(c("F", "M"), n / 2L),
      rep(0:1, n / 2L),
      sep = ","
    ),
    env = env
  )
}

test_that("a smart read decides each column's type and writes a message", {
  f <- labs_smart()
  expect_message(
    x <- r8read_table(f, infer_types = "smart", limits = limits(below = 0.5)),
    "integer: `age`"
  )
  expect_identical(x$id[[1L]], "001")
  expect_identical(x$age[1:2], c(21L, 22L))
  expect_identical(x$glucose[37:40], c(5.4, NA, NA, 6.1))
  expect_identical(x$crp[36:40], rep(0.15, 5L))
  expect_identical(x$sex[1:2], c("F", "M"))
  # At verbosity 0, no message; through the hook, an event of r8read_table.
  expect_silent(
    r8read_table(
      f,
      infer_types = "smart",
      limits = limits(below = 0.5),
      verbosity = 0L
    )
  )
  seen <- NULL
  op <- options(r8.progress = list(message = function(event) seen <<- event))
  on.exit(options(op), add = TRUE)
  r8read_table(f, infer_types = "smart", limits = limits(below = 0.5))
  expect_identical(seen[["caller"]], "R8::read_table")
  expect_match(
    untimed(seen[["text"]]),
    "^Read [^ ]+ as a raven: 40 rows \u00d7 6 columns\\.\n  text: `id` and `sex`; integer: `age`"
  )
  expect_match(seen[["text"]], "\"pending\" \\(1 cell\\) as missing")
  # A read under "strict" writes the line of the read alone.
  options(op)
  m <- expect_message(r8read_table(f), "as a raven")
  expect_match(
    untimed(conditionMessage(m)),
    "as a raven: 40 rows \u00d7 6 columns\\. \\[r8read_table\\]\n$"
  )
})

test_that("a line break in a file's name is escaped in a message", {
  # Windows admits no line break in a file's name.
  skip_on_os("windows")
  f <- file_of("a,n", paste0("x,", 1:12), ext = "a\nb.csv")
  m <- expect_message(r8read_table(f, infer_types = "smart"))
  expect_match(
    untimed(conditionMessage(m)),
    "a\\\\nb\\.csv[^\n]+2 columns\\.\n  text: `a`; integer: `n`\\. \\[r8read_table\\]\n$"
  )
})

test_that("each line of an inference is a line of the message", {
  raw <- r8read_table(labs_smart(), infer_types = "none", verbosity = 0L)
  seen <- NULL
  op <- options(r8.progress = list(message = function(event) seen <<- event))
  on.exit(options(op), add = TRUE)
  r8set_types(raw, infer_types = "smart", limits = limits(below = 0.5))
  expect_match(
    seen[["text"]],
    "^raw: 40 rows\\. text: `id`[^\n]+\n  Read `glucose` [^\n]+$"
  )
})

test_that("a text with a digit that does not fit stops the read", {
  f <- file_of(
    "x",
    c(rep("12", 18L), "\"1,234\"", "<5")
  )
  e <- tryCatch(r8read_table(f, infer_types = "smart"), error = identity)
  expect_s3_class(e, "r8_value_error")
  expect_match(conditionMessage(e), "\"1,234\"  1 cell")
  expect_match(conditionMessage(e), "limits = limits\\(below = \\)")
  expect_match(conditionMessage(e), "r8infer\\(r8read_table\\(")
  x <- r8read_table(
    f,
    infer_types = "smart",
    recode_in = list(x = c("1,234" = 1234)),
    limits = limits(below = 1),
    verbosity = 0L
  )
  expect_identical(x$x[19:20], c(1234, 5))
  # The suggested limits keep the factor that the call gives.
  g <- file_of("x", c(rep("12", 18L), "<5", ">7"))
  e <- tryCatch(
    r8read_table(g, infer_types = "smart", limits = limits(below = 0.5)),
    error = identity
  )
  expect_s3_class(e, "r8_error_cells_unread")
  expect_match(
    conditionMessage(e),
    "limits = limits(below = 0.5, above = )",
    fixed = TRUE
  )
})

test_that("limits apply to a declared column of numbers", {
  f <- file_of("crp,site", "1.2,A", "<0.3,B", ">50,A")
  Type <- type_table(
    columns = list(crp = type_double(), site = type_character())
  )
  x <- r8read_table(
    f,
    type = Type,
    limits = limits(below = 0.5),
    limits_in = list(crp = limits(above = 1)),
    verbosity = 0L
  )
  expect_identical(x$crp, c(1.2, 0.15, 50))
  refuses_file(
    r8read_table(f, type = Type, limits_in = list(site = limits(below = 1))),
    "`limits_in` names `site`, which is not a declared column of numbers",
    "r8_argument_error"
  )
  refuses_file(
    r8read_table(f, type = Type, limits = 0.5),
    "must be the result of limits(), not a number",
    "r8_error_not_limits"
  )
  expect_error(limits(below = -1), class = "r8_error_value_problems")
})

test_that("a refusal of a function that calls another holds the user's own call", {
  suggestion <- function(expr) {
    e <- expect_error(expr, class = "r8_error_value_problems")
    text <- conditionMessage(e)
    expect_no_match(text, "`out`|\\bout\\b|r8set\\(")
    text
  }
  dat <- r8to_raven(data.frame(id = 1:4, mass = c(1.5, NA, 2, NA)))
  text <- suggestion(r8set_types(dat, types = list(mass = type_double())))
  expect_match(text, "`mass`: 2 `NA` values at rows 2, 4", fixed = TRUE)
  expect_match(
    text,
    "r8set_types(dat, types = list(mass = type_double(allow_missing = TRUE)))",
    fixed = TRUE
  )
  # The caller's own call of the type keeps its arguments.
  low <- 0
  expect_match(
    suggestion(r8set_types(dat, types = list(mass = type_double(min = low)))),
    "types = list(mass = type_double(min = low, allow_missing = TRUE))",
    fixed = TRUE
  )
  # A table without a name in the call is the parameter `x`.
  expect_match(
    suggestion(do.call(
      r8set_types,
      list(dat, types = list(mass = type_double()))
    )),
    "r8set_types(x, types = list(mass = type_double(allow_missing = TRUE)))",
    fixed = TRUE
  )
  # The columns of a data frame, and r8to_raven() of either.
  frame <- as.data.frame(dat)
  expect_match(
    suggestion(r8set_types(frame, types = list(mass = type_double()))),
    "r8set_types(frame, types = list(mass = type_double(allow_missing = TRUE)))",
    fixed = TRUE
  )
  expect_match(
    suggestion(r8to_raven(frame, types = list(mass = type_double(min = low)))),
    "r8to_raven(frame, types = list(mass = type_double(min = low, allow_missing = TRUE)))",
    fixed = TRUE
  )
  expect_match(
    suggestion(r8to_raven(dat, types = list(mass = type_double()))),
    "r8to_raven(dat, types = list(mass = type_double(allow_missing = TRUE)))",
    fixed = TRUE
  )
  # r8set() called by the user keeps its own suggestion.
  e <- expect_error(r8set(dat, types = list(mass = type_double())))
  expect_match(
    conditionMessage(e),
    "r8set(dat, types = list(mass = type_double(allow_missing = TRUE)))",
    fixed = TRUE
  )
  # r8read_table() with a type_table() written in the call: the type corrected
  # in each column with a missing value, and the rest of it as it is.
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f), add = TRUE)
  writeLines(c("id,mass,crp", "1,1.5,", "4,,2"), f)
  expect_match(
    suggestion(r8read_table(
      f,
      type = type_table(
        columns = list(
          id = type_integer(),
          mass = type_double(min = low),
          crp = type_double()
        ),
        open = TRUE
      )
    )),
    paste0(
      "Suggestion: r8read_table(f, type = type_table(columns = list(id = type_integer(), ",
      "mass = type_double(min = low, allow_missing = TRUE), crp = type_double(allow_missing = TRUE)), ",
      "open = TRUE)) admits the missing values"
    ),
    fixed = TRUE
  )
  # A type held in a variable: the action in words, which name the argument.
  type <- type_table(columns = list(mass = type_double()), open = TRUE)
  expect_match(
    suggestion(r8read_table(f, type = type)),
    "in `type`, give `mass` the type type_double(allow_missing = TRUE), which admits the missing",
    fixed = TRUE
  )
  # A read whose table breaks a rule of its type names no variable of R8's.
  writeLines(c("id,mass", "1,1.5", "4,2"), f)
  type <- type_table(
    columns = list(id = type_integer(), mass = type_double()),
    rules = list(FEW = rule(id < 3L))
  )
  expect_match(
    suggestion(r8read_table(f, type = type)),
    "Cannot read `",
    fixed = TRUE
  )
})

test_that("a refused read names its file", {
  f <- file_of("id,mass", "1,1.5", "4,2")
  name <- paste0("Cannot read `", f, "`: 1 rule violation. [value_problems]")
  type <- type_table(
    columns = list(id = type_integer(), mass = type_double()),
    rules = list(FEW = rule(id < 3L))
  )
  refuses_file(r8read_table(f, type = type), name, "r8_error_value_problems")
})

test_that("a list by column names each column once, and a refusal names the entry", {
  x <- data.frame(age = c("1", "-99"), crp = c("<0.3", "2"))
  refused <- function(expr, code, headline, suggestion = NULL) {
    e <- expect_error(expr, class = paste0("r8_error_", code))
    expect_s3_class(e, "r8_argument_error")
    expect_identical(e$function_name, "R8::set_types")
    text <- strsplit(conditionMessage(e), "\n", fixed = TRUE)[[1L]]
    expect_identical(text[[1L]], paste0(headline, " [", code, "]"))
    if (!is.null(suggestion)) {
      expect_identical(
        text[[length(text)]],
        paste0("  Suggestion: ", suggestion)
      )
    }
  }
  # The entry of a column that is of the wrong kind.
  refused(
    r8set_types(x, limits_in = list(age = 1, crp = 2)),
    "not_limits",
    "`limits_in$age` must be the result of limits(), not a number."
  )
  refused(
    r8set_types(x, types = list(age = "integer")),
    "not_column_type",
    "`types$age` must be a column type, not a string."
  )
  refused(
    r8set_types(x, recode_in = list(crp = list(1))),
    "not_recodes",
    "`recode_in$crp` must be a named vector, not a list."
  )
  e <- expect_error(
    r8set_types(x, missing_strings_in = list(age = -99)),
    class = "r8_error_value_problems_argument"
  )
  expect_match(
    conditionMessage(e),
    "`missing_strings_in[[\"age\"]]`",
    fixed = TRUE
  )
  # Numbers for the codes of missing values, whose texts the suggestion writes.
  expect_match(
    conditionMessage(e),
    "write the codes as text: missing_strings_in = list(age = \"-99\")",
    fixed = TRUE
  )
  e <- expect_error(
    r8set_types(x, missing_strings = c(-99, 999)),
    class = "r8_error_value_problems_argument"
  )
  expect_match(
    conditionMessage(e),
    "write the codes as text: missing_strings = c(\"-99\", \"999\")",
    fixed = TRUE
  )
  # A column given twice.
  refused(
    r8set_types(x, missing_strings_in = list(age = "-99", age = "x")),
    "name_repeated",
    "`missing_strings_in` names the column `age` twice.",
    "put both in one entry: missing_strings_in = list(age = c(\"-99\", \"x\"))"
  )
  refused(
    r8set_types(x, recode_in = list(crp = c(a = 1), crp = c(b = 2))),
    "name_repeated",
    "`recode_in` names the column `crp` twice.",
    "put both in one entry for `crp`"
  )
  refused(
    r8set_types(x, types = list(age = type_integer(), age = type_double())),
    "name_repeated",
    "`types` names the column `age` twice.",
    "keep one entry for `age`"
  )
  # An element without a name.
  refused(
    r8set_types(x, missing_strings_in = list("-99")),
    "argument_unnamed",
    "Element 1 of `missing_strings_in` has no name.",
    "name each element by its column, such as missing_strings_in = list(age = \"-99\")"
  )
  refused(
    r8set_types(
      x,
      limits_in = list(crp = limits(below = 1), limits(above = 1))
    ),
    "argument_unnamed",
    "Element 2 of `limits_in` has no name."
  )
  refused(
    r8set_types(x, types = type_integer()),
    "not_by_column",
    "`types` must be a list by column, not a field type."
  )
  # An empty list names no column.
  expect_identical(
    r8set_types(x, missing_strings_in = list(), types = list(), verbosity = 0L),
    r8set_types(x, verbosity = 0L)
  )
})

test_that("an inferred column of few values is categorical where the call asks", {
  f <- labs_smart()
  x <- r8read_table(
    f,
    infer_types = "smart",
    limits = limits(below = 0.5),
    categorical_text_max_levels = 4L,
    categorical_integer_max_levels = 2L,
    verbosity = 0L
  )
  expect_identical(levels(x$sex), c("F", "M"))
  expect_identical(levels(x$smoker), c("0", "1"))
  expect_type(x$age, "integer")
  expect_type(x$id, "character")
  refuses_file(
    r8read_table(f, infer_types = "none", categorical_text_max_levels = 4L),
    "`infer_types = \"none\"` reads every column as text",
    "r8_argument_error"
  )
  refuses_file(
    r8set_types(data.frame(a = "x"), categorical_text_max_levels = 4L),
    paste(
      "`categorical_text_max_levels` limits the levels of columns whose types",
      "are inferred, and the call infers none."
    ),
    "r8_error_categorical_without_inference"
  )
  refuses_file(
    r8set_types(
      data.frame(a = c("1", "2")),
      types = list(a = type_integer()),
      categorical_integer_max_levels = 2L
    ),
    "`categorical_integer_max_levels` limits the levels of columns",
    "r8_error_categorical_without_inference"
  )
  refuses_file(
    r8read_table(f, categorical_text_max_levels = 0L),
    "`categorical_text_max_levels` must be an integer at least 1, not 0.",
    "r8_error_value_problems_argument"
  )
})

test_that("a check of a file reports each column's type and the replaced texts", {
  f <- labs_smart()
  Type <- type_table(columns = list(age = type_integer()), open = TRUE)
  rep <- r8check_file(
    f,
    Type,
    infer_types = "smart",
    limits = limits(below = 0.5)
  )
  columns <- as.list(rep$columns)
  expect_identical(
    columns$type_basis,
    c("identifiers", "declared", "inferred", "inferred", "inferred", "inferred")
  )
  expect_identical(columns$missing[[3L]], 2L)
  expect_equal(columns$fits[[3L]], 38 / 40)
  replaced <- as.list(rep$replaced)
  expect_true(all(c("pending", "?", "<0.3") %in% replaced$text))
  expect_identical(
    replaced$why[replaced$text == "<0.3"],
    "limit"
  )
  expect_match(paste(format(rep), collapse = "\n"), "Inferred columns")
})

test_that("r8infer() gives the types of a table in memory and what they rest on", {
  raw <- r8read_table(labs_smart(), infer_types = "none", verbosity = 0L)
  rep <- r8infer(raw, categorical_text_max_levels = 4L)
  expect_s3_class(rep, "R8::InferenceReport")
  expect_identical(rep$rows, 40L)
  expect_identical(names(rep$types), names(raw))
  expect_identical(format(rep$types$glucose), "<r8 field type> double or NA")
  expect_identical(
    format(rep$types$sex),
    "<r8 field type> factor {\"F\", \"M\"}"
  )
  expect_identical(rep$missing_strings_in, list(glucose = c("pending", "?")))
  expect_identical(as.list(rep$unread)$text, "<0.3")
  columns <- as.list(rep$columns)
  expect_identical(columns$type_basis[columns$column == "sex"], "few values")
  expect_identical(columns$distinct[columns$column == "id"], 40L)
  # A column that is not text keeps its type.
  kept <- r8infer(data.frame(a = c(1.5, 2), b = c("1", "2")))
  expect_identical(as.list(kept$columns)$type_basis, c("kept", "few cells"))
  expect_match(paste(format(rep), collapse = "\n"), "InferenceReport")
})

test_that("options(r8.show_values = FALSE) leaves the texts of an inference out of its message and its report", {
  f <- labs_smart()
  half <- limits(below = 0.5)
  texts <- c("pending", "\"?\"", "<0.3", "0.15", "\"F\"")
  # The whole text of the message of a read, of the message and the error of a
  # conversion, and of the print of a report.
  stated <- function() {
    said <- character()
    keep <- function(m) {
      said <<- c(said, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
    # The hook takes the lines of a read and of a conversion.
    line <- function(event) said <<- c(said, event[["text"]])
    op <- options(r8.progress = list(message = line))
    on.exit(options(op), add = TRUE)
    withCallingHandlers(message = keep, {
      x <- r8read_table(
        f,
        infer_types = "smart",
        limits = half,
        categorical_text_max_levels = 4L
      )
      raw <- r8read_table(f, infer_types = "none")
      r8set_types(raw, infer_types = "smart", limits = half)
      e <- tryCatch(r8set_types(raw, infer_types = "smart"), error = identity)
      rep <- r8infer(raw, categorical_text_max_levels = 4L, limits = half)
    })
    expect_s3_class(e, "r8_error_cells_unread")
    list(
      text = paste(c(said, conditionMessage(e), format(rep)), collapse = "\n"),
      rep = rep,
      x = x
    )
  }
  plain <- stated()
  for (text in texts) {
    expect_match(plain$text, text, fixed = TRUE)
  }
  op <- options(r8.show_values = FALSE)
  on.exit(options(op), add = TRUE)
  hidden <- stated()
  for (text in c(texts, "recode_in =", "limits =")) {
    expect_no_match(hidden$text, text, fixed = TRUE)
  }
  expect_match(hidden$text, "`crp` texts (5 cells) as a number", fixed = TRUE)
  expect_match(
    hidden$text,
    "`glucose` texts (2 cells) as missing",
    fixed = TRUE
  )
  expect_identical(
    as.list(hidden$rep$replaced)[c("text", "value", "cells")],
    list(
      text = c(NA_character_, NA_character_),
      value = c(NA, "a number"),
      cells = c(2L, 5L)
    )
  )
  # The values read, and what the next call takes as its arguments, are whole.
  expect_true(r8equal(hidden$x, plain$x))
  expect_identical(hidden$rep$missing_strings_in, plain$rep$missing_strings_in)
  expect_identical(format(hidden$rep$types$sex), format(plain$rep$types$sex))
})

test_that("a column of text of a table in memory reads as a file's column of the same cells", {
  raw <- data.frame(
    n = c("1", "2", NA),
    x = c("1", "2.5", NA),
    day = c("2024-01-31", "2024-02-01", NA),
    zip = c("00123", "2", NA),
    mixed = c("1", "a", "2"),
    none = c(NA, "", NA)
  )
  rep <- r8infer(raw, infer_types = "strict")
  expect_identical(
    vapply(rep$types, format, ""),
    c(
      n = "<r8 field type> integer or NA",
      x = "<r8 field type> double or NA",
      day = "<r8 field type> date or NA",
      zip = "<r8 field type> character or NA",
      mixed = "<r8 field type> character",
      none = "<r8 field type> character or NA"
    )
  )
  expect_identical(
    unique(as.list(rep$columns)$type_basis),
    "inferred"
  )
  # Under "smart", fewer than 10 cells read as "strict" reads them.
  few <- r8infer(data.frame(b = c("1", "2")))
  same_type(few$types$b, type_integer())
  expect_identical(as.list(few$columns)$type_basis, "few cells")
  # r8set_types() converts the columns and names them with their types.
  seen <- NULL
  op <- options(r8.progress = list(message = function(event) seen <<- event))
  on.exit(options(op))
  out <- r8set_types(raw, infer_types = "strict")
  expect_identical(out$n, c(1L, 2L, NA))
  expect_identical(out$zip, c("00123", "2", NA))
  expect_identical(out$none, c(NA_character_, NA_character_, NA_character_))
  expect_identical(seen[["caller"]], "R8::set_types")
  expect_identical(
    seen[["text"]],
    "raw: 3 rows. integer: `n`; double: `x`; date: `day`; text: `zip`, `mixed`, and `none`."
  )
})

test_that("r8infer() and r8set_types() take a value of type_dyn(Tabular)", {
  # A table of R8 reads as a data frame does.
  df <- data.frame(a = c("1", "2"), b = c("x", "y"))
  expect_identical(
    as.list(r8infer(r8to_raven(df))$columns),
    as.list(r8infer(df)$columns)
  )
  expect_identical(
    as.list(r8set_types(
      r8to_raven(df),
      types = list(a = type_integer()),
      verbosity = 0L
    )),
    as.list(r8set_types(
      df,
      types = list(a = type_integer()),
      verbosity = 0L
    ))
  )
  # A named list of columns is refused, with the call that makes a table of it.
  e <- expect_error(
    r8infer(list(a = c("1", "2"))),
    class = "r8_error_not_tabular"
  )
  expect_identical(
    conditionMessage(e),
    paste0(
      "`x` must be a data frame or an R8 table, not a list. [not_tabular]\n",
      "    Expected: a data frame or an R8 table\n",
      "    Received: a list of 1 element\n",
      "  Suggestion: r8to_raven(list(a = c(\"1\", \"2\"))) makes a raven, an R8 table, of a named list of columns"
    )
  )
  expect_error(
    r8set_types(list(a = "1"), types = list(a = type_integer())),
    class = "r8_error_not_tabular"
  )
  refuses_file(
    r8infer(data.frame()),
    "`x` has no column.",
    "r8_error_no_columns"
  )
  twice <- data.frame(a = "1", a = "2", check.names = FALSE)
  refuses_file(
    r8set_types(twice),
    "`x` names `a` twice.",
    "r8_error_name_repeated"
  )
  listed <- data.frame(a = 1:2)
  listed$b <- list(1, 2)
  refuses_file(
    r8infer(listed),
    "The column `b` of `x` is not a vector of one element for each row.",
    "r8_error_column_not_vector"
  )
})

test_that("r8set_types() converts columns by their types, or infers them", {
  raw <- r8read_table(labs_smart(), infer_types = "none", verbosity = 0L)
  rep <- r8infer(raw, limits = limits(below = 0.5))
  # Converting with the types follows the rules of a declared type.
  e <- tryCatch(r8set_types(raw, types = rep$types), error = identity)
  expect_s3_class(e, "r8_value_error")
  expect_match(conditionMessage(e), "\"pending\"")
  x <- r8set_types(
    raw,
    types = rep$types,
    missing_strings_in = rep$missing_strings_in,
    limits = limits(below = 0.5),
    verbosity = 0L
  )
  expect_identical(x$glucose[38:39], c(NA_real_, NA_real_))
  # The one call, and the reproduction of it with the report.
  y <- r8set_types(
    raw,
    infer_types = "smart",
    limits = limits(below = 0.5),
    verbosity = 0L
  )
  expect_identical(as.list(x), as.list(y))
  # A type pins one column; the other texts are inferred.
  z <- r8set_types(
    raw,
    types = list(age = type_character()),
    infer_types = "smart",
    limits = limits(below = 0.5),
    verbosity = 0L
  )
  expect_type(z$age, "character")
  expect_type(z$glucose, "double")
  # The other columns stay as they are, and a type's constraints are checked.
  w <- r8set_types(raw, types = list(age = type_integer()), verbosity = 0L)
  expect_type(w$glucose, "character")
  expect_error(
    r8set_types(raw, types = list(age = type_integer(max = 30L))),
    class = "r8_error_value_problems"
  )
  # A column of another type converts where its values are of the type exactly.
  v <- r8set_types(
    data.frame(n = c(1, 2)),
    types = list(n = type_integer()),
    verbosity = 0L
  )
  expect_identical(v$n, 1:2)
  refuses_file(
    r8set_types(raw, types = list(nope = type_integer())),
    "`nope` is not a column of the table.",
    "r8_error_unknown_column"
  )
  refuses_file(
    r8set_types(raw, types = rep),
    "r8infer() gives in `$types`",
    "r8_error_not_types"
  )
})

test_that("r8set_types() keeps the instants and the zone of a column of date-times", {
  at <- as.POSIXct(
    c("2026-01-30 19:00", "2026-01-31 00:00", NA),
    tz = "America/New_York"
  )
  raw <- data.frame(at = at)
  set <- function(type, x = raw) {
    r8set_types(x, types = list(at = type), verbosity = 0L)$at
  }
  # A type of another zone, or of an unset one, refuses it, as r8to_raven() does.
  for (type in list(
    type_posixct(zone = "UTC", allow_missing = TRUE),
    type_posixct(allow_missing = TRUE)
  )) {
    e <- expect_error(set(type), class = "r8_value_error")
    expect_identical(e$problems$code, "zone_mismatch")
    e <- expect_error(
      r8to_raven(raw, types = list(at = type)),
      class = "r8_value_error"
    )
    expect_identical(e$problems$code, "zone_mismatch")
  }
  expect_identical(set(type_posixct_open(allow_missing = TRUE)), at)
  expect_identical(
    set(type_posixct(zone = "America/New_York", allow_missing = TRUE)),
    at
  )
  # A date is the midnight of the column's own zone: 7 pm on January 30 in New
  # York is January 31 in UTC alone.
  expect_identical(
    set(type_date(allow_missing = TRUE), data.frame(at = at[2:3])),
    as.Date(c("2026-01-31", NA))
  )
  expect_error(
    set(type_date(allow_missing = TRUE)),
    class = "r8_error_cells_unread"
  )
  expect_identical(
    set(type_date(), data.frame(at = .POSIXct(0, tz = "UTC"))),
    as.Date("1970-01-01")
  )
  # The midnight of an unset zone is that of the session.
  expect_error(
    set(type_date(), data.frame(at = .POSIXct(0))),
    class = "r8_error_cells_unread"
  )
  # A text of a column of date-times reads in the zone of its type.
  x <- r8set_types(
    data.frame(at = "2026-01-31T00:00:00Z"),
    types = list(at = type_posixct(zone = "America/New_York")),
    verbosity = 0L
  )
  expect_identical(attr(x$at, "tzone"), "America/New_York")
})

test_that("r8set_types() converts a factor as r8to_raven() converts it", {
  f <- factor(c("a", "b"))
  raw <- data.frame(f = f, n = c("1", "2"))
  refused <- list(
    levels_order = type_factor(c("b", "a")),
    levels_absent = type_factor(c("a", "b", "c")),
    type_mismatch = type_factor(c("a", "b"), ordered = TRUE)
  )
  for (code in names(refused)) {
    types <- list(f = refused[[code]], n = type_integer())
    for (x in list(raw, r8to_raven(raw))) {
      e <- expect_error(
        r8set_types(x, types = types, verbosity = 0L),
        class = "r8_value_error"
      )
      expect_identical(e$problems$code, code)
    }
  }
  e <- expect_error(
    r8set_types(raw, types = list(f = refused[["levels_order"]])),
    class = "r8_value_error"
  )
  expect_match(conditionMessage(e), "reorder_levels = TRUE", fixed = TRUE)
  same <- r8set_types(
    raw,
    types = list(f = type_factor(c("a", "b"))),
    verbosity = 0L
  )
  expect_identical(same$f, f)
  # An open factor keeps its levels, in their order.
  g <- factor(c("b", "a"), levels = c("b", "a", "c"))
  open <- r8set_types(
    data.frame(f = g),
    types = list(f = type_factor_open()),
    verbosity = 0L
  )
  expect_identical(open$f, g)
  # Texts, and a factor whose labels the call re-codes, take the type's levels.
  type <- list(f = type_factor(c("b", "a"), allow_missing = TRUE))
  for (x in list(raw, data.frame(f = c("a", "b")))) {
    y <- r8set_types(
      x,
      types = type,
      missing_strings_in = list(f = "b"),
      verbosity = 0L
    )
    expect_identical(y$f, factor(c("a", NA), levels = c("b", "a")))
  }
  y <- r8set_types(
    raw,
    types = list(f = type_factor(c("x", "b"))),
    recode_in = list(f = c(a = "x")),
    verbosity = 0L
  )
  expect_identical(y$f, factor(c("x", "b"), levels = c("x", "b")))
})

test_that("a refusal of r8set_types() names it", {
  for (x in list(data.frame(n = "1"), Raven(n = "1"))) {
    e <- expect_error(
      r8set_types(x, types = list(n = type_integer(min = 3L))),
      class = "r8_value_error"
    )
    expect_identical(e$function_name, "R8::set_types")
    expect_identical(as.character(conditionCall(e)[[1L]]), "r8set_types")
    expect_no_match(conditionMessage(e), "r8set()", fixed = TRUE)
  }
  expect_match(conditionMessage(e), "from `r8set_types()`", fixed = TRUE)
})

test_that("r8set_types() keeps the types and the rules of the columns that it leaves", {
  x <- r8to_raven(
    data.frame(
      age = c(40L, 52L),
      n = c("1", "2"),
      k = c(50L, 60L),
      s = c("a", "b")
    ),
    types = list(
      age = type_integer(min = 0L),
      s = type_character(pattern = "^[a-z]$")
    ),
    rules = list(ORDER = rule(age < k))
  )
  types <- function(x) {
    cols <- r8columns(x)
    stats::setNames(cols$type, cols$name)
  }
  y <- r8set_types(x, types = list(n = type_integer(max = 9L)), verbosity = 0L)
  expect_identical(types(y)[c("age", "k", "s")], types(x)[c("age", "k", "s")])
  expect_identical(types(y)[["n"]], "integer (-Inf, 9]")
  expect_identical(r8rules(y), r8rules(x))
  expect_error(y$age[1] <- -1L, class = "r8_value_error")
  expect_error(y$age[1] <- 70L, class = "r8_value_error")
  # A column of text that is inferred as text keeps its type too.
  y <- r8set_types(x, infer_types = "strict", verbosity = 0L)
  expect_identical(types(y)[["s"]], types(x)[["s"]])
  expect_identical(types(y)[["n"]], "integer or NA")
  expect_identical(r8rules(y), r8rules(x))
  # A converted column satisfies the rules that read it: a rule over texts reads
  # no integer.
  z <- r8to_raven(x, rules = list(rule(n != "")))
  e <- expect_error(
    r8set_types(z, types = list(n = type_integer()), verbosity = 0L),
    class = "r8_value_error"
  )
  expect_identical(e$problems$code, "rule_type")
  # A value of a declared type gives the types and the rules of its raven.
  Bp <- declare_in(
    "set_types",
    new_table_type(
      "Bp",
      columns = list(
        sbp = type_integer(min = 0L),
        dbp = type_integer(),
        w = column(type_double(), required = FALSE)
      ),
      rules = list(rule(dbp < sbp), rule(w > 0)),
      open = TRUE
    )
  )
  bp <- Bp(sbp = 120L, dbp = 80L, n = "1")
  y <- r8set_types(bp, types = list(n = type_integer()), verbosity = 0L)
  expect_identical(types(y)[["sbp"]], "integer [0, Inf)")
  expect_length(r8rules(y), 1L)
  # The original texts follow their column.
  y <- r8set_types(
    r8set(x, list(n = c("1", "x")), verbosity = 0L),
    types = list(n = type_integer(allow_missing = TRUE)),
    missing_strings_in = list(n = "x"),
    keep_text_in = "n",
    verbosity = 0L
  )
  expect_identical(names(y), c("age", "n", "n.text", "k", "s"))
  expect_identical(y$n.text, c(NA, "x"))
  expect_identical(r8rules(y), r8rules(x))
  expect_message(
    r8set_types(bp, types = list(n = type_integer())),
    "rules_dropped",
    fixed = TRUE
  )
})

test_that("a date-time below the microsecond is refused by r8set_types(), as r8to_raven() refuses it", {
  below <- .POSIXct(c(1, 1.0000005), tz = "UTC")
  raw <- data.frame(at = below, n = c("1", "2"))
  for (call in list(
    quote(r8set_types(raw, types = list(at = type_posixct(zone = "UTC")))),
    quote(r8set_types(raw, types = list(at = type_character()))),
    quote(r8set_types(raw, types = list(n = type_integer()))),
    quote(r8to_raven(raw))
  )) {
    e <- expect_error(eval(call), class = "r8_value_error")
    expect_identical(e$problems$code, "not_microsecond")
  }
  # So is a date between two days.
  e <- expect_error(
    r8set_types(data.frame(d = .Date(1.5)), types = list(d = type_date())),
    class = "r8_value_error"
  )
  expect_identical(
    e$problems$code,
    tryCatch(
      r8to_raven(data.frame(d = .Date(1.5))),
      error = identity
    )$problems$code
  )
  # r8infer() stores no value, and gives the type with its zone.
  rep <- r8infer(raw)
  same_type(rep$types$at, type_posixct(zone = "UTC"))
  same_type(rep$types$n, type_integer())
  same_type(r8infer(data.frame(d = .Date(1.5)))$types$d, type_date())
  # A type that rounds takes it, as r8to_raven() does.
  rounds <- list(at = type_posixct(zone = "UTC", round_to_microsecond = TRUE))
  expect_identical(
    r8set_types(raw, types = rounds, verbosity = 0L)$at,
    r8to_raven(raw, types = rounds, verbosity = 0L)$at
  )
  # A value of `recode_in` is whole too, where the type is inferred as well.
  texts <- data.frame(at = c(rep("2026-01-31T10:00:00Z", 20L), "soon"))
  for (types in list(NULL, list(at = type_posixct_open()))) {
    expect_error(
      r8set_types(
        texts,
        types = types,
        infer_types = "smart",
        recode_in = list(at = c(soon = below[[2L]])),
        verbosity = 0L
      ),
      class = "r8_error_recode_not_admitted"
    )
  }
  # A missing code names a date-time beyond the range of the type.
  far <- data.frame(
    at = as.POSIXct(c("2026-01-31", "9999-12-31"), tz = "UTC")
  )
  x <- r8set_types(
    far,
    types = list(at = type_posixct(zone = "UTC", allow_missing = TRUE)),
    missing_strings_in = list(at = "9999-12-31T00:00:00Z"),
    verbosity = 0L
  )
  expect_identical(is.na(x$at), c(FALSE, TRUE))
})

test_that("r8set_types() refuses a data frame with row names, as R8 does", {
  x <- data.frame(n = c("1", "2"), row.names = c("a", "b"))
  refuses_file(
    r8set_types(x, verbosity = 0L),
    "[rownames_refused]",
    "r8_error_rownames_refused"
  )
  # r8to_raven() keeps the row names in a column, which r8set_types() takes.
  y <- r8set_types(
    r8to_raven(x, rownames_to = "rowname"),
    infer_types = "strict",
    verbosity = 0L
  )
  expect_identical(y$rowname, c("a", "b"))
  expect_identical(y$n, 1:2)
  # Row names 1 to n are no row names.
  expect_identical(
    r8set_types(
      data.frame(n = c("1", "2")),
      infer_types = "strict",
      verbosity = 0L
    )$n,
    1:2
  )
})

test_that("recode_in and limits_in are checked against the type that smart decides", {
  f <- file_of("x", rep("12", 12L))
  refuses_file(
    r8read_table(f, infer_types = "smart", recode_in = list(x = c("12" = 99L))),
    "which reads as it is: `infer_types = \"smart\"` reads `x` as integer",
    "r8_argument_error"
  )
  g <- file_of("x", rep("abc", 12L))
  refuses_file(
    r8read_table(
      g,
      infer_types = "smart",
      limits_in = list(x = limits(below = 0.5))
    ),
    "`limits_in` names `x`, which `infer_types = \"smart\"` reads as text",
    "r8_argument_error"
  )
  # A fraction of `recode_in` makes a column of integers double.
  x <- r8read_table(
    f,
    infer_types = "smart",
    recode_in = list(x = c("<0.3" = 0.15)),
    verbosity = 0L
  )
  expect_identical(x$x, rep(12, 12L))
})

test_that("r8set_types() checks its arguments as a typed function", {
  raw <- data.frame(g = c("a", "b", "a", "b"))
  expect_s3_class(r8set_types, "r8_function")
  refused <- function(expr, argument) {
    e <- expect_error(expr, class = "r8_error_value_problems_argument")
    expect_identical(e$function_name, "R8::set_types")
    expect_match(conditionMessage(e), argument, fixed = TRUE)
  }
  refused(r8set_types(raw, infer_types = "sma"), "`infer_types`")
  refused(
    r8set_types(raw, time_zone = NA_character_),
    "leave `time_zone` out, or give time_zone = NULL"
  )
  refused(r8set_types(raw, keep_text_in = 1), "`keep_text_in`")
  expect_error(r8set_types(1), class = "r8_error_not_tabular")
  # A whole double is stored as an integer, with the message of a conversion.
  read <- function(n, verbosity) {
    r8set_types(
      raw,
      infer_types = "smart",
      categorical_text_max_levels = n,
      verbosity = verbosity
    )
  }
  expect_message(
    suppressMessages(read(2, 1L), classes = "r8_info_types_inferred"),
    class = "r8_conversion"
  )
  expect_no_message(x <- read(2, 0L))
  expect_identical(x, read(2L, 0L))
  # The table that the call names is that of its message.
  e <- tryCatch(
    r8set_types(raw, types = list(g = type_integer())),
    error = identity
  )
  expect_match(conditionMessage(e), "raw", fixed = TRUE)
})

test_that("r8set_types() of an R8 table without a column to read gives its raven", {
  x <- Raven(a = c(1.5, 2), b = c("x", "y"))
  expect_identical(r8set_types(x), x)
  Kept <- declare_in(
    "set_types_kept",
    new_table_type("Kept", columns = list(a = type_double(min = 0)))
  )
  expect_identical(r8set_types(Kept(a = 1)), r8to_raven(Kept(a = 1)))
})
