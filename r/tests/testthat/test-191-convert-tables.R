# test-191-convert-tables.R
# ::R8::
# 2026- EDG rtemis.org

# A conversion of a table to a declared table type: the type decides the
# columns that it declares, and the result keeps the types and the facts of the
# other columns and the rules of the table; one message lists what the
# declaration replaces.

# An open table type of blood pressures, with one rule over the two, and an
# optional column that a second rule reads.
pressures_type <- function(name) {
  new_table_type(
    name,
    open = TRUE,
    columns = list(
      sbp = column(type_double(), description = "Systolic pressure"),
      dbp = type_double(min = 0),
      age = column(type_integer(), required = FALSE)
    ),
    rules = list(
      BP = rule(dbp < sbp, description = "dbp is below sbp."),
      ADULT = rule(age >= 18)
    )
  )
}

# A raven of the same columns, of other types, with a column of its own.
pressures <- function(rules = list()) {
  r8set(
    r8to_raven(
      data.frame(sbp = c(120, 135), dbp = c(80, 85), share = c(0.1, 0.2)),
      types = list(
        sbp = type_double(min = 0, max = 300),
        share = type_double(min = 0, max = 1)
      ),
      rules = rules
    ),
    description = c(sbp = "Systolic", share = "A share"),
    unit = c(share = "1")
  )
}

test_that("a conversion keeps the columns and the rules that the type does not declare", {
  P <- pressures_type("ConvertKeeps")
  x <- pressures(list(
    BP = rule(dbp < sbp, description = "dbp is below sbp."),
    ADULT = rule(share < sbp),
    rule(share < 2)
  ))
  command_end()
  m <- expect_message(y <- r8convert(x, P), class = "r8_types")
  expect_s3_class(m, "r8_info_convert_replaced")
  q <- value_type(y)
  expect_identical(
    conditionMessage(m),
    paste0(
      "`",
      q,
      "` changes 1 column and 1 rule of the table. [convert_replaced]\n",
      "  `sbp`: the type double [0, 300] becomes double; the description \"Systolic\" becomes \"Systolic pressure\"\n",
      "  rule `ADULT` of the table is renamed `ADULT_2`, since `",
      q,
      "` has its own rule `ADULT`\n"
    )
  )
  about <- r8columns(y)
  expect_identical(
    about$type,
    c("double", "double [0, Inf]", "double [0, 1]")
  )
  expect_identical(about$description, c("Systolic pressure", NA, "A share"))
  expect_identical(about$unit, c(NA, NA, "1"))
  expect_identical(names(r8rules(y)), c("BP", "ADULT", "ADULT_2", ""))
  expect_silent(r8validate(y))
  # Each rule is checked after the conversion.
  e <- expect_error(y$share <- c(500, 1), class = "r8_value_error")
  expect_identical(e$problems$code, "above_max")
  # The value is read again from each of its documents.
  expect_true(r8equal(r8from_json(P, r8to_json(y)), y))
  f <- tempfile(fileext = ".r8d")
  on.exit(unlink(f))
  r8write(y, f, verbosity = 0L)
  expect_true(r8equal(r8read(f, verbosity = 0L), y))
  # The raven of the value converts back to it, without a message.
  back <- r8to_raven(y, verbosity = 0L)
  command_end()
  expect_identical(expect_silent(r8convert(back, P)), y)
  command_end()
  expect_silent(r8convert(x, P, verbosity = 0L))
  expect_null(command_end())
})

test_that("a value of a declared type converts as its raven does", {
  P <- pressures_type("ConvertFrom")
  To <- new_table_type(
    "ConvertTo",
    open = TRUE,
    columns = list(
      dbp = type_integer(),
      day = column(type_integer(), required = FALSE)
    ),
    rules = list(LOW = rule(dbp < 200))
  )
  x <- P(sbp = c(120, 135), dbp = c(80, 85), note = c("a", NA))
  quiet <- function(v) r8convert(v, To, verbosity = 0L)
  y <- quiet(x)
  expect_identical(y, quiet(r8to_raven(x, verbosity = 0L)))
  expect_identical(y$dbp, c(80L, 85L))
  expect_identical(names(y), c("dbp", "sbp", "note"))
  expect_identical(
    r8columns(y)$description,
    c(NA, "Systolic pressure", NA)
  )
  # `x` lacks the column that `ADULT` reads.
  expect_identical(names(r8rules(y)), c("LOW", "BP"))
  command_end()
  m <- expect_message(
    expect_message(r8convert(x, To), class = "r8_types"),
    class = "r8_rules"
  )
  expect_match(conditionMessage(m), "Rule `ADULT` dropped", fixed = TRUE)
  command_end()
})

test_that("a conversion of columns that no call typed gives no message", {
  P <- pressures_type("ConvertPlain")
  d <- data.frame(sbp = c(120, 135), dbp = c(80, 85), note = c("a", "b"))
  command_end()
  y <- expect_silent(r8convert(r8to_raven(d), P))
  expect_identical(y, expect_silent(r8convert(d, P)))
  # Integers are stored as the doubles of the declaration, and a column of
  # missing cells alone in its type.
  d$sbp <- c(120L, 135L)
  d$age <- NA
  Optional <- new_table_type(
    "ConvertOptional",
    open = TRUE,
    columns = list(
      sbp = type_double(),
      age = type_integer(allow_missing = TRUE)
    )
  )
  y <- expect_silent(r8convert(r8to_raven(d), Optional))
  expect_identical(y$sbp, c(120, 135))
  expect_identical(y$age, c(NA_integer_, NA_integer_))
  expect_null(command_end())
})

test_that("a conversion checks the rules and the cells that the table does not guarantee", {
  P <- pressures_type("ConvertChecks")
  low <- function(...) {
    r8to_raven(data.frame(sbp = c(120, 80), dbp = c(80, 85), ...))
  }
  # A rule of the type that the table does not hold, over columns whose types
  # are those of the type.
  typed <- r8to_raven(
    low(),
    types = list(sbp = type_double(), dbp = type_double(min = 0))
  )
  e <- expect_error(r8convert(typed, P), class = "r8_error_value_problems")
  expect_identical(e$problems$rule, "BP")
  expect_identical(e$problems$rule_index, 1L)
  # A rule that reads an optional column of the type.
  e <- expect_error(
    r8convert(r8set(typed, values = list(sbp = c(120, 90), age = 17:18)), P),
    class = "r8_error_value_problems"
  )
  expect_identical(e$problems$rule, "ADULT")
  expect_identical(e$problems$rule_index, 2L)
  # Cells outside a bound that the table does not state.
  e <- expect_error(
    r8convert(r8set(low(), values = list(dbp = c(-1, 2))), P),
    class = "r8_error_value_problems"
  )
  expect_identical(e$problems$path, "/dbp/0")
  # Distinct values, of a column of the declared type.
  Distinct <- new_table_type(
    "ConvertDistinct",
    open = TRUE,
    columns = list(
      id = column(type_integer(allow_missing = TRUE), unique = TRUE)
    )
  )
  expect_error(
    r8convert(Raven(id = c(1L, 1L)), Distinct),
    class = "r8_error_value_problems"
  )
  expect_identical(r8convert(Raven(id = 1:2), Distinct)$id, 1:2)
  # A required column that the table lacks, and a column that a closed type does
  # not admit, are listed with the invalid cells.
  Closed <- new_table_type(
    "ConvertClosed",
    columns = list(sbp = type_double(max = 100), pulse = type_double())
  )
  e <- expect_error(r8convert(low(), Closed), class = "r8_error_value_problems")
  expect_setequal(
    e$problems$code,
    c("missing_column", "unknown_column", "above_max")
  )
})

test_that("the levels of a factor are re-coded, and its rules checked, as the call permits", {
  Arms <- new_table_type(
    "ConvertArms",
    open = TRUE,
    columns = list(arm = type_factor(levels = c("a", "b")))
  )
  x <- r8to_raven(
    data.frame(arm = factor(c("a", "b"), levels = c("b", "a")), n = 1:2),
    rules = list(A = rule(arm == "a" | n == 2L))
  )
  expect_error(r8convert(x, Arms), class = "r8_error_value_problems")
  y <- converted(r8convert(x, Arms, reorder_levels = TRUE))
  expect_identical(y$arm, factor(c("a", "b"), levels = c("a", "b")))
  expect_identical(names(r8rules(y)), "A")
  expect_silent(r8validate(y))
})

test_that("a rule that the type declares with another description is held by the type", {
  P <- pressures_type("ConvertDescribed")
  x <- r8to_raven(
    data.frame(sbp = c(120, 135), dbp = c(80, 85)),
    rules = list(BP = rule(dbp < sbp, description = "Diastolic is lower."))
  )
  command_end()
  m <- expect_message(y <- r8convert(x, P), class = "r8_types")
  expect_match(
    conditionMessage(m),
    "rule `BP`: the description \"Diastolic is lower.\" becomes \"dbp is below sbp.\"",
    fixed = TRUE
  )
  expect_identical(names(r8rules(y)), c("BP", "ADULT"))
  command_end()
})

test_that("repeated conversions are counted", {
  P <- pressures_type("ConvertCounted")
  x <- pressures()
  command_end()
  said <- printed(
    for (i in 1:3) {
      r8convert(x, P)
    }
  )
  expect_length(grep("convert_replaced", said, fixed = TRUE), 1L)
  expect_identical(
    command_end(),
    "Column types changed in 2 further calls of `r8convert()`. [types_repeated]\n"
  )
})

scenario(
  "F55",
  "a table given its declared type keeps its other columns and its rules",
  situation = "A user states a range for a column of blood pressures, a unit for a column of doses, and a rule over both, and then converts the table to the table type of a study, which declares the pressures without a range.",
  risk = "The conversion keeps the cells alone: the unit of the doses and the rule are gone, and a later pressure of 3000 is accepted, with no message.",
  result = "The type decides the column that it declares, and the result keeps the unit of the doses and the rule. One message names the range that the type does not declare.",
  code = {
    Study <- new_table_type(
      "ScenarioStudy",
      open = TRUE,
      columns = list(sbp = type_double())
    )
    x <- r8to_raven(
      data.frame(sbp = c(120, 135), dose = c(5, 10)),
      types = list(sbp = type_double(min = 0, max = 300)),
      rules = list(DOSE = rule(dose < sbp))
    )
    x <- r8set(x, unit = c(dose = "mg"))
    command_end()
    m <- expect_message(y <- r8convert(x, Study), class = "r8_types")
    expect_match(
      conditionMessage(m),
      "`sbp`: the type double [0, 300] becomes double",
      fixed = TRUE
    )
    expect_identical(r8columns(y)$unit, c(NA, "mg"))
    e <- expect_error(y$dose <- c(5, 500), class = "r8_value_error")
    expect_identical(e$problems$rule, "DOSE")
    command_end()
  }
)

test_that("a raven of a table keeps the unique columns of its type, and a conversion states a mark that goes", {
  refuses <- function(expr) {
    expect_error(expr, class = "r8_error_value_problems")
  }
  marks <- function(x) {
    about <- r8columns(x)
    about$name[about$unique]
  }
  Visits <- declare_in("tbkeep", {
    new_table_type(
      "Visits",
      open = TRUE,
      columns = list(
        id = column(type_character(), unique = TRUE),
        dose = type_double(),
        code = column(type_integer(), required = FALSE)
      )
    )
  })
  Plain <- declare_in("tbkeep", {
    new_table_type(
      "Plain",
      open = TRUE,
      columns = list(id = type_character())
    )
  })
  x <- Visits(id = c("1", "2", "03"), dose = c(1, 2, 3), key = c(7L, 8L, 9L))
  x <- r8set(x, unique = c(key = TRUE))
  expect_identical(marks(x), c("id", "key"))
  # The message of a selection that leaves the type is tested elsewhere.
  ravens <- suppressMessages(list(
    r8to_raven(x),
    x[c("id", "key")],
    r8drop(x, "dose")
  ))
  for (y in ravens) {
    expect_identical(value_type(y), "R8::Raven")
    expect_identical(marks(y), c("id", "key"))
    e <- refuses(y[c(1, 1), ])
    expect_match(conditionMessage(e), "unique = c(", fixed = TRUE)
  }

  # A conversion of the cells of a unique column checks them, and one of another does not.
  y <- r8to_raven(x)
  as_number <- list(id = type_integer())
  expect_identical(marks(r8set_types(y, types = as_number)), c("id", "key"))
  expect_identical(marks(r8set_types(x, types = as_number)), c("id", "key"))
  twice <- Visits(id = c("1", "01"), dose = c(1, 2))
  refuses(r8set_types(twice, types = as_number))
  expect_identical(
    marks(r8to_raven(x, types = list(key = type_integer(min = 0)))),
    c("id", "key")
  )

  # The type declares `id` and not `key`.
  m <- expect_message(
    z <- r8convert(x, Plain),
    class = "r8_info_convert_replaced"
  )
  expect_match(
    conditionMessage(m),
    paste0(
      "  `id`: the mark `unique` is removed, since `",
      value_type(z),
      "` declares the column without it"
    ),
    fixed = TRUE
  )
  expect_identical(marks(z), "key")
  m <- expect_message(
    z <- r8rename(x, from = "key", to = "code"),
    class = "r8_info_convert_replaced"
  )
  expect_match(conditionMessage(m), "`code`: the mark `unique`", fixed = TRUE)
  expect_identical(marks(z), "id")
  expect_silent(r8rename(x, from = "key", to = "code", verbosity = 0L))

  # The columns that a call declares.
  types <- list(id = column(type_integer(), unique = TRUE))
  raw <- data.frame(id = c("1", "2"), dose = c(1, 2))
  expect_identical(marks(r8set_types(raw, types = types)), "id")
  raw$id <- c("1", "01")
  refuses(r8set_types(raw, types = types))
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  writeLines(c("id,dose", "1,2", "2,2"), file)
  type <- type_table(columns = c(types, list(dose = type_double())))
  expect_identical(marks(r8read_table(file, type = type, verbosity = 0L)), "id")
})

test_that("a join, a summary, a map, and a pivot keep the unique columns whose rows they hold once, and an unpivot names them", {
  marks <- function(x) {
    about <- r8columns(x)
    about$name[about$unique]
  }
  Patients <- declare_in("tbonce", {
    new_table_type(
      "Patients",
      columns = list(
        id = column(type_integer(), unique = TRUE),
        arm = type_character(),
        dose = type_double()
      )
    )
  })
  x <- Patients(id = c(3L, 1L, 2L), arm = c("a", "b", "a"), dose = c(1, 2, 3))
  y <- r8set(
    Raven(id = c(1L, 2L), code = c("p", "q")),
    unique = c(id = TRUE, code = TRUE)
  )
  joined <- function(x, y, ...) r8join(x, y, by = "id", ..., verbosity = 0L)
  expect_identical(marks(joined(x, y)), "id")
  expect_identical(
    marks(joined(x, y, relationship = "one_to_one")),
    c("id", "code")
  )
  expect_identical(
    marks(joined(x, y, relationship = "many_to_many")),
    character()
  )
  expect_identical(marks(joined(y, x)), c("id", "code"))

  # A key is unique in the result, and a computed column has no mark.
  expect_identical(marks(r8summarize(x, calcs(n = n()), by = "id")), "id")
  expect_identical(
    marks(r8summarize(x, calcs(n = n()), by = "arm")),
    character()
  )
  mapped <- r8map(y, calc(n_distinct(each())), by = "id")
  expect_identical(marks(mapped), "id")
  wide <- r8pivot(
    x,
    names_from = "arm",
    values_from = "dose",
    by = "id",
    verbosity = 0L
  )
  expect_identical(marks(wide), "id")
  # The mark holds in the result, which refuses a repeated row.
  expect_error(wide[c(1, 1), ], class = "r8_error_value_problems")

  long <- NULL
  m <- expect_message(
    long <- r8unpivot(x, "dose"),
    class = "r8_info_unique_not_kept"
  )
  expect_s3_class(m, "r8_types")
  expect_match(conditionMessage(m), "`id`", fixed = TRUE)
  expect_identical(marks(long), character())
  expect_silent(r8unpivot(x, "dose", verbosity = 0L))
})
