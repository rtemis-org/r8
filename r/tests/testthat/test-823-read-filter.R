# test-823-read-filter.R
# ::R8::
# 2026- EDG rtemis.org

# `r8read_table(filter = )` reads the rows of a file where a rule is true: the value that
# r8filter() gives of the whole table, of a CSV and of a Parquet file.

# The CSV file of `lines`, and the Parquet file of its columns, which are read as `...`
# states.
both <- function(lines, ..., env = parent.frame()) {
  csv <- file_of(lines, env = env)
  parquet <- tempfile(fileext = ".parquet")
  do.call(on.exit, list(call("unlink", parquet), add = TRUE), envir = env)
  r8write_table(r8read_table(csv, ..., verbosity = 0L), parquet, verbosity = 0L)
  c(csv, parquet)
}

test_that("`filter` reads the rows of a condition, as r8filter() keeps them", {
  lines <- c("id,site,age", "1,a,40", "2,b,NA", "3,b,70", "4,c,66")
  csv <- file_of(lines)
  parquet <- tempfile(fileext = ".parquet")
  on.exit(unlink(parquet), add = TRUE)
  whole <- r8read_table(csv, verbosity = 0L)
  r8write_table(whole, parquet, verbosity = 0L)
  above <- rule((age > 65) %??% FALSE)
  kept <- r8filter(whole, above)
  for (file in c(csv, parquet)) {
    read <- function(...) r8read_table(file, ..., verbosity = 0L)
    expect_identical(read(filter = above), kept)
    # The rule reads a column that `columns` leaves out.
    expect_identical(
      read(columns = "id", filter = above),
      r8select(kept, "id", verbosity = 0L)
    )
    expect_identical(
      nrow(as.data.frame(read(filter = rule((age > 99) %??% FALSE)))),
      0L
    )
    expect_identical(read(filter = rule(age > 1 || is.na(age))), whole)
    said <- testthat::capture_messages(
      r8read_table(file, filter = above, verbosity = 1L)
    )
    said <- paste(said, collapse = "")
    expect_match(said, "`filter` kept 2 of 4 rows.", fixed = TRUE)
    refuses_file(
      read(filter = rule(age > 65)),
      "`age > 65` is missing in 1 of 4 rows, row 2, because `age`",
      "r8_error_condition_missing"
    )
    refuses_file(
      read(filter = rule(agee > 65)),
      "The table has no column `agee`",
      "r8_error_expression_problems"
    )
    refuses_file(
      read(filter = "age > 65"),
      "`filter` must be",
      "r8_argument_error"
    )
    refuses_file(
      read(filter = rule(age > 65, when = id > 1)),
      "when",
      "r8_error_expression_problems"
    )
  }
})

test_that("a cell of a row that `filter` leaves out is not checked", {
  ids <- type_table(columns = list(id = type_integer(), age = type_integer()))
  for (f in both(c("id,age", "1,40", "x,50", "3,70"), infer_types = "none")) {
    refuses_file(r8read_table(f, type = ids, verbosity = 0L), "row 2")
    x <- r8read_table(f, type = ids, filter = rule(age > 60), verbosity = 0L)
    expect_identical(as.list(x), list(id = 3L, age = 70L))
    # A cell of a row kept is, and so is every cell that the rule reads.
    for (condition in list(rule(age > 45), rule(id > 2))) {
      e <- refuses_file(
        r8read_table(f, type = ids, filter = condition, verbosity = 0L),
        "row 2"
      )
      expect_null(e[["report"]])
    }
  }
})

test_that("`filter` gives a value of a declared type, as r8filter() does", {
  lines <- c(
    "mrn,age,seen,stage,lab",
    "a,40,2024-01-31,I,1.5",
    "b,52,,II,0.2",
    "c,61,2024-03-01,I,2.5"
  )
  Labs <- labs_type()
  for (f in both(lines)) {
    whole <- r8read_table(f, type = Labs, verbosity = 0L)
    # A unique column, a date with a missing cell, a level, and no row.
    conditions <- list(
      rule(mrn == "b"),
      rule(is.na(seen)),
      rule(stage == "I"),
      rule(lab > 9)
    )
    for (condition in conditions) {
      expect_identical(
        r8read_table(f, type = Labs, filter = condition, verbosity = 0L),
        r8filter(whole, condition, verbosity = 0L)
      )
    }
  }
})

test_that("a cell that a type refuses is named by its row of the file under `filter`", {
  lines <- c(
    "mrn,age,lab",
    "a,40,1.5",
    "b,52,0.2",
    "a,61,2.5",
    "d,130,3",
    "e,50,-1"
  )
  columns <- list(
    mrn = column(type_character(), unique = TRUE),
    age = type_integer(max = 120L),
    lab = type_double(min = 0)
  )
  types <- list(
    new_table_type("FilterLabs", columns = columns),
    type_table(columns = columns)
  )
  # What each condition keeps, and the row of the file that the type refuses.
  refused <- list(
    list(rule(age != 52 && age < 70 && lab > 0), "`mrn`: ", "at row 3 "),
    list(rule(age > 100), "`age`: ", "at row 4 "),
    list(rule(lab < 0), "`lab`: ", "at row 5 ")
  )
  for (f in both(lines)) {
    for (type in types) {
      for (one in refused) {
        e <- refuses_file(
          r8read_table(f, type = type, filter = one[[1L]], verbosity = 0L),
          one[[2L]]
        )
        expect_match(conditionMessage(e), one[[3L]], fixed = TRUE)
        expect_null(e[["report"]])
      }
    }
  }
})

test_that("a rule of a type is checked in the rows that `filter` keeps", {
  Old <- new_table_type(
    "FilterOld",
    columns = list(id = type_integer(), age = type_integer()),
    rules = list(young = rule(age < 100))
  )
  for (f in both(c("id,age", "1,40", "2,50", "3,110"))) {
    x <- r8read_table(f, type = Old, filter = rule(id < 3), verbosity = 0L)
    expect_identical(x$age, c(40L, 50L))
    refuses_file(
      r8read_table(f, type = Old, filter = rule(id > 1), verbosity = 0L),
      "row 3"
    )
  }
})

test_that("`filter` over a sensitive column states none of its cells", {
  Marked <- type_table(
    columns = list(
      id = type_integer(),
      crp = column(type_double(allow_missing = TRUE), sensitive = TRUE)
    )
  )
  for (f in both(c("id,crp", "1,1.5", "2,", "3,731.25"))) {
    whole <- r8read_table(f, type = Marked, verbosity = 0L)
    said <- testthat::capture_messages(
      x <- r8read_table(f, type = Marked, filter = rule((crp > 2) %??% FALSE))
    )
    expect_identical(x, r8filter(whole, rule((crp > 2) %??% FALSE)))
    e <- refuses_file(
      r8read_table(f, type = Marked, filter = rule(crp > 2)),
      "is missing in 1 of 3 rows",
      "r8_error_condition_missing"
    )
    expect_no_match(without_random(conditionMessage(e)), "731", fixed = TRUE)
    expect_no_match(without_random(said), "731", fixed = TRUE)
  }
  for (f in both(
    c("id,crp", "1,1.5", "2,low-731", "3,2"),
    infer_types = "none"
  )) {
    e <- refuses_file(
      r8read_table(f, type = Marked, filter = rule(crp > 2), verbosity = 0L),
      "row 2"
    )
    expect_no_match(without_random(conditionMessage(e)), "731", fixed = TRUE)
  }
})

test_that("a condition without a value in a row is refused as r8filter() refuses it", {
  for (f in both(c("id,age", "1,40", "2,50", "3,70"))) {
    condition <- rule(as_integer(6 / (id - 3)) > 0)
    whole <- r8read_table(f, verbosity = 0L)
    e <- expect_error(
      r8read_table(f, filter = condition, verbosity = 0L),
      class = "r8_error_expression_no_value"
    )
    by_filter <- expect_error(r8filter(whole, condition, verbosity = 0L))
    first <- function(e) {
      strsplit(conditionMessage(e), "\n", fixed = TRUE)[[1L]][[1L]]
    }
    expect_identical(first(e), first(by_filter))
  }
})

test_that("`filter` reads the original texts of a column, and signals nothing at verbosity 0", {
  for (f in both(c("id,age", "1,40", "2,NA", "3,70"))) {
    of <- function(...) {
      r8read_table(f, keep_text_in = "age", ..., verbosity = 0L)
    }
    condition <- rule((age.text == "70") %??% FALSE)
    expect_identical(
      of(filter = condition),
      r8filter(of(), condition, verbosity = 0L)
    )
    expect_no_condition(of(filter = rule((age > 65) %??% FALSE)))
  }
})

test_that("a read by `filter` is refused past the memory limit", {
  for (f in both(c("id,age", "1,40", "2,50"))) {
    with_opts(
      list(r8.memory_limit = 1),
      expect_error(
        r8read_table(f, filter = rule(age > 45), verbosity = 0L),
        class = "r8_error_read_memory"
      )
    )
  }
})

test_that("`filter` reads some rows of a table that a descriptor describes", {
  Visits <- new_table_type(
    "FilterVisits",
    columns = list(
      id = column(type_integer(), unique = TRUE),
      site = type_factor_open(),
      seen = type_posixct_open(allow_missing = TRUE)
    )
  )
  x <- Visits(
    id = 1:3,
    site = factor(c("a", "b", "b"), levels = c("b", "a")),
    seen = as.POSIXct(c("2024-01-01", NA, "2024-01-03"), tz = "Asia/Tokyo")
  )
  for (ext in c(".csv", ".parquet")) {
    f <- tempfile(fileext = ext)
    r8write_table(x, f, descriptor = TRUE, verbosity = 0L)
    y <- r8read_table(f, filter = rule(site == "b"), verbosity = 0L)
    expect_identical(y, r8filter(x, rule(site == "b"), verbosity = 0L))
    y <- r8read_table(
      f,
      columns = "seen",
      filter = rule(id > 2),
      verbosity = 0L
    )
    expect_identical(y$seen, x$seen[3L])
    # A condition that keeps every row leaves the digests to check.
    expect_identical(r8read_table(f, filter = rule(id > 0), verbosity = 0L), x)
    said <- testthat::capture_messages(r8read_table(f, filter = rule(id > 2)))
    expect_match(
      paste(said, collapse = ""),
      "did not check whether the cells changed",
      fixed = TRUE
    )
    # No row, with the levels and the zone that the descriptor states.
    none <- rule(id > 9)
    expect_identical(
      r8read_table(f, filter = none, verbosity = 0L),
      r8filter(x, none, verbosity = 0L)
    )
    unlink(c(f, paste0(f, ".r8h")))
  }
})

test_that("a file of other rows than its descriptor states is refused under `filter`", {
  x <- r8to_raven(data.frame(id = 1:3, age = c(40L, 50L, 70L)))
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(c(f, paste0(f, ".r8h"))), add = TRUE)
  r8write_table(x, f, descriptor = TRUE, verbosity = 0L)
  of <- function(...) r8read_table(f, ..., verbosity = 0L)
  lines <- readLines(f)
  # A cell of a row left out that changed: a whole read alone compares every cell.
  writeLines(sub("40", "41", lines, fixed = TRUE), f)
  expect_error(of(), class = "r8_file_error")
  expect_identical(of(filter = rule(id > 2))$age, 70L)
  writeLines(c(lines, lines[[4L]]), f)
  expect_error(of(filter = rule(id > 2)), class = "r8_file_error")
})
