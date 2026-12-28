# test-824-read-value.R
# ::R8::
# 2026- EDG rtemis.org

# `read_table_value()`, the read of a file as a value by the core: the value is the one that
# `r8read_table()` gives, and a refusal and the messages are records.

# What the binding gives of `file`, read as `...` states.
value_read <- function(file, type = NULL, ..., filter = NULL) {
  read_table_value(
    file,
    file,
    type,
    list(...),
    filter,
    10L,
    c("file", if (!is.null(type)) "Labs"),
    NULL
  )
}

codes <- function(read) {
  c(
    vapply(read[["notes"]], function(m) m[["code"]], ""),
    read[["message"]][["code"]]
  )
}

test_that("the core's read of a file gives the value of r8read_table()", {
  csv <- file_of(
    "mrn,age,seen,stage,lab",
    "a,40,2024-01-31,I,1.5",
    "b,52,NA,II,0.5",
    "c,61,2024-03-01,II,2.5"
  )
  parquet <- tempfile(fileext = ".parquet")
  tsv <- tempfile(fileext = ".tsv")
  on.exit(unlink(c(parquet, tsv, paste0(tsv, ".r8h"))), add = TRUE)
  Labs <- labs_type()
  labs <- r8read_table(csv, type = Labs, verbosity = 0L)
  r8write_table(labs, parquet, verbosity = 0L)
  r8write_table(labs, tsv, descriptor = TRUE, verbosity = 0L)
  stated <- type_table(
    columns = list(
      lab = column(type_double(min = 0), unit = "mg/L", sensitive = TRUE),
      mrn = column(type_character(), unique = TRUE)
    ),
    open = TRUE,
    rules = list(low = rule(lab < 10))
  )
  same <- function(file, type = NULL, ..., filter = NULL) {
    read <- value_read(file, type, ..., filter = filter)
    by_r <- r8read_table(
      file,
      type = type,
      ...,
      filter = filter,
      verbosity = 0L
    )
    expect_identical(read[["value"]], by_r)
    expect_true(r8equal(read[["value"]], by_r))
    expect_identical(r8rules(read[["value"]]), r8rules(by_r))
    expect_identical(r8columns(read[["value"]]), r8columns(by_r))
    expect_identical(utils::tail(codes(read), 1L), "file_read")
  }
  for (file in c(csv, parquet)) {
    same(file)
    same(file, Labs)
    same(file, stated)
    same(file, columns = c("stage", "mrn"))
    same(file, filter = rule(age > 45))
    same(file, Labs, filter = rule(age > 45))
    same(file, stated, columns = c("lab", "mrn"), filter = rule(age > 99))
  }
  same(csv, missing_strings_in = list(mrn = "b"), keep_text_in = "mrn")
  same(csv, recode_in = list(stage = c(I = "one")), infer_types = "none")
  same(tsv)
  same(tsv, columns = "age")
  same(tsv, descriptor = FALSE)
})

test_that("the core's read keeps the declaration that a descriptor holds", {
  csv <- tempfile(fileext = ".csv")
  on.exit(unlink(c(csv, paste0(csv, ".r8h"))), add = TRUE)
  Kept <- new_table_type("KeptRead", columns = list(n = type_integer()))
  r8write_table(Kept(n = 1:2), csv, descriptor = TRUE, verbosity = 0L)
  suppressMessages(new_table_type(
    "KeptRead",
    columns = list(n = type_integer(min = 0L))
  ))
  read <- value_read(csv)
  expect_identical(read[["value"]][["n"]], 1:2)
  said <- read[["message"]]
  expect_s3_class(r8update(read[["value"]]), "global::KeptRead")
  expect_match(paste(unlist(said), collapse = "\n"), "KeptRead", fixed = TRUE)
})

test_that("the core's read refuses as r8read_table() does", {
  Labs <- labs_type()
  read <- value_read(file_of(labs_lines), Labs)
  expect_identical(read[["refused"]], "cells")
  expect_identical(read[["record"]][["code"]], "cells_unread")
  expect_gt(length(read[["read"]][["unread"]][["text"]]), 0L)
  expect_null(value_read(file_of("n", "1", "a"), filter = rule(n > 1))$read)

  high <- c(labs_lines[1L], "a,130,NA,I,1")
  expect_s3_class(value_read(file_of(high), Labs), "r8_problems")
  code <- function(...) value_read(...)[["record"]][["code"]]
  expect_identical(code("no such file.csv"), "file_missing")
  f <- file_of("n", "1")
  expect_identical(code(f, columns = "m"), "unknown_column")
  expect_identical(code(f, time_zone = "Mars/Base"), "zone_unknown")
  expect_identical(
    code(
      f,
      type_table(columns = list(n = type_integer())),
      recode_in = list(n = c(a = "b"))
    ),
    "recode_of_another_type"
  )
  few <- read_table_value(f, f, NULL, list(), NULL, 10L, "file", 1)
  expect_identical(few[["record"]][["code"]], "read_memory")
})
