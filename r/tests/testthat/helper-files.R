# helper-files.R
# ::R8::
# 2026- EDG rtemis.org

# A file of lines, removed with the test.
file_of <- function(..., ext = ".csv", env = parent.frame()) {
  file <- tempfile(fileext = ext)
  con <- file(file, "wb")
  writeLines(enc2utf8(c(...)), con, useBytes = TRUE)
  close(con)
  do.call(on.exit, list(call("unlink", file), add = TRUE), envir = env)
  file
}

# The text of the line of a read without the time of the read, which the line
# states from 0.2 s: on a machine in use, a read of a small file takes that long.
untimed <- function(text) {
  sub(", in [0-9.]+ m?s(?=\\.)", "", text, perl = TRUE)
}

labs_type <- function() {
  new_table_type(
    "Labs",
    columns = list(
      mrn = column(type_character(), unique = TRUE),
      age = type_integer(min = 0L, max = 120L),
      seen = type_date(allow_missing = TRUE),
      stage = type_factor(c("I", "II")),
      lab = type_double(min = 0)
    ),
    rules = list(young = rule(age < 100))
  )
}

labs_lines <- c(
  "mrn,age,seen,stage,lab",
  "00123,40,2024-01-31,I,1.5",
  "00456,52,2024-02-30,II,<0.1",
  "00789,130,,II,<0.1",
  "00790,61,NA,III,hemol"
)

refuses_file <- function(expr, text, class = "r8_value_error") {
  testthat::expect_error(expr, text, fixed = TRUE, class = class)
}

# `text` without its random parts, the identifier of a sensitive column and the
# names of temporary files, whose digits can match those of a cell by chance.
without_random <- function(text) {
  text <- gsub("<sensitive> [0-9a-f]{8}", "<sensitive>", text)
  gsub("Rtmp[[:alnum:]]{6}|file[0-9a-f]{6,}", "", text)
}

# Two field types are the same type: R8 writes them alike.
same_type <- function(actual, expected) {
  expect_identical(format(actual), format(expected))
}
