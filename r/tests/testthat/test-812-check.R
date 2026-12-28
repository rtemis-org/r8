# test-812-check.R
# ::R8::
# 2026- EDG rtemis.org

# r8check_file(): the report of a file.

test_that("a report has every problem of a file, and refuses nothing", {
  Type <- labs_type()
  r <- r8check_file(file_of(labs_lines), Type)
  expect_true(inherits(r, "R8::FileReport"))
  expect_true(inherits(r, "R8::Report"))
  expect_identical(r$rows, 4L)
  expect_identical(
    as.list(r8select(r$rules, c("rule", "checked", "failed", "missing"))),
    list(
      rule = c("mrn", "age", "seen", "stage", "lab", "young"),
      checked = rep(4L, 6),
      failed = c(0L, 1L, 1L, 1L, 3L, 1L),
      missing = rep(0L, 6)
    )
  )
  p <- as.list(r$problems)
  expect_identical(
    p$rule,
    c("age", "seen", "stage", "lab", "lab", "lab", "young")
  )
  expect_identical(p$row, c(3L, 2L, 4L, 2L, 3L, 4L, 3L))
  expect_identical(
    p$code,
    c("above_max", rep("unread", 5), "rule_violation")
  )
  expect_identical(
    p$found[2:4],
    c("seen = \"2024-02-30\"", "stage = \"III\"", "lab = \"<0.1\"")
  )
  expect_identical(
    p$message[2:4],
    c(
      "must be a date, such as 2024-01-31",
      "must be one of the levels",
      "must be a number"
    )
  )
  expect_identical(
    as.list(r$unread),
    list(
      column = c("seen", "stage", "lab", "lab"),
      text = c("2024-02-30", "III", "<0.1", "hemol"),
      cells = c(1L, 1L, 2L, 1L),
      first_row = c(2L, 4L, 2L, 4L)
    )
  )
  r <- r8check_file(
    file_of(labs_lines),
    Type,
    recode_in = list(lab = c("<0.1" = 0.1, "<0.2" = 0.2)),
    missing_strings_in = list(lab = "hemol")
  )
  expect_identical(
    as.list(r$recoded),
    list(
      column = c("lab", "lab"),
      text = c("<0.1", "<0.2"),
      value = c("0.1", "0.2"),
      cells = c(2L, 0L)
    )
  )
  # A missing cell of a column that has none is a problem of its own.
  expect_identical(
    as.list(r8filter(r$problems, rule(rule == "lab")))[c(
      "row",
      "code"
    )],
    list(row = 4L, code = "missing_value")
  )
})

test_that("a cell that does not read has no answer in a rule", {
  Type <- new_table_type(
    "R",
    columns = list(
      a = type_double(allow_missing = TRUE),
      b = type_double()
    ),
    rules = list(order = rule(a < b))
  )
  r <- r8check_file(file_of("a,b", "1,2", "x,3", "5,4", ",1"), Type)
  expect_identical(
    as.list(r8select(r$rules, c("rule", "failed", "missing"))),
    list(
      rule = c("a", "b", "order"),
      failed = c(1L, 0L, 1L),
      missing = c(0L, 0L, 2L)
    )
  )
})

test_that("a cell that does not read is of its column, not of a rule of its name", {
  Type <- new_table_type(
    "N",
    columns = list(a = type_double(allow_missing = TRUE), b = type_double()),
    rules = list(a = rule(b > 1))
  )
  r <- r8check_file(file_of("a,b", "1,2", "x,3", "5,1"), Type)
  expect_identical(r$rules$rule, c("a", "b", "a"))
  expect_identical(r$rules$failed, c(1L, 0L, 1L))
  expect_identical(r$problems$row, c(2L, 3L))
  expect_identical(r$problems$code, c("unread", "rule_violation"))
})

test_that("a rule named as a column keeps its problems beside the cells that do not read", {
  Type <- new_table_type(
    "K",
    columns = list(a = type_double(max = 10, allow_missing = TRUE)),
    rules = list(a = rule(!is.na(a)))
  )
  file <- file_of("a", "20", "30", "x")
  p <- r8check_file(file, Type)$problems
  expect_identical(p$row, c(1L, 2L, 3L, 3L))
  expect_identical(
    p$code,
    c("above_max", "above_max", "unread", "rule_violation")
  )
  # The limit is of the column and of the rule, each.
  p <- r8check_file(file, Type, limit = 1L)$problems
  expect_identical(p$code, c("above_max", "rule_violation"))
})

test_that("problems are limited, and counts are not", {
  Type <- new_table_type(
    "L",
    columns = list(a = type_double(), b = type_double(max = 5))
  )
  f <- file_of("a,b", rep(c("x,9", "y,1", "1,9"), 100))
  r <- r8check_file(f, Type, limit = 3)
  expect_identical(r$rules$failed, c(200L, 200L))
  expect_identical(r$problems$row, c(1L, 2L, 4L, 1L, 3L, 4L))
  expect_identical(r$unread$cells, c(100L, 100L))
  expect_identical(nrow(r8check_file(f, Type, limit = 0)$problems), 0L)
  refuses_file(
    r8check_file(f, Type, limit = -1),
    "`limit`",
    "r8_argument_error"
  )
})

test_that("a report prints what holds, what does not read, and what was recoded", {
  Type <- labs_type()
  text <- format(r8check_file(
    file_of(labs_lines),
    Type,
    recode_in = list(lab = c("<0.1" = 0.1))
  ))
  text <- paste(text, collapse = "\n")
  for (part in c(
    "Texts that do not read ($unread)",
    "lab    \"hemol\"       1 cell, first in row 4",
    "Texts that read as given values ($recoded)",
    "lab  \"<0.1\" as 0.1  2 cells"
  )) {
    expect_match(text, part, fixed = TRUE)
  }
  good <- format(r8check_file(file_of(labs_lines[1:2]), Type))
  expect_match(
    paste(good, collapse = "\n"),
    "checked: all 6 checks",
    fixed = TRUE
  )
  # Lines of another width are left out, and said.
  r <- r8check_file(file_of(labs_lines[1:2], "1,2", "3"), Type)
  expect_identical(as.list(r$lines), list(line = c(3, 4), cells = c(2L, 1L)))
  expect_match(
    paste(format(r), collapse = "\n"),
    "2 lines with another number of cells than the header are left out",
    fixed = TRUE
  )
})

test_that("a report is a value", {
  r <- r8check_file(file_of(labs_lines), labs_type())
  expect_true(r8equal(
    r8from_json(type_file_report, r8to_json(r)),
    r
  ))
})

test_that("a report and an error state no text of a sensitive column, or of any under the option", {
  # The texts of the data that `labs_lines` holds, by column.
  texts <- c(seen = "2024-02-30", stage = "III", lab = "<0.1", lab = "hemol")
  columns <- function(sensitive) {
    list(
      mrn = type_character(),
      age = type_integer(),
      seen = type_date(allow_missing = TRUE),
      stage = type_factor(c("I", "II")),
      lab = column(type_double(), sensitive = sensitive)
    )
  }
  f <- file_of(labs_lines)
  # The whole text of the report's print, of the report's members, of the
  # error, and of the print of the report that the error holds.
  stated <- function(type) {
    r <- r8check_file(f, type)
    e <- expect_error(r8read_table(f, type = type), class = "r8_value_error")
    paste(
      c(
        format(r),
        r8to_json(r),
        conditionMessage(e),
        format(e[["report"]]),
        r8to_json(e[["report"]])
      ),
      collapse = "\n"
    )
  }
  states <- function(all, text) grepl(text, all, fixed = TRUE)
  plain <- stated(type_table(columns = columns(FALSE)))
  for (text in texts) {
    expect_true(states(plain, text), info = text)
  }

  # The mark withholds its column alone.
  Type <- type_table(columns = columns(TRUE))
  marked <- stated(Type)
  expect_identical(
    vapply(texts, states, NA, all = marked),
    names(texts) != "lab",
    ignore_attr = TRUE
  )
  r <- r8check_file(f, Type)
  expect_identical(
    as.list(r$unread),
    list(
      column = c("seen", "stage", "lab"),
      text = c("2024-02-30", "III", NA),
      cells = c(1L, 1L, 3L),
      first_row = c(2L, 4L, 2L)
    )
  )
  p <- as.list(r$problems)
  expect_identical(p$found[p$columns == "lab"], rep("lab = <sensitive>", 3L))
  expect_match(
    conditionMessage(tryCatch(r8read_table(f, type = Type), error = identity)),
    "lab    texts         3 cells, first in row 2",
    fixed = TRUE
  )

  op <- options(r8.show_values = FALSE)
  on.exit(options(op), add = TRUE)
  hidden <- stated(type_table(columns = columns(FALSE)))
  for (text in c(texts, "recode_in =")) {
    expect_false(states(hidden, text), info = text)
  }
  r <- r8check_file(f, type_table(columns = columns(FALSE)))
  p <- as.list(r$problems)
  expect_identical(p$found[p$code == "unread"], rep("", 5L))
  kinds <- as.list(r$columns)
  expect_match(kinds$type[kinds$column == "stage"], "2 levels", fixed = TRUE)
  # The texts that the call gives are stated.
  r <- r8check_file(
    f,
    type_table(columns = columns(FALSE)),
    recode_in = list(lab = c("<0.1" = 0.1))
  )
  expect_identical(as.list(r$recoded)$text, "<0.1")
})
