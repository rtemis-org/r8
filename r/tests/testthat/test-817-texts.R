# test-817-texts.R
# ::R8::
# 2026- EDG rtemis.org

# The original texts of the cells that did not read as written: `keep_text_in`.

labs_limits <- function(env = parent.frame()) {
  crp <- c(
    rep("1.2", 200L),
    rep("<0.3", 37L),
    rep("hemolyzed", 3L),
    rep("", 10L)
  )
  file_of(
    "id,crp,ferritin",
    paste(seq_along(crp), crp, "40", sep = ","),
    env = env
  )
}

test_that("the 37 cells of <0.3 are found by their texts after a read", {
  f <- labs_limits()
  # A smart read with limits.
  x <- r8read_table(
    f,
    infer_types = "smart",
    limits = limits(below = 0.5),
    keep_text_in = "crp",
    verbosity = 0L
  )
  expect_identical(names(x), c("id", "crp", "crp.text", "ferritin"))
  expect_identical(r8columns(x)$of, c(NA, NA, "crp", NA))
  low <- r8filter(x, rule(crp.text == "<0.3"))
  expect_identical(nrow(low), 37L)
  expect_identical(unique(low$crp), 0.15)
  # A cell that read as written, and an empty one, have no text.
  expect_identical(x$crp.text[c(1L, 250L)], c(NA_character_, NA))
  expect_identical(x$crp.text[[238L]], "hemolyzed")
  # A declared column with recode_in.
  Labs <- new_table_type(
    "Labs",
    columns = list(
      id = type_integer(),
      crp = type_double(na = TRUE)
    ),
    open = TRUE
  )
  y <- r8read_table(
    f,
    type = Labs,
    recode_in = list(crp = c("<0.3" = 0.15)),
    na_strings_in = list(crp = "hemolyzed"),
    keep_text_in = "crp",
    verbosity = 0L
  )
  expect_match(class(y)[[1L]], "::Labs$")
  expect_identical(nrow(r8filter(y, rule(crp.text == "<0.3"))), 37L)
  expect_identical(names(y), c("id", "crp", "crp.text", "ferritin"))
  expect_identical(r8columns(y)$of[[3L]], "crp")
  # The column of texts is data: in the hash and in equality.
  plain <- r8read_table(
    f,
    type = Labs,
    recode_in = list(crp = c("<0.3" = 0.15)),
    na_strings_in = list(crp = "hemolyzed"),
    verbosity = 0L
  )
  expect_false(r8equal(y, plain))
  expect_identical(r8drop(y, "crp.text")$crp, plain$crp)
})

test_that("keep_text_in names columns of the file", {
  f <- labs_limits()
  bad <- function(expr, text) refuses_file(expr, text, "r8_argument_error")
  refuses_file(
    r8read_table(f, keep_text_in = "nope"),
    "`nope` is not a column of the table.",
    "r8_error_unknown_column"
  )
  bad(r8read_table(f, keep_text_in = c("crp", "crp")), "names `crp` twice")
  bad(
    r8read_table(f, keep_text_in = 1),
    "`keep_text_in` must be a character vector, not a numeric vector."
  )
  bad(
    r8read_table(f, keep_text_in = NA_character_),
    "`keep_text_in` has an invalid value."
  )
  g <- file_of("crp,crp.text", "1,a")
  bad(
    r8read_table(g, keep_text_in = "crp"),
    "`keep_text_in` names `crp.text`, a column of the table."
  )
  Closed <- new_table_type(
    "Closed",
    columns = list(
      id = type_integer(),
      crp = type_character(),
      ferritin = type_integer()
    )
  )
  bad(
    r8read_table(f, type = Closed, keep_text_in = "crp"),
    "a closed table type"
  )
  # NULL keeps none, at no cost.
  expect_identical(
    names(r8read_table(f, verbosity = 0L)),
    c("id", "crp", "ferritin")
  )
})

test_that("a Parquet file keeps the texts of its cells", {
  skip_if_not_installed("nanoparquet")
  write <- getExportedValue("nanoparquet", "write_parquet")
  f <- tempfile(fileext = ".parquet")
  on.exit(unlink(f))
  write(
    data.frame(id = 1:4, crp = c("1.2", "<0.3", "-99", "2.5")),
    f
  )
  Labs <- new_table_type(
    "Labs",
    columns = list(
      id = type_integer(),
      crp = type_double(na = TRUE)
    ),
    open = TRUE
  )
  x <- r8read_table(
    f,
    type = Labs,
    recode_in = list(crp = c("<0.3" = 0.15)),
    na_strings_in = list(crp = "-99"),
    keep_text_in = "crp",
    verbosity = 0L
  )
  expect_identical(x$crp, c(1.2, 0.15, NA, 2.5))
  expect_identical(x$crp.text, c(NA, "<0.3", "-99", NA))
})

test_that("r8set_types keeps the original texts of a table in memory", {
  raw <- data.frame(
    id = 1:12,
    crp = c(rep("1.2", 10L), "<0.3", "pending"),
    stringsAsFactors = FALSE
  )
  x <- r8set_types(
    raw,
    infer_types = "smart",
    limits = limits(below = 0.5),
    keep_text_in = "crp",
    verbosity = 0L
  )
  expect_identical(names(x), c("id", "crp", "crp.text"))
  expect_identical(x$crp.text[11:12], c("<0.3", "pending"))
  expect_identical(r8columns(x)$of, c(NA, NA, "crp"))
  raw$crp.text <- "a"
  refuses_file(
    r8set_types(raw, infer_types = "smart", keep_text_in = "crp"),
    "`keep_text_in` names `crp.text`, a column of the table.",
    "r8_error_column_exists"
  )
  refuses_file(
    r8set_types(raw, keep_text_in = "id"),
    "`keep_text_in` names `id`, which is not a column that is read.",
    "r8_error_column_not_read"
  )
})
