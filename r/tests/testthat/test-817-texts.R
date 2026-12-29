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
  low <- r8filter(x, rule(crp.text == "<0.3"), verbosity = 0L)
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
      crp = type_double(allow_missing = TRUE)
    ),
    open = TRUE
  )
  y <- r8read_table(
    f,
    type = Labs,
    recode_in = list(crp = c("<0.3" = 0.15)),
    missing_strings_in = list(crp = "hemolyzed"),
    keep_text_in = "crp",
    verbosity = 0L
  )
  expect_match(class(y)[[1L]], "::Labs$")
  low <- r8filter(y, rule(crp.text == "<0.3"), verbosity = 0L)
  expect_identical(nrow(low), 37L)
  expect_identical(names(y), c("id", "crp", "crp.text", "ferritin"))
  expect_identical(r8columns(y)$of[[3L]], "crp")
  # The column of texts is data: in the hash and in equality.
  plain <- r8read_table(
    f,
    type = Labs,
    recode_in = list(crp = c("<0.3" = 0.15)),
    missing_strings_in = list(crp = "hemolyzed"),
    verbosity = 0L
  )
  expect_false(r8equal(y, plain))
  expect_identical(r8drop(y, "crp.text")$crp, plain$crp)
})

test_that("the original texts of a sensitive column are withheld with it", {
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  writeLines(c("id,crp", "1,<0.3", "2,700.5"), f)
  t <- type_table(
    columns = list(
      id = type_integer(),
      crp = column(type_double(allow_missing = TRUE), sensitive = TRUE)
    ),
    open = TRUE
  )
  Labs <- declare_in("texts", new_table_type("Labs", like = t, open = TRUE))
  marks <- c(id = FALSE, crp = TRUE, crp.text = TRUE)
  for (type in list(t, Labs)) {
    x <- r8read_table(
      f,
      type = type,
      recode_in = list(crp = c("<0.3" = 0.15)),
      keep_text_in = "crp",
      verbosity = 0L
    )
    of <- r8columns(x)
    expect_identical(of$sensitive[match(names(marks), of$name)], unname(marks))
    marked <- c(crp = FALSE, crp.text = FALSE)
    texts <- r8set(r8to_raven(x), sensitive = marked)$crp.text
    expect_identical(texts, c("<0.3", NA))
    shown <- format(x)
    expect_false(any(grepl("<0.3|0.15|700", shown)))
  }
  # The same columns, read from the texts of a table.
  raw <- data.frame(id = c("1", "2"), crp = c("<0.3", "700.5"))
  y <- r8set_types(
    raw,
    types = list(
      crp = column(type_double(allow_missing = TRUE), sensitive = TRUE)
    ),
    recode_in = list(crp = c("<0.3" = 0.15)),
    keep_text_in = "crp",
    verbosity = 0L
  )
  expect_identical(r8columns(y)$sensitive, unname(marks))
  expect_false(any(grepl("<0.3|0.15|700", format(y))))
  # A column that `x` marks stays sensitive under a type that does not.
  z <- r8set_types(
    r8set(r8to_raven(raw), sensitive = c(crp = TRUE)),
    types = list(crp = type_double(allow_missing = TRUE)),
    missing_strings_in = list(crp = "<0.3"),
    verbosity = 0L
  )
  expect_identical(r8columns(z)$sensitive, c(FALSE, TRUE))
})

test_that("r8infer() and r8set_types() withhold the texts of a column that the table marks", {
  raw <- Raven(
    id = sprintf("%d", 1:12),
    crp = c(rep("5.4", 10), "zq-pending", "<0.3"),
    site = rep(c("zq-A", "zq-B"), 6)
  )
  x <- r8set(raw, sensitive = c(crp = TRUE, site = TRUE))
  shown <- function(x) paste(format(x), collapse = "\n")
  told <- function(expr) {
    conditionMessage(expect_error(expr, class = "r8_value_error"))
  }
  cells <- "zq-|<0[.]3"
  infer <- function(x) r8infer(x, categorical_text_max_levels = 4L)
  types <- list(crp = type_double(allow_missing = TRUE))
  # The same calls state the texts of a table without a mark.
  expect_match(shown(infer(raw)), cells)
  expect_match(told(r8set_types(raw, types = types)), cells)
  r <- infer(x)
  expect_no_match(shown(r), cells)
  expect_true(all(is.na(r$unread$text)))
  expect_no_match(told(r8set_types(x, types = types)), cells)
  # What the next call takes as its argument is whole.
  expect_identical(unlist(r$types$site$levels), c("zq-A", "zq-B"))
  # The message of an inference states no text either, and the marks stay.
  m <- expect_message(
    y <- r8set_types(
      x,
      infer_types = "smart",
      recode_in = list(crp = c("<0.3" = 0.15)),
      missing_strings_in = list(crp = "zq-pending"),
      categorical_text_max_levels = 4L
    ),
    class = "r8_info_types_inferred"
  )
  expect_no_match(conditionMessage(m), "zq-[AB]")
  expect_identical(r8columns(y)$sensitive, c(FALSE, TRUE, TRUE))
})

test_that("a mark of a column extends to the column of its original texts", {
  x <- r8set(Raven(crp = 0.15, crp.text = "<0.3"), of = c(crp.text = "crp"))
  marks <- function(x) r8columns(x)$sensitive
  m <- expect_message(
    y <- r8set(x, sensitive = c(crp = TRUE)),
    class = "r8_info_texts_sensitive"
  )
  expect_match(
    conditionMessage(m),
    "`crp.text` is marked as sensitive together with `crp`",
    fixed = TRUE
  )
  expect_identical(marks(y), c(TRUE, TRUE))
  # A dry run lists both marks.
  d <- r8dry_run(r8set(x, sensitive = c(crp = TRUE)))
  expect_identical(d$facts$column, c("crp", "crp.text"))
  expect_identical(d$facts$fact, c("sensitive", "sensitive"))
  # A mark that the call states for the texts holds, without a message.
  expect_no_message(z <- r8set(x, sensitive = c(crp = TRUE, crp.text = FALSE)))
  expect_identical(marks(z), c(TRUE, FALSE))
  # The mark of the texts stays where that of the column goes.
  m <- expect_message(
    z <- r8set(y, sensitive = c(crp = FALSE)),
    class = "r8_info_texts_sensitive"
  )
  expect_match(
    conditionMessage(m),
    "`crp` is not sensitive, but `crp.text`",
    fixed = TRUE
  )
  expect_identical(marks(z), c(FALSE, TRUE))
  expect_no_message(z <- r8set(y, sensitive = c(crp = FALSE), verbosity = 0L))
  expect_identical(marks(z), c(FALSE, TRUE))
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
  # A file of nanoparquet, of the integers `id` from 1 to 4 and the texts `crp`
  # "1.2", "<0.3", "-99", and "2.5".
  f <- test_path("fixtures", "nano_labs.parquet")
  Labs <- new_table_type(
    "Labs",
    columns = list(
      id = type_integer(),
      crp = type_double(allow_missing = TRUE)
    ),
    open = TRUE
  )
  x <- r8read_table(
    f,
    type = Labs,
    recode_in = list(crp = c("<0.3" = 0.15)),
    missing_strings_in = list(crp = "-99"),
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
