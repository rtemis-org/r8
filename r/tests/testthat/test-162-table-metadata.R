# test-162-table-metadata.R
# ::R8::
# 2026- EDG rtemis.org

# A table's metadata: the type of each column, stored where it differs from
# the default of the column, and the facts of each column, by position. A
# factor's levels and ordered flag, and a date-time's zone, are part of a
# column's type, so equality, the hash, `r8columns()`, `r8schema()`,
# documents, and saved files state them; any other column of a raven holds the
# default of its kind.
# spec: R8/class-system#table-metadata

raven <- function(...) r8to_raven(data.frame(...))

# An instant whose `tzone` is absent, as `structure()` and C code write it.
no_tzone <- function(x) {
  attr(x, "tzone") <- NULL
  x
}

# The JSON document of a raven of one row whose columns `cells` have the
# types `columns`, each a JSON text.
raven_json <- function(columns, cells) {
  sprintf(
    '{"$type":"R8::Raven","$types":{"R8::Raven":1},"$length":1,%s,"$columns":{%s}}',
    paste0('"', names(cells), '":', cells, collapse = ","),
    paste0('"', names(columns), '":', columns, collapse = ",")
  )
}

test_that("a factor column's type states its levels, in their order, and its flag", {
  lo_hi <- raven(f = factor(c("lo", "hi"), levels = c("lo", "hi")))
  expect_identical(r8columns(lo_hi)$type, "optional factor {\"lo\", \"hi\"}")
  expect_identical(
    format(r8schema(lo_hi))[[2L]],
    "  f: optional factor {\"lo\", \"hi\"}"
  )
  ordered <- raven(
    f = factor(c("lo", "hi"), levels = c("lo", "hi"), ordered = TRUE)
  )
  expect_match(r8columns(ordered)$type, "ordered factor", fixed = TRUE)
  others <- list(
    order = raven(f = factor(c("lo", "hi"), levels = c("hi", "lo"))),
    unused = raven(f = factor(c("lo", "hi"), levels = c("lo", "hi", "mid"))),
    ordered = ordered
  )
  for (x in others) {
    expect_identical(as.character(x$f), as.character(lo_hi$f))
    expect_false(r8equal(lo_hi, x))
    expect_false(identical(r8hash(lo_hi), r8hash(x)))
  }
  hashes <- vapply(c(list(lo_hi), others), r8hash, "")
  expect_identical(length(unique(hashes)), 4L)
  # A column of no rows has the levels of its type.
  a <- raven(f = factor(character(), levels = "a"))
  b <- raven(f = factor(character(), levels = "b"))
  expect_false(r8equal(a, b))
  expect_false(identical(r8hash(a), r8hash(b)))
  same <- raven(f = factor(c("lo", "hi"), levels = c("lo", "hi")))
  expect_true(r8equal(lo_hi, same))
  expect_identical(r8hash(lo_hi), r8hash(same))
})

test_that("a date-time column's type states its zone, or that it is unset", {
  tokyo <- raven(t = .POSIXct(1:2, tz = "Asia/Tokyo"))
  utc <- raven(t = .POSIXct(1:2, tz = "UTC"))
  unset <- raven(t = .POSIXct(1:2, tz = ""))
  absent <- raven(t = no_tzone(.POSIXct(1:2)))
  expect_identical(r8columns(tokyo)$type, "optional date-time in Asia/Tokyo")
  expect_identical(r8columns(unset)$type, "optional date-time, zone unset")
  expect_identical(r8columns(absent)$type, "optional date-time, zone unset")
  expect_false(r8equal(tokyo, utc))
  expect_false(r8equal(tokyo, unset))
  expect_identical(
    length(unique(c(r8hash(tokyo), r8hash(utc), r8hash(unset)))),
    3L
  )
  # An unset zone is one zone, written "" or left absent.
  expect_true(r8equal(unset, absent))
  expect_identical(r8hash(unset), r8hash(absent))
})

test_that("a column of another kind holds the default of its kind", {
  x <- raven(
    l = c(TRUE, NA),
    i = c(1L, NA),
    d = c(Inf, NaN),
    s = c("a", NA),
    day = as.Date(c("2026-01-01", NA))
  )
  expect_identical(
    r8columns(x)$type,
    c(
      "optional logical",
      "optional integer",
      "optional double [-Inf, Inf] or NaN",
      "optional character",
      "optional date"
    )
  )
  expect_identical(r8validate(x), x)
})

test_that("a document and a saved file keep each column's type", {
  x <- raven(
    f = factor(c("x", NA), levels = c("y", "x")),
    t = .POSIXct(c(1, NA), tz = "Asia/Tokyo"),
    d = c(Inf, NaN)
  )
  y <- r8from_json(R8::Raven, r8to_json(x))
  expect_identical(levels(y$f), c("y", "x"))
  expect_identical(attr(y$t, "tzone"), "Asia/Tokyo")
  expect_true(r8equal(x, y))
  expect_identical(r8hash(y), r8hash(x))
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  saveRDS(x, path)
  z <- readRDS(path)
  expect_true(r8equal(x, z))
  expect_identical(r8hash(z), r8hash(x))
})

test_that("a document's column type passes the checks of a declared one", {
  read <- function(columns, cells) {
    expect_error(
      r8from_json(R8::Raven, raven_json(columns, cells)),
      class = "r8_error_value_problems"
    )
  }
  e <- read(c(f = '{"kind":"factor","levels":[]}'), c(f = "[null]"))
  expect_identical(e[["problems"]][["code"]], "factor_no_levels")
  e <- read(c(f = '{"kind":"factor","levels":["a","a"]}'), c(f = '["a"]'))
  expect_identical(e[["problems"]][["code"]], "duplicate_level")
  e <- read(
    c(t = '{"kind":"posixct","zone":"Asia/Tokio"}'),
    c(t = '["2026-01-01T00:00:00.000000Z"]')
  )
  expect_identical(e[["problems"]][["code"]], "zone_unknown")
  expect_match(conditionMessage(e), "Asia/Tokyo", fixed = TRUE)
  # The problem names the column whose listed type fails.
  expect_match(conditionMessage(e), "`t` [zone_unknown]", fixed = TRUE)
  e <- read(c(v = '{"kind":"vec","element":{"kind":"double"}}'), c(v = "[1]"))
  expect_identical(e[["problems"]][["code"]], "column_type")
  expect_match(conditionMessage(e), "`v` [column_type]", fixed = TRUE)
  e <- read(c(f = '{"kind":"factor","levels":["lo"]}'), c(f = '["hi"]'))
  expect_identical(e[["problems"]][["code"]], "not_a_level")
  ok <- r8from_json(
    R8::Raven,
    raven_json(c(f = '{"kind":"factor","levels":["lo","hi"]}'), c(f = '["hi"]'))
  )
  expect_identical(ok$f, factor("hi", levels = c("lo", "hi")))
})

test_that("the facts of a column follow it by its position", {
  r <- r8annotate(
    Raven(a = 1:2, b = 3:4, c = 5:6),
    unit = c(a = "s", c = "m"),
    description = c(b = "B")
  )
  expect_identical(r8columns(r)$unit, c("s", NA, "m"))
  s <- r8select(r, c("c", "a", "b"))
  expect_identical(r8columns(s)$unit, c("m", "s", NA))
  expect_identical(r8columns(s)$description, c(NA, NA, "B"))
  expect_identical(r8columns(r8drop(r, "a"))$unit, c(NA, "m"))
  expect_identical(r8columns(r[2:1, ])$unit, c("s", NA, "m"))
})
