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
  expect_identical(r8columns(lo_hi)$type, "factor {\"lo\", \"hi\"} or NA")
  expect_identical(
    format(r8schema(lo_hi))[[2L]],
    "  f: factor {\"lo\", \"hi\"} or NA"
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
  tokyo <- raven(t = .POSIXct(c(1, 2), tz = "Asia/Tokyo"))
  utc <- raven(t = .POSIXct(c(1, 2), tz = "UTC"))
  unset <- raven(t = .POSIXct(c(1, 2), tz = ""))
  absent <- raven(t = no_tzone(.POSIXct(c(1, 2))))
  expect_identical(r8columns(tokyo)$type, "date-time in Asia/Tokyo or NA")
  expect_identical(r8columns(unset)$type, "date-time or NA, zone unset")
  expect_identical(r8columns(absent)$type, "date-time or NA, zone unset")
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

test_that("the hash of a table is the same on one thread and on two", {
  # More cells than the call shares among its threads, 2^20, in blocks of
  # 65,536 cells, the last one partial, with missing cells.
  n <- 2^19 + 3L
  d <- seq_len(n) / 7
  d[c(1L, n)] <- NA
  x <- raven(
    d = d,
    i = seq_len(n),
    f = factor(rep_len(c("lo", "hi", NA), n), levels = c("lo", "hi")),
    t = .POSIXct(as.double(seq_len(n)), tz = "UTC")
  )
  on_threads <- function(k) {
    op <- options(r8.n_threads = k)
    on.exit(options(op))
    r8hash(x)
  }
  one <- on_threads(1L)
  expect_identical(on_threads(2L), one)
  # A cell of the last block changes the hash.
  x$d[[n - 1L]] <- 0
  expect_false(identical(on_threads(2L), one))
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
      "logical or NA",
      "integer or NA",
      "double [-Inf, Inf], NaN, or NA",
      "character or NA",
      "date or NA"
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
  r <- r8set(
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

test_that("R's own column types are the types of a column given none", {
  d <- data.frame(
    l = c(TRUE, NA),
    i = c(1L, NA),
    x = c(Inf, NA),
    s = c("a", NA),
    day = as.Date(c("2026-01-01", NA))
  )
  own <- list(
    l = type_r_logical(),
    i = type_r_integer(),
    x = type_r_double(),
    s = type_r_character(),
    day = type_r_date()
  )
  expect_identical(
    vapply(own, function(t) format(t), ""),
    c(
      l = "<r8 field type> logical or NA",
      i = "<r8 field type> integer or NA",
      x = "<r8 field type> double [-Inf, Inf], NaN, or NA",
      s = "<r8 field type> character or NA",
      day = "<r8 field type> date or NA"
    )
  )
  # A column given R's own type stores no type: the value, its hash, and its
  # saved state are those of the raven given no type.
  given <- r8to_raven(d, types = own)
  plain <- r8to_raven(d)
  expect_true(r8equal(given, plain))
  expect_identical(r8hash(given), r8hash(plain))
  expect_identical(serialize(given, NULL), serialize(plain, NULL))
  expect_identical(r8columns(given), r8columns(plain))
  # R's double admits a missing value; the IR's double does not.
  expect_error(
    r8to_raven(d, types = list(x = type_double(infinite = TRUE))),
    class = "r8_error_value_problems"
  )
  # A raven's column refuses a non-finite value only under a type given in
  # `types`, so the closing names the flag in that type and keeps its other
  # parts; a declared column's refusal names no `types`.
  e <- expect_error(
    r8to_raven(
      data.frame(x = c(1, Inf), y = c(NaN, 2)),
      types = list(x = type_double(na = TRUE), y = type_double(min = 0))
    ),
    class = "r8_error_value_problems"
  )
  expect_match(
    conditionMessage(e),
    "`infinite = TRUE` in the type of `x` and `nan = TRUE` in the type of `y` in `types` admits these values",
    fixed = TRUE
  )
  Finite <- declare_in("meta9", {
    new_table_type("Finite", columns = list(x = type_double()))
  })
  e <- expect_error(Finite(x = c(1, Inf)), class = "r8_error_value_problems")
  expect_no_match(conditionMessage(e), "types", fixed = TRUE)
})

test_that("a document that lists a column's default type stores none", {
  doc <- raven_json(
    c(
      x = '{"kind":"option","inner":{"kind":"double","infinite":true,"nan":true}}'
    ),
    c(x = "[1.5]")
  )
  read <- r8from_json(R8::Raven, doc)
  plain <- Raven(x = 1.5)
  expect_identical(serialize(read, NULL), serialize(plain, NULL))
  expect_identical(r8hash(read), r8hash(plain))
  # A listed type that says less is stored, and the document writes it.
  doc <- raven_json(
    c(x = '{"kind":"option","inner":{"kind":"double"}}'),
    c(x = "[1.5]")
  )
  read <- r8from_json(R8::Raven, doc)
  expect_identical(r8columns(read)$type, "double or NA")
  expect_match(
    r8to_json(read),
    '"$columns":{"x":{"kind":"option","inner":{"kind":"double"}}}',
    fixed = TRUE
  )
})

test_that("a column given a type keeps it through the operations on rows and columns", {
  d <- data.frame(ratio = c(0.5, NA, 0.25), n = c(3, 4, 5))
  x <- r8to_raven(d, types = list(ratio = type_double(na = TRUE)))
  r_double <- "double [-Inf, Inf], NaN, or NA"
  expect_identical(r8columns(x)$type, c("double or NA", r_double))
  kept <- list(
    filter = x[c(TRUE, FALSE, TRUE), ],
    sort = r8sort(x, "n", descending = "n"),
    select = r8select(x, c("n", "ratio")),
    drop = r8drop(x, "n"),
    head = head(x, 2L)
  )
  for (k in names(kept)) {
    ty <- r8columns(kept[[k]])
    expect_identical(ty$type[ty$name == "ratio"], "double or NA", info = k)
  }
  renamed <- r8rename(x, "ratio", "share")
  expect_identical(r8columns(renamed)$type, c("double or NA", r_double))
  # A new column takes the type of its vector; a replaced column keeps its
  # type.
  added <- r8set(x, list(half = calc(n / 2)))
  expect_identical(
    r8columns(added)$type,
    c("double or NA", r_double, r_double)
  )
  replaced <- r8set(x, list(ratio = c(1, 2, 3)))
  expect_identical(r8columns(replaced)$type[[1L]], "double or NA")
  # A raven of a raven keeps its types.
  expect_true(r8equal(r8to_raven(x), x))
  # Its cells are checked against the type.
  expect_error(
    r8to_raven(
      data.frame(ratio = c(0.5, Inf)),
      types = list(ratio = type_double(na = TRUE))
    ),
    class = "r8_error_value_problems"
  )
  # A type given for a column admits its numbers in the other storage, which
  # the raven stores in the type's.
  expect_identical(
    r8to_raven(data.frame(x = c(1, 2)), types = list(x = type_integer()))$x,
    1:2
  )
  e <- tryCatch(
    r8to_raven(
      data.frame(x = c(TRUE, FALSE)),
      types = list(x = type_integer())
    ),
    error = identity
  )
  expect_identical(e[["problems"]][["code"]], "column_type")
  expect_match(
    conditionMessage(e),
    "must hold logicals, as the column does, not integers",
    fixed = TRUE
  )
})

test_that("an open column holds the open type, and its vector holds its levels or its zone", {
  d <- data.frame(
    grade = factor(c("b", "a"), levels = c("b", "a")),
    seen = .POSIXct(c(0, 3600), tz = "Asia/Tokyo")
  )
  open <- list(
    grade = type_factor_open(na = TRUE),
    seen = type_posixct_open(na = TRUE)
  )
  x <- r8to_raven(d, types = open)
  expect_identical(
    r8columns(x)$type,
    c("factor of any levels or NA", "date-time in any zone or NA")
  )
  expect_identical(levels(x$grade), c("b", "a"))
  expect_identical(attr(x$seen, "tzone"), "Asia/Tokyo")
  # The open type differs from the type of the vector.
  fixed <- r8to_raven(d)
  expect_false(r8equal(x, fixed))
  expect_false(identical(r8hash(x), r8hash(fixed)))
  # An open date-time compares and hashes as instants, without its zone.
  utc <- r8to_raven(
    data.frame(grade = d$grade, seen = .POSIXct(c(0, 3600), tz = "UTC")),
    types = open
  )
  expect_true(r8equal(x, utc))
  expect_identical(r8hash(x), r8hash(utc))
  # A document writes an open factor's levels with its codes; it and a saved
  # file read back the open types.
  expect_match(
    r8to_json(x),
    '"grade":{"levels":["b","a"],"codes":[1,2]}',
    fixed = TRUE
  )
  back <- r8from_json(R8::Raven, r8to_json(x))
  expect_true(r8equal(back, x))
  expect_identical(r8columns(back)$type, r8columns(x)$type)
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  saveRDS(x, path)
  saved <- readRDS(path)
  expect_identical(r8columns(saved)$type, r8columns(x)$type)
  expect_identical(attr(saved$seen, "tzone"), "Asia/Tokyo")
  expect_identical(r8hash(saved), r8hash(x))
  # A bind combines the levels of an open factor; zones that differ are
  # refused, as for a stated zone.
  more <- r8to_raven(
    data.frame(grade = factor("c"), seen = .POSIXct(0, tz = "Asia/Tokyo")),
    types = open
  )
  both <- rbind(x, more)
  expect_identical(levels(both$grade), c("b", "a", "c"))
  expect_identical(r8columns(both)$type, r8columns(x)$type)
  expect_error(rbind(x, utc), class = "r8_error_bind_column")
  expect_error(rbind(x, fixed), class = "r8_error_bind_column")
})

test_that("a saved table whose vectors state another type is refused at the read, and r8validate() checks its cells", {
  x <- r8to_raven(
    data.frame(
      a = c(1.5, 2.5),
      grade = factor(c("lo", "hi"), levels = c("lo", "hi")),
      seen = .POSIXct(c(0, 3600), tz = "UTC")
    ),
    types = list(a = type_double(min = 0)),
    rules = list(rule(a < 10, id = "SMALL"))
  )
  text <- rawToChar(serialize(x, NULL, ascii = TRUE))
  edited <- function(from, to) {
    out <- sub(from, to, text, fixed = TRUE)
    expect_false(identical(out, text))
    unserialize(charToRaw(out))
  }
  expect_true(r8equal(unserialize(charToRaw(text)), x))
  # A factor's levels and a date-time's zone are part of the column's type,
  # which the read compares with the vector's attributes.
  expect_error(
    edited("\n2\nlo\n", "\n2\nLO\n"),
    "Column `grade` has the level \"LO\" at position 1, where its type has \"lo\"",
    fixed = TRUE
  )
  expect_error(
    edited("\n3\nUTC\n", "\n3\nEST\n"),
    paste0(
      "Column `seen` holds date-times in the zone \"EST\", ",
      "and its type is a date-time in the zone \"UTC\""
    ),
    fixed = TRUE
  )
  expect_error(
    edited("\n6\nfactor\n", "\n6\nfactro\n"),
    "Column `grade` holds an object that is not a column vector, and its type is a factor",
    fixed = TRUE
  )
  # The cells are not read: r8validate() checks them against the stored types
  # and the rules.
  cells <- edited("\n14\n2\n1.5\n2.5\n", "\n14\n2\n-1.5\n2.5\n")
  expect_identical(cells$a, c(-1.5, 2.5))
  expect_error(r8validate(cells), class = "r8_value_error")
  ruled <- edited("\n14\n2\n1.5\n2.5\n", "\n14\n2\n1.5\n25\n")
  expect_error(r8validate(ruled), "rule `SMALL`", fixed = TRUE)
})

# The text of `x` as serialize() writes it, with `from` replaced by `to`, read
# as a value.
read_edited <- function(x, from, to) {
  text <- rawToChar(serialize(x, NULL, ascii = TRUE))
  out <- sub(from, to, text, fixed = TRUE)
  expect_false(identical(out, text))
  unserialize(charToRaw(out))
}

test_that("a saved table of a declared type is refused at the read where a column differs from its declaration", {
  two <- c("lo", "hi")
  Graded <- declare_in("tm162", {
    new_table_type(
      "Graded",
      columns = list(
        grade = type_factor(two),
        seen = type_posixct(zone = "UTC")
      )
    )
  })
  x <- r8convert(
    data.frame(
      grade = factor("lo", two),
      seen = .POSIXct(0, tz = "UTC")
    ),
    Graded
  )
  expect_true(r8equal(unserialize(serialize(x, NULL)), x))
  e <- expect_error(
    read_edited(x, "\n2\nhi\n", "\n2\nHI\n"),
    "Column `grade` has the level \"HI\" at position 2, where its type has \"hi\"",
    fixed = TRUE,
    class = "r8_error_object_altered"
  )
  # The level of the type and the level of the column are fields of the error,
  # which its message states in one sentence.
  expect_identical(e[["expected"]], "the level \"hi\"")
  expect_identical(e[["received"]][["text"]], "HI")
  expect_no_match(conditionMessage(e), "Expected:|Received:")
  expect_error(
    read_edited(x, "\n3\nUTC\n", "\n3\nEST\n"),
    "Column `seen` holds date-times in the zone \"EST\"",
    fixed = TRUE
  )
})

test_that("a saved table that is refused at the read states no level that is withheld", {
  two <- c("lo", "hi")
  Marked <- declare_in("tm162", {
    new_table_type(
      "Marked",
      columns = list(grade = column(type_factor(two), sensitive = TRUE)),
      open = TRUE
    )
  })
  d <- data.frame(grade = factor("lo", two))
  why <- paste(
    "Column `grade` holds a factor of 2 levels, and its type is a",
    "factor of 2 levels; the first that differs is at position 2"
  )
  withheld <- function(x) {
    e <- expect_error(
      read_edited(x, "\n2\nhi\n", "\n2\nHI\n"),
      why,
      fixed = TRUE
    )
    expect_no_match(conditionMessage(e), "\"(lo|hi|HI)\"")
  }
  # A column that its type marks, in a table of its type alone and in one that
  # stores the type of an extra column.
  withheld(r8convert(d, Marked))
  withheld(r8convert(cbind(d, extra = factor("u", c("u", "v"))), Marked))
  local({
    old <- options(r8.show_values = FALSE)
    on.exit(options(old))
    withheld(r8to_raven(d))
  })
})

test_that(".column_types() states why bytes are no record of column types", {
  # The reader of table files gives the column types that it decides as a
  # record; the tests of files read valid records.
  expect_error(
    .column_types(charToRaw("R8K")),
    "the bytes are not the record of an R8 table's column types",
    fixed = TRUE,
    class = "r8_error_record_format"
  )
  # Column types of another format, or written by rtemis-r8 of another major
  # or minor version, come from a package built against another rtemis-r8.
  e <- expect_error(
    .column_types(as.raw(c(0x52, 0x38, 0x4b, 0x00, 0x02, 0x00, 0x00, 0x00))),
    "the column types have record format 2",
    fixed = TRUE,
    class = "r8_error_record_format"
  )
  expect_s3_class(e, "r8_file_error")
  expect_match(
    conditionMessage(e),
    "Suggestion: reinstall the package that gave the column types$"
  )
  other <- c(
    as.raw(c(0x52, 0x38, 0x4b, 0x00, 0x01, 0x05)),
    charToRaw("9.0.0"),
    as.raw(c(0x00, 0x00, 0x00, 0x00))
  )
  expect_error(
    .column_types(other),
    "the column types were written by rtemis-r8 9.0.0",
    fixed = TRUE,
    class = "r8_error_record_writer_version"
  )
})
