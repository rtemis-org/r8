# test-194-positions.R
# ::R8::
# 2026- EDG rtemis.org

# A field of `type_position()` holds positions from 1 in R and from 0 in R8's
# records, so one value has one JSON form, one file, and one hash in every
# language. The rules `in_bounds()` and `disjoint()` bound positions; a rule
# that compares a position with a number is refused at declaration.
# spec: R8/class-system#positions-held-as-data

positions_types <- function() {
  declare_in("pos", {
    list(
      Resample = new_struct(
        "Resample",
        fields = list(
          n = type_integer(min = 0L),
          train = type_vec(type_position()),
          test = type_vec(type_position(), unique = TRUE)
        ),
        rules = list(
          TRAIN_IN = rule(in_bounds(train, n)),
          TEST_IN = rule(in_bounds(test, n)),
          APART = rule(disjoint(train, test))
        )
      ),
      One = new_struct(
        "One",
        fields = list(
          p = field(type_position(), default = 2L),
          q = field(type_position(na = TRUE), default = NA)
        )
      )
    )
  })
}

test_that("R reads and writes positions from 1, and the record holds them from 0", {
  t <- positions_types()
  r <- t$Resample(n = 150L, train = c(1L, 4L, 5L), test = c(2L, 3L))
  expect_identical(r$train, c(1L, 4L, 5L))
  doc <- r8_json_parse(r8to_json(r))
  expect_identical(unlist(doc[["train"]]), c(0L, 3L, 4L))
  expect_identical(unlist(doc[["test"]]), c(1L, 2L))
  back <- r8from_json(t$Resample, r8to_json(r))
  expect_identical(back$train, c(1L, 4L, 5L))
  expect_identical(r8hash(back), r8hash(r))
})

test_that("a position read from a file is from 1 in R, with the hash of the value written", {
  t <- positions_types()
  r <- t$Resample(n = 150L, train = c(1L, 4L, 5L), test = c(2L, 3L))
  f <- tempfile(fileext = ".r8d")
  on.exit(unlink(f))
  r8write(r, f, verbosity = 0L)
  back <- r8read(f, verbosity = 0L)
  expect_identical(back$train, c(1L, 4L, 5L))
  expect_identical(back$test, c(2L, 3L))
  expect_identical(r8hash(back), r8hash(r))
})

test_that("R's positions hash as the corpus's positions from 0", {
  dir <- corpus_dir("hash")
  skip_if(is.null(dir), "the conformance corpus is not in a source package")
  suite <- corpus_suites(dir)[["positions.json"]]
  expected <- NULL
  for (case in suite[["cases"]]) {
    if (identical(case[["id"]], "resample-from-zero")) {
      expected <- case[["expect"]][["hash"]]
    }
  }
  t <- positions_types()
  r <- t$Resample(n = 150L, train = c(1L, 4L, 5L), test = c(2L, 3L))
  expect_identical(r8hash(r), expected)
})

test_that("a position is at least 1 in R: 0, a negative number, and NA are refused", {
  t <- positions_types()
  e <- expect_error(
    t$Resample(n = 5L, train = c(1L, 0L), test = 3L),
    class = "r8_value_error"
  )
  expect_identical(e$problems$code, "below_min")
  expect_identical(e$problems$where, "train[2]")
  expect_match(conditionMessage(e), "a position from 1", fixed = TRUE)
  expect_match(conditionMessage(e), "  Received: 0", fixed = TRUE)
  e <- expect_error(
    t$Resample(n = 5L, train = -1L, test = 3L),
    class = "r8_value_error"
  )
  expect_identical(e$problems$code, "below_min")
  e <- expect_error(
    t$Resample(n = 5L, train = c(1L, NA), test = 3L),
    class = "r8_value_error"
  )
  expect_identical(e$problems$code, "missing_value")
  e <- expect_error(t$One(q = 1.5), class = "r8_value_error")
  expect_identical(e$problems$code, "not_integer")
})

test_that("a position read from JSON below 0 is written in R's convention", {
  t <- positions_types()
  e <- expect_error(
    r8from_json(
      t$One,
      '{"$type":"pos::One","$types":{"pos::One":1},"p":-1}'
    ),
    class = "r8_value_error"
  )
  expect_identical(e$problems$code, "below_min")
  expect_match(conditionMessage(e), "  Received: 0", fixed = TRUE)
})

test_that("the greatest position in R is the greatest integer", {
  t <- positions_types()
  o <- t$One(p = 2147483647L)
  expect_identical(o$p, 2147483647L)
  expect_identical(r8_json_parse(r8to_json(o))[["p"]], 2147483646L)
})

test_that("whole doubles are stored as integer positions with a message", {
  t <- positions_types()
  r <- converted(t$Resample(n = 150L, train = c(1, 4, 5), test = 2L))
  expect_identical(r$train, c(1L, 4L, 5L))
})

test_that("an option holds NA, and a default is written from 1", {
  t <- positions_types()
  o <- t$One()
  expect_identical(o$p, 2L)
  expect_identical(o$q, NA_integer_)
  expect_null(r8_json_parse(r8to_json(o))[["q"]])
  expect_identical(r8_json_parse(r8to_json(o))[["p"]], 1L)
  expect_match(
    paste(format(t$One), collapse = "\n"),
    "p: position = 2L",
    fixed = TRUE
  )
})

test_that("a set field of positions is checked from 1", {
  t <- positions_types()
  r <- t$Resample(n = 150L, train = 1L, test = 2L)
  r$train <- c(5L, 6L)
  expect_identical(r$train, c(5L, 6L))
  expect_error(r$train <- 0L, class = "r8_value_error")
})

test_that("a value prints its positions from 1", {
  t <- positions_types()
  r <- t$Resample(n = 150L, train = c(1L, 4L, 5L), test = c(2L, 3L))
  expect_match(
    paste(format(r), collapse = "\n"),
    "position[3] 1 4 5",
    fixed = TRUE
  )
})

test_that("repeated positions are admitted, and refused under unique", {
  t <- positions_types()
  r <- t$Resample(n = 5L, train = c(1L, 1L, 4L), test = 2L)
  expect_identical(r$train, c(1L, 1L, 4L))
  e <- expect_error(
    t$Resample(n = 5L, train = 1L, test = c(2L, 2L)),
    class = "r8_value_error"
  )
  expect_identical(e$problems$code, "not_unique")
  expect_identical(e$problems$where, "test[2]")
})

test_that("in_bounds() admits positions from 1 to n and names the first outside", {
  t <- positions_types()
  expect_no_error(t$Resample(n = 150L, train = 150L, test = 1L))
  e <- expect_error(
    t$Resample(n = 150L, train = c(1L, 4L, 151L), test = 2L),
    class = "r8_value_error"
  )
  expect_identical(e$problems$code, "rule_violation")
  expect_identical(e$problems$rule, "TRAIN_IN")
  expect_identical(e$problems$where, "train[3]")
  expect_match(conditionMessage(e), "  Received: 151", fixed = TRUE)
})

test_that("disjoint() refuses a position in both vectors", {
  t <- positions_types()
  e <- expect_error(
    t$Resample(n = 5L, train = c(1L, 2L), test = 2L),
    class = "r8_value_error"
  )
  expect_identical(e$problems$rule, "APART")
  expect_identical(e$problems$where, "train[2]")
})

test_that("a rule that compares a position with a number is refused with in_bounds()", {
  for (r in list(
    rule(max(p) <= n),
    rule(max(p) + 1L > n),
    rule(all(p, .x == 3L))
  )) {
    e <- expect_error(
      declare_in(
        "pos",
        new_struct(
          "Mixed",
          fields = list(n = type_integer(), p = type_vec(type_position())),
          rules = list(r)
        )
      ),
      class = "r8_error"
    )
    expect_match(conditionMessage(e), "in_bounds(p, n)", fixed = TRUE)
  }
})

test_that("a table column and a matrix hold no positions", {
  e <- expect_error(
    declare_in(
      "pos",
      new_table_type(
        "Rows",
        columns = list(p = type_position())
      )
    ),
    class = "r8_error"
  )
  expect_match(
    conditionMessage(e),
    "column `p` must not have the type `type_position()`; hold positions in a struct field of `type_vec(type_position())`",
    fixed = TRUE
  )
  e <- expect_error(
    declare_in(
      "pos",
      new_struct(
        "Grid",
        fields = list(m = type_matrix(type = type_position()))
      )
    ),
    class = "r8_error"
  )
  expect_match(
    conditionMessage(e),
    "a matrix or array must not have elements of the type `type_position()`; hold positions in a struct field of `type_vec(type_position())`",
    fixed = TRUE
  )
})

scenario(
  "F58",
  "a resample written in R indexes the same rows in a language that counts from 0",
  situation = "A user stores the training and test rows of a resample in R, as R's positions `c(1L, 4L, 5L)`, and a colleague reads the JSON in Python, whose positions count from 0.",
  risk = "Plain integers keep R's convention, so Python's `x[train]` reads rows 2, 5, and 6 of R's counting without an error, and the same resample built in Python has another hash.",
  result = "`type_position()` holds `[0, 3, 4]` in the document, R reads `c(1L, 4L, 5L)`, and the hash equals that of the corpus's resample built from `[0, 3, 4]`.",
  code = {
    Resample <- declare_in(
      "pos",
      new_struct(
        "Resample",
        fields = list(
          n = type_integer(min = 0L),
          train = type_vec(type_position()),
          test = type_vec(type_position(), unique = TRUE)
        ),
        rules = list(
          TRAIN_IN = rule(in_bounds(train, n)),
          TEST_IN = rule(in_bounds(test, n)),
          APART = rule(disjoint(train, test))
        )
      )
    )
    r <- Resample(n = 150L, train = c(1L, 4L, 5L), test = c(2L, 3L))
    expect_identical(
      unlist(r8_json_parse(r8to_json(r))[["train"]]),
      c(0L, 3L, 4L)
    )
    expect_identical(r$train, c(1L, 4L, 5L))
    expect_identical(
      r8hash(r),
      "sha256:010520a289ffb5774982505e6a795c5f2f3141790d1d4d908317d3cd0e63ef80"
    )
  }
)

test_that("disjoint() compares texts whatever their encoding", {
  Texts <- declare_in(
    "pos2",
    new_struct(
      "Texts",
      fields = list(
        a = type_vec(type_character()),
        b = type_vec(type_character())
      ),
      rules = list(APART = rule(disjoint(a, b)))
    )
  )
  latin1 <- "caf\xe9"
  Encoding(latin1) <- "latin1"
  others <- paste0("b", 1:9)
  for (n in c(1L, 9L)) {
    a <- c(paste0("a", seq_len(n)), latin1)
    expect_no_error(Texts(a = a, b = others))
    e <- expect_error(
      Texts(a = a, b = c(others, "caf\u00e9")),
      class = "r8_value_error"
    )
    expect_identical(e$problems$where, sprintf("a[%d]", n + 1L))
  }
})
