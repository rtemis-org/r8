# test-117-altrep.R
# ::R8::
# 2026- EDG rtemis.org

# Vectors that R has not written out in memory, such as 1:1e9, stay so.
#
# R8 reads ALTREP vectors by element or by region and leaves them
# unmaterialized: a compact sequence stays compact, including one inside the
# wrapper that base R puts around an ALTREP vector given attributes.

# Whether `x` is or wraps an unexpanded compact sequence.
compact <- function(x) {
  lines <- utils::capture.output(.Internal(inspect(x)))
  any(grepl("(compact)", lines, fixed = TRUE))
}

test_that("a rule over a compact sequence leaves it compact", {
  S <- declare_in(
    "altrep",
    new_struct(
      "S",
      fields = list(x = type_vec(type_integer())),
      rules = list(rule(
        all(x, .x > 0),
        description = "every element is positive",
        id = "pos"
      ))
    )
  )
  x <- 1:100000
  expect_true(compact(x))
  s <- S(x = x)
  expect_true(compact(x))
  expect_error(S(x = 0:99999), class = "r8_error_value_problems")
})

test_that("operations on a field holding a compact sequence leave it compact", {
  V <- declare_in(
    "altrep",
    new_struct("V", fields = list(x = type_vec(type_integer())))
  )
  x <- 1:100000
  v <- V(x = x)
  invisible(r8hash(v))
  invisible(r8validate(v))
  expect_true(r8equal(v, V(x = 1:100000)))
  invisible(r8to_json(v))
  expect_true(compact(x))
})

test_that("a matrix over a wrapped compact sequence stays compact", {
  M <- declare_in(
    "altrep",
    new_struct("M", fields = list(m = type_matrix(type = type_integer())))
  )
  x <- 1:100000
  dim(x) <- c(100L, 1000L)
  expect_true(compact(x))
  m <- M(m = x)
  invisible(r8hash(m))
  invisible(r8validate(m))
  expect_true(r8equal(m, M(m = x)))
  expect_true(compact(x))
})

test_that("a factor over a compact sequence stays compact", {
  Fc <- declare_in(
    "altrep",
    new_struct("Fc", fields = list(f = type_factor_open()))
  )
  n <- 100000L
  x <- structure(
    seq_len(n),
    levels = as.character(seq_len(n)),
    class = "factor"
  )
  expect_true(compact(x))
  v <- Fc(f = x)
  invisible(r8hash(v))
  invisible(r8validate(v))
  expect_true(r8equal(v, Fc(f = x)))
  invisible(r8to_json(v))
  expect_true(compact(x))
})

test_that("a sparse matrix with compact slots leaves them compact", {
  skip_if_not_installed("Matrix")
  S <- declare_in(
    "altrep",
    new_struct("S", fields = list(x = type_sparse_matrix()))
  )
  n <- 100000L
  m <- Matrix::sparseMatrix(i = seq_len(n), j = seq_len(n), x = rep(1, n))
  # Slot assignment keeps the compact sequences that new() expands.
  m@p <- 0:n
  m@i <- 0:(n - 1L)
  expect_true(compact(m@p) && compact(m@i))
  v <- S(x = m)
  invisible(r8hash(v))
  invisible(r8validate(v))
  expect_true(r8equal(v, S(x = m)))
  invisible(r8to_json(v))
  expect_true(compact(m@p) && compact(m@i))
})

test_that("%in% and subset() over a compact sequence leave it compact", {
  W <- declare_in(
    "altrep",
    new_struct(
      "W",
      fields = list(x = type_vec(type_integer()), k = type_integer()),
      rules = list(
        rule(k %in% x, description = "x holds k", id = "has_k"),
        rule(
          subset(x, c(1L, 2L, 3L)),
          description = "x holds 1, 2, and 3 only",
          id = "small"
        )
      )
    )
  )
  x <- 1:100000
  e <- expect_error(W(x = x, k = 0L), class = "r8_error_value_problems")
  expect_match(conditionMessage(e), "has_k")
  expect_match(conditionMessage(e), "small")
  expect_true(compact(x))
  expect_s3_class(W(x = 1:3, k = 2L), "r8_value")
})

test_that("a compact sequence validates from its ends, and a violation names its item", {
  Idx <- declare_in("altrep_bounds", {
    new_struct(
      "Idx",
      fields = list(i = type_vec(type_integer(min = 1L, max = 1000000L)))
    )
  })
  expect_identical(length(Idx(i = 1:1000000)$i), 1000000L)
  expect_identical(Idx(i = 1000000:1)$i[[1L]], 1000000L)
  e <- expect_error(Idx(i = 0:9), class = "r8_error_value_problems")
  expect_identical(e$problems$path, "/i/0")
  expect_match(
    conditionMessage(e),
    "`i`: 1 value at `i[[1]]` [below_min]\n    Expected:   an integer at least 1\n    Received:   0",
    fixed = TRUE
  )
  e <- expect_error(Idx(i = 2:1000001), class = "r8_error_value_problems")
  expect_identical(e$problems$path, "/i/999999")
  expect_identical(e$problems$where, "i[[1000000]]")
  # A closed set of values needs every item.
  Few <- declare_in("altrep_bounds", {
    new_struct(
      "Few",
      fields = list(i = type_vec(type_integer(values = c(1L, 2L, 4L))))
    )
  })
  e <- expect_error(Few(i = 1:4), class = "r8_error_value_problems")
  expect_match(
    conditionMessage(e),
    "`i`: 1 value at `i[[3]]` [not_in_values]\n    Expected:   one of 1, 2, or 4\n    Received:   3",
    fixed = TRUE
  )
})

test_that("a filter, an index, and a bind read ALTREP numbers by region", {
  # Runs of consecutive rows are read as regions; rows apart, one by one.
  r <- Raven(id = seq_len(100L), x = as.numeric(seq_len(100L)))
  expect_identical(r8filter(r, rule(id > 60L))$id, 61:100)
  expect_identical(r8filter(r, rule(id > 60L))$x, as.numeric(61:100))
  at <- c(1:20, 3L, 50L, 99:100)
  expect_identical(r[at, ]$id, at)
  b <- rbind(Raven(id = seq_len(5L)), Raven(id = 6:10 + 0L))
  expect_identical(b$id, 1:10)
})
