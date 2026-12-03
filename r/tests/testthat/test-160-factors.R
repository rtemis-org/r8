# test-160-factors.R
# ::R8::
# 2026- EDG rtemis.org

# Factors: `type_factor()` states a factor's levels, at least one and each
# once, and `type_factor_open()` leaves them to each value; both state the
# ordered flag. Fields, arguments, dispatched positions, and table columns of
# both, and the bind of tables whose open columns hold different levels.
# spec: R8/class-system#ir-document

test_that("type_factor() states at least one level, each once", {
  e <- expect_error(type_factor(), class = "r8_error_factor_levels_missing")
  expect_match(conditionMessage(e), "type_factor_open()", fixed = TRUE)
  expect_match(conditionMessage(e), "type_character()", fixed = TRUE)
  e <- expect_error(
    type_factor(levels = character()),
    class = "r8_error_value_problems_argument"
  )
  expect_identical(e[["problems"]][["code"]], "length_below_min")
  e <- expect_error(
    type_factor(levels = c("lo", "hi", "lo")),
    class = "r8_error_value_problems_argument"
  )
  expect_identical(e[["problems"]][["code"]], "not_unique")
  expect_error(
    type_factor(levels = c("lo", NA)),
    class = "r8_error_value_problems_argument"
  )
  expect_error(
    type_factor(levels = "lo", ordered = NA),
    class = "r8_error_value_problems_argument"
  )
  expect_error(
    type_factor_open(ordered = NA),
    class = "r8_error_value_problems_argument"
  )
  expect_identical(
    unclass(type_factor_open(ordered = TRUE))[c("kind", "ordered")],
    list(kind = "factor_open", ordered = TRUE)
  )
})

test_that("a field of stated levels takes a factor of those levels and that flag", {
  S <- declare_in("fac1", {
    new_struct(
      "S",
      fields = list(
        f = type_factor(levels = c("lo", "hi")),
        o = type_option(type_factor(levels = c("lo", "hi"), ordered = TRUE))
      )
    )
  })
  f <- factor(c("hi", "lo", "hi"), levels = c("lo", "hi"))
  s <- S(f = f)
  expect_identical(s$f, f)
  o <- factor("hi", levels = c("lo", "hi"), ordered = TRUE)
  expect_identical(S(f = f, o = o)$o, o)
  e <- expect_error(
    S(f = f, o = factor(o, ordered = FALSE)),
    class = "r8_error_value_problems"
  )
  expect_identical(e[["problems"]][["code"]], "r_type")
  expect_match(conditionMessage(e), "as.ordered()", fixed = TRUE)
  e <- expect_error(
    S(f = factor(f, ordered = TRUE)),
    class = "r8_error_value_problems"
  )
  expect_match(conditionMessage(e), "ordered = FALSE", fixed = TRUE)
  e <- expect_error(
    S(f = factor("mid", levels = c("lo", "mid"))),
    class = "r8_error_value_problems"
  )
  expect_identical(e[["problems"]][["code"]], "not_a_level")
})

test_that("a field of open levels takes a factor of any levels, and refuses one of none", {
  S <- declare_in("fac2", {
    new_struct(
      "S",
      fields = list(
        f = type_option(type_factor_open()),
        o = type_option(type_factor_open(ordered = TRUE))
      )
    )
  })
  for (f in list(
    factor("x"),
    factor(c("b", "a", "b"), levels = c("b", "a", "z"))
  )) {
    expect_identical(S(f = f)$f, f)
  }
  o <- factor(c("lo", "hi"), levels = c("lo", "hi"), ordered = TRUE)
  expect_identical(S(o = o)$o, o)
  e <- expect_error(
    S(f = factor(character())),
    class = "r8_error_value_problems"
  )
  expect_identical(e[["problems"]][["code"]], "factor_no_levels")
  e <- expect_error(S(f = factor(c(NA, NA))), class = "r8_error_value_problems")
  expect_identical(e[["problems"]][["code"]], "factor_no_levels")
  e <- expect_error(
    S(f = structure(1:2, levels = c("a", "a"), class = "factor")),
    class = "r8_error_value_problems"
  )
  expect_identical(e[["problems"]][["code"]], "not_unique")
  e <- expect_error(S(o = factor("x")), class = "r8_error_value_problems")
  expect_identical(e[["problems"]][["code"]], "r_type")
  expect_match(
    conditionMessage(e),
    "Received:   an unordered factor",
    fixed = TRUE
  )
  expect_error(
    S(f = factor("x", ordered = TRUE)),
    class = "r8_error_value_problems"
  )
  # A missing cell is the option's, within a vector of factors as in a column.
  expect_error(S(f = factor(c("x", NA))), class = "r8_error_value_problems")
})

test_that("a typed argument of open levels takes a factor of any levels", {
  f <- declare_in("fac3", {
    new_function(
      "f",
      function(
        open = arg(type_factor_open()),
        fixed = arg(type_factor(levels = c("lo", "hi")))
      ) {
        c(levels(open), levels(fixed))
      }
    )
  })
  fixed <- factor("lo", levels = c("lo", "hi"))
  expect_identical(f(factor("q"), fixed), c("q", "lo", "hi"))
  expect_error(
    f(factor(character()), fixed),
    class = "r8_error_value_problems_argument"
  )
  e <- expect_error(
    f(factor("q"), factor("mid", levels = c("lo", "mid"))),
    class = "r8_error_value_problems_argument"
  )
  expect_identical(e[["problems"]][["code"]], "not_a_level")
})

test_that("a dispatched position on factors is type_factor_open()", {
  describe <- declare_in("fac4", {
    describe <- generic("describe", params(x))
    implement(describe, type_factor_open()) <- function(x) "a factor"
    describe
  })
  expect_identical(describe(factor("a")), "a factor")
  expect_identical(describe(factor("a", ordered = TRUE)), "a factor")
  expect_error(
    implement(describe, type_factor(levels = "a")) <- function(x) "a",
    class = "r8_error_dispatched_position_type"
  )
  e <- expect_error(
    implement(describe, "factor") <- function(x) "a",
    class = "r8_error_dispatched_position_kind"
  )
  expect_match(conditionMessage(e), "type_factor_open()", fixed = TRUE)
})

test_that("a table column of open levels keeps each value's levels", {
  types <- declare_in("fac5", {
    list(
      Ranges = new_table_type(
        "Ranges",
        list(seqnames = type_factor_open(), start = type_integer(min = 1L))
      ),
      Holder = new_struct(
        "Holder",
        fields = list(
          tab = type_table(list(g = type_option(type_factor_open())))
        )
      )
    )
  })
  s1 <- factor(c("chr1", "chr2"))
  s2 <- factor("chrM", levels = c("chrM", "chr1"))
  expect_identical(types$Ranges(seqnames = s1, start = 1:2)$seqnames, s1)
  expect_identical(types$Ranges(seqnames = s2, start = 1L)$seqnames, s2)
  g <- factor(c("u", NA), levels = c("v", "u"))
  expect_identical(types$Holder(tab = data.frame(g = g))$tab$g, g)
  e <- expect_error(
    types$Ranges(seqnames = factor(character()), start = integer()),
    class = "r8_error_value_problems"
  )
  expect_identical(e[["problems"]][["code"]], "factor_no_levels")
})

test_that("rbind() combines the levels of an open column in the order of c()", {
  Ranges <- declare_in("fac6", {
    new_table_type(
      "Ranges",
      list(
        seqnames = type_option(type_factor_open()),
        start = type_integer(min = 1L),
        strand = type_factor(levels = c("+", "-", "*"))
      )
    )
  })
  strand <- function(x) factor(x, levels = c("+", "-", "*"))
  a <- Ranges(
    seqnames = factor(c("chr1", "chr2", NA)),
    start = 1:3,
    strand = strand(c("+", "-", "*"))
  )
  b <- Ranges(
    seqnames = factor(c("chr3", "chr1"), levels = c("chr3", "chr1")),
    start = 4:5,
    strand = strand(c("*", "+"))
  )
  ab <- rbind(a, b)
  expect_identical(ab$seqnames, c(a$seqnames, b$seqnames))
  expect_identical(levels(ab$seqnames), c("chr1", "chr2", "chr3"))
  expect_identical(
    as.character(ab$seqnames),
    c("chr1", "chr2", NA, "chr3", "chr1")
  )
  expect_identical(ab$strand, strand(c("+", "-", "*", "*", "+")))
  expect_identical(levels(rbind(b, a)$seqnames), c("chr3", "chr1", "chr2"))
  # The levels of a value of no rows take part.
  none <- Ranges(
    seqnames = factor(character(), levels = "chrX"),
    start = integer(),
    strand = strand(character())
  )
  expect_identical(levels(rbind(a, none)$seqnames), c("chr1", "chr2", "chrX"))
  expect_identical(levels(rbind(none, a)$seqnames), c("chrX", "chr1", "chr2"))
  expect_identical(nrow(rbind(none, a)), 3L)
  # The same levels keep the codes as they are.
  expect_identical(rbind(a, a)$seqnames, c(a$seqnames, a$seqnames))
})

test_that("rbind() refuses an ordered open column whose levels differ", {
  Grades <- declare_in("fac7", {
    new_table_type("Grades", list(g = type_factor_open(ordered = TRUE)))
  })
  lo_hi <- Grades(
    g = factor(c("lo", "hi"), levels = c("lo", "hi"), ordered = TRUE)
  )
  lo_mid_hi <- Grades(
    g = factor("mid", levels = c("lo", "mid", "hi"), ordered = TRUE)
  )
  expect_identical(nrow(rbind(lo_hi, lo_hi)), 4L)
  e <- expect_error(rbind(lo_hi, lo_mid_hi), class = "r8_error_bind_column")
  expect_match(conditionMessage(e), "\"lo\", \"hi\"", fixed = TRUE)
  expect_match(conditionMessage(e), "\"lo\", \"mid\", \"hi\"", fixed = TRUE)
})
