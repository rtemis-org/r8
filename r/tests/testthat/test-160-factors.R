# test-160-factors.R
# ::R8::
# 2026- EDG rtemis.org

# Factors: `type_factor()` states a factor's levels, at least one and each
# once, and `type_factor_open()` leaves them to each value; both state the
# ordered flag, and `allow_missing = TRUE` admits `NA` among the codes. Fields,
# arguments, dispatched positions, and table columns of both, and the bind of
# tables whose open columns hold different levels.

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
        o = optional(type_factor(levels = c("lo", "hi"), ordered = TRUE))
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
  expect_identical(e[["problems"]][["code"]], "type_mismatch")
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
        f = optional(type_factor_open()),
        o = optional(type_factor_open(ordered = TRUE))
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
  expect_identical(e[["problems"]][["code"]], "type_mismatch")
  expect_match(
    conditionMessage(e),
    "  Received: an unordered factor",
    fixed = TRUE
  )
  expect_error(
    S(f = factor("x", ordered = TRUE)),
    class = "r8_error_value_problems"
  )
  # A missing cell is the option's, within a vector of factors as in a column.
  expect_error(S(f = factor(c("x", NA))), class = "r8_error_value_problems")
})

test_that("a rule tests the missing value of a factor field with is.na()", {
  t <- declare_in("fac_na", {
    Arm <- new_struct(
      "Arm",
      fields = list(
        dose = type_factor(c("lo", "hi"), allow_missing = TRUE),
        mg = type_integer()
      ),
      rules = list(GIVEN = rule(is.na(dose) || mg > 0))
    )
    environment()
  })
  lo <- factor("lo", levels = c("lo", "hi"))
  expect_true(is.na(t$Arm(dose = NA, mg = 0L)$dose))
  e <- expect_error(
    t$Arm(dose = lo, mg = 0L),
    class = "r8_error_value_problems"
  )
  expect_identical(e$problems$code, "rule_violation")
  # is.na() takes one value: a factor of two cells is refused.
  e <- expect_error(
    t$Arm(dose = lo[c(1L, NA)], mg = 0L),
    class = "r8_error_value_problems"
  )
  expect_identical(e$problems$code, "rule_error")
  # The field holds a missing value, so is.null() is refused.
  expect_error(
    declare_in(
      "fac_na",
      new_struct(
        "Absent",
        fields = list(dose = type_factor("lo", allow_missing = TRUE)),
        rules = list(rule(is.null(dose)))
      )
    ),
    class = "r8_error_declaration_failed"
  )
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

test_that("a dispatched position on factors is type_vec(type_factor_open())", {
  describe <- declare_in("fac4", {
    describe <- generic("describe", params(x))
    implement(describe, type_vec(type_factor_open())) <- function(x) "a factor"
    describe
  })
  expect_identical(describe(factor("a")), "a factor")
  expect_identical(describe(factor("a", ordered = TRUE)), "a factor")
  # The class `factor` holds ordered and unordered factors, so a position
  # states neither the levels nor their order.
  for (type in list(
    type_factor(levels = "a"),
    type_vec(type_factor_open(ordered = TRUE)),
    type_factor_open(ordered = TRUE)
  )) {
    expect_error(
      implement(describe, type) <- function(x) "a",
      class = "r8_error_dispatched_position_constrained"
    )
  }
  e <- expect_error(
    implement(describe, "factor") <- function(x) "a",
    class = "r8_error_dispatched_position_field_type"
  )
  expect_match(
    conditionMessage(e),
    "type_vec(type_factor_open())",
    fixed = TRUE
  )
  # A scalar type names no position: R holds one value as a vector of one.
  e <- expect_error(
    implement(describe, type_factor_open()) <- function(x) "a",
    class = "r8_error_dispatched_position_scalar"
  )
  expect_match(
    conditionMessage(e),
    "type_vec(type_factor_open())",
    fixed = TRUE
  )
})

test_that("a table column of open levels keeps each value's levels", {
  types <- declare_in("fac5", {
    list(
      Ranges = new_table_type(
        "Ranges",
        columns = list(
          seqnames = type_factor_open(),
          start = type_integer(min = 1L)
        )
      ),
      Holder = new_struct(
        "Holder",
        fields = list(
          tab = type_table(
            columns = list(g = type_factor_open(allow_missing = TRUE))
          )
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
      columns = list(
        seqnames = type_factor_open(allow_missing = TRUE),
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
  # Three tables whose levels differ combine the levels of the column once.
  d <- Ranges(seqnames = factor("chr4"), start = 6L, strand = strand("+"))
  expect_identical(
    levels(rbind(a, b, d)$seqnames),
    c("chr1", "chr2", "chr3", "chr4")
  )
  expect_identical(
    as.character(rbind(a, b, d)$seqnames),
    c("chr1", "chr2", NA, "chr3", "chr1", "chr4")
  )
})

test_that("rbind() refuses an ordered open column whose levels differ", {
  Grades <- declare_in("fac7", {
    new_table_type(
      "Grades",
      columns = list(g = type_factor_open(ordered = TRUE))
    )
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

test_that("allow_missing = TRUE admits NA among a factor's codes, in every entry path", {
  expect_true(type_factor(levels = c("a", "b"), allow_missing = TRUE)[[
    "allow_missing"
  ]])
  expect_true(type_factor_open(allow_missing = TRUE)[["allow_missing"]])
  expect_null(type_factor_open()[["allow_missing"]])
  expect_error(
    type_factor_open(allow_missing = NA),
    class = "r8_error_value_problems_argument"
  )
  S <- declare_in("fac9", {
    new_struct(
      "S",
      fields = list(
        fixed = type_factor(levels = c("a", "b"), allow_missing = TRUE),
        open = type_factor_open(allow_missing = TRUE)
      )
    )
  })
  fixed <- factor(c("a", NA, "b"), levels = c("a", "b"))
  open <- factor(c("x", NA))
  # Construction, a field write, a document, a file, and the hash.
  s <- S(fixed = fixed, open = open)
  expect_identical(s$fixed, fixed)
  expect_identical(s$open, open)
  s$open <- factor(c(NA, "y"))
  expect_identical(s$open, factor(c(NA, "y")))
  s$open <- open
  json <- r8to_json(s)
  expect_match(json, "\"fixed\":[\"a\",null,\"b\"]", fixed = TRUE)
  expect_match(json, "\"codes\":[1,null]", fixed = TRUE)
  back <- r8from_json(S, json)
  expect_identical(back$fixed, fixed)
  expect_identical(back$open, open)
  expect_identical(r8hash(back), r8hash(s))
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file))
  r8write(s, file, verbosity = 0L)
  expect_message(read <- r8read(file), "Read ", fixed = TRUE)
  expect_identical(read$fixed, fixed)
  expect_identical(read$open, open)
  # A factor type without the member refuses a missing code, and suggests it.
  Type <- declare_in("fac9", {
    new_struct("T", fields = list(f = type_factor_open()))
  })
  e <- expect_error(Type(f = open), class = "r8_error_value_problems")
  expect_identical(e[["problems"]][["code"]], "missing_value")
  expect_match(
    conditionMessage(e),
    "admit a missing code with `allow_missing = TRUE` in the factor type",
    fixed = TRUE
  )
  t <- Type(f = factor("x"))
  expect_error(t$f <- open, class = "r8_error_value_problems")
  expect_error(
    r8from_json(Type, "{\"f\":{\"levels\":[\"x\"],\"codes\":[null]}}"),
    class = "r8_error_value_problems"
  )
})

test_that("R's NA is the missing value of a factor type", {
  G <- type_factor(levels = c("I", "II"), allow_missing = TRUE)
  S <- declare_in("fac11", {
    new_struct(
      "S",
      fields = list(
        stage = G,
        grade = field(
          type_factor(
            levels = c("a", "b"),
            ordered = TRUE,
            allow_missing = TRUE
          ),
          default = NA
        )
      )
    )
  })
  na <- factor(NA, levels = c("I", "II"))
  # A field, a vector of NA alone, and a stated default, without a message.
  expect_silent(s <- S(stage = NA))
  expect_identical(s$stage, na)
  expect_identical(s$grade, factor(NA, levels = c("a", "b"), ordered = TRUE))
  expect_silent(two <- S(stage = c(NA, NA)))
  expect_identical(two$stage, factor(c(NA, NA), levels = c("I", "II")))
  # An assignment.
  v <- S(stage = factor("I", levels = c("I", "II")))
  expect_silent(v$stage <- NA)
  expect_identical(v$stage, na)
  expect_true(r8equal(v, s))
  expect_identical(r8hash(v), r8hash(s))
  # A parameter, its default, and a result.
  f <- declare_in("fac11", {
    new_function(
      "f",
      function(x = arg(G, NA)) x,
      return_type = G
    )
  })
  expect_silent(expect_identical(f(NA), na))
  expect_identical(f(), na)
  g <- declare_in("fac11", {
    new_function("g", function(n = arg(type_integer())) NA, return_type = G)
  })
  expect_silent(expect_identical(g(1L), na))
  # A column of a table.
  expect_silent(
    r <- r8to_raven(data.frame(stage = c(NA, NA)), types = list(stage = G))
  )
  expect_identical(r$stage, factor(c(NA, NA), levels = c("I", "II")))
  # A type that admits none refuses NA as an atomic type does; a type of open
  # levels has none to store it with.
  Type <- declare_in("fac11", {
    new_struct("T", fields = list(f = type_factor(levels = c("I", "II"))))
  })
  e <- expect_error(Type(f = NA), class = "r8_error_value_problems")
  expect_identical(e[["problems"]][["code"]], "na_value")
  e <- expect_error(Type(f = c(NA, NA)), class = "r8_error_value_problems")
  expect_identical(e[["problems"]][["code"]], "na_value")
  O <- declare_in("fac11", {
    new_struct("O", fields = list(f = type_factor_open(allow_missing = TRUE)))
  })
  e <- expect_error(O(f = NA), class = "r8_error_value_problems")
  expect_identical(e[["problems"]][["code"]], "type_mismatch")
})

test_that("logical(0) is the empty factor of a type that states its levels", {
  for (na in c(FALSE, TRUE)) {
    G <- type_factor(levels = c("lo", "hi"), ordered = TRUE, allow_missing = na)
    empty <- factor(character(), levels = c("lo", "hi"), ordered = TRUE)
    one <- factor("lo", levels = c("lo", "hi"), ordered = TRUE)
    declared <- declare_in(paste0("fac12", na), {
      S <- new_struct("S", fields = list(g = G))
      A <- new_table_type("A", columns = list(g = G))
      takes <- new_function("takes", function(x = arg(G)) x)
      gives <- new_function(
        "gives",
        function(n = arg(type_integer())) logical(0),
        return_type = G
      )
      environment()
    })
    # A field, its write, a parameter, a result, and conform.
    expect_silent(s <- declared$S(g = logical(0)))
    expect_identical(s$g, empty)
    v <- declared$S(g = one)
    expect_silent(v$g <- logical(0))
    expect_identical(v$g, empty)
    expect_true(r8equal(v, s))
    expect_identical(r8hash(v), r8hash(declared$S(g = empty)))
    expect_silent(expect_identical(declared$takes(logical(0)), empty))
    expect_silent(expect_identical(declared$gives(1L), empty))
    expect_silent(
      conformed <- r8conform(list(g = logical(0)), type = declared$S)
    )
    expect_identical(conformed$g, empty)
    # A column: construction, a write of the whole column, and a raven.
    expect_silent(a <- declared$A(g = logical(0)))
    expect_identical(a$g, empty)
    expect_silent(a$g <- logical(0))
    expect_identical(a$g, empty)
    expect_silent(b <- r8set(a, list(g = logical(0))))
    expect_identical(b$g, empty)
    expect_silent(
      r <- r8to_raven(data.frame(g = logical(0)), types = list(g = G))
    )
    expect_identical(r$g, empty)
  }
  # A type of open levels has none to store it with, as for NA.
  O <- declare_in("fac12", {
    new_struct("O", fields = list(f = type_factor_open(allow_missing = TRUE)))
  })
  e <- expect_error(O(f = logical(0)), class = "r8_error_value_problems")
  expect_identical(e[["problems"]][["code"]], "type_mismatch")
})

test_that("a parameter of allow_missing = TRUE takes the cells of a factor column with missing cells", {
  d <- r8to_raven(data.frame(
    site = c("u", "u", "v", "v"),
    arm = factor(c("a", NA, "b", "b"))
  ))
  fns <- declare_in("fac10", {
    list(
      top = new_function(
        "top",
        function(x = arg(type_factor_open(allow_missing = TRUE))) {
          names(which.max(table(x)))
        },
        return_type = type_character()
      ),
      top_any = new_function(
        "top_any",
        function(x = arg(type_factor_open())) names(which.max(table(x))),
        return_type = type_character()
      )
    )
  })
  top <- fns$top
  top_any <- fns$top_any
  expect_message(
    s <- r8summarize(d, calcs(top = top(arm)), by = "site"),
    class = "r8_info_calls_in_host"
  )
  expect_identical(s$top, c("a", "b"))
  # A parameter without the member: the failed call suggests it.
  e <- expect_error(
    r8summarize(d, calcs(top = top_any(arm)), by = "site"),
    class = "r8_error_calc_call_failed"
  )
  expect_match(
    conditionMessage(e),
    "Suggestion: admit a missing code with `allow_missing = TRUE` in the factor type",
    fixed = TRUE
  )
  # An R function over the column: the typed function that the message
  # declares takes the cells.
  mode_of <- function(x) names(which.max(table(x)))
  e <- expect_error(
    r8summarize(d, calcs(m = mode_of(arm))),
    class = "r8_error_calc_host_function"
  )
  expect_match(
    conditionMessage(e),
    "x = arg(type_factor_open(allow_missing = TRUE))",
    fixed = TRUE
  )
})

test_that("a factor column with missing cells is declared with allow_missing = TRUE, and optional() of a factor is refused", {
  Arms <- declare_in("fac11", {
    new_table_type(
      "Arms",
      columns = list(
        arm = type_factor(levels = c("a", "b"), allow_missing = TRUE)
      )
    )
  })
  x <- data.frame(arm = factor(c("a", NA), levels = c("a", "b")))
  expect_identical(Arms(arm = x$arm)$arm, x$arm)
  e <- expect_error(
    declare_in("fac11b", {
      new_table_type(
        "Arms",
        columns = list(arm = optional(type_factor(levels = c("a", "b"))))
      )
    }),
    class = "r8_error_declaration_failed"
  )
  expect_match(
    conditionMessage(e),
    "[table_column]",
    fixed = TRUE
  )
  expect_problem_at(e, "table_column at /columns/0/type")
  expect_match(
    conditionMessage(e),
    "allow_missing = TRUE) declares a factor column whose cells may be missing",
    fixed = TRUE
  )
  e <- expect_error(
    r8to_raven(x, types = list(arm = optional(type_factor_open()))),
    class = "r8_error_not_column_type"
  )
  expect_match(
    conditionMessage(e),
    "Suggestion: type_factor_open(allow_missing = TRUE) declares a factor column whose cells may be missing",
    fixed = TRUE
  )
  expect_error(
    r8set(
      r8to_raven(x),
      list(b = calc(arm, type = optional(type_factor_open())))
    ),
    class = "r8_error_not_column_type"
  )
  s <- r8set(
    r8to_raven(x),
    list(b = x$arm),
    types = list(b = type_factor_open(allow_missing = TRUE))
  )
  expect_identical(s$b, x$arm)
  r <- r8to_raven(x, types = list(arm = type_factor_open(allow_missing = TRUE)))
  expect_identical(r$arm, x$arm)
  # A dispatched position names the class `factor` by
  # type_vec(type_factor_open()) alone.
  describe <- declare_in("fac11", generic("describe", params(x)))
  expect_error(
    implement(describe, type_factor_open(allow_missing = TRUE)) <- function(x) {
      "a"
    },
    class = "r8_error_dispatched_position_constrained"
  )
})

scenario(
  "F38",
  "a factor column with missing cells passes to a typed function whose parameter admits missing codes",
  situation = "An analyst summarizes a trial by site with `top()`, a typed function that returns the most frequent arm, and the column `arm` has missing cells for patients not yet assigned.",
  risk = "No parameter type takes the cells of the column, so the analyst drops the type from the function, or replaces the missing cells with a level such as \"unknown\" that the summary then counts as an arm.",
  result = "A parameter of `type_factor_open(allow_missing = TRUE)` takes the cells as one factor with `NA` among its codes; a parameter without `allow_missing = TRUE` refuses them, and the failed call suggests it; a column declares its missing cells by the same `allow_missing = TRUE`.",
  code = {
    trial <- r8to_raven(data.frame(
      site = c("u", "u", "u", "v"),
      arm = factor(c("a", NA, NA, "b"))
    ))
    top <- declare_in("facF38", {
      new_function(
        "top",
        function(x = arg(type_factor_open(allow_missing = TRUE))) {
          names(which.max(table(x)))
        },
        return_type = type_character()
      )
    })
    expect_message(
      s <- r8summarize(trial, calcs(top = top(arm)), by = "site"),
      class = "r8_info_calls_in_host"
    )
    expect_identical(s$top, c("a", "b"))
    expect_identical(sum(is.na(trial$arm)), 2L)
  }
)
