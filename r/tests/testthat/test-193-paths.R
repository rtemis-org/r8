# test-193-paths.R
# ::R8::
# 2026- EDG rtemis.org

# A problem's path is the R expression that reads the element at fault: `[`
# for an element of an atomic vector, `[[` for an element of a list and for
# the value at a key of a map, which reads the element of a named vector and
# of a named list alike.

PathsPoint <- new_struct(
  "PathsPoint",
  fields = list(a = type_double(min = 0))
)
PathsAll <- new_struct(
  "PathsAll",
  fields = list(
    w = type_vec(type_double(min = 0)),
    ps = type_vec(PathsPoint),
    v = type_vec(type_vec(type_double(min = 0))),
    m = type_btree_map(type_double(min = 0)),
    im = type_index_map(type_double()),
    g = type_factor_open(),
    x = type_matrix(type = type_double(), nrow = 2L, ncol = 2L)
  )
)

test_that("each kind of element takes the bracket that reads it", {
  e <- expect_error(
    PathsAll(
      w = c(1, -1),
      ps = list(PathsPoint(a = 1), list(a = 2, b = 3)),
      v = list(c(1, -2)),
      m = list(x = 1, y = -1),
      im = list(a = 1, a = 2),
      g = factor(c("a", NA)),
      x = matrix(1, 3L, 2L)
    ),
    class = "r8_value_error"
  )
  expect_identical(
    e$problems$where,
    c(
      "w[2]",
      "ps[[2]]",
      "v[[1]][2]",
      "m[[\"y\"]]",
      "names(im)[2]",
      "g[2]",
      "dim(x)[1]"
    )
  )
  expect_identical(e$problems$path[[1L]], "/w/1")
})

test_that("the value at a key of a map is `[[` whether the map is a named vector or a named list", {
  for (m in list(c(x = 1, y = -1), list(x = 1, y = -1))) {
    e <- expect_error(
      PathsAll(
        w = 1,
        ps = list(),
        v = list(),
        m = m,
        im = list(),
        g = factor("a"),
        x = matrix(1, 2L, 2L)
      ),
      class = "r8_value_error"
    )
    expect_identical(e$problems$where, "m[[\"y\"]]")
    expect_identical(eval(str2lang(e$problems$where), list(m = m)), -1)
  }
})

test_that("the position of a rule without an ID indexes the type's rules", {
  Ranks <- new_struct(
    "PathsRanks",
    fields = list(lo = type_double(), hi = type_double()),
    rules = list(rule(lo >= 0), rule(lo <= hi))
  )
  e <- expect_error(Ranks(lo = 2, hi = 1), class = "r8_value_error")
  expect_identical(e$problems$rule_index, 2L)
  expect_identical(
    format(r8rules(Ranks)[[e$problems$rule_index]]),
    format(rule(lo <= hi))
  )
  expect_match(conditionMessage(e), "rule 2", fixed = TRUE)
})

scenario(
  "F57",
  "the place of a value that fails its type is an expression that reads it",
  situation = "A user builds a value of a package's type from a vector of weights and a list of points. Two entries are wrong, and the user copies each place from the message to look at the entry.",
  risk = "A place written `w[[2]]` for a vector is not how R code reads one element, and `ps[2]` for a list gives a list of one element, so the user reads something other than the entry at fault.",
  result = "The place of an entry of a vector is `w[2]`, and of an entry of a list `ps[[2]]`. Each reads the entry at fault from the value given.",
  code = {
    Point <- new_struct(
      "ScenarioPathsPoint",
      fields = list(a = type_double(min = 0))
    )
    Shape <- new_struct(
      "ScenarioPathsShape",
      fields = list(w = type_vec(type_double(min = 0)), ps = type_vec(Point))
    )
    given <- list(w = c(0.5, -0.2), ps = list(Point(a = 1), list(a = -1)))
    e <- expect_error(do.call(Shape, given), class = "r8_value_error")
    expect_identical(e$problems$where, c("w[2]", "ps[[2]]"))
    expect_identical(eval(str2lang(e$problems$where[[1L]]), given), -0.2)
    expect_identical(
      eval(str2lang(e$problems$where[[2L]]), given),
      list(a = -1)
    )
  }
)
