# test-138-rules-against-r.R
# ::R8::
# 2026- EDG rtemis.org

# Each operator and function that rules and calc() share with R gives what R
# gives, over a fixed set of values; a line of `differs()` states each
# difference with its reason.

values <- data.frame(
  row = 1:8,
  p = c(0.5, 1, 2.5, 3, 100, 0.1, 7, 0.001),
  q = c(3, 0.1, 2.5, 7, 0.3, 24, 2, 1000),
  x = c(-2.5, -1, 0, 0.5, 2, NA, NaN, Inf),
  y = c(-1e-17, -360, 361, -0.5, 1e-17, 720, 359.5, -1),
  i = c(-7L, -1L, 0L, 1L, 2L, 7L, NA, 40L),
  j = c(3L, -3L, 7L, 2L, -2L, 5L, 4L, 6L),
  s = c("a", "bc", "", "\u00e9t\u00e9", NA, "nor", "north", "a b"),
  u = c("a", "bcd", "", "\u00e9", "nor", "a", "north", "a b"),
  f = factor(c("a", "b", "a", NA, "b", "a", "b", "a")),
  l = c(TRUE, FALSE, NA, TRUE, FALSE, NA, TRUE, FALSE),
  m = c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, NA, NA),
  day = as.Date("2020-01-01") + c(0:6, NA),
  big = c(1e300, 1, -1e300, 0, 0, 0, 0, 0),
  nan = c(1, NaN, 3, 1, 1, 1, 1, 1),
  none = NA_real_
)

# The operators and functions that a comparison of this file has read.
met <- new.env()
meet <- function(e) lapply(all.names(e), assign, TRUE, envir = met)
raven <- r8to_raven(values)

# The column of `e` by calc(), and by R, whose `if` of a column is ifelse().
by_r8 <- function(e) {
  meet(e)
  eval(bquote(r8set(raven, list(z = calc(.(e))), verbosity = 0L)))$z
}
by_r <- function(e) {
  z <- suppressWarnings(eval(e, c(as.list(values), `if` = ifelse)))
  unname(if (length(z) == 1L) rep(z, nrow(values)) else z)
}
# One result: the kind, the values, `NA` apart from `NaN`, and the sign of 0.
one <- function(a, b) identical(a, b, num.eq = FALSE)

# Each expression of the texts has R's result, by calc(), and as a condition by
# r8filter().
agrees <- function(...) {
  for (e in parse(text = c(...))) {
    r <- by_r(e)
    expect_true(one(by_r8(e), r), label = deparse1(e))
    if (is.logical(r)) {
      by <- eval(bquote(rule(.(e))))
      kept <- r8filter(raven, decided(by), verbosity = 0L)$row
      expect_identical(kept, which(r), label = deparse1(e))
    }
  }
}

# `expr` gives `r8`, which is not R's result, for the reason `why`.
differs <- function(expr, r8, why) {
  e <- substitute(expr)
  z <- by_r8(e)
  expect_true(
    one(z, rep_len(r8, nrow(values))),
    label = paste(deparse1(e), why)
  )
  expect_false(one(z, by_r(e)), label = paste("R's", deparse1(e)))
}

test_that("operators give what R gives", {
  agrees(
    "x + 1; x - p; x * 2; x / p; i + j; i - j; i * j; i / j; i + 1; -x; -i",
    "p %% q; y %% 360; y %% -360; x %% 2; i %% j; i %% 2.5; p %% 0.1",
    "p %/% q; y %/% 360; x %/% 2; i %/% j; i %/% 2.5",
    "p^2; x^2; p^0.5; p^-1; 2^i; i^2; p^q",
    "x == 2; x != 2; x < p; x <= 0; x > p; x >= 0.5; i == 1; i < j; i >= 2.5",
    "s == 'a'; s != 'a'; s == u; s != u; f == 'a'; f != 'b'; l == m; l != TRUE",
    "day == '2020-01-03'; day < '2020-01-03'; day >= '2020-01-03'; day != '2020-01-03'",
    "l & m; l | m; !l; !l & m; x > 0 & s == 'a'; x > 0 | is.na(s)",
    "j %in% c(3L, 5L); j %in% c(3, 5); p %in% c(1, 100); u %in% c('nor', 'x'); !u %in% c('a')",
    # Precedence and associativity.
    "-p^2; 2^3^i; -i %% 3L; -i %/% 3L; 2 * p %% 3; !l == m; !x > 0; p - q - 1; p / q / 2",
    "l | m & l; 1 + i * 2; -2^-p; (p + q) * 2"
  )
})

test_that("functions of one value give what R gives", {
  agrees(
    "is.na(x); is.na(s); is.na(f); is.na(day); is.nan(x); is.finite(x); is.finite(i)",
    "nchar(s); nchar(s) + 1L; abs(x); abs(i); sign(x); sqrt(p); sqrt(abs(x))",
    "log(p); log10(p); log2(p); log1p(p); exp(x); exp(-p)",
    "floor(x); ceiling(x); trunc(x); round(x); round(p); trunc(-p)",
    "round(p, 1); round(x, 2); round(i, 0); round(y, -2); round(q, digits = 2); round(p, 2L)",
    "pmin(x, p); pmax(x, p); pmin(i, j); pmax(i, j, 2L); pmin(p, q, 1)",
    "paste0(u, '-', j); paste0(u, u); paste0(j); paste0('a', p)",
    "if (l) p else q; if (x > 0) i else j; if (l) u else 'z'; if (is.na(l)) 0 else 1"
  )
})

test_that("a NaN is missing in a comparison, in is.na(), and beside na.rm, as in R", {
  agrees(
    "nan > 0; !(nan > 0); nan == nan; nan != 1; nan > 0 | l; nan > 0 & l",
    "is.na(nan); !is.na(nan); is.nan(nan); is.na(x) & !is.nan(x); is.na(x + nan)",
    "if (nan > 0) p else q; if (is.na(nan)) 0 else nan; x / x > 0; is.na(x / x)",
    "nan > mean(p); nan > mean(nan, na.rm = TRUE); nan * 2"
  )
})

test_that("aggregates give what R gives", {
  agrees(
    "sum(p); sum(j); mean(p); mean(j); median(p); median(q); min(p); max(p); min(j); max(j)",
    "quantile(p, 0.3); quantile(q, 0.9); quantile(j, 0.5); p - mean(p); p > median(p)",
    "rank(p); rank(j); rank(-q); rank(round(p)) + p",
    "sum(i); mean(i); min(i); max(i); sd(i)",
    "sum(i, na.rm = TRUE); mean(i, na.rm = TRUE); max(i, na.rm = TRUE); min(i, na.rm = TRUE)",
    "quantile(i, 0.25, na.rm = TRUE)"
  )
  # A NaN is a number in an aggregate, and `na.rm = TRUE` leaves it out.
  agrees(
    "sum(nan); mean(nan); min(nan); max(nan)",
    "sum(nan, na.rm = TRUE); mean(nan, na.rm = TRUE); max(nan, na.rm = TRUE)",
    "min(nan, na.rm = TRUE); median(nan, na.rm = TRUE); mean(none, na.rm = TRUE)"
  )
  # The sums of squares are exact in R8 and rounded in R.
  for (e in parse(
    text = "sd(p); var(p); sd(j); var(q); sd(i, na.rm = TRUE); var(i, na.rm = TRUE)"
  )) {
    expect_equal(by_r8(e), by_r(e), tolerance = 1e-14, label = deparse1(e))
  }
})

test_that("each known difference from R is stated with its reason", {
  differs(
    s %in% c("a", "nor"),
    c(TRUE, FALSE, FALSE, FALSE, NA, TRUE, FALSE, FALSE),
    "NA is in no list"
  )
  differs(
    paste0(s, "."),
    replace(paste0(values$s, "."), 5L, NA),
    "a missing operand is missing"
  )
  differs(
    paste0(x),
    c("-2.5", "-1", "0", "0.5", "2", NA, "NaN", "Infinity"),
    "an infinite value is written as a word"
  )
  differs(paste0("a", 1e5), "a100000", "a double is written in its digits")
  differs(
    paste0("a", 1 / 3),
    "a0.3333333333333333",
    "a double has the digits that read back"
  )
  differs(
    round(p * 0 + 2322.455, 2),
    2322.45,
    "the double for 2322.455 is below it, so 2322.45 is nearer"
  )
  differs(sum(big), 1, "a sum is exact, rounded once")
  differs(median(i), NA_real_, "a median is a double for every count of cells")
  differs(
    median(i, na.rm = TRUE),
    1,
    "a median is a double for every count of cells"
  )
  differs(median(nan), NaN, "NaN stays apart from NA")
  differs(sd(nan), NaN, "NaN stays apart from NA")
  differs(min(none, na.rm = TRUE), NA_real_, "no cell is left")
  differs(max(none, na.rm = TRUE), NA_real_, "no cell is left")
  # From 4.6 on, R computes a third and a fourth power by products, each rounded.
  for (e in parse(text = "p^3; p^4; x^3")) {
    expect_equal(by_r8(e), by_r(e), tolerance = 1e-15, label = deparse1(e))
  }
  differs(rank(i), c(1:6, NA, 7) + 0, "a missing cell has no rank")
  for (x in c("i", "day")) {
    by_place <- bquote(rank(.(as.name(x)), na.last = "keep"))
    expect_identical(by_r8(call("rank", as.name(x))), by_r(by_place), label = x)
  }
  # The sums of a correlation are exact, and R rounds each addition.
  for (e in parse(text = "cor(p, q); cor(j, p); cor(i, p)")) {
    expect_equal(by_r8(e), by_r(e), tolerance = 1e-14, label = deparse1(e))
  }
  expect_equal(
    by_r8(quote(cor(p, q, coefficient = "spearman"))),
    by_r(quote(cor(p, q, method = "spearman"))),
    tolerance = 1e-14
  )
  if (getRversion() >= "4.6.0") {
    differs(
      (p * 0 + 5.2)^3,
      140.608,
      "is the double nearest to the power, and R multiplies"
    )
  }
})

test_that("a vector, a factor, and a matrix have R's lengths, levels, and names in a rule", {
  fields <- list(
    v = type_vec(type_double()),
    f = type_factor(c("lo", "hi")),
    a = type_matrix(type = type_double())
  )
  a <- matrix(
    as.double(1:6),
    2L,
    dimnames = list(c("r1", "r2"), c("x", "y", "z"))
  )
  given <- list(
    v = c(1, 2.5, 4),
    f = factor(c("lo", "hi"), levels = c("lo", "hi")),
    a = a
  )
  conditions <- parse(
    text = c(
      "length(v) == 3L; length(v) == 2L; length(f) == 2L; length(levels(f)) == 2L;",
      "length(levels(f)) == 3L; nrow(a) == 2L; ncol(a) == 3L; nrow(a) == ncol(a);",
      "length(dim(a)) == 2L; length(colnames(a)) == 3L; length(rownames(a)) == 2L;",
      "length(rownames(a)) == 3L; is.null(v); sum(v) > 7; sum(v) > 8; mean(v) >= 2.6;",
      "median(v) < 2.5; max(v) == 4; min(v) > 1; 2.5 %in% v; 3 %in% v"
    )
  )
  for (k in seq_along(conditions)) {
    e <- conditions[[k]]
    meet(e)
    type <- new_struct(
      paste0("AgainstR", k),
      fields = fields,
      rules = list(eval(bquote(rule(.(e)))))
    )
    holds <- tryCatch(
      is.list(do.call(type, given)$v) || TRUE,
      r8_error_value_problems = function(cnd) FALSE
    )
    expect_identical(holds, eval(e, given), label = deparse1(e))
  }
})

test_that("every operator and function that rules share with R is compared", {
  words <- names(r8_rule_operators())
  shared <- words[
    words %in% c(ls(baseenv(), all.names = TRUE), getNamespaceExports("stats"))
  ]
  # R's `&&` and `||` take one value, and a rule's are `&` and `|`; R's all(),
  # any(), and subset() have another meaning, its replace() changes the
  # elements at the positions given, and its date() gives the current time.
  apart <- c("&&", "||", "all", "any", "subset", "replace", "date")
  expect_identical(
    setdiff(shared, c(ls(met, all.names = TRUE), apart)),
    character()
  )
})
