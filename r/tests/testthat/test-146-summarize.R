# test-146-summarize.R
# ::R8::
# 2026- EDG rtemis.org

# Expressions as values, columns computed from them, summaries of the groups
# of a table's rows, and maps of one expression or typed function over
# columns. The conformance corpus (conformance/summarize/) has the semantics
# of each aggregate.

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

vitals <- function() {
  r8set(
    Raven(
      ward = factor(
        c(
          "ICU",
          "Cardiology",
          "ICU",
          "Oncology",
          "Cardiology",
          NA,
          "ICU",
          "Oncology"
        ),
        levels = c("ICU", "Cardiology", "Oncology")
      ),
      sex = c("F", "M", "M", "F", "F", "M", "F", "M"),
      age = c(71L, 58L, 64L, 49L, 77L, 35L, 82L, 60L),
      weight = c(62, 88, 79, 55, 70, 92, 58, 81),
      height = c(1.5, 2, 1.75, 1.5, 1.25, 2, 1.5, 1.75),
      sbp = c(142, 128, NA, 118, 151, 122, 160, NA),
      day = as.Date("2020-01-01") + c(2, 0, 1, NA, 4, 3, 6, 5)
    ),
    unit = c(age = "year", weight = "kg", height = "m", sbp = "mmHg")
  )
}

units_of <- function(x) {
  a <- r8columns(x)
  stats::setNames(a[["unit"]], a[["name"]])
}

test_that("R summarizes and maps the tables of the corpus as the crate does", {
  dir <- corpus_dir("summarize")
  skip_if(is.null(dir), "the conformance corpus is not in a source package")
  report <- corpus_report("summarize", c("summarize", "map"))
  texts <- function(v) vapply(v, cell_text, "")
  fact <- function(v) if (is.na(v) || !nzchar(v)) NULL else v
  suites <- corpus_suites(dir)
  report$run(
    for (file in names(suites)) {
      versions <- corpus_declare(suites[[file]][["ir"]])
      for (case in suites[[file]][["cases"]]) {
        if (!case[["op"]] %in% c("summarize", "map")) {
          next
        }
        report$start(paste0("summarize/", file), case)
        if (report$skip_listed()) {
          next
        }
        id <- case[["id"]]
        x <- corpus_value(case[["input"]], case[["type"]], versions)
        by <- as.character(unlist(case[["options"]][["by"]]))
        e <- corpus_calcs(case[["options"]][["entries"]])
        call <- if (identical(case[["op"]], "map")) {
          quote(r8map(x, e[[1L]], by = by, verbosity = 0L))
        } else {
          quote(r8summarize(x, e, by = by, verbosity = 0L))
        }
        got <- tryCatch(eval(call), error = identity)
        want <- case[["expect"]]
        if (!is.null(want[["errors"]])) {
          expect_s3_class(got, "r8_error")
          codes <- vapply(want[["errors"]], `[[`, "", "code")
          expect_identical(corpus_problem_codes(got), codes, info = id)
          next
        }
        if (!is.null(want[["key_error"]])) {
          # R's condition of a key that is no column heads with the core's
          # text up to its `;`, and its suggestion names the nearest column.
          expect_s3_class(got, "r8_error_unknown_column")
          headline <- sub(" \\[[a-z_]+\\]\n.*", "", conditionMessage(got))
          expect_identical(headline, sub(";.*", ".", want[["key_error"]]))
          next
        }
        if (!is.null(want[["row_error"]])) {
          expect_s3_class(got, "r8_error_expression_no_value")
          next
        }
        expect_corpus_nan(call, want[["nan"]], id)
        # The result's columns in order, their cells, units, and types, and
        # the facts of its keys; a column's kind and zone are in its type.
        cols <- r8columns(got)
        doc <- r8_json_parse(r8to_json(got))
        expect_identical(cols[["name"]], names(want[["types"]]), info = id)
        expect_identical(
          cols[["type"]],
          r_types(unname(unlist(want[["types"]]))),
          info = id
        )
        for (k in names(want[["keys"]])) {
          w <- want[["keys"]][[k]]
          expect_identical(texts(doc[[k]]), texts(w[["cells"]]), info = id)
          i <- match(k, cols[["name"]])
          for (f in c("unit", "description")) {
            expect_identical(fact(cols[[f]][[i]]), w[[f]], info = id)
          }
        }
        for (k in names(want[["columns"]])) {
          w <- want[["columns"]][[k]]
          expect_identical(texts(doc[[k]]), texts(w[["cells"]]), info = id)
          unit <- cols[["unit"]][[match(k, cols[["name"]])]]
          expect_identical(fact(unit), w[["unit"]], info = id)
        }
        if (!is.null(want[["selections"]])) {
          d <- eval(as.call(list(quote(r8dry_run), call)))
          # R's text of a selection where it differs from the host-neutral
          # text (`r`): a vector is `c(...)` in R and `[...]` in r8.
          in_r <- lapply(want[["selections"]], function(s) {
            s[["each"]] <- s[["r"]] %||% s[["each"]]
            s[["r"]] <- NULL
            s
          })
          expect_identical(
            corpus_json(corpus_selections(d[["selections"]])),
            corpus_json(in_r),
            info = id
          )
        }
      }
    }
  )
  report$close()
})

test_that("calc() holds an expression of the dialect", {
  e <- calc(weight / height^2)
  expect_s3_class(e, "r8_calc")
  expect_identical(format(e), "<r8 calc> weight / height^2")
  expect_identical(
    format(calc(mean(sbp, na.rm = TRUE))),
    "<r8 calc> mean(sbp, na.rm = TRUE)"
  )
  expect_identical(
    format(calc(if (age == 35L) NA else age)),
    "<r8 calc> if (age == 35L) NA else age"
  )
  # each(m) selects the columns that the strings of m name; quote() in
  # package code.
  m <- c("auc", "brier")
  expect_identical(
    calc(median(each(m)))$expr,
    calc(median(each("auc", "brier")))$expr
  )
  expect_identical(calc(quote(mean(auc)))$expr, calc(mean(auc))$expr)
  expect_identical(format(calc(median(each()))), "<r8 calc> median(each())")
  refuses(
    calc(mean(x, trim = 0.1)),
    "unknown_rule_argument"
  )
  refuses(
    calc(mean(x, na.rm = NA)),
    "rule_na_rm"
  )
  # A name is a column's, and `val()` gives the value of the variable.
  flag <- TRUE
  keeps <- FALSE
  expect_identical(
    calc(mean(x, na.rm = val(flag)))$expr,
    calc(mean(x, na.rm = TRUE))$expr
  )
  expect_identical(calc(mean(x, na.rm = val(keeps)))$expr, calc(mean(x))$expr)
  expect_identical(calc(mean(x, na.rm = FALSE))$expr, calc(mean(x))$expr)
  expect_error(
    calc(mean(x, na.rm = flag)),
    "not the name `flag`; write `na.rm = val(flag)` to use its value",
    fixed = TRUE,
    class = "r8_error_rule_na_rm"
  )
})

test_that("the keys of a summary keep their units, descriptions, and flags", {
  r <- r8set(
    Raven(g = c(1, 1, 2), v = c(1, 2, 3)),
    unit = c(g = "kg"),
    description = c(g = "Group")
  )
  s <- r8summarize(r, list(m = calc(mean(v))), by = "g")
  expect_identical(r8columns(s)$unit, c("kg", NA))
  expect_identical(r8columns(s)$description, c("Group", NA))
  # A key of a non-ASCII name keeps its facts, found by its name alone.
  e <- "\u00e9"
  d <- data.frame(v = c(1, 2, 3), g = c(1, 1, 2))
  names(d)[2L] <- e
  r_e <- r8set(
    r8to_raven(d),
    unit = stats::setNames("kg", e),
    description = stats::setNames("Group", e)
  )
  s_e <- r8summarize(r_e, list(m = calc(mean(v))), by = e)
  expect_identical(r8columns(s_e)$name, c(e, "m"))
  expect_identical(r8columns(s_e)$unit, c("kg", NA))
  expect_identical(r8columns(s_e)$description, c("Group", NA))
  # A key that is no column of the table is refused.
  expect_error(
    r8summarize(r, list(m = calc(mean(v))), by = "zz"),
    "`zz` is not a column of the table",
    class = "r8_error_unknown_column"
  )
  # A key may hold an infinite value.
  w <- r8set(
    Raven(v = c(1, 10, 10)),
    list(g = calc(v * 1e308, type = type_double()))
  )
  k <- r8summarize(w, list(n = calc(n())), by = "g")
  expect_identical(k$g, c(1e308, Inf))
  expect_identical(k$n, c(1L, 2L))
  expect_no_error(r8validate(k))
})

test_that("the keys of a summary keep their types, as the id columns of a pivot keep theirs", {
  Labs <- new_table_type(
    "SummaryKeyTypes",
    columns = list(
      id = type_integer(),
      day = type_double(min = 0),
      test = type_character(),
      value = type_double()
    )
  )
  x <- Labs(
    id = c(1L, 1L, 2L),
    day = c(1, 1, 2),
    test = c("a", "b", "a"),
    value = c(1.5, 2, 3)
  )
  s <- r8summarize(x, calcs(n = n()), by = c("id", "day"))
  expect_identical(r8columns(s)$type[1:2], c("integer", "double [0, Inf]"))
  w <- r8pivot(x, "test", by = c("id", "day"), values_from = "value", fill = 0)
  expect_identical(r8columns(w)$type[1:2], r8columns(s)$type[1:2])
  # The dry run states the types that the result keeps.
  d <- r8dry_run(r8summarize(x, calcs(n = n()), by = "id"))
  ch <- as.data.frame(d$columns)
  expect_identical(ch$type[which(ch$column == "id")], "integer")
  # A key of a raven keeps the type that its metadata stores.
  r <- r8to_raven(
    data.frame(g = c(1L, 1L, 2L), v = c(1, 2, 3)),
    types = list(g = type_integer(min = 1L))
  )
  expect_identical(
    r8columns(r8summarize(r, calcs(m = mean(v)), by = "g"))$type[[1L]],
    "integer [1, Inf)"
  )
  # A key of a raven whose metadata stores no type takes the type of its
  # kind; the dry run states each type of the result.
  r <- r8to_raven(data.frame(
    g = c("a", "a", "b"),
    f = factor(c("x", "y", "x")),
    v = c(1, 2, 3)
  ))
  s <- r8summarize(r, calcs(m = mean(v)), by = c("g", "f"))
  d <- r8dry_run(r8summarize(r, calcs(m = mean(v)), by = c("g", "f")))
  ch <- as.data.frame(d$columns)
  cs <- r8columns(s)
  expect_identical(ch$type_to[match(cs$name, ch$to)], cs$type)
  expect_identical(cs$type[[1L]], "character or NA")
})

test_that("a summary by many keys finds each by its name and keeps its type and facts", {
  d <- as.data.frame(stats::setNames(
    lapply(1:40, function(i) c(i, i, i + 1)),
    c(paste0("c", 1:39), "\u00e9")
  ))
  keys <- names(d)[seq(40L, 2L, by = -2L)]
  r <- r8set(
    r8to_raven(d, types = list(c2 = type_double(min = 0))),
    unit = c(c4 = "kg"),
    description = stats::setNames("Last", "\u00e9")
  )
  s <- r8summarize(r, calcs(n = n()), by = keys)
  cs <- r8columns(s)
  expect_identical(cs$name, c(keys, "n"))
  expect_identical(
    cs$type[match(c("c2", "c38"), cs$name)],
    c("double [0, Inf]", "double or NA")
  )
  expect_identical(cs$unit[match("c4", cs$name)], "kg")
  expect_identical(cs$description[[1L]], "Last")
  expect_identical(s$n, c(2L, 1L))
  expect_identical(s$c2, c(2, 3))
})

test_that("r8summarize() gives one row for each group, in the order of the keys", {
  s <- r8summarize(
    vitals(),
    list(
      n = calc(n()),
      sbp = calc(mean(sbp, na.rm = TRUE)),
      sbp_all = calc(mean(sbp)),
      age = calc(median(age))
    ),
    by = "ward"
  )
  expect_identical(class(s)[[1L]], "R8::Raven")
  # The levels, then the missing key.
  expect_identical(as.character(s$ward), c("ICU", "Cardiology", "Oncology", NA))
  expect_identical(levels(s$ward), c("ICU", "Cardiology", "Oncology"))
  expect_identical(s$n, c(3L, 2L, 2L, 1L))
  expect_identical(s$sbp, c(151, 139.5, 118, 122))
  # A mean over a missing cell is missing.
  expect_identical(s$sbp_all, c(NA, 139.5, NA, 122))
  expect_identical(s$age, c(71, 67.5, 54.5, 35))
  expect_identical(
    units_of(s),
    c(ward = NA, n = NA, sbp = "mmHg", sbp_all = "mmHg", age = "year")
  )
})

test_that("two keys order by the first, then the second; strings by code point", {
  x <- vitals()
  s <- r8summarize(
    x,
    list(n = calc(n()), w = calc(max(weight))),
    by = c("sex", "ward")
  )
  expect_identical(s$sex, c("F", "F", "F", "M", "M", "M", "M"))
  expect_identical(
    as.character(s$ward),
    c("ICU", "Cardiology", "Oncology", "ICU", "Cardiology", "Oncology", NA)
  )
  expect_identical(s$w, c(62, 70, 55, 79, 88, 81, 92))
  # Keys by name; a position names the call that gives its name.
  expect_error(
    r8summarize(x, list(n = calc(n())), by = 2L),
    class = "r8_error_value_problems_argument"
  )
})

test_that("a summary without keys is one row, also of no rows", {
  x <- vitals()
  s <- r8summarize(
    x,
    list(
      n = calc(n()),
      w = calc(sum(weight)),
      first = calc(min(day, na.rm = TRUE)),
      high = calc(count(sbp > 130)),
      high_present = calc(count(sbp > 130, na.rm = TRUE)),
      bmi = calc(sum(weight) / sum(height^2))
    )
  )
  expect_identical(nrow(s), 1L)
  expect_identical(s$n, 8L)
  expect_identical(s$w, 585)
  expect_identical(s$first, as.Date("2020-01-01"))
  # A count over a missing condition is missing, as sum() in R.
  expect_identical(s$high, NA_integer_)
  expect_identical(s$high_present, 3L)
  none <- x[integer(), ]
  # The mean of no numbers is NaN, with a message, and their largest is missing.
  sums <- calcs(n = n(), w = sum(weight), m = mean(weight), top = max(weight))
  z <- computed_nan(r8summarize(none, sums))
  expect_identical(c(z$n, z$w, z$m, z$top), c(0, 0, NaN, NA))
  expect_identical(
    nrow(r8summarize(none, list(n = calc(n())), by = "ward")),
    0L
  )
})

test_that("the aggregates of spread, position, and counts agree with R", {
  x <- vitals()
  sex <- c("F", "M", "M", "F", "F", "M", "F", "M")
  age <- c(71L, 58L, 64L, 49L, 77L, 35L, 82L, 60L)
  weight <- c(62, 88, 79, 55, 70, 92, 58, 81)
  sbp <- c(142, 128, NA, 118, 151, 122, 160, NA)
  by_sex <- function(v, f) unname(vapply(split(v, sex), f, numeric(1L)))
  s <- r8summarize(
    x,
    list(
      sd = calc(sd(weight)),
      var = calc(var(weight)),
      q90 = calc(quantile(age, 0.9)),
      q50 = calc(quantile(sbp, probs = 0.5, na.rm = TRUE)),
      values = calc(n_distinct(sbp)),
      present = calc(n_distinct(sbp, na.rm = TRUE)),
      missing = calc(na_count(sbp)),
      first = calc(first(sbp)),
      last = calc(last(sbp, na.rm = TRUE)),
      day = calc(last(day)),
      ward = calc(first(ward))
    ),
    by = "sex"
  )
  expect_equal(s$sd, by_sex(weight, stats::sd))
  expect_equal(s$var, by_sex(weight, stats::var))
  # R's type 7, by the same operations as quantile().
  expect_identical(
    s$q90,
    by_sex(age, function(v) stats::quantile(v, 0.9, names = FALSE))
  )
  expect_identical(
    s$q50,
    by_sex(sbp, function(v) {
      stats::quantile(v, 0.5, na.rm = TRUE, names = FALSE)
    })
  )
  # The missing cells count as one value, as in dplyr::n_distinct().
  expect_identical(s$values, c(4L, 3L))
  expect_identical(s$present, c(4L, 2L))
  expect_identical(s$missing, c(0L, 2L))
  expect_identical(s$first, c(142, 128))
  expect_identical(s$last, c(160, 122))
  expect_identical(s$day, as.Date(c("2020-01-07", "2020-01-06")))
  # A factor's cell is its label.
  expect_identical(s$ward, c("ICU", "Cardiology"))
  expect_identical(
    units_of(s)[c("sd", "var", "q90", "first")],
    c(sd = "kg", var = NA, q90 = "year", first = "mmHg")
  )
})

test_that("the median, quantile, sd, and var of a column are those of an expression of it", {
  x <- Raven(
    k = rep(1:4, each = 3L),
    v = c(1, NA, 3, 4, NaN, 6, 7, 8, 9, NaN, NA, 2)
  )
  of_column <- calcs(
    m = median(v),
    q = quantile(v, 0.5),
    s = sd(v),
    w = var(v),
    mr = median(v, na.rm = TRUE),
    qr = quantile(v, 0.25, na.rm = TRUE),
    sr = sd(v, na.rm = TRUE),
    wr = var(v, na.rm = TRUE)
  )
  of_expression <- calcs(
    m = median(v + 0),
    q = quantile(v + 0, 0.5),
    s = sd(v + 0),
    w = var(v + 0),
    mr = median(v + 0, na.rm = TRUE),
    qr = quantile(v + 0, 0.25, na.rm = TRUE),
    sr = sd(v + 0, na.rm = TRUE),
    wr = var(v + 0, na.rm = TRUE)
  )
  # The spread of the one number of group 4 is NaN.
  a <- computed_nan(r8summarize(x, of_column, by = "k"))
  b <- computed_nan(r8summarize(x, of_expression, by = "k"))
  for (n in c("m", "q", "s", "w", "mr", "qr", "sr", "wr")) {
    expect_identical(a[[n]], b[[n]])
  }
  # A missing cell makes its group missing, and a NaN without one makes it
  # NaN; na.rm leaves both out.
  expect_identical(a$m, c(NA, NaN, 8, NA))
  expect_identical(a$mr, c(2, 5, 8, 2))
  expect_identical(a$sr, c(sqrt(2), sqrt(2), 1, NaN))
  whole <- r8summarize(x, of_column)
  expect_identical(whole$m, NA_real_)
  expect_identical(whole$mr, stats::median(c(1, 3, 4, 6, 7, 8, 9, 2)))
})

test_that("the element-wise words agree with R", {
  x <- vitals()
  age <- c(71L, 58L, 64L, 49L, 77L, 35L, 82L, 60L)
  weight <- c(62, 88, 79, 55, 70, 92, 58, 81)
  height <- c(1.5, 2, 1.75, 1.5, 1.25, 2, 1.5, 1.75)
  sbp <- c(142, 128, NA, 118, 151, 122, 160, NA)
  y <- r8set(
    x,
    list(
      lg = calc(log10(weight)),
      l2 = calc(log2(height)),
      l1 = calc(log1p(age)),
      sg = calc(sign(age - 60L)),
      tr = calc(trunc(height * 3)),
      fin = calc(is.finite(sbp)),
      co = calc(sbp %??% 120)
    )
  )
  expect_equal(y$lg, log10(weight))
  expect_equal(y$l2, log2(height))
  expect_equal(y$l1, log1p(age))
  expect_identical(y$sg, sign(age - 60))
  expect_identical(y$tr, trunc(height * 3))
  expect_identical(y$fin, is.finite(sbp))
  expect_identical(y$co, ifelse(is.na(sbp), 120, sbp))
  expect_identical(units_of(y)[["co"]], "mmHg")
  expect_message(
    y <- r8set(x, list(l = calc(log2(age - 60L)))),
    "logarithm of a negative number",
    class = "r8_info_calculation_nan"
  )
  expect_identical(y$l, suppressWarnings(log2(age - 60)))
})

test_that("quantile() takes one probability, and na_count() no na.rm", {
  x <- vitals()
  refuses(
    r8summarize(x, list(q = calc(quantile(age)))),
    "expression_problems"
  )
  refuses(
    r8summarize(x, list(q = calc(quantile(age, c(0.1, 0.9))))),
    "expression_problems"
  )
  refuses(
    r8summarize(x, list(q = calc(quantile(age, 1.5)))),
    "expression_problems"
  )
  refuses(calc(quantile(age, 0.9, type = 8)), "unknown_rule_argument")
  refuses(calc(na_count(sbp, na.rm = TRUE)), "rule_na_rm")
  refuses(calc(n_nonmissing(sbp, na.rm = TRUE)), "rule_na_rm")
  refuses(r8summarize(x, list(s = calc(sd(sex)))), "expression_problems")
})

test_that("omit_missing() leaves out NA and keeps NaN, and na.rm leaves out both", {
  x <- r8to_raven(data.frame(g = c("a", "a", "b"), v = c(1, NA, 3)))
  s <- r8summarize(
    x,
    calcs(
      m = mean(omit_missing(v)),
      n = n_nonmissing(v),
      top = max(omit_missing(v), 2)
    ),
    by = "g"
  )
  expect_identical(s$m, c(1, 3))
  expect_identical(s$n, c(1L, 1L))
  expect_identical(s$top, c(2, 3))
  y <- r8to_raven(data.frame(v = c(1, NaN, NA)))
  of_y <- function(e) r8summarize(y, list(v = e))$v
  expect_identical(of_y(calc(mean(omit_missing(v)))), NaN)
  expect_identical(of_y(calc(mean(v, na.rm = TRUE))), 1)
  expect_identical(of_y(calc(n_nonmissing(v))), 2L)
  refuses(r8set(x, calcs(w = omit_missing(v))), "expression_problems")
  refuses(
    r8summarize(x, calcs(w = max(omit_missing(v), v))),
    "expression_problems"
  )
  kept <- r8filter(x, rule((v >= mean(omit_missing(v))) %??% FALSE))
  expect_identical(kept$v, 3)
})

test_that("require_nonmissing() is its value, and an error of a missing cell", {
  x <- r8to_raven(data.frame(v = c(1, NaN, NA), k = 1:3))
  expect_identical(r8set(x, calcs(w = require_nonmissing(k)))$w, 1:3)
  e <- refuses(
    r8set(x, calcs(w = require_nonmissing(v))),
    "expression_no_value"
  )
  expect_match(
    conditionMessage(e),
    "`w` has no value in row 3, where `require_nonmissing()` was given a missing value.",
    fixed = TRUE
  )
  expect_match(conditionMessage(e), "as in `x %??% 0`", fixed = TRUE)
})

test_that("a summary reads cells within aggregates, and is named apart from its keys", {
  x <- vitals()
  refuses(r8summarize(x, list(a = calc(age + 1))), "expression_problems")
  refuses(
    r8summarize(x, list(ward = calc(n())), by = "ward"),
    "entry_problems"
  )
  refuses(
    calc(n(na.rm = TRUE)),
    "rule_na_rm"
  )
  refuses(
    r8summarize(x, list(n = calc(n())), by = "wards"),
    "unknown_column"
  )
  refuses(
    r8summarize(x, list(n = 1)),
    "not_calc"
  )
  refuses(aggregate(x), "aggregate_of_table")
})

test_that("r8set() stores the columns that calc() computes, over groups with `by`", {
  x <- vitals()
  y <- r8set(
    x,
    list(
      bmi = calc(weight / height^2),
      n_ward = calc(n()),
      excess = calc(sbp - mean(sbp, na.rm = TRUE)),
      flag = calc(if (is.na(sbp)) NA else sbp > 140)
    ),
    by = "ward"
  )
  expect_identical(y$bmi, x$weight / x$height^2)
  expect_identical(y$n_ward, c(3L, 2L, 3L, 2L, 2L, 1L, 3L, 2L))
  base_mean <- ave(x$sbp, addNA(x$ward), FUN = function(v) {
    mean(v, na.rm = TRUE)
  })
  expect_equal(y$excess, x$sbp - base_mean)
  expect_identical(y$flag, c(TRUE, FALSE, NA, FALSE, TRUE, FALSE, TRUE, NA))
  # A quotient has no unit; a difference of mmHg is in mmHg.
  u <- units_of(y)
  expect_true(is.na(u[["bmi"]]))
  expect_identical(u[["excess"]], "mmHg")
  # Without `by`, an aggregate is over all rows.
  z <- r8set(x, list(share = calc(weight / sum(weight))))
  expect_equal(sum(z$share), 1)
  # A division by 0 is infinite, as in R, and a power without a value is NaN.
  expect_no_message(d <- r8set(x, list(d = calc(weight / (age - age))))$d)
  expect_identical(d, x$weight / 0)
  expect_message(
    r <- r8set(x, list(r = calc((-weight)^0.5)))$r,
    "`r` is NaN in 8 of 8 rows",
    class = "r8_info_calculation_nan"
  )
  expect_identical(is.nan(r), rep(TRUE, 8L))
  refuses(calc(sbp == NA), "rule_compares_na")
  refuses(
    r8set(x, list(a = x$age), by = "ward"),
    "by_without_aggregate"
  )
})

test_that("the values of `if` are of one type, numbers of one unit", {
  x <- vitals()
  e <- refuses(
    r8set(x, list(z = calc(if (age > 60L) sex else day))),
    "expression_problems"
  )
  expect_identical(e$problems$code, "rule_type")
  expect_match(conditionMessage(e), "values of one type", fixed = TRUE)
  expect_match(conditionMessage(e), "a string and a date", fixed = TRUE)
  e <- refuses(
    r8set(x, list(z = calc(if (age > 60L) weight else height))),
    "expression_problems"
  )
  expect_identical(e$problems$code, "rule_unit")
  # A text beside a date is read as a date.
  d <- r8set(x, list(z = calc(if (is.na(day)) "2020-01-01" else day)))
  expect_identical(d$z, replace(x$day, is.na(x$day), as.Date("2020-01-01")))
  # A factor's label and a string give a string.
  s <- r8set(x, list(z = calc(if (age > 60L) ward else sex)))
  expect_identical(
    s$z,
    c("ICU", "M", "ICU", "F", "Cardiology", "M", "ICU", "M")
  )
  # A number without a unit takes the other value's.
  expect_identical(
    units_of(r8set(x, list(z = calc(if (age > 60L) weight else 70))))[["z"]],
    "kg"
  )
})

test_that("r8map() maps calc() over the columns that each() selects, under their names", {
  x <- vitals()
  m <- r8map(x, calc(median(each("age", "weight"))), by = "ward")
  expect_identical(names(m), c("ward", "age", "weight"))
  expect_identical(m$age, c(71, 67.5, 54.5, 35))
  expect_identical(m$weight, c(62, 79, 68, 92))
  expect_identical(
    units_of(m)[c("age", "weight")],
    c(age = "year", weight = "kg")
  )
  # The same call as a summary of each column.
  s <- r8summarize(
    x,
    list(age = calc(median(age)), weight = calc(median(weight))),
    by = "ward"
  )
  expect_true(r8equal(m, s))
  # each() without arguments selects every column that is not a key.
  all <- r8map(
    x[c("ward", "age", "weight", "sbp")],
    calc(max(each(), na.rm = TRUE)),
    by = "ward"
  )
  expect_identical(names(all), c("ward", "age", "weight", "sbp"))
  refuses(r8map(x, calc(mean(age))), "entry_problems")
  refuses(
    r8map(x, calc(n_distinct(each("ward"))), by = "ward"),
    "entry_problems"
  )
})

test_that("r8map() calls a typed function on each column of each group, as a direct call", {
  op <- options(r8.namespace = "maps")
  on.exit(options(op))
  x <- vitals()
  spread <- new_function(
    "spread",
    function(v = arg(type_vec(type_double()))) max(v) - min(v),
    return_type = type_double()
  )
  m <- ran_in_r(r8map(x, calc(spread(each("weight", "height"))), by = "sex"))
  expect_identical(m$sex, c("F", "M"))
  expect_identical(m$weight, c(15, 13))
  expect_identical(m$height, c(0.25, 0.25))
  # A group with a missing cell is the error of a direct call.
  e <- expect_error(
    r8map(x, calc(spread(each("sbp"))), by = "sex"),
    class = "r8_error_calc_call_failed"
  )
  expect_match(
    conditionMessage(e),
    paste0(
      "`sbp` calls `",
      attr(spread, "r8_function"),
      "()` in the group `sex` = \"M\""
    ),
    fixed = TRUE
  )
  expect_s3_class(e$parent, "r8_argument_error")
  expect_error(
    spread(x$sbp[x$sex == "M"]),
    class = "r8_error_value_problems_argument"
  )
  # On a table, calc() gives each other argument; `args` is refused.
  scaled <- new_function(
    "scaled",
    function(v = arg(type_vec(type_double())), by = arg(type_double(), 1)) {
      sum(v) * by
    },
    return_type = type_double()
  )
  expect_identical(
    ran_in_r(r8map(x, calc(scaled(each("weight"), by = 2)), by = "sex"))$weight,
    2 * c(sum(x$weight[x$sex == "F"]), sum(x$weight[x$sex == "M"]))
  )
  refuses(r8map(x, scaled, args = list(by = 2)), "args_of_table")
  refuses(
    r8map(x, calc(scaled(each("weight"), by = c(1, 2)))),
    "expression_problems"
  )
  refuses(r8map(x, median, by = "ward"), "method_missing")
})

test_that("calc() calls a typed function, once over all rows or for each group", {
  op <- options(r8.namespace = "calls")
  on.exit(options(op))
  x <- vitals()
  trimmed_mean <- new_function(
    "trimmed_mean",
    function(v = arg(type_vec(type_double())), trim = arg(type_double(), 0)) {
      mean(v, trim = trim)
    },
    return_type = type_double()
  )
  q <- attr(trimmed_mean, "r8_function")
  e <- calc(trimmed_mean(weight, trim = 0.25))
  expect_identical(
    format(e),
    paste0("<r8 calc> ", q, "(v = weight, trim = 0.25)")
  )
  s <- ran_in_r(r8summarize(
    x,
    list(
      tm = calc(trimmed_mean(weight, trim = 0.25)),
      m = calc(trimmed_mean(weight)),
      gap = calc(trimmed_mean(weight) - mean(weight))
    ),
    by = "sex"
  ))
  f <- x$weight[x$sex == "F"]
  m <- x$weight[x$sex == "M"]
  expect_identical(s$tm, c(mean(f, trim = 0.25), mean(m, trim = 0.25)))
  expect_identical(s$m, c(mean(f), mean(m)))
  expect_equal(s$gap, c(0, 0))
  # The result has no unit; an argument may be an expression of cells.
  expect_identical(unname(units_of(s)[c("tm", "m")]), c(NA_character_, NA))
  expect_identical(
    ran_in_r(r8summarize(x, list(b = calc(trimmed_mean(weight / height^2)))))$b,
    mean(x$weight / x$height^2)
  )
  # Over all rows, and over the row's group with `by`.
  y <- ran_in_r(r8set(x, list(d = calc(weight - trimmed_mean(weight)))))
  expect_equal(y$d, x$weight - mean(x$weight))
  y <- ran_in_r(
    r8set(x, list(d = calc(weight - trimmed_mean(weight))), by = "sex")
  )
  expect_equal(y$d, x$weight - ave(x$weight, x$sex))
  # A typed function as `f` is the map of calc(f(each())).
  y <- x[c("sex", "weight", "height")]
  expect_identical(
    ran_in_r(r8map(y, calc(trimmed_mean(each())), by = "sex")),
    ran_in_r(r8map(y, trimmed_mean, by = "sex"))
  )
  # A name of the dialect comes first: `mean` is the dialect's.
  mean <- new_function(
    "mean",
    function(v = arg(type_vec(type_double()))) -1,
    return_type = type_double()
  )
  expect_identical(
    r8summarize(x, list(m = calc(mean(weight))))$m,
    base::mean(x$weight)
  )
})

test_that("a call in calc() is checked as a direct call", {
  op <- options(r8.namespace = "calls")
  on.exit(options(op))
  x <- vitals()
  spread <- new_function(
    "spread",
    function(v = arg(type_vec(type_double()))) max(v) - min(v),
    return_type = type_double()
  )
  present <- new_function(
    "present",
    function(v = arg(type_vec(type_double(allow_missing = TRUE)))) {
      sum(!is.na(v))
    },
    return_type = type_integer()
  )
  # A group with a missing cell is the error of a direct call.
  e <- expect_error(
    r8summarize(x, list(s = calc(spread(sbp))), by = "sex"),
    class = "r8_error_calc_call_failed"
  )
  expect_match(
    conditionMessage(e),
    paste0(
      "`s` calls `",
      attr(spread, "r8_function"),
      "()` in the group `sex` = \"M\""
    ),
    fixed = TRUE
  )
  expect_s3_class(e$parent, "r8_argument_error")
  # A function of cells with `allow_missing = TRUE` receives them.
  expect_identical(
    ran_in_r(r8summarize(x, list(n = calc(present(sbp))), by = "sex"))$n,
    c(4L, 2L)
  )
  # An error of the body stops the call at its group.
  fails <- new_function(
    "fails",
    function(v = arg(type_vec(type_double()))) {
      if (length(v) > 2L) stop("too many") else 1
    },
    return_type = type_double()
  )
  e <- expect_error(
    r8summarize(x, list(f = calc(fails(weight))), by = "ward"),
    class = "r8_error_calc_call_failed"
  )
  expect_match(
    conditionMessage(e),
    "in the group `ward` = \"ICU\", which failed. [calc_call_failed]\n       Cause: too many",
    fixed = TRUE
  )
  expect_identical(conditionMessage(e$parent), "too many")
  # The first suggestion of the cause keeps its call beside its gloss.
  writes <- new_function(
    "writes",
    function(v = arg(type_vec(type_double()))) {
      r8write(list(1), "a.r8d")
      1
    },
    return_type = type_double()
  )
  e <- expect_error(
    r8summarize(x, list(f = calc(writes(weight)))),
    class = "r8_error_calc_call_failed"
  )
  expect_identical(
    e$suggestions[[1L]]$call,
    "r8write(do.call(Raven, list(1)), file = file)"
  )
  expect_identical(e$suggestions, e$parent$suggestions[1L])
})

test_that("the group of a failed call is named by keys that tell it apart", {
  op <- options(r8.namespace = "group_keys")
  on.exit(options(op))
  fails_at <- new_function(
    "fails_at",
    function(v = arg(type_vec(type_double()))) {
      if (any(v > 1)) stop("too large") else 1
    },
    return_type = type_double()
  )
  group_of <- function(x, by) {
    e <- tryCatch(
      r8summarize(x, list(f = calc(fails_at(v))), by = by),
      error = identity
    )
    sub(".*in the group (.*), which failed.*", "\\1", conditionMessage(e))
  }
  # Two doubles that differ past 7 digits are two keys, each in its shortest
  # exact form.
  x <- Raven(k = c(0.1 + 0.2, 0.3), v = c(1, 2))
  expect_identical(group_of(x, "k"), "`k` = 0.3")
  x <- Raven(k = c(0.3, 0.1 + 0.2), v = c(1, 2))
  expect_identical(group_of(x, "k"), "`k` = 0.30000000000000004")
  # A date-time is its instant in UTC, a date its day, a missing key NA, and
  # a text is escaped.
  t <- as.POSIXct("2026-12-01 10:00:00", tz = "UTC")
  x <- Raven(
    t = t,
    d = as.Date("2026-12-01"),
    s = "a\"b",
    n = NA_integer_,
    v = 2
  )
  expect_identical(
    group_of(x, c("t", "d", "s", "n")),
    "`t` = 2026-12-01T10:00:00.000000Z, `d` = 2026-12-01, `s` = \"a\\\"b\", `n` = NA"
  )
})

test_that("a call whose arguments R8 checks gives the values and errors of a direct call", {
  op <- options(r8.namespace = "prechecked")
  on.exit(options(op))
  x <- vitals()
  calls <- 0L
  spread <- new_function(
    "spread",
    function(v = arg(type_vec(type_double()))) {
      calls <<- calls + 1L
      max(v) - min(v)
    },
    return_type = type_double()
  )
  expect_true(is.function(attr(spread, "r8_prechecked")))
  # Each call runs the body once; the groups of ward are ICU, Cardiology,
  # Oncology, and the missing ward.
  m <- ran_in_r(r8map(x, calc(spread(each("weight", "height"))), by = "ward"))
  expect_identical(calls, 8L)
  expect_identical(m$weight, c(21, 18, 26, 0))
  expect_identical(m$height, c(0.25, 0.75, 0.25, 0))
  # The function without the closure that receives checked arguments checks
  # each call itself, with the same values.
  plain <- spread
  attr(plain, "r8_prechecked") <- NULL
  expect_identical(
    ran_in_r(r8map(x, calc(plain(each("weight"))), by = "ward"))$weight,
    m$weight
  )
  expect_identical(calls, 12L)
  # An argument that its type converts goes through the function's own check.
  expect_identical(
    converted(ran_in_r(r8map(x, calc(spread(each("age"))), by = "sex")))$age,
    c(33, 29)
  )
  # The result passes the return type, also the value of return(), and is
  # converted as a direct call's.
  early <- new_function(
    "early",
    function(v = arg(type_vec(type_double()))) {
      if (length(v) == 1L) {
        return("one")
      }
      mean(v)
    },
    return_type = type_double()
  )
  e <- expect_error(
    r8map(x, calc(early(each("weight"))), by = "ward"),
    class = "r8_error_calc_call_failed"
  )
  direct <- tryCatch(early(92), error = identity)
  expect_identical(class(e$parent), class(direct))
  group_size <- new_function(
    "group_size",
    function(v = arg(type_vec(type_double()))) length(v),
    return_type = type_double()
  )
  n <- converted(ran_in_r(r8map(
    x,
    calc(group_size(each("weight"))),
    by = "ward"
  )))
  expect_identical(n$weight, c(3, 2, 2, 1))
  # The function's rules hold for each call.
  heavy <- new_function(
    "heavy",
    function(v = arg(type_vec(type_double()))) mean(v),
    rules = list(rule(
      min(v) > 56,
      description = "Each weight is above 56.",
      id = "HEAVY"
    )),
    return_type = type_double()
  )
  e <- expect_error(
    r8map(x, calc(heavy(each("weight"))), by = "ward"),
    class = "r8_error_calc_call_failed"
  )
  expect_match(
    conditionMessage(e),
    "in the group `ward` = \"Oncology\"",
    fixed = TRUE
  )
  expect_s3_class(e$parent, "r8_argument_error")
})

test_that("calc() refuses a call that the declaration of its function does not admit", {
  op <- options(r8.namespace = "calls")
  on.exit(options(op))
  x <- vitals()
  scaled <- new_function(
    "scaled",
    function(v = arg(type_vec(type_double())), by = arg(type_double(), 1)) {
      sum(v) * by
    },
    return_type = type_double()
  )
  q <- attr(scaled, "r8_function")
  refuses(
    r8summarize(x, list(s = calc(scaled(weight, by = height)))),
    "expression_problems"
  )
  refuses(
    r8summarize(x, list(s = calc(scaled(2)))),
    "expression_problems"
  )
  k <- 2
  expect_identical(
    ran_in_r(r8summarize(x, list(s = calc(scaled(weight, by = val(k))))))$s,
    2 * sum(x$weight)
  )
  refuses(
    calc(scaled(weight, w = 1)),
    "rule_expression_failed"
  )
  # An argument that the call leaves out is `NULL` in the body.
  later <- new_function(
    "later",
    function(
      v = arg(type_vec(type_double())),
      k = arg(optional(type_double()), description = "The length of `v`.")
    ) {
      if (is.null(k)) as.double(length(v)) else k
    },
    return_type = type_double()
  )
  expect_identical(
    ran_in_r(r8summarize(x, list(s = calc(later(weight)))))$s,
    as.double(length(x$weight))
  )
  expect_identical(
    ran_in_r(r8summarize(x, list(s = calc(later(weight, k = 3)))))$s,
    3
  )
  # One value of a scalar type.
  centered <- new_function(
    "centered",
    function(v = arg(type_vec(type_double()))) v - mean(v),
    return_type = type_vec(type_double())
  )
  refuses(
    r8summarize(x, list(s = calc(centered(weight)))),
    "expression_problems"
  )
  # `stats::sd()` is the word `sd()`; another function of stats is no word.
  refuses(
    calc(stats::mad(weight)),
    "calc_host_function"
  )
  # A rule and a computed field call no function.
  refuses(
    rule(scaled(weight) > 0),
    "rule_calls_typed_function"
  )
  expect_error(
    new_struct(
      "Dosed",
      fields = list(
        mg = type_vec(type_double()),
        g = field(type_double(allow_missing = TRUE), compute = calc(scaled(mg)))
      )
    ),
    class = "r8_error_declaration_failed"
  )
})

test_that("a typed function in calc() reads each column that it names, by any name", {
  op <- options(r8.namespace = "calls")
  on.exit(options(op))
  gap <- new_function(
    "gap",
    function(
      a = arg(type_vec(type_double())),
      b = arg(type_vec(type_double()))
    ) {
      mean(a) - mean(b)
    },
    return_type = type_double()
  )
  x <- r8to_raven(stats::setNames(
    list(c(1, 2, 3, 4), c(4, 3, 2, 0), c(1L, 1L, 2L, 2L)),
    c("a", "\u00e9", "g")
  ))
  e <- as.name("\u00e9")
  s <- ran_in_r(r8summarize(
    x,
    list(d = eval(bquote(calc(gap(a, .(e)))))),
    by = "g"
  ))
  expect_identical(s$d, c(1.5 - 3.5, 3.5 - 1))
  y <- ran_in_r(r8set(x, list(d = eval(bquote(calc(gap(.(e), a)))))))
  expect_identical(y$d, rep(2.25 - 2.5, 4L))
})

test_that("a summary and a computed column read the columns that they name, by any name", {
  e <- as.name("\u00e9")
  d <- data.frame(g = c(1L, 1L, 2L), v = c(1, 2, 3), w = c(10, 20, 30))
  names(d)[3L] <- as.character(e)
  x <- r8to_raven(d)
  s <- eval(bquote(
    r8summarize(x, list(m = calc(mean(.(e))), n = calc(sum(v))), by = "g")
  ))
  expect_identical(s$m, c(15, 30))
  expect_identical(s$n, c(3, 3))
  y <- eval(bquote(r8set(x, list(z = calc(.(e) + v)))))
  expect_identical(y$z, c(11, 22, 33))
  # A name that is no column reads every name for its refusal.
  refuses(
    r8summarize(x, list(m = calc(mean(zz))), by = "g"),
    "expression_problems"
  )
})

test_that("the refusal of an R function in calc() declares a typed function to paste", {
  x <- Raven(
    ward = c("a", "a", "b"),
    dbl = c(1.5, NA, 3),
    int = c(1L, 2L, NA),
    chr = c("p", NA, "q"),
    lgl = c(TRUE, NA, FALSE),
    fct = factor(c("u", "v", "u")),
    day = as.Date("2026-01-01") + c(0, NA, 2),
    at = as.POSIXct("2026-01-01", tz = "UTC") + c(0, 60, NA)
  )
  # The code of the suggestion, without its gloss.
  declared <- function(expr) {
    e <- tryCatch(expr, error = identity)
    expect_s3_class(e, "r8_error_calc_host_function")
    s <- e[["suggestions"]][[1L]]
    substr(s[["text"]], 1L, nchar(s[["text"]]) - nchar(s[["gloss"]]) - 1L)
  }
  # Each base type: the declaration, pasted, takes the column's cells.
  for (col in c("dbl", "int", "chr", "lgl", "fct", "day", "at")) {
    cells <- function(v) as.double(length(v))
    summary <- bquote(
      r8summarize(x, calcs(n = cells(.(as.name(col)))), by = "ward")
    )
    code <- declared(eval(summary))
    eval(parse(text = code))
    expect_s3_class(cells, "r8_function")
    expect_identical(ran_in_r(eval(summary))[["n"]], c(2, 1), label = col)
  }
  # A function of a package is called by its qualified name, one parameter
  # for each argument of the call.
  double_cells <- "type_vec(type_double(allow_missing = TRUE))"
  double_result <- "type_double(allow_missing = TRUE)"
  expect_identical(
    declared(
      r8summarize(x, calcs(m = stats::mad(dbl, constant = 1)), by = "ward")
    ),
    paste0(
      "mad <- new_function(\"mad\", function(x = arg(",
      double_cells,
      "), constant = arg(type_double())) stats::mad(x, constant = constant), return_type = ",
      double_result,
      ")"
    )
  )
  # Another function keeps its body and its parameters but `...`, each with
  # its default.
  spread <- function(v, trim = 0.1, ...) sd(v) / mean(v, trim = trim)
  expect_identical(
    declared(r8summarize(x, calcs(m = spread(dbl)), by = "ward")),
    paste0(
      "spread <- new_function(\"spread\", function(v = arg(",
      double_cells,
      "), trim = arg(type_double(), default = 0.1)) sd(v)/mean(v, trim = trim), return_type = ",
      double_result,
      ")"
    )
  )
  # An each() gives the type of the columns it selects.
  expect_match(
    declared(r8set(x, list(m = calc(mad(each(base_type = "double")))))),
    paste0("function(x = arg(", double_cells, "))"),
    fixed = TRUE
  )
  # Without a table at hand, the suggestion names the type to check.
  e <- tryCatch(calc(stats::mad(dbl)), error = identity)
  expect_identical(
    e[["suggestions"]][[1L]][["gloss"]],
    "declares it as a typed function; check its return type and the type of `x`"
  )
})

test_that("the calls of a typed function whose body is R code state their cost", {
  x <- Raven(
    ward = c("a", "a", "b", "b"),
    alpha = c(1, 2, 3, 5),
    beta = c(3, 4, 5, 9)
  )
  spread <- declare_in(
    "costs",
    new_function(
      "spread",
      function(v = arg(type_vec(type_double()))) max(v) - min(v),
      return_type = type_double()
    )
  )
  command_end()
  m <- expect_message(
    r8summarize(x, calcs(spread(each(base_type = "double"))), by = "ward"),
    class = "r8_cost"
  )
  expect_s3_class(m, "r8_info_calls_in_host")
  expect_identical(m[["function_name"]], "R8::summarize")
  expect_identical(
    conditionMessage(m),
    paste0(
      "`costs::spread()` ran in R, on one thread: 4 calls, over 2 groups and ",
      "2 columns. [calls_in_host]\n",
      "  Suggestion: use a function of calc(), such as mean(), or a typed function whose body ",
      "is in Rust, which R8 calls without R\n"
    )
  )
  m <- expect_message(
    r8set(x, list(d = calc(alpha - spread(alpha))), by = "ward"),
    class = "r8_cost"
  )
  expect_identical(m[["function_name"]], "R8::set")
  expect_match(
    conditionMessage(m),
    "2 calls, over 2 groups and 1 column",
    fixed = TRUE
  )
  m <- expect_message(r8map(x, spread, by = "ward"), class = "r8_cost")
  expect_identical(m[["function_name"]], "R8::map")
  expect_null(command_end())
  # A command prints the first message of each table function and counts its
  # further calls.
  out <- printed(
    for (i in 1:3) {
      r8summarize(x, calcs(m = spread(alpha)), by = "ward")
    }
  )
  expect_length(out, 2L)
  expect_identical(
    command_end(),
    "Typed functions ran in R in 2 further calls of `r8summarize()`. [calls_in_host_repeated]\n"
  )
  # 0 writes no message, and the words of the dialect raise none.
  expect_silent(
    r8summarize(x, calcs(m = spread(alpha)), by = "ward", verbosity = 0L)
  )
  expect_silent(
    r8set(x, list(d = calc(spread(alpha))), by = "ward", verbosity = 0L)
  )
  expect_silent(r8map(x, spread, by = "ward", verbosity = 0L))
  expect_silent(
    r8summarize(x, calcs(m = max(alpha) - min(alpha)), by = "ward")
  )
  expect_null(command_end())
})

test_that("r8map() applies to a declared table as to a raven", {
  op <- options(r8.namespace = "maps")
  on.exit(options(op))
  Visits <- new_table_type(
    "Visits",
    columns = list(
      ward = type_character(),
      age = column(type_double(), unit = "year")
    ),
    open = TRUE
  )
  v <- r8convert(
    data.frame(
      ward = c("a", "b", "a"),
      age = c(30, 40, 50),
      w = c(1, 2, 3)
    ),
    Visits
  )
  m <- r8map(v, calc(mean(each())), by = "ward")
  expect_identical(class(m)[[1L]], "R8::Raven")
  expect_identical(m$age, c(40, 40))
  expect_identical(m$w, c(2, 2))
  expect_identical(units_of(m)[["age"]], "year")
})

test_that("a computed field takes calc()", {
  op <- options(r8.namespace = "maps")
  on.exit(options(op))
  Dose <- new_struct(
    "Dose",
    fields = list(
      mg = type_double(),
      g = field(type_double(allow_missing = TRUE), compute = calc(mg / 1000))
    )
  )
  expect_identical(r8resolve(Dose(mg = 250))$g, 0.25)
  refuses(
    field(type_double(allow_missing = TRUE), compute = mg / 1000),
    "argument_not_calc"
  )
})

test_that("a key of NaN is a group of its own, after the numbers and before the missing cells", {
  x <- r8to_raven(
    data.frame(k = c(1, NaN, NA, NaN, -0, 0), v = c(1, 2, 3, 4, 5, 6))
  )
  sums <- list(n = calc(n()), total = calc(sum(v)))
  s <- r8summarize(x, sums, by = "k")
  expect_identical(s$n, c(2L, 1L, 2L, 1L))
  expect_identical(s$total, c(11, 1, 6, 3))
  # The group of 0 and -0 shows 0.
  expect_identical(1 / s$k[[1L]], Inf)
  expect_identical(s$k[[2L]], 1)
  expect_identical(is.nan(s$k), c(FALSE, FALSE, TRUE, FALSE))
  expect_identical(is.na(s$k), c(FALSE, FALSE, TRUE, TRUE))
  expect_true(r8equal(s, r8summarize(x[6:1, ], sums, by = "k")))
  # The groups of r8set() and r8map() are the same.
  expect_identical(
    r8set(x, list(g = calc(sum(v))), by = "k")$g,
    c(1, 6, 3, 6, 11, 11)
  )
  expect_identical(
    r8map(x, calc(sum(each("v"))), by = "k")$v,
    c(11, 1, 6, 3)
  )
})

test_that("summaries do not depend on the order of the rows", {
  set.seed(146)
  n <- 5000L
  x <- Raven(
    g = sample(c("a", "b", "c", NA), n, TRUE),
    k = sample(1:40, n, TRUE),
    v = c(rnorm(n - 3L) * 10^sample(-5:5, n - 3L, TRUE), 1e16, 1, -1e16)
  )
  sums <- list(
    n = calc(n()),
    s = calc(sum(v)),
    m = calc(mean(v)),
    d = calc(median(v))
  )
  a <- r8summarize(x, sums, by = c("g", "k"))
  b <- r8summarize(x[sample.int(n), ], sums, by = c("g", "k"))
  expect_true(r8equal(a, b))
  # The counts are those of base R, and the medians.
  expect_identical(sum(a$n), n)
  key <- paste(x$g, x$k)
  first <- paste(a$g, a$k)
  expect_identical(a$n, as.integer(table(key)[first]))
  # R's mean of two middle values differs from R8's in the last bits.
  expect_equal(
    a$d,
    as.vector(tapply(x$v, key, median)[first]),
    tolerance = 1e-15
  )
})

test_that("sums over many groups do not depend on the order of the rows", {
  # Above 2,048 groups, each group keeps a bounded sum, and the groups that the
  # bound does not decide are summed exactly.
  set.seed(1460)
  n <- 60000L
  x <- Raven(
    k = sample.int(5000L, n, TRUE),
    v = rnorm(n) * 10^sample(-8:8, n, TRUE)
  )
  sums <- list(s = calc(sum(v)), m = calc(mean(v)))
  a <- r8summarize(x, sums, by = "k")
  b <- r8summarize(x[rev(seq_len(n)), ], sums, by = "k")
  expect_true(r8equal(a, b))
  expect_equal(a$s, as.vector(tapply(x$v, x$k, sum)))
})

test_that("the sums and means of several columns are those of each column alone", {
  # A map or a summary adds 4 columns of one kind in one pass over the rows;
  # each column's sum is its exact sum, rounded once, as the column's alone.
  set.seed(1462)
  n <- 20000L
  x <- Raven(
    k = sample.int(300L, n, TRUE),
    v1 = rnorm(n) * 10^sample(-6:6, n, TRUE),
    v2 = replace(rnorm(n), c(5L, 70L), NA),
    v3 = replace(rnorm(n) * 1e8, 9L, NaN),
    v4 = runif(n),
    v5 = rnorm(n) * 1e-3,
    i1 = sample(c(-1000:1000, NA), n, TRUE),
    i2 = sample.int(10000000L, n, TRUE)
  )
  # On a slow machine a map of this many rows runs past 0.2 s, at which it
  # writes its lines.
  maps <- list(
    m = function(x) r8map(x, calc(mean(each())), by = "k", verbosity = 0L),
    mr = function(x) {
      r8map(x, calc(mean(each(), na.rm = TRUE)), by = "k", verbosity = 0L)
    },
    s = function(x) r8map(x, calc(sum(each())), by = "k", verbosity = 0L),
    sr = function(x) {
      r8map(x, calc(sum(each(), na.rm = TRUE)), by = "k", verbosity = 0L)
    }
  )
  for (f in maps) {
    all <- f(x)
    for (col in setdiff(names(x), "k")) {
      expect_identical(all[[col]], f(r8select(x, c("k", col)))[[col]])
    }
  }
  # A column used twice, and the sum of an expression of it.
  a <- r8summarize(
    x,
    list(
      m = calc(mean(v1)),
      s = calc(sum(v1)),
      e = calc(sum(v1 + 0)),
      sr = calc(sum(v2, na.rm = TRUE)),
      er = calc(sum(v2 + 0, na.rm = TRUE)),
      i = calc(sum(i2))
    ),
    by = "k"
  )
  expect_identical(a$s, a$e)
  expect_identical(a$sr, a$er)
  expect_identical(
    a$m,
    maps$m(r8select(x, c("k", "v1")))$v1
  )
  # A sum of integers is an integer, as in R.
  expect_identical(a$i, as.vector(tapply(x$i2, x$k, sum)))
  # A sum that cancels is exact in each column of a pass.
  y <- Raven(
    k = rep(1:2, each = 4L),
    a = c(1e16, 1, -1e16, 1, 1, 1, 1e16, -1e16),
    b = c(1, 1, 1e16, -1e16, 1e16, 1, -1e16, 1)
  )
  expect_identical(r8map(y, calc(sum(each())), by = "k")$a, c(2, 2))
  expect_identical(r8map(y, calc(mean(each())), by = "k")$b, c(0.5, 0.5))
})

test_that("the minimum and the maximum of a column in one pass are those of each alone", {
  # A call that takes both min() and max() of a column, in one expression or
  # in two, reads the column once for both.
  set.seed(1463)
  n <- 20000L
  x <- Raven(
    k = sample.int(300L, n, TRUE),
    v = replace(rnorm(n), c(5L, 70L), NA),
    w = replace(rnorm(n), 9L, NaN),
    i = sample(c(-1000:1000, NA), n, TRUE)
  )
  both <- r8summarize(
    x,
    list(
      lo = calc(min(v)),
      hi = calc(max(v)),
      lo_r = calc(min(w, na.rm = TRUE)),
      hi_r = calc(max(w, na.rm = TRUE)),
      spread = calc(max(i) - min(i))
    ),
    by = "k"
  )
  alone <- function(e) r8summarize(x, list(y = e), by = "k")$y
  expect_identical(both$lo, alone(calc(min(v))))
  expect_identical(both$hi, alone(calc(max(v))))
  expect_identical(both$lo_r, alone(calc(min(w, na.rm = TRUE))))
  expect_identical(both$hi_r, alone(calc(max(w, na.rm = TRUE))))
  expect_identical(both$spread, alone(calc(max(i))) - alone(calc(min(i))))
  expect_identical(both$hi, as.vector(tapply(x$v, x$k, max)))
  expect_identical(both$lo_r, as.vector(tapply(x$w, x$k, min, na.rm = TRUE)))
  spread <- r8map(
    r8select(x, c("k", "v", "w")),
    calc(max(each()) - min(each())),
    by = "k",
    verbosity = 0L
  )
  expect_identical(spread$v, both$hi - both$lo)
  expect_identical(spread$w, alone(calc(max(w))) - alone(calc(min(w))))
})

test_that("the sums of many small groups are exact, with ties, large numbers, and infinities", {
  # More than 64 groups of at most 2,048 rows take a biased pair. Whole numbers
  # from 2^51 to 2^52 put about one sum in two on a midpoint; one number of
  # 10^300 sets its column's bias far above the other groups' sums, which a
  # pair of TwoSums adds again; magnitudes that double along the rows grow the
  # bias; and a group with an infinity is summed exactly.
  set.seed(1464)
  n <- 40000L
  whole <- 2^51 +
    sample.int(2^31 - 1, n, TRUE) * 2^20 +
    sample.int(2^20, n, TRUE)
  x <- Raven(
    k = sample.int(2000L, n, TRUE),
    ties = whole * sample(c(-1, 1), n, TRUE),
    large = replace(rnorm(n), 777L, 1e300),
    growing = rnorm(n) * 2^(seq_len(n) / 2000),
    special = replace(rnorm(n), c(10L, 20L, 30L, 40L), c(Inf, -Inf, NaN, NA))
  )
  # On a slow machine a map of this many rows runs past 0.2 s, at which it
  # writes its lines.
  sums_of <- function(x) r8map(x, calc(sum(each())), by = "k", verbosity = 0L)
  sums <- sums_of(x)
  means <- r8map(
    x,
    calc(mean(each(), na.rm = TRUE)),
    by = "k",
    verbosity = 0L
  )
  # The same sums in the reverse order of the rows, and on one thread.
  expect_true(r8equal(sums, sums_of(x[rev(seq_len(n)), ])))
  op <- options(r8.n_threads = 1L)
  expect_true(r8equal(sums, sums_of(x)))
  options(op)
  # Each group's sum is the sum of its rows alone, which the pair of TwoSums
  # adds.
  for (key in c(x$k[c(10L, 20L, 30L, 40L, 777L)], 1:5)) {
    rows <- which(x$k == key)
    one <- r8map(x[rows, ], calc(sum(each())))
    for (col in c("ties", "large", "growing", "special")) {
      expect_identical(sums[[col]][sums$k == key], one[[col]][[1L]])
    }
    expect_identical(
      means$special[means$k == key],
      r8map(x[rows, ], calc(mean(each(), na.rm = TRUE)))$special[[1L]]
    )
  }
  expect_identical(sums$large[sums$k == x$k[777L]], 1e300)
  expect_true(is.na(sums$special[sums$k == x$k[40L]]))
})

test_that("a summary of a group is the summary of the table filtered to it", {
  x <- vitals()
  sums <- list(
    n = calc(n()),
    w = calc(sum(weight)),
    sbp = calc(mean(sbp, na.rm = TRUE)),
    age = calc(median(age)),
    heavy = calc(count(weight > 75))
  )
  s <- r8summarize(x, sums, by = "sex")
  for (k in seq_len(nrow(s))) {
    one <- r8summarize(r8filter(x, rule(sex == val(s$sex[[k]]))), sums)
    expect_identical(as.list(s[k, names(sums)]), as.list(one))
  }
})

test_that("a summary is the same for any number of threads", {
  set.seed(1461)
  n <- 300000L
  x <- Raven(
    k = sample.int(3000L, n, TRUE),
    v = rnorm(n) * 10^sample(-6:6, n, TRUE),
    w = sample(c(1:5, NA), n, TRUE)
  )
  sums <- list(
    s = calc(sum(v)),
    m = calc(mean(v)),
    lo = calc(min(v)),
    hi = calc(max(w, na.rm = TRUE)),
    sw = calc(sum(w)),
    md = calc(median(v)),
    q = calc(quantile(w, 0.9, na.rm = TRUE)),
    sd = calc(sd(v)),
    va = calc(var(w))
  )
  one <- r8summarize(x, sums, by = "k", n_threads = 1L)
  for (t in c(2L, 3L, 7L)) {
    expect_true(r8equal(one, r8summarize(x, sums, by = "k", n_threads = t)))
  }
  whole <- r8summarize(x, sums, n_threads = 1L)
  expect_true(r8equal(whole, r8summarize(x, sums, n_threads = 4L)))
  expect_equal(one$s, as.vector(tapply(x$v, x$k, sum)), tolerance = 1e-12)
  expect_equal(one$md, as.vector(tapply(x$v, x$k, median)))
  expect_equal(
    one$q,
    as.vector(tapply(x$w, x$k, quantile, 0.9, na.rm = TRUE, names = FALSE))
  )
  expect_equal(one$va, as.vector(tapply(x$w, x$k, var)))
  refuses(
    r8summarize(x, sums, n_threads = 0L),
    "value_problems_argument"
  )
  # Threads are one whole number from 1 to 2147483647.
  expect_true(r8equal(whole, r8summarize(x, sums, n_threads = 2L)))
  for (n in list(
    1.5,
    NA,
    NA_integer_,
    NaN,
    Inf,
    2^31,
    "2",
    c(1L, 2L),
    factor(2)
  )) {
    refuses(r8summarize(x, sums, n_threads = n), "value_problems_argument")
  }
  op <- options(r8.n_threads = -1L, r8.math = NULL)
  on.exit(options(op), add = TRUE)
  refuses(r8sort(x, "k"), "value_problems_option")
  options(r8.n_threads = NULL, r8.math = TRUE)
  refuses(r8sort(x, "k"), "value_problems_option")
  options(op)
})

test_that("a refused n_threads suggests the option in every function of R8", {
  r <- Raven(k = c("a", "b"), v = c(1, 2), w = c(3, 4))
  for (e in list(
    refuses(
      r8summarize(r, calcs(s = sum(v)), n_threads = 0L),
      "value_problems_argument"
    ),
    refuses(r8set(r, list(z = 1:2), n_threads = 0L), "value_problems_argument"),
    refuses(
      r8filter(r, rule(v > 1), n_threads = 0L),
      "value_problems_argument"
    ),
    refuses(
      r8unpivot(r, c("v", "w"), n_threads = 0L),
      "value_problems_argument"
    )
  )) {
    expect_match(
      conditionMessage(e),
      "options(r8.n_threads = 2L) sets the default",
      fixed = TRUE
    )
  }
  # A parameter of that name in a function of another namespace is its own.
  f <- declare_in(
    "threads_test",
    new_function(
      "f",
      function(n_threads = arg(type_integer(min = 1L))) n_threads,
      return_type = type_integer()
    )
  )
  e <- refuses(f(0L), "value_problems_argument")
  expect_no_match(conditionMessage(e), "r8.n_threads", fixed = TRUE)
})

test_that("groups by a key of texts or of integers are the same on one thread and on several", {
  # Rows enough for several ranges of 2^16 rows; missing keys, and one text in
  # two encodings, which is one group.
  set.seed(7)
  n <- 3e5
  k <- sample(c("b", "a", "c\u00e9", NA), n, TRUE)
  latin <- iconv("c\u00e9", "UTF-8", "latin1")
  k[seq(1, n, by = 997)] <- latin
  x <- Raven(k = k, v = as.numeric(seq_len(n)))
  sums <- list(n = calc(n()), s = calc(sum(v)))
  one <- r8summarize(x, sums, by = "k", n_threads = 1L)
  four <- r8summarize(x, sums, by = "k", n_threads = 4L)
  expect_true(r8equal(one, four))
  expect_identical(one$k, c("a", "b", "c\u00e9", NA))
  expect_identical(sum(one$n), as.integer(n))
  expect_identical(one$n[[3L]], sum(k %in% c("c\u00e9", latin)))
  # A key of integers, with missing cells.
  y <- Raven(
    i = sample(c(-3L, 5L, 900L, NA), n, TRUE),
    v = as.numeric(seq_len(n))
  )
  i1 <- r8summarize(y, sums, by = "i", n_threads = 1L)
  expect_true(r8equal(i1, r8summarize(y, sums, by = "i", n_threads = 4L)))
  expect_identical(i1$i, c(-3L, 5L, 900L, NA))
})

test_that("a long table's column of doubles is the column that base R computes", {
  # More rows than the binding's threshold of a long table, 2^16, whose columns
  # of doubles the core writes into R's vectors.
  n <- 70000L
  w <- 40 + (seq_len(n) %% 97)
  h <- 1.4 + (seq_len(n) %% 13) / 20
  h[seq(4L, n, by = 7L)] <- NA
  x <- Raven(k = rep_len(1:3, n), w = w, h = h)
  out <- r8set(x, list(bmi = calc(w / h^2), d = calc(w - h), s = calc(2 * w)))
  expect_identical(out$bmi, w / (h * h))
  expect_identical(out$d, w - h)
  expect_identical(out$s, 2 * w)
  grouped <- r8set(x, list(r = calc(w / mean(w))), by = "k")
  expect_equal(grouped$r, w / ave(w, x$k), tolerance = 1e-14)
  s <- r8summarize(x, list(q = calc(sum(w) / n())), by = "k")
  expect_equal(s$q, as.vector(tapply(w, x$k, mean)), tolerance = 1e-14)
  # A division of 0 by 0 is NaN at its row.
  z <- Raven(w = c(w[-n], 0), d = c(rep(1, n - 1L), 0))
  expect_message(
    q <- r8set(z, list(q = calc(w / d)))$q,
    "in 1 of 70,000 rows, in row 70,000: division of 0 by 0",
    class = "r8_info_calculation_nan"
  )
  expect_identical(q, z$w / z$d)
})

test_that("a column of numbers computed on several threads is the column of one thread", {
  # Rows enough for several ranges of 2^16 rows, in columns that R holds as
  # arrays, which the threads read.
  n <- 300000L
  w <- 40 + (seq_len(n) %% 97)
  h <- 1.4 + (seq_len(n) %% 13) / 20
  h[seq(4L, n, by = 7L)] <- NA
  x <- Raven(w = w, h = h, i = seq_len(n))
  calcs <- list(
    bmi = calc(w / h^2),
    r = calc((w - mean(w)) / sqrt(h)),
    s = calc(i / 2 + abs(w - 90))
  )
  one <- r8set(x, calcs, n_threads = 1L)
  four <- r8set(x, calcs, n_threads = 4L)
  expect_identical(four, one)
  expect_identical(four$bmi, w / (h * h))
  # The first row that is NaN, and the number of such rows.
  d <- rep(1, n)
  d[c(70000L, 250000L)] <- 0
  z <- Raven(w = w * d, d = d)
  m1 <- expect_message(
    q1 <- r8set(z, list(q = calc(w / d)), n_threads = 1L),
    class = "r8_info_calculation_nan"
  )
  m4 <- expect_message(
    q4 <- r8set(z, list(q = calc(w / d)), n_threads = 4L),
    class = "r8_info_calculation_nan"
  )
  expect_identical(q4, q1)
  expect_identical(conditionMessage(m4), conditionMessage(m1))
  expect_match(
    conditionMessage(m4),
    "in 2 of 300,000 rows, first in row 70,000",
    fixed = TRUE
  )
  # A column whose type has a bound refuses the NaN by its cause.
  e <- refuses(
    r8set(z, list(q = calc(w / d, type = type_double(min = 0)))),
    "expression_no_value"
  )
  expect_match(
    conditionMessage(e),
    "`q` must be at least 0 in every row, and it is NaN in 2 of 300,000 rows",
    fixed = TRUE
  )
  y <- expect_message(
    r8set(z, list(q = calc(w / d, type = type_double()))),
    class = "r8_info_calculation_nan"
  )
  # Infinities, which a computed column admits, found by any thread.
  e4 <- r8set(x, list(e = calc(exp(w * 10))), n_threads = 4L)
  expect_identical(e4, r8set(x, list(e = calc(exp(w * 10))), n_threads = 1L))
  expect_identical(e4$e, exp(w * 10))
  expect_identical(
    r8columns(e4)$type[[4L]],
    "double or NA"
  )
})

test_that("a computed column of numbers is R's arithmetic, its missing cells, NaN, and infinities included", {
  # Three blocks of 4,096 rows and more, over two ranges of 2^16 rows, in
  # columns that R holds as arrays, which the kernel of numbers writes.
  n <- 140000L
  a <- 1 + (seq_len(n) %% 89) / 7
  b <- a
  b[seq(5L, n, by = 1000L)] <- NA
  b[seq(9L, n, by = 3000L)] <- NaN
  b[c(17L, 100000L)] <- Inf
  i <- seq_len(n) %% 1000L
  i[seq(3L, n, by = 5000L)] <- NA
  x <- Raven(a = a, b = b, i = i)
  for (threads in 1:2) {
    # `q` divides `-Inf` by `Inf` where `b` is infinite.
    out <- computed_nan(r8set(
      x,
      calcs(
        p = a * a + 1,
        q = (a - b) / (b + a),
        r = -b,
        s = abs(b - 7),
        t = b^2,
        u = a + b + i + 2,
        v = i * 0.5 - a,
        w = 2 * a - b / 4 - i * i
      ),
      n_threads = threads
    ))
    expect_identical(out$p, a * a + 1)
    expect_identical(out$q, (a - b) / (b + a))
    expect_identical(out$r, -b)
    expect_identical(out$s, abs(b - 7))
    expect_identical(out$t, b^2)
    expect_identical(out$u, a + b + i + 2)
    expect_identical(out$v, i * 0.5 - a)
    expect_identical(out$w, 2 * a - b / 4 - i * i)
  }
})

test_that("options(r8.math) chooses the library of powers, exponentials, and logarithms", {
  op <- options(r8.math = NULL)
  on.exit({
    options(op)
    R8:::sync_math()
  })
  x <- Raven(v = seq(0.001, 50, length.out = 2000L))
  # The platform's library gives R's own results, but for `v^3` and `v^4`,
  # which R 4.6 and later compute by products.
  platform <- r8set(
    x,
    list(e = calc(exp(v)), l = calc(log(v)), p = calc(v^1.7))
  )
  expect_identical(platform$e, exp(x$v))
  expect_identical(platform$l, log(x$v))
  expect_identical(platform$p, x$v^1.7)
  options(r8.math = "portable")
  portable <- r8set(
    x,
    list(e = calc(exp(v)), l = calc(log(v)), p = calc(v^1.7))
  )
  expect_equal(portable$e, exp(x$v), tolerance = 1e-15)
  expect_equal(portable$p, x$v^1.7, tolerance = 1e-15)
  options(r8.math = "fast")
  expect_error(r8set(x, list(e = calc(exp(v)))), "\"platform\" or \"portable\"")
})

scenario(
  "F59",
  "arithmetic of integers gives integers and refuses a result outside R's integers",
  situation = "A user computes counts from an integer column, n * 2L and n + 1L, sums them by group, and multiplies two large counts.",
  risk = "The computed column becomes doubles without a word, so that a later write to an integer column or a join on the key fails; a product past 2147483647 becomes NA, or a saturated integer, read as a real count.",
  result = "A sum, difference, product, and remainder of integers, and sum() of an integer column, are integers, as in R; a double constant or a quotient gives a double. A result outside R's integers is refused, naming its rows and as_double(), which computes in doubles; as_integer() refuses a number that is not whole.",
  code = {
    x <- Raven(g = c("a", "a", "b"), n = c(4L, 6L, 9L), w = c(1.5, 2, 3))
    y <- r8set(
      x,
      calcs(twice = n * 2L, next_n = n + 1L, more = n + 1, half = n / 2L)
    )
    expect_identical(y$twice, c(8L, 12L, 18L))
    expect_identical(y$next_n, c(5L, 7L, 10L))
    expect_identical(y$more, c(5, 7, 10))
    expect_identical(y$half, c(2, 3, 4.5))
    s <- r8summarize(x, calcs(total = sum(n)), by = "g")
    expect_identical(s$total, c(10L, 9L))
    e <- refuses(r8set(x, calcs(big = n * 2147483647L)), "expression_no_value")
    expect_match(
      conditionMessage(e),
      "outside the range from -2,147,483,647 to 2,147,483,647",
      fixed = TRUE
    )
    expect_match(conditionMessage(e), "as_double()", fixed = TRUE)
    expect_identical(
      r8set(x, calcs(big = as_double(n) * 2147483647L))$big,
      c(4, 6, 9) * 2147483647
    )
    refuses(r8set(x, calcs(i = as_integer(w))), "expression_no_value")
    expect_identical(r8set(x, calcs(i = as_integer(round(w))))$i, c(2L, 2L, 3L))
  }
)

scenario(
  "F61",
  "the floored quotient and the remainder of negative numbers are R's",
  situation = "A user computes the week of each day relative to a start, days %/% 7L, and the day within the week, days %% 7L, where days before the start are negative, and checks in a rule that a count is even.",
  risk = "A remainder of the sign of the dividend, as in C and JavaScript, gives -1 for the day before the start where R gives 6, so a week's grouping or a check of parity differs from the same code run by R.",
  result = "%/% is floored division and %% its remainder, of the sign of the divisor, as in R and in Python's // and %: each cell equals R's. Both of integers are integers, of doubles doubles, and an integer divisor of 0 is refused. A rule's document writes %% as floor_mod, which no JSONLogic engine reads as its truncated %.",
  code = {
    x <- Raven(
      days = c(-8L, -1L, 0L, 6L, 13L),
      hours = c(-2.5, -0.5, 0, 7.5, 30)
    )
    y <- r8set(
      x,
      calcs(
        week = days %/% 7L,
        day = days %% 7L,
        back = days %% -7L,
        shift = hours %/% 8,
        within = hours %% 8
      )
    )
    expect_identical(y$week, x$days %/% 7L)
    expect_identical(y$day, x$days %% 7L)
    expect_identical(y$day, c(6L, 6L, 0L, 6L, 6L))
    expect_identical(y$back, x$days %% -7L)
    expect_identical(y$shift, x$hours %/% 8)
    expect_identical(y$within, x$hours %% 8)
    refuses(r8set(x, calcs(w = days %/% 0L)), "expression_no_value")
    Count <- declare_in("f61", {
      new_struct(
        "Count",
        fields = list(k = type_integer()),
        rules = list(rule(k %% 2L == 0L))
      )
    })
    expect_identical(Count(k = -4L)$k, -4L)
    refuses(Count(k = -3L), "value_problems")
    expect_match(
      r8to_json(Count),
      "{\"floor_mod\":[{\"val\":[\"k\"]},{\"$integer\":2}]}",
      fixed = TRUE
    )
  }
)

test_that("cor() gives R's correlation of two columns in each group", {
  given <- data.frame(
    g = rep(c("a", "b"), each = 6L),
    x = c(1, 4, 2, 8, 5, 7, 3, 3, 9, 1, NA, 6),
    y = c(2, 3, 9, 7, 6, 8, 5, 1, 4, NA, 2, 7),
    same = 1
  )
  r <- r8to_raven(given)
  for (coefficient in c("pearson", "spearman")) {
    made <- r8summarize(
      r,
      calcs(
        kept = cor(x, y, coefficient = val(coefficient)),
        left = cor(x, y, coefficient = val(coefficient), na.rm = TRUE)
      ),
      by = "g"
    )
    of <- function(use) {
      unname(vapply(
        split(given, given$g),
        function(d) cor(d$x, d$y, use = use, method = coefficient),
        numeric(1)
      ))
    }
    expect_equal(made$kept, of("everything"), tolerance = 1e-14)
    expect_equal(made$left, of("complete.obs"), tolerance = 1e-14)
  }
  expect_identical(r8summarize(r, list(z = calc(cor(x, same))))$z, NA_real_)
  # The object keeps the call as it is written, beside one expression.
  written <- calc(cor(x, y, coefficient = "pearson"))
  written$call <- quote(cor(x, y))
  expect_identical(written, calc(cor(x, y)))
})

test_that("cor() refuses the arguments of R's cor(), and names its own", {
  for (e in list(
    list(
      quote(calc(cor(x, y, method = "spearman"))),
      "`method` of `cor()` must be written `coefficient`"
    ),
    list(
      quote(calc(cor(x, y, use = "complete.obs"))),
      "`use` of `cor()` must be written `na.rm`"
    ),
    list(
      quote(calc(cor(x, y, exact = TRUE))),
      "`exact` must be left out of `cor()`"
    ),
    list(
      quote(calc(cor(x, y, "spearman"))),
      "`coefficient` of `cor()` must be given by its name"
    ),
    list(
      quote(calc(corr(x, y, use = "pairwise", method = "spearman"))),
      'cor(x, y, coefficient = "spearman", na.rm = TRUE)'
    )
  )) {
    expect_error(eval(e[[1L]]), e[[2L]], fixed = TRUE)
  }
})

test_that("rank() gives each row its place in its group, and refuses what has no order", {
  stage <- factor(
    c("mild", "critical", "severe", "mild", NA),
    levels = c("mild", "severe", "critical"),
    ordered = TRUE
  )
  x <- r8to_raven(data.frame(
    site = c("a", "a", "b", "b", "b"),
    crp = c(3, 3, NA, 1, 7),
    stage = stage,
    arm = factor(c("p", "q", "p", "q", "p"))
  ))
  by_site <- r8set(x, calcs(place = rank(crp), at = rank(stage)), by = "site")
  expect_identical(by_site$place, c(1.5, 1.5, NA, 1, 2))
  expect_identical(by_site$at, c(1, 2, 2, 1, NA))
  largest <- r8filter(x, rule(rank(-crp) <= 1 & !is.na(crp)), verbosity = 0L)
  expect_identical(largest$crp, 7)
  top <- r8summarize(x, calcs(top = max(rank(crp), na.rm = TRUE)), by = "site")
  expect_identical(top$top, c(1.5, 2))
  refused <- list(
    list(quote(calcs(z = rank(arm))), "a factor whose levels have no order"),
    list(quote(calcs(z = rank(site))), "ordered factor, not a string"),
    list(quote(calcs(z = rank(crp, na.rm = TRUE))), "na.rm"),
    list(quote(calcs(z = rank(crp, ties.method = "min"))), "ties.method")
  )
  for (case in refused) {
    e <- expect_error(eval(bquote(r8set(x, .(case[[1L]])))))
    expect_match(conditionMessage(e), case[[2L]], fixed = TRUE)
  }
  e <- expect_error(r8summarize(x, calcs(z = rank(crp)), by = "site"))
  expect_match(conditionMessage(e), "max(rank(crp))", fixed = TRUE)
})

test_that("an ordered factor compares by the order of its levels, as in R", {
  levels <- c("mild", "severe", "critical")
  d <- data.frame(
    stage = factor(c("severe", "critical", NA, "mild"), levels, ordered = TRUE),
    first = factor(
      c("mild", "critical", "mild", "severe"),
      levels,
      ordered = TRUE
    ),
    grade = factor(
      c("low", "high", "low", "high"),
      c("low", "high"),
      ordered = TRUE
    ),
    arm = factor(c("a", "b", "a", "b"))
  )
  x <- r8to_raven(d)
  for (e in expression(
    stage > "mild",
    stage >= "severe",
    stage < "critical",
    "severe" <= stage,
    stage > first,
    stage <= first
  )) {
    made <- eval(bquote(r8set(x, calcs(v = .(e)))))
    expect_identical(made$v, eval(e, d), info = deparse1(e))
  }
  expect_identical(
    r8filter(x, rule((stage > "mild") %??% FALSE))$stage,
    d$stage[1:2]
  )
  refused <- list(
    list(quote(stage > "sever"), "is not a level of `stage`"),
    list(quote(arm > "a"), "`arm`, a factor whose levels have no order"),
    list(quote(stage > grade), "whose levels differ"),
    list(quote(stage > 2), "one of its levels")
  )
  for (case in refused) {
    e <- expect_error(eval(bquote(r8filter(x, rule(.(case[[1L]]))))))
    expect_match(conditionMessage(e), case[[2L]], fixed = TRUE)
  }
})

test_that("row_number() numbers the rows of each group in their order", {
  x <- r8to_raven(data.frame(
    site = c("b", "a", "b", "a", "b"),
    crp = c(3, NA, 1, 7, 2)
  ))
  made <- r8set(x, calcs(all = row_number()))
  expect_identical(made$all, 1:5)
  by_site <- r8set(x, calcs(nth = row_number()), by = "site")
  expect_identical(by_site$nth, c(1L, 1L, 2L, 2L, 3L))
  expect_identical(
    r8filter(x, rule(row_number() > 3), verbosity = 0L)$crp,
    c(7, 2)
  )
  expect_identical(
    r8summarize(x, calcs(n = max(row_number())), by = "site")$n,
    c(2L, 3L)
  )
  none <- r8filter(x, rule((crp > 100) %??% FALSE))
  expect_identical(r8set(none, calcs(nth = row_number()))$nth, integer())
  e <- expect_error(r8summarize(x, calcs(n = row_number()), by = "site"))
  expect_match(
    conditionMessage(e),
    "`n()` gives the number of rows",
    fixed = TRUE
  )
  e <- expect_error(r8set(x, calcs(n = row_number(crp))))
  expect_match(conditionMessage(e), "rank(crp)", fixed = TRUE)
})
