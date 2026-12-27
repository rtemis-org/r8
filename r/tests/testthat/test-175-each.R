# test-175-each.R
# ::R8::
# 2026- EDG rtemis.org

# Columns selected by `each()`, the names of the columns that an entry
# computes, `calcs()`, and the refusals of `r8summarize()`, `r8set()`, and
# `r8map()` over entries. The core resolves each selection; the conformance
# corpus (`conformance/summarize/summarize.json`) has the cases of every host.

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

# The code of the problem that refuses an entry, which the core gives.
entry_code <- function(expr) {
  e <- expect_error(expr, class = "r8_error_entry_problems")
  codes <- regmatches(
    conditionMessage(e),
    gregexpr("\\[[a-z_0-9]+\\]", conditionMessage(e))
  )[[1L]]
  gsub("[][]", "", codes[[2L]])
}

wards <- function() {
  Raven(
    ward = c("ICU", "ICU", "Cardiology", "Oncology"),
    level = factor(c("a", "b", "a", "b")),
    alpha = c(1, 2, 3, 4),
    beta = c(10, 20, 40, 80),
    beds = c(3L, 4L, 5L, 6L),
    seen = as.Date("2026-01-01") + 0:3,
    open = c(TRUE, FALSE, TRUE, TRUE)
  )
}

test_that("each() is a value that prints its selection", {
  s <- each(base_type = "double", starts_with = c("a", "b"))
  expect_s3_class(s, "r8_each")
  expect_identical(
    format(s),
    "<r8 each> each(base_type = \"double\", starts_with = c(\"a\", \"b\"))"
  )
  expect_identical(format(each()), "<r8 each> each()")
  xs <- c("alpha", "beta")
  expect_identical(each(xs)$names, xs)
  expect_identical(each("alpha", "beta")$names, xs)
  refuses(each(type = "double"), "unknown_each_argument")
  refuses(each(1), "value_problems_argument")
  refuses(each(base_type = 1), "value_problems_argument")
})

test_that("each() selects by base type, name, and pattern; arguments by AND, values by OR", {
  x <- wards()
  names_of <- function(s) names(r8summarize(x, list(calc(first(val(s))))))
  expect_identical(
    names_of(each(base_type = "double")),
    c("alpha_first", "beta_first")
  )
  expect_identical(
    names_of(each(base_type = c("double", "integer"))),
    c("alpha_first", "beta_first", "beds_first")
  )
  expect_identical(
    names_of(each(base_type = "double", starts_with = "b")),
    "beta_first"
  )
  expect_identical(
    names_of(each(ends_with = "a")),
    c("alpha_first", "beta_first")
  )
  expect_identical(names_of(each(matches = "^b.+s$")), "beds_first")
  expect_identical(
    names_of(each(base_type = "double", exclude = "alpha")),
    "beta_first"
  )
  # Named columns keep the order given; the others the table's.
  expect_identical(
    names_of(each("beta", "alpha")),
    c("beta_first", "alpha_first")
  )
  expect_identical(names_of(each(base_type = "date")), "seen_first")
  expect_identical(names_of(each(base_type = "logical")), "open_first")
  expect_identical(names_of(each(base_type = "factor")), "level_first")
  expect_identical(names_of(each(base_type = "character")), "ward_first")
})


test_that("a grouped call leaves its keys out, and refuses a key named", {
  x <- wards()
  s <- r8summarize(x, calcs(n_distinct(each())), by = "ward")
  expect_false("ward_n_distinct" %in% names(s))
  expect_identical(names(s)[1:2], c("ward", "level_n_distinct"))
  expect_identical(
    entry_code(r8summarize(x, calcs(n_distinct(each("ward"))), by = "ward")),
    "each_key"
  )
})

test_that("a selection that does not fit the table is refused", {
  x <- wards()
  code <- function(s) entry_code(r8summarize(x, list(calc(first(val(s))))))
  expect_identical(code(each("gamma")), "each_column")
  expect_identical(code(each("ward", base_type = "double")), "each_column")
  expect_identical(code(each(starts_with = "z")), "each_none")
  expect_identical(code(each(base_type = "numeric")), "each_base_type")
  expect_identical(code(each(matches = "[")), "each_pattern")
  expect_identical(
    code(each(base_type = "double", exclude = "gamma")),
    "each_column"
  )
})

test_that("a map by named columns of a wide table types them alone and refuses as over every column", {
  d <- as.data.frame(stats::setNames(
    lapply(1:40, function(i) c(i, i, i + 1, i + 2)),
    paste0("c", 1:40)
  ))
  d$g <- c(1L, 1L, 2L, 2L)
  r <- r8set(
    r8to_raven(d, types = list(c40 = type_double(min = 0))),
    unit = c(c3 = "kg")
  )
  m <- r8map(r, calc(mean(each("c40", "c3"))), by = "g")
  expect_identical(names(m), c("g", "c40", "c3"))
  expect_identical(m$c3, c(3, 4.5))
  cols <- r8columns(m)
  expect_identical(cols$unit[cols$name == "c3"], "kg")
  expect_identical(
    entry_code(r8map(r, calc(mean(each("c3", "c99"))), by = "g")),
    "each_column"
  )
  expect_error(
    r8map(r, calc(mean(each("c3", "c99"))), by = "g"),
    "c9",
    class = "r8_error_entry_problems"
  )
})

test_that("an entry is named after its column and its outer function, or by its name", {
  x <- wards()
  xs <- c("alpha", "beta")
  s <- r8summarize(
    x,
    calcs(
      n = n(),
      mean(each(xs)),
      sd(alpha),
      wmean = sum(beds * each(xs)) / sum(beds),
      na_count(each("alpha")),
      count(is.na(alpha))
    )
  )
  expect_identical(
    names(s),
    c(
      "n",
      "alpha_mean",
      "beta_mean",
      "alpha_sd",
      "alpha_wmean",
      "beta_wmean",
      "alpha_n_missing",
      "alpha_count"
    )
  )
  expect_identical(names(r8summarize(x, calcs(n()))), "n")
  # A name is the same in every host, whatever word R has for the function.
  expect_identical(
    names(r8summarize(x, calcs(var(alpha), na_count(alpha)))),
    c("alpha_variance", "alpha_n_missing")
  )
  floors <- r8summarize(x, calcs(sum(beds) %/% 2))
  expect_identical(names(floors), "beds_floor_div")
  expect_identical(floors$beds_floor_div, sum(x$beds) %/% 2)
  expect_identical(
    names(r8summarize(
      x,
      list(calc(mean(each(xs)), names = paste0("avg_", xs)))
    )),
    c("avg_alpha", "avg_beta")
  )
  # Identical each() calls denote one column.
  cv <- r8summarize(x, calcs(cv = sd(each(xs)) / mean(each(xs))))
  expect_identical(names(cv), c("alpha_cv", "beta_cv"))
  expect_identical(cv$beta_cv, sd(x$beta) / mean(x$beta))
})

test_that("a name that does not fit is refused", {
  x <- wards()
  xs <- c("alpha", "beta")
  expect_identical(entry_code(r8summarize(x, calcs(alpha + beta))), "calc_name")
  expect_identical(
    entry_code(r8summarize(x, list(calc(mean(each(xs)), names = "a")))),
    "calc_names"
  )
  expect_identical(
    entry_code(r8summarize(x, list(m = calc(mean(each(xs)), names = xs)))),
    "calc_names"
  )
  expect_identical(
    entry_code(r8summarize(
      x,
      list(a = calc(mean(alpha)), a = calc(sd(alpha)))
    )),
    "calc_name_repeated"
  )
  expect_identical(
    entry_code(r8summarize(x, calcs(mean(each(xs)), mean(each(xs))))),
    "calc_name_repeated"
  )
  expect_identical(
    entry_code(r8summarize(x, calcs(sum(beds) %/% 2, max(beds) %/% 2))),
    "calc_name_repeated"
  )
  expect_identical(
    entry_code(r8summarize(x, calcs(ward = n()), by = "ward")),
    "calc_name_key"
  )
  expect_identical(
    entry_code(r8summarize(x, calcs(mean(each(xs)) / sd(each(rev(xs)))))),
    "each_two"
  )
})

test_that("a computed column's name does not depend on what a selection finds", {
  x <- wards()
  xs <- c("alpha", "beta")
  # Two selections of one column each.
  one <- quote(calc(mean(each("beds")) - mean(each(matches = "^alpha$"))))
  expect_identical(
    entry_code(r8summarize(x, list(d = eval(one)))),
    "each_two"
  )
  expect_identical(
    r8summarize(
      x,
      list(calc(
        mean(each("beds")) - mean(each(matches = "^alpha$")),
        names = "d"
      ))
    )$d,
    2
  )
  # An unnamed calculation that reads another column.
  e <- refuses(
    r8summarize(x, calcs(mean(each(xs) - beds))),
    "entry_problems"
  )
  expect_match(conditionMessage(e), "[calc_name]", fixed = TRUE)
  expect_match(
    conditionMessage(e),
    "`alpha_change` and `beta_change`",
    fixed = TRUE
  )
  s <- r8summarize(x, calcs(change = mean(each(xs) - beds)))
  expect_identical(names(s), c("alpha_change", "beta_change"))
  expect_identical(s$alpha_change, mean(x$alpha - x$beds))
  # A constant beside the selected column keeps the automatic name.
  expect_identical(
    names(r8summarize(x, calcs(mean(each(xs) * 2)))),
    c("alpha_mean", "beta_mean")
  )
})

test_that("calcs() is identical to a list of calc() values", {
  expect_identical(
    calcs(n = n(), mean(sbp)),
    list(n = calc(n()), calc(mean(sbp)))
  )
  expect_null(names(calcs(mean(sbp), sd(sbp))))
  xs <- c("a", "b")
  expect_identical(calcs(mean(each(xs))), list(calc(mean(each(xs)))))
  stored <- calc(n())
  refuses(calcs(), "calcs_none")
  refuses(calcs(mean(sbp), ), "calcs_empty")
  refuses(calcs(calc(mean(sbp))), "calcs_calc")
  refuses(calcs(!!!list(1)), "calcs_splice")
  refuses(calcs(val(stored)), "calcs_stored")
  refuses(calcs(stored), "calcs_stored")
  refuses(calcs(type = type_double()), "calcs_option")
  # A constant is an option, and an expression that computes is a column.
  refuses(calcs(mean(alpha), names = "avg"), "calcs_option")
  refuses(calcs(mean(alpha), names = c("a", "b")), "calcs_option")
  refuses(calcs(mean(alpha), names = paste0("avg_", "x")), "calcs_option")
  avg <- "avg"
  refuses(calcs(mean(alpha), names = val(avg)), "calcs_option")
  expect_identical(
    names(r8summarize(wards(), calcs(names = first(ward)))),
    "names"
  )
  expect_identical(
    r8set(wards(), list(names = calc("avg")))$names,
    rep("avg", 4L)
  )
  refuses(calcs(a = n(), a = mean(sbp)), "name_repeated")
})

test_that("r8summarize() refuses arguments out of place, with the call to write", {
  x <- wards()
  refuses(r8summarize(x, calc(n())), "aggregates_not_list")
  refuses(r8summarize(x, calcs(n()), n = calc(n())), "calc_after_aggregates")
  refuses(r8summarize(x, calcs(n()), calc(n())), "calc_after_aggregates")
  refuses(r8summarize(x, calcs(n()), "ward"), "call_arguments_unmatched")
  refuses(
    r8summarize(x, calcs(n()), group = "ward"),
    "call_arguments_unmatched"
  )
  refuses(r8summarize(x, list(calc(n()), by = "ward")), "by_in_aggregates")
  # `by` written inside calcs() is an entry of a text, refused the same way.
  e <- refuses(r8summarize(x, calcs(n(), by = "ward")), "by_in_aggregates")
  expect_match(conditionMessage(e), "to r8summarize()", fixed = TRUE)
  e <- refuses(
    r8summarize(x, calcs(n()), by = calc(n())),
    "value_problems_argument"
  )
  expect_match(
    conditionMessage(e),
    "r8summarize(x, calcs(n = n()), by = \"ward\") gives the calc() in the list of entries",
    fixed = TRUE
  )
  e <- refuses(
    r8set(x, calcs(n()), by = calc(n())),
    "value_problems_argument"
  )
  expect_match(conditionMessage(e), "r8set(x, calcs(n = n()), by", fixed = TRUE)
  refuses(r8summarize(x, list(calc(n()), 2)), "not_calc")
  refuses(r8summarize(x, list()), "not_calcs")
})

test_that("r8set() names the columns of an entry with each(), and refuses a repeated name", {
  x <- wards()
  xs <- c("alpha", "beta")
  s <- r8set(x, calcs(log(each(xs))))
  expect_identical(names(s), c(names(x), "alpha_log", "beta_log"))
  expect_identical(s$beta_log, log(x$beta))
  # names = replaces the columns in place.
  s <- r8set(x, list(flag = !x$open, calc(log(each(xs)), names = xs)))
  expect_identical(names(s), c(names(x), "flag"))
  expect_identical(s$alpha, log(x$alpha))
  # Over each row's group.
  s <- r8set(x, calcs(share = each(xs) / sum(each(xs))), by = "ward")
  expect_identical(s$alpha_share, x$alpha / ave(x$alpha, x$ward, FUN = sum))
  refuses(r8set(x, list(1:4)), "values_unnamed")
  refuses(r8set(x, list(a = 1:4, a = 5:8)), "name_repeated")
  refuses(
    r8set(x, list(alpha_log = 1:4, calc(log(each("alpha"))))),
    "name_repeated"
  )
})

test_that("r8map() keeps the names of the columns that each() selects", {
  x <- wards()
  m <- r8map(x, calc(median(each(base_type = "double"))), by = "ward")
  expect_identical(names(m), c("ward", "alpha", "beta"))
  expect_identical(m$beta, c(40, 15, 80))
  expect_identical(entry_code(r8map(x, calc(median(alpha)))), "map_each")
  expect_identical(
    entry_code(r8map(x, calc(median(alpha), names = "m"))),
    "map_each"
  )
  # names = gives the names of a map's columns.
  expect_identical(
    names(r8map(x, calc(median(each("alpha", "beta")), names = c("a", "b")))),
    c("a", "b")
  )
  refuses(r8map(x, calc(median(each())), args = list(a = 1)), "args_of_table")
})

test_that("each() in a rule is refused", {
  x <- wards()
  refuses(r8filter(x, rule(each() > 0)), "expression_problems")
})

test_that("a dry run and a plan name the columns of the selections", {
  x <- wards()
  p <- r8dry_run(r8summarize(
    x,
    calcs(mean(each("alpha", "beta"))),
    by = "ward"
  ))
  columns <- as.data.frame(p$columns)
  expect_identical(
    columns$to[columns$change == "added"],
    c("alpha_mean", "beta_mean")
  )
  # A map's columns come from the columns they read, whatever their names.
  m <- r8dry_run(r8map(
    x,
    calc(median(each("beta", "alpha")), names = c("b", "a")),
    by = "ward"
  ))
  columns <- as.data.frame(m$columns)
  expect_identical(
    columns$to[match(c("alpha", "beta"), columns$column)],
    c("a", "b")
  )
  expect_false("added" %in% columns$change)
  plan <- r8explain(r8summarize(x, calcs(mean(each("alpha", "beta")))))
  expect_match(plan$headline, "alpha_mean, beta_mean", fixed = TRUE)
})

test_that("a dry run states what each selection considers, selects, and leaves out", {
  x <- wards()
  p <- r8dry_run(r8summarize(
    x,
    calcs(n = n(), mean(each(base_type = "double"))),
    by = "ward"
  ))
  s <- as.data.frame(p$selections)
  expect_identical(unique(s$entry), 2L)
  expect_identical(unique(s$each), "each(base_type = \"double\")")
  expect_identical(s$column, names(x))
  expect_identical(s$column[s$selected], c("alpha", "beta"))
  expect_identical(s$left_out[s$column == "ward"], "key")
  expect_identical(s$left_out[s$column == "beds"], "base_type")
  expect_true(all(is.na(s$left_out[s$selected])))
  # The entries count among every value of r8set().
  q <- r8dry_run(r8set(x, list(flag = !x$open, calc(log(each("beta"))))))
  expect_identical(as.data.frame(q$selections)$entry, 2L)
  # A call without each() has no selections.
  expect_null(r8dry_run(r8summarize(x, calcs(n = n())))$selections)
  expect_null(r8dry_run(r8select(x, "alpha"))$selections)
})

test_that("r8select() and r8drop() take the columns that an each() selects", {
  x <- wards()
  expect_identical(
    names(r8select(x, each(base_type = "double"))),
    c("alpha", "beta")
  )
  expect_identical(names(r8select(x, each("beta", "ward"))), c("beta", "ward"))
  expect_identical(
    names(r8drop(x, each(starts_with = c("a", "b")))),
    c("ward", "level", "seen", "open")
  )
  # Outside a grouped call, a selection leaves no key out.
  expect_identical(names(r8select(x, each())), names(x))
  p <- r8dry_run(r8select(x, each(matches = "^b")))
  columns <- as.data.frame(p$columns)
  expect_identical(columns$column[columns$change == "kept"], c("beta", "beds"))
  s <- as.data.frame(p$selections)
  expect_true(all(is.na(s$entry)))
  expect_identical(s$left_out[!s$selected], rep("matches", 5L))
  refuses(r8select(x, each("gamma")), "selection_problems")
  refuses(r8drop(x, each(starts_with = "z")), "selection_problems")
  refuses(r8select(x, 1), "method_missing")
  refuses(r8drop(list(a = 1), each()), "not_r8_table")
})

test_that("r8select() and r8drop() take a list of names and each()", {
  x <- wards()
  doubles <- each(base_type = "double")
  expect_identical(
    names(r8select(x, list("open", doubles, each(starts_with = "b")))),
    c("open", "alpha", "beta", "beds")
  )
  # A column that an item gives again keeps its first place.
  expect_identical(
    names(r8select(x, list(doubles, "beta", "ward"))),
    c("alpha", "beta", "ward")
  )
  expect_identical(
    names(r8drop(x, list("ward", doubles, each(starts_with = "b")))),
    c("level", "seen", "open")
  )
  # A list of names alone is the character vector of them.
  expect_true(r8equal(
    r8select(x, list("ward", "beta")),
    r8select(x, c("ward", "beta"))
  ))
  expect_true(r8equal(r8select(x, list()), r8select(x, character())))
  expect_identical(names(r8drop(x, list())), names(x))
  none <- r8filter(x, rule(alpha < -1e6), verbosity = 0L)
  expect_identical(nrow(r8select(none, list("ward", doubles))), 0L)
  expect_identical(
    names(r8select(none, list("ward", doubles))),
    c("ward", "alpha", "beta")
  )
})

test_that("a table of a declared type keeps it where a list gives its columns", {
  Lab <- declare_in("eachlab", {
    new_table_type(
      "Lab",
      columns = list(id = type_integer(), w = type_double())
    )
  })
  x <- Lab(id = 1:2, w = c(1.5, 2.5))
  y <- r8select(x, list(each(base_type = "double"), "id"))
  expect_true(r8equal(y, x))
  expect_message(
    r <- r8drop(x, list(each(base_type = "double"))),
    class = "r8_info_type_changed"
  )
  expect_s3_class(r, "R8::Raven")
})

test_that("the dry run of a list of names and each() states each each()", {
  x <- wards()
  p <- r8dry_run(r8select(
    x,
    list("open", each(base_type = "double"), each(starts_with = "b"))
  ))
  s <- as.data.frame(p$selections)
  expect_identical(unique(s$entry), 2:3)
  expect_identical(s$column[s$selected], c("alpha", "beta", "beta", "beds"))
  columns <- as.data.frame(p$columns)
  expect_setequal(
    columns$column[columns$change == "kept"],
    c("open", "alpha", "beta", "beds")
  )
  expect_null(r8dry_run(r8drop(x, list("ward")))$selections)
})

test_that("a list that holds something else than names and each() is refused", {
  x <- wards()
  doubles <- each(base_type = "double")
  text <- function(expr) {
    conditionMessage(refuses(expr, "not_select_item"))
  }
  expect_match(
    text(r8select(x, list("ward", 3))),
    "`columns[[2]]` must be the name of one column or an each(), not a number.",
    fixed = TRUE
  )
  expect_match(text(r8select(x, list("ward", NULL))), "not NULL", fixed = TRUE)
  expect_match(text(r8drop(x, list(NA_character_))), "not NA", fixed = TRUE)
  # A vector of names, and each order of `c()`, with the list to write.
  call <- "columns = list(\"ward\", \"beds\", each(base_type = \"double\"))"
  expect_match(
    text(r8select(x, list(c("ward", "beds"), doubles))),
    call,
    fixed = TRUE
  )
  apart <- text(r8select(x, c("ward", "beds", doubles)))
  expect_match(apart, "with `list()`, not with `c()`", fixed = TRUE)
  expect_match(apart, call, fixed = TRUE)
  expect_match(
    text(r8drop(x, c(doubles, "ward"))),
    "columns = list(each(base_type = \"double\"), \"ward\")",
    fixed = TRUE
  )
  # The members of an `each()` in another order are no `each()`.
  altered <- c("ward", doubles)[c(1L, 3L, 2L, 4:8)]
  expect_no_match(text(r8select(x, altered)), "Suggestion", fixed = TRUE)
  named <- text(r8select(x, list(a = "ward")))
  expect_match(named, "with the name `a`", fixed = TRUE)
  expect_match(named, "r8rename(x, from = \"ward\", to = \"a\")", fixed = TRUE)
  refuses(r8select(x, list("ward", doubles, "ward")), "index_repeated")
  refuses(r8select(x, list("ward", "gamma")), "unknown_column")
  refuses(
    r8drop(x, list("ward", each(starts_with = "z"))),
    "selection_problems"
  )
  refuses(r8dry_run(r8select(x, list(3))), "not_select_item")
})

test_that("an each() value without its call is refused as R8's own failure", {
  x <- Raven(alpha = 1, beta = 2)
  broken <- structure(list(), class = "r8_each")
  refuses(r8select(x, broken), "internal")
  refuses(r8drop(x, broken), "internal")
  refuses(r8dry_run(r8select(x, broken)), "internal")
  refuses(r8select(x, list("alpha", broken)), "internal")
})
