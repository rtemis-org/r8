# test-184-wide.R
# ::R8::
# 2026- EDG rtemis.org

# Tables of more columns than a lookup scans: the table functions find columns
# through the hash of their names (`rtemis_r8::name_index`), and give the
# results and the refusals that a scan gives.
# spec: R8/raven#tables-of-many-columns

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

# A raven of an integer `id`, a text `g`, and `k` columns of doubles named
# `prefix` and a number, whose column `j` holds `j`, `j + 1`, and `j + 2`.
wide <- function(k, prefix = "m") {
  cols <- stats::setNames(
    lapply(seq_len(k), function(j) c(j, j + 1, j + 2)),
    paste0(prefix, seq_len(k))
  )
  do.call(Raven, c(list(id = 1:3, g = c("a", "b", "a")), cols))
}

test_that("a table of many columns gives the results of a scan", {
  v <- wide(40L)
  m <- paste0("m", 1:40)
  means <- r8summarize(v, calcs(mean(each(starts_with = "m"))))
  expect_identical(names(means), paste0(m, "_mean"))
  expect_identical(
    unlist(as.list(means), use.names = FALSE),
    as.double(1:40 + 1)
  )
  by_g <- r8map(v, calc(mean(each(starts_with = "m"))), by = "g")
  expect_identical(names(by_g), c("g", m))
  expect_identical(by_g$m40, c(41, 41))
  expect_identical(
    names(r8select(v, each(ends_with = "0"))),
    paste0("m", c(10, 20, 30, 40))
  )
  long <- r8unpivot(v, m, verbosity = 0L)
  expect_identical(nrow(long), 120L)
  expect_identical(long$value[1:3], c(1, 2, 3))
  expect_identical(levels(long$name), m)
  y <- wide(40L, "y")[, c("id", paste0("y", 1:40))]
  j <- r8join(v, y, by = "id", verbosity = 0L)
  expect_identical(names(j), c(names(v), paste0("y", 1:40)))
  expect_identical(j$y40, c(40, 41, 42))
  changes <- r8dry_run(r8drop(v, "m20"))$columns
  expect_identical(changes$change[changes$column == "m20"], "dropped")
  expect_identical(sum(changes$change == "kept"), 41L)
})

test_that("a summary, its dry run, and a map find 60,000 columns by name", {
  # More names than R's stack of protections holds, 50,000: the strings that
  # find the names are held in one protected vector.
  k <- 60000L
  cols <- stats::setNames(
    lapply(seq_len(k), function(j) c(j, j + 1, j + 2)),
    paste0("m", seq_len(k))
  )
  x <- do.call(Raven, c(list(k = c(1L, 2L, 1L)), cols))
  s <- r8summarize(x, calcs(mean(each())), by = "k")
  expect_identical(dim(s), c(2L, k + 1L))
  expect_identical(s[[k + 1L]], c(k + 1, k + 1))
  expect_no_error(r8dry_run(r8summarize(x, calcs(mean(each())), by = "k")))
  # On a slow machine the map runs past 0.2 s, at which it writes its lines.
  means <- r8map(x, calc(mean(each())), by = "k", verbosity = 0L)
  expect_identical(means[[k + 1L]], c(k + 1, k + 1))
  expect_no_error(r8dry_run(r8map(x, calc(mean(each())), by = "k")))
  # A map of a column of each row is refused by its expression.
  refuses(r8dry_run(r8map(x, calc(each() * 2))), "expression_problems")
})

test_that("a table of many columns refuses repeated names as a scan does", {
  v <- wide(20L)
  # Each name of the result of each() once.
  expect_identical(
    entry_code(r8summarize(
      v,
      calcs(mean(each(starts_with = "m")), mean(each(starts_with = "m")))
    )),
    "calc_name_repeated"
  )
  # Labels of an unpivot, each once.
  refuses(
    r8unpivot(
      v,
      paste0("m", 1:20),
      labels = c(paste0("l", 1:19), "l3"),
      verbosity = 0L
    ),
    "unpivot_labels_repeated"
  )
  # A name of the result of an unpivot that a repeated column holds.
  refuses(
    r8unpivot(v, paste0("m", 2:20), names_to = "m1", verbosity = 0L),
    "unpivot_names"
  )
  # A name of `y` with its suffix that `x` holds.
  x <- r8set(v, list(m1_y = c(0, 0, 0)))
  y <- wide(20L)[, c("id", paste0("m", 1:20))]
  refuses(
    r8join(x, y, by = "id", suffix_y = "_y", verbosity = 0L),
    "join_suffix_names"
  )
  # A table of two columns of one name, among many.
  twice <- as.data.frame(wide(30L))
  names(twice)[[25L]] <- "m3"
  rules <- lapply(paste0("m", c(1, 2, 4, 5, 6, 3)), function(n) {
    eval(bquote(rule(.(as.name(n)) > 0)))
  })
  r <- r8check(twice, rules = rules)
  expect_match(r$problems$message[[1L]], "two columns are named `m3`")
})

test_that("rbind() of a declared type of 5,000 columns takes time that grows with its columns", {
  skip_on_cran()
  skip_unless_installed_build()
  # A type without a unique column checks the values of no column in a bind,
  # so its time grows with the columns: about 8 times for 8 times the
  # columns, and about 64 times where it grows with their square. The value
  # is converted from a raven, so that R's table of symbols holds none of its
  # names. Checked on an installed release build:
  # `testthat::test_file(..., load_package = "installed")`. One bind takes
  # less than a step of the clock of Windows, about 15 ms, so each time is the
  # mean of as many binds as fill 0.2 s.
  bound <- function(k) {
    m <- paste0("m", seq_len(k))
    W <- declare_in(
      "wide5",
      new_table_type(
        paste0("W", k),
        columns = stats::setNames(
          replicate(k, type_double(), simplify = FALSE),
          m
        )
      )
    )
    w <- r8convert(
      r8to_raven(stats::setNames(
        replicate(k, c(1, 2, 3), simplify = FALSE),
        m
      )),
      W
    )
    b <- rbind(w, w)
    expect_identical(dim(b), c(6L, k))
    min(replicate(3L, {
      n <- 0L
      start <- proc.time()[["elapsed"]]
      while ((took <- proc.time()[["elapsed"]] - start) < 0.2) {
        rbind(w, w)
        n <- n + 1L
      }
      took / n
    }))
  }
  small <- bound(625L)
  large <- bound(5000L)
  expect_lt(large, 24 * small)
})
