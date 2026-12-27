# test-184-wide.R
# ::R8::
# 2026- EDG rtemis.org

# Tables of more columns than a lookup scans: the table functions find columns
# through the hash of their names (`rtemis_r8::name_index`), and give the
# results and the refusals that a scan gives.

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

test_that("a call that names many columns gives what a call for each gives", {
  m <- paste0("m", 1:40)
  back <- rev(m)
  v <- wide(40L)
  # Cells written in 40 columns, last to first, and in each column alone.
  cells <- v
  cells[2:3, back] <- 0
  alone <- v
  for (k in m) {
    alone[2:3, k] <- 0
  }
  expect_true(r8equal(cells, alone))
  expect_identical(cells$m40, c(40, 0, 0))
  levels_of <- function(x) factor(x, levels = c("a", "b"))
  f <- do.call(
    Raven,
    stats::setNames(rep(list(levels_of(c("a", "b"))), 40L), m)
  )
  converted(f[1L, back] <- "b")
  expect_identical(f$m1, levels_of(c("b", "b")))
  expect_identical(f$m40, f$m1)
  refuses(cells[1L, c(back, "none")] <- 0, "column_added_by_write")
  # Every column replaced, 40 added, and the types of 40 stated.
  given <- stats::setNames(
    rep(list(c(7, 8, 9)), 80L),
    c(back, paste0("z", 1:40))
  )
  set <- r8set(v, given, verbosity = 0L)
  expect_identical(names(set), c(names(v), paste0("z", 1:40)))
  expect_identical(set$m40, c(7, 8, 9))
  types <- stats::setNames(rep(list(type_integer()), 40L), back)
  whole <- r8set(v, types = types, verbosity = 0L)
  expect_identical(whole$m40, 40:42)
  expect_identical(names(whole), names(v))
  # A summary by 40 keys, of which one is a column of texts.
  by <- c("g", back[1:39])
  s <- r8summarize(v, calcs(n = n()), by = by, verbosity = 0L)
  expect_identical(names(s), c(by, "n"))
  # The rows are in the order of the keys, "a", "a", and "b".
  expect_identical(s$m40, c(40, 42, 41))
  # The texts of 40 columns, each of the column that it is the texts of.
  texts <- paste0("x", 1:40)
  of <- r8set(
    v,
    stats::setNames(rep(list(c("p", "q", "r")), 40L), texts),
    of = stats::setNames(back, texts),
    verbosity = 0L
  )
  facts <- r8columns(of)
  expect_identical(facts$of[match(texts, facts$name)], back)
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
  # A map of a value for each row keeps the rows, and its groups are refused.
  expect_identical(r8dry_run(r8map(x, calc(each() * 2)))$rows_after, 3L)
  refuses(
    r8dry_run(r8map(x, calc(each() * 2), by = "k")),
    "expression_problems"
  )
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

test_that("x[[i]] takes the same time in a table of 5,000 columns as in one of 8", {
  skip_on_cran()
  skip_unless_installed_build()
  small <- wide(8L)
  large <- wide(4998L)
  expect_identical(large[[5000L]], c(4998, 4999, 5000))
  expect_identical(large[[5000]], large[["m4998"]])
  refuses(large[[5001L]], "index_out_of_range")
  marked <- r8set(large, sensitive = c(m4998 = TRUE))
  refuses(marked[[5000L]], "column_sensitive")
  expect_identical(marked[[4999L]], large[[4999L]])
  # A copy of the names takes about 75 times as long in the wide table. Each time is
  # the mean of as many reads as fill 0.2 s, longer than a step of any clock.
  time <- function(x) {
    min(replicate(3L, {
      n <- 0
      start <- proc.time()[["elapsed"]]
      while ((took <- proc.time()[["elapsed"]] - start) < 0.2) {
        for (k in 1:200) {
          x[[2L]]
        }
        n <- n + 200
      }
      took / n
    }))
  }
  expect_lt(time(large), 8 * time(small))
})
