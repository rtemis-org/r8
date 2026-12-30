# test-203-sensitive-tables.R
# ::R8::
# 2026- EDG rtemis.org

# A sensitive column of a table: the reads and the conversions that refuse it,
# the calls that the refusals suggest, and the fields that keep no mark.

CRP <- c(7319.5, 8426.5)

# A named table type with the sensitive column `crp`, and three tables that
# hold it: of the type, its raven, and a raven that marks its own column.
marked <- function(ns) {
  Labs <- declare_in(
    ns,
    new_table_type(
      "Labs",
      columns = list(
        id = type_integer(),
        crp = column(type_double(), sensitive = TRUE)
      )
    )
  )
  x <- Labs(id = 1:2, crp = CRP)
  own <- r8set(Raven(id = 1:2, crp = CRP), sensitive = c(crp = TRUE))
  list(x, r8to_raven(x), own)
}

# `expr` is refused under `code`, and its message holds no cell.
withholds <- function(expr, code = "columns_sensitive") {
  e <- expect_error(expr, class = paste0("r8_error_", code))
  expect_no_match(without_random(conditionMessage(e)), "7319|8426")
  invisible(conditionMessage(e))
}

test_that("a read of a sensitive column is refused, and the others are read", {
  for (x in marked("senstab1")) {
    m <- withholds(x$crp, "column_sensitive")
    expect_match(m, "`crp` is sensitive", fixed = TRUE)
    withholds(x[["crp"]], "column_sensitive")
    withholds(x[[2L]], "column_sensitive")
    expect_identical(x$id, 1:2)
    expect_identical(x[["id"]], 1:2)
    expect_identical(x[[1L]], 1:2)
    # A table of the column keeps the mark.
    y <- r8select(x, columns = "crp", verbosity = 0L)
    expect_identical(r8columns(y)$sensitive, TRUE)
    withholds(y$crp, "column_sensitive")
    # A write takes the column.
    x$crp <- c(1.5, 2.5)
    withholds(x$crp, "column_sensitive")
  }
})

test_that("each conversion of a table with a sensitive column is refused", {
  for (x in marked("senstab2")) {
    withholds(r8to_data_frame(x))
    withholds(r8to_data_frame(x, copy = TRUE))
    withholds(as.data.frame(x))
    withholds(as.list(x))
    withholds(lapply(x, identity))
    withholds(as.matrix(x))
    withholds(t(x))
    withholds(is.na(x))
    withholds(with(x, sum(crp)))
    withholds(as.character(x))
    withholds(lm(crp ~ id, data = x))
    withholds(split(x, ~crp), "column_sensitive")
    expect_length(split(x, ~id), 2L)
    # What shows no cell answers.
    expect_identical(duplicated(x), c(FALSE, FALSE))
    expect_identical(anyDuplicated(x), 0L)
    expect_identical(nrow(na.omit(x)), 2L)
    expect_match(format(summary(x)), "<sensitive>", fixed = TRUE, all = FALSE)
    expect_no_match(format(x), "7319|8426")
  }
})

test_that("the calls that a refusal suggests give the cells or leave them out", {
  tables <- marked("senstab3")
  x <- tables[[1L]]
  m <- withholds(r8to_data_frame(x))
  expect_match(m, 'r8drop(x, columns = c("crp"))', fixed = TRUE)
  expect_match(m, "r8set(r8to_raven(x), sensitive = c(", fixed = TRUE)
  x <- tables[[3L]]
  expect_match(withholds(as.list(x)), "r8set(x, sensitive", fixed = TRUE)
  for (x in tables) {
    expect_identical(
      r8to_data_frame(r8drop(x, columns = c("crp"), verbosity = 0L)),
      data.frame(id = 1:2)
    )
    shown <- r8set(r8to_raven(x), sensitive = c("crp" = FALSE))
    expect_identical(shown$crp, CRP)
    expect_identical(
      r8to_data_frame(shown),
      data.frame(id = 1:2, crp = CRP)
    )
  }
})

test_that("a read follows the last declaration of the table type", {
  declare <- function(column) {
    declare_in("senstab4", new_table_type("K", columns = list(a = column)))
  }
  x <- declare(type_double())(a = CRP)
  expect_identical(x$a, CRP)
  declare(column(type_double(), sensitive = TRUE))
  withholds(x$a, "column_sensitive")
  withholds(as.list(x))
  declare(type_double())
  expect_identical(x$a, CRP)
})

test_that("a field that stores a data frame or a matrix takes no sensitive column", {
  inline <- type_table(
    columns = list(
      id = type_integer(),
      crp = column(type_double(), sensitive = TRUE)
    )
  )
  # `declare_in()` sees the variables of the test alone.
  withholds <- withholds
  CRP <- CRP
  declare_in("senstab5", {
    Patient <- new_struct(
      "Patient",
      fields = list(
        age = type_double(),
        crp = field(type_double(), sensitive = TRUE)
      )
    )
    refused <- function(type, code) {
      m <- withholds(
        new_struct("Fit", fields = list(labs = type)),
        "declaration_failed"
      )
      expect_match(m, code, fixed = TRUE)
      expect_match(m, "sensitive = TRUE)`", fixed = TRUE)
      new_struct("Whole", fields = list(labs = field(type, sensitive = TRUE)))
    }
    for (type in list(inline, optional(inline), type_table(of = Patient))) {
      refused(type, "field_table_sensitive")
    }
    refused(type_vec(inline), "field_table_sensitive")
    Whole <- refused(type_matrix(of = Patient), "field_matrix_sensitive")
    m <- matrix(c(50, 60, CRP), 2L, dimnames = list(NULL, c("age", "crp")))
    x <- Whole(labs = m)
    withholds(x$labs, "field_sensitive")
    expect_identical(r8expose(x, "labs"), m)
  })
})

test_that("a field of a named table type gives a table that keeps the mark", {
  types <- declare_in("senstab6", {
    Labs <- new_table_type(
      "Labs",
      columns = list(
        id = type_integer(),
        crp = column(type_double(), sensitive = TRUE)
      )
    )
    list(Labs = Labs, Fit = new_struct("Fit", fields = list(labs = Labs)))
  })
  x <- types$Fit(labs = types$Labs(id = 1:2, crp = CRP))
  expect_identical(x$labs$id, 1:2)
  withholds(x$labs$crp, "column_sensitive")
  withholds(as.list(x)$labs$crp, "column_sensitive")
})

test_that("a struct that gains a sensitive field is found at the next value", {
  patient <- function(crp) {
    declare_in(
      "senstab7",
      new_struct("Patient", fields = list(age = type_double(), crp = crp))
    )
  }
  Patient <- patient(type_double())
  Fit <- declare_in(
    "senstab7",
    new_struct("Fit", fields = list(labs = type_table(of = Patient)))
  )
  d <- data.frame(age = c(50, 60), crp = CRP)
  expect_identical(Fit(labs = d)$labs, d)
  patient(field(type_double(), sensitive = TRUE))
  m <- withholds(Fit(labs = d), "value_problems")
  expect_match(m, "[declaration_changed]", fixed = TRUE)
  expect_match(
    m,
    "whose field `crp` is sensitive since `senstab7::Patient` was declared again",
    fixed = TRUE
  )
})

test_that("a comparison of tables says that a sensitive column differs, and no more", {
  line <- paste0("Component ", dQuote("crp"), ": The sensitive values differ")
  for (x in marked("senstab7")) {
    y <- x
    y$crp <- CRP + 1
    expect_identical(all.equal(x, x), TRUE)
    expect_identical(all.equal(x, y), line)
    # The tolerance is that of the call.
    expect_identical(all.equal(x, y, tolerance = 1), TRUE)
    # The mark of either table counts.
    plain <- r8set(r8to_raven(y), sensitive = c(crp = FALSE))
    expect_true(line %in% all.equal(x, plain))
    expect_true(line %in% all.equal(plain, x))
    # A list without names, and a value of another kind.
    for (other in list(unname(as.list(plain)), as.list(plain), 7319.5, NULL)) {
      expect_no_match(as.character(all.equal(x, other)), "[0-9][.][0-9]")
    }
    # The other columns are compared as R compares them.
    z <- x
    z$id <- 3:4
    expect_match(all.equal(x, z), "id.*difference", all = FALSE)
    expect_identical(identical(x, y), FALSE)
    expect_identical(r8equal(x, y), FALSE)
  }
})

test_that("a comparison by waldo and testthat shows no sensitive cell", {
  skip_if_not_installed("waldo")
  for (x in marked("senstab8")) {
    y <- x
    y$crp <- CRP + 1
    expect_equal(x, x)
    expect_identical(x, x)
    expect_length(waldo::compare(x, x), 0L)
    shown <- paste(waldo::compare(x, y), collapse = "\n")
    expect_match(shown, "<sensitive>", fixed = TRUE)
    expect_no_match(without_random(shown), "7319|8426|7320|8427")
    for (fails in list(
      quote(expect_equal(x, y)),
      quote(expect_identical(x, y))
    )) {
      e <- tryCatch(eval(fails), expectation = identity, error = identity)
      expect_s3_class(e, "expectation_failure")
      expect_no_match(
        without_random(conditionMessage(e)),
        "7319|8426|7320|8427"
      )
    }
    # The random numbers of the session stay as they are.
    set.seed(1)
    drawn <- runif(1)
    set.seed(1)
    waldo::compare(x, y)
    expect_identical(runif(1), drawn)
  }
})

test_that("a table made before a mark joins and binds with the mark", {
  declare <- function(ns, ...) {
    crp <- column(...)
    declare_in(
      ns,
      new_table_type("Labs", columns = list(id = type_integer(), crp = crp))
    )
  }
  Labs <- declare("senstab_later", type_double())
  x <- Labs(id = 1:2, crp = CRP)
  sites <- Raven(id = 1:2, site = c("a", "b"))
  # The later declaration adds the mark alone.
  Labs <- declare("senstab_later", type_double(), sensitive = TRUE)
  y <- Labs(id = 3L, crp = 5)
  for (made in list(
    r8join(x, sites, by = "id", verbosity = 0L),
    r8join(sites, x, by = "id", verbosity = 0L),
    rbind(x, y),
    rbind(y, x),
    rbind(x, x)
  )) {
    withholds(made$crp, "column_sensitive")
    expect_no_match(capture.output(print(made)), "7319|8426")
  }
  # A later declaration that changes more refuses the earlier table.
  Labs <- declare("senstab_later", type_double(max = 9000), sensitive = TRUE)
  y <- Labs(id = 3L, crp = 5)
  for (refused in list(
    expect_error(r8join(x, sites, by = "id")),
    expect_error(r8join(sites, x, by = "id")),
    expect_error(rbind(x, y)),
    expect_error(rbind(y, x))
  )) {
    text <- conditionMessage(refused)
    expect_match(text, "[declaration_changed]", fixed = TRUE)
    expect_no_match(text, "7319|8426")
  }
})
