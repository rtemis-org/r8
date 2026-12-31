# test-112-values.R
# ::R8::
# 2026- EDG rtemis.org

# Values: construction, the read and the write of a field, documents, equality, and
# hashes.
#
# A value is valid from its construction on. These tests check that a value
# that violates its type is refused with every problem at once, that
# replacing a field gives a new valid value, and that a value written as
# JSON and read again is identical.

svm_types <- function() {
  declare_in("rtemis", {
    Kernel <- new_enum(
      "Kernel",
      variants = list(
        Linear = variant(),
        Rbf = variant(
          fields = list(
            gamma = field(
              type_double(exclusive_min = 0),
              description = "Kernel width."
            )
          )
        )
      ),
      description = "Kernel function."
    )
    Svm <- new_struct(
      "Svm",
      fields = list(
        cost = field(
          type_double(exclusive_min = 0),
          default = 1,
          description = "Cost of a margin violation."
        ),
        kernel = field(
          Kernel,
          default = Kernel@Linear,
          description = "Kernel function."
        ),
        weights = field(
          optional(type_vec(type_double(min = 0))),
          description = "Case weights."
        ),
        mtry = field(
          type_integer(min = 1L, allow_missing = TRUE),
          context = TRUE,
          description = "Variables per split."
        )
      ),
      rules = list(
        rule(
          kernel$gamma <= 10,
          description = "gamma is at most 10.",
          id = "RBF_GAMMA"
        ),
        rule(
          cost <= 100,
          when = is_variant(kernel, "Rbf"),
          description = "cost is at most 100 with the Rbf kernel.",
          id = "RBF_COST"
        )
      ),
      description = "Support vector machine settings."
    )
    list(Kernel = Kernel, Svm = Svm)
  })
}

test_that("a struct value is constructed, validated, and read by field", {
  t <- svm_types()
  Svm <- t[["Svm"]]
  Kernel <- t[["Kernel"]]
  x <- converted(Svm(cost = 2L, kernel = Kernel@Rbf(gamma = 0.5), mtry = 3))
  expect_s3_class(x, c("rtemis::Svm", "r8_value"))
  expect_identical(x$cost, 2)
  expect_identical(x[["mtry"]], 3L)
  expect_null(x$weights)
  expect_identical(R8:::value_variant(x$kernel), "Rbf")
  expect_identical(x$kernel$gamma, 0.5)
  expect_identical(Svm()$cost, 1)
  expect_error(x$colour, class = "r8_error_unknown_field")
  expect_error(x@cost, class = "r8_error_at_of_value")
  expect_error(x[[1]], class = "r8_error_not_by_name")
})

test_that("construction reports every problem with its path and rule", {
  t <- svm_types()
  Svm <- t[["Svm"]]
  Kernel <- t[["Kernel"]]
  e <- expect_error(
    Svm(cost = -1, mtry = 0L),
    class = "r8_error_value_problems"
  )
  expect_match(
    conditionMessage(e),
    "`cost` [below_min]\n    Expected: a number above 0\n    Received: -1",
    fixed = TRUE
  )
  expect_identical(e$problems$path, c("/cost", "/mtry"))
  expect_error(
    Svm(kernel = Kernel@Rbf(gamma = 20)),
    class = "r8_error_value_problems"
  )
  expect_error(Kernel@Rbf(gamma = -1), class = "r8_error_value_problems")
  expect_error(Svm(cost = NA_real_), class = "r8_error_value_problems")
  expect_error(Svm(cost = c(a = 1)), class = "r8_error_value_problems")
  expect_error(Svm(cost = c(1, 2)), class = "r8_error_value_problems")
  expect_error(Svm(mtry = 1.5), class = "r8_error_value_problems")
  expect_error(Svm(kernel = "Linear"), class = "r8_error_value_problems")
})

test_that("values are immutable: replacing a field returns a new, validated value", {
  t <- svm_types()
  x <- t[["Svm"]](cost = 2)
  y <- x
  y$cost <- 5
  expect_identical(x$cost, 2)
  expect_identical(y$cost, 5)
  expect_error(y$cost <- -1, class = "r8_error_value_problems")
  expect_error(
    names(y) <- c("a", "b", "c", "d"),
    class = "r8_error_attr_set_of_value"
  )
  expect_error(y[1] <- list(3), class = "r8_error_not_by_name")
  expect_error(length(y) <- 1, class = "r8_error_attr_set_of_value")
  e <- expect_error(names(y)[1] <- "a", class = "r8_error_attr_set_of_value")
  expect_match(
    conditionMessage(e),
    "The fields of `x` must keep the names that its type declares.",
    fixed = TRUE
  )
})

test_that("a value inside base R's wrapper is the value", {
  # R puts its wrapper around the copy of a vector of 64 or more elements that a
  # complex assignment or `attr<-` makes, here of a value of 64 fields.
  wrap <- function(x) {
    y <- x
    attr(y, "names") <- names(x)
    y
  }
  others <- sprintf("o%d", 1:62)
  t <- declare_in("wrapped", {
    absent <- rep(list(optional(type_vec(type_double()))), length(others))
    P <- new_struct(
      "P",
      fields = c(
        list(a = type_double(), b = type_character()),
        setNames(absent, others)
      )
    )
    Q <- new_struct("Q", fields = list(p = P))
    list(P = P, Q = Q)
  })
  p <- t$P(a = 1, b = "x")
  w <- wrap(p)
  expect_representation(w, "wrapper")
  # Read, hash, equality, validation, and a document.
  expect_identical(w$a, 1)
  expect_identical(r8hash(w), r8hash(p))
  expect_true(r8equal(w, p))
  expect_identical(r8validate(w), w)
  expect_identical(r8to_json(w), r8to_json(p))
  # Bind: a field takes it as the value.
  expect_identical(t$Q(p = w)$p, p)
  # Write, by each replacement.
  w$a <- 2
  expect_identical(w, t$P(a = 2, b = "x"))
  w <- wrap(p)
  w[["b"]] <- "y"
  expect_identical(w, t$P(a = 1, b = "y"))
  w <- wrap(p)
  w[c("a", "b")] <- list(3, "z")
  expect_identical(w, t$P(a = 3, b = "z"))
  # A save and a load.
  expect_identical(unserialize(serialize(wrap(p), NULL)), p)
  # A wrapper with other names than those of the value is no value.
  n <- wrap(p)
  attr(n, "names") <- c("x", "y", others)
  expect_error(r8hash(n), class = "r8_error_value_without_identity")
})

test_that("a field write runs the rules whose invariant or condition reads the field", {
  Fit <- declare_in("writes", {
    new_struct(
      "Fit",
      fields = list(
        n_trees = type_integer(min = 1L),
        stop_at = field(
          type_integer(min = 1L, allow_missing = TRUE),
          default = NA
        ),
        verbose = type_logical(),
        log_file = field(type_character(allow_missing = TRUE), default = NA)
      ),
      rules = list(
        rule(
          stop_at < n_trees,
          when = !is.na(stop_at),
          description = "stop_at is below n_trees.",
          id = "STOP_BELOW_TREES"
        ),
        rule(
          verbose == TRUE,
          when = !is.na(log_file),
          description = "a log file requires verbose output.",
          id = "LOG_NEEDS_VERBOSE"
        )
      )
    )
  })
  x <- Fit(n_trees = 10L, verbose = FALSE)
  # The invariant reads n_trees; the rule holds while stop_at is absent.
  x$n_trees <- 5L
  # Only the condition's presence test and the invariant read stop_at.
  expect_error(x$stop_at <- 20L, class = "r8_error_value_problems")
  x$stop_at <- 3L
  expect_error(x$n_trees <- 2L, class = "r8_error_value_problems")
  # log_file appears only in a condition's presence test.
  expect_error(x$log_file <- "fit.log", class = "r8_error_value_problems")
  x$verbose <- TRUE
  x$log_file <- "fit.log"
  expect_identical(x$log_file, "fit.log")
})

test_that("a redeclared rule applies to a value once it is updated", {
  Capped <- declare_in("redeclare", {
    new_struct(
      "Capped",
      fields = list(n = type_integer()),
      rules = list(rule(n <= 10L, description = "n is at most 10.", id = "CAP"))
    )
  })
  x <- Capped(n = 1L)
  x$n <- 8L
  Capped <- declare_in("redeclare", {
    new_struct(
      "Capped",
      fields = list(n = type_integer()),
      rules = list(rule(n <= 5L, description = "n is at most 5.", id = "CAP"))
    )
  })
  expect_error(x$n <- 4L, class = "r8_error_value_problems")
  expect_error(r8update(x), class = "r8_error_value_problems")
  y <- r8update(Capped(n = 4L))
  expect_error(y$n <- 8L, class = "r8_error_value_problems")
})

test_that("a document round trips to an identical value", {
  t <- svm_types()
  x <- t[["Svm"]](
    cost = 2,
    kernel = t[["Kernel"]]@Rbf(gamma = 0.5),
    weights = c(1, 2.5)
  )
  json <- r8to_json(x)
  expect_identical(
    json,
    '{"$type":"rtemis::Svm","$types":{"rtemis::Kernel":1,"rtemis::Svm":1},"$declarations":{"rtemis::Kernel":"sha256:787ecbd5b3505150f6aee81cc1abbb9a3de19ff27378d81141ed412221e7e33b","rtemis::Svm":"sha256:a8449088708b07d8852500abf4a9777e6180051d056630435933a92760cb29a1"},"cost":2,"kernel":{"gamma":0.5,"type":"Rbf"},"weights":[1,2.5],"mtry":null}'
  )
  expect_identical(r8from_json(t[["Svm"]], json), x)
  expect_error(
    r8from_json(t[["Kernel"]], json),
    class = "r8_error_value_problems"
  )
})

test_that("every field type has an R form that round trips through JSON", {
  Every <- declare_in("demo", {
    Figure <- new_enum(
      "Figure3",
      variants = list(Circle = variant(), Square = variant())
    )
    new_struct(
      "Every",
      fields = list(
        d = type_date(),
        t = type_posixct(zone = "UTC"),
        f = type_factor(levels = c("lo", "hi")),
        fd = type_factor_open(),
        m = type_matrix(type = type_double(allow_missing = TRUE)),
        v = type_vec(type_integer(allow_missing = TRUE)),
        hm = type_btree_map(type_double()),
        om = type_index_map(type_character()),
        j = type_semi_structured(),
        b = type_raw(),
        s = field(Figure),
        tb = type_table(
          columns = list(
            id = column(type_character(), unique = TRUE),
            n = type_integer(allow_missing = TRUE)
          ),
          open = TRUE
        ),
        model = field(optional(host_class("lm")), context = TRUE)
      )
    )
  })
  Figure <- get("demo::Figure3", envir = R8:::.r8_types)
  fit <- stats::lm(dist ~ speed, data = datasets::cars)
  fields <- list(
    d = as.Date(19782L),
    t = as.POSIXct(1.000001, origin = "1970-01-01", tz = "UTC"),
    f = factor(c("hi", "lo"), levels = c("lo", "hi")),
    fd = factor(c("b", "a", "b")),
    m = matrix(c(1, NA, 3, 4), 2, dimnames = list(c("r1", "r2"), NULL)),
    v = c(1L, NA, 3L),
    hm = c(a = 1, b = 2),
    om = list(z = "first", a = "second"),
    j = list(empty = stats::setNames(list(), character(0)), k = list(1, "two")),
    b = as.raw(c(0, 1, 250)),
    s = Figure@Square,
    tb = data.frame(id = c("a", "b"), n = c(1L, NA), score = c(0.5, 0.9)),
    model = fit
  )
  # The stored form of a Date of integer storage is a double, which the
  # message states.
  expect_message(
    x <- do.call(Every, fields),
    "`d`: a date held as an integer, stored as a double [stored_as_double]",
    fixed = TRUE,
    class = "r8_conversion"
  )
  expect_identical(unclass(x$d), 19782)
  expect_identical(as.numeric(x$t), 1.000001)
  expect_identical(names(x$om), c("z", "a"))
  # A date-time below the microsecond is refused; the names of a
  # `type_btree_map()` that are not sorted by code point are put into that
  # order.
  expect_error(
    do.call(
      Every,
      modifyList(fields, list(t = as.POSIXct(1.0000004, tz = "UTC")))
    ),
    "not_microsecond",
    class = "r8_error_value_problems"
  )
  sorted <- converted(
    do.call(Every, modifyList(fields, list(hm = c(b = 2, a = 1))))
  )
  expect_identical(sorted$hm, c(a = 1, b = 2))
  expect_identical(x$model, fit)
  y <- r8from_json(Every, r8to_json(x))
  # The host-only field has no JSON form.
  expect_null(y$model)
  x_without <- x
  x_without$model <- NULL
  expect_identical(y, x_without)
  expect_error(Every(d = as.Date(19782.5)), class = "r8_error_value_problems")
})

test_that("a sparse matrix field is a dgCMatrix and round trips", {
  skip_if_not_installed("Matrix")
  Counts <- declare_in(
    "demo",
    new_struct("Counts", fields = list(x = type_sparse_matrix()))
  )
  m <- Matrix::sparseMatrix(
    i = c(1L, 3L, 2L),
    j = c(1L, 1L, 2L),
    x = c(1.5, 2, 3),
    dims = c(3L, 2L)
  )
  v <- Counts(x = m)
  expect_s4_class(v$x, "dgCMatrix")
  expect_identical(as.matrix(v$x), as.matrix(m))
  expect_identical(r8from_json(Counts, r8to_json(v)), v)
  expect_error(Counts(x = as.matrix(m)), class = "r8_error_value_problems")
})

test_that("a stored value of a sparse matrix is missing where the element type admits it", {
  skip_if_not_installed("Matrix")
  out <- declare_in("sparse_missing", {
    admits <- type_sparse_matrix(type = type_double(allow_missing = TRUE))
    list(
      Counts = new_struct("Counts", fields = list(x = admits)),
      Strict = new_struct("Strict", fields = list(x = type_sparse_matrix()))
    )
  })
  Counts <- out[["Counts"]]
  Strict <- out[["Strict"]]
  of <- function(x) {
    Matrix::sparseMatrix(
      i = c(1L, 3L, 2L),
      j = c(1L, 1L, 2L),
      x = x,
      dims = 3:2
    )
  }
  given <- list(whole = c(1.5, 2, 3), na = c(1.5, NA, 3), nan = c(1.5, NaN, 3))
  values <- lapply(given, function(x) Counts(x = of(x)))
  file <- tempfile(fileext = ".r8d")
  rds <- tempfile(fileext = ".rds")
  on.exit(unlink(c(file, rds)), add = TRUE)
  for (k in names(values)) {
    v <- values[[k]]
    expect_identical(v$x@x, given[[k]])
    expect_identical(r8from_json(Counts, r8to_json(v)), v)
    r8write(v, file, overwrite = TRUE, verbosity = 0L)
    expect_identical(r8read(file, verbosity = 0L)$x@x, given[[k]])
    saveRDS(v, rds)
    expect_true(r8equal(readRDS(rds), v))
    expect_identical(r8hash(readRDS(rds)), r8hash(v))
  }
  # A missing value and `NaN` are two values.
  expect_false(r8equal(values$na, values$nan))
  expect_length(unique(vapply(values, r8hash, "")), 3L)
  # The default admits `NaN`, and refuses `NA` with the argument that admits it.
  expect_identical(Strict(x = of(given$nan))$x@x, given$nan)
  e <- expect_error(Strict(x = of(given$na)), class = "r8_error_value_problems")
  expect_match(conditionMessage(e), "`allow_missing = TRUE`", fixed = TRUE)
})

test_that("a sparse matrix keeps the names of its rows and columns", {
  skip_if_not_installed("Matrix")
  cells <- function(dimnames, dims = c(3L, 2L)) {
    Matrix::sparseMatrix(
      i = c(1L, 3L, 2L),
      j = c(1L, 1L, 2L),
      x = c(1.5, 2, 3),
      dims = dims,
      dimnames = dimnames
    )
  }
  both <- cells(list(c("c1", "c2", "c3"), c("g1", "g2")))
  out <- declare_in("sparse_names", {
    Counts <- new_struct("Counts", fields = list(x = type_sparse_matrix()))
    given <- new_function(
      "given",
      function(x = arg(type_sparse_matrix())) x,
      return_type = type_sparse_matrix()
    )
    aligned <- new_function(
      "aligned",
      function(
        cells = arg(type_sparse_matrix()),
        about = arg(type_sparse_matrix())
      ) {
        nrow(cells)
      },
      rules = list(rows = rule(rownames(cells) == rownames(about)))
    )
    list(Counts = Counts, given = given, aligned = aligned)
  })
  Counts <- out[["Counts"]]
  given <- out[["given"]]
  aligned <- out[["aligned"]]
  plain <- Counts(x = cells(NULL))
  hashes <- r8hash(plain)
  for (m in list(
    both,
    cells(list(c("c1", "c2", "c3"), NULL)),
    cells(list(NULL, c("g1", "g2")))
  )) {
    v <- Counts(x = m)
    expect_identical(v$x, m)
    expect_identical(given(m), m)
    expect_identical(r8from_json(Counts, r8to_json(v)), v)
    file <- tempfile(fileext = ".rds")
    saveRDS(v, file)
    expect_identical(readRDS(file), v)
    unlink(file)
    expect_false(v == plain)
    expect_true(v == Counts(x = m))
    hashes <- c(hashes, r8hash(v))
  }
  expect_identical(anyDuplicated(hashes), 0L)

  # A filter of the columns keeps the names of those that stay, and an index of
  # every row keeps the rows' names.
  v <- Counts(x = both)
  v$x <- v$x[, "g2", drop = FALSE]
  expect_identical(dimnames(v$x), list(c("c1", "c2", "c3"), "g2"))
  v$x <- v$x[, integer(), drop = FALSE]
  expect_identical(dim(v$x), c(3L, 0L))
  expect_identical(rownames(v$x), c("c1", "c2", "c3"))
  expect_identical(r8from_json(Counts, r8to_json(v)), v)

  # A cached factorization is left out, and the names stay.
  square <- cells(list(c("a", "b", "c"), c("x", "y", "z")), c(3L, 3L))
  cached <- square
  cached@factors <- list(LU = 1)
  expect_identical(Counts(x = cached)$x, square)

  # A rule reads the names in place.
  expect_identical(aligned(both, both), 3L)
  expect_error(aligned(both, both[3:1, ]), "rows")
})

test_that("r8conform() keeps every value silently, and discards under a permission", {
  Type <- declare_in("demo", {
    Inner <- new_struct("Inner", fields = list(a = type_double()))
    new_struct(
      "Conformed",
      fields = list(
        w = type_vec(type_double(min = 0)),
        g = type_factor(levels = c("lo", "hi")),
        when = type_posixct(zone = "UTC"),
        tb = type_table(columns = list(id = type_character())),
        inner = field(Inner)
      )
    )
  })
  df <- data.frame(id = c("a", "b"), row.names = c("r1", "r2"))
  input <- list(
    w = stats::quantile(c(1, 2, 3)),
    g = c("hi", "lo"),
    when = as.POSIXlt("2024-01-01 12:00:00", tz = "UTC"),
    tb = df,
    inner = list(a = 1),
    colour = "red"
  )
  # The names of `w`, the row names of `tb`, and `colour` discard part of the
  # object: refused, each with the permission that admits it.
  e <- tryCatch(r8conform(input, Type), error = identity)
  expect_s3_class(e, "r8_error_value_problems")
  expect_setequal(e$problems$code, c("unknown_field", "unknown_attributes"))
  expect_setequal(e$problems$path, c("/colour", "/w", "/tb"))
  expect_true(all(
    c(
      "drop the members that are not fields with `drop_members = TRUE` in `r8conform()`",
      "remove the names with `remove_attributes = TRUE` in `r8conform()`",
      "remove the row names with `remove_attributes = TRUE` in `r8conform()`"
    ) %in%
      vapply(e$suggestions, `[[`, "", "text")
  ))
  out <- conversion_lines(r8conform(
    input,
    Type,
    remove_attributes = TRUE,
    drop_members = TRUE
  ))
  x <- out$value
  expect_identical(
    out$lines,
    c(
      "  `colour`: a member that is not a field, dropped [members_dropped]",
      "  `w` and `tb`: attributes removed [attributes_removed]"
    )
  )
  expect_identical(x$w, c(1, 1.5, 2, 2.5, 3))
  expect_identical(attr(x$tb, "row.names"), 1:2)
  expect_identical(x$g, factor(c("hi", "lo"), levels = c("lo", "hi")))
  expect_s3_class(x$when, "POSIXct")
  expect_s3_class(x$inner, "demo::Inner")
  # What keeps every value is made without a message.
  y <- unconverted(r8conform(
    list(
      g = c("hi", "lo"),
      when = input$when,
      inner = list(a = 1),
      w = 1,
      tb = data.frame(id = "a")
    ),
    Type
  ))
  expect_identical(y$g, x$g)
  # Construction stays strict for what conform cannot fix.
  expect_error(r8conform(list(w = -1), Type), class = "r8_error_value_problems")
  expect_error(
    Type(w = stats::quantile(c(1, 2, 3))),
    class = "r8_error_value_problems"
  )
})


test_that("r8equal() compares contents, and r8hash() identifies them", {
  t <- svm_types()
  Svm <- t[["Svm"]]
  a <- Svm(cost = 2)
  b <- converted(Svm(cost = 2L, kernel = t[["Kernel"]]@Linear))
  expect_true(r8equal(a, b))
  expect_true(a == b)
  expect_false(a != b)
  expect_false(r8equal(a, Svm(cost = 3)))
  expect_identical(r8hash(a), r8hash(b))
  expect_false(identical(r8hash(a), r8hash(Svm(cost = 3))))
  expect_match(r8hash(a), "^sha256:[0-9a-f]{64}$")
  expect_error(a < b, class = "r8_error_method_missing")
})

test_that("a type_semi_structured() value keeps each kind through equality, the hash, JSON, and RDS", {
  J <- declare_in(
    "semi",
    new_struct("J", fields = list(j = type_semi_structured()))
  )
  int <- J(j = list(l = list(1L, 2.5, NULL), n = 12L))
  dbl <- J(j = list(l = list(1L, 2.5, NULL), n = 12))
  expect_identical(int$j$n, 12L)
  expect_identical(dbl$j$n, 12)
  # An integer and a double of the same number are two values.
  expect_false(r8equal(int, dbl))
  expect_false(identical(r8hash(int), r8hash(dbl)))
  # A negative zero equals zero, and keeps its sign, through R8's files too.
  negative <- J(j = list(x = -0))
  expect_identical(1 / negative$j$x, -Inf)
  file <- tempfile(fileext = ".r8d")
  r8write(negative, file, verbosity = 0L)
  back <- r8read(file, verbosity = 0L)
  unlink(file)
  expect_identical(1 / back$j$x, -Inf)
  expect_true(r8equal(back, negative))
  expect_identical(r8hash(back), r8hash(negative))
  # A map's names are stored in code-point order.
  expect_true(r8equal(J(j = list(x = -0)), J(j = list(x = 0))))
  expect_identical(r8hash(J(j = list(x = -0))), r8hash(J(j = list(x = 0))))
  sorted <- converted(J(j = list(b = 1, a = 2L)))
  expect_identical(names(sorted$j), c("a", "b"))
  expect_true(r8equal(sorted, J(j = list(a = 2L, b = 1))))
  # The JSON form writes an integer as `{"$integer": n}` and a double as a
  # number, and reads each back as it was.
  text <- r8to_json(int)
  expect_match(text, '"n":{"$integer":12}', fixed = TRUE)
  expect_identical(r8from_json(J, text), int)
  expect_identical(r8from_json(J, r8to_json(dbl)), dbl)
  head <- '{"$type":"semi::J","$types":{"semi::J":1},"j":'
  for (bad in c(
    '{"$integer":1.5}',
    '{"$integer":"1"}',
    '{"$integer":2147483648}'
  )) {
    expect_error(
      r8from_json(J, paste0(head, bad, "}")),
      class = "r8_error_value_problems"
    )
  }
  # An object with a member beside `$integer` is a map.
  beside <- r8from_json(J, paste0(head, '{"$integer":1,"a":2}}'))
  expect_identical(beside$j, list(`$integer` = 1, a = 2))
  file <- tempfile(fileext = ".rds")
  on.exit(unlink(file))
  r8write_rds(int, file, verbosity = 0L)
  back <- r8read_rds(file)
  expect_identical(back, int)
  expect_identical(r8hash(back), r8hash(int))
})

test_that("a unique type_vec() of type_semi_structured() values tells an integer from a double", {
  U <- declare_in(
    "semi",
    new_struct(
      "U",
      fields = list(v = type_vec(type_semi_structured(), unique = TRUE))
    )
  )
  # An integer and a double of one number are two items.
  u <- U(v = list(list(n = 12L), list(n = 12)))
  expect_identical(u$v[[1L]]$n, 12L)
  expect_identical(u$v[[2L]]$n, 12)
  # A repeated item is refused at its place.
  expect_error(
    U(v = list(list(a = 1, b = TRUE), list(n = 1L), list(a = 1, b = TRUE))),
    class = "r8_error_value_problems"
  )
})

test_that("a rule compares two type_semi_structured() values as numbers", {
  R <- declare_in(
    "semi",
    new_struct(
      "Pair",
      fields = list(a = type_semi_structured(), b = type_semi_structured()),
      rules = list(rule(a == b, id = "SAME"))
    )
  )
  # In a rule, an integer and a double of one number are equal.
  p <- R(a = list(n = 12L), b = list(n = 12))
  expect_false(r8equal(R(a = list(n = 12L), b = list(n = 12L)), p))
  expect_error(
    R(a = list(n = 1L), b = list(n = 2)),
    class = "r8_error_value_problems"
  )
})

test_that("a rule compares type_semi_structured() values as numbers at every depth", {
  types <- declare_in("semi", {
    Inner <- new_struct("Inner", fields = list(x = type_semi_structured()))
    Nested <- new_struct(
      "Nested",
      fields = list(a = Inner, b = Inner),
      rules = list(rule(a == b, id = "SAME"))
    )
    Items <- new_struct(
      "Items",
      fields = list(
        a = type_vec(type_semi_structured()),
        b = type_vec(type_semi_structured())
      ),
      rules = list(rule(a == b, id = "SAME"))
    )
    list(Inner = Inner, Nested = Nested, Items = Items)
  })
  Inner <- types$Inner
  # A struct that holds type_semi_structured(): an integer and a double of one
  # number are equal in the rule, and two values to r8equal().
  n <- types$Nested(a = Inner(x = list(n = 12L)), b = Inner(x = list(n = 12)))
  expect_false(r8equal(n$a, n$b))
  expect_error(
    types$Nested(a = Inner(x = list(n = 1L)), b = Inner(x = list(n = 2))),
    class = "r8_error_value_problems"
  )
  # A vector of type_semi_structured() values, item by item.
  expect_no_error(types$Items(
    a = list(12L, list(m = 3L)),
    b = list(12, list(m = 3))
  ))
  expect_error(
    types$Items(a = list(12L), b = list(13)),
    class = "r8_error_value_problems"
  )
})

test_that("a host-only field enters equality and the hash by presence", {
  M <- declare_in(
    "demo",
    new_struct(
      "WithModel",
      fields = list(
        count = type_integer(),
        model = field(optional(host_class("lm")), context = TRUE)
      )
    )
  )
  fit1 <- stats::lm(dist ~ speed, data = datasets::cars)
  fit2 <- stats::lm(dist ~ 1, data = datasets::cars)
  bare <- M(count = 1L)
  with1 <- M(count = 1L, model = fit1)
  with2 <- M(count = 1L, model = fit2)
  expect_false(r8equal(bare, with1))
  expect_false(r8equal(with1, with2))
  expect_true(r8equal(with1, M(count = 1L, model = fit1)))
  # The hash records presence, not the R value.
  expect_false(identical(r8hash(bare), r8hash(with1)))
  expect_identical(r8hash(with1), r8hash(with2))
})

test_that("matrices compare, hash, and write their dimension names", {
  M <- declare_in(
    "demo",
    new_struct(
      "NamedMatrix",
      fields = list(m = type_matrix(type = type_double()))
    )
  )
  n <- 10000L
  rows <- paste0("r", seq_len(n))
  x <- matrix(seq_len(2L * n) / 2, n, dimnames = list(rows, c("a", "b")))
  y <- x
  rownames(y)[n] <- "other"
  z <- x
  rownames(z)[n] <- NA
  vx <- M(m = x)
  expect_true(r8equal(vx, M(m = x)))
  expect_false(r8equal(vx, M(m = y)))
  expect_false(r8equal(vx, M(m = z)))
  expect_false(identical(r8hash(vx), r8hash(M(m = y))))
  expect_identical(r8from_json(M, r8to_json(vx)), vx)
})

test_that("sizes print in IEC units, and an R-stored value shows none", {
  f <- R8:::r8_format_size
  expect_identical(f(120), "120 B")
  expect_identical(f(1024), "1.00 KiB")
  expect_identical(f(8000048), "7.63 MiB")
  expect_identical(f(800000048), "763 MiB")
  P <- declare_in("size_demo", {
    new_struct("P", fields = list(x = type_double()))
  })
  expect_identical(format(P(x = 1))[[1L]], "<size_demo::P>")
  expect_identical(utils::capture.output(str(P(x = 1)))[[1L]], "<size_demo::P>")
})

test_that("a constructor forces its arguments in order and reports a missing one", {
  Type <- declare_in("frame", {
    new_struct(
      "T",
      fields = list(
        a = type_integer(),
        b = field(type_integer(allow_missing = TRUE), default = NA),
        c = field(type_double(), default = 0.5)
      )
    )
  })
  seen <- character()
  v <- Type(
    a = {
      seen <- c(seen, "a")
      1L
    },
    b = {
      seen <- c(seen, "b")
      2L
    }
  )
  expect_identical(seen, c("a", "b"))
  expect_identical(v$c, 0.5)
  expect_identical(Type(a = 1L)$b, NA_integer_)
  e <- expect_error(Type(b = 2L), class = "r8_error_value_problems")
  expect_match(conditionMessage(e), "missing_field")
  expect_error(Type(a = stop("raised while forcing")), "raised while forcing")
  E <- declare_in("frame", {
    new_enum(
      "E",
      variants = list(
        V = variant(
          fields = list(
            x = type_double(),
            y = field(type_double(allow_missing = TRUE), default = NA)
          )
        )
      )
    )
  })
  expect_identical(E@V(x = 2)$x, 2)
  expect_error(E@V(), class = "r8_error_value_problems")
  # A required argument missing through a wrapper is a missing field.
  make <- function(a) Type(a = a)
  expect_error(make(), class = "r8_error_value_problems")
  # A field's declared default applies before the rules run.
  Orientation <- declare_in(
    "frame",
    new_enum(
      "Orientation",
      variants = list(Wide = variant(), Tall = variant())
    )
  )
  Rect <- declare_in("frame", {
    new_struct(
      "Rect",
      fields = list(
        w = type_double(),
        h = type_double(),
        orientation = field(Orientation, default = Orientation@Wide)
      ),
      rules = list(rule(
        w >= h,
        when = is_variant(orientation, "Wide"),
        description = "wide",
        id = "WIDE"
      ))
    )
  })
  expect_error(Rect(w = 1, h = 2), class = "r8_error_value_problems")
})

# The three paths by which a constructor reads its frame: field by field, in
# one pass (from `frame_pass_fields` fields, R 4.6 and later), and the pass
# whose check of the frame's names fails, which reads field by field. Each runs
# `code` with the number of fields and the check set through the test hook.
frame_paths <- list(
  each = list(1e9, FALSE),
  pass = list(0, FALSE),
  names = list(0, TRUE)
)

with_frame_path <- function(path, code) {
  before <- .Call(.r8_native[["frame_pass"]], path[[1L]], path[[2L]])
  on.exit(.Call(.r8_native[["frame_pass"]], before, FALSE))
  code
}

frame_type <- function() {
  declare_in("frame", {
    new_struct(
      "Frame3",
      fields = list(
        a = type_integer(),
        b = type_integer(),
        c = type_integer(),
        d = field(type_double(), default = 0.5)
      )
    )
  })
}

test_that("each path of the frame forces the arguments once, in declaration order", {
  Type <- frame_type()
  for (name in names(frame_paths)) {
    with_frame_path(frame_paths[[name]], {
      seen <- character()
      at <- function(field, value) {
        seen <<- c(seen, field)
        value
      }
      v <- Type(c = at("c", 3L), a = at("a", 1L), b = at("b", 2L))
      expect_identical(seen, c("a", "b", "c"), info = name)
      expect_identical(v$d, 0.5, info = name)
      expect_identical(
        Type(a = 1L, b = 2L, c = 3L, d = 0.25)$d,
        0.25,
        info = name
      )
    })
  }
})

test_that("an error while forcing an argument is R's own, raised once, on each path", {
  Type <- frame_type()
  raised <- list()
  for (name in names(frame_paths)) {
    with_frame_path(frame_paths[[name]], {
      count <- 0L
      fails <- function() {
        count <<- count + 1L
        stop("raised while forcing")
      }
      expect_no_warning(
        e <- tryCatch(Type(a = 1L, b = fails(), c = 3L), error = identity)
      )
      expect_identical(count, 1L, info = name)
      raised[[name]] <- list(
        class(e),
        conditionMessage(e),
        deparse(conditionCall(e))
      )
      # A call that reads its own missing argument raises R's error once.
      count <- 0L
      reads <- function(z) {
        count <<- count + 1L
        z
      }
      expect_no_warning(
        e <- tryCatch(Type(a = 1L, b = reads(), c = 3L), error = identity)
      )
      expect_identical(count, 1L, info = name)
      expect_s3_class(e, "missingArgError")
      expect_false(inherits(e, "r8_error"), info = name)
    })
  }
  expect_identical(raised$pass, raised$each)
  expect_identical(raised$names, raised$each)
})

test_that("a missing argument is R8's missing field on each path", {
  Type <- frame_type()
  for (name in names(frame_paths)) {
    with_frame_path(frame_paths[[name]], {
      missing_at <- function(e) {
        expect_s3_class(e, "r8_error_value_problems")
        e$problems$path[e$problems$code == "missing_field"]
      }
      # Not supplied, empty, and passed through one level and two.
      expect_identical(
        missing_at(tryCatch(Type(a = 1L, c = 3L), error = identity)),
        "/b"
      )
      expect_identical(
        missing_at(tryCatch(Type(1L, , 3L), error = identity)),
        "/b"
      )
      seen <- character()
      at <- function(field, value) {
        seen <<- c(seen, field)
        value
      }
      one <- function(y) Type(a = at("a", 1L), b = y, c = at("c", 3L))
      expect_identical(
        missing_at(tryCatch(one(), error = identity)),
        "/b",
        info = name
      )
      expect_identical(seen, c("a", "c"), info = name)
      two <- function(x) one(y = x)
      expect_identical(
        missing_at(tryCatch(two(), error = identity)),
        "/b",
        info = name
      )
      # A promise whose value is the empty symbol is a value, not a missing
      # argument.
      e <- tryCatch(Type(a = quote(expr = ), b = 2L, c = 3L), error = identity)
      expect_s3_class(e, "r8_error")
      expect_false(any(e$problems$code == "missing_field"), info = name)
    })
  }
})

test_that("the pass leaves a caller's promise of a missing argument interrupted two levels up", {
  Type <- frame_type()
  # The caller reads `y` after R8's refusal. The pass forced `y`, whose
  # promise of the missing `x` failed, so R restarts it with a warning before
  # its error of the missing argument; the path of each field forces no
  # argument passed through as missing.
  one <- function(y) {
    tryCatch(
      Type(a = 1L, b = y, c = 3L),
      r8_error_value_problems = function(e) NULL
    )
    y
  }
  two <- function(x) one(y = x)
  # Telling a missing argument passed through from an absent one without
  # forcing it is API from R 4.6; before it, the refusal's hints force it.
  skip_if(getRversion() < "4.6.0", "R before 4.6")
  with_frame_path(frame_paths$each, {
    expect_no_warning(expect_error(two(), class = "missingArgError"))
  })
  for (name in c("pass", "names")) {
    with_frame_path(frame_paths[[name]], {
      expect_warning(
        expect_error(two(), class = "missingArgError"),
        "restarting interrupted promise evaluation"
      )
    })
  }
})

test_that("the pass reads a default made of another declaration's value as the path of each field does", {
  Inner <- declare_in("frame", {
    new_struct(
      "FrameInner",
      fields = list(x = field(type_double(min = 0), default = 1))
    )
  })
  Outer <- declare_in("frame", {
    new_struct(
      "FrameOuter",
      fields = list(
        n = type_double(),
        inner = field(Inner, default = Inner(x = 2))
      )
    )
  })
  for (name in names(frame_paths)) {
    with_frame_path(frame_paths[[name]], {
      expect_identical(Outer(n = 1)$inner$x, 2, info = name)
      expect_identical(
        Outer(n = 1, inner = Inner(x = 3))$inner$x,
        3,
        info = name
      )
    })
  }
})

test_that("a value constructed through the pass copies no more at a later write", {
  skip_if_not(capabilities("profmem"))
  Type <- frame_type()
  copies <- list()
  for (name in names(frame_paths)) {
    with_frame_path(frame_paths[[name]], {
      x <- 0.25
      v <- Type(a = 1L, b = 2L, c = 3L, d = x)
      rm(v)
      out <- utils::capture.output({
        tracemem(x)
        x[[1L]] <- 5
        untracemem(x)
      })
      copies[[name]] <- length(out)
    })
  }
  expect_identical(copies$pass, copies$each)
  expect_identical(copies$names, copies$each)
})

test_that("names that repeat are refused in a table, a map, a semi-structured value, and a document", {
  out <- declare_in("rep", {
    table <- type_table(columns = list(a = column(type_double())), open = TRUE)
    list(
      T = new_struct(
        "T",
        fields = list(
          x = type_double(),
          tab = optional(table),
          m = optional(type_btree_map(type_double())),
          j = optional(type_vec(type_semi_structured()))
        )
      )
    )
  })
  Type <- out[["T"]]
  two <- function(...) stats::setNames(data.frame(a = 1, b = 2, c = 3), c(...))
  for (d in list(two("a", "a", "b"), two("a", "b", "b"))) {
    expect_error(Type(x = 1, tab = d), class = "r8_error_value_problems")
    expect_error(
      r8validate(d, type = type_table(columns = list(), open = TRUE)),
      class = "r8_error_value_problems"
    )
  }
  expect_error(
    Type(x = 1, m = list(a = 1, b = 2, a = 3)),
    class = "r8_error_value_problems"
  )
  for (j in list(list(a = 1, a = 2), list(list(b = list(a = 1, a = 2))))) {
    expect_error(Type(x = 1, j = list(j)), class = "r8_error_value_problems")
  }
  for (text in c(
    '"x":1,"x":2',
    '"x":1,"m":{"a":1,"a":2}',
    '"x":1,"tab":{"$length":1,"a":[1],"a":[2]}',
    '"x":1,"j":[{"a":1,"a":2}]'
  )) {
    expect_error(
      r8from_json(
        Type,
        paste0('{"$type":"rep::T","$types":{"rep::T":1},', text, "}")
      ),
      class = "r8_error_value_problems"
    )
  }
})

test_that("a value's problems cross as a pointer, and a condition saved and read back keeps them", {
  S <- declare_in("vp1", {
    new_struct("S", fields = list(n = type_integer(min = 0L)))
  })
  # The binding's call returns the core's problems in a pointer, which R
  # reads for their codes alone.
  res <- R8:::r8_new_value(list(n = -1L), "vp1::S", "")
  expect_s3_class(res[["errors"]], "r8_value_errors")
  expect_identical(typeof(res[["errors"]]), "externalptr")
  expect_identical(R8:::r8_value_error_codes(res[["errors"]]), "below_min")
  # The condition holds the problems as a data frame, and no pointer.
  e <- tryCatch(S(n = -1L), error = identity)
  expect_false("externalptr" %in% rapply(unclass(e), typeof, how = "unlist"))
  file <- tempfile(fileext = ".rds")
  on.exit(unlink(file), add = TRUE)
  saveRDS(e, file)
  back <- readRDS(file)
  expect_identical(back[["problems"]], e[["problems"]])
  expect_identical(back[["problems"]][["code"]], "below_min")
  expect_identical(conditionMessage(back), conditionMessage(e))
  # The binding builds the frame with the columns of every refusal's
  # problems, and the column `diagnosis` where values are shown.
  columns <- c(
    "code",
    "path",
    "rule",
    "rule_index",
    "message",
    "neutral_message",
    "expected",
    "where",
    "suggestion",
    "hint"
  )
  expect_identical(names(e[["problems"]]), c(columns, "diagnosis"))
  op <- options(r8.show_values = FALSE)
  on.exit(options(op), add = TRUE)
  e <- tryCatch(S(n = -1L), error = identity)
  expect_identical(names(e[["problems"]]), columns)
  # A pointer read back from a file holds no problems, and loses none: the
  # condition read back from a file lists them in its data frame.
  saveRDS(res, file)
  expect_identical(
    R8:::r8_value_error_codes(readRDS(file)[["errors"]]),
    character()
  )
  saveRDS(e, file)
  expect_identical(readRDS(file)[["problems"]][["code"]], "below_min")
})

test_that("options(r8.show_values = FALSE) hides the value found in every refusal of a value", {
  skip_without_oracle()
  t <- declare_in("hv1", {
    S <- new_struct(
      "S",
      fields = list(
        n = type_integer(min = 0L),
        id = type_character(values = c("id-1", "id-987653")),
        u = type_vec(type_character(), unique = TRUE)
      )
    )
    D <- new_struct("D", fields = list(d = type_date()))
    H <- new_struct("H", fields = list(d = D))
    P <- new_struct("P", fields = list(p = type_posixct()))
    L <- new_struct("L", fields = list(l = type_factor(levels = "a")))
    f <- new_function("f", function(n = arg(type_integer(min = 0L))) n)
    g <- new_function(
      "g",
      function(n = arg(type_integer())) n,
      return_type = type_integer(min = 0L)
    )
    list(S = S, D = D, H = H, P = P, L = L, f = f, g = g)
  })
  # The values are in variables, so that no call of a condition holds them.
  low <- -987654L
  text <- "id-987654"
  x <- t[["S"]](n = 1L, id = "id-1", u = "a")
  bad <- oracle_any_value(list(n = low, id = "id-1", u = "a"), "hv1::S")
  table <- r8to_raven(
    data.frame(n = 1:2),
    types = list(n = type_integer(min = 0L))
  )
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  r8write(table, file, verbosity = 0L)
  b <- readBin(file, "raw", file.size(file))
  # The cells of `n`, two integers, follow the head of 16 bytes.
  cells <- c(writeBin(low, raw(), endian = "little"), b[21:24])
  writeBin(with_cells(b, 17:24, cells), file)
  # A text that is no date, in a document.
  json <- sub(
    "2024-01-01",
    text,
    r8to_json(t[["D"]](d = as.Date("2024-01-01"))),
    fixed = TRUE
  )
  # A value of another type, whose one-line text holds its fields; a time below
  # the microsecond; and a level that the type does not declare.
  other <- t[["S"]](n = 987654L, id = "id-1", u = "a")
  instant <- as.POSIXct(0.98765432, origin = "1970-01-01", tz = "UTC")
  levels <- factor("a", levels = c("a", text))
  use <- list(
    another = function() t[["H"]](d = other),
    instant = function() t[["P"]](p = instant),
    level = function() t[["L"]](l = levels),
    constructor = function() t[["S"]](n = low, id = text, u = c(text, text)),
    field = function() x$n <- low,
    cell = function() table[2L, "n"] <- low,
    argument = function() t[["f"]](low),
    result = function() t[["g"]](low),
    validate = function() r8validate(bad),
    read = function() r8read(file, verbosity = 0L),
    document = function() r8from_json(t[["D"]], json)
  )
  # Every text of a condition.
  texts <- function(e) {
    c(
      conditionMessage(e),
      utils::capture.output(print(e)),
      utils::capture.output(print(e[["problems"]])),
      as.character(r8to_json(r8diagnostic(e))),
      deparse(unclass(e))
    )
  }
  shows <- function(e) any(grepl("987654", texts(e), fixed = TRUE))
  op <- options(r8.show_values = NULL)
  on.exit(options(op), add = TRUE)
  for (u in names(use)) {
    options(r8.show_values = NULL)
    shown <- tryCatch(use[[u]](), r8_error = identity)
    options(r8.show_values = FALSE)
    hidden <- tryCatch(use[[u]](), r8_error = identity)
    expect_true(shows(shown), info = u)
    expect_false(shows(hidden), info = u)
    # The place, the code, and the requirement stay.
    columns <- c("code", "path", "expected", "where")
    expect_identical(
      hidden[["problems"]][columns],
      shown[["problems"]][columns],
      info = u
    )
    expect_match(conditionMessage(hidden), "Expected: ", fixed = TRUE, info = u)
  }
  options(r8.show_values = FALSE)
  # The description of a value stays without its content.
  e <- tryCatch(use[["another"]](), r8_error = identity)
  expect_match(conditionMessage(e), "a value of `hv1::S`", fixed = TRUE)
  # A report states the rows that fail a rule, without their values.
  cells <- data.frame(n = rep(low, 7L))
  problems <- r8check(cells, rules = list(rule(n > 0L)))[["problems"]]
  expect_identical(problems[["row"]], 1:7)
  expect_identical(problems[["found"]], rep("", 7L))
  e <- tryCatch(use[["constructor"]](), r8_error = identity)
  # The allowed value nearest to a mistyped one gives it away; the nearest name
  # of a field stays.
  expect_no_match(conditionMessage(e), "nearest", fixed = TRUE)
  expect_identical(e[["problems"]][["suggestion"]], rep(NA_character_, 3L))
  named <- tryCatch(r8conform(list(ids = "a"), t[["S"]]), r8_error = identity)
  expect_true("id" %in% named[["problems"]][["suggestion"]])
  messages <- e[["problems"]][["message"]]
  expect_identical(messages[[1L]], "`n` must be at least 0.")
  expect_match(
    messages[[3L]],
    ": a string appears more than once.",
    fixed = TRUE
  )
})

test_that("the refusal of a typed call reads only the arguments that hold a problem", {
  f <- declare_in("vp2", {
    new_function(
      "f",
      function(n = arg(type_integer(min = 0L)), later = stop("`later` ran")) n
    )
  })
  # `later`, whose default fails when it runs, stays unevaluated.
  e <- expect_error(f(-1L), class = "r8_error_value_problems_argument")
  expect_identical(e[["problems"]][["code"]], "below_min")
  # The suggestion that the object given decides reads the argument.
  e <- expect_error(f(factor("a")), class = "r8_error_value_problems_argument")
  expect_match(conditionMessage(e), "as.character()", fixed = TRUE)
})
